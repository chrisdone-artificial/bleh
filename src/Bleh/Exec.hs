-- | What the language backends ("Bleh.Ghc", "Bleh.Deno") share: selecting
-- definitions, writing generated modules and running processes.
module Bleh.Exec
  ( Outcome (..)
  , Selection (..)
  , failed
  , report
  , describe
  , closure
  , withSelection
  , writeOutputs
  , modulePath
  , runProcess
  , runProcessEnv
  ) where

import Bleh.Block
import Bleh.Codegen (moduleExt)
import Bleh.Graph
import Bleh.Store
import Control.Exception (SomeException, try)
import Control.Monad (forM, unless)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

data Outcome = Outcome
  { outcomeOk :: Bool
  , outcomeReport :: Text
  }
  deriving (Show)

-- | Which definitions an operation applies to.
data Selection
  = Everything
  | Only Text
  -- ^ A uuid (or unique prefix).
  deriving (Show)

failed :: Text -> Outcome
failed = Outcome False

report :: [Text] -> Bool -> Text -> Outcome
report notes ok body = Outcome ok (T.strip (T.unlines (notes ++ [body])))

describe :: Def -> Text
describe d = defUuid d <> " (" <> blockTitle (defBlock d) <> ")"

-- | Transitive dependency closure (including the roots).
closure :: Map.Map Text Def -> [Text] -> [Def]
closure byUuid = go Set.empty []
  where
    go _ acc [] = reverse acc
    go seen acc (u : us)
      | Set.member u seen = go seen acc us
      | otherwise = case Map.lookup u byUuid of
          Nothing -> go (Set.insert u seen) acc us
          Just d -> go (Set.insert u seen) (d : acc) (defDeps d ++ us)

-- | Resolve a selection of definitions in one language. For a single
-- definition every definition in its closure must be implemented. For
-- everything, the language's definitions whose closure isn't fully
-- implemented are skipped and reported.
select :: Lang -> [Def] -> Selection -> Either Text ([Def], [Text])
select lang defs sel = case sel of
  Only ref -> do
    d <- findDef defs ref
    unless (defLang d == lang) $
      Left
        ( describe d
            <> " is a "
            <> langName (defLang d)
            <> " definition; use the "
            <> prefix (defLang d)
            <> "-* tools for it"
        )
    let cl = closure byUuid [defUuid d]
        missing = filter (isNothing . defCode) cl
    unless (null missing) $
      Left ("not implemented: " <> T.intercalate ", " (map describe missing))
    pure (cl, [])
  Everything ->
    let mine = filter ((== lang) . defLang) defs
        ready d = all (isJust . defCode) (closure byUuid [defUuid d])
        (ok, notOk) = (filter ready mine, filter (not . ready) mine)
     in Right (ok, ["skipped (it or a dependency is not implemented): " <> describe d | d <- notOk])
  where
    byUuid = Map.fromList [(defUuid d, d) | d <- defs]
    prefix = \case
      Haskell -> "hs"
      TypeScript -> "ts"

-- | Select, then continue with the definitions and notes.
withSelection :: Lang -> [Def] -> Selection -> ([Def] -> [Text] -> IO Outcome) -> IO Outcome
withSelection lang defs sel k = case select lang defs sel of
  Left e -> pure (failed e)
  Right (ds, notes) -> k ds notes

-- | Where a definition's generated module lives:
-- @output/\<uuid\>/\<output-hash\>.\<ext\>@.
modulePath :: Config -> Def -> Maybe FilePath
modulePath cfg d =
  (\oh -> cfgOutput cfg </> T.unpack (defUuid d) </> (T.unpack oh <> moduleExt (defLang d)))
    <$> defOutputHash d

-- | Write the generated module of each definition and return the file
-- paths.
writeOutputs :: Config -> [Def] -> IO [FilePath]
writeOutputs cfg defs = fmap concat . forM defs $ \d ->
  case (defSource d, modulePath cfg d) of
    (Just src, Just path) -> do
      createDirectoryIfMissing True (cfgOutput cfg </> T.unpack (defUuid d))
      exists <- doesFileExist path
      unless exists $ T.writeFile path src
      pure [path]
    _ -> pure []

-- | Run a process with a timeout (seconds), returning success and the
-- combined output.
runProcess :: Int -> FilePath -> [String] -> String -> IO (Bool, Text)
runProcess = runProcessEnv []

-- | 'runProcess' with extra environment variables.
runProcessEnv :: [(String, String)] -> Int -> FilePath -> [String] -> String -> IO (Bool, Text)
runProcessEnv extraEnv secs exe args stdin = do
  env' <-
    if null extraEnv
      then pure Nothing
      else Just . (extraEnv ++) . filter ((`notElem` map fst extraEnv) . fst) <$> getEnvironment
  r <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode ((proc exe args) {env = env'}) stdin))
  pure $ case r of
    Left (e :: SomeException) -> (False, "failed to run " <> T.pack exe <> ": " <> T.pack (show e))
    Right Nothing -> (False, "timed out after " <> T.pack (show secs) <> "s")
    Right (Just (code, out, err)) ->
      ( code == ExitSuccess
      , T.strip (T.pack out <> (if null err then "" else "\n" <> T.pack err))
          <> case code of
            ExitSuccess -> ""
            ExitFailure n -> "\n(exit code " <> T.pack (show n) <> ")"
      )
