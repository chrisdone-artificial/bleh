-- | Writing generated modules to disk and driving GHC: type checking,
-- QuickCheck property checking, compiling and running.
--
-- Layout of the output directory:
--
-- @
-- output/\<uuid\>/\<output-hash\>.hs   generated module M_\<uuid\> (or Main)
-- output/_build/                     GHC object/interface files
-- output/_props/\<uuid\>.hs           QuickCheck harness for a definition
-- output/_run/\<uuid\>.hs             harness for hs-run of a non-main definition
-- output/bin/\<uuid\>                 executables
-- @
module Bleh.Ghc
  ( Outcome (..)
  , Selection (..)
  , typeCheck
  , propertyCheck
  , compileDefs
  , runDef
  , writeOutputs
  ) where

import Bleh.Block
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
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (proc, readCreateProcessWithExitCode)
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

--------------------------------------------------------------------------------
-- Selection and materialisation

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

-- | Resolve a selection to the set of definitions to build. For a single
-- definition every definition in its closure must be implemented. For
-- everything, definitions whose closure isn't fully implemented are
-- skipped and reported.
select :: [Def] -> Selection -> Either Text ([Def], [Text])
select defs sel = case sel of
  Only ref -> do
    d <- findDef defs ref
    let cl = closure byUuid [defUuid d]
        missing = filter (isNothing . defCode) cl
    unless (null missing) $
      Left ("not implemented: " <> T.intercalate ", " (map describe missing))
    pure (cl, [])
  Everything ->
    let ready d = all (isJust . defCode) (closure byUuid [defUuid d])
        (ok, notOk) = (filter ready defs, filter (not . ready) defs)
     in Right (ok, ["skipped (it or a dependency is not implemented): " <> describe d | d <- notOk])
  where
    byUuid = Map.fromList [(defUuid d, d) | d <- defs]

describe :: Def -> Text
describe d = defUuid d <> " (" <> blockTitle (defBlock d) <> ")"

-- | Write the generated module of each definition to
-- @output/\<uuid\>/\<output-hash\>.hs@ and return the file paths.
writeOutputs :: Config -> [Def] -> IO [FilePath]
writeOutputs cfg defs = fmap concat . forM defs $ \d ->
  case (defSource d, defOutputHash d) of
    (Just src, Just oh) -> do
      let dir = cfgOutput cfg </> T.unpack (defUuid d)
          path = dir </> (T.unpack oh <> ".hs")
      createDirectoryIfMissing True dir
      exists <- doesFileExist path
      unless exists $ T.writeFile path src
      pure [path]
    _ -> pure []

--------------------------------------------------------------------------------
-- Running processes

ghcCommonFlags :: Config -> [String]
ghcCommonFlags cfg =
  [ "-i" -- clear the search path: only the files we pass are used
  , "-package-env"
  , "-"
  , "-outputdir"
  , cfgOutput cfg </> "_build"
  , "-v0"
  ]

runGhc :: Config -> [String] -> IO (Bool, Text)
runGhc cfg args = runProcess 600 (cfgGhc cfg) args ""

-- | Run a process with a timeout (seconds), returning success and the
-- combined output.
runProcess :: Int -> FilePath -> [String] -> String -> IO (Bool, Text)
runProcess secs exe args stdin = do
  r <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode (proc exe args) stdin))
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

withSelection :: [Def] -> Selection -> ([Def] -> [Text] -> IO Outcome) -> IO Outcome
withSelection defs sel k = case select defs sel of
  Left e -> pure (failed e)
  Right (ds, notes) -> case filter (isMain . defBlock) ds of
    (_ : _ : _) -> pure (failed "more than one system-main definition selected")
    _ -> k ds notes

report :: [Text] -> Bool -> Text -> Outcome
report notes ok body = Outcome ok (T.strip (T.unlines (notes ++ [body])))

--------------------------------------------------------------------------------
-- Operations

typeCheck :: Config -> [Def] -> Selection -> IO Outcome
typeCheck cfg defs sel = withSelection defs sel $ \ds notes ->
  if null ds
    then pure (report notes False "nothing to type check")
    else do
      files <- writeOutputs cfg ds
      (ok, out) <- runGhc cfg (ghcCommonFlags cfg ++ ["--make", "-fno-code"] ++ files)
      pure . report notes ok $
        if ok
          then "type check OK: " <> T.intercalate ", " (map describe ds)
          else out

compileDefs :: Config -> [Def] -> Selection -> IO Outcome
compileDefs cfg defs sel = withSelection defs sel $ \ds notes ->
  if null ds
    then pure (report notes False "nothing to compile")
    else do
      files <- writeOutputs cfg ds
      let mains = filter (isMain . defBlock) ds
          binDir = cfgOutput cfg </> "bin"
          outArgs = case mains of
            [m] -> ["-o", binDir </> T.unpack (defUuid m)]
            _ -> []
      createDirectoryIfMissing True binDir
      (ok, out) <- runGhc cfg (ghcCommonFlags cfg ++ ["--make", "-O0"] ++ outArgs ++ files)
      pure . report notes ok $
        if ok
          then
            T.unlines $
              ["compiled: " <> T.intercalate ", " (map describe ds)]
                ++ ["executable: " <> T.pack (binDir </> T.unpack (defUuid m)) | m <- mains]
                ++ [out | not (T.null out)]
          else out

-- | Compile and run a QuickCheck harness per definition. Each
-- @hs-property-check@ is applied to the definition's @it@. Polymorphic
-- type variables default to Integer (then Double).
propertyCheck :: Config -> [Def] -> Selection -> IO Outcome
propertyCheck cfg defs sel = withSelection defs sel $ \ds notes -> do
  let byUuid = Map.fromList [(defUuid d, d) | d <- defs]
      targets = case sel of
        Everything -> ds
        Only _ -> take 1 ds
      withProps = [d | d <- targets, not (null (fieldsOf kProp (defBlock d)))]
      skipped =
        ["no properties: " <> describe d | d <- targets, null (fieldsOf kProp (defBlock d))]
  results <- forM withProps $ \d ->
    if isMain (defBlock d)
      then pure (True, "skipped (main module): " <> describe d)
      else checkOne byUuid d
  let ok = all fst results && not (null withProps)
  pure . report (notes ++ skipped) ok $
    if null withProps
      then "no property checks to run"
      else T.intercalate "\n\n" (map snd results)
  where
    checkOne byUuid d = do
      let cl = filter (not . isMain . defBlock) (closure byUuid [defUuid d])
      files <- writeOutputs cfg cl
      let dir = cfgOutput cfg </> "_props"
          src = dir </> (T.unpack (defUuid d) <> ".hs")
          exe = dir </> T.unpack (defUuid d)
      createDirectoryIfMissing True dir
      T.writeFile src (propHarness d)
      (cok, cout) <- runGhc cfg (ghcCommonFlags cfg ++ ["--make", "-O0", "-o", exe, src] ++ files)
      if not cok
        then pure (False, "== " <> describe d <> "\nproperty harness failed to compile:\n" <> cout)
        else do
          (rok, rout) <- runProcess 120 exe [] ""
          pure (rok, "== " <> describe d <> "\n" <> rout)

propHarness :: Def -> Text
propHarness d =
  T.unlines $
    [ "{-# LANGUAGE ExtendedDefaultRules #-}"
    , "{-# OPTIONS_GHC -Wno-type-defaults #-}"
    , "module Main (main) where"
    , "import Test.QuickCheck"
    , "import System.Exit (exitFailure, exitSuccess)"
    ]
      ++ ["import qualified " <> moduleNameFor u | u <- defUuid d : defDeps d]
      ++ [ "default (Integer, Double)"
         , ""
         , "check :: Testable p => String -> p -> IO Bool"
         , "check name p = do"
         , "  putStrLn (\"property: \" ++ name)"
         , "  r <- quickCheckWithResult stdArgs { chatty = False } p"
         , "  putStr (\"  \" ++ output r)"
         , "  pure (isSuccess r)"
         , ""
         , "main :: IO ()"
         , "main = do"
         , "  results <- sequence"
         ]
      ++ zipWith propLine [0 :: Int ..] props
      ++ [ "    ]"
         , "  if and results then exitSuccess else exitFailure"
         ]
  where
    props = fieldsOf kProp (defBlock d)
    it = moduleNameFor (defUuid d) <> ".it"
    propLine i p =
      "    "
        <> (if i == 0 then "[ " else ", ")
        <> "check "
        <> T.pack (show (T.unpack (T.unwords (T.words p))))
        <> " (("
        <> T.intercalate "\n        " (T.lines p)
        <> ") "
        <> it
        <> ")"

-- | Run a definition. A main definition is compiled to an executable
-- and run with the inputs as command line arguments. Any other
-- definition has @it@ applied to the inputs (Haskell expressions) and
-- the result printed with 'show'.
runDef :: Config -> [Def] -> Text -> [Text] -> Text -> Int -> IO Outcome
runDef cfg defs ref inputs stdin secs =
  case findDef defs ref of
    Left e -> pure (failed e)
    Right d
      | isMain (defBlock d) -> do
          o <- compileDefs cfg defs (Only (defUuid d))
          if not (outcomeOk o)
            then pure o
            else do
              let exe = cfgOutput cfg </> "bin" </> T.unpack (defUuid d)
              (ok, out) <- runProcess secs exe (map T.unpack inputs) (T.unpack stdin)
              pure (Outcome ok out)
      | otherwise -> withSelection defs (Only (defUuid d)) $ \ds _ -> do
          let cl = filter (not . isMain . defBlock) ds
          files <- writeOutputs cfg cl
          let dir = cfgOutput cfg </> "_run"
              src = dir </> (T.unpack (defUuid d) <> ".hs")
              exe = dir </> T.unpack (defUuid d)
              m = moduleNameFor (defUuid d)
          createDirectoryIfMissing True dir
          T.writeFile src . T.unlines $
            [ "{-# LANGUAGE ExtendedDefaultRules #-}"
            , "{-# OPTIONS_GHC -Wno-type-defaults #-}"
            , "module Main (main) where"
            ]
              ++ ["import qualified " <> moduleNameFor u | u <- defUuid d : defDeps d]
              ++ [ "default (Integer, Double)"
                 , "main :: IO ()"
                 , "main = print (" <> T.unwords (m <> ".it" : ["(" <> i <> ")" | i <- inputs]) <> ")"
                 ]
          (cok, cout) <- runGhc cfg (ghcCommonFlags cfg ++ ["--make", "-O0", "-o", exe, src] ++ files)
          if not cok
            then pure (failed ("run harness failed to compile:\n" <> cout))
            else do
              (ok, out) <- runProcess secs exe [] (T.unpack stdin)
              pure (Outcome ok out)
