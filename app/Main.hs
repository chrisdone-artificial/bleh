module Main (main) where

import Bleh.Block (blockTitle)
import Bleh.Check (checkImplementation)
import Bleh.Deno
import Bleh.Ghc
import Bleh.Mcp (serveMcp)
import Bleh.Parse (renderBlock)
import Bleh.Store
import Control.Exception (catch)
import Control.Monad (unless)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Options.Applicative
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitWith, ExitCode (..))
import System.IO (stderr)

data Command
  = Refresh
  | Add DefSpec
  | Implement String (Maybe FilePath)
  | Search String
  | Show' String
  | TypeCheck (Maybe String)
  | PropertyCheck (Maybe String)
  | Compile Bool (Maybe String)
  | Run String [String]
  | TsTypeCheck (Maybe String)
  | TsPropertyCheck (Maybe String)
  | TsCompile Bool (Maybe String)
  | TsRun String [String]
  | Mcp

main :: IO ()
main = do
  ghcEnv <- lookupEnv "BLEH_GHC"
  denoEnv <- lookupEnv "BLEH_DENO"
  (cfg, cmd) <- execParser (info (helper <*> opts (maybe "ghc" id ghcEnv) (maybe "deno" id denoEnv)) (fullDesc <> progDesc "Metadata-only Haskell and TypeScript definitions, implemented on demand by an LLM"))
  run cfg cmd `catch` \(BlehError e) -> T.hPutStrLn stderr ("error: " <> e) >> exitFailure

opts :: FilePath -> FilePath -> Parser (Config, Command)
opts defGhc defDeno = (,) <$> config <*> commands
  where
    config =
      Config
        <$> strOption (long "file" <> short 'f' <> metavar "FILE" <> value "bleh.defs" <> showDefault <> help "definitions file")
        <*> strOption (long "db" <> metavar "FILE" <> value "bleh.db" <> showDefault <> help "SQLite database")
        <*> strOption (long "output" <> short 'o' <> metavar "DIR" <> value "output" <> showDefault <> help "output directory")
        <*> strOption (long "ghc" <> metavar "PATH" <> value defGhc <> showDefault <> help "ghc executable (env: BLEH_GHC)")
        <*> strOption (long "deno" <> metavar "PATH" <> value defDeno <> showDefault <> help "deno executable (env: BLEH_DENO)")
        <*> option auto (long "check-timeout" <> metavar "SECONDS" <> value 30 <> showDefault <> help "how long a definition's property checks may run (not counting building them); slower checks fail")
        <*> pure False -- verbose: set by hs-compile -v and ts-compile -v
    commands =
      hsubparser $
        cmd "refresh" "Assign missing uuids, recompute hashes, rewrite the file and sync the db" (pure Refresh)
          <> cmd "add" "Add a definition" (Add <$> spec)
          <> cmd "implement" "Store an implementation (from FILE or stdin) for a definition" (Implement <$> uuidArg <*> optional (strArgument (metavar "CODEFILE")))
          <> cmd "search" "Search definitions by glob over title/description" (Search <$> strArgument (metavar "PATTERN" <> value ""))
          <> cmd "show" "Show a definition by uuid" (Show' <$> uuidArg)
          <> cmd "hs-type-check" "Type check one definition or all" (TypeCheck <$> optUuid)
          <> cmd "hs-property-check" "Run QuickCheck properties of one definition or all" (PropertyCheck <$> optUuid)
          <> cmd "hs-compile" "Generate output/ and compile with GHC" (Compile <$> verboseFlag <*> optUuid)
          <> cmd "hs-run" "Run a definition with inputs" (Run <$> uuidArg <*> many (strArgument (metavar "INPUT...")))
          <> cmd "ts-type-check" "Type check one TypeScript definition or all, with deno" (TsTypeCheck <$> optUuid)
          <> cmd "ts-property-check" "Run fast-check properties of one TypeScript definition or all" (TsPropertyCheck <$> optUuid)
          <> cmd "ts-compile" "Type check TypeScript and build main definitions (web: output/web/<uuid>/index.html)" (TsCompile <$> verboseFlag <*> optUuid)
          <> cmd "ts-run" "Run a TypeScript definition with inputs" (TsRun <$> uuidArg <*> many (strArgument (metavar "INPUT...")))
          <> cmd "mcp" "Run the MCP server on stdio" (pure Mcp)
    cmd name desc p = command name (info p (progDesc desc))
    uuidArg = strArgument (metavar "UUID")
    optUuid = optional (strArgument (metavar "UUID"))
    verboseFlag = switch (long "verbose" <> short 'v' <> help "show each compiler invocation and its output (on stderr)")
    spec =
      DefSpec
        <$> optional (txt (long "title" <> short 't' <> metavar "TEXT"))
        <*> optional (txt (long "desc" <> short 'd' <> metavar "TEXT"))
        <*> optional (txt (long "lang" <> metavar "LANG" <> help "system-lang: haskell (default) or typescript"))
        <*> optional (txt (long "type" <> metavar "TYPE" <> help "hs-type or ts-type, by language"))
        <*> (nonEmpty <$> many (txt (long "prop" <> short 'p' <> metavar "EXPR" <> help "hs-property-check or ts-property-check, by language (repeatable)")))
        <*> (flag Nothing (Just True) (long "main" <> help "mark as system-main"))
        <*> optional (txt (long "target" <> metavar "TARGET" <> help "ts-target of a TypeScript main: web (default) or cli"))
        <*> (nonEmpty <$> many (txt (long "dep" <> metavar "UUID" <> help "system-dep (repeatable)")))
        <*> many (option keyValue (long "field" <> metavar "KEY=VALUE" <> help "other metadata (repeatable)"))
    txt = fmap T.pack . strOption
    nonEmpty [] = Nothing
    nonEmpty xs = Just xs
    keyValue = eitherReader $ \s -> case break (== '=') s of
      (k, '=' : v) -> Right (T.pack k, [T.pack v])
      _ -> Left "expected KEY=VALUE"

run :: Config -> Command -> IO ()
run cfg = \case
  Refresh -> do
    defs <- refresh cfg
    putStrLn ("refreshed " <> show (length defs) <> " definitions")
  Add s -> addDefinition cfg s >>= printDef
  Implement u mpath -> do
    code <- maybe T.getContents T.readFile mpath
    Implemented {..} <- implementDefinition cfg (checkImplementation cfg) (T.pack u) (Just code)
    printDef implDef
    T.putStrLn "--- checks"
    T.putStrLn implReport
    unless (null implDirty) $ do
      T.putStrLn "--- dirty (dependents that lost their output hash; re-implement or re-approve them)"
      mapM_ (\d -> T.putStrLn (defUuid d <> "  " <> title d)) implDirty
  Search pat -> do
    defs <- refresh cfg
    mapM_ (\d -> T.putStrLn (defUuid d <> "  " <> status d <> "  " <> title d)) (searchDefs defs (T.pack pat))
  Show' u -> do
    defs <- refresh cfg
    either throwBleh printDef (findDef defs (T.pack u))
  TypeCheck u -> ghcOp typeCheck u
  PropertyCheck u -> ghcOp propertyCheck u
  Compile v u -> ghcOpWith cfg {cfgVerbose = v} compileDefs u
  Run u inputs -> do
    defs <- refresh cfg
    finish =<< runDef cfg defs (T.pack u) (map T.pack inputs) "" 30
  TsTypeCheck u -> ghcOp tsTypeCheck u
  TsPropertyCheck u -> ghcOp tsPropertyCheck u
  TsCompile v u -> ghcOpWith cfg {cfgVerbose = v} tsCompile u
  TsRun u inputs -> do
    defs <- refresh cfg
    finish =<< tsRun cfg defs (T.pack u) (map T.pack inputs) "" 60
  Mcp -> serveMcp cfg
  where
    ghcOp = ghcOpWith cfg
    ghcOpWith c op u = do
      defs <- refresh c
      finish =<< op c defs (maybe Everything (Only . T.pack) u)
    finish o = do
      T.putStrLn (outcomeReport o)
      if outcomeOk o then pure () else exitWith (ExitFailure 1)
    status d = maybe "unimplemented" (const "implemented  ") (defCode d)
    title = blockTitle . defBlock
    printDef d = do
      T.putStr (renderBlock (defBlock d))
      mapM_ (\c -> T.putStrLn "--- implementation" >> T.putStrLn c) (defCode d)
