-- | The TypeScript backend: type checking, fast-check property checking,
-- bundling and running TypeScript definitions with deno.
--
-- Layout of the output directory (in addition to "Bleh.Ghc"'s):
--
-- @
-- output/deno.json                    compiler options and import map
-- output/deno.lock                    pinned npm versions
-- output/\<uuid\>/\<output-hash\>.ts     generated module
-- output/_props/\<uuid\>.ts            property harness
-- output/_run/\<uuid\>.ts              harness for ts-run of a non-main definition
-- output/_main/\<uuid\>.ts             entry point of a main definition
-- output/web/\<uuid\>/index.html       page of a web main definition
-- @
module Bleh.Deno
  ( tsTypeCheck
  , tsPropertyCheck
  , tsCompile
  , tsRun
  , denoConfig
  ) where

import Bleh.Block
import Bleh.Exec
import Bleh.Graph
import Bleh.Store
import Control.Monad (forM)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.FilePath ((</>))

--------------------------------------------------------------------------------
-- deno

-- | Libraries code can import by bare name, and the compiler options.
-- Other @npm:@ and @jsr:@ specifiers can be imported directly.
denoConfig :: Text
denoConfig =
  T.unlines
    [ "{"
    , "  \"compilerOptions\": {"
    , "    \"strict\": true,"
    , "    \"lib\": [\"deno.ns\", \"dom\", \"dom.iterable\", \"esnext\"],"
    , "    \"types\": [\"@types/react\", \"@types/react-dom\"]"
    , "  },"
    , "  \"imports\": {"
    , "    \"react\": \"npm:react@^19\","
    , "    \"react-dom/client\": \"npm:react-dom@^19/client\","
    , "    \"react-dom/server\": \"npm:react-dom@^19/server\","
    , "    \"fast-check\": \"npm:fast-check@^4\","
    , "    \"@types/react\": \"npm:@types/react@^19\","
    , "    \"@types/react-dom\": \"npm:@types/react-dom@^19\""
    , "  }"
    , "}"
    ]

writeDenoConfig :: Config -> IO FilePath
writeDenoConfig cfg = do
  createDirectoryIfMissing True (cfgOutput cfg)
  let path = cfgOutput cfg </> "deno.json"
  exists <- doesFileExist path
  current <- if exists then Just <$> T.readFile path else pure Nothing
  if current == Just denoConfig then pure () else T.writeFile path denoConfig
  pure path

-- | Run a deno subcommand with bleh's config and lock file.
deno :: Config -> Int -> String -> [String] -> [String] -> String -> IO (Bool, Text)
deno cfg secs sub flags args stdin =
  maybe (False, "timed out after " <> T.pack (show secs) <> "s") id
    <$> denoTimed cfg secs sub flags args stdin

-- | 'deno', but a time-out is 'Nothing'.
denoTimed :: Config -> Int -> String -> [String] -> [String] -> String -> IO (Maybe (Bool, Text))
denoTimed cfg secs sub flags args stdin = do
  conf <- writeDenoConfig cfg
  runCompiler
    cfg
    [("NO_COLOR", "1"), ("DENO_NO_PROMPT", "1"), ("DENO_NO_UPDATE_CHECK", "1")]
    secs
    (cfgDeno cfg)
    ([sub, "--config", conf, "--lock=" <> (cfgOutput cfg </> "deno.lock")] ++ ["--quiet" | not (cfgVerbose cfg)] ++ flags ++ args)
    stdin

-- | Permissions for running code: React reads NODE_ENV.
runPermissions :: [String]
runPermissions = ["--allow-env=NODE_ENV"]

-- | Select TypeScript definitions.
withTs :: [Def] -> Selection -> ([Def] -> [Text] -> IO Outcome) -> IO Outcome
withTs = withSelection TypeScript

-- | Import lines for some definitions, from a file one directory below
-- the output directory.
importsFor :: [Def] -> [Text]
importsFor ds =
  [ "import * as " <> moduleNameFor (defUuid d) <> " from \"../" <> defUuid d <> "/" <> oh <> ".ts\";"
  | d <- ds
  , Just oh <- [defOutputHash d]
  ]

-- | Modules available in harnesses (properties and ts-run inputs).
harnessPrelude :: [Text]
harnessPrelude =
  [ "import * as fc from \"fast-check\";"
  , "import * as React from \"react\";"
  , "import { renderToStaticMarkup } from \"react-dom/server\";"
  ]

writeHarness :: Config -> String -> Def -> [Text] -> IO FilePath
writeHarness cfg sub d src = do
  let dir = cfgOutput cfg </> sub
      path = dir </> (T.unpack (defUuid d) <> ".ts")
  createDirectoryIfMissing True dir
  T.writeFile path (T.unlines src)
  pure path

depsOf :: [Def] -> Def -> [Def]
depsOf defs d = closure (Map.fromList [(defUuid x, x) | x <- defs]) [defUuid d]

--------------------------------------------------------------------------------
-- Operations

tsTypeCheck :: Config -> [Def] -> Selection -> IO Outcome
tsTypeCheck cfg defs sel = withTs defs sel $ \ds notes ->
  if null ds
    then pure (report notes False "nothing to type check")
    else do
      files <- writeOutputs cfg TypeScript ds
      (ok, out) <- deno cfg 600 "check" [] files ""
      pure . report notes ok $
        if ok
          then "type check OK: " <> T.intercalate ", " (map describe ds)
          else out

-- | Run each @ts-property-check@ of the selected definitions. A property
-- is a function taking @it@; it may return a fast-check property (run
-- 100 times), a boolean, or nothing (passes unless it throws), or a
-- promise of one of those. @fc@, @React@ and @renderToStaticMarkup@
-- are in scope, as are the definition's dependencies.
tsPropertyCheck :: Config -> [Def] -> Selection -> IO Outcome
tsPropertyCheck cfg defs sel = withTs defs sel $ \ds notes -> do
  let targets = case sel of
        Everything -> ds
        Only _ -> take 1 ds
      props d = fieldsOf kTsProp (defBlock d)
      withProps = [d | d <- targets, not (null (props d))]
      skipped = ["no properties: " <> describe d | d <- targets, null (props d)]
  results <- forM withProps $ \d -> do
    let cl = depsOf defs d
    _ <- writeOutputs cfg TypeScript cl
    src <- writeHarness cfg "_props" d (propHarness d cl (props d))
    -- Check (and fetch packages) first, without the time limit; only
    -- running the properties is limited.
    (cok, cout) <- deno cfg 600 "check" [] [src] ""
    if not cok
      then pure (False, "== " <> describe d <> "\nproperty harness failed to type check:\n" <> cout)
      else do
        r <- denoTimed cfg (cfgCheckTimeout cfg) "run" runPermissions [src] ""
        pure $ case r of
          Just (ok, out) -> (ok, "== " <> describe d <> "\n" <> out)
          Nothing -> (False, "== " <> describe d <> "\n" <> propertyTimeout cfg)
  let ok = all fst results && not (null withProps)
  pure . report (notes ++ skipped) ok $
    if null withProps
      then "no property checks to run"
      else T.intercalate "\n\n" (map snd results)

propHarness :: Def -> [Def] -> [Text] -> [Text]
propHarness d cl props =
  harnessPrelude
    ++ importsFor cl
    ++ [ ""
       , "type It = typeof " <> it <> ";"
       , "const props: Array<[string, (it: It) => unknown]> = ["
       ]
    ++ [ "  [" <> jsString (T.unwords (T.words p)) <> ", (" <> p <> ")],"
       | p <- props
       ]
    ++ [ "];"
       , "let ok = true;"
       , "for (const [name, p] of props) {"
       , "  console.log(\"property: \" + name);"
       , "  try {"
       , "    const r = await p(" <> it <> ");"
       , "    if (r === false) {"
       , "      ok = false;"
       , "      console.log(\"  FAILED: returned false\");"
       , "    } else if (r !== null && typeof r === \"object\" && \"generate\" in r && \"run\" in r) {"
       , "      const details = await fc.check(r as fc.IRawProperty<unknown>, { numRuns: 100 });"
       , "      if (details.failed) {"
       , "        ok = false;"
       , "        console.log(\"  \" + (fc.defaultReportMessage(details) ?? \"failed\").split(\"\\n\").join(\"\\n  \"));"
       , "      } else {"
       , "        console.log(\"  OK, passed \" + details.numRuns + \" tests.\");"
       , "      }"
       , "    } else {"
       , "      console.log(\"  OK\");"
       , "    }"
       , "  } catch (e) {"
       , "    ok = false;"
       , "    console.log(\"  FAILED: \" + (e instanceof Error ? (e.stack ?? e.message) : String(e)));"
       , "  }"
       , "}"
       , "Deno.exit(ok ? 0 : 1);"
       ]
  where
    it = moduleNameFor (defUuid d) <> ".it"

-- | Type check the selection, then build each main definition: a web
-- main becomes @output/web/\<uuid\>/index.html@ (React and the app
-- bundled into one page); a cli main gets an entry point that ts-run
-- runs.
tsCompile :: Config -> [Def] -> Selection -> IO Outcome
tsCompile cfg defs sel = withTs defs sel $ \ds notes ->
  if null ds
    then pure (report notes False "nothing to compile")
    else do
      files <- writeOutputs cfg TypeScript ds
      (ok, out) <- deno cfg 600 "check" [] files ""
      if not ok
        then pure (report notes False out)
        else do
          built <- forM (filter (isMain . defBlock) ds) (buildMain cfg defs)
          let ok' = all fst built
          pure . report notes ok' . T.strip . T.unlines $
            ["compiled: " <> T.intercalate ", " (map describe ds)] ++ map snd built

-- | Build a main definition: (success, report line).
buildMain :: Config -> [Def] -> Def -> IO (Bool, Text)
buildMain cfg defs d = case blockTsTarget (defBlock d) of
  Left e -> pure (False, describe d <> ": " <> e)
  Right Cli -> do
    entry <- writeEntry cfg defs d Cli
    (ok, out) <- deno cfg 600 "check" [] [entry] ""
    pure (ok, if ok then "entry point: " <> T.pack entry else out)
  Right Web -> do
    entry <- writeEntry cfg defs d Web
    (cok, cout) <- deno cfg 600 "check" [] [entry] ""
    if not cok
      then pure (False, cout)
      else do
        let dir = cfgOutput cfg </> "web" </> T.unpack (defUuid d)
            js = dir </> "app.js"
            html = dir </> "index.html"
        createDirectoryIfMissing True dir
        (ok, out) <-
          deno cfg 600 "bundle" ["--platform", "browser", "--format", "iife", "--minify", "-o", js] [entry] ""
        if not ok
          then pure (False, out)
          else do
            bundle <- T.readFile js
            T.writeFile html (page (blockTitle (defBlock d)) bundle)
            abs' <- makeAbsolute html
            pure (True, "page: " <> T.pack abs')

-- | The entry point module of a main definition.
writeEntry :: Config -> [Def] -> Def -> TsTarget -> IO FilePath
writeEntry cfg defs d target =
  writeHarness cfg "_main" d $
    importsFor (depsOf defs d) ++ case target of
      Web ->
        [ "import * as React from \"react\";"
        , "import { createRoot } from \"react-dom/client\";"
        , "const root = document.getElementById(\"root\");"
        , "if (!root) throw new Error(\"no #root element\");"
        , "createRoot(root).render(React.createElement(" <> it <> "));"
        ]
      Cli -> ["await " <> it <> "(Deno.args);"]
  where
    it = moduleNameFor (defUuid d) <> ".it"

-- | A self-contained page: the bundle is inlined, so it opens from disk.
page :: Text -> Text -> Text
page title bundle =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head>"
    , "<meta charset=\"utf-8\">"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    , "<title>" <> escapeHtml title <> "</title>"
    , "</head>"
    , "<body>"
    , "<div id=\"root\"></div>"
    , "<script>" <> T.replace "</script" "<\\/script" bundle <> "</script>"
    , "</body>"
    , "</html>"
    ]

escapeHtml :: Text -> Text
escapeHtml = T.concatMap $ \case
  '<' -> "&lt;"
  '>' -> "&gt;"
  '&' -> "&amp;"
  '"' -> "&quot;"
  c -> T.singleton c

-- | Run a definition. A cli main is run with the inputs as command line
-- arguments; a web main is built and its page's path returned. Any other
-- definition has @it@ applied to the inputs (TypeScript expressions)
-- and the result printed (a React element is rendered to static
-- markup). With no inputs, @it@ itself is printed.
tsRun :: Config -> [Def] -> Text -> [Text] -> Text -> Int -> IO Outcome
tsRun cfg defs ref inputs stdin secs = withTs defs (Only ref) $ \ds _ ->
  case ds of
    [] -> pure (failed "nothing to run")
    d : _
      | isMain (defBlock d) -> do
          o <- tsCompile cfg defs (Only (defUuid d))
          case blockTsTarget (defBlock d) of
            Right Cli | outcomeOk o -> do
              let entry = cfgOutput cfg </> "_main" </> (T.unpack (defUuid d) <> ".ts")
              (ok, out) <- deno cfg secs "run" runPermissions (entry : map T.unpack inputs) (T.unpack stdin)
              pure (Outcome ok out)
            _ -> pure o
      | otherwise -> do
          _ <- writeOutputs cfg TypeScript ds
          let it = moduleNameFor (defUuid d) <> ".it"
              call
                | null inputs = it
                | otherwise = it <> "(" <> T.intercalate ", " ["(" <> i <> ")" | i <- inputs] <> ")"
          src <-
            writeHarness cfg "_run" d $
              harnessPrelude
                ++ importsFor ds
                ++ [ ""
                   , "const result: unknown = await (" <> call <> ");"
                   , "console.log(React.isValidElement(result) ? renderToStaticMarkup(result) : result);"
                   ]
          (ok, out) <- deno cfg secs "run" ("--check" : runPermissions) [src] (T.unpack stdin)
          pure (Outcome ok out)

--------------------------------------------------------------------------------

-- | A JavaScript string literal.
jsString :: Text -> Text
jsString t = "\"" <> T.concatMap esc t <> "\""
  where
    esc = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      c -> T.singleton c
