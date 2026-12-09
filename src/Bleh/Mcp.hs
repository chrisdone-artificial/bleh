-- | A Model Context Protocol server over stdio (newline-delimited
-- JSON-RPC 2.0), exposing the definition store and GHC operations as
-- tools.
module Bleh.Mcp
  ( serveMcp
  , tools
  , callTool
  ) where

import Bleh.Ghc
import Bleh.Store
import Control.Exception (SomeException, displayException, fromException, try)
import Control.Monad (unless)
import Data.Aeson (Object, Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Encode.Pretty as AP
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.IO

serveMcp :: Config -> IO ()
serveMcp cfg = do
  hSetBuffering stdout LineBuffering
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hPutStrLn stderr "bleh mcp: listening on stdio"
  let loop = do
        eof <- hIsEOF stdin
        unless eof $ do
          line <- B8.hGetLine stdin
          case A.eitherDecodeStrict line of
            Left e
              | B8.null (B8.strip line) -> pure ()
              | otherwise -> send (errorResponse Null (-32700) ("parse error: " <> T.pack e))
            Right (Object msg) -> handle msg >>= maybe (pure ()) send
            Right _ -> send (errorResponse Null (-32600) "invalid request")
          loop
  loop
  where
    send v = do
      BL.hPut stdout (A.encode v <> "\n")
      hFlush stdout

    handle :: Object -> IO (Maybe Value)
    handle msg = case (KM.lookup "method" msg, KM.lookup "id" msg) of
      (Just (String method), Just rid) -> Just <$> request rid method (params msg)
      (Just (String _), Nothing) -> pure Nothing -- notification
      (Nothing, _) -> pure Nothing -- a response to us; ignore
      _ -> pure (Just (errorResponse Null (-32600) "invalid request"))

    params msg = case KM.lookup "params" msg of
      Just (Object o) -> o
      _ -> KM.empty

    request rid method ps = case method of
      "initialize" ->
        pure . result rid $
          object
            [ "protocolVersion" .= fromMaybe (String "2025-06-18") (KM.lookup "protocolVersion" ps)
            , "capabilities" .= object ["tools" .= object []]
            , "serverInfo" .= object ["name" .= ("bleh" :: Text), "version" .= ("0.1.0" :: Text)]
            , "instructions" .= instructions
            ]
      "ping" -> pure (result rid (object []))
      "tools/list" -> pure (result rid (object ["tools" .= tools]))
      "tools/call" -> do
        let name = case KM.lookup "name" ps of
              Just (String n) -> n
              _ -> ""
            args = case KM.lookup "arguments" ps of
              Just (Object o) -> o
              _ -> KM.empty
        hPutStrLn stderr ("bleh mcp: tool " <> T.unpack name)
        (ok, txt) <- callTool cfg name args
        pure . result rid $
          object
            [ "content" .= [object ["type" .= ("text" :: Text), "text" .= truncateText txt]]
            , "isError" .= not ok
            ]
      _ -> pure (errorResponse rid (-32601) ("method not found: " <> method))

result :: Value -> Value -> Value
result rid r = object ["jsonrpc" .= ("2.0" :: Text), "id" .= rid, "result" .= r]

errorResponse :: Value -> Int -> Text -> Value
errorResponse rid code msg =
  object
    [ "jsonrpc" .= ("2.0" :: Text)
    , "id" .= rid
    , "error" .= object ["code" .= code, "message" .= msg]
    ]

truncateText :: Text -> Text
truncateText t
  | T.length t > limit = T.take limit t <> "\n... (truncated)"
  | otherwise = t
  where
    limit = 40000

instructions :: Text
instructions =
  T.unlines
    [ "bleh stores Haskell definitions as metadata only (title, description, type, QuickCheck properties)."
    , "You implement definitions on demand with implement-definition; code is stored in SQLite keyed by the definition's input hash."
    , "Each definition becomes a module M_<uuid with underscores> exporting `it`. Implementation code is the module body:"
    , "it must define `it` (the type signature is generated from hs-type unless you write `it :: ...` yourself),"
    , "may include `import` lines and LANGUAGE pragmas, and refers to other definitions as M_<uuid>.it."
    , "Referenced definitions are added as dependencies automatically. When a definition's metadata or a dependency's"
    , "implementation changes, its input hash changes and it must be re-implemented (or re-approved by calling"
    , "implement-definition without code). For the system-main definition, `it` is the IO () action run as main."
    , "Workflow: search / lookup-uuid -> implement-definition -> hs-type-check -> hs-property-check -> hs-compile / hs-run."
    ]

--------------------------------------------------------------------------------
-- Tool definitions

tools :: [Value]
tools =
  [ tool "add-definition" "Add a new definition (metadata only). Returns the definition with its new uuid." $
      specProps []
  , tool "update-definition" "Update a definition's metadata. Only the given fields change; property_checks and dependencies replace the existing lists." $
      specProps ["uuid"]
  , tool
      "implement-definition"
      "Store the Haskell implementation of a definition (module body defining `it`). Omit code to re-approve the most recent implementation after the definition's inputs changed."
      $ schema
        [ ("uuid", str "uuid (or unique prefix) of the definition")
        , ("code", str "module body: optional imports, then a definition of `it` and any helpers")
        ]
        ["uuid"]
  , tool "search" "Search definitions by glob over title and description (case-insensitive; no wildcards means substring). Empty pattern lists everything." $
      schema [("pattern", str "glob, e.g. \"sort*\"")] []
  , tool "lookup-uuid" "Get all metadata (and implementation, if any) of a definition by uuid or unique uuid prefix." $
      schema [("uuid", str "uuid or unique prefix")] ["uuid"]
  , tool "lookup-hash" "Get all metadata of a definition by output hash (or input hash), or a unique prefix of one." $
      schema [("hash", str "sha256 hash or unique prefix")] ["hash"]
  , tool "hs-type-check" "Type check one definition (with its dependencies) or the whole set." selectionSchema
  , tool "hs-property-check" "Run the QuickCheck hs-property-check properties of one definition or the whole set. Each property is a function applied to the definition's `it`; type variables default to Integer." selectionSchema
  , tool "hs-compile" "Compile one definition (with its dependencies) or the whole set. If the selection contains the system-main definition an executable is produced under output/bin/<uuid>." selectionSchema
  , tool
      "hs-run"
      "Run a definition by uuid or output hash. For the system-main definition, inputs are command line arguments. Otherwise `it` is applied to the inputs (Haskell expressions) and the result is printed with show."
      $ schema
        [ ("uuid", str "uuid or unique prefix (give this or hash)")
        , ("hash", str "output hash or unique prefix (give this or uuid)")
        , ("inputs", arr "arguments: Haskell expressions, or argv strings for a main definition")
        , ("stdin", str "standard input for the process")
        , ("timeout_seconds", object ["type" .= ("integer" :: Text), "description" .= ("default 30" :: Text)])
        ]
        []
  ]
  where
    tool :: Text -> Text -> Value -> Value
    tool name desc sch = object ["name" .= name, "description" .= desc, "inputSchema" .= sch]
    selectionSchema =
      schema [("uuid", str "uuid or unique prefix of a single definition; omit for the whole set")] []
    specProps req =
      schema
        ( [("uuid", str "uuid or unique prefix of the definition") | not (null req)]
            ++ [ ("title", str "meta-title")
               , ("description", str "meta-desc")
               , ("type", str "hs-type: the Haskell type of `it`, e.g. \"Ord a => [a] -> [a]\"")
               , ("property_checks", arr "hs-property-check entries: functions taking `it` first, e.g. \"\\\\f xs -> length (f xs) == length xs\"")
               , ("main", object ["type" .= ("boolean" :: Text), "description" .= ("system-main: this definition is the program's main (it :: IO ())" :: Text)])
               , ("dependencies", arr "uuids of definitions this one depends on (system-dep)")
               , ("extra", object ["type" .= ("object" :: Text), "description" .= ("other metadata keys; values are strings or arrays of strings; an empty array deletes the key" :: Text)])
               ]
        )
        req

schema :: [(Text, Value)] -> [Text] -> Value
schema props req =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= object [K.fromText k .= v | (k, v) <- props]
    , "required" .= req
    ]

str :: Text -> Value
str d = object ["type" .= ("string" :: Text), "description" .= d]

arr :: Text -> Value
arr d = object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= d]

--------------------------------------------------------------------------------
-- Tool dispatch

-- | Run a tool, returning (success, text).
callTool :: Config -> Text -> Object -> IO (Bool, Text)
callTool cfg name args = do
  r <- try (dispatch cfg name args)
  pure $ case r of
    Right x -> x
    Left (e :: SomeException) -> case fromException e of
      Just (BlehError m) -> (False, m)
      Nothing -> (False, T.pack (displayException e))

dispatch :: Config -> Text -> Object -> IO (Bool, Text)
dispatch cfg name args = case name of
  "add-definition" -> do
    spec <- specFromArgs args
    d <- addDefinition cfg spec
    full d
  "update-definition" -> do
    u <- required "uuid"
    spec <- specFromArgs args
    d <- updateDefinition cfg u spec
    full d
  "implement-definition" -> do
    u <- required "uuid"
    d <- implementDefinition cfg u (textArg "code")
    full d
  "search" -> do
    defs <- refresh cfg
    let found = searchDefs defs (fromMaybe "" (textArg "pattern"))
    pure (True, pretty (map defSummaryJson found))
  "lookup-uuid" -> do
    u <- required "uuid"
    defs <- refresh cfg
    either throwBleh full (findDef defs u)
  "lookup-hash" -> do
    h <- required "hash"
    defs <- refresh cfg
    either throwBleh full (findByHash defs h)
  "hs-type-check" -> ghcOp typeCheck
  "hs-property-check" -> ghcOp propertyCheck
  "hs-compile" -> ghcOp compileDefs
  "hs-run" -> do
    defs <- refresh cfg
    ref <- case (textArg "uuid", textArg "hash") of
      (Just u, _) -> pure u
      (Nothing, Just h) -> either throwBleh (pure . defUuid) (findByHash defs h)
      _ -> throwBleh "give uuid or hash"
    let secs = case KM.lookup "timeout_seconds" args of
          Just (Number n) -> fromMaybe 30 (toBoundedInteger n)
          _ -> 30
    o <- runDef cfg defs ref (fromMaybe [] (textsArg "inputs")) (fromMaybe "" (textArg "stdin")) secs
    pure (outcomeOk o, outcomeReport o)
  _ -> throwBleh ("unknown tool: " <> name)
  where
    full d = do
      stale <- latestImplementation cfg (defUuid d)
      pure (True, pretty (defToJson stale d))
    ghcOp op = do
      defs <- refresh cfg
      let sel = maybe Everything Only (textArg "uuid")
      o <- op cfg defs sel
      pure (outcomeOk o, outcomeReport o)
    textArg k = textArgOf args k
    textsArg k = textsArgOf args k
    required k = maybe (throwBleh ("missing argument: " <> k)) pure (textArg k)

textArgOf :: Object -> Text -> Maybe Text
textArgOf args k = case KM.lookup (K.fromText k) args of
  Just (String s) | not (T.null s) -> Just s
  _ -> Nothing

textsArgOf :: Object -> Text -> Maybe [Text]
textsArgOf args k = case KM.lookup (K.fromText k) args of
  Just (Array xs) -> Just [s | String s <- V.toList xs]
  Just (String s) -> Just [s]
  _ -> Nothing

specFromArgs :: Object -> IO DefSpec
specFromArgs args = do
  extra <- case KM.lookup "extra" args of
    Just (Object o) -> traverse extraField (KM.toList o)
    Just Null -> pure []
    Nothing -> pure []
    Just _ -> throwBleh "extra must be an object"
  pure
    DefSpec
      { specTitle = textArgOf args "title"
      , specDesc = textArgOf args "description"
      , specType = textArgOf args "type"
      , specProps = textsArgOf args "property_checks"
      , specMain = case KM.lookup "main" args of
          Just (Bool b) -> Just b
          _ -> Nothing
      , specDeps = textsArgOf args "dependencies"
      , specExtra = extra
      }
  where
    extraField (k, v) = case v of
      String s -> pure (K.toText k, [s])
      Array xs -> pure (K.toText k, [s | String s <- V.toList xs])
      _ -> throwBleh ("extra." <> K.toText k <> " must be a string or array of strings")

pretty :: A.ToJSON a => a -> Text
pretty = TE.decodeUtf8 . BL.toStrict . AP.encodePretty
