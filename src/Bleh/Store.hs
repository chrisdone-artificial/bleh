-- | High level operations over the definitions file and the SQLite db.
--
-- Every operation re-reads the file (so hand edits are picked up),
-- assigns uuids to blocks lacking one, recomputes all hashes, and writes
-- the file and the db back if anything changed.
module Bleh.Store
  ( Config (..)
  , BlehError (..)
  , throwBleh
  , Def (..)
  , refresh
  , addDefinition
  , updateDefinition
  , implementDefinition
  , findDef
  , findByHash
  , searchDefs
  , latestImplementation
  , defToJson
  , defSummaryJson
  , DefSpec (..)
  , emptySpec
  , applySpec
  ) where

import Bleh.Block
import qualified Bleh.Db as Db
import Bleh.Glob
import Bleh.Graph
import Bleh.Parse
import Control.Exception (Exception, throwIO)
import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as T
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Database.SQLite.Simple (Connection)
import System.Directory (doesFileExist)

data Config = Config
  { cfgFile :: FilePath
  -- ^ The definitions file.
  , cfgDb :: FilePath
  -- ^ The SQLite database.
  , cfgOutput :: FilePath
  -- ^ Directory for generated code and build products.
  , cfgGhc :: FilePath
  -- ^ The ghc executable to use.
  , cfgDeno :: FilePath
  -- ^ The deno executable to use (TypeScript definitions).
  }
  deriving (Show)

newtype BlehError = BlehError Text
  deriving (Show)

instance Exception BlehError

throwBleh :: Text -> IO a
throwBleh = throwIO . BlehError

--------------------------------------------------------------------------------
-- Core load/modify/save cycle

readBlocks :: Config -> IO ([Block], Text)
readBlocks cfg = do
  exists <- doesFileExist (cfgFile cfg)
  if not exists
    then pure ([], "")
    else do
      src <- T.readFile (cfgFile cfg)
      case parseBlocks src of
        Left e -> throwBleh (T.pack (cfgFile cfg) <> ": " <> e)
        Right bs -> pure (bs, src)

ensureUuid :: Block -> IO Block
ensureUuid b = case blockUuid b of
  Just _ -> pure b
  Nothing -> do
    u <- UUID.toText <$> UUID.nextRandom
    pure (normalise (setField kUuid u b))

-- | Read the file, transform its blocks, recompute everything and save.
-- If the transformation or the hash computation fails, nothing is
-- written.
modifyWith :: Config -> Connection -> ([Block] -> IO ([Block], a)) -> IO ([Def], a)
modifyWith cfg conn f = do
  (blocks0, original) <- readBlocks cfg
  (blocks1, a) <- f blocks0
  blocks <- mapM ensureUuid blocks1
  impls <- Db.loadImpls conn
  defs <- either throwBleh pure (computeDefs impls blocks)
  let rendered = renderBlocks (map defBlock defs)
  when (rendered /= original) $ T.writeFile (cfgFile cfg) rendered
  Db.syncBlocks conn (zipWith toRow [0 ..] defs)
  pure (defs, a)
  where
    toRow i d =
      Db.BlockRow
        { brUuid = defUuid d
        , brPosition = i
        , brInputHash = defInputHash d
        , brOutputHash = defOutputHash d
        , brTitle = blockTitle (defBlock d)
        , brDesc = blockDesc (defBlock d)
        , brMetadata = jsonText (A.toJSON (map (\(k, v) -> [k, v]) (blockFields (defBlock d))))
        }

-- | Assign missing uuids, recompute hashes, rewrite the file and sync
-- the db.
refresh :: Config -> IO [Def]
refresh cfg = Db.withDb (cfgDb cfg) $ \conn -> fst <$> modifyWith cfg conn (pure . (,()))

--------------------------------------------------------------------------------
-- Definition specs (used by both the CLI and MCP)

-- | A partial description of a definition's metadata.
data DefSpec = DefSpec
  { specTitle :: Maybe Text
  , specDesc :: Maybe Text
  , specLang :: Maybe Text
  -- ^ system-lang: haskell or typescript.
  , specType :: Maybe Text
  -- ^ The type of @it@: hs-type or ts-type, by language.
  , specProps :: Maybe [Text]
  -- ^ Property checks: hs-property-check or ts-property-check, by language.
  , specMain :: Maybe Bool
  , specTarget :: Maybe Text
  -- ^ ts-target: web or cli.
  , specDeps :: Maybe [Text]
  , specExtra :: [(Text, [Text])]
  -- ^ Arbitrary other keys; each replaces all existing values of that key.
  -- An empty list deletes the key.
  }
  deriving (Show)

emptySpec :: DefSpec
emptySpec = DefSpec Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing []

-- | Apply a spec. The language is set first, so the type and properties
-- go to that language's keys. Several languages (a polyglot definition)
-- are separated by commas or @+@; their types and properties have no
-- single key, so they must be given as @hs-type@, @ts-type@,
-- @hs-property-check@ and @ts-property-check@ (spec extra).
applySpec :: DefSpec -> Block -> Either Text Block
applySpec DefSpec {..} b0 = do
  let b1 = maybe id (setFields kLang . splitLangs) specLang b0
  langs <- blockLangs b1
  -- For a single language; a polyglot spec with a type or properties is
  -- rejected below.
  let lang = case langs of
        (l : _) -> l
        [] -> Haskell
  case (langs, specType, specProps) of
    (_ : _ : _, Just _, _) -> Left "a polyglot definition has a type per language: give hs-type and ts-type as extra fields"
    (_ : _ : _, _, Just _) -> Left "a polyglot definition has properties per language: give hs-property-check and ts-property-check as extra fields"
    _ -> Right ()
  let steps =
        [maybe id (setField kTitle) specTitle]
          ++ [maybe id (setField kDesc) specDesc]
          ++ [maybe id (setField (typeKey lang)) specType]
          ++ [maybe id (replaceAll (propKey lang)) specProps]
          ++ [maybe id (\m -> if m then setField kMain "true" else deleteField kMain) specMain]
          ++ [maybe id (setField kTsTarget . T.toLower . T.strip) specTarget]
          ++ [maybe id (replaceAll kDep) specDeps]
          ++ [replaceAll k vs | (k, vs) <- specExtra, not (isHashKey k), k /= kUuid]
      b2 = foldr (.) id (reverse steps) b1
  _ <- blockTsTarget b2
  pure b2
  where
    replaceAll k [] = deleteField k
    replaceAll k vs = setFields k vs
    splitLangs =
      filter (not . T.null) . map (T.toLower . T.strip) . T.split (`elem` [',', '+'])

--------------------------------------------------------------------------------
-- Operations

addDefinition :: Config -> DefSpec -> IO Def
addDefinition cfg spec = Db.withDb (cfgDb cfg) $ \conn -> do
  u <- UUID.toText <$> UUID.nextRandom
  block <-
    either throwBleh (pure . normalise) . applySpec spec
      -- Every new definition states its language; the spec may change it.
      . setField kLang (langName Haskell)
      . setField kUuid u
      . setField kOutputHash ""
      . setField kInputHash ""
      $ emptyBlock
  (defs, ()) <- modifyWith cfg conn $ \bs -> pure (bs ++ [block], ())
  either throwBleh pure (findDef defs u)

updateDefinition :: Config -> Text -> DefSpec -> IO Def
updateDefinition cfg ref spec = Db.withDb (cfgDb cfg) $ \conn -> do
  (defs, u) <- modifyWith cfg conn $ \bs -> do
    u <- either throwBleh pure (resolveUuid bs ref)
    bs' <- traverse (\b -> if blockUuid b == Just u then either throwBleh pure (applySpec spec b) else pure b) bs
    pure (bs', u)
  either throwBleh pure (findDef defs u)

-- | Store an implementation for a definition. Any modules referenced by
-- the code that are not yet dependencies are added as @system-dep@
-- entries first (which changes the input hash), then the code is stored
-- against the resulting input hash.
--
-- If no code is given, the most recent implementation is re-used: this
-- re-approves an implementation that went stale because its metadata or
-- a dependency changed.
implementDefinition :: Config -> Text -> Maybe Text -> IO Def
implementDefinition cfg ref mcode = Db.withDb (cfgDb cfg) $ \conn -> do
  (defs, (u, code)) <- modifyWith cfg conn $ \bs -> do
    u <- either throwBleh pure (resolveUuid bs ref)
    code <- case mcode of
      Just c -> pure c
      Nothing ->
        Db.latestImpl conn u
          >>= maybe (throwBleh ("no previous implementation of " <> u)) (pure . snd)
    when (T.null (T.strip code)) $ throwBleh "empty implementation"
    let known = [x | Just x <- map blockUuid bs]
        refs = filter (/= u) (refsIn code)
        unknown = filter (`notElem` known) refs
    unless (null unknown) $
      throwBleh ("code references unknown definitions: " <> T.intercalate ", " unknown)
    let addDeps b =
          let missing = filter (`notElem` metadataDeps b) refs
           in foldl (flip (addField kDep)) b missing
    pure (map (\b -> if blockUuid b == Just u then addDeps b else b) bs, (u, code))
  def <- either throwBleh pure (findDef defs u)
  Db.insertImpl conn u (defInputHash def) code
  (defs', ()) <- modifyWith cfg conn (pure . (,()))
  either throwBleh pure (findDef defs' u)

latestImplementation :: Config -> Text -> IO (Maybe (Text, Text))
latestImplementation cfg u = Db.withDb (cfgDb cfg) $ \conn -> Db.latestImpl conn u

--------------------------------------------------------------------------------
-- Lookup

-- | Resolve a uuid or unique uuid prefix.
resolveUuid :: [Block] -> Text -> Either Text Text
resolveUuid bs ref =
  case filter (T.isPrefixOf r) [u | Just u <- map blockUuid bs] of
    [u] -> Right u
    [] -> Left ("no definition with uuid " <> ref)
    us
      | r `elem` us -> Right r
      | otherwise -> Left ("ambiguous uuid prefix " <> ref)
  where
    r = T.toLower (T.strip ref)

findDef :: [Def] -> Text -> Either Text Def
findDef defs ref = do
  u <- resolveUuid (map defBlock defs) ref
  maybe (Left ("no definition with uuid " <> ref)) Right (find ((== u) . defUuid) defs)

-- | Find by output hash (or unique prefix of one). Falls back to input
-- hash.
findByHash :: [Def] -> Text -> Either Text Def
findByHash defs ref =
  case filter (matches . defOutputHash) defs of
    [d] -> Right d
    [] -> case filter (matches . Just . defInputHash) defs of
      [d] -> Right d
      [] -> Left ("no definition with hash " <> ref)
      _ -> Left ("ambiguous hash prefix " <> ref)
    _ -> Left ("ambiguous hash prefix " <> ref)
  where
    r = T.toLower (T.strip ref)
    matches = maybe False (T.isPrefixOf r)

-- | Glob over title and description.
searchDefs :: [Def] -> Text -> [Def]
searchDefs defs pat =
  [ d
  | d <- defs
  , let b = defBlock d
  , T.null (T.strip pat)
      || searchMatch pat (blockTitle b)
      || searchMatch pat (blockDesc b)
  ]

--------------------------------------------------------------------------------
-- JSON views

defSummaryJson :: Def -> Value
defSummaryJson d =
  object
    [ "uuid" .= defUuid d
    , "module" .= moduleNameFor (defUuid d)
    , "languages" .= map langName (defLangs d)
    , "title" .= blockTitle (defBlock d)
    , "description" .= blockDesc (defBlock d)
    , "type" .= typesJson d
    , "main" .= isMain (defBlock d)
    , "implemented" .= isJust (defCode d)
    , "output_hash" .= defOutputHash d
    ]

-- | Full view. The optional stale implementation is the most recent code
-- stored for an older input hash; it is only shown when there's no
-- current implementation.
defToJson :: Maybe (Text, Text) -> Def -> Value
defToJson stale d =
  object
    [ "uuid" .= defUuid d
    , "module" .= moduleNameFor (defUuid d)
    , "languages" .= map langName (defLangs d)
    , "title" .= blockTitle b
    , "description" .= blockDesc b
    , "type" .= typesJson d
    , "main" .= isMain b
    , "target" .= case (defLangs d, isMain b) of
        ([TypeScript], True) -> Just (either (const "?") tsTargetName (blockTsTarget b))
        _ -> Nothing
    , "property_checks" .= case defLangs d of
        [l] -> A.toJSON (fieldsOf (propKey l) b)
        ls -> object [K.fromText (langName l) .= fieldsOf (propKey l) b | l <- ls]
    , "dependencies" .= defDeps d
    , "input_hash" .= defInputHash d
    , "output_hash" .= defOutputHash d
    , "implemented" .= isJust (defCode d)
    , "code" .= defCode d
    , "stale_code" .= case (defCode d, stale) of
        (Nothing, Just (ih, c)) | ih /= defInputHash d -> Just c
        _ -> Nothing
    , "metadata" .= map (\(k, v) -> object ["key" .= k, "value" .= v]) (blockFields b)
    ]
  where
    b = defBlock d

-- | The type of @it@: text for one language, by language for a polyglot
-- definition.
typesJson :: Def -> Value
typesJson d = case defLangs d of
  [l] -> A.toJSON (field (typeKey l) (defBlock d))
  ls -> object [K.fromText (langName l) .= field (typeKey l) (defBlock d) | l <- ls]

tsTargetName :: TsTarget -> Text
tsTargetName = \case
  Web -> "web"
  Cli -> "cli"

jsonText :: Value -> Text
jsonText = TE.decodeUtf8 . BL.toStrict . A.encode
