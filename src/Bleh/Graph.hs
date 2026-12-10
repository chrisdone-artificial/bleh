-- | Dependency discovery and the Merkle hashing of the definition graph.
module Bleh.Graph
  ( moduleNameFor
  , refsIn
  , metadataDeps
  , Def (..)
  , defSource
  , computeDefs
  ) where

import Bleh.Block
import Bleh.Codegen (moduleNameFor, renderModule)
import Bleh.Hash
import Data.Char (isHexDigit)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (nub, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | All uuids referenced as @M_xxxxxxxx_xxxx_xxxx_xxxx_xxxxxxxxxxxx@ in
-- some text.
refsIn :: Text -> [Text]
refsIn = nub . mapMaybe (parseRef . T.drop 2 . snd) . T.breakOnAll "M_"
  where
    parseRef t =
      let cand = T.take 36 t
          groups = T.splitOn "_" cand
       in if map T.length groups == [8, 4, 4, 4, 12] && all (T.all isHexDigit) groups
            then Just (T.toLower (T.intercalate "-" groups))
            else Nothing

-- | Dependencies declared by a block's metadata: explicit @system-dep@
-- entries plus any module references in other values.
metadataDeps :: Block -> [Text]
metadataDeps b@(Block fs) =
  filter (\d -> Just d /= blockUuid b) $
    nub $
      map T.strip (fieldsOf kDep b)
        ++ concat [refsIn v | (k, v) <- fs, not (isHashKey k), k /= kUuid, k /= kDep]

data Def = Def
  { defBlock :: Block
  -- ^ The block with hashes filled in and fields normalised.
  , defUuid :: Text
  , defInputHash :: Text
  , defOutputHash :: Maybe Text
  -- ^ sha256 of the generated module source, if implemented. (Polyglot:
  -- of every language's source.)
  , defDeps :: [Text]
  , defLangs :: [Lang]
  -- ^ One language, or several for a polyglot definition.
  , defCode :: Maybe Text
  -- ^ The implementation matching the current input hash.
  , defSources :: [(Lang, Text)]
  -- ^ The full generated module source in each language (empty if not
  -- implemented).
  }
  deriving (Show)

-- | The generated module source in one language.
defSource :: Lang -> Def -> Maybe Text
defSource lang = lookup lang . defSources

-- | Compute hashes for all blocks, in dependency order.
--
-- * input hash = sha256 over all metadata (except the hash fields) and the
--   uuid + output hash of each dependency.
-- * output hash = sha256 of the generated module source for the
--   implementation stored against (uuid, input hash), if any. A polyglot
--   definition's covers its source in each language.
-- * a dependency must support every language of the definitions that
--   depend on it, and a polyglot definition can't be the system-main.
--
-- Every block must already have a uuid.
computeDefs :: Map (Text, Text) Text -> [Block] -> Either Text [Def]
computeDefs impls blocks = do
  uuids <- traverse needUuid blocks
  case [u | (u, n) <- Map.toList (Map.fromListWith (+) [(u, 1 :: Int) | u <- uuids]), n > 1] of
    [] -> pure ()
    dups -> Left ("duplicate system-uuid: " <> T.intercalate ", " dups)
  langs <- traverse (\b -> either (\e -> Left (blockTitle b <> ": " <> e)) Right (blockLangs b)) blocks
  let byUuid = Map.fromList (zip uuids blocks)
      langOf = Map.fromList (zip uuids langs)
      depsOf = Map.fromList [(u, metadataDeps b) | (u, b) <- zip uuids blocks]
  case [(u, d) | (u, ds) <- Map.toList depsOf, d <- ds, not (Map.member d byUuid)] of
    [] -> pure ()
    bad ->
      Left $
        "unknown dependencies: "
          <> T.intercalate ", " [u <> " -> " <> d | (u, d) <- bad]
  case [ (u, d)
       | (u, ds) <- Map.toList depsOf
       , d <- ds
       , not (all (`elem` langOf Map.! d) (langOf Map.! u))
       ] of
    [] -> pure ()
    bad ->
      Left $
        "a dependency must support every language of the definition using it: "
          <> T.intercalate
            ", "
            [ u <> " (" <> names (langOf Map.! u) <> ") -> " <> d <> " (" <> names (langOf Map.! d) <> ")"
            | (u, d) <- bad
            ]
  case [u | (u, b) <- zip uuids blocks, isMain b, length (langOf Map.! u) > 1] of
    [] -> pure ()
    bad -> Left ("a polyglot definition can't be the system-main: " <> T.intercalate ", " bad)
  let sccs = stronglyConnComp [(u, u, depsOf Map.! u) | u <- uuids]
  order <- traverse acyclic sccs
  let done = foldl (step byUuid langOf depsOf) Map.empty order
  pure [done Map.! u | u <- uuids]
  where
    names = T.intercalate "+" . map langName
    needUuid b = maybe (Left ("block without system-uuid: " <> blockTitle b)) Right (blockUuid b)
    acyclic = \case
      AcyclicSCC u -> Right u
      CyclicSCC us -> Left ("dependency cycle: " <> T.intercalate " -> " us)

    step byUuid langOf depsOf acc u =
      let b = byUuid Map.! u
          langs = langOf Map.! u
          deps = sort (depsOf Map.! u)
          depOut d = fromMaybe "" (defOutputHash (acc Map.! d))
          ih = inputHash b [(d, depOut d) | d <- deps]
          code = Map.lookup (u, ih) impls
          srcs = case code of
            Nothing -> []
            Just c -> [(l, renderModule l (moduleNameFor u) [(d, depOut d) | d <- deps] b c) | l <- langs]
          oh = case srcs of
            [] -> Nothing
            [(_, src)] -> Just (sha256Hex src)
            _ -> Just (sha256Hex (T.concat [langName l <> "\0" <> src <> "\0" | (l, src) <- srcs]))
          b' =
            normalise
              . setField kOutputHash (fromMaybe "" oh)
              . setField kInputHash ih
              $ b
       in Map.insert u (Def b' u ih oh deps langs code srcs) acc

inputHash :: Block -> [(Text, Text)] -> Text
inputHash (Block fs) deps =
  sha256Hex . T.concat $
    [k <> "\0" <> v <> "\n" | (k, v) <- sortOn fst fs, not (isHashKey k)]
      ++ ["dep\0" <> d <> "\0" <> h <> "\n" | (d, h) <- deps]
