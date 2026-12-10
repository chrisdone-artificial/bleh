-- | A block is an ordered list of key/value pairs describing a single
-- Haskell definition. Keys may repeat (e.g. @hs-property-check@).
module Bleh.Block
  ( Block (..)
  , emptyBlock
    -- * Well-known keys
  , kInputHash, kOutputHash, kUuid, kMain, kDep
  , kType, kProp, kTitle, kDesc
  , kLang, kTsType, kTsProp, kTsTarget
  , isHashKey
    -- * Languages
  , Lang (..)
  , langName
  , blockLangs
  , isPolyglot
  , typeKey
  , propKey
  , TsTarget (..)
  , blockTsTarget
    -- * Access
  , field
  , fieldsOf
  , setField
  , setFields
  , addField
  , deleteField
  , blockUuid
  , blockTitle
  , blockDesc
  , isMain
  , normalise
  ) where

import Data.List (partition)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

newtype Block = Block {blockFields :: [(Text, Text)]}
  deriving (Eq, Show)

emptyBlock :: Block
emptyBlock = Block []

kInputHash, kOutputHash, kUuid, kMain, kDep, kType, kProp, kTitle, kDesc :: Text
kInputHash = "system-input-hash"
kOutputHash = "system-output-hash"
kUuid = "system-uuid"
kMain = "system-main"
kDep = "system-dep"
kType = "hs-type"
kProp = "hs-property-check"
kTitle = "meta-title"
kDesc = "meta-desc"

kLang, kTsType, kTsProp, kTsTarget :: Text
kLang = "system-lang"
kTsType = "ts-type"
kTsProp = "ts-property-check"
kTsTarget = "ts-target"

-- | The language a definition is implemented in.
data Lang = Haskell | TypeScript
  deriving (Eq, Ord, Show, Enum, Bounded)

langName :: Lang -> Text
langName = \case
  Haskell -> "haskell"
  TypeScript -> "typescript"

-- | The block's languages: one per @system-lang@ entry, in order without
-- repeats (default haskell). Unknown values are an error. A block with
-- more than one language is /polyglot/: its implementation is a single
-- expression that must be valid in every one of them.
blockLangs :: Block -> Either Text [Lang]
blockLangs b = do
  langs <- traverse parseLang (filter (not . T.null) (map (T.toLower . T.strip) (fieldsOf kLang b)))
  pure $ if null langs then [Haskell] else nubOrd langs
  where
    parseLang v
      | v `elem` ["haskell", "hs"] = Right Haskell
      | v `elem` ["typescript", "ts"] = Right TypeScript
      | otherwise = Left ("unknown system-lang: " <> v <> " (expected haskell or typescript)")
    nubOrd = foldr (\x acc -> x : filter (/= x) acc) []

-- | Does the block have more than one language?
isPolyglot :: Block -> Bool
isPolyglot = either (const False) ((> 1) . length) . blockLangs

-- | The key holding the type of @it@ for a language.
typeKey :: Lang -> Text
typeKey = \case
  Haskell -> kType
  TypeScript -> kTsType

-- | The key holding property checks for a language.
propKey :: Lang -> Text
propKey = \case
  Haskell -> kProp
  TypeScript -> kTsProp

-- | What a TypeScript main definition builds to.
data TsTarget
  = Web
  -- ^ @it@ is a React component, rendered into a static HTML page.
  | Cli
  -- ^ @it@ takes the command line arguments and is run by deno.
  deriving (Eq, Show)

-- | The block's @ts-target@ (default web).
blockTsTarget :: Block -> Either Text TsTarget
blockTsTarget b = case T.toLower . T.strip <$> field kTsTarget b of
  Nothing -> Right Web
  Just "" -> Right Web
  Just "web" -> Right Web
  Just "cli" -> Right Cli
  Just v -> Left ("unknown ts-target: " <> v <> " (expected web or cli)")

-- | Keys computed by the system; never part of the input hash.
isHashKey :: Text -> Bool
isHashKey k = k == kInputHash || k == kOutputHash

-- | First value for a key.
field :: Text -> Block -> Maybe Text
field k = listToMaybe . fieldsOf k

-- | All values for a key, in order.
fieldsOf :: Text -> Block -> [Text]
fieldsOf k (Block fs) = [v | (k', v) <- fs, k' == k]

-- | Set a single-valued key: replaces the first occurrence (dropping any
-- others) or appends.
setField :: Text -> Text -> Block -> Block
setField k v = setFields k [v]

-- | Replace all values of a key. The new values go where the first old
-- occurrence was, or at the end if the key was absent.
setFields :: Text -> [Text] -> Block -> Block
setFields k vs (Block fs) =
  case break ((== k) . fst) fs of
    (before, _ : after) -> Block (before ++ map (k,) vs ++ filter ((/= k) . fst) after)
    (_, []) -> Block (fs ++ map (k,) vs)

addField :: Text -> Text -> Block -> Block
addField k v (Block fs) = Block (fs ++ [(k, v)])

deleteField :: Text -> Block -> Block
deleteField k (Block fs) = Block (filter ((/= k) . fst) fs)

blockUuid :: Block -> Maybe Text
blockUuid b = case T.strip <$> field kUuid b of
  Just u | not (T.null u) -> Just u
  _ -> Nothing

blockTitle :: Block -> Text
blockTitle = fromMaybe "" . field kTitle

blockDesc :: Block -> Text
blockDesc = fromMaybe "" . field kDesc

isMain :: Block -> Bool
isMain b = case T.toLower . T.strip <$> field kMain b of
  Just v -> v `elem` ["true", "yes", "1"]
  Nothing -> False

-- | Canonical field order: system hash/uuid keys first (as in the
-- documented format), then everything else in its original order.
normalise :: Block -> Block
normalise (Block fs) =
  let (sys, rest) = partition ((`elem` [kInputHash, kOutputHash, kUuid]) . fst) fs
      pick k = take 1 [kv | kv@(k', _) <- sys, k' == k]
   in Block (pick kInputHash ++ pick kOutputHash ++ pick kUuid ++ rest)
