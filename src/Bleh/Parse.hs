-- | Parsing and rendering of the block file format.
--
-- @
-- ---
-- key: value
-- key: first line
--   continuation line
-- ---
-- ...
-- @
--
-- * A line consisting only of @---@ separates blocks.
-- * Empty lines are ignored; lines starting with @#@ are comments.
-- * A line starting with whitespace continues the previous value
--   (one leading two-space indent is stripped).
-- * Keys may repeat.
module Bleh.Parse
  ( parseBlocks
  , renderBlocks
  , renderBlock
  ) where

import Bleh.Block
import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T

parseBlocks :: Text -> Either Text [Block]
parseBlocks src =
  filter (not . null . blockFields)
    <$> traverse parseChunk (chunks (zip [1 :: Int ..] (T.lines src)))
  where
    chunks ls = case break (isSep . snd) ls of
      (c, []) -> [c]
      (c, _ : rest) -> c : chunks rest
    isSep l = T.strip l == "---"

    parseChunk = fmap (Block . reverse) . go []

    go acc [] = Right acc
    go acc ((n, l) : rest)
      | T.null l = go acc rest
      | "#" `T.isPrefixOf` l = go acc rest
      | isSpace (T.head l) = case acc of
          (k, v) : acc' -> go ((k, v <> "\n" <> stripIndent l) : acc') rest
          []
            | T.null (T.strip l) -> go acc rest
            | otherwise -> Left (lineErr n "continuation line with no preceding key")
      | otherwise = case T.breakOn ":" l of
          (_, "") -> Left (lineErr n "expected `key: value'")
          (k, v)
            | T.null (T.strip k) -> Left (lineErr n "empty key")
            | otherwise -> go ((T.strip k, T.strip (T.drop 1 v)) : acc) rest

    stripIndent l
      | "  " `T.isPrefixOf` l = T.drop 2 l
      | otherwise = T.drop 1 l

    lineErr n msg = "line " <> T.pack (show n) <> ": " <> msg

renderBlocks :: [Block] -> Text
renderBlocks = T.concat . map renderBlock

renderBlock :: Block -> Text
renderBlock (Block fs) = T.unlines ("---" : map renderField fs)
  where
    renderField (k, v) = case T.splitOn "\n" v of
      (l : ls) | not (T.null v) -> T.intercalate "\n" ((k <> ": " <> l) : map ("  " <>) ls)
      _ -> k <> ":"
