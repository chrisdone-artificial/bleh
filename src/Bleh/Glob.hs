-- | Tiny case-insensitive glob matcher supporting @*@ and @?@.
module Bleh.Glob (globMatch, searchMatch) where

import Data.Text (Text)
import qualified Data.Text as T

globMatch :: Text -> Text -> Bool
globMatch pat str = go (T.unpack (T.toLower pat)) (T.unpack (T.toLower str))
  where
    go [] [] = True
    go ('*' : ps) s = go ps s || case s of
      _ : s' -> go ('*' : ps) s'
      [] -> False
    go ('?' : ps) (_ : s) = go ps s
    go (p : ps) (c : s) = p == c && go ps s
    go _ _ = False

-- | A pattern without any glob characters is treated as a substring
-- search (@*pat*@).
searchMatch :: Text -> Text -> Bool
searchMatch pat
  | T.any (`elem` ['*', '?']) pat = globMatch pat
  | otherwise = globMatch ("*" <> pat <> "*")
