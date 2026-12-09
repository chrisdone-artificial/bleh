module Bleh.Hash (sha256Hex) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as B16
import Data.Text (Text)
import qualified Data.Text.Encoding as TE

sha256Hex :: Text -> Text
sha256Hex = TE.decodeUtf8 . B16.encode . SHA256.hash . TE.encodeUtf8
