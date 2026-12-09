-- | SQLite storage: implementations (keyed by uuid + input hash) and a
-- mirror of the block metadata.
module Bleh.Db
  ( withDb
  , loadImpls
  , latestImpl
  , insertImpl
  , syncBlocks
  , BlockRow (..)
  ) where

import Control.Exception (bracket)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple

withDb :: FilePath -> (Connection -> IO a) -> IO a
withDb path act = bracket (open path) close $ \conn -> do
  execute_ conn "PRAGMA journal_mode=WAL"
  mapM_
    (execute_ conn)
    [ "CREATE TABLE IF NOT EXISTS implementations \
      \( uuid TEXT NOT NULL\
      \, input_hash TEXT NOT NULL\
      \, code TEXT NOT NULL\
      \, created_at TEXT NOT NULL\
      \, PRIMARY KEY (uuid, input_hash))"
    , "CREATE TABLE IF NOT EXISTS blocks \
      \( uuid TEXT PRIMARY KEY\
      \, position INTEGER NOT NULL\
      \, input_hash TEXT NOT NULL\
      \, output_hash TEXT\
      \, title TEXT NOT NULL\
      \, description TEXT NOT NULL\
      \, metadata TEXT NOT NULL)"
    ]
  withTransaction conn (act conn)

-- | (uuid, input hash) -> code
loadImpls :: Connection -> IO (Map (Text, Text) Text)
loadImpls conn = do
  rows <- query_ conn "SELECT uuid, input_hash, code FROM implementations"
  pure (Map.fromList [((u, h), c) | (u, h, c) <- rows])

-- | Most recent implementation of a uuid, regardless of input hash.
-- Returns (input hash, code).
latestImpl :: Connection -> Text -> IO (Maybe (Text, Text))
latestImpl conn u = do
  rows <-
    query
      conn
      "SELECT input_hash, code FROM implementations WHERE uuid = ? \
      \ORDER BY created_at DESC, rowid DESC LIMIT 1"
      (Only u)
  pure $ case rows of
    (r : _) -> Just r
    [] -> Nothing

insertImpl :: Connection -> Text -> Text -> Text -> IO ()
insertImpl conn u ih code = do
  now <- getCurrentTime
  execute
    conn
    "INSERT OR REPLACE INTO implementations (uuid, input_hash, code, created_at) \
    \VALUES (?, ?, ?, ?)"
    (u, ih, code, show now)

data BlockRow = BlockRow
  { brUuid :: Text
  , brPosition :: Int
  , brInputHash :: Text
  , brOutputHash :: Maybe Text
  , brTitle :: Text
  , brDesc :: Text
  , brMetadata :: Text
  }

syncBlocks :: Connection -> [BlockRow] -> IO ()
syncBlocks conn rows = do
  execute_ conn "DELETE FROM blocks"
  mapM_
    ( \BlockRow {..} ->
        execute
          conn
          "INSERT INTO blocks (uuid, position, input_hash, output_hash, title, description, metadata) \
          \VALUES (?, ?, ?, ?, ?, ?, ?)"
          (brUuid, brPosition, brInputHash, brOutputHash, brTitle, brDesc, brMetadata)
    )
    rows
