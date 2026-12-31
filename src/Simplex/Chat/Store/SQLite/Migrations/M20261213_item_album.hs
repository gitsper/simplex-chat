{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261213_item_album where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261213_item_album :: Query
m20261213_item_album =
  [sql|
ALTER TABLE chat_items ADD COLUMN album_id BLOB;
ALTER TABLE chat_items ADD COLUMN album_idx INTEGER;
ALTER TABLE chat_items ADD COLUMN album_size INTEGER;
|]

down_m20261213_item_album :: Query
down_m20261213_item_album =
  [sql|
ALTER TABLE chat_items DROP COLUMN album_size;
ALTER TABLE chat_items DROP COLUMN album_idx;
ALTER TABLE chat_items DROP COLUMN album_id;
|]
