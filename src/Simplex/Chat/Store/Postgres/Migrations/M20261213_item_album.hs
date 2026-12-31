{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261213_item_album where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261213_item_album :: Text
m20261213_item_album =
  [r|
ALTER TABLE chat_items ADD COLUMN album_id BYTEA;
ALTER TABLE chat_items ADD COLUMN album_idx BIGINT;
ALTER TABLE chat_items ADD COLUMN album_size BIGINT;
|]

down_m20261213_item_album :: Text
down_m20261213_item_album =
  [r|
ALTER TABLE chat_items DROP COLUMN album_size;
ALTER TABLE chat_items DROP COLUMN album_idx;
ALTER TABLE chat_items DROP COLUMN album_id;
|]
