{-# LANGUAGE CPP #-}

module Simplex.Chat.Store
  ( DBStore,
    StoreError (..),
    ChatLockEntity (..),
    UserMsgReceiptSettings (..),
    UserContactLink (..),
    GroupLinkInfo (..),
    AddressSettings (..),
    AutoAccept (..),
    createChatStore,
    migrations, -- used in tests
    withTransaction,
  )
where

import Simplex.Chat.Store.Profiles
import Simplex.Chat.Store.Shared
import Simplex.Messaging.Agent.Store.Common (DBStore (..), withTransaction)
import Simplex.Messaging.Agent.Store.Interface (DBOpts, createDBStore)
import Simplex.Messaging.Agent.Store.Shared (MigrationConfig, MigrationError)
#if defined(dbPostgres)
import Simplex.Chat.Store.Postgres.Migrations
#else
import Simplex.Chat.Devices.Store (migrateDeviceSchema)
import Simplex.Chat.Store.SQLite.Migrations
#endif

-- The table of the other devices of the user has its own list of migrations, after the main list.
createChatStore :: DBOpts -> MigrationConfig -> IO (Either MigrationError DBStore)
#if defined(dbPostgres)
createChatStore dbCreateOpts = createDBStore dbCreateOpts migrations
#else
createChatStore dbCreateOpts cfg =
  createDBStore dbCreateOpts migrations cfg
    >>= either (pure . Left) (migrateDeviceSchema dbCreateOpts cfg)
#endif
