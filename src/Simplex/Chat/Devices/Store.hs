{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The table of the other devices of the user.
--
-- It lives in the chat database but has its own list of migrations, recorded in its own table: the main list is
-- compared with the database by position, so a migration added to it here would fail on a database where a later
-- upstream migration was applied first, and the other way round. The table has no foreign keys to the main schema.
-- There is no such table in a PostgreSQL chat database yet: there the devices are not supported.
module Simplex.Chat.Devices.Store
  ( devicesSupported,
#if !defined(dbPostgres)
    deviceMigrations,
    migrateDeviceSchema,
#endif
    createDevice,
    getDevice,
    getUserDevices,
    getUserDevice,
    updateDeviceStatus,
    setDeviceName,
    setDeviceLocalVerified,
    setDevicePeerVerified,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Simplex.Chat.Devices.Types
import Simplex.Chat.Store.Profiles (getUser)
import Simplex.Chat.Store.Shared (StoreError (..), insertedRowId)
import Simplex.Chat.Types (AgentConnId, User (..))
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Agent.Store.AgentStore (firstRow, maybeFirstRow)
import Simplex.Messaging.Agent.Store.DB (BoolInt (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..), Query)
#else
import Control.Exception (onException)
import Data.Functor (($>))
import qualified Data.Text as T
import Database.SQLite.Simple (Only (..), Query)
import Simplex.Messaging.Agent.Store.Shared (Migration (..), MigrationConfig (..), MigrationError)
import Simplex.Messaging.Agent.Store.SQLite (closeDBStore, migrateDBSchema)
import Simplex.Messaging.Agent.Store.SQLite.Common (DBOpts (..), DBStore)
#endif

devicesSupported :: Bool
#if defined(dbPostgres)
devicesSupported = False
#else
devicesSupported = True

-- | The list of device migrations in ascending order by date
deviceMigrations :: [Migration]
deviceMigrations = [Migration {name = "d20261215_devices", up = d20261215_devices, down = Just down_d20261215_devices}]

d20261215_devices :: Text
d20261215_devices =
  T.unlines
    [ "CREATE TABLE devices(",
      "  device_id INTEGER PRIMARY KEY AUTOINCREMENT,",
      "  user_id INTEGER NOT NULL,",
      "  agent_conn_id BLOB NOT NULL UNIQUE,",
      "  device_name TEXT NOT NULL DEFAULT '',",
      "  device_status TEXT NOT NULL,",
      "  local_verified INTEGER NOT NULL DEFAULT 0,",
      "  peer_verified INTEGER NOT NULL DEFAULT 0,",
      "  created_at TEXT NOT NULL,",
      "  updated_at TEXT NOT NULL",
      ") STRICT;",
      "CREATE INDEX idx_devices_user_id ON devices(user_id);"
    ]

down_d20261215_devices :: Text
down_d20261215_devices =
  T.unlines
    [ "DROP INDEX idx_devices_user_id;",
      "DROP TABLE devices;"
    ]

-- | Runs the device migrations on a store that has the main schema. Closes the store on error.
-- No backup and no vacuum here: both belong to the main list.
migrateDeviceSchema :: DBOpts -> MigrationConfig -> DBStore -> IO (Either MigrationError DBStore)
migrateDeviceSchema opts MigrationConfig {confirm} st = do
  r <- migrateDBSchema st opts {vacuum = False} (Just "device_migrations") deviceMigrations (MigrationConfig confirm Nothing) `onException` closeDBStore st
  case r of
    Right () -> pure $ Right st
    Left e -> closeDBStore st $> Left e
#endif

type DeviceRow = (Int64, AgentConnId, Text, DeviceStatus, BoolInt, BoolInt, UTCTime)

toDevice :: DeviceRow -> Device
toDevice (dId, acId, dName, status, BI lv, BI pv, ts) =
  Device {deviceId = dId, agentConnId = acId, deviceName = dName, deviceStatus = status, localVerified = lv, peerVerified = pv, createdAt = ts}

deviceQuery :: Query
deviceQuery = "SELECT device_id, agent_conn_id, device_name, device_status, local_verified, peer_verified, created_at FROM devices"

createDevice :: DB.Connection -> User -> AgentConnId -> DeviceStatus -> IO Device
createDevice db User {userId} acId status = do
  ts <- getCurrentTime
  DB.execute
    db
    "INSERT INTO devices (user_id, agent_conn_id, device_status, created_at, updated_at) VALUES (?,?,?,?,?)"
    (userId, acId, status, ts, ts)
  dId <- insertedRowId db
  pure $ toDevice (dId, acId, "", status, BI False, BI False, ts)

getDevice :: DB.Connection -> User -> Int64 -> ExceptT StoreError IO Device
getDevice db User {userId} dId =
  ExceptT . firstRow toDevice (SEInternalError $ "device " <> show dId <> " not found") $
    DB.query db (deviceQuery <> " WHERE user_id = ? AND device_id = ?") (userId, dId)

getUserDevices :: DB.Connection -> User -> IO [Device]
getUserDevices db User {userId} =
  map toDevice <$> DB.query db (deviceQuery <> " WHERE user_id = ? ORDER BY device_id") (Only userId)

-- | The device and its user for the connection of the agent, when it is a connection to a device.
getUserDevice :: DB.Connection -> AgentConnId -> IO (Maybe (User, Device))
#if defined(dbPostgres)
getUserDevice _ _ = pure Nothing
#else
getUserDevice db acId =
  maybeFirstRow id (DB.query db "SELECT user_id, device_id, device_name, device_status, local_verified, peer_verified, created_at FROM devices WHERE agent_conn_id = ?" (Only acId)) >>= \case
    Just row -> userDevice row
    Nothing -> pure Nothing
  where
    userDevice :: (UserId, Int64, Text, DeviceStatus, BoolInt, BoolInt, UTCTime) -> IO (Maybe (User, Device))
    userDevice (uId, dId, dName, status, lv, pv, ts) =
      either (const Nothing) (Just . (,toDevice (dId, acId, dName, status, lv, pv, ts))) <$> runExceptT (getUser db uId)
#endif

updateDeviceStatus :: DB.Connection -> Device -> DeviceStatus -> IO Device
updateDeviceStatus db d@Device {deviceId} status = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET device_status = ?, updated_at = ? WHERE device_id = ?" (status, ts, deviceId)
  pure (d :: Device) {deviceStatus = status}

setDeviceName :: DB.Connection -> Device -> Text -> IO Device
setDeviceName db d@Device {deviceId} dName = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET device_name = ?, updated_at = ? WHERE device_id = ?" (dName, ts, deviceId)
  pure (d :: Device) {deviceName = dName}

setDeviceLocalVerified :: DB.Connection -> Device -> Bool -> IO Device
setDeviceLocalVerified db d@Device {deviceId} verified = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET local_verified = ?, updated_at = ? WHERE device_id = ?" (BI verified, ts, deviceId)
  pure (d :: Device) {localVerified = verified}

setDevicePeerVerified :: DB.Connection -> Device -> Bool -> IO Device
setDevicePeerVerified db d@Device {deviceId} verified = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET peer_verified = ?, updated_at = ? WHERE device_id = ?" (BI verified, ts, deviceId)
  pure (d :: Device) {peerVerified = verified}
