{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The other devices of the user (floating endpoints).
--
-- A device is another installation of the app that the user paired with this one. The two are connected
-- with an SMP agent connection per user profile; the agents use it for the leases of the connections
-- of the profile, and the chat uses it for its own messages between the devices.
module Simplex.Chat.Devices.Types where

import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Encoding as JE
import qualified Data.Aeson.TH as JQ
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Types (AgentConnId)
import Simplex.Messaging.Agent.Store.DB (fromTextField_)
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (defaultJSON)
#if defined(dbPostgres)
import Database.PostgreSQL.Simple.FromField (FromField (..))
import Database.PostgreSQL.Simple.ToField (ToField (..))
#else
import Database.SQLite.Simple.FromField (FromField (..))
import Database.SQLite.Simple.ToField (ToField (..))
#endif

data DeviceStatus
  = -- | this device made the invitation, the other device did not use it yet
    DSInvited
  | -- | this device used the invitation of the other device
    DSJoined
  | -- | the devices are connected, the user did not compare the codes on both
    DSConnected
  | -- | the user compared the codes on both devices: the device takes part in the leases
    DSActive
  deriving (Eq, Show)

instance TextEncoding DeviceStatus where
  textDecode = \case
    "invited" -> Just DSInvited
    "joined" -> Just DSJoined
    "connected" -> Just DSConnected
    "active" -> Just DSActive
    _ -> Nothing
  textEncode = \case
    DSInvited -> "invited"
    DSJoined -> "joined"
    DSConnected -> "connected"
    DSActive -> "active"

instance FromField DeviceStatus where fromField = fromTextField_ textDecode

instance ToField DeviceStatus where toField = toField . textEncode

instance FromJSON DeviceStatus where
  parseJSON = textParseJSON "DeviceStatus"

instance ToJSON DeviceStatus where
  toJSON = J.String . textEncode
  toEncoding = JE.text . textEncode

data Device = Device
  { deviceId :: Int64,
    agentConnId :: AgentConnId,
    deviceName :: Text,
    deviceStatus :: DeviceStatus,
    -- | the user confirmed on this device that the codes are the same
    localVerified :: Bool,
    -- | the other device says that the user confirmed it there
    peerVerified :: Bool,
    createdAt :: UTCTime
  }
  deriving (Eq, Show)

-- | What a device says about itself when the devices connect. It is sent inside the connection, not in the link.
data DeviceInfo = DeviceInfo {name :: Text}
  deriving (Eq, Show)

-- | A message of the chat to another device of the user.
data DeviceChatMsg
  = -- | the user confirmed the code on the sending device
    DCMVerified
  | DCMUnknown Text
  deriving (Eq, Show)

instance ToJSON DeviceChatMsg where
  toJSON m = J.object ["event" .= deviceChatMsgTag m]
  toEncoding m = J.pairs ("event" .= deviceChatMsgTag m)

instance FromJSON DeviceChatMsg where
  parseJSON = J.withObject "DeviceChatMsg" $ \o ->
    (o .: "event") >>= \case
      "verified" -> pure DCMVerified
      tag -> pure $ DCMUnknown tag

deviceChatMsgTag :: DeviceChatMsg -> Text
deviceChatMsgTag = \case
  DCMVerified -> "verified"
  DCMUnknown tag -> tag

$(JQ.deriveJSON defaultJSON ''Device)

$(JQ.deriveJSON defaultJSON ''DeviceInfo)
