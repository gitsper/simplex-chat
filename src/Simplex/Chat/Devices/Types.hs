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
import qualified Data.Aeson.Types as JT
import qualified Data.Aeson as J
import qualified Data.Aeson.Encoding as JE
import qualified Data.Aeson.TH as JQ
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Protocol (MsgContent, MsgReaction)
import Simplex.Chat.Types (AgentConnId, LocalAlias, Profile, SharedMsgId, VersionChat, VersionRangeChat)
import Simplex.Messaging.Crypto.Ratchet (PQSupport)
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
    -- | this device made the invitation: it has the profile and sends its copy to the other device
    initiator :: Bool,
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
  | -- | the profile of the user, the first message of the copy
    DCMProfile Profile
  | -- | a contact of the profile
    DCMContact DeviceContact
  | -- | the end of the copy, with the number of the contacts that were sent
    DCMCopyEnd Int
  | -- | a message that the sending device sent to a contact or received from it
    DCMItem DeviceItem
  | -- | a change of a message: an edit, a deletion or a reaction
    DCMChange DeviceItemChange
  | DCMUnknown Text
  deriving (Eq, Show)

-- | A contact as one device gives it to another. The connection of the agent is not in it:
-- the device asks for the connection when it needs it, and the device that holds it gives it.
data DeviceContact = DeviceContact
  { contactConnId :: AgentConnId,
    contactProfile :: Profile,
    contactAlias :: LocalAlias,
    chatVersion :: VersionChat,
    peerVRange :: VersionRangeChat,
    contactPQSupport :: PQSupport
  }
  deriving (Eq, Show)

-- | A message of a conversation as the device that has the conversation gives it to the other devices.
data DeviceItem = DeviceItem
  { itemConnId :: AgentConnId,
    -- | the user sent it (True) or the contact did (False)
    itemSent :: Bool,
    itemMsgId :: Maybe SharedMsgId,
    itemContent :: MsgContent,
    itemTime :: UTCTime
  }
  deriving (Eq, Show)

-- | A change of a message of a conversation, made by the user on the sending device or by the contact.
-- Exactly one of the content (an edit), the deletion and the reaction is present.
data DeviceItemChange = DeviceItemChange
  { changeConnId :: AgentConnId,
    changeMsgId :: SharedMsgId,
    -- | the user made the change (True) or the contact did (False)
    changeSent :: Bool,
    changeContent :: Maybe MsgContent,
    -- | the message is deleted: fully (True) or marked as deleted (False)
    changeDelete :: Maybe Bool,
    changeReaction :: Maybe MsgReaction,
    changeReactionAdd :: Bool,
    changeTime :: UTCTime
  }
  deriving (Eq, Show)

$(JQ.deriveJSON defaultJSON ''DeviceContact)

$(JQ.deriveJSON defaultJSON ''DeviceItem)

$(JQ.deriveJSON defaultJSON ''DeviceItemChange)

instance ToJSON DeviceChatMsg where
  toJSON m = J.object $ ("event" .= deviceChatMsgTag m) : maybe [] (\v -> ["params" .= v]) (deviceChatMsgParams m)
  toEncoding m = J.pairs $ ("event" .= deviceChatMsgTag m) <> maybe mempty ("params" .=) (deviceChatMsgParams m)

instance FromJSON DeviceChatMsg where
  parseJSON = J.withObject "DeviceChatMsg" $ \o ->
    (o .: "event") >>= \case
      "verified" -> pure DCMVerified
      "profile" -> DCMProfile <$> o .: "params"
      "contact" -> DCMContact <$> o .: "params"
      "copyEnd" -> DCMCopyEnd <$> o .: "params"
      "item" -> DCMItem <$> o .: "params"
      "change" -> DCMChange <$> o .: "params"
      tag -> pure $ DCMUnknown tag

deviceChatMsgTag :: DeviceChatMsg -> Text
deviceChatMsgTag = \case
  DCMVerified -> "verified"
  DCMProfile _ -> "profile"
  DCMContact _ -> "contact"
  DCMCopyEnd _ -> "copyEnd"
  DCMItem _ -> "item"
  DCMChange _ -> "change"
  DCMUnknown tag -> tag

deviceChatMsgParams :: DeviceChatMsg -> Maybe JT.Value
deviceChatMsgParams = \case
  DCMProfile p -> Just $ toJSON p
  DCMContact c -> Just $ toJSON c
  DCMCopyEnd n -> Just $ toJSON n
  DCMItem i -> Just $ toJSON i
  DCMChange c -> Just $ toJSON c
  _ -> Nothing

$(JQ.deriveJSON defaultJSON ''Device)

$(JQ.deriveJSON defaultJSON ''DeviceInfo)
