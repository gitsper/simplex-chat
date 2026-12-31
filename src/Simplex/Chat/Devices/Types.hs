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

import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson.Types as JT
import qualified Data.Aeson as J
import qualified Data.Aeson.Encoding as JE
import qualified Data.Aeson.TH as JQ
import Control.Applicative (many)
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Base64 as B64
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Badges (BadgeProof)
import Simplex.Chat.Call (CallId, CallInvitation)
import Simplex.Chat.Messages.CIContent (CICallStatus)
import Simplex.Chat.Protocol (MsgContent, MsgReaction)
import Simplex.FileTransfer.Description (FileDigest)
import Simplex.Chat.Types (FileDescr, MemberId, AgentConnId, LocalAlias, Profile, SecurityCode, SharedMsgId, VersionChat, VersionRangeChat)
import Simplex.Chat.Types.Preferences (Preferences)
import Simplex.Messaging.Crypto.Ratchet (PQSupport)
import Simplex.Messaging.Agent.Store.DB (fromTextField_)
import Simplex.Messaging.Encoding (Encoding (..), Large (..))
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
  | -- | the user removed the device on this device: it gives the conversations that it has and leaves
    -- (when it is online); it is asked for nothing more
    DSRemoving
  | -- | the user forgot the device on this device (it is lost, or does not answer): this device took its conversations
    -- without it. Its connection stays until it says that it left (it may still run): what it sent before is read, and
    -- it gets the notices of the takeovers of this device (E8, the check of e9a30). It is shown in the list of the
    -- devices only until the router of the device accepted the notice of its removal (E9f3e).
    DSForgotten
  | -- | another device of the profile removed or forgot the device: as DSForgotten, without taking anything
    DSRemoved
  deriving (Eq, Show)

instance TextEncoding DeviceStatus where
  textDecode = \case
    "invited" -> Just DSInvited
    "joined" -> Just DSJoined
    "connected" -> Just DSConnected
    "active" -> Just DSActive
    "removing" -> Just DSRemoving
    "forgotten" -> Just DSForgotten
    "removed" -> Just DSRemoved
    _ -> Nothing
  textEncode = \case
    DSInvited -> "invited"
    DSJoined -> "joined"
    DSConnected -> "connected"
    DSActive -> "active"
    DSRemoving -> "removing"
    DSForgotten -> "forgotten"
    DSRemoved -> "removed"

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
    createdAt :: UTCTime,
    -- | when this device got the last message from the device (to the minute)
    lastSeen :: Maybe UTCTime,
    -- | the messages for the device that wait on this device (see DCMAck)
    waiting :: Int,
    -- | Just True: the device is being removed, and its notice (kind 'lm-removed') waits for the router of the
    -- device, which refused the last message with QUOTA (its queue is full: the device is offline for long).
    -- Only in the list of the devices (listDevices); Nothing otherwise, and in the JSON of a core before it (E9f3d).
    routerQueueFull :: Maybe Bool,
    -- | Just True: the router of the device refused a notice of the leases (a forced takeover, a removal) with AUTH,
    -- and the device was not removed or forgotten here: what waits for the notice does not end until the router
    -- accepts it or the user removes the device (only if it is off or wiped). The agent says it with DEV_UNREACHABLE
    -- (E9f3b, E9vf4). Only in the list of the devices (listDevices); Nothing otherwise, and in the JSON of a core
    -- before it.
    unreachable :: Maybe Bool
  }
  deriving (Eq, Show)

-- | What a device says about itself when the devices connect. It is sent inside the connection, not in the link.
-- uid: the random name of the device in this profile, the same for all devices of the profile (a device has
-- its own number for each other device): to say to a device which other device is the main one or was removed.
-- copyNumbered: the device numbers and acknowledges the messages of the devices from the first one (see DCMAck),
-- so the device that hears it numbers the messages for it at once, without waiting for its first acknowledgement:
-- the copy of the profile is numbered as a whole, and can go as a bundle (see DeviceBundle). A device that does
-- not say it gets the copy as before.
data DeviceInfo = DeviceInfo {name :: Text, uid :: Maybe Text, copyNumbered :: Maybe Bool}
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
  | -- | a group of the profile: its records without the members
    DCMGroup DeviceGroup
  | -- | a member of a group that was given before
    DCMGroupMember DeviceGroupMember
  | -- | a message of a group, sent by the user or received from a member
    DCMGroupItem DeviceGroupItem
  | -- | a private note of the profile
    DCMNote DeviceNote
  | -- | the file of a message that was given before: a part of the description to download it with
    DCMFile DeviceFile
  | -- | the user read the messages of a conversation
    DCMRead DeviceRead
  | -- | all the lists of chats of the profile, in their order: they replace the lists of the receiving device
    DCMTags [DeviceTag]
  | -- | the connections (of contacts and of group members) that the sending device has now: what the other devices
    -- show as the device that has a conversation, and what they take when the user forgets that device
    DCMHolds [AgentConnId]
  | -- | the sending device removed the receiving device from the profile
    DCMRemoved
  | -- | the sending device leaves the profile and could not give these connections to the receiving device: it does
    -- not hold them any more, and the receiving device takes them by force
    DCMAbandoned [AgentConnId]
  | -- | a change of a message of a group: an edit, a deletion, a reaction or a receipt
    DCMGroupChange DeviceGroupChange
  | -- | what the user did with a conversation or with the profile on another device
    DCMAction DeviceAction
  | -- | the record of an event of a group (a member left, a role changed, the group was changed)
    DCMGroupEvent DeviceGroupEvent
  | -- | the main device of the profile changed: "you" (the device that gets the message), "me" (the device that
    -- sends it), "uid:" and the uid of a third device, or "other" (a third device without a uid).
    -- Only the main device gives its role to another device (E9m, A5a): "you" and a third device are accepted from
    -- the device that the receiving device has as the main device only. "me" is accepted from every device of the
    -- profile: the new main device says it after "you", and a device that the user made the main device because
    -- the main device is lost says it.
    -- The number is the version of the choice (E8, F15; "v" beside "params", which a device with a version of the
    -- app before it does not read): the number of the hand-over, or one more than the device had when the user
    -- made it the main device because the main device is lost. With the uid of the main device that the message
    -- names it orders the choices: a device takes a choice only when it is later than the one it has (the greater
    -- number, then the greater uid), so a message that comes late or twice changes nothing, and of two devices that
    -- were made the main device at the same time one stays. Nothing: a device with a version of the app before it.
    DCMMain Text (Maybe Int64)
  | -- | a device of the profile makes two other devices of the profile known to each other (see DeviceIntro)
    DCMIntro DeviceIntro
  | -- | a call of a contact: it rings on all devices of the user (see DeviceCall)
    DCMCall DeviceCall
  | -- | The receiving device has all the numbered messages of the sending device up to this number; True: it asks
    -- for the messages after it again (it saw a number that is not the next one).
    -- A device gives the other device a limited number of messages that are not acknowledged (the window): the
    -- queue of a device that is offline, for however long, is not filled, the rest waits on the sending device.
    -- A device numbers its messages for a device that sent this message at least once.
    -- The third number is the epoch of the numbers (see DeviceReset), written beside "params" as "e" (an earlier
    -- version does not read it, and sends none: 0). The numbers and the epoch are read together, so an
    -- acknowledgement of the numbers before a reset is not taken for one of the numbers after it.
    DCMAck Int64 Bool Int64
  | -- | a message that waits on the sending device for its conversation: the receiving device shows it, and sends
    -- it when it removes the sending device (see DevicePending)
    DCMPending DevicePending
  | -- | the message that waited (by its uid) was sent, or the user deleted it: the receiving device removes its copy
    DCMPendingDone Text
  | -- | a range of the numbered messages of the sending device as a file on the file servers (see DeviceBundle)
    DCMBundle DeviceBundle
  | -- | The receiving device downloads the bundle that ends with this number (True): the sending device does not
    -- give its messages as messages for a while. False: it could not get the bundle.
    DCMBundleRcv Int64 Bool
  | -- | the devices of the profile as its main device has them (see DeviceList): in the copy of the profile for a
    -- new device, before its end
    DCMDeviceList DeviceList
  | -- | the sending device asks for a page of the older messages of a conversation (see DeviceHistoryReq)
    DCMHistoryReq DeviceHistoryReq
  | -- | messages of the page that the receiving device asked for, one or more messages of this kind for a page
    DCMHistory DeviceHistoryPage
  | -- | the end of the answer to a request for a page, after its messages (see DeviceHistoryEnd)
    DCMHistoryEnd DeviceHistoryEnd
  | -- | The sending device leaves the profile (the user deleted it there) and gave these connections to the device
    -- with this uid, before it says that it left (see DeviceGave). Not numbered, as "left" is.
    DCMGave DeviceGave
  | -- | what the sending device knows (see DeviceCaps). Not numbered: when the chat starts, and when a device
    -- becomes active.
    DCMCaps DeviceCaps
  | -- | the sending device starts its numbers for the receiving device again (see DeviceReset). Not numbered.
    DCMReset DeviceReset
  | -- | the receiving device has the reset with this epoch (see DeviceReset). Not numbered.
    DCMResetOk Int64
  | -- | the sending device starts its numbers from 1 now, after the answer to its reset (see DeviceResetDone). Not
    -- numbered.
    DCMResetDone DeviceResetDone
  | -- | the sending device was reset by a device that is not its main device (without the copy): it asks its main
    -- device to rebuild it too (with the copy: what the other device dropped for it that is not in the history, such
    -- as a conversation that was deleted). Not numbered.
    DCMRebuildReq
  | -- | the conversations that the user deleted, in the copy of the profile for a device that is rebuilt (see
    -- DeviceTombstones)
    DCMTombstones DeviceTombstones
  | -- | a part of the description of a file that the contact sent, which came to this device: the message of the
    -- file came to another device of the user, which has the file, and this device got the conversation before the
    -- description (E9h5, see DeviceFileDescr). A device with an earlier version does not know it.
    DCMFileDescr DeviceFileDescr
  | -- | the same for a file that a member of a group sent: the message of the file came to the device of the user
    -- that had the connection of the member then, which has the file (E9h5g, see DeviceGroupFileDescr). A device
    -- with an earlier version does not know it.
    DCMGroupFileDescr DeviceGroupFileDescr
  | -- | the device that has the file of a part that another device relayed with gfdFwd (E9h5g2): the scope of the
    -- message, so that the device that got the part from the member forwards it to the members as the host does.
    -- A device with an earlier version does not know it.
    DCMGroupFileDescrFwd DeviceGroupFileDescrFwd
  | -- | the sending device asks for the file of a message that it does not have (H3, see DeviceFileReq). A device
    -- with an earlier version does not know it and does not answer (see DCMUnknown).
    DCMFileReq DeviceFileReq
  | -- | the receiving device cannot give the file that it was asked for (see DeviceFileNone)
    DCMFileNone DeviceFileNone
  | -- | the download of the file that the receiving device uploaded for this request ended (in any way): the
    -- receiving device deletes the file from the file servers
    DCMFileGot Text
  | DCMUnknown Text
  deriving (Eq, Show)

-- | A message that the user sent on a device while another device had the conversation (see queueContactSends),
-- as that device gives it to the other devices of the profile. One of contact and group is present: the connection
-- of the contact (the same on all devices) or the key of the group (groupDeviceKey). The device where the user wrote
-- it sends it; the device that removes that device takes it and sends it.
data DevicePending = DevicePending
  { pendingUid :: Text,
    pendingContact :: Maybe AgentConnId,
    pendingGroup :: Maybe Text,
    -- | the whole message, as the command that sends it has it (ComposedMessage)
    pendingMsg :: Text,
    pendingText :: Text,
    pendingAsGroup :: Bool,
    pendingSign :: Bool,
    -- | the sending device leaves the profile: the receiving device takes the message and sends it
    pendingTake :: Maybe Bool
  }
  deriving (Eq, Show)

-- | The devices of the profile by their uids (see DeviceInfo), as the main device of the profile has them, without
-- the main device and the device that gets the list. Only the main device adds and removes the devices of a profile:
-- its list is the list of the profile. The device that gets it keeps the removed uids, and does not connect to a
-- device with such a uid (a device that was removed can still run, and not know that it was removed).
-- It waits for the active uids: it takes part in the profile when it is connected to each of them, or the main
-- device said that it does not wait for one ("aged" of DeviceIntro, or it was removed).
-- A device with an earlier version does not send the list, and ignores it.
data DeviceList = DeviceList
  { activeUids :: [Text],
    removedUids :: [Text]
  }
  deriving (Eq, Show)

-- | What a device that leaves the profile gave, and to which device (E9m, task 237; E8, F7). A device that gave a
-- connection to the leaving device took it by force when it read "left" before the device that got the connection
-- said that it has it (the two come on different connections): that device lost the conversation for the time of
-- the takeover. With this the device knows who has the connections when it reads "left", without any timing. When
-- the named device does not say that it has a connection in time (it refused the grant, or is lost), the device
-- takes it by force then.
-- A device with an earlier version does not send it, and ignores it.
data DeviceGave = DeviceGave
  { gaveTo :: Text,
    gaveConns :: [AgentConnId]
  }
  deriving (Eq, Show)

-- | What a device knows, for the other devices (E9x, the rebuild). capsReset: it takes a reset (DCMReset), so the
-- other devices can cap what waits for it (see outboxCap). A device with an earlier version does not send it, is
-- never capped and never gets a reset.
data DeviceCaps = DeviceCaps
  { capsReset :: Maybe Bool
  }
  deriving (Eq, Show)

-- | The sending device dropped what waited for the receiving device (it was away and more waited than the cap, see
-- outboxCap) and starts its numbers for it again, from 1, in a new epoch (resetEpoch: one more than the last one
-- for this device). It sends the reset again, with the same epoch, on every acknowledgement of the device until the
-- answer comes. The receiving device takes it once for an epoch: it forgets the numbers that it had from the
-- sending device and stops its downloads from it, and answers DCMResetOk with the epoch (for an epoch that it took
-- it only answers again); the sending device numbers from 1 when the answer of the current epoch came, and says so
-- (DCMResetDone).
data DeviceReset = DeviceReset
  { resetEpoch :: Int64
  }
  deriving (Eq, Show)

-- | After the answer to the reset of this epoch (see DeviceReset), decided then (the role of the main device can
-- move between the reset and its answer): doneCopy - the sending device is the main device of the profile and sends
-- the copy of the profile now (with the conversations that the user deleted, DCMTombstones); doneMainSeq is then the
-- version of the choice of the main device that it has (see DCMMain). The receiving device takes the copy from its
-- main device at that version or a later one. Without the copy, the receiving device asks the sending device for
-- the gaps of its conversations (the history, E9h).
data DeviceResetDone = DeviceResetDone
  { doneEpoch :: Int64,
    doneCopy :: Bool,
    doneMainSeq :: Maybe Int64
  }
  deriving (Eq, Show)

-- | The contacts and the groups of the profile that the user deleted (on any device) in the time that the devices
-- keep what waits for a device (21 days), as the main device has them: the connections of the contacts and the keys
-- of the groups (see groupDeviceKey), what all devices of the profile share. In the copy of the profile for a device
-- that is rebuilt, in parts: the device deletes the contacts and the groups that are named and that it does not
-- have the connections of. Nothing is deleted because it is not in the copy (E8, F27: a copy is a snapshot, and a
-- contact made on another device after it would be deleted; Kacper, 2026-12-26).
data DeviceTombstones = DeviceTombstones
  { tombConns :: [AgentConnId],
    tombGroups :: [Text]
  }
  deriving (Eq, Show)

-- | The numbered messages of the sending device from bundleFrom to bundleTo, for a device that is far behind, as
-- one file: the description of the file for a recipient (the file has the messages as DeviceBundleMsgs). The
-- receiving device accepts them by their numbers and acknowledges them as it does the messages (see DCMAck).
-- Not numbered itself.
data DeviceBundle = DeviceBundle
  { bundleFrom :: Int64,
    bundleTo :: Int64,
    bundleDescr :: Text
  }
  deriving (Eq, Show)

-- | The file of a bundle: the numbers and the bodies of the messages, in their order.
newtype DeviceBundleMsgs = DeviceBundleMsgs [(Int64, ByteString)]

instance Encoding DeviceBundleMsgs where
  smpEncode (DeviceBundleMsgs ms) = B.concat $ map (\(n, body) -> smpEncode (n, Large body)) ms
  smpP = DeviceBundleMsgs <$> many ((\(n, Large body) -> (n, body)) <$> smpP)

-- | A contact as one device gives it to another. The connection of the agent is not in it:
-- the device asks for the connection when it needs it, and the device that holds it gives it.
data DeviceContact = DeviceContact
  { contactConnId :: AgentConnId,
    contactProfile :: Profile,
    contactAlias :: LocalAlias,
    chatVersion :: VersionChat,
    peerVRange :: VersionRangeChat,
    contactPQSupport :: PQSupport,
    -- | what the user set for this contact (disappearing messages and the other preferences)
    contactUserPrefs :: Maybe Preferences,
    -- | the contact is in the list of chats (a contact that was not used is not), and its conversation was deleted:
    -- the other device shows the contact in the same places
    contactShown :: Maybe Bool,
    contactChatDeleted :: Maybe Bool,
    -- | the profile that the contact sees, when the user connected incognito
    contactIncognito :: Maybe Profile,
    -- | the user verified the security code of the contact: the code is of the connection, the same on all devices
    contactCode :: Maybe SecurityCode
  }
  deriving (Eq, Show)

-- | A message of a conversation as the device that has the conversation gives it to the other devices.
-- | A private note (its text; files are not given).
data DeviceNote = DeviceNote
  { noteContent :: MsgContent,
    noteTime :: UTCTime
  }
  deriving (Eq, Show)

-- | The message that a message answers, as the item of the conversation keeps it.
data DeviceQuote = DeviceQuote
  { quoteMsgId :: Maybe SharedMsgId,
    quoteSentAt :: UTCTime,
    quoteContent :: MsgContent,
    -- | the user sent the message that is answered
    quoteSent :: Bool,
    -- | in a group: the member that sent it
    quoteMemberId :: Maybe MemberId
  }
  deriving (Eq, Show)

data DeviceItem = DeviceItem
  { itemConnId :: AgentConnId,
    -- | the user sent it (True) or the contact did (False)
    itemSent :: Bool,
    itemMsgId :: Maybe SharedMsgId,
    itemContent :: MsgContent,
    itemTime :: UTCTime,
    itemQuote :: Maybe DeviceQuote,
    -- | a disappearing message: the seconds, and when it is deleted (for a received message, when it was read)
    itemTtl :: Maybe Int,
    itemDeleteAt :: Maybe UTCTime,
    -- | the place of the message in the conversation on the sending device (its created_at, by which a direct
    -- conversation is ordered): the receiving device gives it the same place, as for a message of a page of the
    -- history (histSortTs). Without it (a device with an earlier version) the message is placed when it comes.
    itemSortTs :: Maybe UTCTime,
    -- | what is known of the file of the message, in the copy of the profile (its last messages): the receiving
    -- device keeps it as it keeps the file of a message of a page (histMore, createHistoryFile), so that a file of
    -- the last messages is known there too, not only those of the older messages. Nothing for a new message (its
    -- file comes in DCMFile) and in a page. A device with an earlier version does not read it.
    itemFile :: Maybe DeviceHistoryFile
  }
  deriving (Eq, Show)

-- | A request for a page of the history of a conversation: the messages before the message that the asking device
-- names (its oldest one; by the id that the message has on all devices, and by its time for a device that does not
-- have that message), the newest of them, histCount at most. Without a message: the last messages. The conversation
-- is of a contact (the connection, the same on all devices). Any device of the profile answers with what it has:
-- with DCMHistory messages and then with DCMHistoryEnd, which has the same histReqId.
-- A device with an earlier version does not know the message and does not answer (see DCMUnknown).
-- From H2 the conversation can also be a group (histGroup: its key, see DeviceGroup; the messages of the group
-- itself, not of a conversation with a member or with the admins) or the private notes (histNotes; they have no
-- ids: the notes before the time). A device with the version that has only the conversations with contacts reads
-- such a request as one without a conversation, and answers with an end that does not name the group or the notes:
-- the asking device takes it as no answer (see DeviceHistoryEnd).
data DeviceHistoryReq = DeviceHistoryReq
  { histReqId :: Text,
    histConnId :: Maybe AgentConnId,
    histBeforeMsgId :: Maybe SharedMsgId,
    histBeforeTs :: Maybe UTCTime,
    histCount :: Int,
    histGroup :: Maybe Text,
    histNotes :: Maybe Bool
  }
  deriving (Eq, Show)

-- | A message of a page of the history. It is not a new message for the user: the receiving device keeps it at
-- its place in the conversation (histSortTs: the time that orders the conversation on the sending device) with the
-- state that it has on the sending device, and notifies of nothing.
data DeviceHistoryItem = DeviceHistoryItem
  { histItem :: DeviceItem,
    histSortTs :: Maybe UTCTime,
    -- | the contact received the message that the user sent: the receipt is correct (True) or not
    histRcvd :: Maybe Bool,
    -- | the user did not read the message of the contact (True)
    histUnread :: Maybe Bool,
    -- | what the message has besides its content, when it has any of it (H2)
    histMore :: Maybe DeviceHistoryMore
  }
  deriving (Eq, Show)

-- | What a message of a page has on the sending device besides its content (H2): it was edited (the content is the
-- last one), it is marked as deleted, its reactions, and the file of the message (not the file itself).
-- A device with an earlier version does not read it: it keeps the message without these.
data DeviceHistoryMore = DeviceHistoryMore
  { moreEdited :: Maybe Bool,
    moreDeleted :: Maybe DeviceHistoryDeleted,
    moreReactions :: Maybe [DeviceHistoryReaction],
    moreFile :: Maybe DeviceHistoryFile
  }
  deriving (Eq, Show)

-- | The message is marked as deleted (it is shown as a deleted message): when, and in a group the moderator that
-- deleted it (without it the member that sent the message did).
data DeviceHistoryDeleted = DeviceHistoryDeleted
  { delTime :: Maybe UTCTime,
    delByMemberId :: Maybe MemberId
  }
  deriving (Eq, Show)

-- | A reaction to a message of a page: of the user (hrSent) or of the contact; in a group of the member
-- hrByMemberId (the user by the own member id), as the group has the message (hrItemMemberId: the member that sent
-- the message, as the reaction names it).
data DeviceHistoryReaction = DeviceHistoryReaction
  { hrReaction :: MsgReaction,
    hrSent :: Bool,
    hrTime :: UTCTime,
    hrByMemberId :: Maybe MemberId,
    hrItemMemberId :: Maybe MemberId
  }
  deriving (Eq, Show)

-- | The file of a message of a page: its name and size (they are not in the message), its digest when the sender
-- gave one, and whether the sending device has the whole file (hfHere). The file is asked for separately.
data DeviceHistoryFile = DeviceHistoryFile
  { hfName :: String,
    hfSize :: Integer,
    hfDigest :: Maybe FileDigest,
    hfHere :: Bool
  }
  deriving (Eq, Show)

-- | A message of a group in a page of the history (H2), as DeviceHistoryItem is for a contact. A group is in the
-- order of the times of its messages on every device, so it has no place of its own.
data DeviceGroupHistoryItem = DeviceGroupHistoryItem
  { ghItem :: DeviceGroupItem,
    -- | members received the message that the user sent: the receipts are correct (True) or not; all members did
    ghRcvd :: Maybe Bool,
    ghRcvdAll :: Maybe Bool,
    -- | the user did not read the message of the member (True)
    ghUnread :: Maybe Bool,
    ghMore :: Maybe DeviceHistoryMore
  }
  deriving (Eq, Show)

-- | A private note in a page of the history (H2): the note (text, see DeviceNote) and its place in the notes on
-- the sending device.
data DeviceHistoryNote = DeviceHistoryNote
  { hnNote :: DeviceNote,
    hnSortTs :: Maybe UTCTime
  }
  deriving (Eq, Show)

-- | Some messages of a page, as many as fit one message between the devices, from the older to the newer: of a
-- conversation with a contact (pageItems), of a group or of the private notes. A page has messages of one kind.
data DeviceHistoryPage = DeviceHistoryPage
  { pageReqId :: Text,
    pageItems :: [DeviceHistoryItem],
    pageGroupItems :: Maybe [DeviceGroupHistoryItem],
    pageNotes :: Maybe [DeviceHistoryNote]
  }
  deriving (Eq, Show)

-- | The end of a page: the number of its messages, the oldest of them (what the asking device asks the next page
-- before), and whether the sending device has messages of the conversation that are older than the page.
-- endMore = False does not say that the conversation starts there: another device can have more.
data DeviceHistoryEnd = DeviceHistoryEnd
  { endReqId :: Text,
    endConnId :: Maybe AgentConnId,
    endCount :: Int,
    endOldestMsgId :: Maybe SharedMsgId,
    endOldestTs :: Maybe UTCTime,
    endMore :: Bool,
    -- | the group or the notes of the request, as the request named them: a device with the version that does not
    -- know them answers without them, and says nothing about that conversation by it
    endGroup :: Maybe Text,
    endNotes :: Maybe Bool
  }
  deriving (Eq, Show)

-- | A value of a column of a database row.
data RowVal = RVNull | RVInt Int64 | RVReal Double | RVText Text | RVBlob ByteString
  deriving (Eq, Show)

instance ToJSON RowVal where
  toJSON = \case
    RVNull -> JT.Null
    RVInt n -> toJSON n
    RVReal d -> J.object ["r" .= d]
    RVText t -> JT.String t
    RVBlob b -> J.object ["b" .= decodeLatin1 (B64.encode b)]

instance FromJSON RowVal where
  parseJSON = \case
    JT.Null -> pure RVNull
    JT.String t -> pure $ RVText t
    v@(JT.Number _) -> RVInt <$> parseJSON v
    JT.Object o -> do
      b_ <- o .:? "b"
      case b_ of
        Just b -> either fail (pure . RVBlob) $ B64.decode $ encodeUtf8 b
        Nothing -> RVReal <$> o .: "r"
    _ -> fail "bad row value"

-- | A database row as the names of its columns and their values. The device that gets it keeps the columns
-- that its own table has, and replaces the local ids.
type Row = Map Text RowVal

-- | A group as one device gives it to another: the rows of the group, of its profile and of the user's membership.
-- The key is the member id of the user in the group: the group has no other id that the devices share.
data DeviceGroup = DeviceGroup
  { groupKey :: Text,
    groupRow :: Row,
    groupProfileRow :: Row,
    membershipRow :: Row,
    -- | the profile that the members see, when the user is in the group incognito
    membershipProfileRow :: Maybe Row
  }
  deriving (Eq, Show)

-- | A member of a group with its profile and its connection (the record of the chat; the connection of the agent
-- is not in it, as for a contact).
data DeviceGroupMember = DeviceGroupMember
  { memberGroupKey :: Text,
    memberRow :: Row,
    memberProfileRow :: Row,
    memberConnRow :: Maybe Row,
    -- | the agent connection id of the contact of the member, when the member is a contact of the user
    memberContactConn :: Maybe RowVal
  }
  deriving (Eq, Show)

-- | A message of a group (not of a conversation with one member or with the admins).
data DeviceGroupItem = DeviceGroupItem
  { itemGroupKey :: Text,
    -- | the member that sent it; without it the user sent it
    itemMemberId :: Maybe MemberId,
    groupItemMsgId :: Maybe SharedMsgId,
    groupItemContent :: MsgContent,
    groupItemTime :: UTCTime,
    groupItemQuote :: Maybe DeviceQuote,
    groupItemTtl :: Maybe Int,
    groupItemDeleteAt :: Maybe UTCTime
  }
  deriving (Eq, Show)

-- | The file of a message of a conversation with a contact (the connection) or of a group (the id of the group
-- that the devices share, and the member that sent the message, if the user did not). The devices of the user download it from the
-- file servers with a description: the one that the contact sent (a received file), or one more description
-- of the upload (a file that the user sent). A long description comes in parts.
-- | A part of the description of a file that the contact sent (as XMsgFileDescr has it), for the message of the
-- conversation (fdConnId, fdMsgId): the device that has the file of the message adds it to the file, as when the
-- contact sends it to that device (the badge of the description with the last part).
data DeviceFileDescr = DeviceFileDescr
  { fdConnId :: AgentConnId,
    fdMsgId :: SharedMsgId,
    fdDescr :: FileDescr,
    fdExpires :: Maybe UTCTime,
    fdBadge :: Maybe BadgeProof
  }
  deriving (Eq, Show)

-- | The same for a file that a member of a group sent: the group (its id that the devices share, see groupDeviceKey)
-- and the member that sent the message of the file (gfdMemberId, gfdMsgId).
data DeviceGroupFileDescr = DeviceGroupFileDescr
  { gfdGroup :: Text,
    gfdMemberId :: MemberId,
    gfdMsgId :: SharedMsgId,
    gfdDescr :: FileDescr,
    gfdExpires :: Maybe UTCTime,
    gfdBadge :: Maybe BadgeProof,
    -- | E9h5g2: Just True when the relaying device forwards the messages of the member to other members of the group
    -- and does not have the message: the device that has it answers with its scope (DCMGroupFileDescrFwd).
    -- Nothing from a device of an earlier version.
    gfdFwd :: Maybe Bool,
    -- | E9h5g2: Just True for a message of the channel that a relay forwarded (the author is not known, as for
    -- FwdChannel): gfdMemberId is then the member of the user, which a device of an earlier version does not match.
    gfdChannel :: Maybe Bool
  }
  deriving (Eq, Show)

-- | E9h5g2. The answer to a relayed part with gfdFwd: the message of the file (gffMemberId, gffMsgId) is here, of
-- that member, and this is how the host forwards its parts (as groupMessageFileDescription does from the item):
-- sent as the group (a message of the channel, from an owner), and in the support chat of a member (gffSupport;
-- gffSupportMemberId Nothing: the support chat of the user).
data DeviceGroupFileDescrFwd = DeviceGroupFileDescrFwd
  { gffGroup :: Text,
    gffMemberId :: MemberId,
    gffMsgId :: SharedMsgId,
    gffAsGroup :: Bool,
    gffSupport :: Bool,
    gffSupportMemberId :: Maybe MemberId
  }
  deriving (Eq, Show)

data DeviceFile = DeviceFile
  { fileConnId :: Maybe AgentConnId,
    fileGroup :: Maybe Text,
    fileMemberId :: Maybe MemberId,
    fileMsgId :: SharedMsgId,
    -- | the user sent the file (True) or the contact did (False)
    fileSent :: Bool,
    fileName :: String,
    fileSize :: Integer,
    fileDigest :: Maybe FileDigest,
    fileDescr :: FileDescr,
    -- | the request that this file answers (H3, see DeviceFileReq): the sending device uploaded it again for the
    -- receiving device, which downloads it whatever its size. Nothing: the file as a device gives it without a
    -- request (a device with an earlier version reads only this).
    fileReqId :: Maybe Text
  }
  deriving (Eq, Show)

-- | A request for the file of a message (H3): the message is named as in DeviceFile (the connection of the contact,
-- or the key of the group and the member that sent it; the id of the message; whether the user sent it), with the
-- digest of the file when the asking device knows it. The device that has the file complete uploads it again to the
-- file servers of the user, for one recipient and with a new key (as any file that the user sends), and answers with
-- DCMFile with the id of the request (fileReqId); otherwise with DCMFileNone. A device with an earlier version does
-- not answer: the asking device asks the next device when it did not get an answer in its time.
data DeviceFileReq = DeviceFileReq
  { freqId :: Text,
    freqConnId :: Maybe AgentConnId,
    freqGroup :: Maybe Text,
    freqMemberId :: Maybe MemberId,
    freqMsgId :: SharedMsgId,
    freqSent :: Bool,
    freqDigest :: Maybe FileDigest
  }
  deriving (Eq, Show)

-- | The device that was asked for a file does not give it: "notHere" (it never had it), "deleted" (it had it, the
-- file is not on the disk any more or does not match its digest), "tooLarge", or "retryLater" (the upload failed:
-- the asking device can ask again later). Another reason (of a later version) is read as "retryLater".
data DeviceFileNone = DeviceFileNone
  { noneReqId :: Text,
    noneReason :: Text
  }
  deriving (Eq, Show)

-- | The device that the user added a new device on (the introducer) connects the new device to each other device
-- of the profile, so that every two devices of the profile have a connection:
-- "ask" (introducer to an old device): make an invitation for the new device, introId is its id on the introducer;
-- "link" (the old device to the introducer): the invitation; "join" (introducer to the new device): use it.
-- Other steps, with the uid of a device (see DeviceInfo) in introLink: "uid" - the uid of the sending device (for
-- the devices that were connected before the uids); "removed" - the user removed the device with this uid on the
-- sending device; "left" - the sending device was removed from the profile; "uid?" - the sending device, the main
-- device of the profile, does not have the uid of the receiving device (it was connected before the uids): the
-- receiving device answers with "uid"; "aged" (the main device to the new device) - the "ask" for the new device to
-- the device with this uid aged, the new device does not wait for that device before it takes part in the profile;
-- "joined" (the new device to the devices) - it takes part in the profile from now.
-- The main device gives its role to another device (E9m, A5a): "handover" (the main device to every device, with
-- the number of the hand-over in introId and the uid of the device that becomes the main device) - the receiving
-- device has read every message of the main device about the devices of the profile that was sent before it, and
-- answers "handoverOk" with the number when it is connected to that device (or is that device), "handoverNo" when
-- it is not. The main device changes when every device answered "handoverOk" (see DCMMain).
-- Only the main device of the profile adds and removes its devices: "ask", "join" and "removed" are accepted from
-- the main device only, as "aged" is, "link" by the main device only (each device by what it has as the main device).
-- The devices do not show a code for this connection: each of them is confirmed with the introducer, and the
-- invitation goes via the two confirmed connections.
data DeviceIntro = DeviceIntro
  { introStep :: Text,
    introId :: Int64,
    introLink :: Maybe Text
  }
  deriving (Eq, Show)

-- | A call of a contact, for the other devices of the user. The device that has the conversation receives the
-- invitation and gives it to the other devices ("inv"): the call rings on all of them, each with its own key for
-- the call. The device where the user answers takes the conversation, sends the offer and says "taken"; the
-- device where the user rejects says "rejected"; the device that learns that the call ended says "end" (with the
-- duration of a call that was made). The other devices stop ringing and show the same in the conversation.
-- E9c2: the device where the user calls says "out" with the invitation that it sent (no invitation in the message:
-- nothing rings); the other devices show the outgoing call, and its status from the "end" of that device.
data DeviceCall = DeviceCall
  { dcStep :: Text,
    dcConnId :: AgentConnId,
    dcCallId :: CallId,
    dcInvitation :: Maybe CallInvitation,
    -- | the id of the message with the invitation: the item of the call on every device
    dcMsgId :: Maybe SharedMsgId,
    dcTime :: UTCTime,
    dcDuration :: Maybe Int,
    -- | E9c2: the status of the item of the call on the device that says "end" (an outgoing call: how it ended there)
    dcStatus :: Maybe CICallStatus
  }
  deriving (Eq, Show)

-- | The user read the received messages of the conversation up to the time, on the sending device.
-- The conversation is with a contact (the connection) or a group (the id of the group that the devices share).
data DeviceRead = DeviceRead
  { readConnId :: Maybe AgentConnId,
    readGroup :: Maybe Text,
    readTime :: UTCTime,
    -- | the read messages of the last second (the router's time has whole seconds): the other messages of that
    -- second are not read. A device of an older version sends none: all messages up to the time are read.
    readMsgIds :: Maybe [SharedMsgId]
  }
  deriving (Eq, Show)

-- | A change of a message of a group, made by the user on the sending device or by a member.
-- The members are named by their ids in the group, the user too. One of the content (an edit), the deletion,
-- the reaction and the receipt is present.
data DeviceGroupChange = DeviceGroupChange
  { gcGroup :: Text,
    gcMsgId :: SharedMsgId,
    -- | the member that sent the message; without it the message was sent as the group
    gcItemMemberId :: Maybe MemberId,
    -- | the member that made the change
    gcByMemberId :: MemberId,
    gcContent :: Maybe MsgContent,
    -- | the message is deleted: fully (True) or marked as deleted (False)
    gcDelete :: Maybe Bool,
    -- | a deletion by a moderator, not by the member that sent the message
    gcModerated :: Bool,
    gcReaction :: Maybe MsgReaction,
    gcReactionAdd :: Bool,
    gcTime :: UTCTime,
    -- | the members received the message that the user sent: the receipts are correct (True) or not
    gcRcvd :: Maybe Bool,
    -- | all members received it
    gcRcvdAll :: Bool
  }
  deriving (Eq, Show)

-- | The record of an event of a group as the device that has the group shows it: the content of the item,
-- of the member that made it (or of the user, without the member).
data DeviceGroupEvent = DeviceGroupEvent
  { geGroup :: Text,
    geMemberId :: Maybe MemberId,
    geContent :: J.Value,
    geTime :: UTCTime
  }
  deriving (Eq, Show)

-- | What the user did on a device with a conversation (of a contact or of a group), or with the profile when
-- neither is named: the other devices do the same. The kinds: clear, delete (the mode), settings (notifications,
-- receipts, favorite), themes, ttl (the time to keep the messages), alias, unread, verify (the security code or
-- null), memberVerify (of a group: the member id, the connection of the member or null, and the security code or
-- null; the time of the action is the time of the verification), deleteItems (the ids of the messages, deleted on
-- this device only), itemTTL (of the profile).
-- A kind that the device does not know is ignored.
data DeviceAction = DeviceAction
  { actConnId :: Maybe AgentConnId,
    actGroup :: Maybe Text,
    actKind :: Text,
    actParams :: J.Value,
    -- | when the user did it (the clock of the device where they did): of two actions of one kind with a
    -- conversation the later one stays on all devices. A device with an earlier version sends none.
    actTime :: Maybe UTCTime
  }
  deriving (Eq, Show)

-- | A list of chats that the user made, with the conversations in it: the connections of the contacts and
-- the ids of the groups that the devices share.
data DeviceTag = DeviceTag
  { tagText :: Text,
    tagEmoji :: Maybe Text,
    tagConns :: [AgentConnId],
    tagGroups :: [Text]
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
    changeTime :: UTCTime,
    -- | the contact received the message that the user sent: the receipt is correct (True) or not
    changeRcvd :: Maybe Bool
  }
  deriving (Eq, Show)

$(JQ.deriveJSON defaultJSON ''DeviceContact)

$(JQ.deriveJSON defaultJSON ''DeviceQuote)

$(JQ.deriveJSON defaultJSON ''DeviceNote)

-- before DeviceItem, which has it (itemFile)
$(JQ.deriveJSON defaultJSON ''DeviceHistoryFile)

$(JQ.deriveJSON defaultJSON ''DeviceItem)

$(JQ.deriveJSON defaultJSON ''DeviceItemChange)

$(JQ.deriveJSON defaultJSON ''DeviceFile)

$(JQ.deriveJSON defaultJSON ''DeviceFileDescr)

$(JQ.deriveJSON defaultJSON ''DeviceGroupFileDescr)

$(JQ.deriveJSON defaultJSON ''DeviceGroupFileDescrFwd)

$(JQ.deriveJSON defaultJSON ''DeviceFileReq)

$(JQ.deriveJSON defaultJSON ''DeviceFileNone)

$(JQ.deriveJSON defaultJSON ''DeviceRead)

$(JQ.deriveJSON defaultJSON ''DeviceIntro)

$(JQ.deriveJSON defaultJSON ''DeviceCall)

$(JQ.deriveJSON defaultJSON ''DeviceTag)

$(JQ.deriveJSON defaultJSON ''DeviceAction)

$(JQ.deriveJSON defaultJSON ''DeviceGroupEvent)

$(JQ.deriveJSON defaultJSON ''DeviceGroupChange)

$(JQ.deriveJSON defaultJSON ''DeviceGroup)

$(JQ.deriveJSON defaultJSON ''DeviceGroupItem)

-- the messages of the history: after the records that they have inside
$(JQ.deriveJSON defaultJSON ''DeviceHistoryReq)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryDeleted)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryReaction)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryMore)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryItem)

$(JQ.deriveJSON defaultJSON ''DeviceGroupHistoryItem)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryNote)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryPage)

$(JQ.deriveJSON defaultJSON ''DeviceHistoryEnd)

$(JQ.deriveJSON defaultJSON ''DeviceGroupMember)

$(JQ.deriveJSON defaultJSON ''DevicePending)

$(JQ.deriveJSON defaultJSON ''DeviceBundle)

$(JQ.deriveJSON defaultJSON ''DeviceList)

$(JQ.deriveJSON defaultJSON ''DeviceGave)

$(JQ.deriveJSON defaultJSON ''DeviceCaps)

$(JQ.deriveJSON defaultJSON ''DeviceReset)

$(JQ.deriveJSON defaultJSON ''DeviceResetDone)

$(JQ.deriveJSON defaultJSON ''DeviceTombstones)

instance ToJSON DeviceChatMsg where
  toJSON m = J.object $ ("event" .= deviceChatMsgTag m) : maybe [] (\v -> ["params" .= v]) (deviceChatMsgParams m) <> maybe [] (\n -> ["v" .= n]) (deviceChatMsgVersion m) <> maybe [] (\e -> ["e" .= e]) (deviceChatMsgEpoch m)
  toEncoding m = J.pairs $ ("event" .= deviceChatMsgTag m) <> maybe mempty ("params" .=) (deviceChatMsgParams m) <> maybe mempty ("v" .=) (deviceChatMsgVersion m) <> maybe mempty ("e" .=) (deviceChatMsgEpoch m)

instance FromJSON DeviceChatMsg where
  parseJSON = J.withObject "DeviceChatMsg" $ \o ->
    (o .: "event") >>= \case
      "verified" -> pure DCMVerified
      "removed" -> pure DCMRemoved
      "profile" -> DCMProfile <$> o .: "params"
      "contact" -> DCMContact <$> o .: "params"
      "copyEnd" -> DCMCopyEnd <$> o .: "params"
      "item" -> DCMItem <$> o .: "params"
      "change" -> DCMChange <$> o .: "params"
      "group" -> DCMGroup <$> o .: "params"
      "groupMember" -> DCMGroupMember <$> o .: "params"
      "groupItem" -> DCMGroupItem <$> o .: "params"
      "note" -> DCMNote <$> o .: "params"
      "file" -> DCMFile <$> o .: "params"
      "read" -> DCMRead <$> o .: "params"
      "tags" -> DCMTags <$> o .: "params"
      "groupChange" -> DCMGroupChange <$> o .: "params"
      "action" -> DCMAction <$> o .: "params"
      "groupEvent" -> DCMGroupEvent <$> o .: "params"
      "main" -> DCMMain <$> o .: "params" <*> o .:? "v"
      "intro" -> DCMIntro <$> o .: "params"
      "call" -> DCMCall <$> o .: "params"
      "holds" -> DCMHolds <$> o .: "params"
      "abandoned" -> DCMAbandoned <$> o .: "params"
      "ack" -> (\(n, resend) e -> DCMAck n resend (fromMaybe 0 e)) <$> o .: "params" <*> o .:? "e"
      "pending" -> DCMPending <$> o .: "params"
      "fileDescr" -> DCMFileDescr <$> o .: "params"
      "groupFileDescr" -> DCMGroupFileDescr <$> o .: "params"
      "groupFileDescrFwd" -> DCMGroupFileDescrFwd <$> o .: "params"
      "fileReq" -> DCMFileReq <$> o .: "params"
      "fileNone" -> DCMFileNone <$> o .: "params"
      "fileGot" -> DCMFileGot <$> o .: "params"
      "pendingDone" -> DCMPendingDone <$> o .: "params"
      "bundle" -> DCMBundle <$> o .: "params"
      "bundleRcv" -> uncurry DCMBundleRcv <$> o .: "params"
      "deviceList" -> DCMDeviceList <$> o .: "params"
      "historyReq" -> DCMHistoryReq <$> o .: "params"
      "history" -> DCMHistory <$> o .: "params"
      "historyEnd" -> DCMHistoryEnd <$> o .: "params"
      "gave" -> DCMGave <$> o .: "params"
      "caps" -> DCMCaps <$> o .: "params"
      "reset" -> DCMReset <$> o .: "params"
      "resetOk" -> DCMResetOk <$> o .: "params"
      "resetDone" -> DCMResetDone <$> o .: "params"
      "rebuildReq" -> pure DCMRebuildReq
      "tombstones" -> DCMTombstones <$> o .: "params"
      tag -> pure $ DCMUnknown tag

deviceChatMsgTag :: DeviceChatMsg -> Text
deviceChatMsgTag = \case
  DCMVerified -> "verified"
  DCMRemoved -> "removed"
  DCMHolds _ -> "holds"
  DCMAbandoned _ -> "abandoned"
  DCMAck {} -> "ack"
  DCMProfile _ -> "profile"
  DCMContact _ -> "contact"
  DCMCopyEnd _ -> "copyEnd"
  DCMItem _ -> "item"
  DCMChange _ -> "change"
  DCMGroup _ -> "group"
  DCMGroupMember _ -> "groupMember"
  DCMGroupItem _ -> "groupItem"
  DCMNote _ -> "note"
  DCMFile _ -> "file"
  DCMRead _ -> "read"
  DCMTags _ -> "tags"
  DCMGroupChange _ -> "groupChange"
  DCMAction _ -> "action"
  DCMGroupEvent _ -> "groupEvent"
  DCMMain _ _ -> "main"
  DCMIntro _ -> "intro"
  DCMCall _ -> "call"
  DCMPending _ -> "pending"
  DCMFileDescr _ -> "fileDescr"
  DCMGroupFileDescr _ -> "groupFileDescr"
  DCMGroupFileDescrFwd _ -> "groupFileDescrFwd"
  DCMFileReq _ -> "fileReq"
  DCMFileNone _ -> "fileNone"
  DCMFileGot _ -> "fileGot"
  DCMPendingDone _ -> "pendingDone"
  DCMBundle _ -> "bundle"
  DCMBundleRcv _ _ -> "bundleRcv"
  DCMDeviceList _ -> "deviceList"
  DCMHistoryReq _ -> "historyReq"
  DCMHistory _ -> "history"
  DCMHistoryEnd _ -> "historyEnd"
  DCMGave _ -> "gave"
  DCMCaps _ -> "caps"
  DCMReset _ -> "reset"
  DCMResetOk _ -> "resetOk"
  DCMResetDone _ -> "resetDone"
  DCMRebuildReq -> "rebuildReq"
  DCMTombstones _ -> "tombstones"
  DCMUnknown tag -> tag

-- The version of a message, written beside its "params": only the choice of the main device has one (see DCMMain).
deviceChatMsgVersion :: DeviceChatMsg -> Maybe Int64
deviceChatMsgVersion = \case
  DCMMain _ n -> n
  _ -> Nothing

-- The epoch of the numbers of an acknowledgement, written beside its "params" (see DCMAck); none for epoch 0, as a
-- device with an earlier version sends it.
deviceChatMsgEpoch :: DeviceChatMsg -> Maybe Int64
deviceChatMsgEpoch = \case
  DCMAck _ _ e | e /= 0 -> Just e
  _ -> Nothing

deviceChatMsgParams :: DeviceChatMsg -> Maybe JT.Value
deviceChatMsgParams = \case
  DCMIntro i -> Just $ toJSON i
  DCMCall c -> Just $ toJSON c
  DCMHolds cs -> Just $ toJSON cs
  DCMAbandoned cs -> Just $ toJSON cs
  DCMAck n resend _ -> Just $ toJSON (n, resend)
  DCMProfile p -> Just $ toJSON p
  DCMContact c -> Just $ toJSON c
  DCMCopyEnd n -> Just $ toJSON n
  DCMItem i -> Just $ toJSON i
  DCMChange c -> Just $ toJSON c
  DCMGroup g -> Just $ toJSON g
  DCMGroupMember m -> Just $ toJSON m
  DCMGroupItem i -> Just $ toJSON i
  DCMNote n -> Just $ toJSON n
  DCMFile f -> Just $ toJSON f
  DCMRead r -> Just $ toJSON r
  DCMTags ts -> Just $ toJSON ts
  DCMGroupChange c -> Just $ toJSON c
  DCMAction a -> Just $ toJSON a
  DCMGroupEvent e -> Just $ toJSON e
  DCMMain m _ -> Just $ toJSON m
  DCMPending p -> Just $ toJSON p
  DCMFileDescr d -> Just $ toJSON d
  DCMGroupFileDescr d -> Just $ toJSON d
  DCMGroupFileDescrFwd d -> Just $ toJSON d
  DCMFileReq r -> Just $ toJSON r
  DCMFileNone n -> Just $ toJSON n
  DCMFileGot r -> Just $ toJSON r
  DCMPendingDone u -> Just $ toJSON u
  DCMBundle b -> Just $ toJSON b
  DCMBundleRcv n ok -> Just $ toJSON (n, ok)
  DCMDeviceList l -> Just $ toJSON l
  DCMHistoryReq r -> Just $ toJSON r
  DCMHistory p -> Just $ toJSON p
  DCMHistoryEnd e -> Just $ toJSON e
  DCMGave g -> Just $ toJSON g
  DCMCaps c -> Just $ toJSON c
  DCMReset r -> Just $ toJSON r
  DCMResetOk e -> Just $ toJSON e
  DCMResetDone d -> Just $ toJSON d
  DCMRebuildReq -> Nothing
  DCMTombstones t -> Just $ toJSON t
  _ -> Nothing

$(JQ.deriveJSON defaultJSON ''Device)

$(JQ.deriveJSON defaultJSON ''DeviceInfo)
