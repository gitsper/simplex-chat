{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeOperators #-}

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
    setDeviceIntroduced,
    getOwnDeviceUid,
    setDeviceUid,
    getDeviceUid,
    getDeviceByUid,
    getDeviceIntroduced,
    createDeviceContact,
    getActiveUserDevices,
    getDeviceMode,
    setDeviceMode,
    getConnHeld,
    createPendingSend,
    keepPendingChange,
    takePendingChanges,
    addDeviceReaction,
    setDeviceGroupReaction,
    createDeviceAction,
    getMainDevice,
    setMainDevice,
    DeviceHistoryState (..),
    HistoryChat (..),
    getDeviceHistory,
    getDeviceHistoryByReq,
    setDeviceHistory,
    getOldestHistoryItem,
    createDeviceHistoryRows,
    getIncompleteHistoryChats,
    clearDeviceHistoryReq,
    touchDeviceHistoryReqs,
    setDeviceHistoryAsked,
    setDeviceHistoryComplete,
    getHistoryItemIds,
    getHistoryGroupPage,
    getHistoryNoteIds,
    getHistoryReactions,
    getHistoryFile,
    createHistoryFile,
    setItemEdited,
    setItemMarkedDeleted,
    getUserConnsHeld,
    getGroupMemberConns,
    getConnsSendingFiles,
    getDeviceSndSeqs,
    getUserLeasedConns,
    setConnsHolder,
    filterConnsHeldBy,
    setDeviceSeen,
    getDeviceFlow,
    setDeviceFlow,
    getDeviceRcvSeq,
    setDeviceRcvSeq,
    outboxAdd,
    outboxToHand,
    outboxHanded,
    outboxAcked,
    outboxUnhand,
    outboxUnhandMsg,
    outboxBehind,
    outboxCap,
    deviceToRebuild,
    setDeviceCanReset,
    getDeviceReset,
    markDeviceRebuild,
    setRebuildWanted,
    addTombstone,
    getTombstones,
    getRebuildWanted,
    deviceResetEpoch,
    endDeviceReset,
    acceptDeviceReset,
    getDeviceRcvSeqEpoch,
    getDeviceRcvCopy,
    setDeviceRcvCopy,
    getProfileGroupMemberIds,
    getProfileContactIds,
    getProfileGroupsSince,
    countContactsNamed,
    setItemCreatedAt,
    groupHeldHere,
    clearDeviceGaps,
    recordCopiedItem,
    addDeviceGap,
    nextDeviceGap,
    setDeviceGapReq,
    getDeviceGapByReq,
    getDeviceGapFloor,
    setDeviceGapReached,
    moveDeviceGap,
    deleteDeviceGap,
    clearDeviceGapReqs,
    outboxForBundle,
    bundleDue,
    createSndBundle,
    getSndBundle,
    setSndBundleSent,
    setSndBundleEnded,
    sndBundleUnsent,
    getAckedSndBundles,
    getStaleSndBundles,
    anySndBundles,
    getSentSndBundle,
    deleteSndBundle,
    setSndBundleHold,
    clearSndBundleHolds,
    deleteBundleFileRow,
    getUnsentSndFiles,
    createRcvBundle,
    getRcvBundle,
    setRcvBundleApplied,
    getOpenRcvBundles,
    deleteRcvBundle,
    getChatHolders,
    getConnsOfHolder,
    getChatsElsewhere,
    getChatsWaiting,
    countUserChats,
    getPendingSendContactIds,
    getWaitingFileDescrs,
    setWaitingFileDescrSent,
    createWaitingGroupFileDescr,
    deleteWaitingGroupFileDescr,
    createGroupFwdDescr,
    deleteGroupFwdDescr,
    takeGroupFwdDescrs,
    getWaitingGroupFileDescrs,
    getWaitingGroupFileDescrGroupIds,
    createGroupFwds,
    getGroupFwdConns,
    getGroupFwds,
    deleteGroupFwd,
    getGroupFwdGroupIds,
    getItemRcvFileNoDescr,
    setHistoryRcvFile,
    getHistoryRcvFile,
    historySndFileStatus,
    createHistorySndFile,
    getHistorySndFile,
    getDeviceActions,
    deleteDeviceAction,
    getItemSharedMsgIds,
    getActionTime,
    setActionTime,
    getNoteRefs,
    getNoteIds,
    getChatItemIdsUpTo,
    chatHasItemsAfter,
    getItemIdsBySharedMsgIds,
    getContactIdByConn,
    getLastCallItemId,
    setContactConnVerified,
    setMemberVerified,
    setUserMembershipDeleted,
    removeDeviceReaction,
    getPendingSends,
    setPendingSending,
    pendingWasSent,
    deletePendingSend,
    createPendingGroupSend,
    getPendingGroupSends,
    setPendingGroupSending,
    pendingGroupWasSent,
    deletePendingGroupSend,
    getPendingSendGroupIds,
    getPendingUid,
    getOwnPendings,
    takeOwnPendings,
    createPendingCopy,
    pendingUidExists,
    takePendingCopy,
    getPendingCopy,
    deletePendingCopy,
    getPendingCopiesOf,
    PendingCopy,
    getReadTime,
    getUserConnsNotHeld,
    deleteDevice,
    getUnreadItemIds,
    createDeviceFile,
    getDeviceFile,
    getDeviceFileItem,
    deleteDeviceFile,
    itemHasFile,
    setFileItem,
    acceptDeviceFile,
    setDeviceSndFile,
    attachDeviceSndFile,
    isDeviceSndFile,
    setConnHeld,
    groupHeldElsewhere,
    setItemQuote,
    setItemTimed,
    noteExists,
    getGroupConnsNotHeld,
    getDevice,
    getDevices,
    getForgottenDevicesWaiting,
    getAllDevices,
    pendingSentMessage,
    pendingItemSent,
    setPendingNotTaken,
    pendingUnrecordedMessage,
    agentMsgRecorded,
    messageRecorded,
    setPendingItemMessage,
    setProfileRemoved,
    getProfileRemoved,
    getRemovedProfiles,
    deleteUserDevices,
    getDeviceUser,
    getUserDevice,
    updateDeviceStatus,
    setDeviceName,
    setDeviceLocalVerified,
    setDevicePeerVerified,
    getPendingChange,
    reservePendingChange,
    setPendingChangeDevice,
    clearPendingChange,
    setIntroPending,
    getIntroPending,
    countIntroPending,
    addRemovedUid,
    getRemovedUids,
    isRemovedUid,
    setRemovalUid,
    getRemovalUid,
    getIntroAsked,
    setDeviceIntro,
    getIntroDevice,
    addIntroRemoved,
    isIntroRemoved,
    addGaveWaiting,
    deleteGaveWaiting,
    takeGaveWaiting,
    getGaveWaiting,
    createNotice,
    setNoticeMsg,
    noticeMsgSent,
    noticeMsgFailed,
    noticesUnhand,
    getNoticesToSend,
    getNoticeSent,
    deleteNotices,
    setJoinPending,
    getJoinPending,
    getJoinGate,
    startJoinGate,
    setJoinUids,
    ageJoinUid,
    joinGateReady,
    getAgedJoinUids,
    endJoinGate,
    setJoinMain,
    startHandover,
    getHandoverSeq,
    setHandoverAck,
    getHandoverWaiting,
    getRemovalsInFlight,
    getNoticesInFlight,
    getMainVersion,
    setMainVersion,
    getListWait,
    setListWait,
    getListWaitUids,
    MirrorKey (..),
    createMirrorPending,
    getMirrorsPending,
    deleteMirrorPending,
    sentMirrorPending,
    createSndFileMirror,
    getSndFileMirrors,
    deleteSndFileMirror,
    DeviceFileReqRow (..),
    ItemFileRow (..),
    getItemFileRow,
    getDeviceFileReqByItem,
    getDeviceFileReqById,
    getDeviceFileReqByFile,
    setDeviceFileReq,
    deleteDeviceFileReq,
    getItemFileId,
    getItemChat,
    getFileItemId,
    clearItemFileForAnswer,
    createDeviceFileUpload,
    getDeviceFileUpload,
    getDeviceFileUploadByReq,
    touchDeviceFileUpload,
    getStaleDeviceFileUploads,
    deleteDeviceFileUpload,
    getDeviceArchiveLimit,
    setDeviceArchiveLimit,
    getArchiveCounts,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Int (Int64)
import Data.Text (Text)
import Data.ByteString.Char8 (ByteString)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Simplex.Chat.Devices.Types
import Simplex.Chat.Store.Profiles (getUser)
import Control.Monad (filterM, forM, forM_, join, when)
import Simplex.Chat.Store.Direct (createDirectContact, getContact, updateContactUserPreferences)
import Simplex.Chat.Store.Shared (StoreError (..), createConnection_, createIncognitoProfile_, insertedRowId)
import Simplex.Chat.Protocol (MsgReaction)
import Simplex.FileTransfer.Description (FileDigest (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFileArgs (..))
import Simplex.Chat.Types (MemberId, AgentConnId (..), AgentRcvFileId, AgentSndFileId, ConnStatus (..), ConnType (..), Connection (..), Contact (..), SecurityCode (..), SharedMsgId, StoreCxt, User (..))
import Simplex.Messaging.Protocol (SubscriptionMode (..))
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Agent.Store.AgentStore (firstRow, maybeFirstRow)
import Simplex.Messaging.Agent.Store.DB (BoolInt (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..), Query, (:.) (..))
#else
import Control.Exception (onException)
import Data.Functor (($>))
import qualified Data.Text as T
import Database.SQLite.Simple (Only (..), Query, (:.) (..))
import Simplex.Messaging.Agent.Store.Shared (Migration (..), MigrationConfig (..), MigrationError)
import Simplex.Messaging.Agent.Store.SQLite (closeDBStore, migrateDBSchema)
import Simplex.Messaging.Agent.Store.SQLite.Common (DBOpts (..), DBStore)
#endif

devicesSupported :: Bool
#if defined(dbPostgres)
devicesSupported = False
#else
devicesSupported = True

-- | The list of device migrations in ascending order by name, as the migrations of the chat are: the database
-- gives the migrations it has in the order of their names, and a different order is an error that stops the app
-- (three migrations of one day were not in this order: the app stopped at its second start, 2026-12-16).
-- A new migration gets a name that is after all the names here.
deviceMigrations :: [Migration]
deviceMigrations = sortOn (\Migration {name} -> name) deviceMigrations_

deviceMigrations_ :: [Migration]
deviceMigrations_ =
  [ Migration {name = "d20261215_devices", up = d20261215_devices, down = Just down_d20261215_devices},
    Migration {name = "d20261216_device_pending_sends", up = d20261216_device_pending_sends, down = Just "DROP TABLE device_pending_sends;"},
    Migration {name = "d20261217_device_files", up = d20261217_device_files, down = Just "DROP TABLE device_files;"},
    -- the whole message that waits (with its file and the message it answers), as the command to send it has it
    -- what the user did on another device with a conversation of a profile that is not active here: it is done
    -- when the profile becomes active
    Migration {name = "d20261217_device_actions", up = "CREATE TABLE device_actions(device_action_id INTEGER PRIMARY KEY AUTOINCREMENT, user_id INTEGER NOT NULL REFERENCES users ON DELETE CASCADE, action TEXT NOT NULL, created_at TEXT NOT NULL DEFAULT(datetime('now')));\nCREATE INDEX idx_device_actions_user_id ON device_actions(user_id);", down = Just "DROP INDEX idx_device_actions_user_id;\nDROP TABLE device_actions;"},
    -- the main device of the profile: NULL is this device, a device_id is a device of this profile, -1 is a
    -- device that this device is not connected to. The name is after all the names above (see deviceMigrations).
    Migration {name = "d20261218_device_main", up = "ALTER TABLE device_profiles ADD COLUMN main_device_id INTEGER;", down = Just "ALTER TABLE device_profiles DROP COLUMN main_device_id;"},
    -- When the user last did an action of a kind with a conversation (or with the profile, the key is empty),
    -- on any device: of two actions of one kind the later one stays, on all devices. For "clear" it is the time
    -- up to which the messages of the conversation are removed.
    Migration {name = "d20261219_device_action_times", up = "CREATE TABLE device_action_times(user_id INTEGER NOT NULL REFERENCES users ON DELETE CASCADE, chat_key TEXT NOT NULL, kind TEXT NOT NULL, action_ts TEXT NOT NULL, PRIMARY KEY (user_id, chat_key, kind));", down = Just "DROP TABLE device_action_times;"},
    -- The device was made known by another device of the profile (see DeviceIntro): no code, no copy of the profile.
    Migration {name = "d20261220_device_introduced", up = "ALTER TABLE devices ADD COLUMN introduced INTEGER NOT NULL DEFAULT 0;", down = Just "ALTER TABLE devices DROP COLUMN introduced;"},
    -- device_uid: see DeviceInfo. In device_profiles it is the uid of this device in the profile.
    Migration {name = "d20261221_device_uid", up = "ALTER TABLE devices ADD COLUMN device_uid TEXT; ALTER TABLE device_profiles ADD COLUMN device_uid TEXT;", down = Just "ALTER TABLE devices DROP COLUMN device_uid; ALTER TABLE device_profiles DROP COLUMN device_uid;"},
    -- Changes of messages (reactions, edits, deletions, receipts) that came from a device before the message
    -- itself: the message and its change can come from two devices, in any order. See keepPendingChange.
    Migration {name = "d20261222_device_pending_changes", up = "CREATE TABLE device_pending_changes(pending_change_id INTEGER PRIMARY KEY AUTOINCREMENT, user_id INTEGER NOT NULL REFERENCES users ON DELETE CASCADE, shared_msg_id BLOB NOT NULL, change TEXT NOT NULL, created_at TEXT NOT NULL);\nCREATE INDEX idx_device_pending_changes_msg ON device_pending_changes(user_id, shared_msg_id);", down = Just "DROP INDEX idx_device_pending_changes_msg;\nDROP TABLE device_pending_changes;"},
    -- The device that has the connection, as it said (see DCMHolds): NULL when this device has it, or does not know.
    Migration {name = "d20261223_device_lease_holder", up = "ALTER TABLE device_leases ADD COLUMN holder_device_id INTEGER;", down = Just "ALTER TABLE device_leases DROP COLUMN holder_device_id;"},
    Migration {name = "d20261223_device_last_seen", up = "ALTER TABLE devices ADD COLUMN last_seen_at TEXT;", down = Just "ALTER TABLE devices DROP COLUMN last_seen_at;"},
    Migration {name = "d20261224_device_outbox", up = d20261224_device_outbox, down = Just down_d20261224_device_outbox},
    Migration {name = "d20261217_device_pending_composed", up = "ALTER TABLE device_pending_sends ADD COLUMN composed_msg TEXT;", down = Just "ALTER TABLE device_pending_sends DROP COLUMN composed_msg;"},
    -- The last item of the conversation when this device began to send the waiting message: a chat that stopped
    -- after the message was sent and before its row was deleted finds the sent item after it, and does not send again.
    Migration {name = "d20261225_device_pending_sending", up = "ALTER TABLE device_pending_sends ADD COLUMN sending_after INTEGER;", down = Just "ALTER TABLE device_pending_sends DROP COLUMN sending_after;"},
    Migration {name = "d20261226_device_pending_group_sends", up = d20261226_device_pending_group_sends, down = Just "DROP INDEX idx_device_pending_group_sends_group;\nDROP TABLE device_pending_group_sends;"},
    Migration {name = "d20261227_device_pending_copies", up = d20261227_device_pending_copies, down = Just down_d20261227_device_pending_copies},
    -- How far back this device has the history of a conversation, and what it asked another device for (see
    -- DeviceHistoryState). The place in this list does not matter, the name does (see deviceMigrations).
    Migration {name = "d20261231_device_history", up = d20261231_device_history, down = Just "DROP TABLE device_history;"},
    -- asked_at: the user asked for the older messages of the conversation: the background copy does it first.
    Migration {name = "d20270103_device_history_sync", up = "ALTER TABLE device_history ADD COLUMN asked_at TEXT;", down = Just "ALTER TABLE device_history DROP COLUMN asked_at;"},
    -- Another device removed this device from the profile, and it left: it takes no conversation of the profile
    -- by force any more (see takeForgotten), until it is a device of the profile again.
    Migration {name = "d20261228_device_removed", up = "ALTER TABLE device_profiles ADD COLUMN removed_at TEXT;", down = Just "ALTER TABLE device_profiles DROP COLUMN removed_at;"},
    -- The last message (messages.message_id) when this device began to send the waiting message: see pendingSentMessage.
    Migration {name = "d20261229_device_pending_sending_msg", up = "ALTER TABLE device_pending_sends ADD COLUMN sending_after_msg INTEGER;", down = Just "ALTER TABLE device_pending_sends DROP COLUMN sending_after_msg;"},
    Migration {name = "d20261230_device_bundles", up = d20261230_device_bundles, down = Just "DROP INDEX idx_device_snd_bundles_device;\nDROP TABLE device_snd_bundles;\nDROP TABLE device_rcv_bundles;"},
    Migration {name = "d20261231_device_membership", up = d20261231_device_membership, down = Just down_d20261231_device_membership},
    Migration {name = "d20270102_device_join_gate", up = d20270102_device_join_gate, down = Just down_d20270102_device_join_gate},
    Migration {name = "d20270103_device_notices", up = d20270103_device_notices, down = Just "ALTER TABLE device_join_uids DROP COLUMN aged;\nDROP INDEX idx_device_notices_device;\nDROP TABLE device_notices;"},
    -- devices.intro_from_id, intro_new_id: on a device that made an invitation for a device that its main device
    -- added ("ask"): the main device, and its number of the new device. A second "ask" for the same device makes no
    -- second invitation, and the invitation is deleted when the main device says that it removed the device before
    -- the invitation was used (E9m, F6).
    Migration {name = "d20270104_device_intro_ids", up = "ALTER TABLE devices ADD COLUMN intro_from_id INTEGER;\nALTER TABLE devices ADD COLUMN intro_new_id INTEGER;", down = Just "ALTER TABLE devices DROP COLUMN intro_from_id;\nALTER TABLE devices DROP COLUMN intro_new_id;"},
    -- device_intro_removed: on a device, the devices that its main device (from_device_id: its record here) said it
    -- removed, by their number on the main device (see "removed" of DeviceIntro). An "ask" for such a device that
    -- is processed later (it failed and is tried again, or the main device sent it twice) makes no invitation: the
    -- invitation would be for a device that is removed, and would stay (E9m; E8, F8).
    Migration {name = "d20270105_device_intro_removed", up = "CREATE TABLE device_intro_removed(user_id INTEGER NOT NULL, from_device_id INTEGER NOT NULL, intro_id INTEGER NOT NULL, created_at TEXT NOT NULL, PRIMARY KEY (user_id, from_device_id, intro_id));", down = Just "DROP TABLE device_intro_removed;"},
    -- device_gave_waiting: the connections that a device that left gave to another device (to_device_id), which did
    -- not say yet that it has them (see DeviceGave): this device takes them by force when it does not say so in
    -- time. Kept, so that the wait starts again when the chat starts (E8, F8).
    Migration {name = "d20270106_device_gave_waiting", up = "CREATE TABLE device_gave_waiting(agent_conn_id BLOB NOT NULL PRIMARY KEY, user_id INTEGER NOT NULL, to_device_id INTEGER NOT NULL, created_at TEXT NOT NULL);", down = Just "DROP TABLE device_gave_waiting;"},
    -- The history of the groups and of the private notes (E9h, H2), as device_history is for the conversations with
    -- contacts, and the files of the messages that came as history (see d20270107_device_history_chats).
    Migration {name = "d20270107_device_history_chats", up = d20270107_device_history_chats, down = Just "DROP TABLE device_history_files;\nDROP TABLE device_history_chats;"},
    -- The main device gives its role to another device (E9m, A5a with F3; see handOverMain in Simplex.Chat.Devices):
    -- the change is recorded as the change of the profile that is not completed (pending_change 'main', the device
    -- that becomes the main device) until every device of the profile answered.
    -- device_profiles.handover_seq: on the main device, the number of its last hand-over (in "handover" of
    -- DeviceIntro; an answer with another number is of a hand-over that was stopped).
    -- devices.handover_ack: on the main device, the number of the hand-over that the device answered last.
    Migration {name = "d20270107_device_main_handover", up = "ALTER TABLE device_profiles ADD COLUMN handover_seq INTEGER;\nALTER TABLE devices ADD COLUMN handover_ack INTEGER;", down = Just "ALTER TABLE device_profiles DROP COLUMN handover_seq;\nALTER TABLE devices DROP COLUMN handover_ack;"},
    -- device_profiles.main_seq, main_uid: the version of the choice of the main device that this device has (E8,
    -- F15; see DCMMain): the number of the choice and the uid of the main device. A choice of another device is
    -- taken only when it is later. The number of a hand-over is greater than main_seq (see startHandover).
    Migration {name = "d20270108_device_main_version", up = "ALTER TABLE device_profiles ADD COLUMN main_seq INTEGER;\nALTER TABLE device_profiles ADD COLUMN main_uid TEXT;", down = Just "ALTER TABLE device_profiles DROP COLUMN main_seq;\nALTER TABLE device_profiles DROP COLUMN main_uid;"},
    -- devices.rebuild_at: this device dropped the numbered messages that waited for the device (see outboxCap), at
    -- this time. It keeps no numbered message for the device until the state of the profile is given to it again
    -- (E9x: the rebuild). NULL: the device gets its messages as usual. The mark goes with the record of the device.
    Migration {name = "d20270108_device_rebuild", up = "ALTER TABLE devices ADD COLUMN rebuild_at TEXT;", down = Just "ALTER TABLE devices DROP COLUMN rebuild_at;"},
    -- device_profiles.list_wait: a message of the main device could not be decrypted here (E8, F19; see
    -- startListWait): 1 while this device waits for the list of the devices from its main device, 2 when the list
    -- came and this device is not connected to every device in it yet (device_list_uids: the uids of the list).
    -- NULL or 0: this device knows the devices of its main device.
    Migration {name = "d20270109_device_list_wait", up = "ALTER TABLE device_profiles ADD COLUMN list_wait INTEGER;\nCREATE TABLE device_list_uids(user_id INTEGER NOT NULL, device_uid TEXT NOT NULL, PRIMARY KEY (user_id, device_uid));", down = Just "DROP TABLE device_list_uids;\nALTER TABLE device_profiles DROP COLUMN list_wait;"},
    -- The rebuild of a device (E9x, increment 5), see d20270110_device_reset.
    Migration {name = "d20270110_device_reset", up = d20270110_device_reset, down = Just down_d20270110_device_reset},
    -- device_profiles.rebuild_wanted: this device asked its main device to rebuild it (DCMRebuildReq) and did not take
    -- a copy from its main device since; the request is sent again when the chat starts and when the main device
    -- changes (E8, F27).
    Migration {name = "d20270111_device_rebuild_wanted", up = "ALTER TABLE device_profiles ADD COLUMN rebuild_wanted INTEGER NOT NULL DEFAULT 0;", down = Just "ALTER TABLE device_profiles DROP COLUMN rebuild_wanted;"},
    -- device_tombstones: the contacts (agent_conn_id) and the groups (group_key, see groupDeviceKey) of the profile
    -- that the user deleted, on this device or on another one, with the time; kept for 21 days (the time that the
    -- devices keep what waits for a device), for the copy of a rebuild (DeviceTombstones, Kacper 2026-12-26).
    Migration {name = "d20270112_device_tombstones", up = d20270112_device_tombstones, down = Just "DROP INDEX idx_device_tombstones_group;\nDROP INDEX idx_device_tombstones_conn;\nDROP TABLE device_tombstones;"},
    -- device_mirror_pending: a message (or the description of a file) that is to be given to the other devices of the
    -- user and was not given to all of them yet (E9d4, see MirrorKey). The row is written before the item, and
    -- deleted when the copies for all devices are kept; a row that a chat that was stopped left is done again when
    -- the chat starts (redoMirrors in Simplex.Chat.Devices).
    Migration {name = "d20270113_device_mirror_pending", up = "CREATE TABLE device_mirror_pending(mirror_pending_id INTEGER PRIMARY KEY AUTOINCREMENT, user_id INTEGER NOT NULL, contact_id INTEGER, group_id INTEGER, group_member_id INTEGER, file_id INTEGER, shared_msg_id BLOB, created_at TEXT NOT NULL);\nCREATE INDEX idx_device_mirror_pending_user ON device_mirror_pending(user_id);", down = Just "DROP INDEX idx_device_mirror_pending_user;\nDROP TABLE device_mirror_pending;"},
    -- device_gaps.item_floor: the last item of the conversation on this device when its gap of a rebuild was made,
    -- before the copy kept any of its messages (see gapItemFloor). A page of the gap that has a message of the copy
    -- did not reach what this device had before (E9h5: the gap ended after its first page, which had messages of
    -- the copy; NULL in a gap made before: as before, any message that is here ends it).
    Migration {name = "d20270114_device_gap_floor", up = "ALTER TABLE device_gaps ADD COLUMN item_floor INTEGER;", down = Just "ALTER TABLE device_gaps DROP COLUMN item_floor;"},
    -- device_file_reqs and device_file_uploads: media on demand between the devices (E9h, H3), see
    -- d20270115_device_file_reqs
    Migration {name = "d20270115_device_file_reqs", up = d20270115_device_file_reqs, down = Just "DROP INDEX idx_device_file_reqs_file;\nDROP INDEX idx_device_file_reqs_item;\nDROP TABLE device_file_reqs;\nDROP TABLE device_file_uploads;"},
    -- device_group_file_descrs: the description of a file that this device sent to a group, for the connection of a
    -- member (snd_files.connection_id), that the agent refused at the end of the upload because another device of
    -- the user had that connection (E9h5g, see groupFileDescrsNotHeld in Simplex.Chat.Devices). The row is deleted
    -- when the description was sent on the connection.
    Migration {name = "d20270115_device_group_file_descrs", up = "CREATE TABLE device_group_file_descrs(user_id INTEGER NOT NULL, group_id INTEGER NOT NULL, file_id INTEGER NOT NULL, connection_id INTEGER NOT NULL, created_at TEXT NOT NULL DEFAULT(datetime('now')), PRIMARY KEY (file_id, connection_id));\nCREATE INDEX idx_device_group_file_descrs_group ON device_group_file_descrs(user_id, group_id);", down = Just "DROP INDEX idx_device_group_file_descrs_group;\nDROP TABLE device_group_file_descrs;"},
    -- device_snd_file_mirrors: the description of a file that the user sent from this device, for another device
    -- (device_id), from the end of the upload until its copy for that device is kept (E9d5). A row that a chat that was
    -- stopped left is given when the chat starts (redoSndFileMirrors in Simplex.Chat.Devices): the agent gives the
    -- descriptions of an upload once, so they are kept here until then.
    Migration {name = "d20270116_e9d5_device_snd_file_mirrors", up = "CREATE TABLE device_snd_file_mirrors(snd_file_mirror_id INTEGER PRIMARY KEY AUTOINCREMENT, user_id INTEGER NOT NULL, file_id INTEGER NOT NULL, device_id INTEGER NOT NULL, file_descr_text TEXT NOT NULL, created_at TEXT NOT NULL);\nCREATE INDEX idx_device_snd_file_mirrors_user ON device_snd_file_mirrors(user_id);", down = Just "DROP INDEX idx_device_snd_file_mirrors_user;\nDROP TABLE device_snd_file_mirrors;"},
    -- device_archive: the size up to which the main device of the profile downloads the files of the messages
    -- without asking (E9h7, H4; see deviceArchiveLimit in Simplex.Chat.Devices). No row: the default, 100 MB.
    Migration {name = "d20270116_e9h7_device_archive", up = "CREATE TABLE device_archive(user_id INTEGER NOT NULL PRIMARY KEY, archive_limit INTEGER NOT NULL);", down = Just "DROP TABLE device_archive;"},
    -- device_group_fwd_descrs: a part of the description of a file of a member (group_member_id, shared_msg_id: the
    -- message of the file) that came to this device, which forwards the messages of that member to other members
    -- and does not have the message: the part (message_id: its record in messages) waits until the device that has
    -- the message says in which scope the host forwards it (E9h5g2, see forwardRelayedGroupFileDescr in
    -- Simplex.Chat.Library.Subscriber). Deleted then; a row that no device answered is deleted after 7 days.
    Migration {name = "d20270118_e9h5g2_device_group_fwd_descrs", up = "CREATE TABLE device_group_fwd_descrs(message_id INTEGER NOT NULL PRIMARY KEY, user_id INTEGER NOT NULL, group_id INTEGER NOT NULL, group_member_id INTEGER NOT NULL, shared_msg_id BLOB NOT NULL, created_at TEXT NOT NULL DEFAULT(datetime('now')));\nCREATE INDEX idx_device_group_fwd_descrs_msg ON device_group_fwd_descrs(user_id, group_id, group_member_id, shared_msg_id);", down = Just "DROP INDEX idx_device_group_fwd_descrs_msg;\nDROP TABLE device_group_fwd_descrs;"},
    -- device_group_fwds: a message of a member that this device forwards to another member of the group (the host
    -- forwards it, x.grp.msg.forward or a batch of them, as the delivery job made it: msg_body), on the connection of
    -- that member (agent_conn_id), which another device of the user had when the job sent (the agent refused it,
    -- CONN NOT_HELD), or a forward on a connection that had such a row (so the order stays). Sent in the order of
    -- group_fwd_id when this device has the connection again and deleted then (E9h5g3, see groupFwdsWait in
    -- Simplex.Chat.Devices). A row of a connection that is deleted, or that waited for 21 days, is deleted.
    Migration {name = "d20270118_e9h5g3_device_group_fwds", up = "CREATE TABLE device_group_fwds(group_fwd_id INTEGER PRIMARY KEY AUTOINCREMENT, user_id INTEGER NOT NULL, group_id INTEGER NOT NULL, agent_conn_id BLOB NOT NULL, notification INTEGER NOT NULL, msg_body BLOB NOT NULL, created_at TEXT NOT NULL DEFAULT(datetime('now')));\nCREATE INDEX idx_device_group_fwds_group ON device_group_fwds(user_id, group_id);", down = Just "DROP INDEX idx_device_group_fwds_group;\nDROP TABLE device_group_fwds;"}
  ]

-- device_file_reqs: the request of this device for the file of a message (chat_item_id) that it does not have (H3):
-- state 'asking' (device_id was asked at asked_at), 'answered' (device_id uploaded it, this device downloads it as
-- file_id), 'unavailable' (every device said that it does not have it: it is not asked for again), 'failed' (no
-- device gave it, and one could later: the user can ask again). tried: the devices that said no in this round, as
-- "<device id>:<reason>" separated by commas. req_json: the request (DeviceFileReq, its id is req_id), to ask the
-- next device. One row per message.
-- device_file_uploads: a file that this device uploaded for the request of another device (file_id: its record in
-- files, without an item; the path there is not the path of the file of the message): deleted from the file servers
-- when that device says that its download ended (DCMFileGot), or after a time without progress. req_json: the
-- request (DeviceFileReq) for the answer.
d20270115_device_file_reqs :: Text
d20270115_device_file_reqs =
  T.unlines
    [ "CREATE TABLE device_file_reqs(",
      "  req_id TEXT NOT NULL PRIMARY KEY,",
      "  user_id INTEGER NOT NULL,",
      "  chat_item_id INTEGER NOT NULL,",
      "  state TEXT NOT NULL,",
      "  device_id INTEGER,",
      "  tried TEXT NOT NULL DEFAULT '',",
      "  file_id INTEGER,",
      "  req_json TEXT NOT NULL,",
      "  asked_at TEXT,",
      "  created_at TEXT NOT NULL,",
      "  updated_at TEXT NOT NULL",
      ");",
      "CREATE INDEX idx_device_file_reqs_item ON device_file_reqs(user_id, chat_item_id);",
      "CREATE INDEX idx_device_file_reqs_file ON device_file_reqs(file_id);",
      "CREATE TABLE device_file_uploads(",
      "  file_id INTEGER NOT NULL PRIMARY KEY,",
      "  user_id INTEGER NOT NULL,",
      "  device_id INTEGER NOT NULL,",
      "  req_id TEXT NOT NULL,",
      "  req_json TEXT NOT NULL,",
      "  file_name TEXT NOT NULL,",
      "  file_size INTEGER NOT NULL,",
      "  file_digest BLOB,",
      "  uploaded INTEGER NOT NULL DEFAULT 0,",
      "  created_at TEXT NOT NULL,",
      "  updated_at TEXT NOT NULL",
      ");"
    ]

-- The rebuild of a device that was capped (see outboxCap and DeviceReset).
-- On the device that sends: can_reset - the device said that it takes a reset (DCMCaps); only such a device is
-- capped. snd_epoch - the epoch of the numbers for the device (the number of the resets sent to it).
-- reset_sent_at - the reset was sent and the device did not answer yet: with rebuild_at, the state "reset sent";
-- the acknowledgements of the device are not taken in it (they are of the numbers before the reset).
-- On the device that receives: rcv_epoch - the epoch of the last reset that it took from the device (its
-- acknowledgements say it); rcv_copy - the reset said that the device, its main device, sends the copy of the
-- profile: until its end, this device keeps the oldest message of each conversation in the copy (device_gaps).
-- device_gaps: the conversations whose messages between what this device had before it was rebuilt and the oldest
-- message of the copy are asked for from the device (device_id), a page at a time before the message (before_msg_id,
-- before_ts; none: the last messages); req_id - the request that waits for its answer; reached - a message of its
-- answer was here before (the gap is filled). chat_kind 'contact' or 'group', chat_id the local id.
d20270110_device_reset :: Text
d20270110_device_reset =
  T.unlines
    [ "ALTER TABLE devices ADD COLUMN can_reset INTEGER NOT NULL DEFAULT 0;",
      "ALTER TABLE devices ADD COLUMN snd_epoch INTEGER NOT NULL DEFAULT 0;",
      "ALTER TABLE devices ADD COLUMN reset_sent_at TEXT;",
      "ALTER TABLE devices ADD COLUMN rcv_epoch INTEGER NOT NULL DEFAULT 0;",
      "ALTER TABLE devices ADD COLUMN rcv_copy INTEGER NOT NULL DEFAULT 0;",
      "CREATE TABLE device_gaps(",
      "  user_id INTEGER NOT NULL,",
      "  chat_kind TEXT NOT NULL,",
      "  chat_id INTEGER NOT NULL,",
      "  device_id INTEGER NOT NULL,",
      "  before_msg_id BLOB,",
      "  before_ts TEXT,",
      "  req_id TEXT,",
      "  reached INTEGER NOT NULL DEFAULT 0,",
      "  PRIMARY KEY (user_id, chat_kind, chat_id)",
      ");"
    ]

d20270112_device_tombstones :: Text
d20270112_device_tombstones =
  T.unlines
    [ "CREATE TABLE device_tombstones(",
      "  user_id INTEGER NOT NULL,",
      "  agent_conn_id BLOB,",
      "  group_key TEXT,",
      "  deleted_at TEXT NOT NULL",
      ");",
      "CREATE UNIQUE INDEX idx_device_tombstones_conn ON device_tombstones(user_id, agent_conn_id);",
      "CREATE UNIQUE INDEX idx_device_tombstones_group ON device_tombstones(user_id, group_key);"
    ]

down_d20270110_device_reset :: Text
down_d20270110_device_reset =
  T.unlines
    [ "DROP TABLE device_gaps;",
      "ALTER TABLE devices DROP COLUMN can_reset;",
      "ALTER TABLE devices DROP COLUMN snd_epoch;",
      "ALTER TABLE devices DROP COLUMN reset_sent_at;",
      "ALTER TABLE devices DROP COLUMN rcv_epoch;",
      "ALTER TABLE devices DROP COLUMN rcv_copy;"
    ]

-- The messages of this device to its other devices that change who is in the profile and which device is its main
-- device, and are sent without a number (E9m, F5): "ask", "removed" and the main device (kind 'ask', 'removed',
-- 'main'), and the notice of the agent to a device that is removed (kind 'lm-removed', no body). They are not in
-- the outbox of numbered messages: a device that is offline for long has a full window there, and they would never
-- reach its router. The agent delivers the messages of a connection in the order it got them, so these messages
-- come to a device in the order they were sent.
-- agent_msg_id: the message of the agent (NULL: it is to be given to the agent, again after a failure). sent: the
-- router accepted it, or refused it for good because the device deleted its queue (the SENT and MERR events of the
-- agent): an 'ask' and an 'lm-removed' age from then (ref_id: the new device of an 'ask'); the other kinds are
-- deleted then.
-- device_join_uids.aged: the main device said that its "ask" to this device aged (it can come before the list).
-- devices.intro_seq is not used any more.
d20270103_device_notices :: Text
d20270103_device_notices =
  T.unlines
    [ "CREATE TABLE device_notices(",
      "  notice_id INTEGER PRIMARY KEY AUTOINCREMENT,",
      "  user_id INTEGER NOT NULL,",
      "  device_id INTEGER NOT NULL,",
      "  kind TEXT NOT NULL,",
      "  ref_id INTEGER,",
      "  body BLOB,",
      "  agent_msg_id INTEGER,",
      "  sent INTEGER NOT NULL DEFAULT 0,",
      "  created_at TEXT NOT NULL",
      ");",
      "CREATE INDEX idx_device_notices_device ON device_notices(device_id, agent_msg_id);",
      "ALTER TABLE device_join_uids ADD COLUMN aged INTEGER;"
    ]

-- A removal is told to the devices after its notice aged, and a new device holds itself until the devices of the
-- profile know it (E9m, A2 and A4).
-- device_profiles.pending_uid: the uid of the device of the removal that is not completed (its record can be gone
-- before the other devices are told).
-- device_profiles.join_gate: on a device that was added to the profile, while it does not ask for conversations,
-- takes none and is not the main device: 1 from the confirmation until the list of the main device came (see
-- DeviceList), 2 while a device of the list is awaited (device_join_uids). NULL or 0: the device takes part.
-- device_profiles.join_main: another device made this device the main device while join_gate was not 0.
-- devices.intro_seq: on the main device, the number of the message with its "ask" for the new device
-- (intro_pending), or of one after it; 0: the message was sent without a number.
-- devices.join_pending: on the main device, 1 from the confirmation of the device that it added until that device
-- said that it takes part ("joined").
d20270102_device_join_gate :: Text
d20270102_device_join_gate =
  T.unlines
    [ "ALTER TABLE device_profiles ADD COLUMN pending_uid TEXT;",
      "ALTER TABLE device_profiles ADD COLUMN join_gate INTEGER;",
      "ALTER TABLE device_profiles ADD COLUMN join_main INTEGER;",
      "ALTER TABLE devices ADD COLUMN intro_seq INTEGER;",
      "ALTER TABLE devices ADD COLUMN join_pending INTEGER;",
      "CREATE TABLE device_join_uids(",
      "  user_id INTEGER NOT NULL,",
      "  device_uid TEXT NOT NULL,",
      "  PRIMARY KEY (user_id, device_uid)",
      ");"
    ]

down_d20270102_device_join_gate :: Text
down_d20270102_device_join_gate =
  T.unlines
    [ "DROP TABLE device_join_uids;",
      "ALTER TABLE devices DROP COLUMN join_pending;",
      "ALTER TABLE devices DROP COLUMN intro_seq;",
      "ALTER TABLE device_profiles DROP COLUMN join_main;",
      "ALTER TABLE device_profiles DROP COLUMN join_gate;",
      "ALTER TABLE device_profiles DROP COLUMN pending_uid;"
    ]

-- Only the main device of a profile adds and removes its devices, one change at a time (E9m).
-- device_profiles.pending_change: the change that this device, the main device, has not completed: 'add' or
-- 'remove', of the device pending_device_id (0 while the command that adds makes the invitation), since pending_at.
-- devices.intro_pending: the main device asked the device for an invitation for the new device with this id (see
-- DeviceIntro), and the device did not answer yet.
-- device_removed_uids: the uids of the devices that were removed from the profile (see DeviceList): of the devices
-- that the main device removed, as this device did it or learnt it, and of the list that a new device got.
d20261231_device_membership :: Text
d20261231_device_membership =
  T.unlines
    [ "ALTER TABLE device_profiles ADD COLUMN pending_change TEXT;",
      "ALTER TABLE device_profiles ADD COLUMN pending_device_id INTEGER;",
      "ALTER TABLE device_profiles ADD COLUMN pending_at TEXT;",
      "ALTER TABLE devices ADD COLUMN intro_pending INTEGER;",
      "CREATE TABLE device_removed_uids(",
      "  user_id INTEGER NOT NULL,",
      "  device_uid TEXT NOT NULL,",
      "  created_at TEXT NOT NULL,",
      "  PRIMARY KEY (user_id, device_uid)",
      ");"
    ]

down_d20261231_device_membership :: Text
down_d20261231_device_membership =
  T.unlines
    [ "DROP TABLE device_removed_uids;",
      "ALTER TABLE devices DROP COLUMN intro_pending;",
      "ALTER TABLE device_profiles DROP COLUMN pending_at;",
      "ALTER TABLE device_profiles DROP COLUMN pending_device_id;",
      "ALTER TABLE device_profiles DROP COLUMN pending_change;"
    ]

-- pending_uid: the name of a waiting message on all devices of the profile (see DevicePending).
-- device_pending_copies: the messages that wait on other devices (device_id: the device that sends it), shown here by
-- chat_item_id. The device that removes the device takes them into its own tables.
d20261227_device_pending_copies :: Text
d20261227_device_pending_copies =
  T.unlines
    [ "ALTER TABLE device_pending_sends ADD COLUMN pending_uid TEXT;",
      "ALTER TABLE device_pending_group_sends ADD COLUMN pending_uid TEXT;",
      "CREATE TABLE device_pending_copies(",
      "  pending_uid TEXT PRIMARY KEY,",
      "  user_id INTEGER NOT NULL,",
      "  device_id INTEGER NOT NULL,",
      "  contact_id INTEGER,",
      "  group_id INTEGER,",
      "  chat_item_id INTEGER NOT NULL,",
      "  msg_text TEXT NOT NULL,",
      "  composed_msg TEXT NOT NULL,",
      "  as_group INTEGER NOT NULL DEFAULT 0,",
      "  sign INTEGER NOT NULL DEFAULT 0,",
      "  created_at TEXT NOT NULL DEFAULT(datetime('now'))",
      ");",
      "CREATE INDEX idx_device_pending_copies_device ON device_pending_copies(device_id);"
    ]

down_d20261227_device_pending_copies :: Text
down_d20261227_device_pending_copies =
  T.unlines
    [ "DROP INDEX idx_device_pending_copies_device;",
      "DROP TABLE device_pending_copies;",
      "ALTER TABLE device_pending_sends DROP COLUMN pending_uid;",
      "ALTER TABLE device_pending_group_sends DROP COLUMN pending_uid;"
    ]

-- The messages to a group that the user sent while another device had connections of its members and did not
-- give them (as device_pending_sends for a contact). composed_msg is the whole message, as_group and sign the
-- options of the command that sends it; sending_after as in device_pending_sends.
d20261226_device_pending_group_sends :: Text
d20261226_device_pending_group_sends =
  T.unlines
    [ "CREATE TABLE device_pending_group_sends(",
      "  pending_id INTEGER PRIMARY KEY AUTOINCREMENT,",
      "  user_id INTEGER NOT NULL,",
      "  group_id INTEGER NOT NULL,",
      "  chat_item_id INTEGER NOT NULL,",
      "  msg_text TEXT NOT NULL,",
      "  composed_msg TEXT NOT NULL,",
      "  as_group INTEGER NOT NULL DEFAULT 0,",
      "  sign INTEGER NOT NULL DEFAULT 0,",
      "  sending_after INTEGER,",
      "  created_at TEXT NOT NULL DEFAULT(datetime('now'))",
      ");",
      "CREATE INDEX idx_device_pending_group_sends_group ON device_pending_group_sends(user_id, group_id);"
    ]

-- The messages for another device of the user, numbered for the device (seq). A message is given to the agent
-- (agent_msg_id, handed_at) while its number is within the window after the last number that the device
-- acknowledged (devices.snd_acked); it is deleted when the device acknowledges it. devices.flow: the device
-- numbers and acknowledges (it sent an acknowledgement at least once); rcv_seq: the last number from the device
-- that this device accepted.
d20261224_device_outbox :: Text
d20261224_device_outbox =
  T.unlines
    [ "CREATE TABLE device_outbox(",
      "  device_id INTEGER NOT NULL,",
      "  seq INTEGER NOT NULL,",
      "  body BLOB NOT NULL,",
      "  agent_msg_id INTEGER,",
      "  handed_at TEXT,",
      "  created_at TEXT NOT NULL,",
      "  PRIMARY KEY (device_id, seq)",
      ") WITHOUT ROWID;",
      "ALTER TABLE devices ADD COLUMN flow INTEGER NOT NULL DEFAULT 0;",
      "ALTER TABLE devices ADD COLUMN snd_seq INTEGER NOT NULL DEFAULT 0;",
      "ALTER TABLE devices ADD COLUMN snd_acked INTEGER NOT NULL DEFAULT 0;",
      "ALTER TABLE devices ADD COLUMN rcv_seq INTEGER NOT NULL DEFAULT 0;"
    ]

down_d20261224_device_outbox :: Text
down_d20261224_device_outbox =
  T.unlines
    [ "DROP TABLE device_outbox;",
      "ALTER TABLE devices DROP COLUMN flow;",
      "ALTER TABLE devices DROP COLUMN snd_seq;",
      "ALTER TABLE devices DROP COLUMN snd_acked;",
      "ALTER TABLE devices DROP COLUMN rcv_seq;"
    ]

-- The files that another device of the user gave for the messages of a conversation: file_id is the file
-- that this device downloads for the item. The row is removed when the download ends.
d20261217_device_files :: Text
d20261217_device_files =
  T.unlines
    [ "CREATE TABLE device_files(",
      "  chat_item_id INTEGER PRIMARY KEY,",
      "  user_id INTEGER NOT NULL,",
      "  file_id INTEGER NOT NULL,",
      "  created_at TEXT NOT NULL DEFAULT(datetime('now'))",
      ");",
      "CREATE INDEX idx_device_files_file ON device_files(user_id, file_id);"
    ]

-- The messages that the user sent while another device had the conversation and did not give it.
-- chat_item_id is the item that shows the message until it is sent.
d20261216_device_pending_sends :: Text
d20261216_device_pending_sends =
  T.unlines
    [ "CREATE TABLE device_pending_sends(",
      "  pending_id INTEGER PRIMARY KEY AUTOINCREMENT,",
      "  user_id INTEGER NOT NULL,",
      "  contact_id INTEGER NOT NULL,",
      "  chat_item_id INTEGER NOT NULL,",
      "  msg_text TEXT NOT NULL,",
      "  created_at TEXT NOT NULL DEFAULT(datetime('now'))",
      ");",
      "CREATE INDEX idx_device_pending_sends_contact ON device_pending_sends(user_id, contact_id);"
    ]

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
      "  initiator INTEGER NOT NULL DEFAULT 0,",
      "  created_at TEXT NOT NULL,",
      "  updated_at TEXT NOT NULL",
      ") STRICT;",
      "CREATE INDEX idx_devices_user_id ON devices(user_id);",
      -- the profiles of the user that can have other devices
      "CREATE TABLE device_profiles(",
      "  user_id INTEGER PRIMARY KEY,",
      "  enabled INTEGER NOT NULL",
      ") STRICT;",
      -- the connections that another device of the user has; a connection without a row is on this device
      "CREATE TABLE device_leases(",
      "  agent_conn_id BLOB PRIMARY KEY,",
      "  held INTEGER NOT NULL",
      ") STRICT;"
    ]

down_d20261215_devices :: Text
down_d20261215_devices =
  T.unlines
    [ "DROP TABLE device_leases;",
      "DROP TABLE device_profiles;",
      "DROP INDEX idx_devices_user_id;",
      "DROP TABLE devices;"
    ]

-- The bundles (see DeviceBundle). device_snd_bundles: a bundle that this device made for the device, by its file.
-- sent: 0 while the file is uploaded; 1 when the upload ended and the device got the description; 2 when the bundle
-- ended without its file (the upload failed, or the device could not get the file). The row stays until the device
-- acknowledges to_seq or for the time of a bundle (see deviceBundleLimit), and no other bundle is made for the
-- device until then: the messages of a bundle that failed go as messages. hold_until: the messages up to to_seq are
-- not given to the agent until this time (the bundle is uploaded, see deviceBundleUploadWait, or the device said
-- that it downloads it). device_rcv_bundles: a bundle that this device downloads from the device, and the number of
-- its messages that were new here (applied) once they are processed.
d20261230_device_bundles :: Text
d20261230_device_bundles =
  T.unlines
    [ "CREATE TABLE device_snd_bundles(",
      "  file_id INTEGER PRIMARY KEY,",
      "  device_id INTEGER NOT NULL,",
      "  from_seq INTEGER NOT NULL,",
      "  to_seq INTEGER NOT NULL,",
      "  sent INTEGER NOT NULL DEFAULT 0,",
      "  hold_until TEXT,",
      "  created_at TEXT NOT NULL",
      ");",
      "CREATE INDEX idx_device_snd_bundles_device ON device_snd_bundles(device_id);",
      "CREATE TABLE device_rcv_bundles(",
      "  file_id INTEGER PRIMARY KEY,",
      "  device_id INTEGER NOT NULL,",
      "  to_seq INTEGER NOT NULL,",
      "  applied INTEGER,",
      "  created_at TEXT NOT NULL",
      ");"
    ]

-- before_msg_id, before_ts: the oldest message of the conversation that this device has from the other devices or
-- asked the older messages before. complete: no device of the profile has older messages. req_id, req_device_id,
-- req_count, req_at: the request that is not answered. tried: the devices that have nothing before the message.
d20261231_device_history :: Text
d20261231_device_history =
  T.unlines
    [ "CREATE TABLE device_history(",
      "  user_id INTEGER NOT NULL,",
      "  contact_id INTEGER NOT NULL,",
      "  before_msg_id BLOB,",
      "  before_ts TEXT,",
      "  complete INTEGER NOT NULL DEFAULT 0,",
      "  req_id TEXT,",
      "  req_device_id INTEGER,",
      "  req_count INTEGER,",
      "  req_at TEXT,",
      "  tried TEXT NOT NULL DEFAULT '',",
      "  updated_at TEXT NOT NULL,",
      "  PRIMARY KEY (user_id, contact_id)",
      ");"
    ]

-- device_history_chats: as device_history, for a group (chat_type 'group', chat_id is the group_id) and for the
-- private notes ('local', the note_folder_id). The conversations with contacts stay in device_history.
-- device_history_files: the file of a message that came as history (see DeviceHistoryFile): the name, the size and
-- the digest that the message does not have, whether the user sent the file, and whether the device that gave the
-- message had the file then. The item has no file record: the file is asked for from a device (E9h, H3).
d20270107_device_history_chats :: Text
d20270107_device_history_chats =
  T.unlines
    [ "CREATE TABLE device_history_chats(",
      "  user_id INTEGER NOT NULL,",
      "  chat_type TEXT NOT NULL,",
      "  chat_id INTEGER NOT NULL,",
      "  before_msg_id BLOB,",
      "  before_ts TEXT,",
      "  complete INTEGER NOT NULL DEFAULT 0,",
      "  req_id TEXT,",
      "  req_device_id INTEGER,",
      "  req_count INTEGER,",
      "  req_at TEXT,",
      "  tried TEXT NOT NULL DEFAULT '',",
      "  updated_at TEXT NOT NULL,",
      "  asked_at TEXT,",
      "  PRIMARY KEY (user_id, chat_type, chat_id)",
      ");",
      "CREATE TABLE device_history_files(",
      "  user_id INTEGER NOT NULL,",
      "  chat_item_id INTEGER NOT NULL PRIMARY KEY,",
      "  file_name TEXT NOT NULL,",
      "  file_size INTEGER NOT NULL,",
      "  file_digest BLOB,",
      "  file_sent INTEGER NOT NULL,",
      "  source_has INTEGER NOT NULL,",
      "  created_at TEXT NOT NULL",
      ");"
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

type DeviceRow = (Int64, AgentConnId, Text, DeviceStatus, BoolInt, BoolInt, BoolInt, UTCTime, Maybe UTCTime, Int)

toDevice :: DeviceRow -> Device
toDevice (dId, acId, dName, status, BI lv, BI pv, BI ini, ts, seen, waiting) =
  Device {deviceId = dId, agentConnId = acId, deviceName = dName, deviceStatus = status, localVerified = lv, peerVerified = pv, initiator = ini, createdAt = ts, lastSeen = seen, waiting, routerQueueFull = Nothing, unreachable = Nothing}

-- | The device numbers and acknowledges its messages (it sent an acknowledgement), and the device of the connection.
getDeviceFlow :: DB.Connection -> AgentConnId -> IO (Maybe (Int64, Bool))
#if defined(dbPostgres)
getDeviceFlow _ _ = pure Nothing
#else
getDeviceFlow db acId =
  maybeFirstRow (\(dId, BI flow) -> (dId, flow)) $ DB.query db "SELECT device_id, flow FROM devices WHERE agent_conn_id = ?" (Only acId)
#endif

setDeviceFlow :: DB.Connection -> Int64 -> IO ()
setDeviceFlow db dId = DB.execute db "UPDATE devices SET flow = 1 WHERE device_id = ?" (Only dId)

getDeviceRcvSeq :: DB.Connection -> Int64 -> IO Int64
getDeviceRcvSeq db dId = maybe 0 fromOnly <$> maybeFirstRow id (DB.query db "SELECT rcv_seq FROM devices WHERE device_id = ?" (Only dId))

setDeviceRcvSeq :: DB.Connection -> Int64 -> Int64 -> IO ()
setDeviceRcvSeq db dId n = DB.execute db "UPDATE devices SET rcv_seq = ? WHERE device_id = ?" (n, dId)

-- | Keeps a message for the device, with the next number.
outboxAdd :: DB.Connection -> Int64 -> ByteString -> IO Int64
outboxAdd db dId body = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET snd_seq = snd_seq + 1 WHERE device_id = ?" (Only dId)
  n <- maybe 0 fromOnly <$> maybeFirstRow id (DB.query db "SELECT snd_seq FROM devices WHERE device_id = ?" (Only dId))
  DB.execute db "INSERT INTO device_outbox (device_id, seq, body, created_at) VALUES (?,?,?,?)" (dId, n, DB.Binary body, ts)
  pure n

-- | The messages to give to the agent now: within the window, and not given, or given so long ago that the
-- router does not have them any more (the routers keep a message for 21 days).
outboxToHand :: DB.Connection -> Int64 -> Int -> IO [(Int64, ByteString)]
outboxToHand db dId window = do
  ts <- getCurrentTime
  map (\(n, DB.Binary body) -> (n, body))
    <$> DB.query
      db
      "SELECT o.seq, o.body FROM device_outbox o JOIN devices d ON d.device_id = o.device_id WHERE o.device_id = ? AND o.seq <= d.snd_acked + ? AND (o.agent_msg_id IS NULL OR o.handed_at < ?) AND NOT EXISTS (SELECT 1 FROM device_snd_bundles b WHERE b.device_id = o.device_id AND o.seq <= b.to_seq AND b.hold_until > ?) ORDER BY o.seq"
      (dId, window, addUTCTime (-outboxHandedTtl) ts, ts)

outboxHandedTtl :: NominalDiffTime
outboxHandedTtl = 20 * 86400

outboxHanded :: DB.Connection -> Int64 -> Int64 -> Int64 -> IO ()
outboxHanded db dId n agentMsgId = do
  ts <- getCurrentTime
  DB.execute db "UPDATE device_outbox SET agent_msg_id = ?, handed_at = ? WHERE device_id = ? AND seq = ?" (agentMsgId, ts, dId, n)

-- | The device has all the messages up to the number.
outboxAcked :: DB.Connection -> Int64 -> Int64 -> IO ()
outboxAcked db dId n = do
  DB.execute db "DELETE FROM device_outbox WHERE device_id = ? AND seq <= ?" (dId, n)
  DB.execute db "UPDATE devices SET snd_acked = ? WHERE device_id = ? AND snd_acked < ? AND snd_seq >= ?" (n, dId, n, n)

-- | The device asks for the messages that it did not acknowledge again.
outboxUnhand :: DB.Connection -> Int64 -> IO ()
outboxUnhand db dId = DB.execute db "UPDATE device_outbox SET agent_msg_id = NULL, handed_at = NULL WHERE device_id = ?" (Only dId)

-- | The agent could not send the message: it is given again with the next messages.
outboxUnhandMsg :: DB.Connection -> Int64 -> Int64 -> IO ()
outboxUnhandMsg db dId agentMsgId =
  DB.execute db "UPDATE device_outbox SET agent_msg_id = NULL, handed_at = NULL WHERE device_id = ? AND agent_msg_id = ?" (dId, agentMsgId)

-- | The device did not acknowledge a whole window of messages: it is offline, or far behind.
outboxBehind :: DB.Connection -> Int64 -> Int -> IO Bool
outboxBehind db dId window =
  maybe False (>= (fromIntegral window :: Int64)) <$> maybeFirstRow fromOnly (DB.query db "SELECT snd_seq - snd_acked FROM devices WHERE device_id = ?" (Only dId))

-- | The cap on what waits for a device (E9x). When more numbered messages than the cap wait for the device and it
-- was not here since the time (awaySince: a device that is here and reads is never over the cap, however much
-- waits: the copy of a large profile has more messages than the cap), or when the first message that waits is
-- older than the time (oldest: the routers do not keep a message for longer): what waits is deleted, and the
-- device is marked (rebuild_at). True: it was over the cap. Nothing waits for it then (snd_acked = snd_seq); the
-- numbers go on from snd_seq until the rebuild starts them again.
-- | A contact or a group of the profile that the user deleted (see d20270112_device_tombstones); the records older
-- than the time given are dropped.
addTombstone :: DB.Connection -> User -> Maybe AgentConnId -> Maybe Text -> UTCTime -> UTCTime -> IO ()
addTombstone db User {userId} conn_ group_ ts pruneBefore = do
  DB.execute db "DELETE FROM device_tombstones WHERE user_id = ? AND deleted_at < ?" (userId, pruneBefore)
  forM_ conn_ $ \c -> do
    DB.execute db "DELETE FROM device_tombstones WHERE user_id = ? AND agent_conn_id = ?" (userId, c)
    DB.execute db "INSERT INTO device_tombstones(user_id, agent_conn_id, deleted_at) VALUES (?,?,?)" (userId, c, ts)
  forM_ group_ $ \k -> do
    DB.execute db "DELETE FROM device_tombstones WHERE user_id = ? AND group_key = ?" (userId, k)
    DB.execute db "INSERT INTO device_tombstones(user_id, group_key, deleted_at) VALUES (?,?,?)" (userId, k, ts)

-- | The contacts and the groups that the user deleted since the time given.
getTombstones :: DB.Connection -> User -> UTCTime -> IO ([AgentConnId], [Text])
getTombstones db User {userId} since = do
  conns <- map (\(Only c) -> AgentConnId c) <$> DB.query db "SELECT agent_conn_id FROM device_tombstones WHERE user_id = ? AND agent_conn_id IS NOT NULL AND deleted_at >= ? ORDER BY deleted_at" (userId, since)
  groups <- map fromOnly <$> DB.query db "SELECT group_key FROM device_tombstones WHERE user_id = ? AND group_key IS NOT NULL AND deleted_at >= ? ORDER BY deleted_at" (userId, since)
  pure (conns, groups)

-- | This device wants a rebuild by its main device (see d20270111_device_rebuild_wanted).
setRebuildWanted :: DB.Connection -> User -> Bool -> IO ()
setRebuildWanted db User {userId} wanted = DB.execute db "UPDATE device_profiles SET rebuild_wanted = ? WHERE user_id = ?" (BI wanted, userId)

getRebuildWanted :: DB.Connection -> User -> IO Bool
getRebuildWanted db User {userId} = maybe False (\(Only (BI w)) -> w) <$> maybeFirstRow id (DB.query db "SELECT rebuild_wanted FROM device_profiles WHERE user_id = ?" (Only userId))

-- | The device asked to be rebuilt (DCMRebuildReq): marked as by the cap (outboxCap), when it takes a reset and is
-- not marked already.
markDeviceRebuild :: DB.Connection -> Int64 -> IO Bool
markDeviceRebuild db dId = do
  canMark <- isJust <$> maybeFirstRow (fromOnly :: Only Int -> Int) (DB.query db "SELECT 1 FROM devices WHERE device_id = ? AND can_reset = 1 AND rebuild_at IS NULL" (Only dId))
  when canMark $ do
    ts <- getCurrentTime
    DB.execute db "DELETE FROM device_outbox WHERE device_id = ?" (Only dId)
    DB.execute db "UPDATE devices SET snd_acked = snd_seq, rebuild_at = ? WHERE device_id = ?" (ts, dId)
  pure canMark

outboxCap :: DB.Connection -> Int64 -> Int -> UTCTime -> UTCTime -> IO Bool
outboxCap db dId cap awaySince oldest = do
  over <-
    isJust
      <$> maybeFirstRow
        (fromOnly :: Only Int -> Int)
        ( DB.query
            db
            "SELECT 1 FROM devices d WHERE d.device_id = ? AND d.can_reset = 1 AND d.rebuild_at IS NULL AND ((d.snd_seq - d.snd_acked > ? AND COALESCE(d.last_seen_at, d.created_at) < ?) OR (SELECT o.created_at FROM device_outbox o WHERE o.device_id = d.device_id ORDER BY o.seq LIMIT 1) < ?)"
            (dId, cap, awaySince, oldest)
        )
  when over $ do
    ts <- getCurrentTime
    DB.execute db "DELETE FROM device_outbox WHERE device_id = ?" (Only dId)
    DB.execute db "UPDATE devices SET snd_acked = snd_seq, rebuild_at = ? WHERE device_id = ?" (ts, dId)
  pure over

-- | This device dropped what waited for the device, and keeps nothing for it until it is rebuilt (see outboxCap).
deviceToRebuild :: DB.Connection -> Int64 -> IO Bool
deviceToRebuild db dId =
  isJust <$> maybeFirstRow (fromOnly :: Only Int -> Int) (DB.query db "SELECT 1 FROM devices WHERE device_id = ? AND rebuild_at IS NOT NULL" (Only dId))

-- | The device said whether it takes a reset (DCMCaps).
setDeviceCanReset :: DB.Connection -> Int64 -> Bool -> IO ()
setDeviceCanReset db dId canReset = DB.execute db "UPDATE devices SET can_reset = ? WHERE device_id = ?" (BI canReset, dId)

-- | The rebuild of the device on this device: it is marked (see outboxCap), when the reset was sent (the state
-- "reset sent", see DeviceReset), and the epoch of the numbers for it.
getDeviceReset :: DB.Connection -> Int64 -> IO (Bool, Maybe UTCTime, Int64)
getDeviceReset db dId =
  maybe (False, Nothing, 0) (\(rebuildAt, sentAt, epoch) -> (isJust (rebuildAt :: Maybe UTCTime), sentAt, epoch))
    <$> maybeFirstRow id (DB.query db "SELECT rebuild_at, reset_sent_at, snd_epoch FROM devices WHERE device_id = ?" (Only dId))

-- | The epoch of the reset for a marked device: a new one when no reset was sent for the mark, the one that was sent
-- otherwise (it is sent again). The time of the reset is now.
deviceResetEpoch :: DB.Connection -> Int64 -> IO Int64
deviceResetEpoch db dId = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET snd_epoch = snd_epoch + 1 WHERE device_id = ? AND rebuild_at IS NOT NULL AND reset_sent_at IS NULL" (Only dId)
  DB.execute db "UPDATE devices SET reset_sent_at = ? WHERE device_id = ? AND rebuild_at IS NOT NULL" (ts, dId)
  maybe 0 fromOnly <$> maybeFirstRow id (DB.query db "SELECT snd_epoch FROM devices WHERE device_id = ?" (Only dId))

-- | The device answered the reset of this epoch: the numbers for it start again from 1, and the mark is cleared.
-- False: no reset of this epoch waits for the answer (it came twice, or late).
endDeviceReset :: DB.Connection -> Int64 -> Int64 -> IO Bool
endDeviceReset db dId epoch = do
  waits <- isJust <$> maybeFirstRow (fromOnly :: Only Int -> Int) (DB.query db "SELECT 1 FROM devices WHERE device_id = ? AND reset_sent_at IS NOT NULL AND rebuild_at IS NOT NULL AND snd_epoch = ?" (dId, epoch))
  when waits $ do
    DB.execute db "DELETE FROM device_outbox WHERE device_id = ?" (Only dId)
    DB.execute db "UPDATE devices SET snd_seq = 0, snd_acked = 0, rebuild_at = NULL, reset_sent_at = NULL WHERE device_id = ?" (Only dId)
  pure waits

-- | The reset of the device with this epoch, on the device that gets it: taken once for an epoch (True), with the
-- numbers from the device forgotten (rcv_seq), and whether the copy of the profile comes from it (rcv_copy).
-- In one transaction with the epoch: an acknowledgement reads both (getDeviceRcvSeqEpoch).
acceptDeviceReset :: DB.Connection -> Int64 -> Int64 -> Bool -> IO Bool
acceptDeviceReset db dId epoch copy = do
  newer <- isJust <$> maybeFirstRow (fromOnly :: Only Int -> Int) (DB.query db "SELECT 1 FROM devices WHERE device_id = ? AND rcv_epoch < ?" (dId, epoch))
  when newer $ DB.execute db "UPDATE devices SET rcv_epoch = ?, rcv_seq = 0, rcv_copy = ? WHERE device_id = ?" (epoch, BI copy, dId)
  pure newer

-- | The last number from the device that this device has, and the epoch of the numbers (see DCMAck).
getDeviceRcvSeqEpoch :: DB.Connection -> Int64 -> IO (Int64, Int64)
getDeviceRcvSeqEpoch db dId = fromMaybe (0, 0) <$> maybeFirstRow id (DB.query db "SELECT rcv_seq, rcv_epoch FROM devices WHERE device_id = ?" (Only dId))

-- | The copy of the profile of a rebuild comes from the device (see acceptDeviceReset).
getDeviceRcvCopy :: DB.Connection -> Int64 -> IO Bool
getDeviceRcvCopy db dId = maybe False (\(Only (BI copy)) -> copy) <$> maybeFirstRow id (DB.query db "SELECT rcv_copy FROM devices WHERE device_id = ?" (Only dId))

setDeviceRcvCopy :: DB.Connection -> Int64 -> Bool -> IO ()
setDeviceRcvCopy db dId copy = DB.execute db "UPDATE devices SET rcv_copy = ? WHERE device_id = ?" (BI copy, dId)

-- | The groups of the profile and the member id of the user in each (its key for the devices, see groupDeviceKey).
getProfileGroupMemberIds :: DB.Connection -> User -> IO [(Int64, ByteString)]
getProfileGroupMemberIds db User {userId} =
  DB.query db "SELECT group_id, member_id FROM group_members WHERE user_id = ? AND member_category = 'user' ORDER BY group_id" (Only userId)

-- | The contacts of the profile that have a connection (the conversations of a gap, see addDeviceGap).
getProfileContactIds :: DB.Connection -> User -> IO [Int64]
getProfileContactIds db User {userId} =
  map fromOnly <$> DB.query db "SELECT DISTINCT ct.contact_id FROM contacts ct JOIN connections c ON c.contact_id = ct.contact_id WHERE ct.user_id = ? AND ct.deleted = 0 AND c.conn_status != 'deleted' ORDER BY ct.contact_id" (Only userId)

-- | The place of a message of another device in its direct conversation (see receiveDeviceItem).
setItemCreatedAt :: DB.Connection -> Int64 -> UTCTime -> IO ()
setItemCreatedAt db itemId ts = DB.execute db "UPDATE chat_items SET created_at = ? WHERE chat_item_id = ?" (ts, itemId)

-- | The groups of the profile made since the time given (see sendMadeHere).
getProfileGroupsSince :: DB.Connection -> User -> UTCTime -> IO [Int64]
getProfileGroupsSince db User {userId} since =
  map fromOnly <$> DB.query db "SELECT group_id FROM groups WHERE user_id = ? AND created_at >= ? ORDER BY group_id" (userId, since)

-- | For the tests (E9x5b, see deviceMsgWatch): the contacts of the profile with this name that are not deleted.
countContactsNamed :: DB.Connection -> User -> Text -> IO Int
countContactsNamed db User {userId} name =
  maybe 0 fromOnly <$> maybeFirstRow id (DB.query db "SELECT COUNT(1) FROM contacts WHERE user_id = ? AND local_display_name = ? AND deleted = 0" (userId, name))

-- | This device has a connection of a member of the group (one that no other device has).
groupHeldHere :: DB.Connection -> Int64 -> IO Bool
groupHeldHere db groupId =
  isJust
    <$> maybeFirstRow
      (fromOnly :: Only Int -> Int)
      ( DB.query
          db
          "SELECT 1 FROM connections c JOIN group_members m ON m.group_member_id = c.group_member_id LEFT JOIN device_leases l ON l.agent_conn_id = c.agent_conn_id WHERE m.group_id = ? AND c.conn_status != 'deleted' AND COALESCE(l.held, 1) = 1 LIMIT 1"
          (Only groupId)
      )

-- | A rebuild starts: the gaps of an earlier one are not asked for any more (see d20270110_device_reset).
clearDeviceGaps :: DB.Connection -> User -> IO ()
clearDeviceGaps db User {userId} = DB.execute db "DELETE FROM device_gaps WHERE user_id = ?" (Only userId)

-- | A message of the conversation came in the copy of a rebuild: the gap is asked for before the oldest of them.
-- The first one, before it is kept, gives the floor of the gap (gapItemFloor): the last message that the device had.
recordCopiedItem :: DB.Connection -> User -> Text -> Int64 -> Int64 -> SharedMsgId -> UTCTime -> IO ()
recordCopiedItem db user@User {userId} kind chatId dId msgId ts = do
  floorId <- gapItemFloor db user kind chatId
  DB.execute
    db
    "INSERT INTO device_gaps (user_id, chat_kind, chat_id, device_id, before_msg_id, before_ts, item_floor) VALUES (?,?,?,?,?,?,?) ON CONFLICT (user_id, chat_kind, chat_id) DO UPDATE SET before_msg_id = excluded.before_msg_id, before_ts = excluded.before_ts, device_id = excluded.device_id WHERE device_gaps.before_ts IS NULL OR excluded.before_ts < device_gaps.before_ts"
    (userId, kind, chatId, dId, msgId, ts, floorId)

-- | The copy of a rebuild ended: a conversation that had no message in it is asked for from its last messages.
addDeviceGap :: DB.Connection -> User -> Text -> Int64 -> Int64 -> IO ()
addDeviceGap db user@User {userId} kind chatId dId = do
  floorId <- gapItemFloor db user kind chatId
  DB.execute db "INSERT INTO device_gaps (user_id, chat_kind, chat_id, device_id, item_floor) VALUES (?,?,?,?,?) ON CONFLICT (user_id, chat_kind, chat_id) DO NOTHING" (userId, kind, chatId, dId, floorId)

-- | The floor of a gap (d20270114_device_gap_floor): the last item of the conversation when the gap was made, before
-- any message of the copy of the rebuild was kept (0: none). A page of the gap reaches what the device had before
-- only with a message at or below it: a message of the copy is not one (gapPageReached).
gapItemFloor :: DB.Connection -> User -> Text -> Int64 -> IO Int64
gapItemFloor db User {userId} kind chatId =
  fromMaybe 0 . join
    <$> maybeFirstRow
      fromOnly
      ( DB.query
          db
          (if kind == "group" then "SELECT MAX(chat_item_id) FROM chat_items WHERE user_id = ? AND group_id = ?" else "SELECT MAX(chat_item_id) FROM chat_items WHERE user_id = ? AND contact_id = ?")
          (userId, chatId)
      )

-- | E9c2. The last item of a call with the contact, in either direction (see endLostCall).
getLastCallItemId :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getLastCallItemId db User {userId} contactId =
  join
    <$> maybeFirstRow
      fromOnly
      (DB.query db "SELECT MAX(chat_item_id) FROM chat_items WHERE user_id = ? AND contact_id = ? AND item_content_tag IN ('sndCall', 'rcvCall')" (userId, contactId))

-- | The floor of the gap of the request (see gapItemFloor); Nothing for a gap made before it was kept.
getDeviceGapFloor :: DB.Connection -> User -> Text -> IO (Maybe Int64)
getDeviceGapFloor db User {userId} reqId =
  join <$> maybeFirstRow fromOnly (DB.query db "SELECT item_floor FROM device_gaps WHERE user_id = ? AND req_id = ?" (userId, reqId))

-- | The next gap to ask for: none while a request of a gap waits for its answer, or while the copy of a rebuild
-- comes (its oldest messages are not known yet).
nextDeviceGap :: DB.Connection -> User -> IO (Maybe (Text, Int64, Int64, Maybe SharedMsgId, Maybe UTCTime))
nextDeviceGap db User {userId} = do
  busy <-
    isJust
      <$> maybeFirstRow
        (fromOnly :: Only Int -> Int)
        (DB.query db "SELECT 1 FROM device_gaps WHERE user_id = ? AND req_id IS NOT NULL UNION ALL SELECT 1 FROM devices WHERE user_id = ? AND rcv_copy = 1 LIMIT 1" (userId, userId))
  if busy
    then pure Nothing
    else maybeFirstRow id $ DB.query db "SELECT chat_kind, chat_id, device_id, before_msg_id, before_ts FROM device_gaps WHERE user_id = ? ORDER BY chat_kind, chat_id LIMIT 1" (Only userId)

setDeviceGapReq :: DB.Connection -> User -> Text -> Int64 -> Maybe Text -> IO ()
setDeviceGapReq db User {userId} kind chatId reqId =
  DB.execute db "UPDATE device_gaps SET req_id = ?, reached = 0 WHERE user_id = ? AND chat_kind = ? AND chat_id = ?" (reqId, userId, kind, chatId)

-- | The gap that the request is for, and whether a message of its answer was here before.
getDeviceGapByReq :: DB.Connection -> User -> Text -> IO (Maybe (Text, Int64, Bool))
getDeviceGapByReq db User {userId} reqId =
  maybeFirstRow (\(kind, chatId, BI reached) -> (kind, chatId, reached)) $
    DB.query db "SELECT chat_kind, chat_id, reached FROM device_gaps WHERE user_id = ? AND req_id = ?" (userId, reqId)

setDeviceGapReached :: DB.Connection -> User -> Text -> IO ()
setDeviceGapReached db User {userId} reqId = DB.execute db "UPDATE device_gaps SET reached = 1 WHERE user_id = ? AND req_id = ?" (userId, reqId)

-- | The next page of the gap is asked for before the oldest message of the page that came.
moveDeviceGap :: DB.Connection -> User -> Text -> Int64 -> Maybe SharedMsgId -> Maybe UTCTime -> IO ()
moveDeviceGap db User {userId} kind chatId msgId ts =
  DB.execute db "UPDATE device_gaps SET before_msg_id = ?, before_ts = ?, req_id = NULL, reached = 0 WHERE user_id = ? AND chat_kind = ? AND chat_id = ?" (msgId, ts, userId, kind, chatId)

deleteDeviceGap :: DB.Connection -> User -> Text -> Int64 -> IO ()
deleteDeviceGap db User {userId} kind chatId = DB.execute db "DELETE FROM device_gaps WHERE user_id = ? AND chat_kind = ? AND chat_id = ?" (userId, kind, chatId)

-- | When the chat starts: the requests of the gaps that a chat before it made are not waited for (they are asked
-- again; an answer to such a request is not counted, its messages are kept once by their ids).
clearDeviceGapReqs :: DB.Connection -> User -> IO ()
clearDeviceGapReqs db User {userId} = DB.execute db "UPDATE device_gaps SET req_id = NULL, reached = 0 WHERE user_id = ?" (Only userId)

-- | The first messages that wait for the device, for a bundle.
outboxForBundle :: DB.Connection -> Int64 -> Int -> IO [(Int64, ByteString)]
outboxForBundle db dId limit =
  map (\(n, DB.Binary body) -> (n, body))
    <$> DB.query db "SELECT seq, body FROM device_outbox WHERE device_id = ? ORDER BY seq LIMIT ?" (dId, limit)

-- | More messages than the number wait for the device, and this device has no bundle for it: one that is uploaded
-- or that the device downloads, or one that ended without its messages acknowledged (no other bundle is made for
-- them: they go as messages). A bundle that is older than the time of a bundle is removed before this is asked
-- (see getStaleSndBundles).
bundleDue :: DB.Connection -> Int64 -> Int -> IO Bool
bundleDue db dId waiting =
  isJust
    <$> maybeFirstRow
      (fromOnly :: Only Int -> Int)
      ( DB.query
          db
          "SELECT 1 FROM devices d WHERE d.device_id = ? AND d.snd_seq - d.snd_acked > ? AND NOT EXISTS (SELECT 1 FROM device_snd_bundles b WHERE b.device_id = d.device_id)"
          (dId, waiting)
      )

createSndBundle :: DB.Connection -> Int64 -> Int64 -> Int64 -> Int64 -> Maybe UTCTime -> IO ()
createSndBundle db dId fileId fromSeq toSeq holdUntil = do
  ts <- getCurrentTime
  DB.execute db "INSERT INTO device_snd_bundles (file_id, device_id, from_seq, to_seq, hold_until, created_at) VALUES (?,?,?,?,?,?)" (fileId, dId, fromSeq, toSeq, holdUntil, ts)

-- | The bundle of the file: the device and its connection, the first and the last number, and the last number
-- that the device acknowledged.
getSndBundle :: DB.Connection -> Int64 -> IO (Maybe (Int64, AgentConnId, Int64, Int64, Int64))
getSndBundle db fileId =
  maybeFirstRow id $ DB.query db "SELECT b.device_id, d.agent_conn_id, b.from_seq, b.to_seq, d.snd_acked FROM device_snd_bundles b JOIN devices d ON d.device_id = b.device_id WHERE b.file_id = ?" (Only fileId)

-- | The upload ended, and the device gets the description of the file.
setSndBundleSent :: DB.Connection -> Int64 -> IO ()
setSndBundleSent db fileId = DB.execute db "UPDATE device_snd_bundles SET sent = 1 WHERE file_id = ?" (Only fileId)

-- | The bundle ended without its file (the upload failed, or the device could not get the file): its messages are
-- given as messages. The row stays until the device acknowledges them, or for the time of a bundle.
setSndBundleEnded :: DB.Connection -> Int64 -> IO ()
setSndBundleEnded db fileId = DB.execute db "UPDATE device_snd_bundles SET sent = 2, hold_until = NULL WHERE file_id = ?" (Only fileId)

-- | The upload of the bundle of the file did not end yet.
sndBundleUnsent :: DB.Connection -> Int64 -> IO Bool
sndBundleUnsent db fileId =
  isJust <$> maybeFirstRow (fromOnly :: Only Int -> Int) (DB.query db "SELECT 1 FROM device_snd_bundles WHERE file_id = ? AND sent = 0" (Only fileId))

-- | The files of the bundles for the device with all their messages acknowledged, in any state.
getAckedSndBundles :: DB.Connection -> Int64 -> Int64 -> IO [Int64]
getAckedSndBundles db dId n =
  map fromOnly <$> DB.query db "SELECT file_id FROM device_snd_bundles WHERE device_id = ? AND to_seq <= ?" (dId, n)

-- | The files of the bundles of the user that were made before the time, with the state of each (sent).
getStaleSndBundles :: DB.Connection -> UserId -> UTCTime -> IO [(Int64, Int)]
getStaleSndBundles db userId before =
  DB.query db "SELECT b.file_id, b.sent FROM device_snd_bundles b JOIN devices d ON d.device_id = b.device_id WHERE d.user_id = ? AND b.created_at < ?" (userId, before)

-- | This device has a bundle for a device of the user.
anySndBundles :: DB.Connection -> UserId -> IO Bool
anySndBundles db userId =
  isJust <$> maybeFirstRow (fromOnly :: Only Int -> Int) (DB.query db "SELECT 1 FROM device_snd_bundles b JOIN devices d ON d.device_id = b.device_id WHERE d.user_id = ? LIMIT 1" (Only userId))

-- | The file of the bundle for the device that ends with the number and that the device has the description of.
getSentSndBundle :: DB.Connection -> Int64 -> Int64 -> IO (Maybe Int64)
getSentSndBundle db dId toSeq =
  maybeFirstRow fromOnly $ DB.query db "SELECT file_id FROM device_snd_bundles WHERE device_id = ? AND to_seq = ? AND sent = 1" (dId, toSeq)

deleteSndBundle :: DB.Connection -> Int64 -> IO ()
deleteSndBundle db fileId = DB.execute db "DELETE FROM device_snd_bundles WHERE file_id = ?" (Only fileId)

-- | The device downloads the bundle that ends with the number: its messages are not given as messages until the time.
setSndBundleHold :: DB.Connection -> Int64 -> Int64 -> UTCTime -> IO ()
setSndBundleHold db dId toSeq holdUntil =
  DB.execute db "UPDATE device_snd_bundles SET hold_until = ? WHERE device_id = ? AND to_seq = ? AND sent = 1" (holdUntil, dId, toSeq)

-- | The bundles of the user hold no messages any more (when the chat starts: see helloDevices).
clearSndBundleHolds :: DB.Connection -> UserId -> IO ()
clearSndBundleHolds db userId =
  DB.execute db "UPDATE device_snd_bundles SET hold_until = NULL WHERE hold_until IS NOT NULL AND device_id IN (SELECT device_id FROM devices WHERE user_id = ?)" (Only userId)

-- | The record of the file of a bundle (files, and with it rcv_files and the descriptions that are kept with a
-- file): a bundle is not a file of a conversation, and nothing of it is kept when it is done. The numbers of files
-- are not used again (AUTOINCREMENT), so a row of a bundle that stays without its file names no other file.
deleteBundleFileRow :: DB.Connection -> Int64 -> IO ()
deleteBundleFileRow db fileId = DB.execute db "DELETE FROM files WHERE file_id = ?" (Only fileId)

-- | E9h7c: the uploads of files of the contact that have no item and were made since the time (the file of a message
-- that was not sent, see withUnsentUploadsCancelled): the file and the file of the agent.
getUnsentSndFiles :: DB.Connection -> User -> Int64 -> UTCTime -> IO [(Int64, AgentSndFileId)]
getUnsentSndFiles db User {userId} contactId since =
  DB.query
    db
    "SELECT file_id, agent_snd_file_id FROM files WHERE user_id = ? AND contact_id = ? AND chat_item_id IS NULL AND redirect_file_id IS NULL AND agent_snd_file_id IS NOT NULL AND created_at >= ?"
    (userId, contactId, since)

-- | A bundle that this device downloads from the device. The rows of the bundles that were processed are kept for
-- two days (the number of their messages is what shows that a bundle carried messages), without their files. A
-- download that did not end in that time (the agent does not try for longer) is forgotten here, with its file.
createRcvBundle :: DB.Connection -> Int64 -> Int64 -> Int64 -> IO ()
createRcvBundle db dId fileId toSeq = do
  ts <- getCurrentTime
  let old = addUTCTime (-rcvBundleRecordTtl) ts
  DB.execute db "DELETE FROM files WHERE file_id IN (SELECT file_id FROM device_rcv_bundles WHERE applied IS NULL AND created_at < ?)" (Only old)
  DB.execute db "DELETE FROM device_rcv_bundles WHERE created_at < ?" (Only old)
  DB.execute db "INSERT INTO device_rcv_bundles (file_id, device_id, to_seq, created_at) VALUES (?,?,?,?)" (fileId, dId, toSeq, ts)

rcvBundleRecordTtl :: NominalDiffTime
rcvBundleRecordTtl = 2 * 86400

getRcvBundle :: DB.Connection -> Int64 -> IO (Maybe (Int64, Int64))
getRcvBundle db fileId =
  maybeFirstRow id $ DB.query db "SELECT device_id, to_seq FROM device_rcv_bundles WHERE file_id = ?" (Only fileId)

setRcvBundleApplied :: DB.Connection -> Int64 -> Int64 -> IO ()
setRcvBundleApplied db fileId n = DB.execute db "UPDATE device_rcv_bundles SET applied = ? WHERE file_id = ?" (n, fileId)

-- | The files of the bundles from the device that are not downloaded yet and end with the number or before it,
-- with the file of the agent of each: this device has their messages already.
getOpenRcvBundles :: DB.Connection -> Int64 -> Int64 -> IO [(Int64, Maybe AgentRcvFileId)]
getOpenRcvBundles db dId n =
  DB.query db "SELECT b.file_id, r.agent_rcv_file_id FROM device_rcv_bundles b LEFT JOIN rcv_files r ON r.file_id = b.file_id WHERE b.device_id = ? AND b.to_seq <= ? AND b.applied IS NULL" (dId, n)

deleteRcvBundle :: DB.Connection -> Int64 -> IO ()
deleteRcvBundle db fileId = DB.execute db "DELETE FROM device_rcv_bundles WHERE file_id = ?" (Only fileId)

-- | A message came from the device. Written once in a minute at most.
setDeviceSeen :: DB.Connection -> Int64 -> IO ()
setDeviceSeen db deviceId = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET last_seen_at = ? WHERE device_id = ? AND (last_seen_at IS NULL OR last_seen_at < ?)" (ts, deviceId, addUTCTime (-60) ts)

deviceQuery :: Query
deviceQuery = "SELECT device_id, agent_conn_id, device_name, device_status, local_verified, peer_verified, initiator, created_at, last_seen_at, (SELECT COUNT(1) FROM device_outbox o WHERE o.device_id = devices.device_id) FROM devices"

createDevice :: DB.Connection -> User -> AgentConnId -> DeviceStatus -> IO Device
createDevice db User {userId} acId status = do
  ts <- getCurrentTime
  DB.execute
    db
    "INSERT INTO devices (user_id, agent_conn_id, device_status, initiator, created_at, updated_at) VALUES (?,?,?,?,?,?)"
    (userId, acId, status, BI ini, ts, ts)
  dId <- insertedRowId db
  pure $ toDevice (dId, acId, "", status, BI False, BI False, BI ini, ts, Nothing, 0)
  where
    -- the device that makes the invitation has the profile
    ini = status == DSInvited

getDevice :: DB.Connection -> User -> Int64 -> ExceptT StoreError IO Device
getDevice db User {userId} dId =
  ExceptT . firstRow toDevice (SEInternalError $ "device " <> show dId <> " not found") $
    DB.query db (deviceQuery <> " WHERE user_id = ? AND device_id = ?") (userId, dId)

-- | The devices of this profile. The devices are per profile: a profile does not show or use the devices
-- of another profile of the app.
-- | The devices of the profile, without the devices that were removed and whose connection stays until they say
-- that they left (DSForgotten, DSRemoved): for the user and the conversations they are gone.
getDevices :: DB.Connection -> User -> IO [Device]
getDevices db User {userId} = map toDevice <$> DB.query db (deviceQuery <> " WHERE user_id = ? AND device_status NOT IN (?,?) ORDER BY device_id") (userId, DSForgotten, DSRemoved)

-- | E9f3e: the devices that the user forgot on this device and whose notice of the removal (kind 'lm-removed') the
-- router of the device did not accept yet (see getNoticeSent): the list of the devices shows them until then.
getForgottenDevicesWaiting :: DB.Connection -> User -> IO [Device]
getForgottenDevicesWaiting db User {userId} =
  map toDevice
    <$> DB.query
      db
      (deviceQuery <> " WHERE user_id = ? AND device_status = ? AND device_id IN (SELECT device_id FROM device_notices WHERE kind = 'lm-removed' AND COALESCE(ref_id, 0) = 0 GROUP BY device_id HAVING MAX(sent) = 0) ORDER BY device_id")
      (userId, DSForgotten)

-- | Another device removed this device from the profile (see d20261228_device_removed).
setProfileRemoved :: DB.Connection -> User -> Bool -> IO ()
setProfileRemoved db User {userId} removed = do
  ts <- getCurrentTime
  DB.execute db "INSERT INTO device_profiles (user_id, enabled, removed_at) VALUES (?,0,?) ON CONFLICT (user_id) DO UPDATE SET removed_at = EXCLUDED.removed_at" (userId, if removed then Just ts else Nothing)

getProfileRemoved :: DB.Connection -> User -> IO Bool
getProfileRemoved db User {userId} =
  maybe False (\(Only ts) -> isJust (ts :: Maybe UTCTime)) <$> maybeFirstRow id (DB.query db "SELECT removed_at FROM device_profiles WHERE user_id = ?" (Only userId))

-- | The profiles of this client that another device removed from this device (E9y): for the mark in the user picker.
getRemovedProfiles :: DB.Connection -> IO [Int64]
getRemovedProfiles db = map fromOnly <$> DB.query_ db "SELECT user_id FROM device_profiles WHERE removed_at IS NOT NULL ORDER BY user_id"

-- | All device records of the profile, also of the removed devices whose connection stays.
getAllDevices :: DB.Connection -> User -> IO [Device]
getAllDevices db User {userId} = map toDevice <$> DB.query db (deviceQuery <> " WHERE user_id = ? ORDER BY device_id") (Only userId)

-- | Removes the device records of a profile that is deleted (the tables have no foreign keys to users).
deleteUserDevices :: DB.Connection -> User -> IO ()
deleteUserDevices db User {userId} = do
  DB.execute db "DELETE FROM device_leases WHERE agent_conn_id IN (SELECT agent_conn_id FROM connections WHERE user_id = ?)" (Only userId)
  DB.execute db "DELETE FROM device_pending_sends WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_pending_group_sends WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_pending_copies WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_profiles WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_removed_uids WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_history WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_history_chats WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_history_files WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_notices WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_intro_removed WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_gave_waiting WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_join_uids WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_list_uids WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_mirror_pending WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_snd_file_mirrors WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM devices WHERE user_id = ?" (Only userId)

-- | The device and the profile that it belongs to.
getDeviceUser :: DB.Connection -> Int64 -> ExceptT StoreError IO (User, Device)
getDeviceUser db dId = do
  uId <- ExceptT . firstRow fromOnly (SEInternalError $ "device " <> show dId <> " not found") $
    DB.query db "SELECT user_id FROM devices WHERE device_id = ?" (Only dId)
  user <- getUser db uId
  (user,) <$> getDevice db user dId

-- | The device and its user for the connection of the agent, when it is a connection to a device.
getUserDevice :: DB.Connection -> AgentConnId -> IO (Maybe (User, Device))
#if defined(dbPostgres)
getUserDevice _ _ = pure Nothing
#else
getUserDevice db acId =
  maybeFirstRow id (DB.query db "SELECT user_id, device_id, device_name, device_status, local_verified, peer_verified, initiator, created_at, last_seen_at, (SELECT COUNT(1) FROM device_outbox o WHERE o.device_id = devices.device_id) FROM devices WHERE agent_conn_id = ?" (Only acId)) >>= \case
    Just row -> userDevice row
    Nothing -> pure Nothing
  where
    userDevice :: (UserId, Int64, Text, DeviceStatus, BoolInt, BoolInt, BoolInt, UTCTime, Maybe UTCTime, Int) -> IO (Maybe (User, Device))
    userDevice (uId, dId, dName, status, lv, pv, ini, ts, seen, waiting) =
      either (const Nothing) (Just . (,toDevice (dId, acId, dName, status, lv, pv, ini, ts, seen, waiting))) <$> runExceptT (getUser db uId)
#endif

-- | Creates the contact that another device of the user sent, unless there is one for this connection.
-- The connection is ready for the chat; the agent gets it from the device that holds it.
createDeviceContact :: DB.Connection -> StoreCxt -> User -> DeviceContact -> ExceptT StoreError IO (Maybe Contact)
createDeviceContact db cxt user@User {userId} DeviceContact {contactConnId = AgentConnId acId, contactProfile, contactAlias, chatVersion, peerVRange, contactPQSupport, contactUserPrefs, contactShown, contactChatDeleted, contactIncognito, contactCode} = do
  existing <- liftIO $ DB.query db "SELECT contact_id FROM connections WHERE agent_conn_id = ?" (Only (AgentConnId acId)) :: ExceptT StoreError IO [Only (Maybe Int64)]
  case existing of
    -- the contact that this device has gets what the user set for it on the other device
    Only (Just ctId) : _ -> do
      ct <- getContact db cxt user ctId
      forM_ contactUserPrefs $ \prefs -> liftIO $ updateContactUserPreferences db user ct prefs
      pure Nothing
    _ : _ -> pure Nothing
    [] -> do
      ts <- liftIO getCurrentTime
      incognitoId <- liftIO $ forM contactIncognito $ createIncognitoProfile_ db userId ts
      conn@Connection {connId = newConnId} <- liftIO $ createConnection_ db userId ConnContact Nothing acId ConnReady chatVersion peerVRange Nothing Nothing incognitoId 0 ts SMSubscribe contactPQSupport
      liftIO $ setConnHeld db (AgentConnId acId) False
      ct@Contact {contactId} <- createDirectContact db cxt user (conn :: Connection) {localAlias = contactAlias} Nothing contactProfile
      liftIO $ forM_ contactCode $ setDeviceContactCode db newConnId
      forM_ contactUserPrefs $ liftIO . updateContactUserPreferences db user ct
      liftIO $ forM_ contactShown $ \shown -> DB.execute db "UPDATE contacts SET contact_used = ? WHERE contact_id = ?" (BI shown, contactId)
      liftIO $ forM_ contactChatDeleted $ \del -> DB.execute db "UPDATE contacts SET chat_deleted = ? WHERE contact_id = ?" (BI del, contactId)
      Just <$> getContact db cxt user contactId

-- | The security code that the user verified on another device (with the time it was verified there).
setDeviceContactCode :: DB.Connection -> Int64 -> SecurityCode -> IO ()
setDeviceContactCode db connId SecurityCode {securityCode, verifiedAt} =
  DB.execute db "UPDATE connections SET security_code = ?, security_code_verified_at = ? WHERE connection_id = ?" (securityCode, verifiedAt, connId)

-- | The devices of the profile that the user confirmed.
getActiveUserDevices :: DB.Connection -> User -> IO [Device]
#if defined(dbPostgres)
getActiveUserDevices _ _ = pure []
#else
getActiveUserDevices db User {userId} =
  map toDevice <$> DB.query db (deviceQuery <> " WHERE user_id = ? AND device_status = ? ORDER BY device_id") (userId, DSActive)
#endif

-- | The profile can have other devices: the user turned it on for this profile.
getDeviceMode :: DB.Connection -> User -> IO Bool
#if defined(dbPostgres)
getDeviceMode _ _ = pure False
#else
getDeviceMode db User {userId} =
  maybe False (\(Only (BI enabled)) -> enabled) <$> maybeFirstRow id (DB.query db "SELECT enabled FROM device_profiles WHERE user_id = ?" (Only userId))
#endif

setDeviceMode :: DB.Connection -> User -> Bool -> IO ()
setDeviceMode db User {userId} enabled =
  DB.execute db "INSERT INTO device_profiles (user_id, enabled) VALUES (?,?) ON CONFLICT (user_id) DO UPDATE SET enabled = EXCLUDED.enabled" (userId, BI enabled)

-- | This device has the connection (as the chat knows it from the events of the agent).
getConnHeld :: DB.Connection -> AgentConnId -> IO Bool
#if defined(dbPostgres)
getConnHeld _ _ = pure True
#else
getConnHeld db acId =
  maybe True (\(Only (BI held)) -> held) <$> maybeFirstRow id (DB.query db "SELECT held FROM device_leases WHERE agent_conn_id = ?" (Only acId))
#endif

-- | The group has a member connection that this device does not have.
groupHeldElsewhere :: DB.Connection -> Int64 -> IO Bool
#if defined(dbPostgres)
groupHeldElsewhere _ _ = pure False
#else
groupHeldElsewhere db groupId =
  fromOnly . head
    <$> DB.query
      db
      "SELECT EXISTS (SELECT 1 FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id JOIN group_members m ON m.group_member_id = c.group_member_id WHERE m.group_id = ? AND l.held = 0)"
      (Only groupId)
#endif

-- | The private notes of the profile have a note with this text and time.
noteExists :: DB.Connection -> User -> Text -> UTCTime -> IO Bool
noteExists db User {userId} text ts =
  fromOnly . head <$> DB.query db "SELECT EXISTS (SELECT 1 FROM chat_items WHERE user_id = ? AND note_folder_id IS NOT NULL AND item_text = ? AND item_ts = ?)" (userId, text, ts)

-- | Makes the item a disappearing message (for an item that another device of the user gave).
setItemTimed :: DB.Connection -> Int64 -> Int -> Maybe UTCTime -> IO ()
setItemTimed db itemId ttl deleteAt =
  DB.execute db "UPDATE chat_items SET timed_ttl = ?, timed_delete_at = ? WHERE chat_item_id = ?" (ttl, deleteAt, itemId)

-- | Records the message that the item answers (for an item that another device of the user gave).
setItemQuote :: DB.Connection -> Int64 -> DeviceQuote -> IO ()
setItemQuote db itemId DeviceQuote {quoteMsgId, quoteSentAt, quoteContent, quoteSent, quoteMemberId} =
  DB.execute
    db
    "UPDATE chat_items SET quoted_shared_msg_id = ?, quoted_sent_at = ?, quoted_content = ?, quoted_sent = ?, quoted_member_id = ? WHERE chat_item_id = ?"
    (quoteMsgId, quoteSentAt, quoteContent, BI quoteSent, quoteMemberId, itemId)

-- | The member connections of the group that this device does not have.
getGroupConnsNotHeld :: DB.Connection -> Int64 -> IO [AgentConnId]
#if defined(dbPostgres)
getGroupConnsNotHeld _ _ = pure []
#else
getGroupConnsNotHeld db groupId =
  map fromOnly
    <$> DB.query
      db
      "SELECT l.agent_conn_id FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id JOIN group_members m ON m.group_member_id = c.group_member_id WHERE m.group_id = ? AND l.held = 0"
      (Only groupId)
#endif

setConnHeld :: DB.Connection -> AgentConnId -> Bool -> IO ()
setConnHeld db acId held =
  DB.execute db "INSERT INTO device_leases (agent_conn_id, held) VALUES (?,?) ON CONFLICT (agent_conn_id) DO UPDATE SET held = EXCLUDED.held, holder_device_id = CASE WHEN EXCLUDED.held = 1 THEN NULL ELSE holder_device_id END" (acId, BI held)

-- | Another device said that it has the connections. Not recorded for a connection that this device has: the
-- agent of this device knows better (the message can be older than the last move of the connection).
-- | Of these connections, those that this device does not have and that the device has as far as this device knows
-- (or no device is known to have).
filterConnsHeldBy :: DB.Connection -> Int64 -> [AgentConnId] -> IO [AgentConnId]
filterConnsHeldBy db deviceId = filterM $ \acId ->
  not . null <$> (DB.query db "SELECT 1 FROM device_leases WHERE agent_conn_id = ? AND held = 0 AND (holder_device_id IS NULL OR holder_device_id = ?)" (acId, deviceId) :: IO [Only Int])

setConnsHolder :: DB.Connection -> Int64 -> [AgentConnId] -> IO ()
setConnsHolder db deviceId acIds =
  forM_ acIds $ \acId -> DB.execute db "UPDATE device_leases SET holder_device_id = ? WHERE agent_conn_id = ? AND held = 0" (deviceId, acId)

-- | The names of the devices that have the conversations of the profile that this device does not have, where
-- this device knows them: by contact and by group (a group with members on two devices has one of the names).
getChatHolders :: DB.Connection -> User -> IO ([(Int64, Text)], [(Int64, Text)])
getChatHolders db User {userId} = do
  cts <- DB.query db "SELECT c.contact_id, MAX(d.device_name) FROM connections c JOIN device_leases l ON l.agent_conn_id = c.agent_conn_id JOIN devices d ON d.device_id = l.holder_device_id WHERE c.user_id = ? AND l.held = 0 AND c.contact_id IS NOT NULL GROUP BY c.contact_id" (Only userId)
  gs <- DB.query db "SELECT m.group_id, MAX(d.device_name) FROM connections c JOIN device_leases l ON l.agent_conn_id = c.agent_conn_id JOIN devices d ON d.device_id = l.holder_device_id JOIN group_members m ON m.group_member_id = c.group_member_id WHERE c.user_id = ? AND l.held = 0 GROUP BY m.group_id" (Only userId)
  pure (cts, gs)

-- | The connections of the profile that this device does not have and that the device has, as it said.
getConnsOfHolder :: DB.Connection -> User -> Int64 -> IO [AgentConnId]
getConnsOfHolder db User {userId} deviceId =
  map fromOnly <$> DB.query db "SELECT l.agent_conn_id FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id WHERE c.user_id = ? AND l.held = 0 AND l.holder_device_id = ?" (userId, deviceId)

-- | A reaction that another device of the user gives: there is no message of this device that made it.
addDeviceReaction :: DB.Connection -> Int64 -> SharedMsgId -> Bool -> MsgReaction -> UTCTime -> IO ()
addDeviceReaction db contactId sharedMsgId sent reaction ts = do
  DB.execute db "DELETE FROM chat_item_reactions WHERE contact_id = ? AND shared_msg_id = ? AND reaction_sent = ? AND reaction = ?" (contactId, sharedMsgId, BI sent, reaction)
  DB.execute db "INSERT INTO chat_item_reactions (contact_id, shared_msg_id, reaction_sent, reaction, reaction_ts) VALUES (?,?,?,?,?)" (contactId, sharedMsgId, BI sent, reaction, ts)

-- | The reaction of the user (sent) or of a member to a message of a group, without the message that made it.
setDeviceGroupReaction :: DB.Connection -> Int64 -> Int64 -> Maybe MemberId -> SharedMsgId -> Bool -> MsgReaction -> Bool -> UTCTime -> IO ()
setDeviceGroupReaction db groupId groupMemberId itemMemberId sharedMsgId sent reaction add ts = do
  DB.execute db "DELETE FROM chat_item_reactions WHERE group_id = ? AND group_member_id = ? AND shared_msg_id = ? AND item_member_id IS NOT DISTINCT FROM ? AND reaction_sent = ? AND reaction = ?" (groupId, groupMemberId, sharedMsgId, itemMemberId, BI sent, reaction)
  when add $
    DB.execute db "INSERT INTO chat_item_reactions (group_id, group_member_id, item_member_id, shared_msg_id, reaction_sent, reaction, reaction_ts) VALUES (?,?,?,?,?,?,?)" (groupId, groupMemberId, itemMemberId, sharedMsgId, BI sent, reaction, ts)

removeDeviceReaction :: DB.Connection -> Int64 -> SharedMsgId -> Bool -> MsgReaction -> IO ()
removeDeviceReaction db contactId sharedMsgId sent reaction =
  DB.execute db "DELETE FROM chat_item_reactions WHERE contact_id = ? AND shared_msg_id = ? AND reaction_sent = ? AND reaction = ?" (contactId, sharedMsgId, BI sent, reaction)

-- | Keeps a change of a message that this device does not have yet. Changes that waited for a week are removed:
-- their messages were deleted here, or never came.
keepPendingChange :: DB.Connection -> User -> SharedMsgId -> Text -> UTCTime -> IO ()
keepPendingChange db User {userId} sharedMsgId change ts = do
  DB.execute db "DELETE FROM device_pending_changes WHERE user_id = ? AND created_at < ?" (userId, addUTCTime (-604800) ts)
  DB.execute db "INSERT INTO device_pending_changes (user_id, shared_msg_id, change, created_at) VALUES (?,?,?,?)" (userId, sharedMsgId, change, ts)

-- | The changes that waited for this message, in the order they came; they do not wait any more.
takePendingChanges :: DB.Connection -> User -> SharedMsgId -> IO [Text]
takePendingChanges db User {userId} sharedMsgId = do
  cs <- map fromOnly <$> DB.query db "SELECT change FROM device_pending_changes WHERE user_id = ? AND shared_msg_id = ? ORDER BY pending_change_id" (userId, sharedMsgId)
  DB.execute db "DELETE FROM device_pending_changes WHERE user_id = ? AND shared_msg_id = ?" (userId, sharedMsgId)
  pure cs

createPendingSend :: DB.Connection -> User -> Int64 -> Int64 -> Text -> Text -> Text -> IO ()
createPendingSend db User {userId} contactId itemId msgText composedMsg uid =
  DB.execute db "INSERT INTO device_pending_sends (user_id, contact_id, chat_item_id, msg_text, composed_msg, pending_uid) VALUES (?,?,?,?,?,?)" (userId, contactId, itemId, msgText, composedMsg, uid)

-- | (pending id, chat item id, text, the whole message), in the order of sending.
-- A message that waited since a version that kept only the text has no whole message.
getPendingSends :: DB.Connection -> User -> Int64 -> IO [(Int64, Int64, Text, Maybe Text)]
getPendingSends db User {userId} contactId =
  DB.query db "SELECT pending_id, chat_item_id, msg_text, composed_msg FROM device_pending_sends WHERE user_id = ? AND contact_id = ? ORDER BY pending_id" (userId, contactId)

-- | Marks the waiting message as being sent, with the last item of the conversation at this moment.
setPendingSending :: DB.Connection -> User -> Int64 -> Int64 -> IO ()
setPendingSending db User {userId} contactId pendingId =
  DB.execute
    db
    "UPDATE device_pending_sends SET sending_after = (SELECT COALESCE(MAX(chat_item_id), 0) FROM chat_items WHERE user_id = ? AND contact_id = ?), sending_after_msg = (SELECT COALESCE(MAX(message_id), 0) FROM messages) WHERE pending_id = ?"
    (userId, contactId, pendingId)

-- | Whether the waiting message was sent when this device tried the last time: a sent item with its text after
-- the item that was the last one then.
pendingWasSent :: DB.Connection -> User -> Int64 -> Int64 -> IO Bool
pendingWasSent db User {userId} contactId pendingId =
  maybe False (const True) <$> maybeFirstRow (fromOnly :: Only Int64 -> Int64) (
    DB.query
      db
      "SELECT 1 FROM device_pending_sends p JOIN chat_items i ON i.user_id = p.user_id AND i.contact_id = p.contact_id WHERE p.pending_id = ? AND p.user_id = ? AND p.contact_id = ? AND p.sending_after IS NOT NULL AND i.chat_item_id > p.sending_after AND i.item_sent = 1 AND i.item_text = p.msg_text AND i.chat_item_id != p.chat_item_id LIMIT 1"
      (pendingId, userId, contactId))

-- | The message that this device gave the agent for the waiting message when it tried the last time, without its
-- item: the chat stopped after the agent took it and before the item was made (a message came to the contact twice
-- in the random schedules of the tests, runs 116 and 120). A new message to the contact after the mark, that the
-- agent took (its delivery has the ID of the agent), and that no item has: while the waiting messages are sent no
-- other new message goes to the contact (the lock of the contact).
pendingSentMessage :: DB.Connection -> Int64 -> IO (Maybe (Int64, Maybe SharedMsgId))
pendingSentMessage db pendingId =
  maybeFirstRow id $
    DB.query
      db
      "SELECT m.message_id, m.shared_msg_id FROM device_pending_sends p JOIN connections c ON c.contact_id = p.contact_id AND c.user_id = p.user_id JOIN msg_deliveries d ON d.connection_id = c.connection_id JOIN messages m ON m.message_id = d.message_id WHERE p.pending_id = ? AND p.sending_after_msg IS NOT NULL AND m.message_id > p.sending_after_msg AND m.msg_sent = 1 AND m.chat_msg_event = 'x.msg.new' AND d.agent_msg_id IS NOT NULL AND m.message_id NOT IN (SELECT message_id FROM chat_item_messages) ORDER BY m.message_id LIMIT 1"
      (Only pendingId)

-- | The item that waited is the item of a message already (setPendingItemMessage): the chat stopped after that and
-- before the row of the waiting message was removed. pendingSentMessage does not find the message any more (it has
-- an item), and the message was sent again (E9d2).
pendingItemSent :: DB.Connection -> Int64 -> IO Bool
pendingItemSent db itemId =
  not . null <$> (DB.query db "SELECT 1 FROM chat_item_messages WHERE chat_item_id = ? LIMIT 1" (Only itemId) :: IO [Only Int64])

-- | The try to send the waiting message ended and the agent took nothing (it refused the message: another device
-- has the conversation): the messages that the try made are not looked at any more (pendingUnrecordedMessage).
-- Only the mark of the messages moves: the mark of the items stays where the try put it.
setPendingNotTaken :: DB.Connection -> Int64 -> IO ()
setPendingNotTaken db pendingId =
  DB.execute db "UPDATE device_pending_sends SET sending_after_msg = (SELECT COALESCE(MAX(message_id), 0) FROM messages) WHERE pending_id = ? AND sending_after_msg IS NOT NULL" (Only pendingId)

-- | The message that the last try to send the waiting message made, when the chat has no record that the agent took
-- it (E9d2). The chat makes the message, the agent takes it (sendMessages, in the database of the agent), and only
-- then the chat records the number that the agent gave it (createSndMsgDelivery). A chat that stopped between the
-- two had no record, and sent the waiting message again while the agent delivered the first one: the contact got
-- the message twice. The agent is asked (getSentMsgIdsAfter). A message without a record is not a sign that the
-- agent took it: the agent refuses a message when another device has the conversation, and the message stays too.
-- (connection, connection of the agent, message, the largest number of a message of the agent that the chat had a
-- record of for the connection when the try began: a message that the agent took in the try has a larger one)
pendingUnrecordedMessage :: DB.Connection -> Int64 -> IO (Maybe (Int64, AgentConnId, Int64, Int64))
pendingUnrecordedMessage db pendingId =
  maybeFirstRow id $ DB.query db (unrecordedMessageQuery <> " AND p.pending_id = ? ORDER BY m.message_id DESC LIMIT 1") (Only pendingId)

unrecordedMessageQuery :: Query
unrecordedMessageQuery =
  "SELECT c.connection_id, c.agent_conn_id, m.message_id, (SELECT COALESCE(MAX(d.agent_msg_id), 0) FROM msg_deliveries d WHERE d.connection_id = c.connection_id AND d.message_id <= p.sending_after_msg) FROM device_pending_sends p JOIN connections c ON c.contact_id = p.contact_id AND c.user_id = p.user_id JOIN messages m ON m.connection_id = c.connection_id WHERE p.sending_after_msg IS NOT NULL AND m.message_id > p.sending_after_msg AND m.msg_sent = 1 AND m.chat_msg_event = 'x.msg.new' AND NOT EXISTS (SELECT 1 FROM msg_deliveries d2 WHERE d2.message_id = m.message_id)"

-- | The chat has a record of the message of the agent with this number for the connection.
agentMsgRecorded :: DB.Connection -> Int64 -> Int64 -> IO Bool
agentMsgRecorded db connId agentMsgId =
  not . null <$> (DB.query db "SELECT 1 FROM msg_deliveries WHERE connection_id = ? AND agent_msg_id = ? LIMIT 1" (connId, agentMsgId) :: IO [Only Int64])

-- | The chat has a record that the agent took the message.
messageRecorded :: DB.Connection -> Int64 -> IO Bool
messageRecorded db messageId =
  not . null <$> (DB.query db "SELECT 1 FROM msg_deliveries WHERE message_id = ? LIMIT 1" (Only messageId) :: IO [Only Int64])

-- | The item that waited is the item of the message that was sent (see pendingSentMessage).
setPendingItemMessage :: DB.Connection -> Int64 -> Int64 -> Maybe SharedMsgId -> IO ()
setPendingItemMessage db itemId messageId sharedMsgId_ = do
  DB.execute db "UPDATE chat_items SET shared_msg_id = ? WHERE chat_item_id = ?" (sharedMsgId_, itemId)
  DB.execute db "INSERT INTO chat_item_messages (chat_item_id, message_id) VALUES (?,?)" (itemId, messageId)

createPendingGroupSend :: DB.Connection -> User -> Int64 -> Int64 -> Text -> Text -> Bool -> Bool -> Text -> IO ()
createPendingGroupSend db User {userId} groupId itemId msgText composedMsg asGroup sign uid =
  DB.execute db "INSERT INTO device_pending_group_sends (user_id, group_id, chat_item_id, msg_text, composed_msg, as_group, sign, pending_uid) VALUES (?,?,?,?,?,?,?,?)" (userId, groupId, itemId, msgText, composedMsg, BI asGroup, BI sign, uid)

-- | The uid of a waiting message of this device (True: of a group), when it has one.
getPendingUid :: DB.Connection -> Bool -> Int64 -> IO (Maybe Text)
getPendingUid db isGroup pendingId =
  join <$> maybeFirstRow fromOnly (DB.query db (if isGroup then "SELECT pending_uid FROM device_pending_group_sends WHERE pending_id = ?" else "SELECT pending_uid FROM device_pending_sends WHERE pending_id = ?") (Only pendingId))

-- | The waiting messages of this device in the profile, with a uid (to give them to another device).
-- (uid, contact connection, group id, whole message, text, as group, sign)
getOwnPendings :: DB.Connection -> User -> IO [(Text, Maybe AgentConnId, Maybe Int64, Text, Text, Bool, Bool)]
getOwnPendings db User {userId} = do
  cts <- DB.query db "SELECT p.pending_uid, c.agent_conn_id, p.composed_msg, p.msg_text FROM device_pending_sends p JOIN connections c ON c.contact_id = p.contact_id AND c.user_id = p.user_id WHERE p.user_id = ? AND p.pending_uid IS NOT NULL AND p.composed_msg IS NOT NULL ORDER BY p.pending_id" (Only userId)
  gs <- DB.query db "SELECT pending_uid, group_id, composed_msg, msg_text, as_group, sign FROM device_pending_group_sends WHERE user_id = ? AND pending_uid IS NOT NULL ORDER BY pending_id" (Only userId)
  pure $ [(u, Just c, Nothing, m, t, False, False) | (u, c, m, t) <- cts] <> [(u, Nothing, Just g, m, t, a, s) | (u, g, m, t, BI a, BI s) <- gs]

-- | Removes the waiting messages of this device in the profile (it gave them to another device): their items.
takeOwnPendings :: DB.Connection -> User -> IO [(Either Int64 Int64, Int64)]
takeOwnPendings db User {userId} = do
  cts <- DB.query db "SELECT contact_id, chat_item_id FROM device_pending_sends WHERE user_id = ? AND pending_uid IS NOT NULL AND composed_msg IS NOT NULL" (Only userId)
  gs <- DB.query db "SELECT group_id, chat_item_id FROM device_pending_group_sends WHERE user_id = ? AND pending_uid IS NOT NULL" (Only userId)
  DB.execute db "DELETE FROM device_pending_sends WHERE user_id = ? AND pending_uid IS NOT NULL AND composed_msg IS NOT NULL" (Only userId)
  DB.execute db "DELETE FROM device_pending_group_sends WHERE user_id = ? AND pending_uid IS NOT NULL" (Only userId)
  pure $ [(Left c, i) | (c, i) <- cts] <> [(Right g, i) | (g, i) <- gs]

-- | The copy of a message that waits on another device: a copy that came again (also from another device, which
-- took the message when it removed the first one) replaces the one that is here.
-- | This device has a message to send with this name (it took it from another device).
pendingUidExists :: DB.Connection -> Text -> IO Bool
pendingUidExists db uid =
  not . null <$> (DB.query db "SELECT 1 FROM device_pending_sends WHERE pending_uid = ? UNION ALL SELECT 1 FROM device_pending_group_sends WHERE pending_uid = ? LIMIT 1" (uid, uid) :: IO [Only Int])

createPendingCopy :: DB.Connection -> User -> Int64 -> Text -> Either Int64 Int64 -> Int64 -> Text -> Text -> Bool -> Bool -> IO ()
createPendingCopy db User {userId} dId uid chat itemId msgText composedMsg asGroup sign =
  DB.execute
    db
    "INSERT OR REPLACE INTO device_pending_copies (pending_uid, user_id, device_id, contact_id, group_id, chat_item_id, msg_text, composed_msg, as_group, sign) VALUES (?,?,?,?,?,?,?,?,?,?)"
    ((uid, userId, dId, either Just (const Nothing) chat, either (const Nothing) Just chat) :. (itemId, msgText, composedMsg, BI asGroup, BI sign))

-- | Removes the copy and gives it: (contact or group, item, text, whole message, as group, sign).
takePendingCopy :: DB.Connection -> Text -> IO (Maybe PendingCopy)
takePendingCopy db uid = do
  r <- maybeFirstRow pendingCopy $ DB.query db "SELECT pending_uid, contact_id, group_id, chat_item_id, msg_text, composed_msg, as_group, sign FROM device_pending_copies WHERE pending_uid = ?" (Only uid)
  DB.execute db "DELETE FROM device_pending_copies WHERE pending_uid = ?" (Only uid)
  pure r

-- | The copy, which stays (see receivePendingDone, receivePending: a device that stops between two steps finds it
-- when the message of the other device comes again).
getPendingCopy :: DB.Connection -> Text -> IO (Maybe PendingCopy)
getPendingCopy db uid =
  maybeFirstRow pendingCopy $ DB.query db "SELECT pending_uid, contact_id, group_id, chat_item_id, msg_text, composed_msg, as_group, sign FROM device_pending_copies WHERE pending_uid = ?" (Only uid)

deletePendingCopy :: DB.Connection -> Text -> IO ()
deletePendingCopy db uid = DB.execute db "DELETE FROM device_pending_copies WHERE pending_uid = ?" (Only uid)

-- | The copies of the messages that wait on a device, in their order; they are removed.
getPendingCopiesOf :: DB.Connection -> Int64 -> IO [PendingCopy]
getPendingCopiesOf db dId = do
  rs <- map pendingCopy <$> DB.query db "SELECT pending_uid, contact_id, group_id, chat_item_id, msg_text, composed_msg, as_group, sign FROM device_pending_copies WHERE device_id = ? ORDER BY created_at, rowid" (Only dId)
  DB.execute db "DELETE FROM device_pending_copies WHERE device_id = ?" (Only dId)
  pure rs

-- | (uid, contact or group, placeholder item, text, whole message, as group, sign)
type PendingCopy = (Text, Either Int64 Int64, Int64, Text, Text, Bool, Bool)

pendingCopy :: (Text, Maybe Int64, Maybe Int64, Int64, Text, Text, BoolInt, BoolInt) -> PendingCopy
pendingCopy (u, ct, g, i, t, m, BI a, BI s) = (u, maybe (Right $ fromMaybe 0 g) Left ct, i, t, m, a, s)

-- | (pending id, chat item id, text, the whole message, as group, sign), in the order of sending.
getPendingGroupSends :: DB.Connection -> User -> Int64 -> IO [(Int64, Int64, Text, Text, Bool, Bool)]
getPendingGroupSends db User {userId} groupId =
  map (\(p, i, t, c, BI a, BI s) -> (p, i, t, c, a, s))
    <$> DB.query db "SELECT pending_id, chat_item_id, msg_text, composed_msg, as_group, sign FROM device_pending_group_sends WHERE user_id = ? AND group_id = ? ORDER BY pending_id" (userId, groupId)

setPendingGroupSending :: DB.Connection -> User -> Int64 -> Int64 -> IO ()
setPendingGroupSending db User {userId} groupId pendingId =
  DB.execute
    db
    "UPDATE device_pending_group_sends SET sending_after = (SELECT COALESCE(MAX(chat_item_id), 0) FROM chat_items WHERE user_id = ? AND group_id = ?) WHERE pending_id = ?"
    (userId, groupId, pendingId)

-- | As pendingWasSent, for a group.
pendingGroupWasSent :: DB.Connection -> User -> Int64 -> Int64 -> IO Bool
pendingGroupWasSent db User {userId} groupId pendingId =
  maybe False (const True) <$> maybeFirstRow (fromOnly :: Only Int64 -> Int64) (
    DB.query
      db
      "SELECT 1 FROM device_pending_group_sends p JOIN chat_items i ON i.user_id = p.user_id AND i.group_id = p.group_id WHERE p.pending_id = ? AND p.user_id = ? AND p.group_id = ? AND p.sending_after IS NOT NULL AND i.chat_item_id > p.sending_after AND i.item_sent = 1 AND i.item_text = p.msg_text AND i.chat_item_id != p.chat_item_id LIMIT 1"
      (pendingId, userId, groupId))

deletePendingGroupSend :: DB.Connection -> Int64 -> IO ()
deletePendingGroupSend db pendingId = DB.execute db "DELETE FROM device_pending_group_sends WHERE pending_id = ?" (Only pendingId)

-- | The groups of the profile with messages that wait for their connections.
getPendingSendGroupIds :: DB.Connection -> User -> IO [Int64]
getPendingSendGroupIds db User {userId} = map fromOnly <$> DB.query db "SELECT DISTINCT group_id FROM device_pending_group_sends WHERE user_id = ?" (Only userId)

-- | The connections of the profile that another device of the user has.
-- | The contacts for which something waits for the conversation: a message (device_pending_sends), or the
-- description of a file that this device sent (getWaitingFileDescrs).
getPendingSendContactIds :: DB.Connection -> User -> IO [Int64]
getPendingSendContactIds db User {userId} =
  map fromOnly
    <$> DB.query
      db
      ("SELECT contact_id FROM device_pending_sends WHERE user_id = ? UNION SELECT f.contact_id " <> waitingFileDescrsFrom)
      (userId, userId)

-- | The descriptions of the files that this device sent to the contact and that the agent refused because another
-- device of the user had the conversation (see fileDescrNotHeld in Simplex.Chat.Devices): the file was uploaded and
-- its description for the contact is complete, the message has its id and is not deleted, the file is not
-- cancelled, and no message of the description was recorded as delivered (updateSndFTDeliveryXFTP records the last
-- one when the end of the upload sends it). The file, the connection, the message, the description, the expiry.
getWaitingFileDescrs :: DB.Connection -> User -> Int64 -> IO [(Int64, Int64, SharedMsgId, Text, Maybe UTCTime)]
getWaitingFileDescrs db User {userId} contactId =
  DB.query
    db
    ("SELECT f.file_id, s.connection_id, i.shared_msg_id, d.file_descr_text, f.file_expires_at " <> waitingFileDescrsFrom <> " AND f.contact_id = ? ORDER BY f.file_id")
    (userId, contactId)

waitingFileDescrsFrom :: Query
waitingFileDescrsFrom =
  "FROM files f JOIN snd_files s ON s.file_id = f.file_id JOIN xftp_file_descriptions d ON d.file_descr_id = s.file_descr_id JOIN chat_items i ON i.chat_item_id = f.chat_item_id"
    <> " WHERE f.user_id = ? AND f.contact_id IS NOT NULL AND f.protocol = 'xftp' AND f.private_snd_file_descr IS NOT NULL AND COALESCE(f.cancelled, 0) = 0"
    <> " AND s.file_inline IS NULL AND s.last_inline_msg_delivery_id IS NULL AND d.file_descr_complete = 1"
    <> " AND i.item_sent = 1 AND i.shared_msg_id IS NOT NULL AND i.item_deleted = 0"

-- | The description of the file was sent (sendWaitingFileDescrs): the delivery of its last message, as
-- updateSndFTDeliveryXFTP records it, so that the file is complete when the contact got it.
setWaitingFileDescrSent :: DB.Connection -> Int64 -> Int64 -> Int64 -> IO ()
setWaitingFileDescrSent db fileId connId msgDeliveryId =
  DB.execute db "UPDATE snd_files SET last_inline_msg_delivery_id = ? WHERE file_id = ? AND connection_id = ?" (msgDeliveryId, fileId, connId)

-- | E9h5g. The description of the file that this device sent to the group waits for the connection of the member
-- (connection_id), which another device of the user has (groupFileDescrsNotHeld in Simplex.Chat.Devices).
createWaitingGroupFileDescr :: DB.Connection -> User -> Int64 -> Int64 -> Int64 -> IO ()
createWaitingGroupFileDescr db User {userId} groupId fileId connId =
  DB.execute
    db
    "INSERT OR IGNORE INTO device_group_file_descrs (user_id, group_id, file_id, connection_id) VALUES (?,?,?,?)"
    (userId, groupId, fileId, connId)

-- | E9h5g2. A part of the description of a file of a member (gmId, sharedMsgId: the message of the file) that this
-- device got (messageId) and is to forward when the device that has the message answers (device_group_fwd_descrs).
-- What waited for 7 days is deleted here (no device had the message).
createGroupFwdDescr :: DB.Connection -> User -> Int64 -> Int64 -> SharedMsgId -> Int64 -> IO ()
createGroupFwdDescr db User {userId} groupId gmId sharedMsgId messageId = do
  DB.execute_ db "DELETE FROM device_group_fwd_descrs WHERE created_at < datetime('now', '-7 days')"
  DB.execute
    db
    "INSERT OR IGNORE INTO device_group_fwd_descrs (message_id, user_id, group_id, group_member_id, shared_msg_id) VALUES (?,?,?,?,?)"
    (messageId, userId, groupId, gmId, sharedMsgId)

-- | The part was not relayed: it is not waited for.
deleteGroupFwdDescr :: DB.Connection -> Int64 -> IO ()
deleteGroupFwdDescr db messageId = DB.execute db "DELETE FROM device_group_fwd_descrs WHERE message_id = ?" (Only messageId)

-- | The parts that wait for the answer about this message of the member (createGroupFwdDescr), oldest first; they
-- are deleted (a second answer, from another device, finds none).
takeGroupFwdDescrs :: DB.Connection -> User -> Int64 -> Int64 -> SharedMsgId -> IO [Int64]
takeGroupFwdDescrs db User {userId} groupId gmId sharedMsgId = do
  msgIds <-
    map fromOnly
      <$> DB.query
        db
        "SELECT message_id FROM device_group_fwd_descrs WHERE user_id = ? AND group_id = ? AND group_member_id = ? AND shared_msg_id = ? ORDER BY message_id"
        (userId, groupId, gmId, sharedMsgId)
  forM_ msgIds $ deleteGroupFwdDescr db
  pure msgIds

-- | E9h5g3. Forwards of the group that wait for connections of members (device_group_fwds), in the order given:
-- the connection, the notification flag, the body.
createGroupFwds :: DB.Connection -> User -> Int64 -> [(AgentConnId, Bool, ByteString)] -> IO ()
createGroupFwds db User {userId} groupId fwds =
  forM_ fwds $ \(acId, ntf, body) ->
    DB.execute
      db
      "INSERT INTO device_group_fwds (user_id, group_id, agent_conn_id, notification, msg_body) VALUES (?,?,?,?,?)"
      (userId, groupId, acId, BI ntf, DB.Binary body)

-- | E9h5g3. The connections of members of the group with forwards that wait (createGroupFwds).
getGroupFwdConns :: DB.Connection -> User -> Int64 -> IO [AgentConnId]
getGroupFwdConns db User {userId} groupId =
  map fromOnly <$> DB.query db "SELECT DISTINCT agent_conn_id FROM device_group_fwds WHERE user_id = ? AND group_id = ?" (userId, groupId)

-- | E9h5g3. The forwards that wait in the group, oldest first: the row, the connection, the notification flag, the
-- body. The rows of connections that are deleted, and those that waited for 21 days, are deleted first.
getGroupFwds :: DB.Connection -> User -> Int64 -> IO [(Int64, AgentConnId, Bool, ByteString)]
getGroupFwds db User {userId} groupId = do
  DB.execute
    db
    "DELETE FROM device_group_fwds WHERE user_id = ? AND group_id = ? AND (created_at < datetime('now', '-21 days') OR agent_conn_id NOT IN (SELECT agent_conn_id FROM connections WHERE conn_status != 'deleted'))"
    (userId, groupId)
  map (\(fwdId, acId, BI ntf, DB.Binary body) -> (fwdId, acId, ntf, body))
    <$> DB.query
      db
      "SELECT group_fwd_id, agent_conn_id, notification, msg_body FROM device_group_fwds WHERE user_id = ? AND group_id = ? ORDER BY group_fwd_id"
      (userId, groupId)

-- | E9h5g3. The forward was sent (or it is not to be sent any more).
deleteGroupFwd :: DB.Connection -> Int64 -> IO ()
deleteGroupFwd db fwdId = DB.execute db "DELETE FROM device_group_fwds WHERE group_fwd_id = ?" (Only fwdId)

-- | E9h5g3. The groups with forwards that wait.
getGroupFwdGroupIds :: DB.Connection -> User -> IO [Int64]
getGroupFwdGroupIds db User {userId} =
  map fromOnly <$> DB.query db "SELECT DISTINCT group_id FROM device_group_fwds WHERE user_id = ?" (Only userId)

-- | The description was sent on the connection (or it is not to be sent any more).
deleteWaitingGroupFileDescr :: DB.Connection -> Int64 -> Int64 -> IO ()
deleteWaitingGroupFileDescr db fileId connId =
  DB.execute db "DELETE FROM device_group_file_descrs WHERE file_id = ? AND connection_id = ?" (fileId, connId)

-- | The descriptions that wait for connections of members of the group (createWaitingGroupFileDescr), with what
-- sending them needs: the file, the connection (its id and its agent id), the message, the description for that
-- member (as the end of the upload gave it, updateSndFTDescrXFTP), the expiry. A file that was cancelled or whose
-- message was deleted is not sent (as getWaitingFileDescrs for a contact).
getWaitingGroupFileDescrs :: DB.Connection -> User -> Int64 -> IO [(Int64, Int64, AgentConnId, SharedMsgId, Text, Maybe UTCTime)]
getWaitingGroupFileDescrs db User {userId} groupId =
  DB.query
    db
    ( "SELECT w.file_id, w.connection_id, c.agent_conn_id, i.shared_msg_id, d.file_descr_text, f.file_expires_at "
        <> waitingGroupFileDescrsFrom
        <> " AND w.group_id = ? ORDER BY w.file_id, w.connection_id"
    )
    (userId, groupId)

-- | The groups with descriptions that wait for connections of members (as getWaitingGroupFileDescrs has them).
getWaitingGroupFileDescrGroupIds :: DB.Connection -> User -> IO [Int64]
getWaitingGroupFileDescrGroupIds db User {userId} =
  map fromOnly <$> DB.query db ("SELECT DISTINCT w.group_id " <> waitingGroupFileDescrsFrom) (Only userId)

waitingGroupFileDescrsFrom :: Query
waitingGroupFileDescrsFrom =
  "FROM device_group_file_descrs w JOIN files f ON f.file_id = w.file_id AND f.group_id = w.group_id"
    <> " JOIN snd_files s ON s.file_id = w.file_id AND s.connection_id = w.connection_id"
    <> " JOIN xftp_file_descriptions d ON d.file_descr_id = s.file_descr_id"
    <> " JOIN chat_items i ON i.chat_item_id = f.chat_item_id JOIN connections c ON c.connection_id = w.connection_id"
    <> " WHERE w.user_id = ? AND COALESCE(f.cancelled, 0) = 0 AND d.file_descr_complete = 1"
    <> " AND i.item_sent = 1 AND i.shared_msg_id IS NOT NULL AND i.item_deleted = 0"

createDeviceAction :: DB.Connection -> User -> Text -> IO ()
createDeviceAction db User {userId} action = DB.execute db "INSERT INTO device_actions (user_id, action) VALUES (?,?)" (userId, action)

getDeviceActions :: DB.Connection -> User -> IO [(Int64, Text)]
getDeviceActions db User {userId} = DB.query db "SELECT device_action_id, action FROM device_actions WHERE user_id = ? ORDER BY device_action_id" (Only userId)

deleteDeviceAction :: DB.Connection -> Int64 -> IO ()
deleteDeviceAction db actionId = DB.execute db "DELETE FROM device_actions WHERE device_action_id = ?" (Only actionId)

getActionTime :: DB.Connection -> User -> Text -> Text -> IO (Maybe UTCTime)
getActionTime db User {userId} chatKey kind =
  maybeFirstRow fromOnly $ DB.query db "SELECT action_ts FROM device_action_times WHERE user_id = ? AND chat_key = ? AND kind = ?" (userId, chatKey, kind)

-- | Records the time unless a later one is recorded.
setActionTime :: DB.Connection -> User -> Text -> Text -> UTCTime -> IO ()
setActionTime db user@User {userId} chatKey kind ts =
  getActionTime db user chatKey kind >>= \case
    Just ts' | ts' >= ts -> pure ()
    _ -> DB.execute db "INSERT INTO device_action_times (user_id, chat_key, kind, action_ts) VALUES (?,?,?,?) ON CONFLICT (user_id, chat_key, kind) DO UPDATE SET action_ts = EXCLUDED.action_ts" (userId, chatKey, kind, ts)

-- | The time and the text of private notes: the devices know a note by them.
getNoteRefs :: DB.Connection -> User -> [Int64] -> IO [(UTCTime, Text)]
getNoteRefs db User {userId} itemIds =
  concat <$> mapM (\itemId -> DB.query db "SELECT item_ts, item_text FROM chat_items WHERE user_id = ? AND chat_item_id = ? AND note_folder_id IS NOT NULL" (userId, itemId)) itemIds

getNoteIds :: DB.Connection -> User -> [(UTCTime, Text)] -> IO [Int64]
getNoteIds db User {userId} refs =
  fmap concat . forM refs $ \(ts, text) -> map fromOnly <$> DB.query db "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND note_folder_id IS NOT NULL AND item_ts = ? AND item_text = ?" (userId, ts, text)

-- | The items of the conversation of the contact (Left) or of the group (Right) up to the time.
getChatItemIdsUpTo :: DB.Connection -> User -> Either Int64 Int64 -> UTCTime -> IO [Int64]
getChatItemIdsUpTo db User {userId} chat ts =
  map fromOnly <$> case chat of
    Left contactId -> DB.query db "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND contact_id = ? AND item_ts <= ?" (userId, contactId, ts)
    Right groupId -> DB.query db "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND group_id = ? AND item_ts <= ?" (userId, groupId, ts)

chatHasItemsAfter :: DB.Connection -> User -> Either Int64 Int64 -> UTCTime -> IO Bool
chatHasItemsAfter db User {userId} chat ts =
  fromOnly . head <$> case chat of
    Left contactId -> DB.query db "SELECT EXISTS (SELECT 1 FROM chat_items WHERE user_id = ? AND contact_id = ? AND item_ts > ?)" (userId, contactId, ts)
    Right groupId -> DB.query db "SELECT EXISTS (SELECT 1 FROM chat_items WHERE user_id = ? AND group_id = ? AND item_ts > ?)" (userId, groupId, ts)

-- | The ids that the messages have on all devices (a record of the conversation that is not a message has none).
getItemSharedMsgIds :: DB.Connection -> User -> [Int64] -> IO [SharedMsgId]
getItemSharedMsgIds db User {userId} itemIds =
  concat <$> mapM (\itemId -> map fromOnly <$> DB.query db "SELECT shared_msg_id FROM chat_items WHERE user_id = ? AND chat_item_id = ? AND shared_msg_id IS NOT NULL" (userId, itemId)) itemIds

-- | The messages of the conversation of the contact (Left) or of the group (Right) with these ids.
getItemIdsBySharedMsgIds :: DB.Connection -> User -> Either Int64 Int64 -> [SharedMsgId] -> IO [Int64]
getItemIdsBySharedMsgIds db User {userId} chat msgIds =
  fmap concat . forM msgIds $ \msgId -> map fromOnly <$> case chat of
    Left contactId -> DB.query db "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND contact_id = ? AND shared_msg_id = ?" (userId, contactId, msgId)
    Right groupId -> DB.query db "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND group_id = ? AND shared_msg_id = ?" (userId, groupId, msgId)

getContactIdByConn :: DB.Connection -> User -> AgentConnId -> IO (Maybe Int64)
getContactIdByConn db User {userId} acId =
  maybeFirstRow fromOnly $ DB.query db "SELECT contact_id FROM connections WHERE user_id = ? AND agent_conn_id = ? AND contact_id IS NOT NULL" (userId, acId)

-- | The security code that the user verified on another device, or its removal.
setContactConnVerified :: DB.Connection -> User -> AgentConnId -> Maybe Text -> IO ()
setContactConnVerified db User {userId} acId code = do
  ts <- getCurrentTime
  DB.execute db "UPDATE connections SET security_code = ?, security_code_verified_at = ?, updated_at = ? WHERE user_id = ? AND agent_conn_id = ?" (code, code $> ts, ts, userId, acId)

-- | The security code of a member of a group that the user verified on another device (with the time it was verified
-- there), or its removal: of the member with this member id in this group only. With the connection of the member,
-- the code is of that connection (it is the same on all devices); without it (a channel), of the member's key.
setMemberVerified :: DB.Connection -> User -> Int64 -> MemberId -> Maybe AgentConnId -> Maybe Text -> UTCTime -> IO ()
setMemberVerified db User {userId} gId mId conn_ code vAt = do
  ts <- getCurrentTime
  case conn_ of
    Just acId ->
      DB.execute
        db
        "UPDATE connections SET security_code = ?, security_code_verified_at = ?, updated_at = ? WHERE user_id = ? AND agent_conn_id = ? AND conn_type = 'member' AND group_member_id IN (SELECT group_member_id FROM group_members WHERE user_id = ? AND group_id = ? AND member_id = ?)"
        ((code, vAt <$ code, ts, userId, acId) :. (userId, gId, mId))
    Nothing ->
      DB.execute
        db
        "UPDATE group_members SET member_security_code = ?, member_security_code_verified_at = ?, updated_at = ? WHERE user_id = ? AND group_id = ? AND member_id = ?"
        (code, vAt <$ code, ts, userId, gId, mId)

-- | Before the group is deleted on this device because the user deleted it on another device:
-- this device does not tell the members.
setUserMembershipDeleted :: DB.Connection -> User -> Int64 -> IO ()
setUserMembershipDeleted db User {userId} groupId =
  DB.execute db "UPDATE group_members SET member_status = 'deleted' WHERE user_id = ? AND group_id = ? AND member_category = 'user'" (userId, groupId)

-- The connection of a member that left or was removed is not counted: the device that had it deleted it.
getUserConnsNotHeld :: DB.Connection -> User -> IO [AgentConnId]
getUserConnsNotHeld db User {userId} =
  map fromOnly <$> DB.query db "SELECT l.agent_conn_id FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id LEFT JOIN group_members m ON m.group_member_id = c.group_member_id WHERE c.user_id = ? AND l.held = 0 AND c.conn_status != 'deleted' AND (m.group_member_id IS NULL OR m.member_status NOT IN ('left', 'removed', 'deleted', 'rejected'))" (Only userId)

-- Without the record of its main device the main device of the profile is not known here (-1, see getMainDevice):
-- this device does not make itself the main device, as no device of the profile does, and the user makes a device
-- the main device when the main device is lost (lost=on, see setProfileMainDevice). The record of the main device is
-- deleted when it left or was removed without giving its role to another device (an earlier version does that).
deleteDevice :: DB.Connection -> Device -> IO ()
deleteDevice db Device {deviceId} = do
  DB.execute db "UPDATE device_profiles SET main_device_id = -1 WHERE main_device_id = ?" (Only deviceId)
  DB.execute db "DELETE FROM device_outbox WHERE device_id = ?" (Only deviceId)
  DB.execute db "DELETE FROM device_notices WHERE device_id = ?" (Only deviceId)
  DB.execute db "DELETE FROM device_snd_bundles WHERE device_id = ?" (Only deviceId)
  DB.execute db "DELETE FROM device_rcv_bundles WHERE device_id = ?" (Only deviceId)
  DB.execute db "DELETE FROM device_gaps WHERE device_id = ?" (Only deviceId)
  DB.execute db "DELETE FROM devices WHERE device_id = ?" (Only deviceId)

-- | The main device of the profile: Nothing is this device, -1 a device that this device does not know (its record
-- was deleted, see deleteDevice, or a device with an earlier version named it without its uid).
getMainDevice :: DB.Connection -> User -> IO (Maybe Int64)
getMainDevice db User {userId} =
  (>>= fromOnly) <$> maybeFirstRow id (DB.query db "SELECT main_device_id FROM device_profiles WHERE user_id = ?" (Only userId))

-- | A device that stops being the main device keeps no add, removal or hand-over that it began: no device takes
-- their steps from it any more, and the record would hold back its next change when it is the main device again.
setMainDevice :: DB.Connection -> User -> Maybe Int64 -> IO ()
setMainDevice db user@User {userId} mainId = do
  wasMain <- isNothing <$> getMainDevice db user
  DB.execute db "INSERT INTO device_profiles (user_id, enabled, main_device_id) VALUES (?,0,?) ON CONFLICT (user_id) DO UPDATE SET main_device_id = EXCLUDED.main_device_id" (userId, mainId)
  when (wasMain && isJust mainId) $ clearPendingChange db user

-- | The history of a conversation on this device (E9h): with a contact, of a group or of the private notes.
-- hsBeforeMsgId, hsBeforeTs: the message that this device asks the older messages before: the oldest message of the
-- page that it got last, or its oldest message when it asked first. The messages from it to the newest one are
-- here (the new device got the last messages when it joined, and every message since). The notes have the time only.
-- hsComplete: every device of the profile said that it has nothing older: this device asks no more.
-- hsReqId, hsReqDeviceId, hsReqCount: the request that waits for its answer, the device that was asked and the
-- number of messages. hsTried: the devices that have nothing before the message, their ids with commas.
data DeviceHistoryState = DeviceHistoryState
  { hsBeforeMsgId :: Maybe SharedMsgId,
    hsBeforeTs :: Maybe UTCTime,
    hsComplete :: Bool,
    hsReqId :: Maybe Text,
    hsReqDeviceId :: Maybe Int64,
    hsReqCount :: Maybe Int,
    hsTried :: Text
  }
  deriving (Eq, Show)

-- | The conversation of a history: with a contact (the contact_id), of a group (the group_id), the private notes
-- (the note_folder_id). The ids are of this device.
data HistoryChat = HCDirect Int64 | HCGroup Int64 | HCNotes Int64
  deriving (Eq, Show)

-- The table of the history of the conversation and the condition of its row; the parameters of the condition are
-- historyChatKey. The conversations with contacts have the table that they had before the groups and the notes.
historyTable :: HistoryChat -> (Query, Query)
historyTable = \case
  HCDirect _ -> ("device_history", "? = 'direct' AND contact_id = ?")
  _ -> ("device_history_chats", "chat_type = ? AND chat_id = ?")

historyChatKey :: HistoryChat -> (Text, Int64)
historyChatKey = \case
  HCDirect contactId -> ("direct", contactId)
  HCGroup groupId -> ("group", groupId)
  HCNotes noteFolderId -> ("local", noteFolderId)

toHistoryChat :: Text -> Int64 -> HistoryChat
toHistoryChat chatType chatId = case chatType of
  "group" -> HCGroup chatId
  "local" -> HCNotes chatId
  _ -> HCDirect chatId

type DeviceHistoryRow = (Maybe SharedMsgId, Maybe UTCTime, BoolInt, Maybe Text, Maybe Int64, Maybe Int, Text)

toDeviceHistory :: DeviceHistoryRow -> DeviceHistoryState
toDeviceHistory (hsBeforeMsgId, hsBeforeTs, BI hsComplete, hsReqId, hsReqDeviceId, hsReqCount, hsTried) =
  DeviceHistoryState {hsBeforeMsgId, hsBeforeTs, hsComplete, hsReqId, hsReqDeviceId, hsReqCount, hsTried}

getDeviceHistory :: DB.Connection -> User -> HistoryChat -> IO (Maybe DeviceHistoryState)
getDeviceHistory db User {userId} chat =
  maybeFirstRow toDeviceHistory $
    DB.query db ("SELECT before_msg_id, before_ts, complete, req_id, req_device_id, req_count, tried FROM " <> tbl <> " WHERE user_id = ? AND " <> cond) (Only userId :. historyChatKey chat)
  where
    (tbl, cond) = historyTable chat

-- | The conversation of the request that waits for its answer.
getDeviceHistoryByReq :: DB.Connection -> User -> Text -> IO (Maybe (HistoryChat, DeviceHistoryState))
getDeviceHistoryByReq db User {userId} reqId = do
  direct <-
    maybeFirstRow (\(Only contactId :. row) -> (HCDirect contactId, toDeviceHistory row)) $
      DB.query db "SELECT contact_id, before_msg_id, before_ts, complete, req_id, req_device_id, req_count, tried FROM device_history WHERE user_id = ? AND req_id = ?" (userId, reqId)
  case direct of
    Just _ -> pure direct
    Nothing ->
      maybeFirstRow (\((chatType, chatId) :. row) -> (toHistoryChat chatType chatId, toDeviceHistory row)) $
        DB.query db "SELECT chat_type, chat_id, before_msg_id, before_ts, complete, req_id, req_device_id, req_count, tried FROM device_history_chats WHERE user_id = ? AND req_id = ?" (userId, reqId)

setDeviceHistory :: DB.Connection -> User -> HistoryChat -> DeviceHistoryState -> IO ()
setDeviceHistory db User {userId} chat DeviceHistoryState {hsBeforeMsgId, hsBeforeTs, hsComplete, hsReqId, hsReqDeviceId, hsReqCount, hsTried} = do
  ts <- getCurrentTime
  -- the row stays when it is there: asked_at is not in the state
  case chat of
    HCDirect contactId ->
      DB.execute
        db
        "INSERT INTO device_history (user_id, contact_id, before_msg_id, before_ts, complete, req_id, req_device_id, req_count, req_at, tried, updated_at) VALUES (?,?,?,?,?,?,?,?,?,?,?) ON CONFLICT (user_id, contact_id) DO UPDATE SET before_msg_id = EXCLUDED.before_msg_id, before_ts = EXCLUDED.before_ts, complete = EXCLUDED.complete, req_id = EXCLUDED.req_id, req_device_id = EXCLUDED.req_device_id, req_count = EXCLUDED.req_count, req_at = EXCLUDED.req_at, tried = EXCLUDED.tried, updated_at = EXCLUDED.updated_at"
        ((userId, contactId, hsBeforeMsgId, hsBeforeTs, BI hsComplete, hsReqId) :. (hsReqDeviceId, hsReqCount, ts <$ hsReqId, hsTried, ts))
    _ ->
      DB.execute
        db
        "INSERT INTO device_history_chats (user_id, chat_type, chat_id, before_msg_id, before_ts, complete, req_id, req_device_id, req_count, req_at, tried, updated_at) VALUES (?,?,?,?,?,?,?,?,?,?,?,?) ON CONFLICT (user_id, chat_type, chat_id) DO UPDATE SET before_msg_id = EXCLUDED.before_msg_id, before_ts = EXCLUDED.before_ts, complete = EXCLUDED.complete, req_id = EXCLUDED.req_id, req_device_id = EXCLUDED.req_device_id, req_count = EXCLUDED.req_count, req_at = EXCLUDED.req_at, tried = EXCLUDED.tried, updated_at = EXCLUDED.updated_at"
        ((Only userId :. historyChatKey chat) :. (hsBeforeMsgId, hsBeforeTs, BI hsComplete, hsReqId) :. (hsReqDeviceId, hsReqCount, ts <$ hsReqId, hsTried, ts))

-- | The conversations of the profile that this device has now can have older messages on another device: the
-- background copy asks for them (see getIncompleteHistoryChats). For the conversations without a row: the
-- contacts with a connection, as countUserChats counts them (not the contact of the user, not a contact that
-- has no connection), the groups and the private notes.
createDeviceHistoryRows :: DB.Connection -> User -> IO ()
createDeviceHistoryRows db User {userId} = do
  ts <- getCurrentTime
  DB.execute
    db
    "INSERT INTO device_history (user_id, contact_id, complete, tried, updated_at) SELECT c.user_id, c.contact_id, 0, '', ? FROM contacts c WHERE c.user_id = ? AND c.deleted = 0 AND c.is_user = 0 AND EXISTS (SELECT 1 FROM connections n WHERE n.user_id = c.user_id AND n.contact_id = c.contact_id AND n.conn_status IN ('ready', 'snd-ready')) AND NOT EXISTS (SELECT 1 FROM device_history h WHERE h.user_id = c.user_id AND h.contact_id = c.contact_id)"
    (ts, userId)
  DB.execute
    db
    "INSERT INTO device_history_chats (user_id, chat_type, chat_id, complete, tried, updated_at) SELECT g.user_id, 'group', g.group_id, 0, '', ? FROM groups g WHERE g.user_id = ? AND NOT EXISTS (SELECT 1 FROM device_history_chats h WHERE h.user_id = g.user_id AND h.chat_type = 'group' AND h.chat_id = g.group_id)"
    (ts, userId)
  DB.execute
    db
    "INSERT INTO device_history_chats (user_id, chat_type, chat_id, complete, tried, updated_at) SELECT n.user_id, 'local', n.note_folder_id, 0, '', ? FROM note_folders n WHERE n.user_id = ? AND NOT EXISTS (SELECT 1 FROM device_history_chats h WHERE h.user_id = n.user_id AND h.chat_type = 'local' AND h.chat_id = n.note_folder_id)"
    (ts, userId)

-- | The conversations that this device does not have the whole history of, in the order in which the background
-- copy asks for them: what the user asked for (also a group), then the conversations with contacts and the private
-- notes, then the groups (E9h4: a large group can have more messages than all the other conversations together,
-- and they should not wait for it), each of the two with the newest conversation first. With the request that
-- waits for its answer: the device that was asked, and when.
getIncompleteHistoryChats :: DB.Connection -> User -> IO [(HistoryChat, Maybe Int64, Maybe UTCTime)]
getIncompleteHistoryChats db User {userId} =
  map toChat
    <$> DB.query
      db
      "SELECT hs.chat_type, hs.chat_id, hs.req_device_id, hs.req_at FROM (SELECT 'direct' AS chat_type, h.contact_id AS chat_id, h.req_device_id AS req_device_id, h.req_at AS req_at, h.asked_at AS asked_at, c.chat_ts AS chat_ts FROM device_history h JOIN contacts c ON c.contact_id = h.contact_id WHERE h.user_id = ? AND h.complete = 0 UNION ALL SELECT h.chat_type AS chat_type, h.chat_id AS chat_id, h.req_device_id AS req_device_id, h.req_at AS req_at, h.asked_at AS asked_at, COALESCE(g.chat_ts, n.chat_ts) AS chat_ts FROM device_history_chats h LEFT JOIN groups g ON h.chat_type = 'group' AND g.group_id = h.chat_id LEFT JOIN note_folders n ON h.chat_type = 'local' AND n.note_folder_id = h.chat_id WHERE h.user_id = ? AND h.complete = 0) AS hs ORDER BY hs.asked_at IS NULL, hs.asked_at DESC, hs.chat_type = 'group', hs.chat_ts DESC, hs.chat_type ASC, hs.chat_id DESC"
      (userId, userId)
  where
    toChat :: (Text, Int64, Maybe Int64, Maybe UTCTime) -> (HistoryChat, Maybe Int64, Maybe UTCTime)
    toChat (chatType, chatId, reqDeviceId, reqAt) = (toHistoryChat chatType chatId, reqDeviceId, reqAt)

-- | The request was not answered in its time: it does not wait any more (the answer, when it comes, is not counted).
clearDeviceHistoryReq :: DB.Connection -> User -> HistoryChat -> IO ()
clearDeviceHistoryReq db User {userId} chat =
  DB.execute db ("UPDATE " <> tbl <> " SET req_id = NULL, req_device_id = NULL, req_count = NULL, req_at = NULL WHERE user_id = ? AND " <> cond) (Only userId :. historyChatKey chat)
  where
    (tbl, cond) = historyTable chat

-- | The chat starts: the requests that wait have their time from now (the chat was stopped for any time).
touchDeviceHistoryReqs :: DB.Connection -> User -> IO ()
touchDeviceHistoryReqs db User {userId} = do
  ts <- getCurrentTime
  DB.execute db "UPDATE device_history SET req_at = ? WHERE user_id = ? AND req_id IS NOT NULL" (ts, userId)
  DB.execute db "UPDATE device_history_chats SET req_at = ? WHERE user_id = ? AND req_id IS NOT NULL" (ts, userId)

setDeviceHistoryAsked :: DB.Connection -> User -> HistoryChat -> IO ()
setDeviceHistoryAsked db User {userId} chat = do
  ts <- getCurrentTime
  DB.execute db ("UPDATE " <> tbl <> " SET asked_at = ? WHERE user_id = ? AND " <> cond) ((ts, userId) :. historyChatKey chat)
  where
    (tbl, cond) = historyTable chat

setDeviceHistoryComplete :: DB.Connection -> User -> HistoryChat -> IO ()
setDeviceHistoryComplete db User {userId} chat =
  DB.execute db ("UPDATE " <> tbl <> " SET complete = 1, req_id = NULL, req_device_id = NULL, req_count = NULL, req_at = NULL WHERE user_id = ? AND " <> cond) (Only userId :. historyChatKey chat)
  where
    (tbl, cond) = historyTable chat

-- | The oldest message of the conversation that this device has, in the order of the conversation: its id on all
-- devices and its time. A group is in the order of the times of its messages; a note has the time only.
getOldestHistoryItem :: DB.Connection -> User -> HistoryChat -> IO (Maybe (Maybe SharedMsgId, UTCTime))
getOldestHistoryItem db User {userId} = \case
  HCDirect contactId ->
    maybeFirstRow id $ DB.query db "SELECT shared_msg_id, item_ts FROM chat_items WHERE user_id = ? AND contact_id = ? AND shared_msg_id IS NOT NULL ORDER BY created_at ASC, chat_item_id ASC LIMIT 1" (userId, contactId)
  HCGroup groupId ->
    maybeFirstRow id $ DB.query db "SELECT shared_msg_id, item_ts FROM chat_items WHERE user_id = ? AND group_id = ? AND shared_msg_id IS NOT NULL AND group_scope_tag IS NULL AND group_scope_group_member_id IS NULL ORDER BY item_ts ASC, chat_item_id ASC LIMIT 1" (userId, groupId)
  HCNotes noteFolderId ->
    maybeFirstRow (\(Only ts) -> (Nothing, ts)) $ DB.query db "SELECT item_ts FROM chat_items WHERE user_id = ? AND note_folder_id = ? ORDER BY item_ts ASC, chat_item_id ASC LIMIT 1" (userId, noteFolderId)

-- | A page of the history of the conversation: the messages (text and the messages of files; also the ones that
-- are marked as deleted, they are given with the mark) before the message with the id, in the order of the
-- conversation on this device (a conversation with a contact: created_at; a group: the times of the messages),
-- from the newest, n at most. When this device does not have that message: the messages that were sent before the
-- time. Without both: the last ones.
-- A message without an id that all devices have (a record of the conversation, a message of a version before the
-- ids) is not in a page: the device that gets it twice could not tell. Of a group: the messages of the group
-- itself, not of the conversations with a member or with the admins; not the messages of a blocked member.
-- The notes have their own pages (getHistoryNoteIds).
getHistoryItemIds :: DB.Connection -> User -> HistoryChat -> Maybe SharedMsgId -> Maybe UTCTime -> Int -> IO [Int64]
getHistoryItemIds db User {userId} chat beforeMsgId beforeTs n = case chat of
  HCDirect contactId -> page "contact_id = ?" contactId "created_at"
  HCGroup groupId -> page "group_id = ? AND group_scope_tag IS NULL AND group_scope_group_member_id IS NULL" groupId "item_ts"
  HCNotes _ -> pure []
  where
    page :: Query -> Int64 -> Query -> IO [Int64]
    page chatCond chatId f = do
      beforeItemId <- case beforeMsgId of
        Just msgId -> maybeFirstRow fromOnly $ DB.query db ("SELECT chat_item_id FROM chat_items WHERE user_id = ? AND " <> chatCond <> " AND shared_msg_id = ? ORDER BY chat_item_id LIMIT 1") (userId, chatId, msgId)
        Nothing -> pure Nothing
      let msgs = "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND " <> chatCond <> " AND shared_msg_id IS NOT NULL AND item_deleted IN (0, 1) AND item_content_tag IN ('sndMsgContent', 'rcvMsgContent')"
          newestFirst = " ORDER BY " <> f <> " DESC, chat_item_id DESC LIMIT ?"
      map fromOnly <$> case (beforeItemId :: Maybe Int64, beforeTs) of
        (Just itemId, _) ->
          DB.query
            db
            (msgs <> " AND (" <> f <> " < (SELECT " <> f <> " FROM chat_items WHERE chat_item_id = ?) OR (" <> f <> " = (SELECT " <> f <> " FROM chat_items WHERE chat_item_id = ?) AND chat_item_id < ?))" <> newestFirst)
            (userId, chatId, itemId, itemId, itemId, n)
        (Nothing, Just ts) -> DB.query db (msgs <> " AND item_ts < ?" <> newestFirst) (userId, chatId, ts, n)
        (Nothing, Nothing) -> DB.query db (msgs <> newestFirst) (userId, chatId, n)

-- | A page of the history of a group: as getHistoryItemIds, and all the messages with the time of the oldest
-- message of the page. The time of a message is in whole seconds, and the messages of one second are in the order
-- in which the device got them: a page that ends inside a second would put the rest of the second, which comes
-- with the next page, after it on the device that asked. The second value: there are messages before the page.
getHistoryGroupPage :: DB.Connection -> User -> Int64 -> Maybe SharedMsgId -> Maybe UTCTime -> Int -> IO ([Int64], Bool)
getHistoryGroupPage db user@User {userId} groupId beforeMsgId beforeTs n = do
  itemIds <- getHistoryItemIds db user (HCGroup groupId) beforeMsgId beforeTs n
  case reverse itemIds of
    lastId : _ -> do
      same <- DB.query db (msgs <> " AND item_ts = (SELECT item_ts FROM chat_items WHERE chat_item_id = ?) AND chat_item_id < ? ORDER BY chat_item_id DESC") (userId, groupId, lastId, lastId)
      older <- DB.query db (msgs <> " AND item_ts < (SELECT item_ts FROM chat_items WHERE chat_item_id = ?) LIMIT 1") (userId, groupId, lastId)
      pure (itemIds <> map fromOnly same, not $ null (older :: [Only Int64]))
    [] -> pure ([], False)
  where
    -- the messages of a page, as in getHistoryItemIds
    msgs :: Query
    msgs = "SELECT chat_item_id FROM chat_items WHERE user_id = ? AND group_id = ? AND group_scope_tag IS NULL AND group_scope_group_member_id IS NULL AND shared_msg_id IS NOT NULL AND item_deleted IN (0, 1) AND item_content_tag IN ('sndMsgContent', 'rcvMsgContent')"

-- | A page of the private notes (text, without a file: what the devices give of the notes), from the newest:
-- the notes with the time (the first value is their number), then the notes before the time, n at most, and all
-- notes with the time of the last of them. Without a time: the last ones.
-- The notes have no ids, and their time is in whole seconds: the device that asks can have some of the notes of
-- the second of its oldest note only (it got the last notes by their number), so it gets that second again and
-- keeps the notes that it does not have; a page does not end inside a second, so the next one is asked before it.
-- The last value: there are notes before the page.
getHistoryNoteIds :: DB.Connection -> User -> Int64 -> Maybe UTCTime -> Int -> IO (Int, [Int64], Bool)
getHistoryNoteIds db User {userId} noteFolderId beforeTs n = do
  (atTs, rows) <- case beforeTs of
    Just ts ->
      (,)
        <$> DB.query db (notes <> " AND i.item_ts = ?" <> newestFirst) (userId, noteFolderId, ts)
        <*> DB.query db (notes <> " AND i.item_ts < ?" <> newestFirst <> " LIMIT ?") (userId, noteFolderId, ts, n)
    Nothing -> ([],) <$> DB.query db (notes <> newestFirst <> " LIMIT ?") (userId, noteFolderId, n)
  let atTsIds = map fst (atTs :: [(Int64, UTCTime)])
  case reverse (rows :: [(Int64, UTCTime)]) of
    (lastId, lastTs) : _ -> do
      same <- DB.query db (notes <> " AND i.item_ts = ? AND i.chat_item_id < ?" <> newestFirst) (userId, noteFolderId, lastTs, lastId)
      older <- DB.query db (notes <> " AND i.item_ts < ? LIMIT 1") (userId, noteFolderId, lastTs)
      pure (length atTsIds, atTsIds <> map fst rows <> map fst (same :: [(Int64, UTCTime)]), not $ null (older :: [(Int64, UTCTime)]))
    [] -> pure (length atTsIds, atTsIds, False)
  where
    notes, newestFirst :: Query
    notes = "SELECT i.chat_item_id, i.item_ts FROM chat_items i WHERE i.user_id = ? AND i.note_folder_id = ? AND i.item_content_tag = 'sndMsgContent' AND NOT EXISTS (SELECT 1 FROM files f WHERE f.chat_item_id = i.chat_item_id)"
    newestFirst = " ORDER BY i.item_ts DESC, i.chat_item_id DESC"

-- | The reactions to the message of a conversation with a contact (Left, the contact_id) or of a group (Right, the
-- group_id), as this device has them: for a page of the history (see DeviceHistoryReaction).
getHistoryReactions :: DB.Connection -> Either Int64 Int64 -> SharedMsgId -> IO [DeviceHistoryReaction]
getHistoryReactions db chat msgId =
  map toReaction <$> case chat of
    Left contactId -> DB.query db "SELECT r.reaction, r.reaction_sent, r.reaction_ts, NULL, r.item_member_id FROM chat_item_reactions r WHERE r.contact_id = ? AND r.shared_msg_id = ? ORDER BY r.chat_item_reaction_id" (contactId, msgId)
    Right groupId -> DB.query db "SELECT r.reaction, r.reaction_sent, r.reaction_ts, m.member_id, r.item_member_id FROM chat_item_reactions r LEFT JOIN group_members m ON m.group_member_id = r.group_member_id WHERE r.group_id = ? AND r.shared_msg_id = ? ORDER BY r.chat_item_reaction_id" (groupId, msgId)
  where
    toReaction :: (MsgReaction, BoolInt, UTCTime, Maybe MemberId, Maybe MemberId) -> DeviceHistoryReaction
    toReaction (hrReaction, BI hrSent, hrTime, hrByMemberId, hrItemMemberId) = DeviceHistoryReaction {hrReaction, hrSent, hrTime, hrByMemberId, hrItemMemberId}

-- | The file of the message, for a page of the history: what the message does not have of it (the name, the size,
-- the digest), and whether this device has the whole file.
getHistoryFile :: DB.Connection -> User -> Int64 -> IO (Maybe DeviceHistoryFile)
getHistoryFile db User {userId} itemId =
  maybeFirstRow toFile (DB.query db "SELECT file_name, file_size, file_digest, ci_file_status, file_path FROM files WHERE user_id = ? AND chat_item_id = ? ORDER BY file_id LIMIT 1" (userId, itemId)) >>= \case
    Just f -> pure $ Just f
    -- a message that this device got as history has what the page said of its file, and not the file: it gives
    -- that on, so a device that asks it for the same page knows of the file too (E9h5, two sources)
    Nothing -> maybeFirstRow fromHistory $ DB.query db "SELECT file_name, file_size, file_digest FROM device_history_files WHERE user_id = ? AND chat_item_id = ?" (userId, itemId)
  where
    fromHistory :: (String, Int64, Maybe ByteString) -> DeviceHistoryFile
    fromHistory (hfName, size, digest) = DeviceHistoryFile {hfName, hfSize = fromIntegral size, hfDigest = FileDigest <$> digest, hfHere = False}
    toFile :: (String, Int64, Maybe ByteString, Maybe Text, Maybe String) -> DeviceHistoryFile
    toFile (hfName, size, digest, status, path) =
      DeviceHistoryFile {hfName, hfSize = fromIntegral size, hfDigest = FileDigest <$> digest, hfHere = isJust path && status `elem` [Just "rcv_complete", Just "snd_stored", Just "snd_complete"]}

-- | Keeps what a page of the history said of the file of the message that this device made from it (the message
-- has no file record here): to show it, and to ask a device for the file (H3).
createHistoryFile :: DB.Connection -> User -> Int64 -> Bool -> DeviceHistoryFile -> IO ()
createHistoryFile db User {userId} itemId fileSent DeviceHistoryFile {hfName, hfSize, hfDigest, hfHere} = do
  ts <- getCurrentTime
  DB.execute db "DELETE FROM device_history_files WHERE chat_item_id = ?" (Only itemId)
  DB.execute
    db
    "INSERT INTO device_history_files (user_id, chat_item_id, file_name, file_size, file_digest, file_sent, source_has, created_at) VALUES (?,?,?,?,?,?,?,?)"
    (userId, itemId, hfName, fromIntegral hfSize :: Int64, hfDigest, BI fileSent, BI hfHere, ts)

-- | The message was edited (for an item that another device of the user gave as history; its content is the last one).
setItemEdited :: DB.Connection -> Int64 -> IO ()
setItemEdited db itemId =
  DB.execute db "UPDATE chat_items SET item_edited = 1 WHERE chat_item_id = ?" (Only itemId)

-- | The message is marked as deleted (for an item that another device of the user gave as history): when, and in
-- a group the moderator that deleted it (the group_member_id of this device).
setItemMarkedDeleted :: DB.Connection -> Int64 -> Maybe UTCTime -> Maybe Int64 -> IO ()
setItemMarkedDeleted db itemId deletedTs byGroupMemberId =
  DB.execute db "UPDATE chat_items SET item_deleted = 1, item_deleted_ts = ?, item_deleted_by_group_member_id = ? WHERE chat_item_id = ?" (deletedTs, byGroupMemberId, itemId)

-- | The connections of the conversations of the profile that this device has.
-- | All connections of contacts and members of the profile, whoever holds them (a device that leaves stops holding
-- all that its agent holds: the agent knows, the records of this device can be a moment behind it).
getUserLeasedConns :: DB.Connection -> User -> IO [AgentConnId]
getUserLeasedConns db User {userId} =
  map fromOnly <$> DB.query db "SELECT agent_conn_id FROM connections WHERE user_id = ? AND (contact_id IS NOT NULL OR group_member_id IS NOT NULL)" (Only userId)

getUserConnsHeld :: DB.Connection -> User -> IO [AgentConnId]
getUserConnsHeld db User {userId} =
  map fromOnly
    <$> DB.query
      db
      "SELECT c.agent_conn_id FROM connections c LEFT JOIN device_leases l ON l.agent_conn_id = c.agent_conn_id LEFT JOIN group_members m ON m.group_member_id = c.group_member_id WHERE c.user_id = ? AND (c.contact_id IS NOT NULL OR c.group_member_id IS NOT NULL) AND c.conn_status IN ('ready', 'snd-ready') AND (l.held IS NULL OR l.held = 1) AND (m.group_member_id IS NULL OR m.member_status NOT IN ('left', 'removed', 'deleted', 'rejected'))"
      (Only userId)

-- | The contacts and the groups of the profile that another device has (a group: any of its member connections).
getChatsElsewhere :: DB.Connection -> User -> IO ([Int64], [Int64])
getChatsElsewhere db User {userId} = do
  cts <- DB.query db "SELECT DISTINCT c.contact_id FROM connections c JOIN device_leases l ON l.agent_conn_id = c.agent_conn_id JOIN contacts ct ON ct.contact_id = c.contact_id WHERE c.user_id = ? AND l.held = 0 AND c.conn_status != 'deleted' AND ct.deleted = 0" (Only userId)
  gs <- DB.query db "SELECT DISTINCT m.group_id FROM connections c JOIN device_leases l ON l.agent_conn_id = c.agent_conn_id JOIN group_members m ON m.group_member_id = c.group_member_id WHERE c.user_id = ? AND l.held = 0 AND c.conn_status != 'deleted' AND m.member_status NOT IN ('left', 'removed', 'deleted', 'rejected')" (Only userId)
  pure (map fromOnly cts, map fromOnly gs)

-- | The contacts of the profile with messages that wait for the conversation.
getChatsWaiting :: DB.Connection -> User -> IO [Int64]
getChatsWaiting db User {userId} = map fromOnly <$> DB.query db "SELECT DISTINCT contact_id FROM device_pending_sends WHERE user_id = ?" (Only userId)

-- | The number of the conversations of the profile: contacts with a connection, and groups.
countUserChats :: DB.Connection -> User -> IO Int
countUserChats db User {userId} = do
  [Only cts] <- DB.query db "SELECT COUNT(DISTINCT c.contact_id) FROM connections c JOIN contacts ct ON ct.contact_id = c.contact_id WHERE c.user_id = ? AND c.conn_status IN ('ready', 'snd-ready') AND ct.deleted = 0 AND ct.contact_id != (SELECT contact_id FROM users WHERE user_id = ?)" (userId, userId)
  [Only gs] <- DB.query db "SELECT COUNT(*) FROM groups WHERE user_id = ?" (Only userId)
  pure $ cts + gs

-- | The time of the newest received message of the conversation that the user read, and the read messages of that
-- time (more than one message can have the same time: the router's time has whole seconds).
getReadTime :: DB.Connection -> User -> Either Int64 Int64 -> IO (Maybe (UTCTime, [SharedMsgId]))
getReadTime db User {userId} chat = do
  rows <- case chat of
    Left contactId ->
      DB.query
        db
        "SELECT item_ts, shared_msg_id FROM chat_items WHERE user_id = ? AND contact_id = ? AND item_sent = 0 AND item_status = 'rcv_read' AND item_ts = (SELECT MAX(item_ts) FROM chat_items WHERE user_id = ? AND contact_id = ? AND item_sent = 0 AND item_status = 'rcv_read')"
        (userId, contactId, userId, contactId)
    Right groupId ->
      DB.query
        db
        "SELECT item_ts, shared_msg_id FROM chat_items WHERE user_id = ? AND group_id = ? AND group_scope_tag IS NULL AND group_scope_group_member_id IS NULL AND item_sent = 0 AND item_status = 'rcv_read' AND item_ts = (SELECT MAX(item_ts) FROM chat_items WHERE user_id = ? AND group_id = ? AND group_scope_tag IS NULL AND group_scope_group_member_id IS NULL AND item_sent = 0 AND item_status = 'rcv_read')"
        (userId, groupId, userId, groupId)
  pure $ case rows of
    (ts, _) : _ -> Just (ts, [msgId | (_, Just msgId) <- rows :: [(UTCTime, Maybe SharedMsgId)]])
    [] -> Nothing

-- | The unread messages of the conversation up to the time, and the number of the unread messages after it.
-- With the read messages of the time, the other messages of that time are not read; a message without an id
-- (an event) of that time is read, as before.
getUnreadItemIds :: DB.Connection -> User -> Either Int64 Int64 -> UTCTime -> Maybe [SharedMsgId] -> IO ([Int64], Int)
getUnreadItemIds db User {userId} chat ts msgIds_ = do
  rows <- case chat of
    Left contactId -> DB.query db "SELECT chat_item_id, item_ts, shared_msg_id FROM chat_items WHERE user_id = ? AND contact_id = ? AND item_status = 'rcv_new'" (userId, contactId)
    Right groupId -> DB.query db "SELECT chat_item_id, item_ts, shared_msg_id FROM chat_items WHERE user_id = ? AND group_id = ? AND group_scope_tag IS NULL AND group_scope_group_member_id IS NULL AND item_status = 'rcv_new'" (userId, groupId)
  let isRead (itemTs, msgId_) = itemTs < ts || (itemTs == ts && readAtTime msgId_)
      readAtTime msgId_ = case (msgIds_, msgId_) of
        (Just msgIds, Just msgId) -> msgId `elem` msgIds
        _ -> True
      itemIds = [itemId | (itemId, itemTs, msgId_) <- rows :: [(Int64, UTCTime, Maybe SharedMsgId)], isRead (itemTs, msgId_)]
  pure (itemIds, length rows - length itemIds)

createDeviceFile :: DB.Connection -> User -> Int64 -> Int64 -> IO ()
createDeviceFile db User {userId} itemId fileId =
  DB.execute db "INSERT INTO device_files (chat_item_id, user_id, file_id) VALUES (?,?,?)" (itemId, userId, fileId)

-- | The file that this device downloads for the item.
getDeviceFile :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getDeviceFile db User {userId} itemId =
  maybeFirstRow fromOnly $ DB.query db "SELECT file_id FROM device_files WHERE user_id = ? AND chat_item_id = ?" (userId, itemId)

-- | The item that the file is downloaded for.
getDeviceFileItem :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getDeviceFileItem db User {userId} fileId =
  maybeFirstRow fromOnly $ DB.query db "SELECT chat_item_id FROM device_files WHERE user_id = ? AND file_id = ?" (userId, fileId)

deleteDeviceFile :: DB.Connection -> User -> Int64 -> IO ()
deleteDeviceFile db User {userId} fileId = DB.execute db "DELETE FROM device_files WHERE user_id = ? AND file_id = ?" (userId, fileId)

itemHasFile :: DB.Connection -> User -> Int64 -> IO Bool
itemHasFile db User {userId} itemId =
  -- E9h8b: the record that shows a file that the user sent from another device (historySndFileStatus) is not a file here
  not . null <$> (DB.query db "SELECT 1 FROM files WHERE user_id = ? AND chat_item_id = ? AND COALESCE(ci_file_status, '') != ? LIMIT 1" (userId, itemId, historySndFileStatus) :: IO [Only Int64])

-- | E9h5g. The received file of the item (an XFTP file, not cancelled) that has no part of its description yet (the
-- invitation keeps an empty description of part 0, see dummyFileDescr).
getItemRcvFileNoDescr :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getItemRcvFileNoDescr db User {userId} itemId =
  maybeFirstRow fromOnly $
    DB.query
      db
      ( "SELECT f.file_id FROM files f JOIN rcv_files r ON r.file_id = f.file_id LEFT JOIN xftp_file_descriptions d ON d.file_descr_id = r.file_descr_id WHERE f.user_id = ? AND f.chat_item_id = ? AND f.protocol = 'xftp' AND COALESCE(f.cancelled, 0) = 0"
          <> " AND (r.file_descr_id IS NULL OR (d.file_descr_part_no = 0 AND d.file_descr_text = ''))"
      )
      (userId, itemId)

-- | Makes the file the file of the item.
-- | E9h8. The record of the received file of a message that this device knows only from the history of another
-- device (a page, or the copy of the profile) is the file of the item, with the digest that the page gave (a file of
-- a contact keeps no digest in its record otherwise).
setHistoryRcvFile :: DB.Connection -> User -> Int64 -> Int64 -> Maybe FileDigest -> IO ()
setHistoryRcvFile db User {userId} fileId itemId digest =
  DB.execute db "UPDATE files SET chat_item_id = ?, file_digest = COALESCE(file_digest, ?) WHERE user_id = ? AND file_id = ?" (itemId, digest, userId, fileId)

-- | E9h8. The file is the record that this device made for a received file that it knows only from the history (see
-- setHistoryRcvFile): it is offered, has no part of its description, and the item has what a page said of the file
-- (device_history_files). The user, the item, and the contact or the group of the item.
getHistoryRcvFile :: DB.Connection -> Int64 -> IO (Maybe (UserId, Int64, Maybe Int64, Maybe Int64))
getHistoryRcvFile db fileId =
  maybeFirstRow id $
    DB.query
      db
      ( "SELECT f.user_id, f.chat_item_id, i.contact_id, i.group_id FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id JOIN device_history_files h ON h.chat_item_id = f.chat_item_id"
          <> " JOIN rcv_files r ON r.file_id = f.file_id LEFT JOIN xftp_file_descriptions d ON d.file_descr_id = r.file_descr_id"
          <> " WHERE f.file_id = ? AND f.ci_file_status = 'rcv_invitation' AND COALESCE(f.cancelled, 0) = 0"
          <> " AND (r.file_descr_id IS NULL OR (d.file_descr_part_no = 0 AND d.file_descr_text = ''))"
      )
      (Only fileId)

-- | E9h8b. The status of the record of a file that the user sent from another device and that this device knows only
-- from the history of another device (a page, or the copy of the profile): the item shows the file (its name and
-- size) and the tap on it asks the other devices for it. Not a status of upstream: it is read as CIFSInvalid (JSON
-- {"type":"invalid","text":"snd_other_device"}), the only status of a sent file that no upstream code acts on. The
-- record has no snd_files or rcv_files row; it is deleted when the file of the message comes (attachDeviceSndFile).
historySndFileStatus :: Text
historySndFileStatus = "snd_other_device"

-- | E9h8b. The record of the file of a sent message that this device knows only from the history (see
-- historySndFileStatus), with the name, the size and the digest that the page gave. Not when the item has a record
-- of a file.
createHistorySndFile :: DB.Connection -> User -> Int64 -> Maybe Int64 -> Maybe Int64 -> Integer -> String -> Integer -> Maybe FileDigest -> IO ()
createHistorySndFile db User {userId} itemId contactId_ groupId_ chunkSize fileName fileSize digest = do
  ts <- getCurrentTime
  DB.execute
    db
    ( "INSERT INTO files (user_id, contact_id, group_id, chat_item_id, file_name, file_size, chunk_size, file_digest, ci_file_status, protocol, created_at, updated_at)"
        <> " SELECT ?,?,?,?,?,?,?,?,?,'xftp',?,? WHERE NOT EXISTS (SELECT 1 FROM files WHERE user_id = ? AND chat_item_id = ?)"
    )
    ((userId, contactId_, groupId_, itemId, fileName, fromIntegral fileSize :: Int64, fromIntegral chunkSize :: Int64, digest) :. (historySndFileStatus, ts, ts, userId, itemId))

-- | E9h8b. The file is the record of a file that the user sent from another device that this device knows only from
-- the history (createHistorySndFile): the user, the item, and the contact or the group of the item (as
-- getHistoryRcvFile).
getHistorySndFile :: DB.Connection -> Int64 -> IO (Maybe (UserId, Int64, Maybe Int64, Maybe Int64))
getHistorySndFile db fileId =
  maybeFirstRow id $
    DB.query
      db
      "SELECT f.user_id, f.chat_item_id, i.contact_id, i.group_id FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE f.file_id = ? AND f.ci_file_status = ?"
      (fileId, historySndFileStatus)

setFileItem :: DB.Connection -> User -> Int64 -> Int64 -> IO ()
setFileItem db User {userId} fileId itemId =
  DB.execute db "UPDATE files SET chat_item_id = ? WHERE user_id = ? AND file_id = ?" (itemId, userId, fileId)

-- | The download of a file that has no item yet (a file that the user sent from another device) is accepted.
acceptDeviceFile :: DB.Connection -> User -> Int64 -> FilePath -> IO ()
acceptDeviceFile db User {userId} fileId filePath = do
  currentTs <- getCurrentTime
  DB.execute db "UPDATE files SET file_path = ?, ci_file_status = 'rcv_accepted', updated_at = ? WHERE user_id = ? AND file_id = ?" (filePath, currentTs, userId, fileId)
  DB.execute db "UPDATE rcv_files SET user_approved_relays = 1, file_status = 'accepted', updated_at = ? WHERE file_id = ?" (currentTs, fileId)

-- | The downloaded file becomes the file of the message that the user sent from another device.
setDeviceSndFile :: DB.Connection -> User -> Int64 -> Int64 -> IO ()
setDeviceSndFile db User {userId} fileId itemId = do
  currentTs <- getCurrentTime
  DB.execute db "UPDATE files SET chat_item_id = ?, ci_file_status = 'snd_complete', updated_at = ? WHERE user_id = ? AND file_id = ?" (itemId, currentTs, userId, fileId)

-- | E9h5h: the download of a file that the user sent from another device ended. In the transaction that ends the
-- download, the file becomes the file of its message (snd_complete) and its device_files row is deleted, so the file
-- is never a received file that is complete (rcv_complete without a message). False for any other file: it is
-- received as before.
attachDeviceSndFile :: DB.Connection -> User -> Int64 -> IO Bool
attachDeviceSndFile db user@User {userId} fileId =
  getDeviceSndFileItem db user fileId >>= \case
    Nothing -> pure False
    Just itemId -> do
      -- E9h8b: the record that showed the file while this device knew it only from the history
      DB.execute db "DELETE FROM files WHERE user_id = ? AND chat_item_id = ? AND ci_file_status = ?" (userId, itemId, historySndFileStatus)
      setDeviceSndFile db user fileId itemId
      deleteDeviceFile db user fileId
      pure True

-- | E9h5h: the file is a download of a file that the user sent from another device that is not the file of its message
-- yet (device_files, no item): the events of a received file are not sent for it.
isDeviceSndFile :: DB.Connection -> User -> Int64 -> IO Bool
isDeviceSndFile db user fileId = isJust <$> getDeviceSndFileItem db user fileId

-- the message of a file that the user sent from another device while the file has no item (device_files)
getDeviceSndFileItem :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getDeviceSndFileItem db User {userId} fileId
  | not devicesSupported = pure Nothing
  | otherwise = maybeFirstRow fromOnly $ DB.query db "SELECT df.chat_item_id FROM device_files df JOIN files f ON f.file_id = df.file_id WHERE df.user_id = ? AND df.file_id = ? AND f.chat_item_id IS NULL" (userId, fileId)

-- Media on demand between the devices (E9h, H3).

-- | The request of this device for the file of a message (device_file_reqs).
data DeviceFileReqRow = DeviceFileReqRow
  { dfrReqId :: Text,
    dfrItemId :: Int64,
    dfrState :: Text,
    dfrDeviceId :: Maybe Int64,
    dfrTried :: Text,
    dfrFileId :: Maybe Int64,
    dfrReq :: Text,
    dfrAskedAt :: Maybe UTCTime
  }
  deriving (Show)

-- | The file of a message on this device (the newest record of the item): its record, name, size, digest, status,
-- path (in the files folder, or a path), the key of the file on the disk, and when the file servers expire it.
data ItemFileRow = ItemFileRow
  { ifFileId :: Int64,
    ifName :: String,
    ifSize :: Integer,
    ifDigest :: Maybe FileDigest,
    ifStatus :: Maybe Text,
    ifPath :: Maybe FilePath,
    ifCryptoArgs :: Maybe CryptoFileArgs,
    ifExpiresAt :: Maybe UTCTime,
    ifCreatedAt :: UTCTime
  }

-- (the file that getItemFileId finds)
getItemFileRow :: DB.Connection -> User -> Int64 -> IO (Maybe ItemFileRow)
getItemFileRow db user@User {userId} itemId =
  getItemFileId db user itemId >>= \case
    Nothing -> pure Nothing
    Just fileId ->
      maybeFirstRow toRow $
        DB.query
          db
          "SELECT file_id, file_name, file_size, file_digest, ci_file_status, file_path, file_crypto_key, file_crypto_nonce, file_expires_at, created_at FROM files WHERE user_id = ? AND file_id = ?"
          (userId, fileId)
  where
    toRow :: (Int64, String, Int64, Maybe ByteString, Maybe Text, Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce) :. (Maybe UTCTime, UTCTime) -> ItemFileRow
    toRow ((ifFileId, ifName, size, digest, ifStatus, ifPath, key, nonce) :. (ifExpiresAt, ifCreatedAt)) =
      ItemFileRow {ifFileId, ifName, ifSize = fromIntegral size, ifDigest = FileDigest <$> digest, ifStatus, ifPath, ifCryptoArgs = CFArgs <$> key <*> nonce, ifExpiresAt, ifCreatedAt}

deviceFileReqQuery :: Query
deviceFileReqQuery = "SELECT req_id, chat_item_id, state, device_id, tried, file_id, req_json, asked_at FROM device_file_reqs"

toDeviceFileReq :: (Text, Int64, Text, Maybe Int64, Text, Maybe Int64, Text, Maybe UTCTime) -> DeviceFileReqRow
toDeviceFileReq (dfrReqId, dfrItemId, dfrState, dfrDeviceId, dfrTried, dfrFileId, dfrReq, dfrAskedAt) = DeviceFileReqRow {dfrReqId, dfrItemId, dfrState, dfrDeviceId, dfrTried, dfrFileId, dfrReq, dfrAskedAt}

getDeviceFileReqByItem :: DB.Connection -> User -> Int64 -> IO (Maybe DeviceFileReqRow)
getDeviceFileReqByItem db User {userId} itemId =
  maybeFirstRow toDeviceFileReq $ DB.query db (deviceFileReqQuery <> " WHERE user_id = ? AND chat_item_id = ? ORDER BY updated_at DESC LIMIT 1") (userId, itemId)

getDeviceFileReqById :: DB.Connection -> User -> Text -> IO (Maybe DeviceFileReqRow)
getDeviceFileReqById db User {userId} reqId =
  maybeFirstRow toDeviceFileReq $ DB.query db (deviceFileReqQuery <> " WHERE user_id = ? AND req_id = ?") (userId, reqId)

getDeviceFileReqByFile :: DB.Connection -> User -> Int64 -> IO (Maybe DeviceFileReqRow)
getDeviceFileReqByFile db User {userId} fileId =
  maybeFirstRow toDeviceFileReq $ DB.query db (deviceFileReqQuery <> " WHERE user_id = ? AND file_id = ? AND state = 'answered'") (userId, fileId)

-- | Writes the request of the message: the one row of the message.
setDeviceFileReq :: DB.Connection -> User -> DeviceFileReqRow -> IO ()
setDeviceFileReq db User {userId} DeviceFileReqRow {dfrReqId, dfrItemId, dfrState, dfrDeviceId, dfrTried, dfrFileId, dfrReq, dfrAskedAt} = do
  ts <- getCurrentTime
  DB.execute db "DELETE FROM device_file_reqs WHERE user_id = ? AND (chat_item_id = ? OR req_id = ?)" (userId, dfrItemId, dfrReqId)
  DB.execute
    db
    "INSERT INTO device_file_reqs (req_id, user_id, chat_item_id, state, device_id, tried, file_id, req_json, asked_at, created_at, updated_at) VALUES (?,?,?,?,?,?,?,?,?,?,?)"
    ((dfrReqId, userId, dfrItemId, dfrState, dfrDeviceId, dfrTried, dfrFileId, dfrReq) :. (dfrAskedAt, ts, ts))

-- | The item of the file: the message that the file is downloaded for (device_files), or the item of its record.
getFileItemId :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getFileItemId db user@User {userId} fileId =
  getDeviceFileItem db user fileId >>= \case
    Just itemId -> pure $ Just itemId
    Nothing -> fmap join . maybeFirstRow fromOnly $ DB.query db "SELECT chat_item_id FROM files WHERE user_id = ? AND file_id = ?" (userId, fileId)

-- | The conversation of the item: the contact or the group (its main conversation).
getItemChat :: DB.Connection -> User -> Int64 -> IO (Maybe (Maybe Int64, Maybe Int64))
getItemChat db User {userId} itemId =
  maybeFirstRow id $ DB.query db "SELECT contact_id, group_id FROM chat_items WHERE user_id = ? AND chat_item_id = ?" (userId, itemId)

deleteDeviceFileReq :: DB.Connection -> User -> Text -> IO ()
deleteDeviceFileReq db User {userId} reqId = DB.execute db "DELETE FROM device_file_reqs WHERE user_id = ? AND req_id = ?" (userId, reqId)

-- | The file that this device downloads for the message: the record of the file that the user sent from another
-- device (device_files), or the newest file of the item.
getItemFileId :: DB.Connection -> User -> Int64 -> IO (Maybe Int64)
getItemFileId db user@User {userId} itemId =
  getDeviceFile db user itemId >>= \case
    Just fileId -> pure $ Just fileId
    Nothing -> maybeFirstRow fromOnly $ DB.query db "SELECT file_id FROM files WHERE user_id = ? AND chat_item_id = ? ORDER BY file_id DESC LIMIT 1" (userId, itemId)

-- | Before the file that another device uploaded for the request of this device is added to the message: the
-- records of a file of the message that is not complete and not on its way (an offer whose description expired, a
-- download that failed) are deleted, and so is a download of a file that the user sent from another device that did
-- not end (device_files), so that the new file is the file of the message.
-- E9h8b: two records stay. An offered file without any part of its description (a file known only from the history,
-- E9h8; or an invitation whose description came to another device, E9h5g) takes the description of the answer
-- (receiveDeviceFile), so the file keeps its id: the apps open the file that the user tapped when it arrives (they wait
-- for that id). And the record that shows a file that the user sent from another device (historySndFileStatus) stays
-- until the downloaded file replaces it (attachDeviceSndFile), so the message shows its file meanwhile.
clearItemFileForAnswer :: DB.Connection -> User -> Int64 -> IO ()
clearItemFileForAnswer db user@User {userId} itemId = do
  keep_ <- getItemRcvFileNoDescr db user itemId
  oldIds <- map fromOnly <$> DB.query db "SELECT file_id FROM device_files WHERE user_id = ? AND chat_item_id = ?" (userId, itemId)
  DB.execute db "DELETE FROM device_files WHERE user_id = ? AND chat_item_id = ?" (userId, itemId)
  forM_ (oldIds :: [Int64]) $ \fileId -> DB.execute db "DELETE FROM files WHERE user_id = ? AND file_id = ? AND chat_item_id IS NULL" (userId, fileId)
  DB.execute db "DELETE FROM files WHERE user_id = ? AND chat_item_id = ? AND file_id != ? AND (ci_file_status IS NULL OR ci_file_status NOT IN ('rcv_complete', 'rcv_accepted', 'rcv_transfer', 'snd_stored', 'snd_transfer', 'snd_complete', ?))" (userId, itemId, fromMaybe 0 keep_, historySndFileStatus)

createDeviceFileUpload :: DB.Connection -> User -> Int64 -> Int64 -> Text -> Text -> String -> Integer -> Maybe FileDigest -> IO ()
createDeviceFileUpload db User {userId} fileId dId reqId reqJson fileName fileSize fileDigest = do
  ts <- getCurrentTime
  DB.execute
    db
    "INSERT INTO device_file_uploads (file_id, user_id, device_id, req_id, req_json, file_name, file_size, file_digest, created_at, updated_at) VALUES (?,?,?,?,?,?,?,?,?,?)"
    ((fileId, userId, dId, reqId, reqJson, fileName, fromIntegral fileSize :: Int64, fileDigest) :. (ts, ts))

-- | The upload for a request of a device: the device, the request (its JSON), the name, the size and the digest of
-- the file, and whether the upload ended.
getDeviceFileUpload :: DB.Connection -> Int64 -> IO (Maybe (Int64, Text, String, Integer, Maybe FileDigest, Bool))
getDeviceFileUpload db fileId =
  maybeFirstRow toUpload $ DB.query db "SELECT device_id, req_json, file_name, file_size, file_digest, uploaded FROM device_file_uploads WHERE file_id = ?" (Only fileId)
  where
    toUpload :: (Int64, Text, String, Int64, Maybe ByteString, BoolInt) -> (Int64, Text, String, Integer, Maybe FileDigest, Bool)
    toUpload (dId, reqJson, name, size, digest, BI uploaded) = (dId, reqJson, name, fromIntegral size, FileDigest <$> digest, uploaded)

getDeviceFileUploadByReq :: DB.Connection -> User -> Int64 -> Text -> IO (Maybe Int64)
getDeviceFileUploadByReq db User {userId} dId reqId =
  maybeFirstRow fromOnly $ DB.query db "SELECT file_id FROM device_file_uploads WHERE user_id = ? AND device_id = ? AND req_id = ?" (userId, dId, reqId)

-- | The upload made progress (or ended, True): its time without progress starts again.
touchDeviceFileUpload :: DB.Connection -> Int64 -> Bool -> IO ()
touchDeviceFileUpload db fileId uploaded = do
  ts <- getCurrentTime
  DB.execute db "UPDATE device_file_uploads SET updated_at = ?, uploaded = MAX(uploaded, ?) WHERE file_id = ?" (ts, BI uploaded, fileId)

getStaleDeviceFileUploads :: DB.Connection -> User -> UTCTime -> IO [Int64]
getStaleDeviceFileUploads db User {userId} before =
  map fromOnly <$> DB.query db "SELECT file_id FROM device_file_uploads WHERE user_id = ? AND updated_at < ?" (userId, before)

deleteDeviceFileUpload :: DB.Connection -> Int64 -> IO ()
deleteDeviceFileUpload db fileId = DB.execute db "DELETE FROM device_file_uploads WHERE file_id = ?" (Only fileId)

deletePendingSend :: DB.Connection -> Int64 -> IO ()
deletePendingSend db pendingId = DB.execute db "DELETE FROM device_pending_sends WHERE pending_id = ?" (Only pendingId)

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

-- | The uid of this device in the profile: the new one is kept unless the profile has one.
getOwnDeviceUid :: DB.Connection -> User -> Text -> IO Text
getOwnDeviceUid db User {userId} newUid = do
  DB.execute db "INSERT INTO device_profiles (user_id, enabled, device_uid) VALUES (?,0,?) ON CONFLICT (user_id) DO UPDATE SET device_uid = COALESCE(device_profiles.device_uid, EXCLUDED.device_uid)" (userId, newUid)
  maybe newUid fromOnly <$> maybeFirstRow id (DB.query db "SELECT device_uid FROM device_profiles WHERE user_id = ? AND device_uid IS NOT NULL" (Only userId))

setDeviceUid :: DB.Connection -> Int64 -> Text -> IO ()
setDeviceUid db dId deviceUid = DB.execute db "UPDATE devices SET device_uid = ? WHERE device_id = ?" (deviceUid, dId)

getDeviceUid :: DB.Connection -> Int64 -> IO (Maybe Text)
getDeviceUid db dId = (>>= fromOnly) <$> maybeFirstRow id (DB.query db "SELECT device_uid FROM devices WHERE device_id = ?" (Only dId))

getDeviceByUid :: DB.Connection -> User -> Text -> IO (Maybe Device)
getDeviceByUid db User {userId} deviceUid =
  maybeFirstRow toDevice $ DB.query db (deviceQuery <> " WHERE user_id = ? AND device_uid = ?") (userId, deviceUid)

-- | The device that another device of the profile made known: it is confirmed by that.
setDeviceIntroduced :: DB.Connection -> Device -> IO ()
setDeviceIntroduced db Device {deviceId} = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET introduced = 1, local_verified = 1, peer_verified = 1, updated_at = ? WHERE device_id = ?" (ts, deviceId)

getDeviceIntroduced :: DB.Connection -> Int64 -> IO Bool
getDeviceIntroduced db dId =
  maybe False (\(BI b) -> b) <$> maybeFirstRow fromOnly (DB.query db "SELECT introduced FROM devices WHERE device_id = ?" (Only dId))

setDevicePeerVerified :: DB.Connection -> Device -> Bool -> IO Device
setDevicePeerVerified db d@Device {deviceId} verified = do
  ts <- getCurrentTime
  DB.execute db "UPDATE devices SET peer_verified = ?, updated_at = ? WHERE device_id = ?" (BI verified, ts, deviceId)
  pure (d :: Device) {peerVerified = verified}

-- | The connections of the members of the group, whoever has them (R-IDLE: the user sent to the group).
getGroupMemberConns :: DB.Connection -> Int64 -> IO [AgentConnId]
getGroupMemberConns db groupId =
  map fromOnly <$> DB.query db "SELECT c.agent_conn_id FROM connections c JOIN group_members m ON m.group_member_id = c.group_member_id WHERE m.group_id = ?" (Only groupId)

-- | The connections of the conversations of the profile with a file that this device is sending (it is stored or
-- being uploaded, since the time): when the upload ends this device sends the description of the file to the
-- contact or to the members, so it keeps the conversation until then (R-IDLE).
getConnsSendingFiles :: DB.Connection -> User -> UTCTime -> IO [AgentConnId]
getConnsSendingFiles db User {userId} since = do
  cts <- DB.query db "SELECT c.agent_conn_id FROM files f JOIN connections c ON c.contact_id = f.contact_id WHERE f.user_id = ? AND f.created_at > ? AND (f.ci_file_status = 'snd_stored' OR f.ci_file_status LIKE 'snd_transfer%')" (userId, since)
  gs <- DB.query db "SELECT c.agent_conn_id FROM files f JOIN group_members m ON m.group_id = f.group_id JOIN connections c ON c.group_member_id = m.group_member_id WHERE f.user_id = ? AND f.created_at > ? AND (f.ci_file_status = 'snd_stored' OR f.ci_file_status LIKE 'snd_transfer%')" (userId, since)
  pure $ map fromOnly cts <> map fromOnly gs

-- | The number of the last numbered message for the device, and the number that the device acknowledged.
getDeviceSndSeqs :: DB.Connection -> Int64 -> IO (Int64, Int64)
getDeviceSndSeqs db dId =
  fromMaybe (0, 0) <$> maybeFirstRow id (DB.query db "SELECT snd_seq, snd_acked FROM devices WHERE device_id = ?" (Only dId))

-- | The change of the devices of the profile that this device, its main device, has not completed: its kind ("add",
-- "remove"), the device (0: the invitation is being made) and when it began. See d20261231_device_membership.
getPendingChange :: DB.Connection -> User -> IO (Maybe (Text, Int64, UTCTime))
getPendingChange db User {userId} =
  (>>= pending) <$> maybeFirstRow id (DB.query db "SELECT pending_change, pending_device_id, pending_at FROM device_profiles WHERE user_id = ?" (Only userId))
  where
    pending :: (Maybe Text, Maybe Int64, Maybe UTCTime) -> Maybe (Text, Int64, UTCTime)
    pending (kind_, dId_, ts_) = (,,) <$> kind_ <*> dId_ <*> ts_

-- | Records the change unless the profile has one that is not completed: False when it has. In one transaction:
-- of two commands at the same time one gets True. False also when this device is not the main device (any more:
-- it stopped being it after the command checked, see setMainDevice).
reservePendingChange :: DB.Connection -> User -> Text -> Int64 -> IO Bool
reservePendingChange db user@User {userId} kind dId =
  (,) <$> getMainDevice db user <*> getPendingChange db user >>= \case
    (Just _, _) -> pure False
    (_, Just _) -> pure False
    (Nothing, Nothing) -> do
      ts <- getCurrentTime
      DB.execute db "INSERT INTO device_profiles (user_id, enabled) VALUES (?,0) ON CONFLICT (user_id) DO NOTHING" (Only userId)
      DB.execute db "UPDATE device_profiles SET pending_change = ?, pending_device_id = ?, pending_at = ? WHERE user_id = ?" (kind, dId, ts, userId)
      pure True

-- | The device of the change that was recorded without it.
setPendingChangeDevice :: DB.Connection -> User -> Int64 -> IO ()
setPendingChangeDevice db User {userId} dId =
  DB.execute db "UPDATE device_profiles SET pending_device_id = ? WHERE user_id = ? AND pending_change IS NOT NULL" (dId, userId)

clearPendingChange :: DB.Connection -> User -> IO ()
clearPendingChange db User {userId} =
  DB.execute db "UPDATE device_profiles SET pending_change = NULL, pending_device_id = NULL, pending_at = NULL, pending_uid = NULL WHERE user_id = ?" (Only userId)

setIntroPending :: DB.Connection -> Int64 -> Maybe Int64 -> IO ()
setIntroPending db dId newId_ = DB.execute db "UPDATE devices SET intro_pending = ? WHERE device_id = ?" (newId_, dId)

getIntroPending :: DB.Connection -> Int64 -> IO (Maybe Int64)
getIntroPending db dId = (>>= fromOnly) <$> maybeFirstRow id (DB.query db "SELECT intro_pending FROM devices WHERE device_id = ?" (Only dId))

-- | The devices of the profile whose "ask" of the main device for the new device did not age yet (see askAged in
-- Simplex.Chat.Devices). A device that is not in the profile any more does not count.
countIntroPending :: DB.Connection -> User -> Int64 -> IO Int
countIntroPending db User {userId} newId =
  maybe 0 fromOnly <$> maybeFirstRow id (DB.query db "SELECT COUNT(1) FROM devices WHERE user_id = ? AND intro_pending = ? AND device_status = ?" (userId, newId, DSActive))

addRemovedUid :: DB.Connection -> User -> Text -> IO ()
addRemovedUid db User {userId} deviceUid = do
  ts <- getCurrentTime
  DB.execute db "INSERT INTO device_removed_uids (user_id, device_uid, created_at) VALUES (?,?,?) ON CONFLICT (user_id, device_uid) DO NOTHING" (userId, deviceUid, ts)

getRemovedUids :: DB.Connection -> User -> IO [Text]
getRemovedUids db User {userId} =
  map fromOnly <$> DB.query db "SELECT device_uid FROM device_removed_uids WHERE user_id = ? ORDER BY created_at, device_uid" (Only userId)

isRemovedUid :: DB.Connection -> User -> Text -> IO Bool
isRemovedUid db User {userId} deviceUid =
  maybe False ((> (0 :: Int)) . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT COUNT(1) FROM device_removed_uids WHERE user_id = ? AND device_uid = ?" (userId, deviceUid))

-- | The uid of the device of the removal that is not completed (see d20270102_device_join_gate).
setRemovalUid :: DB.Connection -> User -> Maybe Text -> IO ()
setRemovalUid db User {userId} uid_ =
  DB.execute db "UPDATE device_profiles SET pending_uid = ? WHERE user_id = ? AND pending_change IS NOT NULL" (uid_, userId)

getRemovalUid :: DB.Connection -> User -> IO (Maybe Text)
getRemovalUid db User {userId} =
  (>>= fromOnly) <$> maybeFirstRow id (DB.query db "SELECT pending_uid FROM device_profiles WHERE user_id = ?" (Only userId))

-- | The devices of the profile that the main device asked for an invitation for the new device, and whose "ask"
-- did not age yet: the device and its connection.
getIntroAsked :: DB.Connection -> User -> Int64 -> IO [(Int64, AgentConnId)]
getIntroAsked db User {userId} newId =
  DB.query db "SELECT device_id, agent_conn_id FROM devices WHERE user_id = ? AND intro_pending = ? AND device_status = ? ORDER BY device_id" (userId, newId, DSActive)

-- | The device is the one that this device invited when its main device (fromId) asked for the device with this
-- number there (see d20270104_device_intro_ids).
setDeviceIntro :: DB.Connection -> Int64 -> Int64 -> Int64 -> IO ()
setDeviceIntro db dId fromId newId =
  DB.execute db "UPDATE devices SET intro_from_id = ?, intro_new_id = ? WHERE device_id = ?" (fromId, newId, dId)

-- | The device that this device invited for this "ask" of the main device. Not a device that was removed since:
-- its record can stay until it says that it left.
getIntroDevice :: DB.Connection -> User -> Int64 -> Int64 -> IO (Maybe Int64)
getIntroDevice db User {userId} fromId newId =
  maybeFirstRow fromOnly $
    DB.query db "SELECT device_id FROM devices WHERE user_id = ? AND intro_from_id = ? AND intro_new_id = ? AND device_status NOT IN (?,?,?) ORDER BY device_id LIMIT 1" (userId, fromId, newId, DSRemoving, DSRemoved, DSForgotten)

-- | The main device (its record here) said that it removed the device with this number there (see
-- d20270105_device_intro_removed).
addIntroRemoved :: DB.Connection -> User -> Int64 -> Int64 -> IO ()
addIntroRemoved db User {userId} fromId newId = do
  ts <- getCurrentTime
  DB.execute db "INSERT INTO device_intro_removed (user_id, from_device_id, intro_id, created_at) VALUES (?,?,?,?) ON CONFLICT (user_id, from_device_id, intro_id) DO NOTHING" (userId, fromId, newId, ts)

isIntroRemoved :: DB.Connection -> User -> Int64 -> Int64 -> IO Bool
isIntroRemoved db User {userId} fromId newId =
  not . null <$> (DB.query db "SELECT 1 FROM device_intro_removed WHERE user_id = ? AND from_device_id = ? AND intro_id = ?" (userId, fromId, newId) :: IO [Only Int])

-- | The device got these connections from a device that left, and did not say yet that it has them (see
-- d20270106_device_gave_waiting).
addGaveWaiting :: DB.Connection -> User -> Int64 -> [AgentConnId] -> IO ()
addGaveWaiting db User {userId} toId acIds = do
  ts <- getCurrentTime
  forM_ acIds $ \acId ->
    DB.execute db "INSERT INTO device_gave_waiting (agent_conn_id, user_id, to_device_id, created_at) VALUES (?,?,?,?) ON CONFLICT (agent_conn_id) DO UPDATE SET to_device_id = EXCLUDED.to_device_id, created_at = EXCLUDED.created_at" (acId, userId, toId, ts)

-- | A device said that it has these connections.
deleteGaveWaiting :: DB.Connection -> [AgentConnId] -> IO ()
deleteGaveWaiting db acIds = forM_ acIds $ \acId -> DB.execute db "DELETE FROM device_gave_waiting WHERE agent_conn_id = ?" (Only acId)

-- | The time is over: those of the connections that the device did not say it has. They do not wait any more.
takeGaveWaiting :: DB.Connection -> Int64 -> [AgentConnId] -> IO [AgentConnId]
takeGaveWaiting db toId acIds = do
  waiting <- filterM (\acId -> not . null <$> (DB.query db "SELECT 1 FROM device_gave_waiting WHERE agent_conn_id = ? AND to_device_id = ?" (acId, toId) :: IO [Only Int])) acIds
  forM_ waiting $ \acId -> DB.execute db "DELETE FROM device_gave_waiting WHERE agent_conn_id = ?" (Only acId)
  pure waiting

getGaveWaiting :: DB.Connection -> User -> IO [(Int64, AgentConnId)]
getGaveWaiting db User {userId} =
  DB.query db "SELECT to_device_id, agent_conn_id FROM device_gave_waiting WHERE user_id = ? ORDER BY to_device_id" (Only userId)

-- | A message without a number for the device (see d20270103_device_notices), before it is given to the agent.
createNotice :: DB.Connection -> User -> Int64 -> Text -> Maybe Int64 -> Maybe ByteString -> IO Int64
createNotice db User {userId} dId kind refId body_ = do
  ts <- getCurrentTime
  DB.execute db "INSERT INTO device_notices (user_id, device_id, kind, ref_id, body, created_at) VALUES (?,?,?,?,?,?)" (userId, dId, kind, refId, DB.Binary <$> body_, ts)
  insertedRowId db

-- | The message of the agent with the notice.
setNoticeMsg :: DB.Connection -> Int64 -> Int64 -> IO ()
setNoticeMsg db noticeId agentMsgId =
  DB.execute db "UPDATE device_notices SET agent_msg_id = ? WHERE notice_id = ?" (agentMsgId, noticeId)

-- | The router of the device accepted the message of the agent, or refused it because the device deleted its
-- queue: a notice that ages is marked, another one is done.
noticeMsgSent :: DB.Connection -> Int64 -> Int64 -> IO ()
noticeMsgSent db dId agentMsgId = do
  DB.execute db "UPDATE device_notices SET sent = 1 WHERE device_id = ? AND agent_msg_id = ? AND kind IN ('ask','lm-removed')" (dId, agentMsgId)
  DB.execute db "DELETE FROM device_notices WHERE device_id = ? AND agent_msg_id = ? AND kind NOT IN ('ask','lm-removed')" (dId, agentMsgId)

-- | The agent could not deliver the message: the notice is not accepted, and is given to the agent again.
-- The notices after it that the router did not accept yet are given again too, after it (E8, F15: the device gets
-- the notices in their order; it can get these twice, the first time before the notice that failed).
noticeMsgFailed :: DB.Connection -> Int64 -> Int64 -> IO ()
noticeMsgFailed db dId agentMsgId = do
  DB.execute db "UPDATE device_notices SET agent_msg_id = NULL WHERE device_id = ? AND sent = 0 AND agent_msg_id IS NOT NULL AND notice_id > (SELECT MIN(f.notice_id) FROM device_notices f WHERE f.device_id = ? AND f.agent_msg_id = ?)" (dId, dId, agentMsgId)
  DB.execute db "UPDATE device_notices SET agent_msg_id = NULL, sent = 0 WHERE device_id = ? AND agent_msg_id = ?" (dId, agentMsgId)

-- | The agent has no message for the device any more, and these notices were neither accepted nor failed: the
-- event of the agent was lost (the chat was stopped). They are given to the agent again.
noticesUnhand :: DB.Connection -> Int64 -> IO ()
noticesUnhand db dId =
  DB.execute db "UPDATE device_notices SET agent_msg_id = NULL WHERE device_id = ? AND sent = 0 AND agent_msg_id IS NOT NULL" (Only dId)

-- | The notices for the device that the agent does not have, in their order: the notice and its body (Nothing: the
-- notice of the agent to a device that is removed). They are given to the agent in this order, and one is given
-- only after those before it (E8, F15: see sendNotice).
getNoticesToSend :: DB.Connection -> Int64 -> IO [(Int64, Maybe ByteString)]
getNoticesToSend db dId =
  map toSend <$> DB.query db "SELECT notice_id, body FROM device_notices WHERE device_id = ? AND agent_msg_id IS NULL ORDER BY notice_id" (Only dId)
  where
    toSend :: (Int64, Maybe (DB.Binary ByteString)) -> (Int64, Maybe ByteString)
    toSend (noticeId, body_) = (noticeId, (\(DB.Binary body) -> body) <$> body_)

-- | Nothing: there is no such notice for the device. Just True: the router accepted it.
getNoticeSent :: DB.Connection -> Int64 -> Text -> Maybe Int64 -> IO (Maybe Bool)
getNoticeSent db dId kind refId =
  (>>= fmap (> (0 :: Int)) . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT MAX(sent) FROM device_notices WHERE device_id = ? AND kind = ? AND COALESCE(ref_id, 0) = ?" (dId, kind, fromMaybe 0 refId))

deleteNotices :: DB.Connection -> Int64 -> Text -> Maybe Int64 -> IO ()
deleteNotices db dId kind refId =
  DB.execute db "DELETE FROM device_notices WHERE device_id = ? AND kind = ? AND COALESCE(ref_id, 0) = ?" (dId, kind, fromMaybe 0 refId)

-- | On the main device: the device that it added did not say yet that it takes part.
setJoinPending :: DB.Connection -> Int64 -> Bool -> IO ()
setJoinPending db dId awaited =
  DB.execute db "UPDATE devices SET join_pending = ? WHERE device_id = ?" (if awaited then Just (1 :: Int) else Nothing, dId)

getJoinPending :: DB.Connection -> Int64 -> IO Bool
getJoinPending db dId =
  maybe False ((== Just (1 :: Int)) . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT join_pending FROM devices WHERE device_id = ?" (Only dId))

-- | 0: this device takes part in the profile. See d20270102_device_join_gate.
getJoinGate :: DB.Connection -> User -> IO Int
#if defined(dbPostgres)
getJoinGate _ _ = pure 0
#else
getJoinGate db User {userId} =
  maybe 0 (fromMaybe 0 . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT join_gate FROM device_profiles WHERE user_id = ?" (Only userId))
#endif

-- | This device was added to the profile: it waits for the list of the main device.
startJoinGate :: DB.Connection -> User -> IO ()
startJoinGate db User {userId} = do
  DB.execute db "DELETE FROM device_join_uids WHERE user_id = ?" (Only userId)
  DB.execute db "INSERT INTO device_profiles (user_id, enabled) VALUES (?,0) ON CONFLICT (user_id) DO NOTHING" (Only userId)
  DB.execute db "UPDATE device_profiles SET join_gate = 1, join_main = NULL WHERE user_id = ?" (Only userId)

-- | The devices of the list of the main device: this device waits for them. Only when it waits for the list.
setJoinUids :: DB.Connection -> User -> [Text] -> IO ()
setJoinUids db user@User {userId} uids = do
  gate <- getJoinGate db user
  when (gate == 1) $ do
    forM_ uids $ \deviceUid ->
      DB.execute db "INSERT INTO device_join_uids (user_id, device_uid) VALUES (?,?) ON CONFLICT (user_id, device_uid) DO NOTHING" (userId, deviceUid)
    DB.execute db "UPDATE device_profiles SET join_gate = 2 WHERE user_id = ?" (Only userId)

-- | The device is not awaited any more: the "ask" of the main device to it aged. Kept also when the list did not
-- come yet (setJoinUids does not change it). Not on a device that takes part already.
ageJoinUid :: DB.Connection -> User -> Text -> IO ()
ageJoinUid db user@User {userId} deviceUid = do
  gate <- getJoinGate db user
  when (gate /= 0) $
    DB.execute db "INSERT INTO device_join_uids (user_id, device_uid, aged) VALUES (?,?,1) ON CONFLICT (user_id, device_uid) DO UPDATE SET aged = 1" (userId, deviceUid)

-- | This device can take part: it has the list of the main device and awaits no device of it. A device is awaited
-- until this device is connected to it and confirmed it, or it was removed from the profile (the list does not
-- bring back a uid that this device has as removed), or its "ask" aged (ageJoinUid).
joinGateReady :: DB.Connection -> User -> IO Bool
joinGateReady db user@User {userId} = do
  gate <- getJoinGate db user
  awaited <- awaitedCount
  pure $ gate == 2 && awaited == 0
  where
    awaitedCount :: IO Int
    awaitedCount =
      maybe 0 fromOnly
        <$> maybeFirstRow
          id
          ( DB.query
              db
              "SELECT COUNT(1) FROM device_join_uids j WHERE j.user_id = ? AND COALESCE(j.aged, 0) = 0 AND NOT EXISTS (SELECT 1 FROM device_removed_uids r WHERE r.user_id = j.user_id AND r.device_uid = j.device_uid) AND NOT EXISTS (SELECT 1 FROM devices d WHERE d.user_id = j.user_id AND d.device_uid = j.device_uid AND d.device_status = ?)"
              (userId, DSActive)
          )

-- | E9m (E8, F21 Q3): when the gate opens (joinGateReady), the devices of the list that it opens without: their "ask"
-- aged (ageJoinUid), this device is not connected to them, and they were not removed. Before endJoinGate, which
-- deletes the rows.
getAgedJoinUids :: DB.Connection -> User -> IO [Text]
getAgedJoinUids db User {userId} =
  map fromOnly
    <$> DB.query
      db
      "SELECT j.device_uid FROM device_join_uids j WHERE j.user_id = ? AND COALESCE(j.aged, 0) = 1 AND NOT EXISTS (SELECT 1 FROM device_removed_uids r WHERE r.user_id = j.user_id AND r.device_uid = j.device_uid) AND NOT EXISTS (SELECT 1 FROM devices d WHERE d.user_id = j.user_id AND d.device_uid = j.device_uid AND d.device_status = ?) ORDER BY j.device_uid"
      (userId, DSActive)

-- | This device takes part from now. Nothing: it took part already. Just True: it was made the main device in the
-- meantime (setJoinMain).
endJoinGate :: DB.Connection -> User -> IO (Maybe Bool)
endJoinGate db user@User {userId} = do
  gate <- getJoinGate db user
  if gate == 0
    then pure Nothing
    else do
      mainNamed <- maybe False ((== Just (1 :: Int)) . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT join_main FROM device_profiles WHERE user_id = ?" (Only userId))
      DB.execute db "DELETE FROM device_join_uids WHERE user_id = ?" (Only userId)
      DB.execute db "UPDATE device_profiles SET join_gate = 0, join_main = NULL WHERE user_id = ?" (Only userId)
      pure $ Just mainNamed

-- | Another device made this device the main device while it did not take part yet.
setJoinMain :: DB.Connection -> User -> IO ()
setJoinMain db User {userId} = DB.execute db "UPDATE device_profiles SET join_main = 1 WHERE user_id = ?" (Only userId)

-- | A hand-over of the main device begins (see d20270107_device_main_handover): its number. No device answered it,
-- and what was not given to the agent for a hand-over that was stopped is not sent.
startHandover :: DB.Connection -> User -> IO Int64
startHandover db user@User {userId} = do
  -- the number is the version of the choice when the hand-over is complete (see DCMMain): after every number that
  -- this device used and after the version that it has
  (mainSeq, _) <- getMainVersion db user
  h <- (+ 1) . max mainSeq <$> getHandoverSeq db user
  DB.execute db "UPDATE device_profiles SET handover_seq = ? WHERE user_id = ?" (h, userId)
  DB.execute db "UPDATE devices SET handover_ack = NULL WHERE user_id = ?" (Only userId)
  DB.execute db "DELETE FROM device_notices WHERE user_id = ? AND kind = 'handover' AND agent_msg_id IS NULL" (Only userId)
  getHandoverSeq db user

getHandoverSeq :: DB.Connection -> User -> IO Int64
getHandoverSeq db User {userId} =
  maybe 0 (fromMaybe 0 . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT handover_seq FROM device_profiles WHERE user_id = ?" (Only userId))

-- | The device answered the hand-over with this number.
setHandoverAck :: DB.Connection -> Int64 -> Int64 -> IO ()
setHandoverAck db dId h = DB.execute db "UPDATE devices SET handover_ack = ? WHERE device_id = ?" (h, dId)

-- | The devices of the profile that did not answer the hand-over with this number.
getHandoverWaiting :: DB.Connection -> User -> Int64 -> IO [Device]
getHandoverWaiting db user h =
  getActiveUserDevices db user >>= filterM (\Device {deviceId} -> (/= Just h) <$> handoverAck deviceId)
  where
    handoverAck :: Int64 -> IO (Maybe Int64)
    handoverAck dId = (>>= fromOnly) <$> maybeFirstRow id (DB.query db "SELECT handover_ack FROM devices WHERE device_id = ?" (Only dId))

-- | The devices of the profile whose router did not accept a "removed" of this device yet (the notice is deleted
-- when it did, see noticeMsgSent).
getRemovalsInFlight :: DB.Connection -> User -> IO [Int64]
getRemovalsInFlight db User {userId} =
  map fromOnly <$> DB.query db "SELECT DISTINCT n.device_id FROM device_notices n JOIN devices d ON d.device_id = n.device_id WHERE n.user_id = ? AND n.kind = 'removed' AND d.device_status = ? ORDER BY n.device_id" (userId, DSActive)

-- | The devices of the profile with a notice of this device, of any kind, that their router did not accept yet: it
-- was not given to the agent, or what happened to it is not known, and it can be sent again (see retryNotices). An
-- "ask" that was accepted and ages is not one. The hand-over of the main device is not completed while there is
-- one (E8, F15): a message of this device as the main device would come after it stopped being it.
getNoticesInFlight :: DB.Connection -> User -> IO [Int64]
getNoticesInFlight db User {userId} =
  map fromOnly <$> DB.query db "SELECT DISTINCT n.device_id FROM device_notices n JOIN devices d ON d.device_id = n.device_id WHERE n.user_id = ? AND n.sent = 0 AND d.device_status = ? ORDER BY n.device_id" (userId, DSActive)

-- | The version of the choice of the main device that this device has (see d20270108_device_main_version): its
-- number and the uid of the main device ("": not known, or this device as the main device before any choice).
getMainVersion :: DB.Connection -> User -> IO (Int64, Text)
getMainVersion db User {userId} =
  maybe (0, "") mainVersion <$> maybeFirstRow id (DB.query db "SELECT main_seq, main_uid FROM device_profiles WHERE user_id = ?" (Only userId))
  where
    mainVersion :: (Maybe Int64, Maybe Text) -> (Int64, Text)
    mainVersion (mainSeq, mainUid) = (fromMaybe 0 mainSeq, fromMaybe "" mainUid)

-- | After setMainDevice (the record of the profile exists).
setMainVersion :: DB.Connection -> User -> Int64 -> Text -> IO ()
setMainVersion db User {userId} mainSeq mainUid =
  DB.execute db "UPDATE device_profiles SET main_seq = ?, main_uid = ? WHERE user_id = ?" (mainSeq, mainUid, userId)

-- | What this device waits for after it lost a message of its main device (see d20270109_device_list_wait): 0
-- nothing, 1 the list of the devices, 2 the devices of the list.
getListWait :: DB.Connection -> User -> IO Int
getListWait db User {userId} =
  maybe 0 (fromMaybe 0 . fromOnly) <$> maybeFirstRow id (DB.query db "SELECT list_wait FROM device_profiles WHERE user_id = ?" (Only userId))

-- | With 2, the uids of the list that came (they replace those of an earlier list); with 0 and 1 there are none.
setListWait :: DB.Connection -> User -> Int -> [Text] -> IO ()
setListWait db User {userId} wait uids = do
  DB.execute db "UPDATE device_profiles SET list_wait = ? WHERE user_id = ?" (wait, userId)
  DB.execute db "DELETE FROM device_list_uids WHERE user_id = ?" (Only userId)
  forM_ uids $ \deviceUid ->
    DB.execute db "INSERT INTO device_list_uids (user_id, device_uid) VALUES (?,?) ON CONFLICT (user_id, device_uid) DO NOTHING" (userId, deviceUid)

getListWaitUids :: DB.Connection -> User -> IO [Text]
getListWaitUids db User {userId} =
  map fromOnly <$> DB.query db "SELECT device_uid FROM device_list_uids WHERE user_id = ? ORDER BY device_uid" (Only userId)

-- | What is to be given to the other devices (E9d4, d20270113_device_mirror_pending): the message that the user sent
-- to the contact (contact_id), the message that the user sent to the group or that a member sent (group_id, and the
-- member's group_member_id), by its shared message id; or the description of the file (file_id) that this device has
-- whole.
data MirrorKey = MKContact Int64 | MKGroup Int64 (Maybe Int64) | MKFile Int64
  deriving (Eq, Show)

createMirrorPending :: DB.Connection -> User -> MirrorKey -> Maybe SharedMsgId -> UTCTime -> IO Int64
createMirrorPending db User {userId} key sharedMsgId_ ts = do
  let (contactId_, groupId_, groupMemberId_, fileId_) = case key of
        MKContact ctId -> (Just ctId, Nothing, Nothing, Nothing)
        MKGroup gId gmId_ -> (Nothing, Just gId, gmId_, Nothing)
        MKFile fId -> (Nothing, Nothing, Nothing, Just fId)
  DB.execute db "INSERT INTO device_mirror_pending (user_id, contact_id, group_id, group_member_id, file_id, shared_msg_id, created_at) VALUES (?,?,?,?,?,?,?)" ((userId, contactId_, groupId_, groupMemberId_) :. (fileId_, sharedMsgId_, ts))
  insertedRowId db

-- | The rows of the profile written before this time, in the order they were written.
getMirrorsPending :: DB.Connection -> User -> UTCTime -> IO [(Int64, MirrorKey, Maybe SharedMsgId)]
getMirrorsPending db User {userId} ts =
  concatMap toMirror <$> DB.query db "SELECT mirror_pending_id, contact_id, group_id, group_member_id, file_id, shared_msg_id FROM device_mirror_pending WHERE user_id = ? AND created_at < ? ORDER BY mirror_pending_id" (userId, ts)
  where
    toMirror :: (Int64, Maybe Int64, Maybe Int64, Maybe Int64, Maybe Int64, Maybe SharedMsgId) -> [(Int64, MirrorKey, Maybe SharedMsgId)]
    toMirror (mId, contactId_, groupId_, groupMemberId_, fileId_, sharedMsgId_) = case (contactId_, groupId_, fileId_) of
      (Just ctId, _, _) -> [(mId, MKContact ctId, sharedMsgId_)]
      (_, Just gId, _) -> [(mId, MKGroup gId groupMemberId_, sharedMsgId_)]
      (_, _, Just fId) -> [(mId, MKFile fId, sharedMsgId_)]
      _ -> []

deleteMirrorPending :: DB.Connection -> Int64 -> IO ()
deleteMirrorPending db mId = DB.execute db "DELETE FROM device_mirror_pending WHERE mirror_pending_id = ?" (Only mId)

-- | E9d5: the record of the copies of a message that the user sent (to the contact: Left contact_id, to the group:
-- Right group_id) is there: a chat that was stopped did not give the item to all devices, or a thread gives it now.
sentMirrorPending :: DB.Connection -> User -> Either Int64 Int64 -> SharedMsgId -> IO Bool
sentMirrorPending db User {userId} chat smId = not . null <$> case chat of
  Left ctId -> pendingRows "contact_id = ?" ctId
  Right gId -> pendingRows "group_id = ? AND group_member_id IS NULL" gId
  where
    pendingRows :: Query -> Int64 -> IO [Only Int]
    pendingRows cond cId = DB.query db ("SELECT 1 FROM device_mirror_pending WHERE user_id = ? AND " <> cond <> " AND shared_msg_id = ? LIMIT 1") (userId, cId, smId)

-- | E9d5 (d20270116_e9d5_device_snd_file_mirrors): the description of the file (file_id) that the user sent, for the
-- device, until its copy for the device is kept.
createSndFileMirror :: DB.Connection -> User -> Int64 -> Int64 -> Text -> UTCTime -> IO Int64
createSndFileMirror db User {userId} fId dId dText ts = do
  DB.execute db "INSERT INTO device_snd_file_mirrors (user_id, file_id, device_id, file_descr_text, created_at) VALUES (?,?,?,?,?)" (userId, fId, dId, dText, ts)
  insertedRowId db

-- | The rows of the profile written before this time, in the order they were written: (row, file, device, description).
getSndFileMirrors :: DB.Connection -> User -> UTCTime -> IO [(Int64, Int64, Int64, Text)]
getSndFileMirrors db User {userId} ts =
  DB.query db "SELECT snd_file_mirror_id, file_id, device_id, file_descr_text FROM device_snd_file_mirrors WHERE user_id = ? AND created_at < ? ORDER BY snd_file_mirror_id" (userId, ts)

deleteSndFileMirror :: DB.Connection -> Int64 -> IO ()
deleteSndFileMirror db mId = DB.execute db "DELETE FROM device_snd_file_mirrors WHERE snd_file_mirror_id = ?" (Only mId)

-- The main device as the archive of the files of the profile (E9h7, H4).

-- | The size up to which this device downloads the files of the messages without asking when it is the main device
-- of the profile (device_archive); Nothing: the default.
getDeviceArchiveLimit :: DB.Connection -> User -> IO (Maybe Integer)
getDeviceArchiveLimit db User {userId} =
  maybeFirstRow (\(Only l) -> toInteger (l :: Int64)) $ DB.query db "SELECT archive_limit FROM device_archive WHERE user_id = ?" (Only userId)

setDeviceArchiveLimit :: DB.Connection -> User -> Integer -> IO ()
setDeviceArchiveLimit db User {userId} limit =
  DB.execute db "INSERT INTO device_archive (user_id, archive_limit) VALUES (?,?) ON CONFLICT (user_id) DO UPDATE SET archive_limit = EXCLUDED.archive_limit" (userId, fromInteger limit :: Int64)

-- | The files that this device did not fetch: the received files of the messages here (and the files that the user
-- sent from another device, device_files) that are neither here nor on their way (offered, failed, cancelled); and,
-- of the files that this device asked the other devices for, those that no device had (device_file_reqs
-- 'unavailable': on the main device, the files that expired before any device fetched them).
getArchiveCounts :: DB.Connection -> User -> IO (Int, Int)
getArchiveCounts db User {userId} = do
  notFetched <-
    maybeFirstRow fromOnly $
      DB.query
        db
        "SELECT COUNT(1) FROM files WHERE user_id = ? AND ci_file_status LIKE 'rcv%' AND ci_file_status NOT LIKE 'rcv_complete%' AND ci_file_status NOT LIKE 'rcv_accepted%' AND ci_file_status NOT LIKE 'rcv_transfer%' AND ci_file_status NOT LIKE 'rcv_warning%' AND (chat_item_id IS NOT NULL OR file_id IN (SELECT file_id FROM device_files WHERE user_id = ?))"
        (userId, userId)
  expired <- maybeFirstRow fromOnly $ DB.query db "SELECT COUNT(1) FROM device_file_reqs WHERE user_id = ? AND state = 'unavailable'" (Only userId)
  pure (fromMaybe 0 notFetched, fromMaybe 0 expired)
