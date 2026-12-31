{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Pairing with the other devices of the user (floating endpoints).
--
-- One device makes a one-time invitation and shows it; the other device uses it. The link has no name of a device.
-- When the devices are connected, each shows a code. The user compares the codes and confirms on both devices.
-- Only then the device takes part in the leases of the connections: a device that got the link in another way
-- shows a different code and is not confirmed.
module Simplex.Chat.Devices
  ( addDevice,
    connectDevice,
    verifyDevice,
    listDevices,
    removeDevice,
    checkRemovedProfile,
    checkDevicesSupported,
    requestContactConnection,
    setProfileDeviceMode,
    takeContactForSend,
    takeContactForMessage,
    queueContactSends,
    PendingSend (..),
    pendingSendMode,
    sendPendingWhenHeld,
    fileDescrNotHeld,
    relayFileDescr,
    setDeviceFileDescr,
    setDeviceCommand,
    setDeviceTakeWait,
    setDevicePendingShareDelay,
    setDeviceWindow,
    helloDevices,
    initListWait,
    contactLeaseChanged,
    contactSubscriptionEnded,
    connStillHeld,
    forgetUserDevices,
    leaveUserDevices,
    forgetDevice,
    mirrorSndItems,
    mirrorRcvItem,
    deviceItemExists,
    deviceRcvItemTs,
    deviceGroupItemExists,
    mirrorItemUpdate,
    mirrorItemsDelete,
    mirrorReaction,
    takeContactNow,
    heldContact,
    contactNotHeld,
    deviceLink,
    switchDeviceLinks,
    DeviceLinkAction (..),
    mirrorCallInvitation,
    mirrorCallOut,
    endLostCall,
    callChanged,
    keepCallConnection,
    takeGroupNow,
    takeGroupForSend,
    takeGroupForMessage,
    queueGroupSends,
    pendingGroupSendMode,
    sendPendingGroupWhenHeld,
    groupFileDescrsNotHeld,
    groupFwdsWait,
    relayGroupFileDescr,
    relayGroupFileDescrFwd,
    relayGroupChannelFileDescr,
    setDeviceGroupFileDescr,
    setDeviceGroupFileDescrFwd,
    memberLeaseChanged,
    syncDeviceGroupMember,
    syncDeviceGroupEvent,
    checkUserDevice,
    prepareDeviceAction,
    sendDeviceAction,
    applyDeviceActionsAsync,
    deviceChats,
    requestDeviceHistory,
    syncDeviceHistory,
    setDeviceHistoryOff,
    setDeviceHistorySync,
    setDeviceHistorySyncPage,
    setDeviceHistoryWait,
    encodeDeviceMsg,
    decodeDeviceMsg,
    setProfileMainDevice,
    giveChatsToMain,
    giveAllChatsToMain,
    deviceIdleWorker,
    mirrorGroupEventItem,
    syncDeviceGroupResponse,
    mirrorGroupSndItems,
    mirrorGroupRcvItem,
    mirrorNotes,
    mirrorReceipts,
    mirrorGroupItemUpdate,
    mirrorGroupItemDeleted,
    mirrorGroupReaction,
    mirrorGroupReceipts,
    syncDeviceTags,
    mirrorContactRead,
    mirrorGroupRead,
    mirrorRcvFile,
    mirrorRcvFileDescr,
    markMirrors,
    markFileMirror,
    unmarkMirrors,
    mirrorSndFile,
    mirrorGroupSndFile,
    deviceFileDescrCount,
    itemUpdate,
    deviceBundleSndEvent,
    deviceBundleRcvEvent,
    setDeviceBundleWait,
    setDeviceBundleUploadWait,
    setDeviceBundleLimit,
    setDeviceCopyBundleAfter,
    setDeviceOutboxCap,
    setDeviceCapsOff,
    setDeviceResetHold,
    setDeviceStaleAck,
    setDeviceDropResetOk,
    setDeviceMsgWatch,
    getDeviceMsgWatch,
    setDeviceAging,
    setDeviceAskFails,
    setDeviceFenceShut,
    setDeviceLoseAsk,
    setDeviceListResendHeld,
    setDeviceListResendHeldAfterMe,
    deviceUsersFailForTest,
    setDeviceUsersFail,
    syncDeviceContact,
    processDeviceMessage,
    requestDeviceFile,
    receiveHistoryFileOr,
    deviceFileRcvEvent,
    deviceFileUploadSndEvent,
    setDeviceFileReqWait,
    setDeviceFileUploadLimit,
    setDeviceFileReqOff,
    deviceArchive,
    archiveRcvFile,
    fileGoneFromRouter,
    unsentFileSndEvent,
    withUnsentUploadsCancelled,
  )
where

import Control.Concurrent (ThreadId, myThreadId, threadDelay)
import Control.Concurrent.STM (TMVar, TVar, modifyTVar', newTMVarIO, newTVarIO, putTMVar, readTVarIO, stateTVar, atomically, takeTMVar, writeTVar)
import Control.Logger.Simple (logWarn)
import Data.Text.Encoding (encodeUtf8)
import Control.Monad
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks, runReaderT)
import Data.Functor (($>))
import Data.Functor ((<&>))
import Data.Either (isLeft, isRight, lefts, rights)
import qualified Data.List.NonEmpty as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List (find, partition, sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Maybe (catMaybes, mapMaybe)
import Text.Read (readMaybe)
import Control.Concurrent.Async (Async, asyncThreadId)
import Simplex.Chat.Library.Internal (ciContentHasLink)
import Simplex.Chat.Library.Internal (callStatusItemContent)
import Simplex.Chat.Store.Messages (createNewChatItemNoMsg, getLocalChatItem)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as V4
import Simplex.Chat.Badges (BadgeProof)
import Simplex.Chat.Call
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Version (pattern Compatible, compatibleVersion)
import Simplex.Chat.Types.Preferences
import System.IO.Unsafe (unsafePerformIO)
import System.Random (randomRIO)
import UnliftIO.Concurrent (forkIO)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as JM
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Simplex.Messaging.Compression (compress1, limitDecompress1)
import Simplex.Messaging.Encoding (smpDecode, smpEncode)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Simplex.Messaging.Crypto as C
import qualified Data.ByteString.Base64 as B64
import Simplex.Chat.Controller
import Simplex.Chat.Devices.Groups
import Simplex.Chat.Devices.Store
import Simplex.Chat.Devices.Types
import Simplex.Chat.Files (uniqueCombine)
import Simplex.Chat.Library.Internal (agentXFTPDeleteRcvFile, roundedFDCount, createInternalChatItem_, NewSndChatItemData (..), deleteGroupCIs, markGroupCIsDeleted, deleteAgentConnectionAsync, deleteAgentConnectionAsync', dummyFileDescr, getRcvFilePath, receiveFileEvt', parseFileDescription, setFileToEncrypt, splitFileDescr, createChatItem, updateDirectChatItemView, startProximateTimedItemThread, deleteDirectCIs, markDirectCIsDeleted, msgContentTexts, saveSndChatItems, sendDirectContactMessage, sendDirectContactMessages, badgeDescrPartSize, withContactLock)
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent
import Simplex.Chat.Protocol (ChatMsgEvent (..), GrpMemDel (..), ConnectionEntity (..), MsgContent (..), MsgPriority (..), MsgReaction, mcSimple, msgContentText)
import Simplex.Chat.Store.Connections (getConnectionEntity)
import Simplex.Chat.Store.Direct (getContact, getUserContacts)
import Simplex.Chat.Store.Groups (getGroupMember, getGroupMemberByMemberId)
import Simplex.Chat.Store.Groups (getGroupMembers, getGroupRelayMembers)
import Simplex.Chat.Library.Internal (readyMemberConn, sendDirectMemberMessage, withGroupLock)
import Simplex.Chat.Library.Internal (receiveViaCompleteFD)
import Simplex.Chat.Store.Shared (StoreError (SEGroupMemberNotFoundByMemberId), getGroupInfo, getProfileById, getUserChatTags)
import Control.Monad.Except (ExceptT (..), catchError, throwError)
import qualified UnliftIO.Exception as UE
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Chat.Store.Messages (setDirectChatItemsDeleteAt, setGroupChatItemsDeleteAt, updateDirectChatItemsReadList, updateGroupChatItemsReadList, getChatItemByFileId, getDirectCIReactions, getDirectChat, getDirectChatItem, getDirectChatItemBySharedMsgId, updateDirectChatItem', updateDirectChatItemStatus)
import Simplex.Chat.Store.Messages (createSndMsgDelivery)
import Simplex.Chat.Store.NoteFolders (createNoteFolder, getNoteFolder, getUserNoteFolderId)
import Simplex.Chat.Store.Messages (getGroupCIReactions, getGroupMemberCIBySharedMsgId, updateGroupChatItem, getLocalChat, getGroupChatItem, getGroupChatItemBySharedMsgId, updateGroupChatItemStatus)
import Simplex.Chat.Store.Files (getGroupFileIdBySharedMsgId)
import Simplex.Chat.Store.Files (createRcvStandaloneFileTransfer, createSndFileTransferXFTP, getFileTransferMeta, setSndFTPrivateSndDescr, createRcvGroupFileTransfer, updateCIFileStatus, updateRcvFileAgentId, updateRcvFileStatus, appendRcvFD, createRcvFileTransfer, getRcvFileDescrByRcvFileId, getRcvFileTransfer, getFileBadgeProofs, getFileIdBySharedMsgId)
import Simplex.Chat.Store.Profiles (createCall, deleteCalls, getUser, getUsers, updateUserProfile)
import Simplex.Chat.Types
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import Simplex.FileTransfer.Description (FileDigest)
import qualified Simplex.FileTransfer.Description as FD
import Simplex.FileTransfer.Types (RcvFileId)
import Simplex.Messaging.Crypto.File (CryptoFile (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Crypto.Ratchet (pattern PQEncOff)
import UnliftIO.Directory (getTemporaryDirectory, removeFile)
import Simplex.Messaging.Agent
import Simplex.Messaging.Agent.Env.SQLite (AgentConfig (leaseFence))
import Simplex.Messaging.Agent.Lease.Clock (FenceConfig (..), fenceClockTolerance, fenceElapsed, fenceSendDeadline, getFenceTime)
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Client (NetworkRequestMode (..))
import Simplex.Messaging.Crypto.Ratchet (pattern IKPQOn, pattern PQSupportOn)
#if defined(dbPostgres)
import Simplex.Messaging.Agent.Client (AgentClient)
import Simplex.Messaging.Crypto.Ratchet (PQEncryption, pattern PQEncOn)
#else
import Simplex.Messaging.Agent.Client (AgentClient (agentEnv), setUserDevicesListWait, userDevicesFenceOpen)
import Simplex.Messaging.Agent.Lease.Protocol (DeviceMsg (DMLease), LeaseMsg (LMRemoved))
import Simplex.Messaging.Agent.Store.SQLite.Common (DBStore (..))
import Simplex.Messaging.Crypto.Ratchet (pattern PQEncOn)
#endif
import Simplex.Messaging.Protocol (MsgFlags (..), unsafeMsgId)
import qualified Simplex.Messaging.Protocol as SMP
import Simplex.Messaging.Encoding.String (strDecode, strEncode)
import Simplex.Messaging.Util (tryAllErrors, allFinally, safeDecodeUtf8, catchAllErrors, ifM, tshow, unlessM, whenM)
import Control.Applicative ((<|>))
import Simplex.Chat.Library.Internal (cryptoFileDigest, toFSFilePath)
import Simplex.Chat.Store.Messages (lookupChatItemByFileId)
import qualified Simplex.FileTransfer.Transport as XFTP

#if defined(dbPostgres)
-- The agent has no device connections with a PostgreSQL database: the commands fail in checkDevicesSupported before these.
prepareDeviceConnection :: AgentClient -> ConnId -> AE ()
prepareDeviceConnection _ _ = pure ()

setDeviceConnection :: AgentClient -> ConnId -> AE ()
setDeviceConnection _ _ = pure ()

sendDeviceMessage :: AgentClient -> ConnId -> MsgFlags -> MsgBody -> AE (AgentMsgId, PQEncryption)
sendDeviceMessage c connId = sendMessage c connId PQEncOn

requestConnection :: AgentClient -> UserId -> ConnId -> AE ()
requestConnection _ _ _ = pure ()

takeConnectionForced :: AgentClient -> UserId -> ConnId -> AE Bool
takeConnectionForced _ _ _ = pure False

forgetDeviceConnection :: AgentClient -> ConnId -> AE ()
forgetDeviceConnection _ _ = pure ()

abandonConnections :: AgentClient -> UserId -> [ConnId] -> AE [ConnId]
abandonConnections _ _ _ = pure []

setLeaseUserLeft :: AgentClient -> UserId -> Bool -> AE ()
setLeaseUserLeft _ _ _ = pure ()

getConnsGrantedTo :: AgentClient -> ConnId -> AE [ConnId]
getConnsGrantedTo _ _ = pure []

sendDeviceRemoved :: AgentClient -> ConnId -> AE ()
sendDeviceRemoved _ _ = pure ()

connectionLeases :: AgentClient -> UserId -> AE [(ConnId, Bool)]
connectionLeases _ _ = pure []

getSentMsgIdsAfter :: AgentClient -> ConnId -> AgentMsgId -> AE [AgentMsgId]
getSentMsgIdsAfter _ _ _ = pure []

watchSentMsgs :: AgentClient -> ConnId -> Bool -> AE ()
watchSentMsgs _ _ _ = pure ()
#endif

-- | Asks the other devices of the user for the connection of the contact. The device that has it gives it
-- when it can; this device learns it with the event.
requestContactConnection :: User -> Contact -> CM ()
requestContactConnection user Contact {activeConn} = do
  checkDevicesSupported
  case activeConn of
    -- the devices of this profile only are asked
    Just Connection {agentConnId = acId'@(AgentConnId acId)} -> do
      -- the user starts to write (the apps ask then, R-TYPE): the idle time starts again also when this device has it
      connsUsed [acId']
      requestConn user acId
    Nothing -> throwCmdError "the contact has no connection"

-- | Asks the other devices of the user for the connection (requestConnection of the agent).
-- Not on a device that was added to the profile and does not take part yet (E9m, A4; see checkJoinGate): the
-- request is kept, and made when the device takes part.
requestConn :: User -> ConnId -> CM ()
requestConn user@User {userId} acId =
  ifM (joinGateClosed user) hold (withAgent $ \a -> requestConnection a (aUserId user) acId)
  where
    hold = do
      ck <- clientKey
      liftIO $ atomically $ modifyTVar' deviceGateWanted $ M.insertWith S.union (ck, userId) (S.singleton acId)
      -- the device can take part by now
      unlessM (joinGateClosed user) $ requestHeld user

-- The connections that this device wanted while it did not take part yet (see requestConn), by the client and the
-- profile.
deviceGateWanted :: TVar (M.Map (String, Int64) (S.Set ConnId))
deviceGateWanted = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceGateWanted #-}

requestHeld :: User -> CM ()
requestHeld user@User {userId} = do
  ck <- clientKey
  wanted <- liftIO $ atomically $ stateTVar deviceGateWanted $ \m -> (maybe [] S.toList $ M.lookup (ck, userId) m, M.delete (ck, userId) m)
  forM_ wanted $ \acId -> withAgent (\a -> requestConnection a (aUserId user) acId) `catchAllErrors` \_ -> pure ()

joinGateClosed :: User -> CM Bool
joinGateClosed user = (/= 0) <$> withStore' (`getJoinGate` user)

-- | A message of this device to another device that changes who is in the profile or which device is its main
-- device ("ask", "removed", DCMMain), or the notice of the agent to a device that is removed (no message), sent
-- without a number (E9m, F5; see d20270103_device_notices). The numbered messages wait on this device for the
-- acknowledgements of a device that is offline (sendDeviceChatMsg), and such a message would not reach its router:
-- it would never age (see waitNoticeAged), and a device that is lost could be neither waited out nor removed.
-- All these messages go this way, so they come to a device in the order they were sent: the agent delivers the
-- messages of a connection in order. They can come before or after numbered messages that were sent around them.
-- The notice is kept until the router accepted it: one that the agent could not deliver is given again
-- (resendNotices), and does not count as accepted.
-- The order holds also after a failure (E8, F15): a notice is given to the agent only after every notice for the
-- device before it (handNotices), so a notice that the agent did not take holds back the notices after it, and
-- this one fails with it. Otherwise the "ask" of a new main device could come before its "me", and the device
-- would drop it.
sendNotice :: User -> Int64 -> ConnId -> Text -> Maybe Int64 -> Maybe DeviceChatMsg -> CM ()
sendNotice user dId acId kind refId msg_ = do
  let body_ = encodeDeviceMsg <$> msg_
  withStore' $ \db -> do
    -- only the last choice of the main device is given again after a failure
    when (kind == "main") $ deleteNotices db dId kind refId
    void $ createNotice db user dId kind refId body_
  handNotices dId acId

-- Gives the agent the notices for the device that it does not have, in their order, until one fails (the error of
-- that one): none is given before one that was made before it.
handNotices :: Int64 -> ConnId -> CM ()
handNotices dId acId =
  withNoticeLock acId $ withStore' (`getNoticesToSend` dId) >>= mapM_ (uncurry $ handNotice acId)

-- With the lock: the SENT event of the agent for the message is processed when the message is recorded.
handNotice :: ConnId -> Int64 -> Maybe B.ByteString -> CM ()
handNotice acId noticeId body_ = do
  mId <- maybe (sendRemovedNotice acId) (\b -> withAgent $ \a -> fst <$> sendDeviceMessage a acId MsgFlags {notification = False} b) body_
  withStore' $ \db -> setNoticeMsg db noticeId mId

-- The notice of the agent to a device that is removed (sendDeviceRemoved of the agent, which does not return the
-- message): the same message, sent here to have it.
sendRemovedNotice :: ConnId -> CM AgentMsgId
#if defined(dbPostgres)
sendRemovedNotice _ = pure 0
#else
sendRemovedNotice acId = withAgent $ \a -> fst <$> sendMessage a acId PQEncOn MsgFlags {notification = False} (smpEncode $ DMLease LMRemoved)
#endif

-- | Gives the agent the notices for the device that it does not have: after a failure, and those of a chat that
-- was stopped before it gave them. In their order, until one fails (see handNotices).
resendNotices :: Int64 -> ConnId -> CM ()
resendNotices dId acId = handNotices dId acId `catchAllErrors` \_ -> pure ()

-- | While a notice waits for its router (waitNoticeAged, every 30 seconds): gives the agent what it does not have.
-- When the agent has nothing to send to the device and a notice is neither accepted nor failed, its event was lost
-- (the chat was stopped between the delivery and the event): what happened to it is not known, so it does not count
-- as accepted and is sent again. The device can get such a message twice.
retryNotices :: Int64 -> ConnId -> CM ()
retryNotices dId acId = do
  let idle = not <$> withAgent (`connectionHasWork` acId)
  whenM idle $ do
    -- an event that is on its way is processed first
    liftIO $ threadDelay 5000000
    whenM idle $ withNoticeLock acId $ withStore' (`noticesUnhand` dId)
  resendNotices dId acId

-- A lock for the notices of each connection to a device, held for a moment only (not the lock of the outbox, which
-- a thread that gives many messages holds for long: the events of the agent are processed with this one).
deviceNoticeLocks :: TVar (M.Map ConnId (TMVar ()))
deviceNoticeLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceNoticeLocks #-}

withNoticeLock :: ConnId -> CM a -> CM a
withNoticeLock acId a = do
  lock <- liftIO $ do
    new <- newTMVarIO ()
    atomically $ stateTVar deviceNoticeLocks $ \m -> case M.lookup acId m of
      Just l -> (l, m)
      Nothing -> (new, M.insert acId new m)
  withDeviceLock lock a

checkDevicesSupported :: CM ()
checkDevicesSupported = unless devicesSupported $ throwCmdError "devices are not supported with this database"

-- | Makes the one-time invitation for another device of the user.
addDevice :: NetworkRequestMode -> User -> CM ChatResponse
addDevice nm user = do
  checkDevicesSupported
  unlessM (withStore' (`getDeviceMode` user)) $ throwCmdError "other devices are not allowed for this profile, to allow: /device mode on"
  -- only on the main device, one device at a time (see checkMembershipChange): the add is recorded before the
  -- invitation is made, so that of two commands at the same time one makes an invitation
  checkMembershipChange user "pair new devices on the main device of the profile"
  unlessM (withStore' $ \db -> reservePendingChange db user "add" 0) $ throwCmdError "another device is being added to the profile or removed from it: wait until it is done"
  (`catchAllErrors` \e -> withStore' (\db -> clearPendingChange db user) >> throwError e) $ do
    subMode <- chatReadVar subscriptionMode
    (acId, CCLink cReq _) <- withAgent $ \a -> createConnection a nm (aUserId user) True False SCMInvitation Nothing Nothing IKPQOn True subMode
    -- the agent must know that this is a device connection before a message can come
    withAgent (`prepareDeviceConnection` acId)
    device <- withStore' $ \db -> do
      d@Device {deviceId = dId} <- createDevice db user (AgentConnId acId) DSInvited
      setPendingChangeDevice db user dId
      pure d
    pure $ CRDeviceInvitation user device cReq

-- | Connects to another device of the user via its invitation.
connectDevice :: NetworkRequestMode -> User -> ConnReqInvitation -> CM ChatResponse
connectDevice nm user cReq = do
  checkDevicesSupported
  subMode <- chatReadVar subscriptionMode
  (acId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOn
  withAgent (`prepareDeviceConnection` acId)
  device <- withStore' $ \db -> createDevice db user (AgentConnId acId) DSJoined
  info <- ownDeviceInfo user
  void $ withAgent $ \a -> joinConnection a nm (aUserId user) acId True cReq info PQSupportOn subMode
  pure $ CRDeviceConnecting user device

-- | The devices are of one profile: a command of another profile of this device cannot remove the device.
-- (The confirmation of the code is not checked so: the device that used the invitation confirms it from the profile
-- that was active, before it has the profile of the other device.)
data DeviceLinkAction = DLInfo | DLSwitch | DLAbort

-- | The connection between this device and another device of the user is a connection of the agent as any other,
-- with its own routers in each direction: the routers that it uses now; the change of the address (the queue and,
-- when the user has more than one router, the router) where this device receives from the other device; and the
-- end of a change that did not complete. Both devices have to be online for the change to complete.
deviceLink :: User -> Int64 -> DeviceLinkAction -> CM ChatResponse
deviceLink user dId action = do
  device@Device {agentConnId = AgentConnId acId} <- withStore $ \db -> getDevice db user dId
  stats <- withAgent $ \a -> case action of
    DLInfo -> getConnectionServers a acId
    DLSwitch -> switchConnectionAsync a "" acId
    DLAbort -> abortConnectionSwitch a acId
  pure $ CRDeviceLink user device stats

-- | The change of the address where this device receives from each active device of the profile. A connection that
-- is being changed already is left as it is.
switchDeviceLinks :: User -> CM ChatResponse
switchDeviceLinks user = do
  checkDevicesSupported
  ds <- withStore' (`getActiveUserDevices` user)
  rs <- forM ds $ \Device {agentConnId = AgentConnId acId} -> tryAllErrors $ do
    ConnectionStats {rcvQueuesInfo} <- withAgent (`getConnectionServers` acId)
    unless (any (\RcvQueueInfo {rcvSwitchStatus} -> isJust rcvSwitchStatus) rcvQueuesInfo) $
      void $ withAgent $ \a -> switchConnectionAsync a "" acId
  mapM_ throwError $ take 1 $ lefts rs
  listDevices user

checkUserDevice :: User -> Int64 -> CM ()
checkUserDevice User {userId} dId = do
  (User {userId = deviceUserId}, _) <- withStore $ \db -> getDeviceUser db dId
  unless (deviceUserId == userId) $ throwCmdError $ "no device " <> show dId <> " in this profile"

-- | Without the code it shows the code of the device. With the code that the other device shows, it confirms the device.
-- The device can belong to another profile than the active one: the device that used the invitation has
-- its own profile for it.
verifyDevice :: Int64 -> Maybe Text -> CM ChatResponse
verifyDevice dId code_ = do
  checkDevicesSupported
  (user, device@Device {agentConnId = AgentConnId acId, deviceStatus = status}) <- withStore $ \db -> getDeviceUser db dId
  when (status == DSInvited || status == DSJoined) $ throwCmdError "the device is not connected"
  code <- deviceCode acId
  case code_ of
    Just code' | sameVerificationCode code' code -> do
      void $ withStore' $ \db -> setDeviceLocalVerified db device True
      void $ withAgent $ \a -> sendDeviceMessage a acId MsgFlags {notification = False} $ LB.toStrict $ J.encode DCMVerified
      device' <- activateDevice user dId
      pure $ CRDeviceVerified user device' True code
    _ -> pure $ CRDeviceVerified user device False code

-- | Allows or forbids other devices for the profile. It only decides whether a device can be added:
-- the devices that the profile already has stay.
setProfileDeviceMode :: User -> Bool -> CM ChatResponse
setProfileDeviceMode user enabled = do
  checkDevicesSupported
  withStore' $ \db -> setDeviceMode db user enabled
  pure $ CRDeviceMode user enabled

-- | Before sending to the contact: when another device of the user has the conversation, asks for it
-- and waits until this device has it. The other device has to be online to give it.
takeContactForSend :: StoreCxt -> User -> ContactId -> CM Bool
takeContactForSend cxt user contactId = takeWaitSetting >>= takeContactWithin cxt user contactId

-- | As takeContactForSend, for the command that sends a message that can wait (see queueContactSends): it waits
-- a short time only (deviceSendWait of the configuration, 1.5 seconds), because the app blocks the compose field
-- while the command runs (E9o; Kacper, 2026-12-23: 15 seconds on a bad network). With the other device online the
-- conversation mostly comes in that time and the message is sent as before; when it does not, the message is kept,
-- and the request that was made stays with the other device: the message is sent when the conversation comes.
takeContactForMessage :: StoreCxt -> User -> ContactId -> CM Bool
takeContactForMessage cxt user contactId = deviceMessageWait >>= takeContactWithin cxt user contactId

-- The time that a send of a message that can wait waits for the conversation, in tenths of a second. Not longer
-- than deviceTakeWait: the tests that make that time short (or 0: every such send is kept) get it here too.
deviceMessageWait :: CM Int
deviceMessageWait = do
  sendWait <- asks $ deviceSendWait . config
  takeWait <- takeWaitSetting
  pure $ max 0 $ min sendWait takeWait

-- wait: tenths of a second
takeContactWithin :: StoreCxt -> User -> ContactId -> Int -> CM Bool
takeContactWithin cxt user contactId wait = do
  takeForgotten user []
  ct@Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
  case activeConn of
    Nothing -> pure True
    Just Connection {agentConnId} -> do
      -- the user uses the conversation on this device: it stays here for the idle time from now (R-IDLE)
      connsUsed [agentConnId]
      r <- ifM (held agentConnId) (pure True) $ do
        checkNotRemoved user
        requestContactConnection user ct
        waitHeld ct agentConnId wait
      when r $ waitForcedSync agentConnId
      pure r
  where
    held acId = withFastStore' (`getConnHeld` acId)
    waitHeld ct' acId n
      | n <= 0 = pure False
      | otherwise = do
          liftIO $ threadDelay 100000
          -- A holder that cannot grant the request yet (it has messages to deliver or to acknowledge, or its fence
          -- is closed) tries again itself for 10 seconds: the request is repeated once, after 11 seconds.
          -- Not more often: a request that comes late, after the conversation went back, takes it again.
          when (n < wait && (wait - n) `mod` 110 == 0) $ requestContactConnection user ct'
          ifM (held acId) (pure True) (waitHeld ct' acId (n - 1))

-- How long a send waits for the conversation, in tenths of a second: deviceTakeWait of the configuration of the
-- client (150), or what was set for the client while it runs (`/_device wait`, for the tests only): with 0 every
-- send on a device without the conversation goes to the pending messages.
-- (The settings of the devices are of a client, not of the process: the clients of the tests are in one process,
-- and a test that set a variable of the process changed the times of the tests beside it. See also deviceGaveWait,
-- deviceLeavePause and deviceWindow in ChatConfig.)
takeWaitSetting :: CM Int
takeWaitSetting = asks (deviceTakeWait . config) >>= bundleSetting deviceTakeWaitSet

-- What was set for the clients (clientKey) while they run, see bundleSetting.
deviceTakeWaitSet :: TVar (M.Map String Int)
deviceTakeWaitSet = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceTakeWaitSet #-}

-- | The device with this id got these connections from a device that left (DeviceGave). When it did not say that
-- it has one of them in time (DCMHolds takes it from the list), and this device still has it as being there, this
-- device takes it by force: the device refused the grant, or is lost, and no device has the conversation.
-- The takeover is safe whoever has the connection (E8, F7): it only costs the device that has it the conversation
-- for the time of the takeover.
-- The list is kept in the database (device_gave_waiting): when the chat was stopped in that time, the wait starts
-- again when it starts (recoverGave). In memory only, a conversation whose device refused the grant had no device
-- and nothing that took it after a restart (E8, F8).
gaveLater :: User -> Int64 -> [AgentConnId] -> CM ()
gaveLater user toId acIds = unless (null acIds) $ do
  withStore' $ \db -> addGaveWaiting db user toId acIds
  gaveTimer user toId acIds

gaveTimer :: User -> Int64 -> [AgentConnId] -> CM ()
gaveTimer user toId acIds = do
  thisRun <- fmap fst <$> chatReadVar agentAsync
  wait <- asks $ deviceGaveWait . config
  void . forkIO $ (`catchAllErrors` eToView) $ do
    liftIO $ threadDelay $ wait * 1000000
    -- a chat that was stopped leaves the list as it is
    running <- (== thisRun) . fmap fst <$> chatReadVar agentAsync
    when running $ do
      notThere <- withStore' $ \db -> takeGaveWaiting db toId acIds >>= filterConnsHeldBy db toId
      unless (null notThere) $ takeForgotten user notThere

-- | When the chat starts: the wait for the devices that got connections of a device that left starts again.
recoverGave :: User -> CM ()
recoverGave user = do
  waiting <- withStore' (`getGaveWaiting` user)
  forM_ (M.toList $ M.fromListWith (<>) [(toId, [acId]) | (toId, acId) <- waiting]) $ \(toId, acIds) -> gaveTimer user toId acIds

-- For the tests, and `/_device wait`: Nothing is the value of the configuration of the client.
setDeviceTakeWait :: ChatController -> Maybe Int -> IO ()
setDeviceTakeWait = setBundleSetting deviceTakeWaitSet

-- | The other device did not give the conversation in time (it is offline, or busy): text messages are kept and
-- shown, and they are sent when this device gets the conversation. Other messages are refused.
-- The request stays in the queue of the other device; it is repeated a few times, less and less often,
-- because a device that is offline for long must not get its queue filled with requests.
queueContactSends :: StoreCxt -> User -> ContactId -> Maybe [ComposedMessage] -> CM ChatResponse
queueContactSends cxt user contactId = \case
  Nothing -> throwCmdError "another device of yours has this conversation and did not give it yet: it has to be online. A live message or a message with its own timer cannot wait for it"
  Just cms -> do
    ct <- withFastStore $ \db -> getContact db cxt user contactId
    cis <- forM cms $ \cm@ComposedMessage {msgContent = mc} -> do
      -- the item shows the content until the message is sent; its file and the message it answers come with the sent item
      aci@(AChatItem _ _ _ ci) <- createChatItem user (CDDirectSnd ct) False (CISndMsgContent mc) Nothing Nothing Nothing
      uid <- liftIO $ UUID.toText <$> V4.nextRandom
      let composed = safeDecodeUtf8 $ LB.toStrict $ J.encode cm
      recordPending user (Left contactId) uid composed (msgContentText mc) False False $ \db -> createPendingSend db user contactId (chatItemId' ci) (msgContentText mc) composed uid
      pure aci
    void . forkIO $ repeatRequest ct [30, 60, 120, 300, 600, 900, 900, 900, 1800, 1800, 3600, 3600]
    pure $ CRNewChatItems user cis
  where
    repeatRequest :: Contact -> [Int] -> CM ()
    repeatRequest _ [] = pure ()
    repeatRequest ct@Contact {activeConn} (d : ds) = do
      liftIO $ threadDelay $ d * 1000000
      pending <- withStore' $ \db -> getPendingSends db user contactId
      held <- maybe (pure True) (\Connection {agentConnId} -> withStore' (`getConnHeld` agentConnId)) activeConn
      unless (null pending) $
        if held
          then sendPendingMessages user ct
          else (requestContactConnection user ct `catchAllErrors` eToView) >> repeatRequest ct ds

-- The contact whose waiting messages are being sent now, and the thread that sends them: a command of the user
-- for the same contact at the same time is not taken for it.
-- (A set: the variable is of the process, the clients of a test are in one process and each has such a thread.)
devicePendingFlush :: TVar (S.Set (ContactId, ThreadId))
devicePendingFlush = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE devicePendingFlush #-}

-- | How the command that sends to the contact goes on, so that the messages stay in the order the user sent them:
-- PSFlush - it sends a waiting message, and fails when this device does not have the conversation;
-- PSWait - other messages of the contact wait, this one waits after them; PSSend - it sends.
data PendingSend = PSFlush | PSWait | PSSend
  deriving (Eq)

pendingSendMode :: User -> ContactId -> CM PendingSend
pendingSendMode user contactId = do
  tId <- liftIO myThreadId
  flushing <- S.member (contactId, tId) <$> liftIO (readTVarIO devicePendingFlush)
  if flushing
    then pure PSFlush
    else do
      waiting <- withStore' $ \db -> getPendingSends db user contactId
      pure $ if null waiting then PSSend else PSWait

-- | After a message was put after the waiting messages: they are sent now when this device has the conversation
-- (when it gets it later, they are sent then).
sendPendingWhenHeld :: StoreCxt -> User -> ContactId -> CM ()
sendPendingWhenHeld cxt user contactId = void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
  ct@Contact {activeConn} <- withStore $ \db -> getContact db cxt user contactId
  held <- maybe (pure False) (\Connection {agentConnId} -> withStore' (`getConnHeld` agentConnId)) activeConn
  when held $ sendPendingMessages user ct

-- | A part of the description of a file that the contact sent came to this device, and this device has the message
-- without its file: the message came to another device of the user, which has the file (it got the invitation), and
-- the conversation moved to this device before the description came (E9h5: in the test of the media the contact's
-- files stayed "accepted" on one holding device and had no row on the other). The part is given to the other
-- devices, and the device that has the file adds it (receiveRelayedFileDescr); when the description is whole there,
-- that device gives it to the others as for any file that it received (mirrorRcvFileDescr), and this device gets
-- the file of the message then. Also when the message is not here yet (it comes from the other device later). False
-- when this device has a file for the message, or the message is one that the user sent.
relayFileDescr :: User -> Contact -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM Bool
relayFileDescr user Contact {contactId, activeConn} msgId fdDescr fdExpires fdBadge = case activeConn of
  Just Connection {agentConnId = fdConnId} | devicesSupported ->
    withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId msgId) >>= \case
      Right (CChatItem SMDRcv ChatItem {meta = CIMeta {itemId}}) -> do
        (hasFile, deviceFile) <- withStore' $ \db -> (,) <$> itemHasFile db user itemId <*> getDeviceFile db user itemId
        relayTo fdConnId (not hasFile && isNothing deviceFile)
      Right _ -> pure False
      -- The message is not here yet: the conversation came here (the lease, between the agents) before the device
      -- messages of the device that had it, which give the message (E9h5, c34: m-27 stayed "accepted" on the
      -- device that had the file). The device that has the file takes the part; the others ignore it.
      Left _ -> relayTo fdConnId True
  _ -> pure False
  where
    relayTo fdConnId withoutFile = do
      devices <- withStore' (`getActiveUserDevices` user)
      if not withoutFile || null devices
        then pure False
        else do
          forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
            sendDeviceChatMsg acId (DCMFileDescr DeviceFileDescr {fdConnId, fdMsgId = msgId, fdDescr, fdExpires, fdBadge}) `catchAllErrors` eToView
          pure True

-- | A part of the description of a file of the contact that another device of the user relayed (relayFileDescr): added
-- to the file of the message here as when the contact sends it (deviceFileDescr), when this device has that file.
-- A device without the file of the message ignores it (it does not relay it again).
receiveRelayedFileDescr :: User -> DeviceFileDescr -> CM ()
receiveRelayedFileDescr user@User {userId} DeviceFileDescr {fdConnId, fdMsgId, fdDescr, fdExpires, fdBadge} = do
  cxt <- asks storeCxt
  withStore (\db -> getConnectionEntity db cxt user fdConnId) >>= \case
    RcvDirectMsgConnection _ (Just ct@Contact {contactId}) -> do
      hasFile <- withStore' $ \db -> either (const False) (const True) <$> runExceptT (getFileIdBySharedMsgId db userId contactId fdMsgId)
      when hasFile $
        liftIO (readTVarIO deviceFileDescr) >>= mapM_ (\process -> process user ct fdMsgId fdDescr fdExpires fdBadge)
    _ -> pure ()

-- | The agent refused the description of a file that this device sent to the contact: the upload ended after another
-- device of the user took the conversation (E9h5: in the test of the media, files that a device sent stayed
-- "accepted" on the contact for good, because their descriptions never came). The description waits: it is kept
-- with no delivery recorded (getWaitingFileDescrs), and this device asks for the conversation as for a message that
-- waits (requestWaiting: now, when a device shows that it is online, and after the chat starts); it is sent when
-- this device has the conversation (sendPendingMessages).
fileDescrNotHeld :: StoreCxt -> User -> Contact -> CM ()
fileDescrNotHeld cxt user Contact {contactId} = do
  contactNotHeld cxt user contactId
  logWarn "device: the description of a file waits for the conversation, which another device of the user has"
  requestWaiting user

-- | Sends the descriptions of the files that waited for the conversation (fileDescrNotHeld), as the end of the upload
-- sends them, and records the delivery of the last message of each (the file is complete when the contact got it).
-- Before the messages that waited: their files are of earlier messages. When the agent refuses again (another
-- device took the conversation again), the rest waits for the next time.
sendWaitingFileDescrs :: User -> Contact -> CM ()
sendWaitingFileDescrs user ct@Contact {contactId} = withContactLock "deviceFileDescrs" contactId $ do
  waiting <- withStore' $ \db -> getWaitingFileDescrs db user contactId
  unless (null waiting) $ do
    partSize <- asks $ xftpDescrPartSize . config
    forM_ waiting $ \(fId, connId, sharedMsgId, descrText, expires) -> do
      (_, descrBadge) <- withStore' (`getFileBadgeProofs` fId)
      let parts = splitFileDescr partSize (maybe partSize (const badgeDescrPartSize) descrBadge) descrText
      deliveryIds <- forM (L.toList parts) $ \fd@FileDescr {fileDescrComplete = complete} ->
        snd <$> sendDirectContactMessage user ct (XMsgFileDescr sharedMsgId fd expires (if complete then descrBadge else Nothing))
      forM_ (take 1 $ reverse deliveryIds) $ \deliveryId -> withStore' $ \db -> setWaitingFileDescrSent db fId connId deliveryId

-- | Sends the messages that waited for the conversation, in their order, and replaces the items that showed them.
-- A message whose item the user deleted is not sent.
sendPendingMessages :: User -> Contact -> CM ()
sendPendingMessages user@User {userId = pendingUserId} ct@Contact {contactId} = whenM activeProfile $ withPendingLock $ do
  -- the descriptions of the files that waited first (see fileDescrNotHeld)
  sendWaitingFileDescrs user ct `catchAllErrors` eToView
  pending <- withStore' $ \db -> getPendingSends db user contactId
  tId <- liftIO myThreadId
  -- the mark is removed also when the thread is killed
  ExceptT $ UE.bracket_
    (liftIO $ atomically $ modifyTVar' devicePendingFlush $ S.insert (contactId, tId))
    (liftIO $ atomically $ modifyTVar' devicePendingFlush $ S.delete (contactId, tId))
    (runExceptT $ unless (null pending) $ sendInOrder pending)
  where
    -- the agent records the messages that it takes for the contact while a message of the contact is being sent
    -- (E9d2, see recordTakenMessage)
    watchTaken watch = forM_ (contactConn ct) $ \conn -> withAgent $ \a -> watchSentMsgs a (aConnId conn) watch
    -- The messages are sent in their order: when one is not sent (this device gave the conversation again), it and
    -- the messages after it stay, and they are sent when this device has the conversation again.
    sendInOrder [] = watchTaken False `catchAllErrors` \_ -> pure ()
    sendInOrder ((pendingId, itemId, text, composed_) : rest) = do
      sent <- sendOne pendingId itemId text composed_ `catchAllErrors` \_ -> pure False
      if sent then sendInOrder rest else notSent pendingId `catchAllErrors` \_ -> pure ()
    -- The try ended, the chat runs, and the message was not sent. When the agent took nothing in the try (it refused
    -- the message), the message that the try made is forgotten now: a message without a record must mean that the
    -- chat stopped in the try. Otherwise another message to the contact that the agent takes later without a record
    -- (a reaction, a part of a file: the chat stops right after) would be taken for the waiting message, which
    -- would never be sent (E9d2). When the agent took a message, or cannot be asked, all stays for the next try.
    notSent pendingId =
      withStore' (`pendingUnrecordedMessage` pendingId) >>= mapM_ (\(cId, AgentConnId acId, _, afterId) -> do
        taken <- withAgent $ \a -> getSentMsgIdsAfter a acId afterId
        withStore' $ \db -> do
          unknown <- filterM (fmap not . agentMsgRecorded db cId) taken
          sentMsg <- pendingSentMessage db pendingId
          when (null unknown && isNothing sentMsg) $ setPendingNotTaken db pendingId)
    sendOne pendingId itemId text composed_ =
      withStore' (\db -> runExceptT $ getDirectChatItem db user contactId itemId) >>= \case
        Left _ -> True <$ pendingSent user False pendingId
        Right placeholder -> ifM (withStore' $ \db -> pendingWasSent db user contactId pendingId) (sentBefore pendingId placeholder) $
         -- E9d2, before the message is sent again. The item that waited is the item of the message already: the row
         -- of the waiting message is all that is left to remove (sentRecorded). And a message of the last try that
         -- the chat has no record of is looked for in the agent (recordTakenMessage): when the agent has it, it is
         -- recorded, and pendingSentMessage finds it. When the agent cannot be asked, the error ends this try:
         -- the message is not sent again without the answer.
         ifM (withStore' (`pendingItemSent` itemId)) (sentRecorded pendingId placeholder) $
         (withStore' (`pendingUnrecordedMessage` pendingId) >>= mapM_ recordTakenMessage) >>
         withStore' (`pendingSentMessage` pendingId) >>= \case
          Just (messageId, sharedMsgId_) -> sentNotRecorded pendingId itemId messageId sharedMsgId_
          Nothing -> do
           withStore' $ \db -> setPendingSending db user contactId pendingId
           -- from here the agent records what it takes; what it recorded for the try before was looked at above.
           -- An error ends the try: the message is not sent when the agent does not record it.
           watchTaken True
           case composed_ >>= J.decodeStrict' . encodeUtf8 of
            -- the whole message is sent as the command of the user sends it (the command takes the lock of the contact);
            -- the command does not make the message wait again while the waiting messages are sent (devicePendingFlush)
            Just cm -> liftIO (readTVarIO deviceCommand) >>= \case
              Nothing -> pure False
              Just runCommand ->
                runCommand (APISendMessages (SRDirect contactId) False Nothing False (cm L.:| [])) >>= \case
                  CRNewChatItems _ cis -> do
                    -- the item first: when the chat stops between the two, the next time finds the row without
                    -- its item and deletes it (the other way round the item stayed beside the message that was sent)
                    deletions <- deleteDirectCIs user ct [placeholder]
                    pendingSent user False pendingId
                    toView $ CEvtChatItemsDeleted user deletions True False
                    toView $ CEvtNewChatItems user cis
                    pure True
                  _ -> pure False
            Nothing -> withContactLock "devicePendingSends" contactId $ do
              let mc = MCText text
              msgs_ <- sendDirectContactMessages user ct $ L.singleton $ XMsgNew $ mcSimple mc
              let itemsData = map (fmap $ \msg -> NewSndChatItemData msg (CISndMsgContent mc) (msgContentTexts mc) M.empty Nothing Nothing Nothing MPNormal Nothing) msgs_
              cis <- rights <$> saveSndChatItems user (CDDirectSnd ct) False itemsData Nothing False
              -- when it was not sent (this device gave the conversation again), the message stays pending
              if null cis
                then pure False
                else do
                  deletions <- deleteDirectCIs user ct [placeholder]
                  pendingSent user False pendingId
                  toView $ CEvtChatItemsDeleted user deletions True False
                  toView $ CEvtNewChatItems user $ map (AChatItem SCTDirect SMDSnd (DirectChat ct)) cis
                  mirrorSndItems user ct cis
                  pure True
    -- The chat stopped after the message was sent and before the item that waited was deleted: it is not sent again
    -- (the schedules of the tests: a message came to the contact twice).
    sentBefore pendingId placeholder = do
      deletions <- deleteDirectCIs user ct [placeholder]
      pendingSent user False pendingId
      toView $ CEvtChatItemsDeleted user deletions True False
      pure True
    -- The chat stopped after the agent took the message and before its item was made: the item that waited becomes
    -- the item of the message, which is not sent again (pendingSentMessage).
    sentNotRecorded pendingId itemId messageId sharedMsgId_ = do
      ci <- withStore $ \db -> do
        liftIO $ setPendingItemMessage db itemId messageId sharedMsgId_
        updateDirectChatItemStatus db user ct itemId (CISSndSent SSPComplete)
      -- the other devices get the message before the row is removed: when the chat stops between the two, the next
      -- time gives the message again (sentRecorded; a device that has it does not record it twice)
      mirrorSndItems user ct [ci]
      pendingSent user False pendingId
      toView $ CEvtChatItemsStatusesUpdated user [AChatItem SCTDirect SMDSnd (DirectChat ct) ci]
      pure True
    -- The chat stopped in sentNotRecorded, after the item that waited became the item of the message and before the
    -- row of the waiting message was removed: the message is not sent again (E9d2: pendingSentMessage does not find
    -- a message that has an item, so it was).
    sentRecorded pendingId placeholder = do
      case placeholder of
        CChatItem SMDSnd ci -> mirrorSndItems user ct [ci]
        _ -> pure ()
      pendingSent user False pendingId
      pure True
    -- the command that sends works in the active profile: for another profile the messages wait until it is active
    activeProfile = maybe False (\User {userId} -> userId == pendingUserId) <$> chatReadVar currentUser

-- | E9d2. The last try to send a waiting message made a message that the chat has no record of with the agent
-- (pendingUnrecordedMessage): the chat stopped, or failed, after sendMessages returned and before the record was made
-- (deliverMessagesB: the two are in two databases). The agent says which messages of the client it took for the
-- connection since the try began (it records them from the moment the try begins, watchSentMsgs; only what the
-- agent of this device took, not the messages of other devices that come with the conversation); the newest one
-- that the chat has no record of is this message (the waiting messages of a contact are sent one at a time), and
-- its record is made now. The caller then finds the message as one that was sent (pendingSentMessage).
-- When the agent took nothing (it refused the message: another device had the conversation; or the chat stopped
-- before it gave the message), the message is sent again.
recordTakenMessage :: (Int64, AgentConnId, Int64, Int64) -> CM ()
recordTakenMessage (cId, AgentConnId acId, chatMsgId, afterId) = do
  taken <- withAgent $ \a -> getSentMsgIdsAfter a acId afterId
  recordUnrecorded cId chatMsgId $ reverse taken

-- The record of the message with the first of these numbers that the chat has no record of; in one transaction.
recordUnrecorded :: Int64 -> Int64 -> [Int64] -> CM ()
recordUnrecorded cId chatMsgId aMsgIds =
  withStore' $ \db -> do
    unknown <- filterM (fmap not . agentMsgRecorded db cId) aMsgIds
    recorded <- messageRecorded db chatMsgId
    case unknown of
      aId : _ | not recorded -> void $ createSndMsgDelivery db SndMsgDelivery {connId = cId, agentMsgId = aId} chatMsgId
      _ -> pure ()

-- | The other device did not give the connections of the group in time: as for a contact (queueContactSends),
-- the messages are kept and shown, and they are sent when this device has all the connections of the group.
-- A live message, a message with its own timer and a message to the support of a member do not wait.
queueGroupSends :: StoreCxt -> User -> GroupId -> ShowGroupAsSender -> Bool -> Maybe [ComposedMessage] -> CM ChatResponse
queueGroupSends cxt user groupId asGroup sign = \case
  Nothing -> throwCmdError "another device of yours has this group and did not give it yet: it has to be online. A live message, a message with its own timer or a message to the support of a member cannot wait for it"
  Just cms -> do
    gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    cis <- forM cms $ \cm@ComposedMessage {msgContent = mc} -> do
      aci@(AChatItem _ _ _ ci) <- createChatItem user (CDGroupSnd gInfo Nothing) asGroup (CISndMsgContent mc) Nothing Nothing Nothing
      uid <- liftIO $ UUID.toText <$> V4.nextRandom
      let composed = safeDecodeUtf8 $ LB.toStrict $ J.encode cm
      recordPending user (Right groupId) uid composed (msgContentText mc) asGroup sign $ \db -> createPendingGroupSend db user groupId (chatItemId' ci) (msgContentText mc) composed asGroup sign uid
      pure aci
    void . forkIO $ repeatRequest [30, 60, 120, 300, 600, 900, 900, 900, 1800, 1800, 3600, 3600]
    pure $ CRNewChatItems user cis
  where
    repeatRequest :: [Int] -> CM ()
    repeatRequest [] = pure ()
    repeatRequest (d : ds) = do
      liftIO $ threadDelay $ d * 1000000
      pending <- withStore' $ \db -> getPendingGroupSends db user groupId
      unless (null pending) $
        withStore' (`getGroupConnsNotHeld` groupId) >>= \case
          [] -> withStore (\db -> getGroupInfo db cxt user groupId) >>= sendPendingGroupMessages user
          conns -> requestGroupConnections user conns >> repeatRequest ds

-- The group whose waiting messages are being sent now, and the thread that sends them (see devicePendingFlush).
devicePendingGroupFlush :: TVar (S.Set (GroupId, ThreadId))
devicePendingGroupFlush = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE devicePendingGroupFlush #-}

-- | As pendingSendMode, for a group.
pendingGroupSendMode :: User -> GroupId -> CM PendingSend
pendingGroupSendMode user groupId = do
  tId <- liftIO myThreadId
  flushing <- S.member (groupId, tId) <$> liftIO (readTVarIO devicePendingGroupFlush)
  if flushing
    then pure PSFlush
    else do
      waiting <- withStore' $ \db -> getPendingGroupSends db user groupId
      pure $ if null waiting then PSSend else PSWait

-- | As sendPendingWhenHeld, for a group.
sendPendingGroupWhenHeld :: StoreCxt -> User -> GroupId -> CM ()
sendPendingGroupWhenHeld cxt user groupId = void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
  notHeld <- withStore' (`getGroupConnsNotHeld` groupId)
  when (null notHeld) $ withStore (\db -> getGroupInfo db cxt user groupId) >>= sendPendingGroupMessages user

-- | Sends the messages that waited for the connections of the group, in their order, each with the command of the
-- user, and replaces the items that showed them (as sendPendingMessages for a contact).
sendPendingGroupMessages :: User -> GroupInfo -> CM ()
sendPendingGroupMessages user@User {userId = pendingUserId} gInfo@GroupInfo {groupId} = whenM activeProfile $ withPendingLock $ do
  pending <- withStore' $ \db -> getPendingGroupSends db user groupId
  tId <- liftIO myThreadId
  ExceptT $ UE.bracket_
    (liftIO $ atomically $ modifyTVar' devicePendingGroupFlush $ S.insert (groupId, tId))
    (liftIO $ atomically $ modifyTVar' devicePendingGroupFlush $ S.delete (groupId, tId))
    (runExceptT $ sendInOrder pending)
  where
    sendInOrder [] = pure ()
    sendInOrder ((pendingId, itemId, _, composed, asGroup, sign) : rest) = do
      sent <- sendOne pendingId itemId composed asGroup sign `catchAllErrors` \_ -> pure False
      when sent $ sendInOrder rest
    sendOne pendingId itemId composed asGroup sign =
      withStore' (\db -> runExceptT $ getGroupChatItem db user gInfo itemId) >>= \case
        Left _ -> True <$ pendingSent user True pendingId
        Right placeholder -> ifM (withStore' $ \db -> pendingGroupWasSent db user groupId pendingId) (replaced pendingId placeholder []) $ do
          withStore' $ \db -> setPendingGroupSending db user groupId pendingId
          case J.decodeStrict' (encodeUtf8 composed) of
            -- a message that cannot be read is not sent, and its item stays
            Nothing -> True <$ pendingSent user True pendingId
            Just cm -> liftIO (readTVarIO deviceCommand) >>= \case
              Nothing -> pure False
              Just runCommand ->
                runCommand (APISendMessages (SRGroup groupId Nothing asGroup) False Nothing sign (cm L.:| [])) >>= \case
                  CRNewChatItems _ cis -> replaced pendingId placeholder cis
                  _ -> pure False
    -- the item first, then the row (see sendPendingMessages)
    replaced pendingId placeholder cis = do
      ts <- liftIO getCurrentTime
      deletions <- deleteGroupCIs user gInfo Nothing [placeholder] Nothing ts
      pendingSent user True pendingId
      toView $ CEvtChatItemsDeleted user deletions True False
      unless (null cis) $ toView $ CEvtNewChatItems user cis
      pure True
    activeProfile = maybe False (\User {userId} -> userId == pendingUserId) <$> chatReadVar currentUser

-- | E9d4b. The row of a message that waits here and its copy for the other devices are kept in one transaction
-- (toAllDevicesWith). When the row was kept first and the copies after it, a flush on another thread (the lease came)
-- could read the row, send the message and keep its "done" for a device before the "pending": that device got the
-- sent message, the "done" (no copy yet: nothing to remove) and then the "pending", and kept the copy for ever.
-- Now the "pending" is in the outbox of every device before any thread can see the row, so the "done" comes after it.
-- An error of the transaction is the error of the command (the message is not kept).
recordPending :: User -> Either Int64 Int64 -> Text -> Text -> Text -> Bool -> Bool -> (DB.Connection -> IO ()) -> CM ()
recordPending user chat uid composed text asGroup sign create = do
  p_ <- devicePendingOf user chat uid composed text asGroup sign `catchAllErrors` \e -> eToView e $> Nothing
  case p_ of
    Just p -> toAllDevicesWith user (DCMPending p) create
    Nothing -> withStore' create
  pendingShareHook

-- | For the tests (E9d4b): the seconds that the thread that keeps a waiting message waits after it kept it (before
-- E9d4b: between the row and the copies for the other devices). 0 without a setting.
devicePendingShareDelay :: TVar (M.Map String Int)
devicePendingShareDelay = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE devicePendingShareDelay #-}

pendingShareHook :: CM ()
pendingShareHook = bundleSetting devicePendingShareDelay 0 >>= \secs -> when (secs > 0) $ liftIO $ threadDelay $ secs * 1000000

setDevicePendingShareDelay :: ChatController -> Maybe Int -> IO ()
setDevicePendingShareDelay = setBundleSetting devicePendingShareDelay

devicePendingOf :: User -> Either Int64 Int64 -> Text -> Text -> Text -> Bool -> Bool -> CM (Maybe DevicePending)
devicePendingOf user chat uid composed text asGroup sign = do
  cxt <- asks storeCxt
  (contact, group) <- case chat of
    Left ctId -> withStore (\db -> getContact db cxt user ctId) >>= \Contact {activeConn} -> pure ((\Connection {agentConnId} -> agentConnId) <$> activeConn, Nothing)
    Right gId -> withStore (\db -> getGroupInfo db cxt user gId) >>= \g -> pure (Nothing, Just $ groupDeviceKey g)
  pure $
    if isNothing contact && isNothing group
      then Nothing
      else Just DevicePending {pendingUid = uid, pendingContact = contact, pendingGroup = group, pendingMsg = composed, pendingText = text, pendingAsGroup = asGroup, pendingSign = sign, pendingTake = Nothing}

toAllDevices :: User -> DeviceChatMsg -> CM ()
toAllDevices user msg = do
  devices <- withStore' (`getActiveUserDevices` user)
  forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId msg `catchAllErrors` eToView

-- | The waiting message was sent (or its item deleted): its row goes, and the other devices remove their copies.
-- E9p: the row goes in the transaction that keeps the "done" for every device (toAllDevicesWith). When the row went
-- first and the "done" was kept for each device after it, a chat that stopped between them left some devices without
-- the "done": their copy of the message stayed beside the sent message for ever, and nothing gave the "done" again
-- (the random schedules, seed 12 of 4 devices, check 5: m2-14 twice on devices 3 and 4, chat-c41e). Now the row
-- stays when the chat stops before the transaction: the next try finds it, and the "done" is given then.
pendingSent :: User -> Bool -> Int64 -> CM ()
pendingSent user isGroup pendingId = do
  uid_ <- withStore' $ \db -> getPendingUid db isGroup pendingId
  let deleteRow db = if isGroup then deletePendingGroupSend db pendingId else deletePendingSend db pendingId
  case uid_ of
    Nothing -> withStore' deleteRow
    Just uid -> toAllDevicesWith user (DCMPendingDone uid) deleteRow

-- | E9p. As toAllDevices, and the change of the database is made in the transaction that keeps the message for every
-- device that numbers (see sendDeviceChatMsg): a chat that stops keeps both or neither. The messages are given to the
-- agent after it; a device that does not number (an earlier version) gets it from the agent after the transaction.
toAllDevicesWith :: User -> DeviceChatMsg -> (DB.Connection -> IO ()) -> CM ()
toAllDevicesWith user msg change = do
  let body = encodeDeviceMsg msg
  rs <- withStore' $ \db -> do
    devices <- getActiveUserDevices db user
    kept <- forM devices $ \d@Device {agentConnId = acId} ->
      getDeviceFlow db acId >>= \case
        Just (dId, True) ->
          -- nothing is kept for a device that is to be rebuilt (as sendDeviceChatMsg)
          ifM (deviceToRebuild db dId) (pure Nothing) (outboxAdd db dId body $> Just (Left (dId, acId)))
        _ -> pure $ Just (Right d)
    change db
    pure $ catMaybes kept
  forM_ (lefts rs) $ \(dId, AgentConnId acId) -> do
    capped <- capOutbox dId `catchAllErrors` \_ -> pure False
    unless capped $ void . forkIO $ withOutboxLock acId (giveOutbox dId acId) `catchAllErrors` \_ -> pure ()
  forM_ (rights rs) $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId msg `catchAllErrors` eToView

-- | A message that waits on another device: it is shown here; with pendingTake this device sends it.
receivePending :: User -> Device -> DevicePending -> CM ()
receivePending user Device {deviceId = dId} DevicePending {pendingUid, pendingContact, pendingGroup, pendingMsg, pendingText, pendingAsGroup, pendingSign, pendingTake} = do
  cxt <- asks storeCxt
  -- the copy stays until the new one replaces it (createPendingCopy): when the chat stopped between the two, the
  -- message that came again found no copy and made a second item, which nothing removed (E9o, run n2-1)
  old <- withStore' (`getPendingCopy` pendingUid)
  -- the same message again (the device stopped after it took the message, before it counted it, and the agent
  -- gave it again when it started): this device has it to send already, and a second item is not made
  adopted <- withStore' (`pendingUidExists` pendingUid)
  when adopted $ withStore' (`deletePendingCopy` pendingUid)
  chat_ <- if adopted then pure Nothing else case (pendingContact, pendingGroup) of
    (Just acId, _) -> fmap Left <$> withStore' (\db -> getContactIdByConn db user acId)
    (_, Just key) -> fmap Right <$> withStore' (\db -> localGroupId db user key)
    _ -> pure Nothing
  forM_ chat_ $ \chat -> do
    let mc = maybe (MCText pendingText) (\ComposedMessage {msgContent} -> msgContent) (J.decodeStrict' $ encodeUtf8 pendingMsg)
    itemId <- case old of
      Just (_, _, i, _, _, _, _) -> pure i
      Nothing -> do
        aci@(AChatItem _ _ _ ci) <- case chat of
          Left ctId -> withStore (\db -> getContact db cxt user ctId) >>= \ct -> createChatItem user (CDDirectSnd ct) False (CISndMsgContent mc) Nothing Nothing Nothing
          Right gId -> withStore (\db -> getGroupInfo db cxt user gId) >>= \g -> createChatItem user (CDGroupSnd g Nothing) pendingAsGroup (CISndMsgContent mc) Nothing Nothing Nothing
        toView $ CEvtNewChatItems user [aci]
        pure $ chatItemId' ci
    withStore' $ \db -> createPendingCopy db user dId pendingUid chat itemId pendingText pendingMsg pendingAsGroup pendingSign
    when (pendingTake == Just True) $ do
      withStore' (`takePendingCopy` pendingUid) >>= mapM_ (adoptCopy user)
      requestWaiting user

-- | The device that sent the message sent it, or the user deleted it there.
receivePendingDone :: User -> Text -> CM ()
receivePendingDone user uid =
  -- the item first, then the copy (as sendPendingMessages does): when the chat stopped after the copy was removed and
  -- before the item was, the item stayed beside the message for ever (E9o, run n2-1: a message twice on a device that
  -- was stopped and started while another device sent). The message comes again then, and finds the copy.
  withStore' (`getPendingCopy` uid) >>= mapM_ (\(_, chat, itemId, _, _, _, _) -> deletePlaceholder user chat itemId >> withStore' (`deletePendingCopy` uid))

deletePlaceholder :: User -> Either Int64 Int64 -> Int64 -> CM ()
deletePlaceholder user chat itemId = (`catchAllErrors` \_ -> pure ()) $ do
  cxt <- asks storeCxt
  case chat of
    Left ctId -> do
      ct <- withStore $ \db -> getContact db cxt user ctId
      ci <- withStore $ \db -> getDirectChatItem db user ctId itemId
      ds <- deleteDirectCIs user ct [ci]
      toView $ CEvtChatItemsDeleted user ds True False
    Right gId -> do
      g <- withStore $ \db -> getGroupInfo db cxt user gId
      ci <- withStore $ \db -> getGroupChatItem db user g itemId
      ts <- liftIO getCurrentTime
      ds <- deleteGroupCIs user g Nothing [ci] Nothing ts
      toView $ CEvtChatItemsDeleted user ds True False

-- | The copy becomes a message that waits on this device (its item stays), and the other devices learn it.
-- Its file stays on the device that is gone: the message is sent without it.
adoptCopy :: User -> PendingCopy -> CM ()
adoptCopy user (uid, chat, itemId, text, composed, asGroup, sign) = do
  let composed' = maybe composed (\ComposedMessage {quotedItemId, msgContent, mentions, priority} -> safeDecodeUtf8 $ LB.toStrict $ J.encode ComposedMessage {fileSource = Nothing, quotedItemId, msgContent, mentions, priority}) (J.decodeStrict' $ encodeUtf8 composed)
  recordPending user chat uid composed' text asGroup sign $ \db -> case chat of
    Left ctId -> createPendingSend db user ctId itemId text composed' uid
    Right gId -> createPendingGroupSend db user gId itemId text composed' asGroup sign uid

-- | A device is not in the profile any more: the copies of its waiting messages are taken by this device when it
-- removed the device (adopt), and removed otherwise (the device that removed it sends them).
goneDevicePendings :: User -> Int64 -> Bool -> CM ()
goneDevicePendings user dId adopt = (`catchAllErrors` eToView) $ do
  copies <- withStore' (`getPendingCopiesOf` dId)
  forM_ copies $ \copy@(_, chat, itemId, _, _, _, _) -> if adopt then adoptCopy user copy else deletePlaceholder user chat itemId
  when (adopt && not (null copies)) $ requestWaiting user

-- | This device leaves the profile: the messages that wait here go to the device that it gives its conversations to,
-- which sends them. Sent before "left" and not numbered, so that they come before it. The items here are removed.
handOverPendings :: User -> ConnId -> CM ()
handOverPendings user acId = (`catchAllErrors` eToView) $ do
  cxt <- asks storeCxt
  ps <- withStore' (`getOwnPendings` user)
  forM_ ps $ \(uid, contact, groupId_, composed, text, asGroup, sign) -> do
    group <- forM groupId_ $ \gId -> groupDeviceKey <$> withStore (\db -> getGroupInfo db cxt user gId)
    let p = DevicePending {pendingUid = uid, pendingContact = contact, pendingGroup = group, pendingMsg = composed, pendingText = text, pendingAsGroup = asGroup, pendingSign = sign, pendingTake = Just True}
    void $ withAgent $ \a -> sendDeviceMessage a acId MsgFlags {notification = False} $ encodeDeviceMsg (DCMPending p)
  items <- withStore' (`takeOwnPendings` user)
  forM_ items $ uncurry (deletePlaceholder user)

-- The messages of the profile that waited while another profile was active: sent for the conversations that
-- this device has.
sendUserPendingMessages :: User -> CM ()
sendUserPendingMessages user = do
  cxt <- asks storeCxt
  contactIds <- withStore' (`getPendingSendContactIds` user)
  forM_ contactIds $ \contactId -> (`catchAllErrors` eToView) $ do
    ct@Contact {activeConn} <- withStore $ \db -> getContact db cxt user contactId
    held <- maybe (pure False) (\Connection {agentConnId} -> withStore' (`getConnHeld` agentConnId)) activeConn
    when held $ sendPendingMessages user ct
  groupIds <- withStore' (`getPendingSendGroupIds` user)
  forM_ groupIds $ \groupId -> (`catchAllErrors` eToView) $ do
    notHeld <- withStore' (`getGroupConnsNotHeld` groupId)
    when (null notHeld) $ withStore (\db -> getGroupInfo db cxt user groupId) >>= sendPendingGroupMessages user
  -- E9h5g: the descriptions of files sent to a group, on the connections of members that this device has
  descrGroupIds <- withStore' (`getWaitingGroupFileDescrGroupIds` user)
  forM_ descrGroupIds $ \groupId -> void (sendWaitingGroupFileDescrs user groupId) `catchAllErrors` eToView
  -- E9h5g3: the forwards to members, on the connections that this device has
  fwdGroupIds <- withStore' (`getGroupFwdGroupIds` user)
  forM_ fwdGroupIds $ \groupId -> void (sendWaitingGroupFwds user groupId) `catchAllErrors` eToView

-- | The messages that wait for a conversation are asked for again when another device of the user shows that it is
-- online (it acknowledges, or says what it has), and when the chat starts: the device that has the conversation
-- was offline when this device asked, and the requests are repeated less and less often (see queueContactSends;
-- after the chat starts again they are not repeated at all). The random schedules of the tests found messages
-- that waited with all devices online. Also when any message comes from another device: it is online, and a request
-- that came to a device before it got the conversation is lost. Not more often than once in 8 seconds for a
-- conversation; a request that comes sooner is made once when the 8 seconds end. Every request follows a sign
-- that a device is online: the queue of a device that is offline is not filled with requests.
requestWaiting :: User -> CM ()
requestWaiting user = when devicesSupported . void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
  cxt <- asks storeCxt
  contactIds <- withStore' (`getPendingSendContactIds` user)
  -- the connection of a contact has the same ID on all devices of the user, the connections between the devices
  -- have not: the clients of a test are in one process
  self <- map (\Device {agentConnId = dc} -> dc) . take 1 <$> withStore' (`getActiveUserDevices` user)
  forM_ contactIds $ \contactId -> (`catchAllErrors` \_ -> pure ()) $ do
    ct@Contact {activeConn} <- withStore $ \db -> getContact db cxt user contactId
    forM_ activeConn $ \Connection {agentConnId} -> do
      let key = (agentConnId, self)
      held <- withStore' (`getConnHeld` agentConnId)
      if held
        then sendPendingMessages user ct
        else do
          now <- liftIO getCurrentTime
          ask <- liftIO $ atomically $ stateTVar deviceWaitingAsked $ \m -> case M.lookup key m of
            Just (t, later) | diffUTCTime now t < 8 -> (if later then Nothing else Just (8 - diffUTCTime now t), M.insert key (t, True) m)
            _ -> (Just 0, M.insert key (now, False) m)
          case ask of
            Just 0 -> requestContactConnection user ct
            Just wait -> void . forkIO $ do
              liftIO $ threadDelay $ ceiling (wait * 1000000) + 200000
              requestWaiting user
            Nothing -> pure ()
  groupIds <- withStore' (`getPendingSendGroupIds` user)
  forM_ groupIds $ \groupId -> (`catchAllErrors` \_ -> pure ()) $ do
    gInfo <- withStore $ \db -> getGroupInfo db cxt user groupId
    withStore' (`getGroupConnsNotHeld` groupId) >>= \case
      [] -> sendPendingGroupMessages user gInfo
      conns@(c : _) -> do
        -- the first connection that this device does not have stands for the group
        let key = (c, self)
        now <- liftIO getCurrentTime
        ask <- liftIO $ atomically $ stateTVar deviceWaitingAsked $ \m -> case M.lookup key m of
          Just (t, later) | diffUTCTime now t < 8 -> (if later then Nothing else Just (8 - diffUTCTime now t), M.insert key (t, True) m)
          _ -> (Just 0, M.insert key (now, False) m)
        case ask of
          Just 0 -> requestGroupConnections user conns
          Just wait -> void . forkIO $ do
            liftIO $ threadDelay $ ceiling (wait * 1000000) + 200000
            requestWaiting user
          Nothing -> pure ()
  -- E9h5g: the descriptions of files sent to a group that wait for connections of members
  requestWaitingGroupFileDescrs user self
  -- E9h5g3: the forwards of the host that wait for connections of members
  requestWaitingGroupFwds user self

-- | Asks the other devices of the user for these connections of members of a group.
requestGroupConnections :: User -> [AgentConnId] -> CM ()
requestGroupConnections user = mapM_ $ \(AgentConnId acId) -> requestConn user acId `catchAllErrors` eToView

-- | E9h5g. The agent refused the description of a file that this device sent to a group, on these connections of
-- members: the upload ended after another device of the user took them (it sent to the group in between). As for a
-- contact (fileDescrNotHeld, Kacper 2026-12-30: this device takes the conversation back to send it), the description
-- waits for each such connection (device_group_file_descrs), this device asks for these connections
-- (requestWaiting), and the description is sent on each one when this device has it (sendWaitingGroupFileDescrs).
-- In a group the description goes to each member on the connection of the member, and the lease is per
-- connection: the description for a member waits for that connection only, not for the whole group (the messages
-- that wait for a group wait for all its connections, queueGroupSends, because they go to every member).
groupFileDescrsNotHeld :: User -> GroupInfo -> FileTransferId -> [Connection] -> CM ()
groupFileDescrsNotHeld user GroupInfo {groupId} fileId conns = when (devicesSupported && not (null conns)) $ do
  withStore' $ \db -> forM_ conns $ \Connection {connId, agentConnId} -> do
    createWaitingGroupFileDescr db user groupId fileId connId
    setConnHeld db agentConnId False
  logWarn "device: the description of a file waits for connections of members of a group, which another device of the user has"
  requestWaiting user

-- | Sends the descriptions that wait for connections of members of the group (groupFileDescrsNotHeld) on the
-- connections that this device has now, in parts as the end of the upload sends them, and deletes the row of each
-- when its last part was sent. A refusal (another device took the connection again) leaves the row for the next
-- time. A row whose member has no ready connection any more (the member left) is deleted. The result: the
-- connections whose descriptions still wait, as this device does not have them.
sendWaitingGroupFileDescrs :: User -> GroupId -> CM [AgentConnId]
sendWaitingGroupFileDescrs user groupId = withGroupLock "deviceGroupFileDescrs" groupId $ do
  waiting <- withStore' $ \db -> getWaitingGroupFileDescrs db user groupId
  if null waiting
    then pure []
    else do
      cxt <- asks storeCxt
      g <- withStore $ \db -> getGroupInfo db cxt user groupId
      ms <- withStore' $ \db -> if useRelays' g then getGroupRelayMembers db cxt user g else getGroupMembers db cxt user g
      let conns = M.fromList [(cId, conn) | (_, conn@Connection {connId = cId}) <- mapMaybe readyMemberConn ms]
      partSize <- asks $ xftpDescrPartSize . config
      fmap catMaybes . forM waiting $ \(fId, cId, acId, sharedMsgId, descrText, expires) -> case M.lookup cId conns of
        Nothing -> Nothing <$ withStore' (\db -> deleteWaitingGroupFileDescr db fId cId)
        Just conn ->
          ifM (not <$> withStore' (`getConnHeld` acId)) (pure $ Just acId) $ do
            (_, descrBadge) <- withStore' (`getFileBadgeProofs` fId)
            let parts = splitFileDescr partSize (maybe partSize (const badgeDescrPartSize) descrBadge) descrText
            r <- tryAllErrors $ forM_ (L.toList parts) $ \fd@FileDescr {fileDescrComplete = complete} ->
              sendDirectMemberMessage conn (XMsgFileDescr sharedMsgId fd expires (if complete then descrBadge else Nothing)) groupId
            case r of
              Right () -> Nothing <$ withStore' (\db -> deleteWaitingGroupFileDescr db fId cId)
              Left ChatErrorAgent {agentError = CONN NOT_HELD _} -> Just acId <$ withStore' (\db -> setConnHeld db acId False)
              Left e -> Nothing <$ eToView e

-- | requestWaiting for the descriptions that wait for connections of members (groupFileDescrsNotHeld): what can be
-- sent is sent, and the connections that this device does not have are asked for, as for the messages that wait
-- for a group (the first connection stands for the group, not more often than once in 8 seconds).
requestWaitingGroupFileDescrs :: User -> [AgentConnId] -> CM ()
requestWaitingGroupFileDescrs user self = do
  groupIds <- withStore' (`getWaitingGroupFileDescrGroupIds` user)
  forM_ groupIds $ \groupId -> (`catchAllErrors` \_ -> pure ()) $
    sendWaitingGroupFileDescrs user groupId >>= \case
      [] -> pure ()
      conns@(c : _) -> do
        let key = (c, self)
        now <- liftIO getCurrentTime
        ask <- liftIO $ atomically $ stateTVar deviceWaitingAsked $ \m -> case M.lookup key m of
          Just (t, later) | diffUTCTime now t < 8 -> (if later then Nothing else Just (8 - diffUTCTime now t), M.insert key (t, True) m)
          _ -> (Just 0, M.insert key (now, False) m)
        case ask of
          Just 0 -> requestGroupConnections user conns
          Just wait -> void . forkIO $ do
            liftIO $ threadDelay $ ceiling (wait * 1000000) + 200000
            requestWaiting user
          Nothing -> pure ()

-- | E9h5g3. The delivery job of a group (the host forwards the messages of members to the members that depend on
-- it, runDeliveryJobWorker in Simplex.Chat.Library.Subscriber) gives the agent the forwards for the connections of
-- the members, and the agent refuses those on a connection that another device of the user has (CONN NOT_HELD):
-- before, the job ignored the results and these forwards were lost. As for the messages and the file descriptions
-- that the user sends (queueGroupSends, groupFileDescrsNotHeld; Kacper 2026-12-30: the device takes the
-- conversation back to send), each forward waits for its connection (device_group_fwds), this device asks for these
-- connections (requestWaiting), and the forwards are sent on each one, in order, when this device has it
-- (sendWaitingGroupFwds). The lease is per connection: a forward waits for the connection of its member only.
-- fwds: the forwards that were not sent, in the order of the job (connection, notification, body), on the
-- connections that the agent refused (refused) and on those that had forwards waiting already (they are not given
-- to the agent before the forwards that wait, so that a member gets them in order).
groupFwdsWait :: User -> GroupId -> [(AgentConnId, Bool, B.ByteString)] -> [AgentConnId] -> CM ()
groupFwdsWait user groupId fwds refused = when (devicesSupported && not (null fwds)) $ do
  withStore' $ \db -> do
    createGroupFwds db user groupId fwds
    forM_ refused $ \acId -> setConnHeld db acId False
  if null refused
    then -- the connections had forwards waiting: sent now if this device has them by now (a send that ended before
    -- these rows were made would leave them)
      void . forkIO $ void (sendWaitingGroupFwds user groupId) `catchAllErrors` eToView
    else do
      logWarn "device: forwards of a group wait for connections of members, which another device of the user has"
      requestWaiting user

-- | E9h5g3. Sends the forwards that wait in the group (groupFwdsWait) on the connections that this device has now,
-- oldest first, the forwards of a connection in one call of the agent, and deletes each one that the agent took. A
-- refusal (another device has the connection again) leaves the forwards of that connection for the next time;
-- another error of a forward drops it, as the job drops it. Done again while a pass sent something: a delivery job
-- can add forwards while this runs. The result: the connections whose forwards still wait, as this device does not
-- have them.
sendWaitingGroupFwds :: User -> GroupId -> CM [AgentConnId]
sendWaitingGroupFwds user groupId = withGroupLock "deviceGroupFwds" groupId $ go S.empty S.empty
  where
    -- skip: the connections not sent on again in this call (not held, or the agent failed); notHeld: those not held
    go :: S.Set AgentConnId -> S.Set AgentConnId -> CM [AgentConnId]
    go skip notHeld = do
      fwds <- withStore' $ \db -> getGroupFwds db user groupId
      let byConn = M.toList $ M.fromListWith (flip (<>)) [(acId, [(fwdId, ntf, body)]) | (fwdId, acId, ntf, body) <- fwds, not (S.member acId skip)]
      -- for each connection: still waiting as not held, not to be sent on again in this call, something was sent
      rs <- forM byConn $ \(acId@(AgentConnId cId), rows) ->
        ifM (not <$> withStore' (`getConnHeld` acId)) (pure (acId, True, True, False)) $ do
          let reqs = zipWith (\k (_, ntf, body) -> (if k == (0 :: Int) then cId else B.empty, PQEncOff, MsgFlags {notification = ntf}, VRValue Nothing body)) [0 ..] rows
          tryAllErrors (withAgent (`sendMessages` reqs)) >>= \case
            Left e -> (acId, False, True, False) <$ eToView e
            Right results -> do
              let refused = length [() | Left (CONN NOT_HELD _) <- results]
              withStore' $ \db -> do
                forM_ (zip rows results) $ \((fwdId, _, _), r) -> case r of
                  Left (CONN NOT_HELD _) -> pure ()
                  _ -> deleteGroupFwd db fwdId
                when (refused > 0) $ setConnHeld db acId False
              forM_ [e | Left e <- results, not (isNotHeld e)] $ \e -> logWarn $ "device: a waiting forward of a group failed: " <> tshow e
              pure (acId, refused > 0, refused > 0, refused < length rows)
      let skip' = S.union skip $ S.fromList [acId | (acId, _, True, _) <- rs]
          notHeld' = S.union notHeld $ S.fromList [acId | (acId, True, _, _) <- rs]
      if or [sentAny | (_, _, _, sentAny) <- rs] then go skip' notHeld' else pure $ S.toList notHeld'
    isNotHeld = \case
      CONN NOT_HELD _ -> True
      _ -> False

-- | E9h5g3. requestWaiting for the forwards that wait for connections of members (groupFwdsWait): what can be sent
-- is sent, and the connections that this device does not have are asked for, as for the descriptions that wait
-- (requestWaitingGroupFileDescrs: the first connection stands for the group, not more often than once in 8 seconds).
requestWaitingGroupFwds :: User -> [AgentConnId] -> CM ()
requestWaitingGroupFwds user self = do
  groupIds <- withStore' (`getGroupFwdGroupIds` user)
  forM_ groupIds $ \groupId -> (`catchAllErrors` \_ -> pure ()) $
    sendWaitingGroupFwds user groupId >>= \case
      [] -> pure ()
      conns@(c : _) -> do
        let key = (c, self)
        now <- liftIO getCurrentTime
        ask <- liftIO $ atomically $ stateTVar deviceWaitingAsked $ \m -> case M.lookup key m of
          Just (t, later) | diffUTCTime now t < 8 -> (if later then Nothing else Just (8 - diffUTCTime now t), M.insert key (t, True) m)
          _ -> (Just 0, M.insert key (now, False) m)
        case ask of
          Just 0 -> requestGroupConnections user conns
          Just wait -> void . forkIO $ do
            liftIO $ threadDelay $ ceiling (wait * 1000000) + 200000
            requestWaiting user
          Nothing -> pure ()

-- | E9h5g. A part of the description of a file that a member of a group sent came to this device, and this device
-- does not have the file of the message: the message came to another device of the user, which had the connection
-- of the member then and has the file, and the connection that the description came on moved here before it (or
-- the message is not on this device yet). In a group the description can also come on another connection than the
-- message: a member that forwards it. As relayFileDescr for a contact: the part is given to the other devices, and
-- the device that has the file adds it (receiveRelayedGroupFileDescr), then gives the whole description to the
-- others (mirrorRcvFileDescr). False when this device has a file for the message, or the message is not of this
-- member.
relayGroupFileDescr :: User -> GroupInfo -> GroupMember -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM Bool
relayGroupFileDescr = relayGroupFileDescrFwd False

-- | E9h5g2. relayGroupFileDescr, and with fwd the device that has the message answers with the scope in which the
-- host forwards the part to the members (DCMGroupFileDescrFwd): set by a device that forwards the messages of the
-- member and does not have the message (see groupMessageFileDescription in Subscriber).
relayGroupFileDescrFwd :: Bool -> User -> GroupInfo -> GroupMember -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM Bool
relayGroupFileDescrFwd fwd user g m msgId gfdDescr gfdExpires gfdBadge
  | not devicesSupported = pure False
  | otherwise =
      withStore' (\db -> runExceptT $ getGroupMemberCIBySharedMsgId db user g (memberId' m) msgId) >>= \case
        Right (CChatItem SMDRcv ChatItem {meta = CIMeta {itemId}}) -> do
          (hasFile, deviceFile) <- withStore' $ \db -> (,) <$> itemHasFile db user itemId <*> getDeviceFile db user itemId
          relayTo (not hasFile && isNothing deviceFile)
        Right _ -> pure False
        Left _ -> relayTo True
  where
    relayTo withoutFile = do
      devices <- withStore' (`getActiveUserDevices` user)
      if not withoutFile || null devices
        then pure False
        else do
          let d = DeviceGroupFileDescr {gfdGroup = groupDeviceKey g, gfdMemberId = memberId' m, gfdMsgId = msgId, gfdDescr, gfdExpires, gfdBadge, gfdFwd = if fwd then Just True else Nothing, gfdChannel = Nothing}
          forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMGroupFileDescr d) `catchAllErrors` eToView
          pure True

-- | E9h5g2. The same for a part of a message of the channel that a relay forwarded (FwdChannel: no author): the message
-- of a channel is not given to the other devices (mirrorGroupRcvItem), so this device does not have it, and the device
-- that has it adds the part (receiveRelayedGroupFileDescr with gfdChannel). False without other devices.
relayGroupChannelFileDescr :: User -> GroupInfo -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM Bool
relayGroupChannelFileDescr user g@GroupInfo {membership} msgId gfdDescr gfdExpires gfdBadge
  | not devicesSupported = pure False
  | otherwise = do
      devices <- withStore' (`getActiveUserDevices` user)
      if null devices
        then pure False
        else do
          let d = DeviceGroupFileDescr {gfdGroup = groupDeviceKey g, gfdMemberId = memberId' membership, gfdMsgId = msgId, gfdDescr, gfdExpires, gfdBadge, gfdFwd = Nothing, gfdChannel = Just True}
          forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMGroupFileDescr d) `catchAllErrors` eToView
          pure True

-- | A part of the description of a file of a member that another device of the user relayed (relayGroupFileDescr):
-- added to the file here as when the member sends it (deviceGroupFileDescr), when this device has the file. A device
-- without the file ignores it (it does not relay it again).
receiveRelayedGroupFileDescr :: User -> DeviceGroupFileDescr -> CM ()
receiveRelayedGroupFileDescr user DeviceGroupFileDescr {gfdGroup, gfdMemberId, gfdMsgId, gfdDescr, gfdExpires, gfdBadge, gfdFwd, gfdChannel} = do
  cxt <- asks storeCxt
  withStore' (\db -> localGroupId db user gfdGroup) >>= mapM_ (\gId -> do
    g <- withStore $ \db -> getGroupInfo db cxt user gId
    -- E9h5g2: first, as the host forwards a part even when its processing fails
    when (gfdFwd == Just True) $ answerGroupFileDescrFwd user g gfdMemberId gfdMsgId `catchAllErrors` eToView
    -- the author: Nothing for a message of the channel that a relay forwarded (E9h5g2)
    let author_ = if gfdChannel == Just True then Nothing else Just gfdMemberId
    liftIO (readTVarIO deviceGroupFileDescr) >>= mapM_ (\process -> process user g author_ gfdMsgId gfdDescr gfdExpires gfdBadge))

-- | E9h5g2. A relayed part asks how the host forwards it (gfdFwd): when the message of the file is here, of that member
-- (as validSender checks it: the member, or an owner for a message of the channel), the devices get its scope
-- (DCMGroupFileDescrFwd); the device that has the part from the member forwards it then. Otherwise no answer.
answerGroupFileDescrFwd :: User -> GroupInfo -> MemberId -> SharedMsgId -> CM ()
answerGroupFileDescrFwd user@User {userId} g@GroupInfo {groupId} authorId msgId = do
  cxt <- asks storeCxt
  item_ <- withStore' $ \db -> runExceptT $ do
    fileId <- getGroupFileIdBySharedMsgId db userId groupId msgId
    getChatItemByFileId db cxt user fileId
  fwd_ <- either (const $ pure Nothing) fwdOf item_
  forM_ fwd_ $ \(fwdAsGroup, fwdScope) -> do
    let (support, supportMemberId) = case fwdScope of
          Nothing -> (False, Nothing)
          Just GCSIMemberSupport {groupMember_} -> (True, memberId' <$> groupMember_)
        d = DeviceGroupFileDescrFwd {gffGroup = groupDeviceKey g, gffMemberId = authorId, gffMsgId = msgId, gffAsGroup = fwdAsGroup, gffSupport = support, gffSupportMemberId = supportMemberId}
    devices <- withStore' (`getActiveUserDevices` user)
    forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMGroupFileDescrFwd d) `catchAllErrors` eToView
  where
    -- sent as the group, and the scope
    fwdOf :: AChatItem -> CM (Maybe (Bool, Maybe GroupChatScopeInfo))
    fwdOf = \case
      AChatItem SCTGroup SMDRcv (GroupChat _ scopeInfo) ChatItem {chatDir = CIGroupRcv m}
        | sameMemberId authorId m -> pure $ Just (False, scopeInfo)
      AChatItem SCTGroup SMDRcv (GroupChat _ scopeInfo) ChatItem {chatDir = CIChannelRcv} -> do
        cxt <- asks storeCxt
        withStore' (\db -> runExceptT $ getGroupMemberByMemberId db cxt user g authorId) <&> \case
          Right author | memberRole' author == GROwner -> Just (True, scopeInfo)
          _ -> Nothing
      _ -> pure Nothing

-- | E9h5g2. The answer of the device that has the message (answerGroupFileDescrFwd): the parts that this device got
-- from the member and relayed with gfdFwd are forwarded to the members (deviceGroupFileDescrFwd, set when the chat
-- starts: forwardRelayedGroupFileDescr in Subscriber). A device without such parts does nothing.
receiveGroupFileDescrFwd :: User -> DeviceGroupFileDescrFwd -> CM ()
receiveGroupFileDescrFwd user d@DeviceGroupFileDescrFwd {gffGroup} = do
  cxt <- asks storeCxt
  withStore' (\db -> localGroupId db user gffGroup) >>= mapM_ (\gId -> do
    g <- withStore $ \db -> getGroupInfo db cxt user gId
    liftIO (readTVarIO deviceGroupFileDescrFwd) >>= mapM_ (\process -> process user g d))

deviceGroupFileDescrFwd :: TVar (Maybe (User -> GroupInfo -> DeviceGroupFileDescrFwd -> CM ()))
deviceGroupFileDescrFwd = unsafePerformIO $ newTVarIO Nothing
{-# NOINLINE deviceGroupFileDescrFwd #-}

setDeviceGroupFileDescrFwd :: (User -> GroupInfo -> DeviceGroupFileDescrFwd -> CM ()) -> IO ()
setDeviceGroupFileDescrFwd = atomically . writeTVar deviceGroupFileDescrFwd . Just

-- | The processing of a part of the description of a file that a member of a group sent (set when the chat starts,
-- as deviceFileDescr): for a part that another device of the user relayed (receiveRelayedGroupFileDescr).
deviceGroupFileDescr :: TVar (Maybe (User -> GroupInfo -> Maybe MemberId -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM ()))
deviceGroupFileDescr = unsafePerformIO $ newTVarIO Nothing
{-# NOINLINE deviceGroupFileDescr #-}

setDeviceGroupFileDescr :: (User -> GroupInfo -> Maybe MemberId -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM ()) -> IO ()
setDeviceGroupFileDescr = atomically . writeTVar deviceGroupFileDescr . Just

-- | After the chat starts: while messages wait for a conversation, it is asked for again, less and less often, as
-- queueContactSends does for a message that the user sent in this run of the chat (its thread ended with the chat
-- that was stopped, and requestWaiting asks only when a device shows that it is online: a request can be dropped
-- by a device that is busy giving the conversation to another device). It ends when nothing waits, and when the
-- chat is stopped (the chat that starts next has its own).
repeatWaiting :: User -> CM ()
repeatWaiting user = do
  thisRun <- fmap fst <$> chatReadVar agentAsync
  let running = (== thisRun) . fmap fst <$> chatReadVar agentAsync
      again :: [Int] -> CM ()
      again [] = pure ()
      again (d : ds) = do
        liftIO $ threadDelay $ d * 1000000
        whenM running $ do
          contactIds <- withStore' (`getPendingSendContactIds` user)
          groupIds <- withStore' (`getPendingSendGroupIds` user)
          descrGroupIds <- withStore' (`getWaitingGroupFileDescrGroupIds` user)
          fwdGroupIds <- withStore' (`getGroupFwdGroupIds` user)
          unless (null contactIds && null groupIds && null descrGroupIds && null fwdGroupIds) $ requestWaiting user >> again ds
  void . forkIO $ again [30, 60, 120, 300, 600, 900, 900, 900, 1800, 1800, 3600, 3600] `catchAllErrors` \_ -> pure ()

-- when this device asked for the conversation last, and that a request after it is to be made
deviceWaitingAsked :: TVar (M.Map (AgentConnId, [AgentConnId]) (UTCTime, Bool))
deviceWaitingAsked = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceWaitingAsked #-}

-- | The record of an event of a group that this device made is given to the other devices of the user.
mirrorGroupEventItem :: User -> AChatItem -> CM ()
mirrorGroupEventItem user = \case
  AChatItem SCTGroup _ (GroupChat gInfo Nothing) ChatItem {chatDir, content, meta = CIMeta {itemTs}}
    | devicesSupported && groupEventContent content -> (`catchAllErrors` eToView) $ do
        devices <- withStore' (`getActiveUserDevices` user)
        let geMemberId = case chatDir of
              CIGroupRcv m -> Just $ memberId' m
              _ -> Nothing
            evt = DeviceGroupEvent {geGroup = groupDeviceKey gInfo, geMemberId, geContent = J.toJSON content, geTime = itemTs}
        forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMGroupEvent evt) `catchAllErrors` eToView
  _ -> pure ()

groupEventContent :: CIContent d -> Bool
groupEventContent = \case
  CIRcvGroupEvent _ -> True
  CISndGroupEvent _ -> True
  CIRcvGroupFeature {} -> True
  CISndGroupFeature {} -> True
  _ -> False

receiveDeviceGroupEvent :: User -> DeviceGroupEvent -> CM ()
receiveDeviceGroupEvent user DeviceGroupEvent {geGroup, geMemberId, geContent, geTime} = do
  cxt <- asks storeCxt
  withStore' (\db -> localGroupId db user geGroup) >>= mapM_ (\groupId -> do
    gInfo <- withStore $ \db -> getGroupInfo db cxt user groupId
    case J.fromJSON geContent of
      J.Success (ACIContent SMDRcv content) | groupEventContent content -> forM_ geMemberId $ \memberId -> do
        m <- withStore $ \db -> getGroupMemberByMemberId db cxt user gInfo memberId
        void $ createInternalChatItem_ user (CDGroupRcv gInfo Nothing m) content (Just geTime)
      J.Success (ACIContent SMDSnd content) | groupEventContent content ->
        void $ createInternalChatItem_ user (CDGroupSnd gInfo Nothing) content (Just geTime)
      _ -> pure ())

-- The messages that wait are sent by one thread at a time: the conversation can come while a repeated request runs.
devicePendingLocks :: TVar (M.Map String (TMVar ()))
devicePendingLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE devicePendingLocks #-}

withPendingLock :: CM a -> CM a
withPendingLock = withClientLock devicePendingLocks

-- A lock of this chat client, not of the process: the clients of a test are in one process, and one that waited
-- for a conversation inside the lock kept the device that had the conversation from sending its waiting
-- messages (which the first one waited for).
withClientLock :: TVar (M.Map String (TMVar ())) -> CM a -> CM a
withClientLock locks a = do
  key <- clientKey
  lock <- liftIO $ do
    new <- newTMVarIO ()
    atomically $ stateTVar locks $ \m -> case M.lookup key m of
      Just l -> (l, m)
      Nothing -> (new, M.insert key new m)
  withDeviceLock lock a

clientKey :: CM String
#if defined(dbPostgres)
clientKey = pure ""
#else
clientKey = asks $ \ChatController {chatStore = DBStore {dbFilePath}} -> dbFilePath
#endif

-- | The lock is given back also when the thread is killed (the chat is stopped): the locks are variables of the
-- process, and the chat that starts again in the process (as the apps do) would wait for a lock that was not
-- given back, for ever (the tests with devices that stop and start found it).
withDeviceLock :: TMVar () -> CM a -> CM a
withDeviceLock lock a = ExceptT $ UE.bracket_ (liftIO $ atomically $ takeTMVar lock) (liftIO $ atomically $ putTMVar lock ()) (runExceptT a)

-- | Before a command of the user that changes a conversation in a way that the other devices of the profile have to
-- repeat: what they need for it (the conversation is named while this device still has its records).
prepareDeviceAction :: ChatCommand -> CM (Maybe (User, DeviceAction))
prepareDeviceAction cmd
  | not devicesSupported = pure Nothing
  | otherwise = (`catchAllErrors` \_ -> pure Nothing) $ case cmd of
      -- private notes: the devices know a note by its time and text
      APIClearChat (ChatRef CTLocal _ _) -> activeUser >>= \user -> localOf user "noteClear" J.Null
      APIDeleteChatItem (ChatRef CTLocal _ _) itemIds _ -> do
        user <- activeUser
        refs <- withStore' $ \db -> getNoteRefs db user (L.toList itemIds)
        if null refs then pure Nothing else localOf user "noteDelete" (J.toJSON refs)
      APIUpdateChatItem (ChatRef CTLocal _ _) itemId _ _ UpdatedMessage {msgContent} -> do
        user <- activeUser
        withStore' (\db -> getNoteRefs db user [itemId]) >>= \case
          ref : _ -> localOf user "noteEdit" (J.object ["note" J..= ref, "content" J..= msgContent])
          [] -> pure Nothing
      APIClearChat ref -> chat ref "clear" J.Null
      APIDeleteChat ref mode _ -> case mode of
        CDMFull notify -> chat ref "delete" (J.String $ if notify then "fullNotify" else "full")
        CDMEntity notify -> chat ref "delete" (J.String $ if notify then "entityNotify" else "entity")
        CDMMessages -> chat ref "delete" (J.String "messages")
        _ -> pure Nothing
      APISetChatSettings ref settings -> chat ref "settings" (J.toJSON settings)
      APISetChatUIThemes ref themes -> chat ref "themes" (J.toJSON themes)
      APISetChatTTL uId ref ttl -> userById uId >>= \user -> chatOf user ref "ttl" (J.toJSON ttl)
      APISetContactAlias ctId alias -> chat (ChatRef CTDirect ctId Nothing) "alias" (J.toJSON alias)
      APISetGroupAlias gId alias -> chat (ChatRef CTGroup gId Nothing) "alias" (J.toJSON alias)
      APIChatUnread ref unread -> chat ref "unread" (J.toJSON unread)
      APIVerifyContact ctId code -> chat (ChatRef CTDirect ctId Nothing) "verify" (J.toJSON code)
      -- E9v2: the member by its member id in the group (and its connection), as the devices share both
      APIVerifyGroupMember gId gmId code -> do
        user <- activeUser
        cxt <- asks storeCxt
        GroupMember {memberId, activeConn} <- withStore $ \db -> getGroupMember db cxt user gId gmId
        let conn_ = (\Connection {agentConnId} -> agentConnId) <$> activeConn
        chatOf user (ChatRef CTGroup gId Nothing) "memberVerify" (J.object ["member" J..= memberId, "conn" J..= conn_, "code" J..= code])
      APIDeleteChatItem ref itemIds mode -> case mode of
        CIDMInternal -> deleteItems ref itemIds False
        CIDMInternalMark -> deleteItems ref itemIds True
        _ -> pure Nothing
      APISetChatItemTTL uId ttl -> do
        user <- userById uId
        devices <- withStore' (`getActiveUserDevices` user)
        pure $ if null devices then Nothing else Just (user, DeviceAction {actConnId = Nothing, actGroup = Nothing, actKind = "itemTTL", actParams = J.toJSON ttl, actTime = Nothing})
      _ -> pure Nothing
  where
    localOf user kind params = do
      devices <- withStore' (`getActiveUserDevices` user)
      pure $ if null devices then Nothing else Just (user, DeviceAction {actConnId = Nothing, actGroup = Nothing, actKind = kind, actParams = params, actTime = Nothing})
    userById uId = withStore (`getUser` uId)
    activeUser = chatReadVar currentUser >>= maybe (throwChatError CENoActiveUser) pure
    chat ref kind params = activeUser >>= \user -> chatOf user ref kind params
    deleteItems ref itemIds mark = do
      user <- activeUser
      msgIds <- withStore' $ \db -> getItemSharedMsgIds db user (L.toList itemIds)
      if null msgIds then pure Nothing else chatOf user ref "deleteItems" (J.object ["ids" J..= msgIds, "mark" J..= mark])
    chatOf user (ChatRef cType chatId Nothing) kind params = do
      devices <- withStore' (`getActiveUserDevices` user)
      cxt <- asks storeCxt
      if null devices
        then pure Nothing
        else case cType of
          CTDirect -> do
            Contact {activeConn} <- withStore $ \db -> getContact db cxt user chatId
            pure $ case activeConn of
              Just Connection {agentConnId} -> Just (user, DeviceAction {actConnId = Just agentConnId, actGroup = Nothing, actKind = kind, actParams = params, actTime = Nothing})
              _ -> Nothing
          CTGroup -> do
            gInfo <- withStore $ \db -> getGroupInfo db cxt user chatId
            pure $ Just (user, DeviceAction {actConnId = Nothing, actGroup = Just $ groupDeviceKey gInfo, actKind = kind, actParams = params, actTime = Nothing})
          _ -> pure Nothing
    chatOf _ _ _ _ = pure Nothing

-- | After the command was done on this device: the other devices of the profile do the same.
sendDeviceAction :: (User, DeviceAction) -> ChatResponse -> CM ()
sendDeviceAction (user, action@DeviceAction {actKind, actParams}) r = forM_ action_ $ \action0 -> (`catchAllErrors` eToView) $ do
  -- the time of the action: of two actions of one kind with a conversation the later one stays on all devices
  ts <- liftIO getCurrentTime
  let action' = action0 {actTime = Just ts}
  noteTombstone user action'
  when (actKind `elem` timedActionKinds) $ withStore' $ \db -> setActionTime db user (actionChatKey action') actKind ts
  devices <- withStore' (`getActiveUserDevices` user)
  forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMAction action') `catchAllErrors` eToView
  where
    action_ = case (actKind, r) of
      -- the code that was verified here, or the removal of the verification
      ("verify", CRConnectionVerified {verified, expectedCode})
        | verified -> Just action {actParams = J.toJSON (Just expectedCode)}
        | actParams == J.Null -> Just action
        | otherwise -> Nothing
      ("verify", _) -> Nothing
      ("memberVerify", CRConnectionVerified {verified, expectedCode}) -> case actParams of
        J.Object o
          | verified -> Just action {actParams = J.Object $ JM.insert "code" (J.toJSON (Just expectedCode)) o}
          | JM.lookup "code" o == Just J.Null -> Just action
        _ -> Nothing
      ("memberVerify", _) -> Nothing
      _ -> Just action

-- The kinds of actions that set a value or a time for a conversation or the profile: the later action wins.
-- "clear" records the time up to which the messages of the conversation are removed.
timedActionKinds :: [Text]
timedActionKinds = ["settings", "themes", "ttl", "alias", "unread", "itemTTL", "clear"]

actionChatKey :: DeviceAction -> Text
actionChatKey DeviceAction {actConnId, actGroup} = case (actConnId, actGroup) of
  (Just (AgentConnId acId), _) -> "@" <> safeDecodeUtf8 acId
  (_, Just key) -> "#" <> key
  _ -> ""

-- What the user did on another device. It is done with the commands of the user, and they work in the active profile:
-- for another profile of this device it waits until the profile is active.
receiveDeviceAction :: User -> DeviceAction -> CM ()
receiveDeviceAction user action = do
  withStore' $ \db -> createDeviceAction db user (safeDecodeUtf8 $ LB.toStrict $ J.encode action)
  applyDeviceActions user

-- | When the profile becomes active: what the user did with it on the other devices in the meantime is done here.
applyDeviceActionsAsync :: User -> CM ()
applyDeviceActionsAsync user = when devicesSupported . void . forkIO $ do
  applyDeviceActions user `catchAllErrors` eToView
  sendUserPendingMessages user `catchAllErrors` eToView

applyDeviceActions :: User -> CM ()
applyDeviceActions user@User {userId} = whenM active $ withActionLock $ do
  actions <- withStore' (`getDeviceActions` user)
  forM_ actions $ \(actionId, action) -> do
    r <- tryAllErrors $ mapM_ (applyDeviceAction user) (J.decodeStrict' $ encodeUtf8 action)
    stillActive <- active
    -- an action that failed because the user changed the profile meanwhile stays for the next time
    when (isRight r || stillActive) $ withStore' (`deleteDeviceAction` actionId)
    when stillActive $ either eToView pure r
  unless (null actions) $ toView $ CEvtDeviceChatsChanged user
  where
    active = maybe False (\User {userId = activeId} -> activeId == userId) <$> chatReadVar currentUser

applyDeviceAction :: User -> DeviceAction -> CM ()
applyDeviceAction user@User {userId} action@DeviceAction {actConnId, actGroup, actKind, actParams, actTime} = unlessM earlier $ noteTombstone user action >>
  liftIO (readTVarIO deviceCommand) >>= mapM_ (\run -> case (actKind, actConnId, actGroup) of
    ("itemTTL", _, _) -> param $ \ttl -> void $ run $ APISetChatItemTTL userId ttl
    ("noteClear", _, _) -> noteFolder $ \nfId -> void $ run $ APIClearChat (ChatRef CTLocal nfId Nothing)
    ("noteDelete", _, _) -> param $ \(refs :: [(UTCTime, Text)]) -> noteFolder $ \nfId -> do
      itemIds <- withStore' $ \db -> getNoteIds db user refs
      forM_ (L.nonEmpty itemIds) $ \itemIds' -> void $ run $ APIDeleteChatItem (ChatRef CTLocal nfId Nothing) itemIds' CIDMInternal
    ("noteEdit", _, _) -> case actParams of
      J.Object o
        | Just (J.Success (ref :: (UTCTime, Text))) <- J.fromJSON <$> JM.lookup "note" o, Just (J.Success mc) <- J.fromJSON <$> JM.lookup "content" o ->
            noteFolder $ \nfId -> withStore' (\db -> getNoteIds db user [ref]) >>= \case
              itemId : _ -> void $ run $ APIUpdateChatItem (ChatRef CTLocal nfId Nothing) itemId False False (UpdatedMessage mc M.empty MPNormal)
              [] -> pure ()
      _ -> pure ()
    (_, Just acId, _) -> withStore' (\db -> getContactIdByConn db user acId) >>= mapM_ (\contactId -> do
      let ref = ChatRef CTDirect contactId Nothing
      case actKind of
        "alias" -> param $ \alias -> void $ run $ APISetContactAlias contactId alias
        "verify" -> param $ \code -> withStore' $ \db -> setContactConnVerified db user acId code
        "deleteItems" -> deleteItems run ref (Left contactId)
        -- the device that has the conversation tells the contact, when the user chose that
        "delete" -> withStore' (`getConnHeld` acId) >>= deleteChat run ref
        _ -> chatAction run ref (Left contactId))
    (_, _, Just key) -> withStore' (\db -> localGroupId db user key) >>= mapM_ (\groupId -> do
      let ref = ChatRef CTGroup groupId Nothing
      case actKind of
        "alias" -> param $ \alias -> void $ run $ APISetGroupAlias groupId alias
        "memberVerify" -> case actParams of
          J.Object o
            | Just (J.Success mId) <- J.fromJSON <$> JM.lookup "member" o,
              Just (J.Success conn_) <- J.fromJSON <$> JM.lookup "conn" o,
              Just (J.Success code) <- J.fromJSON <$> JM.lookup "code" o -> do
                vAt <- maybe (liftIO getCurrentTime) pure actTime
                withStore' $ \db -> setMemberVerified db user groupId mId conn_ code vAt
          _ -> pure ()
        "deleteItems" -> deleteItems run ref (Right groupId)
        "delete" -> withStore' (\db -> setUserMembershipDeleted db user groupId) >> deleteChat run ref False
        _ -> chatAction run ref (Right groupId))
    _ -> pure ())
  where
    param :: J.FromJSON a => (a -> CM ()) -> CM ()
    param f = case J.fromJSON actParams of
      J.Success v -> f v
      J.Error _ -> pure ()
    -- An action of this kind that the user did later (on this device, or on another one) stays: this one is not
    -- done. The other device does the later one when it gets it, so the devices end the same.
    earlier = case actTime of
      Just ts | actKind `elem` timedActionKinds -> do
        let key = actionChatKey action
        last_ <- withStore' $ \db -> getActionTime db user key actKind
        if maybe False (> ts) last_
          then pure True
          else False <$ withStore' (\db -> setActionTime db user key actKind ts)
      _ -> pure False
    noteFolder :: (Int64 -> CM ()) -> CM ()
    noteFolder f = withStore' (\db -> runExceptT $ getUserNoteFolderId db user) >>= either (\(_ :: StoreError) -> pure ()) f
    chatAction run ref chat = case actKind of
      -- The messages up to the time when the user cleared the conversation are removed: a message that came
      -- after that stays, as on the device where the user cleared.
      "clear" -> case actTime of
        Just ts ->
          ifM
            (withStore' $ \db -> chatHasItemsAfter db user chat ts)
            (withStore' (\db -> getChatItemIdsUpTo db user chat ts) >>= mapM_ (\itemIds -> void $ run $ APIDeleteChatItem ref itemIds CIDMInternal) . L.nonEmpty)
            (void $ run $ APIClearChat ref)
        Nothing -> void $ run $ APIClearChat ref
      "settings" -> param $ \settings -> void $ run $ APISetChatSettings ref settings
      "themes" -> param $ \themes -> void $ run $ APISetChatUIThemes ref themes
      "ttl" -> param $ \ttl -> void $ run $ APISetChatTTL userId ref ttl
      "unread" -> param $ \unread -> void $ run $ APIChatUnread ref unread
      _ -> pure ()
    deleteChat run ref held = case actParams of
      J.String "full" -> void $ run $ APIDeleteChat ref (CDMFull False) Nothing
      J.String "fullNotify" -> void $ run $ APIDeleteChat ref (CDMFull held) Nothing
      J.String "entity" -> void $ run $ APIDeleteChat ref (CDMEntity False) Nothing
      J.String "entityNotify" -> void $ run $ APIDeleteChat ref (CDMEntity held) Nothing
      J.String "messages" -> void $ run $ APIDeleteChat ref CDMMessages Nothing
      _ -> pure ()
    deleteItems run ref chat = case actParams of
      J.Object o
        | Just (J.Success msgIds) <- J.fromJSON <$> JM.lookup "ids" o, Just (J.Bool mark) <- JM.lookup "mark" o -> do
            itemIds <- withStore' $ \db -> getItemIdsBySharedMsgIds db user chat msgIds
            forM_ (L.nonEmpty itemIds) $ \itemIds' -> void $ run $ APIDeleteChatItem ref itemIds' (if mark then CIDMInternalMark else CIDMInternal)
      _ -> pure ()

deviceActionLocks :: TVar (M.Map String (TMVar ()))
deviceActionLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceActionLocks #-}

withActionLock :: CM a -> CM a
withActionLock = withClientLock deviceActionLocks

-- | The processing of commands (set when the chat starts): this module cannot import it.
deviceCommand :: TVar (Maybe (ChatCommand -> CM ChatResponse))
deviceCommand = unsafePerformIO $ newTVarIO Nothing
{-# NOINLINE deviceCommand #-}

setDeviceCommand :: (ChatCommand -> CM ChatResponse) -> IO ()
setDeviceCommand = atomically . writeTVar deviceCommand . Just

-- | The processing of a part of the description of a file that the contact sent (set when the chat starts, as
-- deviceCommand): for a part that another device of the user relayed (receiveRelayedFileDescr).
deviceFileDescr :: TVar (Maybe (User -> Contact -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM ()))
deviceFileDescr = unsafePerformIO $ newTVarIO Nothing
{-# NOINLINE deviceFileDescr #-}

setDeviceFileDescr :: (User -> Contact -> SharedMsgId -> FileDescr -> Maybe UTCTime -> Maybe BadgeProof -> CM ()) -> IO ()
setDeviceFileDescr = atomically . writeTVar deviceFileDescr . Just

-- | For a command that sends to the contact at once (an edit, a deletion, a reaction):
-- this device takes the conversation, or the command fails.
-- | Takes the conversation and does the command that sends to the contact. Another device can take the
-- conversation between the two (the devices are used at the same moment): the agent refuses to send then, and
-- the conversation is taken and the command is done again, three times at most.
heldContact :: StoreCxt -> User -> ContactId -> CM a -> CM a
heldContact cxt user contactId action = go (3 :: Int)
  where
    go n =
      (takeContactNow cxt user contactId >> action) `catchError` \e -> case e of
        ChatErrorAgent {agentError = CONN NOT_HELD _} | n > 0 -> contactNotHeld cxt user contactId >> go (n - 1)
        _ -> throwError e

-- | The agent refused to send: another device has the conversation. The agent says so with an event too, but the
-- event can come after this refusal: without this record the device would not ask for the conversation (it would
-- think that it has it) and the next attempts would be refused as well.
contactNotHeld :: StoreCxt -> User -> ContactId -> CM ()
contactNotHeld cxt user contactId = do
  Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
  forM_ activeConn $ \Connection {agentConnId} -> withStore' $ \db -> setConnHeld db agentConnId False

takeContactNow :: StoreCxt -> User -> ContactId -> CM ()
takeContactNow cxt user contactId =
  unlessM (takeContactForSend cxt user contactId) $
    throwCmdError "another device of yours has this conversation and did not give it yet: it has to be online. Try again later"

-- | For a command that sends to the group: when another device of the user has connections of its members, this
-- device asks for them and waits until it has all of them, or the command fails. The other device has to be online.
takeGroupNow :: User -> GroupId -> CM ()
takeGroupNow user groupId =
  unlessM (takeGroupForSend user groupId) $
    throwCmdError "another device of yours has this group and did not give it yet: it has to be online. Try again later"

-- | Before sending to the group: when another device of the user has connections of its members, asks for them
-- and waits until this device has all of them (False: it did not get them in time).
takeGroupForSend :: User -> GroupId -> CM Bool
takeGroupForSend user groupId = takeWaitSetting >>= takeGroupWithin user groupId

-- | As takeContactForMessage, for a group.
takeGroupForMessage :: User -> GroupId -> CM Bool
takeGroupForMessage user groupId = deviceMessageWait >>= takeGroupWithin user groupId

-- contactWait: the wait for a contact, in tenths of a second
takeGroupWithin :: User -> GroupId -> Int -> CM Bool
takeGroupWithin user groupId contactWait = do
  takeForgotten user []
  -- the user uses the group on this device: its connections stay here for the idle time from now (R-IDLE)
  withFastStore' (`getGroupMemberConns` groupId) >>= connsUsed
  -- a group has many connections, and its members write when they want: it gets two times the wait of a contact
  waitHeld $ contactWait * 2
  where
    notHeld = withFastStore' (`getGroupConnsNotHeld` groupId)
    request = mapM_ $ \(AgentConnId acId) -> requestConn user acId `catchAllErrors` eToView
    waitHeld :: Int -> CM Bool
    waitHeld wait = notHeld >>= \case
      [] -> pure True
      conns -> checkNotRemoved user >> request conns >> go wait wait
    go wait n
      | n <= 0 = pure False
      | otherwise = do
          liftIO $ threadDelay 100000
          notHeld >>= \case
            [] -> pure True
            -- as for a contact: the holder tries for 10 seconds to grant a request that it cannot grant yet
            conns -> when (n < wait && (wait - n) `mod` 110 == 0) (request conns) >> go wait (n - 1)

-- | This device got the connection of a member from another device of the user, or gave it.
-- When it gives the first connection of the group, it gives the members that the group has now too:
-- the other device can have an old list of them.
memberLeaseChanged :: User -> GroupInfo -> Connection -> Bool -> CM ()
memberLeaseChanged user gInfo@GroupInfo {groupId} Connection {agentConnId} held = do
  leaseMoved agentConnId
  n <- withStore' $ \db -> setConnHeld db agentConnId held >> length <$> getGroupConnsNotHeld db groupId
  when held $ connsUsed [agentConnId]
  when held $ tellHolds user [agentConnId]
  -- E9h5g: the descriptions of files sent to the group that waited for this connection (groupFileDescrsNotHeld)
  when held $ do
    waiting <- withStore' $ \db -> elem groupId <$> getWaitingGroupFileDescrGroupIds db user
    when waiting $ void . forkIO $ (waitForcedSync agentConnId >> void (sendWaitingGroupFileDescrs user groupId)) `catchAllErrors` eToView
  -- E9h5g3: the forwards to the member that waited for this connection (groupFwdsWait), before the forwards that
  -- come after this (a delivery job gives a forward for a connection with waiting forwards to them)
  when held $ do
    fwdConns <- withStore' $ \db -> getGroupFwdConns db user groupId
    when (agentConnId `elem` fwdConns) $ void . forkIO $ (waitForcedSync agentConnId >> void (sendWaitingGroupFwds user groupId)) `catchAllErrors` eToView
  when (held && n == 0) $ do
    toView $ CEvtGroupLease user gInfo True
    -- not in the thread that processes the messages from the agent: sending takes the lock of the group
    -- a connection taken by force: after the encryption is agreed again (the agent refuses to send before)
    void . forkIO $ (waitForcedSync agentConnId >> sendPendingGroupMessages user gInfo) `catchAllErrors` eToView
  when (not held && n == 1) $ do
    toView $ CEvtGroupLease user gInfo False
    void . forkIO $ (`catchAllErrors` eToView) $ do
      devices <- withStore' (`getActiveUserDevices` user)
      groups <- withStore' $ \db -> exportDeviceGroups db user (Just groupId)
      forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
        forM_ groups $ \(g, ms) -> sendDeviceChatMsg acId (DCMGroup g) >> mapM_ (sendDeviceChatMsg acId . DCMGroupMember) ms

-- | Gives the group and the member whose connection is ready to the other devices of the user: a group that the
-- user made or joined after the copy of the profile, or a new member. It waits until the event of the connection
-- is processed: the records of the member change with it.
syncDeviceGroupMember :: User -> GroupInfo -> GroupMember -> CM ()
syncDeviceGroupMember user gInfo m = syncDeviceGroupState user gInfo [memberId' m]

-- | After a message of a member that changes the group: its profile, a role, a removal, the profile of the member.
syncDeviceGroupEvent :: User -> GroupInfo -> Maybe GroupMember -> ChatMsgEvent e -> CM ()
syncDeviceGroupEvent user gInfo sender_ = \case
  XInfo {} -> sync sender
  XGrpMemRole memId _ _ _ -> sync [memId]
  XGrpMemRestrict memId _ -> sync [memId]
  XGrpMemDel (GrpMemDel memId _ _ _ _) -> sync [memId]
  XGrpLeave -> sync sender
  XGrpDel -> sync []
  XGrpInfo _ -> sync []
  XGrpPrefs _ -> sync []
  _ -> pure ()
  where
    sender = maybe [] ((: []) . memberId') sender_
    sync = syncDeviceGroupState user gInfo

-- | After a command of the user that changes the group.
syncDeviceGroupResponse :: ChatResponse -> CM ()
syncDeviceGroupResponse = \case
  CRMembersRoleUser {user, groupInfo, members} -> syncDeviceGroupState user groupInfo $ map memberId' members
  CRMembersBlockedForAllUser {user, groupInfo, members} -> syncDeviceGroupState user groupInfo $ map memberId' members
  CRUserDeletedMembers {user, groupInfo, members} -> syncDeviceGroupState user groupInfo $ map memberId' members
  CRLeftMemberUser {user, groupInfo} -> syncDeviceGroupState user groupInfo []
  CRGroupUpdated {user, toGroup} -> syncDeviceGroupState user toGroup []
  _ -> pure ()

-- Gives the group (its profile, the role and the status of the user) and these members to the other devices.
syncDeviceGroupState :: User -> GroupInfo -> [MemberId] -> CM ()
syncDeviceGroupState user GroupInfo {groupId} memberIds =
  unless (not devicesSupported) . void . forkIO $ (`catchAllErrors` eToView) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    unless (null devices) $ do
      liftIO $ threadDelay 2000000
      groups <- withStore' $ \db -> exportDeviceGroups db user (Just groupId)
      forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
        forM_ groups $ \(g, ms) -> do
          sendDeviceChatMsg acId (DCMGroup g)
          forM_ ms $ \m@DeviceGroupMember {memberRow} ->
            when (any (\(MemberId mId) -> M.lookup "member_id" memberRow == Just (RVBlob mId)) memberIds) $ sendDeviceChatMsg acId (DCMGroupMember m)

-- Whether the user cleared the conversation at this time or later (on any device).
clearedAt :: User -> Text -> UTCTime -> CM Bool
clearedAt user chatKey ts = maybe False (>= ts) <$> withStore' (\db -> getActionTime db user chatKey "clear")

-- | Gives the new private notes (text) to the other devices of the user.
mirrorNotes :: User -> [ChatItem 'CTLocal 'MDSnd] -> CM ()
mirrorNotes user cis = do
  let notes = [DeviceNote {noteContent = mc, noteTime = itemTs} | ChatItem {meta = CIMeta {itemTs}, content = CISndMsgContent mc, file = Nothing} <- cis]
  unless (null notes) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
      forM_ notes $ \n -> sendDeviceChatMsg acId (DCMNote n) `catchAllErrors` eToView

-- The private note of another device: it is added unless this device has a note with this text and time.
receiveDeviceNote :: User -> DeviceNote -> CM ()
receiveDeviceNote user DeviceNote {noteContent, noteTime} =
  unlessM (withStore' $ \db -> noteExists db user (msgContentText noteContent) noteTime) $ do
    -- a profile that this device got from another device can be without the notes yet
    nf <- withStore $ \db -> do
      nfId_ <- liftIO $ runExceptT $ getUserNoteFolderId db user
      nfId <- either (const $ createNoteFolder db user >> getUserNoteFolderId db user) pure nfId_
      getNoteFolder db user nfId
    ci <- createChatItem user (CDLocalSnd nf) False (CISndMsgContent noteContent) Nothing Nothing (Just noteTime)
    toView $ CEvtNewChatItems user [ci]

-- | Gives the messages that this device sent to the group to the other devices of the user.
mirrorGroupSndItems :: User -> GroupInfo -> [ChatItem 'CTGroup 'MDSnd] -> CM ()
mirrorGroupSndItems user gInfo cis = mirrorGroupItems user gInfo [(Nothing, itemSharedMsgId, mc, itemTs, groupQuote <$> quotedItem, itemTimed) | ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed}, content = CISndMsgContent mc, quotedItem} <- cis]

-- | Gives the message that this device received from a member to the other devices of the user.
mirrorGroupRcvItem :: User -> GroupInfo -> GroupMember -> ChatItem 'CTGroup 'MDRcv -> CM ()
mirrorGroupRcvItem user gInfo GroupMember {memberId} ci@ChatItem {meta = CIMeta {itemSharedMsgId = msgId}} = applyPendingChanges user msgId >> mirrorGroupItems user gInfo [(Just memberId, itemSharedMsgId, mc, itemTs, groupQuote <$> quotedItem, itemTimed) | ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed}, content = CIRcvMsgContent mc, quotedItem} <- [ci]]

-- As for a contact: the text of the message.
mirrorGroupItems :: User -> GroupInfo -> [(Maybe MemberId, Maybe SharedMsgId, MsgContent, UTCTime, Maybe DeviceQuote, Maybe CITimed)] -> CM ()
mirrorGroupItems user gInfo items =
  unless (null items) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
      forM_ items $ \(itemMemberId, groupItemMsgId, groupItemContent, groupItemTime, groupItemQuote, timed) ->
        sendDeviceChatMsg acId (DCMGroupItem DeviceGroupItem {itemGroupKey = groupDeviceKey gInfo, itemMemberId, groupItemMsgId, groupItemContent, groupItemTime, groupItemQuote, groupItemTtl = timedTtl timed, groupItemDeleteAt = timedDeleteAt timed}) `catchAllErrors` eToView

-- The message of a group from another device: it is shown in the group unless this device has it already.
receiveDeviceGroupItem :: User -> DeviceGroupItem -> CM ()
receiveDeviceGroupItem user DeviceGroupItem {itemGroupKey, itemMemberId, groupItemMsgId, groupItemContent, groupItemTime, groupItemQuote, groupItemTtl, groupItemDeleteAt} = do
  cxt <- asks storeCxt
  withStore' (\db -> localGroupId db user itemGroupKey) >>= mapM_ (\gId -> do
    gInfo <- withStore $ \db -> getGroupInfo db cxt user gId
    m_ <- forM itemMemberId $ \mId -> withStore $ \db -> getGroupMemberByMemberId db cxt user gInfo mId
    let gmId_ = (\GroupMember {groupMemberId} -> groupMemberId) <$> m_
    exists <- maybe (pure False) (\smId -> isRight <$> withStore' (\db -> runExceptT $ getGroupChatItemBySharedMsgId db user gInfo gmId_ smId)) groupItemMsgId
    cleared <- clearedAt user ("#" <> itemGroupKey) groupItemTime
    -- as for a contact: this device can receive the same message from the member at this moment
    unless (exists || cleared) $ (`catchError` \e -> unlessM (maybe (pure False) (\smId -> isRight <$> withStore' (\db -> runExceptT $ getGroupChatItemBySharedMsgId db user gInfo gmId_ smId)) groupItemMsgId) (throwError e)) $ do
      ci <- case m_ of
        Nothing -> do
          AChatItem _ _ _ ci0 <- createChatItem user (CDGroupSnd gInfo Nothing) False (CISndMsgContent groupItemContent) groupItemMsgId Nothing (Just groupItemTime)
          ci' <- withStore $ \db -> updateGroupChatItemStatus db user gInfo (chatItemId' ci0) (CISSndSent SSPComplete)
          pure $ AChatItem SCTGroup SMDSnd (GroupChat gInfo Nothing) ci'
        Just m -> createChatItem user (CDGroupRcv gInfo Nothing m) False (CIRcvMsgContent groupItemContent) groupItemMsgId Nothing (Just groupItemTime)
      ci' <-
        if isNothing groupItemQuote && isNothing groupItemTtl
          then pure ci
          else do
            CChatItem md qci <- withStore $ \db -> do
              liftIO $ forM_ groupItemQuote $ setItemQuote db (aChatItemId ci)
              liftIO $ forM_ groupItemTtl $ \ttl -> setItemTimed db (aChatItemId ci) ttl groupItemDeleteAt
              getGroupChatItem db user gInfo (aChatItemId ci)
            pure $ AChatItem SCTGroup md (GroupChat gInfo Nothing) qci
      forM_ (groupItemTtl >> groupItemDeleteAt) $ startProximateTimedItemThread user (ChatRef CTGroup gId Nothing, aChatItemId ci)
      toView $ CEvtNewChatItems user [ci']
      applyPendingChanges user groupItemMsgId)

-- | Gives a change of a message to the other devices of the user.
mirrorChange :: User -> Contact -> [SharedMsgId] -> (DeviceItemChange -> DeviceItemChange) -> CM ()
mirrorChange user Contact {activeConn} msgIds change = forM_ activeConn $ \Connection {agentConnId = changeConnId} ->
  unless (null msgIds) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    unless (null devices) $ do
      changeTime <- liftIO getCurrentTime
      forM_ devices $ \Device {agentConnId = AgentConnId acId} -> forM_ msgIds $ \changeMsgId -> do
        let ch = change DeviceItemChange {changeConnId, changeMsgId, changeSent = True, changeContent = Nothing, changeDelete = Nothing, changeReaction = Nothing, changeReactionAdd = False, changeRcvd = Nothing, changeTime}
        sendDeviceChatMsg acId (DCMChange ch) `catchAllErrors` eToView

-- | The receipts of the contact for the messages that the user sent.
mirrorReceipts :: User -> Contact -> [ChatItem 'CTDirect 'MDSnd] -> CM ()
mirrorReceipts user ct cis =
  forM_ cis $ \case
    ChatItem {meta = CIMeta {itemSharedMsgId = Just msgId, itemStatus = CISSndRcvd st _}} ->
      mirrorChange user ct [msgId] $ \ch -> ch {changeRcvd = Just (st == MROk)}
    _ -> pure ()

-- | An edit: by the user (True) or by the contact (False).
mirrorItemUpdate :: User -> Contact -> Bool -> SharedMsgId -> MsgContent -> CM ()
mirrorItemUpdate user ct sent msgId mc = mirrorChange user ct [msgId] $ \ch -> ch {changeSent = sent, changeContent = Just mc}

-- | A deletion for both sides of the conversation: full, or the messages are marked as deleted.
mirrorItemsDelete :: User -> Contact -> Bool -> [SharedMsgId] -> Bool -> CM ()
mirrorItemsDelete user ct sent msgIds full = mirrorChange user ct msgIds $ \ch -> ch {changeSent = sent, changeDelete = Just full}

mirrorReaction :: User -> Contact -> Bool -> SharedMsgId -> MsgReaction -> Bool -> CM ()
mirrorReaction user ct sent msgId reaction add = mirrorChange user ct [msgId] $ \ch -> ch {changeSent = sent, changeReaction = Just reaction, changeReactionAdd = add}

-- | A change of a message that another device of the user gives. A message that this device does not have is skipped.
receiveDeviceChange :: User -> DeviceItemChange -> CM ()
receiveDeviceChange user change@DeviceItemChange {changeConnId, changeMsgId, changeSent, changeContent, changeDelete, changeReaction, changeReactionAdd, changeTime, changeRcvd} = do
  cxt <- asks storeCxt
  withStore (\db -> getConnectionEntity db cxt user changeConnId) >>= \case
    RcvDirectMsgConnection _ (Just ct@Contact {contactId}) ->
      withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId changeMsgId) >>= \case
        -- the message can come later, from another device or from the contact: the change waits for it
        Left _ -> keepDeviceChange user changeMsgId (DCMChange change)
        Right cci@(CChatItem md ci) -> do
          forM_ changeRcvd $ \ok -> case (md, ci) of
            (SMDSnd, ChatItem {meta = CIMeta {itemStatus = CISSndRcvd _ _}}) -> pure ()
            (SMDSnd, _) -> do
              ci' <- withStore $ \db -> updateDirectChatItemStatus db user ct (chatItemId' ci) (CISSndRcvd (if ok then MROk else MRBadMsgHash) SSPComplete)
              toView $ CEvtChatItemsStatusesUpdated user [AChatItem SCTDirect SMDSnd (DirectChat ct) ci']
            _ -> pure ()
          forM_ changeContent $ \mc -> case (md, ci) of
            (SMDSnd, ChatItem {content = CISndMsgContent _}) -> do
              ci' <- withStore' $ \db -> updateDirectChatItem' db user contactId ci (CISndMsgContent mc) True False Nothing Nothing
              toView $ CEvtChatItemUpdated user (AChatItemUpdate SCTDirect SMDSnd (DirectChat ct) ci' ci)
            (SMDRcv, ChatItem {content = CIRcvMsgContent _}) -> do
              ci' <- withStore' $ \db -> updateDirectChatItem' db user contactId ci (CIRcvMsgContent mc) True False Nothing Nothing
              toView $ CEvtChatItemUpdated user (AChatItemUpdate SCTDirect SMDRcv (DirectChat ct) ci' ci)
            _ -> pure ()
          forM_ changeDelete $ \full -> do
            deletions <- if full then deleteDirectCIs user ct [cci] else markDirectCIsDeleted user ct [cci] changeTime
            toView $ CEvtChatItemsDeleted user deletions changeSent False
          forM_ changeReaction $ \reaction -> do
            reactions <- withStore' $ \db -> do
              if changeReactionAdd
                then addDeviceReaction db contactId changeMsgId changeSent reaction changeTime
                else removeDeviceReaction db contactId changeMsgId changeSent reaction
              getDirectCIReactions db ct changeMsgId
            let cci' = CChatItem md ci {reactions}
                r
                  | changeSent = ACIReaction SCTDirect SMDSnd (DirectChat ct) $ CIReaction CIDirectSnd cci' changeTime reaction
                  | otherwise = ACIReaction SCTDirect SMDRcv (DirectChat ct) $ CIReaction CIDirectRcv cci' changeTime reaction
            toView $ CEvtChatItemReaction user changeReactionAdd r
    _ -> pure ()

-- A change of a message that this device does not have waits for the message (see applyPendingChanges).
keepDeviceChange :: User -> SharedMsgId -> DeviceChatMsg -> CM ()
keepDeviceChange user msgId msg = do
  ts <- liftIO getCurrentTime
  withStore' $ \db -> keepPendingChange db user msgId (safeDecodeUtf8 $ LB.toStrict $ J.encode msg) ts

-- | The changes that came before this message are made now: the message is on this device.
applyPendingChanges :: User -> Maybe SharedMsgId -> CM ()
applyPendingChanges user = mapM_ $ \msgId -> unless (not devicesSupported) $ (`catchAllErrors` eToView) $ do
  changes <- withStore' $ \db -> takePendingChanges db user msgId
  forM_ changes $ \c -> case J.eitherDecodeStrict' (encodeUtf8 c) of
    Right (DCMChange ch) -> receiveDeviceChange user ch
    Right (DCMGroupChange ch) -> receiveDeviceGroupChange user ch
    _ -> pure ()

-- | The invitation to a call that this device received from the contact: the call rings on the other devices too.
mirrorCallInvitation :: User -> Contact -> CallId -> CallInvitation -> Maybe SharedMsgId -> UTCTime -> CM ()
mirrorCallInvitation user ct callId inv msgId ts = do
  -- a call that the invitation replaced is not kept
  keepCallConnection ct False
  sendDeviceCall user ct $ \connId -> DeviceCall {dcStep = "inv", dcConnId = connId, dcCallId = callId, dcInvitation = Just inv, dcMsgId = msgId, dcTime = ts, dcDuration = Nothing, dcStatus = Nothing}

-- | E9c2. The call that the user started on this device: the other devices of the user show the outgoing call too
-- (nothing rings there), and how it ended when this device says "end" (callChanged). Nothing goes to the contact.
mirrorCallOut :: User -> Contact -> CallId -> ChatItem 'CTDirect 'MDSnd -> CM ()
mirrorCallOut user ct callId ChatItem {meta = CIMeta {itemSharedMsgId, itemTs}} =
  sendDeviceCall user ct $ \connId -> DeviceCall {dcStep = "out", dcConnId = connId, dcCallId = callId, dcInvitation = Nothing, dcMsgId = itemSharedMsgId, dcTime = itemTs, dcDuration = Nothing, dcStatus = Nothing}

sendDeviceCall :: User -> Contact -> (AgentConnId -> DeviceCall) -> CM ()
sendDeviceCall user Contact {activeConn} call =
  unless (not devicesSupported) $ forM_ activeConn $ \Connection {agentConnId} -> (`catchAllErrors` eToView) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMCall $ call agentConnId) `catchAllErrors` eToView

-- | After a command of the user (True) or a message of the contact (False) that changed the call or ended it:
-- the other devices of the user stop ringing when the user answered or rejected here, or when the call ended;
-- and this device keeps the conversation while it has the call (its signalling has to come to this device).
callChanged :: User -> Contact -> Bool -> Call -> Maybe Call -> CM ()
callChanged user ct byUser old new_ = unless (not devicesSupported) $ (`catchAllErrors` eToView) $ do
  case (callState old, (\Call {callState = st} -> st) <$> new_) of
    (CallInvitationReceived {}, Just CallOfferSent {}) -> step "taken"
    (CallInvitationReceived {}, Nothing) -> step $ if byUser then "rejected" else "end"
    (_, Nothing) -> step "end"
    _ -> pure ()
  keepCallConnection ct $ maybe False (not . isRcvInvitation) new_
  where
    Contact {contactId} = ct
    Call {callId, chatItemId} = old
    step s = do
      CChatItem _ ChatItem {meta = CIMeta {itemSharedMsgId}, content} <- withStore $ \db -> getDirectChatItem db user contactId chatItemId
      ts <- liftIO getCurrentTime
      let duration = case content of
            CIRcvCall CISCallEnded d -> Just d
            CISndCall CISCallEnded d -> Just d
            _ -> Nothing
          -- E9c2: how the call ended here, for the item of an outgoing call on the other devices
          status = case content of
            CIRcvCall st _ -> Just st
            CISndCall st _ -> Just st
            _ -> Nothing
      sendDeviceCall user ct $ \connId -> DeviceCall {dcStep = s, dcConnId = connId, dcCallId = callId, dcInvitation = Nothing, dcMsgId = itemSharedMsgId, dcTime = ts, dcDuration = duration, dcStatus = status}

-- | E9c2. The contact ended a call that this device does not have: the device that had it was restarted in the
-- call (an answered call is not kept over a restart, only an invitation is), or gave the conversation after its
-- restart. The last item of a call with the contact that did not end (calling or ringing, accepted, connecting, in
-- progress) is ended here, and the other devices of the user are told ("end" with the
-- status): the device that was restarted in the call and the others show it ended. Only with other devices: a
-- profile without them keeps what it did.
endLostCall :: User -> Contact -> CallId -> CM ()
endLostCall user ct@Contact {contactId} callId = unless (not devicesSupported) $ (`catchAllErrors` eToView) $ do
  devices <- withStore' (`getActiveUserDevices` user)
  -- with the lock of the contact: the message of the contact is processed with it
  unless (null devices) $ do
    withStore' (\db -> getLastCallItemId db user contactId) >>= mapM_ (\itemId -> do
      CChatItem _ ChatItem {meta = CIMeta {itemSharedMsgId}, content} <- withStore $ \db -> getDirectChatItem db user contactId itemId
      -- the end of the contact means that the call is over: also a call that was calling or ringing (missed then)
      let lost st = st `elem` [CISCallPending, CISCallAccepted, CISCallNegotiated, CISCallProgress]
          unfinished = case content of
            CIRcvCall st _ -> lost st
            CISndCall st _ -> lost st
            _ -> False
      when unfinished $
        callStatusItemContent user ct itemId WCSDisconnected >>= mapM_ (\aci -> do
          updateDirectChatItemView user ct itemId aci False False Nothing Nothing
          let ended = case aci of
                ACIContent _ (CIRcvCall st d) -> Just (st, d)
                ACIContent _ (CISndCall st d) -> Just (st, d)
                _ -> Nothing
          forM_ ended $ \(st, d) -> do
            ts <- liftIO getCurrentTime
            sendDeviceCall user ct $ \connId -> DeviceCall {dcStep = "end", dcConnId = connId, dcCallId = callId, dcInvitation = Nothing, dcMsgId = itemSharedMsgId, dcTime = ts, dcDuration = if st == CISCallEnded then Just d else Nothing, dcStatus = Just st}))

-- | While this device has a call with the contact, it does not give the conversation to another device of the user.
keepCallConnection :: Contact -> Bool -> CM ()
keepCallConnection Contact {activeConn} keep =
  unless (not devicesSupported) $ forM_ activeConn $ \Connection {agentConnId = AgentConnId acId} ->
    withAgent (\a -> liftIO $ keepConnection a acId keep) `catchAllErrors` eToView

-- The call of a contact from the device that received its invitation, and what the user did with it on another device.
receiveDeviceCall :: User -> DeviceCall -> CM ()
receiveDeviceCall user DeviceCall {dcStep, dcConnId, dcCallId, dcInvitation, dcMsgId, dcTime, dcDuration, dcStatus} = do
  cxt <- asks storeCxt
  withStore (\db -> getConnectionEntity db cxt user dcConnId) >>= \case
    -- E9c2: with the lock of the call commands (withCurrentCall'): a device that answers here while another device
    -- says that the user answered or rejected there either answers before the call stops ringing here, or finds
    -- no call; the call does not stop ringing between the check of its state and the offer.
    RcvDirectMsgConnection _ (Just ct@Contact {contactId}) -> withContactLock "currentCall" contactId $ do
      calls <- asks currentCalls
      current <- liftIO . atomically $ TM.lookup contactId calls
      let ringing = case current of
            Just call@Call {callId, callState = CallInvitationReceived {}} | callId == dcCallId -> Just call
            _ -> Nothing
          stopRinging content Call {chatItemId} = do
            withStore' $ \db -> deleteCalls db user contactId
            liftIO . atomically $ TM.delete contactId calls
            toView $ CEvtCallEnded user ct
            updateDirectChatItemView user ct chatItemId (ACIContent SMDRcv content) False False Nothing Nothing
          callItem status = createChatItem user (CDDirectRcv ct) False (CIRcvCall status 0) dcMsgId Nothing (Just dcTime)
          itemOf smId = withStore' $ \db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId smId
      case (dcStep, dcInvitation) of
        ("inv", Just CallInvitation {callType, callDhPubKey, callVRange = peerCallVRange}) -> do
          exists <- maybe (pure False) (\smId -> isRight <$> withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId smId)) dcMsgId
          ChatConfig {callVRange = callVR} <- asks config
          now <- liftIO getCurrentTime
          unless (exists || not (featureAllowed SCFCalls forContact ct)) $
            case callVR `compatibleVersion` maybe callInitialVRange fromCallVRange peerCallVRange of
              Just (Compatible callVersion)
                -- an invitation that waited for this device (it was offline), or this device has a call with the contact
                | diffUTCTime now dcTime > 60 || isJust current -> callItem CISCallMissed >>= \aci -> toView $ CEvtNewChatItems user [aci]
                | otherwise -> do
                    g <- asks random
                    dhKeyPair <- liftIO . atomically $ if encryptedCall callType then Just <$> C.generateKeyPair g else pure Nothing
                    aci <- callItem CISCallPending
                    callUUID <- UUID.toText <$> liftIO V4.nextRandom
                    let sharedKey = callMediaKey callVersion dcCallId <$> callDhPubKey <*> (snd <$> dhKeyPair)
                        callState = CallInvitationReceived {peerCallType = callType, localDhPubKey = fst <$> dhKeyPair, sharedKey, callVersion = Just callVersion}
                        call' = Call {contactId, callId = dcCallId, callUUID, chatItemId = aChatItemId aci, callState, callTs = dcTime}
                    withStore' $ \db -> createCall db user call' dcTime
                    liftIO . atomically $ TM.insert contactId call' calls
                    toView $ CEvtCallInvitation RcvCallInvitation {user, contact = ct, callType, sharedKey, callUUID, callTs = dcTime}
                    toView $ CEvtNewChatItems user [aci]
              Nothing -> pure ()
        ("taken", _) -> case ringing of
          Just call -> stopRinging (CIRcvCall CISCallAccepted 0) call
          -- E9c2: the call does not ring here (this device was offline for its invitation and shows it as missed, or
          -- the user rejected it here while another device answered): it shows that the call was answered there
          Nothing -> forM_ dcMsgId $ \smId ->
            itemOf smId >>= \case
              Right (CChatItem SMDRcv ChatItem {meta = CIMeta {itemId}, content = CIRcvCall st _})
                | st `elem` [CISCallPending, CISCallMissed, CISCallRejected] ->
                    updateDirectChatItemView user ct itemId (ACIContent SMDRcv $ CIRcvCall CISCallAccepted 0) False False Nothing Nothing
              _ -> pure ()
        -- E9c2: the call that the user started on another device
        ("out", Nothing) -> forM_ dcMsgId $ \smId ->
          whenM (isLeft <$> itemOf smId) $
            createChatItem user (CDDirectSnd ct) False (CISndCall CISCallPending 0) (Just smId) Nothing (Just dcTime) >>= \aci -> toView $ CEvtNewChatItems user [aci]
        ("rejected", _) -> forM_ ringing $ stopRinging (CIRcvCall CISCallRejected 0)
        ("end", _) -> case ringing of
          Just call -> stopRinging (CIRcvCall CISCallMissed 0) call
          -- the call that the user answered on another device ended
          Nothing -> forM_ dcMsgId $ \smId ->
            itemOf smId >>= \case
              -- E9c2: also the item of a device that was restarted in the call (connecting, in progress)
              Right (CChatItem SMDRcv ChatItem {meta = CIMeta {itemId}, content = CIRcvCall st _})
                | st `elem` [CISCallAccepted, CISCallNegotiated, CISCallProgress] -> forM_ dcDuration $ \d ->
                    updateDirectChatItemView user ct itemId (ACIContent SMDRcv $ CIRcvCall CISCallEnded d) False False Nothing Nothing
              -- E9c2: the outgoing call of another device ended there: the same status here
              Right (CChatItem SMDSnd ChatItem {meta = CIMeta {itemId}, content = CISndCall st _})
                | not (callComplete st) ->
                    updateDirectChatItemView user ct itemId (ACIContent SMDSnd $ CISndCall (fromMaybe CISCallEnded dcStatus) (fromMaybe 0 dcDuration)) False False Nothing Nothing
              _ -> pure ()
        _ -> pure ()
    _ -> pure ()

-- | Tells the other devices of the profile that this device has the connections (see DCMHolds).
tellHolds :: User -> [AgentConnId] -> CM ()
tellHolds user acIds = unless (null acIds) $ do
  devices <- withStore' (`getActiveUserDevices` user)
  forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMHolds acIds) `catchAllErrors` \_ -> pure ()

-- | All that this device has, for the devices that do not know it yet (a device that was added, a device with a
-- version that did not record it).
tellAllHolds :: User -> CM ()
tellAllHolds user = withStore' (`getUserConnsHeld` user) >>= mapM_ (tellHolds user) . chunksOf 200
  where
    chunksOf n xs = if null xs then [] else take n xs : chunksOf n (drop n xs)

-- | The agent says that this device got the connection of the contact, or gave it.
contactLeaseChanged :: User -> Contact -> Bool -> CM ()
contactLeaseChanged user ct@Contact {activeConn} held = do
  forM_ activeConn $ \Connection {agentConnId} -> do
    leaseMoved agentConnId >> withStore' (\db -> setConnHeld db agentConnId held)
    -- the idle time of a conversation that this device got starts when it gets it (R-IDLE)
    when held $ connsUsed [agentConnId]
    when held $ tellHolds user [agentConnId]
  toView $ CEvtContactLease user ct held
  -- not in the thread that processes the messages from the agent: sending takes the lock of the contact;
  -- a connection taken by force: after the encryption is agreed again (the agent refuses to send before)
  when held . void . forkIO $ (mapM_ (\Connection {agentConnId} -> waitForcedSync agentConnId) activeConn >> sendPendingMessages user ct) `catchAllErrors` eToView

-- | Another client subscribed to the connection of the contact. When it is the device of the user
-- that this device gave the conversation to, there is nothing to tell the user.
contactSubscriptionEnded :: User -> Contact -> CM ()
contactSubscriptionEnded user ct@Contact {activeConn} =
  whenM (maybe (pure True) (\Connection {agentConnId} -> connStillHeld user agentConnId) activeConn) $
    toView $ CEvtContactAnotherClient user ct

-- | This device has the connection, also a moment after the end of its subscription: the event of the agent that
-- says that the connection was given to another device can be processed after the end of the subscription.
-- The end of the subscription that this device had before it gave the connection can also come when it takes
-- the connection again: an end in the 10 seconds after the connection moved is not reported.
-- TODO check in the agent that this is the end of the old subscription, and do not send the event for it.
connStillHeld :: User -> AgentConnId -> CM Bool
connStillHeld user acId =
  ifM (not <$> held) (pure False) $
    -- a profile without devices is not delayed by the devices of another profile
    ifM (if devicesSupported then null <$> withStore' (`getDevices` user) else pure True) (pure True) $ do
      liftIO $ threadDelay 1500000
      ts <- liftIO getCurrentTime
      moved <- M.lookup acId <$> liftIO (readTVarIO deviceLeaseTimes)
      if maybe False (\t -> diffUTCTime ts t < 10) moved then pure False else held
  where
    held = withStore' (`getConnHeld` acId)

-- When the connections moved between the devices of the user (in this run of the app).
deviceLeaseTimes :: TVar (M.Map AgentConnId UTCTime)
deviceLeaseTimes = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceLeaseTimes #-}

leaseMoved :: AgentConnId -> CM ()
leaseMoved acId = liftIO $ getCurrentTime >>= \ts -> atomically $ modifyTVar' deviceLeaseTimes $ M.insert acId ts

-- | Gives the messages that this device sent to the contact to the other devices of the user.
mirrorSndItems :: User -> Contact -> [ChatItem 'CTDirect 'MDSnd] -> CM ()
mirrorSndItems user ct cis = mirrorItems user ct [(True, itemSharedMsgId, mc, itemTs, directQuote <$> quotedItem, itemTimed, sortTs) | ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, createdAt = sortTs}, content = CISndMsgContent mc, quotedItem} <- cis]

timedTtl :: Maybe CITimed -> Maybe Int
timedTtl = fmap (\CITimed {ttl} -> ttl)

timedDeleteAt :: Maybe CITimed -> Maybe UTCTime
timedDeleteAt t = t >>= \CITimed {deleteAt} -> deleteAt

directQuote :: CIQuote 'CTDirect -> DeviceQuote
directQuote CIQuote {chatDir, sharedMsgId, sentAt, content} =
  DeviceQuote {quoteMsgId = sharedMsgId, quoteSentAt = sentAt, quoteContent = content, quoteSent = case chatDir of CIQDirectSnd -> True; CIQDirectRcv -> False, quoteMemberId = Nothing}

groupQuote :: CIQuote 'CTGroup -> DeviceQuote
groupQuote CIQuote {chatDir, sharedMsgId, sentAt, content} =
  let (quoteSent, quoteMemberId) = case chatDir of
        CIQGroupSnd -> (True, Nothing)
        CIQGroupRcv m -> (False, (\GroupMember {memberId} -> memberId) <$> m)
   in DeviceQuote {quoteMsgId = sharedMsgId, quoteSentAt = sentAt, quoteContent = content, quoteSent, quoteMemberId}

-- | The message of the contact is on this device already: another device of the user received it and gave it,
-- and did not acknowledge it to the router before this device got the conversation.
-- | The message of a member is on this device already: another device of the user gave it.
deviceGroupItemExists :: User -> GroupInfo -> Maybe GroupMember -> Maybe SharedMsgId -> CM Bool
deviceGroupItemExists user gInfo m_ smId_ = case (m_, smId_) of
  (Just GroupMember {groupMemberId}, Just smId) -> do
    devices <- withStore' (`getActiveUserDevices` user)
    if null devices
      then pure False
      else isRight <$> withStore' (\db -> runExceptT $ getGroupChatItemBySharedMsgId db user gInfo (Just groupMemberId) smId)
  _ -> pure False

-- | The time of a message that the contact sent, for its item. The time of the router is in whole seconds: the
-- devices of the user get the messages of one second from the contact and from each other, in any order, and
-- would show them in different orders. With other devices the number of the message in the messages that the
-- contact sent (of the agent) is the millionths of the second, on the device that receives the message and, with
-- its copy, on the others. A profile without other devices keeps the time of the router.
deviceRcvItemTs :: User -> MsgMeta -> CM UTCTime
deviceRcvItemTs user MsgMeta {broker = (_, brokerTs), sndMsgId} = do
  devices <- if devicesSupported then withStore' (`getActiveUserDevices` user) else pure []
  pure $ if null devices then brokerTs else addUTCTime (fromIntegral (sndMsgId `mod` 1000000) / 1000000) brokerTs

-- | The message of the contact is on this device already, and is not received again: another device received it
-- and gave it, or this device received it and stopped before it acknowledged it, and the router gives it again. In
-- the second case the stop can have come while the item was given to the other devices (mirrorItems: one
-- transaction for each device): some devices did not get it, and nothing gives it to them later (E9d3: seed 13 of
-- the random schedules, a message on two of four devices). So the item of this device is given to the other
-- devices again; a device that has it does not keep it twice (receiveDeviceItem).
deviceItemExists :: User -> Contact -> Maybe SharedMsgId -> CM Bool
deviceItemExists user ct@Contact {contactId} = \case
  Nothing -> pure False
  Just smId -> do
    devices <- withStore' (`getActiveUserDevices` user)
    if null devices
      then pure False
      else
        withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId smId) >>= \case
          Left _ -> pure False
          Right (CChatItem SMDRcv ci) -> True <$ mirrorRcvItem user ct ci
          Right _ -> pure True

-- | Gives the message that this device received from the contact to the other devices of the user.
mirrorRcvItem :: User -> Contact -> ChatItem 'CTDirect 'MDRcv -> CM ()
mirrorRcvItem user ct ci@ChatItem {meta = CIMeta {itemSharedMsgId = msgId}} = applyPendingChanges user msgId >> mirrorItems user ct [(False, itemSharedMsgId, mc, itemTs, directQuote <$> quotedItem, itemTimed, sortTs) | ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, createdAt = sortTs}, content = CIRcvMsgContent mc, quotedItem} <- [ci]]

-- Not given yet: files, delivery statuses, timed messages.
-- A message that does not fit a device message is not given (the error is shown).
mirrorItems :: User -> Contact -> [(Bool, Maybe SharedMsgId, MsgContent, UTCTime, Maybe DeviceQuote, Maybe CITimed, UTCTime)] -> CM ()
mirrorItems user Contact {activeConn} items = forM_ activeConn $ \Connection {agentConnId = itemConnId} ->
  unless (null items) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
      forM_ items $ \(itemSent, itemMsgId, itemContent, itemTime, itemQuote, timed, sortTs) ->
        sendDeviceChatMsg acId (DCMItem DeviceItem {itemConnId, itemSent, itemMsgId, itemContent, itemTime, itemQuote, itemTtl = timedTtl timed, itemDeleteAt = timedDeleteAt timed, itemSortTs = Just sortTs, itemFile = Nothing}) `catchAllErrors` eToView

-- | E9d4. Before the items of these messages are saved: a record that they are to be given to the other devices.
-- The copies are kept in one transaction for each device (sendDeviceChatMsg): a chat that stops between them leaves
-- some devices without the item. A message of the contact comes again then (deviceItemExists), but a message that the
-- user sent does not, and a message of a group that comes again stops at SEDuplicateGroupMessage. The record is
-- deleted when the copies for all devices were kept (unmarkMirrors); what a chat that was stopped left is given again
-- when the chat starts (redoMirrors). Nothing is written for a profile without other devices.
markMirrors :: User -> MirrorKey -> [SharedMsgId] -> CM [Int64]
markMirrors user key = markMirrors_ user key . map Just

-- | The same for the description of a received file (mirrorRcvFileDescr), before its last part is saved.
markFileMirror :: User -> Int64 -> CM [Int64]
markFileMirror user fileId = markMirrors_ user (MKFile fileId) [Nothing]

markMirrors_ :: User -> MirrorKey -> [Maybe SharedMsgId] -> CM [Int64]
markMirrors_ user key msgIds
  | not devicesSupported || null msgIds = pure []
  | otherwise = (`catchAllErrors` \e -> eToView e $> []) $ do
      devices <- withStore' (`getActiveUserDevices` user)
      if null devices
        then pure []
        else do
          ts <- liftIO getCurrentTime
          withStore' $ \db -> mapM (\smId_ -> createMirrorPending db user key smId_ ts) msgIds

unmarkMirrors :: [Int64] -> CM ()
unmarkMirrors mirrorIds = unless (null mirrorIds) $ withStore' (\db -> mapM_ (deleteMirrorPending db) mirrorIds) `catchAllErrors` eToView

-- | When the chat starts: what a chat that was stopped did not give to all the other devices (see markMirrors) is
-- given to all of them again; a device that has it does not keep it twice (receiveDeviceItem, receiveDeviceGroupItem,
-- receiveDeviceFile). A record without its item (the chat stopped before the item was saved) is deleted. The records
-- that this run writes are not taken: the threads that wrote them delete them.
redoMirrors :: User -> CM ()
redoMirrors user = do
  startTs <- liftIO getCurrentTime
  cxt <- asks storeCxt
  mirrors <- withStore' $ \db -> getMirrorsPending db user startTs
  forM_ mirrors $ \(mirrorId, key, smId_) -> do
    redoMirror cxt key smId_ `catchAllErrors` eToView
    withStore' (`deleteMirrorPending` mirrorId)
  where
    redoMirror :: StoreCxt -> MirrorKey -> Maybe SharedMsgId -> CM ()
    redoMirror cxt key smId_ = case (key, smId_) of
      (MKContact ctId, Just smId) -> do
        ct <- withStore $ \db -> getContact db cxt user ctId
        withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user ctId smId) >>= \case
          Right (CChatItem SMDSnd ci) -> mirrorSndItems user ct [ci]
          _ -> pure ()
      (MKGroup gId gmId_, Just smId) -> do
        gInfo <- withStore $ \db -> getGroupInfo db cxt user gId
        withStore' (\db -> runExceptT $ getGroupChatItemBySharedMsgId db user gInfo gmId_ smId) >>= \case
          Right (CChatItem SMDSnd ci) -> mirrorGroupSndItems user gInfo [ci]
          Right (CChatItem SMDRcv ci@ChatItem {chatDir = CIGroupRcv m}) -> mirrorGroupRcvItem user gInfo m ci
          _ -> pure ()
      (MKFile fileId, _) -> do
        aci <- withStore $ \db -> getChatItemByFileId db cxt user fileId
        rft@RcvFileTransfer {xftpRcvFile} <- withStore $ \db -> getRcvFileTransfer db user fileId
        forM_ xftpRcvFile $ \XFTPRcvFile {rcvFileDescription} -> mirrorRcvFileDescr user aci rft rcvFileDescription
      _ -> pure ()

-- | Gives the new contact of the profile to the other devices of the user.
syncDeviceContact :: User -> Contact -> CM ()
syncDeviceContact user ct = deviceContactOf user ct >>= mapM_ (\c -> do
  devices <- withStore' (`getActiveUserDevices` user)
  forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMContact c) `catchAllErrors` eToView)

-- | A message for another device of the user.
--
-- For a device that numbers and acknowledges (see DCMAck) the message is kept with the next number for the device,
-- and the agent gets the messages within the window after the last number that the device acknowledged. A device
-- that is offline has a window of messages in its queue on the router at most (a router keeps 128 messages of a
-- queue, the grants and the requests of the agent are in the same queue), for as long as it is offline: this is
-- the usual state of a device that the user does not use every day, not a fault. The rest waits here.
sendDeviceChatMsg :: ConnId -> DeviceChatMsg -> CM ()
sendDeviceChatMsg acId msg
  | direct = sendNow
  | otherwise =
      withStore' (\db -> getDeviceFlow db (AgentConnId acId)) >>= \case
        Just (dId, True) -> do
          window <- windowSetting
          -- what is of no use later is not kept for a device that is behind: it gets the state when it is back
          skip <- if momentary then withStore' (\db -> outboxBehind db dId window) else pure False
          -- nothing is kept for a device that is to be rebuilt: it gets the state of the profile then (see capOutbox)
          toRebuild <- withStore' (`deviceToRebuild` dId)
          -- The message is kept at once, and given to the agent after that (encryption takes time): a message
          -- for all devices is kept for all of them in a moment. When the chat stopped between the devices, some
          -- devices did not get the message at all (the random schedules of the tests found it). What is kept
          -- and not given is given when the chat starts (helloDevices).
          unless (skip || toRebuild) $ do
            -- without the lock: a thread that gives messages to the agent has it for long, and the number is
            -- given in a transaction of the database
            void $ withStore' $ \db -> outboxAdd db dId (encodeDeviceMsg msg)
            capped <- capOutbox dId `catchAllErrors` \_ -> pure False
            unless capped $ void . forkIO $ withOutboxLock acId (giveOutbox dId acId) `catchAllErrors` \_ -> pure ()
        _ -> sendNow
  where
    sendNow = void $ withAgent $ \a -> sendDeviceMessage a acId MsgFlags {notification = False} $ encodeDeviceMsg msg
    -- not numbered: the acknowledgements, and what ends the connection between the devices
    direct = case msg of
      DCMAck {} -> True
      DCMBundle _ -> True
      DCMBundleRcv {} -> True
      -- the rebuild (see DeviceReset): the numbers of the device are what it is about
      DCMCaps _ -> True
      DCMReset _ -> True
      DCMResetOk _ -> True
      DCMResetDone _ -> True
      DCMRebuildReq -> True
      DCMRemoved -> True
      DCMAbandoned _ -> True
      DCMVerified -> True
      DCMIntro DeviceIntro {introStep = "left"} -> True
      -- before "left", in its stream: a numbered message could come after it
      DCMGave _ -> True
      _ -> False
    momentary = case msg of
      DCMCall _ -> True
      DCMHolds _ -> True
      _ -> False

-- | Gives the agent the messages of the device that are within the window. With the lock (withOutboxLock).
giveOutbox :: Int64 -> ConnId -> CM ()
giveOutbox dId acId = unlessM (copyHeld acId) $ do
  window <- windowSetting
  msgs <- withStore' $ \db -> outboxToHand db dId window
  forM_ msgs $ \(n, body) -> do
    (mId, _) <- withAgent $ \a -> sendDeviceMessage a acId MsgFlags {notification = False} $ "Q" <> B.pack (show n) <> " " <> body
    withStore' $ \db -> outboxHanded db dId n mId

-- The number of messages for a device that are not acknowledged and are given to the agent: deviceWindow of the
-- configuration of the client (48), or what was set for the client while it runs (`/_device window`, for the
-- tests only). A router keeps 128 messages of a queue.
windowSetting :: CM Int
windowSetting = asks (deviceWindow . config) >>= bundleSetting deviceWindowSet

-- What was set for the clients (clientKey) while they run, see bundleSetting.
deviceWindowSet :: TVar (M.Map String Int)
deviceWindowSet = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceWindowSet #-}

-- For the tests, and `/_device window`: Nothing is the value of the configuration of the client.
setDeviceWindow :: ChatController -> Maybe Int -> IO ()
setDeviceWindow = setBundleSetting deviceWindowSet

-- The cap on the numbered messages that wait for a device, for a client (clientKey) when a test set it; 0 is no
-- cap. Without a setting: 5000 (Kacper, 2026-12-26), for a device away for more than an hour (deviceOutboxAway). Only a device that said that it takes a reset (DCMCaps) is capped: it is rebuilt when it is back (see
-- DeviceReset). A device with an earlier version keeps the outbox without a limit.
deviceOutboxCap :: TVar (M.Map String Int)
deviceOutboxCap = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceOutboxCap #-}

-- For the tests: Nothing is the value without a setting.
setDeviceOutboxCap :: ChatController -> Maybe Int -> IO ()
setDeviceOutboxCap = setBundleSetting deviceOutboxCap

-- A device that sent nothing for this time is away: the cap counts what waits for it. A device that is here is
-- not over the cap by the number of its messages (the copy of a large profile is more than the cap).
deviceOutboxAway :: NominalDiffTime
deviceOutboxAway = 3600

-- The routers keep a message for 21 days: a device whose first waiting message is older was away for longer, and
-- lost what the agent had for it at its router. It is over the cap whatever the number.
deviceOutboxMaxAge :: NominalDiffTime
deviceOutboxMaxAge = 21 * 86400

-- | After a message was kept for the device: when the device is over the cap (see outboxCap), what waits for it is
-- dropped and the device is marked "to rebuild"; True then. The bundles that this device made for it are ended:
-- their messages are not wanted any more. The messages that the agent has already are not taken back. From here
-- no numbered message is kept for the device (sendDeviceChatMsg); the messages without a number (the
-- acknowledgements, the notices of the main device, the removal) go as before, and a removal of the device wins:
-- the mark goes with its record. When the device is back it is rebuilt (sendDeviceReset).
capOutbox :: Int64 -> CM Bool
capOutbox dId = do
  cap <- bundleSetting deviceOutboxCap 5000
  if cap <= 0
    then pure False
    else do
      ts <- liftIO getCurrentTime
      capped <- withStore' $ \db -> outboxCap db dId cap (addUTCTime (negate deviceOutboxAway) ts) (addUTCTime (negate deviceOutboxMaxAge) ts)
      when capped $ do
        logWarn $ "device: more waits for device " <> T.pack (show dId) <> " than is kept, it is to be rebuilt"
        (user, _) <- withStore $ \db -> getDeviceUser db dId
        endAckedSndBundles user dId maxBound `catchAllErrors` \_ -> pure ()
      pure capped

-- E9x, increment 5: the rebuild of a device that was capped (see outboxCap). The states of a device on a sending
-- device: not marked; marked (outboxCap: nothing numbered is kept for it); reset sent (sendDeviceReset: the device is
-- back, and its acknowledgements are not taken until it answers). The device that is rebuilt takes the reset once
-- for an epoch (receiveDeviceReset), and answers; then the numbers start again from 1 (deviceResetOk), and the main
-- device sends the copy of the profile with the contacts and groups that the user deleted (DCMTombstones). The
-- device that is rebuilt deletes those (deleteTombstoned), never what is only missing from the copy, and fills the
-- gap of every conversation:
-- the messages between what it had before and the oldest message of the copy, by the pages of the history (E9h)
-- from its main device, until a page has a message that it had (askNextGap). A device with an earlier version says
-- nothing of the reset (DCMCaps), is never capped, and never gets one.

-- For the tests: clients (clientKey) that do what a version before the rebuild does: they do not say that they take
-- a reset, so no device caps what waits for them.
deviceCapsOff :: TVar (S.Set String)
deviceCapsOff = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceCapsOff #-}

-- For the tests: clients that send no reset while this is set: a device that they marked stays marked when it is
-- back (and is rebuilt on its next acknowledgement after this is cleared).
deviceResetHold :: TVar (S.Set String)
deviceResetHold = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceResetHold #-}

-- For the tests: clients that do not send the answers to a reset while this is set (they are lost).
deviceDropResetOk :: TVar (S.Set String)
deviceDropResetOk = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceDropResetOk #-}

setDeviceDropResetOk :: ChatController -> Bool -> IO ()
setDeviceDropResetOk = setClientFlag deviceDropResetOk

-- For the tests: clients that, 3 seconds after they answered a reset, send the acknowledgement of the numbers before
-- the reset, with the epoch before it: what a thread that read the number before the reset sends (see ackDevice).
deviceStaleAck :: TVar (S.Set String)
deviceStaleAck = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceStaleAck #-}

-- For the tests (E9x5b): the clients (clientKey) that note the messages of the devices that name a contact with this
-- name, or after which the profile has more or fewer contacts with it (not deleted): the time, the kind of the
-- message, the device that sent it, its number, and whether it came as a message or in a bundle. At most 50, in
-- the order they came. A contact that comes otherwise (not with a message of a device) is not noted.
deviceMsgWatch :: TVar (M.Map String (Text, [Text]))
deviceMsgWatch = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceMsgWatch #-}

-- Nothing: no more notes, and the notes are forgotten.
setDeviceMsgWatch :: ChatController -> Maybe Text -> IO ()
#if defined(dbPostgres)
setDeviceMsgWatch _ _ = pure ()
#else
setDeviceMsgWatch ChatController {chatStore = DBStore {dbFilePath}} name_ = atomically $ modifyTVar' deviceMsgWatch $ M.alter (const $ (\name -> (name, [])) <$> name_) dbFilePath
#endif

getDeviceMsgWatch :: ChatController -> IO [Text]
#if defined(dbPostgres)
getDeviceMsgWatch _ = pure []
#else
getDeviceMsgWatch ChatController {chatStore = DBStore {dbFilePath}} = maybe [] (reverse . snd) . M.lookup dbFilePath <$> readTVarIO deviceMsgWatch
#endif

watchDeviceMsg :: User -> Int64 -> Bool -> Maybe Int64 -> Either String DeviceChatMsg -> CM () -> CM ()
watchDeviceMsg user dId fromAgent seq_ msg_ process = do
  ck <- clientKey
  liftIO (M.lookup ck <$> readTVarIO deviceMsgWatch) >>= \case
    Nothing -> process
    Just (name, _) -> do
      let named = withStore' $ \db -> countContactsNamed db user name
          quoted = B.concat ["\"", encodeUtf8 name, "\""]
          mentions = either (const False) (B.isInfixOf quoted . LB.toStrict . J.encode) msg_
      had <- named
      r <- tryAllErrors process
      has <- named
      when (mentions || had /= has) $ do
        ts <- liftIO getCurrentTime
        let note = T.pack $ show ts <> " " <> either (const "undecoded") (T.unpack . deviceChatMsgTag) msg_ <> " from device " <> show dId <> " number " <> maybe "-" show seq_ <> (if fromAgent then " (message)" else " (bundle)") <> " names it " <> show mentions <> ", contacts " <> show had <> " -> " <> show has
        liftIO $ atomically $ modifyTVar' deviceMsgWatch $ M.adjust (\(n, notes) -> (n, if length notes < 50 then note : notes else notes)) ck
      either throwError pure r

setClientFlag :: TVar (S.Set String) -> ChatController -> Bool -> IO ()
#if defined(dbPostgres)
setClientFlag _ _ _ = pure ()
#else
setClientFlag flags ChatController {chatStore = DBStore {dbFilePath}} flagOn = atomically $ modifyTVar' flags $ (if flagOn then S.insert else S.delete) dbFilePath
#endif

setDeviceCapsOff :: ChatController -> Bool -> IO ()
setDeviceCapsOff = setClientFlag deviceCapsOff

setDeviceResetHold :: ChatController -> Bool -> IO ()
setDeviceResetHold = setClientFlag deviceResetHold

setDeviceStaleAck :: ChatController -> Bool -> IO ()
setDeviceStaleAck = setClientFlag deviceStaleAck

clientFlag :: TVar (S.Set String) -> CM Bool
clientFlag flags = S.member <$> clientKey <*> liftIO (readTVarIO flags)

resetHeldForTest :: CM Bool
resetHeldForTest = clientFlag deviceResetHold

-- | Says to the device that this device takes a reset (see DeviceCaps).
sendDeviceCaps :: ConnId -> CM ()
sendDeviceCaps acId = unlessM (clientFlag deviceCapsOff) $ sendDeviceChatMsg acId $ DCMCaps DeviceCaps {capsReset = Just True}

-- | The device that is marked is back (its acknowledgement came): it gets the reset (see DeviceReset), on every
-- acknowledgement until it answers, with the same epoch (one answer that is lost would leave it marked for ever).
-- The epoch is made in the transaction that records that the reset is sent (deviceResetEpoch).
sendDeviceReset :: Device -> CM ()
sendDeviceReset Device {deviceId = dId, agentConnId = AgentConnId acId} = do
  resetEp <- withStore' (`deviceResetEpoch` dId)
  logWarn $ "device: device " <> T.pack (show dId) <> " is back and is rebuilt, reset " <> T.pack (show resetEp)
  sendDeviceChatMsg acId $ DCMReset DeviceReset {resetEpoch = resetEp}

-- | A reset of the device (see DeviceReset): taken once for an epoch. This device forgets the numbers that it had
-- from the device (and the acknowledgement that it was about to send), stops its downloads from it (all of them: a
-- download that ended is applied in the thread that processes this message, so none is being applied now), and
-- answers; for the epoch that it took already it only answers again.
receiveDeviceReset :: User -> Device -> DeviceReset -> CM ()
receiveDeviceReset _user Device {deviceId = dId, agentConnId = AgentConnId acId} DeviceReset {resetEpoch} = do
  (oldRcv, tookReset) <- withStore' $ \db -> do
    oldRcv <- getDeviceRcvSeqEpoch db dId
    tookReset <- acceptDeviceReset db dId resetEpoch False
    pure (oldRcv, tookReset)
  when tookReset $ do
    logWarn $ "device: device " <> T.pack (show dId) <> " starts its numbers again, reset " <> T.pack (show resetEpoch)
    endOvertakenRcvBundles dId maxBound `catchAllErrors` \_ -> pure ()
    liftIO $ atomically $ modifyTVar' deviceAcksDue $ M.delete acId
  (_, rcvEp) <- withStore' (`getDeviceRcvSeqEpoch` dId)
  when (rcvEp == resetEpoch) $
    ifM
      (dropResetOkForTest)
      (logWarn "device: the answer to the reset is not sent (set by a test)")
      $ do
        sendDeviceChatMsg acId $ DCMResetOk resetEpoch
        when tookReset $ whenM (clientFlag deviceStaleAck) $ do
          let (oldN, oldEp) = oldRcv
          void . forkIO $ (liftIO (threadDelay 3000000) >> sendDeviceChatMsg acId (DCMAck oldN False oldEp)) `catchAllErrors` \_ -> pure ()
  where
    dropResetOkForTest = do
      ck <- clientKey
      S.member ck <$> liftIO (readTVarIO deviceDropResetOk)

-- | The device answered the reset (see DeviceReset): only the answer of the current epoch is taken. The numbers for
-- it start again from 1, the mark is cleared, and the bundles of the numbers before are ended (none should be left:
-- they were ended at the mark). This device says what comes now (DCMResetDone, before any numbered message), decided
-- now: the main device sends the copy of the profile (as for a new device, with the list of the conversations:
-- sendProfileCopy); another device only gives what it has for the device from now, and the device asks it for the
-- gaps.
-- E9g4: the grants that this device gave to the device before are behind it in its queue, so the device read them:
-- they are not counted against it any more (giveRoom).
deviceResetOk :: User -> Device -> Int64 -> CM ()
deviceResetOk user device@Device {deviceId = dId, agentConnId = AgentConnId acId} resetEp = do
  -- E8, F27 (C2/C4): under the lock of the outbox of the device, so that no numbered message that another thread
  -- made after the mark was cleared is given to the agent before DCMResetDone (giveOutbox takes the lock)
  ended_ <- withOutboxLock acId $ do
    wasEnded <- withStore' $ \db -> endDeviceReset db dId resetEp
    if not wasEnded
      then pure Nothing
      else do
        (meMain, mainSeq) <- withStore' $ \db -> do
          meMain <- isNothing <$> getMainDevice db user
          (mainSeq, _) <- getMainVersion db user
          pure (meMain, mainSeq)
        sendDeviceChatMsg acId $ DCMResetDone DeviceResetDone {doneEpoch = resetEp, doneCopy = meMain, doneMainSeq = if meMain then Just mainSeq else Nothing}
        pure $ Just meMain
  forM_ ended_ $ \meMain -> do
    endAckedSndBundles user dId maxBound `catchAllErrors` \_ -> pure ()
    liftIO $ atomically $ modifyTVar' deviceGivenUnanswered $ M.delete acId
    logWarn $ "device: device " <> T.pack (show dId) <> " answered reset " <> T.pack (show resetEp) <> (if meMain then ", the copy is sent" else "")
    -- not in the thread that processes the messages of the agent (see withCopyBundle)
    void . forkIO $
      ( if meMain
          then withCopyBundle user device (sendProfileCopy user True device)
          else do
            -- 5f: the device is the main device of this device: it gets what this device made while it was marked
            whenM (withStore' $ \db -> (== Just dId) <$> getMainDevice db user) $ sendMadeHere user device
            withOutboxLock acId (giveOutbox dId acId)
      )
        `catchAllErrors` eToView

-- | E9x, 5f: this device reset its main device (it had marked it), and the main device gets no copy then: the
-- contacts and the groups of the profile that were made in the time that the devices keep what waits for a device
-- (21 days; the mirror of the tombstones), with the last messages of the contacts, go to it as a contact or a group
-- that the user makes goes to the other devices (DCMContact, as syncDeviceContact, with the history as in the copy;
-- DCMGroup and DCMGroupMember, as syncDeviceGroupState). Numbered, after DCMResetDone, one message for each: a
-- contact or a group that the main device has already only updates its records there (4d).
sendMadeHere :: User -> Device -> CM ()
sendMadeHere user Device {agentConnId = AgentConnId acId} = do
  cxt <- asks storeCxt
  ts <- liftIO getCurrentTime
  let since = addUTCTime (negate deviceOutboxMaxAge) ts
  contacts <- withStore' $ \db -> getUserContacts db cxt user
  let recent = [ct | ct@Contact {createdAt = madeAt} <- contacts, madeAt >= since]
  forM_ recent $ \ct ->
    (deviceContactOf user ct >>= mapM_ (\c -> sendDeviceChatMsg acId (DCMContact c) >> sendContactHistory user acId cxt ct c)) `catchAllErrors` eToView
  groupIds <- withStore' $ \db -> getProfileGroupsSince db user since
  forM_ groupIds $ \gId ->
    ( withStore' (\db -> exportDeviceGroups db user (Just gId))
        >>= mapM_ (\(g, ms) -> sendDeviceChatMsg acId (DCMGroup g) >> mapM_ (sendDeviceChatMsg acId . DCMGroupMember) ms)
    )
      `catchAllErrors` eToView
  logWarn $ "device: " <> T.pack (show $ length recent) <> " contacts and " <> T.pack (show $ length groupIds) <> " groups made here are given to the main device after its reset"

-- | What comes after the reset of the device (see DeviceResetDone). The copy of the profile is taken when the device
-- is the main device here, at the version that it says or a later one: this device keeps the oldest message of each
-- conversation of the copy then (rcv_copy), and asks for the gaps when the copy ends. Without the copy it asks the
-- device for the gaps of its conversations now, from their last messages.
receiveResetDone :: User -> Device -> DeviceResetDone -> CM ()
receiveResetDone user Device {deviceId = dId} DeviceResetDone {doneEpoch, doneCopy, doneMainSeq} = do
  (rcvEp, current, (haveSeq, _)) <- withStore' $ \db -> (,,) <$> (snd <$> getDeviceRcvSeqEpoch db dId) <*> getMainDevice db user <*> getMainVersion db user
  when (rcvEp == doneEpoch) $ do
    let copyFromMain = doneCopy && current == Just dId && maybe False (haveSeq <=) doneMainSeq
    if copyFromMain
      then withStore' $ \db -> setDeviceRcvCopy db dId True >> clearDeviceGaps db user >> setRebuildWanted db user False
      else do
        withStore' $ \db -> addChatGaps db user dId
        askNextGap user `catchAllErrors` eToView
        -- E8, F25 (completeness): what a device that is not the main device dropped for this device and that is not
        -- in the history (a conversation that it deleted, a setting) comes in the copy of the main device only
        when (isJust current && current /= Just dId) $ wantMainRebuild user

-- | This device asks its main device to rebuild it (DCMRebuildReq), and keeps that it does until it takes a copy
-- from its main device (E8, F27): the request is sent again when the chat starts and when the main device changes
-- (a main device that stopped being it before it answered ignores it).
wantMainRebuild :: User -> CM ()
wantMainRebuild user = do
  withStore' $ \db -> setRebuildWanted db user True
  askMainRebuild user

askMainRebuild :: User -> CM ()
askMainRebuild user =
  (`catchAllErrors` eToView) $
    whenM (withStore' (`getRebuildWanted` user)) $
      -- not while the main device is not known here (-1, see getMainDevice): it is asked when it is known
      withStore' (`getMainDevice` user) >>= mapM_ (\mainId -> do
        Device {deviceStatus, agentConnId = AgentConnId mainAcId} <- withStore $ \db -> getDevice db user mainId
        when (deviceStatus == DSActive) $ do
          logWarn $ "device: this device asks its main device " <> T.pack (show mainId) <> " to rebuild it"
          sendDeviceChatMsg mainAcId DCMRebuildReq) . mfilter (> 0)

-- | A device of the profile asks to be rebuilt by this device (DCMRebuildReq): taken only on the main device. It is
-- marked as by the cap (the bundles for it ended), and gets the reset.
receiveRebuildReq :: User -> Device -> CM ()
receiveRebuildReq user device@Device {deviceId = dId} = do
  meMain <- withStore' $ \db -> isNothing <$> getMainDevice db user
  when meMain $ do
    marked <- withStore' (`markDeviceRebuild` dId)
    when marked $ do
      logWarn $ "device: device " <> T.pack (show dId) <> " asked to be rebuilt"
      endAckedSndBundles user dId maxBound `catchAllErrors` \_ -> pure ()
      -- the device is here (its message came): the reset goes now, and again on its acknowledgements
      unlessM resetHeldForTest $ sendDeviceReset device

-- | A contact or a group of the profile was deleted (by the user on this device, or as the user did on another
-- device): kept for the copy of a rebuild (see DeviceTombstones) for the time that the devices keep what waits for a
-- device. Not for a deletion of the messages only.
noteTombstone :: User -> DeviceAction -> CM ()
noteTombstone user DeviceAction {actConnId, actGroup, actKind, actParams}
  | actKind == "delete" && actParams /= J.String "messages" && (isJust actConnId || isJust actGroup) = (`catchAllErrors` \_ -> pure ()) $ do
      ts <- liftIO getCurrentTime
      withStore' $ \db -> addTombstone db user actConnId actGroup ts (addUTCTime (negate deviceOutboxMaxAge) ts)
  | otherwise = pure ()

-- The number of the conversations of a kind in one message of the tombstones (see DeviceTombstones): a connection
-- id is 32 characters or so, a message stays under the size of a message between the devices.
deviceTombstonesPart :: Int
deviceTombstonesPart = 100

-- | The tombstones of the profile, in parts, for the copy of a rebuild (see DeviceTombstones).
profileTombstones :: User -> CM [DeviceTombstones]
profileTombstones user = do
  ts <- liftIO getCurrentTime
  (conns, groups) <- withStore' $ \db -> getTombstones db user (addUTCTime (negate deviceOutboxMaxAge) ts)
  let chunks xs = takeWhile (not . null) [take deviceTombstonesPart $ drop (i * deviceTombstonesPart) xs | i <- [0 ..]]
  pure $
    [DeviceTombstones {tombConns = c, tombGroups = []} | c <- chunks conns]
      <> [DeviceTombstones {tombConns = [], tombGroups = g} | g <- chunks groups]

-- | The contacts and the groups that the user deleted while this device was away (DeviceTombstones, in the copy of a
-- rebuild) are deleted here, as when the user deletes them on another device (the action "delete", see
-- applyDeviceAction), when this device does not have their connections. A contact or a group that is not named is
-- never deleted, also when the copy does not have it.
deleteTombstoned :: User -> DeviceTombstones -> CM ()
deleteTombstoned user DeviceTombstones {tombConns, tombGroups} = do
  (conns, groups) <- withStore' $ \db -> do
    conns <- filterM (\c -> (&&) <$> (isJust <$> getContactIdByConn db user c) <*> (not <$> getConnHeld db c)) tombConns
    groups <- filterM (\k -> localGroupId db user k >>= maybe (pure False) (fmap not . groupHeldHere db)) tombGroups
    pure (conns, groups)
  unless (null conns && null groups) $
    logWarn $ "device: the rebuild deletes " <> T.pack (show $ length conns) <> " contacts and " <> T.pack (show $ length groups) <> " groups that the user deleted"
  forM_ conns $ \c -> deleteNamed (Just c) Nothing
  forM_ groups $ \k -> deleteNamed Nothing (Just k)
  where
    deleteNamed actConnId actGroup = receiveDeviceAction user DeviceAction {actConnId, actGroup, actKind = "delete", actParams = J.String "full", actTime = Nothing} `catchAllErrors` eToView

-- | A message of the copy of a rebuild: the gap of its conversation is before the oldest of them (see askNextGap).
noteCopiedItem :: User -> Int64 -> DeviceItem -> CM ()
noteCopiedItem user dId DeviceItem {itemConnId, itemMsgId, itemTime} =
  forM_ itemMsgId $ \msgId -> whenM (withStore' (`getDeviceRcvCopy` dId)) $
    withStore' $ \db -> getContactIdByConn db user itemConnId >>= mapM_ (\contactId -> recordCopiedItem db user "contact" contactId dId msgId itemTime)

-- | The copy of a rebuild ended: the conversations that the profile does not have any more are deleted, and every
-- conversation with a contact and every group that stays gets a gap to fill (a conversation that had no message in
-- the copy from its last messages).
rebuildCopyEnded :: User -> Int64 -> CM ()
rebuildCopyEnded user dId = do
  withStore' $ \db -> do
    setDeviceRcvCopy db dId False
    addChatGaps db user dId
  askNextGap user

-- | Every conversation with a contact and every group of the profile gets a gap to fill from the device, when it has
-- none (a conversation that had no message in the copy, from its last messages).
addChatGaps :: DB.Connection -> User -> Int64 -> IO ()
addChatGaps db user dId = do
  contactIds <- getProfileContactIds db user
  forM_ contactIds $ \contactId -> addDeviceGap db user "contact" contactId dId
  groups <- getProfileGroupMemberIds db user
  forM_ groups $ \(groupId, _) -> addDeviceGap db user "group" groupId dId

-- | Asks for the next page of a gap of a rebuild (see d20270110_device_reset): one request at a time, from the device
-- that sent the copy, before the oldest message of the copy or of the page before. The pages are the pages of the
-- history (E9h): they are kept as the history is, and the answer ends the gap when a message of it was here before
-- (gapPageReached), or the device has nothing older. A gap of a conversation or a device that is not here any more
-- is dropped.
askNextGap :: User -> CM ()
askNextGap user = unlessM deviceHistoryIsOff $ withStore' (`nextDeviceGap` user) >>= mapM_ askGap
  where
    askGap (gapKind, gapChatId, dId, beforeMsgId, beforeTs) = do
      device_ <- withStore' $ \db -> either (const Nothing) Just <$> runExceptT (getDevice db user dId)
      ref_ <- historyRef user (if gapKind == "group" then HCGroup gapChatId else HCDirect gapChatId)
      case (device_, ref_) of
        (Just Device {deviceStatus = DSActive, agentConnId = AgentConnId acId}, Just HistoryRef {refConnId, refGroup}) -> do
          reqId <- liftIO $ UUID.toText <$> V4.nextRandom
          withStore' $ \db -> setDeviceGapReq db user gapKind gapChatId (Just reqId)
          sendDeviceChatMsg acId $ DCMHistoryReq DeviceHistoryReq {histReqId = reqId, histConnId = refConnId, histBeforeMsgId = beforeMsgId, histBeforeTs = beforeTs, histCount = deviceGapPage, histGroup = refGroup, histNotes = Nothing}
        _ -> do
          withStore' $ \db -> deleteDeviceGap db user gapKind gapChatId
          askNextGap user

-- The messages of a page of a gap: a gap is usually small (the device was away for some hours), and every
-- conversation of the profile gets one, so a page of the history (200) would be mostly what the device has.
deviceGapPage :: Int
deviceGapPage = 50

-- | A page of a gap of a rebuild: a message of it was here before the copy of the rebuild (by its id, at or below the
-- floor of the gap, see gapItemFloor): the gap is filled. A message of the copy is here too, and a page can have
-- some: the gap is asked for before the oldest message of the copy by its time, the device that answers takes the
-- messages before it in its own order, and a message whose time is older than the messages around it (a message of
-- the contact that waited at its router has the time of the router; messages of one second) puts the page among the
-- messages of the copy (E9h5: the gap ended after its first page, and the device that was away had 52 of the 601
-- messages of that time).
gapPageReached :: User -> DeviceHistoryPage -> CM ()
gapPageReached user DeviceHistoryPage {pageReqId, pageItems, pageGroupItems} =
  withStore' (\db -> getDeviceGapByReq db user pageReqId) >>= mapM_ (\(gapKind, gapChatId, _) -> do
    let msgIds
          | gapKind == "group" = mapMaybe (\DeviceGroupHistoryItem {ghItem = DeviceGroupItem {groupItemMsgId}} -> groupItemMsgId) (fromMaybe [] pageGroupItems)
          | otherwise = mapMaybe (\DeviceHistoryItem {histItem = DeviceItem {itemMsgId}} -> itemMsgId) pageItems
        gapChat = if gapKind == "group" then Right gapChatId else Left gapChatId
    (hadIds, floor_) <- withStore' $ \db -> (,) <$> getItemIdsBySharedMsgIds db user gapChat msgIds <*> getDeviceGapFloor db user pageReqId
    let hadBefore = maybe hadIds (\floorId -> filter (<= floorId) hadIds) floor_
    unless (null hadBefore) $ withStore' $ \db -> setDeviceGapReached db user pageReqId)

-- | The end of a page of a gap of a rebuild (True; False: not a gap). The gap is filled when a message of the page
-- was here before, or the device has nothing older; otherwise the next page is asked for before the oldest message
-- of this one. Then the next gap.
deviceGapEnd :: User -> DeviceHistoryEnd -> CM Bool
deviceGapEnd user DeviceHistoryEnd {endReqId, endCount, endOldestMsgId, endOldestTs, endMore} =
  withStore' (\db -> getDeviceGapByReq db user endReqId) >>= \case
    Nothing -> pure False
    Just (gapKind, gapChatId, reached) -> do
      withStore' $ \db ->
        if reached || not endMore || endCount == 0 || (isNothing endOldestMsgId && isNothing endOldestTs)
          then deleteDeviceGap db user gapKind gapChatId
          else moveDeviceGap db user gapKind gapChatId endOldestMsgId endOldestTs
      askNextGap user `catchAllErrors` eToView
      pure True

-- The number of messages in a bundle at most: its file is read whole, and its description is one message.
deviceBundleMsgs :: Int
deviceBundleMsgs = 1000

-- A bundle is made for a device that has more messages waiting than this (four windows of 48): fewer are there
-- as messages before a file is uploaded and downloaded (run 169: 323 messages were), and the upload would only
-- show a file server that a device is back. A number, not the windows of windowSetting: the tests that make the
-- window small have no file server, and make no bundle.
deviceBundleAfter :: Int
deviceBundleAfter = 192

-- The times of the bundles in seconds, for a client (clientKey) when a test set them, and their values otherwise.
--
-- deviceBundleWait (300): for how long the messages of a bundle are not given as messages after the device said
-- that it downloads the bundle.
deviceBundleWait :: TVar (M.Map String Int)
deviceBundleWait = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceBundleWait #-}

-- deviceBundleUploadWait (10, or 0: see deviceBundleServers): for how long the messages of a bundle that the agent
-- does not have yet are not given as messages while the bundle is uploaded. Without it the messages and the upload
-- race, and the bundle carries only what the messages did not. An upload to a server that cannot be reached does
-- not end and does not fail (the agent tries again and reports nothing), so it holds the messages for all of this time.
deviceBundleUploadWait :: TVar (M.Map String Int)
deviceBundleUploadWait = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceBundleUploadWait #-}

-- deviceBundleLimit (900): the time of a bundle. A bundle that the device did not acknowledge in this time from
-- its start is ended and forgotten: an upload that did not end is stopped (the device may be offline again, and
-- the agent would try for a day), a file that was uploaded is deleted from the file servers, and nothing of the
-- bundle is kept. Its messages stay in the outbox; the next acknowledgement of the device can start another bundle.
deviceBundleLimit :: TVar (M.Map String Int)
deviceBundleLimit = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceBundleLimit #-}

-- What the clients (clientKey) know of their file servers, from this run of the chat. True: an upload of this
-- client made progress, and no upload of a bundle failed after that: its bundles hold the messages while they are
-- uploaded (deviceBundleUploadWait). False: the last upload of a bundle did not end while it held the messages, or
-- failed, or was stopped: the next bundles hold nothing until an upload makes progress, so servers that cannot be
-- reached cost the time once, not for each bundle. No entry: nothing is known, and a bundle holds nothing (the
-- messages and the upload race; when the upload ends, the next bundles hold). So a client that never reached a
-- file server (every device test without one: run n2-1 had bundles in the test with 600 messages for a device that
-- is offline) does not wait for one. A test that sets deviceBundleUploadWait holds also when nothing is known.
deviceBundleServers :: TVar (M.Map String Bool)
deviceBundleServers = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceBundleServers #-}

bundleSetting :: TVar (M.Map String Int) -> Int -> CM Int
bundleSetting setting dflt = M.findWithDefault dflt <$> clientKey <*> liftIO (readTVarIO setting)

-- For the tests: Nothing is the value without a setting.
setDeviceBundleWait :: ChatController -> Maybe Int -> IO ()
setDeviceBundleWait = setBundleSetting deviceBundleWait

setDeviceBundleUploadWait :: ChatController -> Maybe Int -> IO ()
setDeviceBundleUploadWait = setBundleSetting deviceBundleUploadWait

setDeviceBundleLimit :: ChatController -> Maybe Int -> IO ()
setDeviceBundleLimit = setBundleSetting deviceBundleLimit

setBundleSetting :: TVar (M.Map String Int) -> ChatController -> Maybe Int -> IO ()
#if defined(dbPostgres)
setBundleSetting _ _ _ = pure ()
#else
setBundleSetting setting ChatController {chatStore = DBStore {dbFilePath}} secs = atomically $ modifyTVar' setting $ M.alter (const secs) dbFilePath
#endif

bundleUploadFailed :: CM ()
bundleUploadFailed = clientKey >>= \key -> liftIO $ atomically $ modifyTVar' deviceBundleServers $ M.insert key False

fileServerAnswered :: CM ()
fileServerAnswered = clientKey >>= \key -> liftIO $ atomically $ modifyTVar' deviceBundleServers $ M.insert key True

-- The copy of the profile for a new device goes as a bundle when it has more messages than this (the number of
-- deviceBundleAfter, 192, without a setting; for a client, when a test set it): a smaller copy is there as
-- messages before a file is uploaded and downloaded, and its upload would only show the file servers that a
-- device was added.
deviceCopyBundleAfter :: TVar (M.Map String Int)
deviceCopyBundleAfter = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceCopyBundleAfter #-}

-- For the tests: Nothing is the value without a setting.
setDeviceCopyBundleAfter :: ChatController -> Maybe Int -> IO ()
setDeviceCopyBundleAfter = setBundleSetting deviceCopyBundleAfter

-- The connections to the devices that this device makes the copy of the profile for now (the connection between
-- two devices: the clients of a test are in one process). Nothing is given to the agent for them (giveOutbox) and
-- no bundle is made for them (startDeviceBundle) until the copy is all there. A variable of the process: it is
-- cleared when the copy ends in any way, and when the chat starts (helloDevices).
deviceCopyHolds :: TVar (S.Set ConnId)
deviceCopyHolds = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceCopyHolds #-}

copyHeld :: ConnId -> CM Bool
copyHeld acId = S.member acId <$> liftIO (readTVarIO deviceCopyHolds)

setCopyHold :: ConnId -> Bool -> IO ()
setCopyHold acId holdOn = atomically $ modifyTVar' deviceCopyHolds $ if holdOn then S.insert acId else S.delete acId

-- | The copy of the profile for a new device (the action sends it, as any messages for the device: this does not
-- know which messages they are) as a bundle (see DeviceBundle).
--
-- Only for a device that numbers its messages already when the copy starts: a device that said so when the devices
-- connected (see DeviceInfo, copyNumbered). For any other device the action runs as it is, and the device gets the
-- copy as before: as messages that are not numbered, until its first acknowledgement comes.
--
-- While the action runs its messages are kept and not given to the agent. When it ended:
-- - the first messages (a window, see giveOutbox) are given as messages at once: the new device shows the profile
--   and the first contacts while the file is on its way;
-- - when more messages wait than deviceCopyBundleAfter, all of them (up to deviceBundleMsgs; the first ones too)
--   are uploaded as a bundle, as for a device that is back (startDeviceBundle'): the same file, the same messages
--   about it, the same times, and the same end when the file servers cannot be reached, the upload fails, the
--   file is not there, or the device does not know bundles - the messages go as messages. The device drops the
--   messages of the bundle that it has (by their numbers), so nothing of the copy is processed twice;
-- - a copy of more than deviceBundleMsgs messages: the next bundle is made when the device acknowledged this one
--   (see DCMAck), when more than deviceBundleAfter still wait;
-- - a smaller copy goes as messages, in windows.
withCopyBundle :: User -> Device -> CM () -> CM ()
withCopyBundle user Device {deviceId = dId, agentConnId = AgentConnId acId} sendCopy =
  ifM (maybe False snd <$> withStore' (\db -> getDeviceFlow db (AgentConnId acId))) asBundle sendCopy
  where
    asBundle = do
      -- the messages are given also when the copy fails; when this thread is killed (the chat is stopped) they are
      -- given when the chat starts
      copied <- ExceptT $ UE.onException (runExceptT $ liftIO (setCopyHold acId True) >> tryAllErrors sendCopy >>= \res -> forkEnded $> res) (liftIO $ setCopyHold acId False)
      either throwError pure copied
    -- not in this thread: it can be the thread that processes the messages of the agent (see DCMAck)
    forkEnded = void . forkIO $ ExceptT $ UE.finally (runExceptT $ copyEnded `catchAllErrors` \_ -> pure ()) (liftIO $ setCopyHold acId False)
    copyEnded = withOutboxLock acId $ do
      liftIO $ setCopyHold acId False
      bundleAfter <- bundleSetting deviceCopyBundleAfter deviceBundleAfter
      -- the first window is given when the messages of the bundle are read and before the bundle holds the rest:
      -- an acknowledgement of the first messages does not make the bundle shorter, and they are not held
      startDeviceBundle' user dId acId bundleAfter (giveOutbox dId acId) `catchAllErrors` \_ -> pure ()
      giveOutbox dId acId

-- | Makes a bundle (see DeviceBundle) of the messages that wait for the device when they are more than
-- deviceBundleAfter: the device is back after a long time. The file is uploaded, and the device gets its
-- description when the upload ends (deviceBundleSndEvent). The messages that the agent does not have yet wait for
-- the upload for deviceBundleUploadWait at most, and then until the device acknowledges the bundle once it said
-- that it downloads the file (deviceBundleWait); in all other cases they go as messages: an upload that fails or
-- does not end, or a device that does not know bundles, holds them for deviceBundleUploadWait at most.
-- With the lock (withOutboxLock).
startDeviceBundle :: User -> Int64 -> ConnId -> CM ()
startDeviceBundle user dId acId =
  -- not while the copy of the profile is made for the device: its bundle is made when all of it is there
  unlessM (copyHeld acId) $ startDeviceBundle' user dId acId deviceBundleAfter (pure ())

-- | As startDeviceBundle, for more messages waiting than the number. The action runs when the messages of the
-- bundle are read, before the bundle holds them (see withCopyBundle).
startDeviceBundle' :: User -> Int64 -> ConnId -> Int -> CM () -> CM ()
startDeviceBundle' user dId acId bundleAfter beforeHold = do
  endStaleSndBundles user `catchAllErrors` \_ -> pure ()
  whenM (withStore' $ \db -> bundleDue db dId bundleAfter) $ do
    -- the length of a body has two bytes in the file; a longer body does not fit a message of the agent either
    msgs <- takeWhile ((<= 65535) . B.length . snd) <$> withStore' (\db -> outboxForBundle db dId deviceBundleMsgs)
    case msgs of
      [] -> pure ()
      (fromSeq, _) : _ -> do
        beforeHold `catchAllErrors` \_ -> pure ()
        let bundleBody = smpEncode $ DeviceBundleMsgs msgs
            bundleSize = fromIntegral $ B.length bundleBody
        tempDir <- chatReadVar tempDirectory >>= maybe getTemporaryDirectory pure
        bundlePath <- liftIO $ tempDir `uniqueCombine` "device-bundle"
        -- the messages are not written to the disk as they are
        cfArgs <- liftIO . atomically . CF.randomArgs =<< asks random
        let srcFile = CryptoFile bundlePath (Just cfArgs)
        liftIO (runExceptT $ CF.writeFile srcFile $ LB.fromStrict bundleBody) >>= either (throwChatError . CEInternalError . show) pure
        aFileId <- withAgent $ \a -> xftpPrepareSendFile a (aUserId user) srcFile (roundedFDCount 1) Nothing
        chSize <- asks $ fileChunkSize . config
        servers <- M.lookup <$> clientKey <*> liftIO (readTVarIO deviceBundleServers)
        uploadWait <- case servers of
          Just False -> pure 0
          Just True -> bundleSetting deviceBundleUploadWait 10
          Nothing -> bundleSetting deviceBundleUploadWait 0
        bundleSecs <- bundleSetting deviceBundleLimit 900
        holdUntil <- if uploadWait > 0 then Just . addUTCTime (fromIntegral uploadWait) <$> liftIO getCurrentTime else pure Nothing
        -- the row of the bundle is there before the upload starts: the event that ends the upload finds it
        bundleFileId <- withStore' $ \db -> do
          FileTransferMeta {fileId} <- createSndFileTransferXFTP db user Nothing srcFile (xftpFileInvitation "device-bundle" bundleSize dummyFileDescr) (AgentSndFileId aFileId) Nothing chSize
          createSndBundle db dId fileId fromSeq (fst $ last msgs) holdUntil
          pure fileId
        withAgent (`xftpStartSendFile` aFileId)
        -- the messages are given as messages when the upload did not end in its time
        when (uploadWait > 0) $ void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
          liftIO $ threadDelay $ (uploadWait + 1) * 1000000
          whenM (withStore' $ \db -> sndBundleUnsent db bundleFileId) bundleUploadFailed
          withOutboxLock acId $ giveOutbox dId acId
        -- and the bundle is ended when the device did not acknowledge it in the time of a bundle
        void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
          liftIO $ threadDelay $ (bundleSecs + 1) * 1000000
          endStaleSndBundles user
          withOutboxLock acId $ giveOutbox dId acId

-- | Ends the file of a bundle that this device made: the file that was uploaded is deleted from the file servers
-- (they keep a file for two days otherwise, and its key is in the description that this device keeps to delete
-- it), an upload that did not end is stopped (the agent tries for as long as its file is there), and the file of
-- the bundle and its record (files, with the description) are deleted. True: the row of the bundle too, another
-- bundle can be made for the device; False: the row stays without its file (see setSndBundleEnded).
endSndBundle :: User -> Int64 -> Bool -> CM ()
endSndBundle user fileId forgetRow = do
  ft_ <- withStore' $ \db -> runExceptT $ getFileTransferMeta db user fileId
  forM_ ft_ $ \FileTransferMeta {filePath, xftpSndFile} -> do
    removeFile filePath `catchAllErrors` \_ -> pure ()
    forM_ xftpSndFile $ \XFTPSndFile {agentSndFileId = AgentSndFileId aFileId, privateSndFileDescr} -> (`catchAllErrors` \_ -> pure ()) $ do
      sfd_ <- maybe (pure Nothing) (\t -> either (const Nothing) Just <$> tryAllErrors (parseFileDescription t)) privateSndFileDescr
      case sfd_ of
        Just sfd -> withAgent $ \a -> liftIO $ xftpDeleteSndFileRemote a (aUserId user) aFileId sfd
        Nothing -> withAgent $ \a -> liftIO $ xftpDeleteSndFileInternal a aFileId
  withStore' $ \db -> do
    deleteBundleFileRow db fileId
    if forgetRow then deleteSndBundle db fileId else setSndBundleEnded db fileId

-- | The device acknowledged all the messages of these bundles (as messages of a bundle, or as messages while the
-- bundle was uploaded: the upload is of no use then): they are done, and nothing of them is kept.
endAckedSndBundles :: User -> Int64 -> Int64 -> CM ()
endAckedSndBundles user dId n = do
  fileIds <- withStore' $ \db -> getAckedSndBundles db dId n
  forM_ fileIds $ \fileId -> endSndBundle user fileId True

-- | Ends the bundles that the devices did not acknowledge in the time of a bundle (deviceBundleLimit).
endStaleSndBundles :: User -> CM ()
endStaleSndBundles user@User {userId} = do
  bundleSecs <- bundleSetting deviceBundleLimit 900
  ts <- liftIO getCurrentTime
  staleBundles <- withStore' $ \db -> getStaleSndBundles db userId $ addUTCTime (negate $ fromIntegral bundleSecs) ts
  forM_ staleBundles $ \(fileId, bundleState) -> do
    when (bundleState == 0) bundleUploadFailed
    endSndBundle user fileId True

-- | The event of the agent for the upload of a bundle; False for any other file. When the upload ends the device
-- gets the description of the file, unless it acknowledged the messages of the bundle already.
deviceBundleSndEvent :: User -> FileTransferMeta -> AEvent 'AESndFile -> CM Bool
deviceBundleSndEvent user FileTransferMeta {fileId, filePath} sndEvent = do
  -- the file servers of this client answer (any file that it uploads shows it)
  case sndEvent of
    SFPROG {} -> fileServerAnswered
    SFDONE {} -> fileServerAnswered
    _ -> pure ()
  case sndEvent of
    SFDONE sndDescr rfds _ -> sndEnded $ \dId' (AgentConnId acId) bundleFrom bundleTo acked -> do
      -- the description of the sender: the file is deleted from the file servers with it (see endSndBundle)
      withStore' $ \db -> setSndFTPrivateSndDescr db user fileId (safeDecodeUtf8 $ strEncode sndDescr) Nothing
      case rfds of
        -- E8, F25 (C2): not for a device that is marked (its bundles were ended at the mark)
        rfd : _ | acked < bundleTo -> ifM (withStore' (`deviceToRebuild` dId')) (endSndBundle user fileId True) $ do
          withStore' $ \db -> setSndBundleSent db fileId
          sendDeviceChatMsg acId $ DCMBundle DeviceBundle {bundleFrom, bundleTo, bundleDescr = safeDecodeUtf8 $ strEncode rfd}
        _ -> endSndBundle user fileId (acked >= bundleTo)
    SFERR _ -> sndEnded $ \_ _ _ _ _ -> bundleUploadFailed >> endSndBundle user fileId False
    _ -> isJust <$> withStore' (\db -> getSndBundle db fileId)
  where
    sndEnded :: (Int64 -> AgentConnId -> Int64 -> Int64 -> Int64 -> CM ()) -> CM Bool
    sndEnded a =
      withStore' (\db -> getSndBundle db fileId) >>= \case
        Nothing -> pure False
        Just (dId, acId, bundleFrom, bundleTo, acked) -> do
          removeFile filePath `catchAllErrors` \_ -> pure ()
          a dId acId bundleFrom bundleTo acked `catchAllErrors` eToView
          let AgentConnId acId' = acId
          void . forkIO $ withOutboxLock acId' (giveOutbox dId acId') `catchAllErrors` \_ -> pure ()
          pure True

-- | The description of a bundle from the device: this device downloads the file (from the servers that the
-- devices of the user send files with: they are not asked about), and tells the device that it does, or that it
-- cannot. The messages of the bundle are processed when the download ends (deviceBundleRcvEvent).
receiveDeviceBundle :: User -> Device -> DeviceBundle -> CM ()
receiveDeviceBundle user@User {userId} Device {deviceId = dId, agentConnId = AgentConnId acId} DeviceBundle {bundleTo, bundleDescr} = do
  rcvd <- withStore' (`getDeviceRcvSeq` dId)
  when (bundleTo > rcvd) $ do
    r <- tryAllErrors download
    sendDeviceChatMsg acId $ DCMBundleRcv bundleTo (isRight r)
  where
    download = do
      rd <- parseFileDescription bundleDescr
      let FD.ValidFileDescription FD.FileDescription {size = FD.FileSize bundleSize, chunkSize = FD.FileSize chSize} = rd
      -- the file that the agent keeps is not written to the disk as it is
      cfArgs <- liftIO . atomically . CF.randomArgs =<< asks random
      fileId <- withStore $ \db -> do
        fileId <- createRcvStandaloneFileTransfer db userId (CryptoFile "device-bundle" (Just cfArgs)) bundleSize chSize
        liftIO $ createRcvBundle db dId fileId bundleTo
        pure fileId
      aFileId <- withAgent $ \a -> xftpPrepareReceiveFile a (aUserId user) rd (Just cfArgs) True
      withStore' $ \db -> do
        updateRcvFileStatus db fileId FSConnected
        updateCIFileStatus db user fileId $ CIFSRcvTransfer 0 1
        updateRcvFileAgentId db fileId (Just $ AgentRcvFileId aFileId)
      withAgent (`xftpStartReceiveFile` aFileId)

-- | The event of the agent for the download of a bundle; False for any other file. The messages of the bundle are
-- processed as the messages of the device are, by their numbers: the messages that came as messages too are
-- dropped. The device is told when the bundle did not give this device all its messages, and gives them as messages.
-- The file of the agent (with the key of the file) and the record of the file are deleted when the download ends
-- in any way; the row of a bundle that was processed stays for a while (see createRcvBundle).
deviceBundleRcvEvent :: User -> RcvFileTransfer -> RcvFileId -> AEvent 'AERcvFile -> CM Bool
deviceBundleRcvEvent user RcvFileTransfer {fileId, cryptoArgs} aFileId rcvEvent =
  withStore' (\db -> getRcvBundle db fileId) >>= \case
    Nothing -> pure False
    Just (dId, bundleTo) -> do
      (`catchAllErrors` eToView) $ case rcvEvent of
        RFDONE bundlePath -> do
          device@Device {agentConnId = AgentConnId acId} <- withStore $ \db -> getDevice db user dId
          -- the number of the messages that the bundle brought: the messages that this device did not have
          brought <- liftIO $ newTVarIO (0 :: Int64)
          (`catchAllErrors` eToView) $ do
            bundleBody <- liftIO (runExceptT $ CF.readFile $ CryptoFile bundlePath cryptoArgs) >>= either (throwChatError . CEInternalError . show) (pure . LB.toStrict)
            DeviceBundleMsgs msgs <- either (throwChatError . CEInternalError) pure $ smpDecode bundleBody
            ts <- liftIO getCurrentTime
            -- not a message of the agent or of a router: its ids are not read (see fromAgent in processDeviceEvent)
            let meta = MsgMeta {integrity = MsgOk, recipient = (0, ts), broker = (unsafeMsgId $ B.replicate 24 '\0', ts), sndMsgId = 0, pqEncryption = PQEncOff, redelivered = False}
            forM_ msgs $ \(n, body) -> do
              rcvdBefore <- withStore' (`getDeviceRcvSeq` dId)
              processDeviceEvent False user device $ MSG meta MsgFlags {notification = False} ("Q" <> B.pack (show n) <> " " <> body)
              -- a message that this device had (it came as a message too) is dropped, and is not counted
              rcvdAfter <- withStore' (`getDeviceRcvSeq` dId)
              when (rcvdAfter /= rcvdBefore) $ liftIO $ atomically $ modifyTVar' brought (+ 1)
          seqAfter <- withStore' (`getDeviceRcvSeq` dId)
          broughtCount <- liftIO $ readTVarIO brought
          withStore' $ \db -> setRcvBundleApplied db fileId broughtCount
          endRcvBundleFile `catchAllErrors` eToView
          ackDevice dId acId False
          when (seqAfter < bundleTo) $ sendDeviceChatMsg acId $ DCMBundleRcv bundleTo False
        RFERR _ -> do
          endRcvBundleFile `catchAllErrors` eToView
          withStore' $ \db -> deleteRcvBundle db fileId
          Device {agentConnId = AgentConnId acId} <- withStore $ \db -> getDevice db user dId
          sendDeviceChatMsg acId $ DCMBundleRcv bundleTo False
        _ -> pure ()
      pure True
  where
    endRcvBundleFile = do
      agentXFTPDeleteRcvFile aFileId fileId
      withStore' $ \db -> deleteBundleFileRow db fileId

-- | This device has all the messages of these bundles from the device already (they came as messages while the
-- file was downloaded, or the file servers do not give the file): the downloads are stopped, and nothing of them
-- is kept.
endOvertakenRcvBundles :: Int64 -> Int64 -> CM ()
endOvertakenRcvBundles dId n = do
  overtaken <- withStore' $ \db -> getOpenRcvBundles db dId n
  forM_ overtaken $ \(fileId, aFileId_) -> do
    forM_ aFileId_ $ \(AgentRcvFileId aFileId) -> withAgent (\a -> liftIO $ xftpDeleteRcvFile a aFileId) `catchAllErrors` \_ -> pure ()
    withStore' $ \db -> deleteBundleFileRow db fileId >> deleteRcvBundle db fileId

-- | Ends the bundles of a device that is not a device of the profile any more (it is removed or forgotten, it left,
-- or this device leaves the profile), in any state. The bundles that this device made for it: the file that was
-- uploaded is deleted from the file servers, an upload that did not end is stopped, and the record of the file,
-- with the description that has its key, is deleted (endSndBundle). The bundles that this device downloads from
-- it: the download is stopped and its record is deleted (as endOvertakenRcvBundles, for any number). Without this
-- the rows of the bundles went with the device (deleteDevice) and their files stayed: the record with the key on
-- this device for good, and the file on the file servers until they expire it (two days).
-- The messages that waited for the device are not given in another way: it is not a device of the profile.
endDeviceBundles :: User -> Int64 -> CM ()
endDeviceBundles user dId = do
  endAckedSndBundles user dId maxBound `catchAllErrors` \_ -> pure ()
  endOvertakenRcvBundles dId maxBound `catchAllErrors` \_ -> pure ()

-- | Deletes the record of the device with all that this device keeps for it. The one place where a device is
-- deleted: its bundles are ended first (their rows are found by the device).
deleteDeviceRecord :: User -> Device -> CM ()
deleteDeviceRecord user device@Device {deviceId = dId} = do
  endDeviceBundles user dId
  withStore' $ \db -> deleteDevice db device

-- A lock for each connection to a device: the messages of one device are given in their order, a device that is
-- slow (or a client of a test that was stopped: the clients are in one process) is not in the way of the others.
deviceOutboxLocks :: TVar (M.Map ConnId (TMVar ()))
deviceOutboxLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceOutboxLocks #-}

withOutboxLock :: ConnId -> CM a -> CM a
withOutboxLock acId a = do
  lock <- liftIO $ do
    new <- newTMVarIO ()
    atomically $ stateTVar deviceOutboxLocks $ \m -> case M.lookup acId m of
      Just l -> (l, m)
      Nothing -> (new, M.insert acId new m)
  withDeviceLock lock a

-- | The number of a numbered message of a device, and the message.
deviceMsgSeq :: B.ByteString -> Maybe (Int64, B.ByteString)
deviceMsgSeq body = case B.uncons body of
  Just ('Q', rest) -> case B.readInteger rest of
    Just (n, rest') | " " `B.isPrefixOf` rest' -> Just (fromInteger n, B.drop 1 rest')
    _ -> Nothing
  _ -> Nothing

-- The acknowledgements that are to be sent: the connections of the devices (the clients of a test are in one
-- process, and the numbers of their devices are the same), with the request to send again.
-- With the time: the thread that sends the acknowledgement can be killed (the chat is stopped), what it left is
-- not in the way of the next one.
deviceAcksDue :: TVar (M.Map ConnId (Bool, UTCTime))
deviceAcksDue = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceAcksDue #-}

-- | Acknowledges the messages of the device in a moment, once for the messages that come until then.
ackDeviceLater :: Int64 -> ConnId -> Bool -> CM ()
ackDeviceLater dId acId resend = do
  now <- liftIO getCurrentTime
  due <- liftIO $ atomically $ stateTVar deviceAcksDue $ \m -> case M.lookup acId m of
    Just (resend', t) | diffUTCTime now t < 5 -> (True, M.insert acId (resend || resend', t) m)
    _ -> (False, M.insert acId (resend, now) m)
  unless due $ void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
    liftIO $ threadDelay 1000000
    resend' <- liftIO $ atomically $ stateTVar deviceAcksDue $ \m -> (maybe False fst $ M.lookup acId m, M.delete acId m)
    ackDevice dId acId resend'

-- | Acknowledges the messages of the device up to the last one that this device has, with the epoch of the numbers
-- (see DCMAck, DeviceReset). The number and the epoch are read together: a thread that read the number before a
-- reset of the device and sends it after its answer (DCMResetOk) sends the epoch before the reset too, and the
-- device does not take it (without the epoch it deleted the messages with the new numbers up to the old number).
ackDevice :: Int64 -> ConnId -> Bool -> CM ()
ackDevice dId acId resend = do
  (n, epoch) <- withStore' (`getDeviceRcvSeqEpoch` dId)
  sendDeviceChatMsg acId $ DCMAck n resend epoch

-- | Tells the devices of the user what this device has from each of them: they learn that this device numbers and
-- acknowledges, and give what waits. When the chat starts.
helloDevices :: User -> CM ()
helloDevices user = when devicesSupported $ do
  -- E9m (E8, F19): the hold of the agent while this device waits for the list of its main device (startListWait) is
  -- set before the agent subscribes (initListWait, E8 F21 Q1)
  recoverMembershipChange user `catchAllErrors` \_ -> pure ()
  recoverGave user `catchAllErrors` \_ -> pure ()
  devices <- withStore' (`getActiveUserDevices` user)
  -- an acknowledgement that a thread of the chat that was stopped did not send is not waited for
  liftIO $ atomically $ modifyTVar' deviceAcksDue $ \m -> foldr (\Device {agentConnId = AgentConnId acId} -> M.delete acId) m devices
  -- a copy of the profile that a thread of the chat that was stopped made holds nothing (see deviceCopyHolds)
  liftIO $ atomically $ modifyTVar' deviceCopyHolds $ \copyHolds -> foldr (\Device {agentConnId = AgentConnId acId} -> S.delete acId) copyHolds devices
  -- The bundles that this device made before the chat was stopped: the threads that end them in their time, and
  -- that give the messages when the time that a bundle holds them for ends, are gone. So nothing is held any more
  -- (a row that was held when the chat stopped would wait for the next message or acknowledgement of the device),
  -- and the bundles are ended in their time from now. Before the messages are given below.
  (`catchAllErrors` \_ -> pure ()) $ do
    let User {userId = uId} = user
    withStore' $ \db -> clearSndBundleHolds db uId
    endStaleSndBundles user
    bundleSecs <- bundleSetting deviceBundleLimit 900
    whenM (withStore' $ \db -> anySndBundles db uId) $
      void . forkIO $ (liftIO (threadDelay $ (bundleSecs + 1) * 1000000) >> endStaleSndBundles user) `catchAllErrors` \_ -> pure ()
  -- the messages and files that a chat that was stopped did not give to all devices (E9d4)
  redoMirrors user `catchAllErrors` \_ -> pure ()
  -- the descriptions of the files that the user sent, after their items (E9d5)
  redoSndFileMirrors user `catchAllErrors` \_ -> pure ()
  forM_ devices $ \Device {deviceId = dId, agentConnId = AgentConnId acId} -> (`catchAllErrors` \_ -> pure ()) $ do
    ackDevice dId acId False
    -- what this device knows (E9x, the rebuild): the device can cap what waits for this device
    sendDeviceCaps acId
    withOutboxLock acId $ giveOutbox dId acId
  -- the gaps of a rebuild of this device that were not filled are asked for again (see askNextGap)
  (`catchAllErrors` \_ -> pure ()) $ do
    withStore' (`clearDeviceGapReqs` user)
    askNextGap user
  -- a rebuild that this device asked its main device for and did not get (see wantMainRebuild)
  askMainRebuild user
  syncHeld `catchAllErrors` \_ -> pure ()
  -- A request that a thread of the chat that was stopped was to make later is not waited for (as the acknowledgements
  -- above): requestWaiting made none for 8 seconds after the last one of the chat before, and when the devices were
  -- quiet after that, the messages waited with all devices online (E9o, run n2-3, the schedule of seed 11: two
  -- messages of a device that was stopped and started stayed for the 3 minutes of the test).
  let self = map (\Device {agentConnId = dc} -> dc) $ take 1 devices
  liftIO $ atomically $ modifyTVar' deviceWaitingAsked $ M.filterWithKey (\(_, asker) _ -> asker /= self)
  requestWaiting user
  repeatWaiting user
  -- the background copy of the history goes on
  startDeviceHistorySync user `catchAllErrors` \_ -> pure ()
  where
    -- The agent tells that a connection was given or taken with an event; the chat that was stopped before it
    -- processed the event has the old state for ever (two devices showed that they had a conversation).
    syncHeld = do
      cxt <- asks storeCxt
      -- (a connection that the agent has no lease of was never given or taken: nothing was lost for it)
      leases <- M.fromList . map (\(cId, holds) -> (AgentConnId cId, holds)) <$> withAgent (\a -> connectionLeases a (aUserId user))
      chatHeld <- withStore' (`getUserConnsHeld` user)
      chatNotHeld <- withStore' (`getUserConnsNotHeld` user)
      let changed = [(acId, False) | acId <- chatHeld, M.lookup acId leases == Just False] <> [(acId, True) | acId <- chatNotHeld, M.lookup acId leases == Just True]
      forM_ changed $ \(acId, held) -> (`catchAllErrors` \_ -> pure ()) $
        withStore (\db -> getConnectionEntity db cxt user acId) >>= \case
          RcvDirectMsgConnection _ (Just ct) -> contactLeaseChanged user ct held
          RcvGroupMsgConnection conn gInfo _ -> memberLeaseChanged user gInfo conn held
          _ -> withStore' $ \db -> setConnHeld db acId held

-- A message that is too long for a message of the agent is compressed (a message with the preview of an image is).
-- A compressed message starts with Z, a message that is not compressed is a JSON object.
encodeDeviceMsg :: DeviceChatMsg -> B.ByteString
encodeDeviceMsg msg =
  let body = LB.toStrict $ J.encode msg
   in if B.length body > deviceMsgCompressOver then B.cons 'Z' $ smpEncode $ compress1 body else body

deviceMsgCompressOver :: Int
deviceMsgCompressOver = 12000

decodeDeviceMsg :: B.ByteString -> Either String DeviceChatMsg
decodeDeviceMsg body = case B.uncons body of
  Just ('Z', z) -> smpDecode z >>= limitDecompress1 deviceMsgMaxLength >>= J.eitherDecodeStrict'
  _ -> J.eitherDecodeStrict' body

deviceMsgMaxLength :: Int
deviceMsgMaxLength = 262144

-- The length of a part of the description of a file in a device message.
deviceDescrPartSize :: Int
deviceDescrPartSize = 10000

-- | Gives the description of the file that the contact or the member of a group sent, when this device has all
-- of it, to the other devices of the user: they download the file from the file servers with the same description.
mirrorRcvFileDescr :: User -> AChatItem -> RcvFileTransfer -> RcvFileDescr -> CM ()
mirrorRcvFileDescr user aci RcvFileTransfer {fileInvitation = FileInvitation {fileName, fileSize, fileDigest}} RcvFileDescr {fileDescrText, fileDescrComplete} = case aci of
  AChatItem SCTDirect SMDRcv (DirectChat ct) ChatItem {meta = CIMeta {itemSharedMsgId = Just msgId}}
    | fileDescrComplete -> void $ mirrorFile user (Left ct) False msgId fileName fileSize fileDigest (repeat fileDescrText)
  AChatItem SCTGroup SMDRcv (GroupChat g Nothing) ChatItem {chatDir = CIGroupRcv GroupMember {memberId}, meta = CIMeta {itemSharedMsgId = Just msgId}}
    | fileDescrComplete -> void $ mirrorFile user (Right (g, Just memberId)) False msgId fileName fileSize fileDigest (repeat fileDescrText)
  _ -> pure ()

-- | The same for a file with the whole description in the message of the contact.
mirrorRcvFile :: User -> Contact -> Maybe SharedMsgId -> RcvFileTransfer -> CM ()
mirrorRcvFile user ct msgId_ RcvFileTransfer {xftpRcvFile, fileInvitation = FileInvitation {fileName, fileSize, fileDigest}} = case (msgId_, xftpRcvFile) of
  (Just msgId, Just XFTPRcvFile {rcvFileDescription = RcvFileDescr {fileDescrText, fileDescrComplete = True}}) ->
    void $ mirrorFile user (Left ct) False msgId fileName fileSize fileDigest (repeat fileDescrText)
  _ -> pure ()

-- | Gives the other devices of the user one description each of the file that this device sent to the contact
-- (the upload has more descriptions than recipients). The result is the descriptions that were not given.
--
-- E9d5: the agent gives the descriptions of an upload once (SFDONE), and the copies are kept in one transaction for
-- each device: a chat that stops between them leaves some devices without the description. So the description of
-- each device is kept (device_snd_file_mirrors) before the copies, and deleted when the copy for the device is kept;
-- what a chat that was stopped left is given when the chat starts (redoSndFileMirrors).
mirrorSndFile :: User -> Contact -> SharedMsgId -> FileTransferMeta -> [Text] -> CM [Text]
mirrorSndFile user ct@Contact {contactId} msgId ft descrs = case ct of
  Contact {activeConn = Just Connection {agentConnId}} ->
    mirrorSentFile user (Left contactId) (Just agentConnId, Nothing) msgId ft descrs `catchAllErrors` \e -> eToView e $> descrs
  _ -> pure descrs

-- | The same for a file that this device sent to a group.
mirrorGroupSndFile :: User -> GroupInfo -> SharedMsgId -> FileTransferMeta -> [Text] -> CM [Text]
mirrorGroupSndFile user g@GroupInfo {groupId} msgId ft descrs =
  mirrorSentFile user (Right groupId) (Nothing, Just $ groupDeviceKey g) msgId ft descrs `catchAllErrors` \e -> eToView e $> descrs

mirrorSentFile :: User -> Either Int64 Int64 -> (Maybe AgentConnId, Maybe Text) -> SharedMsgId -> FileTransferMeta -> [Text] -> CM [Text]
mirrorSentFile user chat fileChat msgId FileTransferMeta {fileId, fileName, fileSize} descrs = do
  devices <- withStore' (`getActiveUserDevices` user)
  let given = zip devices descrs
  ts <- liftIO getCurrentTime
  rows <-
    if devicesSupported && not (null given)
      then withStore' $ \db -> mapM (\(Device {deviceId = dId}, descr) -> Just <$> createSndFileMirror db user fileId dId descr ts) given
      else pure $ map (const Nothing) given
  -- the item first, when its copies were not all kept (E9d4: a chat that was stopped left them, and redoMirrors can
  -- give them after the upload ended; or a thread gives them now): a device drops the description of a file whose
  -- item it does not have
  (`catchAllErrors` eToView) $
    whenM (withStore' $ \db -> sentMirrorPending db user chat msgId) $ do
      cxt <- asks storeCxt
      withStore (\db -> getChatItemByFileId db cxt user fileId) >>= mirrorSentItem user
  forM_ (zip rows given) $ \(row_, (device, descr)) ->
    whenM (giveSentFileDescr fileChat msgId fileName fileSize device descr) $
      forM_ row_ $ \mId -> withStore' (`deleteSndFileMirror` mId) `catchAllErrors` eToView
  pure $ drop (length devices) descrs

-- | The copies of the item of a message that the user sent (as redoMirrors gives them).
mirrorSentItem :: User -> AChatItem -> CM ()
mirrorSentItem user = \case
  AChatItem SCTDirect SMDSnd (DirectChat ct) ci -> mirrorSndItems user ct [ci]
  AChatItem SCTGroup SMDSnd (GroupChat g Nothing) ci -> mirrorGroupSndItems user g [ci]
  _ -> pure ()

-- | The description of a file that the user sent, for one device: True when all its parts were kept for the device.
giveSentFileDescr :: (Maybe AgentConnId, Maybe Text) -> SharedMsgId -> String -> Integer -> Device -> Text -> CM Bool
giveSentFileDescr (fileConnId, fileGroup) fileMsgId fileName fileSize Device {agentConnId = AgentConnId acId} descr =
  and <$> forM (L.toList $ splitFileDescr deviceDescrPartSize deviceDescrPartSize descr) (\fileDescr ->
    (sendDeviceChatMsg acId (DCMFile DeviceFile {fileConnId, fileGroup, fileMemberId = Nothing, fileMsgId, fileSent = True, fileName, fileSize, fileDigest = Nothing, fileDescr, fileReqId = Nothing}) $> True)
      `catchAllErrors` \e -> eToView e $> False)

-- | E9d5. When the chat starts, after redoMirrors (the items first): the descriptions of files that the user sent that
-- a chat that was stopped did not give to a device (see mirrorSndFile) are given to it; a device that has the file
-- does not take it again (receiveDeviceFile). A row of a file or a device that is gone is deleted. The rows that this
-- run writes are not taken: the threads that wrote them delete them.
redoSndFileMirrors :: User -> CM ()
redoSndFileMirrors user = do
  startTs <- liftIO getCurrentTime
  cxt <- asks storeCxt
  rows <- withStore' $ \db -> getSndFileMirrors db user startTs
  forM_ rows $ \(mId, fId, dId, descr) -> do
    (`catchAllErrors` eToView) $ do
      aci <- withStore $ \db -> getChatItemByFileId db cxt user fId
      FileTransferMeta {fileName, fileSize} <- withStore $ \db -> getFileTransferMeta db user fId
      device@Device {deviceStatus} <- withStore $ \db -> getDevice db user dId
      case (sentFileChat aci, deviceStatus) of
        (Just (fileChat, msgId), DSActive) -> void $ giveSentFileDescr fileChat msgId fileName fileSize device descr
        _ -> pure ()
    withStore' (`deleteSndFileMirror` mId)
  where
    sentFileChat :: AChatItem -> Maybe ((Maybe AgentConnId, Maybe Text), SharedMsgId)
    sentFileChat = \case
      AChatItem SCTDirect SMDSnd (DirectChat Contact {activeConn = Just Connection {agentConnId}}) ChatItem {meta = CIMeta {itemSharedMsgId = Just msgId}} -> Just ((Just agentConnId, Nothing), msgId)
      AChatItem SCTGroup SMDSnd (GroupChat g Nothing) ChatItem {meta = CIMeta {itemSharedMsgId = Just msgId}} -> Just ((Nothing, Just $ groupDeviceKey g), msgId)
      _ -> Nothing

-- | The number of the devices that get a description of a file that the user sends.
deviceFileDescrCount :: User -> CM Int
deviceFileDescrCount user = length <$> withStore' (`getActiveUserDevices` user)

mirrorFile :: User -> Either Contact (GroupInfo, Maybe MemberId) -> Bool -> SharedMsgId -> String -> Integer -> Maybe FileDigest -> [Text] -> CM [Text]
mirrorFile user chat fileSent fileMsgId fileName fileSize fileDigest descrs = case chat of
  Left Contact {activeConn = Just Connection {agentConnId}} -> give (Just agentConnId) Nothing Nothing
  Right (g, fileMemberId) -> give Nothing (Just $ groupDeviceKey g) fileMemberId
  _ -> pure descrs
  where
    give fileConnId fileGroup fileMemberId = do
      devices <- withStore' (`getActiveUserDevices` user)
      forM_ (zip devices descrs) $ \(Device {agentConnId = AgentConnId acId}, descr) ->
        forM_ (splitFileDescr deviceDescrPartSize deviceDescrPartSize descr) $ \fileDescr ->
          sendDeviceChatMsg acId (DCMFile DeviceFile {fileConnId, fileGroup, fileMemberId, fileMsgId, fileSent, fileName, fileSize, fileDigest, fileDescr, fileReqId = Nothing}) `catchAllErrors` eToView
      pure $ drop (length devices) descrs

-- Files up to this size are downloaded when another device gives them: the files that the user sent from it,
-- and the images and voice messages that it received (the apps download these without asking too).
deviceSndFileAutoSize :: Integer
deviceSndFileAutoSize = 33554432

deviceRcvFileAutoSize :: Integer
deviceRcvFileAutoSize = 522240

-- The file of a message that another device gave before. The file of a received message is the file of the
-- item at once, as when the contact sends it; the file of a sent message is downloaded first.
receiveDeviceFile :: User -> DeviceFile -> CM ()
receiveDeviceFile user@User {userId} DeviceFile {fileConnId, fileGroup, fileMemberId, fileMsgId, fileSent, fileName, fileSize, fileDigest, fileDescr = fileDescr@FileDescr {fileDescrPartNo, fileDescrComplete}, fileReqId} = do
  cxt <- asks storeCxt
  chSize <- asks $ fileChunkSize . config
  -- as when a contact sends a file: the description is empty at first, and its parts are added
  let fInv = FileInvitation {fileName, fileSize, fileDigest, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Just dummyFileDescr, fileBadge = Nothing}
  case (fileConnId, fileGroup) of
    (Just acId, _) ->
      withStore (\db -> getConnectionEntity db cxt user acId) >>= \case
        RcvDirectMsgConnection _ (Just ct@Contact {contactId}) ->
          withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId fileMsgId) >>= \case
            Right (CChatItem md ChatItem {meta = CIMeta {itemId}, content})
              | sentItem md == fileSent -> receive cxt itemId (autoRcv content) $ \db -> createRcvFileTransfer db userId ct fInv Nothing Nothing chSize
            _ -> pure ()
        _ -> pure ()
    (_, Just key) ->
      withStore' (\db -> localGroupId db user key) >>= mapM_ (\groupId -> do
        gInfo <- withStore $ \db -> getGroupInfo db cxt user groupId
        m_ <- forM fileMemberId $ \mId -> withStore $ \db -> getGroupMemberByMemberId db cxt user gInfo mId
        let gmId_ = (\GroupMember {groupMemberId} -> groupMemberId) <$> m_
        withStore' (\db -> runExceptT $ getGroupChatItemBySharedMsgId db user gInfo gmId_ fileMsgId) >>= \case
          Right (CChatItem md ChatItem {meta = CIMeta {itemId}, content})
            | sentItem md == fileSent -> receive cxt itemId (autoRcv content) $ \db -> createRcvGroupFileTransfer db userId gInfo m_ FTNormal Nothing fInv Nothing Nothing chSize
          _ -> pure ())
    _ -> pure ()
  where
    receive :: StoreCxt -> Int64 -> Bool -> (DB.Connection -> ExceptT StoreError IO RcvFileTransfer) -> CM ()
    receive cxt itemId auto createFT = do
      -- E9h7 (H4): the main device of the profile downloads every file up to its limit (an answer to a request of
      -- this device is downloaded by receiveDeviceFileAnswer)
      archive <- if isJust fileReqId then pure False else maybe False (fileSize <=) <$> deviceArchiveLimit user
      fileId_ <- withStore' $ \db -> getDeviceFile db user itemId
      hasFile <- withStore' $ \db -> itemHasFile db user itemId
      case fileId_ of
        Just fileId | fileDescrPartNo > 1 -> do
          void $ withStore $ \db -> appendRcvFD db userId fileId fileDescr
          when fileDescrComplete $ ready cxt fileId auto archive
        Nothing | fileDescrPartNo == 1 && not hasFile -> do
          fileId <- withStore $ \db -> do
            RcvFileTransfer {fileId} <- createFT db
            void $ appendRcvFD db userId fileId fileDescr
            pure fileId
          -- the row is kept until the description is whole (a received file), or until the file is downloaded (a sent file)
          withStore' $ \db -> do
            createDeviceFile db user itemId fileId
            unless fileSent $ setFileItem db user fileId itemId
          when fileDescrComplete $ ready cxt fileId auto archive
        -- E9h5g: this device has its own file of the received message, without a description: the message came to
        -- this device and to the other one (the lease moved while it was delivered), and the description came to
        -- the other device only. That file takes the description that the other device gives (in the scale test of
        -- the media of a group, g-40 of cath stayed "accepted" on device 2, which got the description from no one).
        Nothing | fileDescrPartNo == 1 && hasFile && not fileSent ->
          withStore' (\db -> getItemRcvFileNoDescr db user itemId) >>= mapM_ (\fileId -> do
            void $ withStore $ \db -> appendRcvFD db userId fileId fileDescr
            withStore' $ \db -> createDeviceFile db user itemId fileId
            when fileDescrComplete $ ready cxt fileId auto archive)
        _ -> pure ()
    sentItem :: SMsgDirection d -> Bool
    sentItem = \case SMDSnd -> True; SMDRcv -> False
    ready :: StoreCxt -> Int64 -> Bool -> Bool -> CM ()
    ready cxt fileId auto archive
      | fileSent = when (fileSize <= deviceSndFileAutoSize || archive) $ do
          ft <- setFileToEncrypt =<< withStore (\db -> getRcvFileTransfer db user fileId)
          let RcvFileTransfer {cryptoArgs} = ft
          filePath <- getRcvFilePath fileId Nothing fileName False
          RcvFileDescr {fileDescrText} <- withStore $ \db -> do
            liftIO $ acceptDeviceFile db user fileId filePath
            getRcvFileDescrByRcvFileId db fileId
          -- the servers of the file are the servers that the user sends files with: they are not asked about.
          -- The file has no item yet, so it is received as a file without a conversation is.
          rd <- parseFileDescription fileDescrText
          aFileId <- withAgent $ \a -> xftpPrepareReceiveFile a (aUserId user) rd cryptoArgs True
          withStore' $ \db -> do
            updateRcvFileStatus db fileId FSConnected
            updateCIFileStatus db user fileId $ CIFSRcvTransfer 0 1
            updateRcvFileAgentId db fileId (Just $ AgentRcvFileId aFileId)
          withAgent (`xftpStartReceiveFile` aFileId)
      | otherwise = do
          withStore' $ \db -> deleteDeviceFile db user fileId
          aci <- withStore $ \db -> getChatItemByFileId db cxt user fileId
          toView $ CEvtChatItemUpdated user (itemUpdate aci)
          RcvFileTransfer {fileStatus = rcvStatus, xftpRcvFile = rcvXftp, cryptoArgs = rcvCrypto} <- withStore $ \db -> getRcvFileTransfer db user fileId
          case (rcvStatus, rcvXftp) of
            -- the own file of the message that the user (or the size) accepted before the description came (E9h5g)
            (RFSAccepted _, Just XFTPRcvFile {rcvFileDescription, userApprovedRelays}) ->
              receiveViaCompleteFD user fileId rcvFileDescription fileSize userApprovedRelays rcvCrypto
            _ -> when ((fileSize <= deviceRcvFileAutoSize && auto) || archive) $ do
              ft <- setFileToEncrypt =<< withStore (\db -> getRcvFileTransfer db user fileId)
              receiveFileEvt' user ft False Nothing Nothing >>= toView
    autoRcv :: CIContent d -> Bool
    autoRcv = \case
      CIRcvMsgContent MCImage {} -> True
      CIRcvMsgContent MCVoice {} -> True
      _ -> False

mirrorGroupChange :: User -> GroupInfo -> Maybe MemberId -> MemberId -> SharedMsgId -> (DeviceGroupChange -> DeviceGroupChange) -> CM ()
mirrorGroupChange user gInfo gcItemMemberId gcByMemberId gcMsgId change =
  (`catchAllErrors` eToView) $ do
    devices <- withStore' (`getActiveUserDevices` user)
    unless (null devices) $ do
      gcTime <- liftIO getCurrentTime
      let ch = change DeviceGroupChange {gcGroup = groupDeviceKey gInfo, gcMsgId, gcItemMemberId, gcByMemberId, gcContent = Nothing, gcDelete = Nothing, gcModerated = False, gcReaction = Nothing, gcReactionAdd = False, gcTime, gcRcvd = Nothing, gcRcvdAll = False}
      forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMGroupChange ch) `catchAllErrors` eToView

-- | The member (or the user) edited the own message of the group.
mirrorGroupItemUpdate :: User -> GroupInfo -> MemberId -> SharedMsgId -> MsgContent -> CM ()
mirrorGroupItemUpdate user gInfo memberId msgId mc = mirrorGroupChange user gInfo (Just memberId) memberId msgId $ \ch -> ch {gcContent = Just mc}

-- | After a deletion of the message of the member in the group by another member, by a moderator or by the user:
-- gives what this device did with the message (it is not here any more, or it is marked as deleted).
mirrorGroupItemDeleted :: User -> GroupInfo -> MemberId -> SharedMsgId -> MemberId -> CM ()
mirrorGroupItemDeleted user gInfo itemMemberId msgId byMemberId =
  withStore' (\db -> runExceptT $ getGroupMemberCIBySharedMsgId db user gInfo itemMemberId msgId) >>= \case
    Left _ -> deleted True False
    Right (CChatItem _ ChatItem {meta = CIMeta {itemDeleted = Just d}}) -> deleted False $ case d of CIModerated {} -> True; _ -> False
    Right _ -> pure ()
  where
    deleted full moderated = mirrorGroupChange user gInfo (Just itemMemberId) byMemberId msgId $ \ch -> ch {gcDelete = Just full, gcModerated = moderated}

mirrorGroupReaction :: User -> GroupInfo -> MemberId -> Maybe MemberId -> SharedMsgId -> MsgReaction -> Bool -> CM ()
mirrorGroupReaction user gInfo byMemberId itemMemberId msgId reaction add =
  mirrorGroupChange user gInfo itemMemberId byMemberId msgId $ \ch -> ch {gcReaction = Just reaction, gcReactionAdd = add}

-- | The receipts of the members for the messages that the user sent to the group, as this device counts them.
mirrorGroupReceipts :: User -> GroupInfo -> [AChatItem] -> CM ()
mirrorGroupReceipts user gInfo@GroupInfo {membership = GroupMember {memberId}} acis =
  forM_ acis $ \case
    AChatItem SCTGroup SMDSnd (GroupChat _ Nothing) ChatItem {meta = CIMeta {itemSharedMsgId = Just msgId, itemStatus = CISSndRcvd st progress}} ->
      mirrorGroupChange user gInfo (Just memberId) memberId msgId $ \ch -> ch {gcRcvd = Just (st == MROk), gcRcvdAll = progress == SSPComplete}
    _ -> pure ()

-- A change of a message of a group that another device of the user gives. A message that this device does not have is skipped.
receiveDeviceGroupChange :: User -> DeviceGroupChange -> CM ()
receiveDeviceGroupChange user change@DeviceGroupChange {gcGroup, gcMsgId, gcItemMemberId, gcByMemberId, gcContent, gcDelete, gcModerated, gcReaction, gcReactionAdd, gcTime, gcRcvd, gcRcvdAll} = do
  cxt <- asks storeCxt
  withStore' (\db -> localGroupId db user gcGroup) >>= mapM_ (\groupId -> do
    gInfo@GroupInfo {membership} <- withStore $ \db -> getGroupInfo db cxt user groupId
    let byUser = sameMemberId gcByMemberId membership
        cInfo = GroupChat gInfo Nothing
    byMember <- if byUser then pure membership else withStore $ \db -> getGroupMemberByMemberId db cxt user gInfo gcByMemberId
    cci_ <- withStore' $ \db -> runExceptT $ case gcItemMemberId of
      Just mId -> getGroupMemberCIBySharedMsgId db user gInfo mId gcMsgId
      Nothing -> getGroupChatItemBySharedMsgId db user gInfo Nothing gcMsgId
    when (isLeft cci_) $ keepDeviceChange user gcMsgId (DCMGroupChange change)
    forM_ cci_ $ \cci@(CChatItem md ci) -> do
      forM_ gcRcvd $ \ok -> case (md, ci) of
        (SMDSnd, ChatItem {meta = CIMeta {itemStatus = CISSndRcvd _ SSPComplete}}) -> pure ()
        (SMDSnd, _) -> do
          ci' <- withStore $ \db -> updateGroupChatItemStatus db user gInfo (chatItemId' ci) (CISSndRcvd (if ok then MROk else MRBadMsgHash) (if gcRcvdAll then SSPComplete else SSPPartial))
          toView $ CEvtChatItemsStatusesUpdated user [AChatItem SCTGroup SMDSnd cInfo ci']
        _ -> pure ()
      -- only the member that sent the message edits it
      forM_ gcContent $ \mc -> when (gcItemMemberId == Just gcByMemberId) $ case (md, ci) of
        (SMDSnd, ChatItem {content = CISndMsgContent _}) -> do
          ci' <- withStore' $ \db -> updateGroupChatItem db user groupId ci (CISndMsgContent mc) True False Nothing
          toView $ CEvtChatItemUpdated user (AChatItemUpdate SCTGroup SMDSnd cInfo ci' ci)
        (SMDRcv, ChatItem {content = CIRcvMsgContent _}) -> do
          ci' <- withStore' $ \db -> updateGroupChatItem db user groupId ci (CIRcvMsgContent mc) True False Nothing
          toView $ CEvtChatItemUpdated user (AChatItemUpdate SCTGroup SMDRcv cInfo ci' ci)
        _ -> pure ()
      forM_ gcDelete $ \full -> do
        let moderator = if gcModerated then Just byMember else Nothing
        deletions <- if full then deleteGroupCIs user gInfo Nothing [cci] moderator gcTime else markGroupCIsDeleted user gInfo Nothing [cci] moderator gcTime
        toView $ CEvtChatItemsDeleted user deletions byUser False
      forM_ gcReaction $ \reaction -> do
        reactions <- withStore' $ \db -> do
          setDeviceGroupReaction db groupId (groupMemberId' byMember) gcItemMemberId gcMsgId byUser reaction gcReactionAdd gcTime
          getGroupCIReactions db gInfo gcItemMemberId gcMsgId
        let cci' = CChatItem md ci {reactions}
            r
              | byUser = ACIReaction SCTGroup SMDSnd cInfo $ CIReaction CIGroupSnd cci' gcTime reaction
              | otherwise = ACIReaction SCTGroup SMDRcv cInfo $ CIReaction (CIGroupRcv byMember) cci' gcTime reaction
        toView $ CEvtChatItemReaction user gcReactionAdd r)

-- | Gives the lists of chats of the profile to the other devices of the user, when the user changed them.
syncDeviceTags :: User -> CM ()
syncDeviceTags user = (`catchAllErrors` eToView) $ do
  devices <- withStore' (`getActiveUserDevices` user)
  unless (null devices) $ do
    tags <- withStore' $ \db -> exportDeviceTags db user
    forM_ devices $ \Device {agentConnId = AgentConnId acId} -> sendDeviceChatMsg acId (DCMTags tags) `catchAllErrors` eToView

-- | Tells the other devices of the user that the user read the messages of the contact on this device.
mirrorContactRead :: User -> Contact -> CM ()
mirrorContactRead user Contact {contactId, activeConn} = case activeConn of
  Just Connection {agentConnId} -> mirrorRead user (Left contactId) (Just agentConnId) Nothing
  _ -> pure ()

-- | The same for the messages of the group.
mirrorGroupRead :: User -> GroupInfo -> CM ()
mirrorGroupRead user gInfo@GroupInfo {groupId} = mirrorRead user (Right groupId) Nothing (Just $ groupDeviceKey gInfo)

mirrorRead :: User -> Either Int64 Int64 -> Maybe AgentConnId -> Maybe Text -> CM ()
mirrorRead user chat readConnId readGroup = (`catchAllErrors` eToView) $ do
  devices <- withStore' (`getActiveUserDevices` user)
  unless (null devices) $
    withStore' (\db -> getReadTime db user chat) >>= mapM_ (\(readTime, msgIds) ->
      forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
        sendDeviceChatMsg acId (DCMRead DeviceRead {readConnId, readGroup, readTime, readMsgIds = Just msgIds}) `catchAllErrors` eToView)

-- The user read the messages on another device: the messages that this device has up to that time are read,
-- and the disappearing messages among them start to disappear.
receiveDeviceRead :: User -> DeviceRead -> CM ()
receiveDeviceRead user DeviceRead {readConnId, readGroup, readTime, readMsgIds} = do
  cxt <- asks storeCxt
  ts <- liftIO getCurrentTime
  case (readConnId, readGroup) of
    (Just acId, _) ->
      withStore (\db -> getConnectionEntity db cxt user acId) >>= \case
        RcvDirectMsgConnection _ (Just ct@Contact {contactId}) -> do
          (itemIds, unread) <- withStore' $ \db -> getUnreadItemIds db user (Left contactId) readTime readMsgIds
          forM_ (L.nonEmpty itemIds) $ \itemIds' -> do
            timedItems <- withStore' $ \db -> do
              timedItems <- updateDirectChatItemsReadList db user contactId itemIds'
              setDirectChatItemsDeleteAt db user contactId timedItems ts
            forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, itemId) deleteAt
            toView $ CEvtDeviceItemsRead user (AChatInfo SCTDirect $ DirectChat ct) itemIds unread
        _ -> pure ()
    (_, Just key) ->
      withStore' (\db -> localGroupId db user key) >>= mapM_ (\groupId -> do
        gInfo <- withStore $ \db -> getGroupInfo db cxt user groupId
        (itemIds, unread) <- withStore' $ \db -> getUnreadItemIds db user (Right groupId) readTime readMsgIds
        forM_ (L.nonEmpty itemIds) $ \itemIds' -> do
          (timedItems, gInfo') <- withStore $ \db -> do
            (timedItems, gInfo') <- updateGroupChatItemsReadList db cxt user gInfo Nothing itemIds'
            timedItems' <- liftIO $ setGroupChatItemsDeleteAt db user groupId timedItems ts
            pure (timedItems', gInfo')
          forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (ChatRef CTGroup groupId Nothing, itemId) deleteAt
          toView $ CEvtDeviceItemsRead user (AChatInfo SCTGroup $ GroupChat gInfo' Nothing) itemIds unread)
    _ -> pure ()

itemUpdate :: AChatItem -> AChatItemUpdate
itemUpdate (AChatItem c d cInfo ci) = AChatItemUpdate c d cInfo ci ci

-- Media on demand between the devices (E9h, H3; design: research/E9h-history-media-sync.md, section 4).
--
-- A device that does not have the file of a message (it came as history, or the description of the file expired on
-- the router of the contact) asks the other devices of the user for it (DCMFileReq): the main device first, then the
-- others, one after another. A device that has the file complete uploads it again to the file servers of the user
-- (for one recipient, with a new key: the agent encrypts it as any file that the user sends) and answers with
-- DCMFile with the id of the request; the asking device adds it to the message and downloads it, and says when the
-- download ended (DCMFileGot): the uploading device deletes the file from the file servers then, or after a time
-- without progress (deviceFileUploadLimit). A device that does not have it answers DCMFileNone. When every device
-- said that it does not have the file, the message shows that it is not available, and it is not asked for again.
-- The contact, its routers and its file servers see nothing of it: the request and the answers go between the
-- devices, and the file goes through the file servers of the user.

-- The seconds that a device waits for the answer of the device that it asked for a file: when the user asks again
-- after this time and no answer came, the next device is asked (a device with an earlier version does not answer).
-- 600, or for a client when a test set it.
deviceFileReqWait :: TVar (M.Map String Int)
deviceFileReqWait = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceFileReqWait #-}

-- The seconds without progress (from the last progress of the upload, or its end) after which a file that this
-- device uploaded for another device is deleted from the file servers when that device did not say that its
-- download ended. 900, or for a client when a test set it.
deviceFileUploadLimit :: TVar (M.Map String Int)
deviceFileUploadLimit = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceFileUploadLimit #-}

setDeviceFileReqWait :: ChatController -> Maybe Int -> IO ()
setDeviceFileReqWait = setBundleSetting deviceFileReqWait

setDeviceFileUploadLimit :: ChatController -> Maybe Int -> IO ()
setDeviceFileUploadLimit = setBundleSetting deviceFileUploadLimit

-- For the tests: the clients (clientKey) that do with a request for a file what a version before H3 does (see
-- DCMUnknown): they do not answer.
deviceFileReqOff :: TVar (S.Set String)
deviceFileReqOff = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceFileReqOff #-}

setDeviceFileReqOff :: ChatController -> Bool -> IO ()
#if defined(dbPostgres)
setDeviceFileReqOff _ _ = pure ()
#else
setDeviceFileReqOff ChatController {chatStore = DBStore {dbFilePath}} off = atomically $ modifyTVar' deviceFileReqOff $ (if off then S.insert else S.delete) dbFilePath
#endif

deviceFileReqIsOff :: CM Bool
deviceFileReqIsOff = S.member <$> clientKey <*> liftIO (readTVarIO deviceFileReqOff)

-- The requests of a client for files are made and answered one at a time.
deviceFileLocks :: TVar (M.Map String (TMVar ()))
deviceFileLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceFileLocks #-}

-- A file larger than this is not uploaded for another device (the soft limit of the file size of the apps).
deviceFileMaxSize :: Integer
deviceFileMaxSize = 1073741824

-- The statuses of a file that is on this device, and of a file on its way to it.
fileHereStatuses, fileComingStatuses :: [Text]
fileHereStatuses = ["rcv_complete", "snd_stored", "snd_transfer", "snd_complete"]
fileComingStatuses = ["rcv_accepted", "rcv_transfer", "rcv_warning"]

-- The reasons of DCMFileNone after which no device is asked again.
fileNoneFinal :: [Text]
fileNoneFinal = ["notHere", "deleted", "tooLarge"]

-- | The message of a file as the devices name it (as DeviceFile does), with its item here.
data FileItemRef = FileItemRef
  { firItemId :: Int64,
    firConnId :: Maybe AgentConnId,
    firGroup :: Maybe Text,
    firMemberId :: Maybe MemberId,
    firMsgId :: SharedMsgId,
    firSent :: Bool
  }

rcvMemberId :: CIDirection 'CTGroup d -> Maybe MemberId
rcvMemberId = \case
  CIGroupRcv GroupMember {memberId} -> Just memberId
  _ -> Nothing

msgDirSent :: SMsgDirection d -> Bool
msgDirSent = \case
  SMDSnd -> True
  SMDRcv -> False

fileItemRef :: User -> ChatRef -> Int64 -> CM FileItemRef
fileItemRef user (ChatRef cType chatId scope) itemId = do
  cxt <- asks storeCxt
  case (cType, scope) of
    (CTDirect, _) -> do
      ct <- withStore $ \db -> getContact db cxt user chatId
      connId <- case ct of
        Contact {activeConn = Just Connection {agentConnId}} -> pure agentConnId
        _ -> throwCmdError "the contact has no connection"
      CChatItem md ChatItem {meta = CIMeta {itemSharedMsgId}} <- withStore $ \db -> getDirectChatItem db user chatId itemId
      msgId <- maybe (throwCmdError "the message has no id") pure itemSharedMsgId
      pure FileItemRef {firItemId = itemId, firConnId = Just connId, firGroup = Nothing, firMemberId = Nothing, firMsgId = msgId, firSent = msgDirSent md}
    (CTGroup, _) -> do
      gInfo <- withStore $ \db -> getGroupInfo db cxt user chatId
      CChatItem md ChatItem {chatDir, meta = CIMeta {itemSharedMsgId}} <- withStore $ \db -> getGroupChatItem db user gInfo itemId
      msgId <- maybe (throwCmdError "the message has no id") pure itemSharedMsgId
      pure FileItemRef {firItemId = itemId, firConnId = Nothing, firGroup = Just $ groupDeviceKey gInfo, firMemberId = rcvMemberId chatDir, firMsgId = msgId, firSent = msgDirSent md}
    _ -> throwCmdError "a file can be asked for in a conversation with a contact or in a group"

-- | The file of a message that this device does not have (the command /_device file): it is downloaded from the
-- router of the contact when the description is fresh (the message is younger than the time the router keeps a
-- file), otherwise the other devices are asked for it (see askDeviceFile).
requestDeviceFile :: User -> ChatRef -> Int64 -> CM ChatResponse
requestDeviceFile user chatRef itemId = do
  checkDevicesSupported
  ref <- fileItemRef user chatRef itemId
  withClientLock deviceFileLocks (decideDeviceFile user ref True) >>= \case
    Left (st, d_) -> pure $ CRDeviceFile user itemId st d_
    -- outside the lock: the receive takes the lock of the file
    Right (fileId, fileName) -> do
      if firSent ref
        then startDeviceSndDownload user fileId fileName
        else do
          ft <- setFileToEncrypt =<< withStore (\db -> getRcvFileTransfer db user fileId)
          receiveFileEvt' user ft False Nothing Nothing >>= toView
      pure $ CRDeviceFile user itemId "downloading" Nothing

-- | E9h8. /freceive (the tap on a file in the apps) of a file that this device knows only from the history of
-- another device (createHistoryRcvFile): this device has no description of it, so the other devices are asked for it,
-- as by /_device file, and the answer is that of /_device file (deviceFile). Any other file is received as before.
receiveHistoryFileOr :: User -> Int64 -> CM ChatResponse -> CM ChatResponse
receiveHistoryFileOr cmdUser@User {userId = cmdUserId} fileId receive
  | not devicesSupported = receive
  | otherwise =
      -- E9h8b: also the record of a file that the user sent from another device (getHistorySndFile)
      withStore' (\db -> getHistoryRcvFile db fileId >>= maybe (getHistorySndFile db fileId) (pure . Just)) >>= \case
        Just (uId, itemId, ctId_, gId_)
          | Just chatRef <- historyFileChat ctId_ gId_ -> do
              -- the user of the command, as /_device file has it: a user read again from the database can differ
              -- in what the terminal shows of it (the flags of the active user)
              user <- if uId == cmdUserId then pure cmdUser else withStore (`getUser` uId)
              requestDeviceFile user chatRef itemId
        _ -> receive
  where
    historyFileChat (Just ctId) _ = Just $ ChatRef CTDirect ctId Nothing
    historyFileChat _ (Just gId) = Just $ ChatRef CTGroup gId Nothing
    historyFileChat _ _ = Nothing

-- | E9h8. A received message that this device knows only from the history of another device (a page, or the copy of
-- the profile) gets a record of its file as an offered file without a description (as the invitation of a contact
-- before its description comes): the apps show it with its name and size, and the tap on it asks the other devices
-- for it (receiveHistoryFileOr). Upstream's states only: the file is "rcv_invitation" until a device gives it
-- (clearItemFileForAnswer then replaces the record). Not for a file that the user sent: a sent item has no state
-- that offers a download. Not when the item has a file record. An error leaves the item without one (as before).
createHistoryRcvFile :: DB.Connection -> User -> Int64 -> (UserId -> FileInvitation -> ExceptT StoreError IO RcvFileTransfer) -> DeviceHistoryFile -> IO ()
createHistoryRcvFile db user@User {userId} itemId createFT DeviceHistoryFile {hfName, hfSize, hfDigest} =
  unlessM (itemHasFile db user itemId) $
    void $ runExceptT $ do
      RcvFileTransfer {fileId} <- createFT userId FileInvitation {fileName = hfName, fileSize = hfSize, fileDigest = hfDigest, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Just dummyFileDescr, fileBadge = Nothing}
      liftIO $ setHistoryRcvFile db user fileId itemId hfDigest

-- | E9h8b. A file that the user sent (from another device) of a message that this device knows only from the history:
-- the item shows it as a file on another device (historySndFileStatus), and the tap on it asks the other devices for
-- it (receiveHistoryFileOr), as for a received file (createHistoryRcvFile). When a device gives it, the downloaded
-- file replaces that record (attachDeviceSndFile). Not when the item has a record of a file.
createHistorySndFileOf :: DB.Connection -> User -> Int64 -> Maybe Int64 -> Maybe Int64 -> Integer -> DeviceHistoryFile -> IO ()
createHistorySndFileOf db user itemId ctId_ gId_ chSize DeviceHistoryFile {hfName, hfSize, hfDigest} =
  createHistorySndFile db user itemId ctId_ gId_ chSize hfName hfSize hfDigest

-- | What this device does for the file of the message (with the lock): Left - the state (a device was asked, or
-- nothing is to be done); Right - the file (its record and name) is downloaded with the description that this
-- device has (not when the description failed: fromPeer is False).
decideDeviceFile :: User -> FileItemRef -> Bool -> CM (Either (Text, Maybe Device) (Int64, String))
decideDeviceFile user ref@FileItemRef {firItemId = itemId} fromPeer = do
  file_ <- withStore' $ \db -> getItemFileRow db user itemId
  req_ <- withStore' $ \db -> getDeviceFileReqByItem db user itemId
  now <- liftIO getCurrentTime
  wait <- bundleSetting deviceFileReqWait 600
  -- the first word of the status (the progress of a transfer and the error of a failure follow it)
  let status = T.takeWhile (/= ' ') <$> (file_ >>= \ItemFileRow {ifStatus} -> ifStatus)
      fullStatus = file_ >>= \ItemFileRow {ifStatus} -> ifStatus
      askedDevice :: Maybe Int64 -> CM (Maybe Device)
      askedDevice = \case
        Just dId -> either (const Nothing) Just <$> withStore' (\db -> runExceptT $ getDevice db user dId)
        Nothing -> pure Nothing
      askedState d_ = (if maybe False (deviceOffline now) d_ then "offline" else "asking", d_)
  case req_ of
    _ | maybe False (`elem` fileHereStatuses) status -> pure $ Left ("here", Nothing)
    _ | maybe False (`elem` fileComingStatuses) status -> pure $ Left ("downloading", Nothing)
    Just DeviceFileReqRow {dfrState = "unavailable"} -> pure $ Left ("unavailable", Nothing)
    Just DeviceFileReqRow {dfrState = "answered", dfrDeviceId} -> (\d_ -> Left ("downloading", d_)) <$> askedDevice dfrDeviceId
    Just DeviceFileReqRow {dfrState = "asking", dfrDeviceId, dfrAskedAt = Just askedAt}
      | diffUTCTime now askedAt < fromIntegral wait -> Left . askedState <$> askedDevice dfrDeviceId
    -- E9h7: a download that failed while the router still has the file (not AUTH or no file) is not asked for from
    -- the other devices; a file that the devices were asked for before is (its download from a device failed)
    Nothing | status == Just "rcv_error" && not (maybe False fileGoneStatus fullStatus) -> pure $ Left ("error", Nothing)
    _ -> do
      fresh <- if fromPeer then peerDescrFresh now file_ else pure Nothing
      case fresh of
        Just f -> pure $ Right f
        Nothing -> do
          -- the device that did not answer in its time is not asked again in this round
          let tried = case req_ of
                Just DeviceFileReqRow {dfrState = "asking", dfrDeviceId = Just dId, dfrTried} -> addFileTried dfrTried dId "noAnswer"
                _ -> ""
          hist_ <- withStore' $ \db -> getHistoryFile db user itemId
          let digest = (file_ >>= \ItemFileRow {ifDigest} -> ifDigest) <|> (hist_ >>= \DeviceHistoryFile {hfDigest} -> hfDigest)
          Left <$> askDeviceFile user itemId (fileReqOf ref digest) tried
  where
    -- the description that this device has is of the router of the contact (a received file) or of the file servers
    -- of the user (a file that the user sent from another device), and the file is younger than they keep it
    peerDescrFresh now = \case
      Just ItemFileRow {ifFileId, ifName, ifStatus = Just "rcv_invitation", ifExpiresAt, ifCreatedAt}
        | now < fromMaybe (addUTCTime 172800 ifCreatedAt) ifExpiresAt ->
            withStore' (\db -> runExceptT $ getRcvFileTransfer db user ifFileId) >>= \case
              Right RcvFileTransfer {xftpRcvFile = Just XFTPRcvFile {rcvFileDescription = RcvFileDescr {fileDescrComplete = True}}} -> pure $ Just (ifFileId, ifName)
              _ -> pure Nothing
      _ -> pure Nothing

fileReqOf :: FileItemRef -> Maybe FileDigest -> DeviceFileReq
fileReqOf FileItemRef {firConnId, firGroup, firMemberId, firMsgId, firSent} freqDigest =
  DeviceFileReq {freqId = "", freqConnId = firConnId, freqGroup = firGroup, freqMemberId = firMemberId, freqMsgId = firMsgId, freqSent = firSent, freqDigest}

-- | Asks the next device that did not say no in this round (tried) for the file: the main device first, then the
-- others. When no device is left: "unavailable" when every device said that it does not have the file (it is not
-- asked for again), "failed" otherwise (a device could give it later: the user can ask again). With the lock.
askDeviceFile :: User -> Int64 -> DeviceFileReq -> Text -> CM (Text, Maybe Device)
askDeviceFile user itemId req tried = do
  devices <- withStore' (`getActiveUserDevices` user)
  mainId <- withStore' (`getMainDevice` user)
  now <- liftIO getCurrentTime
  reqId <- liftIO $ UUID.toText <$> V4.nextRandom
  let said = fileTried tried
      (mains, others) = partition (\Device {deviceId} -> Just deviceId == mainId) devices
      req' = req {freqId = reqId}
      row st dId_ = DeviceFileReqRow {dfrReqId = reqId, dfrItemId = itemId, dfrState = st, dfrDeviceId = dId_, dfrTried = tried, dfrFileId = Nothing, dfrReq = safeDecodeUtf8 $ LB.toStrict $ J.encode req', dfrAskedAt = Just now}
  case filter (\Device {deviceId} -> deviceId `notElem` map fst said) (mains <> others) of
    d@Device {deviceId = dId, agentConnId = AgentConnId acId} : _ -> do
      withStore' $ \db -> setDeviceFileReq db user $ row "asking" (Just dId)
      sendDeviceChatMsg acId $ DCMFileReq req'
      pure (if deviceOffline now d then "offline" else "asking", Just d)
    [] -> do
      let st = if not (null said) && all ((`elem` fileNoneFinal) . snd) said && all (\Device {deviceId} -> deviceId `elem` map fst said) devices then "unavailable" else "failed"
      withStore' $ \db -> setDeviceFileReq db user $ row st Nothing
      pure (st, Nothing)

-- A device from which this device has had no message for 3 minutes is shown as offline (the device answers a
-- request that it got at once, with its acknowledgement).
deviceOffline :: UTCTime -> Device -> Bool
deviceOffline now Device {lastSeen} = maybe True (\t -> diffUTCTime now t > 180) lastSeen

-- The devices that said no in this round, with their reasons: "<device id>:<reason>", separated by commas.
fileTried :: Text -> [(Int64, Text)]
fileTried = mapMaybe said . filter (not . T.null) . T.splitOn ","
  where
    said t = case T.splitOn ":" t of
      [i, reason] -> (\n -> (n, reason)) <$> readMaybe (T.unpack i)
      _ -> Nothing

addFileTried :: Text -> Int64 -> Text -> Text
addFileTried tried dId reason = (if T.null tried then "" else tried <> ",") <> T.pack (show dId) <> ":" <> reason

-- | The answer of the device that was asked: it does not give the file. The next device is asked.
receiveDeviceFileNone :: User -> Device -> DeviceFileNone -> CM ()
receiveDeviceFileNone user Device {deviceId = dId} DeviceFileNone {noneReqId, noneReason} =
  withClientLock deviceFileLocks $
    withStore' (\db -> getDeviceFileReqById db user noneReqId) >>= mapM_ (\DeviceFileReqRow {dfrItemId, dfrState, dfrDeviceId, dfrTried, dfrReq} ->
      when (dfrState == "asking" && dfrDeviceId == Just dId) $ do
        let reason = if noneReason `elem` fileNoneFinal then noneReason else "retryLater"
        askNextFile user dfrItemId dfrReq $ addFileTried dfrTried dId reason)

askNextFile :: User -> Int64 -> Text -> Text -> CM ()
askNextFile user itemId reqJson tried = case J.eitherDecodeStrict' (encodeUtf8 reqJson) of
  Right req -> do
    (st, d_) <- askDeviceFile user itemId req tried
    toView $ CEvtDeviceFile user itemId st d_
  Left _ -> pure ()

-- | A part of the description of the file that the device uploaded for the request of this device: the file is the
-- file of the message (instead of a file of the message that is not complete) and is downloaded whatever its size.
receiveDeviceFileAnswer :: User -> Device -> Text -> DeviceFile -> CM ()
receiveDeviceFileAnswer user device@Device {deviceId = dId} reqId f@DeviceFile {fileName, fileSent, fileDigest, fileDescr = FileDescr {fileDescrPartNo, fileDescrComplete}} =
  withClientLock deviceFileLocks $ withStore' (\db -> getDeviceFileReqById db user reqId) >>= mapM_ answer
  where
    answer r@DeviceFileReqRow {dfrItemId = itemId, dfrState, dfrDeviceId, dfrTried, dfrReq, dfrFileId}
      | dfrDeviceId /= Just dId = pure ()
      | dfrState == "asking" && fileDescrPartNo == 1 =
          if digestDiffers dfrReq
            then do
              -- not the file of the message: the device deletes its upload, and the next device is asked
              withDevice $ \acId -> sendDeviceChatMsg acId $ DCMFileGot reqId
              askNextFile user itemId dfrReq $ addFileTried dfrTried dId "deleted"
            else do
              withStore' $ \db -> clearItemFileForAnswer db user itemId
              receiveDeviceFile user f
              fileId_ <- withStore' $ \db -> getItemFileId db user itemId
              withStore' $ \db -> setDeviceFileReq db user r {dfrState = "answered", dfrFileId = fileId_}
              when fileDescrComplete $ startAnswerDownload fileId_
              toView $ CEvtDeviceFile user itemId "downloading" (Just device)
      | dfrState == "answered" && fileDescrPartNo > 1 = do
          receiveDeviceFile user f
          when fileDescrComplete $ startAnswerDownload dfrFileId
      | otherwise = pure ()
    digestDiffers reqJson = case (J.eitherDecodeStrict' (encodeUtf8 reqJson), fileDigest) of
      (Right DeviceFileReq {freqDigest = Just d}, Just d') -> d /= d'
      _ -> False
    withDevice a = (`catchAllErrors` \_ -> pure ()) $ do
      Device {agentConnId = AgentConnId acId} <- withStore $ \db -> getDevice db user dId
      a acId
    -- receiveDeviceFile downloads only the small files without asking: this file was asked for
    startAnswerDownload = mapM_ $ \fileId -> do
      ft@RcvFileTransfer {fileStatus} <- withStore $ \db -> getRcvFileTransfer db user fileId
      when (fileStatus == RFSNew) $
        if fileSent
          then startDeviceSndDownload user fileId fileName
          else do
            ft' <- setFileToEncrypt ft
            -- the file servers are those of the user
            receiveFileEvt' user ft' True Nothing Nothing >>= toView

-- | Downloads the file that the user sent from another device (its description is whole): as receiveDeviceFile does
-- for such a file up to deviceSndFileAutoSize.
startDeviceSndDownload :: User -> Int64 -> String -> CM ()
startDeviceSndDownload user fileId fileName = do
  ft <- setFileToEncrypt =<< withStore (\db -> getRcvFileTransfer db user fileId)
  let RcvFileTransfer {cryptoArgs} = ft
  filePath <- getRcvFilePath fileId Nothing fileName False
  RcvFileDescr {fileDescrText} <- withStore $ \db -> do
    liftIO $ acceptDeviceFile db user fileId filePath
    getRcvFileDescrByRcvFileId db fileId
  rd <- parseFileDescription fileDescrText
  aFileId <- withAgent $ \a -> xftpPrepareReceiveFile a (aUserId user) rd cryptoArgs True
  withStore' $ \db -> do
    updateRcvFileStatus db fileId FSConnected
    updateCIFileStatus db user fileId $ CIFSRcvTransfer 0 1
    updateRcvFileAgentId db fileId (Just $ AgentRcvFileId aFileId)
  withAgent (`xftpStartReceiveFile` aFileId)

-- | The download of a file ended (not of a bundle): when it was the answer of a device to a request, that device is
-- told (it deletes its upload), and when the download failed the next device is asked. When the description of the
-- router of the contact (or of another device) failed with AUTH (the router does not have the file any more), the
-- other devices are asked for it.
deviceFileRcvEvent :: User -> Int64 -> AEvent 'AERcvFile -> CM ()
deviceFileRcvEvent user fileId rcvEvent = when devicesSupported $ (`catchAllErrors` eToView) $ case rcvEvent of
  RFDONE _ -> void $ answerEnded True
  RFERR e -> do
    wasAnswer <- answerEnded False
    case e of
      _ | fileGoneFromRouter e && not wasAnswer -> askAfterAuth
      _ -> pure ()
  _ -> pure ()
  where
    answerEnded ok =
      withClientLock deviceFileLocks $
        withStore' (\db -> getDeviceFileReqByFile db user fileId) >>= \case
          Nothing -> pure False
          Just DeviceFileReqRow {dfrReqId, dfrItemId, dfrDeviceId, dfrTried, dfrReq} -> do
            forM_ dfrDeviceId $ \dId -> (`catchAllErrors` \_ -> pure ()) $ do
              Device {agentConnId = AgentConnId acId} <- withStore $ \db -> getDevice db user dId
              sendDeviceChatMsg acId $ DCMFileGot dfrReqId
            if ok
              then withStore' $ \db -> deleteDeviceFileReq db user dfrReqId
              else askNextFile user dfrItemId dfrReq $ maybe dfrTried (\dId -> addFileTried dfrTried dId "retryLater") dfrDeviceId
            pure True
    askAfterAuth = do
      devices <- withStore' (`getActiveUserDevices` user)
      unless (null devices) $ do
        itemId_ <- withStore' $ \db -> getFileItemId db user fileId
        forM_ itemId_ $ \itemId ->
          withStore' (\db -> getItemChat db user itemId) >>= mapM_ (\itemChat -> do
            let chatRef_ = case itemChat of
                  (Just ctId, _) -> Just $ ChatRef CTDirect ctId Nothing
                  (_, Just gId) -> Just $ ChatRef CTGroup gId Nothing
                  _ -> Nothing
            -- a message without an id is not asked for
            forM_ chatRef_ $ \chatRef -> (`catchAllErrors` \_ -> pure ()) $ do
              ref <- fileItemRef user chatRef itemId
              withClientLock deviceFileLocks (decideDeviceFile user ref False) >>= \case
                Left (st, d_) -> toView $ CEvtDeviceFile user itemId st d_
                Right _ -> pure ())

-- | A device asks for the file of a message (with the lock of its messages: not processed again when the chat stops
-- before it is recorded; the upload is in another thread). The file is uploaded once for a request.
answerDeviceFileReq :: User -> Device -> DeviceFileReq -> CM ()
answerDeviceFileReq user Device {deviceId = dId, agentConnId = AgentConnId acId} req@DeviceFileReq {freqId, freqConnId, freqGroup, freqMemberId, freqMsgId, freqSent, freqDigest} = do
  endStaleFileUploads user `catchAllErrors` \_ -> pure ()
  existing <- withStore' $ \db -> getDeviceFileUploadByReq db user dId freqId
  when (isNothing existing) $ void . forkIO $ answer `catchAllErrors` \e -> eToView e >> none "retryLater"
  where
    answer =
      reqItemId >>= \case
        Nothing -> none "notHere"
        Just itemId ->
          withStore' (\db -> getItemFileRow db user itemId) >>= \case
            Just ItemFileRow {ifStatus = Just st, ifPath, ifCryptoArgs, ifName, ifSize, ifDigest}
              | st `elem` fileHereStatuses -> case ifPath of
                  Nothing -> none "deleted"
                  Just path
                    | ifSize > deviceFileMaxSize -> none "tooLarge"
                    | otherwise -> do
                        let src = CryptoFile path ifCryptoArgs
                        -- a file that is not on the disk any more, or cannot be read
                        tryAllErrors (cryptoFileDigest src) >>= \case
                          Left _ -> none "deleted"
                          Right digest
                            | maybe False (/= digest) (freqDigest <|> ifDigest) -> none "deleted"
                            | otherwise -> upload src ifName ifSize digest
            _ -> none "notHere"
    none reason = sendDeviceChatMsg acId $ DCMFileNone DeviceFileNone {noneReqId = freqId, noneReason = reason}
    reqItemId :: CM (Maybe Int64)
    reqItemId = case (freqConnId, freqGroup) of
      (Just connId, _) ->
        withStore' (\db -> getContactIdByConn db user connId) >>= \case
          Nothing -> pure Nothing
          Just contactId ->
            withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId freqMsgId) >>= \case
              Right (CChatItem md ChatItem {meta = CIMeta {itemId}}) | msgDirSent md == freqSent -> pure $ Just itemId
              _ -> pure Nothing
      (_, Just key) -> do
        cxt <- asks storeCxt
        withStore' (\db -> localGroupId db user key) >>= \case
          Nothing -> pure Nothing
          Just groupId -> do
            gInfo <- withStore $ \db -> getGroupInfo db cxt user groupId
            m_ <- forM freqMemberId $ \mId -> withStore $ \db -> getGroupMemberByMemberId db cxt user gInfo mId
            let gmId_ = (\GroupMember {groupMemberId} -> groupMemberId) <$> m_
            withStore' (\db -> runExceptT $ getGroupChatItemBySharedMsgId db user gInfo gmId_ freqMsgId) >>= \case
              Right (CChatItem md ChatItem {meta = CIMeta {itemId}}) | msgDirSent md == freqSent -> pure $ Just itemId
              _ -> pure Nothing
      _ -> pure Nothing
    upload (CryptoFile path cfArgs) name size digest = do
      fsPath <- ExceptT $ Right <$> toFSFilePath path
      aFileId <- withAgent $ \a -> xftpPrepareSendFile a (aUserId user) (CryptoFile fsPath cfArgs) (roundedFDCount 1) Nothing
      chSize <- asks $ fileChunkSize . config
      -- the record of the upload has no item, and not the path of the file of the message: nothing that ends the
      -- record touches that file
      withStore' $ \db -> do
        FileTransferMeta {fileId} <- createSndFileTransferXFTP db user Nothing (CryptoFile "device-file" Nothing) (xftpFileInvitation "device-file" size dummyFileDescr) (AgentSndFileId aFileId) Nothing chSize
        createDeviceFileUpload db user fileId dId freqId (safeDecodeUtf8 $ LB.toStrict $ J.encode req) name size (Just digest)
      withAgent (`xftpStartSendFile` aFileId)
      staleLater user

-- the uploads that did not progress in their time are ended after it
staleLater :: User -> CM ()
staleLater user = do
  limit <- bundleSetting deviceFileUploadLimit 900
  void . forkIO $ (liftIO (threadDelay $ (limit + 1) * 1000000) >> endStaleFileUploads user) `catchAllErrors` \_ -> pure ()

-- | The event of the agent for a file that this device uploads for a request of another device; False for any other
-- file. When the upload ends, the device gets the description (DCMFile with the id of the request).
deviceFileUploadSndEvent :: User -> FileTransferMeta -> AEvent 'AESndFile -> CM Bool
deviceFileUploadSndEvent user FileTransferMeta {fileId} sndEvent =
  withStore' (\db -> getDeviceFileUpload db fileId) >>= \case
    Nothing -> pure False
    Just (dId, reqJson, name, size, digest, _) -> do
      (`catchAllErrors` eToView) $ do
        Device {agentConnId = AgentConnId acId} <- withStore $ \db -> getDevice db user dId
        let req_ = J.eitherDecodeStrict' (encodeUtf8 reqJson)
            none = forM_ req_ $ \DeviceFileReq {freqId} -> sendDeviceChatMsg acId $ DCMFileNone DeviceFileNone {noneReqId = freqId, noneReason = "retryLater"}
        case sndEvent of
          SFPROG {} -> withStore' $ \db -> touchDeviceFileUpload db fileId False
          SFDONE sndDescr rfds _ -> do
            -- the description of the sender: the file is deleted from the file servers with it
            withStore' $ \db -> do
              setSndFTPrivateSndDescr db user fileId (safeDecodeUtf8 $ strEncode sndDescr) Nothing
              touchDeviceFileUpload db fileId True
            case (rfds, req_) of
              (rfd : _, Right DeviceFileReq {freqId, freqConnId, freqGroup, freqMemberId, freqMsgId, freqSent}) -> do
                forM_ (splitFileDescr deviceDescrPartSize deviceDescrPartSize $ safeDecodeUtf8 $ strEncode rfd) $ \fileDescr ->
                  sendDeviceChatMsg acId $ DCMFile DeviceFile {fileConnId = freqConnId, fileGroup = freqGroup, fileMemberId = freqMemberId, fileMsgId = freqMsgId, fileSent = freqSent, fileName = name, fileSize = size, fileDigest = digest, fileDescr, fileReqId = Just freqId}
                staleLater user
              _ -> none >> endDeviceFileUpload user fileId
          SFERR _ -> none >> endDeviceFileUpload user fileId
          _ -> pure ()
      pure True

-- | E9h7b: the event of the agent for the file of a message that was not sent; False for any other file. The upload of
-- the file of a message starts before the message is sent (sendContactContentMessages, sendGroupContentMessages_):
-- when the agent refuses the message because another device of the user has the conversation (CONN NOT_HELD), the
-- message is sent again with a new upload of its file, or it waits and gets a new upload when it is sent. The first
-- upload has no item then. It is not a standalone upload (/_upload has no conversation): nothing of it is shown (no
-- "upload complete" with a link, no redirect file), its file is deleted from the file servers when the upload ends,
-- and its record is deleted (not the file on the disk: the message that is sent again uses it).
-- With the lock of the conversation (processAgentMsgSndFile), which the send holds: the item of a message that was
-- sent is there by then.
unsentFileSndEvent :: User -> Maybe ChatRef -> FileTransferMeta -> AEvent 'AESndFile -> CM Bool
unsentFileSndEvent user cRef_ FileTransferMeta {fileId, xftpRedirectFor, xftpSndFile} sndEvent
  | isNothing cRef_ || isJust xftpRedirectFor = pure False
  | otherwise = do
      cxt <- asks storeCxt
      withStore (\db -> lookupChatItemByFileId db cxt user fileId) >>= \case
        Just _ -> pure False
        Nothing -> do
          (`catchAllErrors` eToView) $ case sndEvent of
            SFDONE sndDescr _ _ -> do
              forM_ xftpSndFile $ \XFTPSndFile {agentSndFileId = AgentSndFileId aFileId} ->
                withAgent $ \a -> liftIO $ xftpDeleteSndFileRemote a (aUserId user) aFileId sndDescr
              withStore' (`deleteBundleFileRow` fileId)
            SFERR _ -> withStore' (`deleteBundleFileRow` fileId)
            _ -> pure ()
          pure True

-- | E9h7c: the send of messages to the contact (with the lock of the contact), where the agent refuses the messages
-- because another device of the user took the conversation (CONN NOT_HELD). The uploads of their files started
-- before the messages went to the agent (sendContactContentMessages), and no item has them. Before, they ran to their
-- end and were deleted then (unsentFileSndEvent, E9h7b); now they are stopped at once: the message that is sent
-- again (sendHeld), or that waits and is sent later, gets a new upload. Only the uploads that this send started are
-- stopped: the files of the contact without an item that were made since it started (under the lock of the contact,
-- which every send of a message to the contact holds, no other send starts one). The error is given on as it was.
-- The send itself costs nothing more (no query: only the time is taken; the files are read after a refusal, which
-- only a user with other devices gets), and without devices (PostgreSQL) the send runs as it is.
withUnsentUploadsCancelled :: User -> ContactId -> CM a -> CM a
withUnsentUploadsCancelled user contactId action
  | not devicesSupported = action
  | otherwise = do
      started <- liftIO getCurrentTime
      action `catchError` \e -> do
        case e of
          ChatErrorAgent {agentError = CONN NOT_HELD _} -> (`catchAllErrors` eToView) $ do
            unsent <- withStore' $ \db -> getUnsentSndFiles db user contactId started
            forM_ unsent cancelUpload
          _ -> pure ()
        throwError e
  where
    -- an upload that ended already (a small file) is deleted from the file servers; one that did not is stopped
    cancelUpload (fileId, AgentSndFileId aFileId) = do
      done_ <- withAgent (`xftpGetSndFileDone` aFileId) `catchAllErrors` \_ -> pure Nothing
      withAgent $ \a -> liftIO $ case done_ of
        Just (SFDONE sndDescr _ _) -> xftpDeleteSndFileRemote a (aUserId user) aFileId sndDescr
        _ -> xftpDeleteSndFileInternal a aFileId
      withStore' (`deleteBundleFileRow` fileId)

-- | The device that asked says that its download of the file ended: the upload is deleted from the file servers.
receiveDeviceFileGot :: User -> Device -> Text -> CM ()
receiveDeviceFileGot user Device {deviceId = dId} reqId =
  withStore' (\db -> getDeviceFileUploadByReq db user dId reqId) >>= mapM_ (endDeviceFileUpload user)

-- | Ends a file that this device uploaded for another device: deleted from the file servers (an upload that did not
-- end is stopped), and its record is deleted. The file of the message is not touched.
endDeviceFileUpload :: User -> Int64 -> CM ()
endDeviceFileUpload user fileId = do
  ft_ <- withStore' $ \db -> runExceptT $ getFileTransferMeta db user fileId
  forM_ ft_ $ \FileTransferMeta {xftpSndFile} ->
    forM_ xftpSndFile $ \XFTPSndFile {agentSndFileId = AgentSndFileId aFileId, privateSndFileDescr} -> (`catchAllErrors` \_ -> pure ()) $ do
      sfd_ <- maybe (pure Nothing) (\t -> either (const Nothing) Just <$> tryAllErrors (parseFileDescription t)) privateSndFileDescr
      case sfd_ of
        Just sfd -> withAgent $ \a -> liftIO $ xftpDeleteSndFileRemote a (aUserId user) aFileId sfd
        Nothing -> withAgent $ \a -> liftIO $ xftpDeleteSndFileInternal a aFileId
  withStore' $ \db -> deleteBundleFileRow db fileId >> deleteDeviceFileUpload db fileId

endStaleFileUploads :: User -> CM ()
endStaleFileUploads user = do
  limit <- bundleSetting deviceFileUploadLimit 900
  ts <- liftIO getCurrentTime
  stale <- withStore' $ \db -> getStaleDeviceFileUploads db user $ addUTCTime (negate $ fromIntegral limit) ts
  forM_ stale $ endDeviceFileUpload user

-- | The router does not have the file (any more): AUTH (the file was deleted or expired), or no file on it (E9h7).
-- Only then are the other devices asked for it; a download that failed in another way is not (the router has it).
fileGoneFromRouter :: AgentErrorType -> Bool
fileGoneFromRouter = \case
  XFTP _ XFTP.AUTH -> True
  XFTP _ XFTP.NO_FILE -> True
  _ -> False

-- | The same for the status of a file whose download failed (ci_file_status): "rcv_error auth", or no file on the
-- router (agentFileError keeps other errors as their text).
fileGoneStatus :: Text -> Bool
fileGoneStatus st = case T.words st of
  "rcv_error" : "auth" : _ -> True
  "rcv_error" : "other" : rest -> any ("NO_FILE" `T.isInfixOf`) rest && any ("XFTP" `T.isInfixOf`) rest
  _ -> False

-- The main device as the archive of the files of the profile (E9h7, H4; design: research/E9h-history-media-sync.md,
-- section 4.4 and decision 1).
--
-- The main device of the profile downloads without asking every file that it gets a description for, from the
-- contact or a member (archiveRcvFile) or from another device (receiveDeviceFile), up to its limit (100 MB, or what
-- the user set with /_device archive); a larger file when the user asks for it. The other devices download as before
-- (the images and voice messages that the apps download). When the router no longer has the file (the main device
-- was offline past the time the router keeps it, and another device fetched it meanwhile), the download fails with
-- AUTH and the main device asks the other devices for it (askAfterAuth: the request of H3, in the other direction).
-- A file that no device has is recorded as such (device_file_reqs 'unavailable'): it expired before any device
-- fetched it. The contacts, the members and their routers see nothing new: the main device downloads with the
-- description that it has, as the device that the user taps it on would, and a file from another device comes
-- through the file servers of the user.

-- The size up to which the main device downloads a file without asking, when the user did not set it: 100 MB.
deviceArchiveDefault :: Integer
deviceArchiveDefault = 104857600

-- | The limit of the main device: Nothing when this device is not the main device of a profile with other devices,
-- or has no folder for the files (a terminal client without one would download into the folder of downloads).
deviceArchiveLimit :: User -> CM (Maybe Integer)
deviceArchiveLimit user
  | not devicesSupported = pure Nothing
  | otherwise = do
      folder <- chatReadVar filesFolder
      (devices, mainId, limit_) <- withStore' $ \db -> (,,) <$> getActiveUserDevices db user <*> getMainDevice db user <*> getDeviceArchiveLimit db user
      pure $ if isJust folder && not (null devices) && isNothing mainId then Just (fromMaybe deviceArchiveDefault limit_) else Nothing

-- | A file of the contact or of a member that came to this device with its message: the main device downloads it up
-- to its limit (with the description of the contact or the member, when it is whole: as an accepted file).
archiveRcvFile :: User -> RcvFileTransfer -> CM ()
archiveRcvFile user ft@RcvFileTransfer {fileStatus, xftpRcvFile, fileProhibited, fileInvitation = FileInvitation {fileSize}} =
  when (fileStatus == RFSNew && isJust xftpRcvFile && isNothing fileProhibited) $ (`catchAllErrors` eToView) $
    deviceArchiveLimit user >>= mapM_ (\limit -> when (fileSize <= limit) $ do
      encrypt <- chatReadVar encryptLocalFiles
      ft' <- if encrypt then setFileToEncrypt ft else pure ft
      receiveFileEvt' user ft' False Nothing Nothing >>= toView)

-- | /_device archive: whether this device is the archive, its limit (set when given), the files that it did not
-- fetch and those that expired before any device fetched them.
deviceArchive :: User -> Maybe Integer -> CM ChatResponse
deviceArchive user limit_ = do
  checkDevicesSupported
  forM_ limit_ $ \l -> withStore' $ \db -> setDeviceArchiveLimit db user (max 0 l)
  archive_ <- deviceArchiveLimit user
  (limit, (notFetched, expired)) <- withStore' $ \db -> (,) <$> getDeviceArchiveLimit db user <*> getArchiveCounts db user
  pure $ CRDeviceArchive user (isJust archive_) (fromMaybe deviceArchiveDefault limit) notFetched expired

-- The contact as the other devices get it; with the incognito profile of the user, when there is one.
deviceContactOf :: User -> Contact -> CM (Maybe DeviceContact)
deviceContactOf User {userId} ct@Contact {activeConn} = forM (deviceContact ct) $ \c ->
  case activeConn >>= \Connection {customUserProfileId} -> customUserProfileId of
    Nothing -> pure c
    Just pId -> do
      p <- withStore $ \db -> getProfileById db userId pId
      pure (c :: DeviceContact) {contactIncognito = Just $ fromLocalProfile p}

deviceContact :: Contact -> Maybe DeviceContact
deviceContact Contact {profile = ctProfile@LocalProfile {localAlias}, activeConn, userPreferences, contactUsed, chatDeleted} = case activeConn of
  Just Connection {agentConnId, connStatus, connChatVersion, peerChatVRange, pqSupport, connectionCode}
    | connStatus == ConnReady || connStatus == ConnSndReady ->
        Just DeviceContact {contactConnId = agentConnId, contactProfile = fromLocalProfile ctProfile, contactAlias = localAlias, chatVersion = connChatVersion, peerVRange = peerChatVRange, contactPQSupport = pqSupport, contactUserPrefs = Just userPreferences, contactShown = Just contactUsed, contactChatDeleted = Just chatDeleted, contactIncognito = Nothing, contactCode = connectionCode}
  _ -> Nothing

-- History by request (E9h, H1 and H2): a device asks another device of the profile for the older messages of a
-- conversation, a page at a time (DCMHistoryReq), and the device that is asked gives what it has (DCMHistory, then
-- DCMHistoryEnd). A device keeps how far back it has each conversation (DeviceHistoryState).
-- The conversations: with a contact (H1), a group and the private notes (H2). A message of a page comes with what
-- it has besides its content: the marks "edited" and "deleted", its reactions, the name and the size of its file
-- (DeviceHistoryMore, H2).
-- The contact, its routers and the file routers see nothing of it: the messages go between the devices only.

-- The number of messages of a page that a device asks for when the user does not say, and gives at most.
deviceHistoryPage :: Int
deviceHistoryPage = 200

-- The length of the messages (their JSON) in one DCMHistory message: with the rest of the message it stays under
-- deviceMsgCompressOver, so it fits a message of the agent whatever its content is. A message that is longer
-- alone (it has the preview of an image) goes alone, compressed, as it does when it is new.
deviceHistoryPartSize :: Int
deviceHistoryPartSize = 11000

-- For the tests: the clients (clientKey) that do with the history messages what a version before them does with
-- them (see DCMUnknown): they do not answer and keep nothing.
deviceHistoryOff :: TVar (S.Set String)
deviceHistoryOff = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceHistoryOff #-}

setDeviceHistoryOff :: ChatController -> Bool -> IO ()
#if defined(dbPostgres)
setDeviceHistoryOff _ _ = pure ()
#else
setDeviceHistoryOff ChatController {chatStore = DBStore {dbFilePath}} off = atomically $ modifyTVar' deviceHistoryOff $ (if off then S.insert else S.delete) dbFilePath
#endif

deviceHistoryIsOff :: CM Bool
deviceHistoryIsOff = S.member <$> clientKey <*> liftIO (readTVarIO deviceHistoryOff)

-- The devices of a client (clientKey) that answered a request for a group or for the notes as the version that
-- has the history of the conversations with contacts only does (see DeviceHistoryEnd): they are not asked for a
-- group or for the notes again. Not kept when the app stops: such a device can have the next version by then.
deviceHistoryOld :: TVar (S.Set (String, Int64))
deviceHistoryOld = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceHistoryOld #-}

historyOldDevices :: CM [Int64]
historyOldDevices = do
  key <- clientKey
  olds <- liftIO $ readTVarIO deviceHistoryOld
  pure [dId | (k, dId) <- S.toList olds, k == key]

historyTried :: Text -> [Int64]
historyTried = mapMaybe (readMaybe . T.unpack) . T.splitOn ","

-- The conversation of a history as the devices name it in a request (the connection of the contact, the key of
-- the group, or the notes), and as the apps get it.
data HistoryRef = HistoryRef
  { refChat :: HistoryChat,
    refConnId :: Maybe AgentConnId,
    refGroup :: Maybe Text,
    refNotes :: Bool,
    refInfo :: AChatInfo
  }

-- Nothing: this device does not have the conversation (any more), or the contact has no connection.
historyRef :: User -> HistoryChat -> CM (Maybe HistoryRef)
historyRef user hChat = do
  cxt <- asks storeCxt
  case hChat of
    HCDirect contactId ->
      withStore' (\db -> runExceptT $ getContact db cxt user contactId) >>= \case
        Right ct@Contact {activeConn = Just Connection {agentConnId}} ->
          pure $ Just HistoryRef {refChat = hChat, refConnId = Just agentConnId, refGroup = Nothing, refNotes = False, refInfo = AChatInfo SCTDirect $ DirectChat ct}
        _ -> pure Nothing
    HCGroup groupId ->
      withStore' (\db -> runExceptT $ getGroupInfo db cxt user groupId) >>= \case
        Right g -> pure $ Just HistoryRef {refChat = hChat, refConnId = Nothing, refGroup = Just $ groupDeviceKey g, refNotes = False, refInfo = AChatInfo SCTGroup $ GroupChat g Nothing}
        Left _ -> pure Nothing
    HCNotes noteFolderId ->
      withStore' (\db -> runExceptT $ getNoteFolder db user noteFolderId) >>= \case
        Right nf -> pure $ Just HistoryRef {refChat = hChat, refConnId = Nothing, refGroup = Nothing, refNotes = True, refInfo = AChatInfo SCTLocal $ LocalChat nf}
        Left _ -> pure Nothing

-- | Asks another device of the user for the messages of the conversation that are older than the ones that this
-- device has. The answer comes later (CEvtDeviceHistory), or when the device is online again: the request waits
-- for it as every message between the devices does. A command that is repeated before the answer asks again, with
-- a new id: the answer to the request before it is not counted, and its messages are here once (they have ids).
-- The conversation is with a contact, a group (not a conversation with a member or with the admins in it) or the
-- private notes.
requestDeviceHistory :: User -> ChatRef -> Maybe Int -> CM ChatResponse
requestDeviceHistory user (ChatRef cType chatId scope) count_ = do
  checkDevicesSupported
  hChat <- case (cType, scope) of
    (CTDirect, _) -> pure $ HCDirect chatId
    (CTGroup, Nothing) -> pure $ HCGroup chatId
    (CTLocal, _) -> pure $ HCNotes chatId
    _ -> throwCmdError "earlier messages can be asked for a contact, a group or the private notes"
  hRef@HistoryRef {refInfo} <- historyRef user hChat >>= maybe (throwCmdError "no such conversation, or the contact has no connection") pure
  st_ <- withStore' $ \db -> getDeviceHistory db user hChat
  if maybe False hsComplete st_
    then pure $ CRDeviceHistory user refInfo Nothing True
    else do
      (d_, done) <- withClientLock deviceHistoryLocks $ askDeviceHistory user hRef st_ $ max 1 $ min deviceHistoryPage $ fromMaybe deviceHistoryPage count_
      -- the background copy goes on with this conversation first, and watches the time of the request
      whenM historySyncOn $ do
        withStore' $ \db -> setDeviceHistoryAsked db user hChat
        startDeviceHistorySync user
      pure $ CRDeviceHistory user refInfo d_ done

-- | Sends the request for the page before the oldest message that this device has to the next device that did not
-- say that it has nothing before it: the main device first (it has the conversations while the user does not use
-- another device), then the others. A device that did not answer a request in its time (deviceHistoryWait) is not
-- asked for a while. When every device said that it has nothing before the message, no device has more: the
-- history of the conversation is complete on this device (the second value).
askDeviceHistory :: User -> HistoryRef -> Maybe DeviceHistoryState -> Int -> CM (Maybe Device, Bool)
askDeviceHistory user HistoryRef {refChat = hChat, refConnId, refGroup, refNotes} st_ n = do
  devices <- withStore' (`getActiveUserDevices` user)
  mainId <- withStore' (`getMainDevice` user)
  (beforeMsgId, beforeTs) <- case st_ of
    Just DeviceHistoryState {hsBeforeMsgId, hsBeforeTs} | isJust hsBeforeMsgId || isJust hsBeforeTs -> pure (hsBeforeMsgId, hsBeforeTs)
    _ -> maybe (Nothing, Nothing) (\(msgId, ts) -> (msgId, Just ts)) <$> withStore' (\db -> getOldestHistoryItem db user hChat)
  skipIds <- historySkipped
  -- a device that does not know the history of groups and notes is asked for the conversations with contacts only
  oldIds <- if isJust refConnId then pure [] else historyOldDevices
  let triedIds = maybe [] (historyTried . hsTried) st_
      (mains, others) = partition (\Device {deviceId} -> Just deviceId == mainId) devices
      st' = DeviceHistoryState {hsBeforeMsgId = beforeMsgId, hsBeforeTs = beforeTs, hsComplete = False, hsReqId = Nothing, hsReqDeviceId = Nothing, hsReqCount = Nothing, hsTried = maybe "" hsTried st_}
  case filter (\Device {deviceId} -> deviceId `notElem` triedIds && deviceId `notElem` skipIds && deviceId `notElem` oldIds) (mains <> others) of
    d@Device {deviceId = dId, agentConnId = AgentConnId acId} : _ -> do
      reqId <- liftIO $ UUID.toText <$> V4.nextRandom
      withStore' $ \db -> setDeviceHistory db user hChat st' {hsReqId = Just reqId, hsReqDeviceId = Just dId, hsReqCount = Just n}
      sendDeviceChatMsg acId $ DCMHistoryReq DeviceHistoryReq {histReqId = reqId, histConnId = refConnId, histBeforeMsgId = beforeMsgId, histBeforeTs = beforeTs, histCount = n, histGroup = refGroup, histNotes = if refNotes then Just True else Nothing}
      pure (Just d, False)
    [] -> do
      let done = not (null devices) && all (\Device {deviceId} -> deviceId `elem` triedIds) devices
      when done $ withStore' $ \db -> setDeviceHistory db user hChat st' {hsComplete = True}
      pure (Nothing, done)

-- | Gives the device the page that it asked for: the messages in as few messages between the devices as they fit
-- (they are numbered and wait for the device as all the others, see sendDeviceChatMsg), from the older to the
-- newer, and then the end of the page. A conversation that this device does not have, or has nothing older of,
-- is answered with the end alone. In the thread that processes the request: when the chat stops before the request
-- is recorded as processed, it comes again and is answered again.
answerDeviceHistory :: User -> Device -> DeviceHistoryReq -> CM ()
answerDeviceHistory user Device {agentConnId = AgentConnId acId} DeviceHistoryReq {histReqId, histConnId, histBeforeMsgId, histBeforeTs, histCount, histGroup, histNotes} =
  case (histConnId, histGroup, histNotes) of
    (Just connId, _, _) -> do
      (older, hItems) <-
        withStore' (\db -> getContactIdByConn db user connId) >>= \case
          Nothing -> pure (False, [])
          Just contactId -> do
            itemIds <- withStore' $ \db -> getHistoryItemIds db user (HCDirect contactId) histBeforeMsgId histBeforeTs (n + 1)
            -- a record that cannot be read is not in the page
            hItems <- withStore' $ \db -> fmap catMaybes . forM (take n itemIds) $ \itemId ->
              runExceptT (getDirectChatItem db user contactId itemId) >>= \case
                Right cci -> forM (deviceHistoryItem connId cci) $ \i -> (\extra -> i {histMore = extra}) <$> itemHistoryMore db user (Left contactId) cci
                Left _ -> pure Nothing
            pure (length itemIds > n, hItems)
      forM_ (historyParts $ reverse hItems) $ \p -> sendPage p Nothing Nothing
      -- the messages are from the newest: the last one is the oldest
      case reverse hItems of
        DeviceHistoryItem {histItem = DeviceItem {itemMsgId, itemTime}} : _ -> sendEnd (length hItems) itemMsgId (Just itemTime) older
        [] -> sendEnd 0 Nothing Nothing older
    (_, Just groupKey, _) -> do
      cxt <- asks storeCxt
      g_ <- withStore' $ \db ->
        localGroupId db user groupKey >>= \case
          Just groupId -> either (const Nothing) Just <$> runExceptT (getGroupInfo db cxt user groupId)
          Nothing -> pure Nothing
      (older, hItems) <- case g_ of
        Nothing -> pure (False, [])
        Just gInfo@GroupInfo {groupId} -> do
          -- with the whole second of its oldest message: see getHistoryGroupPage
          (itemIds, older) <- withStore' $ \db -> getHistoryGroupPage db user groupId histBeforeMsgId histBeforeTs n
          hItems <- withStore' $ \db -> fmap catMaybes . forM itemIds $ \itemId ->
            runExceptT (getGroupChatItem db user gInfo itemId) >>= \case
              Right cci -> forM (deviceGroupHistoryItem gInfo cci) $ \i -> (\extra -> i {ghMore = extra}) <$> itemHistoryMore db user (Right groupId) cci
              Left _ -> pure Nothing
          pure (older, hItems)
      forM_ (historyParts $ reverse hItems) $ \p -> sendPage [] (Just p) Nothing
      case reverse hItems of
        DeviceGroupHistoryItem {ghItem = DeviceGroupItem {groupItemMsgId, groupItemTime}} : _ -> sendEnd (length hItems) groupItemMsgId (Just groupItemTime) older
        [] -> sendEnd 0 Nothing Nothing older
    (_, _, Just True) -> do
      -- again is the number of the notes of the second of the request, which the device can have: see getHistoryNoteIds
      (again, older, hNotes) <-
        withStore' (\db -> runExceptT $ getUserNoteFolderId db user) >>= \case
          Left _ -> pure (0, False, [])
          Right noteFolderId -> do
            (again, itemIds, older) <- withStore' $ \db -> getHistoryNoteIds db user noteFolderId histBeforeTs n
            hNotes <- withStore' $ \db -> fmap catMaybes . forM itemIds $ \itemId ->
              either (const Nothing) deviceHistoryNote <$> runExceptT (getLocalChatItem db user noteFolderId itemId)
            pure (again, older, hNotes)
      forM_ (historyParts $ reverse hNotes) $ \p -> sendPage [] Nothing (Just p)
      case reverse hNotes of
        -- the notes of the second of the request alone are not older notes: the place of the device does not move
        DeviceHistoryNote {hnNote = DeviceNote {noteTime}} : _ | length hNotes > again -> sendEnd (length hNotes - again) Nothing (Just noteTime) older
        _ -> sendEnd 0 Nothing Nothing older
    _ -> sendEnd 0 Nothing Nothing False
  where
    n = max 1 $ min deviceHistoryPage histCount
    sendPage :: [DeviceHistoryItem] -> Maybe [DeviceGroupHistoryItem] -> Maybe [DeviceHistoryNote] -> CM ()
    sendPage pageItems pageGroupItems pageNotes =
      sendDeviceChatMsg acId (DCMHistory DeviceHistoryPage {pageReqId = histReqId, pageItems, pageGroupItems, pageNotes}) `catchAllErrors` eToView
    sendEnd :: Int -> Maybe SharedMsgId -> Maybe UTCTime -> Bool -> CM ()
    sendEnd endCount endOldestMsgId endOldestTs endMore =
      sendDeviceChatMsg acId $ DCMHistoryEnd DeviceHistoryEnd {endReqId = histReqId, endConnId = histConnId, endCount, endOldestMsgId, endOldestTs, endMore, endGroup = histGroup, endNotes = histNotes}

-- A message of the conversation as a message of a page: the same record as a new message has (text, the message
-- of a file with its preview, the message it answers, the time to disappear), with its place and its state here.
deviceHistoryItem :: AgentConnId -> CChatItem 'CTDirect -> Maybe DeviceHistoryItem
deviceHistoryItem itemConnId = \case
  CChatItem SMDSnd ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, itemStatus, createdAt = sortTs}, content = CISndMsgContent mc, quotedItem} ->
    let histRcvd = case itemStatus of
          CISSndRcvd r _ -> Just (r == MROk)
          _ -> Nothing
     in Just DeviceHistoryItem {histItem = DeviceItem {itemConnId, itemSent = True, itemMsgId = itemSharedMsgId, itemContent = mc, itemTime = itemTs, itemQuote = directQuote <$> quotedItem, itemTtl = timedTtl itemTimed, itemDeleteAt = timedDeleteAt itemTimed, itemSortTs = Nothing, itemFile = Nothing}, histSortTs = Just sortTs, histRcvd, histUnread = Nothing, histMore = Nothing}
  CChatItem SMDRcv ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, itemStatus, createdAt = sortTs}, content = CIRcvMsgContent mc, quotedItem} ->
    let histUnread = case itemStatus of
          CISRcvNew -> Just True
          _ -> Nothing
     in Just DeviceHistoryItem {histItem = DeviceItem {itemConnId, itemSent = False, itemMsgId = itemSharedMsgId, itemContent = mc, itemTime = itemTs, itemQuote = directQuote <$> quotedItem, itemTtl = timedTtl itemTimed, itemDeleteAt = timedDeleteAt itemTimed, itemSortTs = Nothing, itemFile = Nothing}, histSortTs = Just sortTs, histRcvd = Nothing, histUnread, histMore = Nothing}
  _ -> Nothing

-- A message of the group as a message of a page (as deviceHistoryItem): of the user, or of a member. A message
-- that the group shows without a member (of a channel) is not in a page.
deviceGroupHistoryItem :: GroupInfo -> CChatItem 'CTGroup -> Maybe DeviceGroupHistoryItem
deviceGroupHistoryItem gInfo = \case
  CChatItem SMDSnd ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, itemStatus}, content = CISndMsgContent mc, quotedItem} ->
    let (ghRcvd, ghRcvdAll) = case itemStatus of
          CISSndRcvd r progress -> (Just (r == MROk), Just (progress == SSPComplete))
          _ -> (Nothing, Nothing)
     in Just DeviceGroupHistoryItem {ghItem = groupItem Nothing itemSharedMsgId mc itemTs quotedItem itemTimed, ghRcvd, ghRcvdAll, ghUnread = Nothing, ghMore = Nothing}
  CChatItem SMDRcv ChatItem {chatDir = CIGroupRcv GroupMember {memberId}, meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, itemStatus}, content = CIRcvMsgContent mc, quotedItem} ->
    let ghUnread = case itemStatus of
          CISRcvNew -> Just True
          _ -> Nothing
     in Just DeviceGroupHistoryItem {ghItem = groupItem (Just memberId) itemSharedMsgId mc itemTs quotedItem itemTimed, ghRcvd = Nothing, ghRcvdAll = Nothing, ghUnread, ghMore = Nothing}
  _ -> Nothing
  where
    groupItem :: Maybe MemberId -> Maybe SharedMsgId -> MsgContent -> UTCTime -> Maybe (CIQuote 'CTGroup) -> Maybe CITimed -> DeviceGroupItem
    groupItem itemMemberId groupItemMsgId groupItemContent groupItemTime quoted timed =
      DeviceGroupItem {itemGroupKey = groupDeviceKey gInfo, itemMemberId, groupItemMsgId, groupItemContent, groupItemTime, groupItemQuote = groupQuote <$> quoted, groupItemTtl = timedTtl timed, groupItemDeleteAt = timedDeleteAt timed}

-- A private note as a note of a page: a text note without a file, as the devices give the new notes.
deviceHistoryNote :: CChatItem 'CTLocal -> Maybe DeviceHistoryNote
deviceHistoryNote = \case
  CChatItem SMDSnd ChatItem {meta = CIMeta {itemTs, createdAt = sortTs}, content = CISndMsgContent mc, file = Nothing} ->
    Just DeviceHistoryNote {hnNote = DeviceNote {noteContent = mc, noteTime = itemTs}, hnSortTs = Just sortTs}
  _ -> Nothing

-- What the message has besides its content on this device (see DeviceHistoryMore), Nothing when it has none of it:
-- most messages add nothing to a page.
itemHistoryMore :: DB.Connection -> User -> Either ContactId GroupId -> CChatItem c -> IO (Maybe DeviceHistoryMore)
itemHistoryMore db user chatId (CChatItem _ ChatItem {meta = CIMeta {itemId, itemSharedMsgId, itemEdited, itemDeleted}}) = do
  rs <- maybe (pure []) (getHistoryReactions db chatId) itemSharedMsgId
  f <- getHistoryFile db user itemId
  let deleted = historyDeleted <$> itemDeleted
  pure $
    if not itemEdited && isNothing deleted && null rs && isNothing f
      then Nothing
      else Just DeviceHistoryMore {moreEdited = if itemEdited then Just True else Nothing, moreDeleted = deleted, moreReactions = if null rs then Nothing else Just rs, moreFile = f}

-- The mark of a message that is shown as deleted. (The messages of a blocked member are not in a page.)
historyDeleted :: CIDeleted c -> DeviceHistoryDeleted
historyDeleted = \case
  CIDeleted ts -> DeviceHistoryDeleted {delTime = ts, delByMemberId = Nothing}
  CIBlocked ts -> DeviceHistoryDeleted {delTime = ts, delByMemberId = Nothing}
  CIBlockedByAdmin ts -> DeviceHistoryDeleted {delTime = ts, delByMemberId = Nothing}
  CIModerated ts GroupMember {memberId} -> DeviceHistoryDeleted {delTime = ts, delByMemberId = Just memberId}

-- The messages of a page in parts of deviceHistoryPartSize, in their order: a part is one message between the devices.
historyParts :: forall a. J.ToJSON a => [a] -> [[a]]
historyParts = go [] 0
  where
    go :: [a] -> Int -> [a] -> [[a]]
    go acc _ [] = [reverse acc | not (null acc)]
    go acc len (i : rest)
      | not (null acc) && len + l > deviceHistoryPartSize = reverse acc : go [i] l rest
      | otherwise = go (i : acc) (len + l) rest
      where
        l = fromIntegral $ LB.length $ J.encode i

-- | The messages of a page that this device asked for, of the kind of its conversation.
-- The messages of a group of members that this device does not have are not kept (receiveDeviceGroupHistoryItem):
-- they are counted, and the page gives one line of the log for them, not an error for each (E9h4).
receiveDeviceHistoryPage :: User -> DeviceHistoryPage -> CM ()
receiveDeviceHistoryPage user DeviceHistoryPage {pageItems, pageGroupItems, pageNotes} = do
  forM_ pageItems $ \i -> receiveDeviceHistoryItem user i `catchAllErrors` eToView
  skips <- forM (fromMaybe [] pageGroupItems) $ \i -> receiveDeviceGroupHistoryItem user i `catchAllErrors` (\e -> eToView e $> False)
  let unknown = length $ filter id skips
  when (unknown > 0) $ logWarn $ "device: " <> T.pack (show unknown) <> " message(s) of a page of the history of a group are not kept: of members that this device does not have in the group"
  forM_ (fromMaybe [] pageNotes) $ \i -> receiveDeviceHistoryNote user i `catchAllErrors` eToView

-- A message of a page that this device asked for. It is kept unless this device has it (by its id: a page that
-- comes twice, or from two devices, changes nothing) or the user cleared the conversation after it. It is not a new
-- message: it gets the place in the conversation that it has on the device that gave it (the conversation is in
-- the order of created_at, which for a new message is the time when this device got it), it is read unless it is
-- unread there, the conversation does not move in the list of chats, and the user is not notified. It gets the
-- marks and the reactions that it has there (DeviceHistoryMore); what is known of its file is kept
-- (createHistoryFile). The changes of the message that came before it (see keepDeviceChange) are made after that:
-- a change that the device already counted is made twice, and making it twice changes nothing.
receiveDeviceHistoryItem :: User -> DeviceHistoryItem -> CM ()
receiveDeviceHistoryItem user DeviceHistoryItem {histItem = DeviceItem {itemConnId, itemSent, itemMsgId, itemContent, itemTime, itemQuote, itemTtl, itemDeleteAt}, histSortTs, histRcvd, histUnread, histMore} = do
  cxt <- asks storeCxt
  withStore (\db -> getConnectionEntity db cxt user itemConnId) >>= \case
    RcvDirectMsgConnection _ (Just ct@Contact {contactId}) -> forM_ itemMsgId $ \smId -> do
      cleared <- clearedAt user ("@" <> safeDecodeUtf8 (let AgentConnId acId = itemConnId in acId)) itemTime
      unless cleared $ do
        let sortTs = fromMaybe itemTime histSortTs
        chSize <- asks $ fileChunkSize . config
        -- in one transaction: this device can get the same message from a device or from the contact at this moment
        itemId_ <- withStore $ \db ->
          liftIO (runExceptT $ getDirectChatItemBySharedMsgId db user contactId smId) >>= \case
            Right _ -> pure Nothing
            Left _ -> do
              itemId <-
                if itemSent
                  then do
                    let content = CISndMsgContent itemContent
                    itemId <- liftIO $ createNewChatItemNoMsg db user (CDDirectSnd ct) False content (Just smId) (ciContentHasLink content Nothing) Nothing itemTime sortTs
                    void $ updateDirectChatItemStatus db user ct itemId $ maybe (CISSndSent SSPComplete) (\ok -> CISSndRcvd (if ok then MROk else MRBadMsgHash) SSPComplete) histRcvd
                    pure itemId
                  else do
                    let content = CIRcvMsgContent itemContent
                    itemId <- liftIO $ createNewChatItemNoMsg db user (CDDirectRcv ct) False content (Just smId) (ciContentHasLink content Nothing) Nothing itemTime sortTs
                    unless (histUnread == Just True) $ void $ updateDirectChatItemStatus db user ct itemId CISRcvRead
                    pure itemId
              liftIO $ forM_ itemQuote $ setItemQuote db itemId
              liftIO $ forM_ itemTtl $ \ttl -> setItemTimed db itemId ttl itemDeleteAt
              liftIO $ forM_ histMore $ \DeviceHistoryMore {moreEdited, moreDeleted, moreReactions, moreFile} -> do
                when (moreEdited == Just True) $ setItemEdited db itemId
                forM_ moreDeleted $ \DeviceHistoryDeleted {delTime} -> setItemMarkedDeleted db itemId delTime Nothing
                forM_ (fromMaybe [] moreReactions) $ \DeviceHistoryReaction {hrReaction, hrSent, hrTime} -> addDeviceReaction db contactId smId hrSent hrReaction hrTime
                forM_ moreFile $ createHistoryFile db user itemId itemSent
              -- E9h8: a received file that the history tells of is offered (to ask the other devices for it)
              liftIO $ unless itemSent $ forM_ (histMore >>= moreFile) $ createHistoryRcvFile db user itemId (\uId fInv -> createRcvFileTransfer db uId ct fInv Nothing Nothing chSize)
              -- E9h8b: a file that the user sent is shown as on another device (to ask the devices for it)
              liftIO $ when itemSent $ forM_ (histMore >>= moreFile) $ createHistorySndFileOf db user itemId (Just contactId) Nothing chSize
              pure $ Just itemId
        forM_ itemId_ $ \itemId -> do
          forM_ (itemTtl >> itemDeleteAt) $ startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, itemId)
          applyPendingChanges user (Just smId)
    _ -> pure ()

-- A message of a group of a page that this device asked for: as receiveDeviceHistoryItem. A group is in the order
-- of the times of its messages, so the message has its place by its time. The message of a member that this
-- device does not have in the group is not kept (as a new message of the group from another device is not): it is
-- not an error, the result is True for it (the page counts them, see receiveDeviceHistoryPage).
receiveDeviceGroupHistoryItem :: User -> DeviceGroupHistoryItem -> CM Bool
receiveDeviceGroupHistoryItem user DeviceGroupHistoryItem {ghItem = DeviceGroupItem {itemGroupKey, itemMemberId, groupItemMsgId, groupItemContent, groupItemTime, groupItemQuote, groupItemTtl, groupItemDeleteAt}, ghRcvd, ghRcvdAll, ghUnread, ghMore} = do
  cxt <- asks storeCxt
  gId_ <- withStore' (\db -> localGroupId db user itemGroupKey)
  case (gId_, groupItemMsgId) of
    (Just gId, Just smId) -> do
      gInfo <- withStore $ \db -> getGroupInfo db cxt user gId
      member_ <- forM itemMemberId $ \mId -> withStore' $ \db -> runExceptT $ getGroupMemberByMemberId db cxt user gInfo mId
      case member_ of
        Just (Left SEGroupMemberNotFoundByMemberId {}) -> pure True
        Just (Left e) -> throwError $ ChatErrorStore e
        Just (Right m) -> False <$ keepGroupItem cxt gId smId gInfo (Just m)
        Nothing -> False <$ keepGroupItem cxt gId smId gInfo Nothing
    _ -> pure False
  where
    keepGroupItem cxt gId smId gInfo@GroupInfo {membership} m_ = do
      cleared <- clearedAt user ("#" <> itemGroupKey) groupItemTime
      unless cleared $ do
        let gmId_ = groupMemberId' <$> m_
        -- the moderator that deleted the message, when this device has that member
        byGmId_ <- case ghMore >>= moreDeleted >>= delByMemberId of
          Just mId -> (Just . groupMemberId' <$> withStore (\db -> getGroupMemberByMemberId db cxt user gInfo mId)) `catchAllErrors` \_ -> pure Nothing
          Nothing -> pure Nothing
        chSize <- asks $ fileChunkSize . config
        -- in one transaction, as for a contact
        itemId_ <- withStore $ \db ->
          liftIO (runExceptT $ getGroupChatItemBySharedMsgId db user gInfo gmId_ smId) >>= \case
            Right _ -> pure Nothing
            Left _ -> do
              itemId <- case m_ of
                Nothing -> do
                  let content = CISndMsgContent groupItemContent
                  itemId <- liftIO $ createNewChatItemNoMsg db user (CDGroupSnd gInfo Nothing) False content (Just smId) (ciContentHasLink content Nothing) Nothing groupItemTime groupItemTime
                  void $ updateGroupChatItemStatus db user gInfo itemId $ maybe (CISSndSent SSPComplete) (\ok -> CISSndRcvd (if ok then MROk else MRBadMsgHash) (if ghRcvdAll == Just True then SSPComplete else SSPPartial)) ghRcvd
                  pure itemId
                Just m -> do
                  let content = CIRcvMsgContent groupItemContent
                  itemId <- liftIO $ createNewChatItemNoMsg db user (CDGroupRcv gInfo Nothing m) False content (Just smId) (ciContentHasLink content Nothing) Nothing groupItemTime groupItemTime
                  unless (ghUnread == Just True) $ void $ updateGroupChatItemStatus db user gInfo itemId CISRcvRead
                  pure itemId
              liftIO $ forM_ groupItemQuote $ setItemQuote db itemId
              liftIO $ forM_ groupItemTtl $ \ttl -> setItemTimed db itemId ttl groupItemDeleteAt
              liftIO $ forM_ ghMore $ \DeviceHistoryMore {moreEdited, moreDeleted, moreFile} -> do
                when (moreEdited == Just True) $ setItemEdited db itemId
                forM_ moreDeleted $ \DeviceHistoryDeleted {delTime} -> setItemMarkedDeleted db itemId delTime byGmId_
                forM_ moreFile $ createHistoryFile db user itemId (isNothing m_)
              -- E9h8: as for a contact
              liftIO $ forM_ m_ $ \m -> forM_ (ghMore >>= moreFile) $ createHistoryRcvFile db user itemId (\uId fInv -> createRcvGroupFileTransfer db uId gInfo (Just m) FTNormal Nothing fInv Nothing Nothing chSize)
              -- E9h8b: as for a contact
              liftIO $ when (isNothing m_) $ forM_ (ghMore >>= moreFile) $ createHistorySndFileOf db user itemId Nothing (Just gId) chSize
              pure $ Just itemId
        forM_ itemId_ $ \itemId -> do
          -- the reactions: of the user, and of the members that this device has in the group
          forM_ (fromMaybe [] $ ghMore >>= moreReactions) $ \DeviceHistoryReaction {hrReaction, hrSent, hrTime, hrByMemberId, hrItemMemberId} -> (`catchAllErrors` \_ -> pure ()) $ do
            byMember_ <- case hrByMemberId of
              Just mId
                | sameMemberId mId membership -> pure $ Just membership
                | otherwise -> Just <$> withStore (\db -> getGroupMemberByMemberId db cxt user gInfo mId)
              Nothing -> pure $ if hrSent then Just membership else Nothing
            forM_ byMember_ $ \byMember ->
              withStore' $ \db -> setDeviceGroupReaction db gId (groupMemberId' byMember) hrItemMemberId smId hrSent hrReaction True hrTime
          forM_ (groupItemTtl >> groupItemDeleteAt) $ startProximateTimedItemThread user (ChatRef CTGroup gId Nothing, itemId)
          applyPendingChanges user (Just smId)

-- A private note of a page that this device asked for: it is kept unless this device has a note with this text
-- and time (as a new note from another device), at its place in the notes of the device that gave it; the notes
-- do not move in the list of chats.
receiveDeviceHistoryNote :: User -> DeviceHistoryNote -> CM ()
receiveDeviceHistoryNote user DeviceHistoryNote {hnNote = DeviceNote {noteContent, noteTime}, hnSortTs} =
  withStore $ \db -> do
    -- a profile that this device got from another device can be without the notes yet
    nfId_ <- liftIO $ runExceptT $ getUserNoteFolderId db user
    nfId <- either (const $ createNoteFolder db user >> getUserNoteFolderId db user) pure nfId_
    nf <- getNoteFolder db user nfId
    liftIO $ unlessM (noteExists db user (msgContentText noteContent) noteTime) $ do
      let content = CISndMsgContent noteContent
      void $ createNewChatItemNoMsg db user (CDLocalSnd nf) False content Nothing (ciContentHasLink content Nothing) Nothing noteTime (fromMaybe noteTime hnSortTs)

-- | The end of a page. The answer to the request that waits (another one is not counted: the user asked again):
-- this device asks the next page before the oldest message of this one. When the device has nothing older, the
-- other devices are asked for what is before that message, one after another; when all of them have nothing, the
-- history of the conversation is complete on this device.
-- An end for a group or for the notes that does not name them is of a device that does not know their history
-- (see DeviceHistoryEnd): it says nothing of the conversation, and the device is not asked for groups and notes.
receiveDeviceHistoryEnd :: User -> Device -> DeviceHistoryEnd -> CM ()
receiveDeviceHistoryEnd user Device {deviceId = dId} DeviceHistoryEnd {endReqId, endCount, endOldestMsgId, endOldestTs, endMore, endGroup, endNotes} = do
  -- the device answers: it is asked again
  clientKey >>= \key -> liftIO $ atomically $ modifyTVar' deviceHistorySkip $ M.delete (key, dId)
  withClientLock deviceHistoryLocks $ withStore' (\db -> getDeviceHistoryByReq db user endReqId) >>= mapM_ (\(hChat, st@DeviceHistoryState {hsReqDeviceId, hsReqCount}) ->
    when (hsReqDeviceId == Just dId) $ do
      let named = case hChat of
            HCDirect _ -> True
            HCGroup _ -> isJust endGroup
            HCNotes _ -> endNotes == Just True
          st1 = st {hsReqId = Nothing, hsReqDeviceId = Nothing, hsReqCount = Nothing}
          -- the devices that had nothing before the message that was the oldest are asked again before the new one
          st2 = if isJust endOldestMsgId || isJust endOldestTs then st1 {hsBeforeMsgId = endOldestMsgId, hsBeforeTs = endOldestTs, hsTried = ""} else st1
          st3 = if endMore then st2 else st2 {hsTried = T.intercalate "," $ map (T.pack . show) $ historyTried (hsTried st2) <> [dId]}
      if named
        then do
          withStore' $ \db -> setDeviceHistory db user hChat st3
          historyRef user hChat >>= mapM_ (\hRef@HistoryRef {refInfo} -> do
            done <- if endMore then pure False else snd <$> askDeviceHistory user hRef (Just st3) (fromMaybe deviceHistoryPage hsReqCount)
            toView $ CEvtDeviceHistory user refInfo endCount endMore done)
        else do
          key <- clientKey
          liftIO $ atomically $ modifyTVar' deviceHistoryOld $ S.insert (key, dId)
          withStore' $ \db -> clearDeviceHistoryReq db user hChat)
  -- the background copy asks for the next page at once
  whenM historySyncOn $ void (historySyncStep user) `catchAllErrors` \_ -> pure ()

-- The background copy of the history (E9h, H1b). A device that got the copy of a profile has the last messages of
-- each conversation; it asks the other devices for the older ones by itself, a page at a time with the requests
-- above, until it has every conversation whole: the search of the device finds all messages then.
-- * Order: a conversation that the user asked for (a command: they scrolled back or searched in it), then the
--   conversation with the newest message first; in a conversation from the newer messages to the older.
-- * Pace: one request waits for its answer at a time, and the next one is sent when the end of the page came, so
--   one page at most is on its way between two devices; nothing is asked while a window of messages waits for
--   a device (the new messages go first). The messages of the agent that give a conversation are not in this queue.
-- * Restart: the state is in device_history, the copy goes on when the chat starts.
-- * A device that does not answer in deviceHistoryWait (a version before the history, a device that is offline or
--   lost) is not asked for six times that time, and the next device is asked. A conversation is complete only
--   when every device answered that it has nothing older, so it stays open while such a device does not answer.

-- The settings of the background copy, for a client (clientKey) when a test set them (see bundleSetting):
-- deviceHistorySync: 0 - no background copy and no time for the requests (the commands only); deviceHistorySyncPage:
-- the number of messages that it asks for at a time (deviceHistoryPage); deviceHistoryWait: the seconds that a
-- request waits for its answer (600).
deviceHistorySync :: TVar (M.Map String Int)
deviceHistorySync = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHistorySync #-}

deviceHistorySyncPage :: TVar (M.Map String Int)
deviceHistorySyncPage = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHistorySyncPage #-}

deviceHistoryWait :: TVar (M.Map String Int)
deviceHistoryWait = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHistoryWait #-}

setDeviceHistorySync :: ChatController -> Maybe Int -> IO ()
setDeviceHistorySync = setBundleSetting deviceHistorySync

setDeviceHistorySyncPage :: ChatController -> Maybe Int -> IO ()
setDeviceHistorySyncPage = setBundleSetting deviceHistorySyncPage

setDeviceHistoryWait :: ChatController -> Maybe Int -> IO ()
setDeviceHistoryWait = setBundleSetting deviceHistoryWait

historySyncOn :: CM Bool
historySyncOn = (/= 0) <$> bundleSetting deviceHistorySync 1

-- The devices that did not answer a request in its time, and until when they are not asked: of a client
-- (clientKey; the numbers of the devices are the same in the clients of a test). Not kept when the app stops.
deviceHistorySkip :: TVar (M.Map (String, Int64) UTCTime)
deviceHistorySkip = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHistorySkip #-}

historySkipped :: CM [Int64]
historySkipped = do
  key <- clientKey
  now <- liftIO getCurrentTime
  skips <- liftIO $ readTVarIO deviceHistorySkip
  pure [dId | ((k, dId), till) <- M.toList skips, k == key, till > now]

-- The requests are made by one thread of a client at a time (a command, the end of a page, the background copy).
deviceHistoryLocks :: TVar (M.Map String (TMVar ()))
deviceHistoryLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHistoryLocks #-}

-- The background copies that run: the client, the profile and the run of the chat (the thread of its agent).
deviceHistoryWorkers :: TVar (S.Set (String, Int64, ThreadId))
deviceHistoryWorkers = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceHistoryWorkers #-}

-- | The copy of the profile ended on the device that joined: every conversation that it has now can have older
-- messages on the other devices, and the background copy starts. (A conversation that comes later is new and
-- comes whole.)
historyCopyEnded :: User -> CM ()
historyCopyEnded user = whenM historySyncOn $ syncDeviceHistory user `catchAllErrors` eToView

-- | Starts the background copy for all conversations of the profile that this device has: also for a device
-- that joined before it had the background copy (`/_device history sync`).
syncDeviceHistory :: User -> CM ()
syncDeviceHistory user = do
  checkDevicesSupported
  withStore' (`createDeviceHistoryRows` user)
  startDeviceHistorySync user

-- | Starts the thread of the background copy of the profile unless it runs: when the chat starts, when the copy
-- of the profile ended, when the user asked for a page. It ends when no conversation is left, or with the chat.
startDeviceHistorySync :: User -> CM ()
startDeviceHistorySync user@User {userId = uId} = when devicesSupported $ whenM historySyncOn $ do
  key <- clientKey
  chatReadVar agentAsync >>= mapM_ (\(a, _) -> do
    let w = (key, uId, asyncThreadId a)
    new <- liftIO $ atomically $ stateTVar deviceHistoryWorkers $ \ws -> (not (S.member w ws), S.insert w ws)
    -- the record of the thread is removed also when the thread is killed (see withDeviceLock)
    when new $ void . forkIO $ ExceptT $ UE.finally (runExceptT $ historySyncWorker user a `catchAllErrors` \_ -> pure ()) (liftIO $ atomically $ modifyTVar' deviceHistoryWorkers $ S.delete w))

historySyncWorker :: User -> Async () -> CM ()
historySyncWorker user a = do
  withStore' (`touchDeviceHistoryReqs` user)
  go
  where
    go = do
      -- until the chat is stopped (this is started again when the chat starts again)
      running <- maybe False ((== a) . fst) <$> chatReadVar agentAsync
      when running $ do
        (left, idle) <- historySyncStep user `catchAllErrors` \_ -> pure (True, True)
        -- when no device can be asked, the conversations are looked at less often
        secs <- bundleSetting deviceHistoryWait 600
        when left $ liftIO (threadDelay $ (if idle then max 2 (min 30 secs) else 2) * 1000000) >> go

-- | A step of the background copy: the requests that were not answered in their time end, and when no request
-- waits and no device has a window of messages waiting, the next page is asked for: of the first conversation
-- that has a device to ask. The first value is False when no conversation is left; the second one is True when
-- nothing waits and nothing could be asked for.
historySyncStep :: User -> CM (Bool, Bool)
historySyncStep user = withClientLock deviceHistoryLocks $ do
  chats <- withStore' (`getIncompleteHistoryChats` user)
  if null chats
    then pure (False, True)
    else do
      now <- liftIO getCurrentTime
      secs <- bundleSetting deviceHistoryWait 600
      key <- clientKey
      let late t = diffUTCTime now t > fromIntegral secs
      forM_ chats $ \(hChat, reqDevice_, reqAt_) -> case (reqDevice_, reqAt_) of
        (Just dId, Just t) | late t -> do
          liftIO $ atomically $ modifyTVar' deviceHistorySkip $ M.insert (key, dId) (addUTCTime (fromIntegral $ 6 * secs) now)
          withStore' $ \db -> clearDeviceHistoryReq db user hChat
        _ -> pure ()
      devices <- withStore' (`getActiveUserDevices` user)
      -- a request to a device that is not active any more (it was removed while the request waited) is not
      -- answered: it ends now, not after its time, and the devices that are left are asked (E9h5)
      let isActiveDevice dId = any (\Device {deviceId} -> deviceId == dId) devices
          goneReqs = [hChat | (hChat, Just dId, _) <- chats, not (isActiveDevice dId)]
      forM_ goneReqs $ \hChat -> withStore' $ \db -> clearDeviceHistoryReq db user hChat
      let inFlight = [hChat | (hChat, Just dId, Just t) <- chats, not (late t), isActiveDevice dId]
      asked <-
        if null inFlight
          then do
            window <- windowSetting
            if any (\Device {waiting} -> waiting >= window) devices then pure False else askFirst [hChat | (hChat, _, _) <- chats]
          else pure True
      pure (True, not asked)
  where
    askFirst :: [HistoryChat] -> CM Bool
    askFirst = \case
      [] -> pure False
      hChat : rest ->
        historySyncAsk user hChat >>= \case
          HAAsked -> pure True
          HADone -> askFirst rest
          -- another conversation can have a device to ask: one that answers and did not say that it has no more
          HANoDevice -> askFirst rest

data HistoryAsk = HAAsked | HADone | HANoDevice

historySyncAsk :: User -> HistoryChat -> CM HistoryAsk
historySyncAsk user hChat =
  historyRef user hChat >>= \case
    Just hRef -> do
      st_ <- withStore' $ \db -> getDeviceHistory db user hChat
      n <- bundleSetting deviceHistorySyncPage deviceHistoryPage
      askDeviceHistory user hRef st_ (max 1 $ min deviceHistoryPage n) >>= \case
        (Just _, _) -> pure HAAsked
        (Nothing, True) -> pure HADone
        (Nothing, False) -> pure HANoDevice
    -- a conversation that was deleted, or has no connection, is not asked for again
    Nothing -> withStore' (\db -> setDeviceHistoryComplete db user hChat) $> HADone

-- The message of another device: it is shown in the conversation unless this device has it already.
receiveDeviceItem :: User -> DeviceItem -> CM ()
receiveDeviceItem user DeviceItem {itemConnId, itemSent, itemMsgId, itemContent, itemTime, itemQuote, itemTtl, itemDeleteAt, itemSortTs, itemFile} = do
  cxt <- asks storeCxt
  chSize <- asks $ fileChunkSize . config
  withStore (\db -> getConnectionEntity db cxt user itemConnId) >>= \case
    RcvDirectMsgConnection _ (Just ct@Contact {contactId}) -> do
      let itemExists = maybe (pure False) (\smId -> isRight <$> withStore' (\db -> runExceptT $ getDirectChatItemBySharedMsgId db user contactId smId)) itemMsgId
      exists <- itemExists
      -- the user cleared the conversation after this message: it was on its way between the devices
      cleared <- clearedAt user ("@" <> safeDecodeUtf8 (let AgentConnId acId = itemConnId in acId)) itemTime
      -- this device can receive the same message from the contact at this moment (it has the conversation now,
      -- and the device that had it did not acknowledge the message to the router): one of the two is recorded
      unless (exists || cleared) $ (`catchError` \e -> unlessM itemExists (throwError e)) $ do
        ci <-
          if itemSent
            then do
              -- the other device gives the message when it is sent: it is not shown as being sent here
              AChatItem _ _ _ ci0 <- createChatItem user (CDDirectSnd ct) False (CISndMsgContent itemContent) itemMsgId Nothing (Just itemTime)
              ci' <- withStore $ \db -> updateDirectChatItemStatus db user ct (chatItemId' ci0) (CISSndSent SSPComplete)
              pure $ AChatItem SCTDirect SMDSnd (DirectChat ct) ci'
            else createChatItem user (CDDirectRcv ct) False (CIRcvMsgContent itemContent) itemMsgId Nothing (Just itemTime)
        -- A direct conversation is in the order of created_at: the message has the place that it has on the sending
        -- device (itemSortTs, its created_at there), as a message of a page of the history (histSortTs). A message that
        -- waited at the router while this device was away came after the later messages of the copy and of the
        -- history of a rebuild, and was shown before them (candidate c20, testDeviceRebuild check 21). Not the time of
        -- the message (item_ts): for a received message it is the time of the router, another base than created_at
        -- (candidate c21: the history tests interleaved). Not later than now (the clock of the other device).
        rcvTs <- liftIO getCurrentTime
        -- a disappearing message disappears on this device too
        ci' <- do
          CChatItem md qci <- withStore $ \db -> do
            liftIO $ forM_ itemSortTs $ \sortTs -> setItemCreatedAt db (aChatItemId ci) (min rcvTs sortTs)
            liftIO $ forM_ itemQuote $ setItemQuote db (aChatItemId ci)
            liftIO $ forM_ itemTtl $ \ttl -> setItemTimed db (aChatItemId ci) ttl itemDeleteAt
            -- a message of the copy of the profile: what is known of its file, as for a message of a page
            liftIO $ forM_ itemFile $ createHistoryFile db user (aChatItemId ci) itemSent
            -- E9h8: a received file is offered, as for a message of a page
            liftIO $ unless itemSent $ forM_ itemFile $ createHistoryRcvFile db user (aChatItemId ci) (\uId fInv -> createRcvFileTransfer db uId ct fInv Nothing Nothing chSize)
            -- E9h8b: a file that the user sent, as for a message of a page
            liftIO $ when itemSent $ forM_ itemFile $ createHistorySndFileOf db user (aChatItemId ci) (Just contactId) Nothing chSize
            getDirectChatItem db user contactId (aChatItemId ci)
          pure $ AChatItem SCTDirect md (DirectChat ct) qci
        forM_ (itemTtl >> itemDeleteAt) $ startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, aChatItemId ci)
        toView $ CEvtNewChatItems user [ci']
        applyPendingChanges user itemMsgId
    _ -> pure ()

-- | Removes another device from the profile. The device that is removed gives the conversations that it has to
-- this device and leaves (see DCMRemoved): the other devices are not asked for anything, they can be offline.
-- A device that is offline is removed when it comes back: until then it is shown as being removed, and the
-- conversations that it has stay with it (the user can forget it: this device takes them without it).
--
-- Only on the main device of the profile, and one change at a time (see checkMembershipChange). A device that the
-- user did not confirm is not a device of the profile yet: any device removes its own record of it, and on the main
-- device that ends the add of this device.
removeDevice :: Int64 -> CM ChatResponse
removeDevice dId = do
  checkDevicesSupported
  (user, Device {deviceStatus = status}) <- withStore $ \db -> getDeviceUser db dId
  if status == DSActive || status == DSRemoving
    then withMembershipChange user dId $ removeDevice_ dId
    else do
      r <- removeDevice_ dId
      withStore' $ \db ->
        getPendingChange db user >>= \case
          Just ("add", pendingId, _) | pendingId == dId -> clearPendingChange db user
          _ -> pure ()
      pure r

-- | Only the main device of a profile adds and removes the devices of the profile, one change at a time (E9m:
-- Kacper's decision (A) of 2026-12-21, "Spec (A) for E9" in notes/E8-model-vs-code.md of the planning repo; in the
-- model of E8 it is the one MemHolder with addPend/rmPend). With any device adding and removing, two devices that
-- were added at the same time on two devices never learnt of each other, and a device that was removed and did not
-- know it yet could add a device that never learnt who was removed.
-- The main device is what this device has as the main device (Nothing: this device). Refused:
-- - on a device that is not the main device (the error is of the command), and on one that was removed;
-- - while a device of the profile has no uid here (it was connected before the uids): the devices are named by
--   their uids in what the main device tells the others, so the others would not learn of a change. The device is
--   asked for its uid ("uid?", see DeviceIntro), and the command works when it answered;
-- - while another add or removal is not complete (see membershipPending).
checkMembershipChange :: User -> String -> CM ()
checkMembershipChange user notMain = do
  whenM (withStore' (`getProfileRemoved` user)) $ throwCmdError "this device was removed from the profile on another device"
  withStore' (`getMainDevice` user) >>= \case
    Nothing -> pure ()
    Just mainId
      | mainId < 0 -> throwCmdError $ notMain <> ". " <> mainUnknownError
      | otherwise -> throwCmdError notMain
  -- E8, F16 (guard 2): each step of the main device with its fence open (see membershipFenceOpen)
  unlessM (membershipFenceOpen user Nothing) $ throwCmdError fenceClosedError
  devices <- withStore' (`getDevices` user)
  noUid <- filterM (\Device {deviceId = i} -> isNothing <$> withStore' (`getDeviceUid` i)) [d | d@Device {deviceStatus = st} <- devices, st == DSActive || st == DSRemoving]
  unless (null noUid) $ do
    forM_ noUid $ \Device {agentConnId = AgentConnId acId, deviceStatus = st} ->
      when (st == DSActive) $ sendDeviceChatMsg acId (DCMIntro DeviceIntro {introStep = "uid?", introId = 0, introLink = Nothing}) `catchAllErrors` \_ -> pure ()
    throwCmdError $ "this device does not have the identifier of device " <> unwords [show i | Device {deviceId = i} <- noUid] <> " yet (it was connected with an earlier version): devices cannot be added or removed until it is online with this version, try again then"
  membershipPending user >>= mapM_ (throwCmdError . pendingChangeError)

-- | The add or the removal that this device, the main device of the profile, has not completed: its kind ("add",
-- "remove") and the device (0: the invitation of an add is being made). Or its hand-over of the role of the main
-- device ("main", the device that becomes the main device; see handOverMain): it is not complete until every
-- device of the profile answered, and ends when that device is not a device of the profile any more.
-- An add is not complete from the command that makes the invitation until the new device said that it takes part
-- ("joined", see checkJoinGate), or the "ask" to every other device of the profile aged (see addIntroduced). A
-- removal is not complete until the other devices were told, which is when the notice to the removed device aged
-- (see commitRemovalLater).
-- An add ends without that when its device has no record any more (the user removed a device that was not
-- confirmed, the device left), when the invitation was not used in the 10 minutes that it is accepted in, or when
-- the command that recorded it did not make the device in 2 minutes.
membershipPending :: User -> CM (Maybe (Text, Int64))
membershipPending user = do
  now <- liftIO getCurrentTime
  change <- withStore' $ \db ->
    getPendingChange db user >>= \case
      Nothing -> pure Nothing
      Just (kind, dId, ts) -> do
        d_ <- runExceptT $ getDevice db user dId
        let ended = case d_ of
              Left _ -> kind == "main" || (kind == "add" && (dId /= 0 || diffUTCTime now ts > 120))
              Right Device {deviceStatus = st} | kind == "main" -> st /= DSActive
              Right Device {deviceStatus = DSInvited, createdAt} -> kind == "add" && diffUTCTime now createdAt > 600
              Right _ -> False
        if ended then clearPendingChange db user $> Nothing else pure $ Just (kind, dId)
  -- the threads that complete it run (they are started once; one that ended with an error is started again here)
  forM_ change $ \(kind, dId) ->
    (if kind == "remove" then commitRemovalLater user dId else if kind == "main" then handOverLater user else when (dId /= 0) $ askAgedLater user dId) `catchAllErrors` \_ -> pure ()
  pure change

-- The main device of the profile is not known here (see getMainDevice).
mainUnknownError :: String
mainUnknownError = "This device does not know which device is the main device of the profile (it may have left the profile on a device with an earlier version): when the main device is lost, /device main 0 lost=on makes this device the main device"

-- The fence of this device is closed (see membershipFenceOpen).
fenceClosedError :: String
fenceClosedError = "this device did not read everything that your other devices sent it yet, or cannot reach their routers now (it may have been removed on another device): try again when it is online and has read it"

pendingChangeError :: (Text, Int64) -> String
pendingChangeError (kind, dId)
  | kind == "add" && dId == 0 = "an invitation for another device is being made: wait until it is done"
  | kind == "add" = "device " <> show dId <> " is being added to the profile: confirm it on both devices and wait until your other devices are connected to it, or remove it (/device remove " <> show dId <> "); then try again"
  | kind == "main" = "device " <> show dId <> " is being made the main device of the profile: it is the main device when all your devices answered (they have to be online, with this version). No device is added or removed until then; to stop it: /device main 0"
  | otherwise = "device " <> show dId <> " is being removed from the profile: your other devices are told when it answered, or about a minute after its router got the removal from this device; then try again"

-- | A removal on the main device: it is recorded from the command until the other devices were told (see
-- commitRemovalLater), and no other add or removal begins before that. The uid of the device is recorded with it:
-- the record of the device can be gone by then. When the chat is stopped before the removal is complete the record
-- stays, see recoverMembershipChange.
withMembershipChange :: User -> Int64 -> CM a -> CM a
withMembershipChange user dId action = do
  checkMembershipChange user "remove devices on the main device of the profile"
  unlessM (withStore' $ \db -> reservePendingChange db user "remove" dId) $ throwCmdError "another device is being added to the profile or removed from it: wait until it is done"
  (withStore' (\db -> getDeviceUid db dId >>= setRemovalUid db user) >> action) `allFinally` removalStarted user dId

-- | After the command of a removal, and when the chat starts with a removal that is not complete. The device was
-- told (its status says so, or it left already): the other devices are told when the notice aged. It was not told:
-- nothing was removed, the user removes it again.
removalStarted :: User -> Int64 -> CM ()
removalStarted user dId = do
  told <- withStore' $ \db -> either (const True) (\Device {deviceStatus = st} -> st == DSRemoving || st == DSForgotten) <$> runExceptT (getDevice db user dId)
  if told then commitRemovalLater user dId else withStore' (\db -> clearPendingChange db user)

-- | The main device tells the other devices that it removed the device ("removed", the removal is committed) only
-- when its notice to the removed device aged (E9m, A2 with F2: the agent's LMRemoved, see waitNoticeAged), or when
-- the device answered the notice (it left: its record is gone). Until then the removed device can still run as a
-- device of the profile, and a device that was told would have it as removed and miss what it does. In a thread:
-- the command does not wait (the notice of a device that is offline ages when this device is online, and the
-- router of the device accepted it). The removal is not complete until then, and nothing is added or removed.
commitRemovalLater :: User -> Int64 -> CM ()
commitRemovalLater user dId = forkAging user "remove" $ do
  acId_ <- either (const Nothing) (\Device {agentConnId = AgentConnId acId} -> Just acId) <$> withStore' (\db -> runExceptT $ getDevice db user dId)
  removedUid <- withStore' (`getRemovalUid` user)
  let retry = forM_ acId_ $ retryNotices dId
      probe = withStore' $ \db ->
        getPendingChange db user >>= \case
          Just ("remove", pendingId, _) | pendingId == dId ->
            runExceptT (getDevice db user dId) >>= \case
              -- it said that it left: it read the notice
              Left _ -> pure NSDone
              Right Device {deviceStatus = st}
                | st == DSRemoving || st == DSForgotten -> (\r -> if r == Just True then NSAccepted else NSWaiting) <$> getNoticeSent db dId "lm-removed" Nothing
                -- it was not told
                | otherwise -> pure NSGone
          _ -> pure NSGone
  -- E8, F16 (guard 2): the removal is committed only with the fence of this device open
  whenM (waitNoticeAged retry probe) $ whenM (waitMembershipFence user) $ do
    tellDeviceRemoved user dId removedUid
    withStore' $ \db -> do
      deleteNotices db dId "lm-removed" Nothing
      getPendingChange db user >>= \case
        Just ("remove", pendingId, _) | pendingId == dId -> clearPendingChange db user
        _ -> pure ()

-- | The time after which a notice that the router accepted has aged (E9m, F2): the device that it is for has read
-- it, or does not act any more (a device acts only while it read all its messages from the other devices within
-- the fence interval, R-FENCE of the agent). The time of the agent for the notices of its forced takeovers
-- (finishForce): the fence interval, its grace, the tolerance of the clocks and the send deadline δ (E9vf3: the
-- longest time from a holder's fence check to its write).
agingDelta :: CM NominalDiffTime
agingDelta = do
  ck <- clientKey
  liftIO (M.lookup ck <$> readTVarIO deviceAging) >>= \case
    Just secs -> pure $ fromIntegral secs
    Nothing -> do
      FenceConfig {fenceInterval, fenceGrace} <- asks $ leaseFence . agentConfig . config
      pure $ fenceInterval + fenceGrace + fenceClockTolerance + fenceSendDeadline

-- The aging time of a client in seconds, for the tests only (see setDeviceAging): they do not wait the time of
-- the agent. The agent keeps its time for its own notices.
deviceAging :: TVar (M.Map String Int)
deviceAging = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceAging #-}

-- For the tests: Nothing is the time of the agent.
setDeviceAging :: ChatController -> Maybe Int -> IO ()
setDeviceAging = setBundleSetting deviceAging

-- How many times the invitation for a new device fails on a client, for the tests only (see the "ask" of
-- receiveDeviceIntro: the router of the invitation cannot be made to fail once from a test).
deviceAskFails :: TVar (M.Map String Int)
deviceAskFails = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceAskFails #-}

setDeviceAskFails :: ChatController -> Maybe Int -> IO ()
setDeviceAskFails = setBundleSetting deviceAskFails

-- What is known of a notice to a device, for its aging.
data NoticeState
  = -- | there is nothing to wait for any more (the change ended in another way, the device is gone)
    NSGone
  | -- | the device answered the notice
    NSDone
  | -- | the router of the device did not accept the message yet
    NSWaiting
  | -- | the router accepted it (or refused it for good: the device deleted its queue, it left)
    NSAccepted

-- | Waits until the notice aged (True), or there is nothing to wait for or the chat was stopped (False).
-- The time starts when the router accepted the message (F2: not when it was queued here, a message that waits on
-- this device while it is offline would age before the device could see it): at the SENT event of the agent for
-- that message (see sendNotice, and SENT in processDeviceEvent), as this thread sees it recorded, so some tenths of
-- a second later and never earlier. A message that the agent could not deliver (MERR) is not accepted (F5,
-- condition 4): it is given to the agent again, here every 30 seconds while the notice waits. Only the refusal of a
-- router whose queue the device deleted counts as accepted: the device left.
-- The time is measured with the clock of the agent's fence (steady, and it counts the time in suspend); when its
-- two clocks disagree the wait starts again, as in finishForce. The start is not kept: after a restart of the chat
-- the wait starts again (later, never earlier).
waitNoticeAged :: CM () -> CM NoticeState -> CM Bool
waitNoticeAged retry probe = do
  thisRun <- fmap fst <$> chatReadVar agentAsync
  go thisRun Nothing (1 :: Int)
  where
    -- seen: when this device saw that the router accepted the message
    go thisRun seen n = do
      -- until the chat is stopped (the threads are started again when it starts, see recoverMembershipChange)
      running <- (== thisRun) . fmap fst <$> chatReadVar agentAsync
      st <- if running then probe else pure NSGone
      case st of
        NSGone -> pure False
        NSDone -> pure True
        NSWaiting -> do
          when (n `mod` 100 == 0) $ retry `catchAllErrors` \_ -> pure ()
          next Nothing
        NSAccepted -> do
          now <- liftIO getFenceTime
          delta <- agingDelta
          case seen of
            Just t0 -> case fenceElapsed t0 now of
              Just d | d >= delta -> pure True
              Just _ -> next seen
              Nothing -> next $ Just now
            Nothing -> next $ Just now
      where
        next seen' = liftIO (threadDelay 300000) >> go thisRun seen' (n + 1)

-- The threads of the clients that wait for the aging of a notice: one for a notice. A thread is taken out also
-- when it is killed (the chat is stopped): the chat that starts again in the process starts it again.
deviceAgingThreads :: TVar (S.Set (String, Int64, String))
deviceAgingThreads = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceAgingThreads #-}

forkAging :: User -> String -> CM () -> CM ()
forkAging User {userId} what a = do
  ck <- clientKey
  let thread = (ck, userId, what)
  whenM (liftIO $ atomically $ stateTVar deviceAgingThreads $ \ts -> (not $ S.member thread ts, S.insert thread ts)) $
    void . forkIO . ExceptT $
      runExceptT (a `catchAllErrors` \_ -> pure ()) `UE.finally` liftIO (atomically $ modifyTVar' deviceAgingThreads $ S.delete thread)

-- | The aging of the "ask" of the main device for the new device to each other device (E9m, F1 (i)), in a thread
-- for a device. The "ask" is sent without a number (see sendNotice): it reaches the router of a device that is
-- offline also when the window of its numbered messages is full.
askAgedLater :: User -> Int64 -> CM ()
askAgedLater user newId = do
  asked <- withStore' $ \db -> getIntroAsked db user newId
  forM_ asked $ \(otherId, AgentConnId acId) ->
    forkAging user ("ask " <> show newId <> " " <> show otherId) $ do
      let probe = withStore' $ \db -> do
            newActive <- either (const False) (\Device {deviceStatus = st} -> st == DSActive) <$> runExceptT (getDevice db user newId)
            -- while the device is a device of the profile and the "ask" for this new device is the last one to it
            stillAsked <- any ((== otherId) . fst) <$> getIntroAsked db user newId
            if newActive && stillAsked
              then (\r -> if r == Just True then NSAccepted else NSWaiting) <$> getNoticeSent db otherId "ask" (Just newId)
              else pure NSGone
      whenM (waitNoticeAged (retryNotices otherId acId) probe) $ askAged user newId otherId

-- | The "ask" of the main device for the new device aged for this device: it knows the new device, or does not act
-- until it does. The new device is told (it does not wait for this device any more, see checkJoinGate), and the add
-- is complete when that is so for every device.
askAged :: User -> Int64 -> Int64 -> CM ()
askAged user newId otherId = do
  (new_, uid_) <- withStore' $ \db -> (,) <$> runExceptT (getDevice db user newId) <*> getDeviceUid db otherId
  case (new_, uid_) of
    (Right Device {agentConnId = AgentConnId newConn, deviceStatus = DSActive}, Just deviceUid) ->
      sendDeviceChatMsg newConn (DCMIntro DeviceIntro {introStep = "aged", introId = 0, introLink = Just deviceUid}) `catchAllErrors` eToView
    _ -> pure ()
  withStore' $ \db -> do
    whenM ((== Just newId) <$> getIntroPending db otherId) $ setIntroPending db otherId Nothing
    deleteNotices db otherId "ask" (Just newId)
  addIntroduced user newId

-- | A device that was added to the profile takes part in it only when the devices of the profile know it (E9m, A4
-- with F1; joined[x] of the model of E8). From its confirmation until then (see d20270102_device_join_gate) it does
-- not ask for conversations (requestConn), takes none by force (takeForgotten), accepts no grant (its agent
-- refuses them, as on a device that left: setLeaseUserLeft; a grant that comes then is read and dropped, and the
-- conversation has no device until one takes it by force), and is not the main device (receiveMainDevice,
-- setProfileMainDevice).
-- It takes part when it has the list of the main device (see DeviceList) and awaits no device of the list. A device
-- is awaited until this device is connected to it and confirmed it (the device read the "ask" of the main device
-- then; the agent asks and takes by force only when the devices that it confirmed confirmed it), or the main device
-- said that its "ask" to that device aged ("aged"), or that it removed the device.
-- The agent accepts grants before this is recorded: a chat that stops between the two starts with the rule met.
checkJoinGate :: User -> CM ()
checkJoinGate user = do
  whenM (withStore' (`joinGateReady` user)) $ do
    -- E9m (E8, F21 Q3): the devices whose "ask" only aged are not connected to this device, and its forced takeovers
    -- would not notify them (a device that was offline reads the "ask" later and goes on writing). This device
    -- waits for them as for the devices of a list after a loss (see listReceived): its forced takeovers do not end
    -- before. Set before the gate opens.
    aged <- withStore' (`getAgedJoinUids` user)
    unless (null aged) $ startAgedWait user aged
    withAgent $ \a -> setLeaseUserLeft a (aUserId user) False
    withStore' (`endJoinGate` user) >>= mapM_ (joinGateOpened user)
  -- the same events end the wait of a device that lost a message of its main device (E9m, E8 F19; see listReceived)
  checkListWait user

-- | This device takes part from now. It tells the devices ("joined": the main device completes the add, and can
-- make this device the main device), is the main device if it was made that in the meantime, and asks for what it
-- wanted.
joinGateOpened :: User -> Bool -> CM ()
joinGateOpened user mainNamed = do
  devices <- withStore' (`getActiveUserDevices` user)
  forM_ devices $ \Device {agentConnId = AgentConnId acId} ->
    sendDeviceChatMsg acId (DCMIntro DeviceIntro {introStep = "joined", introId = 0, introLink = Nothing}) `catchAllErrors` \_ -> pure ()
  when mainNamed $ do
    withStore' $ \db -> setMainDevice db user Nothing
    toView $ CEvtDeviceMain user Nothing
  requestHeld user `catchAllErrors` \_ -> pure ()
  requestWaiting user

-- | The copy of the profile ended on the device that was added, and no list of the main device came in it: the main
-- device has an earlier version, which sends none. The device takes part from now, as with that version.
joinCopyEnded :: User -> Int64 -> CM ()
joinCopyEnded user fromId = do
  gate <- withStore' (`getJoinGate` user)
  mainId <- withStore' (`getMainDevice` user)
  when (gate == 1 && mainId == Just fromId) $ do
    withAgent $ \a -> setLeaseUserLeft a (aUserId user) False
    withStore' (`endJoinGate` user) >>= mapM_ (joinGateOpened user)

-- | The add of the device is complete when no device of the profile is left whose "ask" of the main device for it
-- did not age (see askAged), also when there is no other device; or before that, when the new device said that it
-- takes part ("joined").
addIntroduced :: User -> Int64 -> CM ()
addIntroduced user newId =
  withStore' $ \db -> do
    left <- countIntroPending db user newId
    when (left == 0) $
      getPendingChange db user >>= \case
        Just ("add", pendingId, _) | pendingId == newId -> clearPendingChange db user
        _ -> pure ()

-- | When the chat starts: the change that was recorded by a chat that was stopped before the change was complete.
-- A removal: see removalStarted (the wait for the aging of its notice starts again). An add whose command did not
-- make the invitation ends; the wait for the aging of the "ask" of another add starts again.
-- And a device that was added and does not take part yet: it does when the rule is met (see checkJoinGate).
recoverMembershipChange :: User -> CM ()
recoverMembershipChange user = do
  withStore' (\db -> getPendingChange db user) >>= \case
    Just ("remove", dId, _) -> removalStarted user dId
    Just ("add", 0, _) -> withStore' $ \db -> clearPendingChange db user
    Just ("add", dId, _) -> askAgedLater user dId
    Just ("main", _, _) -> handOverLater user
    _ -> pure ()
  -- the notices that a chat that was stopped did not give to the agent
  devices <- withStore' (`getAllDevices` user)
  forM_ devices $ \Device {deviceId = dId, agentConnId = AgentConnId acId} -> resendNotices dId acId `catchAllErrors` \_ -> pure ()
  checkJoinGate user

removeDevice_ :: Int64 -> CM ChatResponse
removeDevice_ dId = do
  (user, device@Device {agentConnId = AgentConnId acId, deviceStatus = status}) <- withStore $ \db -> getDeviceUser db dId
  wasMain <- (== Just dId) <$> withStore' (`getMainDevice` user)
  if status == DSActive || status == DSRemoving
    then do
      -- First this device asks for the conversations of the device, by the rules of every request: the device gives
      -- them while it is a device of the profile. After it reads the removal it gives nothing and stops holding what
      -- it has at once (E8, #199 comment 510), and this device takes that by force: the contacts would see that the
      -- encryption was agreed again. Only with an answer in time (deviceTakeWait).
      when (status == DSActive) $ do
        others <- withStore' (`getDevices` user)
        theirs <- withStore' $ \db -> if all (\Device {deviceId = i} -> i == dId) others then getUserConnsNotHeld db user else getConnsOfHolder db user dId
        forM_ theirs $ \(AgentConnId cId) -> requestConn user cId `catchAllErrors` \_ -> pure ()
        takeWait <- takeWaitSetting
        waitTaken theirs takeWait
      -- the notice of the agent (LMRemoved), sent so that this device has its message: see sendNotice
      sendNotice user dId acId "lm-removed" Nothing Nothing `catchAllErrors` eToView
      device' <- withStore' $ \db -> updateDeviceStatus db device DSRemoving
      -- the removal wins over a bundle for the device or from it: nothing of a bundle is kept (see endDeviceBundles)
      endDeviceBundles user dId
      -- what this device kept of it (see holdIntro)
      discardHeld acId
      -- the other devices are told when this notice aged, or the device answered it (see commitRemovalLater)
      when wasMain $ void $ setProfileMainDevice_ user 0
      -- the device answers that it left when it gave its conversations: its record is deleted then
      wait <- (* 2) <$> takeWaitSetting
      gone <- waitGone wait
      pure $ CRDeviceRemoved user (if gone then device else device')
    else do
      -- a device that the user did not confirm has nothing
      deleteAgentConnectionAsync' acId True
      deleteDeviceRecord user device
      pure $ CRDeviceRemoved user device
  where
    waitTaken :: [AgentConnId] -> Int -> CM ()
    waitTaken conns n = do
      left <- withStore' $ \db -> filterM (fmap not . getConnHeld db) conns
      unless (null left || n <= 0) $ liftIO (threadDelay 100000) >> waitTaken left (n - 1)
    waitGone :: Int -> CM Bool
    waitGone n = do
      gone <- withStore' $ \db -> isLeft <$> runExceptT (getDeviceUser db dId)
      if gone || n <= 0 then pure gone else liftIO (threadDelay 100000) >> waitGone (n - 1)

-- | The user removes a device that is lost or does not have the profile any more: it is not asked for the
-- conversations that it has. This device takes them without it (see takeConnectionForced of the agent): the
-- conversations that the device said it has, and, when no other device is left, all that are not on this device.
-- The contacts see that the encryption was agreed again.
-- The device may still run (E8, the check of e9a30): its connection is not deleted until it says that it left
-- (DSForgotten). Its notices of takeovers that it made are read before that, and the takeovers of this device notify
-- it too, so it stops before this device sends: the agent holds a forced connection only after its notices aged.
--
-- Only on the main device of the profile, and one change at a time (see checkMembershipChange).
forgetDevice :: Int64 -> CM ChatResponse
forgetDevice dId = do
  checkDevicesSupported
  (user, _) <- withStore $ \db -> getDeviceUser db dId
  withMembershipChange user dId $ forgetDevice_ dId

forgetDevice_ :: Int64 -> CM ChatResponse
forgetDevice_ dId = do
  (user, device@Device {agentConnId = AgentConnId acId}) <- withStore $ \db -> getDeviceUser db dId
  itsConns <- withStore' $ \db -> getConnsOfHolder db user dId
  sendNotice user dId acId "lm-removed" Nothing Nothing `catchAllErrors` \_ -> pure ()
  -- it gets no connections and is not asked for them; its connection stays until it says that it left
  withAgent (`forgetDeviceConnection` acId)
  clearUnreachable acId
  wasMain <- (== Just dId) <$> withStore' (`getMainDevice` user)
  goneDevicePendings user dId True
  device' <- withStore' $ \db -> updateDeviceStatus db device DSForgotten
  endDeviceBundles user dId
  discardHeld acId
  -- the other devices are told when the notice above aged, or the device answered it (see commitRemovalLater)
  -- the main device was removed: this device is the main device until the user chooses another
  when wasMain $ void $ setProfileMainDevice_ user 0
  takeForgotten user itsConns
  pure $ CRDeviceRemoved user device'

-- The connections that this device took without the device that had them, until their encryption is agreed
-- again with the peer: the agent refuses to send before that (seconds, when the peer is online).
deviceForced :: TVar (S.Set AgentConnId)
deviceForced = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceForced #-}

-- | Before a send to a connection that was taken without its device: waits until the encryption is agreed, 30
-- seconds at most (the send is refused by the agent after that, as for any connection with encryption to fix).
waitForcedSync :: AgentConnId -> CM ()
waitForcedSync acId@(AgentConnId cId) = whenM (S.member acId <$> liftIO (readTVarIO deviceForced)) $ go (300 :: Int)
  where
    go n = do
      ok <- (\ConnectionStats {ratchetSyncState} -> ratchetSyncState == RSOk) <$> withAgent (`getConnectionServers` cId)
      if ok
        then liftIO $ atomically $ modifyTVar' deviceForced $ S.delete acId
        else when (n > 0) $ liftIO (threadDelay 100000) >> go (n - 1)

-- | A device that another device removed from the profile has no other devices to ask for a conversation.
checkNotRemoved :: User -> CM ()
checkNotRemoved user =
  whenM (withStore' (`getProfileRemoved` user)) $
    throwCmdError "this device was removed from the profile on another device: this conversation is on your other devices"

-- | E9y: the active profile was removed from this device on another device (see leaveProfile, device_profiles.removed_at).
-- The profile stays on this device to read: the user deletes it here, or adds this device to the profile again
-- (it gets a new copy of the profile then). Until then this device does not send in the profile and makes no new
-- connections for it: the agent refuses to send in the conversations that this device left (it does not hold
-- them and dropped their keys), but a contact, an address or a group that is made here after the removal would be
-- of this device only, in a profile that the user has on the other devices, and no device of the profile would
-- know it. The commands that only read, change or delete what is on this device are not refused.
checkRemovedProfile :: ChatCommand -> CM ()
checkRemovedProfile cmd = when (devicesSupported && sendsOrConnects) $
  chatReadVar currentUser >>= mapM_ (\user ->
    whenM (withStore' (`getProfileRemoved` user)) $
      throwCmdError "this profile was removed from this device on another device of yours: it cannot send, receive or connect here. Delete the profile from this device, or add this device to the profile again on your main device")
  where
    sendsOrConnects = case cmd of
      APISendMessages {} -> True
      -- to the private notes: nothing is sent
      APIForwardChatItems {toChatRef = ChatRef CTLocal _ _} -> False
      APIForwardChatItems {} -> True
      APISendCallInvitation {} -> True
      APIAddContact {} -> True
      APIConnect {} -> True
      APIConnectPreparedContact {} -> True
      APIConnectPreparedGroup {} -> True
      APIConnectContactViaAddress {} -> True
      APIAcceptContact {} -> True
      APICreateMyAddress {} -> True
      APINewGroup {} -> True
      APINewPublicGroup {} -> True
      APIJoinGroup {} -> True
      APIAddMember {} -> True
      APICreateGroupLink {} -> True
      -- edits, reactions and deletions for everyone are sent too (E9y, increment 2). They are refused here, before
      -- the command runs, so nothing changes on this device; later the agent would refuse to send them (the device
      -- does not hold the conversations), possibly after the change was saved here. In the private notes nothing
      -- is sent.
      APIUpdateChatItem {chatRef = ChatRef CTLocal _ _} -> False
      APIUpdateChatItem {} -> True
      APIChatItemReaction {chatRef = ChatRef CTLocal _ _} -> False
      APIChatItemReaction {} -> True
      APIDeleteChatItem {chatRef = ChatRef CTLocal _ _} -> False
      APIDeleteChatItem {deleteMode = CIDMBroadcast} -> True
      -- moderation, and the deletion of received reports for the moderators
      APIDeleteMemberChatItem {} -> True
      APIDeleteReceivedReports _ _ CIDMBroadcast -> True
      _ -> False

-- | Takes the connections of a device that is not in the profile any more, without it. With no other device in
-- the profile every connection that this device does not have was on a device that is gone: a profile whose
-- devices were all removed (also with a version that could not take their conversations) gets them back here.
-- Not on a device that another device removed from the profile: it left, and what it does not have is on the
-- devices of the profile (it would take their conversations without notifying them: it has no connections to them).
takeForgotten :: User -> [AgentConnId] -> CM ()
takeForgotten user itsConns = when devicesSupported $ unlessM (withStore' (`getProfileRemoved` user)) $ unlessM (joinGateClosed user) $ do
  others <- withStore' (`getDevices` user)
  conns <- if null others then withStore' (`getUserConnsNotHeld` user) else pure itsConns
  -- E9m, F5 (condition 5) and F6: the agent ends the takeover only when this device read what its devices sent (an
  -- "ask" of the main device can wait at its router) and can notify every device it knows: not while an invitation
  -- that it made for a device is neither used and confirmed nor deleted (see "ask" and "removed"). The agent checks
  -- it when the takeover ends, which a check here before it starts did not cover; it needs the agent with that rule
  -- (simplexmq, "A forced takeover ends only when every device that this device knows was notified...").
  forM_ conns $ \acId@(AgentConnId cId) -> (`catchAllErrors` eToView) $ do
    taken <- withAgent $ \a -> takeConnectionForced a (aUserId user) cId
    when taken $ liftIO $ atomically $ modifyTVar' deviceForced $ S.insert acId

listDevices :: User -> CM ChatResponse
listDevices user = do
  checkDevicesSupported
  -- the devices that were connected before the devices had uids
  active <- withStore' (`getActiveUserDevices` user)
  forM_ active $ \Device {deviceId = dId, agentConnId = AgentConnId acId} ->
    whenM (isNothing <$> withStore' (`getDeviceUid` dId)) $ sendOwnUid user acId
  -- the user looks at the devices: they learn what this device has (it is said also whenever a connection moves)
  void . forkIO $ tellAllHolds user `catchAllErrors` \_ -> pure ()
  (ds, forgotten, enabled, mainId, n, elsewhere, removed) <- withStore' $ \db -> do
    ds <- getDevices db user
    forgotten <- getForgottenDevicesWaiting db user
    enabled <- getDeviceMode db user
    mainId <- getMainDevice db user
    n <- countUserChats db user
    (cts, gs) <- getChatsElsewhere db user
    removed <- getProfileRemoved db user
    pure (ds, forgotten, enabled, mainId, n, length cts + length gs, removed)
  -- E9f3e: a device that the user forgot is shown until the router of the device accepted the notice of its removal
  -- (a lost device whose queue is full is the usual case), with the line of E9f3d
  ds' <- mapM routerWait $ sortOn (\Device {deviceId = dId} -> dId) (ds <> forgotten)
  -- not for a device whose connection has no routers to show (it was forgotten)
  links <- fmap concat . forM ds $ \Device {deviceId = dId, agentConnId = AgentConnId acId} ->
    ((: []) . DeviceLink dId <$> withAgent (`getConnectionServers` acId)) `catchAllErrors` \_ -> pure []
  pure $ CRDevices user ds' enabled mainId n elsewhere links removed
  where
    -- E9f3d: the notice of the removal (kind 'lm-removed') is not accepted, and the router of the device refused
    -- the last message with QUOTA (see deviceQueueFull)
    routerWait :: Device -> CM Device
    routerWait d@Device {deviceId = dId, agentConnId = AgentConnId acId, deviceStatus = st} = do
      full <- S.member acId <$> liftIO (readTVarIO deviceQueueFull)
      waits <- if full then (== Just False) <$> withStore' (\db -> getNoticeSent db dId "lm-removed" Nothing) else pure False
      -- E9f3b: the router of the device refuses a notice with AUTH (see deviceUnreachable), and the user did not
      -- remove the device without it
      unreachable_ <- (&& st `notElem` [DSForgotten, DSRemoved]) . S.member acId <$> liftIO (readTVarIO deviceUnreachable)
      pure d {routerQueueFull = if waits then Just True else Nothing, unreachable = if unreachable_ then Just True else Nothing}

-- | The conversations of the profile that another device has, and those with messages that wait: for the marks in
-- the list of chats. The names are the names of chats in the commands ("@1", "#2").
deviceChats :: User -> CM ChatResponse
deviceChats user = do
  checkDevicesSupported
  withStore' $ \db -> do
    devices <- getActiveUserDevices db user
    mainId <- getMainDevice db user
    (cts, gs) <- getChatsElsewhere db user
    waiting <- getChatsWaiting db user
    waitingGroups <- getPendingSendGroupIds db user
    let ref c i = T.pack $ c : show i
    (hcts, hgs) <- getChatHolders db user
    let holders = M.fromList $ [(ref '@' i, d) | (i, d) <- hcts] <> [(ref '#' i, d) | (i, d) <- hgs]
    removed <- getProfileRemoved db user
    removedIds <- getRemovedProfiles db
    pure $ CRDeviceChats user (length devices) mainId (map (ref '@') cts <> map (ref '#') gs) (map (ref '@') waiting <> map (ref '#') waitingGroups) holders removed removedIds

-- | The main device of the profile has its conversations while the user does not use another device: the other
-- devices give them to it when they stop (R-HOME). It is also the one device that adds and removes the devices of
-- the profile (see checkMembershipChange). 0 is this device.
--
-- Only the main device gives its role to another device (E9m, A5a of "Spec (A) for E9" with F3 of E8; see
-- handOverMain). On the main device, 0 stops a hand-over that is not complete, and tells the devices again that
-- this device is the main device.
--
-- A device that is not the main device names no main device. When the main device is lost or broken it cannot give
-- its role: no device would add or remove, and the conversations on the lost device could not be taken (only the
-- main device forgets a device). For that case only (Kacper, 2026-12-25, task 235, option 1) a device makes itself
-- the main device, with lost = True: the apps send it after the user confirmed that the old main device must not
-- come back. The devices take that from any device of the profile ("me", see receiveMainDevice). When the old main
-- device does run again, two devices add and remove until it reads the message: this is what the user confirmed.
-- A forced takeover of the role, with a notice that ages, replaces this path later.
setProfileMainDevice :: User -> Int64 -> Bool -> CM ChatResponse
setProfileMainDevice user dId lost = do
  checkDevicesSupported
  withStore' (`getMainDevice` user) >>= \case
    Nothing
      | dId == 0 -> do
          membershipPending user >>= \case
            Just change@(kind, _) | kind /= "main" -> throwCmdError $ pendingChangeError change
            _ -> pure ()
          -- the check and the end of the hand-over in one transaction: the hand-over can be completed at the same
          -- time (commitHandOver), and this device is not the main device then
          handedOver <- withStore' $ \db ->
            getMainDevice db user >>= \case
              Nothing -> do
                getPendingChange db user >>= \case
                  Just ("main", _, _) -> clearPendingChange db user
                  _ -> pure ()
                pure False
              Just _ -> pure True
          when handedOver $ throwCmdError "the other device is the main device of the profile by now: it was not stopped"
          setProfileMainDevice_ user 0
      | otherwise ->
          handOverMain user dId 100 >>= \case
            Nothing -> pure $ CRDeviceMain user (Just dId)
            Just waiting -> do
              device <- withStore $ \db -> getDevice db user dId
              pure $ CRDeviceMainPending user device waiting
    Just _
      | dId /= 0 -> throwCmdError "the main device of the profile is chosen on the main device: this device is not the main device"
      | not lost -> throwCmdError "this device is not the main device of the profile: the main device gives its role to another device (/device main <device>, on the main device). Only when the main device is lost or broken: /device main 0 lost=on makes this device the main device without it, and the old main device must not come back"
      | otherwise -> do
          whenM (withStore' (`getProfileRemoved` user)) $ throwCmdError "this device was removed from the profile on another device"
          -- E9m, A4: a device that was added is the main device only when it takes part (see checkJoinGate)
          whenM (joinGateClosed user) $ throwCmdError "this device is still being connected to your other devices: wait until it is done"
          -- E9m (E8, F19): not while a message of the main device was lost here and this device does not know every
          -- device of the profile again: as the main device it would not tell them of what it changes, and its forced
          -- takeovers would not notify them
          whenM (listWaiting user) $ throwCmdError listWaitError
          -- E8, F16 (guard 1): not while the fence of this device is closed. A device whose removal aged at its router
          -- and that did not read it yet has its fence closed: it would be the main device of a profile that removed it
          unlessM (membershipFenceOpen user Nothing) $ throwCmdError fenceClosedError
          setProfileMainDevice_ user 0

-- | The main device gives its role to another device of the profile (E9m, A5a with F3; in the model of E8 the
-- MemHolder changes, which the model has no step for: the rule below is what its check of that step assumes).
-- The main device is each device's own record, and a device takes the steps of an add or of a removal from the
-- device that it has as the main device only. So the role moves only when nothing of the old main device is on
-- its way, and the new main device acts only when every device has it as the main device for what it sends:
--
-- 1. Not while this device adds or removes a device; and the hand-over is itself the one change of the profile
--    until it is complete (pending_change 'main'): this device adds and removes nothing in that time.
-- 2. Every device of the profile has read every message of this device about the devices of the profile ("ask",
--    "removed", the main device). They are sent without a number, in one stream for a device (sendNotice), and
--    "handover" is sent in that stream after them: a device that answers it ("handoverOk", with the number of this
--    hand-over) has read them. Not while the router of a device did not accept a "removed" yet: it could be given
--    to the agent again after "handover". The numbered messages of this device (a "join" for an invitation that a
--    device sent before its answer) are acknowledged by every device too (DCMAck) before the role moves.
-- 3. The device that becomes the main device is a device of the profile that the user confirmed (so it is not
--    removed), it takes part in the profile (it said "joined", as every device that this device added), and every
--    device is connected to it: a device that is not answers "handoverNo", and the hand-over ends.
-- 4. (F3) Then this device has the other device as the main device, and tells every device (commitHandOver): the
--    new main device gets the list of the devices and "you", and says "me" to every device before anything else
--    that it sends as the main device (receiveMainDevice). The agent delivers the messages of a connection in
--    order, so a device has it as the main device when it reads its "ask" or "removed". Between the steps no
--    device acts as the main device.
--
-- A device that is lost does not answer: the hand-over waits, and the user stops it (0 on this device) and
-- forgets that device first. A device with an earlier version does not answer either.
-- Waits for the given tenths of a second. Nothing: the other device is the main device. Otherwise the devices
-- that did not answer yet; the hand-over goes on in its thread (handOverLater), also after the chat started again.
handOverMain :: User -> Int64 -> Int -> CM (Maybe [Device])
handOverMain user newId tenths = do
  membershipPending user >>= \case
    -- the user asks for the same hand-over again: it goes on
    Just ("main", pendingId) | pendingId == newId -> pure ()
    Just change -> throwCmdError $ pendingChangeError change
    Nothing -> start
  wait tenths
  where
    start :: CM ()
    start = do
      devices <- withStore' (`getActiveUserDevices` user)
      unless (any (\Device {deviceId} -> deviceId == newId) devices) $ throwCmdError "the main device has to be a device of this profile that you confirmed"
      newUid <-
        withStore' (`getDeviceUid` newId)
          >>= maybe (throwCmdError $ "this device does not have the identifier of device " <> show newId <> " yet (it was connected with an earlier version): it cannot be the main device until it is online with this version") pure
      -- E9m, A4: a device that was added takes part when it said so ("joined"); a device with an earlier version
      -- does not say it
      whenM (withStore' (`getJoinPending` newId)) $
        throwCmdError $ "device " <> show newId <> " did not say yet that it is connected to your other devices (it has to be online, with this version): it cannot be the main device before that"
      forM_ devices $ \Device {deviceId = i} ->
        whenM (withStore' (`getJoinPending` i)) $
          throwCmdError $ "device " <> show i <> " did not say yet that it is connected to your other devices (it has to be online, with this version): the main device cannot be changed before that"
      -- E8, F16 (guard 2)
      unlessM (membershipFenceOpen user Nothing) $ throwCmdError fenceClosedError
      inFlight <- withStore' (`getRemovalsInFlight` user)
      unless (null inFlight) $
        throwCmdError $ "device " <> unwords (map show inFlight) <> " was not told of the last removal of a device yet (this device has to be online): try again in a moment"
      h <-
        withStore' (\db -> ifM (reservePendingChange db user "main" newId) (Just <$> startHandover db user) (pure Nothing))
          >>= maybe (throwCmdError "another device is being added to the profile or removed from it: wait until it is done") pure
      -- one that could not be given to the agent is given again (handOverLater)
      forM_ devices $ \Device {deviceId = i, agentConnId = AgentConnId acId} ->
        sendNotice user i acId "handover" (Just h) (Just $ DCMIntro DeviceIntro {introStep = "handover", introId = h, introLink = Just newUid}) `catchAllErrors` \_ -> pure ()
      handOverLater user
    wait :: Int -> CM (Maybe [Device])
    wait n = do
      (mainId, pending) <- withStore' $ \db -> (,) <$> getMainDevice db user <*> getPendingChange db user
      case pending of
        _ | mainId == Just newId -> pure Nothing
        Just ("main", pendingId, _)
          | pendingId == newId ->
              if n <= 0
                then Just <$> withStore' (\db -> getHandoverSeq db user >>= getHandoverWaiting db user)
                else liftIO (threadDelay 100000) >> wait (n - 1)
        _ -> throwCmdError "the main device was not changed: the change was stopped, or one of your devices is not connected to the device that was to be the main device"

-- | The thread of a hand-over of the main device (one for a profile, see forkAging; started again when the chat
-- starts, and by the commands that look at the change of the profile). It reads the hand-over that is recorded,
-- so it serves a hand-over that the user began after stopping another one.
-- When every device answered, it notes the number of the last numbered message to each device, and completes the
-- hand-over when the devices acknowledged up to these numbers (rule 2 of handOverMain): after the answers this
-- device sends no numbered message about the devices of the profile.
-- A "handover" that the agent could not deliver is given again, every 30 seconds while a device does not answer.
-- The hand-over is not completed either while the router of a device did not accept a notice of this device, of any
-- kind (E8, F15; getNoticesInFlight): such a notice can be sent again later (retryNotices, which this thread
-- calls every 30 seconds), and a device would read a message of this device as the main device after the change.
handOverLater :: User -> CM ()
handOverLater user = forkAging user "main" $ do
  thisRun <- fmap fst <$> chatReadVar agentAsync
  go thisRun Nothing (1 :: Int)
  where
    go thisRun noted n = do
      -- until the chat is stopped
      running <- (== thisRun) . fmap fst <$> chatReadVar agentAsync
      st <- if running then withStore' probe else pure Nothing
      forM_ st $ \(h, newId, waiting, seqs) -> do
        let next noted' = liftIO (threadDelay 300000) >> go thisRun noted' (n + 1)
        if not (null waiting)
          then do
            when (n `mod` 100 == 0) $
              forM_ waiting $ \Device {deviceId = i, agentConnId = AgentConnId acId} -> retryNotices i acId `catchAllErrors` \_ -> pure ()
            next Nothing
          else case noted of
            Just (h', upTo)
              | h' == h ->
                  if all (\(i, (_, acked)) -> maybe True (acked >=) (lookup i upTo)) seqs
                    then -- E8, F16 (guard 2): the commit only with the fence of this device open
                      ifM (membershipFenceOpen user Nothing) (unlessM (commitHandOver user newId h) $ next Nothing) (next noted)
                    else next noted
            _ -> next $ Just (h, [(i, sndSeq) | (i, (sndSeq, _)) <- seqs])
    -- the number of the hand-over, the device that becomes the main device, the devices that did not answer or
    -- whose router did not accept a notice of this device yet, and
    -- the numbers of the last message to each device and of the last one that it acknowledged
    probe :: DB.Connection -> IO (Maybe (Int64, Int64, [Device], [(Int64, (Int64, Int64))]))
    probe db =
      getPendingChange db user >>= \case
        Just ("main", newId, _) -> do
          active <- getActiveUserDevices db user
          if any (\Device {deviceId} -> deviceId == newId) active
            then do
              h <- getHandoverSeq db user
              waiting <- getHandoverWaiting db user h
              -- E8, F15: nor while what happened to a notice of this device is not known (it is given again)
              inFlight <- getNoticesInFlight db user
              let unknown = filter (\Device {deviceId = i} -> i `elem` inFlight && all (\Device {deviceId = w} -> w /= i) waiting) active
              -- E9x (task 255): a device that this device marked to rebuild, or sent the reset to, is not caught up
              -- (its numbers look acknowledged, see outboxCap): the hand-over waits until its rebuild ended, and the
              -- numbers are noted after that (the copy of the rebuild has the list of the devices)
              rebuilding <- filterM (\Device {deviceId = i} -> (&& all (\Device {deviceId = w} -> w /= i) (waiting <> unknown)) <$> deviceToRebuild db i) active
              seqs <- forM active $ \Device {deviceId = i} -> (,) i <$> getDeviceSndSeqs db i
              pure $ Just (h, newId, waiting <> unknown <> rebuilding, seqs)
            else clearPendingChange db user $> Nothing
        _ -> pure Nothing

-- | Every device answered the hand-over (handOverMain, rule 4): the other device is the main device of the profile
-- on this device, and the devices are told. Recorded in one transaction with the messages (sendNotice: a message
-- that could not be given to the agent is given again): this device does not stop being the main device without
-- the message that makes the other device the main device.
-- The new main device gets the list of the devices of the profile as this device has them (DeviceList: the removed
-- uids; it has them from the "removed" of this device already, by rule 2) just before "you", in the same stream:
-- it has the list when it becomes the main device, and takes the list from its main device as a device that was
-- added does. The other devices get the uid of the new main device.
-- False: the hand-over is not the one that the thread saw (it goes on waiting).
commitHandOver :: User -> Int64 -> Int64 -> CM Bool
commitHandOver user newId h = do
  told <- withStore' $ \db ->
    getPendingChange db user >>= \case
      Just ("main", pendingId, _) | pendingId == newId -> do
        devices <- getActiveUserDevices db user
        current <- getHandoverSeq db user
        waiting <- getHandoverWaiting db user h
        inFlight <- getNoticesInFlight db user
        if current == h && null waiting && null inFlight && any (\Device {deviceId} -> deviceId == newId) devices
          then do
            setMainDevice db user (Just newId)
            clearPendingChange db user
            newUid <- getDeviceUid db newId
            -- the version of this choice (see DCMMain): the number of the hand-over
            setMainVersion db user h (fromMaybe "" newUid)
            uids <- mapM (\Device {deviceId = i} -> getDeviceUid db i) $ filter (\Device {deviceId = i} -> i /= newId) devices
            removedUids <- getRemovedUids db user
            forM_ devices $ \Device {deviceId = i} -> do
              -- only the last choice of the main device is given again after a failure (see sendNotice)
              deleteNotices db i "main" Nothing
              if i == newId
                then do
                  deleteNotices db i "list" Nothing
                  void $ createNotice db user i "list" Nothing (Just $ encodeDeviceMsg $ DCMDeviceList DeviceList {activeUids = [u | Just u <- uids], removedUids})
                  void $ createNotice db user i "main" Nothing (Just $ encodeDeviceMsg $ DCMMain "you" (Just h))
                else void $ createNotice db user i "main" Nothing (Just $ encodeDeviceMsg $ DCMMain (maybe "other" ("uid:" <>) newUid) (Just h))
            pure $ Just devices
          else pure Nothing
      _ -> pure Nothing
  forM_ told $ \devices -> do
    forM_ devices $ \Device {deviceId = i, agentConnId = AgentConnId acId} -> resendNotices i acId `catchAllErrors` \_ -> pure ()
    toView $ CEvtDeviceMain user (Just newId)
    -- E8, F16 (round 4): what this device kept of the new main device (see holdIntro)
    flushHeld user newId
    -- the conversations that this device has go to the new main device now, so that what the user sees (the main
    -- device and where the conversations are) agrees; a conversation comes back when the user writes in it
    giveChatsToMainAsync user
  pure $ isJust told

giveChatsToMainAsync :: User -> CM ()
-- Without the time limit of a device that stops (see giveChatsToMain): this device goes on running, and after a
-- change of the main device it can have all the conversations of the profile.
giveChatsToMainAsync user = void . forkIO $ void (giveChatsToMainIn Nothing user) `catchAllErrors` eToView

setProfileMainDevice_ :: User -> Int64 -> CM ChatResponse
setProfileMainDevice_ user dId = do
  checkDevicesSupported
  devices <- withStore' (`getActiveUserDevices` user)
  mainId <-
    if dId == 0
      then pure Nothing
      else do
        unless (any (\Device {deviceId} -> deviceId == dId) devices) $ throwCmdError "the main device has to be a device of this profile that you confirmed"
        pure $ Just dId
  ownUid <- ownDeviceUid user
  -- The version of the choice (E8, F15; see DCMMain). This device makes itself the main device (the main device is
  -- lost): one more than it has, so that every device takes it, and of two devices that do it at the same time the
  -- one with the greater uid stays. This device is the main device already: the version that it has, the devices
  -- that have it take nothing.
  ver_ <- withStore' $ \db -> do
    wasMain <- isNothing <$> getMainDevice db user
    (mainSeq, _) <- getMainVersion db user
    setMainDevice db user mainId
    if dId == 0
      then do
        let ver = if wasMain then mainSeq else mainSeq + 1
        setMainVersion db user ver ownUid
        pure $ Just ver
      else pure Nothing
  -- a third device gets the uid of the main device (a device without the uids takes it as "other")
  mainUid <- if dId == 0 then pure Nothing else withStore' (`getDeviceUid` dId)
  forM_ devices $ \Device {deviceId, agentConnId = AgentConnId acId} ->
    -- without a number, as the other messages that change the devices of the profile (E9m, F5: see sendNotice)
    sendNotice user deviceId acId "main" Nothing (Just $ DCMMain (if dId == 0 then "me" else if deviceId == dId then "you" else maybe "other" ("uid:" <>) mainUid) ver_) `catchAllErrors` eToView
  -- E9m (E8, F19): this device is the main device, and the devices get its list after its "me" (see resendDeviceList)
  when (dId == 0) $ forM_ devices $ \Device {deviceId, agentConnId = AgentConnId acId} -> resendDeviceList user True deviceId acId
  pure $ CRDeviceMain user mainId

-- | Another device says which device is the main device of the profile (DCMMain).
-- E9m, A5a: only the main device gives its role. "you" and a third device are taken only from the device that this
-- device has as the main device; from another device they are dropped (it has an earlier version, where any
-- device named the main device, or it was the main device before).
-- "me" is taken from every device of the profile. The new main device says it after "you", on its connection to
-- this device and before its first "ask" or "removed": this device has it as the main device when it reads them,
-- also when the message of the old main device with its uid comes later, on another connection. And a device that
-- the user made the main device because the main device is lost says it (see setProfileMainDevice); when this
-- device is the main device that was taken for lost, it stops being it here, and a hand-over that it did not
-- complete ends.
-- "you": this device is the main device from now, and says so to its other devices.
-- E9m, A4: a device that was added and does not take part yet (see checkJoinGate) is not the main device: that it
-- was made the main device is kept, and it is the main device when it takes part.
--
-- E8, F15, the version of the choice (see DCMMain): a choice with a version is taken when it is later than the
-- one that this device has, by the number and then by the uid of the main device that it names, from any device
-- of the profile. So a "me" that comes late or twice changes nothing; of two devices that the user made the main
-- device at the same time, the one with the greater uid stays, on every device; and a main device that reads a
-- later choice stops being the main device: it adds and removes nothing from then (checkMembershipChange), and
-- drops the steps of the devices for a change that it began.
-- A choice without a version is of a device with a version of the app before this: it is taken by the rule above
-- ("you" and a third device from the main device, "me" from any device) while this device has no version yet, and
-- dropped when it has one (it could be late).
--
-- Who names a main device (E8, F16): with a version too, "you" and a third device are taken only from the device
-- that this device has as the main device (the hand-over that it completed); "me" names the device that sends it,
-- and is taken from a device of the profile that the user confirmed. So no device names another device with a
-- greater number. A device that this device removed names no main device at all.
-- The main device does not stay behind a choice that it dropped: when the choice was later than the one it has, it
-- says "me" again with a greater number (reassertMain), so that the devices that took the choice from the other
-- device have this device as the main device again, and read what it sends. Two cases: a device that it removes
-- made itself the main device (it did not read its removal yet; the devices that were told of the removal before
-- are told again after the "me", they could have dropped it), and a device gave the role to another device
-- while the user made this device the main device.
--
-- E8, F16 (round 4): the main device says "me" again at most once against a device while neither the version of this
-- device nor the status of that device changed (reassertOnce). Two main devices that each removed the other would
-- otherwise say it without end, each a number above the other; the devices that follow end on the greater of them.
-- And not while the fence of this device is closed (membershipFenceOpen): a device that cannot be sure that it read
-- what its devices sent does not act as the main device.
receiveMainDevice :: User -> Device -> Text -> Maybe Int64 -> CM ()
receiveMainDevice user device@Device {deviceId, agentConnId = AgentConnId fromConn} m ver_ = do
  ownUid <- ownDeviceUid user
  Device {deviceStatus = status} <- withStore $ \db -> getDevice db user deviceId
  (current, (haveSeq, haveUid), senderUid) <- withStore' $ \db -> (,,) <$> getMainDevice db user <*> getMainVersion db user <*> getDeviceUid db deviceId
  let dropChoice why = logWarn $ "device: the main device \"" <> m <> "\" of device " <> T.pack (show deviceId) <> " is dropped, " <> why
      -- the uid of the main device that the message names
      namedUid = case m of
        "me" -> fromMaybe "" senderUid
        "you" -> ownUid
        _ -> fromMaybe "" $ T.stripPrefix "uid:" m
      -- the version that this device has: as the main device, with its own uid
      have = (haveSeq, if isNothing current then ownUid else haveUid)
      takeChoice newVer = ifM ((m == "you" &&) <$> joinGateClosed user) (withStore' (`setJoinMain` user)) $ do
        when (isNothing current) $
          withStore' $ \db ->
            getPendingChange db user >>= \case
              Just ("main", _, _) -> clearPendingChange db user
              _ -> pure ()
        receiveMainDevice_ user device m
        forM_ newVer $ \n -> withStore' $ \db -> setMainVersion db user n namedUid
        when (m == "you") $ announceMain user deviceId
        -- E8, F27: a device that made itself the main device without the old one (lost=on: its "me" comes before
        -- any word of the old main device, which a hand-over sends first) gets a request to rebuild this device:
        -- what the old main device had and this device does not (a deletion, a setting) comes from no other device
        when (m == "me" && isJust current && current /= Just deviceId) $ withStore' $ \db -> setRebuildWanted db user True
        -- the main device changed, or says "me" (a new main device says it to every device when it is the main device:
        -- a request that came to it before was ignored): a rebuild that this device asked for is asked of it
        newMain <- withStore' (`getMainDevice` user)
        when (newMain /= current || m == "me") $ askMainRebuild user
      later n = isNothing current && (n, namedUid) > have
      -- E8, F16 (round 4): once against this device for one state of both, and with the fence open
      reassertOnce n andThen = do
        ck <- clientKey
        let key = (ck, fromConn)
        marked <- M.lookup key <$> liftIO (readTVarIO deviceReasserted)
        if marked == Just (have, status)
          then logWarn $ "device: this device said that it is the main device after a choice of device " <> T.pack (show deviceId) <> " already, not again"
          else
            ifM
              (membershipFenceOpen user (Just fromConn))
              ( do
                  reassertMain user n
                  liftIO $ atomically $ modifyTVar' deviceReasserted $ M.insert key ((n + 1, ownUid), status)
                  andThen
              )
              (logWarn "device: the fence of this device is closed, it does not say again that it is the main device")
  (>> resendRebuild) $ case ver_ of
    _ | status /= DSActive -> do
      dropChoice "it is not a device of the profile that takes part"
      forM_ ver_ $ \n -> when (later n) $ reassertOnce n $ do
        -- its removal was told already: again, after the "me"
        removing <- withStore' $ \db -> getPendingChange db user
        removedUid <- withStore' (`getDeviceUid` deviceId)
        -- E8, F22 (d): only a removal that was committed (the uid is kept as removed: tellDeviceRemoved, after the
        -- notice aged, or the "removed" of the main device). A device that was not removed and is not a device of the
        -- profile that takes part (not confirmed yet) is not told as removed.
        committed <- maybe (pure False) (\u -> withStore' $ \db -> isRemovedUid db user u) removedUid
        case removing of
          Just ("remove", removingId, _) | removingId == deviceId -> pure ()
          _ | committed -> tellDeviceRemoved user deviceId removedUid
          _ -> logWarn $ "device: device " <> T.pack (show deviceId) <> " is not a device of the profile that takes part, and was not removed: its removal is not told"
    Nothing
      | haveSeq > 0 -> dropChoice "it has no version and this device has one"
      | m /= "me" && current /= Just deviceId -> dropChoice "it is not the main device of the profile"
      | otherwise -> takeChoice Nothing
    Just n
      | (n, namedUid) <= have -> dropChoice "this device has a later choice of the main device"
      | current /= Just deviceId && m /= "me" -> do
          dropChoice "it is not the main device of the profile"
          when (later n) $ reassertOnce n (pure ())
      | otherwise -> takeChoice $ Just n
  where
    -- E8, F27: a new main device says "me" to every device when it is the main device; this device may have it as the
    -- main device already (from "uid:" of the old one) and drops the "me" as not later. A request to rebuild that
    -- came to that device before it was the main device was ignored: it goes again (see wantMainRebuild).
    resendRebuild = when (m == "me") $ do
      mainNow <- withStore' (`getMainDevice` user)
      when (mainNow == Just deviceId) $ askMainRebuild user

-- | This device is the main device, and dropped a choice of the main device with this number that was later than
-- the one it has (see receiveMainDevice): it says "me" to every device with a greater number.
reassertMain :: User -> Int64 -> CM ()
reassertMain user n = do
  ownUid <- ownDeviceUid user
  withStore' $ \db -> setMainVersion db user (n + 1) ownUid
  announceMain user 0

-- | This device became the main device of the profile: it says so to its devices, but the device that gave it the
-- role. Without a number, as the other messages that change the devices of the profile (see sendNotice): in the
-- stream of its "ask" and "removed", before them.
announceMain :: User -> Int64 -> CM ()
announceMain user fromId = do
  devices <- withStore' (`getActiveUserDevices` user)
  -- with the version of the choice that made it the main device (see DCMMain)
  (mainSeq, _) <- withStore' (`getMainVersion` user)
  forM_ devices $ \Device {deviceId = i, agentConnId = AgentConnId acId} ->
    when (i /= fromId) $ do
      sendNotice user i acId "main" Nothing (Just $ DCMMain "me" (Just mainSeq)) `catchAllErrors` \_ -> pure ()
      -- E9m (E8, F19): and its list, after the "me" (see resendDeviceList)
      resendDeviceList user True i acId

-- After this device said "me" again against a device (see reassertOnce in receiveMainDevice): the version that this
-- device had then and the status of that device, by the client and the connection to that device.
deviceReasserted :: TVar (M.Map (String, ConnId) ((Int64, Text), DeviceStatus))
deviceReasserted = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceReasserted #-}

-- | E8, F16 (round 4, the open window): an "ask" or a "removed" of a device of the profile that takes part, and that
-- this device does not have as the main device, is kept and not acknowledged to the agent, instead of being dropped
-- (True). A device that followed another device (one that made itself the main device and was removed before this
-- device read its removal) dropped what the main device sent: a dropped "ask" left it without the new device, and its
-- forced takeovers ended without notifying that device (R-ADD). Kept, the message holds them: the agent ends no
-- forced takeover while the client did not acknowledge a message of a device (F8), as for an "ask" whose invitation
-- cannot be made yet (askLater). The cost is only on this device: its takeovers wait.
-- It is processed, in the order the messages came, when that device is the main device here again (flushHeld; and
-- before the next of its messages), and dropped with its acknowledgement when that device is removed here or leaves
-- (discardHeld). In memory: after a restart the agent gives the messages that were not acknowledged again.
-- Not kept: a message of a device that this device removed (it names nothing, see whenActive), and the other steps.
holdIntro :: User -> Device -> DeviceIntro -> Maybe AgentMsgId -> CM Bool
holdIntro user device@Device {deviceId, agentConnId = AgentConnId acId} i@DeviceIntro {introStep} msgId_
  -- E9m (E8, F19): a hand-over of the main device is answered only when this device knows the devices of the profile
  -- again after it lost a message of its main device (see startListWait): the answer says that it read every message
  -- of the main device about them. Kept until then, after what was kept before it.
  | introStep == "handover" = withHeldLock acId $ ifM (listWaiting user) keep $ do
      mainId <- withStore' (`getMainDevice` user)
      if mainId == Just deviceId
        then ifM (processHeld user device) (pure False) (flushHeld user deviceId >> keep)
        else pure False
  | introStep /= "ask" && introStep /= "removed" = pure False
  | otherwise = withHeldLock acId $ do
      mainId <- withStore' (`getMainDevice` user)
      if mainId == Just deviceId
        then do
          -- the device is the main device again: what was kept of it comes first
          drained <- processHeld user device
          if drained then pure False else flushHeld user deviceId >> keep
        else keep
  where
    keep = do
      ck <- clientKey
      liftIO $ atomically $ modifyTVar' deviceHeldIntros $ M.insertWith (\new old -> old <> new) (ck, acId) [(i, msgId_)]
      logWarn $ "device: \"" <> introStep <> "\" of device " <> T.pack (show deviceId) <> " is kept, it is not the main device of the profile"
      pure True

-- The messages that holdIntro kept, by the client and the connection to the device, in the order they came; Nothing:
-- a message of a bundle, with no message of the agent to acknowledge.
deviceHeldIntros :: TVar (M.Map (String, ConnId) [(DeviceIntro, Maybe AgentMsgId)])
deviceHeldIntros = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHeldIntros #-}

deviceHeldLocks :: TVar (M.Map ConnId (TMVar ()))
deviceHeldLocks = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceHeldLocks #-}

-- A lock for what is kept of a device: what is kept is processed before the next message of that device.
withHeldLock :: ConnId -> CM a -> CM a
withHeldLock acId a = do
  lock <- liftIO $ do
    new <- newTMVarIO ()
    atomically $ stateTVar deviceHeldLocks $ \m -> case M.lookup acId m of
      Just l -> (l, m)
      Nothing -> (new, M.insert acId new m)
  withDeviceLock lock a

-- With the lock: processes what is kept of the device, in order, and acknowledges each message. True: nothing is
-- kept any more. An "ask" whose invitation cannot be made yet stays, with what came after it.
processHeld :: User -> Device -> CM Bool
processHeld user device@Device {agentConnId = AgentConnId acId} = do
  ck <- clientKey
  let go =
        (M.lookup (ck, acId) <$> liftIO (readTVarIO deviceHeldIntros)) >>= \case
          Just ((i@DeviceIntro {introStep}, msgId_) : _) ->
            -- a hand-over waits while this device waits for the list of its main device (see holdIntro)
            ifM ((introStep == "handover" &&) <$> listWaiting user) (pure False) $
              tryAllErrors (receiveDeviceIntro user device i) >>= \case
                Right () -> do
                  forM_ msgId_ $ \mId -> withAgent (\a -> ackMessageAsync a "" acId mId Nothing) `catchAllErrors` \_ -> pure ()
                  liftIO $ atomically $ modifyTVar' deviceHeldIntros $ M.update (\l -> let l' = drop 1 l in if null l' then Nothing else Just l') (ck, acId)
                  go
                Left _ -> pure False
          _ -> pure True
  go

-- | The device is the main device here (again): what this device kept of it is processed (see holdIntro), in a
-- thread, tried again every 5 seconds while an "ask" cannot be processed yet, until the chat is stopped or the device
-- is not the main device here any more.
flushHeld :: User -> Int64 -> CM ()
flushHeld user mainId = do
  ck <- clientKey
  d_ <- withStore' $ \db -> runExceptT $ getDevice db user mainId
  forM_ d_ $ \mainDevice@Device {agentConnId = AgentConnId acId} ->
    whenM (M.member (ck, acId) <$> liftIO (readTVarIO deviceHeldIntros)) $ void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
      thisRun <- fmap fst <$> chatReadVar agentAsync
      let go = do
            drained <- withHeldLock acId $ do
              stillMain <- (== Just mainId) <$> withStore' (`getMainDevice` user)
              if stillMain then processHeld user mainDevice else pure True
            running <- (== thisRun) . fmap fst <$> chatReadVar agentAsync
            unless (drained || not running) $ liftIO (threadDelay 5000000) >> go
      go

-- | The device is removed here, or it left: what this device kept of it is dropped, and acknowledged to the agent
-- (see holdIntro).
discardHeld :: ConnId -> CM ()
discardHeld acId = do
  ck <- clientKey
  held <- liftIO $ atomically $ stateTVar deviceHeldIntros $ \m -> (fromMaybe [] $ M.lookup (ck, acId) m, M.delete (ck, acId) m)
  forM_ [mId | (_, Just mId) <- held] $ \mId -> withAgent (\a -> ackMessageAsync a "" acId mId Nothing) `catchAllErrors` \_ -> pure ()

-- | E9m (E8, F19): the encryption of the connection to another device of the profile (RSYNC of the agent).
-- A message of the device that could not be decrypted is lost (deviceMsgLost). When the encryption is agreed again
-- and this device is the main device, the device gets the list of the devices again (resendDeviceList): the lost
-- message can have been a message of this device about them.
deviceRatchetSync :: User -> Device -> RatchetSyncState -> Maybe AgentCryptoError -> CM ()
deviceRatchetSync user device@Device {deviceId = dId, agentConnId = AgentConnId acId} rss = \case
  Just _ -> deviceMsgLost user device False
  Nothing
    | rss == RSOk -> whenM (isNothing <$> withStore' (`getMainDevice` user)) $ resendDeviceList user False dId acId
    | otherwise -> pure ()

-- | A message of the device was lost here. The agent sends its own lease notices again after the encryption is
-- agreed again (E9f3), but not the messages of the chat: a lost "ask" of the main device left this device without the
-- new device, the main device took the "ask" as aged, and the forced takeovers of this device ended without
-- notifying the new device, which could hold the conversation (E8, F19). So, when the device is the main device here,
-- this device waits for its list of the devices (startListWait). The encryption is agreed again at once (force: the
-- tests, where it is not broken): no user confirms the connection to a device, and only then the agent of the device
-- sends its leases and the main device its list.
deviceMsgLost :: User -> Device -> Bool -> CM ()
deviceMsgLost user Device {deviceId = dId, agentConnId = AgentConnId acId} force = do
  whenM ((== Just dId) <$> withStore' (`getMainDevice` user)) $ startListWait user
  void (withAgent $ \a -> synchronizeRatchet a acId PQSupportOn force) `catchAllErrors` \e ->
    logWarn $ "device: the encryption with device " <> T.pack (show dId) <> " is not agreed again: " <> T.pack (show e)

-- | E9m (E8, F19): a message of the main device was lost here. Until this device read a list of the devices from its
-- main device (any message that this device reads from that device after the lost one was sent after it, so the list
-- has the device of a lost "ask") and is connected to every device in it (listReceived, checkListWait):
-- - its forced takeovers do not end: the agent holds them (setUserDevicesListWait), as while a message of a device
--   is not acknowledged (F8);
-- - it does not make itself the main device (lost=on, see setProfileMainDevice);
-- - it does not answer a hand-over of the main device (see holdIntro).
-- The cost is only on this device, and it ends when the main device sends its list: after the encryption is agreed
-- again (resendDeviceList), or when another device becomes the main device (it sends its list after its "me").
startListWait :: User -> CM ()
startListWait user = do
  withStore' $ \db -> setListWait db user 1 []
  setAgentListWait user True
  logWarn "device: a message of the main device was lost, this device waits for its list of the devices"

-- | E8, F21 Q1: a store error is taken as waiting (what waits is refused or kept, not done).
listWaiting :: User -> CM Bool
listWaiting user = ((/= 0) <$> withStore' (`getListWait` user)) `catchAllErrors` \e -> logWarn ("device: the wait for the list of the devices could not be read, taken as waiting: " <> T.pack (show e)) $> True

-- | E9m (E8, F21 Q3): the gate of this device opens (checkJoinGate) while devices of the list of the main device are
-- not connected to it, because their "ask" aged. It waits for them (state 2 with their uids; checkListWait ends
-- it): its forced takeovers do not end before. While it waits for a list after a loss (state 1) nothing changes:
-- that list has these devices (the main device asked them for this device), or they were removed.
startAgedWait :: User -> [Text] -> CM ()
startAgedWait user aged = do
  withStore' $ \db ->
    getListWait db user >>= \case
      1 -> pure ()
      2 -> getListWaitUids db user >>= \uids -> setListWait db user 2 (S.toList $ S.fromList $ uids <> aged)
      _ -> setListWait db user 2 aged
  setAgentListWait user True
  logWarn $ "device: this device takes part without " <> T.pack (show (length aged)) <> " device(s) of the profile whose ask aged, its forced takeovers wait for them"

-- | E9m (E8, F21 Q1): when the chat starts, before the agent subscribes and goes on with the forced takeovers that did
-- not end (resumeLeaseGrants of the agent, at the end of subscribeAllConnections): the agent does not store the hold
-- (setUserDevicesListWait). A store error is taken as waiting.
initListWait :: User -> CM ()
initListWait user = when devicesSupported $ listWaiting user >>= setAgentListWait user

listWaitError :: String
listWaitError = "this device lost a message of the main device and did not get the list of your devices from it again, or it is not connected yet to devices that the main device has: it cannot be the main device before that. If the main device is lost, make another device the main device (/device main 0 lost=on there)"

setAgentListWait :: User -> Bool -> CM ()
#if defined(dbPostgres)
setAgentListWait _ _ = pure ()
#else
setAgentListWait user waits = withAgent $ \a -> liftIO $ setUserDevicesListWait a (aUserId user) waits
#endif

-- | The list of the devices came from the main device (DeviceList) while this device waits for it (startListWait):
-- it waits for the devices of the list that it is not connected to. For each device that it has no record of (the
-- lost message was the "ask" for it) it asks the main device for that "ask" again ("ask?"); a device that has no uid
-- here is asked for its uid (it can be one of them).
listReceived :: User -> ConnId -> [Text] -> CM ()
listReceived user mainConn activeUids =
  whenM (listWaiting user) $ do
    withStore' $ \db -> setListWait db user 2 activeUids
    missing <- listMissing user
    unless (null missing) $ do
      unknown <- withStore' $ \db -> filterM (fmap isNothing . getDeviceByUid db user) missing
      devices <- withStore' (`getActiveUserDevices` user)
      noUid <- filterM (\Device {deviceId = i} -> isNothing <$> withStore' (`getDeviceUid` i)) devices
      forM_ noUid $ \Device {agentConnId = AgentConnId acId} ->
        sendDeviceChatMsg acId (DCMIntro DeviceIntro {introStep = "uid?", introId = 0, introLink = Nothing}) `catchAllErrors` \_ -> pure ()
      forM_ unknown $ \deviceUid ->
        sendDeviceChatMsg mainConn (DCMIntro DeviceIntro {introStep = "ask?", introId = 0, introLink = Just deviceUid}) `catchAllErrors` \_ -> pure ()
    checkListWait user

-- The uids of the list of the main device that this device waits for: not its own, not removed, and no device of
-- the profile that the user confirmed has it here.
listMissing :: User -> CM [Text]
listMissing user = do
  ownUid <- ownDeviceUid user
  withStore' $ \db -> do
    uids <- getListWaitUids db user
    flip filterM (filter (/= ownUid) uids) $ \deviceUid -> do
      removed <- isRemovedUid db user deviceUid
      here <- maybe False (\Device {deviceStatus = st} -> st == DSActive) <$> getDeviceByUid db user deviceUid
      pure $ not removed && not here

-- | When this device is connected to every device of the list of its main device (see listReceived), it does not
-- wait any more: its forced takeovers end from then, and what it kept of the main device (a hand-over) is processed.
-- Checked when a device becomes a device of the profile here, says its uid, or is removed.
checkListWait :: User -> CM ()
checkListWait user =
  whenM ((== 2) <$> withStore' (`getListWait` user)) $ do
    missing <- listMissing user
    when (null missing) $ do
      withStore' $ \db -> setListWait db user 0 []
      setAgentListWait user False
      withStore' (`getMainDevice` user) >>= mapM_ (flushHeld user)

-- | E9m (E8, F19): this device is the main device, and the device gets the list of the devices (DeviceList, as in the
-- copy of the profile), in the stream of "ask", "removed" and "me" (a notice), after what was given before. When the
-- encryption with the device was agreed again (the device can have lost a message of this device, and waits for the
-- list, see startListWait), and after the "me" of this device when it became the main device (a device that waits
-- for the list of its earlier main device, which is lost, gets it from this one). A device with an earlier version
-- takes the removed uids of the list, as in the copy.
-- In a thread: with the fence of this device open (a step of the main device, E8 F16), and while it is the main
-- device. Given to the agent again for a minute when it does not take it yet (it sends only when the encryption is
-- agreed on both devices), and later with the next notice to the device.
-- afterMe: after a "me" of this device; otherwise after the encryption was agreed again (only for the tests, see
-- setDeviceListResendHeld).
resendDeviceList :: User -> Bool -> Int64 -> ConnId -> CM ()
resendDeviceList user afterMe dId acId = void . forkIO $ (`catchAllErrors` \_ -> pure ()) $ do
  ck <- clientKey
  thisRun <- fmap fst <$> chatReadVar agentAsync
  let running = (== thisRun) . fmap fst <$> chatReadVar agentAsync
      heldForTest = maybe False (\v -> v == 1 || (v == 2 && afterMe)) . M.lookup ck <$> liftIO (readTVarIO deviceListResendHeld)
      waitTest = whenM ((&&) <$> heldForTest <*> running) $ liftIO (threadDelay 1000000) >> waitTest
  waitTest
  whenM (waitMembershipFence user) $ do
    -- in one transaction with the check: a hand-over that completes at the same time gives its own list to the new
    -- main device (commitHandOver), which this one would replace after its "you"
    recorded <- withStore' $ \db -> do
      stillMain <- isNothing <$> getMainDevice db user
      devActive <- either (const False) (\Device {deviceStatus = st} -> st == DSActive) <$> runExceptT (getDevice db user dId)
      if stillMain && devActive
        then do
          msg <- deviceListFor db user dId
          deleteNotices db dId "list" Nothing
          void $ createNotice db user dId "list" Nothing (Just $ encodeDeviceMsg msg)
          pure True
        else pure False
    let hand :: Int -> CM ()
        hand n =
          tryAllErrors (handNotices dId acId) >>= \case
            Right () -> pure ()
            Left _ -> whenM ((n > 0 &&) <$> running) $ liftIO (threadDelay 2000000) >> hand (n - 1)
    when recorded $ hand 30

-- The list of the devices of the profile for a device (DeviceList): the other devices that the user confirmed (not
-- this device, not that device) and the removed uids.
deviceListFor :: DB.Connection -> User -> Int64 -> IO DeviceChatMsg
deviceListFor db user dId = do
  others <- filter (\Device {deviceId = i} -> i /= dId) <$> getActiveUserDevices db user
  uids <- mapM (\Device {deviceId = i} -> getDeviceUid db i) others
  removedUids <- getRemovedUids db user
  pure $ DCMDeviceList DeviceList {activeUids = [u | Just u <- uids], removedUids}

-- For the tests only (setDeviceLoseAsk): how many "ask" of the main device a client takes as lost.
deviceLoseAsk :: TVar (M.Map String Int)
deviceLoseAsk = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceLoseAsk #-}

setDeviceLoseAsk :: ChatController -> Maybe Int -> IO ()
setDeviceLoseAsk = setBundleSetting deviceLoseAsk

-- For the tests only (setDeviceUsersFail): the chat that starts does not read its users (startChatController, E8
-- F23: a store error there).
deviceUsersFail :: TVar (M.Map String Int)
deviceUsersFail = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceUsersFail #-}

setDeviceUsersFail :: ChatController -> Bool -> IO ()
setDeviceUsersFail cc failing = setBundleSetting deviceUsersFail cc (if failing then Just 1 else Nothing)

deviceUsersFailForTest :: CM Bool
deviceUsersFailForTest = maybe False (> 0) <$> (M.lookup <$> clientKey <*> liftIO (readTVarIO deviceUsersFail))

-- For the tests only (setDeviceListResendHeld): the main device does not send its list (resendDeviceList) while set:
-- 1 every list, 2 only the lists after a "me" (the lists after the encryption was agreed again go).
deviceListResendHeld :: TVar (M.Map String Int)
deviceListResendHeld = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceListResendHeld #-}

setDeviceListResendHeld :: ChatController -> Bool -> IO ()
setDeviceListResendHeld cc hold = setBundleSetting deviceListResendHeld cc (if hold then Just 1 else Nothing)

-- | For the tests only: from now the lists after a "me" are held, and the others go (see deviceListResendHeld).
setDeviceListResendHeldAfterMe :: ChatController -> IO ()
setDeviceListResendHeldAfterMe cc = setBundleSetting deviceListResendHeld cc (Just 2)

-- | E8, F16 (guards 1 and 2): the fence of this device for the profile (R-FENCE of the agent) is open: every router
-- session of a queue from its devices was confirmed live within the fence interval, and no message of a device waits
-- unread there. A device whose removal aged at its router and that did not read it has its fence closed. So a device
-- makes itself the main device (lost=on) and does each step of the main device (an add, an "ask", a removal and its
-- commit, the list, a hand-over and its commit) only with its fence open: the model's MemHolder => ~agedRm, for each
-- step.
-- The agent checks the fence of the devices of the user (userDevicesFenceOpen, E8 F18): a profile without devices has
-- none, and a profile without contacts has one too. With the connection of a device whose message is being processed
-- (Nothing: a thread of its own or a command) the fence does not wait for that message.
membershipFenceOpen :: User -> Maybe ConnId -> CM Bool
#if defined(dbPostgres)
membershipFenceOpen _ _ = pure True
#else
membershipFenceOpen user except_ = do
  ck <- clientKey
  shut <- maybe False (> 0) . M.lookup ck <$> liftIO (readTVarIO deviceFenceShut)
  if shut
    then pure False
    else withAgent $ \a -> liftIO $ runReaderT (userDevicesFenceOpen a (aUserId user) except_) (agentEnv a)
#endif

-- | Waits until the fence of this device is open (True), checked every 3 seconds, or the chat was stopped (False). In
-- a thread of its own (see membershipFenceOpen).
waitMembershipFence :: User -> CM Bool
waitMembershipFence user = do
  thisRun <- fmap fst <$> chatReadVar agentAsync
  let go = ifM (membershipFenceOpen user Nothing) (pure True) $ do
        liftIO $ threadDelay 3000000
        running <- (== thisRun) . fmap fst <$> chatReadVar agentAsync
        if running then go else pure False
  go

-- The fence of a client taken as closed, for the tests only (setDeviceFenceShut): a test cannot close the fence of the
-- agent (the router is up, the devices answer).
deviceFenceShut :: TVar (M.Map String Int)
deviceFenceShut = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceFenceShut #-}

setDeviceFenceShut :: ChatController -> Bool -> IO ()
setDeviceFenceShut cc shut = setBundleSetting deviceFenceShut cc (if shut then Just 1 else Nothing)

receiveMainDevice_ :: User -> Device -> Text -> CM ()
receiveMainDevice_ user Device {deviceId} m = do
  current <- withStore' (`getMainDevice` user)
  third <- case T.stripPrefix "uid:" m of
    Just deviceUid -> fmap (\Device {deviceId = dId} -> dId) <$> withStore' (\db -> getDeviceByUid db user deviceUid)
    Nothing -> pure Nothing
  let mainId = case m of
        "you" -> Nothing
        "me" -> Just deviceId
        -- a third device: by its uid, or (without it) this device knows only that it is another device
        _ -> case third of
          Just dId -> Just dId
          Nothing -> if current == Just deviceId || isNothing current then Just (-1) else current
  withStore' $ \db -> setMainDevice db user mainId
  toView $ CEvtDeviceMain user mainId
  -- E8, F16 (round 4): what this device kept of that device while it had another main device (see holdIntro)
  forM_ mainId $ \i -> when (i > 0) $ flushHeld user i
  -- the user made the other device the main device: the conversations that this device has go to it
  when (m == "me") $ giveChatsToMainAsync user

-- | This device stops being used (the app goes to the background, is suspended or closed): it gives the
-- conversations of the profile that it has to the main device, when the main device is another device
-- (R-SLEEP, R-BG, R-QUIT). A conversation with messages to deliver stays; the user gets it back when they send.
-- Returns the number of connections given.
--
-- Not all at once (E9g4): a grant is one message or more for each connection, in the queue of the connection to
-- the main device (128 messages on a router), and it is final when it is made. All the connections of a device
-- with many conversations, given to a main device that is offline, filled that queue: the grants over it waited
-- on this device, which stops, their conversations were on no device until both devices were online at the same
-- time, and no request and no notice of a forced takeover reached the main device behind them.
-- So this device gives deviceGiveMax connections at most before the main device answered: it acknowledged a
-- numbered message that this device sent after them, so it read them. Then the next ones, a few at a time, each
-- time when the grants before are sent to the router, for deviceGiveTime (15 s) at most. The main device does not
-- answer (it is offline, or its app does not run): the first connections are given as before, it has them when
-- it is back, and the others stay on this device. They are given when the main device asks for one (the user
-- writes there, while this device is online), by the next call, or by the idle rule (giveIdleChats).
giveChatsToMain :: User -> CM Int
giveChatsToMain user = do
  secs <- asks $ deviceGiveTime . config
  giveChatsToMainIn (Just $ fromIntegral secs) user

-- | As giveChatsToMain, for the time at most; without a time: until all is given, or the main device does not
-- answer, or the router does not take the grants. For the device that gives because the main device changed.
giveChatsToMainIn :: Maybe NominalDiffTime -> User -> CM Int
giveChatsToMainIn limit user
  | not devicesSupported = pure 0
  | otherwise =
      withStore' (`getMainDevice` user) >>= \case
        Just dId | dId > 0 -> do
          devices <- withStore' (`getActiveUserDevices` user)
          case filter (\Device {deviceId} -> deviceId == dId) devices of
            Device {agentConnId = AgentConnId acId} : _ -> do
              startTs <- liftIO getCurrentTime
              give dId acId startTs (2 :: Int) 0
            [] -> pure 0
        _ -> pure 0
  where
    -- a connection can stay because a message of the other device was not acknowledged yet: one more try
    give dId acId startTs tries n = do
      connIds <- withStore' (`getUserConnsHeld` user)
      (n', refused) <- giveBatches dId acId startTs connIds n
      if tries > 1 && refused
        then liftIO (threadDelay 700000) >> give dId acId startTs (tries - 1) n'
        else pure n'
    -- the number given, and whether the agent refused to give a connection (not: no room, or no time)
    giveBatches :: Int64 -> ConnId -> UTCTime -> [AgentConnId] -> Int -> CM (Int, Bool)
    giveBatches _ _ _ [] n = pure (n, False)
    giveBatches dId acId startTs connIds n = do
      nowTs <- liftIO getCurrentTime
      room <- if maybe False (diffUTCTime nowTs startTs >) limit then pure 0 else giveRoom dId acId
      if room <= 0
        then pure (n, False)
        else do
          let (batch, others) = splitAt (min deviceIdleBatch room) connIds
          given <- withAgent $ \a -> releaseConnections a acId [cId | AgentConnId cId <- batch]
          -- the chat learns of it from the events of the agent too: recorded here so that the next try does not repeat
          withStore' $ \db -> forM_ given $ \cId -> setConnHeld db (AgentConnId cId) False
          gaveToMain dId acId (length given)
          let n' = n + length given
          -- the router does not take the grants (the queue of the main device is full, or this device is offline):
          -- no more grants behind them
          accepted <- if null given then pure True else grantsAccepted acId (30 :: Int)
          (n'', refused) <- if accepted then giveBatches dId acId startTs others n' else pure (n', False)
          pure (n'', refused || length given < length batch)
    grantsAccepted acId k = do
      work <- withAgent (`connectionHasWork` acId) `catchAllErrors` \_ -> pure True
      if not work
        then pure True
        else if k <= 0 then pure False else liftIO (threadDelay 100000) >> grantsAccepted acId (k - 1)

-- The connections that this device gave to its main device and that the main device did not answer for, and the
-- number of the last numbered message for the main device when the last of them was given: by the connection to
-- the device (the clients of a test are in one process). In this run of the app: see giveRoom.
deviceGivenUnanswered :: TVar (M.Map ConnId (Int, Int64))
deviceGivenUnanswered = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceGivenUnanswered #-}

-- How long giveChatsToMain waits for the answer of the main device, in quarters of a second. A device
-- acknowledges a numbered message a second after it came (ackDeviceLater).
deviceGiveAnswerWait :: Int
deviceGiveAnswerWait = 16

-- | This device gave the connections to the main device (see giveRoom).
gaveToMain :: Int64 -> ConnId -> Int -> CM ()
gaveToMain dId mainConn n = when (n > 0) $ do
  -- a numbered message with a number after this one is behind the grants in the queue of the main device
  (sentN, _) <- withStore' (`getDeviceSndSeqs` dId)
  liftIO $ atomically $ modifyTVar' deviceGivenUnanswered $ M.insertWith (\_ (n0, _) -> (n0 + n, sentN)) mainConn (n, sentN)

-- | How many connections this device can give to its main device now: deviceGiveMax (16) less those that it gave
-- and that the main device did not answer for. The main device answered when it acknowledged a numbered message
-- that this device sent after the grants: it is in the queue behind them, so the main device read them, and it
-- reads now. With no room this device sends such a message when none is on its way (an empty DCMHolds, as
-- mainReachable does; one for the connections that wait for an answer, not one for each call) and waits a few
-- seconds for the acknowledgement.
--
-- No room, and no wait, while the main device is a whole window of numbered messages behind: these are in its
-- queue already. A main device that does not number and acknowledge (an older version) gets deviceGiveMax
-- connections in one run of the app.
--
-- What is counted is in memory: every run of the app can give deviceGiveMax connections to a main device that
-- does not answer. A device does not get a conversation back from a main device that is offline, so the runs
-- give what the device had when the main device went offline, deviceGiveMax at a time.
giveRoom :: Int64 -> ConnId -> CM Int
giveRoom dId mainConn = do
  maxGiven <- asks $ max 1 . deviceGiveMax . config
  window <- windowSetting
  let -- the room, whether an answer can come, and whether a message has to be sent for it
      room :: CM (Int, Bool, Bool)
      room = do
        (behind, (sentN, ackedN), toRebuild) <- withStore' $ \db -> (,,) <$> outboxBehind db dId window <*> getDeviceSndSeqs db dId <*> deviceToRebuild db dId
        liftIO $ atomically $ stateTVar deviceGivenUnanswered $ \m -> case M.lookup mainConn m of
          -- E9x (task 255): a main device that this device marked to rebuild, or sent the reset to, reads nothing of
          -- what this device sends: its numbers look acknowledged (outboxCap), and it would get connections
          _ | behind || toRebuild -> ((0, False, False), m)
          Just (_, seqN) | ackedN > seqN -> ((maxGiven, False, False), M.delete mainConn m)
          Just (n, seqN) -> ((maxGiven - n, True, sentN <= seqN), m)
          Nothing -> ((maxGiven, False, False), m)
      waitAnswer :: Int -> CM Int
      waitAnswer k = do
        (r, _, _) <- room
        if r > 0 || k <= 0 then pure r else liftIO (threadDelay 250000) >> waitAnswer (k - 1)
  (r, canAnswer, toAsk) <- room
  numbers <- maybe False snd <$> withStore' (\db -> getDeviceFlow db (AgentConnId mainConn))
  if r > 0 || not canAnswer || not numbers
    then pure r
    else do
      when toAsk $ sendDeviceChatMsg mainConn (DCMHolds []) `catchAllErrors` \_ -> pure ()
      waitAnswer deviceGiveAnswerWait

-- | All profiles of the app. Errors are shown, they do not stop the app from stopping.
giveAllChatsToMain :: CM Int
giveAllChatsToMain
  | not devicesSupported = pure 0
  | otherwise = do
      users <- withStore' getUsers
      sum <$> forM users (\u -> giveChatsToMain u `catchAllErrors` \e -> eToView e $> 0)

-- | R-IDLE in the core (E9i; Kacper, 2026-12-23, Vikunja #224: with the dogfood build the conversations stayed on
-- the laptop, and the phone, the main device, did not have them when the laptop slept). A device that is not the
-- main device of a profile gives a conversation that the user did not use on it for the idle time back to the main
-- device, by itself, whatever the app shows: each conversation at its own time, in all apps (the timer of the
-- desktop app gave all conversations at once, after minutes, and only while its window was not used).
--
-- "Used": the user sent to the conversation from this device (a message, an edit, a deletion, a reaction, a call),
-- the app asked for it because the user started to write, or this device got it. A message that the user is
-- writing does not count: the core does not know of it. A send after the conversation went back asks for it, as
-- any send on a device that does not have a conversation.
--
-- Only while the main device answers: a grant is final when it is made (this device stops holding and receiving,
-- the main device holds when it reads the grant), so a conversation given to a main device that is offline is
-- with nobody until that device is back, and this device, which the user may be using, cannot send in it or
-- receive in it. That is worse than keeping it. So this device first sends the main device a numbered message and
-- gives only when the main device acknowledged that number in the seconds after it was sent (an acknowledgement
-- of a number is not older than the message with the number: an old acknowledgement that the router kept while
-- this device was offline or asleep does not count). The devices that stop (the app is closed, suspended or goes
-- to the background) give without asking, as before: they cannot keep the conversation anyway.
--
-- Not given: a conversation with a message to deliver or to acknowledge, a call, or a closed fence (the agent
-- refuses, as for any grant; it is tried again later, less and less often), and a conversation with a file that
-- this device is sending (the description of the file is sent to the contact when the upload ends).
-- A few conversations at a time, and the next ones when the grants of the ones before were sent: a device that
-- starts with many conversations does not fill the queue of the main device.
deviceIdleWorker :: CM ()
deviceIdleWorker = do
  idleSecs <- asks $ deviceIdleAfter . config
  started <- chatReadVar agentAsync
  when (devicesSupported && idleSecs > 0) $ forM_ started $ \(a, _) -> go idleSecs a
  where
    go idleSecs a = do
      liftIO $ threadDelay $ max 1 (min 5 (idleSecs `div` 6)) * 1000000
      -- until the chat is stopped (this is started again when the chat starts again)
      running <- maybe False ((== a) . fst) <$> chatReadVar agentAsync
      when running $ do
        (withStore' getUsers >>= mapM_ (\u -> giveIdleChats idleSecs u `catchAllErrors` \_ -> pure ())) `catchAllErrors` \_ -> pure ()
        go idleSecs a

-- When this device gives a connection that it has back to the main device, and how many times the agent refused
-- to give it. With the client: the connection of a contact has the same ID on all devices of the user, and the
-- clients of a test are in one process.
deviceIdleDue :: TVar (M.Map (String, AgentConnId) (UTCTime, Int))
deviceIdleDue = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceIdleDue #-}

-- The numbered message that this device sent to its main device to learn that it answers, and when: by the
-- connection to the device (see mainReachable).
deviceIdleAsked :: TVar (M.Map ConnId (Int64, UTCTime))
deviceIdleAsked = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceIdleAsked #-}

-- When the last message of a device came, in this run of the app: by the connection to the device.
deviceSeenTimes :: TVar (M.Map ConnId UTCTime)
deviceSeenTimes = unsafePerformIO $ newTVarIO M.empty
{-# NOINLINE deviceSeenTimes #-}

-- The connections to devices whose router refused the last message with QUOTA (the last MWARN event of the agent
-- for the connection; the queue of the device is full), in this run of the app (E9f3d). A message that the router
-- accepted (SENT) or another warning ends it. Not kept: after a start the agent tries again at once, and the first
-- refusal sets it again. For the line "waiting for the device's router" of a device that is being removed
-- (routerQueueFull, see listDevices).
deviceQueueFull :: TVar (S.Set ConnId)
deviceQueueFull = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceQueueFull #-}

-- The connections to devices whose router refused a notice of the leases with AUTH while the device was not removed
-- or forgotten here (DEV_UNREACHABLE of the agent; E9f3b, E9vf4), in this run of the app: a forced takeover or a
-- removal waits for that notice. A message that the router accepted (SENT: the notice is first in the queue, so it
-- went) or the removal of the device by the user ends it. Not kept: after a start the agent tries the notice again
-- at once and says it again at the first refusal. For the line "can't be reached" (unreachable, see listDevices).
deviceUnreachable :: TVar (S.Set ConnId)
deviceUnreachable = unsafePerformIO $ newTVarIO S.empty
{-# NOINLINE deviceUnreachable #-}

-- | The user removed the device here (forgetDeviceConnection): it is not shown as unreachable any more (E9f3b).
clearUnreachable :: ConnId -> CM ()
clearUnreachable acId = liftIO $ atomically $ modifyTVar' deviceUnreachable $ S.delete acId

-- The connections that this device gives to the main device at one time.
deviceIdleBatch :: Int
deviceIdleBatch = 8

-- | The user used the conversations of these connections on this device: they stay here for the idle time from now.
connsUsed :: [AgentConnId] -> CM ()
connsUsed acIds = do
  idleSecs <- asks $ deviceIdleAfter . config
  when (devicesSupported && idleSecs > 0 && not (null acIds)) $ do
    ck <- clientKey
    dueTs <- liftIO $ idleDueTime idleSecs 0
    liftIO $ atomically $ modifyTVar' deviceIdleDue $ \m -> foldr (\acId -> M.insert (ck, acId) (dueTs, 0)) m acIds

-- The time is not exact (R-IDLE: a fixed time can be measured by who sees the traffic of the devices): between
-- the idle time and one and a half of it. After the agent refused to give the connection: three times soon again
-- (a message of a device that is not acknowledged yet closes the fence for a moment, as in giveChatsToMain), then
-- two times as long with each refusal, up to 32 times the idle time.
idleDueTime :: Int -> Int -> IO UTCTime
idleDueTime idleSecs refused = do
  nowTs <- getCurrentTime
  extra <- randomRIO (0, idleSecs * 500)
  let ms
        | refused <= 0 = idleSecs * 1000 + extra
        | refused <= 3 = 2000 * refused
        | otherwise = (idleSecs * 1000 + extra) * (2 ^ min 5 (refused - 3))
  pure $ addUTCTime (fromIntegral ms / 1000) nowTs

-- | One round for a profile: the conversations that this device has and did not use for the idle time go to the
-- main device of the profile, when it is another device and answers.
giveIdleChats :: Int -> User -> CM ()
giveIdleChats idleSecs user =
  withStore' (`getMainDevice` user) >>= \case
    Just dId | dId > 0 -> do
      devices <- withStore' (`getActiveUserDevices` user)
      forM_ (find (\Device {deviceId} -> deviceId == dId) devices) $ \Device {agentConnId = AgentConnId mainConn} -> do
        ck <- clientKey
        heldConns <- withStore' (`getUserConnsHeld` user)
        nowTs <- liftIO getCurrentTime
        newDue <- liftIO $ idleDueTime idleSecs 0
        -- a connection that this device has without a time (it had it when the app started): its time starts now
        dueConns <- liftIO $ atomically $ stateTVar deviceIdleDue $ \m ->
          let m' = foldr (\acId -> M.insertWith (\_ old -> old) (ck, acId) (newDue, 0)) m heldConns
           in ([(acId, n) | acId <- heldConns, Just (t, n) <- [M.lookup (ck, acId) m'], t <= nowTs], m')
        unless (null dueConns) $ do
          -- a conversation with a file that this device is sending (in the last day) stays until the file is sent
          sending <- S.fromList <$> withStore' (\db -> getConnsSendingFiles db user (addUTCTime (-86400) nowTs))
          let (busy, idle) = partition ((`S.member` sending) . fst) dueConns
              conns = take deviceIdleBatch idle
          later ck busy
          -- not while what was given before is on its way to the main device (its queue is not filled with grants)
          sentAll <- not <$> withAgent (`connectionHasWork` mainConn)
          reachable <- if null conns || not sentAll then pure False else mainReachable dId mainConn
          when reachable $ do
            given <- withAgent $ \a -> releaseConnections a mainConn [cId | (AgentConnId cId, _) <- conns]
            -- the chat learns of it from the events of the agent too: recorded here so that the next round does not repeat
            withStore' $ \db -> forM_ given $ \cId -> setConnHeld db (AgentConnId cId) False
            later ck [c | c@(AgentConnId cId, _) <- conns, cId `notElem` given]
    _ -> pure ()
  where
    -- the agent refused (a message to deliver or to acknowledge, a call, the fence), or a file is being sent
    later ck conns = forM_ conns $ \(acId, n) -> liftIO $ do
      dueTs <- idleDueTime idleSecs (n + 1)
      atomically $ modifyTVar' deviceIdleDue $ M.insert (ck, acId) (dueTs, n + 1)

-- How long after this device sent its numbered message the acknowledgement of the main device counts, and after
-- how long without any message of the main device this device sends such a message again (seconds).
idleAnswerTime, idleAskAgain :: NominalDiffTime
idleAnswerTime = 20
idleAskAgain = 600

-- | The main device of the profile processes what this device sends it now: it acknowledged the numbered message
-- that this device sent it less than idleAnswerTime ago. Without such a message this device sends one (an empty
-- DCMHolds: every version that numbers and acknowledges takes it, and it changes nothing there) and the answer is
-- seen in one of the next rounds. A main device that did not answer is asked again when a message comes from it
-- (it is online again), or after idleAskAgain: its queue is not filled with these messages while it is offline.
-- Not asked, and so not reachable: a main device that does not number and acknowledge (an older version), and one
-- that is a whole window of messages behind.
mainReachable :: Int64 -> ConnId -> CM Bool
mainReachable dId mainConn = do
  nowTs <- liftIO getCurrentTime
  asked <- M.lookup mainConn <$> liftIO (readTVarIO deviceIdleAsked)
  seenTs <- M.lookup mainConn <$> liftIO (readTVarIO deviceSeenTimes)
  (_, ackedN) <- withStore' (`getDeviceSndSeqs` dId)
  toRebuild <- withStore' (`deviceToRebuild` dId)
  case asked of
    -- E9xb (task 255): a main device that this device marked to rebuild reads nothing of what this device sends,
    -- and its numbers look acknowledged (outboxCap): an answer would seem to come (as in giveRoom)
    _ | toRebuild -> pure False
    Just (n, askedTs)
      | diffUTCTime nowTs askedTs <= idleAnswerTime -> pure $ ackedN >= n
      | maybe False (> askedTs) seenTs || diffUTCTime nowTs askedTs > idleAskAgain -> ask
      | otherwise -> pure False
    Nothing -> ask
  where
    ask = do
      window <- windowSetting
      flow <- withStore' $ \db -> getDeviceFlow db (AgentConnId mainConn)
      behind <- withStore' $ \db -> outboxBehind db dId window
      when (maybe False snd flow && not behind) $ do
        sendDeviceChatMsg mainConn (DCMHolds [])
        -- the number of this message, or of one after it: an acknowledgement of that number has this one too
        (n, _) <- withStore' (`getDeviceSndSeqs` dId)
        ts <- liftIO getCurrentTime
        liftIO $ atomically $ modifyTVar' deviceIdleAsked $ M.insert mainConn (n, ts)
      pure False

-- | The user deletes the profile on this device, and other devices have it: before the profile is deleted here,
-- this device gives the conversations that it has to another device of the profile (the main device, or the
-- first one), makes that device the main device if this one was, and waits until the grants are sent to the
-- router of that device. The profile is not deleted when a conversation could not be given or a grant is not
-- sent: the conversation would be lost for the other devices too.
leaveUserDevices :: User -> CM ()
leaveUserDevices user = when devicesSupported $ do
  devices <- withStore' (`getActiveUserDevices` user)
  mainId <- withStore' (`getMainDevice` user)
  case devices of
    [] -> pure ()
    d0@Device {deviceId = firstId} : _ -> do
      -- E9m, A5a: the main device leaves only after it gave its role to another device (see handOverMain: not
      -- while it adds or removes a device, and every device of the profile has to answer, 30 seconds here). A main
      -- device that left without that was lost for the other devices: none of them would add or remove.
      -- A device that is not the main device names no main device: when the main device is not a device that it is
      -- connected to, the conversations go to its first device, and the main device stays.
      mainId' <-
        if isNothing mainId
          then do
            waiting_ <- handOverMain user firstId 300
            forM_ waiting_ $ \waiting -> do
              -- the hand-over is stopped, unless it was completed by now
              handedOver <- withStore' $ \db ->
                getMainDevice db user >>= \case
                  Just _ -> pure True
                  Nothing -> do
                    getPendingChange db user >>= \case
                      Just ("main", _, _) -> clearPendingChange db user
                      _ -> pure ()
                    pure False
              unless handedOver $
                throwCmdError $
                  "this device is the main device of the profile: another device has to be the main device before the profile is deleted here, and device "
                    <> unwords [show i | Device {deviceId = i} <- waiting]
                    <> " did not answer (your devices have to be online, with this version). The profile was not deleted: try again when they are online, or remove the device that is lost first"
            pure $ Just firstId
          else pure mainId
      let Device {deviceId = targetId, agentConnId = AgentConnId targetConn} = fromMaybe d0 $ find (\Device {deviceId} -> Just deviceId == mainId') devices
          deviceConns = [acId | Device {agentConnId = AgentConnId acId} <- devices]
      asks (deviceLeavePause . config) >>= \pause -> when (pause > 0) $ liftIO $ threadDelay (pause * 1000000)
      (gave, left) <- give targetConn (15 :: Int)
      unless (null left) $
        throwCmdError "this device has conversations of the profile that it could not give to your other device: both devices have to be online. The profile was not deleted, try again later"
      handOverPendings user targetConn
      unlessM (waitSent deviceConns (300 :: Int)) $
        throwCmdError "the conversations were given to your other device, but they are not sent to it yet. The profile was not deleted, try again when this device is online"
      -- the other devices learn which device got the conversations before they learn that this device left (see
      -- DeviceGave): a device that gave one of them to this device does not take it by force then
      targetUid <- withStore' (`getDeviceUid` targetId)
      -- what this device gave in all the rounds: also a connection that it got from a device while it was leaving
      -- and gave on (what it had before the rounds is not all of it: E8, F8)
      forM_ targetUid $ \targetUid' -> unless (null gave) $
        forM_ devices $ \Device {deviceId = i, agentConnId = AgentConnId acId} ->
          when (i /= targetId) $ sendDeviceChatMsg acId (DCMGave DeviceGave {gaveTo = targetUid', gaveConns = gave}) `catchAllErrors` \_ -> pure ()
      -- the other devices forget this device; the profile is deleted here also when they do not get it
      forM_ deviceConns $ \acId -> sendDeviceChatMsg acId (DCMIntro DeviceIntro {introStep = "left", introId = 0, introLink = Nothing}) `catchAllErrors` eToView
      void $ waitSent deviceConns (100 :: Int)
  where
    -- what was given in all the rounds, and what could not be given
    give :: ConnId -> Int -> CM ([AgentConnId], [AgentConnId])
    give targetConn tries = do
      connIds <- withStore' (`getUserConnsHeld` user)
      if null connIds
        then pure ([], [])
        else do
          given <- withAgent $ \a -> releaseConnections a targetConn [cId | AgentConnId cId <- connIds]
          withStore' $ \db -> forM_ given $ \cId -> setConnHeld db (AgentConnId cId) False
          let givenNow = map AgentConnId given
          if length given < length connIds
            then
              if tries > 1
                then liftIO (threadDelay 700000) >> (\(g, l) -> (givenNow <> g, l)) <$> give targetConn (tries - 1)
                else (\l -> (givenNow, l)) <$> withStore' (`getUserConnsHeld` user)
            else pure (givenNow, [])
    waitSent deviceConns n = do
      work <- or <$> mapM (\acId -> withAgent (`connectionHasWork` acId) `catchAllErrors` \_ -> pure True) deviceConns
      if not work
        then pure True
        else if n <= 0 then pure False else liftIO (threadDelay 100000) >> waitSent deviceConns (n - 1)

-- | The device records of a profile that is deleted.
forgetUserDevices :: User -> CM ()
forgetUserDevices user = when devicesSupported $ withStore' (`deleteUserDevices` user)

deviceCode :: ConnId -> CM Text
deviceCode acId = deviceEmojiCode . codeAD <$> withAgent (`getConnectionVerifyCodes` acId)

-- The code that the user compares on the two devices: 12 pictures of 64, 72 bits of the hash of the keys of
-- the connection. The devices are paired in the 10 minutes after the invitation: 72 bits are enough against a
-- device that tries keys in that time. A shorter code needs a commitment to the keys before they are shown.
deviceEmojiCode :: B.ByteString -> Text
deviceEmojiCode ad = T.unwords $ map T.concat $ chunks $ map (deviceCodeEmoji !!) $ take 12 $ sextets $ B.unpack $ C.sha256Hash ad
  where
    chunks [] = []
    chunks xs = let (h, t) = splitAt 4 xs in h : chunks t
    sextets (a : b : c : rest) =
      let n = fromEnum a * 65536 + fromEnum b * 256 + fromEnum c
       in (n `div` 262144) : (n `div` 4096 `mod` 64) : (n `div` 64 `mod` 64) : (n `mod` 64) : sextets rest
    sextets _ = []

-- The 64 pictures of the Matrix specification for the verification of devices (SAS, emoji method).
deviceCodeEmoji :: [Text]
deviceCodeEmoji =
  [ "🐶", "🐱", "🦁", "🐎", "🦄", "🐷", "🐘", "🐰", "🐼", "🐓", "🐧", "🐢", "🐟", "🐙", "🦋", "🌷",
    "🌳", "🌵", "🍄", "🌏", "🌙", "☁️", "🔥", "🍌", "🍎", "🍓", "🌽", "🍕", "🎂", "❤️", "😀", "🤖",
    "🎩", "👓", "🔧", "🎅", "👍", "☂️", "⌛", "⏰", "🎁", "💡", "📕", "✏️", "📎", "✂️", "🔒", "🔑",
    "🔨", "☎️", "🏁", "🚂", "🚲", "✈️", "🚀", "🏆", "⚽", "🎸", "🎺", "🔔", "⚓", "🎧", "📁", "📌"
  ]

ownDeviceInfo :: User -> CM ConnInfo
ownDeviceInfo user = do
  name <- chatReadVar localDeviceName
  deviceUid <- ownDeviceUid user
  pure $ LB.toStrict $ J.encode DeviceInfo {name, uid = Just deviceUid, copyNumbered = Just True}

ownDeviceUid :: User -> CM Text
ownDeviceUid user = do
  g <- asks random
  newUid <- liftIO $ atomically $ safeDecodeUtf8 . B64.encode <$> C.randomBytes 16 g
  withStore' $ \db -> getOwnDeviceUid db user newUid

-- The devices that were connected before the devices had uids: this device sends its uid to them.
sendOwnUid :: User -> ConnId -> CM ()
sendOwnUid user acId = do
  deviceUid <- ownDeviceUid user
  sendDeviceChatMsg acId (DCMIntro DeviceIntro {introStep = "uid", introId = 0, introLink = Just deviceUid}) `catchAllErrors` \_ -> pure ()

-- The user removed the device on this device: the other devices of the profile remove it too.
-- This device is the main device of the profile (see checkMembershipChange): it keeps the uid for the list that a
-- new device gets (see DeviceList), and the device has a uid (the removal is refused otherwise).
-- Not at once: when the notice of the agent to the removed device aged (E9m, A2; see commitRemovalLater).
-- introId: the number of the removed device here, as in the "ask" for it (a device deletes the invitation that it
-- made for it and that was not used; a device with an earlier version does not read it).
tellDeviceRemoved :: User -> Int64 -> Maybe Text -> CM ()
tellDeviceRemoved user removedId = mapM_ $ \removedUid -> do
  withStore' $ \db -> addRemovedUid db user removedUid
  devices <- withStore' (`getActiveUserDevices` user)
  forM_ devices $ \Device {deviceId = dId, agentConnId = AgentConnId acId} ->
    sendNotice user dId acId "removed" Nothing (Just $ DCMIntro DeviceIntro {introStep = "removed", introId = removedId, introLink = Just removedUid}) `catchAllErrors` \_ -> pure ()

-- The device takes part in the leases when the user confirmed the code on both devices.
-- The command and the message of the other device can come at the same time: each records its confirmation and
-- then reads the device again here, so the later of the two sees both.
activateDevice :: User -> Int64 -> CM Device
activateDevice user dId = do
  -- read and changed in one transaction: only one of the two threads makes the device active (both did, at times:
  -- the profile was copied twice)
  (device, activated, introduced) <- withStore $ \db -> do
    device@Device {deviceStatus = status, localVerified, peerVerified, initiator} <- getDevice db user dId
    introduced <- liftIO $ getDeviceIntroduced db dId
    if status == DSConnected && localVerified && peerVerified
      then liftIO $ do
        device' <- updateDeviceStatus db device DSActive
        -- the device that has the profile is its main device until the user chooses another
        unless (initiator || introduced) $ setMainDevice db user (Just dId)
        -- and this device, which was added, does not take part until the devices of the profile know it (E9m, A4)
        unless (initiator || introduced) $ startJoinGate db user
        pure (device', True, introduced)
      else pure (device, False, introduced)
  when activated $ do
    let Device {agentConnId = AgentConnId acId, initiator} = device
    withAgent (`setDeviceConnection` acId)
    -- a device of the profile again (its agent accepts grants again); a device that was added, when it takes part
    -- (see checkJoinGate)
    withStore' $ \db -> setProfileRemoved db user False
    joining <- joinGateClosed user
    withAgent $ \a -> setLeaseUserLeft a (aUserId user) joining
    toView $ CEvtDeviceActive user device
    -- before the copy of the profile: the copy is numbered when the device answers in time, and is not when not
    ackDevice dId acId False `catchAllErrors` \_ -> pure ()
    sendDeviceCaps acId `catchAllErrors` \_ -> pure ()
    -- both devices of a connection that another device made have the profile already
    when (initiator && not introduced) $ do
      -- until the device says that it takes part ("joined"), see setProfileMainDevice
      withStore' $ \db -> setJoinPending db dId True
      withCopyBundle user device (sendProfileCopy user False device) `catchAllErrors` eToView
      introduceDevice user device `catchAllErrors` eToView
      -- with no other device to ask the add is complete
      addIntroduced user dId `catchAllErrors` eToView
    -- on a device that was added: it is connected to one more device of the list of the main device
    when introduced $ checkJoinGate user `catchAllErrors` eToView
  pure device

-- | The new device gets a connection to each other device of the profile: this device asks each of them for an
-- invitation and passes it to the new device. Until then the new device and the other device do not know each other.
introduceDevice :: User -> Device -> CM ()
introduceDevice user Device {deviceId = newId, agentConnId = AgentConnId newConn} = do
  others <- filter (\Device {deviceId} -> deviceId /= newId) <$> withStore' (`getActiveUserDevices` user)
  -- the add is complete when the "ask" aged for each of them (see addIntroduced, askAgedLater): recorded for all
  -- before any of them is asked
  withStore' $ \db -> forM_ others $ \Device {deviceId = otherId} -> setIntroPending db otherId (Just newId)
  -- without a number (see sendNotice); an "ask" that could not be given to the agent is given again
  let sendAsks = forM_ others $ \Device {deviceId = otherId, agentConnId = AgentConnId acId} ->
        sendNotice user otherId acId "ask" (Just newId) (Just $ DCMIntro DeviceIntro {introStep = "ask", introId = newId, introLink = Nothing}) `catchAllErrors` eToView
  -- E8, F16 (guard 2): only with the fence of this device open; when it is closed, in a thread when it is open (the
  -- add is not complete before the "ask" aged)
  unless (null others) $
    ifM (membershipFenceOpen user (Just newConn)) sendAsks $
      void . forkIO $ whenM (waitMembershipFence user) sendAsks `catchAllErrors` eToView
  askAgedLater user newId

-- | See DeviceIntro. The device that the message came from is confirmed by the user.
receiveDeviceIntro :: User -> Device -> DeviceIntro -> CM ()
receiveDeviceIntro user Device {deviceId = fromId, agentConnId = AgentConnId fromConnId} DeviceIntro {introStep, introId, introLink} = case (introStep, introLink) of
  -- One invitation for a new device: the main device can send its "ask" twice (it does not know whether the first
  -- reached this device, see retryNotices), and the second is dropped (E9m, F6).
  -- Not for a device that the main device said it removed (device_intro_removed): this "ask" is processed after the
  -- "removed" then (it failed before and is tried again, see askLater, or it was sent twice), and its invitation
  -- would stay for a device that never uses it (E8, F8). It is dropped, and so acknowledged.
  -- E9m (E8, F19): an "ask" with the uid of the new device (the main device sends it again for a device that lost its
  -- first "ask", see "ask?") is dropped when this device has a device with that uid, or has it as removed.
  ("ask", _) -> fromMain $ unlessM (withStore' $ \db -> or <$> sequence [isIntroRemoved db user fromId introId, isJust <$> getIntroDevice db user fromId introId, maybe (pure False) (fmap isJust . getDeviceByUid db user) introLink, maybe (pure False) (isRemovedUid db user) introLink]) $ do
    ck <- clientKey
    failNow <- liftIO $ atomically $ stateTVar deviceAskFails $ \m -> case M.lookup ck m of
      Just k | k > 0 -> (True, M.insert ck (k - 1) m)
      _ -> (False, m)
    when failNow $ throwCmdError "the invitation for the new device could not be made (set by a test)"
    subMode <- chatReadVar subscriptionMode
    (acId, CCLink cReq _) <- withAgent $ \a -> createConnection a NRMBackground (aUserId user) True False SCMInvitation Nothing Nothing IKPQOn True subMode
    withAgent (`prepareDeviceConnection` acId)
    -- the "removed" can be processed while the invitation is made (the router answers late): checked again where
    -- the invitation is recorded, and the connection that was made for it is deleted
    made <- withStore' $ \db ->
      ifM
        (isIntroRemoved db user fromId introId)
        (pure False)
        $ do
          invited@Device {deviceId = invitedId} <- createDevice db user (AgentConnId acId) DSInvited
          setDeviceIntroduced db invited
          setDeviceIntro db invitedId fromId introId
          pure True
    if not made then deleteAgentConnectionAsync' acId True else sendDeviceChatMsg fromConnId $ DCMIntro DeviceIntro {introStep = "link", introId, introLink = Just $ safeDecodeUtf8 $ strEncode cReq}
  ("link", Just _) -> atMain $ do
    -- the new device can be removed by now
    withStore' (\db -> runExceptT $ getDevice db user introId) >>= \case
      Right Device {agentConnId = AgentConnId acId, deviceStatus = DSActive} ->
        sendDeviceChatMsg acId $ DCMIntro DeviceIntro {introStep = "join", introId, introLink}
      _ -> pure ()
  ("join", Just link) -> fromMain $ case strDecode (encodeUtf8 link) of
    Left e -> throwCmdError $ "bad invitation of another device: " <> e
    Right (cReq :: ConnReqInvitation) -> do
      subMode <- chatReadVar subscriptionMode
      (acId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOn
      withAgent (`prepareDeviceConnection` acId)
      withStore' $ \db -> createDevice db user (AgentConnId acId) DSJoined >>= setDeviceIntroduced db
      info <- ownDeviceInfo user
      void $ withAgent $ \a -> joinConnection a NRMBackground (aUserId user) acId True cReq info PQSupportOn subMode
  ("uid", Just deviceUid) -> do
    withStore' $ \db -> setDeviceUid db fromId deviceUid
    -- it can be a device of the list that this device waits for (see listReceived)
    checkListWait user
  -- E9m (E8, F19): on the main device, a device that lost a message of this device and has no device with the uid of
  -- its list: it gets the "ask" for that device again, with the uid (a device that has it drops it). There is no add:
  -- the device is a device of the profile already. With the fence of this device open, as the "ask" of an add (E8,
  -- F16). A device with an earlier version does not send this, and a main device with an earlier version ignores it.
  ("ask?", Just deviceUid) -> atMain $
    withStore' (\db -> getDeviceByUid db user deviceUid) >>= mapM_ (\Device {deviceId = otherId, deviceStatus = st} ->
      -- E8, F21 Q3: only for a device that this device has after the asking device (it was added later, and the
      -- asking device got an "ask" for it). For an earlier device, the asking device is the one that the "ask" went
      -- to that device for (its "ask" aged when the asking device was added): an "ask" the other way would make a
      -- second connection between them. Liveness only: the asking device waits until it is connected, or one of
      -- them is removed.
      when (st == DSActive && otherId > fromId) $ do
        let reask = sendNotice user fromId fromConnId "reask" (Just otherId) (Just $ DCMIntro DeviceIntro {introStep = "ask", introId = otherId, introLink = Just deviceUid})
        ifM (membershipFenceOpen user (Just fromConnId)) reask $
          void . forkIO $ whenM (waitMembershipFence user) reask `catchAllErrors` \_ -> pure ())
  -- the main device does not have the uid of this device (see checkMembershipChange)
  ("uid?", _) -> sendOwnUid user fromConnId
  -- E9m, A4 (F1 (i)): on a device that was added, from its main device: the "ask" for this device to the device with
  -- the uid aged, this device does not wait for that device any more (see checkJoinGate)
  ("aged", Just deviceUid) -> fromMain $ do
    withStore' $ \db -> ageJoinUid db user deviceUid
    checkJoinGate user
  -- the device that this device added takes part in the profile (see joinGateOpened): its add is complete. Only the
  -- device that added it keeps that it waits for this.
  ("joined", _) -> withStore' $ \db -> do
    setJoinPending db fromId False
    getPendingChange db user >>= \case
      Just ("add", pendingId, _) | pendingId == fromId -> clearPendingChange db user
      _ -> pure ()
  -- the user removed a device on the sending device: it is removed here too, without asking it for anything
  -- A device that took part in the leases keeps its connection until it says that it left (DSRemoved): a notice of a
  -- takeover that it sent before is read first (E8, the check of e9a30: the queue deleted unread lost it).
  -- The uid is kept (see DeviceList): this device connects to no device with it, and has the list when it becomes
  -- the main device.
  ("removed", Just deviceUid) -> fromMain $ do
    withStore' $ \db -> addRemovedUid db user deviceUid
    withStore' (\db -> getDeviceByUid db user deviceUid) >>= mapM_ (\d@Device {deviceId = i, agentConnId = AgentConnId acId, deviceStatus = st} -> do
      -- E8, F16 (round 4): what this device kept of the removed device is dropped (see holdIntro)
      discardHeld acId
      when (st `notElem` [DSForgotten, DSRemoved]) $ do
        withAgent (`sendDeviceRemoved` acId) `catchAllErrors` \_ -> pure ()
        goneDevicePendings user i False
        if st == DSActive || st == DSRemoving
          then do
            withAgent (`forgetDeviceConnection` acId)
            clearUnreachable acId
            void $ withStore' $ \db -> updateDeviceStatus db d DSRemoved
            endDeviceBundles user i
          else do
            deleteAgentConnectionAsync' acId True
            deleteDeviceRecord user d
        toView $ CEvtDeviceChatsChanged user)
    -- The invitation that this device made for the removed device (introId: its number on the main device) and that
    -- was not used: it is deleted. The removed device cannot use it later, and the agent of this device does not
    -- wait for it with a forced takeover (E9m, F6). An invitation that was used has the uid: see above.
    when (introId /= 0) $ do
      -- kept: an "ask" for this device that is processed after this makes no invitation (see "ask")
      withStore' $ \db -> addIntroRemoved db user fromId introId
      withStore' (\db -> getIntroDevice db user fromId introId >>= fmap join . mapM (\i -> either (const Nothing) Just <$> runExceptT (getDevice db user i))) >>= \case
        Just invited@Device {agentConnId = AgentConnId invConnId, deviceStatus = DSInvited} -> do
          deleteAgentConnectionAsync' invConnId True
          deleteDeviceRecord user invited
        _ -> pure ()
    -- a device that was added does not wait for a device that was removed (see checkJoinGate)
    checkJoinGate user
  -- E9m, A5a: the main device gives its role to the device with the uid (see handOverMain, rule 2). It comes in
  -- the stream of the "ask" and "removed" of the main device, after them: this device has read them. It answers
  -- with the number of the hand-over, in the numbered messages: after an invitation that it sent for an "ask"
  -- ("link"). "handoverNo" when it is not connected to that device: a main device that cannot tell this device of
  -- an add or a removal would be the main device.
  -- Not a device that was added and does not take part yet: the main device does not hand over before "joined".
  ("handover", Just newUid) -> fromMain $ unlessM (joinGateClosed user) $ do
    ownUid <- ownDeviceUid user
    knowsNew <-
      if newUid == ownUid
        then pure True
        else maybe False (\Device {deviceStatus = st} -> st == DSActive) <$> withStore' (\db -> getDeviceByUid db user newUid)
    sendDeviceChatMsg fromConnId $ DCMIntro DeviceIntro {introStep = if knowsNew then "handoverOk" else "handoverNo", introId, introLink = Nothing}
  -- on the main device: the device answered the hand-over that is not complete (one with another number was stopped)
  ("handoverOk", _) -> atMain $ withStore' $ \db -> whenM (handoverCurrent db) $ setHandoverAck db fromId introId
  ("handoverNo", _) -> atMain $ do
    stopped <- withStore' $ \db -> ifM (handoverCurrent db) (clearPendingChange db user $> True) (pure False)
    when stopped $
      eToView $ ChatError $ CECommandError $ "the main device was not changed: device " <> show fromId <> " is not connected to the device that was to be the main device"
  _ -> pure ()
  where
    handoverCurrent :: DB.Connection -> IO Bool
    handoverCurrent db = do
      pending <- getPendingChange db user
      h <- getHandoverSeq db user
      pure $ case pending of
        Just ("main", _, _) -> h == introId
        _ -> False
    -- Only the main device of the profile adds and removes its devices (see checkMembershipChange): a step of an add
    -- or of a removal from a device that this device does not have as the main device is dropped. Such a device has
    -- an earlier version, or it was the main device before and does not know of the change yet, or it was removed
    -- and does not know it yet (it is still a device of the profile here when the main device did not tell yet).
    fromMain :: CM () -> CM ()
    fromMain a = do
      mainId <- withStore' (`getMainDevice` user)
      if mainId == Just fromId
        then a
        else logWarn $ "device: \"" <> introStep <> "\" of device " <> T.pack (show fromId) <> " is dropped, it is not the main device of the profile"
    -- the invitations of the devices for a new device come to the main device, which asked for them
    atMain :: CM () -> CM ()
    atMain a = do
      mainId <- withStore' (`getMainDevice` user)
      if isNothing mainId
        then a
        else logWarn $ "device: \"" <> introStep <> "\" of device " <> T.pack (show fromId) <> " is dropped, this device is not the main device of the profile"

-- The copy of the profile for the device that the user confirmed: the profile and the contacts with a ready
-- connection. Not copied yet: addresses, settings.
-- The copy of a rebuild (True, see DeviceReset) has the contacts and the groups that the user deleted too
-- (DCMTombstones), before the list of the devices: the device deletes them.
sendProfileCopy :: User -> Bool -> Device -> CM ()
sendProfileCopy user@User {profile = userProfile} rebuild device@Device {agentConnId = AgentConnId acId} = do
  cxt <- asks storeCxt
  contacts <- withStore' $ \db -> getUserContacts db cxt user
  send $ DCMProfile $ fromLocalProfile userProfile
  cts <- forM contacts $ \ct -> (,) ct <$> (deviceContactOf user ct `catchAllErrors` \_ -> pure Nothing)
  sent <- forM [(ct, c) | (ct, Just c) <- cts] $ \(ct, c) ->
    (send (DCMContact c) >> sendContactHistory user acId cxt ct c $> True) `catchAllErrors` \e -> eToView e $> False
  let n = length $ filter id sent
  -- the last private notes (text)
  (`catchAllErrors` eToView) $ do
    -- a profile can be without the notes
    notes <- withStore $ \db ->
      liftIO (runExceptT $ getUserNoteFolderId db user) >>= \case
        Right nfId -> (\(Chat {chatItems = notes}, _) -> notes) <$> getLocalChat db user nfId Nothing (CPLast copiedHistoryItems) Nothing
        Left _ -> pure []
    forM_ notes $ \case
      CChatItem SMDSnd ChatItem {meta = CIMeta {itemTs}, content = CISndMsgContent mc, file = Nothing} -> send $ DCMNote DeviceNote {noteContent = mc, noteTime = itemTs}
      _ -> pure ()
  -- the groups: the records only (the other device shows them and cannot send to them)
  groups <- withStore' $ \db -> exportDeviceGroups db user Nothing
  forM_ groups $ \(g, ms) ->
    (send (DCMGroup g) >> mapM_ (send . DCMGroupMember) ms) `catchAllErrors` eToView
  -- the lists of chats, after the contacts and the groups that are in them
  (`catchAllErrors` eToView) $ withStore' (\db -> exportDeviceTags db user) >>= \tags -> unless (null tags) $ send $ DCMTags tags
  when rebuild $ (`catchAllErrors` eToView) $ profileTombstones user >>= mapM_ (send . DCMTombstones)
  -- The devices of the profile as this device, its main device, has them (E9m, A3; see DeviceList): the new device
  -- keeps the removed uids and connects to no device with such a uid. A device with an earlier version ignores it.
  -- E8, F16 (guard 2): the list only with the fence of this device open, tried for some seconds. Without it the copy
  -- does not end: the new device does not take part, and the user removes it and adds it again.
  let fenceFor :: Int -> CM Bool
      fenceFor tries = ifM (membershipFenceOpen user (Just acId)) (pure True) $ if tries <= 1 then pure False else liftIO (threadDelay 2000000) >> fenceFor (tries - 1)
  unlessM (fenceFor 3) $ throwCmdError fenceClosedError
  (`catchAllErrors` eToView) $ do
    let Device {deviceId = newId} = device
    (activeUids, removedUids) <- withStore' $ \db -> do
      others <- filter (\Device {deviceId = i} -> i /= newId) <$> getActiveUserDevices db user
      uids <- mapM (\Device {deviceId = i} -> getDeviceUid db i) others
      rs <- getRemovedUids db user
      pure ([u | Just u <- uids], rs)
    send $ DCMDeviceList DeviceList {activeUids, removedUids}
  send $ DCMCopyEnd n
  toView $ CEvtDeviceProfileCopied user device n True
  where
    send = sendDeviceChatMsg acId

-- | The last messages of the conversation with the contact for the device (text; see mirrorItems for what is not
-- given), as in the copy of the profile.
sendContactHistory :: User -> ConnId -> StoreCxt -> Contact -> DeviceContact -> CM ()
sendContactHistory user acId cxt Contact {contactId} DeviceContact {contactConnId = itemConnId} = do
  (Chat {chatItems = cis}, _) <- withStore $ \db -> getDirectChat db cxt user contactId Nothing (CPLast copiedHistoryItems) Nothing
  -- what is known of the file of each message, as a page of the history gives it (itemHistoryMore): without it the
  -- device knew of no file of the last messages, only of the older ones that came by pages, and nothing later
  -- gives it (the pages are of the messages before these) (E9h5, the test of the media of the history)
  itemFiles <- withStore' $ \db -> mapM (\(CChatItem _ ChatItem {meta = CIMeta {itemId}}) -> getHistoryFile db user itemId) cis
  forM_ (zip cis itemFiles) $ \case
    (CChatItem SMDSnd ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, createdAt = sortTs}, content = CISndMsgContent mc, quotedItem}, itemFile) ->
      send $ DCMItem DeviceItem {itemConnId, itemSent = True, itemMsgId = itemSharedMsgId, itemContent = mc, itemTime = itemTs, itemQuote = directQuote <$> quotedItem, itemTtl = timedTtl itemTimed, itemDeleteAt = timedDeleteAt itemTimed, itemSortTs = Just sortTs, itemFile}
    (CChatItem SMDRcv ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemTimed, createdAt = sortTs}, content = CIRcvMsgContent mc, quotedItem}, itemFile) ->
      send $ DCMItem DeviceItem {itemConnId, itemSent = False, itemMsgId = itemSharedMsgId, itemContent = mc, itemTime = itemTs, itemQuote = directQuote <$> quotedItem, itemTtl = timedTtl itemTimed, itemDeleteAt = timedDeleteAt itemTimed, itemSortTs = Just sortTs, itemFile}
    _ -> pure ()
  -- after the messages, as on a device that has the profile: the receipts of the contact (for the messages above
  -- only: a change of a message that the device does not get waits there for ever) and what the user read
  -- (without them the new device showed the sent messages without receipts and the read ones as unread)
  changeTime <- liftIO getCurrentTime
  forM_ cis $ \case
    CChatItem SMDSnd ChatItem {meta = CIMeta {itemSharedMsgId = Just changeMsgId, itemStatus = CISSndRcvd st _}, content = CISndMsgContent _} ->
      send $ DCMChange DeviceItemChange {changeConnId = itemConnId, changeMsgId, changeSent = True, changeContent = Nothing, changeDelete = Nothing, changeReaction = Nothing, changeReactionAdd = False, changeRcvd = Just (st == MROk), changeTime}
    _ -> pure ()
  withStore' (\db -> getReadTime db user (Left contactId)) >>= mapM_ (\(readTime, msgIds) -> send $ DCMRead DeviceRead {readConnId = Just itemConnId, readGroup = Nothing, readTime, readMsgIds = Just msgIds})
  where
    send = sendDeviceChatMsg acId

-- The number of the last messages of each conversation that are copied to a new device.
copiedHistoryItems :: Int
copiedHistoryItems = 30

-- | Processes the event of the agent for the connection to another device of the user.
processDeviceMessage :: User -> Device -> AEvent 'AEConn -> CM ()
processDeviceMessage = processDeviceEvent True

-- False: a message of a bundle (see deviceBundleRcvEvent). It has a number, and there is no message of the agent
-- to acknowledge; the device is acknowledged once, after the last message of the bundle.
processDeviceEvent :: Bool -> User -> Device -> AEvent 'AEConn -> CM ()
processDeviceEvent fromAgent user device@Device {deviceId = dId, agentConnId = AgentConnId acId, createdAt = invitedAt} = \case
  -- the device that made the invitation gets the information of the device that used it, and accepts it.
  -- The invitation is for the device that the user holds now: after 10 minutes it is not accepted.
  CONF confId _pqSupport _srvs connInfo -> do
    now <- liftIO getCurrentTime
    if diffUTCTime now invitedAt > 600
      then eToView $ ChatError $ CECommandError "the link for another device was used more than 10 minutes after it was created: it is not accepted, create a new link"
      else unlessM (dropRemovedDevice connInfo) $ do
        saveDeviceInfo connInfo
        info <- ownDeviceInfo user
        withAgent $ \a -> allowConnectionAsync a "" acId confId info
  INFO _pqSupport connInfo -> unlessM (dropRemovedDevice connInfo) $ saveDeviceInfo connInfo
  CON _pqEnc -> do
    device' <- withStore' $ \db -> updateDeviceStatus db device DSConnected
    -- a device that another device of the profile made known is confirmed: no code is shown for it
    ifM (withStore' (`getDeviceIntroduced` dId)) (void $ activateDevice user dId) $ do
      code <- deviceCode acId
      toView $ CEvtDeviceConnected user device' code
  -- The device was removed from the profile on the sending device. The agent stopped holding all conversations of the
  -- profile when it read the removal, before it acknowledged it, and gave none (E8, #199 comments 510, 513: a removed
  -- device that went on holding, giving or sending while it left, or whose client was slow to process the removal,
  -- could write after the other device took the conversations). The device that removes it takes them by force.
  -- The agent stopped holding also when the removing device is being removed itself (it forgot this device while
  -- another device removed it): this device leaves then too, and tells the devices what it abandoned, otherwise
  -- nobody holds these conversations (the forget-while-removed test, check 52).
  DEV_REMOVED abandoned -> whenMember $ leaveProfile (map AgentConnId abandoned)
  MSG MsgMeta {recipient = (msgId, _)} _msgFlags msgBody -> do
    -- an "ask" that failed: the message is not acknowledged yet (see askLater)
    askHeld <- liftIO $ newTVarIO False
    -- E8, F16 (round 4): an "ask" or a "removed" of a device that is not the main device here is kept, not
    -- acknowledged (see holdIntro)
    let heldIntro i = do
          kept <- holdIntro user device i (if fromAgent then Just msgId else Nothing)
          when kept $ liftIO $ atomically $ writeTVar askHeld True
          pure kept
    withStore' (`setDeviceSeen` dId) `catchAllErrors` \_ -> pure ()
    liftIO $ getCurrentTime >>= \ts -> atomically $ modifyTVar' deviceSeenTimes $ M.insert acId ts
    -- A numbered message is accepted when its number is the next one. A message that this device has is dropped;
    -- after a gap (the router did not keep the messages before it) this device asks for the messages again.
    (seq_, accepted) <- case deviceMsgSeq msgBody of
      Nothing -> pure (Nothing, Right msgBody)
      Just (n, body) -> do
        rcvd <- withStore' (`getDeviceRcvSeq` dId)
        if n == rcvd + 1
          then pure (Just n, Right body)
          else when fromAgent (ackDeviceLater dId acId (n > rcvd + 1)) $> (Nothing, Left "not the next message")
    -- the message is acknowledged also when it fails: the agent does not send to contacts while a device message waits
    (`catchAllErrors` eToView) $ watchDeviceMsg user dId fromAgent seq_ (accepted >>= decodeDeviceMsg) $ case accepted >>= decodeDeviceMsg of
      -- the other device took the conversations before this message: this device keeps the records of the profile
      -- from a device before e9a40 (the agent processes LMRemoved now, see DEV_REMOVED)
      Right DCMRemoved -> whenActive $ do
        conns <- withStore' (`getUserLeasedConns` user)
        abandoned <- map AgentConnId <$> withAgent (\a -> abandonConnections a (aUserId user) [cId | AgentConnId cId <- conns]) `catchAllErrors` \e -> eToView e $> []
        when fromAgent $ withAgent $ \a -> ackMessageAsync a "" acId msgId Nothing
        leaveProfile abandoned
      -- the sending device was removed from the profile on another device
      Right (DCMIntro DeviceIntro {introStep = "left"}) -> whenMember $ do
        when fromAgent $ withAgent $ \a -> ackMessageAsync a "" acId msgId Nothing
        -- what this device kept of it (see holdIntro)
        discardHeld acId
        -- What this device gave to it and that it did not give on: a grant that came after it left was refused, and
        -- one that came before is in its list of what it abandoned. This device takes it by force (E8, #199 comment
        -- 511; a second takeover of a connection that is taken already does nothing).
        granted <- map AgentConnId <$> withAgent (`getConnsGrantedTo` acId) `catchAllErrors` \e -> eToView e $> []
        stillThere <- withStore' $ \db -> filterConnsHeldBy db dId granted
        -- A device with this version said before which device got what it gave on (DeviceGave): that is not in
        -- stillThere. For a device with an earlier version this device learns it from the device that got it, on
        -- another connection, at about the same time: it reads who has the connections again after two seconds (a
        -- patch of the timing only: when "left" came first this device took by force what the other device had
        -- just got, the removal test with 5 devices in candidate c5).
        unless (null stillThere) $ void . forkIO $ (`catchAllErrors` eToView) $ do
          liftIO $ threadDelay 2000000
          stillThere' <- withStore' $ \db -> filterConnsHeldBy db dId stillThere
          unless (null stillThere') $ takeForgotten user stillThere'
        deleteAgentConnectionAsync acId
        -- the device that removed it sends what waited there (it got the messages with pendingTake before this)
        Device {deviceStatus = st} <- withStore $ \db -> getDevice db user dId
        goneDevicePendings user dId (st == DSRemoving)
        deleteDeviceRecord user device
        toView $ CEvtDeviceChatsChanged user
      -- the device leaves (it was removed): it does not hold these any more, and this device takes them
      Right (DCMAbandoned acIds) -> whenMember $ do
        withStore' $ \db -> setConnsHolder db dId acIds
        void . forkIO $ takeForgotten user acIds `catchAllErrors` eToView
      -- The sending device leaves and gave these connections to the device with the uid (see DeviceGave): this
      -- device has them as on that device (those that it had as on the sending device), so it does not take them
      -- when "left" comes, and waits for that device to say that it has them (gaveLater).
      Right (DCMGave DeviceGave {gaveTo, gaveConns}) -> whenMember $
        withStore' (\db -> getDeviceByUid db user gaveTo) >>= mapM_ (\Device {deviceId = toId} -> do
          theirs <- withStore' $ \db -> do
            onLeaver <- filterConnsHeldBy db dId gaveConns
            setConnsHolder db toId onLeaver
            pure onLeaver
          gaveLater user toId theirs)
      Right (DCMHolds acIds) -> whenActive $ do
        withStore' $ \db -> deleteGaveWaiting db acIds >> setConnsHolder db dId acIds
        toView $ CEvtDeviceHolds user
        requestWaiting user
      -- E9x, the rebuild (see DeviceReset): a device that is marked is back, and gets the reset; until its answer its
      -- acknowledgements are of the numbers before the reset, and are not taken. After it, only an acknowledgement
      -- of the epoch of the numbers is taken (an acknowledgement that a thread read before the reset and sent after
      -- the answer would delete the messages with the new numbers up to the old number).
      Right (DCMAck n resend ackEpoch) -> whenActive $ do
        (marked, _, sndEpoch) <- withStore' (`getDeviceReset` dId)
        if marked
          then unlessM resetHeldForTest $ sendDeviceReset device
          else when (ackEpoch == sndEpoch) $ do
            window <- windowSetting
            (known, behind) <- withStore' $ \db -> do
              known <- maybe False snd <$> getDeviceFlow db (AgentConnId acId)
              behind <- outboxBehind db dId window
              setDeviceFlow db dId
              outboxAcked db dId n
              when resend $ outboxUnhand db dId
              pure (known, behind)
            endAckedSndBundles user dId n `catchAllErrors` eToView
            -- the device learns that this device numbers and acknowledges too
            unless known $ ackDevice dId acId False
            -- not in the thread that processes the messages of the agent: a thread that gives messages has the lock
            -- for long, and a message of a device that is not acknowledged closes the fence of the agent.
            -- The device is here: when much waits for it, it gets a bundle (see startDeviceBundle).
            void . forkIO $ withOutboxLock acId ((startDeviceBundle user dId acId `catchAllErrors` \_ -> pure ()) >> giveOutbox dId acId) `catchAllErrors` \_ -> pure ()
            -- the device was behind: it did not get what this device has now (see sendDeviceChatMsg)
            when behind $ void . forkIO $ tellAllHolds user `catchAllErrors` \_ -> pure ()
            requestWaiting user
            toView $ CEvtDeviceHolds user
      Right DCMVerified -> do
        void $ withStore' $ \db -> setDevicePeerVerified db device True
        void $ activateDevice user dId
      Right (DCMProfile p) -> whenCopyAllowed $ void $ withStore $ \db -> updateUserProfile db user p
      -- a contact comes in the copy of the profile, and later from the device where the user added it
      Right (DCMContact c) -> whenActive $ do
        cxt <- asks storeCxt
        ct_ <- withStore $ \db -> createDeviceContact db cxt user c
        forM_ ct_ $ \ct -> toView $ CEvtDeviceContact user ct
      Right (DCMGroup g) -> whenActive $ do
        cxt <- asks storeCxt
        let DeviceGroup {groupKey} = g
        before_ <- withStore $ \db -> liftIO (localGroupId db user groupKey) >>= mapM (getGroupInfo db cxt user)
        gId_ <- withStore' $ \db -> importDeviceGroup db user g
        forM_ gId_ $ \gId -> do
          gInfo <- withStore $ \db -> getGroupInfo db cxt user gId
          -- the event that the apps have: it adds the group to the list of chats
          toView $ CEvtGroupUpdated user gInfo gInfo Nothing Nothing
        -- the group that this device has: the apps show its changes
        forM_ before_ $ \before@GroupInfo {groupId = gId, groupProfile = p, membership = GroupMember {memberRole = role, memberStatus = status}} -> do
          after@GroupInfo {groupProfile = p', membership = GroupMember {memberRole = role', memberStatus = status'}} <- withStore $ \db -> getGroupInfo db cxt user gId
          when (p /= p' || role /= role' || status /= status') $ toView $ CEvtGroupUpdated user before after Nothing Nothing
      Right (DCMGroupMember m) -> whenActive $ void $ withStore' $ \db -> importDeviceGroupMember db user m
      Right (DCMItem i) -> whenActive $ do
        -- in the copy of a rebuild: the gap of the conversation is before its oldest message in the copy (see askNextGap)
        noteCopiedItem user dId i `catchAllErrors` \_ -> pure ()
        -- §4d: an item without a shared message id cannot be found, and this device had the conversation before the
        -- rebuild: the item of a rebuild is not added again
        let DeviceItem {itemMsgId = copiedMsgId} = i
        copying <- withStore' (`getDeviceRcvCopy` dId)
        unless (copying && isNothing copiedMsgId) $ receiveDeviceItem user i
      Right (DCMPending p) -> whenMember $ receivePending user device p
      Right (DCMPendingDone u) -> whenActive $ receivePendingDone user u
      Right (DCMBundle b) -> whenActive $ receiveDeviceBundle user device b
      Right (DCMBundleRcv bundleTo ok) -> whenActive $
        if ok
          then do
            wait <- bundleSetting deviceBundleWait 300
            holdUntil <- addUTCTime (fromIntegral wait) <$> liftIO getCurrentTime
            withStore' $ \db -> setSndBundleHold db dId bundleTo holdUntil
            -- when the device does not acknowledge the bundle in this time, its messages are given as messages
            void . forkIO $ (liftIO (threadDelay $ (wait + 1) * 1000000) >> withOutboxLock acId (giveOutbox dId acId)) `catchAllErrors` \_ -> pure ()
          else do
            -- The device could not get the file (it is not on the file servers, or it is damaged): the file is
            -- deleted there, and the messages are given as messages. The row of the bundle stays, so that no
            -- other bundle is made for these messages.
            fileId_ <- withStore' $ \db -> getSentSndBundle db dId bundleTo
            forM_ fileId_ $ \fileId -> endSndBundle user fileId False `catchAllErrors` eToView
            giveLater
      Right (DCMGroupItem i) -> whenActive $ receiveDeviceGroupItem user i
      Right (DCMNote n) -> whenActive $ receiveDeviceNote user n
      -- the answer to a request of this device for the file of a message (H3)
      Right (DCMFile f@DeviceFile {fileReqId = Just reqId}) -> whenActive $ receiveDeviceFileAnswer user device reqId f
      Right (DCMFile f) -> whenActive $ receiveDeviceFile user f
      Right (DCMRead r) -> whenActive $ receiveDeviceRead user r
      Right (DCMAction a) -> whenActive $ receiveDeviceAction user a
      Right (DCMGroupEvent e) -> whenActive $ receiveDeviceGroupEvent user e
      -- also of a device that this device removed and that did not leave yet: it names no main device, see there
      Right (DCMMain m ver_) -> whenMember $ receiveMainDevice user device m ver_
      Right (DCMGroupChange c) -> whenActive $ receiveDeviceGroupChange user c
      Right (DCMTags ts) -> whenActive $ do
        tags <- withStore' $ \db -> importDeviceTags db user ts >> getUserChatTags db user
        toView $ CEvtDeviceTags user tags
      Right (DCMChange ch) -> whenActive $ receiveDeviceChange user ch
      -- E9m (E8, F7, gap B): the invitation for a new device could not be made (it needs the router). The "ask" is
      -- not acknowledged to the agent until the invitation is made: an "ask" that was read without an invitation
      -- left this device with a new device that it knew of and that its agent did not, and a forced takeover of
      -- this device ended without that device. The agent ends no forced takeover while the client did not
      -- acknowledge a message of a device (simplexmq, wip/e9m-agent-2; the agent before it does not wait for the
      -- client). The later messages of the main device come as usual: the agent acknowledges a message of a device
      -- to the router when it stores it. The invitation is tried again every 5 seconds, see askLater; after a
      -- restart the agent gives the message again.
      Right (DCMIntro i@DeviceIntro {introStep = "ask"}) -> whenActive $ unlessM loseForTest $ unlessM (heldIntro i) $
        receiveDeviceIntro user device i `catchAllErrors` \e -> do
          liftIO $ atomically $ writeTVar askHeld True
          askLater i msgId
          throwError e
      Right (DCMIntro i) -> whenActive $ unlessM (heldIntro i) $ receiveDeviceIntro user device i
      Right (DCMCall c) -> whenActive $ receiveDeviceCall user c
      -- The list of the main device (see DeviceList), in the copy of the profile: the removed uids are kept, and a
      -- device with such a uid that this device has is removed here, as when the main device says that it removed it.
      -- The active uids, on a device that was added and waits for the list: it takes part when it is connected to
      -- each of them, or the main device says that it does not wait for one (E9m, A4; see checkJoinGate).
      Right (DCMDeviceList DeviceList {activeUids, removedUids}) -> whenActive $ do
        mainId <- withStore' (`getMainDevice` user)
        when (mainId == Just dId) $ do
          forM_ removedUids $ \removedUid ->
            receiveDeviceIntro user device DeviceIntro {introStep = "removed", introId = 0, introLink = Just removedUid}
          withStore' $ \db -> setJoinUids db user activeUids
          checkJoinGate user
          -- E9m (E8, F19): a device that lost a message of its main device waits for this list
          listReceived user acId activeUids
      -- the older messages of a conversation, by request (E9h)
      Right (DCMHistoryReq r) -> whenActive $ unlessM deviceHistoryIsOff $ answerDeviceHistory user device r
      Right (DCMHistory p) -> whenActive $ unlessM deviceHistoryIsOff $ do
        -- a page of a gap of a rebuild: whether this device had a message of it (see gapPageReached)
        gapPageReached user p `catchAllErrors` \_ -> pure ()
        receiveDeviceHistoryPage user p
      Right (DCMHistoryEnd e) -> whenActive $ unlessM deviceHistoryIsOff $ unlessM (deviceGapEnd user e) $ receiveDeviceHistoryEnd user device e
      -- E9x, the rebuild (see DeviceReset)
      Right (DCMCaps DeviceCaps {capsReset}) -> withStore' $ \db -> setDeviceCanReset db dId (capsReset == Just True)
      Right (DCMReset r) -> whenActive $ receiveDeviceReset user device r
      Right (DCMResetOk epoch) -> whenActive $ deviceResetOk user device epoch
      Right (DCMResetDone d) -> whenActive $ receiveResetDone user device d
      Right DCMRebuildReq -> whenActive $ receiveRebuildReq user device
      -- the list of the conversations in the copy of a rebuild: used when the copy ends (see rebuildCopyEnded)
      Right (DCMTombstones t) -> whenActive $ whenM (withStore' (`getDeviceRcvCopy` dId)) $ deleteTombstoned user t
      Right (DCMCopyEnd n) -> whenCopyAllowed $ do
        -- the copy of a rebuild: the gaps of the conversations are asked for (see askNextGap)
        whenM (withStore' (`getDeviceRcvCopy` dId)) $ rebuildCopyEnded user dId `catchAllErrors` eToView
        -- the older messages of the conversations that came are copied in the background (E9h)
        historyCopyEnded user
        -- the profile was changed
        user' <- withStore $ \db -> getUser db userId
        toView $ CEvtDeviceProfileCopied user' device n False
        -- E9m, A4: no list came in the copy (the main device has an earlier version)
        joinCopyEnded user dId
      -- a message of a newer version: it is acknowledged and ignored
      Right (DCMFileDescr d) -> whenActive $ receiveRelayedFileDescr user d
      Right (DCMGroupFileDescr d) -> whenActive $ receiveRelayedGroupFileDescr user d
      Right (DCMGroupFileDescrFwd d) -> whenActive $ receiveGroupFileDescrFwd user d
      -- media on demand (H3)
      Right (DCMFileReq r) -> whenActive $ unlessM deviceFileReqIsOff $ answerDeviceFileReq user device r
      Right (DCMFileNone n) -> whenActive $ receiveDeviceFileNone user device n
      Right (DCMFileGot reqId) -> whenActive $ receiveDeviceFileGot user device reqId
      Right (DCMUnknown _) -> pure ()
      Left _ -> pure ()
    requestWaiting user
    askWaits <- liftIO $ readTVarIO askHeld
    forM_ seq_ $ \n -> do
      withStore' $ \db -> setDeviceRcvSeq db dId n
      -- at once after some messages: a device that sends many messages (the copy of a profile) does not wait
      when fromAgent $ do
        -- a bundle that this device downloads and has all the messages of is of no use (see endOvertakenRcvBundles)
        endOvertakenRcvBundles dId n `catchAllErrors` \_ -> pure ()
        if n `mod` 16 == 0
          then ackDevice dId acId False `catchAllErrors` \_ -> pure ()
          else ackDeviceLater dId acId False
    -- unless the message removed the device, with its connection
    whenM (((fromAgent && not askWaits) &&) . isRight <$> withStore' (\db -> runExceptT $ getDevice db user dId)) $
      withAgent $ \a -> ackMessageAsync a "" acId msgId Nothing
  -- the agent could not send a numbered message (the queue of the device was full for a week, no network for two
  -- days): it is given again with the next messages, or when the device acknowledges
  MERR mId e -> withStore' (\db -> outboxUnhandMsg db dId mId) >> noticeFailed [mId] e
  MERRS mIds e -> noticeFailed (L.toList mIds) e
  -- the router of the device accepted a message: a notice ages from now (E9m, F2; see sendNotice, waitNoticeAged)
  SENT mId _ -> do
    liftIO $ atomically $ modifyTVar' deviceQueueFull $ S.delete acId
    clearUnreachable acId
    withNoticeLock acId $ withStore' $ \db -> noticeMsgSent db dId mId
  -- E9f3b (E9vf4): the router of the device refused a notice of the leases with AUTH, and the device was not removed
  -- here: the notice waits (see deviceUnreachable). Not for a device that the user removed already: the event can
  -- come after the removal, and the agent gives the notice up at its next try then.
  DEV_UNREACHABLE _ -> case device of
    Device {deviceStatus = st} | st `notElem` [DSForgotten, DSRemoved] -> do
      new <- liftIO $ atomically $ stateTVar deviceUnreachable $ \s -> (S.notMember acId s, S.insert acId s)
      when new $ toView $ CEvtDeviceUnreachable user device
    _ -> pure ()
  -- the agent tries a message again: QUOTA, the queue of the device is full (E9f3d, see deviceQueueFull)
  MWARN _ e -> liftIO $ atomically $ modifyTVar' deviceQueueFull $ case e of
    SMP _ SMP.QUOTA -> S.insert acId
    _ -> S.delete acId
  QCONT -> giveLater
  -- the receiving address of the connection between the devices is changed, by this device or by the other one
  SWITCH qd phase cStats -> toView $ CEvtDeviceSwitch user device (SwitchProgress qd phase cStats)
  -- E9m (E8, F19): a message of the device could not be decrypted, or the encryption was agreed again
  RSYNC rss cryptoErr_ _ -> deviceRatchetSync user device rss cryptoErr_
  ERR e -> eToView $ ChatErrorAgent e (AgentConnId acId) Nothing
  _ -> pure ()
  where
    User {userId} = user
    giveLater = void . forkIO $ withOutboxLock acId (giveOutbox dId acId) `catchAllErrors` \_ -> pure ()
    -- For the tests only (setDeviceLoseAsk): this "ask" is taken as a message that could not be decrypted (it is
    -- dropped and acknowledged, and the encryption is agreed again as after a decryption error; a test cannot make
    -- the agent fail to decrypt one message).
    loseForTest :: CM Bool
    loseForTest = do
      ck <- clientKey
      lose <- liftIO $ atomically $ stateTVar deviceLoseAsk $ \m -> case M.lookup ck m of
        Just k | k > 0 -> (True, M.insert ck (k - 1) m)
        _ -> (False, m)
      when lose $ deviceMsgLost user device True
      pure lose
    -- The "ask" that failed is processed again every 5 seconds until the invitation is made; then the message is
    -- acknowledged. Also when the device is not a device of the profile any more (the "ask" is dropped, as a
    -- message of such a device is). Until the chat is stopped.
    askLater :: DeviceIntro -> AgentMsgId -> CM ()
    askLater i askMsgId = do
      thisRun <- fmap fst <$> chatReadVar agentAsync
      let done = when fromAgent $ withAgent $ \a -> ackMessageAsync a "" acId askMsgId Nothing
          go = do
            liftIO $ threadDelay 5000000
            running <- (== thisRun) . fmap fst <$> chatReadVar agentAsync
            when running $
              withStore' (\db -> runExceptT $ getDevice db user dId) >>= \case
                Right Device {deviceStatus = DSActive} -> tryAllErrors (receiveDeviceIntro user device i) >>= either (const go) (const done)
                Right _ -> done
                Left _ -> pure ()
      void . forkIO $ go `catchAllErrors` \_ -> pure ()
    -- The agent could not deliver messages. A notice among them (see sendNotice) is not accepted and is given
    -- again, see waitNoticeAged; only when the router refused it because the device deleted its queue (AUTH: the
    -- device left) it counts as accepted (E9m, F5, condition 4).
    noticeFailed :: [AgentMsgId] -> AgentErrorType -> CM ()
    noticeFailed mIds e =
      withNoticeLock acId $ withStore' $ \db -> forM_ mIds $ \mId -> case e of
        SMP _ SMP.AUTH -> noticeMsgSent db dId mId
        _ -> noticeMsgFailed db dId mId
    -- the copy is accepted only by the device that used the invitation, from a device that the user confirmed;
    -- and from the main device that rebuilds this device (E9x, see receiveDeviceReset)
    whenCopyAllowed :: CM () -> CM ()
    whenCopyAllowed a = do
      Device {deviceStatus = status, initiator} <- withStore $ \db -> getDevice db user dId
      rebuilding <- withStore' (`getDeviceRcvCopy` dId)
      when (status == DSActive && (not initiator || rebuilding)) a
    -- nothing is accepted from a device that the user did not confirm
    -- This device stopped holding what it abandoned: it takes nothing by force in the profile from here (E8: never
    -- after "left"), gives the waiting messages to the device that removes it, tells all devices what it left and
    -- leaves.
    leaveProfile :: [AgentConnId] -> CM ()
    leaveProfile abandoned = do
      withStore' $ \db -> setProfileRemoved db user True >> forM_ abandoned (\c -> setConnHeld db c False)
      -- the messages that wait here go to the device that removes this one, and it sends them
      handOverPendings user acId
      unless (null abandoned) $ sendDeviceChatMsg acId (DCMAbandoned abandoned) `catchAllErrors` \_ -> pure ()
      sendDeviceChatMsg acId (DCMIntro DeviceIntro {introStep = "left", introId = 0, introLink = Nothing}) `catchAllErrors` \_ -> pure ()
      deleteAgentConnectionAsync' acId True
      goneDevicePendings user dId False
      deleteDeviceRecord user device
      -- this device is not a device of the profile any more: its connections to the other devices end too
      others <- withStore' (`getAllDevices` user)
      forM_ others $ \d@Device {agentConnId = AgentConnId acId'} -> do
        -- every device is told what this device left: the device that removed it can be leaving too (3 devices:
        -- the conversation had no holder)
        unless (null abandoned) $ sendDeviceChatMsg acId' (DCMAbandoned abandoned) `catchAllErrors` \_ -> pure ()
        sendDeviceChatMsg acId' (DCMIntro DeviceIntro {introStep = "left", introId = 0, introLink = Nothing}) `catchAllErrors` \_ -> pure ()
        deleteAgentConnectionAsync' acId' True
        goneDevicePendings user ((\Device {deviceId = i} -> i) d) False
        deleteDeviceRecord user d
      toView $ CEvtDeviceRemoved user device
    whenActive :: CM () -> CM ()
    whenActive a = do
      Device {deviceStatus = status} <- withStore $ \db -> getDevice db user dId
      when (status == DSActive) a
    -- also a device that was removed, until it says that it left
    whenMember :: CM () -> CM ()
    whenMember a = do
      Device {deviceStatus = status} <- withStore $ \db -> getDevice db user dId
      when (status `elem` [DSActive, DSRemoving, DSForgotten, DSRemoved]) a
    -- The device says its uid when the devices connect. A uid that the main device removed from the profile (see
    -- DeviceList): no connection with this device, the connection and its record are deleted (True). A device that
    -- was removed can still run and not know it yet, and no device of the profile has it as a device any more.
    dropRemovedDevice :: ConnInfo -> CM Bool
    dropRemovedDevice connInfo = case J.eitherDecodeStrict' connInfo of
      Right DeviceInfo {uid = Just deviceUid} -> do
        removed <- withStore' $ \db -> isRemovedUid db user deviceUid
        when removed $ do
          logWarn $ "device: no connection with device " <> T.pack (show dId) <> ", it was removed from the profile"
          deleteAgentConnectionAsync' acId True
          deleteDeviceRecord user device
        pure removed
      _ -> pure False
    -- gives the connections that this device has to the sending device; what it could not give
    saveDeviceInfo connInfo = case J.eitherDecodeStrict' connInfo of
      Right DeviceInfo {name, uid, copyNumbered} -> withStore' $ \db -> do
        void $ setDeviceName db device name
        forM_ uid $ setDeviceUid db dId
        -- the device numbers and acknowledges from its first message: so does this device for it (see DeviceInfo)
        when (copyNumbered == Just True) $ setDeviceFlow db dId
      Left _ -> pure ()
