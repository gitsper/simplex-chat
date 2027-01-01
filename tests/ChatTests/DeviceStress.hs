{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Tests of the profile of one user on several devices under load (simplex-protocol E9): many devices, many
-- messages, the conversations moving between the devices while the messages are sent.
-- They check the databases of the clients, not the lines of the terminals: the lines of several devices come in any order.
module ChatTests.DeviceStress where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Direct (serialize, testCallType, testWebRTCCallOffer, testWebRTCSession)
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, concurrently_, mapConcurrently_)
import Control.Exception (ErrorCall (..), SomeException, bracket, finally, handle, onException)
import Data.Time.Clock (UTCTime (..), addUTCTime, diffUTCTime, getCurrentTime)
import Control.Monad
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as LB
import Data.IORef
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Maybe (fromMaybe)
import Simplex.Chat.Types.MemberRelations (MemberRelation (..), getRelation, setRelation)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.Directory (createDirectoryIfMissing, listDirectory, removeFile)
import System.FilePath ((</>))
import Data.List (transpose, isInfixOf, isPrefixOf, sort)
import qualified Data.Text as T
import Database.SQLite.Simple (Only (..), Query)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Chat.Controller (ChatConfig (deviceGaveWait, deviceLeavePause, deviceTakeWait), ChatResponse (CRDeviceChats, CRDevices))
import Control.Exception (bracket_)
import Simplex.Chat.Devices (setDevicePendingShareDelay, setDeviceWindow, setDeviceAging, setDeviceAskFails, setDeviceBundleLimit, setDeviceBundleUploadWait, setDeviceBundleWait)
import Simplex.Chat.Devices (setDeviceCopyBundleAfter, setDeviceOutboxCap)
import Simplex.Chat.Devices (setDeviceCapsOff, setDeviceDropResetOk, setDeviceResetHold, setDeviceStaleAck)
import Simplex.Chat.Devices (getDeviceMsgWatch, setDeviceMsgWatch)
import Simplex.Chat.Devices (deviceChats, listDevices)
import Simplex.Chat.Devices (decodeDeviceMsg, encodeDeviceMsg, setDeviceHistoryOff, setDeviceHistorySync, setDeviceHistorySyncPage, setDeviceHistoryWait)
import Simplex.Chat.Devices.Types (DeviceChatMsg (..), DeviceHistoryEnd (..), DeviceHistoryPage (..), DeviceHistoryReq (..))
import Simplex.Chat.Devices (setDeviceFenceShut)
import Simplex.Chat.Devices (setDeviceFileReqOff, setDeviceFileReqWait)
import Simplex.Chat.Devices.Types (DeviceFile (..), DeviceFileNone (..), DeviceFileReq (..))
import Simplex.Chat.Types (FileDescr (..), SharedMsgId (..))
import Simplex.Chat.Devices (setDeviceListResendHeld, setDeviceListResendHeldAfterMe, setDeviceLoseAsk, setDeviceUsersFail)
import Simplex.Chat.Devices.Types (DeviceIntro (..))
import Simplex.Chat.Devices.Types (Device (deviceStatus, routerQueueFull), DeviceStatus (..))
import Simplex.Chat.Devices.Types (Device (deviceId, unreachable))
import Simplex.Chat.Controller (ChatController (smpAgent))
import Simplex.Chat.Controller (ChatController (currentCalls))
import Simplex.Chat.Controller (ChatController (currentUser))
import Simplex.Chat.Messages (CChatItem (..))
import Simplex.Chat.Store.Messages (getDirectChatItem)
import Control.Concurrent.STM (readTVarIO)
import Simplex.Messaging.Agent (deleteConnection)
import Simplex.Messaging.Agent (requestConnection)
import Simplex.Messaging.Client (NetworkRequestMode (..))
import qualified Data.Aeson as J
import Data.Int (Int64)
import Simplex.Chat.Devices.Store (addRemovedUid, ageJoinUid, endJoinGate, isRemovedUid, joinGateReady, setJoinUids, startJoinGate)
import Simplex.Chat.Options (ChatOpts (..))
import Simplex.Chat.Store.Profiles (getUser, getUsers)
import Simplex.Chat.Types (AgentConnId (..), Profile)
import System.Timeout (timeout)
import Test.Hspec hiding (it)
import qualified Test.Hspec as Hspec

chatDeviceStressTests :: SpecWith TestParams
#if defined(dbPostgres)
chatDeviceStressTests = pure ()
#else
chatDeviceStressTests = do
  -- Random schedules: the seed gives the steps. A seed that failed stays here with what it found.
  describe "random schedules" $ do
    forM_ [1 .. 6 :: Int] $ \seed ->
      longIt 600 ("should bring 3 devices to the same state after devices were offline: seed " <> show seed) $ testDeviceSchedule 3 seed 40
    forM_ [11 .. 13 :: Int] $ \seed ->
      longIt 600 ("should bring 4 devices to the same state after devices were offline: seed " <> show seed) $ testDeviceSchedule 4 seed 60
  describe "several devices" $ do
    it "should connect three devices of a profile to each other" $ testDeviceMesh 3
    it "should connect five devices of a profile to each other" $ testDeviceMesh 5
    longIt 600 "should change the receiving address of the connections between the devices: 3 devices" testDeviceLinkSwitch
    longIt 600 "should change the receiving addresses that are not being changed, with one command: 3 devices" testDeviceLinkSwitchAll
  describe "actions" $ do
    longIt 600 "should do what the user does on any device on all devices: 3 devices" $ testDeviceSync 3
    longIt 900 "should do what the user does on any device on all devices: 6 devices" $ testDeviceSync 6
    longIt 600 "should make a change that comes before its message: 3 devices" testDeviceChangeOrder
  describe "removal" $ do
    longIt 600 "should remove a device on all devices and go on: 3 devices" $ testDeviceRemoval 3
    longIt 900 "should remove a device on all devices and go on: 5 devices" $ testDeviceRemoval 5
    -- E9y: what the device that was removed knows, says and refuses
    longIt 300 "should tell a device that is online that it was removed, refuse to send or connect there, and keep that after a restart" testDeviceRemovedState
    longIt 300 "should tell a device that was offline that it was removed when it is back" testDeviceRemovedStateOffline
    longIt 300 "should refuse edits, reactions and deletions for everyone on a removed device, with nothing changed" testDeviceRemovedRefusesChanges
    -- E9f3d: the line of a removal that waits for the full queue of the device
    longIt 300 "should show that the removal waits for the router of a device whose queue is full, until it accepts the notice" testDeviceRemovalQueueFull
    -- E9f3e: a forgotten device is in the list of the devices while its removal waits for its router
    longIt 300 "should list a forgotten device whose queue is full until its router accepts the notice of the removal" testDeviceForgetQueueFull
    -- E9f3b: a device whose router refuses the notice of a forced takeover with AUTH
    longIt 400 "should show a device whose router refuses the notice of a forced takeover with AUTH as unreachable, and end the takeover only after the user forgets it" testDeviceUnreachable
  describe "calls" $ do
    longIt 600 "should make a call from a device that does not have the conversation: 3 devices" $ testDeviceCalls 3
    longIt 600 "should ring on all devices and answer on any of them: 3 devices" $ testDeviceIncomingCalls 3
    -- E9c2: calls on several devices, and under faults
    longIt 600 "should set up one call when two devices answer at the same moment: 3 devices" testDeviceCallAnswerTogether
    longIt 600 "should end the call of a device that stopped in the call, and give its conversation after its restart: 3 devices" testDeviceCallAnswererStops
    longIt 600 "should ring when the device with the conversation is back, and answer on another device: 3 devices" testDeviceCallHolderOffline
    longIt 600 "should end in the same state on all devices when one device rejects while another answers: 3 devices" testDeviceCallRejectWhileAnswering
    longIt 600 "should show an outgoing call and how it ended on the other devices: 3 devices" testDeviceOutgoingCallItems
    longIt 600 "should ring on all devices and answer on any of them: 4 devices" $ testDeviceIncomingCalls 4
  describe "devices added and removed" $ do
    it "should tell a device that was offline of a device that was added" testDeviceAddedWhileOffline
    it "should remove a device while another device, with the conversation, is offline" testDeviceRemovedWhileOtherOffline
    it "should take the conversation of a device that the user forgets" testDeviceForget
    longIt 300 "should keep the conversation when a forgotten device comes back and writes" testDeviceForgetReturns
    longIt 600 "should keep the conversation when a device forgets another while it is removed: 3 devices" testDeviceForgetWhileRemoved
    it "should not give the conversation to a device that was removed while it asked for it" testDeviceRemovedWithRequest
    it "should keep what is over the window for a device that is offline, and give it when it is back" testDeviceAwayPastWindow
    longIt 600 "should give a device that is back what waits for it, several windows, as a bundle from the file server" testDeviceBundleCatchUp
    longIt 600 "should give a new device the copy of the profile as a bundle from the file server" testDeviceCopyBundle
    longIt 600 "should give a new device the copy of the profile as messages when there is no file server" testDeviceCopyNoFileServer
    longIt 600 "should not process the messages of the copy twice when they come as messages and in the bundle" testDeviceCopyOnce
    longIt 600 "should give the messages of a bundle as messages when its file is not on the file server any more" testDeviceBundleFileLost
    longIt 600 "should give the messages of a bundle as messages when the device does not get the file in the time it is waited for" testDeviceBundleHoldEnds
    longIt 600 "should stop the upload of a bundle that does not end when the device is offline again, and keep nothing of it" testDeviceBundleUploadStopped
    longIt 600 "should give the messages as messages after a short time when the bundle cannot be uploaded: no file server" testDeviceBundleNoFileServer
    longIt 600 "should delete the bundle that it made for a device that the user forgets, also from the file server" testDeviceBundleForgotten
    longIt 600 "should keep nothing of a bundle that a device downloads when it is removed from the profile" testDeviceBundleRemoved
    longIt 600 "should drop what waits for a device that is away when it is more than the cap, and keep nothing for it until it is removed" testDeviceOutboxCap
    longIt 300 "should drop what waits for a device when its first message is older than the routers keep messages" testDeviceOutboxOld
    -- E9x, increment 5: the rebuild of a device that was capped
    longIt 600 "should rebuild a device that was capped when it is back: the copy, the stale conversations deleted, the gap filled" testDeviceRebuild
    longIt 600 "should not take an acknowledgement of the numbers before a reset after the reset was answered" testDeviceRebuildStaleAck
    longIt 600 "should give no conversation to a main device that is marked, and fill its gap when it is back" $ testDeviceRebuildGiveRoom (Just 5)
    longIt 600 "should not complete a hand-over of the main device while a device is marked" $ testDeviceRebuildHandOver (Just 30)
    -- E9xb (task 255): the same with the cap of the default (no setting), which marks by the age of what waits
    longIt 600 "should give no conversation to a main device that the default cap marked, and fill its gap when it is back" $ testDeviceRebuildGiveRoom Nothing
    longIt 600 "should not complete a hand-over of the main device while the default cap marked a device" $ testDeviceRebuildHandOver Nothing
    longIt 600 "should never cap a device with a version before the rebuild" testDeviceOldNeverCapped
    longIt 600 "should ask the main device for the copy after a reset by another device" testDeviceRebuildAskMain
    longIt 600 "should ask a main device that took the role for lost to rebuild the device" testDeviceRebuildLostMain
    longIt 600 "should ask for the rebuild again at the start and when the main device changes" testDeviceRebuildWanted
    longIt 600 "should not delete on a rebuild a contact that the copy does not have and no tombstone names" testDeviceRebuildNewContactKept
    longIt 600 "should give a marked device with the window 0 nothing of a contact made while it was away (E9x5b)" testDeviceRebuildNewContactPath
    longIt 600 "should send and sync when the network of the device with the conversation changes, with the other device online and offline" testDeviceNetworkSwitch
  -- E9m: only the main device of a profile adds and removes its devices, one change at a time
  describe "membership" $ do
    longIt 300 "should add one device at a time, and only on the main device" testDeviceTwoAdds
    longIt 300 "should not connect devices for a device that is not the main device and adds a device" testDeviceNotMainInvites
    longIt 300 "should not connect to a device with an invitation that the main device did not pass" testDeviceJoinNotFromMain
    longIt 300 "should give a new device the removed devices, and not connect it to one of them" testDeviceRemovedList
    longIt 300 "should not add or remove while a device has no uid, and ask the device for it" testDeviceNoUid
    longIt 300 "should hold a new device while a device of the profile is lost until the ask aged, and tell of its removal after the notice aged" testDeviceAddWhileLost
    longIt 300 "should add a device and remove a lost device whose window of numbered messages is full" testDeviceLostWindowFull
    longIt 300 "should give a device the main device and the ask that were sent while its window was full in the order sent" testDeviceMainThenAsk
    it "should keep a removed uid and an aged uid when the list of the main device comes after them" testDeviceJoinListOrder
    longIt 300 "should delete the invitation for a device that was removed before it used it" testDeviceRemovedBeforeJoin
    longIt 300 "should make one invitation for a new device when the main device asks twice" testDeviceAskTwice
    longIt 300 "should not acknowledge the ask for a new device until its invitation is made" testDeviceAskFails
    longIt 300 "should not take by force what a device that left gave to another device" $ testDeviceLeftGave False
    longIt 400 "should take by force what a device that left gave to a device that does not say that it has it" $ testDeviceLeftGave True
    longIt 300 "should say that it gave a conversation that it got while it was leaving" testDeviceLeftGaveLate
    longIt 400 "should take by force what a device that left gave after the chat was started again" testDeviceLeftGaveRestart
    longIt 300 "should make no invitation for a device that was removed while its ask was tried again" testDeviceRemovedWhileAsk
    longIt 300 "should give the role of the main device only on the main device, and when every device answered" testDeviceMainHandOver
    longIt 300 "should not give the role of the main device to a device that a device of the profile is not connected to" testDeviceMainNotConnected
    longIt 300 "should not answer the hand-over of a device that is not the main device" testDeviceMainNotFromMain
    longIt 400 "should make a device the main device without the main device only when the user says that it is lost" testDeviceMainLost
    longIt 400 "should give the role of the main device before the main device leaves the profile" testDeviceMainLeaves
    longIt 300 "should give a device the notices in their order when an earlier one was not given to the agent" testDeviceNoticeOrder
    longIt 300 "should not complete the hand-over of the main device while the router did not accept a notice" testDeviceMainNoticeUnknown
    longIt 300 "should drop a choice of the main device that comes late" testDeviceMainStale
    longIt 300 "should keep one main device when two devices were made the main device at the same time" testDeviceMainTwoLost
    longIt 300 "should not take another device as the main device from a device that is not the main device" testDeviceMainNotNamed
    longIt 300 "should say again that it is the main device only once while nothing changed" testDeviceMainReassertOnce
    longIt 300 "should keep the ask of a device that is not the main device, and take it when that device is the main device again" testDeviceHeldAsk
    longIt 300 "should not make itself the main device or add a device while its fence is closed" testDeviceMainLostFenced
    longIt 400 "should learn a device that it missed the ask for from the list of the main device after the encryption is agreed again, and not end a forced takeover before" testDeviceLostAskList
    longIt 600 "should not end a forced takeover on a new device that takes part without a device whose ask aged, also after the chat restarts, until it is connected to it" testDeviceAgedGateWait
    longIt 300 "should make no device the main device when the record of the main device is deleted, and make one the main device when the user says that it is lost" testDeviceMainRecordDeleted
    longIt 300 "should keep no add that a main device began when it stops being the main device" testDeviceStepDownPending
    it "should read the choice of the main device without a version, and write it for an earlier version" $ \_ -> do
      decodeDeviceMsg "{\"event\":\"main\",\"params\":\"me\"}" `shouldBe` Right (DCMMain "me" Nothing)
      decodeDeviceMsg "{\"event\":\"main\",\"params\":\"uid:abc\",\"v\":3}" `shouldBe` Right (DCMMain "uid:abc" (Just 3))
      encodeDeviceMsg (DCMMain "me" Nothing) `shouldBe` "{\"event\":\"main\",\"params\":\"me\"}"
      decodeDeviceMsg (encodeDeviceMsg (DCMMain "you" (Just 2))) `shouldBe` Right (DCMMain "you" (Just 2))
  describe "history" $ do
    it "should read its history messages, and a message of a later version as an unknown message" $ \_ -> do
      decodeDeviceMsg "{\"event\":\"historyReq9\",\"params\":{\"histReqId\":\"r\"}}" `shouldBe` Right (DCMUnknown "historyReq9")
      let req = DCMHistoryReq DeviceHistoryReq {histReqId = "r", histConnId = Nothing, histBeforeMsgId = Nothing, histBeforeTs = Nothing, histCount = 20, histGroup = Nothing, histNotes = Nothing}
          end = DCMHistoryEnd DeviceHistoryEnd {endReqId = "r", endConnId = Nothing, endCount = 0, endOldestMsgId = Nothing, endOldestTs = Nothing, endMore = False, endGroup = Nothing, endNotes = Nothing}
      forM_ [req, end] $ \m -> decodeDeviceMsg (encodeDeviceMsg m) `shouldBe` Right m
    it "should read the history messages of the version without groups and notes, and its own for them" $ \_ -> do
      -- as the version with the conversations of contacts only sends them (H1): without the fields of H2
      decodeDeviceMsg "{\"event\":\"history\",\"params\":{\"pageReqId\":\"r\",\"pageItems\":[]}}"
        `shouldBe` Right (DCMHistory DeviceHistoryPage {pageReqId = "r", pageItems = [], pageGroupItems = Nothing, pageNotes = Nothing})
      decodeDeviceMsg "{\"event\":\"historyEnd\",\"params\":{\"endReqId\":\"r\",\"endCount\":0,\"endMore\":false}}"
        `shouldBe` Right (DCMHistoryEnd DeviceHistoryEnd {endReqId = "r", endConnId = Nothing, endCount = 0, endOldestMsgId = Nothing, endOldestTs = Nothing, endMore = False, endGroup = Nothing, endNotes = Nothing})
      decodeDeviceMsg "{\"event\":\"historyReq\",\"params\":{\"histReqId\":\"r\",\"histCount\":20}}"
        `shouldBe` Right (DCMHistoryReq DeviceHistoryReq {histReqId = "r", histConnId = Nothing, histBeforeMsgId = Nothing, histBeforeTs = Nothing, histCount = 20, histGroup = Nothing, histNotes = Nothing})
      let reqGroup = DCMHistoryReq DeviceHistoryReq {histReqId = "r", histConnId = Nothing, histBeforeMsgId = Nothing, histBeforeTs = Nothing, histCount = 20, histGroup = Just "g", histNotes = Nothing}
          reqNotes = DCMHistoryReq DeviceHistoryReq {histReqId = "r", histConnId = Nothing, histBeforeMsgId = Nothing, histBeforeTs = Nothing, histCount = 20, histGroup = Nothing, histNotes = Just True}
          endGroup' = DCMHistoryEnd DeviceHistoryEnd {endReqId = "r", endConnId = Nothing, endCount = 0, endOldestMsgId = Nothing, endOldestTs = Nothing, endMore = False, endGroup = Just "g", endNotes = Nothing}
          pageEmpty = DCMHistory DeviceHistoryPage {pageReqId = "r", pageItems = [], pageGroupItems = Just [], pageNotes = Nothing}
      forM_ [reqGroup, reqNotes, endGroup', pageEmpty] $ \m -> decodeDeviceMsg (encodeDeviceMsg m) `shouldBe` Right m
    longIt 600 "should page back to the start of a conversation on a device that joined with its last messages" testDeviceHistoryPages
    longIt 600 "should keep each message once when a page is asked twice" testDeviceHistoryTwice
    longIt 300 "should answer that there is no more from a device that does not have older messages" testDeviceHistoryNoMore
    longIt 300 "should go on when a device of a version before the history does not answer" testDeviceHistoryOldVersion
    longIt 280 "should copy the whole history of several conversations to a device that joined, without a command" testDeviceHistorySync
    longIt 280 "should keep its place in the copy of the history when the device restarts in the middle" testDeviceHistorySyncRestart
    longIt 280 "should start the copy of the history again when the chat starts and no request waits" testDeviceHistorySyncStart
    longIt 280 "should keep the new messages once and in order while the history is copied" testDeviceHistorySyncLive
    longIt 280 "should copy the conversation that the user asked for first" testDeviceHistorySyncAsked
    longIt 280 "should ask the next device when a device does not answer in its time" testDeviceHistorySyncNoAnswer
    longIt 300 "should page back to the start of a group on a device that joined without its messages" testDeviceHistoryGroup
    longIt 300 "should page back to the start of the private notes on a device that joined with the last of them" testDeviceHistoryNotes
    longIt 300 "should give the marks, the reactions and the file of a message with a page of the history" testDeviceHistoryMore
    longIt 300 "should copy the history of a group and of the private notes to a device that joined, without a command" testDeviceHistorySyncChats
    longIt 300 "should copy the history of the groups after the conversations with contacts and the private notes" testDeviceHistorySyncGroupsLast
    longIt 300 "should keep the other messages of a page of a group, without an error, when a member is not on the device" testDeviceHistoryGroupUnknown
  -- E9h6 (H3): the file of a message from another device of the user
  describe "media on demand" $ do
    it "should read the messages of media on demand, and a later one as an unknown message" $ \_ -> do
      decodeDeviceMsg "{\"event\":\"fileReq2\",\"params\":{\"freqId\":\"r\"}}" `shouldBe` Right (DCMUnknown "fileReq2")
      let req = DCMFileReq DeviceFileReq {freqId = "r", freqConnId = Just (AgentConnId "c"), freqGroup = Nothing, freqMemberId = Nothing, freqMsgId = SharedMsgId "m", freqSent = True, freqDigest = Nothing}
          none' = DCMFileNone DeviceFileNone {noneReqId = "r", noneReason = "notHere"}
          got = DCMFileGot "r"
          descr = FileDescr {fileDescrText = "d", fileDescrPartNo = 1, fileDescrComplete = True}
          mirrored = DeviceFile {fileConnId = Just (AgentConnId "c"), fileGroup = Nothing, fileMemberId = Nothing, fileMsgId = SharedMsgId "m", fileSent = False, fileName = "f", fileSize = 1, fileDigest = Nothing, fileDescr = descr, fileReqId = Nothing}
          answer = DCMFile mirrored {fileReqId = Just "r"}
      -- check 1: each message reads back as it was written
      forM_ [req, none', got, answer, DCMFile mirrored] $ \m -> decodeDeviceMsg (encodeDeviceMsg m) `shouldBe` Right m
      -- check 2: a file without a request is written as before (an earlier version reads the same message)
      B.isInfixOf "fileReqId" (encodeDeviceMsg $ DCMFile mirrored) `shouldBe` False
    longIt 300 "should get the file of a message from the main device when the router of the contact does not have it any more" testDeviceFileFromMain
    longIt 300 "should get the file from another device when the main device does not have it, and go on after a device that does not answer as an earlier version" testDeviceFileFromOther
    longIt 300 "should show that a file that no device has is not available, and not ask for it again" testDeviceFileUnavailable
    -- E9h7: E9h6's open questions 3 and 5
    longIt 300 "should ask the other devices for a file only when the router does not have it" testDeviceFileAskOnlyGone
    longIt 300 "should get the file of a group message from the main device when the router of the member does not have it any more" testDeviceFileGroupFromMain
    -- E9h8: E9h6's open question 4
    longIt 300 "should offer a received file that the device knows only from the history, and get it from another device when the user taps it" testDeviceFileFromHistory
    -- E9h8b: follow-up 1 of E9h8
    longIt 300 "should show a file that the user sent from another device that the device knows only from the history, and get it from another device when the user taps it" testDeviceSentFileFromHistory
    -- E9h8c: old media on the desktop (items of the history of an earlier build have no file record)
    longIt 300 "should get the file of a message that has no file record on the device from another device when the user taps it" testDeviceFileNoRecord
    -- E9h5h: the download of a file that the user sent from another device ends as the file of its message
    longIt 300 "should make a file that the user sent from another device the file of its message when its download ends, never a received file" testDeviceSentFileAttached
    longIt 300 "should show no received file when the download of a file that the user sent from another device fails, and get it from that device" testDeviceSentFileFails
  -- E9h7 (H4): the main device as the archive of the files of the profile
  describe "archive" $ do
    longIt 300 "should download on the main device every file that it gets a description for, without asking, and only there" testDeviceArchiveFiles
    longIt 300 "should not download on the main device a file over its limit until the user asks, and count it" testDeviceArchiveLimit
    longIt 300 "should get on the main device a file that another device fetched while it was offline past the expiry, and record a file that no device fetched" testDeviceArchiveBackfill
  describe "idle" $ do
    longIt 300 "should give a conversation that a device did not use back to the main device, which sends when that device stops" testDeviceIdleGives
    longIt 300 "should keep a conversation on the device while the user sends in it" testDeviceIdleUsed
    longIt 300 "should keep the conversations while the main device is offline, and give them when it is back" testDeviceIdleMainOffline
    longIt 600 "should keep the conversations while the default cap marked the main device, and give them when it is back" testDeviceIdleMainMarked
  describe "hand-back of a device that stops" $ do
    longIt 900 "should give a main device that is offline a few conversations, keep the others, and give them when it is back" testDeviceGiveMainOffline
    longIt 900 "should give all conversations to a new main device, also when it takes longer than a device that stops gives for" testDeviceGiveNewMain
  describe "groups, files, restarts" $ do
    it "should keep a group message while the device with the group is offline, and send it when it is back" testDeviceGroupWaits
    longIt 1800 "should keep all messages of a group, once and in order: 3 devices, 2 members, about 540 messages" $ testDeviceGroupTraffic 3 18 10
    longIt 3600 "should keep all messages of a group, once and in order: 5 devices, 2 members, about 1350 messages" $ testDeviceGroupTraffic 5 45 10
    longIt 1800 "should send and receive files while the conversation moves: 3 devices, 24 files" $ testDeviceFileTraffic 3 6
    longIt 1800 "should give a device that was offline all that it missed: 600 messages" $ testDeviceOffline 30 10
    longIt 3600 "should lose nothing when a device restarts while the conversation moves: 3 devices, 18 restarts" $ testDeviceRestarts 18
  -- E9h5g: the description of a file in a group while the connections of the group move between the devices
  describe "group file descriptions" $ do
    longIt 600 "should send the description of a file sent to a group when the upload ends after the other device took the group" testDeviceGroupFileDescrWaits
    longIt 600 "should give the description of a file of a member that comes to the device without the file to the device that has it" testDeviceGroupFileDescrRelayed
    -- E9h5g2: the device that got the description forwards it to the members that depend on the host
    longIt 600 "should forward a relayed description of a file of a member to a member that depends on the host, when the message is on the device" $ testDeviceGroupFileDescrForwarded False
    longIt 600 "should forward a relayed description of a file of a member to a member that depends on the host, when the message is not on the device" $ testDeviceGroupFileDescrForwarded True
    longIt 600 "should give and forward a relayed description of a file of a message that an owner sent as the group" testDeviceGroupChannelFileDescrForwarded
  -- E9h5g3: the host forwards to a member whose connection another device of the user has
  describe "group forwards" $
    longIt 600 "should forward every message of a member once and in order to a member that depends on the host, when another device of the user has the connection of that member" testDeviceGroupFwdNotHeld
  -- E9h7b: the upload of the file of a message that was not sent (the agent refused it: another device had the
  -- conversation) is not a standalone upload
  describe "unsent files" $
    longIt 300 "should show no standalone upload for the file of a message that was not sent, and still show a standalone upload" testDeviceUnsentFileNotShown
  -- E9h7c: the upload of the file of a message that the agent refused is stopped at once
  describe "refused file uploads" $
    longIt 300 "should stop the upload of the file of a message that the agent refused because another device took the conversation, and send the file once" testDeviceRefusedFileUploadCancelled
  describe "stop while copying" $ do
    longIt 600 "should give a message of the contact to every device when the copy to one device failed" testDeviceStopWhileCopying
    longIt 600 "should give a message that the user sent to every device when the copy to one device failed" testDeviceStopWhileCopyingSent
    -- E9p: the "done" of a message that waited, for a device that the stop left without it
    longIt 600 "should remove the copy of a waiting message on every device when the device that sent it stopped before the done for one device" testDevicePendingDoneStop
    -- E9d4b: the "pending" of a waiting message is kept with its row, before a flush can send it and keep the "done"
    longIt 600 "should show no copy of a waiting message that another thread sent before the copies of it were kept" testDevicePendingBeforeDone
    longIt 600 "should give the messages of a group to every device when the copy to one device failed" testDeviceStopWhileCopyingGroup
    longIt 600 "should give the file of a message of the contact to every device when the copy to one device failed" testDeviceStopWhileCopyingFile
    -- E9d5: a file that the user sends, to the contact and to a group
    longIt 600 "should give a file that the user sent to the contact to every device when the device stopped before the copies of the item" $ testDeviceStopWhileCopyingSentFile False StopBeforeItem
    longIt 600 "should give a file that the user sent to the contact to every device when the device stopped during the upload" $ testDeviceStopWhileCopyingSentFile False StopInUpload
    longIt 600 "should give a file that the user sent to the contact to every device when the device stopped before the copies of the description" $ testDeviceStopWhileCopyingSentFile False StopBeforeDescr
    longIt 600 "should give a file that the user sent to a group to every device when the device stopped before the copies of the item" $ testDeviceStopWhileCopyingSentFile True StopBeforeItem
    longIt 600 "should give a file that the user sent to a group to every device when the device stopped during the upload" $ testDeviceStopWhileCopyingSentFile True StopInUpload
    longIt 600 "should give a file that the user sent to a group to every device when the device stopped before the copies of the description" $ testDeviceStopWhileCopyingSentFile True StopBeforeDescr
    -- E9d5b: the stop between the agent's SFDONE and the chat's record of the descriptions
    longIt 600 "should give a file that the user sent to the contact and to every device when the device stopped before it kept the descriptions of the upload" $ testDeviceStopAfterSentFileDone False
    longIt 600 "should give a file that the user sent to a group and to every device when the device stopped before it kept the descriptions of the upload" $ testDeviceStopAfterSentFileDone True
  describe "stop after the agent took a message" $ do
    longIt 600 "should not send a waiting message twice when the device stops before it records that the agent took it" $ testDeviceStopAfterTaken False
    longIt 600 "should not send a waiting message twice when its receipt comes before the device starts again" $ testDeviceStopAfterTaken True
  -- E9o: the command that sends a message that can wait waits a short time for the conversation, then keeps it
  describe "send wait" $ do
    longIt 300 "should keep a message after the short wait while the device with the conversation is offline, and send it once when it is back" testDeviceSendShortWait
    longIt 300 "should keep a group message after the short wait while the device with the group is offline, and send it once when it is back" testDeviceGroupSendShortWait
    longIt 300 "should send without a waiting message when the device with the conversation is online: 6 sends in turn" testDeviceSendTakes
  describe "traffic" $ do
    longIt 600 "should keep all messages, once and in order: 3 devices, about 170 messages" $ testDeviceTraffic 3 15 5
    longIt 3600 "should keep all messages, once and in order: 5 devices, short rounds, about 500 messages" $ testDeviceTraffic 5 60 3
    longIt 3600 "should keep all messages, once and in order: 5 devices, about 2300 messages" $ testDeviceTraffic 5 100 10
    longIt 10800 "should keep all messages, once and in order: 9 devices, about 5200 messages" $ testDeviceTraffic 9 150 15

-- E9h6 (H3): media on demand. Three devices of alice and cath, the file server of the test, a folder for the files
-- of each client (the devices from 1, cath the fourth). The contact's file comes to the device that has the
-- conversation, which downloads it when it is up to autoAccept bytes; the other devices get the file offered (a file
-- that is not an image). The test removes the chunk files of the file server, as the server does when the file
-- expires: a description of the router of the contact fails with AUTH.
withH3Devices :: HasCallStack => Integer -> (HasCallStack => TestCC -> TestCC -> TestCC -> TestCC -> IO ()) -> TestParams -> IO ()
withH3Devices autoAccept test ps = withXFTPServer ps $ flip (withDevicesX 3 (\o -> o {autoAcceptFileSize = autoAccept}) [cathProfile] withCath) ps $ \Devs {dev, devs} os -> do
  let cath = head os
  ds <- devs
  forM_ ds $ \d -> do
    labelledFor 60 0 (activeDevices d) [Only 2]
    labelledFor 60 0 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  forM_ (zip [1 :: Int ..] (ds <> [cath])) $ \(i, cc) -> do
    createDirectoryIfMissing True (h3Folder ps i)
    cc `send` ("/_files_folder " <> h3Folder ps i)
  B.readFile "./tests/fixtures/test.pdf" >>= B.writeFile (h3Folder ps 4 </> "test.pdf")
  historiesCopied ds
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  test d1 d2 d3 cath

h3Folder :: TestParams -> Int -> FilePath
h3Folder ps i = tmpFile ps ("e9h6_files_" <> show i)

-- the contact sends the file (test.pdf) with the text
h3SendFile :: HasCallStack => TestCC -> String -> IO ()
h3SendFile cath t = do
  [Only aliceId] <- query_' cath "SELECT contact_id FROM contacts WHERE local_display_name = 'alice'"
  cath `send` ("/_send @" <> show aliceId <> " json [{\"filePath\": \"test.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"" <> t <> "\"}}]")

h3ReqIds :: TestCC -> IO [Only String]
h3ReqIds cc = withCCTransaction cc (`DB.query_` "SELECT req_id FROM device_file_reqs")

-- the device asks for the file of the message with the text (/_device file)
h3AskFile :: HasCallStack => TestCC -> String -> IO ()
h3AskFile cc t = do
  [Only ctId] <- query_' cc "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
  [Only iId] <- withCCTransaction cc (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [Only Int]
  cc `send` ("/_device file @" <> show ctId <> " " <> show iId)

-- the status of the file of the message (without the progress)
h3FileState :: TestCC -> String -> IO [String]
h3FileState cc t = map (takeWhile (/= ' ') . fromOnly) <$> withCCTransaction cc (\db -> DB.query db "SELECT f.ci_file_status FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_text = ?" (Only t))

-- the content of the complete file of the message, in the folder of the client
h3Content :: TestParams -> Int -> TestCC -> String -> IO (Maybe B.ByteString)
h3Content ps k cc t = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_text = ? AND f.ci_file_status = 'rcv_complete'" (Only t)) :: IO [(Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
  case rows of
    [(Just path, key, nonce)] -> either (const Nothing) (Just . LB.toStrict) <$> runExceptT (CF.readFile $ CryptoFile (h3Folder ps k </> path) (CFArgs <$> key <*> nonce))
    _ -> pure Nothing

-- the request of the device for a file: its state, the device asked (0: none), the devices that said no
h3Req :: TestCC -> IO [(String, Int, String)]
h3Req cc = withCCTransaction cc (`DB.query_` "SELECT state, COALESCE(device_id, 0), tried FROM device_file_reqs")

-- the id that the device has for the other device
h3DeviceId :: HasCallStack => TestCC -> TestCC -> IO Int
h3DeviceId cc other = do
  [Only u] <- ownDeviceUid other
  [Only i] <- deviceIdOf cc u
  pure i

h3RemoveChunks :: HasCallStack => TestParams -> IO ()
h3RemoveChunks ps = do
  chunkFiles <- listDirectory (xftpServerFiles ps)
  forM_ chunkFiles $ \f -> removeFile (xftpServerFiles ps </> f)

-- | The device that has the conversation downloaded the file of the contact (1); the others have it offered (2). The
-- router does not have the file any more. The second device asks for it: it tries the router of the contact (the
-- description is fresh), gets AUTH, and asks the main device, which uploads the file again to the file server of
-- the user: the second device has the file with its content (3). It says that the download ended, and the first
-- device deletes the upload (nothing of it is on the file server any more, long before the 15 minutes without an
-- answer, 4). The contact got nothing (5), and the third device did not ask (5).
testDeviceFileFromMain :: HasCallStack => TestParams -> IO ()
testDeviceFileFromMain ps = withH3Devices 1000000 (\d1 d2 d3 cath -> do
  src <- B.readFile "./tests/fixtures/test.pdf"
  h3SendFile cath "f1"
  labelledFor 60 1 (h3FileState d1 "f1") ["rcv_complete"]
  forM_ [d2, d3] $ \d -> labelledFor 60 2 (h3FileState d "f1") ["rcv_invitation"]
  h3RemoveChunks ps
  cathItems <- query_' cath "SELECT COUNT(1) FROM chat_items"
  h3AskFile d2 "f1"
  labelledFor 90 3 (h3FileState d2 "f1") ["rcv_complete"]
  labelled 3 (h3Content ps 2 d2 "f1") (Just src)
  labelledFor 60 4 (h3Req d2) []
  labelledFor 60 4 (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
  labelledFor 60 4 (listDirectory (xftpServerFiles ps)) []
  labelled 5 (query_' cath "SELECT COUNT(1) FROM chat_items") cathItems
  labelled 5 (h3FileState d3 "f1") ["rcv_invitation"]) ps

-- | The second device has the conversation and the file (10); the main device and the third device have it offered.
-- The router does not have the file any more. The second device does with a request for a file what a version before
-- media on demand does (it does not answer). The third device asks: the main device does not have the file, and the
-- second device is asked (11); it took the request as a message that it does not know (nothing waits for it, 12) and
-- uploaded nothing (13), and the messages between the devices go on (14). Asked again after its time (3 seconds
-- here), no device is left in this round (15). With the version of media on demand the second device gives the file
-- when the user asks again (16), and nothing of the request is left (17).
testDeviceFileFromOther :: HasCallStack => TestParams -> IO ()
testDeviceFileFromOther ps = withH3Devices 1000000 (\d1 d2 d3 cath -> do
  src <- B.readFile "./tests/fixtures/test.pdf"
  -- E9h7: the main device keeps no file without asking here (it would download the file of the second device, H4)
  h4NoArchive d1
  d2 `send` "@cath take"
  labelledFor 60 10 (rcvd cath "take") [Only 1]
  labelledFor 60 10 (held d2) [Only 1]
  h3SendFile cath "f2"
  labelledFor 60 10 (h3FileState d2 "f2") ["rcv_complete"]
  forM_ [d1, d3] $ \d -> labelledFor 60 10 (h3FileState d "f2") ["rcv_invitation"]
  h3RemoveChunks ps
  d1Id <- h3DeviceId d3 d1
  d2Id <- h3DeviceId d3 d2
  setDeviceFileReqOff (chatController d2) True
  setDeviceFileReqWait (chatController d3) (Just 3)
  (`finally` (setDeviceFileReqOff (chatController d2) False >> setDeviceFileReqWait (chatController d3) Nothing)) $ do
    h3AskFile d3 "f2"
    labelledFor 90 11 (h3Req d3) [("asking", d2Id, show d1Id <> ":notHere")]
    forM_ [d1, d2, d3] $ \d -> labelledFor 60 12 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    labelled 13 (query_' d2 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
    labelled 13 (h3FileState d3 "f2") ["rcv_error"]
    d3 `send` "@cath after-1"
    labelledFor 60 14 (rcvd cath "after-1") [Only 1]
    labelledFor 60 14 (sent d2 "after-1") [Only 1]
    threadDelay 3500000
    h3AskFile d3 "f2"
    labelledFor 30 15 (h3Req d3) [("failed", 0, show d1Id <> ":notHere," <> show d2Id <> ":noAnswer")]
  h3AskFile d3 "f2"
  labelledFor 90 16 (h3FileState d3 "f2") ["rcv_complete"]
  labelled 16 (h3Content ps 3 d3 "f2") (Just src)
  labelledFor 60 17 (h3Req d3) []
  labelledFor 60 17 (query_' d2 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
  labelled 17 (h3FileState d1 "f2") ["rcv_invitation"]) ps

-- | No device downloaded the file (no file is received without asking here): each has it offered (20). The router
-- does not have it any more. The second device asks: the main device and the third device do not have it, and the
-- file is not available (21). Asked again, the device says so at once and asks no device again (22); nothing
-- was uploaded, and the file stays as it was (23).
testDeviceFileUnavailable :: HasCallStack => TestParams -> IO ()
testDeviceFileUnavailable ps = withH3Devices 0 (\d1 d2 d3 cath -> do
  -- E9h7: the main device keeps no file without asking here (H4)
  h4NoArchive d1
  h3SendFile cath "f3"
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 20 (h3FileState d "f3") ["rcv_invitation"]
  h3RemoveChunks ps
  d1Id <- h3DeviceId d2 d1
  d3Id <- h3DeviceId d2 d3
  h3AskFile d2 "f3"
  labelledFor 90 21 (h3Req d2) [("unavailable", 0, show d1Id <> ":notHere," <> show d3Id <> ":notHere")]
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 22 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
  reqIds <- h3ReqIds d2
  h3AskFile d2 "f3"
  threadDelay 3000000
  -- a new round would be a new request (another id)
  labelled 22 (h3ReqIds d2) reqIds
  labelled 22 (map (\(st, _, _) -> st) <$> h3Req d2) ["unavailable"]
  forM_ [d1, d3] $ \d -> labelled 23 (query_' d "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
  labelled 23 (h3FileState d2 "f3") ["rcv_error"]
  forM_ [d1, d3] $ \d -> labelled 23 (h3FileState d "f3") ["rcv_invitation"]) ps

-- | E9h7 (E9h6's open question 3): the other devices are asked for a file only when the router does not have it. The
-- main device has the file of the contact (80), the second device has it offered. A download that failed in another
-- way (the test writes an error of the network into the status) is not asked for: the device says so (80) and asks
-- no device (81). When the router does not have the file (AUTH), the main device is asked and gives it: the second
-- device has it with its content (82), and nothing of the request or the upload is left (83).
testDeviceFileAskOnlyGone :: HasCallStack => TestParams -> IO ()
testDeviceFileAskOnlyGone ps = withH3Devices 1000000 (\d1 d2 _d3 cath -> do
  src <- B.readFile "./tests/fixtures/test.pdf"
  h3SendFile cath "f5"
  labelledFor 60 80 (h3FileState d1 "f5") ["rcv_complete"]
  labelledFor 60 80 (h3FileState d2 "f5") ["rcv_invitation"]
  [Only iId] <- withCCTransaction d2 (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only ("f5" :: String))) :: IO [Only Int]
  h4SetFileStatus d2 "f5" "rcv_error other network"
  void $ allLines d2
  h3AskFile d2 "f5"
  labelledClock 30 80 (filter ("file of item " `isPrefixOf`) <$> allLines d2) ["file of item " <> show iId <> ": error"]
  labelled 81 (h3Req d2) []
  labelled 81 (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
  labelled 81 (h3FileState d2 "f5") ["rcv_error"]
  h3RemoveChunks ps
  h4SetFileStatus d2 "f5" "rcv_error auth"
  h3AskFile d2 "f5"
  labelledFor 90 82 (h3FileState d2 "f5") ["rcv_complete"]
  labelled 82 (h3Content ps 2 d2 "f5") (Just src)
  labelledFor 60 83 (h3Req d2) []
  labelledFor 60 83 (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]) ps

-- | For a test of media on demand that failed: on each device the records of the files (id, item, status, the
-- download of the agent), the requests, the uploads, the downloads and uploads of the agent, and the last lines.
h3FileDiag :: [TestCC] -> IO ()
h3FileDiag ds = forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> handle (\e -> putStrLn ("DIAG device " <> show i <> " not read: " <> show (e :: SomeException))) $ do
  files <- withCCTransaction d (`DB.query_` "SELECT f.file_id, f.chat_item_id, f.ci_file_status, hex(r.agent_rcv_file_id) FROM files f LEFT JOIN rcv_files r ON r.file_id = f.file_id ORDER BY f.file_id") :: IO [(Int, Maybe Int, Maybe String, Maybe String)]
  reqs <- withCCTransaction d (`DB.query_` "SELECT req_id, chat_item_id, state, device_id, tried, file_id FROM device_file_reqs") :: IO [(String, Int, String, Maybe Int, String, Maybe Int)]
  uploads <- withCCTransaction d (`DB.query_` "SELECT file_id, device_id, req_id, uploaded, updated_at FROM device_file_uploads") :: IO [(Int, Int, String, Int, String)]
  rcv <- withCCAgentTransaction d (`DB.query_` "SELECT rcv_file_id, status, deleted, error FROM rcv_files") :: IO [(Int, String, Int, Maybe String)]
  snd' <- withCCAgentTransaction d (`DB.query_` "SELECT snd_file_id, status, deleted, error FROM snd_files") :: IO [(Int, String, Int, Maybe String)]
  ls <- allLines d
  putStrLn $ "DIAG device " <> show i <> " files (id, item, status, agent file) " <> show files <> ", requests " <> show reqs <> ", uploads " <> show uploads <> ", agent rcv_files " <> show rcv <> ", agent snd_files " <> show snd' <> ", last lines " <> show (map (take 160) $ drop (length ls - 15) ls)

-- the status of the file of the message with the text, as the test writes it
h4SetFileStatus :: TestCC -> String -> String -> IO ()
h4SetFileStatus cc t st = withCCTransaction cc $ \db -> DB.execute db "UPDATE files SET ci_file_status = ? WHERE chat_item_id IN (SELECT chat_item_id FROM chat_items WHERE item_text = ?)" (st, t)

-- | E9h7 (E9h6's open question 5): media on demand in a group. cath sends a file to the group: the main device, which
-- has the connections of the group, downloads it (70); the second device has it offered (71). The router does not
-- have the file any more. The second device asks for it (/_device file #<group>): it tries the router of the member,
-- gets AUTH, and asks the main device, which finds the message by the group and the member and uploads the file again:
-- the second device has it with its content (72); nothing of the request or the upload is left (73); the members got
-- nothing new (74).
testDeviceFileGroupFromMain :: HasCallStack => TestParams -> IO ()
testDeviceFileGroupFromMain ps = withXFTPServer ps $ flip (withDevicesX 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1))) ps $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      src = groupTestContent "g-doc" 40000
  d1 <- dev 1
  d2 <- dev 2
  labelledFor 60 70 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  folders <- groupFileFolders ps [d1, d2, cath, dan]
  B.writeFile (folders !! 2 </> "g-doc.bin") src
  -- as the contact tests of H3 (withH3Devices): the background copy of the history has ended
  historiesCopied [d1, d2]
  gc <- groupIdOf cath
  cath `send` ("/_send #" <> gc <> " json [{\"filePath\": \"g-doc.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"g-doc\"}}]")
  forM_ [d1, d2, dan] $ \c -> labelledFor 60 70 (rcvd c "g-doc") [Only 1]
  labelledFor 90 70 (groupFileState (head folders) d1 "g-doc") [("rcv_complete", Just (digestB src))]
  labelledFor 60 71 (map fst <$> groupFileState (folders !! 1) d2 "g-doc") ["rcv_invitation"]
  h3RemoveChunks ps
  counts <- forM [cath, dan] $ \c -> query_' c "SELECT COUNT(1) FROM chat_items"
  g2 <- groupIdOf d2
  [Only iId] <- withCCTransaction d2 (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only ("g-doc" :: String))) :: IO [Only Int]
  d2 `send` ("/_device file #" <> g2 <> " " <> show iId)
  labelledFor 90 72 (groupFileState (folders !! 1) d2 "g-doc") [("rcv_complete", Just (digestB src))] `onException` (h3FileDiag [d1, d2] >> leaseDiag [d1, d2])
  labelledFor 60 73 (h3Req d2) []
  labelledFor 60 73 (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
  labelledFor 60 73 (listDirectory (xftpServerFiles ps)) []
  forM_ (zip [cath, dan] counts) $ \(c, n) -> labelled 74 (query_' c "SELECT COUNT(1) FROM chat_items") n

-- | E9h8 (E9h6's open question 4): a received file that a device knows only from the history of another device is
-- offered, and the tap on it (/freceive, what the apps send) gets it from the device that has it. The first device
-- is alone in the profile and downloads two files of cath (350): fA, then 35 messages, then fB. The second device
-- joins: fB comes with the copy of the profile (its last 30 messages), fA with a page of the history. On the second
-- device each has a record of its file that the apps show as a file to download: offered (rcv_invitation), and the
-- item as the apps get it has the file with the name and the size that the history gave, by XFTP (351 for fB, 352
-- for fA); nothing was asked for yet (353). /freceive of fA asks the first device (354: the answer is that of
-- /_device file, "asking, device <id>"), which uploads the file again: the second device has it with its content,
-- from that device ("downloading, device <id>", then "completed receiving file"; 355), and nothing of the request or
-- the upload is left (356). The same for fB (357-359). cath got nothing new (360). E9h8b: the file that came is the
-- record that the user tapped, with its id (the apps wait for that id to open the file when it arrives): 361 for fA,
-- 362 for fB.
testDeviceFileFromHistory :: HasCallStack => TestParams -> IO ()
testDeviceFileFromHistory ps = withXFTPServer ps $ flip (withDevicesK 1 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile] withCath) ps $ \Devs {dev} os -> do
  let cath = head os
  src <- B.readFile "./tests/fixtures/test.pdf"
  d1 <- dev 1
  d2 <- dev 2
  forM_ (zip [1 :: Int ..] [d1, d2, cath]) $ \(i, cc) -> do
    createDirectoryIfMissing True (h3Folder ps i)
    cc `send` ("/_files_folder " <> h3Folder ps i)
  B.writeFile (h3Folder ps 3 </> "test.pdf") src
  withoutHistorySync d2 $ do
    h3SendFile cath "fA"
    labelledFor 60 350 (h3FileState d1 "fA") ["rcv_complete"]
    forM_ [1 .. 35 :: Int] $ \i -> d1 `send` ("@cath h8-" <> show i)
    labelledFor 120 350 (rcvd cath "h8-35") [Only 1]
    h3SendFile cath "fB"
    labelledFor 60 350 (h3FileState d1 "fB") ["rcv_complete"]
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 350 (activeDevices d) [Only 1]
    -- the copy of the profile has fB, not fA
    labelledFor 60 351 (rcvd d2 "fB") [Only 1]
    labelled 351 (rcvd d2 "fA") [Only 0]
    labelled 351 (h3FileState d2 "fB") ["rcv_invitation"]
    labelled 351 (h8NotOffered d2 "fB" (B.length src)) []
    d2 `send` "/device history @cath"
    labelledFor 60 352 (rcvd d2 "fA") [Only 1]
    labelledFor 30 352 (h3FileState d2 "fA") ["rcv_invitation"]
    labelled 352 (h8NotOffered d2 "fA" (B.length src)) []
    labelled 353 (h3Req d2) []
    cathItems <- query_' cath "SELECT COUNT(1) FROM chat_items"
    d1Id <- h3DeviceId d2 d1
    forM_ [(354, "fA"), (357, "fB")] $ \(k, t) -> do
      [Only iId] <- withCCTransaction d2 (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [Only Int]
      fId <- h4FileId d2 t
      void $ allLines d2
      d2 `send` ("/freceive " <> show fId)
      -- all lines since the command (one read can hold several of them)
      seen <- newIORef []
      let linesSeen = allLines d2 >>= \ls -> modifyIORef seen (<> ls) >> readIORef seen
          itemLine st = "file of item " <> show iId <> ": " <> st <> ", device " <> show d1Id
          fileLines = filter (\l -> ("file of item " <> show iId <> ": ") `isPrefixOf` l || "completed receiving file " `isPrefixOf` l) <$> linesSeen
      -- the answer of /freceive is that of /_device file: the first device is asked
      labelledClock 30 k (take 1 <$> fileLines) [itemLine "asking"]
        `onException` (readIORef seen >>= \ls -> h8Diag d2 fId ls >> h3FileDiag [d1, d2])
      labelledFor 90 (k + 1) (h3FileState d2 t) ["rcv_complete"] `onException` h3FileDiag [d1, d2]
      labelled (k + 1) (h3Content ps 2 d2 t) (Just src)
      -- the file comes from the first device, as the record that the user tapped (E9h8b)
      fId' <- h4FileId d2 t
      labelled (if k == 354 then 361 else 362) (pure fId') fId
      labelledClock 30 (k + 1) fileLines [itemLine "asking", itemLine "downloading", "completed receiving file " <> show fId <> " (test.pdf) from cath"]
      labelledFor 60 (k + 2) (h3Req d2) []
      labelledFor 60 (k + 2) (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
    labelled 360 (query_' cath "SELECT COUNT(1) FROM chat_items") cathItems

-- | E9h8b (follow-up 1 of E9h8): a file that the user sent from another device, of a message that a device knows only
-- from the history, is shown as a file on another device, and the tap on it (/freceive) gets it from the device that
-- has it. The first device is alone in the profile and sends two files to cath (370): sA, then 35 messages, then sB.
-- The second device joins with the sync of the history off: sB comes with the copy of the profile (371), sA with a page
-- of the history (372). On the second device each sent message has one record of its file, in the status
-- snd_other_device, and the item as the apps get it (its JSON) has the file with the name and the size that the history
-- gave, in that status (read as "invalid" with its text, the status that the apps show as on another device); nothing
-- was asked for yet (373). /freceive of sA asks the first device (374: "asking, device <id>"); the second device has the
-- file as the sent file of its message, complete with its content, in one record (375: the record of the history was
-- replaced), with nothing in device_files (375); the lines were those of the request (375), and nothing of the request
-- or the upload is left (376). The same for sB (377-379). cath got nothing new (380).
testDeviceSentFileFromHistory :: HasCallStack => TestParams -> IO ()
testDeviceSentFileFromHistory ps = withXFTPServer ps $ flip (withDevicesK 1 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile] withCath) ps $ \Devs {dev} os -> do
  let cath = head os
  src <- B.readFile "./tests/fixtures/test.pdf"
  d1 <- dev 1
  d2 <- dev 2
  forM_ (zip [1 :: Int ..] [d1, d2, cath]) $ \(i, cc) -> do
    createDirectoryIfMissing True (h3Folder ps i)
    cc `send` ("/_files_folder " <> h3Folder ps i)
  B.writeFile (h3Folder ps 1 </> "test.pdf") src
  [Only ctId] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
  let sendFile t = d1 `send` ("/_send @" <> show ctId <> " json [{\"filePath\": \"test.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"" <> t <> "\"}}]")
  withoutHistorySync d2 $ do
    sendFile "sA"
    labelledFor 60 370 (deviceSentFileState (h3Folder ps 1) d1 "sA") [("snd_complete", Just (digestB src))]
    labelledFor 60 370 (rcvd cath "sA") [Only 1]
    forM_ [1 .. 35 :: Int] $ \i -> d1 `send` ("@cath h8b-" <> show i)
    labelledFor 120 370 (rcvd cath "h8b-35") [Only 1]
    sendFile "sB"
    labelledFor 60 370 (deviceSentFileState (h3Folder ps 1) d1 "sB") [("snd_complete", Just (digestB src))]
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 370 (activeDevices d) [Only 1]
    -- the copy of the profile has sB, not sA
    labelledFor 60 371 (sent d2 "sB") [Only 1]
    labelled 371 (sent d2 "sA") [Only 0]
    labelled 371 (h3FileState d2 "sB") ["snd_other_device"]
    labelled 371 (h8bNotShown d2 "sB" (B.length src)) []
    d2 `send` "/device history @cath"
    labelledFor 60 372 (sent d2 "sA") [Only 1]
    labelledFor 30 372 (h3FileState d2 "sA") ["snd_other_device"]
    labelled 372 (h8bNotShown d2 "sA" (B.length src)) []
    labelled 373 (h3Req d2) []
    cathItems <- query_' cath "SELECT COUNT(1) FROM chat_items"
    d1Id <- h3DeviceId d2 d1
    forM_ [(374, "sA"), (377, "sB")] $ \(k, t) -> do
      [Only iId] <- withCCTransaction d2 (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [Only Int]
      fId <- h4FileId d2 t
      void $ allLines d2
      d2 `send` ("/freceive " <> show fId)
      seen <- newIORef []
      let linesSeen = allLines d2 >>= \ls -> modifyIORef seen (<> ls) >> readIORef seen
          itemLine st = "file of item " <> show iId <> ": " <> st <> ", device " <> show d1Id
          fileLines = filter (\l -> ("file of item " <> show iId <> ": ") `isPrefixOf` l || "receiving" `isInfixOf` l) <$> linesSeen
      labelledClock 30 k (take 1 <$> fileLines) [itemLine "asking"]
        `onException` (readIORef seen >>= \ls -> h8Diag d2 fId ls >> h3FileDiag [d1, d2])
      -- the one record of the file of the message is the sent file, complete with its content
      labelledFor 90 (k + 1) (deviceSentFileState (h3Folder ps 2) d2 t) [("snd_complete", Just (digestB src))] `onException` h3FileDiag [d1, d2]
      labelledFor 30 (k + 1) (query_' d2 "SELECT COUNT(1) FROM device_files") [Only 0]
      labelledClock 30 (k + 1) fileLines [itemLine "asking", itemLine "downloading"]
      labelledFor 60 (k + 2) (h3Req d2) []
      labelledFor 60 (k + 2) (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
    labelled 380 (query_' cath "SELECT COUNT(1) FROM chat_items") cathItems

-- | E9h8c: the media of a message that a device has without any record of its file is got from another device when the
-- user taps it (the apps send /_device file for it). Earlier builds gave no files with the copy of the profile and the
-- pages of the history (E9h8 and E9h8b make the records only for what comes now), and a download of a file that the
-- user sent from another device that never ended leaves the item without a record too; the desktop of Kacper had such
-- items and a tap did nothing. The first device is alone: cath sends fA (downloaded), the first device sends sA (390).
-- The second device joins with the sync of the history off, and the copy of the profile gives both; their records
-- (E9h8, E9h8b) and device_history_files are deleted, the state that an earlier build left (390). Each item then has
-- no file, also as the apps get it (no file name in its JSON; 391). /_device file for fA asks the first device (392:
-- "asking, device <id>"); the file is the received file of the item, complete with its content (393), and nothing of
-- the request or the upload is left (394). For sA: asking (395), the sent file of its message, complete with its
-- content, with device_files empty (396), nothing left (397). cath got nothing new (398).
testDeviceFileNoRecord :: HasCallStack => TestParams -> IO ()
testDeviceFileNoRecord ps = withXFTPServer ps $ flip (withDevicesK 1 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile] withCath) ps $ \Devs {dev} os -> do
  let cath = head os
  src <- B.readFile "./tests/fixtures/test.pdf"
  d1 <- dev 1
  d2 <- dev 2
  forM_ (zip [1 :: Int ..] [d1, d2, cath]) $ \(i, cc) -> do
    createDirectoryIfMissing True (h3Folder ps i)
    cc `send` ("/_files_folder " <> h3Folder ps i)
  B.writeFile (h3Folder ps 1 </> "test.pdf") src
  B.writeFile (h3Folder ps 3 </> "test.pdf") src
  [Only ctId1] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
  withoutHistorySync d2 $ do
    h3SendFile cath "fA"
    labelledFor 60 390 (h3FileState d1 "fA") ["rcv_complete"]
    d1 `send` ("/_send @" <> show ctId1 <> " json [{\"filePath\": \"test.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"sA\"}}]")
    labelledFor 60 390 (deviceSentFileState (h3Folder ps 1) d1 "sA") [("snd_complete", Just (digestB src))]
    labelledFor 60 390 (rcvd cath "sA") [Only 1]
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 390 (activeDevices d) [Only 1]
    labelledFor 60 390 (rcvd d2 "fA") [Only 1]
    labelledFor 60 390 (sent d2 "sA") [Only 1]
    labelledFor 30 390 (h3FileState d2 "fA") ["rcv_invitation"]
    labelledFor 30 390 (h3FileState d2 "sA") ["snd_other_device"]
    -- the state of an earlier build: the items without a record of their files
    withCCTransaction d2 $ \db -> do
      let items = "(SELECT chat_item_id FROM chat_items WHERE item_text IN ('fA', 'sA'))"
      DB.execute_ db $ "DELETE FROM rcv_files WHERE file_id IN (SELECT file_id FROM files WHERE chat_item_id IN " <> items <> ")"
      DB.execute_ db $ "DELETE FROM files WHERE chat_item_id IN " <> items
      DB.execute_ db $ "DELETE FROM device_history_files WHERE chat_item_id IN " <> items
    [Only ctId2] <- query_' d2 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
    forM_ ["fA", "sA"] $ \t -> do
      labelled 391 (h3FileState d2 t) []
      labelled 391 (h8cItemHasFile d2 t) False
    labelled 391 (h3Req d2) []
    cathItems <- query_' cath "SELECT COUNT(1) FROM chat_items"
    d1Id <- h3DeviceId d2 d1
    forM_ [(392, "fA"), (395, "sA")] $ \(k, t) -> do
      [Only iId] <- withCCTransaction d2 (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [Only Int]
      void $ allLines d2
      -- what the apps send for a tap on the media of such an item (E9h8c)
      d2 `send` ("/_device file @" <> show ctId2 <> " " <> show iId)
      seen <- newIORef []
      let linesSeen = allLines d2 >>= \ls -> modifyIORef seen (<> ls) >> readIORef seen
          itemLine st = "file of item " <> show iId <> ": " <> st <> ", device " <> show d1Id
          fileLines = filter (("file of item " <> show iId <> ": ") `isPrefixOf`) <$> linesSeen
      labelledClock 30 k (take 1 <$> fileLines) [itemLine "asking"] `onException` h3FileDiag [d1, d2]
      if t == "fA"
        then do
          labelledFor 90 (k + 1) (h3FileState d2 t) ["rcv_complete"] `onException` h3FileDiag [d1, d2]
          labelled (k + 1) (h3Content ps 2 d2 t) (Just src)
        else do
          labelledFor 90 (k + 1) (deviceSentFileState (h3Folder ps 2) d2 t) [("snd_complete", Just (digestB src))] `onException` h3FileDiag [d1, d2]
          labelledFor 30 (k + 1) (query_' d2 "SELECT COUNT(1) FROM device_files") [Only 0]
      labelledFor 60 (k + 2) (h3Req d2) []
      labelledFor 60 (k + 2) (query_' d1 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
    labelled 398 (query_' cath "SELECT COUNT(1) FROM chat_items") cathItems

-- | E9h8c: whether the item with the text has a file as the apps get it (its JSON has a file name).
h8cItemHasFile :: TestCC -> String -> IO Bool
h8cItemHasFile cc t = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT user_id, contact_id, chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [(Int64, Int64, Int64)]
  case rows of
    [(uId, ctId, iId)] ->
      withCCTransaction cc (\db -> runExceptT $ getUser db uId >>= \user -> getDirectChatItem db user ctId iId) >>= \case
        Right (CChatItem _ ci) -> pure $ "\"fileName\"" `B.isInfixOf` LB.toStrict (J.encode ci)
        Left e -> error $ "the item " <> t <> ": " <> show e
    _ -> error $ "items with the text " <> t <> ": " <> show rows

-- | E9h8b: what the item of the sent message with the text lacks, as the apps get it (its JSON), to be shown as a file
-- on another device: the file with its name and size, in the status snd_other_device (read as "invalid" with that
-- text), by XFTP. [] when it has all of it.
-- The user is the one of the item, as the database has it (the current user of the client can be a record from before
-- the copy of the profile). An item that cannot be read is a failed check (its error is in the list), not an exception.
h8bNotShown :: TestCC -> String -> Int -> IO [B.ByteString]
h8bNotShown cc t size = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT user_id, contact_id, chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [(Int64, Int64, Int64)]
  case rows of
    [(uId, ctId, iId)] -> do
      withCCTransaction cc (\db -> runExceptT $ getUser db uId >>= \user -> getDirectChatItem db user ctId iId) >>= \case
        Right (CChatItem _ ci) -> do
          let j = LB.toStrict $ J.encode ci
          pure $ filter (not . (`B.isInfixOf` j)) ["\"fileName\":\"test.pdf\"", "\"fileSize\":" <> B.pack (show size), "\"type\":\"invalid\"", "\"text\":\"snd_other_device\"", "\"fileProtocol\":\"xftp\""]
        Left e -> pure ["the item is not read: " <> B.pack (show e)]
    _ -> pure ["items with the text: " <> B.pack (show rows)]

-- | E9h8, for check 354/357: the lines that the device showed after /freceive, what the record of the file, its
-- description and device_history_files say (the conditions of getHistoryRcvFile), and the users with their flags.
h8Diag :: TestCC -> Int -> [String] -> IO ()
h8Diag cc fId ls = handle (\e -> putStrLn ("DIAG e9h8 not read: " <> show (e :: SomeException))) $ do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT f.user_id, f.chat_item_id, f.ci_file_status, COALESCE(f.cancelled, 0), r.file_descr_id, d.file_descr_part_no, length(d.file_descr_text), (SELECT COUNT(1) FROM device_history_files h WHERE h.chat_item_id = f.chat_item_id) FROM files f LEFT JOIN rcv_files r ON r.file_id = f.file_id LEFT JOIN xftp_file_descriptions d ON d.file_descr_id = r.file_descr_id WHERE f.file_id = ?" (Only fId)) :: IO [(Int, Maybe Int, Maybe String, Int, Maybe Int, Maybe Int, Maybe Int, Int)]
  users <- withCCTransaction cc (`DB.query_` "SELECT user_id, local_display_name, active_user, show_ntfs, view_pwd_hash IS NOT NULL FROM users") :: IO [(Int, String, Int, Int, Int)]
  putStrLn $ "DIAG e9h8 file " <> show fId <> " (user, item, status, cancelled, descr id, part, text length, history rows) " <> show rows <> ", users (id, name, active, ntfs, hidden) " <> show users <> ", lines " <> show (map (take 200) ls)

-- | E9h8: what the item of the received message with the text lacks, as the apps get it (its JSON), to be shown as a
-- file to download: the file with its name and size, offered (rcvInvitation), by XFTP. [] when it has all of it.
h8NotOffered :: TestCC -> String -> Int -> IO [B.ByteString]
h8NotOffered cc t size = do
  user <- readTVarIO (currentUser $ chatController cc) >>= maybe (error "no current user") pure
  [(ctId, iId)] <- withCCTransaction cc (\db -> DB.query db "SELECT contact_id, chat_item_id FROM chat_items WHERE item_text = ?" (Only t)) :: IO [(Int64, Int64)]
  withCCTransaction cc (\db -> runExceptT $ getDirectChatItem db user ctId iId) >>= \case
    Right (CChatItem _ ci) -> do
      let j = LB.toStrict $ J.encode ci
      pure $ filter (not . (`B.isInfixOf` j)) ["\"fileName\":\"test.pdf\"", "\"fileSize\":" <> B.pack (show size), "\"type\":\"rcvInvitation\"", "\"fileProtocol\":\"xftp\""]
    Left e -> error $ "the item " <> t <> ": " <> show e

-- | E9h5h: the second device downloads the file that the user sent from the first device (it is linked to its message
-- only through device_files while it downloads). The download ends in one transaction with the file as the file of
-- the message: a trigger on the second device records every state of its file rows, also the states inside a
-- transaction. The second device has the message as sent, with the file complete and its content (330); nothing
-- waits in device_files (331); the trigger saw the download of the file while it had no message (332: the test sees
-- what it checks); no state of the file was ever a complete received file (333); the file became complete as a sent
-- file together with its message (334); the second device showed no line of a received file (335).
testDeviceSentFileAttached :: HasCallStack => TestParams -> IO ()
testDeviceSentFileAttached ps = withXFTPServer ps $ flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev} os -> do
  let cath = head os
      src = groupTestContent "s-doc" 300000
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> do
    labelledFor 60 0 (activeDevices d) [Only 1]
    labelledFor 60 0 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  folders <- groupFileFolders ps [d1, d2, cath]
  B.writeFile (head folders </> "s-doc.bin") src
  historiesCopied [d1, d2]
  deviceWatchFileStates d2
  [Only ctId] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
  d1 `send` ("/_send @" <> show ctId <> " json [{\"filePath\": \"s-doc.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"s-doc\"}}]")
  labelledFor 120 330 (deviceSentFileState (folders !! 1) d2 "s-doc") [("snd_complete", Just (digestB src))]
  labelledFor 30 331 (query_' d2 "SELECT COUNT(1) FROM device_files") [Only 0]
  labelled 332 (query_' d2 "SELECT COUNT(1) > 0 FROM e9h5h_seen WHERE status LIKE 'rcv_transfer%' AND attached = 0 AND device_row = 1") [Only 1]
  labelled 333 (withCCTransaction d2 (`DB.query_` "SELECT file_id, status, attached, device_row FROM e9h5h_seen WHERE status LIKE 'rcv_complete%'")) ([] :: [(Int, String, Int, Int)])
  labelled 334 (query_' d2 "SELECT COUNT(1) > 0 FROM e9h5h_seen WHERE status = 'snd_complete' AND attached = 1") [Only 1]
  rcvLines <- filter ("receiving" `isInfixOf`) <$> allLines d2
  unless (null rcvLines) $ expectationFailure ("check 335: the second device showed a received file: " <> show rcvLines)

-- | E9h5h: the download of a file that the user sent from another device fails: no event of a received file without
-- an item, and the other device is still asked for the file (E9h6, H3). The second device is stopped while the first
-- one sends a file to cath; the file server loses the file (its chunks are removed) before the second device starts
-- again and gets the description, so its download fails with AUTH (RFERR). On the second device: the file of the
-- download failed while it had no message (340: the test sees what it checks); the first device was asked and the
-- message has the file as sent, complete with its content (341); no state of the file was a complete received file
-- (342); no line of a received file was shown, also not the error of a "standalone" file (343).
testDeviceSentFileFails :: HasCallStack => TestParams -> IO ()
testDeviceSentFileFails ps = withH4Devices (\Devs {dev, stopDev, startDev} cath -> do
  d1 <- dev 1
  d2 <- dev 2
  let src = groupTestContent "e-doc" 300000
  B.writeFile (h4Folder ps 1 </> "e-doc.bin") src
  deviceWatchFileStates d2
  stopDev 2
  [Only ctId] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
  d1 `send` ("/_send @" <> show ctId <> " json [{\"filePath\": \"e-doc.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"e-doc\"}}]")
  labelledFor 120 340 (deviceSentFileState (h4Folder ps 1) d1 "e-doc") [("snd_complete", Just (digestB src))]
  labelledFor 60 340 (rcvd cath "e-doc") [Only 1]
  h3RemoveChunks ps
  labelled 340 (listDirectory (xftpServerFiles ps)) []
  startDev 2
  d2' <- dev 2
  labelledFor 120 340 (query_' d2' "SELECT COUNT(1) > 0 FROM e9h5h_seen WHERE status LIKE 'rcv_error%' AND attached = 0 AND device_row = 1") [Only 1]
  labelledFor 180 341 (deviceSentFileState (h4Folder ps 2) d2' "e-doc") [("snd_complete", Just (digestB src))] `onException` h3FileDiag [d1, d2']
  labelled 342 (withCCTransaction d2' (`DB.query_` "SELECT file_id, status, attached, device_row FROM e9h5h_seen WHERE status LIKE 'rcv_complete%'")) ([] :: [(Int, String, Int, Int)])
  rcvLines <- filter ("receiving" `isInfixOf`) <$> allLines d2'
  unless (null rcvLines) $ expectationFailure ("check 343: the second device showed a received file: " <> show rcvLines)) ps

-- E9h5h: a table of the client that a trigger fills with every state of its file rows (also the states inside a
-- transaction): the status, whether the row has its item, and whether it has a device_files row
deviceWatchFileStates :: TestCC -> IO ()
deviceWatchFileStates cc = withCCTransaction cc $ \db -> do
  DB.execute_ db "CREATE TABLE e9h5h_seen (file_id INTEGER, status TEXT, attached INTEGER, device_row INTEGER)"
  DB.execute_ db "CREATE TRIGGER e9h5h_seen_insert AFTER INSERT ON files BEGIN INSERT INTO e9h5h_seen VALUES (NEW.file_id, NEW.ci_file_status, NEW.chat_item_id IS NOT NULL, EXISTS (SELECT 1 FROM device_files df WHERE df.file_id = NEW.file_id)); END"
  DB.execute_ db "CREATE TRIGGER e9h5h_seen_update AFTER UPDATE OF ci_file_status, chat_item_id ON files BEGIN INSERT INTO e9h5h_seen VALUES (NEW.file_id, NEW.ci_file_status, NEW.chat_item_id IS NOT NULL, EXISTS (SELECT 1 FROM device_files df WHERE df.file_id = NEW.file_id)); END"

-- the status of the file of the sent message with the text (to a contact), and the digest of its content when complete
deviceSentFileState :: FilePath -> TestCC -> String -> IO [(String, Maybe B.ByteString)]
deviceSentFileState folder cc text = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT f.ci_file_status, f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.contact_id IS NOT NULL AND i.item_sent = 1 AND i.item_text = ?" (Only text)) :: IO [(String, Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
  forM rows $ \(st, path_, key, nonce) -> do
    let s' = takeWhile (/= ' ') st
    c <- case path_ of
      Just path
        | s' == "snd_complete" -> either (const Nothing) (Just . digestB . LB.toStrict) <$> runExceptT (CF.readFile $ CryptoFile (folder </> path) (CFArgs <$> key <*> nonce))
      _ -> pure Nothing
    pure (s', c)

-- E9h7 (H4): the main device as the archive. Two devices of alice and cath, the file server of the test, a folder for
-- the files of each client in its options (the devices from 1, cath the third: a device that starts again has its
-- folder before it gets a message). No client downloads without asking by the setting of the tests
-- (autoAcceptFileSize 0): what the main device downloads, it downloads by its own rule.
withH4Devices :: HasCallStack => (HasCallStack => Devs -> TestCC -> IO ()) -> TestParams -> IO ()
withH4Devices test ps = do
  forM_ [1 .. 3 :: Int] $ createDirectoryIfMissing True . h4Folder ps
  withXFTPServer ps $
    bracket
      (mapM (\(p, i) -> createTestChat ps testCfg (optsOf i) (show i) False p) (zip (deviceProfiles 2 <> [cathProfile]) [1 :: Int ..]) >>= newIORef . map Just)
      (\ref -> readIORef ref >>= mapConcurrently_ (mapM_ (stopTestChat ps)))
      $ \ref -> do
        ccs <- catMaybes <$> readIORef ref
        let ds = take 2 ccs
            cath = ccs !! 2
            dev i = readIORef ref >>= maybe (error $ "device " <> show i <> " is stopped") pure . (!! (i - 1))
            setAt i v = modifyIORef ref $ \l -> take (i - 1) l <> [v] <> drop i l
            stopDev i = dev i >>= stopTestChat ps >> setAt i Nothing
            startDev i = readIORef ref >>= \l -> when (isNothing (l !! (i - 1))) $ startTestChat ps testCfg (optsOf i) (show i) >>= setAt i . Just
            devs = catMaybes . take 2 <$> readIORef ref
        withCath (head ds) [cath]
        pairDevices ds
        forM_ ds $ \d -> labelledFor 60 0 (activeDevices d) [Only 1]
        historiesCopied ds
        test Devs {dev, stopDev, startDev, devs} cath
        threadDelay 1000000
        readIORef ref >>= mapConcurrently_ drain . catMaybes
  where
    optsOf i = testOpts {markRead = False, autoAcceptFileSize = 0, optFilesFolder = Just (h4Folder ps i)}

h4Folder :: TestParams -> Int -> FilePath
h4Folder ps i = tmpFile ps ("e9h7_files_" <> show i)

-- the contact sends the file of its folder with the text
h4SendFile :: HasCallStack => TestCC -> String -> String -> IO ()
h4SendFile cath name t = do
  [Only aliceId] <- query_' cath "SELECT contact_id FROM contacts WHERE local_display_name = 'alice'"
  cath `send` ("/_send @" <> show aliceId <> " json [{\"filePath\": \"" <> name <> "\", \"msgContent\": {\"type\": \"file\", \"text\": \"" <> t <> "\"}}]")

-- | The status of the file of the message with the text (its first word), and the digest of its content when it is
-- complete (read from the folder of the client k).
h4FileState :: TestParams -> Int -> TestCC -> String -> IO [(String, Maybe B.ByteString)]
h4FileState ps k cc t = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT f.ci_file_status, f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_text = ?" (Only t)) :: IO [(String, Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
  forM rows $ \(st, path_, key, nonce) -> do
    let s' = takeWhile (/= ' ') st
    c <- case path_ of
      Just path
        | s' == "rcv_complete" -> either (const Nothing) (Just . digestB . LB.toStrict) <$> runExceptT (CF.readFile $ CryptoFile (h4Folder ps k </> path) (CFArgs <$> key <*> nonce))
      _ -> pure Nothing
    pure (s', c)

-- the id of the file of the message with the text
h4FileId :: HasCallStack => TestCC -> String -> IO Int
h4FileId cc t =
  withCCTransaction cc (\db -> DB.query db "SELECT f.file_id FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_text = ?" (Only t)) >>= \case
    [Only fId] -> pure fId
    r -> error $ "the file of " <> t <> ": " <> show (r :: [Only Int])

-- | As labelledFor, with the time by the clock: an action that reads the lines of a client (allLines) takes a second
-- or more, and labelledFor counts its tries of 100 ms (in c39c a failing check of lines ran into the time limit of
-- the test instead of naming its check).
labelledClock :: (HasCallStack, Eq a, Show a) => Int -> Int -> IO a -> a -> IO ()
labelledClock secs k action expected = do
  end <- addUTCTime (fromIntegral secs) <$> getCurrentTime
  let go = do
        r <- action
        now <- getCurrentTime
        if r == expected
          then pure ()
          else if now > end then expectationFailure ("check " <> show k <> ": expected " <> show expected <> ", got " <> show r) else threadDelay 100000 >> go
  go

-- what the device says of itself as the archive (/device archive)
h4Archive :: TestCC -> IO [String]
h4Archive cc = do
  cc `send` "/device archive"
  filter ("archive: " `isPrefixOf`) <$> allLines cc

h4ArchiveLine :: Bool -> Int -> Int -> Int -> String
h4ArchiveLine isMain limit notFetched expired =
  "archive: "
    <> (if isMain then "main device, files up to " <> show limit <> " bytes without asking" else "not the main device (limit " <> show limit <> " bytes on the main device)")
    <> ", not fetched: " <> show notFetched <> ", expired before any device fetched them: " <> show expired

-- the main device downloads no file without asking (a limit of 0 bytes), for the tests of media on demand (H3)
h4NoArchive :: HasCallStack => TestCC -> IO ()
h4NoArchive d1 = do
  d1 `send` "/device archive limit=0"
  labelledFor 30 0 (query_' d1 "SELECT archive_limit FROM device_archive") [Only 0]

-- | The main device downloads every file that it gets a description for, without asking: a file of 5 MB that the
-- contact sent to it (40), which the second device has offered as before (41); a file of 5 MB that the contact sent
-- while the second device had the conversation, which the second device offers (42) and the main device downloads
-- with the description that the second device gave it (43). The main device says that it is the archive and that it
-- fetched everything (44); the second device says that it is not the main device, and that it did not fetch the two
-- files (45).
testDeviceArchiveFiles :: HasCallStack => TestParams -> IO ()
testDeviceArchiveFiles ps = withH4Devices (\Devs {dev} cath -> do
  d1 <- dev 1
  d2 <- dev 2
  let a1 = groupTestContent "a1" 5242880
      a2 = groupTestContent "a2" 5242880
  B.writeFile (h4Folder ps 3 </> "a1.bin") a1
  B.writeFile (h4Folder ps 3 </> "a2.bin") a2
  h4SendFile cath "a1.bin" "a1"
  labelledFor 120 40 (h4FileState ps 1 d1 "a1") [("rcv_complete", Just (digestB a1))]
  labelledFor 60 41 (h3FileState d2 "a1") ["rcv_invitation"]
  d2 `send` "@cath take"
  labelledFor 60 42 (rcvd cath "take") [Only 1]
  labelledFor 60 42 (held d2) [Only 1]
  h4SendFile cath "a2.bin" "a2"
  labelledFor 60 42 (h3FileState d2 "a2") ["rcv_invitation"]
  labelledFor 120 43 (h4FileState ps 1 d1 "a2") [("rcv_complete", Just (digestB a2))]
  -- after the main device downloaded both: the second device still offers them
  labelled 42 (h3FileState d2 "a2") ["rcv_invitation"]
  labelled 41 (h3FileState d2 "a1") ["rcv_invitation"]
  labelledClock 30 44 (h4Archive d1) [h4ArchiveLine True 104857600 0 0]
  labelledClock 30 45 (h4Archive d2) [h4ArchiveLine False 104857600 2 0]) ps

-- | The limit of the main device, set by the command (1 MB here instead of the 100 MB of the apps, so that the test
-- moves no 100 MB), is kept (50). A file of 1.5 MB (the case of a file of 150 MB) is not downloaded: it is offered
-- (51); a file of 500 KB is downloaded (52); the main device counts the file that it did not fetch (53). The user asks
-- for the large file: it is downloaded (54), and no file is left that the main device did not fetch (55).
testDeviceArchiveLimit :: HasCallStack => TestParams -> IO ()
testDeviceArchiveLimit ps = withH4Devices (\Devs {dev} cath -> do
  d1 <- dev 1
  let big = groupTestContent "b1" 1572864
      small = groupTestContent "b2" 512000
  B.writeFile (h4Folder ps 3 </> "b1.bin") big
  B.writeFile (h4Folder ps 3 </> "b2.bin") small
  d1 `send` "/device archive limit=1048576"
  labelledFor 30 50 (query_' d1 "SELECT archive_limit FROM device_archive") [Only 1048576]
  labelledClock 30 50 (h4Archive d1) [h4ArchiveLine True 1048576 0 0]
  h4SendFile cath "b1.bin" "b1"
  h4SendFile cath "b2.bin" "b2"
  labelledFor 120 52 (h4FileState ps 1 d1 "b2") [("rcv_complete", Just (digestB small))]
  labelled 51 (h4FileState ps 1 d1 "b1") [("rcv_invitation", Nothing)]
  labelledClock 30 53 (h4Archive d1) [h4ArchiveLine True 1048576 1 0]
  fId <- h4FileId d1 "b1"
  d1 `send` ("/freceive " <> show fId)
  labelledFor 120 54 (h4FileState ps 1 d1 "b1") [("rcv_complete", Just (digestB big))]
  labelledClock 30 55 (h4Archive d1) [h4ArchiveLine True 1048576 0 0]) ps

-- | The main device is offline past the time the router keeps a file, while the second device has the conversation:
-- the contact sends two files; the user fetches the first one on the second device, nobody fetches the second one
-- (60). The router does not have them any more (61: the test removes its chunk files). The main device is back: it
-- gets the messages and the descriptions from the second device, its downloads fail with AUTH, and it asks the second
-- device. The first file comes from it with its content (62); the second one is on no device, and it is recorded as
-- expired before any device fetched it (63). The main device counts it (64); nothing of the request or the upload is
-- left (65); the contact got nothing (66).
testDeviceArchiveBackfill :: HasCallStack => TestParams -> IO ()
testDeviceArchiveBackfill ps = withH4Devices (\Devs {dev, stopDev, startDev} cath -> do
  d1 <- dev 1
  d2 <- dev 2
  let c1 = groupTestContent "c1" 300000
      c2 = groupTestContent "c2" 200000
  B.writeFile (h4Folder ps 3 </> "c1.bin") c1
  B.writeFile (h4Folder ps 3 </> "c2.bin") c2
  d2 `send` "@cath take"
  labelledFor 60 60 (rcvd cath "take") [Only 1]
  labelledFor 60 60 (held d2) [Only 1]
  d2Id <- h3DeviceId d1 d2
  stopDev 1
  h4SendFile cath "c1.bin" "c1"
  h4SendFile cath "c2.bin" "c2"
  labelledFor 60 60 (h3FileState d2 "c1") ["rcv_invitation"]
  labelledFor 60 60 (h3FileState d2 "c2") ["rcv_invitation"]
  fId <- h4FileId d2 "c1"
  d2 `send` ("/freceive " <> show fId)
  labelledFor 120 60 (h4FileState ps 2 d2 "c1") [("rcv_complete", Just (digestB c1))]
  labelled 60 (h3FileState d2 "c2") ["rcv_invitation"]
  h3RemoveChunks ps
  labelled 61 (listDirectory (xftpServerFiles ps)) []
  cathItems <- query_' cath "SELECT COUNT(1) FROM chat_items"
  startDev 1
  d1' <- dev 1
  labelledFor 120 62 (h4FileState ps 1 d1' "c1") [("rcv_complete", Just (digestB c1))]
  labelledFor 120 63 (h3Req d1') [("unavailable", 0, show d2Id <> ":notHere")]
  labelled 63 (h3FileState d1' "c2") ["rcv_error"]
  labelledClock 30 64 (h4Archive d1') [h4ArchiveLine True 104857600 1 1]
  labelledFor 60 65 (query_' d2 "SELECT COUNT(1) FROM device_file_uploads") [Only 0]
  labelledFor 60 65 (listDirectory (xftpServerFiles ps)) []
  labelled 66 (query_' cath "SELECT COUNT(1) FROM chat_items") cathItems) ps

-- a test with its own time limit, in seconds
longIt :: HasCallStack => Int -> String -> (TestParams -> Expectation) -> SpecWith TestParams
longIt secs name test = Hspec.it name $ \ps -> timeout (secs * 1000000) (test ps) >>= maybe (error $ "test timed out after " <> show secs <> " seconds") pure

-- the profiles that the devices start with: the first one is the profile that all devices get
deviceProfiles :: Int -> [Profile]
deviceProfiles n = aliceProfile : [mkProfile (T.pack $ "dev" <> show i) (T.pack $ "Device " <> show i) Nothing | i <- [2 .. n]]

-- | n devices with the profile of alice, and cath, a contact of alice.
-- The clients do not mark the messages as read when they show them (the terminal does it by default, on every
-- device at once, which no user does): a test reads the messages where it says so.
withDevices :: HasCallStack => Int -> (HasCallStack => [TestCC] -> TestCC -> IO ()) -> TestParams -> IO ()
withDevices n test = testChatN testCfg testOpts {markRead = False} (deviceProfiles n <> [cathProfile]) $ \ccs -> do
  let ds = take n ccs
      cath = ccs !! n
  connectUsers (head ds) cath
  pairDevices ds
  test ds cath
  threadDelay 1000000
  -- a device subscribes to a connection that it got a moment before the end: its line can come seconds later
  mapConcurrently_ drainQuiet ccs

-- the first device allows other devices and adds the other devices to its profile, one after another
pairDevices :: HasCallStack => [TestCC] -> IO ()
pairDevices ds = do
  let d1 = head ds
  d1 `send` "/device mode on"
  forM_ (zip [1 :: Int ..] (tail ds)) $ \(i, d) -> pairDevice d1 i d

-- the first device adds a device to its profile: its i-th other device
-- The main device adds one device at a time (E9m): the add is complete when the new device is connected to the
-- other devices and said that it takes part in the profile ("joined"; the main device makes it the main device only
-- after that), and the next device is added after that.
pairDevice :: HasCallStack => TestCC -> Int -> TestCC -> IO ()
pairDevice d1 i d = do
  pairDeviceNoWait d1 i d
  labelledFor 60 0 (pendingChanges d1) [Only 0]
  labelledFor 60 0 (joinPending d1) [Only 0]

-- as pairDevice, when a device of the profile is offline: the add is not complete until it is back, or the "ask"
-- of the main device to it aged
pairDeviceNoWait :: HasCallStack => TestCC -> Int -> TestCC -> IO ()
pairDeviceNoWait d1 i d = do
  d1 `send` "/device add"
  link <- linkOf d1
  joinDevice d1 i d link

-- the device uses the invitation of the first device, where it is the i-th other device, and both confirm
joinDevice :: HasCallStack => TestCC -> Int -> TestCC -> String -> IO ()
joinDevice d1 i d link = do
  d `send` ("/device connect " <> link)
  (code1, code2) <- concurrently (codeOf d1) (codeOf d)
  code1 `shouldBe` code2
  d1 `send` ("/device verify " <> show i <> " " <> code1)
  d `send` ("/device verify 1 " <> code2)
  lineWith d "contact(s) received from the device"
  d `send` "/user alice"

-- | The devices of a test that stops and starts them: the client of a device (by its number, from 1) is the one
-- that runs now.
data Devs = Devs {dev :: Int -> IO TestCC, stopDev :: Int -> IO (), startDev :: Int -> IO (), devs :: IO [TestCC]}

-- | As withDevices, with other clients than cath (`others`, after the devices), what the first device does with
-- them before it gets other devices (`setup`: contacts, groups), and devices that can be stopped and started.
withDevicesX :: HasCallStack => Int -> (ChatOpts -> ChatOpts) -> [Profile] -> (HasCallStack => TestCC -> [TestCC] -> IO ()) -> (HasCallStack => Devs -> [TestCC] -> IO ()) -> TestParams -> IO ()
withDevicesX n = withDevicesK n n

-- | As withDevicesX, with only the first k of the n devices in the profile at the start: the test adds the others.
withDevicesK :: HasCallStack => Int -> Int -> (ChatOpts -> ChatOpts) -> [Profile] -> (HasCallStack => TestCC -> [TestCC] -> IO ()) -> (HasCallStack => Devs -> [TestCC] -> IO ()) -> TestParams -> IO ()
withDevicesK = withDevicesC (const testCfg)

-- | As withDevicesK, with the configuration of each client by its number (the devices from 1, then the others).
withDevicesC :: HasCallStack => (Int -> ChatConfig) -> Int -> Int -> (ChatOpts -> ChatOpts) -> [Profile] -> (HasCallStack => TestCC -> [TestCC] -> IO ()) -> (HasCallStack => Devs -> [TestCC] -> IO ()) -> TestParams -> IO ()
withDevicesC cfgOf k n setOpts others setup test ps =
  bracket
    (mapM (\(p, i) -> createTestChat ps (cfgOf i) opts (show i) False p) (zip (deviceProfiles n <> others) [1 :: Int ..]) >>= newIORef . map Just)
    (\ref -> readIORef ref >>= mapConcurrently_ (mapM_ (stopTestChat ps)))
    $ \ref -> do
      ccs <- catMaybes <$> readIORef ref
      let ds = take n ccs
          os = drop n ccs
          dev i = readIORef ref >>= maybe (error $ "device " <> show i <> " is stopped") pure . (!! (i - 1))
          setAt i v = modifyIORef ref $ \l -> take (i - 1) l <> [v] <> drop i l
          stopDev i = dev i >>= stopTestChat ps >> setAt i Nothing
          -- a device that is not stopped stays as it is
          startDev i = readIORef ref >>= \l -> when (isNothing (l !! (i - 1))) $ startTestChat ps (cfgOf i) opts (show i) >>= setAt i . Just
          devs = catMaybes . take n <$> readIORef ref
      setup (head ds) os
      pairDevices (take k ds)
      test Devs {dev, stopDev, startDev, devs} os
      threadDelay 1000000
      readIORef ref >>= mapConcurrently_ drain . catMaybes
  where
    opts = setOpts testOpts {markRead = False}

-- | The window of numbered messages of these clients for the time of the action: a setting of each client, not of
-- the process (the tests beside this one keep their window), kept when the client is stopped and started.
-- The other settings of the devices are fields of the configuration of a client (withDevicesC).
withDeviceWindow :: [TestCC] -> Int -> IO a -> IO a
withDeviceWindow ccs k = bracket_ (set $ Just k) (set Nothing)
  where
    set v = forM_ ccs $ \cc -> setDeviceWindow (chatController cc) v

withCath :: HasCallStack => TestCC -> [TestCC] -> IO ()
withCath d1 os = connectUsers d1 (head os)

noErrors :: HasCallStack => [TestCC] -> IO ()
noErrors ccs = forM_ (zip [1 :: Int ..] ccs) $ \(i, cc) -> do
  errs <- filter (\l -> "error" `isInfixOf` l) <$> allLines cc
  unless (null errs) $ expectationFailure $ "client " <> show i <> " showed errors: " <> show (take 10 errs) <> " (" <> show (length errs) <> ")"

-- | A device is added to the profile while another device of the profile is offline: the device that was offline
-- learns of the new device when it comes back, and connects to it; all three have the conversation after that.
testDeviceAddedWhileOffline :: HasCallStack => TestParams -> IO ()
testDeviceAddedWhileOffline = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  stopDev 2
  pairDeviceNoWait d1 2 d3
  labelled 2 (activeDevices d1) [Only 2]
  -- E9m: the add is not complete while the new device is not connected to the second device (and the "ask" of the
  -- main device to the second device did not age: more than 30 seconds), and the main device adds no other device
  labelled 21 (pendingChanges d1) [Only 1]
  d1 `send` "/device add"
  lineWith d1 "is being added to the profile"
  labelled 22 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 2]
  threadDelay 3000000
  startDev 2
  d2 <- dev 2
  (forM_ [d1, d2, d3] $ \d -> labelledFor 90 3 (activeDevices d) [Only 2]) `onException` do
    forM_ (zip [1 :: Int ..] [d1, d2, d3]) $ \(j, d) -> do
      rows <- withCCTransaction d (`DB.query_` "SELECT device_id, device_status FROM devices") :: IO [(Int, String)]
      ls <- allLines d
      putStrLn $ "DIAG device " <> show j <> ": devices " <> show rows <> ", lines " <> show (drop (length ls - 12) ls)
  -- E9m: the add is complete now, and the new device got the list of the main device (nobody was removed)
  labelledFor 60 31 (pendingChanges d1) [Only 0]
  labelled 32 (query_' d3 "SELECT COUNT(1) FROM device_removed_uids") [Only 0]
  cath `send` "@alice to all three"
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 4 (rcvd d "to all three") [Only 1]
  forM_ (zip [1 :: Int ..] [d1, d2, d3]) $ \(i, d) -> do
    let t = "from device " <> show i
    d `send` ("@cath " <> t)
    labelledFor 60 5 (rcvd cath t) [Only 1]
    forM_ [d1, d2, d3] $ \d' -> labelledFor 60 6 (sent d' t) [Only 1]

-- | A device sends to a group while the device that has the connections of the group is offline: the message
-- waits on the device (it is shown, not sent, no error), and it is sent once when the other device is back and gives
-- the group. Before 2026-12-19 the send failed with "try again later" (the group tests lost messages).
testDeviceGroupWaits :: HasCallStack => TestParams -> IO ()
testDeviceGroupWaits = withDevicesC (const testCfg {deviceTakeWait = 20}) 2 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      dan = os !! 1
      t = "waits for the group"
  d2 <- dev 2
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only (2 :: Int)]
  do
    stopDev 1
    d2 `send` ("#team " <> t)
    labelled 2 (sent d2 t) [Only 1]
    threadDelay 3000000
    labelled 3 (rcvd cath t) [Only 0]
    startDev 1
    d1 <- dev 1
    forM_ [cath, dan] $ \c -> labelledFor 90 4 (rcvd c t) [Only 1]
    forM_ [d1, d2] $ \d -> labelledFor 60 5 (sent d t) [Only 1]
    -- a message after it goes without waiting, and after it
    d2 `send` "#team after the wait"
    forM_ [cath, dan] $ \c -> labelledFor 60 6 (rcvd c "after the wait") [Only 1]
    threadDelay 2000000
    forM_ [cath, dan] $ \c -> labelled 7 (rcvd c t) [Only 1]
    noErrors [d1, d2, cath, dan]

-- | Sends the command and waits until the device has one sent item with the text (the item of the message, or
-- the item that shows a message that waits): the seconds from the command to the item.
sendTimed :: HasCallStack => TestCC -> String -> String -> IO Double
sendTimed d cmd t = do
  t0 <- getCurrentTime
  d `send` cmd
  go (3000 :: Int)
  t1 <- getCurrentTime
  pure $ realToFrac $ diffUTCTime t1 t0
  where
    go left = do
      r <- sent d t
      if r == [Only 1]
        then pure ()
        else if left <= 0 then expectationFailure ("no item of \"" <> t <> "\" after a minute") else threadDelay 20000 >> go (left - 1)

-- the second device waits for the conversation as the apps do (1.5 seconds, 3 for a group) when it sends a message
-- that can wait; the other clients as the other tests (15 seconds)
shortWaitCfg :: Int -> ChatConfig
shortWaitCfg i = if i == 2 then testCfgSendWait 15 else testCfg

-- | E9o (Kacper, 2026-12-23, simplex-ux X11: the compose field was blocked for 15 seconds on a bad network). The
-- device with the conversation is offline. The send of the other device waits the short time (deviceSendWait, 1.5
-- seconds: not 0 and not the 15 seconds of the other commands), then the message is kept and shown; the next one
-- is kept after it. When the device with the conversation is back, each is sent once, in order.
-- The limits of the times are wide (the machine of the tests is loaded): the wait was made (1.4 s at least), and it
-- was not the long one (under 6 s). Other tests set deviceTakeWait of the process to 2 seconds for a while: to see
-- this test fail with the long wait, run it alone.
testDeviceSendShortWait :: HasCallStack => TestParams -> IO ()
testDeviceSendShortWait = withDevicesC shortWaitCfg 2 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  d1 `send` "@cath on the first"
  labelled 2 (rcvd cath "on the first") [Only 1]
  labelled 3 (sent d2 "on the first") [Only 1]
  labelled 4 (held d1) [Only 1]
  labelled 5 (held d2) [Only 0]
  stopDev 1
  secs1 <- sendTimed d2 "@cath short 1" "short 1"
  putStrLn $ "E9o measure: send with the other device offline, the item after " <> show secs1 <> " s"
  labelled 6 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 1]
  when (secs1 < 1.4) $ expectationFailure $ "check 7: the send did not wait for the conversation: " <> show secs1 <> " s"
  when (secs1 >= 6) $ expectationFailure $ "check 8: the send waited longer than the short wait: " <> show secs1 <> " s"
  -- the next message waits after the first, without a wait for the conversation
  secs2 <- sendTimed d2 "@cath short 2" "short 2"
  labelled 9 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 2]
  when (secs2 >= 6) $ expectationFailure $ "check 10: the second send waited: " <> show secs2 <> " s"
  threadDelay 2000000
  forM_ ["short 1", "short 2"] $ \t -> labelled 11 (rcvd cath t) [Only 0]
  startDev 1
  d1' <- dev 1
  (forM_ ["short 1", "short 2"] $ \t -> labelledFor 90 12 (rcvd cath t) [Only 1]) `onException` leaseDiag [d1', d2]
  labelled 13 (withCCTransaction cath (\db -> DB.query_ db "SELECT item_text FROM chat_items WHERE item_text LIKE 'short %' AND item_sent = 0 ORDER BY chat_item_id") :: IO [Only String]) [Only "short 1", Only "short 2"]
  labelledFor 60 14 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
  forM_ ["short 1", "short 2"] $ \t -> forM_ [d1', d2] $ \d -> labelledFor 60 15 (sent d t) [Only 1]
  labelledFor 60 16 (query_' d1' "SELECT COUNT(1) FROM device_pending_copies") [Only 0]
  -- once: nothing comes after it
  threadDelay 3000000
  forM_ ["short 1", "short 2"] $ \t -> labelled 17 (rcvd cath t) [Only 1]
  forM_ ["short 1", "short 2"] $ \t -> forM_ [d1', d2] $ \d -> labelled 18 (sent d t) [Only 1]
  noErrors [d1', d2, cath]

-- | As testDeviceSendShortWait, for a group (the wait of a group is two times the wait of a contact: 3 seconds, not
-- the 30 seconds of the other commands).
testDeviceGroupSendShortWait :: HasCallStack => TestParams -> IO ()
testDeviceGroupSendShortWait = withDevicesC shortWaitCfg 2 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      dan = os !! 1
      t = "short for the group"
  d2 <- dev 2
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only (2 :: Int)]
  stopDev 1
  secs1 <- sendTimed d2 ("#team " <> t) t
  putStrLn $ "E9o measure: group send with the other device offline, the item after " <> show secs1 <> " s"
  labelled 2 (query_' d2 "SELECT COUNT(1) FROM device_pending_group_sends") [Only 1]
  when (secs1 < 2.8) $ expectationFailure $ "check 3: the send did not wait for the group: " <> show secs1 <> " s"
  when (secs1 >= 12) $ expectationFailure $ "check 4: the send waited longer than the short wait: " <> show secs1 <> " s"
  threadDelay 2000000
  labelled 5 (rcvd cath t) [Only 0]
  startDev 1
  d1 <- dev 1
  (forM_ [cath, dan] $ \c -> labelledFor 90 6 (rcvd c t) [Only 1]) `onException` leaseDiag [d1, d2]
  labelledFor 60 7 (query_' d2 "SELECT COUNT(1) FROM device_pending_group_sends") [Only 0]
  forM_ [d1, d2] $ \d -> labelledFor 60 8 (sent d t) [Only 1]
  threadDelay 3000000
  forM_ [cath, dan] $ \c -> labelled 9 (rcvd c t) [Only 1]
  forM_ [d1, d2] $ \d -> labelled 10 (sent d t) [Only 1]
  noErrors [d1, d2, cath, dan]

-- | E9o: with the device that has the conversation online, a send on the other device takes the conversation and
-- sends, as before: no message waits, and the other device shows no copy of one. The two devices send in turn, so
-- every send takes the conversation from the other device. The wait is that of the tests (15 seconds), so the test
-- does not depend on the load of the machine; it prints the time of every take (the command, the grant on the device
-- that gave, the accept on the device that took: lease_log of the agents, UTC), which says how many of them the 1.5
-- seconds of the apps would have kept.
-- "No message ever waited": device_pending_sends counts its rows (AUTOINCREMENT), also the deleted ones.
testDeviceSendTakes :: HasCallStack => TestParams -> IO ()
testDeviceSendTakes = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  times <- forM [1 .. 6 :: Int] $ \i -> do
    let (d, other) = if odd i then (d2, d1) else (d1, d2)
        t = "take " <> show i
    labelled (10 + i) (held d) [Only 0]
    t0 <- getCurrentTime
    secs1 <- sendTimed d ("@cath " <> t) t
    labelledFor 60 (20 + i) (rcvd cath t) [Only 1]
    labelledFor 60 (30 + i) (sent other t) [Only 1]
    labelled (40 + i) (held d) [Only 1]
    labelled (50 + i) (held other) [Only 0]
    granted <- withCCAgentTransaction other (\db -> DB.query_ db "SELECT log_ts FROM lease_log WHERE log_event = 'granted' ORDER BY lease_log_id DESC LIMIT 1") :: IO [Only String]
    accepted <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT log_ts FROM lease_log WHERE log_event = 'accepted' ORDER BY lease_log_id DESC LIMIT 1") :: IO [Only String]
    putStrLn $ "E9o measure: take " <> show i <> ": command at " <> show t0 <> ", granted " <> show (map fromOnly granted) <> ", accepted " <> show (map fromOnly accepted) <> ", the sent item after " <> show secs1 <> " s"
    threadDelay 1000000
    pure secs1
  putStrLn $ "E9o measure: " <> show (length $ filter (>= 1.5) times) <> " of " <> show (length times) <> " sends took 1.5 s or more from the command to the sent item: " <> show times
  forM_ [d1, d2] $ \d -> do
    labelled 60 (query_' d "SELECT COALESCE((SELECT seq FROM sqlite_sequence WHERE name = 'device_pending_sends'), 0)") [Only 0]
    labelled 61 (query_' d "SELECT COUNT(1) FROM device_pending_copies") [Only 0]
    labelled 62 (query_' d "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE 'take %' AND item_sent = 1") [Only 6]
  labelled 63 (query_' cath "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE 'take %' AND item_sent = 0") [Only 6]
  noErrors [d1, d2, cath]

-- | A device is removed while a third device, which has the conversation, is offline: the device that is removed
-- is online and has no conversation, so it is removed; the conversation stays with the device that is offline.
testDeviceRemovedWhileOtherOffline :: HasCallStack => TestParams -> IO ()
testDeviceRemovedWhileOtherOffline = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  d3 `send` "@cath on the third"
  labelled 2 (rcvd cath "on the third") [Only 1]
  forM_ [d1, d2] $ \d -> labelled 3 (sent d "on the third") [Only 1]
  -- E9m: a device that is not the main device removes and forgets no device (here its devices 1, the main device,
  -- and 2, the third device)
  d2 `send` "/device remove 2"
  lineWith d2 "remove devices on the main device of the profile"
  d2 `send` "/device forget 1"
  lineWith d2 "remove devices on the main device of the profile"
  threadDelay 2000000
  forM_ [d1, d2, d3] $ \d -> labelled 31 (activeDevices d) [Only 2]
  uid2 <- ownDeviceUid d2
  stopDev 3
  d1 `send` "/device remove 1"
  (labelledFor 90 4 (activeDevices d1) [Only 1] >> labelledFor 30 5 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]) `onException` do
    forM_ (zip [1 :: Int ..] [d1, d2]) $ \(j, d) -> allLines d >>= \ls -> putStrLn ("DIAG device " <> show j <> " lines: " <> show (drop (length ls - 12) ls))
  startDev 3
  d3' <- dev 3
  labelledFor 90 6 (activeDevices d3') [Only 1]
  -- E9m: the device that was offline learns of the removal from the main device; both keep the uid of the removed
  -- device, and the removal is complete on the main device
  forM_ [d1, d3'] $ \d -> labelledFor 30 61 (removedDeviceUids d) uid2
  labelled 62 (pendingChanges d1) [Only 0]
  d1 `send` "@cath after the removal"
  labelledFor 60 7 (rcvd cath "after the removal") [Only 1]
  labelledFor 60 8 (sent d3' "after the removal") [Only 1]

-- | The user forgets a device that has the conversation and is offline (it is lost): the device that stays takes
-- the conversation without it, and sends and receives. The second profile check: with no device left, a
-- conversation that is not on this device is taken when the user sends.
testDeviceForget :: HasCallStack => TestParams -> IO ()
testDeviceForget = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  d2 `send` "@cath on the second"
  labelled 2 (rcvd cath "on the second") [Only 1]
  labelled 3 (sent d1 "on the second") [Only 1]
  labelled 4 (held d1) [Only 0]
  stopDev 2
  d1 `send` "/device forget 1"
  (do
    labelledFor 60 5 (held d1) [Only 1]
    d1 `send` "@cath after the second is gone"
    labelledFor 60 6 (rcvd cath "after the second is gone") [Only 1]
    cath `send` "@alice to the first"
    labelledFor 60 7 (rcvd d1 "to the first") [Only 1]
    d1 `send` "@cath and again"
    labelledFor 60 8 (rcvd cath "and again") [Only 1])
    `onException` do
      leaseDiag [d1]
      forM_ [("device 1", d1), ("cath", cath)] $ \(name, c) -> allLines c >>= \ls -> putStrLn ("DIAG " <> name <> " lines: " <> show (drop (length ls - 16) ls))

-- | The user forgets a device that has the conversation and is offline, and the device comes back (it was not lost)
-- and writes before it knows (E8, the check of e9a30). It must not break the conversation of the device that took
-- it: the notice of the takeover stops it before it sends, it leaves, and on that device the conversation is gone.
-- Before 2026-12-20 the device that forgot deleted its queue from the device at once, and took the conversation
-- without a notice: the device that came back took the conversation back (its grant did not arrive) and wrote on
-- the old keys.
testDeviceForgetReturns :: HasCallStack => TestParams -> IO ()
testDeviceForgetReturns = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  d2 `send` "@cath on the second"
  labelled 2 (rcvd cath "on the second") [Only 1]
  labelled 3 (held d1) [Only 0]
  stopDev 2
  d1 `send` "/device forget 1"
  (do
    labelledFor 90 4 (held d1) [Only 1]
    d1 `send` "@cath after the forget"
    labelledFor 60 5 (rcvd cath "after the forget") [Only 1]
    startDev 2
    d2' <- dev 2
    d2' `send` "@cath from the forgotten device"
    (`onException` (leaseDiag [d2'] >> allLines d2' >>= \ls -> putStrLn ("DIAG device 2 lines: " <> show (drop (length ls - 20) ls)))) $ do
      -- it left: no devices there, and its record is deleted on the device that forgot it
      labelledFor 90 6 (query_' d2' "SELECT COUNT(1) FROM devices") [Only 0]
      labelledFor 60 7 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]
      d2' `send` "@cath again from the forgotten device"
      threadDelay 5000000
      d1 `send` "@cath after the return"
      labelledFor 60 8 (rcvd cath "after the return") [Only 1]
      cath `send` "@alice to the first after the return"
      labelledFor 60 9 (rcvd d1 "to the first after the return") [Only 1]
      -- the contact got nothing on the old keys
      labelled 10 (query_' cath "SELECT COUNT(1) FROM chat_items WHERE item_content_tag = 'rcvDecryptionError'") [Only 0]
      labelled 11 (rcvd cath "again from the forgotten device") [Only 0]
      labelled 12 ((<= [Only 1]) <$> rcvd cath "from the forgotten device") True
      labelled 13 (held d1) [Only 1]
      labelled 14 (held d2') [Only 0])
    `onException` do
      leaseDiag [d1]
      forM_ [("device 1", d1), ("cath", cath)] $ \(name, c) -> allLines c >>= \ls -> putStrLn ("DIAG " <> name <> " lines: " <> show (drop (length ls - 16) ls))

-- | Three devices: the user forgets the third device on the second one while the third device, which has the
-- conversation, still runs, and at the same time removes the second device on the first one (E8, the check of
-- e9a30: a device that is removed while it takes a conversation by force, and a device that is forgotten while it
-- has it). The first device ends with the conversation, the contact gets no message on the old keys, and the
-- message that the third device writes then reaches the contact once at most.
testDeviceForgetWhileRemoved :: HasCallStack => TestParams -> IO ()
testDeviceForgetWhileRemoved = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  d3 `send` "@cath on the third"
  labelled 2 (rcvd cath "on the third") [Only 1]
  forM_ [d1, d2] $ \d -> labelled 3 (held d) [Only 0]
  -- the numbers of the devices on the devices that act: by their uids
  let ownUid d = withCCTransaction d (\db -> DB.query_ db "SELECT p.device_uid FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'") :: IO [Only String]
      idOn d u = withCCTransaction d (\db -> DB.query db "SELECT device_id FROM devices WHERE device_uid = ?" (Only u)) :: IO [Only Int]
  [Only u2] <- ownUid d2
  [Only u3] <- ownUid d3
  [Only i2] <- idOn d1 u2
  [Only i3] <- idOn d2 u3
  concurrently_ (d2 `send` ("/device forget " <> show i3)) (d1 `send` ("/device remove " <> show i2))
  d3 `send` "@cath from the third during it"
  -- Two outcomes: the second device forgot the third before it was removed (the first device takes the conversation,
  -- the third leaves), or it was removed first and the forget did not happen (the third stays with the first and
  -- keeps the conversation). Either way one device has the conversation, and nothing is lost or sent on old keys.
  (do
    labelledFor 120 5 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
    labelled 51 (held d2) [Only 0]
    forgotten <- fmap (== [Only 0]) $ do
      threadDelay 60000000
      query_' d3 "SELECT COUNT(1) FROM devices"
    let (holder, other) = if forgotten then (d1, d3) else (d3, d1)
    putStrLn $ "forget while removed: the third device was " <> (if forgotten then "forgotten" else "kept")
    -- E9m: only the main device removes and forgets: the second device, which is not the main device, forgot nothing
    labelled 54 (pure forgotten) False
    labelledFor 240 52 (held holder) [Only 1]
    labelled 53 (held other) [Only 0]
    labelledFor 120 7 (query_' d1 "SELECT COUNT(1) FROM devices") [Only (if forgotten then 0 else 1)]
    holder `send` "@cath after both"
    labelledFor 60 8 (rcvd cath "after both") [Only 1]
    cath `send` "@alice to the holder after both"
    labelledFor 60 9 (rcvd holder "to the holder after both") [Only 1]
    unless forgotten $ labelledFor 60 91 (rcvd d1 "to the holder after both") [Only 1]
    threadDelay 5000000
    labelled 10 (query_' cath "SELECT COUNT(1) FROM chat_items WHERE item_content_tag = 'rcvDecryptionError'") [Only 0]
    labelled 11 ((<= [Only 1]) <$> rcvd cath "from the third during it") True
    labelled 12 (held other) [Only 0])
    `onException` do
      leaseDiag [d1, d2, d3]
      forM_ (zip [1 :: Int ..] [d1, d2, d3, cath]) $ \(i, c) -> allLines c >>= \ls -> putStrLn ("DIAG client " <> show i <> " lines: " <> show (drop (length ls - 16) ls))

-- | A device with a message that waits for the conversation is removed while the device that has the conversation
-- is offline (Kacper, 2026-12-18): the request of the removed device is in the queue of the holder when it comes
-- back. The conversation must not go to the device that is gone: the device that stays gets it and sends.
testDeviceRemovedWithRequest :: HasCallStack => TestParams -> IO ()
testDeviceRemovedWithRequest = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  d3 `send` "@cath on the third"
  labelled 2 (rcvd cath "on the third") [Only 1]
  forM_ [d1, d2] $ \d -> labelled 3 (sent d "on the third") [Only 1]
  -- When the third device did not get the conversation in the time that a send waits for it, its message was shown
  -- here as a waiting one first. The device is stopped when the other devices know that it was sent (run n2-3: it was
  -- stopped between the message and that, and check 41 found the copy of this message beside the copy of the next
  -- one; it goes when the device is back).
  forM_ [d1, d2] $ \d -> labelled 32 (query_' d "SELECT COUNT(1) FROM device_pending_copies") [Only 0]
  stopDev 3
  d2 `send` "@cath waits on the second"
  labelledFor 40 4 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 1]
  -- the other device that is online shows the message that waits (Kacper's item 1 of 2026-12-18)
  labelledFor 30 41 (query_' d1 "SELECT COUNT(1) FROM device_pending_copies") [Only 1]
  labelled 42 (sent d1 "waits on the second") [Only 1]
  d1 `send` "/device remove 1"
  labelledFor 90 5 (activeDevices d1) [Only 1]
  labelledFor 30 6 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  startDev 3
  d3' <- dev 3
  threadDelay 5000000
  d1 `send` "@cath after the removal"
  (labelledFor 90 7 (rcvd cath "after the removal") [Only 1]) `onException` do
    leaseDiag [d1, d3']
    forM_ [("device 1", d1), ("device 3", d3')] $ \(name, c) -> allLines c >>= \ls -> putStrLn ("DIAG " <> name <> " lines: " <> show (drop (length ls - 14) ls))
  -- the message that waited on the removed device is not lost
  labelledFor 30 8 (rcvd cath "waits on the second") [Only 1]
  -- once, and the removed device does not keep it
  labelled 9 (sent d1 "waits on the second") [Only 1]
  labelled 10 (query_' d1 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
  labelled 11 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
  threadDelay 3000000
  labelled 12 (rcvd cath "waits on the second") [Only 1]

-- | Two devices and cath: the second device, which is not the main device, gives a conversation that it did not
-- use for 8 to 12 seconds back to the first one (R-IDLE in the core, E9i; in the apps it is 60 to 90 seconds).
withIdleDevices :: HasCallStack => (HasCallStack => Devs -> [TestCC] -> IO ()) -> TestParams -> IO ()
withIdleDevices = withDevicesC (\i -> if i == 2 then testCfgIdle 8 else testCfg) 2 2 id [cathProfile] withCath

-- the devices number and acknowledge for each other (the second device asks the main device with a numbered
-- message), and the second device knows that the first one is the main device
idleReady :: HasCallStack => TestCC -> TestCC -> IO ()
idleReady d1 d2 = do
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  labelledFor 30 2 (query_' d2 "SELECT COUNT(1) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice' AND p.main_device_id = 1") [Only 1]

-- | The laptop of Kacper kept the conversations in which he had written, and the phone, the main device, did not
-- have them when the laptop slept (2026-12-23, Vikunja #224). The second device takes the conversation with a send
-- and does nothing more: the conversation goes back to the main device by itself. Then the second device stops
-- without a word (no hand-back of a device that stops), and the main device sends at once: it has the
-- conversation, nothing waits and nothing is taken by force.
testDeviceIdleGives :: HasCallStack => TestParams -> IO ()
testDeviceIdleGives = withIdleDevices $ \Devs {dev, stopDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  idleReady d1 d2
  d2 `send` "@cath from the second"
  labelled 3 (rcvd cath "from the second") [Only 1]
  labelled 4 (held d2) [Only 1]
  labelled 5 (held d1) [Only 0]
  (`onException` (outboxDiag [d1, d2] >> leaseDiag [d1, d2])) $ do
    labelledFor 60 6 (held d1) [Only 1]
    labelled 7 (held d2) [Only 0]
    -- the main device receives for the conversation, and the second device gets the message from it
    cath `send` "@alice to the main device"
    labelled 8 (rcvd d1 "to the main device") [Only 1]
    labelled 9 (rcvd d2 "to the main device") [Only 1]
  stopDev 2
  d1 `send` "@cath from the main device"
  (`onException` leaseDiag [d1]) $ do
    labelledFor 15 10 (rcvd cath "from the main device") [Only 1]
    labelledFor 0 11 (query_' d1 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
    forcedN <- withCCAgentTransaction d1 (\db -> DB.query_ db "SELECT COUNT(1) FROM lease_log WHERE log_event IN ('forced', 'forcing')") :: IO [Only Int]
    forcedN `shouldBe` [Only 0]

-- | The user writes on the second device every 2 seconds for 20 seconds, more than the idle time: the conversation
-- stays there all that time (it is checked before every send), and goes back when the user stops.
testDeviceIdleUsed :: HasCallStack => TestParams -> IO ()
testDeviceIdleUsed = withIdleDevices $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  idleReady d1 d2
  d2 `send` "@cath used-0"
  labelled 3 (rcvd cath "used-0") [Only 1]
  labelled 4 (held d2) [Only 1]
  (`onException` (outboxDiag [d1, d2] >> leaseDiag [d1, d2])) $ do
    forM_ [1 .. 10 :: Int] $ \i -> do
      threadDelay 2000000
      labelledFor 0 5 (held d2) [Only 1]
      labelledFor 0 6 (held d1) [Only 0]
      d2 `send` ("@cath used-" <> show i)
    labelled 7 (rcvd cath "used-10") [Only 1]
    labelledFor 60 8 (held d1) [Only 1]
    labelled 9 (held d2) [Only 0]

-- | The main device is offline: a grant to it would leave the conversation with no device until it is back, and
-- the second device, which the user has, could not send or receive in it. The second device keeps the
-- conversation and uses it, and gives it when the main device is back and answers.
testDeviceIdleMainOffline :: HasCallStack => TestParams -> IO ()
testDeviceIdleMainOffline = withIdleDevices $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  idleReady d1 d2
  d2 `send` "@cath before"
  labelled 3 (rcvd cath "before") [Only 1]
  labelled 4 (held d2) [Only 1]
  labelled 4 (sent d1 "before") [Only 1]
  stopDev 1
  -- more than the idle time (12 seconds at most) and the time to ask the main device
  threadDelay 20000000
  (`onException` (outboxDiag [d2] >> leaseDiag [d2])) $ do
    labelledFor 0 5 (held d2) [Only 1]
    d2 `send` "@cath while the main device is offline"
    labelledFor 15 6 (rcvd cath "while the main device is offline") [Only 1]
    labelledFor 0 7 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
    cath `send` "@alice and back"
    labelled 8 (rcvd d2 "and back") [Only 1]
  startDev 1
  d1' <- dev 1
  (`onException` (outboxDiag [d1', d2] >> leaseDiag [d1', d2])) $ do
    labelledFor 90 9 (held d1') [Only 1]
    labelled 10 (held d2) [Only 0]
    labelledFor 30 11 (rcvd d1' "and back") [Only 1]
    d1' `send` "@cath from the main device"
    labelled 12 (rcvd cath "from the main device") [Only 1]

-- | E9xb (task 255): the idle rule with the cap of the default (no setting). The main device is away, and the second
-- device marks it because the first message that waits for it is old (made old by the test, as testDeviceOutboxOld
-- does). Its numbers look acknowledged then: the answer that the idle rule waits for (mainReachable) would seem to
-- come, and the conversation would go to a main device that is offline. The second device keeps it and uses it.
-- The main device is back: the second device resets it (it is not the main device: no copy), and gives the
-- conversation to it by the idle rule after that.
testDeviceIdleMainMarked :: HasCallStack => TestParams -> IO ()
testDeviceIdleMainMarked = withIdleDevices $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  idleReady d1 d2
  rebuildReady d1 d2
  d2 `send` "@cath before"
  labelled 3 (rcvd cath "before") [Only 1]
  labelled 4 (held d2) [Only 1]
  labelled 4 (sent d1 "before") [Only 1]
  stopDev 1
  threadDelay 1000000
  (`onException` (outboxDiag [d2] >> leaseDiag [d2])) $ do
    d2 `send` "@cath away-1"
    labelledFor 60 5 (rcvd cath "away-1") [Only 1]
    labelledFor 30 5 (map (\(Only w) -> w > 0) <$> query_' d2 "SELECT COUNT(1) FROM device_outbox") [True]
    labelled 5 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 0]
    withCCTransaction d2 (`DB.execute_` "UPDATE device_outbox SET created_at = '2020-01-01 00:00:00'")
    d2 `send` "@cath away-2"
    labelledFor 60 6 (rcvd cath "away-2") [Only 1]
    labelledFor 30 6 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    -- more than the idle time (12 seconds at most) and the time to ask the main device
    threadDelay 20000000
    labelledFor 0 7 (held d2) [Only 1]
    d2 `send` "@cath while the main device is marked"
    labelledFor 15 8 (rcvd cath "while the main device is marked") [Only 1]
  startDev 1
  d1' <- dev 1
  (`onException` (outboxDiag [d1', d2] >> leaseDiag [d1', d2])) $ do
    -- a reset without the copy, answered
    labelledFor 60 9 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
    labelledFor 120 10 (held d1') [Only 1]
    labelled 11 (held d2) [Only 0]
    d1' `send` "@cath from the main device"
    labelledFor 60 12 (rcvd cath "from the main device") [Only 1]

-- | E9g4 (Vikunja #229): a device that stops gave all its conversations to the main device at once, also when the
-- main device was offline. A grant is one message or more for each connection, in the queue of the connection to
-- the main device: 20 conversations do not fit the queue of the test router (16 messages; 128 on a real router),
-- the grants over it waited on the device that stopped, and their conversations were on no device until both
-- devices were online.
-- The second device has 20 conversations (the contacts are 20 users of one client) and gives them while the main
-- device is offline: it gives 3 (its deviceGiveMax here; 16 in the apps) and keeps 17, the router takes every
-- grant, and the second device sends in a conversation that it kept. The main device comes back and has the 3;
-- no conversation is on both devices. Then the second device gives the others (the main device answers), and
-- messages go both ways on the main device.
testDeviceGiveMainOffline :: HasCallStack => TestParams -> IO ()
testDeviceGiveMainOffline = withDevicesC (\i -> if i == 2 then testCfgGive giveMax else testCfg) 2 2 id [cathProfile] (manyContacts contacts) $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  idleReady d1 d2
  -- the user writes in every conversation on the second device: it has them all
  forM_ [1 .. contacts] $ \i -> do
    d2 `send` ("@u" <> show i <> " hi-" <> show i)
    labelledFor 90 3 (rcvd cath ("hi-" <> show i)) [Only 1]
  labelledFor 30 4 (length <$> heldConns d2) contacts
  labelledFor 30 4 (length <$> heldConns d1) 0
  -- the main device has all that the second device sent to it, and goes offline
  labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM device_outbox") [Only 0]
  stopDev 1
  threadDelay 1000000
  d2 `send` "/device give"
  (`onException` (outboxDiag [d2] >> leaseDiag [d2])) $ do
    -- it gives what it gives without an answer, and no more when the time to answer is over
    labelledFor 30 6 (length <$> heldConns d2) (contacts - giveMax)
    threadDelay 8000000
    labelledFor 0 7 (length <$> heldConns d2) (contacts - giveMax)
    -- the router took every grant: nothing waits on the second device for room in the queue of the main device
    labelledFor 20 8 (withCCAgentTransaction d2 (\db -> DB.query_ db "SELECT COUNT(1) FROM lease_grants") :: IO [Only Int]) [Only 0]
    labelledFor 20 9 (withCCAgentTransaction d2 (\db -> DB.query_ db "SELECT COUNT(1) FROM snd_message_deliveries WHERE failed = 0 AND conn_id IN (SELECT conn_id FROM device_conns)") :: IO [Only Int]) [Only 0]
    -- a conversation that stayed is used on the second device
    [Only kept] <- withCCTransaction d2 (\db -> DB.query_ db "SELECT ct.local_display_name FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id JOIN contacts ct ON ct.contact_id = c.contact_id WHERE l.held = 1 ORDER BY ct.contact_id LIMIT 1") :: IO [Only String]
    d2 `send` ("@" <> kept <> " kept on the second")
    labelledFor 30 10 (rcvd cath "kept on the second") [Only 1]
    labelledFor 0 11 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
  startDev 1
  d1' <- dev 1
  (`onException` (outboxDiag [d1', d2] >> leaseDiag [d1', d2])) $ do
    -- the main device has what was given to it, and every conversation is on one device
    labelledFor 90 12 (length <$> heldConns d1') giveMax
    h1 <- heldConns d1'
    h2 <- heldConns d2
    labelledFor 0 13 (pure (length h2, any (`elem` h2) h1)) (contacts - giveMax, False)
    -- the main device answers: the second device gives the others
    forM_ [1 .. 4 :: Int] $ \_ -> d2 `send` "/device give"
    labelledFor 120 14 (length <$> heldConns d1') contacts
    labelledFor 30 15 (length <$> heldConns d2) 0
    -- and the main device sends and receives
    d1' `send` "@u1 from the main device"
    labelledFor 60 16 (rcvd cath "from the main device") [Only 1]
    cath `send` "@alice to the main device"
    labelledFor 60 17 (rcvd d1' "to the main device") [Only 1]
    labelledFor 60 18 (rcvd d2 "to the main device") [Only 1]
    labelledFor 20 19 (query_' d1' "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
  where
    contacts = 20 :: Int
    giveMax = 3 :: Int

-- | E9g4, round 3: a device that stops gives for a time at most (15 s in the apps), and the rest stays on it. A
-- device that gives because the user made another device the main device does not stop: it gives all that it
-- has, also when that takes longer (the old main device of a large profile has every conversation).
-- The first device has 20 conversations, gives 3 before each answer of the other device (an answer takes a second
-- or more) and has 2 seconds as a device that stops. The user makes the second device the main device: it gets
-- all 20, and sends.
testDeviceGiveNewMain :: HasCallStack => TestParams -> IO ()
testDeviceGiveNewMain = withDevicesC (\i -> if i == 1 then testCfgGiveIn 3 2 else testCfg) 2 2 id [cathProfile] (manyContacts contacts) $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  idleReady d1 d2
  labelled 3 (length <$> heldConns d2) 0
  d1 `send` "/device main 1"
  (`onException` (outboxDiag [d1, d2] >> leaseDiag [d1, d2])) $ do
    labelledFor 120 4 (length <$> heldConns d2) contacts
    labelledFor 30 5 (length <$> heldConns d1) 0
    d2 `send` "@u1 from the new main device"
    labelledFor 60 6 (rcvd cath "from the new main device") [Only 1]
    labelledFor 20 7 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
  where
    contacts = 20 :: Int

-- the connections of contacts that the device has (as the agent told the chat)
heldConns :: TestCC -> IO [String]
heldConns cc = map fromOnly <$> (withCCTransaction cc (\db -> DB.query_ db "SELECT hex(l.agent_conn_id) FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id WHERE l.held = 1 AND c.contact_id IS NOT NULL ORDER BY 1") :: IO [Only String])

-- | The first device has n contacts before it gets other devices: n users of the other client, u1 to un, who
-- connect to its address. The last one is the active user of that client.
manyContacts :: HasCallStack => Int -> TestCC -> [TestCC] -> IO ()
manyContacts n d1 os = do
  let cath = head os
      ready cc = query_' cc "SELECT COUNT(1) FROM connections WHERE contact_id IS NOT NULL AND conn_status = 'ready'"
  d1 ##> "/ad"
  (shortLink, fullLink) <- getContactLinks d1 True
  let link = if null fullLink then shortLink else fullLink
  d1 `send` "/auto_accept on"
  forM_ [1 .. n] $ \i -> do
    cath `send` ("/create user u" <> show i)
    cath `send` ("/c " <> link)
    labelledFor 90 101 (ready d1) [Only i]
    labelledFor 90 102 (ready cath) [Only i]
  -- the lines of the address and of the contacts are not read as the link of a device later (linkOf)
  threadDelay 1000000
  drain d1

-- | A device is offline while the other devices have more for it than the window (a device that is offline for
-- long is the usual case): the other devices give the agent a window of messages and keep the rest, the device
-- gets all of it in order when it is back, and nothing waits then.
testDeviceAwayPastWindow :: HasCallStack => TestParams -> IO ()
testDeviceAwayPastWindow = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 40 :: Int
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  -- the devices number and acknowledge for each other
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  withDeviceWindow [d1, d2, d3] 8 $ awayPastWindow cath n d1 d2 d3 dev stopDev startDev
  where
    awayPastWindow cath n d1 d2 d3 dev stopDev startDev = do
      d1 `send` "@cath before"
      labelled 3 (rcvd cath "before") [Only 1]
      labelled 4 (sent d3 "before") [Only 1]
      stopDev 3
      forM_ [1 .. n] $ \i -> do
        d1 `send` ("@cath away-" <> show i)
        when (i `mod` 4 == 0) $ cath `send` ("@alice back-" <> show i)
      labelledFor 60 5 (rcvd cath ("away-" <> show n)) [Only 1]
      labelledFor 60 6 (sent d2 ("away-" <> show n)) [Only 1]
      -- a window is with the agent for the device that is offline, the rest waits; nothing waits for the other device
      labelledFor 30 7 (query_' d1 "SELECT COALESCE(MAX(c), 0) FROM (SELECT COUNT(1) c FROM device_outbox WHERE agent_msg_id IS NOT NULL GROUP BY device_id)") [Only 8]
      waiting <- query_' d1 "SELECT COUNT(1) FROM device_outbox"
      labelled 8 (pure $ map (\(Only w) -> w >= n) waiting) [True]
      labelled 9 (query_' d1 "SELECT COUNT(DISTINCT device_id) FROM device_outbox") [Only 1]
      startDev 3
      d3' <- dev 3
      (`onException` (outboxDiag [d1, d2, d3'] >> leaseDiag [d1, d2, d3'])) $ forM_ [1 .. n] $ \i -> do
        labelledFor 90 10 (sent d3' ("away-" <> show i)) [Only 1]
        when (i `mod` 4 == 0) $ labelledFor 90 11 (rcvd d3' ("back-" <> show i)) [Only 1]
      forM_ [d1, d2] $ \d -> labelledFor 60 12 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
      -- No bundle (see DeviceBundle) is made for the device that was back: fewer messages waited than a bundle is
      -- made for (deviceBundleAfter is a number of messages, not of the windows that this test made small).
      -- testDeviceBundleNoFileServer has a bundle that cannot be uploaded.
      forM_ [d1, d2] $ \d -> do
        labelledFor 60 15 (query_' d "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
        labelledFor 60 16 (query_' d "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle' AND COALESCE(cancelled, 0) = 0") [Only 0]
      -- and the device that was offline goes on
      d3' `send` "@cath after"
      labelledFor 60 13 (rcvd cath "after") [Only 1]
      labelledFor 60 14 (sent d1 "after") [Only 1]

-- History by request (E9h, H1). The first device has a conversation of n messages with the contact (every third
-- one from the contact, the others sent; one at a time, so their order is known) that the user read, before the
-- second device joins the profile: the second device has the last 30 of them. The texts, in their order.
historyChat :: HasCallStack => TestCC -> TestCC -> TestCC -> Int -> IO [String]
historyChat d1 d2 cath n = do
  forM_ [1 .. n] $ \i ->
    if i `mod` 3 == 0
      then cath `send` ("@alice c-" <> show i) >> labelledFor 60 101 (rcvd d1 ("c-" <> show i)) [Only 1]
      else d1 `send` ("@cath h-" <> show i) >> labelledFor 60 102 (rcvd cath ("h-" <> show i)) [Only 1]
  d1 `send` "/_read chat @2"
  labelled 103 (query_' d1 "SELECT COUNT(1) FROM chat_items WHERE item_status = 'rcv_new'") [Only 0]
  pairDevice d1 1 d2
  forM_ [d1, d2] $ \d -> labelledFor 30 104 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 105 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  labelledFor 60 106 (historyMsgs d2) [Only 30]
  pure [(if i `mod` 3 == 0 then "c-" else "h-") <> show i | i <- [1 .. n]]

-- The history is asked for with commands only: without the background copy on the device (when it joins).
withoutHistorySync :: TestCC -> IO a -> IO a
withoutHistorySync cc = bracket_ (setDeviceHistorySync (chatController cc) (Just 0)) (setDeviceHistorySync (chatController cc) Nothing)

-- the messages of historyChat that the device has
historyMsgs :: TestCC -> IO [Only Int]
historyMsgs cc = query_' cc "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE 'h-%' OR item_text LIKE 'c-%'"

-- in the order that the conversation shows them (the apps and getDirectChat read a conversation by created_at)
historyTexts :: TestCC -> IO [String]
historyTexts cc = map fromOnly <$> withCCTransaction cc (\db -> DB.query_ db "SELECT item_text FROM chat_items WHERE item_text LIKE 'h-%' OR item_text LIKE 'c-%' ORDER BY created_at, chat_item_id")

historyStatuses :: TestCC -> IO [(String, String)]
historyStatuses cc = withCCTransaction cc (\db -> DB.query_ db "SELECT item_text, item_status FROM chat_items WHERE item_text LIKE 'h-%' OR item_text LIKE 'c-%' ORDER BY created_at, chat_item_id")

-- the requests for a page that are not answered
historyWaiting :: TestCC -> IO [Only Int]
historyWaiting cc = query_' cc "SELECT COUNT(1) FROM device_history WHERE req_id IS NOT NULL"

-- the conversations that the device has the whole history of, as it knows
historyDone :: TestCC -> IO [Only Int]
historyDone cc = query_' cc "SELECT COUNT(1) FROM device_history WHERE complete = 1"

-- | A device that joined with the last 30 messages of a conversation of 75 asks for the older ones, 20 at a time:
-- it gets three pages (20, 20 and the first 5), has each message once, in the order and with the state (received
-- by the contact, read) that they have on the device that gave them, and knows that it has the whole conversation.
testDeviceHistoryPages :: HasCallStack => TestParams -> IO ()
testDeviceHistoryPages = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
      n = 75 :: Int
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    expected <- historyChat d1 d2 cath n
    let askPage k total = do
          d2 `send` "/device history @cath 20"
          labelledFor 60 k (historyMsgs d2) [Only total]
          labelledFor 60 (k + 1) (historyWaiting d2) [Only 0]
    askPage 1 50
    labelled 3 (historyDone d2) [Only 0]
    askPage 4 70
    askPage 6 75
    -- the device that gave the pages has nothing older, and there is no other device to ask
    labelledFor 60 8 (historyDone d2) [Only 1]
    labelled 9 (historyTexts d2) expected
    labelled 10 (historyTexts d1) expected
    labelledFor 60 11 ((==) <$> historyStatuses d1 <*> historyStatuses d2) True
    labelledFor 30 12 (query_' d2 "SELECT COUNT(1) FROM chat_items WHERE item_status = 'rcv_new'") [Only 0]
    -- a request after that asks no device
    d2 `send` "/device history @cath 20"
    threadDelay 1000000
    labelled 13 (historyWaiting d2) [Only 0]
    labelled 14 (historyMsgs d2) [Only n]
    -- the conversation goes on
    d2 `send` "@cath after"
    labelledFor 60 15 (rcvd cath "after") [Only 1]
    labelledFor 60 16 (sent d1 "after") [Only 1]

-- | The same page is asked twice while the device that has it is offline: it answers both requests when it is
-- back, and the device that asked has each message of the page once; the next request gets the page before it.
testDeviceHistoryTwice :: HasCallStack => TestParams -> IO ()
testDeviceHistoryTwice = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 50 :: Int
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    expected <- historyChat d1 d2 cath n
    forM_ [d1, d2] $ \d -> labelledFor 60 1 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    stopDev 1
    d2 `send` "/device history @cath 10"
    d2 `send` "/device history @cath 10"
    labelledFor 30 2 (map (\(Only w) -> w >= 2) <$> query_' d2 "SELECT COUNT(1) FROM device_outbox") [True]
    labelled 3 (historyMsgs d2) [Only 30]
    startDev 1
    d1' <- dev 1
    labelledFor 90 4 (historyMsgs d2) [Only 40]
    -- both answers came, and the second one is the answer that the device waited for
    labelledFor 60 5 (query_' d1' "SELECT COUNT(1) FROM device_outbox") [Only 0]
    labelledFor 60 6 (historyWaiting d2) [Only 0]
    labelled 7 (historyMsgs d2) [Only 40]
    labelled 8 (historyTexts d2) (drop 10 expected)
    d2 `send` "/device history @cath 10"
    labelledFor 60 9 (historyMsgs d2) [Only 50]
    labelled 10 (historyTexts d2) expected
    labelledFor 60 11 (historyDone d2) [Only 1]

-- | The device that has the whole conversation asks the device that joined with its last messages: that device has
-- nothing older, answers that it has no more and gives nothing. The device that asked knows that no device has
-- more, and asks no more.
testDeviceHistoryNoMore :: HasCallStack => TestParams -> IO ()
testDeviceHistoryNoMore = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
      n = 40 :: Int
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    expected <- historyChat d1 d2 cath n
    d1 `send` "/device history @cath"
    labelledFor 60 1 (historyDone d1) [Only 1]
    labelled 2 (historyWaiting d1) [Only 0]
    labelled 3 (historyTexts d1) expected
    labelled 4 (historyMsgs d2) [Only 30]
    forM_ [d1, d2] $ \d -> labelledFor 60 5 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    d1 `send` "/device history @cath"
    threadDelay 1000000
    forM_ [d1, d2] $ \d -> labelled 6 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    labelled 7 (historyDone d1) [Only 1]

-- | A device of a version before the history gets a request: it takes the message as every message that it does
-- not know (it acknowledges it and does nothing), the devices go on, and the request waits. The device here is of
-- this version and does with the history messages what such a device does (setDeviceHistoryOff): the test does
-- not run an earlier version. When it has the version with the history, a request that is repeated is answered.
testDeviceHistoryOldVersion :: HasCallStack => TestParams -> IO ()
testDeviceHistoryOldVersion = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
      n = 40 :: Int
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    expected <- historyChat d1 d2 cath n
    forM_ [d1, d2] $ \d -> labelledFor 60 1 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    setDeviceHistoryOff (chatController d1) True
    (`finally` setDeviceHistoryOff (chatController d1) False) $ do
      d2 `send` "/device history @cath 10"
      labelledFor 30 2 (historyWaiting d2) [Only 1]
      threadDelay 2000000
      -- the device acknowledged the request (nothing waits for it) and sent nothing
      forM_ [d1, d2] $ \d -> labelledFor 60 3 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
      labelled 4 (historyMsgs d2) [Only 30]
      labelled 5 (historyWaiting d2) [Only 1]
      d1 `send` "@cath after-1"
      labelledFor 60 6 (rcvd cath "after-1") [Only 1]
      labelledFor 60 7 (sent d2 "after-1") [Only 1]
      d2 `send` "@cath after-2"
      labelledFor 60 8 (rcvd cath "after-2") [Only 1]
      labelledFor 60 9 (sent d1 "after-2") [Only 1]
    d2 `send` "/device history @cath 10"
    labelledFor 60 10 (historyMsgs d2) [Only 40]
    labelled 11 (historyTexts d2) expected

-- The background copy of the history (E9h, H1b). The first device has three contacts and sent n messages to each
-- ("s1-1" .. to cath, "s2-" to dan, "s3-" to eve) before another device joins.
historySyncSetup :: HasCallStack => TestCC -> [TestCC] -> IO ()
historySyncSetup d1 os = forM_ (take 3 os) $ connectUsers d1

historySyncChats :: HasCallStack => TestCC -> [TestCC] -> Int -> IO ()
historySyncChats d1 os n =
  forM_ (zip3 [1 :: Int ..] ["cath", "dan", "eve"] os) $ \(c, name, o) -> do
    forM_ [1 .. n] $ \i -> d1 `send` ("@" <> name <> " s" <> show c <> "-" <> show i)
    labelledFor 120 (200 + c) (rcvd o ("s" <> show c <> "-" <> show n)) [Only 1]

-- the messages of the conversation c that the device has, and their texts in the order of the conversation
historySyncCount :: TestCC -> Int -> IO Int
historySyncCount cc c = do
  [Only k] <- withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE ?" (Only $ "s" <> show c <> "-%")
  pure k

historySyncTexts :: TestCC -> Int -> IO [String]
historySyncTexts cc c = map fromOnly <$> withCCTransaction cc (\db -> DB.query db "SELECT item_text FROM chat_items WHERE item_text LIKE ? ORDER BY created_at, chat_item_id" (Only $ "s" <> show c <> "-%"))

historySyncExpected :: Int -> Int -> [String]
historySyncExpected c n = ["s" <> show c <> "-" <> show i | i <- [1 .. n]]

-- the device has every conversation whole, each message once and in its order, and knows it
historySyncComplete :: HasCallStack => TestCC -> Int -> IO ()
historySyncComplete d n = do
  forM_ [1 .. 3] $ \c -> labelledFor 150 (210 + c) (historySyncCount d c) n
  forM_ [1 .. 3] $ \c -> labelled (220 + c) (historySyncTexts d c) (historySyncExpected c n)
  labelledFor 60 230 (historyDone d) [Only 3] `onException` do
    rows <- withCCTransaction d (\db -> DB.query_ db "SELECT c.local_display_name, c.is_user, h.complete, (SELECT COUNT(1) FROM connections n WHERE n.contact_id = c.contact_id) FROM device_history h JOIN contacts c ON c.contact_id = h.contact_id") :: IO [(String, Int, Int, Int)]
    putStrLn $ "DIAG history rows (contact, is the user, complete, connections): " <> show rows
  labelled 231 (historyWaiting d) [Only 0]

-- the settings of the background copy of a client, for the time of the test
withHistorySyncPage :: TestCC -> Int -> IO a -> IO a
withHistorySyncPage cc k = bracket_ (setDeviceHistorySyncPage (chatController cc) (Just k)) (setDeviceHistorySyncPage (chatController cc) Nothing)

-- | A device joins a profile with three conversations of 45 messages: it gets the last 30 of each with the copy
-- of the profile and the older ones in the background, 10 at a time, without a command. The device that has the
-- profile asks for nothing.
testDeviceHistorySync :: HasCallStack => TestParams -> IO ()
testDeviceHistorySync = withDevicesK 1 2 id [cathProfile, danProfile, eveProfile] historySyncSetup $ \Devs {dev} os -> do
  let n = 45 :: Int
  d1 <- dev 1
  d2 <- dev 2
  historySyncChats d1 os n
  withHistorySyncPage d2 10 $ do
    pairDevice d1 1 d2
    historySyncComplete d2 n
    labelled 1 (query_' d1 "SELECT COUNT(1) FROM device_history") [Only 0]
    forM_ [d1, d2] $ \d -> labelledFor 60 2 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    -- the conversations go on
    d2 `send` "@cath after"
    labelledFor 60 3 (rcvd (head os) "after") [Only 1]
    labelledFor 60 4 (sent d1 "after") [Only 1]

-- | The device that joined is stopped while the history is copied (three conversations of 100 messages, 5 at a
-- time), and started again: the copy goes on from where each conversation was, and ends.
testDeviceHistorySyncRestart :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncRestart = withDevicesK 1 2 id [cathProfile, danProfile, eveProfile] historySyncSetup $ \Devs {dev, stopDev, startDev} os -> do
  let n = 100 :: Int
      total d = sum <$> mapM (historySyncCount d) [1 .. 3]
  d1 <- dev 1
  d2 <- dev 2
  historySyncChats d1 os n
  withHistorySyncPage d2 5 $ do
    pairDevice d1 1 d2
    -- some pages came, and not all of them
    waitFor 60 (total d2) 120
    soFar <- total d2
    labelled 1 (pure $ soFar < 3 * n) True
    stopDev 2
    startDev 2
    d2' <- dev 2
    historySyncComplete d2' n

-- | The device that joined is restarted while no answer can come: the only other device did not answer the
-- requests (as a version before the history, it acknowledged them and sent nothing), so no end of a page comes
-- after the restart to make the device ask again. The copy goes on only because it is started when the chat starts.
testDeviceHistorySyncStart :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncStart = withDevicesK 1 2 id [cathProfile, danProfile, eveProfile] historySyncSetup $ \Devs {dev, stopDev, startDev} os -> do
  let n = 45 :: Int
  d1 <- dev 1
  d2 <- dev 2
  historySyncChats d1 os n
  setDeviceHistoryOff (chatController d1) True
  setDeviceHistoryWait (chatController d2) (Just 3)
  (`finally` (setDeviceHistoryOff (chatController d1) False >> setDeviceHistoryWait (chatController d2) Nothing)) $ do
    pairDevice d1 1 d2
    -- a request waited for its time and ended: the device is not asked for a while, and nothing waits
    labelledFor 30 1 (historyWaiting d2) [Only 1]
    labelledFor 30 2 (historyWaiting d2) [Only 0]
    forM_ [1 .. 3] $ \c -> labelled 3 (historySyncCount d2 c) 30
    forM_ [d1, d2] $ \d -> labelledFor 60 4 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    stopDev 2
    -- the other device answers from now on
    setDeviceHistoryOff (chatController d1) False
    startDev 2
    d2' <- dev 2
    historySyncComplete d2' n

-- | New messages are sent in a conversation while its history is copied to the device that joined: the device
-- has the old and the new messages once, the new ones after the old ones in the order they were sent.
testDeviceHistorySyncLive :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncLive = withDevicesK 1 2 id [cathProfile, danProfile, eveProfile] historySyncSetup $ \Devs {dev} os -> do
  let n = 100 :: Int
      k = 6 :: Int
      cathTexts d = map fromOnly <$> withCCTransaction d (\db -> DB.query_ db "SELECT item_text FROM chat_items WHERE item_text LIKE 's1-%' OR item_text LIKE 'live-%' ORDER BY created_at, chat_item_id") :: IO [String]
  d1 <- dev 1
  d2 <- dev 2
  historySyncChats d1 os n
  withHistorySyncPage d2 3 $ do
    pairDevice d1 1 d2
    -- the first new message comes to the device before the copy ended
    d1 `send` "@cath live-1"
    labelledFor 60 1 (sent d2 "live-1") [Only 1]
    copied <- sum <$> mapM (historySyncCount d2) [1 .. 3]
    labelled 3 (pure $ copied < 3 * n) True
    forM_ [2 .. k] $ \i -> do
      d1 `send` ("@cath live-" <> show i)
      labelledFor 60 2 (rcvd (head os) ("live-" <> show i)) [Only 1]
    labelledFor 60 2 (sent d2 ("live-" <> show k)) [Only 1]
    historySyncComplete d2 n
    labelled 4 (cathTexts d2) (historySyncExpected 1 n <> ["live-" <> show i | i <- [1 .. k]])

-- | The user asks for the older messages of a conversation (they scrolled back in it) while the history is copied:
-- the conversation that is the last one in the order of the copy is whole before the others are.
testDeviceHistorySyncAsked :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncAsked = withDevicesK 1 2 id [cathProfile, danProfile, eveProfile] historySyncSetup $ \Devs {dev} os -> do
  let n = 100 :: Int
  d1 <- dev 1
  d2 <- dev 2
  historySyncChats d1 os n
  withHistorySyncPage d2 3 $ do
    pairDevice d1 1 d2
    labelledFor 30 1 (query_' d2 "SELECT COUNT(1) FROM device_history") [Only 3]
    names <- map fromOnly <$> withCCTransaction d2 (\db -> DB.query_ db "SELECT c.local_display_name FROM device_history h JOIN contacts c ON c.contact_id = h.contact_id ORDER BY c.chat_ts DESC, h.contact_id DESC") :: IO [String]
    let lastName = last names
        c = maybe 0 id $ lookup lastName [("cath", 1 :: Int), ("dan", 2), ("eve", 3)]
    d2 `send` ("/device history @" <> lastName <> " 5")
    waitFor 120 (historySyncCount d2 c) n
    others <- sum <$> mapM (historySyncCount d2) (filter (/= c) [1 .. 3])
    -- without the request this conversation is the last one: both others are whole (200) before it
    labelled 2 (pure $ others < 2 * n) True
    historySyncComplete d2 n

-- | The main device does not answer the requests for the history (a version before it, here a client that does
-- with them what that version does): the device that joined asks the other device after the time of a request,
-- and gets the messages from it. The conversations are not complete: a device did not say that it has no more.
testDeviceHistorySyncNoAnswer :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncNoAnswer = withDevicesK 1 3 id [cathProfile, danProfile, eveProfile] historySyncSetup $ \Devs {dev} os -> do
  let n = 45 :: Int
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  historySyncChats d1 os n
  pairDevice d1 1 d2
  historySyncComplete d2 n
  setDeviceHistoryOff (chatController d1) True
  setDeviceHistoryWait (chatController d3) (Just 3)
  (`finally` (setDeviceHistoryOff (chatController d1) False >> setDeviceHistoryWait (chatController d3) Nothing)) $ do
    pairDevice d1 2 d3
    forM_ [1 .. 3] $ \c -> labelledFor 150 (c + 1) (historySyncCount d3 c) n
    forM_ [1 .. 3] $ \c -> labelled (c + 4) (historySyncTexts d3 c) (historySyncExpected c n)
    labelled 8 (historyDone d3) [Only 0]
    -- the device that does not answer was asked, and the devices go on
    d3 `send` "@cath after"
    labelledFor 60 9 (rcvd (head os) "after") [Only 1]
    labelledFor 60 10 (sent d1 "after") [Only 1]

-- History of groups and notes, and the richer record (E9h, H2).

-- the requests for a page of a group or of the notes that are not answered, and the groups and notes ('group',
-- 'local') that the device has the whole history of, as it knows
historyChatsWaiting :: TestCC -> IO [Only Int]
historyChatsWaiting cc = query_' cc "SELECT COUNT(1) FROM device_history_chats WHERE req_id IS NOT NULL"

historyChatsDone :: TestCC -> String -> IO [Only Int]
historyChatsDone cc chatType = withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM device_history_chats WHERE complete = 1 AND chat_type = ?" (Only chatType)

-- the messages of the group of the test that the device has, in the order that the group shows them (the apps
-- read a group by item_ts), and how many of them the user sent
historyGroupTexts :: TestCC -> IO [String]
historyGroupTexts cc = map fromOnly <$> withCCTransaction cc (\db -> DB.query_ db "SELECT item_text FROM chat_items WHERE group_id IS NOT NULL AND (item_text LIKE 'g-%' OR item_text LIKE 'c-%') ORDER BY item_ts, chat_item_id")

historyGroupSent :: TestCC -> IO [Only Int]
historyGroupSent cc = query_' cc "SELECT COUNT(1) FROM chat_items WHERE group_id IS NOT NULL AND item_sent = 1 AND item_text LIKE 'g-%'"

-- the notes of the test, in the order that the notes show them (by created_at)
historyNoteTexts :: TestCC -> IO [String]
historyNoteTexts cc = map fromOnly <$> withCCTransaction cc (\db -> DB.query_ db "SELECT item_text FROM chat_items WHERE note_folder_id IS NOT NULL AND item_text LIKE 'note-%' ORDER BY created_at, chat_item_id")

-- Waits for the start of a second: what is sent after it, a few messages, has the time of one second (the time
-- of a message is in whole seconds). The tests check that it did (the number of the times of the messages).
historySecondStart :: IO ()
historySecondStart = do
  UTCTime {utctDayTime} <- getCurrentTime
  let s = realToFrac utctDayTime :: Double
  threadDelay $ round ((1.05 - (s - fromIntegral (floor s :: Int))) * 1000000)

-- The group has n messages before another device joins: three from cath, then the others from the first device,
-- and the user read them. The texts, in the order of the group. A group is in the order of the times of its
-- messages, which are in whole seconds (a received message has the time of its router), and the messages of one
-- second are in the order in which the device got them. The messages of cath are a second apart and before the
-- others; the messages of the device are sent five in a second, so that the pages of the tests end inside a
-- second and the test knows which messages have one time.
historyGroupChat :: HasCallStack => TestCC -> TestCC -> TestCC -> Int -> IO [String]
historyGroupChat d1 cath dan n = do
  forM_ [1 .. 3 :: Int] $ \i -> do
    cath `send` ("#team c-" <> show i)
    labelledFor 60 301 (rcvd d1 ("c-" <> show i)) [Only 1]
    threadDelay 1200000
  let seconds = [[i .. min n (i + 4)] | i <- [4, 9 .. n]]
  forM_ seconds $ \is -> do
    historySecondStart
    forM_ is $ \i -> d1 `send` ("#team g-" <> show i)
    labelledFor 60 305 (sent d1 ("g-" <> show (last is))) [Only 1]
  labelled 306 (query_' d1 "SELECT COUNT(DISTINCT item_ts) FROM chat_items WHERE group_id IS NOT NULL AND item_text LIKE 'g-%'") [Only (length seconds)]
  forM_ [cath, dan] $ \o -> labelledFor 120 302 (rcvd o ("g-" <> show n)) [Only 1]
  d1 `send` "/_read chat #1"
  labelledFor 30 303 (query_' d1 "SELECT COUNT(1) FROM chat_items WHERE item_status = 'rcv_new' AND group_id IS NOT NULL") [Only 0]
  pure $ ["c-" <> show i | i <- [1 .. 3 :: Int]] <> ["g-" <> show i | i <- [4 .. n]]

-- | A device joins a profile that has a group with 45 messages: the copy of the profile has the group without its
-- messages. The device asks for them, 20 at a time: it gets three pages, has each message once, in the order of
-- the group, the messages of the user as sent and the messages of the member as received and read, and knows that
-- it has the whole group. A message that is sent in the group after that comes once.
-- A page has the whole second of its oldest message (the messages of one second are in the order in which a
-- device got them, so the rest of the second cannot come later): the first page ends at message 26, which is in
-- the second of 24 to 28, so it has 22 messages; the second one has 20, to message 4, the first of its second.
testDeviceHistoryGroup :: HasCallStack => TestParams -> IO ()
testDeviceHistoryGroup = withDevicesK 1 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      n = 45 :: Int
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    expected <- historyGroupChat d1 cath dan n
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 1 (activeDevices d) [Only 1]
    forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
    labelledFor 60 3 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
    -- the copy has no message of the group
    labelled 4 (length <$> historyGroupTexts d2) 0
    let askPage k total = do
          d2 `send` "/device history #team 20"
          labelledFor 60 k (length <$> historyGroupTexts d2) total
          labelledFor 60 (k + 1) (historyChatsWaiting d2) [Only 0]
    askPage 5 22
    labelled 7 (historyGroupTexts d2) (drop 23 expected)
    labelled 8 (historyChatsDone d2 "group") [Only 0]
    askPage 9 42
    askPage 11 45
    -- the device that gave the pages has nothing older, and there is no other device to ask
    labelledFor 60 13 (historyChatsDone d2 "group") [Only 1]
    labelled 14 (historyGroupTexts d2) expected
    labelled 15 (historyGroupTexts d1) expected
    labelled 16 (historyGroupSent d2) [Only (n - 3)]
    forM_ [1 .. 3 :: Int] $ \i -> labelled 16 (rcvd d2 ("c-" <> show i)) [Only 1]
    labelled 17 (query_' d2 "SELECT COUNT(1) FROM chat_items WHERE item_status = 'rcv_new' AND group_id IS NOT NULL") [Only 0]
    -- no request was made for a conversation with a contact
    labelled 18 (historyWaiting d2) [Only 0]
    -- a request after that asks no device
    d2 `send` "/device history #team 20"
    threadDelay 1000000
    labelled 19 (historyChatsWaiting d2) [Only 0]
    labelled 20 (length <$> historyGroupTexts d2) n
    -- the group goes on: a new message is on both devices once, after the history
    cath `send` "#team c-after"
    forM_ [d1, d2] $ \d -> labelledFor 60 21 (rcvd d "c-after") [Only 1]
    labelled 22 (historyGroupTexts d2) (expected <> ["c-after"])

-- | A device joins a profile with 45 private notes: it has the last 30 of them with the copy of the profile. It
-- asks for the older ones, 8 at a time: it gets them, each note once, at their place before the notes that it had,
-- and knows that it has all notes.
-- The notes have no ids and their time is in whole seconds. They are made 3 in the first second, then 5 in a
-- second: the device has the notes from 16, and the second of 14 to 18 in part. The first page has the notes of
-- that second that the device does not have (14, 15), 8 notes before it (13 to 6) and the rest of the second
-- of the last of them (5, 4): the device has 42 notes. The second page has the first 3.
testDeviceHistoryNotes :: HasCallStack => TestParams -> IO ()
testDeviceHistoryNotes = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} _os -> do
  let n = 45 :: Int
      expected = ["note-" <> show i | i <- [1 .. n]]
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    -- the profile of a test client has no notes until they are made
    createCCNoteFolder d1
    let seconds = [1 .. 3] : [[i .. min n (i + 4)] | i <- [4, 9 .. n]]
    forM_ seconds $ \is -> do
      historySecondStart
      forM_ is $ \i -> d1 `send` ("/* note-" <> show i)
      labelledFor 60 1 (countTextsLike d1 "note-%") [Only (last is)]
    labelled 2 (historyNoteTexts d1) expected
    labelled 2 (query_' d1 "SELECT COUNT(DISTINCT item_ts) FROM chat_items WHERE note_folder_id IS NOT NULL AND item_text LIKE 'note-%'") [Only (length seconds)]
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 3 (activeDevices d) [Only 1]
    forM_ [d1, d2] $ \d -> labelledFor 30 4 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
    labelledFor 60 5 (countTextsLike d2 "note-%") [Only 30]
    d2 `send` "/device history * 8"
    labelledFor 60 6 (countTextsLike d2 "note-%") [Only 42]
    labelledFor 60 7 (historyChatsWaiting d2) [Only 0]
    labelled 8 (historyNoteTexts d2) (drop 3 expected)
    labelled 9 (historyChatsDone d2 "local") [Only 0]
    d2 `send` "/device history * 8"
    labelledFor 60 10 (countTextsLike d2 "note-%") [Only n]
    labelledFor 60 11 (historyChatsDone d2 "local") [Only 1]
    labelled 12 (historyNoteTexts d2) expected
    -- a request after that asks no device, and a new note comes once, after the others
    d2 `send` "/device history * 8"
    threadDelay 1000000
    labelled 13 (historyChatsWaiting d2) [Only 0]
    d1 `send` "/* note-after"
    labelledFor 60 14 (countTextsLike d2 "note-after") [Only 1]
    labelled 15 (historyNoteTexts d2) (expected <> ["note-after"])

-- | The older messages of a conversation come with what they have on the device that gives them (H2): a reaction
-- of the contact and one of the user, the mark of a message that was edited (with its last text), the mark of a
-- message that the contact deleted, and the name and the size of the file of a message. The copy of the profile
-- has none of these messages (they are before the last 30), so the device has them from the page only.
-- The record of the file is written by the test: the tests of the history have no file server.
testDeviceHistoryMore :: HasCallStack => TestParams -> IO ()
testDeviceHistoryMore = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
      n = 40 :: Int
      itemOf cc t = do
        [Only i] <- withCCTransaction cc (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
        pure (show i)
      ctOf cc name = do
        [Only i] <- withCCTransaction cc (\db -> DB.query db "SELECT contact_id FROM contacts WHERE local_display_name = ?" (Only (name :: String))) :: IO [Only Int]
        pure (show i)
      reactions cc isSent = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_item_reactions WHERE reaction_sent = ?" (Only (if isSent then 1 else 0 :: Int))) :: IO [Only Int]
      textCount cc t = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
      edited cc t = withCCTransaction cc (\db -> DB.query db "SELECT COALESCE(item_edited, 0) FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
      deletedMark cc t = withCCTransaction cc (\db -> DB.query db "SELECT item_deleted FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
      msgs cc = query_' cc "SELECT COUNT(1) FROM chat_items WHERE contact_id IS NOT NULL AND (item_text LIKE 'm-%' OR item_text LIKE 'c-%')"
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    forM_ [1 .. 4 :: Int] $ \i -> d1 `send` ("@cath m-" <> show i)
    labelledFor 60 1 (rcvd cath "m-4") [Only 1]
    cath `send` "@alice c-5"
    labelledFor 60 2 (rcvd d1 "c-5") [Only 1]
    forM_ [6 .. n] $ \i -> d1 `send` ("@cath m-" <> show i)
    labelledFor 120 3 (rcvd cath ("m-" <> show n)) [Only 1]
    ct1 <- ctOf d1 "cath"
    d1 `send` ("/_read chat @" <> ct1)
    -- a reaction of the contact to the second message, and one of the user to the third
    cathAlice <- ctOf cath "alice"
    cathItem <- itemOf cath "m-2"
    cath `send` ("/_reaction @" <> cathAlice <> " " <> cathItem <> " on {\"type\":\"emoji\",\"emoji\":\"👍\"}")
    labelledFor 60 4 (reactions d1 False) [Only 1]
    item3 <- itemOf d1 "m-3"
    d1 `send` ("/_reaction @" <> ct1 <> " " <> item3 <> " on {\"type\":\"emoji\",\"emoji\":\"🚀\"}")
    labelledFor 60 5 (reactions cath False) [Only 1]
    labelled 6 (reactions d1 True) [Only 1]
    -- the fourth message is edited
    item4 <- itemOf d1 "m-4"
    d1 `send` ("/_update item @" <> ct1 <> " " <> item4 <> " text m-4 edited")
    labelledFor 60 7 (rcvd cath "m-4 edited") [Only 1]
    labelled 8 (edited d1 "m-4 edited") [Only 1]
    -- the contact deletes its message: it stays here, marked as deleted
    cathItem5 <- itemOf cath "c-5"
    cath `send` ("/_delete item @" <> cathAlice <> " " <> cathItem5 <> " broadcast")
    labelledFor 60 9 (deletedMark d1 "c-5") [Only 1]
    -- the sixth message has a file, as far as the record of the message says
    item6 <- itemOf d1 "m-6"
    withCCTransaction d1 $ \db ->
      DB.execute db "INSERT INTO files (user_id, contact_id, file_name, file_path, file_size, chunk_size, chat_item_id, ci_file_status, protocol, created_at, updated_at) SELECT user_id, contact_id, 'photo.jpg', 'photo.jpg', 12345, 65536, chat_item_id, 'snd_complete', 'xftp', created_at, created_at FROM chat_items WHERE chat_item_id = ?" (Only (read item6 :: Int))
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 10 (activeDevices d) [Only 1]
    forM_ [d1, d2] $ \d -> labelledFor 30 11 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
    -- the copy has the last 30 messages: none of the messages above
    labelledFor 60 12 (msgs d2) [Only 30]
    labelled 13 (textCount d2 "m-11") [Only 1]
    labelled 14 (textCount d2 "m-10") [Only 0]
    labelled 15 (reactions d2 False) [Only 0]
    labelled 16 (reactions d2 True) [Only 0]
    d2 `send` "/device history @cath"
    labelledFor 60 17 (msgs d2) [Only n]
    labelledFor 60 18 (historyWaiting d2) [Only 0]
    -- the reactions, as the first device has them
    labelled 19 (reactions d2 False) [Only 1]
    labelled 20 (reactions d2 True) [Only 1]
    labelled 21 (withCCTransaction d2 (\db -> DB.query_ db "SELECT COUNT(1) FROM chat_item_reactions r JOIN chat_items i ON i.shared_msg_id = r.shared_msg_id AND i.contact_id = r.contact_id WHERE (i.item_text = 'm-2' AND r.reaction_sent = 0) OR (i.item_text = 'm-3' AND r.reaction_sent = 1)") :: IO [Only Int]) [Only 2]
    -- the edited message with its last text and the mark, the deleted one with its mark
    labelled 22 (edited d2 "m-4 edited") [Only 1]
    labelled 23 (textCount d2 "m-4") [Only 0]
    labelled 24 (edited d2 "m-3") [Only 0]
    labelled 25 (deletedMark d2 "c-5") [Only 1]
    labelled 26 (deletedMark d2 "m-3") [Only 0]
    -- what the page said of the file
    labelled 27 (withCCTransaction d2 (\db -> DB.query_ db "SELECT f.file_size FROM device_history_files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_text = 'm-6' AND f.file_name = 'photo.jpg' AND f.file_sent = 1 AND f.source_has = 1") :: IO [Only Int]) [Only 12345]
    labelled 28 (query_' d2 "SELECT COUNT(1) FROM device_history_files") [Only 1]
    -- the conversation goes on
    d2 `send` "@cath after"
    labelledFor 60 29 (rcvd cath "after") [Only 1]
    labelledFor 60 30 (sent d1 "after") [Only 1]

-- | A device joins a profile with a group of 35 messages and 45 private notes: it gets the messages of the group
-- and the older notes in the background, 10 at a time, without a command, and knows that it has all of them.
testDeviceHistorySyncChats :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncChats = withDevicesK 1 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      n = 35 :: Int
      notes = 45 :: Int
  d1 <- dev 1
  d2 <- dev 2
  expected <- historyGroupChat d1 cath dan n
  createCCNoteFolder d1
  forM_ [1 .. notes] $ \i -> d1 `send` ("/* note-" <> show i)
  labelledFor 120 1 (countTextsLike d1 "note-%") [Only notes]
  withHistorySyncPage d2 10 $ do
    pairDevice d1 1 d2
    labelledFor 150 2 (length <$> historyGroupTexts d2) n
    labelledFor 150 3 (countTextsLike d2 "note-%") [Only notes]
    labelled 4 (historyGroupTexts d2) expected
    labelled 5 (historyNoteTexts d2) ["note-" <> show i | i <- [1 .. notes]]
    labelledFor 60 6 (historyChatsDone d2 "group") [Only 1]
    labelledFor 60 7 (historyChatsDone d2 "local") [Only 1]
    labelledFor 60 8 (historyChatsWaiting d2) [Only 0]
    -- the device that has the profile asks for nothing
    labelled 9 (query_' d1 "SELECT COUNT(1) FROM device_history_chats") [Only 0]
    forM_ [d1, d2] $ \d -> labelledFor 60 10 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]

-- | The background copy takes the groups after the conversations with contacts and the private notes (E9h4, H2b):
-- on the device that joined the group is the newest conversation, the notes are older and the contacts the
-- oldest, and yet every older message of the group is written after the older messages of the contact and the
-- notes (the rows of the messages of a device are numbered in the order in which they are written). The copy is
-- started by the command, after the test set the times of the conversations (on a device that joined they are the
-- times when the copy of the profile came).
testDeviceHistorySyncGroupsLast :: HasCallStack => TestParams -> IO ()
testDeviceHistorySyncGroupsLast = withDevicesK 1 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      n = 35 :: Int
      k = 45 :: Int
  d1 <- dev 1
  d2 <- dev 2
  forM_ [1 .. k] $ \i -> d1 `send` ("@cath s1-" <> show i)
  labelledFor 120 1 (rcvd cath ("s1-" <> show k)) [Only 1]
  createCCNoteFolder d1
  forM_ [1 .. k] $ \i -> d1 `send` ("/* note-" <> show i)
  labelledFor 120 2 (countTextsLike d1 "note-%") [Only k]
  expected <- historyGroupChat d1 cath dan n
  setDeviceHistorySync (chatController d2) (Just 0)
  (`finally` setDeviceHistorySync (chatController d2) Nothing) $ withHistorySyncPage d2 10 $ do
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 3 (activeDevices d) [Only 1]
    forM_ [d1, d2] $ \d -> labelledFor 30 4 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
    labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
    -- the copy of the profile: the last 30 messages of the contact and the last 30 notes, no message of the group
    labelledFor 60 6 (historySyncCount d2 1) 30
    labelledFor 60 7 (countTextsLike d2 "note-%") [Only 30]
    labelled 8 (length <$> historyGroupTexts d2) 0
    -- no background copy without the setting
    labelled 9 (query_' d2 "SELECT COUNT(1) FROM device_history") [Only 0]
    labelled 10 (query_' d2 "SELECT COUNT(1) FROM device_history_chats") [Only 0]
    ts <- getCurrentTime
    withCCTransaction d2 $ \db -> do
      DB.execute db "UPDATE contacts SET chat_ts = ?" (Only $ addUTCTime (-7200) ts)
      DB.execute db "UPDATE note_folders SET chat_ts = ?" (Only $ addUTCTime (-3600) ts)
      DB.execute db "UPDATE groups SET chat_ts = ?" (Only ts)
    setDeviceHistorySync (chatController d2) Nothing
    [Only aliceId] <- query_' d2 "SELECT user_id FROM users WHERE local_display_name = 'alice'"
    d2 `send` ("/_device history sync " <> show aliceId)
    labelledFor 150 11 (historySyncCount d2 1) k
    labelledFor 150 12 (countTextsLike d2 "note-%") [Only k]
    labelledFor 150 13 (length <$> historyGroupTexts d2) n
    labelled 14 (historyGroupTexts d2) expected
    labelled 15 (historySyncTexts d2 1) (historySyncExpected 1 k)
    labelled 16 (historyNoteTexts d2) ["note-" <> show i | i <- [1 .. k]]
    -- the order: the first older message of the group came after the last older message of the others
    [Only lastOther] <- query_' d2 "SELECT MAX(chat_item_id) FROM chat_items WHERE item_text LIKE 's1-%' OR item_text LIKE 'note-%'"
    [Only firstGroup] <- query_' d2 "SELECT MIN(chat_item_id) FROM chat_items WHERE group_id IS NOT NULL AND (item_text LIKE 'g-%' OR item_text LIKE 'c-%')"
    labelled 17 (pure $ firstGroup > lastOther) True
    labelledFor 60 18 (historyChatsDone d2 "group") [Only 1]
    labelledFor 60 19 (historyChatsDone d2 "local") [Only 1]
    labelledFor 60 20 (historyChatsWaiting d2) [Only 0]
    labelled 21 (historyWaiting d2) [Only 0]

-- | A page of a group has the messages of a member that the device does not have in the group (here the test
-- changed the id of the member on the device): the device does not keep them, keeps the others, and shows no
-- error for them (E9h, 256: there was an error for each message; now the page gives one line of the log).
testDeviceHistoryGroupUnknown :: HasCallStack => TestParams -> IO ()
testDeviceHistoryGroupUnknown = withDevicesK 1 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      n = 45 :: Int
      unknownId = B.pack "unknown-member-id"
  d1 <- dev 1
  d2 <- dev 2
  withoutHistorySync d2 $ do
    expected <- historyGroupChat d1 cath dan n
    pairDevice d1 1 d2
    forM_ [d1, d2] $ \d -> labelledFor 30 1 (activeDevices d) [Only 1]
    forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
    labelledFor 60 3 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
    labelled 4 (length <$> historyGroupTexts d2) 0
    -- cath is not a member that this device knows
    withCCTransaction d2 $ \db -> DB.execute db "UPDATE group_members SET member_id = ? WHERE local_display_name = 'cath' AND user_id = (SELECT user_id FROM users WHERE local_display_name = 'alice')" (Only unknownId)
    labelled 5 (withCCTransaction d2 (\db -> DB.query db "SELECT COUNT(1) FROM group_members WHERE member_id = ?" (Only unknownId)) :: IO [Only Int]) [Only 1]
    _ <- allLines d2
    d2 `send` "/device history #team 200"
    labelledFor 60 6 (length <$> historyGroupTexts d2) (n - 3)
    labelledFor 60 7 (historyChatsWaiting d2) [Only 0]
    labelled 8 (historyGroupTexts d2) (drop 3 expected)
    forM_ [1 .. 3 :: Int] $ \i -> labelled 9 (countTextsLike d2 ("c-" <> show i)) [Only 0]
    -- no error for the messages that were not kept
    errs <- filter ("error" `isInfixOf`) <$> allLines d2
    labelled 10 (pure errs) []

-- | A device is offline while another device has several windows of messages for it. When it is back, the other
-- device uploads what waits as one file (a bundle, see DeviceBundle), and the device downloads it from the file
-- server: it has all the messages then, once and in their order, as when they come as messages, and nothing waits.
testDeviceBundleCatchUp :: HasCallStack => TestParams -> IO ()
testDeviceBundleCatchUp ps = withXFTPServer ps $ flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
      carried = 8 :: Int
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  -- The messages that the agent does not have are not given as messages while the bundle is uploaded: without it
  -- the messages and the upload race, and the messages were faster when the tests ran in parallel (run 169: no
  -- message came in the bundle). Only for this client: the other tests have no file server.
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  (`finally` setDeviceBundleUploadWait (chatController d1) Nothing) $ do
    d1 `send` "@cath before"
    labelled 3 (rcvd cath "before") [Only 1]
    labelled 4 (sent d2 "before") [Only 1]
    stopDev 2
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath away-" <> show i)
    labelledFor 120 5 (rcvd cath ("away-" <> show n)) [Only 1]
    waiting <- query_' d1 "SELECT COUNT(1) FROM device_outbox"
    labelled 6 (pure $ map (\(Only w) -> w >= n) waiting) [True]
    labelled 7 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      forM_ [1 .. n] $ \i -> labelledFor 120 8 (sent d2' ("away-" <> show i)) [Only 1]
      -- some messages come as messages while the file is uploaded; the bundle carried the others
      -- the number is recorded after the messages of the bundle are processed: the check waits for it (chat-night-8)
      labelledFor 30 9 (map (\(Only k) -> k >= carried) <$> query_' d2' "SELECT COALESCE(SUM(applied), 0) FROM device_rcv_bundles") [True]
      labelled 10 (query_' d2' "SELECT COUNT(1) FROM chat_items a JOIN chat_items b ON b.chat_item_id > a.chat_item_id WHERE a.item_text LIKE 'away-%' AND b.item_text LIKE 'away-%' AND CAST(substr(b.item_text, 6) AS INTEGER) < CAST(substr(a.item_text, 6) AS INTEGER)") [Only 0]
      labelledFor 60 11 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
      labelledFor 60 12 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
      -- nothing of the bundle is kept on the devices, and its file is deleted from the file server
      bundleNothingLeft d1 d2'
      labelledFor 60 15 (null <$> listDirectory (xftpServerFiles ps)) True
    -- and the device that was offline goes on
    d2' `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]
    labelledFor 60 14 (sent d1 "after") [Only 1]

-- The start of the tests of the bundles that fail: the second device is offline while the first one has more
-- messages for it than a bundle is made for.
bundleAway :: HasCallStack => TestCC -> TestCC -> TestCC -> (Int -> IO ()) -> Int -> IO ()
bundleAway cath d1 d2 stopDev n = do
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  d1 `send` "@cath before"
  labelled 3 (rcvd cath "before") [Only 1]
  labelled 4 (sent d2 "before") [Only 1]
  stopDev 2
  forM_ [1 .. n] $ \i -> d1 `send` ("@cath away-" <> show i)
  labelledFor 120 5 (rcvd cath ("away-" <> show n)) [Only 1]
  -- more than deviceBundleAfter
  labelled 6 (map (\(Only w) -> w > 192) <$> query_' d1 "SELECT COUNT(1) FROM device_outbox") [True]
  labelled 7 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]

-- The second device comes back while there is no file server, and goes offline again: the first device made a
-- bundle for it, and the upload cannot end. The first device holds the messages while it uploads (the test set
-- deviceBundleUploadWait), so the second device has only the messages that were in its queue.
bundleMadeDeviceGone :: HasCallStack => TestCC -> (Int -> IO ()) -> (Int -> IO ()) -> IO ()
bundleMadeDeviceGone d1 startDev stopDev = do
  startDev 2
  labelledFor 60 20 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 0") [Only 1]
  stopDev 2

-- All the messages came, in their order, and none in a bundle.
bundleAllAsMessages :: HasCallStack => TestCC -> Int -> IO ()
bundleAllAsMessages d2 n = do
  forM_ [1 .. n] $ \i -> labelledFor 120 8 (sent d2 ("away-" <> show i)) [Only 1]
  labelled 9 (query_' d2 "SELECT COALESCE(SUM(applied), 0) FROM device_rcv_bundles") [Only 0]
  labelled 10 (query_' d2 "SELECT COUNT(1) FROM chat_items a JOIN chat_items b ON b.chat_item_id > a.chat_item_id WHERE a.item_text LIKE 'away-%' AND b.item_text LIKE 'away-%' AND CAST(substr(b.item_text, 6) AS INTEGER) < CAST(substr(a.item_text, 6) AS INTEGER)") [Only 0]

-- Nothing waits for the second device, and nothing of a bundle is kept on the two devices: no row of a bundle that
-- is made or downloaded, no record of a file (with the description of the file, that has its key), and no file that
-- an agent uploads or downloads.
bundleNothingLeft :: HasCallStack => TestCC -> TestCC -> IO ()
bundleNothingLeft d1 d2 = do
  labelledFor 60 30 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
  labelledFor 60 31 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
  labelledFor 60 32 (query_' d2 "SELECT COUNT(1) FROM device_rcv_bundles WHERE applied IS NULL") [Only 0]
  forM_ [d1, d2] $ \d -> labelledFor 60 33 (query_' d "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle'") [Only 0]
  labelledFor 60 34 (agentQuery_' d1 "SELECT COUNT(1) FROM snd_files WHERE deleted = 0") [Only 0]
  labelledFor 60 35 (agentQuery_' d2 "SELECT COUNT(1) FROM rcv_files WHERE deleted = 0") [Only 0]

agentQuery_' :: TestCC -> Query -> IO [Only Int]
agentQuery_' cc q = withCCAgentTransaction cc (`DB.query_` q)

-- | The file of a bundle is not on the file server when the device asks for it (the server deleted it, or it
-- expired: a server keeps a file for two days): the device says that it could not get the file, and the messages
-- come as messages at once, not after the time that the download is waited for.
testDeviceBundleFileLost :: HasCallStack => TestParams -> IO ()
testDeviceBundleFileLost ps = flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
  d1 <- dev 1
  d2 <- dev 2
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  (`finally` setDeviceBundleUploadWait (chatController d1) Nothing) $ do
    bundleAway cath d1 d2 stopDev n
    bundleMadeDeviceGone d1 startDev stopDev
    withXFTPServer ps $ do
      -- the upload ends, and the description waits in the queue of the device
      labelledFor 120 21 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 1") [Only 1]
      chunkFiles <- listDirectory (xftpServerFiles ps)
      labelled 22 (pure $ null chunkFiles) False
      forM_ chunkFiles $ \f -> removeFile (xftpServerFiles ps </> f)
      startDev 2
      d2' <- dev 2
      (`onException` outboxDiag [d1, d2']) $ do
        bundleAllAsMessages d2' n
        bundleNothingLeft d1 d2'
      d2' `send` "@cath after"
      labelledFor 60 13 (rcvd cath "after") [Only 1]
      labelledFor 60 14 (sent d1 "after") [Only 1]

-- | The device says that it downloads a bundle, and does not get it (the file server is not there any more): the
-- messages come as messages when the time that the download is waited for ends (deviceBundleWait, 5 seconds for the
-- first device here), and the device stops the download that is of no use.
testDeviceBundleHoldEnds :: HasCallStack => TestParams -> IO ()
testDeviceBundleHoldEnds ps = flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
  d1 <- dev 1
  d2 <- dev 2
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  setDeviceBundleWait (chatController d1) (Just 5)
  (`finally` (setDeviceBundleUploadWait (chatController d1) Nothing >> setDeviceBundleWait (chatController d1) Nothing)) $ do
    bundleAway cath d1 d2 stopDev n
    bundleMadeDeviceGone d1 startDev stopDev
    -- the upload ends, and the description waits in the queue of the device; then the file server is stopped
    withXFTPServer ps $ labelledFor 120 21 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 1") [Only 1]
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      -- the device downloads the bundle
      labelledFor 60 22 (query_' d2' "SELECT COUNT(1) FROM device_rcv_bundles WHERE applied IS NULL") [Only 1]
      bundleAllAsMessages d2' n
      bundleNothingLeft d1 d2'
    d2' `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]
    labelledFor 60 14 (sent d1 "after") [Only 1]

-- | The upload of a bundle does not end (no file server), and the device goes offline again before it has the
-- messages: the upload is stopped after the time of a bundle (deviceBundleLimit, 10 seconds for the first device
-- here) and nothing of the bundle is kept, the messages wait as before. When the device is back it gets them.
testDeviceBundleUploadStopped :: HasCallStack => TestParams -> IO ()
testDeviceBundleUploadStopped = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
  d1 <- dev 1
  d2 <- dev 2
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  setDeviceBundleLimit (chatController d1) (Just 10)
  (`finally` (setDeviceBundleUploadWait (chatController d1) Nothing >> setDeviceBundleLimit (chatController d1) Nothing)) $ do
    bundleAway cath d1 d2 stopDev n
    bundleMadeDeviceGone d1 startDev stopDev
    (`onException` outboxDiag [d1]) $ do
      labelledFor 60 21 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
      labelledFor 60 22 (query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle'") [Only 0]
      labelledFor 60 23 (agentQuery_' d1 "SELECT COUNT(1) FROM snd_files WHERE deleted = 0") [Only 0]
      -- the messages are kept
      labelled 24 (map (\(Only w) -> w > 192) <$> query_' d1 "SELECT COUNT(1) FROM device_outbox") [True]
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      bundleAllAsMessages d2' n
      bundleNothingLeft d1 d2'
    d2' `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]
    labelledFor 60 14 (sent d1 "after") [Only 1]

-- | There is no file server, and the device stays: the messages that the agent does not have wait while the bundle
-- is uploaded, for the time that this client is set to hold them (deviceBundleUploadWait, 5 seconds here; a client
-- that never reached a file server holds nothing without the setting, so the other tests do not wait), and come as
-- messages then. The upload is stopped when the device has acknowledged them, and nothing of the bundle is kept.
testDeviceBundleNoFileServer :: HasCallStack => TestParams -> IO ()
testDeviceBundleNoFileServer = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
  d1 <- dev 1
  d2 <- dev 2
  setDeviceBundleUploadWait (chatController d1) (Just 5)
  (`finally` setDeviceBundleUploadWait (chatController d1) Nothing) $ do
    bundleAway cath d1 d2 stopDev n
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      labelledFor 60 21 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 0") [Only 1]
      -- the last message waits for the upload
      labelled 22 (sent d2' ("away-" <> show n)) [Only 0]
      bundleAllAsMessages d2' n
      bundleNothingLeft d1 d2'
    d2' `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]
    labelledFor 60 14 (sent d1 "after") [Only 1]

-- | The user forgets a device (it is lost) that the first device made a bundle for: the bundle is uploaded, and its
-- description waits in the queue of the device. The first device deletes the file from the file server and keeps
-- nothing of the bundle: no row, no record of the file (it has the key of the file), no file in its agent. Before
-- endDeviceBundles they stayed for the time of a bundle (15 minutes), and when the record of the device was
-- deleted in that time, the record of the file stayed for good and the file on the server for two days.
testDeviceBundleForgotten :: HasCallStack => TestParams -> IO ()
testDeviceBundleForgotten ps = flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
  d1 <- dev 1
  d2 <- dev 2
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  (`finally` setDeviceBundleUploadWait (chatController d1) Nothing) $ do
    bundleAway cath d1 d2 stopDev n
    bundleMadeDeviceGone d1 startDev stopDev
    withXFTPServer ps $ (`onException` outboxDiag [d1]) $ do
      -- the upload ends, and the description waits in the queue of the device
      labelledFor 120 21 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 1") [Only 1]
      labelled 22 (null <$> listDirectory (xftpServerFiles ps)) False
      d1 `send` "/device forget 1"
      labelledFor 60 23 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
      labelledFor 60 24 (query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle'") [Only 0]
      labelledFor 60 25 (agentQuery_' d1 "SELECT COUNT(1) FROM snd_files WHERE deleted = 0") [Only 0]
      labelledFor 60 26 (null <$> listDirectory (xftpServerFiles ps)) True
    -- and the first device goes on
    d1 `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]

-- | The main device removes a device while that device downloads a bundle from it (the file server is not there
-- any more, so the download does not end). The device leaves the profile and deletes its records of the devices:
-- it stops the download and keeps nothing of the bundle (the record of the file has the key of the file). The main
-- device keeps nothing of the bundle either, from the moment of the removal.
testDeviceBundleRemoved :: HasCallStack => TestParams -> IO ()
testDeviceBundleRemoved ps = flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 160 :: Int
  d1 <- dev 1
  d2 <- dev 2
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  (`finally` setDeviceBundleUploadWait (chatController d1) Nothing) $ do
    bundleAway cath d1 d2 stopDev n
    bundleMadeDeviceGone d1 startDev stopDev
    -- the upload ends, and the description waits in the queue of the device; then the file server is stopped
    withXFTPServer ps $ labelledFor 120 21 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 1") [Only 1]
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      -- the device downloads the bundle, and the first device holds its messages (5 minutes without a setting)
      labelledFor 60 22 (query_' d2' "SELECT COUNT(1) FROM device_rcv_bundles WHERE applied IS NULL") [Only 1]
      labelled 23 (query_' d2' "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle'") [Only 1]
      d1 `send` "/device remove 1"
      -- the first device keeps nothing of the bundle
      labelledFor 60 24 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
      labelledFor 60 25 (query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle'") [Only 0]
      labelledFor 60 26 (agentQuery_' d1 "SELECT COUNT(1) FROM snd_files WHERE deleted = 0") [Only 0]
      -- the device left, and keeps nothing of the bundle
      labelledFor 90 27 (query_' d2' "SELECT COUNT(1) FROM devices") [Only 0]
      labelledFor 60 28 (query_' d2' "SELECT COUNT(1) FROM device_rcv_bundles") [Only 0]
      labelledFor 60 29 (query_' d2' "SELECT COUNT(1) FROM files WHERE file_name = 'device-bundle'") [Only 0]
      labelledFor 60 30 (agentQuery_' d2' "SELECT COUNT(1) FROM rcv_files WHERE deleted = 0") [Only 0]
      labelledFor 90 31 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]
    -- and the first device goes on
    d1 `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]

-- | The cap on what waits for a device (60 messages for the first device here; no cap without the setting). The
-- second device is away (it sent nothing for more than an hour, by the record of the first device) while more
-- than the cap waits for it: the first device drops what waits and marks the device "to rebuild", and keeps
-- nothing for it after that. The third device is here: it is not over the cap and gets everything. The second
-- device comes back: it gets no numbered message (the rebuild is the next increment of E9x), and the profile goes
-- on. Then the main device removes it: the removal wins, the mark goes with the record.
testDeviceOutboxCap :: HasCallStack => TestParams -> IO ()
testDeviceOutboxCap = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 80 :: Int
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  setDeviceOutboxCap (chatController d1) (Just 60)
  (`finally` (setDeviceOutboxCap (chatController d1) Nothing >> setDeviceResetHold (chatController d1) False)) $ (`onException` outboxDiag [d1]) $ do
    d1 `send` "@cath before"
    labelled 3 (rcvd cath "before") [Only 1]
    forM_ [d2, d3] $ \d -> labelled 4 (sent d "before") [Only 1]
    labelled 5 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 0]
    stopDev 2
    threadDelay 1000000
    -- the second device (device 1 of the first one) was not here for long
    withCCTransaction d1 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00' WHERE device_id = 1")
    forM_ [1 .. n] $ \i -> do
      d1 `send` ("@cath away-" <> show i)
      -- the third device reads as the messages are sent
      when (i `mod` 10 == 0) $ labelledFor 60 6 (sent d3 ("away-" <> show i)) [Only 1]
    labelledFor 120 7 (rcvd cath ("away-" <> show n)) [Only 1]
    -- what waited for the second device is dropped, and the device is marked; the third device is not
    labelledFor 30 8 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL") [Only 1]
    labelled 9 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 2 AND rebuild_at IS NULL") [Only 1]
    -- nothing is kept for the device that is marked
    d1 `send` "@cath later"
    labelledFor 60 10 (rcvd cath "later") [Only 1]
    labelledFor 60 11 (sent d3 "later") [Only 1]
    labelled 12 (query_' d1 "SELECT COUNT(1) FROM device_outbox WHERE device_id = 1") [Only 0]
    labelledFor 60 13 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
    -- the device is back: it has the messages that the agent had for it at most, not the last ones. Its reset is held
    -- (set by the test, E9x increment 5): it stays marked, and the removal wins over the rebuild that waits
    setDeviceResetHold (chatController d1) True
    startDev 2
    d2' <- dev 2
    threadDelay 5000000
    labelled 14 (sent d2' "later") [Only 0]
    labelled 15 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL") [Only 1]
    -- the profile goes on, and the removal of the device wins over the rebuild that waits
    d1 `send` "/device remove 1"
    labelledFor 90 16 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1") [Only 0]
    labelledFor 90 17 (query_' d2' "SELECT COUNT(1) FROM devices") [Only 0]
    labelledFor 60 18 (activeDevices d3) [Only 1]
    d1 `send` "@cath after"
    labelledFor 60 19 (rcvd cath "after") [Only 1]
    labelledFor 60 20 (sent d3 "after") [Only 1]

-- | The first message that waits for a device is older than the routers keep messages (21 days; the test makes it
-- old in the database of the first device): the device is over the cap with a few messages waiting, and whether it
-- was here or not. The cap is far above the number of messages here.
testDeviceOutboxOld :: HasCallStack => TestParams -> IO ()
testDeviceOutboxOld = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  setDeviceOutboxCap (chatController d1) (Just 100000)
  (`finally` setDeviceOutboxCap (chatController d1) Nothing) $ (`onException` outboxDiag [d1]) $ do
    d1 `send` "@cath before"
    labelled 3 (rcvd cath "before") [Only 1]
    labelled 4 (sent d2 "before") [Only 1]
    stopDev 2
    d1 `send` "@cath away-1"
    labelledFor 60 5 (rcvd cath "away-1") [Only 1]
    labelledFor 30 6 (map (\(Only w) -> w > 0) <$> query_' d1 "SELECT COUNT(1) FROM device_outbox") [True]
    labelled 7 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 0]
    withCCTransaction d1 (`DB.execute_` "UPDATE device_outbox SET created_at = '2020-01-01 00:00:00'")
    d1 `send` "@cath away-2"
    labelledFor 60 8 (rcvd cath "away-2") [Only 1]
    labelledFor 30 9 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    labelledFor 30 10 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]

-- E9x, increment 5: the rebuild (see DeviceReset in the chat). The first device caps what waits for the second one
-- (60 messages) while the second one is away. While it is away the user writes to cath, and deletes the contact dan
-- and the group team on the first device. The second device is back: it gets the reset and the copy of the profile
-- from the first device, its main device; it deletes dan and team (the tombstones in the copy), and
-- fills the gap of the conversation with cath (the 51 messages before the 30 of the copy) by the pages of the
-- history, until a page has a message that it had. It ends with all messages once and in their order, and the
-- profile goes on. The first answer of the second device to the reset is lost (set by the test): the first device
-- stays in "reset sent", and sends the reset again on the next acknowledgement (the device starts again).
testDeviceRebuild :: HasCallStack => TestParams -> IO ()
testDeviceRebuild = withDevicesX 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 80 :: Int
  d1 <- dev 1
  d2 <- dev 2
  rebuildReady d1 d2
  labelledFor 30 3 (query_' d2 "SELECT COUNT(1) FROM groups WHERE local_display_name = 'team'") [Only 1]
  labelledFor 30 4 (query_' d2 "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan'") [Only 1]
  setDeviceOutboxCap (chatController d1) (Just 60)
  (`finally` (setDeviceOutboxCap (chatController d1) Nothing >> setDeviceDropResetOk (chatController d2) False)) $ (`onException` outboxDiag [d1]) $ do
    forM_ [1 .. 5 :: Int] $ \i -> d1 `send` ("@cath before-" <> show i)
    labelledFor 60 5 (sent d2 "before-5") [Only 1]
    stopDev 2
    threadDelay 1000000
    rebuildAway d1
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath gap-" <> show i)
    labelledFor 120 6 (rcvd cath ("gap-" <> show n)) [Only 1]
    labelledFor 30 7 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL") [Only 1]
    -- what the user does while the device is away: nothing of it is kept for the device
    d1 `send` "/d #team"
    labelledFor 60 8 (query_' d1 "SELECT COUNT(1) FROM groups WHERE local_display_name = 'team'") [Only 0]
    d1 `send` "/d dan"
    labelledFor 60 9 (query_' d1 "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan'") [Only 0]
    d1 `send` "@cath later"
    labelledFor 60 10 (rcvd cath "later") [Only 1]
    labelled 11 (query_' d1 "SELECT COUNT(1) FROM device_outbox WHERE device_id = 1") [Only 0]
    -- the deletions are kept as tombstones, for the copy of the rebuild
    labelled 29 (query_' d1 "SELECT COUNT(1) FROM device_tombstones WHERE agent_conn_id IS NOT NULL") [Only 1]
    labelled 30 (query_' d1 "SELECT COUNT(1) FROM device_tombstones WHERE group_key IS NOT NULL") [Only 1]
    setDeviceDropResetOk (chatController d2) True
    startDev 2
    -- the answer is lost: the reset waits for it, and nothing numbered goes to the device
    labelledFor 60 26 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL AND reset_sent_at IS NOT NULL AND snd_epoch = 1") [Only 1]
    threadDelay 3000000
    labelled 27 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL AND snd_epoch = 1") [Only 1]
    labelled 28 (query_' d1 "SELECT COUNT(1) FROM device_outbox WHERE device_id = 1") [Only 0]
    setDeviceDropResetOk (chatController d2) False
    stopDev 2
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      -- the reset was answered: the numbers start again, the mark is cleared
      labelledFor 60 12 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NULL AND reset_sent_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 60 13 (query_' d2' "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1") [Only 1]
      -- the copy came: the last messages
      labelledFor 90 14 (sent d2' "later") [Only 1]
      labelledFor 60 15 (query_' d2' "SELECT COUNT(1) FROM devices WHERE rcv_copy = 1") [Only 0]
      -- the conversations that the profile does not have any more are deleted, cath stays
      labelledFor 60 16 (query_' d2' "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan'") [Only 0]
      labelledFor 60 17 (query_' d2' "SELECT COUNT(1) FROM groups WHERE local_display_name = 'team'") [Only 0]
      labelled 18 (query_' d2' "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'cath'") [Only 1]
      -- the gap is filled: every message once, in the order of the conversation
      forM_ [1 .. n] $ \i -> labelledFor 120 19 (sent d2' ("gap-" <> show i)) [Only 1]
      forM_ [1 .. 5 :: Int] $ \i -> labelled 20 (sent d2' ("before-" <> show i)) [Only 1]
      labelled 21 (rebuildTexts d2') (["before-" <> show i | i <- [1 .. 5 :: Int]] <> ["gap-" <> show i | i <- [1 .. n]] <> ["later"])
      labelledFor 60 22 (query_' d2' "SELECT COUNT(1) FROM device_gaps") [Only 0]
      labelledFor 60 23 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
    -- and the device goes on
    d2' `send` "@cath after"
    labelledFor 60 24 (rcvd cath "after") [Only 1]
    labelledFor 60 25 (sent d1 "after") [Only 1]

-- | The acknowledgement of the old numbers comes after the reset was answered (the delete-new-messages race): the
-- second device sends, 3 seconds after its answer, the acknowledgement of its number before the reset (over 80) with
-- the epoch before it, as a thread that read the number before the reset would. The first device gives the copy 6
-- messages at a time, so most of it waits there then. It does not take that acknowledgement: without the epoch it
-- deleted the messages of the copy up to the old number, and the device never got them.
testDeviceRebuildStaleAck :: HasCallStack => TestParams -> IO ()
testDeviceRebuildStaleAck = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 80 :: Int
  d1 <- dev 1
  d2 <- dev 2
  rebuildReady d1 d2
  setDeviceOutboxCap (chatController d1) (Just 60)
  (`finally` (setDeviceOutboxCap (chatController d1) Nothing >> setDeviceWindow (chatController d1) Nothing >> setDeviceStaleAck (chatController d2) False)) $ (`onException` outboxDiag [d1]) $ do
    -- the number of the second device is high before it goes away
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath on-" <> show i)
    labelledFor 120 3 (sent d2 ("on-" <> show n)) [Only 1]
    labelled 4 (map (\(Only k) -> k >= n) <$> query_' d2 "SELECT rcv_seq FROM devices") [True]
    stopDev 2
    threadDelay 1000000
    rebuildAway d1
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath gap-" <> show i)
    labelledFor 120 5 (rcvd cath ("gap-" <> show n)) [Only 1]
    labelledFor 30 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    d1 `send` "@cath later"
    labelledFor 60 7 (rcvd cath "later") [Only 1]
    setDeviceWindow (chatController d1) (Just 6)
    setDeviceStaleAck (chatController d2) True
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      labelledFor 60 8 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      -- the whole copy came, and the gap is filled, after the acknowledgement of the old numbers
      labelledFor 120 9 (sent d2' "later") [Only 1]
      labelledFor 60 10 (query_' d2' "SELECT COUNT(1) FROM devices WHERE rcv_copy = 1") [Only 0]
      forM_ [1 .. n] $ \i -> labelledFor 120 11 (sent d2' ("gap-" <> show i)) [Only 1]
      labelledFor 60 12 (query_' d2' "SELECT COUNT(1) FROM device_gaps") [Only 0]
      labelledFor 60 13 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
    d2' `send` "@cath after"
    labelledFor 60 14 (rcvd cath "after") [Only 1]
    labelledFor 60 15 (sent d1 "after") [Only 1]

-- | E9g4 with the cap (task 255): the second device has the conversation with cath and caps what waits for the first
-- device, its main device, while it is away (5 messages). It gives no conversation to a main device that it marked:
-- that device reads nothing, and its numbers look acknowledged. The main device is back: the second device resets
-- it without a copy (it is not the main device), the main device fills the gap of the conversation from the second
-- device (the messages that were dropped for it), and the second device gives the conversation again.
-- With Nothing (E9xb) the test sets no cap: the cap of the default (5000) is not reached by the number of messages
-- (check 20), and the second device marks the main device because the first message that waits for it is old (the
-- test makes it old, as testDeviceOutboxOld does).
testDeviceRebuildGiveRoom :: HasCallStack => Maybe Int -> TestParams -> IO ()
testDeviceRebuildGiveRoom cap_ = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 10 :: Int
  d1 <- dev 1
  d2 <- dev 2
  rebuildReady d1 d2
  d2 `send` "@cath hi"
  labelledFor 60 3 (rcvd cath "hi") [Only 1]
  labelledFor 30 4 (held d2) [Only 1]
  labelledFor 30 5 (sent d1 "hi") [Only 1]
  setDeviceOutboxCap (chatController d2) cap_
  (`finally` setDeviceOutboxCap (chatController d2) Nothing) $ (`onException` outboxDiag [d2]) $ do
    stopDev 1
    threadDelay 1000000
    withCCTransaction d2 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00'")
    forM_ [1 .. n] $ \i -> do
      d2 `send` ("@cath away-" <> show i)
      when (i == 1 && isNothing cap_) $ do
        labelledFor 60 19 (rcvd cath "away-1") [Only 1]
        labelledFor 30 19 (map (\(Only w) -> w > 0) <$> query_' d2 "SELECT COUNT(1) FROM device_outbox") [True]
        labelled 20 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 0]
        withCCTransaction d2 (`DB.execute_` "UPDATE device_outbox SET created_at = '2020-01-01 00:00:00'")
    labelledFor 60 6 (rcvd cath ("away-" <> show n)) [Only 1]
    labelledFor 30 7 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    -- no room for the main device that is marked: the conversation stays
    d2 `send` "/device give"
    threadDelay 5000000
    labelled 8 (held d2) [Only 1]
    labelled 9 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    startDev 1
    d1' <- dev 1
    (`onException` outboxDiag [d1', d2]) $ do
      -- a reset without the copy, answered
      labelledFor 60 10 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 60 11 (query_' d1' "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1 AND rcv_copy = 0") [Only 1]
      -- the main device has what was dropped for it, from the gap, and the new messages
      forM_ [1 .. n] $ \i -> labelledFor 90 12 (sent d1' ("away-" <> show i)) [Only 1]
      labelled 13 (sent d1' "hi") [Only 1]
      labelledFor 60 14 (query_' d1' "SELECT COUNT(1) FROM device_gaps") [Only 0]
      d2 `send` "@cath back"
      labelledFor 60 15 (sent d1' "back") [Only 1]
      -- and the second device gives the conversation to it again
      d2 `send` "/device give"
      labelledFor 60 16 (held d1') [Only 1]
      labelledFor 30 17 (held d2) [Only 0]
      d1' `send` "@cath from the main device"
      labelledFor 60 18 (rcvd cath "from the main device") [Only 1]

-- | E9m with the cap (task 255): the first device, the main device, marked the second device (it was away) and holds
-- its reset (set by the test), so the second device is back and marked. The user gives the role of the main device
-- to the third device: the second and the third device answer the hand-over, and the hand-over does not complete
-- while the second device is marked (its numbers look acknowledged, and it read nothing). The reset is let go, the
-- second device is rebuilt, and the hand-over completes.
-- With Nothing (E9xb) the test sets no cap: the first device marks the second device by the cap of the default, because
-- the first message that waits for it is old (made old by the test; not by the number: check 18).
testDeviceRebuildHandOver :: HasCallStack => Maybe Int -> TestParams -> IO ()
testDeviceRebuildHandOver cap_ = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 40 :: Int
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  labelledFor 30 3 (query_' d1 "SELECT COUNT(1) FROM devices WHERE can_reset = 1") [Only 2]
  setDeviceOutboxCap (chatController d1) cap_
  setDeviceResetHold (chatController d1) True
  (`finally` (setDeviceOutboxCap (chatController d1) Nothing >> setDeviceResetHold (chatController d1) False)) $ (`onException` outboxDiag [d1]) $ do
    stopDev 2
    threadDelay 1000000
    rebuildAway d1
    forM_ [1 .. n] $ \i -> do
      d1 `send` ("@cath away-" <> show i)
      when (i == 1 && isNothing cap_) $ do
        labelledFor 60 17 (rcvd cath "away-1") [Only 1]
        labelledFor 30 17 (map (\(Only w) -> w > 0) <$> query_' d1 "SELECT COUNT(1) FROM device_outbox WHERE device_id = 1") [True]
        labelled 18 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 0]
        withCCTransaction d1 (`DB.execute_` "UPDATE device_outbox SET created_at = '2020-01-01 00:00:00' WHERE device_id = 1")
    labelledFor 120 4 (rcvd cath ("away-" <> show n)) [Only 1]
    labelledFor 30 5 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL") [Only 1]
    startDev 2
    d2' <- dev 2
    threadDelay 3000000
    labelled 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL AND reset_sent_at IS NULL") [Only 1]
    d1 `send` "/device main 2"
    (`onException` outboxDiag [d1, d2', d3]) $ do
      -- both devices answered; the hand-over waits for the marked device
      labelledFor 30 7 (query_' d1 "SELECT COUNT(1) FROM devices WHERE handover_ack IS NOT NULL") [Only 2]
      threadDelay 8000000
      labelled 8 (pendingChanges d1) [Only 1]
      labelled 9 (mainIsHere d1) [Only 1]
      labelled 10 (mainIsHere d3) [Only 0]
      -- the reset goes when the device acknowledges next (it starts again)
      setDeviceResetHold (chatController d1) False
      stopDev 2
      startDev 2
      d2'' <- dev 2
      labelledFor 60 11 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 90 12 (sent d2'' ("away-" <> show n)) [Only 1]
      -- the hand-over completes
      labelledFor 120 13 (mainIsHere d3) [Only 1]
      labelledFor 60 14 (mainIsHere d1) [Only 0]
      labelledFor 60 15 (pendingChanges d1) [Only 0]
      d3 `send` "@cath from the new main device"
      labelledFor 60 16 (rcvd cath "from the new main device") [Only 1]

-- | E8, F25 (completeness): the second device, not the main device, caps what waits for the third device (5
-- messages) while it is away. The third device is back: the second device resets it without the copy, the third
-- device fills the gap of the conversation from the second device, and asks the first device, its main device, to
-- rebuild it too (DCMRebuildReq: what the second device dropped that is not in the history comes in the copy). The
-- first device resets it with the copy, and the third device ends with every message once.
testDeviceRebuildAskMain :: HasCallStack => TestParams -> IO ()
testDeviceRebuildAskMain = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 10 :: Int
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1 AND can_reset = 1") [Only 2]
  d2 `send` "@cath hi"
  labelledFor 60 3 (rcvd cath "hi") [Only 1]
  labelledFor 60 4 (sent d3 "hi") [Only 1]
  setDeviceOutboxCap (chatController d2) (Just 5)
  (`finally` setDeviceOutboxCap (chatController d2) Nothing) $ (`onException` outboxDiag [d2]) $ do
    stopDev 3
    threadDelay 1000000
    withCCTransaction d2 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00' WHERE device_id NOT IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)")
    forM_ [1 .. n] $ \i -> d2 `send` ("@cath away-" <> show i)
    labelledFor 60 5 (rcvd cath ("away-" <> show n)) [Only 1]
    labelledFor 30 6 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL AND device_id NOT IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)") [Only 1]
    labelled 7 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    startDev 3
    d3' <- dev 3
    (`onException` outboxDiag [d1, d2, d3']) $ do
      -- the reset of the second device, then the reset of the main device
      labelledFor 60 8 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 90 9 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 60 10 (query_' d3' "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1") [Only 2]
      labelledFor 60 11 (query_' d3' "SELECT COUNT(1) FROM devices WHERE rcv_copy = 1") [Only 0]
      -- every message once
      forM_ [1 .. n] $ \i -> labelledFor 90 12 (sent d3' ("away-" <> show i)) [Only 1]
      labelled 13 (sent d3' "hi") [Only 1]
      labelledFor 60 14 (query_' d3' "SELECT COUNT(1) FROM device_gaps") [Only 0]
      d3' `send` "@cath back"
      labelledFor 60 15 (rcvd cath "back") [Only 1]

-- | E8, F27: the first device, the main device, is lost, and the second device makes itself the main device
-- (lost=on). The third device takes it as its main device by its "me", before any word of the first device: it
-- asks it to rebuild it (what the first device dropped for it and only the first device had would come from no
-- device), and the second device resets it with the copy.
testDeviceRebuildLostMain :: HasCallStack => TestParams -> IO ()
testDeviceRebuildLostMain = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d2 <- dev 2
  d3 <- dev 3
  dev 1 >>= \d1 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  forM_ [d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1 AND can_reset = 1") [Only 2]
  [Only uid2] <- ownDeviceUid d2
  stopDev 1
  d2 `send` "/device main 0 lost=on"
  lineWith d2 "this device is the main device of the profile"
  labelled 3 (mainIsHere d2) [Only 1]
  labelledFor 30 4 (mainUidOf d3) [Only (Just uid2)]
  -- the request of the third device: the second device reset it, with the copy
  labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM devices WHERE snd_epoch = 1 AND rebuild_at IS NULL AND reset_sent_at IS NULL") [Only 1]
  labelledFor 60 6 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1") [Only 1]
  labelledFor 60 7 (rebuildWanted d3) [Only 0]
  labelledFor 60 8 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rcv_copy = 1") [Only 0]
  labelled 9 (query_' d3 "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'cath'") [Only 1]
  labelledFor 60 10 (query_' d3 "SELECT COUNT(1) FROM device_gaps") [Only 0]
  -- the new main device forgets the device that is lost (as in testDeviceMainLost); when it is back it leaves
  setDeviceAging (chatController d2) (Just 5)
  (`finally` setDeviceAging (chatController d2) Nothing) $ do
    d2 `send` "/device forget 1"
    labelledFor 90 12 (activeDevices d3) [Only 1]
    labelledFor 60 13 (pendingChanges d2) [Only 0]
  startDev 1
  d1 <- dev 1
  labelledFor 90 11 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]

-- | E8, F27: the request of a device to be rebuilt (DCMRebuildReq) is kept until the device takes a copy from its
-- main device. The second device wants a rebuild (set by the test, as after a reset by a device that is not its main
-- device): (a) when its chat starts again it asks its main device, the first device, which rebuilds it; (b) it wants
-- it again, and the first device gives the role of the main device to the third device: the second device asks the
-- third device (the first one is not the main device any more and would ignore it), which rebuilds it.
testDeviceRebuildWanted :: HasCallStack => TestParams -> IO ()
testDeviceRebuildWanted = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1 AND can_reset = 1") [Only 2]
    setRebuildWanted d2
  -- (a) at the start
  stopDev 2
  startDev 2
  d2 <- dev 2
  (`onException` outboxDiag [d1, d2, d3]) $ do
    labelledFor 60 3 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND snd_epoch = 1 AND rebuild_at IS NULL") [Only 1]
    labelledFor 60 4 (rebuildWanted d2) [Only 0]
    labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1 AND rcv_copy = 0") [Only 1]
    -- (b) when the main device changes
    setRebuildWanted d2
    d1 `send` "/device main 2"
    labelledFor 120 6 (mainIsHere d3) [Only 1]
    labelledFor 60 7 (mainIsHere d1) [Only 0]
    labelledFor 90 8 (query_' d3 "SELECT COUNT(1) FROM devices WHERE snd_epoch = 1 AND rebuild_at IS NULL") [Only 1]
    labelledFor 60 9 (rebuildWanted d2) [Only 0]
    labelledFor 60 10 (query_' d2 "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1 AND rcv_copy = 0") [Only 2]
  where
    setRebuildWanted cc = withCCTransaction cc (`DB.execute_` "UPDATE device_profiles SET rebuild_wanted = 1")

-- whether the device wants a rebuild by its main device (see wantMainRebuild)
rebuildWanted :: TestCC -> IO [Only Int]
rebuildWanted cc = query_' cc "SELECT p.rebuild_wanted FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'"

-- | Deletion by tombstones (Kacper, 2026-12-26; E8, F27): a contact that the rebuilt device has, that it does not
-- hold, and that the copy of its main device does not have, is not deleted. The first device, the main device, marked
-- the second device (away) and holds its reset (set by the test). The first device is away too, and the third device
-- caps what waits for it: the third device connects to dan, so the first device never hears of dan. The second device
-- is back and has dan from the third device. The reset of the first device is let go: its copy has no dan, and no
-- tombstone of dan, and the second device keeps dan. Then the reset of the third device for the first device, held
-- until then (set by the test), is let go too (5f): the third device gives the first device, its main device, dan
-- and the messages with dan, which the first device never had.
testDeviceRebuildNewContactKept :: HasCallStack => TestParams -> IO ()
testDeviceRebuildNewContactKept = withDevicesX 3 id [cathProfile, danProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      dan = os !! 1
      n = 10 :: Int
      danReady cc = query_' cc "SELECT COUNT(1) FROM contacts ct JOIN connections c ON c.contact_id = ct.contact_id WHERE ct.local_display_name = 'dan' AND ct.deleted = 0 AND c.conn_status = 'ready'"
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1 AND can_reset = 1") [Only 2]
    d1 `send` "@cath hi"
    labelledFor 60 3 (rcvd cath "hi") [Only 1]
    forM_ [d2, d3] $ \d -> labelledFor 60 4 (sent d "hi") [Only 1]
  setDeviceOutboxCap (chatController d1) (Just 5)
  setDeviceOutboxCap (chatController d3) (Just 5)
  setDeviceResetHold (chatController d1) True
  setDeviceResetHold (chatController d3) True
  (`finally` (setDeviceOutboxCap (chatController d1) Nothing >> setDeviceOutboxCap (chatController d3) Nothing >> setDeviceResetHold (chatController d1) False >> setDeviceResetHold (chatController d3) False >> setDeviceWindow (chatController d3) Nothing)) $ (`onException` outboxDiag [d3]) $ do
    -- the second device away: the first device marks it
    stopDev 2
    threadDelay 1000000
    withCCTransaction d1 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00' WHERE device_id = 1")
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath gap-" <> show i)
    labelledFor 60 5 (rcvd cath ("gap-" <> show n)) [Only 1]
    labelledFor 30 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL") [Only 1]
    -- the first device away: the third device marks it, and dan is made there
    stopDev 1
    threadDelay 1000000
    withCCTransaction d3 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00' WHERE device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)")
    -- nothing more goes to the router of the first device: what the third device gives within the window waits
    -- there and comes when the device is back, also after the mark (candidate c22: dan came that way). With the window
    -- 0 (set by the test, until the second device starts) all of it waits on the third device, and the mark drops it.
    setDeviceWindow (chatController d3) (Just 0)
    -- and the first device is marked on the third device before dan is made (as the cap marks it, set by the test):
    -- nothing of dan goes to it, numbered or not (giveRoom gives it no conversation, see testDeviceRebuildGiveRoom)
    withCCTransaction d3 $ \db -> do
      DB.execute_ db "DELETE FROM device_outbox WHERE device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)"
      DB.execute_ db "UPDATE devices SET snd_acked = snd_seq, rebuild_at = datetime('now') WHERE device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)"
    d3 `send` "/c"
    lineWith d3 "pass this invitation link to your contact"
    _ <- getTermLine d3
    inv <- getTermLine d3
    dan `send` ("/c " <> inv)
    labelledFor 90 7 (danReady d3) [Only 1]
    forM_ [1 .. n] $ \i -> d3 `send` ("@dan new-" <> show i)
    labelledFor 60 8 (rcvd dan ("new-" <> show n)) [Only 1]
    labelledFor 30 9 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 1]
    labelled 23 (query_' d3 "SELECT COUNT(1) FROM device_outbox WHERE device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)") [Only 0]
    setDeviceWindow (chatController d3) Nothing
    -- the second device is back: it has dan from the third device
    startDev 2
    d2 <- dev 2
    labelledFor 90 10 (danReady d2) [Only 1]
    -- dan is not held on the second device (a deletion would not be held back by it)
    labelled 24 (query_' d2 "SELECT COUNT(1) FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'dan' AND l.held = 0") [Only 1]
    labelled 11 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL AND snd_epoch = 0") [Only 1]
    -- the third device stops until the first device made its copy for the second one: dan can come to the first
    -- device from nowhere (candidate c23: with the third device running, the first device sometimes had dan before
    -- its copy, and the copy then had dan)
    stopDev 3
    threadDelay 1000000
    -- the first device is back: it has no dan (the condition of this test)
    startDev 1
    d1' <- dev 1
    threadDelay 3000000
    labelled 12 (query_' d1' "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan' AND deleted = 0") [Only 0]
    -- the reset of the first device for the second one goes (the second device acknowledges when it starts again)
    setDeviceResetHold (chatController d1') False
    stopDev 2
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1', d2']) $ do
      labelledFor 60 13 (query_' d1' "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 90 14 (query_' d2' "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1 AND rcv_copy = 0") [Only 1]
      labelledFor 60 15 (query_' d2' "SELECT COUNT(1) FROM device_gaps") [Only 0]
      -- the copy had no dan
      labelled 25 (query_' d1' "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan' AND deleted = 0") [Only 0]
      -- dan stays (also some seconds later: a deletion is done by a command of the chat)
      threadDelay 5000000
      labelled 16 (danReady d2') [Only 1]
      labelled 17 (sent d2' "new-1") [Only 1]
      -- 5f: the third device starts again and its reset for the first device goes (the first device starts again),
      -- and the first device gets dan and its messages from the third device
      setDeviceResetHold (chatController d3) False
      startDev 3
      d3' <- dev 3
      stopDev 1
      startDev 1
      d1'' <- dev 1
      (`onException` outboxDiag [d1'']) $ do
       labelledFor 60 18 (query_' d3' "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
       labelledFor 60 19 (query_' d1'' "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan' AND deleted = 0") [Only 1]
       forM_ [1 .. n] $ \i -> labelledFor 60 20 (sent d1'' ("new-" <> show i)) [Only 1]
       labelled 21 (sent d1'' "hi") [Only 1]
       labelledFor 60 22 (query_' d1'' "SELECT COUNT(1) FROM device_gaps") [Only 0]
       -- and dan is still on the second device
       labelled 26 (danReady d2') [Only 1]

-- | E9x5b: how the first device got dan in candidates c22 and c23 (testDeviceRebuildNewContactKept before 4761c395).
-- The situation of c23 (fa43d49a): the first device, the main device, marked the second device (away) and holds its
-- reset; the first device is away too, the window of the third device is 0 (set by the test) and the third device
-- connects to dan and marks the first device by the cap after that; the third device runs all the time and holds its
-- reset for the first device. Nothing of dan should reach the first device until that reset goes: it fails when dan
-- is there, and the failure has what the first device noted (setDeviceMsgWatch: the device messages that name dan or
-- after which the profile has dan; the records of the contact by a trigger of the test, which also sees a contact
-- that came otherwise). The second device notes how dan came to it (check 19: by "contact" from the third device),
-- which shows that the notes work. Check 17 reads whether dan is on the second device at once after the copy (as
-- c23 read it) and fails only if dan is not there 5 seconds later (deletion by absence, must-fail e9x5b-2), with the
-- value it had at once in the message.
testDeviceRebuildNewContactPath :: HasCallStack => TestParams -> IO ()
testDeviceRebuildNewContactPath = withDevicesX 3 id [cathProfile, danProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      dan = os !! 1
      n = 10 :: Int
      danReady cc = query_' cc "SELECT COUNT(1) FROM contacts ct JOIN connections c ON c.contact_id = ct.contact_id WHERE ct.local_display_name = 'dan' AND ct.deleted = 0 AND c.conn_status = 'ready'"
      danHere :: TestCC -> IO [Only Int]
      danHere cc = query_' cc "SELECT COUNT(1) FROM contacts WHERE local_display_name = 'dan' AND deleted = 0"
      -- dan is not on the first device: otherwise the check fails with what it noted
      noDanOn :: Int -> TestCC -> IO ()
      noDanOn k cc = do
        r <- danHere cc
        unless (r == [Only 0]) $ do
          diag <- danPathDiag cc
          expectationFailure $ "check " <> show k <> ": the first device has dan " <> show r <> "; " <> diag
  d1 <- dev 1
  d3 <- dev 3
  d2 <- dev 2
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1 AND can_reset = 1") [Only 2]
  d1 `send` "@cath hi"
  labelledFor 60 3 (rcvd cath "hi") [Only 1]
  forM_ [d2, d3] $ \d -> labelledFor 60 4 (sent d "hi") [Only 1]
  -- the notes of the first two devices (by the database of the client: they stay when it starts again)
  setDeviceMsgWatch (chatController d1) (Just "dan")
  setDeviceMsgWatch (chatController d2) (Just "dan")
  withCCTransaction d1 $ \db -> do
    DB.execute_ db "CREATE TABLE test_e9x5b_dan (ts TEXT, op TEXT, contact_id INTEGER)"
    DB.execute_ db "CREATE TRIGGER test_e9x5b_dan_ins AFTER INSERT ON contacts WHEN NEW.local_display_name = 'dan' BEGIN INSERT INTO test_e9x5b_dan VALUES (strftime('%Y-%m-%d %H:%M:%f', 'now'), 'insert', NEW.contact_id); END"
    DB.execute_ db "CREATE TRIGGER test_e9x5b_dan_upd AFTER UPDATE OF deleted, local_display_name ON contacts WHEN NEW.local_display_name = 'dan' BEGIN INSERT INTO test_e9x5b_dan VALUES (strftime('%Y-%m-%d %H:%M:%f', 'now'), 'deleted ' || OLD.deleted || ' -> ' || NEW.deleted, NEW.contact_id); END"
  setDeviceOutboxCap (chatController d1) (Just 5)
  setDeviceOutboxCap (chatController d3) (Just 5)
  setDeviceResetHold (chatController d1) True
  setDeviceResetHold (chatController d3) True
  let clearAll = do
        setDeviceOutboxCap (chatController d1) Nothing
        setDeviceOutboxCap (chatController d3) Nothing
        setDeviceResetHold (chatController d1) False
        setDeviceResetHold (chatController d3) False
        setDeviceWindow (chatController d3) Nothing
        setDeviceMsgWatch (chatController d1) Nothing
        setDeviceMsgWatch (chatController d2) Nothing
  (`finally` clearAll) $ (`onException` outboxDiag [d3]) $ do
    -- the second device away: the first device marks it
    stopDev 2
    threadDelay 1000000
    withCCTransaction d1 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00' WHERE device_id = 1")
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath gap-" <> show i)
    labelledFor 60 5 (rcvd cath ("gap-" <> show n)) [Only 1]
    labelledFor 30 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NOT NULL") [Only 1]
    -- the first device away; the window of the third device is 0, and dan is made there; the cap marks the first device
    stopDev 1
    threadDelay 1000000
    withCCTransaction d3 (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00' WHERE device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)")
    setDeviceWindow (chatController d3) (Just 0)
    d3 `send` "/c"
    lineWith d3 "pass this invitation link to your contact"
    _ <- getTermLine d3
    inv <- getTermLine d3
    dan `send` ("/c " <> inv)
    labelledFor 90 7 (danReady d3) [Only 1]
    forM_ [1 .. n] $ \i -> d3 `send` ("@dan new-" <> show i)
    labelledFor 60 8 (rcvd dan ("new-" <> show n)) [Only 1]
    labelledFor 30 9 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL AND device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)") [Only 1]
    labelled 10 (query_' d3 "SELECT COUNT(1) FROM device_outbox WHERE device_id IN (SELECT main_device_id FROM device_profiles WHERE main_device_id IS NOT NULL)") [Only 0]
    setDeviceWindow (chatController d3) Nothing
    -- the second device is back: it has dan from the third device
    startDev 2
    d2' <- dev 2
    labelledFor 90 11 (danReady d2') [Only 1]
    labelled 19 (any (\note -> "contact from device" `T.isInfixOf` note && "0 -> 1" `T.isInfixOf` note) <$> getDeviceMsgWatch (chatController d2')) True
    -- the first device is back, with the third device running: the third device holds its reset
    startDev 1
    d1' <- dev 1
    threadDelay 3000000
    labelled 12 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL AND snd_epoch = 0") [Only 1]
    noDanOn 13 d1'
    -- the reset of the first device for the second one goes (the second device acknowledges when it starts again)
    setDeviceResetHold (chatController d1') False
    stopDev 2
    startDev 2
    d2'' <- dev 2
    (`onException` outboxDiag [d1', d2'', d3]) $ do
      labelledFor 60 14 (query_' d1' "SELECT COUNT(1) FROM devices WHERE device_id = 1 AND rebuild_at IS NULL AND snd_epoch = 1") [Only 1]
      labelledFor 90 15 (query_' d2'' "SELECT COUNT(1) FROM devices WHERE rcv_epoch = 1 AND rcv_copy = 0") [Only 1]
      -- c23 inferred from the pass of e9x-20 that the first device had dan when it made the copy
      noDanOn 16 d1'
      atOnce <- danReady d2''
      threadDelay 5000000
      later <- danReady d2''
      unless (later == [Only 1]) $ do
        notes <- getDeviceMsgWatch (chatController d2'')
        expectationFailure $ "check 17: dan is not on the second device 5 seconds after the copy: at once " <> show atOnce <> ", then " <> show later <> "; the notes of the second device: " <> show notes
      -- and nothing of dan later either, while the third device runs and holds its reset
      threadDelay 10000000
      noDanOn 18 d1'
      labelled 20 (query_' d3 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL AND snd_epoch = 0") [Only 1]

-- What the device noted of dan (see testDeviceRebuildNewContactPath).
danPathDiag :: TestCC -> IO String
danPathDiag d = handle (\e -> pure ("not read: " <> show (e :: SomeException))) $ do
  notes <- getDeviceMsgWatch (chatController d)
  rows <- withCCTransaction d (\db -> DB.query_ db "SELECT ts, op, contact_id FROM test_e9x5b_dan ORDER BY rowid") :: IO [(String, String, Int)]
  devRows <- withCCTransaction d (\db -> DB.query_ db "SELECT device_id, device_name FROM devices ORDER BY device_id") :: IO [(Int, String)]
  pure $ "device messages: " <> show notes <> "; the records of dan: " <> show rows <> "; devices (id, name): " <> show devRows

-- | A device with a version before the rebuild (set by the test: it does not say that it takes a reset) is never
-- capped: everything waits for it as before, however much, and it gets everything when it is back.
testDeviceOldNeverCapped :: HasCallStack => TestParams -> IO ()
testDeviceOldNeverCapped = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      n = 80 :: Int
  d1 <- dev 1
  d2 <- dev 2
  rebuildReady d1 d2
  setDeviceOutboxCap (chatController d1) (Just 60)
  setDeviceCapsOff (chatController d2) True
  (`finally` (setDeviceOutboxCap (chatController d1) Nothing >> setDeviceCapsOff (chatController d2) False)) $ (`onException` outboxDiag [d1]) $ do
    stopDev 2
    threadDelay 1000000
    -- as the device would be if it never said it (it said it when it was added)
    withCCTransaction d1 (`DB.execute_` "UPDATE devices SET can_reset = 0")
    rebuildAway d1
    forM_ [1 .. n] $ \i -> d1 `send` ("@cath away-" <> show i)
    labelledFor 120 3 (rcvd cath ("away-" <> show n)) [Only 1]
    threadDelay 2000000
    labelled 4 (query_' d1 "SELECT COUNT(1) FROM devices WHERE rebuild_at IS NOT NULL") [Only 0]
    labelled 5 (map (\(Only w) -> w >= n) <$> query_' d1 "SELECT COUNT(1) FROM device_outbox") [True]
    startDev 2
    d2' <- dev 2
    (`onException` outboxDiag [d1, d2']) $ do
      forM_ [1 .. n] $ \i -> labelledFor 120 6 (sent d2' ("away-" <> show i)) [Only 1]
      labelledFor 60 7 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
      labelled 8 (query_' d1 "SELECT COUNT(1) FROM devices WHERE can_reset = 0 AND snd_epoch = 0") [Only 1]

-- two devices that number and acknowledge, and know the reset of each other
rebuildReady :: HasCallStack => TestCC -> TestCC -> IO ()
rebuildReady d1 d2 = do
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1 AND can_reset = 1") [Only 1]

-- the other devices were not here for long, by the records of the device
rebuildAway :: TestCC -> IO ()
rebuildAway d = withCCTransaction d (`DB.execute_` "UPDATE devices SET last_seen_at = '2020-01-01 00:00:00'")

-- the texts of the messages of the conversation with cath that the user sent, in the order of the conversation
rebuildTexts :: TestCC -> IO [String]
rebuildTexts cc = map fromOnly <$> withCCTransaction cc (\db -> DB.query_ db "SELECT i.item_text FROM chat_items i JOIN contacts ct ON ct.contact_id = i.contact_id WHERE ct.local_display_name = 'cath' AND i.item_sent = 1 AND i.item_content_tag = 'sndMsgContent' ORDER BY i.created_at, i.chat_item_id")

-- What the first device has before it gets another device, for the tests of the copy of the profile: the contacts
-- (the other clients, by their names), in the conversation with each the 20 messages that it sent and the 10 that
-- the contact sent (the copy has the last 30 messages of a conversation), and 30 notes. The copy has 94 messages
-- of the devices at least (the profile, 2 contacts, 60 messages, 30 notes, the end) with two contacts, 63 with one,
-- and 136 at most (a receipt for each message that the first device sent, and what the user read): fewer than
-- the 192 that a bundle is made for without a setting.
copyProfile :: HasCallStack => [String] -> TestCC -> [TestCC] -> IO ()
copyProfile names d1 os = do
  -- the contacts first: connectUsers reads the lines of the terminals, and the messages below leave theirs unread
  forM_ (zip names os) $ \(_, o) -> connectUsers d1 o
  forM_ (zip names os) $ \(c, o) -> do
    forM_ [1 .. 20 :: Int] $ \i -> d1 `send` ("@" <> c <> " cs-" <> c <> "-" <> show i)
    forM_ [1 .. 10 :: Int] $ \i -> o `send` ("@alice cr-" <> c <> "-" <> show i)
    labelledFor 120 36 (rcvd o ("cs-" <> c <> "-20")) [Only 1]
    labelledFor 120 37 (rcvd d1 ("cr-" <> c <> "-10")) [Only 1]
  -- the profile of a test client has no notes until they are made (run c1b: no note was kept, check 38 had 0)
  createCCNoteFolder d1
  forM_ [1 .. 30 :: Int] $ \i -> d1 `send` ("/* note-" <> show i)
  labelledFor 120 38 (countTextsLike d1 "note-%") [Only 30]

countTextsLike :: TestCC -> String -> IO [Only Int]
countTextsLike cc pat = withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE ?" (Only pat)

-- The first device adds the device to its profile, as its i-th other device, and the user confirms the code on
-- both: the copy of the profile starts. As pairDevice, without waiting for the line that says that the copy is
-- there (the tests of the copy check the databases; a copy that waits for an upload shows no line for seconds).
pairDeviceStart :: HasCallStack => TestCC -> Int -> TestCC -> IO ()
pairDeviceStart d1 i d = do
  d1 `send` "/device add"
  link <- linkOf d1
  d `send` ("/device connect " <> link)
  (code1, code2) <- concurrently (codeOf d1) (codeOf d)
  code1 `shouldBe` code2
  d1 `send` ("/device verify " <> show i <> " " <> code1)
  d `send` ("/device verify 1 " <> code2)

-- The new device has the copy of the profile of copyProfile: the profile, every message of every conversation and
-- every note, once; and the first device has nothing that waits for it (the new device acknowledged all of it).
copyArrived :: HasCallStack => TestCC -> TestCC -> [String] -> IO ()
copyArrived d1 d2 names = do
  labelledFor 120 41 (activeDevices d2) [Only 1]
  forM_ names $ \c -> do
    labelledFor 120 42 (countTextsLike d2 ("cs-" <> c <> "-%")) [Only 20]
    labelledFor 120 43 (countTextsLike d2 ("cr-" <> c <> "-%")) [Only 10]
  labelledFor 120 44 (countTextsLike d2 "note-%") [Only 30]
  labelledFor 120 45 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
  -- and nothing came twice after that
  forM_ names $ \c -> labelled 46 (countTextsLike d2 ("c_-" <> c <> "-%")) [Only 30]
  labelled 46 (countTextsLike d2 "note-%") [Only 30]

-- | A device is added to a profile that has more than a copy of a few messages: the first device uploads the copy
-- as one file (a bundle, see DeviceBundle, as for a device that is back), and the new device downloads it from the
-- file server. The first messages of the copy come as messages while the file is uploaded (a window); the bundle
-- brings the others. Nothing of the bundle is kept, and its file is deleted from the file server.
-- The first device makes a bundle for a copy of more than 60 messages here (192 without the setting), and holds
-- the messages while it uploads (as in testDeviceBundleCatchUp: a client that did not reach a file server yet does
-- not hold them without the setting, and the messages can be faster than the upload).
testDeviceCopyBundle :: HasCallStack => TestParams -> IO ()
testDeviceCopyBundle ps = withXFTPServer ps $ flip (withDevicesK 1 2 id [cathProfile, danProfile] (copyProfile ["cath", "dan"])) ps $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  setDeviceCopyBundleAfter (chatController d1) (Just 60)
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  (`finally` (setDeviceCopyBundleAfter (chatController d1) Nothing >> setDeviceBundleUploadWait (chatController d1) Nothing)) $ do
    labelled 40 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
    pairDeviceStart d1 1 d2
    (`onException` outboxDiag [d1, d2]) $ do
      copyArrived d1 d2 ["cath", "dan"]
      -- the bundle carried the messages that did not come as messages: all but a window (48 messages; 94 at least
      -- are in the copy)
      labelledFor 30 47 (map (\(Only k) -> k >= 30) <$> query_' d2 "SELECT COALESCE(SUM(applied), 0) FROM device_rcv_bundles") [True]
      bundleNothingLeft d1 d2
      labelledFor 60 15 (null <$> listDirectory (xftpServerFiles ps)) True
    -- and the new device goes on
    d2 `send` "/user alice"
    d2 `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]
    labelledFor 60 14 (sent d1 "after") [Only 1]

-- | A device is added while no file server can be reached: the first device makes the bundle and cannot upload it.
-- The first messages of the copy come as messages at once, the others wait for the upload for the time that this
-- client is set to hold them (8 seconds here; a client that never reached a file server holds nothing without the
-- setting) and come as messages then: the new device has all of the copy, none of it from a bundle. The upload is
-- stopped when the device has acknowledged the messages, and nothing of the bundle is kept.
testDeviceCopyNoFileServer :: HasCallStack => TestParams -> IO ()
testDeviceCopyNoFileServer = withDevicesK 1 2 id [cathProfile, danProfile] (copyProfile ["cath", "dan"]) $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  setDeviceCopyBundleAfter (chatController d1) (Just 60)
  setDeviceBundleUploadWait (chatController d1) (Just 8)
  (`finally` (setDeviceCopyBundleAfter (chatController d1) Nothing >> setDeviceBundleUploadWait (chatController d1) Nothing)) $ do
    labelled 40 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles") [Only 0]
    pairDeviceStart d1 1 d2
    (`onException` outboxDiag [d1, d2]) $ do
      -- the bundle is made, and its upload does not end
      labelledFor 60 50 (query_' d1 "SELECT COUNT(1) FROM device_snd_bundles WHERE sent = 0") [Only 1]
      copyArrived d1 d2 ["cath", "dan"]
      labelled 51 (query_' d2 "SELECT COUNT(1) FROM device_rcv_bundles") [Only 0]
      bundleNothingLeft d1 d2
    d2 `send` "/user alice"
    d2 `send` "@cath after"
    labelledFor 60 13 (rcvd cath "after") [Only 1]
    labelledFor 60 14 (sent d1 "after") [Only 1]

-- | The first messages of the copy come to the new device twice: as messages (the first device gives a window of
-- them at once) and, after them, in the bundle, which has all the messages of the copy. The new device processes
-- each once: it drops the messages of the bundle that it has, by their numbers, and records how many the bundle
-- brought. That number is smaller than the number of the last message of the bundle by a window at least; the
-- window is 48. The check asks for 6: before E9t2 the window was a variable of the process, and other tests of
-- the suite made it smaller (6 was the smallest) for all clients while they ran.
testDeviceCopyOnce :: HasCallStack => TestParams -> IO ()
testDeviceCopyOnce ps = withXFTPServer ps $ flip (withDevicesK 1 2 id [cathProfile] (copyProfile ["cath"])) ps $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  setDeviceCopyBundleAfter (chatController d1) (Just 50)
  setDeviceBundleUploadWait (chatController d1) (Just 240)
  (`finally` (setDeviceCopyBundleAfter (chatController d1) Nothing >> setDeviceBundleUploadWait (chatController d1) Nothing)) $ do
    pairDeviceStart d1 1 d2
    (`onException` outboxDiag [d1, d2]) $ do
      copyArrived d1 d2 ["cath"]
      -- one bundle, and it brought messages (63 at least are in the copy, a window of 48 came as messages)
      labelledFor 30 52 (query_' d2 "SELECT COUNT(1) FROM device_rcv_bundles") [Only 1]
      labelledFor 30 53 (map (\(Only k) -> k >= 10) <$> query_' d2 "SELECT COALESCE(SUM(applied), 0) FROM device_rcv_bundles") [True]
      -- the messages that came as messages before the bundle are in the bundle too, and were not processed again
      labelled 54 (query_' d2 "SELECT COUNT(1) FROM device_rcv_bundles WHERE applied IS NOT NULL AND applied <= to_seq - 6") [Only 1]
      bundleNothingLeft d1 d2

-- | The device that has the conversation changes its network many times (a phone between Wi-Fi and mobile data):
-- all its connections to the routers end and are made again. It sends and receives after each change, while the
-- other device is online and gets messages all the time, and while it is offline with more than a window waiting
-- for it; the other device gets everything when it is back (Kacper's phone and laptop, 2026-12-22, Vikunja #219:
-- the phone did not send until the app was started again).
testDeviceNetworkSwitch :: HasCallStack => TestParams -> IO ()
testDeviceNetworkSwitch = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      rounds = 12 :: Int
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  withDeviceWindow [d1, d2] 8 $ switches cath rounds d1 d2 dev stopDev startDev
  where
    switches cath rounds d1 d2 dev stopDev startDev = do
      let switch i = do
            -- the network is lost and is there again, as another network; every second time the connections
            -- end without it (the routers are reached by another path)
            if even (i :: Int)
              then do
                d1 `send` "/_network info {\"networkType\":\"none\",\"online\":false}"
                threadDelay 300000
                d1 `send` ("/_network info {\"networkType\":\"" <> (if i `mod` 4 == 0 then "cellular" else "wifi") <> "\",\"online\":true}")
              else pure ()
            d1 `send` "/reconnect"
          phase tag diag others = forM_ [1 .. rounds] $ \i -> (`onException` diag) $ do
            -- messages of the contact and of the device are on their way when the network changes
            cath `send` ("@alice " <> tag <> "-in-" <> show i <> "a")
            d1 `send` ("@cath " <> tag <> "-out-" <> show i <> "a")
            switch i
            cath `send` ("@alice " <> tag <> "-in-" <> show i <> "b")
            d1 `send` ("@cath " <> tag <> "-out-" <> show i <> "b")
            forM_ ["a", "b"] $ \x -> do
              labelledFor 45 3 (rcvd cath (tag <> "-out-" <> show i <> x)) [Only 1]
              labelledFor 45 4 (rcvd d1 (tag <> "-in-" <> show i <> x)) [Only 1]
              forM_ others $ \d -> do
                labelledFor 45 5 (sent d (tag <> "-out-" <> show i <> x)) [Only 1]
                labelledFor 45 6 (rcvd d (tag <> "-in-" <> show i <> x)) [Only 1]
      phase "on" (outboxDiag [d1, d2] >> leaseDiag [d1, d2]) [d2]
      stopDev 2
      phase "off" (outboxDiag [d1] >> leaseDiag [d1]) []
      startDev 2
      d2' <- dev 2
      (`onException` (outboxDiag [d1, d2'] >> leaseDiag [d1, d2'])) $ do
        forM_ [1 .. rounds] $ \i -> forM_ ["a", "b"] $ \x -> do
          labelledFor 90 7 (sent d2' ("off-out-" <> show i <> x)) [Only 1]
          labelledFor 90 8 (rcvd d2' ("off-in-" <> show i <> x)) [Only 1]
        labelledFor 60 9 (query_' d1 "SELECT COUNT(1) FROM device_outbox") [Only 0]
        -- the device that was offline takes the conversation and sends, the first device changes its network again
        d2' `send` "@cath after"
        d1 `send` "/reconnect"
        labelledFor 60 10 (rcvd cath "after") [Only 1]
        labelledFor 60 11 (sent d1 "after") [Only 1]
        d1 `send` "@cath back on the first"
        labelledFor 60 12 (rcvd cath "back on the first") [Only 1]

-- | A step of a random schedule (see testDeviceSchedule).
data Step
  = -- | the device sends a message to the contact
    StSend Int
  | -- | the contact sends a message
    StContact
  | -- | the device goes offline (at least one device stays online)
    StStop Int
  | -- | the device comes back
    StStart Int
  | -- | nothing happens for a moment
    StWait
  deriving (Show)

-- | The steps of the schedule of a seed: the same seed gives the same steps on every run. A schedule that failed
-- is kept as a test with its seed.
scheduleSteps :: Int -> Int -> Int -> [Step]
scheduleSteps n seed steps = go steps (rands seed) (replicate n True)
  where
    -- a linear congruential generator (the numbers of Numerical Recipes): no library, the same numbers everywhere
    rands :: Int -> [Int]
    rands s = let s' = (s * 1664525 + 1013904223) `mod` 4294967296 in (s' `div` 65536) : rands s'
    go 0 _ _ = []
    go k (r1 : r2 : rs) online =
      let on = [i | (i, True) <- zip [1 ..] online]
          off = [i | (i, False) <- zip [1 ..] online]
          pick xs = xs !! (r2 `mod` length xs)
          set i v = [if j == i then v else o | (j, o) <- zip [1 ..] online]
          c = r1 `mod` 100
          step
            | c < 45 = StSend (pick on)
            | c < 65 = StContact
            | c < 78 && length on > 1 = StStop (pick on)
            | c < 93 && not (null off) = StStart (pick off)
            | c < 97 = StWait
            | otherwise = StSend (pick on)
          online' = case step of
            StStop i -> set i False
            StStart i -> set i True
            _ -> online
       in step : go (k - 1 :: Int) rs online'
    go _ _ _ = []

-- | Devices of a profile go offline and come back in a random order while the user writes on the devices that are
-- online and the contact writes. A device that is offline misses more than the window (the window is small here).
-- A device can write while the device that has the conversation is offline: its messages wait.
-- At the end all devices are online: the contact has every message of the devices once, the messages of one device
-- in the order in which they were written; every device has every message once, the messages of the contact in
-- their order; one device has the conversation, no message waits for a conversation or for a device.
testDeviceSchedule :: HasCallStack => Int -> Int -> Int -> TestParams -> IO ()
testDeviceSchedule n seed steps = withDevicesC (const testCfg {deviceTakeWait = 20}) n n id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
      schedule = scheduleSteps n seed steps
      diag = do
        putStrLn $ "DIAG schedule (devices " <> show n <> ", seed " <> show seed <> "): " <> show schedule
        ds <- devs
        outboxDiag ds
        leaseDiag ds
        forM_ (zip [1 :: Int ..] ds) $ \(j, d') -> allLines d' >>= \ls -> putStrLn ("DIAG device " <> show j <> " lines: " <> show (drop (length ls - 10) ls))
  ds0 <- devs
  forM_ ds0 $ \d -> labelled 1 (activeDevices d) [Only (n - 1)]
  forM_ ds0 $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only (n - 1)]
  -- a small window, and a short wait for a conversation (deviceTakeWait in the configuration of the clients): a
  -- send on a device without it becomes a message that waits
  counters <- newIORef (0 :: Int, [] :: [(Int, String)], [] :: [String])
  -- the window and the wait are settings of the clients of this test: the tests beside this one keep the usual ones
  -- (the window is set here and not with the command: a client that is stopped right after a command does not do it)
  withDeviceWindow ds0 6 $ (`onException` diag) $ do
    forM_ schedule $ \case
      StSend i -> do
        d <- dev i
        k <- atomicModifyIORef' counters $ \(c, sentMsgs, rcvdMsgs) -> let t = "m" <> show i <> "-" <> show (c + 1) in ((c + 1, (i, t) : sentMsgs, rcvdMsgs), t)
        d `send` ("@cath " <> k)
        -- the message is on the device before the next step, sent or waiting
        labelledFor 30 3 (sent d k) [Only 1]
      StContact -> do
        k <- atomicModifyIORef' counters $ \(c, sentMsgs, rcvdMsgs) -> let t = "c-" <> show (c + 1) in ((c + 1, sentMsgs, t : rcvdMsgs), t)
        cath `send` ("@alice " <> k)
        threadDelay 150000
      StStop i -> stopDev i
      StStart i -> startDev i
      StWait -> threadDelay 2000000
    -- all devices come back
    forM_ [1 .. n] $ \i -> startDev i
    ds <- devs
    (_, sentMsgs', rcvdMsgs') <- readIORef counters
    let sentMsgs = reverse sentMsgs'
        rcvdMsgs = reverse rcvdMsgs'
    let have t = do
          at <- forM ds $ \d -> (,) <$> sent d t <*> rcvd d t
          atCath <- rcvd cath t
          waits <- forM ds $ \d -> withCCTransaction d (\db -> DB.query db "SELECT COUNT(1) FROM device_pending_sends p JOIN chat_items i ON i.chat_item_id = p.chat_item_id WHERE i.item_text = ?" (Only t)) :: IO [Only Int]
          putStrLn $ "DIAG " <> t <> ": on the devices (sent, received) " <> show at <> ", waits " <> show waits <> ", at the contact " <> show atCath
          -- E9d2: a message that the agent took and the chat did not record has no delivery; two messages mean that it was sent twice
          forM_ (zip [1 :: Int ..] ds) $ \(j, d') -> do
            sndMsgs <- withCCTransaction d' (\db -> DB.query db "SELECT m.message_id, (SELECT COUNT(1) FROM msg_deliveries dl WHERE dl.message_id = m.message_id), (SELECT COUNT(1) FROM chat_item_messages cm WHERE cm.message_id = m.message_id) FROM messages m WHERE m.msg_sent = 1 AND m.chat_msg_event = 'x.msg.new' AND instr(m.msg_body, ?) > 0 ORDER BY m.message_id" (Only (B.pack t))) :: IO [(Int, Int, Int)]
            items <- withCCTransaction d' (\db -> DB.query db "SELECT chat_item_id, item_sent, CAST(item_status AS TEXT), hex(shared_msg_id) FROM chat_items WHERE item_text = ? ORDER BY chat_item_id" (Only t)) :: IO [(Int, Int, String, String)]
            copies <- withCCTransaction d' (\db -> DB.query db "SELECT chat_item_id FROM device_pending_copies WHERE msg_text = ?" (Only t)) :: IO [Only Int]
            putStrLn $ "DIAG " <> t <> " device " <> show j <> ": sent messages (id, deliveries, items) " <> show sndMsgs <> ", items (id, sent, status, shared id) " <> show items <> ", items of copies " <> show copies
    forM_ sentMsgs $ \(_, t) -> (`onException` have t) $ do
      labelledFor 180 4 (rcvd cath t) [Only 1]
      forM_ ds $ \d -> labelledFor 120 5 (sent d t) [Only 1]
    forM_ rcvdMsgs $ \t -> (`onException` have t) $ forM_ ds $ \d -> labelledFor 120 6 (rcvd d t) [Only 1]
    -- the order
    forM_ [1 .. n] $ \i -> do
      atCath <- textsLike cath ("m" <> show i <> "-%") False
      labelled 7 (pure atCath) [t | (j, t) <- sentMsgs, j == i]
    forM_ ds $ \d -> do
      fromCath <- textsLike d "c-%" False
      labelled 8 (pure fromCath) rcvdMsgs
    -- nothing waits, one device has the conversation
    forM_ ds $ \d -> do
      labelledFor 60 9 (query_' d "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
      labelledFor 60 10 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]
    labelledFor 30 11 (sum . map (\(Only h) -> h) . concat <$> mapM held ds) 1

-- | E9d2. The chat gives a message to the agent and then records the number that the agent gave it, in two databases.
-- A device that stops between the two sent a waiting message again when it started: the contact got it twice.
-- The stop is made at this exact point: a trigger of the connection of the chat database of the device (a temporary
-- one, it is gone when the device stops) fails the record of a new message, as a stop before it does.
-- The contact is offline meanwhile, so the agent keeps what it was given and the test counts it. With receiptFirst
-- the contact comes back before the device starts again: the receipt comes to the device that has no record, and
-- the agent forgets the message.
testDeviceStopAfterTaken :: HasCallStack => Bool -> TestParams -> IO ()
testDeviceStopAfterTaken receiptFirst = withDevicesC (const testCfg {deviceTakeWait = 20}) 2 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} _ -> do
  ds0 <- devs
  forM_ ds0 $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ ds0 $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  -- a short wait for a conversation (deviceTakeWait in the configuration of the clients): the message of the
  -- device without it waits
  do
    d1 <- dev 1
    d2 <- dev 2
    cath <- dev 3
    d1 `send` "@cath m0"
    labelledFor 30 3 (rcvd cath "m0") [Only 1]
    labelledFor 30 4 (sent d2 "m0") [Only 1]
    -- the last message of the connection in the agent of the device with the conversation: the messages after it
    -- in the agent of the other device are the ones that it was given itself (the messages that wait for a receipt
    -- come with the conversation: the count of all messages was 2 in run c1b, with the fix)
    cathConns <- withCCTransaction d1 (`DB.query_` "SELECT c.agent_conn_id FROM connections c JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath'") :: IO [Only AgentConnId]
    acId <- case cathConns of
      [Only (AgentConnId a)] -> pure a
      _ -> error $ "expected one connection of cath, got " <> show (length cathConns)
    lastIds <- withCCAgentTransaction d1 (\db -> DB.query db "SELECT last_internal_msg_id FROM connections WHERE conn_id = ?" (Only acId)) :: IO [Only Int]
    let lastId = sum $ map fromOnly lastIds
    -- the device with the conversation is offline: the message of the other device waits
    stopDev 1
    d2 `send` "@cath m1"
    labelledFor 30 5 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 1]
    stopDev 3
    -- the messages of the user that the agent of a device has for the contact
    let takenBy :: TestCC -> IO Int
        takenBy d = do
          rows <- withCCAgentTransaction d (\db -> DB.query db "SELECT COUNT(1) FROM messages WHERE conn_id = ? AND internal_id > ? AND internal_snd_id IS NOT NULL AND msg_type = x'4D'" (acId, lastId)) :: IO [Only Int]
          pure $ sum $ map fromOnly rows
        unrecorded :: TestCC -> IO Int
        unrecorded d = sum . map fromOnly <$> query_' d "SELECT COUNT(1) FROM messages m WHERE m.msg_sent = 1 AND m.chat_msg_event = 'x.msg.new' AND NOT EXISTS (SELECT 1 FROM msg_deliveries dl WHERE dl.message_id = m.message_id)"
    n0 <- takenBy d2
    u0 <- unrecorded d2
    withCCTransaction d2 (`DB.execute_` "CREATE TEMP TRIGGER e9d2_stop BEFORE INSERT ON msg_deliveries WHEN (SELECT chat_msg_event FROM messages WHERE message_id = NEW.message_id) = 'x.msg.new' BEGIN SELECT RAISE(ABORT, 'E9d2: the chat stops here'); END")
    -- the other device comes back and gives the conversation: the waiting message is sent, the agent takes it, and
    -- the chat does not record it
    startDev 1
    waitFor 120 (takenBy d2) (n0 + 1)
    threadDelay 1000000
    -- the device tries again while it runs (every sign of the other device makes it try): the agent was given the
    -- message once. This is the double itself: the contact gets all that the agent was given.
    labelled 6 (takenBy d2) (n0 + 1)
    -- and the stop was made where it was meant: a message that the chat did not record (a try that the agent
    -- refuses leaves one too, so the number says nothing more)
    labelled 15 ((> u0) <$> unrecorded d2) True
    if receiptFirst
      then do
        -- no other device says that it is online meanwhile (the device would try to send the waiting message)
        stopDev 1
        withCCTransaction d2 (`DB.execute_` "DROP TRIGGER e9d2_stop")
        startDev 3
        cath' <- dev 3
        labelledFor 120 7 (rcvd cath' "m1") [Only 1]
        -- the receipt comes, and the agent forgets the message (the device may record it before, when it tries)
        threadDelay 3000000
        stopDev 2
        startDev 2
        startDev 1
      else do
        stopDev 2
        startDev 2
    d2' <- dev 2
    labelledFor 120 9 (query_' d2' "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
    -- the agent was not given the message again (the contact is offline: the agent has all that it was given)
    unless receiptFirst $ labelled 10 (takenBy d2') (n0 + 1)
    startDev 3
    cath' <- dev 3
    labelledFor 120 11 (rcvd cath' "m1") [Only 1]
    -- a second message would come right after the first
    threadDelay 3000000
    labelled 12 (rcvd cath' "m1") [Only 1]
    d1' <- dev 1
    forM_ [d1', d2'] $ \d -> labelledFor 120 13 (sent d "m1") [Only 1]
    forM_ [d1', d2'] $ \d -> labelledFor 60 14 (query_' d "SELECT COUNT(1) FROM device_outbox") [Only 0]

-- | E9d3: the device with the conversation keeps a message of the contact and stops while it gives the message to
-- the other devices (one transaction for each device): a device did not get it. The stop is made with two TEMP
-- triggers on the connections of the first device to its databases (they end with the connections: the device
-- starts again without them). The copy for the third device fails, and so does the acknowledgement of the message,
-- as when the chat stops between the copies (the thread that receives ends, and acknowledges nothing). When the
-- device starts again the router gives the message again: the device has it, and gives it to the devices again.
testDeviceStopWhileCopying :: HasCallStack => TestParams -> IO ()
testDeviceStopWhileCopying = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} _ -> do
  ds0 <- devs
  forM_ ds0 $ \d -> labelled 1 (activeDevices d) [Only 2]
  -- the copies are numbered messages, kept in the outbox, where the trigger is
  forM_ ds0 $ \d -> labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  cath <- dev 4
  labelled 3 (held d1) [Only 1]
  -- the messages of the contacts that the agent of a device has and that the chat did not acknowledge
  let contactUnacked :: TestCC -> IO Int
      contactUnacked d = do
        rows <- withCCAgentTransaction d (`DB.query_` "SELECT COUNT(1) FROM rcv_messages WHERE user_ack = 0 AND conn_id NOT IN (SELECT conn_id FROM device_conns)") :: IO [Only Int]
        pure $ sum $ map fromOnly rows
  u0 <- contactUnacked d1
  -- the third device was added last: its row on the first device has the largest id
  withCCTransaction d1 (`DB.execute_` "CREATE TEMP TRIGGER e9d3_copy BEFORE INSERT ON device_outbox WHEN NEW.device_id = (SELECT MAX(device_id) FROM devices) BEGIN SELECT RAISE(ABORT, 'E9d3: the chat stops here'); END")
  withCCAgentTransaction d1 (`DB.execute_` "CREATE TEMP TRIGGER e9d3_ack BEFORE UPDATE OF user_ack ON rcv_messages WHEN NEW.conn_id NOT IN (SELECT conn_id FROM device_conns) BEGIN SELECT RAISE(ABORT, 'E9d3: the chat stops here'); END")
  cath `send` "@alice x"
  labelledFor 30 4 (rcvd d1 "x") [Only 1]
  -- the copy for the second device was kept before the copy for the third device failed
  labelledFor 60 5 (rcvd d2 "x") [Only 1]
  threadDelay 3000000
  -- the stop was made where it was meant: the third device has no copy, and the message is not acknowledged
  labelled 6 (rcvd d3 "x") [Only 0]
  labelled 7 ((> u0) <$> contactUnacked d1) True
  stopDev 1
  startDev 1
  d1' <- dev 1
  -- the message that the router gave again is given to every device
  forM_ [d2, d3] $ \d -> labelledFor 60 8 (rcvd d "x") [Only 1]
  -- once on every device: a copy that came again is not kept twice, and the first device did not keep it again
  threadDelay 3000000
  forM_ [d1', d2, d3] $ \d -> labelled 9 (rcvd d "x") [Only 1]
  -- and it is acknowledged now
  labelledFor 60 10 (contactUnacked d1') u0

-- | E9d4. As testDeviceStopWhileCopying, for a message that the user sends: it does not come again, so the record of
-- the copies (device_mirror_pending, written before the item) gives it to the device that missed it when the chat
-- starts again. The triggers stand for the stop (see stopCopiesTo).
testDeviceStopWhileCopyingSent :: HasCallStack => TestParams -> IO ()
testDeviceStopWhileCopyingSent = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} _ -> do
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  cath <- dev 4
  labelled 3 (held d1) [Only 1]
  historiesCopied ds0
  stopCopiesTo d1 ""
  d1 `send` "@cath y"
  labelledFor 30 4 (rcvd cath "y") [Only 1]
  labelledFor 60 5 (sent d2 "y") [Only 1]
  threadDelay 3000000
  -- the stop was made where it was meant: the third device has no copy, and the record stays
  labelled 6 (sent d3 "y") [Only 0] `onException` copyDiag [d1, d2, d3] "y"
  labelled 7 (mirrorsPending d1) [Only 1]
  stopDev 1
  startDev 1
  d1' <- dev 1
  labelledFor 60 8 (sent d3 "y") [Only 1]
  -- once on every device, and the message was not sent again
  threadDelay 3000000
  forM_ [d1', d2, d3] $ \d -> labelled 9 (sent d "y") [Only 1]
  labelled 10 (rcvd cath "y") [Only 1]
  labelledFor 30 11 (mirrorsPending d1') [Only 0]

-- | E9p (random schedules, seed 12 of 4 devices, check 5, chat-c41e: m2-14 twice on devices 3 and 4, the sent
-- message beside the copy of it, which was still in device_pending_copies). The second device keeps a message while
-- the first device, which has the conversation, is offline; the third device shows the copy of it. When the first
-- device is back, the second device sends the message, and the chat stops after the "done" was kept for one device
-- and before it was kept for the other (the trigger stands for the stop: it refuses the "done" for the device with
-- the largest id on the second device, as stopCopiesTo). Before E9p the row of the waiting message was gone by then,
-- and that device kept its copy for ever. Now the row and the "done" for every device are kept together: the row
-- stays, and after the start the "done" goes to every device. Each device has the message once, and no copy.
testDevicePendingDoneStop :: HasCallStack => TestParams -> IO ()
testDevicePendingDoneStop = withDevicesC shortWaitCfg 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
      t = "pc"
      copies d = query_' d "SELECT COUNT(1) FROM device_pending_copies"
      waiting d = query_' d "SELECT COUNT(1) FROM device_pending_sends"
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  labelled 3 (held d1) [Only 1]
  historiesCopied ds0
  stopDev 1
  void $ sendTimed d2 ("@cath " <> t) t
  labelled 4 (waiting d2) [Only 1]
  -- the third device shows the copy
  labelledFor 30 5 (copies d3) [Only 1]
  labelled 6 (sent d3 t) [Only 1]
  withCCTransaction d2 (`DB.execute_` "CREATE TEMP TRIGGER e9p_done BEFORE INSERT ON device_outbox WHEN NEW.device_id = (SELECT MAX(device_id) FROM devices) AND instr(CAST(NEW.body AS TEXT), '\"event\":\"pendingDone\"') > 0 BEGIN SELECT RAISE(ABORT, 'E9p: the chat stops here'); END")
  startDev 1
  d1' <- dev 1
  labelledFor 90 7 (rcvd cath t) [Only 1] `onException` leaseDiag [d1', d2]
  labelledFor 60 8 (sent d2 t) [Only 1]
  threadDelay 5000000
  -- the stop was made where it was meant: a device still has its copy
  c1 <- copies d1'
  c3 <- copies d3
  when (sum (map fromOnly (c1 <> c3)) < 1) $ expectationFailure $ "check 9: no device kept its copy, the trigger did not stop the done: " <> show (c1, c3)
  stopDev 2
  startDev 2
  d2' <- dev 2
  -- the copies are removed on every device
  forM_ [d1', d3] $ \d -> labelledFor 60 10 (copies d) [Only 0]
  labelledFor 60 11 (waiting d2') [Only 0]
  -- once on every device, and once at the contact
  threadDelay 3000000
  forM_ [d1', d2', d3] $ \d -> labelled 12 (sent d t) [Only 1]
  labelled 13 (rcvd cath t) [Only 1]

-- | E9d4b. The other order of the race of E9p: the thread that keeps a waiting message kept its row, and the
-- "pending" for the other devices after it; the lease could come between the two, and the flush sent the message and
-- kept the "done" before the "pending". A device then got the sent message, the "done" (no copy: nothing to remove)
-- and the "pending", and showed the copy beside the message for ever. The hook (setDevicePendingShareDelay) makes the
-- thread of the second device wait 60 seconds after it kept the message (before E9d4b: between the row and the
-- "pending"); the first device, which has the conversation, comes back in that time and gives it, and the second
-- device sends the message. When the wait ends, no device may show a copy of it.
testDevicePendingBeforeDone :: HasCallStack => TestParams -> IO ()
testDevicePendingBeforeDone = withDevicesC shortWaitCfg 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
      t = "pr"
      shareDelay = 60 :: Int
      copies d = query_' d "SELECT COUNT(1) FROM device_pending_copies"
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  labelled 3 (held d1) [Only 1]
  historiesCopied ds0
  stopDev 1
  (`finally` setDevicePendingShareDelay (chatController d2) Nothing) $ do
    setDevicePendingShareDelay (chatController d2) (Just shareDelay)
    t0 <- getCurrentTime
    void $ sendTimed d2 ("@cath " <> t) t
    labelled 4 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 1]
    startDev 1
    d1' <- dev 1
    labelledFor 90 5 (rcvd cath t) [Only 1] `onException` leaseDiag [d1', d2]
    -- the order was forced: the message was sent while the thread that kept it waited
    sentAt <- getCurrentTime
    let elapsed = realToFrac (diffUTCTime sentAt t0) :: Double
    when (elapsed >= fromIntegral shareDelay - 5) $ expectationFailure $ "check 6: the message was sent " <> show elapsed <> " s after it was kept, not in the wait of the hook: the order was not forced"
    -- the wait of the hook ends, and what the thread keeps after it has come to the devices
    threadDelay $ (shareDelay + 15) * 1000000 - round (elapsed * 1000000)
    forM_ [d1', d3] $ \d -> labelled 7 (copies d) [Only 0]
    forM_ [d1', d2, d3] $ \d -> labelled 8 (sent d t) [Only 1]
    labelled 9 (query_' d2 "SELECT COUNT(1) FROM device_pending_sends") [Only 0]
    labelled 10 (rcvd cath t) [Only 1]

-- | E9d4. The same for a group: a message of a member (a message of a group that comes again is dropped before its
-- item, at SEDuplicateGroupMessage) and a message that the user sends.
testDeviceStopWhileCopyingGroup :: HasCallStack => TestParams -> IO ()
testDeviceStopWhileCopyingGroup = withDevicesX 3 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
    labelledFor 60 3 (query_' d "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  -- the first device has the connections of the group
  labelled 4 (query_' d1 "SELECT COUNT(1) FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id WHERE c.group_member_id IS NOT NULL AND l.held = 0") [Only 0]
  historiesCopied ds0
  stopCopiesTo d1 ""
  cath `send` "#team gr"
  labelledFor 30 5 (rcvd d1 "gr") [Only 1]
  labelledFor 60 6 (rcvd d2 "gr") [Only 1]
  d1 `send` "#team gs"
  labelledFor 30 7 (rcvd cath "gs") [Only 1]
  labelledFor 60 8 (sent d2 "gs") [Only 1]
  threadDelay 3000000
  labelled 9 (rcvd d3 "gr") [Only 0] `onException` copyDiag [d1, d2, d3] "gr"
  labelled 10 (sent d3 "gs") [Only 0]
  labelled 11 (mirrorsPending d1) [Only 2]
  stopDev 1
  startDev 1
  d1' <- dev 1
  labelledFor 60 12 (rcvd d3 "gr") [Only 1]
  labelledFor 60 13 (sent d3 "gs") [Only 1]
  threadDelay 3000000
  forM_ [d1', d2, d3] $ \d -> do
    labelled 14 (rcvd d "gr") [Only 1]
    labelled 15 (sent d "gs") [Only 1]
  labelled 16 (rcvd cath "gs") [Only 1]
  labelledFor 30 17 (mirrorsPending d1') [Only 0]

-- | E9d4. The file of a message of the contact: the description comes in its own message after the item, and is given
-- to the devices when it is whole (mirrorRcvFileDescr). The copy of the item reaches all devices; the copy of the
-- description fails for the third device.
testDeviceStopWhileCopyingFile :: HasCallStack => TestParams -> IO ()
testDeviceStopWhileCopyingFile ps = withXFTPServer ps $ flip (withDevicesX 3 id [cathProfile] withCath) ps $ \Devs {dev, stopDev, startDev, devs} _ -> do
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  cath <- dev 4
  labelled 3 (held d1) [Only 1]
  historiesCopied ds0
  [Only aliceCtId] <- query_' cath "SELECT contact_id FROM contacts WHERE local_display_name = 'alice'"
  let itemFiles d = query_' d "SELECT COUNT(1) FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_text = 'f1' AND i.item_sent = 0"
  stopCopiesTo d1 " AND instr(CAST(NEW.body AS TEXT), '\"event\":\"file\"') > 0"
  cath `send` ("/_send @" <> show aliceCtId <> " json [{\"filePath\": \"./tests/fixtures/test.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"f1\"}}]")
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 4 (rcvd d "f1") [Only 1]
  labelledFor 60 5 (itemFiles d1) [Only 1]
  labelledFor 90 6 (itemFiles d2) [Only 1]
  threadDelay 3000000
  labelled 7 (itemFiles d3) [Only 0] `onException` copyDiag [d1, d2, d3] "f1"
  labelled 8 (mirrorsPending d1) [Only 1]
  stopDev 1
  startDev 1
  d1' <- dev 1
  labelledFor 60 9 (itemFiles d3) [Only 1]
  threadDelay 3000000
  forM_ [d1', d2, d3] $ \d -> do
    labelled 10 (rcvd d "f1") [Only 1]
    labelled 11 (itemFiles d) [Only 1]
  labelledFor 30 12 (mirrorsPending d1') [Only 0]

-- | E9d5: where the first device stops while it gives a file that the user sent to the other devices.
data SentFileStop
  = -- | after the item was kept and before its copies (so the copies of the description fail too): the triggers
    StopBeforeItem
  | -- | during the upload: a real stop, while the file server is away and the upload waits
    StopInUpload
  | -- | after the upload and before the copy of the description for the third device: the triggers
    StopBeforeDescr
  deriving (Eq, Show)

-- | E9d5. The first device sends a file (s-file.bin, 20000 bytes) to cath (or to the group "team" of cath and dan),
-- and stops while it gives it to the other devices: the item of the message (E9d4's record, device_mirror_pending),
-- and after the upload one description of the file for each device (the agent gives them once: they are kept in
-- device_snd_file_mirrors until the copy for the device is kept). The triggers stand for a stop between the copies
-- (stopCopiesTo); the stop during the upload is a real one. After the start every device has the item once and the
-- file (the devices download a sent file up to 32 MB), and no record is left.
testDeviceStopWhileCopyingSentFile :: HasCallStack => Bool -> SentFileStop -> TestParams -> IO ()
testDeviceStopWhileCopyingSentFile inGroup stop ps = withServer $ flip (withDevicesX 3 id profiles setup) ps $ \Devs {dev, stopDev, startDev, devs} os -> do
  let t = "s-file"
      src = groupTestContent t 20000
      contacts = take (length profiles) os
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
    when inGroup $ labelledFor 60 3 (query_' d "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  -- the first device has the conversation
  labelled 4 (if inGroup then groupConnsNotHeld d1 else map (\(Only h) -> Only (1 - h)) <$> held d1) [Only 0]
  historiesCopied ds0
  folders <- groupFileFolders ps (ds0 <> contacts)
  B.writeFile (head folders </> "s-file.bin") src
  chatRef <-
    if inGroup
      then ("#" <>) <$> groupIdOf d1
      else do
        [Only ctId] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
        pure ("@" <> show ctId)
  case stop of
    StopBeforeItem -> stopCopiesTo d1 ""
    StopBeforeDescr -> stopCopiesTo d1 " AND instr(CAST(NEW.body AS TEXT), '\"event\":\"file\"') > 0"
    StopInUpload -> pure ()
  d1 `send` ("/_send " <> chatRef <> " json [{\"filePath\": \"s-file.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"" <> t <> "\"}}]")
  forM_ contacts $ \c -> labelledFor 60 5 (rcvd c t) [Only 1]
  labelledFor 60 6 (sent d2 t) [Only 1]
  let complete k i d = labelledFor 120 k (sentFileState (folders !! (i - 1)) d t) [("snd_complete", Just (digestB src))]
      restart = do
        stopDev 1
        startDev 1
        d1' <- dev 1
        d1' `send` ("/_files_folder " <> head folders)
        pure d1'
  d1' <- case stop of
    StopInUpload -> do
      labelledFor 60 8 (sent d3 t) [Only 1]
      threadDelay 3000000
      -- the upload waits for the file server: no description yet, on any device
      labelled 9 ((\st -> length st == 1 && notElem "snd_complete" (map fst st)) <$> sentFileState (head folders) d1 t) True
      forM_ [(2, d2), (3, d3)] $ \(i, d) -> labelled 10 (sentFileState (folders !! (i - 1)) d t) []
      labelledFor 30 11 ((,) <$> mirrorsPending d1 <*> sndFileMirrors d1) ([Only 0], [Only 0])
      restart
    _ -> do
      complete 7 1 d1
      complete 7 2 d2
      threadDelay 3000000
      -- the stop was made where it was meant: the third device has no copy of the description (and of the item when
      -- the stop was before it), and the records stay
      labelled 8 (sent d3 t) [Only (if stop == StopBeforeItem then 0 else 1)] `onException` copyDiag [d1, d2, d3] t
      labelled 9 (sentFileState (folders !! 2) d3 t) []
      labelled 10 (mirrorsPending d1) [Only 1]
      labelled 11 (sndFileMirrors d1) [Only 1]
      restart
  (if stop == StopInUpload then withXFTPServer ps else id) $ do
    labelledFor 60 12 (sent d3 t) [Only 1]
    complete 13 1 d1'
    complete 13 2 d2
    complete 13 3 d3 `onException` copyDiag [d1', d2, d3] t
    -- once on every device, with one file; the message was not sent again
    threadDelay 3000000
    forM_ (zip [1 ..] [d1', d2, d3]) $ \(i, d) -> do
      labelled 14 (sent d t) [Only 1]
      labelled 15 (sentFileState (folders !! (i - 1)) d t) [("snd_complete", Just (digestB src))]
    forM_ contacts $ \c -> labelled 16 (rcvd c t) [Only 1]
    labelledFor 30 17 ((,) <$> mirrorsPending d1' <*> sndFileMirrors d1') ([Only 0], [Only 0])
  where
    withServer = if stop == StopInUpload then id else withXFTPServer ps
    profiles = if inGroup then [cathProfile, danProfile] else [cathProfile]
    setup :: HasCallStack => TestCC -> [TestCC] -> IO ()
    setup d1 os = if inGroup then createGroup3 "team" d1 (head os) (os !! 1) else withCath d1 os

-- | E9d5b. The first device sends a file (s-file.bin, 20000 bytes) to cath (or to the group "team" of cath and dan) and
-- stops after the agent gave the descriptions of the upload (SFDONE) and before the chat kept any of them: a trigger
-- makes the first write of SFDONE fail (the description of the sender), as when the chat stops there. Before, the upload
-- was deleted in the agent then, and its descriptions were lost for the contact (or the members) and for the devices.
-- Now the agent keeps it until the chat processed SFDONE, and the chat processes it again when it starts
-- (redoSndFilesDone): the contacts get the description, and every device has the file.
testDeviceStopAfterSentFileDone :: HasCallStack => Bool -> TestParams -> IO ()
testDeviceStopAfterSentFileDone inGroup ps = withXFTPServer ps $ flip (withDevicesX 3 id profiles setup) ps $ \Devs {dev, stopDev, startDev, devs} os -> do
  let t = "s-file"
      src = groupTestContent t 20000
      contacts = take (length profiles) os
  ds0 <- devs
  forM_ ds0 $ \d -> do
    labelled 1 (activeDevices d) [Only 2]
    labelledFor 30 2 (query_' d "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 2]
    when inGroup $ labelledFor 60 3 (query_' d "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  -- the first device has the conversation
  labelled 4 (if inGroup then groupConnsNotHeld d1 else map (\(Only h) -> Only (1 - h)) <$> held d1) [Only 0]
  historiesCopied ds0
  folders <- groupFileFolders ps (ds0 <> contacts)
  B.writeFile (head folders </> "s-file.bin") src
  chatRef <-
    if inGroup
      then ("#" <>) <$> groupIdOf d1
      else do
        [Only ctId] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
        pure ("@" <> show ctId)
  -- the stop: the first write of SFDONE for this file fails (the triggers end with the connection)
  withCCTransaction d1 (`DB.execute_` "CREATE TEMP TRIGGER e9d5b_done BEFORE UPDATE OF private_snd_file_descr ON files WHEN NEW.private_snd_file_descr IS NOT NULL AND OLD.file_name = 's-file.bin' BEGIN SELECT RAISE(ABORT, 'E9d5b: the chat stops here'); END")
  d1 `send` ("/_send " <> chatRef <> " json [{\"filePath\": \"s-file.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"" <> t <> "\"}}]")
  forM_ contacts $ \c -> labelledFor 60 5 (rcvd c t) [Only 1]
  forM_ [d2, d3] $ \d -> labelledFor 60 6 (sent d t) [Only 1]
  -- the upload is complete in the agent of the first device, and SFDONE was processed (and failed at the trigger)
  labelledFor 120 7 (completeUploads d1) [Only 1]
  threadDelay 3000000
  -- the agent still has the complete upload: the chat did not delete it
  labelled 8 (completeUploads d1) [Only 1]
  -- the stop was where it was meant: nothing of SFDONE was kept, and no one has the description
  labelled 9 (query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 's-file.bin' AND private_snd_file_descr IS NOT NULL") [Only 0]
  forM_ [(2, d2), (3, d3)] $ \(i, d) -> labelled 10 (sentFileState (folders !! (i - 1)) d t) []
  forM_ contacts $ \c -> labelled 11 (rcvdDescrs c t) [Only 0]
  stopDev 1
  startDev 1
  d1' <- dev 1
  d1' `send` ("/_files_folder " <> head folders)
  -- SFDONE again: the contacts get the description, and every device has the file
  forM_ contacts $ \c -> labelledFor 120 12 (rcvdDescrs c t) [Only 1]
  let complete k i d = labelledFor 120 k (sentFileState (folders !! (i - 1)) d t) [("snd_complete", Just (digestB src))]
  complete 13 1 d1'
  complete 13 2 d2
  complete 13 3 d3 `onException` copyDiag [d1', d2, d3] t
  -- once on every device, with one file; the message was not sent again
  threadDelay 3000000
  forM_ (zip [1 ..] [d1', d2, d3]) $ \(i, d) -> do
    labelled 14 (sent d t) [Only 1]
    labelled 15 (sentFileState (folders !! (i - 1)) d t) [("snd_complete", Just (digestB src))]
  forM_ contacts $ \c -> do
    labelled 16 (rcvd c t) [Only 1]
    labelled 16 (rcvdDescrs c t) [Only 1]
  -- the upload is deleted in the agent once SFDONE was processed, and no record of a copy is left
  labelledFor 30 17 (completeUploads d1') [Only 0]
  labelledFor 30 17 ((,) <$> mirrorsPending d1' <*> sndFileMirrors d1') ([Only 0], [Only 0])
  where
    profiles = if inGroup then [cathProfile, danProfile] else [cathProfile]
    setup :: HasCallStack => TestCC -> [TestCC] -> IO ()
    setup d1 os = if inGroup then createGroup3 "team" d1 (head os) (os !! 1) else withCath d1 os
    -- the complete uploads of s-file.bin that the agent keeps
    completeUploads :: TestCC -> IO [Only Int]
    completeUploads d = withCCAgentTransaction d (`DB.query_` "SELECT COUNT(1) FROM snd_files WHERE status = 'complete' AND path LIKE '%s-file.bin'")
    -- the received items with the text whose file has its whole description
    rcvdDescrs :: TestCC -> String -> IO [Only Int]
    rcvdDescrs c text = withCCTransaction c $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items i JOIN files f ON f.chat_item_id = i.chat_item_id JOIN rcv_files r ON r.file_id = f.file_id JOIN xftp_file_descriptions fd ON fd.file_descr_id = r.file_descr_id WHERE i.item_sent = 0 AND i.item_text = ? AND fd.file_descr_complete = 1" (Only text)

-- | E9d5: the status of the file of the message that the user sent with the text, and the digest of its content when
-- it is complete (read from the folder of the client): one for each file of the message. A device has the file of a
-- message that the user sent from another device when it downloaded it.
sentFileState :: FilePath -> TestCC -> String -> IO [(String, Maybe B.ByteString)]
sentFileState folder cc text = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT f.ci_file_status, f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_sent = 1 AND i.item_text = ?" (Only text)) :: IO [(String, Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
  forM rows $ \(st, path_, key, nonce) -> do
    let s = takeWhile (/= ' ') st
    c <- case path_ of
      Just path
        | s == "snd_complete" ->
            either (const Nothing) (Just . digestB . LB.toStrict) <$> runExceptT (CF.readFile $ CryptoFile (folder </> path) (CFArgs <$> key <*> nonce))
      _ -> pure Nothing
    pure (s, c)

sndFileMirrors :: TestCC -> IO [Only Int]
sndFileMirrors d = query_' d "SELECT COUNT(1) FROM device_snd_file_mirrors"

-- | E9d4: on the device, the copies for the device with the largest id (the third device, added last) that match the
-- condition fail, and so does the deletion of the records of the copies (device_mirror_pending), as when the chat stops
-- between the copies. The triggers end with the connection: startTestChat opens new ones.
stopCopiesTo :: TestCC -> Query -> IO ()
stopCopiesTo d cond = do
  withCCTransaction d (`DB.execute_` ("CREATE TEMP TRIGGER e9d4_copy BEFORE INSERT ON device_outbox WHEN NEW.device_id = (SELECT MAX(device_id) FROM devices)" <> cond <> " BEGIN SELECT RAISE(ABORT, 'E9d4: the chat stops here'); END"))
  withCCTransaction d (`DB.execute_` "CREATE TEMP TRIGGER e9d4_unmark BEFORE DELETE ON device_mirror_pending BEGIN SELECT RAISE(ABORT, 'E9d4: the chat stops here'); END")

-- | E9d4: the background copy of the history (E9h) has ended on every device. Until then the third device asks
-- another device for the last messages of a conversation that it has none of: an answer of the second device after
-- the message of the test gives the message to the third device without the copy that the test stops (round 1, c25:
-- check 6 of testDeviceStopWhileCopyingSent). Check 2: the devices are not ready.
historiesCopied :: HasCallStack => [TestCC] -> IO ()
historiesCopied ds = forM_ ds $ \d -> labelledFor 120 2 (query_' d "SELECT (SELECT COUNT(1) FROM device_history WHERE complete = 0 OR req_id IS NOT NULL) + (SELECT COUNT(1) FROM device_history_chats WHERE complete = 0 OR req_id IS NOT NULL)") [Only 0]

-- | E9d4, for a check that the third device has no copy yet: where a copy of the item with the text could have come
-- from. Each device: the numbered messages it keeps for each device that mention the text (they are deleted when
-- acknowledged), the numbers it sent to and accepted from each device, the state of its history copy, and its items
-- with the text.
copyDiag :: [TestCC] -> String -> IO ()
copyDiag ds t = forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> handle (\e -> putStrLn ("DIAG device " <> show i <> " not read: " <> show (e :: SomeException))) $ do
  let textJson = "\"text\":\"" <> t <> "\""
  outbox <- withCCTransaction d (\db -> DB.query db "SELECT device_id, seq, substr(CAST(body AS TEXT), 1, 24), agent_msg_id IS NOT NULL FROM device_outbox WHERE instr(CAST(body AS TEXT), ?) > 0 ORDER BY device_id, seq" (Only textJson)) :: IO [(Int, Int, String, Int)]
  seqs <- withCCTransaction d (\db -> DB.query_ db "SELECT device_id, snd_seq, snd_acked, rcv_seq FROM devices ORDER BY device_id") :: IO [(Int, Int, Int, Int)]
  hist <- withCCTransaction d (\db -> DB.query_ db "SELECT contact_id, complete, req_device_id, req_at, updated_at FROM device_history ORDER BY contact_id") :: IO [(Int, Int, Maybe Int, Maybe String, String)]
  histChats <- withCCTransaction d (\db -> DB.query_ db "SELECT chat_type, chat_id, complete, req_device_id, req_at FROM device_history_chats ORDER BY chat_type, chat_id") :: IO [(String, Int, Int, Maybe Int, Maybe String)]
  items <- withCCTransaction d (\db -> DB.query db "SELECT chat_item_id, item_sent, hex(shared_msg_id), created_at, (SELECT COUNT(1) FROM chat_item_messages m WHERE m.chat_item_id = chat_items.chat_item_id) FROM chat_items WHERE item_text = ?" (Only t)) :: IO [(Int, Int, Maybe String, String, Int)]
  putStrLn $ "DIAG device " <> show i <> " '" <> t <> "': outbox rows (device, seq, start, given) " <> show outbox <> ", devices (id, sent, acked by it, accepted from it) " <> show seqs <> ", history (contact, complete, asked device, asked at, updated) " <> show hist <> ", history of groups/notes " <> show histChats <> ", items (id, sent, shared id, created, messages: 0 = a copy from a device) " <> show items

mirrorsPending :: TestCC -> IO [Only Int]
mirrorsPending d = query_' d "SELECT COUNT(1) FROM device_mirror_pending"

-- the numbered messages between the devices, for a test that failed
outboxDiag :: [TestCC] -> IO ()
outboxDiag ds = forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> handle (\e -> putStrLn ("DIAG device " <> show i <> " not read: " <> show (e :: SomeException))) $ do
  devs <- withCCTransaction d (\db -> DB.query_ db "SELECT device_id, CAST(device_status AS TEXT), flow, snd_seq, snd_acked, rcv_seq, (SELECT COUNT(1) FROM device_outbox o WHERE o.device_id = devices.device_id), (SELECT COUNT(1) FROM device_outbox o WHERE o.device_id = devices.device_id AND o.agent_msg_id IS NOT NULL) FROM devices ORDER BY device_id") :: IO [(Int, String, Int, Int, Int, Int, Int, Int)]
  putStrLn $ "DIAG device " <> show i <> " devices (id, status, flow, sent, acked, received, waiting, given): " <> show devs
  sndBundles <- withCCTransaction d (\db -> DB.query_ db "SELECT b.file_id, b.device_id, b.from_seq, b.to_seq, b.sent, b.hold_until IS NOT NULL, COALESCE(f.cancelled, 0) FROM device_snd_bundles b LEFT JOIN files f ON f.file_id = b.file_id ORDER BY b.file_id") :: IO [(Int, Int, Int, Int, Int, Int, Int)]
  rcvBundles <- withCCTransaction d (\db -> DB.query_ db "SELECT file_id, device_id, to_seq, COALESCE(applied, -1) FROM device_rcv_bundles ORDER BY file_id") :: IO [(Int, Int, Int, Int)]
  bundleFiles <- withCCTransaction d (\db -> DB.query_ db "SELECT file_id, COALESCE(cancelled, 0), CAST(ci_file_status AS TEXT) FROM files WHERE file_name = 'device-bundle' ORDER BY file_id") :: IO [(Int, Int, String)]
  putStrLn $ "DIAG device " <> show i <> " bundles made (file, device, from, to, upload ended, held, cancelled): " <> show sndBundles <> ", downloaded (file, device, to, new messages or -1): " <> show rcvBundles <> ", files (file, cancelled, status): " <> show bundleFiles

-- the state of the lease in the agents of the devices, for a test that failed
-- | The messages from the devices that the client did not acknowledge: they close the fence of the holder.
unackedDiag :: Int -> TestCC -> IO ()
unackedDiag i d = do
  rows <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT hex(substr(m.conn_id, 1, 4)), m.internal_id, m.internal_ts, r.user_ack, r.receive_attempts, hex(substr(q.rcv_id, 1, 4)) || ':' || hex(substr(r.broker_id, 1, 4)), CAST(m.msg_type AS TEXT) FROM messages m JOIN rcv_messages r ON r.conn_id = m.conn_id AND r.internal_id = m.internal_id LEFT JOIN rcv_queues q ON q.conn_id = r.conn_id AND q.rcv_queue_id = r.rcv_queue_id WHERE m.conn_id IN (SELECT conn_id FROM device_conns) ORDER BY m.internal_ts") :: IO [(String, Int, String, Maybe Int, Int, Maybe String, Maybe String)]
  putStrLn $ "DIAG device " <> show i <> " unacknowledged from devices (conn, id, received, user ack, attempts, queue:message, type): " <> show rows

leaseDiag :: [TestCC] -> IO ()
leaseDiag ds = forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
  h <- held d
  waiting <- query_' d "SELECT COUNT(1) FROM device_pending_sends"
  leases <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT holds, epoch_n FROM conn_leases") :: IO [(Int, Int)]
  logs <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT log_ts, log_event, epoch_n FROM lease_log ORDER BY lease_log_id DESC LIMIT 20") :: IO [(String, String, Int)]
  dels <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), COUNT(1) FROM snd_message_deliveries WHERE failed = 0 GROUP BY 1") :: IO [(Int, Int)]
  cmds <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), CAST(command_tag AS TEXT), COUNT(1) FROM commands WHERE failed = 0 GROUP BY 1, 2") :: IO [(Int, String, Int)]
  grants <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT COUNT(1) FROM lease_grants") :: IO [Only Int]
  ls <- filter (\l -> "error" `isInfixOf` l) <$> allLines d
  -- the commands that wait, and the receiving queues: why an acknowledgement waits (rotation test)
  cmdRows <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT command_id, conn_id IN (SELECT conn_id FROM device_conns), CAST(command_tag AS TEXT), host, port, created_at FROM commands WHERE failed = 0 ORDER BY command_id") :: IO [(Int, Int, String, Maybe String, Maybe String, String)]
  unackedDiag i d
  rqs <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), rcv_queue_id, rcv_primary, replace_rcv_queue_id, status, switch_status, deleted, port FROM rcv_queues ORDER BY conn_id, rcv_queue_id") :: IO [(Int, Int, Int, Maybe Int, String, Maybe String, Int, String)]
  now <- getCurrentTime
  putStrLn $ "DIAG device " <> show i <> " at " <> show now <> ": commands (id, to a device, tag, host, port, created) " <> show cmdRows <> ", receiving queues (to a device, id, primary, replaces, status, switch, deleted, port) " <> show rqs
  putStrLn $ "DIAG device " <> show i <> ": held " <> show h <> ", pending sends " <> show waiting <> ", leases (holds, epoch) " <> show leases <> ", deliveries waiting (to a device, count) " <> show dels <> ", commands waiting " <> show cmds <> ", grants waiting " <> show grants <> ", log " <> show logs <> ", error lines " <> show (take 8 ls)

-- | A group with two other members under load: in a round one device (another one in each round) sends `k`
-- messages to the group while both members send `k` messages each, so the connections of the group move between the
-- devices while its members write. At the end each member has every message of the devices once, the messages of one
-- device in order, and each device has every message of every device and of both members once, in order.
testDeviceGroupTraffic :: HasCallStack => Int -> Int -> Int -> TestParams -> IO ()
testDeviceGroupTraffic n rounds k = withDevicesX n id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {devs} os -> do
  ds <- devs
  let cath = head os
      dan = os !! 1
  forM_ ds $ \d -> do
    activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
    query_' d "SELECT COUNT(1) FROM groups g JOIN users u ON u.user_id = g.user_id WHERE u.local_display_name = 'alice'" `shouldEventuallyReturn` [Only 1]
    query_' d "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')" `shouldEventuallyReturn` [Only 2]
  threadDelay 2000000
  let sender r = (r * 7 + r `div` 3) `mod` n
      texts i = concat [["g" <> show (i + 1) <> "-" <> show r <> "-" <> show m | m <- [1 .. k]] | r <- [1 .. rounds], sender r == i]
      memberTexts c = [c : '-' : show m | m <- [1 .. rounds * k]]
  forM_ [1 .. rounds] $ \r -> do
    let i = sender r
        b = (r - 1) * k
    mapConcurrently_ id
      [ forM_ [1 .. k] $ \m -> (ds !! i) `send` ("#team g" <> show (i + 1) <> "-" <> show r <> "-" <> show m),
        forM_ [b + 1 .. b + k] $ \m -> cath `send` ("#team c-" <> show m),
        forM_ [b + 1 .. b + k] $ \m -> dan `send` ("#team n-" <> show m)
      ]
    (forM_ [cath, dan] $ \c -> waitFor 180 (countLike c "g_-%" False) (r * k)) `onException` do
      putStrLn $ "DIAG round " <> show r <> ", sender " <> show (i + 1)
      forM_ (zip [1 :: Int ..] ds) $ \(j, d) -> do
        notHeld <- query_' d "SELECT COUNT(1) FROM device_leases WHERE held = 0"
        ls <- filter (\l -> any (`isInfixOf` l) ["error", "HELD", "another device of yours has this group"]) <$> allLines d
        putStrLn $ "DIAG device " <> show j <> ": connections not held " <> show notHeld <> ", error lines " <> show (take 8 ls)
      forM_ [("cath", cath), ("dan", dan)] $ \(name, c) -> do
        got <- withCCTransaction c (`DB.query_` "SELECT item_text FROM chat_items WHERE item_text LIKE 'g_-%' AND item_sent = 0 ORDER BY chat_item_id DESC LIMIT 12") :: IO [Only String]
        putStrLn $ "DIAG " <> name <> ": the last messages of the devices " <> show (map fromOnly got)
  let total = rounds * k
  putStrLn $ "group traffic: " <> show n <> " devices, " <> show total <> " messages of the devices, " <> show (2 * total) <> " of the members"
  forM_ ds $ \d -> do
    waitFor 180 (countLike d "g_-%" True) total
    waitFor 180 (countLike d "c-%" False) total
    waitFor 180 (countLike d "n-%" False) total
  waitFor 180 (countLike cath "n-%" False) total
  waitFor 180 (countLike dan "c-%" False) total
  threadDelay 2000000
  let inOrder who expected got = unless (got == expected) $ expectationFailure $ who <> ": " <> describeDiff expected got
  forM_ [("cath", cath), ("dan", dan)] $ \(name, c) -> do
    got <- textsLike c "g_-%" False
    length got `shouldBe` total
    forM_ [0 .. n - 1] $ \i -> inOrder (name <> ", the messages of device " <> show (i + 1)) (texts i) (filter (("g" <> show (i + 1) <> "-") `isPrefixOf`) got)
  forM_ (zip [1 :: Int ..] ds) $ \(j, d) -> do
    got <- textsLike d "g_-%" True
    length got `shouldBe` total
    forM_ [0 .. n - 1] $ \i -> inOrder ("device " <> show j <> ", the messages of device " <> show (i + 1)) (texts i) (filter (("g" <> show (i + 1) <> "-") `isPrefixOf`) got)
    textsLike d "c-%" False >>= inOrder ("device " <> show j <> ", the messages of cath") (memberTexts 'c')
    textsLike d "n-%" False >>= inOrder ("device " <> show j <> ", the messages of dan") (memberTexts 'n')
  noErrors (ds <> os)

-- | Files while the conversation moves: in a round each device sends an image to the contact, then the contact sends
-- one. At the end every device has every file, sent and received, with the content that was sent, and so has the contact.
testDeviceFileTraffic :: HasCallStack => Int -> Int -> TestParams -> IO ()
testDeviceFileTraffic n rounds ps = withXFTPServer ps $ flip (withDevicesX n (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile] withCath) ps $ \Devs {devs} os -> do
  ds <- devs
  let cath = head os
      folder i = "./tests/tmp/dev" <> show (i :: Int) <> "_files"
      ctId cc name = do
        [Only i] <- withCCTransaction cc (\db -> DB.query db "SELECT contact_id FROM contacts WHERE local_display_name = ?" (Only (name :: String))) :: IO [Only Int]
        pure (show i)
      files cc isSent status = do
        [Only c] <- withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.contact_id IS NOT NULL AND i.item_sent = ? AND f.ci_file_status = ?" (if isSent then 1 else 0 :: Int, status :: String)) :: IO [Only Int]
        pure c
      contents i cc = do
        rows <- withCCTransaction cc (\db -> DB.query_ db "SELECT f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.contact_id IS NOT NULL") :: IO [(Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
        forM rows $ \(path_, key, nonce) -> case path_ of
          Nothing -> pure Nothing
          Just path -> do
            r <- runExceptT $ CF.readFile $ CryptoFile (folder i </> path) (CFArgs <$> key <*> nonce)
            either (\e -> error $ show e) (pure . Just . LB.toStrict) r
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
  forM_ (zip [1 ..] (ds <> [cath])) $ \(i, cc) -> do
    createDirectoryIfMissing True (folder i)
    cc `send` ("/_files_folder " <> folder i)
    -- a client with a folder for its files sends the files of this folder
    B.readFile "./tests/fixtures/test.jpg" >>= B.writeFile (folder i </> "test.jpg")
  src <- B.readFile "./tests/fixtures/test.jpg"
  let preview = B.unpack $ B64.encode $ B.take 9900 src
      image = "json [{\"filePath\": \"test.jpg\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/jpg;base64," <> preview <> "\"}}]"
      failed = do
        leaseDiag ds
        forM_ (zip [1 :: Int ..] (ds <> [cath])) $ \(i, cc) -> do
          rows <- withCCTransaction cc (\db -> DB.query_ db "SELECT i.item_sent, f.ci_file_status, f.file_size, f.file_path FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id") :: IO [(Int, String, Int, Maybe String)]
          ls <- allLines cc
          putStrLn $ "DIAG client " <> show i <> " files (sent, status, size, path): " <> show rows <> ", last lines " <> show (map (take 160) $ reverse $ take 8 $ reverse ls)
  ca <- ctId cath "alice"
  forM_ [1 .. rounds] $ \r -> do
    forM_ (zip [1 ..] ds) $ \(i, d) -> do
      c <- ctId d "cath"
      d `send` ("/_send @" <> c <> " " <> image)
      waitFor 120 (files cath False "rcv_complete") ((r - 1) * n + i) `onException` (putStrLn ("DIAG round " <> show r <> ", file of device " <> show i) >> failed)
    cath `send` ("/_send @" <> ca <> " " <> image)
    forM_ ds $ \d -> waitFor 120 (files d False "rcv_complete") r `onException` (putStrLn ("DIAG round " <> show r <> ", file of the contact") >> failed)
  forM_ (zip [1 ..] ds) $ \(i, d) -> do
    waitFor 180 (files d True "snd_complete") (rounds * n) `onException` failed
    cs <- contents i d
    length cs `shouldBe` rounds * (n + 1)
    unless (all (== Just src) cs) $ expectationFailure $ "device " <> show i <> ": " <> show (length $ filter (/= Just src) cs) <> " files with another content"
  cs <- contents (n + 1) cath
  length (filter (== Just src) cs) `shouldBe` rounds * (n + 1)
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1

-- | E9h5g. The upload of a file that the first device sent to the group ends after the second device took the
-- connections of the group (it sent to the group in between; the file server was away until then): the agent
-- refuses the description on the connections of both members. The description waits for each connection, without
-- an error (12), the first device takes the connections back (9) and sends it, and each member gets the file with
-- its content (7). Before, the description was lost and the file stayed accepted on the members for good (the same
-- gap as c44628ba for a contact).
testDeviceGroupFileDescrWaits :: HasCallStack => TestParams -> IO ()
testDeviceGroupFileDescrWaits ps = flip (withDevicesX 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1))) ps $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      src = groupTestContent "g-file" 20000
  d1 <- dev 1
  d2 <- dev 2
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  folders <- groupFileFolders ps [d1, d2, cath, dan]
  B.writeFile (head folders </> "g-file.bin") src
  g1 <- groupIdOf d1
  d1 `send` "#team before"
  forM_ [cath, dan] $ \c -> labelledFor 60 2 (rcvd c "before") [Only 1]
  -- the file server is away: the message of the file goes, its upload waits
  d1 `send` ("/_send #" <> g1 <> " json [{\"filePath\": \"g-file.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"g-file\"}}]")
  forM_ [cath, dan] $ \c -> labelledFor 60 3 (rcvd c "g-file") [Only 1]
  -- the second device takes the connections of the group
  d2 `send` "#team taken"
  forM_ [cath, dan] $ \c -> labelledFor 60 4 (rcvd c "taken") [Only 1]
  labelledFor 60 5 (groupConnsNotHeld d1) [Only 2]
  forM_ [(2, cath), (3, dan)] $ \(i, c) -> labelled 6 (map fst <$> groupFileState (folders !! i) c "g-file") ["rcv_accepted"]
  withXFTPServer ps $ do
    -- the upload ends: the description waits for the connections, the first device takes them back and sends it
    forM_ [(2, cath), (3, dan)] $ \(i, c) ->
      labelledFor 120 7 (groupFileState (folders !! i) c "g-file") [("rcv_complete", Just (digestB src))] `onException` leaseDiag [d1, d2]
    labelledFor 60 8 (query_' d1 "SELECT COUNT(1) FROM device_group_file_descrs") [Only 0]
    labelledFor 60 9 (groupConnsNotHeld d1) [Only 0]
    labelled 10 (groupFileState (head folders) d1 "g-file") [("snd_complete", Just (digestB src))]
    labelledFor 120 11 (groupFileState (folders !! 1) d2 "g-file") [("snd_complete", Just (digestB src))]
  -- the refusal of the agent is not shown
  labelled 12 (filter ("NOT_HELD" `isInfixOf`) <$> allLines d1) []
  noErrors [d2, cath, dan]

-- | E9h5g. A member (cath) sends an image to the group while the file server is away: its message comes to the
-- first device, which has the connections of the group and keeps the file (4); the second device has the message
-- without the file (5). The second device takes the connections (7), and the server is back: the description of
-- cath comes to the second device, which gives it to the first one; the first device downloads the image (8) and
-- gives the whole description to the second device as for any file that it received, which downloads it too (9).
-- Before, the second device dropped the description (the file was not found) and the image stayed accepted on the
-- first device (the same gap as b61e26f8 for a contact).
testDeviceGroupFileDescrRelayed :: HasCallStack => TestParams -> IO ()
testDeviceGroupFileDescrRelayed ps = flip (withDevicesX 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1))) ps $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      src = groupTestContent "g-img" 30000
  d1 <- dev 1
  d2 <- dev 2
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  folders <- groupFileFolders ps [d1, d2, cath, dan]
  B.writeFile (folders !! 2 </> "g-img.jpg") src
  gc <- groupIdOf cath
  d1 `send` "#team before"
  forM_ [cath, dan] $ \c -> labelledFor 60 2 (rcvd c "before") [Only 1]
  cath `send` ("/_send #" <> gc <> " json [{\"filePath\": \"g-img.jpg\", \"msgContent\": {\"type\": \"image\", \"text\": \"g-img\", \"image\": \"data:image/jpg;base64," <> B.unpack (B64.encode "e9h5g preview") <> "\"}}]")
  forM_ [d1, d2, dan] $ \c -> labelledFor 60 3 (rcvd c "g-img") [Only 1]
  labelled 4 (map fst <$> groupFileState (head folders) d1 "g-img") ["rcv_accepted"]
  labelled 5 (groupFileState (folders !! 1) d2 "g-img") []
  -- the second device takes the connections of the group
  d2 `send` "#team taken"
  forM_ [cath, dan] $ \c -> labelledFor 60 6 (rcvd c "taken") [Only 1]
  labelledFor 60 7 (groupConnsNotHeld d1) [Only 2]
  withXFTPServer ps $ do
    labelledFor 120 8 (groupFileState (head folders) d1 "g-img") [("rcv_complete", Just (digestB src))] `onException` leaseDiag [d1, d2]
    labelledFor 120 9 (groupFileState (folders !! 1) d2 "g-img") [("rcv_complete", Just (digestB src))]
    labelledFor 120 10 (groupFileState (folders !! 3) dan "g-img") [("rcv_complete", Just (digestB src))]
    forM_ [d1, d2] $ \d -> labelledFor 60 11 (query_' d "SELECT COUNT(1) FROM device_files") [Only 0]
  noErrors [d1, d2, dan]

-- | E9h5g2. Dan has no connection with cath: the user (the host, an owner) forwards the messages of cath to dan, on
-- the device that gets them (1-3; the forwarding of the first device, as upstream). Cath sends an image while the file
-- server is away: the first device has its message, forwards it to dan and keeps the file (4, 5); the second device
-- has the message without the file (6), or, with noItem, not at all (6: it is deleted there, as when the message
-- comes to it later). The second device takes the connections of the group (7), and the server is back: the
-- description of cath comes to the second device, which gives it to the first one (9) and forwards it to dan, who
-- downloads the image (8): with the message on the device in its scope at once, without it after the first device
-- said the scope (DCMGroupFileDescrFwd). Nothing waits for an answer after that (10), no download waits (11). Before,
-- the second device did not forward the part, and dan had the image accepted for good (a single-device host forwards
-- it).
testDeviceGroupFileDescrForwarded :: HasCallStack => Bool -> TestParams -> IO ()
testDeviceGroupFileDescrForwarded noItem ps = flip (withDevicesX 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1))) ps $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      src = groupTestContent "f-img" 30000
  d1 <- dev 1
  d2 <- dev 2
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  folders <- groupFileFolders ps [d1, d2, cath, dan]
  B.writeFile (folders !! 2 </> "f-img.jpg") src
  gc <- groupIdOf cath
  d1 `send` "#team before"
  forM_ [cath, dan] $ \c -> labelledFor 60 2 (rcvd c "before") [Only 1]
  hostForwards [d1, d2] cath dan
  cath `send` "#team f-text"
  labelledFor 60 3 (forwardedRcvd dan "f-text") [Only 1]
  cath `send` ("/_send #" <> gc <> " json [{\"filePath\": \"f-img.jpg\", \"msgContent\": {\"type\": \"image\", \"text\": \"f-img\", \"image\": \"data:image/jpg;base64," <> B.unpack (B64.encode "e9h5g2 preview") <> "\"}}]")
  forM_ [d1, d2] $ \c -> labelledFor 60 4 (rcvd c "f-img") [Only 1]
  labelledFor 60 4 (forwardedRcvd dan "f-img") [Only 1]
  labelled 5 (map fst <$> groupFileState (head folders) d1 "f-img") ["rcv_accepted"]
  labelled 6 (groupFileState (folders !! 1) d2 "f-img") []
  when noItem $ do
    withCCTransaction d2 (`DB.execute_` "DELETE FROM chat_items WHERE item_text = 'f-img'")
    labelled 6 (rcvd d2 "f-img") [Only 0]
  -- the second device takes the connections of the group
  d2 `send` "#team taken"
  forM_ [cath, dan] $ \c -> labelledFor 60 7 (rcvd c "taken") [Only 1]
  labelledFor 60 7 (groupConnsNotHeld d1) [Only 2]
  labelled 7 (cathToDan d2) MRIntroduced
  withXFTPServer ps $ do
    labelledFor 120 8 (groupFileState (folders !! 3) dan "f-img") [("rcv_complete", Just (digestB src))] `onException` leaseDiag [d1, d2]
    labelledFor 120 9 (groupFileState (head folders) d1 "f-img") [("rcv_complete", Just (digestB src))]
    labelledFor 60 10 (query_' d2 "SELECT COUNT(1) FROM device_group_fwd_descrs") [Only 0]
    -- (without the message the second device may keep the description that the first one gave)
    forM_ (if noItem then [d1] else [d1, d2]) $ \d -> labelledFor 60 11 (query_' d "SELECT COUNT(1) FROM device_files") [Only 0]
  noErrors [d1, d2, dan]

-- | E9h5g2. As testDeviceGroupFileDescrForwarded, for a message that cath, an owner now (1-3), sends as the group: it is
-- a message of the channel on the first device and on dan (4), and it is not given to the second device (5,
-- mirrorGroupRcvItem). The second device takes the group (6), and the description comes to it: the first device adds
-- it to its file (7; before, it dropped a relayed part of a message of the channel) and says the scope, sent as the
-- group; the second device forwards it to dan as the group (8, as the host forwards the message itself). Nothing
-- waits (9).
testDeviceGroupChannelFileDescrForwarded :: HasCallStack => TestParams -> IO ()
testDeviceGroupChannelFileDescrForwarded ps = flip (withDevicesX 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1))) ps $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      src = groupTestContent "f-ch" 30000
      cathRole cc = withCCTransaction cc (\db -> DB.query_ db "SELECT member_role FROM group_members WHERE local_display_name = 'cath'") :: IO [Only String]
  d1 <- dev 1
  d2 <- dev 2
  folders <- groupFileFolders ps [d1, d2, cath, dan]
  B.writeFile (folders !! 2 </> "f-ch.jpg") src
  gc <- groupIdOf cath
  d1 `send` "#team before"
  forM_ [cath, dan] $ \c -> labelledFor 60 1 (rcvd c "before") [Only 1]
  hostForwards [d1, d2] cath dan
  d1 `send` "/mr #team cath owner"
  forM_ [d1, d2, dan] $ \c -> labelledFor 60 2 (cathRole c) [Only "owner"]
  labelledFor 60 2 (withCCTransaction cath (\db -> DB.query_ db "SELECT member_role FROM group_members WHERE member_category = 'user'") :: IO [Only String]) [Only "owner"]
  cath `send` "#team f-text"
  labelledFor 60 3 (forwardedRcvd dan "f-text") [Only 1]
  cath `send` ("/_send #" <> gc <> "(as_group=on) json [{\"filePath\": \"f-ch.jpg\", \"msgContent\": {\"type\": \"image\", \"text\": \"f-ch\", \"image\": \"data:image/jpg;base64," <> B.unpack (B64.encode "e9h5g2 preview") <> "\"}}]")
  forM_ [d1, dan] $ \c -> labelledFor 60 4 (query_' c "SELECT COUNT(1) FROM chat_items WHERE item_text = 'f-ch' AND item_sent = 0 AND show_group_as_sender = 1") [Only 1]
  labelled 4 (map fst <$> groupFileState (head folders) d1 "f-ch") ["rcv_accepted"]
  labelled 5 (rcvd d2 "f-ch") [Only 0]
  d2 `send` "#team taken"
  forM_ [cath, dan] $ \c -> labelledFor 60 6 (rcvd c "taken") [Only 1]
  labelledFor 60 6 (groupConnsNotHeld d1) [Only 2]
  labelled 6 (cathToDan d2) MRIntroduced
  withXFTPServer ps $ do
    labelledFor 120 7 (groupFileState (head folders) d1 "f-ch") [("rcv_complete", Just (digestB src))] `onException` leaseDiag [d1, d2]
    labelledFor 120 8 (groupFileState (folders !! 3) dan "f-ch") [("rcv_complete", Just (digestB src))]
    labelledFor 60 9 (query_' d2 "SELECT COUNT(1) FROM device_group_fwd_descrs") [Only 0]
  noErrors [d1, d2, dan]

-- | E9h5g3. Cath and dan are not connected, and the user (the host) forwards the messages of each to the other
-- (hostForwards, 2). The connections of the group are split between the devices: the second device takes them all
-- (3), then the first device asks for the connection of cath only (4), so the first device has cath's connection and
-- the second one dan's (5). Cath sends six messages: they come to the first device (6), whose delivery job forwards
-- them to dan on a connection that the second device has, and the agent refuses them (CONN NOT_HELD). Before, the
-- job ignored the refusals and dan never got them (a host with one device forwards them). Now they wait on the first
-- device for dan's connection, which it asks for and gets, and dan gets each message once, forwarded (7), in the
-- order cath sent them (8); nothing waits (9), the first device has dan's connection now (10), and the refusals are
-- not shown (11). A message after that comes to dan once too (12), and nothing came twice meanwhile (13).
testDeviceGroupFwdNotHeld :: HasCallStack => TestParams -> IO ()
testDeviceGroupFwdNotHeld ps = flip (withDevicesX 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1))) ps $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      msgs = ["g3-fwd-" <> show i | i <- [1 :: Int .. 6]]
      danFwds = map fromOnly <$> withCCTransaction dan (\db -> DB.query_ db "SELECT item_text FROM chat_items WHERE item_text LIKE 'g3-fwd-%' AND item_sent = 0 AND forwarded_by_group_member_id IS NOT NULL ORDER BY chat_item_id") :: IO [String]
      fwdRows d = query_' d "SELECT COUNT(1) FROM device_group_fwds"
  d1 <- dev 1
  d2 <- dev 2
  -- check 1: the second device has the group with both members
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only 2]
  -- check 2: the members got a message of the host, then they depend on it for each other's messages
  d1 `send` "#team before"
  forM_ [cath, dan] $ \c -> labelledFor 60 2 (rcvd c "before") [Only 1]
  hostForwards [d1, d2] cath dan
  cath `send` "#team g3-first"
  labelledFor 60 2 (forwardedRcvd dan "g3-first") [Only 1]
  cathConn <- memberConnOn d1 "cath"
  danConn <- memberConnOn d1 "dan"
  -- check 3: the second device takes the connections of the group
  d2 `send` "#team taken"
  forM_ [cath, dan] $ \c -> labelledFor 60 3 (rcvd c "taken") [Only 1]
  labelledFor 60 3 (groupConnsNotHeld d1) [Only 2]
  -- check 4: the first device asks for the connection of cath only
  [Only auId] <- withCCTransaction d1 (\db -> DB.query_ db "SELECT agent_user_id FROM users WHERE local_display_name = 'alice'") :: IO [Only Int64]
  runExceptT (requestConnection (smpAgent $ chatController d1) auId cathConn) >>= either (\e -> expectationFailure $ "check 4: the first device could not ask for the connection of cath: " <> show e) pure
  labelledFor 120 4 (agentHolds d1 cathConn) True `onException` leaseDiag [d1, d2]
  -- check 5: the first device has cath's connection and not dan's, the second device dan's and not cath's
  labelledFor 60 5 (mapM (agentHolds d1) [cathConn, danConn]) [True, False]
  labelledFor 60 5 (mapM (agentHolds d2) [cathConn, danConn]) [False, True]
  labelledFor 60 5 (groupConnsNotHeld d1) [Only 1]
  -- check 6: cath's messages come to the first device
  forM_ msgs $ \m -> cath `send` ("#team " <> m)
  forM_ msgs $ \m -> labelledFor 60 6 (rcvd d1 m) [Only 1]
  -- check 7: dan gets each one, forwarded, once
  forM_ msgs $ \m -> labelledFor 120 7 (forwardedRcvd dan m) [Only 1] `onException` leaseDiag [d1, d2]
  -- check 8: in the order cath sent them
  labelled 8 danFwds msgs
  -- check 9: nothing waits on the first device
  labelledFor 60 9 (fwdRows d1) [Only 0]
  labelled 9 (fwdRows d2) [Only 0]
  -- check 10: the first device took dan's connection to forward them
  labelledFor 60 10 (agentHolds d1 danConn) True
  -- check 11: the refusals of the agent are not shown
  labelled 11 (filter ("NOT_HELD" `isInfixOf`) <$> allLines d1) []
  -- check 12: a message after that comes to dan once
  cath `send` "#team g3-after"
  labelledFor 60 12 (forwardedRcvd dan "g3-after") [Only 1]
  -- check 13: nothing came twice meanwhile
  threadDelay 3000000
  labelled 13 danFwds msgs
  labelled 13 (forwardedRcvd dan "g3-after") [Only 1]
  noErrors [d1, d2, dan]

-- | E9h5g3. The agent connection of the user with the member on the device.
memberConnOn :: TestCC -> String -> IO B.ByteString
memberConnOn d name = do
  rs <- withCCTransaction d (\db -> DB.query db "SELECT c.agent_conn_id FROM connections c JOIN group_members m ON m.group_member_id = c.group_member_id WHERE m.local_display_name = ? AND c.conn_status != 'deleted' ORDER BY c.connection_id DESC" (Only name)) :: IO [Only AgentConnId]
  case rs of
    Only (AgentConnId c) : _ -> pure c
    [] -> error $ "no connection with " <> name

-- | E9h5g3. The agent of the device has the connection (no lease row: it has it).
agentHolds :: TestCC -> B.ByteString -> IO Bool
agentHolds d c = do
  rs <- withCCAgentTransaction d (\db -> DB.query db "SELECT holds FROM conn_leases WHERE conn_id = ?" (Only c)) :: IO [Only Int]
  pure $ case rs of
    Only h : _ -> h /= 0
    [] -> True

-- | E9h5g2. Cath and dan are not connected (as setupGroupForwarding in the group tests): each device of the user, the
-- host, forwards the messages of one to the other (the relations of the members on that device).
hostForwards :: [TestCC] -> TestCC -> TestCC -> IO ()
hostForwards ds cath dan = do
  -- as setupGroupForwarding: so that the relations of the members are not set to connected after this
  threadDelay 1000000
  let noConnWith cc name = void $ withCCTransaction cc $ \db -> DB.execute db "UPDATE connections SET conn_status = 'deleted' WHERE group_member_id IN (SELECT group_member_id FROM group_members WHERE local_display_name = ?)" (Only (name :: String))
  noConnWith cath "dan"
  noConnWith dan "cath"
  forM_ ds $ \d -> withCCTransaction d $ \db -> do
    [(ci, cv)] <- DB.query_ db "SELECT index_in_group, member_relations_vector FROM group_members WHERE local_display_name = 'cath'" :: IO [(Int64, Maybe B.ByteString)]
    [(di, dv)] <- DB.query_ db "SELECT index_in_group, member_relations_vector FROM group_members WHERE local_display_name = 'dan'" :: IO [(Int64, Maybe B.ByteString)]
    DB.execute db "UPDATE group_members SET member_relations_vector = ? WHERE local_display_name = 'cath'" (Only (DB.Binary $ setRelation di MRIntroduced (fromMaybe B.empty cv)))
    DB.execute db "UPDATE group_members SET member_relations_vector = ? WHERE local_display_name = 'dan'" (Only (DB.Binary $ setRelation ci MRIntroduced (fromMaybe B.empty dv)))

-- | The relation of cath to dan on the device: introduced while the device forwards the messages of cath to dan.
cathToDan :: TestCC -> IO MemberRelation
cathToDan d = withCCTransaction d $ \db -> do
  [(_, cv)] <- DB.query_ db "SELECT index_in_group, member_relations_vector FROM group_members WHERE local_display_name = 'cath'" :: IO [(Int64, Maybe B.ByteString)]
  [Only di] <- DB.query_ db "SELECT index_in_group FROM group_members WHERE local_display_name = 'dan'" :: IO [Only Int64]
  pure $ getRelation di (fromMaybe B.empty cv)

-- | A received message with the text that came forwarded by a member (the host).
forwardedRcvd :: TestCC -> String -> IO [Only Int]
forwardedRcvd cc text = withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ? AND item_sent = 0 AND forwarded_by_group_member_id IS NOT NULL" (Only text)

-- | E9h7b. The first device sends a file of several chunks to the contact while the file server is away: the message
-- goes, the upload waits (1, 2). The file is then taken from its item (3), which is what the first upload of a message
-- that the agent refused looks like (CONN NOT_HELD: the second device had the conversation; the message is sent again
-- with a new upload, or it waits). When the upload ends the device shows no standalone upload: no "upload complete"
-- with a link, no redirect file (4; before, it uploaded a redirect file and showed its link, which the pairing in the
-- media scale test took for the invitation, c41e), and the record of the file is deleted (5). A standalone upload
-- (/_upload) still shows its link (6), and the contact downloads the file with it (7). No errors on the device (8).
testDeviceUnsentFileNotShown :: HasCallStack => TestParams -> IO ()
testDeviceUnsentFileNotShown ps = flip (withDevicesX 2 id [cathProfile] withCath) ps $ \Devs {dev} os -> do
  let cath = head os
      src = groupTestContent "u-file" 600000
      srcS = groupTestContent "s-file" 600000
      standaloneLine l = "upload complete" `isInfixOf` l || "preparing redirect file" `isInfixOf` l || "standalone" `isInfixOf` l
      checked k = handle (\(ErrorCall e) -> error $ "check " <> show k <> ": " <> e)
  d1 <- dev 1
  folders <- groupFileFolders ps [d1, cath]
  let folder1 = head folders
      folderC = folders !! 1
      unsentRows = query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'u-file.bin' AND contact_id IS NOT NULL AND chat_item_id IS NULL"
  B.writeFile (folder1 </> "u-file.bin") src
  B.writeFile (folder1 </> "s-file.bin") srcS
  d1 `send` "@cath before"
  labelledFor 60 1 (rcvd cath "before") [Only 1]
  [Only c1] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath' AND is_user = 0"
  -- the file server is away: the message of the file goes, its upload waits
  d1 `send` ("/_send @" <> show c1 <> " json [{\"filePath\": \"u-file.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"u-file\"}}]")
  labelledFor 60 2 (rcvd cath "u-file") [Only 1]
  -- the file has no item now: the first upload of a message that the agent refused
  withCCTransaction d1 (`DB.execute_` "UPDATE files SET chat_item_id = NULL WHERE file_name = 'u-file.bin'")
  labelled 3 unsentRows [Only 1]
  _ <- allLines d1
  withXFTPServer ps $ do
    -- the upload ends: the lines of the device until its record is gone (or a standalone upload shows), and after
    let untilEnded :: Int -> [String] -> IO [String]
        untilEnded left acc = do
          l_ <- timeout 100000 (getTermLine d1)
          let acc' = maybe acc (: acc) l_
          ended <- (== [Only 0]) <$> unsentRows
          if ended || left <= 0 || any standaloneLine acc' then (reverse acc' <>) <$> allLines d1 else untilEnded (left - 1) acc'
    ls <- untilEnded 1200 []
    labelledFor 0 4 (pure $ filter standaloneLine ls) []
    labelled 5 (query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'u-file.bin'") [Only 0]
    -- a standalone upload shows its link, and the contact downloads the file with it
    [Only u1] <- query_' d1 "SELECT user_id FROM users WHERE local_display_name = 'alice'"
    d1 `send` ("/_upload " <> show u1 <> " s-file.bin")
    doneLine <- checked (6 :: Int) $ lineWithGet d1 "upload complete. download with:"
    labelledFor 0 6 (pure $ "s-file.bin" `isInfixOf` doneLine) True
    uri <- checked (6 :: Int) $ getTermLine d1
    [Only u3] <- query_' cath "SELECT user_id FROM users WHERE local_display_name = 'cath'"
    cath `send` ("/_download " <> show u3 <> " " <> uri <> " s-file.out")
    checked (7 :: Int) $ lineWith cath "completed standalone receiving file"
    labelled 7 (digestB <$> B.readFile (folderC </> "s-file.out")) (digestB srcS)
  labelledFor 0 8 (filter ("error" `isInfixOf`) <$> allLines d1) []

-- | E9h7c. The second device takes the conversation (1). The first device still thinks that it has it (2: its record
-- says so; that is the state when the other device takes the conversation after this device looked and before the
-- message is with the agent). It sends a file of several chunks while the file server is away: the upload of the file
-- starts, the agent refuses the message (CONN NOT_HELD), and the device takes the conversation again and sends the
-- message with a new upload (or the message waits and gets one when it is sent). The contact has the message once (3);
-- the conversation came back to the first device (4: it asks for it only after the refusal; that the refusal
-- happened is shown by the must-fail edits, the agent does not log it). The first upload was stopped at once: the
-- agent has one upload of the file, not two (6), and no record of the file without its item is left (5; before, the
-- record stayed until the upload ended, E9h7b). Check 5 sees the stop, not who deletes the record: when the send
-- keeps it, the stopped upload fails at its next try (FILE NO_FILE, within 50 ms in the tests), and E9h7b deletes it
-- at that SFERR, too soon for the test to tell the two apart. When the
-- server is back: the file of the first device is complete (7), the contact has the file with its content (8), the
-- message and its file once (9); the first device showed one "completed uploading" line of the file and no line of a
-- standalone upload (10); no errors (11).
testDeviceRefusedFileUploadCancelled :: HasCallStack => TestParams -> IO ()
testDeviceRefusedFileUploadCancelled ps = flip (withDevicesX 2 (\o -> o {autoAcceptFileSize = 1000000}) [cathProfile] withCath) ps $ \Devs {dev} os -> do
  let cath = head os
      src = groupTestContent "r-file" 600000
      standaloneLine l = "upload complete" `isInfixOf` l || "preparing redirect file" `isInfixOf` l || "standalone" `isInfixOf` l
  d1 <- dev 1
  d2 <- dev 2
  folders <- groupFileFolders ps [d1, d2, cath]
  let folder1 = head folders
      folderC = folders !! 2
      unsentRows = query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'r-file.bin' AND contact_id IS NOT NULL AND chat_item_id IS NULL"
      agentUploads = withCCAgentTransaction d1 (\db -> DB.query_ db "SELECT COUNT(1) FROM snd_files WHERE path LIKE '%r-file.bin' AND deleted = 0") :: IO [Only Int]
      cathFile = do
        rows <- withCCTransaction cath (\db -> DB.query db "SELECT f.ci_file_status, f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_sent = 0 AND i.item_text = ?" (Only ("r-file" :: String))) :: IO [(String, Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
        forM rows $ \(st, path_, key, nonce) -> do
          let s' = takeWhile (/= ' ') st
          c <- case path_ of
            Just path
              | s' == "rcv_complete" -> either (const Nothing) (Just . digestB . LB.toStrict) <$> runExceptT (CF.readFile $ CryptoFile (folderC </> path) (CFArgs <$> key <*> nonce))
            _ -> pure Nothing
          pure (s', c)
  B.writeFile (folder1 </> "r-file.bin") src
  historiesCopied [d1, d2]
  -- the second device takes the conversation
  d2 `send` "@cath take"
  labelledFor 60 1 (held d2) [Only 1]
  labelledFor 60 1 (held d1) [Only 0]
  labelledFor 60 1 (rcvd cath "take") [Only 1]
  [Only c1] <- query_' d1 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath' AND is_user = 0"
  -- the record of the first device says that it has the conversation (right before the send)
  withCCTransaction d1 (`DB.execute_` "UPDATE device_leases SET held = 1 WHERE agent_conn_id IN (SELECT c.agent_conn_id FROM connections c JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath')")
  labelledFor 0 2 (held d1) [Only 1]
  -- the file server is away: the uploads wait
  d1 `send` ("/_send @" <> show c1 <> " json [{\"filePath\": \"r-file.bin\", \"msgContent\": {\"type\": \"file\", \"text\": \"r-file\"}}]")
  labelledFor 60 3 (rcvd cath "r-file") [Only 1]
  labelledFor 60 4 (held d2) [Only 0]
  labelled 4 (held d1) [Only 1]
  labelled 5 unsentRows [Only 0]
  labelled 5 (query_' d1 "SELECT COUNT(1) FROM files WHERE file_name = 'r-file.bin'") [Only 1]
  labelled 6 agentUploads [Only 1]
  withXFTPServer ps $ do
    labelledFor 120 7 (deviceSentFileState folder1 d1 "r-file") [("snd_complete", Just (digestB src))]
    labelledFor 120 8 cathFile [("rcv_complete", Just (digestB src))]
    threadDelay 3000000
    labelled 9 (rcvd cath "r-file") [Only 1]
    labelled 9 (length <$> cathFile) 1
    ls <- allLines d1
    labelledFor 0 10 (pure $ length $ filter (\l -> "completed uploading" `isInfixOf` l && "r-file" `isInfixOf` l) ls) 1
    labelledFor 0 10 (pure $ filter standaloneLine ls) []
    labelledFor 0 11 (pure $ filter ("error" `isInfixOf`) ls) []
    labelledFor 0 11 (filter ("error" `isInfixOf`) <$> allLines cath) []

-- the content of a file of the tests of the descriptions in a group
groupTestContent :: String -> Int -> B.ByteString
groupTestContent t n = B.take n $ B.concat $ replicate (n `div` (length t + 1) + 1) (B.pack (t <> " "))

digestB :: B.ByteString -> B.ByteString
digestB = B64.encode . C.sha256Hash

-- a folder for the files of each client (the devices, then the others), set in the client
groupFileFolders :: TestParams -> [TestCC] -> IO [FilePath]
groupFileFolders ps ccs = forM (zip [1 :: Int ..] ccs) $ \(i, cc) -> do
  let folder = tmpFile ps ("e9h5g_files_" <> show i)
  createDirectoryIfMissing True folder
  cc `send` ("/_files_folder " <> folder)
  pure folder

-- the id of the group "team" on the client
groupIdOf :: HasCallStack => TestCC -> IO String
groupIdOf cc =
  query_' cc "SELECT group_id FROM groups WHERE local_display_name = 'team'" >>= \case
    [Only g] -> pure (show g)
    r -> error $ "the group team: " <> show r

-- the connections of members of groups that this device does not have
groupConnsNotHeld :: TestCC -> IO [Only Int]
groupConnsNotHeld cc = query_' cc "SELECT COUNT(1) FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id WHERE c.group_member_id IS NOT NULL AND l.held = 0"

-- | The status of the file of the group message with the text (its first word), and the digest of its content when
-- it is complete (read from the folder of the client): one for each file of the message.
groupFileState :: FilePath -> TestCC -> String -> IO [(String, Maybe B.ByteString)]
groupFileState folder cc text = do
  rows <- withCCTransaction cc (\db -> DB.query db "SELECT f.ci_file_status, f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.group_id IS NOT NULL AND i.item_text = ?" (Only text)) :: IO [(String, Maybe FilePath, Maybe C.SbKey, Maybe C.CbNonce)]
  forM rows $ \(st, path_, key, nonce) -> do
    let s = takeWhile (/= ' ') st
    c <- case path_ of
      Just path
        | s `elem` ["rcv_complete", "snd_complete"] ->
            either (const Nothing) (Just . digestB . LB.toStrict) <$> runExceptT (CF.readFile $ CryptoFile (folder </> path) (CFArgs <$> key <*> nonce))
      _ -> pure Nothing
    pure (s, c)

-- | A device is stopped while the other two devices and the contact exchange `rounds * k * 2` messages (the
-- conversation moves between the two devices) and the user reacts to a message. When it starts again it gets all
-- of them, once and in order, with the reaction, and it can take the conversation and send.
testDeviceOffline :: HasCallStack => Int -> Int -> TestParams -> IO ()
testDeviceOffline rounds k = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
  devs >>= mapM_ (\d -> activeDevices d `shouldEventuallyReturn` [Only 2])
  d1 <- dev 1
  d2 <- dev 2
  threadDelay 1000000
  stopDev 3
  let name r = if odd r then "d1" else "d2"
      texts nm = concat [[nm <> "-" <> show r <> "-" <> show m | m <- [1 .. k]] | r <- [1 .. rounds], name r == nm]
      cathTexts = ["c-" <> show m | m <- [1 .. rounds * k]]
  forM_ [1 .. rounds] $ \r -> do
    let d = if odd r then d1 else d2
        b = (r - 1) * k
    mapConcurrently_ id
      [ forM_ [1 .. k] $ \m -> d `send` ("@cath " <> name r <> "-" <> show r <> "-" <> show m),
        forM_ [b + 1 .. b + k] $ \m -> cath `send` ("@alice c-" <> show m)
      ]
    waitFor 120 (countLike cath "d_-%" False) (r * k) `onException` (putStrLn ("DIAG round " <> show r) >> leaseDiag [d1, d2])
  let total = rounds * k
  forM_ [d1, d2] $ \d -> waitFor 120 (countLike d "c-%" False) total >> waitFor 120 (countLike d "d_-%" True) total
  -- a reaction of the user while the third device is offline
  [Only c2] <- query_' d2 "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
  [Only i2] <- query_' d2 "SELECT chat_item_id FROM chat_items WHERE item_text = 'c-1'"
  d2 `send` ("/_reaction @" <> show c2 <> " " <> show i2 <> " on {\"type\":\"emoji\",\"emoji\":\"🚀\"}")
  query_' cath "SELECT COUNT(1) FROM chat_item_reactions" `shouldEventuallyReturn` [Only 1]
  -- the third device is back
  startDev 3
  d3 <- dev 3
  (waitFor 300 (countLike d3 "d_-%" True) total >> waitFor 300 (countLike d3 "c-%" False) total) `onException` leaseDiag [d1, d2, d3]
  threadDelay 2000000
  let inOrder who expected got = unless (got == expected) $ expectationFailure $ who <> ": " <> describeDiff expected got
  forM_ [(1 :: Int, d1), (2, d2), (3, d3)] $ \(i, d) -> do
    forM_ ["d1", "d2"] $ \nm -> textsLike d (nm <> "-%") True >>= inOrder ("device " <> show i <> ", the messages of " <> nm) (texts nm)
    textsLike d "c-%" False >>= inOrder ("device " <> show i <> ", the messages of the contact") cathTexts
    labelled i (query_' d "SELECT COUNT(1) FROM chat_item_reactions WHERE reaction_sent = 1") [Only 1]
  forM_ ["d1", "d2"] $ \nm -> textsLike cath (nm <> "-%") False >>= inOrder ("the contact, the messages of " <> nm) (texts nm)
  -- and it takes the conversation
  d3 `send` "@cath back again"
  rcvd cath "back again" `shouldEventuallyReturn` [Only 1]
  forM_ [d1, d2, d3] $ \d -> sent d "back again" `shouldEventuallyReturn` [Only 1]
  (sum . map fromOnly . concat <$> mapM held [d1, d2, d3]) `shouldEventuallyReturn` 1
  noErrors [d1, d2, cath]

-- | In a round one device sends a message (it does not have the conversation: the sender of the round before has it),
-- the contact sends one, and a moment later (another moment in each round, from at once to a second) one of the two
-- devices of the hand-over is stopped and started again: the device that asked, or the device that had the conversation.
-- A message that the device did not accept before it stopped is sent again by the test (the user would see that it is
-- not there). At the end the contact and every device have every message once, in order, and one device has the conversation.
testDeviceRestarts :: HasCallStack => Int -> TestParams -> IO ()
testDeviceRestarts rounds = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
  devs >>= mapM_ (\d -> activeDevices d `shouldEventuallyReturn` [Only 2])
  threadDelay 1000000
  forM_ [1 .. rounds] $ \r -> do
    let s = (r `mod` 3) + 1
        prev = ((r - 1) `mod` 3) + 1
        victim = if even r then s else prev
        pause = [0, 30000, 100000, 300000, 1000000, 3000000] !! (r `mod` 6)
        t = "r-" <> show r
    d <- dev s
    cath `send` ("@alice c-" <> show r)
    d `send` ("@cath " <> t)
    threadDelay pause
    stopDev victim
    threadDelay 500000
    startDev victim
    d' <- dev s
    threadDelay 500000
    -- only a device that was stopped can have lost the command: a device that waits for the conversation has
    -- no item for the message yet, and sends it when it gets the conversation
    n' <- countLike d' t True
    when (victim == s && n' == 0) $ putStrLn ("round " <> show r <> ": the message was not accepted before the stop, sent again") >> d' `send` ("@cath " <> t)
    (waitFor 240 (countLike cath "r-%" False) r >> (devs >>= mapM_ (\x -> waitFor 240 (countLike x "c-%" False) r))) `onException` do
      putStrLn $ "DIAG round " <> show r <> ": sender " <> show s <> ", restarted " <> show victim <> " after " <> show pause
      atCath <- textsLike cath "r-%" False
      putStrLn $ "DIAG the contact has " <> show atCath
      devs >>= mapM_ (\x -> ((,) <$> textsLike x "r-%" True <*> textsLike x "c-%" False) >>= \ts -> putStrLn ("DIAG device has (sent, received) " <> show ts))
      devs >>= leaseDiag
  ds <- devs
  let expected = ["r-" <> show r | r <- [1 .. rounds]]
      cathTexts = ["c-" <> show r | r <- [1 .. rounds]]
      inOrder who ex got = unless (got == ex) $ expectationFailure $ who <> ": " <> describeDiff ex got
  forM_ ds $ \d -> waitFor 240 (countLike d "r-%" True) rounds `onException` leaseDiag ds
  threadDelay 2000000
  textsLike cath "r-%" False >>= inOrder "the contact" expected
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    textsLike d "r-%" True >>= inOrder ("device " <> show i <> ", sent") expected
    textsLike d "c-%" False >>= inOrder ("device " <> show i <> ", received") cathTexts
    query_' d "SELECT COUNT(1) FROM device_pending_sends" `shouldEventuallyReturn` [Only 0]
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1

testDeviceMesh :: HasCallStack => Int -> TestParams -> IO ()
testDeviceMesh n = withDevices n $ \ds cath -> do
  -- each device has all the other devices of the profile
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
  -- a message of the contact is on all devices
  cath `send` "@alice hello all"
  forM_ ds $ \d -> rcvd d "hello all" `shouldEventuallyReturn` [Only 1]
  -- a message that any device sends is received by the contact and is on all devices
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    let t = "from device " <> show i
    d `send` ("@cath " <> t)
    rcvd cath t `shouldEventuallyReturn` [Only 1]
    forM_ ds $ \d' -> sent d' t `shouldEventuallyReturn` [Only 1]
    -- and one device has the conversation
    (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1

-- | The connection between two devices shows its routers, and its receiving address is changed while messages
-- are sent and received and the conversation moves between the devices; then on the other devices too.
testDeviceLinkSwitch :: HasCallStack => TestParams -> IO ()
testDeviceLinkSwitch = withDevices 3 $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only 2]
  let d1 = head ds
      d2 = ds !! 1
      d3 = ds !! 2
      traffic k = forM_ [1 :: Int .. 8] $ \i -> do
        cath `send` ("@alice s" <> k <> "-" <> show i)
        d2 `send` ("@cath t" <> k <> "-" <> show i)
        d3 `send` ("@cath v" <> k <> "-" <> show i)
      complete k = forM_ [1 :: Int .. 8] $ \i -> do
        forM_ ds $ \d -> do
          labelled 1 (rcvd d ("s" <> k <> "-" <> show i)) [Only 1] `onException` do
            at <- forM ds $ \d' -> rcvd d' ("s" <> k <> "-" <> show i)
            putStrLn $ "DIAG device links: s" <> k <> "-" <> show i <> " is not on a device: " <> show at
            outboxDiag ds
            leaseDiag ds
            forM_ (zip [1 :: Int ..] ds) $ \(j, d') -> allLines d' >>= \ls -> putStrLn ("DIAG device " <> show j <> " lines: " <> show (drop (length ls - 14) ls))
          (labelled 2 (sent d ("t" <> k <> "-" <> show i)) [Only 1] >> labelled 3 (sent d ("v" <> k <> "-" <> show i)) [Only 1]) `onException` do
            putStrLn $ "DIAG device links: t or v " <> k <> "-" <> show i <> " is not on a device"
            leaseDiag ds
            outboxDiag ds
            forM_ (zip [1 :: Int ..] ds) $ \(j, d') -> allLines d' >>= \ls -> putStrLn ("DIAG device " <> show j <> " lines: " <> show (drop (length ls - 14) ls))
        labelled 4 (rcvd cath ("t" <> k <> "-" <> show i)) [Only 1]
        labelled 5 (rcvd cath ("v" <> k <> "-" <> show i)) [Only 1]
  threadDelay 1000000
  mapM_ drain ds
  d1 `send` "/_device link 1 1"
  lineWith d1 "receiving messages via"
  -- the list of the devices has the routers of each connection
  d1 `send` "/devices"
  forM_ [1 :: Int, 2] $ \_ -> do
    l <- lineWithGet d1 ", receiving via: localhost"
    l `shouldContain` ", sending via: localhost"
  -- the first device changes where it receives from the second device
  d1 `send` "/_device switch 1 1"
  traffic "a"
  lineWith d1 "this device changed address"
  lineWith d2 "the other device changed address"
  complete "a"
  -- the second and the third device change where they receive from the first one, and from each other
  d2 `send` "/_device switch 2 1"
  d2 `send` "/_device switch 2 2"
  d3 `send` "/_device switch 2 1"
  d3 `send` "/_device switch 2 2"
  traffic "b"
  complete "b"
  forM_ [d2, d3] $ \d -> lineWith d "this device changed address" >> lineWith d "this device changed address"
  traffic "c"
  complete "c"
  -- the first device changes where it receives from all the other devices, with one command
  d1 `send` "/_device switch all 1"
  traffic "d"
  lineWith d1 "this device changed address"
  lineWith d1 "this device changed address"
  complete "d"
  d1 `send` "/devices"
  forM_ [1 :: Int, 2] $ \_ -> do
    l <- lineWithGet d1 ", receiving via: localhost"
    l `shouldNotContain` "switch"
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1

-- | The command for all connections while one of them is being changed: the others are changed, and the one is left
-- as it is, without an error. When all of them are being changed, the command changes nothing and returns the list.
testDeviceLinkSwitchAll :: HasCallStack => TestParams -> IO ()
testDeviceLinkSwitchAll = withDevices 3 $ \ds _cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only 2]
  let d1 = head ds
      rcvIds = withCCAgentTransaction d1 (\db -> DB.query_ db "SELECT hex(rcv_id) FROM rcv_queues WHERE deleted = 0 AND conn_id IN (SELECT conn_id FROM device_conns) ORDER BY rcv_queue_id") :: IO [Only String]
      -- the two lines of the list of the devices, and the lines before them
      listLines :: [String] -> [String] -> IO ([String], [String])
      listLines skipped found = do
        l <- getTermLine d1
        if ", receiving via: localhost" `isInfixOf` l
          then if null found then listLines skipped [l] else pure (skipped, found <> [l])
          else listLines (l : skipped) found
      switching = do
        (skipped, ls) <- listLines [] []
        filter ("error" `isInfixOf`) skipped `shouldBe` []
        forM_ ls (`shouldContain` "(switch ")
      settled :: Int -> IO ()
      settled n = do
        d1 `send` "/devices"
        (_, ls) <- listLines [] []
        when (any ("switch" `isInfixOf`) ls) $
          if n == 0 then expectationFailure ("the addresses are still being changed: " <> show ls) else threadDelay 1000000 >> settled (n - 1)
  threadDelay 1000000
  mapM_ drain ds
  ids0 <- rcvIds
  length ids0 `shouldBe` 2
  d1 `send` "/_device switch 1 1"
  d1 `send` "/_device switch all 1"
  switching
  -- every connection is being changed now
  d1 `send` "/_device switch all 1"
  switching
  settled 60
  ids1 <- rcvIds
  length ids1 `shouldBe` 2
  filter (`elem` ids0) ids1 `shouldBe` []

-- | What the user does with the conversation on any device is on all devices: read, alias, notifications, time to keep,
-- reactions, an edit and a deletion of a message that another device sent, the conversation cleared.
-- When all devices set the alias (or the notifications) at the same moment, all devices end with the same one.
testDeviceSync :: HasCallStack => Int -> TestParams -> IO ()
testDeviceSync n = withDevices n $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
  let ctId d = do
        [Only i] <- query_' d "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
        pure (show i)
      itemOf d t = do
        [Only i] <- withCCTransaction d (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
        pure (show i)
      everywhere :: (HasCallStack, Eq a, Show a) => (TestCC -> IO a) -> a -> IO ()
      everywhere get v = forM_ ds $ \d -> get d `shouldEventuallyReturn` v
      same :: (HasCallStack, Eq a, Show a) => String -> (TestCC -> IO a) -> IO a
      same what get = do
        let settle left = do
              vs <- mapM get ds
              if all (== head vs) vs
                then pure (head vs)
                else if left <= (0 :: Int) then expectationFailure (what <> " differs between the devices: " <> show vs) >> pure (head vs) else threadDelay 500000 >> settle (left - 1)
        settle 60
      alias d = withCCTransaction d (\db -> DB.query_ db "SELECT p.local_alias FROM contacts c JOIN contact_profiles p ON p.contact_profile_id = c.contact_profile_id WHERE c.local_display_name = 'cath'") :: IO [Only String]
      ntfs d = withCCTransaction d (\db -> DB.query_ db "SELECT enable_ntfs FROM contacts WHERE local_display_name = 'cath'") :: IO [Only (Maybe Int)]
      ttl d = withCCTransaction d (\db -> DB.query_ db "SELECT chat_item_ttl FROM contacts WHERE local_display_name = 'cath'") :: IO [Only (Maybe Int)]
      unread d = query_' d "SELECT COUNT(1) FROM chat_items WHERE item_status = 'rcv_new' AND item_text LIKE 'u-%'"
      visible t d = withCCTransaction d (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ? AND item_deleted = 0" (Only (t :: String))) :: IO [Only Int]
      dLast = last ds
  -- read
  forM_ [1 :: Int .. 5] $ \m -> cath `send` ("@alice u-" <> show m)
  everywhere unread [Only 5]
  c <- ctId dLast
  dLast `send` ("/_read chat @" <> c)
  everywhere unread [Only 0]
  -- the alias, set on each device in turn
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    c' <- ctId d
    d `send` ("/_set alias @" <> c' <> " a" <> show i)
    everywhere alias [Only ("a" <> show i)]
  -- and on all devices at the same moment: one of them stays, the same on all devices
  mapConcurrently_ (\(i, d) -> ctId d >>= \c' -> d `send` ("/_set alias @" <> c' <> " c" <> show i)) (zip [1 :: Int ..] ds)
  threadDelay 3000000
  [Only a] <- same "the alias" alias
  a `shouldSatisfy` (`elem` ["c" <> show i | i <- [1 .. n]])
  -- notifications: in turn, then at the same moment
  head ds `send` "/mute @cath"
  everywhere ntfs [Only (Just 0)]
  mapConcurrently_ (\(i, d) -> d `send` (if even i then "/mute @cath" else "/unmute @cath")) (zip [1 :: Int ..] ds)
  threadDelay 3000000
  void $ same "the notifications" ntfs
  -- the time to keep the messages
  dLast `send` "/ttl @cath day"
  everywhere ttl [Only (Just 86400)]
  -- the reactions of the user, made on three devices, to a message of the contact
  forM_ (zip ["👍", "🚀", "✅"] ds) $ \(e, d) -> do
    c' <- ctId d
    i <- itemOf d "u-1"
    d `send` ("/_reaction @" <> c' <> " " <> i <> " on {\"type\":\"emoji\",\"emoji\":\"" <> e <> "\"}")
    threadDelay 500000
  let reactions isSent d = withCCTransaction d (\db -> DB.query db "SELECT COUNT(1) FROM chat_item_reactions WHERE reaction_sent = ?" (Only (if isSent then 1 else 0 :: Int))) :: IO [Only Int]
      nr = min 3 n
  (reactions False cath `shouldEventuallyReturn` [Only nr] >> everywhere (reactions True) [Only nr]) `onException` do
    forM_ (zip [1 :: Int ..] (ds <> [cath])) $ \(i, cc) -> do
      rows <- withCCTransaction cc (\db -> DB.query_ db "SELECT reaction, reaction_sent FROM chat_item_reactions") :: IO [(String, Int)]
      h <- if i <= n then held cc else pure []
      ls <- filter (\l -> not ("subscribed" `isInfixOf` l)) <$> allLines cc
      putStrLn $ "DIAG client " <> show i <> ": reactions " <> show rows <> ", held " <> show h <> ", lines " <> show (reverse $ take 14 $ reverse ls)
      when (i <= n) $ do
        leases <- withCCAgentTransaction cc (\db -> DB.query_ db "SELECT holds, epoch_n FROM conn_leases") :: IO [(Int, Int)]
        logs <- withCCAgentTransaction cc (\db -> DB.query_ db "SELECT log_ts, log_event, epoch_n FROM lease_log ORDER BY lease_log_id DESC LIMIT 20") :: IO [(String, String, Int)]
        dels <- withCCAgentTransaction cc (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), COUNT(1) FROM snd_message_deliveries WHERE failed = 0 GROUP BY 1") :: IO [(Int, Int)]
        cmds <- withCCAgentTransaction cc (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), CAST(command_tag AS TEXT), COUNT(1) FROM commands WHERE failed = 0 GROUP BY 1, 2") :: IO [(Int, String, Int)]
        unackedDiag i cc
        putStrLn $ "DIAG device " <> show i <> " agent: leases " <> show leases <> ", deliveries waiting (to a device, count) " <> show dels <> ", commands waiting " <> show cmds <> ", log " <> show logs
  -- a message that the first device sent is edited on the second device and deleted for the contact on the last
  head ds `send` "@cath to edit"
  everywhere (visible "to edit") [Only 1]
  visible "to edit" cath `shouldEventuallyReturn` [Only 1]
  -- When the first device does not get the conversation in the time that a send waits for it (the third device
  -- reacted last), the message is kept and shown, on the other devices too, and its item is replaced when it is
  -- sent. The item that shows a message that waits cannot be edited (it has no ID of a message yet): the edit is
  -- made when every device has the one item of the message that was sent (run n2-1).
  everywhere (\d -> withCCTransaction d (\db -> DB.query db "SELECT COUNT(1), COUNT(shared_msg_id) FROM chat_items WHERE item_text = ?" (Only ("to edit" :: String))) :: IO [(Int, Int)]) [(1, 1)]
  let d2 = ds !! 1
  c2 <- ctId d2
  i2 <- itemOf d2 "to edit"
  d2 `send` ("/_update item @" <> c2 <> " " <> i2 <> " text edited")
  visible "edited" cath `shouldEventuallyReturn` [Only 1]
  everywhere (visible "edited") [Only 1]
  everywhere (visible "to edit") [Only 0]
  cL <- ctId dLast
  iL <- itemOf dLast "edited"
  dLast `send` ("/_delete item @" <> cL <> " " <> iL <> " broadcast")
  visible "edited" cath `shouldEventuallyReturn` [Only 0]
  everywhere (visible "edited") [Only 0]
  -- the conversation cleared on one device
  head ds `send` "/clear cath"
  everywhere (\d -> query_' d "SELECT COUNT(1) FROM chat_items WHERE contact_id IS NOT NULL AND item_text LIKE 'u-%'") [Only 0]
  -- one device has the conversation, and no client showed an error
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1
  forM_ (zip [1 :: Int ..] (ds <> [cath])) $ \(i, cc) -> do
    errs <- filter (\l -> "error" `isInfixOf` l) <$> allLines cc
    unless (null errs) $ expectationFailure $ "client " <> show i <> " showed errors: " <> show (take 10 errs) <> " (" <> show (length errs) <> ")"

-- | A message and its change (a reaction, an edit) come to a device from two devices: the message from the device
-- that received or sent it, the change from the device where the user made it. They can come in any order.
-- The third device is suspended while the other two do both, one way and the other way: whichever device it
-- hears first when it is active again, one of the changes is there before its message.
testDeviceChangeOrder :: HasCallStack => TestParams -> IO ()
testDeviceChangeOrder = withDevices 3 $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only 2]
  let d1 = head ds
      d2 = ds !! 1
      d3 = ds !! 2
      ctId d = do
        [Only i] <- query_' d "SELECT contact_id FROM contacts WHERE local_display_name = 'cath'"
        pure (show i)
      itemOf d t = do
        [Only i] <- withCCTransaction d (\db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
        pure (show i)
      has t d = withCCTransaction d (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ? AND item_deleted = 0" (Only (t :: String))) :: IO [Only Int]
      reactions isSent d = withCCTransaction d (\db -> DB.query db "SELECT COUNT(1) FROM chat_item_reactions WHERE reaction_sent = ?" (Only (if isSent then 1 else 0 :: Int))) :: IO [Only Int]
      react d t e = do
        c <- ctId d
        i <- itemOf d t
        d `send` ("/_reaction @" <> c <> " " <> i <> " on {\"type\":\"emoji\",\"emoji\":\"" <> e <> "\"}")
  d3 `send` "/_app suspend 5000000"
  threadDelay 2000000
  -- the first device receives the message, the second one reacts to it (and has the conversation after that)
  cath `send` "@alice o-1"
  has "o-1" d2 `shouldEventuallyReturn` [Only 1]
  react d2 "o-1" "🚀"
  reactions False cath `shouldEventuallyReturn` [Only 1]
  reactions True d1 `shouldEventuallyReturn` [Only 1]
  -- the second device receives the message, the first one reacts to it
  cath `send` "@alice o-2"
  has "o-2" d1 `shouldEventuallyReturn` [Only 1]
  react d1 "o-2" "👍"
  reactions False cath `shouldEventuallyReturn` [Only 2]
  reactions True d2 `shouldEventuallyReturn` [Only 2]
  -- the first device sends a message, the second one edits it; and the other way
  d1 `send` "@cath o-3"
  has "o-3" d2 `shouldEventuallyReturn` [Only 1]
  c2 <- ctId d2
  i2 <- itemOf d2 "o-3"
  d2 `send` ("/_update item @" <> c2 <> " " <> i2 <> " text o-3 edited")
  has "o-3 edited" cath `shouldEventuallyReturn` [Only 1]
  d2 `send` "@cath o-4"
  has "o-4" d1 `shouldEventuallyReturn` [Only 1]
  c1 <- ctId d1
  i1 <- itemOf d1 "o-4"
  d1 `send` ("/_update item @" <> c1 <> " " <> i1 <> " text o-4 edited")
  has "o-4 edited" cath `shouldEventuallyReturn` [Only 1]
  threadDelay 2000000
  -- the third device is active again: it has the messages with their changes
  d3 `send` "/_app activate"
  forM_ ["o-1", "o-2", "o-3 edited", "o-4 edited"] $ \t -> labelled 1 (has t d3) [Only 1]
  labelled 2 (reactions True d3) [Only 2]
  forM_ ["o-3", "o-4"] $ \t -> labelled 3 (has t d3) [Only 0]
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1

-- | The main device chosen on one device is known on all devices; a device removed on the main device is removed on
-- all (and loses all its devices), a device that is not the main device removes nothing (E9m: before it, the first
-- device removed the second one while that was the main device, and became the main device by that), the messages go
-- on between the devices that stay;
-- a device where the profile is deleted leaves the others, and they keep the conversation.
testDeviceRemoval :: HasCallStack => Int -> TestParams -> IO ()
testDeviceRemoval n = withDevices n $ \ds cath -> do
  forM_ ds $ \d -> labelled 1 (activeDevices d) [Only (n - 1)]
  let d1 = head ds
      d2 = ds !! 1
      dLast = last ds
      ownUid d = withCCTransaction d (\db -> DB.query_ db "SELECT p.device_uid FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'") :: IO [Only (Maybe String)]
      -- the uid of the main device, as this device knows it
      mainUid d = withCCTransaction d (\db -> DB.query_ db "SELECT COALESCE((SELECT dv.device_uid FROM devices dv WHERE dv.device_id = p.main_device_id), p.device_uid) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'") :: IO [Only (Maybe String)]
      flow tag active gone = do
        cath `send` ("@alice in " <> tag)
        forM_ active $ \d -> labelled 2 (rcvd d ("in " <> tag)) [Only 1]
        forM_ (zip [1 :: Int ..] active) $ \(i, d) -> do
          let t = "out " <> tag <> " " <> show i
          d `send` ("@cath " <> t)
          labelled 3 (rcvd cath t) [Only 1] `onException` do
            putStrLn $ "DIAG removal: " <> t <> " did not reach the contact, devices in use " <> show (length active)
            leaseDiag ds
            forM_ (zip [1 :: Int ..] ds) $ \(j, d') -> allLines d' >>= \ls -> putStrLn ("DIAG device " <> show j <> " lines: " <> show (drop (length ls - 14) ls))
          forM_ active $ \d' -> labelled 4 (sent d' t) [Only 1]
        threadDelay 1000000
        forM_ gone $ \d -> do
          rcvd d ("in " <> tag) `shouldReturn` [Only 0]
          sent d ("out " <> tag <> " 1") `shouldReturn` [Only 0]
  flow "all" ds []
  -- the first device makes the second device the main device: every device knows which device it is
  d1 `send` "/device main 1"
  uid2 <- ownUid d2
  forM_ ds $ \d -> labelled 5 (mainUid d) uid2
  -- E9m: only the main device removes a device, and it is not removed itself: the first device, which is not the
  -- main device now, does not remove the second device
  d1 `send` "/device remove 1"
  lineWith d1 "remove devices on the main device of the profile"
  threadDelay 2000000
  forM_ ds $ \d -> labelled 51 (activeDevices d) [Only (n - 1)]
  -- the second device makes the first device the main device again: every device knows it
  d2 `send` "/device main 1"
  uid1 <- ownUid d1
  forM_ ds $ \d -> labelled 52 (mainUid d) uid1
  -- the first device, the main device, removes the second device
  d1 `send` "/device remove 1"
  let rest = head ds : drop 2 ds
  forM_ rest $ \d -> labelled 6 (activeDevices d) [Only (n - 2)]
  labelled 7 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  forM_ rest $ \d -> labelled 8 (mainUid d) uid1
  flow "without 2" rest [d2]
  -- the last device deletes the profile: the devices that stay do not have it, and keep the conversation
  when (n > 3) $ do
    dLast `send` ("/user dev" <> show n)
    threadDelay 500000
    dLast `send` "/_delete user 2 del_smp=on"
    let rest' = init rest
    forM_ rest' $ \d -> labelled 9 (activeDevices d) [Only (n - 3)]
    flow "without the last" rest' []
  forM_ (zip [1 :: Int ..] (ds <> [cath])) $ \(i, cc) -> do
    errs <- filter (\l -> "error" `isInfixOf` l) <$> allLines cc
    unless (null errs) $ expectationFailure $ "client " <> show i <> " showed errors: " <> show (take 10 errs) <> " (" <> show (length errs) <> ")"

-- | E9y. The main device removes a device that is online. The removed device learns it (the event, and the state
-- in its database), says so to the apps (the list of the devices and the state of the chats), and refuses to send
-- and to make a new connection in the profile; the contact gets nothing from it. All of that holds after the
-- removed device is started again. The profile goes on with the main device.
testDeviceRemovedState :: HasCallStack => TestParams -> IO ()
testDeviceRemovedState = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  forM_ [d1, d2] $ \d -> labelled 2 (removedProfiles d) [Only 0]
  labelled 3 (removedInList d2) False
  d1 `send` "/device remove 1"
  labelledFor 60 4 (removedProfiles d2) [Only 1]
  lineWith d2 "the other device removed this device from the profile"
  labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  labelledFor 60 6 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]
  labelled 7 (removedProfiles d1) [Only 0]
  labelled 8 (removedInList d1) False
  removedDeviceRefuses 10 d2 cath "from the removed device"
  -- the profile goes on with the main device
  d1 `send` "@cath after the removal"
  labelledFor 60 20 (rcvd cath "after the removal") [Only 1]
  cath `send` "@alice to the profile"
  labelledFor 60 21 (rcvd d1 "to the profile") [Only 1]
  threadDelay 2000000
  labelled 22 (rcvd d2 "to the profile") [Only 0]
  labelled 23 (sent d2 "after the removal") [Only 0]
  -- the removed device is started again: the same state, and the same refusals
  stopDev 2
  startDev 2
  d2' <- dev 2
  labelled 30 (removedProfiles d2') [Only 1]
  removedDeviceRefuses 31 d2' cath "from the removed device after the restart"
  labelled 40 (removedProfiles d1) [Only 0]

-- | E9y. The main device removes a device that is offline: the device is being removed there. When the device is
-- back it reads the removal, leaves, and has the state of a removed device; it does not send. The profile goes on.
testDeviceRemovedStateOffline :: HasCallStack => TestParams -> IO ()
testDeviceRemovedStateOffline = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  labelled 2 (activeDevices d1) [Only 1]
  stopDev 2
  d1 `send` "/device remove 1"
  labelledFor 60 3 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_status = 'removing'") [Only 1]
  threadDelay 2000000
  startDev 2
  d2 <- dev 2
  -- it did not know before it read the removal
  labelledFor 90 4 (removedProfiles d2) [Only 1]
  labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  labelledFor 90 6 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]
  removedDeviceRefuses 10 d2 cath "from the device that was offline"
  d1 `send` "@cath goes on"
  labelledFor 60 20 (rcvd cath "goes on") [Only 1]
  cath `send` "@alice to the profile"
  labelledFor 60 21 (rcvd d1 "to the profile") [Only 1]
  threadDelay 2000000
  labelled 22 (rcvd d2 "to the profile") [Only 0]

-- | E9f3d. The main device removes a device that is offline and whose queue is full: the router of the tests keeps
-- 16 messages of a queue, and the window of the numbered messages for a device is 48. The notice of the removal
-- waits for the router (E9f3: it does not expire), and the list of the devices says so, until the router accepted
-- the notice (when the device is back); then the device leaves.
-- The command of the removal waits for the offline device for twice deviceTakeWait (15 s by default) before it
-- answers, and the commands after it wait for it: deviceTakeWait is 2 s here (4 s for the removal).
testDeviceRemovalQueueFull :: HasCallStack => TestParams -> IO ()
testDeviceRemovalQueueFull = withDevicesC (const testCfg {deviceTakeWait = 20}) 2 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      count = 24 :: Int
  d1 <- dev 1
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  labelled 2 (activeDevices d1) [Only 1]
  -- the first device numbers its messages for the second one: they go to the agent within the window
  labelledFor 30 3 (query_' d1 "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  stopDev 2
  forM_ [1 .. count] $ \i -> d1 `send` ("@cath full-" <> show i)
  labelledFor 60 4 (rcvd cath ("full-" <> show count)) [Only 1]
  -- the router refuses messages for the device (QUOTA), but nothing is being removed: no line
  threadDelay 3000000
  labelled 5 (routerWaitInList d1) [False]
  d1 `send` "/device remove 1"
  labelledFor 60 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_status = 'removing'") [Only 1]
  labelledFor 60 7 (routerWaitInList d1) [True]
  -- the same in the terminal, after the answer to the removal
  lineWith d1 "it is removed when it is online"
  d1 `send` "/devices"
  lineWith d1 "waiting for the device's router (its queue is full)"
  -- it stays while the device is offline
  threadDelay 2000000
  labelled 8 (routerWaitInList d1) [True]
  startDev 2
  -- The router accepts the notice when the device is back: from then the list has no line for the device, until it
  -- left (it is not in the list any more). The state of the notice is read before the list.
  let untilLeft :: Int -> IO ()
      untilLeft left = do
        accepted <- query_' d1 "SELECT COALESCE(MAX(sent), 0) FROM device_notices WHERE kind = 'lm-removed'"
        shown <- routerWaitInList d1
        when (accepted == [Only 1] && shown == [True]) $ expectationFailure "check 9: the line is shown after the router accepted the notice"
        unless (null shown) $
          if left == 0
            then expectationFailure $ "check 10: the device did not leave, the list: " <> show shown
            else threadDelay 50000 >> untilLeft (left - 1)
  untilLeft 1800
  labelledFor 60 11 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]

-- E9f3d: for each device in the list of the devices (listDevices), whether it shows that the removal of the device
-- waits for its router
routerWaitInList :: HasCallStack => TestCC -> IO [Bool]
routerWaitInList cc = withCCUser cc $ \u ->
  runExceptT (listDevices u) `runReaderT` chatController cc >>= \case
    Right (CRDevices _ ds _ _ _ _ _ _) -> pure $ map ((== Just True) . routerQueueFull) ds
    Right _ -> fail "not the list of the devices"
    Left e -> fail $ "the list of the devices failed: " <> show e

-- | E9f3e. The main device forgets a device that is offline and whose queue is full (as in
-- testDeviceRemovalQueueFull). A forgotten device is not in the list of the devices, except while the notice of its
-- removal waits for its router: then it is there, with the line of E9f3d. It leaves the list when the router
-- accepted the notice (when the device is back), before it left.
testDeviceForgetQueueFull :: HasCallStack => TestParams -> IO ()
testDeviceForgetQueueFull = withDevicesX 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      count = 24 :: Int
  d1 <- dev 1
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  labelled 2 (activeDevices d1) [Only 1]
  labelledFor 30 3 (query_' d1 "SELECT COUNT(1) FROM devices WHERE flow = 1") [Only 1]
  stopDev 2
  forM_ [1 .. count] $ \i -> d1 `send` ("@cath forget-full-" <> show i)
  labelledFor 60 4 (rcvd cath ("forget-full-" <> show count)) [Only 1]
  -- the router refuses messages for the device (QUOTA), but nothing is being removed: no line
  threadDelay 3000000
  labelled 5 (devicesInList d1) [(DSActive, False)]
  d1 `send` "/device forget 1"
  lineWith d1 "forgotten, its conversations come to this device"
  labelledFor 60 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_status = 'forgotten'") [Only 1]
  labelledFor 60 7 (devicesInList d1) [(DSForgotten, True)]
  d1 `send` "/devices"
  lineWith d1 "forgotten, waiting for the device's router (its queue is full)"
  -- it stays while the device is offline
  threadDelay 2000000
  labelled 8 (devicesInList d1) [(DSForgotten, True)]
  startDev 2
  -- The router accepts the notice when the device is back: from then the device is not in the list. The state of
  -- the notice is read before the list.
  let untilGone :: Int -> IO ()
      untilGone left = do
        accepted <- query_' d1 "SELECT COALESCE(MAX(sent), 0) FROM device_notices WHERE kind = 'lm-removed'"
        listed <- devicesInList d1
        when (accepted == [Only 1] && not (null listed)) $ expectationFailure $ "check 9: the device is listed after the router accepted the notice: " <> show listed
        unless (null listed) $
          if left == 0
            then expectationFailure $ "check 10: the device is still listed: " <> show listed
            else threadDelay 50000 >> untilGone (left - 1)
  untilGone 1800
  labelledFor 90 11 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]

-- | E9f3b (E9vf4; E8, F29 (a)). The router of a device refuses the notice of a forced takeover with AUTH: here the
-- second device deleted its connection to the first one, with its queue at the router, without telling. For the first
-- device that is the same as a router that lost its store while the device lives. The user forgets the third device,
-- which has the conversation and is lost: the takeover of the first device waits for its notice to the second device
-- (the agent counts AUTH as read only when the device is gone), and the first device shows that the second one
-- can't be reached: the line of the event (DEV_UNREACHABLE), the list of the devices, /devices. When the user forgets
-- the second device too, the mark is gone and the takeover ends.
testDeviceUnreachable :: HasCallStack => TestParams -> IO ()
testDeviceUnreachable = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  d3 `send` "@cath on the third"
  labelled 2 (rcvd cath "on the third") [Only 1]
  forM_ [d1, d2] $ \d -> labelled 3 (held d) [Only 0]
  -- the first device knows that the third one has it (it takes it when the user forgets the third one)
  threadDelay 3000000
  let ownUid d = withCCTransaction d (\db -> DB.query_ db "SELECT p.device_uid FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'") :: IO [Only String]
      connOn d u = withCCTransaction d (\db -> DB.query db "SELECT device_id, agent_conn_id FROM devices WHERE device_uid = ?" (Only u)) :: IO [(Int64, AgentConnId)]
      marked = map (\d -> (deviceId d, unreachable d == Just True)) <$> devicesOf d1
      -- the deliveries that wait in the agent of the first device on its connection to the second device
      waitingTo c = withCCAgentTransaction d1 (\db -> DB.query db "SELECT COUNT(1) FROM snd_message_deliveries WHERE conn_id = ? AND failed = 0" (Only c)) :: IO [Only Int]
  [Only u1] <- ownUid d1
  [Only u2] <- ownUid d2
  [Only u3] <- ownUid d3
  [(i2, c12)] <- connOn d1 u2
  [(i3, _)] <- connOn d1 u3
  [(_, AgentConnId c21)] <- connOn d2 u1
  -- check 4: no device is marked, and the JSON of a device has no field for it
  listed <- devicesOf d1
  labelled 4 (pure $ map unreachable listed) [Nothing, Nothing]
  labelled 4 (pure $ any (B.isInfixOf "\"unreachable\"" . LB.toStrict . J.encode) listed) False
  -- the second device deletes its queue at the router without telling, and is off; the third one is lost
  runExceptT (deleteConnection (smpAgent $ chatController d2) NRMBackground c21) >>= either (\e -> expectationFailure $ "the second device did not delete its connection: " <> show e) pure
  stopDev 2
  stopDev 3
  -- the line of the answer can come after the line of the event: only the event is read (check 5)
  t0 <- getCurrentTime
  d1 `send` ("/device forget " <> show i3)
  (do
    -- check 5: the line of the event
    seen5 <- seenLineWithin 60 d1 "can't be reached. Remove it only if it is off or wiped"
    unless seen5 $ expectationFailure "check 5: no line that the second device can't be reached"
    -- check 6: the list of the devices marks the second device
    labelledFor 30 6 (lookup i2 <$> marked) (Just True)
    -- check 7: in its JSON, which reads back the same
    ds <- devicesOf d1
    forM_ [d | d <- ds, deviceId d == i2] $ \d -> do
      labelled 7 (pure $ B.isInfixOf "\"unreachable\":true" $ LB.toStrict $ J.encode d) True
      labelled 7 (pure $ J.decode (J.encode d) == Just d) True
    -- check 8: /devices says it
    d1 `send` "/devices"
    seen8 <- seenLineWithin 20 d1 "can't be reached: remove it only if it is off or wiped"
    unless seen8 $ expectationFailure "check 8: /devices does not say that the second device can't be reached"
    -- check 9: the takeover waits, past the time in which it ended when AUTH counted as read (the notices age in
    -- 36 s: the fence interval of the agent, its grace, the tolerance of the clocks and the send deadline)
    now <- getCurrentTime
    threadDelay $ max 0 $ round ((50 - realToFrac (diffUTCTime now t0)) * 1000000 :: Double)
    labelled 9 (held d1) [Only 0]
    -- check 10: the notice to the second device still waits in the agent, and the mark stays
    labelled 10 ((/= [Only 0]) <$> waitingTo c12) True
    labelled 10 (lookup i2 <$> marked) (Just True)
    -- the removal of the third device completes (its notice aged): then the user can forget the second one
    labelledFor 120 11 (query_' d1 "SELECT COUNT(1) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice' AND p.pending_change IS NOT NULL") [Only 0]
    d1 `send` ("/device forget " <> show i2)
    -- check 12: the mark is gone (the device is not listed, or listed without it)
    labelledFor 30 12 ((/= Just True) . lookup i2 <$> marked) True
    -- check 13: the takeover ends, and the first device sends in the conversation
    labelledFor 120 13 (held d1) [Only 1]
    d1 `send` "@cath after the takeover"
    labelledFor 60 14 (rcvd cath "after the takeover") [Only 1]
    labelled 15 (query_' cath "SELECT COUNT(1) FROM chat_items WHERE item_content_tag = 'rcvDecryptionError'") [Only 0])
    `onException` do
      leaseDiag [d1]
      forM_ [("device 1", d1), ("cath", cath)] $ \(name, c) -> allLines c >>= \ls -> putStrLn ("DIAG " <> name <> " lines: " <> show (drop (length ls - 16) ls))

-- E9f3b: the devices in the list of the devices (listDevices)
devicesOf :: TestCC -> IO [Device]
devicesOf cc = withCCUser cc $ \u ->
  runExceptT (listDevices u) `runReaderT` chatController cc >>= \case
    Right (CRDevices _ ds _ _ _ _ _ _) -> pure ds
    Right _ -> fail "not the list of the devices"
    Left e -> fail $ "the list of the devices failed: " <> show e

-- E9f3b: whether a line with the text comes within the seconds (the lines before it are read; a terminal that is
-- quiet for more than the 20 s of getTermLine is no failure)
seenLineWithin :: HasCallStack => Int -> TestCC -> String -> IO Bool
seenLineWithin secs cc s = isJust <$> timeout (secs * 1000000) go
  where
    go = timeout 1000000 (getTermLine cc) >>= \case
      Just l | s `isInfixOf` l -> pure ()
      _ -> go

-- E9f3e: the devices in the list of the devices (listDevices), with their state and whether the removal waits for
-- the router of the device
devicesInList :: HasCallStack => TestCC -> IO [(DeviceStatus, Bool)]
devicesInList cc = withCCUser cc $ \u ->
  runExceptT (listDevices u) `runReaderT` chatController cc >>= \case
    Right (CRDevices _ ds _ _ _ _ _ _) -> pure $ map (\d -> (deviceStatus d, routerQueueFull d == Just True)) ds
    Right _ -> fail "not the list of the devices"
    Left e -> fail $ "the list of the devices failed: " <> show e

-- The checks of a device that was removed from the profile of alice (E9y), numbered from k: it says its state to
-- the apps, it refuses to send to the contact and to make a new connection, and the contact gets nothing.
removedDeviceRefuses :: HasCallStack => Int -> TestCC -> TestCC -> String -> IO ()
removedDeviceRefuses k d cath t = do
  labelled k (removedInList d) True
  [Only uId] <- query_' d "SELECT user_id FROM users WHERE local_display_name = 'alice'"
  d `send` ("/_device chats " <> show uId)
  lineWith d "this device was removed from the profile: it cannot send or receive in this profile"
  d `send` ("@cath " <> t)
  lineWith d "this profile was removed from this device on another device of yours"
  -- no connection is made for an invitation
  let conns = query_' d "SELECT COUNT(1) FROM connections c JOIN users u ON u.user_id = c.user_id WHERE u.local_display_name = 'alice'"
  n <- conns
  d `send` "/connect"
  lineWith d "this profile was removed from this device on another device of yours"
  threadDelay 2000000
  labelled (k + 1) (sent d t) [Only 0]
  labelled (k + 2) (rcvd cath t) [Only 0]
  labelled (k + 3) conns n

-- | E9y, increment 2. A device that was removed from the profile refuses to edit, to react and to delete for
-- everyone, in a contact and in a group, and to moderate, with the same error as a send, before anything is
-- changed: the items on the device and at the contacts stay as they were, and nothing is sent. The profile's
-- list of removed profiles (for the user picker of the apps) has the profile on the removed device only.
testDeviceRemovedRefusesChanges :: HasCallStack => TestParams -> IO ()
testDeviceRemovedRefusesChanges = withDevicesX 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  [Only uId] <- query_' d2 "SELECT user_id FROM users WHERE local_display_name = 'alice'"
  labelled 2 (removedIdsOf d2) []
  -- the items to change, made on the device that is removed later
  d2 `send` "@cath to edit"
  d2 `send` "@cath to delete"
  forM_ ["to edit", "to delete"] $ \t -> labelledFor 60 3 (rcvd cath t) [Only 1]
  cath `send` "@alice to react"
  labelledFor 60 4 (rcvd d2 "to react") [Only 1]
  d2 `send` "#team group to edit"
  d2 `send` "#team group to delete"
  forM_ [cath, dan] $ \c -> forM_ ["group to edit", "group to delete"] $ \t -> labelledFor 60 5 (rcvd c t) [Only 1]
  cath `send` "#team group to react"
  labelledFor 60 6 (rcvd d2 "group to react") [Only 1]
  forM_ [d1, d2] $ \d -> labelledFor 60 7 (itemsKept d) [Only 6]
  forM_ [(cath, 6), (dan, 3)] $ \(c, n) -> labelled 8 (itemsKept c) [Only n]
  -- the main device removes the other device
  d1 `send` "/device remove 1"
  labelledFor 60 10 (removedProfiles d2) [Only 1]
  lineWith d2 "the other device removed this device from the profile"
  labelledFor 60 11 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  labelled 12 (removedIdsOf d2) [uId]
  labelled 13 (removedIdsOf d1) []
  -- each change is refused with the error of a send
  refusedOn 20 d2 "! @cath (to edit) edited in the contact"
  refusedOn 21 d2 "\\ @cath to delete"
  refusedOn 22 d2 "+1 cath to react"
  refusedOn 23 d2 "! #team (group to edit) edited in the group"
  refusedOn 24 d2 "\\ #team group to delete"
  refusedOn 25 d2 "+1 #team group to react"
  refusedOn 26 d2 "\\\\ #team @cath group to react"
  threadDelay 3000000
  -- nothing changed on the device, on the main device and at the contacts
  forM_ [d1, d2] $ \d -> do
    labelled 30 (itemsKept d) [Only 6]
    labelled 31 (query_' d "SELECT COUNT(1) FROM chat_items WHERE item_edited = 1 OR item_text LIKE 'edited in%'") [Only 0]
    labelled 32 (query_' d "SELECT COUNT(1) FROM chat_item_reactions") [Only 0]
  forM_ [(cath, 6), (dan, 3)] $ \(c, n) -> do
    labelled 33 (itemsKept c) [Only n]
    labelled 34 (query_' c "SELECT COUNT(1) FROM chat_items WHERE item_edited = 1 OR item_text LIKE 'edited in%'") [Only 0]
    labelled 35 (query_' c "SELECT COUNT(1) FROM chat_item_reactions") [Only 0]
  where
    -- the items to change that are there and not deleted (dan has only the three of the group)
    itemsKept cc = query_' cc "SELECT COUNT(1) FROM chat_items WHERE item_text IN ('to edit', 'to delete', 'to react', 'group to edit', 'group to delete', 'group to react') AND item_deleted = 0"

-- The command is refused on a device that was removed from the profile (E9y), with the error of a send.
refusedOn :: HasCallStack => Int -> TestCC -> String -> IO ()
refusedOn k d cmd = do
  d `send` cmd
  timeout 30000000 (lineWith d "this profile was removed from this device on another device of yours") >>= \case
    Just () -> pure ()
    Nothing -> expectationFailure $ "check " <> show k <> ": not refused: " <> cmd

-- the profiles of the client that were removed from this device, as the apps read them for the user picker (E9y)
removedIdsOf :: HasCallStack => TestCC -> IO [Int]
removedIdsOf cc = withCCUser cc $ \u ->
  runExceptT (deviceChats u) `runReaderT` chatController cc >>= \case
    Right (CRDeviceChats _ _ _ _ _ _ _ ids) -> pure $ map fromIntegral ids
    Right _ -> fail "not the chats of the devices"
    Left e -> fail $ "the chats of the devices failed: " <> show e

-- the number of the profiles of the client that another device removed from this device (E9y)
removedProfiles :: TestCC -> IO [Only Int]
removedProfiles cc = query_' cc "SELECT COUNT(1) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice' AND p.removed_at IS NOT NULL"

-- what the device says to the apps in the list of the devices of the active profile: it was removed from the profile
removedInList :: HasCallStack => TestCC -> IO Bool
removedInList cc = withCCUser cc $ \u ->
  runExceptT (listDevices u) `runReaderT` chatController cc >>= \case
    Right (CRDevices _ _ _ _ _ _ _ removed) -> pure removed
    Right _ -> fail "not the list of the devices"
    Left e -> fail $ "the list of the devices failed: " <> show e
-- | A call that the user starts on a device that does not have the conversation, whichever device is the main
-- device: the device takes the conversation, the contact gets the invitation, its offer comes to the calling device,
-- the call is negotiated and ended from that device. Then the same from another device.
-- (A call of the contact rings only on the device that has the conversation: not made yet for the other devices.)
testDeviceCalls :: HasCallStack => Int -> TestParams -> IO ()
testDeviceCalls n = withDevices n $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
  let ctId cc name = do
        [Only i] <- withCCTransaction cc (\db -> DB.query db "SELECT contact_id FROM contacts WHERE local_display_name = ?" (Only (name :: String))) :: IO [Only Int]
        pure (show i)
      callItems cc t = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ?" (Only (t :: String))) :: IO [Only Int]
      callFrom k d = do
        c <- ctId d "cath"
        ca <- ctId cath "alice"
        d `send` ("/_call invite @" <> c <> " " <> serialize testCallType)
        callItems cath "incoming call: calling..." `shouldEventuallyReturn` [Only 1]
        held d `shouldEventuallyReturn` [Only 1]
        cath `send` ("/_call offer @" <> ca <> " " <> serialize testWebRTCCallOffer)
        callItems d "outgoing call: accepted" `shouldEventuallyReturn` [Only 1]
        d `send` ("/_call answer @" <> c <> " " <> serialize testWebRTCSession)
        callItems cath "incoming call: connecting..." `shouldEventuallyReturn` [Only 1]
        d `send` ("/_call end @" <> c)
        callItems cath "incoming call: connecting..." `shouldEventuallyReturn` [Only 0]
        callItems d "outgoing call: accepted" `shouldEventuallyReturn` [Only 0]
        -- a message after the call, from the first device
        head ds `send` ("@cath after call " <> show (k :: Int))
        rcvd cath ("after call " <> show k) `shouldEventuallyReturn` [Only 1]
        threadDelay 1000000
  -- the first device is the main device and has the conversation: the second device calls
  callFrom 1 (ds !! 1)
  -- the last device is made the main device, by the first device (E9m, A5a: only the main device gives its role);
  -- the second device calls again, then the first
  head ds `send` ("/device main " <> show (n - 1))
  labelledFor 30 0 (mainIsHere (last ds)) [Only 1]
  threadDelay 2000000
  callFrom 2 (ds !! 1)
  callFrom 3 (head ds)

-- | A call of the contact rings on all devices of the user. The user answers on a device that does not have the
-- conversation: it takes the conversation and keeps it until the call ends (a message sent on another device
-- during the call waits), the other devices stop ringing and show the call as accepted, then as ended.
-- A call rejected on one device stops ringing on all; a call that the contact ends before an answer is missed on all.
testDeviceIncomingCalls :: HasCallStack => Int -> TestParams -> IO ()
testDeviceIncomingCalls n = withDevices n $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
  let ctId cc name = do
        [Only i] <- withCCTransaction cc (\db -> DB.query db "SELECT contact_id FROM contacts WHERE local_display_name = ?" (Only (name :: String))) :: IO [Only Int]
        pure (show i)
      callItems t cc = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE ?" (Only (t :: String))) :: IO [Only Int]
      d1 = head ds
      d2 = ds !! 1
      d3 = ds !! 2
      others d = [d' | (i, d') <- zip [0 :: Int ..] ds, i /= d]
  ca <- ctId cath "alice"
  -- the first device has the conversation; the call rings on all devices
  cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
  forM_ ds $ \d -> labelled 1 (callItems "incoming call: calling..." d) [Only 1]
  -- the user answers on the second device
  c2 <- ctId d2 "cath"
  d2 `send` ("/_call offer @" <> c2 <> " " <> serialize testWebRTCCallOffer)
  labelled 2 (callItems "outgoing call: accepted" cath) [Only 1]
  labelled 3 (held d2) [Only 1]
  forM_ (others 1) $ \d -> do
    labelled 4 (callItems "incoming call: calling..." d) [Only 0]
    labelled 5 (callItems "incoming call: accepted" d) [Only 1]
  cath `send` ("/_call answer @" <> ca <> " " <> serialize testWebRTCSession)
  labelled 6 (callItems "incoming call: connecting..." d2) [Only 1]
  -- a message sent on the first device during the call does not take the conversation from the call
  d1 `send` "@cath during the call"
  threadDelay 4000000
  held d2 `shouldReturn` [Only 1]
  rcvd cath "during the call" `shouldReturn` [Only 0]
  -- the contact ends the call: it ends on the second device, the other devices show it as ended, the message is sent
  cath `send` ("/_call end @" <> ca)
  labelled 7 (callItems "incoming call: connecting..." d2) [Only 0]
  forM_ ds $ \d -> labelled 8 (callItems "incoming call: ended%" d) [Only 1]
  rcvd cath "during the call" `shouldEventuallyReturn` [Only 1]
  forM_ ds $ \d -> sent d "during the call" `shouldEventuallyReturn` [Only 1]
  threadDelay 1000000
  -- the second call is rejected on the third device (it does not have the conversation, and does not take it)
  cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
  forM_ ds $ \d -> labelled 9 (callItems "incoming call: calling..." d) [Only 1]
  c3 <- ctId d3 "cath"
  h3 <- held d3
  d3 `send` ("/_call reject @" <> c3)
  forM_ ds $ \d -> do
    labelled 10 (callItems "incoming call: calling..." d) [Only 0]
    labelled 11 (callItems "incoming call: rejected" d) [Only 1]
  held d3 `shouldReturn` h3
  cath `send` ("/_call end @" <> ca)
  threadDelay 1000000
  -- the third call ends before the user answers: missed on all devices
  cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
  forM_ ds $ \d -> labelled 12 (callItems "incoming call: calling..." d) [Only 1]
  cath `send` ("/_call end @" <> ca)
  forM_ ds $ \d -> do
    labelled 13 (callItems "incoming call: calling..." d) [Only 0]
    labelled 14 (callItems "incoming call: missed" d) [Only 1]
  -- the conversation works after the calls, from every device
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    d `send` ("@cath after calls " <> show i)
    rcvd cath ("after calls " <> show i) `shouldEventuallyReturn` [Only 1]
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1

-- E9c2: the contact id of a contact on a client, for the call commands
callCtId :: TestCC -> String -> IO String
callCtId cc name = do
  [Only i] <- withCCTransaction cc (\db -> DB.query db "SELECT contact_id FROM contacts WHERE local_display_name = ?" (Only name)) :: IO [Only Int]
  pure (show i)

-- the items of calls (both directions) whose text is like the pattern
callItemsLike :: String -> TestCC -> IO [Only Int]
callItemsLike t cc = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE ?" (Only t))

-- the sent items whose text is like the pattern (an outgoing call on this device or, mirrored, on another one)
sentCallItems :: String -> TestCC -> IO [Only Int]
sentCallItems t cc = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE ? AND item_sent = 1" (Only t))

-- the text of the last item of an incoming call
lastCallItem :: TestCC -> IO [Only String]
lastCallItem cc = withCCTransaction cc (`DB.query_` "SELECT item_text FROM chat_items WHERE item_text LIKE 'incoming call:%' ORDER BY chat_item_id DESC LIMIT 1")

-- the calls that the client has now (0 or 1: the tests have one contact)
currentCallsOf :: TestCC -> IO Int
currentCallsOf cc = length <$> readTVarIO (currentCalls $ chatController cc)

-- | E9c2 (a). Two devices answer the call at the same moment: one of them sends the offer and has the call, the
-- other stops ringing and shows the call as answered (on the other device), and no second offer goes to the contact
-- (the device that answers keeps the conversation from before its offer). Two rounds.
testDeviceCallAnswerTogether :: HasCallStack => TestParams -> IO ()
testDeviceCallAnswerTogether = withDevices 3 $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only 2]
  ca <- callCtId cath "alice"
  let d2 = ds !! 1
      d3 = ds !! 2
  c2 <- callCtId d2 "cath"
  c3 <- callCtId d3 "cath"
  forM_ [1 :: Int, 2] $ \k -> do
    cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
    -- check 1: the call rings on all devices
    forM_ ds $ \d -> labelled 1 (callItemsLike "incoming call: calling..." d) [Only 1]
    concurrently_
      (d2 `send` ("/_call offer @" <> c2 <> " " <> serialize testWebRTCCallOffer))
      (d3 `send` ("/_call offer @" <> c3 <> " " <> serialize testWebRTCCallOffer))
    -- check 2: the contact got the offer
    labelled 2 (callItemsLike "outgoing call: accepted" cath) [Only 1]
    -- check 3: one of the two devices has the call (the command of the other one waits for the conversation)
    labelledFor 40 3 (sum <$> mapM currentCallsOf [d2, d3]) 1
    n2 <- currentCallsOf d2
    let (winner, rest) = if n2 == 1 then (d2, [head ds, d3]) else (d3, [head ds, d2])
    -- check 4: it has the conversation
    labelled 4 (held winner) [Only 1]
    -- check 5: no device rings
    forM_ ds $ \d -> labelled 5 (callItemsLike "incoming call: calling..." d) [Only 0]
    forM_ rest $ \d -> do
      -- check 6: the other devices have no call; check 7: they show the call as answered
      labelled 6 (currentCallsOf d) 0
      labelled 7 (callItemsLike "incoming call: accepted" d) [Only 1]
    cath `send` ("/_call answer @" <> ca <> " " <> serialize testWebRTCSession)
    -- check 8: the answer of the contact came to the device that has the call
    labelled 8 (callItemsLike "incoming call: connecting..." winner) [Only 1]
    cath `send` ("/_call end @" <> ca)
    forM_ ds $ \d -> do
      -- check 9: the call ended on all devices; check 10: no device has a call (none sent a second offer)
      labelled 9 (callItemsLike "incoming call: ended%" d) [Only k]
      labelled 10 (currentCallsOf d) 0
    -- check 11: the contact has one call, ended
    labelled 11 (callItemsLike "outgoing call: ended%" cath) [Only k]
    -- the command of the other device ends (it waits for the conversation for deviceTakeWait)
    threadDelay 16000000
  -- check 12: the conversation works from every device after the calls
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    d `send` ("@cath after calls " <> show i)
    labelledFor 40 12 (rcvd cath ("after calls " <> show i)) [Only 1]

-- | E9c2 (b). The device that answered stops in the call (the process stops). The contact ends the call (its app
-- does it when the media stop: the chat core has no time limit of a call); the device that stopped had the
-- conversation and kept it for the call. After its restart it keeps it no more: another device takes it.
-- The same without the end of the contact: after the restart the conversation can be taken while the contact
-- still has the call, and the call ends for the contact later. In both, the end of the contact comes to a device
-- without the call, which ends the call item there and on the other devices (endLostCall).
testDeviceCallAnswererStops :: HasCallStack => TestParams -> IO ()
testDeviceCallAnswererStops = withDevicesX 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
  devs >>= mapM_ (\d -> activeDevices d `shouldEventuallyReturn` [Only 2])
  ca <- callCtId cath "alice"
  let answerOn k i = do
        cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
        -- check 1: the call rings on all devices
        devs >>= mapM_ (\d -> labelled 1 (callItemsLike "incoming call: calling..." d) [Only 1])
        d <- dev i
        c <- callCtId d "cath"
        d `send` ("/_call offer @" <> c <> " " <> serialize testWebRTCCallOffer)
        -- check 2: the contact got the offer; check 3: the answer came to the device; check 4: it has the conversation
        labelled 2 (callItemsLike "outgoing call: accepted" cath) [Only 1]
        cath `send` ("/_call answer @" <> ca <> " " <> serialize testWebRTCSession)
        labelled 3 (callItemsLike "incoming call: connecting..." d) [Only (k :: Int)]
        labelled 4 (held d) [Only 1]
  -- round 1: the second device answers and stops; the contact ends the call while it is stopped
  answerOn 1 2
  stopDev 2
  cath `send` ("/_call end @" <> ca)
  -- check 5: the call ended for the contact; check 6: the contact has no call
  labelled 5 (callItemsLike "outgoing call: ended%" cath) [Only 1]
  labelled 6 (currentCallsOf cath) 0
  startDev 2
  d1 <- dev 1
  d1 `send` "@cath after the restart 1"
  -- check 7: the first device took the conversation from the second device after its restart, and sent
  labelledFor 40 7 (rcvd cath "after the restart 1") [Only 1]
  labelled 8 (held d1) [Only 1]
  d2 <- dev 2
  labelled 9 (currentCallsOf d2) 0
  -- check 16: the restarted device got the end of the contact for the call that it lost in the restart: the call
  -- ended there and on the other devices
  devs >>= mapM_ (\d -> labelled 16 (callItemsLike "incoming call: ended%" d) [Only 1])
  threadDelay 1000000
  -- round 2: the third device answers and stops, and is started again while the contact still has the call
  answerOn 1 3
  stopDev 3
  startDev 3
  d1 `send` "@cath after the restart 2"
  -- check 10: the first device took the conversation from the third device after its restart
  labelledFor 40 10 (rcvd cath "after the restart 2") [Only 1]
  labelled 11 (held d1) [Only 1]
  cath `send` ("/_call end @" <> ca)
  -- check 12: the call ended for the contact
  labelled 12 (callItemsLike "outgoing call: ended%" cath) [Only 2]
  -- check 17: the first device got the end and has no call: it ended the call that did not end, and the other
  -- devices did too, also the device that was restarted in the call
  devs >>= mapM_ (\d -> labelled 17 (callItemsLike "incoming call: ended%" d) [Only 2])
  labelled 13 (currentCallsOf cath) 0
  -- check 14: the conversation works from the third device
  d3 <- dev 3
  d3 `send` "@cath from the third device"
  labelledFor 40 14 (rcvd cath "from the third device") [Only 1]
  labelled 15 (currentCallsOf d3) 0

-- | E9c2 (c). The device that has the conversation is offline when the contact calls: no device rings (the
-- invitation waits on the router for that device). When it is back within a minute, the call rings on all devices,
-- and the user answers on another device, which takes the conversation. Then the device that has the conversation
-- stops while the call rings, and the user answers on another device: it waits for the conversation until that
-- device is back.
testDeviceCallHolderOffline :: HasCallStack => TestParams -> IO ()
testDeviceCallHolderOffline = withDevicesC (const testCfg {deviceTakeWait = 300}) 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
  let cath = head os
      ringing d = callItemsLike "incoming call: calling..." d
  devs >>= mapM_ (\d -> activeDevices d `shouldEventuallyReturn` [Only 2])
  ca <- callCtId cath "alice"
  d1 <- dev 1
  labelled 1 (held d1) [Only 1]
  stopDev 1
  cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
  threadDelay 3000000
  -- check 2: nothing rings while the device with the conversation is offline
  forM_ [2, 3] $ \i -> dev i >>= \d -> labelled 2 (ringing d) [Only 0]
  startDev 1
  -- check 3: it rings on all devices when the device is back
  devs >>= mapM_ (\d -> labelledFor 40 3 (ringing d) [Only 1])
  d2 <- dev 2
  c2 <- callCtId d2 "cath"
  d2 `send` ("/_call offer @" <> c2 <> " " <> serialize testWebRTCCallOffer)
  -- check 4: the contact got the offer of the second device; check 5: it took the conversation
  labelled 4 (callItemsLike "outgoing call: accepted" cath) [Only 1]
  labelled 5 (held d2) [Only 1]
  -- check 6: no device rings
  devs >>= mapM_ (\d -> labelled 6 (ringing d) [Only 0])
  cath `send` ("/_call answer @" <> ca <> " " <> serialize testWebRTCSession)
  labelled 7 (callItemsLike "incoming call: connecting..." d2) [Only 1]
  cath `send` ("/_call end @" <> ca)
  -- check 8: the call ended on all devices
  devs >>= mapM_ (\d -> labelled 8 (callItemsLike "incoming call: ended%" d) [Only 1])
  threadDelay 1000000
  -- the second device has the conversation, and stops while the next call rings
  cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
  devs >>= mapM_ (\d -> labelled 9 (ringing d) [Only 1])
  stopDev 2
  d3 <- dev 3
  c3 <- callCtId d3 "cath"
  d3 `send` ("/_call offer @" <> c3 <> " " <> serialize testWebRTCCallOffer)
  threadDelay 2000000
  startDev 2
  -- check 10: the third device got the conversation when the second device was back, and sent its offer
  labelledFor 40 10 (callItemsLike "outgoing call: accepted" cath) [Only 1]
  labelled 11 (held d3) [Only 1]
  -- check 12: no device rings (the second device rang again after its start, with the invitation it kept)
  devs >>= mapM_ (\d -> labelled 12 (ringing d) [Only 0])
  cath `send` ("/_call answer @" <> ca <> " " <> serialize testWebRTCSession)
  labelled 13 (callItemsLike "incoming call: connecting..." d3) [Only 1]
  cath `send` ("/_call end @" <> ca)
  -- check 14: the second call ended on all devices
  devs >>= mapM_ (\d -> labelled 14 (callItemsLike "incoming call: ended%" d) [Only 2])
  devs >>= mapM_ (\d -> labelled 15 (currentCallsOf d) 0)

-- | E9c2 (d). The user rejects the call on one device while answering it on another: the devices end in the same
-- state, with one call or none. Round 1: the answering device has the conversation (its offer is sent at once, the
-- answer comes first); round 2: it does not (it takes the conversation first, the rejection comes first).
testDeviceCallRejectWhileAnswering :: HasCallStack => TestParams -> IO ()
testDeviceCallRejectWhileAnswering = withDevices 3 $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only 2]
  ca <- callCtId cath "alice"
  let d1 = head ds
      d2 = ds !! 1
      d3 = ds !! 2
  c2 <- callCtId d2 "cath"
  c3 <- callCtId d3 "cath"
  let round_ k = do
        cath `send` ("/_call invite @" <> ca <> " " <> serialize testCallType)
        -- check 1: it rings on all devices
        forM_ ds $ \d -> labelled 1 (callItemsLike "incoming call: calling..." d) [Only 1]
        concurrently_
          (d2 `send` ("/_call offer @" <> c2 <> " " <> serialize testWebRTCCallOffer))
          (d3 `send` ("/_call reject @" <> c3))
        -- check 2: no device rings
        forM_ ds $ \d -> labelled 2 (callItemsLike "incoming call: calling..." d) [Only 0]
        -- the command of the second device ends (with the call, or with no call: the rejection came first)
        threadDelay 5000000
        answered <- (== 1) <$> currentCallsOf d2
        when answered $ do
          -- check 4: the contact got the offer; the call is made and ended
          labelled 4 (callItemsLike "outgoing call: accepted" cath) [Only 1]
          cath `send` ("/_call answer @" <> ca <> " " <> serialize testWebRTCSession)
          labelled 5 (callItemsLike "incoming call: connecting..." d2) [Only 1]
        cath `send` ("/_call end @" <> ca)
        -- check 6: the call ended for the contact
        labelled 6 (currentCallsOf cath) 0
        forM_ ds $ \d -> do
          -- check 7: no device has a call; check 8: the last call is ended (answered) or rejected on every device
          labelled 7 (currentCallsOf d) 0
          labelled 8 (map (\(Only s) -> takeWhile (/= '(') s) <$> lastCallItem d) [if answered then "incoming call: ended " else "incoming call: rejected"]
        -- check 9: the devices show the call in the same way
        texts <- mapM lastCallItem ds
        unless (all (== head texts) texts) $ expectationFailure $ "check 9 (round " <> show (k :: Int) <> "): the devices show the call differently: " <> show texts
        threadDelay 1000000
  -- round 1: the second device has the conversation
  d2 `send` "@cath before the calls"
  labelled 10 (rcvd cath "before the calls") [Only 1]
  labelled 11 (held d2) [Only 1]
  round_ 1
  -- round 2: the first device has it
  d1 `send` "@cath between the calls"
  labelled 12 (rcvd cath "between the calls") [Only 1]
  labelled 13 (held d1) [Only 1]
  round_ 2
  -- check 14: the conversation works from every device after the calls
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    d `send` ("@cath after calls " <> show i)
    labelledFor 40 14 (rcvd cath ("after calls " <> show i)) [Only 1]

-- | E9c2 (e). The call that the user starts on one device is shown on the other devices too, as an outgoing call
-- (nothing rings there), with how it ended on the device of the call: ended with its duration, or missed.
testDeviceOutgoingCallItems :: HasCallStack => TestParams -> IO ()
testDeviceOutgoingCallItems = withDevices 3 $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only 2]
  ca <- callCtId cath "alice"
  let d1 = head ds
      d2 = ds !! 1
      d3 = ds !! 2
  c1 <- callCtId d1 "cath"
  c2 <- callCtId d2 "cath"
  -- the second device calls (it takes the conversation), the call is made, the device ends it
  d2 `send` ("/_call invite @" <> c2 <> " " <> serialize testCallType)
  labelled 1 (callItemsLike "incoming call: calling..." cath) [Only 1]
  forM_ [d1, d3] $ \d -> do
    -- check 2: the other devices show the outgoing call; check 3: nothing rings there
    labelled 2 (sentCallItems "outgoing call: calling..." d) [Only 1]
    labelled 3 (currentCallsOf d) 0
  cath `send` ("/_call offer @" <> ca <> " " <> serialize testWebRTCCallOffer)
  labelled 4 (callItemsLike "outgoing call: accepted" d2) [Only 1]
  d2 `send` ("/_call answer @" <> c2 <> " " <> serialize testWebRTCSession)
  labelled 5 (callItemsLike "incoming call: connecting..." cath) [Only 1]
  d2 `send` ("/_call end @" <> c2)
  labelled 6 (sentCallItems "outgoing call: ended%" d2) [Only 1]
  forM_ [d1, d3] $ \d -> do
    -- check 7: the other devices show it ended; check 8: and not calling
    labelled 7 (sentCallItems "outgoing call: ended%" d) [Only 1]
    labelled 8 (sentCallItems "outgoing call: calling..." d) [Only 0]
  threadDelay 1000000
  -- the second device calls again and ends the call before the contact answers: missed
  d2 `send` ("/_call invite @" <> c2 <> " " <> serialize testCallType)
  forM_ [d1, d3] $ \d -> labelled 9 (sentCallItems "outgoing call: calling..." d) [Only 1]
  d2 `send` ("/_call end @" <> c2)
  labelled 10 (sentCallItems "outgoing call: missed" d2) [Only 1]
  forM_ [d1, d3] $ \d -> labelled 11 (sentCallItems "outgoing call: missed" d) [Only 1]
  threadDelay 1000000
  -- the first device calls, and the contact ends the call before it answers
  d1 `send` ("/_call invite @" <> c1 <> " " <> serialize testCallType)
  labelled 12 (callItemsLike "incoming call: calling..." cath) [Only 1]
  forM_ [d2, d3] $ \d -> labelled 13 (sentCallItems "outgoing call: calling..." d) [Only 1]
  cath `send` ("/_call end @" <> ca)
  forM_ ds $ \d -> do
    -- check 14: missed on every device (its own or mirrored: two calls); check 15: one item for each call
    labelled 14 (sentCallItems "outgoing call: missed" d) [Only 2]
    labelled 15 (sentCallItems "outgoing call:%" d) [Only 3]
    labelled 16 (currentCallsOf d) 0
  -- check 17: the contact saw three calls, and no other item of a call
  labelled 17 (callItemsLike "%call:%" cath) [Only 3]

-- | The devices send to the contact in turns and at the same time, the contact sends all the time, so the
-- conversation moves between the devices while messages are sent and received. `rounds` rounds; in a round one
-- device (or two at the same time, in every third round) sends `k` messages and the contact sends `k` messages:
-- 4 * rounds * k messages or a bit more in total, counting both directions and both senders of the double rounds.
-- At the end:
-- - the contact has every message of the devices once, the messages of one device in the order it sent them;
-- - every device has every message of every device once, the messages of one device in order,
--   and every message of the contact once, in the order the contact sent them;
-- - one device has the conversation, and no message waits to be sent.
testDeviceTraffic :: HasCallStack => Int -> Int -> Int -> TestParams -> IO ()
testDeviceTraffic n rounds k = withDevices n $ \ds cath -> do
  forM_ ds $ \d -> activeDevices d `shouldEventuallyReturn` [Only (n - 1)]
  let pick x = (x * 1103515245 + 12345) `mod` 2147483648 :: Int
      -- the round, the seed, the next number of each device, the next number of the contact
      go :: Int -> Int -> [Int] -> Int -> IO ([Int], Int)
      go r x nexts c
        | r > rounds = pure (nexts, c)
        | otherwise = do
            let x1 = pick x
                x2 = pick x1
                a = (x1 `div` 65536) `mod` n
                b = (x2 `div` 65536) `mod` n
                senders = if r `mod` 3 == 0 && a /= b then [a, b] else [a]
                sendFrom i = forM_ [nexts !! i .. nexts !! i + k - 1] $ \m -> (ds !! i) `send` ("@cath d" <> show (i + 1) <> "-" <> show m)
                sendCath = forM_ [c .. c + k - 1] $ \m -> cath `send` ("@alice c-" <> show m)
            mapConcurrently_ id (sendCath : map sendFrom senders)
            let nexts' = [if i `elem` senders then m + k else m | (i, m) <- zip [0 ..] nexts]
            -- what a grant of the conversation carries: the rows of the agent for the connections that were given
            when (r `mod` 10 == 0) $ do
              sizes <- forM ds $ \d -> forM ["messages", "rcv_messages", "snd_messages", "snd_message_deliveries", "encrypted_rcv_message_hashes", "skipped_messages", "commands"] $ \t ->
                withCCAgentTransaction d (\db -> DB.query_ db $ "SELECT COUNT(1) FROM " <> t <> " WHERE conn_id IN (SELECT conn_id FROM conn_leases)") :: IO [Only Int]
              parts <- forM ds $ \d -> withCCAgentTransaction d (\db -> DB.query_ db "SELECT COALESCE(MAX(part_no), 0) FROM lease_grant_parts") :: IO [Only Int]
              let leased = " WHERE conn_id IN (SELECT conn_id FROM conn_leases)"
                  byteQueries =
                    [ "SELECT COALESCE(SUM(LENGTH(msg_body)), 0) FROM messages" <> leased,
                      "SELECT COALESCE(SUM(LENGTH(msg_encrypt_key)), 0) FROM snd_messages" <> leased,
                      "SELECT COALESCE(SUM(LENGTH(ratchet_state)), 0) FROM ratchets" <> leased,
                      "SELECT COALESCE(SUM(LENGTH(command)), 0) FROM commands" <> leased,
                      "SELECT COALESCE(SUM(LENGTH(agent_msg)), 0) FROM snd_message_bodies WHERE snd_message_body_id IN (SELECT snd_message_body_id FROM snd_messages" <> leased <> ")",
                      "SELECT COALESCE(MAX(LENGTH(snapshot)), 0) FROM lease_grants"
                    ]
              bytes <- forM ds $ \d -> forM byteQueries $ \q -> withCCAgentTransaction d (\db -> DB.query_ db q) :: IO [Only Int]
              putStrLn $ "DIAG round " <> show r <> " bytes (message bodies, encrypt keys, ratchet, commands, unsent bodies, a grant that waits), the largest of the devices: " <> show (map maximum $ transpose $ map (map (sum . map fromOnly)) bytes)
              putStrLn $ "DIAG round " <> show r <> " sizes (messages, rcv, snd, deliveries, hashes, skipped, commands), the largest of the devices: " <> show (map maximum $ transpose $ map (map (sum . map fromOnly)) sizes) <> ", last part " <> show (maximum $ map (sum . map fromOnly) parts)
            -- the round ends when the contact has the messages of the round, so that the next device takes
            -- the conversation from a device that still sends or receives only in the rounds with two senders
            waitFor 120 (countLike cath "d_-%" False) (sum nexts' - n) `onException` do
              atCath <- textsLike cath "d_-%" False
              let expected = concat [["d" <> show i <> "-" <> show m | m <- [1 .. next - 1]] | (i, next) <- zip [1 :: Int ..] nexts']
                  missing = filter (`notElem` atCath) expected
              putStrLn $ "DIAG round " <> show r <> ", senders " <> show (map (+ 1) senders) <> ", missing at the contact: " <> show missing
              forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
                h <- held d
                waiting <- withCCTransaction d (\db -> DB.query_ db "SELECT COUNT(1) FROM device_pending_sends") :: IO [Only Int]
                rows <- forM missing $ \t -> withCCTransaction d (\db -> DB.query db "SELECT item_text, item_sent, item_status, shared_msg_id IS NOT NULL FROM chat_items WHERE item_text = ?" (Only t)) :: IO [(String, Int, String, Bool)]
                putStrLn $ "DIAG device " <> show i <> ": held " <> show h <> ", pending sends " <> show waiting <> ", items " <> show (concat rows)
              forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
                leases <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT holds, epoch_n FROM conn_leases") :: IO [(Int, Int)]
                logs <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT log_ts, log_event, epoch_n FROM lease_log ORDER BY lease_log_id DESC LIMIT 5") :: IO [(String, String, Int)]
                dels <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), COUNT(1) FROM snd_message_deliveries WHERE failed = 0 GROUP BY 1") :: IO [(Int, Int)]
                cmds <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT conn_id IN (SELECT conn_id FROM device_conns), CAST(command_tag AS TEXT), COUNT(1) FROM commands WHERE failed = 0 GROUP BY 1, 2") :: IO [(Int, String, Int)]
                grants <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT COUNT(1) FROM lease_grants") :: IO [Only Int]
                grantRows <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT substr(hex(to_conn_id), 1, 8), epoch_n FROM lease_grants") :: IO [(String, Int)]
                delRows <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT substr(hex(conn_id), 1, 8), failed, COUNT(1), MIN(snd_message_delivery_id) FROM snd_message_deliveries GROUP BY 1, 2") :: IO [(String, Int, Int, Int)]
                partRows <- withCCAgentTransaction d (\db -> DB.query_ db "SELECT substr(hex(from_conn_id), 1, 8), epoch_n, COUNT(1) FROM lease_grant_parts GROUP BY 1, 2") :: IO [(String, Int, Int)]
                devRows <- withCCTransaction d (\db -> DB.query_ db "SELECT device_id, substr(hex(agent_conn_id), 1, 8), device_status FROM devices") :: IO [(Int, String, String)]
                putStrLn $ "DIAG device " <> show i <> " detail: grants (to, epoch) " <> show grantRows <> ", deliveries (conn, failed, count, first) " <> show delRows <> ", grant parts (from, epoch, count) " <> show partRows <> ", devices " <> show devRows
                unackedDiag i d
                putStrLn $ "DIAG device " <> show i <> " agent: leases (holds, epoch) " <> show leases <> ", deliveries waiting (to a device, count) " <> show dels <> ", commands waiting " <> show cmds <> ", grants waiting " <> show grants <> ", log " <> show logs
              forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
                ls <- filter (\l -> "error" `isInfixOf` l) <$> allLines d
                putStrLn $ "DIAG device " <> show i <> " error lines: " <> show ls
            go (r + 1) x2 nexts' (c + k)
  (nexts, c) <- go 1 (n * 7919 + rounds) (replicate n 1) 1
  let sentTexts = [["d" <> show i <> "-" <> show m | m <- [1 .. next - 1]] | (i, next) <- zip [1 :: Int ..] nexts]
      cathTexts = ["c-" <> show m | m <- [1 .. c - 1]]
      total = length (concat sentTexts)
  putStrLn $ "traffic: " <> show n <> " devices, " <> show total <> " messages to the contact, " <> show (length cathTexts) <> " from the contact"
  waitFor 180 (countLike cath "d_-%" False) total
  forM_ ds $ \d -> do
    waitFor 180 (countLike d "d_-%" True) total
    waitFor 180 (countLike d "c-%" False) (length cathTexts)
  threadDelay 2000000
  -- the contact
  atCath <- textsLike cath "d_-%" False
  checkAll "the contact" sentTexts atCath
  -- the devices
  forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
    mine <- textsLike d "d_-%" True
    checkAll ("device " <> show i <> ", sent") sentTexts mine
    theirs <- textsLike d "c-%" False
    unless (theirs == cathTexts) $ expectationFailure $ "device " <> show i <> ", received: " <> describeDiff cathTexts theirs
    query_' d "SELECT COUNT(1) FROM device_pending_sends" `shouldReturn` [Only 0]
  (sum . map fromOnly . concat <$> mapM held ds) `shouldEventuallyReturn` 1
  -- and no client showed an error
  forM_ (zip [1 :: Int ..] (ds <> [cath])) $ \(i, cc) -> do
    errs <- filter (\l -> "error" `isInfixOf` l) <$> allLines cc
    unless (null errs) $ expectationFailure $ "client " <> show i <> " showed errors: " <> show (take 10 errs) <> " (" <> show (length errs) <> ")"
  where
    checkAll :: HasCallStack => String -> [[String]] -> [String] -> IO ()
    checkAll who expected got = do
      unless (length got == length (concat expected)) $ expectationFailure $ who <> ": " <> show (length (concat expected)) <> " messages expected, " <> show (length got) <> " found; " <> describeDiff (concat expected) got
      forM_ (zip [1 :: Int ..] expected) $ \(i, ts) -> do
        let got' = filter (("d" <> show i <> "-") `isPrefixOf`) got
        unless (got' == ts) $ expectationFailure $ who <> ", the messages of device " <> show i <> ": " <> describeDiff ts got'

allLines :: TestCC -> IO [String]
allLines cc = go []
  where
    go acc = timeout 1000000 (getTermLine cc) >>= maybe (pure $ reverse acc) (\l -> go (l : acc))

-- the last lines of the terminal that are not the lines of messages
lastLines :: TestCC -> IO [String]
lastLines cc = reverse . take 12 . reverse . filter (\l -> not ("@cath d" `isInfixOf` l) && not ("cath> c-" `isInfixOf` l)) <$> go []
  where
    go acc = timeout 300000 (getTermLine cc) >>= maybe (pure $ reverse acc) (\l -> go (l : acc))

-- what is missing, what is there twice and where the order differs first
describeDiff :: [String] -> [String] -> String
describeDiff expected got =
  let missing = filter (`notElem` got) expected
      extra = filter (`notElem` expected) got
      twice = [t | (t, i) <- zip got [0 :: Int ..], t `elem` take i got]
      firstDiff = take 1 [(e, g) | (e, g) <- zip expected got, e /= g]
   in "missing " <> show (take 10 missing) <> " (" <> show (length missing) <> "), not expected " <> show (take 10 extra) <> ", twice " <> show (take 10 twice) <> " (" <> show (length twice) <> "), first difference of the order (expected, found) " <> show firstDiff

countLike :: TestCC -> String -> Bool -> IO Int
countLike cc pat isSent = do
  [Only c] <- withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text LIKE ? AND item_sent = ?" (pat, if isSent then 1 else 0 :: Int)
  pure c

-- in the order that the conversation shows them
textsLike :: TestCC -> String -> Bool -> IO [String]
textsLike cc pat isSent =
  map fromOnly <$> withCCTransaction cc (\db -> DB.query db "SELECT item_text FROM chat_items WHERE item_text LIKE ? AND item_sent = ? ORDER BY item_ts, chat_item_id" (pat, if isSent then 1 else 0 :: Int))

-- as shouldEventuallyReturn, saying which check of the test it is
labelled :: (HasCallStack, Eq a, Show a) => Int -> IO a -> a -> IO ()
labelled = labelledFor 20

labelledFor :: (HasCallStack, Eq a, Show a) => Int -> Int -> IO a -> a -> IO ()
labelledFor secs k action expected = go (secs * 10)
  where
    go left = do
      r <- action
      if r == expected
        then pure ()
        else if left == 0 then expectationFailure ("check " <> show k <> ": expected " <> show expected <> ", got " <> show r) else threadDelay 100000 >> go (left - 1)

-- waits until the number is reached; fails with the number that was reached after the seconds without a change
waitFor :: HasCallStack => Int -> IO Int -> Int -> IO ()
waitFor secs get expected = go secs (-1)
  where
    go left prev = do
      c <- get
      if c >= expected
        then pure ()
        else
          if left <= 0
            then expectationFailure $ show expected <> " expected, " <> show c <> " after " <> show secs <> " seconds without a change"
            else threadDelay 1000000 >> go (if c == prev then left - 1 else secs) c

-- 1 while the device, the main device of its profile, adds or removes a device (E9m)
pendingChanges :: TestCC -> IO [Only Int]
pendingChanges cc = query_' cc "SELECT COUNT(1) FROM device_profiles WHERE pending_change IS NOT NULL"

-- the number of the devices that this device added and that did not say yet that they take part in the profile (E9m)
joinPending :: TestCC -> IO [Only Int]
joinPending cc = query_' cc "SELECT COUNT(1) FROM devices WHERE join_pending = 1"

-- on a device that was added to the profile of alice: 0 when it takes part, 1 while it waits for the list of the
-- main device, 2 while it waits for a device of the list (E9m, A4)
joinGate :: TestCC -> IO [Only Int]
joinGate cc = query_' cc "SELECT COALESCE((SELECT p.join_gate FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'), 0)"

-- the uid of the device in the profile of alice
ownDeviceUid :: TestCC -> IO [Only String]
ownDeviceUid cc = withCCTransaction cc (`DB.query_` "SELECT p.device_uid FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'")

-- the uids of the devices that were removed from the profile, as the device has them
removedDeviceUids :: TestCC -> IO [Only String]
removedDeviceUids cc = withCCTransaction cc (`DB.query_` "SELECT device_uid FROM device_removed_uids ORDER BY device_uid")

-- what the device has as the main device of the profile of alice: NULL (this device), a device, or -1 (a device
-- that it does not know)
setMainDeviceView :: TestCC -> Maybe Int -> IO ()
setMainDeviceView cc mainId = withCCTransaction cc $ \db -> DB.execute db "UPDATE device_profiles SET main_device_id = ? WHERE user_id IN (SELECT user_id FROM users WHERE local_display_name = 'alice')" (Only mainId)

-- 1 when the device has itself as the main device of the profile of alice
mainIsHere :: TestCC -> IO [Only Int]
mainIsHere cc = query_' cc "SELECT COUNT(1) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice' AND p.main_device_id IS NULL"

-- the uid of the main device of the profile of alice, as the device has it
mainUidOf :: TestCC -> IO [Only (Maybe String)]
mainUidOf cc = withCCTransaction cc (`DB.query_` "SELECT COALESCE((SELECT dv.device_uid FROM devices dv WHERE dv.device_id = p.main_device_id), p.device_uid) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'")

-- on the main device: the number of the devices that answered its hand-over that is not complete (E9m, A5a)
handoverAnswers :: TestCC -> IO [Only Int]
handoverAnswers cc = query_' cc "SELECT COUNT(1) FROM devices d JOIN device_profiles p ON p.user_id = d.user_id WHERE p.pending_change = 'main' AND d.handover_ack = p.handover_seq"

-- | E9m, A5a with F3: only the main device gives its role to another device, and the other device is the main
-- device only when every device of the profile answered. The second device, which is not the main device, names no
-- main device (neither another device nor itself without saying that the main device is lost). The first device
-- gives its role to the second device while the third device is offline: the second device answers, and nothing
-- changes; the first device adds and removes no device in that time. When the third device is back and answered,
-- the second device is the main device on all three, and it removes the third device: the first device, which is
-- not the main device any more, takes that from it, and adds no device itself.
-- (Before: the device where the user chose told the others at once, also a device that was not the main device, and
-- a device that had not read it yet dropped the "ask" of the new main device.)
testDeviceMainHandOver :: HasCallStack => TestParams -> IO ()
testDeviceMainHandOver = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  dev 3 >>= \d3 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  [Only uid2] <- ownDeviceUid d2
  -- a device that is not the main device
  d2 `send` "/device main 2"
  d2 `send` "/device main 0"
  threadDelay 3000000
  labelled 2 (mainIsHere d2) [Only 0]
  labelled 3 (mainIsHere d1) [Only 1]
  lineWith d2 "the main device of the profile is chosen on the main device"
  lineWith d2 "this device is not the main device of the profile"
  stopDev 3
  -- the main device: the hand-over waits for the third device
  d1 `send` "/device main 1"
  labelled 4 (pendingChanges d1) [Only 1]
  labelledFor 30 5 (handoverAnswers d1) [Only 1]
  lineWith d1 "it is the main device of the profile when all your devices answered, waiting for device(s) 2"
  labelled 6 (mainIsHere d1) [Only 1]
  labelled 7 (mainIsHere d2) [Only 0]
  d1 `send` "/device add"
  lineWith d1 "is being made the main device of the profile"
  d1 `send` "/device forget 2"
  lineWith d1 "is being made the main device of the profile"
  labelled 8 (activeDevices d1) [Only 2]
  -- the third device is back and answers
  startDev 3
  d3 <- dev 3
  labelledFor 60 9 (pendingChanges d1) [Only 0]
  labelledFor 30 10 (mainIsHere d2) [Only 1]
  labelled 11 (mainIsHere d1) [Only 0]
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 12 (mainUidOf d) [Only (Just uid2)]
  -- the first device is not the main device any more
  d1 `send` "/device add"
  lineWith d1 "pair new devices on the main device of the profile"
  -- the new main device removes the third device (its second device), and the first device takes that from it
  d2 `send` "/device remove 2"
  labelledFor 90 13 (activeDevices d2) [Only 1]
  labelledFor 90 14 (activeDevices d1) [Only 1]
  labelledFor 60 15 (query_' d3 "SELECT COUNT(1) FROM devices") [Only 0]
  labelledFor 60 16 (pendingChanges d2) [Only 0]
  cath `send` "@alice after the hand-over"
  forM_ [d1, d2] $ \d -> labelledFor 60 17 (rcvd d "after the hand-over") [Only 1]

-- | E9m, A5a, rule 3 of the hand-over: every device of the profile is connected to the device that becomes the
-- main device. The third device is added while the second device is offline, and takes part when the "ask" to the
-- second device aged (5 s here, set in the test and taken back at its end). Then it does not use the invitation of
-- the second device (it has another main device for that time, -1, set in its database on purpose and set back: no
-- command makes two devices of a profile that stay unconnected). The main device gives its role to the third
-- device: the second device answers that it is not connected to it, and the hand-over ends; the first device is
-- the main device as before, and adds and removes again.
testDeviceMainNotConnected :: HasCallStack => TestParams -> IO ()
testDeviceMainNotConnected = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  stopDev 2
  setDeviceAging (chatController d1) (Just 5)
  (`finally` setDeviceAging (chatController d1) Nothing) $ do
    pairDeviceNoWait d1 2 d3
    labelledFor 60 2 (pendingChanges d1) [Only 0]
    labelledFor 30 3 (joinPending d1) [Only 0]
    labelled 4 (joinGate d3) [Only 0]
    setMainDeviceView d3 (Just (-1))
    startDev 2
    d2 <- dev 2
    -- the second device made its invitation for the third device, which does not use it
    labelledFor 90 5 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 2]
    threadDelay 8000000
    labelled 6 (query_' d3 "SELECT COUNT(1) FROM devices") [Only 1]
    labelled 7 (activeDevices d2) [Only 1]
    setMainDeviceView d3 (Just 1)
    d1 `send` "/device main 2"
    threadDelay 1000000
    labelledFor 30 8 (pendingChanges d1) [Only 0]
    labelled 9 (mainIsHere d1) [Only 1]
    labelled 10 (mainIsHere d3) [Only 0]
    lineWith d1 "the main device was not changed"
    -- the first device is the main device: it removes the third device
    d1 `send` "/device remove 2"
    labelledFor 90 11 (activeDevices d1) [Only 1]

-- | E9m, A5a: the devices take a hand-over from the device that they have as the main device only. The third device
-- has itself as the main device (set in its database on purpose: no command makes a second main device without
-- the confirmation of the user, and an earlier version has no hand-over) and gives "its" role to the second
-- device: the first and the second device do not answer, the hand-over is not complete, and nothing changes on
-- them.
testDeviceMainNotFromMain :: HasCallStack => TestParams -> IO ()
testDeviceMainNotFromMain = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  [Only uid1] <- ownDeviceUid d1
  setMainDeviceView d3 Nothing
  d3 `send` "/device main 2"
  threadDelay 6000000
  labelled 2 (pendingChanges d3) [Only 1]
  labelled 3 (mainIsHere d3) [Only 1]
  labelled 4 (mainIsHere d1) [Only 1]
  labelled 5 (mainIsHere d2) [Only 0]
  labelled 6 (mainUidOf d2) [Only (Just uid1)]
  lineWith d3 "it is the main device of the profile when all your devices answered, waiting for device(s) 1, 2"

-- | E9m, A5a, the way out when the main device is lost (Kacper, 2026-12-25): a device that is not the main device
-- makes itself the main device only with the confirmation of the user (lost=on, which the apps send after their
-- dialog). The first device, the main device, is offline. The second device does not forget it and does not make
-- itself the main device without the confirmation. With it, it is the main device on the third device too, and
-- forgets the first device: the third device is told when the notice aged (5 s here, set in the test and taken
-- back at its end). When the first device is back after all, it reads that the second device is the main device
-- and that it was removed, and leaves the profile.
testDeviceMainLost :: HasCallStack => TestParams -> IO ()
testDeviceMainLost = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d2 <- dev 2
  d3 <- dev 3
  dev 1 >>= \d1 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  [Only uid2] <- ownDeviceUid d2
  -- The second device had the conversation before, so that its agent has the connection: a device takes by force
  -- only a connection that it had (E8, F9; a conversation that only the lost device ever had stays there).
  d2 `send` "@cath from the second"
  labelledFor 60 15 (rcvd cath "from the second") [Only 1]
  labelled 16 (held d2) [Only 1]
  -- the first device has the conversation, and the other devices know it
  dev 1 >>= \d1 -> do
    d1 `send` "@cath from the first"
    labelled 13 (rcvd cath "from the first") [Only 1]
    forM_ [d2, d3] $ \d -> labelled 14 (sent d "from the first") [Only 1]
    labelled 17 (held d2) [Only 0]
    d1 `send` "/devices"
    threadDelay 2000000
  stopDev 1
  d2 `send` "/device forget 1"
  lineWith d2 "remove devices on the main device of the profile"
  d2 `send` "/device main 0"
  threadDelay 3000000
  labelled 2 (mainIsHere d2) [Only 0]
  labelled 3 (mainUidOf d3) =<< mainUidOf d2
  lineWith d2 "Only when the main device is lost or broken: /device main 0 lost=on"
  setDeviceAging (chatController d2) (Just 5)
  (`finally` setDeviceAging (chatController d2) Nothing) $ do
    d2 `send` "/device main 0 lost=on"
    lineWith d2 "this device is the main device of the profile"
    labelled 4 (mainIsHere d2) [Only 1]
    labelledFor 30 5 (mainUidOf d3) [Only (Just uid2)]
    -- the new main device forgets the device that is lost, and takes its conversation
    d2 `send` "/device forget 1"
    labelledFor 90 6 (activeDevices d3) [Only 1]
    labelledFor 60 7 (pendingChanges d2) [Only 0]
    labelledFor 120 8 (held d2) [Only 1]
    d2 `send` "@cath from the new main device"
    labelledFor 60 9 (rcvd cath "from the new main device") [Only 1]
    -- the old main device comes back
    startDev 1
    d1 <- dev 1
    labelledFor 90 10 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 0]
    labelled 11 (mainIsHere d2) [Only 1]
    labelled 12 (activeDevices d2) [Only 1]

-- | E9m4: the record of the main device is deleted on the other devices when it left without giving its role to
-- another device, as a main device with an earlier version does (here the second device, the main device after a
-- hand-over, is set in its database as a device that has another main device, so that it leaves without a
-- hand-over). No device that stays makes itself the main device: the main device is not known on both (-1), and the
-- third device adds no device. The way out still works: the user makes the first device the main device (lost=on),
-- the third device follows it, and the first device adds a device again.
-- (Before: each device that stayed made itself the main device when the record was deleted: two main devices.)
testDeviceMainRecordDeleted :: HasCallStack => TestParams -> IO ()
testDeviceMainRecordDeleted = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev} _ -> do
  let mainView d = withCCTransaction d (`DB.query_` "SELECT p.main_device_id FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'") :: IO [Only (Maybe Int)]
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  [Only uid1] <- ownDeviceUid d1
  [Only uid2] <- ownDeviceUid d2
  d1 `send` "/device main 1"
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (mainUidOf d) [Only (Just uid2)]
  labelledFor 30 3 (pendingChanges d1) [Only 0]
  setMainDeviceView d2 (Just (-1))
  d2 `send` "/user dev2"
  threadDelay 500000
  d2 `send` "/_delete user 2 del_smp=on"
  forM_ [d1, d3] $ \d -> labelledFor 90 4 (activeDevices d) [Only 1]
  forM_ [d1, d3] $ \d -> do
    labelled 5 (mainIsHere d) [Only 0]
    labelled 6 (mainView d) [Only (Just (-1))]
  d3 `send` "/device add"
  lineWith d3 "This device does not know which device is the main device of the profile"
  labelled 7 (pendingChanges d3) [Only 0]
  -- the way out
  d1 `send` "/device main 0 lost=on"
  lineWith d1 "this device is the main device of the profile"
  labelled 8 (mainIsHere d1) [Only 1]
  labelledFor 30 9 (mainUidOf d3) [Only (Just uid1)]
  labelled 10 (mainIsHere d3) [Only 0]
  d1 `send` "/device add"
  _ <- linkOf d1
  labelled 11 (pendingChanges d1) [Only 1]

-- | E9m4: a main device that stops being the main device keeps no change that it began. The first device makes an
-- invitation for a device (the add is pending), and the user makes the second device the main device without it
-- (lost=on while the first device is online, as when the user took it for lost). The first device reads the "me" of
-- the second device and stops being the main device: the add is not pending there any more. When the second device
-- gives the role back, the first device adds a device again.
-- (Before: the add stayed recorded on the first device, which then refused to add or remove a device and to give its
-- role until the invitation was 10 minutes old.)
testDeviceStepDownPending :: HasCallStack => TestParams -> IO ()
testDeviceStepDownPending = withDevicesK 2 2 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  d1 `send` "/device add"
  _ <- linkOf d1
  labelled 2 (pendingChanges d1) [Only 1]
  d2 `send` "/device main 0 lost=on"
  lineWith d2 "this device is the main device of the profile"
  labelledFor 30 3 (mainIsHere d1) [Only 0]
  labelled 4 (pendingChanges d1) [Only 0]
  d2 `send` "/device main 1"
  labelledFor 30 5 (mainIsHere d1) [Only 1]
  labelledFor 30 6 (mainIsHere d2) [Only 0]
  d1 `send` "/device add"
  _ <- linkOf d1
  labelled 7 (pendingChanges d1) [Only 1]

-- | E9m, A5a: the main device leaves only after it gave its role to another device, and two hand-overs follow each
-- other. The first device makes the third device the main device. The profile is deleted on the third device while
-- the second device is offline: the third device cannot give its role (30 s), stays the main device and keeps the
-- profile. When the second device is back the profile is deleted there again: the third device gives its role to
-- its first device (the first device of the test), then its conversations, and leaves. The first device is the main
-- device on both devices that stay, and has the conversation.
-- (Before: the main device that left named another device the main device without waiting for any device.)
testDeviceMainLeaves :: HasCallStack => TestParams -> IO ()
testDeviceMainLeaves = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  [Only uid1] <- ownDeviceUid d1
  d1 `send` "/device main 2"
  labelledFor 30 2 (mainIsHere d3) [Only 1]
  labelledFor 30 3 (pendingChanges d1) [Only 0]
  d3 `send` "@cath from the third"
  labelled 4 (rcvd cath "from the third") [Only 1]
  labelled 5 (held d3) [Only 1]
  stopDev 2
  d3 `send` "/user dev3"
  threadDelay 500000
  d3 `send` "/_delete user 2 del_smp=on"
  -- the command waits 30 seconds for the answers, and a line of the terminal is awaited for 20
  threadDelay 20000000
  lineWith d3 "another device has to be the main device before the profile is deleted here"
  labelled 6 (pendingChanges d3) [Only 0]
  labelled 7 (mainIsHere d3) [Only 1]
  labelled 8 (activeDevices d3) [Only 2]
  labelled 9 (mainIsHere d1) [Only 0]
  startDev 2
  d2 <- dev 2
  threadDelay 3000000
  d3 `send` "/_delete user 2 del_smp=on"
  forM_ [d1, d2] $ \d -> labelledFor 90 10 (activeDevices d) [Only 1]
  labelled 11 (mainIsHere d1) [Only 1]
  labelledFor 30 12 (mainUidOf d2) [Only (Just uid1)]
  labelledFor 60 13 (held d1) [Only 1]
  d1 `send` "@cath after the third left"
  labelledFor 60 14 (rcvd cath "after the third left") [Only 1]

-- | Race 1 of E9m (two devices added at the same time on two devices never learnt of each other): a device that is
-- not the main device adds no device, and the main device adds one device at a time. While the invitation of the
-- first add is not used, and until the other devices are connected to the new device, it makes no other invitation,
-- removes no device and gives the role of the main device to no device.
testDeviceTwoAdds :: HasCallStack => TestParams -> IO ()
testDeviceTwoAdds = withDevicesK 2 4 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
      mainHere d = query_' d "SELECT COUNT(1) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice' AND p.main_device_id IS NULL"
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  d4 <- dev 4
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  -- the second device is not the main device
  d2 `send` "/device add"
  lineWith d2 "pair new devices on the main device of the profile"
  labelled 2 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 1]
  labelled 3 (pendingChanges d2) [Only 0]
  -- the main device: one invitation
  d1 `send` "/device add"
  link <- linkOf d1
  labelled 4 (pendingChanges d1) [Only 1]
  d1 `send` "/device add"
  lineWith d1 "is being added to the profile"
  d1 `send` "/device remove 1"
  lineWith d1 "is being added to the profile"
  d1 `send` "/device forget 1"
  lineWith d1 "is being added to the profile"
  d1 `send` "/device main 1"
  lineWith d1 "is being added to the profile"
  labelled 5 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 2]
  labelled 6 (activeDevices d1) [Only 1]
  labelled 7 (mainHere d1) [Only 1]
  labelled 8 (mainHere d2) [Only 0]
  -- the invitation is used: the third device is connected to both
  joinDevice d1 2 d3 link
  labelledFor 60 9 (pendingChanges d1) [Only 0]
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 10 (activeDevices d) [Only 2]
  -- and the main device adds the next device
  pairDevice d1 3 d4
  forM_ [d1, d2, d3, d4] $ \d -> labelledFor 60 11 (activeDevices d) [Only 3]
  cath `send` "@alice to all four"
  forM_ [d1, d2, d3, d4] $ \d -> labelledFor 60 12 (rcvd d "to all four") [Only 1]

-- | Race 2 of E9m (a device that was removed, and did not know it yet, added a device with the help of a device
-- that did not know of the removal yet either; the new device never learnt who was removed). A device that is not
-- the main device adds a device anyway: it has itself as the main device (set in its database here; an earlier
-- version does not ask who the main device is). The other devices have another main device: they drop its "ask",
-- make no invitation for the new device, and the new device is connected to the device that added it only.
testDeviceNotMainInvites :: HasCallStack => TestParams -> IO ()
testDeviceNotMainInvites = withDevicesK 3 4 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  d4 <- dev 4
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  forM_ [d1, d2, d3] $ \d -> labelled 2 (query_' d "SELECT COUNT(1) FROM devices") [Only 2]
  -- The database of the third device is edited on purpose (kept by the decision of 2026-12-24): no command brings a
  -- device that is not the main device to add a device any more, and the other devices must drop what such a device
  -- sends (an earlier version, or a device that does not know yet that it was removed).
  setMainDeviceView d3 Nothing
  d3 `send` "/device add"
  link <- linkOf d3
  joinDevice d3 3 d4 link
  labelledFor 60 3 (activeDevices d3) [Only 3]
  threadDelay 8000000
  -- no device made an invitation for the new device, and it has the device that added it only
  forM_ [d1, d2] $ \d -> labelled 4 (query_' d "SELECT COUNT(1) FROM devices") [Only 2]
  labelled 5 (query_' d4 "SELECT COUNT(1) FROM devices") [Only 1]
  labelled 6 (activeDevices d4) [Only 1]

-- | The other half of race 2: the new device takes the invitation of another device ("join") from its main device
-- only. The main device adds the third device while the second one is offline; then the third device has another
-- device as the main device (set in its database: -1, a device that it does not know). When the second device is
-- back it answers the main device, which passes its invitation on: the third device does not use it.
-- (Without the change in the database this is testDeviceAddedWhileOffline: the devices connect.)
testDeviceJoinNotFromMain :: HasCallStack => TestParams -> IO ()
testDeviceJoinNotFromMain = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  stopDev 2
  pairDeviceNoWait d1 2 d3
  labelled 2 (activeDevices d3) [Only 1]
  labelled 3 (pendingChanges d1) [Only 1]
  -- The database of the third device is edited on purpose (kept by the decision of 2026-12-24): no command gives a
  -- new device another main device than the device that added it, and it must drop a "join" that is not from its
  -- main device.
  setMainDeviceView d3 (Just (-1))
  startDev 2
  d2 <- dev 2
  -- the second device answered the main device with an invitation for the third device (its record of it), and the
  -- main device passed it on. The third device does not use it and does not say that it takes part: the add is
  -- complete on the main device when its "ask" to the second device aged (more than 30 seconds after it was sent).
  labelledFor 90 41 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 2]
  labelledFor 90 4 (pendingChanges d1) [Only 0]
  threadDelay 8000000
  labelled 5 (query_' d3 "SELECT COUNT(1) FROM devices") [Only 1]
  labelled 6 (activeDevices d2) [Only 1]

-- | The list of the main device in the copy of the profile (E9m, A3). The main device removes the second device: it
-- and the third device keep the uid of the removed device. Then the main device has the uid of the third device as
-- removed too, while the third device is still its device (set in its database: a device that was removed and still
-- runs, in the time before the devices know). The fourth device is added: it gets both uids, and when it uses the
-- invitation of the third device and learns its uid, it ends that connection.
testDeviceRemovedList :: HasCallStack => TestParams -> IO ()
testDeviceRemovedList = withDevicesK 3 4 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  d4 <- dev 4
  forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  [Only u2] <- ownDeviceUid d2
  [Only u3] <- ownDeviceUid d3
  forM_ [d1, d3] $ \d -> labelled 2 (removedDeviceUids d) []
  d1 `send` "/device remove 1"
  labelledFor 90 3 (activeDevices d1) [Only 1]
  labelledFor 30 4 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  labelledFor 30 5 (activeDevices d3) [Only 1]
  forM_ [d1, d3] $ \d -> labelledFor 30 6 (removedDeviceUids d) [Only u2]
  labelledFor 90 7 (pendingChanges d1) [Only 0]
  withCCTransaction d1 $ \db -> DB.execute db "INSERT INTO device_removed_uids (user_id, device_uid, created_at) SELECT user_id, ?, datetime('now') FROM users WHERE local_display_name = 'alice'" (Only u3)
  -- the fourth device is the third device of the first one
  pairDeviceNoWait d1 3 d4
  labelledFor 30 8 (removedDeviceUids d4) (sort [Only u2, Only u3])
  -- the third device answered the main device, and the main device passed its invitation on
  labelledFor 90 9 (pendingChanges d1) [Only 0]
  threadDelay 8000000
  labelled 10 (withCCTransaction d4 (\db -> DB.query db "SELECT COUNT(1) FROM devices WHERE device_uid = ?" (Only u3))) [Only (0 :: Int)]
  labelled 11 (activeDevices d4) [Only 1]
  labelled 12 (query_' d4 "SELECT COUNT(1) FROM devices") [Only 1]

-- | F4 of E9m: the devices are named by their uids in what the main device tells the others, and a device that was
-- connected before the uids has none on the main device (here it is taken away in the database of the main device,
-- while the device is offline). The main device adds and removes no device until it has the uid: it asks the device
-- for it, and when the device is back and answered, it adds and removes.
testDeviceNoUid :: HasCallStack => TestParams -> IO ()
testDeviceNoUid = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  labelled 2 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_uid IS NOT NULL") [Only 1]
  stopDev 2
  withCCTransaction d1 $ \db -> DB.execute db "UPDATE devices SET device_uid = NULL WHERE device_id = ?" (Only (1 :: Int))
  forM_ ["/device add", "/device remove 1", "/device forget 1"] $ \c -> do
    d1 `send` c
    lineWith d1 "does not have the identifier of device 1"
  labelled 3 (query_' d1 "SELECT COUNT(1) FROM devices") [Only 1]
  labelled 4 (activeDevices d1) [Only 1]
  labelled 5 (pendingChanges d1) [Only 0]
  startDev 2
  d2 <- dev 2
  labelledFor 90 6 (query_' d1 "SELECT COUNT(1) FROM devices WHERE device_uid IS NOT NULL") [Only 1]
  pairDevice d1 2 d3
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 7 (activeDevices d) [Only 2]
  d1 `send` "/device remove 1"
  labelledFor 90 8 (activeDevices d1) [Only 1]
  labelledFor 30 9 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  labelledFor 30 10 (activeDevices d3) [Only 1]

-- | E9m, A4 with F1 (i), and A2. A device is added while another device of the profile is lost (it is offline, and
-- does not come back in the test). The new device has the lost device in the list of the main device: it does not
-- take part in the profile (it does not ask for the conversation, its message waits), and the add is not complete on
-- the main device, which removes nothing and gives the role of the main device to no device. When the "ask" of the
-- main device to the lost device aged, the main device tells the new device: it takes part, gets the conversation
-- and sends, and the add is complete. Then the main device forgets the lost device: the new device is told of the
-- removal only when the notice of the agent to the lost device aged, and until then the removal is not complete (no
-- device is added).
-- The aging time of the main device is 15 seconds here instead of the time of the agent (34 seconds): set in the
-- test and taken back at its end.
testDeviceAddWhileLost :: HasCallStack => TestParams -> IO ()
testDeviceAddWhileLost = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev} os -> do
  let cath = head os
  d1 <- dev 1
  d3 <- dev 3
  d2 <- dev 2
  labelled 1 (activeDevices d2) [Only 1]
  uid2 <- ownDeviceUid d2
  stopDev 2
  setDeviceAging (chatController d1) (Just 15)
  (`finally` setDeviceAging (chatController d1) Nothing) $ do
    pairDeviceNoWait d1 2 d3
    -- the new device has the list of the main device, and waits for the lost device
    labelled 2 (joinGate d3) [Only 2]
    labelled 3 (pendingChanges d1) [Only 1]
    labelled 4 (joinPending d1) [Only 1]
    d3 `send` "@cath from the new device"
    d1 `send` "/device forget 1"
    lineWith d1 "is being added to the profile"
    d1 `send` "/device main 2"
    lineWith d1 "is being added to the profile"
    threadDelay 4000000
    -- the new device did not ask for the conversation: it does not have it, and the contact got nothing
    labelled 5 (rcvd cath "from the new device") [Only 0]
    labelled 6 (held d3) [Only 0]
    labelled 7 (joinGate d3) [Only 2]
    -- the "ask" to the lost device aged: the new device takes part, and the add is complete
    labelledFor 60 8 (joinGate d3) [Only 0]
    labelledFor 30 9 (pendingChanges d1) [Only 0]
    labelledFor 30 10 (joinPending d1) [Only 0]
    labelledFor 60 11 (rcvd cath "from the new device") [Only 1]
    labelledFor 30 12 (held d3) [Only 1]
    labelled 13 (sent d1 "from the new device") [Only 1]
    -- the lost device can be removed now
    labelled 14 (removedDeviceUids d3) []
    d1 `send` "/device forget 1"
    labelledFor 30 15 (pendingChanges d1) [Only 1]
    labelledFor 30 16 (activeDevices d1) [Only 1]
    d1 `send` "/device add"
    lineWith d1 "is being removed from the profile"
    threadDelay 5000000
    -- the notice to the lost device did not age yet: the new device is not told, and the removal is not complete
    labelled 17 (removedDeviceUids d3) []
    labelled 18 (pendingChanges d1) [Only 1]
    -- it aged: the new device is told, both keep the uid of the removed device, and the removal is complete
    labelledFor 60 19 (removedDeviceUids d3) uid2
    labelledFor 30 20 (removedDeviceUids d1) uid2
    labelledFor 30 21 (pendingChanges d1) [Only 0]
    d1 `send` "@cath after the removal"
    labelledFor 60 22 (rcvd cath "after the removal") [Only 1]
    labelledFor 60 23 (sent d3 "after the removal") [Only 1]

-- the numbered messages of the device for its first other device that wait there, over the window
outboxWaiting :: TestCC -> IO [Only Int]
outboxWaiting cc = query_' cc "SELECT COUNT(1) FROM device_outbox WHERE device_id = 1 AND agent_msg_id IS NULL"

-- | E9m, F5: as testDeviceAddWhileLost, with a device that is lost for long: the window of its numbered messages
-- is full (4 messages here, set in the test and taken back at its end), and numbered messages wait on the main
-- device. The "ask" for the new device and the notice of the removal are not numbered: they reach the router of the
-- lost device and age, so the add is complete, and then the removal. (Numbered, the "ask" stayed on the main device:
-- the add was never complete, and the lost device could not be removed.)
testDeviceLostWindowFull :: HasCallStack => TestParams -> IO ()
testDeviceLostWindowFull = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev} os -> do
  let cath = head os
  d1 <- dev 1
  d3 <- dev 3
  d2 <- dev 2
  labelled 1 (activeDevices d2) [Only 1]
  uid2 <- ownDeviceUid d2
  setDeviceAging (chatController d1) (Just 12)
  (`finally` setDeviceAging (chatController d1) Nothing) $ withDeviceWindow [d1, d2, d3] 4 $ do
    stopDev 2
    forM_ [1 :: Int .. 8] $ \i -> do
      d1 `send` ("@cath filling " <> show i)
      labelled 2 (rcvd cath ("filling " <> show i)) [Only 1]
    -- the window of the lost device is full: messages for it wait on the main device
    labelledFor 30 3 ((> [Only 0]) <$> outboxWaiting d1) True
    pairDeviceNoWait d1 2 d3
    labelled 4 (joinGate d3) [Only 2]
    labelled 5 (pendingChanges d1) [Only 1]
    -- the "ask" aged: the new device takes part, and the add is complete
    labelledFor 60 6 (joinGate d3) [Only 0]
    labelledFor 30 7 (pendingChanges d1) [Only 0]
    labelled 8 ((> [Only 0]) <$> outboxWaiting d1) True
    -- the lost device is removed: the new device is told when the notice aged, and the removal is complete
    d1 `send` "/device forget 1"
    labelledFor 30 9 (pendingChanges d1) [Only 1]
    labelledFor 60 10 (removedDeviceUids d3) uid2
    labelledFor 30 11 (pendingChanges d1) [Only 0]
    d3 `send` "@cath after the removal"
    labelledFor 60 12 (rcvd cath "after the removal") [Only 1]

-- the number of the version of the choice of the main device that the device has (E8, F15)
mainSeqOf :: TestCC -> IO [Only Int]
mainSeqOf cc = query_' cc "SELECT COALESCE(p.main_seq, 0) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'"

-- The device as one that made itself the main device of the profile of alice with this version, set in its database
-- on purpose: its messages are not sent by this (see craftMainNotice).
craftMainVersion :: TestCC -> Int -> IO ()
craftMainVersion cc n = withCCTransaction cc $ \db -> DB.execute db "UPDATE device_profiles SET main_device_id = NULL, main_seq = ?, main_uid = device_uid WHERE user_id IN (SELECT user_id FROM users WHERE local_display_name = 'alice')" (Only n)

-- A choice of the main device for a device of the device (by its number there), put into its notices on purpose.
-- Without a message of the agent: the notice was not given to the agent (the agent failed, or the chat was stopped),
-- and is given when the next notice is sent or the chat starts. With one: what happened to it is not known.
craftMainNotice :: TestCC -> Int -> DeviceChatMsg -> Maybe Int -> IO ()
craftMainNotice cc dId msg agentMsgId = do
  ts <- getCurrentTime
  withCCTransaction cc $ \db -> DB.execute db "INSERT INTO device_notices (user_id, device_id, kind, body, agent_msg_id, created_at) SELECT user_id, ?, 'main', ?, ?, ? FROM users WHERE local_display_name = 'alice'" (dId, DB.Binary (encodeDeviceMsg msg), agentMsgId, ts)

-- | E8, F15 (fix 1): a device gets the notices of another device in the order they were made, also when the agent
-- did not take an earlier one. The second device is the main device by a choice that the first device did not get:
-- its "me" was not given to the agent (both set in its database on purpose: no command makes the agent fail). It
-- gives its role to the first device: the "handover" is sent after the "me", so the first device has the second
-- device as the main device when it reads the "handover", answers it, and is the main device again, with the
-- version of the hand-over.
-- (Before: only the new notice was given to the agent; the first device dropped the "handover" of a device that
-- was not its main device, and the hand-over waited.)
testDeviceNoticeOrder :: HasCallStack => TestParams -> IO ()
testDeviceNoticeOrder = withDevicesK 2 2 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  craftMainVersion d2 1
  craftMainNotice d2 1 (DCMMain "me" (Just 1)) Nothing
  d2 `send` "/device main 1"
  labelledFor 20 2 (mainSeqOf d1) [Only 2]
  labelled 3 (mainIsHere d1) [Only 1]
  labelledFor 30 4 (mainIsHere d2) [Only 0]
  labelledFor 30 5 (pendingChanges d2) [Only 0]
  labelledFor 30 6 (query_' d2 "SELECT COUNT(1) FROM device_notices WHERE kind IN ('main', 'handover', 'list')") [Only 0]

-- | E8, F15 (fix 2): the main device does not stop being the main device while what happened to one of its notices
-- is not known. The first device has a notice for the second device with a message of the agent that the agent
-- does not have (put into its database on purpose: the event of the agent for it was lost). It gives its role to
-- the second device: the second device answers, and the first device stays the main device until the notice was
-- sent again and accepted (retryNotices, after 30 seconds); then the second device is the main device.
testDeviceMainNoticeUnknown :: HasCallStack => TestParams -> IO ()
testDeviceMainNoticeUnknown = withDevicesK 2 2 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  craftMainNotice d1 1 (DCMMain "me" (Just 0)) (Just 999999)
  d1 `send` "/device main 1"
  labelledFor 20 2 (handoverAnswers d1) [Only 1]
  threadDelay 5000000
  labelled 3 (mainIsHere d1) [Only 1]
  labelled 4 (pendingChanges d1) [Only 1]
  labelledFor 90 5 (mainIsHere d2) [Only 1]
  labelled 6 (mainIsHere d1) [Only 0]
  labelled 7 (query_' d1 "SELECT COUNT(1) FROM device_notices WHERE agent_msg_id = 999999") [Only 0]

-- | E8, F15, the version of the choice of the main device: a "me" that comes late changes nothing. The first device
-- gives its role to the second device (version 1). Then the third device gets two "me" of the first device, one
-- without a version (as a device with an earlier version of the app sends it) and one with the version 0 (as the
-- first device said it before the hand-over): they are put into the notices of the first device on purpose, and
-- sent when its chat starts again. The third device keeps the second device as the main device.
-- (Before: "me" was taken from every device of the profile.)
testDeviceMainStale :: HasCallStack => TestParams -> IO ()
testDeviceMainStale = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d2 <- dev 2
  d3 <- dev 3
  [Only uid2] <- ownDeviceUid d2
  dev 1 >>= \d1 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    d1 `send` "/device main 1"
    forM_ [d1, d2, d3] $ \d -> labelledFor 30 2 (mainUidOf d) [Only (Just uid2)]
    labelledFor 30 3 (mainSeqOf d3) [Only 1]
    -- for its second device, the third device of the test
    craftMainNotice d1 2 (DCMMain "me" Nothing) Nothing
    craftMainNotice d1 2 (DCMMain "me" (Just 0)) Nothing
  stopDev 1
  startDev 1
  d1 <- dev 1
  -- they were sent, and the router of the third device accepted them
  labelledFor 60 4 (query_' d1 "SELECT COUNT(1) FROM device_notices WHERE kind = 'main'") [Only 0]
  threadDelay 4000000
  labelled 5 (mainUidOf d3) [Only (Just uid2)]
  labelled 6 (mainSeqOf d3) [Only 1]
  labelled 7 (mainIsHere d2) [Only 1]

-- | E8, F15, the version of the choice of the main device: of two devices that the user made the main device at
-- the same time (the main device is taken for lost on both), the one with the greater uid stays, on every device.
-- The second device is in that state by its database, set on purpose, with its "me" not sent yet (two commands
-- cannot be brought to run before either message comes). The third device is made the main device by the command,
-- with the same number. Then the chat of the second device starts again and sends its "me". All three devices have
-- the device with the greater uid as the main device, and one of the two is the main device.
testDeviceMainTwoLost :: HasCallStack => TestParams -> IO ()
testDeviceMainTwoLost = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  [Only uid3] <- ownDeviceUid d3
  winner <- dev 2 >>= \d2 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    [Only uid2] <- ownDeviceUid d2
    craftMainVersion d2 1
    forM_ [1, 2 :: Int] $ \i -> craftMainNotice d2 i (DCMMain "me" (Just 1)) Nothing
    d3 `send` "/device main 0 lost=on"
    labelledFor 30 2 (mainUidOf d1) [Only (Just uid3)]
    let later = max uid2 uid3
    labelledFor 30 3 (mainUidOf d2) [Only (Just later)]
    pure later
  stopDev 2
  startDev 2
  d2 <- dev 2
  forM_ [d1, d2, d3] $ \d -> labelledFor 60 4 (mainUidOf d) [Only (Just winner)]
  labelledFor 60 5 (query_' d2 "SELECT COUNT(1) FROM device_notices WHERE kind = 'main'") [Only 0]
  threadDelay 4000000
  forM_ [d1, d2, d3] $ \d -> labelled 6 (mainUidOf d) [Only (Just winner)]
  mains <- mapM mainIsHere [d2, d3]
  labelled 7 (pure $ sum [k | [Only k] <- mains]) 1

-- | E8, F16: a device that is not the main device names no other device as the main device, also with a greater
-- number. The second device has two such messages in its notices (put there on purpose: no command sends them from
-- a device that is not the main device), sent when its chat starts again: it names itself to the third device and
-- the third device to the first, with the number 5. The third device drops it. The first device, the main device,
-- drops it and says "me" again with the number 6: all devices have it as the main device, with that number.
testDeviceMainNotNamed :: HasCallStack => TestParams -> IO ()
testDeviceMainNotNamed = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  [Only uid1] <- ownDeviceUid d1
  [Only uid3] <- ownDeviceUid d3
  dev 2 >>= \d2 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    [Only uid2] <- ownDeviceUid d2
    -- its first device is the first device of the test, its second device the third
    craftMainNotice d2 2 (DCMMain (T.pack $ "uid:" <> uid2) (Just 5)) Nothing
    craftMainNotice d2 1 (DCMMain (T.pack $ "uid:" <> uid3) (Just 5)) Nothing
  stopDev 2
  startDev 2
  d2 <- dev 2
  labelledFor 60 2 (query_' d2 "SELECT COUNT(1) FROM device_notices WHERE kind = 'main'") [Only 0]
  forM_ [d1, d2, d3] $ \d -> labelledFor 30 3 (mainSeqOf d) [Only 6]
  forM_ [d1, d2, d3] $ \d -> labelled 4 (mainUidOf d) [Only (Just uid1)]
  labelled 5 (mainIsHere d1) [Only 1]

-- | E8, F16 (round 4): the main device says "me" again at most once against a device while nothing changed. The first
-- device, the main device, removes the second device (its record and the removal are set in its database on purpose:
-- a removal by the command lets the second device leave at once). The second device makes itself the main device
-- twice before it read its removal, with the numbers 3 and 7 (two notices put into its database on purpose, sent when
-- its chat starts again). The first device drops both: after the first it says "me" with the number 4, after the
-- second nothing. The third device has the first device as the main device, with the number 4.
-- (Before: it said "me" after each, a number above the other; two main devices that each removed the other did so
-- without end.)
testDeviceMainReassertOnce :: HasCallStack => TestParams -> IO ()
testDeviceMainReassertOnce = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  [Only uid1] <- ownDeviceUid d1
  dev 2 >>= \d2 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    [Only uid2] <- ownDeviceUid d2
    ts <- getCurrentTime
    withCCTransaction d1 $ \db -> do
      DB.execute db "UPDATE devices SET device_status = 'removing' WHERE device_uid = ?" (Only uid2)
      DB.execute db "UPDATE device_profiles SET pending_change = 'remove', pending_device_id = (SELECT device_id FROM devices WHERE device_uid = ?), pending_at = ? WHERE user_id IN (SELECT user_id FROM users WHERE local_display_name = 'alice')" (uid2, ts)
    -- its first device is the first device of the test
    craftMainNotice d2 1 (DCMMain "me" (Just 3)) Nothing
    craftMainNotice d2 1 (DCMMain "me" (Just 7)) Nothing
  stopDev 2
  startDev 2
  d2 <- dev 2
  labelledFor 60 2 (query_' d2 "SELECT COUNT(1) FROM device_notices WHERE kind = 'main'") [Only 0]
  labelledFor 30 3 (mainSeqOf d1) [Only 4]
  threadDelay 5000000
  labelled 4 (mainSeqOf d1) [Only 4]
  labelled 5 (mainIsHere d1) [Only 1]
  labelledFor 30 6 (mainSeqOf d3) [Only 4]
  labelled 7 (mainUidOf d3) [Only (Just uid1)]

-- | E8, F16 (round 4, the open window): an "ask" from a device of the profile that is not the main device here is
-- kept and not acknowledged, and processed when that device is the main device again. The third device has the
-- second device as the main device (set in its database on purpose: so it is when it followed a device that made
-- itself the main device and was removed). The first device, the main device, sends it an "ask" (put into its
-- notices on purpose, for a device that it does not have: the invitation is made and not used). The third device
-- makes no invitation and does not acknowledge the message. Then the first device says "me" with a later number (a
-- notice put there on purpose): the third device has it as the main device, makes the invitation and acknowledges
-- the "ask".
-- (Before: the "ask" was dropped and acknowledged; the third device never knew the new device, and its forced
-- takeovers ended without notifying it.)
testDeviceHeldAsk :: HasCallStack => TestParams -> IO ()
testDeviceHeldAsk = withDevicesK 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d2 <- dev 2
  d3 <- dev 3
  [Only uid2] <- ownDeviceUid d2
  [Only uid3] <- ownDeviceUid d3
  uid1 <- dev 1 >>= \d1 -> do
    forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    [Only uid1] <- ownDeviceUid d1
    pure uid1
  [Only id2] <- deviceIdOf d3 uid2
  setMainDeviceView d3 (Just id2)
  threadDelay 3000000
  base <- unackedDeviceMsgs d3
  dev 1 >>= \d1 -> do
    [Only id3] <- deviceIdOf d1 uid3
    craftNotice d1 id3 "ask" (Just 77) (DCMIntro DeviceIntro {introStep = "ask", introId = 77, introLink = Nothing})
  stopDev 1
  startDev 1
  dev 1 >>= \d1 -> labelledFor 60 2 (query_' d1 "SELECT COUNT(1) FROM device_notices WHERE kind = 'ask' AND agent_msg_id IS NULL") [Only 0]
  labelledFor 30 3 (unackedDeviceMsgs d3) (map (\(Only n) -> Only (n + 1)) base)
  labelled 4 (deviceRecords d3) [Only 2]
  dev 1 >>= \d1 -> do
    [Only id3] <- deviceIdOf d1 uid3
    craftNotice d1 id3 "main" Nothing (DCMMain "me" (Just 5))
  stopDev 1
  startDev 1
  labelledFor 60 5 (mainUidOf d3) [Only (Just uid1)]
  labelledFor 30 6 (deviceRecords d3) [Only 3]
  labelledFor 30 7 (unackedDeviceMsgs d3) base

-- | E8, F16 (guards 1 and 2): a device makes itself the main device (lost=on), and the main device adds a device,
-- only while the fence of the device is open. The fence is taken as closed by a setting of the test (a test cannot
-- close the fence of the agent; taken back at its end): the first device, the main device, makes no invitation, and
-- the second device does not make itself the main device. With the fence open both work.
testDeviceMainLostFenced :: HasCallStack => TestParams -> IO ()
testDeviceMainLostFenced = withDevicesK 2 2 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  let shut d closed = setDeviceFenceShut (chatController d) closed
  (`finally` (shut d1 False >> shut d2 False)) $ do
    shut d1 True
    d1 `send` "/device add"
    lineWith d1 "did not read everything that your other devices sent it yet"
    labelled 2 (pendingChanges d1) [Only 0]
    shut d1 False
    shut d2 True
    d2 `send` "/device main 0 lost=on"
    lineWith d2 "did not read everything that your other devices sent it yet"
    labelled 3 (mainIsHere d2) [Only 0]
    shut d2 False
    d2 `send` "/device main 0 lost=on"
    lineWith d2 "this device is the main device of the profile"
    labelled 4 (mainIsHere d2) [Only 1]
    labelledFor 30 5 (mainIsHere d1) [Only 0]

-- | E9m (E8, F19): a message of the main device that could not be decrypted can be its "ask" for a new device. The
-- main device takes the "ask" as aged at the router, and the new device takes part without the device that lost it;
-- that device does not know the new device, and a forced takeover of it would not notify the new device. Here the
-- second device takes the "ask" for the third device as lost (a setting of the test: a test cannot make the agent
-- fail to decrypt one message; the encryption is agreed again as after such a failure). It waits for the list of
-- the devices of the first device, the main device, and the first device does not send it until the test lets it (a
-- setting of the test). Meanwhile:
-- - the third device takes part without the second device, which knows only the first device;
-- - the second device does not make itself the main device (lost=on);
-- - a forced takeover of the conversation with cath on the second device does not end (it is started by a crafted
--   message of the first device that says that it abandoned the conversation; the first device gives it to the
--   agent with its next notice, "me" for /device main 0), well after the wait of the agent (about 35 seconds).
-- Then the first device sends its list: the second device asks it for the "ask" for the third device, connects to
-- it, does not wait any more, and the takeover ends.
-- The aging time of the main device is 10 seconds; all settings are taken back at the end of the test.
testDeviceLostAskList :: HasCallStack => TestParams -> IO ()
testDeviceLostAskList = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  forM_ [d1, d2] $ \d -> labelled 1 (activeDevices d) [Only 1]
  -- the second device gets the conversation with cath once and gives it back to the first device: its agent has the
  -- connection then. A device takes by force only a connection that its agent has (takeConnectionForced, E8 F9),
  -- and a device has a connection only from a grant, not from the copy of the profile.
  d2 `send` "@cath from the waiting device"
  labelledFor 60 101 (rcvd cath "from the waiting device") [Only 1]
  labelledFor 30 102 (held d2) [Only 1]
  d1 `send` "@cath back on the first device"
  labelledFor 60 103 (rcvd cath "back on the first device") [Only 1]
  labelledFor 30 104 (held d2) [Only 0]
  setDeviceAging (chatController d1) (Just 10)
  setDeviceLoseAsk (chatController d2) (Just 1)
  setDeviceListResendHeld (chatController d1) True
  let reset = do
        setDeviceAging (chatController d1) Nothing
        setDeviceListResendHeld (chatController d1) False
        setDeviceLoseAsk (chatController d2) Nothing
  (`finally` reset) $ do
    pairDeviceNoWait d1 2 d3
    -- the second device lost the "ask", and waits for the list of the main device
    labelledFor 30 2 (listWaitOf d2) [Only 1]
    -- the "ask" aged on the main device: the third device takes part, without the second device
    labelledFor 60 3 (joinGate d3) [Only 0]
    labelledFor 30 4 (pendingChanges d1) [Only 0]
    labelled 5 (activeDevices d2) [Only 1]
    labelled 6 (activeDevices d3) [Only 1]
    d2 `send` "/device main 0 lost=on"
    lineWith d2 "did not get the list of your devices from it again"
    labelled 7 (mainIsHere d2) [Only 0]
    -- a forced takeover on the second device: the first device says that it abandoned the conversation with cath
    [Only cathConn] <- withCCTransaction d2 (`DB.query_` "SELECT c.agent_conn_id FROM connections c JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath'") :: IO [Only AgentConnId]
    labelled 8 (held d2) [Only 0]
    [Only uid2] <- ownDeviceUid d2
    [Only id2] <- deviceIdOf d1 uid2
    craftNotice d1 id2 "abandoned" Nothing (DCMAbandoned [cathConn])
    d1 `send` "/device main 0"
    lineWith d1 "this device is the main device of the profile"
    labelledFor 60 9 (query_' d1 "SELECT COUNT(1) FROM device_notices WHERE kind = 'abandoned'") [Only 0]
    -- the takeover does not end while the second device waits, well after the wait of the agent
    threadDelay 50000000
    labelled 10 (held d2) [Only 0]
    labelled 11 (listWaitOf d2) [Only 1]
    -- the main device sends its list after the encryption was agreed again: the second device connects to the third
    -- device, and does not wait any more. The list after the "me" above stays held: this is the list at RSOk.
    setDeviceListResendHeldAfterMe (chatController d1)
    labelledFor 90 12 (activeDevices d2) [Only 2]
    labelledFor 60 13 (activeDevices d3) [Only 2]
    labelledFor 30 14 (listWaitOf d2) [Only 0]
    -- the takeover ends now (it notifies the third device too)
    labelledFor 120 15 (held d2) [Only 1]

-- | E9m (E8, F21 Q3): the second device is offline longer than the aging time, so the "ask" of the main device for
-- the third device aged: the third device takes part without it, and is not connected to it. A forced takeover on
-- the third device (started by a crafted "abandoned" from the first device) would not notify the second device,
-- which reads the "ask" when it is back and goes on writing. So the takeover does not end while the third device is
-- not connected to the second device, also when the chat of the third device starts again (the agent goes on with the
-- takeover when it starts, and the chat sets the hold before: initListWait); it ends when they are connected (the
-- second device is back). A chat that starts and cannot read its users subscribes nothing, so the agent does not go
-- on with the takeover either (E8 F23). One connection between them: the third device's "ask?" for the second device is ignored
-- by the main device (it is the earlier device).
testDeviceAgedGateWait :: HasCallStack => TestParams -> IO ()
testDeviceAgedGateWait = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d3 <- dev 3
  d2 <- dev 2
  labelled 1 (activeDevices d2) [Only 1]
  stopDev 2
  setDeviceAging (chatController d1) (Just 15)
  (`finally` setDeviceAging (chatController d1) Nothing) $ do
    pairDeviceNoWait d1 2 d3
    labelled 2 (joinGate d3) [Only 2]
    -- the "ask" to the second device aged: the third device takes part without it, and waits for it
    labelledFor 60 3 (joinGate d3) [Only 0]
    labelledFor 30 4 (pendingChanges d1) [Only 0]
    labelled 5 (listWaitOf d3) [Only 2]
    labelled 6 (activeDevices d3) [Only 1]
    -- the third device gets the conversation with cath once and gives it back to the first device: its agent has the
    -- connection then. A device takes by force only a connection that its agent has (takeConnectionForced, E8 F9),
    -- and a device has a connection only from a grant, not from the copy of the profile.
    d3 `send` "@cath from the waiting device"
    labelledFor 60 101 (rcvd cath "from the waiting device") [Only 1]
    labelledFor 30 102 (held d3) [Only 1]
    d1 `send` "@cath back on the first device"
    labelledFor 60 103 (rcvd cath "back on the first device") [Only 1]
    labelledFor 30 104 (held d3) [Only 0]
    d3 `send` "/device main 0 lost=on"
    lineWith d3 "or it is not connected yet to devices that the main device has"
    labelled 7 (mainIsHere d3) [Only 0]
    -- a forced takeover on the third device
    [Only cathConn] <- withCCTransaction d3 (`DB.query_` "SELECT c.agent_conn_id FROM connections c JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath'") :: IO [Only AgentConnId]
    labelled 8 (held d3) [Only 0]
    [Only uid3] <- ownDeviceUid d3
    [Only id3] <- deviceIdOf d1 uid3
    craftNotice d1 id3 "abandoned" Nothing (DCMAbandoned [cathConn])
    d1 `send` "/device main 0"
    lineWith d1 "this device is the main device of the profile"
    labelledFor 60 9 (query_' d1 "SELECT COUNT(1) FROM device_notices WHERE kind = 'abandoned'") [Only 0]
    -- the takeover does not end while the third device is not connected to the second device, well after the wait
    -- of the agent
    threadDelay 50000000
    labelled 10 (held d3) [Only 0]
    labelled 11 (listWaitOf d3) [Only 2]
    -- the chat of the third device starts again: the takeover goes on in the agent, and still does not end
    stopDev 3
    startDev 3
    d3' <- dev 3
    labelled 12 (listWaitOf d3') [Only 2]
    threadDelay 45000000
    labelled 13 (held d3') [Only 0]
    -- the chat of the third device starts again and cannot read its users (set by the test): it does not subscribe,
    -- so the agent does not go on with the takeover without the hold
    setDeviceUsersFail (chatController d3') True
    stopDev 3
    startDev 3
    d3u <- dev 3
    threadDelay 45000000
    labelled 14 (held d3u) [Only 0]
    setDeviceUsersFail (chatController d3u) False
    stopDev 3
    startDev 3
    d3'' <- dev 3
    labelled 15 (listWaitOf d3'') [Only 2]
    -- the second device is back: it reads the "ask", the devices are connected, and the third device does not wait
    startDev 2
    d2' <- dev 2
    labelledFor 90 16 (activeDevices d3'') [Only 2]
    labelledFor 60 17 (activeDevices d2') [Only 2]
    labelledFor 30 18 (listWaitOf d3'') [Only 0]
    -- the takeover ends now (it notifies the second device too)
    labelledFor 120 19 (held d3'') [Only 1]
    -- one connection between the second and the third device
    threadDelay 10000000
    labelled 20 (activeDevices d3'') [Only 2]
    labelled 21 (activeDevices d2') [Only 2]

-- what the device waits for after it lost a message of its main device (0: nothing, 1: the list, 2: its devices)
listWaitOf :: TestCC -> IO [Only Int]
listWaitOf cc = query_' cc "SELECT COALESCE((SELECT p.list_wait FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'), 0)"

-- the number of the device with the uid, on the device
deviceIdOf :: TestCC -> String -> IO [Only Int]
deviceIdOf cc u = withCCTransaction cc $ \db -> DB.query db "SELECT device_id FROM devices WHERE device_uid = ?" (Only u)

-- the messages from the devices that the client did not acknowledge to the agent
unackedDeviceMsgs :: TestCC -> IO [Only Int]
unackedDeviceMsgs cc = agentQuery_' cc "SELECT COUNT(1) FROM rcv_messages WHERE user_ack = 0 AND conn_id IN (SELECT conn_id FROM device_conns)"

-- A notice of the device for a device of the device (by its number there), put into its notices on purpose (see
-- craftMainNotice), with its kind and its reference.
craftNotice :: TestCC -> Int -> String -> Maybe Int -> DeviceChatMsg -> IO ()
craftNotice cc dId kind refId msg = do
  ts <- getCurrentTime
  withCCTransaction cc $ \db -> DB.execute db "INSERT INTO device_notices (user_id, device_id, kind, ref_id, body, created_at) SELECT user_id, ?, ?, ?, ?, ? FROM users WHERE local_display_name = 'alice'" (dId, kind, refId, DB.Binary (encodeDeviceMsg msg), ts)

-- | E9m, F5, condition 1: all messages of a device that change the devices of the profile or its main device go
-- without a number, so a device gets them in the order they were sent. The second device is offline with a full
-- window (4 messages, set in the test and taken back at its end). The first device says that it is the main device,
-- and then adds the third device: its "ask" follows. The second device has another device as the main device (-1,
-- set in its database on purpose before it stops: no command makes this state, and with it the order shows): it
-- drops an "ask" that comes before it learnt that the first device is the main device. When it is back it makes the
-- invitation, and the third device is connected to it.
-- (With the main device in a numbered message, the message waited behind the window and the "ask" came first.)
testDeviceMainThenAsk :: HasCallStack => TestParams -> IO ()
testDeviceMainThenAsk = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      mainView d = withCCTransaction d (`DB.query_` "SELECT p.main_device_id FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'") :: IO [Only (Maybe Int)]
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> do
    labelled 1 (activeDevices d2) [Only 1]
    setMainDeviceView d2 (Just (-1))
  windowDevs <- mapM dev [1, 2, 3]
  -- the "ask" does not age in this test: the second device answers it
  setDeviceAging (chatController d1) (Just 300)
  (`finally` setDeviceAging (chatController d1) Nothing) $ withDeviceWindow windowDevs 4 $ do
    stopDev 2
    forM_ [1 :: Int .. 8] $ \i -> do
      d1 `send` ("@cath filling " <> show i)
      labelled 2 (rcvd cath ("filling " <> show i)) [Only 1]
    labelledFor 30 3 ((> [Only 0]) <$> outboxWaiting d1) True
    d1 `send` "/device main 0"
    threadDelay 1000000
    pairDeviceNoWait d1 2 d3
    labelled 4 (activeDevices d3) [Only 1]
    startDev 2
    d2 <- dev 2
    -- it learnt the main device first, and then answered its "ask"
    labelledFor 90 5 (mainView d2) [Only (Just 1)]
    forM_ [d2, d3] $ \d -> labelledFor 90 6 (activeDevices d) [Only 2]
    labelledFor 60 7 (pendingChanges d1) [Only 0]

-- | E9m, F5, condition 3, on the tables of a device that was added (the functions of the store that the messages
-- use; the messages cannot be brought into this order from outside, the list is the first of them that is sent).
-- A removal is kept: a list that comes later and has the uid as active does not make the device wait for it, and
-- does not take it out of the removed uids. And an "aged" that comes before the list is kept: the device does not
-- wait for that uid when the list comes.
testDeviceJoinListOrder :: HasCallStack => TestParams -> IO ()
testDeviceJoinListOrder = testChat2 aliceProfile bobProfile $ \alice _ -> do
  r <- withCCTransaction alice $ \db -> do
    user : _ <- getUsers db
    startJoinGate db user
    addRemovedUid db user "uid-removed"
    ageJoinUid db user "uid-aged"
    notReady <- joinGateReady db user
    setJoinUids db user ["uid-removed", "uid-aged"]
    ready <- joinGateReady db user
    stillRemoved <- isRemovedUid db user "uid-removed"
    -- a uid that is neither removed nor aged is waited for
    void $ endJoinGate db user
    startJoinGate db user
    setJoinUids db user ["uid-other"]
    waits <- not <$> joinGateReady db user
    void $ endJoinGate db user
    pure (notReady, ready, stillRemoved, waits)
  r `shouldBe` (False, True, True, True)

-- the records of the other devices, with the invitations that were not used
deviceRecords :: TestCC -> IO [Only Int]
deviceRecords cc = query_' cc "SELECT COUNT(1) FROM devices"

-- | E9m, F6 (3 (i)): the main device says that it removed a device before the device used the invitation that
-- another device made for it. That device deletes the invitation (the removed device cannot connect to it later,
-- and its agent does not wait for the invitation with a forced takeover).
-- The second device is offline while the third is added, so the "ask" ages (5 s here) and the add is complete; the
-- third device is stopped before the second reads the "ask" and makes the invitation, and is then removed as lost.
testDeviceRemovedBeforeJoin :: HasCallStack => TestParams -> IO ()
testDeviceRemovedBeforeJoin = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  d3 <- dev 3
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  setDeviceAging (chatController d1) (Just 5)
  (`finally` setDeviceAging (chatController d1) Nothing) $ do
    stopDev 2
    pairDeviceNoWait d1 2 d3
    labelledFor 60 2 (joinGate d3) [Only 0]
    labelledFor 30 3 (pendingChanges d1) [Only 0]
    uid3 <- ownDeviceUid d3
    stopDev 3
    startDev 2
    d2 <- dev 2
    -- the second device read the "ask" and made the invitation
    labelledFor 60 4 (deviceRecords d2) [Only 2]
    d1 `send` "/device forget 2"
    -- the notice aged: the second device is told, and deletes the invitation
    labelledFor 60 5 (removedDeviceUids d2) uid3
    labelledFor 30 6 (deviceRecords d2) [Only 1]
    labelledFor 30 7 (pendingChanges d1) [Only 0]
    -- the removed device is back: it has the invitation and cannot use it
    startDev 3
    threadDelay 8000000
    labelled 8 (deviceRecords d2) [Only 1]
    labelled 9 (activeDevices d2) [Only 1]

-- | E9m, F6 (3 (ii)): the main device sends its "ask" for a new device twice (after it lost the event of the agent
-- for the first, see retryNotices: here the test takes the message of the agent from the notice in its database on
-- purpose, and the wait for the aging gives the notice again). The second device makes one invitation, and the new
-- device is connected to it once.
testDeviceAskTwice :: HasCallStack => TestParams -> IO ()
testDeviceAskTwice = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} _ -> do
  d1 <- dev 1
  dev 2 >>= \d2 -> labelled 1 (activeDevices d2) [Only 1]
  -- the "ask" does not age in this test
  setDeviceAging (chatController d1) (Just 300)
  (`finally` setDeviceAging (chatController d1) Nothing) $ do
    stopDev 2
    dev 3 >>= \d3 -> do
      pairDeviceNoWait d1 2 d3
      labelled 2 (joinGate d3) [Only 2]
    stopDev 3
    startDev 2
    d2 <- dev 2
    labelledFor 60 3 (deviceRecords d2) [Only 2]
    labelledFor 30 4 (askNotices d1 True) [Only 1]
    withCCTransaction d1 $ \db -> DB.execute db "UPDATE device_notices SET agent_msg_id = NULL, sent = 0 WHERE kind = ?" (Only ("ask" :: T.Text))
    -- it was given again, and the router accepted it (the change above took that away)
    labelledFor 90 6 (askNotices d1 True) [Only 1]
    threadDelay 5000000
    labelled 7 (deviceRecords d2) [Only 2]
    startDev 3
    d3 <- dev 3
    forM_ [d2, d3] $ \d -> labelledFor 90 8 (activeDevices d) [Only 2]
    labelledFor 60 9 (pendingChanges d1) [Only 0]
    labelled 10 (deviceRecords d2) [Only 2]
  where
    askNotices :: TestCC -> Bool -> IO [Only Int]
    askNotices cc accepted = query_' cc $ if accepted then "SELECT COUNT(1) FROM device_notices WHERE kind = 'ask' AND sent = 1" else "SELECT COUNT(1) FROM device_notices WHERE kind = 'ask' AND sent = 0"

-- | E9m (E8, F7, gap B): the second device cannot make the invitation for the new device at first (4 times, set in
-- the test and taken back at its end: about 20 seconds). It does not acknowledge the "ask" of the main device to
-- its agent until it made it (the agent ends no forced takeover in that time): a message of a device stays
-- unacknowledged in the store of its agent. Then it makes the invitation and acknowledges the message, and the new
-- device is connected to it.
testDeviceAskFails :: HasCallStack => TestParams -> IO ()
testDeviceAskFails = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  labelled 1 (activeDevices d2) [Only 1]
  -- the "ask" does not age in this test
  setDeviceAging (chatController d1) (Just 300)
  setDeviceAskFails (chatController d2) (Just 4)
  (`finally` (setDeviceAging (chatController d1) Nothing >> setDeviceAskFails (chatController d2) Nothing)) $ do
    pairDeviceNoWait d1 2 d3
    labelled 2 (activeDevices d3) [Only 1]
    d1 `send` "@cath while the ask waits"
    labelled 3 (rcvd cath "while the ask waits") [Only 1]
    -- the later messages of the main device come
    labelled 4 (sent d2 "while the ask waits") [Only 1]
    threadDelay 3000000
    -- the "ask" failed and is not acknowledged: there is no invitation
    labelled 5 (deviceRecords d2) [Only 1]
    labelled 51 (unackedCopyMsgs d2) [Only 1]
    -- the invitation is made and the "ask" is acknowledged: the new device is connected to the second device
    labelledFor 60 6 (deviceRecords d2) [Only 2]
    labelledFor 30 7 (unackedCopyMsgs d2) [Only 0]
    forM_ [d2, d3] $ \d -> labelledFor 90 8 (activeDevices d) [Only 2]
    labelledFor 60 9 (pendingChanges d1) [Only 0]
  where
    -- the messages of the devices that the client did not acknowledge to its agent
    unackedCopyMsgs :: TestCC -> IO [Only Int]
    unackedCopyMsgs cc = withCCAgentTransaction cc (`DB.query_` "SELECT COUNT(1) FROM rcv_messages WHERE user_ack = 0 AND conn_id IN (SELECT conn_id FROM device_conns)")

-- | E9m, task 237 (E8, F7): the third device has the conversation, from the second device. It deletes the profile
-- and gives the conversation to the first device, the main device, which is offline: it cannot say that it has it.
-- The third device says which device got the conversation before it says that it left (DeviceGave).
-- Without the fallback (the wait is 600 s here): the second device does not take the conversation by force, and the
-- first device has it when it is back. (Without the message of the third device the second device took it by force
-- when it read "left".)
-- With the fallback (the wait is 5 s here): the first device does not say that it has the conversation in time, and
-- the second device takes it by force and has it.
-- The wait is set in the test and taken back at its end.
testDeviceLeftGave :: HasCallStack => Bool -> TestParams -> IO ()
testDeviceLeftGave fallback = withDevicesC (const testCfg {deviceGaveWait = if fallback then 5 else 600}) 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d2 <- dev 2
  d3 <- dev 3
  dev 1 >>= \d1 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
  d2 `send` "@cath from the second"
  labelled 2 (rcvd cath "from the second") [Only 1]
  d3 `send` "@cath from the third"
  labelled 3 (rcvd cath "from the third") [Only 1]
  labelled 4 (held d3) [Only 1]
  do
    stopDev 1
    d3 `send` "/user dev3"
    threadDelay 500000
    d3 `send` "/_delete user 2 del_smp=on"
    labelledFor 60 5 (activeDevices d2) [Only 1]
    if fallback
      then do
        labelledFor 30 6 (forcings d2) [Only 1]
        labelledFor 120 7 (held d2) [Only 1]
        d2 `send` "@cath after the takeover"
        labelledFor 60 8 (rcvd cath "after the takeover") [Only 1]
      else do
        threadDelay 8000000
        labelled 6 (forcings d2) [Only 0]
        startDev 1
        d1 <- dev 1
        labelledFor 60 7 (held d1) [Only 1]
        d1 `send` "@cath after the first is back"
        labelledFor 60 8 (rcvd cath "after the first is back") [Only 1]
        labelled 9 (forcings d2) [Only 0]
  where
    -- the forced takeovers that the agent of the device started
    forcings :: TestCC -> IO [Only Int]
    forcings cc = withCCAgentTransaction cc (`DB.query_` "SELECT COUNT(1) FROM lease_log WHERE log_event = 'forcing'")

-- the forced takeovers that the agent of the device started
forcedTakeovers :: TestCC -> IO [Only Int]
forcedTakeovers cc = withCCAgentTransaction cc (`DB.query_` "SELECT COUNT(1) FROM lease_log WHERE log_event = 'forcing'")

-- the connections that a device that left gave to another device, which did not say yet that it has them
gaveWaiting :: TestCC -> IO [Only Int]
gaveWaiting cc = query_' cc "SELECT COUNT(1) FROM device_gave_waiting"

-- | E9m (E8, F8, point 1): a device that leaves says what it gave, also a conversation that it got from a device
-- while it was leaving. The third device asks for the conversation while the second device, which has it, is
-- offline; it deletes the profile and waits before it gives (20 s, set in the test and taken back at its end, as
-- the wait of the second device, 600 s). In that time the second device is back, reads the request and gives the
-- conversation to the third device. The third device gives it on to the first device, the main device, which is
-- offline, and names the conversation in what it says before it left: the second device waits for the first device
-- and does not take the conversation by force.
-- (With the conversations that the device had before it began to give, it named nothing, and the second device
-- took by force what it had given.)
-- Until E9m, A5a the third device got the conversation as the main device, which it made itself while the second
-- device was offline. A device does not make itself the main device any more, and a main device leaves only when
-- every device answered its hand-over: the first device is offline here. The conversation comes to the device
-- that leaves by its request now; what is checked is the same.
testDeviceLeftGaveLate :: HasCallStack => TestParams -> IO ()
testDeviceLeftGaveLate = withDevicesC (const testCfg {deviceGaveWait = 600, deviceLeavePause = 20}) 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d3 <- dev 3
  dev 2 >>= \d2 -> do
    dev 1 >>= \d1 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    d2 `send` "@cath from the second"
    labelled 2 (rcvd cath "from the second") [Only 1]
    labelled 3 (held d2) [Only 1]
  do
    stopDev 2
    d3 `send` "/device take @cath"
    threadDelay 1000000
    stopDev 1
    d3 `send` "/user dev3"
    threadDelay 500000
    d3 `send` "/_delete user 2 del_smp=on"
    startDev 2
    d2 <- dev 2
    -- it gave the conversation to the third device, which waits before it gives
    labelledFor 15 4 (held d2) [Only 0]
    labelledFor 90 5 (activeDevices d2) [Only 1]
    labelled 6 (gaveWaiting d2) [Only 1]
    threadDelay 8000000
    labelled 7 (forcedTakeovers d2) [Only 0]

-- | E9m (E8, F8, point 2): as testDeviceLeftGave with the fallback, and the chat of the second device is stopped and
-- started while it waits for the first device (20 s here, set in the test and taken back at its end). The wait
-- starts again, and the second device takes the conversation by force.
-- (With the list in memory only, nothing took the conversation after the chat started.)
testDeviceLeftGaveRestart :: HasCallStack => TestParams -> IO ()
testDeviceLeftGaveRestart = withDevicesC (const testCfg {deviceGaveWait = 20}) 3 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d3 <- dev 3
  dev 2 >>= \d2 -> do
    dev 1 >>= \d1 -> forM_ [d1, d2, d3] $ \d -> labelled 1 (activeDevices d) [Only 2]
    d2 `send` "@cath from the second"
    labelled 2 (rcvd cath "from the second") [Only 1]
  d3 `send` "@cath from the third"
  labelled 3 (rcvd cath "from the third") [Only 1]
  labelled 4 (held d3) [Only 1]
  do
    stopDev 1
    d3 `send` "/user dev3"
    threadDelay 500000
    d3 `send` "/_delete user 2 del_smp=on"
    dev 2 >>= \d2 -> do
      labelledFor 60 5 (activeDevices d2) [Only 1]
      labelled 6 (gaveWaiting d2) [Only 1]
    stopDev 2
    startDev 2
    d2 <- dev 2
    labelled 7 (gaveWaiting d2) [Only 1]
    labelledFor 60 8 (forcedTakeovers d2) [Only 1]
    labelled 9 (gaveWaiting d2) [Only 0]
    labelledFor 120 10 (held d2) [Only 1]

-- | E9m (E8, F8, point 3): the main device removes the new device while the second device still tries to make the
-- invitation for it (it fails there, set in the test and taken back at its end). The second device keeps that the
-- device was removed, by the number of its "ask"; when the invitation can be made, the "ask" is dropped and
-- acknowledged, and no invitation is made.
-- (Without it the invitation was made for a device that was removed, and stayed.)
testDeviceRemovedWhileAsk :: HasCallStack => TestParams -> IO ()
testDeviceRemovedWhileAsk = withDevicesK 2 3 id [cathProfile] withCath $ \Devs {dev} _ -> do
  d1 <- dev 1
  d2 <- dev 2
  d3 <- dev 3
  labelled 1 (activeDevices d2) [Only 1]
  setDeviceAging (chatController d1) (Just 5)
  setDeviceAskFails (chatController d2) (Just 1000)
  (`finally` (setDeviceAging (chatController d1) Nothing >> setDeviceAskFails (chatController d2) Nothing)) $ do
    pairDeviceNoWait d1 2 d3
    -- the "ask" to the second device aged: the add is complete
    labelledFor 60 2 (joinGate d3) [Only 0]
    labelledFor 30 3 (pendingChanges d1) [Only 0]
    uid3 <- ownDeviceUid d3
    labelled 4 (unackedMsgs d2) [Only 1]
    d1 `send` "/device remove 2"
    labelledFor 90 5 (removedDeviceUids d2) uid3
    labelled 6 (query_' d2 "SELECT COUNT(1) FROM device_intro_removed") [Only 1]
    -- the invitation can be made now: the "ask" is dropped
    setDeviceAskFails (chatController d2) Nothing
    labelledFor 30 7 (unackedMsgs d2) [Only 0]
    threadDelay 6000000
    labelled 8 (deviceRecords d2) [Only 1]
  where
    -- the messages of the devices that the client did not acknowledge to its agent
    unackedMsgs :: TestCC -> IO [Only Int]
    unackedMsgs cc = withCCAgentTransaction cc (`DB.query_` "SELECT COUNT(1) FROM rcv_messages WHERE user_ack = 0 AND conn_id IN (SELECT conn_id FROM device_conns)")

activeDevices :: TestCC -> IO [Only Int]
activeDevices cc = query_' cc "SELECT COUNT(1) FROM devices d JOIN users u ON u.user_id = d.user_id WHERE u.local_display_name = 'alice' AND d.device_status = 'active'"

rcvd, sent :: TestCC -> String -> IO [Only Int]
rcvd cc text = withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ? AND item_sent = 0" (Only text)
sent cc text = withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ? AND item_sent = 1" (Only text)

-- 1 when this device has the conversation with cath
held :: TestCC -> IO [Only Int]
held cc = query_' cc "SELECT COALESCE((SELECT l.held FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath'), 1)"

query_' :: TestCC -> Query -> IO [Only Int]
query_' cc q = withCCTransaction cc (`DB.query_` q)

drainQuiet :: TestCC -> IO ()
drainQuiet cc = timeout 5000000 (getTermLine cc) >>= mapM_ (\_ -> drainQuiet cc)

drain :: TestCC -> IO ()
drain cc = timeout 2000000 (getTermLine cc) >>= mapM_ (\_ -> drain cc)

lineWith :: HasCallStack => TestCC -> String -> IO ()
lineWith cc s = getTermLine cc >>= \l -> unless (s `isInfixOf` l) $ lineWith cc s

lineWithGet :: HasCallStack => TestCC -> String -> IO String
lineWithGet cc s = getTermLine cc >>= \l -> if s `isInfixOf` l then pure l else lineWithGet cc s

linkOf :: HasCallStack => TestCC -> IO String
linkOf d = go []
  where
    -- the link after the line of the invitation: a link in an earlier line is not it (E9h7, c41e: the main device
    -- printed "upload complete. download with:" and the link of a file before, and the device that joined used it)
    go acc = skippedLine acc d >>= \l -> if "open this invitation link on your other device:" `isInfixOf` l then link (l : acc) else go (l : acc)
    link acc = skippedLine acc d >>= \l -> if "simplex:" `isInfixOf` l || "https://" `isInfixOf` l then pure l else link (l : acc)

codeOf :: HasCallStack => TestCC -> IO String
codeOf d = go []
  where
    go acc = do
      line <- skippedLine acc d
      if "compare this code with the code on the other device:" `isInfixOf` line then getTermLine d else go (line : acc)

-- the next line of the terminal; when there is none, the error says which lines were skipped before (E9h7, c41d: a
-- device that joined printed two lines and no code, and the lines were lost)
skippedLine :: HasCallStack => [String] -> TestCC -> IO String
skippedLine acc d = handle (\(ErrorCall e) -> error $ e <> ", after the lines " <> show (map (take 300) $ reverse acc)) (getTermLine d)
#endif
