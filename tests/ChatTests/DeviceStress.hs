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
import Control.Exception (bracket, finally, onException)
import Data.Time.Clock (getCurrentTime)
import Control.Monad
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as LB
import Data.IORef
import Data.Maybe (catMaybes, isNothing)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.Directory (createDirectoryIfMissing, listDirectory, removeFile)
import System.FilePath ((</>))
import Data.List (transpose, isInfixOf, isPrefixOf)
import qualified Data.Text as T
import Database.SQLite.Simple (Only (..), Query)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Control.Concurrent.STM (atomically, writeTVar)
import Simplex.Chat.Controller (ChatConfig)
import Simplex.Chat.Devices (deviceTakeWait, deviceWindow, setDeviceBundleLimit, setDeviceBundleUploadWait, setDeviceBundleWait)
import Control.Exception (bracket_)
import Simplex.Chat.Devices (decodeDeviceMsg, encodeDeviceMsg, setDeviceHistoryOff, setDeviceHistorySync, setDeviceHistorySyncPage, setDeviceHistoryWait)
import Simplex.Chat.Devices.Types (DeviceChatMsg (..), DeviceHistoryEnd (..), DeviceHistoryReq (..))
import Simplex.Chat.Options (ChatOpts (..))
import Simplex.Chat.Types (Profile)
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
  describe "calls" $ do
    longIt 600 "should make a call from a device that does not have the conversation: 3 devices" $ testDeviceCalls 3
    longIt 600 "should ring on all devices and answer on any of them: 3 devices" $ testDeviceIncomingCalls 3
  describe "devices added and removed" $ do
    it "should tell a device that was offline of a device that was added" testDeviceAddedWhileOffline
    it "should remove a device while another device, with the conversation, is offline" testDeviceRemovedWhileOtherOffline
    it "should take the conversation of a device that the user forgets" testDeviceForget
    longIt 300 "should keep the conversation when a forgotten device comes back and writes" testDeviceForgetReturns
    longIt 600 "should keep the conversation when a device forgets another while it is removed: 3 devices" testDeviceForgetWhileRemoved
    it "should not give the conversation to a device that was removed while it asked for it" testDeviceRemovedWithRequest
    it "should keep what is over the window for a device that is offline, and give it when it is back" testDeviceAwayPastWindow
    longIt 600 "should give a device that is back what waits for it, several windows, as a bundle from the file server" testDeviceBundleCatchUp
    longIt 600 "should give the messages of a bundle as messages when its file is not on the file server any more" testDeviceBundleFileLost
    longIt 600 "should give the messages of a bundle as messages when the device does not get the file in the time it is waited for" testDeviceBundleHoldEnds
    longIt 600 "should stop the upload of a bundle that does not end when the device is offline again, and keep nothing of it" testDeviceBundleUploadStopped
    longIt 600 "should give the messages as messages after a short time when the bundle cannot be uploaded: no file server" testDeviceBundleNoFileServer
    longIt 600 "should send and sync when the network of the device with the conversation changes, with the other device online and offline" testDeviceNetworkSwitch
  describe "history" $ do
    it "should read its history messages, and a message of a later version as an unknown message" $ \_ -> do
      decodeDeviceMsg "{\"event\":\"historyReq9\",\"params\":{\"histReqId\":\"r\"}}" `shouldBe` Right (DCMUnknown "historyReq9")
      let req = DCMHistoryReq DeviceHistoryReq {histReqId = "r", histConnId = Nothing, histBeforeMsgId = Nothing, histBeforeTs = Nothing, histCount = 20}
          end = DCMHistoryEnd DeviceHistoryEnd {endReqId = "r", endConnId = Nothing, endCount = 0, endOldestMsgId = Nothing, endOldestTs = Nothing, endMore = False}
      forM_ [req, end] $ \m -> decodeDeviceMsg (encodeDeviceMsg m) `shouldBe` Right m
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
  describe "idle" $ do
    longIt 300 "should give a conversation that a device did not use back to the main device, which sends when that device stops" testDeviceIdleGives
    longIt 300 "should keep a conversation on the device while the user sends in it" testDeviceIdleUsed
    longIt 300 "should keep the conversations while the main device is offline, and give them when it is back" testDeviceIdleMainOffline
  describe "groups, files, restarts" $ do
    it "should keep a group message while the device with the group is offline, and send it when it is back" testDeviceGroupWaits
    longIt 1800 "should keep all messages of a group, once and in order: 3 devices, 2 members, about 540 messages" $ testDeviceGroupTraffic 3 18 10
    longIt 3600 "should keep all messages of a group, once and in order: 5 devices, 2 members, about 1350 messages" $ testDeviceGroupTraffic 5 45 10
    longIt 1800 "should send and receive files while the conversation moves: 3 devices, 24 files" $ testDeviceFileTraffic 3 6
    longIt 1800 "should give a device that was offline all that it missed: 600 messages" $ testDeviceOffline 30 10
    longIt 3600 "should lose nothing when a device restarts while the conversation moves: 3 devices, 18 restarts" $ testDeviceRestarts 18
  describe "traffic" $ do
    longIt 600 "should keep all messages, once and in order: 3 devices, about 170 messages" $ testDeviceTraffic 3 15 5
    longIt 3600 "should keep all messages, once and in order: 5 devices, short rounds, about 500 messages" $ testDeviceTraffic 5 60 3
    longIt 3600 "should keep all messages, once and in order: 5 devices, about 2300 messages" $ testDeviceTraffic 5 100 10
    longIt 10800 "should keep all messages, once and in order: 9 devices, about 5200 messages" $ testDeviceTraffic 9 150 15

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
pairDevice :: HasCallStack => TestCC -> Int -> TestCC -> IO ()
pairDevice d1 i d = do
  d1 `send` "/device add"
  link <- linkOf d1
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
  pairDevice d1 2 d3
  labelled 2 (activeDevices d1) [Only 2]
  threadDelay 3000000
  startDev 2
  d2 <- dev 2
  (forM_ [d1, d2, d3] $ \d -> labelledFor 90 3 (activeDevices d) [Only 2]) `onException` do
    forM_ (zip [1 :: Int ..] [d1, d2, d3]) $ \(j, d) -> do
      rows <- withCCTransaction d (`DB.query_` "SELECT device_id, device_status FROM devices") :: IO [(Int, String)]
      ls <- allLines d
      putStrLn $ "DIAG device " <> show j <> ": devices " <> show rows <> ", lines " <> show (drop (length ls - 12) ls)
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
testDeviceGroupWaits = withDevicesX 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      dan = os !! 1
      t = "waits for the group"
  d2 <- dev 2
  labelled 1 (query_' d2 "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name IN ('cath', 'dan')") [Only (2 :: Int)]
  atomically $ writeTVar deviceTakeWait 20
  (`finally` atomically (writeTVar deviceTakeWait 150)) $ do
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
  stopDev 3
  d1 `send` "/device remove 1"
  (labelledFor 90 4 (activeDevices d1) [Only 1] >> labelledFor 30 5 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]) `onException` do
    forM_ (zip [1 :: Int ..] [d1, d2]) $ \(j, d) -> allLines d >>= \ls -> putStrLn ("DIAG device " <> show j <> " lines: " <> show (drop (length ls - 12) ls))
  startDev 3
  d3' <- dev 3
  labelledFor 90 6 (activeDevices d3') [Only 1]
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
  atomically $ writeTVar deviceWindow 8
  awayPastWindow cath n d1 d2 d3 dev stopDev startDev `finally` atomically (writeTVar deviceWindow 48)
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
  atomically $ writeTVar deviceWindow 8
  switches cath rounds d1 d2 dev stopDev startDev `finally` atomically (writeTVar deviceWindow 48)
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
testDeviceSchedule n seed steps = withDevicesX n id [cathProfile] withCath $ \Devs {dev, stopDev, startDev, devs} os -> do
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
  -- a small window, and a short wait for a conversation: a send on a device without it becomes a message that waits
  atomically $ writeTVar deviceWindow 6
  atomically $ writeTVar deviceTakeWait 20
  counters <- newIORef (0 :: Int, [] :: [(Int, String)], [] :: [String])
  -- the window and the wait are variables of the process: the tests after this one get the usual ones
  -- (set here and not with the commands: a client that is stopped right after a command does not do it)
  (`finally` atomically (writeTVar deviceWindow 48 >> writeTVar deviceTakeWait 150)) $ (`onException` diag) $ do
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

-- the numbered messages between the devices, for a test that failed
outboxDiag :: [TestCC] -> IO ()
outboxDiag ds = forM_ (zip [1 :: Int ..] ds) $ \(i, d) -> do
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

-- | The main device chosen on one device is known on all devices; a device removed on one device is removed on all
-- (and loses all its devices), the removed main device is replaced, the messages go on between the devices that stay;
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
  -- the first device removes the second device, the main device
  d1 `send` "/device remove 1"
  let rest = head ds : drop 2 ds
  forM_ rest $ \d -> labelled 6 (activeDevices d) [Only (n - 2)]
  labelled 7 (query_' d2 "SELECT COUNT(1) FROM devices") [Only 0]
  uid1 <- ownUid d1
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
  -- the last device is made the main device; the second device calls again, then the first
  last ds `send` "/device main 0"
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
linkOf d = getTermLine d >>= \l -> if "simplex:" `isInfixOf` l || "https://" `isInfixOf` l then pure l else linkOf d

codeOf :: HasCallStack => TestCC -> IO String
codeOf d = do
  line <- getTermLine d
  if "compare this code with the code on the other device:" `isInfixOf` line then getTermLine d else codeOf d
#endif
