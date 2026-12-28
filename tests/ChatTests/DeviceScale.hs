{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Scale tests of the history between the devices of a profile (simplex-protocol E9h5): many messages, many
-- conversations, large groups, up to six devices, two profiles on one device.
-- The messages of the device that has the profile are made in its database (copies of two real messages of the
-- conversation, see insertScaleItems): sending thousands of messages through the routers would take most of the
-- time of a test, and the test is of the copy between the devices, which goes through the routers as it does for
-- the user. Each copy prints one line "E9h5 measure: ..." with its times and sizes.
-- The sizes are small unless E9H5_SCALE=full (the sizes of the card): see scaleSizes.
-- Not in "device tests" or "device stress tests": the group is run on its own, with its own limits of memory.
module ChatTests.DeviceScale where

import ChatTests.DBUtils
import Test.Hspec hiding (it)
#if !defined(dbPostgres)
import ChatClient (TestCC (..))
import ChatTests.DeviceStress (Devs (..), activeDevices, allLines, codeOf, deviceIdOf, historyChatsDone, historyChatsWaiting, joinPending, labelled, labelledFor, lineWith, linkOf, longIt, ownDeviceUid, pairDevice, pendingChanges, query_', rcvd)
import ChatTests.DeviceStress (withCath, withDevicesK)
import ChatTests.Utils (cathProfile, connectUsers, createGroup3, danProfile, getInvitation, send, withCCTransaction, (##>), (<##))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, concurrently_)
import Control.Concurrent.STM (atomically, readTQueue)
import Control.Exception (SomeException, finally, handle)
import Control.Monad
import Data.Int (Int64)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Time.Clock (UTCTime (..), addUTCTime, diffUTCTime, getCurrentTime)
import Database.SQLite.Simple (Only (..), Query)
import Simplex.Chat.Devices (setDeviceHistoryOff, setDeviceHistorySync, setDeviceHistorySyncPage, setDeviceHistoryWait)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import System.Environment (lookupEnv)
import System.Timeout (timeout)
#endif

chatDeviceScaleTests :: SpecWith TestParams
#if defined(dbPostgres)
chatDeviceScaleTests = pure ()
#else
chatDeviceScaleTests = do
  full <- runIO $ (== Just "full") <$> lookupEnv "E9H5_SCALE"
  let ScaleSizes {szOneMsgs, szDevMsgs, szChats, szChatMsgs, szGroupMsgs, szGroups, szProfileMsgs, szIntMsgs, szLimit} = scaleSizes full
  describe "history" $ do
    longIt szLimit ("should copy the history of one conversation to each device that joins: 2 devices, " <> show szOneMsgs <> " messages") $ testScaleDevices 2 szOneMsgs
    longIt szLimit ("should copy the history of one conversation to each device that joins: 4 devices, " <> show szDevMsgs <> " messages, a device removed during the copy") $ testScaleDevices 4 szDevMsgs
    longIt szLimit ("should copy the history of one conversation to each device that joins: 6 devices, " <> show szDevMsgs <> " messages, a device removed during the copy") $ testScaleDevices 6 szDevMsgs
    longIt szLimit ("should copy the history of many conversations to a device that joins: " <> show szChats <> " conversations of " <> show szChatMsgs <> " messages") $ testScaleChats szChats szChatMsgs
    forM_ szGroups $ \g ->
      longIt szLimit ("should copy the history of a large group to a device that joins, without the messages of members that it does not have: " <> show g <> " members, " <> show szGroupMsgs <> " messages") $ testScaleGroup False g szGroupMsgs
    longIt szLimit ("should copy the histories of two profiles to one device at the same time: " <> show szProfileMsgs <> " messages each") $ testScaleTwoProfiles szProfileMsgs
  describe "interruptions" $ do
    longIt szLimit ("should go on with the copy when the device that joined restarts during it, also when the answer to its request was lost: " <> show szIntMsgs <> " messages") $ testScaleRestarts szIntMsgs
    longIt szLimit ("should go on with the copy when new messages come while the device that joined is offline and its queue is full: " <> show szIntMsgs <> " messages") $ testScaleNewWhileAway szIntMsgs
    longIt szLimit ("should go on with the copy when the main device hands over to the device that joined during it: " <> show szIntMsgs <> " messages") $ testScaleHandover szIntMsgs
  describe "concurrency" $ do
    longIt szLimit ("should copy the history to two devices that join at once: " <> show szIntMsgs <> " messages") $ testScaleTwoJoins szIntMsgs
    longIt szLimit ("should keep each message once when the source stops during a page and another device gives the same pages: " <> show szIntMsgs <> " messages") $ testScaleTwoSources szIntMsgs
    longIt szLimit ("should keep each message once when the pages of a conversation are asked twice: " <> show szIntMsgs <> " messages") $ testScaleAskedTwice szIntMsgs
    forM_ (take 1 szGroups) $ \g ->
      longIt szLimit ("should keep each message of a large group once when its pages are asked twice: " <> show g <> " members, " <> show szGroupMsgs <> " messages") $ testScaleGroup True g szGroupMsgs

-- | The sizes of the scale tests: small ones that run in a few minutes, and the sizes of the card (E9H5_SCALE=full).
data ScaleSizes = ScaleSizes
  { -- | the messages of the conversation with 2 devices
    szOneMsgs :: Int,
    -- | the messages of the conversation with 4 and 6 devices
    szDevMsgs :: Int,
    -- | the conversations of the test of many conversations, and the messages of each
    szChats :: Int,
    szChatMsgs :: Int,
    -- | the messages of a group, and the members of the groups (one test for each)
    szGroupMsgs :: Int,
    szGroups :: [Int],
    -- | the messages of each profile of the test of two profiles
    szProfileMsgs :: Int,
    -- | the messages of the conversation of the tests of interruptions and of concurrency
    szIntMsgs :: Int,
    -- | the time limit of a test, in seconds
    szLimit :: Int
  }

scaleSizes :: Bool -> ScaleSizes
scaleSizes full
  | full = ScaleSizes {szOneMsgs = 10000, szDevMsgs = 2000, szChats = 200, szChatMsgs = 50, szGroupMsgs = 2000, szGroups = [50, 200], szProfileMsgs = 1000, szIntMsgs = 2000, szLimit = 7200}
  | otherwise = ScaleSizes {szOneMsgs = 600, szDevMsgs = 300, szChats = 6, szChatMsgs = 50, szGroupMsgs = 300, szGroups = [12], szProfileMsgs = 200, szIntMsgs = 200, szLimit = 900}

-- the window of numbered messages of a device (deviceWindow of the configuration of the tests)
scaleWindow :: Int
scaleWindow = 48

-- | The device of the profile has a conversation of n messages with cath (one in three from cath, the others sent),
-- with reactions, messages that are not read and files in its older part. The other devices join one after
-- another, and each gets the history in the background (its last 30 messages with the copy of the profile, the
-- others by pages from the devices that it asks). With 4 and 6 devices the device before the last does with the
-- requests for the history what a version before the history does (it does not answer them), and the main
-- device removes it while the last device waits for its answer: the copy ends on the last device without it.
testScaleDevices :: HasCallStack => Int -> Int -> TestParams -> IO ()
testScaleDevices k n = withDevicesK 1 k id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  ds <- mapM dev [1 .. k]
  let d1 = head ds
      r = ds !! (k - 2)
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "b-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "b-%") n
  forM_ (zip [2 .. k] (tail ds)) $ \(i, j) -> do
    let srcs = take (i - 1) ds
        lastJoin = i == k && k >= 4
        name = "devices-" <> show k <> " join-" <> show i
    when lastJoin $ setDeviceHistoryOff (chatController r) True
    (`finally` when lastJoin (setDeviceHistoryOff (chatController r) False)) $ do
      start <- heldJoin srcs j "alice" "b-%" (pairDevice d1 (i - 1) j)
      if lastJoin
        then do
          [Only rUid] <- ownDeviceUid r
          -- the device has the messages from the main device, and waits for the answer of the device that does not answer
          run <- waitCopy 21 (startTime start) ds (scaleCount j "alice" "b-%") n (requestOn j rUid)
          [Only rId] <- deviceIdOf d1 rUid
          d1 `send` ("/device remove " <> show rId)
          labelledFor 60 22 (activeDevices j) [Only (k - 2)]
          -- the request to the removed device ends, the others said that they have no more: the copy ends
          labelledFor 60 23 (historyStateOf j "alice") (1, 0)
          labelledFor 60 24 (query_' r "SELECT COUNT(1) FROM devices") [Only 0]
          copyMeasure name i srcs j "alice" "b-%" start run
        else do
          run <- waitCopy 11 (startTime start) ds (scaleCount j "alice" "b-%") n ((== (1, 0)) <$> historyStateOf j "alice")
          copyMeasure name i srcs j "alice" "b-%" start run
      directChecks d1 j "alice" "b-" n

-- | The device of the profile has c conversations (with cath, connected c times) of m messages each. A device
-- joins, and gets the history of all of them in the background.
testScaleChats :: HasCallStack => Int -> Int -> TestParams -> IO ()
testScaleChats c m = withDevicesK 1 2 id [cathProfile] (scaleChatsSetup c) $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  j <- dev 2
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  cts <- scaleContactIds d1
  labelled 6 (pure $ length cts) c
  base <- scaleBase (c * m + 100)
  insertScaleItems d1 tmpl $ concat [directItems base ("k" <> show x <> "-") ct ((x - 1) * m) m | (x, ct) <- zip [1 :: Int ..] cts]
  labelled 7 (scaleCount d1 "alice" "k%-%") (c * m)
  start <- heldJoin [d1] j "alice" "k%-%" (pairDevice d1 1 j)
  run <- waitCopy 11 (startTime start) [d1, j] (scaleCount j "alice" "k%-%") (c * m) ((== (c, 0)) <$> historyStateOf j "alice")
  copyMeasure ("chats-" <> show c <> " msgs-" <> show m) 2 [d1] j "alice" "k%-%" start run
  forM_ [1 .. c] $ \x -> directChecks d1 j "alice" ("k" <> show x <> "-") m

-- | The device of the profile has a group of g members (cath, dan and members without connections, made in its
-- database) with n messages. A device joins (the background copy waits until the test made some of the members
-- unknown to it: as members that it does not have), and gets the messages of the group in the background: all of
-- them but those of the members that it does not have, in the order of the group, with their senders and their
-- read marks, and without an error.
testScaleGroup :: HasCallStack => Bool -> Int -> Int -> TestParams -> IO ()
testScaleGroup twice g n = withDevicesK 1 2 id [cathProfile, danProfile] (\d1 os -> createGroup3 "team" d1 (head os) (os !! 1)) $ \Devs {dev} os -> do
  let cath = head os
      dan = os !! 1
      unknownNames = ["mem" <> show i | i <- [1 .. max 1 ((g - 2) `div` 5)]]
  d1 <- dev 1
  j <- dev 2
  tmpl <- groupTemplate d1 cath dan
  gms <- addScaleMembers d1 (g - 2)
  labelled 6 (pure $ length gms) g
  base <- scaleBase (n + 100)
  let items = groupItems base gms n
      kept = [siText si | (si, sender_) <- items, maybe True (`notElem` unknownNames) sender_]
      keptSet = S.fromList kept
  insertScaleItems d1 tmpl (map fst items)
  labelled 7 (scaleCount d1 "alice" "g-%") n
  setDeviceHistorySync (chatController j) (Just 0)
  (`finally` setDeviceHistorySync (chatController j) Nothing) $ do
    -- the copy of the join has a row for each member: with 200 members on 2 cores it took more than the 20 seconds
    -- that the test client waits for a line (candidate c30), so the join is given a time by the size, and measured
    t0 <- getCurrentTime
    pairDeviceFor (max 60 g) d1 1 j
    t1 <- getCurrentTime
    putStrLn $ "E9h5 measure: join group-" <> show g <> " members=" <> show g <> " join_s=" <> fixed2 (realToFrac (diffUTCTime t1 t0))
    labelledFor 120 8 (groupMemberCount j) g
    withCCTransaction j $ \db -> forM_ unknownNames $ \nm -> DB.execute db "UPDATE group_members SET member_id = randomblob(12) WHERE local_display_name = ?" (Only nm)
    _ <- allLines j
    setDeviceHistorySync (chatController j) Nothing
    [Only aliceId] <- query_' j "SELECT user_id FROM users WHERE local_display_name = 'alice'"
    start <- copyStart [d1] j "alice" "g-%"
    when twice $ setDeviceHistorySyncPage (chatController j) (Just 50)
    (`finally` setDeviceHistorySyncPage (chatController j) Nothing) $ do
      j `send` ("/_device history sync " <> show aliceId)
      -- the pages that the background copy asked for are asked again by the user (the command), before they come
      when twice $ do
        asked <- askAgain 3 ((== [Only 1]) <$> historyChatsWaiting j) (groupDone j) (replicateM_ 2 $ j `send` "/device history #team 50")
        labelled 38 (pure $ asked > 0) True
      run <- waitCopy 30 (startTime start) [d1, j] (scaleCount j "alice" "g-%") (length kept) (groupDone j)
      copyMeasure ((if twice then "group-twice-" else "group-") <> show g <> " msgs-" <> show n) 2 [d1] j "alice" "g-%" start run
    labelled 31 (scaleCount j "alice" "g-%") (length kept)
    jRows <- scaleGroupRows j
    srcRows <- filter (\(t, _, _) -> S.member t keptSet) <$> scaleGroupRows d1
    labelled 32 (pure $ length [t | (t, _, sender) <- jRows, sender `elem` unknownNames]) 0
    sameList 33 (map (\(t, _, _) -> t) jRows) kept
    -- the read marks of the messages of the members (a sent message has the state that its receipts give)
    sameList 34 [(t, st) | (t, st, sender) <- jRows, sender /= ""] [(t, st) | (t, st, sender) <- srcRows, sender /= ""]
    sameList 35 (map (\(t, _, sender) -> (t, sender)) jRows) (map (\(t, _, sender) -> (t, sender)) srcRows)
    labelledFor 60 36 (historyChatsDone j "group") [Only 1]
    errs <- filter ("error" `isInfixOf`) <$> allLines j
    labelled 37 (pure errs) []

-- | Two profiles (alice, and dan on another device) have a conversation of n messages each with cath. A device
-- joins both profiles, the second one while the history of the first one is copied to it: it gets both
-- histories, each in its profile, and nothing of one profile is in the other.
testScaleTwoProfiles :: HasCallStack => Int -> TestParams -> IO ()
testScaleTwoProfiles n = withDevicesK 1 2 id [danProfile, cathProfile] (\d1 os -> connectUsers d1 (os !! 1) >> connectUsers (head os) (os !! 1)) $ \Devs {dev} os -> do
  let dan = head os
      cath = os !! 1
  d1 <- dev 1
  j <- dev 2
  tmplA <- scaleTemplate d1 cath "cath" "alice" "a"
  tmplD <- scaleTemplate dan cath "cath" "dan" "d"
  ctA <- contactIdOf d1 "cath"
  ctD <- contactIdOf dan "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmplA (directItems base "a-" ctA 0 n)
  insertScaleItems dan tmplD (directItems base "d-" ctD 0 n)
  labelled 6 (scaleCount d1 "alice" "a-%") n
  labelled 7 (scaleCount dan "dan" "d-%") n
  startA <- heldJoin [d1] j "alice" "a-%" (pairDevice d1 1 j)
  -- the copy of dan starts when its join ends, during the join: its measure is from the start of the join
  startD <- copyStart [dan] j "dan" "d-%"
  pairSecondProfile dan j
  runA <- waitCopy 11 (startTime startA) [d1, dan, j] (scaleCount j "alice" "a-%") n ((== (1, 0)) <$> historyStateOf j "alice")
  runD <- waitCopy 11 (startTime startD) [d1, dan, j] (scaleCount j "dan" "d-%") n ((== (1, 0)) <$> historyStateOf j "dan")
  copyMeasure "profiles-2 alice" 2 [d1] j "alice" "a-%" startA runA
  copyMeasure "profiles-2 dan-with-join" 2 [dan] j "dan" "d-%" startD runD
  directChecks d1 j "alice" "a-" n
  directChecks dan j "dan" "d-" n
  -- nothing of one profile is in the other
  labelled 41 (scaleCount j "dan" "a-%") 0
  labelled 41 (scaleCount j "alice" "d-%") 0
  labelled 42 (scaleCount d1 "alice" "d-%") 0
  labelled 42 (scaleCount dan "dan" "a-%") 0

-- Interruptions of the copy (checks 50-66, 90-94).

-- | The device that joined restarts twice while the pages come, and then once while its request waits for an answer
-- that was lost: the main device got the request and gave no answer (as a version before the history does), so no
-- end of a page comes after the restart to make the device ask again. The copy goes on only because the background
-- copy starts when the chat starts, ends the request in its time (3 seconds here) and asks again; the device has
-- every message once, in its order, with its state.
testScaleRestarts :: HasCallStack => Int -> TestParams -> IO ()
testScaleRestarts n = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  j0 <- dev 2
  -- the settings are of the client (its database): they stay when it restarts
  let jc = chatController j0
      restart = stopDev 2 >> threadDelay 500000 >> startDev 2
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "r-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "r-%") n
  setDeviceHistorySyncPage jc (Just 10)
  (`finally` (setDeviceHistorySyncPage jc Nothing >> setDeviceHistoryWait jc Nothing >> setDeviceHistoryOff (chatController d1) False)) $ do
    start <- heldJoin [d1] j0 "alice" "r-%" (pairDevice d1 1 j0)
    -- the uid of a device is there once the profile has another device (NULL before the first join)
    [Only d1Uid] <- ownDeviceUid d1
    labelledFor 120 50 ((>= startCount start + 20) <$> scaleCount j0 "alice" "r-%") True
    restart
    j1 <- dev 2
    labelledFor 120 51 ((>= startCount start + 50) <$> scaleCount j1 "alice" "r-%") True
    stopDev 2
    -- the main device answers no request from now: the one that the device makes when it starts, or made before
    setDeviceHistoryOff (chatController d1) True
    startDev 2
    j2 <- dev 2
    -- the request waits for the main device, which got it, and nothing is on its way between the devices
    labelledFor 120 52 (lostRequest d1 j2 d1Uid) True
    lost <- reqIdOf j2
    threadDelay 1000000
    labelled 53 (reqIdOf j2) lost
    labelled 53 ((< n) <$> scaleCount j2 "alice" "r-%") True
    stopDev 2
    setDeviceHistoryWait jc (Just 3)
    setDeviceHistoryOff (chatController d1) False
    startDev 2
    j <- dev 2
    run <- waitCopy 55 (startTime start) [d1, j] (scaleCount j "alice" "r-%") n ((== (1, 0)) <$> historyStateOf j "alice")
    copyMeasure "restarts-3" 2 [d1] j "alice" "r-%" start run
    directChecks d1 j "alice" "r-" n
    errorsOn 56 j

-- | The device that joined is offline during the copy while new messages come in the conversation (the user sends
-- some on the main device, the contact sends more): more wait for it than the router keeps in its queue, and the
-- router refuses the next ones (QUOTA) until the device is back. Then the device has the history and the new
-- messages, each once, the new ones after the history in the order in which they came.
testScaleNewWhileAway :: HasCallStack => Int -> TestParams -> IO ()
testScaleNewWhileAway n = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
      newSent = ["n-" <> show i | i <- [1 .. 10 :: Int]]
      newRcvd = ["n-" <> show i | i <- [11 .. 40 :: Int]]
  d1 <- dev 1
  j0 <- dev 2
  let jc = chatController j0
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "q-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "q-%") n
  setDeviceHistorySyncPage jc (Just 20)
  (`finally` setDeviceHistorySyncPage jc Nothing) $ do
    start <- heldJoin [d1] j0 "alice" "q-%" (pairDevice d1 1 j0)
    labelledFor 120 60 ((>= startCount start + 40) <$> scaleCount j0 "alice" "q-%") True
    stopDev 2
    forM_ newSent $ \t -> d1 `send` ("@cath " <> t)
    labelledFor 60 61 (rcvd cath (last newSent)) [Only 1]
    forM_ newRcvd $ \t -> cath `send` ("@alice " <> t)
    labelledFor 60 61 (rcvd d1 (last newRcvd)) [Only 1]
    -- more than the 16 messages of the queue of the router of the device in the tests
    labelledFor 60 62 ((> 16) <$> queueDepth d1) True
    startDev 2
    j <- dev 2
    run <- waitCopy 63 (startTime start) [d1, j] (scaleCount j "alice" "q-%") n ((== (1, 0)) <$> historyStateOf j "alice")
    copyMeasure "new-while-away" 2 [d1] j "alice" "q-%" start run
    labelledFor 120 64 (scaleCount j "alice" "n-%") (length newSent + length newRcvd)
    texts <- filter (\t -> "q-" `isPrefixOf` t || "n-" `isPrefixOf` t) <$> scaleTexts j "alice" ""
    sameList 65 texts (["q-" <> show i | i <- [1 .. n]] <> newSent <> newRcvd)
    directChecks d1 j "alice" "q-" n
    errorsOn 66 j

-- | The main device makes the device that joined the main device while the device gets the pages from it: the copy
-- goes on from the device that is not the main device any more.
testScaleHandover :: HasCallStack => Int -> TestParams -> IO ()
testScaleHandover n = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  j <- dev 2
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "h-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "h-%") n
  setDeviceHistorySyncPage (chatController j) (Just 20)
  (`finally` setDeviceHistorySyncPage (chatController j) Nothing) $ do
    start <- heldJoin [d1] j "alice" "h-%" (pairDevice d1 1 j)
    labelledFor 120 90 ((>= startCount start + 40) <$> scaleCount j "alice" "h-%") True
    [Only jUid] <- ownDeviceUid j
    [Only jId] <- deviceIdOf d1 jUid
    d1 `send` ("/device main " <> show jId)
    labelledFor 60 91 (mainUidOf d1) [Only (Just jUid)]
    labelledFor 60 92 (mainUidOf j) [Only (Just jUid)]
    run <- waitCopy 93 (startTime start) [d1, j] (scaleCount j "alice" "h-%") n ((== (1, 0)) <$> historyStateOf j "alice")
    copyMeasure "handover" 2 [d1] j "alice" "h-%" start run
    directChecks d1 j "alice" "h-" n
    errorsOn 94 j

-- Concurrency (checks 70-85, and 38 in testScaleGroup).

-- | Two devices join, and get the history at the same time from the main device (and each can ask the other).
testScaleTwoJoins :: HasCallStack => Int -> TestParams -> IO ()
testScaleTwoJoins n = withDevicesK 1 3 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
      done j = (== (1, 0)) <$> historyStateOf j "alice"
  d1 <- dev 1
  j2 <- dev 2
  j3 <- dev 3
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "c-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "c-%") n
  -- as heldJoin, for two devices: both copies start at once
  forM_ [j2, j3] $ \j -> setDeviceHistorySync (chatController j) (Just 0)
  (pairDevice d1 1 j2 >> pairDevice d1 2 j3) `finally` forM_ [j2, j3] (\j -> setDeviceHistorySync (chatController j) Nothing)
  s2 <- copyStart [d1, j3] j2 "alice" "c-%"
  s3 <- copyStart [d1, j2] j3 "alice" "c-%"
  uId2 <- userIdOf j2 "alice"
  uId3 <- userIdOf j3 "alice"
  j2 `send` ("/_device history sync " <> show uId2)
  j3 `send` ("/_device history sync " <> show uId3)
  (run2, run3) <-
    concurrently
      (waitCopy 70 (startTime s2) [d1, j2, j3] (scaleCount j2 "alice" "c-%") n (done j2))
      (waitCopy 71 (startTime s3) [d1, j2, j3] (scaleCount j3 "alice" "c-%") n (done j3))
  copyMeasure "two-joins first" 3 [d1, j3] j2 "alice" "c-%" s2 run2
  copyMeasure "two-joins second" 3 [d1, j2] j3 "alice" "c-%" s3 run3
  directChecks d1 j2 "alice" "c-" n
  directChecks d1 j3 "alice" "c-" n
  errorsOn 72 j2
  errorsOn 72 j3

-- | A device joins when another device has the whole history. The main device stops while the device gets a page
-- from it (during the page, or with the request waiting): the request ends in its time (3 seconds here), and the
-- other device gives the same pages. The copy does not end while the main device did not answer; when it is back it
-- answers the request that it had (the device asked the other one for those pages meanwhile) and is asked again.
-- The device keeps each message once.
testScaleTwoSources :: HasCallStack => Int -> TestParams -> IO ()
testScaleTwoSources n = withDevicesK 1 3 id [cathProfile] withCath $ \Devs {dev, stopDev, startDev} os -> do
  let cath = head os
  d1 <- dev 1
  d2 <- dev 2
  j <- dev 3
  let jc = chatController j
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "s-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "s-%") n
  s2 <- heldJoin [d1] d2 "alice" "s-%" (pairDevice d1 1 d2)
  _ <- waitCopy 80 (startTime s2) [d1, d2] (scaleCount d2 "alice" "s-%") n ((== (1, 0)) <$> historyStateOf d2 "alice")
  [Only d1Uid] <- ownDeviceUid d1
  setDeviceHistorySyncPage jc (Just 20)
  (`finally` (setDeviceHistorySyncPage jc Nothing >> setDeviceHistoryWait jc Nothing)) $ do
    start <- heldJoin [d1, d2] j "alice" "s-%" (pairDevice d1 2 j)
    labelledFor 120 81 ((&&) <$> ((>= startCount start + 40) <$> scaleCount j "alice" "s-%") <*> requestOn j d1Uid) True
    stopDev 1
    setDeviceHistoryWait jc (Just 3)
    labelledFor 120 82 (scaleCount j "alice" "s-%") n
    labelled 83 (fst <$> historyStateOf j "alice") 0
    startDev 1
    d1' <- dev 1
    run <- waitCopy 84 (startTime start) [d1', d2, j] (scaleCount j "alice" "s-%") n ((== (1, 0)) <$> historyStateOf j "alice")
    copyMeasure "two-sources" 3 [d1', d2] j "alice" "s-%" start run
    directChecks d1' j "alice" "s-" n
    errorsOn 85 j

-- | The user asks for the pages of the conversation (the command, twice) while the background copy waits for the
-- same pages: each page comes more than once, and the device keeps each message once, without an error.
testScaleAskedTwice :: HasCallStack => Int -> TestParams -> IO ()
testScaleAskedTwice n = withDevicesK 1 2 id [cathProfile] withCath $ \Devs {dev} os -> do
  let cath = head os
  d1 <- dev 1
  j <- dev 2
  tmpl <- scaleTemplate d1 cath "cath" "alice" "1"
  ctId <- contactIdOf d1 "cath"
  base <- scaleBase (n + 100)
  insertScaleItems d1 tmpl (directItems base "t-" ctId 0 n)
  labelled 6 (scaleCount d1 "alice" "t-%") n
  setDeviceHistorySyncPage (chatController j) (Just 20)
  (`finally` setDeviceHistorySyncPage (chatController j) Nothing) $ do
    start <- heldJoin [d1] j "alice" "t-%" (pairDevice d1 1 j)
    [Only d1Uid] <- ownDeviceUid d1
    let done = (== (1, 0)) <$> historyStateOf j "alice"
    asked <- askAgain 3 (requestOn j d1Uid) done (replicateM_ 2 $ j `send` "/device history @cath 20")
    labelled 75 (pure $ asked > 0) True
    run <- waitCopy 76 (startTime start) [d1, j] (scaleCount j "alice" "t-%") n done
    copyMeasure "asked-twice" 2 [d1] j "alice" "t-%" start run
    directChecks d1 j "alice" "t-" n
    errorsOn 77 j

-- | Up to the number of times: when a request of the device waits (and the copy did not end), the action asks for
-- the same page; the times that it asked.
askAgain :: Int -> IO Bool -> IO Bool -> IO () -> IO Int
askAgain rounds inFlight done ask = go rounds 0
  where
    go 0 asked = pure asked
    go r asked =
      waitAsk (600 :: Int) >>= \case
        True -> ask >> threadDelay 1000000 >> go (r - 1) (asked + 1)
        False -> pure asked
    waitAsk left =
      done >>= \case
        True -> pure False
        False ->
          inFlight >>= \case
            True -> pure True
            False -> if left <= 0 then pure False else threadDelay 100000 >> waitAsk (left - 1)

-- the lines of the device have no error
errorsOn :: HasCallStack => Int -> TestCC -> IO ()
errorsOn k cc = do
  errs <- filter ("error" `isInfixOf`) <$> allLines cc
  labelled k (pure errs) []

-- The setups of the tests.

-- the first device connects to cath c times: c conversations (cath, cath_1, ...)
scaleChatsSetup :: HasCallStack => Int -> TestCC -> [TestCC] -> IO ()
scaleChatsSetup c d1 os = do
  let cath = head os
  connectUsers d1 cath
  replicateM_ (c - 1) $ do
    d1 ##> "/c"
    inv <- getInvitation d1
    cath ##> ("/c " <> inv)
    cath <## "confirmation sent!"
    concurrently_ (lineWith cath "contact is connected") (lineWith d1 "contact is connected")

-- | As pairDevice, waiting for the end of the copy of the join (the line of the joining device) and for the end of
-- the add for up to the seconds, for a large copy (check 9 for the line).
pairDeviceFor :: HasCallStack => Int -> TestCC -> Int -> TestCC -> IO ()
pairDeviceFor secs d1 i d = do
  d1 `send` "/device add"
  link <- linkOf d1
  d `send` ("/device connect " <> link)
  (code1, code2) <- concurrently (codeOf d1) (codeOf d)
  code1 `shouldBe` code2
  d1 `send` ("/device verify " <> show i <> " " <> code1)
  d `send` ("/device verify 1 " <> code2)
  lineWithFor 9 secs d "contact(s) received from the device"
  d `send` "/user alice"
  labelledFor secs 0 (pendingChanges d1) [Only 0]
  labelledFor secs 0 (joinPending d1) [Only 0]

-- | Waits for a line of the client with the text, for up to the seconds in all (not 20 seconds for each line).
lineWithFor :: HasCallStack => Int -> Int -> TestCC -> String -> IO ()
lineWithFor k secs cc s = getCurrentTime >>= go
  where
    go t0 = do
      now <- getCurrentTime
      let left = secs * 1000000 - round (realToFrac (diffUTCTime now t0) * 1000000 :: Double)
      (if left > 0 then timeout left (atomically $ readTQueue $ termQ cc) else pure Nothing) >>= \case
        Just l -> unless (s `isInfixOf` l) $ go t0
        Nothing -> expectationFailure $ "check " <> show k <> ": no line with " <> show s <> " in " <> show secs <> " seconds"

-- | The messages of the pattern that came with the copy of the join stopped coming: the same number for 2 seconds
-- (the background copy is held, so nothing else brings them), for up to 5 minutes.
joinCopyDone :: HasCallStack => TestCC -> String -> String -> IO ()
joinCopyDone j userName pat = scaleCount j userName pat >>= \c -> getCurrentTime >>= \t -> go (3000 :: Int) c t
  where
    go left prev since = do
      threadDelay 200000
      c <- scaleCount j userName pat
      now <- getCurrentTime
      if c /= prev
        then if left <= 0 then expectationFailure "check 10: the copy of the join did not stop for 5 minutes" else go (left - 1) c now
        else unless (diffUTCTime now since >= 2) $ go (left - 1) c since

-- | The main device of another profile (dan) adds the device, which has the profile of alice already: as
-- pairDevice, with the number of the new device on the device that joins (its devices of both profiles are
-- numbered together).
pairSecondProfile :: HasCallStack => TestCC -> TestCC -> IO ()
pairSecondProfile from to = do
  from `send` "/device mode on"
  from `send` "/device add"
  link <- linkOf from
  to `send` ("/device connect " <> link)
  (code1, code2) <- concurrently (codeOf from) (codeOf to)
  code1 `shouldBe` code2
  [Only toId] <- query_' to "SELECT MAX(device_id) FROM devices"
  from `send` ("/device verify 1 " <> code1)
  to `send` ("/device verify " <> show toId <> " " <> code2)
  lineWith to "contact(s) received from the device"
  labelledFor 60 0 (pendingChanges from) [Only 0]
  labelledFor 60 0 (joinPending from) [Only 0]

-- The messages of the tests.

-- | The real messages of a conversation that the messages of a scale test are copies of (see insertScaleItems): one
-- that the user sent and one from the contact, and in a conversation with a contact a reaction of the contact to
-- the first one and one of the user to the second one (the rows of the reactions).
data ScaleTemplate = ScaleTemplate
  { tmplSent :: Int64,
    tmplRcvd :: Int64,
    tmplReactSent :: Maybe Int64,
    tmplReactRcvd :: Maybe Int64
  }

tmplText :: String -> String -> String
tmplText kind tag = "e9h5tmpl" <> kind <> tag

-- the device sends a message to the contact (its name there), the contact (the name of the user there) answers,
-- each reacts to the message of the other, and the user reads the conversation
scaleTemplate :: HasCallStack => TestCC -> TestCC -> String -> String -> String -> IO ScaleTemplate
scaleTemplate d o ctName userName tag = do
  let sentText = tmplText "s" tag
      rcvdText = tmplText "r" tag
  d `send` ("@" <> ctName <> " " <> sentText)
  labelledFor 60 1 (rcvd o sentText) [Only 1]
  o `send` ("@" <> userName <> " " <> rcvdText)
  labelledFor 60 2 (rcvd d rcvdText) [Only 1]
  ctD <- contactIdOf d ctName
  ctO <- contactIdOf o userName
  itemO <- itemIdOf o sentText
  o `send` ("/_reaction @" <> show ctO <> " " <> show itemO <> " on {\"type\":\"emoji\",\"emoji\":\"\128077\"}")
  labelledFor 60 3 (reactionsOn d sentText) 1
  tSent <- itemIdOf d sentText
  tRcvd <- itemIdOf d rcvdText
  d `send` ("/_reaction @" <> show ctD <> " " <> show tRcvd <> " on {\"type\":\"emoji\",\"emoji\":\"\128640\"}")
  labelledFor 60 4 (reactionsOn d rcvdText) 1
  d `send` ("/_read chat @" <> show ctD)
  labelledFor 60 5 (withCCTransaction d (\db -> DB.query db "SELECT item_status FROM chat_items WHERE chat_item_id = ?" (Only tRcvd)) :: IO [Only String]) [Only "rcv_read"]
  rS <- reactionRowOf d tSent
  rR <- reactionRowOf d tRcvd
  pure ScaleTemplate {tmplSent = tSent, tmplRcvd = tRcvd, tmplReactSent = Just rS, tmplReactRcvd = Just rR}

-- the device sends a message to the group, and cath sends one
groupTemplate :: HasCallStack => TestCC -> TestCC -> TestCC -> IO ScaleTemplate
groupTemplate d1 cath dan = do
  let sentText = tmplText "s" "g"
      rcvdText = tmplText "r" "g"
  d1 `send` ("#team " <> sentText)
  forM_ [cath, dan] $ \o -> labelledFor 60 1 (rcvd o sentText) [Only 1]
  cath `send` ("#team " <> rcvdText)
  forM_ [d1, dan] $ \o -> labelledFor 60 2 (rcvd o rcvdText) [Only 1]
  tSent <- itemIdOf d1 sentText
  tRcvd <- itemIdOf d1 rcvdText
  pure ScaleTemplate {tmplSent = tSent, tmplRcvd = tRcvd, tmplReactSent = Nothing, tmplReactRcvd = Nothing}

-- | A message that a test makes in the database of the device that has the profile.
data ScaleItem = ScaleItem
  { siText :: String,
    siSent :: Bool,
    -- | a message of a group, with the member that sent it (siMember) or of the user; or of the contact siChat
    siGroup :: Bool,
    siChat :: Int64,
    siMember :: Maybe Int64,
    siCreatedAt :: UTCTime,
    siItemTs :: UTCTime,
    siUnread :: Bool,
    siReaction :: Bool,
    siFile :: Bool
  }

-- | n messages of a conversation with a contact, a second apart from the time base + offset: one in three from the
-- contact, with the time of its router 3 seconds before its place (so that the time of a message and its place in
-- the conversation, created_at, are in another order). In the part before the last 40 messages (the copy of the
-- profile has the last 30 of a conversation): one in seven messages of the contact is not read, one in eleven
-- messages has a reaction, and one in thirteen sent messages has a file.
directItems :: UTCTime -> String -> Int64 -> Int -> Int -> [ScaleItem]
directItems base prefix ctId offset n = map item [1 .. n]
  where
    item i =
      let rcv = i `mod` 3 == 0
          old = i <= n - 40
          ts = addUTCTime (fromIntegral (offset + i)) base
       in ScaleItem
            { siText = prefix <> show i,
              siSent = not rcv,
              siGroup = False,
              siChat = ctId,
              siMember = Nothing,
              siCreatedAt = ts,
              siItemTs = if rcv then addUTCTime (-3) ts else ts,
              siUnread = rcv && old && i `mod` 7 == 0,
              siReaction = old && i `mod` 11 == 0,
              siFile = not rcv && old && i `mod` 13 == 0
            }

-- | n messages of a group, a second apart (a group is in the order of the times of its messages, in whole seconds):
-- one in four from the user, the others from the members in turn; one in seven messages of a member is not read.
-- With the name of the member that sent the message.
groupItems :: UTCTime -> [(Int64, String)] -> Int -> [(ScaleItem, Maybe String)]
groupItems base gms n = map item [1 .. n]
  where
    item i =
      let ts = addUTCTime (fromIntegral i) base
          sender_ = if i `mod` 4 == 0 then Nothing else Just (gms !! (i `mod` length gms))
       in ( ScaleItem
              { siText = "g-" <> show i,
                siSent = isNothing sender_,
                siGroup = True,
                siChat = 0,
                siMember = fst <$> sender_,
                siCreatedAt = ts,
                siItemTs = ts,
                siUnread = isJust sender_ && i `mod` 7 == 0,
                siReaction = False,
                siFile = False
              },
            snd <$> sender_
          )

-- the time from which the messages of a test are made: a whole second, some seconds before now
scaleBase :: Int -> IO UTCTime
scaleBase secs = do
  t <- getCurrentTime
  let whole = t {utctDayTime = fromIntegral (floor (utctDayTime t) :: Integer)}
  pure $ addUTCTime (fromIntegral (negate secs)) whole

-- | Makes the messages in the database of the device, in one transaction: each one a copy of the row of the sent or
-- the received message of the template (in a temporary table) with its text, a new id, its times and its state
-- (a sent message has the state of the sent message of the template), with a copy of the reaction of the template
-- and a record of a file (as testDeviceHistoryMore makes it: the tests of the history have no file server).
insertScaleItems :: HasCallStack => TestCC -> ScaleTemplate -> [ScaleItem] -> IO ()
insertScaleItems cc ScaleTemplate {tmplSent, tmplRcvd, tmplReactSent, tmplReactRcvd} items = withCCTransaction cc $ \db -> do
  forM_ ([("e9h5_sent", tmplSent), ("e9h5_rcvd", tmplRcvd)] :: [(Query, Int64)]) $ \(tmp, itemId) -> tempRow db tmp "chat_items" "chat_item_id" itemId
  forM_ (catMaybes [(\rId -> ("e9h5_react_sent", rId)) <$> tmplReactSent, (\rId -> ("e9h5_react_rcvd", rId)) <$> tmplReactRcvd] :: [(Query, Int64)]) $ \(tmp, rId) ->
    tempRow db tmp "chat_item_reactions" "chat_item_reaction_id" rId
  sentT <- DB.query db "SELECT item_content, item_text FROM chat_items WHERE chat_item_id = ?" (Only tmplSent) :: IO [(T.Text, T.Text)]
  rcvdT <- DB.query db "SELECT item_content, item_text FROM chat_items WHERE chat_item_id = ?" (Only tmplRcvd) :: IO [(T.Text, T.Text)]
  case (sentT, rcvdT) of
    ([s], [r]) -> forM_ items $ insertItem db s r
    _ -> expectationFailure "the messages of the template are not in the database"
  forM_ (["e9h5_sent", "e9h5_rcvd", "e9h5_react_sent", "e9h5_react_rcvd"] :: [Query]) $ \tmp -> DB.execute_ db ("DROP TABLE IF EXISTS temp." <> tmp)
  where
    insertItem db sentT rcvdT ScaleItem {siText, siSent, siGroup, siChat, siMember, siCreatedAt, siItemTs, siUnread, siReaction, siFile} = do
      let tmp = if siSent then "e9h5_sent" else "e9h5_rcvd" :: Query
          (content0, text0) = if siSent then sentT else rcvdT
          content = T.replace text0 (T.pack siText) content0
          status = if siSent then Nothing else Just (if siUnread then "rcv_new" else "rcv_read" :: String)
      DB.execute
        db
        ("UPDATE " <> tmp <> " SET chat_item_id = NULL, item_text = ?, item_content = ?, shared_msg_id = randomblob(12), created_at = ?, updated_at = ?, item_ts = ?, item_status = COALESCE(?, item_status), created_by_msg_id = NULL, item_msg_body = NULL, item_signatures = NULL, item_signed_by_group_member_id = NULL")
        (siText, content, siCreatedAt, siCreatedAt, siItemTs, status)
      if siGroup
        then DB.execute db ("UPDATE " <> tmp <> " SET group_member_id = ?") (Only siMember)
        else DB.execute db ("UPDATE " <> tmp <> " SET contact_id = ?") (Only siChat)
      itemId <- insertTemp db tmp "chat_items"
      when siReaction $ do
        let rTmp = if siSent then "e9h5_react_sent" else "e9h5_react_rcvd" :: Query
        DB.execute db ("UPDATE " <> rTmp <> " SET chat_item_reaction_id = NULL, created_by_msg_id = NULL, contact_id = ?, shared_msg_id = (SELECT shared_msg_id FROM chat_items WHERE chat_item_id = ?)") (siChat, itemId)
        void $ insertTemp db rTmp "chat_item_reactions"
      when siFile $ do
        let fileName = "f-" <> siText <> ".jpg"
        DB.execute
          db
          "INSERT INTO files (user_id, contact_id, file_name, file_path, file_size, chunk_size, chat_item_id, ci_file_status, protocol, created_at, updated_at) SELECT user_id, contact_id, ?, ?, ?, 65536, chat_item_id, 'snd_complete', 'xftp', created_at, created_at FROM chat_items WHERE chat_item_id = ?"
          (fileName, fileName, 12345 :: Int, itemId)

-- | Makes members of the group "team" in the database of the device, without connections: copies of the member
-- cath, named mem1, mem2, ... The members of the group (with cath and dan), by their ids in the database.
addScaleMembers :: HasCallStack => TestCC -> Int -> IO [(Int64, String)]
addScaleMembers cc k = withCCTransaction cc $ \db -> do
  [(gmId, gId, cpId, uId)] <- DB.query_ db "SELECT m.group_member_id, m.group_id, m.contact_profile_id, m.user_id FROM group_members m JOIN groups g ON g.group_id = m.group_id WHERE g.local_display_name = 'team' AND m.local_display_name = 'cath'" :: IO [(Int64, Int64, Int64, Int64)]
  tempRow db "e9h5_member" "group_members" "group_member_id" gmId
  tempRow db "e9h5_profile" "contact_profiles" "contact_profile_id" cpId
  DB.execute_ db "DROP TABLE IF EXISTS temp.e9h5_name"
  DB.execute db "CREATE TEMP TABLE e9h5_name AS SELECT * FROM display_names WHERE user_id = ? AND local_display_name = 'cath'" (Only uId)
  [Only idx0] <- DB.query db "SELECT MAX(index_in_group) FROM group_members WHERE group_id = ?" (Only gId) :: IO [Only Int]
  forM_ [1 .. k] $ \i -> do
    let nm = "mem" <> show i
    DB.execute db "UPDATE e9h5_name SET local_display_name = ?, ldn_base = ?, ldn_suffix = 0" (nm, nm)
    DB.execute_ db "INSERT INTO display_names SELECT * FROM e9h5_name"
    DB.execute db "UPDATE e9h5_profile SET contact_profile_id = NULL, display_name = ?, full_name = ?, contact_link = NULL" (nm, nm)
    pId <- insertTemp db "e9h5_profile" "contact_profiles"
    DB.execute
      db
      "UPDATE e9h5_member SET group_member_id = NULL, member_id = randomblob(12), local_display_name = ?, contact_profile_id = ?, member_profile_id = NULL, contact_id = NULL, invited_by = NULL, invited_by_group_member_id = NULL, invited_via_group_member_id = NULL, index_in_group = ?, sent_inv_queue_info = NULL, group_queue_info = NULL, direct_queue_info = NULL, member_xcontact_id = NULL, member_pub_key = NULL, member_welcome_shared_msg_id = NULL, relay_link = NULL"
      (nm, pId, idx0 + i)
    void $ insertTemp db "e9h5_member" "group_members"
  forM_ (["e9h5_member", "e9h5_profile", "e9h5_name"] :: [Query]) $ \tmp -> DB.execute_ db ("DROP TABLE IF EXISTS temp." <> tmp)
  DB.query db "SELECT group_member_id, local_display_name FROM group_members WHERE group_id = ? AND member_category <> 'user' ORDER BY group_member_id" (Only gId)

-- a row of the table in a temporary table of its own, to make copies of it with insertTemp
tempRow :: DB.Connection -> Query -> Query -> Query -> Int64 -> IO ()
tempRow db tmp table idCol rowId = do
  DB.execute_ db ("DROP TABLE IF EXISTS temp." <> tmp)
  DB.execute db ("CREATE TEMP TABLE " <> tmp <> " AS SELECT * FROM " <> table <> " WHERE " <> idCol <> " = ?") (Only rowId)

-- the row of the temporary table (with its id set to NULL) as a new row of the table, and its id
insertTemp :: DB.Connection -> Query -> Query -> IO Int64
insertTemp db tmp table = do
  DB.execute_ db ("INSERT INTO " <> table <> " SELECT * FROM " <> tmp)
  [Only rowId] <- DB.query_ db "SELECT last_insert_rowid()"
  pure rowId

-- The state of the devices.

contactIdOf :: HasCallStack => TestCC -> String -> IO Int64
contactIdOf cc ctName = do
  [Only ctId] <- withCCTransaction cc $ \db -> DB.query db "SELECT contact_id FROM contacts WHERE local_display_name = ? AND is_user = 0" (Only ctName)
  pure ctId

-- the conversations with cath (cath, cath_1, ...), in the order in which they were made
scaleContactIds :: TestCC -> IO [Int64]
scaleContactIds cc = map fromOnly <$> withCCTransaction cc (\db -> DB.query_ db "SELECT contact_id FROM contacts WHERE is_user = 0 AND local_display_name LIKE 'cath%' ORDER BY contact_id")

itemIdOf :: HasCallStack => TestCC -> String -> IO Int64
itemIdOf cc text = do
  [Only itemId] <- withCCTransaction cc $ \db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ?" (Only text)
  pure itemId

reactionsOn :: TestCC -> String -> IO Int
reactionsOn cc text =
  withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_item_reactions r JOIN chat_items i ON i.shared_msg_id = r.shared_msg_id AND i.contact_id = r.contact_id WHERE i.item_text = ?" (Only text)) >>= \case
    [Only c] -> pure c
    _ -> pure 0

reactionRowOf :: HasCallStack => TestCC -> Int64 -> IO Int64
reactionRowOf cc itemId = do
  [Only rId] <- withCCTransaction cc $ \db -> DB.query db "SELECT r.chat_item_reaction_id FROM chat_item_reactions r JOIN chat_items i ON i.shared_msg_id = r.shared_msg_id AND i.contact_id = r.contact_id WHERE i.chat_item_id = ?" (Only itemId)
  pure rId

-- the messages of the profile (by the name of its user) whose text is like the pattern
scaleCount :: TestCC -> String -> String -> IO Int
scaleCount cc userName pat =
  withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items i JOIN users u ON u.user_id = i.user_id WHERE u.local_display_name = ? AND i.item_text LIKE ?" (userName, pat)) >>= \case
    [Only c] -> pure c
    _ -> pure 0

-- the ids of these messages that are different, and the conversations that they are in
scaleIds :: TestCC -> String -> String -> IO [(Int, Int)]
scaleIds cc userName pat = withCCTransaction cc $ \db -> DB.query db "SELECT COUNT(DISTINCT i.shared_msg_id), COUNT(DISTINCT i.contact_id) FROM chat_items i JOIN users u ON u.user_id = i.user_id WHERE u.local_display_name = ? AND i.item_text LIKE ?" (userName, pat)

-- the messages of a conversation with a contact (by the start of their text) in the order of the conversation
scaleTexts :: TestCC -> String -> String -> IO [String]
scaleTexts cc userName prefix = map fromOnly <$> withCCTransaction cc (\db -> DB.query db "SELECT i.item_text FROM chat_items i JOIN users u ON u.user_id = i.user_id WHERE u.local_display_name = ? AND i.contact_id IS NOT NULL AND i.item_text LIKE ? ORDER BY i.created_at, i.chat_item_id" (userName, prefix <> "%"))

scaleStates :: TestCC -> String -> String -> IO [(String, String)]
scaleStates cc userName prefix = withCCTransaction cc $ \db -> DB.query db "SELECT i.item_text, i.item_status FROM chat_items i JOIN users u ON u.user_id = i.user_id WHERE u.local_display_name = ? AND i.contact_id IS NOT NULL AND i.item_text LIKE ? ORDER BY i.created_at, i.chat_item_id" (userName, prefix <> "%")

scaleReactions :: TestCC -> String -> String -> IO [(String, Int, String)]
scaleReactions cc userName prefix = withCCTransaction cc $ \db -> DB.query db "SELECT i.item_text, r.reaction_sent, r.reaction FROM chat_item_reactions r JOIN chat_items i ON i.shared_msg_id = r.shared_msg_id AND i.contact_id = r.contact_id JOIN users u ON u.user_id = i.user_id WHERE u.local_display_name = ? AND i.item_text LIKE ? ORDER BY i.item_text, r.reaction_sent" (userName, prefix <> "%")

-- the files of these messages: on the device that has them (files), and what a page of the history said of them
-- (device_history_files)
scaleFiles :: TestCC -> Query -> String -> String -> IO [(String, String, Int)]
scaleFiles cc table userName prefix = withCCTransaction cc $ \db -> DB.query db ("SELECT i.item_text, f.file_name, f.file_size FROM " <> table <> " f JOIN chat_items i ON i.chat_item_id = f.chat_item_id JOIN users u ON u.user_id = i.user_id WHERE u.local_display_name = ? AND i.item_text LIKE ? ORDER BY i.item_text") (userName, prefix <> "%")

-- the messages of the group of the test in the order of the group, with their state and their sender ('' for the user)
scaleGroupRows :: TestCC -> IO [(String, String, String)]
scaleGroupRows cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT i.item_text, i.item_status, COALESCE(m.local_display_name, '') FROM chat_items i JOIN users u ON u.user_id = i.user_id LEFT JOIN group_members m ON m.group_member_id = i.group_member_id WHERE u.local_display_name = 'alice' AND i.group_id IS NOT NULL AND i.item_text LIKE 'g-%' ORDER BY i.item_ts, i.chat_item_id"

groupMemberCount :: TestCC -> IO Int
groupMemberCount cc =
  query_' cc "SELECT COUNT(1) FROM group_members m JOIN groups g ON g.group_id = m.group_id WHERE g.local_display_name = 'team' AND m.member_category <> 'user'" >>= \case
    [Only c] -> pure c
    _ -> pure 0

-- the conversations with contacts of the profile that the device has the whole history of, and the requests for a
-- page that wait
historyStateOf :: TestCC -> String -> IO (Int, Int)
historyStateOf cc userName =
  withCCTransaction cc (\db -> DB.query db "SELECT COALESCE(SUM(h.complete), 0), COALESCE(SUM(CASE WHEN h.req_id IS NOT NULL THEN 1 ELSE 0 END), 0) FROM device_history h JOIN users u ON u.user_id = h.user_id WHERE u.local_display_name = ?" (Only userName)) >>= \case
    [st] -> pure st
    _ -> pure (0, 0)

-- a request of the device for a page waits for the answer of the device with the uid
requestOn :: TestCC -> String -> IO Bool
requestOn cc uid =
  withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM device_history h JOIN devices d ON d.device_id = h.req_device_id WHERE d.device_uid = ? AND h.req_id IS NOT NULL" (Only uid)) >>= \case
    [Only c] -> pure (c == (1 :: Int))
    _ -> pure False

-- the group and the private notes are complete, and no request for them waits
groupDone :: TestCC -> IO Bool
groupDone cc = (&&) <$> ((== [Only 1]) <$> historyChatsDone cc "group") <*> ((== [Only 0]) <$> historyChatsWaiting cc)

-- the uid of the device in the profile
deviceUidOf :: TestCC -> String -> IO String
deviceUidOf cc userName =
  withCCTransaction cc (\db -> DB.query db "SELECT p.device_uid FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = ?" (Only userName)) >>= \case
    [Only uid] -> pure (fromMaybe "" uid)
    _ -> pure ""

-- the numbered messages that the device sent to the device with the uid
sndSeqTo :: TestCC -> String -> IO Int
sndSeqTo cc uid =
  withCCTransaction cc (\db -> DB.query db "SELECT COALESCE(SUM(snd_seq), 0) FROM devices WHERE device_uid = ?" (Only uid)) >>= \case
    [Only c] -> pure c
    _ -> pure 0

-- the numbered messages that the device sent to the other devices of the profile
sndSeqOf :: TestCC -> String -> IO Int
sndSeqOf cc userName =
  withCCTransaction cc (\db -> DB.query db "SELECT COALESCE(SUM(d.snd_seq), 0) FROM devices d JOIN users u ON u.user_id = d.user_id WHERE u.local_display_name = ?" (Only userName)) >>= \case
    [Only c] -> pure c
    _ -> pure 0

-- the most numbered messages that the device gave to the agent for one device and that this device did not
-- acknowledge yet: they are in the queue of the router of that device, or with the agent
queueDepth :: TestCC -> IO Int
queueDepth cc =
  query_' cc "SELECT COALESCE(MAX(c), 0) FROM (SELECT COUNT(1) c FROM device_outbox WHERE agent_msg_id IS NOT NULL GROUP BY device_id)" >>= \case
    [Only c] -> pure c
    _ -> pure 0

userIdOf :: HasCallStack => TestCC -> String -> IO Int64
userIdOf cc userName = do
  [Only uId] <- withCCTransaction cc $ \db -> DB.query db "SELECT user_id FROM users WHERE local_display_name = ?" (Only userName)
  pure uId

-- the numbered messages of the device for the other devices that they did not acknowledge, and those that wait
outboxCount :: TestCC -> IO Int
outboxCount cc =
  query_' cc "SELECT COUNT(1) FROM device_outbox" >>= \case
    [Only c] -> pure c
    _ -> pure 0

-- the ids of the requests for a page that wait
reqIdOf :: TestCC -> IO [Maybe String]
reqIdOf cc = map fromOnly <$> withCCTransaction cc (\db -> DB.query_ db "SELECT req_id FROM device_history WHERE req_id IS NOT NULL ORDER BY req_id")

-- | A request of the device waits for the device with the uid, which got it (the device has nothing that the other
-- one did not acknowledge) and gave no answer (nothing of the other one is on its way)
lostRequest :: TestCC -> TestCC -> String -> IO Bool
lostRequest src j uid = (\r a b -> r && a == 0 && b == 0) <$> requestOn j uid <*> outboxCount j <*> outboxCount src

-- the uid of the main device of the profile of alice, as the device knows it
mainUidOf :: TestCC -> IO [Only (Maybe String)]
mainUidOf cc = withCCTransaction cc (\db -> DB.query_ db "SELECT COALESCE((SELECT dv.device_uid FROM devices dv WHERE dv.device_id = p.main_device_id), p.device_uid) FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'")

-- The checks and the measurements.

-- | The checks of a conversation with a contact after its history was copied (the numbers are those of all the
-- tests): every message of the device that has it is here, once (11, 12) and in one conversation (12), in its
-- order there (13), with its state (sent, received by the contact, read or not) in the part that came by pages
-- (14), its reactions (15) and what is known of its file, which is not downloaded (16).
directChecks :: HasCallStack => TestCC -> TestCC -> String -> String -> Int -> IO ()
directChecks src j userName prefix n = do
  let oldN = max 0 (n - 40)
  labelled 11 (scaleCount j userName (prefix <> "%")) n
  labelled 12 (scaleIds j userName (prefix <> "%")) [(n, 1)]
  texts <- scaleTexts j userName prefix
  sameList 13 texts [prefix <> show i | i <- [1 .. n]]
  srcStates <- take oldN <$> scaleStates src userName prefix
  jStates <- take oldN <$> scaleStates j userName prefix
  sameList 14 jStates srcStates
  srcR <- scaleReactions src userName prefix
  labelled 15 (pure $ length srcR) (length [i | i <- [1 .. oldN], i `mod` 11 == 0])
  jR <- scaleReactions j userName prefix
  sameList 15 jR srcR
  srcF <- scaleFiles src "files" userName prefix
  labelled 16 (pure $ length srcF) (length [i | i <- [1 .. oldN], i `mod` 3 /= 0, i `mod` 13 == 0])
  jF <- scaleFiles j "device_history_files" userName prefix
  sameList 16 jF srcF
  labelled 16 (length <$> scaleFiles j "files" userName prefix) 0

-- the lists are the same; else the check fails with where they differ first
sameList :: (HasCallStack, Eq a, Show a) => Int -> [a] -> [a] -> IO ()
sameList k actual expected =
  unless (actual == expected) $ do
    let same = length (takeWhile id (zipWith (==) actual expected))
    expectationFailure $
      "check " <> show k <> ": " <> show (length actual) <> " items, " <> show (length expected) <> " expected; first difference at "
        <> show same <> ": " <> show (take 5 (drop same actual)) <> ", expected " <> show (take 5 (drop same expected))

-- the start of a copy to a device: the time, the messages of the pattern that the device has, and the numbered
-- messages between it and the devices that it gets the history from so far
data CopyStart = CopyStart {startTime :: UTCTime, startCount :: Int, startSeq :: Int}

copyStart :: [TestCC] -> TestCC -> String -> String -> IO CopyStart
copyStart srcs j userName pat = do
  t0 <- getCurrentTime
  c0 <- scaleCount j userName pat
  s0 <- copySeq srcs j userName
  pure CopyStart {startTime = t0, startCount = c0, startSeq = s0}

copySeq :: [TestCC] -> TestCC -> String -> IO Int
copySeq srcs j userName = do
  uid <- deviceUidOf j userName
  toJ <- sum <$> mapM (`sndSeqTo` uid) srcs
  fromJ <- sndSeqOf j userName
  pure (toJ + fromJ)

-- | The times of a copy (from its start, in seconds, read every tenth of a second): until the device had all the
-- messages, and until the copy ended (the device knows that no device has more); and the most messages that waited
-- in one queue meanwhile (see queueDepth).
data CopyRun = CopyRun {copySecs :: Double, endSecs :: Double, copyMaxQueue :: Int}

-- the interval of waitCopy, in microseconds: the resolution of the times of a copy
copyPoll :: Int
copyPoll = 100000

-- | Waits until the device has the number of messages and the copy ended, and reads the queues of the devices
-- meanwhile. The check fails when the number does not change for two minutes.
waitCopy :: HasCallStack => Int -> UTCTime -> [TestCC] -> IO Int -> Int -> IO Bool -> IO CopyRun
waitCopy k t0 ccs count expected done = go 0 (-1) t0 Nothing
  where
    go maxQ prev changed allAt = do
      c <- count
      now <- getCurrentTime
      let allAt' = if c >= expected then Just (fromMaybe now allAt) else allAt
      finished <- if c >= expected then done else pure False
      qs <- mapM queueDepth ccs
      let maxQ' = foldr max maxQ qs
          changed' = if c /= prev then now else changed
          secs t = realToFrac (diffUTCTime t t0)
      if finished
        then pure CopyRun {copySecs = secs (fromMaybe now allAt'), endSecs = secs now, copyMaxQueue = maxQ'}
        else
          if diffUTCTime now changed' > 120
            then do
              expectationFailure $ "check " <> show k <> ": " <> show expected <> " messages expected, " <> show c <> " for two minutes"
              pure CopyRun {copySecs = 0, endSecs = 0, copyMaxQueue = maxQ'}
            else threadDelay copyPoll >> go maxQ' c changed' allAt'

-- | Checks that no queue had more than the window of a device (18), and prints the line of the measurements of a
-- copy: the devices of the profile; the messages that came after the start of the copy (msgs_copied: by pages,
-- as the copy is started after the join, see heldJoin) and all the messages of the pattern on the device
-- (msgs_total, with those of the copy of the join); the seconds until all were there and until the copy ended,
-- read every poll_s; the messages in a second; the numbered messages between the devices (both ways) in all and
-- for each message; the most messages in one queue; and the most memory that the process of the tests had until
-- then (VmHWM, of all the tests that run in it).
copyMeasure :: HasCallStack => String -> Int -> [TestCC] -> TestCC -> String -> String -> CopyStart -> CopyRun -> IO ()
copyMeasure name devices srcs j userName pat CopyStart {startCount, startSeq} CopyRun {copySecs, endSecs, copyMaxQueue} = do
  labelled 18 (pure $ copyMaxQueue <= scaleWindow) True
  c1 <- scaleCount j userName pat
  s1 <- copySeq srcs j userName
  rss <- peakRssKb
  let copied = c1 - startCount
      devMsgs = s1 - startSeq
      kvs =
        [ ("devices", show devices),
          ("msgs_copied", show copied),
          ("msgs_total", show c1),
          ("copy_s", fixed2 copySecs),
          ("end_s", fixed2 endSecs),
          ("poll_s", fixed2 (fromIntegral copyPoll / 1000000)),
          ("msgs_per_s", fixed2 (fromIntegral copied / max 0.1 copySecs)),
          ("device_msgs", show devMsgs),
          ("device_msgs_per_copied", fixed2 (fromIntegral devMsgs / fromIntegral (max 1 copied))),
          ("max_queue", show copyMaxQueue),
          ("vmhwm_kb", rss)
        ]
  putStrLn $ "E9h5 measure: " <> name <> concatMap (\(key, v) -> " " <> key <> "=" <> v) kvs

-- | The join of a device without the background copy (the device keeps the last messages of the copy of the
-- profile), and then the start of the copy by the command: the copy that is measured is all of it, as it does not
-- start during the join (the copy of a fast join could end before the join returns, and nothing was measured).
heldJoin :: HasCallStack => [TestCC] -> TestCC -> String -> String -> IO () -> IO CopyStart
heldJoin srcs j userName pat pairing = do
  setDeviceHistorySync (chatController j) (Just 0)
  -- the messages of the copy of the join can still come after the join returned (200 conversations: 1 402 of
  -- them in candidate c30): the start is when they stopped
  (pairing >> joinCopyDone j userName pat) `finally` setDeviceHistorySync (chatController j) Nothing
  start <- copyStart srcs j userName pat
  uId <- userIdOf j userName
  j `send` ("/_device history sync " <> show uId)
  pure start

fixed2 :: Double -> String
fixed2 x = show (fromIntegral (round (x * 100) :: Integer) / 100 :: Double)

-- the most memory that the process had (Linux), in kB; "-1" when it cannot be read
peakRssKb :: IO String
peakRssKb = handle (\e -> pure (const "-1" (e :: SomeException))) $ do
  st <- readFile "/proc/self/status"
  length st `seq` pure (case [w | l <- lines st, "VmHWM:" `isPrefixOf` l, w <- take 1 (drop 1 (words l))] of
    w : _ -> w
    [] -> "-1")
#endif
