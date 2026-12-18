{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Tests of the profile of one user on several devices under load (simplex-protocol E9): many devices, many
-- messages, the conversations moving between the devices while the messages are sent.
-- They check the databases of the clients, not the lines of the terminals: the lines of several devices come in any order.
module ChatTests.DeviceStress where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, mapConcurrently_)
import Control.Exception (onException)
import Control.Monad
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as T
import Database.SQLite.Simple (Only (..), Query)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Chat.Types (Profile)
import System.Timeout (timeout)
import Test.Hspec hiding (it)
import qualified Test.Hspec as Hspec

chatDeviceStressTests :: SpecWith TestParams
#if defined(dbPostgres)
chatDeviceStressTests = pure ()
#else
chatDeviceStressTests = do
  describe "several devices" $ do
    it "should connect three devices of a profile to each other" $ testDeviceMesh 3
    it "should connect five devices of a profile to each other" $ testDeviceMesh 5
  describe "traffic" $ do
    longIt 600 "should keep all messages, once and in order: 3 devices, about 170 messages" $ testDeviceTraffic 3 15 5
    longIt 3600 "should keep all messages, once and in order: 5 devices, about 2300 messages" $ testDeviceTraffic 5 100 10
    longIt 10800 "should keep all messages, once and in order: 9 devices, about 5200 messages" $ testDeviceTraffic 9 150 15

-- a test with its own time limit, in seconds
longIt :: HasCallStack => Int -> String -> (TestParams -> Expectation) -> SpecWith TestParams
longIt secs name test = Hspec.it name $ \ps -> timeout (secs * 1000000) (test ps) >>= maybe (error $ "test timed out after " <> show secs <> " seconds") pure

-- the profiles that the devices start with: the first one is the profile that all devices get
deviceProfiles :: Int -> [Profile]
deviceProfiles n = aliceProfile : [mkProfile (T.pack $ "dev" <> show i) (T.pack $ "Device " <> show i) Nothing | i <- [2 .. n]]

-- | n devices with the profile of alice, and cath, a contact of alice.
withDevices :: HasCallStack => Int -> (HasCallStack => [TestCC] -> TestCC -> IO ()) -> TestParams -> IO ()
withDevices n test = testChatN testCfg testOpts (deviceProfiles n <> [cathProfile]) $ \ccs -> do
  let ds = take n ccs
      cath = ccs !! n
      d1 = head ds
  connectUsers d1 cath
  d1 `send` "/device mode on"
  forM_ (zip [1 :: Int ..] (tail ds)) $ \(i, d) -> do
    d1 `send` "/device add"
    link <- linkOf d1
    d `send` ("/device connect " <> link)
    (code1, code2) <- concurrently (codeOf d1) (codeOf d)
    code1 `shouldBe` code2
    d1 `send` ("/device verify " <> show i <> " " <> code1)
    d `send` ("/device verify 1 " <> code2)
    lineWith d "contact(s) received from the device"
    d `send` "/user alice"
  test ds cath
  threadDelay 1000000
  mapConcurrently_ drain ccs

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
                ls <- lastLines d
                putStrLn $ "DIAG device " <> show i <> " last lines: " <> show ls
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

drain :: TestCC -> IO ()
drain cc = timeout 2000000 (getTermLine cc) >>= mapM_ (\_ -> drain cc)

lineWith :: HasCallStack => TestCC -> String -> IO ()
lineWith cc s = getTermLine cc >>= \l -> unless (s `isInfixOf` l) $ lineWith cc s

linkOf :: HasCallStack => TestCC -> IO String
linkOf d = getTermLine d >>= \l -> if "simplex:" `isInfixOf` l || "https://" `isInfixOf` l then pure l else linkOf d

codeOf :: HasCallStack => TestCC -> IO String
codeOf d = do
  line <- getTermLine d
  if "compare this code with the code on the other device:" `isInfixOf` line then getTermLine d else codeOf d
#endif
