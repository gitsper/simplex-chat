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
import Control.Monad
import Data.List (isInfixOf)
import qualified Data.Text as T
import Database.SQLite.Simple (Only (..), Query)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Chat.Types (Profile)
import System.Timeout (timeout)
import Test.Hspec hiding (it)

chatDeviceStressTests :: SpecWith TestParams
#if defined(dbPostgres)
chatDeviceStressTests = pure ()
#else
chatDeviceStressTests = do
  describe "several devices" $ do
    it "should connect three devices of a profile to each other" $ testDeviceMesh 3
    it "should connect five devices of a profile to each other" $ testDeviceMesh 5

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
