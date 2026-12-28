{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PostfixOperators #-}

module ChatTests.Devices where

import ChatClient
import Simplex.Chat.Options (ChatOpts (..))
import ChatTests.DBUtils
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently)
import Control.Monad (replicateM)
import Control.Monad.Except (runExceptT)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as LB
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Data.List (isInfixOf, sort)
import System.Timeout (timeout)
import Database.SQLite.Simple (Only (..), Query)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import Test.Hspec hiding (it)

chatDeviceTests :: SpecWith TestParams
#if defined(dbPostgres)
chatDeviceTests = pure ()
#else
chatDeviceTests = do
  describe "migrations" $
    -- the database gives its migrations in the order of their names: another order in the app stops it at the
    -- second start (the first start makes the database)
    it "should start again with the database that the first start made" $ \ps -> do
      withNewTestChat ps "alice" aliceProfile $ \_ -> pure ()
      withTestChat ps "alice" $ \_ -> pure ()
      withTestChat ps "alice" $ \alice -> alice ##> "/device mode on" >> alice <## "other devices are allowed for this profile"
  describe "pairing" $ do
    it "should pair two devices when the user confirms the code on both" testPairDevices
    it "should give the files of messages to the other device" testDeviceFiles
    it "should keep the devices of two profiles apart" testTwoProfiles
    it "should do what the user does with a conversation on the other device" testDeviceChatActions
    it "should copy the receipts, what was read and the verified contact to the new device" testDeviceCopyState
    it "should copy and mirror the verified security codes of group members" testDeviceMemberCode
    it "should give incognito conversations to the other device" testDeviceIncognito
    it "should give the conversations to the main device when a device stops" testMainDevice

-- alice has a contact; bob's client is her second device: it gets its own profile for alice there.
testPairDevices :: HasCallStack => TestParams -> IO ()
testPairDevices =
  testChat3 aliceProfile bobProfile cathProfile $ \d1 d2 cath -> do
    connectUsers d1 cath
    d1 #>~ "@cath before the second device"
    cath <# "alice> before the second device"
    cath #> "@alice it will see this"
    d1 <#~ "cath> it will see this"
    -- a group of the profile
    createGroup2' "team" d1 (cath, GRAdmin) False
    d1 ##> "/devices"
    d1 <##~ "no other devices"
    -- other devices have to be allowed for the profile
    d1 ##> "/device add"
    d1 <##~ "bad chat command: other devices are not allowed for this profile, to allow: /device mode on"
    d1 ##> "/device mode on"
    d1 <##~ "other devices are allowed for this profile"
    d1 ##> "/device add"
    d1 <##~ "open this invitation link on your other device:"
    d1 <##~ ""
    link <- getTermLine d1
    d1 <##~ ""
    d1 <##~ "it can be used once: /device connect <invitation_link_above>"
    d2 ##> ("/device connect " <> link)
    connecting <- getTermLine d2
    connecting `shouldContain` "device 1: connecting to the device"
    (code1, code2) <- concurrently (connected d1) (connected d2)
    code1 `shouldBe` code2
    -- the code is 12 pictures in 3 groups
    length (words code1) `shouldBe` 3
    -- a device is not confirmed with another code
    d1 ##> "/device verify 1 12345"
    d1 <##. "device 1"
    d1 <##~ code1
    d1 ##> "/devices"
    d1 <##. "device 1"
    -- confirmed on the first device only: nothing of the profile is sent
    d1 ##> ("/device verify 1 " <> code1)
    confirmed1 <- getTermLine d1
    confirmed1 `shouldContain` "confirmed on this device, confirm it on the other device too"
    -- confirmed on both
    d2 ##> ("/device verify 1 " <> code2)
    -- the confirmation of the first device can come before or after this command
    lines2 <- (\l1 l2 -> [l1, l2]) <$> getTermLine d2 <*> getTermLine d2
    any (isInfixOf "confirmed on both devices") lines2 `shouldBe` True
    any (isInfixOf "confirmed on this device") lines2 `shouldBe` True
    active1 <- getTermLine d1
    active1 `shouldContain` "confirmed on both devices"
    -- the first device sends the profile and the contact
    sent1 <- getTermLine d1
    sent1 `shouldContain` "the profile and 1 contact(s) sent to the device"
    contact2 <- getTermLine d2
    contact2 `shouldContain` "cath (Catherine): contact is connected"
    -- with the last messages of the conversation
    history2 <- (\l1 l2 -> [l1, l2]) <$> getTermLine d2 <*> getTermLine d2
    (history2 !! 0) `shouldContain` "before the second device"
    (history2 !! 1) `shouldContain` "it will see this"
    received2 <- getTermLine d2
    received2 `shouldContain` "the profile and 1 contact(s) received from the device"
    -- The background copy of the history (E9h) runs from here, and shows a line for each page with messages. It
    -- ends here while the conversations of the profile have nothing older on the first device (its pages are empty:
    -- no line), before the group gets its messages below; otherwise a page of the group could come between them.
    historyCopied d2
    d1 ##> "/devices"
    devices1 <- getTermLine d1
    devices1 `shouldContain` ": active"
    -- the devices are per profile: the own profile of the second device has none
    d2 ##> "/devices"
    d2 <##~ "no other devices"
    -- the second device has the profile of alice with her contact, next to its own profile
    d2 ##> "/user alice"
    showActiveUser d2 "alice (Alice)"
    d2 ##> "/devices"
    devices2 <- getTermLine d2
    devices2 `shouldContain` ": active"
    d2 ##> "/contacts"
    contacts2 <- getTermLine d2
    contacts2 `shouldContain` "cath (Catherine)"
    -- and with her group
    d2 ##> "/ms team"
    members2 <- (\l1 l2 -> [l1, l2]) <$> getTermLine d2 <*> getTermLine d2
    members2 `shouldSatisfy` any (isInfixOf "alice (Alice): owner, you")
    members2 `shouldSatisfy` any (isInfixOf "cath (Catherine): admin")
    -- the second device sees the messages of the group
    d1 #>~ "#team hi team"
    cath <# "#team alice> hi team"
    d2 <#~ "#team hi team"
    cath #> "#team hey team"
    d1 <#~ "#team cath> hey team"
    d2 <#~ "#team cath> hey team"
    -- a send on the second device takes the group
    d2 `send` "#team hello"
    taken2 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d2 <*> skipSubscribed d2
    taken2 `shouldSatisfy` any (isInfixOf "#team: this device has the group now")
    taken2 `shouldSatisfy` any (isInfixOf "#team hello")
    cath <# "#team alice> hello"
    d1 <##~ "#team: another device of yours has the group now"
    d1 <#~ "#team hello"
    cath #> "#team got it"
    d2 <#~ "#team cath> got it"
    d1 <#~ "#team cath> got it"
    -- and a send on the first device takes it back
    d1 `send` "#team back"
    taken1 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d1 <*> skipSubscribed d1
    taken1 `shouldSatisfy` any (isInfixOf "#team: this device has the group now")
    taken1 `shouldSatisfy` any (isInfixOf "#team back")
    cath <# "#team alice> back"
    d2 <##~ "#team: another device of yours has the group now"
    d2 <#~ "#team back"
    -- a reaction on the second device takes the group too
    d2 ##> "+1 #team back"
    reacted2 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d2 <*> skipSubscribed d2
    reacted2 `shouldSatisfy` any (isInfixOf "#team: this device has the group now")
    reacted2 `shouldSatisfy` any (isInfixOf "added 👍")
    d1 <##~ "#team: another device of yours has the group now"
    -- the reaction of the user is on the first device too
    d1 <##~ "added 👍"
    cath <# "#team alice> > alice back"
    cath <## "    + 👍"
    -- the first device takes it back to make the next group
    d1 `send` "#team again"
    again1 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d1 <*> skipSubscribed d1
    again1 `shouldSatisfy` any (isInfixOf "#team again")
    cath <# "#team alice> again"
    d2 <##~ "#team: another device of yours has the group now"
    d2 <#~ "#team again"
    -- an edit, a reaction of a member and a deletion in the group are on the second device too
    d1 `send` "! #team again (edited)"
    d1 <##~ "! #team again (edited)"
    d1 <#~ "#team [edited] again (edited)"
    cath <# "#team alice> [edited] again (edited)"
    d2 <#~ "#team [edited] again (edited)"
    cath ##> "+1 #team again"
    cath <## "added 👍"
    reaction1 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d1 <*> skipSubscribed d1
    reaction1 `shouldSatisfy` any (isInfixOf "+ 👍")
    reaction2 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d2 <*> skipSubscribed d2
    reaction2 `shouldSatisfy` any (isInfixOf "+ 👍")
    cath #> "#team mine"
    d1 <#~ "#team cath> mine"
    d2 <#~ "#team cath> mine"
    cath ##> "! #team mine (edited)"
    cath <# "#team [edited] mine (edited)"
    d1 <#~ "#team cath> [edited] mine (edited)"
    d2 <#~ "#team cath> [edited] mine (edited)"
    d1 `send` "\\ #team again"
    d1 <##~ "\\ #team again"
    d1 <##~ "message marked deleted"
    cath <# "#team alice> [marked deleted] again (edited)"
    d2 <##~ "message marked deleted"
    -- a group that the user makes later is given to the second device too
    -- the line of the subscription of the group that came back can be late: the helper below does not expect it
    drainSubscribed d1
    createGroup2' "club" d1 (cath, GRAdmin) False
    threadDelay 4000000
    d2 ##> "/ms club"
    club2 <- (\l1 l2 -> [l1, l2]) <$> skipSubscribed d2 <*> skipSubscribed d2
    club2 `shouldSatisfy` any (isInfixOf "cath (Catherine): admin")
    -- the changes of the group after that are on the second device: a role, the description of the group
    d1 `send` "/mr club cath member"
    role1 <- skipSubscribed d1 >> skipSubscribed d1
    role1 `shouldContain` "#club: you changed the role of cath to member"
    roleCath <- getTermLine cath
    roleCath `shouldContain` "from admin to member"
    withCCTransaction d2 (\db -> DB.query_ db "SELECT m.member_role FROM group_members m JOIN groups g ON g.group_id = m.group_id WHERE g.local_display_name = 'club' AND m.local_display_name = 'cath'")
      `shouldEventuallyReturn` [Only ("member" :: String)]
    d1 `send` "/gp club club The club"
    name1 <- skipSubscribed d1 >> skipSubscribed d1
    name1 `shouldContain` "description changed to: The club"
    _ <- getTermLine cath
    _ <- getTermLine cath
    d2 <##~ "description changed to: The club"
    -- and the change that a member makes: the member leaves the group
    cath ##> "/l club"
    _ <- getTermLine cath
    _ <- getTermLine cath
    left1 <- skipSubscribed d1
    left1 `shouldContain` "#club: cath left the group"
    withCCTransaction d2 (\db -> DB.query_ db "SELECT m.member_status FROM group_members m JOIN groups g ON g.group_id = m.group_id WHERE g.local_display_name = 'club' AND m.local_display_name = 'cath'")
      `shouldEventuallyReturn` [Only ("left" :: String)]
    -- with the record of it in the conversation
    withCCTransaction d2 (\db -> DB.query_ db "SELECT COUNT(*) > 0 FROM chat_items i JOIN groups g ON g.group_id = i.group_id WHERE g.local_display_name = 'club' AND i.item_content_tag = 'rcvGroupEvent'")
      `shouldEventuallyReturn` [Only (1 :: Int)]
    -- the second device sees what the first device sends and receives
    d1 #>~ "@cath hi"
    cath <# "alice> hi"
    d2 <#~ "@cath hi"
    -- the receipt of the contact is shown on both devices
    received d1 "hi"
    received d2 "hi"
    cath #> "@alice hey"
    d1 <#~ "cath> hey"
    d2 <#~ "cath> hey"
    -- the messages that the user reads on one device are read on the other device
    -- (the client of the test reads a message when it shows it, unless the contact is muted: the contact is muted
    -- on the second device and with that on the first device, and the user reads the message on the first device)
    d2 ##> "/mute @cath"
    d2 <##~ "ok"
    d1 <##~ "the chats changed on another device"
    cath #> "@alice read it"
    d1 <#~ "cath> read it <muted>"
    d2 <#~ "cath> read it <muted>"
    readDirect d2 "read it" `shouldReturn` [Only ("rcv_new" :: String)]
    d1 ##> "/_read chat @2"
    d1 <##~ "ok"
    readDirect d2 "read it" `shouldEventuallyReturn` [Only ("rcv_read" :: String)]
    d2 ##> "/unmute @cath"
    d2 <##~ "ok"
    d1 <##~ "the chats changed on another device"
    -- an answer to a message is shown as an answer on the second device
    d1 `send` "> @cath (hey) hey to you"
    d1 <#~ "@cath > hey"
    d1 <##~ "      hey to you"
    cath <# "alice> > hey"
    cath <## "      hey to you"
    d2 <#~ "@cath > hey"
    d2 <##~ "      hey to you"
    -- a private note is given to the second device
    createCCNoteFolder d1
    d1 `send` "/* a note"
    d1 <#~ "* a note"
    d2 <#~ "* a note"
    -- the second device takes the conversation and continues it
    d2 ##> "/device take @cath"
    d2 <##~ "ok"
    d2 <##~ "cath: this device has the conversation now"
    d1 <##~ "cath: another device of yours has the conversation now"
    d2 #>~ "@cath hello from the second device"
    cath <# "alice> hello from the second device"
    d1 <#~ "@cath hello from the second device"
    cath #> "@alice hello"
    d2 <##~ "cath: quantum resistant end-to-end encryption enabled"
    d2 <#~ "cath> hello"
    d1 <#~ "cath> hello"
    -- the first device takes it back by sending
    d1 `send` "@cath back on the first device"
    d1 <##~ "cath: this device has the conversation now"
    d1 <#~ "@cath back on the first device"
    d2 <##~ "cath: another device of yours has the conversation now"
    cath <# "alice> back on the first device"
    d2 <#~ "@cath back on the first device"
    cath #> "@alice good"
    d1 <#~ "cath> good"
    d2 <#~ "cath> good"
    -- a text message waits when the other device does not give the conversation in time
    -- (no waiting at all here), and it is sent when this device gets the conversation
    d2 ##> "/_device wait 0"
    d2 <##~ "ok"
    d2 `send` "@cath it waited"
    d2 <#~ "@cath it waited"
    d2 <##~ "cath: this device has the conversation now"
    d2 <##~ "message deleted"
    d2 <#~ "@cath it waited"
    -- the other device shows the message while it waits (Kacper's item 1 of 2026-12-18), and removes that copy
    -- when the message is sent; the copy can come before or after the conversation moves
    cath <# "alice> it waited"
    d1Lines <- replicateM 4 (skipSubscribed d1)
    sort (map (\l -> fromMaybe l $ dropTime_ l) d1Lines) `shouldBe` sort ["@cath it waited", "cath: another device of yours has the conversation now", "@cath it waited", "message deleted"]
    -- the copy before the sent message, its removal after it
    filter (/= "cath: another device of yours has the conversation now") (map (\l -> fromMaybe l $ dropTime_ l) d1Lines) `shouldBe` ["@cath it waited", "@cath it waited", "message deleted"]
    d2 ##> "/_device wait 150"
    d2 <##~ "ok"
    -- an edit, a reaction and a deletion are shown on the other device too
    d2 ##> "! @cath it waited (edited)"
    d2 <#~ "@cath [edited] it waited (edited)"
    cath <# "alice> [edited] it waited (edited)"
    d1 <#~ "@cath [edited] it waited (edited)"
    cath ##> "+1 alice it waited"
    cath <## "added 👍"
    d2 <#~ "cath> >> it waited (edited)"
    d2 <##~ "    + 👍"
    d1 <#~ "cath> >> it waited (edited)"
    d1 <##~ "    + 👍"
    d2 ##> "\\ @cath it waited"
    d2 <##~ "message marked deleted"
    cath <# "alice> [marked deleted] it waited (edited)"
    d1 <##~ "message marked deleted"
    -- disappearing messages that the user set for the contact on one device are set on the other device,
    -- and a message disappears on both
    d2 ##> "/set disappear @cath yes 2"
    d2 <##~ "you updated preferences for cath:"
    d2 <##~ "Disappearing messages: enabled (you allow: yes (2 sec), contact allows: yes)"
    cath <## "alice updated preferences for you:"
    cath <## "Disappearing messages: enabled (you allow: yes (2 sec), contact allows: yes (2 sec))"
    threadDelay 1000000
    d1 `send` "@cath gone soon"
    d1 <##~ "cath: this device has the conversation now"
    d1 <#~ "@cath gone soon"
    d2 <##~ "cath: another device of yours has the conversation now"
    cath <# "alice> gone soon"
    d2 <#~ "@cath gone soon"
    threadDelay 4000000
    d1 <##~ "timed message deleted: gone soon"
    d2 <##~ "timed message deleted: gone soon"
    cath <## "timed message deleted: gone soon"
    -- the lists of chats that the user makes on one device are on the other device
    d1 ##> "/_create tag {\"text\": \"friends\"}"
    _ <- skipSubscribed d1
    d2 <##~ "the lists of chats changed on another device: friends"
    d1 ##> "/_tags @2 1"
    d1 <##~ "chat tags updated"
    d2 <##~ "the lists of chats changed on another device: friends"
    withCCTransaction d2 (\db -> DB.query_ db "SELECT c.local_display_name FROM chat_tags_chats t JOIN contacts c ON c.contact_id = t.contact_id JOIN chat_tags g ON g.chat_tag_id = t.chat_tag_id WHERE g.chat_tag_text = 'friends'")
      `shouldReturn` [Only ("cath" :: String)]
    -- the information of the contact is shown on the device that does not have the conversation
    d2 ##> "/info cath"
    info2 <- skipSubscribed d2
    info2 `shouldContain` "contact ID:"
    quiet d2
    -- Only the main device of a profile removes a device (E9m): the second device does not remove the first one,
    -- the main device.
    d2 `send` "/device remove 1"
    until' d2 "bad chat command: remove devices on the main device of the profile"
    quiet d1
    quiet d2
    -- The first device makes the second device the main device. Then
    -- the second device removes the first device from the profile: it takes the conversation and the groups first
    d1 `send` "/device main 1"
    until' d1 "device 1 is the main device of the profile"
    until' d2 "this device is the main device of the profile"
    quiet d1
    quiet d2
    d2 `send` "/device remove 1"
    until' d2 "removed, its conversations are on this device"
    until' d1 "the other device removed this device from the profile"
    quiet d1
    quiet d2
    d1 ##> "/devices"
    d1 <##~ "no other devices"
    d2 ##> "/devices"
    d2 <##~ "no other devices"
    d2 #>~ "@cath alone"
    cath <# "alice> alone"
    -- the message disappears as the user set it above: before the other profile is used, its line can come later
    threadDelay 3000000
    d2 <##~ "timed message deleted: alone"
    cath <## "timed message deleted: alone"
    d2 ##> "/user bob"
    showActiveUser d2 "bob (Bob)"
    -- the profile that the second device got is deleted there (the data of this device only):
    -- the other profile of that device sends and receives as before
    d2 ##> "/_delete user 2 del_smp=off"
    d2 <##~ "ok"
    threadDelay 1000000
    connectUsers d2 cath
    d2 <##> cath
  where
    -- takes the lines until the line with the text
    until' cc text = getTermLine cc >>= \l -> if text `isInfixOf` l then pure () else until' cc text
    -- takes the lines that come in a second
    quiet cc = timeout 1000000 (getTermLine cc) >>= mapM_ (\_ -> quiet cc)
    readDirect cc text = withCCTransaction cc $ \db -> DB.query db "SELECT item_status FROM chat_items WHERE item_text = ? AND item_sent = 0" (Only (text :: String))
    received cc text =
      withCCTransaction cc (\db -> DB.query db "SELECT item_status FROM chat_items WHERE item_text = ? AND item_sent = 1" (Only (text :: String)))
        `shouldEventuallyReturn` [Only ("snd_rcvd ok complete" :: String)]
    connected d = do
      line <- getTermLine d
      line `shouldContain` "connected, compare this code with the code on the other device:"
      code <- getTermLine d
      instruction <- getTermLine d
      instruction `shouldContain` "if they are the same, confirm on both devices: /device verify 1 <code>"
      pure code

-- An image that one device sends to the contact, and an image that the contact sends, are on the other device:
-- the message with its preview (too long for a device message unless it is compressed) and the file.
-- The profile of alice is on the devices 1 and 2, the profile of dan is on the devices 2 and 3: the first device
-- gets nothing of dan, the third device gets nothing of alice, and the second device has each pairing in its profile.
testTwoProfiles :: HasCallStack => TestParams -> IO ()
testTwoProfiles =
  testChat4 aliceProfile bobProfile danProfile cathProfile $ \d1 d2 d3 cath -> do
    connectUsers d1 cath
    connectUsers d3 cath
    pair d1 d2 "1" "1"
    quiet d1 >> quiet d2
    pair d3 d2 "1" "2"
    quiet d3 >> quiet d2
    withCCTransaction d1 (\db -> DB.query_ db "SELECT COUNT(*) FROM devices") `shouldReturn` [Only (1 :: Int)]
    withCCTransaction d3 (\db -> DB.query_ db "SELECT COUNT(*) FROM devices") `shouldReturn` [Only (1 :: Int)]
    withCCTransaction d2 (\db -> DB.query_ db "SELECT COUNT(DISTINCT user_id), COUNT(*) FROM devices") `shouldReturn` [(2 :: Int, 2 :: Int)]
    -- each profile of the second device has its device only
    cmd d2 "/user alice"
    showActiveUser d2 "alice (Alice)"
    cmd d2 "/devices"
    devicesA <- collect d2
    length devicesA `shouldBe` 1
    head devicesA `shouldContain` "device 1"
    -- and a command of the profile cannot name the device of the other profile
    cmd d2 "/device remove 2"
    d2 <##~ "bad chat command: no device 2 in this profile"
    cmd d2 "/user dan"
    showActiveUser d2 "dan (Daniel)"
    cmd d2 "/devices"
    devicesD <- collect d2
    length devicesD `shouldBe` 1
    head devicesD `shouldContain` "device 2"
    cmd d2 "/device remove 1"
    d2 <##~ "bad chat command: no device 1 in this profile"
    -- a message of alice is on the second device in her profile, and not on the third device
    d1 #>~ "@cath from alice"
    cath <# "alice> from alice"
    fromAlice <- skipSubscribed d2
    fromAlice `shouldContain` "[user: alice]"
    fromAlice `shouldContain` "@cath from alice"
    none d3
    -- a message of dan is on the second device, and not on the first device
    d3 #>~ "@cath from dan"
    cath <# "dan> from dan"
    fromDan <- skipSubscribed d2
    fromDan `shouldContain` "@cath from dan"
    fromDan `shouldNotContain` "[user: alice]"
    none d1
    -- the second device takes the conversation of dan from the third device: the first device is not asked
    d2 `send` "@cath dan on the second device"
    cath <# "dan> dan on the second device"
    until' d3 "@cath dan on the second device"
    none d1
    quiet d2
    withCCTransaction d1 (\db -> DB.query_ db "SELECT COUNT(*) FROM chat_items WHERE item_text LIKE '%dan%'") `shouldReturn` [Only (0 :: Int)]
    withCCTransaction d3 (\db -> DB.query_ db "SELECT COUNT(*) FROM chat_items WHERE item_text LIKE '%alice%'") `shouldReturn` [Only (0 :: Int)]
    -- Only the main device of a profile removes a device (E9m): the second device does not remove the third
    -- device, the main device of the profile of dan.
    cmd d2 "/device remove 2"
    d2 <##~ "bad chat command: remove devices on the main device of the profile"
    quiet d2 >> quiet d3
    -- the third device removes the second device from the profile of dan: the pairing of the profile of alice stays
    cmd d3 "/device remove 1"
    until' d3 "removed, its conversations are on this device"
    until' d2 "the other device removed this device from the profile"
    quiet d2 >> quiet d3
    none d1
    withCCTransaction d1 (\db -> DB.query_ db "SELECT COUNT(*) FROM devices") `shouldReturn` [Only (1 :: Int)]
    withCCTransaction d2 (\db -> DB.query_ db "SELECT COUNT(*) FROM devices") `shouldReturn` [Only (1 :: Int)]
    d1 #>~ "@cath still two"
    cath <# "alice> still two"
    still <- skipSubscribed d2
    still `shouldContain` "@cath still two"
    quiet d1 >> quiet d2 >> quiet d3
  where
    cmd cc s = cc `send` s >> (cc <##~ s)
    until' cc text = getTermLine cc >>= \l -> if text `isInfixOf` l then pure () else until' cc text
    quiet cc = timeout 1500000 (getTermLine cc) >>= mapM_ (\_ -> quiet cc)
    collect cc = timeout 1500000 (getTermLine cc) >>= maybe (pure []) (\l -> (l :) <$> collect cc)
    -- no line in two seconds, but the lines about subscriptions
    none cc = filter (not . isInfixOf "subscribed ") <$> collect cc >>= (`shouldBe` [])
    codeOf cc = until' cc "compare this code with the code on the other device:" >> getTermLine cc
    pair from to idFrom idTo = do
      cmd from "/device mode on"
      from <##~ "other devices are allowed for this profile"
      cmd from "/device add"
      from <##~ "open this invitation link on your other device:"
      from <##~ ""
      link <- getTermLine from
      cmd to ("/device connect " <> link)
      (code1, code2) <- concurrently (codeOf from) (codeOf to)
      code1 `shouldBe` code2
      from `send` ("/device verify " <> idFrom <> " " <> code1)
      until' from "confirmed on this device"
      to `send` ("/device verify " <> idTo <> " " <> code2)
      until' from "contact(s) sent to the device"
      until' to "contact(s) received from the device"

-- What the user does with a conversation on one device is done on the other device: the security code, the alias,
-- the time to keep the messages, a message deleted on the device, the conversation cleared, the contact deleted.
-- When the profile is not active on the other device, it is done when the profile becomes active.
testDeviceChatActions :: HasCallStack => TestParams -> IO ()
testDeviceChatActions =
  testChat3 aliceProfile bobProfile cathProfile $ \d1 d2 cath -> do
    connectUsers d1 cath
    d1 <##> cath
    pair d1 d2 "1" "1"
    quiet d1 >> quiet d2
    cmd d2 "/user alice"
    showActiveUser d2 "alice (Alice)"
    let changed2 = until' d2 "the chats changed on another device"
        contact2 q = withCCTransaction d2 (\db -> DB.query_ db q)
    -- the security code
    cmd d1 "/code cath"
    code <- getTermLine d1
    cmd d1 ("/verify cath " <> code)
    d1 <##~ "connection verified"
    changed2
    contact2 "SELECT COUNT(*) FROM connections WHERE contact_id IS NOT NULL AND security_code IS NOT NULL" `shouldReturn` [Only (1 :: Int)]
    -- the alias
    cmd d1 "/_set alias @2 friend"
    _ <- getTermLine d1
    changed2
    contact2 "SELECT p.local_alias FROM contacts c JOIN contact_profiles p ON p.contact_profile_id = c.contact_profile_id WHERE c.local_display_name = 'cath'" `shouldReturn` [Only ("friend" :: String)]
    -- the time to keep the messages of the conversation
    cmd d1 "/ttl @cath day"
    _ <- getTermLine d1
    changed2
    contact2 "SELECT chat_item_ttl FROM contacts WHERE local_display_name = 'cath'" `shouldReturn` [Only (Just 86400 :: Maybe Int)]
    -- notifications and receipts of the conversation
    cmd d1 "/mute @cath"
    d1 <##~ "ok"
    changed2
    contact2 "SELECT enable_ntfs FROM contacts WHERE local_display_name = 'cath'" `shouldReturn` [Only (Just 0 :: Maybe Int)]
    cmd d1 "/unmute @cath"
    d1 <##~ "ok"
    changed2
    -- a message that the user deletes on the device only
    d1 #>~ "@cath to delete"
    cath <# "alice> to delete"
    d2 <#~ "@cath to delete"
    itemId' <- lastItemId d1
    cmd d1 ("/_delete item @2 " <> itemId' <> " internal")
    d1 <##~ "message deleted"
    changed2
    contact2 "SELECT COUNT(*) FROM chat_items WHERE item_text = 'to delete'" `shouldReturn` [Only (0 :: Int)]
    -- the conversation cleared
    cmd d1 "/clear cath"
    d1 <##~ "cath: all messages are removed locally ONLY"
    changed2
    contact2 "SELECT COUNT(*) FROM chat_items WHERE contact_id IS NOT NULL" `shouldReturn` [Only (0 :: Int)]
    -- while another profile is active on the second device, the change waits there
    cmd d2 "/user bob"
    showActiveUser d2 "bob (Bob)"
    cmd d1 "/_set alias @2 pal"
    _ <- getTermLine d1
    threadDelay 2000000
    contact2 "SELECT p.local_alias FROM contacts c JOIN contact_profiles p ON p.contact_profile_id = c.contact_profile_id WHERE c.local_display_name = 'cath'" `shouldReturn` [Only ("friend" :: String)]
    cmd d2 "/user alice"
    showActiveUser d2 "alice (Alice)"
    changed2
    contact2 "SELECT p.local_alias FROM contacts c JOIN contact_profiles p ON p.contact_profile_id = c.contact_profile_id WHERE c.local_display_name = 'cath'" `shouldReturn` [Only ("pal" :: String)]
    -- the contact deleted on the device that does not have the conversation: the device that has it tells the contact
    cmd d2 "/d cath"
    d2 <##~ "cath: contact is deleted"
    until' d1 "the chats changed on another device"
    cath <## "alice (Alice) deleted contact with you"
    withCCTransaction d1 (\db -> DB.query_ db "SELECT COUNT(*) FROM contacts WHERE local_display_name = 'cath'") `shouldReturn` [Only (0 :: Int)]
    quiet d1 >> quiet d2
  where
    cmd cc s = cc `send` s >> (cc <##~ s)
    until' cc text = getTermLine cc >>= \l -> if text `isInfixOf` l then pure () else until' cc text
    quiet cc = timeout 1500000 (getTermLine cc) >>= mapM_ (\_ -> quiet cc)
    collect cc = timeout 1500000 (getTermLine cc) >>= maybe (pure []) (\l -> (l :) <$> collect cc)
    -- no line in two seconds, but the lines about subscriptions
    none cc = filter (not . isInfixOf "subscribed ") <$> collect cc >>= (`shouldBe` [])
    codeOf cc = until' cc "compare this code with the code on the other device:" >> getTermLine cc
    pair from to idFrom idTo = do
      cmd from "/device mode on"
      from <##~ "other devices are allowed for this profile"
      cmd from "/device add"
      from <##~ "open this invitation link on your other device:"
      from <##~ ""
      link <- getTermLine from
      cmd to ("/device connect " <> link)
      (code1, code2) <- concurrently (codeOf from) (codeOf to)
      code1 `shouldBe` code2
      from `send` ("/device verify " <> idFrom <> " " <> code1)
      until' from "confirmed on this device"
      to `send` ("/device verify " <> idTo <> " " <> code2)
      until' from "contact(s) sent to the device"
      until' to "contact(s) received from the device"

-- The new device gets the conversation as the device that has the profile shows it: the receipts of the messages
-- that the user sent, the messages that the user read as read (and the later ones as unread), and the contact as
-- verified (Kacper's build of 2026-12-22: none of them were copied).
testDeviceCopyState :: HasCallStack => TestParams -> IO ()
testDeviceCopyState =
  -- the clients of the test do not read the messages when they show them, as the apps do not
  testChatOpts3 testOpts {markRead = False} aliceProfile bobProfile cathProfile $ \d1 d2 cath -> do
    connectUsers d1 cath
    d1 #>~ "@cath sent before"
    cath <# "alice> sent before"
    sentStatus d1 "sent before" `shouldEventuallyReturn` [Only ("snd_rcvd ok complete" :: String)]
    cath #> "@alice read before"
    d1 <#~ "cath> read before"
    d1 ##> "/_read chat @2"
    d1 <##~ "ok"
    rcvStatus d1 "read before" `shouldEventuallyReturn` [Only ("rcv_read" :: String)]
    -- the time of the router has whole seconds: the next message has the same time as the read one (E9r2; the time
    -- is set, so that it does not depend on when the second ends)
    cath #> "@alice unread before"
    d1 <#~ "cath> unread before"
    rcvStatus d1 "unread before" `shouldReturn` [Only ("rcv_new" :: String)]
    sameTime d1 "read before" "unread before"
    -- check 1
    itemTimes d1 "read before" "unread before" `shouldReturn` [Only True]
    cmd d1 "/code cath"
    code <- getTermLine d1
    cmd d1 ("/verify cath " <> code)
    d1 <##~ "connection verified"
    pair d1 d2 "1" "1"
    quiet d1 >> quiet d2
    sentStatus d2 "sent before" `shouldEventuallyReturn` [Only ("snd_rcvd ok complete" :: String)]
    -- check 2
    rcvStatus d2 "read before" `shouldEventuallyReturn` [Only ("rcv_read" :: String)]
    -- check 3: the message of the same second that the user did not read is not read on the new device
    rcvStatus d2 "unread before" `shouldReturn` [Only ("rcv_new" :: String)]
    withCCTransaction d2 (\db -> DB.query_ db "SELECT security_code FROM connections WHERE contact_id IS NOT NULL AND security_code IS NOT NULL")
      `shouldReturn` [Only code]
    -- the same for the reads that the devices give each other: two messages of one second, the user reads the
    -- first one on the first device
    cath #> "@alice first live"
    cath #> "@alice second live"
    -- the first device has the profile active, the second device (bob's) shows it as another user
    d1 <#~ "cath> first live"
    d1 <#~ "cath> second live"
    asAlice d2 "cath> first live"
    asAlice d2 "cath> second live"
    rcvStatus d1 "second live" `shouldEventuallyReturn` [Only ("rcv_new" :: String)]
    rcvStatus d2 "second live" `shouldEventuallyReturn` [Only ("rcv_new" :: String)]
    rcvStatus d2 "first live" `shouldReturn` [Only ("rcv_new" :: String)]
    sameTime d1 "first live" "second live"
    sameTime d2 "first live" "second live"
    -- check 4
    itemTimes d2 "first live" "second live" `shouldReturn` [Only True]
    [Only firstId] <- withCCTransaction d1 $ \db -> DB.query db "SELECT chat_item_id FROM chat_items WHERE item_text = ? AND item_sent = 0" (Only ("first live" :: String))
    let readCmd = "/_read chat items @2 " <> show (firstId :: Int)
    cmd d1 readCmd
    d1 <##~ "items read for chat"
    rcvStatus d1 "second live" `shouldReturn` [Only ("rcv_new" :: String)]
    -- check 5
    rcvStatus d2 "first live" `shouldEventuallyReturn` [Only ("rcv_read" :: String)]
    -- check 6: the message of the same second that the user did not read stays unread on the other device
    rcvStatus d2 "second live" `shouldReturn` [Only ("rcv_new" :: String)]
  where
    -- the line of a message of the profile alice on a device where another profile is active
    asAlice cc line = skipSubscribed cc >>= \l -> (take 14 l, dropTime_ (drop 14 l)) `shouldBe` ("[user: alice] ", Just line)
    -- gives the second message the time of the first one
    sameTime cc textA textB =
      withCCTransaction cc $ \db -> DB.execute db "UPDATE chat_items SET item_ts = (SELECT item_ts FROM chat_items WHERE item_text = ? AND item_sent = 0) WHERE item_text = ? AND item_sent = 0" (textA :: String, textB :: String)
    itemTimes cc textA textB =
      withCCTransaction cc $ \db -> DB.query db "SELECT a.item_ts = b.item_ts FROM chat_items a, chat_items b WHERE a.item_text = ? AND b.item_text = ? AND a.item_sent = 0 AND b.item_sent = 0" (textA :: String, textB :: String) :: IO [Only Bool]
    cmd cc s = cc `send` s >> (cc <##~ s)
    until' cc text = getTermLine cc >>= \l -> if text `isInfixOf` l then pure () else until' cc text
    quiet cc = timeout 1500000 (getTermLine cc) >>= mapM_ (\_ -> quiet cc)
    status sent cc text = withCCTransaction cc $ \db -> DB.query db "SELECT item_status FROM chat_items WHERE item_text = ? AND item_sent = ?" (text :: String, sent :: Int)
    sentStatus = status 1
    rcvStatus = status 0
    codeOf cc = until' cc "compare this code with the code on the other device:" >> getTermLine cc
    pair from to idFrom idTo = do
      cmd from "/device mode on"
      from <##~ "other devices are allowed for this profile"
      cmd from "/device add"
      from <##~ "open this invitation link on your other device:"
      from <##~ ""
      link <- getTermLine from
      cmd to ("/device connect " <> link)
      (code1, code2) <- concurrently (codeOf from) (codeOf to)
      code1 `shouldBe` code2
      from `send` ("/device verify " <> idFrom <> " " <> code1)
      until' from "confirmed on this device"
      to `send` ("/device verify " <> idTo <> " " <> code2)
      until' from "contact(s) sent to the device"
      until' to "contact(s) received from the device"

-- E9v2: the security code of a group member that the user verified: the new device gets it with the group (and
-- the time of the verification), and a verification or its removal on one device is done on the other device; only
-- for that member of that group, never for another member or for the contact of the member.
testDeviceMemberCode :: HasCallStack => TestParams -> IO ()
testDeviceMemberCode =
  testChat4 aliceProfile bobProfile cathProfile danProfile $ \d1 d2 cath dan -> do
    createGroup3 "team" d1 cath dan
    cmd d1 "/code #team cath"
    cathCode <- getTermLine d1
    cmd d1 ("/verify #team cath " <> cathCode)
    d1 <##~ "connection verified"
    pair d1 d2 "1" "1"
    quiet d1 >> quiet d2
    cath1 <- memberCode d1 "cath"
    -- check 1: the copy has the code of the member that was verified before, with the time of its verification
    memberCode d2 "cath" `shouldEventuallyReturn` cath1
    map fst cath1 `shouldBe` [Just cathCode]
    -- check 2: the other member is not verified on the new device
    memberCode d2 "dan" `shouldReturn` [(Nothing, Nothing)]
    cmd d2 "/user alice"
    showActiveUser d2 "alice (Alice)"
    let changed2 = until' d2 "the chats changed on another device"
    -- a verification on the first device
    cmd d1 "/code #team dan"
    danCode <- getTermLine d1
    cmd d1 ("/verify #team dan " <> danCode)
    d1 <##~ "connection verified"
    changed2
    -- check 3: the second device has the code of the member, with a time of the verification
    dan2 <- memberCode d2 "dan"
    map fst dan2 `shouldBe` [Just danCode]
    map (isJust . snd) dan2 `shouldBe` [True]
    -- check 4: only of that member: the other member keeps its code, and no contact connection got one
    memberCode d2 "cath" `shouldReturn` cath1
    contactCodes d2 `shouldReturn` [Only 0]
    -- the verification removed on the first device
    cmd d1 "/verify #team dan"
    _ <- getTermLine d1
    changed2
    -- check 5: it is removed on the second device, for that member only
    memberCode d2 "dan" `shouldReturn` [(Nothing, Nothing)]
    memberCode d2 "cath" `shouldReturn` cath1
  where
    cmd cc s = cc `send` s >> (cc <##~ s)
    until' cc text = getTermLine cc >>= \l -> if text `isInfixOf` l then pure () else until' cc text
    quiet cc = timeout 1500000 (getTermLine cc) >>= mapM_ (\_ -> quiet cc)
    memberCode :: TestCC -> String -> IO [(Maybe String, Maybe String)]
    memberCode cc memberName =
      withCCTransaction cc $ \db ->
        DB.query
          db
          "SELECT c.security_code, c.security_code_verified_at FROM connections c JOIN group_members m ON m.group_member_id = c.group_member_id WHERE c.conn_type = 'member' AND m.member_category != 'user' AND m.local_display_name = ?"
          (Only memberName)
    contactCodes :: TestCC -> IO [Only Int]
    contactCodes cc = withCCTransaction cc (\db -> DB.query_ db "SELECT COUNT(*) FROM connections WHERE contact_id IS NOT NULL AND security_code IS NOT NULL")
    codeOf cc = until' cc "compare this code with the code on the other device:" >> getTermLine cc
    pair from to idFrom idTo = do
      cmd from "/device mode on"
      from <##~ "other devices are allowed for this profile"
      cmd from "/device add"
      from <##~ "open this invitation link on your other device:"
      from <##~ ""
      link <- getTermLine from
      cmd to ("/device connect " <> link)
      (code1, code2) <- concurrently (codeOf from) (codeOf to)
      code1 `shouldBe` code2
      from `send` ("/device verify " <> idFrom <> " " <> code1)
      until' from "confirmed on this device"
      to `send` ("/device verify " <> idTo <> " " <> code2)
      until' from "contact(s) sent to the device"
      until' to "contact(s) received from the device"

testDeviceFiles :: HasCallStack => TestParams -> IO ()
testDeviceFiles =
  testChat3 aliceProfile bobProfile cathProfile $ \d1 d2 cath -> withXFTPServer d1 $ do
    connectUsers d1 cath
    createGroup2' "team" d1 (cath, GRAdmin) False
    d1 ##> "/device mode on"
    d1 <##~ "other devices are allowed for this profile"
    d1 ##> "/device add"
    d1 <##~ "open this invitation link on your other device:"
    d1 <##~ ""
    link <- getTermLine d1
    d1 <##~ ""
    d1 <##~ "it can be used once: /device connect <invitation_link_above>"
    d2 ##> ("/device connect " <> link)
    _ <- getTermLine d2
    (code1, code2) <- concurrently (connected d1) (connected d2)
    code1 `shouldBe` code2
    d1 ##> ("/device verify 1 " <> code1)
    _ <- getTermLine d1
    d2 ##> ("/device verify 1 " <> code2)
    -- the profile is copied
    withCCTransaction d2 (\db -> DB.query_ db "SELECT COUNT(1) FROM contacts c JOIN users u ON u.user_id = c.user_id WHERE u.local_display_name = 'alice' AND c.local_display_name = 'cath'")
      `shouldEventuallyReturn` [Only (1 :: Int)]
    withCCTransaction d2 (\db -> DB.query_ db "SELECT COUNT(1) FROM group_members m JOIN users u ON u.user_id = m.user_id WHERE u.local_display_name = 'alice' AND m.local_display_name = 'cath'")
      `shouldEventuallyReturn` [Only (1 :: Int)]
    threadDelay 2000000
    d2 `send` "/user alice"
    let files2 = "./tests/tmp/d2_files"
    createDirectoryIfMissing True files2
    d2 `send` ("/_files_folder " <> files2)
    src <- B.readFile "./tests/fixtures/test.jpg"
    -- a preview as long as the apps make
    let preview = B.unpack $ B64.encode $ B.take 9900 src
        image f = "json [{\"filePath\": \"" <> f <> "\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/jpg;base64," <> preview <> "\"}}]"
    -- the first device sends an image: the second device shows it as sent, with the file
    d1 `send` ("/_send @2 " <> image "./tests/fixtures/test.jpg")
    fileOf d2 direct True `shouldEventuallyReturn` ["snd_complete"]
    readFileOf d2 direct True `shouldReturn` src
    -- the contact sends an image: the first device has the conversation, the second device downloads the image too
    cath `send` ("/_send @2 " <> image "./tests/fixtures/test.jpg")
    fileOf d2 direct False `shouldEventuallyReturn` ["rcv_complete"]
    readFileOf d2 direct False `shouldReturn` src
    -- the same in the group
    d1 `send` ("/_send #1 " <> image "./tests/fixtures/test.jpg")
    fileOf d2 group True `shouldEventuallyReturn` ["snd_complete"]
    readFileOf d2 group True `shouldReturn` src
    cath `send` ("/_send #1 " <> image "./tests/fixtures/test.jpg")
    fileOf d2 group False `shouldEventuallyReturn` ["rcv_complete"]
    readFileOf d2 group False `shouldReturn` src
    -- the lines about the files are not compared: their order differs between runs
    mapM_ drain [d1, d2, cath]
    where
      connected d = do
        line <- getTermLine d
        line `shouldContain` "connected, compare this code with the code on the other device:"
        code <- getTermLine d
        _ <- getTermLine d
        pure code
      drain :: TestCC -> IO ()
      drain cc = timeout 2000000 (getTermLine cc) >>= mapM_ (\_ -> drain cc)
      direct = " AND i.contact_id IS NOT NULL"
      group = " AND i.group_id IS NOT NULL"
      fileOf :: TestCC -> Query -> Bool -> IO [String]
      fileOf cc inChat sent =
        map fromOnly <$> withCCTransaction cc (\db -> DB.query db ("SELECT f.ci_file_status FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_sent = ?" <> inChat) (Only sent))
      readFileOf :: TestCC -> Query -> Bool -> IO B.ByteString
      readFileOf cc inChat sent = do
        [(path, key, nonce)] <- withCCTransaction cc (\db -> DB.query db ("SELECT f.file_path, f.file_crypto_key, f.file_crypto_nonce FROM files f JOIN chat_items i ON i.chat_item_id = f.chat_item_id WHERE i.item_sent = ?" <> inChat) (Only sent))
        r <- runExceptT $ CF.readFile $ CryptoFile ("./tests/tmp/d2_files" </> path) (CFArgs <$> (key :: Maybe C.SbKey) <*> (nonce :: Maybe C.CbNonce))
        either (\e -> error $ show e) (pure . LB.toStrict) r

-- The device that has the profile is the main device. Another device gives its conversations to the main device
-- when the user says so and when the app is suspended; the user can make another device the main device.
testMainDevice :: HasCallStack => TestParams -> IO ()
testMainDevice =
  testChat3 aliceProfile bobProfile cathProfile $ \d1 d2 cath -> do
    connectUsers d1 cath
    d1 `send` "/device mode on"
    d1 `send` "/device add"
    link <- linkOf d1
    d2 `send` ("/device connect " <> link)
    (code1, code2) <- concurrently (codeOf d1) (codeOf d2)
    code1 `shouldBe` code2
    d1 `send` ("/device verify 1 " <> code1)
    d2 `send` ("/device verify 1 " <> code2)
    held d2 `shouldEventuallyReturn` [Only 0]
    mainOf d1 `shouldReturn` [Only Nothing]
    mainOf d2 `shouldEventuallyReturn` [Only (Just 1)]
    threadDelay 2000000
    d2 `send` "/user alice"
    -- the second device takes the conversation when it sends
    d2 `send` "@cath from the second"
    held d2 `shouldEventuallyReturn` [Only 1]
    held d1 `shouldEventuallyReturn` [Only 0]
    received cath "from the second"
    -- and gives it back to the main device when the user says so
    threadDelay 1000000
    mapM_ drain [d1, d2, cath]
    d2 `send` "/device give"
    expect d2 "1 connection(s) given to the main device"
    held d1 `shouldEventuallyReturn` [Only 1]
    held d2 `shouldReturn` [Only 0]
    -- the main device has nothing to give
    d1 `send` "/device give"
    expect d1 "0 connection(s) given to the main device"
    -- the same when the app of the second device is suspended
    d2 `send` "@cath again"
    held d2 `shouldEventuallyReturn` [Only 1]
    received cath "again"
    threadDelay 1000000
    d2 `send` "/_app suspend 5000000"
    held d1 `shouldEventuallyReturn` [Only 1]
    d2 `send` "/_app activate"
    threadDelay 1000000
    mapM_ drain [d1, d2, cath]
    -- the user makes the second device the main device: the first device gives its conversations to it
    d1 `send` "/device main 1"
    expect d1 "device 1 is the main device of the profile"
    mainOf d2 `shouldEventuallyReturn` [Only Nothing]
    held d2 `shouldEventuallyReturn` [Only 1]
    held d1 `shouldReturn` [Only 0]
    mapM_ drain [d1, d2, cath]
    d1 `send` "/device give"
    expect d1 "0 connection(s) given to the main device"
    -- Only the main device gives its role to another device (E9m, A5a): the first device, which is not the main
    -- device now, does not take the role back by itself
    mapM_ drain [d1, d2, cath]
    d1 `send` "/device main 0"
    expectWith d1 "this device is not the main device of the profile: the main device gives its role to another device"
    mainOf d1 `shouldReturn` [Only (Just 1)]
    -- the second device gives the role back to the first device, and gives it the conversations
    d2 `send` "/device main 1"
    expect d2 "device 1 is the main device of the profile"
    mainOf d1 `shouldEventuallyReturn` [Only Nothing]
    mainOf d2 `shouldReturn` [Only (Just 1)]
    held d1 `shouldEventuallyReturn` [Only 1]
    mapM_ drain [d1, d2, cath]
    -- the reaction of the user to a message of the contact, made on the second device, is on the first device too
    cath `send` "@alice react to this"
    received d1 "react to this"
    received d2 "react to this"
    threadDelay 1000000
    mapM_ drain [d1, d2, cath]
    react d2 "🚀"
    reactions d2 True `shouldEventuallyReturn` [Only 1]
    reactions cath False `shouldEventuallyReturn` [Only 1]
    reactions d1 True `shouldEventuallyReturn` [Only 1]
    -- and the reaction made on the first device is on the second
    react d1 "✅"
    reactions cath False `shouldEventuallyReturn` [Only 2]
    reactions d1 True `shouldEventuallyReturn` [Only 2]
    reactions d2 True `shouldEventuallyReturn` [Only 2]
    threadDelay 1000000
    mapM_ drain [d1, d2, cath]
    -- a private note, its edit and its deletion are on the other device too
    createCCNoteFolder d1
    d1 `send` "/* a note"
    notes d2 "a note" `shouldEventuallyReturn` [Only 1]
    [Only noteId] <- withCCTransaction d1 (\db -> DB.query_ db "SELECT chat_item_id FROM chat_items WHERE item_text = 'a note' AND note_folder_id IS NOT NULL") :: IO [Only Int]
    d1 `send` ("/_update item *1 " <> show noteId <> " text a better note")
    notes d2 "a better note" `shouldEventuallyReturn` [Only 1]
    notes d2 "a note" `shouldReturn` [Only 0]
    d1 `send` ("/_delete item *1 " <> show noteId <> " internal")
    notes d2 "a better note" `shouldEventuallyReturn` [Only 0]
    mapM_ drain [d1, d2, cath]
    -- The second device takes the conversation, and the user deletes the profile there with its queues at the
    -- routers: the conversation goes to the first device before that, and it works there.
    d2 `send` "@cath before leaving"
    held d2 `shouldEventuallyReturn` [Only 1]
    received cath "before leaving"
    threadDelay 1000000
    mapM_ drain [d1, d2, cath]
    d2 `send` "/user bob"
    d2 `send` "/_delete user 2 del_smp=on"
    expect d2 "ok"
    held d1 `shouldEventuallyReturn` [Only 1]
    withCCTransaction d1 (\db -> DB.query_ db "SELECT COUNT(1) FROM devices") `shouldEventuallyReturn` [Only (0 :: Int)]
    threadDelay 2000000
    mapM_ drain [d1, d2, cath]
    d1 `send` "@cath after the other device left"
    received cath "after the other device left"
    cath `send` "@alice still here"
    received d1 "still here"
    threadDelay 1000000
    mapM_ drain [d1, d2, cath]
    where
      drain :: TestCC -> IO ()
      drain cc = timeout 2000000 (getTermLine cc) >>= mapM_ (\_ -> drain cc)
      linkOf d = getTermLine d >>= \l -> if "simplex:" `isInfixOf` l || "https://" `isInfixOf` l then pure l else linkOf d
      codeOf d = do
        line <- getTermLine d
        if "compare this code with the code on the other device:" `isInfixOf` line then getTermLine d else codeOf d
      -- the line comes after the line of the command and the lines of what happened before
      expect cc line = getTermLine cc >>= \l -> if l == line then pure () else expect cc line
      expectWith cc part = getTermLine cc >>= \l -> if part `isInfixOf` l then pure () else expectWith cc part
      held :: TestCC -> IO [Only Int]
      held cc = withCCTransaction cc (\db -> DB.query_ db "SELECT COALESCE((SELECT l.held FROM device_leases l JOIN connections c ON c.agent_conn_id = l.agent_conn_id JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath'), 1)")
      -- as the app does it: the conversation and the message by their ids on this device
      react :: TestCC -> String -> IO ()
      react cc emoji = do
        [(ctId, ciId)] <- withCCTransaction cc (\db -> DB.query_ db "SELECT contact_id, chat_item_id FROM chat_items WHERE item_text = 'react to this' AND item_sent = 0") :: IO [(Int, Int)]
        cc `send` ("/_reaction @" <> show ctId <> " " <> show ciId <> " on {\"type\":\"emoji\",\"emoji\":\"" <> emoji <> "\"}")
      reactions :: TestCC -> Bool -> IO [Only Int]
      reactions cc sent = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_item_reactions WHERE reaction_sent = ?" (Only ((if sent then 1 else 0) :: Int)))
      notes :: TestCC -> String -> IO [Only Int]
      notes cc text = withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE note_folder_id IS NOT NULL AND item_text = ?" (Only text))
      mainOf :: TestCC -> IO [Only (Maybe Int)]
      mainOf cc = withCCTransaction cc (\db -> DB.query_ db "SELECT p.main_device_id FROM device_profiles p JOIN users u ON u.user_id = p.user_id WHERE u.local_display_name = 'alice'")
      received cc text =
        withCCTransaction cc (\db -> DB.query db "SELECT COUNT(1) FROM chat_items WHERE item_text = ? AND item_sent = 0" (Only (text :: String)))
          `shouldEventuallyReturn` [Only (1 :: Int)]

-- An incognito contact and an incognito group are on the other device too, with the incognito profile of the user.
testDeviceIncognito :: HasCallStack => TestParams -> IO ()
testDeviceIncognito =
  testChat3 aliceProfile bobProfile cathProfile $ \d1 d2 cath -> do
    d1 ##> "/connect incognito"
    inv <- getInvitation d1
    cath `send` ("/c " <> inv)
    withCCTransaction cath (\db -> DB.query_ db "SELECT COUNT(1) FROM connections WHERE contact_id IS NOT NULL AND conn_status = 'ready'")
      `shouldEventuallyReturn` [Only (1 :: Int)]
    threadDelay 1000000
    [Only incognitoName] <- withCCTransaction d1 (\db -> DB.query_ db "SELECT display_name FROM contact_profiles WHERE incognito = 1") :: IO [Only String]
    cath `send` "/g team"
    threadDelay 500000
    cath `send` ("/a team " <> incognitoName)
    threadDelay 1000000
    d1 `send` "/j team"
    withCCTransaction d1 (\db -> DB.query_ db "SELECT COUNT(1) FROM group_members WHERE member_category != 'user' AND member_status = 'connected'")
      `shouldEventuallyReturn` [Only (1 :: Int)]
    mapM_ drain [d1, d2, cath]
    d1 `send` "/device mode on"
    d1 `send` "/device add"
    link <- linkOf d1
    d2 `send` ("/device connect " <> link)
    (code1, code2) <- concurrently (codeOf d1) (codeOf d2)
    code1 `shouldBe` code2
    d1 `send` ("/device verify 1 " <> code1)
    d2 `send` ("/device verify 1 " <> code2)
    -- the contact and the group are copied with the incognito profile
    let d2q :: Query -> IO [Only Int]
        d2q q = withCCTransaction d2 (\db -> DB.query_ db q)
        d2s :: Query -> IO [Only String]
        d2s q = withCCTransaction d2 (\db -> DB.query_ db q)
    d2s "SELECT p.display_name FROM connections c JOIN contact_profiles p ON p.contact_profile_id = c.custom_user_profile_id JOIN contacts ct ON ct.contact_id = c.contact_id WHERE ct.local_display_name = 'cath' AND p.incognito = 1"
      `shouldEventuallyReturn` [Only incognitoName]
    d2s "SELECT p.display_name FROM group_members m JOIN contact_profiles p ON p.contact_profile_id = m.member_profile_id JOIN groups g ON g.group_id = m.group_id WHERE g.local_display_name = 'team' AND m.member_category = 'user' AND p.incognito = 1"
      `shouldEventuallyReturn` [Only incognitoName]
    threadDelay 2000000
    -- the messages of both are on the other device
    d1 `send` "@cath psst"
    d2q "SELECT COUNT(1) FROM chat_items WHERE item_text = 'psst' AND item_sent = 1 AND contact_id IS NOT NULL" `shouldEventuallyReturn` [Only 1]
    cath `send` ("@" <> incognitoName <> " who is it")
    d2q "SELECT COUNT(1) FROM chat_items WHERE item_text = 'who is it' AND item_sent = 0" `shouldEventuallyReturn` [Only 1]
    d1 `send` "#team hello"
    d2q "SELECT COUNT(1) FROM chat_items WHERE item_text = 'hello' AND item_sent = 1 AND group_id IS NOT NULL" `shouldEventuallyReturn` [Only 1]
    cath `send` "#team hi there"
    d2q "SELECT COUNT(1) FROM chat_items WHERE item_text = 'hi there' AND item_sent = 0" `shouldEventuallyReturn` [Only 1]
    -- the second device sends in the incognito conversation: the contact sees the incognito name, not the profile
    d2 `send` "/user alice"
    threadDelay 500000
    d2 `send` "@cath from the second"
    withCCTransaction cath (\db -> DB.query_ db "SELECT COUNT(1) FROM chat_items WHERE item_text = 'from the second' AND item_sent = 0")
      `shouldEventuallyReturn` [Only (1 :: Int)]
    withCCTransaction cath (\db -> DB.query_ db "SELECT COUNT(1) FROM contact_profiles WHERE display_name = 'alice'") `shouldReturn` [Only (0 :: Int)]
    mapM_ drain [d1, d2, cath]
    where
      drain :: TestCC -> IO ()
      drain cc = timeout 2000000 (getTermLine cc) >>= mapM_ (\_ -> drain cc)
      linkOf d = getTermLine d >>= \l -> if "simplex:" `isInfixOf` l || "https://" `isInfixOf` l then pure l else linkOf d
      codeOf d = do
        line <- getTermLine d
        if "compare this code with the code on the other device:" `isInfixOf` line then getTermLine d else codeOf d

-- Waits a moment for a line about subscriptions and takes it; any other line fails the test.
drainSubscribed :: HasCallStack => TestCC -> IO ()
drainSubscribed cc = timeout 1500000 (getTermLine cc) >>= mapM_ (\l -> l `shouldContain` "subscribed ") >> pure ()

-- The device that gets a connection subscribes to it: the line of it can come at any moment, or not at all.
-- | The background copy of the history (E9h) of the profile of alice ended on the device for every conversation:
-- the direct chats, the groups and the notes. In 60 seconds.
historyCopied :: HasCallStack => TestCC -> IO ()
historyCopied cc = go (60 :: Int)
  where
    go n = do
      [Only left] <- withCCTransaction cc (\db -> DB.query_ db "SELECT (SELECT COUNT(1) FROM device_history h JOIN users u ON u.user_id = h.user_id WHERE u.local_display_name = 'alice' AND h.complete = 0) + (SELECT COUNT(1) FROM device_history_chats h JOIN users u ON u.user_id = h.user_id WHERE u.local_display_name = 'alice' AND h.complete = 0)") :: IO [Only Int]
      if left == 0
        then pure ()
        else
          if n <= 0
            then expectationFailure $ "the background copy of the history did not end: " <> show left <> " conversation(s) left"
            else threadDelay 1000000 >> go (n - 1)

skipSubscribed :: HasCallStack => TestCC -> IO String
skipSubscribed cc = getTermLine cc >>= \l -> if "subscribed " `isInfixOf` l then skipSubscribed cc else pure l

(<##~) :: HasCallStack => TestCC -> String -> Expectation
cc <##~ line = skipSubscribed cc >>= (`shouldBe` line)

-- sends the message and checks its line, as (#>), after a line about subscriptions if there is one
(#>~) :: HasCallStack => TestCC -> String -> IO ()
cc #>~ cmd = cc `send` cmd >> cc <#~ cmd

(<#~) :: HasCallStack => TestCC -> String -> Expectation
cc <#~ line = skipSubscribed cc >>= \l -> dropTime l `shouldBe` line
#endif
