{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

-- | The groups of a profile as one device of the user gives them to another (floating endpoints).
--
-- A group is given as the rows of its records: the names of the columns and their values. The device that gets
-- them keeps the columns that its own tables have, makes its own local names and replaces the local ids.
-- The connections of the agent are not given: as for a contact, a device asks for them when it needs them.
module Simplex.Chat.Devices.Groups
  ( exportDeviceGroups,
    localGroupId,
    groupDeviceKey,
    importDeviceGroup,
    importDeviceGroupMember,
    exportDeviceTags,
    importDeviceTags,
  )
where

import Simplex.Chat.Devices.Types
import qualified Data.ByteString.Base64 as B64
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1)
import Simplex.Chat.Types (GroupId, GroupInfo (..), GroupMember (..), MemberId (..), User (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
#if !defined(dbPostgres)
import Control.Monad
import Data.Int (Int64)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Database.SQLite.Simple (Only (..), Query (..), SQLData (..))
import Simplex.Chat.Devices.Store (setConnHeld)
import Simplex.Chat.Store.Shared (insertedRowId, withLocalDisplayName)
import Simplex.Chat.Types (AgentConnId (..), LocalProfile (..))
#endif

-- | The id of the group that the devices of the user share: the member id of the user in the group.
groupDeviceKey :: GroupInfo -> Text
groupDeviceKey GroupInfo {membership = GroupMember {memberId = MemberId mId}} = decodeLatin1 $ B64.encode mId

#if defined(dbPostgres)
exportDeviceGroups :: DB.Connection -> User -> Maybe GroupId -> IO [(DeviceGroup, [DeviceGroupMember])]
exportDeviceGroups _ _ _ = pure []

localGroupId :: DB.Connection -> User -> Text -> IO (Maybe GroupId)
localGroupId _ _ _ = pure Nothing

importDeviceGroup :: DB.Connection -> User -> DeviceGroup -> IO (Maybe GroupId)
importDeviceGroup _ _ _ = pure Nothing

importDeviceGroupMember :: DB.Connection -> User -> DeviceGroupMember -> IO Bool
importDeviceGroupMember _ _ _ = pure False

exportDeviceTags :: DB.Connection -> User -> IO [DeviceTag]
exportDeviceTags _ _ = pure []

importDeviceTags :: DB.Connection -> User -> [DeviceTag] -> IO ()
importDeviceTags _ _ _ = pure ()
#else
-- | The lists of chats of the profile, in their order.
exportDeviceTags :: DB.Connection -> User -> IO [DeviceTag]
exportDeviceTags db User {userId} = do
  tags <- DB.query db "SELECT chat_tag_id, chat_tag_text, chat_tag_emoji FROM chat_tags WHERE user_id = ? ORDER BY tag_order" (Only userId)
  forM tags $ \(tagId :: Int64, tagText, tagEmoji) -> do
    tagConns <- map fromOnly <$> DB.query db "SELECT c.agent_conn_id FROM chat_tags_chats t JOIN connections c ON c.contact_id = t.contact_id WHERE t.chat_tag_id = ? AND c.user_id = ?" (tagId, userId)
    memberIds <- DB.query db "SELECT m.member_id FROM chat_tags_chats t JOIN group_members m ON m.group_id = t.group_id WHERE t.chat_tag_id = ? AND m.user_id = ? AND m.member_category = 'user'" (tagId, userId)
    pure DeviceTag {tagText, tagEmoji, tagConns, tagGroups = [decodeLatin1 $ B64.encode mId | Only (SQLBlob mId) <- memberIds]}

-- | Replaces the lists of chats of the profile with the lists that another device of the user gave.
-- A conversation that this device does not have is not in a list.
importDeviceTags :: DB.Connection -> User -> [DeviceTag] -> IO ()
importDeviceTags db user@User {userId} tags = do
  DB.execute db "DELETE FROM chat_tags_chats WHERE chat_tag_id IN (SELECT chat_tag_id FROM chat_tags WHERE user_id = ?)" (Only userId)
  DB.execute db "DELETE FROM chat_tags WHERE user_id = ?" (Only userId)
  forM_ tags $ \DeviceTag {tagText, tagEmoji, tagConns, tagGroups} -> do
    DB.execute db "INSERT INTO chat_tags (user_id, chat_tag_emoji, chat_tag_text, tag_order) VALUES (?,?,?, COALESCE((SELECT MAX(tag_order) + 1 FROM chat_tags WHERE user_id = ?), 1))" (userId, tagEmoji, tagText, userId)
    tagId <- insertedRowId db
    forM_ tagConns $ \acId -> do
      contactIds <- DB.query db "SELECT contact_id FROM connections WHERE user_id = ? AND agent_conn_id = ? AND contact_id IS NOT NULL" (userId, acId)
      forM_ contactIds $ \(Only (contactId :: Int64)) -> DB.execute db "INSERT INTO chat_tags_chats (contact_id, chat_tag_id) VALUES (?,?)" (contactId, tagId)
    forM_ tagGroups $ \key ->
      localGroupId db user key >>= mapM_ (\groupId -> DB.execute db "INSERT INTO chat_tags_chats (group_id, chat_tag_id) VALUES (?,?)" (groupId, tagId))

toVal :: SQLData -> RowVal
toVal = \case
  SQLNull -> RVNull
  SQLInteger n -> RVInt n
  SQLFloat d -> RVReal d
  SQLText t -> RVText t
  SQLBlob b -> RVBlob b

fromVal :: RowVal -> SQLData
fromVal = \case
  RVNull -> SQLNull
  RVInt n -> SQLInteger n
  RVReal d -> SQLFloat d
  RVText t -> SQLText t
  RVBlob b -> SQLBlob b

-- The names of the tables and of the columns are from this code and from the schema of this database, never from a message.
tableColumns :: DB.Connection -> Text -> IO [Text]
tableColumns db table = do
  rows <- DB.query_ db (Query $ "PRAGMA table_info(" <> table <> ")") :: IO [[SQLData]]
  pure [name | (_ : SQLText name : _) <- rows]

selectRows :: DB.Connection -> Text -> Text -> [SQLData] -> IO [Row]
selectRows db table cond params = do
  cols <- tableColumns db table
  rows <- DB.query db (Query $ "SELECT " <> T.intercalate ", " cols <> " FROM " <> table <> " WHERE " <> cond) params :: IO [[SQLData]]
  pure $ map (M.fromList . zip cols . map toVal) rows

-- | Sets the columns of the row that this table has, without the given ones, in the record with this id.
updateRow :: DB.Connection -> Text -> Text -> Int64 -> [Text] -> Row -> IO ()
updateRow db table idCol rowId except row = do
  cols <- tableColumns db table
  let kvs = [(c, fromVal v) | c <- cols, c /= idCol, c `notElem` except, Just v <- [M.lookup c row]]
  unless (null kvs) $
    DB.execute db (Query $ "UPDATE " <> table <> " SET " <> T.intercalate ", " (map ((<> " = ?") . fst) kvs) <> " WHERE " <> idCol <> " = ?") (map snd kvs <> [SQLInteger rowId])

-- A picture that was too large for the message is not in the row (it is marked so): the picture that this
-- device has stays. A row without a picture and without the mark removes the picture.
withoutNoImage :: Row -> Row
withoutNoImage row = case M.lookup "image_omitted" row of
  Just _ -> M.delete "image" row
  Nothing -> row

-- | Inserts the columns of the row that this table has; the other columns of the table get their defaults.
insertRow :: DB.Connection -> Text -> Row -> IO Int64
insertRow db table row = do
  cols <- tableColumns db table
  let kvs = [(c, fromVal v) | c <- cols, Just v <- [M.lookup c row]]
      names = T.intercalate ", " $ map fst kvs
      marks = T.intercalate ", " $ map (const "?") kvs
  DB.execute db (Query $ "INSERT INTO " <> table <> " (" <> names <> ") VALUES (" <> marks <> ")") (map snd kvs)
  insertedRowId db

int :: Row -> Text -> Maybe Int64
int row k = case M.lookup k row of
  Just (RVInt n) -> Just n
  _ -> Nothing

text :: Row -> Text -> Text
text row k = case M.lookup k row of
  Just (RVText t) -> t
  _ -> ""

set :: Text -> RowVal -> Row -> Row
set = M.insert

nulls :: [Text] -> Row -> Row
nulls ks row = foldr (`M.insert` RVNull) row ks

-- A profile picture that would not fit a message between the devices is not given.
withoutLargeImage :: Row -> Row
withoutLargeImage row = case M.lookup "image" row of
  Just (RVText img) | T.length img > 6000 -> M.insert "image_omitted" (RVInt 1) $ M.insert "image" RVNull row
  _ -> row

-- | The groups of the profile where the user is a member with the main profile, each with its members.
-- (or one of them).
exportDeviceGroups :: DB.Connection -> User -> Maybe GroupId -> IO [(DeviceGroup, [DeviceGroupMember])]
exportDeviceGroups db User {userId} groupId_ = do
  groups <- case groupId_ of
    Nothing -> selectRows db "groups" "user_id = ?" [SQLInteger userId]
    Just gId -> selectRows db "groups" "user_id = ? AND group_id = ?" [SQLInteger userId, SQLInteger gId]
  fmap concat . forM groups $ \g -> case (int g "group_id", int g "group_profile_id") of
    (Just gId, Just pId) -> do
      profiles <- selectRows db "group_profiles" "group_profile_id = ?" [SQLInteger pId]
      members <- selectRows db "group_members" "group_id = ? ORDER BY group_member_id" [SQLInteger gId]
      let (own, others) = span' (\m -> text m "member_category" == "user") members
      case (profiles, own) of
        (p : _, [membership@(M.lookup "member_id" -> Just (RVBlob memberId))]) -> do
          -- an incognito membership has a profile of its own
          incognitoProfiles <- maybe (pure []) (\ipId -> selectRows db "contact_profiles" "contact_profile_id = ?" [SQLInteger ipId]) $ int membership "member_profile_id"
          let groupKey = decodeLatin1 $ B64.encode memberId
          ms <- forM others $ \m -> do
            mProfiles <- maybe (pure []) (\mpId -> selectRows db "contact_profiles" "contact_profile_id = ?" [SQLInteger mpId]) $ int m "contact_profile_id"
            conns <- maybe (pure []) (\mId -> selectRows db "connections" "group_member_id = ? AND conn_type = 'member' ORDER BY connection_id DESC LIMIT 1" [SQLInteger mId]) $ int m "group_member_id"
            ctConns <- maybe (pure []) (\ctId -> DB.query db "SELECT agent_conn_id FROM connections WHERE contact_id = ? AND conn_type = 'contact' ORDER BY connection_id DESC LIMIT 1" (Only ctId)) $ int m "contact_id" :: IO [Only SQLData]
            let memberContactConn = toVal . fromOnly <$> listToMaybe ctConns
            pure [DeviceGroupMember {memberGroupKey = groupKey, memberRow = m, memberProfileRow = withoutLargeImage mp, memberConnRow = listToMaybe conns, memberContactConn} | mp <- take 1 mProfiles]
          pure [(DeviceGroup {groupKey, groupRow = g, groupProfileRow = withoutLargeImage p, membershipRow = membership, membershipProfileRow = listToMaybe incognitoProfiles}, concat ms)]
        _ -> pure []
    _ -> pure []
  where
    span' f xs = (filter f xs, filter (not . f) xs)

localGroupId :: DB.Connection -> User -> Text -> IO (Maybe GroupId)
localGroupId db User {userId} groupKey = case B64.decode $ encodeUtf8 groupKey of
  Left _ -> pure Nothing
  Right memberId ->
    fmap fromOnly . listToMaybe
      <$> DB.query db "SELECT group_id FROM group_members WHERE user_id = ? AND member_category = 'user' AND member_id = ?" (userId, SQLBlob memberId)

-- | Creates the group that another device of the user gives, unless this device has it. The members come after it.
importDeviceGroup :: DB.Connection -> User -> DeviceGroup -> IO (Maybe GroupId)
importDeviceGroup db user@User {userId, userContactId, localDisplayName = userName, profile = LocalProfile {profileId}} DeviceGroup {groupKey, groupRow, groupProfileRow, membershipRow, membershipProfileRow} =
  localGroupId db user groupKey >>= \case
    -- the group that this device has: its profile, and the role and the status of the user in it
    Just gId -> do
      DB.query db "SELECT group_profile_id FROM groups WHERE group_id = ?" (Only gId) >>= mapM_ (\(Only pId) ->
        updateRow db "group_profiles" "group_profile_id" pId ["user_id", "created_at"] $ withoutNoImage groupProfileRow)
      DB.execute db "UPDATE group_members SET member_role = ?, member_status = ? WHERE group_id = ? AND member_category = 'user'" (text membershipRow "member_role", text membershipRow "member_status", gId)
      pure Nothing
    Nothing -> do
      r <- withLocalDisplayName db userId (text groupProfileRow "display_name") $ \ldn -> do
        pId <- insertRow db "group_profiles" $ set "user_id" (RVInt userId) $ M.delete "group_profile_id" groupProfileRow
        gId <-
          insertRow db "groups" $
            set "user_id" (RVInt userId) . set "local_display_name" (RVText ldn) . set "group_profile_id" (RVInt pId) $
              nulls ["chat_item_id", "roster_sending_owner_gm_id"] $
                M.delete "group_id" groupRow
        incognitoId <- forM membershipProfileRow $ \ip ->
          insertRow db "contact_profiles" $ set "user_id" (RVInt userId) . set "incognito" (RVInt 1) $ M.delete "contact_profile_id" ip
        void . insertRow db "group_members" $
          set "group_id" (RVInt gId) . set "user_id" (RVInt userId) . set "local_display_name" (RVText userName) $
            set "contact_profile_id" (RVInt profileId) . set "contact_id" (RVInt userContactId) $
              maybe id (set "member_profile_id" . RVInt) incognitoId $
                nulls memberLocalRefs $
                  M.delete "group_member_id" membershipRow
        pure $ Right gId
      pure $ either (const Nothing) Just r

memberLocalRefs :: [Text]
memberLocalRefs = ["invited_by", "member_profile_id", "invited_by_group_member_id", "invited_via_group_member_id"]

-- | Creates the member of a group that this device has, with the record of its connection (not held by this device),
-- or updates the role and the status of the member that it has. True when the member was created.
importDeviceGroupMember :: DB.Connection -> User -> DeviceGroupMember -> IO Bool
importDeviceGroupMember db user@User {userId} DeviceGroupMember {memberGroupKey, memberRow, memberProfileRow, memberConnRow, memberContactConn} =
  localGroupId db user memberGroupKey >>= \case
    Nothing -> pure False
    Just gId -> case M.lookup "member_id" memberRow of
      Just (RVBlob memberId) -> do
        existing <- listToMaybe <$> DB.query db "SELECT group_member_id FROM group_members WHERE group_id = ? AND member_id = ?" (gId, SQLBlob memberId) :: IO (Maybe (Only Int64))
        case existing of
          Just (Only mId) -> do
            DB.execute db "UPDATE group_members SET member_role = ?, member_status = ?, member_category = ? WHERE group_member_id = ?" (text memberRow "member_role", text memberRow "member_status", text memberRow "member_category", mId)
            -- the profile of the member, unless it is the profile of a contact that this device has
            DB.query db "SELECT contact_profile_id FROM group_members WHERE group_member_id = ? AND contact_id IS NULL" (Only mId) >>= mapM_ (\(Only pId) ->
              updateRow db "contact_profiles" "contact_profile_id" pId ["user_id", "created_at", "local_alias", "incognito"] $ withoutNoImage memberProfileRow)
            forM_ (M.lookup "member_restrictions" memberRow) $ \r -> DB.execute db "UPDATE group_members SET member_restrictions = ? WHERE group_member_id = ?" (fromVal r, mId)
            createConn mId
            pure False
          Nothing -> localContact >>= \case
           -- the member is a contact that this device has: it has the name and the profile of the contact
           Just (ctId, ldn, pId) -> do
            mId <-
              insertRow db "group_members" $
                set "group_id" (RVInt gId) . set "user_id" (RVInt userId) . set "local_display_name" (RVText ldn) . set "contact_profile_id" (RVInt pId) . set "contact_id" (RVInt ctId) $
                  nulls memberLocalRefs $
                    M.delete "group_member_id" memberRow
            createConn mId
            pure True
           Nothing -> do
            r <- withLocalDisplayName db userId (text memberProfileRow "display_name") $ \ldn -> do
              pId <- insertRow db "contact_profiles" $ set "user_id" (RVInt userId) $ M.delete "contact_profile_id" memberProfileRow
              mId <-
                insertRow db "group_members" $
                  set "group_id" (RVInt gId) . set "user_id" (RVInt userId) . set "local_display_name" (RVText ldn) . set "contact_profile_id" (RVInt pId) $
                    nulls ("contact_id" : memberLocalRefs) $
                      M.delete "group_member_id" memberRow
              createConn mId
              pure $ Right ()
            pure $ either (const False) (const True) r
      _ -> pure False
  where
    localContact :: IO (Maybe (Int64, Text, Int64))
    localContact = case memberContactConn of
      Just (RVBlob acId) ->
        listToMaybe
          <$> DB.query
            db
            "SELECT ct.contact_id, ct.local_display_name, ct.contact_profile_id FROM connections c JOIN contacts ct ON ct.contact_id = c.contact_id WHERE c.user_id = ? AND c.agent_conn_id = ? AND ct.deleted = 0"
            (userId, SQLBlob acId)
      _ -> pure Nothing
    connLocalRefs = ["via_contact", "user_contact_link_id", "contact_id", "snd_file_id", "rcv_file_id", "via_user_contact_link", "custom_user_profile_id"]
    createConn mId = forM_ memberConnRow $ \c -> case M.lookup "agent_conn_id" c of
      Just (RVBlob acId) -> do
        exists <- fromOnly . head <$> DB.query db "SELECT EXISTS (SELECT 1 FROM connections WHERE agent_conn_id = ?)" (Only $ SQLBlob acId) :: IO Bool
        unless exists $ do
          -- a connection made incognito has the incognito profile of the user in this group
          incognitoId <- case M.lookup "custom_user_profile_id" c of
            Just (RVInt _) -> (>>= fromOnly) . listToMaybe <$> DB.query db "SELECT m.member_profile_id FROM group_members m JOIN group_members o ON o.group_id = m.group_id WHERE o.group_member_id = ? AND m.member_category = 'user'" (Only mId) :: IO (Maybe Int64)
            _ -> pure Nothing
          void . insertRow db "connections" $
            set "group_member_id" (RVInt mId) . set "user_id" (RVInt userId) $
              maybe id (set "custom_user_profile_id" . RVInt) incognitoId $
                nulls connLocalRefs $
                  M.delete "connection_id" c
          setConnHeld db (AgentConnId acId) False
      _ -> pure ()
#endif
