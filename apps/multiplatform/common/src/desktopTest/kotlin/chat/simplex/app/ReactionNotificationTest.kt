package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.NotificationAction
import chat.simplex.common.platform.NtfManager
import chat.simplex.common.platform.chatModel
import chat.simplex.common.platform.reactionNotifies
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.call.RcvCallInvitation
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlinx.datetime.Instant
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue
import kotlin.time.Duration.Companion.seconds

class ReactionNotificationTest {
  private val t0 = Instant.fromEpochSeconds(1_700_000_000)

  private fun sndItem(id: Long, dir: CIDirection): ChatItem =
    ChatItem.getSampleData(id, dir, ts = t0 + id.toInt().seconds, text = "item $id")

  private fun rcvItem(id: Long, dir: CIDirection): ChatItem =
    ChatItem.getSampleData(id, dir, ts = t0 + id.toInt().seconds, text = "item $id", status = CIStatus.RcvNew())
      .copy(content = CIContent.RcvMsgContent(msgContent = MsgContent.MCText("item $id")))

  private fun reaction(dir: CIDirection, ci: ChatItem, emoji: MREmojiChar = MREmojiChar.ThumbsUp): CIReaction =
    CIReaction(dir, ci, t0 + 100.seconds, MsgReaction.Emoji(emoji))

  private fun direct(enableNtfs: MsgFilter): ChatInfo =
    ChatInfo.Direct(Contact.sampleData.copy(chatSettings = ChatSettings(enableNtfs = enableNtfs, sendRcpts = null, favorite = false)))

  private fun group(enableNtfs: MsgFilter): ChatInfo =
    ChatInfo.Group(GroupInfo.sampleData.copy(chatSettings = ChatSettings(enableNtfs = enableNtfs, sendRcpts = null, favorite = false)), groupChatScope = null)

  // the notification of one chat: the shown texts, and whether it is still shown
  private class RecordingNtfManager: NtfManager() {
    val texts = mutableListOf<String>()
    var shown = false
    var cancelled = 0
    override fun displayNotification(user: UserLike, chatId: String, displayName: String, msgText: String, image: String?, actions: List<Pair<NotificationAction, () -> Unit>>) {
      texts += msgText
      shown = true
    }
    override fun hasNotificationsForChat(chatId: String): Boolean = shown
    override fun cancelNotificationsForChat(chatId: String) {
      shown = false
      cancelled++
    }
    override fun notifyCallInvitation(invitation: RcvCallInvitation): Boolean = false
    override fun cancelNotificationsForUser(userId: Long) {}
    override fun cancelCallNotification() {}
    override fun cancelAllNotifications() {}
    override fun showMessage(title: String, text: String) {}
    override fun androidCreateNtfChannelsMaybeShowAlert() {}
  }

  private fun withChat(cInfo: ChatInfo, items: List<ChatItem>, test: (RecordingNtfManager) -> Unit) = runBlocking {
    val chats = chatModel.chatsContext.chats
    val currentUser = chatModel.currentUser.value
    val chatId = chatModel.chatId.value
    val focused = simplexWindowState.windowFocused.value
    try {
      withContext(Dispatchers.Main) {
        chatModel.currentUser.value = User.sampleData
        chatModel.chatId.value = null
        simplexWindowState.windowFocused.value = false
        chats.value.clear()
        chats.add(Chat(remoteHostId = null, chatInfo = cInfo, chatItems = items))
        test(RecordingNtfManager())
      }
    } finally {
      withContext(Dispatchers.Main) {
        chats.value.clear()
        chatModel.currentUser.value = currentUser
        chatModel.chatId.value = chatId
        simplexWindowState.windowFocused.value = focused
      }
    }
  }

  @Test
  fun onlyReactionsOfOthersToItemsOfTheUserNotify() {
    val cInfo = direct(MsgFilter.All)
    val sent = sndItem(1, CIDirection.DirectSnd())
    val received = rcvItem(2, CIDirection.DirectRcv())
    assertTrue(reactionNotifies(cInfo, reaction(CIDirection.DirectRcv(), sent)))
    assertFalse(reactionNotifies(cInfo, reaction(CIDirection.DirectSnd(), sent)))
    assertFalse(reactionNotifies(cInfo, reaction(CIDirection.DirectRcv(), received)))
    assertFalse(reactionNotifies(cInfo, reaction(CIDirection.DirectSnd(), received)))
    val deleted = sent.copy(meta = sent.meta.copy(itemDeleted = CIDeleted.Deleted(null)))
    assertFalse(reactionNotifies(cInfo, reaction(CIDirection.DirectRcv(), deleted)))
  }

  @Test
  fun groupReactionsNotifyOnlyForItemsOfTheUser() {
    val cInfo = group(MsgFilter.All)
    val member = CIDirection.GroupRcv(GroupMember.sampleData)
    val sent = sndItem(1, CIDirection.GroupSnd())
    val received = rcvItem(2, member)
    assertTrue(reactionNotifies(cInfo, reaction(member, sent)))
    assertFalse(reactionNotifies(cInfo, reaction(member, received)))
    assertFalse(reactionNotifies(cInfo, reaction(CIDirection.GroupSnd(), sent)))
    val asGroup = sent.copy(meta = sent.meta.copy(showGroupAsSender = true))
    assertFalse(reactionNotifies(cInfo, reaction(member, asGroup)))
    val blocked = CIDirection.GroupRcv(GroupMember.sampleData.copy(blockedByAdmin = true))
    assertFalse(reactionNotifies(cInfo, reaction(blocked, sent)))
  }

  @Test
  fun reactionsFollowTheNotificationsOfTheChat() {
    val contact = reaction(CIDirection.DirectRcv(), sndItem(1, CIDirection.DirectSnd()))
    assertTrue(reactionNotifies(direct(MsgFilter.All), contact))
    assertFalse(reactionNotifies(direct(MsgFilter.None), contact))
    val member = reaction(CIDirection.GroupRcv(GroupMember.sampleData), sndItem(1, CIDirection.GroupSnd()))
    assertTrue(reactionNotifies(group(MsgFilter.All), member))
    // as a reply to a message of the user, which is a mention
    assertTrue(reactionNotifies(group(MsgFilter.Mentions), member))
    assertFalse(reactionNotifies(group(MsgFilter.None), member))
  }

  @Test
  fun notificationShowsTheReactionAndItsItem() {
    val cInfo = direct(MsgFilter.All)
    val sent = sndItem(1, CIDirection.DirectSnd())
    withChat(cInfo, listOf(sent)) { ntf ->
      ntf.notifyReactionReceived(null, User.sampleData, cInfo, reaction(CIDirection.DirectRcv(), sent))
      assertEquals(listOf("reacted 👍 to: item 1"), ntf.texts)
      ntf.notifyReactionReceived(null, User.sampleData, cInfo, reaction(CIDirection.DirectSnd(), sent, MREmojiChar.Launch))
      assertEquals(1, ntf.texts.size)
    }
    val gInfo = group(MsgFilter.All)
    val member = GroupMember.sampleData
    val sentToGroup = sndItem(1, CIDirection.GroupSnd())
    withChat(gInfo, listOf(sentToGroup)) { ntf ->
      ntf.notifyReactionReceived(null, User.sampleData, gInfo, reaction(CIDirection.GroupRcv(member), sentToGroup, MREmojiChar.Launch))
      assertEquals(listOf("${member.chatViewName} reacted 🚀 to: item 1"), ntf.texts)
    }
  }

  @Test
  fun removedReactionRemovesItsNotification() {
    val cInfo = direct(MsgFilter.All)
    val sent = sndItem(1, CIDirection.DirectSnd())
    val added = reaction(CIDirection.DirectRcv(), sent)
    withChat(cInfo, listOf(sent)) { ntf ->
      ntf.notifyReactionReceived(null, User.sampleData, cInfo, added)
      // another reaction is removed: the notification stays
      ntf.reactionRemoved(null, User.sampleData, cInfo, reaction(CIDirection.DirectRcv(), sent, MREmojiChar.Launch))
      assertEquals(0, ntf.cancelled)
      ntf.reactionRemoved(null, User.sampleData, cInfo, added)
      assertEquals(1, ntf.cancelled)
      assertFalse(ntf.shown)
      ntf.reactionRemoved(null, User.sampleData, cInfo, added)
      assertEquals(1, ntf.cancelled)
    }
  }

  @Test
  fun removedReactionRestoresTheNotificationOfTheUnreadItem() {
    val cInfo = direct(MsgFilter.All)
    val sent = sndItem(1, CIDirection.DirectSnd())
    val unread = rcvItem(2, CIDirection.DirectRcv())
    val added = reaction(CIDirection.DirectRcv(), sent)
    withChat(cInfo, listOf(unread)) { ntf ->
      ntf.notifyMessageReceived(null, User.sampleData, cInfo, unread)
      ntf.notifyReactionReceived(null, User.sampleData, cInfo, added)
      ntf.reactionRemoved(null, User.sampleData, cInfo, added)
      assertEquals(1, ntf.cancelled)
      assertEquals(listOf("item 2", "reacted 👍 to: item 1", "item 2"), ntf.texts)
      assertTrue(ntf.shown)
    }
  }

  @Test
  fun removedReactionKeepsTheNotificationOfANewerMessage() {
    val cInfo = direct(MsgFilter.All)
    val sent = sndItem(1, CIDirection.DirectSnd())
    val unread = rcvItem(2, CIDirection.DirectRcv())
    val added = reaction(CIDirection.DirectRcv(), sent)
    withChat(cInfo, listOf(unread)) { ntf ->
      ntf.notifyReactionReceived(null, User.sampleData, cInfo, added)
      ntf.notifyMessageReceived(null, User.sampleData, cInfo, unread)
      ntf.reactionRemoved(null, User.sampleData, cInfo, added)
      assertEquals(0, ntf.cancelled)
      assertEquals(listOf("reacted 👍 to: item 1", "item 2"), ntf.texts)
    }
  }
}
