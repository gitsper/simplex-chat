package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatModel
import chat.simplex.common.views.chatlist.reactionPreviewText
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlinx.datetime.Instant
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNull
import kotlin.time.Duration.Companion.seconds

class ChatPreviewReactionTest {
  private val t0 = Instant.fromEpochSeconds(1_700_000_000)

  private fun item(id: Long, dir: CIDirection, sec: Int, text: String = "item $id"): ChatItem =
    ChatItem.getSampleData(id, dir, ts = t0 + sec.seconds, text = text, status = if (dir.sent) CIStatus.SndNew() else CIStatus.RcvRead())

  private fun reaction(dir: CIDirection, ci: ChatItem, sec: Int, emoji: MREmojiChar = MREmojiChar.ThumbsUp): CIReaction =
    CIReaction(dir, ci, t0 + sec.seconds, MsgReaction.Emoji(emoji))

  // the emoji of the reaction shown in the chat list, and the text of its item
  private fun shown(chatsCtx: ChatModel.ChatsContext): Pair<String, String>? =
    chatsCtx.chats.value[0].previewReaction?.let { it.reaction.text to it.chatItem.text }

  private fun withChat(cInfo: ChatInfo, test: suspend (ChatModel.ChatsContext) -> Unit) = runBlocking {
    val chatsCtx = ChatModel.ChatsContext(null)
    val currentUser = chatModel.currentUser.value
    val users = chatModel.users.toList()
    val chatId = chatModel.chatId.value
    try {
      withContext(Dispatchers.Main) {
        chatModel.currentUser.value = User.sampleData
        chatModel.users.clear()
        chatModel.users.add(UserInfo(User.sampleData, 0))
        chatModel.chatId.value = cInfo.id
        chatsCtx.chats.add(Chat(remoteHostId = null, chatInfo = cInfo, chatItems = listOf()))
        test(chatsCtx)
      }
    } finally {
      withContext(Dispatchers.Main) {
        chatModel.currentUser.value = currentUser
        chatModel.users.clear()
        chatModel.users.addAll(users)
        chatModel.chatId.value = chatId
      }
    }
  }

  @Test
  fun reactionFromThePreviewIsShownOnlyAfterTheLastItem() {
    val ci = item(1, CIDirection.DirectSnd(), 10)
    fun chat(reactionSec: Int) =
      Chat(remoteHostId = null, chatInfo = ChatInfo.Direct.sampleData, chatItems = listOf(ci), lastReaction = reaction(CIDirection.DirectRcv(), ci, reactionSec))
    assertEquals("👍", chat(11).previewReaction?.reaction?.text)
    assertNull(chat(10).previewReaction)
    assertNull(chat(9).previewReaction)
  }

  // the texts are string resources with the emoji as a positional argument, so that they can be translated
  @Test
  fun reactionTextSaysWhoReactedAndWithWhat() {
    val ci = item(1, CIDirection.DirectSnd(), 10)
    assertEquals("reacted 👍 to:", reactionPreviewText(reaction(CIDirection.DirectRcv(), ci, 11)))
    assertEquals("you reacted 🚀 to:", reactionPreviewText(reaction(CIDirection.DirectSnd(), ci, 11, MREmojiChar.Launch)))
    assertEquals("reacted ✅ to:", reactionPreviewText(reaction(CIDirection.GroupRcv(GroupMember.sampleData), ci, 11, MREmojiChar.Check)))
  }

  @Test
  fun directChatShowsTheLastReactionUntilANewerItem() = withChat(ChatInfo.Direct.sampleData) { chatsCtx ->
    val cInfo = ChatInfo.Direct.sampleData
    val sent = item(1, CIDirection.DirectSnd(), 0)
    chatsCtx.addChatItem(null, cInfo, sent)
    assertNull(shown(chatsCtx))
    chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.DirectRcv(), sent, 10), added = true)
    assertEquals("👍" to "item 1", shown(chatsCtx))
    chatsCtx.addChatItem(null, cInfo, item(2, CIDirection.DirectRcv(), 20))
    assertNull(shown(chatsCtx))
    chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.DirectSnd(), sent, 30, MREmojiChar.Launch), added = true)
    assertEquals("🚀" to "item 1", shown(chatsCtx))
    // the other side removes another reaction: the shown one stays
    chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.DirectRcv(), sent, 40), added = false)
    assertEquals("🚀" to "item 1", shown(chatsCtx))
    chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.DirectSnd(), sent, 50, MREmojiChar.Launch), added = false)
    assertNull(shown(chatsCtx))
  }

  @Test
  fun reactionFollowsItsItem() = withChat(ChatInfo.Direct.sampleData) { chatsCtx ->
    val cInfo = ChatInfo.Direct.sampleData
    val sent = item(1, CIDirection.DirectSnd(), 0)
    chatsCtx.addChatItem(null, cInfo, sent)
    chatsCtx.addChatItem(null, cInfo, item(2, CIDirection.DirectSnd(), 5))
    chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.DirectRcv(), sent, 10), added = true)
    chatsCtx.upsertChatItem(null, cInfo, item(1, CIDirection.DirectSnd(), 0, text = "edited"))
    assertEquals("👍" to "edited", shown(chatsCtx))
    chatsCtx.upsertChatItem(null, cInfo, sent.copy(meta = sent.meta.copy(itemDeleted = CIDeleted.Deleted(null))))
    assertNull(shown(chatsCtx))
    chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.DirectRcv(), sent, 20), added = true)
    assertEquals("👍" to "item 1", shown(chatsCtx))
    chatsCtx.removeChatItem(null, cInfo, sent)
    assertNull(shown(chatsCtx))
  }

  @Test
  fun groupShowsOnlyReactionsOfTheUserAndToItemsOfTheUser() {
    val cInfo = ChatInfo.Group.sampleData
    val member = CIDirection.GroupRcv(GroupMember.sampleData)
    withChat(cInfo) { chatsCtx ->
      val sent = item(1, CIDirection.GroupSnd(), 0)
      val received = item(2, member, 5)
      chatsCtx.addChatItem(null, cInfo, sent)
      chatsCtx.addChatItem(null, cInfo, received)
      chatsCtx.updateLastReaction(null, cInfo, reaction(member, received, 10), added = true)
      assertNull(shown(chatsCtx))
      chatsCtx.updateLastReaction(null, cInfo, reaction(member, sent, 20), added = true)
      assertEquals("👍" to "item 1", shown(chatsCtx))
      chatsCtx.updateLastReaction(null, cInfo, reaction(CIDirection.GroupSnd(), received, 30, MREmojiChar.Check), added = true)
      assertEquals("✅" to "item 2", shown(chatsCtx))
    }
  }
}
