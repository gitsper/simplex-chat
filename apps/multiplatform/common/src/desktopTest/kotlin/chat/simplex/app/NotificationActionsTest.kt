package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.NotificationAction
import chat.simplex.common.platform.ntfManager
import kotlin.test.*

class NotificationActionsTest {
  private val appPrefs = ChatController.appPrefs
  private val performLA = appPrefs.performLA.get()
  private val previewMode = appPrefs.notificationPreviewMode.get()
  private val replyAndMarkRead = listOf(NotificationAction.REPLY, NotificationAction.MARK_READ)
  private val markRead = listOf(NotificationAction.MARK_READ)

  @BeforeTest
  fun setUp() {
    ntfManager = recordingNtfManager {}
    ChatModel.currentUser.value = User.sampleData
    appPrefs.performLA.set(false)
    appPrefs.notificationPreviewMode.set(NotificationPreviewMode.MESSAGE.name)
  }

  @AfterTest
  fun tearDown() {
    ChatModel.currentUser.value = null
    appPrefs.performLA.set(performLA)
    appPrefs.notificationPreviewMode.set(previewMode)
  }

  private fun actions(cInfo: ChatInfo, rhId: Long? = null, userId: Long = User.sampleData.userId) = ntfManager.chatActions(rhId, userId, cInfo)

  @Test
  fun replyAndMarkReadInDirectChatsAndGroups() {
    assertEquals(replyAndMarkRead, actions(ChatInfo.Direct.sampleData))
    assertEquals(replyAndMarkRead, actions(ChatInfo.Group.sampleData))
  }

  @Test
  fun noActionsUnderSimplexLock() {
    appPrefs.performLA.set(true)
    assertEquals(emptyList(), actions(ChatInfo.Direct.sampleData))
    assertEquals(emptyList(), actions(ChatInfo.Group.sampleData))
  }

  @Test
  fun onlyMarkReadWhenPreviewHidesMessage() {
    for (mode in listOf(NotificationPreviewMode.CONTACT, NotificationPreviewMode.HIDDEN)) {
      appPrefs.notificationPreviewMode.set(mode.name)
      assertEquals(markRead, actions(ChatInfo.Direct.sampleData), mode.name)
      assertEquals(markRead, actions(ChatInfo.Group.sampleData), mode.name)
    }
  }

  @Test
  fun onlyMarkReadWhenUserCannotSend() {
    val observer = GroupInfo.sampleData.copy(membership = GroupMember.sampleData.copy(memberRole = GroupMemberRole.Observer))
    assertEquals(markRead, actions(ChatInfo.Group(observer, groupChatScope = null)))
    val deleted = Contact.sampleData.copy(contactStatus = ContactStatus.Deleted)
    assertEquals(markRead, actions(ChatInfo.Direct(deleted)))
  }

  @Test
  fun noActionsForOtherProfilesScopesAndChatTypes() {
    assertEquals(emptyList(), actions(ChatInfo.Direct.sampleData, userId = User.sampleData.userId + 1))
    assertEquals(emptyList(), actions(ChatInfo.Direct.sampleData, rhId = 1))
    val supportChat = ChatInfo.Group(GroupInfo.sampleData, GroupChatScopeInfo.MemberSupport(GroupMember.sampleData))
    assertEquals(emptyList(), actions(supportChat))
    assertEquals(emptyList(), actions(ChatInfo.ContactRequest.sampleData))
    assertEquals(emptyList(), actions(ChatInfo.Local.sampleData))
  }

  @Test
  fun acceptContactRequestOnlyWithoutSimplexLock() {
    assertEquals(listOf(NotificationAction.ACCEPT_CONTACT_REQUEST), ntfManager.contactRequestActions())
    appPrefs.performLA.set(true)
    assertEquals(emptyList(), ntfManager.contactRequestActions())
  }

  @Test
  fun desktopAcceptContactRequestOnlyWithoutSimplexLock() {
    var accepted = 0
    var read = 0
    val actions = listOf(
      NotificationAction.ACCEPT_CONTACT_REQUEST to { accepted++; Unit },
      NotificationAction.MARK_READ to { read++; Unit }
    )
    val allowed = chat.simplex.common.model.NtfManager.allowedActions(actions)
    assertEquals(listOf(NotificationAction.ACCEPT_CONTACT_REQUEST, NotificationAction.MARK_READ), allowed.map { it.first })
    allowed.forEach { it.second() }
    assertEquals(1, accepted)
    assertEquals(1, read)
    // SimpleX Lock turned on after the notification was shown
    appPrefs.performLA.set(true)
    allowed.forEach { it.second() }
    assertEquals(1, accepted)
    assertEquals(2, read)
    assertEquals(listOf(NotificationAction.MARK_READ), chat.simplex.common.model.NtfManager.allowedActions(actions).map { it.first })
  }

  @Test
  fun desktopActionButtonsAreLabelledWithTheirText() {
    assertEquals("Accept", chat.simplex.common.model.NtfManager.actionLabel(NotificationAction.ACCEPT_CONTACT_REQUEST))
    assertEquals("Reply", chat.simplex.common.model.NtfManager.actionLabel(NotificationAction.REPLY))
    assertEquals("Mark read", chat.simplex.common.model.NtfManager.actionLabel(NotificationAction.MARK_READ))
  }
}
