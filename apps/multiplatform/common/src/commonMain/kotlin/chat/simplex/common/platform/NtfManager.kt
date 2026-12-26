package chat.simplex.common.platform

import chat.simplex.common.AppLock
import chat.simplex.common.model.*
import chat.simplex.common.views.call.RcvCallInvitation
import chat.simplex.common.views.chatlist.acceptContactRequest
import chat.simplex.common.views.chatlist.openChat
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.onboarding.OnboardingStage
import chat.simplex.res.*
import kotlinx.coroutines.delay
import java.util.concurrent.ConcurrentHashMap

enum class NotificationAction {
  ACCEPT_CONTACT_REQUEST
}

// Spec: spec/services/notifications.md#ntfManager
lateinit var ntfManager: NtfManager

abstract class NtfManager {
  fun notifyContactConnected(user: UserLike, contact: Contact) = displayNotification(
    user = user,
    chatId = contact.id,
    displayName = contact.displayName,
    msgText = generalGetString(MR.strings.notification_contact_connected)
  )

  fun notifyContactRequestReceived(user: UserLike, cInfo: ChatInfo.ContactRequest) = displayNotification(
    user = user,
    chatId = cInfo.id,
    displayName = cInfo.displayName,
    msgText = generalGetString(MR.strings.notification_new_contact_request),
    image = cInfo.image,
    listOf(
      NotificationAction.ACCEPT_CONTACT_REQUEST to { acceptContactRequestAction(user.userId, incognito = false, cInfo.id) }
    )
  )

  fun notifyMessageReceived(rhId: Long?, user: UserLike, cInfo: ChatInfo, cItem: ChatItem) {
    if (
      cItem.showNotification &&
      cInfo.ntfsEnabled(cItem) &&
      (
          allowedToShowNotification() ||
              chatModel.chatId.value != cInfo.id ||
              chatModel.remoteHostId() != rhId)
    ) {
      reactionNtfs.remove(user.userId to cInfo.id)
      displayNotification(user = user, chatId = cInfo.id, displayName = cInfo.displayName, msgText = hideSecrets(cItem, cInfo.isChannel))
    }
  }

  fun acceptContactRequestAction(userId: Long?, incognito: Boolean, chatId: ChatId) {
    val apiId = chatId.replace("<@", "").toLongOrNull() ?: return
    withLongRunningApi {
      awaitChatStartedIfNeeded(chatModel)
      // switching to the user the request was sent to, so that accepted contact is shown
      if (userId != null && userId != chatModel.currentUser.value?.userId && chatModel.currentUser.value != null) {
        chatModel.controller.showProgressIfNeeded {
          chatModel.controller.changeActiveUser(null, userId, null)
        }
        chatModel.clearOverlays.value = true
      }
      val isCurrentUser = chatModel.currentUser.value?.userId == userId
      // TODO include remote host in notification
      acceptContactRequest(null, incognito, apiId, isCurrentUser, chatModel)
      cancelNotificationsForChat(chatId)
    }
  }

  fun openChatAction(userId: Long?, chatId: ChatId) {
    withLongRunningApi {
      awaitChatStartedIfNeeded(chatModel)
      if (userId != null && userId != chatModel.currentUser.value?.userId && chatModel.currentUser.value != null) {
        // TODO include remote host ID in desktop notifications?
        chatModel.controller.showProgressIfNeeded {
          chatModel.controller.changeActiveUser(null, userId, null)
        }
      }
      val cInfo = chatModel.getChat(chatId)?.chatInfo
      chatModel.clearOverlays.value = true
      if (cInfo != null && (cInfo is ChatInfo.Direct || cInfo is ChatInfo.Group)) openChat(secondaryChatsCtx = null, rhId = null, cInfo)
    }
  }

  fun showChatsAction(userId: Long?) {
    withLongRunningApi {
      awaitChatStartedIfNeeded(chatModel)
      if (userId != null && userId != chatModel.currentUser.value?.userId && chatModel.currentUser.value != null) {
        // TODO include remote host ID in desktop notifications?
        chatModel.controller.showProgressIfNeeded {
          chatModel.controller.changeActiveUser(null, userId, null)
        }
      }
      chatModel.chatId.value = null
      chatModel.clearOverlays.value = true
    }
  }

  fun acceptCallAction(chatId: ChatId) {
    AppLock.recheckAuthState()
    chatModel.clearOverlays.value = true
    val invitation = chatModel.callInvitations[chatId]
    if (invitation == null) {
      AlertManager.shared.showAlertMsg(generalGetString(MR.strings.call_already_ended))
    } else {
      chatModel.callManager.acceptIncomingCall(invitation = invitation)
    }
  }

  abstract fun notifyCallInvitation(invitation: RcvCallInvitation): Boolean
  abstract fun hasNotificationsForChat(chatId: String): Boolean
  abstract fun cancelNotificationsForChat(chatId: String)
  abstract fun cancelNotificationsForUser(userId: Long)
  abstract fun displayNotification(user: UserLike, chatId: String, displayName: String, msgText: String, image: String? = null, actions: List<Pair<NotificationAction, () -> Unit>> = emptyList())
  abstract fun cancelCallNotification()
  abstract fun cancelAllNotifications()
  abstract fun showMessage(title: String, text: String)
  // Android only
  abstract fun androidCreateNtfChannelsMaybeShowAlert()

  private suspend fun awaitChatStartedIfNeeded(chatModel: ChatModel, timeout: Long = 30_000) {
    // Still decrypting database
    if (chatModel.chatRunning.value == null) {
      val step = 50L
      for (i in 0..(timeout / step)) {
        if (chatModel.chatRunning.value == true || chatModel.controller.appPrefs.onboardingStage.get() == OnboardingStage.Step1_SimpleXInfo) {
          break
        }
        delay(step)
      }
    }
  }

  private fun hideSecrets(cItem: ChatItem, isChannel: Boolean = false): String {
    val md = cItem.formattedText
    return if (md != null) {
      var res = ""
      for (ft in md) {
        res += when (ft.format) {
          is Format.Secret -> "..."
          is Format.Markup -> ft.format.token.previewText
          is Format.Escape -> ""
          else -> ft.text
        }
      }
      if (cItem.content.msgContent is MsgContent.MCReport) generalGetString(MR.strings.notification_group_report).format(res) else res
    } else {
      val mc = cItem.content.msgContent
      if (mc is MsgContent.MCReport) {
        generalGetString(MR.strings.notification_group_report).format(cItem.text(isChannel).ifEmpty { mc.reason.text })
      } else {
        cItem.text(isChannel)
      }
    }
  }

  // (userId, chatId) -> the reaction that the notification of the chat was last shown for
  private val reactionNtfs = ConcurrentHashMap<Pair<Long, ChatId>, CIReaction>()

  // A reaction is not an unread item: it changes no counter, and its notification replaces the notification of the chat.
  fun notifyReactionReceived(rhId: Long?, user: UserLike, cInfo: ChatInfo, r: CIReaction) {
    if (
      reactionNotifies(cInfo, r) &&
      (
          allowedToShowNotification() ||
              chatModel.chatId.value != cInfo.id ||
              chatModel.remoteHostId() != rhId)
    ) {
      reactionNtfs[user.userId to cInfo.id] = r
      val chatDir = r.chatDir
      val text = hideSecrets(r.chatItem, cInfo.isChannel)
      val msgText = if (chatDir is CIDirection.GroupRcv) {
        generalGetString(MR.strings.notification_member_reaction).format(chatDir.groupMember.chatViewName, r.reaction.text, text)
      } else {
        generalGetString(MR.strings.notification_reaction).format(r.reaction.text, text)
      }
      displayReactionNotification(user = user, chatId = cInfo.id, displayName = cInfo.displayName, msgText = msgText)
    }
  }

  // Removes the notification of the chat while it shows the removed reaction,
  // and shows the last item again if it is unread, as its notification was replaced.
  fun reactionRemoved(rhId: Long?, user: UserLike, cInfo: ChatInfo, r: CIReaction) {
    val key = user.userId to cInfo.id
    val shown = reactionNtfs[key] ?: return
    if (!sameReaction(shown, r)) return
    reactionNtfs.remove(key)
    if (hasNotificationsForChat(cInfo.id)) {
      cancelNotificationsForChat(cInfo.id)
      val ci = if (chatModel.controller.activeUser(rhId, user)) chatModel.getChat(cInfo.id)?.chatItems?.lastOrNull() else null
      if (ci != null && ci.isRcvNew) notifyMessageReceived(rhId, user, cInfo, ci)
    }
  }

  private fun sameReaction(r1: CIReaction, r2: CIReaction): Boolean {
    val d1 = r1.chatDir
    val d2 = r2.chatDir
    return r1.chatItem.id == r2.chatItem.id && r1.reaction.text == r2.reaction.text &&
        (d1 !is CIDirection.GroupRcv || d2 !is CIDirection.GroupRcv || d1.groupMember.groupMemberId == d2.groupMember.groupMemberId)
  }

  // Platforms show "new reaction" in place of "new message" when the preview hides the text
  open fun displayReactionNotification(user: UserLike, chatId: String, displayName: String, msgText: String) =
    displayNotification(user = user, chatId = chatId, displayName = displayName, msgText = msgText)
}

// A reaction notifies when another party added it to a message of the user that is not deleted,
// unless the chat is muted. With "mentions only" it notifies, as a reply to a message of the user does.
// Reactions to posts sent as a channel do not notify.
fun reactionNotifies(cInfo: ChatInfo, r: CIReaction): Boolean {
  val ci = r.chatItem
  val toUserItem = when (ci.chatDir) {
    is CIDirection.DirectSnd -> true
    is CIDirection.GroupSnd -> !ci.meta.showGroupAsSender
    else -> false
  }
  val byOther = when (val d = r.chatDir) {
    is CIDirection.DirectRcv -> true
    is CIDirection.GroupRcv -> !d.groupMember.blocked
    else -> false
  }
  return toUserItem && byOther && ci.meta.itemDeleted == null && cInfo.ntfsEnabled(userMention = true)
}
