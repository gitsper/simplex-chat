package chat.simplex.common.model

import androidx.compose.ui.graphics.*
import chat.simplex.common.platform.*
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.call.CallMediaType
import chat.simplex.common.views.call.RcvCallInvitation
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import com.sshtools.twoslices.*
import com.sshtools.twoslices.impl.NotificationCenterToaster
import kotlinx.coroutines.sync.Mutex
import kotlinx.coroutines.sync.withLock
import java.awt.*
import java.awt.TrayIcon.MessageType
import java.io.File
import java.util.concurrent.ConcurrentHashMap
import javax.imageio.ImageIO

object NtfManager {
  private val prevNtfs = arrayListOf<Pair<Pair<Long, ChatId>, Slice>>()
  private val prevNtfsMutex: Mutex = Mutex()
  // Linux notifications with the reply field, by notification ID; server is the bus name of the notification service that shows it
  private class ReplyNtf(val server: String, val userId: Long, val chatId: ChatId)
  private val replyNtfs = ConcurrentHashMap<Long, ReplyNtf>()
  @Volatile private var dbusNotifications: DBusNotifications? = null
  private val dbusNotificationsMutex: Mutex = Mutex()
  private val macToaster by lazy { NotificationCenterToaster(ToasterFactory.getSettings()) }

  fun notifyCallInvitation(invitation: RcvCallInvitation): Boolean {
    if (simplexWindowState.windowFocused.value) return false
    val contactId = invitation.contact.id
    Log.d(TAG, "notifyCallInvitation $contactId")
    val image = invitation.contact.image
    val text = generalGetString(
      if (invitation.callType.media == CallMediaType.Video) {
        if (invitation.sharedKey == null) MR.strings.video_call_no_encryption else MR.strings.encrypted_video_call
      } else {
        if (invitation.sharedKey == null) MR.strings.audio_call_no_encryption else MR.strings.encrypted_audio_call
      }
    )
    val previewMode = appPreferences.notificationPreviewMode.get()
    val title = if (previewMode == NotificationPreviewMode.HIDDEN.name)
      generalGetString(MR.strings.notification_preview_somebody)
    else
      invitation.contact.displayName
    val largeIcon = if (image == null || previewMode == NotificationPreviewMode.HIDDEN.name)
      MR.images.icon_foreground_common.image.toComposeImageBitmap()
    else
      base64ToBitmap(image)

    val actions = listOf(
      generalGetString(MR.strings.accept) to { ntfManager.acceptCallAction(invitation.contact.id) },
      generalGetString(MR.strings.reject) to { ChatModel.callManager.endCall(invitation = invitation) }
    )
    displayNotificationViaLib(invitation.user.userId, contactId, title, text, prepareIconPath(largeIcon), actions) {
      ntfManager.openChatAction(invitation.user.userId, contactId)
    }
    return true
  }

  fun showMessage(title: String, text: String) {
    displayNotificationViaLib(-1, "MESSAGE", title, text, null, emptyList()) {}
  }

  fun hasNotificationsForChat(chatId: ChatId) = false//prevNtfs.any { it.first == chatId }

  fun cancelNotificationsForChat(chatId: ChatId) {
    closeReplyNotifications { it.chatId == chatId }
    withBGApi {
      prevNtfsMutex.withLock {
        val ntf = prevNtfs.firstOrNull { (userChat) -> userChat.second == chatId }
        if (ntf != null) {
          prevNtfs.remove(ntf)
          /*try {
            ntf.second.close()
          } catch (e: Exception) {
            // Can be java.lang.UnsupportedOperationException, for example. May do nothing
            Log.e(TAG, "Failed to close notification: ${e.stackTraceToString()}")
          }*/
        }
      }
    }
  }

  fun cancelNotificationsForUser(userId: Long) {
    closeReplyNotifications { it.userId == userId }
    withBGApi {
      prevNtfsMutex.withLock {
        prevNtfs.filter { (userChat) -> userChat.first == userId }.forEach {
          prevNtfs.remove(it)
        }
      }
    }
  }

  fun cancelAllNotifications() {
//    prevNtfs.forEach { try { it.second.close() } catch (e: Exception) { Log.e(TAG, "Failed to close notification: ${e
    //    .stackTraceToString()}") } }
    closeReplyNotifications { true }
    withBGApi {
      prevNtfsMutex.withLock {
        prevNtfs.clear()
      }
    }
  }

  fun displayReactionNotification(user: UserLike, chatId: String, displayName: String, msgText: String) =
    displayNotification(user, chatId, displayName, msgText, null, emptyList(), generalGetString(MR.strings.notification_preview_new_reaction))

  fun displayNotification(user: UserLike, chatId: String, displayName: String, msgText: String, image: String?, actions: List<Pair<NotificationAction, () -> Unit>>, hiddenText: String = generalGetString(MR.strings.notification_preview_new_message)) {
    if (!user.showNotifications) return
    Log.d(TAG, "notifyMessageReceived $chatId")
    val previewMode = appPreferences.notificationPreviewMode.get()
    val title = if (previewMode == NotificationPreviewMode.HIDDEN.name) generalGetString(MR.strings.notification_preview_somebody) else displayName
    val content = if (previewMode != NotificationPreviewMode.MESSAGE.name) hiddenText else msgText
    val largeIcon = when {
      actions.isEmpty() -> null
      image == null || previewMode == NotificationPreviewMode.HIDDEN.name -> MR.images.icon_foreground_common.image.toComposeImageBitmap()
      else -> base64ToBitmap(image)
    }

    displayNotificationViaLib(user.userId, chatId, title, content, prepareIconPath(largeIcon), allowedActions(actions).map { actionLabel(it.first) to it.second }) {
      ntfManager.openChatAction(user.userId, chatId)
    }
  }

  // On Linux, a message notification has the reply field when chatActions() allow the reply and the notification service supports it.
  // REPLY is allowed only when notifications show the contact and the message, so they are shown as they are.
  fun displayMessageNotification(user: UserLike, chatId: String, displayName: String, msgText: String, chatActions: List<NotificationAction>) {
    if (NotificationAction.REPLY in chatActions && user.showNotifications && desktopPlatform.isLinux()) {
      // not withBGApi: its only thread would wait for a notification service that does not reply
      withLongRunningApi {
        if (!displayNotificationWithReply(user.userId, chatId, displayName, msgText)) {
          displayNotification(user, chatId, displayName, msgText, null, emptyList())
        }
      }
    } else {
      displayNotification(user, chatId, displayName, msgText, null, emptyList())
    }
  }

  private suspend fun displayNotificationWithReply(userId: Long, chatId: ChatId, title: String, text: String): Boolean =
    dbusNotificationsMutex.withLock {
      try {
        val dbus = dbusNotifications?.takeIf { it.connected }
          ?: DBusNotifications.connect(onSignal = ::notificationServiceSignal).also { dbusNotifications = it }
        if (dbus == null || "inline-reply" !in dbus.capabilities) {
          false
        } else {
          Log.d(TAG, "notifyMessageReceived $chatId")
          val (id, server) = dbus.notifyWithReply(
            title,
            text,
            replyLabel = generalGetString(MR.strings.reply_verb),
            replyPlaceholder = generalGetString(MR.strings.compose_message_placeholder),
            sendLabel = generalGetString(MR.strings.send_verb)
          )
          replyNtfs[id] = ReplyNtf(server, userId, chatId)
          true
        }
      } catch (e: Exception) {
        Log.e(TAG, "Error showing notification with reply: ${e.stackTraceToString()}")
        false
      }
    }

  // Any program of the user session can send a signal to the app: a signal is processed only when it is sent
  // by the notification service that shows the notification.
  private fun notificationServiceSignal(sender: String, member: String, args: List<Any>) {
    val id = args.getOrNull(0) as? Long ?: return
    val ntf = replyNtfs[id]
    if (ntf == null || ntf.server != sender) return
    when (member) {
      "NotificationReplied" -> {
        val text = args.getOrNull(1) as? String ?: return
        closeReplyNotifications { it === ntf }
        ntfManager.replyAction(ntf.userId, ntf.chatId, text) { sent, _ ->
          // the alert of a failed send is shown in the app, and the reply can be not allowed any more
          if (!sent) showMessage(generalGetString(MR.strings.error_sending_message), "")
        }
      }
      "ActionInvoked" -> if (args.getOrNull(1) == "default") {
        closeReplyNotifications { it === ntf }
        ntfManager.openChatAction(ntf.userId, ntf.chatId)
      }
      "NotificationClosed" -> replyNtfs.remove(id)
    }
  }

  private fun closeReplyNotifications(close: (ReplyNtf) -> Boolean) {
    val ids = replyNtfs.filterValues(close).keys
    if (ids.isEmpty()) return
    ids.forEach { replyNtfs.remove(it) }
    withLongRunningApi {
      for (id in ids) {
        try {
          dbusNotifications?.closeNotification(id)
        } catch (e: Exception) {
          Log.e(TAG, "Error closing notification: $e")
        }
      }
    }
  }

  internal fun actionLabel(action: NotificationAction): String = when (action) {
    NotificationAction.ACCEPT_CONTACT_REQUEST -> generalGetString(MR.strings.accept)
    NotificationAction.REPLY -> generalGetString(MR.strings.reply_verb)
    NotificationAction.MARK_READ -> generalGetString(MR.strings.mark_read)
  }

  // Accept on a contact request is offered only when contactRequestActions() allows it (not under SimpleX Lock), and checked again when clicked,
  // as SimpleX Lock may have been turned on after the notification was shown. The notification keeps the contact request's icon.
  internal fun allowedActions(actions: List<Pair<NotificationAction, () -> Unit>>): List<Pair<NotificationAction, () -> Unit>> =
    actions.mapNotNull { (action, onAction) ->
      when {
        action != NotificationAction.ACCEPT_CONTACT_REQUEST -> action to onAction
        action !in ntfManager.contactRequestActions() -> null
        else -> {
          val acceptIfAllowed: () -> Unit = {
            if (action in ntfManager.contactRequestActions()) {
              onAction()
            } else {
              Log.d(TAG, "Contact request not accepted from notification: SimpleX Lock is on")
            }
          }
          action to acceptIfAllowed
        }
      }
    }

  private fun displayNotificationViaLib(
    userId: Long,
    chatId: String,
    title: String,
    text: String,
    iconPath: String?,
    actions: List<Pair<String, () -> Unit>>,
    defaultAction: (() -> Unit)?
  ) {
    val builder = Toast.builder()
      .title(title)
      .content(text)
    if (iconPath != null) {
      builder.icon(iconPath)
    }
    if (defaultAction != null) {
      builder.defaultAction(defaultAction)
    }
    actions.forEach {
      builder.action(it.first, it.second)
    }
    try {
      if (desktopPlatform.isMac()) {
        builder.toaster(macToaster)
      }
      withBGApi {
        prevNtfsMutex.withLock {
          prevNtfs.add(Pair(userId, chatId) to builder.toast())
        }
      }
    } catch (e: Throwable) {
      Log.e(TAG, e.stackTraceToString())
      if (e !is Exception) {
        val text = e.stackTraceToString().lines().getOrNull(0) ?: ""
        showToast(generalGetString(MR.strings.error_showing_desktop_notification) + " " + text, 4_000)
      }
    }
  }

  private fun prepareIconPath(icon: ImageBitmap?): String? = if (icon != null) {
    tmpDir.mkdir()
    val newFile = File(tmpDir.absolutePath + File.separator + generateNewFileName("IMG", "png", tmpDir))
    try {
      ImageIO.write(icon.toAwtImage(), "PNG", newFile.outputStream())
      newFile.absolutePath
    } catch (e: Exception) {
      Log.e(TAG, "Failed to write an icon to tmpDir: ${e.stackTraceToString()}")
      null
    }
  } else null

  private fun displayNotification(title: String, text: String, icon: ImageBitmap?) = when (desktopPlatform) {
    DesktopPlatform.LINUX_X86_64, DesktopPlatform.LINUX_AARCH64 -> linuxDisplayNotification(title, text, prepareIconPath(icon))
    DesktopPlatform.WINDOWS_X86_64 -> windowsDisplayNotification(title, text, icon)
    DesktopPlatform.MAC_X86_64, DesktopPlatform.MAC_AARCH64 -> macDisplayNotification(title, text, prepareIconPath(icon))
  }

  private fun linuxDisplayNotification(title: String, text: String, iconPath: String?) {
    if (iconPath != null) {
      Runtime.getRuntime().exec(arrayOf("notify-send", "-i", iconPath, title, text))
    } else {
      Toast.toast(ToastType.INFO, title, text)
      Runtime.getRuntime().exec(arrayOf("notify-send", title, text))
    }
  }

  private fun windowsDisplayNotification(title: String, text: String, icon: ImageBitmap?) {
    if (SystemTray.isSupported()) {
      val tray = SystemTray.getSystemTray()
      tray.remove(tray.trayIcons.firstOrNull { it.toolTip == "SimpleX" })
      val trayIcon = TrayIcon(icon?.toAwtImage(), "SimpleX")
      trayIcon.isImageAutoSize = true
      tray.add(trayIcon)
      trayIcon.displayMessage(title, text, MessageType.INFO)
    } else {
      Log.e(TAG, "System tray not supported!")
    }
  }

  private fun macDisplayNotification(title: String, text: String, iconPath: String?) {
    Runtime.getRuntime().exec(arrayOf("osascript", "-e", """display notification "${text.replace("\"", "\\\"")}" with title "${title.replace("\"", "\\\"")}""""))
  }
}
