package chat.simplex.common.views.call

import android.app.KeyguardManager
import android.content.Context
import android.net.Uri
import android.telecom.DisconnectCause
import androidx.compose.runtime.snapshotFlow
import androidx.core.telecom.CallAttributesCompat
import androidx.core.telecom.CallControlResult
import androidx.core.telecom.CallControlScope
import androidx.core.telecom.CallsManager
import chat.simplex.common.model.CallOnLockScreen
import chat.simplex.common.model.NotificationPreviewMode
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.generalGetString
import chat.simplex.common.views.helpers.withBGApi
import chat.simplex.res.*
import kotlinx.coroutines.*
import kotlinx.coroutines.channels.Channel
import kotlinx.datetime.Clock
import kotlin.time.Duration.Companion.minutes

// Spec: spec/services/calls.md#CallTelecom
// Reports SimpleX calls to Android Telecom, so that the system treats them as calls: a phone call can't share
// the microphone with them, and headsets, cars and watches can answer and end them.
// The Telecom calls follow the app's call state (ChatModel), so a call can't stay in the system after it ended in the app.
// Ringing, call screen and audio routing stay in the app. Calls are not added to the system call log
// (self-managed calls are only logged with PhoneAccount.EXTRA_LOG_SELF_MANAGED_CALLS).
object CallTelecom {
  private data class SystemCall(val contactId: String, val name: String, val incoming: Boolean, val video: Boolean, val connected: Boolean)

  private class TelecomCall(val incoming: Boolean) {
    val actions = Channel<suspend CallControlScope.() -> CallControlResult>(Channel.UNLIMITED)
    var answered = false
    var connected = false
    // ended by Telecom (another call, headset, car, watch), the app is ending it too
    var endedBySystem = false
  }

  // accessed on the main thread only
  private val calls = mutableMapOf<String, TelecomCall>()
  private val scope = CoroutineScope(SupervisorJob() + Dispatchers.Main)

  private val callsManager: CallsManager? by lazy {
    try {
      CallsManager(androidAppContext).also {
        it.registerAppWithTelecom(CallsManager.CAPABILITY_BASELINE or CallsManager.CAPABILITY_SUPPORTS_VIDEO_CALLING)
      }
    } catch (e: Throwable) {
      Log.e(TAG, "CallTelecom: Telecom is not available: ${e.stackTraceToString()}")
      null
    }
  }

  fun start() {
    scope.launch {
      snapshotFlow { systemCalls() }.collect { update(it) }
    }
  }

  private fun systemCalls(): Map<String, SystemCall> {
    val previewHidden = chatModel.controller.appPrefs.notificationPreviewMode.get() == NotificationPreviewMode.HIDDEN.name
    fun name(displayName: String) = if (previewHidden) generalGetString(MR.strings.notification_preview_somebody) else displayName
    val systemCalls = mutableMapOf<String, SystemCall>()
    for (invitation in chatModel.callInvitations.values) {
      val contactId = invitation.contact.id
      // the same invitations ring in the app (CallManager.reportNewIncomingCall)
      if (invitation.user.showNotifications && (calls.containsKey(contactId) || Clock.System.now() - invitation.callTs <= 3.minutes)) {
        systemCalls[contactId] = SystemCall(contactId, name(invitation.contact.displayName), incoming = true, video = invitation.callType.media == CallMediaType.Video, connected = false)
      }
    }
    val call = chatModel.activeCall.value
    if (call != null && call.callState != CallState.Ended) {
      val contactId = call.contact.id
      systemCalls[contactId] = SystemCall(
        contactId,
        name(call.contact.displayName),
        incoming = call.callUUID != null,
        video = call.hasVideo,
        connected = call.callState == CallState.Connected || call.callState == CallState.Reconnecting
      )
    }
    return systemCalls
  }

  private fun update(systemCalls: Map<String, SystemCall>) {
    for ((contactId, telecomCall) in calls.toMap()) {
      if (!systemCalls.containsKey(contactId)) {
        calls.remove(contactId)
        if (!telecomCall.endedBySystem) {
          telecomCall.actions.trySend { disconnect(DisconnectCause(DisconnectCause.LOCAL)) }
        }
        telecomCall.actions.close()
      }
    }
    for (systemCall in systemCalls.values) {
      val telecomCall = calls[systemCall.contactId] ?: addCall(systemCall) ?: continue
      if (telecomCall.endedBySystem) continue
      val inApp = chatModel.activeCall.value?.contact?.id == systemCall.contactId
      if (telecomCall.incoming && inApp && !telecomCall.answered) {
        telecomCall.answered = true
        val callType = if (systemCall.video) CallAttributesCompat.CALL_TYPE_VIDEO_CALL else CallAttributesCompat.CALL_TYPE_AUDIO_CALL
        telecomCall.actions.trySend { answer(callType) }
      }
      if (!telecomCall.incoming && systemCall.connected && !telecomCall.connected) {
        telecomCall.connected = true
        telecomCall.actions.trySend { setActive() }
      }
    }
  }

  private fun addCall(systemCall: SystemCall): TelecomCall? {
    val manager = callsManager ?: return null
    val telecomCall = TelecomCall(systemCall.incoming)
    calls[systemCall.contactId] = telecomCall
    val attributes = CallAttributesCompat(
      displayName = systemCall.name,
      // the contact is not identified to the system
      address = Uri.fromParts("simplex", "call", null),
      direction = if (systemCall.incoming) CallAttributesCompat.DIRECTION_INCOMING else CallAttributesCompat.DIRECTION_OUTGOING,
      callType = if (systemCall.video) CallAttributesCompat.CALL_TYPE_VIDEO_CALL else CallAttributesCompat.CALL_TYPE_AUDIO_CALL,
      // no hold: answering a phone call ends this call, as the contact can't be told the call is on hold
      callCapabilities = 0
    )
    scope.launch {
      try {
        manager.addCall(
          attributes,
          onAnswer = { withContext(Dispatchers.Main) { answeredBySystem(systemCall.contactId, telecomCall) } },
          onDisconnect = { withContext(Dispatchers.Main) { endedBySystem(systemCall.contactId, telecomCall) } },
          onSetActive = {},
          onSetInactive = {}
        ) {
          launch {
            for (action in telecomCall.actions) {
              val result = action()
              Log.d(TAG, "CallTelecom: $result")
            }
          }
        }
      } catch (e: Throwable) {
        Log.e(TAG, "CallTelecom: call was not added or failed: ${e.stackTraceToString()}")
      }
    }
    return telecomCall
  }

  // a headset, car or watch answered the call
  private fun answeredBySystem(contactId: String, telecomCall: TelecomCall) {
    val invitation = chatModel.callInvitations[contactId]
    val keyguard = androidAppContext.getSystemService(Context.KEYGUARD_SERVICE) as KeyguardManager
    val canAccept = !keyguard.isKeyguardLocked || chatModel.controller.appPrefs.callOnLockScreen.get() == CallOnLockScreen.ACCEPT
    if (invitation == null || !canAccept) {
      // Telecom ends the call; the app keeps ringing until the call is accepted or rejected in the app
      telecomCall.endedBySystem = true
      throw IllegalStateException("call can't be accepted: invitation ${invitation != null}, can accept $canAccept")
    }
    telecomCall.answered = true
    platform.androidStartCallActivity(acceptCall = true, remoteHostId = invitation.remoteHostId, chatId = contactId)
  }

  // a phone call was answered instead, or a headset, car or watch ended the call
  private fun endedBySystem(contactId: String, telecomCall: TelecomCall) {
    // also after the app refused an answer: the call keeps ringing in the app
    if (calls[contactId] !== telecomCall || telecomCall.endedBySystem) return
    telecomCall.endedBySystem = true
    val call = chatModel.activeCall.value
    val invitation = chatModel.callInvitations[contactId]
    if (call != null && call.contact.id == contactId) {
      withBGApi { chatModel.callManager.endCall(call) }
    } else if (invitation != null) {
      chatModel.callManager.endCall(invitation)
    }
  }
}
