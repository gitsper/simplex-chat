package chat.simplex.common.views.call

import android.Manifest
import android.app.KeyguardManager
import android.content.Context
import android.content.pm.PackageManager
import android.media.AudioDeviceInfo
import android.net.Uri
import android.telecom.DisconnectCause
import androidx.compose.runtime.*
import androidx.core.content.ContextCompat
import androidx.core.telecom.CallAttributesCompat
import androidx.core.telecom.CallControlResult
import androidx.core.telecom.CallControlScope
import androidx.core.telecom.CallEndpointCompat
import androidx.core.telecom.CallsManager
import chat.simplex.common.AppLock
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
    val endpoints = mutableStateOf<List<CallEndpointCompat>>(emptyList())
  }

  // accessed on the main thread only
  private val calls = mutableMapOf<String, TelecomCall>()
  private val scope = CoroutineScope(SupervisorJob() + Dispatchers.Main)
  // the Telecom call of the app's active call, which routes its audio
  private var audioCall: TelecomCall? by mutableStateOf(null)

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
    audioCall = chatModel.activeCall.value?.contact?.id?.let { calls[it] }?.takeIf { !it.endedBySystem }
  }

  // Telecom routes the audio of its calls, overriding AudioManager.setCommunicationDevice,
  // so the audio devices of the call are selected through Telecom (CallAudioDeviceManager.kt)
  fun routesAudio(): Boolean = audioCall?.endpoints?.value?.isNotEmpty() == true

  fun audioEndpoint(device: AudioDeviceInfo): CallEndpointCompat? {
    val endpoints = audioCall?.endpoints?.value ?: return null
    fun endpoint(type: Int) = endpoints.firstOrNull { it.type == type }
    return when (device.type) {
      AudioDeviceInfo.TYPE_BUILTIN_EARPIECE -> endpoint(CallEndpointCompat.TYPE_EARPIECE)
      AudioDeviceInfo.TYPE_BUILTIN_SPEAKER -> endpoint(CallEndpointCompat.TYPE_SPEAKER)
      AudioDeviceInfo.TYPE_WIRED_HEADSET, AudioDeviceInfo.TYPE_WIRED_HEADPHONES, AudioDeviceInfo.TYPE_USB_HEADSET -> endpoint(CallEndpointCompat.TYPE_WIRED_HEADSET)
      AudioDeviceInfo.TYPE_BLUETOOTH_SCO, AudioDeviceInfo.TYPE_BLE_HEADSET, AudioDeviceInfo.TYPE_HEARING_AID -> {
        val bluetooth = endpoints.filter { it.type == CallEndpointCompat.TYPE_BLUETOOTH }
        bluetooth.firstOrNull { it.name.toString() == device.productName.toString() } ?: bluetooth.singleOrNull()
      }
      else -> null
    }
  }

  fun selectAudioDevice(device: AudioDeviceInfo): Boolean {
    val call = audioCall ?: return false
    val endpoint = audioEndpoint(device) ?: return false
    call.actions.trySend { requestEndpointChange(endpoint) }
    return true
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
      // no hold yet: answering a phone call ends this call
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
            availableEndpoints.collect {
              Log.i(TAG, "CallTelecom: endpoints ${it.map { e -> e.type }}")
              telecomCall.endpoints.value = it
            }
          }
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
    val locked = keyguard.isKeyguardLocked
    val canAccept = !locked || chatModel.controller.appPrefs.callOnLockScreen.get() == CallOnLockScreen.ACCEPT
    // Android doesn't let the app open the call screen from background, so the call starts without it,
    // with the microphone permission granted before and without the camera.
    // On the lock screen the phone may be in a pocket, so the call screen is closed (CallActivity.kt)
    val withScreen = isAppOnForeground && !locked
    val canStart = withScreen || ContextCompat.checkSelfPermission(androidAppContext, Manifest.permission.RECORD_AUDIO) == PackageManager.PERMISSION_GRANTED
    if (invitation == null || !canAccept || !canStart) {
      // Telecom ends the call; the app keeps ringing until the call is accepted or rejected in the app.
      // Telecom made the call active already, and it would stay active after an exception, keeping Bluetooth audio in call mode
      Log.e(TAG, "CallTelecom: call can't be accepted: invitation ${invitation != null}, can accept $canAccept, can start $canStart")
      telecomCall.endedBySystem = true
      telecomCall.actions.trySend { disconnect(DisconnectCause(DisconnectCause.LOCAL)) }
      return
    }
    telecomCall.answered = true
    AppLock.recheckAuthState()
    // with the app in foreground, the call screen opens when the call is accepted (App.kt), or it is open already (lock screen)
    chatModel.callManager.acceptIncomingCall(invitation, camera = withScreen, withScreen = withScreen)
    if (!withScreen) activeCallStartWithoutScreen(contactId)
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
