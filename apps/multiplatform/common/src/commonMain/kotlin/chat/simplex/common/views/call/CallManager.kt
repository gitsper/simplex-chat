package chat.simplex.common.views.call

import chat.simplex.common.AppLock
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.datetime.Clock
import kotlin.time.Duration.Companion.minutes

class CallManager(val chatModel: ChatModel) {
  fun reportNewIncomingCall(invitation: RcvCallInvitation) {
    Log.d(TAG, "CallManager.reportNewIncomingCall")
    with (chatModel) {
      callInvitations[invitation.contact.id] = invitation
      if (invitation.user.showNotifications) {
        if (Clock.System.now() - invitation.callTs <= 3.minutes) {
          invitation.sentNotification = ntfManager.notifyCallInvitation(invitation)
          activeCallInvitation.value = invitation
        } else {
          val contact = invitation.contact
          ntfManager.displayNotification(user = invitation.user, chatId = contact.id, displayName = contact.displayName, msgText = invitation.callTypeText)
        }
      }
    }
  }

  // Android: withScreen = false when the call is answered without the call screen (CallTelecom.kt)
  fun acceptIncomingCall(invitation: RcvCallInvitation, camera: Boolean = true, withScreen: Boolean = true) = withBGApi {
    val call = chatModel.activeCall.value
    val contactInfo = chatModel.controller.apiContactInfo(invitation.remoteHostId, invitation.contact.contactId)
    val profile = contactInfo?.second ?: invitation.user.profile.toProfile()
    // In case the same contact calling while previous call didn't end yet (abnormal ending of call from the other side)
    if (call == null || (call.remoteHostId == invitation.remoteHostId && call.contact.id == invitation.contact.id)) {
      justAcceptIncomingCall(invitation = invitation, profile, camera, withScreen)
    } else {
      chatModel.switchingCall.value = true
      try {
        endCall(call = call)
        justAcceptIncomingCall(invitation = invitation, profile, camera, withScreen)
      } finally {
        chatModel.switchingCall.value = false
      }
    }
  }

  private fun justAcceptIncomingCall(invitation: RcvCallInvitation, userProfile: Profile, camera: Boolean, withScreen: Boolean) {
    with (chatModel) {
      activeCall.value?.androidCallState?.close()
      activeCall.value = Call(
        remoteHostId = invitation.remoteHostId,
        userProfile = userProfile,
        contact = invitation.contact,
        callUUID = invitation.callUUID,
        callState = CallState.InvitationAccepted,
        initialCallType = invitation.callType.media,
        localMediaSources = CallMediaSources(mic = true, camera = camera && invitation.callType.media == CallMediaType.Video),
        hasSharedKey = invitation.sharedKey != null,
        androidCallState = platform.androidCreateActiveCallState()
      )
      // the call screen is opened from the app (ActiveCallInteractiveArea)
      if (!withScreen) activeCallViewIsCollapsed.value = true
      showCallView.value = true
      val useRelay = controller.appPrefs.webrtcPolicyRelay.get()
      val iceServers = getIceServers()
      callCommand.add(WCallCommand.Start(
        media = invitation.callType.media,
        aesKey = invitation.sharedKey,
        iceServers = iceServers,
        relay = useRelay,
        canReconnect = invitation.contact.callReconnectSupported,
        camera = camera,
        capabilities = invitation.callType.capabilities
      ))
      callInvitations.remove(invitation.contact.id)
      if (invitation.contact.id == activeCallInvitation.value?.contact?.id) {
        activeCallInvitation.value = null
        // without the call screen, Android allows the microphone in background while the call has a notification,
        // so the call service cancels it once it shows its own (CallService.kt)
        if (withScreen) ntfManager.cancelCallNotification()
      }
    }
  }

  suspend fun endCall(call: Call) {
    with(chatModel) {
      // If there is active call currently and it's with other contact, don't interrupt it
      if (activeCall.value != null && !(activeCall.value?.remoteHostId == call.remoteHostId && activeCall.value?.contact?.id == call.contact.id)) return

      // Don't destroy WebView if you plan to accept next call right after this one
      if (!switchingCall.value) {
        AppLock.appWasHidden()
        showCallView.value = false
        activeCall.value?.androidCallState?.close()
        activeCall.value = null
        activeCallViewIsCollapsed.value = false
        platform.androidCallEnded()
      }
      if (call.callState == CallState.Ended) {
        Log.d(TAG, "CallManager.endCall: call ended")
      } else {
        Log.d(TAG, "CallManager.endCall: ending call...")
        //callCommand.add(WCallCommand.End)
        controller.apiEndCall(call.remoteHostId, call.contact)
      }
    }
  }

  fun endCall(invitation: RcvCallInvitation) {
    with (chatModel) {
      callInvitations.remove(invitation.contact.id)
      if (invitation.contact.id == activeCallInvitation.value?.contact?.id) {
        activeCallInvitation.value = null
        ntfManager.cancelCallNotification()
      }
      withBGApi {
        if (!controller.apiRejectCall(invitation.remoteHostId, invitation.contact)) {
          Log.e(TAG, "apiRejectCall error")
        }
      }
    }
  }

  fun reportCallRemoteEnded(invitation: RcvCallInvitation) {
    if (chatModel.activeCallInvitation.value?.contact?.id == invitation.contact.id) {
      chatModel.activeCallInvitation.value = null
      ntfManager.cancelCallNotification()
    }
  }
}
