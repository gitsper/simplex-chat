package chat.simplex.common.views.call

import androidx.compose.runtime.Composable
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatModel.controller
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.*
import kotlinx.coroutines.sync.Mutex
import kotlinx.coroutines.sync.withLock

// Spec: spec/services/calls.md#ActiveCallView
@Composable
expect fun ActiveCallView()

private val callApiLock = Mutex()

// Sends WebRTC responses to the core in the order they are received: the core rejects ICE candidates
// sent before the offer or answer. Mutex is fair, and withBGApi starts coroutines in order on one thread.
fun withCallApi(action: suspend CoroutineScope.() -> Unit): Job = withBGApi { callApiLock.withLock { action() } }

fun activeCallWaitDeliveryReceipt(scope: CoroutineScope) = scope.launch(Dispatchers.Default) {
  for (msg in controller.messagesChannel) {
    val call = chatModel.activeCall.value
    if (call == null || call.callState > CallState.InvitationSent) break
    if (msg.rhId == call.remoteHostId &&
      msg is API.Result &&
      msg.res is CR.ChatItemsStatusesUpdated &&
      msg.res.chatItems.any {
        it.chatInfo.id == call.contact.id && it.chatItem.content is CIContent.SndCall && it.chatItem.meta.itemStatus is CIStatus.SndRcvd
      }
    ) {
      CallSoundsPlayer.startInCallSound(scope)
      break
    }
  }
}
