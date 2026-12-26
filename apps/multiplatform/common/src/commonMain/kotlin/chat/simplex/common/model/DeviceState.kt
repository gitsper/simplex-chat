package chat.simplex.common.model

import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.launch
import kotlinx.serialization.json.*

// Experimental (simplex-protocol E9): what the app knows about the other devices of the active profile.
// The core is asked with console commands and the JSON of the responses is read here,
// so that the prototype does not need its own response types in the app.

enum class DeviceMark { Waiting, Elsewhere, Here }

object DeviceState {
  // the active profile has other devices that the user confirmed
  val activeDevices = mutableStateOf(0)
  // null: this device is the main device of the active profile
  val mainDeviceId = mutableStateOf<Long?>(null)
  // the chats ("@1", "#2") of the active profile that another device has, and those with messages that wait
  val elsewhere = mutableStateOf<Set<String>>(emptySet())
  val waiting = mutableStateOf<Set<String>>(emptySet())
  // the names of the devices that have the chats of `elsewhere`, where this device knows them
  val holders = mutableStateOf<Map<String, String>>(emptyMap())

  // E9y: another device of the user removed this device from the active profile. The profile stays here to read:
  // it does not send, receive or connect, until the user deletes it here or adds this device to the profile again.
  val profileRemoved = mutableStateOf(false)
  // E9y: the IDs of all profiles of this app (not of a connected remote host) that were removed from this device,
  // for the mark in the user picker
  val removedUserIds = mutableStateOf<Set<Long>>(emptySet())

  // the profile was removed from this device: the user picker marks it
  fun isRemoved(u: User): Boolean = u.remoteHostId == null && u.userId in removedUserIds.value
  val removedLabel = "removed"

  val removedTitle = "Removed from this device"
  val removedShort = "This profile was removed from this device"
  val removedText =
    "This profile was removed from this device on your main device. Its chats are on your other devices now.\n\n" +
      "You can still read the messages that are here. This device does not send or receive in this profile, and it gets no new messages.\n\n" +
      "To use the profile here again, add this device on your main device (Your devices, Add a device): this device then gets a new copy of the profile. " +
      "You can delete this copy in Your devices, or in Your chat profiles. Deleting it here changes nothing on your other devices."
  val removedNotExpected =
    "If you did not remove this device yourself, check the main device of the profile: whoever has it removed this device."

  // The compose field of a chat of a removed profile: what it shows instead of the field, and the text of the
  // alert when the user taps it. null: the profile is not removed, or the chat is not of this app's own profile.
  fun cantSendReason(remoteHostId: Long?): Pair<String, String?>? =
    if (profileRemoved.value && remoteHostId == null) removedShort to removedText else null

  // Toasts of the devices feature are asked for inside withBGApi, on a background thread. On Android a toast can
  // only be made on a thread with a Looper (the app crashed with "Can't toast on a thread that has not called
  // Looper.prepare()"), so they are shown from the main thread.
  fun toast(text: String, timeout: Long = 2500L) {
    CoroutineScope(Dispatchers.Main).launch { showToast(text, timeout) }
  }

  // the name of the device that has the chat, or null: this device has it, or does not know which device has it
  fun holderName(chatId: String): String? = holders.value[chatId]?.takeIf { it.isNotBlank() }

  val thisIsMain: Boolean get() = mainDeviceId.value == null

  // the events of the core after which the state is read again
  private val eventTypes = setOf(
    "contactLease", "groupLease", "deviceHolds", "deviceMain", "deviceActive", "deviceRemoved", "deviceProfileCopied", "deviceConnected"
  )

  suspend fun cmd(c: String): Pair<JsonObject?, String?> {
    val r = try {
      chatModel.controller.sendCmd(null, CC.Console(c), log = false)
    } catch (e: Exception) {
      return null to (e.message ?: "error")
    }
    if (r is API.Result) {
      val res = r.res
      if (res is CR.Response) {
        return try {
          Json.parseToJsonElement(res.json).jsonObject to null
        } catch (e: Exception) {
          null to "bad response"
        }
      }
      return null to null
    }
    // the sentence of the core for an error of a command, without the names of its types
    if (r is API.Error) {
      val e = r.err
      val t = (e as? ChatError.ChatErrorChat)?.errorType
      return null to ((t as? ChatErrorType.CommandError)?.message ?: e.string)
    }
    return null to r.details
  }

  private fun JsonObject.strings(key: String): Set<String> =
    (this[key] as? JsonArray)?.mapNotNull { (it as? JsonPrimitive)?.contentOrNull }?.toSet() ?: emptySet()

  suspend fun refresh() {
    val userId = chatModel.currentUser.value?.userId
    if (userId == null || chatModel.remoteHostId() != null || chatModel.chatRunning.value != true) {
      clear()
      return
    }
    val (res, _) = cmd("/_device chats $userId")
    if (res == null || chatModel.currentUser.value?.userId != userId) {
      if (res == null) clear()
      return
    }
    activeDevices.value = (res["activeDevices"] as? JsonPrimitive)?.intOrNull ?: 0
    mainDeviceId.value = (res["mainDeviceId"] as? JsonPrimitive)?.longOrNull
    elsewhere.value = res.strings("elsewhere")
    waiting.value = res.strings("waiting")
    holders.value = (res["holders"] as? JsonObject)?.mapNotNull { (k, v) -> (v as? JsonPrimitive)?.contentOrNull?.let { k to it } }?.toMap() ?: emptyMap()
    profileRemoved.value = (res["profileRemoved"] as? JsonPrimitive)?.booleanOrNull ?: false
    removedUserIds.value = (res["removedUserIds"] as? JsonArray)?.mapNotNull { (it as? JsonPrimitive)?.longOrNull }?.toSet() ?: emptySet()
  }

  private fun clear() {
    activeDevices.value = 0
    mainDeviceId.value = null
    elsewhere.value = emptySet()
    waiting.value = emptySet()
    holders.value = emptyMap()
    profileRemoved.value = false
    removedUserIds.value = emptySet()
  }

  // A profile that other devices have was not deleted: what happened and what to do, or null for another error.
  fun profileNotDeletedText(err: String): String? = when {
    "could not give to your other device" in err ->
      "This device still has chats of this profile that it could not hand over to your other device.\n\nOpen SimpleX on the other device, keep both devices online and try again. If the other device is lost, remove it first in Your devices."
    "not sent to it yet" in err ->
      "The chats were handed over, but this device is offline and they have not reached your other device yet.\n\nTry again when this device is online."
    else -> null
  }

  fun onEvent(r: CR) {
    if (r is CR.Response && r.type in eventTypes) withBGApi {
      // the profile of the other device was copied to this device: the name and the chats of the profile changed
      if (r.type == "deviceProfileCopied") {
        val uId = chatModel.currentUser.value?.userId
        if (uId != null) kotlin.runCatching { chatModel.controller.changeActiveUser_(null, uId, null) }
      }
      refresh()
      // E9y: this device was removed from a profile, the active one or another one of the app: the user is told
      // once, when it happens (also when it happens while the app runs in the background: the alert waits)
      if (r.type == "deviceRemoved") {
        val removedUserId = kotlin.runCatching {
          ((Json.parseToJsonElement(r.json).jsonObject["user"] as? JsonObject)?.get("userId") as? JsonPrimitive)?.longOrNull
        }.getOrNull()
        val name = chatModel.users.firstOrNull { it.user.userId == removedUserId }?.user?.displayName
        AlertManager.shared.showAlertMsg(
          title = if (name.isNullOrEmpty()) removedTitle else "$name: removed from this device",
          text = removedText + "\n\n" + removedNotExpected
        )
      }
    }
  }

  // The mark of a chat in the list: only a chat with messages that wait for another device is marked.
  // (The marks of where each chat is, a phone or a desktop, were removed: they did not say which device, and
  // the user does not need to know it to use a chat. The chat info says where the chat is.)
  fun mark(chatId: String): DeviceMark? = when {
    activeDevices.value == 0 -> null
    !(chatId.startsWith("@") || chatId.startsWith("#")) -> null
    chatId in waiting.value -> DeviceMark.Waiting
    else -> null
  }

  // This device stops being used: the chats of all profiles go to their main devices.
  // Returns the number of connections given.
  suspend fun giveAllToMain(): Int {
    if (chatModel.chatRunning.value != true || chatModel.remoteHostId() != null) return 0
    var given = 0
    for (u in chatModel.users.toList()) {
      val (res, _) = cmd("/_device give ${u.user.userId}")
      given += (res?.get("given") as? JsonPrimitive)?.intOrNull ?: 0
    }
    if (given > 0) refresh()
    return given
  }
}
