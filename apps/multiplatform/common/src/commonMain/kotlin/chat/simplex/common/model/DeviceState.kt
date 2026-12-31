package chat.simplex.common.model

import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.generalGetString
import chat.simplex.common.views.helpers.withBGApi
import chat.simplex.res.*
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.launch
import kotlinx.serialization.json.*

// Experimental (simplex-protocol E9): what the app knows about the other devices of the active profile.
// The core is asked with console commands and the JSON of the responses is read here,
// so that the prototype does not need its own response types in the app.

enum class DeviceMark { Waiting, Elsewhere, Here }

// E9h3: a request for the older messages of a chat to the other devices of the user. Asking: the command was sent;
// Waiting: a device was asked (deviceName, when the core said which one); NoDevice: no device can be asked now;
// Failed: the core did not ask (the chat shows nothing, it is asked again later).
enum class HistoryWait { Asking, Waiting, NoDevice, Failed }
class HistoryAsk(val wait: HistoryWait, val deviceName: String?, val at: Long)

// E9h6 (H3): the file of a message that this device does not have, asked for from the other devices of the user.
// state is what the core said: asking (deviceName: the device asked), offline (that device is not online),
// downloading, unavailable (no device has the file), failed (no device answered now; the user can ask again).
class FileAsk(val state: String, val deviceName: String?)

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

  // E9h3: the older messages that the user asked for in a chat ("@1", "#2", "*3") by scrolling to the oldest
  // message that this device has, until a page of them came; the chats that no device has older messages of;
  // and the last chat that got a page that the user asked for, with the number of the page, for the open chat to
  // show the new messages.
  val historyAsks = mutableStateOf<Map<String, HistoryAsk>>(emptyMap())
  val historyComplete = mutableStateOf<Set<String>>(emptySet())
  val historyArrived = mutableStateOf<Pair<String, Long>?>(null)
  private var historyPages = 0L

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
    historyAsks.value = emptyMap()
    historyComplete.value = emptySet()
    historyArrived.value = null
  }

  // A profile that other devices have was not deleted: what happened and what to do, or null for another error.
  fun profileNotDeletedText(err: String): String? = when {
    "could not give to your other device" in err ->
      "This device still has chats of this profile that it could not hand over to your other device.\n\nOpen SimpleX on the other device, keep both devices online and try again. If the other device is lost, remove it first in Your devices."
    "not sent to it yet" in err ->
      "The chats were handed over, but this device is offline and they have not reached your other device yet.\n\nTry again when this device is online."
    else -> null
  }

  // E9h3: the user is at the oldest message of the chat that this device has: the other devices are asked for the
  // older ones (the history of other devices). The answer comes as the event deviceHistory (onHistoryEvent).
  // A request that waits is not sent again for a minute: it waits for the device that was asked, also while that
  // device is offline, and the core asks the next device when that one has nothing older.
  fun askHistory(chatInfo: ChatInfo) {
    if (activeDevices.value == 0 || chatModel.remoteHostId() != null || chatModel.chatRunning.value != true) return
    val chatRef = when (chatInfo) {
      is ChatInfo.Direct -> if (chatInfo.contact.activeConn != null) chatInfo.id else null
      is ChatInfo.Group -> if (chatInfo.groupChatScope == null) chatInfo.id else null
      is ChatInfo.Local -> chatInfo.id
      else -> null
    } ?: return
    if (chatRef in historyComplete.value) return
    val asked = historyAsks.value[chatRef]
    val now = System.currentTimeMillis()
    if (asked != null && (asked.wait == HistoryWait.Asking || now - asked.at < 60_000)) return
    historyAsks.value += chatRef to HistoryAsk(HistoryWait.Asking, asked?.deviceName, now)
    withBGApi {
      val (res, _) = cmd("/_device history $chatRef")
      val at = System.currentTimeMillis()
      if (res == null || (res["type"] as? JsonPrimitive)?.contentOrNull != "deviceHistory") {
        historyAsks.value += chatRef to HistoryAsk(HistoryWait.Failed, null, at)
        return@withBGApi
      }
      val complete = (res["historyComplete"] as? JsonPrimitive)?.booleanOrNull ?: false
      // the field of the device that was asked is "device_" in the response of the core
      val device = (res["device_"] ?: res["device"]) as? JsonObject
      val deviceName = (device?.get("deviceName") as? JsonPrimitive)?.contentOrNull?.takeIf { it.isNotBlank() }
      if (complete) {
        historyComplete.value += chatRef
        historyAsks.value -= chatRef
      } else if (historyAsks.value[chatRef]?.wait == HistoryWait.Asking) {
        // a page that came before this response already took the chat out of the map
        historyAsks.value += chatRef to HistoryAsk(if (device != null) HistoryWait.Waiting else HistoryWait.NoDevice, deviceName, at)
      }
    }
  }

  // E9h3: a page of older messages came from another device (the event deviceHistory, with chatInfo, the number of
  // messages, whether that device has older ones, and whether no device has older ones). The background copy of
  // the history makes these events for every chat: the open chat loads the messages only when the user asked for
  // them (askHistory), as the copy moves nothing in the chat and the list of chats.
  private fun onHistoryEvent(j: String) {
    val o = kotlin.runCatching { Json.parseToJsonElement(j).jsonObject }.getOrNull() ?: return
    // the response to the command has the same type and no number of messages: it is read in askHistory
    val items = (o["historyItems"] as? JsonPrimitive)?.intOrNull ?: return
    val userId = ((o["user"] as? JsonObject)?.get("userId") as? JsonPrimitive)?.longOrNull
    if (userId == null || userId != chatModel.currentUser.value?.userId) return
    val chatInfo = o["chatInfo"]?.let { kotlin.runCatching { json.decodeFromJsonElement(ChatInfo.serializer(), it) }.getOrNull() } ?: return
    val more = (o["historyMore"] as? JsonPrimitive)?.booleanOrNull ?: false
    val complete = (o["historyComplete"] as? JsonPrimitive)?.booleanOrNull ?: false
    val chatId = chatInfo.id
    val asked = historyAsks.value[chatId]
    when {
      complete -> {
        historyComplete.value += chatId
        historyAsks.value -= chatId
      }
      asked == null -> {}
      // the user asks for the next page when they are at the oldest message again
      more -> historyAsks.value -= chatId
      // that device has nothing older: the core asked the next device, the chat still waits
      else -> historyAsks.value += chatId to HistoryAsk(HistoryWait.Waiting, null, System.currentTimeMillis())
    }
    if (items > 0 && asked != null) historyArrived.value = chatId to ++historyPages
  }

  // E9h3: the line at the top of the open chat while older messages that the user asked for are on the way,
  // or null
  fun historyLine(chatId: String): String? {
    val asked = historyAsks.value[chatId] ?: return null
    val deviceName = asked.deviceName
    return when (asked.wait) {
      // the core answers at once for a chat that is complete: nothing is shown until it said that it asked
      HistoryWait.Asking -> if (deviceName != null) generalGetString(MR.strings.device_history_getting_from).format(deviceName) else null
      HistoryWait.Waiting ->
        if (deviceName != null) generalGetString(MR.strings.device_history_getting_from).format(deviceName)
        else generalGetString(MR.strings.device_history_getting)
      HistoryWait.NoDevice -> generalGetString(MR.strings.device_history_no_device)
      HistoryWait.Failed -> null
    }
  }

  // E9h6 (H3): the files that the user asked for from the other devices, by the id of the item
  val fileAsks = mutableStateOf<Map<Long, FileAsk>>(emptyMap())

  // E9h6 (H3): the user tapped a file of the open chat that this device cannot get from the file servers (its
  // description is missing or the servers no longer have it): the core asks the other devices of the user.
  // The answer, and later what the devices said, come as deviceFile (the response and the event).
  fun askFile(chatId: String, itemId: Long) {
    if (activeDevices.value == 0 || chatModel.remoteHostId() != null || chatModel.chatRunning.value != true) return
    if (fileAsks.value[itemId]?.state == "unavailable") return
    withBGApi {
      val (res, _) = cmd("/_device file $chatId $itemId")
      if (res != null && (res["type"] as? JsonPrimitive)?.contentOrNull == "deviceFile") onFileAnswer(res)
    }
  }

  // E9h7: the other devices are asked for a file only when the file servers do not have it (AUTH, or no file on the
  // server: the core keeps that error as its text), or when they were asked for it before (a download from a device
  // failed); as the core decides it (decideDeviceFile)
  fun canAskFile(e: FileError, itemId: Long): Boolean =
    e is FileError.Auth || (e is FileError.Other && e.fileError.contains("XFTP") && e.fileError.contains("NO_FILE")) || fileAsks.value.containsKey(itemId)

  private fun onFileAnswer(o: JsonObject) {
    val userId = ((o["user"] as? JsonObject)?.get("userId") as? JsonPrimitive)?.longOrNull
    if (userId == null || userId != chatModel.currentUser.value?.userId) return
    val itemId = (o["deviceFileItemId"] as? JsonPrimitive)?.longOrNull ?: return
    val state = (o["deviceFileState"] as? JsonPrimitive)?.contentOrNull ?: return
    val device = (o["device_"] ?: o["device"]) as? JsonObject
    val deviceName = (device?.get("deviceName") as? JsonPrimitive)?.contentOrNull?.takeIf { it.isNotBlank() }
    // the file is here: the item shows it as any file
    fileAsks.value = if (state == "here") fileAsks.value - itemId else fileAsks.value + (itemId to FileAsk(state, deviceName))
  }

  // E9h6 (H3): the line under a file that the user asked for from the other devices, or null
  fun fileLine(itemId: Long): String? {
    val asked = fileAsks.value[itemId] ?: return null
    val name = asked.deviceName ?: generalGetString(MR.strings.device_file_other_device)
    return when (asked.state) {
      "asking" -> generalGetString(MR.strings.device_file_getting_from).format(name)
      "downloading" -> if (asked.deviceName != null) generalGetString(MR.strings.device_file_getting_from).format(name) else null
      "offline" -> generalGetString(MR.strings.device_file_offline).format(name)
      "unavailable" -> generalGetString(MR.strings.device_file_unavailable)
      else -> null
    }
  }

  fun onEvent(r: CR) {
    if (r is CR.Response && r.type == "deviceHistory") {
      onHistoryEvent(r.json)
      return
    }
    if (r is CR.Response && r.type == "deviceFile") {
      kotlin.runCatching { Json.parseToJsonElement(r.json).jsonObject }.getOrNull()?.let { onFileAnswer(it) }
      return
    }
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
