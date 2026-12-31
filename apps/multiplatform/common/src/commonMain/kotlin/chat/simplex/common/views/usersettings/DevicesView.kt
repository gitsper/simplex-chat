package chat.simplex.common.views.usersettings

import SectionBottomSpacer
import SectionDividerSpaced
import SectionItemView
import SectionTextFooter
import SectionView
import TextIconSpaced
import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.newchat.QRCodeScanner
import chat.simplex.common.views.newchat.SimpleXLinkQRCode
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.serialization.json.*

// Experimental (simplex-protocol E9): the other devices of the user for the active profile.
// The screen talks to the core with console commands and reads the JSON of the responses (DeviceState.cmd),
// so that the prototype does not need its own response types in the app.
//
// The screen has the state first (where the profile is, which device is the main device, where the chats are),
// then the devices, then what the user can do, then the one setting. Adding a device and connecting this device
// are screens of their own, each with its steps, and the pictures to compare are shown where the user is.

private const val SEEN_JUST_NOW_SECS = 120L

private data class DeviceRow(val id: Long, val name: String, val status: String, val localVerified: Boolean, val peerVerified: Boolean, val lastSeen: String? = null, val routerQueueFull: Boolean = false, val waiting: Int = 0, val unreachable: Boolean = false) {
  val title: String get() = name.ifEmpty { "Device $id" }
  val active: Boolean get() = status == "active"
  // the user removed the device here and it did not leave yet (it is offline)
  val removing: Boolean get() = status == "removing"
  // E9f3e: the user removed the device without it (it is lost); the core lists it only until the router of the device
  // accepted the notice of the removal
  val forgotten: Boolean get() = status == "forgotten"
  // E9f3d: the notice of the removal waits for the router of the device, which refuses it: its queue is full
  // (the field is not there in the JSON of a core before it)
  val waitsForRouter: Boolean get() = (removing || forgotten) && routerQueueFull
  // E9f3b: the router of the device refuses the notice of a takeover or a removal (AUTH), and the device was not
  // removed without it: what waits for the notice ends when the router accepts it, or when the user removes the
  // device here (only if it is off or wiped). The field is not there in the JSON of a core before it.
  val cantBeReached: Boolean get() = unreachable && !forgotten
  val cantBeReachedText: String get() = generalGetString(MR.strings.device_cant_be_reached).format(title)
  // seconds since this device last heard from the device; null: never
  private val lastSeenSecs: Long?
    get() = lastSeen?.let { runCatching { kotlinx.datetime.Instant.parse(it) }.getOrNull() }?.let { (kotlinx.datetime.Clock.System.now() - it).inWholeSeconds }
  val seenJustNow: Boolean get() = lastSeenSecs?.let { it < SEEN_JUST_NOW_SECS } ?: false
  // when this device last heard from the device, in words; null: never
  val lastSeenText: String? get() {
    val secs = lastSeenSecs ?: return null
    return when {
      secs < SEEN_JUST_NOW_SECS -> "Seen just now"
      secs < 3600 -> "Seen ${secs / 60} min ago"
      secs < 2 * 86400 -> "Seen ${secs / 3600} h ago"
      else -> "Seen ${secs / 86400} days ago"
    }
  }
  val needsCode: Boolean get() = status == "connected"
  // E9w: the messages for the device that wait on this device until the device acknowledges them (Device.waiting)
  val waitingText: String
    get() = if (waiting == 1) generalGetString(MR.strings.device_one_message_waiting) else generalGetString(MR.strings.device_messages_waiting).format(waiting)
  // in the list only when the device was not seen just now: messages on their way to an online device are not shown
  val waitingInList: String? get() = waitingText.takeIf { waiting > 0 && !seenJustNow }
}

private data class DevicesInfo(
  val devices: List<DeviceRow> = emptyList(),
  val enabled: Boolean = false,
  val mainDeviceId: Long? = null,
  val chatCount: Int = 0,
  val chatsElsewhere: Int = 0,
  val links: Map<Long, DeviceLink> = emptyMap(),
  // another device removed this device from the profile (E9y)
  val profileRemoved: Boolean = false,
  // E9h7 (H4): on the main device, the files of the messages that it did not fetch (over its limit, or that expired
  // before any device fetched them)
  val filesNotFetched: Int = 0,
  val loaded: Boolean = false
) {
  val activeDevices: List<DeviceRow> get() = devices.filter { it.active }
  val thisIsMain: Boolean get() = mainDeviceId == null
  // the core does not know which device is the main device (-1): it left or was removed without giving its role
  val mainKnown: Boolean get() = mainDeviceId == null || devices.any { it.id == mainDeviceId }
  val mainName: String
    get() = when (val m = mainDeviceId) {
      null -> "This device"
      else -> devices.firstOrNull { it.id == m }?.title ?: "Not known"
    }
}

private fun JsonObject.str(key: String): String? = (this[key] as? JsonPrimitive)?.contentOrNull

private fun JsonObject.bool(key: String): Boolean = (this[key] as? JsonPrimitive)?.booleanOrNull ?: false

private fun JsonObject.int(key: String): Int = (this[key] as? JsonPrimitive)?.intOrNull ?: 0

private fun JsonObject.long(key: String): Long? = (this[key] as? JsonPrimitive)?.longOrNull

private fun deviceRow(el: JsonElement?): DeviceRow? {
  val o = el as? JsonObject ?: return null
  val id = o.long("deviceId") ?: return null
  return DeviceRow(id, o.str("deviceName") ?: "", o.str("deviceStatus") ?: "", o.bool("localVerified"), o.bool("peerVerified"), o.str("lastSeen"), o.bool("routerQueueFull"), o.int("waiting"), o.bool("unreachable"))
}

private suspend fun loadDevices(userId: Long): DevicesInfo? =
  devicesInfoOf(DeviceState.cmd("/_devices $userId").first)?.let { i ->
    // E9h7 (H4): the main device is the archive of the files of the profile
    val a = if (i.thisIsMain && i.activeDevices.isNotEmpty()) DeviceState.cmd("/_device archive $userId").first else null
    if (a != null && a.str("type") == "deviceArchive") i.copy(filesNotFetched = a.int("filesNotFetched")) else i
  }

// The list of the devices in a response of the core (/_devices, /_device switch all), or null when it is not there.
private fun devicesInfoOf(res: JsonObject?): DevicesInfo? {
  if (res == null) return null
  val arr = res["devices"] as? JsonArray ?: return null
  return DevicesInfo(
    devices = arr.mapNotNull { deviceRow(it) },
    enabled = res.bool("enabled"),
    mainDeviceId = res.long("mainDeviceId"),
    chatCount = res.int("chatCount"),
    chatsElsewhere = res.int("chatsElsewhere"),
    links = (res["deviceLinks"] as? JsonArray)?.mapNotNull { el ->
      val o = el as? JsonObject
      val id = o?.long("deviceId")
      val l = deviceLinkOf(o)
      if (id != null && l != null) id to l else null
    }?.toMap() ?: emptyMap(),
    profileRemoved = res.bool("profileRemoved"),
    loaded = true
  )
}

// The connection between this device and another device of the profile: the routers of each direction,
// and whether its receiving address is being changed.
private data class DeviceLink(val receivingVia: List<String>, val sendingVia: List<String>, val changing: Boolean, val canStop: Boolean)

// the host of a router address (smp://key@host1,host2:port): the first host, without the key and the port
private fun routerHost(addr: String): String {
  val host = addr.substringAfter('@').substringBefore(',')
  // an IPv6 address is in brackets and has colons of its own
  return if (host.startsWith("[") && "]" in host) host.substringBefore(']') + "]" else host.substringBefore(':')
}

private fun routerNames(hosts: List<String>): String = hosts.joinToString(", ").ifEmpty { "—" }

private fun deviceLinkOf(res: JsonObject?): DeviceLink? {
  val stats = res?.get("connectionStats") as? JsonObject ?: return null
  val rcv = (stats["rcvQueuesInfo"] as? JsonArray)?.mapNotNull { it as? JsonObject } ?: emptyList()
  val snd = (stats["sndQueuesInfo"] as? JsonArray)?.mapNotNull { it as? JsonObject } ?: emptyList()
  return DeviceLink(
    receivingVia = rcv.mapNotNull { it.str("rcvServer") }.map(::routerHost).filter { it.isNotEmpty() }.distinct(),
    sendingVia = snd.mapNotNull { it.str("sndServer") }.map(::routerHost).filter { it.isNotEmpty() }.distinct(),
    changing = rcv.any { it.str("rcvSwitchStatus") != null },
    canStop = rcv.any { it.bool("canAbortSwitch") }
  )
}

private suspend fun loadDeviceLink(userId: Long, deviceId: Long): DeviceLink? =
  deviceLinkOf(DeviceState.cmd("/_device link $userId $deviceId").first)

// What the user reads when a command did not work: what happened and what to do, in plain words.
private fun humanError(err: String): String = when {
  "did not give them" in err ->
    "Your other device still has some chats of this profile and did not hand them over.\n\nOpen SimpleX on that device, keep both devices online and try again."
  "could not give to your other device" in err ->
    "This device still has chats that it could not hand over to your other device.\n\nOpen SimpleX on the other device, keep both devices online and try again. Nothing was deleted."
  "not sent to it yet" in err ->
    "The chats were handed over, but this device is offline and they have not reached your other device yet.\n\nNothing was deleted. Try again when this device is online."
  "is being made the main device" in err ->
    "Another device is being made the main device, and your devices have not all confirmed it yet. No device can be added or removed until then.\n\nKeep your devices online and wait. To stop the change, choose \"Make it the main device\" for that device again, then \"Stop the change\"."
  "the main device was not changed" in err ->
    "The main device was not changed: one of your devices is not connected to the device that you chose, or the change was stopped."
  "has to be a device of this profile that you confirmed" in err ->
    "Only a device that you confirmed with the pictures can be the main device."
  "devices are not supported" in err ->
    "Other devices are not available with this database."
  "differentActiveUser" in err || "different active user" in err ->
    "Switch to this profile first, then try again."
  "already switching" in err ->
    "The receiving address is already being changed. Wait until that change has finished."
  "abortConnectionSwitch" in err && ("not allowed" in err || "no rcv queues left" in err) ->
    "The change cannot be stopped any more: it is finished or about to finish."
  "send prohibited" in err ->
    "The connection to your other device is agreeing its encryption again. Try again when both devices have been online for a moment."
  "not duplex" in err ->
    "The connection to your other device is not ready yet. Keep both devices online and try again."
  "timeout" in err.lowercase() ->
    "It took too long. Check that this device is online and try again."
  else -> {
    // the sentence of the core, as a sentence
    val s = err.removePrefix("error ").trim()
    if (s.isEmpty()) "Something went wrong. Try again." else s.replaceFirstChar { it.uppercase() } + if (s.endsWith(".")) "" else "."
  }
}

private fun showError(err: String) {
  AlertManager.shared.showAlertMsg(title = "That didn't work", text = humanError(err))
}

// What a longer action is doing now: shown on the screens of the devices while it runs.
// Several actions can run at once (two devices that are removed): each has its own line, and the end of one does
// not hide the other.
private val deviceProgress = mutableStateOf<List<Pair<Long, String>>>(emptyList())
private var deviceProgressId = 0L

private suspend fun <T> withProgress(text: String, action: suspend () -> T): T {
  val id = ++deviceProgressId
  deviceProgress.value = deviceProgress.value + (id to text)
  try {
    return action()
  } finally {
    deviceProgress.value = deviceProgress.value.filter { it.first != id }
  }
}

@Composable
private fun ProgressSection() {
  val texts = deviceProgress.value
  if (texts.isNotEmpty()) {
    SectionView {
      texts.forEach { (_, text) ->
        Row(Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF), verticalAlignment = Alignment.CenterVertically) {
          CircularProgressIndicator(Modifier.size(18.dp), color = MaterialTheme.colors.secondary, strokeWidth = 2.dp)
          Spacer(Modifier.width(DEFAULT_PADDING_HALF))
          Text(text, fontSize = 14.sp, color = MaterialTheme.colors.secondary)
        }
      }
    }
  }
}

// The answer of the core when the device is not the main device yet: it waits for the devices that did not confirm.
private fun mainPending(res: JsonObject?): Boolean = res?.get("waitingDevices") is JsonArray

// The change of the main device goes on in the core. The user can stop it: it also stops when a device is lost,
// until that device is removed.
private fun showMainPending(userId: Long, d: DeviceRow, res: JsonObject?, onChange: () -> Unit) {
  val names = (res?.get("waitingDevices") as? JsonArray)?.mapNotNull { deviceRow(it)?.title }.orEmpty()
  AlertManager.shared.showAlertDialog(
    title = "Waiting for your devices",
    text = "${d.title} becomes the main device when all your devices have confirmed the change." +
      (if (names.isEmpty()) "" else "\n\nStill waiting for: ${names.joinToString(", ")}. Open SimpleX on them.") +
      "\n\nUntil then no device can be added or removed. If a device is lost, stop the change and remove that device first.",
    confirmText = "Keep waiting",
    dismissText = "Stop the change",
    onDismiss = {
      withBGApi {
        val (_, err) = DeviceState.cmd("/_device main $userId 0")
        if (err != null) showError(err)
        onChange()
        DeviceState.refresh()
      }
    }
  )
}

// After the main device changed: shows how many chats still have to move, until they moved or for 20 seconds.
private suspend fun followMove(userId: Long, toThisDevice: Boolean, name: String) {
  for (n in 1..20) {
    val i = loadDevices(userId) ?: break
    val left = if (toThisDevice) i.chatsElsewhere else (i.chatCount - i.chatsElsewhere).coerceAtLeast(0)
    if (left == 0) break
    val text = if (toThisDevice) "Waiting for your other devices to hand over their chats: $left left" else "Moving chats to $name: $left left"
    deviceProgress.value = deviceProgress.value.filter { it.first != -1L } + (-1L to text)
    delay(1000)
  }
  deviceProgress.value = deviceProgress.value.filter { it.first != -1L }
}

@Composable
fun DevicesView() {
  val userId = remember { chatModel.currentUser.value?.userId }
  val profileName = remember { chatModel.currentUser.value?.displayName ?: "" }
  val info = remember { mutableStateOf(DevicesInfo()) }

  suspend fun reload() {
    if (userId != null) loadDevices(userId)?.let { info.value = it }
  }

  LaunchedEffect(Unit) {
    while (true) {
      reload()
      delay(3000)
    }
  }

  ColumnWithScrollBar {
    AppBarTitle("Your devices")
    ProgressSection()
    if (userId == null) return@ColumnWithScrollBar
    val i = info.value
    val others = i.activeDevices

    // 0. the profile was removed from this device: what happened and what the user can do, nothing else
    if (i.profileRemoved) {
      RemovedProfileSections(userId, profileName)
      SectionBottomSpacer()
      return@ColumnWithScrollBar
    }

    // 1. the state
    SectionView {
      SectionItemView {
        Column(Modifier.padding(vertical = DEFAULT_PADDING_HALF)) {
          Text(profileName, fontWeight = FontWeight.Medium, fontSize = 18.sp)
          Text(
            when {
              !i.loaded -> ""
              others.isEmpty() -> "Only on this device"
              others.size == 1 -> "On this device and ${others[0].title}"
              else -> "On this device and ${others.size} other devices"
            },
            color = MaterialTheme.colors.secondary,
            fontSize = 14.sp
          )
        }
      }
      if (others.isNotEmpty()) {
        StateRow(painterResource(MR.images.ic_star), "Main device", i.mainName)
        StateRow(painterResource(if (appPlatform.isDesktop) MR.images.ic_desktop else MR.images.ic_smartphone), "Chats on this device", "${(i.chatCount - i.chatsElsewhere).coerceAtLeast(0)} of ${i.chatCount}")
        if (i.thisIsMain && i.filesNotFetched > 0) {
          StateRow(painterResource(MR.images.ic_download), "Files not fetched", "${i.filesNotFetched}")
        }
      }
    }
    if (others.isNotEmpty()) {
      SectionTextFooter(
        if (i.thisIsMain) "The main device keeps your chats while you do not use the other devices. A chat moves to the device where you write."
        else if (!i.mainKnown) "This device does not know which device is the main device: it may have left the profile. Until one of your devices is the main device, no device can be added or removed, and the chats stay where they are. If the main device is lost, open one of the devices below and make this device the main device."
        else "A chat moves to this device when you write in it. This device gives its chats back to ${i.mainName} when you leave the app."
      )
    }

    // 2. a device that waits for the pictures to be compared
    i.devices.filter { it.needsCode }.forEach { d ->
      SectionDividerSpaced()
      ConfirmDeviceSection(userId, d) { withBGApi { reload() } }
    }

    // 3. the devices
    SectionDividerSpaced()
    SectionView("DEVICES") {
      DeviceItem(painterResource(if (appPlatform.isDesktop) MR.images.ic_desktop else MR.images.ic_smartphone), "This device", if (others.isEmpty()) "" else if (i.thisIsMain) "Main device" else "", null, null)
      i.devices.forEach { d ->
        val status = when {
          d.cantBeReached -> d.cantBeReachedText
          d.waitsForRouter -> stringResource(MR.strings.device_removal_waits_for_router)
          d.removing -> "Being removed: it leaves when it is online"
          d.forgotten -> "Being removed: its chats are on this device"
          d.active && i.mainDeviceId == d.id -> listOfNotNull("Main device", d.lastSeenText, d.waitingInList).joinToString(" · ")
          d.active -> listOfNotNull(d.lastSeenText ?: "Connected", d.waitingInList).joinToString(" · ")
          d.needsCode && d.localVerified -> "Confirm the pictures on the other device too"
          d.needsCode -> "Compare the pictures to finish"
          d.status == "invited" -> "The link was not used yet"
          d.status == "joined" -> "Connecting…"
          else -> d.status
        }
        // one line for each direction, so that a long name of a router is cut and does not push the other one away
        val routers = i.links[d.id]?.takeIf { d.active }?.let { l ->
          listOfNotNull(
            "Receiving via ${routerNames(l.receivingVia)}",
            "Sending via ${routerNames(l.sendingVia)}",
            if (l.changing) "The receiving address is being changed…" else null
          )
        }
        DeviceItem(painterResource(MR.images.ic_desktop), d.title, status, routers) {
          ModalManager.start.showModalCloseable { close ->
            DeviceDetailsView(userId, d, i, close) { withBGApi { reload() } }
          }
        }
      }
    }

    // 4. what the user can do
    SectionDividerSpaced()
    SectionView {
      if (i.enabled) {
        SettingsActionItem(painterResource(MR.images.ic_add), "Add a device", click = {
          ModalManager.start.showModalCloseable { close -> AddDeviceView(userId, close) }
        }, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
      }
      SettingsActionItem(painterResource(MR.images.ic_qr_code_scanner), "Use a profile from another device here", click = {
        ModalManager.start.showModalCloseable { close -> ConnectDeviceView(userId, close) }
      }, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
      if (others.isNotEmpty()) {
        SettingsActionItem(painterResource(MR.images.ic_restart_alt), "Change all receiving addresses", click = {
          AlertManager.shared.showAlertDialog(
            title = "Change the receiving addresses?",
            text = "This device will receive from each of your other devices at a new address, on another router if you have more than one. The devices have to be online for the change to finish. Your chats are not changed.",
            confirmText = "Change",
            onConfirm = {
              withBGApi {
                val (res, e) = withProgress("Changing the receiving addresses…") { DeviceState.cmd("/_device switch all $userId") }
                // the response is the list of the devices, with the connections that are being changed now
                val changed = devicesInfoOf(res)
                if (changed != null) info.value = changed
                when {
                  e != null -> showError(e)
                  changed == null -> showError("")
                  else -> {
                    val n = changed.activeDevices.count { changed.links[it.id]?.changing == true }
                    toast(
                      when (n) {
                        0 -> "The receiving addresses are being changed."
                        1 -> "Changing the receiving address for 1 device. It finishes when the device is online."
                        else -> "Changing the receiving addresses for $n devices. It finishes when they are online."
                      },
                      4000L
                    )
                  }
                }
                if (changed == null) reload()
              }
            }
          )
        }, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
      }
      if (others.isNotEmpty() && !i.thisIsMain && i.mainKnown) {
        SettingsActionItem(painterResource(MR.images.ic_restart_alt), "Give the chats back to ${i.mainName} now", click = {
          withBGApi {
            val (res, err) = withProgress("Handing the chats over to ${i.mainName}…") { DeviceState.cmd("/_device give $userId") }
            if (err != null) showError(err) else {
              val n = res?.int("given") ?: 0
              toast(if (n > 0) "The chats were given to ${i.mainName}." else "This device has no chats to give.")
            }
            reload()
            DeviceState.refresh()
          }
        }, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
      }
    }
    if (!i.enabled && i.loaded) {
      SectionTextFooter("To add a device to $profileName, allow other devices below.")
    }

    // 5. the setting
    SectionDividerSpaced()
    SectionView("EXPERIMENTAL") {
      PreferenceToggle("Allow other devices for $profileName", checked = i.enabled, disabled = !i.loaded) { on ->
        withBGApi {
          val (_, err) = DeviceState.cmd("/_device mode $userId ${if (on) "on" else "off"}")
          if (err != null) showError(err)
          reload()
        }
      }
    }
    SectionTextFooter("A prototype: use it with a profile that you can lose. Turning it off keeps the devices that the profile has.")
    SectionBottomSpacer()
  }
}

// E9y: the main device removed this device from the profile. The profile is still here, to read. The user deletes
// it from this device, or gets the profile here again (a new copy, as for a new device).
@Composable
private fun RemovedProfileSections(userId: Long, profileName: String) {
  SectionView {
    SectionItemView {
      Column(Modifier.padding(vertical = DEFAULT_PADDING_HALF)) {
        Text(profileName, fontWeight = FontWeight.Medium, fontSize = 18.sp)
        Text(DeviceState.removedTitle, color = MaterialTheme.colors.error, fontSize = 14.sp)
      }
    }
  }
  SectionTextFooter(DeviceState.removedText)
  SectionTextFooter(DeviceState.removedNotExpected)
  SectionDividerSpaced()
  SectionView {
    SettingsActionItem(painterResource(MR.images.ic_qr_code_scanner), "Use the profile from another device here again", click = {
      ModalManager.start.showModalCloseable { close -> ConnectDeviceView(userId, close) }
    }, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
    SectionItemView({
      val user = chatModel.users.firstOrNull { it.user.userId == userId }?.user
      if (user != null) deleteRemovedProfile(chatModel, user)
    }) { Text("Delete this profile from this device", color = MaterialTheme.colors.error) }
  }
  SectionTextFooter("Using the profile here again makes a new copy of it on this device. This copy stays until you delete it.")
}

@Composable
private fun StateRow(icon: Painter, title: String, value: String) {
  SectionItemView {
    Icon(icon, null, tint = MaterialTheme.colors.secondary)
    TextIconSpaced()
    Text(title, Modifier.weight(1f))
    Text(value, color = MaterialTheme.colors.secondary)
  }
}

@Composable
private fun DeviceItem(icon: Painter, title: String, status: String, routers: List<String>? = null, click: (() -> Unit)?) {
  SectionItemView(click) {
    Icon(icon, null, tint = MaterialTheme.colors.secondary)
    TextIconSpaced()
    Column(Modifier.weight(1f).padding(vertical = 6.dp)) {
      Text(title)
      if (status.isNotEmpty()) {
        Text(status, color = if (status == "Main device") MaterialTheme.colors.primary else MaterialTheme.colors.secondary, fontSize = 13.sp)
      }
      routers?.forEach { line ->
        Text(line, color = MaterialTheme.colors.secondary, fontSize = 13.sp, maxLines = 1, overflow = TextOverflow.Ellipsis)
      }
    }
    if (click != null) {
      Icon(painterResource(MR.images.ic_chevron_right), null, tint = MaterialTheme.colors.secondary)
    }
  }
}

// A row with a value that can be long (the names of routers): the value is under the title, on two lines at most.
@Composable
private fun LongValueRow(icon: Painter, title: String, value: String, note: String? = null) {
  SectionItemView {
    Icon(icon, null, tint = MaterialTheme.colors.secondary)
    TextIconSpaced()
    Column(Modifier.weight(1f).padding(vertical = 6.dp)) {
      Text(title)
      Text(value, color = MaterialTheme.colors.secondary, fontSize = 14.sp, maxLines = 2, overflow = TextOverflow.Ellipsis)
      if (note != null) Text(note, color = MaterialTheme.colors.secondary, fontSize = 14.sp)
    }
  }
}

// The 12 pictures of the device, and the confirmation. Used on the screen of the devices, and on the screen
// where this device connects to a profile (the device is of another profile of the app there).
@Composable
private fun ConfirmDeviceSection(userId: Long, d: DeviceRow, onChange: () -> Unit) {
  val code = remember(d.id) { mutableStateOf<String?>(null) }
  LaunchedEffect(d.id) {
    val (res, _) = DeviceState.cmd("/_device verify $userId ${d.id}")
    code.value = res?.str("expectedCode")
  }
  SectionView("COMPARE THE PICTURES") {
    SectionItemView {
      Text(
        code.value ?: "…",
        Modifier.fillMaxWidth().padding(vertical = DEFAULT_PADDING),
        fontSize = 30.sp,
        lineHeight = 44.sp,
        textAlign = TextAlign.Center
      )
    }
    val c = code.value
    if (c != null && !d.localVerified) {
      SectionItemView({
        withBGApi {
          val (res, err) = DeviceState.cmd("/_device verify $userId ${d.id} $c")
          if (err != null) showError(err) else if (res?.bool("verified") != true) showError("The pictures were not confirmed.")
          onChange()
        }
      }) { Text("${d.title} shows the same pictures", color = MaterialTheme.colors.primary) }
    }
  }
  SectionTextFooter(
    if (d.localVerified) "Confirmed here. Confirm the same pictures on ${d.title} to finish."
    else "${d.title} shows 12 pictures too. Confirm on both devices only if they are the same, in the same order."
  )
}

@Composable
private fun DeviceDetailsView(userId: Long, d: DeviceRow, i: DevicesInfo, close: () -> Unit, onChange: () -> Unit) {
  val isMain = i.mainDeviceId == d.id
  ColumnWithScrollBar {
    AppBarTitle(d.title)
    ProgressSection()
    SectionView {
      StateRow(painterResource(MR.images.ic_desktop), "State", if (d.cantBeReached) stringResource(MR.strings.device_state_cant_be_reached) else if (d.active) "Connected" else if (d.waitsForRouter) stringResource(MR.strings.device_removal_waits_for_router) else if (d.removing || d.forgotten) "Being removed" else if (d.needsCode) "Not confirmed" else "Connecting")
      if (d.active || d.removing || d.forgotten) StateRow(painterResource(MR.images.ic_schedule), "Last seen", d.lastSeenText?.removePrefix("Seen ") ?: "Not yet")
      if (d.active) StateRow(painterResource(MR.images.ic_star), "Main device", if (isMain) "Yes" else "No")
      if (d.active) StateRow(painterResource(MR.images.ic_schedule), stringResource(MR.strings.device_details_messages_waiting), if (d.waiting > 0) d.waiting.toString() else stringResource(MR.strings.device_details_messages_waiting_none))
    }
    if (d.active) {
      SectionDividerSpaced()
      SectionView {
        // Only the main device gives its role to another device, and the other device is the main device when all
        // devices of the profile confirmed the change (the core waits for them).
        if (i.thisIsMain) {
          SectionItemView({
            AlertManager.shared.showAlertDialog(
              title = "Make ${d.title} the main device?",
              text = "It will keep your chats while you do not use the other devices, and the other devices will give their chats back to it. Devices are added and removed on the main device only. Choose a device that is on most of the time: when the main device is off, the other devices wait for it.\n\nAll your devices have to confirm the change: keep them online. Until they have, no device can be added or removed.",
              confirmText = "Make main",
              onConfirm = {
                withBGApi {
                  val (res, err) = withProgress("Making ${d.title} the main device: waiting for your devices…") {
                    val r = DeviceState.cmd("/_device main $userId ${d.id}")
                    if (r.second == null && !mainPending(r.first)) followMove(userId, toThisDevice = false, name = d.title)
                    r
                  }
                  if (err != null) showError(err) else if (mainPending(res)) showMainPending(userId, d, res, onChange)
                  onChange()
                  DeviceState.refresh()
                  close()
                }
              }
            )
          }) { Text("Make it the main device", color = MaterialTheme.colors.primary) }
        } else if (isMain || i.devices.none { it.id == i.mainDeviceId }) {
          // The way out when the main device is lost or broken: it cannot give its role. This device takes the role
          // without it, and the user confirms what that means (the core refuses it without lost=on).
          SectionItemView({
            AlertManager.shared.showAlertDialog(
              title = "Is the main device lost?",
              text = (if (isMain) "${d.title} is the main device. " else "") + "Normally the main device hands over its role itself: open Devices on it and choose the new main device there.\n\nDo this only if the main device is lost or broken. This device then becomes the main device without it. The old main device must not come back: if it is used with this profile again, your devices can disagree about which devices belong to the profile. Remove it here afterwards.",
              confirmText = "Make this device the main device",
              destructive = true,
              onConfirm = {
                withBGApi {
                  val (_, err) = withProgress("Making this device the main device…") {
                    val r = DeviceState.cmd("/_device main $userId 0 lost=on")
                    if (r.second == null) followMove(userId, toThisDevice = true, name = "")
                    r
                  }
                  if (err != null) showError(err)
                  onChange()
                  DeviceState.refresh()
                  close()
                }
              }
            )
          }) { Text("The main device is lost: make this device the main device", color = MaterialTheme.colors.error) }
        }
      }
      SectionTextFooter(if (isMain) "${d.title} keeps your chats while you do not use the other devices." else "The main device keeps your chats while you do not use the other devices.")
    }
    if (d.active) {
      SectionDividerSpaced()
      DeviceLinkSection(userId, d)
    }
    // E9f3b: the way out while the router of the device refuses its notice: the removal without the device (forget)
    if (d.cantBeReached) {
      SectionDividerSpaced()
      SectionView {
        SectionItemView({
          AlertManager.shared.showAlertDialog(
            title = "Remove ${d.title}?",
            text = d.cantBeReachedText + "\n\nThis device then takes the chats that were on it: those contacts see that the encryption was agreed again. Do not use that device with this profile after that: add it again instead.",
            confirmText = "Remove anyway",
            destructive = true,
            onConfirm = {
              withBGApi {
                val (_, err) = withProgress("Removing ${d.title}…") { DeviceState.cmd("/_device forget $userId ${d.id}") }
                if (err != null) showError(err) else toast("${d.title} was removed.")
                onChange()
                DeviceState.refresh()
                close()
              }
            }
          )
        }) { Text(stringResource(MR.strings.device_cant_be_reached_remove), color = MaterialTheme.colors.error) }
      }
      SectionTextFooter(d.cantBeReachedText)
    }
    // a forgotten device was removed already: it is listed only until the router of the device accepted the notice
    if (!d.forgotten) {
      SectionDividerSpaced()
      SectionView {
        SectionItemView({
          AlertManager.shared.showAlertDialog(
            title = "Remove ${d.title}?",
            text = "${d.title} hands the chats that it has to this device and leaves the profile. It keeps its copy of the messages, and cannot send or receive in this profile.\n\nIf it is offline, it is removed when it comes online.",
            confirmText = "Remove",
            destructive = true,
            onConfirm = {
              withBGApi {
                val (res, err) = withProgress("Removing ${d.title}: waiting for it to hand over its chats…") { DeviceState.cmd("/_device remove $userId ${d.id}") }
                val stillThere = ((res?.get("device") as? JsonObject)?.get("deviceStatus") as? JsonPrimitive)?.contentOrNull == "removing"
                if (err == null && !stillThere) {
                  toast("${d.title} was removed.")
                  onChange()
                  DeviceState.refresh()
                  close()
                } else if (err == null) {
                  onChange()
                  DeviceState.refresh()
                  // the device is offline: it leaves when it comes back. If it is lost, the user can remove it without it
                  AlertManager.shared.showAlertDialog(
                    title = "${d.title} is offline",
                    text = "${d.title} will be removed as soon as it is online: open SimpleX on it. Until then the chats that it has stay with it.\n\n" +
                      "If that device is lost or no longer has this profile, you can remove it anyway. This device then takes the chats that were on it: those contacts see that the encryption was agreed again, and messages that only that device received are not here. Do not use that device with this profile after that: it would break those chats.",
                    confirmText = "Remove anyway",
                    destructive = true,
                    onConfirm = {
                      withBGApi {
                        val (_, err2) = withProgress("Removing ${d.title}…") { DeviceState.cmd("/_device forget $userId ${d.id}") }
                        if (err2 != null) showError(err2) else toast("${d.title} was removed.")
                        onChange()
                        DeviceState.refresh()
                        close()
                      }
                    }
                  )
                } else {
                  showError(err)
                }
              }
            }
          )
        }) { Text("Remove the device", color = MaterialTheme.colors.error) }
      }
    }
    SectionBottomSpacer()
  }
}

// How this device and the other device talk to each other, and the change of the address where this device receives.
@Composable
private fun DeviceLinkSection(userId: Long, d: DeviceRow) {
  val link = remember { mutableStateOf<DeviceLink?>(null) }
  // the core was asked and did not say how the devices are connected
  val notAvailable = remember { mutableStateOf(false) }
  // the user stopped the change: its end is not "the address was changed"
  val stopped = remember { mutableStateOf(false) }
  LaunchedEffect(d.id) {
    while (true) {
      val new = loadDeviceLink(userId, d.id)
      if (new != null) {
        if (link.value?.changing == true && !new.changing && !stopped.value) toast("The receiving address was changed.")
        if (!new.changing) stopped.value = false
        link.value = new
      }
      notAvailable.value = new == null && link.value == null
      delay(3000)
    }
  }
  val l = link.value
  SectionView("CONNECTION TO THIS DEVICE") {
    if (l == null) {
      StateRow(painterResource(MR.images.ic_desktop), "Routers", if (notAvailable.value) "Not available" else "…")
    } else {
      LongValueRow(painterResource(MR.images.ic_desktop), "Receiving via", routerNames(l.receivingVia), if (l.changing) "The address is being changed. It finishes when ${d.title} is online." else null)
      LongValueRow(painterResource(MR.images.ic_desktop), "Sending via", routerNames(l.sendingVia))
      if (!l.changing) {
        SectionItemView({
          AlertManager.shared.showAlertDialog(
            title = "Change the receiving address?",
            text = "This device will receive from ${d.title} at a new address, on another router if you have more than one. Both devices have to be online for the change to finish. Your chats are not changed.",
            confirmText = "Change",
            onConfirm = {
              withBGApi {
                val (res, err) = withProgress("Changing the receiving address…") { DeviceState.cmd("/_device switch $userId ${d.id}") }
                val new = deviceLinkOf(res)
                when {
                  err != null -> showError(err)
                  new == null -> showError("")
                  else -> {
                    stopped.value = false
                    link.value = new
                    toast("The receiving address is being changed. It finishes when ${d.title} is online.", 4000L)
                  }
                }
              }
            }
          )
        }) { Text("Change receiving address", color = MaterialTheme.colors.primary) }
      } else if (l.canStop) {
        SectionItemView({
          withBGApi {
            val (res, err) = DeviceState.cmd("/_device abort switch $userId ${d.id}")
            if (err != null) showError(err) else deviceLinkOf(res)?.let {
              stopped.value = true
              link.value = it
              toast("The change was stopped. The receiving address is the same as before.")
            }
          }
        }) { Text("Stop changing the address", color = MaterialTheme.colors.primary) }
      }
    }
  }
  SectionTextFooter("Your devices talk to each other through SimpleX routers, like a chat with a contact: end-to-end encrypted, with a separate address for each direction and each pair of devices.")
}

@Composable
private fun StepText(n: Int, text: String) {
  Row(Modifier.padding(horizontal = DEFAULT_PADDING, vertical = 4.dp)) {
    Text("$n.", Modifier.width(24.dp), color = MaterialTheme.colors.secondary)
    Text(text)
  }
}

// This device has the profile: it shows a link for the other device, once.
@Composable
private fun AddDeviceView(userId: Long, close: () -> Unit) {
  val invitation = remember { mutableStateOf<String?>(null) }
  val error = remember { mutableStateOf<String?>(null) }
  val clipboard = LocalClipboardManager.current
  LaunchedEffect(Unit) {
    val (res, err) = DeviceState.cmd("/_device add $userId")
    invitation.value = res?.str("connReqInvitation")
    error.value = err ?: if (invitation.value == null) "No link in the response." else null
    // when the other device used the link, the pictures are on the screen of the devices
    val newId = deviceRow(res?.get("device"))?.id
    while (newId != null) {
      delay(2000)
      val d = loadDevices(userId)?.devices?.firstOrNull { it.id == newId }
      if (d != null && (d.needsCode || d.active)) {
        close()
        break
      }
    }
  }
  ColumnWithScrollBar {
    AppBarTitle("Add a device")
    StepText(1, "On the other device open SimpleX: your profile picture, then Your devices.")
    StepText(2, "Choose \"Use a profile from another device here\" and scan this code, or paste the link.")
    StepText(3, "Both devices then show 12 pictures. Compare them and confirm on both.")
    val link = invitation.value
    val err = error.value
    if (link != null) {
      SimpleXLinkQRCode(link)
      SectionView {
        SectionItemView({
          clipboard.setText(AnnotatedString(link))
          toast("The link is copied.")
        }) {
          Icon(painterResource(MR.images.ic_content_paste), null, tint = MaterialTheme.colors.primary)
          TextIconSpaced()
          Text("Copy the link", color = MaterialTheme.colors.primary)
        }
      }
      SectionTextFooter("The link works once, for 10 minutes. This screen closes when the other device has used it.")
    } else if (err != null) {
      SectionTextFooter(err, color = MaterialTheme.colors.error)
    } else {
      SectionTextFooter("Making the link…")
    }
    SectionBottomSpacer()
  }
}

// This device gets a profile that another device has. The app makes a profile for it here, and the device of that
// profile is confirmed on this screen, so that the user does not have to find the new profile first.
@Composable
private fun ConnectDeviceView(userId: Long, close: () -> Unit) {
  val pastedLink = remember { mutableStateOf("") }
  val showScanner = remember { mutableStateOf(appPlatform.isAndroid) }
  val connecting = remember { mutableStateOf(false) }
  // the profile that the app made for the other device, and the device in it
  val newUserId = remember { mutableStateOf<Long?>(null) }
  val device = remember { mutableStateOf<DeviceRow?>(null) }
  val clipboard = LocalClipboardManager.current

  fun connect(link: String) {
    if (link.isBlank() || connecting.value) return
    connecting.value = true
    withBGApi {
      val (res, err) = DeviceState.cmd("/_device connect $userId ${link.trim()}")
      val uId = (res?.get("user") as? JsonObject)?.long("userId")
      val d = deviceRow(res?.get("device"))
      if (err != null || uId == null || d == null) {
        connecting.value = false
        showError(err ?: "The link was not accepted.")
      } else {
        // The app made a profile for the profile of the other device. The commands of the devices work for the
        // active profile only: the app makes it active now, and this screen stays open to compare the pictures.
        kotlin.runCatching { chatModel.controller.changeActiveUser_(null, uId, null) }
          .onFailure { Log.e(TAG, "ConnectDeviceView changeActiveUser: ${it.message}") }
        device.value = d
        newUserId.value = uId
      }
    }
  }

  val uId = newUserId.value
  LaunchedEffect(uId) {
    while (uId != null) {
      delay(1500)
      val d = loadDevices(uId)?.devices?.firstOrNull { it.id == device.value?.id }
      if (d != null) device.value = d
      if (d?.active == true) {
        // the profile of the other device is here: the app shows it
        delay(1500)
        kotlin.runCatching { chatModel.controller.changeActiveUser(null, uId, null) }
        toast("This device has the profile now.")
        ModalManager.closeAllModalsEverywhere()
        break
      }
    }
  }

  ColumnWithScrollBar {
    AppBarTitle("Use a profile from another device")
    val d = device.value
    if (uId == null || d == null) {
      StepText(1, "On the device that has the profile open Your devices, then Add a device.")
      StepText(2, if (appPlatform.isAndroid) "Scan its code here, or paste its link." else "Paste its link here.")
      if (appPlatform.isAndroid && showScanner.value && !connecting.value) {
        QRCodeScanner(showScanner) { text ->
          connect(text)
          true
        }
      }
      SectionView {
        TextEditor(pastedLink, Modifier.height(90.dp), placeholder = "Paste the link from the other device")
        SectionItemView({
          val text = clipboard.getText()?.text
          if (text != null) pastedLink.value = text
        }) {
          Icon(painterResource(MR.images.ic_content_paste), null, tint = MaterialTheme.colors.primary)
          TextIconSpaced()
          Text("Paste", color = MaterialTheme.colors.primary)
        }
        SectionItemView({ connect(pastedLink.value) }, disabled = pastedLink.value.isBlank() || connecting.value) {
          Text(if (connecting.value) "Connecting…" else "Connect", color = if (pastedLink.value.isBlank() || connecting.value) MaterialTheme.colors.secondary else MaterialTheme.colors.primary)
        }
      }
      SectionTextFooter("The profile, its contacts and groups and the last messages are copied to this device. The profiles that this device has stay as they are.")
    } else if (d.needsCode) {
      ConfirmDeviceSection(uId, d) {}
    } else if (d.active) {
      SectionTextFooter("Confirmed on both devices. Copying the profile…")
    } else {
      SectionTextFooter("Connecting to the other device… Keep both devices open.")
    }
    SectionBottomSpacer()
  }
}

// The toasts of this page are asked for inside withBGApi, on a background thread. On Android a toast can only be
// made on a thread with a Looper (the app crashed with "Can't toast on a thread that has not called
// Looper.prepare()"), so they are shown from the main thread.
private fun toast(text: String, timeout: Long = 2500L) {
  CoroutineScope(Dispatchers.Main).launch { showToast(text, timeout) }
}
