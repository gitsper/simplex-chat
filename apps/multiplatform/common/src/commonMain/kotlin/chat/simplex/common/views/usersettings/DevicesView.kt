package chat.simplex.common.views.usersettings

import InfoRow
import SectionBottomSpacer
import SectionDividerSpaced
import SectionItemView
import SectionTextFooter
import SectionView
import androidx.compose.foundation.layout.*
import androidx.compose.material.MaterialTheme
import androidx.compose.material.Text
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.DEFAULT_PADDING
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.newchat.QRCodeScanner
import chat.simplex.common.views.newchat.SimpleXLinkQRCode
import kotlinx.coroutines.delay
import kotlinx.serialization.json.*

// Experimental (simplex-protocol E9): the other devices of the user for the active profile.
// The screen talks to the core with console commands and reads the JSON of the responses,
// so that the prototype does not need its own response types in the app.

private data class DeviceRow(val id: Long, val name: String, val status: String, val localVerified: Boolean, val peerVerified: Boolean)

private suspend fun deviceCmd(cmd: String): Pair<JsonObject?, String?> {
  val r = try {
    chatModel.controller.sendCmd(null, CC.Console(cmd))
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
  return null to r.details
}

private fun JsonObject.str(key: String): String? = (this[key] as? JsonPrimitive)?.contentOrNull

private fun JsonObject.bool(key: String): Boolean = (this[key] as? JsonPrimitive)?.booleanOrNull ?: false

private suspend fun loadDevices(userId: Long): List<DeviceRow> {
  val (res, _) = deviceCmd("/_devices $userId")
  val arr = res?.get("devices") as? JsonArray ?: return emptyList()
  return arr.mapNotNull { el ->
    val o = el as? JsonObject ?: return@mapNotNull null
    val id = (o["deviceId"] as? JsonPrimitive)?.longOrNull ?: return@mapNotNull null
    DeviceRow(id, o.str("deviceName") ?: "", o.str("deviceStatus") ?: "", o.bool("localVerified"), o.bool("peerVerified"))
  }
}

@Composable
fun DevicesView() {
  val userId = remember { chatModel.currentUser.value?.userId }
  val profileName = remember { chatModel.currentUser.value?.displayName ?: "" }
  val devices = remember { mutableStateOf<List<DeviceRow>>(emptyList()) }
  val message = remember { mutableStateOf("") }
  val invitation = remember { mutableStateOf("") }
  val pastedLink = remember { mutableStateOf("") }
  val codes = remember { mutableStateMapOf<Long, String>() }
  val showScanner = remember { mutableStateOf(false) }
  val clipboard = LocalClipboardManager.current

  fun report(err: String?, ok: String) {
    message.value = err ?: ok
  }

  fun connect(link: String) {
    if (userId == null || link.isBlank()) return
    withBGApi {
      val (_, err) = deviceCmd("/_device connect $userId ${link.trim()}")
      report(err, "Connecting. This device got a new profile for it: it will have your name when both devices confirm the code.")
      if (err == null) {
        pastedLink.value = ""
        try {
          val users = chatModel.controller.listUsers(null)
          chatModel.users.clear()
          chatModel.users.addAll(users)
        } catch (e: Exception) {
          Log.e(TAG, "DevicesView listUsers: ${e.message}")
        }
      }
    }
  }

  LaunchedEffect(Unit) {
    while (true) {
      if (userId != null) devices.value = loadDevices(userId)
      delay(3000)
    }
  }

  ColumnWithScrollBar {
    AppBarTitle("Devices of $profileName")
    SectionView("EXPERIMENTAL") {
      SectionItemView({
        if (userId != null) withBGApi {
          val (_, err) = deviceCmd("/_device mode $userId on")
          report(err, "Other devices are allowed for the profile $profileName.")
        }
      }) { Text("Allow other devices for the profile $profileName", color = MaterialTheme.colors.primary) }
      SectionItemView({
        if (userId != null) withBGApi {
          val (_, err) = deviceCmd("/_device mode $userId off")
          report(err, "Other devices are not allowed for the profile $profileName. The devices it has stay.")
        }
      }) { Text("Do not allow other devices for $profileName", color = MaterialTheme.colors.primary) }
    }
    SectionTextFooter("A prototype: use it with a profile that you can lose. A conversation is on one device at a time and moves to the device that sends. When the other device is offline, text messages wait until it gives the conversation. This screen is for the profile $profileName only: your other profiles are not changed.")
    if (message.value.isNotEmpty()) {
      SectionTextFooter(message.value, color = MaterialTheme.colors.onBackground)
    }

    SectionDividerSpaced()
    SectionView("ADD A DEVICE TO THIS PROFILE") {
      SectionItemView({
        if (userId != null) withBGApi {
          val (res, err) = deviceCmd("/_device add $userId")
          val link = res?.str("connReqInvitation")
          if (link != null) invitation.value = link
          report(err, if (link != null) "Open the link on the other device: Your devices, Connect." else "No link in the response.")
        }
      }) { Text("Create a link for another device", color = MaterialTheme.colors.primary) }
      if (invitation.value.isNotEmpty()) {
        SimpleXLinkQRCode(invitation.value)
        SectionItemView({
          clipboard.setText(AnnotatedString(invitation.value))
          message.value = "The link is copied."
        }) { Text("Copy the link", color = MaterialTheme.colors.primary) }
      }
    }
    SectionTextFooter("The link can be used once, in 10 minutes. Then both devices show 12 pictures: compare them and confirm on both.")

    SectionDividerSpaced()
    SectionView("CONNECT THIS DEVICE TO A PROFILE ON ANOTHER DEVICE") {
      TextEditor(pastedLink, Modifier.height(100.dp), placeholder = "Paste the link from the other device")
      SectionItemView({
        val text = clipboard.getText()?.text
        if (text != null) pastedLink.value = text
      }) { Text("Paste", color = MaterialTheme.colors.primary) }
      SectionItemView({ connect(pastedLink.value) }) { Text("Connect", color = MaterialTheme.colors.primary) }
      if (appPlatform.isAndroid) {
        SectionItemView({ showScanner.value = !showScanner.value }) {
          Text(if (showScanner.value) "Hide the scanner" else "Scan the QR code", color = MaterialTheme.colors.primary)
        }
        if (showScanner.value) {
          QRCodeScanner(showScanner) { text ->
            showScanner.value = false
            connect(text)
            true
          }
        }
      }
    }

    SectionDividerSpaced()
    SectionView("DEVICES") {
      if (devices.value.isEmpty()) {
        SectionItemView { Text("No other devices", color = MaterialTheme.colors.secondary) }
      }
      devices.value.forEach { d ->
        val title = "Device ${d.id}" + if (d.name.isNotEmpty()) " (${d.name})" else ""
        val status = when {
          d.status == "connected" && d.localVerified -> "confirmed here, confirm on the other device"
          d.status == "connected" && d.peerVerified -> "confirmed on the other device, confirm here"
          d.status == "connected" -> "connected, not confirmed"
          else -> d.status
        }
        InfoRow(title, status)
        if (userId != null) {
          SectionItemView({
            AlertManager.shared.showAlertDialog(
              title = "Remove the device?",
              text = "This device takes all conversations of the profile first, so the other device has to be online. The other device keeps its copy of the messages, and cannot send or receive in this profile.",
              confirmText = "Remove",
              destructive = true,
              onConfirm = {
                withBGApi {
                  val (_, err) = deviceCmd("/_device remove $userId ${d.id}")
                  report(err, "The device was removed.")
                  devices.value = loadDevices(userId)
                }
              }
            )
          }) { Text("Remove the device", color = MaterialTheme.colors.error) }
        }
        if (d.status == "connected" && userId != null) {
          val code = codes[d.id]
          if (code == null) {
            SectionItemView({
              withBGApi {
                val (res, err) = deviceCmd("/_device verify $userId ${d.id}")
                val c = res?.str("expectedCode")
                if (c != null) codes[d.id] = c
                report(err, "Compare the pictures with the pictures on the other device.")
              }
            }) { Text("Show the code", color = MaterialTheme.colors.primary) }
          } else {
            SectionItemView { Text(code, Modifier.padding(vertical = DEFAULT_PADDING), fontSize = 30.sp, lineHeight = 44.sp) }
            if (!d.localVerified) {
              SectionItemView({
                withBGApi {
                  val (res, err) = deviceCmd("/_device verify $userId ${d.id} $code")
                  val verified = res?.bool("verified") ?: false
                  report(err, if (verified) "Confirmed on this device." else "Not confirmed.")
                  devices.value = loadDevices(userId)
                }
              }) { Text("The other device shows the same pictures", color = MaterialTheme.colors.primary) }
            }
          }
        }
      }
    }
    SectionBottomSpacer()
  }
}
