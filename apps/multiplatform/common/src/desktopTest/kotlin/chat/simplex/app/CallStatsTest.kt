package chat.simplex.app

import chat.simplex.common.model.json
import chat.simplex.common.views.call.*
import kotlinx.serialization.encodeToString
import kotlinx.serialization.json.*
import kotlin.test.*

class CallStatsTest {
  @Test
  fun testStatsCommandEncoding() {
    val encoded = Json.parseToJsonElement(json.encodeToString(WVAPICall(command = WCallCommand.Stats(enable = true))))
    assertEquals(buildJsonObject { put("type", "stats"); put("enable", true) }, encoded.jsonObject["command"])
  }

  // as call.ts sends them, with the escapes of JSON.stringify left out
  @Test
  fun testStatsResponseDecoding() {
    val msg = json.decodeFromString<WVAPIMessage>("""{"resp":{"type":"stats","lines":["relay/tls ↔ srflx/udp · RTT 42 ms","audio opus ↑ 34 kbps"]}}""")
    assertEquals(WCallResponse.Stats(listOf("relay/tls ↔ srflx/udp · RTT 42 ms", "audio opus ↑ 34 kbps")), msg.resp)
    assertNull(msg.command)
  }
}
