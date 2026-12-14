package chat.simplex.app

import chat.simplex.common.model.*
import kotlinx.serialization.json.Json
import kotlin.test.*

class MsgReactionTest {
  private fun decode(s: String): MsgReaction = Json.decodeFromString(MsgReactionSerializer, s)

  @Test
  fun testDecodeAnyEmoji() {
    val r = decode("""{"type":"emoji","emoji":"🙏🏽"}""")
    assertTrue(r is MsgReaction.Emoji)
    assertEquals("🙏🏽", r.text)
    assertEquals("1️⃣", decode("""{"type":"emoji","emoji":"1️⃣"}""").text)
  }

  @Test
  fun testHeartIsShownWithVariationSelector() {
    val r = decode("""{"type":"emoji","emoji":"❤"}""")
    assertEquals("❤️", r.text)
    assertEquals(MsgReaction.Emoji(MREmojiChar.Heart).text, r.text)
  }

  @Test
  fun testTextIsUnknown() {
    assertTrue(decode("""{"type":"emoji","emoji":"hello"}""") is MsgReaction.Unknown)
    assertTrue(decode("""{"type":"emoji","emoji":"1"}""") is MsgReaction.Unknown)
    assertTrue(decode("""{"type":"emoji","emoji":"👍 "}""") is MsgReaction.Unknown)
    assertTrue(decode("""{"type":"emoji","emoji":""}""") is MsgReaction.Unknown)
    assertTrue(decode("""{"type":"emoji","emoji":"${"🎉".repeat(17)}"}""") is MsgReaction.Unknown)
    assertTrue(decode("""{"type":"award","name":"gold"}""") is MsgReaction.Unknown)
  }

  @Test
  fun testEncodeEmoji() {
    assertEquals("""{"type":"emoji","emoji":"🙏🏽"}""", Json.encodeToString(MsgReactionSerializer, MsgReaction.Emoji("🙏🏽")))
    assertEquals("""{"type":"emoji","emoji":"❤"}""", Json.encodeToString(MsgReactionSerializer, MsgReaction.Emoji(MREmojiChar.Heart)))
  }
}
