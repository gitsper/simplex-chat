package chat.simplex.app

import androidx.compose.ui.text.TextRange
import chat.simplex.common.views.chat.ComposeMessage
import chat.simplex.common.views.chat.RECENT_EMOJIS_MAX
import chat.simplex.common.views.chat.addingRecentEmoji
import chat.simplex.common.views.chat.clearRecentEmojis
import chat.simplex.common.views.chat.insertingEmoji
import chat.simplex.common.views.chat.recentEmojis
import chat.simplex.common.views.chat.recordRecentEmoji
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertEquals

// use this command for testing:
// ./gradlew desktopTest
class ComposeEmojiTest {
  @Test
  fun testInsertIntoEmptyMessage() {
    assertEquals(ComposeMessage("😀", TextRange(2)), ComposeMessage().insertingEmoji("😀"))
  }

  @Test
  fun testInsertAtCursor() {
    assertEquals(ComposeMessage("hi😀 there", TextRange(4)), ComposeMessage("hi there", TextRange(2)).insertingEmoji("😀"))
    assertEquals(ComposeMessage("😀hi", TextRange(2)), ComposeMessage("hi", TextRange(0)).insertingEmoji("😀"))
    assertEquals(ComposeMessage("hi👍", TextRange(4)), ComposeMessage("hi").insertingEmoji("👍"))
  }

  @Test
  fun testReplaceSelection() {
    assertEquals(ComposeMessage("say ❤️!", TextRange(6)), ComposeMessage("say love!", TextRange(4, 8)).insertingEmoji("❤️"))
    // selection made right to left has start > end
    assertEquals(ComposeMessage("say ❤️!", TextRange(6)), ComposeMessage("say love!", TextRange(8, 4)).insertingEmoji("❤️"))
  }

  @Test
  fun testInsertAfterEmoji() {
    val flag = "🏴󠁧󠁢󠁷󠁬󠁳󠁿"
    val withFlag = ComposeMessage(flag)
    assertEquals(ComposeMessage(flag + "👩‍💻", TextRange(flag.length + "👩‍💻".length)), withFlag.insertingEmoji("👩‍💻"))
  }

  @Test
  fun testSelectionBeyondTextIsClamped() {
    assertEquals(ComposeMessage("ab😀", TextRange(4)), ComposeMessage("ab", TextRange(5)).insertingEmoji("😀"))
  }
}

class RecentEmojiTest {
  @Test
  fun testAddToEmpty() {
    assertEquals(listOf("😀"), addingRecentEmoji(listOf(), "😀"))
  }

  @Test
  fun testNewestFirst() {
    assertEquals(listOf("👍", "😀", "❤️"), addingRecentEmoji(listOf("😀", "❤️"), "👍"))
  }

  @Test
  fun testPickedAgainMovesToFront() {
    assertEquals(listOf("❤️", "😀", "👍"), addingRecentEmoji(listOf("😀", "❤️", "👍"), "❤️"))
    assertEquals(listOf("😀", "❤️"), addingRecentEmoji(listOf("😀", "❤️"), "😀"))
  }

  @Test
  fun testSkinToneVariantsAreSeparate() {
    assertEquals(listOf("👍🏽", "👍"), addingRecentEmoji(listOf("👍"), "👍🏽"))
  }

  @Test
  fun testCapped() {
    val full = (1..RECENT_EMOJIS_MAX).map { "e$it" }
    val added = addingRecentEmoji(full, "😀")
    assertEquals(RECENT_EMOJIS_MAX, added.size)
    assertEquals(listOf("😀") + full.dropLast(1), added)
    assertEquals(listOf("c", "a"), addingRecentEmoji(listOf("a", "b"), "c", max = 2))
    // a longer stored list is cut to the cap
    assertEquals(listOf("d", "a", "b"), addingRecentEmoji(listOf("a", "b", "c", "e"), "d", max = 3))
  }

  @AfterTest
  fun tearDown() {
    clearRecentEmojis()
  }

  @Test
  fun testRecordedInMemory() {
    clearRecentEmojis()
    recordRecentEmoji("😀")
    recordRecentEmoji("👍")
    recordRecentEmoji("😀")
    assertEquals(listOf("😀", "👍"), recentEmojis())
    clearRecentEmojis()
    assertEquals(listOf(), recentEmojis())
  }
}
