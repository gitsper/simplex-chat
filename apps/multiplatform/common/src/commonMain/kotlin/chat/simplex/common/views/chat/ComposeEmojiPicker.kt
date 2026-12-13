package chat.simplex.common.views.chat

import androidx.compose.runtime.*
import androidx.compose.ui.text.TextRange
import kotlin.math.min

@Composable
expect fun ComposeEmojiButton(pickerShown: MutableState<Boolean>, enabled: Boolean, onEmoji: (String) -> Unit)

// below the compose bar, in place of the keyboard (Android); desktop shows the picker in a popup of the button
@Composable
expect fun ComposeEmojiPanel(pickerShown: MutableState<Boolean>, onEmoji: (String) -> Unit)

fun ComposeMessage.insertingEmoji(emoji: String): ComposeMessage {
  val start = min(selection.min, text.length)
  val end = min(selection.max, text.length)
  return ComposeMessage(text.replaceRange(start, end, emoji), TextRange(start + emoji.length))
}

// three rows of the desktop picker
const val RECENT_EMOJIS_MAX = 27

fun addingRecentEmoji(recents: List<String>, emoji: String, max: Int = RECENT_EMOJIS_MAX): List<String> =
  (listOf(emoji) + recents.filter { it != emoji }).take(max)

// in memory only, until the app is stopped, as the message draft: stored emoji would keep a trace of what the user
// wrote outside the encrypted database
private var recentEmojiList: List<String> = listOf()

fun recentEmojis(): List<String> = recentEmojiList

fun recordRecentEmoji(emoji: String) {
  recentEmojiList = addingRecentEmoji(recentEmojiList, emoji)
}

fun clearRecentEmojis() {
  recentEmojiList = listOf()
}
