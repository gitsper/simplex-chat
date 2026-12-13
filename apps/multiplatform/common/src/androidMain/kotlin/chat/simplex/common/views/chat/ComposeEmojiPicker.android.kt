package chat.simplex.common.views.chat

import android.content.Context
import android.view.View
import android.view.ViewGroup
import android.view.inputmethod.InputMethodManager
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.platform.LocalConfiguration
import androidx.compose.ui.platform.LocalView
import androidx.compose.ui.unit.dp
import androidx.compose.ui.viewinterop.AndroidView
import androidx.emoji2.emojipicker.EmojiPickerView
import androidx.emoji2.emojipicker.RecentEmojiProvider
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.KeyboardState
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.flow.drop
import kotlinx.coroutines.flow.first

private val EMOJI_PANEL_MAX_HEIGHT = 320.dp

// Keyboards have their own emoji panel, so the button is shown only while typing (or while this panel is open),
// and does not take space from the message field otherwise. The panel replaces the keyboard, as in other messengers.
@Composable
actual fun ComposeEmojiButton(pickerShown: MutableState<Boolean>, enabled: Boolean, onEmoji: (String) -> Unit) {
  val keyboardState = getKeyboardState()
  if (keyboardState.value != KeyboardState.Opened && !pickerShown.value) return
  val view = LocalView.current
  IconButton(
    onClick = {
      if (pickerShown.value) {
        pickerShown.value = false
        showKeyboardForFocusedField(view)
      } else {
        hideKeyboard(view)
        pickerShown.value = true
      }
    },
    enabled = enabled
  ) {
    Icon(
      painterResource(if (pickerShown.value) MR.images.ic_keyboard else MR.images.ic_add_reaction),
      contentDescription = stringResource(if (pickerShown.value) MR.strings.icon_descr_keyboard else MR.strings.icon_descr_emoji),
      tint = if (enabled) MaterialTheme.colors.primary else MaterialTheme.colors.secondary,
      modifier = Modifier
        .size(28.dp)
        .clip(CircleShape)
    )
  }
}

@Composable
actual fun ComposeEmojiPanel(pickerShown: MutableState<Boolean>, onEmoji: (String) -> Unit) {
  if (!pickerShown.value) return
  val keyboardState = getKeyboardState()
  LaunchedEffect(Unit) {
    // the first value is the keyboard that is closing as the panel opens; when it opens again
    // (the message field was tapped), the keyboard replaces the panel
    snapshotFlow { keyboardState.value }.drop(1).first { it == KeyboardState.Opened }
    pickerShown.value = false
  }
  BackHandler { pickerShown.value = false }
  val currentOnEmoji = rememberUpdatedState(onEmoji)
  val height = minOf(EMOJI_PANEL_MAX_HEIGHT, (LocalConfiguration.current.screenHeightDp * 0.4f).dp)
  Surface(Modifier.fillMaxWidth().height(height), color = MaterialTheme.colors.background) {
    AndroidView(
      factory = { context ->
        EmojiPickerView(context).apply {
          layoutParams = ViewGroup.LayoutParams(ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.MATCH_PARENT)
          setRecentEmojiProvider(AppRecentEmojiProvider)
          setOnEmojiPickedListener { currentOnEmoji.value(it.emoji) }
        }
      }
    )
  }
}

// the same recently used emoji as the desktop picker, in memory only, instead of the picker's default store,
// which is kept in shared preferences
private object AppRecentEmojiProvider : RecentEmojiProvider {
  override fun recordSelection(emoji: String) = recordRecentEmoji(emoji)

  override suspend fun getRecentEmojiList(): List<String> = recentEmojis()
}

// the message field keeps focus while the panel is shown, as hideKeyboard does not clear it
private fun showKeyboardForFocusedField(view: View) {
  val focused = view.findFocus() ?: return
  if (focused.onCheckIsTextEditor()) {
    (view.context.getSystemService(Context.INPUT_METHOD_SERVICE) as InputMethodManager).showSoftInput(focused, InputMethodManager.SHOW_IMPLICIT)
  }
}
