package chat.simplex.common.views.chat.item

import androidx.compose.foundation.layout.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.unit.dp
import chat.simplex.common.views.chat.EmojiPicker
import chat.simplex.common.views.helpers.ModalManager

actual fun showReactionEmojiPicker(onEmoji: (String) -> Unit) {
  ModalManager.end.showModalCloseable { close ->
    Box(Modifier.fillMaxSize().padding(8.dp), contentAlignment = Alignment.TopCenter) {
      EmojiPicker(height = 420.dp, onEmoji = { emoji ->
        close()
        onEmoji(emoji)
      })
    }
  }
}
