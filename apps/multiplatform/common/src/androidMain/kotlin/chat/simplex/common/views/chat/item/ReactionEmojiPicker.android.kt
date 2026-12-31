package chat.simplex.common.views.chat.item

import chat.simplex.common.views.chatlist.EmojiPicker
import chat.simplex.common.views.helpers.ModalManager

actual fun showReactionEmojiPicker(onEmoji: (String) -> Unit) {
  ModalManager.start.showModalCloseable { close ->
    EmojiPicker(close = { emoji ->
      close()
      if (emoji != null) onEmoji(emoji)
    })
  }
}
