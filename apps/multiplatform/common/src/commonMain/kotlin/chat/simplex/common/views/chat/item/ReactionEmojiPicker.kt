package chat.simplex.common.views.chat.item

// opens the emoji picker to react with any emoji, see "+" in the reactions of the item menu
expect fun showReactionEmojiPicker(onEmoji: (String) -> Unit)
