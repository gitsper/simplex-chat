package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.model.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chat.item.albumRows
import kotlinx.datetime.Clock
import kotlin.test.Test
import kotlin.test.assertEquals

class AlbumMergeTest {
  private fun media(id: Long, album: MsgAlbum?, text: String = "", deleted: Boolean = false): ChatItem {
    val meta = CIMeta.getSample(id, Clock.System.now(), text = text, itemDeleted = if (deleted) CIDeleted.Deleted(null) else null).copy(album = album)
    return ChatItem(CIDirection.DirectRcv(), meta, CIContent.RcvMsgContent(MsgContent.MCImage(text, "")), reactions = emptyList(), file = CIFile.getSample(fileId = id))
  }

  private fun text(id: Long) =
    ChatItem(CIDirection.DirectRcv(), CIMeta.getSample(id, Clock.System.now(), text = "hi"), CIContent.RcvMsgContent(MsgContent.MCText("hi")), reactions = emptyList())

  // items are given newest first, as MergedItems.create gets them
  private fun rows(vararg items: ChatItem): List<MergedItem> =
    MergedItems.create(items.toList(), mutableStateOf(0), emptySet(), ActiveChatState(), developerTools = false).items

  @Test
  fun albumItemsShareOneRow() {
    val a = "albumA"
    val rows = rows(text(10), media(9, MsgAlbum(a, 2, 3), text = "caption"), media(8, MsgAlbum(a, 1, 3)), media(7, MsgAlbum(a, 0, 3)), text(6))
    assertEquals(3, rows.size)
    val album = rows[1] as MergedItem.Album
    assertEquals(listOf(7L, 8L, 9L), album.chatItems.map { it.id })
    assertEquals(9L, album.newest().item.id)
    assertEquals(7L, album.oldest().item.id)
    assertEquals(10L, album.newest().prevItem?.id)
    assertEquals(6L, album.oldest().nextItem?.id)
    assertEquals(3, album.lastIndexInReversed())
  }

  @Test
  fun differentAlbumsAndDeletedItemsAreSeparate() {
    val rows = rows(
      media(6, MsgAlbum("b", 1, 2)), media(5, MsgAlbum("b", 0, 2)),
      media(4, MsgAlbum("a", 1, 3), deleted = true),
      media(3, MsgAlbum("a", 0, 3)),
      media(2, null), media(1, null)
    )
    assertEquals(listOf(2, 1, 1, 1, 1), rows.map { if (it is MergedItem.Album) it.items.size else 1 })
    assertEquals(listOf(5L, 6L), (rows[0] as MergedItem.Album).chatItems.map { it.id })
    assertEquals(true, rows[1] is MergedItem.Grouped || rows[1] is MergedItem.Single)
  }

  @Test
  fun albumGridRows() {
    assertEquals(listOf(2), albumRows(2))
    assertEquals(listOf(3), albumRows(3))
    assertEquals(listOf(2, 2), albumRows(4))
    assertEquals(listOf(2, 3), albumRows(5))
    assertEquals(listOf(3, 3), albumRows(6))
    assertEquals(listOf(2, 2, 3), albumRows(7))
    assertEquals(listOf(2, 3, 3), albumRows(8))
    assertEquals(listOf(3, 3, 3), albumRows(9))
    assertEquals(listOf(2, 2, 3, 3), albumRows(10))
    for (n in 2..10) assertEquals(n, albumRows(n).sum())
  }
}
