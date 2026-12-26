package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.views.chat.*
import kotlinx.coroutines.runBlocking
import kotlinx.datetime.Instant
import kotlinx.datetime.TimeZone
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

class ChatMediaTest {
  private val base = Instant.parse("2026-11-15T12:00:00Z")

  private fun ts(minutes: Int): Instant = Instant.fromEpochSeconds(base.epochSeconds + minutes * 60L)

  private fun mediaItem(id: Long, ts: Instant, video: Boolean = false, deleted: Boolean = false): ChatItem =
    ChatItem(
      chatDir = CIDirection.DirectRcv(),
      meta = CIMeta.getSample(id, ts, text = "", itemDeleted = if (deleted) CIDeleted.Deleted(null) else null),
      content = CIContent.RcvMsgContent(if (video) MsgContent.MCVideo(text = "", image = "", duration = 1) else MsgContent.MCImage(text = "", image = "")),
      reactions = emptyList(),
      file = CIFile.getSample(fileId = id, fileName = "media-$id", filePath = "media-$id"),
    )

  private fun ids(items: List<ChatItem>): List<Long> = items.map { it.id }

  @Test
  fun testMergedItemsAreNewestFirst() {
    val images = ContentPages(listOf(mediaItem(5, ts(50)), mediaItem(3, ts(30))), hasMore = false)
    val videos = ContentPages(listOf(mediaItem(4, ts(40), video = true), mediaItem(1, ts(10), video = true)), hasMore = false)
    assertEquals(listOf(5L, 4L, 3L, 1L), ids(mergedContentItems(ChatType.Direct, listOf(images, videos))))
  }

  @Test
  fun testMergedItemsHoldBackItemsOlderThanPartNotLoaded() {
    // more images older than 30 min can exist, some of them newer than the video at 10 min
    val images = ContentPages(listOf(mediaItem(5, ts(50)), mediaItem(3, ts(30))), hasMore = true)
    val videos = ContentPages(listOf(mediaItem(4, ts(40), video = true), mediaItem(1, ts(10), video = true)), hasMore = false)
    val pages = listOf(images, videos)
    assertEquals(listOf(5L, 4L, 3L), ids(mergedContentItems(ChatType.Direct, pages)))
    assertEquals(0, nextPagesToLoad(ChatType.Direct, pages))
  }

  @Test
  fun testNothingShownUntilEveryTypeHasPage() {
    val images = ContentPages(listOf(mediaItem(5, ts(50))), hasMore = false)
    val pages = listOf(images, ContentPages())
    assertEquals(emptyList(), mergedContentItems(ChatType.Direct, pages))
    assertEquals(1, nextPagesToLoad(ChatType.Direct, pages))
  }

  @Test
  fun testOrderKeyIsItemTsInGroupsAndCreatedAtInDirectChats() {
    // created in the order 1, 2 and sent in the order 2, 1
    val ci1 = mediaItem(1, ts(20)).let { it.copy(meta = it.meta.copy(createdAt = ts(1))) }
    val ci2 = mediaItem(2, ts(10)).let { it.copy(meta = it.meta.copy(createdAt = ts(2))) }
    val pages = listOf(ContentPages(listOf(ci1, ci2), hasMore = false))
    assertEquals(listOf(2L, 1L), ids(mergedContentItems(ChatType.Direct, pages)))
    assertEquals(listOf(1L, 2L), ids(mergedContentItems(ChatType.Group, pages)))
  }

  @Test
  fun testWithPageAddsOlderItemsOnceAndDetectsEnd() {
    val p1 = ContentPages().withPage(ChatType.Direct, listOf(mediaItem(2, ts(20)), mediaItem(3, ts(30))), requested = 2)
    assertEquals(listOf(3L, 2L), ids(p1.items))
    assertTrue(p1.hasMore)
    val p2 = p1.withPage(ChatType.Direct, listOf(mediaItem(1, ts(10)), mediaItem(2, ts(20))), requested = 3)
    assertEquals(listOf(3L, 2L, 1L), ids(p2.items))
    assertFalse(p2.hasMore)
  }

  @Test
  fun testLoaderPagesImagesAndVideosInOneOrder() = runBlocking {
    val images = (1..7).map { mediaItem(it * 2L, ts(it * 20)) }
    val videos = (1..4).map { mediaItem(it * 2L + 1, ts(it * 30 + 5), video = true) }
    val all = (images + videos).sortedByDescending { it.meta.createdAt }
    val requests = mutableListOf<Pair<MsgContentTag, ChatPagination>>()
    val loader = ChatMediaLoader(ChatType.Direct, listOf(MsgContentTag.Image, MsgContentTag.Video), pageSize = 3) { tag, pagination ->
      requests.add(tag to pagination)
      val source = (if (tag == MsgContentTag.Image) images else videos).sortedByDescending { it.meta.createdAt }
      // as the core does: the page is returned oldest first
      when (pagination) {
        is ChatPagination.Last -> source.take(pagination.count).reversed()
        is ChatPagination.Before -> source.dropWhile { it.id != pagination.chatItemId }.drop(1).take(pagination.count).reversed()
        else -> null
      }
    }
    assertTrue(loader.canLoadMore.value)
    loader.loadMore()
    // the first call loads the first page of both types
    assertEquals(2, requests.size)
    assertTrue(requests.all { it.second is ChatPagination.Last })
    assertTrue(loader.items.value.isNotEmpty())
    var shown = loader.items.value
    assertEquals(ids(all.take(shown.size)), ids(shown))
    var calls = 1
    while (loader.canLoadMore.value && calls < 20) {
      loader.loadMore()
      calls++
      val next = loader.items.value
      // what was shown stays where it was: pages are only added below it
      assertEquals(ids(shown), ids(next.take(shown.size)))
      assertEquals(ids(all.take(next.size)), ids(next))
      shown = next
    }
    assertFalse(loader.canLoadMore.value)
    assertEquals(ids(all), ids(shown))
  }

  @Test
  fun testLoaderStopsWhenPageFailsToLoad() = runBlocking {
    val loader = ChatMediaLoader(ChatType.Direct, listOf(MsgContentTag.File)) { _, _ -> null }
    loader.loadMore()
    assertFalse(loader.canLoadMore.value)
    assertEquals(emptyList(), loader.items.value)
  }

  @Test
  fun testDeletedItemsAndOtherContentAreNotShown() {
    val items = listOf(mediaItem(3, ts(30)), mediaItem(2, ts(20), deleted = true), mediaItem(1, ts(10), video = true))
    assertEquals(listOf(3L, 1L), ids(shownContentItems(ChatMediaTab.Media, items)))
    assertEquals(emptyList(), shownContentItems(ChatMediaTab.Voice, items))
  }

  @Test
  fun testGroupByMonthInLocalTime() {
    val items = listOf(
      mediaItem(3, Instant.parse("2026-12-01T00:30:00Z")),
      mediaItem(2, Instant.parse("2026-11-30T23:30:00Z")),
      mediaItem(1, Instant.parse("2026-11-02T10:00:00Z"))
    )
    val utc = groupContentByMonth(ChatType.Direct, items, TimeZone.UTC)
    assertEquals(listOf(Triple(2026, 12, listOf(3L)), Triple(2026, 11, listOf(2L, 1L))), utc.map { Triple(it.year, it.month, ids(it.items)) })
    // 00:30 UTC on December 1 is still November 30 in Los Angeles
    val pacific = groupContentByMonth(ChatType.Direct, items, TimeZone.of("America/Los_Angeles"))
    assertEquals(listOf(Triple(2026, 11, listOf(3L, 2L, 1L))), pacific.map { Triple(it.year, it.month, ids(it.items)) })
  }

  @Test
  fun testGridColumns() {
    assertEquals(3, chatMediaGridColumns(300f))
    assertEquals(3, chatMediaGridColumns(411f))
    assertEquals(5, chatMediaGridColumns(600f))
  }
}
