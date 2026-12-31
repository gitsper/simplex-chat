package chat.simplex.app

import chat.simplex.common.views.chat.MAX_MESSAGES_IN_SEND_BATCH
import chat.simplex.common.views.chat.sendBatches
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

class SendBatchesTest {
  @Test
  fun testNoMessages() {
    assertEquals(emptyList(), sendBatches(0, liveLast = false))
    assertEquals(emptyList(), sendBatches(0, liveLast = true))
  }

  @Test
  fun testOneMessage() {
    assertEquals(listOf(0..0), sendBatches(1, liveLast = false))
    assertEquals(listOf(0..0), sendBatches(1, liveLast = true))
  }

  @Test
  fun testSendsUpToMaxInOneBatch() {
    assertEquals(10, MAX_MESSAGES_IN_SEND_BATCH)
    assertEquals(listOf(0..2), sendBatches(3, liveLast = false))
    assertEquals(listOf(0..9), sendBatches(10, liveLast = false))
  }

  @Test
  fun testSplitsMoreThanMaxInOrder() {
    assertEquals(listOf(0..9, 10..10), sendBatches(11, liveLast = false))
    assertEquals(listOf(0..9, 10..19, 20..24), sendBatches(25, liveLast = false))
  }

  @Test
  fun testSendsLiveLastMessageAlone() {
    assertEquals(listOf(0..1, 2..2), sendBatches(3, liveLast = true))
    assertEquals(listOf(0..8, 9..9), sendBatches(10, liveLast = true))
    assertEquals(listOf(0..9, 10..10), sendBatches(11, liveLast = true))
    assertEquals(listOf(0..9, 10..10, 11..11), sendBatches(12, liveLast = true))
  }

  @Test
  fun testEveryMessageSentOnce() {
    for (count in 0..35) {
      for (live in listOf(false, true)) {
        val batches = sendBatches(count, live)
        assertEquals((0 until count).toList(), batches.flatten(), "count $count, live $live")
        batches.forEach { assertTrue(it.count() in 1..MAX_MESSAGES_IN_SEND_BATCH) }
      }
    }
  }
}
