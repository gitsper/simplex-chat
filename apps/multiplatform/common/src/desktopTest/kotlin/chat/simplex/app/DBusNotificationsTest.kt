package chat.simplex.app

import chat.simplex.common.platform.DBusMessage
import chat.simplex.common.platform.DBusNotifications
import java.nio.ByteBuffer
import java.nio.ByteOrder
import kotlin.test.*

// The messages in hex are encoded by GLib (Gio.DBusMessage.to_blob), to test decoding of messages of another implementation.
class DBusNotificationsTest {
  private val notificationReplied = "6c04010118000000070000008400000007017300050000003a312e343200000001016f001e0000002f6f72672f667265656465736b746f702f4e6f74696669636174696f6e730000020173001d0000006f72672e667265656465736b746f702e4e6f74696669636174696f6e73000000080167000275730003017300130000004e6f74696669636174696f6e5265706c696564000000000000286bee0f0000007a61c5bcc3b3c582c48720f09f918d00"
  private val notificationRepliedBigEndian = "4204010100000018000000070000008407017300000000053a312e343200000001016f000000001e2f6f72672f667265656465736b746f702f4e6f74696669636174696f6e730000020173000000001d6f72672e667265656465736b746f702e4e6f74696669636174696f6e73000000080167000275730003017300000000134e6f74696669636174696f6e5265706c6965640000000000ee6b28000000000f7a61c5bcc3b3c582c48720f09f918d00"
  private val capabilities = "6c02000121000000070000003000000007017300050000003a312e343200000006017300050000003a312e3737000000080167000261730005017500030000001d00000004000000626f6479000000000c000000696e6c696e652d7265706c7900"
  private val serviceUnknown = "6c0300010f000000070000006800000007017300140000006f72672e667265656465736b746f702e444275730000000004017300290000006f72672e667265656465736b746f702e444275732e4572726f722e53657276696365556e6b6e6f776e00000000000000080167000173000005017500040000000a0000006e6f207365727669636500"

  private fun hex(s: String): ByteArray = s.chunked(2).map { it.toInt(16).toByte() }.toByteArray()

  // splits the message as DBusNotifications does when it reads the message from the bus
  private fun decode(msg: ByteArray): DBusMessage {
    val order = if (msg[0] == 'B'.code.toByte()) ByteOrder.BIG_ENDIAN else ByteOrder.LITTLE_ENDIAN
    val fieldsLen = ByteBuffer.wrap(msg).order(order).getInt(12)
    val bodyAt = 16 + (fieldsLen + 7) / 8 * 8
    return DBusMessage.decode(msg.copyOf(16), msg.copyOfRange(16, 16 + fieldsLen), msg.copyOfRange(bodyAt, msg.size))
  }

  @Test
  fun decodesSignal() {
    for (msg in listOf(notificationReplied, notificationRepliedBigEndian)) {
      val m = decode(hex(msg))
      assertEquals(DBusMessage.SIGNAL, m.type)
      assertEquals(":1.42", m.sender)
      assertEquals("org.freedesktop.Notifications", m.iface)
      assertEquals("NotificationReplied", m.member)
      assertEquals(listOf<Any>(4000000000L, "zażółć 👍"), m.body)
    }
  }

  @Test
  fun decodesReplyAndError() {
    val r = decode(hex(capabilities))
    assertEquals(DBusMessage.METHOD_RETURN, r.type)
    assertEquals(3, r.replySerial)
    assertEquals(":1.42", r.sender)
    assertEquals(listOf<Any>(listOf("body", "inline-reply")), r.body)
    val e = decode(hex(serviceUnknown))
    assertEquals(DBusMessage.ERROR, e.type)
    assertEquals(4, e.replySerial)
    assertEquals("org.freedesktop.DBus.Error.ServiceUnknown", e.errorName)
    assertEquals(listOf<Any>("no service"), e.body)
  }

  @Test
  fun truncatedMessageIsNotDecoded() {
    val msg = hex(notificationReplied)
    for (size in 16 until msg.size) {
      val fieldsLen = ByteBuffer.wrap(msg).order(ByteOrder.LITTLE_ENDIAN).getInt(12)
      val fieldsEnd = minOf(16 + fieldsLen, size)
      val bodyAt = minOf(16 + (fieldsLen + 7) / 8 * 8, size)
      try {
        val m = DBusMessage.decode(msg.copyOf(16), msg.copyOfRange(16, fieldsEnd), msg.copyOfRange(bodyAt, size))
        assertNotEquals(listOf<Any>(4000000000L, "zażółć 👍"), m.body, "size $size")
      } catch (e: RuntimeException) {
        // not decoded
      }
    }
  }

  @Test
  fun encodesMethodCall() {
    val msg = DBusMessage.encode(DBusMessage.METHOD_CALL, 0, 5, "org.freedesktop.Notifications", "/org/freedesktop/Notifications", "org.freedesktop.Notifications", "Notify", "susasa{sv}i") {
      string("SimpleX")
      uint(0)
      string("a\u0000b")
      array(4) { listOf("default", "", "inline-reply", "Reply").forEach { string(it) } }
      array(8) {
        align(8)
        string("x-kde-reply-placeholder-text")
        signature("s")
        string("Message")
      }
      uint(-1)
    }
    assertEquals(0, msg.size % 4)
    assertEquals('l'.code.toByte(), msg[0])
    assertEquals(5, ByteBuffer.wrap(msg).order(ByteOrder.LITTLE_ENDIAN).getInt(8))
    val m = decode(msg)
    assertEquals(DBusMessage.METHOD_CALL, m.type)
    assertEquals("org.freedesktop.Notifications", m.iface)
    assertEquals("Notify", m.member)
    // the body is decoded up to the hints
    assertEquals(listOf<Any>("SimpleX", 0L, "ab", listOf("default", "", "inline-reply", "Reply")), m.body)
    // the hints: the array length, one entry aligned to 8 bytes, then the timeout
    val bodyLen = ByteBuffer.wrap(msg).order(ByteOrder.LITTLE_ENDIAN).getInt(4)
    val body = msg.copyOfRange(msg.size - bodyLen, msg.size)
    val hints = "x-kde-reply-placeholder-text".toByteArray()
    val at = (0..body.size - hints.size).first { i -> hints.indices.all { body[i + it] == hints[it] } }
    assertEquals(0, (at - 4) % 8)
    assertEquals(listOf<Byte>(-1, -1, -1, -1), body.takeLast(4))
  }

  @Test
  fun sessionBusPath() {
    assertEquals("/run/user/1000/bus", DBusNotifications.sessionBusPath("unix:path=/run/user/1000/bus", "/run/user/1"))
    assertEquals("/run/user/1000/bus", DBusNotifications.sessionBusPath("unix:path=/run/user/1000/bus,guid=0123", null))
    assertEquals("/tmp/my bus", DBusNotifications.sessionBusPath("tcp:host=localhost,port=1;unix:path=/tmp/my%20bus", null))
    assertEquals("/run/user/1000/bus", DBusNotifications.sessionBusPath(null, "/run/user/1000"))
    assertEquals("/run/user/1000/bus", DBusNotifications.sessionBusPath("", "/run/user/1000"))
    assertNull(DBusNotifications.sessionBusPath("unix:abstract=/tmp/dbus-1", "/run/user/1000"))
    assertNull(DBusNotifications.sessionBusPath("unix:path=/tmp/%zz", null))
    assertNull(DBusNotifications.sessionBusPath(null, null))
  }

  @Test
  fun escapesMarkup() {
    assertEquals("&lt;b&gt;1 &amp; 2&lt;/b&gt; &amp;amp;", DBusNotifications.escapeMarkup("<b>1 & 2</b> &amp;"))
  }
}
