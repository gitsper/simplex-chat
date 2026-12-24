package chat.simplex.common.platform

import java.io.ByteArrayOutputStream
import java.io.IOException
import java.net.StandardProtocolFamily
import java.net.UnixDomainSocketAddress
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.channels.SocketChannel
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.*
import java.util.concurrent.atomic.AtomicInteger

// Spec: spec/services/notifications.md#dbus-notifications
// Client of the Linux notification service (org.freedesktop.Notifications on the D-Bus session bus) for notifications
// with a reply field, which the notification library does not support. The texts are sent over the bus socket.
// onSignal is called on the reading thread with the unique bus name of the sender: it must not call the service.
class DBusNotifications private constructor(
  private val channel: SocketChannel,
  private val onSignal: (sender: String, member: String, args: List<Any>) -> Unit
) {
  private val serial = AtomicInteger(0)
  private val replies = ConcurrentHashMap<Int, CompletableFuture<DBusMessage>>()

  val connected: Boolean get() = channel.isOpen

  val capabilities: List<String> by lazy {
    call(NTF_NAME, NTF_PATH, NTF_NAME, "GetCapabilities").body.firstOrNull().let { caps ->
      if (caps is List<*>) caps.filterIsInstance<String>() else emptyList()
    }
  }

  // Shows a notification with the reply field ("inline-reply" in capabilities) and with the default action.
  // Returns the notification ID and the unique bus name of the service: only its signals are about this notification.
  fun notifyWithReply(title: String, text: String, replyLabel: String, replyPlaceholder: String, sendLabel: String): Pair<Long, String> {
    val body = if ("body-markup" in capabilities) escapeMarkup(text) else text
    val r = call(NTF_NAME, NTF_PATH, NTF_NAME, "Notify", "susssasa{sv}i") {
      string("SimpleX")
      uint(0)
      string("dialog-information")
      string(title)
      string(body)
      array(4) { listOf("default", "", "inline-reply", replyLabel).forEach { string(it) } }
      array(8) {
        mapOf("x-kde-reply-placeholder-text" to replyPlaceholder, "x-kde-reply-submit-button-text" to sendLabel).forEach { (k, v) ->
          align(8)
          string(k)
          signature("s")
          string(v)
        }
      }
      uint(-1)
    }
    val id = r.body.firstOrNull() as? Long ?: throw IOException("D-Bus: no notification ID")
    return id to r.sender
  }

  fun closeNotification(id: Long) {
    send(DBusMessage.METHOD_CALL, DBusMessage.NO_REPLY_EXPECTED, NTF_NAME, NTF_PATH, NTF_NAME, "CloseNotification", "u", { uint(id) })
  }

  private fun call(destination: String, path: String, iface: String, member: String, signature: String = "", body: DBusWriter.() -> Unit = {}): DBusMessage {
    val reply = CompletableFuture<DBusMessage>()
    var s = 0
    try {
      send(DBusMessage.METHOD_CALL, 0, destination, path, iface, member, signature, body) {
        s = it
        replies[it] = reply
      }
      val r = reply.get(CALL_TIMEOUT_MS, TimeUnit.MILLISECONDS)
      if (r.type != DBusMessage.METHOD_RETURN) throw IOException("D-Bus: $member failed: ${r.errorName}")
      return r
    } catch (e: TimeoutException) {
      throw IOException("D-Bus: no reply to $member")
    } catch (e: ExecutionException) {
      throw IOException("D-Bus: disconnected", e.cause)
    } finally {
      replies.remove(s)
    }
  }

  @Synchronized
  private fun send(type: Int, flags: Int, destination: String, path: String, iface: String, member: String, signature: String, body: DBusWriter.() -> Unit, beforeSend: (serial: Int) -> Unit = {}) {
    val s = serial.incrementAndGet()
    beforeSend(s)
    val bytes = ByteBuffer.wrap(DBusMessage.encode(type, flags, s, destination, path, iface, member, signature, body))
    try {
      while (bytes.hasRemaining()) channel.write(bytes)
    } catch (e: IOException) {
      close()
      throw e
    }
  }

  private fun readMessages() {
    try {
      while (true) {
        val fixed = read(16)
        val order = if (fixed[0] == 'B'.code.toByte()) ByteOrder.BIG_ENDIAN else ByteOrder.LITTLE_ENDIAN
        val lengths = ByteBuffer.wrap(fixed).order(order)
        val bodyLen = lengths.getInt(4)
        val fieldsLen = lengths.getInt(12)
        if (bodyLen < 0 || fieldsLen < 0 || bodyLen > MAX_MESSAGE_SIZE || fieldsLen > MAX_MESSAGE_SIZE) throw IOException("D-Bus: bad message size")
        val fields = read((fieldsLen + 7) / 8 * 8)
        val body = read(bodyLen)
        val msg = try {
          DBusMessage.decode(fixed, fields.copyOf(fieldsLen), body)
        } catch (e: RuntimeException) {
          Log.e(TAG, "D-Bus: message ignored: $e")
          continue
        }
        when (msg.type) {
          DBusMessage.METHOD_RETURN, DBusMessage.ERROR -> replies[msg.replySerial]?.complete(msg)
          DBusMessage.SIGNAL -> if (msg.iface == NTF_NAME) {
            try {
              onSignal(msg.sender, msg.member, msg.body)
            } catch (e: Exception) {
              Log.e(TAG, "D-Bus: error processing ${msg.member}: ${e.stackTraceToString()}")
            }
          }
        }
      }
    } catch (e: Exception) {
      if (channel.isOpen) Log.e(TAG, "D-Bus: disconnected: $e")
      close()
      replies.values.forEach { it.completeExceptionally(e) }
    }
  }

  private fun read(size: Int): ByteArray {
    val buf = ByteBuffer.allocate(size)
    while (buf.hasRemaining()) {
      if (channel.read(buf) < 0) throw IOException("D-Bus: connection closed")
    }
    return buf.array()
  }

  fun close() {
    try { channel.close() } catch (e: IOException) { /* already closed */ }
  }

  companion object {
    private const val NTF_NAME = "org.freedesktop.Notifications"
    private const val NTF_PATH = "/org/freedesktop/Notifications"
    private const val BUS_NAME = "org.freedesktop.DBus"
    private const val BUS_PATH = "/org/freedesktop/DBus"
    private const val CALL_TIMEOUT_MS = 5000L
    private const val MAX_MESSAGE_SIZE = 1 shl 24

    // Connects to the session bus at a unix socket path. Returns null without a session bus at such address.
    fun connect(
      busAddress: String? = System.getenv("DBUS_SESSION_BUS_ADDRESS"),
      runtimeDir: String? = System.getenv("XDG_RUNTIME_DIR"),
      onSignal: (sender: String, member: String, args: List<Any>) -> Unit
    ): DBusNotifications? {
      val path = sessionBusPath(busAddress, runtimeDir) ?: return null
      val channel = try {
        SocketChannel.open(StandardProtocolFamily.UNIX).also { it.connect(UnixDomainSocketAddress.of(path)) }
      } catch (e: Exception) {
        Log.w(TAG, "D-Bus: no session bus at $path: $e")
        return null
      }
      val client = DBusNotifications(channel, onSignal)
      try {
        client.authenticate()
        Thread(client::readMessages, "dbus-notifications").apply { isDaemon = true }.start()
        client.call(BUS_NAME, BUS_PATH, BUS_NAME, "Hello")
        client.call(BUS_NAME, BUS_PATH, BUS_NAME, "AddMatch", "s") { string("type='signal',sender='$NTF_NAME',interface='$NTF_NAME'") }
        return client
      } catch (e: Exception) {
        Log.e(TAG, "D-Bus: error connecting to the session bus: $e")
        client.close()
        return null
      }
    }

    // The first unix socket path of the address, for example "unix:path=/run/user/1000/bus"; the default is the bus of the user session.
    // Abstract sockets are not supported by Java.
    internal fun sessionBusPath(busAddress: String?, runtimeDir: String?): String? =
      if (busAddress.isNullOrEmpty()) {
        runtimeDir?.takeIf { it.isNotEmpty() }?.let { "$it/bus" }
      } else {
        busAddress.split(';').firstNotNullOfOrNull { address ->
          if (!address.startsWith("unix:")) null
          else address.removePrefix("unix:").split(',').firstOrNull { it.startsWith("path=") }?.removePrefix("path=")?.let(::unescapeAddress)
        }
      }

    private fun unescapeAddress(s: String): String? =
      try {
        val bytes = ByteArrayOutputStream()
        var i = 0
        while (i < s.length) {
          if (s[i] == '%') {
            bytes.write(s.substring(i + 1, i + 3).toInt(16))
            i += 3
          } else {
            bytes.write(s[i].code)
            i++
          }
        }
        bytes.toString(Charsets.UTF_8)
      } catch (e: RuntimeException) {
        null
      }

    // The service shows the notification text as markup when it has the "body-markup" capability.
    internal fun escapeMarkup(s: String): String = s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
  }

  // SASL EXTERNAL: the bus compares the user ID sent with the credentials of the socket.
  private fun authenticate() {
    val uid = Files.getAttribute(Path.of("/proc/self"), "unix:uid").toString()
    val hexUid = uid.toByteArray(Charsets.US_ASCII).joinToString("") { "%02x".format(it) }
    writeAscii("\u0000AUTH EXTERNAL $hexUid\r\n")
    val line = StringBuilder()
    while (!line.endsWith("\r\n")) {
      if (line.length > 256) throw IOException("D-Bus: bad authentication reply")
      line.append(read(1)[0].toInt().toChar())
    }
    if (!line.startsWith("OK ")) throw IOException("D-Bus: authentication rejected")
    writeAscii("BEGIN\r\n")
  }

  private fun writeAscii(s: String) {
    val bytes = ByteBuffer.wrap(s.toByteArray(Charsets.US_ASCII))
    while (bytes.hasRemaining()) channel.write(bytes)
  }
}

// A D-Bus message with the header fields and the body types that the notification service uses
class DBusMessage(
  val type: Int,
  val replySerial: Int,
  val sender: String,
  val iface: String,
  val member: String,
  val errorName: String,
  val body: List<Any>
) {
  companion object {
    const val METHOD_CALL = 1
    const val METHOD_RETURN = 2
    const val ERROR = 3
    const val SIGNAL = 4
    const val NO_REPLY_EXPECTED = 1

    private const val PATH = 1
    private const val INTERFACE = 2
    private const val MEMBER = 3
    private const val ERROR_NAME = 4
    private const val REPLY_SERIAL = 5
    private const val DESTINATION = 6
    private const val SENDER = 7
    private const val SIGNATURE = 8

    fun encode(type: Int, flags: Int, serial: Int, destination: String, path: String, iface: String, member: String, signature: String, body: DBusWriter.() -> Unit): ByteArray {
      val b = DBusWriter().apply(body)
      val w = DBusWriter()
      w.byte('l'.code)
      w.byte(type)
      w.byte(flags)
      w.byte(1)
      w.uint(b.size.toLong())
      w.uint(serial.toLong())
      w.array(8) {
        field(PATH, "o", path)
        field(INTERFACE, "s", iface)
        field(MEMBER, "s", member)
        field(DESTINATION, "s", destination)
        if (signature.isNotEmpty()) field(SIGNATURE, "g", signature)
      }
      w.align(8)
      return w.bytes() + b.bytes()
    }

    private fun DBusWriter.field(code: Int, type: String, value: String) {
      align(8)
      byte(code)
      signature(type)
      if (type == "g") signature(value) else string(value)
    }

    // fixed is the first 16 bytes of the message, fields is the array of header fields without its length.
    // Throws RuntimeException for a message that cannot be decoded.
    fun decode(fixed: ByteArray, fields: ByteArray, body: ByteArray): DBusMessage {
      val order = if (fixed[0] == 'B'.code.toByte()) ByteOrder.BIG_ENDIAN else ByteOrder.LITTLE_ENDIAN
      var replySerial = 0
      var signature = ""
      val strings = HashMap<Int, String>()
      val f = DBusReader(fields, order)
      // all fields in the specification have one of these types, so a field of another type ends the known fields
      while (f.hasRemaining()) {
        f.align(8)
        val code = f.byte()
        when (f.signature()) {
          "s", "o" -> strings[code] = f.string()
          "g" -> f.signature().let { if (code == SIGNATURE) signature = it }
          "u" -> f.uint().let { if (code == REPLY_SERIAL) replySerial = it.toInt() }
          else -> break
        }
      }
      return DBusMessage(
        type = fixed[1].toInt(),
        replySerial = replySerial,
        sender = strings[SENDER] ?: "",
        iface = strings[INTERFACE] ?: "",
        member = strings[MEMBER] ?: "",
        errorName = strings[ERROR_NAME] ?: "",
        body = decodeBody(signature, DBusReader(body, order))
      )
    }

    // Strings, unsigned integers (as Long) and arrays of strings, up to the first value of another type
    private fun decodeBody(signature: String, r: DBusReader): List<Any> {
      val values = ArrayList<Any>()
      var i = 0
      while (i < signature.length) {
        when (signature[i]) {
          's', 'o' -> values.add(r.string())
          'u' -> values.add(r.uint())
          'a' -> {
            if (signature.getOrNull(i + 1) != 's') return values
            i++
            val end = r.uint() + r.position
            val strings = ArrayList<String>()
            while (r.position < end) strings.add(r.string())
            values.add(strings)
          }
          else -> return values
        }
        i++
      }
      return values
    }
  }
}

class DBusWriter {
  private var buf = ByteArray(256)
  var size = 0
    private set

  fun bytes(): ByteArray = buf.copyOf(size)

  fun align(n: Int) {
    while (size % n != 0) byte(0)
  }

  fun byte(v: Int) {
    if (size == buf.size) buf = buf.copyOf(size * 2)
    buf[size++] = v.toByte()
  }

  fun uint(v: Long) {
    align(4)
    for (i in 0..3) byte((v shr (8 * i)).toInt())
  }

  // D-Bus strings cannot contain the zero character: the bus disconnects the sender of such message
  fun string(s: String) {
    val bytes = s.replace("\u0000", "").toByteArray(Charsets.UTF_8)
    uint(bytes.size.toLong())
    bytes.forEach { byte(it.toInt()) }
    byte(0)
  }

  fun signature(s: String) {
    val bytes = s.toByteArray(Charsets.US_ASCII)
    byte(bytes.size)
    bytes.forEach { byte(it.toInt()) }
    byte(0)
  }

  // The length of an array does not include the padding before its first element
  fun array(elementAlignment: Int, elements: DBusWriter.() -> Unit) {
    uint(0)
    val lengthAt = size - 4
    align(elementAlignment)
    val start = size
    elements()
    val length = size - start
    for (i in 0..3) buf[lengthAt + i] = (length shr (8 * i)).toByte()
  }
}

// Throws RuntimeException when the data ends before the value
class DBusReader(bytes: ByteArray, order: ByteOrder) {
  private val b = ByteBuffer.wrap(bytes).order(order)

  val position: Int get() = b.position()

  fun hasRemaining(): Boolean = b.hasRemaining()

  fun align(n: Int) {
    b.position((b.position() + n - 1) / n * n)
  }

  fun byte(): Int = b.get().toInt() and 0xff

  fun uint(): Long {
    align(4)
    return b.getInt().toLong() and 0xffffffffL
  }

  fun string(): String = text(uint().toInt())

  fun signature(): String = text(byte())

  private fun text(length: Int): String {
    if (length < 0 || length >= b.remaining()) throw IllegalArgumentException("D-Bus: bad string length")
    val bytes = ByteArray(length)
    b.get(bytes)
    b.get()
    return String(bytes, Charsets.UTF_8)
  }
}
