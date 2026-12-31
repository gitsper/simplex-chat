package chat.simplex.app

import chat.simplex.common.views.call.*
import kotlinx.coroutines.runBlocking
import java.io.DataInputStream
import java.net.*
import java.nio.ByteBuffer
import java.security.MessageDigest
import kotlin.concurrent.thread
import kotlin.test.*

class IceServerTestTest {
  private val realm = "example.org"
  private val user = "alice"
  private val password = "secret"
  private val closers = ArrayList<AutoCloseable>()

  @AfterTest
  fun tearDown() = closers.forEach { runCatching { it.close() } }

  // A STUN/TURN server with long-term credentials: replies to Binding, Allocate (401 first) and Refresh
  private fun reply(req: ByteArray, errorCode: Int? = null): ByteArray? {
    val msg = decodeStunMessage(req) ?: return null
    fun response(type: Int, attrs: List<Pair<Int, ByteArray>> = emptyList()) = encodeStunMessage(StunMessage(type, msg.txId, attrs))
    fun error(code: Int) = response(msg.type or 0x0110, listOf(
      0x0009 to byteArrayOf(0, 0, (code / 100).toByte(), (code % 100).toByte()) + "error".toByteArray(),
      STUN_ATTR_REALM to realm.toByteArray(),
      STUN_ATTR_NONCE to "nonce1".toByteArray(),
    ))
    if (msg.type == STUN_BINDING) return response(0x0101)
    val mi = msg.attr(STUN_ATTR_MESSAGE_INTEGRITY) ?: return error(401)
    if (errorCode != null) return error(errorCode)
    val miPos = req.size - 24
    val covered = req.copyOf(miPos).also { ByteBuffer.wrap(it).putShort(2, (miPos + 24 - 20).toShort()) }
    val key = MessageDigest.getInstance("MD5").digest("${String(msg.attr(STUN_ATTR_USERNAME)!!)}:$realm:$password".toByteArray())
    if (!stunMessageIntegrity(key, covered).contentEquals(mi)) return error(401)
    return when (msg.type) {
      TURN_ALLOCATE -> response(0x0103)
      TURN_REFRESH -> response(0x0104).also { refreshed++ }
      else -> error(400)
    }
  }

  @Volatile private var refreshed = 0

  private fun udpServer(errorCode: Int? = null, silent: Boolean = false): Int {
    val s = DatagramSocket(0, InetAddress.getLoopbackAddress())
    closers.add(s)
    thread(isDaemon = true) {
      val buf = ByteArray(2048)
      while (!s.isClosed) {
        val p = DatagramPacket(buf, buf.size)
        runCatching { s.receive(p) }.onFailure { return@thread }
        if (silent) continue
        val r = reply(buf.copyOf(p.length), errorCode) ?: continue
        s.send(DatagramPacket(r, r.size, p.socketAddress))
      }
    }
    return s.localPort
  }

  private fun tcpServer(): Int {
    val ss = ServerSocket(0, 5, InetAddress.getLoopbackAddress())
    closers.add(ss)
    thread(isDaemon = true) {
      while (!ss.isClosed) {
        val c = runCatching { ss.accept() }.getOrNull() ?: return@thread
        closers.add(c)
        thread(isDaemon = true) {
          val input = DataInputStream(c.getInputStream())
          runCatching {
            while (true) {
              val header = ByteArray(20).also { input.readFully(it) }
              val body = ByteArray(stunMessageLength(header)).also { input.readFully(it) }
              reply(header + body)?.let { c.getOutputStream().write(it) }
            }
          }
        }
      }
    }
    return ss.localPort
  }

  private fun test(line: String, timeoutMs: Long = 2000): IceServerTestResult =
    runBlocking { testIceServers(listOf(line), timeoutMs).single().result }

  private fun failed(e: IceServerTestError) = IceServerTestResult.Failed(e)

  @Test
  fun stunServerReplies() {
    val r = test("stun:127.0.0.1:${udpServer()}")
    assertTrue(r is IceServerTestResult.Ok && !r.relay, "$r")
  }

  @Test
  fun turnAllocationOverUdpAndTcp() {
    for (line in listOf("turn:$user:$password@127.0.0.1:${udpServer()}", "turn:$user:$password@127.0.0.1:${tcpServer()}?transport=tcp")) {
      refreshed = 0
      val r = test(line)
      assertTrue(r is IceServerTestResult.Ok && r.relay, "$line: $r")
      // the allocation is freed with a Refresh, its response is not awaited
      val until = System.currentTimeMillis() + 1000
      while (refreshed == 0 && System.currentTimeMillis() < until) Thread.sleep(10)
      assertEquals(1, refreshed, line)
    }
  }

  @Test
  fun wrongPassword() {
    assertEquals(failed(IceServerTestError.WrongCredentials), test("turn:$user:wrong@127.0.0.1:${udpServer()}"))
  }

  @Test
  fun serverError() {
    assertEquals(failed(IceServerTestError.Server(486, "error")), test("turn:$user:$password@127.0.0.1:${udpServer(errorCode = 486)}"))
  }

  @Test
  fun noResponse() {
    val start = System.currentTimeMillis()
    assertEquals(failed(IceServerTestError.NoResponse), test("turn:$user:$password@127.0.0.1:${udpServer(silent = true)}", timeoutMs = 1500))
    assertTrue(System.currentTimeMillis() - start in 1400..2600)
  }

  @Test
  fun connectionRefused() {
    val port = ServerSocket(0, 1, InetAddress.getLoopbackAddress()).use { it.localPort }
    val r = test("turn:$user:$password@127.0.0.1:$port?transport=tcp")
    assertTrue(r is IceServerTestResult.Failed && r.error is IceServerTestError.Connection, "$r")
  }

  @Test
  fun addressErrors() {
    val r = runBlocking { testIceServers(listOf("turn:127.0.0.1:3478", "turn:$user:$password@example.com", "http://example.com", "", "stun:host.invalid:3478")) }
    assertEquals(
      listOf(
        failed(IceServerTestError.NoCredentials),
        failed(IceServerTestError.InvalidAddress),
        failed(IceServerTestError.InvalidAddress),
        failed(IceServerTestError.HostNotFound),
      ),
      r.map { it.result }
    )
    assertEquals("turn:$user:$password@example.com", r[1].server)
    assertEquals("turn:127.0.0.1:3478", r[0].server)
  }

  @Test
  fun parseAddress() {
    assertEquals(IceServerAddress(true, "turn.example.com", 443, IceTransport.TLS), parseIceServerAddress("turns:turn.example.com:443?transport=tcp"))
    assertEquals(IceServerAddress(true, "1.2.3.4", 3478, IceTransport.TCP), parseIceServerAddress("turn:1.2.3.4:3478?transport=tcp"))
    assertEquals(IceServerAddress(false, "::1", 3478, IceTransport.UDP), parseIceServerAddress("stun:[::1]:3478"))
    assertNull(parseIceServerAddress("turn:host:-1"))
    assertNull(parseIceServerAddress("turn:host:3478?transport=sctp"))
  }
}
