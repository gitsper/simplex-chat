package chat.simplex.common.views.call

import kotlinx.coroutines.*
import java.io.*
import java.net.*
import java.nio.ByteBuffer
import java.security.MessageDigest
import java.security.SecureRandom
import java.security.cert.CertificateException
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import javax.net.ssl.*

data class IceServerTestLine(val server: String, val result: IceServerTestResult)

sealed class IceServerTestResult {
  data class Ok(val relay: Boolean, val rttMs: Long): IceServerTestResult()
  data class Failed(val error: IceServerTestError): IceServerTestResult()
}

sealed class IceServerTestError {
  object InvalidAddress: IceServerTestError()
  object NoCredentials: IceServerTestError()
  object HostNotFound: IceServerTestError()
  object NoResponse: IceServerTestError()
  data class Connection(val message: String): IceServerTestError()
  object TlsCertificate: IceServerTestError()
  data class Tls(val message: String): IceServerTestError()
  object WrongCredentials: IceServerTestError()
  data class Server(val code: Int, val reason: String): IceServerTestError()
}

enum class IceTransport { UDP, TCP, TLS }

data class IceServerAddress(val turn: Boolean, val host: String, val port: Int, val transport: IceTransport)

const val ICE_SERVER_TEST_TIMEOUT = 5000L

suspend fun testIceServers(lines: List<String>, timeoutMs: Long = ICE_SERVER_TEST_TIMEOUT): List<IceServerTestLine> = coroutineScope {
  lines.filter { it.isNotBlank() }.map { line ->
    async {
      val server = parseRTCIceServer(line)
      val url = server?.urls?.firstOrNull()
      if (server == null || url == null || parseIceServerAddress(url) == null) {
        IceServerTestLine(line, IceServerTestResult.Failed(IceServerTestError.InvalidAddress))
      } else {
        IceServerTestLine(url, testIceServer(server, timeoutMs))
      }
    }
  }.awaitAll()
}

suspend fun testIceServer(server: RTCIceServer, timeoutMs: Long = ICE_SERVER_TEST_TIMEOUT): IceServerTestResult {
  val address = server.urls.firstOrNull()?.let(::parseIceServerAddress)
    ?: return IceServerTestResult.Failed(IceServerTestError.InvalidAddress)
  val username = server.username
  val credential = server.credential
  if (address.turn && (username.isNullOrEmpty() || credential.isNullOrEmpty())) {
    return IceServerTestResult.Failed(IceServerTestError.NoCredentials)
  }
  // DNS resolution can't be interrupted, so the result is not awaited longer than the timeout
  return withTimeoutOrNull(timeoutMs + 1000) {
    runInterruptible(Dispatchers.IO) {
      runIceServerTest(address, username, credential, System.currentTimeMillis() + timeoutMs)
    }
  } ?: IceServerTestResult.Failed(IceServerTestError.NoResponse)
}

fun parseIceServerAddress(url: String): IceServerAddress? {
  val (scheme, rest) = url.split(":", limit = 2).takeIf { it.size == 2 } ?: return null
  val (hostPort, query) = rest.split("?", limit = 2).let { it[0] to it.getOrNull(1) }
  val portSep = hostPort.lastIndexOf(':')
  if (portSep <= 0) return null
  val host = hostPort.substring(0, portSep).removePrefix("[").removeSuffix("]")
  val port = hostPort.substring(portSep + 1).toIntOrNull()?.takeIf { it in 1..65535 } ?: return null
  val transportParam = query?.split("&")?.firstNotNullOfOrNull { p ->
    p.split("=", limit = 2).takeIf { it.size == 2 && it[0] == "transport" }?.get(1)
  }
  return when (scheme) {
    "stun", "turn" -> {
      val transport = when (transportParam) {
        null, "udp" -> IceTransport.UDP
        "tcp" -> IceTransport.TCP
        else -> return null
      }
      IceServerAddress(turn = scheme == "turn", host, port, transport)
    }
    "stuns", "turns" -> IceServerAddress(turn = scheme == "turns", host, port, IceTransport.TLS)
    else -> null
  }
}

private fun runIceServerTest(a: IceServerAddress, username: String?, credential: String?, deadline: Long): IceServerTestResult =
  try {
    openStunTransport(a, deadline).use { t ->
      val start = System.currentTimeMillis()
      if (!a.turn) {
        val r = t.request(stunRequest(STUN_BINDING), deadline)
        val rtt = System.currentTimeMillis() - start
        if (r.isSuccess) IceServerTestResult.Ok(relay = false, rtt) else serverError(r)
      } else {
        testTurnAllocation(t, username ?: "", credential ?: "", start, deadline)
      }
    }
  } catch (e: UnknownHostException) {
    IceServerTestResult.Failed(IceServerTestError.HostNotFound)
  } catch (e: SocketTimeoutException) {
    IceServerTestResult.Failed(IceServerTestError.NoResponse)
  } catch (e: SSLException) {
    val certError = generateSequence<Throwable>(e) { it.cause }.any { it is CertificateException }
    IceServerTestResult.Failed(if (certError) IceServerTestError.TlsCertificate else IceServerTestError.Tls(e.message ?: e.toString()))
  } catch (e: IOException) {
    IceServerTestResult.Failed(IceServerTestError.Connection(e.message ?: e.toString()))
  }

private fun testTurnAllocation(t: StunTransport, username: String, credential: String, start: Long, deadline: Long): IceServerTestResult {
  var r = t.request(stunRequest(TURN_ALLOCATE, listOf(requestedTransportUdp)), deadline)
  val rtt = System.currentTimeMillis() - start
  if (r.isSuccess) return IceServerTestResult.Ok(relay = true, rtt)
  if (r.errorCode != 401) return serverError(r)
  val realm = r.attr(STUN_ATTR_REALM) ?: return serverError(r)
  val key = md5("$username:${String(realm)}:$credential")
  var attempts = 0
  while (true) {
    val nonce = r.attr(STUN_ATTR_NONCE) ?: return serverError(r)
    val auth = listOf(STUN_ATTR_USERNAME to username.toByteArray(), STUN_ATTR_REALM to realm, STUN_ATTR_NONCE to nonce)
    r = t.request(stunRequest(TURN_ALLOCATE, listOf(requestedTransportUdp) + auth, key), deadline)
    when {
      r.isSuccess -> {
        // free the allocation, the response is not needed
        runCatching { t.send(stunRequest(TURN_REFRESH, listOf(STUN_ATTR_LIFETIME to ByteArray(4)) + auth, key)) }
        return IceServerTestResult.Ok(relay = true, rtt)
      }
      r.errorCode == 438 && attempts++ == 0 -> continue // stale nonce
      r.errorCode == 401 || r.errorCode == 441 -> return IceServerTestResult.Failed(IceServerTestError.WrongCredentials)
      else -> return serverError(r)
    }
  }
}

private fun serverError(r: StunMessage): IceServerTestResult =
  IceServerTestResult.Failed(IceServerTestError.Server(r.errorCode ?: 0, r.errorReason ?: ""))

internal const val STUN_BINDING = 0x0001
internal const val TURN_ALLOCATE = 0x0003
internal const val TURN_REFRESH = 0x0004
internal const val STUN_ATTR_USERNAME = 0x0006
internal const val STUN_ATTR_MESSAGE_INTEGRITY = 0x0008
internal const val STUN_ATTR_ERROR_CODE = 0x0009
internal const val STUN_ATTR_LIFETIME = 0x000D
internal const val STUN_ATTR_REALM = 0x0014
internal const val STUN_ATTR_NONCE = 0x0015
internal const val STUN_ATTR_REQUESTED_TRANSPORT = 0x0019
internal const val STUN_MAGIC_COOKIE = 0x2112A442
private const val STUN_HEADER_SIZE = 20

private val requestedTransportUdp = STUN_ATTR_REQUESTED_TRANSPORT to byteArrayOf(17, 0, 0, 0)

internal class StunMessage(val type: Int, val txId: ByteArray, val attrs: List<Pair<Int, ByteArray>>) {
  val isSuccess: Boolean get() = type and 0x0110 == 0x0100
  val isError: Boolean get() = type and 0x0110 == 0x0110
  fun attr(t: Int): ByteArray? = attrs.firstOrNull { it.first == t }?.second
  val errorCode: Int? get() = attr(STUN_ATTR_ERROR_CODE)?.takeIf { isError && it.size >= 4 }?.let { (it[2].toInt() and 7) * 100 + (it[3].toInt() and 0xFF) }
  val errorReason: String? get() = attr(STUN_ATTR_ERROR_CODE)?.takeIf { it.size > 4 }?.let { String(it, 4, it.size - 4) }
}

internal fun stunRequest(type: Int, attrs: List<Pair<Int, ByteArray>> = emptyList(), key: ByteArray? = null): ByteArray {
  val txId = ByteArray(12).also { SecureRandom().nextBytes(it) }
  return encodeStunMessage(StunMessage(type, txId, attrs), key)
}

internal fun encodeStunMessage(msg: StunMessage, key: ByteArray? = null): ByteArray {
  val body = ByteArrayOutputStream()
  for ((t, v) in msg.attrs) writeStunAttr(body, t, v)
  val header = { length: Int ->
    ByteBuffer.allocate(STUN_HEADER_SIZE).putShort(msg.type.toShort()).putShort(length.toShort()).putInt(STUN_MAGIC_COOKIE).put(msg.txId).array()
  }
  if (key == null) return header(body.size()) + body.toByteArray()
  // MESSAGE-INTEGRITY covers the header with the length that includes this attribute (RFC 8489, 14.5)
  val covered = header(body.size() + 24) + body.toByteArray()
  writeStunAttr(body, STUN_ATTR_MESSAGE_INTEGRITY, stunMessageIntegrity(key, covered))
  return header(body.size()) + body.toByteArray()
}

internal fun stunMessageIntegrity(key: ByteArray, covered: ByteArray): ByteArray =
  Mac.getInstance("HmacSHA1").apply { init(SecretKeySpec(key, "HmacSHA1")) }.doFinal(covered)

private fun writeStunAttr(out: ByteArrayOutputStream, type: Int, value: ByteArray) {
  out.write(ByteBuffer.allocate(4).putShort(type.toShort()).putShort(value.size.toShort()).array())
  out.write(value)
  out.write(ByteArray((4 - value.size % 4) % 4))
}

internal fun decodeStunMessage(bytes: ByteArray): StunMessage? {
  if (bytes.size < STUN_HEADER_SIZE) return null
  val b = ByteBuffer.wrap(bytes)
  val type = b.short.toInt() and 0xFFFF
  val length = b.short.toInt() and 0xFFFF
  if (type and 0xC000 != 0 || b.int != STUN_MAGIC_COOKIE || bytes.size < STUN_HEADER_SIZE + length) return null
  val txId = ByteArray(12).also { b.get(it) }
  val attrs = ArrayList<Pair<Int, ByteArray>>()
  val end = STUN_HEADER_SIZE + length
  while (b.position() + 4 <= end) {
    val t = b.short.toInt() and 0xFFFF
    val len = b.short.toInt() and 0xFFFF
    if (b.position() + len > end) return null
    attrs.add(t to ByteArray(len).also { b.get(it) })
    b.position(minOf(end, b.position() + (4 - len % 4) % 4))
  }
  return StunMessage(type, txId, attrs)
}

internal fun stunMessageLength(header: ByteArray): Int = ((header[2].toInt() and 0xFF) shl 8) or (header[3].toInt() and 0xFF)

private fun md5(s: String): ByteArray = MessageDigest.getInstance("MD5").digest(s.toByteArray())

private interface StunTransport: Closeable {
  fun send(msg: ByteArray)
  fun request(msg: ByteArray, deadline: Long): StunMessage
}

private fun remaining(deadline: Long): Int =
  (deadline - System.currentTimeMillis()).toInt().also { if (it <= 0) throw SocketTimeoutException() }

private fun openStunTransport(a: IceServerAddress, deadline: Long): StunTransport =
  when (a.transport) {
    IceTransport.UDP -> UdpStunTransport(InetSocketAddress(InetAddress.getByName(a.host), a.port))
    IceTransport.TCP -> StreamStunTransport(connectTcp(a, deadline))
    IceTransport.TLS -> {
      val factory = SSLSocketFactory.getDefault() as SSLSocketFactory
      val s = factory.createSocket(connectTcp(a, deadline), a.host, a.port, true) as SSLSocket
      s.sslParameters = s.sslParameters.apply { endpointIdentificationAlgorithm = "HTTPS" }
      s.soTimeout = remaining(deadline)
      s.startHandshake()
      StreamStunTransport(s)
    }
  }

private fun connectTcp(a: IceServerAddress, deadline: Long): Socket {
  val s = Socket()
  try {
    s.connect(InetSocketAddress(InetAddress.getByName(a.host), a.port), remaining(deadline))
  } catch (e: IOException) {
    s.close()
    throw e
  }
  return s
}

private class UdpStunTransport(private val address: InetSocketAddress): StunTransport {
  private val socket = DatagramSocket()

  override fun send(msg: ByteArray) = socket.send(DatagramPacket(msg, msg.size, address))

  // retransmits as RFC 8489, 6.2.1, with the initial RTO of 500 ms
  override fun request(msg: ByteArray, deadline: Long): StunMessage {
    var rto = 500
    val buf = ByteArray(2048)
    while (true) {
      send(msg)
      val resendAt = System.currentTimeMillis() + rto
      while (System.currentTimeMillis() < resendAt) {
        socket.soTimeout = minOf(resendAt - System.currentTimeMillis(), remaining(deadline).toLong()).toInt().coerceAtLeast(1)
        val p = DatagramPacket(buf, buf.size)
        try {
          socket.receive(p)
        } catch (e: SocketTimeoutException) {
          remaining(deadline)
          continue
        }
        val r = decodeStunMessage(buf.copyOf(p.length))
        if (p.address == address.address && r != null && r.txId.contentEquals(msg.copyOfRange(8, 20))) return r
      }
      rto *= 2
    }
  }

  override fun close() = socket.close()
}

private class StreamStunTransport(private val socket: Socket): StunTransport {
  private val input = DataInputStream(socket.getInputStream())

  override fun send(msg: ByteArray) {
    socket.getOutputStream().write(msg)
    socket.getOutputStream().flush()
  }

  override fun request(msg: ByteArray, deadline: Long): StunMessage {
    send(msg)
    while (true) {
      socket.soTimeout = remaining(deadline)
      val header = ByteArray(STUN_HEADER_SIZE).also { input.readFully(it) }
      val body = ByteArray(stunMessageLength(header)).also { input.readFully(it) }
      val r = decodeStunMessage(header + body) ?: throw IOException("not a STUN server")
      if (r.txId.contentEquals(msg.copyOfRange(8, 20))) return r
    }
  }

  override fun close() = socket.close()
}
