// Runs two headless Chromium peers with call.js; the test plays the native app and the chat core.
// Media can only flow through UDP relays controlled by the test, so outages and path changes are simulated
// by dropping packets in the relays, and slow or lossy networks by delaying and dropping them.
const http = require("http")
const crypto = require("crypto")
const fs = require("fs")
const path = require("path")
const dgram = require("dgram")
const {chromium} = require("playwright-core")
const LZString = require("lz-string")

const ROOT = path.join(__dirname, "..")
const PAGE_FILES = {
  "/android/call.html": path.join(ROOT, "src/android/call.html"),
  "/android/style.css": path.join(ROOT, "src/android/style.css"),
  "/call.js": path.join(ROOT, "dist/call.js"),
  "/lz-string.min.js": path.join(ROOT, "node_modules/lz-string/libs/lz-string.min.js"),
}
const CONTENT_TYPES = {".html": "text/html", ".js": "text/javascript", ".css": "text/css"}

const startTime = Date.now()
function log(...args) {
  if (process.env.VERBOSE) console.log(((Date.now() - startTime) / 1000).toFixed(1).padStart(6), ...args)
}

const sleep = (ms) => new Promise((r) => setTimeout(r, ms))
const decode = (s) => JSON.parse(LZString.decompressFromBase64(s))
const encode = (x) => LZString.compressToBase64(JSON.stringify(x))

function servePage() {
  const server = http.createServer((req, res) => {
    const file = PAGE_FILES[new URL(req.url, "http://localhost").pathname]
    if (!file) return res.writeHead(404).end()
    res.writeHead(200, {"Content-Type": CONTENT_TYPES[path.extname(file)]}).end(fs.readFileSync(file))
  })
  return new Promise((resolve) => server.listen(0, "127.0.0.1", () => resolve(server)))
}

function bindUdp(ip) {
  return new Promise((resolve) => {
    const socket = dgram.createSocket("udp4")
    socket.bind(0, ip, () => resolve(socket))
  })
}

// One direction of the network: packets are lost with probability loss (%), wait in a drop-tail queue of
// up to queue ms to be sent at rate kbit/s (0 - unlimited), and arrive after delay plus 0..jitter ms, in order.
class Link {
  constructor() {
    this.set()
  }

  set({delay = 0, jitter = 0, loss = 0, rate = 0, queue = 300} = {}) {
    Object.assign(this, {delay, jitter, loss, rate, queue})
    this.busyUntil = 0
    this.lastArrival = 0
  }

  send(size, deliver) {
    if (Math.random() * 100 < this.loss) return
    const now = performance.now()
    let sent = now
    if (this.rate) {
      sent = Math.max(now, this.busyUntil)
      if (sent - now > this.queue) return
      this.busyUntil = sent + (size * 8) / this.rate
    }
    const arrival = Math.max(sent + this.delay + Math.random() * this.jitter, this.lastArrival)
    this.lastArrival = arrival
    if (arrival - now < 1) deliver()
    else setTimeout(deliver, arrival - now)
  }
}

// Relays one ICE generation: each peer is told that the other peer is at the relay socket.
class Relay {
  constructor(network, ip) {
    this.network = network
    this.ip = ip
    this.ufrag = {A: undefined, B: undefined}
    this.real = {A: undefined, B: undefined}
    this.dead = false
    this.forwarded = 0
  }

  async open() {
    this.sockets = {A: await bindUdp(this.ip), B: await bindUdp(this.ip)}
    this.sockets.A.on("message", (msg, from) => this.forward(msg, from, "B", "A"))
    this.sockets.B.on("message", (msg, from) => this.forward(msg, from, "A", "B"))
  }

  // socket A is advertised to B as A's address, so packets on it come from B and go to A via socket B
  forward(msg, from, sender, receiver) {
    if (this.dead || this.network.down) return
    this.real[sender] = from
    const to = this.real[receiver]
    if (!to) return
    this.forwarded++
    this.network.links[sender].send(msg.length, () => {
      if (!this.dead && !this.closed) this.sockets[sender].send(msg, to.port, to.address)
    })
  }

  port(side) {
    return this.sockets[side].address().port
  }

  close() {
    this.closed = true
    this.sockets.A.close()
    this.sockets.B.close()
  }
}

// paths: the number of relays, each advertised as a separate candidate, for one candidate of each ICE generation
class Network {
  constructor(paths = 1) {
    this.down = false
    this.relays = []
    this.paths = paths
    // links by sender: links.A delivers packets from A to B
    this.links = {A: new Link(), B: new Link()}
  }

  setLink(conditions) {
    this.links.A.set(conditions)
    this.links.B.set(conditions)
  }

  // Returns the rewritten candidates, none if the candidate cannot be relayed.
  async route(side, candidate) {
    const [, component, protocol, , ip, port] = candidate.candidate.split(" ")
    if (protocol.toLowerCase() !== "udp" || ip.includes(":") || component !== "1") return []
    const ufrag = candidate.usernameFragment
    if (this.relays.some((r) => r.ufrag[side] === ufrag)) return []
    const routed = []
    for (let path = 0; path < this.paths; path++) {
      let relay = this.relays.find((r) => !r.dead && r.ufrag[side] === undefined)
      if (!relay) {
        relay = new Relay(this, ip)
        await relay.open()
        this.relays.push(relay)
      }
      relay.ufrag[side] = ufrag
      relay.real[side] = {address: ip, port: +port}
      log(`relay ${this.relays.indexOf(relay)}: ${side} ${ip}:${port} -> ${relay.ip}:${relay.port(side)}`)
      const parts = candidate.candidate.split(" ")
      parts[4] = relay.ip
      parts[5] = String(relay.port(side))
      routed.push({...candidate, candidate: parts.join(" ")})
    }
    return routed
  }

  // Takes and returns compressed session description and candidates, as in signaling messages
  async routeSignal(side, session, iceCandidates) {
    // candidates in SDP would connect the peers directly, bypassing the relays
    if (session && decode(session).sdp.includes("a=candidate:")) throw new Error(`${side}: SDP has ICE candidates`)
    const routed = []
    for (const c of decode(iceCandidates)) {
      if (c?.candidate) routed.push(...(await this.route(side, c)))
    }
    return {session, iceCandidates: encode(routed)}
  }

  // Addresses of all current ICE generations become unreachable, as when a device switches networks.
  changePath() {
    for (const relay of this.relays) relay.dead = true
  }

  close() {
    for (const relay of this.relays) relay.close()
  }
}

class Peer {
  constructor(name, page) {
    this.name = name
    this.page = page
    this.messages = []
    this.waiters = []
    this.onResponse = async () => {}
  }

  async open(url) {
    await this.page.exposeFunction("sendToTest", (json) => this.receive(JSON.parse(json)))
    this.consoleLog = []
    this.page.on("console", (m) => {
      this.consoleLog.push(m.text())
      log(`${this.name} console:`, m.text().slice(0, 200))
    })
    this.page.on("pageerror", (e) => log(`${this.name} page error:`, e.message))
    await this.page.goto(url)
    await this.page.evaluate(() => {
      sendMessageToNative = (msg) => window.sendToTest(JSON.stringify(msg))
    })
  }

  receive(msg) {
    msg.time = Date.now()
    const resp = msg.resp
    log(`${this.name} <-`, resp.type, resp.state?.connectionState ?? "", resp.session ? "with session" : "")
    this.messages.push(msg)
    if (!msg.command) this.onResponse(resp).catch((e) => log(`${this.name} response error`, e))
    this.waiters = this.waiters.filter((w) => !(w.pred(msg) && (w.resolve(msg), true)))
  }

  connectionStates() {
    return this.messages.filter((m) => m.resp.type === "connection").map((m) => m.resp.state.connectionState)
  }

  connectedPairs() {
    return this.messages.filter((m) => m.resp.type === "connected").map((m) => m.resp.connectionInfo.iceCandidatePair.id)
  }

  selectedPair() {
    return this.page.evaluate(async () => {
      let id
      ;(await activeCall.connection.getStats()).forEach((s) => {
        if (s.type === "transport") id = s.selectedCandidatePairId
      })
      return id
    })
  }

  sessionsSent() {
    return this.messages.filter((m) => m.resp.type === "ice" && !m.command && m.resp.session).length
  }

  ended() {
    return this.messages.some((m) => m.resp.type === "ended")
  }

  waitFor(pred, timeout, what) {
    const found = this.messages.find(pred)
    if (found) return Promise.resolve(found)
    return new Promise((resolve, reject) => {
      const waiter = {
        pred,
        resolve: (msg) => {
          clearTimeout(timer)
          resolve(msg)
        },
      }
      this.waiters.push(waiter)
      const timer = setTimeout(() => {
        this.waiters = this.waiters.filter((w) => w !== waiter)
        reject(new Error(`${this.name}: no ${what} in ${timeout}ms, connection states: ${this.connectionStates()}`))
      }, timeout)
    })
  }

  waitForState(state, timeout, after = 0) {
    const pred = (m) => m.resp.type === "connection" && m.resp.state.connectionState === state && this.messages.indexOf(m) >= after
    return this.waitFor(pred, timeout, `"${state}" state`)
  }

  waitForEnded(timeout) {
    return this.waitFor((m) => m.resp.type === "ended", timeout, "ended")
  }

  command(command) {
    log(`${this.name} ->`, command.type, command.session ? "with session" : "")
    return this.page.evaluate((c) => processCommand({corrId: 0, command: c}), command)
  }

  async setTimeouts(timeouts) {
    await this.page.evaluate((t) => {
      if (t.reconnectTimeout) reconnectTimeout = t.reconnectTimeout
      if (t.iceRestartInterval) iceRestartInterval = t.iceRestartInterval
    }, timeouts)
  }

  async receivedBytes() {
    return (await this.inboundAudio()).bytesReceived
  }

  // energy grows only when received audio is decoded, i.e. it is decrypted with the right key
  async receivedAudioEnergy() {
    return (await this.inboundAudio()).totalAudioEnergy
  }

  // Resolves with the time when the first frame of the peer's media is decoded, or undefined after timeout.
  async firstMedia(kind, timeout) {
    const until = Date.now() + timeout
    while (Date.now() < until) {
      const decoded = await this.page
        .evaluate(async (kind) => {
          if (!activeCall?.connection) return false
          let found = false
          ;(await activeCall.connection.getStats()).forEach((s) => {
            if (s.type === "inbound-rtp" && s.kind === kind && (kind === "video" ? s.framesDecoded : s.totalAudioEnergy) > 0) found = true
          })
          return found
        }, kind)
        .catch(() => undefined)
      if (decoded === undefined) return
      if (decoded) return Date.now()
      await sleep(50)
    }
  }

  // Cumulative counters of the main media streams and the selected candidate pair, as reported by getStats
  mediaStats() {
    return this.page.evaluate(async () => {
      const report = await activeCall.connection.getStats()
      const main = {}
      const pick = (key, s, bytes) => {
        if (!main[key] || s[bytes] > main[key][bytes]) main[key] = s
      }
      report.forEach((s) => {
        if (s.type === "inbound-rtp") pick("in-" + s.kind, s, "bytesReceived")
        if (s.type === "outbound-rtp") pick("out-" + s.kind, s, "bytesSent")
        if (s.type === "transport" && s.selectedCandidatePairId) main.pair = report.get(s.selectedCandidatePairId)
      })
      const fields = (s, names) => s && Object.fromEntries(names.map((n) => [n, s[n]]))
      const rtp = ["bytesReceived", "packetsReceived", "packetsLost", "jitter", "jitterBufferDelay", "jitterBufferEmittedCount"]
      return {
        time: Date.now(),
        videoIn: fields(main["in-video"], [
          ...rtp,
          "framesDecoded",
          "frameWidth",
          "frameHeight",
          "freezeCount",
          "totalFreezesDuration",
          "keyFramesDecoded",
          "pliCount",
          "nackCount",
          "retransmittedBytesReceived",
        ]),
        videoCodec: main["in-video"] && report.get(main["in-video"].codecId)?.mimeType,
        audioIn: fields(main["in-audio"], [...rtp, "concealedSamples", "totalSamplesReceived"]),
        videoOut: fields(main["out-video"], [
          "bytesSent",
          "frameWidth",
          "frameHeight",
          "framesEncoded",
          "targetBitrate",
          "qualityLimitationReason",
          "encoderImplementation",
        ]),
        pair: fields(main.pair, ["currentRoundTripTime", "availableOutgoingBitrate"]),
      }
    })
  }

  // the codecs of the received and sent camera video, and the number of received frames that were decoded,
  // i.e. decrypted with the right key
  inboundVideo() {
    return this.page.evaluate(async () => {
      const stats = await activeCall.connection.getStats()
      let video
      let sent
      stats.forEach((s) => {
        if (s.type === "inbound-rtp" && s.kind === "video" && (!video || s.bytesReceived > video.bytesReceived)) video = s
        if (s.type === "outbound-rtp" && s.kind === "video" && (!sent || s.bytesSent > sent.bytesSent)) sent = s
      })
      return {
        codec: stats.get(video?.codecId)?.mimeType,
        sentCodec: stats.get(sent?.codecId)?.mimeType,
        framesDecoded: video?.framesDecoded ?? 0,
      }
    })
  }

  inboundAudio() {
    return this.page.evaluate(async () => {
      let audio
      ;(await activeCall.connection.getStats()).forEach((s) => {
        if (s.type === "inbound-rtp" && s.kind === "audio" && (!audio || s.bytesReceived > audio.bytesReceived)) audio = s
      })
      return {bytesReceived: audio?.bytesReceived ?? 0, totalAudioEnergy: audio?.totalAudioEnergy ?? 0}
    })
  }
}

// Signaling stops while the network is down and resumes in order, as messages queued in SMP servers.
class Signaling {
  constructor(network) {
    this.network = network
    this.queue = Promise.resolve()
    this.closed = false
  }

  send(deliver) {
    this.queue = this.queue.then(async () => {
      while (this.network.down && !this.closed) await sleep(100)
      if (!this.closed) await deliver().catch((e) => log("signaling error", e.message))
    })
  }
}

// useWorker encrypts media in a worker (true), as the desktop app does, or in the page (false), for both peers or as {A, B};
// by default, as the Android app does, in a worker when the browser has RTCRtpScriptTransform;
// fakeVideo is a .y4m or .mjpeg file that the fake camera plays in a loop instead of a test pattern;
// link sets the network conditions in both directions (Link);
// paths is the number of separate routes for each candidate (Network);
// pageInit is a function, with its argument, that runs in both pages before call.js (addInitScript of Playwright).
async function openPeers({useWorker, fakeVideo = process.env.FAKE_VIDEO, link, pageInit, paths} = {}) {
  const server = await servePage()
  const url = `http://localhost:${server.address().port}/android/call.html`
  const browser = await chromium.launch({
    executablePath: process.env.CHROME,
    args: [
      "--use-fake-ui-for-media-stream",
      "--use-fake-device-for-media-stream",
      "--disable-features=WebRtcHideLocalIpsWithMdns",
      "--autoplay-policy=no-user-gesture-required",
      ...(fakeVideo ? [`--use-file-for-fake-video-capture=${fakeVideo}`] : []),
    ],
  })
  const newPeer = async (name) => {
    const context = await browser.newContext({permissions: ["camera", "microphone"]})
    if (pageInit) await context.addInitScript(...pageInit)
    const peer = new Peer(name, await context.newPage())
    await peer.open(url)
    const worker = typeof useWorker === "object" ? useWorker[name] : useWorker
    if (worker !== undefined) await peer.page.evaluate((w) => (useWorker = w), worker)
    return peer
  }
  // A sends the call invitation and B accepts it, so B sends the WebRTC offer, as "start" command in the apps
  const a = await newPeer("A")
  const b = await newPeer("B")
  const network = new Network(paths)
  if (link) network.setLink(link)
  const signaling = new Signaling(network)
  const close = async () => {
    signaling.closed = true
    await browser.close()
    network.close()
    server.close()
  }
  return {a, b, network, signaling, close}
}

// The test relays signaling between the peers directly, as the apps and the chat core would do.
// timing has the times in ms from the call start (as B accepts the invitation) to B's offer, A's answer, both
// peers connected and, once mediaDecoded resolves, both peers decoding the other's media.
// encrypt sets a shared key, as the chat core does, so that media frames are encrypted.
// hardwareH264 sets whether each peer encodes H.264 in hardware ({A: true}); peerCapabilities changes the capabilities
// that the other peer receives, e.g. to remove the video codecs as an older version would; wrongKey gives A another key;
// noCodecCapabilities makes getCapabilities return null for video, as in some Android WebViews ({A: true}).
async function startCall({
  media = "audio",
  canReconnect = true,
  encrypt = false,
  hardwareH264 = {},
  peerCapabilities = (c) => c,
  wrongKey = false,
  noCodecCapabilities = {},
  ...opts
} = {}) {
  const peers = await openPeers(opts)
  const {a, b, network, signaling, close} = peers
  for (const p of [a, b]) {
    await p.page.evaluate((hw) => (encodesH264InHardware = async () => hw), !!hardwareH264[p.name])
    if (noCodecCapabilities[p.name]) {
      await p.page.evaluate(() => {
        for (const c of [RTCRtpSender, RTCRtpReceiver]) {
          const get = c.getCapabilities.bind(c)
          c.getCapabilities = (kind) => (kind === "video" ? null : get(kind))
        }
      })
    }
  }
  const relayIce = (from, to) => async (resp) => {
    if (resp.type !== "ice") return
    const {session, iceCandidates} = await network.routeSignal(from.name, resp.session, resp.iceCandidates)
    signaling.send(() => to.command({type: "ice", iceCandidates, session}))
  }
  a.onResponse = relayIce(a, b)
  b.onResponse = relayIce(b, a)

  const newKey = () => crypto.randomBytes(32).toString("base64").replace(/\+/g, "-").replace(/\//g, "_")
  const aesKey = encrypt ? newKey() : undefined
  const start = Date.now()
  const since = (t) => t && t - start
  const timing = (peers.timing = {})
  const firstMedia = Promise.all([a.firstMedia(media, 30000), b.firstMedia(media, 30000)])
  peers.mediaDecoded = firstMedia.then((ts) => (timing.media = ts.every((t) => t) ? since(Math.max(...ts)) : undefined))
  try {
    const capabilities = await a.command({type: "capabilities", media, iceServers: []})
    if (capabilities.resp.type !== "capabilities") throw new Error(`A capabilities: ${JSON.stringify(capabilities.resp)}`)
    const offer = await b.command({
      type: "start",
      media,
      aesKey,
      iceServers: [],
      canReconnect,
      capabilities: peerCapabilities(capabilities.resp.capabilities),
    })
    if (offer.resp.type !== "offer") throw new Error(`B start: ${JSON.stringify(offer.resp)}`)
    timing.offer = since(Date.now())
    const offerSignal = await network.routeSignal("B", offer.resp.offer, offer.resp.iceCandidates)
    const answer = await a.command({
      type: "offer",
      offer: offerSignal.session,
      iceCandidates: offerSignal.iceCandidates,
      media,
      aesKey: wrongKey ? newKey() : aesKey,
      iceServers: [],
      canReconnect,
      capabilities: peerCapabilities(offer.resp.capabilities),
    })
    if (answer.resp.type !== "answer") throw new Error(`A offer: ${JSON.stringify(answer.resp)}`)
    timing.answer = since(Date.now())
    const answerSignal = await network.routeSignal("A", answer.resp.answer, answer.resp.iceCandidates)
    const ok = await b.command({type: "answer", answer: answerSignal.session, iceCandidates: answerSignal.iceCandidates})
    if (ok.resp.type !== "ok") throw new Error(`B answer: ${JSON.stringify(ok.resp)}`)
    await Promise.all([a.waitForState("connected", 20000), b.waitForState("connected", 20000)])
    timing.connected = since(Date.now())
  } catch (e) {
    await close()
    throw e
  }
  return peers
}

module.exports = {openPeers, startCall, sleep, log}
