const {test} = require("node:test")
const assert = require("node:assert/strict")
const LZString = require("lz-string")
const {startCall} = require("./harness")

// With STUN and TURN servers, the default ones included, Chromium gathers host candidates at once, server reflexive
// candidates in about 200 ms, relay candidates of TURN over TLS in 700-1000 ms, and the gathering does not complete
// for seconds. The tests have no such servers, so each page presents its host candidates as candidates of type,
// gathered after delay ms, and the gathering never completes.
function emulateGathering({type, delay}) {
  const proto = RTCPeerConnection.prototype
  const {set} = Object.getOwnPropertyDescriptor(proto, "onicecandidate")
  Object.defineProperty(proto, "onicecandidate", {
    set(handler) {
      set.call(this, ({candidate: c}) => {
        if (!c?.candidate) return
        const init = {...c.toJSON(), candidate: c.candidate.replace(" typ host", ` typ ${type} raddr 0.0.0.0 rport 0`)}
        setTimeout(() => handler({candidate: new RTCIceCandidate(init)}), delay)
      })
    },
  })
  Object.defineProperty(proto, "onicegatheringstatechange", {set() {}})
}

const candidateCount = (s) => JSON.parse(LZString.decompressFromBase64(s)).length

const isExtra = (m) => m.resp.type === "ice" && !m.command

// Times in ms: B's offer and A's answer from the command that makes them, the candidates sent later by each peer
// from its offer or answer
function signalingTimes({a, b}) {
  const response = (peer, command) => peer.messages.find((m) => m.command?.type === command)
  const extras = (peer, after) => peer.messages.filter(isExtra).map((m) => m.time - after)
  const [capabilities, offer, answer] = [response(a, "capabilities"), response(b, "start"), response(a, "offer")]
  return {
    offer: offer.time - capabilities.time,
    answer: answer.time - offer.time,
    offerCandidates: candidateCount(offer.resp.iceCandidates),
    answerCandidates: candidateCount(answer.resp.iceCandidates),
    extrasB: extras(b, offer.time),
    extrasA: extras(a, answer.time),
  }
}

async function withCall(t, gathering, run, {waitExtras = false} = {}) {
  const call = await startCall({pageInit: [emulateGathering, gathering]})
  try {
    if (waitExtras) await Promise.all([call.a.waitFor(isExtra, 3000, "candidates"), call.b.waitFor(isExtra, 3000, "candidates")])
    const times = signalingTimes(call)
    t.diagnostic(JSON.stringify({...times, connected: call.timing.connected}))
    await run(times)
  } finally {
    await call.close()
  }
}

test("ICE candidates trickle", {concurrency: true}, async (t) => {
  await t.test("offer and answer are sent soon after a server reflexive candidate is gathered", (t) =>
    withCall(t, {type: "srflx", delay: 200}, async (times) => {
      assert.ok(times.offerCandidates > 0 && times.answerCandidates > 0, "no candidates in the offer or answer")
      assert.ok(times.offer < 600, `offer after ${times.offer} ms`)
      assert.ok(times.answer < 600, `answer after ${times.answer} ms`)
    })
  )

  await t.test("relay candidates gathered after the offer and answer are sent soon", (t) =>
    withCall(
      t,
      {type: "relay", delay: 900},
      async (times) => {
        for (const extras of [times.extrasB, times.extrasA]) {
          assert.ok(extras[0] < 1000, `candidates ${extras[0]} ms after the offer or answer`)
        }
      },
      {waitExtras: true}
    )
  )
})
