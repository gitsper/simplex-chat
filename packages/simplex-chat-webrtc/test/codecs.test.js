const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, openPeers, sleep} = require("./harness")

// codecA and codecB are the codecs of video received by A and B
async function assertVideo(a, b, codecA, codecB = codecA) {
  const before = [await a.inboundVideo(), await b.inboundVideo()]
  await sleep(3000)
  const after = [await a.inboundVideo(), await b.inboundVideo()]
  for (const [i, name] of ["A", "B"].entries()) {
    assert.equal(after[i].codec, [codecA, codecB][i], `${name} receives ${after[i].codec}`)
    assert.ok(
      after[i].framesDecoded > before[i].framesDecoded + 30,
      `${name} decoded ${before[i].framesDecoded} -> ${after[i].framesDecoded}`
    )
  }
}

async function withVideoCall(opts, run) {
  const call = await startCall({media: "video", encrypt: true, ...opts})
  try {
    await run(call)
  } finally {
    await call.close()
  }
}

test("video codecs", {concurrency: true}, async (t) => {
  // The browser of the tests encodes H.264 in software: the app that expected to encode it in hardware sends VP8,
  // and the other app sends H.264.
  await t.test("H.264 when both apps support it and one encodes it in hardware", () =>
    withVideoCall({hardwareH264: {A: true}}, async ({a, b}) => {
      await sleep(2000)
      await assertVideo(a, b, "video/H264", "video/VP8")
    })
  )

  await t.test("H.264 with encryption in a worker, as on desktop", () =>
    withVideoCall({hardwareH264: {B: true}, useWorker: true}, async ({a, b}) => {
      await sleep(2000)
      await assertVideo(a, b, "video/VP8", "video/H264")
    })
  )

  await t.test("video switches to VP8 when hardware H.264 encoder is not available", () =>
    withVideoCall({hardwareH264: {A: true}}, async ({a, b}) => {
      const sent = (await a.inboundVideo()).sentCodec
      assert.equal(sent, "video/H264", `A sends ${sent} at first`)
      await sleep(2000)
      await assertVideo(a, b, "video/H264", "video/VP8")
      assert.ok(
        a.consoleLog.some((l) => l.includes("video is sent in VP8")),
        "A logged the switch"
      )
    })
  )

  await t.test("H.264 when the browser does not report codec capabilities, as some Android WebViews", () =>
    withVideoCall({hardwareH264: {A: true}, noCodecCapabilities: {A: true, B: true}}, async ({a, b}) => {
      await sleep(2000)
      await assertVideo(a, b, "video/H264", "video/VP8")
    })
  )

  await t.test("H.264 frames are not decoded with another key", () =>
    withVideoCall({hardwareH264: {A: true}, wrongKey: true}, async ({a, b}) => {
      await sleep(3000)
      const {sentCodec} = await b.inboundVideo()
      assert.equal(sentCodec, "video/H264", `B sends ${sentCodec}`)
      for (const p of [a, b]) {
        const {framesDecoded} = await p.inboundVideo()
        assert.equal(framesDecoded, 0, `${p.name} decoded ${framesDecoded} frames`)
      }
    })
  )

  await t.test("VP8 when neither app encodes H.264 in hardware", () => withVideoCall({}, ({a, b}) => assertVideo(a, b, "video/VP8")))

  await t.test("VP8 when the peer's app does not list video codecs", () =>
    withVideoCall({hardwareH264: {A: true, B: true}, peerCapabilities: ({encryption}) => ({encryption})}, ({a, b}) =>
      assertVideo(a, b, "video/VP8")
    )
  )
})

// H.264 frames in Annex B format: NAL units with headers SPS (0x67), PPS (0x68), IDR slice (0x65), slice (0x41)
const startCode = [0, 0, 0, 1]
const nalu = (header, length, fill) => [...startCode, header, ...Array.from({length}, (_, i) => fill(i))]
const frames = {
  "key frame": [...nalu(0x67, 12, (i) => i + 1), ...nalu(0x68, 4, (i) => i + 1), ...nalu(0x65, 3000, (i) => (i * 7) % 256)],
  "delta frame with escaped zeros": [...nalu(0x41, 2000, (i) => [0, 0, 3, 0x80][i % 4])],
  "two slices and a short slice": [...nalu(0x41, 500, (i) => i % 256), ...nalu(0x41, 600, () => 0x55), ...nalu(0x41, 5, () => 9)],
  "3-byte start codes": [0, 0, 1, 0x41, ...Array.from({length: 100}, (_, i) => i + 1), 0, 0, 1, 0x41, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3],
}

test("H.264 frame encryption", async () => {
  const {a, close} = await openPeers()
  try {
    const results = await a.page.evaluate(async (frames) => {
      const keyData = crypto.getRandomValues(new Uint8Array(32))
      const key = await crypto.subtle.importKey("raw", keyData, {name: "AES-GCM", length: 256}, false, ["encrypt", "decrypt"])
      const transform = async (op, data) => {
        let out
        await callCrypto.transformFrame[op](key)({type: "key", data: new Uint8Array(data).buffer}, {enqueue: (f) => (out = f)})
        return out && Array.from(new Uint8Array(out.data))
      }
      const startCodes = (d) => d.reduce((n, _, i) => n + (d[i] == 0 && d[i + 1] == 0 && d[i + 2] == 1 ? 1 : 0), 0)
      const results = {}
      for (const [name, frame] of Object.entries(frames)) {
        const encrypted = []
        for (let i = 0; i < 200; i++) encrypted.push(await transform("encrypt", frame))
        const decrypted = await Promise.all(encrypted.map((e) => transform("decrypt", e)))
        results[name] = {
          lengths: [...new Set(encrypted.map((e) => e.length - frame.length))],
          startCodes: [...new Set(encrypted.map(startCodes))],
          expectedStartCodes: startCodes(frame),
          decrypted: decrypted.every((d) => d.length == frame.length && d.every((b, i) => b == frame[i])),
          clear: encrypted.every((e) => e.slice(0, 12).every((b, i) => b == frame[i])),
          changed: encrypted.every((e) => e.some((b, i) => i < frame.length && b != frame[i]) || frame.length < 30),
        }
      }
      // a frame changed in transit (e.g. a wrong key or a damaged packet) is dropped
      const encrypted = await transform("encrypt", frames["key frame"])
      encrypted[encrypted.length - 40] ^= 1
      results.damagedDropped = (await transform("decrypt", encrypted)) === undefined
      return results
    }, frames)
    for (const [name, r] of Object.entries(results)) {
      if (name == "damagedDropped") continue
      assert.deepEqual(r.lengths, [28], `${name}: tag and IV appended`)
      assert.deepEqual(r.startCodes, [r.expectedStartCodes], `${name}: no start codes in encrypted bytes`)
      assert.ok(r.decrypted, `${name}: decrypted`)
      assert.ok(r.clear, `${name}: start code, NAL header and slice header bytes in clear`)
      assert.ok(r.changed, `${name}: slices encrypted`)
    }
    assert.ok(results.damagedDropped, "damaged frame dropped")
  } finally {
    await close()
  }
})
