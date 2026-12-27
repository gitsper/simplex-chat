const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")
const {recordStats, summarize} = require("./quality")

// codec of the first payload type of the microphone's m-line in the SDP of the other peer
function micCodec(peer) {
  return peer.page.evaluate(() => {
    const sdp = activeCall.connection.currentRemoteDescription.sdp
    const pt = sdp.match(/^m=audio \d+ \S+ (\d+)/m)[1]
    return sdp.match(new RegExp(`^a=rtpmap:${pt} ([^/\\s]+)`, "m"))[1]
  })
}

test("voice on a lossy link", {concurrency: true}, async (t) => {
  for (const useWorker of [false, true]) {
    await t.test(`is sent with RED and decrypted, ${useWorker ? "in a worker" : "on the main thread"}`, async () => {
      const call = await startCall({encrypt: true, useWorker, link: {loss: 5, delay: 35, jitter: 10}})
      try {
        await call.mediaDecoded
        assert.equal(await micCodec(call.a), "red")
        assert.equal(await micCodec(call.b), "red")
        await sleep(2000)
        const recorder = recordStats([call.a, call.b])
        await sleep(8000)
        for (const q of (await recorder.stop()).map(summarize)) {
          assert.ok(q.audioLossPercent > 2, `audio loss ${q.audioLossPercent}%`)
          // without RED, about as many samples are concealed as packets are lost
          assert.ok(q.audioConcealedPercent < 1.5, `concealed ${q.audioConcealedPercent}% of audio`)
        }
      } finally {
        await call.close()
      }
    })
  }
})
