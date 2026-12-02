const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")

// frames of the peer's screen video decoded so far
function screenFramesDecoded(peer) {
  return peer.page.evaluate(async () => {
    const track = activeCall.remoteScreenStream.getVideoTracks()[0]
    const mid = activeCall.connection.getTransceivers().find((t) => t.receiver.track === track)?.mid
    let frames = 0
    ;(await activeCall.connection.getStats()).forEach((s) => {
      if (s.type === "inbound-rtp" && s.kind === "video" && s.mid === mid) frames = s.framesDecoded ?? 0
    })
    return frames
  })
}

test("screen share is received and sent with high priority", async () => {
  const call = await startCall({media: "video"})
  try {
    const {a, b} = call
    await b.page.evaluate(() => toggleScreenShare())
    const priority = () =>
      b.page.evaluate(() => {
        const track = activeCall.localScreenStream.getVideoTracks()[0]
        const t = activeCall.connection.getTransceivers().find((t) => t.sender.track === track)
        return t?.sender.getParameters().encodings[0]?.priority
      })
    const until = Date.now() + 10000
    while ((await priority()) != "high" && Date.now() < until) await sleep(200)
    assert.equal(await priority(), "high")
    while ((await screenFramesDecoded(a)) == 0 && Date.now() < until) await sleep(200)
    assert.ok((await screenFramesDecoded(a)) > 0, "A decoded no screen video")
  } finally {
    await call.close()
  }
})
