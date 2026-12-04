const {test} = require("node:test")
const assert = require("node:assert/strict")
const {openPeers} = require("./harness")

// The desktop page with getUserMedia failing with the error name of each device in `failing`
async function desktopPeer(failing) {
  const peers = await openPeers()
  const {a} = peers
  await a.page.evaluate((failing) => {
    isDesktop = true
    window.alerts = []
    window.alert = (msg) => window.alerts.push(msg)
    const getUserMedia = navigator.mediaDevices.getUserMedia.bind(navigator.mediaDevices)
    navigator.mediaDevices.getUserMedia = async (constraints) => {
      if (constraints.audio && failing.mic) throw new DOMException("mic error", failing.mic)
      if (constraints.video && failing.camera) throw new DOMException("camera error", failing.camera)
      return getUserMedia(constraints)
    }
  }, failing)
  return peers
}

async function capabilities(failing, media = "video") {
  const peers = await desktopPeer(failing)
  try {
    const {resp} = await peers.a.command({type: "capabilities", media})
    const sources = await peers.a.page.evaluate(() => inactiveCallMediaSources)
    return {resp, sources}
  } finally {
    await peers.close()
  }
}

test("desktop call media errors", {concurrency: true}, async (t) => {
  await t.test("video call goes on without the camera when the camera is not found", async () => {
    const {resp, sources} = await capabilities({camera: "NotFoundError"})
    assert.equal(resp.type, "capabilities")
    assert.equal(sources.mic, true)
    assert.equal(sources.camera, false)
  })

  await t.test("video call goes on without the camera when the camera is in use", async () => {
    const {resp, sources} = await capabilities({camera: "NotReadableError"})
    assert.equal(resp.type, "capabilities")
    assert.equal(sources.mic, true)
    assert.equal(sources.camera, false)
  })

  await t.test("video call with both devices has the camera", async () => {
    const {resp, sources} = await capabilities({})
    assert.equal(resp.type, "capabilities")
    assert.equal(sources.camera, true)
  })

  await t.test("denied permission fails the call as before", async () => {
    const {resp} = await capabilities({camera: "NotAllowedError"})
    assert.equal(resp.type, "error")
    assert.match(resp.message, /NotAllowedError/)
  })

  await t.test("missing mic fails the call with its error name", async () => {
    const {resp} = await capabilities({mic: "NotFoundError"}, "audio")
    assert.equal(resp.type, "error")
    assert.match(resp.message, /NotFoundError/)
  })

  await t.test("alert names the camera that is not found", async () => {
    const peers = await desktopPeer({camera: "NotFoundError"})
    try {
      await peers.a.page.evaluate(() => desktopShowPermissionsAlert(CallMediaType.Video, new DOMException("x", "NotFoundError")))
      const alerts = await peers.a.page.evaluate(() => window.alerts)
      assert.match(alerts[0], /^No camera found/)
    } finally {
      await peers.close()
    }
  })
})
