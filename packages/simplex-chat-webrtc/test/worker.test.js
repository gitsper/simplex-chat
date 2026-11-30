const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")
const {recordStats, summarize} = require("./quality")

async function withVideoCall(opts, run) {
  const call = await startCall({media: "video", encrypt: true, ...opts})
  try {
    await call.mediaDecoded
    assert.ok(call.timing.media > 0, "no video decoded")
    await run(call)
  } finally {
    await call.close()
  }
}

async function assertVideoReceived({a, b}) {
  const recorder = recordStats([a, b])
  await sleep(3000)
  for (const q of (await recorder.stop()).map(summarize)) assert.ok(q.fps > 5, `fps ${q.fps}`)
}

const hasWorker = (peer) => peer.page.evaluate(() => !!activeCall.worker)

// A worker whose script fails when it loads
function brokenWorker() {
  const BrowserWorker = Worker
  window.Worker = class extends BrowserWorker {
    constructor() {
      super(URL.createObjectURL(new Blob(["throw new Error('broken worker')"], {type: "text/javascript"})))
    }
  }
}

test("frame encryption in a worker", {concurrency: true}, async (t) => {
  await t.test("Android encrypts frames in a worker when the WebView has RTCRtpScriptTransform", () =>
    withVideoCall({}, async (call) => {
      const scriptTransform = await call.a.page.evaluate(() => "RTCRtpScriptTransform" in window)
      for (const peer of [call.a, call.b]) assert.equal(await hasWorker(peer), scriptTransform, `${peer.name} worker`)
      await assertVideoReceived(call)
    })
  )

  await t.test("peers with and without the worker decode each other's video", () =>
    withVideoCall({useWorker: {A: true, B: false}}, async (call) => {
      assert.ok(await hasWorker(call.a), "A worker")
      assert.ok(!(await hasWorker(call.b)), "B worker")
      await assertVideoReceived(call)
    })
  )

  // B encrypts in the page, so A's video is decoded only when A also encrypts and decrypts frames
  await t.test("frames are encrypted in the page when the worker does not start", () =>
    withVideoCall({useWorker: {A: true, B: false}, pageInit: [brokenWorker]}, async (call) => {
      assert.ok(!(await hasWorker(call.a)), "A worker")
      await assertVideoReceived(call)
    })
  )
})
