const {test} = require("node:test")
const assert = require("node:assert/strict")
const {openPeers, startCall, sleep} = require("./harness")

// the apps send the key only when both peers support encryption, as in this test
const aesKey = "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8="

// A calls B: A gets "capabilities" when it sends the invitation, B gets "start" when it accepts, A gets B's "offer"
async function withPeers(run) {
  const peers = await openPeers()
  try {
    await run(peers)
  } finally {
    await peers.close()
  }
}

async function capabilities(a, command) {
  await a.command({type: "capabilities", media: "audio", iceServers: [], ...command})
  await a.page.evaluate(() => (window.prewarmed = prewarmedConnection.connection))
}

async function offer(a, b, command) {
  const offer = await b.command({type: "start", media: "audio", aesKey, iceServers: []})
  assert.equal(offer.resp.type, "offer")
  const answer = await a.command({
    type: "offer",
    offer: offer.resp.offer,
    iceCandidates: offer.resp.iceCandidates,
    media: "audio",
    aesKey,
    iceServers: [],
    ...command,
  })
  assert.equal(answer.resp.type, "answer")
}

test("caller's connection is created while the contact's phone rings", {concurrency: true}, async (t) => {
  await t.test("the answer is made with it", () =>
    withPeers(async ({a, b}) => {
      await capabilities(a)
      await offer(a, b)
      assert.ok(await a.page.evaluate(() => activeCall.connection === window.prewarmed))
    })
  )

  await t.test("a new connection is made when the configuration changed", () =>
    withPeers(async ({a, b}) => {
      await capabilities(a, {relay: true})
      await offer(a, b, {relay: false})
      assert.ok(await a.page.evaluate(() => activeCall.connection !== window.prewarmed))
      assert.equal(await a.page.evaluate(() => window.prewarmed.signalingState), "closed")
    })
  )

  await t.test("it is closed when the call ends before the answer", () =>
    withPeers(async ({a}) => {
      await capabilities(a)
      await a.command({type: "end"})
      assert.equal(await a.page.evaluate(() => window.prewarmed.signalingState), "closed")
      assert.equal(await a.page.evaluate(() => prewarmedConnection), undefined)
    })
  )

  await t.test("the call recovers with the first ICE restart", async () => {
    const {a, b, network, close} = await startCall({encrypt: true})
    try {
      const poolSize = (p) => p.page.evaluate(() => activeCall.connection.getConfiguration().iceCandidatePoolSize)
      assert.equal(await poolSize(a), 1, "A uses the prewarmed connection")
      // B sends ICE restart offers: with a candidates pool on its side, media came back 2.5-5 seconds
      // after a restart sent at once on a network change, instead of 0.5 seconds
      assert.equal(await poolSize(b), 0)
      network.changePath()
      await b.waitFor((m) => m.resp.type === "ice" && !m.command && m.resp.session, 10000, "ICE restart")
      const before = [await a.receivedBytes(), await b.receivedBytes()]
      const mediaFlows = async () => (await a.receivedBytes()) > before[0] && (await b.receivedBytes()) > before[1]
      for (let t = 0; t < 1500 && !(await mediaFlows()); t += 100) await sleep(100)
      assert.ok(await mediaFlows(), "no media in 1.5 seconds after ICE restart")
      assert.equal(b.sessionsSent(), 1)
    } finally {
      await close()
    }
  })
})
