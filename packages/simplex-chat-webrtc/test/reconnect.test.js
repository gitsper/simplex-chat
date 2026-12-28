const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")

// Chrome reports "disconnected" about 6 seconds after packets stop
const DISCONNECT_DETECTION = 10000
const RECONNECT = 20000

async function assertMediaFlows(a, b) {
  const before = [await a.receivedBytes(), await b.receivedBytes()]
  await sleep(2000)
  const after = [await a.receivedBytes(), await b.receivedBytes()]
  assert.ok(after[0] > before[0], `A received no media: ${before[0]} -> ${after[0]}`)
  assert.ok(after[1] > before[1], `B received no media: ${before[1]} -> ${after[1]}`)
}

async function assertReconnects(a, b, outage) {
  const from = [a.messages.length, b.messages.length]
  await Promise.all([
    a.waitForState("reconnecting", DISCONNECT_DETECTION, from[0]),
    b.waitForState("reconnecting", DISCONNECT_DETECTION, from[1]),
  ])
  await outage()
  await Promise.all([a.waitForState("connected", RECONNECT, from[0]), b.waitForState("connected", RECONNECT, from[1])])
  await assertMediaFlows(a, b)
  assert.ok(!a.ended() && !b.ended(), "call ended")
  assert.ok(!a.connectionStates().includes("disconnected"), `A states: ${a.connectionStates()}`)
  assert.ok(!b.connectionStates().includes("disconnected"), `B states: ${b.connectionStates()}`)
}

async function withCall(opts, run) {
  const call = await startCall(opts)
  try {
    await run(call)
  } finally {
    await call.close()
  }
}

test("call reconnection", {concurrency: true}, async (t) => {
  await t.test("recovers after a brief outage", () =>
    withCall({}, async ({a, b, network}) => {
      await assertMediaFlows(a, b)
      network.down = true
      await assertReconnects(a, b, async () => {
        network.down = false
      })
    })
  )

  await t.test("recovers after an outage longer than ICE consent timeout", () =>
    withCall({}, async ({a, b, network}) => {
      network.down = true
      await assertReconnects(a, b, async () => {
        await sleep(15000)
        network.down = false
      })
      assert.ok(b.sessionsSent() > 0, "offerer did not restart ICE")
      assert.ok(a.sessionsSent() > 0, "answerer did not answer ICE restart")
    })
  )

  await t.test("recovers when the network path changes", () =>
    withCall({}, async ({a, b, network}) => {
      network.down = true
      network.changePath()
      await assertReconnects(a, b, async () => {
        network.down = false
      })
      const relay = network.relays[network.relays.length - 1]
      assert.ok(!relay.dead && relay.forwarded > 0, "media does not use the new path")
    })
  )

  await t.test("restarts ICE before the connection is reported disconnected when packets stop", () =>
    withCall({}, async ({a, b, network}) => {
      await assertMediaFlows(a, b)
      const from = b.messages.length
      const states = [a.connectionStates().length, b.connectionStates().length]
      network.changePath()
      await b.waitFor((m) => b.messages.indexOf(m) >= from && m.resp.type === "ice" && m.resp.session, 4000, "ICE restart")
      await assertMediaFlows(a, b)
      assert.deepEqual(a.connectionStates().slice(states[0]), [])
      assert.deepEqual(b.connectionStates().slice(states[1]), [])
    })
  )

  // B sends the restart offers, A answers them
  for (const lost of ["offer", "answer"])
    await t.test(`recovers when the ICE restart ${lost} is lost`, () =>
      withCall({}, async ({a, b, network}) => {
        await assertMediaFlows(a, b)
        const from = lost === "offer" ? b : a
        const relay = from.onResponse
        let sessions = 0
        from.onResponse = (resp) => (resp.type === "ice" && resp.session && sessions++ == 0 ? Promise.resolve() : relay(resp))
        network.changePath()
        await from.waitFor((m) => m.resp.type === "ice" && m.resp.session && sessions > 1, 10000, `${lost} sent again`)
        await sleep(3000)
        await assertMediaFlows(a, b)
        assert.ok(!a.ended() && !b.ended(), "call ended")
      })
    )

  await t.test("restarts ICE at once when the network changes", () =>
    withCall({}, async ({a, b, network}) => {
      await assertMediaFlows(a, b)
      const from = b.messages.length
      network.changePath()
      // A did not send the WebRTC offer, so it does not restart ICE
      assert.equal((await a.command({type: "network"})).resp.type, "ok")
      assert.equal((await b.command({type: "network"})).resp.type, "ok")
      await b.waitFor((m) => b.messages.indexOf(m) >= from && m.resp.type === "ice" && m.resp.session, 1000, "ICE restart")
      await assertMediaFlows(a, b)
      assert.equal(a.sessionsSent(), b.sessionsSent(), "A sent ICE restart offers")
    })
  )

  await t.test("ends the call when reconnection times out", () =>
    withCall({}, async ({a, b, network}) => {
      await Promise.all([a.setTimeouts({reconnectTimeout: 5000}), b.setTimeouts({reconnectTimeout: 5000})])
      network.down = true
      await Promise.all([a.waitForState("reconnecting", DISCONNECT_DETECTION), b.waitForState("reconnecting", DISCONNECT_DETECTION)])
      await Promise.all([a.waitForEnded(10000), b.waitForEnded(10000)])
      assert.deepEqual(a.connectionStates().slice(-2), ["reconnecting", "disconnected"])
      assert.deepEqual(b.connectionStates().slice(-2), ["reconnecting", "disconnected"])
    })
  )

  await t.test("ends the call without reconnecting when the peer does not support ICE restart", () =>
    withCall({canReconnect: false}, async ({a, b, network}) => {
      network.down = true
      await Promise.all([a.waitForEnded(DISCONNECT_DETECTION), b.waitForEnded(DISCONNECT_DETECTION)])
      assert.ok(!a.connectionStates().includes("reconnecting"), `A states: ${a.connectionStates()}`)
      assert.ok(!b.connectionStates().includes("reconnecting"), `B states: ${b.connectionStates()}`)
      assert.equal(a.connectionStates().at(-1), "disconnected")
      assert.equal(b.connectionStates().at(-1), "disconnected")
      assert.equal(a.sessionsSent() + b.sessionsSent(), 0, "ICE was restarted")
    })
  )
})
