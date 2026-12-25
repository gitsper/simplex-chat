const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")

async function withCall(opts, run) {
  const call = await startCall(opts)
  try {
    await run(call)
  } finally {
    await call.close()
  }
}

async function waitForConnectedPair(peer, after, timeout) {
  const msg = await peer.waitFor((m) => m.resp.type === "connected" && peer.messages.indexOf(m) >= after, timeout, "connection info")
  return msg.resp.connectionInfo.iceCandidatePair.id
}

// the relay forwarding media now
async function relayInUse(network) {
  const before = network.relays.map((r) => r.forwarded)
  await sleep(1000)
  const forwarded = network.relays.map((r, i) => r.forwarded - before[i])
  return network.relays[forwarded.indexOf(Math.max(...forwarded))]
}

function statesAfter(peer, after) {
  return peer.messages
    .slice(after)
    .filter((m) => m.resp.type === "connection")
    .map((m) => m.resp.state.connectionState)
}

// Two relays are advertised for each candidate, so each peer has two working candidate pairs
test("connection info", {concurrency: true}, async (t) => {
  await t.test("is of the candidate pair in use", () =>
    withCall({paths: 2}, async ({a, b}) => {
      for (const peer of [a, b]) {
        assert.equal(await waitForConnectedPair(peer, 0, 5000), await peer.selectedPair(), `${peer.name}`)
      }
      await sleep(3000)
      assert.equal(a.connectedPairs().length, 1, "A sent connection info again")
      assert.equal(b.connectedPairs().length, 1, "B sent connection info again")
    })
  )

  await t.test("follows the candidate pair in use when it changes while connected", () =>
    withCall({paths: 2}, async ({a, b, network}) => {
      const pairs = [await waitForConnectedPair(a, 0, 5000), await waitForConnectedPair(b, 0, 5000)]
      const from = [a.messages.length, b.messages.length]
      ;(await relayInUse(network)).dead = true
      const [pairA, pairB] = await Promise.all([waitForConnectedPair(a, from[0], 15000), waitForConnectedPair(b, from[1], 15000)])
      assert.notEqual(pairA, pairs[0], "A pair did not change")
      assert.notEqual(pairB, pairs[1], "B pair did not change")
      await sleep(1000)
      assert.equal(a.connectedPairs().at(-1), await a.selectedPair(), "A")
      assert.equal(b.connectedPairs().at(-1), await b.selectedPair(), "B")
      assert.deepEqual(statesAfter(a, from[0]), [], "A states")
      assert.deepEqual(statesAfter(b, from[1]), [], "B states")
    })
  )
})
