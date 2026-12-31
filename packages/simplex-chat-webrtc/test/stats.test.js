const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")

const statsMessages = (peer) => peer.messages.filter((m) => m.resp.type === "stats" && !m.command)

test("call statistics", async () => {
  const call = await startCall({media: "video", encrypt: true, link: {delay: 50, loss: 10}})
  try {
    await call.mediaDecoded
    const {a, b} = call
    const ok = await a.command({type: "stats", enable: true})
    assert.equal(ok.resp.type, "ok")
    await sleep(3500)
    const sent = statsMessages(a)
    assert.ok(sent.length >= 3 && sent.length <= 4, `${sent.length} stats messages in 3.5 s`)
    assert.equal(statsMessages(b).length, 0)

    const lines = sent[sent.length - 1].resp.lines
    const line = (prefix) => lines.find((l) => l.startsWith(prefix)) ?? assert.fail(`no "${prefix}" in ${JSON.stringify(lines)}`)
    const rtt = +lines[0].match(/^\w+\/udp ↔ \w+\/udp · RTT (\d+) ms$/)?.[1]
    assert.ok(rtt >= 100 && rtt < 300, lines[0])
    assert.match(line("audio opus ↑"), /^audio opus ↑ \d+ kbps$/)
    const audioIn = line("audio opus ↓").match(/^audio opus ↓ \d+ kbps · loss ([\d.]+)% · jitter \d+ ms$/)
    assert.ok(audioIn && +audioIn[1] > 2 && +audioIn[1] < 30, line("audio opus ↓"))
    assert.match(line("video VP8 ↑"), /^video VP8 ↑ \d+x\d+ \d+ fps · \d+ kbps( · \w+)?$/)
    assert.match(line("video VP8 ↓"), /^video VP8 ↓ \d+x\d+ \d+ fps · \d+ kbps · loss [\d.]+%( · freezes \d+)?$/)

    assert.equal((await a.command({type: "stats", enable: false})).resp.type, "ok")
    const count = statsMessages(a).length
    await sleep(1500)
    assert.equal(statsMessages(a).length, count)
  } finally {
    await call.close()
  }
})
