const {test} = require("node:test")
const assert = require("node:assert/strict")
const fs = require("fs")
const path = require("path")
const {chromium} = require("playwright-core")

const ROOT = path.join(__dirname, "..")
const FILES = {
  "/android/call.html": "src/android/call.html",
  "/android/style.css": "src/android/style.css",
  "/desktop/call.html": "src/desktop/call.html",
  "/desktop/style.css": "src/desktop/style.css",
  "/call.js": "dist/call.js",
  "/lz-string.min.js": "node_modules/lz-string/libs/lz-string.min.js",
}
const TYPES = {".html": "text/html", ".js": "text/javascript", ".css": "text/css"}

// Opens the call page of the app in a landscape window, without the app: desktop/ui.js, which connects to
// the app, is not served. The contact's video is a red portrait picture (360x640), as from a phone camera.
async function openPage(browser, app) {
  const page = await browser.newPage({viewport: {width: 1280, height: 720}})
  await page.route("http://call.test/**", (route) => {
    const file = FILES[new URL(route.request().url()).pathname]
    if (!file) return route.fulfill({status: 404})
    route.fulfill({contentType: TYPES[path.extname(file)], body: fs.readFileSync(path.join(ROOT, file))})
  })
  await page.goto(`http://call.test/${app}/call.html`)
  await page.evaluate(async () => {
    const canvas = document.createElement("canvas")
    canvas.width = 360
    canvas.height = 640
    const ctx = canvas.getContext("2d")
    const draw = () => {
      ctx.fillStyle = "red"
      ctx.fillRect(0, 0, canvas.width, canvas.height)
    }
    draw()
    setInterval(draw, 100)
    // hidden by the app once the call is connected
    const progress = document.getElementById("progress")
    if (progress) progress.style.display = "none"
    const video = document.getElementById("remote-video-stream")
    video.srcObject = canvas.captureStream(10)
    await video.play()
    while (video.videoWidth == 0) await new Promise((r) => setTimeout(r, 50))
  })
  return page
}

const objectFit = (page) => page.evaluate(() => getComputedStyle(document.getElementById("remote-video-stream")).objectFit)

// Share of the window's width that shows the video: 360/640*720/1280 = 0.32 when the whole picture is shown.
async function shownWidth(page) {
  const png = (await page.screenshot()).toString("base64")
  return page.evaluate(async (png) => {
    const img = new Image()
    img.src = "data:image/png;base64," + png
    await img.decode()
    const canvas = document.createElement("canvas")
    canvas.width = img.width
    canvas.height = img.height
    const ctx = canvas.getContext("2d")
    ctx.drawImage(img, 0, 0)
    const row = ctx.getImageData(0, Math.round(img.height * 0.75), img.width, 1).data
    let red = 0
    for (let i = 0; i < row.length; i += 4) if (row[i] > 128 && row[i + 1] < 64) red++
    return red / img.width
  }, png)
}

test("desktop shows the whole portrait video of the contact, a click fills the window", async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROME})
  try {
    const page = await openPage(browser, "desktop")
    assert.equal(await objectFit(page), "contain")
    assert.equal(await page.evaluate(() => getComputedStyle(document.getElementById("remote-screen-video-stream")).objectFit), "contain")
    const whole = await shownWidth(page)
    assert.ok(whole > 0.3 && whole < 0.34, `shown width ${whole}`)
    await page.click("#remote-video-stream")
    assert.equal(await objectFit(page), "cover")
    assert.ok((await shownWidth(page)) > 0.99)
    await page.click("#remote-video-stream")
    assert.equal(await objectFit(page), "contain")
  } finally {
    await browser.close()
  }
})

test("android fills the screen with the video of the contact, a tap shows it whole", async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROME})
  try {
    const page = await openPage(browser, "android")
    assert.equal(await objectFit(page), "cover")
    await page.click("#remote-video-stream")
    assert.equal(await objectFit(page), "contain")
    await page.click("#remote-video-stream")
    assert.equal(await objectFit(page), "cover")
  } finally {
    await browser.close()
  }
})
