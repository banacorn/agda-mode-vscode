// Tests for coloring the panel's Agda names with the token styles the
// extension host resolves from the user's color theme.
//
// Loads the real webview bundle (dist/bundled-view.js + dist/style.css) via
// harness.js, with the real HTML and CSP, feeds it the real `SetTokenStyles`
// and `Display` event JSON (test/webview/TokenStyle.res), and checks the
// computed color of the text tagged with the aspect class.

const assert = require("node:assert")
const {chromium} = require("playwright")
const harness = require("./harness.js")
const {requireCompiled} = require("./vscode-stub.js")

const run = async () => {
  const {tokenStylesJson, displayJson} = requireCompiled("lib/js/test/webview/TokenStyle.bs.js")
  const {url, close: closeHarness} = await harness.start()
  const browser = await chromium.launch()

  try {
    const page = await browser.newPage()
    // `acquireVsCodeApi` only exists inside a real VS Code webview host.
    await page.addInitScript(() => {
      window.acquireVsCodeApi = () => ({
        postMessage: () => {},
        setState: () => {},
        getState: () => undefined,
      })
    })

    const pageErrors = []
    page.on("pageerror", err => pageErrors.push(err))

    await page.goto(url)
    await page.evaluate(message => window.postMessage(message, "*"), tokenStylesJson)
    await page.evaluate(message => window.postMessage(message, "*"), displayJson)
    await page.waitForSelector(".item-content .agda-aspect-function")

    assert.deepStrictEqual(pageErrors, [], "webview threw while rendering")

    assert.deepStrictEqual(
      await page
        .locator(".item-content .agda-aspect-function")
        .evaluate(el => getComputedStyle(el).color),
      "rgb(220, 220, 170)",
      "text tagged agda-aspect-function should have the color from the token styles",
    )
  } finally {
    await browser.close()
    await closeHarness()
  }
}

run()
  .then(() => {
    console.log("ok - tokenStyle.test.js")
  })
  .catch(err => {
    console.error("not ok - tokenStyle.test.js")
    console.error(err)
    process.exitCode = 1
  })
