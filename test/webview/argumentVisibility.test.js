// Tests for naming the arguments Agda displays in the panel header.
//
// Loads the real webview bundle (dist/bundled-view.js + dist/style.css) via
// harness.js, with the real HTML and CSP, feeds it the real
// `SetArgumentVisibility` and `Display` event JSON
// (test/webview/ArgumentVisibility.res), and reads the words in the header.

const assert = require("node:assert")
const {chromium} = require("playwright")
const harness = require("./harness.js")
const {requireCompiled} = require("./vscode-stub.js")

const run = async () => {
  const {initializedJson, both, implicitOnly, none} = requireCompiled(
    "lib/js/test/webview/ArgumentVisibility.bs.js",
  )
  const {url, close: closeHarness} = await harness.start()
  const browser = await chromium.launch()

  try {
    const page = await browser.newPage()
    // `acquireVsCodeApi` only exists inside a real VS Code webview host. The
    // panel reports `Initialized` once it listens, which resolves `initialized`.
    await page.addInitScript(initializedJson => {
      window.initialized = new Promise(resolve => {
        window.acquireVsCodeApi = () => ({
          postMessage: message => {
            if (JSON.stringify(message) === initializedJson) resolve()
          },
          setState: () => {},
          getState: () => undefined,
        })
      })
    }, initializedJson)

    const pageErrors = []
    page.on("pageerror", err => pageErrors.push(err))

    await page.goto(url)
    await page.evaluate(() => window.initialized)

    // the words in the header and their hover texts, after the panel got the case's messages
    const shownArguments = async ({header, visibilityJson, displayJson}) => {
      await page.evaluate(message => window.postMessage(message, "*"), visibilityJson)
      await page.evaluate(message => window.postMessage(message, "*"), displayJson)
      await page.waitForSelector(`.agda-mode-header:has-text("${header}")`)
      return page
        .locator(".agda-mode-header-shown-argument")
        .evaluateAll(elements => elements.map(el => [el.textContent, el.title]))
    }

    const implicit = [
      "Implicit",
      "Implicit arguments are shown. Reloading the file restores its default.",
    ]
    const irrelevant = [
      "Irrelevant",
      "Irrelevant arguments are shown. Reloading the file restores its default.",
    ]
    assert.deepStrictEqual(await shownArguments(both), [implicit, irrelevant])
    assert.deepStrictEqual(await shownArguments(implicitOnly), [implicit])
    assert.deepStrictEqual(await shownArguments(none), [])

    assert.deepStrictEqual(pageErrors, [], "webview threw while rendering")
  } finally {
    await browser.close()
    await closeHarness()
  }
}

run()
  .then(() => {
    console.log("ok - argumentVisibility.test.js")
  })
  .catch(err => {
    console.error("not ok - argumentVisibility.test.js")
    console.error(err)
    process.exitCode = 1
  })
