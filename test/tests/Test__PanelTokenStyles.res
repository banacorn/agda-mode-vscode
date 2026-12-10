open Mocha
open Test__Util

type languageScope = {languageId: string}

@module("vscode") @scope("workspace")
external configurationForLanguage: (string, languageScope) => VSCode.WorkspaceConfiguration.t =
  "getConfiguration"

let workbench = () => VSCode.Workspace.getConfiguration(Some("workbench"), None)

// the CSS line of `.agda-aspect-function` in the panel's cached token styles
let functionLine = (ctx: AgdaMode.t) =>
  ctx.state.panelCache.tokenStyles->Option.map(css =>
    css
    ->String.split("\n")
    ->Array.find(line => String.startsWith(line, ".agda-aspect-function "))
  )

// polls until `f()` equals `expected`, for at most `timeout` ms
let waitFor = async (f, expected, ~timeout=2500) => {
  let elapsed = ref(0)
  while f() != expected && elapsed.contents < timeout {
    await wait(50)
    elapsed := elapsed.contents + 50
  }
}

describe("panel token styles follow the theme", () => {
  let originalTheme = ref(None)
  let ctx = ref(None)
  let getCtx = () => ctx.contents->Option.getExn

  Async.before(async () => {
    originalTheme := workbench()->VSCode.WorkspaceConfiguration.get("colorTheme")
    await workbench()->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "colorTheme",
      "Dark Modern",
      None,
    )
    ctx := Some(await AgdaMode.makeAndLoad("InferType.agda"))
  })

  Async.after(async () => {
    await workbench()->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "colorTheme",
      originalTheme.contents,
      None,
    )
    await workbench()->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "preferredHighContrastColorTheme",
      None,
      None,
    )
    await configurationForLanguage(
      "editor",
      {languageId: "agda"},
    )->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "semanticHighlighting.enabled",
      None,
      Some(true),
    )
    switch ctx.contents {
    | Some(ctx) => await ctx->AgdaMode.quit
    | None => ()
    }
  })

  Async.it("should color functions as Dark Modern does", async () => {
    let expected = Some(Some(".agda-aspect-function { color: #DCDCAA; }"))
    await waitFor(() => functionLine(getCtx()), expected)
    Assert.deepStrictEqual(functionLine(getCtx()), expected)
  })

  Async.it("should color functions as Light+ does after switching to it", async () => {
    await workbench()->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "colorTheme",
      "Light+",
      None,
    )
    let expected = Some(Some(".agda-aspect-function { color: #795E26; }"))
    await waitFor(() => functionLine(getCtx()), expected)
    Assert.deepStrictEqual(functionLine(getCtx()), expected)
  })

  Async.it("should color functions as a chosen high-contrast theme does", async () => {
    await workbench()->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "preferredHighContrastColorTheme",
      "Light+",
      None,
    )
    await workbench()->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "colorTheme",
      "Default High Contrast",
      None,
    )
    let expected = Some(Some(".agda-aspect-function { color: #DCDCAA; }"))
    await waitFor(() => functionLine(getCtx()), expected)
    Assert.deepStrictEqual(functionLine(getCtx()), expected)
  })

  Async.it("should send no styles when semantic highlighting is off for Agda", async () => {
    await configurationForLanguage(
      "editor",
      {languageId: "agda"},
    )->VSCode.WorkspaceConfiguration.updateGlobalSettings(
      "semanticHighlighting.enabled",
      false,
      Some(true),
    )
    let tokenStyles = () => getCtx().state.panelCache.tokenStyles
    await waitFor(tokenStyles, Some(""))
    Assert.deepStrictEqual(tokenStyles(), Some(""))
  })
})

// These themes color parameters almost like plain text, so `agda.bound`, the
// first fallback scope of variables, keeps their usual variable color.
describe("theme exceptions", () => {
  it("should define agda.bound in six themes by default", () => {
    let actual: option<JSON.t> =
      VSCode.Workspace.getConfiguration(Some("editor"), None)->VSCode.WorkspaceConfiguration.get(
        "tokenColorCustomizations",
      )
    // a plain copy, as VS Code returns a proxy
    let actual = actual->Option.map(json => json->JSON.stringify->JSON.parseExn)
    let entry = ((theme, color)) =>
      `"[${theme}]": {"textMateRules": [{"scope": "agda.bound", "settings": {"foreground": "${color}"}}]}`
    let expected =
      [
        ("Atom One Dark", "#E06C75"),
        ("Atom One Light", "#E45649"),
        ("Night Owl", "#C5E478"),
        ("Night Owl (No Italics)", "#C5E478"),
        ("Night Owl Light", "#4876D6"),
        ("Night Owl Light (No Italics)", "#4876D6"),
      ]
      ->Array.map(entry)
      ->Array.join(", ")
    Assert.deepStrictEqual(actual, Some(JSON.parseExn(`{${expected}}`)))
  })
})
