open Mocha
open Test__Util

// `agdaMode.highlighting.enabled`: when `false`, agda-mode paints no semantic
// tokens, while go-to-definition keeps working. Toggling it takes effect
// without reloading.
//
//   AGDA_TEST_GLOB="Test__HighlightingSwitch.bs.js" npm test

type uint32Array
@val @scope("Array") external uint32ArrayToArray: uint32Array => array<int> = "from"

// the semantic tokens provider and its legend, invoked through VS Code's own commands
@module("vscode") @scope("commands")
external provideDocumentSemanticTokens: (
  @as("vscode.provideDocumentSemanticTokens") _,
  VSCode.Uri.t,
) => promise<Nullable.t<{"data": uint32Array}>> = "executeCommand"
@module("vscode") @scope("commands")
external provideDocumentSemanticTokensLegend: (
  @as("vscode.provideDocumentSemanticTokensLegend") _,
  VSCode.Uri.t,
) => promise<{"tokenTypes": array<string>}> = "executeCommand"
@module("vscode") @scope("commands")
external executeDefinitionProvider: (
  @as("vscode.executeDefinitionProvider") _,
  VSCode.Uri.t,
  VSCode.Position.t,
) => promise<array<VSCode.LocationLink.t>> = "executeCommand"

// The semantic tokens VS Code gets for the file, as (line, character, length, token type)
let readSemanticTokens = async uri => {
  let legend = await provideDocumentSemanticTokensLegend(uri)
  switch (await provideDocumentSemanticTokens(uri))->Nullable.toOption {
  | None => []
  | Some(tokens) =>
    // each token is 5 numbers: delta line, delta start character, length, type, modifiers
    let data = tokens["data"]->uint32ArrayToArray
    let line = ref(0)
    let character = ref(0)
    Array.fromInitializer(~length=Array.length(data) / 5, i => {
      let deltaLine = data->Array.getUnsafe(5 * i)
      let deltaCharacter = data->Array.getUnsafe(5 * i + 1)
      line := line.contents + deltaLine
      character := (deltaLine == 0 ? character.contents : 0) + deltaCharacter
      (
        line.contents,
        character.contents,
        data->Array.getUnsafe(5 * i + 2),
        legend["tokenTypes"]->Array.getUnsafe(data->Array.getUnsafe(5 * i + 3)),
      )
    })
  }
}

// "path line:character-line:character" of where a definition leads
let locationLinkToString: VSCode.LocationLink.t => string = %raw(`link => {
  const uri = link.targetUri || link.uri;
  const range = link.targetSelectionRange || link.targetRange || link.range;
  return uri.fsPath + " " + range.start.line + ":" + range.start.character + "-" + range.end.line + ":" + range.end.character;
}`)

// Sets `agdaMode.highlighting.enabled` (`None` removes it, back to the default),
// and waits until the extension has seen the change
let setEnabled = async value => {
  let (changed, resolve, _) = Util.Promise_.pending()
  let disposable = VSCode.Workspace.onDidChangeConfiguration(event =>
    if (
      event->VSCode.ConfigurationChangeEvent.affectsConfiguration(
        "agdaMode.highlighting.enabled",
        #Others(None),
      )
    ) {
      resolve()
    }
  )
  let current =
    VSCode.Workspace.getConfiguration(Some("agdaMode"), None)
    ->VSCode.WorkspaceConfiguration.inspect("highlighting.enabled")
    ->Option.flatMap(inspected => (inspected["globalValue"]: Nullable.t<bool>)->Nullable.toOption)
  await VSCode.Workspace.getConfiguration(
    Some("agdaMode"),
    None,
  )->VSCode.WorkspaceConfiguration.updateGlobalSettings("highlighting.enabled", value, None)
  // no event when the value does not change
  if current != value {
    await changed
  }
  disposable->VSCode.Disposable.dispose->ignore
}

describe("agdaMode.highlighting.enabled", () => {
  This.timeout(OS.onUnix ? 10000 : 30000)

  let asset = "HighlightingSwitch.agda"
  let fileContent = ref("")
  let ctx: ref<option<AgdaMode.t>> = ref(None)

  Async.beforeEach(async () => {
    fileContent := (await File.read(Path.asset(asset)))
  })

  Async.afterEach(async () => {
    switch ctx.contents {
    | None => ()
    | Some(loaded) => await AgdaMode.quit(loaded)
    }
    ctx := None
    await setEnabled(None)
    await File.write(Path.asset(asset), fileContent.contents)
  })

  let load = async () => {
    let loaded = await AgdaMode.makeAndLoad(asset)
    ctx := Some(loaded)
    loaded
  }
  let uri = () => VSCode.Uri.file(Path.asset(asset))

  // what Agda's highlighting paints, as (line, character, length, token type)
  let tokensAsLoaded = [
    (0, 0, 6, "keyword"), // module
    (0, 7, 18, "namespace"), // HighlightingSwitch
    (0, 26, 5, "keyword"), // where
    (2, 0, 4, "keyword"), // data
    (2, 5, 1, "type"), // ℕ
    (2, 9, 3, "type"), // Set
    (2, 13, 5, "keyword"), // where
    (3, 2, 4, "enumMember"), // zero
    (3, 9, 1, "type"), // ℕ
    (4, 2, 3, "enumMember"), // suc
    (4, 9, 1, "type"), // ℕ
    (4, 13, 1, "type"), // ℕ
    (6, 0, 3, "function"), // one
    (6, 6, 1, "type"), // ℕ
    (7, 0, 3, "function"), // one
    (7, 6, 3, "enumMember"), // suc
    (7, 10, 4, "enumMember"), // zero
    (9, 0, 3, "function"), // two
    (9, 6, 1, "type"), // ℕ
    (10, 0, 3, "function"), // two
    (10, 6, 3, "enumMember"), // suc
    (12, 0, 5, "function"), // three
    (12, 8, 1, "type"), // ℕ
    (13, 0, 5, "function"), // three
  ]

  // a new line before `data ℕ : Set where` moves everything from line 2 down by one
  let insertLineBeforeData = async (loaded: AgdaMode.t) => {
    let _ = await Editor.Text.insert(loaded.state.document, VSCode.Position.make(1, 0), "\n")
  }
  let tokensAfterInsertingLine =
    tokensAsLoaded->Array.map(((line, character, length, type_)) => (
      line >= 1 ? line + 1 : line,
      character,
      length,
      type_,
    ))

  // `suc` in `one = suc zero` leads to its declaration `suc  : ℕ → ℕ`
  let definitionOfSuc = async () =>
    (await executeDefinitionProvider(uri(), VSCode.Position.make(7, 6)))->Array.map(
      locationLinkToString,
    )

  Async.it("should give semantic tokens when enabled (the default)", async () => {
    let _ = await load()
    Assert.deepStrictEqual(await readSemanticTokens(uri()), tokensAsLoaded)
  })

  Async.it(
    "should give no semantic tokens when disabled before loading, while go-to-definition works",
    async () => {
      await setEnabled(Some(false))
      let _ = await load()
      Assert.deepStrictEqual(
        (await readSemanticTokens(uri()), await definitionOfSuc()),
        ([], [Path.asset(asset) ++ " 4:2-4:2"]),
      )
    },
  )

  Async.it("should drop semantic tokens when disabled after loading", async () => {
    let _ = await load()
    let before = await readSemanticTokens(uri())
    await setEnabled(Some(false))
    let after = await readSemanticTokens(uri())
    Assert.deepStrictEqual((before, after), (tokensAsLoaded, []))
  })

  Async.it("should give semantic tokens back when enabled after loading", async () => {
    await setEnabled(Some(false))
    let _ = await load()
    let before = await readSemanticTokens(uri())
    await setEnabled(Some(true))
    let after = await readSemanticTokens(uri())
    Assert.deepStrictEqual((before, after), ([], tokensAsLoaded))
  })

  Async.it(
    "should give semantic tokens at the edited positions when enabled after editing",
    async () => {
      await setEnabled(Some(false))
      let loaded = await load()
      await insertLineBeforeData(loaded)
      let before = await readSemanticTokens(uri())
      await setEnabled(Some(true))
      let after = await readSemanticTokens(uri())
      Assert.deepStrictEqual((before, after), ([], tokensAfterInsertingLine))
    },
  )
})
