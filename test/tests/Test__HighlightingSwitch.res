open Mocha
open Test__Util

// `agdaMode.highlighting.enabled`: when `false`, agda-mode paints neither
// semantic tokens nor decorations, while goals and go-to-definition keep
// working. Toggling it takes effect without reloading.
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

// VS Code cannot read decorations back, so this records what agda-mode applies.
//
// `TextEditor` objects are frozen by VS Code, so their `setDecorations` cannot
// be replaced. Instead, every editor `vscode.window` hands out (the active and
// visible editors, and the ones `showTextDocument` returns) is replaced with
// one that records the ranges given to `setDecorations`, per editor, before
// passing them on. (Per editor, not per column: the panel and the editor groups
// other tests leave behind decide which column a file lands in.) Each decoration type is labelled by its options; a
// disposed type is dropped, as VS Code removes its decorations from the screen.
module Decorations = {
  type t

  let install: unit => t = %raw(`function () {
    const vscode = require("vscode");
    const window = vscode.window;

    const colorOf = color => typeof color === "string" ? color : color.id;
    const labelOf = options =>
      options.after && options.after.contentText !== undefined
        ? "overlay " + options.after.contentText
        : options.backgroundColor !== undefined
        ? "background " + colorOf(options.backgroundColor)
        : options.color !== undefined
        ? "text " + colorOf(options.color)
        : "other";
    const rangeToString = range =>
      range.start.line + ":" + range.start.character + "-" + range.end.line + ":" + range.end.character;

    const labels = new Map(); // decoration type key -> label
    const applied = new Map(); // real editor -> (decoration type key -> ranges on screen)
    const appliedIn = editor => {
      if (!applied.has(editor)) applied.set(editor, new Map());
      return applied.get(editor);
    };

    const originalCreate = window.createTextEditorDecorationType;
    window.createTextEditorDecorationType = options => {
      const handle = originalCreate.call(window, options);
      labels.set(handle.key, labelOf(options));
      return {
        key: handle.key,
        dispose: () => {
          applied.forEach(inEditor => inEditor.delete(handle.key));
          handle.dispose();
        },
      };
    };

    const wrappers = new WeakMap(); // real editor -> wrapper
    const reals = new WeakMap(); // wrapper -> real editor
    const wrap = editor => {
      if (editor === undefined) return editor;
      let wrapper = wrappers.get(editor);
      if (wrapper === undefined) {
        wrapper = Object.create(editor, {
          setDecorations: {
            value: (decorationType, ranges) => {
              const inEditor = appliedIn(editor);
              if (ranges.length === 0) {
                inEditor.delete(decorationType.key);
              } else {
                inEditor.set(
                  decorationType.key,
                  ranges.map(range => rangeToString(range.range || range)),
                );
              }
              return editor.setDecorations(decorationType, ranges);
            },
          },
        });
        wrappers.set(editor, wrapper);
        reals.set(wrapper, editor);
      }
      return wrapper;
    };

    const activeDescriptor = Object.getOwnPropertyDescriptor(window, "activeTextEditor");
    const visibleDescriptor = Object.getOwnPropertyDescriptor(window, "visibleTextEditors");
    Object.defineProperty(window, "activeTextEditor", {
      configurable: true,
      enumerable: true,
      get: () => wrap(activeDescriptor.get.call(window)),
    });
    Object.defineProperty(window, "visibleTextEditors", {
      configurable: true,
      enumerable: true,
      get: () => visibleDescriptor.get.call(window).map(wrap),
    });
    const originalShow = window.showTextDocument;
    window.showTextDocument = (...args) => originalShow.apply(window, args).then(wrap);

    return {
      // (label, ranges) of every decoration type with ranges on screen in the editor
      snapshot: editor =>
        Array.from(appliedIn(reals.get(editor) || editor).entries()).map(([key, ranges]) => [
          labels.get(key) || "unknown",
          ranges,
        ]),
      restore: () => {
        window.createTextEditorDecorationType = originalCreate;
        Object.defineProperty(window, "activeTextEditor", activeDescriptor);
        Object.defineProperty(window, "visibleTextEditors", visibleDescriptor);
        window.showTextDocument = originalShow;
      },
    };
  }`)

  @send external snapshot: (t, VSCode.TextEditor.t) => array<(string, array<string>)> = "snapshot"
  @send external restore: t => unit = "restore"
}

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
  let decorations: ref<option<Decorations.t>> = ref(None)
  let ctx: ref<option<AgdaMode.t>> = ref(None)
  // the editor the file was loaded in
  let loadedEditor: ref<option<VSCode.TextEditor.t>> = ref(None)
  // the second editor of the file, opened beside the first
  let besideEditor: ref<option<VSCode.TextEditor.t>> = ref(None)

  Async.beforeEach(async () => {
    fileContent := (await File.read(Path.asset(asset)))
    decorations := Some(Decorations.install())
  })

  Async.afterEach(async () => {
    decorations.contents->Option.forEach(Decorations.restore)
    decorations := None
    switch besideEditor.contents {
    | None => ()
    | Some(editor) =>
      // close the second editor; the document stays open in the first, so there is no save prompt
      let _ = await VSCode.Window.showTextDocument(
        editor->VSCode.TextEditor.document,
        ~column=?editor->VSCode.TextEditor.viewColumn,
        (),
      )
      let _ = await VSCode.Commands.executeCommand0("workbench.action.closeActiveEditor")
    }
    besideEditor := None
    loadedEditor := None
    switch ctx.contents {
    | None => ()
    | Some(loaded) => await AgdaMode.quit(loaded)
    }
    ctx := None
    await setEnabled(None)
    await File.write(Path.asset(asset), fileContent.contents)
  })

  let uri = () => VSCode.Uri.file(Path.asset(asset))
  // the asset's path as VS Code spells it: on Windows, `Uri.fsPath` lowercases the
  // drive letter, which `Path.asset` uppercases
  let assetPath = () => uri()->VSCode.Uri.fsPath

  let load = async () => {
    let loaded = await AgdaMode.makeAndLoad(asset)
    ctx := Some(loaded)
    loadedEditor :=
      VSCode.Window.visibleTextEditors->Array.find(editor =>
        editor->VSCode.TextEditor.document->VSCode.TextDocument.uri->VSCode.Uri.fsPath ==
          assetPath()
      )
    loaded
  }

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

  let sorted = xs =>
    xs->Array.toSorted((a, b) =>
      String.compare(JSON.stringifyAny(a)->Option.getOr(""), JSON.stringifyAny(b)->Option.getOr(""))
    )
  // the decorations on screen in an editor, as (label, ranges)
  let readDecorationsIn = editor =>
    switch (decorations.contents, editor) {
    | (Some(recorder), Some(editor)) => recorder->Decorations.snapshot(editor)->sorted
    | _ => []
    }
  // in the editor the file was loaded in
  let readDecorations = () => readDecorationsIn(loadedEditor.contents)

  // the goal `{! !}` on line 10, painted by `Goals` whatever the setting
  let goalDecorations = [
    ("background editor.selectionHighlightBackground", ["10:10-10:15"]),
    ("overlay 0", ["10:13-10:13"]),
  ]
  // the decorations of Agda's highlighting: the unsolved meta `_` of `three = _`
  let highlightingAsLoaded = [("background agdaMode.unsolvedMeta", ["13:8-13:9"])]
  let decorationsAsLoaded = sorted([...highlightingAsLoaded, ...goalDecorations])
  // only the decorations of Agda's highlighting, without the goals'
  let withoutGoals = decorations =>
    decorations->Array.filter(((label, _)) =>
      !(goalDecorations->Array.some(((goalLabel, _)) => goalLabel == label))
    )

  // opens the loaded file in a second editor, beside the first, and waits
  // until agda-mode has refreshed the file for that editor
  let openBeside = async (loaded: AgdaMode.t) => {
    let refreshed = Log.on(loaded.channels.log, log => log == Log.CommandDispatched(Refresh))
    let editor = await VSCode.Window.showTextDocument(
      loaded.state.document,
      ~column=VSCode.ViewColumn.Beside,
      (),
    )
    besideEditor := Some(editor)
    await refreshed
  }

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
        ([], [assetPath() ++ " 4:2-4:2"]),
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

  Async.it("should paint decorations when enabled (the default)", async () => {
    let _ = await load()
    Assert.deepStrictEqual(readDecorations(), decorationsAsLoaded)
  })

  Async.it("should paint no decorations but the goals when disabled before loading", async () => {
    await setEnabled(Some(false))
    let _ = await load()
    Assert.deepStrictEqual(readDecorations(), goalDecorations)
  })

  Async.it("should erase decorations when disabled after loading", async () => {
    let _ = await load()
    let before = readDecorations()
    await setEnabled(Some(false))
    let after = readDecorations()
    Assert.deepStrictEqual((before, after), (decorationsAsLoaded, goalDecorations))
  })

  Async.it("should repaint decorations when enabled after loading", async () => {
    await setEnabled(Some(false))
    let _ = await load()
    let before = readDecorations()
    await setEnabled(Some(true))
    let after = readDecorations()
    Assert.deepStrictEqual((before, after), (goalDecorations, decorationsAsLoaded))
  })

  Async.it(
    "should repaint decorations at the edited positions when enabled after editing",
    async () => {
      await setEnabled(Some(false))
      let loaded = await load()
      await insertLineBeforeData(loaded)
      // Goals does not set its decorations again after an edit (VS Code moves
      // them itself), so the recorder would only see where they were set before
      let readHighlighting = () => readDecorations()->withoutGoals
      let before = readHighlighting()
      await setEnabled(Some(true))
      let after = readHighlighting()
      Assert.deepStrictEqual(
        (before, after),
        ([], [("background agdaMode.unsolvedMeta", ["14:8-14:9"])]),
      )
    },
  )

  // both editors of the file, without the goals' decorations
  let readHighlightingInBoth = () => (
    readDecorationsIn(loadedEditor.contents)->withoutGoals,
    readDecorationsIn(besideEditor.contents)->withoutGoals,
  )

  Async.it("should erase decorations in every editor of the file when disabled", async () => {
    let loaded = await load()
    await openBeside(loaded)
    await setEnabled(Some(false))
    Assert.deepStrictEqual(readHighlightingInBoth(), ([], []))
  })

  Async.it("should repaint decorations in every editor of the file when enabled", async () => {
    await setEnabled(Some(false))
    let loaded = await load()
    await openBeside(loaded)
    await setEnabled(Some(true))
    Assert.deepStrictEqual(readHighlightingInBoth(), (highlightingAsLoaded, highlightingAsLoaded))
  })
})
