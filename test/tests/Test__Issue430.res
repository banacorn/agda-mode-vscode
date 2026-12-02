open Mocha

module Harness = Test__EditorLayout__Harness

@module("vscode") @scope("commands")
external executeCommand3: (string, 'arg0, 'arg1, 'arg2) => promise<'a> = "executeCommand"

// the title of the diff, which is also the label of its tab
let diffTitle = "Load.agda (Working Tree)"

// Opens a diff whose modified side is `Load.agda`, as the Source Control view
// does for a changed file, and checks that its modified side is the active
// editor: VS Code gives that editor no view column.
let openDiff = async () => {
  let modified = Harness.fileOf("Load")
  await Harness.waitForActiveEditor(
    ~what=`the modified side of the diff to become the active text editor`,
    ~matches=editor =>
      Harness.isEditorFor(editor, modified) && editor->VSCode.TextEditor.viewColumn->Option.isNone,
    async () => {
      let _ = await executeCommand3(
        "vscode.diff",
        VSCode.Uri.file(Harness.fileOf("Issue328")),
        VSCode.Uri.file(modified),
        diffTitle,
      )
    },
  )
}

// puts the cursor of the active editor at `(line, character)`
let placeCursor = (line, character) =>
  VSCode.Window.activeTextEditor->Option.forEach(editor =>
    editor->VSCode.TextEditor.setSelection(
      VSCode.Selection.makeWithNumbers(line, character, line, character),
    )
  )

// every group by view column, with whether it is active and its tabs as
// (kind, label)
let groups = () =>
  Harness.snapshotTabGroups()
  ->Array.toSorted((a, b) => Int.compare(a.viewColumn, b.viewColumn))
  ->Array.map(group => (
    group.viewColumn,
    group.isActive,
    group.tabs->Array.map(tab => (tab.kind, tab.label)),
  ))

// the active editor as (file name, cursor line, cursor character, whether it
// has a view column)
let activeEditor = () =>
  VSCode.Window.activeTextEditor->Option.map(editor => {
    let cursor = editor->VSCode.TextEditor.selection->VSCode.Selection.start
    (
      editor->VSCode.TextEditor.document->VSCode.TextDocument.fileName->NodeJs.Path.basename,
      cursor->VSCode.Position.line,
      cursor->VSCode.Position.character,
      editor->VSCode.TextEditor.viewColumn->Option.isSome,
    )
  })

// Opens the diff with the cursor at `(3, 0)` of its modified side, runs
// `trigger` there, and waits until the Agda panel has opened and the layout
// has settled.
let fromDiff = async trigger => {
  await openDiff()
  // quit when the scenario resets. The path is spelled as the editor spells
  // it, the same as `Harness.load` records it, so that `reset` sees one file
  // and quits it once: on Windows `fileOf` differs in the drive letter's case.
  VSCode.Window.activeTextEditor->Option.forEach(editor =>
    Harness.loadedFiles :=
      Array.concat(
        Harness.loadedFiles.contents,
        [editor->VSCode.TextEditor.document->VSCode.TextDocument.fileName],
      )
  )
  placeCursor(3, 0)
  Assert.deepStrictEqual(activeEditor(), Some(("Load.agda", 3, 0, false)))

  let observer = Harness.Observer.make()
  let failure = try {
    await trigger()
    await observer->Harness.Observer.settled(Harness.hangGuardMs, true)
    None
  } catch {
  | exn => Some(exn)
  }
  observer->Harness.Observer.stop
  switch failure {
  | Some(exn) => raise(exn)
  | None => ()
  }
}

// the diff alone in the active group, the Agda panel alone in the next one,
// and the cursor still where it was in the modified side
let diffKept = (
  [(1, true, [("other", diffTitle)]), (2, false, [("webview", "Agda")])],
  Some(("Load.agda", 3, 0, false)),
)

describe("issue #430: Agda mode must not leave a diff editor", () => {
  This.timeout(60000)

  Async.it(
    "activating the input method from a diff keeps the diff focused",
    async () =>
      await Harness.withScenario(~position=Config.View.Bottom, async _ => {
        await fromDiff(async () => {
          let _ = await VSCode.Commands.executeCommand0("agda-mode.input-symbol[Activate]")
        })
        Assert.deepStrictEqual((groups(), activeEditor()), diffKept)
      }),
  )

  Async.it(
    "Load from a diff keeps the diff focused",
    async () =>
      await Harness.withScenario(~position=Config.View.Bottom, async channels => {
        await fromDiff(async () => await Harness.load(channels))
        Assert.deepStrictEqual((groups(), activeEditor()), diffKept)
      }),
  )

  // the same 70:30 as for an ordinary editor (see issue #129)
  Async.it(
    "the bottom panel takes 30% beside a diff",
    async () =>
      await Harness.withScenario(~position=Config.View.Bottom, async channels => {
        await openDiff()
        let after = await Harness.loadAndSettle(channels)
        Assert.deepStrictEqual(
          Test__EditorLayout__Util.show(after.layout),
          "[Load (Working Tree)(70) / Agda(30)]",
        )
      }),
  )
})
