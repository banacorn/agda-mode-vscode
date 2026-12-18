open Mocha
open Test__Util

// Opening an unchanged file that the running Agda session has already visited, such as
// an import of the loaded file, paints the highlighting Agda cached for it, through
// `Cmd_load_highlighting_info`, without type-checking it. The goals of the loaded file
// stay queryable.
//
//   AGDA_TEST_GLOB="Test__CachedHighlighting.bs.js" npm test
describe("cached highlighting", () => {
  This.timeout(60000)

  // `x = {!   !}`: the only goal of CachedHighlighting.agda
  let insideGoal = VSCode.Position.make(5, 6)

  // the names of the requests sent and the information displayed, while `run` runs
  let record = async (ctx: AgdaMode.t, run) => {
    let names = []
    let displayed = []
    let dispose = ctx.channels.log->Chan.on(log =>
      switch log {
      | Log.RequestSent(request) => names->Array.push(Request.toString(request))
      | ResponseHandled(DisplayInfo(_, _) as response) =>
        displayed->Array.push(withoutAnnotations(response))
      | _ => ()
      }
    )
    await run()
    dispose()
    (names, displayed)
  }

  // so that the next test starts with no Registry entry for these files
  Async.afterEach(async () => {
    let quit = async filename => {
      let _ = await File.open_(Path.asset(filename))
      let _ = await executeCommand("agda-mode.quit")
    }
    await quit("Load.agda")
    // drop the unsaved edits of a test, if any
    let _ = await File.open_(Path.asset("CachedHighlightingLib.agda"))
    let _ = await VSCode.Commands.executeCommand0("workbench.action.files.revert")
    await quit("CachedHighlightingLib.agda")
  })

  Async.it("should paint an unchanged import from Agda's cache and leave the goals queryable", async () => {
    let ctx = await AgdaMode.makeAndLoad("CachedHighlighting.agda")
    let actual = await record(ctx, async () => {
      // not imported by CachedHighlighting.agda: a cache miss
      let _ = await File.open_(Path.asset("Load.agda"))
      // imported by CachedHighlighting.agda: a cache hit
      let _ = await File.open_(Path.asset("CachedHighlightingLib.agda"))
      await AgdaMode.execute(ctx, GoalType(Simplified), ~cursor=insideGoal)
    })
    Assert.deepStrictEqual(
      actual,
      (
        ["LoadHighlightingInfo", "LoadHighlightingInfo", "GoalType"],
        [Response.DisplayInfo(CurrentGoal("Bool"), [])],
      ),
    )

    // the cached highlighting is the highlighting of checking the import itself
    let uri = VSCode.Uri.file(Path.asset("CachedHighlightingLib.agda"))
    let cached = await readSemanticTokens(uri)
    let _ = await AgdaMode.makeAndLoad("CachedHighlightingLib.agda")
    let loaded = await readSemanticTokens(uri)
    Assert.deepStrictEqual(cached, loaded)
  })

  Async.it("should skip an import with unsaved edits", async () => {
    let ctx = await AgdaMode.makeAndLoad("CachedHighlighting.agda")
    // edit the import before any editor shows it, so it is already dirty when it opens
    let uri = VSCode.Uri.file(Path.asset("CachedHighlightingLib.agda"))
    let _ = await VSCode.Workspace.openTextDocument(uri)
    let edit = VSCode.WorkspaceEdit.make()
    edit->VSCode.WorkspaceEdit.insert(uri, VSCode.Position.make(4, 0), "-- unsaved\n", None)
    let _ = await VSCode.Workspace.applyEdit(edit)
    let actual = await record(ctx, async () => {
      let _ = await File.open_(Path.asset("CachedHighlightingLib.agda"))
      await AgdaMode.execute(ctx, GoalType(Simplified), ~cursor=insideGoal)
    })
    Assert.deepStrictEqual(
      actual,
      (["GoalType"], [Response.DisplayInfo(CurrentGoal("Bool"), [])]),
    )
  })

  Async.it("should drop the cached highlighting on the first edit", async () => {
    let _ = await AgdaMode.makeAndLoad("CachedHighlighting.agda")
    let editor = await File.open_(Path.asset("CachedHighlightingLib.agda"))
    let uri = VSCode.Uri.file(Path.asset("CachedHighlightingLib.agda"))
    // wait for the cached highlighting
    let _ = await readSemanticTokens(uri)
    let _ = await Editor.Text.insert(
      editor->VSCode.TextEditor.document,
      VSCode.Position.make(0, 0),
      "-- edited\n",
    )
    Assert.deepStrictEqual(await readSemanticTokens(uri), [])
  })
})
