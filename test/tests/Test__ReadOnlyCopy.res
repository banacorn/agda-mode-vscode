open Mocha
open Test__Util

// Issue #458: VS Code opens other versions of a file as separate documents with another scheme
// but the same path, such as the `git:` side of a diff, Git: Open File (HEAD), or the
// `showModifications:` side of Compare with Saved. They share the loaded file's `fileName`,
// and must be left alone: no colouring, no definitions, no events reaching the loaded file's
// state, and no commands.

// the providers, invoked through VS Code's own commands
@module("vscode") @scope("commands")
external provideDocumentSemanticTokens: (
  @as("vscode.provideDocumentSemanticTokens") _,
  VSCode.Uri.t,
) => promise<Nullable.t<{..}>> = "executeCommand"
@module("vscode") @scope("commands")
external executeDefinitionProvider: (
  @as("vscode.executeDefinitionProvider") _,
  VSCode.Uri.t,
  VSCode.Position.t,
) => promise<array<VSCode.LocationLink.t>> = "executeCommand"

external toContentProvider: {"provideTextDocumentContent": VSCode.Uri.t => string} => VSCode.TextDocumentContentProvider.t =
  "%identity"

// opens the repository of this extension through VS Code's built-in git extension
let openRepository: VSCode.Uri.t => promise<unit> = %raw(`
  async function (root) {
    const vscode = require("vscode");
    const extension = vscode.extensions.getExtension("vscode.git");
    const exports = extension.isActive ? extension.exports : await extension.activate();
    const repository = await exports.getAPI(1).openRepository(root);
    if (!repository) throw new Error("git: no repository at " + root.fsPath);
    await repository.status();
  }
`)

let runCommand: (string, VSCode.Uri.t) => promise<unit> = %raw(`
  async function (command, uri) { await require("vscode").commands.executeCommand(command, uri); }
`)

let textDocuments: unit => array<VSCode.TextDocument.t> = %raw(`
  function () { return require("vscode").workspace.textDocuments; }
`)

let sleep: int => promise<unit> = %raw(`ms => new Promise(resolve => setTimeout(resolve, ms))`)

let scheme = document => document->VSCode.TextDocument.uri->VSCode.Uri.scheme

let destroyedLogs = logs =>
  logs->Array.filterMap(log =>
    switch log {
    | Log.Others(message) if message->String.startsWith("State.destroy: Starting") =>
      Some(message)
    | _ => None
    }
  )

// VS Code keeps a closed document for 3 minutes, or until 60 newer ones push it out,
// before it raises onDidCloseTextDocument
let evict = async () => {
  let provider = VSCode.Workspace.registerTextDocumentContentProvider(
    "agda-mode-test-evict",
    toContentProvider({"provideTextDocumentContent": _ => ""}),
  )
  for i in 0 to 59 {
    let _ = await VSCode.Workspace.openTextDocument(
      VSCode.Uri.parse("agda-mode-test-evict:/" ++ Int.toString(i) ++ ".txt"),
    )
  }
  provider->VSCode.Disposable.dispose->ignore
}

let onceClosed = document =>
  Promise.make((resolve, _) => {
    let listener = ref(None)
    listener :=
      Some(
        VSCode.Workspace.onDidCloseTextDocument(closed =>
          if closed === document {
            listener.contents->Option.forEach(VSCode.Disposable.dispose)
            resolve()
          }
        ),
      )
  })

// does a Load from the loaded file still find the same state?
let reloadsSameState = async (ctx: AgdaMode.t) => {
  let _ = await File.open_(ctx.filepath)
  switch await executeCommand("agda-mode.load") {
  | Some(Ok(state)) => state === ctx.state
  | _ => false
  }
}

module TextEncoder = {
  type t
  @new external make: unit => t = "TextEncoder"
  @send external encode: (t, string) => Uint8Array.t = "encode"
}
@get external byteLength: Uint8Array.t => int = "byteLength"
external toFileSystemProvider: {..} => VSCode.FileSystemProvider.t = "%identity"

// serves every path under `scheme` as a writable file with this content
// (pattern: `registerGuestFileSystem` in Test__LiveShare.res)
let registerWritableFileSystem = (scheme, content) => {
  let bytes = TextEncoder.make()->TextEncoder.encode(content)
  VSCode.Workspace.registerFileSystemProvider(
    scheme,
    toFileSystemProvider({
      "onDidChangeFile": _ => VSCode.Disposable.make(() => ()),
      "watch": (_, _) => VSCode.Disposable.make(() => ()),
      "stat": _ => {"type": 1, "ctime": 0, "mtime": 0, "size": byteLength(bytes)},
      "readDirectory": _ => [],
      "createDirectory": _ => (),
      "readFile": _ => bytes,
      "writeFile": (_, _, _) => (),
      "delete": (_, _) => (),
      "rename": (_, _, _) => (),
    }),
    None,
  )
}

describe("Read-only copies of a loaded file (#458)", () => {
  This.timeout(OS.onUnix ? 20000 : 40000)
  let filename = "GotoDefinition.agda"
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => {
    let _ = await VSCode.Commands.executeCommand0("workbench.action.closeAllEditors")
    await File.write(Path.asset(filename), fileContent.contents)
  })

  // change the committed asset so that it differs from HEAD, and load it
  let load = async () => {
    await File.write(
      Path.asset(filename),
      fileContent.contents->String.replace("data ℕ", "-- changed\n-- changed again\ndata ℕ"),
    )
    let ctx = await AgdaMode.makeAndLoad(filename)
    await openRepository(VSCode.Uri.file(Path.extensionUri->VSCode.Uri.fsPath))
    ctx
  }

  // the open document with the loaded file's path and the given scheme
  let copy = (ctx: AgdaMode.t, scheme') =>
    textDocuments()
    ->Array.find(document =>
      scheme(document) == scheme' &&
        document->VSCode.TextDocument.fileName == VSCode.Uri.file(ctx.filepath)->VSCode.Uri.fsPath
    )
    ->Option.getExn

  // what clicking the file in the Source Control view does
  let openDiff = async (ctx: AgdaMode.t) => {
    await runCommand("git.openChange", VSCode.Uri.file(ctx.filepath))
    await sleep(300)
    copy(ctx, "git")
  }

  // Git: Open File (HEAD), shown in its own editor and made active
  let openHead = async (ctx: AgdaMode.t) => {
    await runCommand("git.openHEADFile", VSCode.Uri.file(ctx.filepath))
    await sleep(300)
    let head = copy(ctx, "git")
    let _ = await VSCode.Window.showTextDocumentWithShowOptions(
      head,
      Some(VSCode.TextDocumentShowOptions.make(~viewColumn=VSCode.ViewColumn.Three, ())),
    )
    await sleep(300)
    head
  }

  describe("semantic tokens", () => {
    Async.it("should give none to the git: side of a diff", async () => {
      let ctx = await load()
      let original = await openDiff(ctx)
      let tokens = await provideDocumentSemanticTokens(original->VSCode.TextDocument.uri)
      await AgdaMode.quit(ctx)
      Assert.deepStrictEqual(tokens->Nullable.toOption->Option.map(_ => ()), None)
    })

    Async.it("should give none to the showModifications: side of Compare with Saved", async () => {
      let ctx = await load()
      let _ = await File.open_(ctx.filepath)
      // an unsaved edit, so that there is something to compare
      let _ = await Editor.Text.insert(ctx.state.document, VSCode.Position.make(0, 0), "-- unsaved\n")
      await runCommand("workbench.files.action.compareWithSaved", VSCode.Uri.file(ctx.filepath))
      await sleep(300)
      let saved = copy(ctx, "showModifications")
      let tokens = await provideDocumentSemanticTokens(saved->VSCode.TextDocument.uri)
      await AgdaMode.quit(ctx)
      Assert.deepStrictEqual(tokens->Nullable.toOption->Option.map(_ => ()), None)
    })
  })

  Async.it("should give no definitions anywhere on the git: side of a diff", async () => {
    let ctx = await load()
    let original = await openDiff(ctx)
    let positions = []
    for line in 0 to original->VSCode.TextDocument.lineCount - 1 {
      let length = original->VSCode.TextDocument.lineAt(line)->VSCode.TextLine.text->String.length
      for char in 0 to length - 1 {
        positions->Array.push(VSCode.Position.make(line, char))
      }
    }
    let found = []
    for i in 0 to Array.length(positions) - 1 {
      let definitions = await executeDefinitionProvider(
        original->VSCode.TextDocument.uri,
        positions[i]->Option.getExn,
      )
      found->Array.pushMany(definitions)
    }
    await AgdaMode.quit(ctx)
    Assert.deepStrictEqual(found, [])
  })

  Async.it("should keep the loaded file's state when the git: side of a diff closes", async () => {
    let ctx = await load()
    let original = await openDiff(ctx)
    let stopCollecting = Log.collect(ctx.channels.log)
    let closed = onceClosed(original)
    let _ = await VSCode.Commands.executeCommand0("workbench.action.closeActiveEditor")
    await evict()
    await closed
    let destroyed = destroyedLogs(stopCollecting())
    let sameState = await reloadsSameState(ctx)
    await AgdaMode.quit(ctx)
    Assert.deepStrictEqual((destroyed, sameState), ([], true))
  })

  Async.it("should keep the input method of the loaded file when selecting on the git: side", async () => {
    let ctx = await load()
    let original = await openDiff(ctx)
    let editor = await VSCode.Window.showTextDocumentWithShowOptions(
      ctx.state.document,
      Some(VSCode.TextDocumentShowOptions.make(~viewColumn=VSCode.ViewColumn.Three, ())),
    )
    let document = editor->VSCode.TextEditor.document
    // type `bN` (ℕ) on a new last line
    let end_ = document->VSCode.TextDocument.positionAt(String.length(Editor.Text.getAll(document)))
    let _ = await Editor.Text.insert(document, end_, "\n")
    let line = document->VSCode.TextDocument.lineCount - 1
    Editor.Cursor.set(editor, VSCode.Position.make(line, 0))
    let _ = await VSCode.Commands.executeCommand0("agda-mode.input-symbol[Activate]")
    await sleep(200)
    let _ = await Editor.Text.insert(document, Editor.Cursor.get(editor), "b")
    await sleep(200)
    // select on the git: side in between
    switch VSCode.Window.visibleTextEditors->Array.find(editor =>
      editor->VSCode.TextEditor.document === original
    ) {
    | None => raise(Failure("the git: side is not visible"))
    | Some(originalEditor) => Editor.Cursor.set(originalEditor, VSCode.Position.make(1, 2))
    }
    await sleep(200)
    let _ = await Editor.Text.insert(document, Editor.Cursor.get(editor), "N")
    await sleep(300)
    let text = document->VSCode.TextDocument.lineAt(line)->VSCode.TextLine.text
    let _ = await VSCode.Commands.executeCommand0("agda-mode.escape")
    await AgdaMode.quit(ctx)
    Assert.deepStrictEqual(text, "ℕ")
  })

  Async.it("should not rebind the loaded file's state to an active git: copy", async () => {
    let ctx = await load()
    let stopCollecting = Log.collect(ctx.channels.log)
    let _ = await openHead(ctx)
    // the panel opened by the Load may finish mounting only now, and that is not a rebind
    let dispatched = stopCollecting(~filter=log =>
      switch log {
      | Log.CommandDispatched(EventFromView(Initialized)) => false
      | Log.CommandDispatched(_) => true
      | _ => false
      }
    )
    let sameState = await reloadsSameState(ctx)
    await AgdaMode.quit(ctx)
    Assert.deepStrictEqual((dispatched, sameState), ([], true))
  })

  describe("commands from an active git: copy", () => {
    let run = async command => {
      let ctx = await load()
      let _ = await openHead(ctx)
      let stopCollecting = Log.collect(ctx.channels.log)
      let result = (await executeCommand("agda-mode." ++ command))->Option.map(_ => ())
      await sleep(300)
      let logs = stopCollecting()
      let requests = logs->Array.filter(log =>
        switch log {
        | Log.RequestSent(_) => true
        | _ => false
        }
      )
      let destroyed = destroyedLogs(logs)
      let sameState = await reloadsSameState(ctx)
      await AgdaMode.quit(ctx)
      (result, requests, destroyed, sameState)
    }

    Async.it("should not run agda-mode.load", async () => {
      Assert.deepStrictEqual(await run("load"), (None, [], [], true))
    })

    Async.it("should not run agda-mode.quit", async () => {
      Assert.deepStrictEqual(await run("quit"), (None, [], [], true))
    })

    Async.it("should be refused with a message, unlike the file itself", async () => {
      let ctx = await load()
      let head = await openHead(ctx)
      let result = (Main.refuseCommand(head), Main.refuseCommand(ctx.state.document))
      await AgdaMode.quit(ctx)
      Assert.deepStrictEqual(
        result,
        (
          Some("Agda commands are not available on a read-only copy of a file. Run them on the file itself."),
          None,
        ),
      )
    })
  })

  // a copy with the same path on a writable file system passes the read-only guard,
  // so only the Registry's key keeps it apart from the loaded file
  describe("a writable copy", () => {
    let writableScheme = "agda-mode-test-fs"

    let openWritableCopy = async (ctx: AgdaMode.t) => {
      let fileSystem = registerWritableFileSystem(
        writableScheme,
        ctx.state.document->VSCode.TextDocument.getText(None),
      )
      let copy = await VSCode.Workspace.openTextDocument(
        VSCode.Uri.file(ctx.filepath)->VSCode.Uri.with_({scheme: writableScheme}),
      )
      (fileSystem, copy)
    }

    Async.it("should not rebind the loaded file's state when it becomes active", async () => {
      let ctx = await load()
      let (fileSystem, copy) = await openWritableCopy(ctx)
      let stopCollecting = Log.collect(ctx.channels.log)
      let _ = await VSCode.Window.showTextDocumentWithShowOptions(
        copy,
        Some(VSCode.TextDocumentShowOptions.make(~viewColumn=VSCode.ViewColumn.Three, ())),
      )
      await sleep(300)
      // the panel opened by the Load may finish mounting only now, and that is not a rebind
      let dispatched = stopCollecting(~filter=log =>
        switch log {
        | Log.CommandDispatched(EventFromView(Initialized)) => false
        | Log.CommandDispatched(_) => true
        | _ => false
        }
      )
      let sameState = await reloadsSameState(ctx)
      await AgdaMode.quit(ctx)
      fileSystem->VSCode.Disposable.dispose->ignore
      Assert.deepStrictEqual((dispatched, sameState), ([], true))
    })

    Async.it("should keep the loaded file's state when it closes", async () => {
      let ctx = await load()
      let (fileSystem, copy) = await openWritableCopy(ctx)
      let _ = await VSCode.Window.showTextDocumentWithShowOptions(
        copy,
        Some(VSCode.TextDocumentShowOptions.make(~viewColumn=VSCode.ViewColumn.Three, ())),
      )
      await sleep(300)
      let stopCollecting = Log.collect(ctx.channels.log)
      let closed = onceClosed(copy)
      let _ = await VSCode.Commands.executeCommand0("workbench.action.revertAndCloseActiveEditor")
      await evict()
      await closed
      let destroyed = destroyedLogs(stopCollecting())
      let sameState = await reloadsSameState(ctx)
      await AgdaMode.quit(ctx)
      fileSystem->VSCode.Disposable.dispose->ignore
      Assert.deepStrictEqual((destroyed, sameState), ([], true))
    })

    Async.it("should give no definitions anywhere on it", async () => {
      let ctx = await load()
      let (fileSystem, copy) = await openWritableCopy(ctx)
      let positions = []
      for line in 0 to copy->VSCode.TextDocument.lineCount - 1 {
        let length = copy->VSCode.TextDocument.lineAt(line)->VSCode.TextLine.text->String.length
        for char in 0 to length - 1 {
          positions->Array.push(VSCode.Position.make(line, char))
        }
      }
      let found = []
      for i in 0 to Array.length(positions) - 1 {
        let definitions = await executeDefinitionProvider(
          copy->VSCode.TextDocument.uri,
          positions[i]->Option.getExn,
        )
        found->Array.pushMany(definitions)
      }
      await AgdaMode.quit(ctx)
      fileSystem->VSCode.Disposable.dispose->ignore
      Assert.deepStrictEqual(found, [])
    })

    // a second State for the copy would share the file's `id`, and Quit on it would
    // release the connection the file still uses (review of #460)
    Async.it("should refuse commands while the file is loaded", async () => {
      let ctx = await load()
      let (fileSystem, copy) = await openWritableCopy(ctx)
      let _ = await VSCode.Window.showTextDocumentWithShowOptions(
        copy,
        Some(VSCode.TextDocumentShowOptions.make(~viewColumn=VSCode.ViewColumn.Three, ())),
      )
      await sleep(300)
      let stopCollecting = Log.collect(ctx.channels.log)
      let load' = (await executeCommand("agda-mode.load"))->Option.map(_ => ())
      let quit = (await executeCommand("agda-mode.quit"))->Option.map(_ => ())
      await sleep(300)
      let logs = stopCollecting()
      let requests = logs->Array.filter(log =>
        switch log {
        | Log.RequestSent(_) => true
        | _ => false
        }
      )
      let destroyed = destroyedLogs(logs)
      // the file's next Load reuses its connection
      let stopCollecting = Log.collect(ctx.channels.log)
      let sameState = await reloadsSameState(ctx)
      let activation = stopCollecting(~filter=log =>
        switch log {
        | Log.Connection(Log.Connection.ActivationFlow(ExistingConnectionReused))
        | Log.Connection(Log.Connection.ActivationFlow(FreshEstablishStarted)) => true
        | _ => false
        }
      )->Array.map(Log.toString)
      await AgdaMode.quit(ctx)
      fileSystem->VSCode.Disposable.dispose->ignore
      Assert.deepStrictEqual(
        (load', quit, requests, destroyed, sameState, activation),
        (
          None,
          None,
          [],
          [],
          true,
          [Log.toString(Log.Connection(Log.Connection.ActivationFlow(ExistingConnectionReused)))],
        ),
      )
    })
  })
})
