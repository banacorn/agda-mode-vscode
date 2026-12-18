open Mocha

exception Exn(string)

// Web-compatible type conversion utilities
module TextEncoder = {
  type t
  @new external make: unit => t = "TextEncoder"
  @send external encode: (t, string) => Uint8Array.t = "encode"
}

module TextDecoder = {
  type t
  @new external make: unit => t = "TextDecoder"
  @send external decode: (t, Uint8Array.t) => string = "decode"
}

module TypedArray = {
  let toString = (uint8Array: Uint8Array.t): string => {
    TextDecoder.make()->TextDecoder.decode(uint8Array)
  }
}

module File = {
  let open_ = (fileName): promise<VSCode.TextEditor.t> =>
    VSCode.Window.showTextDocumentWithUri(VSCode.Uri.file(fileName), None)

  let read = async (fileName): string => {
    let editor = await open_(fileName)
    let document = VSCode.TextEditor.document(editor)
    VSCode.TextDocument.getText(document, None)
  }

  let write = async (fileName, content) => {
    let editor = await open_(fileName)
    let document = VSCode.TextEditor.document(editor)

    let lineCount = document->VSCode.TextDocument.lineCount
    let replaceRange = VSCode.Range.make(
      VSCode.Position.make(0, 0),
      VSCode.Position.make(lineCount, 0),
    )
    let succeed = await Editor.Text.replace(document, replaceRange, content)
    if succeed {
      let _ = await VSCode.TextDocument.save(document)
    } else {
      raise(Failure("Failed to write to " ++ fileName))
    }
  }
}

// Utility to get platform-specific expected file paths
module ExpectedFiles = {
  let getExpectedFilename = (baseFilename: string): string => {
    if OS.onUnix {
      baseFilename ++ ".out"
    } else {
      baseFilename ++ ".win.out"
    }
  }
}

// wrapper around BsMocha's Assertions
let runner: (unit => unit) => promise<result<'a, exn>> = %raw(` function(f) {



    var tmp



    try {



      var result = f();



      tmp = {



        TAG: 0,



        _0: result,



        [Symbol.for("name")]: "Ok"



      };



    }



    catch (raw_exn){



      tmp = 



        {



          TAG: 1,



          _0: raw_exn,



          [Symbol.for("name")]: "Error"



        };



    }



    return $$Promise.resolved(tmp);



  }`)

// Paths of the extension and assets
module Path = {
  let toAbsolute = filepath => NodeJs.Path.resolve([NodeJs.Global.dirname, filepath])

  // replacement of ExtensionContext.getExtensionPath as ExtensionContext.t is out of reach
  let extensionUri = VSCode.Uri.file(toAbsolute("../../../../"))

  // replacement of ExtensionContext.globalStoragePath as ExtensionContext.t is out ofreach
  let globalStorageUri = VSCode.Uri.file(toAbsolute("../../../../test/globalStoragePath"))

  let asset = filepath =>
    VSCode.Uri.joinPath(extensionUri, ["test/tests/assets", filepath])
    ->VSCode.Uri.fsPath
    ->Parser.Filepath.make
    ->Parser.Filepath.toString
}

// to prevent an extension from being activated twice
let activationSingleton = ref(None)

// cached so `ExtHostLog` can derive the exthost.log path without an
// environment variable, see `Main.activationExports.logUri`.
let activatedLogUri: ref<option<VSCode.Uri.t>> = ref(None)

let activateExtension = async (candidate): State.channels => {
  switch activationSingleton.contents {
  | None =>
    let extension = switch VSCode.Extensions.getExtension("banacorn.agda-mode") {
    | None => raise(Failure("Extension banacorn.agda-mode not found"))
    | Some(ext) => ext
    }
    let exports: Main.activationExports = await extension->VSCode.Extension.activate
    await exports.memento->Memento.PreferredCandidate.set(candidate)
    activationSingleton := Some(exports.channels)
    activatedLogUri := Some(exports.logUri)
    exports.channels
  | Some(channels) => channels
  }
}

// filename to open, with optional path to candidates
let activateExtensionAndOpenFile = async (fileName, candidate) => {
  let channels = await activateExtension(candidate)
  let editor = await File.open_(fileName)
  (editor, channels)
}

// activates the extension and creates a `State` for `path` (an asset
// filename, e.g. "InputMethod.agda") without a real `agda-mode.load`, via
// the input-method activate/escape round trip -- much cheaper than a real
// load when the test only needs a live state to route to, not a working
// Agda connection.
let openNoLoad = async path => {
  let (editor, channels) = await activateExtensionAndOpenFile(Path.asset(path), None)
  let _ = await VSCode.Commands.executeCommand0("agda-mode.input-symbol[Activate]")
  let _ = await VSCode.Commands.executeCommand0("agda-mode.escape")
  (editor, channels)
}

// switches away from `path` to `awayPath` and back, so VS Code hands out a
// fresh `TextEditor` for `path` on switch-back -- the old handle, if
// captured by a closure instead of looked up fresh, goes stale.
let staleAndRefreshEditor = async (path, awayPath) => {
  let _ = await File.open_(Path.asset(awayPath))
  await File.open_(Path.asset(path))
}

@module("vscode") @scope("commands")
external executeCommand: string => promise<option<result<State.t, Connection.Error.t>>> =
  "executeCommand"

let wait = ms => Promise.make((resolve, _) => Js.Global.setTimeout(resolve, ms)->ignore)

// A unique, disposable globalStorageUri for a test — as opposed to sharing a
// single hardcoded path (e.g. "/tmp/test-storage") across tests, which lets
// one test's leftover cache silently affect another's. Caller should clean up
// with FS.deleteRecursive when the test is done.
let createStorageUri = async (~prefix="agda-test-storage") => {
  let storagePath = NodeJs.Path.join([
    NodeJs.Os.tmpdir(),
    prefix ++ "-" ++ string_of_int(int_of_float(Js.Date.now())),
  ])
  await NodeJs.Fs.mkdir(storagePath, {recursive: true, mode: 0o777})
  VSCode.Uri.file(storagePath)
}

// Bracket pattern: creates a disposable globalStorageUri, passes it to `f` as
// a parameter (so it's scoped to `f`'s body, not leaked into the caller), and
// deletes it unconditionally afterwards -- ReScript has no native
// try/finally, so this emulates one: `f`'s exception (if any) is captured,
// cleanup always runs, then the exception is re-raised so Mocha still sees
// the test as failed.
let withStorage = async (~prefix=?, f) => {
  let globalStorageUri = await createStorageUri(~prefix?)
  let result = try {
    let _ = await f(globalStorageUri)
    None
  } catch {
  | exn => Some(exn)
  }
  let _ = await FS.deleteRecursive(globalStorageUri)
  switch result {
  | Some(exn) => raise(exn)
  | None => ()
  }
}

// Generic extension-host log helper for integration tests that need to
// observe something the real extension host printed/logged (e.g. a warning
// emitted by a production code path that isn't otherwise observable from the
// test side). Derives the exthost.log path from the activated extension's
// own `logUri` (see `Main.activationExports.logUri`, cached above in
// `activatedLogUri`) rather than an environment variable.
module ExtHostLog = {
  // The activated extension's `logUri` points at
  // `<user-data>/logs/<timestamp>/window1/exthost/<extension-id>`; the
  // extension host's own log file is the sibling `exthost.log` in that same
  // `exthost` directory.
  let locate = (): string => {
    switch activatedLogUri.contents {
    | None =>
      Assert.fail(
        "Test__Util.ExtHostLog: extension has not been activated yet -- " ++ "call activateExtension (or activateExtensionAndOpenFile) first",
      )
      ""
    | Some(logUri) =>
      let logDir = VSCode.Uri.fsPath(logUri)
      let candidate = NodeJs.Path.join([NodeJs.Path.dirname(logDir), "exthost.log"])
      if NodeJs.Fs.existsSync(candidate) {
        candidate
      } else {
        Assert.fail(
          "Test__Util.ExtHostLog: could not find exthost.log -- observed logUri.fsPath: " ++
          (logDir ++
          (", expected candidate: " ++ candidate)),
        )
        ""
      }
    }
  }

  // count of lines in the extension-host log containing `phrase` as an exact
  // substring (not a regex). Fails loudly instead of silently reporting 0
  // when the log can't be located, since missing evidence isn't the same as
  // a genuine zero count.
  let countLinesContaining = (phrase: string): int => {
    let path = locate()
    let content = NodeJs.Fs.readFileSync(path)->NodeJs.Buffer.toString
    content->String.split("\n")->Array.filter(line => line->String.includes(phrase))->Array.length
  }
}

// Test-only observation of the goal-number overlays painted by Goals. VS Code
// has no API for reading decorations back, so temporarily wrap the shared
// VS Code decoration factory that Goals calls. The wrapper tracks decoration
// handles independently: identical overlays remain separate entries, and an
// orphaned handle remains observable until production code disposes it. Goal
// positions remain available separately through `Goals.serializeGoals`.
module GoalNumberDecorations = {
  type t

  let install: unit => t = %raw(`function() {
    const vscode = require("vscode");
    const originalCreateDecoration = vscode.window.createTextEditorDecorationType;
    const live = new Map();

    vscode.window.createTextEditorDecorationType = function(options) {
      const handle = originalCreateDecoration.call(vscode.window, options);
      const text = options && options.after && options.after.contentText;
      if (typeof text === "string") {
        const wrapper = {
          key: handle.key,
          dispose: function() {
            live.delete(wrapper);
            return handle.dispose();
          },
        };
        live.set(wrapper, text);
        return wrapper;
      }
      return handle;
    };

    return {
      snapshot: function() {
        return Array.from(live.values()).sort();
      },
      restore: function() {
        vscode.window.createTextEditorDecorationType = originalCreateDecoration;
      },
    };
  }`)

  @send external snapshot: t => array<string> = "snapshot"
  @send external restore: t => unit = "restore"

  let withInstalled = async f => {
    let observer = install()
    let result = try {
      Ok(await f(observer))
    } catch {
    | exn => Error(exn)
    }
    observer->restore
    switch result {
    | Ok(value) => value
    | Error(exn) => raise(exn)
    }
  }
}

// A stand-in for the panel, for reading what the extension sends to it. It
// replaces the webview that `WebviewPanel` would create, and reports
// `Initialized` at once, so every event is recorded by the time the promise of
// the operation that sends it resolves, with no real webview to wait for.
module FakePanel = {
  type t

  let install: unit => t = %raw(`function() {
    const vscode = require("vscode");
    const originalCreateWebviewPanel = vscode.window.createWebviewPanel;
    const messages = [];
    const disposable = { dispose: function() {} };
    let receive = null;

    vscode.window.createWebviewPanel = function() {
      return {
        webview: {
          cspSource: "",
          html: "",
          asWebviewUri: function(uri) { return uri; },
          onDidReceiveMessage: function(callback) {
            receive = callback;
            return disposable;
          },
          postMessage: function(message) {
            messages.push(message);
            return Promise.resolve(true);
          },
        },
        onDidDispose: function() { return disposable; },
        dispose: function() {},
        reveal: function() {},
      };
    };

    return {
      send: function(json) { receive(json); },
      messages: function() { return messages.slice(); },
      restore: function() {
        vscode.window.createWebviewPanel = originalCreateWebviewPanel;
      },
    };
  }`)

  // sends a message from the panel to the extension
  @send external send: (t, JSON.t) => unit = "send"
  @send external messages: t => array<string> = "messages"
  @send external restore: t => unit = "restore"

  // the events sent to the panel so far
  let events = (self): array<View.EventToView.t> =>
    self
    ->messages
    ->Array.filterMap(message =>
      switch JsonCombinators.Json.decode(
        JSON.parseExn(message),
        View.RequestOrEventToView.decode,
      ) {
      | Ok(Event(event)) => Some(event)
      | Ok(Request(_)) => None
      | Error(error) => raise(Failure("Cannot decode a message to the panel: " ++ error))
      }
    )

  let withInstalled = async f => {
    Singleton.Panel.destroy()
    let panel = install()
    let result = try {
      let _ = Singleton.Panel.make(Path.extensionUri)
      panel->send(View.ResponseOrEventFromView.encode(Event(Initialized)))
      Ok(await f(panel))
    } catch {
    | exn => Error(exn)
    }
    Singleton.Panel.destroy()
    panel->restore
    switch result {
    | Ok(value) => value
    | Error(exn) => raise(exn)
    }
  }
}

module Strings = {
  // trim and replace all occurrences of line breaks with "\n"
  let normalize = string => {
    string->String.trim->String.replaceRegExp(%re("/\r\n|\n/g"), "\n")
  }

  let unlinesWith = (f, xs) => xs->Array.map(f)->Util.String.unlines

  let breakInput = (input: string, breakpoints: array<int>) => {
    let breakpoints' = Array.concat([0], breakpoints)

    breakpoints'
    ->Array.mapWithIndex((x: int, i) =>
      switch breakpoints'[i + 1] {
      | Some(next) => (x, next)
      | None => (x, String.length(input))
      }
    )
    ->Array.map(((start, end)) => String.substring(~start, ~end, input))
  }
}

module Golden = {
  // bindings for jsdiff
  module Diff = {
    type t =
      | Added(string)
      | Removed(string)
      | NoChange(string)

    let getValue = x =>
      switch x {
      | Added(string) => string
      | Removed(string) => string
      | NoChange(string) => string
      }

    type changeObject = {"value": string, "added": bool, "removed": bool}

    // [@bs.module "diff"]
    // external lines: (string, string) => array(t) = "diffLines";

    @module("diff")
    external wordsWithSpace_: (string, string) => array<changeObject> = "diffWordsWithSpace"

    let fromChangeObject = obj =>
      if obj["added"] {
        Added(obj["value"])
      } else if obj["removed"] {
        Removed(obj["value"])
      } else {
        NoChange(obj["value"])
      }

    let wordsWithSpace = (a, b) => wordsWithSpace_(a, b)->Array.map(fromChangeObject)

    // given a list of Diff.t, return the first Added or Removed and the character count before it
    let firstChange = diffs => {
      // the count of characters before the first change occurred
      let count = ref(0)
      let change = ref(None)
      diffs->Array.forEach(diff =>
        if Option.isNone(change.contents) {
          switch diff {
          | Added(s) => change := Some(Added(s))
          | Removed(s) => change := Some(Removed(s))
          | NoChange(s) => count := count.contents + String.length(s)
          }
        }
      )

      change.contents->Option.map(change => (change, count.contents))
    }
  }
  // get all filepaths of golden tests (asynchronously)
  // let getGoldenFilepaths = async directoryPath => {
  //   let directoryUri = Path.toAbsolute(directoryPath)->VSCode.Uri.file
  //   // let readdir = Node__Fs.readdir
  //   let isInFile = ((x, _)) => x->String.endsWith(".in")
  //   let toBasename = path => NodeJs.Path.join2(directoryPath, NodeJs.Path.basenameExt(path, ".in"))

  //   // let paths = await readdir(directoryPath)

  //   switch await FS.readDirectory(directoryUri) {
  //   | Error(error) => raise(Failure("Cannot read directory " ++ directoryPath ++ ": " ++ error))
  //   | Ok(paths) => paths->Array.filter(isInFile)->Array.map(toBasename)
  //   }
  // }

  // get all filepaths of golden tests (synchronously)
  // Note: In web environment, this returns empty array as directory listing is async
  let getGoldenFilepathsSync = directoryPath => {
    // For web compatibility, return empty array since synchronous directory reading is not available
    // Tests using this function will need to be adapted to provide explicit test cases
    // instead of dynamically discovering golden test files
    let _ = directoryPath // avoid unused variable warning
    []
  }

  exception FileMissing(string)

  type filepath = string
  type expected = string
  // parameterized only by 'actual;
  type t<'actual> = Golden(filepath, 'actual, expected)

  let toString = (Golden(filepath, actual, expected)) =>
    "Golden file at: " ++
    filepath ++
    "\n" ++
    "Expected: \n" ++
    expected ++
    "\n" ++
    "Actual: \n" ++
    actual

  // (A -> B) -> Golden A -> Golden B
  let map = (Golden(filepath, actual, expected), f) => Golden(filepath, f(actual), expected)

  // FilePath -> Promise (Golden String)
  let readFile = async filepath => {
    let filepath = Path.toAbsolute(filepath)
    let inFile = switch await FS.readFile(VSCode.Uri.file(filepath ++ ".in")) {
    | Error(error) => raise(Failure("Cannot read file " ++ filepath ++ ".in: " ++ error))
    | Ok(content) => content->TypedArray.toString
    }

    let outFile = switch await FS.readFile(VSCode.Uri.file(filepath ++ ".out")) {
    | Error(error) => raise(Failure("Cannot read file " ++ filepath ++ ".out: " ++ error))
    | Ok(content) => content->TypedArray.toString
    }

    Golden(filepath, inFile, outFile)
  }

  // Golden String -> Promise ()
  let compare = (Golden(_path, actual, expected)) => {
    let actual = Strings.normalize(actual)
    let expected = Strings.normalize(expected)

    Diff.wordsWithSpace(actual, expected)
    ->Diff.firstChange
    ->Option.forEach(((diff, count)) => {
      open Diff
      let value = Diff.getValue(diff)

      let change =
        String.length(value) > 100 ? String.substring(~start=0, ~end=100, value) ++ " ..." : value

      let expected = String.substring(
        ~start=max(0, count - 50),
        ~end=max(0, count - 50) + 50 + String.length(value) + 50,
        expected,
      )

      let actual = String.substring(
        ~start=max(0, count - 50),
        ~end=max(0, count - 50) + 50 + String.length(value) + 50,
        actual,
      )

      let message = change =>
        "\n\nchange => " ++ change ++ "\n\nexpected => " ++ expected ++ "\n\nactual   => " ++ actual

      switch diff {
      | Added(_) => Assert.fail(message(change))
      | Removed(_) => Assert.fail(message(change))
      | NoChange(_) => ()
      }
    })
  }
}

module AgdaMode = {
  let versionGTE = async (command, expectedVersion) => {
    let platformDeps = Desktop.make()
    switch await Connection.fromPathsOrCommands(
      platformDeps,
      [(command, Connection.Error.Establish.FromConfig)],
    ) {
    | Error(_error) => false
    | Ok(Agda(_, _, actualVersion)) => Util.Version.gte(actualVersion, expectedVersion)
    | Ok(ALS(_, _, {agdaVersion})) => Util.Version.gte(agdaVersion, expectedVersion)
    | Ok(ALSWASM(_, _, _, {agdaVersion})) => Util.Version.gte(agdaVersion, expectedVersion)
    }
  }

  // The line between the goal and the context: a row of 60 dashes, which Agda 2.9 labels with "Context"
  let contextDelimiter = async () =>
    if await versionGTE("agda", "2.9.0") {
      "———— Context " ++ String.repeat("—", 47)
    } else {
      String.repeat("—", 60)
    }

  // check if a command exists in PATH, return the path if it exists
  let commandExists = async command => {
    let platformDeps = Desktop.make()
    switch await Connection.fromPathsOrCommands(
      platformDeps,
      [(command, Connection.Error.Establish.FromConfig)],
    ) {
    | Error(errors) => raise(Failure(errors->Connection.Error.Establish.toString))
    | Ok(connection) =>
      // only the path is wanted, so do not leave the Agda it started running
      let path = Connection.getPath(connection)
      let _ = await Connection.destroy(Some(connection), Chan.make())
      path
    }
  }

  type t = {
    filepath: string,
    channels: State.channels,
    mutable state: State.t,
  }

  let makeAndLoad = async filepath => {
    let rawFilepath =
      VSCode.Uri.joinPath(Path.extensionUri, ["test/tests/assets", filepath])->VSCode.Uri.fsPath
    // make sure that "agda" exists in PATH
    let candidate = await commandExists("agda")

    //
    let load = async (channels: State.channels, filepath) => {
      let (promise, resolve, _) = Util.Promise_.pending()

      let disposable = channels.commandHandled->Chan.on(command => {
        if command == Command.Load {
          resolve()
        }
      })
      let _ = await File.open_(filepath) // need to open the file first somehow
      switch await executeCommand("agda-mode.load") {
      | None => raise(Failure("Cannot load " ++ filepath))
      | Some(Ok(state)) =>
        await promise
        disposable() // stop listening to responses
        state
      | Some(Error(error)) =>
        let (header, body) = Connection.Error.toString(error)
        raise(Failure(header ++ "\n" ++ body))
      }
    }

    let channels = await activateExtension(Some(candidate))
    let state = await load(channels, rawFilepath)

    {
      filepath: rawFilepath,
      channels,
      state,
    }
  }

  let quit = async (self: t) => {
    let _ = await File.open_(self.filepath)
    let destroyCompleted = Log.on(self.channels.log, log =>
      switch log {
      | Log.Others("State.destroy: Connection released, destruction complete") => true
      | _ => false
      }
    )

    switch await executeCommand("agda-mode.quit") {
    | None => ()
    | Some(Ok(_)) => ()
    | Some(Error(error)) =>
      let (header, body) = Connection.Error.toString(error)
      raise(Failure(header ++ "\n" ++ body))
    }

    await destroyCompleted
  }

  // The extension runs from its webpack bundle while the tests import `lib/js`, so
  // `Registry` and `Registry__Connection` here are not the ones the extension uses.
  // Resetting them from a test does nothing to the live connection, which every
  // earlier test leaves behind with a user still attached, and a connection with
  // another user is not terminated when this test's state quits. Only commands
  // reach the live registry, so the connection is reset through them:
  //   - restart shuts the live connection down, whoever still uses it, and loads
  //     the open file on a new one
  //   - quitting that file's state releases the new connection's only user, which
  //     terminates it
  let resetLiveConnection = async () => {
    // a file without holes, so loading it does not edit the document
    let _ = await File.open_(Path.asset("InputMethod.agda"))
    let _ = await executeCommand("agda-mode.restart")
    let _ = await executeCommand("agda-mode.quit")
  }

  let case = async (self, ~cursor, ~payload) => {
    let editor = await File.open_(self.filepath)

    // set cursor and insert the target for case splitting
    let succeed = await Editor.Text.insert(self.state.document, cursor, payload)
    if !succeed {
      raise(Failure("Failed to insert text"))
    }
    Editor.Cursor.set(editor, cursor)

    // The `agda-mode.load` command will be issued after `agda-mode.case` is executed
    // listen to the `agda-mode.load` command to know when the whole case split process is done
    let (promise, resolve, _) = Util.Promise_.pending()
    let destructor = self.state.channels.commandHandled->Chan.on(command => {
      switch command {
      | Command.Load => resolve()
      | _ => ()
      }
    })

    switch await executeCommand("agda-mode.case") {
    | None => raise(Failure("Cannot case split " ++ self.filepath))
    | Some(Ok(state)) =>
      // wait for the `agda-mode.load` command to be handled
      await promise
      // stop listening to commands
      destructor()

      // update the context with the new state
      self.state = state
    | Some(Error(error)) =>
      let (header, body) = Connection.Error.toString(error)
      raise(Failure(header ++ "\n" ++ body))
    }
  }

  let execute = async (self, command) => {
    let (promise, resolve, _) = Util.Promise_.pending()
    let destructor = self.state.channels.commandHandled->Chan.on(handledCommand => {
      if handledCommand == command {
        resolve()
      }
    })

    // should be registered in the extension
    if Command.names->Array.some(((registeredCommand, _)) => registeredCommand == command) {
      ()
    } else {
      raise(Failure("Command " ++ Command.toString(command) ++ " is not registered"))
    }

    switch await executeCommand("agda-mode." ++ Command.toKeybinding(command)) {
    | None =>
      raise(
        Failure("Cannot execute command " ++ Command.toString(command) ++ " in " ++ self.filepath),
      )
    | Some(Ok(state)) =>
      // wait for the  command to be handled
      await promise
      // stop listening to commands
      destructor()

      // update the context with the new state
      self.state = state
    | Some(Error(error)) =>
      let (header, body) = Connection.Error.toString(error)
      raise(Failure(header ++ "\n" ++ body))
    }
  }

  let execute = async (self, command, ~cursor=?, ~payload=?) => {
    let editor = await File.open_(self.filepath)
    // set the cursor and insert the payload
    switch cursor {
    | None => ()
    | Some(cursor) =>
      switch payload {
      | None => ()
      | Some(payload) =>
        let _ = await Editor.Text.insert(self.state.document, cursor, payload)
      }
      Editor.Cursor.set(editor, cursor)
    }
    // execute the command
    await execute(self, command)
  }

  let nextGoal = execute(_, NextGoal)
  let previousGoal = execute(_, PreviousGoal)
}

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

// helper function for filtering out Highlighting & RunningInfo related responses
let filteredResponse = response =>
  switch response {
  // highlightings
  | Response.ClearRunningInfo => false
  | ClearHighlighting => false
  | HighlightingInfoIndirect(_) => false
  | HighlightingInfoDirect(_) => false
  | CompleteHighlightingAndMakePromptReappear => false
  // status & running info
  | Status(_, _, _) => false
  | RunningInfo(_, _, _) => false
  | _ => true
  }

// Agda 2.9+ appends highlighting annotations to `agda2-info-action`; older
// versions do not. Tests that compare whole responses drop them, so the same
// expectation holds on every supported Agda version.
let withoutAnnotations = response =>
  switch response {
  | Response.DisplayInfo(info, _annotations) => Response.DisplayInfo(info, [])
  | other => other
  }

// for mocking an Agda or Language Server executable with version and path
module Candidate = {
  module Agda = {
    // given a version and the desired name of the executable, create a mock Agda executable and returns the path
    let mock = async (~version, ~name) => {
      // creates a executable with nodejs in temp directory
      let (fileName, content) = if OS.onUnix {
        (name, "#!/bin/sh\necho 'Agda version " ++ version ++ "'\nexit 0")
      } else {
        (name ++ ".bat", "@echo Agda version " ++ version)
      }

      // Create file in temp directory to avoid permission issues
      let tempFile = switch Connection__URI.parse(
        NodeJs.Path.join([NodeJs.Os.tmpdir(), fileName]),
      ) {
      | FileURI(_, path) => VSCode.Uri.fsPath(path)
      }

      // Use Node.js file writing for executable creation (tests only)
      try {
        NodeJs.Fs.writeFileSync(tempFile, NodeJs.Buffer.fromString(content))

        // chmod +x for Unix systems
        if OS.onUnix {
          switch await NodeJs.Fs.chmod(tempFile, ~mode=0o755) {
          | exception Js.Exn.Error(obj) =>
            let errorMsg = Js.Exn.message(obj)->Option.getOr("unknown chmod error")
            raise(Failure("Cannot chmod mock executable at " ++ tempFile ++ ": " ++ errorMsg))
          | _ => ()
          }
          tempFile
        } else {
          await WindowsLauncher.wrap(tempFile)
        }
      } catch {
      | Js.Exn.Error(obj) =>
        let errorMsg = Js.Exn.message(obj)->Option.getOr("unknown error")
        let detailedError =
          "Got error when trying to construct a mock for Agda:\n" ++
          "  - Target file: " ++
          tempFile ++
          "\n" ++
          "  - Platform: " ++
          (OS.onUnix ? "Unix" : "Windows") ++
          "\n" ++
          "  - Temp directory: " ++
          NodeJs.Os.tmpdir() ++
          "\n" ++
          "  - Error: " ++
          errorMsg ++
          "\n" ++
          "  - Content length: " ++
          string_of_int(String.length(content)) ++
          "\n" ++
          "  - Content: " ++
          content
        raise(Failure(detailedError))
      | _ =>
        let detailedError =
          "Got error when trying to construct a mock for Agda:\n" ++
          "  - Target file: " ++
          tempFile ++
          "\n" ++
          "  - Platform: " ++
          (OS.onUnix ? "Unix" : "Windows") ++
          "\n" ++
          "  - Temp directory: " ++
          NodeJs.Os.tmpdir() ++
          "\n" ++
          "  - Error: unknown error type\n" ++
          "  - Content: " ++
          content
        raise(Failure(detailedError))
      }
    }

    let destroy = async target => {
      let path = target
      try {
        NodeJs.Fs.unlinkSync(path)
        // on Windows the launcher `.exe` has its `.bat` next to it
        if !OS.onUnix {
          NodeJs.Fs.unlinkSync(String.slice(path, ~start=0, ~end=String.length(path) - 4) ++ ".bat")
        }
      } catch {
      | Js.Exn.Error(obj) =>
        // Don't raise an error for cleanup failures, just log warning
        Js.Console.warn(
          "Warning: Cannot delete mock Agda executable: " ++
          Js.Exn.message(obj)->Option.getOr("unknown error"),
        )
      | _ => // Ignore other cleanup failures to prevent test failures
        ()
      }
    }
  }

  module ALS = {
    // given ALS and Agda versions and the desired name of the executable, create a mock ALS executable and returns the path
    let mock = async (~alsVersion, ~agdaVersion, ~name) => {
      // creates a executable with nodejs in temp directory
      let output = "Agda v" ++ agdaVersion ++ " Language Server v" ++ alsVersion
      let (fileName, content) = if OS.onUnix {
        (name, "#!/bin/sh\necho '" ++ output ++ "'\nexit 0")
      } else {
        (name ++ ".bat", "@echo " ++ output)
      }

      // Create file in temp directory to avoid permission issues
      let tempFile = switch Connection__URI.parse(
        NodeJs.Path.join([NodeJs.Os.tmpdir(), fileName]),
      ) {
      | FileURI(_, path) => VSCode.Uri.fsPath(path)
      }

      // Use Node.js file writing for executable creation (tests only)
      try {
        NodeJs.Fs.writeFileSync(tempFile, NodeJs.Buffer.fromString(content))

        // chmod +x for Unix systems
        if OS.onUnix {
          switch await NodeJs.Fs.chmod(tempFile, ~mode=0o755) {
          | exception Js.Exn.Error(obj) =>
            let errorMsg = Js.Exn.message(obj)->Option.getOr("unknown chmod error")
            raise(Failure("Cannot chmod mock ALS executable at " ++ tempFile ++ ": " ++ errorMsg))
          | _ => ()
          }
        }
        tempFile
      } catch {
      | Js.Exn.Error(obj) =>
        let errorMsg = Js.Exn.message(obj)->Option.getOr("unknown error")
        let detailedError =
          "Got error when trying to construct a mock for ALS:\n" ++
          "  - Target file: " ++
          tempFile ++
          "\n" ++
          "  - Platform: " ++
          (OS.onUnix ? "Unix" : "Windows") ++
          "\n" ++
          "  - Temp directory: " ++
          NodeJs.Os.tmpdir() ++
          "\n" ++
          "  - Error: " ++
          errorMsg ++
          "\n" ++
          "  - Content length: " ++
          string_of_int(String.length(content)) ++ " characters"
        raise(Failure(detailedError))
      | _ => raise(Failure("Got error when trying to construct a mock for ALS: unknown error"))
      }
    }

    let destroy = async target => {
      let path = target
      try {
        NodeJs.Fs.unlinkSync(path)
      } catch {
      | Js.Exn.Error(obj) =>
        // Don't raise an error for cleanup failures, just log warning
        Js.Console.warn(
          "Warning: Cannot delete mock ALS executable: " ++
          Js.Exn.message(obj)->Option.getOr("unknown error"),
        )
      | _ => // Ignore other cleanup failures to prevent test failures
        ()
      }
    }
  }
}

module TestFS = {
  let withDeleteFailureFor: string => unit => unit = %raw(`function(failedFsPath) {
    const fsModule = require("../../src/FS.bs.js");
    const originalDeleteRecursive = fsModule.deleteRecursive;
    fsModule.deleteRecursive = function(uri) {
      if (uri && uri.fsPath === failedFsPath) {
        return Promise.resolve({ TAG: 1, _0: "mock delete failure" });
      }
      return originalDeleteRecursive(uri);
    };
    return function() {
      fsModule.deleteRecursive = originalDeleteRecursive;
    };
  }`)
}
