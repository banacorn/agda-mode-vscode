open Mocha
open Test__Util

// Abort (gaps.md #1): `C-c C-x C-a` sends `Cmd_abort` straight to Agda, outside the
// request queue, so it reaches a busy Agda at once.
//
// The tests load a file whose type checking never ends: the definitions appended by
// `appendLoop` make Agda unfold `loop zero` forever. Only an abort can end that load.
//
//   AGDA_TEST_GLOB="Test__Abort*.js" npm test

// a definition Agda checks forever, by unfolding `loop zero` without end
let loopBlock = "\n{-# TERMINATING #-}\nloop : ℕ → ℕ\nloop n = loop n\n\ndiverge : loop zero ≡ zero\ndiverge = refl\n"

// the end of the document, measured on the document itself, so CRLF line breaks count
let endOf = document =>
  document->VSCode.TextDocument.positionAt(Editor.Text.getAll(document)->String.length)

// appends `text` to the document and returns the range it now occupies
let append = async (document, text) => {
  let start = endOf(document)
  let succeeded = await Editor.Text.insert(document, start, text)
  Assert.deepStrictEqual(succeeded, true)
  VSCode.Range.make(start, endOf(document))
}

let remove = async (document, range) => {
  let succeeded = await Editor.Text.delete(document, range)
  Assert.deepStrictEqual(succeeded, true)
}

let appendLoop = (ctx: AgdaMode.t) => append(ctx.state.document, loopBlock)
let removeLoop = (ctx: AgdaMode.t, range) => remove(ctx.state.document, range)

// the command bound to `C-c C-x C-a` in package.json, if any
let abortChord = async () => {
  let packageJson = await File.read(Path.toAbsolute("../../../../package.json"))
  let getString = (obj, field) =>
    obj->Js.Dict.get(field)->Option.flatMap(value => value->Js.Json.decodeString)
  packageJson
  ->Js.Json.parseExn
  ->Js.Json.decodeObject
  ->Option.flatMap(obj => obj->Js.Dict.get("contributes"))
  ->Option.flatMap(contributes => contributes->Js.Json.decodeObject)
  ->Option.flatMap(obj => obj->Js.Dict.get("keybindings"))
  ->Option.flatMap(keybindings => keybindings->Js.Json.decodeArray)
  ->Option.getOr([])
  ->Array.filterMap(keybinding => keybinding->Js.Json.decodeObject)
  ->Array.find(keybinding => keybinding->getString("key") == Some("ctrl+c ctrl+x ctrl+a"))
  ->Option.flatMap(keybinding => keybinding->getString("command"))
}

// the state whose middlewares a test pushed onto, so `afterEach` can pop it if the test failed
let pushedOnto: ref<option<State.t>> = ref(None)

// Loads `ctx`'s file, which never finishes type checking, and presses the Abort chord in
// `abortFrom` once Agda is type-checking. Returns the responses of the load, in order.
//
// The chord is pressed from this chain, not from a response handler: a handler runs as the
// owner of the request in flight, where an abort that wrongly went through the request
// queue would bypass it and still pass.
let loadAndAbort = async (ctx: AgdaMode.t, ~abortFrom=ctx.filepath) => {
  let command = await abortChord()
  Assert.deepStrictEqual(command, Some("agda-mode.abort"))
  let command = command->Option.getOr("agda-mode.abort")

  let recorded = []
  let (running, resolveRunning, _) = Util.Promise_.pending()
  ctx.state.middlewares
  ->Array.push(handler => async response => {
    recorded->Array.push(Response.toString(response))
    switch response {
    | Response.RunningInfo(_, _, _) => resolveRunning("running")
    | _ => ()
    }
    await handler(response)
  })
  ->ignore
  pushedOnto := Some(ctx.state)

  // reading package.json opened it in the editor
  let _ = await File.open_(ctx.filepath)
  let (loaded, resolveLoaded, _) = Util.Promise_.pending()
  let disposeLoaded = ctx.channels.commandHandled->Chan.on(handled =>
    if handled == Command.Load {
      resolveLoaded("finished")
    }
  )
  let loadCommand = executeCommand("agda-mode.load")
  // a load that ends, or fails, before type checking starts would never be aborted
  let started = await Promise.race([
    running,
    loaded,
    loadCommand
    ->Promise.thenResolve(_ => "finished")
    ->Promise.catch(_ => Promise.resolve("finished")),
  ])
  if started != "running" {
    disposeLoaded()
  }
  Assert.deepStrictEqual(started, "running")

  let _ = await File.open_(abortFrom)
  let _ = await executeCommand(command)
  let _ = await loaded
  disposeLoaded()

  ctx.state.middlewares->Array.pop->ignore
  pushedOnto := None
  recorded
}

describe("Abort", () => {
  let fixtures = [Path.asset("Abort.agda"), Path.asset("AbortOther.agda")]
  let contents = ref([])
  Async.beforeEach(async () => {
    let read = []
    for i in 0 to Array.length(fixtures) - 1 {
      read->Array.push(await File.read(fixtures->Array.getUnsafe(i)))->ignore
    }
    contents := read
  })

  // Agda is shared by every test file: whatever this test left running, end it
  Async.afterEach(async () => {
    pushedOnto.contents->Option.forEach(state => state.middlewares->Array.pop->ignore)
    pushedOnto := None
    for i in 0 to Array.length(fixtures) - 1 {
      let fixture = fixtures->Array.getUnsafe(i)
      await File.write(fixture, contents.contents->Array.getUnsafe(i))
      // a state whose load never settled can never load again
      let _ = await File.open_(fixture)
      let _ = await executeCommand("agda-mode.quit")
    }
    await AgdaMode.resetLiveConnection()
  })

  Async.it("should interrupt a load that never ends, and keep the same Agda process", async () => {
    let ctx = await AgdaMode.makeAndLoad("Abort.agda")
    let loop = await appendLoop(ctx)
    let responses = await loadAndAbort(ctx)
    let header = ctx.state.panelCache.display->Option.map(((header, _)) => header)

    await removeLoop(ctx, loop)
    let flows = []
    let disposeLog = ctx.channels.log->Chan.on(log =>
      switch log {
      | Log.Connection(Log.Connection.ActivationFlow(flow)) => flows->Array.push(flow)
      | _ => ()
      }
    )
    await AgdaMode.execute(ctx, Command.Load)
    disposeLog()

    Assert.deepStrictEqual(
      (responses->Array.sliceToEnd(~start=Array.length(responses) - 3), header, flows),
      (
        [
          Response.toString(DoneAborting),
          Response.toString(Status(false, false, false)),
          Response.toString(CompleteHighlightingAndMakePromptReappear),
        ],
        Some(View.Header.Plain("Aborted")),
        [
          Log.Connection.ActivationFlow.ActivationStarted,
          ExistingConnectionReused,
          ActivationSucceeded,
        ],
      ),
    )
  })

  Async.it("should be able to load again after a Restart in another document cut its load off", async () => {
    let ctx = await AgdaMode.makeAndLoad("Abort.agda")
    let _ = await AgdaMode.makeAndLoad("AbortOther.agda")
    let loop = await appendLoop(ctx)
    let (running, resolveRunning, _) = Util.Promise_.pending()
    ctx.state.middlewares
    ->Array.push(handler => async response => {
      switch response {
      | Response.RunningInfo(_, _, _) => resolveRunning("running")
      | _ => ()
      }
      await handler(response)
    })
    ->ignore
    pushedOnto := Some(ctx.state)
    let _ = await File.open_(ctx.filepath)
    let load = executeCommand("agda-mode.load")
    let started = await Promise.race([running, load->Promise.thenResolve(_ => "finished")])
    Assert.deepStrictEqual(started, "running")
    let _ = await File.open_("AbortOther.agda"->Path.asset)
    let _ = await executeCommand("agda-mode.restart")
    let _ = await load
    let header = ctx.state.panelCache.display->Option.map(((header, _)) => header)
    ctx.state.middlewares->Array.pop->ignore
    pushedOnto := None
    await removeLoop(ctx, loop)
    await AgdaMode.execute(ctx, Command.Load)
    await AgdaMode.execute(ctx, Command.Give, ~cursor=VSCode.Position.make(9, 9))
    let line = ctx.state.document->VSCode.TextDocument.lineAt(9)->VSCode.TextLine.text
    Assert.deepStrictEqual((header, line), (Some(View.Header.Error("Agda was interrupted")), "one = zero"))
  })

  // After an abort Agda has forgotten its goals, and before the next goal command it
  // silently loads the file again from disk, whose goals need not be the ones on screen
  Async.it("should refuse goal commands only in the aborted document, until it loads again", async () => {
    let lineOf = (ctx: AgdaMode.t, line) =>
      ctx.state.document->VSCode.TextDocument.lineAt(line)->VSCode.TextLine.text
    let header = (ctx: AgdaMode.t) =>
      ctx.state.panelCache.display->Option.map(((header, _)) => header)
    let giveAt = (ctx, line, column) =>
      AgdaMode.execute(ctx, Command.Give, ~cursor=VSCode.Position.make(line, column))

    let other = await AgdaMode.makeAndLoad("AbortOther.agda")
    let ctx = await AgdaMode.makeAndLoad("Abort.agda")
    let loop = await appendLoop(ctx)
    // Abort is pressed in the other document while this one loads
    let _ = await loadAndAbort(ctx, ~abortFrom=other.filepath)
    // the file on disk no longer diverges
    await removeLoop(ctx, loop)
    let _ = await VSCode.TextDocument.save(ctx.state.document)

    // the document that pressed Abort works before any load of its own
    await giveAt(other, 7, 11)
    let three = lineOf(other, 7)
    // and a load of it does not lift the refusal of the aborted document
    await AgdaMode.execute(other, Command.Load)

    await giveAt(ctx, 9, 9)
    let refused = (lineOf(ctx, 9), header(ctx))

    // a load that fails does not lift it either
    let bad = await append(ctx.state.document, "\nbad : ℕ\nbad = Set\n")
    await AgdaMode.execute(ctx, Command.Load)
    await giveAt(ctx, 12, 9)
    let refusedAfterFailedLoad = (lineOf(ctx, 12), header(ctx))

    // a load that succeeds does
    await remove(ctx.state.document, bad)
    await AgdaMode.execute(ctx, Command.Load)
    await giveAt(ctx, 12, 9)

    let interrupted = Some(View.Header.Error("Agda was interrupted"))
    Assert.deepStrictEqual(
      (three, refused, refusedAfterFailedLoad, lineOf(ctx, 12)),
      (
        "three = zero",
        ("one = {! zero !}", interrupted),
        ("two = {! suc zero !}", interrupted),
        "two = suc zero",
      ),
    )
  })
})

// A native Agda endpoint whose process passes what is written to it to `onWrite`, and
// whose responses are whatever the test emits on `chan`
let makeEndpoint: (
  string => unit,
  Chan.t<result<Parser.Incr.Gen.t<Response.Prioritized.t>, Connection__Error.CommWithAgda.t>>,
) => Connection__Endpoint__Agda.t = %raw(`(onWrite, chan) => ({
  process: {
    chan: { removeAllListeners: () => {} },
    status: {
      TAG: "Created",
      _0: {
        process: {
          stdin: { on: () => {}, write: buffer => { onWrite(buffer.toString()); return true } },
          kill: () => true,
        },
        promiseOnExit: Promise.resolve({ TAG: "OnExit", _0: 0 }),
      },
    },
  },
  chan: chan,
  awaitingPrompt: false,
  encountedFirstPrompt: true,
  version: "2.8.0",
  path: "mock",
})`)

// An ALS endpoint that pushes the contents of every command sent onto `sent` and accepts
// it, and whose responses are whatever the test passes to the returned function
let makeALSEndpoint: array<string> => (
  Connection__Endpoint__ALS.t,
  JSON.t => unit,
) = %raw(`sent => {
  let callback = undefined
  const client = {
    start: () => Promise.resolve(),
    onRequest: (_id, cb) => {
      callback = cb
      return { dispose: () => { callback = undefined } }
    },
    sendRequest: (_id, data) => {
      sent.push(data.contents)
      return Promise.resolve({ tag: "CmdRes", contents: null })
    },
  }
  const endpoint = {
    client: { client, id: "agda", name: "Agda Language Server" },
    agdaVersion: "2.8.0",
    alsVersion: "12",
    awaitingEnd: false,
  }
  return [endpoint, response => { callback(response) }]
}`)

describe("Abort helpers", () => {
  Async.it("should abort a running request on ALS, but not on its WASM build", async () => {
    module ALS = Connection__Endpoint__ALS
    let sent = []
    let (endpoint, respond) = makeALSEndpoint(sent)
    let info: Connection.alsVersionInfo = {
      agdaVersion: "2.8.0",
      alsVersion: Some("12"),
      lspOptions: None,
    }
    let als = Connection.ALS(endpoint, "mock", info)
    // an abort never touches the loader
    let wasm = Connection.ALSWASM(endpoint, %raw(`{}`), "mock", info)
    let handled = []
    let send = request =>
      ALS.sendRequest(endpoint, request, async response => handled->Array.push(response), _ => ())
    let end = JSON.parseExn(`{"tag":"ResponseEnd"}`)

    let idle = Connection.abort(als, "/abort.agda")
    let first = send("R1")
    let running = Connection.abort(als, "/abort.agda")
    respond(JSON.parseExn(`{"tag":"ResponseDoneAborting"}`))
    respond(JSON.parseExn(`{"tag":"ResponseStatus","contents":[false,false,false]}`))
    respond(end)
    let firstResult = await first
    let handledByFirst = handled->Array.copy

    let second = send("R2")
    let runningOnWASM = Connection.abort(wasm, "/abort.agda")
    respond(end)
    let _ = await second

    Assert.deepStrictEqual(
      ([idle, running, runningOnWASM], firstResult, handledByFirst, sent),
      (
        [Connection.Idle, Sent, Unsupported],
        Ok(),
        [
          Response.DoneAborting,
          Status(false, false, false),
          CompleteHighlightingAndMakePromptReappear,
        ],
        ["R1", "IOTCM \"/abort.agda\" None Indirect Cmd_abort", "R2"],
      ),
    )
  })

  Async.it("awaitingPrompt follows the prompt", async () => {
    module Agda = Connection__Endpoint__Agda
    let writes = []
    let chan = Chan.make()
    let conn = makeEndpoint(write => writes->Array.push(write), chan)
    let results = []

    results->Array.push(Agda.abort(conn, "A"))
    let first = Agda.sendRequest(conn, "R1", _ => Promise.resolve())
    results->Array.push(Agda.abort(conn, "B"))
    chan->Chan.emit(Ok(Parser.Incr.Gen.Stop))
    let _ = await first
    results->Array.push(Agda.abort(conn, "C"))

    let second = Agda.sendRequest(conn, "R2", _ => Promise.resolve())
    results->Array.push(Agda.abort(conn, "D"))
    chan->Chan.emit(Error(Connection__Error.CommWithAgda.ErrorFromAgda("x")))
    let _ = await second
    results->Array.push(Agda.abort(conn, "E"))

    Assert.deepStrictEqual(
      (results, writes),
      (
        [false, true, false, true, false],
        ["R1", "B", "R2", "D"]->Array.map(payload => payload ++ NodeJs.Os.eol),
      ),
    )
  })

  Async.it("should refuse a goal request queued before DoneAborting arrived", async () => {
    let editor = await File.open_(Path.asset("Abort.agda"))
    let document = editor->VSCode.TextEditor.document
    let channels = {
      State.inputMethod: Chan.make(),
      responseHandled: Chan.make(),
      commandHandled: Chan.make(),
      log: Chan.make(),
    }
    let state = State.make(
      "abort-test",
      Mock.Platform.makeBasic(),
      channels,
      Path.globalStorageUri,
      Path.extensionUri,
      Memento.make(None),
      editor,
      None,
    )
    let text = Editor.Text.getAll(document)
    let start = text->String.indexOf("{! zero !}")
    let goal: Goal.t = {index: 0, indexString: "0", start, end: start + String.length("{! zero !}")}

    let writes = await FakePanel.withInstalled(async _ => {
      let chan = Chan.make()
      let writes = []
      let (firstWritten, resolveFirstWritten, _) = Util.Promise_.pending()
      let endpoint = makeEndpoint(write => {
        writes->Array.push(write)
        resolveFirstWritten()
        // a Give written by mistake still gets its prompt, so the test ends either way
        if write->String.includes("Cmd_give") {
          Promise.resolve()
          ->Promise.thenResolve(_ => chan->Chan.emit(Ok(Parser.Incr.Gen.Stop)))
          ->ignore
        }
      }, chan)
      await Registry__Connection.shutdown()
      let _ = await Registry__Connection.acquire("mock", async () => Ok(
        Connection.Agda(endpoint, "mock", "2.8.0"),
      ))

      let running = State__Connection.sendRequest(state, _ => Promise.resolve(), ShowConstraints(AsIs))
      await firstWritten
      // the Give is in the queue once it is logged as sent, before DoneAborting arrives
      let giveQueued = Log.on(state.channels.log, log =>
        switch log {
        | RequestSent(Give(_)) => true
        | _ => false
        }
      )
      let give = State__Connection.sendRequest(state, _ => Promise.resolve(), Give(goal))
      await giveQueued
      chan->Chan.emit(Ok(Parser.Incr.Gen.Yield(Response.Prioritized.NonLast(DoneAborting))))
      chan->Chan.emit(Ok(Parser.Incr.Gen.Stop))
      await running
      await give
      // without what the shutdown writes
      let writesBeforeShutdown = writes->Array.copy
      await Registry__Connection.shutdown()
      writesBeforeShutdown
    })

    Assert.deepStrictEqual(
      writes->Array.filterMap(write =>
        write
        ->String.match(%re("/Cmd_\w+/"))
        ->Option.flatMap(matched => matched->Array.get(0)->Option.flatMap(x => x))
      ),
      ["Cmd_constraints"],
    )
  })

  Async.it("usesGoals", async () => {
    let goal: Goal.t = {index: 0, indexString: "0", start: 0, end: 0}
    let requests: array<Request.t> = [
      Load,
      Compile,
      LoadHighlightingInfo,
      ToggleDisplayOfImplicitArguments,
      ToggleDisplayOfIrrelevantArguments,
      SetDisplayOfImplicitArguments(true),
      SetDisplayOfIrrelevantArguments(true),
      ShowConstraints(AsIs),
      SolveConstraints(AsIs, goal),
      SolveConstraintsGlobal(AsIs),
      ShowGoals(AsIs),
      SearchAbout(AsIs, "x"),
      Give(goal),
      GiveForce(goal),
      Refine(goal),
      RefinePatternLambda(goal),
      ElaborateAndGive(AsIs, "x", goal),
      Auto(AsIs, goal),
      AutoAll(AsIs),
      Case(goal),
      HelperFunctionType(AsIs, "x", goal),
      InferType(AsIs, "x", goal),
      InferTypeGlobal(AsIs, "x"),
      Context(AsIs, goal),
      GoalType(AsIs, goal),
      GoalTypeAndContext(AsIs, goal),
      GoalTypeContextAndInferredType(AsIs, "x", goal),
      GoalTypeContextAndCheckedType(AsIs, "x", goal),
      ModuleContents(AsIs, "x", goal),
      ModuleContentsGlobal(AsIs, "x"),
      ComputeNormalForm(DefaultCompute, "x", goal),
      ComputeNormalFormGlobal(DefaultCompute, "x"),
      WhyInScope("x", goal),
      WhyInScopeGlobal("x"),
      Highlight(0, 0, 0),
    ]
    Assert.deepStrictEqual(
      requests->Array.map(request => (Request.toString(request), Request.usesGoals(request))),
      [
        ("Load", false),
        ("Compile", false),
        ("LoadHighlightingInfo", false),
        ("ToggleDisplayOfImplicitArguments", false),
        ("ToggleDisplayOfIrrelevantArguments", false),
        ("SetDisplayOfImplicitArguments", false),
        ("SetDisplayOfIrrelevantArguments", false),
        ("ShowConstraints", false),
        ("SolveConstraints", true),
        ("SolveConstraintsGlobal", true),
        ("ShowGoals", false),
        ("SearchAbout", false),
        ("Give", true),
        ("GiveForce", true),
        ("Refine", true),
        ("RefinePatternLambda", true),
        ("ElaborateAndGive", true),
        ("Auto", true),
        ("AutoAll", true),
        ("Case", true),
        ("HelperFunctionType", true),
        ("InferType", true),
        ("InferTypeGlobal", false),
        ("Context", true),
        ("GoalType", true),
        ("GoalTypeAndContext", true),
        ("GoalTypeContextAndInferredType", true),
        ("GoalTypeContextAndCheckedType", true),
        ("ModuleContents", true),
        ("ModuleContentsGlobal", false),
        ("ComputeNormalForm", true),
        ("ComputeNormalFormGlobal", false),
        ("WhyInScope", true),
        ("WhyInScopeGlobal", false),
        ("Highlight", true),
      ],
    )
  })

  Async.it("updateNeedsLoad", async () => {
    let goal: Goal.t = {index: 0, indexString: "0", start: 0, end: 0}
    // (whether the request was aborted, the flag) after `responses`, from `needsLoad`
    let run = (request, responses, needsLoad) =>
      responses->Array.reduce((false, needsLoad), ((aborted, needsLoad), response) =>
        State__Connection.updateNeedsLoad(request, ~aborted, response, needsLoad)
      )
    Assert.deepStrictEqual(
      [
        // the interaction points of an interrupted load, handled after DoneAborting
        run(Request.Load, [Response.DoneAborting, InteractionPoints([0])], false),
        run(Load, [InteractionPoints([0])], true),
        run(Compile, [InteractionPoints([0])], true),
        run(Give(goal), [InteractionPoints([0])], true),
        // an interrupted goal request flags its document too
        run(Give(goal), [DoneAborting], false),
      ],
      [(true, true), (false, false), (false, false), (false, true), (true, true)],
    )
  })
})
