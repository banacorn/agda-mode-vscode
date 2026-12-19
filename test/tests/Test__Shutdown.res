open Mocha
open Test__Util

// What happens to requests and documents when the connection closes under them.
//
//   AGDA_TEST_GLOB="Test__Shutdown*.js" npm test

// A native Agda connection that passes what is written to it to `onWrite`, and whose
// process exits after `Cmd_exit`.
let makeConnection: (string => unit) => Connection.t = %raw(`(onWrite) => {
  const { EventEmitter } = require("eventemitter3");
  let exit;
  const promiseOnExit = new Promise(resolve => { exit = resolve });
  return {
    TAG: "Agda",
    _0: {
      process: {
        chan: { removeAllListeners: () => {} },
        status: { TAG: "Created", _0: {
          process: {
            stdin: { on: () => {}, write: buffer => {
              const text = buffer.toString();
              onWrite(text);
              // a process exits in a later macrotask, never in the one it is asked in
              if (text.includes("Cmd_exit")) setImmediate(() => exit({ TAG: "OnExit", _0: 0 }));
              return true } },
            kill: () => true },
          promiseOnExit } } },
      chan: new EventEmitter(),
      awaitingPrompt: false, encountedFirstPrompt: true, version: "2.8.0", path: "mock" },
    _1: "mock", _2: "2.8.0" } }`)

let chanOf: Connection.t => Chan.t<
  result<Parser.Incr.Gen.t<Response.Prioritized.t>, Connection__Error.CommWithAgda.t>,
> = %raw(`c => c._0.chan`)

let makeState = async (id, asset, memento) => {
  let editor = await File.open_(Path.asset(asset))
  State.make(
    id,
    Mock.Platform.makeBasic(),
    {
      State.inputMethod: Chan.make(),
      responseHandled: Chan.make(),
      commandHandled: Chan.make(),
      log: Chan.make(),
    },
    Path.globalStorageUri,
    Path.extensionUri,
    memento,
    editor,
    None,
  )
}

@val external setImmediate: (unit => unit) => unit = "setImmediate"

// the commands among what was written to Agda
let commands = writes =>
  writes->Array.filterMap(write =>
    write
    ->String.match(%re("/Cmd_\w+/"))
    ->Option.flatMap(matched => matched->Array.get(0)->Option.flatMap(x => x))
  )

let send = (state, request) => State__Connection.sendRequest(state, _ => Promise.resolve(), request)

// resolves once a request of the document is logged, by when it is in the queue
let queued = (state: State.t) =>
  Log.on(state.channels.log, log =>
    switch log {
    | RequestSent(_) => true
    | _ => false
    }
  )

// a promise that calls `onAwait` when it is awaited
let thenable: (promise<unit>, unit => unit) => promise<unit> = %raw(`(promise, onAwait) => ({
  then: (resolve, reject) => { onAwait(); return promise.then(resolve, reject) },
})`)

// calls `answer` in a microtask after the next write to the connection, instead of `onWrite`
let answerOnWrite: (Connection.t, unit => unit) => unit = %raw(`(connection, answer) => {
  const stdin = connection._0.process.status._0.process.stdin;
  const write = stdin.write;
  stdin.write = () => {
    stdin.write = write;
    Promise.resolve().then(() => answer());
    return true;
  };
}`)

// a connection that answers every request with a prompt, and what is written to it
let makeAnsweringConnection = () => {
  let writes = []
  let connection = ref(None)
  let made = makeConnection(write => {
    writes->Array.push(write)
    Promise.resolve()
    ->Promise.thenResolve(_ =>
      connection.contents->Option.forEach(c => chanOf(c)->Chan.emit(Ok(Parser.Incr.Gen.Stop)))
    )
    ->ignore
  })
  connection := Some(made)
  (made, writes)
}

describe("Shutdown", () => {
  Async.it("a closed document sends nothing more to Agda", async () => {
    let result = await FakePanel.withInstalled(async _ => {
      let state = await makeState("closed", "Abort.agda", Memento.make(None))
      let (connection, writes) = makeAnsweringConnection()
      let _ = await Registry__Connection.acquire("other", async () => Ok(connection))
      let _ = await State.destroy(state, false)
      await send(state, ShowConstraints(AsIs))
      let sent = commands(writes)
      let users = Registry__Connection.inspect().userCount
      await Registry__Connection.shutdown()
      (sent, users)
    })
    Assert.deepStrictEqual(result, ([], 1))
  })

  Async.it("a document closed while its request waits sends nothing to Agda", async () => {
    let result = await FakePanel.withInstalled(async _ => {
      // while Agda is still starting
      let state = await makeState("closed-connecting", "Abort.agda", Memento.make(None))
      let (connection, writes) = makeAnsweringConnection()
      let (connected, connect, _) = Util.Promise_.pending()
      let other = Registry__Connection.acquire("other", () => connected)
      let request = send(state, Load)
      let _ = await State.destroy(state, false)
      connect(Ok(connection))
      let _ = await other
      await request
      let sentAfterConnecting = commands(writes)
      await Registry__Connection.shutdown()

      // behind a request of another document
      let state = await makeState("closed-queued", "Abort.agda", Memento.make(None))
      let (connection, writes) = makeAnsweringConnection()
      let _ = await Registry__Connection.acquire("other", async () => Ok(connection))
      let (gate, openGate, _) = Util.Promise_.pending()
      let running = Registry__Connection.execute("other", async _ => Ok(await gate))
      let requestQueued = queued(state)
      let request = send(state, Load)
      await requestQueued
      let _ = await State.destroy(state, false)
      openGate()
      let _ = await running
      await request
      let sentAfterQueue = commands(writes)
      await Registry__Connection.shutdown()

      (sentAfterConnecting, sentAfterQueue)
    })
    Assert.deepStrictEqual(result, ([], []))
  })

  Async.it("closing the connection ends its running and queued requests", async () => {
    await FakePanel.withInstalled(async _ => {
      let loading = await makeState("loading", "Abort.agda", Memento.make(None))
      let waiting = await makeState("waiting", "AbortOther.agda", Memento.make(None))
      let idle = await makeState("idle", "AbortOther.agda", Memento.make(None))
      let settled = []
      let settle = name => settled->Array.push(name)

      // closes a connection on which `start` runs a request and `waiting` queues one, once
      // the request is written to Agda or calls its argument
      let closeDuring = async (start: (Connection.t, unit => unit) => unit) => {
        let (started, resolveStarted, _) = Util.Promise_.pending()
        let connection = makeConnection(_ => resolveStarted())
        let _ = await Registry__Connection.acquire("other", async () => Ok(connection))
        start(connection, resolveStarted)
        await started
        let requestQueued = queued(waiting)
        send(waiting, ShowConstraints(AsIs))->Promise.thenResolve(_ => settle("waiting"))->ignore
        await requestQueued
        await Registry__Connection.shutdown()
      }
      await closeDuring((_, _) =>
        send(loading, Load)->Promise.thenResolve(_ => settle("loading"))->ignore
      )
      let display = (state: State.t) => state.panelCache.display
      let message = Some((
        View.Header.Error("Agda was interrupted"),
        [Item.plainText("Load the file again before working on its goals.")],
      ))
      Assert.deepStrictEqual(
        (
          settled->Array.toSorted(String.compare),
          [loading, waiting, idle]->Array.map(state => (state.needsLoadAfterAbort, display(state))),
        ),
        (["loading", "waiting"], [(true, message), (true, message), (false, None)]),
      )

      // a request for cached highlighting does not go through `State__Connection`
      let editor = await File.open_(Path.asset("Lib.agda"))
      await closeDuring((_, _) =>
        CachedHighlighting.request(editor, Chan.make())
        ->Promise.thenResolve(_ => settle("cached"))
        ->ignore
      )
      Registry.remove(editor->VSCode.TextEditor.document)
      Assert.deepStrictEqual(
        settled->Array.toSorted(String.compare),
        ["cached", "loading", "waiting", "waiting"],
      )

      // a Load that has not reached Agda, as it waits for an earlier load or for its save
      let saving = await makeState("saving", "Abort.agda", Memento.make(None))
      let (earlier, finishEarlier, _) = Util.Promise_.pending()
      await closeDuring((_, started) => {
        saving.loadQueue = thenable(earlier, started)
        send(saving, Load)->Promise.thenResolve(_ => settle("saving"))->ignore
      })
      Assert.deepStrictEqual(
        (settled->Array.toSorted(String.compare), saving.needsLoadAfterAbort),
        (["cached", "loading", "saving", "waiting", "waiting", "waiting"], true),
      )
      finishEarlier()

      // a Load that Agda has answered, but whose responses are still being handled
      let answered = await makeState("answered", "Abort.agda", Memento.make(None))
      let (gate, openGate, _) = Util.Promise_.pending()
      let (handled, resolveHandled, _) = Util.Promise_.pending()
      await closeDuring((connection, started) => {
        State__Connection.sendRequest(
          answered,
          async response =>
            switch response {
            | CompleteHighlightingAndMakePromptReappear =>
              started()
              await gate
              resolveHandled()
            | _ => ()
            },
          Load,
        )
        ->Promise.thenResolve(_ => settle("answered"))
        ->ignore
        answerOnWrite(connection, () => {
          chanOf(connection)->Chan.emit(
            Ok(Parser.Incr.Gen.Yield(Response.Prioritized.Last(1, InteractionPoints([0])))),
          )
          chanOf(connection)->Chan.emit(Ok(Parser.Incr.Gen.Stop))
        })
      })
      Assert.deepStrictEqual(
        settled->Array.toSorted(String.compare),
        ["answered", "cached", "loading", "saving", "waiting", "waiting", "waiting", "waiting"],
      )
      openGate()
      await handled
      // the next response would be handled in the microtasks after this one
      await Promise.make((resolve, _) => setImmediate(resolve))
      Assert.deepStrictEqual(answered.needsLoadAfterAbort, true)

      // a new Agda serves both documents, but no goal command until a load
      let (connection, writes) = makeAnsweringConnection()
      let _ = await Registry__Connection.acquire("other", async () => Ok(connection))
      await send(loading, Give({index: 0, indexString: "0", start: 0, end: 0}))
      await send(loading, Load)
      await send(waiting, ShowConstraints(AsIs))
      let sent = commands(writes)
      await Registry__Connection.shutdown()
      Assert.deepStrictEqual(sent, ["Cmd_load", "Cmd_constraints"])
    })
  })

  Async.it("switching during a load keeps asking to load the file again", async () => {
    let newPath = await Candidate.Agda.mock(~version="2.8.0", ~name="agda-shutdown-switch")
    let display = await FakePanel.withInstalled(async _ => {
      let state = await makeState("switching", "Abort.agda", Memento.make(None))
      let (written, resolveWritten, _) = Util.Promise_.pending()
      let connection = makeConnection(_ => resolveWritten())
      let _ = await Registry__Connection.acquire("other", async () => Ok(connection))
      send(state, Load)->ignore
      await written
      await Connection__Switch.switchAgdaVersion(state, newPath)
      state.panelCache.display
    })
    await Candidate.Agda.destroy(newPath)
    Assert.deepStrictEqual(
      display,
      Some((
        View.Header.Success("Switched to Agda v2.8.0"),
        [Item.plainText("Load the file again before working on its goals.")],
      )),
    )
  })

  Async.it("switching prefers the new Agda before closing the old one", async () => {
    let newPath = await AgdaMode.commandExists("agda")
    let preferred = await FakePanel.withInstalled(async _ => {
      let memento = Memento.make(None)
      await Memento.PreferredCandidate.set(memento, Some("/old/agda"))
      let state = await makeState("switching", "Abort.agda", memento)
      let preferred = ref(None)
      let connection = makeConnection(write =>
        if write->String.includes("Cmd_exit") {
          preferred := Memento.PreferredCandidate.get(memento)
        }
      )
      let _ = await Registry__Connection.acquire("other", async () => Ok(connection))
      await Connection__Switch.switchAgdaVersion(state, newPath)
      preferred.contents
    })
    Assert.deepStrictEqual(preferred, Some(newPath))
  })
})
