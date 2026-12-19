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

// the commands among what was written to Agda
let commands = writes =>
  writes->Array.filterMap(write =>
    write
    ->String.match(%re("/Cmd_\w+/"))
    ->Option.flatMap(matched => matched->Array.get(0)->Option.flatMap(x => x))
  )

let send = (state, request) => State__Connection.sendRequest(state, _ => Promise.resolve(), request)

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
})
