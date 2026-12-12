open Mocha

module LSP = Connection__Protocol__LSP
module Binding = Connection__Protocol__LSP__Binding

// A fake `LanguageClient` that plays back a command for `sendRequest`. When the
// command is sent, it passes each of `responses` to the callback registered with
// `onRequest`, in order, then replies with `reply`.
let makeFakeLanguageClient: (JSON.t, array<JSON.t>) => Binding.LanguageClient.t = %raw(`function (reply, responses) {
  let callback = undefined
  return {
    start: function () { return Promise.resolve() },
    onRequest: function (_id, cb) {
      callback = cb
      return { dispose: function () { callback = undefined } }
    },
    sendRequest: function (_id, _data) {
      for (const response of responses) {
        if (callback !== undefined) callback(response)
      }
      return Promise.resolve(reply)
    },
  }
}`)

// `LSP.t` is opaque outside its module, but its runtime shape is this record.
// The same cast as in Test__Connection__Protocol__LSP.res.
let makeFakeLSPConnection: Binding.LanguageClient.t => LSP.t = %raw(`function (client) {
  return {
    client: client,
    id: "agda",
    name: "Agda Language Server",
    method: undefined,
    errorChan: undefined,
    notificationChan: undefined,
  }
}`)

// Sends a command over the fake client, and returns the result of `sendRequest`
// with every response that reached the handler, and every response passed to `onDrop`.
let run = async (reply, responses) => {
  let conn: Connection__Endpoint__ALS.t = {
    client: makeFakeLSPConnection(
      makeFakeLanguageClient(JSON.parseExn(reply), responses->Array.map(JSON.parseExn(_))),
    ),
    agdaVersion: "2.8.0",
    alsVersion: Some("6"),
    method: Connection__Transport.ViaPipe("mock-als-path", []),
  }
  let handled = []
  let dropped = []
  let result = await Connection__Endpoint__ALS.sendRequest(
    conn,
    "cmd",
    async response => handled->Array.push(response),
    json => dropped->Array.push(json),
  )
  (result, handled, dropped)
}

describe("Connection__Endpoint__ALS.sendRequest", () => {
  Async.it("should skip a response with an unknown tag", async () => {
    let actual = await run(
      `{"tag":"CmdRes","contents":null}`,
      [
        `{"tag":"ResponseFromTheFuture","contents":1}`,
        `{"tag":"ResponseDisplayInfo","contents":{"tag":"DisplayInfoFromTheFuture","contents":1}}`,
        `{"tag":"ResponseRunningInfo","contents":[1,"x"]}`,
        `{"tag":"ResponseEnd"}`,
      ],
    )
    Assert.deepStrictEqual(
      actual,
      (Ok(), [Response.RunningInfo(1, "x", []), Response.CompleteHighlightingAndMakePromptReappear], []),
    )
  })

  Async.it("should accept a command reply with an unknown tag", async () => {
    let actual = await run(
      `{"tag":"CmdResFromTheFuture","contents":1}`,
      [`{"tag":"ResponseRunningInfo","contents":[1,"x"]}`, `{"tag":"ResponseEnd"}`],
    )
    Assert.deepStrictEqual(
      actual,
      (Ok(), [Response.RunningInfo(1, "x", []), Response.CompleteHighlightingAndMakePromptReappear], []),
    )
  })

  Async.it("should drop an undecodable response and continue", async () => {
    let actual = await run(
      `{"tag":"CmdRes","contents":null}`,
      [
        `{"tag":"ResponseStatus","contents":"malformed"}`,
        `{"tag":"ResponseRunningInfo","contents":[1,"x"]}`,
        `{"tag":"ResponseEnd"}`,
      ],
    )
    Assert.deepStrictEqual(
      actual,
      (
        Ok(),
        [Response.RunningInfo(1, "x", []), Response.CompleteHighlightingAndMakePromptReappear],
        [JSON.parseExn(`{"tag":"ResponseStatus","contents":"malformed"}`)],
      ),
    )
  })
})
