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
    awaitingEnd: false,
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

// a goal as ALS sends it, and the item it decodes to
let goalJSON = `{"tag":"Unlabeled","contents":[[{"tag":"Text","contents":["?0 : N",[]]}],"?0 : N",null]}`
let goal = Item.Unlabeled(
  RichText.RichText([RichText.Inline.Text("?0 : N", [])]),
  Some("?0 : N"),
  None,
)

// sends one response, and compares what reached the handler and what was dropped
let check = async (response, ~handled, ~dropped=[]) => {
  let actual = await run(
    `{"tag":"CmdRes","contents":null}`,
    [response, `{"tag":"ResponseEnd"}`],
  )
  Assert.deepStrictEqual(
    actual,
    (
      Ok(),
      Array.concat(handled, [Response.CompleteHighlightingAndMakePromptReappear]),
      dropped->Array.map(JSON.parseExn(_)),
    ),
  )
}

let displayInfo = (tag, contents) =>
  `{"tag":"ResponseDisplayInfo","contents":{"tag":"${tag}","contents":${contents}}}`

describe("Messages from ALS v12 and older", () => {
  let plain = (text): Message.t => {text, annotations: []}

  Async.it("should decode DisplayInfoError", async () => {
    await check(
      displayInfo("DisplayInfoError", `"an error"`),
      ~handled=[Response.DisplayInfo(Error("an error"), [])],
    )
  })

  Async.it("should decode DisplayInfoAllGoalsWarnings", async () => {
    await check(
      displayInfo(
        "DisplayInfoAllGoalsWarnings",
        `["*All Goals*",[${goalJSON}],[],["warning 1","warning 2"],["an error"]]`,
      ),
      ~handled=[
        Response.DisplayInfo(
          AllGoalsWarningsALS(
            "*All Goals*",
            [goal],
            [],
            [plain("warning 1"), plain("warning 2")],
            [plain("an error")],
          ),
          [],
        ),
      ],
    )
  })

  Async.it("should decode DisplayInfoCompilationOk", async () => {
    await check(
      displayInfo("DisplayInfoCompilationOk", `[["a warning"],["an error"]]`),
      ~handled=[
        Response.DisplayInfo(CompilationOkALS([plain("a warning")], [plain("an error")]), []),
      ],
    )
  })

  Async.it("should decode ResponseRunningInfo", async () => {
    await check(
      `{"tag":"ResponseRunningInfo","contents":[1,"Checking A"]}`,
      ~handled=[Response.RunningInfo(1, "Checking A", [])],
    )
  })
})

describe("Messages with annotations from ALS", () => {
  let annotation: Token.t<Token.agdaOffset> = {
    start: 0,
    end: 1,
    aspects: [],
    isTokenBased: false,
    note: None,
    source: None,
    url: None,
  }

  // a warning whose name links to its documentation
  let warningJSON = `["-W[no]UnreachableClauses",[[6,24,[],null,"https://agda.readthedocs.io/"]]]`
  let warning: Message.t = {
    text: "-W[no]UnreachableClauses",
    annotations: [{...annotation, start: 6, end: 24, url: Some("https://agda.readthedocs.io/")}],
  }

  // an error with a name that links to its definition; agda-mode does not know the second aspect
  let errorJSON = `["N is wrong",[[0,1,["datatype","fromthefuture"],["/a/Q.agda",22],null]]]`
  let error: Message.t = {
    text: "N is wrong",
    annotations: [
      {...annotation, aspects: [Datatype], source: Some((Parser.Filepath.make("/a/Q.agda"), 22))},
    ],
  }

  Async.it("should decode DisplayInfoError", async () => {
    await check(
      displayInfo("DisplayInfoError", errorJSON),
      ~handled=[Response.DisplayInfo(Error(error.text), error.annotations)],
    )
  })

  Async.it("should decode DisplayInfoAllGoalsWarnings", async () => {
    await check(
      displayInfo(
        "DisplayInfoAllGoalsWarnings",
        `["*All Goals*",[${goalJSON}],[],[${warningJSON}],[${errorJSON}]]`,
      ),
      ~handled=[
        Response.DisplayInfo(
          AllGoalsWarningsALS("*All Goals*", [goal], [], [warning], [error]),
          [],
        ),
      ],
    )
  })

  Async.it("should decode DisplayInfoCompilationOk", async () => {
    await check(
      displayInfo("DisplayInfoCompilationOk", `[[${warningJSON}],[${errorJSON}]]`),
      ~handled=[Response.DisplayInfo(CompilationOkALS([warning], [error]), [])],
    )
  })

  Async.it("should decode ResponseRunningInfo", async () => {
    await check(
      `{"tag":"ResponseRunningInfo","contents":[1,["N",[[0,1,["datatype"],["/a/Q.agda",22],null]]]]}`,
      ~handled=[Response.RunningInfo(1, "N", error.annotations)],
    )
  })
})

describe("An item that fails to decode", () => {
  let plain = (text): Message.t => {text, annotations: []}
  let placeholder = "This item could not be read from the Agda Language Server."
  let malformed = `{"tag":"FromTheFuture","contents":1}`

  Async.it("should not drop the goals and the other warnings", async () => {
    await check(
      displayInfo(
        "DisplayInfoAllGoalsWarnings",
        `["*All Goals*",[${goalJSON}],[],["warning 1",${malformed},"warning 3"],["an error"]]`,
      ),
      ~handled=[
        Response.DisplayInfo(
          AllGoalsWarningsALS(
            "*All Goals*",
            [goal],
            [],
            [plain("warning 1"), plain(placeholder), plain("warning 3")],
            [plain("an error")],
          ),
          [],
        ),
      ],
      ~dropped=[malformed],
    )
  })

  Async.it("should not drop the other goals", async () => {
    await check(
      displayInfo(
        "DisplayInfoAllGoalsWarnings",
        `["*All Goals*",[${malformed},${goalJSON}],[],["a warning"],[]]`,
      ),
      ~handled=[
        Response.DisplayInfo(
          AllGoalsWarningsALS(
            "*All Goals*",
            [Item.plainText(placeholder), goal],
            [],
            [plain("a warning")],
            [],
          ),
          [],
        ),
      ],
      ~dropped=[malformed],
    )
  })

  Async.it("should not drop the rest of DisplayInfoGeneric", async () => {
    await check(
      displayInfo("DisplayInfoGeneric", `["Context",[${goalJSON},${malformed}]]`),
      ~handled=[
        Response.DisplayInfo(Generic("Context", [goal, Item.plainText(placeholder)]), []),
      ],
      ~dropped=[malformed],
    )
  })

  Async.it("should not drop the rest of DisplayInfoCompilationOk", async () => {
    await check(
      displayInfo("DisplayInfoCompilationOk", `[["a warning"],[${malformed},"error 2"]]`),
      ~handled=[
        Response.DisplayInfo(
          CompilationOkALS([plain("a warning")], [plain(placeholder), plain("error 2")]),
          [],
        ),
      ],
      ~dropped=[malformed],
    )
  })
})

// A fake `LanguageClient` that records the contents of every command sent, and replies to
// the nth command with the nth of `replies`. It gives no response by itself: the test
// passes them to `respond`.
let makeRecordingLanguageClient: (
  array<JSON.t>,
  array<string>,
) => (Binding.LanguageClient.t, JSON.t => unit) = %raw(`function (replies, sent) {
  let callback = undefined
  const client = {
    start: function () { return Promise.resolve() },
    onRequest: function (_id, cb) {
      callback = cb
      return { dispose: function () { callback = undefined } }
    },
    sendRequest: function (_id, data) {
      sent.push(data.contents)
      return Promise.resolve(replies[sent.length - 1])
    },
  }
  return [client, response => { callback(response) }]
}`)

describe("Connection__Endpoint__ALS.abort", () => {
  Async.it("should send the abort only while a request awaits its ResponseEnd", async () => {
    module ALS = Connection__Endpoint__ALS
    let accepted = JSON.parseExn(`{"tag":"CmdRes","contents":null}`)
    let refused = JSON.parseExn(
      `{"tag":"CmdRes","contents":{"tag":"CmdErrCannotParseCommand","contents":"x"}}`,
    )
    let sent = []
    // the replies to R1, to the abort during it, and to R2
    let (client, respond) = makeRecordingLanguageClient([accepted, accepted, refused], sent)
    let conn: ALS.t = {
      client: makeFakeLSPConnection(client),
      agdaVersion: "2.8.0",
      alsVersion: Some("12"),
      method: Connection__Transport.ViaPipe("mock-als-path", []),
      awaitingEnd: false,
    }
    let send = request => ALS.sendRequest(conn, request, async _ => (), _ => ())

    let before = ALS.abort(conn, "A")
    let first = send("R1")
    let during = ALS.abort(conn, "B")
    respond(JSON.parseExn(`{"tag":"ResponseEnd"}`))
    // before the request has settled
    let afterEnd = ALS.abort(conn, "C")
    let firstResult = await first
    let secondResult = await send("R2")
    let afterFailure = ALS.abort(conn, "D")

    Assert.deepStrictEqual(
      ([before, during, afterEnd, afterFailure], firstResult, secondResult, sent),
      (
        [false, true, false, false],
        Ok(),
        Error(Connection__Error.CommWithALS.SendCommand(CannotParseCommand("x"))),
        ["R1", "B", "R2"],
      ),
    )
  })
})
