open Mocha
open Test__Util

let makeState = () => {
  let channels = {
    State.inputMethod: Chan.make(),
    responseHandled: Chan.make(),
    commandHandled: Chan.make(),
    log: Chan.make(),
  }
  State.make(
    "test-id",
    Mock.Platform.makeBasic(),
    channels,
    Path.globalStorageUri,
    Path.extensionUri,
    Memento.make(None),
    %raw(`{ document: { fileName: "test.agda" } }`),
    None,
  )
}

// the events the panel gets for a response
let eventsOf = response =>
  FakePanel.withInstalled(async panel => {
    await State__Response.handle(makeState(), _ => Promise.resolve(), response)
    panel->FakePanel.events
  })

let text = (s, classNames) => RichText.Inline.Text(s, classNames)

let annotation: Token.t<Token.agdaOffset> = {
  start: 0,
  end: 0,
  aspects: [],
  isTokenBased: false,
  note: None,
  source: None,
  url: None,
}

// a warning whose name links to its documentation
let warning: Message.t = {
  text: "warning: -W[no]UnreachableClauses",
  annotations: [{...annotation, start: 15, end: 33, url: Some("https://agda.readthedocs.io/")}],
}
let warningItem = Item.Labeled(
  "Warning",
  "warning",
  RichText.RichText([
    text("warning: -W[no]", []),
    RichText.Inline.Link(
      Link.Url("https://agda.readthedocs.io/"),
      [text("UnreachableClauses", [])],
      [],
    ),
  ]),
  Some("warning: -W[no]UnreachableClauses"),
  None,
)

// an error with a name that links to its definition
let definingFile = Parser.Filepath.make("/a/Q.agda")
let error: Message.t = {
  text: "N is wrong",
  annotations: [{...annotation, end: 1, aspects: [Datatype], source: Some((definingFile, 22))}],
}
let errorItem = Item.Labeled(
  "Error",
  "error",
  RichText.RichText([
    RichText.Inline.Link(
      Link.Definition(Parser.Filepath.toString(definingFile), 22),
      [text("N", ["agda-aspect-datatype"])],
      [],
    ),
    text(" is wrong", []),
  ]),
  Some("N is wrong"),
  None,
)

describe("Annotated warnings and errors from ALS", () => {
  Async.it("should have links in All Goals", async () => {
    let events = await eventsOf(
      DisplayInfo(AllGoalsWarningsALS("*All Goals*", [], [], [warning], [error]), []),
    )
    Assert.deepStrictEqual(
      events,
      [View.EventToView.Display(Plain("*All Goals*"), [errorItem, warningItem])],
    )
  })

  Async.it("should have links in the compilation result", async () => {
    let events = await eventsOf(DisplayInfo(CompilationOkALS([warning], [error]), []))
    Assert.deepStrictEqual(
      events,
      [
        View.EventToView.Display(
          Success("Compilation result"),
          [Item.plainText("The module was successfully compiled."), errorItem, warningItem],
        ),
      ],
    )
  })
})
