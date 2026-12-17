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

describe("Argument visibility", () => {
  Async.it("should send the panel the flags of every status", async () => {
    let events = await FakePanel.withInstalled(async panel => {
      let handle = State__Response.handle(makeState(), _ => Promise.resolve(), ...)
      await handle(Status(false, true, false))
      await handle(Status(false, true, true))
      // what Agda sends at the end of a load, also of one that fails
      await handle(Status(false, false, false))
      panel->FakePanel.events
    })

    Assert.deepStrictEqual(
      events,
      [
        View.EventToView.SetArgumentVisibility(true, false),
        SetArgumentVisibility(true, true),
        SetArgumentVisibility(false, false),
      ],
    )
  })
})
