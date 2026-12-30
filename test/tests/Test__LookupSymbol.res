open Mocha
open Test__Util

describe("agda-mode.lookup-symbol through the symbol prompt", () => {
  // the headers the panel shows after `symbol` is typed in the prompt
  let headersAfterTyping = async symbol => {
    let editor = await File.open_(Path.asset("Lib.agda"))
    // the prompt only opens when nothing is selected
    Editor.Cursor.set(editor, VSCode.Position.make(0, 0))
    let channels = {
      State.inputMethod: Chan.make(),
      responseHandled: Chan.make(),
      commandHandled: Chan.make(),
      log: Chan.make(),
    }
    let state = State.make(
      "test-id",
      Mock.Platform.makeBasic(),
      channels,
      Path.globalStorageUri,
      Path.extensionUri,
      Memento.make(None),
      editor,
      None,
    )
    await FakePanel.withInstalled(async panel => {
      // the prompt is already waiting for a response when this call returns
      let command = state->State__Command.dispatchCommand(LookupSymbol)
      panel->FakePanel.send(View.ResponseOrEventFromView.encode(Response(PromptSuccess(symbol))))
      await command
      panel
      ->FakePanel.events
      ->Array.filterMap(event =>
        switch event {
        | Display(header, _) => Some(header)
        | _ => None
        }
      )
    })
  }

  Async.it("should name the typed symbol when it has input sequences", async () => {
    Assert.deepStrictEqual(
      await headersAfterTyping("→"),
      [View.Header.Success("6 Input Sequences Found for \"→\"")],
    )
  })

  Async.it("should name the typed symbol when it has no input sequences", async () => {
    Assert.deepStrictEqual(
      await headersAfterTyping("zzz"),
      [View.Header.Warning("No Input Sequences Found for \"zzz\"")],
    )
  })
})
