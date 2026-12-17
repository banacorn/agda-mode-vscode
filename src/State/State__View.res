module Core = Connection__Core

module type Panel = {
  let get: State.t => WebviewPanel.t
  // restore panel content after the corresponding editor was activated
  let restore: State.t => unit
  // display stuff
  let display: (State.t, View.Header.t, View.Body.t) => promise<unit>
  let displayInAppendMode: (State.t, View.Header.t, View.Body.t) => promise<unit>
  let displayOutOfGoalError: State.t => promise<unit>
  let displayConnectionError: (State.t, Connection__Error.t) => promise<unit>
  let displayConnectionStatus: (State.t, option<Core.t>) => promise<unit>
  // whether Agda displays implicit and irrelevant arguments
  let setArgumentVisibility: (State.t, bool, bool) => promise<unit>
  // Input Method
  let updateIM: (State.t, View.EventToView.InputMethod.t) => promise<unit>
  let updatePromptIM: (State.t, string) => promise<unit>
  // Prompt
  let prompt: (State.t, View.Header.t, View.Prompt.t, string => promise<unit>) => promise<unit>
  let interruptPrompt: State.t => promise<unit>
  // Style
  let setFontSize: (State.t, string) => promise<unit>
  // CSS for the `agda-aspect-*` classes
  let setTokenStyles: (State.t, string) => promise<unit>
}

module Panel: Panel = {
  let get = (state: State.t) => Singleton.Panel.make(state.extensionUri)

  let sendEvent = (state: State.t, event: View.EventToView.t) => {
    state.panelCache->State.ViewCache.cacheEvent(event)
    state->get->WebviewPanel.sendEvent(event)
  }
  let sendRequest = (state: State.t, request: View.Request.t, callback) => {
    state.panelCache->State.ViewCache.cacheRequest(request, callback)
    state->get->WebviewPanel.sendRequest(request, callback)
  }

  let restore = (state: State.t) => State.ViewCache.restore(state.panelCache, state->get)

  // display stuff
  let display = (state: State.t, header, body) => sendEvent(state, Display(header, body))
  let displayInAppendMode = (state, header, body) => sendEvent(state, Append(header, body))

  let displayOutOfGoalError = state =>
    display(state, Error("Out of goal"), [Item.plainText("Please place the cursor in a goal")])

  let displayConnectionError = (state, error) => {
    let (header, body) = Core.Error.toString(error)
    display(state, Error(header), [Item.plainText(body)])
  }

  // display connection status
  let displayConnectionStatus = (state, connection) => {
    let string = switch connection {
    | Some(conn) => Core.toString(conn)
    | None => "No connection"
    }
    sendEvent(state, SetConnectionStatus(string))
  }

  // tell the panel which arguments Agda displays
  let setArgumentVisibility = (state, implicit, irrelevant) =>
    sendEvent(state, SetArgumentVisibility(implicit, irrelevant))

  // update the Input Method
  let updateIM = (state, event) => sendEvent(state, InputMethod(event))
  let updatePromptIM = (state, content) => sendEvent(state, PromptIMUpdate(content))

  let setFontSize = (state, fontSize) => sendEvent(state, ConfigurationChange(fontSize))
  let setTokenStyles = (state, css) => sendEvent(state, SetTokenStyles(css))

  // Header + Prompt
  let prompt = (
    state: State.t,
    header,
    prompt,
    callbackOnPromptSuccess: string => promise<unit>,
  ): promise<unit> => {
    // focus on the panel before prompting
    State.Context.setPrompt(true)

    // send request to view
    sendRequest(state, Prompt(header, prompt), async response =>
      switch response {
      | PromptSuccess(result) =>
        let _ = await callbackOnPromptSuccess(result)
        State.Context.setPrompt(false)
        // put the focus back to the editor after prompting
        Editor.focus(state.document)
        // prompt success, clear the cached prompt
        State.ViewCache.clearPrompt(state.panelCache)
      | PromptInterrupted =>
        State.Context.setPrompt(false)
        // put the focus back to the editor after prompting
        Editor.focus(state.document)
        // prompt interrupted, clear the cached prompt
        State.ViewCache.clearPrompt(state.panelCache)
        // restore the previously cached view
        State.ViewCache.restore(state.panelCache, state->get)
      }
    )
  }

  let interruptPrompt = async state => {
    await sendEvent(state, PromptInterrupt)
    State.Context.setPrompt(false)
    // put the focus back to the editor after prompting
    Editor.focus(state.document)
    // prompt interrupted, clear the cached prompt
    State.ViewCache.clearPrompt(state.panelCache)
    // restore the previously cached view
    State.ViewCache.restore(state.panelCache, state->get)
  }
}

module type DebugBuffer = {
  // lifecycle of the singleton
  let make: State.t => WebviewPanel.t
  let exists: unit => bool
  let destroy: unit => unit
  // all of the following methods will not have any effect if the singleton does not exist
  // let reveal: state => promise<unit>
  let display: array<(int, string, array<Token.t<Token.agdaOffset>>)> => promise<unit>
  let displayInAppendMode: array<(int, string, array<Token.t<Token.agdaOffset>>)> => promise<unit>
  let reveal: State.t => promise<unit>
  // restore panel content after the corresponding editor was activated
  let restore: State.t => promise<unit>
  // CSS for the `agda-aspect-*` classes
  let setTokenStyles: string => promise<unit>
}

module DebugBuffer: DebugBuffer = {
  let make = (state: State.t) => Singleton.DebugBuffer.make(state.extensionUri)
  let exists = () => Singleton.DebugBuffer.get()->Option.isSome
  let destroy = Singleton.DebugBuffer.destroy

  let sendEvent = (event: View.EventToView.t) =>
    Singleton.DebugBuffer.get()->Option.mapOr(Promise.resolve(), x =>
      x->WebviewPanel.sendEvent(event)
    )

  let render = msgs =>
    msgs->Array.flatMap(((_, msg, annotations)) =>
      Highlighting__PanelAnnotation.applyToText(msg, annotations)
    )

  let display = msgs => {
    let header = View.Header.Plain("Agda Debug Buffer")
    sendEvent(Display(header, render(msgs)))
  }
  let displayInAppendMode = msgs => {
    let header = View.Header.Plain("Agda Debug Buffer")
    sendEvent(Append(header, render(msgs)))
  }

  let setTokenStyles = css => sendEvent(SetTokenStyles(css))

  // the panel's token styles, then the running-info log
  let restore = async (state: State.t) => {
    switch state.panelCache.tokenStyles {
    | Some(css) => await setTokenStyles(css)
    | None => ()
    }
    await display(state.runningInfoLog)
  }

  let reveal = (state: State.t) =>
    Singleton.DebugBuffer.get()->Option.mapOr(Promise.resolve(), debugBuffer => {
      WebviewPanel.reveal(debugBuffer)
      restore(state)
    })
}
