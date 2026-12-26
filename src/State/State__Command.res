open Command

// Agda counts columns in code points, VS Code in UTF-16 code units,
// so walk the line's text to find where each column falls
let toVSCodePosition = (document, position: Common.AgdaPosition.t) => {
  let line = position.line - 1
  let text = if line >= 0 && line < document->VSCode.TextDocument.lineCount {
    document->VSCode.TextDocument.lineAt(line)->VSCode.TextLine.text
  } else {
    ""
  }
  let rec character = (offset, codePoints) =>
    if codePoints <= 0 {
      offset
    } else {
      switch text->String.codePointAt(offset) {
      | Some(codePoint) => character(offset + (codePoint > 0xFFFF ? 2 : 1), codePoints - 1)
      // past the end of the line
      | None => offset + codePoints
      }
    }
  VSCode.Position.make(line, character(0, position.col - 1))
}

// shows the file a link points to: in the editor that already shows it, or
// else opened in column One. `None` when it cannot be opened.
let showFile = async (state: State.t, fileName): option<VSCode.TextEditor.t> => {
  let path = Parser.filepath(fileName)
  // compare files by their real paths, so that a symlink and its target are the same file
  let target = FS.realpath(path)
  // skip documents of other schemes with the same path, e.g. the `git:` original of a diff editor
  let isTarget = document =>
    document->VSCode.TextDocument.uri->VSCode.Uri.scheme == "file" &&
      FS.realpath(Parser.filepath(document->VSCode.TextDocument.fileName)) == target

  let shownIn =
    VSCode.Window.visibleTextEditors->Array.find(editor =>
      isTarget(editor->VSCode.TextEditor.document)
    )
  let document = switch shownIn {
  | Some(editor) => Some(editor->VSCode.TextEditor.document)
  | None =>
    switch VSCode.Workspace.textDocuments->Array.find(isTarget) {
    | Some(document) => Some(document)
    | None =>
      try {
        Some(await VSCode.Workspace.openTextDocumentWithFileName(path))
      } catch {
      | _ => None
      }
    }
  }
  switch document {
  | None =>
    // e.g. the file has been moved or deleted since Agda reported the location
    state.channels.log->Chan.emit(Log.Others("JumpToTarget: cannot open " ++ fileName))
    VSCode.Window.showErrorMessage("Cannot open " ++ fileName, [])->Promise.done
    None
  | Some(document) =>
    let viewColumn =
      shownIn
      ->Option.flatMap(VSCode.TextEditor.viewColumn)
      ->Option.getOr(VSCode.ViewColumn.One)
    Some(
      await VSCode.Window.showTextDocumentWithShowOptions(
        document,
        Some(VSCode.TextDocumentShowOptions.make(~viewColumn, ())),
      ),
    )
  }
}

// from Editor Command to Tasks
let rec dispatchCommand = async (state: State.t, command): unit => {
  state.channels.log->Chan.emit(CommandDispatched(command))
  // to dispatch to another State, as `dispatchCommand` below is bound to `state`
  let dispatchCommandTo = dispatchCommand
  let dispatchCommand = dispatchCommand(state, ...)
  let commandHandled = () => {
    state.channels.log->Chan.emit(CommandHandled(command))
    state.channels.commandHandled->Chan.emit(command)
  }
  let sendAgdaRequest = async request => {
    await State__Connection.sendRequest(
      state,
      State__Response.handle(state, dispatchCommand, ...),
      request
    )
    commandHandled()
  }
  // Issue #77: highlighting sent during Give and Refine is skipped,
  // so ask Agda to highlight the filled text afterwards, like the Emacs mode does
  let sendRefineOrGiveRequest = async (
    ~handle=State__Response.handle(state, dispatchCommand, ...),
    request,
  ) => {
    state.filledRanges = []
    state.isInRefineOrGiveOperation = true
    await State__Connection.sendRequest(state, handle, request)
    state.isInRefineOrGiveOperation = false
    let filledRanges = state.filledRanges
    state.filledRanges = []
    let highlight = async ((index, start, lengthAfter)) => {
      let end_ = Editor.Text.getAll(state.document)->String.length - lengthAfter
      // Cmd_highlight also reports the interaction points, which it does not change;
      // handling them like after a Load would renumber the goals, so skip them
      let handle = State__Response.handle(state, dispatchCommand, ...)
      await State__Connection.sendRequest(
        state,
        response =>
          switch response {
          | InteractionPoints(_) => Promise.resolve()
          // workaround for an Agda bug, see Highlighting__AgdaStaleNameWorkaround
          | HighlightingInfoDirect(keepHighlighting, tokens, target) =>
            handle(
              HighlightingInfoDirect(
                keepHighlighting,
                Highlighting__AgdaStaleNameWorkaround.filter(tokens),
                target,
              ),
            )
          | _ => handle(response)
          },
        Highlight(index, start, end_),
      )
    }
    let _ = await filledRanges->Array.map(range => () => highlight(range))->Util.Promise_.oneByOne
    commandHandled()
  }
  let header = View.Header.Plain(Command.toString(command))
  switch command {
  | Load =>
    await State__View.DebugBuffer.restore(state)
    await State__View.Panel.display(state, Plain("Loading ..."), [])
    // Issue #26 - don't load the document in preview mode
    switch VSCode.Window.activeTextEditor {
    | Some(editor) if editor->VSCode.TextEditor.document === state.document =>
      // Issue #430 - pin the editor the user is in, instead of showing the
      // document again: that would open another editor in place of one with
      // no view column, such as a side of a diff
      let _ = await VSCode.Commands.executeCommand0("workbench.action.keepEditor")
    | _ =>
      let options = Some(VSCode.TextDocumentShowOptions.make(~preview=false, ()))
      let _ = await VSCode.Window.showTextDocumentWithShowOptions(state.document, options)
    }
    await sendAgdaRequest(Load)
  | Quit =>
    let _ = await State.destroy(state, true)
  | Restart =>
    // clear the RunningInfo log
    state.runningInfoLog = []
    await dispatchCommand(Load)
  | Abort =>
    // interrupts whatever Agda is running, whichever document it runs for
    switch Registry__Connection.abort(state.document->VSCode.TextDocument.fileName->Parser.filepath) {
    | Unsupported =>
      await State__View.Panel.display(
        state,
        Warning("Abort is not supported by the WASM build of the Agda Language Server"),
        [],
      )
    | Sent | Idle => ()
    }
    commandHandled()
  | Refresh =>
    State__View.Panel.restore(state)
    Goals.redecorate(state.goals)
    // re-decorate the editor with the new decorations
    Tokens.removeDecorations(state.tokens, state.editor)
    Tokens.applyDecorations(state.tokens, state.editor)
    await State__View.DebugBuffer.restore(state)
  | Compile => await sendAgdaRequest(Compile)
  | ToggleDisplayOfImplicitArguments => await sendAgdaRequest(ToggleDisplayOfImplicitArguments)
  | ToggleDisplayOfIrrelevantArguments => await sendAgdaRequest(ToggleDisplayOfIrrelevantArguments)
  | SetDisplayOfImplicitArguments(shown) =>
    await sendAgdaRequest(SetDisplayOfImplicitArguments(shown))
  | SetDisplayOfIrrelevantArguments(shown) =>
    await sendAgdaRequest(SetDisplayOfIrrelevantArguments(shown))
  | ShowConstraints(normalization) => await sendAgdaRequest(ShowConstraints(normalization))
  | SolveConstraints(normalization) =>
    switch state.goals->Goals.getGoalAtCursor(state.editor) {
    | None => await sendAgdaRequest(SolveConstraintsGlobal(normalization))
    | Some(goal) =>
      // Agda remaps the level of `Cmd_solveOne` (Simplified to AsIs, Instantiated to
      // Simplified), so send the level one step up to get the one the command names
      let normalization: Command.Normalization.t = switch normalization {
      | AsIs => Simplified
      | Simplified => Instantiated
      | other => other
      }
      await sendAgdaRequest(SolveConstraints(normalization, goal))
    }
  | ShowGoals(normalization) => await sendAgdaRequest(ShowGoals(normalization))
  | NextGoal =>
    state.goals->Goals.jumpToTheNextGoal(state.editor)
    state.channels.commandHandled->Chan.emit(NextGoal)
  | PreviousGoal =>
    state.goals->Goals.jumpToThePreviousGoal(state.editor)
    state.channels.commandHandled->Chan.emit(PreviousGoal)
  | SearchAbout(normalization) =>
    await State__View.Panel.prompt(
      state,
      header,
      {body: None, placeholder: Some("name:"), value: None},
      expr => sendAgdaRequest(SearchAbout(normalization, expr)),
    )
  | Give | GiveForce =>
    let makeRequest = goal => command == GiveForce ? Request.GiveForce(goal) : Give(goal)
    switch state.goals->Goals.getGoalAtCursor(state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) =>
      if Goal.getContent(goal, state.document) == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: None,
            placeholder: Some("expression to give:"),
            value: None,
          },
          async expr => {
            if expr != "" {
              // Inserting the prompted expression can change the goal's range.
              await state.goals->Goals.modify(state.document, goal.index, _ => expr)
              await state.goals->Goals.waitUntilNotBusy
            }
            switch Goals.getGoalByIndex(state.goals, goal.index) {
            | None => await State__View.Panel.displayOutOfGoalError(state)
            | Some(updatedGoal) => await sendRefineOrGiveRequest(makeRequest(updatedGoal))
            }
          },
        )
      } else {
        await sendRefineOrGiveRequest(makeRequest(goal))
      }
    }
  | Refine =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) =>
      await sendRefineOrGiveRequest(Refine(goal))
    }
  | RefinePatternLambda =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) =>
      await sendRefineOrGiveRequest(RefinePatternLambda(goal))
    }
  | ElaborateAndGive(normalization) => {
      let placeholder = Some("expression to elaborate and give:")
      switch Goals.getGoalAtCursor(state.goals, state.editor) {
      | None => await State__View.Panel.displayOutOfGoalError(state)
      | Some(goal) =>
        let expr = Goal.getContent(goal, state.document)
        if expr == "" {
          await State__View.Panel.prompt(
            state,
            header,
            {
              body: None,
              placeholder,
              value: None,
            },
            async expr =>
              if expr == "" {
                await sendAgdaRequest(ElaborateAndGive(normalization, expr, goal))
              } else {
                await state.goals->Goals.modify(state.document, goal.index, _ => expr)
                await sendAgdaRequest(ElaborateAndGive(normalization, expr, goal))
              },
          )
        } else {
          await sendAgdaRequest(ElaborateAndGive(normalization, expr, goal))
        }
      }
    }
  | Auto(normalization) =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None =>
      // Agda sends one `GiveAction` per solved goal, and the next one arrives before the
      // edits of the last one are done. VS Code rejects overlapping edits, so wait for them.
      let previousGive = ref(Promise.resolve())
      // Agda does not say how many goals it solved, so display the count after the last response,
      // unless Agda had something to display itself, such as an error
      let displayed = ref(false)
      let handle = (response: Response.t) =>
        switch response {
        | GiveAction(index, _) =>
          let previous = previousGive.contents
          let give = async () => {
            await previous
            // Agda before 2.9 gives the goals solved by an earlier run again
            if Goals.getGoalByIndex(state.goals, index)->Option.isSome {
              await State__Response.handle(state, dispatchCommand, response)
            }
          }
          previousGive := give()
          previousGive.contents
        | DisplayInfo(_) =>
          displayed := true
          State__Response.handle(state, dispatchCommand, response)
        | InteractionPoints(_) =>
          let handleAndDisplayCount = async () => {
            await State__Response.handle(state, dispatchCommand, response)
            // after an abort, keep what the panel says about it
            if !displayed.contents && !state.needsLoadAfterAbort {
              let size = Array.length(state.filledRanges)
              if size == 0 {
                await State__View.Panel.display(state, Error("No solutions found"), [])
              } else {
                await State__View.Panel.display(
                  state,
                  Success(string_of_int(size) ++ " goals solved"),
                  [],
                )
              }
            }
          }
          handleAndDisplayCount()
        | _ => State__Response.handle(state, dispatchCommand, response)
        }
      await sendRefineOrGiveRequest(~handle, AutoAll(normalization))
    | Some(goal) => await sendAgdaRequest(Auto(normalization, goal))
    }
  | Case =>
    let placeholder = Some("variable(s) to case split:")
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) =>
      // remember that this goal is being case-split
      // because the information of this goal will not be available when handling the `MakeCase` response
      Goals.markAsCaseSplited(state.goals, goal)
      if Goal.getContent(goal, state.document) == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: Some(
              "Please specify which variable(s) you wish to split, multiple variables are delimited by whitespaces",
            ),
            placeholder,
            value: None,
          },
          async expr => {
            if expr != "" {
              // Inserting the prompted expression can change the goal's range.
              await state.goals->Goals.modify(state.document, goal.index, _ => expr)
              await state.goals->Goals.waitUntilNotBusy
            }
            switch Goals.getGoalByIndex(state.goals, goal.index) {
            | None => await State__View.Panel.displayOutOfGoalError(state)
            | Some(updatedGoal) =>
              Goals.markAsCaseSplited(state.goals, updatedGoal)
              await sendAgdaRequest(Case(updatedGoal))
            }
          },
        )
      } else {
        await sendAgdaRequest(Case(goal))
      }
    }

  | HelperFunctionType(normalization) => {
      let placeholder = Some("expression:")
      switch Goals.getGoalAtCursor(state.goals, state.editor) {
      | None => await State__View.Panel.displayOutOfGoalError(state)
      | Some(goal) =>
        let expr = Goal.getContent(goal, state.document)
        if expr == "" {
          await State__View.Panel.prompt(
            state,
            header,
            {
              body: None,
              placeholder,
              value: None,
            },
            expr => sendAgdaRequest(HelperFunctionType(normalization, expr, goal)),
          )
        } else {
          await sendAgdaRequest(HelperFunctionType(normalization, expr, goal))
        }
      }
    }
  | InferType(normalization) =>
    let placeholder = Some("expression to infer:")
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None =>
      await State__View.Panel.prompt(
        state,
        header,
        {
          body: None,
          placeholder,
          value: None,
        },
        expr => sendAgdaRequest(InferTypeGlobal(normalization, expr)),
      )
    | Some(goal) =>
      let expr = Goal.getContent(goal, state.document)
      if expr == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: None,
            placeholder,
            value: None,
          },
          expr => sendAgdaRequest(InferType(normalization, expr, goal)),
        )
      } else {
        await sendAgdaRequest(InferType(normalization, expr, goal))
      }
    }
  | Context(normalization) =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) => await sendAgdaRequest(Context(normalization, goal))
    }
  | GoalType(normalization) =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) => await sendAgdaRequest(GoalType(normalization, goal))
    }
  | GoalTypeAndContext(normalization) =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) => await sendAgdaRequest(GoalTypeAndContext(normalization, goal))
    }
  | GoalTypeContextAndInferredType(normalization) =>
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) =>
      let expr = Goal.getContent(goal, state.document)
      if expr == "" {
        // fallback to `GoalTypeAndContext` when there's no payload
        await sendAgdaRequest(GoalTypeAndContext(normalization, goal))
      } else {
        await sendAgdaRequest(GoalTypeContextAndInferredType(normalization, expr, goal))
      }
    }
  | GoalTypeContextAndCheckedType(normalization) =>
    let placeholder = Some("expression to type:")
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None => await State__View.Panel.displayOutOfGoalError(state)
    | Some(goal) =>
      let expr = Goal.getContent(goal, state.document)
      if expr == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: None,
            placeholder,
            value: None,
          },
          expr => sendAgdaRequest(GoalTypeContextAndCheckedType(normalization, expr, goal)),
        )
      } else {
        await sendAgdaRequest(GoalTypeContextAndCheckedType(normalization, expr, goal))
      }
    }
  | ModuleContents(normalization) =>
    let placeholder = Some("module name:")
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None =>
      await State__View.Panel.prompt(
        state,
        header,
        {
          body: None,
          placeholder,
          value: None,
        },
        expr => sendAgdaRequest(ModuleContentsGlobal(normalization, expr)),
      )
    | Some(goal) =>
      let expr = Goal.getContent(goal, state.document)
      if expr == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: None,
            placeholder,
            value: None,
          },
          expr => sendAgdaRequest(ModuleContents(normalization, expr, goal)),
        )
      } else {
        await sendAgdaRequest(ModuleContents(normalization, expr, goal))
      }
    }
  | ComputeNormalForm(computeMode) =>
    let placeholder = Some("expression to normalize:")
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None =>
      await State__View.Panel.prompt(
        state,
        header,
        {
          body: None,
          placeholder,
          value: None,
        },
        expr => sendAgdaRequest(ComputeNormalFormGlobal(computeMode, expr)),
      )
    | Some(goal) =>
      let expr = Goal.getContent(goal, state.document)
      if expr == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: None,
            placeholder,
            value: None,
          },
          expr => sendAgdaRequest(ComputeNormalForm(computeMode, expr, goal)),
        )
      } else {
        await sendAgdaRequest(ComputeNormalForm(computeMode, expr, goal))
      }
    }
  | WhyInScope =>
    let placeholder = Some("name:")
    switch Goals.getGoalAtCursor(state.goals, state.editor) {
    | None =>
      await State__View.Panel.prompt(
        state,
        header,
        {
          body: None,
          placeholder,
          value: None,
        },
        expr => sendAgdaRequest(WhyInScopeGlobal(expr)),
      )
    | Some(goal) =>
      let expr = Goal.getContent(goal, state.document)
      if expr == "" {
        await State__View.Panel.prompt(
          state,
          header,
          {
            body: None,
            placeholder,
            value: None,
          },
          expr => sendAgdaRequest(WhyInScope(expr, goal)),
        )
      } else {
        await sendAgdaRequest(WhyInScope(expr, goal))
      }
    }
  | SwitchAgdaVersion => await Connection.activateSwitchVersion(state, state.platformDeps)
  | EventFromView(event) =>
    switch event {
    | Initialized => ()
    | Destroyed =>
      switch await State.destroy(state, true) {
      | Error(error) =>
        let (errorHeader, errorBody) = Connection.Error.toString(error)
        let header = View.Header.Error("Cannot destruct the view: " ++ errorHeader)
        let body = [Item.plainText(errorBody)]
        await State__View.Panel.display(state, header, body)
      | Ok() => ()
      }
    | InputMethod(InsertChar(char)) => await dispatchCommand(InputMethod(InsertChar(char)))
    | InputMethod(ChooseSymbol(symbol)) => await State__InputMethod.chooseSymbol(state, symbol)
    | PromptIMUpdate(MouseSelect(interval)) => await State__InputMethod.select(state, [interval])
    | PromptIMUpdate(KeyUpdate(input)) => await State__InputMethod.keyUpdatePromptIM(state, input)
    | PromptIMUpdate(BrowseUp) => await dispatchCommand(InputMethod(BrowseUp))
    | PromptIMUpdate(BrowseDown) => await dispatchCommand(InputMethod(BrowseDown))
    | PromptIMUpdate(BrowseLeft) => await dispatchCommand(InputMethod(BrowseLeft))
    | PromptIMUpdate(BrowseRight) => await dispatchCommand(InputMethod(BrowseRight))
    | PromptIMUpdate(Escape) =>
      if state.editorIM->IM.isActivated || state.promptIM->IM.isActivated {
        await State__InputMethod.deactivate(state)
      } else {
        await State__View.Panel.interruptPrompt(state)
      }
    | ConnectionStatusClicked => await dispatchCommand(SwitchAgdaVersion)
    | JumpToTarget(link) =>
      switch link {
      | SrcLoc(NoRange)
      | SrcLoc(Range(None, _)) =>
        Editor.focus(state.document)
      | SrcLoc(Range(Some(fileName), intervals)) =>
        switch await showFile(state, fileName) {
        | None => ()
        | Some(editor) =>
          let document = editor->VSCode.TextEditor.document
          let ranges =
            intervals->Array.map(interval =>
              VSCode.Range.make(
                toVSCodePosition(document, interval.start),
                toVSCodePosition(document, interval.end_),
              )
            )
          // with no ranges, leave the cursor where it was
          if ranges->Array.length > 0 {
            // set cursor selections
            Editor.Selection.setMany(editor, ranges)
            // scroll to that part of the document
            ranges[0]->Option.forEach(range => {
              editor->VSCode.TextEditor.revealRange(range, None)
            })
          }
        }
      | Hole(index) =>
        Editor.focus(state.document)
        Goals.setCursorByIndex(state.goals, state.editor, index)
      | Url(url) =>
        let _ = await VSCode.Env.openExternal(VSCode.Uri.parse(url))
      | Definition(fileName, offset) =>
        switch await showFile(state, fileName) {
        | None => ()
        | Some(editor) =>
          let document = editor->VSCode.TextEditor.document
          // Agda counts the offset from 1, in code points, with CRLF as one character
          let converter = Agda.OffsetConverter.make(Editor.Text.getAll(document))
          let position =
            document->VSCode.TextDocument.positionAt(
              Agda.OffsetConverter.convert(converter, offset - 1),
            )
          let range = VSCode.Range.make(position, position)
          Editor.Selection.setMany(editor, [range])
          editor->VSCode.TextEditor.revealRange(range, None)
        }
      }
    }
  | Escape =>
    if state.editorIM->IM.isActivated || state.promptIM->IM.isActivated {
      await State__InputMethod.deactivate(state)
    } else {
      await State__View.Panel.interruptPrompt(state)
    }
  | InputMethod(Activate) =>
    if Config.InputMethod.getEnabled() {
      await State__InputMethod.activateEditorIM(state)
    }

  | InputMethod(InsertChar(char)) => await State__InputMethod.insertChar(state, char)
  | InputMethod(BrowseUp) => await State__InputMethod.moveUp(state)
  | InputMethod(BrowseDown) => await State__InputMethod.moveDown(state)
  | InputMethod(BrowseLeft) => await State__InputMethod.moveLeft(state)
  | InputMethod(BrowseRight) => await State__InputMethod.moveRight(state)
  | LookupSymbol =>
    // get the selected text
    // query the user instead if no text is selected
    let (promise, resolve, _) = Util.Promise_.pending()
    let selectedText =
      Editor.Text.get(state.document, Editor.Selection.get(state.editor))->String.trim
    if selectedText == "" {
      State__View.Panel.prompt(
        state,
        View.Header.Plain("Lookup Unicode Symbol Input Sequence"),
        {body: None, placeholder: Some("symbol to lookup:"), value: None},
        input => {
          resolve(String.trim(input))
          Promise.resolve()
        },
      )->ignore
    } else {
      resolve(selectedText)
    }

    // lookup and display
    let input = await promise
    let sequences = Translator.lookup(input)->Option.getOr([])
    if Array.length(sequences) == 0 {
      await State__View.Panel.display(
        state,
        View.Header.Warning("No Input Sequences Found for \"" ++ selectedText ++ "\""),
        [],
      )
    } else {
      await State__View.Panel.display(
        state,
        View.Header.Success(
          string_of_int(Array.length(sequences)) ++
          " Input Sequences Found for \"" ++
          selectedText ++ "\"",
        ),
        sequences->Array.map(sequence => Item.plainText(sequence)),
      )
    }
  | OpenDebugBuffer =>
    let existed = State__View.DebugBuffer.exists()
    let debugBuffer = State__View.DebugBuffer.make(state)
    // route the links clicked in a new debug buffer to the State of the active
    // Agda editor, as Main.res does for the panel; the subscription lives as
    // long as the debug buffer. Only `JumpToTarget` is forwarded, so that the
    // debug buffer's lifecycle events never reach a State.
    if !existed {
      debugBuffer
      ->WebviewPanel.onEvent(event =>
        switch event {
        | JumpToTarget(link) =>
          let editor = switch VSCode.Window.activeTextEditor {
          | Some(editor) => Some(editor)
          | None => VSCode.Window.visibleTextEditors[0]
          }
          editor
          ->Option.flatMap(editor => Registry.get(editor->VSCode.TextEditor.document))
          ->Option.flatMap(Registry.Entry.state)
          ->Option.forEach(target =>
            dispatchCommandTo(target, EventFromView(JumpToTarget(link)))->Promise.done
          )
        | _ => ()
        }
      )
      ->ignore
    }
    await State__View.DebugBuffer.reveal(state)
  }
}
