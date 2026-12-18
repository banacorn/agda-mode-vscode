// Common logic extracted from Main.res for shared use between desktop and web entry points

// key - symbols mapping
@module("./../../../../asset/query.js")
external rawTable: Dict.t<array<string>> = "default"

// if end with '.agda' or '.lagda'
let isAgda = (document): bool =>
  RegExp.test(%re("/\.agda$|\.lagda/i"), document->VSCode.TextDocument.fileName)

// a document opened by a Live Share guest
let isLiveShareGuest = document =>
  document->VSCode.TextDocument.uri->VSCode.Uri.scheme == "vsls"

// a read-only copy of a file, such as the `git:` side of a diff or the `showModifications:` side
// of Compare with Saved: it has the file's `fileName`, but it is not the file Agda reads (#458)
let isReadOnlyCopy = document =>
  FS.isWritableFileSystem(document->VSCode.TextDocument.uri) != Ok(true)

// a document that agda-mode leaves alone, even though it shares its `fileName`, and so its
// Registry key, with a file that may be loaded
let isIgnored = document => isLiveShareGuest(document) || isReadOnlyCopy(document)

// the message to show instead of running an Agda command on this document, if it's refused
let refuseCommand = document =>
  if isLiveShareGuest(document) {
    Some("Agda commands are not available to a Live Share guest. Ask the host to run them.")
  } else if isReadOnlyCopy(document) {
    Some("Agda commands are not available on a read-only copy of a file. Run them on the file itself.")
  } else if Registry.isLoadedElsewhere(document) {
    Some(
      "Agda commands are not available on this copy, because the same file is already loaded. Run them on the loaded file.",
    )
  } else {
    None
  }

// Every extension-wide VS Code source (editor, document, selection, command) registered exactly once here, routed to the right State via the Registry.
module ExtensionEvents: {
  let onOpenEditor: (VSCode.TextEditor.t => unit) => VSCode.Disposable.t
  let onChangeActiveEditor: (option<VSCode.TextEditor.t> => unit) => VSCode.Disposable.t
  let onCloseDocument: (VSCode.TextDocument.t => unit) => VSCode.Disposable.t
  let onSelectionChange: (VSCode.TextEditorSelectionChangeEvent.t => unit) => VSCode.Disposable.t
  let onDocumentChange: (VSCode.TextDocumentChangeEvent.t => unit) => VSCode.Disposable.t
  let onTriggerCommand: (
    (Command.t, VSCode.TextEditor.t) => promise<option<result<State.t, Connection.Error.t>>>
  ) => array<VSCode.Disposable.t>
  let registerDefinitionProvider: unit => VSCode.Disposable.t
  let registerDocumentSemanticTokensProvider: option<
    Editor.Provider.Mock.Event.t<unit>,
  > => VSCode.Disposable.t
  let registerInputMethodHintHoverProvider: unit => VSCode.Disposable.t
} = {
  let onOpenEditor = callback => {
    VSCode.Window.activeTextEditor->Option.forEach(callback)
    VSCode.Window.onDidChangeActiveTextEditor(next => next->Option.forEach(callback))
  }
  // also invoked with None, when no editor is active
  let onChangeActiveEditor = callback => VSCode.Window.onDidChangeActiveTextEditor(callback)
  let onCloseDocument = callback => VSCode.Workspace.onDidCloseTextDocument(callback)
  let onSelectionChange = callback => VSCode.Window.onDidChangeTextEditorSelection(callback)
  let onDocumentChange = callback => VSCode.Workspace.onDidChangeTextDocument(callback)
  // invoke the callback when:
  //  1. the triggered command has prefix "agda-mode."
  //  2. there's an active text edtior
  //  3. the active text editor is an Agda file
  //  4. the command is not refused on that file (e.g. opened by a Live Share guest, or a read-only copy)
  let onTriggerCommand = callback => {
    Command.names->Array.map(((command, name)) =>
      VSCode.Commands.registerCommand("agda-mode." ++ name, () => {
        VSCode.Window.activeTextEditor->Option.map(
          editor => {
            let document = editor->VSCode.TextEditor.document
            if isAgda(document) {
              switch refuseCommand(document) {
              | Some(message) =>
                VSCode.Window.showWarningMessage(message, [])->Promise.done
                Promise.resolve(None)
              | None => callback(command, editor)
              }
            } else {
              Promise.resolve(None)
            }
          },
        )
      })
    )
  }

  let registerDefinitionProvider = () => {
    Editor.Provider.registerDefinitionProvider((document, position) =>
      // an ignored document shares its fileName with the file's, and so its Registry key
      switch isIgnored(document)
        ? None
        : Registry.get(document)->Option.flatMap(Registry.Entry.state) {
      | None => None
      | Some(state) =>
        Tokens.goToDefinition(state.tokens, document)(
          Parser.Filepath.make(document->VSCode.TextDocument.fileName),
          position,
        )
      }
    )
  }

  let registerDocumentSemanticTokensProvider = onDidChangeSemanticTokens => {
    // these two arrays are called "legends"
    let tokenTypes = Highlighting__SemanticToken.TokenType.enumurate
    let tokenModifiers = Highlighting__SemanticToken.TokenModifier.enumurate

    let provideDocumentSemanticTokens = (document, _cancel) =>
      // return before `Registry.requestSemanticTokens`, which would create a Registry entry
      if isIgnored(document) {
        None
      } else {
        // when highlighting is disabled, answer with no tokens right away,
        // instead of waiting for the file to be loaded
        let tokens = if Config.Highlighting.getEnabled() {
          Registry.requestSemanticTokens(document)
        } else {
          Promise.resolve([])
        }
        tokens
        ->Promise.thenResolve(tokens => {
          open Editor.Provider.Mock

          let semanticTokensLegend = SemanticTokensLegend.makeWithTokenModifiers(
            tokenTypes,
            tokenModifiers,
          )
          let builder = SemanticTokensBuilder.makeWithLegend(semanticTokensLegend)

          // highlighting may have been disabled while waiting for the tokens
          let tokens = Config.Highlighting.getEnabled() ? tokens : []
          tokens->Array.forEach(({range, type_, modifiers}) => {
            SemanticTokensBuilder.pushLegend(
              builder,
              Highlighting__SemanticToken.SingleLineRange.toVsCodeRange(range),
              Highlighting__SemanticToken.TokenType.toString(type_),
              modifiers->Option.map(
                xs => xs->Array.map(Highlighting__SemanticToken.TokenModifier.toString),
              ),
            )
          })

          SemanticTokensBuilder.build(builder)
        })
        ->(x => Some(x))
      }

    Editor.Provider.registerDocumentSemanticTokensProvider(
      ~provideDocumentSemanticTokens,
      ~onDidChangeSemanticTokens?,
      (tokenTypes, tokenModifiers),
    )
  }

  // provide hover text to tell how these symbols get type
  let registerInputMethodHintHoverProvider = () => {
    VSCode.Languages.registerHoverProvider(
      [
        VSCode.StringOr.make(String("agda")),
        VSCode.StringOr.make(String("lagda-markdown")),
        VSCode.StringOr.make(String("markdown")),
        VSCode.StringOr.make(String("lagda-typst")),
        VSCode.StringOr.make(String("typst")),
        VSCode.StringOr.make(String("lagda-tex")),
        VSCode.StringOr.make(String("lagda-rst")),
        VSCode.StringOr.make(String("lagda-org")),
        VSCode.StringOr.make(String("org")),
        VSCode.StringOr.make(String("lagda-forester")),
        VSCode.StringOr.make(String("forester")),
      ],
      {
        provideHover: (document, position, _token) =>
          if isLiveShareGuest(document) {
            None
          } else {
            let text =
              VSCode.TextDocument.lineAt(
                document,
                position->VSCode.Position.line,
              )->VSCode.TextLine.text
            let char = text->String.charAt(position->VSCode.Position.character)
            // don't answer for these characters
            let ignoredChars = [" "]
            let foundInputMethods: option<array<string>> = if Array.includes(ignoredChars, char) {
              None
            } else {
              char
              ->String.codePointAt(0)
              ->Option.map(string_of_int)
              ->Option.flatMap(Dict.get(rawTable, ...))
            }
            switch foundInputMethods {
            // If found some methods, then pretty print these input sequences
            | Some(methods) =>
              // Sort methods by length (shortest first) for better UX
              let sortedMethods =
                methods->Array.toSorted((a, b) =>
                  Float.fromInt(String.length(a) - String.length(b))
                )
              // Format with Oxford comma style
              let methodsText = switch sortedMethods->Array.length {
              | 1 => "`\\" ++ sortedMethods[0]->Option.getUnsafe ++ "`"
              | 2 =>
                "`\\" ++
                sortedMethods[0]->Option.getUnsafe ++
                "` or `\\" ++
                sortedMethods[1]->Option.getUnsafe ++ "`"
              | _ =>
                let lastMethod = sortedMethods->Array.at(-1)->Option.getUnsafe
                let otherMethods = sortedMethods->Array.slice(~start=0, ~end=-1)
                otherMethods->Array.map(m => "`\\" ++ m ++ "`")->Array.join(", ") ++
                ", or `\\" ++
                lastMethod ++ "`"
              }
              let hoverText = "Input sequence: " ++ methodsText
              Some(
                Promise.make((resolve, _reject) =>
                  resolve(VSCode.Hover.make([VSCode.MarkdownString.make(~value=hoverText)]))
                ),
              )
            // no input methods found, do nothing
            | None => None
            }
          },
      },
    )
  }
}

let initialize = (
  platformDeps,
  channels,
  extensionUri,
  globalStorageUri,
  memento,
  editor,
  semanticTokensRequest,
  semanticTokensEventEmitter,
) => {
  let panel = Singleton.Panel.make(extensionUri)
  // if the panel is destroyed, destroy all every State in the Registry
  WebviewPanel.onceDestroyed(panel)
  ->Promise.finally(() =>
    (
      async () => {
        await Registry.removeAndDestroyAll()
        // the input methods are gone with the states
        await State__TypingContext.sync(channels.State.log)
      }
    )()->ignore
  )
  ->Promise.done

  // not in the Registry, instantiate a State
  let id = VSCode.TextEditor.document(editor)->VSCode.TextDocument.fileName
  let state = State.make(
    id,
    platformDeps,
    channels,
    globalStorageUri,
    extensionUri,
    memento,
    editor,
    semanticTokensRequest,
  )
  // Set panel's font size by configuration
  state->State__View.Panel.setFontSize(Config.Buffer.getFontSize())->ignore
  // Color the panel's Agda names with the active theme
  State__TokenStyles.refresh(Some(state))->Promise.done
  // remove it from the Registry on request
  // state.onRemoveFromRegistry
  // ->Chan.once
  // ->Promise.finally(() => Registry.remove(fileName))
  // ->Promise.done

  ////////////////////////////////////////////////////////////////
  // input events
  ////////////////////////////////////////////////////////////////

  let subscribe = disposable => state.subscriptions->Array.push(disposable)->ignore

  // trigger semantic tokens update when highlighting is generated
  semanticTokensEventEmitter->Option.forEach(emitter => {
    state.tokens->Tokens.onUpdate->Chan.on(() => {
      emitter->Editor.Provider.Mock.EventEmitter.fire()
    })->VSCode.Disposable.make->subscribe
  })

  let getCurrentEditor = () =>
    switch VSCode.Window.activeTextEditor {
    | Some(editor) => Some(editor)
    | None => VSCode.Window.visibleTextEditors[0]
    }

  state
  ->State__View.Panel.get
  ->WebviewPanel.onEvent(event => {
    switch getCurrentEditor() {
    | Some(editor') =>
      let fileName = editor->VSCode.TextEditor.document->VSCode.TextDocument.fileName
      let fileName' = editor'->VSCode.TextEditor.document->VSCode.TextDocument.fileName
      if fileName' == fileName {
        State__Command.dispatchCommand(state, Command.EventFromView(event))->ignore
      }
    | None => ()
    }
  })
  ->subscribe

  // add this state to the Registry
  state
}

// TODO: rename `finalize`
let finalize = isRestart => {
  // after the last Agda file has been closed
  if Registry.isEmpty() {
    // destroy views accordingly
    Singleton.Panel.destroy()

    // don't destroy the DebugBuffer singleton if it's a Restart
    if !isRestart {
      Singleton.DebugBuffer.destroy()
    }
  }
}

let activateWithoutContext = (
  platformDeps,
  subscriptions,
  extensionUri,
  globalStorageUri,
  memento,
  ~startupCleanup=Connection__Download__GitHub.cleanupInFlightFiles,
) => {
  let subscribe = x => subscriptions->Array.push(x)->ignore
  let subscribeMany = xs => subscriptions->Array.pushMany(xs)->ignore

  // Fire-and-forget: startup cleanup failures are ignored by design.
  // Do not change this to await — cleanup must never block activation.
  let _ = startupCleanup(globalStorageUri)->Promise.catch(_ => Promise.resolve())

  // Semantic Tokens Event
  let semanticTokensEventEmitter = Editor.Provider.Mock.EventEmitter.make()
  subscribe(VSCode.Disposable.make(() => semanticTokensEventEmitter->Editor.Provider.Mock.EventEmitter.dispose))
  let onDidChangeSemanticTokens = semanticTokensEventEmitter->Editor.Provider.Mock.EventEmitter.event

  // Channel for testing, emits events when something has been completed,
  // for example, when the input method has translated a key sequence into a symbol
  let channels = {
    State.inputMethod: Chan.make(),
    responseHandled: Chan.make(),
    commandHandled: Chan.make(),
    log: Chan.make(),
  }
  // subscribe to the logging channel when in debug mode
  let debug = false
  if debug {
    // log the event
    channels.log
    ->Chan.on(message => {
      Js.log(Log.toString(message))
    })
    ->ignore
  }

  // on open editor
  ExtensionEvents.onOpenEditor(editor => {
    let document = editor->VSCode.TextEditor.document

    // filter out ".agda.git" files, documents of a Live Share guest, and read-only copies
    if isAgda(document) && !isIgnored(document) {
      switch Registry.get(document)->Option.map(entry => entry.content) {
      | Some(Loaded(state)) =>
        // after switching tabs, the old editor would be "_disposed"
        // we need to replace it with this new one
        state.editor = editor
        state.document = document
        State__Command.dispatchCommand(state, Refresh)->ignore
      | Some(Cached(tokens)) =>
        // VS Code drops the decorations of a hidden tab; paint them again, without asking again
        Tokens.removeDecorations(tokens, editor)
        Tokens.applyDecorations(tokens, editor)
      | Some(Empty) | None =>
        // ask the running Agda for the highlighting it cached for this file; Agda keeps it
        // only in memory, so never start Agda for this. Agda reads the file from disk, so
        // its offsets would not match a buffer with unsaved edits
        switch (refuseCommand(document), Registry__Connection.activeConnection()) {
        | (None, Some(Agda(_, _, _))) if !(document->VSCode.TextDocument.isDirty) =>
          CachedHighlighting.request(editor, channels.log)->Promise.done
        | _ => ()
        }
      }
    }
  })->subscribe

  // the input method keys follow the input method of the active editor, see #78
  ExtensionEvents.onChangeActiveEditor(_ => State__TypingContext.sync(channels.log)->Promise.done)->subscribe

  // updates the font size accordingly
  VSCode.Workspace.onDidChangeConfiguration((event: VSCode.ConfigurationChangeEvent.t) => {
    // see if the font size has changed
    let agdaModeFontSizeChanged =
      event->VSCode.ConfigurationChangeEvent.affectsConfiguration(
        "agdaMode.buffer.fontSize",
        #Others(None),
      )
    let editorFontSizeChanged =
      event->VSCode.ConfigurationChangeEvent.affectsConfiguration("editor.fontSize", #Others(None))

    // if so, update the font size in the view
    if agdaModeFontSizeChanged || editorFontSizeChanged {
      let newFontSize = Config.Buffer.getFontSize()
      // find any existing State, so that we can update the font size in the view
      switch Registry.getAll()[0]->Option.flatMap(Registry.Entry.state) {
      | None => ()
      | Some(state) => state->State__View.Panel.setFontSize(newFontSize)->Promise.done
      }
    }
  })->subscribe

  // paint or erase the highlighting when `agdaMode.highlighting.enabled` changes
  VSCode.Workspace.onDidChangeConfiguration((event: VSCode.ConfigurationChangeEvent.t) =>
    if (
      event->VSCode.ConfigurationChangeEvent.affectsConfiguration(
        "agdaMode.highlighting.enabled",
        #Others(None),
      )
    ) {
      // VS Code re-requests the semantic tokens, which the provider answers per the setting
      semanticTokensEventEmitter->Editor.Provider.Mock.EventEmitter.fire()
      // erase and repaint in every visible editor of each loaded file, not only
      // `state.editor`: the file may be open in several split editors.
      // `applyDecorations` only paints when highlighting is enabled
      Registry.getAll()->Array.forEach(entry =>
        entry->Registry.Entry.state->Option.forEach(state => {
          let uri = state.document->VSCode.TextDocument.uri->VSCode.Uri.toString
          VSCode.Window.visibleTextEditors
          ->Array.filter(editor =>
            editor->VSCode.TextEditor.document->VSCode.TextDocument.uri->VSCode.Uri.toString == uri
          )
          ->Array.forEach(editor => {
            Tokens.removeDecorations(state.tokens, editor)
            Tokens.applyDecorations(state.tokens, editor)
          })
        })
      )
    }
  )->subscribe

  // recolor the panel's Agda names when the theme or the color settings change
  VSCode.Window.onDidChangeActiveColorTheme(_ =>
    State__TokenStyles.refresh(None)->Promise.done
  )->subscribe
  VSCode.Workspace.onDidChangeConfiguration(event =>
    if State__TokenStyles.affectsTokenStyles(event) {
      State__TokenStyles.refresh(None)->Promise.done
    }
  )->subscribe
  VSCode.Extensions.onDidChange(() => State__TokenStyles.refresh(None)->Promise.done)->subscribe

  // on close editor
  ExtensionEvents.onCloseDocument(document => {
    if isAgda(document) && !isIgnored(document) {
      Registry.removeAndDestroy(document)->ignore
      finalize(false)->ignore
    }
  })->subscribe

  // on selection change
  ExtensionEvents.onSelectionChange(event => {
    let document = event->VSCode.TextEditorSelectionChangeEvent.textEditor->VSCode.TextEditor.document
    // an ignored document shares its fileName with the file's, and so its Registry key
    let state = isIgnored(document)
      ? None
      : Registry.get(document)->Option.flatMap(Registry.Entry.state)
    switch state {
    | None => ()
    | Some(state) =>
      let intervals =
        event
        ->VSCode.TextEditorSelectionChangeEvent.selections
        ->Array.map(selection => (
          VSCode.TextDocument.offsetAt(document, VSCode.Selection.start(selection)),
          VSCode.TextDocument.offsetAt(document, VSCode.Selection.end_(selection)),
        ))
      State__InputMethod.select(state, intervals)->ignore
    }
  })->subscribe

  // on document change
  ExtensionEvents.onDocumentChange(event => {
    let eventDocument = VSCode.TextDocumentChangeEvent.document(event)
    // cached highlighting is for an unchanged file only: drop it on the first edit, and keep
    // an empty one, so a request still in flight stops painting and nothing is asked again.
    // VS Code also fires this event with no edit, such as when the dirty state changes
    if (
      !isIgnored(eventDocument) &&
      event->VSCode.TextDocumentChangeEvent.contentChanges->Array.length != 0
    ) {
      switch Registry.get(eventDocument) {
      | Some({content: Cached(tokens)} as entry) =>
        Tokens.reset(tokens)
        entry.content = Cached(Tokens.make(Some(entry.semanticTokens)))
        entry.semanticTokens->Resource.set([])
      | _ => ()
      }
    }
    // an ignored document shares its fileName with the file's, and so its Registry key
    let state = isIgnored(eventDocument)
      ? None
      : Registry.get(eventDocument)->Option.flatMap(Registry.Entry.state)
    switch state {
    | None => ()
    | Some(state) =>
      // only act when the current state editor still points at this state's document,
      // so that we never call editor-dependent APIs on a stale captured editor
      let currentEditor = state.editor
      if currentEditor->VSCode.TextEditor.document->VSCode.TextDocument.fileName == state.id {
        // update the input method accordingly
        let changes = IM.Input.fromTextDocumentChangeEvent(currentEditor, event)
        State__InputMethod.keyUpdateEditorIM(state, changes)->ignore
        // updates positions of semantic highlighting tokens accordingly
        state.tokens->Tokens.applyEdit(currentEditor, event)
        // updates positions of goals accordingly
        let changes =
          event
          ->VSCode.TextDocumentChangeEvent.contentChanges
          ->Array.map(TokenChange.fromTextDocumentContentChangeEvent)
          ->Array.toReversed
        if Array.length(changes) != 0 {
          state.goals->Goals.scanAllGoals(currentEditor, changes)->Promise.done
        }
      }
    }
  })->subscribe

  // on triggering commands
  ExtensionEvents.onTriggerCommand(async (command, editor) => {
    let document = editor->VSCode.TextEditor.document
    // destroy
    switch command {
    | Quit =>
      await Registry.removeAndDestroy(document)
      // the input method of this document is gone with its state
      await State__TypingContext.sync(channels.log)
      finalize(false)
    | Restart =>
      await Registry__Connection.shutdown()
      await Registry.removeAndDestroy(document)
      // the input method of this document is gone with its state
      await State__TypingContext.sync(channels.log)
      finalize(true)
    | _ => ()
    }
    // make
    switch command {
    | Load
    | Restart
    | InputMethod(Activate) =>
      await PanelPlacement.ensure(extensionUri)
      switch Registry.get(document) {
      | None =>
        let state = initialize(
          platformDeps,
          channels,
          extensionUri,
          globalStorageUri,
          memento,
          editor,
          None,
          Some(semanticTokensEventEmitter),
        )
        Registry.add(document, state)
      | Some(entry) =>
        switch entry.content {
        | Empty | Cached(_) =>
          // State not found, create a new one
          let state = initialize(
            platformDeps,
            channels,
            extensionUri,
            globalStorageUri,
            memento,
            editor,
            Some(entry.semanticTokens),
            Some(semanticTokensEventEmitter),
          )
          Registry.add(document, state)
        | Loaded(_) => () // should not happen
        }
      }
    | _ => ()
    }
    // dispatch

    switch Registry.get(document)->Option.flatMap(Registry.Entry.state) {
    | None => None
    | Some(state) =>
      await State__Command.dispatchCommand(state, command)
      Some(Ok(state))
    }
  })->subscribeMany

  ExtensionEvents.registerDefinitionProvider()->subscribe
  ExtensionEvents.registerDocumentSemanticTokensProvider(Some(onDidChangeSemanticTokens))->subscribe
  ExtensionEvents.registerInputMethodHintHoverProvider()->subscribe

  // expose the channel for testing
  channels
}

type activationExports = {
  channels: State.channels,
  memento: Memento.t,
  logUri: VSCode.Uri.t,
}

// this function is the entry point of the whole extension
let activate = (platformDeps, context) => {
  let subscriptions = VSCode.ExtensionContext.subscriptions(context)
  let extensionUri = VSCode.ExtensionContext.extensionUri(context)
  let globalStorageUri = VSCode.ExtensionContext.globalStorageUri(context)
  let memento = Memento.make(Some(VSCode.ExtensionContext.workspaceState(context)))
  let logUri = VSCode.ExtensionContext.logUri(context)

  let channels = activateWithoutContext(
    platformDeps,
    subscriptions,
    extensionUri,
    globalStorageUri,
    memento,
  )
  {channels, memento, logUri}
}

let deactivate = () => ()
