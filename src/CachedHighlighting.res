// Like Emacs's `agda2-highlight-reload`: when a file that is not loaded opens, ask the running
// Agda for the highlighting it cached for that file, which it has for a file it has visited,
// such as an import of a loaded file. Agda does not check the file for this.
//
// The file gets no State: the request runs on the running connection without joining it, and
// the highlighting is kept as the `Cached` content of the file's Registry entry.

// whether the entry of the document still holds these tokens: once the file is loaded, closed
// or edited, a request still in flight must not paint
let holds = (document, tokens) =>
  switch Registry.get(document) {
  | Some({content: Cached(tokens')}) => tokens' === tokens
  | _ => false
  }

let request = async (editor: VSCode.TextEditor.t, log: Chan.t<Log.t>) => {
  let document = editor->VSCode.TextEditor.document
  let fileName = document->VSCode.TextDocument.fileName
  let entry = Registry.ensureEntry(document)
  let tokens = Tokens.make(Some(entry.semanticTokens))
  entry.content = Cached(tokens)

  // highlighting for another file has offsets that mean nothing in this document
  let isForThisDocument = target =>
    switch target {
    | None => true
    | Some(filepath) => Parser.Filepath.make(filepath) == Parser.Filepath.make(fileName)
    }

  let handle = async (response: Response.t) => {
    if holds(document, tokens) {
      switch response {
      | HighlightingInfoDirect(_keep, annotations, target) =>
        if isForThisDocument(target) {
          tokens->Tokens.insertTokens(editor, annotations)
        }
      | HighlightingInfoIndirect(filepath, target) =>
        if isForThisDocument(target) {
          tokens->Tokens.addEmacsFilePath(filepath)
        }
      | HighlightingInfoIndirectJSON(filepath, target) =>
        if isForThisDocument(target) {
          tokens->Tokens.addJSONFilePath(filepath)
        }
      | CompleteHighlightingAndMakePromptReappear =>
        await Tokens.readTempFiles(tokens, editor)
        if holds(document, tokens) {
          tokens->Tokens.generateHighlighting(editor)
          // the tab may have been hidden and shown again while Agda answered,
          // leaving `editor` disposed
          let uri = document->VSCode.TextDocument.uri->VSCode.Uri.toString
          VSCode.Window.visibleTextEditors
          ->Array.filter(editor' =>
            editor' !== editor &&
              editor'->VSCode.TextEditor.document->VSCode.TextDocument.uri->VSCode.Uri.toString ==
                uri
          )
          ->Array.forEach(editor' => Tokens.applyDecorations(tokens, editor'))
        }
      | _ => ()
      }
    }
    log->Chan.emit(ResponseHandled(response))
  }
  let onDrop = json => log->Chan.emit(ResponseDropped(JSON.stringify(json)))

  let request = Request.LoadHighlightingInfo(fileName)
  log->Chan.emit(RequestSent(request))
  let _ = await Registry__Connection.execute("cached-highlighting:" ++ fileName, connection =>
    Connection.sendRequest(connection, document, request, handle, onDrop)
  )
}
