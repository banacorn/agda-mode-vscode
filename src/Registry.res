module Module: {
  module Entry: {
    // what an entry holds besides its semantic tokens
    type content =
      | Empty
      // the highlighting Agda cached for the file, painted without loading it
      | Cached(Tokens.t)
      | Loaded(State.t)

    type t = {
      mutable content: content,
      semanticTokens: Resource.t<array<Highlighting__SemanticToken.t>>,
    }

    // the State of a loaded entry
    let state: t => option<State.t>
  }

  let get: VSCode.TextDocument.t => option<Entry.t>
  // the entry of the document, made empty if it has none
  let ensureEntry: VSCode.TextDocument.t => Entry.t
  let getAll: unit => array<Entry.t>
  let add: (VSCode.TextDocument.t, State.t) => unit
  let remove: VSCode.TextDocument.t => unit
  let removeAndDestroy: VSCode.TextDocument.t => promise<unit>
  let removeAndDestroyAll: unit => promise<unit>
  let isEmpty: unit => bool
  // whether another document with the same `fileName` already has a State
  let isLoadedElsewhere: VSCode.TextDocument.t => bool

  let requestSemanticTokens: VSCode.TextDocument.t => promise<array<Highlighting__SemanticToken.t>>
} = {
  module Entry = {
    type tokens = array<Highlighting__SemanticToken.t>

    type content =
      | Empty
      | Cached(Tokens.t)
      | Loaded(State.t)

    type t = {
      mutable content: content,
      semanticTokens: Resource.t<tokens>,
    }

    let state = entry =>
      switch entry.content {
      | Loaded(state) => Some(state)
      | Empty | Cached(_) => None
      }

    // a new Entry with a pending promise for SemanticTokens
    let makeEmpty = () => {content: Empty, semanticTokens: Resource.make()}

    // a new Entry with the SemanticTokens of the State
    let makeLoaded = (state: State.t) => {
      content: Loaded(state),
      semanticTokens: state.tokens->Tokens.getVSCodeTokens,
    }
  }

  // URI-Entry Registry
  //
  // Keyed by the document's URI, not its `fileName`: a copy of a file opened under another
  // scheme, such as the `git:` side of a diff, shares the file's `fileName`, and must never
  // reach the file's state (#458).
  let dict: Dict.t<Entry.t> = Dict.make()

  let key = document => document->VSCode.TextDocument.uri->VSCode.Uri.toString

  let get = document => dict->Dict.get(key(document))

  let ensureEntry = document =>
    switch get(document) {
    | Some(entry) => entry
    | None =>
      let entry = Entry.makeEmpty()
      dict->Dict.set(key(document), entry)
      entry
    }
  let getAll = () => dict->Dict.valuesToArray

  // Adds an instantiated State to the Registry
  let add = (document, state: State.t) => {
    switch get(document) {
    | None =>
      // entry not found, create a new one
      let entry = Entry.makeLoaded(state)
      dict->Dict.set(key(document), entry)
    | Some(entry) =>
      switch entry.content {
      | Loaded(_) => () // already loaded, keep the State
      | Cached(tokens) =>
        // the State takes over from the cached highlighting
        Tokens.reset(tokens)
        dict->Dict.set(key(document), Entry.makeLoaded(state))
      | Empty =>
        let newEntry = Entry.makeLoaded(state)
        dict->Dict.set(key(document), newEntry)
      }
    }
  }

  // Removes the entry (but without triggering State.destroy() )
  let remove = document => Dict.delete(dict, key(document))

  let removeAndDestroyPrim = async key => {
    switch Dict.get(dict, key) {
    | None => ()
    | Some(entry) =>
      Dict.delete(dict, key)
      switch entry.content {
      | Empty => ()
      | Cached(tokens) => Tokens.reset(tokens)
      | Loaded(state) =>
        let _ = await State.destroy(state, false)
      }
    }
  }

  let removeAndDestroy = document => removeAndDestroyPrim(key(document))

  let removeAndDestroyAll = async () => {
    let _ =
      await dict
      ->Dict.keysToArray
      ->Array.map(key => () => removeAndDestroyPrim(key))
      ->Util.Promise_.oneByOne
  }

  let isEmpty = () => Dict.keysToArray(dict)->Array.length == 0

  // A copy of a file under another scheme has its own key, but its State would share the
  // file's `id`, and with it the file's connection; so only one of them may have a State.
  let isLoadedElsewhere = document =>
    dict
    ->Dict.toArray
    ->Array.some(((key', entry)) =>
      key' != key(document) &&
        switch entry.content {
        | Loaded(state) => state.id == document->VSCode.TextDocument.fileName
        | Empty | Cached(_) => false
        }
    )

  // Requesting Semantic Tokens
  let requestSemanticTokens = async document => {
    let entry = ensureEntry(document)
    let tokens = await entry.semanticTokens->Resource.get
    tokens
  }
}

include Module
