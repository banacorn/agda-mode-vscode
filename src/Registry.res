module Module: {
  module Entry: {
    type t = {
      mutable state: option<State.t>,
      semanticTokens: Resource.t<array<Highlighting__SemanticToken.t>>,
    }
  }

  let get: VSCode.TextDocument.t => option<Entry.t>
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

    type t = {
      mutable state: option<State.t>,
      semanticTokens: Resource.t<tokens>,
    }

    // create a new Entry and also return with a pending promise for SemanticTokens
    let make = state =>
      switch state {
      | None => {state: None, semanticTokens: Resource.make()}
      | Some(state: State.t) =>
        let semanticTokens = state.tokens->Tokens.getVSCodeTokens
        {
          state: Some(state),
          semanticTokens,
        }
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
  let getAll = () => dict->Dict.valuesToArray

  // Adds an instantiated State to the Registry
  let add = (document, state: State.t) => {
    switch get(document) {
    | None =>
      // entry not found, create a new one
      let entry = Entry.make(Some(state))
      dict->Dict.set(key(document), entry)
    | Some(entry) =>
      switch entry.state {
      | Some(state) => entry.state = Some(state) // update the state
      | None =>
        let newEntry = Entry.make(Some(state))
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
      switch entry.state {
      | None => ()
      | Some(state) =>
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
        switch entry.state {
        | Some(state) => state.id == document->VSCode.TextDocument.fileName
        | None => false
        }
    )

  // Requesting Semantic Tokens
  let requestSemanticTokens = async document => {
    switch get(document) {
    | Some(entry) =>
      let tokens = await entry.semanticTokens->Resource.get
      tokens
    | None =>
      // entry not found, create a new one
      let entry = Entry.make(None)
      dict->Dict.set(key(document), entry)
      let tokens = await entry.semanticTokens->Resource.get
      tokens
    }
  }
}

include Module
