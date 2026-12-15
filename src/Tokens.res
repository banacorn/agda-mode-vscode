// Import extracted modules
module Aspect = Highlighting__AgdaAspect

// Re-export types for backward compatibility
type agdaOffset = Token.agdaOffset
type vscodeOffset = Token.vscodeOffset

module type Module = {
  type t
  let toString: t => string

  let make: option<Resource.t<array<Highlighting__SemanticToken.t>>> => t

  let toTokenArray: t => array<Token.t<vscodeOffset>>
  let toDecorations: t => Map.t<Editor.Decoration.t, array<VSCode.Range.t>>

  // Receive tokens from Agda
  let addEmacsFilePath: (t, string) => unit
  let addJSONFilePath: (t, string) => unit
  let readTempFiles: (t, VSCode.TextEditor.t) => promise<unit>
  let insertWithVSCodeOffsets: (t, Token.t<vscodeOffset>) => unit
  let insertTokens: (t, VSCode.TextEditor.t, array<Token.t<agdaOffset>>) => unit

  // Mark the window in which Agda is answering about text that may no longer
  // be on screen. `beginLoad` compiles the offset table for the document as it
  // is sent; `endLoad` closes the window once every response has been handled.
  let beginLoad: (t, VSCode.TextDocument.t) => unit
  let endLoad: t => unit

  // Remove everything
  let reset: t => unit
  let destroyUpdateChannel: t => unit

  // definition provider for go-to-definition
  let goToDefinition: (
    t,
    VSCode.TextDocument.t,
  ) => (
    Parser.Filepath.t,
    VSCode.Position.t,
  ) => option<promise<array<(VSCode.Range.t, string, VSCode.Position.t)>>>

  // Generate highlighting from the deltas and agdaTokens
  let generateHighlighting: (t, VSCode.TextEditor.t) => unit
  let applyEdit: (t, VSCode.TextEditor.t, VSCode.TextDocumentChangeEvent.t) => unit
  let removeDecorations: (t, VSCode.TextEditor.t) => unit
  let applyDecorations: (t, VSCode.TextEditor.t) => unit

  let toOriginalOffset: (t, int) => option<int>

  let onUpdate: t => Chan.t<unit>

  let getVSCodeTokens: t => Resource.t<array<Highlighting__SemanticToken.t>>
  let getHolePositionsFromLoad: t => Resource.t<Map.t<int, int>>
  let getHoles: t => Map.t<int, Token.t<vscodeOffset>>
  let getHolesSorted: t => array<Token.t<vscodeOffset>>

  // For testing: number of Replace nodes accumulated in the deltas structure
  let deltasLength: t => int

  // For testing: decoration types created minus decoration types disposed.
  // Must be 0 after `reset`. Guards against a `reset` that merely empties
  // `decorations` without disposing the types: that would leave the
  // decorations painted in every editor with nothing left holding a
  // reference to remove them. VS Code offers no way to read decorations
  // back, so this counter is the only mechanical check available.
  let liveDecorationTypes: t => int
}

module Module: Module = {
  // decode Response from Agda or from temp files
  module TempFile = {
    type t =
      | Emacs(string)
      | JSON(string)

    let toFilepath = format =>
      switch format {
      | Emacs(filepath) => filepath
      | JSON(filepath) => filepath
      }

    let readAndParse = async format => {
      try {
        let filepath = toFilepath(format)
        let uri = VSCode.Uri.file(filepath)
        let readResult = await FS.readFile(uri)
        let content = switch readResult {
        | Ok(uint8Array) =>
          // Convert Uint8Array to string using TextDecoder
          let decoder = %raw(`new TextDecoder()`)
          decoder->%raw(`function(decoder, arr) { return decoder.decode(arr) }`)(uint8Array)
        | Error(error) => Js.Exn.raiseError("Failed to read file: " ++ error)
        }
        switch format {
        | Emacs(_) =>
          let tokens = switch Parser.SExpression.parse(content)[0] {
          | Some(Ok(L(xs))) => xs
          | _ => []
          }
          // RemoveTokenBasedHighlighting
          let removeTokenBasedHighlighting = switch tokens[0] {
          | Some(A("remove")) => true
          | _ => false
          }
          let tokens = tokens->Array.sliceToEnd(~start=1)->Array.filterMap(Token.parse)
          (removeTokenBasedHighlighting, tokens)
        | JSON(_) =>
          let raw = content
          switch JSON.parseExn(raw) {
          | exception _e => (false, [])
          | json =>
            switch JsonCombinators.Json.decode(json, Token.decodeResponseHighlightingInfoDirect) {
            | Ok((keepHighlighting, tokens)) => (keepHighlighting, tokens)
            | Error(_err) =>
              Js.log("Error in decoding JSON: " ++ _err)
              (false, [])
            }
          }
        }
      } catch {
      | _ => (false, [])
      }
    }
  }

  type t = {
    // from addEmacsFilePath/addJSONFilePath
    mutable tempFiles: array<TempFile.t>,
    // Tokens from Agda, indexed by the starting offset
    mutable agdaTokens: AVLTree.t<Token.t<vscodeOffset>>,
    // Keep track of edits to the document
    mutable deltas: TokenIntervals.t,
    // Everything needed to place an answer about the load currently in flight.
    //
    // Agda counts code points in the text it read; VSCode counts UTF-16 units
    // in the text on screen. `loadConverter` is the code point => code unit
    // table for the text that was sent, so the two counts stay comparable even
    // after the document moves on. It is sparse: only surrogate pairs and CRLFs
    // make the counts differ, so a plain LF file with no astral characters
    // compiles to an empty table.
    //
    // `editsSinceLoad` then carries the answer forward over whatever was typed
    // while Agda worked. `deltas` cannot serve for that: `rebaseTokens`
    // consumes and clears it on every keystroke, long before the answer
    // arrives. Both are cleared when the load ends.
    mutable loadConverter: option<Agda.OffsetConverter.t>,
    mutable editsSinceLoad: TokenIntervals.t,
    // Tokens with highlighting information and stuff for VSCode, generated from agdaTokens + deltas
    // expected to be updated along with the deltas
    mutable vscodeTokens: Resource.t<array<Highlighting__SemanticToken.t>>,
    mutable decorations: Map.t<Editor.Decoration.t, array<VSCode.Range.t>>,
    // created minus disposed; see `liveDecorationTypes`
    mutable liveDecorations: int,
    // ranges of holes
    mutable holes: Map.t<int, Token.t<vscodeOffset>>,
    mutable holePositions: Resource.t<Map.t<int, int>>,
    onUpdate: Chan.t<unit>,
  }

  let toString = self => {
    let tempFiles = if self.tempFiles->Array.length == 0 {
      ""
    } else {
      "\n    " ++ self.tempFiles->Array.map(TempFile.toFilepath)->Array.join("\n    ")
    }

    let tokens =
      self.agdaTokens
      ->AVLTree.toArray
      ->Array.map(((_, token)) =>
        Token.toString(token) ++ " " ++ Int.toString(token.start) ++ "-" ++ Int.toString(token.end)
      )
      ->Array.join("\n    ")
    "Tokens:\n  tempFiles (" ++
    string_of_int(self.tempFiles->Array.length) ++
    ") " ++
    tempFiles ++
    "\n  tokens:\n    " ++
    tokens
  }

  let make = vscodeTokensResource => {
    tempFiles: [],
    agdaTokens: AVLTree.make(),
    deltas: TokenIntervals.empty,
    loadConverter: None,
    editsSinceLoad: TokenIntervals.empty,
    vscodeTokens: switch vscodeTokensResource {
    | None => Resource.make()
    | Some(resource) => resource
    },
    decorations: Map.make(),
    liveDecorations: 0,
    holes: Map.make(),
    holePositions: Resource.make(),
    onUpdate: Chan.make(),
  }

  let insertWithVSCodeOffsets = (self, token: Token.t<vscodeOffset>) => {
    let existing = self.agdaTokens->AVLTree.find(token.start)
    switch existing {
    | None =>
      self.agdaTokens
      ->AVLTree.insert(token.start, token)
      ->ignore

      // if the token is a Hole, then we need to add it to the holes map
      if token.aspects->Array.some(x => x == Aspect.Hole) {
        self.holes->Map.set(token.start, token)
      }
    | Some(old) =>
      // often the new aspects would look exactly like the old ones
      // don't duplicate them in that case
      let areTheSameTokens =
        old.aspects == token.aspects && old.start == token.start && old.end == token.end

      if !areTheSameTokens {
        // Merge aspects as a set union, never by plain concatenation.
        // Agda sends overlapping annotations, and the same offset can be
        // written several times within a single load, so concatenating
        // accumulates duplicates without bound -- observed in practice as
        // `Function+Deadcode+Function` and `Symbol+Deadcode+Symbol+Symbol`.
        // Union is the right semantics here (rather than replacing) because
        // `reset` clears `agdaTokens` at the start of every load, so the
        // annotations arriving within one load are additive, and a token
        // genuinely can be both e.g. a `Function` and `Deadcode`.
        let newAspects =
          old.aspects == token.aspects
            ? old.aspects
            : token.aspects->Array.reduce(old.aspects, (acc, aspect) =>
                acc->Array.some(x => x == aspect) ? acc : Array.concat(acc, [aspect])
              )

        let new = {
          ...old,
          aspects: newAspects,
        }

        // merge Aspects
        self.agdaTokens->AVLTree.remove(token.start)->ignore
        self.agdaTokens->AVLTree.insert(token.start, new)

        if token.aspects->Array.some(x => x == Aspect.Hole) {
          // if the token is a Hole, then we need to add it to the holes map
          self.holes->Map.set(token.start, token)
        }
      }
    }
  }

  // insert a bunch of Tokens
  // merge Aspects with the existing Token that occupies the same Range
  let insertTokens = (self, editor, tokens: array<Token.t<agdaOffset>>) => {
    let document = editor->VSCode.TextEditor.document
    // Agda's offsets count code points in the text Agda read, which is the text
    // as it was when the request went out. If the user typed while the request
    // was in flight, that is no longer the text on screen. Convert with the
    // table built from the text that was sent, then move the result over the
    // edits made since. Outside a load there is no table and no edits, so this
    // is the plain conversion it always was.
    let offsetConverter = switch self.loadConverter {
    | Some(converter) => converter
    | None => Agda.OffsetConverter.make(Editor.Text.getAll(document))
    }
    let shift = offset => TokenIntervals.translateOffset(self.editsSinceLoad, offset)
    let currentFilepath = document->VSCode.TextDocument.fileName->Parser.Filepath.make

    // An error in an imported file has offsets that mean nothing in this document. Agda 2.7 and
    // 2.8 tell such an error apart only by its note. Agda resolves symlinks in the paths it
    // prints, so compare real paths.
    let realpath = path =>
      path->Parser.Filepath.toString->FS.realpath->Parser.Filepath.make
    let currentRealpath = realpath(currentFilepath)
    let isInThisDocument = (token: Token.t<agdaOffset>) =>
      switch token.note->Option.flatMap(Token.fileOfNote) {
      | None => true
      | Some(filepath) => realpath(filepath) == currentRealpath
      }

    tokens->Array.filter(isInThisDocument)->Array.forEach(token => {
      let start = shift(Agda.OffsetConverter.convert(offsetConverter, token.start))
      let end = shift(Agda.OffsetConverter.convert(offsetConverter, token.end))
      // Same-file source: convert to VSCode now so rebaseTokens can apply VSCode deltas directly.
      // Cross-file source: keep as Agda offset; lookupSrcLoc will convert with the source file's text.
      let source = token.source->Option.map(((filepath, agdaOffset)) =>
        if filepath == currentFilepath {
          (filepath, shift(Agda.OffsetConverter.convert(offsetConverter, agdaOffset - 1)))
        } else {
          (filepath, agdaOffset)
        }
      )
      insertWithVSCodeOffsets(
        self,
        {
          ...token,
          start,
          end,
          source,
        },
      )
    })
  }

  let addEmacsFilePath = (self, filepath) => self.tempFiles->Array.push(TempFile.Emacs(filepath))
  let addJSONFilePath = (self, filepath) => self.tempFiles->Array.push(TempFile.JSON(filepath))

  // read temp files and add Tokens added from "addEmacsFilePath" or "addJSONFilePath"
  let readTempFiles = async (self, editor) => {
    // read and parse and concat them
    let xs = await self.tempFiles->Array.map(TempFile.readAndParse)->Promise.all
    let tokens = xs->Array.map(snd)->Array.flat
    insertTokens(self, editor, tokens)
    self.tempFiles = []
  }

  // The load command saves the document and then sends the request, so the
  // text passed here is exactly the text Agda reads. Note that `reset` runs
  // in the middle of a load, on `ClearHighlighting`, and must leave both of
  // these alone: they describe the load that is still in flight.
  let beginLoad = (self, document) => {
    self.loadConverter = Some(Agda.OffsetConverter.make(Editor.Text.getAll(document)))
    self.editsSinceLoad = TokenIntervals.empty
  }

  let endLoad = self => {
    self.loadConverter = None
    self.editsSinceLoad = TokenIntervals.empty
  }

  let reset = self => {
    // delete all unhandled temp files
    self.tempFiles->Array.forEach(format => {
      let filepath = TempFile.toFilepath(format)
      let uri = VSCode.Uri.file(filepath)
      // Fire-and-forget: start deletion but don't wait for completion
      let _ = FS.delete(uri)
    })

    // reset the AgdaTokens
    self.agdaTokens = AVLTree.make()

    // reset the deltas
    self.deltas = TokenIntervals.empty

    // reset the vscodeTokens (only when it has ever been set)
    if self.vscodeTokens->Resource.isPending {
      ()
    } else {
      self.vscodeTokens->Resource.set([])
    }

    // Remove the decorations from the screen, immediately and
    // unconditionally. Emptying `decorations` alone is not enough: that
    // drops the only references to the decoration types while they are
    // still rendered, so nothing could ever remove them afterwards.
    //
    // `dispose` is used rather than applying empty ranges because `reset`
    // has no `TextEditor` to apply them to, and because disposing removes
    // the decoration from every editor showing the document, not just from
    // whichever editor `state.editor` happens to point at.
    //
    // Without this, decorations only disappear later as a side effect of
    // `generateHighlighting`, so anything that stops that step leaves stale
    // highlighting on screen until the file is closed. v0.5.7 disposed here
    // and could not get stuck; commit 36e49e2c dropped it.
    self.decorations->Map.forEachWithKey((_ranges, decoration) =>
      Editor.Decoration.destroy(decoration)
    )
    self.decorations = Map.make()
    self.liveDecorations = 0
  }

  let destroyUpdateChannel = self => self.onUpdate->Chan.destroy

  let toTokenArray = self => self.agdaTokens->AVLTree.toArray->Array.map(snd)
  let toDecorations = self => self.decorations

  // for goto definition
  let lookupSrcLoc = (self, document, offset): option<
    promise<array<(VSCode.Range.t, string, VSCode.Position.t)>>,
  > => {
    let currentFilepath = document->VSCode.TextDocument.fileName->Parser.Filepath.make
    self.agdaTokens
    ->AVLTree.lowerBound(offset)
    ->Option.flatMap(token => {
      let srcRange = VSCode.Range.make(
        VSCode.TextDocument.positionAt(document, token.start),
        VSCode.TextDocument.positionAt(document, token.end),
      )
      // Keep filepath as Parser.Filepath.t so we can compare it with currentFilepath below.
      token.source->Option.map(((filepath, srcOffset)) => (srcRange, filepath, srcOffset))
    })
    ->Option.map(((srcRange, filepath, srcOffset)) => {
      let filepathStr = Parser.Filepath.toString(filepath)
      VSCode.Workspace.openTextDocumentWithFileName(filepathStr)->Promise.thenResolve(sourceDoc => {
        let position = if filepath == currentFilepath {
          // Same-file: srcOffset is a VSCode 0-based offset (converted at load, rebased on edits)
          VSCode.TextDocument.positionAt(sourceDoc, srcOffset)
        } else {
          // Cross-file: srcOffset is an Agda 1-based offset; convert with the source file's text
          let text = Editor.Text.getAll(sourceDoc)
          let offsetConverter = Agda.OffsetConverter.make(text)
          let vscodeOffset = Agda.OffsetConverter.convert(offsetConverter, srcOffset - 1)
          VSCode.TextDocument.positionAt(sourceDoc, vscodeOffset)
        }
        [(srcRange, filepathStr, position)]
      })
    })
  }

  // definition provider for go-to-definition
  let goToDefinition = (self, document) => (fileName, position) => {
    // only provide source location, when the filename matched
    let currentFileName = document->VSCode.TextDocument.fileName->Parser.Filepath.make
    let normalizedFileName = fileName
    let offset = VSCode.TextDocument.offsetAt(document, position)

    if normalizedFileName == currentFileName {
      self->lookupSrcLoc(document, offset)
    } else {
      None
    }
  }

  // remove decorations from the editor
  let removeDecorations = (self, editor) => {
    // in order to remove decorations, we need to go through all types of decorations and set them empty
    self.decorations
    ->Map.keys
    ->Iterator.toArray
    ->Array.forEach(decoration => {
      // remove the decoration by applying it with an empty array of ranges
      Editor.Decoration.apply(editor, decoration, [])
    })
  }

  // apply decorations to the editor, unless highlighting is disabled
  // (`decorations` is kept up to date either way, so that it can be re-applied
  // when highlighting is enabled again)
  let applyDecorations = (self, editor) =>
    if Config__Highlighting.getEnabled() {
      self.decorations
      ->Map.entries
      ->Iterator.toArray
      ->Array.forEach(((decoration, ranges)) => {
        Editor.Decoration.apply(editor, decoration, ranges)
      })
    }

  // Converts a list of Agda Aspects to a list of VSCode Tokens and decorations
  let convertFromAgdaAspects = xs => {
    let decorations = Map.make()
    let semanticTokens = xs->Array.filterMap(((aspects, range)) => {
      // convert Aspects to TokenType / TokenModifiers / Backgrounds
      let (tokenTypeAndModifiers, emacsDecos) =
        aspects->Array.map(Aspect.toTokenTypeAndModifiersAndDecoration)->Belt.Array.unzip
      let (tokenTypes, tokenModifiers) = tokenTypeAndModifiers->Belt.Array.unzip
      // merge TokenType / TokenModifiers / Backgrounds
      let tokenTypes = tokenTypes->Array.filterMap(x => x)
      let tokenModifiers = tokenModifiers->Array.flat
      emacsDecos->Array.forEach(emacsDeco =>
        switch emacsDeco {
        | None => ()
        | Some(emacsDeco) =>
          let decoration = Highlighting__Decoration.toDecoration(emacsDeco)
          let existingRanges = switch decorations->Map.get(decoration) {
          | None => []
          | Some(ranges) => ranges
          }
          decorations->Map.set(
            decoration,
            [...existingRanges, Highlighting__SemanticToken.SingleLineRange.toVsCodeRange(range)],
          )
        }
      )

      // only 1 TokenType is allowed, so we take the first one
      let semanticToken = tokenTypes[0]->Option.map(tokenType => {
        Highlighting__SemanticToken.range,
        type_: tokenType,
        modifiers: Some(tokenModifiers),
      })
      Some(semanticToken)
    })
    let semanticTokens = semanticTokens->Array.filterMap(x => x)

    (decorations, semanticTokens)
  }

  type action = Remove | Translate(int)

  // Traverse the intervals with a list of tokens with a function to determine what to do with each of them.
  let traverseIntervals = (
    tokens,
    deltas,
    f: ('acc, Token.t<vscodeOffset>, action) => 'acc,
    init: 'acc,
  ) => {
    let rec traverse = (acc, i, intervals, deltaBefore) =>
      switch tokens[i] {
      | None => acc
      | Some(token) =>
        // token WITHIN the rmeoval interval should be removed
        // token AFTER the removal interval should be translated
        switch intervals {
        | TokenIntervals.EOF =>
          //    token    ┣━━━━━━┫
          traverse(f(acc, token, Translate(deltaBefore)), i + 1, intervals, deltaBefore)
        | Replace(removalStart, removeEnd, delta, tail) =>
          if token.end < removalStart {
            //    interval         ┣━━━━━━━━━━━━━━┫
            //    token    ┣━━━━━━┫
            traverse(f(acc, token, Translate(deltaBefore)), i + 1, intervals, deltaBefore)
          } else if token.start < removeEnd {
            //    interval ┣━━━━━━━━━━━━━━┫
            //    token    ┣━━━━━━┫
            // remove this token, move on to the next one
            traverse(f(acc, token, Remove), i + 1, intervals, deltaBefore)
          } else {
            //    interval ┣━━━━━━━━━━━━━━┫ EOF
            //    token                     ┣━━━━━━┫
            // ignore this interval and move on to the next one
            traverse(acc, i, tail, delta)
          }
        }
      }

    traverse(init, 0, deltas, 0)
  }

  // Consume self.deltas once: update every token to its current VSCode offset,
  // drop removed tokens, rebuild holes, then clear deltas.
  // editingFilepath is used to rebase token.source offsets that live in the same file.
  let rebaseTokens = (self, editingFilepath) => {
    // Apply self.deltas to a VSCode 0-based source offset, returning its updated position.
    // Both self.deltas and source offsets are in VSCode (UTF-16) units, so this is exact for
    // all text — ASCII, CRLF, and non-BMP Unicode alike.
    let translateSourceOffset = vscodeOffset =>
      TokenIntervals.translateOffset(self.deltas, vscodeOffset)

    let newAgdaTokens = AVLTree.make()
    let newHoles = Map.make()
    traverseIntervals(
      self->toTokenArray,
      self.deltas,
      ((), token, action) =>
        switch action {
        | Remove => ()
        | Translate(delta) =>
          let newSource = token.source->Option.map(((filepath, srcOffset)) =>
            if filepath == editingFilepath {
              (filepath, translateSourceOffset(srcOffset))
            } else {
              (filepath, srcOffset)
            }
          )
          let rebased = {
            ...token,
            start: token.start + delta,
            end: token.end + delta,
            source: newSource,
          }
          if rebased.aspects->Array.some(x => x == Aspect.Hole) {
            newHoles->Map.set(rebased.start, rebased)
          }
          newAgdaTokens->AVLTree.insert(rebased.start, rebased)->ignore
        },
      (),
    )
    self.agdaTokens = newAgdaTokens
    self.holes = newHoles
    self.deltas = TokenIntervals.empty
  }

  // Generate highlighting from the deltas and agdaTokens
  let generateHighlighting = (self, editor) => {
    let document = editor->VSCode.TextEditor.document

    let (aspects, holePositions) = traverseIntervals(
      self->toTokenArray,
      self.deltas,
      ((acc, holePositions), token, action) =>
        switch action {
        | Remove => // remove this token, move on to the next one
          (acc, holePositions)
        | Translate(delta) =>
          let offsetStart = token.start + delta
          let offsetEnd = token.end + delta
          let range = VSCode.Range.make(
            document->VSCode.TextDocument.positionAt(offsetStart),
            document->VSCode.TextDocument.positionAt(offsetEnd),
          )

          // see if the token is a Hole, then we collect it in the holes array
          if token.aspects->Array.some(x => x == Aspect.Hole) {
            holePositions->Map.set(offsetStart, offsetEnd)
          }
          // split the range in case that it spans multiple lines
          let singleLineRanges = Highlighting__SemanticToken.SingleLineRange.splitRange(
            document,
            range,
          )
          let result = singleLineRanges->Array.map(range => (token.Token.aspects, range))
          ([...acc, ...result], holePositions)
        },
      ([], Map.make()),
    )

    let (decorations, semanticTokens) = convertFromAgdaAspects(aspects)

    // provide the highlighting
    self.vscodeTokens->Resource.set(semanticTokens)

    // set the decorations
    removeDecorations(self, editor)
    self.liveDecorations = self.liveDecorations + Map.size(decorations)
    self.decorations = decorations
    applyDecorations(self, editor)
    // set the holes positions
    self.holePositions->Resource.set(holePositions)

    self.onUpdate->Chan.emit()
  }

  // Update the deltas and generate new tokens
  let applyEdit = (self, editor, event) => {
    let document = editor->VSCode.TextEditor.document
    let editingFilepath = document->VSCode.TextDocument.fileName->Parser.Filepath.make
    let changes =
      event
      ->VSCode.TextDocumentChangeEvent.contentChanges
      ->Array.map(TokenChange.fromTextDocumentContentChangeEvent)

    // update the deltas
    self.deltas = TokenIntervals.applyChanges(self.deltas, changes->Array.toReversed)
    // `rebaseTokens` clears `deltas` below, so a load waiting on an answer
    // keeps its own running total of the edits it has to catch up on.
    if self.loadConverter->Option.isSome {
      self.editsSinceLoad = TokenIntervals.applyChanges(
        self.editsSinceLoad,
        changes->Array.toReversed,
      )
    }
    rebaseTokens(self, editingFilepath)
    let _ = generateHighlighting(self, editor)
  }

  // Calculate the original offset from the deltas
  let toOriginalOffset = (self, offset) =>
    traverseIntervals(
      self->toTokenArray,
      self.deltas,
      (acc, token, action) =>
        switch action {
        | Remove => acc // the offset is not within this removal interval, so we ignore it
        | Translate(delta) =>
          if offset >= token.start + delta && offset < token.end + delta {
            // the offset is within this token, so we restore it to the original offset by subtracting the delta
            Some(offset - delta)
          } else {
            // the offset is not within this token, so we ignore it
            acc
          }
        },
      None,
    )

  let onUpdate = self => self.onUpdate

  let getVSCodeTokens = self => self.vscodeTokens
  let getHolePositionsFromLoad = self => self.holePositions
  let getHoles = self => {
    self.holes
  }
  let getHolesSorted = self =>
    self.holes
    ->Map.values
    ->Iterator.toArray
    ->Array.toSorted((x, y) => Int.compare(x.start, y.start))

  let deltasLength = self => TokenIntervals.length(self.deltas)

  let liveDecorationTypes = self => self.liveDecorations
}

include Module
