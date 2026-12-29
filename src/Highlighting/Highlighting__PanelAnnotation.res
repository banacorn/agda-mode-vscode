// Tags the panel's text with the highlighting annotations Agda 2.9+ appends
// to `agda2-info-action`.
//
// The panel's parsers slice, trim and re-tokenize Agda's text, so the
// annotations' offsets (0-based code points into the raw text) do not survive
// into the panel items. `apply` aligns the items' text pieces with the raw
// text afterwards, and tags the pieces the annotations cover with
// `agda-aspect-<Agda's name for the aspect>`. Of the aspects with a semantic
// token type, only the first one is used, as the editor does in `Tokens.res`
// (`tokenTypes[0]`), so that their CSS rules do not compete. The aspects with
// no token type are all used.
//
// Text covered by an annotation with a `url` becomes a `Link.Url` to that
// address, and text covered by an annotation with a definition site becomes a
// `Link.Definition` to it. Where several such annotations cover a character,
// the first one wins. A warning-documentation `url` gets its anchor's case
// back from the text it covers, as a workaround for Agda before 2.10 (see
// `restoreAnchorCase`).
//
// NOTE: no `vscode` imports here, this module may run in the view.

// WORKAROUND for agda/agda#9007: Agda before 2.10 lowercases the anchor of
// warning-documentation URLs (`#cmdoption-arg-unreachableclauses` for the
// page's `#cmdoption-arg-UnreachableClauses`), and anchors are case-sensitive.
// The annotation covers the warning name in its own case, so the anchor is
// rebuilt from `text` when the two match ignoring case; any other URL is kept.
// Remove this once Agda 2.10 is the oldest supported version.
let restoreAnchorCase = (url, text) => {
  let marker = "#cmdoption-arg-"
  switch String.indexOf(url, marker) {
  | -1 => url
  | index =>
    let anchor = String.sliceToEnd(url, ~start=index + String.length(marker))
    if String.toLowerCase(anchor) == String.toLowerCase(text) {
      String.slice(url, ~start=0, ~end=index) ++ marker ++ text
    } else {
      url
    }
  }
}

// the last element satisfying `f`
let findLast = (xs, f) => {
  let reversed = Array.copy(xs)
  Array.reverse(reversed)
  reversed->Array.find(f)
}

let isWhitespace = c => RegExp.test(%re("/\s/"), c)

// characters that end a name: whitespace and brackets
let isBoundaryChar = c => isWhitespace(c) || c == "(" || c == ")" || c == "{" || c == "}"

// the location regex of `RichText.parse`, searching from `lastIndex`
let locationRegex = () =>
  RegExp.fromStringWithFlags(
    "([^\\(\\)\\s]+\\:(?:\\d+[,\\.]\\d+\\-\\d+[,\\.]\\d+|\\d+[,\\.]\\d+\\-\\d+|\\d+[,\\.]\\d+))",
    ~flags="g",
  )

module Aligner = {
  type t = {
    raw: string,
    // the classes of the annotations covering each UTF-16 code unit of `raw`
    classes: array<array<string>>,
    // the link target of each UTF-16 code unit of `raw`, if any
    targets: array<option<Link.t>>,
    mutable cursor: int,
  }

  let make = (raw, annotations: array<Token.t<Token.agdaOffset>>) => {
    let length = String.length(raw)
    let classes = Array.fromInitializer(~length, _ => [])
    let targets: array<option<Link.t>> = Array.fromInitializer(~length, _ => None)
    let converter = Agda.OffsetConverter.makeForMessage(raw)
    annotations->Array.forEach(annotation => {
      let start = Agda.OffsetConverter.convert(converter, annotation.start)
      let end = Agda.OffsetConverter.convert(converter, annotation.end)
      // keep only the first aspect with a token type
      let typed = ref(false)
      let aspects = annotation.aspects->Array.filter(aspect => {
        let ((tokenType, _), _) = Highlighting__AgdaAspect.toTokenTypeAndModifiersAndDecoration(
          aspect,
        )
        switch tokenType {
        | None => true
        | Some(_) if typed.contents => false
        | Some(_) =>
          typed := true
          true
        }
      })
      let names =
        aspects->Array.map(aspect =>
          "agda-aspect-" ++ Highlighting__AgdaAspect.toAgdaName(aspect)
        )
      let target = switch (annotation.url, annotation.source) {
      | (Some(url), _) =>
        Some(Link.Url(restoreAnchorCase(url, String.slice(raw, ~start, ~end))))
      | (None, Some((file, offset))) =>
        Some(Link.Definition(Parser.Filepath.toString(file), offset))
      | (None, None) => None
      }
      for i in start to end - 1 {
        switch classes[i] {
        | Some(existing) =>
          names->Array.forEach(name =>
            if !Array.includes(existing, name) {
              existing->Array.push(name)
            }
          )
        | None => ()
        }
        // `targets[i]` would nest the option, so read the slot directly
        if i >= 0 && i < length && Array.getUnsafe(targets, i) == None && target != None {
          targets[i] = target
        }
      }
    })
    {raw, classes, targets, cursor: 0}
  }

  let charAt = (self, i) => String.charAt(self.raw, i)
  let length = self => String.length(self.raw)

  // is position `i` of `raw` the start/end of `raw` or next to a boundary character?
  let boundaryBefore = (self, i) => i == 0 || isBoundaryChar(self->charAt(i - 1))
  let boundaryAfter = (self, i) => i >= self->length || isBoundaryChar(self->charAt(i))

  let skipWhitespace = self =>
    while self.cursor < self->length && isWhitespace(self->charAt(self.cursor)) {
      self.cursor = self.cursor + 1
    }

  // Matches `s` against `raw` from `from`: non-whitespace characters exactly,
  // any whitespace run in `s` against any non-empty whitespace run in `raw`.
  // Returns the raw positions of the matched characters of `s`, and for every
  // prefix that matched as a whole step, its length and the raw position after
  // it, longest last. A prefix's raw positions are the first `length` positions.
  let matchSteps = (self, s, from): (array<int>, array<(int, int)>) => {
    let steps = []
    let positions = []
    let i = ref(0)
    let j = ref(from)
    let failed = ref(false)
    let sLength = String.length(s)
    while !failed.contents && i.contents < sLength {
      let c = String.charAt(s, i.contents)
      if isWhitespace(c) {
        if j.contents < self->length && isWhitespace(self->charAt(j.contents)) {
          let start = j.contents
          while i.contents < sLength && isWhitespace(String.charAt(s, i.contents)) {
            positions->Array.push(start)
            i := i.contents + 1
          }
          while j.contents < self->length && isWhitespace(self->charAt(j.contents)) {
            j := j.contents + 1
          }
          steps->Array.push((Array.length(positions), j.contents))
        } else {
          failed := true
        }
      } else if j.contents < self->length && self->charAt(j.contents) == c {
        positions->Array.push(j.contents)
        i := i.contents + 1
        j := j.contents + 1
        steps->Array.push((Array.length(positions), j.contents))
      } else {
        failed := true
      }
    }
    (positions, steps)
  }

  // the raw positions of the longest prefix step satisfying `f`, and the raw position after it
  let lastStep = ((positions, steps), f) =>
    steps
    ->findLast(f)
    ->Option.map(((length, after)) => (Array.slice(positions, ~start=0, ~end=length), after))

  // the whole of `s` matched from `from`
  let matchWhole = (self, s, from) =>
    if s == "" {
      Some(([], from))
    } else {
      self
      ->matchSteps(s, from)
      ->lastStep(((length, _)) => length == String.length(s))
    }

  let startsWithBoundary = s => s != "" && isBoundaryChar(String.charAt(s, 0))
  let endsWithBoundary = s => s != "" && isBoundaryChar(String.charAt(s, String.length(s) - 1))

  // the first whole match of `s` at or after the cursor, at name boundaries
  let findLater = (self, s) => {
    let result = ref(None)
    let p = ref(self.cursor)
    while result.contents == None && p.contents < self->length {
      switch self->matchWhole(s, p.contents) {
      | Some((positions, after))
        if (startsWithBoundary(s) || self->boundaryBefore(p.contents)) &&
          (endsWithBoundary(s) || self->boundaryAfter(after)) =>
        result := Some((positions, after))
      | _ => ()
      }
      p := p.contents + 1
    }
    result.contents
  }

  // splits `s` into text pieces of equal classes and link target, given its characters' raw positions
  let tag = (self, s, classNames, positions: array<int>) => {
    let pieces: array<(string, array<string>, option<Link.t>)> = []
    positions->Array.forEachWithIndex((position, i) => {
      let classes = self.classes[position]->Option.getOr([])
      // `targets[position]` would nest the option; positions come from matching `raw`
      let target = Array.getUnsafe(self.targets, position)
      let c = String.charAt(s, i)
      switch pieces->Array.pop {
      | Some((text, last, lastTarget)) if last == classes && lastTarget == target =>
        pieces->Array.push((text ++ c, last, lastTarget))
      | Some(previous) =>
        pieces->Array.push(previous)
        pieces->Array.push((c, classes, target))
      | None => pieces->Array.push((c, classes, target))
      }
    })
    pieces->Array.map(((text, classes, target)) => (
      text,
      Array.concat(classNames, classes),
      target,
    ))
  }

  // joins adjacent pieces of equal classes and link target
  let merge = (pieces: array<(string, array<string>, option<Link.t>)>) => {
    let merged = []
    pieces->Array.forEach(((text, classes, target)) =>
      switch merged->Array.pop {
      | Some((previous, last, lastTarget)) if last == classes && lastTarget == target =>
        merged->Array.push((previous ++ text, last, lastTarget))
      | Some(previous) =>
        merged->Array.push(previous)
        merged->Array.push((text, classes, target))
      | None => merged->Array.push((text, classes, target))
      }
    )
    merged
  }

  let rec text = (self, s, classNames): array<RichText.Inline.t> =>
    if s == "" {
      // nothing to align
      [RichText.Inline.Text(s, classNames)]
    } else {
      self->textNonEmpty(s, classNames)
    }
  and textNonEmpty = (self, s, classNames): array<RichText.Inline.t> => {
    if !isWhitespace(String.charAt(s, 0)) {
      self->skipWhitespace
    }
    let untagged = s => [(s, classNames, None)]
    let pieces = switch self->matchWhole(s, self.cursor) {
    // (a) a whole match at the cursor
    | Some((positions, after)) =>
      self.cursor = after
      Some(self->tag(s, classNames, positions))
    | None =>
      // (b) the longest prefix matched at the cursor that ends at a name boundary
      let prefix =
        self
        ->matchSteps(s, self.cursor)
        ->lastStep(((_, after)) => self->boundaryAfter(after))
      switch prefix {
      | Some((positions, after)) =>
        self.cursor = after
        let length = Array.length(positions)
        Some(
          Array.concat(
            self->tag(String.slice(s, ~start=0, ~end=length), classNames, positions),
            untagged(String.sliceToEnd(s, ~start=length)),
          ),
        )
      | None =>
        switch self->findLater(s) {
        // (c) the first later whole match at name boundaries
        | Some((positions, after)) =>
          self.cursor = after
          Some(self->tag(s, classNames, positions))
        | None =>
          // (d) the longest suffix that starts at a name boundary inside `s`
          let result = ref(None)
          let k = ref(1)
          while result.contents == None && k.contents < String.length(s) {
            let atBoundary =
              isBoundaryChar(String.charAt(s, k.contents - 1)) &&
              !isWhitespace(String.charAt(s, k.contents))
            if atBoundary {
              let suffix = String.sliceToEnd(s, ~start=k.contents)
              switch self->findLater(suffix) {
              | Some((positions, after)) =>
                self.cursor = after
                result :=
                  Some(
                    Array.concat(
                      untagged(String.slice(s, ~start=0, ~end=k.contents)),
                      self->tag(suffix, classNames, positions),
                    ),
                  )
              | None => ()
              }
            }
            k := k.contents + 1
          }
          result.contents
        }
      }
    }
    switch pieces {
    | Some(pieces) =>
      pieces
      ->merge
      ->Array.map(((s, cs, target)) =>
        switch target {
        | Some(target) => RichText.Inline.Link(target, [RichText.Inline.Text(s, cs)], [])
        | None => RichText.Inline.Text(s, cs)
        }
      )
    | None => [RichText.Inline.Text(s, classNames)]
    }
  }

  let rec inlines = (self, xs: array<RichText.Inline.t>): array<RichText.Inline.t> =>
    xs
    ->Array.map(x =>
      switch x {
      | RichText.Inline.Text(s, classNames) => self->text(s, classNames)
      | Icon(_, _) => [x]
      | Link(_, _, _) =>
        // its text is rendered from the parsed range, move past the raw location instead
        let regex = locationRegex()
        RegExp.setLastIndex(regex, self.cursor)
        switch RegExp.exec(regex, self.raw) {
        | Some(result) =>
          let matched = RegExp.Result.fullMatch(result)
          self.cursor = RegExp.Result.index(result) + String.length(matched)
        | None => ()
        }
        [x]
      | Hole(i) =>
        self->skipWhitespace
        let hole = "?" ++ string_of_int(i)
        if String.startsWithFrom(self.raw, hole, self.cursor) {
          self.cursor = self.cursor + String.length(hole)
        }
        [x]
      | Horz(xss) => [Horz(xss->Array.map(xs => self->inlines(xs)))]
      | Vert(xss) => [Vert(xss->Array.map(xs => self->inlines(xs)))]
      | Parn(xs) => [Parn(self->inlines(xs))]
      | PrHz(xss) => [PrHz(xss->Array.map(xs => self->inlines(xs)))]
      }
    )
    ->Array.flat

  let richText = (self, RichText.RichText(xs)) => RichText.RichText(self->inlines(xs))

  let item = (self, x: Item.t): Item.t =>
    switch x {
    | Labeled(label, style, body, raw, range) =>
      // the parsers drop labels like "Goal:" from the text
      self->skipWhitespace
      let dropped = label ++ ":"
      if String.startsWithFrom(self.raw, dropped, self.cursor) {
        self.cursor = self.cursor + String.length(dropped)
      }
      Labeled(label, style, self->richText(body), raw, range)
    | Unlabeled(body, raw, range) => Unlabeled(self->richText(body), raw, range)
    | Header(title) =>
      // move past the divider the header was made from
      switch String.indexOfFrom(self.raw, "———— " ++ title ++ " ", self.cursor) {
      | -1 => ()
      | index =>
        self.cursor = switch String.indexOfFrom(self.raw, "\n", index) {
        | -1 => self->length
        | newline => newline
        }
      }
      x
    }
}

let apply = (
  items: array<Item.t>,
  raw: string,
  annotations: array<Token.t<Token.agdaOffset>>,
): array<Item.t> =>
  if annotations == [] {
    items
  } else {
    let aligner = Aligner.make(raw, annotations)
    items->Array.map(item => aligner->Aligner.item(item))
  }

// a text without the label its item will have. `apply` expects a labeled item's
// label to be missing from its text, and would skip a leading "Warning:" in `raw`
let applyToRichText = (
  body: RichText.t,
  raw: string,
  annotations: array<Token.t<Token.agdaOffset>>,
): RichText.t =>
  if annotations == [] {
    body
  } else {
    Aligner.make(raw, annotations)->Aligner.richText(body)
  }

// the items for Agda's text `raw` shown as is, such as running info in the
// panel and the debug buffer, tagged and linked with its annotations
let applyToText = (raw: string, annotations: array<Token.t<Token.agdaOffset>>): array<Item.t> =>
  apply([Item.plainText(raw)], raw, annotations)
