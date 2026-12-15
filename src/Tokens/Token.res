// Pure token data types and parsing logic
// Extracted from Tokens.res for better modularity

module Aspect = Highlighting__AgdaAspect

// phantom types for differentiating offsets counted by Agda and VSCode
type agdaOffset
type vscodeOffset

type filepath = string

type t<'a> = {
  // start/end are VSCode (UTF-16) offsets after insertTokens converts them from Agda offsets.
  // They are kept current by rebaseTokens after every edit.
  start: int,
  end: int,
  aspects: array<Aspect.t>, // a list of names of aspects
  isTokenBased: bool,
  note: option<string>,
  // The defining module and offset of the definition.
  // Same-file definitions: offset is a VSCode (UTF-16) offset (converted at load, rebased on edit).
  // Cross-file definitions: offset is an Agda 1-based offset (converted at use time in lookupSrcLoc).
  source: option<(Parser.Filepath.t, int)>,
  // the address of Agda 2.9's `url` aspect, set only on info-action annotations
  url: option<string>,
}

let toStringWithoutOffsets = self =>
  self.aspects->Util.Pretty.array(Aspect.toString) ++
    switch self.source {
    | None => ""
    | Some((_s, i)) => " [src: " ++ string_of_int(i) ++ "]"
    } ++
    switch self.url {
    | None => ""
    | Some(url) => " [url: " ++ url ++ "]"
    }

let toString = self =>
  "(" ++
  string_of_int(self.start) ++
  ", " ++
  string_of_int(self.end) ++
  ") " ++
  toStringWithoutOffsets(self)

// the address after Agda 2.9's `url` aspect, as in `(url "https://…")`
let urlOf = (aspects: Parser.SExpression.t): option<string> => {
  let atoms = Parser.SExpression.flatten(aspects)
  switch atoms->Array.indexOf("url") {
  | -1 => None
  | i => atoms[i + 1]
  }
}

// The file an error's note locates it in, from the location the note starts with:
// `<path>:4,5-8` in Agda 2.7, `<path>:4.5-8: error: …` since 2.8
let fileOfNote = (note: string): option<Parser.Filepath.t> =>
  switch %re("/^(.+):\d+[.,]\d+/")->RegExp.exec(note) {
  | Some(result) =>
    RegExp.Result.matches(result)[0]->Option.map(path => Parser.Filepath.make(path))
  | None => None
  }

// Parse token from SExpression, with `aspect` parsing each aspect name (`None` drops it)
let parseWith = (~aspect: string => option<Aspect.t>, x: Parser.SExpression.t): option<
  t<agdaOffset>,
> => {
  open Parser.SExpression
  switch x {
  | A(_) => None
  | L(xs) =>
    switch xs {
    | [A(start'), A(end'), aspects, _, _, L([A(filepath), _, A(index')])] =>
      int_of_string_opt(start')->Option.flatMap(start =>
        int_of_string_opt(end')->Option.flatMap(end =>
          int_of_string_opt(index')->Option.map(
            index => {
              start: start - 1,
              end: end - 1,
              aspects: flatten(aspects)->Array.filterMap(aspect),
              isTokenBased: false, // NOTE: fix this
              note: None, // NOTE: fix this
              source: Some((Parser.Filepath.make(filepath), index)),
              url: urlOf(aspects),
            },
          )
        )
      )

    | [A(start'), A(end'), aspects] =>
      int_of_string_opt(start')->Option.flatMap(start =>
        int_of_string_opt(end')->Option.map(end => {
          start: start - 1,
          end: end - 1,
          aspects: flatten(aspects)->Array.filterMap(aspect),
          isTokenBased: false, // NOTE: fix this
          note: None, // NOTE: fix this
          source: None,
          url: urlOf(aspects),
        })
      )
    | [A(start'), A(end'), aspects, _] =>
      int_of_string_opt(start')->Option.flatMap(start =>
        int_of_string_opt(end')->Option.map(end => {
          start: start - 1,
          end: end - 1,
          aspects: flatten(aspects)->Array.filterMap(aspect),
          isTokenBased: false, // NOTE: fix this
          note: None, // NOTE: fix this
          source: None,
          url: urlOf(aspects),
        })
      )
    // an error: its note is the message, and it has no definition site
    | [A(start'), A(end'), aspects, _, A(note)] =>
      int_of_string_opt(start')->Option.flatMap(start =>
        int_of_string_opt(end')->Option.map(end => {
          start: start - 1,
          end: end - 1,
          aspects: flatten(aspects)->Array.filterMap(aspect),
          isTokenBased: false, // NOTE: fix this
          note: Some(note),
          source: None,
          url: urlOf(aspects),
        })
      )
    | _ => None
    }
  }
}

// Parse token from SExpression; unknown aspect names become `Operator`
let parse: Parser.SExpression.t => option<t<agdaOffset>> = x =>
  parseWith(~aspect=x => Some(Aspect.parse(x)), x)

// Parse direct highlighting tokens from SExpression array
let parseDirectHighlightings: array<Parser.SExpression.t> => array<t<agdaOffset>> = tokens =>
  tokens->Array.sliceToEnd(~start=2)->Array.map(parse)->Array.filterMap(x => x)

// JSON decoder for token
let decodeToken: JsonCombinators.Json.Decode.t<t<agdaOffset>> = {
  open JsonCombinators.Json.Decode
  Util.Decode.tuple6(
    int,
    int,
    array(string),
    bool,
    option(string),
    option(pair(string, int)),
  )->map(((start, end, aspects, isTokenBased, note, source)) => {
    start: start - 1,
    end: end - 1,
    aspects: aspects->Array.map(Aspect.parse),
    isTokenBased,
    note,
    source: source->Option.map(((filepath, offset)) => (Parser.Filepath.make(filepath), offset)),
    url: None,
  })
}

// JSON decoder for highlighting info response
let decodeResponseHighlightingInfoDirect = {
  open JsonCombinators.Json.Decode
  pair(bool, array(decodeToken))->map(((keepHighlighting, xs)) => (keepHighlighting, xs))
}