// An error, a warning or running info from the Agda Language Server
type t = {
  text: string,
  // 0-based code-point offsets into `text`, as in `Response.DisplayInfo`
  annotations: array<Token.t<Token.agdaOffset>>,
}

// [start, end, aspect names, definition site, URL]
let decodeAnnotation: JsonCombinators.Json.Decode.t<Token.t<Token.agdaOffset>> = {
  open JsonCombinators.Json.Decode
  Util.Decode.tuple5(
    int,
    int,
    array(string),
    option(pair(string, int)),
    option(string),
  )->map(((start, end, aspects, source, url)): Token.t<Token.agdaOffset> => {
    start,
    end,
    // drop aspect names agda-mode does not know, as `Response.parse` does
    aspects: aspects->Array.filterMap(Highlighting__AgdaAspect.parseKnown),
    isTokenBased: false,
    note: None,
    source: source->Option.map(((filepath, offset)) => (Parser.Filepath.make(filepath), offset)),
    url,
  })
}

let decode: JsonCombinators.Json.Decode.t<t> = {
  open JsonCombinators.Json.Decode
  // ALS v12 and older send only the text, later ALS sends [text, annotations]
  oneOf([
    pair(string, array(decodeAnnotation))->map(((text, annotations)) => {text, annotations}),
    string->map(text => {text, annotations: []}),
  ])
}
