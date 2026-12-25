// An error, a warning or running info from the Agda Language Server
type t = {
  text: string,
  // 0-based code-point offsets into `text`, as in `Response.DisplayInfo`
  annotations: array<Token.t<Token.agdaOffset>>,
}

let decode: JsonCombinators.Json.Decode.t<t> = {
  open JsonCombinators.Json.Decode
  string->map(text => {text, annotations: []})
}
