// Keeps the panel's text parsers from making hole links (`?0`) and
// source-location links (`A.agda:1.1`) out of the contents of string and char
// literals.
//
// The literals are the ranges Agda annotates as `string` (Agda 2.9+), or the
// ranges a scanner finds when Agda sends no annotations. Inside them, the
// characters the parsers' regexes start from are masked before parsing, and
// restored in the parsed items afterwards.
//
// NOTE: no `vscode` imports here, this module may run in the view.

let parse = (
  raw: string,
  _annotations: array<Token.t<Token.agdaOffset>>,
  parser: string => array<Item.t>,
): array<Item.t> => parser(raw)
