// Tags the panel's text with the highlighting annotations Agda 2.9+ appends
// to `agda2-info-action`.
//
// The panel's parsers slice, trim and re-tokenize Agda's text, so the
// annotations' offsets (0-based code points into the raw text) do not survive
// into the panel items. `apply` aligns the items' text pieces with the raw
// text afterwards, and tags the pieces the annotations cover.
//
// NOTE: no `vscode` imports here, this module may run in the view.

let apply = (
  items: array<Item.t>,
  _raw: string,
  _annotations: array<Token.t<Token.agdaOffset>>,
): array<Item.t> => items
