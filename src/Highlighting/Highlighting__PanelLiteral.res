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

// what `?` and `:` become inside literals: noncharacters, one UTF-16 code unit each
let maskedQuestionMark = "﷐"
let maskedColon = "﷑"

// the UTF-16 ranges of the literals Agda annotates; Agda tags string and char literals `string`
let fromAnnotations = (raw, annotations: array<Token.t<Token.agdaOffset>>) => {
  let converter = Agda.OffsetConverter.make(raw)
  annotations
  ->Array.filter(annotation => annotation.aspects->Array.includes(Highlighting__AgdaAspect.String))
  ->Array.map(annotation => (
    Agda.OffsetConverter.convert(converter, annotation.start),
    Agda.OffsetConverter.convert(converter, annotation.end),
  ))
}

// replaces `?` and `:` inside the ranges
let mask = (raw, ranges: array<(int, int)>) => {
  let chars = Array.fromInitializer(~length=String.length(raw), i => String.charAt(raw, i))
  ranges->Array.forEach(((start, end)) =>
    for i in start to end - 1 {
      switch chars[i] {
      | Some("?") => chars[i] = maskedQuestionMark
      | Some(":") => chars[i] = maskedColon
      | _ => ()
      }
    }
  )
  chars->Array.join("")
}

let unmaskString = s =>
  s
  ->String.replaceAll(maskedQuestionMark, "?")
  ->String.replaceAll(maskedColon, ":")

let rec unmaskInline = (x: RichText.Inline.t): RichText.Inline.t =>
  switch x {
  | Text(s, classNames) => Text(unmaskString(s), classNames)
  | Icon(_, _) => x
  | Link(range, xs, classNames) => Link(range, xs->Array.map(unmaskInline), classNames)
  | Hole(_) => x
  | Horz(xss) => Horz(xss->Array.map(xs => xs->Array.map(unmaskInline)))
  | Vert(xss) => Vert(xss->Array.map(xs => xs->Array.map(unmaskInline)))
  | Parn(xs) => Parn(xs->Array.map(unmaskInline))
  | PrHz(xss) => PrHz(xss->Array.map(xs => xs->Array.map(unmaskInline)))
  }

let unmaskRichText = (RichText.RichText(xs)) => RichText.RichText(xs->Array.map(unmaskInline))

// restores every `?` and `:` that `mask` replaced
let unmask = (x: Item.t): Item.t =>
  switch x {
  | Labeled(label, style, body, raw, range) =>
    Labeled(
      unmaskString(label),
      style,
      unmaskRichText(body),
      raw->Option.map(unmaskString),
      range,
    )
  | Unlabeled(body, raw, range) => Unlabeled(unmaskRichText(body), raw->Option.map(unmaskString), range)
  | Header(title) => Header(unmaskString(title))
  }

let parse = (
  raw: string,
  annotations: array<Token.t<Token.agdaOffset>>,
  parser: string => array<Item.t>,
): array<Item.t> =>
  if String.includes(raw, maskedQuestionMark) || String.includes(raw, maskedColon) {
    // unmasking would change these characters too
    parser(raw)
  } else {
    parser(mask(raw, fromAnnotations(raw, annotations)))->Array.map(unmask)
  }
