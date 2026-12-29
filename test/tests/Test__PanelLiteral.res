open Mocha

// An annotation as `Response.parse` makes it from Agda 2.9's info action:
// 0-based code-point offsets into the raw text.
let annotation = (start, end, aspect): Token.t<Token.agdaOffset> => {
  start,
  end,
  aspects: [aspect],
  isTokenBased: false,
  note: None,
  source: None,
  url: None,
}

let text = (s, classNames) => RichText.Inline.Text(s, classNames)
let string = ["agda-aspect-string"]
let function = ["agda-aspect-function"]

// parses `raw` as the panel does, then tags it with the annotations
let parseAndTag = (raw, annotations, parser) =>
  Highlighting__PanelLiteral.parse(raw, annotations, parser)->Highlighting__PanelAnnotation.apply(
    raw,
    annotations,
  )

let parseGoalType = raw => Emacs__Parser2.parseGoalType(raw)->Emacs__Parser2.render
let parseError = raw => Emacs__Parser2.parseError(raw)->Emacs__Parser2.render

// what Agda 2.9.0 sends for `Goal type etc.` on `f : "?0" ≡ "?0"`
let goalRaw = `Goal: "?0" ≡ "?0"`

// what Agda 2.9.0 sends for the error in `f : "a" ≡ "A.agda:1.1"; f = refl`, with the path shortened
// (joined with "\n", because a multi-line literal has CRLFs in a Windows checkout)
let errorRaw = [
  `/a/LocationString.agda:6.5-9: error: [UnequalTerms]`,
  `The terms`,
  `  "a"`,
  `and`,
  `  "A.agda:1.1"`,
  `are not equal at type String`,
  `when checking that the expression refl has type "a" ≡ "A.agda:1.1"`,
]->Array.join("\n")

// the link to the genuine location at the start of `errorRaw`
let errorLink = RichText.Inline.Link(
  Link.SrcLoc(Common.AgdaRange.Range(
    Some("/a/LocationString.agda"),
    [
      {
        start: {line: 6, col: 5, pos: 0},
        end_: {line: 6, col: 9, pos: 0},
      },
    ],
  )),
  [RichText.Inline.Icon("link", []), text("/a/LocationString.agda:6,5-9", [])],
  ["component-hole"],
)

describe("Highlighting__PanelLiteral.parse with annotations", () => {
  it("should not make a hole link out of a string literal", () => {
    let annotations = [annotation(6, 10, String), annotation(11, 12, Function), annotation(13, 17, String)]
    Assert.deepStrictEqual(
      parseAndTag(goalRaw, annotations, parseGoalType),
      [
        Item.Labeled(
          "Goal",
          "special",
          RichText.RichText([
            text(`"?0"`, string),
            text(" ", []),
            text("≡", function),
            text(" ", []),
            text(`"?0"`, string),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("should not make a location link out of a string literal", () => {
    let annotations = [
      annotation(64, 67, String),
      annotation(74, 86, String),
      annotation(164, 167, String),
      annotation(170, 182, String),
    ]
    Assert.deepStrictEqual(
      parseAndTag(errorRaw, annotations, parseError),
      [
        Item.Labeled(
          "Error",
          "error",
          RichText.RichText([
            text("", []),
            errorLink,
            text(": error: [UnequalTerms]\nThe terms\n  ", []),
            text(`"a"`, string),
            text("\nand\n  ", []),
            text(`"A.agda:1.1"`, string),
            text("\nare not equal at type String\nwhen checking that the expression refl has type ", []),
            text(`"a"`, string),
            text(" ≡ ", []),
            text(`"A.agda:1.1"`, string),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("should count a CRLF before a string literal as two characters", () => {
    let annotations = [annotation(7, 14, String)]
    Assert.deepStrictEqual(
      parseAndTag(
        "x\r\n\r\n\r\n\"a:1.1\"",
        annotations,
        Emacs__Parser2.parseAndRenderTextWithLocation,
      ),
      [
        Item.Unlabeled(
          RichText.RichText([text("x\r\n\r\n\r\n", []), text(`"a:1.1"`, string)]),
          None,
          None,
        ),
      ],
    )
  })
})

describe("Highlighting__PanelLiteral.parse without annotations", () => {
  it("should not make a hole link out of a string literal", () => {
    Assert.deepStrictEqual(
      parseAndTag(goalRaw, [], parseGoalType),
      [Item.Labeled("Goal", "special", RichText.string(`"?0" ≡ "?0"`), None, None)],
    )
  })

  it("should not make a location link out of a string literal", () => {
    Assert.deepStrictEqual(
      parseAndTag(errorRaw, [], parseError),
      [
        Item.Labeled(
          "Error",
          "error",
          RichText.RichText([
            text("", []),
            errorLink,
            text(
              ": error: [UnequalTerms]\nThe terms\n  \"a\"\nand\n  \"A.agda:1.1\"\nare not equal at type String\nwhen checking that the expression refl has type \"a\" ≡ \"A.agda:1.1\"",
              [],
            ),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("should not open a string literal at the quote of a char literal", () => {
    // `'"'` is a char literal: `"?0"` after it is a string, `?1` is a hole
    Assert.deepStrictEqual(
      parseAndTag(`Goal: f '"' "?0" ?1`, [], parseGoalType),
      [
        Item.Labeled(
          "Goal",
          "special",
          RichText.RichText([text(`f '"' "?0" `, []), RichText.Inline.Hole(1)]),
          None,
          None,
        ),
      ],
    )
  })
})
