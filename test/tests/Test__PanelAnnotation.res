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
let function = ["agda-aspect-function"]

describe("Highlighting__PanelAnnotation.apply", () => {
  it("(a) should tag the goal and the context entry's type, but not the unannotated name", () => {
    // what Agda 2.9.0 sends for `Goal type etc.`
    let raw = "Goal: N\n———— Context " ++ String.repeat("—", 47) ++ "\nx : N"
    let items = Emacs__Parser2.parseGoalType(raw)->Emacs__Parser2.render
    let annotations = [annotation(6, 7, Function), annotation(73, 74, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Labeled("Goal", "special", RichText.RichText([text("N", function)]), None, None),
        Item.Unlabeled(
          RichText.RichText([text("x", []), text(" : ", []), text("N", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(b) should split a text piece where annotations start and end", () => {
    let raw = "N → N"
    let annotations = [annotation(0, 1, Function), annotation(4, 5, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([text("N", function), text(" → ", []), text("N", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(c) should align a payload Agda wrapped across lines", () => {
    // Agda.Expr.parse collapses the line break and its indentation to one space
    let raw = "Goal: N →\n      N"
    let items = Emacs__Parser2.parseGoalType(raw)->Emacs__Parser2.render
    let annotations = [annotation(6, 7, Function), annotation(16, 17, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Labeled(
          "Goal",
          "special",
          RichText.RichText([text("N", function), text(" → ", []), text("N", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(d) should convert code-point offsets past a non-BMP character", () => {
    // "𝔹" is 1 code point but 2 UTF-16 code units
    let raw = "𝔹 → N"
    let annotations = [annotation(4, 5, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, annotations),
      [Item.Unlabeled(RichText.RichText([text("𝔹 → ", []), text("N", function)]), None, None)],
    )
  })

  it("(d2) should count a CRLF as two characters", () => {
    // Agda folds a CRLF into one character when it reads a file, not in its messages
    let raw = "a\r\nN b"
    let annotations = [annotation(3, 4, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([text("a\r\n", []), text("N", function), text(" b", [])]),
          None,
          None,
        ),
      ],
    )
  })

  it("(e) should leave holes untouched", () => {
    // what Agda 2.9.0 sends for `All Goals`
    let raw = "?0 : N"
    let items = Emacs__Parser2.parseAllGoalsWarnings("*All Goals*", raw)->Emacs__Parser2.render
    let annotations = [annotation(0, 1, Symbol), annotation(5, 6, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([RichText.Inline.Hole(0), text(" : ", []), text("N", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(f) should skip the dropped label before matching the goal", () => {
    // the "a" in "Goal" is not the goal
    let raw = "Goal: a"
    let items = Emacs__Parser2.parseGoalType(raw)->Emacs__Parser2.render
    let annotations = [annotation(6, 7, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [Item.Labeled("Goal", "special", RichText.RichText([text("a", function)]), None, None)],
    )
  })

  it("(f2) should match a text piece's own leading space after a hole", () => {
    let raw = "Goal: ?0 → N"
    let items = Emacs__Parser2.parseGoalType(raw)->Emacs__Parser2.render
    let annotations = [annotation(11, 12, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Labeled(
          "Goal",
          "special",
          RichText.RichText([RichText.Inline.Hole(0), text(" → ", []), text("N", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(g) should move past a location link before matching the text after it", () => {
    let raw = "/a/A.agda:8.1-9.16: error: loop in f"
    let items = Emacs__Parser2.parseError(raw)->Emacs__Parser2.render
    let annotations = [annotation(35, 36, Function)]
    let link = RichText.Inline.Link(
      Link.SrcLoc(Common.AgdaRange.Range(
        Some("/a/A.agda"),
        [
          {
            start: {line: 8, col: 1, pos: 0},
            end_: {line: 9, col: 16, pos: 0},
          },
        ],
      )),
      [RichText.Inline.Icon("link", []), text("/a/A.agda:8,1-9,16", [])],
      ["component-hole"],
    )
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Labeled(
          "Error",
          "error",
          RichText.RichText([text("", []), link, text(": error: loop in ", []), text("f", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(h) should tag the prefix of a piece the parser appended text to", () => {
    // Search About renders the first line as "Definitions about ℕ:"
    let raw = "Definitions about ℕ\n  f : ℕ"
    let items = Emacs__Parser2.parseAndRenderSearchAbout(raw)
    let annotations = [annotation(18, 19, Function), annotation(26, 27, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([text("Definitions about ", []), text("ℕ", function), text(":", [])]),
          None,
          None,
        ),
        Item.Unlabeled(
          RichText.RichText([text("f", []), text(" : ", []), text("ℕ", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(i) should tag the suffix of a piece the parser rewrote", () => {
    // Search About renders a search with no results as "There are no definitions about ℕ"
    let raw = "Definitions about ℕ"
    let items = Emacs__Parser2.parseAndRenderSearchAbout(raw)
    let annotations = [annotation(18, 19, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([text("There are no definitions about ", []), text("ℕ", function)]),
          None,
          None,
        ),
      ],
    )
  })

  it("(j) should move past a section's divider before matching its rows", () => {
    // the row repeats the section's title, which also appears in the divider
    let raw = "Goal: N\n———— Constraints " ++ String.repeat("—", 7) ++ "\nConstraints ?0 N"
    let items = Emacs__Parser2.parseGoalType(raw)->Emacs__Parser2.render
    let annotations = [annotation(48, 49, Function)]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply(items, raw, annotations),
      [
        Item.Labeled("Goal", "special", RichText.RichText([text("N", [])]), None, None),
        Item.Header("Constraints"),
        Item.Unlabeled(
          RichText.RichText([
            text("Constraints ", []),
            RichText.Inline.Hole(0),
            text(" ", []),
            text("N", function),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("(k) should tag an operator with only its first aspect that has a token type", () => {
    let raw = "x ≡ x"
    // what Agda sends for `≡`: the name kind, then `operator`
    let operator: Token.t<Token.agdaOffset> = {
      start: 2,
      end: 3,
      aspects: [Datatype, Operator],
      isTokenBased: false,
      note: None,
      source: None,
      url: None,
    }
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, [operator]),
      [
        Item.Unlabeled(
          RichText.RichText([
            text("x ", []),
            text("≡", ["agda-aspect-datatype"]),
            text(" x", []),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("(l) should link the text a url annotation covers", () => {
    let raw = "warning: -W[no]UnreachableClauses"
    // what Agda 2.9 sends for a warning name: no aspect, only its documentation address
    let url: Token.t<Token.agdaOffset> = {
      start: 9,
      end: 33,
      aspects: [],
      isTokenBased: false,
      note: None,
      source: None,
      url: Some("https://agda.readthedocs.io/"),
    }
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, [url]),
      [
        Item.Unlabeled(
          RichText.RichText([
            text("warning: ", []),
            RichText.Inline.Link(
              Link.Url("https://agda.readthedocs.io/"),
              [text("-W[no]UnreachableClauses", [])],
              [],
            ),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("(m) should link a name to its definition site", () => {
    let raw = "N → N"
    // `Filepath.make` uses the platform's separators, so this is `\a\Q.agda` on Windows
    let file = Parser.Filepath.make("/a/Q.agda")
    let annotations = [
      {...annotation(0, 1, Function), source: Some((file, 22))},
      annotation(4, 5, Function),
    ]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([
            RichText.Inline.Link(
              Link.Definition(Parser.Filepath.toString(file), 22),
              [text("N", function)],
              [],
            ),
            text(" → ", []),
            text("N", function),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("(n) should restore the case of a documentation anchor Agda lowercases before 2.10 (agda/agda#9007)", () => {
    let raw = "warning: -W[no]UnreachableClauses"
    // what Agda 2.9.0 sends: the anchor in lowercase, covering the warning name in its own case
    let url: Token.t<Token.agdaOffset> = {
      start: 15,
      end: 33,
      aspects: [],
      isTokenBased: false,
      note: None,
      source: None,
      url: Some(
        "https://agda.readthedocs.io/en/v2.9.0/tools/command-line-options.html#cmdoption-arg-unreachableclauses",
      ),
    }
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.apply([Item.plainText(raw)], raw, [url]),
      [
        Item.Unlabeled(
          RichText.RichText([
            text("warning: -W[no]", []),
            RichText.Inline.Link(
              Link.Url(
                "https://agda.readthedocs.io/en/v2.9.0/tools/command-line-options.html#cmdoption-arg-UnreachableClauses",
              ),
              [text("UnreachableClauses", [])],
              [],
            ),
          ]),
          None,
          None,
        ),
      ],
    )
  })

  it("(o) should tag and link running info shown as plain text", () => {
    // what Agda 2.9.0 sends for `debugPrint` (`Running.agda` in problems.md #3)
    let raw = "N"
    // `Filepath.make` uses the platform's separators, so this is `\a\Running.agda` on Windows
    let file = Parser.Filepath.make("/a/Running.agda")
    let annotations = [{...annotation(0, 1, Datatype), source: Some((file, 122))}]
    Assert.deepStrictEqual(
      Highlighting__PanelAnnotation.applyToText(raw, annotations),
      [
        Item.Unlabeled(
          RichText.RichText([
            RichText.Inline.Link(
              Link.Definition(Parser.Filepath.toString(file), 122),
              [text("N", ["agda-aspect-datatype"])],
              [],
            ),
          ]),
          None,
          None,
        ),
      ],
    )
  })
})
