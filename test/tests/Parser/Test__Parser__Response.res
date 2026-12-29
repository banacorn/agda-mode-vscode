open Mocha
open! Test__Parser__SExpression
open Test__Util

// [SExpression] -> [Response.Prioritized.t]
let toPrioritizedResponses = exprs =>
  // keeping the successful parsing result
  // Assert.fail on the failed ones
  exprs
  ->Array.map(Response.Prioritized.parse)
  ->Array.map(x =>
    switch x {
    | Error(e) =>
      Assert.fail(Parser.Error.toString(e))
      []
    | Ok(v) => [v]
    }
  )
  ->Array.flat

// parses a single wire line into one S-expression, failing the test if it doesn't
let parseSingle = wire =>
  switch Parser.SExpression.parse(wire) {
  | [Ok(sexpr)] => sexpr
  | _ =>
    Assert.fail("expected a single successfully parsed S-expression")
    Parser.SExpression.L([])
  }

describe("when parsing a response containing an escaped string value", () => {
  // #342: `Parser.SExpression.parse` now correctly decodes the doubled
  // backslash-n on the wire into literal backslash+n text (a string value's
  // own embedded newline), not a real line break -- but `Response.parse`
  // still runs several of its payloads through the now-redundant
  // `Parser.unescapeEOL`, which blindly turns ANY backslash+n text into a
  // real newline, silently undoing the fix for these exact cases. Each of
  // the 3 call sites in `Response.res` is a separately reachable corruption:
  // Agda can send a String value containing an embedded newline through any
  // of `*Goal type etc.*`-style info actions, `*Type-checking*` progress
  // messages, or `agda2-verbose` debug messages.
  it(
    "should preserve a string value's own embedded newline as literal text, not turn it into a real line break",
    () => {
      // the same real `*Goal type etc.*` response Agda 2.8.0 sends for
      //   test : "a\nb" ≡ "a\nb"
      // captured verbatim via `agda --interaction`.
      let wire = "(agda2-info-action \"*Goal type etc.*\" \"Goal: \\\"a\\\\nb\\\" ≡ \\\"a\\\\nb\\\"\\n————————————————————————————————————————————————————————————\" nil)"
      let actual = Response.parse(parseSingle(wire))
      let expected = Ok(
        Response.DisplayInfo(
          GoalType(
            "Goal: \"a\\nb\" ≡ \"a\\nb\"\n————————————————————————————————————————————————————————————",
          ),
          [],
        ),
      )
      Assert.deepStrictEqual(actual, expected)
    },
  )

  it(
    "should preserve an embedded newline in a *Type-checking* progress message",
    () => {
      // wire: (agda2-info-action "*Type-checking*" "x\\ny" t)
      let wire = "(agda2-info-action \"*Type-checking*\" \"x\\\\ny\" t)"
      let actual = Response.parse(parseSingle(wire))
      let expected = Ok(Response.RunningInfo(1, "x\\ny", []))
      Assert.deepStrictEqual(actual, expected)
    },
  )

  it(
    "should preserve an embedded newline in an agda2-verbose message",
    () => {
      // wire: (agda2-verbose "x\\ny")
      let wire = "(agda2-verbose \"x\\\\ny\")"
      let actual = Response.parse(parseSingle(wire))
      let expected = Ok(Response.RunningInfo(2, "x\\ny", []))
      Assert.deepStrictEqual(actual, expected)
    },
  )
})

describe("when parsing an agda2-info-action response", () => {
  // Agda 2.9+ appends highlighting annotations to `agda2-info-action`, after
  // the append flag. Their offsets are 0-based code points into the text.
  // These wires are what Agda 2.9.0 sends for `Q.agda`, captured verbatim via
  // `agda --interaction` (only the file path is shortened).
  it("should parse the annotations of agda2-info-action", () => {
    let inferredType = "(agda2-info-action \"*Inferred Type*\" \"N\" nil '(0 1 (function) nil nil (\"/a/Q.agda\" . 22)))"
    Assert.deepStrictEqual(
      Response.parse(parseSingle(inferredType)),
      Ok(
        Response.DisplayInfo(
          InferredType("N"),
          [
            {
              start: 0,
              end: 1,
              aspects: [Highlighting__AgdaAspect.Function],
              isTokenBased: false,
              note: None,
              source: Some((Parser.Filepath.make("/a/Q.agda"), 22)),
              url: None,
            },
          ],
        ),
      ),
    )

    let allGoals = "(agda2-info-action \"*All Goals*\" \"?0 : N\" nil '(0 1 (symbol) t) '(5 6 (function) nil nil (\"/a/Q.agda\" . 22)))"
    Assert.deepStrictEqual(
      Response.parse(parseSingle(allGoals)),
      Ok(
        Response.DisplayInfo(
          AllGoalsWarnings("*All Goals*", "?0 : N"),
          [
            {
              start: 0,
              end: 1,
              aspects: [Highlighting__AgdaAspect.Symbol],
              isTokenBased: false,
              note: None,
              source: None,
              url: None,
            },
            {
              start: 5,
              end: 6,
              aspects: [Highlighting__AgdaAspect.Function],
              isTokenBased: false,
              note: None,
              source: Some((Parser.Filepath.make("/a/Q.agda"), 22)),
              url: None,
            },
          ],
        ),
      ),
    )

    // Agda 2.8 sends no annotations
    let withoutAnnotations = "(agda2-info-action \"*Inferred Type*\" \"N → N\" nil)"
    Assert.deepStrictEqual(
      Response.parse(parseSingle(withoutAnnotations)),
      Ok(Response.DisplayInfo(InferredType("N → N"), [])),
    )
  })

  // Agda 2.9 annotates warning names with a `url` aspect, which agda-mode does not know as an aspect
  it("should keep the url of agda2-info-action annotations but drop unknown aspect names", () => {
    let warning = "(agda2-info-action \"*All Goals*\" \"-W[no]UnreachableClauses\" nil '(6 24 (url \"https://agda.readthedocs.io/\") t))"
    Assert.deepStrictEqual(
      Response.parse(parseSingle(warning)),
      Ok(
        Response.DisplayInfo(
          AllGoalsWarnings("*All Goals*", "-W[no]UnreachableClauses"),
          [
            {
              start: 6,
              end: 24,
              aspects: [],
              isTokenBased: false,
              note: None,
              source: None,
              url: Some("https://agda.readthedocs.io/"),
            },
          ],
        ),
      ),
    )
  })

  // what Agda 2.9.0 sends for `debugPrint` at verbosity 1 and 2 (`Running.agda`
  // in problems.md #3), captured via `agda --interaction`, path shortened
  it("should parse the annotations of running-info and agda2-verbose messages", () => {
    let token: Token.t<Token.agdaOffset> = {
      start: 0,
      end: 1,
      aspects: [Highlighting__AgdaAspect.Datatype],
      isTokenBased: false,
      note: None,
      source: Some((Parser.Filepath.make("/a/Running.agda"), 122)),
      url: None,
    }
    let runningInfo = "(agda2-info-action \"*Type-checking*\" \"N\" t '(0 1 (datatype) t nil (\"/a/Running.agda\" . 122)))"
    Assert.deepStrictEqual(
      Response.parse(parseSingle(runningInfo)),
      Ok(Response.RunningInfo(1, "N", [token])),
    )
    let verbose = "(agda2-verbose \"N\" '(0 1 (datatype) t nil (\"/a/Running.agda\" . 122)))"
    Assert.deepStrictEqual(
      Response.parse(parseSingle(verbose)),
      Ok(Response.RunningInfo(2, "N", [token])),
    )
  })
})

describe("when parsing an agda2-status-action response", () => {
  // `Status(checked, displayImplicit, displayIrrelevant)`
  let check = (flags, expected) =>
    it(
      "should parse \"" ++ flags ++ "\"",
      () => {
        let actual = Response.parse(parseSingle("(agda2-status-action \"" ++ flags ++ "\")"))
        Assert.deepStrictEqual(actual, Ok(expected))
      },
    )

  check("", Response.Status(false, false, false))
  check("Checked", Response.Status(true, false, false))
  check("ShowImplicit", Response.Status(false, true, false))
  check("ShowIrrelevant", Response.Status(false, false, true))
  check("Checked,ShowImplicit", Response.Status(true, true, false))
  check("Checked,ShowImplicit,ShowIrrelevant", Response.Status(true, true, true))
})

describe("when decoding a ResponseStatus from the Agda Language Server", () => {
  let check = (contents, expected) =>
    it(
      "should decode " ++ contents,
      () => {
        let json = JSON.parseExn(`{"tag": "ResponseStatus", "contents": ${contents}}`)
        let actual = JsonCombinators.Json.Decode.decode(
          json,
          Connection__Endpoint__ALS.ALSResponse.decode((_, _) => ()),
        )
        Assert.deepStrictEqual(
          actual,
          Ok(Connection__Endpoint__ALS.ALSResponse.ResponseNonLast(expected)),
        )
      },
    )

  // current ALS: two flags, irrelevant arguments unknown
  check("[false, false]", Response.Status(false, false, false))
  check("[true, false]", Response.Status(true, false, false))
  check("[false, true]", Response.Status(false, true, false))
  check("[true, true]", Response.Status(true, true, false))
  // future ALS: three flags
  check("[false, false, true]", Response.Status(false, false, true))
  check("[true, false, true]", Response.Status(true, false, true))
  check("[true, true, true]", Response.Status(true, true, true))
})

describe("when decoding a highlighting response from the Agda Language Server", () => {
  let check = (tag, contents, expected) =>
    it(
      "should decode " ++ tag ++ " " ++ contents,
      () => {
        let json = JSON.parseExn(`{"tag": "${tag}", "contents": ${contents}}`)
        let actual = JsonCombinators.Json.Decode.decode(
          json,
          Connection__Endpoint__ALS.ALSResponse.decode((_, _) => ()),
        )
        Assert.deepStrictEqual(
          actual,
          Ok(Connection__Endpoint__ALS.ALSResponse.ResponseNonLast(expected)),
        )
      },
    )

  let directFor = target => Response.HighlightingInfoDirect(
    true,
    [
      {
        Token.start: 9,
        end: 19,
        aspects: [Highlighting__AgdaAspect.Keyword],
        isTokenBased: false,
        note: None,
        source: None,
        url: None,
      },
    ],
    target,
  )
  let direct = directFor(None)
  let indirect = Response.HighlightingInfoIndirectJSON("/tmp/agda2-mode123.json", None)

  // ALS v11 and older: the bare payload
  check(
    "ResponseHighlightingInfoDirect",
    `[true, [[10, 20, ["keyword"], false, null, null]]]`,
    direct,
  )
  check("ResponseHighlightingInfoIndirect", `"/tmp/agda2-mode123.json"`, indirect)
  // later ALS: the payload and the target file
  check(
    "ResponseHighlightingInfoDirect",
    `[[true, [[10, 20, ["keyword"], false, null, null]]], null]`,
    direct,
  )
  check("ResponseHighlightingInfoIndirect", `["/tmp/agda2-mode123.json", null]`, indirect)
  check(
    "ResponseHighlightingInfoDirect",
    `[[true, [[10, 20, ["keyword"], false, null, null]]], "/path/Broken.agda"]`,
    directFor(Some("/path/Broken.agda")),
  )
  check(
    "ResponseHighlightingInfoIndirect",
    `["/tmp/agda2-mode123.json", "/path/Broken.agda"]`,
    Response.HighlightingInfoIndirectJSON("/tmp/agda2-mode123.json", Some("/path/Broken.agda")),
  )
})

describe("when parsing the highlighting replies of Agda 2.9", () => {
  // Agda 2.9 puts the file the highlighting is for, or `nil` for the current
  // document, before the flag of a direct reply and after the path of an indirect one
  let check = (description, wire, expected) =>
    it(description, () => Assert.deepStrictEqual(Response.parse(parseSingle(wire)), Ok(expected)))

  let annotations = [
    {
      Token.start: 33,
      end: 36,
      aspects: [Highlighting__AgdaAspect.Error],
      isTokenBased: false,
      note: None,
      source: None,
      url: None,
    },
  ]

  check(
    "should keep the target of a direct reply",
    `(agda2-highlight-add-annotations "/path/Broken.agda" 'nil '(34 37 (error)))`,
    Response.HighlightingInfoDirect(true, annotations, Some("/path/Broken.agda")),
  )
  check(
    "should read the flag after the target of a direct reply",
    `(agda2-highlight-add-annotations nil 'remove '(34 37 (error)))`,
    Response.HighlightingInfoDirect(false, annotations, None),
  )
  check(
    "should keep the target of an indirect reply",
    `(agda2-highlight-load-and-delete-action "/tmp/agda2-mode123" "/path/Broken.agda")`,
    Response.HighlightingInfoIndirect("/tmp/agda2-mode123", Some("/path/Broken.agda")),
  )
})

describe("when parsing responses", () =>
  Golden.getGoldenFilepathsSync("../../../../test/tests/Parser/Response")->Array.forEach(filepath =>
    Async.it(
      "should golden test " ++ filepath,
      async () => {
        let raw = await Golden.readFile(filepath)
        raw
        ->Golden.map(parseSExpression([], ...))
        ->Golden.map(toPrioritizedResponses)
        ->Golden.map(Strings.unlinesWith(Response.Prioritized.toString, ...))
        ->Golden.compare
      },
    )
  )
)
