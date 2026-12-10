open Mocha

// In-memory theme files, keyed by URI string
let files = (~semanticHighlighting) =>
  Dict.fromArray([
    (
      "memory:/t/main.json",
      `{
        "name": "Test Theme",
        "include": "base.json",
        "semanticHighlighting": ${semanticHighlighting ? "true" : "false"},
        "semanticTokenColors": {
          "function": "#111111",
          "function:agda": "#222222",
          "enumMember": {"foreground": "#333333", "italic": true},
          "*.coInductive": "#444444"
        }
      }`,
    ),
    (
      "memory:/t/base.json",
      `{
        "tokenColors": [
          {"scope": "entity.name.type", "settings": {"foreground": "#666666"}}
        ]
      }`,
    ),
  ])

let read = (files, uri) =>
  switch files->Dict.get(uri) {
  | Some(text) => Promise.resolve(text)
  | None => Promise.reject(Failure("no such file: " ++ uri))
  }

let theme: Highlighting__ThemeStyle.theme = {
  location: "memory:/t/main.json",
  settingsId: "Test Theme",
  uiTheme: "vs-dark",
}

let make = (
  ~semanticHighlightingInTheme=true,
  ~tokenColorCustomizations=None,
  ~semanticTokenColorCustomizations=None,
  ~semanticHighlighting=#on,
) =>
  Highlighting__ThemeStyle.make(
    ~theme,
    ~read=read(files(~semanticHighlighting=semanticHighlightingInTheme), ...),
    ~tokenColorCustomizations,
    ~semanticTokenColorCustomizations,
    ~semanticHighlighting,
  )

// the CSS lines of these classes, in the order they appear
let linesOf = (css, classNames) =>
  css
  ->String.split("\n")
  ->Array.filter(line => classNames->Array.some(name => String.startsWith(line, "." ++ name ++ " ")))

describe("Highlighting__ThemeStyle.make", () => {
  Async.it("should resolve semantic rules, modifiers and TextMate fallbacks", async () => {
    let css = await make()
    Assert.deepStrictEqual(
      linesOf(
        css,
        ["agda-aspect-function", "agda-aspect-coinductiveconstructor", "agda-aspect-datatype"],
      ),
      [
        ".agda-aspect-coinductiveconstructor { color: #444444; font-style: italic; }",
        ".agda-aspect-datatype { color: #666666; }",
        ".agda-aspect-function { color: #222222; }",
      ],
    )
  })

  Async.it("should follow the user's semantic token color customizations", async () => {
    let customizations = JSON.parseExn(
      `{"[Test Theme]": {"rules": {"function:agda": "#555555"}}}`,
    )
    let css = await make(~semanticTokenColorCustomizations=Some(customizations))
    Assert.deepStrictEqual(
      linesOf(css, ["agda-aspect-function"]),
      [".agda-aspect-function { color: #555555; }"],
    )
  })

  Async.it("should follow the user's token color customizations", async () => {
    let customizations = JSON.parseExn(
      `{"textMateRules": [{"scope": "entity.name.type", "settings": {"foreground": "#777777"}}]}`,
    )
    let css = await make(~tokenColorCustomizations=Some(customizations))
    Assert.deepStrictEqual(
      linesOf(css, ["agda-aspect-datatype"]),
      [".agda-aspect-datatype { color: #777777; }"],
    )
  })

  Async.it("should return no CSS when semantic highlighting is off", async () => {
    Assert.deepStrictEqual(await make(~semanticHighlighting=#off), "")
  })

  Async.it(
    "should return no CSS when semantic highlighting is configured by a theme that turns it off",
    async () => {
      Assert.deepStrictEqual(
        await make(~semanticHighlightingInTheme=false, ~semanticHighlighting=#configuredByTheme),
        "",
      )
    },
  )
})

// The TextMate scopes agda-mode adds as fallbacks for themes without a semantic
// color. These lists check both package.json (the editor) and ThemeStyle (the
// panel), so that the two cannot drift apart.
let constructorScopes = ["constant.other", "variable.other.enummember"]
let variableScopes = [
  "agda.bound",
  "variable.parameter",
  "variable.other.readwrite",
  "entity.name.variable",
]

describe("fallback scopes", () => {
  // the scopes of `selector` in `contributes.semanticTokenScopes` of package.json
  let contributedScopes = async (selector): option<array<string>> => {
    let packageJson = await Test__Util.File.read(
      Test__Util.Path.toAbsolute("../../../../package.json"),
    )
    let field = (json, name) => json->JSON.Decode.object->Option.flatMap(Dict.get(_, name))
    packageJson
    ->JSON.parseExn
    ->field("contributes")
    ->Option.flatMap(field(_, "semanticTokenScopes"))
    ->Option.flatMap(JSON.Decode.array)
    ->Option.flatMap(Array.get(_, 0))
    ->Option.flatMap(field(_, "scopes"))
    ->Option.flatMap(field(_, selector))
    ->Option.flatMap(JSON.Decode.array)
    ->Option.map(scopes => scopes->Array.filterMap(JSON.Decode.string))
  }

  // the CSS lines for a theme that colors only `scopes` without the first
  // `skipped` ones: the first scope is #111111, the second #222222, and so on
  let linesWithout = async (scopes, ~skipped, classNames) => {
    let tokenColors =
      scopes
      ->Array.mapWithIndex((scope, index) => {
        let color = "#" ++ Int.toString(index + 1)->String.repeat(6)
        `{"scope": "${scope}", "settings": {"foreground": "${color}"}}`
      })
      ->Array.sliceToEnd(~start=skipped)
      ->Array.join(", ")
    let location = "memory:/t/fallback.json"
    let css = await Highlighting__ThemeStyle.make(
      ~theme={location, settingsId: "Fallback Theme", uiTheme: "vs-dark"},
      ~read=read(Dict.fromArray([(location, `{"tokenColors": [${tokenColors}]}`)]), ...),
      ~tokenColorCustomizations=None,
      ~semanticTokenColorCustomizations=None,
      ~semanticHighlighting=#on,
    )
    linesOf(css, classNames)
  }

  Async.it("should list the constructor scopes in package.json", async () => {
    Assert.deepStrictEqual(await contributedScopes("enumMember.agda"), Some(constructorScopes))
  })

  Async.it(
    "should color constructors with the first of their scopes that the theme has",
    async () => {
      let lines = skipped =>
        linesWithout(
          constructorScopes,
          ~skipped,
          ["agda-aspect-inductiveconstructor", "agda-aspect-coinductiveconstructor"],
        )
      Assert.deepStrictEqual(
        await Promise.all([lines(0), lines(1)]),
        [
          [
            ".agda-aspect-inductiveconstructor { color: #111111; }",
            ".agda-aspect-coinductiveconstructor { color: #111111; }",
          ],
          [
            ".agda-aspect-inductiveconstructor { color: #222222; }",
            ".agda-aspect-coinductiveconstructor { color: #222222; }",
          ],
        ],
      )
    },
  )

  Async.it("should list the variable scopes in package.json", async () => {
    Assert.deepStrictEqual(await contributedScopes("variable.agda"), Some(variableScopes))
  })

  Async.it(
    "should color variables with the first of their scopes that the theme has",
    async () => {
      let lines = skipped =>
        linesWithout(
          variableScopes,
          ~skipped,
          ["agda-aspect-bound", "agda-aspect-generalizable"],
        )
      Assert.deepStrictEqual(
        await Promise.all([lines(0), lines(1), lines(2), lines(3)]),
        [
          [
            ".agda-aspect-bound { color: #111111; }",
            ".agda-aspect-generalizable { color: #111111; }",
          ],
          [
            ".agda-aspect-bound { color: #222222; }",
            ".agda-aspect-generalizable { color: #222222; }",
          ],
          [
            ".agda-aspect-bound { color: #333333; }",
            ".agda-aspect-generalizable { color: #333333; }",
          ],
          [
            ".agda-aspect-bound { color: #444444; }",
            ".agda-aspect-generalizable { color: #444444; }",
          ],
        ],
      )
    },
  )
})
