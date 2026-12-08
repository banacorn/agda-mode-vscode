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
