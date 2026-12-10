// Resolves the CSS for the panel's `agda-aspect-*` classes from a color theme
// and the user's color settings, the way VS Code styles the same semantic tokens.
//
// NOTE: no `vscode` imports here, the theme files are read through `read`.

module ColorThemeData = Highlighting__ThemeResolver
module Aspect = Highlighting__AgdaAspect
module SemanticToken = Highlighting__SemanticToken

type theme = {
  // URI string of the theme's JSON file
  location: string,
  // the name the theme is selected by in `workbench.colorTheme`
  settingsId: string,
  // "vs", "vs-dark", "hc-black" or "hc-light"
  uiTheme: string,
}

// every aspect, in the order the CSS lists them
let aspects: array<Aspect.t> = [
  Hole,
  Comment,
  Keyword,
  String,
  Number,
  Symbol,
  PrimitiveType,
  Pragma,
  Background,
  Markup,
  Error,
  ErrorWarning,
  DottedPattern,
  UnsolvedMeta,
  UnsolvedConstraint,
  TerminationProblem,
  PositivityProblem,
  Deadcode,
  ShadowingInTelescope,
  CoverageProblem,
  IncompletePattern,
  TypeChecks,
  MissingDefinition,
  InstanceProblem,
  CosmeticProblem,
  CatchallClause,
  ConfluenceProblem,
  Bound,
  Generalizable,
  ConstructorInductive,
  ConstructorCoInductive,
  Datatype,
  Field,
  Function,
  Module,
  Postulate,
  Primitive,
  Record,
  Argument,
  Macro,
  Operator,
]

// the custom modifiers agda-mode gives its semantic tokens
let registerModifiers = () => {
  let registry = ColorThemeData.TokenClassificationRegistry.get()
  let registered = registry->ColorThemeData.TokenClassificationRegistry.getTokenModifiers
  [SemanticToken.TokenModifier.Agda, Primitive, CoInductive]->Array.forEach(modifier => {
    let id = SemanticToken.TokenModifier.toString(modifier)
    if !(registered->Array.some(registered => registered.id == id)) {
      registry->ColorThemeData.TokenClassificationRegistry.registerTokenModifier(id, id)
    }
  })
}

// The TextMate scopes that color a token when the theme has no semantic color
// for it, in the order they are tried.
// Mirrors `contributes.semanticTokenScopes` in package.json, which only the editor reads.
let fallbackScopes = [
  ("enumMember.agda", ["constant.other", "variable.other.enummember"]),
  (
    "variable.agda",
    [
      // Not a real scope: package.json colors it, in `configurationDefaults`, for
      // the themes whose parameter color is close to plain text.
      "agda.bound",
      "variable.parameter",
      "variable.other.readwrite",
      "entity.name.variable",
    ],
  ),
]

// the registry keeps duplicates, so the scopes are registered only once
let fallbackScopesRegistered = ref(false)

let registerFallbackScopes = () =>
  if !fallbackScopesRegistered.contents {
    fallbackScopesRegistered := true
    let registry = ColorThemeData.TokenClassificationRegistry.get()
    fallbackScopes->Array.forEach(((selector, scopes)) =>
      registry->ColorThemeData.TokenClassificationRegistry.registerTokenStyleDefault(
        registry->ColorThemeData.TokenClassificationRegistry.parseTokenSelector(selector),
        {scopesToProbe: scopes->Array.map(scope => [scope])},
      )
    )
  }

// the CSS rule of an aspect, or `None` if the theme defines no style for it
let rule = (themeData, aspect) => {
  let ((tokenType, modifiers), _) = Aspect.toTokenTypeAndModifiersAndDecoration(aspect)
  tokenType->Option.flatMap(tokenType =>
    themeData
    ->ColorThemeData.getTokenStyleMetadata(
      SemanticToken.TokenType.toString(tokenType),
      modifiers->Array.map(SemanticToken.TokenModifier.toString),
      "agda",
    )
    ->Option.flatMap(style => {
      // foreground index 0 means no color
      let color =
        style.foreground
        ->Option.flatMap(index => index == 0 ? None : themeData->ColorThemeData.tokenColorMap->Array.get(index))
        ->Option.map(color => "color: " ++ color ++ ";")
      let bold = style.bold->Option.map(bold => "font-weight: " ++ (bold ? "bold" : "normal") ++ ";")
      let italic =
        style.italic->Option.map(italic => "font-style: " ++ (italic ? "italic" : "normal") ++ ";")
      let decoration = switch (style.underline, style.strikethrough) {
      | (None, None) => None
      | (underline, strikethrough) =>
        let lines = [
          underline == Some(true) ? Some("underline") : None,
          strikethrough == Some(true) ? Some("line-through") : None,
        ]->Array.filterMap(x => x)
        Some("text-decoration: " ++ (lines == [] ? "none" : lines->Array.join(" ")) ++ ";")
      }
      let declarations = [color, bold, italic, decoration]->Array.filterMap(x => x)
      declarations == []
        ? None
        : Some(
            ".agda-aspect-" ++
            Aspect.toAgdaName(aspect) ++
            " { " ++
            declarations->Array.join(" ") ++ " }",
          )
    })
  )
}

// `read` gets a URI string and returns the file's text
let make = async (
  ~theme: theme,
  ~read: string => promise<string>,
  ~tokenColorCustomizations: option<JSON.t>,
  ~semanticTokenColorCustomizations: option<JSON.t>,
  ~semanticHighlighting: [#on | #off | #configuredByTheme],
): string => {
  registerModifiers()
  registerFallbackScopes()
  let themeData = ColorThemeData.fromExtensionTheme(
    {
      id: theme.settingsId,
      label: theme.settingsId,
      path: theme.location,
      uiTheme: theme.uiTheme,
    },
    theme.location,
  )
  await themeData->ColorThemeData.ensureLoaded({readExtensionResource: read})
  tokenColorCustomizations->Option.forEach(customizations =>
    themeData->ColorThemeData.setCustomTokenColors(customizations)
  )
  themeData->ColorThemeData.setCustomSemanticTokenColors(semanticTokenColorCustomizations)
  let enabled = switch semanticHighlighting {
  | #on => true
  | #off => false
  | #configuredByTheme => themeData->ColorThemeData.semanticHighlighting
  }
  enabled ? aspects->Array.filterMap(aspect => rule(themeData, aspect))->Array.join("\n") : ""
}
