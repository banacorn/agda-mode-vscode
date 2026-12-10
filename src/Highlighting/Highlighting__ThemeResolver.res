// Bindings to VS Code's color theme resolver, copied into `asset/themeResolver.js`.
// Theme locations are URI strings.

type themeExtensionPoint = {
  id: string,
  label: string,
  path: string,
  uiTheme: string,
}

type resourceLoader = {readExtensionResource: string => promise<string>}

// `undefined` fields are not defined by the theme
type tokenStyle = {
  foreground: option<int>,
  bold: option<bool>,
  italic: option<bool>,
  underline: option<bool>,
  strikethrough: option<bool>,
}

type t

@module("./../../../../asset/themeResolver.js") @scope("ColorThemeData")
external fromExtensionTheme: (themeExtensionPoint, string) => t = "fromExtensionTheme"

@send external ensureLoaded: (t, resourceLoader) => promise<unit> = "ensureLoaded"
@send external setCustomTokenColors: (t, JSON.t) => unit = "setCustomTokenColors"
@send
external setCustomSemanticTokenColors: (t, option<JSON.t>) => unit = "setCustomSemanticTokenColors"
@send
external getTokenStyleMetadata: (t, string, array<string>, string) => option<tokenStyle> =
  "getTokenStyleMetadata"
@get external tokenColorMap: t => array<string> = "tokenColorMap"
@get external semanticHighlighting: t => bool = "semanticHighlighting"

module TokenClassificationRegistry = {
  type t
  type modifier = {id: string}
  type selector
  // each probe is a list of scopes; the first probe the theme colors is used
  type tokenStyleDefaults = {scopesToProbe: array<array<string>>}
  @module("./../../../../asset/themeResolver.js")
  external get: unit => t = "getTokenClassificationRegistry"
  @send external getTokenModifiers: t => array<modifier> = "getTokenModifiers"
  @send external registerTokenModifier: (t, string, string) => unit = "registerTokenModifier"
  @send external parseTokenSelector: (t, string) => selector = "parseTokenSelector"
  @send
  external registerTokenStyleDefault: (t, selector, tokenStyleDefaults) => unit =
    "registerTokenStyleDefault"
}
