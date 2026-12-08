// Resolves the CSS for the panel's `agda-aspect-*` classes from a color theme
// and the user's color settings, the way VS Code styles the same semantic tokens.
//
// NOTE: no `vscode` imports here, the theme files are read through `read`.

type theme = {
  // URI string of the theme's JSON file
  location: string,
  // the name the theme is selected by in `workbench.colorTheme`
  settingsId: string,
  // "vs", "vs-dark", "hc-black" or "hc-light"
  uiTheme: string,
}

// `read` gets a URI string and returns the file's text
let make = async (
  ~theme as _: theme,
  ~read as _: string => promise<string>,
  ~tokenColorCustomizations as _: option<JSON.t>,
  ~semanticTokenColorCustomizations as _: option<JSON.t>,
  ~semanticHighlighting as _: [#on | #off | #configuredByTheme],
): string => ""
