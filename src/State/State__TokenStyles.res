// Resolves the CSS for the panel's `agda-aspect-*` classes from the active
// color theme and the user's color settings, and sends it to the panel.

type languageScope = {languageId: string}

@module("vscode") @scope("workspace")
external configurationForLanguage: (string, languageScope) => VSCode.WorkspaceConfiguration.t =
  "getConfiguration"

let configuration = section => VSCode.Workspace.getConfiguration(Some(section), None)

// the shape of the theme contributions in an extension's package.json
type themeContribution = {
  id?: string,
  label?: string,
  uiTheme?: string,
  path?: string,
}
type contributes = {themes?: array<themeContribution>}
type packageJSON = {contributes?: contributes}

let basename = path =>
  switch path->String.split("/")->Array.at(-1) {
  | Some(name) => name
  | None => path
  }

// the theme contributed under `settingsId` by an installed extension
let findTheme = (settingsId): option<Highlighting__ThemeStyle.theme> =>
  VSCode.Extensions.all->Array.reduce(None, (found, extension) =>
    switch found {
    | Some(_) => found
    | None =>
      let packageJSON: packageJSON = extension->VSCode.Extension.packageJSON
      let themes = packageJSON.contributes->Option.flatMap(c => c.themes)->Option.getOr([])
      themes
      ->Array.find(theme =>
        switch theme.path {
        | Some(path) =>
          theme.id->Option.orElse(theme.label)->Option.getOr(basename(path)) == settingsId
        | None => false
        }
      )
      ->Option.flatMap(theme =>
        theme.path->Option.map(path => {
          let theme: Highlighting__ThemeStyle.theme = {
            location: VSCode.Uri.joinPath(extension->VSCode.Extension.extensionUri, [path])
            ->VSCode.Uri.toString,
            settingsId,
            uiTheme: theme.uiTheme->Option.getOr("vs-dark"),
          }
          theme
        })
      )
    }
  )

// the setting that names the active color theme, the way VS Code picks it.
// VS Code switches to the preferred high-contrast theme only when the OS is in
// high-contrast mode, which an extension cannot read. So for a high-contrast
// kind, `workbench.colorTheme` is used if the theme it names has that kind, and
// the preferred high-contrast theme otherwise.
let settingsId = (): option<string> => {
  let window = configuration("window")
  let workbench = configuration("workbench")
  let get = key => workbench->VSCode.WorkspaceConfiguration.get(key)
  let kind = VSCode.Window.activeColorTheme->VSCode.ColorTheme.kind
  let detectHighContrast =
    window->VSCode.WorkspaceConfiguration.get("autoDetectHighContrast")->Option.getOr(true)
  let detectColorScheme =
    window->VSCode.WorkspaceConfiguration.get("autoDetectColorScheme")->Option.getOr(false)
  let colorTheme: option<string> = get("colorTheme")
  let colorThemeHasKind = uiTheme =>
    colorTheme->Option.flatMap(findTheme)->Option.map(theme => theme.uiTheme) == Some(uiTheme)
  switch kind {
  | HighContrast if detectHighContrast && !colorThemeHasKind("hc-black") =>
    get("preferredHighContrastColorTheme")
  | HighContrastLight if detectHighContrast && !colorThemeHasKind("hc-light") =>
    get("preferredHighContrastLightColorTheme")
  | Dark if detectColorScheme => get("preferredDarkColorTheme")
  | Light if detectColorScheme => get("preferredLightColorTheme")
  | _ => colorTheme
  }
}

let decode: Uint8Array.t => string = %raw(`function (bytes) { return new TextDecoder().decode(bytes) }`)

let read = async uri => {
  let bytes = await VSCode.Workspace.fs->VSCode.FileSystem.readFile(VSCode.Uri.parse(uri))
  decode(bytes)
}

let semanticHighlighting = () =>
  switch configurationForLanguage("editor", {languageId: "agda"})->VSCode.WorkspaceConfiguration.get(
    "semanticHighlighting.enabled",
  ) {
  | Some(JSON.Boolean(false)) => #off
  | Some(JSON.String("configuredByTheme")) => #configuredByTheme
  | _ => #on
  }

// the settings that change the CSS
let affectsTokenStyles = event =>
  [
    "workbench.colorTheme",
    "workbench.preferredDarkColorTheme",
    "workbench.preferredLightColorTheme",
    "workbench.preferredHighContrastColorTheme",
    "workbench.preferredHighContrastLightColorTheme",
    "window.autoDetectColorScheme",
    "window.autoDetectHighContrast",
    "editor.tokenColorCustomizations",
    "editor.semanticTokenColorCustomizations",
    "editor.semanticHighlighting",
  ]->Array.some(key =>
    event->VSCode.ConfigurationChangeEvent.affectsConfiguration(key, #Others(None))
  )

// the CSS for the active theme, `""` if the theme is not found
let resolve = async () =>
  switch settingsId()->Option.flatMap(findTheme) {
  | None => ""
  | Some(theme) =>
    let editor = configuration("editor")
    try {
      await Highlighting__ThemeStyle.make(
        ~theme,
        ~read,
        ~tokenColorCustomizations=editor->VSCode.WorkspaceConfiguration.get(
          "tokenColorCustomizations",
        ),
        ~semanticTokenColorCustomizations=editor->VSCode.WorkspaceConfiguration.get(
          "semanticTokenColorCustomizations",
        ),
        ~semanticHighlighting=semanticHighlighting(),
      )
    } catch {
    | _ => ""
    }
  }

// counts the refreshes started, so that only the latest one sends its CSS
let latest = ref(0)

// Resolves the CSS once and, if no later refresh has started meanwhile, sends
// it to every State in the Registry, plus `state` if it's not among them, and
// to the debug buffer.
let refresh = async (state: option<State.t>) => {
  latest := latest.contents + 1
  let generation = latest.contents
  let css = await resolve()
  if generation == latest.contents {
    let states = Registry.getAll()->Array.filterMap(entry => entry.state)
    let states = switch state {
    | Some(state) if !(states->Array.some(other => other === state)) =>
      Array.concat(states, [state])
    | _ => states
    }
    let _ = await states->Array.map(state => State__View.Panel.setTokenStyles(state, css))->Promise.all
    await State__View.DebugBuffer.setTokenStyles(css)
  }
}
