// Kept apart from `Config`, which `Tokens` cannot depend on (`Config` -> `Log` -> `Response` -> `Tokens`)

// Whether to paint highlighting (semantic tokens and decorations) in the editor
let getEnabled = () => {
  let raw =
    VSCode.Workspace.getConfiguration(Some("agdaMode"), None)->VSCode.WorkspaceConfiguration.get(
      "highlighting.enabled",
    )
  switch raw {
  | Some(false) => false
  | _ => true // enabled by default
  }
}
