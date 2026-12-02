// Opens the Agda panel in a group of its own, right after the editor's group.
// VS Code decides where the new group goes and how big it is, the same as
// when the user splits the editor. Only for `bottom`, the editor's group and
// the panel's group then share their combined space 70:30. Nothing else is
// resized, and focus goes back to the editor's group.

// the panel is being placed: concurrent commands wait for it instead of
// making a second group
let pending: ref<option<promise<unit>>> = ref(None)

// The group with focus. Every command that places the panel comes from the
// active text editor, so this is the editor's group. Unlike the editor's own
// view column, it is there for an editor in a diff as well.
@module("vscode") @scope(("window", "tabGroups")) @val
external activeTabGroup: {"viewColumn": int} = "activeTabGroup"

let resizeForBottom = async (~editorColumn) => {
  let raw: EditorLayout.rawLayout = await VSCode.Commands.executeCommand0("vscode.getEditorLayout")
  let layout = EditorLayout.fromVSCode(raw)
  // the panel's group comes right after the editor's group
  let resized = layout->EditorLayout.resizePair(~active=editorColumn, ~panel=editorColumn + 1)
  let _ = await VSCode.Commands.executeCommand1("vscode.setEditorLayout", EditorLayout.toVSCode(resized))
}

let place = async extensionUri => {
  let position = Config.View.getPanelMountingPosition()
  // read before the new group takes focus
  let editorColumn = activeTabGroup["viewColumn"]
  // the new group becomes the active one
  let _ = await VSCode.Commands.executeCommand0(
    switch position {
    | Bottom => "workbench.action.newGroupBelow"
    | Right => "workbench.action.newGroupRight"
    },
  )
  let _ = Singleton.Panel.makeInActiveGroup(extensionUri)

  switch position {
  | Bottom => await resizeForBottom(~editorColumn)
  | Right => ()
  }

  // back to the editor's group, which comes right before the panel's group.
  // Focusing the group, instead of showing the document again, keeps the
  // editor the user was in, even one with no view column such as a side of a
  // diff, along with its cursor.
  let _ = await VSCode.Commands.executeCommand0("workbench.action.focusPreviousGroup")
}

let ensure = async extensionUri =>
  switch (Singleton.Panel.get(), pending.contents) {
  | (Some(_), _) => ()
  | (None, Some(promise)) => await promise
  | (None, None) =>
    let promise = place(extensionUri)
    pending := Some(promise)
    try {
      await promise
      pending := None
    } catch {
    | exn =>
      pending := None
      raise(exn)
    }
  }
