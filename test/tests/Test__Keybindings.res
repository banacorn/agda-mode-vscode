open Mocha
open Test__Util

// Keybindings listed in `contributes.keybindings` of package.json, as JSON objects
let readKeybindings = async (): array<Js.Dict.t<Js.Json.t>> => {
  let packageJsonContent = await File.read(Path.toAbsolute("../../../../package.json"))
  packageJsonContent
  ->Js.Json.parseExn
  ->Js.Json.decodeObject
  ->Option.flatMap(obj => obj->Js.Dict.get("contributes"))
  ->Option.flatMap(contributes => contributes->Js.Json.decodeObject)
  ->Option.flatMap(obj => obj->Js.Dict.get("keybindings"))
  ->Option.flatMap(keybindings => keybindings->Js.Json.decodeArray)
  ->Option.getOr([])
  ->Array.filterMap(keybinding => keybinding->Js.Json.decodeObject)
}

let getString = (obj, field) => obj->Js.Dict.get(field)->Option.flatMap(value => value->Js.Json.decodeString)

// Runs the command bound to the chord, if any, with the cursor in a goal
let press = async (ctx: AgdaMode.t, keybindings, chord, line, column) => {
  let editor = await File.open_(ctx.filepath)
  Editor.Cursor.set(editor, VSCode.Position.make(line, column))
  let command =
    keybindings
    ->Array.find(keybinding => keybinding->getString("key") == Some(chord))
    ->Option.flatMap(keybinding => keybinding->getString("command"))
  switch command {
  | Some(command) =>
    let _ = await executeCommand(command)
  | None => ()
  }
}

describe("Keybindings", () => {
  // Issue #47: VS Code does not fall back to the single-key command when a chord is abandoned,
  // so any chord starting with bare `ctrl+x` swallows Cut
  Async.it("should not start any keybinding with bare ctrl+x", async () => {
    let keybindings = await readKeybindings()

    let startingWithCtrlX = keybindings->Array.flatMap(keybinding => {
      let command = keybinding->getString("command")->Option.getOr("")
      ["key", "mac"]->Array.filterMap(field =>
        switch keybinding->getString(field) {
        | Some(key) if key->String.startsWith("ctrl+x ") => Some(command ++ " (" ++ field ++ "): " ++ key)
        | _ => None
        }
      )
    })

    Assert.deepStrictEqual(startingWithCtrlX, [])
  })

  // Issue #69: agda-mode refuses the input method on a Live Share guest's document,
  // so a backslash bound to it there would be swallowed instead of typed
  Async.it("should not bind backslash on vsls: documents", async () => {
    let keybindings = await readKeybindings()

    let backslashOnGuest = keybindings->Array.filterMap(keybinding =>
      switch (keybinding->getString("key"), keybinding->getString("when")) {
      | (Some("[Backslash]"), when_) =>
        let when_ = when_->Option.getOr("")
        when_->String.includes("resourceScheme != vsls") ? None : Some(when_)
      | _ => None
      }
    )

    Assert.deepStrictEqual(backslashOnGuest, [])
  })

  // Issue #76: a backslash typed while the input method is on must reach it,
  // to commit the current symbol and start the next one
  Async.it("should bind backslash while the input method is on, keeping its other guards", async () => {
    let keybindings = await readKeybindings()

    let backslashGuards = keybindings->Array.filterMap(keybinding =>
      switch (
        keybinding->getString("command"),
        keybinding->getString("key"),
        keybinding->getString("when"),
      ) {
      | (Some("agda-mode.input-symbol[Activate]"), Some("[Backslash]"), when_) =>
        Some(when_->Option.getOr("")->String.split(" && "))
      | _ => None
      }
    )

    Assert.deepStrictEqual(
      backslashGuards,
      [
        [
          "config.agdaMode.inputMethod.enabled",
          "editorLangId =~ /.*(l?agda(-(markdown|typst|latex|tex|rst|org|forester))?).*/",
          "editorTextFocus",
          "resourceScheme != vsls",
        ],
      ],
    )
  })

  // Issue #78: `&&` binds tighter than `||` in a `when` clause,
  // so agdaModeTyping alone must not bind escape outside an Agda editor
  Async.it("should bind escape only in an Agda editor, while prompting or typing", async () => {
    let keybindings = await readKeybindings()

    let escapeWhens = keybindings->Array.filterMap(keybinding =>
      switch keybinding->getString("command") {
      | Some("agda-mode.escape") => keybinding->getString("when")
      | _ => None
      }
    )

    Assert.deepStrictEqual(
      escapeWhens,
      [
        "editorLangId =~ /.*(l?agda(-(markdown|typst|latex|tex|rst|org|forester))?).*/ && (agdaModePrompting || agdaModeTyping)",
      ],
    )
  })

  // Emacs runs `Cmd_constraints` with Simplified, Instantiated, Normalised and HeadNormal
  Async.it("should bind the show-constraints chords as Emacs does", async () => {
    let keybindings = await readKeybindings()

    let chords = keybindings->Array.filterMap(keybinding =>
      switch (keybinding->getString("key"), keybinding->getString("command")) {
      | (Some(key), Some(command)) if command->String.startsWith("agda-mode.show-constraints[") =>
        Some((key, command))
      | _ => None
      }
    )

    Assert.deepStrictEqual(
      chords,
      [
        ("ctrl+c ctrl+=", "agda-mode.show-constraints[Simplified]"),
        ("ctrl+u ctrl+c ctrl+=", "agda-mode.show-constraints[Instantiated]"),
        ("ctrl+u ctrl+u ctrl+c ctrl+=", "agda-mode.show-constraints[Normalised]"),
        ("ctrl+u ctrl+u ctrl+u ctrl+c ctrl+=", "agda-mode.show-constraints[HeadNormal]"),
      ],
    )
  })

  // Emacs runs `Cmd_infer` with Simplified, Instantiated, Normalised and HeadNormal
  Async.it("should bind the infer-type chords on macOS as Emacs does", async () => {
    let keybindings = await readKeybindings()

    let chords = keybindings->Array.filterMap(keybinding =>
      switch (keybinding->getString("mac"), keybinding->getString("command")) {
      | (Some(chord), Some(command)) if command->String.startsWith("agda-mode.infer-type[") =>
        Some((chord, command))
      | _ => None
      }
    )

    Assert.deepStrictEqual(
      chords,
      [
        ("ctrl+c ctrl+d", "agda-mode.infer-type[Simplified]"),
        ("ctrl+u ctrl+c ctrl+d", "agda-mode.infer-type[Instantiated]"),
        ("ctrl+u ctrl+u ctrl+c ctrl+d", "agda-mode.infer-type[Normalised]"),
        ("ctrl+u ctrl+u ctrl+u ctrl+c ctrl+d", "agda-mode.infer-type[HeadNormal]"),
      ],
    )
  })

  describe("Refine", () => {
    This.timeout(OS.onUnix ? 4000 : 20000)
    let filename = "RefinePatternLambda.agda"
    let fileContent = ref("")
    Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
    Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

    Async.it(
      "should introduce a pattern-matching lambda with C-u C-c C-r, and a plain one with C-c C-r",
      async () => {
        let keybindings = await readKeybindings()
        let ctx = await AgdaMode.makeAndLoad(filename)
        let press = (chord, line, column) => press(ctx, keybindings, chord, line, column)

        await press("ctrl+c ctrl+r", 10, 11)
        await press("ctrl+u ctrl+c ctrl+r", 13, 18)
        await press("ctrl+c ctrl+r", 16, 12)
        await press("ctrl+u ctrl+c ctrl+r", 19, 19)

        let lines =
          Editor.Text.getAll(ctx.state.document)
          ->String.splitByRegExp(%re("/\r?\n/"))
          ->Array.filterMap(line => line)
        let definitions = [10, 13, 16, 19]->Array.filterMap(line => lines[line])
        let goals = Goals.serializeGoals(ctx.state.goals)
        Assert.deepStrictEqual(
          (definitions, goals),
          (
            [
              "intro = λ x → {!   !}",
              "introPattern = λ { x → {!   !} }",
              "refine = not",
              "refinePattern = not",
            ],
            ["#4 [11:15-22)", "#5 [14:24-31)"],
          ),
        )

        await ctx->AgdaMode.quit
      },
    )
  })

  describe("Give", () => {
    This.timeout(OS.onUnix ? 4000 : 20000)
    let filename = "GiveForce.agda"
    let fileContent = ref("")
    Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
    Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

    Async.it(
      "should skip the termination check with C-u C-c C-SPC, and keep it with C-c C-SPC",
      async () => {
        let keybindings = await readKeybindings()
        let ctx = await AgdaMode.makeAndLoad(filename)
        let press = (chord, line, column) => press(ctx, keybindings, chord, line, column)
        let header = () => ctx.state.panelCache.display->Option.map(((header, _body)) => header)

        // force first, as Agda keeps reporting a termination error once it is raised
        await press("ctrl+u ctrl+c ctrl+space", 6, 14)
        let forced = header()
        await press("ctrl+c ctrl+space", 9, 15)
        let checked = header()

        let lines =
          Editor.Text.getAll(ctx.state.document)
          ->String.splitByRegExp(%re("/\r?\n/"))
          ->Array.filterMap(line => line)
        let definitions = [6, 9]->Array.filterMap(line => lines[line])
        Assert.deepStrictEqual(
          (definitions, [forced, checked]),
          (
            ["forced x = forced x", "checked x = checked x"],
            [Some(View.Header.Plain("*All Goals*")), Some(View.Header.Plain("*All Errors*"))],
          ),
        )

        await ctx->AgdaMode.quit
      },
    )
  })

  describe("Display of arguments", () => {
    // the statuses Agda reports after each press of the chords, in a file with open goals,
    // which Agda never reports as checked
    let pressAndCollectStatuses = async chords => {
      let keybindings = await readKeybindings()
      let ctx = await AgdaMode.makeAndLoad("GiveForce.agda")

      let statuses = []
      let stopListening = ctx.state.channels.responseHandled->Chan.on(response =>
        switch response {
        | Status(_, _, _) => statuses->Array.push(response)
        | _ => ()
        }
      )
      for i in 0 to Array.length(chords) - 1 {
        await press(ctx, keybindings, chords[i]->Option.getExn, 6, 14)
      }
      stopListening()

      await ctx->AgdaMode.quit
      statuses
    }

    // each chord is pressed twice, as setting a flag again must not toggle it
    Async.it("should show implicit arguments with C-u and hide them with C-u 0", async () => {
      let show = "ctrl+u ctrl+c ctrl+x ctrl+h"
      let hide = "ctrl+u 0 ctrl+c ctrl+x ctrl+h"
      Assert.deepStrictEqual(
        await pressAndCollectStatuses([show, show, hide, hide]),
        [
          Response.Status(false, true, false),
          Status(false, true, false),
          Status(false, false, false),
          Status(false, false, false),
        ],
      )
    })

    Async.it("should show irrelevant arguments with C-u and hide them with C-u 0", async () => {
      let show = "ctrl+u ctrl+c ctrl+x ctrl+i"
      let hide = "ctrl+u 0 ctrl+c ctrl+x ctrl+i"
      Assert.deepStrictEqual(
        await pressAndCollectStatuses([show, show, hide, hide]),
        [
          Response.Status(false, false, true),
          Status(false, false, true),
          Status(false, false, false),
          Status(false, false, false),
        ],
      )
    })
  })
})
