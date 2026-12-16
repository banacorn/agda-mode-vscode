open Mocha
open Test__Util

let run = normalization => {
  Async.it("should be responded with correct responses 1", async () => {
    let ctx = await AgdaMode.makeAndLoad("Auto.agda")

    let responses = switch Goals.getGoalByIndex(ctx.state.goals, 0) {
    | Some(goal) =>
      await ctx.state->State__Connection.sendRequestAndCollectResponses(
        Request.Auto(normalization, goal),
      )
    | None => []
    }

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)

    Assert.deepStrictEqual(
      filteredResponses,
      [GiveAction(0, GiveString("n")), InteractionPoints([1])],
    )
  })

  Async.it("should be responded with correct responses 2", async () => {
    let ctx = await AgdaMode.makeAndLoad("Auto.agda")

    let responses = switch Goals.getGoalByIndex(ctx.state.goals, 1) {
    | Some(goal) =>
      await ctx.state->State__Connection.sendRequestAndCollectResponses(
        Request.Auto(normalization, goal),
      )
    | None => []
    }

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)

    Assert.deepStrictEqual(
      filteredResponses,
      [GiveAction(1, GiveString("n")), InteractionPoints([0])],
    )
  })
}

describe("agda-mode.auto", () => {

  // // testing for Auto somehow hangs on GitHub Actions Windows runners (but works fine on my desktop Windows :))
  // // cannot find out why, so skip the tests on Windows for now
  // if OS.onUnix {
  // at least we try awaiting longer
  This.timeout(OS.onUnix ? 4000 : 20000)
  describe("AsIs", () => {
    run(AsIs)
  })

  describe("Simplified", () => {
    run(Simplified)
  })

  describe("Normalised", () => {
    run(Normalised)
  })

  describe("HeadNormal", () => {
    run(HeadNormal)
  })

  describe("outside a goal", () => {
    let filename = "AutoAll.agda"
    let fileContent = ref("")
    Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
    Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

    let autoOutsideGoals = async (ctx: AgdaMode.t, normalization) => {
      let editor = await File.open_(ctx.filepath)
      Editor.Cursor.set(editor, VSCode.Position.make(0, 0))
      let _ = await executeCommand("agda-mode." ++ Command.toKeybinding(Auto(normalization)))
    }

    [Command.Normalization.AsIs, Simplified, Normalised, HeadNormal]->Array.forEach(normalization =>
      Async.it(
        "should fill every goal it can: " ++ Command.Normalization.encode(normalization),
        async () => {
          let ctx = await AgdaMode.makeAndLoad(filename)
          await autoOutsideGoals(ctx, normalization)

          let lines =
            Editor.Text.getAll(ctx.state.document)
            ->String.splitByRegExp(%re("/\r?\n/"))
            ->Array.filterMap(line => line)
            ->Array.sliceToEnd(~start=14)
          let goals = Goals.serializeGoals(ctx.state.goals)
          Assert.deepStrictEqual(
            (lines, goals),
            (
              [
                "f : ℕ → ℕ",
                "f n = n",
                "",
                "pair : {A B : Set} → A → B → A × B",
                "pair a b = a , b",
                "",
                "stuck : ⊥",
                "stuck = {!   !}",
                "",
                "g : {A B : Set} → (A → B) → A → B",
                "g h x = h x",
                "",
              ],
              // the goal left over keeps its index
              ["#2 [22:9-16)"],
            ),
          )

          await ctx->AgdaMode.quit
        },
      )
    )

    Async.it("should highlight every filled goal", async () => {
      let ctx = await AgdaMode.makeAndLoad(filename)
      await autoOutsideGoals(ctx, AsIs)

      let tokens =
        (await ctx.state.tokens->Tokens.getVSCodeTokens->Resource.get)
        ->Array.map(Highlighting__SemanticToken.toString)
        ->Array.filter(token =>
          ["(15:", "(18:", "(24:"]->Array.some(line => token->String.startsWith(line))
        )
      Assert.deepStrictEqual(
        tokens,
        [
          // f n = n
          "(15:0-1) function [agda]",
          "(15:2-3) variable [agda]",
          "(15:6-7) variable [agda]",
          // pair a b = a , b
          "(18:0-4) function [agda]",
          "(18:5-6) variable [agda]",
          "(18:7-8) variable [agda]",
          "(18:11-12) variable [agda]",
          "(18:15-16) variable [agda]",
          // g h x = h x
          "(24:0-1) function [agda]",
          "(24:2-3) variable [agda]",
          "(24:4-5) variable [agda]",
          "(24:8-9) variable [agda]",
          "(24:10-11) variable [agda]",
        ],
      )

      await ctx->AgdaMode.quit
    })

    Async.it("should handle no give action again when run again", async () => {
      let ctx = await AgdaMode.makeAndLoad(filename)
      let handled = ref([])
      let unsubscribe = ctx.state.channels.responseHandled->Chan.on(response =>
        switch response {
        | GiveAction(index, _) => handled.contents->Array.push(index)->ignore
        | _ => ()
        }
      )

      await autoOutsideGoals(ctx, AsIs)
      let first = handled.contents
      handled := []
      await autoOutsideGoals(ctx, AsIs)
      let second = handled.contents
      unsubscribe()

      Assert.deepStrictEqual((first, second), ([0, 1, 3], []))

      await ctx->AgdaMode.quit
    })

    Async.it("should show how many goals were solved", async () => {
      let ctx = await AgdaMode.makeAndLoad(filename)
      let header = () => ctx.state.panelCache.display->Option.map(((header, _body)) => header)

      await autoOutsideGoals(ctx, AsIs)
      let first = header()
      // only the unsolvable goal is left
      await autoOutsideGoals(ctx, AsIs)
      let second = header()

      Assert.deepStrictEqual(
        [first, second],
        [Some(View.Header.Success("3 goals solved")), Some(View.Header.Error("No solutions found"))],
      )

      await ctx->AgdaMode.quit
    })
  })
})
