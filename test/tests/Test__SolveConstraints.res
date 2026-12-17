open Mocha
open Test__Util

let run = normalization => {
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset("Issue204.agda"))))
  Async.afterEach(async () => await File.write(Path.asset("Issue204.agda"), fileContent.contents))

  Async.it("should be responded with correct responses", async () => {
    let ctx = await AgdaMode.makeAndLoad("Issue204.agda")

    let responses =
      await ctx.state->State__Connection.sendRequestAndCollectResponses(
        Request.SolveConstraintsGlobal(normalization),
      )

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)
    Assert.deepStrictEqual(
      filteredResponses,
      [InteractionPoints([0, 1]), SolveAll([(0, "4"), (1, "4")])],
    )
    await ctx->AgdaMode.quit
  })

  Async.it("should solve all goals", async () => {
    let ctx = await AgdaMode.makeAndLoad("Issue204.agda")
    await AgdaMode.execute(ctx, SolveConstraints(normalization))
    Assert.deepStrictEqual(ctx.state.goals->Goals.size, 0)

    let actual = await File.read(Path.asset("Issue204.agda"))
    let expected = await File.read(Path.asset("Issue204.agda.out"))
    Assert.deepStrictEqual(actual, expected)

    await ctx->AgdaMode.quit
  })
}

describe("agda-mode.solve-constraints", () => {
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

  // Agda remaps the level of `Cmd_solveOne` (Simplified to AsIs, Instantiated to Simplified),
  // so inside a goal each command must still give the result its name says
  describe("inside a goal", () => {
    let fileContent = ref("")
    Async.beforeEach(async () => fileContent := (await File.read(Path.asset("SolveOne.agda"))))
    Async.afterEach(async () => await File.write(Path.asset("SolveOne.agda"), fileContent.contents))

    let solveAt = async normalization => {
      let ctx = await AgdaMode.makeAndLoad("SolveOne.agda")
      let solutions = ref([])
      let unsubscribe = ctx.state.channels.responseHandled->Chan.on(response =>
        switch response {
        | Response.SolveAll(xs) => solutions := Array.concat(solutions.contents, [xs])
        | _ => ()
        }
      )
      await AgdaMode.execute(
        ctx,
        SolveConstraints(normalization),
        ~cursor=VSCode.Position.make(14, 8),
      )
      unsubscribe()
      await ctx->AgdaMode.quit
      solutions.contents
    }

    Async.it("AsIs should give the solution as is", async () => {
      Assert.deepStrictEqual(await solveAt(AsIs), [[(0, "f (s z)")]])
    })

    Async.it("Simplified should give the simplified solution", async () => {
      Assert.deepStrictEqual(await solveAt(Simplified), [[(0, "z")]])
    })

    Async.it("should fill the goal with a solution longer than it", async () => {
      let ctx = await AgdaMode.makeAndLoad("SolveOne.agda")
      await AgdaMode.execute(ctx, SolveConstraints(AsIs), ~cursor=VSCode.Position.make(14, 8))
      let line = ctx.state.document->VSCode.TextDocument.lineAt(14)->VSCode.TextLine.text
      let goalsLeft = ctx.state.goals->Goals.size
      await ctx->AgdaMode.quit
      Assert.deepStrictEqual((line, goalsLeft), ("x = t (f (s z))", 0))
    })
  })
})
