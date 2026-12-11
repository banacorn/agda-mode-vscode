open Mocha
open Test__Util

let run = normalization => {
  let filename = "InferType.agda"
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

  Async.it("should be responded with correct responses", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)

    let responses = await ctx.state->State__Connection.sendRequestAndCollectResponses(
      Request.InferType(
        normalization,
        "x",
        {
          index: 0,
          indexString: "0",
          start: 88,
          end: 95,
        },
      ),
    )

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)
    Assert.deepStrictEqual(filteredResponses, [DisplayInfo(InferredType("ℕ"), [])])
  })

  Async.it("should work", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    await AgdaMode.execute(
      ctx,
      InferType(normalization),
      ~cursor=VSCode.Position.make(7, 11),
      ~payload="x",
    )
    await ctx->AgdaMode.quit
  })
}

describe("agda-mode.infer-type panel", () => {
  let filename = "InferType.agda"
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

  // Agda 2.9+ annotates the inferred type; Agda 2.9.0 tags this `ℕ` as `function`,
  // with its definition site
  Async.it("should color the inferred type on Agda 2.9", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    await AgdaMode.execute(
      ctx,
      InferType(Simplified),
      ~cursor=VSCode.Position.make(7, 11),
      ~payload="x",
    )
    let body = ctx.state.panelCache.display->Option.map(((_header, body)) => body)
    await ctx->AgdaMode.quit

    if await AgdaMode.versionGTE("agda", "2.9.0") {
      Assert.deepStrictEqual(
        body,
        Some([
          Item.Unlabeled(
            RichText.RichText([
              // linked to its definition, `data ℕ` on line 3: Agda's 1-based code-point offset
              RichText.Inline.Link(
                Link.Definition(Path.asset(filename), 30),
                [RichText.Inline.Text("ℕ", ["agda-aspect-function"])],
                [],
              ),
            ]),
            None,
            None,
          ),
        ]),
      )
    } else {
      Assert.deepStrictEqual(body, Some([Item.plainText("ℕ")]))
    }
  })
})

describe("agda-mode.infer-type", () => {
  describe("Simplified", () => {
    run(Simplified)
  })

  describe("Instantiated", () => {
    run(Instantiated)
  })

  describe("Normalised", () => {
    run(Normalised)
  })

  describe("HeadNormal", () => {
    run(HeadNormal)
  })
})
