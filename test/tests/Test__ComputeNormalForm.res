open Mocha
open Test__Util

let run = normalization => {
  let filename = "ComputeNormalForm.agda"
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

  Async.it("should be responded with correct responses (goal)", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    let responses = await ctx.state->State__Connection.sendRequestAndCollectResponses(
      Request.ComputeNormalForm(
        normalization,
        "Z + S Z",
        {
          index: 0,
          indexString: "0",
          start: 137,
          end: 144,
        },
      ),
    )

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)
    Assert.deepStrictEqual(filteredResponses, [DisplayInfo(NormalForm("S Z"), [])])
  })

  Async.it("should be responded with correct responses (global)", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    let responses =
      await ctx.state->State__Connection.sendRequestAndCollectResponses(
        Request.ComputeNormalFormGlobal(normalization, "Z + S Z"),
      )

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)
    Assert.deepStrictEqual(filteredResponses, [DisplayInfo(NormalForm("S Z"), [])])
  })
}

describe("agda-mode.compute-normal-form", () => {
  describe("DefaultCompute", () => {
    run(DefaultCompute)
  })

  describe("IgnoreAbstract", () => {
    run(IgnoreAbstract)
  })

  // describe("UseShowInstance", () => {
  //   run(UseShowInstance)
  // })

  // `S Z + S Z` has the head normal form `S (Z + S Z)`, unlike its normal form `S (S Z)`
  describe("HeadCompute", () => {
    let filename = "ComputeNormalForm.agda"
    let fileContent = ref("")
    Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
    Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

    Async.it("should be responded with the head normal form (global)", async () => {
      let ctx = await AgdaMode.makeAndLoad(filename)
      let responses =
        await ctx.state->State__Connection.sendRequestAndCollectResponses(
          Request.ComputeNormalFormGlobal(HeadCompute, "S Z + S Z"),
        )

      let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)
      Assert.deepStrictEqual(filteredResponses, [DisplayInfo(NormalForm("S (Z + S Z)"), [])])
    })

    Async.it("should register the agda-mode.compute-normal-form[HeadCompute] command", async () => {
      let _ = await AgdaMode.makeAndLoad(filename)
      let commands =
        (await VSCode.Commands.getCommands(Some(true)))
        ->Array.filter(command => command->String.startsWith("agda-mode.compute-normal-form["))
        ->Array.toSorted(String.compare)
      Assert.deepStrictEqual(
        commands,
        [
          "agda-mode.compute-normal-form[DefaultCompute]",
          "agda-mode.compute-normal-form[HeadCompute]",
          "agda-mode.compute-normal-form[IgnoreAbstract]",
          "agda-mode.compute-normal-form[UseShowInstance]",
        ],
      )
    })
  })
})
