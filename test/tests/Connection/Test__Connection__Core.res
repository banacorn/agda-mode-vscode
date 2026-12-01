open Mocha

describe("Connection__Core.InitOptions.encode", () => {
  it("should send an empty capability list", () => {
    Assert.deepStrictEqual(
      Connection__Core.InitOptions.encode({commandLineOptions: ["--foo"]}),
      JSON.parseExn(`{"commandLineOptions":["--foo"],"capabilities":[]}`),
    )
  })
})
