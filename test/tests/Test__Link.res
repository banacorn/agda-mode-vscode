open Mocha

describe("Link codec", () => {
  it("should round-trip a Url target", () => {
    let target = Link.Url("https://example.com/")
    Assert.deepStrictEqual(JsonCombinators.Json.decode(Link.encode(target), Link.decode), Ok(target))
  })

  it("should round-trip a Definition target", () => {
    let target = Link.Definition("/a/Q.agda", 22)
    Assert.deepStrictEqual(JsonCombinators.Json.decode(Link.encode(target), Link.decode), Ok(target))
  })
})
