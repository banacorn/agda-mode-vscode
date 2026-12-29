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

describe("ALS current goal links (#468)", () => {
  let check = (target, range) => {
    let json = JSON.parseExn(
      `{
        "tag": "ResponseDisplayInfo",
        "contents": {
          "tag": "DisplayInfoCurrentGoal",
          "contents": {
            "tag": "Unlabeled",
            "contents": [[{
              "tag": "Link",
              "contents": [${target}, [{"tag":"Text","contents":["Greeting",["agda-aspect-datatype"]]}], []]
            }], "Greeting", null]
          }
        }
      }`,
    )
    let text = RichText.Inline.Text("Greeting", ["agda-aspect-datatype"])
    let link = RichText.Inline.Link(Link.SrcLoc(range), [text], [])
    let item = Item.Unlabeled(RichText.RichText([link]), Some("Greeting"), None)
    let expected = Response.DisplayInfo(CurrentGoalALS(item), [])
    open Connection__Endpoint__ALS.ALSResponse
    Assert.deepStrictEqual(
      JsonCombinators.Json.decode(json, decode((_, _) => ())),
      Ok(ResponseNonLast(expected)),
    )
  }

  it("should decode a bare Range target", () => {
    let file = "C:\\Users\\---\\test.agda"
    let interval = Common.AgdaInterval.make({line: 1, col: 6, pos: 6}, {line: 1, col: 14, pos: 14})
    check(
      `{"tag":"Range","contents":[${JSON.stringifyAny(file)->Option.getExn},[[[1,6,6],[1,14,14]]]]}`,
      Common.AgdaRange.Range(Some(file), [interval]),
    )
  })

  it("should decode a bare NoRange target", () => {
    check(`{"tag":"NoRange"}`, Common.AgdaRange.NoRange)
  })
})
