open Mocha
open Test__Util

let run = normalization => {
  let filename = "GoalTypeAndContext.agda"
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

  Async.it("should be responded with correct responses", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    let responses = await ctx.state->State__Connection.sendRequestAndCollectResponses(
      Request.GoalTypeAndContext(
        normalization,
        {
          index: 0,
          indexString: "0",
          start: 281,
          end: 288,
        },
      ),
    )

    let filteredResponses = responses->Array.filter(filteredResponse)->Array.map(withoutAnnotations)
    let delimiter = await AgdaMode.contextDelimiter()
    Assert.deepStrictEqual(
      filteredResponses,
      [DisplayInfo(GoalType("Goal: ℕ\n" ++ delimiter ++ "\nb : Bool\ny : ℕ\nx : ℕ"), [])],
    )
  })

  // Agda 2.9 labels the line between the goal and the context with "Context" (issue #371).
  // The goal and the context must render the same as with the plain line of older Agda.
  Async.it("should render the goal and the context the same on every Agda version", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    let responses = await ctx.state->State__Connection.sendRequestAndCollectResponses(
      Request.GoalTypeAndContext(
        normalization,
        {
          index: 0,
          indexString: "0",
          start: 281,
          end: 288,
        },
      ),
    )
    await ctx->AgdaMode.quit

    let rendered = responses->Array.filterMap(response =>
      switch response {
      | DisplayInfo(GoalType(body), _) =>
        Some(body->Emacs__Parser2.parseGoalType->Emacs__Parser2.render)
      | _ => None
      }
    )
    let plain = "Goal: ℕ\n————————————————————————————————————————————————————————————\nb : Bool\ny : ℕ\nx : ℕ"
    Assert.deepStrictEqual(
      rendered,
      [plain->Emacs__Parser2.parseGoalType->Emacs__Parser2.render],
    )
  })

  Async.it("should work", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    await AgdaMode.execute(ctx, GoalTypeAndContext(normalization), ~cursor=VSCode.Position.make(15, 26))
    await ctx->AgdaMode.quit
  })
}

describe("agda-mode.goal-type-and-context", () => {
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

describe("agda-mode.goal-type-and-context panel", () => {
  let filename = "StringHole.agda"
  let fileContent = ref("")
  Async.beforeEach(async () => fileContent := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => await File.write(Path.asset(filename), fileContent.contents))

  // the goal is `"?0" ≡ "?0"`: the `?0` in the string literals is not a hole
  Async.it("should not make a hole link out of a string literal", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    await AgdaMode.execute(
      ctx,
      GoalTypeAndContext(Simplified),
      ~cursor=VSCode.Position.make(6, 6),
    )
    let body = ctx.state.panelCache.display->Option.map(((_header, body)) => body)
    await ctx->AgdaMode.quit

    let text = (s, classNames) => RichText.Inline.Text(s, classNames)
    if await AgdaMode.versionGTE("agda", "2.9.0") {
      // `≡` links to its definition in Agda's own library, whose path differs
      // between machines, so compare that file by its name
      let rec basename = (x: RichText.Inline.t): RichText.Inline.t =>
        switch x {
        | Link(Definition(path, offset), xs, classNames) =>
          Link(Definition(NodeJs.Path.basename(path), offset), xs->Array.map(basename), classNames)
        | Link(target, xs, classNames) => Link(target, xs->Array.map(basename), classNames)
        | Horz(xss) => Horz(xss->Array.map(xs => xs->Array.map(basename)))
        | Vert(xss) => Vert(xss->Array.map(xs => xs->Array.map(basename)))
        | Parn(xs) => Parn(xs->Array.map(basename))
        | PrHz(xss) => PrHz(xss->Array.map(xs => xs->Array.map(basename)))
        | Text(_) | Icon(_) | Hole(_) => x
        }
      let basenames = (RichText.RichText(xs)) => RichText.RichText(xs->Array.map(basename))
      let body = body->Option.map(items =>
        items->Array.map(item =>
          switch item {
          | Item.Labeled(label, style, text, raw, range) =>
            Item.Labeled(label, style, basenames(text), raw, range)
          | Unlabeled(text, raw, range) => Unlabeled(basenames(text), raw, range)
          | Header(_) => item
          }
        )
      )
      Assert.deepStrictEqual(
        body,
        Some([
          Item.Labeled(
            "Goal",
            "special",
            RichText.RichText([
              text(`"?0"`, ["agda-aspect-string"]),
              text(" ", []),
              RichText.Inline.Link(
                Link.Definition("Equality.agda", 167),
                [text("≡", ["agda-aspect-function"])],
                [],
              ),
              text(" ", []),
              text(`"?0"`, ["agda-aspect-string"]),
            ]),
            None,
            None,
          ),
        ]),
      )
    } else {
      Assert.deepStrictEqual(
        body,
        Some([Item.Labeled("Goal", "special", RichText.string(`"?0" ≡ "?0"`), None, None)]),
      )
    }
  })
})
