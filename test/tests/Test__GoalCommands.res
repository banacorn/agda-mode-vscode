open Mocha
open Test__Util

let filename = "GoalCommands.agda"

// what running a command did
type outcome = {
  // the header, body text and placeholder of the prompt it opened
  prompt: option<(View.Header.t, option<string>, option<string>)>,
  outOfGoal: bool,
  requests: array<Request.t>,
}

let sends = requests => {prompt: None, outOfGoal: false, requests}
let refuses = {prompt: None, outOfGoal: true, requests: []}
let asks = (command, ~body=?, placeholder, requests) => {
  prompt: Some((View.Header.Plain(Command.toString(command)), body, Some(placeholder))),
  outOfGoal: false,
  requests,
}

// runs a command with the cursor at `offset`, and answers with `input` if it prompts
let run = async (ctx: AgdaMode.t, ~offset, ~input, command) => {
  let state = ctx.state
  Editor.Cursor.set(state.editor, VSCode.TextDocument.positionAt(state.document, offset))
  // the cache keeps what the last command displayed
  state.panelCache.display = None

  let requests = []
  let unsubscribe = ctx.channels.log->Chan.on(log =>
    switch log {
    | Log.RequestSent(request) => requests->Array.push(request)
    | _ => ()
    }
  )
  // a command runs up to its prompt without yielding, so the prompt is there once this resolves
  let dispatched = Log.on(ctx.channels.log, log => log == Log.CommandDispatched(command))
  let finished = executeCommand("agda-mode." ++ Command.toKeybinding(command))
  await dispatched

  let prompt = switch state.panelCache.prompt {
  | None => None
  | Some((header, {body, placeholder}, callback)) =>
    await callback(PromptSuccess(input))
    // the callback answers for the webview, which is still asking
    let _ = await executeCommand("agda-mode.escape")
    Some((header, body, placeholder))
  }
  let _ = await finished
  unsubscribe()

  let outOfGoal = switch state.panelCache.display {
  | Some((Error("Out of goal"), _)) => true
  | _ => false
  }
  {prompt, outOfGoal, requests}
}

// runs the commands one after another, and compares all that they did with what is expected
let check = async (ctx, ~offset, ~input, expected: array<(Command.t, outcome)>) => {
  let actual = []
  for i in 0 to Array.length(expected) - 1 {
    let (command, _) = expected->Array.getUnsafe(i)
    actual->Array.push((command, await run(ctx, ~offset, ~input, command)))
  }
  Assert.deepStrictEqual(actual, expected)
}

describe("goal commands", () => {
  let fixture = ref("")
  Async.beforeEach(async () => fixture := (await File.read(Path.asset(filename))))
  Async.afterEach(async () => {
    await File.write(Path.asset(filename), fixture.contents)
    let _ = await VSCode.Commands.executeCommand0("workbench.action.closeAllEditors")
  })

  let goalOf = (ctx: AgdaMode.t, index) =>
    Goals.getGoalByIndex(ctx.state.goals, index)->Option.getExn

  // the levels are only passed through, so one stands for all
  let level = Command.Normalization.Simplified
  let mode = Command.ComputeMode.DefaultCompute

  Async.it("should refuse or ask outside a goal", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    await check(
      ctx,
      ~offset=0,
      ~input="zero",
      [
        (Give, refuses),
        (GiveForce, refuses),
        (Refine, refuses),
        (RefinePatternLambda, refuses),
        (ElaborateAndGive(level), refuses),
        (Case, refuses),
        (HelperFunctionType(level), refuses),
        (Context(level), refuses),
        (GoalType(level), refuses),
        (GoalTypeAndContext(level), refuses),
        (GoalTypeContextAndInferredType(level), refuses),
        (GoalTypeContextAndCheckedType(level), refuses),
        (
          InferType(level),
          asks(InferType(level), "expression to infer:", [InferTypeGlobal(level, "zero")]),
        ),
        (
          ModuleContents(level),
          asks(ModuleContents(level), "module name:", [ModuleContentsGlobal(level, "zero")]),
        ),
        (
          ComputeNormalForm(mode),
          asks(
            ComputeNormalForm(mode),
            "expression to normalize:",
            [ComputeNormalFormGlobal(mode, "zero")],
          ),
        ),
        (WhyInScope, asks(WhyInScope, "name:", [WhyInScopeGlobal("zero")])),
      ],
    )
    await ctx->AgdaMode.quit
  })

  Async.it("should ask for what an empty goal lacks", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    let goal = ctx->goalOf(0)
    let offset = goal.start + 3
    await check(
      ctx,
      ~offset,
      ~input="y",
      [
        (Refine, sends([Refine(goal)])),
        (RefinePatternLambda, sends([RefinePatternLambda(goal)])),
        (Context(level), sends([Context(level, goal)])),
        (GoalType(level), sends([GoalType(level, goal)])),
        (GoalTypeAndContext(level), sends([GoalTypeAndContext(level, goal)])),
        (GoalTypeContextAndInferredType(level), sends([GoalTypeAndContext(level, goal)])),
        (
          HelperFunctionType(level),
          asks(
            HelperFunctionType(level),
            "expression:",
            [HelperFunctionType(level, "y", goal)],
          ),
        ),
        (
          InferType(level),
          asks(InferType(level), "expression to infer:", [InferType(level, "y", goal)]),
        ),
        (
          GoalTypeContextAndCheckedType(level),
          asks(
            GoalTypeContextAndCheckedType(level),
            "expression to type:",
            [GoalTypeContextAndCheckedType(level, "y", goal)],
          ),
        ),
        (
          ModuleContents(level),
          asks(ModuleContents(level), "module name:", [ModuleContents(level, "y", goal)]),
        ),
        (
          ComputeNormalForm(mode),
          asks(
            ComputeNormalForm(mode),
            "expression to normalize:",
            [ComputeNormalForm(mode, "y", goal)],
          ),
        ),
        (WhyInScope, asks(WhyInScope, "name:", [WhyInScope("y", goal)])),
      ],
    )
    // these write the answer into the goal, so answer with nothing to leave the file alone
    await check(
      ctx,
      ~offset,
      ~input="",
      [
        (Give, asks(Give, "expression to give:", [Give(goal)])),
        (GiveForce, asks(GiveForce, "expression to give:", [GiveForce(goal)])),
        (
          Case,
          asks(
            Case,
            ~body="Please specify which variable(s) you wish to split, multiple variables are delimited by whitespaces",
            "variable(s) to case split:",
            [Case(goal)],
          ),
        ),
      ],
    )
    // last, as it fills the goal
    await check(
      ctx,
      ~offset,
      ~input="y",
      [
        (
          ElaborateAndGive(level),
          asks(
            ElaborateAndGive(level),
            "expression to elaborate and give:",
            [ElaborateAndGive(level, "y", goal)],
          ),
        ),
      ],
    )
    await ctx->AgdaMode.quit
  })

  Async.it("should use the content of a filled goal", async () => {
    let ctx = await AgdaMode.makeAndLoad(filename)
    let goal = ctx->goalOf(1)
    await check(
      ctx,
      ~offset=goal.start + 3,
      ~input="zero",
      [
        (Context(level), sends([Context(level, goal)])),
        (GoalType(level), sends([GoalType(level, goal)])),
        (GoalTypeAndContext(level), sends([GoalTypeAndContext(level, goal)])),
        (
          GoalTypeContextAndInferredType(level),
          sends([GoalTypeContextAndInferredType(level, "y", goal)]),
        ),
        (
          GoalTypeContextAndCheckedType(level),
          sends([GoalTypeContextAndCheckedType(level, "y", goal)]),
        ),
        (HelperFunctionType(level), sends([HelperFunctionType(level, "y", goal)])),
        (InferType(level), sends([InferType(level, "y", goal)])),
        (ModuleContents(level), sends([ModuleContents(level, "y", goal)])),
        (ComputeNormalForm(mode), sends([ComputeNormalForm(mode, "y", goal)])),
        (WhyInScope, sends([WhyInScope("y", goal)])),
      ],
    )
    await ctx->AgdaMode.quit
  })
})
