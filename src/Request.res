type t =
  | Load
  | Compile
  // the highlighting Agda cached for an unchanged file it has visited, without checking it
  | LoadHighlightingInfo
  | ToggleDisplayOfImplicitArguments
  | ToggleDisplayOfIrrelevantArguments
  | SetDisplayOfImplicitArguments(bool)
  | SetDisplayOfIrrelevantArguments(bool)
  | ShowConstraints(Command.Normalization.t)
  | SolveConstraints(Command.Normalization.t, Goal.t)
  | SolveConstraintsGlobal(Command.Normalization.t)
  | ShowGoals(Command.Normalization.t)
  | SearchAbout(Command.Normalization.t, string)
  | Give(Goal.t)
  | GiveForce(Goal.t)
  | Refine(Goal.t)
  | RefinePatternLambda(Goal.t)
  | ElaborateAndGive(Command.Normalization.t, string, Goal.t)
  | Auto(Command.Normalization.t, Goal.t)
  | AutoAll(Command.Normalization.t)
  | Case(Goal.t)
  | HelperFunctionType(Command.Normalization.t, string, Goal.t)
  | InferType(Command.Normalization.t, string, Goal.t)
  | InferTypeGlobal(Command.Normalization.t, string)
  | Context(Command.Normalization.t, Goal.t)
  | GoalType(Command.Normalization.t, Goal.t)
  | GoalTypeAndContext(Command.Normalization.t, Goal.t)
  | GoalTypeContextAndInferredType(Command.Normalization.t, string, Goal.t)
  | GoalTypeContextAndCheckedType(Command.Normalization.t, string, Goal.t)
  | ModuleContents(Command.Normalization.t, string, Goal.t)
  | ModuleContentsGlobal(Command.Normalization.t, string)
  | ComputeNormalForm(Command.ComputeMode.t, string, Goal.t)
  | ComputeNormalFormGlobal(Command.ComputeMode.t, string)
  | WhyInScope(string, Goal.t)
  | WhyInScopeGlobal(string)
  // index of the filled interaction point, and the start and end (UTF-16 offsets) of the text filled into it
  | Highlight(int, int, int)

let toString = x =>
  switch x {
  | Load => "Load"
  | Compile => "Compile"
  | LoadHighlightingInfo => "LoadHighlightingInfo"
  | ToggleDisplayOfImplicitArguments => "ToggleDisplayOfImplicitArguments"
  | ToggleDisplayOfIrrelevantArguments => "ToggleDisplayOfIrrelevantArguments"
  | SetDisplayOfImplicitArguments(_) => "SetDisplayOfImplicitArguments"
  | SetDisplayOfIrrelevantArguments(_) => "SetDisplayOfIrrelevantArguments"
  | ShowConstraints(_) => "ShowConstraints"
  | SolveConstraints(_, _) => "SolveConstraints"
  | SolveConstraintsGlobal(_) => "SolveConstraintsGlobal"
  | ShowGoals(_) => "ShowGoals"
  | SearchAbout(_, _) => "SearchAbout"
  | Give(_) => "Give"
  | GiveForce(_) => "GiveForce"
  | Refine(_) => "Refine"
  | RefinePatternLambda(_) => "RefinePatternLambda"
  | ElaborateAndGive(_, _, _) => "ElaborateAndGive"
  | Auto(_) => "Auto"
  | AutoAll(_) => "AutoAll"
  | Case(_) => "Case"
  | HelperFunctionType(_, _, _) => "HelperFunctionType"
  | InferType(_, _, _) => "InferType"
  | InferTypeGlobal(_, _) => "InferTypeGlobal"
  | Context(_, _) => "Context"
  | GoalType(_, _) => "GoalType"
  | GoalTypeAndContext(_, _) => "GoalTypeAndContext"
  | GoalTypeContextAndInferredType(_, _, _) => "GoalTypeContextAndInferredType"
  | GoalTypeContextAndCheckedType(_, _, _) => "GoalTypeContextAndCheckedType"
  | ModuleContents(_, _, _) => "ModuleContents"
  | ModuleContentsGlobal(_, _) => "ModuleContentsGlobal"
  | ComputeNormalForm(_, _, _) => "ComputeNormalForm"
  | ComputeNormalFormGlobal(_, _) => "ComputeNormalFormGlobal"
  | WhyInScope(_, _) => "WhyInScope"
  | WhyInScopeGlobal(_) => "WhyInScopeGlobal"
  | Highlight(_, _, _) => "Highlight"
  }

// Does the request name a goal, or fill goals by their indices? After an abort, Agda has
// forgotten its goals, and it would load the file again from disk before running it, so
// the indices may no longer be the ones on screen.
let usesGoals = x =>
  switch x {
  | SolveConstraints(_, _)
  | SolveConstraintsGlobal(_)
  | Give(_)
  | GiveForce(_)
  | Refine(_)
  | RefinePatternLambda(_)
  | ElaborateAndGive(_, _, _)
  | Auto(_, _)
  | AutoAll(_)
  | Case(_)
  | HelperFunctionType(_, _, _)
  | InferType(_, _, _)
  | Context(_, _)
  | GoalType(_, _)
  | GoalTypeAndContext(_, _)
  | GoalTypeContextAndInferredType(_, _, _)
  | GoalTypeContextAndCheckedType(_, _, _)
  | ModuleContents(_, _, _)
  | ComputeNormalForm(_, _, _)
  | WhyInScope(_, _)
  | Highlight(_, _, _) => true
  | Load
  | Compile
  | LoadHighlightingInfo
  | ToggleDisplayOfImplicitArguments
  | ToggleDisplayOfIrrelevantArguments
  | SetDisplayOfImplicitArguments(_)
  | SetDisplayOfIrrelevantArguments(_)
  | ShowConstraints(_)
  | ShowGoals(_)
  | SearchAbout(_, _)
  | InferTypeGlobal(_, _)
  | ModuleContentsGlobal(_, _)
  | ComputeNormalFormGlobal(_, _)
  | WhyInScopeGlobal(_) => false
  }

// How much highlighting should be sent to the user interface?
type highlightingLevel =
  | None
  | NonInteractive
  | Interactive

// `Cmd_abort`, like Emacs's `agda2-abort`. It is not a `Request.t`: Agda answers it with no
// prompt of its own, so it must never be sent as a request that waits for one
let encodeAbort = filepath => `IOTCM "${filepath}" None Indirect Cmd_abort`

// What makes Agda exit by itself, in the order to send it. Agda acts on `Cmd_exit` only
// after the running command ends, so that command is aborted first. The path is empty
// because Agda loads the file a `Cmd_exit` names, if it is not the current one, before it
// exits. `Direct` because `Indirect` would leave a temporary highlighting file behind.
let encodeShutdown = [`IOTCM "" None Direct Cmd_abort`, `IOTCM "" None Direct Cmd_exit`]

// encode Request.t to String
let encode = (
  document: VSCode.TextDocument.t,
  version,
  filepath: string,
  backend: Config__Backend.t,
  highlightingMethod: bool,
  request,
) => {
  let highlightingMethod = highlightingMethod ? "Direct" : "Indirect"

  // the common first half
  let commonPart: highlightingLevel => string = level => {
    let level = switch level {
    | None => "None"
    | NonInteractive => "NonInteractive"
    | Interactive => "Interactive"
    }
    "IOTCM \"" ++ (filepath ++ ("\" " ++ (level ++ (" " ++ highlightingMethod))))
  }

  let buildRange = goal => Goal.makeHaskellRange(goal, document, version, filepath)
  // with LF line breaks, as the range counts CRLF as one character
  let buildContent = goal =>
    Goal.getContent(goal, document)->String.replaceAll("\r\n", "\n")->Parser.escape
  let backend = backend->Config__Backend.encode

  // assemble them
  switch request {
  | Load => `${commonPart(NonInteractive)}( Cmd_load "${filepath}" [] )`

  | Compile => `${commonPart(NonInteractive)}( Cmd_compile ${backend} "${filepath}" [] )`

  | LoadHighlightingInfo =>
    `${commonPart(NonInteractive)}( Cmd_load_highlighting_info "${filepath}" )`

  | ToggleDisplayOfImplicitArguments => `${commonPart(NonInteractive)}( ToggleImplicitArgs )`

  | ToggleDisplayOfIrrelevantArguments => `${commonPart(NonInteractive)}( ToggleIrrelevantArgs )`

  | SetDisplayOfImplicitArguments(shown) =>
    `${commonPart(NonInteractive)}( ShowImplicitArgs ${shown ? "True" : "False"} )`

  | SetDisplayOfIrrelevantArguments(shown) =>
    `${commonPart(NonInteractive)}( ShowIrrelevantArgs ${shown ? "True" : "False"} )`

  | ShowConstraints(normalization) =>
    if Util.Version.gte(version, "2.9.0") {
      let normalization = Command.Normalization.encode(normalization)
      `${commonPart(NonInteractive)}( Cmd_constraints ${normalization} )`
    } else {
      `${commonPart(NonInteractive)}( Cmd_constraints )`
    }

  | SolveConstraints(normalization, goal) =>
    let normalization = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_solveOne ${normalization} ${goal.indexString} noRange "" )`

  | SolveConstraintsGlobal(normalization) =>
    let normalization = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_solveAll ${normalization} )`

  | ShowGoals(normalization) =>
    let normalization = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_metas ${normalization} )`

  | SearchAbout(normalization, expr) =>
    let normalization = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)
    `${commonPart(NonInteractive)}( Cmd_search_about_toplevel ${normalization} "${content}" )`

  // Related issue and commit of agda/agda
  // https://github.com/agda/agda/issues/2730
  // https://github.com/agda/agda/commit/021e6d24f47bac462d8bc88e2ea685d6156197c4
  | Give(goal) =>
    let range = buildRange(goal)
    let content = buildContent(goal)
    `${commonPart(NonInteractive)}( Cmd_give WithoutForce ${goal.indexString} ${range} "${content}" )`

  // like `Give`, but Agda skips the termination recheck of the surrounding function
  // and the double check of the elaborated term
  | GiveForce(goal) =>
    let range = buildRange(goal)
    let content = buildContent(goal)
    `${commonPart(NonInteractive)}( Cmd_give WithForce ${goal.indexString} ${range} "${content}" )`

  | Refine(goal) =>
    let index: string = string_of_int(goal.index)
    let content: string = buildContent(goal)
    let range: string = buildRange(goal)
    `${commonPart(NonInteractive)}( Cmd_refine_or_intro False ${index} ${range} "${content}" )`

  // like `Refine`, but fills an empty function goal with `λ { x → ? }` instead of `λ x → ?`
  | RefinePatternLambda(goal) =>
    let index: string = string_of_int(goal.index)
    let content: string = buildContent(goal)
    let range: string = buildRange(goal)
    `${commonPart(NonInteractive)}( Cmd_refine_or_intro True ${index} ${range} "${content}" )`

  | ElaborateAndGive(normalization, expr, goal) =>
    let index = string_of_int(goal.index)
    let normalization = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(
        NonInteractive,
      )}( Cmd_elaborate_give ${normalization} ${index} noRange "${content}" )`

  | Auto(normalization, goal) =>
    let normalization = Command.Normalization.encode(normalization)
    let index: string = string_of_int(goal.index)
    let content: string = buildContent(goal)
    let range: string = buildRange(goal)
    `${commonPart(NonInteractive)}( Cmd_autoOne ${normalization} ${index} ${range} "${content}" )`

  | AutoAll(normalization) =>
    let normalization = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_autoAll ${normalization} )`

  | Case(goal) =>
    let range = buildRange(goal)
    let content = buildContent(goal)
    `${commonPart(NonInteractive)}( Cmd_make_case ${goal.indexString} ${range} "${content}" )`

  | HelperFunctionType(normalization, expr, goal) =>
    let index = string_of_int(goal.index)
    let normalization = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(
        NonInteractive,
      )}( Cmd_helper_function ${normalization} ${index} noRange "${content}" )`

  | InferType(normalization, expr, goal) =>
    let index = string_of_int(goal.index)
    let normalization = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)
    `${commonPart(NonInteractive)}( Cmd_infer ${normalization} ${index} noRange "${content}" )`

  | InferTypeGlobal(normalization, expr) =>
    let normalization = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(None)}( Cmd_infer_toplevel ${normalization} "${content}" )`

  | Context(normalization, goal) =>
    let index = string_of_int(goal.index)
    let normalization = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_context ${normalization} ${index} noRange "" )`

  | GoalType(normalization, goal) =>
    let index = string_of_int(goal.index)
    let normalization = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_goal_type ${normalization} ${index} noRange "" )`

  | GoalTypeAndContext(normalization, goal) =>
    let index: string = string_of_int(goal.index)
    let normalization: string = Command.Normalization.encode(normalization)
    `${commonPart(NonInteractive)}( Cmd_goal_type_context ${normalization} ${index} noRange "" )`

  | GoalTypeContextAndInferredType(normalization, expr, goal) =>
    let index: string = string_of_int(goal.index)
    let normalization: string = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(
        NonInteractive,
      )}( Cmd_goal_type_context_infer ${normalization} ${index} noRange "${content}" )`

  | GoalTypeContextAndCheckedType(normalization, expr, goal) =>
    let index: string = string_of_int(goal.index)
    let normalization: string = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(
        NonInteractive,
      )}( Cmd_goal_type_context_check ${normalization} ${index} noRange "${content}" )`

  | ModuleContents(normalization, expr, goal) =>
    let index: string = string_of_int(goal.index)
    let normalization: string = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(
        NonInteractive,
      )}( Cmd_show_module_contents ${normalization} ${index} noRange "${content}" )`

  | ModuleContentsGlobal(normalization, expr) =>
    let normalization: string = Command.Normalization.encode(normalization)
    let content = Parser.escape(expr)

    `${commonPart(None)}( Cmd_show_module_contents_toplevel ${normalization} "${content}" )`

  | ComputeNormalForm(computeMode, expr, goal) =>
    let index: string = string_of_int(goal.index)
    let computeMode: string = Command.ComputeMode.encode(computeMode)
    let content: string = Parser.escape(expr)
    `${commonPart(NonInteractive)}( Cmd_compute ${computeMode} ${index} noRange "${content}" )`

  | ComputeNormalFormGlobal(computeMode, expr) =>
    let computeMode: string = Command.ComputeMode.encode(computeMode)
    let content = Parser.escape(expr)
    `${commonPart(NonInteractive)}( Cmd_compute_toplevel ${computeMode} "${content}" )`

  | WhyInScope(expr, goal) =>
    let index: string = string_of_int(goal.index)
    let content: string = Parser.escape(expr)

    `${commonPart(NonInteractive)}( Cmd_why_in_scope ${index} noRange "${content}" )`

  | WhyInScopeGlobal(expr) =>
    let content = Parser.escape(expr)
    `${commonPart(None)}( Cmd_why_in_scope_toplevel "${content}" )`

  // Issue #77: like the Emacs mode, ask Agda to highlight the text just filled into an interaction point
  | Highlight(index, start, end_) =>
    let range = Goal.makeHaskellRangeOfOffsets(document, version, filepath, start, end_)
    let content =
      Editor.Text.get(
        document,
        VSCode.Range.make(
          VSCode.TextDocument.positionAt(document, start),
          VSCode.TextDocument.positionAt(document, end_),
        ),
      )
      // with LF line breaks, as the range counts CRLF as one character
      ->String.replaceAll("\r\n", "\n")
      ->Parser.escape
    // always Direct, so that the reply arrives as HighlightingInfoDirect instead of through temporary files
    `IOTCM "${filepath}" Interactive Direct( Cmd_highlight ${string_of_int(index)} ${range} "${content}" )`
  }
}
