type filepath = string
type index = int

module GiveAction = {
  type t =
    | GiveParen
    | GiveNoParen
    | GiveString(string)

  let decode = {
    open JsonCombinators.Json.Decode
    Util.Decode.sum(x => {
      switch x {
      | "GiveString" => Payload(string->map(s => GiveString(s)))
      | "GiveParen" => TagOnly(GiveParen)
      | "GiveNoParen" => TagOnly(GiveNoParen)
      | tag => raise(DecodeError("[Response.GiveAction] Unknown constructor: " ++ tag))
      }
    })
  }
}

type makeCaseType =
  | Function
  | ExtendedLambda

module DisplayInfo = {
  type t =
    | Generic(string, array<Item.t>)
    | CompilationOk(string)
    | CompilationOkALS(array<Message.t>, array<Message.t>)
    | Constraints(option<string>)
    | AllGoalsWarnings(string, string)
    | AllGoalsWarningsALS(
        string,
        array<Item.t>,
        array<Item.t>,
        array<Message.t>,
        array<Message.t>,
      )
    | Time(string)
    | Error(string)
    | Intro(string)
    | Auto(string)
    | ModuleContents(string)
    | SearchAbout(string)
    | WhyInScope(string)
    | NormalForm(string)
    | GoalType(string)
    | CurrentGoal(string)
    | CurrentGoalALS(Item.t)
    | InferredType(string)
    | InferredTypeALS(Item.t)
    | Context(string)
    | HelperFunction(string)
    | Version(string)
  let toString = x =>
    switch x {
    | Generic(header, _body) => header
    | CompilationOk(string) => "CompilationOk " ++ string
    | CompilationOkALS(_warnings, _errors) => "[ALS] CompilationOk"
    | Constraints(None) => "Constraints"
    | Constraints(Some(string)) => "Constraints " ++ string
    | AllGoalsWarnings(title, _body) => "AllGoalsWarnings " ++ title
    | AllGoalsWarningsALS(header, _goals, _metas, _warnings, _errors) =>
      "[ALS] AllGoalsWarnings " ++ header
    | Time(string) => "Time " ++ string
    | Error(string) => "Error " ++ string
    | Intro(string) => "Intro " ++ string
    | Auto(string) => "Auto " ++ string
    | ModuleContents(string) => "ModuleContents " ++ string
    | SearchAbout(string) => "SearchAbout " ++ string
    | WhyInScope(string) => "WhyInScope " ++ string
    | NormalForm(string) => "NormalForm " ++ string
    | GoalType(string) => "GoalType " ++ string
    | CurrentGoal(string) => "CurrentGoal " ++ string
    | CurrentGoalALS(_item) => "[ALS] CurrentGoal"
    | InferredType(string) => "InferredType " ++ string
    | InferredTypeALS(_item) => "InferredType "
    | Context(string) => "Context " ++ string
    | HelperFunction(string) => "HelperFunction " ++ string
    | Version(string) => "Version " ++ string
    }

  let parse = (xs: array<Parser.SExpression.t>): option<t> => {
    switch xs[1] {
    | Some(A(payload)) =>
      switch xs[0] {
      | Some(A("*Compilation result*")) => Some(CompilationOk(payload))
      | Some(A("*Constraints*")) =>
        switch payload {
        | "nil" => Some(Constraints(None))
        | _ => Some(Constraints(Some(payload)))
        }
      | Some(A("*Helper function*")) => Some(HelperFunction(payload))
      | Some(A("*Error*")) => Some(Error(payload))
      | Some(A("*Auto*")) => Some(Auto(payload))
      | Some(A("*Time*")) => Some(Time(payload))
      | Some(A("*Normal Form*")) => Some(NormalForm(payload))
      | Some(A("*Head Normal Form*")) => Some(NormalForm(payload))
      | Some(A("*Search About*")) => Some(SearchAbout(payload))
      | Some(A("*Inferred Type*")) => Some(InferredType(payload))
      | Some(A("*Current Goal*")) => Some(CurrentGoal(payload))
      | Some(A("*Goal type etc.*")) => Some(GoalType(payload))
      | Some(A("*Module contents*")) => Some(ModuleContents(payload))
      | Some(A("*Scope Info*")) => Some(WhyInScope(payload))
      | Some(A("*Context*")) => Some(Context(payload))
      | Some(A("*Intro*")) => Some(Intro(payload))
      | Some(A("*Agda Version*")) => Some(Version(payload))
      | Some(A(title)) => Some(AllGoalsWarnings(title, payload))
      | _ => None
      }
    | _ => None
    }
  }
}

// Here's the corresponding datatype in Haskell:
// https://github.com/agda/agda/blob/master/src/full/Agda/Interaction/Response.hs
// Note that, we are not trying to replicate that datatype,
// just the portion conveyed by the Emacs Lisp protocol

type t =
  // The last field of the HighlightingInfo responses is the file the highlighting is for,
  // `None` for the current document
  //
  // agda2-highlight-add-annotations
  | HighlightingInfoDirect(bool, array<Token.t<Tokens.agdaOffset>>, option<filepath>)
  // agda2-highlight-load-and-delete-action
  | HighlightingInfoIndirect(filepath, option<filepath>)
  | HighlightingInfoIndirectJSON(filepath, option<filepath>)
  // agda2-status-action
  | Status(
      // Has the module been successfully type checked?
      bool,
      // Are implicit arguments displayed?
      bool,
      // Are irrelevant arguments displayed?
      bool,
    )
  // agda2-maybe-goto
  | JumpToError(filepath, int)
  // agda2-goals-action
  | InteractionPoints(array<index>)
  // agda2-give-action
  | GiveAction(index, GiveAction.t)
  // agda2-make-case-action
  // agda2-make-case-action-extendlam
  | MakeCase(makeCaseType, array<string>)
  // agda2-solveAll-action
  | SolveAll(array<(index, string)>)
  // agda2-info-action
  // agda2-info-action-and-copy
  // the annotations Agda 2.9+ appends to agda2-info-action:
  // 0-based code-point offsets into the displayed text
  | DisplayInfo(DisplayInfo.t, array<Token.t<Token.agdaOffset>>)
  | ClearRunningInfo
  // agda2-verbose
  // the annotations Agda 2.9+ appends, as in DisplayInfo
  | RunningInfo(int, string, array<Token.t<Token.agdaOffset>>)
  | // agda2-highlight-clear
  ClearHighlighting
  | // agda2-abort-done
  DoneAborting
  | // agda2-exit-done
  DoneExiting
  | // CompleteHighlightingAndMakePromptReappear is not sent by Agda, but inserted by ourselves to indicate that
  // all "non-last commands" have been handled, and the highlighting should be completed and prompt should reappear
  // so that we can proceed to handle "last commands"
  CompleteHighlightingAndMakePromptReappear

let toString = x =>
  switch x {
  | HighlightingInfoDirect(keepHighlighting, annotations, _target) =>
    "HighlightingInfoDirect " ++
    ((keepHighlighting ? "Keep " : "Remove ") ++
    (" " ++ (annotations->Array.length->string_of_int ++ " annotations")))
  | HighlightingInfoIndirect(filepath, _target) => "HighlightingInfoIndirect " ++ filepath
  | HighlightingInfoIndirectJSON(filepath, _target) => "HighlightingInfoIndirectJSON " ++ filepath
  | Status(checked, displayImplicit, _displayIrrelevant) =>
    "Status: implicit arguments " ++
    ((displayImplicit ? "displayed, " : "not displayed, ") ++
    ("module " ++ (checked ? "type checked" : "not type checked")))
  | JumpToError(filepath, n) => "JumpToError " ++ (filepath ++ (" " ++ string_of_int(n)))
  | InteractionPoints(points) => "InteractionPoints " ++ points->Util.Pretty.array(string_of_int)
  | GiveAction(index, GiveParen) => "GiveAction " ++ (string_of_int(index) ++ " Paren")
  | GiveAction(index, GiveNoParen) => "GiveAction " ++ (string_of_int(index) ++ " NoParen")
  | GiveAction(index, GiveString(string)) =>
    "GiveAction " ++ (string_of_int(index) ++ (" String " ++ string))
  | MakeCase(Function, payload) => "MakeCase Function " ++ payload->Util.Pretty.array(x => x)
  | MakeCase(ExtendedLambda, payload) =>
    "MakeCase ExtendedLambda " ++ payload->Util.Pretty.array(x => x)
  | SolveAll(solutions) =>
    "SolveAll " ++ solutions->Util.Pretty.array(((i, s)) => string_of_int(i) ++ (" " ++ s))
  | DisplayInfo(info, _annotations) => "DisplayInfo " ++ DisplayInfo.toString(info)
  | ClearRunningInfo => "ClearRunningInfo"
  | RunningInfo(int, string, _annotations) => "RunningInfo " ++ (string_of_int(int) ++ (" " ++ string))
  | ClearHighlighting => "ClearHighlighting"
  | DoneAborting => "DoneAborting"
  | DoneExiting => "DoneExiting"
  | CompleteHighlightingAndMakePromptReappear => "CompleteHighlightingAndMakePromptReappear"
  }

let parse = (xs: Parser.SExpression.t): result<t, Parser.Error.t> => {
  let err = n => Error(Parser.Error.Response(n, xs))
  switch xs {
  | A(_) => err(0)
  | L(xs) =>
    // the highlighting annotations Agda 2.9+ appends from position `start` on.
    // `Token.parse` subtracts 1 from file offsets, which are 1-based;
    // these offsets are 0-based, so add the 1 back.
    let annotationsFrom = start =>
      xs
      ->Array.sliceToEnd(~start)
      // drop aspect names agda-mode does not know, such as Agda 2.9's `url`
      ->Array.filterMap(x => Token.parseWith(~aspect=Highlighting__AgdaAspect.parseKnown, x))
      ->Array.map(token => {...token, start: token.start + 1, end: token.end + 1})
    // the file Agda 2.9+ says the highlighting is for, `nil` for the current document
    let parseTarget = x =>
      switch x {
      | Some(Parser.SExpression.A("nil")) => None
      | Some(A(filepath)) => Some(filepath)
      | _ => None
      }
    switch xs[0] {
    | Some(A("agda2-highlight-add-annotations")) =>
      // Agda 2.9+ puts the target before the flag, so that two atoms come before the annotations;
      // `Token.parseDirectHighlightings` drops the second one
      let (target, flag) = switch (xs[1], xs[2]) {
      | (target, Some(A(_)) as flag) => (parseTarget(target), flag)
      | (flag, _) => (None, flag)
      }
      let annotations = Token.parseDirectHighlightings(xs)
      switch flag {
      | Some(A("remove")) => Ok(HighlightingInfoDirect(false, annotations, target))
      | Some(A("nil")) => Ok(HighlightingInfoDirect(true, annotations, target))
      | _ => Ok(HighlightingInfoDirect(true, [], target))
      }
    | Some(A("agda2-highlight-load-and-delete-action")) =>
      switch xs[1] {
      | Some(A(filepath)) => Ok(HighlightingInfoIndirect(filepath, parseTarget(xs[2])))
      | _ => err(2)
      }
    | Some(A("agda2-status-action")) =>
      switch xs[1] {
      | Some(A(status)) =>
        let pulp = status->String.split(",")
        Ok(
          Status(
            pulp->Array.includes("Checked"),
            pulp->Array.includes("ShowImplicit"),
            pulp->Array.includes("ShowIrrelevant"),
          ),
        )
      | _ => Ok(Status(false, false, false))
      }
    | Some(A("agda2-maybe-goto")) =>
      switch xs[1] {
      | Some(L([A(filepath), _, A(index')])) =>
        int_of_string_opt(index')
        ->Option.flatMap(index => Some(JumpToError(filepath, index)))
        ->Option.mapOr(err(3), x => Ok(x))
      | _ => err(4)
      }
    | Some(A("agda2-goals-action")) =>
      switch xs[1] {
      | Some(xs) => Ok(InteractionPoints(xs->Parser.SExpression.flatten->Array.filterMap(int_of_string_opt)))
      | _ => err(5)
      }
    | Some(A("agda2-give-action")) =>
      switch xs[1] {
      | Some(A(index')) =>
        int_of_string_opt(index')
        ->Option.flatMap(i =>
          switch xs[2] {
          | Some(A("paren")) => Some(GiveAction(i, GiveParen))
          | Some(A("no-paren")) => Some(GiveAction(i, GiveNoParen))
          | Some(A(result)) => Some(GiveAction(i, GiveString(result)))
          | Some(L(_)) => None
          | _ => None
          }
        )
        ->Option.mapOr(err(6), x => Ok(x))
      | _ => err(7)
      }
    | Some(A("agda2-make-case-action")) =>
      switch xs[1] {
      | Some(xs) => Ok(MakeCase(Function, Parser.SExpression.flatten(xs)))
      | _ => err(8)
      }
    | Some(A("agda2-make-case-action-extendlam")) =>
      switch xs[1] {
      | Some(xs) => Ok(MakeCase(ExtendedLambda, Parser.SExpression.flatten(xs)))
      | _ => err(9)
      }
    | Some(A("agda2-solveAll-action")) =>
      switch xs[1] {
      | Some(xs) =>
        let xs = Parser.SExpression.flatten(xs)

        let isEven = i => Int32.rem(Int32.of_int(i), Int32.of_int(2)) == Int32.of_int(0)

        let i = ref(0)
        let solutions = xs->Array.filterMap(token => {
          let solution = if isEven(i.contents) {
            int_of_string_opt(token)->Option.flatMap(index =>
              xs[i.contents + 1]->Option.map(s => (index, s))
            )
          } else {
            None
          }
          i := i.contents + 1
          solution
        })
        Ok(SolveAll(solutions))
      | _ => err(10)
      }
    | Some(A("agda2-info-action"))
    | Some(A("agda2-info-action-and-copy")) =>
      switch xs[1] {
      | Some(A("*Type-checking*")) =>
        switch xs[3] {
        | Some(A("t")) =>
          switch xs[2] {
          | Some(A(message)) => Ok(RunningInfo(1, message, annotationsFrom(4)))
          | _ => err(11)
          }
        | _ => Ok(ClearRunningInfo)
        }
      | _ =>
        switch DisplayInfo.parse(xs->Array.sliceToEnd(~start=1)) {
        | Some(info) =>
          // Agda 2.9+ appends highlighting annotations after the append flag.
          Ok(DisplayInfo(info, annotationsFrom(4)))
        | None => err(12)
        }
      }
    | Some(A("agda2-verbose")) =>
      switch xs[1] {
      | Some(A(message)) => Ok(RunningInfo(2, message, annotationsFrom(2)))
      | _ => err(13)
      }
    // NOTE: now there are 2 kinds of "agda2-highlight-clear", "TokenBased" and "NotOnlyTokenBased"
    // We should do something about this
    | Some(A("agda2-highlight-clear")) => Ok(ClearHighlighting)
    | Some(A("agda2-abort-done")) => Ok(DoneAborting)
    | Some(A("agda2-exit-done")) => Ok(DoneExiting)
    | _ => err(14)
    }
  }
}

module Prioritized = {
  type response = t
  type t =
    | NonLast(response)
    | Last(int, response)

  let toString = x =>
    switch x {
    | NonLast(response) => "NonLast " ++ toString(response)
    | Last(n, response) => "Last(" ++ (string_of_int(n) ++ (") " ++ toString(response)))
    }

  let parse = (xs: Parser.SExpression.t): result<t, Parser.Error.t> =>
    switch //        the following text from `agda-mode.el` explains what are those
    //        "last . n" prefixes for:
    //            Every command is run by this function, unless it has the form
    //            "(('last . priority) . cmd)", in which case it is run by
    //            `agda2-run-last-commands' at the end, after the Agda2 prompt
    //            has reappeared, after all non-last commands, and after all
    //            interactive highlighting is complete. The last commands can have
    //            different integer priorities; those with the lowest priority are
    //            executed first.
    // Read the priorities of expressions like this:
    //  [["last", ".", "1"], ".", ["agda2-goals-action", []]]
    // Expressions without the prefix have priority `0` (gets executed first)
    xs {
    | L([L([A("last"), A("."), A(priority)]), A("."), xs]) =>
      parse(xs)->Result.map(response => Last(int_of_string(priority), response))
    | _ => parse(xs)->Result.map(response => NonLast(response))
    }
}
