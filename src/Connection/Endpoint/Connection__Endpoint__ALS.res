module Scheduler = Connection__Scheduler
module Error = Connection__Error.CommWithALS
module LSP = Connection__Protocol__LSP

type version = string

module CommandReq = {
  type t = SYN | Command(string)

  let encode = {
    open JsonCombinators.Json.Encode
    Util.Encode.sum(x =>
      switch x {
      | SYN => TagOnly("CmdReqSYN")
      | Command(raw) => Payload("CmdReq", string(raw))
      }
    )
  }
}

module CommandRes = {
  type t =
    | ACK(version, option<version>) // agda version, language server version (ALS v6 and later)
    | Result(option<Connection__Error.CommWithALS.CommandErr.t>)
    | Unknown(string) // a tag this version does not know, treated as success

  let fromJsError = (error: 'a): string => %raw("function (e) {return e.toString()}")(error)

  let decode = {
    open JsonCombinators.Json.Decode
    field("tag", string)->flatMap(tag =>
      switch tag {
      | "CmdResACK" =>
        // ALS v5 and prior: agda version only
        // ALS v6 and later: agda version + language server version
        field("contents", 
          oneOf([
            pair(string, int)->map(((agdaVersion, alsVersion)) => ACK(agdaVersion, Some(alsVersion->string_of_int))),
            string->map(agdaVersion => ACK(agdaVersion, None))
          ])
        )
      | "CmdRes" =>
        field("contents", option(Connection__Error.CommWithALS.CommandErr.decode))->map(error => Result(error))
      | tag => custom(_ => Unknown(tag))
      }
    )
  }
}

module ALSResponse = {
  // called with the error and the JSON of an item that fails to decode
  type onBadItem = (string, JSON.t) => unit

  // decodes a list one item at a time, with `placeholder` for an item that fails
  let items = (decoder, placeholder, onBadItem: onBadItem) => {
    open JsonCombinators.Json.Decode
    array(
      custom(json =>
        switch json->decode(decoder) {
        | Ok(item) => item
        | Error(msg) =>
          onBadItem(msg, json)
          placeholder
        }
      ),
    )
  }

  let placeholder = "This item could not be read from the Agda Language Server."
  let goals = items(Item.decode, Item.plainText(placeholder), ...)
  let messages = items(Message.decode, {Message.text: placeholder, annotations: []}, ...)

  module DisplayInfo = {
    type t =
      | Generic(string, array<Item.t>)
      | CompilationOk(array<Message.t>, array<Message.t>)
      | AllGoalsWarnings(
          string,
          array<Item.t>,
          array<Item.t>,
          array<Message.t>,
          array<Message.t>,
        )
      | CurrentGoal(Item.t)
      | InferredType(Item.t)
      | Auto(string)
      | Error'(Message.t)
      | Time(string)
      | NormalForm(string)
      | Unknown(string) // a tag this version does not know, skipped

    let decode = (onBadItem: onBadItem) => {
      open JsonCombinators.Json.Decode
      Util.Decode.sum(x =>
        switch x {
        | "DisplayInfoGeneric" =>
          Payload(
            pair(string, goals(onBadItem))->map(((header, items)) => Generic(header, items)),
          )
        | "DisplayInfoAllGoalsWarnings" =>
          Payload(
            Util.Decode.tuple5(
              string,
              goals(onBadItem),
              goals(onBadItem),
              messages(onBadItem),
              messages(onBadItem),
            )->map(((header, goals, metas, warnings, errors)) => AllGoalsWarnings(
              header,
              goals,
              metas,
              warnings,
              errors,
            )),
          )
        | "DisplayInfoCurrentGoal" => Payload(Item.decode->map(body => CurrentGoal(body)))
        | "DisplayInfoInferredType" => Payload(Item.decode->map(body => InferredType(body)))
        | "DisplayInfoCompilationOk" =>
          Payload(
            pair(messages(onBadItem), messages(onBadItem))->map(((warnings, errors)) => CompilationOk(
              warnings,
              errors,
            )),
          )
        | "DisplayInfoAuto" => Payload(string->map(body => Auto(body)))
        | "DisplayInfoError" => Payload(Message.decode->map(message => Error'(message)))
        | "DisplayInfoTime" => Payload(string->map(body => Time(body)))
        | "DisplayInfoNormalForm" => Payload(string->map(body => NormalForm(body)))
        | tag => TagOnly(Unknown(tag))
        }
      )
    }
  }

  type t =
    | ResponseNonLast(Response.t)
    | ResponseLast(int, Response.t)
    | ResponseParseError(Parser.Error.t)
    | ResponseEnd
    | ResponseIgnored(string) // a tag this version does not know, skipped

  let toString = x =>
    switch x {
    | ResponseNonLast(s) => Response.toString(s)
    | ResponseLast(i, s) => "[Last " ++ string_of_int(i) ++ "] " ++ Response.toString(s)
    | ResponseParseError(e) => Parser.Error.toString(e)
    | ResponseEnd => "========"
    | ResponseIgnored(tag) => "[Ignored] " ++ tag
    }

  let decode = (onBadItem: onBadItem) => {
    open JsonCombinators.Json.Decode
    Util.Decode.sum(x =>
      switch x {
      // ALS v11 and older send the bare payload, later ALS sends [payload, target]
      | "ResponseHighlightingInfoDirect" =>
        Payload(
          oneOf([
            pair(Token.decodeResponseHighlightingInfoDirect, option(string)),
            Token.decodeResponseHighlightingInfoDirect->map(payload => (payload, None)),
          ])->map((((keepHighlighting, infos), target)) => ResponseNonLast(
            Response.HighlightingInfoDirect(keepHighlighting, infos, target),
          )),
        )
      | "ResponseHighlightingInfoIndirect" =>
        Payload(
          oneOf([
            pair(string, option(string)),
            string->map(filePath => (filePath, None)),
          ])->map(((filePath, target)) => ResponseNonLast(
            Response.HighlightingInfoIndirectJSON(filePath, target),
          )),
        )
      | "ResponseDisplayInfo" =>
        Payload(
          DisplayInfo.decode(onBadItem)->map(info =>
            switch info {
            | Generic(header, body) => ResponseNonLast(DisplayInfo(Generic(header, body), []))
            | AllGoalsWarnings(header, goals, metas, warnings, errors) =>
              ResponseNonLast(
                Response.DisplayInfo(AllGoalsWarningsALS(header, goals, metas, warnings, errors), []),
              )
            | CurrentGoal(item) => ResponseNonLast(Response.DisplayInfo(CurrentGoalALS(item), []))
            | InferredType(item) => ResponseNonLast(Response.DisplayInfo(InferredTypeALS(item), []))
            | CompilationOk(warnings, errors) =>
              ResponseNonLast(Response.DisplayInfo(CompilationOkALS(warnings, errors), []))
            | Auto(body) => ResponseNonLast(Response.DisplayInfo(Auto(body), []))
            | Error'({text, annotations}) =>
              ResponseNonLast(Response.DisplayInfo(Error(text), annotations))
            | Time(body) => ResponseNonLast(Response.DisplayInfo(Time(body), []))
            | NormalForm(body) => ResponseNonLast(Response.DisplayInfo(NormalForm(body), []))
            | Unknown(tag) => ResponseIgnored(tag)
            }
          ),
        )
      | "ResponseStatus" =>
        Payload(
          // older ALS sends two flags (no irrelevant-arguments flag), newer ALS sends three
          oneOf([
            tuple3(bool, bool, bool)->map(((checked, displayImplicit, displayIrrelevant)) => ResponseNonLast(
              Response.Status(checked, displayImplicit, displayIrrelevant),
            )),
            pair(bool, bool)->map(((checked, displayImplicit)) => ResponseNonLast(
              Response.Status(checked, displayImplicit, false),
            )),
          ]),
        )
      | "ResponseRunningInfo" =>
        Payload(
          pair(int, Message.decode)->map(((verbosity, {text, annotations})) => ResponseNonLast(
            Response.RunningInfo(verbosity, text, annotations),
          )),
        )
      | "ResponseClearHighlightingTokenBased" =>
        TagOnly(ResponseNonLast(Response.ClearHighlighting))
      | "ResponseClearHighlightingNotOnlyTokenBased" =>
        TagOnly(ResponseNonLast(Response.ClearHighlighting))
      | "ResponseClearRunningInfo" => TagOnly(ResponseNonLast(Response.ClearRunningInfo))
      | "ResponseDoneAborting" => TagOnly(ResponseNonLast(Response.DoneAborting))
      | "ResponseDoneExiting" => TagOnly(ResponseNonLast(Response.DoneExiting))
      | "ResponseGiveAction" =>
        Payload(
          pair(int, Response.GiveAction.decode)->map(((id, giveAction)) => ResponseNonLast(
            Response.GiveAction(id, giveAction),
          )),
        )
      | "ResponseInteractionPoints" =>
        Payload(array(int)->map(ids => ResponseLast(1, InteractionPoints(ids))))
      | "ResponseMakeCaseFunction" =>
        Payload(
          array(string)->map(payload => ResponseLast(2, Response.MakeCase(Function, payload))),
        )
      | "ResponseMakeCaseExtendedLambda" =>
        Payload(
          array(string)->map(payload => ResponseLast(
            2,
            Response.MakeCase(ExtendedLambda, payload),
          )),
        )
      | "ResponseSolveAll" =>
        Payload(
          array(pair(int, string))->map(payloads => ResponseLast(2, Response.SolveAll(payloads))),
        )
      | "ResponseJumpToError" =>
        Payload(
          pair(string, int)->map(((filePath, offset)) => ResponseLast(
            3,
            Response.JumpToError(filePath, offset),
          )),
        )
      | "ResponseEnd" => TagOnly(ResponseEnd)
      | tag => TagOnly(ResponseIgnored(tag))
      }
    )
  }
}

module type Module = {
  type t = {
    client: LSP.t,
    agdaVersion: version,
    alsVersion: option<version>,
    method: Connection__Transport.t,
    // a command has been sent and its `ResponseEnd` has not come back yet
    mutable awaitingEnd: bool,
  }
  // lifecycle
  let make: (
    Connection__Transport.t,
    option<Connection__Protocol__LSP__Binding.executableOptions>,
    JSON.t,
  ) => promise<result<t, Error.t>>
  let destroy: t => promise<result<unit, Error.t>>
  // messaging
  let sendRequest: (
    t,
    string,
    Response.t => promise<unit>,
    JSON.t => unit,
  ) => promise<result<unit, Error.t>>
  // sends `payload` (an encoded `Cmd_abort`) to ALS, only while a request awaits its
  // `ResponseEnd`; returns whether it was sent
  let abort: (t, string) => bool
  // properties
  let getIPCMethod: t => Connection__Transport.t
}

module Module: Module = {
  type t = {
    client: LSP.t,
    agdaVersion: version,
    alsVersion: option<version>,
    method: Connection__Transport.t,
    // a command has been sent and its `ResponseEnd` has not come back yet
    mutable awaitingEnd: bool,
  }

  // catches exceptions occurred when decoding JSON values
  let decodeCommandRes = (json: JSON.t): result<CommandRes.t, Error.t> =>
    switch JsonCombinators.Json.decode(json, CommandRes.decode) {
    | Ok(response) => Ok(response)
    | Error(msg) => Error(CannotDecodeCommandRes(msg, json))
    }

  let decodeResponse = (json: JSON.t, onBadItem): result<ALSResponse.t, Error.t> =>
    switch JsonCombinators.Json.decode(json, ALSResponse.decode(onBadItem)) {
    | Ok(reaction) => Ok(reaction)
    | Error(msg) => Error(CannotDecodeResponse(msg, json))
    }

  let sendRequestPrim = async (client, request): result<CommandRes.t, Error.t> => {
    switch await client->LSP.sendRequest(CommandReq.encode(request)) {
    | Ok(json) => decodeCommandRes(json)
    | Error(error) => Error(Error.ConnectionError(error))
    | exception Exn.Error(exn) => Error(Error.ConnectionError(exn))
    }
  }

  // start the ALS client
  let make = async (method: Connection__Transport.t, lspOptions, options) => {
    switch await LSP.make("agda", "Agda Language Server", method, lspOptions, options) {
    | Error(error) => Error(Error.ConnectionError(error))
    | exception Exn.Error(error) => Error(Error.ConnectionError(error))
    | Ok(client) =>
      // send `ReqInitialize` and wait for `ResInitialize` before doing anything else
      switch await sendRequestPrim(client, SYN) {
      | Error(error) => Error(error)
      | Ok(Result(_)) | Ok(Unknown(_)) => Error(Error.Initialize)
      | Ok(ACK(agdaVersion, alsVersion)) =>
        Ok({client, agdaVersion, alsVersion, method, awaitingEnd: false})
      }
    }
  }

  // destroy the client
  let destroy = async self =>
    switch await self.client->LSP.destroy {
    | Ok(result) => Ok(result)
    | Error(error) => Error(Error.ConnectionError(error))
    | exception Exn.Error(exn) => Error(Error.ConnectionError(exn))
    }

  let sendRequest = async (self, request, handler, onDrop) => {
    let handler = response => handler(response)

    let scheduler = Scheduler.make()
    // waits for `ResponseEnd`
    let (waitForResponseEnd, resolve, _) = Util.Promise_.pending()

    // drop only this item, and keep the rest of its response
    let onBadItem = (msg, json) => {
      Js.log2(
        "[ALS] Dropped an item that failed to decode:",
        Error.toString(CannotDecodeResponse(msg, json)),
      )
      onDrop(json)
    }

    // listens for responses from Agda
    let stopListeningForNotifications = self.client->LSP.onRequest(async json => {
      switch decodeResponse(json, onBadItem) {
      | Ok(ResponseNonLast(responses)) => scheduler->Scheduler.runNonLast(handler, responses)
      | Ok(ResponseLast(priority, responses)) => scheduler->Scheduler.addLast(priority, responses)
      | Ok(ResponseParseError(e)) =>
        self.awaitingEnd = false
        resolve(Error(Error.ResponseParseError(e)))
      | Ok(ResponseEnd) =>
        self.awaitingEnd = false
        resolve(Ok())
      | Ok(ResponseIgnored(tag)) => Js.log2("[ALS] Ignored a response with an unknown tag:", tag)
      | Error(error) =>
        // drop only this response, and keep waiting for `ResponseEnd`
        Js.log2("[ALS] Dropped a response that failed to decode:", Error.toString(error))
        onDrop(json)
      }
      Ok(Js_json.null)
    })

    // sends `Command` and waits for `ResponseEnd`
    self.awaitingEnd = true
    let result = switch await sendRequestPrim(self.client, Command(request)) {
    | Error(error) => Error(error)
    | Ok(ACK(_)) => Error(Error.Initialize)
    | Ok(Result(Some(error))) => Error(Error.SendCommand(error))
    // waits for `ResponseEnd`
    | Ok(Result(None)) => await waitForResponseEnd
    | Ok(Unknown(tag)) =>
      Js.log2("[ALS] Accepted a command reply with an unknown tag:", tag)
      await waitForResponseEnd
    }
    // a request that failed gets no `ResponseEnd`
    self.awaitingEnd = false
    // stop listening for requests from server once `ResponseEnd` arrived
    stopListeningForNotifications->VSCode.Disposable.dispose->ignore
    // start handling Last Responses, after all NonLast Responses have been handled
    let _ = await scheduler->Scheduler.runLast(handler)
    result
  }

  // ALS answers an abort with nothing but the reply to its own request: the request it
  // interrupts ends by its own `ResponseEnd`. Sent while no command runs, it would be a
  // silent no-op.
  let abort = (self, payload) =>
    if self.awaitingEnd {
      sendRequestPrim(self.client, Command(payload))->ignore
      true
    } else {
      false
    }

  let getIPCMethod = conn => conn.method
}
include Module
