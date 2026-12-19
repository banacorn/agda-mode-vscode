module Error = Connection__Error.CommWithAgda
module Scheduler = Connection__Scheduler
module Process = Connection__Transport__Process

module type Module = {
  type t
  // lifecycle
  let make: (~cwd: string, string, string) => promise<t>
  let destroy: t => promise<unit>
  // messaging
  let sendRequest: (t, string, Response.t => promise<unit>) => promise<result<unit, Error.t>>
  // writes `payload` (an encoded `Cmd_abort`) straight to Agda, only while a request awaits
  // its prompt; returns whether it was written
  let abort: (t, string) => bool
}

module Module: Module = {
  type t = {
    process: Process.t,
    version: string,
    path: string,
    chan: Chan.t<result<Parser.Incr.Gen.t<Response.Prioritized.t>, Error.t>>,
    mutable encountedFirstPrompt: bool,
    // a request has been written to Agda and its prompt has not come back yet
    mutable awaitingPrompt: bool,
  }

  let destroy = self => {
    self.chan->Chan.destroy
    self.encountedFirstPrompt = false
    Request.encodeShutdown->Array.forEach(payload => self.process->Process.send(payload)->ignore)
    self.process->Process.destroyGracefully
  }

  let wire = (self): unit => {
    // We use the prompt "Agda2>" as the delimiter of the end of a response
    // However, the prompt "Agda2>" also appears at the very start of the conversation
    // So this would be what it looks like:
    //    >>> request
    //      stop          <------- weird stop
    //      yield
    //      yield
    //      stop
    //    >> request
    //      yield
    //      yield
    //      stop
    let toResponse = Parser.Incr.Gen.flatMap(x =>
        switch x {
        | Error((no, e)) => Parser.Incr.Gen.Yield(Error(Parser.Error.SExpression(no, e)))
        | Ok(Parser.SExpression.A("Agda2>")) => Parser.Incr.Gen.Stop
        | Ok(tokens) => Parser.Incr.Gen.Yield(Response.Prioritized.parse(tokens))
        }
      , ...)

    // resolves the requests in the queue
    let handleResponse = (res: Parser.Incr.Gen.t<result<Response.Prioritized.t, Parser.Error.t>>) =>
      switch res {
      | Yield(Ok(response)) => self.chan->Chan.emit(Ok(Yield(response)))
      | Yield(Error(parseError)) => self.chan->Chan.emit(Error(ResponseParseError(parseError)))
      | Stop =>
        if self.encountedFirstPrompt {
          self.chan->Chan.emit(Ok(Stop))
        } else {
          // do nothing when encountering the first Stop
          self.encountedFirstPrompt = true
        }
      }

    // incremental S-expression
    let incrParser = Parser.SExpression.makeIncr(x => x->toResponse->handleResponse)

    // listens to the "data" event on the stdout
    // The chunk may contain various fractions of the Agda output
    Process.onOutput(self.process, x =>
      switch x {
      | Stdout(rawText) =>
        // sometimes Agda would return error messages from STDOUT
        if rawText->String.startsWith("Error:") {
          self.chan->Chan.emit(Error(ErrorFromAgda(rawText)))
        } else {
          // split the raw text into pieces and feed it to the parser
          rawText->Parser.splitToLines->Array.forEach(Parser.Incr.feed(incrParser, ...))
        }
      | Stderr(error) =>
        // sometimes Agda would return error messages from STDOUT
        self.chan->Chan.emit(Error(ErrorFromAgda(error)))
      | Event(e) => self.chan->Chan.emit(Error(Process(e)))
      }
    )->ignore
  }

  let make = async (~cwd, path, version) => {
    let args = Array.concat(["--interaction"], Config.Connection.getCommandLineOptions())
    let conn = {
      process: Process.make(~shell=false, ~cwd, path, args),
      version,
      path,
      chan: Chan.make(),
      encountedFirstPrompt: false,
      awaitingPrompt: false,
    }
    wire(conn)
    conn
  }

  let onResponse = async (conn, callback) => {
    let scheduler = Scheduler.make()
    // this promise get resolved after all Responses has been received from Agda
    let (allResponsesReceivedPromise, allResponsesReceived, _) = Util.Promise_.pending()

    // There are 2 kinds of Responses
    //  NonLast Response :
    //    * get handled first
    //    * don't invoke `sendAgdaRequest`
    //  Last Response :
    //    * have priorities, those with the smallest priority number are executed first
    //    * only get handled:
    //        1. after prompt has reappeared
    //        2. after all NonLast Responses
    //        3. after all interactive highlighting is complete
    //    * may invoke `sendAgdaRequest`
    let listener: result<Parser.Incr.Gen.t<Response.Prioritized.t>, Error.t> => unit = x =>
      switch x {
      | Error(error) =>
        conn.awaitingPrompt = false
        // stop the Agda Response listener
        allResponsesReceived(Error(error))
      | Ok(Yield(NonLast(response))) =>
        scheduler->Scheduler.runNonLast(response => callback(response), response)
      | Ok(Yield(Last(priority, response))) => scheduler->Scheduler.addLast(priority, response)
      | Ok(Stop) =>
        conn.awaitingPrompt = false
        // stop the Agda Response listener
        allResponsesReceived(Ok())
      }

    // start listening for responses
    let listenerHandle = ref(None)
    listenerHandle := Some(conn.chan->Chan.on(listener))
    // stop listening for responses
    let result = await allResponsesReceivedPromise
    listenerHandle.contents->Option.forEach(destroyListener => destroyListener())
    // Handle deferred responses and wait for in-flight responses after both a
    // normal prompt and an error. Previously only the prompt path resolved the
    // "handled" promise, so stderr/process/parser errors deadlocked requests.
    await scheduler->Scheduler.runLast(response => callback(response))
    result
  }

  let sendRequest = (conn, request, handler): promise<result<unit, Error.t>> => {
    // this promise gets resolved after all Responses have been received and handled
    let promise = onResponse(conn, handler)
    conn.awaitingPrompt = true
    Process.send(conn.process, request)->ignore
    promise
  }

  // Agda's reader thread takes `Cmd_abort` out of its input at once, even while a
  // command runs. Sent while no command runs, it would be a silent no-op, and one sent
  // before the request it should interrupt would not interrupt it.
  let abort = (conn, payload) =>
    if conn.awaitingPrompt {
      Process.send(conn.process, payload)->ignore
      true
    } else {
      false
    }
}

include Module
