// The connection queue is reentrant: MakeCase must be able to load its result
// while the Case request is still being handled. Loads of the same document,
// however, must not overlap each other's offset snapshots, even in that context.
let withQueuedLoad = async (state: State.t, task) => {
  let previous = state.loadQueue
  let (finished, resolve, _) = Util.Promise_.pending()
  state.loadQueue = finished
  await previous
  try {
    let result = await task()
    resolve()
    result
  } catch {
  | exn =>
    resolve()
    raise(exn)
  }
}

// Whether a request was aborted, and whether its document needs a load after an abort,
// once `response` to `request` has arrived. `DoneAborting` flags the document. Only the
// interaction points of a load (or compile) that was not aborted clear the flag: Agda can
// report them just before the abort wins, and they arrive after `DoneAborting`.
let updateNeedsLoad = (request: Request.t, ~aborted, response: Response.t, needsLoad) =>
  switch (response, request) {
  | (DoneAborting, _) => (true, true)
  | (InteractionPoints(_), Load | Compile) if !aborted => (false, false)
  | _ => (aborted, needsLoad)
  }

let sendRequest = async (
  state: State.t,
  handleResponse: Response.t => promise<unit>,
  request: Request.t,
): unit => {
  let sendRequestAndHandleResponses = async (
    connection,
    state: State.t,
    request,
    handler: Response.t => promise<unit>,
  ) => {
    let composedHandler = state.middlewares->Array.reduceRight(handler, (h, mw) => mw(h))
    let aborted = ref(false)
    let onResponse = async response => {
      let (wasAborted, needsLoad) = updateNeedsLoad(
        request,
        ~aborted=aborted.contents,
        response,
        state.needsLoadAfterAbort,
      )
      aborted := wasAborted
      state.needsLoadAfterAbort = needsLoad
      let _ = await Registry__Connection.withOwnerContext(state.id, () => composedHandler(response))
      state.channels.log->Chan.emit(ResponseHandled(response))
    }
    let onDrop = json => state.channels.log->Chan.emit(ResponseDropped(JSON.stringify(json)))

    state.channels.log->Chan.emit(RequestSent(request))
    // only resolve the promise after:
    //  1. the result of connection has been displayed
    //  2. all responses have been handled
    let result = await Registry__Connection.execute(state.id, async connection => {
      let send = () =>
        Registry__Connection.untilClosed(connection, () =>
          Connection.sendRequest(connection, state.document, request, onResponse, onDrop)
        )
      switch request {
      // the document may have been closed while the request waited for its turn
      | _ if state.destroyed => Ok()
      // checked when the request reaches the connection, not when it is made: a request
      // queued behind the one that was interrupted is made before the abort is known
      | request if state.needsLoadAfterAbort && Request.usesGoals(request) =>
        await State__View.Panel.displayConnectionError(state, Closed)
        Ok()
      | Load =>
        // Take connection ownership first: a queued user load must not block
        // the automatic load dispatched by the Case request ahead of it.
        await withQueuedLoad(state, async () => {
          // Save and snapshot only once this request owns the connection. A
          // queued load must not overwrite the snapshot of the active load, or
          // have that load's cleanup erase its edit history before its answer.
          let _ = await VSCode.TextDocument.save(state.document)
          Tokens.beginLoad(state.tokens, state.document)
          try {
            let result = await send()
            Tokens.endLoad(state.tokens)
            result
          } catch {
          | exn =>
            Tokens.endLoad(state.tokens)
            raise(exn)
          }
        })
      | _ => await send()
      }
    })

    switch result {
    // displaying would open the panel again
    | _ if state.destroyed => ()
    // dropped by an Abort: the interrupted request already displays "Aborted"
    | Error(Aborted) => ()
    | Error(Closed) =>
      // responses still being handled must not clear the flag
      aborted := true
      state.needsLoadAfterAbort = true
      await State__View.Panel.displayConnectionError(state, Closed)
    | Error(error) => await State__View.Panel.displayConnectionError(state, error)
    | Ok() =>
      // display the connection state
      await State__View.Panel.displayConnectionStatus(state, Some(connection))
      // update versions
      switch connection {
      | Agda(_, _, version) => state.agdaVersion = Some(version)
      | ALS(_, _, {agdaVersion}) => state.agdaVersion = Some(agdaVersion)
      | ALSWASM(_, _, _, {agdaVersion}) => state.agdaVersion = Some(agdaVersion)
      }
    }
  }

  if !state.destroyed {
    state.channels.log->Chan.emit(Log.Connection(Log.Connection.ActivationFlow(ActivationStarted)))
    let freshEstablishStarted = ref(false)
    let make = () => {
      freshEstablishStarted := true
      state.channels.log->Chan.emit(Log.Connection(Log.Connection.ActivationFlow(FreshEstablishStarted)))
      Connection.makeWithFallback(
        state.platformDeps,
        state.memento,
        state.globalStorageUri,
        Config.Connection.getAgdaPaths(),
        state.channels.log,
        ~cwd=Connection.workingDirectoryForDocument(state.document),
      )
    }

    switch await Registry__Connection.acquire(state.id, make) {
    | Error(error) =>
      state.channels.log->Chan.emit(Log.Connection(Log.Connection.ActivationFlow(ActivationFailed)))
      await State__View.Panel.displayConnectionError(state, error)
    | Ok(connection) =>
      if !freshEstablishStarted.contents {
        state.channels.log->Chan.emit(Log.Connection(Log.Connection.ActivationFlow(ExistingConnectionReused)))
      }
      state.channels.log->Chan.emit(Log.Connection(Log.Connection.ActivationFlow(ActivationSucceeded)))
      await sendRequestAndHandleResponses(connection, state, request, handleResponse)
    }
  }
}

// like `sendRequest` but collects all responses, for testing
let sendRequestAndCollectResponses = async (state: State.t, request: Request.t): array<
  Response.t,
> => {
  let responses = ref([])
  let responseHandler = async response => {
    responses.contents->Array.push(response)
  }
  await state->sendRequest(responseHandler, request)
  responses.contents
}
