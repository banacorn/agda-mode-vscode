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
    let onResponse = async response => {
      let _ = await Registry__Connection.withOwnerContext(state.id, () => composedHandler(response))
      state.channels.log->Chan.emit(ResponseHandled(response))
    }
    let onDrop = json => state.channels.log->Chan.emit(ResponseDropped(JSON.stringify(json)))

    state.channels.log->Chan.emit(RequestSent(request))
    // only resolve the promise after:
    //  1. the result of connection has been displayed
    //  2. all responses have been handled
    let result = await Registry__Connection.execute(state.id, async connection => {
      switch request {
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
            let result = await Connection.sendRequest(
              connection,
              state.document,
              request,
              onResponse,
              onDrop,
            )
            Tokens.endLoad(state.tokens)
            result
          } catch {
          | exn =>
            Tokens.endLoad(state.tokens)
            raise(exn)
          }
        })
      | _ => await Connection.sendRequest(connection, state.document, request, onResponse, onDrop)
      }
    })

    switch result {
    // dropped by an Abort: the interrupted request already displays "Aborted"
    | Error(Aborted) => ()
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
