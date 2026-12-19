module Core = Connection__Core

type ownerId = string

module Resource = {
  type t = {
    connection: Core.t,
    mutable users: Belt.Set.String.t,
    mutable currentOwnerId: option<ownerId>,
    mutable queue: promise<unit>,
  }
}

module Connecting = {
  type t = {
    connectionEstablished: promise<result<Core.t, Core.Error.t>>,
    mutable releasedUsers: Belt.Set.String.t,
    // Abandons this attempt: `connect` stops waiting for the factory and settles with an error.
    cancel: unit => unit,
  }
}

module ExecutionContext = {
  type storage

  let storage: Js.Nullable.t<storage> = %raw(`(() => {
    if (typeof require !== "function") {
      return null;
    }
    try {
      const { AsyncLocalStorage } = require("node:async_hooks");
      return new AsyncLocalStorage();
    } catch (_) {
      return null;
    }
  })()`)

  @send
  external runWithOwner: (
    storage,
    ownerId,
    unit => promise<'a>,
  ) => promise<'a> = "run"

  @send external currentOwnerNullable: storage => Js.Nullable.t<ownerId> = "getStore"

  let withOwner = (id, task) =>
    switch Js.Nullable.toOption(storage) {
    | Some(storage) => storage->runWithOwner(id, task)
    | None => task()
    }

  let isOwnerActive = id =>
    switch Js.Nullable.toOption(storage) {
    | Some(storage) => storage->currentOwnerNullable->Js.Nullable.toOption == Some(id)
    | None => false
    }

  let hasAsyncOwnerContext = () =>
    switch Js.Nullable.toOption(storage) {
    | Some(_) => true
    | None => false
    }
}

type status =
  | Empty
  | Connecting(Connecting.t)
  | Active(Resource.t)
  | Closing(promise<unit>)

// The global singleton state for this window.
// Transitions are atomic because state updates occur synchronously before the first 'await'.
let status: ref<status> = ref(Empty)

// Counter for verification to track how many times a connection was actually established
let makeCount = ref(0)

//
// Observability (Scaffolding for Verification)
//

type view = {
  status: string,
  userCount: int,
  currentOwnerId: option<ownerId>,
  makeCount: int,
}

let inspect = (): view => {
  switch status.contents {
  | Empty => {status: "Empty", userCount: 0, currentOwnerId: None, makeCount: makeCount.contents}
  | Connecting(_) => {status: "Connecting", userCount: 0, currentOwnerId: None, makeCount: makeCount.contents}
  | Active(resource) => {
      status: "Active",
      userCount: resource.users->Belt.Set.String.size,
      currentOwnerId: resource.currentOwnerId,
      makeCount: makeCount.contents,
    }
  | Closing(_) => {status: "Closing", userCount: 0, currentOwnerId: None, makeCount: makeCount.contents}
  }
}

// the connection, if one is established and not closing
let activeConnection = (): option<Core.t> =>
  switch status.contents {
  | Active(resource) => Some(resource.connection)
  | _ => None
  }

// Ends every request that awaits an answer, for when the connection closes
let cutOffs: ref<array<unit => unit>> = ref([])

// Runs `task` while the connection is open, and ends with `Closed` when the connection closes
// first: a closed connection never answers, and whatever waits for it would hang.
let untilClosed = async (
  connection: Core.t,
  task: unit => promise<result<'a, Core.Error.t>>,
): result<'a, Core.Error.t> =>
  switch status.contents {
  | Active(resource) if resource.connection === connection =>
    let (closed, close, _) = Util.Promise_.pending()
    let cutOff = () => close(Error(Core.Error.Closed))
    cutOffs.contents->Array.push(cutOff)
    let forget = () => cutOffs := cutOffs.contents->Array.filter(other => other !== cutOff)
    switch await Promise.race([task(), closed]) {
    | result =>
      forget()
      result
    | exception exn =>
      forget()
      raise(exn)
    }
  | _ => Error(Core.Error.Closed)
  }

//
// Lifecycle Helpers
//

let terminate = async (resource: Resource.t) => {
  switch status.contents {
  | Closing(connectionDestroyed) => await connectionDestroyed
  | _ =>
    let (connectionDestroyed, resolve, _) = Util.Promise_.pending()
    status := Closing(connectionDestroyed)
    cutOffs.contents->Array.forEach(cutOff => cutOff())
    let destroyError = ref(None)
    // Util.log("Registry__Connection: Terminating connection", ())
    let _ = switch await Core.destroy(Some(resource.connection), Chan.make()) {
    | _ => ()
    | exception exn =>
      destroyError := Some(exn)
      ()
    }
    status := Empty
    // Reset makeCount for testing isolation
    makeCount := 0
    resolve()
    destroyError.contents->Option.forEach(exn => raise(exn))
  }
}

//
// Lifecycle API
//

// Acquire: Join the global connection or initiate it if Empty.
let rec acquire: (
  ownerId,
  unit => promise<result<Core.t, Core.Error.t>>,
) => promise<result<Core.t, Core.Error.t>> = async (id, make) => {
  let connect = async () => {
    let (connectionEstablished, resolve, _) = Util.Promise_.pending()
    let (cancelled, cancel, _) = Util.Promise_.pending()
    let connecting: Connecting.t = {
      connectionEstablished,
      releasedUsers: Belt.Set.String.empty,
      cancel: () => cancel(),
    }
    status := Connecting(connecting)
    // Util.log("Registry__Connection: " ++ id ++ " is initiating connection", ())

    let failure = Error(Core.Error.Establish(Core.Error.Establish.mergeMany([])))
    let factoryResult = switch make() {
    | promise => promise->Promise.catch(_ => Promise.resolve(failure))
    | exception _ => Promise.resolve(failure)
    }

    // A connection that arrives after its attempt was abandoned has no owner: destroy it
    // outside the state machine, leaving whatever state the registry is in untouched.
    let destroyOrphan = result =>
      switch result {
      | Ok(connection) =>
        Core.destroy(Some(connection), Chan.make())
        ->Promise.thenResolve(_ => ())
        ->Promise.catch(_ => Promise.resolve())
        ->ignore
      | Error(_) => ()
      }

    let isCurrent = () =>
      switch status.contents {
      | Connecting(current) => current === connecting
      | _ => false
      }

    switch await Promise.race([
      factoryResult->Promise.thenResolve(result => Some(result)),
      cancelled->Promise.thenResolve(_ => None),
    ]) {
    | Some(result) if isCurrent() =>
      switch result {
      | Ok(connection) =>
        // Increment only when a connection was actually established
        makeCount := makeCount.contents + 1
        let users = if connecting.releasedUsers->Belt.Set.String.has(id) {
          Belt.Set.String.empty
        } else {
          Belt.Set.String.fromArray([id])
        }
        let resource: Resource.t = {
          connection: connection,
          users,
          currentOwnerId: None,
          queue: Promise.resolve(),
        }
        status := Active(resource)
      | Error(_) => status := Empty
      }
      resolve(result)
      result
    | Some(result) =>
      destroyOrphan(result)
      resolve(failure)
      failure
    | None =>
      factoryResult->Promise.thenResolve(destroyOrphan)->ignore
      resolve(failure)
      failure
    }
  }

  let wait = async (connecting: Connecting.t) => {
    let result = await connecting.connectionEstablished
    switch result {
    | Ok(_connection) =>
      // Once connected, the state should be Active
      switch status.contents {
      | Active(resource) =>
        if !(connecting.releasedUsers->Belt.Set.String.has(id)) {
          resource.users = resource.users->Belt.Set.String.add(id)
        }
        result
      | _ => await acquire(id, make)
      }
    | Error(_) => result
    }
  }

  let join = (resource: Resource.t) => {
    resource.users = resource.users->Belt.Set.String.add(id)
    Promise.resolve(Ok(resource.connection))
  }

  switch status.contents {
  | Empty => await connect()
  | Connecting(connecting) =>
    // Owner is acquiring again, so clear any stale pre-connect release marker.
    connecting.releasedUsers = connecting.releasedUsers->Belt.Set.String.remove(id)
    await wait(connecting)
  | Active(resource) => await join(resource)
  | Closing(connectionDestroyed) =>
    await connectionDestroyed
    await acquire(id, make)
  }
}

// Release: Remove an owner from the connection.
// If the owner was the last one, the connection is moved to Closing then Empty.
let release: ownerId => promise<unit> = async id => {
  switch status.contents {
  | Connecting(connecting) =>
    connecting.releasedUsers = connecting.releasedUsers->Belt.Set.String.add(id)
  | Active(resource) =>
    resource.users = resource.users->Belt.Set.String.remove(id)
    if resource.users->Belt.Set.String.isEmpty {
      await terminate(resource)
    }
  | _ => ()
  }
}

// Shutdown: Forcefully destroy the connection (e.g., on "Restart").
// A connection still being established is abandoned, not waited for.
let shutdown: unit => promise<unit> = async () => {
  switch status.contents {
  | Active(resource) => await terminate(resource)
  | Connecting(connecting) =>
    status := Empty
    connecting.cancel()
    let _ = await connecting.connectionEstablished
  | Closing(connectionDestroyed) => await connectionDestroyed
  | Empty => ()
  }
}

//
// Execution
//

// How many aborts have been sent to Agda. A request still waiting in the queue when one
// is sent is dropped, as Agda drops every command it read before an abort.
let abortCount = ref(0)

// Execute: Wrap a connection task with serialization and reentrancy logic.
// This is the core "gate" that prevents interleaved responses.
let execute: (
  ownerId,
  Core.t => promise<result<'a, Core.Error.t>>,
) => promise<result<'a, Core.Error.t>> = async (id, task) => {
  // read before any await: an abort sent after this request was queued drops it
  let abortsBefore = abortCount.contents
  let runSerialized = async (resource: Resource.t) => {
    let previousTaskDone = resource.queue
    let (currentTaskDone, resolve, _) = Util.Promise_.pending()
    resource.queue = currentTaskDone

    let cleanup = () => {
      resource.currentOwnerId = None
      resolve()
    }

    switch await previousTaskDone {
    | _ if abortCount.contents != abortsBefore =>
      cleanup()
      Error(Core.Error.Aborted)
    | _ =>
      switch status.contents {
      | Active(activeResource) if activeResource === resource =>
        resource.currentOwnerId = Some(id)
        switch await ExecutionContext.withOwner(id, () => task(resource.connection)) {
        | result =>
          cleanup()
          result
        | exception exn =>
          cleanup()
          raise(exn)
        }
      | _ =>
        cleanup()
        Error(Core.Error.Closed)
      }
    | exception exn =>
      cleanup()
      raise(exn)
    }
  }

  switch status.contents {
  | Active(resource) =>
    let canBypassQueue = if ExecutionContext.hasAsyncOwnerContext() {
      resource.currentOwnerId == Some(id) && ExecutionContext.isOwnerActive(id)
    } else {
      // Fallback for environments without async context propagation support.
      resource.currentOwnerId == Some(id)
    }
    // the whole request ends when the connection closes, even while it waits in the queue,
    // or for something other than Agda, such as a save
    await untilClosed(resource.connection, () =>
      canBypassQueue ? task(resource.connection) : runSerialized(resource)
    )
  | _ => Error(Core.Error.Closed)
  }
}

// Abort: sends `Cmd_abort` straight to the connection, outside the queue, so it reaches
// a busy Agda at once. Synchronous: it never waits for the request it interrupts.
let abort: string => Core.abortOutcome = filepath =>
  switch status.contents {
  | Active(resource) =>
    let outcome = Core.abort(resource.connection, filepath)
    if outcome == Sent {
      abortCount := abortCount.contents + 1
    }
    outcome
  | Empty | Connecting(_) | Closing(_) => Idle
  }

// Keep owner context available across callbacks that may run outside the original
// async chain (e.g. event-emitter response handlers).
let withOwnerContext = (id, task) => ExecutionContext.withOwner(id, task)
