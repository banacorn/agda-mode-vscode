// module for communicating with a process

module Event = {
  type exitCode = int
  type signal = string
  type path = string
  type args = array<string>
  type t =
    | OnDestroyed // on `disconnect` (destroyed by the user)
    | OnError(string) // on `error`
    | OnExit(exitCode) // on `exit` or `close`
    | OnSignal(signal) // on `close`, when a signal killed the process

  let toString = x =>
    switch x {
    | OnDestroyed => "Process destroyed"
    | OnError(error) => error
    | OnExit(code) => "Process exited with code " ++ string_of_int(code)
    | OnSignal(signal) => "Process killed by signal " ++ signal
    }
}

// examine if the event indicates that the command is not found
let errorMessageIndicatesNotFound = msg =>
  RegExp.test(%re("/command not found/"), msg) ||
  RegExp.test(%re("/No such file or directory/"), msg) ||
  RegExp.test(%re("/not found/"), msg) ||
  RegExp.test(%re("/The system cannot find the path specified/"), msg) ||
  String.endsWith(msg, "ENOENT")

module type Module = {
  type t
  // lifetime: same as the child process
  let make: (~shell: bool=?, ~cwd: string=?, string, array<string>) => t
  // kills the process at once
  let destroy: t => promise<unit>
  // for a process already asked to exit: waits for it to exit by itself, and kills it
  // if it has not after `gracePeriod` milliseconds
  let destroyGracefully: (t, ~gracePeriod: int=?) => promise<unit>
  // messaging
  let send: (t, string) => bool
  // events
  type output =
    | Stdout(string)
    | Stderr(string)
    | Event(Event.t)
  let onOutput: (t, output => unit) => unit => unit
}
module Module: Module = {
  type spawnOptions = {
    shell: bool,
    cwd?: string,
  }

  @module("node:child_process") @val
  external spawnWithOptions: (string, array<string>, spawnOptions) => NodeJs.ChildProcess.t =
    "spawn"

  // `NodeJs.ChildProcess.onClose` drops the signal, and has the code as never null
  @send
  external onClose: (
    NodeJs.ChildProcess.t,
    @as("close") _,
    (Nullable.t<int>, Nullable.t<string>) => unit,
  ) => NodeJs.ChildProcess.t = "on"

  type output =
    | Stdout(string)
    | Stderr(string)
    | Event(Event.t)

  type created = {
    process: NodeJs.ChildProcess.t,
    promiseOnExit: promise<Event.t>,
  }

  // internal status
  type status =
    | Created(created)
    | Destroying(promise<unit>)
    | Destroyed

  type t = {
    chan: Chan.t<output>,
    mutable status: status,
  }

  let make = (~shell=true, ~cwd=?, path, args) => {
    let chan = Chan.make()
    let stderr = ref("")
    // spawn the child process
    let process = if shell {
      let command = "\"" ++ path ++ "\""
      spawnWithOptions(command, args, {shell: true, ?cwd})
    } else {
      spawnWithOptions(path, args, {shell: false, ?cwd})
    }

    // on `data` from `stdout`
    process
    ->NodeJs.ChildProcess.stdout
    ->Option.forEach(stream =>
      stream
      ->NodeJs.Stream.onData(chunk => {
        chan->Chan.emit(Stdout(NodeJs.Buffer.toString(chunk)))
      })
      ->ignore
    )

    // on `data` from `stderr`
    process
    ->NodeJs.ChildProcess.stderr
    ->Option.forEach(stream =>
      stream
      ->NodeJs.Stream.onData(chunk => {
        chan->Chan.emit(Stderr(NodeJs.Buffer.toString(chunk)))
        // store the latest message from stderr
        stderr := stderr.contents ++ NodeJs.Buffer.toString(chunk)
      })
      ->ignore
    )

    // on program exits AFTER streams are closed
    // the code is null when a signal killed the process
    let promiseOnExit = Promise.make((resolve, _) => {
      process
      ->onClose((code, signal) =>
        switch Nullable.toOption(code) {
        | Some(code) => resolve(Event.OnExit(code))
        | None => resolve(Event.OnSignal(signal->Nullable.toOption->Option.getOr("unknown")))
        }
      )
      ->ignore
    })

    process
    ->NodeJs.ChildProcess.onDisconnect(() => chan->Chan.emit(Event(OnDestroyed)))
    ->NodeJs.ChildProcess.onError(exn =>
      chan->Chan.emit(Event(OnError(Util.JsError.toString(exn))))
    )
    ->ignore

    promiseOnExit
    ->Promise.thenResolve(event => chan->Chan.emit(Event(event)))
    ->ignore

    {chan, status: Created({process, promiseOnExit})}
  }

  // Forcefully kill the process: on Unix only the process itself,
  // its children are not killed; on Windows the whole process tree
  let kill = process =>
    if OS.onUnix {
      NodeJs.ChildProcess.kill(process, "SIGKILL")
    } else {
      // Windows tree kill
      let pid = NodeJs.ChildProcess.pid(process)
      try {
        let _ = %raw(`require('child_process').execSync`)(
          "taskkill /F /T /PID " ++ string_of_int(pid),
        )
      } catch {
      | _ => ()
      }

      // Ensure this process object also observes termination, even if taskkill
      // does not trigger a local close event path (e.g. mocked processes in tests).
      try {
        NodeJs.ChildProcess.kill(process, "SIGKILL")
      } catch {
      | _ => ()
      }
    }

  let destroy = self =>
    switch self.status {
    | Created({process, promiseOnExit}) =>
      // set the status to "Destroying"
      let promise = Promise.make((resolve, _) => {
        // Destroy the channel immediately to prevent further events
        self.chan->Chan.destroy

        kill(process)

        // Resolve only after process exit/close is confirmed, then stabilize at Destroyed.
        promiseOnExit
        ->Promise.thenResolve(_ => {
          self.status = Destroyed
          resolve()
        })
        ->ignore
      })
      self.status = Destroying(promise)
      promise
    | Destroying(promise) => promise
    | Destroyed => Promise.resolve()
    }

  let destroyGracefully = (self, ~gracePeriod=1000) =>
    switch self.status {
    | Created({process, promiseOnExit}) =>
      // a process that has closed its stdin makes the writes fail with EPIPE, which
      // would be an uncaught exception without a listener
      process
      ->NodeJs.ChildProcess.stdin
      ->Option.forEach(stream => stream->NodeJs.Stream.onError(_ => ())->ignore)

      let timer = Js.Global.setTimeout(() => kill(process), gracePeriod)
      let promise = promiseOnExit->Promise.thenResolve(_ => {
        Js.Global.clearTimeout(timer)
        self.chan->Chan.destroy
        self.status = Destroyed
      })
      self.status = Destroying(promise)
      promise
    | Destroying(promise) => promise
    | Destroyed => Promise.resolve()
    }

  let send = (self, request): bool => {
    switch self.status {
    | Created({process}) =>
      let payload = NodeJs.Buffer.fromString(request ++ NodeJs.Os.eol)
      process
      ->NodeJs.ChildProcess.stdin
      ->Option.forEach(stream =>
        stream
        ->NodeJs.Stream.Writable.write(payload)
        ->ignore
      )
      true
    | _ => false
    }
  }

  let onOutput = (self, callback) =>
    self.chan->Chan.on(output =>
      switch output {
      | Event(OnExit(_) | OnSignal(_)) =>
        switch self.status {
        | Destroying(_) => () // triggered by `destroy`
        | _ => callback(output)
        }
      | _ => callback(output)
      }
    )
}

include Module
