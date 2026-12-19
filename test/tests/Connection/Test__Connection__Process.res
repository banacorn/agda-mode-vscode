open Mocha

module Process = Connection__Transport__Process

type agdaEndpointOutcome =
  | Settled(result<unit, Connection__Error.CommWithAgda.t>)
  | TimedOut

module StatusIntrospection = {
  type t
  @get external status: Process.t => t = "status"
  @get external tag: t => option<string> = "TAG"
}

module Fs = {
  type rmOptions = {recursive: bool, force: bool}
  @val @scope("process") external execPath: string = "execPath"
  @module("node:fs") external mkdtempSync: string => string = "mkdtempSync"
  @module("node:fs") external realpathSync: string => string = "realpathSync"
  @module("node:fs") external writeFileSync: (string, string) => unit = "writeFileSync"
  @module("node:fs") external rmSync: (string, rmOptions) => unit = "rmSync"
}

type cwdProbe = {
  exitCode: option<int>,
  stdout: string,
  stderr: string,
  error: option<string>,
}

// Spawn `path args` through `Process.make ~cwd` and report what the child
// printed. The child is always unsubscribed from and destroyed.
let probeChild = async (~shell, ~cwd, path, args): cwdProbe => {
  let process = Process.make(~shell, ~cwd, path, args)
  let stdout = ref("")
  let stderr = ref("")
  let (exited, resolve, _) = Util.Promise_.pending()
  let unsubscribe = process->Process.onOutput(output =>
    switch output {
    | Stdout(chunk) => stdout := stdout.contents ++ chunk
    | Stderr(chunk) => stderr := stderr.contents ++ chunk
    | Event(OnExit(code)) => resolve({exitCode: Some(code), stdout: "", stderr: "", error: None})
    | Event(event) =>
      resolve({exitCode: None, stdout: "", stderr: "", error: Some(Process.Event.toString(event))})
    }
  )
  let timeout =
    Util.Promise_.setTimeout(8000)->Promise.thenResolve(_ => {
      exitCode: None,
      stdout: "",
      stderr: "",
      error: Some("timed out"),
    })
  let outcome = await Promise.race([exited, timeout])
  unsubscribe()
  let _ = await Process.destroy(process)
  {...outcome, stdout: stdout.contents, stderr: stderr.contents}
}

// Run `f` with a fresh temporary directory, removed even if `f` throws.
let withTempDir = async f => {
  let dir = Fs.mkdtempSync(NodeJs.Path.join([NodeJs.Os.tmpdir(), "agda-mode-cwd-"]))
  let cleanup = () => Fs.rmSync(dir, {recursive: true, force: true})
  switch await f(dir) {
  | result =>
    cleanup()
    result
  | exception exn =>
    cleanup()
    raise(exn)
  }
}

describe("Process Interface", () => {
  Async.it(
    "Agda endpoint should settle a request when the process writes to stderr",
    async () => {
      let restoreSpawn: unit => unit = %raw(`(() => {
        const cp = require("node:child_process");
        const originalSpawn = cp.spawn;

        cp.spawn = function () {
          const handlers = {};
          let stderrData;

          return {
            stdout: {
              on: function () {
                return this;
              },
            },
            stderr: {
              on: function (event, cb) {
                if (event === "data") stderrData = cb;
                return this;
              },
            },
            stdin: {
              on: function () {
                return this;
              },
              write: function (buffer) {
                stderrData(Buffer.from("backend failed\n"));
                if (buffer.toString().includes("Cmd_exit")) handlers["close"](0);
                return true;
              },
            },
            pid: 454545,
            on: function (event, cb) {
              handlers[event] = cb;
              return this;
            },
            kill: function () {
              if (handlers["close"]) handlers["close"](1);
              return true;
            },
          };
        };

        return () => {
          cp.spawn = originalSpawn;
        };
      })()`)

      let error = ref(None)
      let outcome = ref(TimedOut)
      let _ = switch await (async () => {
        let endpoint = await Connection__Endpoint__Agda.make(
          ~cwd=NodeJs.Process.cwd(NodeJs.Process.process),
          "fake-agda",
          "2.8.0",
        )
        let completion = endpoint
          ->Connection__Endpoint__Agda.sendRequest("request", _response => Promise.resolve())
          ->Promise.thenResolve(result => Settled(result))
        let timeout = Util.Promise_.setTimeout(250)->Promise.thenResolve(_ => TimedOut)
        outcome := (await Promise.race([completion, timeout]))
        await endpoint->Connection__Endpoint__Agda.destroy
      })() {
      | _ => ()
      | exception exn =>
        error := Some(exn)
        ()
      }

      restoreSpawn()
      error.contents->Option.forEach(exn => raise(exn))

      switch outcome.contents {
      | Settled(Error(_)) => Assert.ok(true)
      | Settled(Ok()) => Assert.fail("Expected stderr to produce an endpoint error")
      | TimedOut => Assert.fail("Agda endpoint request remained pending after stderr")
      }
    },
  )

  describe("`~cwd`", () => {
    // The child reports its own working directory, so this runs the real
    // `spawn` on every platform. Both branches of `Process.make` are covered.
    Async.it("direct spawn starts the child in the requested directory", async () => {
      let actual = await withTempDir(async dir => {
        let probe = await probeChild(
          ~shell=false,
          ~cwd=dir,
          Fs.execPath,
          ["-e", "process.stdout.write(process.cwd())"],
        )
        ({...probe, stdout: Fs.realpathSync(probe.stdout)}, Fs.realpathSync(dir))
      })
      let (probe, expectedCwd) = actual
      Assert.deepStrictEqual(
        probe,
        {exitCode: Some(0), stdout: expectedCwd, stderr: "", error: None},
      )
    })

    Async.it("shell spawn starts the child in the requested directory", async () => {
      let actual = await withTempDir(async dir => {
        // the script lives outside `dir`, so `dir` can only be the cwd
        let scriptDir = Fs.mkdtempSync(NodeJs.Path.join([NodeJs.Os.tmpdir(), "agda-mode-cwd-script-"]))
        let script = NodeJs.Path.join([scriptDir, "cwd.js"])
        Fs.writeFileSync(script, "process.stdout.write(process.cwd())")
        let probe = switch await probeChild(
          ~shell=true,
          ~cwd=dir,
          Fs.execPath,
          ["\"" ++ script ++ "\""],
        ) {
        | probe =>
          Fs.rmSync(scriptDir, {recursive: true, force: true})
          probe
        | exception exn =>
          Fs.rmSync(scriptDir, {recursive: true, force: true})
          raise(exn)
        }
        ({...probe, stdout: Fs.realpathSync(probe.stdout)}, Fs.realpathSync(dir))
      })
      let (probe, expectedCwd) = actual
      Assert.deepStrictEqual(
        probe,
        {exitCode: Some(0), stdout: expectedCwd, stderr: "", error: None},
      )
    })
  })

  describe("closing a real Agda", () => {
    module Agda = Connection__Endpoint__Agda

    // the event that the process of an endpoint not yet closed will exit with
    let exitEvent: Agda.t => promise<Process.Event.t> = %raw(`endpoint => endpoint.process.status._0.promiseOnExit`)

    let agdaPath = ref("")
    Async.before(async () => {
      agdaPath := (await Test__Util.AgdaMode.commandExists("agda"))
    })

    Async.it("closing an idle or a busy Agda lets it exit by itself", async () => {
      let idle = await withTempDir(async dir => {
        let endpoint = await Agda.make(~cwd=dir, agdaPath.contents, "")
        let exited = exitEvent(endpoint)
        await Agda.destroy(endpoint)
        await exited
      })

      let (state, busy) = await withTempDir(async dir => {
        let file = NodeJs.Path.join([dir, "Loop.agda"])
        // Agda checks `diverge` forever, by unfolding `loop zero` without end
        Fs.writeFileSync(
          file,
          `module Loop where
open import Agda.Builtin.Equality
data N : Set where
  zero : N
  suc : N -> N
{-# TERMINATING #-}
loop : N -> N
loop n = loop n
diverge : loop zero ≡ zero
diverge = refl
`,
        )
        let path = Parser.filepath(file)
        let endpoint = await Agda.make(~cwd=dir, agdaPath.contents, "")
        let exited = exitEvent(endpoint)
        let (running, resolveRunning, _) = Util.Promise_.pending()
        let settled =
          endpoint
          ->Agda.sendRequest(
            `IOTCM "${path}" None Direct (Cmd_load "${path}" [])`,
            async response =>
              switch response {
              | RunningInfo(_) => resolveRunning("running")
              | _ => ()
              },
          )
          ->Promise.thenResolve(_ => "finished")
        let state = await Promise.race([running, settled])
        await Agda.destroy(endpoint)
        (state, await exited)
      })

      Assert.deepStrictEqual(state, "running")
      Assert.deepStrictEqual((idle, busy), (Process.Event.OnExit(0), Process.Event.OnExit(0)))
    })
  })

  // Agda is spawned without a shell (#387), so when a signal kills it there is
  // no shell to turn the signal into an exit code, and the process has none.
  // Windows has no signals to report.
  if OS.onUnix {
    Async.it("reports the signal that killed a child spawned without a shell", async () => {
      let probe = await probeChild(
        ~shell=false,
        ~cwd=NodeJs.Os.tmpdir(),
        Fs.execPath,
        ["-e", "process.kill(process.pid, 'SIGKILL')"],
      )
      Assert.deepStrictEqual(
        probe,
        {exitCode: None, stdout: "", stderr: "", error: Some("Process killed by signal SIGKILL")},
      )
    })

    Async.it("destroyGracefully kills a process that does not exit", async () => {
      // the child closes its stdin, so writing to it fails with EPIPE
      let process = Process.make(
        ~shell=false,
        Fs.execPath,
        ["-e", "require('node:fs').closeSync(0); console.log('ready'); setInterval(() => {}, 1000)"],
      )
      let exitEvent: Process.t => promise<Process.Event.t> = %raw(`process => process.status._0.promiseOnExit`)
      let exited = exitEvent(process)
      let (ready, resolveReady, _) = Util.Promise_.pending()
      let _ = process->Process.onOutput(output =>
        switch output {
        | Stdout(_) => resolveReady()
        | _ => ()
        }
      )
      await ready
      let _ = process->Process.send("exit")
      await process->Process.destroyGracefully(~gracePeriod=50)
      Assert.deepStrictEqual(await exited, Process.Event.OnSignal("SIGKILL"))
    })
  }

  Async.it(
    "Agda endpoint should settle a request when stdout contains a bare `Warning:` (issue #228)",
    async () => {
      let restoreSpawn: unit => unit = %raw(`(() => {
        const cp = require("node:child_process");
        const originalSpawn = cp.spawn;

        cp.spawn = function () {
          const handlers = {};
          let stdoutData;

          return {
            stdout: {
              on: function (event, cb) {
                if (event === "data") stdoutData = cb;
                return this;
              },
            },
            stderr: {
              on: function () {
                return this;
              },
            },
            stdin: {
              on: function () {
                return this;
              },
              write: function (buffer) {
                stdoutData(Buffer.from("Warning: \n"));
                if (buffer.toString().includes("Cmd_exit")) handlers["close"](0);
                return true;
              },
            },
            pid: 464646,
            on: function (event, cb) {
              handlers[event] = cb;
              return this;
            },
            kill: function () {
              if (handlers["close"]) handlers["close"](1);
              return true;
            },
          };
        };

        return () => {
          cp.spawn = originalSpawn;
        };
      })()`)

      let error = ref(None)
      let outcome = ref(TimedOut)
      let _ = switch await (async () => {
        let endpoint = await Connection__Endpoint__Agda.make(
          ~cwd=NodeJs.Process.cwd(NodeJs.Process.process),
          "fake-agda",
          "2.6.3",
        )
        let completion = endpoint
          ->Connection__Endpoint__Agda.sendRequest("request", _response => Promise.resolve())
          ->Promise.thenResolve(result => Settled(result))
        let timeout = Util.Promise_.setTimeout(250)->Promise.thenResolve(_ => TimedOut)
        outcome := (await Promise.race([completion, timeout]))
        await endpoint->Connection__Endpoint__Agda.destroy
      })() {
      | _ => ()
      | exception exn =>
        error := Some(exn)
        ()
      }

      restoreSpawn()
      error.contents->Option.forEach(exn => raise(exn))

      Assert.deepStrictEqual(
        outcome.contents,
        Settled(Error(ResponseParseError(Response(0, A("Warning:"))))),
      )
    },
  )

  describe("Use `echo` as the testing subject", () => {
    // TODO: fix this test case on Windows
    Async.it_skip(
      "should trigger `close`",
      async () => {
        let process = Process.make("echo", ["hello"])
        let (promise, resolve, reject) = Util.Promise_.pending()
        let destructor = process->Process.onOutput(
          output => {
            switch output {
            | Stdout("hello\n") => ()
            | Stdout("hello\r\n") => ()
            | Stdout(output) => reject(Js.Exn.raiseError("wrong output: " ++ output))
            | Stderr(err) => resolve(Js.Exn.raiseError("Stderr: " ++ err))
            | Event(OnExit(0)) => resolve()
            | Event(event) => resolve(Js.Exn.raiseError("Event: " ++ Process.Event.toString(event)))
            }
          },
        )

        await promise
        destructor() // destroy the process after the test
      },
    )
  })
  describe("Use a non-existing command as the testing subject", () => {
    Async.it(
      "should trigger receive something from stderr",
      async () => {
        let process = Process.make("echooo", ["hello"])
        let (promise, resolve, reject) = Util.Promise_.pending()

        let destructor = process->Process.onOutput(
          output => {
            switch output {
            | Stdout(output) => reject(Js.Exn.raiseError("wrong output: " ++ output))
            | Stderr(_) => resolve()
            | Event(event) => reject(Js.Exn.raiseError("Event: " ++ Process.Event.toString(event)))
            }
          },
        )
        await promise
        destructor() // destroy the process after the test
      },
    )
  })

  Async.it(
    "destroy should wait for process close before resolving",
    async () => {
      // Patch child_process.spawn with a fake process that emits `close` after a delay.
      let restoreSpawn: unit => unit = %raw(`(() => {
        const cp = require("node:child_process");
        const originalSpawn = cp.spawn;
        globalThis.__agdaModeProcessCloseFired = false;

        cp.spawn = function () {
          const handlers = {};
          const mkStream = () => ({
            on: function (_event, _cb) {
              return this;
            },
          });

          return {
            stdout: mkStream(),
            stderr: mkStream(),
            stdin: {
              write: function () {
                return true;
              },
            },
            pid: 424242,
            on: function (event, cb) {
              handlers[event] = cb;
              return this;
            },
            kill: function (_signal) {
              setTimeout(() => {
                globalThis.__agdaModeProcessCloseFired = true;
                if (handlers["close"]) {
                  handlers["close"](137);
                }
              }, 50);
              return true;
            },
          };
        };

        return () => {
          cp.spawn = originalSpawn;
          delete globalThis.__agdaModeProcessCloseFired;
        };
      })()`)

      let closeFiredWhenDestroyResolved = ref(false)
      let error = ref(None)

      let _ = switch await (async () => {
        let process = Process.make(~shell=false, "fake-process", [])
        let _ = await process->Process.destroy
        closeFiredWhenDestroyResolved := %raw(`globalThis.__agdaModeProcessCloseFired === true`)
      })() {
      | _ => ()
      | exception exn =>
        error := Some(exn)
        ()
      }

      restoreSpawn()
      error.contents->Option.forEach(exn => raise(exn))

      Assert.deepStrictEqual(closeFiredWhenDestroyResolved.contents, true)
    },
  )

  Async.it(
    "destroy should not remain in destroying state after destroy resolves",
    async () => {
      // Reuse the same deterministic fake process setup to control close timing.
      let restoreSpawn: unit => unit = %raw(`(() => {
        const cp = require("node:child_process");
        const originalSpawn = cp.spawn;

        cp.spawn = function () {
          const handlers = {};
          const mkStream = () => ({
            on: function (_event, _cb) {
              return this;
            },
          });

          return {
            stdout: mkStream(),
            stderr: mkStream(),
            stdin: {
              write: function () {
                return true;
              },
            },
            pid: 434343,
            on: function (event, cb) {
              handlers[event] = cb;
              return this;
            },
            kill: function (_signal) {
              setTimeout(() => {
                if (handlers["close"]) {
                  handlers["close"](137);
                }
              }, 10);
              return true;
            },
          };
        };

        return () => {
          cp.spawn = originalSpawn;
        };
      })()`)

      let finalTag = ref(None)
      let error = ref(None)

      let _ = switch await (async () => {
        let process = Process.make(~shell=false, "fake-process", [])
        let _ = await process->Process.destroy
        finalTag := process->StatusIntrospection.status->StatusIntrospection.tag
      })() {
      | _ => ()
      | exception exn =>
        error := Some(exn)
        ()
      }

      restoreSpawn()
      error.contents->Option.forEach(exn => raise(exn))

      switch finalTag.contents {
      | Some("Destroying") =>
        Assert.fail("Expected a stable post-destroy state, but status remained Destroying")
      | _ => Assert.ok(true)
      }
    },
  )

  //   describe("Use `node` as the testing subject", () => {
  //     Async.it(
  //       "should behave normally",
  //       async () => {
  //         switch await Source.Search.run("node") {
  //         | Error(err) => reject(Js.Exn.raiseError(Search.Path.Error.toString))
  //         | Ok(path) => {
  //             let process = Process.make("path", [])
  //             let (promise, resolve, reject) = Promise.pending()

  //             let destructor = process->Process.onOutput(
  //               output =>
  //                 switch output {
  //                 | Stdout("2") => resolve(Ok())
  //                 | Stdout(_) => reject(Js.Exn.raiseError("wrong answer"))
  //                 | Stderr(err) => reject(Js.Exn.raiseError("Stderr: " ++ err))
  //                 | Event(event) =>
  //                   reject(Js.Exn.raiseError("Event: " ++ snd(Process.Event.toString(event))))
  //                 },
  //             )

  //             // let sent = process->Process.send("1 + 1")
  //             // Assert.ok(sent)

  //             // process->Process.destroy->Promise.flatMap(_ => {
  //             //   method()
  //             //   promise
  //             // })

  //             promise->Promise.tap(_ => method())
  //           }

  //         //   let search: t => Promise.t<result<Method.t, Error.t>>
  //         //   ->Promise.mapError(Search.Path.Error.toString)
  //         //   ->Promise.flatMapOk(path => {
  //         //     let process = Process.make("path", [])
  //         //     let (promise, resolve) = Promise.pending()

  //         //     let method = process->Process.onOutput(output =>
  //         //       switch output {
  //         //       | Stdout("2") => resolve(Ok())
  //         //       | Stdout(_) => resolve(Error("wrong answer"))
  //         //       | Stderr(err) => resolve(Error("Stderr: " ++ err))
  //         //       | Event(event) => resolve(Error("Event: " ++ snd(Process.Event.toString(event))))
  //         //       }
  //         //     )

  //         // let sent = process->Process.send("1 + 1")
  //         // Assert.ok(sent)

  //         // process->Process.destroy->Promise.flatMap(_ => {
  //         //   method()
  //         //   promise
  //         // })

  //         //     promise->Promise.tap(_ => method())
  //         //   })
  //         }
  //       },
  //     )
  //   })
})
