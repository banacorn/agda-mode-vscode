open Mocha
open Test__Util

@module("node:fs/promises") external mkdtemp: string => Js.Promise.t<string> = "mkdtemp"

let withTempStorage = async (prefix, f) => {
  let tempDir = await mkdtemp(NodeJs.Path.join([NodeJs.Os.tmpdir(), prefix]))
  let globalStorageUri = VSCode.Uri.file(tempDir)
  let cleanup = async () => {
    let _ = await FS.deleteRecursive(globalStorageUri)
  }
  try {
    await f(tempDir, globalStorageUri)
    await cleanup()
  } catch {
  | exn =>
    await cleanup()
    raise(exn)
  }
}

let normalizeLocalPathForAssert = (path: string): string =>
  if OS.onUnix {
    path
  } else {
    let rec replaceBackslashes = (index, acc) =>
      if index >= String.length(path) {
        acc
      } else {
        let ch = String.charAt(path, index)
        replaceBackslashes(
          index + 1,
          acc ++ if ch == "\\" {
            "/"
          } else {
            ch
          },
        )
      }
    let normalized = replaceBackslashes(0, "")->String.toLowerCase
    if (
      String.length(normalized) >= 4 &&
      String.charAt(normalized, 0) == "/" &&
      String.charAt(normalized, 2) == ":" &&
      String.charAt(normalized, 3) == "/"
    ) {
      String.sliceToEnd(normalized, ~start=1)
    } else {
      normalized
    }
  }

let assertLocalPathEqual = (actual: string, expected: string) =>
  Assert.deepStrictEqual(normalizeLocalPathForAssert(actual), normalizeLocalPathForAssert(expected))

let probeKeyForLocalPath = (path: string): string =>
  switch Connection__URI.parse(path) {
  | FileURI(_, uri) => VSCode.Uri.fsPath(uri)
  }

let findProbeByLocalPath = (errors: Connection.Error.Establish.t, path: string): option<(
  Connection__Error.Probe.t,
  Connection.Error.Establish.pathSource,
)> => {
  let expectedKey = probeKeyForLocalPath(path)->normalizeLocalPathForAssert
  errors.probes
  ->Dict.toArray
  ->Array.findMap(((storedKey, probeEntry)) =>
    normalizeLocalPathForAssert(storedKey) == expectedKey ? Some(probeEntry) : None
  )
}

let resourceFromRawPath = raw =>
  switch Connection__URI.parse(raw) {
  | FileURI(_, uri) => uri
  }

let observeProbeFlow = () => {
  let events: array<Log.Connection.ProbeFlow.t> = []
  let onProbeFlow = event => events->Array.push(event)
  (events, onProbeFlow)
}

let probeFlowSnapshot = event =>
  switch event {
  | Log.Connection.ProbeFlow.CandidateResolveStarted(candidate) =>
    "CandidateResolveStarted:" ++ Connection__Candidate.toString(candidate)
  | Log.Connection.ProbeFlow.CandidateResolved(original, resource) =>
    "CandidateResolved:" ++
    Connection__Candidate.toString(original) ++
    "->" ++
    VSCode.Uri.toString(resource)
  | Log.Connection.ProbeFlow.CandidateResolveFailed(original, commandError) =>
    "CandidateResolveFailed:" ++
    Connection__Candidate.toString(original) ++
    "->" ++
    Connection__Command.Error.toString(commandError)
  | Log.Connection.ProbeFlow.ProbeStarted(resource) =>
    "ProbeStarted:" ++ VSCode.Uri.toString(resource)
  | Log.Connection.ProbeFlow.ProbeClassifiedAsAgda(path, version) =>
    "ProbeClassifiedAsAgda:" ++ path ++ ":" ++ version
  | Log.Connection.ProbeFlow.ProbeClassifiedAsALS(path, alsVersion, agdaVersion) =>
    "ProbeClassifiedAsALS:" ++ path ++ ":" ++ alsVersion ++ ":" ++ agdaVersion
  | Log.Connection.ProbeFlow.ProbeClassifiedAsALSWASM(pathOrUri) =>
    "ProbeClassifiedAsALSWASM:" ++ pathOrUri
  | Log.Connection.ProbeFlow.ProbeFailed(pathKey, probeError) =>
    "ProbeFailed:" ++ pathKey ++ ":" ++ Connection__Error.Probe.toString(probeError)
  }

let establishFlowSnapshot = event =>
  switch event {
  | Log.Connection.EstablishFlow.ConfigCandidatesPlanned(count) =>
    "ConfigCandidatesPlanned:" ++ string_of_int(count)
  | Log.Connection.EstablishFlow.CandidateAttempted(pathOrCommand, source) =>
    "CandidateAttempted:" ++
    pathOrCommand ++
    ":" ++
    Connection.Error.Establish.pathSourceToString(source)
  | Log.Connection.EstablishFlow.ConfigCandidatesFailed => "ConfigCandidatesFailed"
  | Log.Connection.EstablishFlow.DownloadFallbackStarted(channel, platform) =>
    "DownloadFallbackStarted:" ++
    Connection__Download__Channel.toString(channel) ++
    ":" ++
    Connection__Download__DownloadArtifact.Platform.toAssetTag(platform)
  | Log.Connection.EstablishFlow.DownloadFallbackFailed(_error) => "DownloadFallbackFailed"
  | Log.Connection.EstablishFlow.ConnectionCreated(path, kind) =>
    "ConnectionCreated:" ++
    path ++
    ":" ++
    switch kind {
    | Log.Connection.EstablishFlow.Agda => "Agda"
    | Log.Connection.EstablishFlow.ALS => "ALS"
    | Log.Connection.EstablishFlow.ALSWASM => "ALSWASM"
    }
  | Log.Connection.EstablishFlow.ConnectionEstablishFailed => "ConnectionEstablishFailed"
  | Log.Connection.EstablishFlow.ConnectionFinalizeFailed(path, kind) =>
    "ConnectionFinalizeFailed:" ++
    path ++
    ":" ++
    switch kind {
    | Log.Connection.EstablishFlow.Agda => "Agda"
    | Log.Connection.EstablishFlow.ALS => "ALS"
    | Log.Connection.EstablishFlow.ALSWASM => "ALSWASM"
    }
  }

let collectConnectionFlowSnapshots = (
  listener: (~filter: Log.t => bool=?) => array<Log.t>,
  pickEvent: Log.Connection.t => option<'event>,
  toSnapshot: 'event => string,
): array<string> =>
  listener()
  ->Array.filterMap(log =>
    switch log {
    | Log.Connection(connectionEvent) => pickEvent(connectionEvent)
    | _ => None
    }
  )
  ->Array.map(toSnapshot)

let collectEstablishFlow = (listener: (~filter: Log.t => bool=?) => array<Log.t>) =>
  collectConnectionFlowSnapshots(
    listener,
    connectionEvent =>
      switch connectionEvent {
      | Log.Connection.EstablishFlow(event) => Some(event)
      | _ => None
      },
    establishFlowSnapshot,
  )

let activationFlowSnapshot = event =>
  switch event {
  | Log.Connection.ActivationFlow.ActivationStarted => "ActivationStarted"
  | Log.Connection.ActivationFlow.ExistingConnectionReused => "ExistingConnectionReused"
  | Log.Connection.ActivationFlow.FreshEstablishStarted => "FreshEstablishStarted"
  | Log.Connection.ActivationFlow.ActivationSucceeded => "ActivationSucceeded"
  | Log.Connection.ActivationFlow.ActivationFailed => "ActivationFailed"
  }

let collectActivationFlow = (listener: (~filter: Log.t => bool=?) => array<Log.t>) =>
  collectConnectionFlowSnapshots(
    listener,
    connectionEvent =>
      switch connectionEvent {
      | Log.Connection.ActivationFlow(event) => Some(event)
      | _ => None
      },
    activationFlowSnapshot,
  )

let getAgdaTarget = async () => {
  let platformDeps = Desktop.make()
  switch await Connection.fromPathsOrCommands(
    platformDeps,
    [("agda", Connection.Error.Establish.FromConfig)],
  ) {
  | Ok(connection) => connection
  | Error(_) => failwith("expected to find `agda`")
  }
}

describe("establishFlowSnapshot", () => {
  it("should format ConnectionFinalizeFailed correctly", () => {
    Assert.deepStrictEqual(
      establishFlowSnapshot(
        Log.Connection.EstablishFlow.ConnectionFinalizeFailed(
          "/some/path",
          Log.Connection.EstablishFlow.Agda,
        ),
      ),
      "ConnectionFinalizeFailed:/some/path:Agda",
    )
  })
})

// TODO: rewrite everything here
describe("Connection", () => {
  This.timeout(OS.onUnix ? 10000 : 30000)

  describe("Target", () => {
    let agdaMockPath = ref("")
    let agdaMockEndpoint = ref(None)

    Async.before(
      async () => {
        // setup the Agda mock
        agdaMockPath := (await Candidate.Agda.mock(~version="2.7.0.1", ~name="agda-mock"))
        agdaMockEndpoint := Some(agdaMockPath.contents)
      },
    )

    Async.after(
      async () => {
        // cleanup the Agda mock
        switch agdaMockEndpoint.contents {
        | Some(target) =>
          await Candidate.Agda.destroy(target)
          agdaMockEndpoint := None
        | None => ()
        }
      },
    )
  })

  describe("Command searching", () => {
    Async.it(
      "should return an error when the command is not found",
      async () => {
        switch await Connection__Command.search("non-existent-command") {
        | Ok(_output) => failwith("expected to not find `non-existent-command`")
        | Error(_) => ()
        }
      },
    )
  })

  describe("checkForPrebuiltDataDirectory", () => {
    Async.it(
      "should return asset path when data directory exists",
      async () => {
        // Create a temporary directory structure
        let tempDir = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "agda-test-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let execPath = NodeJs.Path.join([tempDir, "bin", "agda-language-server"])
        let dataDir = NodeJs.Path.join([tempDir, "bin", "data"])

        // Create the directory structure
        await NodeJs.Fs.mkdir(NodeJs.Path.join([tempDir, "bin"]), {recursive: true, mode: 0o777})
        await NodeJs.Fs.mkdir(dataDir, {recursive: true, mode: 0o777})

        // Test the function
        let result = await Connection.checkForPrebuiltDataDirectory(execPath)

        // Should return Some with asset path
        let expectedAssetPath = NodeJs.Path.join([execPath, "..", "data"])
        Assert.deepStrictEqual(result, Some(expectedAssetPath))

        // Cleanup
        NodeJs.Fs.rmdirSync(dataDir)
        NodeJs.Fs.rmdirSync(NodeJs.Path.join([tempDir, "bin"]))
        NodeJs.Fs.rmdirSync(tempDir)
      },
    )

    Async.it(
      "should return None when data directory does not exist",
      async () => {
        // Create a temporary directory structure without data directory
        let tempDir = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "agda-test-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let execPath = NodeJs.Path.join([tempDir, "bin", "agda-language-server"])

        // Create only the bin directory, no data directory
        await NodeJs.Fs.mkdir(NodeJs.Path.join([tempDir, "bin"]), {recursive: true, mode: 0o777})

        // Test the function
        let result = await Connection.checkForPrebuiltDataDirectory(execPath)

        // Should return None
        Assert.deepStrictEqual(result, None)

        // Cleanup
        NodeJs.Fs.rmdirSync(NodeJs.Path.join([tempDir, "bin"]))
        NodeJs.Fs.rmdirSync(tempDir)
      },
    )
  })

  describe("`probeFilepath`", () => {
    let agdaMockPath = ref("")
    let alsMockPath = ref("")

    Async.before(
      async () => {
        // Setup Agda mock
        agdaMockPath := (await Candidate.Agda.mock(~version="2.6.4.1", ~name="agda-probe-mock"))
        // Setup ALS mock
        alsMockPath :=
          (
            await Candidate.ALS.mock(
              ~alsVersion="1.2.3",
              ~agdaVersion="2.6.4",
              ~name="als-probe-mock",
            )
          )
      },
    )

    Async.after(
      async () => {
        // Cleanup mocks
        if agdaMockPath.contents != "" {
          await Candidate.Agda.destroy(agdaMockPath.contents)
        }
        if alsMockPath.contents != "" {
          await Candidate.ALS.destroy(alsMockPath.contents)
        }
      },
    )

    Async.it(
      "should correctly identify Agda executable",
      async () => {
        let (events, onProbeFlow) = observeProbeFlow()
        let result = await Connection.probeFilepath(agdaMockPath.contents, ~onProbeFlow)

        switch result {
        | Ok(path, IsAgda(version)) =>
          Assert.deepStrictEqual(path, agdaMockPath.contents)
          Assert.deepStrictEqual(version, "2.6.4.1")
          Assert.deepStrictEqual(
            events->Array.map(probeFlowSnapshot),
            [
              "ProbeStarted:" ++ resourceFromRawPath(agdaMockPath.contents)->VSCode.Uri.toString,
              "ProbeClassifiedAsAgda:" ++ probeKeyForLocalPath(agdaMockPath.contents) ++ ":2.6.4.1",
            ],
          )
        | Ok(_, _) => Assert.fail("Expected Agda result, got ALS")
        | Error(_) => Assert.fail("Expected successful probe of Agda mock")
        }
      },
    )

    Async.it(
      "should correctly identify ALS executable",
      async () => {
        let (events, onProbeFlow) = observeProbeFlow()
        let result = await Connection.probeFilepath(alsMockPath.contents, ~onProbeFlow)

        switch result {
        | Ok(path, IsALS(alsVersion, agdaVersion, lspOptions)) =>
          Assert.deepStrictEqual(path, alsMockPath.contents)
          Assert.deepStrictEqual(alsVersion, "1.2.3")
          Assert.deepStrictEqual(agdaVersion, "2.6.4")
          // lspOptions should be None for this mock (no prebuilt data directory)
          Assert.deepStrictEqual(lspOptions, None)
          Assert.deepStrictEqual(
            events->Array.map(probeFlowSnapshot),
            [
              "ProbeStarted:" ++ resourceFromRawPath(alsMockPath.contents)->VSCode.Uri.toString,
              "ProbeClassifiedAsALS:" ++
              probeKeyForLocalPath(alsMockPath.contents) ++ ":1.2.3:2.6.4",
            ],
          )
        | Ok(_, _) => Assert.fail("Expected ALS result, got Agda")
        | Error(_) => Assert.fail("Expected successful probe of ALS mock")
        }
      },
    )

    Async.it(
      "should return NotAgdaOrALS error for unrecognized executable",
      async () => {
        // Create a mock executable that outputs something unrecognized
        let mockOutput = "Some other program version 1.0"
        let mockPath = if OS.onUnix {
          let fileName = "unrecognized-mock"
          let content = "#!/bin/sh\necho '" ++ mockOutput ++ "'\nexit 0"
          let tempFile = NodeJs.Path.join([NodeJs.Os.tmpdir(), fileName])
          NodeJs.Fs.writeFileSync(tempFile, NodeJs.Buffer.fromString(content))
          await NodeJs.Fs.chmod(tempFile, ~mode=0o755)
          tempFile
        } else {
          let fileName = "unrecognized-mock.bat"
          let content = "@echo " ++ mockOutput
          let tempFile = NodeJs.Path.join([NodeJs.Os.tmpdir(), fileName])
          NodeJs.Fs.writeFileSync(tempFile, NodeJs.Buffer.fromString(content))
          tempFile
        }

        let (events, onProbeFlow) = observeProbeFlow()
        let result = await Connection.probeFilepath(mockPath, ~onProbeFlow)

        switch result {
        | Error(probeError) =>
          switch probeError {
          | Connection__Error.Probe.NotAgdaOrALS(output) =>
            // Trim output to handle potential newline characters
            Assert.deepStrictEqual(String.trim(output), mockOutput)
          | _ => Assert.fail("Expected NotAgdaOrALS error, got different error")
          }

          Assert.deepStrictEqual(
            events->Array.map(probeFlowSnapshot),
            [
              "ProbeStarted:" ++ resourceFromRawPath(mockPath)->VSCode.Uri.toString,
              "ProbeFailed:" ++
              probeKeyForLocalPath(mockPath) ++
              ":" ++
              Connection__Error.Probe.toString(probeError),
            ],
          )
        | Ok(_) => Assert.fail("Expected NotAgdaOrALS error")
        }

        // Cleanup
        try {
          NodeJs.Fs.unlinkSync(mockPath)
        } catch {
        | _ => ()
        }
      },
    )

    Async.it(
      "should return CannotDetermineAgdaOrALS error for non-executable file",
      async () => {
        let nonExecutablePath = NodeJs.Path.join([NodeJs.Os.tmpdir(), "non-executable.txt"])
        NodeJs.Fs.writeFileSync(nonExecutablePath, NodeJs.Buffer.fromString("not executable"))

        let result = await Connection.probeFilepath(nonExecutablePath)

        switch result {
        | Error(Connection__Error.Probe.CannotDetermineAgdaOrALS(_)) => ()
        | Ok(_) => Assert.fail("Expected CannotDetermineAgdaOrALS error")
        | Error(_) => Assert.fail("Expected CannotDetermineAgdaOrALS error, got different error")
        }

        // Cleanup
        try {
          NodeJs.Fs.unlinkSync(nonExecutablePath)
        } catch {
        | _ => ()
        }
      },
    )

    Async.it(
      "should return CannotDetermineAgdaOrALS error for non-existent file",
      async () => {
        let nonExistentPath = "/path/that/does/not/exist/executable"
        let result = await Connection.probeFilepath(nonExistentPath)

        switch result {
        | Error(Connection__Error.Probe.CannotDetermineAgdaOrALS(_)) => ()
        | Ok(_) => Assert.fail("Expected CannotDetermineAgdaOrALS error")
        | Error(_) => Assert.fail("Expected CannotDetermineAgdaOrALS error, got different error")
        }
      },
    )

    Async.it(
      "should detect prebuilt data directory for ALS with LSP options",
      async () => {
        // Create a temporary directory structure with data directory
        let tempDir = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "als-data-test-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let binDir = NodeJs.Path.join([tempDir, "bin"])
        let dataDir = NodeJs.Path.join([binDir, "data"])
        let alsPath = NodeJs.Path.join([binDir, "als-with-data"])

        // Create directory structure
        await NodeJs.Fs.mkdir(binDir, {recursive: true, mode: 0o777})
        await NodeJs.Fs.mkdir(dataDir, {recursive: true, mode: 0o777})

        // Create ALS mock with data directory
        let alsOutput = "Agda v2.6.4 Language Server v1.2.3"
        let (fileName, content) = if OS.onUnix {
          (alsPath, "#!/bin/sh\necho '" ++ alsOutput ++ "'\nexit 0")
        } else {
          (alsPath ++ ".bat", "@echo " ++ alsOutput)
        }

        NodeJs.Fs.writeFileSync(fileName, NodeJs.Buffer.fromString(content))
        if OS.onUnix {
          await NodeJs.Fs.chmod(fileName, ~mode=0o755)
        }

        let result = await Connection.probeFilepath(fileName)

        // Normalize fileName through the same URI parsing process for consistent comparison
        let normalizedFileName = switch Connection__URI.parse(fileName) {
        | FileURI(_, vsCodeUri) => VSCode.Uri.fsPath(vsCodeUri)
        }

        switch result {
        | Ok(path, IsALS(alsVersion, agdaVersion, Some(lspOptions))) =>
          Assert.deepStrictEqual(path, normalizedFileName)
          Assert.deepStrictEqual(alsVersion, "1.2.3")
          Assert.deepStrictEqual(agdaVersion, "2.6.4")
          // Should have Agda_datadir environment variable set
          switch lspOptions.env->Option.flatMap(Js.Dict.get(_, "Agda_datadir")) {
          | Some(dataDirPath) => Assert.ok(String.includes(dataDirPath, "data"))
          | None => Assert.fail("Expected Agda_datadir in LSP options")
          }
        | Ok(_, IsALS(_, _, None)) => Assert.fail("Expected LSP options with data directory")
        | Ok(_, IsAgda(_)) => Assert.fail("Expected ALS result, got Agda")
        | Ok(_, IsALSWASM(_)) => Assert.fail("Expected ALS result, got ALSWASM")
        | Error(_) => Assert.fail("Expected successful probe of ALS with data directory")
        }

        // Cleanup
        try {
          NodeJs.Fs.unlinkSync(fileName)
          NodeJs.Fs.rmdirSync(dataDir)
          NodeJs.Fs.rmdirSync(binDir)
          NodeJs.Fs.rmdirSync(tempDir)
        } catch {
        | _ => ()
        }
      },
    )
  })

  describe("`make`", () => {
    let agdaMockPath = ref("")
    let alsMockPath = ref("")

    Async.before(
      async () => {
        // Setup Agda mock
        agdaMockPath := (await Candidate.Agda.mock(~version="2.7.0.1", ~name="agda-make-mock"))
        // Setup ALS mock
        alsMockPath :=
          (
            await Candidate.ALS.mock(
              ~alsVersion="1.3.1",
              ~agdaVersion="2.6.3",
              ~name="als-make-mock",
            )
          )
      },
    )

    Async.after(
      async () => {
        // Cleanup mocks
        if agdaMockPath.contents != "" {
          await Candidate.Agda.destroy(agdaMockPath.contents)
        }
        if alsMockPath.contents != "" {
          await Candidate.ALS.destroy(alsMockPath.contents)
        }
      },
    )

    Async.it(
      "should successfully create Agda connection from valid Agda path",
      async () => {
        let result = await Connection.make(
          agdaMockPath.contents,
          Connection.Error.Establish.FromConfig,
        )

        switch result {
        | Ok(connection) =>
          switch connection {
          | Agda(_, path, version) =>
            Assert.deepStrictEqual(path, agdaMockPath.contents)
            Assert.deepStrictEqual(version, "2.7.0.1")
          | ALS(_, _, _) => Assert.fail("Expected Agda connection, got ALS")
          | ALSWASM(_, _, _, _) => Assert.fail("Expected Agda connection, got ALSWASM")
          }
        | Error(_) => Assert.fail("Expected successful connection creation")
        }
      },
    )

    // Skip ALS connection test due to LSP client complexity in test environment
    // The ALS connection requires a working Language Server Protocol client
    // which is complex to setup in test environment
    Async.it(
      "should handle ALS executable probing (without full connection)",
      async () => {
        This.retries(2)

        // Test just the probing part which we know works
        let result = await Connection.probeFilepath(alsMockPath.contents)

        // FIXME: this test is flaky; sometimes it fails to probe
        switch result {
        | Ok(path, IsALS(alsVersion, agdaVersion, lspOptions)) =>
          Assert.deepStrictEqual(path, alsMockPath.contents)
          Assert.deepStrictEqual(alsVersion, "1.3.1")
          Assert.deepStrictEqual(agdaVersion, "2.6.3")
          Assert.deepStrictEqual(lspOptions, None)
        | Ok(_, IsAgda(_)) => Assert.fail("Expected ALS result, got Agda")
        | Ok(_, IsALSWASM(_)) => Assert.fail("Expected ALS result, got ALSWASM")
        | Error(_) => Assert.fail("Expected successful probe")
        }
      },
    )

    Async.it(
      "should return Establish error for non-existent path",
      async () => {
        let nonExistentPath = "/path/that/does/not/exist/agda"
        let result = await Connection.make(nonExistentPath, Connection.Error.Establish.FromConfig)

        switch result {
        | Ok(_) => Assert.fail("Expected error for non-existent path")
        | Error(errors: Connection.Error.Establish.t) =>
          // Should have probe error for the non-existent path
          switch findProbeByLocalPath(errors, nonExistentPath) {
          | Some((error, _source)) =>
            // Verify it's a CannotDetermineAgdaOrALS error wrapped in candidate error
            switch error {
            | Connection__Error.Probe.CannotDetermineAgdaOrALS(_) => ()
            | _ => Assert.fail("Expected CannotDetermineAgdaOrALS error")
            }
          | None => Assert.fail("Expected probe error for non-existent path")
          }
        }
      },
    )

    Async.it(
      "should return Establish error for unrecognized executable",
      async () => {
        // Create mock executable that outputs unrecognized content
        let mockOutput = "Unknown Program v1.0.0"
        let mockPath = if OS.onUnix {
          let fileName = "unrecognized-make-mock"
          let content = "#!/bin/sh\necho '" ++ mockOutput ++ "'\nexit 0"
          let tempFile = NodeJs.Path.join([NodeJs.Os.tmpdir(), fileName])
          NodeJs.Fs.writeFileSync(tempFile, NodeJs.Buffer.fromString(content))
          await NodeJs.Fs.chmod(tempFile, ~mode=0o755)
          tempFile
        } else {
          let fileName = "unrecognized-make-mock.bat"
          let content = "@echo " ++ mockOutput
          let tempFile = NodeJs.Path.join([NodeJs.Os.tmpdir(), fileName])
          NodeJs.Fs.writeFileSync(tempFile, NodeJs.Buffer.fromString(content))
          tempFile
        }

        let result = await Connection.make(mockPath, Connection.Error.Establish.FromConfig)

        switch result {
        | Ok(_) => Assert.fail("Expected error for unrecognized executable")
        | Error(errors) =>
          // Should have probe error for the unrecognized executable
          switch errors.probes->Dict.get(probeKeyForLocalPath(mockPath)) {
          | Some((error, _source)) =>
            switch error {
            | Connection__Error.Probe.NotAgdaOrALS(output) =>
              Assert.deepStrictEqual(String.trim(output), mockOutput)
            | _ => Assert.fail("Expected NotAgdaOrALS error")
            }
          | None => Assert.fail("Expected probe error for unrecognized executable")
          }
        }

        // Cleanup
        try {
          NodeJs.Fs.unlinkSync(mockPath)
        } catch {
        | _ => ()
        }
      },
    )

    // Skip full ALS connection test - test just the prebuilt data directory detection
    Async.it(
      "should detect prebuilt data directory correctly in probing phase",
      async () => {
        // This test covers the prebuilt data directory detection without full ALS connection
        // Create ALS executable with adjacent data directory
        let tempDir = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "als-probe-data-test-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let binDir = NodeJs.Path.join([tempDir, "bin"])
        let dataDir = NodeJs.Path.join([binDir, "data"])
        let alsPath = NodeJs.Path.join([binDir, "als-with-data-probe-test"])

        // Create directory structure
        await NodeJs.Fs.mkdir(binDir, {recursive: true, mode: 0o777})
        await NodeJs.Fs.mkdir(dataDir, {recursive: true, mode: 0o777})

        // Create ALS mock with data directory
        let alsOutput = "Agda v2.6.3 Language Server v1.3.1"
        let (fileName, content) = if OS.onUnix {
          (alsPath, "#!/bin/sh\necho '" ++ alsOutput ++ "'\nexit 0")
        } else {
          (alsPath ++ ".bat", "@echo " ++ alsOutput)
        }

        NodeJs.Fs.writeFileSync(fileName, NodeJs.Buffer.fromString(content))
        if OS.onUnix {
          await NodeJs.Fs.chmod(fileName, ~mode=0o755)
        }

        // Test just the probing which includes data directory detection
        let result = await Connection.probeFilepath(fileName)

        // Normalize fileName through the same URI parsing process for consistent comparison
        let normalizedFileName = switch Connection__URI.parse(fileName) {
        | FileURI(_, vsCodeUri) => VSCode.Uri.fsPath(vsCodeUri)
        }

        switch result {
        | Ok(path, IsALS(alsVersion, agdaVersion, Some(lspOptions))) =>
          Assert.deepStrictEqual(path, normalizedFileName)
          Assert.deepStrictEqual(alsVersion, "1.3.1")
          Assert.deepStrictEqual(agdaVersion, "2.6.3")
          // Should have Agda_datadir environment variable detected
          switch lspOptions.env->Option.flatMap(Js.Dict.get(_, "Agda_datadir")) {
          | Some(dataDirPath) => Assert.ok(String.includes(dataDirPath, "data"))
          | None => Assert.fail("Expected Agda_datadir in LSP options")
          }
        | Ok(_, IsALS(_, _, None)) => Assert.fail("Expected LSP options with data directory")
        | Ok(_, IsAgda(_)) => Assert.fail("Expected ALS result, got Agda")
        | Ok(_, IsALSWASM(_)) => Assert.fail("Expected ALS result, got ALSWASM")
        | Error(_) => Assert.fail("Expected successful probe with data directory")
        }

        // Cleanup
        try {
          NodeJs.Fs.unlinkSync(fileName)
          NodeJs.Fs.rmdirSync(dataDir)
          NodeJs.Fs.rmdirSync(binDir)
          NodeJs.Fs.rmdirSync(tempDir)
        } catch {
        | _ => ()
        }
      },
    )

    Async.it(
      "should handle error construction correctly for probe errors",
      async () => {
        let invalidPath = "/definitely/does/not/exist/agda"
        let result = await Connection.make(invalidPath, Connection.Error.Establish.FromConfig)

        switch result {
        | Ok(_) => Assert.fail("Expected construction error")
        | Error(errors) =>
          // Verify error structure
          Assert.deepStrictEqual(Array.length(errors.probes->Dict.toArray), 1)
          Assert.deepStrictEqual(Array.length(errors.commands->Dict.toArray), 0)
          Assert.deepStrictEqual(errors.download, Connection__Error.Establish.NotAttempted)

          // Verify the specific probe error
          switch findProbeByLocalPath(errors, invalidPath) {
          | Some((Connection__Error.Probe.CannotDetermineAgdaOrALS(_), _source)) => ()
          | Some(_) => Assert.fail("Expected CannotDetermineAgdaOrALS error")
          | None => Assert.fail("Expected probe error to be present")
          }
        }
      },
    )
  })

  describe("`make` with an unsupported Agda version", () => {
    let oldAgdaMockPath = ref("")
    let oldALSMockPath = ref("")
    let minimumAgdaMockPath = ref("")

    Async.before(
      async () => {
        oldAgdaMockPath :=
          (await Candidate.Agda.mock(~version="2.6.4.3", ~name="agda-unsupported-mock"))
        oldALSMockPath :=
          (
            await Candidate.ALS.mock(
              ~alsVersion="6",
              ~agdaVersion="2.6.4.3",
              ~name="als-unsupported-mock",
            )
          )
        minimumAgdaMockPath :=
          (await Candidate.Agda.mock(~version="2.7.0", ~name="agda-minimum-mock"))
      },
    )

    Async.after(
      async () => {
        await Candidate.Agda.destroy(oldAgdaMockPath.contents)
        await Candidate.ALS.destroy(oldALSMockPath.contents)
        await Candidate.Agda.destroy(minimumAgdaMockPath.contents)
      },
    )

    let expectRefused = async path =>
      switch await Connection.make(path, Connection.Error.Establish.FromConfig) {
      | Ok(connection) =>
        let _ = await Connection.destroy(Some(connection), Chan.make())
        Assert.fail("Expected the connection to be refused")
      | Error(errors) =>
        Assert.deepStrictEqual(
          findProbeByLocalPath(errors, path)->Option.map(((error, source)) => (
            Connection__Error.Probe.toString(error),
            source,
          )),
          Some((
            "Agda v2.6.4.3 is not supported; agda-mode needs Agda v2.7.0 or later",
            Connection.Error.Establish.FromConfig,
          )),
        )
      }

    Async.it(
      "should refuse an Agda older than 2.7.0",
      async () => await expectRefused(oldAgdaMockPath.contents),
    )

    Async.it(
      "should refuse an ALS whose Agda is older than 2.7.0",
      async () => await expectRefused(oldALSMockPath.contents),
    )

    Async.it(
      "should accept Agda 2.7.0",
      async () =>
        switch await Connection.make(
          minimumAgdaMockPath.contents,
          Connection.Error.Establish.FromConfig,
        ) {
        | Ok(Agda(_, path, version) as connection) =>
          let _ = await Connection.destroy(Some(connection), Chan.make())
          Assert.deepStrictEqual((path, version), (minimumAgdaMockPath.contents, "2.7.0"))
        | Ok(connection) =>
          let _ = await Connection.destroy(Some(connection), Chan.make())
          Assert.fail("Expected an Agda connection")
        | Error(_) => Assert.fail("Expected Agda 2.7.0 to be accepted")
        },
    )
  })

  describe("`fromPathsOrCommands`", () => {
    describe(
      "paths",
      () => {
        let agdaMockEndpoint = ref(None)

        Async.before(
          async () => {
            try {
              // setup the Agda mock
              let path = await Test__Util.Candidate.Agda.mock(
                ~version="2.7.0.1",
                ~name="agda-mock-paths-or-commands",
              )
              agdaMockEndpoint := Some(path)
            } catch {
            | error => failwith("Failed to create Agda mock: " ++ Js.String.make(error))
            }
          },
        )

        Async.after(
          async () => {
            // cleanup the Agda mock
            switch agdaMockEndpoint.contents {
            | Some(path) =>
              try {
                NodeJs.Fs.unlinkSync(path)
              } catch {
              | _ => () // ignore cleanup errors
              }
            | None => ()
            }
          },
        )

        Async.it(
          "should connect successfully with valid path",
          async () => {
            let mockPath = switch agdaMockEndpoint.contents {
            | Some(path) => path
            | None => failwith("Mock candidate not available")
            }

            let platformDeps = Mock.Platform.makeBasic()
            let paths = [(mockPath, Connection.Error.Establish.FromConfig)]
            let result = await Connection.fromPathsOrCommands(platformDeps, paths)

            switch result {
            | Ok(connection) =>
              switch connection {
              | Agda(_, path, version) =>
                Assert.deepStrictEqual(path, mockPath)
                Assert.deepStrictEqual(version, "2.7.0.1")
              | _ => Assert.fail("Expected Agda connection")
              }
            | Error(_) => Assert.fail("Expected successful connection")
            }
          },
        )

        Async.it(
          "should try multiple paths and use first valid one",
          async () => {
            let mockPath = switch agdaMockEndpoint.contents {
            | Some(path) => path
            | None => failwith("Mock candidate not available")
            }

            let platformDeps = Mock.Platform.makeBasic()
            let paths = [
              ("invalid/path/1", Connection.Error.Establish.FromConfig),
              ("invalid/path/2", Connection.Error.Establish.FromConfig),
              (mockPath, Connection.Error.Establish.FromConfig),
              ("invalid/path/3", Connection.Error.Establish.FromConfig),
            ]
            let result = await Connection.fromPathsOrCommands(platformDeps, paths)

            switch result {
            | Ok(connection) =>
              switch connection {
              | Agda(_, path, version) =>
                Assert.deepStrictEqual(path, mockPath)
                Assert.deepStrictEqual(version, "2.7.0.1")
              | _ => Assert.fail("Expected Agda connection")
              }
            | Error(_) => Assert.fail("Expected successful connection to first valid path")
            }
          },
        )

        Async.it(
          "should return Construction error when all paths are invalid",
          async () => {
            let platformDeps = Mock.Platform.makeBasic()
            let paths = [
              ("invalid/path/1", Connection.Error.Establish.FromConfig),
              ("invalid/path/2", Connection.Error.Establish.FromConfig),
              ("invalid/path/3", Connection.Error.Establish.FromConfig),
            ]
            let result = await Connection.fromPathsOrCommands(platformDeps, paths)

            switch result {
            | Ok(_) => Assert.fail("Expected error with invalid paths")
            | Error(errors) =>
              // Should have three probe errors
              let probeErrors = errors.probes->Dict.toArray
              Assert.deepStrictEqual(Array.length(probeErrors), 3)

              // Should have no command errors
              let commandErrors = errors.commands->Dict.toArray
              Assert.deepStrictEqual(Array.length(commandErrors), 0)

              // Should have no download error
              Assert.deepStrictEqual(errors.download, Connection__Error.Establish.NotAttempted)
            }
          },
        )

        Async.it(
          "should preserve FromConfig as probe source for resource candidates",
          async () => {
            let platformDeps = Mock.Platform.makeBasic()
            let path = "/definitely/not/a/real/agda"
            let result = await Connection.fromPathsOrCommands(
              platformDeps,
              [(path, Connection.Error.Establish.FromConfig)],
            )

            switch result {
            | Ok(_) => Assert.fail("Expected error with invalid resource candidate")
            | Error(errors) =>
              let probeKey = probeKeyForLocalPath(path)
              switch errors.probes->Dict.get(probeKey) {
              | Some((_, source)) =>
                Assert.deepStrictEqual(source, Connection.Error.Establish.FromConfig)
              | None => Assert.fail("Expected probe error entry for invalid resource candidate")
              }
            }
          },
        )

        Async.it(
          "should return empty error when no paths provided",
          async () => {
            let platformDeps = Mock.Platform.makeBasic()
            let paths = []
            let result = await Connection.fromPathsOrCommands(platformDeps, paths)

            switch result {
            | Ok(_) => Assert.fail("Expected error with empty paths")
            | Error(errors) =>
              // Should have no errors since no paths were tried
              let probeErrors = errors.probes->Dict.toArray
              Assert.deepStrictEqual(Array.length(probeErrors), 0)

              let commandErrors = errors.commands->Dict.toArray
              Assert.deepStrictEqual(Array.length(commandErrors), 0)

              Assert.deepStrictEqual(errors.download, Connection__Error.Establish.NotAttempted)
            }
          },
        )
      },
    )

    describe(
      "commands",
      () => {
        Async.it(
          "should connect successfully with valid command",
          async () => {
            let platformDeps = Desktop.make()
            let commands = [
              ("agda", Connection.Error.Establish.FromConfig),
              ("als", Connection.Error.Establish.FromConfig),
            ]
            let result = await Connection.fromPathsOrCommands(platformDeps, commands)

            switch result {
            | Ok(connection) =>
              // TODO: Should connect to agda - version varies by environment
              switch connection {
              | Agda(_, _, _) => ()
              | ALS(_, _, _) => ()
              | ALSWASM(_, _, _, _) => ()
              }
            | Error(_) => Assert.fail("Expected successful connection via command")
            }
          },
        )

        Async.it(
          "should try multiple commands and use first valid one",
          async () => {
            let platformDeps = Desktop.make()
            let commands = [
              ("non-existent-cmd", Connection.Error.Establish.FromConfig),
              ("agda", Connection.Error.Establish.FromConfig),
              ("als", Connection.Error.Establish.FromConfig),
            ]
            let result = await Connection.fromPathsOrCommands(platformDeps, commands)

            switch result {
            | Ok(connection) =>
              // TODO: Should connect to agda - version varies by environment
              switch connection {
              | Agda(_, _path, _version) => ()
              | ALS(_, _path, _) => ()
              | ALSWASM(_, _, _, _) => ()
              }
            | Error(_) => Assert.fail("Expected successful connection to valid command")
            }
          },
        )

        Async.it(
          "should return Construction error when all commands are invalid",
          async () => {
            let platformDeps = Desktop.make()
            let commands = [
              ("non-existent-cmd-1", Connection.Error.Establish.FromConfig),
              ("non-existent-cmd-2", Connection.Error.Establish.FromConfig),
              ("non-existent-cmd-3", Connection.Error.Establish.FromConfig),
            ]
            let result = await Connection.fromPathsOrCommands(platformDeps, commands)

            switch result {
            | Ok(_) => Assert.fail("Expected error with invalid commands")
            | Error(errors) =>
              // Should have no probe errors
              let probeErrors = errors.probes->Dict.toArray
              Assert.deepStrictEqual(Array.length(probeErrors), 0)

              // Should have three command errors
              let commandErrors = errors.commands->Dict.toArray
              Assert.deepStrictEqual(Array.length(commandErrors), 3)

              // Verify all command names are present
              let commandNames =
                commandErrors->Array.map(((name, _)) => name)->Array.toSorted(String.compare)
              Assert.deepStrictEqual(
                commandNames,
                ["non-existent-cmd-1", "non-existent-cmd-2", "non-existent-cmd-3"],
              )

              // Should have no download error
              Assert.deepStrictEqual(errors.download, Connection__Error.Establish.NotAttempted)
            }
          },
        )

        Async.it(
          "should rewrite command candidate source to FromCommandLookup when resolved command fails to connect",
          async () => {
            module MockPlatform = {
              let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
              let ensureWasmLoader = async () => true
              let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.No
              let alreadyDownloaded = _globalStorageUri => Promise.resolve(None)
              let resolveDownloadChannel = (_target, _) => async (_, _, _) => Error(
                Connection__Download__Error.NoDevRelease,
              )
              let download = (
                _globalStorageUri,
                _downloadDescriptor,
                ~trace as _=Connection__Download__Trace.noop,
              ) =>
                Promise.resolve(Error(Mock.Platform.downloadFailure))
              let findCommand = (command, ~timeout as _timeout=1000) =>
                switch command {
                | "agda" => Promise.resolve(Ok("/definitely/not/a/real/agda"))
                | _ => Promise.resolve(Error(Connection__Command.Error.NotFound))
                }
            }
            let platformDeps: Platform.t = module(MockPlatform)
            let result = await Connection.fromPathsOrCommands(
              platformDeps,
              [("agda", Connection.Error.Establish.FromConfig)],
            )

            switch result {
            | Ok(_) => Assert.fail("Expected error when resolved agda path cannot be probed")
            | Error(errors) =>
              // The resolved path goes through Connection__URI.parse → VSCode.Uri.fsPath, which
              // normalizes drive-letter case on Windows. Use the same normalization for the lookup.
              let resolvedProbeKey = switch Connection__URI.parse("/definitely/not/a/real/agda") {
              | Connection__URI.FileURI(_, uri) => VSCode.Uri.fsPath(uri)
              }
              switch errors.probes->Dict.get(resolvedProbeKey) {
              | Some((_, source)) =>
                Assert.deepStrictEqual(source, Connection.Error.Establish.FromCommandLookup("agda"))
              | None => Assert.fail("Expected probe error for resolved agda path")
              }
            }
          },
        )

        Async.it(
          "should return empty error when no commands provided",
          async () => {
            let platformDeps = Desktop.make()
            let commands = []
            let result = await Connection.fromPathsOrCommands(platformDeps, commands)

            switch result {
            | Ok(_) => Assert.fail("Expected error with empty commands")
            | Error(errors) =>
              // Should have no errors since no commands were tried
              let probeErrors = errors.probes->Dict.toArray
              Assert.deepStrictEqual(Array.length(probeErrors), 0)

              let commandErrors = errors.commands->Dict.toArray
              Assert.deepStrictEqual(Array.length(commandErrors), 0)

              Assert.deepStrictEqual(errors.download, Connection__Error.Establish.NotAttempted)
            }
          },
        )
      },
    )
  })

  describe("make with logging", () => {
    Async.it(
      "State__Connection.sendRequest should log ActivationFlow for reused existing connection",
      async () => {
        let ctx = await AgdaMode.makeAndLoad("GoalTypeAndContext.agda")
        let listener = Log.collect(ctx.channels.log)

        await ctx->AgdaMode.execute(Load)
        let activationEvents = collectActivationFlow(listener)

        Assert.deepStrictEqual(
          activationEvents,
          ["ActivationStarted", "ExistingConnectionReused", "ActivationSucceeded"],
        )
        await ctx->AgdaMode.quit
      },
    )

    Async.it(
      "State__Connection.sendRequest should log ActivationFlow for fresh establish failure",
      async () => {
        let configLogChannel = Chan.make()
        let previousPaths = Config.Connection.getAgdaPaths()
        let restorePaths = async () => {
          await Config.Connection.setAgdaPaths(configLogChannel, previousPaths)
        }
        await Config.Connection.setAgdaPaths(
          configLogChannel,
          ["/__activation_flow_test_nonexistent__/agda"],
        )

        module FailingPlatform = {
          let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
          let ensureWasmLoader = async () => true
          let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.No
          let alreadyDownloaded = _ => Promise.resolve(None)
          let resolveDownloadChannel = (_channel, _allowFallback) => async (
            _memento,
            _globalStorageUri,
            _platform,
          ) => Error(Connection__Download__Error.NoDevRelease)
          let download = (
            _globalStorageUri,
            _source,
            ~trace as _=Connection__Download__Trace.noop,
          ) => Promise.resolve(Error(Mock.Platform.downloadFailure))
          let findCommand = (_command, ~timeout as _timeout=1000) =>
            Promise.resolve(Error(Connection__Command.Error.NotFound))
        }

        let channels: State.channels = {
          inputMethod: Chan.make(),
          responseHandled: Chan.make(),
          commandHandled: Chan.make(),
          log: Chan.make(),
        }
        let listener = Log.collect(channels.log)
        let editor = await File.open_(Path.asset("GoalTypeAndContext.agda"))
        await withStorage(
          async globalStorageUri => {
            let state = State.make(
              "activation-failure-" ++ string_of_int(int_of_float(Js.Date.now())),
              module(FailingPlatform),
              channels,
              globalStorageUri,
              Path.extensionUri,
              Memento.make(None),
              editor,
              None,
            )

            try {
              await State__Connection.sendRequest(
                state,
                _response => Promise.resolve(),
                Request.Load,
              )
              let activationEvents = collectActivationFlow(listener)
              Assert.deepStrictEqual(
                activationEvents,
                ["ActivationStarted", "FreshEstablishStarted", "ActivationFailed"],
              )
              let _ = await State.destroy(state, false)
              await restorePaths()
            } catch {
            | exn =>
              let _ = await State.destroy(state, false)
              await restorePaths()
              raise(exn)
            }
          },
        )
      },
    )

    Async.it(
      "should log ConnectedToAgda when Agda connection succeeds",
      async () => {
        /**
         * TEST PURPOSE: Verify that Connection.makeWithFallback emits ConnectedToAgda events
         *
         * SCENARIO:
         * 1. Setup a mock Agda executable
         * 2. Create Connection.makeWithFallback with log channel
         * 3. Verify ConnectedToAgda event is logged with correct path and version
        */
        let logChannel = Chan.make()
        let listener = Log.collect(logChannel)

        // Setup mock Agda using Test__Util
        let agdaMockPath = await Test__Util.Candidate.Agda.mock(
          ~version="2.7.0.1",
          ~name="agda-mock-for-make",
        )

        // Create minimal memento and platformDeps
        let memento = Memento.make(None)
        let platformDeps = Desktop.make()
        await withStorage(
          async globalStorageUri => {
            // INVOKE: Connection.makeWithFallback with the mock Agda path
            switch await Connection.makeWithFallback(
              platformDeps,
              memento,
              globalStorageUri,
              [agdaMockPath], // paths
              logChannel,
            ) {
            | Ok(connection) =>
              let loggedEvents = listener(~filter=Log.isConnection)
              // VERIFY: ConnectedToAgda event was logged with exact details
              Assert.deepStrictEqual(
                loggedEvents,
                [Log.Connection(Log.Connection.ConnectedToAgda(agdaMockPath, "2.7.0.1"))],
              )

              // VERIFY: Connection type matches logged event
              switch connection {
              | Agda(_, path, version) =>
                Assert.deepStrictEqual(path, agdaMockPath)
                Assert.deepStrictEqual(version, "2.7.0.1")
              | _ => Assert.fail("Expected Agda connection")
              }

            | Error(_) => Assert.fail("Expected connection to succeed")
            }

            // Cleanup
            try {
              NodeJs.Fs.unlinkSync(agdaMockPath)
            } catch {
            | _ => () // Ignore cleanup errors
            }
          },
        )
      },
    )

    Async.it(
      "should log connection events when using real agda command",
      async () => {
        /**
         * TEST PURPOSE: Verify Connection.makeWithFallback logging works with real connections
         *
         * SCENARIO:
         * 1. Try to connect using the real 'agda' command
         * 2. If successful, verify appropriate connection event is logged
         * 3. If failed, verify no connection events are logged
         *
         * This test is more realistic as it uses actual command discovery
         */
        let logChannel = Chan.make()
        let listener = Log.collect(logChannel)

        // Create minimal memento and platformDeps
        let memento = Memento.make(None)
        let platformDeps = Desktop.make()
        await withStorage(
          async globalStorageUri => {
            // INVOKE: Connection.makeWithFallback with real agda command
            // "agda" is a bare command name, resolved via $PATH per connection.paths semantics.
            let result = await Connection.makeWithFallback(
              platformDeps,
              memento,
              globalStorageUri,
              ["agda"],
              logChannel,
            )

            let loggedEvents = listener(~filter=Log.isConnection)

            switch result {
            | Ok(connection) =>
              // VERIFY: Connection event matches the actual connection
              switch connection {
              | Agda(_, path, version) =>
                Assert.deepStrictEqual(
                  loggedEvents,
                  [Log.Connection(Log.Connection.ConnectedToAgda(path, version))],
                )
              | ALS(_, path, {alsVersion: Some(v), agdaVersion}) =>
                Assert.deepStrictEqual(
                  loggedEvents,
                  [Log.Connection(Log.Connection.ConnectedToALS(path, Some(v, agdaVersion)))],
                )
              | ALS(_, path, {alsVersion: None}) =>
                Assert.deepStrictEqual(
                  loggedEvents,
                  [Log.Connection(Log.Connection.ConnectedToALS(path, None))],
                )
              | ALSWASM(_, _, path, {alsVersion: Some(v), agdaVersion}) =>
                Assert.deepStrictEqual(
                  loggedEvents,
                  [Log.Connection(Log.Connection.ConnectedToALS(path, Some(v, agdaVersion)))],
                )
              | ALSWASM(_, _, path, {alsVersion: None}) =>
                Assert.deepStrictEqual(
                  loggedEvents,
                  [Log.Connection(Log.Connection.ConnectedToALS(path, None))],
                )
              }

            | Error(_) =>
              // If connection fails, verify no connection events were logged
              Assert.deepStrictEqual(loggedEvents, [])
            }
          },
        )
      },
    )

    Async.it(
      "should not log connection events when connection fails",
      async () => {
        /**
         * TEST PURPOSE: Verify that failed connections don't emit connection events
         *
         * SCENARIO:
         * 1. Try to connect with invalid paths and commands
         * 2. Verify no ConnectedTo* events are logged
         * 3. Verify Connection.makeWithFallback returns Error
         */
        let logChannel = Chan.make()
        let listener = Log.collect(logChannel)

        // Create minimal memento and platformDeps with deterministic fallback failure
        let memento = Memento.make(None)
        let platformDeps: Platform.t = {
          module MockPlatform = {
            let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
            let ensureWasmLoader = async () => true
            let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.Yes
            let alreadyDownloaded = _ => Promise.resolve(None)
            let resolveDownloadChannel = (_channel, _allowFallback) => async (
              _memento,
              _globalStorageUri,
              _platform,
            ) => Error(Connection__Download__Error.NoDevRelease)
            let download = (
              _globalStorageUri,
              _source,
              ~trace as _=Connection__Download__Trace.noop,
            ) => Promise.resolve(Error(Mock.Platform.downloadFailure))
            let findCommand = (_command, ~timeout as _timeout=1000) =>
              Promise.resolve(Error(Connection__Command.Error.NotFound))
          }
          module(MockPlatform)
        }
        await withStorage(
          async globalStorageUri => {
            // INVOKE: Connection.makeWithFallback with invalid paths and commands
            switch await Connection.makeWithFallback(
              platformDeps,
              memento,
              globalStorageUri,
              ["/nonexistent/path"], // invalid paths
              logChannel,
            ) {
            | Ok(_) => Assert.fail("Expected connection to fail")
            | Error(_) =>
              let establishFlowEvents = collectEstablishFlow(listener)

              Assert.deepStrictEqual(
                establishFlowEvents,
                [
                  "ConfigCandidatesPlanned:1",
                  "CandidateAttempted:/nonexistent/path:from config",
                  "ConfigCandidatesFailed",
                  "DownloadFallbackStarted:dev:macos-arm64",
                  "DownloadFallbackFailed",
                  "ConnectionEstablishFailed",
                ],
              )

              let probeFlowEvents = collectConnectionFlowSnapshots(
                listener,
                connectionEvent =>
                  switch connectionEvent {
                  | Log.Connection.ProbeFlow(event) => Some(event)
                  | _ => None
                  },
                event =>
                  switch event {
                  | Log.Connection.ProbeFlow.ProbeFailed(pathKey, _) => "ProbeFailed:" ++ pathKey
                  | other => probeFlowSnapshot(other)
                  },
              )
              let Connection__URI.FileURI(_, nonexistentUri) = Connection__URI.parse(
                "/nonexistent/path",
              )
              let nonexistentUriString = VSCode.Uri.toString(nonexistentUri)
              let nonexistentFsPath = VSCode.Uri.fsPath(nonexistentUri)
              Assert.deepStrictEqual(
                probeFlowEvents,
                [
                  "CandidateResolveStarted:" ++ nonexistentUriString,
                  "CandidateResolved:" ++ nonexistentUriString ++ "->" ++ nonexistentUriString,
                  "ProbeStarted:" ++ nonexistentUriString,
                  "ProbeFailed:" ++ nonexistentFsPath,
                ],
              )

              let loggedEvents = listener(~filter=Log.isConnection)
              // VERIFY: No ConnectedTo* lifecycle events were logged
              Assert.deepStrictEqual(loggedEvents, [])
            }
          },
        )
      },
    )

    Async.it_skip(
      "should log connection events even when falling back to downloads",
      async () => {
        /**
         * TEST PURPOSE: Verify logging works in download fallback scenarios
         *
         * SCENARIO:
         * 1. Try paths/commands that fail
         * 2. Fallback to download succeeds (mocked)
         * 3. Verify connection event is logged for downloaded connection
         *
         * NOTE: This test may be complex to implement due to download mocking.
         * For now, we'll just verify the interface works correctly.
         */
        let loggedEvents = []
        let logChannel = Chan.make()

        // Subscribe to log channel
        let _ = logChannel->Chan.on(
          logEvent => {
            loggedEvents->Array.push(logEvent)
          },
        )

        // Create mock platform that simulates download failure (no actual download test)
        let memento = Memento.make(None)
        let platformDeps = Desktop.make()
        await withStorage(
          async globalStorageUri => {
            // INVOKE: Connection.makeWithFallback with invalid paths - this should attempt download but fail
            switch await Connection.makeWithFallback(
              platformDeps,
              memento,
              globalStorageUri,
              ["/invalid/path"],
              logChannel,
            ) {
            | Ok(_) =>
              // If it succeeds, verify the exact connection event was logged
              switch loggedEvents {
              | [Log.Connection(Log.Connection.ConnectedToAgda(_, _))] => () // Expected Agda connection event
              | [Log.Connection(Log.Connection.ConnectedToALS(_, Some(_, _)))] => () // Expected ALS connection event
              | [Log.Connection(Log.Connection.ConnectedToALS(_, None))] => () // Expected ALS connection event without Agda version
              | [] => Assert.fail("Expected connection event to be logged")
              | _ => Assert.fail("Expected exactly one connection event")
              }
            | Error(_) =>
              // If it fails (expected), verify no connection events were logged
              Assert.deepStrictEqual(loggedEvents, [])
            }
          },
        )
      },
    )
  })

  describe("make fromPaths scenarios", () => {
    Async.it(
      "should prioritize valid paths over download fallback",
      async () => {
        /**
         * TEST PURPOSE: Verify Connection.makeWithFallback uses paths before falling back to download
         *
         * SCENARIO:
         * 1. Setup mock Agda at known path
         * 2. Provide that path
         * 3. Should use the path, not attempt download fallback
         */
        let logChannel = Chan.make()
        let listener = Log.collect(logChannel)

        // Setup mock Agda
        let agdaMockPath = await Test__Util.Candidate.Agda.mock(
          ~version="2.7.0.1",
          ~name="agda-mock-for-path-priority",
        )

        let memento = Memento.make(None)
        let platformDeps = Desktop.make()
        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platformDeps,
              memento,
              globalStorageUri,
              [agdaMockPath], // valid path
              logChannel,
            )
            let establishFlowEvents = collectEstablishFlow(listener)
            let loggedEvents = listener(~filter=Log.isConnection)

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(
                establishFlowEvents,
                [
                  "ConfigCandidatesPlanned:1",
                  "CandidateAttempted:" ++ agdaMockPath ++ ":from config",
                  "ConnectionCreated:" ++ agdaMockPath ++ ":Agda",
                ],
              )
              // Should have logged connection to the mock path
              Assert.deepStrictEqual(
                loggedEvents,
                [Log.Connection(Log.Connection.ConnectedToAgda(agdaMockPath, "2.7.0.1"))],
              )

              // Connection should match the mock
              switch connection {
              | Agda(_, path, version) =>
                Assert.deepStrictEqual(path, agdaMockPath)
                Assert.deepStrictEqual(version, "2.7.0.1")
              | _ => Assert.fail("Expected Agda connection")
              }

            | Error(_) => Assert.fail("Expected connection to mock Agda path")
            }

            // Cleanup
            try {
              NodeJs.Fs.unlinkSync(agdaMockPath)
            } catch {
            | _ => ()
            }
          },
        )
      },
    )
  })

  describe("Connection contract coverage", () => {
    let configAgda = ref("")
    let pickedAgda = ref("")
    let downloadedAgda = ref("")

    Async.before(
      async () => {
        configAgda :=
          (await Test__Util.Candidate.Agda.mock(~version="2.7.0.1", ~name="agda-spec-config"))
        pickedAgda :=
          (await Test__Util.Candidate.Agda.mock(~version="2.7.0.2", ~name="agda-spec-picked"))
        downloadedAgda :=
          (await Test__Util.Candidate.Agda.mock(~version="2.7.0.3", ~name="agda-spec-downloaded"))
      },
    )

    Async.after(
      async () => {
        try {
          await Test__Util.Candidate.Agda.destroy(configAgda.contents)
        } catch {
        | _ => ()
        }
        try {
          await Test__Util.Candidate.Agda.destroy(pickedAgda.contents)
        } catch {
        | _ => ()
        }
        try {
          await Test__Util.Candidate.Agda.destroy(downloadedAgda.contents)
        } catch {
        | _ => ()
        }
      },
    )

    let makePickedFailureExecutable = async (~name: string) => {
      let stamp = string_of_int(int_of_float(Js.Date.now()))
      let base = name ++ "-" ++ stamp
      let tmp = NodeJs.Os.tmpdir()
      let markerPath = NodeJs.Path.join([tmp, base ++ ".marker"])
      let executablePath = NodeJs.Path.join([
        tmp,
        base ++ if OS.onUnix {
          ""
        } else {
          ".bat"
        },
      ])

      let content = if OS.onUnix {
        "#!/bin/sh\n" ++
        "echo picked >> \"" ++
        markerPath ++
        "\"\n" ++
        "echo not-agda\n" ++ "exit 0\n"
      } else {
        "@echo off\r\n" ++ "echo picked>>\"" ++ markerPath ++ "\"\r\n" ++ "echo not-agda\r\n"
      }

      NodeJs.Fs.writeFileSync(executablePath, NodeJs.Buffer.fromString(content))
      if OS.onUnix {
        let _ = await NodeJs.Fs.chmod(executablePath, ~mode=0o755)
      }

      (executablePath, markerPath)
    }

    let makeFirstFailThenSuccessExecutable = async (~name: string) => {
      let stamp = string_of_int(int_of_float(Js.Date.now()))
      let base = name ++ "-" ++ stamp
      let tmp = NodeJs.Os.tmpdir()
      let flagPath = NodeJs.Path.join([tmp, base ++ ".flag"])
      let executablePath = NodeJs.Path.join([
        tmp,
        base ++ if OS.onUnix {
          ""
        } else {
          ".bat"
        },
      ])

      let content = if OS.onUnix {
        "#!/bin/sh\n" ++
        "if [ -f \"" ++
        flagPath ++
        "\" ]; then\n" ++
        "  echo \"Agda version 9.9.9\"\n" ++
        "else\n" ++
        "  echo seen > \"" ++
        flagPath ++
        "\"\n" ++
        "  echo not-agda\n" ++
        "fi\n" ++ "exit 0\n"
      } else {
        "@echo off\r\n" ++
        "if exist \"" ++
        flagPath ++
        "\" (\r\n" ++
        "  @echo Agda version 9.9.9\r\n" ++
        ") else (\r\n" ++
        "  @echo seen>\"" ++
        flagPath ++
        "\"\r\n" ++
        "  @echo not-agda\r\n" ++ ")\r\n"
      }

      NodeJs.Fs.writeFileSync(executablePath, NodeJs.Buffer.fromString(content))
      if OS.onUnix {
        let _ = await NodeJs.Fs.chmod(executablePath, ~mode=0o755)
      }

      (executablePath, flagPath)
    }

    let cleanupIfExists = path => {
      if NodeJs.Fs.existsSync(path) {
        try {
          NodeJs.Fs.unlinkSync(path)
        } catch {
        | _ => ()
        }
      }
    }

    Async.it(
      "should try PreferredCandidate first even when it is not in connection.paths",
      async () => {
        let memento = Memento.make(None)
        await Memento.PreferredCandidate.set(memento, Some(pickedAgda.contents))

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              Mock.Platform.makeBasic(),
              memento,
              globalStorageUri,
              [configAgda.contents],
              Chan.make(),
            )

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(connection->Connection.getPath, pickedAgda.contents)
            | Error(_) => Assert.fail("Expected connection to succeed via preferred candidate")
            }
          },
        )
      },
    )

    Async.it(
      "should continue to later steps when PreferredCandidate fails",
      async () => {
        let (pickedPath, markerPath) = await makePickedFailureExecutable(~name="agda-picked-fail")
        let memento = Memento.make(None)
        await Memento.PreferredCandidate.set(memento, Some(pickedPath))

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              Mock.Platform.makeBasic(),
              memento,
              globalStorageUri,
              [configAgda.contents],
              Chan.make(),
            )

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(connection->Connection.getPath, configAgda.contents)
              Assert.deepStrictEqual(NodeJs.Fs.existsSync(markerPath), true)
            | Error(_) => Assert.fail("Expected fallback to later chain steps after picked failure")
            }

            cleanupIfExists(pickedPath)
            cleanupIfExists(markerPath)
          },
        )
      },
    )

    Async.it(
      "should not re-probe PreferredCandidate in the paths step",
      async () => {
        let (pickedPath, flagPath) = await makeFirstFailThenSuccessExecutable(
          ~name="agda-picked-duplicate",
        )
        let memento = Memento.make(None)
        await Memento.PreferredCandidate.set(memento, Some(pickedPath))

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              Mock.Platform.makeBasic(),
              memento,
              globalStorageUri,
              [pickedPath, configAgda.contents, pickedPath],
              Chan.make(),
            )

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(connection->Connection.getPath, configAgda.contents)
              Assert.deepStrictEqual(NodeJs.Fs.existsSync(flagPath), true)
            | Error(_) =>
              Assert.fail("Expected connection to succeed via non-duplicate path probing")
            }

            cleanupIfExists(pickedPath)
            cleanupIfExists(flagPath)
          },
        )
      },
    )

    Async.it(
      "should resolve bare command names in connection.paths via findCommand",
      async () => {
        await Config.Connection.DownloadPolicy.set(No)
        let agdaCount = ref(0)
        let alsCount = ref(0)
        let platform = (
          module(
            {
              include Desktop.Desktop
              let findCommand = (command, ~timeout as _timeout=1000) => {
                switch command {
                | "agda" => agdaCount := agdaCount.contents + 1
                | "als" => alsCount := alsCount.contents + 1
                | _ => ()
                }
                Promise.resolve(Error(Connection__Command.Error.NotFound))
              }
            }
          ): Platform.t
        )

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platform,
              Memento.make(None),
              globalStorageUri,
              ["agda", "als"],
              Chan.make(),
            )

            switch result {
            | Ok(_) => Assert.fail("Expected failure with all commands unresolved")
            | Error(_) =>
              Assert.deepStrictEqual(agdaCount.contents, 1)
              Assert.deepStrictEqual(alsCount.contents, 1)
            }
          },
        )
      },
    )

    Async.it(
      "should not persist resolved absolute command paths back into connection.paths",
      async () => {
        let logChannel = Chan.make()
        await Config.Connection.setAgdaPaths(logChannel, ["agda"])
        let platform = (
          module(
            {
              include Desktop.Desktop
              let findCommand = (command, ~timeout as _timeout=1000) =>
                switch command {
                | "agda" => Promise.resolve(Ok(configAgda.contents))
                | _ => Promise.resolve(Error(Connection__Command.Error.NotFound))
                }
            }
          ): Platform.t
        )

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platform,
              Memento.make(None),
              globalStorageUri,
              ["agda"],
              logChannel,
            )

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(connection->Connection.getPath, configAgda.contents)
              Assert.deepStrictEqual(Config.Connection.getAgdaPaths(), ["agda"])
            | Error(_) => Assert.fail("Expected command-resolved connection")
            }
          },
        )
      },
    )

    Async.it(
      "should update connection.paths but not PreferredCandidate after automatic fallback download",
      async () => {
        let logChannel = Chan.make()
        let listener = Log.collect(logChannel)
        await Config.Connection.setAgdaPaths(logChannel, [])
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)
        let platform = Mock.Platform.makeWithSuccessfulDownload(downloadedAgda.contents)

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platform,
              memento,
              globalStorageUri,
              ["/invalid/path"],
              logChannel,
            )

            switch result {
            | Ok(connection) =>
              let establishFlowEvents = collectEstablishFlow(listener)

              Assert.deepStrictEqual(
                establishFlowEvents,
                [
                  "ConfigCandidatesPlanned:1",
                  "CandidateAttempted:/invalid/path:from config",
                  "ConfigCandidatesFailed",
                  "DownloadFallbackStarted:dev:macos-arm64",
                  "ConnectionCreated:" ++ downloadedAgda.contents ++ ":Agda",
                ],
              )
              Assert.deepStrictEqual(connection->Connection.getPath, downloadedAgda.contents)
              Assert.deepStrictEqual(
                Config.Connection.getAgdaPaths(),
                [downloadedAgda.contents, "/invalid/path"],
              )
              Assert.deepStrictEqual(Memento.PreferredCandidate.get(memento), None)
            | Error(_) => Assert.fail("Expected fallback download to succeed")
            }
          },
        )
      },
    )

    Async.it(
      "should not overwrite existing PreferredCandidate after automatic fallback download",
      async () => {
        let logChannel = Chan.make()
        let existingPicked = "/usr/local/bin/agda"
        await Config.Connection.setAgdaPaths(logChannel, [])
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)
        await Memento.PreferredCandidate.set(memento, Some(existingPicked))
        let platform = Mock.Platform.makeWithSuccessfulDownload(downloadedAgda.contents)

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platform,
              memento,
              globalStorageUri,
              ["/invalid/path"],
              logChannel,
            )

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(connection->Connection.getPath, downloadedAgda.contents)
              Assert.deepStrictEqual(
                Config.Connection.getAgdaPaths(),
                [downloadedAgda.contents, "/invalid/path"],
              )
              Assert.deepStrictEqual(Memento.PreferredCandidate.get(memento), Some(existingPicked))
            | Error(_) => Assert.fail("Expected fallback download to succeed")
            }
          },
        )
      },
    )

    Async.it(
      "should prepend downloaded path to connection.paths on automatic fallback",
      async () => {
        let logChannel = Chan.make()
        let existingPaths = ["/broken/path1", "/broken/path2"]
        await Config.Connection.setAgdaPaths(logChannel, existingPaths)
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)
        let platform = Mock.Platform.makeWithSuccessfulDownload(downloadedAgda.contents)

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platform,
              memento,
              globalStorageUri,
              existingPaths,
              logChannel,
            )

            switch result {
            | Ok(connection) =>
              Assert.deepStrictEqual(connection->Connection.getPath, downloadedAgda.contents)
              // Automatic fallback download MUST prepend (lowest priority)
              Assert.deepStrictEqual(
                Config.Connection.getAgdaPaths(),
                [downloadedAgda.contents, "/broken/path1", "/broken/path2"],
              )
            | Error(_) => Assert.fail("Expected fallback download to succeed")
            }
          },
        )
      },
    )

    Async.it(
      "should use selected channel for automatic fallback downloads",
      async () => {
        let logChannel = Chan.make()
        await Config.Connection.setAgdaPaths(logChannel, ["/nonexistent/path"])
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)

        // Store DevALS as the selected channel in memento
        await Memento.SelectedChannel.set(
          memento,
          Connection__Download__Channel.toString(Connection__Download__Channel.DevALS),
        )

        // Track which channel the download uses
        let downloadedChannel = ref(None)
        let platform: Platform.t = {
          module MockPlatform = {
            let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
            let ensureWasmLoader = async () => true
            let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.Yes
            let alreadyDownloaded = _globalStorageUri => Promise.resolve(None)
            let resolveDownloadChannel = Mock.DownloadDescriptor.mockWith(
              channel =>
                switch channel {
                | Connection__Download__Channel.DevALS =>
                  Ok(
                    Connection__Download__Source.FromURL(
                      Connection__Download__Channel.DevALS,
                      "https://example.invalid/dev-als",
                      "dev-als",
                    ),
                  )
                | _ => Error(Connection__Download__Error.NoMatchingAsset("latest", Connection__Download__Platform.MacOS_Arm))
                },
            )
            let download = (
              _globalStorageUri,
              source,
              ~trace as _=Connection__Download__Trace.noop,
            ) => {
              let channel = switch source {
              | Connection__Download__Source.FromURL(ch, _, _) => Some(ch)
              | Connection__Download__Source.FromGitHub(ch, _) => Some(ch)
              }
              downloadedChannel := channel
              Promise.resolve(Ok(downloadedAgda.contents))
            }
            let findCommand = (_command, ~timeout as _timeout=1000) =>
              Promise.resolve(Error(Connection__Command.Error.NotFound))
          }
          module(MockPlatform)
        }

        await withStorage(
          async globalStorageUri => {
            let result = await Connection.makeWithFallback(
              platform,
              memento,
              globalStorageUri,
              ["/nonexistent/path"],
              logChannel,
            )

            switch result {
            | Ok(_) =>
              // Automatic fallback MUST use selected channel from memento (DevALS)
              Assert.deepStrictEqual(
                downloadedChannel.contents,
                Some(Connection__Download__Channel.DevALS),
              )
            | Error(_) => Assert.fail("Expected download fallback to succeed")
            }
          },
        )
      },
    )

    Async.it(
      "should normalize desktop WASM candidate to fsPath, not preserve raw URI",
      async () => {
        // Create a temporary .wasm file
        let wasmPath = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "test-normalize-" ++ string_of_int(int_of_float(Js.Date.now())) ++ ".wasm",
        ])
        NodeJs.Fs.writeFileSync(wasmPath, NodeJs.Buffer.fromString("mock wasm content"))

        // Probe using a file:// URI (as stored in connection.paths for WASM downloads)
        let fileUri = VSCode.Uri.file(wasmPath)
        let uriString = VSCode.Uri.toString(fileUri)
        let (events, onProbeFlow) = observeProbeFlow()
        let result = await Connection.probeFilepath(uriString, ~onProbeFlow)

        switch result {
        | Ok((resolvedPath, _probeResult)) =>
          assertLocalPathEqual(resolvedPath, wasmPath)
          Assert.deepStrictEqual(
            events->Array.map(probeFlowSnapshot),
            [
              "ProbeStarted:" ++ fileUri->VSCode.Uri.toString,
              "ProbeClassifiedAsALSWASM:" ++ resolvedPath,
            ],
          )
        | Error(_) => Assert.fail("Expected WASM probe to succeed")
        }

        NodeJs.Fs.unlinkSync(wasmPath)
      },
    )

    Async.it(
      "should return managed-download error when cached native has no same-release WASM fallback",
      async () => {
        let logChannel = Chan.make()
        await Config.Connection.setAgdaPaths(logChannel, [])
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)

        let storagePath = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "agda-managed-no-wasm-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let globalStorageUri = VSCode.Uri.file(storagePath)
        let cachedNativePath = NodeJs.Path.join([
          storagePath,
          "releases",
          "dev",
          "als-dev-Agda-2.8.0-macos-arm64",
          "als",
        ])
        let resolveCalled = ref(false)
        let downloadCalled = ref(false)

        let platform: Platform.t = {
          module MockPlatform = {
            let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
            let ensureWasmLoader = async () => true
            let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.Yes
            let alreadyDownloaded = _globalStorageUri => {
              // Simulate: native binary was already downloaded and cached
              Promise.resolve(Some(cachedNativePath))
            }
            let resolveDownloadChannel = Mock.DownloadDescriptor.mockWith(
              _channel => {
                resolveCalled := true
                Error(Connection__Download__Error.NoDevRelease)
              },
            )
            let download = (
              _globalStorageUri,
              _source,
              ~trace as _=Connection__Download__Trace.noop,
            ) => {
              downloadCalled := true
              Promise.resolve(Error(Mock.Platform.downloadFailure))
            }
            let findCommand = (_command, ~timeout as _timeout=1000) =>
              Promise.resolve(Error(Connection__Command.Error.NotFound))
          }
          module(MockPlatform)
        }

        let result = await Connection.makeWithFallback(
          platform,
          memento,
          globalStorageUri,
          [],
          logChannel,
        )

        // The cached native path carries managed artifact metadata. Fallback must use that metadata
        // instead of resolving the selected channel.
        Assert.deepStrictEqual(resolveCalled.contents, false)
        Assert.deepStrictEqual(downloadCalled.contents, false)
        switch result {
        | Ok(_) =>
          Assert.fail("Expected error when cached native has no same-release WASM fallback")
        | Error(Connection.Error.Establish(errors)) =>
          let normalizedNativeKey = VSCode.Uri.fsPath(VSCode.Uri.file(cachedNativePath))
          switch errors.probes->Dict.get(normalizedNativeKey) {
          | Some((_, source)) =>
            Assert.deepStrictEqual(source, Connection.Error.Establish.FromManagedDownload)
          | None => Assert.fail("Expected probe error for cached managed download")
          }
        | Error(_) => Assert.fail("Expected establish error")
        }
      },
    )

    Async.it(
      "should not resolve selected channel when cached managed native has no same-release WASM fallback",
      async () => {
        let logChannel = Chan.make()
        await Config.Connection.setAgdaPaths(logChannel, [])
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)

        await Memento.SelectedChannel.set(
          memento,
          Connection__Download__Channel.toString(Connection__Download__Channel.DevALS),
        )
        let storagePath = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "agda-managed-no-dev-fallback-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let globalStorageUri = VSCode.Uri.file(storagePath)
        let cachedNativePath = NodeJs.Path.join([
          storagePath,
          "releases",
          "v6",
          "als-v6-Agda-2.8.0-macos-arm64",
          "als",
        ])
        let resolvedDevChannel = ref(false)
        let devWasmDownloaded = ref(false)

        let platform: Platform.t = {
          module MockPlatform = {
            let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
            let ensureWasmLoader = async () => true
            let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.Yes
            let alreadyDownloaded = _globalStorageUri => Promise.resolve(Some(cachedNativePath))
            let resolveDownloadChannel = Mock.DownloadDescriptor.mockWith(
              channel =>
                switch channel {
                | Connection__Download__Channel.DevALS => {
                    resolvedDevChannel := true
                    Ok(
                      Connection__Download__Source.FromGitHub(
                        channel,
                        Mock.DownloadDescriptor.mockDevALSDescriptor,
                      ),
                    )
                  }
                | _ => Error(Connection__Download__Error.NoMatchingAsset("latest", Connection__Download__Platform.MacOS_Arm))
                },
            )
            let download = (
              _globalStorageUri,
              source,
              ~trace as _=Connection__Download__Trace.noop,
            ) => {
              switch source {
              | Connection__Download__Source.FromGitHub(_, descriptor)
                if descriptor.asset.name->String.includes("wasm") =>
                devWasmDownloaded := true
                Promise.resolve(Ok("/tmp/cached-wasm-als.wasm"))
              | _ =>
                Promise.resolve(Error(Mock.Platform.downloadFailure))
              }
            }
            let findCommand = (_command, ~timeout as _timeout=1000) =>
              Promise.resolve(Error(Connection__Command.Error.NotFound))
          }
          module(MockPlatform)
        }

        let result = await Connection.makeWithFallback(
          platform,
          memento,
          globalStorageUri,
          [],
          logChannel,
        )

        Assert.deepStrictEqual(resolvedDevChannel.contents, false)
        Assert.deepStrictEqual(devWasmDownloaded.contents, false)
        switch result {
        | Ok(_) =>
          Assert.fail("Expected error when cached native managed fallback has no same-release WASM")
        | Error(Connection.Error.Establish(errors)) =>
          let normalizedNativeKey = VSCode.Uri.fsPath(VSCode.Uri.file(cachedNativePath))
          switch errors.probes->Dict.get(normalizedNativeKey) {
          | Some((_, source)) =>
            Assert.deepStrictEqual(source, Connection.Error.Establish.FromManagedDownload)
          | None => Assert.fail("Expected probe error for cached managed native download")
          }
          Assert.deepStrictEqual(errors.probes->Dict.get("/tmp/cached-wasm-als.wasm"), None)
        | Error(_) => Assert.fail("Expected establish error")
        }
      },
    )

    Async.it(
      "should use same-release managed WASM fallback without resolving selected channel",
      async () => {
        let logChannel = Chan.make()
        await Config.Connection.setAgdaPaths(logChannel, [])
        await Config.Connection.DownloadPolicy.set(Undecided)
        let memento = Memento.make(None)

        await Memento.SelectedChannel.set(
          memento,
          Connection__Download__Channel.toString(Connection__Download__Channel.DevALS),
        )

        await withTempStorage(
          "agda-managed-local-wasm-fallback-",
          async (storagePath, globalStorageUri) => {
            let nativeDir = NodeJs.Path.join([
              storagePath,
              "releases",
              "v6",
              "als-v6-Agda-2.8.0-macos-arm64",
            ])
            let wasmDir = NodeJs.Path.join([
              storagePath,
              "releases",
              "v6",
              "als-v6-Agda-2.8.0-wasm",
            ])
            let cachedNativePath = NodeJs.Path.join([nativeDir, "als"])
            let cachedWasmPath = NodeJs.Path.join([wasmDir, "als.wasm"])

            await NodeJs.Fs.mkdir(nativeDir, {recursive: true, mode: 0o777})
            await NodeJs.Fs.mkdir(wasmDir, {recursive: true, mode: 0o777})
            NodeJs.Fs.writeFileSync(cachedNativePath, NodeJs.Buffer.fromString("mock native"))
            NodeJs.Fs.writeFileSync(cachedWasmPath, NodeJs.Buffer.fromString("mock wasm"))

            let resolveCalled = ref(false)
            let downloadCalled = ref(false)

            let platform: Platform.t = {
              module MockPlatform = {
                let determinePlatform = async () => Ok(Connection__Download__Platform.MacOS_Arm)
                let ensureWasmLoader = async () => true
                let askUserAboutDownloadPolicy = async () => Config.Connection.DownloadPolicy.Yes
                let alreadyDownloaded = _globalStorageUri => Promise.resolve(Some(cachedNativePath))
                let resolveDownloadChannel = Mock.DownloadDescriptor.mockWith(
                  _channel => {
                    resolveCalled := true
                    Error(Connection__Download__Error.NoDevRelease)
                  },
                )
                let download = (
                  _globalStorageUri,
                  _source,
                  ~trace as _=Connection__Download__Trace.noop,
                ) => {
                  downloadCalled := true
                  Promise.resolve(Error(Mock.Platform.downloadFailure))
                }
                let findCommand = (_command, ~timeout as _timeout=1000) =>
                  Promise.resolve(Error(Connection__Command.Error.NotFound))
              }
              module(MockPlatform)
            }

            let result = await Connection.makeWithFallback(
              platform,
              memento,
              globalStorageUri,
              [],
              logChannel,
            )

            Assert.deepStrictEqual(resolveCalled.contents, false)
            Assert.deepStrictEqual(downloadCalled.contents, false)
            switch result {
            | Ok(_) => Assert.fail("Expected both managed native and managed WASM probes to fail")
            | Error(Connection.Error.Establish(errors)) =>
              let normalizedNativeKey = VSCode.Uri.fsPath(VSCode.Uri.file(cachedNativePath))
              switch errors.probes->Dict.get(normalizedNativeKey) {
              | Some((_, source)) =>
                Assert.deepStrictEqual(source, Connection.Error.Establish.FromManagedDownload)
              | None => Assert.fail("Expected probe error for cached managed native download")
              }
              let normalizedWasmKey = VSCode.Uri.fsPath(VSCode.Uri.file(cachedWasmPath))
              switch errors.probes->Dict.get(normalizedWasmKey) {
              | Some((_, source)) =>
                Assert.deepStrictEqual(source, Connection.Error.Establish.FromManagedDownload)
              | None => Assert.fail("Expected probe error for cached managed WASM fallback")
              }
            | Error(_) => Assert.fail("Expected establish error")
            }
          },
        )
      },
    )

    // lsp:// and other non-vscode schemes are rejected (treated as file paths)
    it(
      "should reject lsp:// URI and treat as filepath",
      () => {
        let lspResult = Connection__URI.parse("lsp://localhost:8080")
        switch lspResult {
        | Connection__URI.FileURI(_, _) => Assert.ok(true)
        }
      },
    )

    it(
      "should preserve vscode-userdata: URI scheme for web storage paths",
      () => {
        let result = Connection__URI.parse("vscode-userdata:/some/path")
        switch result {
        | Connection__URI.FileURI(_, uri) =>
          Assert.deepStrictEqual(VSCode.Uri.scheme(uri), "vscode-userdata")
        }
      },
    )

    it(
      "should preserve vscode-vfs: URI scheme for remote FS providers",
      () => {
        let result = Connection__URI.parse("vscode-vfs://github/user/repo/path")
        switch result {
        | Connection__URI.FileURI(_, uri) =>
          Assert.deepStrictEqual(VSCode.Uri.scheme(uri), "vscode-vfs")
        }
      },
    )

    it(
      "should canonicalize Windows file URI shape via VSCode.Uri.file when parsing command/resource paths",
      () => {
        if OS.onUnix {
          ()
        } else {
          let windowsPath = "D:\\resolved\\bin\\agda.exe"
          let result = Connection__URI.parse(windowsPath)
          switch result {
          | Connection__URI.FileURI(_, uri) =>
            Assert.deepStrictEqual(
              VSCode.Uri.toString(uri),
              VSCode.Uri.file(windowsPath)->VSCode.Uri.toString,
            )
          }
        }
      },
    )

    // I21: WASM path representation is inconsistent by download source
    // FromURL WASM returns URI string, FromGitHub WASM returns fsPath
    Async.it(
      "download(FromGitHub) and downloadFromURL should return consistent WASM paths",
      async () => {
        // Set up storage with cached WASM file so both branches hit their cache paths
        let storagePath = NodeJs.Path.join([
          NodeJs.Os.tmpdir(),
          "agda-i21-wasm-" ++ string_of_int(int_of_float(Js.Date.now())),
        ])
        let globalStorageUri = VSCode.Uri.file(storagePath)
        let _ = await FS.createDirectory(globalStorageUri)
        let wasmDirUri = VSCode.Uri.joinPath(globalStorageUri, ["test-wasm-als"])
        let _ = await FS.createDirectory(wasmDirUri)
        let wasmFilePath = NodeJs.Path.join([VSCode.Uri.fsPath(wasmDirUri), "als.wasm"])
        NodeJs.Fs.writeFileSync(wasmFilePath, NodeJs.Buffer.fromString("mock-wasm"))

        // Exercise real download(FromGitHub) branch (Connection__Download.res:267-290):
        // Connection__Download__GitHub.download checks FS.stat(destUri) at line 509 —
        // "test-wasm-als" directory exists, so it returns Ok(true) (cached) without HTTP.
        // Then download() constructs: fsPath(joinPath(globalStorageUri, [saveAsFileName, "als.wasm"]))
        let wasmDescriptor = {
          Connection__Download__GitHub.DownloadDescriptor.asset: {
            ...Mock.DownloadDescriptor.mockAsset,
            name: "als-wasm-Agda-2.6.3.wasm", // name includes "wasm" → fileName = "als.wasm"
          },
          release: Mock.DownloadDescriptor.mockRelease,
          saveAsFileName: "test-wasm-als",
        }
        let fromGitHubResult = await Connection__Download.download(
          globalStorageUri,
          Connection__Download__Source.FromGitHub(
            Connection__Download__Channel.DevALS,
            wasmDescriptor,
          ),
        )

        // Exercise real downloadFromURL cached branch (Connection__Download.res:139-147):
        // finds cached als.wasm, returns Ok(VSCode.Uri.toString(execPathUri))
        let fromURLResult = await Connection__Download.downloadFromURL(
          globalStorageUri,
          "https://example.com/als.wasm",
          "test-wasm-als",
          "test",
        )

        let fromGitHubPath = switch fromGitHubResult {
        | Ok(path) => path
        | Error(_) =>
          Assert.fail("download(FromGitHub) should succeed for cached WASM")
          ""
        }
        let fromURLPath = switch fromURLResult {
        | Ok(path) => path
        | Error(_) =>
          Assert.fail("downloadFromURL should succeed for cached WASM")
          ""
        }

        // Both branches return a path for the same cached WASM file — they MUST be equal.
        // Currently: FromGitHub returns fsPath ("/tmp/.../als.wasm")
        //            FromURL returns URI string ("file:///tmp/.../als.wasm")
        Assert.deepStrictEqual(fromURLPath, fromGitHubPath)

        let _ = await FS.deleteRecursive(globalStorageUri)
      },
    )
  })
})
