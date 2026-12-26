module Error = Connection__Error
module Agda = Connection__Endpoint__Agda
module ALS = Connection__Endpoint__ALS
module URI = Connection__URI
module Candidate = Connection__Candidate

module type Module = {
  // the `initializationOptions` sent to ALS
  module InitOptions: {
    type t = {commandLineOptions: array<string>}
    let encode: t => Js.Json.t
    let getFromConfig: unit => Js.Json.t
  }

  type agdaVersion = string // Agda version
  type alsVersionInfo = {
    agdaVersion: string,
    alsVersion: option<string>,
    lspOptions: option<Connection__Protocol__LSP__Binding.executableOptions>,
  }
  type t =
    | Agda(Agda.t, string, agdaVersion) // connection, path, version
    | ALS(ALS.t, string, alsVersionInfo) // connection, path, version
    | ALSWASM(ALS.t, WASMLoader.t, string, alsVersionInfo) // connection, WASM loader, path, version

  // lifecycle
  let make: (
    ~cwd: string=?,
    string,
    Error.Establish.pathSource,
  ) => promise<result<t, Error.Establish.t>>
  let makeWithFallback: (
    Platform.t,
    Memento.t,
    VSCode.Uri.t,
    array<string>,
    Chan.t<Log.t>,
    ~cwd: string=?,
  ) => promise<result<t, Error.t>>
  let toString: t => string
  let getPath: t => string
  let destroy: (option<t>, Chan.t<Log.t>) => promise<result<unit, Error.t>>

  let fromPathsOrCommands: (
    Platform.t,
    array<(string, Error.Establish.pathSource)>,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=?,
    ~onEstablishFlow: Log.Connection.EstablishFlow.t => unit=?,
    ~cwd: string=?,
  ) => promise<result<t, Error.Establish.t>>
  let fromDownloads: (
    Platform.t,
    Memento.t,
    VSCode.Uri.t,
    ~onEstablishFlow: Log.Connection.EstablishFlow.t => unit=?,
    ~cwd: string=?,
  ) => promise<result<t, Error.Establish.t>>

  // refuses an ALS connection whose Agda is unsupported, closing it
  let checkALSAgdaVersion: (
    ALS.t,
    string,
    Error.Establish.pathSource,
  ) => promise<result<ALS.t, Error.Establish.t>>

  // messaging
  let sendRequest: (
    t,
    VSCode.TextDocument.t,
    Request.t,
    Response.t => promise<unit>,
    JSON.t => unit,
  ) => promise<result<unit, Error.t>>

  // Abort: `Sent` when `Cmd_abort` was sent to a busy Agda or ALS, `Idle` when no request
  // is running, `Unsupported` on the WASM build of ALS
  type abortOutcome = Sent | Idle | Unsupported
  // the string is the path of the file the abort is sent for
  let abort: (t, string) => abortOutcome

  // utility
  let checkForPrebuiltDataDirectory: string => promise<option<string>>
  let workingDirectory: (~workspaceFolderPath: option<string>, ~documentPath: string) => string
  let workingDirectoryForDocument: VSCode.TextDocument.t => string

  type probeResult =
    | IsAgda(string) // Agda version
    | IsALS(string, string, option<Connection__Protocol__LSP__Binding.executableOptions>) // ALS version, Agda version, LSP options
    | IsALSWASM(VSCode.Uri.t) // ALS WASM file
  let probeFilepath: (
    string,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=?,
  ) => promise<result<(string, probeResult), Error.Probe.t>>
  let probeCandidate: (
    Platform.t,
    Candidate.t,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=?,
  ) => promise<result<(Candidate.Resolved.t, probeResult), Error.Establish.t>>
}

module Module: Module = {
  module InitOptions = {
    type t = {commandLineOptions: array<string>}

    // What this version of the extension can handle. ALS sends a response that
    // needs a capability only when this list names it. A name goes in here in
    // the same release that implements it.
    let capabilities: array<string> = []

    let encode = ({commandLineOptions}) => {
      open JsonCombinators.Json.Encode
      Unsafe.object({
        "commandLineOptions": array(string)(commandLineOptions),
        "capabilities": array(string)(capabilities),
      })
    }

    let getFromConfig = () =>
      {
        commandLineOptions: Config.Connection.getCommandLineOptions(),
      }->encode
  }

  type agdaVersion = string // Agda version
  type alsVersionInfo = {
    agdaVersion: string,
    alsVersion: option<string>,
    lspOptions: option<Connection__Protocol__LSP__Binding.executableOptions>,
  }
  type t =
    | Agda(Agda.t, string, agdaVersion) // connection, path, version
    | ALS(ALS.t, string, alsVersionInfo) // connection, path, version
    | ALSWASM(ALS.t, WASMLoader.t, string, alsVersionInfo) // connection, WASM loader, path, version

  let toString = connection =>
    switch connection {
    | Agda(_, _, version) => "Agda v" ++ version
    | ALS(_, _, {alsVersion: Some(v), agdaVersion}) =>
      "Agda v" ++ agdaVersion ++ " Language Server v" ++ v
    | ALS(_, _, {alsVersion: None, agdaVersion}) =>
      "Agda v" ++ agdaVersion ++ " Language Server (version unknown)"
    | ALSWASM(_, _, _, {alsVersion: Some(v), agdaVersion}) =>
      "Agda v" ++ agdaVersion ++ " Language Server v" ++ v ++ " WASM"
    | ALSWASM(_, _, _, {alsVersion: None, agdaVersion}) =>
      "Agda v" ++ agdaVersion ++ " Language Server (version unknown) WASM"
    }

  let getPath = connection =>
    switch connection {
    | Agda(_, path, _) => path
    | ALS(_, path, _) => path
    | ALSWASM(_, _, path, _) => path
    }

  let destroy = async (connection, logChannel: Chan.t<Log.t>) =>
    switch connection {
    | None => Ok()
    | Some(connection) =>
      // Log disconnection before destroying
      logChannel->Chan.emit(Log.Connection(Disconnected(getPath(connection))))

      switch connection {
      | Agda(conn, _, _) =>
        await Agda.destroy(conn)
        Ok()
      | ALS(conn, _, _)
      | ALSWASM(conn, _, _, _) =>
        switch await ALS.destroy(conn) {
        | Error(error) => Error(Error.CommWithALS(error))
        | Ok(_) => Ok()
        }
      }
    }

  // Helper function to check for prebuilt data directory
  let checkForPrebuiltDataDirectory = async (executablePath: string) => {
    // the executable needs to be accompanied by a `data` directory
    // which can be specified by the environment variable "Agda_datadir"
    // prebuilt executables on GitHub have this directory placed alongside the executable
    let prebuildDataDirPath = NodeJs.Path.join([executablePath, "..", "data"])
    let prebuildDataDirURI = VSCode.Uri.file(prebuildDataDirPath)

    switch await FS.stat(prebuildDataDirURI) {
    | Ok(_) => Some(NodeJs.Path.join([executablePath, "..", "data"]))
    | Error(_) => None
    }
  }

  // Directory a native Agda process starts in: the workspace folder containing
  // the document, or the document's own directory for a loose file.
  let workingDirectory = (~workspaceFolderPath, ~documentPath) =>
    switch workspaceFolderPath {
    | Some(folder) => folder
    | None => NodeJs.Path.dirname(documentPath)
    }

  let workingDirectoryForDocument = document =>
    workingDirectory(
      ~workspaceFolderPath=VSCode.Workspace.getWorkspaceFolder(VSCode.TextDocument.uri(document))
      ->Option.map(folder => folder->VSCode.WorkspaceFolder.uri->VSCode.Uri.fsPath),
      ~documentPath=VSCode.TextDocument.fileName(document),
    )

  type probeResult =
    | IsAgda(string) // Agda version
    | IsALS(string, string, option<Connection__Protocol__LSP__Binding.executableOptions>) // ALS version, Agda version, LSP options
    | IsALSWASM(VSCode.Uri.t) // ALS WASM file

  let resolvedPathForErrors = (resolved: Candidate.Resolved.t): string =>
    if VSCode.Uri.scheme(resolved.resource) == "file" {
      VSCode.Uri.fsPath(resolved.resource)
    } else {
      VSCode.Uri.toString(resolved.resource)
    }

  let resolvedFromRawResource = raw => {
    let resource = switch URI.parse(raw) {
    | FileURI(_, resource) => resource
    }
    let resolved: Candidate.Resolved.t = {original: Candidate.Resource(resource), resource}
    resolved
  }

  let probeResolved = async (
    resolved: Candidate.Resolved.t,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=_ => (),
  ) => {
    let {resource} = resolved
    onProbeFlow(Log.Connection.ProbeFlow.ProbeStarted(resource))

    let resourceString = resource->VSCode.Uri.toString
    let pathKey = resolvedPathForErrors(resolved)
    // Check if it's a WASM file first (assume all WASM files are ALS)
    // Use URI string for .wasm check since fsPath may mangle non-file schemes (e.g. vscode-userdata:)
    if String.endsWith(resourceString, ".wasm") {
      // For file:// scheme (desktop), use fsPath as the path key
      // For other schemes (web), use the URI string to preserve the scheme
      onProbeFlow(Log.Connection.ProbeFlow.ProbeClassifiedAsALSWASM(pathKey))
      Ok(pathKey, IsALSWASM(resource))
    } else {
      // IMPORTANT: Convert URI to platform-specific file system path
      // VSCode.Uri.fsPath() handles cross-platform path conversion:
      // - On Windows: "/d/path/file" -> "d:\path\file"
      // - On Unix: "/path/file" -> "/path/file" (unchanged)
      // Always use fsPath (not the original path) for process spawning on Windows
      let fsPath = VSCode.Uri.fsPath(resource)
      let result = await Connection__Process__Exec.run(fsPath, ["--version"], ~timeout=3000)
      switch result {
      | Ok(output) =>
        // try Agda
        switch String.match(output, %re("/Agda version (.*)/")) {
        | Some([_, Some(version)]) =>
          onProbeFlow(Log.Connection.ProbeFlow.ProbeClassifiedAsAgda(fsPath, version))
          Ok(fsPath, IsAgda(version))
        | _ =>
          // try ALS
          switch String.match(output, %re("/Agda v(.*) Language Server v(.*)/")) {
          | Some([_, Some(agdaVersion), Some(alsVersion)]) =>
            onProbeFlow(
              Log.Connection.ProbeFlow.ProbeClassifiedAsALS(
                fsPath,
                alsVersion,
                agdaVersion,
              ),
            )
            let lspOptions = switch await checkForPrebuiltDataDirectory(fsPath) {
            | Some(assetPath) =>
              let env = Dict.fromArray([("Agda_datadir", assetPath)])
              Some({Connection__Protocol__LSP__Binding.env: env})
            | None => None
            }
            Ok(fsPath, IsALS(alsVersion, agdaVersion, lspOptions))
          | _ =>
            let error = Error.Probe.NotAgdaOrALS(output)
            onProbeFlow(Log.Connection.ProbeFlow.ProbeFailed(pathKey, error))
            Error(error)
          }
        }
      | Error(error) =>
        let probeError = Error.Probe.CannotDetermineAgdaOrALS(error)
        onProbeFlow(Log.Connection.ProbeFlow.ProbeFailed(pathKey, probeError))
        Error(probeError)
      }
    }
  }

  // see if it's a Agda executable or a language server
  let probeFilepath = async (path, ~onProbeFlow=_ => ()) =>
    await probeResolved(resolvedFromRawResource(path), ~onProbeFlow)

  let probeCandidate = async (
    platformDeps: Platform.t,
    candidate: Candidate.t,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=_ => (),
  ): result<(Candidate.Resolved.t, probeResult), Error.Establish.t> => {
    module PlatformOps = unpack(platformDeps)
    switch await Candidate.resolve(
      PlatformOps.findCommand,
      candidate,
      ~onCandidateResolveStarted=candidate =>
        onProbeFlow(Log.Connection.ProbeFlow.CandidateResolveStarted(candidate)),
      ~onCandidateResolved=(original, resource) =>
        onProbeFlow(Log.Connection.ProbeFlow.CandidateResolved(original, resource)),
      ~onCandidateResolveFailed=(original, commandError) =>
        onProbeFlow(Log.Connection.ProbeFlow.CandidateResolveFailed(original, commandError)),
    ) {
    | Ok(resolved) =>
      let source = switch resolved.original {
      | Candidate.Command(command) => Error.Establish.FromCommandLookup(command)
      | Candidate.Resource(_) => Error.Establish.FromConfig
      }
      switch await probeResolved(resolved, ~onProbeFlow) {
      | Ok(_, probeResult) => Ok((resolved, probeResult))
      | Error(error) =>
        Error(
          Error.Establish.fromProbeError(resolvedPathForErrors(resolved), error, source),
        )
      }
    | Error(commandError) =>
      switch candidate {
      | Candidate.Command(command) => Error(Error.Establish.fromCommandError(command, commandError))
      | Candidate.Resource(_) =>
        raise(Failure("Connection__Candidate.resolve returned Error for Resource candidate"))
      }
    }
  }

  let checkALSAgdaVersion = async (conn: ALS.t, path, source): result<
    ALS.t,
    Error.Establish.t,
  > =>
    if Connection__Support.isSupportedAgdaVersion(conn.agdaVersion) {
      Ok(conn)
    } else {
      let _ = await ALS.destroy(conn)
      Error(Error.Establish.fromProbeError(path, UnsupportedAgdaVersion(conn.agdaVersion), source))
    }

  let makeResolved = async (
    resolved: Candidate.Resolved.t,
    source: Error.Establish.pathSource,
    ~pathForErrors: string=resolvedPathForErrors(resolved),
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=_ => (),
    ~cwd: string,
  ): result<
    t,
    Error.Establish.t,
  > => {
    switch await probeResolved(resolved, ~onProbeFlow) {
    | Ok(path, IsAgda(agdaVersion)) if !Connection__Support.isSupportedAgdaVersion(agdaVersion) =>
      Error(Error.Establish.fromProbeError(path, UnsupportedAgdaVersion(agdaVersion), source))
    | Ok(path, IsAgda(agdaVersion)) =>
      let connection = await Agda.make(~cwd, path, agdaVersion)
      Ok(Agda(connection, path, agdaVersion))
    | Ok(path, IsALS(_, agdaVersion, _)) if !Connection__Support.isSupportedAgdaVersion(agdaVersion) =>
      Error(Error.Establish.fromProbeError(path, UnsupportedAgdaVersion(agdaVersion), source))
    | Ok(path, IsALS(alsVersion, agdaVersion, lspOptions)) =>
      switch await ALS.make(
        Connection__Transport.ViaPipe(path, []),
        lspOptions,
        InitOptions.getFromConfig(),
      ) {
      | Error(error) =>
        Error(Error.Establish.fromProbeError(path, CannotMakeConnectionWithALS(error), source))
      | Ok(conn) =>
        Ok(ALS(conn, path, {agdaVersion, alsVersion: Some(alsVersion), lspOptions}))
      }
    | Ok(path, IsALSWASM(uri)) =>
      // Get the WASM loader extension
      switch VSCode.Extensions.getExtension("qbane.als-wasm-loader") {
      | None =>
        Error(
          Error.Establish.fromProbeError(
            path,
            Error.Probe.CannotMakeConnectionWithALSWASMYet(
              "Extension 'qbane.als-wasm-loader' not found. Either it is not installed or is disabled.",
            ),
            source,
          ),
        )
      | Some(extension) =>
        try {
          // Ensure extension is activated
          if !VSCode.Extension.isActive(extension) {
            let _ = await VSCode.Extension.activate(extension)
          }

          switch await FS.readFile(uri) {
          | Error(error) =>
            Error(
              Error.Establish.fromProbeError(
                path,
                Error.Probe.CannotMakeConnectionWithALSWASMYet("Failed to read WASM file: " ++ error),
                source,
              ),
            )
          | Ok(raw) =>
            let wasmLoader = await WASMLoader.make(extension, raw)

            // No Agda data directory preparation needed for WASM 2.8.0+
            // (data is already bundled in the WASM binary)
            let isDesktop = %raw("Vscode.env.uiKind === Vscode.UIKind.Desktop")
            let sabAvailable = %raw("typeof SharedArrayBuffer !== 'undefined'")
            let coi = %raw("typeof crossOriginIsolated !== 'undefined' ? crossOriginIsolated : false")
            if !isDesktop && (!sabAvailable || !coi) {
              let reason =
                if !sabAvailable {
                  "SharedArrayBuffer is not available in this browser environment."
                } else {
                  "The page is not crossOriginIsolated, which is required to enable SharedArrayBuffer."
                }
              Error(
                Error.Establish.fromProbeError(
                  path,
                  Error.Probe.CannotMakeConnectionWithALSWASMYet(
                    reason
                    ++
                    " Please serve the web extension with Cross-Origin Opener Policy (COOP) and Cross-Origin Embedder Policy (COEP) headers.",
                  ),
                  source,
                ),
              )
            } else {
            switch await ALS.make(
              Connection__Transport.ViaWASM(wasmLoader),
              None,
              InitOptions.getFromConfig(),
            ) {
            | Error(error) =>
              Error(
                Error.Establish.fromProbeError(path, CannotMakeConnectionWithALS(error), source),
              )
            | Ok(conn) =>
              switch await checkALSAgdaVersion(conn, path, source) {
              | Error(error) => Error(error)
              | Ok(conn) =>
                Ok(
                  ALSWASM(
                    conn,
                    wasmLoader,
                    path,
                    {agdaVersion: conn.agdaVersion, alsVersion: conn.alsVersion, lspOptions: None},
                  ),
                )
              }
            }
            }
          }
        } catch {
        | Exn.Error(error) =>
          let errorMessage = Js.Exn.message(error)->Option.getOr("Unknown error")
          Error(
            Error.Establish.fromProbeError(
              path,
              Error.Probe.CannotMakeConnectionWithALSWASMYet("Unexpected error: " ++ errorMessage),
              source,
            ),
          )
        }
      }
    | Error(error) => Error(Error.Establish.fromProbeError(pathForErrors, error, source))
    }
  }

  let make = async (
    ~cwd=NodeJs.Process.cwd(NodeJs.Process.process),
    rawpath: string,
    source: Error.Establish.pathSource,
  ): result<t, Error.Establish.t> =>
    await makeResolved(resolvedFromRawResource(rawpath), source, ~cwd)

  // Combinator: try each task in array until one succeeds, or return all failures
  let tryUntilSuccess = async (xs: array<unit => promise<result<'b, 'e>>>): result<
    'b,
    array<'e>,
  > => {
    let rec loop = async (remaining, errors) => {
      switch remaining[0] {
      | Some(task) =>
        switch await task() {
        | Ok(success) => Ok(success)
        | Error(error) =>
          let newErrors = errors->Array.concat([error])
          let nextTasks = remaining->Array.sliceToEnd(~start=1)
          await loop(nextTasks, newErrors)
        }
      | None => Error(errors)
      }
    }
    await loop(xs, [])
  }

  let tryCandidate = async (
    platformDeps: Platform.t,
    candidate: Candidate.t,
    source: Error.Establish.pathSource,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=_ => (),
    ~cwd: string,
  ): result<t, Error.Establish.t> => {
    module PlatformOps = unpack(platformDeps)
    switch await Candidate.resolve(
      PlatformOps.findCommand,
      candidate,
      ~onCandidateResolveStarted=c => onProbeFlow(Log.Connection.ProbeFlow.CandidateResolveStarted(c)),
      ~onCandidateResolved=(original, resource) =>
        onProbeFlow(Log.Connection.ProbeFlow.CandidateResolved(original, resource)),
      ~onCandidateResolveFailed=(original, commandError) =>
        onProbeFlow(Log.Connection.ProbeFlow.CandidateResolveFailed(original, commandError)),
    ) {
    | Ok(resolved) =>
      let resolvedSource = switch resolved.original {
      | Candidate.Command(command) => Error.Establish.FromCommandLookup(command)
      | Candidate.Resource(_) => source
      }
      await makeResolved(resolved, resolvedSource, ~onProbeFlow, ~cwd)
    | Error(commandError) =>
      switch candidate {
      | Candidate.Command(command) => Error(Error.Establish.fromCommandError(command, commandError))
      | Candidate.Resource(_) =>
        raise(Failure("Connection__Candidate.resolve returned Error for Resource candidate"))
      }
    }
  }

  // Make a connection by interpreting each entry as a command or a path.
  let fromPathsOrCommands = async (
    platformDeps: Platform.t,
    entries: array<(string, Error.Establish.pathSource)>,
    ~onProbeFlow: Log.Connection.ProbeFlow.t => unit=_ => (),
    ~onEstablishFlow: Log.Connection.EstablishFlow.t => unit=_ => (),
    ~cwd=NodeJs.Process.cwd(NodeJs.Process.process),
  ): result<t, Error.Establish.t> => {
    let tasks = entries->Array.map(((raw, source)) => {
      let candidate = Candidate.make(raw)
      () => {
        onEstablishFlow(Log.Connection.EstablishFlow.CandidateAttempted(raw, source))
        tryCandidate(platformDeps, candidate, source, ~onProbeFlow, ~cwd)
      }
    })

    switch await tryUntilSuccess(tasks) {
    | Ok(connection) => Ok(connection)
    | Error(errors) => Error(Error.Establish.mergeMany(errors))
    }
  }

  // Try to download ALS and create connection directly, with the following steps:
  // 1. Check platform support
  // 2. Check download policy
  // 3. Check if already downloaded or download latest ALS
  // 4. Create connection directly from downloaded raw path
  // Returns Ok(connection) on success, or Error with failure details
  let fromDownloads = async (
    platformDeps: Platform.t,
    memento: Memento.t,
    globalStorageUri: VSCode.Uri.t,
    ~onEstablishFlow: Log.Connection.EstablishFlow.t => unit=_ => (),
    ~cwd=NodeJs.Process.cwd(NodeJs.Process.process),
  ): result<t, Error.Establish.t> => {
    module PlatformOps = unpack(platformDeps)
    let failDownloadFallback = (error: Error.Establish.t) => {
      onEstablishFlow(Log.Connection.EstablishFlow.DownloadFallbackFailed(error))
      Error(error)
    }

    // A desktop host without a native ALS still gets the WASM ALS:
    // `Web` selects the WASM assets, `noNativeHost` keeps the rest desktop-like
    let (platform, noNativeHost) = switch await PlatformOps.determinePlatform() {
    | Ok(platform) => (platform, None)
    | Error(host) => (Connection__Download__Platform.Web, Some(host))
    }
    let isWeb = Option.isNone(noNativeHost) && platform == Connection__Download__Platform.Web
    {
      // On web, always download (no alternatives exist)
      // On desktop, respect user's config
      let policy = if isWeb {
        Config.Connection.DownloadPolicy.Yes
      } else {
        switch Config.Connection.DownloadPolicy.get() {
        | Undecided => await PlatformOps.askUserAboutDownloadPolicy()
        | policy => policy
        }
      }

      Util.log("[ debug ] fromDownloads: policy = " ++ Config.Connection.DownloadPolicy.toString(policy), "")

      switch policy {
      | Config.Connection.DownloadPolicy.Undecided =>
        // User cancelled, treat as No
        await Config.Connection.DownloadPolicy.set(No)
        failDownloadFallback(
          Error.Establish.fromDownloadError(Connection__Download__Error.OptedNotToDownload),
        )
      | No =>
        // User opted not to download, set policy and return error
        await Config.Connection.DownloadPolicy.set(No)
        failDownloadFallback(
          Error.Establish.fromDownloadError(Connection__Download__Error.OptedNotToDownload),
        )
      | Yes =>
        await Config.Connection.DownloadPolicy.set(Yes)
        // Use the selected channel from memento, defaulting to DevALS.
        // Stale memento values are clamped to DevALS.
        let channel = if isWeb {
          Connection__Download__Channel.DevALS
        } else {
          switch Memento.SelectedChannel.get(memento) {
          | Some(s) =>
            Connection__Download__Channel.fromString(s)->Option.getOr(
              Connection__Download__Channel.DevALS,
            )
          | None => Connection__Download__Channel.DevALS
          }
        }
        onEstablishFlow(
          Log.Connection.EstablishFlow.DownloadFallbackStarted(
            channel,
            Connection__Download__DownloadArtifact.Platform.fromDownloadPlatform(platform),
          ),
        )
        // Fresh GitHub downloads can fall back to a WASM asset from the same resolved release.
        // Cached managed downloads use their managed path metadata instead of the selected channel.
        let wasmFallbackSource: ref<option<Connection__Download__Source.t>> = ref(None)
        let rememberWasmFallbackFromSource = source =>
          switch source {
          | Connection__Download__Source.FromGitHub(sourceChannel, descriptor) =>
            let nativeAgdaVersion =
              Connection__Download__DownloadArtifact.parseName(descriptor.asset.name)
              ->Option.map(a => a.agdaVersion)
            wasmFallbackSource :=
              Connection__Download__Assets.wasm(descriptor.release)
              ->Array.find(asset =>
                switch (nativeAgdaVersion, Connection__Download__DownloadArtifact.parseName(asset.name)) {
                | (Some(nv), Some(wa)) => nv == wa.agdaVersion
                | _ => false
                }
              )
              ->Option.map(asset =>
                Connection__Download__Source.FromGitHub(sourceChannel, {
                  Connection__Download__GitHub.DownloadDescriptor.asset: asset,
                  release: descriptor.release,
                  saveAsFileName: descriptor.saveAsFileName,
                })
              )
          | Connection__Download__Source.FromURL(_, _, _) => ()
          }
        // Ok(None) when there is no WASM to fall back to,
        // Error(WasmLoaderNotInstalled) when the loader to run it is not ready,
        // Error when its download fails
        let tryWasmFallback = async (~path, ~source) =>
          switch source {
          | Error.Establish.FromManagedDownload =>
            switch await Connection__Download__ManagedStorage.findWasmForManagedPath(
              globalStorageUri,
              path,
            ) {
            | None => Ok(None)
            | Some(wasmPath) =>
              if await PlatformOps.ensureWasmLoader() {
                Ok(Some(wasmPath))
              } else {
                Error(Connection__Download__Error.WasmLoaderNotInstalled)
              }
            }
          | _ =>
            switch wasmFallbackSource.contents {
            | None => Ok(None)
            | Some(wasmSource) =>
              if await PlatformOps.ensureWasmLoader() {
                switch await PlatformOps.download(globalStorageUri, wasmSource) {
                | Ok(path) => Ok(Some(path))
                | Error(error) => Error(error)
                }
              } else {
                Error(Connection__Download__Error.WasmLoaderNotInstalled)
              }
            }
          }
        // after a failed native download, the WASM download, or why there is none;
        // without the WASM loader, the native download's error stands
        let fallBackToWasm = async downloadError =>
          switch await tryWasmFallback(~path="", ~source=Error.Establish.FromDownload(channel)) {
          | Ok(Some(path)) => Ok(path)
          | Ok(None) => Error(Connection__Download__Error.NoWasmFallback(downloadError))
          | Error(Connection__Download__Error.WasmLoaderNotInstalled) => Error(downloadError)
          | Error(wasmError) => Error(wasmError)
          }
        let tryDownloadSource = async downloadSource =>
          if (
            Connection__Download__Source.isWasm(downloadSource) &&
            !(await PlatformOps.ensureWasmLoader())
          ) {
            Error(Connection__Download__Error.WasmLoaderNotInstalled)
          } else {
            switch await PlatformOps.download(globalStorageUri, downloadSource) {
            | Ok(path) => Ok(path)
            | Error(error) =>
              // For native downloads on any channel, retry once with WASM.
              // This gives desktop a graceful fallback when native artifacts fail.
              if Connection__Download__Source.isWasm(downloadSource) {
                Error(error)
              } else {
                await fallBackToWasm(error)
              }
            }
          }
        // Get the downloaded path, download if not already done
        let downloadResult = switch await PlatformOps.alreadyDownloaded(globalStorageUri) {
        | Some(path) =>
          Util.log("[ debug ] fromDownloads: alreadyDownloaded = Some", path)
          if path->String.endsWith(".wasm") && !(await PlatformOps.ensureWasmLoader()) {
            Error(Error.Establish.fromDownloadError(Connection__Download__Error.WasmLoaderNotInstalled))
          } else {
            Ok((path, Error.Establish.FromManagedDownload))
          }
        | None =>
          Util.log("[ debug ] fromDownloads: alreadyDownloaded = None", "")
          switch await PlatformOps.resolveDownloadChannel(channel, true)(
            memento,
            globalStorageUri,
            platform,
          ) {
          | Error(resolveError) =>
            // a host without a native ALS and no WASM build reports why it has no native ALS
            Error(
              Error.Establish.fromDownloadError(
                switch (noNativeHost, resolveError) {
                | (Some(host), Connection__Download__Error.NoMatchingAsset(_, Web)) =>
                  Connection__Download__Error.PlatformNotSupported(host)
                | _ => resolveError
                },
              ),
            )
          | Ok(Connection__Download__Source.FromGitHub(_, _) as source) =>
            rememberWasmFallbackFromSource(source)
            switch await tryDownloadSource(source) {
            | Error(error) => Error(Error.Establish.fromDownloadError(error))
            | Ok(path) => Ok((path, Error.Establish.FromDownload(channel)))
            }
          | Ok(Connection__Download__Source.FromURL(_, _, _) as source) =>
            switch await tryDownloadSource(source) {
            | Error(error) => Error(Error.Establish.fromDownloadError(error))
            | Ok(path) => Ok((path, Error.Establish.FromDownload(channel)))
            }
          }
        }

        switch downloadResult {
        | Ok((path, source)) =>
          switch await make(path, source, ~cwd) {
          | Ok(connection) => Ok(connection)
          | Error(nativeError) =>
            // Native path failed to connect — try WASM fallback on desktop
            if !(path->String.endsWith(".wasm")) {
              switch await tryWasmFallback(~path, ~source) {
              | Ok(Some(wasmPath)) =>
                switch await make(wasmPath, source, ~cwd) {
                | Ok(connection) => Ok(connection)
                | Error(wasmError) =>
                  failDownloadFallback(
                    Error.Establish.merge(
                      {...nativeError, download: Succeeded},
                      {...wasmError, download: Succeeded},
                    ),
                  )
                }
              | Ok(None) | Error(_) =>
                failDownloadFallback({...nativeError, download: Succeeded})
              }
            } else {
              failDownloadFallback({...nativeError, download: Succeeded})
            }
          }
        | Error(error) => failDownloadFallback(error)
        }
      }
    }
  }

  // Make a connection to Agda or ALS by trying:
  //  0. The previously selected path (if any)
  //  1. Each remaining path from user config in reverse order (last entry = highest priority)
  //  2. Download fallback
  //
  // Config modification: download fallback prepends the downloaded path (lowest priority).
  // PreferredCandidate is never modified here — only explicit user actions may set it.

  let makeWithFallback = async (
    platformDeps: Platform.t,
    memento: Memento.t,
    globalStorageUri: VSCode.Uri.t,
    paths: array<string>,
    logChannel: Chan.t<Log.t>,
    ~cwd=NodeJs.Process.cwd(NodeJs.Process.process),
  ): result<t, Error.t> => {
    let logConnection = connection => {
      let establishKind = switch connection {
      | Agda(_, _, _) => Log.Connection.EstablishFlow.Agda
      | ALS(_, _, _) => Log.Connection.EstablishFlow.ALS
      | ALSWASM(_, _, _, _) => Log.Connection.EstablishFlow.ALSWASM
      }
      logChannel->Chan.emit(
        Log.Connection(
          Log.Connection.EstablishFlow(
            Log.Connection.EstablishFlow.ConnectionCreated(getPath(connection), establishKind),
          ),
        ),
      )
      switch connection {
      | Agda(_, path, version) =>
        logChannel->Chan.emit(Log.Connection(ConnectedToAgda(path, version)))
      | ALS(_, path, {alsVersion: Some(v), agdaVersion}) =>
        logChannel->Chan.emit(Log.Connection(ConnectedToALS(path, Some(v, agdaVersion))))
      | ALS(_, path, {alsVersion: None}) =>
        logChannel->Chan.emit(Log.Connection(ConnectedToALS(path, None)))
      | ALSWASM(_, _, path, {alsVersion: Some(v), agdaVersion}) =>
        logChannel->Chan.emit(Log.Connection(ConnectedToALS(path, Some(v, agdaVersion))))
      | ALSWASM(_, _, path, {alsVersion: None}) =>
        logChannel->Chan.emit(Log.Connection(ConnectedToALS(path, None)))
      }
    }

    let preferredCandidate = Memento.PreferredCandidate.get(memento)
    let onEstablishFlow = event =>
      logChannel->Chan.emit(Log.Connection(Log.Connection.EstablishFlow(event)))
    let onProbeFlow = event =>
      logChannel->Chan.emit(Log.Connection(Log.Connection.ProbeFlow(event)))

    // Step 0: preferred candidate, if present.
    let preferredEntries = switch preferredCandidate {
    | Some(path) => [(path, Error.Establish.FromConfig)]
    | None => []
    }

    // Step 1: remaining config entries in reverse order (last entry = highest priority).
    let remainingPaths = switch preferredCandidate {
    | Some(preferredPath) => paths->Array.filter(path => path !== preferredPath)
    | None => paths
    }
    let pathsWithSource =
      remainingPaths
      ->Array.toReversed
      ->Array.map(path => (path, Error.Establish.FromConfig))
    let configCandidateCount = Array.length(preferredEntries) + Array.length(pathsWithSource)
    onEstablishFlow(Log.Connection.EstablishFlow.ConfigCandidatesPlanned(configCandidateCount))

    // Try step 0 (preferred candidate) -> step 1 (config paths) -> download fallback.
    // Command probes are not part of the resolution chain.
    switch await fromPathsOrCommands(
      platformDeps,
      preferredEntries,
      ~onEstablishFlow,
      ~onProbeFlow,
      ~cwd,
    ) {
    | Ok(connection) =>
      logConnection(connection)
      Ok(connection)
    | Error(step0Error) =>
      switch await fromPathsOrCommands(
        platformDeps,
        pathsWithSource,
        ~onEstablishFlow,
        ~onProbeFlow,
        ~cwd,
      ) {
      | Ok(connection) =>
        logConnection(connection)
        Ok(connection)
      | Error(step1Error) =>
        onEstablishFlow(Log.Connection.EstablishFlow.ConfigCandidatesFailed)
        let pathErrors = Error.Establish.mergeMany([step0Error, step1Error])
      switch await fromDownloads(
        platformDeps,
        memento,
        globalStorageUri,
        ~onEstablishFlow,
        ~cwd,
      ) {
      | Ok(connection) =>
        logConnection(connection)
        // Automatic fallback: prepend (lowest priority), do NOT set PreferredCandidate
        let downloadedPath = getPath(connection)
        if !(paths->Array.includes(downloadedPath)) {
          await Config.Connection.setAgdaPaths(
            logChannel,
            Array.concat([downloadedPath], paths),
          )
        }
        Ok(connection)
      | Error(downloadError) =>
        onEstablishFlow(Log.Connection.EstablishFlow.ConnectionEstablishFailed)
        Error(Establish(Error.Establish.mergeMany([pathErrors, downloadError])))
      }
      }
    }
  }

  let sendRequest = async (connection, document, request, handler, onDrop) => {
    // encode the Request to some string (native paths)
    let encodeRequest = (document, version) => {
      let filepath = document->VSCode.TextDocument.fileName->Parser.filepath
      let highlightingMethod = Config.Highlighting.getHighlightingMethod()
      let backend = Config.getBackend()
      Request.encode(document, version, filepath, backend, highlightingMethod, request)
    }

    // encode the Request for WASM: map VS Code URI to WASI /workspace path
    let encodeRequestForWASM = (wasmLoader: WASMLoader.t, document, version) => {
      let highlightingMethod = Config.Highlighting.getHighlightingMethod()
      let backend = Config.getBackend()

      // Use the loader-provided URI converters to map code URIs to protocol URIs
      let codeUri = document->VSCode.TextDocument.uri
      let converters = wasmLoader.createUriConverters()
      // code2Protocol returns a string like "file:///workspace/..."
      let protoUri: string = %raw("function(conv, uri){ return conv.code2Protocol(uri); }")(
        converters,
        codeUri,
      )
      // Extract a POSIX path from the file URI (e.g. /workspace/..), fallback to the original if parsing fails
      let filepath: string = try {
        VSCode.Uri.parse(protoUri)->VSCode.Uri.path
      } catch {
      | Exn.Error(_) => protoUri
      }

      let workspaceFolders = VSCode.Workspace.workspaceFolders->Option.getOr([])

      // Ensure WASM-visible files live under /workspace. For URIs that map to
      // "/workspace<something>" we insert the missing slash so WASI resolves it.
      let filepath = {
        let prefix = if Array.length(workspaceFolders) === 1 { "/workspace" } else { "/workspaces" }
        if filepath->String.startsWith(prefix) {
          let rest = filepath->String.sliceToEnd(~start=String.length(prefix))
          if rest == "" || filepath->String.startsWith(prefix ++ "/") {
            filepath
          } else {
            prefix ++ "/" ++ rest
          }
        } else {
          filepath
        }
      }

      Request.encode(document, version, filepath, backend, highlightingMethod, request)
    }

    switch connection {
    | ALS(conn, _path, _versionInfo) =>
      switch await ALS.sendRequest(conn, encodeRequest(document, conn.agdaVersion), handler, onDrop) {
      | Error(error) =>
        // stop the connection on error
        let _ = await destroy(Some(connection), Chan.make())
        Error(Error.CommWithALS(error))
      | Ok() => Ok()
      }
    | Agda(conn, _path, version) =>
      switch await Agda.sendRequest(conn, encodeRequest(document, version), handler) {
      | Error(error) =>
        // stop the connection on error
        let _ = await destroy(Some(connection), Chan.make())
        Error(Error.CommWithAgda(error))
      | Ok() => Ok()
      }
    | ALSWASM(conn, wasmLoader, _path, _version) =>
      // Use the same ALS.sendRequest pattern as regular ALS connections
      let payload = encodeRequestForWASM(wasmLoader, document, conn.agdaVersion)
      switch await ALS.sendRequest(conn, payload, handler, onDrop) {
      | Error(error) =>
        // stop the connection on error
        let _ = await destroy(Some(connection), Chan.make())
        Error(Error.CommWithALS(error))
      | Ok() => Ok()
      }
    }
  }

  type abortOutcome = Sent | Idle | Unsupported

  let abort = (connection, filepath) =>
    switch connection {
    | Agda(conn, _path, _version) =>
      Agda.abort(conn, Request.encodeAbort(filepath)) ? Sent : Idle
    | ALS(conn, _path, _versionInfo) =>
      ALS.abort(conn, Request.encodeAbort(filepath)) ? Sent : Idle
    // it is not known whether an abort can interrupt a running command there
    | ALSWASM(_) => Unsupported
    }
}

include Module
