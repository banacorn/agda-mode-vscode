// WASM Loader bindings for the qbane.als-wasm-loader extension

open VSCode

// Core WASM types
type wasmAPILoader
type wasmAPI
type memoryFileSystem
type agdaLanguageServerFactory
type uriConverters

// Type for presetupCallback
type presetupCallbackArgs = {
  memfsTempDir: memoryFileSystem,
  memfsHome: memoryFileSystem,
}
type presetupCallback = presetupCallbackArgs => promise<unit>

type installedLibrariesDesc = {
  base: string,
  prefix: string,
  paths: array<string>,
}

type configuredLibraryEntry = {
  paths: array<string>,
}

type librarySetup = Managed(array<string>) | StdlibFallback

// Setup result type
type t = {
  factory: agdaLanguageServerFactory,
  wasm: wasmAPI,
  memfsAgdaDataDir: memoryFileSystem,
  createUriConverters: unit => uriConverters,
  presetupCallback: presetupCallback,
}

// External bindings
@send external load: wasmAPILoader => wasmAPI = "load"
@send external createMemoryFileSystem: wasmAPI => promise<memoryFileSystem> = "createMemoryFileSystem"
@send external bytes: Fetch.Response.t => promise<Uint8Array.t> = "bytes"
@send external createDirectory: (memoryFileSystem, string) => unit = "createDirectory"

let isDesktop = %raw("Vscode.env.uiKind === Vscode.UIKind.Desktop")
let memfsAgdaDataDirCache = ref(None)
let clearMemfsAgdaDataDirCacheForTests = () => memfsAgdaDataDirCache.contents = None

let createFile: (memoryFileSystem, string, 'a) => unit = %raw(`
  function(memfs, path, options) {
    memfs.createFile(path, options);
  }
`)

let createFactory = %raw(`function(constructor, wasm, mod) { return new constructor(wasm, mod); }`)

// Download Agda standard library for web/WASM
let downloadStdlib = async () => {
  try {
    let response = await Fetch.fetch(
      "https://raw.githubusercontent.com/banacorn/agda-library-proxy/master/agda-stdlib-2.3.zip",
      isDesktop ? {
        method: #GET,
        headers: Fetch.Headers.make(Fetch.Headers.Init.object({"User-Agent": "agda-mode-vscode"})),
      } :
      // Cannot send additional headers because GitHub responds 403 to the CORS preflight request
      {},
    )
    if Fetch.Response.ok(response) {
      Ok(await bytes(response))
    } else {
      Exn.raiseError("invalid status code " ++ response->Fetch.Response.status->Belt.Int.toString)
    }
  } catch {
  | Exn.Error(err) => Error(("Error fetching archive.", err))
  }
}

let libsDescToLines = (desc: installedLibrariesDesc) =>
  desc.paths->Array.map(path => desc.base ++ "/" ++ path)

let configEntriesToLines = (entries: array<configuredLibraryEntry>): array<string> =>
  entries->Array.flatMap(ent => ent.paths)

let resolveLibrarySetup = async (listInstalledLibraries, listConfiguredLibraries) => {
  let installed = await listInstalledLibraries->Option.mapOr(Promise.resolve([]), async fn => libsDescToLines(await fn()))
  let configured = await listConfiguredLibraries->Option.mapOr(Promise.resolve([]), async fn => configEntriesToLines(await fn()))
  let combined = installed->Array.concat(configured)
  if combined->Array.length == 0 {
    StdlibFallback
  } else {
    Managed(combined)
  }
}

let makeWithStdlibDownloader = async (extension, raw: Uint8Array.t, downloadStdlib) => {
  let exports = VSCode.Extension.exports(extension)
  let agdaLanguageServerFactory: agdaLanguageServerFactory = exports["AgdaLanguageServerFactory"]
  let wasmAPILoader: wasmAPILoader = exports["WasmAPILoader"]
  let createUriConverters = exports["createUriConverters"]
  let memfsUnzip: (memoryFileSystem, Uint8Array.t) => promise<memoryFileSystem> = exports["memfsUnzip"]
  let listInstalledLibraries: option<unit => promise<installedLibrariesDesc>> = exports["listInstalledLibraries"]
  let listConfiguredLibraries: option<unit => promise<array<configuredLibraryEntry>>> = exports["listConfiguredLibraries"]
  let getDefaultLibraryNames: option<unit => Nullable.t<array<string>>> = exports["getDefaultLibraryNames"]

  let wasm = wasmAPILoader->load
  let mod = await WebAssembly.compile(raw)
  let factory = createFactory(agdaLanguageServerFactory, wasm, mod)

  let librarySetup = await resolveLibrarySetup(listInstalledLibraries, listConfiguredLibraries)

  let (memfsAgdaDataDir, stdlibSetupResult) = switch librarySetup {
  | Managed(_) =>
    switch memfsAgdaDataDirCache.contents {
    | Some(cached) => (cached, Ok())
    | None =>
      let memfsAgdaDataDir = await wasm->createMemoryFileSystem
      memfsAgdaDataDirCache.contents = Some(memfsAgdaDataDir)
      (memfsAgdaDataDir, Ok())
    }
  | StdlibFallback =>
    let memfsAgdaDataDir = await wasm->createMemoryFileSystem
    let stdlibSetupResult = switch await downloadStdlib() {
    | Error(err) => Error(err)
    | Ok(zipData) =>
      try {
        let _ = await memfsUnzip(memfsAgdaDataDir, zipData)
        // NOTE: Do not save cache in this path;
        // older ALS WASM Loader will stuck on setup process with unknown reason.
        Ok()
      } catch {
      | Exn.Error(err) => Error(("Error unzipping downloaded archive.", err))
      }
    }
    (memfsAgdaDataDir, stdlibSetupResult)
  }

  let libsContent: string = switch librarySetup {
  | Managed(desc) => desc->Array.map(p => p ++ "\n")->Array.join("")
  // For older ALS WASM loaders, or newer loaders without installed libraries,
  // provide the stdlib-2.3 entry from `downloadStdlib`.
  | StdlibFallback => "/opt/agda/agda-stdlib-2.3/standard-library.agda-lib\n"
  }

  let maybeDefaultsContent = switch (librarySetup, getDefaultLibraryNames) {
  // if using the stdlib fallback, set the only default library to stdlib
  | (StdlibFallback, _)    => None
  // if the API is not available, fallback to empty
  | (Managed(_), None)     => Some([])
  // otherwise respect the settings, even if the value is null
  | (Managed(_), Some(fn)) => fn()->Nullable.mapOr(Some([]), x => Some(x))
  }
  let defaultsContent = maybeDefaultsContent
    ->Option.mapOr("standard-library\n", ps => ps->Array.map(p => p ++ "\n")->Array.join(""))

  // Setup libraries file in memfsHome pointing to stdlib
  let presetupCallback = async ({memfsTempDir: _, memfsHome}) => {
    let doCreateFile: (string, string) => unit = %raw(`
      (memfsHome, createFile) => (path, content) =>
        createFile(memfsHome, path, new TextEncoder().encode(content))
    `)(memfsHome, createFile)

    let memfsSetupResult = switch stdlibSetupResult {
    | Error(err) => Error(err)
    | Ok() =>
      try {
        createDirectory(memfsHome, ".config")
        createDirectory(memfsHome, ".config/agda")

        doCreateFile(".config/agda/libraries", libsContent)
        doCreateFile(".config/agda/defaults", defaultsContent)
        Ok()
      } catch {
      | Exn.Error(err) => Error(("Error extract unzipped content to memfs.", err))
      }
    }

    switch memfsSetupResult {
    | Ok() => ()
    | Error((desc, exn)) => {
      let exnMsg = exn->Exn.message->Option.getOr("N/A")
      let _ = Window.showWarningMessage(
        "Failed to download Agda standard library. " ++ desc ++ " Will continue without stdlib: " ++ exnMsg,
        [])
      ()
    }
    }
  }

  {factory, wasm, memfsAgdaDataDir, createUriConverters, presetupCallback}
}

let make = (extension, raw: Uint8Array.t) =>
  makeWithStdlibDownloader(extension, raw, downloadStdlib)

// Installing the loader extension, which agda-mode does not depend on
let extensionId = "qbane.als-wasm-loader"

let isInstalled = () => Extensions.getExtension(extensionId)->Option.isSome

@module("vscode") @scope("commands")
external executeCommand2: (string, 'arg0, 'arg1) => promise<'a> = "executeCommand"

// Resolves once the loader is visible to this extension host, or with false after `timeout` ms
let waitUntilInstalled = async (~timeout) =>
  if isInstalled() {
    true
  } else {
    let (promise, resolve, _) = Util.Promise_.pending()
    let listener = Extensions.onDidChange(() => isInstalled() ? resolve(true) : ())
    let timer = setTimeout(() => resolve(isInstalled()), timeout)
    let installed = await promise
    listener->Disposable.dispose->ignore
    clearTimeout(timer)
    installed
  }

// Whether the loader is ready, offering to install (or enable) it first when it is not.
// VS Code shows its own "Install Extension" dialog because of `justification`.
let ensureInstalled = async () =>
  if isInstalled() {
    true
  } else {
    switch await executeCommand2(
      "workbench.extensions.installExtension",
      extensionId,
      {
        "justification": "The WASM build of the Agda Language Server runs in the ALS WASM Loader extension.",
        "enable": true,
      },
    ) {
    | exception _ => false // cancelled, or the installation failed
    | _ => await waitUntilInstalled(~timeout=10000)
    }
  }
