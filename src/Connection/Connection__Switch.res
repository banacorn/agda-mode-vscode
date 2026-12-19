module Candidate = Connection__Candidate
module ResolvedMetadata = Memento.ResolvedMetadata
module Core = Connection__Core

module SwitchVersionManager = {
  type t = {
    memento: Memento.t,
    globalStorageUri: VSCode.Uri.t,
    logChannel: Chan.t<Log.t>,
  }

  let inferCandidateKind = (raw: string) => {
    let (baseName, parentDirName, releaseDirName, isUnderManagedReleases) = switch Candidate.make(
      raw,
    ) {
    | Candidate.Command(command) => (command->String.toLowerCase, None, None, false)
    | Candidate.Resource(uri) =>
      let path = VSCode.Uri.path(uri)
      let parentPath = path->NodeJs.Path.dirname
      let releasePath = parentPath->NodeJs.Path.dirname
      let releasesPath = releasePath->NodeJs.Path.dirname
      (
        path->NodeJs.Path.basename->String.toLowerCase,
        Some(parentPath->NodeJs.Path.basename),
        Some(releasePath->NodeJs.Path.basename),
        releasesPath->NodeJs.Path.basename == "releases",
      )
    }
    let isWasm = baseName->String.endsWith(".wasm")
    let cleanName =
      baseName
      ->String.replace(".exe", "")
      ->String.replace(".cmd", "")
      ->String.replace(".bat", "")
      ->String.replace(".wasm", "")

    if cleanName == "agda" || cleanName->String.startsWith("agda-") {
      ResolvedMetadata.Agda(None)
    } else if cleanName == "als" || cleanName->String.startsWith("als-") {
      switch parentDirName {
      | Some(dirName) =>
        switch Connection__Download__DownloadArtifact.parseName(dirName) {
        | Some(artifact) =>
          switch releaseDirName {
          | Some(releaseDirName)
              if isUnderManagedReleases && releaseDirName != artifact.releaseTag =>
            ResolvedMetadata.Unknown
          | _ =>
            ResolvedMetadata.ALS(
              isWasm ? WASM : Native,
              Some((artifact.releaseTag, artifact.agdaVersion, None)),
            )
          }
        | None =>
          isUnderManagedReleases
            ? ResolvedMetadata.Unknown
            : ResolvedMetadata.ALS(isWasm ? WASM : Native, None)
        }
      | _ => ResolvedMetadata.ALS(isWasm ? WASM : Native, None)
      }
    } else {
      ResolvedMetadata.Unknown
    }
  }

  let make = (state: State.t): t => {
    memento: state.memento,
    globalStorageUri: state.globalStorageUri,
    logChannel: state.channels.log,
  }

  let getItemData = async (
    self: t,
    downloadItems: array<Connection__Download__Availability.availableDownload>,
    ~downloadHeader: string="Download (Development)",
    ~platformDeps: option<Platform.t>=None,
  ): array<Connection__UI__ItemData.t> => {
    let storedPath = Memento.PreferredCandidate.get(self.memento)

    let pickedPath = switch storedPath {
    | Some(path) => Some(path)
    | None =>
      switch Registry__Connection.status.contents {
      | Active(resource) => Some(Core.getPath(resource.connection))
      | _ => None
      }
    }

    let detailForCandidate = async (path: string, candidate: Candidate.t): string =>
      switch (candidate, platformDeps) {
      | (Candidate.Command(command), Some(platformDeps)) =>
        module PlatformOps = unpack(platformDeps)
        switch await Candidate.resolve(PlatformOps.findCommand, candidate) {
        | Ok(resolved) =>
          let resolvedPath =
            if VSCode.Uri.scheme(resolved.resource) == "file" {
              VSCode.Uri.fsPath(resolved.resource)
            } else {
              VSCode.Uri.toString(resolved.resource)
            }
          command ++ " (" ++ resolvedPath ++ ")"
        | Error(_) => command
        }
      | (Candidate.Command(command), None) => command
      | (Candidate.Resource(_), _) => path
      }

    let candidateEntries =
      await Promise.all(
        Config.Connection.getAgdaPaths()
        ->Array.toReversed
        ->Array.map(async path => {
          let candidate = Candidate.make(path)
          let detail = await detailForCandidate(path, candidate)
          let resolvedMetadata = switch (candidate, platformDeps) {
          | (Candidate.Resource(uri), _) =>
            let resolved: Candidate.Resolved.t = {original: candidate, resource: uri}
            Memento.ResolvedMetadata.get(self.memento, resolved)
          | (Candidate.Command(_), Some(platformDeps)) =>
            module PlatformOps = unpack(platformDeps)
            switch await Candidate.resolve(PlatformOps.findCommand, candidate) {
            | Ok(resolved) => Memento.ResolvedMetadata.get(self.memento, resolved)
            | Error(_) => None
            }
          | (Candidate.Command(_), None) => None
          }
          let entry = switch resolvedMetadata {
          | Some(entry) => entry
          | None => {
              kind: inferCandidateKind(path),
              timestamp: Date.make(),
              error: None,
            }
          }
          (path, detail, entry)
        }),
      )

    Connection__UI__ItemData.entriesToItemData(
      candidateEntries,
      pickedPath,
      downloadItems,
      ~downloadHeader,
    )
  }

  let probeVersions = async (self: t, platformDeps: Platform.t): bool => {
    let pathsToProbe = Config.Connection.getAgdaPaths()

    if Array.length(pathsToProbe) == 0 {
      false
    } else {
      module PlatformOps = unpack(platformDeps)
      let onProbeFlow = event =>
        self.logChannel->Chan.emit(Log.Connection(Log.Connection.ProbeFlow(event)))
      let probePromises = pathsToProbe->Array.map(async path => {
        let candidate = Candidate.make(path)
        switch await Core.probeCandidate(platformDeps, candidate, ~onProbeFlow) {
        | Ok((resolved, IsAgda(agdaVersion))) =>
          await Memento.ResolvedMetadata.setKind(
            self.memento,
            resolved,
            Agda(Some(agdaVersion)),
          )
          Some(path)
        | Ok((resolved, IsALS(alsVersion, agdaVersion, lspOptions))) =>
          await Memento.ResolvedMetadata.setKind(
            self.memento,
            resolved,
            ALS(Native, Some((alsVersion, agdaVersion, lspOptions))),
          )
          Some(path)
        | Ok((resolved, IsALSWASM(_))) =>
          let kind = switch Memento.ResolvedMetadata.get(self.memento, resolved) {
          | Some({kind: ResolvedMetadata.ALS(WASM, Some(versionInfo))}) =>
            ResolvedMetadata.ALS(WASM, Some(versionInfo))
          | _ =>
            switch inferCandidateKind(path) {
            | ResolvedMetadata.ALS(WASM, Some(versionInfo)) =>
              ResolvedMetadata.ALS(WASM, Some(versionInfo))
            | _ => ResolvedMetadata.ALS(WASM, None)
            }
          }
          await Memento.ResolvedMetadata.setKind(self.memento, resolved, kind)
          Some(path)
        | Error(error) =>
          let (_, errorBody) = Connection__Error.toString(Establish(error))
          switch await Candidate.resolve(PlatformOps.findCommand, candidate) {
          | Ok(resolved) =>
            await Memento.ResolvedMetadata.setError(self.memento, resolved, errorBody)
          | Error(_) => ()
          }
          Some(path)
        }
      })

      let updateResults = await Promise.all(probePromises)
      let updatedPaths = updateResults->Array.filterMap(x => x)

      Array.length(updatedPaths) > 0
    }
  }
}

let deleteDownloads = async (
  ~runDelete: VSCode.Uri.t => promise<Connection__Download__Delete.t>=Connection__Download__Delete.run,
  state: State.t,
) => {
  let result = await runDelete(state.globalStorageUri)
  let metadataDirectoriesToClear = result.cleanedDirectories
  let releaseCachesToClear = [
    ("agda", "agda-language-server"),
    ("banacorn", "agda-language-server"),
  ]
  let currentPaths = Config.Connection.getAgdaPaths()
  Util.log("[ debug ] delete downloads: current connection.paths", currentPaths->Array.join(" | "))
  let pathsToRemove =
    currentPaths->Array.filter(candidate => {
      let matchedDirectory = result.cleanedDirectories->Array.reduce(None, (found, dirUri) =>
        switch found {
        | Some(_) => found
        | None =>
          if Connection__Candidate.isUnderDirectory(Connection__Candidate.make(candidate), dirUri) {
            Some(dirUri)
          } else {
            None
          }
        }
      )
      switch matchedDirectory {
      | Some(dirUri) =>
        Util.log(
          "[ debug ] delete downloads: removing connection.path candidate",
          candidate ++ " under " ++ VSCode.Uri.toString(dirUri),
        )
        true
      | None =>
        Util.log("[ debug ] delete downloads: preserving connection.path candidate", candidate)
        false
      }
    })
  Util.log(
    "[ debug ] delete downloads: paths to remove",
    pathsToRemove->Array.join(" | "),
  )
  let filteredPaths =
    Config.Connection.getAgdaPaths()->Array.filter(
      candidate => !(pathsToRemove->Array.some(pathToRemove => pathToRemove == candidate)),
    )

  await Config.Connection.setAgdaPaths(state.channels.log, filteredPaths)
  await Memento.ResolvedMetadata.clearUnderDirectories(
    state.memento,
    metadataDirectoriesToClear,
  )
  let _ =
    await Promise.all(
      releaseCachesToClear->Array.map(((owner, repo)) =>
        Memento.ALSReleaseCache.clear(state.memento, owner, repo)
      ),
    )
  result
}

// Connection switching logic
let switchAgdaVersion = async (state: State.t, selectedPath: string) => {
  let resolvedFromConnectionPath = (path: string): Connection__Candidate.Resolved.t => ({
    original: Candidate.make(selectedPath),
    resource: switch Connection__URI.parse(path) {
    | FileURI(_, uri) => uri
    },
  })

  await State__View.Panel.displayConnectionStatus(state, None)
  await State__View.Panel.display(
    state,
    AgdaModeVscode.View.Header.Plain("Switching connection..."),
    [],
  )

  let onProbeFlow = event =>
    state.channels.log->Chan.emit(Log.Connection(Log.Connection.ProbeFlow(event)))
  let onEstablishFlow = event =>
    state.channels.log->Chan.emit(Log.Connection(Log.Connection.EstablishFlow(event)))
  let onSwitchUIFlow = event =>
    state.channels.log->Chan.emit(Log.Connection(Log.Connection.SwitchUIFlow(event)))
  let establishKind = connection =>
    switch connection {
    | Core.Agda(_, _, _) => Log.Connection.EstablishFlow.Agda
    | Core.ALS(_, _, _) => Log.Connection.EstablishFlow.ALS
    | Core.ALSWASM(_, _, _, _) => Log.Connection.EstablishFlow.ALSWASM
    }

  onSwitchUIFlow(Log.Connection.SwitchUIFlow.SwitchRequested(selectedPath))

  switch await Core.fromPathsOrCommands(
    state.platformDeps,
    [(selectedPath, Core.Error.Establish.FromConfig)],
    ~onProbeFlow,
    ~onEstablishFlow,
    ~cwd=Core.workingDirectoryForDocument(state.document),
  ) {
  | Ok(conn) =>
    try {
      Util.log("[ debug ] switchAgdaVersion: connection succeeded", Core.toString(conn))
      // before closing the old Agda: a command waiting for it to close connects right after
      await Memento.PreferredCandidate.set(state.memento, Some(selectedPath))
      await Registry__Connection.shutdown()
      // the new Agda starts with both hidden
      await State__View.Panel.setArgumentVisibility(state, false, false)

      await State__View.Panel.displayConnectionStatus(state, Some(conn))
      await State__View.Panel.display(
        state,
        AgdaModeVscode.View.Header.Success("Switched to " ++ Core.toString(conn)),
        state.needsLoadAfterAbort
          ? [AgdaModeVscode.Item.plainText("Load the file again before working on its goals.")]
          : [],
      )
      switch conn {
      | Agda(_, path, version) =>
        let resolved = resolvedFromConnectionPath(path)
        await Memento.ResolvedMetadata.setKind(
          state.memento,
          resolved,
          ResolvedMetadata.Agda(Some(version)),
        )
      | ALS(_, path, {alsVersion: Some(v), agdaVersion, lspOptions}) =>
        let resolved = resolvedFromConnectionPath(path)
        await Memento.ResolvedMetadata.setKind(
          state.memento,
          resolved,
          ResolvedMetadata.ALS(Native, Some(v, agdaVersion, lspOptions)),
        )
      | ALS(_, _, {alsVersion: None}) => ()
      | ALSWASM(_, _, path, {alsVersion: Some(v), agdaVersion, lspOptions}) =>
        let resolved = resolvedFromConnectionPath(path)
        await Memento.ResolvedMetadata.setKind(
          state.memento,
          resolved,
          ResolvedMetadata.ALS(WASM, Some(v, agdaVersion, lspOptions)),
        )
      | ALSWASM(_, _, _, {alsVersion: None}) => ()
      }
      onEstablishFlow(
        Log.Connection.EstablishFlow.ConnectionCreated(Core.getPath(conn), establishKind(conn)),
      )
      onSwitchUIFlow(Log.Connection.SwitchUIFlow.SwitchSucceeded(Core.getPath(conn)))
      let _ = await Core.destroy(Some(conn), state.channels.log)
    } catch {
    | exn =>
      onEstablishFlow(
        Log.Connection.EstablishFlow.ConnectionFinalizeFailed(
          Core.getPath(conn),
          establishKind(conn),
        ),
      )
      onSwitchUIFlow(Log.Connection.SwitchUIFlow.SwitchFailed(selectedPath))
      let _ = await Core.destroy(Some(conn), state.channels.log)
      raise(exn)
    }
  | Error(error) => {
      onSwitchUIFlow(Log.Connection.SwitchUIFlow.SwitchFailed(selectedPath))
      onEstablishFlow(Log.Connection.EstablishFlow.ConnectionEstablishFailed)
      let (errorHeader, errorBody) = Core.Error.toString(Establish(error))
      Util.log("[ debug ] switchAgdaVersion: connection failed", errorHeader ++ " | " ++ errorBody)
      let header = AgdaModeVscode.View.Header.Error(
        "Failed to switch to a different installation: " ++ errorHeader,
      )
      let body = [AgdaModeVscode.Item.plainText(errorBody)]
      await State__View.Panel.display(state, header, body)
    }
  }
}

// Download module - handles download-related business logic
module Download = {
  let getPlaceholderDownloadItems = async (
    platformDeps: Platform.t,
  ): array<Connection__Download__Availability.availableDownload> => {
    module PlatformOps = unpack(platformDeps)
    switch await PlatformOps.determinePlatform() {
    | Error(_) => [{
        downloaded: false,
        versionString: Connection__UI__Labels.checkingAvailability,
        platform: Connection__Download__DownloadArtifact.Platform.Wasm,
      }]
    | Ok(Connection__Download__Platform.Web) => [{
        downloaded: false,
        versionString: Connection__UI__Labels.checkingAvailability,
        platform: Connection__Download__DownloadArtifact.Platform.Wasm,
      }]
    | Ok(downloadPlatform) => [
        {
          downloaded: false,
          versionString: Connection__UI__Labels.checkingAvailability,
          platform: Connection__Download__DownloadArtifact.Platform.fromDownloadPlatform(downloadPlatform),
        },
        {
          downloaded: false,
          versionString: Connection__UI__Labels.checkingAvailability,
          platform: Connection__Download__DownloadArtifact.Platform.Wasm,
        },
      ]
    }
  }

  let getAllAvailableDownloads = async (
    state: State.t,
    platformDeps: Platform.t,
    ~channel: Connection__Download__Channel.t=DevALS,
  ): array<Connection__Download__Availability.availableDownload> =>
    await Connection__Download__Availability.getAll(
      state.memento,
      state.globalStorageUri,
      platformDeps,
      Config.Connection.getAgdaPaths(),
      ~channel,
      ~downloadUnavailable=Connection__UI__Labels.downloadUnavailable,
    )
}

let getAvailableDownloads = (
  state: State.t,
  platformDeps: Platform.t,
  ~channel: Connection__Download__Channel.t=DevALS,
) => Download.getAllAvailableDownloads(state, platformDeps, ~channel)

let activate = async (
  state: State.t,
  platformDeps: Platform.t,
  ~downloadItemsPromiseOverride: option<
    promise<array<Connection__Download__Availability.availableDownload>>,
  >=None,
) => {
  let manager = SwitchVersionManager.make(state)
  await Connection__UI__Handlers.onActivate(
    state,
    platformDeps,
    ~getPlaceholderDownloadItems=() => Download.getPlaceholderDownloadItems(platformDeps),
    ~getDownloadItems=channel => Download.getAllAvailableDownloads(state, platformDeps, ~channel),
    ~getItemData=(downloadItems, ~downloadHeader) =>
      SwitchVersionManager.getItemData(
        manager,
        downloadItems,
        ~downloadHeader,
        ~platformDeps=Some(platformDeps),
      ),
    ~probeVersions=() => SwitchVersionManager.probeVersions(manager, platformDeps),
    ~hasSelectionChanged=selectedPath =>
      switch Memento.PreferredCandidate.get(manager.memento) {
      | Some(path) => !Candidate.equal(Candidate.make(selectedPath), Candidate.make(path))
      | None => true
      },
    ~switchCandidate=selectedPath => switchAgdaVersion(state, selectedPath),
    ~deleteDownloads=() => deleteDownloads(state),
    ~downloadItemsPromiseOverride,
  )
}
