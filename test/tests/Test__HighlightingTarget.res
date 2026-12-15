open Mocha
open Test__Util

@module("node:fs/promises") external mkdtemp: string => promise<string> = "mkdtemp"
@module("node:fs/promises") external symlink: (string, string) => promise<unit> = "symlink"

// Agda 2.9 and later ALS say which file a highlighting reply is for. An error
// in an imported file comes with that file as the target, and its offsets mean
// nothing in the file that was loaded, so it must not be painted there.
//
//   AGDA_TEST_GLOB="Test__HighlightingTarget.bs.js" npm test
describe("highlighting meant for another file", () => {
  This.timeout(60000)

  // `module Load where`: the spaces at offsets 6 and 11 carry no token of their own
  let asset = "Load.agda"
  let forAnotherFile = (6, 7)
  let forThisFile = (11, 12)

  // Reload the asset, handing `probe(target, range)` to the response handler for both
  // files just before the highlighting is completed, and return the ranges that got painted.
  // Agda reports no unsolved constraint for the asset, so the probes are the only ones.
  let paintedRanges = async (probe: (string, (int, int)) => Response.t) => {
    let ctx = await AgdaMode.makeAndLoad(asset)
    ctx.state.middlewares
    ->Array.push(handler => async response => {
      switch response {
      | Response.CompleteHighlightingAndMakePromptReappear =>
        await handler(probe(Path.asset("Lib.agda"), forAnotherFile))
        await handler(probe(ctx.state.document->VSCode.TextDocument.fileName, forThisFile))
      | _ => ()
      }
      await handler(response)
    })
    ->ignore

    let (loadPromise, resolveLoad, _) = Util.Promise_.pending()
    let disposable = ctx.channels.commandHandled->Chan.on(command =>
      if command == Command.Load {
        resolveLoad()
      }
    )
    let _ = await VSCode.Commands.executeCommand0("agda-mode.load")
    await loadPromise
    disposable()
    ctx.state.middlewares->Array.pop->ignore

    ctx.state.tokens
    ->Tokens.toTokenArray
    ->Array.filter(token =>
      token.Token.aspects->Array.some(aspect => aspect == Tokens.Aspect.UnsolvedConstraint)
    )
    ->Array.map(token => (token.Token.start, token.Token.end))
  }

  // Temporary files for the probes, removed after each test
  let tempFiles = ref([])
  let writeTempFile = (name, content) => {
    let path = NodeJs.Path.join([NodeJs.Os.tmpdir(), name])
    NodeJs.Fs.writeFileSync(path, NodeJs.Buffer.fromString(content))
    tempFiles.contents->Array.push(path)
    path
  }
  afterEach(() => {
    tempFiles.contents->Array.forEach(path => NodeJs.Fs.unlinkSync(path))
    tempFiles := []
  })

  Async.it(
    "should be skipped when sent directly",
    async () => {
      let actual = await paintedRanges((target, (start, end)) => Response.HighlightingInfoDirect(
        true,
        [
          {
            Token.start,
            end,
            aspects: [Tokens.Aspect.UnsolvedConstraint],
            isTokenBased: false,
            note: None,
            source: None,
            url: None,
          },
        ],
        Some(target),
      ))
      Assert.deepStrictEqual(actual, [forThisFile])
    },
  )

  // offsets in the files are 1-based
  Async.it(
    "should be skipped when sent through a temporary file",
    async () => {
      let actual = await paintedRanges((target, (start, end)) => {
        let path = writeTempFile(
          `agda-mode-highlighting-target-${Int.toString(start)}`,
          `(nil (${Int.toString(start + 1)} ${Int.toString(end + 1)} (unsolvedconstraint)))`,
        )
        Response.HighlightingInfoIndirect(path, Some(target))
      })
      Assert.deepStrictEqual(actual, [forThisFile])
    },
  )

  Async.it(
    "should be skipped when sent through a temporary JSON file",
    async () => {
      let actual = await paintedRanges((target, (start, end)) => {
        let path = writeTempFile(
          `agda-mode-highlighting-target-${Int.toString(start)}.json`,
          `[true, [[${Int.toString(start + 1)}, ${Int.toString(
              end + 1,
            )}, ["unsolvedconstraint"], false, null, null]]]`,
        )
        Response.HighlightingInfoIndirectJSON(path, Some(target))
      })
      Assert.deepStrictEqual(actual, [forThisFile])
    },
  )

  // Agda 2.7 and 2.8 do not say which file a reply is for; only the location at the
  // start of an error's note does
  let probeWithNote = (note, (start, end)) => Response.HighlightingInfoDirect(
    true,
    [
      {
        Token.start,
        end,
        aspects: [Tokens.Aspect.UnsolvedConstraint],
        isTokenBased: false,
        note: Some(note),
        source: None,
        url: None,
      },
    ],
    None,
  )

  Async.it(
    "should be skipped when only an Agda 2.7 note names the file",
    async () => {
      let actual = await paintedRanges((target, range) =>
        probeWithNote(target ++ ":4,5-8\nSet₁ != Set", range)
      )
      Assert.deepStrictEqual(actual, [forThisFile])
    },
  )

  Async.it(
    "should be skipped when only an Agda 2.8 note names the file",
    async () => {
      let actual = await paintedRanges((target, range) =>
        probeWithNote(target ++ ":4.5-8: error: [UnequalSorts]\nSet₁ != Set", range)
      )
      Assert.deepStrictEqual(actual, [forThisFile])
    },
  )

  Async.it(
    "should still paint this file's errors when the note reaches it through a symlink",
    async () => {
      let tempDir = await mkdtemp(
        NodeJs.Path.join([NodeJs.Os.tmpdir(), "agda-mode-highlighting-target-"]),
      )
      let symlinkPath = NodeJs.Path.join([tempDir, asset])
      await symlink(Path.asset(asset), symlinkPath)

      let result = try {
        Ok(
          await paintedRanges((target, range) => {
            let path = range == forThisFile ? symlinkPath : target
            probeWithNote(path ++ ":4.5-8: error: [UnequalSorts]\nSet₁ != Set", range)
          }),
        )
      } catch {
      | exn => Error(exn)
      }
      let _ = await FS.deleteRecursive(VSCode.Uri.file(tempDir))

      switch result {
      | Error(exn) => raise(exn)
      | Ok(actual) => Assert.deepStrictEqual(actual, [forThisFile])
      }
    },
  )
})
