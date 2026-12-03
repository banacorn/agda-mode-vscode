open Mocha

describe("Config", () => {
  describe("Connection", () => {
    describe(
      "Paths",
      () => {
        Async.it(
          "getAgdaPaths . setAgdaPaths = id",
          async () => {
            let expected = []
            await Config.Connection.setAgdaPaths(Chan.make(), expected)
            let actual = Config.Connection.getAgdaPaths()

            Assert.deepStrictEqual(actual, expected)

            let expected = ["some/path", "some/other/path"]
            await Config.Connection.setAgdaPaths(Chan.make(), expected)
            let actual = Config.Connection.getAgdaPaths()

            Assert.deepStrictEqual(actual, expected)
          },
        )

        Async.it(
          "`setAgdaPaths` should remove previous paths",
          async () => {
            await Config.Connection.setAgdaPaths(Chan.make(), ["some/path"])
            let expected = ["some/other/path"]
            await Config.Connection.setAgdaPaths(Chan.make(), expected)
            let actual = Config.Connection.getAgdaPaths()

            Assert.deepStrictEqual(actual, expected)
          },
        )

        Async.it(
          "`addAgdaPaths` should be idempotent",
          async () => {
            let expected = ["some/path"]
            await Config.Connection.setAgdaPaths(Chan.make(), expected)
            await Config.Connection.setAgdaPaths(Chan.make(), expected)
            let actual = Config.Connection.getAgdaPaths()

            Assert.deepStrictEqual(actual, expected)
          },
        )

        // https://github.com/banacorn/agda-mode-vscode/issues/233
        Async.it(
          "`parseAgdaPaths` should be able to handle corrupted data (Issue #233)",
          async () => {
            Assert.deepStrictEqual(Config.Connection.parseAgdaPaths(JSON.Null), [])
            Assert.deepStrictEqual(Config.Connection.parseAgdaPaths(JSON.Array([])), [])
            Assert.deepStrictEqual(
              Config.Connection.parseAgdaPaths(
                JSON.Array([
                  JSON.String("/Users/banacorn/.local/bin/agda"),
                  JSON.String(
                    "/Users/banacorn/Library/Application Support/Code/User/globalStorage/banacorn.agda-mode/latest-als/als",
                  ),
                ]),
              ),
              [
                "/Users/banacorn/.local/bin/agda",
                "/Users/banacorn/Library/Application Support/Code/User/globalStorage/banacorn.agda-mode/latest-als/als",
              ],
            )
            Assert.deepStrictEqual(
              Config.Connection.parseAgdaPaths(
                JSON.Object(Dict.fromArray([("enabled", JSON.Boolean(true))])),
              ),
              [],
            )
          },
        )

        it(
          "`parseAgdaPaths` should deduplicate paths",
          () => {
            Assert.deepStrictEqual(
              Config.Connection.parseAgdaPaths(
                JSON.Array([
                  JSON.String("/usr/bin/agda"),
                  JSON.String("/usr/local/bin/als"),
                  JSON.String("/usr/bin/agda"),
                ]),
              ),
              [
                "/usr/bin/agda",
                "/usr/local/bin/als",
              ],
            )
          },
        )

        it(
          "`parseAgdaPaths` should deduplicate semantically equal candidates while preserving first raw spelling",
          () => {
            Assert.deepStrictEqual(
              Config.Connection.parseAgdaPaths(
                JSON.Array([
                  JSON.String("/usr/bin/agda"),
                  JSON.String("file:///usr/bin/agda"),
                  JSON.String("agda"),
                  JSON.String("agda"),
                ]),
              ),
              [
                "/usr/bin/agda",
                "agda",
              ],
            )
          },
        )
      },
    )
  })

  describe("Backend", () => {
    let savedBackend = ref(Config.backendInTestingMode.contents)
    Async.beforeEach(async () => {
      savedBackend := Config.backendInTestingMode.contents
    })
    Async.afterEach(async () => {
      Config.backendInTestingMode := savedBackend.contents
    })

    Async.it("should preserve all 7 backend settings", async () => {
      open Config__Backend
      [GHC, GHCNoMain, LaTeX, QuickLaTeX, JS, HTML, Dot]->Array.forEach(backend => {
        Config.backendInTestingMode := backend
        Assert.strictEqual(Config.getBackend(), backend)
      })
    })

    describe("decode", () => {
      it("should decode all 7 known backend strings", () => {
        open Config__Backend
        [
          ("GHC", GHC),
          ("GHCNoMain", GHCNoMain),
          ("LaTeX", LaTeX),
          ("QuickLaTeX", QuickLaTeX),
          ("JS", JS),
          ("HTML", HTML),
          ("Dot", Dot),
        ]->Array.forEach(((raw, expected)) => {
          Assert.strictEqual(Config__Backend.decode(Some(raw)), expected)
        })
      })

      it("should default to GHCNoMain for an unknown string", () => {
        Assert.strictEqual(Config__Backend.decode(Some("NotABackend")), Config__Backend.GHCNoMain)
      })

      it("should default to GHCNoMain for None", () => {
        Assert.strictEqual(Config__Backend.decode(None), Config__Backend.GHCNoMain)
      })
    })

    describe("encode", () => {
      it("should encode all 7 backends back to their names", () => {
        open Config__Backend
        [
          (GHC, "GHC"),
          (GHCNoMain, "GHCNoMain"),
          (LaTeX, "LaTeX"),
          (QuickLaTeX, "QuickLaTeX"),
          (JS, "JS"),
          (HTML, "HTML"),
          (Dot, "Dot"),
        ]->Array.forEach(((backend, expected)) => {
          Assert.strictEqual(Config__Backend.encode(backend), expected)
        })
      })
    })
  })

  describe("DevMode", () => {
    describe(
      "defaultValue",
      () => {
        it(
          "should be false",
          () => {
            Assert.strictEqual(Config.DevMode.defaultValue, false)
          },
        )
      },
    )

    describe(
      "parseFromConfig",
      () => {
        it(
          "should return default value for None",
          () => {
            let actual = Config.DevMode.parseFromConfig(None)
            Assert.strictEqual(actual, Config.DevMode.defaultValue)
          },
        )

        it(
          "should parse true correctly",
          () => {
            let actual = Config.DevMode.parseFromConfig(Some(JSON.Boolean(true)))
            Assert.strictEqual(actual, true)
          },
        )

        it(
          "should parse false correctly",
          () => {
            let actual = Config.DevMode.parseFromConfig(Some(JSON.Boolean(false)))
            Assert.strictEqual(actual, false)
          },
        )

        it(
          "should handle invalid values by returning default",
          () => {
            let actual = Config.DevMode.parseFromConfig(Some(JSON.String("invalid")))
            Assert.strictEqual(actual, Config.DevMode.defaultValue)
          },
        )

        it(
          "should handle null by returning default",
          () => {
            let actual = Config.DevMode.parseFromConfig(Some(JSON.Null))
            Assert.strictEqual(actual, Config.DevMode.defaultValue)
          },
        )

        it(
          "should handle number by returning default",
          () => {
            let actual = Config.DevMode.parseFromConfig(Some(JSON.Number(42.0)))
            Assert.strictEqual(actual, Config.DevMode.defaultValue)
          },
        )

        it(
          "should handle array by returning default",
          () => {
            let actual = Config.DevMode.parseFromConfig(Some(JSON.Array([])))
            Assert.strictEqual(actual, Config.DevMode.defaultValue)
          },
        )
      },
    )
  })

  describe("libraryPath", () => {
    Async.it("should not be contributed in package.json", async () => {
      let packageJsonPath = Test__Util.Path.toAbsolute("../../../../package.json")
      let content = NodeJs.Fs.readFileSync(packageJsonPath)->NodeJs.Buffer.toString
      let json = JSON.parseExn(content)

      // Navigate to contributes.configuration.properties
      let properties = switch json {
      | Object(root) =>
        root
        ->Dict.get("contributes")
        ->Option.flatMap(v =>
          switch v {
          | Object(contributes) => contributes->Dict.get("configuration")
          | _ => None
          }
        )
        ->Option.flatMap(v =>
          switch v {
          | Object(config) => config->Dict.get("properties")
          | _ => None
          }
        )
        ->Option.flatMap(v =>
          switch v {
          | Object(properties) => Some(properties)
          | _ => None
          }
        )
      | _ => None
      }

      switch properties {
      | Some(properties) =>
        Assert.deepStrictEqual(properties->Dict.get("agdaMode.libraryPath"), None)
      | None => Assert.fail("package.json has no contributes.configuration.properties")
      }
    })
  })
})
