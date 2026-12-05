## Exercises `import shirabe` the way the usage examples do, so the facade
## stays usable and the handle types remain nameable.

import std/[algorithm, strutils, unittest]
import shirabe
import support/[fixture, modulesurface, processenv, publicsurface]

proc takeAll(run: var FilesRun): seq[string] =
  ## Takes the paths until the run ends, without blocking past its end.
  var idle = 0
  while true:
    let batch = run.take(100)
    if batch.len > 0:
      result.add batch
      idle = 0
    else:
      if run.state() != rsRunning:
        break
      inc idle
      doAssert idle < 10_000, "the file run did not finish"
      run.wait()

proc takeAll(run: var SearchRun): seq[Hit] =
  var idle = 0
  while true:
    let batch = run.take(100)
    if batch.len > 0:
      result.add batch
      idle = 0
    else:
      if run.state() != rsRunning:
        break
      inc idle
      doAssert idle < 10_000, "the search run did not finish"
      run.wait()

var
  envSnapshot: ProcessEnvSnapshot
  envScratch: Fixture

template isolateEnv() =
  ## Keeps the process's global git configuration out of every run.
  envSnapshot = saveProcessEnv()
  envScratch = newFixture("shirabe-publicapi-env-")
  isolateProcessEnv(envScratch)

template restoreEnv() =
  restoreProcessEnv(envSnapshot)
  envScratch.remove()

suite "facade":
  setup:
    isolateEnv()
  teardown:
    restoreEnv()

  test "lists files through the handle API":
    check publicSurfaceChecked
    check moduleSurfaceChecked
    let fixture = newFixture()
    try:
      discard fixture.file("a.txt", "alpha\n")
      discard fixture.file("sub/b.log", "beta\n")
      discard fixture.file(".hidden.txt", "hidden\n")
      let pool: Pool = newPool(1)
      block:
        var run = startFiles(pool, fixture.root, defaultWalkOptions(), 10)
        let paths = takeAll(run)
        check paths.sorted == @[nativePath("a.txt"), nativePath("sub/b.log")].sorted
        check run.state() == rsDone
        check run.diagnostics().len == 0
        check run.warnings().len == 0
        check run.settle(1_000)
    finally:
      fixture.remove()

  test "searches through the handle API and exposes Hit":
    let fixture = newFixture()
    try:
      discard fixture.file("a.txt", "first\nALPHA\n")
      let pool: Pool = newPool(1)
      block:
        var run = startSearch(
          pool,
          fixture.root,
          defaultWalkOptions(),
          SearchOptions(pattern: "alpha", caseMode: cmInsensitive),
        )
        let hits = takeAll(run)
        check hits.len == 1
        check hits[0].path == nativePath("a.txt")
        check hits[0].line == 2
        check hits[0].column == 0
        check hits[0].text == "ALPHA"
        check hits[0].textStart == 0
        check not hits[0].truncated
        check run.state() == rsDone
        check run.diagnostics().len == 0
        check run.warnings().len == 0
        check run.settle(1_000)
    finally:
      fixture.remove()

  test "exposes the documented options, states and hit fields":
    var walk: WalkOptions = defaultWalkOptions()
    check not walk.hidden
    check not walk.sorted
    check walk.ignoreFiles == allIgnoreSources
    walk.hidden = true
    walk.sorted = true
    walk.ignoreFiles = {isGit, isGitExclude, isGitGlobal, isDotIgnore}

    let sources: set[IgnoreSource] = allIgnoreSources
    check isGit in sources
    check isGitExclude in sources
    check isGitGlobal in sources
    check isDotIgnore in sources

    let search = SearchOptions(
      pattern: "x",
      fixed: true,
      caseMode: cmSmart,
      crlf: true,
      maxHits: 3,
      maxLineBytes: 10,
    )
    check search.pattern == "x"
    check search.fixed
    check search.caseMode == cmSmart
    check search.crlf
    check search.maxHits == 3
    check search.maxLineBytes == 10
    # The documented default, independent of the constant that holds it.
    check SearchOptions(pattern: "x").maxLineBytes == 512
    check cmSensitive != cmInsensitive
    check cmSmart != cmSensitive

    let states: seq[RunState] = @[rsRunning, rsDone, rsCut, rsStopped]
    check states.len == 4

    let hit = Hit(
      path: "sub/a.txt",
      line: 2,
      column: 3,
      text: "slice",
      textStart: 1,
      truncated: true,
      ending: leCrLf,
    )
    check hit.path == "sub/a.txt"
    check hit.line == 2
    check hit.column == 3
    check hit.text == "slice"
    check hit.textStart == 1
    check hit.truncated
    check hit.ending == leCrLf

  test "honors named ignore files on every thread and warns of a missing one":
    let fixture = newFixture()
    let side = newFixture()
    try:
      discard fixture.file("a.txt", "alpha\n")
      discard fixture.file("b.log", "alpha\n")
      discard fixture.file("sub/c.log", "alpha\n")
      let named = side.file("named-ignore", "*.log\n")
      let missing = side.path("missing-ignore")
      let pool: Pool = newPool(3)
      for sorted in [false, true]:
        checkpoint "sorted: " & $sorted
        var opts = defaultWalkOptions()
        opts.sorted = sorted
        opts.ignoreFilePaths = @[missing, named]
        block:
          var run = startFiles(pool, fixture.root, opts, 0)
          check takeAll(run) == @[nativePath("a.txt")]
          check run.state() == rsDone
          check run.diagnostics().len == 0
          let warnings = run.warnings()
          check warnings.len == 1
          if warnings.len == 1:
            check warnings[0].startsWith("unable to read '" & missing & "'")
          check run.settle(1_000)
        block:
          var run =
            startSearch(pool, fixture.root, opts, SearchOptions(pattern: "alpha"))
          let hits = takeAll(run)
          check hits.len == 1
          if hits.len == 1:
            check hits[0].path == nativePath("a.txt")
          check run.warnings().len == 1
          check run.settle(1_000)
    finally:
      fixture.remove()
      side.remove()

  test "raises GlobError from the facade":
    let pool: Pool = newPool(1)
    var opts = defaultWalkOptions()
    opts.globs = @["a{"]
    expect GlobError:
      discard startFiles(pool, ".", opts, 0)

  test "raises PatternError from the facade":
    let pool: Pool = newPool(1)
    expect PatternError:
      discard startSearch(pool, ".", defaultWalkOptions(), SearchOptions(pattern: "("))
