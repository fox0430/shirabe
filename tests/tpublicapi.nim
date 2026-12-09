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

proc takeAll(run: var SearchRun): seq[FileHits] =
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
        check not run.refused
        check run.diagnostics().len == 0
        check run.warnings().len == 0
        check run.settle(1_000)
    finally:
      fixture.remove()

  test "searches through the handle API and exposes the groups of hits":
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
        let groups = takeAll(run)
        check groups.len == 1
        check groups[0].path == nativePath("a.txt")
        check groups[0].count == 1
        check not groups[0].binaryStop
        check groups[0].lines.len == 1
        let hit = groups[0].lines[0]
        check hit.line == 2
        check hit.column == 0
        check hit.matchEnd == 5
        check hit.text == "ALPHA"
        check hit.textStart == 0
        check hit.lineBytes == 5
        check not hit.truncated
        check hit.ending == leLf
        check run.state() == rsDone
        check not run.refused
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

    let hit = LineHit(
      line: 2,
      column: 3,
      matchEnd: 5,
      text: "slice",
      textStart: 1,
      lineBytes: 6,
      ending: leCrLf,
    )
    check hit.line == 2
    check hit.column == 3
    check hit.matchEnd == 5
    check hit.text == "slice"
    check hit.textStart == 1
    check hit.lineBytes == 6
    check hit.truncated
    check not LineHit(text: "slice", lineBytes: 5).truncated
    check LineHit(text: "slic", lineBytes: 5).truncated
    check hit.ending == leCrLf

    let group = FileHits(
      path: "sub/a.txt", lines: @[hit], count: 1, binaryStop: true, nulOffset: 7
    )
    check group.path == "sub/a.txt"
    check group.lines == @[hit]
    check group.count == 1
    check group.binaryStop
    check group.nulOffset == 7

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
          let groups = takeAll(run)
          check groups.len == 1
          if groups.len == 1:
            check groups[0].path == nativePath("a.txt")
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

  test "says that a run on a pool never made did not start":
    var none: Pool
    var files = startFiles(none, ".", defaultWalkOptions(), 0)
    check files.state() == rsDone
    check files.refused
    check files.diagnostics() ==
      @[Diagnostic(kind: dkFailure, message: "the pool is not initialized")]
    var search =
      startSearch(none, ".", defaultWalkOptions(), SearchOptions(pattern: "x"))
    check search.state() == rsDone
    check search.refused
    check search.take(10).len == 0
    check search.diagnostics() ==
      @[Diagnostic(kind: dkFailure, message: "the pool is not initialized")]
