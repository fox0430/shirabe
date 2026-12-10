## Tests the search run handle: hit order, limits, stopping, diagnostics and
## the global ignore warnings, on one job and on a walker with helpers.

import
  std/[
    algorithm, atomics, monotimes, os, random, sequtils, sets, strutils, tables, times,
    unittest,
  ]
when defined(posix):
  import std/posix
import shirabe/[hitprint, pool, searcher, walk]
import support/[fixture, processenv, searchrun, diagtext]

type Row = tuple[path: string, line: int, column: int, text: string]

proc rows(hits: openArray[PathHit]): seq[Row] =
  for hit in hits:
    result.add (hit.path, hit.line, hit.column, hit.text)

proc waitForHit(run: var SearchRun, timeoutMs = drainTimeoutMs): seq[FileHits] =
  ## Waits until at least one hit can be taken, or the run ends. The wait is
  ## read off the clock, as in `drain`.
  let deadline = getMonoTime() + initDuration(milliseconds = timeoutMs)
  while true:
    result = run.take(1)
    if result.len > 0 or run.state() != rsRunning or getMonoTime() >= deadline:
      return
    run.wait()

proc sortedOptions(): WalkOptions =
  result = defaultWalkOptions()
  result.sorted = true

proc directWalk(root: string, opts = defaultWalkOptions()): seq[string] =
  var diagnostics: seq[Diagnostic]
  var collected: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    collected.add path
    true
  discard walkFiles(root, opts, visit, diagnostics)
  collected

proc searchTree(
    root, pattern: string,
    walk = defaultWalkOptions(),
    fixed = false,
    caseMode = cmSensitive,
    crlf = false,
    maxHits = 0,
    maxPerTake = 1000,
    threads = 1,
    countLines = false,
): SearchOutcome =
  let workers = newPool(threads)
  var opts = defaultSearchOptions(pattern)
  opts.fixed = fixed
  opts.caseMode = caseMode
  opts.crlf = crlf
  opts.maxHits = maxHits
  opts.countLines = countLines
  var run = startSearch(workers, root, walk, opts)
  result = drain(run, maxPerTake)

proc grouped(groups: openArray[FileHits]): bool =
  ## Whether the groups of each file come together, with its lines in line
  ## order, and whether each group holds something: as many lines as it
  ## counts, a count, or a binary stop, which only a file's last group sets.
  var seen: HashSet[string]
  var i = 0
  while i < groups.len:
    let path = groups[i].path
    if path in seen:
      return false
    seen.incl path
    var line = 0
    while i < groups.len and groups[i].path == path:
      if groups[i].count == 0 and not groups[i].binaryStop:
        return false
      if groups[i].lines.len > 0 and groups[i].count != groups[i].lines.len:
        return false
      if groups[i].binaryStop and i + 1 < groups.len and groups[i + 1].path == path:
        return false
      for hit in groups[i].lines:
        if hit.line <= line:
          return false
        line = hit.line
      inc i
  true

proc sortedRows(hits: openArray[PathHit]): seq[Row] =
  rows(hits).sorted()

proc denseLines(count: int): string =
  ## `count` hits for "beta", every other line, so a file streams its hits
  ## in parts once `count` passes 256 in an inline run or 2048 in a parallel
  ## one.
  for i in 0 ..< count:
    result.add "beta " & $i & "\nzero\n"

proc mixedTree(fixture: Fixture): int =
  ## Many small files, a few with more hits than a batch holds, and a few a
  ## parallel run streams in parts, more than the queue holds (8192) in all.
  ## Returns the number of hits for "beta".
  for d in 0 ..< 12:
    for f in 0 ..< 40:
      if (d + f) mod 3 == 0:
        discard fixture.file("d" & $d & "/f" & $f & ".txt", "alpha\n")
      else:
        discard fixture.file("d" & $d & "/f" & $f & ".txt", "beta\nzero\nbeta\n")
        result += 2
  for i in 0 ..< 5:
    let count = if i < 3: 700 else: 6000
    discard fixture.file("dense" & $i & ".txt", denseLines(count))
    result += count

proc stuckTree(fixture: Fixture) =
  ## More hits than a run's result queue holds (8192), so jobs
  ## that nobody drains end up waiting for queue space.
  for d in 0 ..< 9:
    for f in 0 ..< 1000:
      discard fixture.file("d" & $d & "/f" & $f, "beta\n")

var
  envSnapshot: ProcessEnvSnapshot
  envScratch: Fixture

template isolateEnv() =
  ## Keeps the process's global git configuration out of every run.
  envSnapshot = saveProcessEnv()
  envScratch = newFixture("shirabe-search-env-")
  isolateProcessEnv(envScratch)

template restoreEnv() =
  restoreProcessEnv(envSnapshot)
  envScratch.remove()

suite "search run":
  setup:
    isolateEnv()
  teardown:
    restoreEnv()

  test "hits keep the walk order and the line order":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "alpha beta\nzero\nbeta beta\n")
    discard fixture.file("sub/b.txt", "beta\n")
    discard fixture.gitDir()
    discard fixture.file(".hidden", "beta\n")
    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file("drop.log", "beta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions())
    check res.state == rsDone
    check rows(res.hits) ==
      @[
        ("a.txt", 1, 6, "alpha beta"),
        ("a.txt", 3, 0, "beta beta"),
        (nativePath("sub/b.txt"), 1, 0, "beta"),
      ]
    check not res.hits[0].truncated
    check res.diagnostics.len == 0
    check res.warnings.len == 0

  test "globs pick the files a search reads":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.nim", "hit\n")
    discard fixture.file("b.txt", "hit\n")
    discard fixture.file("sub/c.nim", "hit\n")
    discard fixture.file("skip/d.nim", "hit\n")

    var walk = defaultWalkOptions()
    walk.globs = @["*.nim", "!skip"]
    for threads in [1, 4]:
      var paths: seq[string]
      for hit in searchTree(fixture.root, "hit", walk, threads = threads).hits:
        paths.add hit.path
      paths.sort()
      check paths == @["a.nim", nativePath("sub/c.nim")]

  test "a bad glob raises before the search starts":
    for threads in [1, 4]:
      let workers = newPool(threads)
      for sorted in [false, true]:
        checkpoint "threads: " & $threads & ", sorted: " & $sorted
        var walk = defaultWalkOptions()
        walk.sorted = sorted
        walk.globs = @["[z-a]"]
        expect GlobError:
          discard startSearch(workers, ".", walk, SearchOptions(pattern: "a"))

  test "take hands out small batches without losing hits":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 600:
      discard fixture.file("d" & $(i mod 3) & "/f" & $i & ".txt", "hit\n")

    var expected: seq[Row]
    for path in directWalk(fixture.root, sortedOptions()):
      expected.add (path, 1, 0, "hit")
    let res = searchTree(fixture.root, "hit", sortedOptions(), maxPerTake = 7)
    check res.state == rsDone
    check rows(res.hits) == expected

  test "take of zero returns nothing":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\n")

    let workers = newPool(1)
    var run =
      startSearch(workers, fixture.root, sortedOptions(), defaultSearchOptions("beta"))
    check run.take(0).len == 0
    let outcome = drain(run)
    check outcome.state == rsDone
    check outcome.hits.len == 1

  test "maxHits cuts and reports rsCut":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\nbeta\nbeta\n")
    discard fixture.file("b.txt", "beta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 2)
    check res.state == rsCut
    check rows(res.hits) == @[("a.txt", 1, 0, "beta"), ("a.txt", 2, 0, "beta")]
    check res.diagnostics.len == 0

  test "exactly maxHits hits in one file end as rsDone":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\nbeta\n")
    discard fixture.file("b.txt", "alpha\n")

    let res = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 2)
    check res.state == rsDone
    check res.hits.len == 2
    check res.diagnostics.len == 0

  test "a hit in a later file past the limit cuts the run":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\nbeta\n")
    discard fixture.file("b.txt", "alpha\n")
    discard fixture.file("c.txt", "alpha\nbeta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 2)
    check res.state == rsCut
    check rows(res.hits) == @[("a.txt", 1, 0, "beta"), ("a.txt", 2, 0, "beta")]
    check res.diagnostics.len == 0

  test "maxHits counts across files and stops at the limit":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 400:
      discard fixture.file("d" & align($i, 3, '0') & ".txt", "beta\n")

    # The limit is past the first batch (256 hits), so the run has to keep
    # counting after a flush.
    let res = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 300)
    check res.state == rsCut
    check res.hits.len == 300
    check res.hits[^1].path == "d299.txt"
    check res.diagnostics.len == 0

  test "a file that stops at a NUL after its hits ends with a binary stop":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let filler = "a".repeat(70_000)
    discard fixture.file("a.txt", "beta\nbeta\n" & filler & "\n\0beta\n")
    discard fixture.file("b.txt", "alpha\n" & filler & "\n\0beta\n")
    discard fixture.file("c.txt", "beta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions())
    check res.state == rsDone
    check rows(res.hits) ==
      @[("a.txt", 1, 0, "beta"), ("a.txt", 2, 0, "beta"), ("c.txt", 1, 0, "beta")]
    check res.groups.len == 2
    check res.groups[0].path == "a.txt"
    check res.groups[0].count == 2
    check res.groups[0].binaryStop
    check res.groups[0].nulOffset == 10 + filler.len + 1
    check res.groups[1].path == "c.txt"
    check not res.groups[1].binaryStop

    # The stop is not a hit, so a limit of the hits before it still ends the
    # run as done and keeps the stop.
    let limited = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 3)
    check limited.state == rsDone
    check limited.groups == res.groups

    let parallel = searchTree(fixture.root, "beta", threads = 4)
    check parallel.state == rsDone
    check parallel.hits.len == 3
    check grouped(parallel.groups)
    for group in parallel.groups:
      check group.binaryStop == (group.path == "a.txt")

  test "a binary stop after the lines went over in parts comes alone":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # An inline run hands a file's hits over 256 at a time, so the last part
    # went before the NUL and the stop has no lines left to go with.
    let head = "beta\n".repeat(256)
    discard fixture.file("a.txt", head & "a".repeat(70_000) & "\n\0beta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions())
    check res.state == rsDone
    check res.hits.len == 256
    check res.groups.len == 2
    check res.groups[0].count == 256
    check not res.groups[0].binaryStop
    check res.groups[1].path == "a.txt"
    check res.groups[1].lines.len == 0
    check res.groups[1].count == 0
    check res.groups[1].binaryStop
    check res.groups[1].nulOffset == head.len + 70_001

    # A group without lines counts as one in `take`.
    let single = searchTree(fixture.root, "beta", sortedOptions(), maxPerTake = 1)
    check single.hits == res.hits
    check single.groups.len == 257
    check single.groups[^1] == res.groups[1]

  test "take splits a group at its limit and keeps the binary stop on the rest":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let filler = "a".repeat(70_000)
    discard fixture.file("a.txt", "beta\n".repeat(5) & filler & "\n\0beta\n")
    discard fixture.file("b.txt", "beta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions(), maxPerTake = 3)
    check res.state == rsDone
    check res.hits.len == 6
    check grouped(res.groups)
    check res.groups.len == 3
    check res.groups[0].path == "a.txt"
    check res.groups[0].lines.len == 3
    check res.groups[0].count == 3
    check not res.groups[0].binaryStop
    check res.groups[1].path == "a.txt"
    check res.groups[1].lines.len == 2
    check res.groups[1].count == 2
    check res.groups[1].binaryStop
    check res.groups[1].nulOffset == 25 + filler.len + 1
    check res.groups[2].path == "b.txt"
    check res.groups[2].count == 1

  test "countLines hands one count over for each file that matched":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let filler = "a".repeat(70_000)
    discard fixture.file("a.txt", "beta\nbeta\n" & filler & "\n\0beta\n")
    discard fixture.file("b.txt", "alpha\n")
    discard fixture.file("c.txt", "beta\nalpha\nbeta beta\nbeta\n")

    let res = searchTree(fixture.root, "beta", sortedOptions(), countLines = true)
    check res.state == rsDone
    check res.hits.len == 0
    check res.groups.len == 2
    check res.groups[0].path == "a.txt"
    check res.groups[0].count == 2
    check res.groups[0].binaryStop
    check res.groups[1].path == "c.txt"
    check res.groups[1].count == 3
    check not res.groups[1].binaryStop

    # A count counts as one in `take`, whatever its number, so it is never
    # split.
    let single = searchTree(
      fixture.root, "beta", sortedOptions(), countLines = true, maxPerTake = 1
    )
    check single.groups == res.groups

    let parallel = searchTree(fixture.root, "beta", threads = 4, countLines = true)
    check parallel.state == rsDone
    check parallel.groups.len == 2
    var total = 0
    for group in parallel.groups:
      total += group.count
    check total == 5

  test "countLines keeps maxHits as lines":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\nbeta\nbeta\n")
    discard fixture.file("b.txt", "beta\nbeta\n")

    # The cut falls inside the second file, which keeps the lines that fit.
    let cut =
      searchTree(fixture.root, "beta", sortedOptions(), maxHits = 4, countLines = true)
    check cut.state == rsCut
    check cut.groups.len == 2
    check cut.groups[0].count == 3
    check cut.groups[1].path == "b.txt"
    check cut.groups[1].count == 1

    # The limit ends with the first file; the second has a line past it.
    let probed =
      searchTree(fixture.root, "beta", sortedOptions(), maxHits = 3, countLines = true)
    check probed.state == rsCut
    check probed.groups.len == 1
    check probed.groups[0].count == 3

    let exact =
      searchTree(fixture.root, "beta", sortedOptions(), maxHits = 5, countLines = true)
    check exact.state == rsDone
    check exact.groups.len == 2

  test "a tree with no match finishes empty":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "alpha\n")

    let res = searchTree(fixture.root, "beta", sortedOptions())
    check res.state == rsDone
    check res.hits.len == 0
    check res.diagnostics.len == 0

  test "fixed strings":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("dots.txt", "x.y\nxy\n")

    check rows(searchTree(fixture.root, ".", sortedOptions()).hits) ==
      @[("dots.txt", 1, 0, "x.y"), ("dots.txt", 2, 0, "xy")]
    check rows(searchTree(fixture.root, ".", sortedOptions(), fixed = true).hits) ==
      @[("dots.txt", 1, 1, "x.y")]
    check rows(searchTree(fixture.root, "x.y", sortedOptions(), fixed = true).hits) ==
      @[("dots.txt", 1, 0, "x.y")]

  test "case modes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("alpha.txt", "Alpha\n")

    check searchTree(fixture.root, "alpha", sortedOptions()).hits.len == 0
    check searchTree(fixture.root, "alpha", sortedOptions(), caseMode = cmInsensitive).hits.len ==
      1
    check searchTree(fixture.root, "alpha", sortedOptions(), caseMode = cmSmart).hits.len ==
      1
    check searchTree(fixture.root, "Alpha", sortedOptions(), caseMode = cmSmart).hits.len ==
      1
    check searchTree(fixture.root, "ALPHA", sortedOptions(), caseMode = cmSmart).hits.len ==
      0

  test "crlf makes the dollar match before the carriage return":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("crlf.txt", "foo\r\nbar\r\n")

    check searchTree(fixture.root, "foo$", sortedOptions()).hits.len == 0
    check rows(searchTree(fixture.root, "foo$", sortedOptions(), crlf = true).hits) ==
      @[("crlf.txt", 1, 0, "foo")]

  test "an ignored file is not searched":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file(".gitignore", "drop.txt\n")
    discard fixture.file("drop.txt", "beta\n")
    discard fixture.file("keep.txt", "beta\n")

    check rows(searchTree(fixture.root, "beta", sortedOptions()).hits) ==
      @[("keep.txt", 1, 0, "beta")]
    var noIgnore = sortedOptions()
    noIgnore.ignoreFiles = {}
    check searchTree(fixture.root, "beta", noIgnore).hits.len == 2

  test "a bad pattern raises at the call":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\n")

    let workers = newPool(1)
    expect PatternError:
      discard
        startSearch(workers, fixture.root, sortedOptions(), SearchOptions(pattern: "("))
    expect PatternError:
      discard startSearch(
        workers,
        fixture.path("nope"),
        sortedOptions(),
        SearchOptions(pattern: "a\nb", fixed: true),
      )
    # The refused starts left the pool usable.
    var run =
      startSearch(workers, fixture.root, sortedOptions(), defaultSearchOptions("beta"))
    check drain(run).state == rsDone

  test "a missing root is reported":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let missing = fixture.path("nope")

    let res = searchTree(missing, "beta", sortedOptions())
    check res.state == rsDone
    check res.hits.len == 0
    check res.diagnostics.len == 1
    check "unable to read" in res.diagnostics[0]
    check missing in res.diagnostics[0]

  test "a handle can be moved":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\n")

    let workers = newPool(1)
    var first =
      startSearch(workers, fixture.root, sortedOptions(), defaultSearchOptions("beta"))
    var second = move first
    let outcome = drain(second)
    check outcome.state == rsDone
    check rows(outcome.hits) == @[("a.txt", 1, 0, "beta")]

  test "stop ends the run and the pool stays usable":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # Enough hits to fill the result queue, so the worker is blocked on it
    # when stop is called rather than racing to finish.
    for d in 0 ..< 9:
      for f in 0 ..< 1000:
        discard fixture.file("d" & $d & "/f" & $f, "beta\n")

    let workers = newPool(1)
    var stopped =
      startSearch(workers, fixture.root, sortedOptions(), defaultSearchOptions("beta"))
    let first = waitForHit(stopped)
    check first.len == 1
    stopped.stop()
    stopped.stop() # Idempotent
    let stoppedOutcome = drain(stopped)
    check stoppedOutcome.state == rsStopped
    check first.len + stoppedOutcome.hits.len < 9000

    var next =
      startSearch(workers, fixture.root, sortedOptions(), defaultSearchOptions("beta"))
    let nextOutcome = drain(next)
    check nextOutcome.state == rsDone
    check nextOutcome.hits.len == 9000

  when defined(posix):
    test "an unreadable file is a diagnostic and the rest is searched":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a.txt", "beta\n")
      discard fixture.file("denied.txt", "beta\n")
      let denied = fixture.path("denied.txt")
      doAssert chmod(denied.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o644))
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        let res = searchTree(fixture.root, "beta", sortedOptions())
        check rows(res.hits) == @[("a.txt", 1, 0, "beta")]
        check res.state == rsDone
        check res.diagnostics.len == 1
        check "unable to read" in res.diagnostics[0]

    test "a file read past maxHits keeps its diagnostic":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a.txt", "beta\n")
      discard fixture.file("b.txt", "beta\n")
      discard fixture.file("c.txt", "beta\n")
      let denied = fixture.path("b.txt")
      doAssert chmod(denied.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o644))
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        # b.txt is read only to look for a hit past the limit; c.txt has one.
        let cut = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 1)
        check rows(cut.hits) == @[("a.txt", 1, 0, "beta")]
        check cut.state == rsCut
        check cut.diagnostics.len == 1
        check "b.txt" in cut.diagnostics[0]

        # Without c.txt, the look finds nothing and the run ends as done.
        removeFile(fixture.path("c.txt"))
        let done = searchTree(fixture.root, "beta", sortedOptions(), maxHits = 1)
        check rows(done.hits) == @[("a.txt", 1, 0, "beta")]
        check done.state == rsDone
        check done.diagnostics.len == 1
        check "b.txt" in done.diagnostics[0]

  test "a file replaced by a link just before it is opened is not searched":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outside = newFixture()
    defer:
      outside.remove()
    discard fixture.file("victim.txt", "beta\n")
    discard outside.file("target.txt", "beta\n")
    var canLink = false
    try:
      discard fixture.symlink("probe-link", outside.path("target.txt"))
      removeFile(fixture.path("probe-link"))
      canLink = true
    except OSError:
      discard

    if canLink:
      let workers = newPool(1)
      openHold.store(true)
      openHeld.store(false)
      defer:
        openHold.store(false)
      var run = startSearch(
        workers, fixture.root, sortedOptions(), defaultSearchOptions("beta")
      )
      let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
      while not openHeld.load() and run.state() == rsRunning and getMonoTime() < deadline:
        sleep(1)
      check openHeld.load()
      # The walk has listed the file and the job is about to open it.
      removeFile(fixture.path("victim.txt"))
      createSymlink(outside.path("target.txt"), fixture.path("victim.txt"))
      openHold.store(false)
      let outcome = drain(run)
      check outcome.state == rsDone
      check outcome.hits.len == 0
      check outcome.diagnostics.len == 1
      check "victim.txt" in outcome.diagnostics[0]
    else:
      skip()

  test "a walk that follows links searches the files through them":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outside = newFixture()
    defer:
      outside.remove()
    discard fixture.file("real.txt", "beta\n")
    discard fixture.file("realdir/inside.txt", "beta\n")
    discard outside.file("o/out.txt", "beta\n")
    var canLink = false
    try:
      discard fixture.symlink("file-link", "real.txt")
      discard fixture.symlink("dir-link", "realdir")
      discard fixture.symlink("away", outside.path("o"))
      canLink = true
    except OSError:
      discard

    if canLink:
      let followed = [
        nativePath("away/out.txt"),
        nativePath("dir-link/inside.txt"),
        "file-link",
        "real.txt",
        nativePath("realdir/inside.txt"),
      ]
      for (sorted, threads) in [(true, 1), (false, 1), (false, 4)]:
        var walk = defaultWalkOptions()
        walk.sorted = sorted
        walk.followLinks = true
        let outcome = searchTree(fixture.root, "beta", walk, threads = threads)
        check outcome.state == rsDone
        check outcome.diagnostics.len == 0
        check rows(outcome.hits).mapIt(it[0]).sorted == @followed
        walk.followLinks = false
        let plain = searchTree(fixture.root, "beta", walk, threads = threads)
        check plain.diagnostics.len == 0
        check rows(plain.hits).mapIt(it[0]).sorted ==
          @["real.txt", nativePath("realdir/inside.txt")]
    else:
      skip()

  when defined(posix):
    test "the files below a directory replaced by a link are not searched":
      for parallel in [false, true]:
        let fixture = newFixture()
        defer:
          fixture.remove()
        let outside = newFixture()
        defer:
          outside.remove()
        discard fixture.file("d/victim.txt", "alpha\n")
        discard fixture.file("d/other.txt", "alpha\n")
        discard outside.file("victim.txt", "beta\n")

        let workers = newPool(if parallel: 2 else: 1)
        openHold.store(true)
        openHeld.store(false)
        defer:
          openHold.store(false)
        var walk = defaultWalkOptions()
        if not parallel:
          walk.sorted = true
        var run = startSearch(workers, fixture.root, walk, defaultSearchOptions("beta"))
        let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
        while not openHeld.load() and run.state() == rsRunning and
            getMonoTime() < deadline:
          sleep(1)
        check openHeld.load()
        # The walk listed the files of d and the job is about to open one.
        # Only an open below the walk root refuses the replaced parent.
        removeDir(fixture.path("d"))
        createSymlink(outside.root, fixture.path("d"))
        openHold.store(false)
        let outcome = drain(run)
        check outcome.state == rsDone
        check outcome.hits.len == 0
        check outcome.diagnostics.len == 2
        let messages = outcome.diagnostics.join("\n")
        check "d/victim.txt" in messages
        check "d/other.txt" in messages

  test "a run with no worker left is refused and says why":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\n")

    let workers = newPool(1)
    openHold.store(true)
    openHeld.store(false)
    defer:
      openHold.store(false)
    # Each run's job holds a worker at the open of the file, so every run
    # needs another worker until the extra-worker limit refuses one.
    var held: seq[SearchRun]
    var refusal = ""
    for i in 0 ..< 32:
      var run = startSearch(
        workers, fixture.root, sortedOptions(), defaultSearchOptions("beta")
      )
      if run.refused:
        check run.state() == rsDone
        check run.take(10).len == 0
        let diagnostics = run.diagnostics()
        check diagnostics.len == 1
        if diagnostics.len == 1:
          refusal = diagnostics[0].message
        break
      check run.state() == rsRunning
      held.add move(run)
    check held.len > 0
    check refusal == "not starting the run: the extra worker limit is reached"
    openHold.store(false)
    for run in held.mitems:
      let outcome = drain(run)
      check outcome.state == rsDone
      check outcome.hits.len == 1
      check not run.refused

suite "parallel search run":
  setup:
    isolateEnv()
  teardown:
    restoreEnv()

  test "a walker with helpers finds what one job does":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let total = mixedTree(fixture)

    let single = searchTree(fixture.root, "beta", sortedOptions())
    check single.state == rsDone
    check single.hits.len == total
    let expected = sortedRows(single.hits)
    for round in 0 ..< 5:
      for maxPerTake in [1000, 7]:
        let res = searchTree(fixture.root, "beta", threads = 4, maxPerTake = maxPerTake)
        check res.state == rsDone
        check grouped(res.groups)
        check sortedRows(res.hits) == expected
        check res.diagnostics.len == 0

  test "a printed run prints each group on its job as the caller would":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let total = mixedTree(fixture)
    # A file that streams in parts before it stops at a NUL, past the first
    # read so its hits stay.
    discard
      fixture.file("bin.txt", denseLines(3000) & "a".repeat(70_000) & "\n\0beta\n")
    let format = HitFormat(
      showPath: true, prefix: "r" & DirSep, lineNumber: true, column: true, crlf: true
    )

    proc printedByFile(
        groups: openArray[FileHits], jobPrinted: bool
    ): Table[string, string] =
      ## What each file prints, from the jobs' `printed` or from its lines.
      for group in groups:
        var text = ""
        if jobPrinted:
          check group.lines.len == 0
          check group.printed.len > 0
          text = group.printed
        else:
          check group.printed.len == 0
          for hit in group.lines:
            addHit(text, format, group.path, hit)
          if group.binaryStop:
            addBinaryStop(text, format, group.path, group.nulOffset)
        result.mgetOrPut(group.path, "").add text

    let single = searchTree(fixture.root, "beta", sortedOptions())
    check single.state == rsDone
    check single.hits.len == total + 3000
    let expected = printedByFile(single.groups, jobPrinted = false)
    check "binary file after match" in expected["bin.txt"]

    let workers = newPool(4)
    for maxPerTake in [1000, 7, 1]:
      var run = startPrintedSearch(
        workers,
        fixture.root,
        defaultWalkOptions(),
        defaultSearchOptions("beta"),
        format,
      )
      let res = drain(run, maxPerTake)
      check res.state == rsDone
      check grouped(res.groups)
      check res.groups.mapIt(it.count).foldl(a + b) == total + 3000
      check printedByFile(res.groups, jobPrinted = true) == expected

    # A sorted run searches on one job, which leaves the printing to the
    # caller's thread; so do `countLines` and `maxHits`, whose groups are
    # counted or cut under the lock.
    var sorted = startPrintedSearch(
      workers, fixture.root, sortedOptions(), defaultSearchOptions("beta"), format
    )
    let sortedRes = drain(sorted)
    check sortedRes.groups.allIt(it.printed.len == 0)
    check printedByFile(sortedRes.groups, jobPrinted = false) == expected
    var counting = defaultSearchOptions("beta")
    counting.countLines = true
    var counted =
      startPrintedSearch(workers, fixture.root, defaultWalkOptions(), counting, format)
    check drain(counted).groups.allIt(it.printed.len == 0)
    var limited = defaultSearchOptions("beta")
    limited.maxHits = 50
    var cut =
      startPrintedSearch(workers, fixture.root, defaultWalkOptions(), limited, format)
    let cutRes = drain(cut)
    check cutRes.state == rsCut
    check cutRes.hits.len == 50
    check cutRes.groups.allIt(it.printed.len == 0)

  test "a printed run leaves a group with a long line to the caller":
    # The caller's thread writes such a line as it is; printed on the job,
    # the group's text would be held twice.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let long = "beta" & "x".repeat(sendSize)
    discard fixture.file("long.txt", "beta 1\n" & long & "\nbeta 3\n")
    discard fixture.file("short.txt", "beta\n")
    var opts = defaultSearchOptions("beta")
    opts.maxLineBytes = high(int)
    let workers = newPool(4)
    var run = startPrintedSearch(
      workers, fixture.root, defaultWalkOptions(), opts, HitFormat(lineNumber: true)
    )
    let res = drain(run)
    check res.state == rsDone
    var longLines: seq[string]
    for group in res.groups:
      if group.path == "long.txt":
        check group.printed.len == 0
        for hit in group.lines:
          longLines.add hit.text
      else:
        check group.path == "short.txt"
        check group.lines.len == 0
        check group.printed == "1:beta\n"
    check longLines == @["beta 1", long, "beta 3"]

  test "an unsorted run on a pool of one thread walks and searches inline":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard mixedTree(fixture)

    let single = searchTree(fixture.root, "beta", sortedOptions())
    let res = searchTree(fixture.root, "beta", threads = 1)
    check res.state == rsDone
    check rows(res.hits).len == single.hits.len
    check grouped(res.groups)
    check sortedRows(res.hits) == sortedRows(single.hits)

  test "a sorted run keeps the walk order on a larger pool":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard mixedTree(fixture)

    let single = searchTree(fixture.root, "beta", sortedOptions())
    let res = searchTree(fixture.root, "beta", sortedOptions(), threads = 4)
    check res.state == rsDone
    check rows(res.hits) == rows(single.hits)

  test "a search job frees its state when it ends":
    # The closures of a job must not keep its searcher, with its buffers and
    # matcher, once the job is over: a pool that searches again and again
    # would hold more after each run. The state goes when the job returns,
    # which may be just after the run ends, so the count is waited for. Jobs
    # of earlier tests may still be counted, so it is read against the start.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let total = mixedTree(fixture)
    let before = liveSearchJobs.load()
    # A limit makes the jobs look for a hit past it with `stopAtFirst`; the
    # tree streams parts of its files through `flush`.
    for threads in [1, 4]:
      for maxHits in [0, 5]:
        let res = searchTree(fixture.root, "beta", threads = threads, maxHits = maxHits)
        if maxHits == 0:
          check res.state == rsDone
          check res.hits.len == total
        else:
          check res.state == rsCut
          check res.hits.len == maxHits
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while liveSearchJobs.load() > before and getMonoTime() < deadline:
      sleep(1)
    check liveSearchJobs.load() <= before

  test "a parallel run honors the ignore files of each directory":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file(".gitignore", "*.log\n/build/\n")
    discard fixture.file(".ignore", "skip/\n")
    discard fixture.file("sub/.rgignore", "*.tmp\n")
    discard fixture.file(".hidden", "beta\n")
    discard fixture.file("keep.txt", "beta\n")
    discard fixture.file("drop.log", "beta\n")
    discard fixture.file("build/inside.txt", "beta\n")
    discard fixture.file("skip/inside.txt", "beta\n")
    discard fixture.file("sub/a.txt", "beta\n")
    discard fixture.file("sub/drop.tmp", "beta\n")
    discard fixture.file("sub/deep/b.txt", "beta\n")
    discard fixture.gitDir("nested/.git")
    discard fixture.file("nested/.gitignore", "*.txt\n!keep.txt\n")
    discard fixture.file("nested/a.txt", "beta\n")
    discard fixture.file("nested/keep.txt", "beta\n")
    discard fixture.file("nested/c.nim", "beta\n")

    let single = searchTree(fixture.root, "beta", sortedOptions())
    check single.state == rsDone
    check single.hits.len > 0
    let expected = sortedRows(single.hits)

    for threads in [2, 4]:
      for round in 0 ..< 3:
        checkpoint "threads " & $threads & ", round " & $round
        let res = searchTree(fixture.root, "beta", threads = threads)
        check res.state == rsDone
        check grouped(res.groups)
        check sortedRows(res.hits) == expected
        check res.diagnostics.len == 0

  test "maxHits keeps exactly the limit across jobs":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard mixedTree(fixture)
    let all = searchTree(fixture.root, "beta", sortedOptions())
    let total = all.hits.len
    let allRows = toHashSet(rows(all.hits))

    for round in 0 ..< 3:
      let exact = searchTree(fixture.root, "beta", threads = 4, maxHits = total)
      check exact.state == rsDone
      check exact.hits.len == total

      for limit in [total - 1, 9000, 4600, 2049, 1500, 300, 5, 1]:
        let cut = searchTree(fixture.root, "beta", threads = 4, maxHits = limit)
        check cut.state == rsCut
        check cut.hits.len == limit
        check grouped(cut.groups)
        for row in rows(cut.hits):
          check row in allRows

  test "an error in one file leaves the rest to be searched":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for d in 0 ..< 20:
      for f in 0 ..< 20:
        discard fixture.file("d" & $d & "/f" & $f, "beta\n")
    discard fixture.file("d3/fault.txt", "beta\n")
    searchFault.store(true)
    defer:
      searchFault.store(false)
    for threads in [1, 4]:
      let outcome = searchTree(fixture.root, "beta", threads = threads)
      check outcome.state == rsDone
      check outcome.hits.len == 400
      check outcome.diagnostics.len == 1
      if outcome.diagnostics.len == 1:
        check "d3" / "fault.txt" in outcome.diagnostics[0]
        check "while searching" in outcome.diagnostics[0]

  test "a line over the read limit is a diagnostic and the run goes on":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("huge.txt", "beta\n" & "a".repeat(16 * 1024 * 1024) & "beta\n")
    discard fixture.file("ok.txt", "beta\n")

    for walk in [sortedOptions(), defaultWalkOptions()]:
      for threads in [1, 2]:
        checkpoint "sorted " & $walk.sorted & ", threads " & $threads
        let res = searchTree(fixture.root, "beta", walk, threads = threads)
        check res.state == rsDone
        check res.hits.len == 2
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check "line too long" in res.diagnostics[0]
          check "huge.txt" in res.diagnostics[0]
        check res.warnings.len == 0

  test "a run keeps at most the message limit":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for d in 0 ..< 6:
      discard fixture.file("d" & $d & "/fault.txt", "beta\n")

    searchFault.store(true)
    defer:
      searchFault.store(false)
    testMessageLimit.store(3)
    defer:
      testMessageLimit.store(0)
    let res = searchTree(fixture.root, "beta", threads = 1)
    check res.state == rsDone
    check res.hits.len == 0
    check res.diagnostics.len == 3

  when defined(posix):
    test "links that lead nowhere do not push a failure past the message limit":
      let fixture = newFixture()
      defer:
        fixture.remove()
      for i in 0 ..< 4:
        discard fixture.symlink("a" & $i, "missing")
      discard fixture.file("z/fault.txt", "beta\n")

      searchFault.store(true)
      defer:
        searchFault.store(false)
      testMessageLimit.store(2)
      defer:
        testMessageLimit.store(0)
      for (sorted, threads) in [(true, 1), (false, 2)]:
        checkpoint "sorted " & $sorted & ", threads " & $threads
        var walk = defaultWalkOptions()
        walk.sorted = sorted
        walk.followLinks = true
        let res = searchTree(fixture.root, "beta", walk, threads = threads)
        check res.state == rsDone
        check res.diagnostics.countIt(it.kind == dkBrokenLink) == 2
        check res.diagnostics.countIt(it.kind == dkFailure) == 1

  test "a file bigger than the result queue streams to the end":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # The queue holds 8192 hits. This file alone fills it, so its job owns
    # the queue and waits for space while the other jobs have hits to hand
    # over.
    let dense = 20_000
    discard fixture.file("big.txt", denseLines(dense))
    for i in 0 ..< 200:
      discard fixture.file("d" & $(i mod 4) & "/f" & $i & ".txt", "beta\nzero\n")
    let total = dense + 200
    let single = searchTree(fixture.root, "beta", sortedOptions())
    check single.state == rsDone
    check single.hits.len == total
    let expected = sortedRows(single.hits)

    for maxPerTake in [1, 97, 1000]:
      let res = searchTree(fixture.root, "beta", threads = 4, maxPerTake = maxPerTake)
      check res.state == rsDone
      check res.hits.len == total
      check grouped(res.groups)
      check sortedRows(res.hits) == expected
      var big = 0
      for hit in res.hits:
        if hit.path == "big.txt":
          inc big
      check big == dense

  test "the queue is bounded by hits, whatever the size of a push":
    # Files that go over whole, in a batch of their own, and files whose jobs
    # own the queue while they wait for space.
    for (fileCount, perFile) in [(40, 1500), (4, 12_000)]:
      let fixture = newFixture()
      defer:
        fixture.remove()
      for i in 0 ..< fileCount:
        discard fixture.file("f" & $i & ".txt", denseLines(perFile))

      let workers = newPool(4)
      var run = startSearch(
        workers, fixture.root, defaultWalkOptions(), defaultSearchOptions("beta")
      )
      let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
      while queuedHits(run).hits < 8192 and getMonoTime() < deadline:
        sleep(1)
      # Nobody drains, so a job that ignored the limit would go on filling
      # the queue. The push that reaches the limit goes in whole.
      sleep(300)
      check queuedHits(run).hits in 8192 ..< 8192 + 2048

      let res = drain(run, maxPerTake = 333)
      check res.state == rsDone
      check res.hits.len == fileCount * perFile
      check grouped(res.groups)
      check queuedHits(run) == (0, 0)

  test "a fault after a part was handed over gives the queue back":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("fault.txt", denseLines(6000))
    for i in 0 ..< 40:
      discard fixture.file("f" & $i & ".txt", denseLines(300))

    partFault.store(true)
    defer:
      partFault.store(false)
    for round in 0 ..< 10:
      let res = searchTree(fixture.root, "beta", threads = 4)
      check res.state == rsDone
      check grouped(res.groups)
      var others = 0
      for hit in res.hits:
        if hit.path != "fault.txt":
          inc others
      check others == 40 * 300
      # The part went out before the fault.
      check res.hits.len - others == 2048
      check res.diagnostics.len == 1

  test "a fault under countLines keeps what the file counted":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("fault.txt", denseLines(6000))
    for i in 0 ..< 40:
      discard fixture.file("f" & $i & ".txt", denseLines(300))

    # The searcher tells the run every 2048 counted lines, or every 256 in
    # an inline run, and the fault comes with the first of these.
    partFault.store(true)
    defer:
      partFault.store(false)
    for (threads, counted) in [(1, 256), (4, 2048)]:
      checkpoint "threads " & $threads
      let res = searchTree(fixture.root, "beta", threads = threads, countLines = true)
      check res.state == rsDone
      check res.diagnostics.len == 1
      var faulty = 0
      var others = 0
      for group in res.groups:
        if group.path == "fault.txt":
          inc faulty
          check group.count == counted
          check not group.binaryStop
        else:
          check group.count == 300
          inc others
      check faulty == 1
      check others == 40

  test "files with few long lines go over whole until the run holds much":
    let line = "beta " & repeat('x', 100_000) & "\n"
    let fixture = newFixture()
    defer:
      fixture.remove()
    const fileCount = 16
    for i in 0 ..< fileCount:
      discard fixture.file("f" & $i & ".txt", repeat(line, 25))

    proc parts(fixture: Fixture): int =
      var opts = defaultSearchOptions("beta")
      opts.maxLineBytes = high(int)
      let workers = newPool(4)
      let before = partsStreamed.load()
      var run = startSearch(workers, fixture.root, defaultWalkOptions(), opts)
      let res = drain(run)
      check res.state == rsDone
      check res.hits.len == fileCount * 25
      check grouped(res.groups)
      partsStreamed.load() - before

    check parts(fixture) == 0
    defer:
      testHeldTextBytes.store(0)
    # Four jobs hold at most 10 MB at once, and the tree is 40 MB, so only
    # text that is not given back after a file reaches this limit.
    testHeldTextBytes.store(16 * 1024 * 1024)
    check parts(fixture) == 0
    testHeldTextBytes.store(1)
    # 2.5 MB a file: two looks, and each hands a part over.
    check parts(fixture) == fileCount * 2

  test "the text of whole long lines is bounded too":
    const
      lineBytes = 64 * 1024
      mib = 1024 * 1024
      perFile = 60
    let line = "beta " & repeat('x', lineBytes - 5) & "\n"
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 6:
      discard fixture.file("f" & $i & ".txt", repeat(line, perFile))

    # The run streams as soon as a job holds 1 MiB.
    testHeldTextBytes.store(1)
    defer:
      testHeldTextBytes.store(0)
    for threads in [1, 4]:
      let workers = newPool(threads)
      var opts = defaultSearchOptions("beta")
      opts.maxLineBytes = high(int)
      var run = startSearch(workers, fixture.root, defaultWalkOptions(), opts)
      let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
      while queuedHits(run).bytes < 4 * mib and getMonoTime() < deadline:
        sleep(1)
      sleep(300)
      # A file goes over in parts of 1 MiB, and the queue takes one part past
      # its 4 MiB. Without the first limit a push would be a whole file.
      check queuedHits(run).bytes in 4 * mib .. 5 * mib + lineBytes

      let res = drain(run, maxPerTake = 7)
      check res.state == rsDone
      check res.hits.len == 6 * perFile
      check grouped(res.groups)
      check queuedHits(run) == (0, 0)

  test "the walker alone finishes a run whose helpers get no worker":
    let busy = newFixture()
    defer:
      busy.remove()
    stuckTree(busy)
    let fixture = newFixture()
    defer:
      fixture.remove()
    # More files than the path queue holds (1024), so the walker has to
    # search while it walks, and then empty the queue by itself.
    for i in 0 ..< 3000:
      discard fixture.file("d" & $(i mod 5) & "/f" & $i & ".txt", "beta\n")

    let workers = newPool(2)
    # Both workers of the pool end up waiting for queue space in a run that
    # is not drained. The next run gets one replacement, which the walker
    # takes; its helper waits for a worker that never comes free.
    var blocker = startSearch(
      workers, busy.root, defaultWalkOptions(), defaultSearchOptions("beta")
    )
    sleep(500)
    var run = startSearch(
      workers, fixture.root, defaultWalkOptions(), defaultSearchOptions("beta")
    )
    let outcome = drain(run)
    check outcome.state == rsDone
    check outcome.hits.len == 3000
    check grouped(outcome.groups)
    check outcome.diagnostics.len == 0

    blocker.stop()
    check drain(blocker).state == rsStopped

  test "the worker limit counts walkers, not helpers":
    let busy = newFixture()
    defer:
      busy.remove()
    stuckTree(busy)
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard mixedTree(fixture)
    let expected = sortedRows(searchTree(fixture.root, "beta", sortedOptions()).hits)

    let workers = newPool(2)
    block:
      # Runs that nobody drains keep their workers. Each new run's walker
      # gets a worker, a replacement when none is idle, while helpers only
      # take a worker that no walker waits for. The pool's two workers and
      # eight replacements serve ten jobs: ten walkers, or nine and the
      # first run's helper when it picks a worker before the second run
      # starts. The next run is refused.
      var runs: seq[SearchRun]
      var refusal: seq[Diagnostic]
      for i in 0 ..< 12:
        var run = startSearch(
          workers, busy.root, defaultWalkOptions(), defaultSearchOptions("beta")
        )
        let messages = run.diagnostics()
        if messages.len > 0:
          check run.state() == rsDone
          check run.take(10).len == 0
          refusal = messages
          break
        runs.add move(run)
      check runs.len in 9 .. 10
      check refusal.len == 1
      if refusal.len == 1:
        check "worker limit" in refusal[0]
      for run in runs:
        check run.state() == rsRunning

    # Dropping the handles stops their jobs, and the helpers that never got
    # a worker find their runs over and leave, so the pool serves again.
    sleep(1000)
    var next = startSearch(
      workers, fixture.root, defaultWalkOptions(), defaultSearchOptions("beta")
    )
    let outcome = drain(next)
    check outcome.state == rsDone
    check grouped(outcome.groups)
    check sortedRows(outcome.hits) == expected

  test "waiting helpers do not use up the replacements":
    let busy = newFixture()
    defer:
      busy.remove()
    stuckTree(busy)
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\n")

    # Large enough that one run's helpers outnumber the eight replacements.
    let workers = newPool(10)
    # Two runs that nobody drains. The first one's helpers block, and the
    # second one's helpers stay queued while its walker blocks too.
    var first = startSearch(
      workers, busy.root, defaultWalkOptions(), defaultSearchOptions("beta")
    )
    sleep(500)
    var second = startSearch(
      workers, busy.root, defaultWalkOptions(), defaultSearchOptions("beta")
    )
    sleep(500)
    # A worker that ends one of these must not pick up a queued helper and
    # block, or the replacements run out.
    for i in 0 ..< 30:
      var run = startSearch(
        workers, fixture.root, defaultWalkOptions(), defaultSearchOptions("beta")
      )
      let outcome = drain(run)
      check outcome.state == rsDone
      check outcome.hits.len == 1
      check outcome.diagnostics.len == 0
      sleep(5)
    # The queued helpers still get their turn, and both runs end whole.
    let firstEnd = drain(first)
    check firstEnd.state == rsDone
    check firstEnd.hits.len == 9000
    let secondEnd = drain(second)
    check secondEnd.state == rsDone
    check secondEnd.hits.len == 9000

  test "a pool clamps its size":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt", "beta\n")
    for size in [low(int), 0, high(int)]:
      let workers = newPool(size)
      var run = startSearch(
        workers, fixture.root, sortedOptions(), defaultSearchOptions("beta")
      )
      check drain(run).hits.len == 1

  test "a missing root is reported on a walker with helpers":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let missing = fixture.path("nope")
    let res = searchTree(missing, "beta", threads = 4)
    check res.state == rsDone
    check res.hits.len == 0
    check res.diagnostics.len == 1
    if res.diagnostics.len == 1:
      check missing in res.diagnostics[0]

  when defined(posix):
    test "an unreadable directory is reported on a walker with helpers":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard mixedTree(fixture)
      discard fixture.file("locked/inside.txt", "beta\n")
      let locked = fixture.path("locked")
      doAssert chmod(locked.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(locked.cstring, Mode(0o755))
      if geteuid() == 0:
        skip() # root can read the directory anyway
      else:
        let single = searchTree(fixture.root, "beta", sortedOptions())
        let res = searchTree(fixture.root, "beta", threads = 4)
        check res.state == rsDone
        check sortedRows(res.hits) == sortedRows(single.hits)
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check "locked" in res.diagnostics[0]

  test "stops, drops and cuts at random points lose nothing":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard mixedTree(fixture)
    let all = searchTree(fixture.root, "beta", sortedOptions())
    let total = all.hits.len
    let expected = sortedRows(all.hits)
    let allRows = toHashSet(rows(all.hits))

    let seed = block:
      let text = getEnv("SHIRABE_SEED")
      if text.len > 0:
        parseInt(text)
      else:
        20261124
    var rng = initRand(seed)
    let workers = newPool(4)
    for round in 0 ..< 200:
      checkpoint "seed " & $seed & ", round " & $round
      var opts = defaultSearchOptions("beta")
      let action = rng.rand(3)
      if action == 3:
        opts.maxHits = rng.rand(1 .. total + 10)
      var run = startSearch(workers, fixture.root, defaultWalkOptions(), opts)
      case action
      of 0:
        let res = drain(run, maxPerTake = rng.rand(1 .. 2000))
        check res.state == rsDone
        check grouped(res.groups)
        check sortedRows(res.hits) == expected
        check res.diagnostics.len == 0
      of 1:
        var groups: seq[FileHits]
        for i in 0 ..< rng.rand(0 .. 20):
          groups.add run.take(rng.rand(1 .. 300))
          if rng.rand(3) == 0:
            sleep(1)
        # Long enough, now and then, for the jobs to fill the queue and wait.
        sleep(rng.rand(0 .. 10))
        run.stop()
        check run.settle(10_000)
        let res = drain(run)
        groups.add res.groups
        let taken = pathHits(groups)
        check res.state in {rsStopped, rsDone}
        if res.state == rsDone:
          check sortedRows(taken) == expected
        check grouped(groups)
        check toHashSet(rows(taken)).len == taken.len
        for row in rows(taken):
          check row in allRows
        check res.diagnostics.len == 0
      of 2:
        # The handle is dropped with work left; `=destroy` stops the run.
        for i in 0 ..< rng.rand(0 .. 5):
          discard run.take(rng.rand(1 .. 300))
        sleep(rng.rand(0 .. 10))
      else:
        let res = drain(run, maxPerTake = rng.rand(1 .. 2000))
        check grouped(res.groups)
        if opts.maxHits >= total:
          check res.state == rsDone
          check res.hits.len == total
        else:
          check res.state == rsCut
          check res.hits.len == opts.maxHits
        check res.diagnostics.len == 0

    let last = searchTree(fixture.root, "beta", threads = 4)
    check last.state == rsDone
    check sortedRows(last.hits) == expected

suite "global ignore":
  setup:
    isolateEnv()
  teardown:
    restoreEnv()

  test "the worker reads the configured global ignore file":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file("keep.txt", "beta\n")
    discard fixture.file("drop.log", "beta\n")

    let env = newFixture("shirabe-search-env-")
    defer:
      env.remove()
    discard env.dir("xdg/git")
    discard env.file("xdg/git/ignore", "*.log\n")

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    # A sorted run walks and searches on one job; a pool of two threads
    # walks and searches on a team of jobs.
    for walk in [sortedOptions(), defaultWalkOptions()]:
      for threads in [1, 2]:
        checkpoint "sorted " & $walk.sorted & ", threads " & $threads
        let res = searchTree(fixture.root, "beta", walk, threads = threads)
        check rows(res.hits) == @[("keep.txt", 1, 0, "beta")]
        check res.state == rsDone
        check res.warnings.len == 0

  test "global config warnings are carried on the run":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file("a.txt", "beta\n")

    let env = newFixture("shirabe-search-env-")
    defer:
      env.remove()
    discard env.file("xdg/git/config", "bad line without section\n")

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    for walk in [sortedOptions(), defaultWalkOptions()]:
      for threads in [1, 2]:
        checkpoint "sorted " & $walk.sorted & ", threads " & $threads
        let res = searchTree(fixture.root, "beta", walk, threads = threads)
        check res.hits.len == 1
        check res.state == rsDone
        check res.diagnostics.len == 0
        check res.warnings.len == 1
        check "bad config line" in res.warnings[0]

  test "a config over 1 MiB is a warning and the run goes on":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file("a.txt", "beta\n")

    let env = newFixture("shirabe-search-env-")
    defer:
      env.remove()
    discard env.file(
      "xdg/git/config",
      "[core]\n\texcludesFile = " & env.path("xdg/git/ignore") & "\n" &
        "#".repeat(1024 * 1024),
    )

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    for walk in [sortedOptions(), defaultWalkOptions()]:
      for threads in [1, 2]:
        checkpoint "sorted " & $walk.sorted & ", threads " & $threads
        let res = searchTree(fixture.root, "beta", walk, threads = threads)
        check res.hits.len == 1
        check res.state == rsDone
        check res.diagnostics.len == 0
        check res.warnings.len == 1
        if res.warnings.len == 1:
          check "config file too large" in res.warnings[0]
