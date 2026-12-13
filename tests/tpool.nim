## Tests the files run handle: draining, limits, stopping, reuse, and
## diagnostics from the worker.

import
  std/[algorithm, atomics, monotimes, os, random, sequtils, strutils, times, unittest]
when defined(posix):
  import std/posix
import shirabe/ignore/stack
import support/diagtext
import shirabe/pool
import shirabe/walk
import support/fixture
import support/processenv

type RunOutcome = object
  paths: seq[string]
  state: RunState
  diagnostics: seq[Diagnostic]
  warnings: seq[string]

const drainTimeoutMs = 30_000
  ## A run that goes this long without a path or an end is a hang, not a
  ## slow machine.

proc drain(
    run: var FilesRun, maxPerTake = 1000, timeoutMs = drainTimeoutMs
): RunOutcome =
  ## Drains until the run reports a terminal state, failing the wait instead
  ## of hanging the suite: a run still going `timeoutMs` after its start or
  ## its last path comes back as `rsRunning`. The wait is read off the clock,
  ## since `wait` gives up after about 1 ms, which may be much longer (about
  ## 15 ms on Windows).
  let timeout = initDuration(milliseconds = timeoutMs)
  var deadline = getMonoTime() + timeout
  while true:
    let batch = run.take(maxPerTake)
    result.paths.add batch
    if batch.len > 0:
      deadline = getMonoTime() + timeout
      continue
    let current = run.state()
    if current != rsRunning:
      result.state = current
      result.diagnostics = run.diagnostics()
      result.warnings = run.warnings()
      return
    if getMonoTime() >= deadline:
      result.state = rsRunning
      result.diagnostics = run.diagnostics()
      result.warnings = run.warnings()
      return
    run.wait()

proc waitForTake(run: var FilesRun, max: int, timeoutMs = drainTimeoutMs): seq[string] =
  ## Waits until at least one path can be taken, or the run ends. The wait
  ## is read off the clock, as in `drain`.
  let deadline = getMonoTime() + initDuration(milliseconds = timeoutMs)
  while true:
    result = run.take(max)
    if result.len > 0 or run.state() != rsRunning or getMonoTime() >= deadline:
      return
    run.wait()

proc runFiles(
    root: string,
    opts = defaultWalkOptions(),
    maxFiles = -1,
    threads = 1,
    maxPerTake = 1000,
): RunOutcome =
  let workers = newPool(threads)
  var run = startFiles(workers, root, opts, maxFiles)
  result = drain(run, maxPerTake)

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

template checkPaths(actual, expected: untyped) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    let a = @actual
    let e = @expected
    if a != e:
      checkpoint "actual: " & $a
      checkpoint "wanted: " & $e
    check a == e

var
  envSnapshot: ProcessEnvSnapshot
  envScratch: Fixture

template isolateEnv() =
  ## Keeps the process's global git configuration out of every run.
  envSnapshot = saveProcessEnv()
  envScratch = newFixture("shirabe-pool-env-")
  isolateProcessEnv(envScratch)

template restoreEnv() =
  restoreProcessEnv(envSnapshot)
  envScratch.remove()

suite "files run":
  setup:
    isolateEnv()
  teardown:
    restoreEnv()

  test "a root with a NUL byte is refused on every pool":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    for threads in [1, 4]:
      for sorted in [false, true]:
        var opts = defaultWalkOptions()
        opts.sorted = sorted
        let workers = newPool(threads)
        var run = startFiles(workers, fixture.root & "\0suffix", opts, -1)
        let res = drain(run)
        check res.state == rsDone
        check res.paths.len == 0
        check res.diagnostics.len == 1
        check "NUL byte" in res.diagnostics[0]

  test "lists a tree and finishes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    discard fixture.file("sub/deep.txt")
    discard fixture.file("sub/more/leaf.txt")
    discard fixture.file(".hidden")

    let res = runFiles(fixture.root, sortedOptions())
    checkPaths(
      res.paths,
      [nativePath("a.txt"), nativePath("sub/deep.txt"), nativePath("sub/more/leaf.txt")],
    )
    check res.state == rsDone
    check res.diagnostics.len == 0

  test "a sorted run walks a deep tree on a worker":
    # A worker has a small stack, so a walk that recursed per directory
    # overflowed it. macOS and Windows cap a path well below this depth.
    when defined(linux):
      let fixture = newFixture()
      defer:
        fixture.remove()
      var rel = "a"
      for _ in 1 ..< 1500:
        rel.add "/a"
      discard fixture.file(rel & "/leaf.txt")

      let res = runFiles(fixture.root, sortedOptions())
      checkPaths(res.paths, [nativePath(rel & "/leaf.txt")])
      check res.state == rsDone
      check res.diagnostics.len == 0
    else:
      skip()

  test "hidden entries follow the option":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file(".hidden")
    discard fixture.file(".hiddendir/inside.txt")
    discard fixture.file("visible.txt")

    var opts = sortedOptions()
    checkPaths(runFiles(fixture.root, opts).paths, ["visible.txt"])

    opts.hidden = true
    checkPaths(
      runFiles(fixture.root, opts).paths,
      [".hidden", nativePath(".hiddendir/inside.txt"), "visible.txt"],
    )

  test "take hands out at most max and never loses a path":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 600:
      discard fixture.file("d" & $(i mod 3) & "/f" & $i & ".txt")

    let expected = directWalk(fixture.root, sortedOptions())
    let res = runFiles(fixture.root, sortedOptions(), maxPerTake = 7)
    checkPaths(res.paths, expected)
    check res.state == rsDone

    let workers = newPool(1)
    var run = startFiles(workers, fixture.root, sortedOptions(), -1)
    check run.take(0).len == 0
    let head = waitForTake(run, 3)
    check head.len == 3
    checkPaths(head & drain(run, maxPerTake = 11).paths, expected)

  test "globs pick the files of a parallel run":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 60:
      discard fixture.file(
        "d" & $(i mod 4) & "/f" & $i & (if i mod 2 == 0: ".nim" else: ".txt")
      )

    var opts = defaultWalkOptions()
    opts.globs = @["*.nim", "!d2"]
    var sorted = opts
    sorted.sorted = true
    let expected = directWalk(fixture.root, sorted)
    check expected.len == 15
    var res = runFiles(fixture.root, opts, threads = 4)
    res.paths.sort()
    checkPaths(res.paths, expected)
    check res.state == rsDone

  test "a bad glob raises before the run starts, sorted or not":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.nim")

    for threads in [1, 4]:
      let workers = newPool(threads)
      for sorted in [false, true]:
        checkpoint "threads: " & $threads & ", sorted: " & $sorted
        var opts = defaultWalkOptions()
        opts.sorted = sorted
        opts.globs = @["*.nim", "a["]
        expect GlobError:
          discard workers.startFiles(fixture.root, opts, 0)

  test "cut at maxFiles":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for name in ["a.txt", "b.txt", "c.txt", "d.txt", "e.txt"]:
      discard fixture.file(name)

    let res = runFiles(fixture.root, sortedOptions(), maxFiles = 3)
    checkPaths(res.paths, ["a.txt", "b.txt", "c.txt"])
    check res.state == rsCut
    check res.diagnostics.len == 0

  test "a tree of exactly maxFiles files is not cut":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for name in ["a.txt", "b.txt", "c.txt"]:
      discard fixture.file(name)

    let res = runFiles(fixture.root, sortedOptions(), maxFiles = 3)
    checkPaths(res.paths, ["a.txt", "b.txt", "c.txt"])
    check res.state == rsDone

  when defined(posix):
    test "diagnostics before a cut are visible when it is reported":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a/inside.txt")
      for name in ["b1.txt", "b2.txt", "b3.txt", "b4.txt", "b5.txt"]:
        discard fixture.file(name)
      let denied = fixture.path("a")
      doAssert chmod(denied.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o755))
      if geteuid() == 0:
        skip() # root can read the directory anyway
      else:
        # The message once reached the run only after the cut was visible;
        # that window is too short to hit reliably, so this pins the result.
        let res = runFiles(fixture.root, sortedOptions(), maxFiles = 3)
        checkPaths(res.paths, ["b1.txt", "b2.txt", "b3.txt"])
        check res.state == rsCut
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check denied in res.diagnostics[0]

  test "stop after the end keeps the final state":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for name in ["a.txt", "b.txt", "c.txt"]:
      discard fixture.file(name)

    let workers = newPool(1)
    var done = startFiles(workers, fixture.root, sortedOptions(), -1)
    check drain(done).state == rsDone
    done.stop()
    check done.state() == rsDone

    var cut = startFiles(workers, fixture.root, sortedOptions(), 2)
    check drain(cut).state == rsCut
    cut.stop()
    check cut.state() == rsCut

  test "stop ends the run and the pool stays usable":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # More files than the bounded queue holds, so the worker is still
    # walking (or waiting for queue space) when stop is called.
    for d in 0 ..< 17:
      for f in 0 ..< 1000:
        discard fixture.file("d" & $d & "/f" & $f)
    let all = directWalk(fixture.root, sortedOptions())

    let workers = newPool(1)
    var stopped = startFiles(workers, fixture.root, sortedOptions(), -1)
    sleep(1000)
    stopped.stop()
    stopped.stop() # Idempotent
    # The job that was walking ends without anyone taking its paths.
    check stopped.settle(10_000)
    check stopped.settle(high(int)) # Waits without a deadline, no overflow
    check stopped.filesRunDebug().pending == 0
    let stoppedOutcome = drain(stopped)
    check stoppedOutcome.state == rsStopped
    check stoppedOutcome.paths.len > 0
    check stoppedOutcome.paths.len < all.len

    var next = startFiles(workers, fixture.root, sortedOptions(), -1)
    let nextOutcome = drain(next)
    check nextOutcome.state == rsDone
    checkPaths(nextOutcome.paths, all)

  test "settle reports false while a job is still going":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("stuck/f")

    walkHold.store(true)
    defer:
      walkHold.store(false)

    let workers = newPool(2)
    var run = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while run.filesRunDebug().pending == 0 and getMonoTime() < deadline:
      sleep(1)
    check run.filesRunDebug().pending > 0
    check not run.settle(0)
    check run.state() == rsRunning

    walkHold.store(false)
    let outcome = drain(run)
    check outcome.state == rsDone

  test "the worker limit and a dropped handle":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for d in 0 ..< 17:
      for f in 0 ..< 1000:
        discard fixture.file("d" & $d & "/f" & $f)
    let all = directWalk(fixture.root, sortedOptions())

    let workers = newPool(1)
    block:
      # Nine undrained runs keep every worker, including the replacements
      # the pool adds, busy on a full queue.
      var runs: array[9, FilesRun]
      for i in 0 ..< runs.len:
        runs[i] = startFiles(workers, fixture.root, defaultWalkOptions(), -1)

      var refused = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
      check refused.state() == rsDone
      check refused.take(10).len == 0
      let messages = refused.diagnostics()
      check messages.len == 1
      check "worker limit" in messages[0]

    # Dropping the nine handles must stop their workers, so a later run is
    # served instead of refused.
    sleep(1000)
    var next = startFiles(workers, fixture.root, sortedOptions(), -1)
    let outcome = drain(next)
    check outcome.state == rsDone
    checkPaths(outcome.paths, all)

  test "concurrent runs on one pool stay separate":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 300:
      discard fixture.file("d" & $(i mod 4) & "/f" & $i & ".txt")
    let all = directWalk(fixture.root, sortedOptions())

    let workers = newPool(2)
    var first = startFiles(workers, fixture.root, sortedOptions(), -1)
    var second = startFiles(workers, fixture.root, sortedOptions(), -1)
    let firstOutcome = drain(first)
    let secondOutcome = drain(second)
    for outcome in [firstOutcome, secondOutcome]:
      check outcome.state == rsDone
      checkPaths(outcome.paths, all)

  test "one pool serves repeated runs":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    discard fixture.file("b/c.txt")
    let all = directWalk(fixture.root, sortedOptions())

    let workers = newPool(2)
    for i in 0 ..< 3:
      var run = startFiles(workers, fixture.root, sortedOptions(), -1)
      let outcome = drain(run)
      check outcome.state == rsDone
      checkPaths(outcome.paths, all)

  test "a handle can be moved":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")

    let workers = newPool(1)
    var first = startFiles(workers, fixture.root, sortedOptions(), -1)
    var second = move first
    let outcome = drain(second)
    check outcome.state == rsDone
    checkPaths(outcome.paths, ["a.txt"])

  test "a missing root is reported":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let missing = fixture.path("nope")
    let res = runFiles(missing, sortedOptions())
    check res.state == rsDone
    check res.paths.len == 0
    check res.diagnostics.len == 1
    check "unable to read" in res.diagnostics[0]
    check missing in res.diagnostics[0]

  when defined(posix):
    test "an unreadable directory is reported":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a.txt")
      discard fixture.file("denied/b.txt")
      let denied = fixture.path("denied")
      doAssert chmod(denied.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o755))
      if geteuid() == 0:
        skip() # root can read the directory anyway
      else:
        let res = runFiles(fixture.root, sortedOptions())
        checkPaths(res.paths, ["a.txt"])
        check res.state == rsDone
        check res.diagnostics.len == 1
        check "unable to read" in res.diagnostics[0]
        check denied in res.diagnostics[0]

proc sortedPaths(paths: seq[string]): seq[string] =
  result = paths
  result.sort()

proc layeredTree(fixture: Fixture) =
  ## A tree whose answer depends on the ignore files of several directories,
  ## including a nested repository that drops the outer `.gitignore`.
  discard fixture.gitDir()
  discard fixture.file(".gitignore", "*.log\n/build/\n!keep.log\n")
  discard fixture.file(".ignore", "scratch/\n")
  discard fixture.file(".rgignore", "ri.txt\n")
  discard fixture.file("top.txt")
  discard fixture.file("keep.log")
  discard fixture.file("drop.log")
  discard fixture.file("build/a.txt")
  discard fixture.file("build/sub/b.txt")
  discard fixture.file(".hidden")
  discard fixture.file(".hdir/inside.txt")
  discard fixture.file("src/a.nim")
  discard fixture.file("src/b.log")
  discard fixture.file("src/scratch/c.txt")
  discard fixture.file("src/ri.txt")
  discard fixture.file("src/deep/.ignore", "local.txt\n")
  discard fixture.file("src/deep/local.txt")
  discard fixture.file("src/deep/keep.txt")
  discard fixture.gitDir("nested/.git")
  discard fixture.file("nested/.gitignore", "*.txt\n!keep.txt\n")
  discard fixture.file("nested/a.txt")
  discard fixture.file("nested/keep.txt")
  discard fixture.file("nested/b.nim")
  discard fixture.file("nested/outer.log")
  when defined(posix):
    try:
      discard fixture.symlink("link.txt", "top.txt")
      discard fixture.symlink("linkdir", "src")
      discard fixture.fifo("pipe")
    except OSError:
      discard

const
  randomNames = [
    "a", "b", "foo", "bar", "gen", "logs", "sub", "deep", "x.txt", "y.log", "z.txt",
    "a.txt", "keep.bak", "keep.log", ".hidden", "ri.txt",
  ]
  randomPatterns = [
    "a", "b", "*.txt", "*.log", "a*", "?o", "[ab]", "gen/", "/a", "sub/a", "**/bar",
    "logs/**", "!a", "!*.txt", "!keep.log", "!gen/", "**/gen", "!.hidden",
  ]

proc randomTree(rng: var Rand, fixture: Fixture) =
  var dirs = @[""]
  for _ in 0 ..< rng.rand(8 .. 20):
    let parent = dirs[rng.rand(dirs.high)]
    let name = randomNames[rng.rand(randomNames.high)]
    let rel =
      if parent.len == 0:
        name
      else:
        parent & "/" & name
    if fileExists(fixture.path(rel)) or dirExists(fixture.path(rel)):
      continue
    let isDir = rel.count('/') < 3 and '.' notin name and rng.rand(2) == 0
    if isDir:
      discard fixture.dir(rel)
      dirs.add rel
    else:
      discard fixture.file(rel)
  for dir in dirs:
    for source in [".gitignore", ".ignore", ".rgignore"]:
      if rng.rand(3) == 0:
        continue
      var content: string
      for _ in 0 ..< rng.rand(1 .. 4):
        content.add randomPatterns[rng.rand(randomPatterns.high)]
        content.add '\n'
      let rel =
        if dir.len == 0:
          source
        else:
          dir & "/" & source
      discard fixture.file(rel, content)
  let marker = rng.rand(4)
  if marker == 0:
    discard fixture.gitDir()
  elif marker == 1:
    discard fixture.jjDir()
  elif marker == 2 and dirs.len > 1:
    discard fixture.gitDir(dirs[rng.rand(1 .. dirs.high)] & "/.git")

suite "parallel files run":
  setup:
    isolateEnv()
  teardown:
    restoreEnv()

  test "a parallel listing matches the single-threaded walk":
    let fixture = newFixture()
    defer:
      fixture.remove()
    layeredTree(fixture)
    let expected = sortedPaths(directWalk(fixture.root, sortedOptions()))
    check expected.len > 0

    for threads in [2, 3, 4, 8]:
      for round in 0 ..< 3:
        checkpoint "threads " & $threads & ", round " & $round
        let res = runFiles(fixture.root, defaultWalkOptions(), threads = threads)
        check res.state == rsDone
        check res.diagnostics.len == 0
        check sortedPaths(res.paths) == expected

  test "the ignore rule limit leaves every walker the same files":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      # A global ignore file on the machine would take part of the tiny limit.
      let savedEnv = saveProcessEnv()
      let envScratch = newFixture("shirabe-pool-env-")
      defer:
        restoreProcessEnv(savedEnv)
        envScratch.remove()
      isolateProcessEnv(envScratch)
      # The root and each child hold four rules. A single-threaded walk
      # holds the root and one child at a time; a parallel walk keeps the
      # rules of every directory it loaded.
      discard fixture.file(".ignore", "q1\nq2\nq3\nq4\n")
      for d in 0 ..< 3:
        discard fixture.file("d" & $d & "/.ignore", "q1\nq2\nq3\n*.log\n")
        discard fixture.file("d" & $d & "/x.log")
        discard fixture.file("d" & $d & "/y.txt")

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 8
      defer:
        pathIgnoreRulesLimit = previous

      # Every path fits, so no walker drops a file or warns.
      let single = runFiles(fixture.root, defaultWalkOptions(), threads = 1)
      let expected = sortedPaths(single.paths)
      check expected.len == 3
      check single.warnings.len == 0
      check single.diagnostics.len == 0
      for threads in [2, 3, 4, 8]:
        checkpoint "threads " & $threads
        let res = runFiles(fixture.root, defaultWalkOptions(), threads = threads)
        check res.state == rsDone
        check sortedPaths(res.paths) == expected
        check res.warnings.len == 0
        check res.diagnostics.len == 0

  test "random trees agree between one job and several":
    var rng = initRand(0x5A2B)
    for round in 0 ..< 10:
      let fixture = newFixture()
      try:
        randomTree(rng, fixture)
        let expected = sortedPaths(directWalk(fixture.root, sortedOptions()))
        for threads in [2, 4]:
          checkpoint "round " & $round & ", threads " & $threads
          let res = runFiles(fixture.root, defaultWalkOptions(), threads = threads)
          check res.state == rsDone
          check res.diagnostics.len == 0
          check sortedPaths(res.paths) == expected
      finally:
        fixture.remove()

  test "hidden and no-ignore options reach every walker":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file("a.txt")
    discard fixture.file("b.log")
    discard fixture.file(".hidden")
    discard fixture.file(".hdir/inside.txt")
    discard fixture.file("sub/.hidden", "x")
    discard fixture.file("sub/keep.txt")

    for hidden in [false, true]:
      for ignoreAll in [false, true]:
        var opts = defaultWalkOptions()
        opts.hidden = hidden
        if ignoreAll:
          opts.ignoreFiles = {}
        checkpoint "hidden " & $hidden & ", no ignore " & $ignoreAll
        var sorted = opts
        sorted.sorted = true
        let expected = sortedPaths(directWalk(fixture.root, sorted))
        let res = runFiles(fixture.root, opts, threads = 4)
        check res.state == rsDone
        check res.diagnostics.len == 0
        check sortedPaths(res.paths) == expected

  test "maxFiles caps a parallel listing":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 300:
      discard fixture.file("d" & $(i mod 6) & "/f" & $i)
    let all = sortedPaths(directWalk(fixture.root, sortedOptions()))

    for threads in [2, 4, 8]:
      checkpoint "threads " & $threads
      let cut =
        runFiles(fixture.root, defaultWalkOptions(), maxFiles = 37, threads = threads)
      check cut.state == rsCut
      check cut.paths.len == 37
      for path in cut.paths:
        check path in all
      check cut.diagnostics.len == 0

      let exact = runFiles(
        fixture.root, defaultWalkOptions(), maxFiles = all.len, threads = threads
      )
      check exact.state == rsDone
      check exact.paths.len == all.len
      check sortedPaths(exact.paths) == all

  test "a cut with a full queue releases jobs when the handle is dropped":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # One producer fills the queue and waits to hand over more: the needed
    # job at 32 batches of 512, a helper at 64. The idle helpers leave.
    for i in 0 ..< 34_000:
      discard fixture.file("f" & $i, "x")
    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let workers = newPool(4)
    block:
      var run = startFiles(workers, fixture.root, opts, maxFiles = 33_700)
      let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
      var full = false
      while getMonoTime() < deadline:
        let progress = filesRunDebug(run)
        if progress.batches in [32, 64] and progress.pending in 1 .. 2 and
            parkedHelpers(run) >= 2:
          full = true
          check not progress.cut
          break
        sleep(1)
      check full
      if full:
        var taken = 0
        let cutDeadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
        var cut = false
        while getMonoTime() < cutDeadline:
          let progress = filesRunDebug(run)
          if progress.cut:
            cut = true
            break
          let batch = run.take(512)
          taken += batch.len
          if batch.len == 0:
            sleep(1)
        check cut
        check taken <= 33_700

    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    var released = false
    while getMonoTime() < deadline:
      let workerState = poolDebug(workers)
      if workerState.idle == workerState.spawned:
        released = true
        break
      sleep(1)
    check released

    let nextTree = newFixture()
    defer:
      nextTree.remove()
    discard nextTree.file("a.txt")
    var next = startFiles(workers, nextTree.root, sortedOptions(), -1)
    let outcome = drain(next)
    check outcome.state == rsDone
    checkPaths(outcome.paths, ["a.txt"])

  test "a listing nobody drains gives its helpers back":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for d in 0 ..< 200:
      for f in 0 ..< 200:
        discard fixture.file("d" & $d & "/f" & $f)
    let all = sortedPaths(directWalk(fixture.root, sortedOptions()))
    let small = newFixture()
    defer:
      small.remove()
    discard small.file("a.txt")

    let workers = newPool(4)
    var run = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    var released = false
    while getMonoTime() < deadline and not released:
      let progress = filesRunDebug(run)
      let state = poolDebug(workers)
      released = progress.batches >= 32 and state.spawned - state.idle == 1
      sleep(1)
    check released # Only the job the run needs is left
    check run.state() == rsRunning
    var next = startFiles(workers, small.root, defaultWalkOptions(), -1)
    checkPaths(drain(next).paths, ["a.txt"])
    # The helpers come back while the rest is drained, and nothing is lost.
    let outcome = drain(run)
    check outcome.state == rsDone
    check sortedPaths(outcome.paths) == all
    check outcome.diagnostics.len == 0

  test "a limit reached on a full queue cuts an undrained listing":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 16_500:
      discard fixture.file("f" & $i)
    let workers = newPool(1)
    var run =
      startFiles(workers, fixture.root, defaultWalkOptions(), maxFiles = 32 * 512)
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while not filesRunDebug(run).cut and getMonoTime() < deadline:
      sleep(1)
    check filesRunDebug(run).cut
    let outcome = drain(run)
    check outcome.state == rsCut
    check outcome.paths.len == 32 * 512

  test "a stuck directory does not hold the idle helpers":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for d in 0 ..< 20:
      discard fixture.file("d" & $d & "/f")
    discard fixture.file("stuck/f")
    let all = sortedPaths(directWalk(fixture.root, sortedOptions()))
    walkHold.store(true)
    defer:
      walkHold.store(false)

    let workers = newPool(6)
    var run = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    var paths: seq[string]
    var released = false
    while getMonoTime() < deadline and not released:
      paths.add run.take(100)
      let state = poolDebug(workers)
      # The stuck job and the needed one, if that is another, stay. The
      # stuck job may hold paths of the other directories too.
      released = parkedHelpers(run) >= 4 and state.spawned - state.idle <= 2
      sleep(1)
    check released
    check run.state() == rsRunning

    walkHold.store(false)
    let outcome = drain(run)
    check outcome.state == rsDone
    paths.add outcome.paths
    check sortedPaths(paths) == all

  test "slow and bursty drains of a parallel listing lose nothing":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for d in 0 ..< 100:
      for f in 0 ..< 400:
        discard fixture.file("d" & $d & "/f" & $f)
    let all = sortedPaths(directWalk(fixture.root, sortedOptions()))
    for threads in [2, 4, 8]:
      let workers = newPool(threads)
      for round in 0 ..< 5:
        var run = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
        var paths: seq[string]
        let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
        while run.state() == rsRunning and getMonoTime() < deadline:
          paths.add run.take(9000)
          sleep(round)
        check run.state() == rsDone
        check sortedPaths(paths) == all

  test "stop ends a parallel listing and the pool serves again":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # More files than the result queue holds, so the stopped run cannot have
    # finished the tree however long the test takes to stop it.
    for d in 0 ..< 12:
      for f in 0 ..< 2000:
        discard fixture.file("d" & $d & "/f" & $f)
    let all = sortedPaths(directWalk(fixture.root, sortedOptions()))

    let workers = newPool(4)
    var stopped = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
    let first = waitForTake(stopped, 10)
    check first.len > 0
    stopped.stop()
    stopped.stop() # Idempotent
    let outcome = drain(stopped)
    check outcome.state == rsStopped
    check outcome.paths.len < all.len

    var next = startFiles(workers, fixture.root, sortedOptions(), -1)
    let nextOutcome = drain(next)
    check nextOutcome.state == rsDone
    # The walk order, not `all`: a sorted walk orders by name in each
    # directory, which differs from a string sort of `\` separated paths.
    check nextOutcome.paths == directWalk(fixture.root, sortedOptions())

  test "the global ignore file and its warnings reach a parallel run":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file("keep.txt")
    discard fixture.file("drop.log")

    let env = newFixture("shirabe-pool-env-")
    defer:
      env.remove()
    discard env.dir("xdg/git")
    discard env.file("xdg/git/ignore", "*.log\n")
    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))

    let res = runFiles(fixture.root, defaultWalkOptions(), threads = 4)
    check sortedPaths(res.paths) == ["keep.txt"]
    check res.state == rsDone
    check res.warnings.len == 0

    # A broken global config is a warning on a parallel run too, and the
    # listing still finishes.
    removeFile(env.path("xdg/git/ignore"))
    discard env.file("xdg/git/config", "bad line without section\n")
    let warned = runFiles(fixture.root, defaultWalkOptions(), threads = 4)
    check sortedPaths(warned.paths) == ["drop.log", "keep.txt"]
    check warned.state == rsDone
    check warned.diagnostics.len == 0
    check warned.warnings.len == 1
    if warned.warnings.len == 1:
      check "bad config line" in warned.warnings[0]

  when defined(posix):
    test "an unreadable directory is reported once in a parallel run":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a.txt")
      discard fixture.file("b/c.txt")
      discard fixture.file("denied/d.txt")
      let denied = fixture.path("denied")
      doAssert chmod(denied.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o755))
      if geteuid() == 0:
        skip() # root can read the directory anyway
      else:
        let res = runFiles(fixture.root, defaultWalkOptions(), threads = 4)
        check res.state == rsDone
        check sortedPaths(res.paths) ==
          sortedPaths(directWalk(fixture.root, sortedOptions()))
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check denied in res.diagnostics[0]

    test "a stuck directory does not hold diagnostics back":
      if geteuid() == 0:
        skip() # root can read the directories anyway
      else:
        let fixture = newFixture()
        defer:
          fixture.remove()
        const count = 20
        for d in 0 ..< count:
          if d == count div 2:
            # Away from both ends of the queue where the listing keeps the
            # order of creation, so the job has read others before it.
            discard fixture.file("stuck/f")
          discard fixture.file("denied" & $d & "/f")
          doAssert chmod(fixture.path("denied" & $d).cstring, Mode(0)) == 0
        defer:
          for d in 0 ..< count:
            discard chmod(fixture.path("denied" & $d).cstring, Mode(0o755))
        defer:
          walkHold.store(false)

        # The job that gets stuck may have read some of the others before.
        let workers = newPool(2)
        for round in 0 ..< 10:
          walkHold.store(true)
          var run = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
          let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
          while run.diagnostics().len < count and getMonoTime() < deadline:
            sleep(1)
          check run.diagnostics().len == count
          check run.state() == rsRunning
          walkHold.store(false)
          check drain(run).state == rsDone
          check run.diagnostics().len == count

  test "wait times out while a run is held and comes back at once after its end":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # The only file is in the held directory, so no job holds a path back
    # and nothing is queued until the hold ends.
    discard fixture.file("stuck/f")
    defer:
      walkHold.store(false)

    let workers = newPool(2)
    walkHold.store(true)
    var run = startFiles(workers, fixture.root, defaultWalkOptions(), -1)
    # Each wait times out after about 1 ms, so ten take 10 ms or so, and no
    # more than about 15 ms each on Windows. A spurious wake may cut one
    # short, hence the lower bound of half that.
    let held = getMonoTime()
    for i in 0 ..< 10:
      run.wait()
    let waited = getMonoTime() - held
    check waited >= initDuration(milliseconds = 5)
    check waited < initDuration(seconds = 5)
    check run.take(100).len == 0
    check run.state() == rsRunning
    walkHold.store(false)
    let outcome = drain(run)
    check outcome.state == rsDone
    check outcome.paths == @["stuck" / "f"]
    let start = getMonoTime()
    for i in 0 ..< 1000:
      run.wait()
    check getMonoTime() - start < initDuration(milliseconds = 500)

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
    discard fixture.file("keep.txt")
    discard fixture.file("drop.log")

    let env = newFixture("shirabe-pool-env-")
    defer:
      env.remove()
    discard env.dir("xdg/git")
    discard env.file("xdg/git/ignore", "*.log\n")

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    let res = runFiles(fixture.root, sortedOptions())
    checkPaths(res.paths, ["keep.txt"])
    check res.state == rsDone
    check res.diagnostics.len == 0
    check res.warnings.len == 0

    var noGlobal = sortedOptions()
    noGlobal.ignoreFiles.excl isGitGlobal
    checkPaths(runFiles(fixture.root, noGlobal).paths, ["drop.log", "keep.txt"])

  test "global config warnings are carried on the run":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.gitDir()
    discard fixture.file("a.txt")

    let env = newFixture("shirabe-pool-env-")
    defer:
      env.remove()
    discard env.file("xdg/git/config", "bad line without section\n")

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    let res = runFiles(fixture.root, sortedOptions())
    checkPaths(res.paths, ["a.txt"])
    check res.state == rsDone
    check res.diagnostics.len == 0
    check res.warnings.len == 1
    check "bad config line" in res.warnings[0]

  when defined(posix):
    test "an unreadable global ignore file is a warning":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.gitDir()
      discard fixture.file("a.txt")

      let env = newFixture("shirabe-pool-env-")
      defer:
        env.remove()
      let ignores = env.file("xdg/git/ignore", "*.txt\n")
      doAssert chmod(ignores.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(ignores.cstring, Mode(0o644))

      putEnv("HOME", env.path("home"))
      putEnv("XDG_CONFIG_HOME", env.path("xdg"))
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        let res = runFiles(fixture.root, sortedOptions())
        checkPaths(res.paths, ["a.txt"])
        check res.state == rsDone
        check res.diagnostics.len == 0
        check res.warnings.len == 1
        if res.warnings.len == 1:
          check "unable to read" in res.warnings[0]
          check ignores in res.warnings[0]

    test "unreadable ignore files in the tree are warnings":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.gitDir("repo/.git")
      discard fixture.file("repo/.git/info/exclude", "*.txt\n")
      var ignores = @[fixture.path("repo/.git/info/exclude")]
      for path in [".ignore", "repo/.gitignore", "repo/sub/.rgignore"]:
        ignores.add fixture.file(path, "*.txt\n")
      discard fixture.file("a.txt")
      discard fixture.file("repo/sub/b.txt")
      for path in ignores:
        doAssert chmod(path.cstring, Mode(0o000)) == 0
      defer:
        for path in ignores:
          discard chmod(path.cstring, Mode(0o644))
      if geteuid() == 0:
        skip() # root can read the files anyway
      else:
        # The listing starts below .ignore too, as an ancestor's file.
        for (root, paths, count) in [
          (fixture.root, @["a.txt", "repo/sub/b.txt"], 4),
          (fixture.path("repo/sub"), @["b.txt"], 4),
        ]:
          for threads in [1, 4]:
            let pool = newPool(threads)
            var run = startFiles(pool, root, defaultWalkOptions(), maxFiles = 100)
            let res = drain(run)
            checkPaths(res.paths, paths)
            check res.state == rsDone
            check res.diagnostics.len == 0
            check res.warnings.len == count
            for path in ignores:
              check res.warnings.filterIt(path in it).len == 1

    test "ignore files of a directory that cannot be searched are skipped quietly":
      # It can be listed, so its ignore files show, but nothing in it can be
      # looked at; rg says nothing about them either. It lies inside a
      # repository, so its .gitignore is tried as well.
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.gitDir("repo/.git")
      for path in ["repo/sub/.gitignore", "repo/sub/.ignore", "repo/sub/.rgignore"]:
        discard fixture.file(path, "*.txt\n")
      discard fixture.file("repo/sub/a.txt")
      let denied = fixture.path("repo/sub")
      doAssert chmod(denied.cstring, Mode(0o444)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o755))
      if geteuid() == 0:
        skip() # root can search the directory anyway
      else:
        for threads in [1, 4]:
          let pool = newPool(threads)
          var run = startFiles(pool, fixture.root, defaultWalkOptions(), maxFiles = 100)
          let res = drain(run)
          # Its rules are not read, so a.txt is listed.
          checkPaths(res.paths, @["repo/sub/a.txt"])
          check res.state == rsDone
          check res.diagnostics.len == 0
          check res.warnings.len == 0
