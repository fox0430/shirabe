## Tests the recursive walk: entry types, hidden entries, order, stop, errors.

import
  std/[
    algorithm, atomics, locks, monotimes, options, os, random, sequtils, strtabs,
    strutils, times, typedthreads, unittest,
  ]
when defined(posix):
  import std/posix
import shirabe/[walk, winfile]
import support/[fixture, oracle, processenv, diagtext]
when defined(shirabeTestHooks):
  from shirabe/ignore/globset import pathWorkLimit
  from shirabe/ignore/override import globWorkLimit
  from shirabe/ignore/glob import
    dfaStarts, dropAutomata, dropMachines, machineRuns, threadAutomataBytes

const drainTimeoutMs = 30_000

type
  WalkOutcome = object
    paths: seq[string]
    status: WalkStatus
    diagnostics: seq[Diagnostic]

  TeamStopContext = object
    lock: Lock
    cond: Cond
    entered: Atomic[bool]
    done: Atomic[int]
    releaseSetup: bool
    stop: Atomic[bool]
    team: WalkTeam
    statuses: array[2, Atomic[int]]

  TeamStopArg = object
    context: ptr TeamStopContext
    slot: int

  TeamVisitorContext = object
    published: Atomic[bool]
    keepVisits: Atomic[int]
    afterCut: Atomic[int]
    team: WalkTeam
    statuses: array[2, Atomic[int]]

  TeamVisitorArg = object
    context: ptr TeamVisitorContext
    slot: int

  TeamWorkStopContext = object
    lock: Lock
    cond: Cond
    entered: Atomic[bool]
    release: bool
    stop: Atomic[bool]
    team: WalkTeam
    statuses: array[2, Atomic[int]]

  TeamWorkStopArg = object
    context: ptr TeamWorkStopContext
    slot: int

  TeamShareContext = object
    ## Two jobs, the first of which to visit `blocker` (any file when empty)
    ## is held until the test sees what it waits for.
    team: WalkTeam
    blocker: string
    held: Atomic[int]
    release: Atomic[bool]
    visits: Atomic[int]
    finished: Atomic[int]

proc blockingTeamSetup(context: pointer): Option[GlobalRules] {.gcsafe.} =
  let c = cast[ptr TeamStopContext](context)
  withLock c.lock:
    c.entered.store(true)
    broadcast c.cond
    while not c.releaseSetup:
      wait(c.cond, c.lock)
  none(GlobalRules)

proc teamStopWorker(arg: TeamStopArg) {.thread.} =
  let c = arg.context
  var diagnostics: seq[Diagnostic]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    true
  c.statuses[arg.slot].store(ord(runWalkJob(addr c.team, visit, diagnostics)))
  discard c.done.fetchAdd(1)

proc teamVisitorWorker(arg: TeamVisitorArg) {.thread.} =
  let c = arg.context
  var diagnostics: seq[Diagnostic]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    if path.startsWith("cut"):
      return false
    if path.startsWith("keep"):
      let visitNumber = c.keepVisits.fetchAdd(1) + 1
      if visitNumber == 1:
        let deadline = getMonoTime() + initDuration(seconds = 5)
        while not c.published.load() and getMonoTime() < deadline:
          sleep(1)
      elif c.published.load():
        discard c.afterCut.fetchAdd(1)
    true
  let status = runWalkJob(addr c.team, visit, diagnostics)
  c.statuses[arg.slot].store(ord(status))
  if status == wsCut:
    c.published.store(true)

proc teamWorkStopWorker(arg: TeamWorkStopArg) {.thread.} =
  let c = arg.context
  var diagnostics: seq[Diagnostic]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    withLock c.lock:
      c.entered.store(true)
      broadcast c.cond
      while not c.release:
        wait(c.cond, c.lock)
    true
  c.statuses[arg.slot].store(ord(runWalkJob(addr c.team, visit, diagnostics)))

proc teamShareWorker(c: ptr TeamShareContext) {.thread.} =
  var diagnostics: seq[Diagnostic]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    if (c.blocker.len == 0 or path == c.blocker) and c.held.fetchAdd(1) == 0:
      while not c.release.load():
        sleep(1)
    discard c.visits.fetchAdd(1)
    true
  discard runWalkJob(addr c.team, visit, diagnostics)
  discard c.finished.fetchAdd(1)

proc runHeldTeam(
    root, blocker: string, wantedVisits: int, wantedFinished = 0
): tuple[reached: bool, visits: int] =
  ## Whether the other job gets that far while one job is held in a visit.
  var opts = defaultWalkOptions()
  opts.ignoreFiles = {}
  var c: TeamShareContext
  c.blocker = blocker
  c.team = newWalkTeam(root, opts, 2, queueFiles = true)
  defer:
    destroyWalkTeam(c.team)
  var threads: array[2, Thread[ptr TeamShareContext]]
  for i in 0 ..< threads.len:
    createThread(threads[i], teamShareWorker, addr c)
  let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
  while not result.reached and getMonoTime() < deadline:
    result.reached =
      c.held.load() > 0 and c.visits.load() >= wantedVisits and
      c.finished.load() >= wantedFinished
    sleep(1)
  c.release.store(true)
  for i in 0 ..< threads.len:
    joinThread(threads[i])
  result.visits = c.visits.load()

proc runTeamRaising(
    root: string, opts: WalkOptions
): tuple[status: WalkStatus, diagnostics: seq[Diagnostic], visited: seq[string]] =
  var team = newWalkTeam(root, opts, 1)
  defer:
    destroyWalkTeam(team)
  var visited: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    visited.add path
    if visited.len == 1:
      raise newException(IOError, "visitor failed")
    true
  result.status = runWalkJob(addr team, visit, result.diagnostics)
  result.visited = visited

proc runTeamHandingOver(
    root: string, queueFiles: bool
): tuple[status: WalkStatus, visits, held, handed, left: int] =
  ## Counts the visits that came before the diagnostics were handed over. No
  ## wait comes before the first visit, so only the hand-over before files
  ## are offered or visited can have moved them.
  var team = newWalkTeam(
    root, WalkOptions(ignoreFiles: {isDotIgnore}), 1, queueFiles = queueFiles
  )
  defer:
    destroyWalkTeam(team)
  var local, handed: seq[Diagnostic]
  var visits, held = 0
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    inc visits
    if handed.len == 0 or local.len > 0:
      inc held
    true
  let report: WalkReport = proc() {.closure, gcsafe.} =
    handed.add local
    local.setLen(0)
  result.status = runWalkJob(addr team, visit, local, report = report)
  result.visits = visits
  result.held = held
  result.handed = handed.len
  result.left = local.len

proc runTeamUpdatingIgnore(
    root, ignorePath: string
): tuple[status: WalkStatus, diagnostics: seq[Diagnostic], visited: seq[string]] =
  var team = newWalkTeam(root, WalkOptions(ignoreFiles: {isDotIgnore}), 1)
  defer:
    destroyWalkTeam(team)
  var visited: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    visited.add path
    if path == "trigger.txt":
      writeFile(ignorePath, "*.txt\n")
    true
  result.status = runWalkJob(addr team, visit, result.diagnostics)
  result.visited = visited

proc failingSetup(context: pointer): Option[GlobalRules] {.nimcall, gcsafe.} =
  raise newException(IOError, "setup failed")

proc runTeamFailingSetup(
    root: string
): tuple[status: WalkStatus, diagnostics: seq[Diagnostic], visited: seq[string]] =
  var team = newWalkTeam(root, defaultWalkOptions(), 1, setup = failingSetup)
  defer:
    destroyWalkTeam(team)
  var visited: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    visited.add path
    true
  result.status = runWalkJob(addr team, visit, result.diagnostics)
  result.visited = visited

proc runTeamLevels(root: string): tuple[status: WalkStatus, visited: int, levels: int] =
  ## Counts the arena levels a team holds after walking `root`, where only
  ## `.ignore` files are read.
  var team = newWalkTeam(root, WalkOptions(ignoreFiles: {isDotIgnore}), 1)
  defer:
    destroyWalkTeam(team)
  var visited = 0
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    inc visited
    true
  var diagnostics: seq[Diagnostic]
  result.status = runWalkJob(addr team, visit, diagnostics)
  result.visited = visited
  result.levels = arenaLevels(team)

proc tableLookup(env: StringTableRef): EnvLookup =
  result = proc(key: string): Option[string] {.closure, gcsafe.} =
    if env.hasKey(key):
      some(env[key])
    else:
      none(string)

proc runWalk(
    isolated: IsolatedEnv,
    root: string,
    opts = defaultWalkOptions(),
    stop: WalkSignal = nil,
    maxPaths = -1,
): WalkOutcome =
  var paths: seq[string]
  var diagnostics: seq[Diagnostic]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    paths.add path
    maxPaths < 0 or paths.len < maxPaths
  result.status =
    walkFiles(root, opts, visit, diagnostics, stop, tableLookup(isolated.env))
  result.paths = paths
  result.diagnostics = diagnostics

proc runTeamWalk(root: string, opts: WalkOptions): WalkOutcome =
  ## Walks `root` with a team of one job on this thread.
  var team = newWalkTeam(root, opts, 1)
  defer:
    destroyWalkTeam(team)
  var paths: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    paths.add path
    true
  result.status = runWalkJob(addr team, visit, result.diagnostics)
  result.paths = paths

when defined(shirabeTestHooks):
  proc automataFixture(): Fixture =
    ## A tree whose ignore patterns need automata to match. `x*y*z` drops the
    ## `.z` files; the 20 others stay.
    result = newFixture()
    discard result.file(".ignore", "/*a??\n*b*c?d\nx*y*z\n")
    for i in 0 ..< 20:
      discard result.file("d" & $(i mod 3) & "/f" & $i & "abcd.txt")
      discard result.file("d" & $(i mod 3) & "/x" & $i & "y.z")

  proc startCountingAutomata() =
    ## Empties the thread's own automata and the counts of matches on them.
    dropAutomata()
    dropMachines()
    dfaStarts = 0
    machineRuns = 0

  proc runTeamKeepingAutomata(
      root: string
  ): tuple[status: WalkStatus, paths: seq[string], kept, keptAfter: int] =
    ## Walks `root` with a team of one job on this thread and tells the most
    ## its slot kept in glob automata while the job visited files, and what
    ## it keeps once the job is over.
    var team = newWalkTeam(root, WalkOptions(ignoreFiles: {isDotIgnore}), 1)
    defer:
      destroyWalkTeam(team)
    var paths: seq[string]
    var kept = 0
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      paths.add path
      kept = max(kept, keptAutomataBytes(team))
      true
    var diagnostics: seq[Diagnostic]
    result.status = runWalkJob(addr team, visit, diagnostics)
    result.paths = paths
    result.kept = kept
    result.keptAfter = keptAutomataBytes(team)

template checkPaths(actual, expected: untyped) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    let a: seq[string] = @actual
    let e: seq[string] = @expected
    if a != e:
      checkpoint "walked: " & $a
      checkpoint "wanted: " & $e
    check a == e

proc runSwappingWalk(
    root, trigger, leaf, parent, target: string, env: EnvLookup
): tuple[status: WalkStatus, paths: seq[string], diagnostics: seq[Diagnostic]] =
  ## Walks `root` sorted and, when `trigger` is visited, replaces `leaf` (or
  ## `parent`, when given) with a symlink to `target`.
  var opts = defaultWalkOptions()
  opts.sorted = true
  var paths: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    paths.add path
    if path == trigger:
      removeDir(leaf)
      if parent.len > 0:
        removeDir(parent)
        createSymlink(target, parent)
      else:
        createSymlink(target, leaf)
    true
  result.status = walkFiles(root, opts, visit, result.diagnostics, env = env)
  result.paths = paths

proc runBatchedWalk(
    isolated: IsolatedEnv, root: string, opts = defaultWalkOptions()
): tuple[visited, batched: seq[string], status: WalkStatus, stray: int] =
  ## Walks once with a per-file visitor and once with a batch visitor, and
  ## returns both sequences of paths in walk order.
  var visited: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    visited.add path
    true
  var diagnostics: seq[Diagnostic]
  var rootDir = noRootDirHandle
  let status = walkFilesWithRoot(
    root, opts, visit, diagnostics, env = tableLookup(isolated.env), rootDir = rootDir
  )
  var stray = 0
  let strayVisit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    inc stray
    true
  var batched: seq[string]
  let visitBatch: WalkBatchVisitor = proc(
      relDir: string, paths: seq[string]
  ): bool {.closure, gcsafe.} =
    batched.add paths
    true
  var batchDiagnostics: seq[Diagnostic]
  var batchRootDir = noRootDirHandle
  discard walkFilesWithRoot(
    root,
    opts,
    strayVisit,
    batchDiagnostics,
    env = tableLookup(isolated.env),
    rootDir = batchRootDir,
    visitBatch = visitBatch,
  )
  result = (visited, batched, status, stray)

proc runCutBatchedWalk(
    root: string, opts: WalkOptions
): tuple[status: WalkStatus, seen, batches: int] =
  ## Walks with a batch visitor that cuts at its first batch, and reports how
  ## much of the directory the visitor saw.
  var seen = 0
  var batches = 0
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    true
  let visitBatch: WalkBatchVisitor = proc(
      relDir: string, paths: seq[string]
  ): bool {.closure, gcsafe.} =
    inc batches
    seen += paths.len
    false
  var diagnostics: seq[Diagnostic]
  var rootDir = noRootDirHandle
  result.status = walkFilesWithRoot(
    root, opts, visit, diagnostics, rootDir = rootDir, visitBatch = visitBatch
  )
  result.seen = seen
  result.batches = batches

type Batch = tuple[relDir: string, paths: seq[string]]
  ## One batch a team's batch visitor received.

proc batchDir(path: string): string =
  ## The `relDir` a batch holding `path` comes with: "" for the root.
  let dir = parentDir(path)
  if dir == ".": "" else: dir

proc runTeamBatchedWalk(
    root: string, opts: WalkOptions, cut = false, queueFiles = true, nilVisit = false
): tuple[status: WalkStatus, visited, calls: int, batches: seq[Batch]] =
  ## Runs one team job with a batch visitor, cutting at its first batch when
  ## `cut` is set. With `nilVisit`, the job gets no single-file visitor.
  var team = newWalkTeam(root, opts, 1, queueFiles = queueFiles, batchFiles = true)
  defer:
    destroyWalkTeam(team)
  var visited = 0
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    inc visited
    true
  var calls = 0
  var batches: seq[Batch]
  let visitBatch: WalkBatchVisitor = proc(
      relDir: string, paths: seq[string]
  ): bool {.closure, gcsafe.} =
    inc calls
    if cut:
      return false
    batches.add (relDir, paths)
    true
  var diagnostics: seq[Diagnostic]
  result.status = runWalkJob(
    addr team, if nilVisit: nil else: visit, diagnostics, visitBatch = visitBatch
  )
  result.visited = visited
  result.calls = calls
  result.batches = batches

proc rgArgs(opts: WalkOptions): seq[string] =
  if opts.hidden:
    result.add "--hidden"
  if opts.sorted:
    result.add "--sort=path"
  if opts.ignoreFiles == {}:
    result.add "--no-ignore"
  for glob in opts.globs:
    result.add "--glob=" & glob
  for path in opts.ignoreFilePaths:
    result.add "--ignore-file=" & path
  if opts.followLinks:
    result.add "--follow"

template checkAgainstRg(isolated, root: untyped, opts = defaultWalkOptions()) =
  ## A template, not a proc, so the checks inside `checkPaths` mark the test
  ## failed: a proc's body has no test status in scope.
  block:
    let walkOpts = opts
    let actual = runWalk(isolated, root, walkOpts).paths
    let expected = rgFiles(isolated, root, rgArgs(walkOpts))
    if walkOpts.sorted:
      checkPaths(actual, expected)
    else:
      var a = actual
      var e = expected
      a.sort()
      e.sort()
      checkPaths(a, e)

suite "walk enumeration":
  when defined(shirabeTestHooks):
    test "a walk keeps its glob automata apart from the thread's own":
      # The walk's rules get new ids, so automata kept in the thread's own
      # would never be found again.
      let fixture = automataFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      startCountingAutomata()
      let outcome =
        runWalk(isolated, fixture.root, WalkOptions(ignoreFiles: {isDotIgnore}))
      check outcome.status == wsDone
      check outcome.paths.len == 20
      check dfaStarts + machineRuns > 0
      check threadAutomataBytes() == 0

  test "returns paths relative to the root with OS separators":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("top.txt")
    discard fixture.file("sub/deep.txt")
    discard fixture.dir("empty")
    discard fixture.file("a/b/leaf.txt")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let res = runWalk(isolated, fixture.root, opts)
    checkPaths(
      res.paths, [nativePath("a/b/leaf.txt"), nativePath("sub/deep.txt"), "top.txt"]
    )
    check res.status == wsDone
    check res.diagnostics.len == 0
    for path in res.paths:
      check not path.startsWith("./")
      when defined(windows):
        check '/' notin path

    # A trailing separator names the same root.
    checkPaths(runWalk(isolated, fixture.root & DirSep, opts).paths, res.paths)
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "hidden entries are dropped unless asked for":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".hidden")
    discard fixture.file(".hidden-dir/inside.txt")
    discard fixture.file("visible.txt")

    var opts = defaultWalkOptions()
    opts.sorted = true
    checkPaths(runWalk(isolated, fixture.root, opts).paths, ["visible.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

    opts.hidden = true
    checkPaths(
      runWalk(isolated, fixture.root, opts).paths,
      [".hidden", nativePath(".hidden-dir/inside.txt"), "visible.txt"],
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  when defined(windows):
    test "the hidden attribute hides entries":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("hidden-attr.txt")
      discard fixture.dir("hidden-dir")
      discard fixture.file("hidden-dir/inside.txt")
      discard fixture.file("visible.txt")
      fixture.hide("hidden-attr.txt")
      fixture.hide("hidden-dir")

      var opts = defaultWalkOptions()
      opts.sorted = true
      checkPaths(runWalk(isolated, fixture.root, opts).paths, ["visible.txt"])
      if hasRg():
        checkAgainstRg(isolated, fixture.root, opts)

      opts.hidden = true
      checkPaths(
        runWalk(isolated, fixture.root, opts).paths,
        ["hidden-attr.txt", nativePath("hidden-dir/inside.txt"), "visible.txt"],
      )
      if hasRg():
        checkAgainstRg(isolated, fixture.root, opts)

    test "a junction is skipped and not descended into":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.dir("real")
      discard fixture.file("real/inside.txt")
      discard fixture.file("visible.txt")
      var created = false
      try:
        discard fixture.junction("link", "real")
        created = true
      except OSError:
        discard
      if not created:
        skip()
      else:
        defer:
          fixture.removeJunction("link")

        var opts = defaultWalkOptions()
        opts.sorted = true
        let res = runWalk(isolated, fixture.root, opts)
        checkPaths(res.paths, [nativePath("real/inside.txt"), "visible.txt"])
        check res.diagnostics.len == 0
        if hasRg():
          checkAgainstRg(isolated, fixture.root, opts)

    test "a junction to an ancestor does not recurse":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.dir("sub")
      discard fixture.file("sub/inner.txt")
      discard fixture.file("top.txt")
      var created = false
      try:
        discard fixture.junction("sub/up", "")
        created = true
      except OSError:
        discard
      if not created:
        skip()
      else:
        defer:
          fixture.removeJunction("sub/up")

        var opts = defaultWalkOptions()
        opts.sorted = true
        let res = runWalk(isolated, fixture.root, opts)
        check res.status == wsDone
        check res.diagnostics.len == 0
        checkPaths(res.paths, [nativePath("sub/inner.txt"), "top.txt"])

    test "a directory replaced by a link after its parent is listed is refused":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("a.txt")
      discard fixture.dir("d")
      discard outside.file("secret.txt")
      var canLink = false
      try:
        discard fixture.symlink("probe-link", outside.path("secret.txt"))
        removeFile(fixture.path("probe-link"))
        canLink = true
      except OSError:
        discard
      if canLink:
        # rmdir removes a directory link without touching its target, whether
        # it is a junction or a symbolic link.
        defer:
          try:
            fixture.removeJunction("d")
          except OSError:
            discard
        let outcome = runSwappingWalk(
          fixture.root,
          "a.txt",
          fixture.path("d"),
          "",
          outside.root,
          tableLookup(isolated.env),
        )
        check outcome.status == wsDone
        checkPaths(outcome.paths, ["a.txt"])
        check outcome.diagnostics.len == 1
        check fixture.path("d") in outcome.diagnostics[0]
      else:
        skip()

  test "only name surrogate reparse tags count as links":
    check isNameSurrogate(0xA000000C'i32) # symlink
    check isNameSurrogate(0xA0000003'i32) # junction
    check not isNameSurrogate(0x9000001A'i32) # cloud placeholder
    check not isNameSurrogate(0x80000017'i32)
    check not isNameSurrogate(0)

  test "a reparse point is a link only with a name surrogate tag":
    const reparsePoint = 0x400'i32
    check isLink(reparsePoint, 0xA000000C'i32)
    check not isLink(0, 0xA000000C'i32) # the tag counts only with the bit
    check not isLink(reparsePoint, 0x9000001A'i32)
    check isSpecial(reparsePoint, 0x80000023'i32) # AF_UNIX socket
    check isSpecial(reparsePoint, 0x80000024'i32) # WSL FIFO
    check not isSpecial(0, 0x80000023'i32)
    check not isSpecial(reparsePoint, 0x9000001A'i32)

  test "symlinks and special files are skipped":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("real.txt", "x")
    discard fixture.dir("realdir")
    discard fixture.file("realdir/inside.txt")
    var linksCreated = false
    try:
      discard fixture.symlink("file-link", "real.txt")
      discard fixture.symlink("dir-link", "realdir")
      linksCreated = true
    except OSError:
      discard
    when not defined(windows):
      discard fixture.fifo("pipe")
      discard fixture.socketFile("sock")

    if linksCreated:
      var opts = defaultWalkOptions()
      opts.sorted = true
      checkPaths(
        runWalk(isolated, fixture.root, opts).paths,
        ["real.txt", nativePath("realdir/inside.txt")],
      )
      if hasRg():
        checkAgainstRg(isolated, fixture.root, opts)

  when defined(posix) and defined(shirabeTestHooks):
    test "the lstat fallback handles every entry type":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("real.txt")
      discard fixture.file("realdir/inside.txt")
      discard fixture.dir("dir-empty")
      discard fixture.symlink("file-link", "real.txt")
      discard fixture.symlink("dir-link", "realdir")
      discard fixture.fifo("pipe")
      discard fixture.socketFile("sock")

      var opts = defaultWalkOptions()
      opts.sorted = true
      let expected = ["real.txt", nativePath("realdir/inside.txt")]
      let normal = runWalk(isolated, fixture.root, opts)
      forceLstatTypes = true
      defer:
        forceLstatTypes = false
      let fallback = runWalk(isolated, fixture.root, opts)
      checkPaths(fallback.paths, expected)
      check fallback.paths == normal.paths
      check fallback.status == wsDone
      check fallback.diagnostics.len == 0

      opts.followLinks = true
      let followed = runWalk(isolated, fixture.root, opts)
      checkPaths(
        followed.paths,
        [
          nativePath("dir-link/inside.txt"),
          "file-link",
          "real.txt",
          nativePath("realdir/inside.txt"),
        ],
      )
      forceLstatTypes = false
      check runWalk(isolated, fixture.root, opts).paths == followed.paths

  test "a symlinked root is followed":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.dir("real/repo")
    discard fixture.file("real/repo/a.txt")
    discard fixture.dir("w")
    var created = false
    try:
      discard fixture.symlink("w/link", "../real/repo")
      created = true
    except OSError:
      discard

    if created:
      var opts = defaultWalkOptions()
      opts.sorted = true
      checkPaths(runWalk(isolated, fixture.path("w/link"), opts).paths, ["a.txt"])

  test "links are followed with followLinks, as rg's --follow follows them":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outside = newFixture()
    defer:
      outside.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("real.txt")
    discard fixture.file("realdir/inside.txt")
    discard fixture.file(".target/t.txt")
    discard outside.file("o/out.txt")
    var created = false
    try:
      discard fixture.symlink("file-link", "real.txt")
      discard fixture.symlink("dir-link", "realdir")
      discard fixture.symlink("away", outside.path("o"))
      discard fixture.symlink("shown", ".target")
      discard fixture.symlink(".hidden-link", "realdir")
      discard fixture.symlink("realdir/up", "..")
      discard fixture.symlink("realdir/inner", ".")
      discard fixture.symlink("broken", "nowhere")
      created = true
    except OSError:
      discard

    if created:
      var opts = defaultWalkOptions()
      opts.followLinks = true
      opts.sorted = true
      let expected = [
        nativePath("away/out.txt"),
        nativePath("dir-link/inside.txt"),
        "file-link",
        "real.txt",
        nativePath("realdir/inside.txt"),
        nativePath("shown/t.txt"),
      ]
      let sorted = runWalk(isolated, fixture.root, opts)
      checkPaths(sorted.paths, expected)
      check sorted.status == wsDone
      # Each copy of `realdir` holds a link up and one to itself.
      let loops = sorted.diagnostics.filterIt(it.kind == dkLoop).messages
      check loops.sorted ==
        @[
          "File system loop found: " & fixture.path("dir-link/inner") &
            " points to an ancestor " & fixture.path("dir-link"),
          "File system loop found: " & fixture.path("dir-link/up") &
            " points to an ancestor " & fixture.root,
          "File system loop found: " & fixture.path("realdir/inner") &
            " points to an ancestor " & fixture.path("realdir"),
          "File system loop found: " & fixture.path("realdir/up") &
            " points to an ancestor " & fixture.root,
        ]
      let broken = sorted.diagnostics.filterIt(it.startsWith("unable to read '"))
      check broken.len == 1
      check broken[0].startsWith("unable to read '" & fixture.path("broken") & "': ")
      check sorted.diagnostics.len == 5

      opts.sorted = false
      let unsorted = runWalk(isolated, fixture.root, opts)
      checkPaths(unsorted.paths.sorted, expected)
      check unsorted.diagnostics.sorted == sorted.diagnostics.sorted
      let team = runTeamWalk(fixture.root, opts)
      checkPaths(team.paths.sorted, expected)
      check team.diagnostics.sorted == sorted.diagnostics.sorted

      opts.followLinks = false
      checkPaths(
        runWalk(isolated, fixture.root, opts).paths.sorted,
        ["real.txt", nativePath("realdir/inside.txt")],
      )

      if hasRg():
        for sortedWalk in [true, false]:
          opts.followLinks = true
          opts.sorted = sortedWalk
          var found = rgFiles(isolated, fixture.root, rgArgs(opts), allowErrors = true)
          found.sort()
          checkPaths(found, expected)

  test "a path through more links than one lookup allows is followed":
    # Linux resolves at most 40 links in one lookup; the walk opens one
    # component at a time, so a deeper chain still opens.
    when not defined(windows):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      const depth = 45
      discard outside.file("r" & $depth & "/deep.txt")
      # Read through the same chain, the ignore file still applies there.
      discard outside.file("r" & $depth & "/.ignore", "*.log\n")
      discard outside.file("r" & $depth & "/x.log")
      for i in 0 ..< depth:
        discard outside.dir("r" & $i)
        discard outside.symlink("r" & $i & "/next", outside.path("r" & $(i + 1)))
      discard fixture.symlink("start", outside.path("r0"))

      var deep = "start"
      for i in 0 ..< depth:
        deep = deep / "next"
      deep = deep / "deep.txt"
      var opts = defaultWalkOptions()
      opts.followLinks = true
      for sorted in [true, false]:
        opts.sorted = sorted
        let walked = runWalk(isolated, fixture.root, opts)
        checkPaths(walked.paths, [deep])
        check walked.diagnostics.len == 0
      let team = runTeamWalk(fixture.root, opts)
      checkPaths(team.paths, [deep])
      check team.diagnostics.len == 0

  test "a followed link changed into a loop after it was listed is not entered":
    # The listing found `d/b` leading to `x`; by the time it is entered it
    # leads back to the root, which the open is checked against.
    when not defined(windows):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("d/a.txt")
      discard fixture.file("x/in.txt")
      discard fixture.symlink("d/b", "../x")
      var opts = defaultWalkOptions()
      opts.followLinks = true
      opts.sorted = true
      var paths: seq[string]
      let link = fixture.path("d/b")
      let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
        {.cast(gcsafe).}:
          paths.add path
          if path == nativePath("d/a.txt"):
            removeFile(link)
            createSymlink("..", link)
        true
      var diagnostics: seq[Diagnostic]
      check walkFiles(
        fixture.root, opts, visit, diagnostics, env = tableLookup(isolated.env)
      ) == wsDone
      checkPaths(paths, [nativePath("d/a.txt"), nativePath("x/in.txt")])
      check diagnostics ==
        @[
          "File system loop found: " & fixture.path("d/b") & " points to an ancestor " &
            fixture.root
        ]
      check diagnostics.mapIt(it.kind) == @[dkLoop]

  test "a followed loop is reported even when left out, a broken link only when not":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("d/.ignore", "up\nbroken\n")
    discard fixture.file("d/keep.txt")
    var created = false
    try:
      discard fixture.symlink("d/up", "..")
      discard fixture.symlink("d/.hup", "..")
      discard fixture.symlink("d/broken", "nowhere")
      discard fixture.symlink("d/.hbroken", "nowhere")
      discard fixture.symlink("d/shown-broken", "nowhere")
      created = true
    except OSError:
      discard

    if created:
      var opts = defaultWalkOptions()
      opts.followLinks = true
      opts.sorted = true
      let walked = runWalk(isolated, fixture.root, opts)
      checkPaths(walked.paths, [nativePath("d/keep.txt")])
      let diagnostics = walked.diagnostics.sorted
      check diagnostics.len == 3
      check diagnostics[0 .. 1] ==
        @[
          "File system loop found: " & fixture.path("d/.hup") & " points to an ancestor " &
            fixture.root,
          "File system loop found: " & fixture.path("d/up") & " points to an ancestor " &
            fixture.root,
        ]
      check diagnostics[2].startsWith(
        "unable to read '" & fixture.path("d/shown-broken") & "': "
      )
      check diagnostics.mapIt(it.kind) == @[dkLoop, dkLoop, dkBrokenLink]
      opts.sorted = false
      let team = runTeamWalk(fixture.root, opts)
      checkPaths(team.paths, [nativePath("d/keep.txt")])
      check team.diagnostics.sorted == walked.diagnostics.sorted
      # rg before 16.0 also reports ignored broken links (ripgrep #2552).
      if hasRg() and rgAtLeast(16, 0):
        let res = isolated.rg(fixture.root, ["--no-config", "--files", "--follow"])
        check res.errorOutput.count("File system loop found") == 2
        check res.errorOutput.count("shown-broken") == 1
        check res.errorOutput.splitLines().filterIt(it.len > 0).len == 3

  test "a followed link to a directory above the root is a loop":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("root/f.txt")
    discard fixture.file("sibling/s.txt")
    var created = false
    try:
      discard fixture.symlink("root/up", "..")
      created = true
    except OSError:
      discard

    if created:
      let root = fixture.path("root")
      # Named as rg names it, by the path with no link in it.
      let expected = @[
        "File system loop found: " & root / "up" & " points to an ancestor " &
          expandFilename(fixture.root)
      ]
      var opts = defaultWalkOptions()
      opts.followLinks = true
      for sorted in [true, false]:
        opts.sorted = sorted
        let walked = runWalk(isolated, root, opts)
        checkPaths(walked.paths, ["f.txt"])
        check walked.diagnostics == expected
      let team = runTeamWalk(root, opts)
      checkPaths(team.paths, ["f.txt"])
      check team.diagnostics == expected
      # rg misses loops above the root before 16.0 (ripgrep #3534).
      if hasRg() and rgAtLeast(16, 0):
        let res = isolated.rg(root, ["--no-config", "--files", "--follow"])
        let line = res.errorOutput.strip()
        # rg is given no path, so it names the link from its implicit `./`,
        # which it joins with `/` on Windows too.
        check "./up points to an ancestor " in line
        # rg names the ancestor by its canonical path, which on Windows has a
        # `\\?\` prefix and long names where the temp path has 8.3 ones.
        check line.endsWith(DirSep & fixture.root.lastPathPart)

  when defined(posix):
    test "a followed link to a target that cannot be reached is a failure, not a broken link":
      if geteuid() == 0:
        skip()
      else:
        let fixture = newFixture()
        defer:
          fixture.remove()
        let isolated = newIsolatedEnv()
        defer:
          isolated.remove()
        discard fixture.file("locked/a.txt")
        discard fixture.file("d/keep.txt")
        discard fixture.symlink("d/link", fixture.path("locked/a.txt"))
        discard chmod(fixture.path("locked").cstring, Mode(0))
        defer:
          discard chmod(fixture.path("locked").cstring, Mode(0o700))
        var opts = defaultWalkOptions()
        opts.followLinks = true
        let res = runWalk(isolated, fixture.path("d"), opts)
        checkPaths(res.paths, ["keep.txt"])
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check res.diagnostics[0].kind == dkFailure
          check res.diagnostics[0].startsWith(
            "unable to read '" & fixture.path("d/link") & "': "
          )

  when defined(posix):
    test "a followed link through a file or to a name too long is a broken link":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.file("a.txt")
      discard fixture.symlink("through", "a.txt/x")
      discard fixture.symlink("long", 'x'.repeat(300))
      var opts = defaultWalkOptions()
      opts.followLinks = true
      opts.sorted = true
      let res = runWalk(isolated, fixture.root, opts)
      checkPaths(res.paths, ["a.txt"])
      check res.diagnostics.len == 2
      check res.diagnostics.mapIt(it.kind) == @[dkBrokenLink, dkBrokenLink]
      check res.diagnostics.allIt(it.startsWith("unable to read '"))

  when defined(posix):
    test "a directory replaced by a symlink after its parent is listed is refused":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("a.txt")
      discard fixture.dir("d")
      discard outside.file("secret.txt")
      let outcome = runSwappingWalk(
        fixture.root,
        "a.txt",
        fixture.path("d"),
        "",
        outside.root,
        tableLookup(isolated.env),
      )
      check outcome.status == wsDone
      checkPaths(outcome.paths, ["a.txt"])
      check outcome.diagnostics.len == 1
      check fixture.path("d") in outcome.diagnostics[0]

    test "a replaced ancestor of a queued directory is refused too":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("0.txt")
      discard fixture.dir("a/b")
      discard outside.dir("b")
      discard outside.file("b/secret.txt")
      let outcome = runSwappingWalk(
        fixture.root,
        "0.txt",
        fixture.path("a/b"),
        fixture.path("a"),
        outside.root,
        tableLookup(isolated.env),
      )
      check outcome.status == wsDone
      checkPaths(outcome.paths, ["0.txt"])
      check outcome.diagnostics.len == 1
      check fixture.path("a") in outcome.diagnostics[0]

    test "a parent replaced while its subtree is walked is refused":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("a/0.txt")
      discard fixture.dir("a/b")
      discard outside.dir("b")
      discard outside.file("b/secret.txt")
      let outcome = runSwappingWalk(
        fixture.root,
        "a/0.txt",
        fixture.path("a/b"),
        fixture.path("a"),
        outside.root,
        tableLookup(isolated.env),
      )
      check outcome.status == wsDone
      checkPaths(outcome.paths, ["a/0.txt"])
      check outcome.diagnostics.len == 1
      check fixture.path("a") in outcome.diagnostics[0]

    test "a grandparent replaced while its subtree is walked is refused":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("a/b/0.txt")
      discard fixture.dir("a/b/c")
      discard outside.file("b/c/secret.txt")
      let outcome = runSwappingWalk(
        fixture.root,
        "a/b/0.txt",
        fixture.path("a"),
        "",
        outside.root,
        tableLookup(isolated.env),
      )
      check outcome.status == wsDone
      checkPaths(outcome.paths, [nativePath("a/b/0.txt")])
      check outcome.diagnostics.len == 1
      check fixture.path("a") in outcome.diagnostics[0]

    test "a refused directory's ignore file is not read":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("a.txt")
      discard fixture.dir("d")
      discard outside.file(".ignore", "*.log\n")
      # Reading it through the link would add a second diagnostic.
      doAssert chmod(outside.path(".ignore").cstring, Mode(0o000)) == 0
      let outcome = runSwappingWalk(
        fixture.root,
        "a.txt",
        fixture.path("d"),
        "",
        outside.root,
        tableLookup(isolated.env),
      )
      check outcome.status == wsDone
      checkPaths(outcome.paths, ["a.txt"])
      check outcome.diagnostics.len == 1
      check fixture.path("d") in outcome.diagnostics[0]

  test "a team reports a root it cannot open and ends":
    let fixture = newFixture()
    defer:
      fixture.remove()
    var team = newWalkTeam(fixture.path("missing"), defaultWalkOptions(), 1)
    defer:
      destroyWalkTeam(team)
    var visits: Atomic[int]
    var diagnostics: seq[Diagnostic]
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      discard visits.fetchAdd(1)
      true
    check runWalkJob(addr team, visit, diagnostics) == wsDone
    check visits.load() == 0
    check diagnostics.len == 1
    check fixture.path("missing") in diagnostics[0]

  test "a root with a NUL byte is refused":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    var visits: Atomic[int]
    var diagnostics: seq[Diagnostic]
    var rootDir = noRootDirHandle
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      discard visits.fetchAdd(1)
      true
    let status = walkFilesWithRoot(
      fixture.root & "\0suffix",
      defaultWalkOptions(),
      visit,
      diagnostics,
      rootDir = rootDir,
    )
    check status == wsDone
    check visits.load() == 0
    check rootDir == noRootDirHandle
    check diagnostics.len == 1
    check "NUL byte" in diagnostics[0]

  test "walk options honor every ignore file by default":
    check allIgnoreSources == {isGit, isGitExclude, isGitGlobal, isDotIgnore}
    check defaultWalkOptions() == WalkOptions()
    check WalkOptions().ignoreFiles == allIgnoreSources
    check WalkOptions(hidden: true).ignoreFiles == allIgnoreSources
    check not WalkOptions().hidden
    check not WalkOptions().sorted

  test "ignore rules are applied while walking":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "*.log\n!keep.log\nbuild/\n!build/keep.txt\n")
    discard fixture.file(".ignore", "*.tmp\n")
    discard fixture.file("a.log")
    discard fixture.file("keep.log")
    discard fixture.file("b.tmp")
    discard fixture.file("c.txt")
    discard fixture.file("build/keep.txt")
    discard fixture.file("sub/.gitignore", "x.txt\n")
    discard fixture.file("sub/x.txt")
    discard fixture.file("sub/y.txt")

    var opts = defaultWalkOptions()
    opts.sorted = true
    checkPaths(
      runWalk(isolated, fixture.root, opts).paths,
      ["c.txt", "keep.log", nativePath("sub/y.txt")],
    )
    check runWalk(isolated, fixture.root, opts).status == wsDone
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "a whitelisted hidden entry is emitted":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "!.hidden\n")
    discard fixture.file(".hidden")
    discard fixture.file(".other")
    discard fixture.file("normal")

    var opts = defaultWalkOptions()
    opts.sorted = true
    checkPaths(runWalk(isolated, fixture.root, opts).paths, [".hidden", "normal"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "whitelisted hidden directories are descended into":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    # `!*/` whitelists directories, so the walk enters the hidden `.git` and
    # `.hidden-dir`; the hidden file `.hidden` stays excluded.
    discard fixture.gitDir(".git")
    discard fixture.file(".git/HEAD", "ref: refs/heads/main\n")
    discard fixture.file(".gitignore", "!*/\n")
    discard fixture.file(".hidden")
    discard fixture.file(".hidden-dir/inside.txt")
    discard fixture.file("normal")

    var opts = defaultWalkOptions()
    opts.sorted = true
    checkPaths(
      runWalk(isolated, fixture.root, opts).paths,
      [nativePath(".git/HEAD"), nativePath(".hidden-dir/inside.txt"), "normal"],
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "globs override the ignore files as rg's --glob does":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "build/\nign.nim\n")
    for name in [
      "a.nim", "b.txt", "ign.nim", ".g.nim", "src/c.nim", "src/i.txt", "src/sub/d.nim",
      "build/e.nim", ".hid/f.nim", "vendor/h.nim",
    ]:
      discard fixture.file(name)

    proc walked(globs: seq[string], sorted = true): seq[string] =
      var opts = defaultWalkOptions()
      opts.sorted = sorted
      opts.globs = globs
      result = runWalk(isolated, fixture.root, opts).paths
      if not sorted:
        result.sort()

    # An include beats the ignore files and the hidden flag, and drops every
    # file it does not match; directories are still walked.
    checkPaths(
      walked(@["*.nim"]),
      [
        ".g.nim",
        "a.nim",
        "ign.nim",
        nativePath("src/c.nim"),
        nativePath("src/sub/d.nim"),
        nativePath("vendor/h.nim"),
      ],
    )
    # An include that names an ignored directory walks it.
    checkPaths(
      walked(@["build", "*.nim", "!src/**"]),
      [
        ".g.nim",
        "a.nim",
        nativePath("build/e.nim"),
        "ign.nim",
        nativePath("vendor/h.nim"),
      ],
    )
    # An exclude prunes a directory; the last match wins.
    checkPaths(walked(@["!vendor", "!*.txt", "b.txt"]), ["b.txt"])
    checkPaths(
      walked(@["!vendor", "!sub"]),
      ["a.nim", "b.txt", nativePath("src/c.nim"), nativePath("src/i.txt")],
    )
    # Blank globs and comments are dropped, as rg drops them.
    checkPaths(walked(@["", "#a.nim"]), walked(@[]))
    # A `{a,b}` group matches each alternative.
    checkPaths(walked(@["*.{txt,x}", "!src/**"]), ["b.txt"])
    # A glob rg refuses raises before the walk opens anything.
    for glob in [
      "a[", "a\\", "[]", "a{b", "a}", "{a,[}", "[z-a]", "[a--]", "[c-d-b]", "[[:alpha:]"
    ]:
      checkpoint "glob: " & glob
      expect GlobError:
        discard walked(@["*.nim", glob])
      var teamOpts = defaultWalkOptions()
      teamOpts.globs = @[glob]
      expect GlobError:
        discard runTeamBatchedWalk(fixture.root, teamOpts)

    let cases = [
      @["*.nim"],
      @["!*.nim"],
      @["*.nim", "!src/**"],
      @["build"],
      @["build", "*.nim"],
      @[".hid", "*.nim"],
      @["!vendor"],
      @["src/*.nim"],
      @["/a.nim"],
      @["*.nim", "!sub"],
      @["sub/"],
      @["**/sub/*.nim"],
      @["#x", ""],
      @["!*.txt", "b.txt"],
      @["*.{nim,txt}"],
      @["!*.{nim,txt}"],
      @["{src,vendor}/*.nim"],
      @["[ab].{nim,t{x,y}t}"],
      @["a{.nim,}"],
      @["{,}"],
      @["*.nim", "!{src,vendor}"],
      # An unknown class name is no error and adds a `[` alone.
      @["[[:foo:]]"],
      @["[a-c].nim"],
      # A `-` moves the end of the range before it.
      @["[a-c-b].*"],
      # A POSIX class is one member, and a `-` extends its last range.
      @["[[:alpha:]].nim"],
      @["{a,[[:alpha:],}]x}.nim"],
      @["[[:digit:]-b].*"],
      # A backslash in brackets is a member, not an escape.
      @["[\\]"],
      @["[\\b].txt"],
      @["[\\-c].nim"],
      # A `/` that starts an alternative is literal, not an anchor.
      @["{/a.nim,b.txt}"],
      @["!{/vendor,x}"],
      # An alternative that expands to nothing is dropped.
      @["*.nim", "!src{{},x}"],
      @["a{.nim,{}}"],
      # Thirteen two-way groups, more alternatives than 4096.
      @["{a,b}{.,x}{n,y}{i,z}{m,w}" & "{*,q}".repeat(8)],
    ]
    for globs in cases:
      checkpoint "globs: " & $globs
      check walked(globs, sorted = false) == walked(globs)
      var team: seq[string]
      var teamOpts = defaultWalkOptions()
      teamOpts.globs = globs
      for batch in runTeamBatchedWalk(fixture.root, teamOpts).batches:
        team.add batch.paths
      team.sort()
      check team == walked(globs, sorted = false)
      # rg reads POSIX classes in globs since 16.0.0.
      let posixClass = globs.anyIt("[:" in it)
      if hasRg() and (not posixClass or rgAtLeast(16, 0)):
        var opts = defaultWalkOptions()
        opts.sorted = true
        opts.globs = globs
        checkAgainstRg(isolated, fixture.root, opts)

  test "an unsorted walk emits every file":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file(".hidden")
    discard fixture.file("a.log")
    discard fixture.file("b.txt")
    discard fixture.file("sub/c.log")
    discard fixture.file("sub/d.txt")

    let opts = defaultWalkOptions()
    let res = runWalk(isolated, fixture.root, opts)
    var paths = res.paths
    paths.sort()
    check res.status == wsDone
    checkPaths(paths, ["b.txt", nativePath("sub/d.txt")])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  when defined(shirabeTestHooks):
    test "ignore files are found by the listing, in long directories too":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      # With the head lowered to one entry, every directory of more than one
      # takes the long path on POSIX, and its ignore file or marker comes after the
      # head in whatever order the file system lists it.
      discard fixture.gitDir("big/.git")
      discard fixture.file("big/.gitignore", "*.txt\n!f7.txt\n")
      for i in 0 ..< 20:
        discard fixture.file("big/f" & $i & ".txt")
      discard fixture.jjDir("jj/.jj")
      discard fixture.file("jj/.gitignore", "w\n")
      discard fixture.file("jj/v")
      discard fixture.file("jj/w")
      discard fixture.file("small/.rgignore", "x\n")
      discard fixture.file("small/x")
      discard fixture.file("small/y")

      let expected =
        [nativePath("big/f7.txt"), nativePath("jj/v"), nativePath("small/y")]
      let head = listingHead
      let poolHead = poolListingHead
      defer:
        listingHead = head
        poolListingHead = poolHead
      for lowered in [false, true]:
        listingHead = (if lowered: 1 else: head)
        poolListingHead = (if lowered: 1 else: poolHead)
        var opts = defaultWalkOptions()
        opts.sorted = true
        checkPaths(runWalk(isolated, fixture.root, opts).paths, expected)
        opts.sorted = false
        var paths = runWalk(isolated, fixture.root, opts).paths
        paths.sort()
        checkPaths(paths, expected)
        paths = runTeamWalk(fixture.root, opts).paths
        paths.sort()
        checkPaths(paths, expected)
      if hasRg():
        checkAgainstRg(isolated, fixture.root, defaultWalkOptions())

  when defined(shirabeTestHooks) and defined(linux):
    test "a listing read in many getdents64 calls loses no entry":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      # A 512-byte buffer holds one entry of a 255-byte name and few of the
      # short ones, so a listing takes many calls. With the default heads,
      # `walkFiles` reads all of `many` within its head and only the team
      # walk resumes after its own; with the heads lowered, both resume.
      var expected: seq[string]
      let long = repeat('n', 255)
      discard fixture.file("many/" & long)
      expected.add nativePath("many/" & long)
      discard fixture.file("many/.ignore", "*.skip\n")
      for i in 0 ..< 300:
        discard fixture.file("many/f" & $i & ".txt")
        expected.add nativePath("many/f" & $i & ".txt")
        discard fixture.file("many/g" & $i & ".skip")
      discard fixture.file("many/sub/inside.txt")
      expected.add nativePath("many/sub/inside.txt")
      # Under the team's head too, yet over many buffers: a directory read
      # whole across many calls. Its `.ignore` drops the `.skip` files on the
      # lookup path as well, so this checks no entry is lost, not which path
      # it took.
      discard fixture.file("few/.ignore", "*.skip\n")
      for i in 0 ..< 8:
        let name = "few/" & repeat(char(ord('a') + i), 255)
        discard fixture.file(name)
        expected.add nativePath(name)
        discard fixture.file("few/h" & $i & ".skip")
      expected.sort()

      let buffer = direntBufferBytes
      let head = listingHead
      let poolHead = poolListingHead
      defer:
        direntBufferBytes = buffer
        listingHead = head
        poolListingHead = poolHead
      direntBufferBytes = 512
      for lowered in [false, true]:
        listingHead = (if lowered: 1 else: head)
        poolListingHead = (if lowered: 1 else: poolHead)
        var opts = defaultWalkOptions()
        opts.sorted = true
        checkPaths(runWalk(isolated, fixture.root, opts).paths, expected)
        opts.sorted = false
        var paths = runWalk(isolated, fixture.root, opts).paths
        paths.sort()
        checkPaths(paths, expected)
        paths = runTeamWalk(fixture.root, opts).paths
        paths.sort()
        checkPaths(paths, expected)

  test "the visitor can cut an unsorted walk":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("a.txt")
    discard fixture.file("sub/x.txt")

    let res = runWalk(isolated, fixture.root, maxPaths = 1)
    check res.status == wsCut
    checkPaths(res.paths, ["a.txt"])

  test "ignore rules past the path's limit are dropped with a message":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    # Each file stays far under 8 MiB, but the two together hold more rules
    # than one path keeps, so the inner one is dropped.
    let filler = repeat("a\n", 600_000)
    discard fixture.file("one/.ignore", "f1\n" & filler)
    discard fixture.file("one/f1")
    discard fixture.file("one/two/.ignore", "f2\n" & filler)
    discard fixture.file("one/two/f2")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let res = runWalk(isolated, fixture.root, opts)
    checkPaths(res.paths, [nativePath("one/two/f2")])
    check res.status == wsDone
    check res.diagnostics.len == 1
    if res.diagnostics.len == 1:
      check "over the limit for one path" in res.diagnostics[0]
      # The walk names the canonical root, which on Windows spells out a short
      # 8.3 temp path; the fixture's own directory name is unique enough.
      check fixture.root.lastPathPart / "one" / "two" / ".ignore" in res.diagnostics[0]

  when defined(shirabeTestHooks):
    test "paths past the ignore work budget are kept and reported once":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.file(".ignore", "x*\n" & "!x*y\n".repeat(100))
      for name in ["xa", "xb", "xc"]:
        discard fixture.file(name)

      var opts = defaultWalkOptions()
      opts.sorted = true
      opts.ignoreFiles = {isDotIgnore}
      check runWalk(isolated, fixture.root, opts).paths.len == 0
      pathWorkLimit = 50
      try:
        let res = runWalk(isolated, fixture.root, opts)
        checkPaths(res.paths, ["xa", "xb", "xc"])
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check "ran out of work" in res.diagnostics[0]
          check "matching no ignore rule" in res.diagnostics[0]

        opts.sorted = false
        let team = runTeamWalk(fixture.root, opts)
        check team.status == wsDone
        checkPaths(team.paths.sorted, ["xa", "xb", "xc"])
        check team.diagnostics.len == 1
      finally:
        pathWorkLimit = 0

    test "a file past the glob work budget is left to the ignore files":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.file("ababababab")
      discard fixture.file("keep.txt")

      var opts = defaultWalkOptions()
      opts.sorted = true
      opts.ignoreFiles = {}
      opts.globs = @["{a,b}".repeat(10)]
      checkPaths(runWalk(isolated, fixture.root, opts).paths, ["ababababab"])
      globWorkLimit = 10
      try:
        # `keep.txt` is turned down within the budget, so it is still left out.
        let res = runWalk(isolated, fixture.root, opts)
        checkPaths(res.paths, ["ababababab"])
        check res.diagnostics.len == 1
        if res.diagnostics.len == 1:
          check "left to the ignore files" in res.diagnostics[0]
      finally:
        globWorkLimit = 0

  test "a walk counts only the ignore rules in effect on a path":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    # Together the files pass the limit, but a path holds the rules of one
    # directory at a time.
    let filler = repeat("a\n", 600_000)
    discard fixture.file("one/.ignore", "f1\n" & filler)
    discard fixture.file("one/f1")
    discard fixture.file("two/.ignore", "f2\n" & filler)
    discard fixture.file("two/f2")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let res = runWalk(isolated, fixture.root, opts)
    checkPaths(res.paths, [])
    check res.status == wsDone
    check res.diagnostics.len == 0

  test "comment lines do not count against the path's rule limit":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("one/.ignore", "f1\n" & repeat("a\n", 600_000))
    discard fixture.file("one/f1")
    discard fixture.file("one/two/.ignore", "f2\n" & repeat("#\n", 600_000))
    discard fixture.file("one/two/f2")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let res = runWalk(isolated, fixture.root, opts)
    checkPaths(res.paths, [])
    check res.status == wsDone
    check res.diagnostics.len == 0

  test "dot ignore files work outside a repository":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".ignore", "*.tmp\n")
    discard fixture.file("a.tmp")
    discard fixture.file("b.txt")

    var opts = defaultWalkOptions()
    opts.sorted = true
    checkPaths(runWalk(isolated, fixture.root, opts).paths, ["b.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "no ignore sources still drops hidden entries":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".hidden")
    discard fixture.file(".gitignore", "*.txt\n")
    discard fixture.file("a.txt")

    var opts = defaultWalkOptions()
    opts.sorted = true
    opts.ignoreFiles = {}
    checkPaths(runWalk(isolated, fixture.root, opts).paths, ["a.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "a missing root is a diagnostic":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    let res = runWalk(isolated, fixture.path("missing"))
    check res.paths.len == 0
    check res.status == wsDone
    check res.diagnostics.len == 1
    check fixture.path("missing") in res.diagnostics[0]

  test "a file root is a diagnostic":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("root.txt")
    let res = runWalk(isolated, fixture.path("root.txt"))
    check res.paths.len == 0
    check res.status == wsDone
    check res.diagnostics.len == 1
    check fixture.path("root.txt") in res.diagnostics[0]

  when not defined(windows):
    test "diagnostics are handed over before a directory's files are shared":
      if geteuid() == 0:
        skip()
      else:
        let fixture = newFixture()
        defer:
          fixture.remove()
        let ignorePath = fixture.file("d/.ignore", "*.log\n")
        for i in 0 ..< 40:
          discard fixture.file("d/f" & $i)
        discard chmod(ignorePath.cstring, Mode(0))
        defer:
          discard chmod(ignorePath.cstring, Mode(0o600))
        for queueFiles in [true, false]:
          let outcome = runTeamHandingOver(fixture.root, queueFiles)
          check outcome.status == wsDone
          check outcome.visits == 40
          check outcome.held == 0
          check outcome.handed == 1

    test "diagnostics of a directory without files are handed over":
      if geteuid() == 0:
        skip()
      else:
        let fixture = newFixture()
        defer:
          fixture.remove()
        discard fixture.file("denied/f")
        let denied = fixture.path("denied")
        discard chmod(denied.cstring, Mode(0))
        defer:
          discard chmod(denied.cstring, Mode(0o700))
        for queueFiles in [true, false]:
          let outcome = runTeamHandingOver(fixture.root, queueFiles)
          check outcome.status == wsDone
          check outcome.handed == 1
          check outcome.left == 0

    test "unreadable directories are reported and the walk continues":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      if geteuid() == 0:
        skip()
      else:
        discard fixture.dir("a-locked")
        discard fixture.file("a-locked/hidden.txt")
        discard fixture.file("secret.txt")
        discard fixture.file("z.txt")
        let locked = fixture.path("a-locked")
        let secret = fixture.path("secret.txt")
        defer:
          discard chmod(locked.cstring, 0o755)
          discard chmod(secret.cstring, 0o644)
        if chmod(locked.cstring, 0) != 0 or chmod(secret.cstring, 0) != 0:
          raiseOSError(osLastError())

        var opts = defaultWalkOptions()
        opts.sorted = true
        let res = runWalk(isolated, fixture.root, opts)
        # The unreadable file is listed; only the directory is reported.
        checkPaths(res.paths, ["secret.txt", "z.txt"])
        check res.status == wsDone
        check res.diagnostics.len == 1
        check locked in res.diagnostics[0]

    test "report takes diagnostics as each directory ends":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      if geteuid() == 0:
        skip()
      else:
        # No file is visited, so only `report` can take the messages.
        var locked: seq[string]
        for d in 0 ..< 4:
          discard fixture.dir("d" & $d & "/locked")
          locked.add fixture.path("d" & $d & "/locked")
        defer:
          for path in locked:
            discard chmod(path.cstring, 0o755)
        for path in locked:
          if chmod(path.cstring, 0) != 0:
            raiseOSError(osLastError())

        proc walkReporting(root: string, env: EnvLookup): (WalkStatus, int, int, int) =
          var opts = defaultWalkOptions()
          opts.sorted = true
          var diagnostics: seq[Diagnostic]
          var taken = 0
          var most = 0
          let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
            true
          let report: WalkReport = proc() {.closure, gcsafe.} =
            most = max(most, diagnostics.len)
            taken += diagnostics.len
            diagnostics.setLen(0)
          let status =
            walkFiles(root, opts, visit, diagnostics, env = env, report = report)
          (status, diagnostics.len, taken, most)

        let (status, left, taken, most) =
          walkReporting(fixture.root, tableLookup(isolated.env))
        check status == wsDone
        check left == 0
        check taken == 4
        check most == 1

suite "walk order":
  test "sorted walks each directory by name, depth first":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    # The full-path byte order would put `a.txt/f2` before `a/f`, so these
    # names pin the per-directory order rg uses for `--sort path`.
    # `D` rather than `B`, which would be the same directory as `b` on a
    # case-insensitive file system.
    discard fixture.dir("D")
    discard fixture.file("D/x")
    discard fixture.file("Dz")
    discard fixture.dir("a")
    discard fixture.file("a/f")
    discard fixture.dir("a.txt")
    discard fixture.file("a.txt/f2")
    discard fixture.dir("b")
    discard fixture.file("b/g")
    discard fixture.dir("c/d")
    discard fixture.file("c/d/i")
    discard fixture.file("c/h")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let expected = [
      nativePath("D/x"),
      "Dz",
      nativePath("a/f"),
      nativePath("a.txt/f2"),
      nativePath("b/g"),
      nativePath("c/d/i"),
      nativePath("c/h"),
    ]
    checkPaths(runWalk(isolated, fixture.root, opts).paths, expected)
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)

  test "a deep tree is walked without growing the call stack":
    # macOS and Windows cap a path well below this depth.
    when defined(linux):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      const depth = 1500
      var rel = "a"
      for _ in 1 ..< depth:
        rel.add "/a"
      discard fixture.file(rel & "/leaf.txt")
      discard fixture.file("z.txt")
      for sorted in [false, true]:
        var opts = defaultWalkOptions()
        opts.sorted = sorted
        let res = runWalk(isolated, fixture.root, opts)
        check res.status == wsDone
        check res.diagnostics.len == 0
        check sorted(res.paths) == @[nativePath(rel & "/leaf.txt"), "z.txt"]
    else:
      skip()

  test "sorted order for non-ASCII names agrees with rg":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.file("e.txt")
      discard fixture.file("é.txt")
      discard fixture.file("😀.txt")

      var opts = defaultWalkOptions()
      opts.sorted = true
      checkAgainstRg(isolated, fixture.root, opts)

proc walkRaisingStop(
    isolated: IsolatedEnv, root: string, opts: WalkOptions, stopAfter: int
): WalkOutcome =
  ## Stops the walk once `stopAfter` files have been seen, as a pool would
  ## when the result queue has enough.
  var paths: seq[string]
  var diagnostics: seq[Diagnostic]
  var stop: Atomic[bool]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    paths.add path
    if paths.len == stopAfter:
      stop.store(true)
    true
  result.status =
    walkFiles(root, opts, visit, diagnostics, addr stop, tableLookup(isolated.env))
  result.paths = paths
  result.diagnostics = diagnostics

suite "walk stop":
  test "the stop flag is read between directories":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.dir("a")
    discard fixture.file("a/x")
    discard fixture.file("a/y")
    discard fixture.dir("b")
    discard fixture.file("b/z")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let res = walkRaisingStop(isolated, fixture.root, opts, stopAfter = 1)

    # The directory already entered is finished; the next one is not started.
    check res.status == wsStopped
    checkPaths(res.paths, [nativePath("a/x"), nativePath("a/y")])

  test "a stop flag raised before the walk yields nothing":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("a.txt")
    var stop: Atomic[bool]
    stop.store(true)
    let res = runWalk(isolated, fixture.root, stop = addr stop)
    check res.status == wsStopped
    check res.paths.len == 0

  test "a stopped walk does not open the root":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    # Opening a missing root would report it; a stopped walk must not.
    var stop: Atomic[bool]
    stop.store(true)
    let res = runWalk(isolated, fixture.path("missing"), stop = addr stop)
    check res.status == wsStopped
    check res.paths.len == 0
    check res.diagnostics.len == 0

  test "a stopped walk does not build the ignore stack":
    let fixture = newFixture()
    defer:
      fixture.remove()

    # Building the stack reads the environment for the global git config,
    # and resolves and opens paths that can block. A stopped walk must not.
    discard fixture.file("a.txt")
    var lookups = 0
    let env: EnvLookup = proc(key: string): Option[string] {.closure, gcsafe.} =
      inc lookups
      none(string)
    var stop: Atomic[bool]
    stop.store(true)
    var diagnostics: seq[Diagnostic]
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      true
    let status =
      walkFiles(fixture.root, defaultWalkOptions(), visit, diagnostics, addr stop, env)
    check status == wsStopped
    check lookups == 0
    check diagnostics.len == 0

  test "the visitor can cut the walk":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.dir("a")
    discard fixture.file("a/x")
    discard fixture.file("a/y")
    discard fixture.file("b.txt")

    var opts = defaultWalkOptions()
    opts.sorted = true
    let res = runWalk(isolated, fixture.root, opts, maxPaths = 1)
    check res.status == wsCut
    checkPaths(res.paths, [nativePath("a/x")])

suite "walk team":
  when defined(shirabeTestHooks):
    test "a team's glob automata go when its walk is over":
      # Its rules get new ids, so automata kept past the walk would never be
      # found again. They are kept in the slot of the job, not in the thread's
      # own.
      let fixture = automataFixture()
      defer:
        fixture.remove()
      startCountingAutomata()
      let outcome = runTeamKeepingAutomata(fixture.root)
      check outcome.status == wsDone
      check outcome.paths.len == 20
      check outcome.paths.allIt(it.endsWith("abcd.txt"))
      check dfaStarts + machineRuns > 0
      check outcome.kept > 0
      check outcome.keptAfter == 0
      check threadAutomataBytes() == 0

    test "the glob automata of a job that left go when the walk is over":
      # A proc, so the closures capture locals rather than globals.
      proc run() =
        let fixture = automataFixture()
        defer:
          fixture.remove()
        startCountingAutomata()
        var pause: Atomic[bool]
        var team = newWalkTeam(
          fixture.root, WalkOptions(ignoreFiles: {isDotIgnore}), 2, pause = addr pause
        )
        defer:
          destroyWalkTeam(team)
        var paths: seq[string]
        let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
          paths.add path
          true
        var diagnostics: seq[Diagnostic]
        let stay: WalkResume = proc(count: int) {.closure, gcsafe.} =
          discard
        var helped = wsFailed
        var keptBefore, keptAfter = 0
        let resume: WalkResume = proc(count: int) {.closure, gcsafe.} =
          # The first job holds the first slot and one of the directories it
          # queued, so the helper takes the second slot, reads the other
          # directories and leaves.
          keptBefore = keptAutomataBytes(team)
          helped =
            runWalkJob(addr team, visit, diagnostics, optional = true, resume = stay)
          keptAfter = keptAutomataBytes(team)

        # An optional job leaves before the root is read, so the next job
        # resumes one for the directories it queues.
        pause.store(true)
        check runWalkJob(addr team, visit, diagnostics, optional = true, resume = stay) ==
          wsLeft
        pause.store(false)
        check runWalkJob(addr team, visit, diagnostics, resume = resume) == wsDone
        check helped == wsLeft
        check keptAfter > keptBefore
        check paths.len == 20
        check diagnostics.len == 0
        # The slot the helper left is not taken again, and the walk is over.
        check keptAutomataBytes(team) == 0
        check threadAutomataBytes() == 0

      run()

  test "sorted options are refused with ValueError":
    var opts = defaultWalkOptions()
    opts.sorted = true
    expect ValueError:
      discard newWalkTeam(".", opts, 1)

  test "an optional job fails a team that queues files":
    var team = newWalkTeam(".", defaultWalkOptions(), 2, queueFiles = true)
    defer:
      destroyWalkTeam(team)
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      true
    var diagnostics: seq[Diagnostic]
    expect ValueError:
      discard runWalkJob(addr team, visit, diagnostics, optional = true)
    # The team failed instead of staying pending for the other jobs.
    check runWalkJob(addr team, visit, diagnostics) == wsFailed

  test "stop releases jobs waiting for setup":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    var c: TeamStopContext
    initLock(c.lock)
    initCond(c.cond)
    c.team = newWalkTeam(fixture.root, opts, 2, addr c.stop, blockingTeamSetup, addr c)
    defer:
      destroyWalkTeam(c.team)
      deinitCond(c.cond)
      deinitLock(c.lock)

    var threads: array[2, Thread[TeamStopArg]]
    for i in 0 ..< threads.len:
      createThread(threads[i], teamStopWorker, TeamStopArg(context: addr c, slot: i))
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while not c.entered.load() and getMonoTime() < deadline:
      sleep(1)
    check c.entered.load()

    c.stop.store(true)
    wakeWalkTeam(addr c.team)
    while c.done.load() == 0 and getMonoTime() < deadline:
      sleep(1)
    check c.done.load() == 1

    withLock c.lock:
      c.releaseSetup = true
      broadcast c.cond
    for i in 0 ..< threads.len:
      joinThread(threads[i])
    for i in 0 ..< c.statuses.len:
      check c.statuses[i].load() == ord(wsStopped)

  test "a failed setup does not load the global rules again":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file(".git/HEAD")
    discard fixture.file("a.txt")
    let env = newFixture("shirabe-walk-env-")
    defer:
      env.remove()
    discard env.file("xdg/git/ignore", "*.txt\n")
    let snapshot = saveProcessEnv()
    isolateProcessEnv(env)
    defer:
      restoreProcessEnv(snapshot)

    let res = runTeamFailingSetup(fixture.root)
    check res.status == wsDone
    checkPaths(res.visited, ["a.txt"])
    check res.diagnostics.len == 1

  test "a stopping job leaves stopped status for waiters":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("d/f")
    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    var c: TeamWorkStopContext
    initLock(c.lock)
    initCond(c.cond)
    c.team = newWalkTeam(fixture.root, opts, 2, addr c.stop)
    defer:
      destroyWalkTeam(c.team)
      deinitCond(c.cond)
      deinitLock(c.lock)

    var threads: array[2, Thread[TeamWorkStopArg]]
    for i in 0 ..< threads.len:
      createThread(
        threads[i], teamWorkStopWorker, TeamWorkStopArg(context: addr c, slot: i)
      )
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while not c.entered.load() and getMonoTime() < deadline:
      sleep(1)
    check c.entered.load()

    c.stop.store(true)
    # Let the finishing job broadcast after it observes the stop flag.
    withLock c.lock:
      c.release = true
      broadcast c.cond
    for i in 0 ..< threads.len:
      joinThread(threads[i])
    for i in 0 ..< c.statuses.len:
      check c.statuses[i].load() == ord(wsStopped)

  test "a visitor cut stops every job":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("cut/f0")
    for i in 0 ..< 100:
      discard fixture.file("keep/f" & $i)
    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    var c: TeamVisitorContext
    c.team = newWalkTeam(fixture.root, opts, 2)
    defer:
      destroyWalkTeam(c.team)
    var threads: array[2, Thread[TeamVisitorArg]]
    for i in 0 ..< threads.len:
      createThread(
        threads[i], teamVisitorWorker, TeamVisitorArg(context: addr c, slot: i)
      )
    for i in 0 ..< threads.len:
      joinThread(threads[i])
    for i in 0 ..< c.statuses.len:
      check c.statuses[i].load() == ord(wsCut)
    check c.afterCut.load() == 0

  test "queued files of a flat directory are shared between jobs":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 200:
      discard fixture.file("f" & $i)
    # The held job keeps only the file it visits.
    let res = runHeldTeam(fixture.root, "", 199)
    check res.reached
    check res.visits == 200

  test "a job ends while another visits the last file":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for name in ["big", "f0", "f1"]:
      discard fixture.file(name)
    let res = runHeldTeam(fixture.root, "big", 2, wantedFinished = 1)
    check res.reached
    check res.visits == 3

  test "a subdirectory is read while a file of its parent is visited":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("big")
    for i in 0 ..< 50:
      discard fixture.file("sub/f" & $i)
    let res = runHeldTeam(fixture.root, "big", 50)
    check res.reached
    check res.visits == 51

  test "a visitor exception fails the team and discards queued work":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a/inside.txt")
    discard fixture.file("b/inside.txt")
    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let res = runTeamRaising(fixture.root, opts)
    check res.status == wsFailed
    check res.diagnostics.len == 1
    if res.diagnostics.len == 1:
      check "visitor failed" in res.diagnostics[0]
    check res.visited.len == 1

  test "a paused optional job leaves after its task and is resumed":
    # A proc, so the visitor captures locals rather than globals.
    proc run() =
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("top.txt")
      discard fixture.file("a/f.txt")
      discard fixture.file("b/f.txt")
      var opts = defaultWalkOptions()
      opts.ignoreFiles = {}
      var pause: Atomic[bool]
      var team = newWalkTeam(fixture.root, opts, 2, pause = addr pause)
      defer:
        destroyWalkTeam(team)
      var visited: seq[string]
      let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
        visited.add path
        # The team is paused while the root is read.
        if visited.len == 1:
          pause.store(true)
        true
      var diagnostics: seq[Diagnostic]
      var resumed = 0
      let resume: WalkResume = proc(count: int) {.closure, gcsafe.} =
        resumed += count

      # The job finishes the root, then leaves instead of taking a child.
      check runWalkJob(addr team, visit, diagnostics, optional = true, resume = resume) ==
        wsLeft
      check visited == @["top.txt"]
      check parkedJobs(team) == 1
      check resumed == 0

      pause.store(false)
      check resumeWalkTeam(addr team) == 1
      check parkedJobs(team) == 0
      check runWalkJob(addr team, visit, diagnostics, optional = true, resume = resume) ==
        wsDone
      check visited.sorted == @["a" / "f.txt", "b" / "f.txt", "top.txt"]
      check diagnostics.len == 0

    run()

  test "a resume after the pause does not count a task a signalled job takes":
    # A proc, so the visitor captures locals rather than globals.
    proc run() =
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("top.txt")
      discard fixture.file("a/f.txt")
      discard fixture.file("b/f.txt")
      var opts = defaultWalkOptions()
      opts.ignoreFiles = {}
      var pause: Atomic[bool]
      var team = newWalkTeam(fixture.root, opts, 2, pause = addr pause)
      defer:
        destroyWalkTeam(team)
      var visited: seq[string]
      let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
        visited.add path
        # The team is paused while the root is read.
        if visited.len == 1:
          pause.store(true)
        true
      var diagnostics: seq[Diagnostic]
      let resume: WalkResume = proc(count: int) {.closure, gcsafe.} =
        discard

      # The job finishes the root, then leaves with `a` and `b` queued.
      check runWalkJob(addr team, visit, diagnostics, optional = true, resume = resume) ==
        wsLeft
      check parkedJobs(team) == 1

      # Two waiting jobs are signalled for `a` and `b` and have not taken the
      # lock back when the pause is lowered, so the left job stays left.
      countSignalled(team, 2)
      pause.store(false)
      check resumeWalkTeam(addr team) == 0
      check parkedJobs(team) == 1

      # Without them the left job is resumed for the tasks.
      countSignalled(team, -2)
      check resumeWalkTeam(addr team) == 1
      check runWalkJob(addr team, visit, diagnostics, optional = true, resume = resume) ==
        wsDone
      check visited.sorted == @["a" / "f.txt", "b" / "f.txt", "top.txt"]
      check diagnostics.len == 0

    run()

  test "a resume that raises fails the team instead of losing a task":
    # A proc, so the visitor captures locals rather than globals.
    proc run() =
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a/f.txt")
      discard fixture.file("b/f.txt")
      var opts = defaultWalkOptions()
      opts.ignoreFiles = {}
      var pause: Atomic[bool]
      var team = newWalkTeam(fixture.root, opts, 2, pause = addr pause)
      defer:
        destroyWalkTeam(team)
      let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
        true
      var diagnostics: seq[Diagnostic]
      let resume: WalkResume = proc(count: int) {.closure, gcsafe.} =
        raise newException(IOError, "resume failed")

      # An optional job leaves with the root queued, so the next job resumes it.
      pause.store(true)
      check runWalkJob(addr team, visit, diagnostics, optional = true, resume = resume) ==
        wsLeft
      pause.store(false)
      # The job reads the root and holds one child as `resume` raises.
      check runWalkJob(addr team, visit, diagnostics, resume = resume) == wsFailed
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "resume failed" in diagnostics[0]
      # A held child left behind would keep the walk from ending.
      check processingDirs(team) == 0
      # The optional job that was not started is still out of the team.
      check parkedJobs(team) == 1
      check runWalkJob(addr team, visit, diagnostics) == wsFailed

    run()

  test "an idle that raises fails the team and gives the slot back":
    # A proc, so the visitor captures locals rather than globals.
    proc run() =
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("top.txt")
      discard fixture.file("a/f.txt")
      var opts = defaultWalkOptions()
      opts.ignoreFiles = {}
      var team = newWalkTeam(fixture.root, opts, 2)
      defer:
        destroyWalkTeam(team)
      let idle: WalkIdle = proc() {.closure, gcsafe.} =
        raise newException(IOError, "idle failed")
      let quiet: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
        true
      var other: seq[Diagnostic]
      var otherStatus = wsDone
      var slotsDuring = -1
      var visits = 0
      let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
        inc visits
        if visits == 1:
          # This job holds the root, so a second job finds no task and idles.
          otherStatus = runWalkJob(addr team, quiet, other, idle)
          slotsDuring = takenSlots(team)
        true
      var diagnostics: seq[Diagnostic]
      check runWalkJob(addr team, visit, diagnostics) == wsFailed
      check otherStatus == wsFailed
      check other.len == 1
      if other.len == 1:
        check "idle failed" in other[0]
      # Only the job that is still reading the root keeps its slot.
      check slotsDuring == 1
      check takenSlots(team) == 0
      check processingDirs(team) == 0
      check diagnostics.len == 0

    run()

  test "a team refuses a NUL root without calling report":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    var team = newWalkTeam(fixture.root & "\0suffix", defaultWalkOptions(), 2)
    defer:
      destroyWalkTeam(team)
    var reports: Atomic[int]
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      true
    # The caller hands the diagnostics on once the job returns, so a `report`
    # here would only add a way for the team to be left unstarted.
    let report: WalkReport = proc() {.closure, gcsafe.} =
      discard reports.fetchAdd(1)
      raise newException(IOError, "report failed")
    var diagnostics: seq[Diagnostic]
    check runWalkJob(addr team, visit, diagnostics, report = report) == wsDone
    check reports.load() == 0
    check diagnostics.len == 1
    if diagnostics.len == 1:
      check "NUL byte" in diagnostics[0]
    # A job that comes later finds the team ended instead of waiting for it
    # to start.
    var other: seq[Diagnostic]
    check runWalkJob(addr team, visit, other, report = report) == wsDone
    check reports.load() == 0
    check other.len == 0

  test "a job that a signal is waking is not woken again":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("stuck/f")
    var c: TeamStopContext
    c.team = newWalkTeam(fixture.root, defaultWalkOptions(), 2)
    defer:
      destroyWalkTeam(c.team)

    # One job holds `stuck`, so the other finds no task and waits.
    walkHold.store(true)
    defer:
      walkHold.store(false)
    var threads: array[2, Thread[TeamStopArg]]
    for i in 0 ..< threads.len:
      createThread(threads[i], teamStopWorker, TeamStopArg(context: addr c, slot: i))
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while waitingJobs(c.team) == 0 and getMonoTime() < deadline:
      sleep(1)
    check waitingJobs(c.team) == 1

    # The second count comes before the woken job takes the lock back, so
    # no job is left for it to wake.
    check wakeWaitingJobs(c.team, [1, 1]) == @[1, 0]
    while (signalledJobs(c.team) > 0 or waitingJobs(c.team) == 0) and
        getMonoTime() < deadline:
      sleep(1)
    # The woken job found no task and waits again, and a signal reaches it.
    check wakeWaitingJobs(c.team, [1]) == @[1]

    walkHold.store(false)
    for i in 0 ..< threads.len:
      joinThread(threads[i])
    for i in 0 ..< c.statuses.len:
      check c.statuses[i].load() == ord(wsDone)

  test "a left job is not resumed for a task a signalled job takes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("stuck/f")
    var c: TeamStopContext
    c.team = newWalkTeam(fixture.root, defaultWalkOptions(), 2)
    defer:
      destroyWalkTeam(c.team)

    # One job holds `stuck`, so the other finds no task and waits.
    walkHold.store(true)
    defer:
      walkHold.store(false)
    var threads: array[2, Thread[TeamStopArg]]
    for i in 0 ..< threads.len:
      createThread(threads[i], teamStopWorker, TeamStopArg(context: addr c, slot: i))
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while waitingJobs(c.team) == 0 and getMonoTime() < deadline:
      sleep(1)
    check waitingJobs(c.team) == 1

    # The first job queues 2 tasks, signals the waiting job for one and
    # takes the other. Before the signalled job takes the lock back, a second
    # job queues 2 more and takes one of the 3. The signalled job takes
    # another, so 1 is left for a left job.
    check queueResuming(c.team, [2, 2], parked = 2) == @[0, 1]

    walkHold.store(false)
    for i in 0 ..< threads.len:
      joinThread(threads[i])
    for i in 0 ..< c.statuses.len:
      check c.statuses[i].load() == ord(wsDone)

  test "a resume does not count a task a signalled job takes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("stuck/f")
    var c: TeamStopContext
    c.team = newWalkTeam(fixture.root, defaultWalkOptions(), 2)
    defer:
      destroyWalkTeam(c.team)

    # One job holds `stuck`, so the other finds no task and waits.
    walkHold.store(true)
    defer:
      walkHold.store(false)
    var threads: array[2, Thread[TeamStopArg]]
    for i in 0 ..< threads.len:
      createThread(threads[i], teamStopWorker, TeamStopArg(context: addr c, slot: i))
    let deadline = getMonoTime() + initDuration(milliseconds = drainTimeoutMs)
    while waitingJobs(c.team) == 0 and getMonoTime() < deadline:
      sleep(1)
    check waitingJobs(c.team) == 1

    # A job queues 1 task and signals the waiting job for it. The left jobs
    # are counted before the signalled job takes the lock back, so no task
    # is left for a left job.
    check signalResuming(c.team, 1, parked = 1) == (woken: 1, resumed: 0)

    walkHold.store(false)
    for i in 0 ..< threads.len:
      joinThread(threads[i])
    for i in 0 ..< c.statuses.len:
      check c.statuses[i].load() == ord(wsDone)

  test "child ignore files are loaded when the child is visited":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("trigger.txt")
    discard fixture.file("child/.ignore", "*.log\n")
    discard fixture.file("child/a.log")
    discard fixture.file("child/b.txt")
    let res = runTeamUpdatingIgnore(fixture.root, fixture.path("child/.ignore"))
    check res.status == wsDone
    check res.diagnostics.len == 0
    checkPaths(res.visited, ["trigger.txt", nativePath("child/a.log")])

  test "a team keeps levels only for the directories with rules":
    let bare = newFixture()
    defer:
      bare.remove()
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 100:
      discard bare.file("d" & $i & "/f.txt")
      discard fixture.file("d" & $i & "/f.txt")
    for i in 0 ..< 10:
      discard fixture.file("r" & $i & "/.ignore", "*.log\n")
      discard fixture.file("r" & $i & "/drop.log")
    # The root and its ancestors have levels, as many in either fixture.
    let base = runTeamLevels(bare.root)
    check base.status == wsDone
    check base.levels >= 1
    let res = runTeamLevels(fixture.root)
    check res.status == wsDone
    check res.visited == 100
    # The 100 directories without an ignore file add no level. The ten with
    # one add fewer than ten, as a level no task leads to any longer is
    # reused for the next.
    check res.levels > base.levels
    check res.levels < base.levels + 10

const
  treeNames = [
    "a", "b", "foo", "bar", "gen", "logs", "sub", "deep", "x.txt", "y.log", "z.txt",
    "a.txt", "keep.bak", ".hidden",
  ]
  treePatterns = [
    "a", "b", "foo", "bar", "gen", "*.txt", "*.log", "a*", "?o", "[ab]", "[ab].txt",
    "gen/", "/a", "/foo", "sub/a", "**/bar", "logs/**", "a/**/b.txt", "!a", "!*.txt",
    "!foo", "!gen/", "a/*", "**/gen", "!.hidden",
  ]

proc randomTree(rng: var Rand, fixture: Fixture) =
  var dirs = @[""]
  for _ in 0 ..< rng.rand(8 .. 20):
    let parent = dirs[rng.rand(dirs.high)]
    let name = treeNames[rng.rand(treeNames.high)]
    let path =
      if parent.len == 0:
        name
      else:
        parent & "/" & name
    if fileExists(fixture.path(path)) or dirExists(fixture.path(path)):
      continue
    let isDir = path.count('/') < 3 and rng.rand(2) == 0
    if isDir:
      discard fixture.dir(path)
      dirs.add path
    else:
      discard fixture.file(path)
  for dir in dirs:
    for source in [".gitignore", ".ignore", ".rgignore"]:
      if rng.rand(3) == 0:
        continue
      var content: string
      for _ in 0 ..< rng.rand(1 .. 4):
        content.add treePatterns[rng.rand(treePatterns.high)]
        content.add '\n'
      let path =
        if dir.len == 0:
          source
        else:
          dir & "/" & source
      discard fixture.file(path, content)

suite "walk batch":
  test "the batch visitor sees the files of the walk in order":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("a.txt")
    discard fixture.file("b/one.txt")
    discard fixture.file("b/two.txt")
    discard fixture.file("c.txt")
    discard fixture.file("d/e/deep.txt")

    for sorted in [false, true]:
      var opts = defaultWalkOptions()
      opts.sorted = sorted
      let outcome = runBatchedWalk(isolated, fixture.root, opts)
      check outcome.status == wsDone
      check outcome.stray == 0
      check outcome.batched == outcome.visited

  test "a cut from a batch ends a walk before the rest of a directory is visited":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 100:
      discard fixture.file("d/f" & $i & ".txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    # A cut from the first batch leaves the rest of the directory unvisited.
    for sorted in [false, true]:
      var walkOpts = opts
      walkOpts.sorted = sorted
      let outcome = runCutBatchedWalk(fixture.root, walkOpts)
      check outcome.status == wsCut
      check outcome.batches == 1
      check outcome.seen < 100

  test "a cut from the last partial batch ends a single-threaded walk":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 5:
      discard fixture.file("d/f" & $i & ".txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    # Fewer files than one batch, so the cut happens when the directory's
    # last partial batch is flushed.
    for sorted in [false, true]:
      var walkOpts = opts
      walkOpts.sorted = sorted
      let outcome = runCutBatchedWalk(fixture.root, walkOpts)
      check outcome.status == wsCut
      check outcome.batches == 1
      check outcome.seen == 5

  test "a team hands the files of one directory over in one batch":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("top.txt")
    for i in 0 ..< 3:
      discard fixture.file("d/f" & $i & ".txt")
    discard fixture.file("e/only.txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let outcome = runTeamBatchedWalk(fixture.root, opts)
    check outcome.status == wsDone
    check outcome.visited == 0
    check outcome.batches.len == 3
    # The root's files come with an empty `relDir`, as in a lone walk.
    check outcome.batches.anyIt(it.relDir == "" and it.paths == @["top.txt"])
    for batch in outcome.batches:
      check batch.paths.len > 0
      for path in batch.paths:
        check batchDir(path) == batch.relDir

    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let expected = runWalk(isolated, fixture.root, opts).paths
    var batched: seq[string]
    for batch in outcome.batches:
      batched.add batch.paths
      var wanted: seq[string]
      for path in expected:
        if batchDir(path) == batch.relDir:
          wanted.add path
      var at = 0
      for path in batch.paths:
        while at < wanted.len and wanted[at] != path:
          inc at
        check at < wanted.len
        inc at
    var got = batched
    var want = expected
    got.sort()
    want.sort()
    check got == want

  test "a team hands over the root's files with an empty relDir past one batch":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # More files than a job lists before offering them, so the root's files
    # are offered as the job reads the root, not only as it ends.
    for i in 0 ..< 40:
      discard fixture.file("f" & $i & ".txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let outcome = runTeamBatchedWalk(fixture.root, opts, nilVisit = true)
    check outcome.status == wsDone
    var all: seq[string]
    for batch in outcome.batches:
      check batch.paths.len in 1 .. 16
      check batch.relDir == ""
      all.add batch.paths
    all.sort()
    var want: seq[string]
    for i in 0 ..< 40:
      want.add "f" & $i & ".txt"
    want.sort()
    check all == want

  test "a team stops when its batch visitor returns false":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("a.txt")
    discard fixture.file("b/one.txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let outcome = runTeamBatchedWalk(fixture.root, opts, cut = true)
    check outcome.status == wsCut
    check outcome.calls == 1
    check outcome.visited == 0

  test "a team without queued files needs only a batch visitor":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("top.txt")
    for i in 0 ..< 20:
      discard fixture.file("d/f" & $i & ".txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let outcome =
      runTeamBatchedWalk(fixture.root, opts, queueFiles = false, nilVisit = true)
    check outcome.status == wsDone
    var all: seq[string]
    for batch in outcome.batches:
      check batch.paths.len in 1 .. 16
      for path in batch.paths:
        # The root's files come with an empty `relDir`, as in a lone walk.
        check batchDir(path) == batch.relDir
      all.add batch.paths
    all.sort()
    var want = @["top.txt"]
    for i in 0 ..< 20:
      want.add nativePath("d/f" & $i & ".txt")
    want.sort()
    check all == want

  test "files a full queue leaves to the job go to the batch visitor":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # One job reads the directory alone, so the queue fills and the job
    # visits the rest itself.
    let dir = fixture.dir("many")
    const count = 32 * 1024 + 100
    for i in 0 ..< count:
      writeFile(dir / ("f" & $i), "")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let outcome = runTeamBatchedWalk(fixture.root, opts, nilVisit = true)
    check outcome.status == wsDone
    var total = 0
    for batch in outcome.batches:
      check batch.paths.len in 1 .. 16
      check batch.relDir == "many"
      total += batch.paths.len
    check total == count

  test "a team splits a directory's files into bounded batches":
    let fixture = newFixture()
    defer:
      fixture.remove()
    for i in 0 ..< 40:
      discard fixture.file("a/f" & $i & ".txt")
    for i in 0 ..< 17:
      discard fixture.file("b/g" & $i & ".txt")
    discard fixture.file("top.txt")

    var opts = defaultWalkOptions()
    opts.ignoreFiles = {}

    let outcome = runTeamBatchedWalk(fixture.root, opts)
    check outcome.status == wsDone
    check outcome.visited == 0

    var all: seq[string]
    var perDir: seq[tuple[relDir: string, batches: int]]
    for batch in outcome.batches:
      check batch.paths.len in 1 .. 16
      for path in batch.paths:
        check batchDir(path) == batch.relDir
      all.add batch.paths
      var known = false
      for item in perDir.mitems:
        if item.relDir == batch.relDir:
          inc item.batches
          known = true
      if not known:
        perDir.add (batch.relDir, 1)

    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let expected = runWalk(isolated, fixture.root, opts).paths
    var got = all
    var want = expected
    got.sort()
    want.sort()
    check got == want
    check perDir.len == 3
    for item in perDir:
      case item.relDir
      of "a":
        check item.batches == 3 # 40 files, at most 16 in a batch
      of "b":
        check item.batches == 2 # 17 files
      of "":
        check item.batches == 1 # the file at the root
      else:
        check false

suite "walk against rg":
  test "named ignore files agree with rg on one job and on a team":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let first = isolated.root / "first-ignore"
    let second = isolated.root / "second-ignore"
    writeFile(first, "*.log\nbuild/\n/top.txt\n")
    writeFile(second, "!keep.log\n")
    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "b.txt\n")
    for path in [
      "top.txt", "a.txt", "b.txt", "a.log", "keep.log", "sub/top.txt", "sub/c.log",
      "build/x.txt", "nested/d.log",
    ]:
      discard fixture.file(path)
    discard fixture.gitDir("nested/.git")

    var opts = defaultWalkOptions()
    opts.ignoreFilePaths = @[first, second]
    let wanted = ["a.txt", "keep.log", nativePath("sub/top.txt")]
    # A team reads the process's global git ignore file; leave it out.
    var teamOpts = opts
    teamOpts.ignoreFiles.excl isGitGlobal
    var team = runTeamWalk(fixture.root, teamOpts).paths
    team.sort()
    checkPaths(team, wanted)
    opts.sorted = true
    checkPaths(runWalk(isolated, fixture.root, opts).paths, wanted)
    if hasRg():
      checkAgainstRg(isolated, fixture.root, opts)
      opts.sorted = false
      checkAgainstRg(isolated, fixture.root, opts)
      opts.ignoreFiles = {}
      checkAgainstRg(isolated, fixture.root, opts)

  test "random trees agree with rg":
    if not hasRg():
      skip()
    else:
      var rng = initRand(0x5A1B)
      for caseIndex in 0 ..< 15:
        let fixture = newFixture()
        let isolated = newIsolatedEnv()
        try:
          discard fixture.gitDir(".git")
          randomTree(rng, fixture)
          var opts = defaultWalkOptions()
          opts.sorted = true
          checkpoint "case " & $caseIndex
          checkAgainstRg(isolated, fixture.root, opts)
          opts.hidden = true
          checkAgainstRg(isolated, fixture.root, opts)
          opts.hidden = false
          opts.ignoreFiles = {}
          checkAgainstRg(isolated, fixture.root, opts)
        finally:
          fixture.remove()
          isolated.remove()
