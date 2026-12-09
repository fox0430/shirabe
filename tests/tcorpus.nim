## Compares a large real tree with rg: the file listing, then searches.
##
## The suite skips unless SHIRABE_CORPUS names the tree, so ordinary test
## runs and CI stay fast:
##   SHIRABE_CORPUS=$HOME/git ./tests/tcorpus
## SHIRABE_THREADS sets the pool size, at least 1. The searches default to 1,
## to compare with rg -j1, and rg runs with the same number of threads. The
## parallel listing defaults to 4 and skips when the variable is 1, which
## would compare the single-threaded walk with itself.

import std/[algorithm, monotimes, options, os, sets, strtabs, strutils, times, unittest]
import shirabe/[pool, walk]
import support/[corpuspatterns, fixture, oracle, processenv, rgsearch, diagtext]

const corpusTimeoutMs = 600_000

proc tableLookup(env: StringTableRef): EnvLookup =
  result = proc(key: string): Option[string] {.closure, gcsafe.} =
    if env.hasKey(key):
      some(env[key])
    else:
      none(string)

proc timedWalk(
    isolated: IsolatedEnv, root: string
): tuple[paths: seq[string], status: WalkStatus, ms: int64] =
  var opts = defaultWalkOptions()
  var diagnostics: seq[Diagnostic]
  var paths: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    paths.add path
    true
  let start = getMonoTime()
  result.status =
    walkFiles(root, opts, visit, diagnostics, env = tableLookup(isolated.env))
  result.ms = (getMonoTime() - start).inMilliseconds
  paths.sort()
  result.paths = paths

proc threadCount(default: int): int =
  ## The pool size SHIRABE_THREADS asks for, or `default`.
  let text = getEnv("SHIRABE_THREADS")
  result =
    if text.len > 0:
      parseInt(text)
    else:
      default
  # rg reads `-j0` as a count of its own choice, not as one thread.
  doAssert result in 1 .. maxPoolThreads,
    "SHIRABE_THREADS must be in 1 .. " & $maxPoolThreads

proc contains(root, rel: string): bool =
  result = fileExists(root / rel.replace('/', DirSep))

proc showDiffs(label: string, paths: seq[string]) =
  for i in 0 ..< min(paths.len, 10):
    checkpoint label & ": " & paths[i]

proc changedSince(root: string, started: Time): proc(path: string): bool =
  ## Files the live tree changed, or removed, after `started`. A few seconds
  ## before it count too: FAT stores times in 2-second steps and some network
  ## mounts round them, so a file changed just after `started` can carry a
  ## time just before it. Keeping out a file changed shortly before the run
  ## costs nothing, since only files whose hits differ are asked about.
  let since = started - initDuration(seconds = 3)
  result = proc(path: string): bool =
    try:
      getLastModificationTime(root / path) >= since
    except OSError:
      true

proc drainListing(
    run: var FilesRun, timeoutMs = corpusTimeoutMs
): tuple[paths: seq[string], state: RunState, diagnostics: seq[Diagnostic]] =
  ## Drains a file listing, failing the wait instead of hanging the suite.
  let timeout = initDuration(milliseconds = timeoutMs)
  var deadline = getMonoTime() + timeout
  while true:
    let batch = run.take(4096)
    result.paths.add batch
    if batch.len > 0:
      deadline = getMonoTime() + timeout
      continue
    let current = run.state()
    if current != rsRunning:
      result.state = current
      result.diagnostics = run.diagnostics()
      return
    if getMonoTime() >= deadline:
      result.state = rsRunning
      result.diagnostics = run.diagnostics()
      return
    run.wait()

suite "real corpus":
  test "the single-threaded listing agrees with rg":
    let root = getEnv("SHIRABE_CORPUS")
    if root.len == 0 or not dirExists(root):
      skip()
    elif not hasRg():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      let first = timedWalk(isolated, root)
      check first.status == wsDone
      check first.paths.len > 0

      let start = getMonoTime()
      # The corpus may hold directories the user cannot read; rg exits 2
      # for them while still listing everything else.
      let expected =
        rgFiles(isolated, root, ["-j1"], checkAncestors = false, allowErrors = true)
      let rgMs = (getMonoTime() - start).inMilliseconds

      # A live tree can gain and lose files while the two tools run. A
      # second walk tells which paths existed for the whole comparison.
      let second = timedWalk(isolated, root)

      var firstSet = initHashSet[string]()
      for path in first.paths:
        firstSet.incl path
      var secondSet = initHashSet[string]()
      for path in second.paths:
        secondSet.incl path
      var rgSet = initHashSet[string]()
      for path in expected:
        rgSet.incl path

      var missing, unexpected: seq[string]
      for path in firstSet:
        if path in secondSet and path notin rgSet:
          missing.add path
      for path in rgSet:
        # A path rg saw but the first walk did not was created while the
        # tools ran. One that survives the second walk as well, yet is
        # still absent from it, is a real difference.
        if path notin firstSet and path notin secondSet and contains(root, path):
          unexpected.add path

      showDiffs("walk has, rg misses", missing)
      showDiffs("rg has, walk misses", unexpected)
      check missing.len == 0
      check unexpected.len == 0

      echo "corpus: " & $first.paths.len & " files, walk " & $first.ms & " ms, rg -j1 " &
        $rgMs & " ms"

  test "searches agree with rg":
    let root = getEnv("SHIRABE_CORPUS")
    if root.len == 0 or not dirExists(root):
      skip()
    elif not hasRg():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The run handle reads the process environment; rg gets the isolated
      # one. Both see an empty HOME, so no global ignore file applies.
      let snapshot = saveProcessEnv()
      let scratch = newFixture("shirabe-corpus-env-")
      isolateProcessEnv(scratch)
      defer:
        restoreProcessEnv(snapshot)
        scratch.remove()
      let threads = threadCount(1)
      let workers = newPool(threads)
      let started = getTime()
      let changed = changedSince(root, started)

      for c in corpusCases:
        check uncomparable(c).len == 0
        let start = getMonoTime()
        let ours = shirabeHits(workers, root, c, timeoutMs = corpusTimeoutMs)
        let ourMs = (getMonoTime() - start).inMilliseconds
        let rgStart = getMonoTime()
        let theirs = isolated.rgSearch(
          root,
          c.pattern,
          rgArgs(c) & @["-j" & $threads],
          checkAncestors = false,
          allowErrors = true,
        )
        let rgMs = (getMonoTime() - rgStart).inMilliseconds
        let diff = compareHits(
          root, c, triples(ours.hits), theirs, changed, carriedBuffers = true
        )

        var kept = 0
        for item in diff.excluded:
          if item.reason == "skipped":
            continue
          inc kept
        echo "corpus: ",
          $c,
          ": ",
          theirs.len,
          " lines, ",
          kept,
          " kept out, shirabe ",
          ourMs,
          " ms, rg -j",
          threads,
          " ",
          rgMs,
          " ms"
        if diff.missing.len > 0 or diff.unexpected.len > 0 or ours.state != rsDone:
          checkpoint "case: " & $c
          for i in 0 ..< min(diff.missing.len, 10):
            checkpoint "rg has, shirabe misses: " & $diff.missing[i]
          for i in 0 ..< min(diff.unexpected.len, 10):
            checkpoint "shirabe has, rg misses: " & $diff.unexpected[i]
          for i in 0 ..< min(ours.diagnostics.len, 10):
            checkpoint "diagnostic: " & $ours.diagnostics[i]
        for item in diff.excluded:
          echo "  kept out: ", item.path, " (", item.reason, ")"
        check ours.state == rsDone
        check diff.missing.len == 0
        check diff.unexpected.len == 0

  test "the parallel listing agrees with the single-threaded walk":
    let root = getEnv("SHIRABE_CORPUS")
    if root.len == 0 or not dirExists(root):
      skip()
    elif threadCount(4) < 2:
      skip()
    else:
      let threads = threadCount(4)
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The run handle reads the process environment; isolate it as the
      # single-threaded walk does, so both see an empty HOME.
      let snapshot = saveProcessEnv()
      let scratch = newFixture("shirabe-corpus-env-")
      isolateProcessEnv(scratch)
      defer:
        restoreProcessEnv(snapshot)
        scratch.remove()

      let before = timedWalk(isolated, root)
      check before.status == wsDone
      check before.paths.len > 0

      let workers = newPool(threads)
      let start = getMonoTime()
      var run = startFiles(workers, root, defaultWalkOptions(), -1)
      let outcome = drainListing(run)
      let ms = (getMonoTime() - start).inMilliseconds
      check outcome.state == rsDone
      # Unreadable directories are reported as well; only a failed job counts.
      var internal: seq[string]
      for message in outcome.diagnostics:
        if "internal error" in message:
          internal.add $message
      showDiffs("diagnostic", internal)
      check internal.len == 0

      # A live tree gains and loses files while the walks run. The paths
      # both single-threaded walks saw are the stable ones.
      let after = timedWalk(isolated, root)
      var beforeSet = initHashSet[string]()
      for path in before.paths:
        beforeSet.incl path
      var afterSet = initHashSet[string]()
      for path in after.paths:
        afterSet.incl path
      var ours = initHashSet[string]()
      var duplicates: seq[string]
      for path in outcome.paths:
        if ours.containsOrIncl(path):
          duplicates.add path

      var missing, unexpected: seq[string]
      for path in beforeSet:
        if path in afterSet and path notin ours:
          missing.add path
      for path in ours:
        # A path created and deleted while the walks ran is in neither. One
        # that still exists is a real difference.
        if path notin beforeSet and path notin afterSet and contains(root, path):
          unexpected.add path
      showDiffs("parallel walk misses", missing)
      showDiffs("parallel walk adds", unexpected)
      showDiffs("parallel walk repeats", duplicates)
      check duplicates.len == 0
      check missing.len == 0
      check unexpected.len == 0
      echo "corpus: parallel listing ",
        outcome.paths.len, " files with ", threads, " threads, ", ms,
        " ms (one thread ", before.ms, " ms)"
