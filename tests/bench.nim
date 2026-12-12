## Measures the search and the file listing against rg on a real tree.
##
## The bench is not part of the ordinary suite: it needs a tree and rg, and
## a release build for numbers worth reading.
##   SHIRABE_CORPUS=$HOME/git nimble bench
## SHIRABE_THREADS sets the parallel size (default 12, at most
## maxPoolThreads), SHIRABE_BENCH_REPS the timed runs per measurement
## (default 3, the median is reported) and SHIRABE_BENCH_FILTER keeps the
## patterns that contain the text.
##
## rg runs `-c --no-filename` for searches, so neither side formats matches,
## and `--files --null` for listings, which must produce the paths a caller
## reads. Unreadable paths are tolerated, as in `tcorpus`: rg exits 2 for
## them and still reports the rest. A count that differs from rg's is
## reported, while `tcorpus` decides what is a real difference.

import std/[algorithm, cpuinfo, monotimes, os, strutils, times]
import shirabe/[pool, walk]
import support/[corpuspatterns, fixture, oracle, processenv, rgsearch]

const benchTimeoutMs = 600_000

type Measure = object
  samples: seq[int64] ## Microseconds of the timed runs
  count: int ## Paths, or matching lines, of the last run
  state: string ## Terminal state, or why the last run did not end
  diagnostics: seq[Diagnostic]

proc envInt(name: string, fallback: int): int =
  let text = getEnv(name)
  if text.len == 0:
    fallback
  else:
    parseInt(text)

proc benchThreads(): int =
  result = envInt("SHIRABE_THREADS", min(12, countProcessors()))
  doAssert result in 1 .. maxPoolThreads,
    "SHIRABE_THREADS must be in 1 .. " & $maxPoolThreads

proc benchReps(): int =
  result = envInt("SHIRABE_BENCH_REPS", 3)
  doAssert result in 1 .. 100, "SHIRABE_BENCH_REPS must be in 1 .. 100"

proc medianUs(samples: seq[int64]): int64 =
  var sorted = samples
  sorted.sort()
  if sorted.len mod 2 == 1:
    sorted[sorted.len div 2]
  else:
    (sorted[sorted.len div 2 - 1] + sorted[sorted.len div 2]) div 2

proc millis(us: int64): string =
  formatFloat(us.float / 1000, ffDecimal, 1)

proc ratio(ours, theirs: int64): string =
  if theirs <= 0:
    return "-"
  formatFloat(ours.float / theirs.float, ffDecimal, 2)

proc countNulItems(output: string): int =
  for item in output.split('\0'):
    if item.len > 0:
      inc result

proc countLines(output: string): int =
  for token in output.splitWhitespace:
    inc result, parseInt(token)

proc drainListing(run: var FilesRun): Measure =
  ## Drains a listing without storing the paths. A poll that finds nothing
  ## yields instead of sleeping a millisecond: the pause would show up in a
  ## short run as a whole millisecond or more, and on Windows much more.
  let deadline = getMonoTime() + initDuration(milliseconds = benchTimeoutMs)
  while true:
    let batch = run.take(4096)
    result.count += batch.len
    if batch.len > 0:
      continue
    let current = run.state()
    if current != rsRunning:
      result.state = $current
      result.diagnostics = run.diagnostics()
      return
    if getMonoTime() >= deadline:
      run.stop()
      result.state = "timed out"
      result.diagnostics = run.diagnostics()
      return
    sleep(0)

proc drainSearch(run: var SearchRun): Measure =
  ## Counts the matching lines as rg `-c` does, which counts none for a file
  ## it stopped searching at a NUL after its hits. A file's groups come in a
  ## row, over one take or more, and only its last group tells whether it
  ## stopped there.
  let deadline = getMonoTime() + initDuration(milliseconds = benchTimeoutMs)
  var path = ""
  var pending = 0 ## Lines of the current file's groups so far
  while true:
    let batch = run.take(4096)
    for group in batch:
      if group.path != path:
        result.count += pending
        path = group.path
        pending = 0
      if group.binaryStop:
        pending = 0
      else:
        pending += group.count
    if batch.len > 0:
      continue
    let current = run.state()
    if current != rsRunning:
      result.count += pending
      result.state = $current
      result.diagnostics = run.diagnostics()
      return
    if getMonoTime() >= deadline:
      run.stop()
      result.count += pending
      result.state = "timed out"
      result.diagnostics = run.diagnostics()
      return
    sleep(0)

proc measureWalk(root: string, reps: int): Measure =
  ## The single-threaded walk, as `tcorpus` times it.
  for rep in 0 ..< reps:
    var count = 0
    var diagnostics: seq[Diagnostic]
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      inc count
      true
    let start = getMonoTime()
    let status = walkFiles(root, defaultWalkOptions(), visit, diagnostics)
    result.samples.add (getMonoTime() - start).inMicroseconds
    result.count = count
    result.state = $status
    result.diagnostics = diagnostics

proc measureFilesRun(workers: Pool, root: string, reps: int): Measure =
  for rep in 0 ..< reps:
    let start = getMonoTime()
    var run = startFiles(workers, root, defaultWalkOptions(), -1)
    let outcome = drainListing(run)
    result.samples.add (getMonoTime() - start).inMicroseconds
    result.count = outcome.count
    result.state = outcome.state
    result.diagnostics = outcome.diagnostics

proc measureSearch(workers: Pool, root: string, c: RgCase, reps: int): Measure =
  let opts = searchOptions(c)
  for rep in 0 ..< reps:
    let start = getMonoTime()
    var run = startSearch(workers, root, defaultWalkOptions(), opts)
    let outcome = drainSearch(run)
    result.samples.add (getMonoTime() - start).inMicroseconds
    result.count = outcome.count
    result.state = outcome.state
    result.diagnostics = outcome.diagnostics

proc rgSearchArgs(c: RgCase, threads: int): seq[string] =
  result = @["--no-config", "--no-messages", "-c", "--no-filename", "-j" & $threads]
  result.add rgArgs(c)
  result.add ["-e", c.pattern, "."]

proc measureRgSearch(
    isolated: IsolatedEnv, root: string, c: RgCase, threads, reps: int
): Measure =
  let args = rgSearchArgs(c, threads)
  for rep in 0 ..< reps:
    let start = getMonoTime()
    let res = isolated.run(rgPath(), args, root)
    result.samples.add (getMonoTime() - start).inMicroseconds
    if res.exitCode > 2:
      raise newException(
        OSError,
        "rg failed with exit code " & $res.exitCode & " for '" & c.pattern & "': " &
          res.errorOutput,
      )
    result.count = countLines(res.output)
  result.state = $rsDone

proc measureRgFiles(isolated: IsolatedEnv, root: string, threads, reps: int): Measure =
  let args = @["--no-config", "--no-messages", "--files", "--null", "-j" & $threads]
  for rep in 0 ..< reps:
    let start = getMonoTime()
    let res = isolated.run(rgPath(), args, root)
    result.samples.add (getMonoTime() - start).inMicroseconds
    if res.exitCode > 2:
      raise newException(
        OSError,
        "rg --files failed with exit code " & $res.exitCode & ": " & res.errorOutput,
      )
    result.count = countNulItems(res.output)
  result.state = $rsDone

proc addNote(notes: var seq[string], note: string) =
  ## The same unreadable path shows up in every row; report it once.
  if note notin notes:
    notes.add note

proc noteProblems(
    label: string, ours: Measure, theirs: int, expected: string, notes: var seq[string]
) =
  if ours.state != expected:
    notes.addNote label & ": " & ours.state
  if ours.count != theirs:
    notes.addNote label & ": shirabe " & $ours.count & ", rg " & $theirs
  for message in ours.diagnostics:
    notes.addNote "diagnostic: " & $message

proc main() =
  let root = getEnv("SHIRABE_CORPUS")
  if root.len == 0 or not dirExists(root):
    echo "bench: skipped; set SHIRABE_CORPUS to a tree to measure"
    return
  if not hasRg():
    echo "bench: skipped; rg was not found in PATH"
    return
  when not defined(release):
    echo "bench: this is not a -d:release build; don't record these numbers"

  let threads = benchThreads()
  let reps = benchReps()
  let filter = getEnv("SHIRABE_BENCH_FILTER")
  var cases: seq[RgCase]
  for c in corpusCases:
    if filter.len == 0 or filter in c.pattern:
      cases.add c
  if cases.len == 0:
    echo "bench: no pattern contains '", filter, "'"
    return

  let isolated = newIsolatedEnv()
  defer:
    isolated.remove()
  let snapshot = saveProcessEnv()
  let scratch = newFixture("shirabe-bench-env-")
  defer:
    restoreProcessEnv(snapshot)
    scratch.remove()
  isolateProcessEnv(scratch)

  let single = newPool(1)
  let parallel =
    if threads > 1:
      newPool(threads)
    else:
      single

  echo "bench: ", root, ", ", threads, " threads, ", reps, " timed runs (median)"
  echo "rg is timed with -c --no-filename for searches and --files --null ",
    "for listings"
  echo ""
  var notes: seq[string]

  echo "| listing | shirabe ms | rg ms | ratio | paths |"
  echo "| ---: | ---: | ---: | ---: | ---: |"
  block:
    let ours = measureWalk(root, reps)
    let theirs = measureRgFiles(isolated, root, 1, reps)
    echo "| 1 thread | ",
      millis(medianUs(ours.samples)),
      " | ",
      millis(medianUs(theirs.samples)),
      " | ",
      ratio(medianUs(ours.samples), medianUs(theirs.samples)),
      " | ",
      ours.count,
      " |"
    noteProblems("listing, 1 thread", ours, theirs.count, $wsDone, notes)
    if threads > 1:
      let many = measureFilesRun(parallel, root, reps)
      let rgMany = measureRgFiles(isolated, root, threads, reps)
      echo "| ",
        threads,
        " threads | ",
        millis(medianUs(many.samples)),
        " | ",
        millis(medianUs(rgMany.samples)),
        " | ",
        ratio(medianUs(many.samples), medianUs(rgMany.samples)),
        " | ",
        many.count,
        " |"
      noteProblems(
        "listing, " & $threads & " threads", many, rgMany.count, $rsDone, notes
      )
  echo ""

  # Warm the page cache and the workers; every pattern reads the text of the
  # tree, so one pass is enough for the timed rows.
  discard measureSearch(single, root, cases[0], 1)
  discard measureRgSearch(isolated, root, cases[0], 1, 1)
  if threads > 1:
    discard measureSearch(parallel, root, cases[0], 1)
    discard measureRgSearch(isolated, root, cases[0], threads, 1)

  if threads == 1:
    echo "| pattern | lines | shirabe ms | rg -j1 -c ms | ratio |"
    echo "| --- | ---: | ---: | ---: | ---: |"
  else:
    echo "| pattern | lines | shirabe 1t ms | rg -j1 -c ms | ratio | ",
      "shirabe ", threads, "t ms | rg -j", threads, " -c ms | ratio |"
    echo "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |"

  for c in cases:
    let one = measureSearch(single, root, c, reps)
    let rgOne = measureRgSearch(isolated, root, c, 1, reps)
    let oneUs = medianUs(one.samples)
    let rgOneUs = medianUs(rgOne.samples)
    var row =
      "| `" & c.pattern & "` | " & $one.count & " | " & millis(oneUs) & " | " &
      millis(rgOneUs) & " | " & ratio(oneUs, rgOneUs) & " |"
    noteProblems("`" & c.pattern & "`, 1 thread", one, rgOne.count, $rsDone, notes)
    if threads > 1:
      let many = measureSearch(parallel, root, c, reps)
      let rgMany = measureRgSearch(isolated, root, c, threads, reps)
      let manyUs = medianUs(many.samples)
      let rgManyUs = medianUs(rgMany.samples)
      row.add " " & millis(manyUs) & " | " & millis(rgManyUs) & " | " &
        ratio(manyUs, rgManyUs) & " |"
      noteProblems(
        "`" & c.pattern & "`, " & $threads & " threads",
        many,
        rgMany.count,
        $rsDone,
        notes,
      )
    echo row

  echo ""
  if notes.len == 0:
    echo "counts match, no diagnostics"
  else:
    echo "notes (tcorpus decides what is a real difference):"
    for note in notes:
      echo "- ", note

when isMainModule:
  main()
