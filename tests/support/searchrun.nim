## Drains a search run handle for tests.

import std/[monotimes, times]
import shirabe/[pool, searcher]
import ./diagtext

type
  PathHit* = object
    ## A matching line with the path of its group, so tests compare lines
    ## across files without walking the groups.
    path*: string
    line*: int
    column*: int
    text*: string
    textStart*: int
    truncated*: bool
    ending*: LineEnd

  SearchOutcome* = object
    groups*: seq[FileHits] ## As `take` handed them out
    hits*: seq[PathHit] ## The lines of `groups`, in order
    state*: RunState
    diagnostics*: seq[Diagnostic]
    warnings*: seq[string]

proc pathHits*(groups: openArray[FileHits]): seq[PathHit] =
  ## The lines of `groups`, each with its group's path.
  for group in groups:
    for hit in group.lines:
      result.add PathHit(
        path: group.path,
        line: hit.line,
        column: hit.column,
        text: hit.text,
        textStart: hit.textStart,
        truncated: hit.truncated,
        ending: hit.ending,
      )

const drainTimeoutMs* = 30_000
  ## A run that goes this long without a hit or an end is a hang, not a slow
  ## machine.

proc drain*(
    run: var SearchRun, maxPerTake = 1000, timeoutMs = drainTimeoutMs
): SearchOutcome =
  ## Drains until the run reports a terminal state, failing the wait instead
  ## of hanging the suite: a run still going `timeoutMs` after its start or
  ## its last hit comes back as `rsRunning`. The wait is read off the clock,
  ## since `wait` gives up after about 1 ms, which may be much longer (about
  ## 15 ms on Windows).
  let timeout = initDuration(milliseconds = timeoutMs)
  var deadline = getMonoTime() + timeout
  while true:
    let batch = run.take(maxPerTake)
    result.hits.add pathHits(batch)
    result.groups.add batch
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
