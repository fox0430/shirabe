## Drains a search run handle for tests.

import std/[monotimes, times]
import shirabe/[pool, searcher]

type SearchOutcome* = object
  hits*: seq[Hit]
  state*: RunState
  diagnostics*: seq[string]
  warnings*: seq[string]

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
    result.hits.add batch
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
