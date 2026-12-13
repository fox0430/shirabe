## Persistent worker pool and the handles of a running file listing or
## search.
##
## A pool lives as long as the process and is never joined: a worker that
## blocks in an unresponsive file system cannot be reclaimed, so starting a
## run adds a replacement instead. The shared parts of a run (its result
## queue, its stop flag, the walk team and the ignore nodes the walk
## allocated) are reference counted so a worker that never returns keeps the
## memory it still touches alive.
##
## A run is a walking job and helper jobs that walk the same tree. The jobs
## share work-stealing queues of directories, and a search also a queue of
## the files found, so every job both reads directories and lists or searches
## files; helpers only add speed, and a run makes progress on one thread. A
## job counts in its run only when it starts, so the run's end never waits for
## a helper that got no worker.

# Every run goes on the pool's worker threads, and a job that finds the
# result queue full waits there for the caller to drain it, so the pool has
# no form without threads. Refused here, before std/typedthreads fails on its
# own with an error that does not say why.
when not compileOption("threads"):
  {.
    error:
      "the pool runs every listing and search on worker threads: build with " &
      "--threads:on (the default). Without threads, walkFiles in " &
      "shirabe/walk and Searcher.searchFile in shirabe/searcher still run " &
      "on the calling thread"
  .}

# Workers allocate the paths and hits they hand over and the caller frees
# them, and the ignore nodes move between threads. Only ORC and ARC (with
# atomicArc), the memory managers that define gcDestructors, are built and
# tested for that; every other one is refused.
when not defined(gcDestructors):
  {.
    error:
      "the parallel runs need the shared heap of ORC or ARC: a worker " &
      "allocates the results it hands over and the caller frees them. Build " &
      "with --mm:orc (the default) or --mm:arc"
  .}

import std/[atomics, locks, monotimes, options, os, times]
when defined(shirabeTestHooks):
  import std/strutils
import std/typedthreads
when defined(posix):
  import std/posix
import ./[diagnostic, hitprint, matcher, searcher, walk]
import ./ignore/stack
from ./ignore/override import Overrides, parseOverrides
from ./ignore/gitconfig import systemEnv

const
  maxPoolThreads* = 1024
    ## The largest size of a pool. Keeps the thread slots and the helper jobs
    ## of a run small whatever size the caller asks for.

  maxExtraThreads = 8
    ## Workers tolerated beyond the pool's size before new runs are refused,
    ## so that a mount that never answers cannot grow threads without bound.
    ## A missing idle worker may be stuck in the file system or only busy.

  batchSize = 512 ## Paths a worker collects before it takes the queue lock.

  hitBatchSize = 256
    ## Hits up to which pushes join the queue's last batch, and which an
    ## inline run collects from a file before handing them over. A batch is
    ## smaller than a path batch because a hit carries its line's text.

  streamHits = 2048
    ## Hits a job collects from one file before it hands a part of them over,
    ## when the run has other jobs. The job then owns the queue until it has
    ## read the file, and the other jobs wait, so files with fewer hits go
    ## over whole. One file cannot hold more than this many hits in memory.

  streamBytes = 1024 * 1024
    ## Text a job gathers from one file between looks at `heldTextBytes`.
    ## `streamHits` hits of the default length just reach it.

  heldTextBytes = 64 * 1024 * 1024
    ## Text the jobs of a run gather together before one that looks hands a
    ## part of its file over, so whole long lines (`maxLineBytes`) stay
    ## bounded too. Below it a file with few long lines goes over whole, and
    ## the other jobs do not wait. Each job may pass it by `streamBytes` and
    ## a line. A whole file just below it still goes into the queue in one
    ## push and stops counting here, so a run may hold about twice this.

  queueBatches = 32 ## Path batches kept in a run until the caller drains them.

  queueHits = 32 * hitBatchSize
    ## Hits kept in a run until the caller drains them; a group without lines
    ## counts as one. The push that reaches this many goes in whole, so the
    ## queue may hold `streamHits` more. Hits are counted, not batches, as a
    ## batch holds up to `streamHits` of them.

  queueTextBytes = queueHits * defaultMaxLineBytes
    ## Text of the hits kept in a run, for lines past the default length; a
    ## printed group counts its printed bytes, path and prefixes included.
    ## The push that reaches it goes in whole here too.

  takerWaitMs = 1
    ## Longest a caller waits in `wait` before it looks at the queue again.
    ## The jobs wake it early only when the queue is half full or the run
    ## ends, so a few results reach it within this time without a wake for
    ## each.

  helperQueueBatches = 2 * queueBatches
    ## Batches up to which a listing's helper goes on past a full queue, to
    ## end its directory and leave the run instead of holding its worker.

  maxRetainedMessages = 1000
    ## Most diagnostics of each kind, and separately most warnings, a run
    ## keeps. A tree can report one problem per directory or file, so the
    ## lists are cut here; the run and its result carry on. Each kind counts
    ## on its own, so followed links that loop or lead nowhere never push out
    ## a path that could not be read.

when defined(shirabeTestHooks):
  var searchFault*: Atomic[bool]
    ## Makes the search of every file named `fault.txt` raise, for tests.

  var partFault*: Atomic[bool]
    ## Makes the search of a file named `fault.txt` raise once a part of it
    ## was handed over, for tests.

  var partsStreamed*: Atomic[int]
    ## Parts of files handed over by runs with several jobs, for tests.

  var testHeldTextBytes*: Atomic[int]
    ## Test hook: the text limit in place of `heldTextBytes` when positive.

  var testMessageLimit*: Atomic[int]
    ## Test hook: the message limit in place of `maxRetainedMessages` when
    ## positive.

  var openHold*: Atomic[bool]
    ## Test hook: holds a job before it opens a file the walk listed, so a
    ## test can replace the file first.

  var openHeld*: Atomic[bool] ## Test hook: says that a job waits on `openHold`.

  proc holdBeforeOpen() {.gcsafe.} =
    ## Test hook: waits before a walk-listed entry is opened, so a test can
    ## replace it first.
    if openHold.load():
      openHeld.store(true)
      while openHold.load():
        sleep(1)
      openHeld.store(false)

  var liveSearchJobs*: Atomic[int]
    ## Test hook: search jobs whose state, the searcher among it, is not
    ## freed yet.

  type JobProbe = object
    ## Counts in `liveSearchJobs` while it lives. A search job keeps one
    ## where it keeps its searcher.
    counted: bool

  proc `=destroy`(probe: JobProbe) =
    if probe.counted:
      discard liveSearchJobs.fetchSub(1)

  proc `=copy`(dest: var JobProbe, source: JobProbe) {.error.}

  proc newJobProbe(): JobProbe =
    discard liveSearchJobs.fetchAdd(1)
    JobProbe(counted: true)

type
  RunState* = enum
    rsRunning
    rsDone
    rsCut ## Stopped at the caller's limit with more work left
    rsStopped ## `stop` was called; queued results are still handed out

  FileHits* = object
    ## Hits of one file that a search run hands over together. A file may
    ## come in several groups in a row: a job hands a long file over in
    ## parts, and `take` splits a group at its limit. A group whose `path`
    ## differs from the one before starts the next file.
    path*: string ## Relative to the search root, OS separators
    lines*: seq[LineHit] ## In line order; empty under `countLines`
    count*: int
      ## The matching lines the group stands for: `lines.len`, or under
      ## `countLines` the file's number of them
    binaryStop*: bool
      ## The file's next chunk held a NUL, so its search stopped there and
      ## kept the hits before it, as rg warns that it stopped searching a
      ## binary file after a match. Only a file's last group sets it, and
      ## that group may hold no lines.
    nulOffset*: int ## When `binaryStop` is set, the offset of the NUL in the read stream
    printed: string
      ## A run from `startPrintedSearch` puts the group's lines here as the
      ## CLI prints them, with the note on a binary stop, and leaves `lines`
      ## empty. See `printed`.

  JobKind = enum
    jkFiles ## A file listing; its run cannot progress without it
    jkFilesHelp ## Walks part of the same listing; the run can finish without it
    jkSearch ## A search; its run cannot progress without it
    jkSearchHelp ## Walks and searches part of the same run; optional

  Job = object
    next: ptr Job
    kind: JobKind
    run: pointer

  PoolShared = object
    lock: Lock
    cond: Cond
    capacity: int
    spawned: int ## Worker threads created so far
    idle: int ## Workers waiting for a job
    waiting: int ## Jobs a run needs, queued but not yet picked up
    helpersWaiting: int ## Helper jobs queued but not yet picked up
    helpersRunning: int
      ## Workers on a helper job, at most `capacity - 1`. Without the limit,
      ## a replacement that ends its job would pick up another run's helper
      ## and block in it, and helpers would use the replacements up.
    head, tail: ptr Job
      ## Jobs a run needs. Workers take them before any helper job, so a
      ## stopped run's helpers never stand between a new run and a worker.
    helperHead, helperTail: ptr Job
    threads: ptr UncheckedArray[Thread[ptr PoolShared]]

  Pool* = object
    shared: ptr PoolShared

  WorkerOutcome = enum
    woReady
    woAtLimit ## No idle worker and the extra-worker limit was reached
    woNoThread ## `createThread` failed

  RunCore[T] = object
    ## The part of a run the handle and its workers share: the result queue,
    ## the end markers and the messages. `stop` and `state` only look here.
    lock: Lock
    cond: Cond
    ready: Cond ## Wakes a caller that waits for results or for the end
    takerWaits: int ## Callers waiting on `ready`
    readyMonotonic: bool ## Whether `ready` times its waits on CLOCK_MONOTONIC
    refs: Atomic[int]
    stopFlag: Atomic[bool]
      ## Read between directories and chunks without the lock, as the walker
      ## and the searcher do.
    stopped: bool
    cut: bool
    finished: bool
    refused: bool ## Never started; set before the handle is handed out
    pendingJobs: int
    queue: seq[seq[T]]
    queueHead: int
      ## First result in `queue[0]` not handed out yet. Taking a part of a
      ## large batch advances it instead of copying the rest.
    lineHead: int
      ## Lines handed out already of a search's group at `queueHead`: `take`
      ## splits a group at its limit and leaves the rest in place.
    lastWeight: int ## What `queue[^1]` of a search counts for, for `appendGroup`
    queued: int
      ## What the results in the queue that are not handed out yet count
      ## for: one for each path, and for each line of a search's group, or
      ## one for a group without lines
    queuedBytes: int
      ## Text of the hits among them, or the printed bytes of a printed group
    diagnostics: seq[Diagnostic]
    keptDiagnostics: array[DiagnosticKind, int] ## Of each kind in `diagnostics`
    warnings: seq[string]

  FilesRunShared = object
    core: RunCore[string]
    maxFiles: int
    accepted: Atomic[int]
      ## Paths put in the queue so far, handed out ones included. Written
      ## under the core lock and read without it to size a job's batch.
    inline: bool
      ## One job walks on its own, in walk order: a sorted run or a pool of
      ## one thread
    full: Atomic[bool]
      ## The queue filled up, and helpers leave until the caller drains it.
      ## Read without a lock; written under the core lock.
    walkEnded: bool
      ## A job saw the walk end. Under the core lock. A job that left cannot
      ## end the run before that.
    pool: ptr PoolShared
    team: WalkTeam
    root: string
    opts: WalkOptions
    overrides: Overrides ## `opts.globs`, parsed once when the run starts

  FilesRun* = object
    shared: ptr FilesRunShared

  SearchRunShared = object
    core: RunCore[FileHits]
    maxHits: int
    kept: Atomic[int]
      ## Matching lines put in the queue so far, handed out ones included.
      ## Written under the core lock and read without it to size a file's
      ## search.
    owner: int
      ## The job that handed over a part of a file and owes the rest, or
      ## zero. Under the core lock. Until it hands the rest over, no other
      ## hits enter the queue, so the hits of a file stay together.
    heldBytes: Atomic[int] ## Text of hits the jobs told of and have not handed over.
    nextId: Atomic[int]
    inline: bool
      ## One job searches every file in walk order: a sorted run, or a pool
      ## of one thread.
    team: WalkTeam
    root: string
    walkOpts: WalkOptions
    overrides: Overrides ## `walkOpts.globs`, parsed once when the run starts
    searchOpts: SearchOptions
    printing: bool ## Jobs print the lines of each group in `format`
    format: HitFormat

  SearchRun* = object
    shared: ptr SearchRunShared

proc addRef[T](core: ptr RunCore[T]) =
  discard fetchAdd(core.refs, 1)

proc dropRef[T](core: ptr RunCore[T]): bool =
  ## Tells whether the caller held the last reference, so the containing
  ## run can be freed.
  fetchSub(core.refs, 1) == 1

proc destroyCore[T](core: ptr RunCore[T]) =
  deinitLock(core.lock)
  deinitCond(core.cond)
  deinitCond(core.ready)
  # Empty the seqs instead of only shortening them: `setLen` keeps the
  # payload, which `deallocShared` does not free.
  core.queue = @[]
  core.queueHead = 0
  core.lineHead = 0
  core.lastWeight = 0
  core.queued = 0
  core.queuedBytes = 0
  core.diagnostics = @[]
  core.keptDiagnostics = default(array[DiagnosticKind, int])
  core.warnings = @[]

when defined(posix) and not defined(macosx) and not defined(ios):
  proc pthreadCondInit(
    cond: var Cond, attr: ptr Pthread_condattr
  ): cint {.importc: "pthread_cond_init", header: "<pthread.h>".}

proc initWaitCond(cond: var Cond): bool =
  ## Makes a condition variable for `waitFor` and tells whether it times a
  ## wait on CLOCK_MONOTONIC, for `waitFor` to take its deadline from. Where
  ## pthreads can do so it does, so setting the wall clock back does not
  ## stretch a wait. Where they refuse, it falls back to the wall clock.
  when defined(posix) and not defined(macosx) and not defined(ios):
    var attr: Pthread_condattr
    if pthread_condattr_init(addr attr) == 0:
      result =
        pthread_condattr_setclock(addr attr, CLOCK_MONOTONIC) == 0 and
        pthreadCondInit(cond, addr attr) == 0
      discard pthread_condattr_destroy(addr attr)
  if not result:
    initCond(cond)

proc waitFor(cond: var Cond, lock: var Lock, ms: int, monotonic: bool) =
  ## Waits on `cond`, made by `initWaitCond`, with `lock` held for about `ms`
  ## milliseconds at most, or less: a wake may also be spurious. A coarse
  ## timer makes the wait longer, about 15 ms on Windows. `monotonic` is what
  ## `initWaitCond` returned for `cond`.
  when defined(windows):
    proc sleepConditionVariableCS(
      cond: var Cond, lock: var Lock, ms: int32
    ): int32 {.stdcall, dynlib: "kernel32", importc: "SleepConditionVariableCS".}

    discard sleepConditionVariableCS(cond, lock, int32(ms))
  elif defined(macosx):
    # macOS has no clock attribute for condition variables, but takes a wait
    # relative to now, which a change of the wall clock does not move.
    proc pthread_cond_timedwait_relative_np(
      cond: var Cond, lock: var Lock, wait: var Timespec
    ): cint {.importc, header: "<pthread.h>".}

    var wait: Timespec
    wait.tv_sec = posix.Time(ms div 1000)
    wait.tv_nsec = typeof(wait.tv_nsec)((ms mod 1000) * 1_000_000)
    discard pthread_cond_timedwait_relative_np(cond, lock, wait)
  elif defined(posix) and not defined(ios):
    proc pthread_cond_timedwait(
      cond: var Cond, lock: var Lock, deadline: var Timespec
    ): cint {.importc, header: "<pthread.h>".}

    var deadline: Timespec
    discard clock_gettime(if monotonic: CLOCK_MONOTONIC else: CLOCK_REALTIME, deadline)
    let nanos = int(deadline.tv_nsec) + ms * 1_000_000
    deadline.tv_sec = posix.Time(int(deadline.tv_sec) + nanos div 1_000_000_000)
    deadline.tv_nsec = typeof(deadline.tv_nsec)(nanos mod 1_000_000_000)
    discard pthread_cond_timedwait(cond, lock, deadline)
  else:
    # iOS keeps the pthread objects behind a pointer.
    release lock
    sleep(ms)
    acquire lock

proc wakeTaker[T](core: ptr RunCore[T]) =
  ## Wakes the callers waiting in `waitCore`. Called with the core lock held
  ## where the queue is half full and where the run reaches an end.
  if core.takerWaits > 0:
    broadcast core.ready

proc waitCore[T](core: ptr RunCore[T]) =
  ## Waits up to `takerWaitMs` while the queue is empty and `stateOf` reports
  ## `rsRunning`. It may return sooner, with neither changed.
  if core == nil:
    return
  withLock core.lock:
    if core.queue.len == 0 and not core.stopped and not core.cut and not core.finished:
      inc core.takerWaits
      waitFor(core.ready, core.lock, takerWaitMs, core.readyMonotonic)
      dec core.takerWaits

proc stopCore[T](core: ptr RunCore[T]) =
  ## A run that already finished or was cut keeps that state, so a cancel
  ## racing with the end of the run does not mark a complete run stopped.
  withLock core.lock:
    if not core.stopped and not core.finished and not core.cut:
      core.stopped = true
      core.stopFlag.store(true)
      broadcast core.cond
      wakeTaker(core)

const unboundedSettleMs = 1_000_000_000_000
  ## About 31 years. A longer timeout, such as `high(int)`, would overflow the
  ## deadline's nanoseconds, so it waits without one.

proc settleCore[T](core: ptr RunCore[T], timeoutMs: int): bool =
  ## Polls until no job counts in the run, or `timeoutMs` passes.
  if core == nil:
    return true
  let bounded = timeoutMs < unboundedSettleMs
  let deadline =
    if bounded:
      getMonoTime() + initDuration(milliseconds = timeoutMs)
    else:
      getMonoTime()
  while true:
    withLock core.lock:
      if core.pendingJobs <= 0:
        return true
    if bounded and getMonoTime() >= deadline:
      return false
    sleep(1)

proc textBytes(lines: openArray[LineHit]): int =
  for hit in lines:
    result += hit.text.len

proc textBytes(group: FileHits): int =
  textBytes(group.lines) + group.printed.len

proc textBytes(groups: openArray[FileHits]): int =
  for group in groups:
    result += textBytes(group)

proc weight(group: FileHits): int =
  ## What a group counts for in `take` and in the queue's bounds: its lines,
  ## printed or not, or one when it holds none, as a count or a binary stop
  ## alone does.
  if group.printed.len > 0:
    max(1, group.count)
  else:
    max(1, group.lines.len)

proc printed*(group: FileHits): lent string =
  ## The lines of `group` as the CLI prints them, when the run came from
  ## `startPrintedSearch`; empty otherwise, and for a group the job left to
  ## print to the caller: one under `countLines` or `maxHits`, or of a run on
  ## one job (sorted, or on a pool of one thread).
  group.printed

proc batchWeight(batch: seq[string]): int =
  batch.len

proc batchWeight(batch: seq[FileHits]): int =
  for group in batch:
    result += weight(group)

proc exactLines(hits: var seq[LineHit]): seq[LineHit] =
  ## Moves `hits` into a seq of their exact size and leaves `hits` empty
  ## with its room. Handed over whole, a job's seq would grow again from
  ## empty for each part of a file, and the queue would hold its spare room.
  if hits.len == 0:
    return
  result = newSeqOfCap[LineHit](hits.len)
  for hit in hits.mitems:
    result.add move(hit)
  hits.setLen(0)

proc takePart(core: ptr RunCore[FileHits], taken: var seq[FileHits], room: int): int =
  ## Moves the group at `queueHead` to `taken`, or only its first `room`
  ## lines when it has more, and tells what that counts for. The part split
  ## off takes a copy of the path, and the rest keeps the binary stop.
  template group(): untyped =
    core.queue[0][core.queueHead]

  if group.printed.len > 0:
    # Printed lines are not split: the group goes whole, past `room` too.
    result = weight(group)
    taken.add move(group)
    inc core.queueHead
    return
  let left = group.lines.len - core.lineHead
  if left > room:
    var part = FileHits(path: group.path, count: room)
    part.lines = newSeqOfCap[LineHit](room)
    for i in core.lineHead ..< core.lineHead + room:
      part.lines.add move(group.lines[i])
    group.count -= room
    core.lineHead += room
    taken.add move(part)
    return room
  if core.lineHead == 0:
    result = weight(group)
    taken.add move(group)
  else:
    var rest = FileHits(
      path: move(group.path),
      count: group.count,
      binaryStop: group.binaryStop,
      nulOffset: group.nulOffset,
    )
    rest.lines = newSeqOfCap[LineHit](left)
    for i in core.lineHead ..< group.lines.len:
      rest.lines.add move(group.lines[i])
    taken.add move(rest)
    core.lineHead = 0
    result = left
  inc core.queueHead

proc takeCore[T](core: ptr RunCore[T], max: int): seq[T] =
  ## Hands out queued results up to `max` of what they count for, and never
  ## blocks. The first batch keeps a read offset, and so does a search's
  ## first group, so taking a part of a large batch or group costs the part
  ## taken, not the size of the rest.
  if core == nil or max <= 0:
    return @[]
  withLock core.lock:
    var remaining = max
    var taken: seq[T]
    while remaining > 0 and core.queue.len > 0:
      if core.queueHead == 0 and core.lineHead == 0 and taken.len == 0:
        let whole = batchWeight(core.queue[0])
        if whole <= remaining:
          taken = move core.queue[0]
          core.queue.delete(0)
          remaining -= whole
          continue
      while remaining > 0 and core.queueHead < core.queue[0].len:
        when T is FileHits:
          remaining -= takePart(core, taken, remaining)
        else:
          taken.add move core.queue[0][core.queueHead]
          inc core.queueHead
          dec remaining
      if core.queueHead == core.queue[0].len:
        core.queue.delete(0)
        core.queueHead = 0
    core.queued -= max - remaining
    when T is FileHits:
      core.queuedBytes -= textBytes(taken)
    result = move taken
    if remaining < max:
      broadcast core.cond

proc stateOf[T](core: ptr RunCore[T]): RunState =
  ## `rsRunning` until the workers are done and the queue is drained. A
  ## stopped run reports `rsStopped` without waiting for workers stuck
  ## outside the queue, and a cut run `rsCut` in the same way.
  if core == nil:
    return rsDone
  withLock core.lock:
    if core.queue.len > 0:
      return rsRunning
    if core.stopped:
      return rsStopped
    if core.cut:
      return rsCut
    if core.finished:
      return rsDone
  rsRunning

proc diagnosticsOf[T](core: ptr RunCore[T]): seq[Diagnostic] =
  if core == nil:
    return @[]
  withLock core.lock:
    result = core.diagnostics

proc warningsOf[T](core: ptr RunCore[T]): seq[string] =
  if core == nil:
    return @[]
  withLock core.lock:
    result = core.warnings

proc releaseFilesRun(s: ptr FilesRunShared) =
  if dropRef(addr s.core):
    destroyCore(addr s.core)
    destroyWalkTeam(s.team)
    s.root = ""
    s.opts = default(WalkOptions)
    s.overrides = default(Overrides)
    deallocShared(s)

proc releaseSearchRun(s: ptr SearchRunShared) =
  if dropRef(addr s.core):
    destroyCore(addr s.core)
    destroyWalkTeam(s.team)
    s.root = ""
    s.walkOpts = default(WalkOptions)
    s.overrides = default(Overrides)
    s.searchOpts = default(SearchOptions)
    s.format = default(HitFormat)
    deallocShared(s)

proc stopFilesRun(s: ptr FilesRunShared) =
  stopCore(addr s.core)
  wakeWalkTeam(addr s.team)

proc `=destroy`(run: var FilesRun) =
  if run.shared != nil:
    let s = run.shared
    run.shared = nil
    stopFilesRun(s)
    releaseFilesRun(s)

proc `=copy`(dest: var FilesRun, src: FilesRun) {.error.}

proc `=sink`(dest: var FilesRun, src: FilesRun) =
  `=destroy`(dest)
  wasMoved(dest)
  dest.shared = src.shared

proc stopSearchRun(s: ptr SearchRunShared) =
  stopCore(addr s.core)
  wakeWalkTeam(addr s.team)

proc `=destroy`(run: var SearchRun) =
  if run.shared != nil:
    let s = run.shared
    run.shared = nil
    stopSearchRun(s)
    releaseSearchRun(s)

proc `=copy`(dest: var SearchRun, src: SearchRun) {.error.}

proc `=sink`(dest: var SearchRun, src: SearchRun) =
  `=destroy`(dest)
  wasMoved(dest)
  dest.shared = src.shared

proc joinJob[T](core: ptr RunCore[T]): bool =
  ## Counts a job in the run unless the run is over. A job counts only when
  ## it starts, so the end never waits for one that no worker picked up.
  withLock core.lock:
    if core.finished or core.stopped or core.cut:
      return false
    inc core.pendingJobs
  true

proc isOver[T](core: ptr RunCore[T]): bool =
  withLock core.lock:
    result = core.finished or core.stopped or core.cut

proc messageLimit(): int =
  when defined(shirabeTestHooks):
    let limit = testMessageLimit.load()
    if limit > 0:
      return limit
  maxRetainedMessages

proc keepMessage(messages: var seq[string], message: string) =
  if messages.len < messageLimit():
    messages.add message

proc keepDiagnostic[T](core: ptr RunCore[T], message: Diagnostic) =
  ## Call with `core.lock` held.
  if core.keptDiagnostics[message.kind] < messageLimit():
    inc core.keptDiagnostics[message.kind]
    core.diagnostics.add message

proc addWarning[T](core: ptr RunCore[T], message: string) =
  withLock core.lock:
    keepMessage(core.warnings, message)

proc refuse[T](core: ptr RunCore[T], why: string) =
  ## Ends a run that never started, `why` its first diagnostic.
  withLock core.lock:
    core.finished = true
    core.refused = true
    keepDiagnostic(core, Diagnostic(message: why))

proc loadGlobalRulesInto[T](
    core: ptr RunCore[T], ignoreFiles: set[IgnoreSource]
): Option[GlobalRules] {.gcsafe.} =
  ## Loads the global ignore rules once for a run and records the problems
  ## as warnings. A broken config or an unreadable ignore file only drops
  ## the rules, so the walk stays usable.
  if isGitGlobal notin ignoreFiles:
    return none(GlobalRules)
  let loaded = loadGlobalRules(systemEnv())
  withLock core.lock:
    for message in loaded.diagnostics:
      keepMessage(core.warnings, $message)
  some(loaded)

proc filesSetup(context: pointer): Option[GlobalRules] {.gcsafe.} =
  ## Runs on the walker that starts a parallel listing, so its global rules
  ## are read once for the whole team.
  let s = cast[ptr FilesRunShared](context)
  loadGlobalRulesInto(addr s.core, s.opts.ignoreFiles)

proc searchSetup(context: pointer): Option[GlobalRules] {.gcsafe.} =
  ## As `filesSetup`, for a parallel search.
  let s = cast[ptr SearchRunShared](context)
  loadGlobalRulesInto(addr s.core, s.walkOpts.ignoreFiles)

proc canAppend(core: ptr RunCore[string], count, limit: int): bool =
  core.queue.len > 0 and core.queue[^1].len + count <= limit

proc appendResults(core: ptr RunCore[string], results: var seq[string], limit: int) =
  ## Adds `results` at the end of the queue and leaves them empty. A small
  ## push joins the last batch, so a few paths at a time do not use up a
  ## listing's batches. The caller holds the core lock.
  core.queued += results.len
  if canAppend(core, results.len, limit):
    for item in results.mitems:
      core.queue[^1].add move(item)
    results.setLen(0)
  else:
    core.queue.add move(results)
  # Half full: the caller drains the queue before the jobs wait for space.
  if 2 * core.queue.len >= queueBatches:
    wakeTaker(core)

proc appendGroup(core: ptr RunCore[FileHits], group: var FileHits) =
  ## Adds `group` at the end of the queue. One that fits in the last batch
  ## under `hitBatchSize` joins it, so the queue, bounded by hits, keeps the
  ## number of batches `takeCore` shifts small. The caller holds the core
  ## lock.
  let counted = weight(group)
  core.queued += counted
  core.queuedBytes += textBytes(group)
  if core.queue.len > 0 and core.lastWeight + counted <= hitBatchSize:
    core.queue[^1].add move(group)
    core.lastWeight += counted
  else:
    var batch: seq[FileHits]
    batch.add move(group)
    core.queue.add move(batch)
    core.lastWeight = counted
  # Half full: the caller drains the queue before the jobs wait for space.
  if 2 * core.queued >= queueHits or 2 * core.queuedBytes >= queueTextBytes:
    wakeTaker(core)

proc pathRoom(s: ptr FilesRunShared): int =
  ## Paths the run still takes. The caller holds the core lock.
  if s.maxFiles > 0:
    max(0, s.maxFiles - s.accepted.load())
  else:
    high(int)

proc flushPaths(
    s: ptr FilesRunShared,
    batch: var seq[string],
    diagnostics: var seq[Diagnostic],
    helper: bool,
    last = false,
): bool =
  ## Hands a batch of paths and the diagnostics gathered so far to the run,
  ## keeping at most `maxFiles` paths, and leaves both empty. Only paths that
  ## reach the queue count, so a path in the batch of a job that is stuck
  ## never holds the cut up. Returns false when the run was stopped or cut,
  ## here or before. The `last` batch of a job does not wait for queue space,
  ## so the queue may hold a batch over for each job. A helper goes on up to
  ## `helperQueueBatches`, and a job that finds the queue full tells the
  ## helpers to leave. A batch that would be dropped whole does not wait.
  let core = addr s.core
  let limit = if helper: helperQueueBatches else: queueBatches
  var halted = false
  withLock core.lock:
    for message in diagnostics:
      keepDiagnostic(core, message)
    diagnostics.setLen(0)
    if not last:
      while batch.len > 0 and not core.stopped and not core.cut and pathRoom(s) > 0 and
          core.queue.len >= queueBatches and not canAppend(core, batch.len, batchSize):
        # Looked at again after every wait, so no job waits for space without
        # the helpers being told. They do not wait for work, so none has to
        # be woken.
        s.full.store(true)
        if core.queue.len < limit:
          break
        wakeTaker(core)
        wait(core.cond, core.lock)
    if core.stopped or core.cut:
      batch.setLen(0)
      return false
    let room = pathRoom(s)
    if batch.len > room:
      # A path past the limit proves the listing incomplete. A tree with
      # exactly `maxFiles` files never gets here and ends as `rsDone`.
      batch.setLen(room)
      halted = true
    if batch.len > 0:
      discard s.accepted.fetchAdd(batch.len)
      appendResults(core, batch, batchSize)
    if halted:
      core.cut = true
      core.stopFlag.store(true)
      wakeTaker(core)
    if halted or pathRoom(s) == 0:
      # A job that waits with a path past the limit cuts the run.
      broadcast core.cond
  if halted and not s.inline:
    wakeWalkTeam(addr s.team)
  not halted

proc enqueueHelpers(s: ptr FilesRunShared, count: int) {.gcsafe.}

proc finishFilesJob(
    s: ptr FilesRunShared,
    batch: var seq[string],
    diagnostics: var seq[Diagnostic],
    helper, left: bool,
) =
  ## Records a job's last paths, up to the limit, and the end of its part. A
  ## helper that `left` did not see the walk end, so the run goes on unless
  ## another job did.
  discard flushPaths(s, batch, diagnostics, helper, last = true)
  withLock s.core.lock:
    if not left:
      s.walkEnded = true
    dec s.core.pendingJobs
    if s.core.pendingJobs <= 0 and s.walkEnded:
      s.core.finished = true
      wakeTaker(addr s.core)

proc runFilesJob(s: ptr FilesRunShared, helper: bool) {.gcsafe.} =
  if not joinJob(addr s.core):
    return
  var left = false
  var diagnostics: seq[Diagnostic]
  var batch: seq[string]
  try:
    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      if s.core.stopFlag.load():
        return false
      batch.add path
      # A batch that passes the limit goes out at once, to cut the run.
      if batch.len >= batchSize or
          (s.maxFiles > 0 and batch.len > s.maxFiles - s.accepted.load()):
        return flushPaths(s, batch, diagnostics, helper)
      true

    let idle: WalkIdle = proc() {.closure, gcsafe.} =
      # What this job found is not held back while it waits for the others.
      if batch.len > 0 or diagnostics.len > 0:
        discard flushPaths(s, batch, diagnostics, helper)

    let resume: WalkResume = proc(count: int) {.closure, gcsafe.} =
      enqueueHelpers(s, count)

    let report: WalkReport = proc() {.closure, gcsafe.} =
      # Another job may cut the run at any time, so diagnostics do not wait
      # for the batch. Unlike a flush, this never waits for queue space.
      withLock s.core.lock:
        for message in diagnostics:
          keepDiagnostic(addr s.core, message)
      diagnostics.setLen(0)

    let warn: IgnoreWarning = proc(message: string) {.closure, gcsafe.} =
      addWarning(addr s.core, message)

    if s.inline:
      if not s.core.stopFlag.load():
        let global = loadGlobalRulesInto(addr s.core, s.opts.ignoreFiles)
        var rootDir = noRootDirHandle
        discard walkParsed(
          s.root,
          s.opts,
          s.overrides,
          visit,
          diagnostics,
          addr s.core.stopFlag,
          systemEnv(),
          global,
          warn,
          rootDir,
          visitBatch = nil,
          report = report,
        )
    else:
      left =
        runWalkJob(
          addr s.team,
          visit,
          diagnostics,
          idle,
          optional = helper,
          resume = resume,
          report = report,
          warn = warn,
        ) == wsLeft
  except CatchableError as error:
    diagnostics.add "internal error while walking: " & error.msg
  finally:
    finishFilesJob(s, batch, diagnostics, helper, left)

proc isEmpty(group: FileHits): bool =
  ## Tells a group without lines, count or binary stop, which is never
  ## handed over.
  group.count == 0 and not group.binaryStop

proc keepLines(group: var FileHits, room: int) =
  ## Cuts `group` to its first `room` matching lines, fewer than its
  ## `count`. The binary stop goes with the lines past the cut.
  if group.lines.len > room:
    group.lines.setLen(room)
  group.count = room
  group.binaryStop = false
  group.nulOffset = 0

proc putHits(s: ptr SearchRunShared, group: var FileHits, cut: bool): bool =
  ## Appends `group` under the core lock, keeping at most `maxHits` lines in
  ## the run. Returns true when this cuts the run: `cut` asks for it, or a
  ## line did not fit under the limit. A cut also raises the stop flag, so
  ## the other jobs end at their next look at it.
  let core = addr s.core
  result = cut
  # A binary stop alone is not a line to count.
  var matches = group.count
  if s.maxHits > 0:
    let room = max(0, s.maxHits - s.kept.load())
    if matches > room:
      keepLines(group, room)
      matches = room
      result = true
  if not isEmpty(group):
    discard s.kept.fetchAdd(matches)
    appendGroup(core, group)
  if result:
    core.cut = true
    core.stopFlag.store(true)
    broadcast core.cond
    wakeTaker(core)

proc printLines(s: ptr SearchRunShared, group: var FileHits) =
  ## Prints the lines of `group` and its binary stop into `printed`, outside
  ## the core lock, so the jobs share the work the caller's thread would do.
  ## A group under `maxHits` stays as it is: `putHits` may cut its lines. So
  ## does one of an `inline` run, whose only job is the slower side: the
  ## caller's thread prints it while the job searches on. So does a group
  ## holding a line of `sendSize` or more, which the caller's thread writes
  ## as it is: printed here, it would be held twice.
  if not s.printing or s.inline or s.maxHits > 0 or s.searchOpts.countLines:
    return
  if group.lines.len == 0 and not group.binaryStop:
    return
  for hit in group.lines:
    if hit.text.len >= sendSize:
      return
  # A stopped run drops the group, so its print would be thrown away.
  if s.core.stopFlag.load():
    return
  var buf =
    newStringOfCap(printedSize(s.format, group.path, group.lines, group.binaryStop))
  for hit in group.lines.mitems:
    addHit(buf, s.format, group.path, hit)
    # Frees each line once printed. `buf` already has room for all of them,
    # so the group's text is still held twice until the last is printed;
    # its lines are all short.
    hit.text = ""
  if group.binaryStop:
    addBinaryStop(buf, s.format, group.path, group.nulOffset)
  group.lines = @[]
  group.printed = move buf

proc pushHits(
    s: ptr SearchRunShared,
    id: int,
    group: var FileHits,
    diagnostics: var seq[Diagnostic],
    partial = false,
    cut = false,
): bool {.gcsafe.} =
  ## Hands a group of hits and diagnostics to the run and leaves the
  ## diagnostics empty. An empty group hands no hits over, so the push only
  ## records the diagnostics or a cut, or gives the queue back. `partial`
  ## tells that the group's file goes on: job `id` then owns the queue until
  ## its next push without `partial`, which other hits wait for. Returns
  ## false when the run was stopped or cut, here or before; a group that did
  ## not go in is dropped. A cut is recorded under the same lock as this
  ## job's hits and diagnostics before it, so the caller sees those once
  ## `state` reports it; another job's may still follow.
  let core = addr s.core
  var halted = false
  printLines(s, group)
  withLock core.lock:
    for message in diagnostics:
      keepDiagnostic(core, message)
    diagnostics.setLen(0)
    if not isEmpty(group):
      while not core.stopped and not core.cut and (
        (s.owner != 0 and s.owner != id) or core.queued >= queueHits or
        core.queuedBytes >= queueTextBytes
      )
      :
        if core.queued >= queueHits or core.queuedBytes >= queueTextBytes:
          wakeTaker(core)
        wait(core.cond, core.lock)
    if not core.stopped and not core.cut:
      halted = putHits(s, group, cut)
      result = not halted
    if partial and result:
      s.owner = id
    elif s.owner == id:
      s.owner = 0
      broadcast core.cond
  if halted:
    wakeWalkTeam(addr s.team)

proc pushDiagnostics(
    s: ptr SearchRunShared, id: int, diagnostics: var seq[Diagnostic], cut = false
): bool {.gcsafe.} =
  ## `pushHits` without hits.
  var none: FileHits
  pushHits(s, id, none, diagnostics, cut = cut)

proc linesGroup(path: string, hits: var seq[LineHit]): FileHits =
  ## The group of `hits` from the file at `path`, which takes them and
  ## leaves `hits` empty. No hits make an empty group, without a copy of the
  ## path.
  if hits.len > 0:
    let count = hits.len
    result = FileHits(path: path, lines: exactLines(hits), count: count)

proc finishSearchJob(
    s: ptr SearchRunShared, id: int, diagnostics: var seq[Diagnostic]
) =
  ## Records a job's last diagnostics and its end, and gives the queue back
  ## if the job held it. The run finishes when its last job ends. The job
  ## has handed every file over by then, or dropped the rest of one with a
  ## stopped run, so `state` cannot report the end while the queue still
  ## misses hits.
  let core = addr s.core
  withLock core.lock:
    for message in diagnostics:
      keepDiagnostic(core, message)
    diagnostics.setLen(0)
    if s.owner == id:
      s.owner = 0
      broadcast core.cond
    dec core.pendingJobs
    if core.pendingJobs <= 0:
      core.finished = true
      wakeTaker(core)

proc heldTextLimit(): int =
  when defined(shirabeTestHooks):
    let limit = testHeldTextBytes.load()
    if limit > 0:
      return limit
  heldTextBytes

proc runSearchJob(s: ptr SearchRunShared) {.gcsafe.} =
  ## One job of a search run. Every job walks part of the tree and searches
  ## the files it finds; an `inline` run searches in walk order on one job. A
  ## job hands each file's hits over when the file ends, so the hits of a file
  ## stay together and a cut keeps exactly `maxHits`.
  if not joinJob(addr s.core):
    return
  let id = s.nextId.fetchAdd(1) + 1
  var diagnostics: seq[Diagnostic]
  var hits: seq[LineHit]
  var filePath: ptr string
    ## The path of the file being searched, for `flush` to name in the parts
    ## it hands over. Points at the argument of `searchOneAt` while it runs,
    ## and is nil otherwise.
  var started = false
    ## The search of the file `searchWith` was given started, so the
    ## searcher's counts and binary stop are that file's.
  var searcher: Searcher
  var compiled = false
  var streaming = false
  var held = 0 # What this job added to `heldBytes`
  var inlineRootDir = noRootDirHandle
    ## The walk root of an inline run, set by `walkFilesWithRoot` before any
    ## file is visited and used to open the files below it.
  when defined(shirabeTestHooks):
    # The read in `searchWith` puts the probe in the job's closure
    # environment. Without it the probe stays on the stack and goes at
    # return, so the test of a job's freed state passes whatever leaks.
    let probe = newJobProbe()
  proc releaseHeld() =
    if held == 0:
      return # Most files hold nothing; leave the shared line alone.
    discard s.heldBytes.fetchSub(held)
    held = 0

  try:
    # `flush` and `stopAtFirst` are procs, made into closures where they are
    # passed. Kept in a `let` that the procs below read, a closure would sit
    # in the job's closure environment and point back at it, so the
    # environment, the searcher in it among the rest, would outlive the job:
    # for good under ARC, and until a cycle collection under ORC.
    proc flush(batch: var seq[LineHit], diags: var seq[Diagnostic]): bool {.gcsafe.} =
      # A part of a long file goes out now, so the file is not held in
      # memory whole; the queue is this job's until the rest follows.
      if batch.len == 0 and diags.len == 0:
        # A call for counted lines, which hold no text; it still tells the
        # file to stop when another job cut or stopped the run.
        when defined(shirabeTestHooks):
          if partFault.load() and filePath[].endsWith("fault.txt"):
            raise newException(ValueError, "injected")
        return not s.core.stopFlag.load()
      if not s.inline and not streaming and batch.len < streamHits:
        # Called for the text alone. The other jobs would wait for the rest
        # of the file, so it stays here while the run can hold it.
        let bytes = textBytes(batch)
        let total = s.heldBytes.fetchAdd(bytes - held) + bytes - held
        held = bytes
        if total < heldTextLimit():
          return true
      when defined(shirabeTestHooks):
        let faulty = partFault.load() and filePath[].endsWith("fault.txt")
        if not s.inline:
          discard partsStreamed.fetchAdd(1)
      streaming = true
      var group = linesGroup(filePath[], batch)
      result = pushHits(s, id, group, diags, partial = true)
      releaseHeld()
      when defined(shirabeTestHooks):
        if faulty:
          raise newException(ValueError, "injected")

    proc stopAtFirst(
        batch: var seq[LineHit], diags: var seq[Diagnostic]
    ): bool {.gcsafe.} =
      # Ends a look for a hit past the limit at its first hit. The hit is
      # dropped and the diagnostics stay for the run. The look passes its
      # own seq as `diags`, so this never adds `diagnostics` to itself.
      batch.setLen(0)
      diagnostics.add diags
      diags.setLen(0)
      false

    proc searchOneFile(
        rootDir, dir: RootDirHandle,
        name, path: string,
        found: var seq[LineHit],
        problems: var seq[Diagnostic],
        maxHits = 0,
        stop: WalkSignal = nil,
        allowBinary = false,
        flush: HitFlusher = nil,
        flushAt = 0,
        flushBytes = 0,
    ): SearchStatus {.gcsafe.} =
      ## Searches one file below the directory the walk opened when it is
      ## known, and below the walk root otherwise.
      # On POSIX a known directory or root opens the file by its handle and
      # the absolute path goes unread, so it is joined only when an open
      # needs it: the join normalizes the path, a cost on every file. This
      # mirrors the open choice in `searchFileBody`, which takes the handle
      # for these two calls whether it follows links or not. The NUL check
      # there then sees `path` but not the root; the walk refuses a root
      # holding a NUL before it lists a file.
      let absPath =
        when defined(posix):
          if dir != noRootDirHandle or rootDir != noRootDirHandle:
            ""
          else:
            s.root / path
        else:
          s.root / path
      if dir != noRootDirHandle:
        searchFileAt(
          searcher,
          dir,
          name,
          absPath,
          path,
          found,
          problems,
          maxHits,
          stop,
          allowBinary = allowBinary,
          flush = flush,
          flushAt = flushAt,
          flushBytes = flushBytes,
          followSymlinks = s.walkOpts.followLinks,
        )
      else:
        searchFileBelow(
          searcher,
          rootDir,
          absPath,
          path,
          found,
          problems,
          maxHits,
          stop,
          allowBinary = allowBinary,
          flush = flush,
          flushAt = flushAt,
          flushBytes = flushBytes,
          followSymlinks = s.walkOpts.followLinks,
        )

    proc fileEnd(path: string): FileHits =
      ## The group that ends the file at `path`: its lines not handed over
      ## yet, or under `countLines` its count, and its binary stop. Empty
      ## when there is none of these, so a file without hits copies no path.
      let binaryStop = searcher.binaryStopped and searcher.hitsProduced > 0
      let count = if s.searchOpts.countLines: searcher.hitsProduced else: hits.len
      if count > 0 or binaryStop:
        result = FileHits(
          path: path,
          lines: exactLines(hits),
          count: count,
          binaryStop: binaryStop,
          nulOffset: if binaryStop: searcher.binaryOffset else: 0,
        )

    proc searchOneAt(dir: RootDirHandle, name, path: string): bool {.gcsafe.} =
      ## Searches one file and hands its hits over. Returns false when the
      ## job should end: the run was stopped or cut.
      when defined(shirabeTestHooks):
        if searchFault.load() and path.endsWith("fault.txt"):
          raise newException(ValueError, "injected")
        holdBeforeOpen()
      let rootDir =
        if s.inline:
          inlineRootDir
        else:
          walkRoot(s.team)
      var room = 0
      if s.maxHits > 0:
        # Every earlier file of this job is already in the queue, so the
        # room left is at most this. Other jobs may take some of it first;
        # `putHits` keeps the limit when the hits go in.
        room = s.maxHits - s.kept.load()
        if room <= 0:
          # The queue holds the limit. Only a hit past it makes the result
          # incomplete, so look for one without keeping it; a tree with
          # exactly `maxHits` hits ends as `rsDone`.
          var extra: seq[LineHit]
          var probeDiags: seq[Diagnostic]
          discard searchOneFile(
            rootDir,
            dir,
            name,
            path,
            extra,
            probeDiags,
            stop = addr s.core.stopFlag,
            flush = stopAtFirst,
            flushAt = 1,
          )
          diagnostics.add probeDiags
          if searcher.hitsProduced > 0:
            discard pushDiagnostics(s, id, diagnostics, cut = true)
            return false
          if diagnostics.len > 0:
            return pushDiagnostics(s, id, diagnostics)
          return not s.core.stopFlag.load()
      filePath = addr path
      started = true
      defer:
        filePath = nil # `path` ends with this call.
      let status = searchOneFile(
        rootDir,
        dir,
        name,
        path,
        hits,
        diagnostics,
        maxHits = room,
        stop = addr s.core.stopFlag,
        flush = flush,
        flushAt = if s.inline: hitBatchSize else: streamHits,
        flushBytes = streamBytes,
      )
      case status
      of ssStopped:
        # Stopped, or a part of the file found the run stopped or cut, so
        # what is left would be dropped; the end of the job hands over the
        # diagnostics and gives the queue back.
        hits.setLen(0)
        false
      of ssCut:
        # A hit past `room` exists, and the queue had no more room than
        # that, so the result is incomplete.
        var group = fileEnd(path)
        discard pushHits(s, id, group, diagnostics, cut = true)
        false
      of ssDone:
        var group = fileEnd(path)
        if streaming or not isEmpty(group) or diagnostics.len > 0:
          streaming = false
          pushHits(s, id, group, diagnostics)
        else:
          true

    proc searchWith(dir: RootDirHandle, name, path: string): bool {.gcsafe.} =
      ## Compiles the searcher when needed and searches one file. An error is
      ## reported and leaves the rest of the tree to be searched.
      if s.core.stopFlag.load():
        return false
      started = false
      when defined(shirabeTestHooks):
        # Read here, so the probe lives with the job's state as the searcher
        # does, and not on the stack.
        discard probe.counted
      try:
        if not compiled:
          searcher = newSearcher(s.searchOpts)
          compiled = true
        result = searchOneAt(dir, name, path)
      except CatchableError as error:
        # The searcher may be left halfway, so the next file gets a new one.
        # The push also gives the queue back if a part of the file went out.
        # What the file found before the error goes out as at its end: its
        # lines, or under `countLines` its count, and its binary stop. Before
        # the search started, the searcher still holds the last file's.
        compiled = false
        streaming = false
        diagnostics.add "internal error while searching " & path & ": " & error.msg
        var group =
          if started:
            fileEnd(path)
          else:
            linesGroup(path, hits)
        result = pushHits(s, id, group, diagnostics)
      finally:
        releaseHeld()

    proc searchOne(path: string): bool {.gcsafe.} =
      ## Searches one file that the walk did not hand over with its directory.
      searchWith(noRootDirHandle, "", path)

    proc searchBatch(relDir: string, paths: seq[string]): bool {.gcsafe.} =
      ## Searches the files of one directory, opened once below the walk root
      ## so their paths are not resolved again.
      when defined(shirabeTestHooks):
        holdBeforeOpen()
      let rootDir =
        if s.inline:
          inlineRootDir
        else:
          walkRoot(s.team)
      var message: string
      let dir = openSearchDirBelow(rootDir, relDir, message, s.walkOpts.followLinks)
      if dir == noRootDirHandle:
        for path in paths:
          diagnostics.add "unable to read '" & path & "': " & message
        return pushDiagnostics(s, id, diagnostics)
      defer:
        closeSearchDir(dir)
      for path in paths:
        if not searchWith(dir, extractFilename(path), path):
          return false
      true

    let report: WalkReport = proc() {.closure, gcsafe.} =
      if diagnostics.len > 0:
        discard pushDiagnostics(s, id, diagnostics)

    let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
      if s.core.stopFlag.load():
        return false
      if diagnostics.len > 0 and not pushDiagnostics(s, id, diagnostics):
        # An unreadable directory goes out before the file is searched, so
        # a cut at this path cannot hide it. `report` does the same before a
        # team's files go to the other jobs.
        return false
      searchOne(path)

    let visitBatch: WalkBatchVisitor = proc(
        relDir: string, paths: seq[string]
    ): bool {.closure, gcsafe.} =
      if s.core.stopFlag.load():
        return false
      if diagnostics.len > 0 and not pushDiagnostics(s, id, diagnostics):
        return false
      searchBatch(relDir, paths)

    let warn: IgnoreWarning = proc(message: string) {.closure, gcsafe.} =
      addWarning(addr s.core, message)

    if s.inline:
      if not s.core.stopFlag.load():
        let global = loadGlobalRulesInto(addr s.core, s.walkOpts.ignoreFiles)
        discard walkParsed(
          s.root,
          s.walkOpts,
          s.overrides,
          visit,
          diagnostics,
          addr s.core.stopFlag,
          systemEnv(),
          global,
          warn,
          rootDir = inlineRootDir,
          visitBatch = visitBatch,
          report = report,
        )
    else:
      discard runWalkJob(
        addr s.team,
        visit,
        diagnostics,
        idle = report,
        report = report,
        warn = warn,
        visitBatch = visitBatch,
      )
  except CatchableError as error:
    diagnostics.add "internal error while searching: " & error.msg
  finally:
    # Destroyed before the job ends, so that a run that has settled has
    # given back the pages of the buffers long lines grew, with the last
    # searcher.
    reset(searcher)
    finishSearchJob(s, id, diagnostics)

proc dropHelpers(pool: ptr PoolShared, run: pointer) =
  ## Takes a run's queued helper jobs out of the pool and frees the run
  ## reference each of them held. A job calls this once its run is over:
  ## nothing would take those helpers for useful work, and while other runs'
  ## helpers are at the limit they would otherwise pile up in the queue.
  ## The caller still holds a reference to the run.
  var dropped: ptr Job
  withLock pool.lock:
    var previous: ptr Job
    var job = pool.helperHead
    while job != nil:
      let next = job.next
      if job.run == run:
        if previous == nil:
          pool.helperHead = next
        else:
          previous.next = next
        dec pool.helpersWaiting
        job.next = dropped
        dropped = job
      else:
        previous = job
      job = next
    pool.helperTail = previous
  while dropped != nil:
    let next = dropped.next
    case dropped.kind
    of jkFilesHelp:
      releaseFilesRun(cast[ptr FilesRunShared](dropped.run))
    of jkSearchHelp:
      releaseSearchRun(cast[ptr SearchRunShared](dropped.run))
    else:
      discard
    deallocShared(dropped)
    dropped = next

proc executeJob(pool: ptr PoolShared, job: ptr Job) =
  case job.kind
  of jkFiles, jkFilesHelp:
    let s = cast[ptr FilesRunShared](job.run)
    try:
      runFilesJob(s, helper = job.kind == jkFilesHelp)
    finally:
      if isOver(addr s.core):
        dropHelpers(pool, s)
      releaseFilesRun(s)
  of jkSearch, jkSearchHelp:
    let s = cast[ptr SearchRunShared](job.run)
    try:
      runSearchJob(s)
    finally:
      if isOver(addr s.core):
        dropHelpers(pool, s)
      releaseSearchRun(s)

proc canTakeHelper(pool: ptr PoolShared): bool =
  pool.helperHead != nil and pool.helpersRunning < pool.capacity - 1

proc popJob(pool: ptr PoolShared): ptr Job =
  ## Takes the next job, one a run needs before any helper. The caller holds
  ## `pool.lock` and has seen a needed job or `canTakeHelper`.
  if pool.head != nil:
    result = pool.head
    pool.head = result.next
    if pool.head == nil:
      pool.tail = nil
    dec pool.waiting
  else:
    result = pool.helperHead
    pool.helperHead = result.next
    if pool.helperHead == nil:
      pool.helperTail = nil
    dec pool.helpersWaiting
    inc pool.helpersRunning

proc workerMain(pool: ptr PoolShared) {.thread.} =
  while true:
    var job: ptr Job
    withLock pool.lock:
      while pool.head == nil and not canTakeHelper(pool):
        wait(pool.cond, pool.lock)
      job = popJob(pool)
      dec pool.idle
    executeJob(pool, job)
    let helped = job.kind in {jkFilesHelp, jkSearchHelp}
    deallocShared(job)
    withLock pool.lock:
      inc pool.idle
      if helped:
        dec pool.helpersRunning
        if canTakeHelper(pool):
          # This worker may go to a needed job instead, so another one gets
          # the free place.
          signal pool.cond

proc enqueueJob(pool: ptr PoolShared, kind: JobKind, run: pointer) =
  ## Appends a job and wakes a worker. The caller holds `pool.lock` and has
  ## already added a reference to `run` for the job.
  let job = cast[ptr Job](allocShared0(sizeof(Job)))
  job.kind = kind
  job.run = run
  if kind in {jkFilesHelp, jkSearchHelp}:
    if pool.helperTail == nil:
      pool.helperHead = job
    else:
      pool.helperTail.next = job
    pool.helperTail = job
    inc pool.helpersWaiting
  else:
    if pool.tail == nil:
      pool.head = job
    else:
      pool.tail.next = job
    pool.tail = job
    inc pool.waiting
  signal pool.cond

proc spawnWorker(pool: ptr PoolShared): bool =
  try:
    createThread(pool.threads[pool.spawned], workerMain, pool)
  except ResourceExhaustedError:
    return false
  inc pool.spawned
  inc pool.idle
  true

proc ensureWorkers(pool: ptr PoolShared, wanted: int): WorkerOutcome =
  ## Makes room for a run of `wanted` jobs, the first of which the run
  ## needs. Threads up to the pool's size are created as runs ask for them.
  ## Past it, a replacement is added only while no idle worker is left for
  ## the needed job: the others may be stuck in a file system call or busy
  ## with a run that is still going, and helpers wait for a free worker.
  ## The caller holds `pool.lock`.
  while pool.spawned < pool.capacity and
      pool.idle - pool.waiting - pool.helpersWaiting < wanted:
    if not spawnWorker(pool):
      break
  while pool.idle - pool.waiting < 1:
    if pool.spawned - pool.capacity >= maxExtraThreads:
      return woAtLimit
    if not spawnWorker(pool):
      return woNoThread
  woReady

proc newPool*(threads: int): Pool =
  ## Creates a persistent pool. Workers are created lazily as runs start and
  ## are never joined. `threads` is clamped to `1 .. maxPoolThreads`.
  let capacity = clamp(threads, 1, maxPoolThreads)
  let shared = cast[ptr PoolShared](allocShared0(sizeof(PoolShared)))
  initLock(shared.lock)
  initCond(shared.cond)
  shared.capacity = capacity
  let slots = capacity + maxExtraThreads
  shared.threads = cast[ptr UncheckedArray[Thread[ptr PoolShared]]](allocShared0(
    sizeof(Thread[ptr PoolShared]) * slots
  ))
  Pool(shared: shared)

when defined(shirabeTestHooks):
  proc poolDebug*(pool: Pool): tuple[spawned, idle: int] =
    ## Reports worker state for deterministic pool lifecycle tests.
    if pool.shared == nil:
      return
    withLock pool.shared.lock:
      result.spawned = pool.shared.spawned
      result.idle = pool.shared.idle

proc newRun(root: string, opts: WalkOptions, maxFiles: int): ptr FilesRunShared =
  result = cast[ptr FilesRunShared](allocShared0(sizeof(FilesRunShared)))
  initLock(result.core.lock)
  initCond(result.core.cond)
  result.core.readyMonotonic = initWaitCond(result.core.ready)
  result.core.refs.store(1) # The handle's reference
  result.root = root
  result.opts = opts
  result.maxFiles = maxFiles

proc newTeam(
    root: string,
    opts: WalkOptions,
    overrides: Overrides,
    helpers: int,
    stop: WalkSignal,
    setup: WalkSetup,
    context: pointer,
    queueFiles: bool,
    pause: WalkSignal = nil,
): WalkTeam =
  if helpers == 0:
    return WalkTeam()
  newParsedWalkTeam(
    root,
    opts,
    overrides,
    1 + helpers,
    stop,
    setup,
    context,
    queueFiles,
    pause,
    batchFiles = queueFiles,
  )

proc limitMessage(): string =
  "not starting the run: the extra worker limit is reached"

proc startFiles*(pool: Pool, root: string, opts: WalkOptions, maxFiles: int): FilesRun =
  ## Starts listing the files below `root` on the pool. Every thread of the
  ## pool walks part of the tree, stealing directories from the others, and
  ## the jobs hand the paths they find back; `opts.sorted` walks on one job
  ## instead, in rg's `--sort path` order. Touches no file system here:
  ## resolving the root and reading the ignore files above it happen on the
  ## workers, so a caller's UI thread never blocks on a mount. `maxFiles`
  ## caps the number of paths; zero or a negative value means no cap, and a
  ## cut run holds exactly `maxFiles` of them. A glob in `opts.globs` that rg
  ## would refuse raises `GlobError` here, before any work starts.
  let overrides = parseOverrides(opts.globs)
  let s = newRun(root, opts, maxFiles)
  s.overrides = overrides
  if pool.shared == nil:
    refuse(addr s.core, "the pool is not initialized")
    return FilesRun(shared: s)

  let helpers =
    if opts.sorted:
      0
    else:
      pool.shared.capacity - 1
  s.inline = helpers == 0
  s.pool = pool.shared
  s.team = newTeam(
    root,
    opts,
    s.overrides,
    helpers,
    addr s.core.stopFlag,
    filesSetup,
    s,
    queueFiles = false,
    pause = addr s.full,
  )

  var refusal = ""
  withLock pool.shared.lock:
    case ensureWorkers(pool.shared, 1 + helpers)
    of woReady:
      for i in 0 .. helpers:
        addRef(addr s.core) # One for each job
      enqueueJob(pool.shared, jkFiles, s)
      for i in 0 ..< helpers:
        enqueueJob(pool.shared, jkFilesHelp, s)
    of woAtLimit:
      refusal = limitMessage()
    of woNoThread:
      refusal = "not starting the run: no worker thread could be created"
  if refusal.len > 0:
    destroyWalkTeam(s.team)
    s.team = WalkTeam()
    refuse(addr s.core, refusal)
  FilesRun(shared: s)

proc enqueueHelpers(s: ptr FilesRunShared, count: int) {.gcsafe.} =
  if count == 0 or isOver(addr s.core):
    return
  withLock s.pool.lock:
    for i in 0 ..< count:
      addRef(addr s.core)
      enqueueJob(s.pool, jkFilesHelp, s)
  if isOver(addr s.core):
    # The jobs may have dropped the run's helpers before these were queued.
    dropHelpers(s.pool, s)

proc resumeHelpers(s: ptr FilesRunShared) =
  ## Queues helpers for the work that is left once the caller has drained
  ## half of the queue.
  withLock s.core.lock:
    if s.core.queue.len > queueBatches div 2:
      return
    s.full.store(false)
  enqueueHelpers(s, resumeWalkTeam(addr s.team))

proc take*(run: FilesRun, max: int): seq[string] =
  ## Hands out up to `max` queued paths and never blocks. A non-positive
  ## `max` returns nothing.
  if run.shared == nil:
    return @[]
  result = takeCore(addr run.shared.core, max)
  if run.shared.full.load():
    resumeHelpers(run.shared)

proc wait*(run: FilesRun) =
  ## Blocks until `take` has paths to hand out or `state` no longer reports
  ## `rsRunning`, but about a millisecond at most (about 15 ms on Windows,
  ## whose timer is coarser), and may return sooner with neither changed.
  ## The jobs wake it only when the queue is half full or the run ends:
  ## waking it for every few paths would cost them more than the delay.
  if run.shared != nil:
    waitCore(addr run.shared.core)

proc state*(run: FilesRun): RunState =
  if run.shared == nil:
    return rsDone
  stateOf(addr run.shared.core)

proc refused*(run: FilesRun): bool =
  ## Whether the run never started: the pool was not initialized, or had no
  ## worker for it (none idle and the extra-worker limit reached, or no
  ## thread could be created). Such a run reports `rsDone` with nothing
  ## listed, as one that found nothing does, and its first diagnostic says
  ## why. A handle that `startFiles` did not return, such as a default one,
  ## is not refused.
  run.shared != nil and run.shared.core.refused

when defined(shirabeTestHooks):
  proc queuedHits*(run: SearchRun): tuple[hits, bytes: int] =
    ## Reports what the hits a search run holds for the caller count for, as
    ## `take` counts them, and their text, for tests.
    if run.shared == nil:
      return
    withLock run.shared.core.lock:
      result = (run.shared.core.queued, run.shared.core.queuedBytes)

  proc filesRunDebug*(run: FilesRun): tuple[batches, pending: int, cut: bool] =
    ## Reports queue state for deterministic concurrency tests.
    if run.shared == nil:
      return
    withLock run.shared.core.lock:
      result.batches = run.shared.core.queue.len
      result.pending = run.shared.core.pendingJobs
      result.cut = run.shared.core.cut

  proc parkedHelpers*(run: FilesRun): int =
    ## Reports the helpers that left until there is work and queue space.
    parkedJobs(run.shared.team)

proc diagnostics*(run: FilesRun): seq[Diagnostic] =
  ## Unreadable paths, a failed thread replacement, and similar messages;
  ## for a `refused` run, the first says why it did not start. A run
  ## reports `rsCut` or `rsStopped` without waiting for its other jobs, so
  ## messages from directories they were still listing may be added after
  ## that.
  if run.shared == nil:
    return @[]
  diagnosticsOf(addr run.shared.core)

proc warnings*(run: FilesRun): seq[string] =
  ## Problems the walk continued past, such as a broken global git config or
  ## an ignore file that cannot be read. They do not make the listing
  ## incomplete, but it may hold paths the lost rules would drop. Jobs still
  ## at work when the run is cut or stopped may add more.
  if run.shared == nil:
    return @[]
  warningsOf(addr run.shared.core)

proc stop*(run: FilesRun) =
  ## Raises the stop flag and wakes workers waiting for queue space or for a
  ## directory. Returns at once; a worker in an unresponsive file system is
  ## left behind and replaced on the next run.
  if run.shared != nil:
    stopFilesRun(run.shared)

proc settle*(run: FilesRun, timeoutMs: int): bool =
  ## Waits up to `timeoutMs` for the jobs still at work after the run was
  ## stopped or cut, so `diagnostics` and `warnings` hold their messages too.
  ## Tells whether they all ended; one stuck in an unresponsive file system
  ## does not. A timeout of about 31 years or more, such as `high(int)`,
  ## waits until they end. No new job starts in a run that is over.
  if run.shared == nil:
    return true
  settleCore(addr run.shared.core, timeoutMs)

proc newSearchRun(
    root: string, walk: WalkOptions, opts: SearchOptions
): ptr SearchRunShared =
  result = cast[ptr SearchRunShared](allocShared0(sizeof(SearchRunShared)))
  initLock(result.core.lock)
  initCond(result.core.cond)
  result.core.readyMonotonic = initWaitCond(result.core.ready)
  result.core.refs.store(1) # The handle's reference
  result.root = root
  result.walkOpts = walk
  result.searchOpts = opts
  result.maxHits = opts.maxHits

proc startSearchRun(
    pool: Pool,
    root: string,
    walk: WalkOptions,
    opts: SearchOptions,
    format: HitFormat,
    printing: bool,
): SearchRun {.raises: [PatternError, ValueError].} =
  discard newMatcher(opts)
  let overrides = parseOverrides(walk.globs)
  let s = newSearchRun(root, walk, opts)
  s.overrides = overrides
  s.printing = printing
  s.format = format
  if pool.shared == nil:
    refuse(addr s.core, "the pool is not initialized")
    return SearchRun(shared: s)

  let helpers =
    if walk.sorted:
      0
    else:
      pool.shared.capacity - 1
  s.inline = helpers == 0
  s.team = newTeam(
    root,
    walk,
    s.overrides,
    helpers,
    addr s.core.stopFlag,
    searchSetup,
    s,
    queueFiles = true,
  )

  var refusal = ""
  withLock pool.shared.lock:
    case ensureWorkers(pool.shared, 1 + helpers)
    of woReady:
      for i in 0 .. helpers:
        addRef(addr s.core) # One for each job
      enqueueJob(pool.shared, jkSearch, s)
      for i in 0 ..< helpers:
        enqueueJob(pool.shared, jkSearchHelp, s)
    of woAtLimit:
      refusal = limitMessage()
    of woNoThread:
      refusal = "not starting the run: no worker thread could be created"
  if refusal.len > 0:
    destroyWalkTeam(s.team)
    s.team = WalkTeam()
    refuse(addr s.core, refusal)
  SearchRun(shared: s)

proc startSearch*(
    pool: Pool, root: string, walk: WalkOptions, opts: SearchOptions
): SearchRun {.raises: [PatternError, ValueError].} =
  ## Starts searching the files below `root`. Every thread of the pool walks
  ## part of the tree, stealing directories from the others, and the files
  ## found are shared out between them to search. Compiling the pattern here
  ## makes a bad one raise `PatternError` before any work starts; each job
  ## then compiles its own, as a matcher belongs to its thread. A glob in
  ## `walk.globs` that rg would refuse raises `GlobError` the same way.
  ## Nothing touches the file system here: the root, the ignore files above
  ## it and the global git config are read on the first job to start.
  ##
  ## `walk.sorted` makes the walk order, and with it the order of hits,
  ## deterministic: the run then walks and searches on one job. Without it,
  ## the order between files is unspecified; the hits of one file still
  ## come together and in line order. `opts.maxHits` caps the number of
  ## hits; a hit past it stops the run and reports `rsCut`, while exactly
  ## `maxHits` hits end as `rsDone`.
  ##
  ## A file that had hits before a chunk holding a NUL keeps them, and its
  ## last group sets `binaryStop`. The stop does not count against
  ## `maxHits`.
  startSearchRun(pool, root, walk, opts, HitFormat(), printing = false)

proc startPrintedSearch*(
    pool: Pool, root: string, walk: WalkOptions, opts: SearchOptions, format: HitFormat
): SearchRun {.raises: [PatternError, ValueError].} =
  ## `startSearch` for the CLI: the job that found a group of lines prints
  ## them in `format` into the group's `printed`, as `addHit` and
  ## `addBinaryStop` do, and leaves its `lines` empty. The thread that takes
  ## the groups then only writes bytes, where printing every line kept it
  ## behind the jobs on searches with many hits. A printed group counts for
  ## its lines in `take`, which hands it out whole even past `max`. Groups
  ## under `countLines` or `maxHits`, those of a run on one job (sorted, or
  ## on a pool of one thread), and those holding a line of `sendSize` bytes
  ## or more are not printed.
  startSearchRun(pool, root, walk, opts, format, printing = true)

proc take*(run: SearchRun, max: int): seq[FileHits] =
  ## Hands out up to `max` queued hits in groups and never blocks; a group
  ## without lines counts as one. A non-positive `max` returns nothing. The
  ## groups of one file come together and in line order, but the batches
  ## split them where `max` does, and a group too. A group a job printed
  ## (see `startPrintedSearch`) is not split: it goes whole, past `max` too.
  if run.shared == nil:
    return @[]
  takeCore(addr run.shared.core, max)

proc wait*(run: SearchRun) =
  ## As `wait` for a `FilesRun`, for hits.
  if run.shared != nil:
    waitCore(addr run.shared.core)

proc state*(run: SearchRun): RunState =
  if run.shared == nil:
    return rsDone
  stateOf(addr run.shared.core)

proc refused*(run: SearchRun): bool =
  ## As `refused` for a `FilesRun`, with no hits. A handle that
  ## `startSearch` did not return is not refused.
  run.shared != nil and run.shared.core.refused

proc diagnostics*(run: SearchRun): seq[Diagnostic] =
  ## Unreadable files, the matcher's step limit, a failed thread
  ## replacement, and similar messages; for a `refused` run, the first says
  ## why it did not start. A run reports `rsCut` or `rsStopped` without
  ## waiting for its other jobs, so messages of files they were still
  ## searching may be added after that.
  if run.shared == nil:
    return @[]
  diagnosticsOf(addr run.shared.core)

proc warnings*(run: SearchRun): seq[string] =
  ## Problems the search continued past, such as a broken global git config
  ## or an ignore file that cannot be read. They do not make the result
  ## incomplete.
  if run.shared == nil:
    return @[]
  warningsOf(addr run.shared.core)

proc stop*(run: SearchRun) =
  ## As `stop` for a `FilesRun`. The searcher sees the flag between files and
  ## between chunks.
  if run.shared != nil:
    stopSearchRun(run.shared)

proc settle*(run: SearchRun, timeoutMs: int): bool =
  ## As `settle` for a `FilesRun`: waits up to `timeoutMs` for the jobs still
  ## at work, and tells whether they all ended.
  if run.shared == nil:
    return true
  settleCore(addr run.shared.core, timeoutMs)
