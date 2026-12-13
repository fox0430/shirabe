## Ignore rules layered by directory.
##
## Walkers must ask about a directory before entering it: a `!` rule below an
## ignored directory never gets a chance to re-include anything, because the
## walker prunes the directory itself.
##
## The rules loaded for a directory never change. A stack keeps them in an
## arena as a chain of nodes; copying a stack copies the root path and a few
## pointers, counts a reference to the arena and to its nodes, and shares
## them, so a parallel walk can give each work item the ignore state it
## needs. A node no stack leads to any longer drops its rules at once, so a
## walk holds the rules of the directories it still works below, not of
## every directory it has entered.

import std/[algorithm, atomics, locks, options, os, pathnorm, strutils, syncio]
import ../diagnostic
import ./globset
from ./glob import nameStart
import ./readlimit
from ./gitconfig import EnvLookup, globalIgnorePath, platformWindows, systemEnv

export globset
export EnvLookup

type
  DirMarker* = enum
    ## A name `pushDir` looks for in a directory it enters.
    dmGit ## `.git`
    dmJj ## `.jj`
    dmGitignore ## `.gitignore`
    dmIgnore ## `.ignore`
    dmRgignore ## `.rgignore`

  IgnoreSource* = enum
    isGit ## `.gitignore`
    isGitExclude ## `.git/info/exclude`
    isGitGlobal ## `core.excludesFile` and the default global ignore file
    isDotIgnore ## `.ignore` and `.rgignore`

  PathBaseKind = enum
    bkRoot ## The path is already relative to the walk root
    bkUnder ## The base directory is below the walk root
    bkAbove ## The base directory is above the walk root

  PathBase = object
    ## How to turn a walk-relative path into a path relative to the
    ## directory that holds an ignore file.
    kind: PathBaseKind
    rel: string ## Directory below the walk root, slash-separated
    prefixLen: int
      ## Length of the walk root below the base directory, with a trailing
      ## `/`. That text is the tail of the stack's `abovePrefix`.

  RuleCost = object ## What ignore files count against the limits of a path.
    bytes: int
    rules: int
    matcher: int ## `matcherBytes` of the rules

  PathCost = object ## What a path counts against the limits: the rules in effect on it.
    named: RuleCost
      ## The files the caller named. They apply to every path, so every path
      ## counts them first.
    dot: RuleCost ## `.ignore` and `.rgignore` files along the path
    git: RuleCost
      ## The global file, `info/exclude` and `.gitignore` files of the
      ## repository the path is in. A nested repository replaces them, since
      ## the outer repository's rules stop applying there.

  StackBound = object
    ## A bound on what the files it covers charge a path of `L` bytes, as
    ## `WorkBound` bounds a file: `fixed` + `perByte` * `L` + `perSeen` *
    ## min(`L` + `extra`, 256). A file above the root reads the path after
    ## a prefix of at most `extra` bytes.
    fixed: int
    perByte: int
    perSeen: int
    extra: int
    unbounded: bool ## Some file is not compiled, so has no bound kept

  LevelNode = object ## One directory's ignore files. Immutable once filled.
    refs: Atomic[int] ## The stacks whose top it is and the levels whose parent it is
    parent: ptr LevelNode
    base: PathBase
    gitGeneration: int ## Repository generation the `.gitignore` belongs to
    gitignore: IgnoreRules
    ignore: IgnoreRules
    rgignore: IgnoreRules
    entered: PathCost ## What the path counted before this level
    startsRepo: bool
    bound: StackBound
      ## The bound of this level's files and its parents', `.gitignore` files
      ## counted even where another repository's rules apply

  RepoNode = object
    refs: Atomic[int]
      ## The stacks whose `repoTop` it is and the repositories whose parent
      ## it is
    parent: ptr RepoNode
    generation: int
    base: PathBase ## Repository root relative to the walk root
    exclude: IgnoreRules
    usesGlobal: bool
      ## The global rules fit the path's limits where it entered the
      ## repository, so they apply in it

  RulesBox = object
    ## An ignore file read once for a walk and shared by every stack of it:
    ## the global file, or a file the caller named.
    rules: IgnoreRules
    cost: RuleCost
      ## What the file counts. The global file's rules apply only inside a
      ## repository, so a path counts them only below one.
    path: string ## The file, for a message when it does not fit a path
    next: ptr RulesBox ## The next weaker named file

  IgnoreArena* = object
    ## Every node the stacks of a walk allocate. Stacks and the walk team
    ## hold references so copied stacks can share its nodes safely. A level
    ## or repository no stack leads to any longer is emptied and reused, so
    ## memory follows the directories some stack is still below, not the
    ## tree's directory count.
    lock: Lock
    refs: Atomic[int]
    levels: seq[ptr LevelNode]
    freeLevels: seq[ptr LevelNode]
      ## Levels no stack leads to any longer, emptied and ready to fill again.
    repos: seq[ptr RepoNode]
    freeRepos: seq[ptr RepoNode]
      ## Repositories no stack leads to, kept like `freeLevels`.
    boxes: seq[ptr RulesBox]
    globalOverReported: Atomic[bool]
      ## The global file did not fit a path and was reported; it is reported
      ## once a walk, not at every repository.
    when not defined(gcDestructors):
      keptLevels: seq[ref LevelNode]
      keptRepos: seq[ref RepoNode]
      keptBoxes: seq[ref RulesBox]

  IgnoreStack* = object
    ## The ignore state at one directory. A copy shares the nodes of its
    ## source and counts a reference to `top` and `repoTop`, which hold their
    ## parents in turn.
    active: bool
    root: string
    abovePrefix: string
      ## The walk root below its topmost ancestor, with a trailing `/`. The
      ## prefix of every base above the root is a tail of it, so a path is
      ## rewritten once for all of them.
    ignoreFiles: set[IgnoreSource]
    tracksRepos: bool
    top: ptr LevelNode
    rootLevel: ptr LevelNode ## Under `top`, which holds it
    repoTop: ptr RepoNode
    globalRules: ptr RulesBox
    namedRules: ptr RulesBox
      ## The strongest file the caller named; `next` leads to weaker ones
    cost: PathCost ## Rules in effect along the path to `top`
    nextGeneration: int
    arena: ptr IgnoreArena

const allIgnoreSources* = {isGit, isGitExclude, isGitGlobal, isDotIgnore}

proc `+`(a, b: RuleCost): RuleCost {.inline.} =
  RuleCost(
    bytes: a.bytes + b.bytes, rules: a.rules + b.rules, matcher: a.matcher + b.matcher
  )

proc `+=`(a: var RuleCost, b: RuleCost) {.inline.} =
  a.bytes += b.bytes
  a.rules += b.rules
  a.matcher += b.matcher

proc total(cost: PathCost): RuleCost {.inline.} =
  cost.named + cost.dot + cost.git

when defined(windows):
  proc isSep(ch: char): bool =
    ch == '\\' or ch == '/'

else:
  proc isSep(ch: char): bool =
    ch == '/'

proc stripTrailingSeparators(path: string): string =
  result = path
  while result.len > 1 and isSep(result[^1]):
    when defined(windows):
      # Keep a drive root such as `C:\`.
      if result.len == 3 and result[1] == ':':
        break
    result.setLen(result.len - 1)

when defined(windows):
  import std/winlean

  proc getFinalPathNameByHandleW(
    file: Handle, buffer: WideCString, size, flags: DWORD
  ): DWORD {.stdcall, dynlib: "kernel32", importc: "GetFinalPathNameByHandleW".}

  proc finalPathName(path: string): string =
    ## Resolves symlinks and junctions, which `expandFilename` leaves alone
    ## on Windows because `GetFullPathNameW` is purely lexical.
    let handle = createFileW(
      newWideCString(path),
      0,
      FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
      nil,
      OPEN_EXISTING,
      FILE_FLAG_BACKUP_SEMANTICS,
      0,
    )
    if handle == INVALID_HANDLE_VALUE:
      raiseOSError(osLastError(), path)
    defer:
      discard closeHandle(handle)
    var size = DWORD(260)
    while true:
      let buffer = newWideCString(int(size))
      let written = getFinalPathNameByHandleW(handle, buffer, size, 0)
      if written == 0:
        raiseOSError(osLastError(), path)
      if written < size:
        result = $buffer
        break
      size = written + 1
    # Drop the `\\?\` prefix that the call always adds.
    if result.startsWith("\\\\?\\UNC\\"):
      result = "\\\\" & result[8 .. ^1]
    elif result.startsWith("\\\\?\\"):
      result = result[4 .. ^1]

proc resolveRoot(path: string): string =
  ## The real path of an existing root. Raises `OSError` when it is missing.
  result = expandFilename(path)
  when defined(windows):
    result = finalPathName(result)

proc canonicalRoot(path: string, diagnostics: var seq[Diagnostic]): Option[string] =
  ## Returns none when not even an absolute path can be formed, for example
  ## when a relative root meets a deleted current directory.
  var resolved: string
  try:
    resolved = resolveRoot(path)
  except OSError:
    # A missing root is reported by the walk; still use a stable path for
    # reading the ignore files above it.
    try:
      resolved = absolutePath(path)
    except OSError as error:
      diagnostics.add "unable to resolve '" & path & "': " & error.msg
      return none(string)
  some(stripTrailingSeparators(resolved))

proc existsAny(path: string): bool =
  ## True when the path resolves to an existing entry of any kind, including
  ## FIFOs, sockets and device files. A dangling symlink does not count.
  try:
    discard getFileInfo(path, followSymlink = true)
    result = true
  except OSError:
    result = false

proc hasRepoMarker(dir: string): bool =
  existsAny(dir / ".git") or existsAny(dir / ".jj")

const allDirMarkers* = {low(DirMarker) .. high(DirMarker)}
  ## Every name, for a directory whose listing was not read whole.

proc noteDirMarker*(name: string, found: var set[DirMarker]) =
  ## Adds to `found` the marker `name` may be, whatever kind of entry it is.
  ## Letters are compared without case, so a file system that would open
  ## `.GitIgnore` for `.gitignore` still has it read. A dot name with
  ## anything past ASCII may be any of them on a file system that folds more
  ## than ASCII, as NTFS may, so it notes them all.
  if name.len < 3 or name[0] != '.':
    return
  for c in name:
    if ord(c) >= 0x80:
      found = allDirMarkers
      return
  case name.len
  of 3:
    if cmpIgnoreCase(name, ".jj") == 0:
      found.incl dmJj
  of 4:
    if cmpIgnoreCase(name, ".git") == 0:
      found.incl dmGit
  of 7:
    if cmpIgnoreCase(name, ".ignore") == 0:
      found.incl dmIgnore
  of 9:
    if cmpIgnoreCase(name, ".rgignore") == 0:
      found.incl dmRgignore
  of 10:
    if cmpIgnoreCase(name, ".gitignore") == 0:
      found.incl dmGitignore
  else:
    discard

proc samePrefix(path, prefix: string): bool =
  if path.len < prefix.len:
    return false
  when defined(windows):
    result = cmpPaths(path[0 ..< prefix.len], prefix) == 0
  else:
    result = path.startsWith(prefix)

proc pathWithin(path, ancestor: string): bool =
  ## True when `path` is `ancestor` itself or lies below it.
  if samePrefix(path, ancestor):
    if path.len == ancestor.len or isSep(ancestor[^1]):
      return true
    if path.len > ancestor.len and isSep(path[ancestor.len]):
      return true
  false

proc relativeSuffix(ancestor, root: string): string =
  ## Path of `root` relative to its ancestor, slash-separated.
  var start = ancestor.len
  while start < root.len and isSep(root[start]):
    inc start
  result = root[start .. ^1].replace(DirSep, '/')

proc needsSlashForm(path: string): bool =
  when defined(windows):
    if '\\' in path:
      return true
  path.len > 0 and path[^1] == '/'

proc slashForm(path: string): string =
  ## Turns a walker's path into the slash-separated form used for matching:
  ## native separators become `/` and trailing separators are dropped.
  result = path.replace(DirSep, '/')
  while result.len > 0 and result[^1] == '/':
    result.setLen(result.len - 1)

proc aboveBase(ancestor, root: string): PathBase =
  let suffix = relativeSuffix(ancestor, root)
  if suffix.len == 0:
    PathBase(kind: bkRoot)
  else:
    PathBase(kind: bkAbove, prefixLen: suffix.len + 1)

when defined(gcDestructors):
  # ORC and ARC share one heap, so the nodes live outside it and any thread
  # of a walk team may free them.
  template newNode(T: typedesc, kept: untyped): ptr T =
    cast[ptr T](allocShared0(sizeof(T)))

  template freeNode(node: pointer) =
    deallocShared(node)

  proc allocArena(): ptr IgnoreArena =
    cast[ptr IgnoreArena](allocShared0(sizeof(IgnoreArena)))

  proc deallocArena(arena: ptr IgnoreArena) =
    deallocShared(arena)

else:
  # The collectors of refc and markAndSweep do not trace shared memory and
  # would free the rules a node holds, so the arena is a collected object
  # kept as a root and it holds its nodes. It lives in the heap of the thread
  # that created it, so it must not leave that thread.
  template newNode(T: typedesc, kept: untyped): ptr T =
    var node: ref T
    new(node)
    kept.add node
    cast[ptr T](node)

  template freeNode(node: pointer) =
    discard

  proc allocArena(): ptr IgnoreArena =
    var arena: ref IgnoreArena
    new(arena)
    GC_ref(arena)
    cast[ptr IgnoreArena](arena)

  proc deallocArena(arena: ptr IgnoreArena) =
    arena.keptLevels = @[]
    arena.keptRepos = @[]
    arena.keptBoxes = @[]
    GC_unref(cast[ref IgnoreArena](arena))

proc newIgnoreArena*(): ptr IgnoreArena =
  ## Creates an arena. Only ORC and ARC let the arena and the stacks using
  ## it cross threads; under any other memory manager they stay on the
  ## thread that created the arena.
  result = allocArena()
  initLock(result.lock)
  result.refs.store(1)

proc freeIgnoreArena*(arena: ptr IgnoreArena) =
  ## Releases one reference and frees the arena after its last stack or team
  ## lets go of it.
  if arena == nil or fetchSub(arena.refs, 1) != 1:
    return
  for node in arena.levels:
    node.parent = nil
    node.base = PathBase()
    node.gitignore = IgnoreRules()
    node.ignore = IgnoreRules()
    node.rgignore = IgnoreRules()
    freeNode(node)
  for repo in arena.repos:
    repo.parent = nil
    repo.base = PathBase()
    repo.exclude = IgnoreRules()
    freeNode(repo)
  for box in arena.boxes:
    box.rules = IgnoreRules()
    box.path = ""
    box.next = nil
    freeNode(box)
  arena.levels = @[]
  arena.freeLevels = @[]
  arena.repos = @[]
  arena.freeRepos = @[]
  arena.boxes = @[]
  deinitLock(arena.lock)
  deallocArena(arena)

proc retainArena(arena: ptr IgnoreArena) =
  if arena != nil:
    discard fetchAdd(arena.refs, 1)

when defined(shirabeTestHooks):
  proc levelCount*(arena: ptr IgnoreArena): int =
    ## Reports how many levels an arena holds.
    if arena == nil: 0 else: arena.levels.len

  proc isActive*(stack: IgnoreStack): bool =
    ## Reports whether a stack matches paths at all.
    stack.active

  proc repoCount*(stack: IgnoreStack): int =
    ## Reports how many repositories a stack's arena holds.
    if stack.arena == nil: 0 else: stack.arena.repos.len

  proc boxCount*(arena: ptr IgnoreArena): int =
    ## Reports how many rule boxes an arena holds.
    if arena == nil: 0 else: arena.boxes.len

proc add(bound: var StackBound, rules: IgnoreRules, base: PathBase) =
  ## Adds a file to `bound`, which then also bounds what `matchRules`
  ## charges for its base.
  if rules.patterns.len == 0:
    return
  if not rules.isCompiled:
    bound.unbounded = true
    return
  let b = rules.workBound
  bound.perByte += b.perByte
  bound.perSeen += b.perSeen
  bound.fixed += b.fixed
  case base.kind
  of bkRoot:
    discard
  of bkAbove:
    bound.fixed += b.perByte * base.prefixLen
    bound.extra = max(bound.extra, base.prefixLen)
  of bkUnder:
    bound.fixed += base.rel.len

proc seal(level: ptr LevelNode) =
  ## Finds the level's `bound` once its files are in place.
  level.bound =
    if level.parent != nil:
      level.parent.bound
    else:
      StackBound()
  level.bound.add(level.rgignore, level.base)
  level.bound.add(level.ignore, level.base)
  level.bound.add(level.gitignore, level.base)

proc resetLevel(level: ptr LevelNode) =
  ## Empties a level a stack left, so it can be filled for another
  ## directory. Anything left behind would otherwise leak into the next
  ## directory's rules.
  level.parent = nil
  level.base = PathBase()
  level.gitGeneration = -1
  level.gitignore = IgnoreRules()
  level.ignore = IgnoreRules()
  level.rgignore = IgnoreRules()
  level.entered = PathCost()
  level.startsRepo = false
  level.bound = StackBound()

proc resetRepo(repo: ptr RepoNode) =
  ## Empties a repository a stack left, as `resetLevel` does a level.
  repo.parent = nil
  repo.generation = -1
  repo.base = PathBase()
  repo.exclude = IgnoreRules()
  repo.usesGlobal = false

proc retain(node: ptr LevelNode | ptr RepoNode) {.inline.} =
  if node != nil:
    discard fetchAdd(node.refs, 1)

proc release(arena: ptr IgnoreArena, level: ptr LevelNode) =
  ## Lets go of one reference to `level`. A level no one leads to any longer
  ## drops its rules and is kept for reuse, and lets go of its parent.
  var level = level
  while level != nil and fetchSub(level.refs, 1) == 1:
    let parent = level.parent
    resetLevel(level)
    withLock arena.lock:
      arena.freeLevels.add level
    level = parent

proc release(arena: ptr IgnoreArena, repo: ptr RepoNode) =
  ## Lets go of one reference to `repo`, as the level's `release` does.
  var repo = repo
  while repo != nil and fetchSub(repo.refs, 1) == 1:
    let parent = repo.parent
    resetRepo(repo)
    withLock arena.lock:
      arena.freeRepos.add repo
    repo = parent

proc releaseStack(stack: var IgnoreStack) =
  let arena = stack.arena
  if arena != nil:
    release(arena, stack.top)
    release(arena, stack.repoTop)
  stack.active = false
  stack.root = ""
  stack.abovePrefix = ""
  stack.ignoreFiles = {}
  stack.tracksRepos = false
  stack.top = nil
  stack.rootLevel = nil
  stack.repoTop = nil
  stack.globalRules = nil
  stack.namedRules = nil
  stack.cost = PathCost()
  stack.nextGeneration = 0
  stack.arena = nil
  if arena != nil:
    freeIgnoreArena(arena)

proc `=destroy`(stack: var IgnoreStack) =
  releaseStack(stack)

proc `=copy`(dest: var IgnoreStack, src: IgnoreStack) =
  if addr(dest) == addr(src):
    return
  `=destroy`(dest)
  dest.active = src.active
  dest.root = src.root
  dest.abovePrefix = src.abovePrefix
  dest.ignoreFiles = src.ignoreFiles
  dest.tracksRepos = src.tracksRepos
  dest.top = src.top
  dest.rootLevel = src.rootLevel
  dest.repoTop = src.repoTop
  dest.globalRules = src.globalRules
  dest.namedRules = src.namedRules
  dest.cost = src.cost
  dest.nextGeneration = src.nextGeneration
  dest.arena = src.arena
  retainArena(dest.arena)
  retain(dest.top)
  retain(dest.repoTop)

proc closeIgnoreStack*(stack: var IgnoreStack) =
  ## Detaches a stack from its arena. Other copies remain valid, and an arena
  ## supplied by the caller stays alive until that caller releases it.
  releaseStack(stack)

proc allocLevel(arena: ptr IgnoreArena, parent: ptr LevelNode): ptr LevelNode =
  ## A level under `parent`, with the one reference of the stack it becomes
  ## the top of. That stack's reference to `parent` passes to the level.
  withLock arena.lock:
    if arena.freeLevels.len > 0:
      result = arena.freeLevels.pop()
    else:
      result = newNode(LevelNode, arena.keptLevels)
      arena.levels.add result
  result.parent = parent
  result.refs.store(1)

proc allocRepo(arena: ptr IgnoreArena, parent: ptr RepoNode): ptr RepoNode =
  ## A repository under `parent`, as `allocLevel` makes a level.
  withLock arena.lock:
    if arena.freeRepos.len > 0:
      result = arena.freeRepos.pop()
    else:
      result = newNode(RepoNode, arena.keptRepos)
      arena.repos.add result
  result.parent = parent
  result.refs.store(1)

proc allocRulesBox(arena: ptr IgnoreArena): ptr RulesBox =
  withLock arena.lock:
    result = newNode(RulesBox, arena.keptBoxes)
    arena.boxes.add result

proc freeRulesBoxes(arena: ptr IgnoreArena, boxes: openArray[ptr RulesBox]) =
  ## Takes boxes out of the arena and frees them. Only a stack that failed
  ## to build calls this, for boxes no other stack has seen.
  withLock arena.lock:
    for box in boxes:
      let at = arena.boxes.find(box)
      if at >= 0:
        arena.boxes.del(at)
      when not defined(gcDestructors):
        for i in 0 ..< arena.keptBoxes.len:
          if cast[ptr RulesBox](arena.keptBoxes[i]) == box:
            arena.keptBoxes.del(i)
            break
  for box in boxes:
    box.rules = IgnoreRules()
    box.path = ""
    box.next = nil
    freeNode(box)

const
  maxIgnoreFileBytes = 8 * 1024 * 1024
    ## Most bytes read of an ignore file or another git file.
  maxIgnoreLineBytes = 4 * 1024
    ## Longest line an ignore file may hold, counted up to a NUL and without
    ## a trailing CR or the trailing spaces git drops; a comment never counts.
    ## A longer line is skipped and reported; no real pattern comes near this.

proc bytesText(bytes: int): string =
  ## A byte count as a person reads it, for a diagnostic.
  if bytes mod (1024 * 1024) == 0:
    $(bytes div (1024 * 1024)) & " MiB"
  elif bytes mod 1024 == 0:
    $(bytes div 1024) & " KiB"
  else:
    $bytes & " bytes"

proc readTextFile(
    path: string,
    diagnostics: var seq[Diagnostic],
    what = "file",
    noFollow = false,
    named = false,
): Option[string] =
  ## Reads a regular file of at most `maxIgnoreFileBytes`. Anything else at the path,
  ## a path that cannot even be looked at, and with `noFollow` a link, is
  ## skipped silently, unless the caller `named` the file: then nothing there
  ## or a directory is reported as unreadable too, and a FIFO or a device is
  ## read as well. A file that holds more is skipped and reported.
  var file: File
  var error: OSErrorCode
  case openRegularFile(path, noFollow, file, error, special = named)
  of openOk:
    discard
  of openMissing:
    if named:
      var reason = osErrorMsg(error).strip(leading = false)
      if reason.len == 0:
        reason = "not found"
      diagnostics.add "unable to read '" & path & "': " & reason
    return none(string)
  of openDirectory:
    if named:
      diagnostics.add "unable to read '" & path & "': it is a directory"
    return none(string)
  of openNotRegular:
    if named:
      diagnostics.add "unable to read '" & path & "': not a regular file"
    return none(string)
  of openSymlink:
    return none(string)
  of openFailed:
    when not defined(windows):
      if not named and not existsAny(path):
        # Nothing can be seen there, as in a directory that can be listed
        # but not searched. rg checks `Path::exists` before it opens such a
        # file, which is false on any stat error, so it is quiet whatever
        # the error; it skips that check on Windows and reports there.
        return none(string)
    var reason = osErrorMsg(error).strip(leading = false)
    if reason.len == 0:
      reason = "cannot open"
    diagnostics.add "unable to read '" & path & "': " & reason
    return none(string)
  defer:
    close(file)
  var content: string
  try:
    if not readAllAtMost(file, maxIgnoreFileBytes, content):
      diagnostics.add what & " too large: '" & path & "' (over " &
        bytesText(maxIgnoreFileBytes) & "); skipped"
      return none(string)
  except IOError as error:
    diagnostics.add "unable to read '" & path & "': " & error.msg
    return none(string)
  some(content)

const
  maxPathIgnoreBytes = 64 * 1024 * 1024
    ## Most bytes of rule lines one path may have in effect, as
    ## `parseIgnoreFileAtMost` counts them; blank lines and comments do not
    ## count.
    ## The limits belong to a path, not to a walk, so every walker applies
    ## the same rules to the same path.
  maxPathIgnoreRules = 1_000_000
    ## Most ignore rules one path may have in effect. A rule costs more memory
    ## than its line, so short lines are held to this rather than to the byte
    ## limit.
  maxPathMatcherBytes = 16 * 1024
    ## Most `matcherBytes` the rules in effect on one path may hold. The
    ## matcher's work on a path grows with them, so this keeps a hostile file
    ## from taking long over every path. Real ignore files hold a few KiB at
    ## most; a compare decides most patterns and counts for nothing.

when defined(shirabeTestHooks):
  var pathIgnoreBytesLimit* = 0
    ## Test hook: lowers the path's byte limit so a small tree reaches it.
    ## Zero keeps the built-in limit.
  var pathIgnoreRulesLimit* = 0
    ## Test hook: lowers the path's rule limit, as `pathIgnoreBytesLimit` does.
  var pathMatcherBytesLimit* = 0
    ## Test hook: lowers the path's limit on `matcherBytes`, as
    ## `pathIgnoreBytesLimit` does.

proc ignoreBytesLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if pathIgnoreBytesLimit > 0: pathIgnoreBytesLimit else: maxPathIgnoreBytes
  else:
    maxPathIgnoreBytes

proc ignoreRulesLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if pathIgnoreRulesLimit > 0: pathIgnoreRulesLimit else: maxPathIgnoreRules
  else:
    maxPathIgnoreRules

proc matcherBytesLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if pathMatcherBytesLimit > 0: pathMatcherBytesLimit else: maxPathMatcherBytes
  else:
    maxPathMatcherBytes

proc overLimit(cost: RuleCost): bool {.inline.} =
  cost.bytes > ignoreBytesLimit() or cost.rules > ignoreRulesLimit() or
    cost.matcher > matcherBytesLimit()

proc limitText(): string =
  ## The limits as a person reads them, for a diagnostic.
  bytesText(ignoreBytesLimit()) & ", " & $ignoreRulesLimit() & " rules or " &
    bytesText(matcherBytesLimit()) & " of wildcard patterns"

proc limitMessage(path: string): string =
  "ignore rules over the limit for one path (" & limitText() & "): '" & path &
    "'; skipped"

type LoadedRules = object
  rules: Option[IgnoreRules]
  cost: RuleCost ## What the rules count along the path; zero if none loaded

proc loadRules(
    path: string,
    skipSymlink: bool,
    diagnostics: var seq[Diagnostic],
    used: RuleCost,
    named = false,
): LoadedRules =
  ## Reads and parses an ignore file, charging it to `used`, the rules
  ## already in effect along the path. A file that would take the path past
  ## its limits is dropped like an unreadable one. Only the lines that make
  ## rules count against the path: blank lines and comments hold nothing
  ## that applies, so a file of them alone counts for nothing. The file is
  ## read up to the size limit of any one file, but the parse stops as soon
  ## as its rules overrun the rule count or bytes the path has left, so a
  ## path with no such room does not build rules only to drop them. The
  ## wildcard pattern limit is checked only once the rules are built.
  ## `named` is passed on to `readTextFile`.
  let content = readTextFile(
    path, diagnostics, what = "ignore file", noFollow = skipSymlink, named = named
  )
  if content.isNone:
    return
  var tooLongLines, ruleBytes = 0
  var rules = parseIgnoreRulesAtMost(
    content.get,
    max(0, ignoreRulesLimit() - used.rules),
    maxIgnoreLineBytes,
    tooLongLines,
    max(0, ignoreBytesLimit() - used.bytes),
    ruleBytes,
  )
  if rules.isNone:
    diagnostics.add limitMessage(path)
    return
  let cost =
    RuleCost(bytes: ruleBytes, rules: rules.get.len, matcher: rules.get.matcherBytes)
  if overLimit(used + cost):
    diagnostics.add limitMessage(path)
    return
  # Only for a file that is kept: when it is dropped, its lines all go.
  if tooLongLines > 0:
    diagnostics.add "ignore line too long (over " & $maxIgnoreLineBytes & " bytes): '" &
      path & "'; " & $tooLongLines & " line(s) skipped"
  rules.get.compile
  result.cost = cost
  result.rules = move rules

proc loadInto(
    nodeRules: var IgnoreRules,
    path: string,
    skipSymlink: bool,
    diagnostics: var seq[Diagnostic],
    used: RuleCost,
): RuleCost =
  ## Fills a node's rules from an ignore file. An absent or unreadable file
  ## leaves the rules empty, which matches nothing. Returns what the rules
  ## count along the path.
  var loaded = loadRules(path, skipSymlink, diagnostics, used)
  if loaded.rules.isSome:
    nodeRules = move loaded.rules.get
  loaded.cost

type GlobalRules* = object
  ## The global ignore file, located and read once. Its rules are read with
  ## `rules`; a value with other rules is built with `initGlobalRules`, so
  ## the bytes read from a file never stand for rules that did not come
  ## from it.
  rules: Option[IgnoreRules] ## None when git names no file or it is absent
  diagnostics*: seq[Diagnostic]
    ## Problems with the git config or the ignore file it names. The walk
    ## goes on without the rules that could not be read.
  bytes: int ## The bytes of the rule lines `loadRules` charged for the file
  path: string ## The file `rules` came from

proc rules*(global: GlobalRules): Option[IgnoreRules] =
  ## The global rules; none when git names no file or it is absent.
  global.rules

proc cost(global: GlobalRules): RuleCost =
  ## What the rules count on a path inside a repository. Rules read from a
  ## file are charged the bytes they were read at; rules from
  ## `initGlobalRules`, the bytes of their patterns written one line each.
  if global.rules.isNone or global.rules.get.len == 0:
    return
  var bytes = global.bytes
  if global.path.len == 0:
    for pattern in global.rules.get.patterns:
      bytes += pattern.text.len + ord(pattern.negated) + ord(pattern.dirOnly) + 1
  RuleCost(
    bytes: bytes, rules: global.rules.get.len, matcher: global.rules.get.matcherBytes
  )

proc initGlobalRules*(
    rules: Option[IgnoreRules], diagnostics: seq[Diagnostic] = @[]
): GlobalRules =
  ## Global rules with no file behind them. They count along a path as
  ## their patterns written one line each. Rules that fit no path are left
  ## uncompiled, as they never apply.
  result = GlobalRules(rules: rules, diagnostics: diagnostics)
  if result.rules.isSome and not overLimit(result.cost):
    result.rules.get.compile

proc loadGlobalRules*(
    env: EnvLookup = systemEnv(), windows: bool = platformWindows
): GlobalRules =
  ## Finds the global ignore file the way git does and reads it. `env` is
  ## the environment git would see; one without `GIT_CONFIG_NOSYSTEM` still
  ## reads `/etc/gitconfig` outside Windows.
  let resolved = globalIgnorePath(env, windows)
  result.diagnostics = resolved.diagnostics
  if resolved.path.isSome:
    let loaded = loadRules(
      resolved.path.get,
      skipSymlink = false,
      diagnostics = result.diagnostics,
      used = RuleCost(),
    )
    result.rules = loaded.rules
    result.bytes = loaded.cost.bytes
    result.path = resolved.path.get

proc trimGitPathValue(value: string): string =
  ## Cleans a path read from a git metadata file the way git does: a NUL
  ## ends it and only trailing CR and LF bytes are removed.
  result = value
  let nul = result.find('\0')
  if nul >= 0:
    result.setLen(nul)
  while result.len > 0 and result[^1] in {'\r', '\n'}:
    result.setLen(result.len - 1)

proc parseGitDirFile(content: string): Option[string] =
  ## Reads `gitdir: <path>` from a `.git` file. The path is the rest of the
  ## file after the prefix, cleaned by `trimGitPathValue`.
  const prefix = "gitdir: "
  if content.len <= prefix.len or not content.startsWith(prefix):
    return none(string)
  let value = trimGitPathValue(content[prefix.len .. ^1])
  if value.len == 0:
    return none(string)
  some(value)

proc gitDirOf(worktree: string, diagnostics: var seq[Diagnostic]): Option[string] =
  ## Finds the git directory of `worktree`. A `.git` file is resolved
  ## relative to the directory containing it.
  let marker = worktree / ".git"
  if dirExists(marker):
    return some(marker)
  let content = readTextFile(marker, diagnostics)
  if content.isNone:
    return none(string)
  let target = parseGitDirFile(content.get)
  if target.isNone:
    return none(string)
  var path = target.get
  if not path.isAbsolute:
    path = worktree / path
  path = pathnorm.normalizePath(path)
  if not dirExists(path):
    return none(string)
  some(path)

proc commonGitDir(gitDir: string, diagnostics: var seq[Diagnostic]): string =
  ## Follows `commondir` for worktrees and returns the directory whose
  ## `info/exclude` applies.
  result = gitDir
  let commonFile = gitDir / "commondir"
  let content = readTextFile(commonFile, diagnostics)
  if content.isNone:
    return
  var value = trimGitPathValue(content.get)
  if value.len == 0:
    return
  if not value.isAbsolute:
    value = gitDir / value
  result = pathnorm.normalizePath(value)

proc readRepoExclude(
    worktree: string, diagnostics: var seq[Diagnostic], used: RuleCost
): LoadedRules =
  let gitDir = gitDirOf(worktree, diagnostics)
  if gitDir.isNone:
    return
  let exclude = commonGitDir(gitDir.get, diagnostics) / "info" / "exclude"
  loadRules(exclude, skipSymlink = false, diagnostics, used)

proc enterRepoGlobal(
    cost: var PathCost,
    global: ptr RulesBox,
    arena: ptr IgnoreArena,
    problems: var seq[Diagnostic],
): bool =
  ## Starts the git rules of a repository the path enters with the global
  ## file, the first of them to be charged. When the global file does not
  ## fit what the path has left, its rules are left out in that repository
  ## like any file over the limit, and reported once a walk. Tells whether
  ## they apply.
  cost.git = RuleCost()
  if global == nil:
    return true
  if overLimit(cost.total + global.cost):
    if arena == nil or not arena.globalOverReported.exchange(true):
      let named =
        if global.path.len > 0:
          ": '" & global.path & "'"
        else:
          ""
      problems.add "global ignore file over the limit for one path (" & limitText() & ")" &
        named & "; left out in each repository it does not fit"
    return false
  cost.git = global.cost
  true

type IgnoreWarning* = proc(message: string) {.closure, gcsafe.}
  ## Receives a problem that only drops ignore rules or globs. It is called on
  ## the thread that reads the directory concerned, while it enters the
  ## directory or decides its entries.

proc reportProblems(
    problems: seq[Diagnostic], diagnostics: var seq[Diagnostic], warn: IgnoreWarning
) =
  for message in problems:
    if warn == nil:
      diagnostics.add message
    else:
      warn($message)

proc readsDirFiles*(stack: IgnoreStack): bool =
  ## Whether entering a directory may read files in it: an ignore file, or
  ## the `.git` or `.jj` that starts a repository.
  stack.active and stack.ignoreFiles != {}

proc pushDir*(
    stack: var IgnoreStack,
    rel: string,
    diagnostics: var seq[Diagnostic],
    skipEmpty = false,
    warn: IgnoreWarning = nil,
    present: set[DirMarker] = allDirMarkers,
    dir = "",
) =
  ## Enters a directory below the root. `rel` is relative to the root and
  ## may use native separators; the root itself is entered by the constructor.
  ## With `skipEmpty`, a directory that adds no rules of its own is not
  ## recorded, so a caller that never pops it keeps only the levels that
  ## matter. An ignore file or git file that cannot be read, is over 8 MiB,
  ## or would take the rules in effect on the path past 64 MiB of rule
  ## lines, a million rules or 16 KiB of wildcard patterns only drops its
  ## rules; the message goes to `warn`, or to `diagnostics` without one.
  ## `present` holds the names the directory's listing showed; the others
  ## are not looked for. `dir`, when given, is read from instead of `rel`
  ## below the root: a walk that follows links passes a path with no link in
  ## it, which opens where `rel` may cross too many.
  if not stack.active:
    return
  let relSlash = slashForm(rel)
  let absPath =
    if relSlash.len == 0:
      stack.root
    elif present == {}:
      # Nothing is looked for, so the path is not built.
      ""
    elif dir.len > 0:
      dir
    else:
      stack.root / relSlash.replace('/', DirSep)
  let base =
    if relSlash.len == 0:
      PathBase(kind: bkRoot)
    else:
      PathBase(kind: bkUnder, rel: relSlash)

  var problems: seq[Diagnostic]
  var cost = stack.cost
  # The repository is read into locals and allocated only once nothing more
  # can raise (`warn` may), so a raise leaves no node behind.
  let startsRepo =
    stack.tracksRepos and (
      (dmGit in present and existsAny(absPath / ".git")) or
      (dmJj in present and existsAny(absPath / ".jj"))
    )
  var usesGlobal = false
  var exclude: IgnoreRules
  if startsRepo:
    # The repository's own git rules replace the outer one's.
    usesGlobal = enterRepoGlobal(cost, stack.globalRules, stack.arena, problems)
    if isGitExclude in stack.ignoreFiles:
      var loaded = readRepoExclude(absPath, problems, cost.total)
      if loaded.rules.isSome:
        exclude = move loaded.rules.get
      cost.git += loaded.cost

  let gitGeneration =
    if startsRepo:
      stack.nextGeneration
    elif stack.repoTop != nil:
      stack.repoTop.generation
    else:
      -1

  var gitignore, ignore, rgignore: IgnoreRules
  if gitGeneration >= 0 and isGit in stack.ignoreFiles and dmGitignore in present:
    cost.git += loadInto(gitignore, absPath / ".gitignore", true, problems, cost.total)
  if isDotIgnore in stack.ignoreFiles:
    if dmIgnore in present:
      cost.dot += loadInto(ignore, absPath / ".ignore", false, problems, cost.total)
    if dmRgignore in present:
      cost.dot += loadInto(rgignore, absPath / ".rgignore", false, problems, cost.total)
  reportProblems(problems, diagnostics, warn)
  if skipEmpty and not startsRepo and gitignore.len == 0 and ignore.len == 0 and
      rgignore.len == 0:
    # Files of comments only are not kept, so they count for nothing.
    return

  var repo: ptr RepoNode
  if startsRepo:
    repo = allocRepo(stack.arena, stack.repoTop)
    repo.generation = gitGeneration
    inc stack.nextGeneration
    repo.base = base
    repo.usesGlobal = usesGlobal
    repo.exclude = move exclude
  let level = allocLevel(stack.arena, stack.top)
  level.base = base
  level.gitGeneration = gitGeneration
  level.gitignore = gitignore
  level.ignore = ignore
  level.rgignore = rgignore
  level.entered = stack.cost
  level.seal
  stack.cost = cost
  if repo != nil:
    stack.repoTop = repo
    level.startsRepo = true
  stack.top = level

proc readRoot*(stack: IgnoreStack): string =
  ## The root the stack reads below, canonical when it could be resolved.
  stack.root

proc popDir*(stack: var IgnoreStack) =
  ## Leaves the most recently entered directory. The root stays entered.
  ## A level or repository no other stack leads to is kept for reuse, so a
  ## one-threaded walk allocates only as deep as the tree goes and counts
  ## only the rules in effect on its path.
  if not stack.active or stack.top == nil or stack.top == stack.rootLevel:
    return
  let level = stack.top
  stack.cost = level.entered
  if level.startsRepo and stack.repoTop != nil:
    let repo = stack.repoTop
    stack.repoTop = repo.parent
    retain(stack.repoTop)
    release(stack.arena, repo)
  stack.top = level.parent
  retain(stack.top)
  release(stack.arena, level)

proc newIgnoreStack*(
    root: string,
    ignoreFiles: set[IgnoreSource],
    diagnostics: var seq[Diagnostic],
    env: EnvLookup = systemEnv(),
    windows: bool = platformWindows,
    global: Option[GlobalRules] = none(GlobalRules),
    arena: ptr IgnoreArena = nil,
    warn: IgnoreWarning = nil,
    ignoreFilePaths: openArray[string] = [],
): IgnoreStack =
  ## Reads the ignore files above `root` and enters `root` itself. All paths
  ## are canonicalized first, so a symlinked root uses its real parents.
  ## `global` carries a `loadGlobalRules` result the caller already loaded
  ## once, or rules built with `initGlobalRules`; its diagnostics then belong
  ## to the caller, and neither the config nor the ignore file is read again.
  ## Loaded rules count along a path as the bytes read from the file, built
  ## ones as their patterns written one line each. Problems with ignore files go to
  ## `warn`, as in `pushDir`.
  ##
  ## `ignoreFilePaths` names more ignore files, as rg's `--ignore-file` does,
  ## whatever `ignoreFiles` holds. Their patterns count from `root`, in and
  ## out of repositories, and lose to every other ignore file; a later file
  ## wins over an earlier one. A relative path is resolved from the current
  ## directory. One that cannot be read, a missing one included, is reported
  ## and left out. A named FIFO is waited on until a writer opens it, as rg
  ## does, and nothing stops that wait.
  ##
  ## `arena` lets stacks a caller builds share one arena, as a parallel
  ## walk does; the arena outlives them until the caller releases it.
  ## Without it the stack owns an arena reference; copies retain
  ## it, and the last destruction or `closeIgnoreStack` releases it. Under
  ## a memory manager other than ORC and ARC, the stack and its copies stay
  ## on the thread that created the arena.
  result.ignoreFiles = ignoreFiles
  result.active = ignoreFiles != {} or ignoreFilePaths.len > 0
  result.arena = arena
  if not result.active:
    retainArena(result.arena)
    result.root = root
    return
  if result.arena == nil:
    result.arena = newIgnoreArena()
  else:
    retainArena(result.arena)
  var ready = false
  defer:
    if not ready:
      # `warn` may raise. The boxes this call made are known to no other
      # stack, and the arena frees boxes only with itself, so they are freed
      # here rather than left to pile up in a shared arena.
      var made: seq[ptr RulesBox]
      var box = result.namedRules
      while box != nil:
        made.add box
        box = box.next
      if result.globalRules != nil:
        made.add result.globalRules
      freeRulesBoxes(result.arena, made)
      result.namedRules = nil
      result.globalRules = nil
      releaseStack(result)
  let canonical = canonicalRoot(root, diagnostics)
  # Without an absolute root the ancestors are unknown, so only the root's
  # own ignore files are read.
  result.root = canonical.get(root)

  result.tracksRepos =
    isGit in ignoreFiles or isGitExclude in ignoreFiles or isGitGlobal in ignoreFiles

  var ancestors: seq[string]
  var current =
    if canonical.isSome:
      parentDir(result.root)
    else:
      ""
  while current.len > 0 and current != result.root:
    ancestors.add current
    let next = parentDir(current)
    if next == current:
      break
    current = next
  ancestors.reverse()
  if ancestors.len > 0:
    result.abovePrefix = relativeSuffix(ancestors[0], result.root) & "/"

  var repoAbs = ""
  if result.tracksRepos:
    if hasRepoMarker(result.root):
      repoAbs = result.root
    else:
      for i in countdown(ancestors.high, 0):
        if hasRepoMarker(ancestors[i]):
          repoAbs = ancestors[i]
          break

  var problems: seq[Diagnostic]
  result.nextGeneration = 1

  # The named files apply to every path, so every path counts them first, in
  # the order given. The chain starts at the last one, the strongest.
  for path in ignoreFilePaths:
    if path.contains('\0'):
      problems.add "unable to read '" & path & "': the path contains a NUL byte"
      continue
    var loaded =
      loadRules(path, skipSymlink = false, problems, result.cost.total, named = true)
    if loaded.rules.isSome and loaded.rules.get.len > 0:
      let box = allocRulesBox(result.arena)
      box.rules = move loaded.rules.get
      box.next = result.namedRules
      result.namedRules = box
    result.cost.named += loaded.cost
  if ignoreFiles == {} and result.namedRules == nil:
    # No named file gave a rule, so the stack has nothing to match, as one
    # with no ignore files at all.
    reportProblems(problems, diagnostics, warn)
    result.active = false
    result.root = root
    ready = true
    return

  # The global file is read once here. A path counts it from where it
  # enters a repository, the only place its rules apply (see `pushDir`).
  if isGitGlobal in ignoreFiles:
    var loaded: GlobalRules
    if global.isSome:
      loaded = global.get
    else:
      loaded = loadGlobalRules(env, windows)
      problems.add loaded.diagnostics
    if loaded.rules.isSome:
      let box = allocRulesBox(result.arena)
      # The cost is read from the rules, so it is taken before they move.
      box.cost = loaded.cost
      box.path = loaded.path
      box.rules = move loaded.rules.get
      result.globalRules = box

  for ancestor in ancestors:
    if ancestor == repoAbs:
      # The repository is charged where the path enters it, in the order
      # `pushDir` uses, as a walk that starts above it would.
      let repo = allocRepo(result.arena, nil)
      repo.generation = result.nextGeneration
      inc result.nextGeneration
      repo.base = aboveBase(repoAbs, result.root)
      repo.usesGlobal =
        enterRepoGlobal(result.cost, result.globalRules, result.arena, problems)
      if isGitExclude in ignoreFiles:
        var exclude = readRepoExclude(repoAbs, problems, result.cost.total)
        if exclude.rules.isSome:
          repo.exclude = move exclude.rules.get
        result.cost.git += exclude.cost
      result.repoTop = repo
    let level = allocLevel(result.arena, result.top)
    level.base = aboveBase(ancestor, result.root)
    level.gitGeneration = -1
    level.entered = result.cost
    if repoAbs.len > 0 and repoAbs != result.root and pathWithin(ancestor, repoAbs) and
        isGit in ignoreFiles:
      level.gitGeneration = 1
      result.cost.git +=
        loadInto(
          level.gitignore, ancestor / ".gitignore", true, problems, result.cost.total
        )
    if isDotIgnore in ignoreFiles:
      result.cost.dot +=
        loadInto(level.ignore, ancestor / ".ignore", false, problems, result.cost.total)
      result.cost.dot +=
        loadInto(
          level.rgignore, ancestor / ".rgignore", false, problems, result.cost.total
        )
    level.seal
    result.top = level

  reportProblems(problems, diagnostics, warn)
  pushDir(result, "", diagnostics, warn = warn)
  result.rootLevel = result.top
  ready = true

type PathView = object
  ## What the ignore files of a stack need of one path, each found or built
  ## at most once per path.
  nameAt: int ## Where the last component of the path begins
  above: string ## `abovePrefix` and the path, built on first use

proc matchRules(
    stack: ptr IgnoreStack,
    rules: ptr IgnoreRules,
    base: ptr PathBase,
    path: string,
    view: var PathView,
    isDir: bool,
    work: var int,
    decided: bool,
): IgnoreMatch =
  ## Most directories have no ignore file, so an empty file is turned down
  ## before the path is looked at for it. When `decided`, the path's work
  ## cannot run out (`fitsWork`), so none is counted.
  if rules == nil or rules[].patterns.len == 0:
    return imNone
  case base.kind
  of bkRoot:
    result =
      if decided:
        rules.matchDecided(path, isDir, nameAt = view.nameAt)
      else:
        rules.match(path, isDir, work, nameAt = view.nameAt)
  of bkAbove:
    let full = stack.abovePrefix.len
    assert base.prefixLen in 1 .. full
    if view.above.len == 0:
      view.above = stack.abovePrefix & path
    let start = full - base.prefixLen
    result =
      if decided:
        rules.matchDecided(view.above, isDir, start, full + view.nameAt)
      else:
        rules.match(view.above, isDir, work, start, full + view.nameAt)
  of bkUnder:
    # The comparison reads up to the base's depth for each file along the
    # path, so it is charged like matcher work. A base the length and the
    # separator already rule out costs nothing.
    let rel = base.rel.len
    if rel > 0 and path.len > rel and path[rel] == '/':
      work -= rel
      if path.startsWith(base.rel):
        if work <= 0:
          return imUndecided
        result =
          if decided:
            rules.matchDecided(path, isDir, rel + 1, view.nameAt)
          else:
            rules.match(path, isDir, work, start = rel + 1, nameAt = view.nameAt)

var rootBase {.threadvar.}: PathBase
  ## The base of the files the caller named, `bkRoot` as it starts

iterator ruleFiles(stack: ptr IgnoreStack): (ptr IgnoreRules, ptr PathBase) =
  ## The ignore files that apply to a path, in the order that decides it:
  ## `.rgignore`, `.ignore`, `.gitignore`, `info/exclude`, the global file,
  ## then the files the caller named, the last one first.
  if isDotIgnore in stack.ignoreFiles:
    var level = stack.top
    while level != nil:
      yield (addr level.rgignore, addr level.base)
      level = level.parent
    level = stack.top
    while level != nil:
      yield (addr level.ignore, addr level.base)
      level = level.parent

  if stack.repoTop != nil:
    let repo = stack.repoTop
    if isGit in stack.ignoreFiles:
      var level = stack.top
      while level != nil:
        if level.gitGeneration == repo.generation:
          yield (addr level.gitignore, addr level.base)
        level = level.parent
    if isGitExclude in stack.ignoreFiles:
      yield (addr repo.exclude, addr repo.base)
    if isGitGlobal in stack.ignoreFiles and stack.globalRules != nil and repo.usesGlobal:
      yield (addr stack.globalRules.rules, addr repo.base)

  var box = stack.namedRules
  while box != nil:
    yield (addr box.rules, addr rootBase)
    box = box.next

proc fitsWork(stack: ptr IgnoreStack, path: string, work: int): bool =
  ## Whether `work` is more than the files that apply to `path` could
  ## charge it, by their `workBound` and what `matchRules` charges for a
  ## base.
  var bound =
    if stack.top != nil:
      stack.top.bound
    else:
      StackBound()
  if stack.repoTop != nil:
    let repo = stack.repoTop
    if isGitExclude in stack.ignoreFiles:
      bound.add(repo.exclude, repo.base)
    if isGitGlobal in stack.ignoreFiles and stack.globalRules != nil and repo.usesGlobal:
      bound.add(stack.globalRules.rules, repo.base)
  var box = stack.namedRules
  while box != nil:
    bound.add(box.rules, rootBase)
    box = box.next
  if bound.unbounded:
    return false
  let total =
    bound.fixed + bound.perByte * path.len +
    bound.perSeen * min(path.len + bound.extra, 256)
  total < work

proc matchPtr(stack: ptr IgnoreStack, path: string, isDir: bool): IgnoreMatch =
  ## Decides a path by source strength first and depth second, in the order
  ## of `ruleFiles`. `path` is relative to the root and may use native
  ## separators, like `pushDir`.
  ## One work budget covers all the files; a path that runs out of it before
  ## a file decides it is `imUndecided`. A path that cannot run out is
  ## matched without counting it.
  if stack == nil or not stack.active:
    return imNone
  if needsSlashForm(path):
    return matchPtr(stack, slashForm(path), isDir)

  var work = pathWork()
  var view = PathView(nameAt: nameStart(path))
  let decided = fitsWork(stack, path, work)
  result = imNone
  for (rules, base) in ruleFiles(stack):
    result = matchRules(stack, rules, base, path, view, isDir, work, decided)
    if result != imNone:
      break
  when defined(shirabeTestHooks):
    if decided:
      # The counted matching must decide the path the same, and its work
      # must not run out.
      var counted = imNone
      var countedWork = pathWork()
      for (rules, base) in ruleFiles(stack):
        counted = matchRules(stack, rules, base, path, view, isDir, countedWork, false)
        if counted != imNone:
          break
      doAssert counted == result,
        path & ": " & $result & " without counting, " & $counted & " counted"

proc hiddenName*(path: string): bool =
  ## True when the last component begins with a dot. Native separators and
  ## a trailing separator are accepted.
  var stop = path.len
  while stop > 0 and isSep(path[stop - 1]):
    dec stop
  var start = stop
  while start > 0 and not isSep(path[start - 1]):
    dec start
  result = start < stop and path[start] == '.'

proc match*(stack: IgnoreStack, path: string, isDir: bool): IgnoreMatch =
  matchPtr(addr stack, path, isDir)

proc shouldSkipPtr*(
    stack: ptr IgnoreStack, path: string, isDir, hidden: bool, undecided: var bool
): bool =
  ## Applies ignore rules first and the hidden flag only to paths that no
  ## rule matched, so a `!` rule can reveal a hidden entry. A path the rules
  ## ran out of matcher work on is treated as matching none of them and sets
  ## `undecided`; such a directory is not skipped, so a rule that would have
  ## pruned it does not keep the walk out of it.
  case matchPtr(stack, path, isDir)
  of imIgnored:
    result = true
  of imWhitelisted:
    result = false
  of imUndecided:
    undecided = true
    result = hidden
  of imNone:
    result = hidden

proc shouldSkipPtr*(stack: ptr IgnoreStack, path: string, isDir, hidden: bool): bool =
  var undecided = false
  shouldSkipPtr(stack, path, isDir, hidden, undecided)

proc shouldSkip*(stack: IgnoreStack, path: string, isDir, hidden: bool): bool =
  shouldSkipPtr(addr stack, path, isDir, hidden)
