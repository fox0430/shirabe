## Recursive directory walk that applies ignore rules.
##
## Entries are read one directory at a time so an ignored directory can be
## pruned before it is entered. Only the types reported by the directory
## listing are used: symlinks are neither emitted nor followed, and special
## files are dropped without looking at their targets. Below the root a
## directory is never read through a link: on POSIX its path is opened below
## the root without following a link in any component (one openat2 call on
## Linux, otherwise each component with O_NOFOLLOW), and on Windows the
## directory is opened again without following a reparse point. A directory that is a link when it is entered is refused
## instead of read. The root itself may be a symlink. Windows resolves the
## directory by name, so a link swapped in for a parent there is followed.
##
## A directory below the root has to stay readable while the walk runs, since
## entering it opens it again. Its ignore files and repository markers are
## still read by path, so a directory swapped for a link after it was opened
## has only those files read through the link. On Windows the reparse check
## and the listing are separate opens, so a link swapped in between them is
## followed, like a link swapped in for a parent.

import std/[algorithm, atomics, deques, locks, options, os]
import ./ignore/[override, stack]
from ./ignore/gitconfig import systemEnv

export
  stack.IgnoreSource, stack.allIgnoreSources, stack.EnvLookup, stack.GlobalRules,
  stack.loadGlobalRules, stack.IgnoreWarning, override.GlobError

when defined(windows):
  type RootDirHandle* = int
    ## Windows reads each directory by its path, so the walk keeps no handle.

else:
  type RootDirHandle* = cint
    ## The open root directory that paths below it are resolved from.

type
  WalkOptions* = object
    hidden*: bool
      ## Also walk hidden entries: dot names, and on Windows the
      ## hidden attribute
    ignoreFiles*: set[IgnoreSource] = allIgnoreSources
      ## Ignore files to honor. Zero-filled storage leaves the set empty: a
      ## `var` declaration, a `result` never assigned, an array element. Start
      ## from `defaultWalkOptions()` or a `WalkOptions(...)` constructor.
    sorted*: bool ## Walk in rg's `--sort path` order
    globs*: seq[string]
      ## Paths to include or, with a leading `!`, exclude, in gitignore syntax
      ## and relative to the root, as rg's `--glob` takes them. The last glob
      ## that matches decides, ahead of the ignore files and the hidden flag.
      ## Once any glob includes paths, a file that none matches is dropped; a
      ## directory that none matches is left to the ignore files and the
      ## hidden flag, so the walk still looks for files below it.
    ignoreFilePaths*: seq[string]
      ## More ignore files to honor, in gitignore syntax, as rg's and fd's
      ## `--ignore-file` take them, whatever `ignoreFiles` holds. Their
      ## patterns count from the root, in and out of repositories. A later
      ## file wins over an earlier one, and every other ignore file wins over
      ## them. A relative path is resolved from the current directory when
      ## the walk starts; one that cannot be read is reported and left out.
      ## A named FIFO is waited on until a writer opens it, as rg does, and
      ## `stop` does not end that wait.

  WalkVisitor* = proc(path: string): bool {.closure, gcsafe.}
    ## Receives each file path relative to the walk root, with OS
    ## separators. Returning false stops the walk.

  WalkBatchVisitor* = proc(relDir: string, paths: seq[string]): bool {.closure, gcsafe.}
    ## Receives a batch of the files below one directory, in walk order, so a
    ## visitor that opens each file below the directory does it once. The
    ## paths are relative to the root and all below `relDir`. Returning false
    ## stops the walk.

  WalkIdle* = proc() {.closure, gcsafe.}
    ## Called without the team lock before a job waits for work, so it can
    ## hand over what it holds back. May block.

  WalkReport* = proc() {.closure, gcsafe.}
    ## Called without the team lock while a job holds diagnostics: before it
    ## visits a file, before it gives the others work and when a directory
    ## ends, so diagnostics are never behind the results of that work. A
    ## walk on one thread calls it only as a directory ends.

  WalkResume* = proc(count: int) {.closure, gcsafe.}
    ## Starts `count` of the optional jobs that left the team again. Called
    ## without the team lock. One that raises starts none of them, since the
    ## team counts all `count` as left again.

  WalkStatus* = enum
    wsDone ## The walk completed; diagnostics may describe unreadable paths
    wsCut ## The visitor asked to stop
    wsStopped ## The shared stop flag was raised
    wsFailed ## An internal error stopped the walk
    wsLeft ## An optional job left while the others go on

  WalkSignal* = ptr Atomic[bool]
    ## A flag shared with the pool. The walker reads it between directories;
    ## nil never stops.

  WalkSetup* = proc(context: pointer): Option[GlobalRules] {.nimcall, gcsafe.}
    ## Loads the global ignore rules once for a team of walker jobs, on the
    ## job that starts the walk. `context` is the caller's state; the proc
    ## runs on a worker thread, so it must not be a closure allocated on the
    ## caller's thread.

  EntryKind = enum
    ekFile
    ekDirectory

  Entry = object
    name: string
    kind: EntryKind
    hidden: bool ## The platform's hidden attribute, if it has one

  WalkTask = object
    ## The files of one directory to visit, or, when `files` is empty, one
    ## directory to read, with the ignore state from before entering it.
    ## The root task is already entered; child tasks load their rules when
    ## another job starts them.
    relDir: string ## The directory to read, or the parent of the files in `files`
    stack: IgnoreStack
    files: seq[string] ## Paths relative to the root, all below `relDir`

  WalkTeamState = enum
    wtsPending ## The first job has not read the ignore files above the root
    wtsStarted
    wtsCut ## The visitor stopped the team
    wtsStopped ## The shared stop flag stopped the team
    wtsFailed ## An error stopped the team

  WalkTeamShared = object
    lock: Lock
    cond: Cond
    arena: ptr IgnoreArena
    stop: WalkSignal
    pause: WalkSignal ## While raised, optional jobs leave between two tasks
    root: string
    rootDir: RootDirHandle
    opts: WalkOptions
    overrides: Overrides
    setup: WalkSetup
    setupContext: pointer
    state: WalkTeamState
    initializing: bool
    cancelled, failed: Atomic[bool] ## Read between entries without taking the team lock
    undecidedReported: Atomic[bool]
      ## A path the matchers ran out of work on was reported
    workers: int
    slotTaken: ptr UncheckedArray[bool] ## Deques that belong to a job
    deques: ptr UncheckedArray[Deque[WalkTask]]
    queueFiles: bool
      ## Files are work of their own that any job takes, for a visitor that
      ## does much more than record a path
    batchFiles: bool
      ## A job takes the files of one directory together, for a visitor that
      ## opens them below the directory
    files: Deque[string]
      ## Files no job has taken yet. Jobs take these before they read another
      ## directory, so the queue does not grow with the tree.
    waiting: int ## Jobs that wait for work
    signalled: int
      ## Waiting jobs that a signal was sent to and that have not taken the
      ## lock back yet, so a later `wakeWaiting` does not count them again
    parked: int ## Optional jobs that left and were not resumed
    processing: int
      ## Jobs that read a directory. A job that only visits a file is not
      ## counted: it makes no work for the others.
    done: bool
      ## No task is queued and no job is left to make one. Jobs may still
      ## visit the files they took.

  WalkTeam* = object
    ## Move-only shared work-stealing state of a parallel walk. Jobs take
    ## the newest directory from their own deque and steal the oldest from
    ## another's.
    shared: ptr WalkTeamShared

proc destroyWalkTeam*(team: var WalkTeam) {.raises: [].}

proc `=destroy`(team: var WalkTeam) =
  destroyWalkTeam(team)

proc `=copy`(dest: var WalkTeam, src: WalkTeam) {.error.}

proc `=sink`(dest: var WalkTeam, src: WalkTeam) =
  `=destroy`(dest)
  dest.shared = src.shared

when defined(shirabeTestHooks):
  var walkHold*: Atomic[bool]
    ## Holds a team's job that is about to read a directory named `stuck`,
    ## for tests.

const
  publishFiles = 16 ## Files a job lists before it offers them to the others.

  maxBatchFiles = 16
    ## Files of one directory handed over at a time, so a search opens the
    ## directory once per batch instead of resolving its path for each file.

  defaultListingHead = 4096

  maxQueuedFiles = 32 * 1024
    ## A job that lists a directory while this many files are queued visits
    ## its files itself, so one huge directory is not held in memory whole.

when defined(shirabeTestHooks):
  var listingHead* = defaultListingHead
    ## Test hook: entries read before the ignore files, lowered so a small
    ## directory takes the path of a long one whatever order it lists in.
    ## Windows reads the listing whole and does not use it.
else:
  const listingHead = defaultListingHead
    ## Entries of a directory read before its ignore files. A directory that
    ## ends within them, or that a sorted walk reads whole, has only the
    ## ignore files its listing shows opened. On POSIX, an unsorted walk of a
    ## longer one looks for every name; Windows always reads the listing
    ## whole. A listing that fails looks for every name.

proc defaultWalkOptions*(): WalkOptions =
  ## Honors every ignore file, skips hidden entries and walks unsorted.
  WalkOptions()

when defined(windows):
  import std/[strutils, widestrs, winlean]
  import ./winfile

  const
    fileListDirectory = 1'i32
    fileReadAttributes = 0x80'i32

  const noRootDirHandle* = RootDirHandle(-1)

  proc openRootDir(root: string, diagnostics: var seq[string]): RootDirHandle =
    ## A missing root is reported when the first listing is read.
    RootDirHandle(0)

  proc closeRootDir(root: RootDirHandle) =
    discard

  proc enterable(dir: string, diagnostics: var seq[string]): bool =
    ## Opens `dir` again without following a reparse point. The parent
    ## listing typed the entry, so a symlink swapped in for it since then is
    ## refused here instead of being read. The check and the listing are
    ## separate opens, so a link swapped in between them is followed.
    let handle = createFileW(
      newWideCString(dir),
      fileListDirectory or fileReadAttributes,
      FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
      nil,
      OPEN_EXISTING,
      FILE_FLAG_BACKUP_SEMANTICS or FILE_FLAG_OPEN_REPARSE_POINT,
      Handle(0),
    )
    if handle == INVALID_HANDLE_VALUE:
      diagnostics.add "unable to read '" & dir & "': " &
        osErrorMsg(OSErrorCode(getLastError())).strip(leading = false)
      return false
    var info: FileAttributeTagInfo
    let ok = getFileInformationByHandleEx(
      handle, fileAttributeTagInfo, addr info, int32(sizeof(info))
    )
    let error = getLastError()
    discard closeHandle(handle)
    if ok == 0:
      diagnostics.add "unable to read '" & dir & "': " &
        osErrorMsg(OSErrorCode(error)).strip(leading = false)
      return false
    if isLink(info.fileAttributes, info.reparseTag):
      diagnostics.add "unable to read '" & dir & "': it is a symbolic link"
      return false
    true

  type OpenedDir = object
    ok: bool

  proc openEntries(
      root: RootDirHandle, relDir, dir: string, diagnostics: var seq[string]
  ): OpenedDir =
    ## Checks a directory below the root again, so a link swapped in for it
    ## since the parent was listed is refused before it is read.
    result.ok = relDir.len == 0 or enterable(dir, diagnostics)

  proc valid(opened: OpenedDir): bool =
    opened.ok

  proc closeEntries(opened: var OpenedDir) =
    discard

  proc readEntries(
      opened: OpenedDir,
      dir: string,
      diagnostics: var seq[string],
      found: var set[DirMarker],
  ): seq[Entry] =
    ## Reads one directory through FindFirstFileW so that the hidden
    ## attribute and the reparse tag are available. Name-surrogate reparse
    ## points are skipped and not descended into, and so are AF_UNIX sockets
    ## and WSL's FIFOs and devices, as the POSIX walk skips special files;
    ## other reparse points take the type their attributes give, as rg does.
    ## Every name is noted in `found`, and a listing that fails notes all.
    if not opened.ok:
      return
    var data: FindDataW
    let handle = findFirst(newWideCString(dir / "*"), data)
    if handle == INVALID_HANDLE_VALUE:
      let error = getLastError()
      # An existing but empty directory has no matches. Anything else, a
      # too-long path in particular, leaves the rest of the walk to run.
      if error != ERROR_FILE_NOT_FOUND or not dirExists(dir):
        # FormatMessageW ends its text in CRLF, and the CLI adds its own.
        diagnostics.add "unable to read '" & dir & "': " &
          osErrorMsg(OSErrorCode(error)).strip(leading = false)
        found = allDirMarkers
      return
    defer:
      findClose(handle)

    while true:
      let name = fileName(data)
      if name != "." and name != "..":
        noteDirMarker(name, found)
        let attributes = data.dwFileAttributes
        if not isLink(attributes, data.dwReserved0) and
            not isSpecial(attributes, data.dwReserved0):
          result.add Entry(
            name: name,
            kind:
              if (attributes and FILE_ATTRIBUTE_DIRECTORY) != 0: ekDirectory else: ekFile,
            hidden: (attributes and FILE_ATTRIBUTE_HIDDEN) != 0,
          )
      if findNext(handle, data) == 0:
        let error = getLastError()
        if error != ERROR_NO_MORE_FILES:
          diagnostics.add "unable to read '" & dir & "': " &
            osErrorMsg(OSErrorCode(error)).strip(leading = false)
          # Names after the failure are unseen, so any may be there.
          found = allDirMarkers
        break

else:
  import std/posix
  import ./beneath

  var errno {.importc, header: "<errno.h>".}: cint

  # Not in std/posix on every Nim release.
  var O_DIRECTORY {.importc, header: "<fcntl.h>".}: cint
  var AT_SYMLINK_NOFOLLOW {.importc, header: "<fcntl.h>".}: cint

  proc fdOpenDir(
    fd: cint
  ): ptr DIR {.importc: "fdopendir", header: "<dirent.h>", sideEffect.}

  proc statAt(
    dir: cint, path: cstring, info: var Stat, flags: cint
  ): cint {.importc: "fstatat", header: "<sys/stat.h>", sideEffect.}

  const noRootDirHandle* = RootDirHandle(-1)

  when defined(shirabeTestHooks):
    var forceLstatTypes* = false
      ## Test hook: treat every directory entry as DT_UNKNOWN, so the stat
      ## fallback runs on file systems that normally report entry types.

  proc isInterrupted(error: OSErrorCode): bool =
    error == OSErrorCode(EINTR)

  proc openRootDir(root: string, diagnostics: var seq[string]): RootDirHandle =
    ## Opens the walk root, following links in it. Paths below the root are
    ## then resolved from this descriptor.
    while true:
      result = open(root.cstring, O_RDONLY or O_DIRECTORY or O_CLOEXEC)
      if result >= 0:
        return
      let error = osLastError()
      if not isInterrupted(error):
        diagnostics.add "unable to read '" & root & "': " & osErrorMsg(error)
        return noRootDirHandle

  proc closeRootDir(root: RootDirHandle) =
    if root >= 0:
      discard close(root)

  proc openSubDir(
      root: RootDirHandle, relDir, dir: string, diagnostics: var seq[string]
  ): cint =
    ## Opens `relDir` below `root` and returns the descriptor. A symlink
    ## swapped in for any component is refused instead of followed.
    if relDir.len > 0 and relDir[0] == DirSep:
      diagnostics.add "unable to read '" & dir & "': not a path below the root"
      return -1
    let error = openBeneath(root, relDir, O_RDONLY or O_DIRECTORY or O_CLOEXEC, result)
    if error.int32 != 0:
      diagnostics.add "unable to read '" & dir & "': " & osErrorMsg(error)
      return -1

  proc entryKind(
      dirFd: cint, dir, name: string, diagnostics: var seq[string], kind: var EntryKind
  ): bool =
    ## Asks fstatat for the type of an entry the listing did not type. Returns
    ## false for anything that is not a plain file or directory, and for
    ## entries fstatat cannot read. A failed fstatat is reported once per
    ## entry, even when the whole directory fails the same way or the entry
    ## vanished after readdir: rg reports `file_type()` errors per entry as
    ## well.
    let path = dir / name
    var info: Stat
    while true:
      if statAt(dirFd, name.cstring, info, AT_SYMLINK_NOFOLLOW) == 0:
        break
      let error = osLastError()
      if isInterrupted(error):
        continue
      diagnostics.add "unable to read '" & path & "': " & osErrorMsg(error)
      return false
    if S_ISDIR(info.st_mode):
      kind = ekDirectory
      true
    elif S_ISREG(info.st_mode):
      kind = ekFile
      true
    else:
      false

  proc typedEntry(
      dirFd: cint,
      dir, name: string,
      dType: int,
      diagnostics: var seq[string],
      kind: var EntryKind,
  ): bool =
    ## Takes the kind of an entry from its `d_type`, asking fstatat only when
    ## the file system did not say. Returns false for anything that is not a
    ## plain file or directory.
    var useLstat = false
    when defined(shirabeTestHooks):
      useLstat = forceLstatTypes
    if useLstat:
      return entryKind(dirFd, dir, name, diagnostics, kind)
    case dType
    of DT_DIR:
      kind = ekDirectory
      true
    of DT_REG:
      kind = ekFile
      true
    of DT_UNKNOWN:
      entryKind(dirFd, dir, name, diagnostics, kind)
    else:
      false

when defined(posix) and defined(linux):
  # glibc's fdopendir sets FD_CLOEXEC with fcntl(F_SETFD), which takes the
  # process's descriptor table lock; with many threads opening directories
  # that lock is contended enough to stop the walk scaling. The descriptor is
  # already opened with O_CLOEXEC, so Linux reads it with getdents64 itself.
  var SYS_getdents64 {.importc, header: "<sys/syscall.h>".}: clong

  proc getdents64(
    number: clong, fd: clong, buffer: pointer, size: csize_t
  ): clong {.importc: "syscall", header: "<unistd.h>", varargs, sideEffect.}

  const
    defaultDirentBufferBytes = 32 * 1024
    # The offsets of `struct linux_dirent64`, the same on every architecture.
    direntRecLen = 16
    direntType = 18
    direntName = 19
    # The longest record: a 255-byte name and its NUL after the header,
    # rounded up to 8 bytes.
    direntMaxRecord = 280

  when defined(shirabeTestHooks):
    var direntBufferBytes* = defaultDirentBufferBytes
      ## Test hook: the getdents64 buffer, lowered so a listing takes many
      ## calls. Values below the longest record, 280 bytes, are raised to it.
  else:
    const direntBufferBytes = defaultDirentBufferBytes

  type OpenedDir = object
    fd: cint
    buffer: seq[byte]
    pos, len: int ## The unread records are `buffer[pos ..< len]`.
    ended: bool

  proc openEntries(
      root: RootDirHandle, relDir, dir: string, diagnostics: var seq[string]
  ): OpenedDir =
    ## Opens the directory without following a link in its last component.
    result.fd = openSubDir(root, relDir, dir, diagnostics)

  proc valid(opened: OpenedDir): bool =
    opened.fd >= 0

  proc closeEntries(opened: var OpenedDir) =
    if opened.fd >= 0:
      discard close(opened.fd)
      opened.fd = -1

  iterator readEntries(
      opened: var OpenedDir,
      dir: string,
      diagnostics: var seq[string],
      found: var set[DirMarker],
  ): Entry =
    ## Reads one opened directory. Only the entry type is inspected, and a stat
    ## is done only when the file system does not report it. Anything that is
    ## not a plain file or directory is skipped: symlinks, FIFOs, sockets and
    ## devices. Every name is noted in `found` first, and a listing that fails
    ## notes all. Leaving the loop early leaves the rest for the next one.
    if opened.fd >= 0 and opened.buffer.len == 0:
      # getdents64 fails with EINVAL when the next record does not fit.
      let bytes = max(direntBufferBytes, direntMaxRecord)
      when declared(newSeqUninit):
        opened.buffer = newSeqUninit[byte](bytes)
      else:
        opened.buffer = newSeqUninitialized[byte](bytes)
    while opened.fd >= 0 and not opened.ended:
      if opened.pos >= opened.len:
        let count = getdents64(
          # syscall reads every argument as a long.
          SYS_getdents64,
          clong(opened.fd),
          addr opened.buffer[0],
          csize_t(opened.buffer.len),
        )
        if count < 0:
          let error = osLastError()
          if isInterrupted(error):
            continue
          if error == OSErrorCode(ENOENT):
            # The directory was removed while it was read. glibc's and
            # musl's readdir end the listing quietly here, and so does rg.
            opened.ended = true
            break
          diagnostics.add "unable to read '" & dir & "': " & osErrorMsg(error)
          # Names after the failure are unseen, so any may be there.
          found = allDirMarkers
          opened.ended = true
          break
        if count == 0:
          opened.ended = true
          break
        opened.pos = 0
        opened.len = int(count)
      let record = cast[ptr UncheckedArray[byte]](addr opened.buffer[opened.pos])
      opened.pos += int(cast[ptr uint16](addr record[direntRecLen])[])
      let name = $cast[cstring](addr record[direntName])
      if name == "." or name == "..":
        continue
      noteDirMarker(name, found)
      var kind: EntryKind
      if typedEntry(opened.fd, dir, name, int(record[direntType]), diagnostics, kind):
        yield Entry(name: name, kind: kind)

elif defined(posix):
  type OpenedDir = object
    handle: ptr DIR
    fd: cint

  proc openEntries(
      root: RootDirHandle, relDir, dir: string, diagnostics: var seq[string]
  ): OpenedDir =
    ## Opens the directory without following a link in its last component.
    result.fd = openSubDir(root, relDir, dir, diagnostics)
    if result.fd < 0:
      return
    result.handle = fdOpenDir(result.fd)
    if result.handle == nil:
      diagnostics.add "unable to read '" & dir & "': " & osErrorMsg(osLastError())
      discard close(result.fd)
      result.fd = -1

  proc valid(opened: OpenedDir): bool =
    opened.handle != nil

  proc closeEntries(opened: var OpenedDir) =
    if opened.handle != nil:
      discard closedir(opened.handle)
      opened.handle = nil
      opened.fd = -1

  iterator readEntries(
      opened: OpenedDir,
      dir: string,
      diagnostics: var seq[string],
      found: var set[DirMarker],
  ): Entry =
    ## Reads one opened directory. Only the entry type is inspected, and a stat
    ## is done only when the file system does not report it, or when the
    ## platform's dirent has no `d_type` at all (Solaris, illumos, Haiku).
    ## Anything that is not a plain file or directory is skipped: symlinks,
    ## FIFOs, sockets, devices, and whiteouts. Every name is noted in `found`
    ## first, and a listing that fails notes all. Leaving the loop early
    ## leaves the rest for the next one.
    if opened.handle != nil:
      while true:
        errno = 0
        let dirent = readdir(opened.handle)
        if dirent == nil:
          let error = errno
          if isInterrupted(OSErrorCode(error)):
            continue
          if error != 0:
            diagnostics.add "unable to read '" & dir & "': " &
              osErrorMsg(OSErrorCode(error))
            # Names after the failure are unseen, so any may be there.
            found = allDirMarkers
          break
        let name = $cast[cstring](unsafeAddr dirent.d_name[0])
        if name == "." or name == "..":
          continue
        noteDirMarker(name, found)
        var kind: EntryKind
        when compiles(dirent.d_type):
          # d_type is int8 on most targets but uint8 on some (DragonFly), so
          # it is widened before being compared with std/posix's int DT_*.
          if typedEntry(opened.fd, dir, name, int(dirent.d_type), diagnostics, kind):
            yield Entry(name: name, kind: kind)
        else:
          if entryKind(opened.fd, dir, name, diagnostics, kind):
            yield Entry(name: name, kind: kind)

proc compareEntries(a, b: Entry): int =
  cmp(a.name, b.name)

proc readHead(
    opened: var OpenedDir,
    dir: string,
    diagnostics: var seq[string],
    found: var set[DirMarker],
    entries: var seq[Entry],
): bool =
  ## Reads up to `listingHead` entries into `entries`, noting the names
  ## `pushDir` looks for. Returns true when that was the whole directory, so
  ## `found` tells which ignore files and repository markers it holds.
  when defined(windows):
    entries = readEntries(opened, dir, diagnostics, found)
    true
  else:
    for entry in readEntries(opened, dir, diagnostics, found):
      entries.add entry
      if entries.len >= listingHead:
        return false
    true

proc flushBatch(
    visitBatch: WalkBatchVisitor, relDir: string, batch: var seq[string]
): WalkStatus {.gcsafe.} =
  ## Hands the paths collected for one directory to `visitBatch`. Without a
  ## batch visitor they already went to `visit` one at a time.
  if visitBatch == nil or batch.len == 0:
    batch.setLen(0)
    return wsDone
  let paths = move batch
  if not visitBatch(relDir, paths):
    return wsCut
  wsDone

proc entryPath(relDir: string, entry: Entry): string =
  if relDir.len == 0:
    entry.name
  else:
    relDir & DirSep & entry.name

proc entryHidden(opts: WalkOptions, entry: Entry): bool =
  not opts.hidden and (entry.hidden or hiddenName(entry.name))

proc reportUndecided(
    reported: ptr Atomic[bool],
    path: string,
    globs: bool,
    diagnostics: var seq[string],
    warn: IgnoreWarning,
) =
  ## Tells of the first path of a walk that its globs or ignore rules ran out
  ## of matcher work on; the message goes to `warn`, or to `diagnostics`
  ## without one.
  if reported[].exchange(true):
    return
  let outcome =
    if globs:
      "glob matching ran out of work for '" & path &
        "'; it is left to the ignore files and the hidden flag"
    else:
      "ignore rule matching ran out of work for '" & path &
        "'; it is treated as matching no ignore rule"
  let message = outcome & " (later such paths are not reported)"
  if warn == nil:
    diagnostics.add message
  else:
    warn(message)

proc skipEntry(
    stack: ptr IgnoreStack,
    overrides: Overrides,
    root, relPath: string,
    isDir, hidden: bool,
    reported: ptr Atomic[bool],
    diagnostics: var seq[string],
    warn: IgnoreWarning,
): bool =
  ## Applies the walk's globs first, then the ignore files and the hidden
  ## flag, as rg applies `--glob`. A path the globs run out of matcher work
  ## on is left to the ignore files, and one those run out of work on to the
  ## hidden flag, so such a directory is entered; the first such path of the
  ## walk is reported.
  case overrides.match(relPath, isDir)
  of imIgnored:
    return true
  of imWhitelisted:
    return false
  of imUndecided:
    reportUndecided(reported, root / relPath, true, diagnostics, warn)
  of imNone:
    discard
  var undecided = false
  result = shouldSkipPtr(stack, relPath, isDir, hidden, undecided)
  if undecided:
    reportUndecided(reported, root / relPath, false, diagnostics, warn)

proc visitFile(
    stack: var IgnoreStack,
    opts: WalkOptions,
    overrides: Overrides,
    visit: WalkVisitor,
    visitBatch: WalkBatchVisitor,
    root, relDir: string,
    entry: Entry,
    batch: var seq[string],
    reported: ptr Atomic[bool],
    diagnostics: var seq[string],
    warn: IgnoreWarning,
): WalkStatus {.gcsafe.} =
  let relPath = entryPath(relDir, entry)
  if skipEntry(
    addr stack,
    overrides,
    root,
    relPath,
    false,
    entryHidden(opts, entry),
    reported,
    diagnostics,
    warn,
  ):
    return wsDone
  if visitBatch != nil:
    batch.add relPath
    return wsDone
  if not visit(relPath):
    return wsCut
  wsDone

type DirFrame = object
  ## One directory of a single-threaded walk that is still being read. The
  ## walk keeps these on a heap stack rather than the call stack, so a deep
  ## tree cannot overflow a worker's stack.
  absDir, relDir: string
  pending: seq[Entry]
    ## Sorted: every entry left to process. Unsorted: the subdirectories.
  next: int
  batch: seq[string]

proc enterDirectory(
    stack: var IgnoreStack,
    opts: WalkOptions,
    overrides: Overrides,
    visit: WalkVisitor,
    visitBatch: WalkBatchVisitor,
    stop: WalkSignal,
    diagnostics: var seq[string],
    warn: IgnoreWarning,
    reported: ptr Atomic[bool],
    root: RootDirHandle,
    rootPath, absDir, relDir: string,
    frames: var seq[DirFrame],
): WalkStatus {.gcsafe.} =
  ## Opens a directory, pushes its ignore files and adds its frame to
  ## `frames`. An unsorted walk visits the files right away, so only the
  ## subdirectories are left in the frame. A directory that cannot be opened
  ## adds no frame.
  if stop != nil and stop[].load():
    return wsStopped
  # Open before reading the ignore files, so a directory refused as a link
  # has nothing read through it.
  var opened = openEntries(root, relDir, absDir, diagnostics)
  if not valid(opened):
    return wsDone
  defer:
    closeEntries(opened)
  # The ignore files are read once the listing shows which there are, so
  # most directories need no lookup for them.
  var found: set[DirMarker]
  var entries: seq[Entry]
  var whole = readHead(opened, absDir, diagnostics, found, entries)
  if opts.sorted:
    when not defined(windows):
      if not whole:
        for entry in readEntries(opened, absDir, diagnostics, found):
          entries.add entry
        whole = true
    closeEntries(opened)
  if relDir.len > 0:
    stack.pushDir(
      relDir, diagnostics, warn = warn, present = (if whole: found else: allDirMarkers)
    )
  frames.add DirFrame(absDir: absDir, relDir: relDir)
  let top = frames.high
  if opts.sorted:
    entries.sort(compareEntries)
    frames[top].pending = move entries
    return wsDone
  # Subdirectories are entered after the parent listing is closed, so the
  # walker holds one directory handle at a time.
  var dirs: seq[Entry]
  var batch: seq[string]
  template take(e: Entry) =
    if e.kind == ekDirectory:
      dirs.add e
    else:
      if batch.len >= maxBatchFiles:
        let status = flushBatch(visitBatch, relDir, batch)
        if status != wsDone:
          return status
      let status = visitFile(
        stack, opts, overrides, visit, visitBatch, rootPath, relDir, e, batch, reported,
        diagnostics, warn,
      )
      if status != wsDone:
        return status

  for entry in entries:
    take(entry)
  when not defined(windows):
    if not whole:
      for entry in readEntries(opened, absDir, diagnostics, found):
        take(entry)
  closeEntries(opened)
  frames[top].pending = move dirs
  flushBatch(visitBatch, relDir, batch)

proc walkDirectory(
    stack: var IgnoreStack,
    opts: WalkOptions,
    overrides: Overrides,
    visit: WalkVisitor,
    visitBatch: WalkBatchVisitor,
    stop: WalkSignal,
    diagnostics: var seq[string],
    warn: IgnoreWarning,
    report: WalkReport,
    root: RootDirHandle,
    absDir, relDir: string,
): WalkStatus {.gcsafe.} =
  ## Walks `absDir` depth-first with an explicit stack of directories.
  var frames: seq[DirFrame]
  var reported: Atomic[bool]
  let rootPath = absDir

  template reportGathered() =
    # A tree of unreadable directories visits no file, so what it gathered
    # is handed on as each directory ends.
    if report != nil and diagnostics.len > 0:
      report()

  template leave() =
    let entered = frames[^1].relDir.len > 0
    frames.setLen(frames.len - 1)
    if entered:
      stack.popDir()
      reportGathered()

  result = enterDirectory(
    stack,
    opts,
    overrides,
    visit,
    visitBatch,
    stop,
    diagnostics,
    warn,
    addr reported,
    root,
    rootPath,
    absDir,
    relDir,
    frames,
  )
  while result == wsDone and frames.len > 0:
    let top = frames.high
    if frames[top].next >= frames[top].pending.len:
      result = flushBatch(visitBatch, frames[top].relDir, frames[top].batch)
      if result == wsDone:
        leave()
      continue
    let entry = frames[top].pending[frames[top].next]
    inc frames[top].next
    if entry.kind == ekDirectory:
      # The files before a subdirectory go out first, so the visitor sees the
      # sorted order.
      result = flushBatch(visitBatch, frames[top].relDir, frames[top].batch)
      if result != wsDone:
        break
      let relPath = entryPath(frames[top].relDir, entry)
      if skipEntry(
        addr stack,
        overrides,
        rootPath,
        relPath,
        true,
        entryHidden(opts, entry),
        addr reported,
        diagnostics,
        warn,
      ):
        continue
      result = enterDirectory(
        stack,
        opts,
        overrides,
        visit,
        visitBatch,
        stop,
        diagnostics,
        warn,
        addr reported,
        root,
        rootPath,
        frames[top].absDir / entry.name,
        relPath,
        frames,
      )
      if frames.len == top + 1:
        # Not entered: unreadable, refused or stopped.
        reportGathered()
    else:
      # Only a sorted walk leaves files in a frame. A full batch goes out as
      # it fills, so the walk holds a bounded number of paths.
      if frames[top].batch.len >= maxBatchFiles:
        result = flushBatch(visitBatch, frames[top].relDir, frames[top].batch)
        if result != wsDone:
          break
      result = visitFile(
        stack,
        opts,
        overrides,
        visit,
        visitBatch,
        rootPath,
        frames[top].relDir,
        entry,
        frames[top].batch,
        addr reported,
        diagnostics,
        warn,
      )
  while frames.len > 0:
    leave()

proc walkParsed*(
    root: string,
    opts: WalkOptions,
    overrides: Overrides,
    visit: WalkVisitor,
    diagnostics: var seq[string],
    stop: WalkSignal,
    env: EnvLookup,
    global: Option[GlobalRules],
    warn: IgnoreWarning,
    rootDir: var RootDirHandle,
    visitBatch: WalkBatchVisitor,
    report: WalkReport,
): WalkStatus =
  ## Walks as `walkFilesWithRoot` does with `overrides` already parsed from
  ## `opts.globs`, for a caller that parsed them once to check them.
  if root.contains('\0'):
    diagnostics.add "unable to read '" & root & "': the path contains a NUL byte"
    rootDir = noRootDirHandle
    return wsDone
  if stop != nil and stop[].load():
    # A stopped walk does not build the ignore stack or open the root: both
    # resolve and open paths, which can block.
    rootDir = noRootDirHandle
    return wsStopped
  var stack = newIgnoreStack(
    root,
    opts.ignoreFiles,
    diagnostics,
    env,
    global = global,
    warn = warn,
    ignoreFilePaths = opts.ignoreFilePaths,
  )
  defer:
    closeIgnoreStack(stack)
  if stop != nil and stop[].load():
    rootDir = noRootDirHandle
    return wsStopped
  rootDir = openRootDir(root, diagnostics)
  if rootDir == noRootDirHandle:
    return wsDone
  defer:
    closeRootDir(rootDir)
    rootDir = noRootDirHandle
  walkDirectory(
    stack, opts, overrides, visit, visitBatch, stop, diagnostics, warn, report, rootDir,
    root, "",
  )

proc walkFilesWithRoot*(
    root: string,
    opts: WalkOptions,
    visit: WalkVisitor,
    diagnostics: var seq[string],
    stop: WalkSignal = nil,
    env: EnvLookup = systemEnv(),
    global: Option[GlobalRules] = none(GlobalRules),
    warn: IgnoreWarning = nil,
    rootDir: var RootDirHandle,
    visitBatch: WalkBatchVisitor = nil,
    report: WalkReport = nil,
): WalkStatus =
  ## Walks `root` as `walkFiles` does and leaves the opened root directory in
  ## `rootDir` for the duration of the call. A visitor that opens a listed
  ## file can pass the handle to a searcher, so the path is resolved from the
  ## same directory the walk read: a component replaced by a link after it was
  ## listed is then refused instead of followed. The walk owns the handle and
  ## closes it before returning, where `rootDir` becomes `noRootDirHandle`.
  ## With `visitBatch`, the files of one directory are handed to it in
  ## batches, in walk order, and `visit` is not called for them. A glob in
  ## `opts.globs` that rg would refuse raises `GlobError` before anything is
  ## opened.
  walkParsed(
    root,
    opts,
    parseOverrides(opts.globs),
    visit,
    diagnostics,
    stop,
    env,
    global,
    warn,
    rootDir,
    visitBatch,
    report,
  )

proc walkFiles*(
    root: string,
    opts: WalkOptions,
    visit: WalkVisitor,
    diagnostics: var seq[string],
    stop: WalkSignal = nil,
    env: EnvLookup = systemEnv(),
    global: Option[GlobalRules] = none(GlobalRules),
    warn: IgnoreWarning = nil,
    report: WalkReport = nil,
): WalkStatus =
  ## Walks `root` recursively and hands every file to `visit`, in depth-first
  ## order. Paths are relative to `root`, use the OS separators and carry no
  ## `./` prefix. `root` must be a directory; a file root is reported as
  ## unreadable. When `sorted` is false, the order of files within a
  ## directory is unspecified. Unreadable directories are reported in
  ## `diagnostics` and do not stop the rest of the walk.
  ##
  ## `global` is a `loadGlobalRules` result the caller already loaded once;
  ## its diagnostics are then the caller's to report. Ignore files that cannot
  ## be read are told to `warn`, or added to `diagnostics` without one.
  ## `report`, when given, is called as a directory ends while `diagnostics`
  ## holds messages, so the caller can take them before the walk goes on.
  var rootDir = noRootDirHandle
  walkFilesWithRoot(
    root, opts, visit, diagnostics, stop, env, global, warn, rootDir, report = report
  )

when defined(gcDestructors):
  proc newParsedWalkTeam*(
      root: string,
      opts: WalkOptions,
      overrides: Overrides,
      workers: int,
      stop: WalkSignal,
      setup: WalkSetup,
      setupContext: pointer,
      queueFiles: bool,
      pause: WalkSignal,
      batchFiles: bool,
  ): WalkTeam =
    ## Prepares a team as `newWalkTeam` does with `overrides` already parsed
    ## from `opts.globs`, for a caller that parsed them once to check them.
    if opts.sorted:
      raise newException(ValueError, "a walk team always walks in listing order")
    let count = max(1, workers)
    let shared = cast[ptr WalkTeamShared](allocShared0(sizeof(WalkTeamShared)))
    initLock(shared.lock)
    initCond(shared.cond)
    shared.arena = newIgnoreArena(shared = true)
    shared.root = root
    shared.rootDir = noRootDirHandle
    shared.opts = opts
    shared.overrides = overrides
    shared.setup = setup
    shared.setupContext = setupContext
    shared.stop = stop
    shared.pause = pause
    shared.workers = count
    shared.queueFiles = queueFiles
    shared.batchFiles = batchFiles
    shared.files = initDeque[string]()
    shared.deques = cast[ptr UncheckedArray[Deque[WalkTask]]](allocShared0(
      sizeof(Deque[WalkTask]) * count
    ))
    for i in 0 ..< count:
      shared.deques[i] = initDeque[WalkTask]()
    shared.slotTaken =
      cast[ptr UncheckedArray[bool]](allocShared0(sizeof(bool) * count))
    WalkTeam(shared: shared)

  proc newWalkTeam*(
      root: string,
      opts: WalkOptions,
      workers: int,
      stop: WalkSignal = nil,
      setup: WalkSetup = nil,
      setupContext: pointer = nil,
      queueFiles = false,
      pause: WalkSignal = nil,
      batchFiles = false,
  ): WalkTeam =
    ## Prepares a walk shared by up to `workers` jobs. Directories are the
    ## unit of work, and with `queueFiles` files are too: a job then offers
    ## the files it lists to all jobs instead of visiting them itself. With
    ## `batchFiles`, a job takes the offered files of one directory in a
    ## batch, for a `visitBatch` visitor that opens them below the directory.
    ## While `pause` is raised, optional jobs leave. The team walks in
    ## directory-listing order, so `opts.sorted` raises `ValueError`, while
    ## `walkFiles` accepts it. Nothing touches the file system here: the
    ## first job reads the ignore files above `root`, and `setup` runs on it
    ## with `setupContext`. A glob in `opts.globs` that rg would refuse
    ## raises `GlobError`.
    if opts.sorted:
      raise newException(ValueError, "a walk team always walks in listing order")
    newParsedWalkTeam(
      root,
      opts,
      parseOverrides(opts.globs),
      workers,
      stop,
      setup,
      setupContext,
      queueFiles,
      pause,
      batchFiles,
    )

else:
  template newParsedWalkTeam*(args: varargs[untyped]): WalkTeam =
    newWalkTeam(args)

  template newWalkTeam*(args: varargs[untyped]): WalkTeam =
    ## Refused under every memory manager other than ORC and ARC: the team
    ## keeps queued paths and ignore state in shared memory, and its jobs
    ## free on one thread what another allocated.
    {.
      error:
        "a walk team needs the shared heap of ORC or ARC; build with " &
        "--mm:orc (the default) or --mm:arc"
    .}

proc walkRoot*(team: WalkTeam): RootDirHandle =
  ## The root directory a team opened for its walk, for opening a file below
  ## it. The job that starts the walk sets it before any task is queued, and
  ## the team closes it when it is destroyed; a visitor runs before that, so
  ## it may use the handle. `noRootDirHandle` before the walk starts.
  if team.shared == nil: noRootDirHandle else: team.shared.rootDir

proc destroyWalkTeam*(team: var WalkTeam) {.raises: [].} =
  ## Frees a team, the nodes its stacks allocated, and the directories no
  ## job took. No job may use the team afterwards.
  let s = team.shared
  if s == nil:
    return
  team.shared = nil
  for i in 0 ..< s.workers:
    s.deques[i] = default(Deque[WalkTask])
  s.files = default(Deque[string])
  closeRootDir(s.rootDir)
  deallocShared(s.deques)
  deallocShared(s.slotTaken)
  freeIgnoreArena(s.arena)
  s.root = ""
  s.opts = default(WalkOptions)
  s.overrides = default(Overrides)
  s.setup = nil
  s.setupContext = nil
  deinitLock(s.lock)
  deinitCond(s.cond)
  deallocShared(s)

proc wakeWalkTeam*(team: ptr WalkTeam) =
  ## Wakes the jobs waiting for a directory. A stop or a cut is recorded
  ## under the run's result lock first, so a job that saw the flag clear
  ## under this lock is already waiting when the broadcast comes.
  if team == nil:
    return
  let s = team.shared
  if s != nil:
    withLock s.lock:
      broadcast s.cond

proc popTask(s: ptr WalkTeamShared, slot: int, task: var WalkTask): bool =
  ## Takes a queued file (or, with `batchFiles`, the files of one directory
  ## together), otherwise the newest directory of this job, and otherwise
  ## steals the oldest of another. A batch is bounded so a file that takes
  ## long holds back no more than its own directory's next few files. The
  ## caller holds `s.lock`.
  if s.files.len > 0:
    let first = s.files.popFirst()
    var paths = @[first]
    if s.batchFiles:
      let dir = parentDir(first)
      while paths.len < maxBatchFiles and s.files.len > 0 and
          parentDir(s.files[0]) == dir:
        paths.add s.files.popFirst()
      task = WalkTask(relDir: dir, files: paths)
    else:
      task = WalkTask(relDir: parentDir(first), files: paths)
    return true
  if s.deques[slot].len > 0:
    task = s.deques[slot].popLast()
    return true
  for step in 1 ..< s.workers:
    let other = (slot + step) mod s.workers
    if s.deques[other].len > 0:
      task = s.deques[other].popFirst()
      return true
  false

proc queuedTasks(s: ptr WalkTeamShared): int =
  ## The caller holds `s.lock`.
  result = s.files.len
  for i in 0 ..< s.workers:
    result += s.deques[i].len

proc hasTasks(s: ptr WalkTeamShared): bool =
  if s.files.len > 0:
    return true
  for i in 0 ..< s.workers:
    if s.deques[i].len > 0:
      return true

proc endIfDrained(s: ptr WalkTeamShared) =
  ## Ends the walk when no task is queued and no job reads a directory, so
  ## none can appear. The caller holds `s.lock`.
  if s.processing == 0 and not s.done and not hasTasks(s):
    s.done = true
    broadcast s.cond

proc raised(signal: WalkSignal): bool =
  signal != nil and signal[].load()

proc unpark(s: ptr WalkTeamShared, taken: int): int =
  ## Counts the left jobs to resume for the queued work, `taken` tasks of
  ## which other jobs are about to take. The caller holds `s.lock` and then
  ## resumes that many.
  if s.parked == 0 or raised(s.pause) or s.state != wtsStarted:
    return 0
  result = clamp(queuedTasks(s) - taken, 0, s.parked)
  s.parked -= result

proc unparkResumed(s: ptr WalkTeamShared): int =
  ## Counts the left jobs to resume once the pause flag is lowered. Each job
  ## that a signal is waking takes a queued task. The caller holds `s.lock`.
  unpark(s, s.signalled)

proc resumeWalkTeam*(team: ptr WalkTeam): int =
  ## Tells how many of the jobs that left the caller should start again,
  ## after it lowered the pause flag.
  if team == nil or team.shared == nil:
    return 0
  withLock team.shared.lock:
    result = unparkResumed(team.shared)

proc takeSlot(s: ptr WalkTeamShared): tuple[slot: int, owned: bool] =
  ## Picks a free deque. Past `workers` jobs the last one is shared. The
  ## caller holds `s.lock`.
  for i in 0 ..< s.workers:
    if not s.slotTaken[i]:
      s.slotTaken[i] = true
      return (i, true)
  (s.workers - 1, false)

proc dropTasks(s: ptr WalkTeamShared) =
  ## Discards the queued work. The caller holds `s.lock`.
  for i in 0 ..< s.workers:
    s.deques[i] = default(Deque[WalkTask])
  s.files = default(Deque[string])

proc wakeWaiting(s: ptr WalkTeamShared, tasks: int): int {.discardable.} =
  ## Wakes a waiting job for each new task and returns their number. Jobs
  ## that an earlier signal is already waking are not counted. The caller
  ## holds `s.lock`.
  assert s.signalled <= s.waiting
  result = clamp(tasks, 0, s.waiting - s.signalled)
  s.signalled += result
  for _ in 0 ..< result:
    signal s.cond

proc wakeForNew(s: ptr WalkTeamShared, added: int, takeNext, resume: bool): int =
  ## Wakes waiting jobs for `added` tasks that the caller queued, one of
  ## which it takes itself when `takeNext`, and counts the left jobs to
  ## resume when `resume`. The caller holds `s.lock`.
  wakeWaiting(
    s,
    if takeNext:
      max(added - 1, 0)
    else:
      added,
  )
  # Each job that a signal is waking, by this call or an earlier one, takes
  # a queued task, and so does this job. A paused team resumes no job, so
  # the count need not tell whether this job takes one.
  if resume:
    result = unpark(s, s.signalled + 1)

proc halting(s: ptr WalkTeamShared): bool =
  s.cancelled.load() or s.failed.load() or (s.stop != nil and s.stop[].load())

proc visitHere(
    s: ptr WalkTeamShared,
    relDir: string,
    paths: seq[string],
    visit: WalkVisitor,
    visitBatch: WalkBatchVisitor,
): bool =
  ## Visits files of `relDir` on this job: in batches with `visitBatch`,
  ## otherwise one at a time. Returns false when the walk should stop.
  if visitBatch == nil:
    for path in paths:
      if halting(s) or not visit(path):
        return false
    return true
  var at = 0
  while at < paths.len:
    if halting(s):
      return false
    let stop = min(at + maxBatchFiles, paths.len)
    if not visitBatch(relDir, paths[at ..< stop]):
      return false
    at = stop
  true

proc offerFiles(
    s: ptr WalkTeamShared,
    slot: int,
    relDir: string,
    files: var seq[string],
    children: var seq[WalkTask],
    visit: WalkVisitor,
    visitBatch: WalkBatchVisitor,
): bool =
  ## Queues `files`, all of `relDir`, for any job, or visits them here when
  ## the queue is full, and leaves the seq empty. Before it visits any, it
  ## queues `children`, so they do not wait for a large file. Returns false
  ## when the walk should stop.
  var queued = false
  withLock s.lock:
    if s.state != wtsStarted:
      return false
    if s.files.len < maxQueuedFiles:
      wakeWaiting(s, files.len)
      for file in files.mitems:
        s.files.addLast move(file)
      queued = true
    else:
      wakeWaiting(s, children.len)
      for child in children.mitems:
        s.deques[slot].addLast move(child)
      children.setLen(0)
  if not queued and not visitHere(s, relDir, files, visit, visitBatch):
    return false
  files.setLen(0)
  true

proc processWalkTask(
    s: ptr WalkTeamShared,
    slot: int,
    task: WalkTask,
    visit: WalkVisitor,
    visitBatch: WalkBatchVisitor,
    diagnostics: var seq[string],
    children: var seq[WalkTask],
    files: var seq[string],
    report: WalkReport,
    warn: IgnoreWarning,
): bool {.gcsafe.} =
  ## Visits the files of a task, or reads its directory and appends the
  ## directories to enter to `children`. The directory's files go to `visit`
  ## (or to `visitBatch`, when given), or with `queueFiles` to the queue; the
  ## last of them are left in `files` for the caller to queue. Returns false
  ## when the visitor asked to stop the walk.
  if task.files.len > 0:
    if halting(s):
      return false
    return visitHere(s, task.relDir, task.files, visit, visitBatch)
  var stack = task.stack
  if halting(s):
    return false
  let absDir =
    if task.relDir.len == 0:
      s.root
    else:
      s.root / task.relDir
  var opened = openEntries(s.rootDir, task.relDir, absDir, diagnostics)
  if not valid(opened):
    if diagnostics.len > 0 and report != nil:
      report()
    return true
  defer:
    closeEntries(opened)
  # As in `enterDirectory`, the listing shows which ignore files to read.
  var found: set[DirMarker]
  var entries: seq[Entry]
  let whole = readHead(opened, absDir, diagnostics, found, entries)
  if task.relDir.len > 0:
    stack.pushDir(
      task.relDir,
      diagnostics,
      skipEmpty = true,
      warn = warn,
      present = (if whole: found else: allDirMarkers),
    )
    if halting(s):
      return false
  when defined(shirabeTestHooks):
    while walkHold.load() and extractFilename(task.relDir) == "stuck":
      sleep(1)
  var batch: seq[string]
  template take(e: Entry) =
    if halting(s):
      return false
    let relPath =
      if task.relDir.len == 0:
        e.name
      else:
        task.relDir & DirSep & e.name
    let hidden = not s.opts.hidden and (e.hidden or hiddenName(e.name))
    case e.kind
    of ekDirectory:
      if skipEntry(
        addr stack,
        s.overrides,
        s.root,
        relPath,
        true,
        hidden,
        addr s.undecidedReported,
        diagnostics,
        warn,
      ):
        continue
      children.add WalkTask(relDir: relPath, stack: stack)
    of ekFile:
      if skipEntry(
        addr stack,
        s.overrides,
        s.root,
        relPath,
        false,
        hidden,
        addr s.undecidedReported,
        diagnostics,
        warn,
      ):
        continue
      if s.queueFiles:
        files.add relPath
        if files.len >= publishFiles:
          if diagnostics.len > 0 and report != nil:
            report()
          if not offerFiles(s, slot, task.relDir, files, children, visit, visitBatch):
            return false
      else:
        if diagnostics.len > 0 and report != nil:
          report()
        if visitBatch != nil:
          batch.add relPath
          if batch.len >= maxBatchFiles and
              flushBatch(visitBatch, task.relDir, batch) != wsDone:
            return false
        elif not visit(relPath):
          return false

  for entry in entries:
    take(entry)
  when not defined(windows):
    if not whole:
      for entry in readEntries(opened, absDir, diagnostics, found):
        take(entry)
  if flushBatch(visitBatch, task.relDir, batch) != wsDone:
    return false
  if diagnostics.len > 0 and report != nil:
    # The caller publishes what is left.
    report()
  true

proc startWalk(
    s: ptr WalkTeamShared,
    slot: int,
    diagnostics: var seq[string],
    report: WalkReport,
    warn: IgnoreWarning,
) =
  ## Reads the ignore files above the root on the job that got here first
  ## and queues the root directory. The other jobs wait on `state`.
  proc stopped(s: ptr WalkTeamShared): bool =
    # A stopped team does not read the config or open the root: either can
    # block.
    if s.stop == nil or not s.stop[].load():
      return false
    withLock s.lock:
      s.state = wtsStopped
      broadcast s.cond
    true

  if s.root.contains('\0'):
    diagnostics.add "unable to read '" & s.root & "': the path contains a NUL byte"
    # No `report` here, as in `walkParsed`: the caller hands `diagnostics` on
    # once the job returns, and a `report` that raised here would leave the
    # team unstarted.
    withLock s.lock:
      s.done = true
      s.state = wtsStarted
      broadcast s.cond
    return
  if stopped(s):
    return
  var global = none(GlobalRules)
  if s.setup != nil:
    try:
      global = s.setup(s.setupContext)
    except CatchableError as error:
      diagnostics.add "internal error while walking: " & error.msg
      # Walk without the global rules instead of loading them again.
      global = some(GlobalRules())
  try:
    var stack = newIgnoreStack(
      s.root,
      s.opts.ignoreFiles,
      diagnostics,
      systemEnv(),
      global = global,
      arena = s.arena,
      warn = warn,
      ignoreFilePaths = s.opts.ignoreFilePaths,
    )
    if stopped(s):
      return
    let rootDir = openRootDir(s.root, diagnostics)
    withLock s.lock:
      s.rootDir = rootDir
    if diagnostics.len > 0 and report != nil:
      report()
    withLock s.lock:
      if s.stop != nil and s.stop[].load():
        s.state = wtsStopped
      elif rootDir == noRootDirHandle:
        s.done = true
        s.state = wtsStarted
      else:
        s.deques[slot].addLast WalkTask(relDir: "", stack: move(stack))
        s.state = wtsStarted
      broadcast s.cond
  except CatchableError as error:
    diagnostics.add "internal error while walking: " & error.msg
    withLock s.lock:
      s.failed.store(true)
      s.state = wtsFailed
      broadcast s.cond

proc runWalkJob*(
    team: ptr WalkTeam,
    visit: WalkVisitor,
    diagnostics: var seq[string],
    idle: WalkIdle = nil,
    optional = false,
    resume: WalkResume = nil,
    report: WalkReport = nil,
    warn: IgnoreWarning = nil,
    visitBatch: WalkBatchVisitor = nil,
): WalkStatus =
  ## Runs one job of a parallel walk until the whole tree is read, the
  ## visitor stops the team, the shared stop flag is raised, or an internal
  ## error stops it. A job with nothing to do calls `idle` and waits for
  ## another job to queue work; it ends when no task is queued and no job
  ## reads a directory, so no further work can appear. Other jobs may still
  ## visit their last queued files then, and one of them may yet cut, stop or
  ## fail the team, which only it reports. Unreadable directories are reported
  ## in `diagnostics` and do not stop the rest of the walk; `report` is called
  ## while there are some, to hand them over early. Ignore files that cannot
  ## be read are told to `warn` without the team lock, or added to
  ## `diagnostics` without one. `visitBatch`, when given, receives the files
  ## of one directory in batches; `visit` is then never called and may be
  ## nil.
  ##
  ## An `optional` job does not wait: it ends with `wsLeft` when it finds no
  ## work while others may still make some, or when the team is paused. A job
  ## that queues work calls `resume` to start such jobs again, so a team with
  ## optional jobs passes it to all of them, and one job must not be optional.
  ## A `resume` that raises is told in `diagnostics` and fails a team that
  ## is still walking, as a visitor that raises does. An `idle` that raises
  ## is told the same way and fails the team unless it was cut or stopped.
  ## A team with `queueFiles` takes no optional jobs: files are also queued in
  ## the middle of a directory, where no job that left is started again. Such
  ## a job raises `ValueError` and fails the team, so the jobs already running
  ## end with `wsFailed`.
  if team == nil:
    return wsDone
  let s = team.shared
  if s == nil:
    return wsDone
  if optional and s.queueFiles:
    withLock s.lock:
      s.failed.store(true)
      s.state = wtsFailed
      broadcast s.cond
    raise
      newException(ValueError, "a walk team that queues files takes no optional jobs")
  var slot = 0
  var ownsSlot = false
  var initiator = false
  withLock s.lock:
    while s.state == wtsPending:
      if s.stop != nil and s.stop[].load():
        s.state = wtsStopped
        broadcast s.cond
        return wsStopped
      if s.initializing:
        if optional:
          inc s.parked
          return wsLeft
        wait(s.cond, s.lock)
      else:
        s.initializing = true
        initiator = true
        break
    (slot, ownsSlot) = takeSlot(s)
  if initiator:
    startWalk(s, slot, diagnostics, report, warn)

  var status = wsDone
  var idled = idle == nil
  # The task this job took while it handed over the last one's results, so
  # that one lock turn ends a directory and starts the next.
  var next: WalkTask
  var haveNext = false
  while true:
    var task: WalkTask
    var haveTask = false
    var callIdle = false
    if haveNext:
      task = move next
      haveNext = false
      haveTask = true
    else:
      withLock s.lock:
        while true:
          if s.state == wtsFailed:
            status = wsFailed
            break
          if s.state == wtsCut:
            status = wsCut
            break
          if s.state == wtsStopped:
            status = wsStopped
            break
          if s.done:
            break
          if s.stop != nil and s.stop[].load():
            s.state = wtsStopped
            dropTasks(s)
            broadcast s.cond
            status = wsStopped
            break
          if optional and raised(s.pause):
            inc s.parked
            status = wsLeft
            break
          if popTask(s, slot, task):
            if task.files.len == 0:
              inc s.processing
            else:
              # This may be the last file: the waiting jobs then end now, not
              # when it is visited.
              endIfDrained(s)
            haveTask = true
            break
          if s.processing == 0:
            endIfDrained(s)
            break
          if not idled:
            callIdle = true
            break
          if optional:
            # The others may be stuck in the file system, so this job does not
            # hold its worker for work that may never come.
            inc s.parked
            status = wsLeft
            break
          inc s.waiting
          wait(s.cond, s.lock)
          dec s.waiting
          # A job woken by a broadcast or spuriously may take the count of
          # one that a signal is still waking. That job is then counted
          # again and may get one signal too many, and a left job may be
          # resumed for nothing, but no wake is lost.
          if s.signalled > 0:
            dec s.signalled
    if callIdle:
      # Outside the lock, so look for work again before waiting.
      idled = true
      try:
        idle()
      except CatchableError as error:
        # An internal error, so the team fails as when a visitor raises. A
        # team that another job already ended keeps its state, and the error
        # is still told. This job holds no task, and ends here so that its
        # slot is given back.
        diagnostics.add "internal error while walking: " & error.msg
        withLock s.lock:
          if s.state == wtsStarted and not s.done:
            s.failed.store(true)
            s.state = wtsFailed
            dropTasks(s)
            broadcast s.cond
          status =
            case s.state
            of wtsFailed: wsFailed
            of wtsCut: wsCut
            of wtsStopped: wsStopped
            else: status
        break
      continue
    if not haveTask:
      break
    idled = idle == nil

    var files: seq[string]
    var children: seq[WalkTask]
    var completed = false
    var taskRaised = false
    try:
      completed = processWalkTask(
        s, slot, task, visit, visitBatch, diagnostics, children, files, report, warn
      )
    except CatchableError as error:
      taskRaised = true
      diagnostics.add "internal error while walking: " & error.msg
    var resumed = 0
    # A completed task leaves the team started and not stopped, cut or
    # failed, so this job takes its next task in the same lock turn without
    # the checks above. An optional job that the pause asks to leave goes
    # back to them.
    var takeNext = false
    withLock s.lock:
      if completed and s.state == wtsStarted and not s.cancelled.load() and
          not s.failed.load() and (s.stop == nil or not s.stop[].load()):
        takeNext = not (optional and raised(s.pause))
        let added = children.len + files.len
        for child in children.mitems:
          s.deques[slot].addLast move(child)
        for file in files.mitems:
          s.files.addLast move(file)
        # This job takes one of the new tasks itself, so no waiting job is
        # woken for it.
        resumed = wakeForNew(s, added, takeNext, resume != nil)
      else:
        completed = false
        if taskRaised or s.failed.load():
          s.failed.store(true)
          s.state = wtsFailed
          status = wsFailed
        elif s.stop != nil and s.stop[].load():
          s.state = wtsStopped
          status = wsStopped
        else:
          s.cancelled.store(true)
          s.state = wtsCut
          status = wsCut
        dropTasks(s)
        broadcast s.cond
      children.setLen(0)
      if task.files.len == 0:
        dec s.processing
      if takeNext and popTask(s, slot, next):
        haveNext = true
        if next.files.len == 0:
          inc s.processing
      endIfDrained(s)
    if resumed > 0:
      try:
        resume(resumed)
      except CatchableError as error:
        # An internal error, so the team fails as when a visitor raises. A
        # team that another job already ended keeps its state, and one that
        # read everything only lacks helpers it no longer needs, so this job
        # visits the files it holds. Either way the error is told.
        diagnostics.add "internal error while walking: " & error.msg
        withLock s.lock:
          # The jobs that `unpark` counted were not started.
          s.parked += resumed
          if s.state == wtsStarted and not s.done:
            s.failed.store(true)
            s.state = wtsFailed
            dropTasks(s)
            broadcast s.cond
          if s.state != wtsStarted:
            if haveNext:
              if next.files.len == 0:
                dec s.processing
              next = default(WalkTask)
              haveNext = false
            status =
              case s.state
              of wtsFailed: wsFailed
              of wtsCut: wsCut
              of wtsStopped: wsStopped
              else: status
        if not haveNext:
          break
    if not completed:
      break
  if ownsSlot:
    withLock s.lock:
      s.slotTaken[slot] = false
  status

when defined(shirabeTestHooks):
  proc processingDirs*(team: WalkTeam): int =
    ## Reports the directories that jobs took and did not finish.
    if team.shared != nil:
      withLock team.shared.lock:
        result = team.shared.processing

  proc takenSlots*(team: WalkTeam): int =
    ## Reports the deques that running jobs own.
    if team.shared != nil:
      withLock team.shared.lock:
        for i in 0 ..< team.shared.workers:
          if team.shared.slotTaken[i]:
            inc result

  proc waitingJobs*(team: WalkTeam): int =
    ## Reports the jobs that wait for work.
    if team.shared != nil:
      withLock team.shared.lock:
        result = team.shared.waiting

  proc signalledJobs*(team: WalkTeam): int =
    ## Reports the waiting jobs that a signal is waking.
    if team.shared != nil:
      withLock team.shared.lock:
        result = team.shared.signalled

  proc wakeWaitingJobs*(team: WalkTeam, tasks: openArray[int]): seq[int] =
    ## Wakes waiting jobs for each count of new tasks in one lock turn, as
    ## jobs that queue work before the woken ones take the lock back, and
    ## reports how many each woke.
    if team.shared != nil:
      withLock team.shared.lock:
        for n in tasks:
          result.add wakeWaiting(team.shared, n)

  proc queueResuming*(team: WalkTeam, counts: openArray[int], parked: int): seq[int] =
    ## Queues each count of tasks in one lock turn, as jobs that finish a
    ## directory and take one of its children, with `parked` jobs left, and
    ## reports how many left jobs each resumes. The tasks and the left jobs
    ## are taken back before the lock is released, so a woken job finds
    ## nothing.
    if team.shared != nil:
      let s = team.shared
      withLock s.lock:
        let queued = s.files.len
        let left = s.parked
        s.parked = parked
        for n in counts:
          for _ in 0 ..< n:
            s.files.addLast ""
          result.add wakeForNew(s, n, takeNext = true, resume = true)
          if s.files.len > queued:
            discard s.files.popLast()
        while s.files.len > queued:
          discard s.files.popLast()
        s.parked = left

  proc signalResuming*(
      team: WalkTeam, tasks: int, parked: int
  ): tuple[woken, resumed: int] =
    ## Queues `tasks` tasks and wakes waiting jobs for them, then counts the
    ## left jobs to resume as `resumeWalkTeam` does, with `parked` jobs left
    ## and no pause raised, all in one lock turn: the count is taken before
    ## the woken jobs take the lock back. The tasks and the left jobs are
    ## taken back before the lock is released, so a woken job finds nothing.
    if team.shared != nil:
      let s = team.shared
      withLock s.lock:
        let queued = s.files.len
        let left = s.parked
        s.parked = parked
        for _ in 0 ..< tasks:
          s.files.addLast ""
        result.woken = wakeWaiting(s, tasks)
        result.resumed = unparkResumed(s)
        while s.files.len > queued:
          discard s.files.popLast()
        s.parked = left

  proc countSignalled*(team: WalkTeam, jobs: int) =
    ## Counts `jobs` more waiting jobs that a signal is waking, with no job
    ## behind them, so none takes the lock back and a queued task stays
    ## queued. A negative count takes them back.
    if team.shared != nil:
      withLock team.shared.lock:
        team.shared.waiting += jobs
        team.shared.signalled += jobs

  proc parkedJobs*(team: WalkTeam): int =
    ## Reports the optional jobs that left and were not resumed.
    if team.shared != nil:
      withLock team.shared.lock:
        result = team.shared.parked

  proc arenaLevels*(team: WalkTeam): int =
    ## Reports the ignore levels a team's arena holds.
    if team.shared == nil:
      0
    else:
      levelCount(team.shared.arena)
