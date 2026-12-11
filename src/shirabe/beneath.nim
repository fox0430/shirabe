## Opens a path below an open directory without following a link in any of
## its components (POSIX only), or, for a walk that follows links, through
## every link with no guarantee that it stays below the directory.
##
## Linux 5.6 and later do the first in one `openat2` call with
## RESOLVE_NO_SYMLINKS and RESOLVE_BENEATH. Elsewhere, and where `openat2` is
## missing or refused (an older kernel, a seccomp filter), each component is
## opened with O_NOFOLLOW from the descriptor of the one before.

import std/[atomics, os, posix]

var O_DIRECTORY {.importc, header: "<fcntl.h>".}: cint
var O_NOFOLLOW {.importc, header: "<fcntl.h>".}: cint

proc openAt(
  dir: cint, path: cstring, flags: cint
): cint {.importc: "openat", header: "<fcntl.h>", sideEffect.}

const hasOpenat2 =
  defined(linux) and (
    defined(amd64) or defined(i386) or defined(arm64) or defined(arm) or defined(
      riscv64
    ) or defined(powerpc64) or defined(powerpc64el) or defined(s390x) or
    defined(loongarch64)
  )
  # openat2 is 437 on the architectures that share the generic syscall
  # table; others fall back to the loop.

when hasOpenat2:
  type OpenHow {.pure.} = object
    flags: uint64
    mode: uint64
    resolve: uint64

  const
    sysOpenat2 = clong(437)
    resolveNoSymlinks = 0x04'u64
    resolveBeneath = 0x08'u64

  var AT_FDCWD {.importc, header: "<fcntl.h>".}: cint

  proc syscall(
    number: clong, dir: cint, path: cstring, how: ptr OpenHow, size: csize_t
  ): clong {.importc: "syscall", header: "<unistd.h>", varargs, sideEffect.}

  const
    openat2Unknown = 0'u8 ## Not yet checked.
    openat2Works = 1'u8 ## There and allowed: a refused path is that path's.
    openat2Refused = 2'u8 ## Missing or filtered: opens go straight to the loop.

  var openat2State: Atomic[uint8] ## What the check of openat2 found, once it has run.

when defined(shirabeTestHooks):
  var forceComponentOpen*: Atomic[bool]
    ## Test hook: opens component by component even where openat2 works.

when defined(shirabeTestHooks) and hasOpenat2:
  var testOpenat2Error*: Atomic[int32]
    ## Test hook: an errno openat2 fails with, other than in the check, while
    ## it is not 0.
  var testOpenat2ProbeError*: Atomic[int32]
    ## Test hook: while it is not 0, the check makes no call and takes this
    ## errno as the answer.
  var openat2Probes*: Atomic[int] ## Test hook: how many times the check has run.

  proc openat2IsRefused*(): bool =
    ## Test hook: whether opens go straight to the loop.
    openat2State.load() == openat2Refused

  proc resetOpenat2State*() =
    ## Test hook: forgets what the check found, so that it runs again.
    openat2State.store(openat2Unknown)

  proc openat2Opens*(root: cint): bool =
    ## Test hook: whether a plain openat2 of `root` itself succeeds, asked
    ## without the check or any injected errno.
    var how = OpenHow(flags: uint64(O_RDONLY or O_CLOEXEC), resolve: resolveBeneath)
    while true:
      let n = syscall(sysOpenat2, root, cstring".", addr how, csize_t(sizeof(how)))
      if n >= 0:
        discard close(cint(n))
        return true
      if osLastError().int32 != EINTR:
        return false

proc isInterrupted(error: OSErrorCode): bool =
  error == OSErrorCode(EINTR)

proc openByComponent(
    root: cint, relPath: string, flags: cint, fd: var cint, follow = false
): OSErrorCode =
  let noFollow =
    if follow:
      cint(0)
    else:
      O_NOFOLLOW
  var parent = root
  var owned = false
  var at = 0
  while true:
    var stop = at
    while stop < relPath.len and relPath[stop] != DirSep:
      inc stop
    let last = stop >= relPath.len
    let name =
      if at < stop:
        relPath[at ..< stop]
      else:
        "."
    let stepFlags =
      if last:
        flags or noFollow
      else:
        O_RDONLY or O_DIRECTORY or noFollow or O_CLOEXEC
    var opened: cint
    while true:
      opened = openAt(parent, name.cstring, stepFlags)
      if opened >= 0:
        break
      let error = osLastError()
      if not isInterrupted(error):
        if owned:
          discard close(parent)
        return error
    if owned:
      discard close(parent)
    if last:
      fd = opened
      return OSErrorCode(0)
    parent = opened
    owned = true
    at = stop + 1

when hasOpenat2:
  proc callOpenat2(root: cint, path: string, how: var OpenHow): clong =
    when defined(shirabeTestHooks):
      let injected = testOpenat2Error.load()
      if injected != 0:
        errno = injected
        return -1
    syscall(sysOpenat2, root, path.cstring, addr how, csize_t(sizeof(how)))

  proc checkOpenat2(): uint8 =
    ## Whether openat2 is there and allowed, asked without touching a file:
    ## a size below the first version of `open_how` makes the kernel fail
    ## it with EINVAL before it reads anything, while a missing openat2
    ## fails with ENOSYS and a seccomp filter with its own errno. The
    ## answer is the same for every root, so it is asked about once:
    ## threads that meet a refused path together may each ask, and get the
    ## same answer.
    when defined(shirabeTestHooks):
      openat2Probes.atomicInc()
    var how = OpenHow()
    var error: int32
    when defined(shirabeTestHooks):
      error = testOpenat2ProbeError.load()
    while error == 0:
      let n = syscall(sysOpenat2, AT_FDCWD, cstring".", addr how, csize_t(0))
      if n >= 0:
        # Something between us and the kernel took the call and opened
        # the path: openat2 is there to use.
        discard close(cint(n))
        return openat2Works
      error = osLastError().int32
      if error == EINTR:
        error = 0
    if error == EINVAL: openat2Works else: openat2Refused

proc openBeneath*(root: cint, relPath: string, flags: cint, fd: var cint): OSErrorCode =
  ## Opens `relPath`, relative and without `..` components, below `root`
  ## with `flags`, refusing a symlink in any component. An empty `relPath`
  ## opens `root` itself. Returns 0 and sets `fd`, or returns the error.
  when hasOpenat2:
    var tryOpenat2 = openat2State.load(moRelaxed) != openat2Refused
    when defined(shirabeTestHooks):
      if forceComponentOpen.load():
        tryOpenat2 = false
    if tryOpenat2:
      var how = OpenHow(
        flags: uint64(cast[cuint](flags or O_NOFOLLOW)),
        resolve: resolveNoSymlinks or resolveBeneath,
      )
      let path = if relPath.len == 0: "." else: relPath
      while true:
        let n = callOpenat2(root, path, how)
        if n >= 0:
          fd = cint(n)
          return OSErrorCode(0)
        let error = osLastError()
        if isInterrupted(error):
          continue
        if error.int32 in [ENOSYS, E2BIG, EPERM, EINVAL]:
          # A kernel without openat2 answers ENOSYS, and a seccomp filter
          # that does not know it EPERM, but a FUSE filesystem may give
          # ENOSYS for one lookup and a fanotify listener EPERM for one
          # path. EINVAL is as ambiguous: a filter may answer it for every
          # call, a filesystem for this one open. The check tells them
          # apart once, so that one refused path does not send every later
          # open to the loop; a filter that answers EINVAL looks like a
          # working openat2, and costs one failed call per open. Either way
          # the loop opens this path, and gives its error.
          if openat2State.load(moRelaxed) == openat2Unknown:
            openat2State.store(checkOpenat2(), moRelaxed)
          break
        if error.int32 == EACCES:
          # A seccomp filter may answer EACCES for every call too. Unlike
          # EINVAL, the check tells it apart from a path the caller may not
          # open: with openat2 there and allowed, the error is this path's
          # own, and the loop would only find it again.
          if openat2State.load(moRelaxed) == openat2Unknown:
            openat2State.store(checkOpenat2(), moRelaxed)
          if openat2State.load(moRelaxed) == openat2Refused:
            break
        return error
  openByComponent(root, relPath, flags, fd)

proc openFollowing*(
    root: cint, relPath: string, flags: cint, fd: var cint
): OSErrorCode =
  ## Opens `relPath` relative to `root` with `flags`, following every link.
  ## Each component is opened from the one before, so a path crossing more
  ## links than one lookup allows (40 on Linux) or longer than PATH_MAX
  ## still opens. An empty `relPath` opens `root` itself. Returns 0 and sets
  ## `fd`, or returns the error.
  openByComponent(root, relPath, flags, fd, follow = true)
