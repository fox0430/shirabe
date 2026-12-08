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

  proc syscall(
    number: clong, dir: cint, path: cstring, how: ptr OpenHow, size: csize_t
  ): clong {.importc: "syscall", header: "<unistd.h>", varargs, sideEffect.}

  var openat2Refused: Atomic[bool]
    ## Set once openat2 fails in a way that says it is not available here,
    ## so later opens go straight to the loop.

when defined(shirabeTestHooks):
  var forceComponentOpen*: Atomic[bool]
    ## Test hook: opens component by component even where openat2 works.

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

proc openBeneath*(root: cint, relPath: string, flags: cint, fd: var cint): OSErrorCode =
  ## Opens `relPath`, relative and without `..` components, below `root`
  ## with `flags`, refusing a symlink in any component. An empty `relPath`
  ## opens `root` itself. Returns 0 and sets `fd`, or returns the error.
  when hasOpenat2:
    var tryOpenat2 = not openat2Refused.load(moRelaxed)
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
        let n = syscall(sysOpenat2, root, path.cstring, addr how, csize_t(sizeof(how)))
        if n >= 0:
          fd = cint(n)
          return OSErrorCode(0)
        let error = osLastError()
        if isInterrupted(error):
          continue
        if error.int32 in [ENOSYS, EPERM, E2BIG, EINVAL]:
          # Not available, or filtered: a seccomp policy that does not know
          # openat2 answers EPERM or ENOSYS.
          openat2Refused.store(true, moRelaxed)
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
