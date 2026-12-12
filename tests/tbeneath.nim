## Tests opening a path below a directory without following links, with
## openat2 where the kernel has it and component by component.

import std/unittest

when defined(posix):
  import std/[atomics, os, posix]
  import shirabe/beneath
  import support/fixture

  var O_DIRECTORY {.importc, header: "<fcntl.h>".}: cint

  proc openRoot(fixture: Fixture): cint =
    result = posix.open(fixture.root.cstring, O_RDONLY or O_DIRECTORY or O_CLOEXEC)
    doAssert result >= 0

  proc tryOpen(root: cint, rel: string, flags: cint): OSErrorCode =
    var fd: cint = -1
    result = openBeneath(root, rel, flags, fd)
    if result.int32 == 0:
      doAssert fd >= 0
      discard posix.close(fd)

  for byComponent in [false, true]:
    let mode = if byComponent: " (component by component)" else: ""

    test "opens a directory, a file and the root itself" & mode:
      forceComponentOpen.store(byComponent)
      defer:
        forceComponentOpen.store(false)
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a/b/c.txt", "x")
      let root = openRoot(fixture)
      defer:
        discard posix.close(root)
      let dirFlags = O_RDONLY or O_DIRECTORY or O_CLOEXEC
      check tryOpen(root, "a" / "b", dirFlags).int32 == 0
      check tryOpen(root, "", dirFlags).int32 == 0
      check tryOpen(root, "a" / "b" / "c.txt", O_RDONLY or O_CLOEXEC).int32 == 0
      check tryOpen(root, "a" / "missing", dirFlags).int32 == ENOENT

    test "refuses a link in the last component and in a parent" & mode:
      forceComponentOpen.store(byComponent)
      defer:
        forceComponentOpen.store(false)
      let fixture = newFixture()
      defer:
        fixture.remove()
      let outside = newFixture()
      defer:
        outside.remove()
      discard outside.file("d/secret.txt", "x")
      discard fixture.dir("a")
      discard fixture.symlink("a/link", outside.path("d"))
      discard fixture.symlink("top", outside.root)
      let root = openRoot(fixture)
      defer:
        discard posix.close(root)
      let dirFlags = O_RDONLY or O_DIRECTORY or O_CLOEXEC
      check tryOpen(root, "a" / "link", dirFlags).int32 != 0
      check tryOpen(root, "a" / "link" / "secret.txt", O_RDONLY).int32 != 0
      check tryOpen(root, "top" / "d", dirFlags).int32 != 0

  when declared(testOpenat2Error):
    template withOpenat2Hooks(body: untyped) =
      ## Runs `body` with openat2 unchecked, then clears every hook and what
      ## the check found, even when `body` fails.
      resetOpenat2State()
      defer:
        testOpenat2Error.store(0)
        testOpenat2ProbeError.store(0)
        resetOpenat2State()
      body

    test "paths openat2 refuses leave it in use and check it once":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.dir("a")
      discard fixture.dir("b")
      let root = openRoot(fixture)
      defer:
        discard posix.close(root)
      let dirFlags = O_RDONLY or O_DIRECTORY or O_CLOEXEC
      # Asked with a plain call, not the check: a check that wrongly finds
      # openat2 refused must fail this test, not skip it.
      if not openat2Opens(root):
        skip() # openat2 is missing or filtered here
      else:
        withOpenat2Hooks:
          let before = openat2Probes.load()
          for error in [EPERM, EINVAL, ENOSYS, E2BIG, EPERM, EINVAL]:
            # As a fanotify listener denies one directory, or a FUSE
            # filesystem fails one lookup: the loop opens it.
            testOpenat2Error.store(error)
            check tryOpen(root, "a", dirFlags).int32 == 0
            testOpenat2Error.store(0)
            check tryOpen(root, "b", dirFlags).int32 == 0
          check not openat2IsRefused()
          check openat2Probes.load() - before == 1

    test "a path openat2 denies gives its EACCES without the loop":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.dir("a")
      let root = openRoot(fixture)
      defer:
        discard posix.close(root)
      let dirFlags = O_RDONLY or O_DIRECTORY or O_CLOEXEC
      if not openat2Opens(root):
        skip() # openat2 is missing or filtered here
      else:
        withOpenat2Hooks:
          let before = openat2Probes.load()
          testOpenat2Error.store(EACCES)
          # The loop would open "a"; openat2's own answer is EACCES.
          check tryOpen(root, "a", dirFlags).int32 == EACCES
          check tryOpen(root, "a", dirFlags).int32 == EACCES
          check not openat2IsRefused()
          check openat2Probes.load() - before == 1

    test "openat2 a filter refuses everywhere goes to the loop":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.dir("a")
      let root = openRoot(fixture)
      defer:
        discard posix.close(root)
      let dirFlags = O_RDONLY or O_DIRECTORY or O_CLOEXEC
      for (error, probeError) in [
        (EPERM, EPERM),
        (EINVAL, EACCES),
        (EPERM, ENOSYS),
        (ENOSYS, ENOSYS),
        (E2BIG, ENOSYS),
        (EACCES, EACCES),
      ]:
        withOpenat2Hooks:
          let before = openat2Probes.load()
          testOpenat2Error.store(error)
          testOpenat2ProbeError.store(probeError)
          check tryOpen(root, "a", dirFlags).int32 == 0
          check openat2IsRefused()
          testOpenat2Error.store(0)
          check tryOpen(root, "a", dirFlags).int32 == 0
          check tryOpen(root, "a", dirFlags).int32 == 0
          check openat2Probes.load() - before == 1
