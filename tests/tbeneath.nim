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
