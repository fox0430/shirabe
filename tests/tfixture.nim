import std/[os, unittest]
when defined(posix):
  import std/posix
import support/fixture

suite "fixture":
  test "files and directories":
    let fixture = newFixture()
    defer:
      fixture.remove()

    let rootFile = fixture.file("root.txt", "root")
    check fileExists(rootFile)
    check readFile(rootFile) == "root"

    let nested = fixture.file("sub/deep/nested.txt", "nested")
    check fileExists(nested)
    check readFile(nested) == "nested"
    check fixture.path("sub/deep/nested.txt") == nested

    let emptyDir = fixture.dir("empty")
    check dirExists(emptyDir)

    let emptyFile = fixture.file("empty.txt")
    check fileExists(emptyFile)
    check getFileSize(emptyFile) == 0

  test "symlinks":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("target.txt", "x")
    discard fixture.dir("target-dir")

    var created = false
    try:
      discard fixture.symlink("file-link", "target.txt")
      discard fixture.symlink("dir-link", "target-dir")
      created = true
    except OSError:
      skip()

    if created:
      check symlinkExists(fixture.path("file-link"))
      check expandSymlink(fixture.path("file-link")) == "target.txt"
      check symlinkExists(fixture.path("dir-link"))
      check dirExists(fixture.path("dir-link"))

  test "fifos":
    when defined(posix):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let pipe = fixture.fifo("pipe")
      var info: Stat
      check lstat(pipe.cstring, info) == 0
      check S_ISFIFO(info.st_mode)
    else:
      skip()

  test "git directory marker":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let gitDir = fixture.gitDir(".git", infoExclude = "*.log\n")
    check dirExists(gitDir)
    check readFile(fixture.path(".git/info/exclude")) == "*.log\n"

  test "git file markers":
    let fixture = newFixture()
    defer:
      fixture.remove()

    let empty = fixture.file("plain/.git")
    check fileExists(empty)
    check readFile(empty) == ""

    let gitFile = fixture.gitFile("worktrees/wt", rel = "worktree/.git")
    check fileExists(gitFile)
    check readFile(gitFile) == "gitdir: worktrees/wt\n"

  test "jj marker":
    let fixture = newFixture()
    defer:
      fixture.remove()
    check dirExists(fixture.jjDir())
    check dirExists(fixture.path(".jj"))

  test "native paths":
    check nativePath("a/b") == "a" & $DirSep & "b"
    check nativePath("a") == "a"

  test "remove":
    let fixture = newFixture()
    let root = fixture.root
    discard fixture.file("a/b.txt", "x")
    fixture.remove()
    check not dirExists(root)
