## Compares the layered ignore stack with rg and fixed fixtures.

import std/[algorithm, options, os, osproc, random, sets, strtabs, strutils, unittest]
import shirabe/ignore/stack
import shirabe/ignore/[glob, globset]
import support/[fixture, gitignore, oracle, diagtext]
when not defined(windows):
  from std/posix import mkfifo

proc tableLookup(env: StringTableRef): EnvLookup =
  result = proc(key: string): Option[string] {.closure, gcsafe.} =
    if env.hasKey(key):
      some(env[key])
    else:
      none(string)

proc newTestStack(
    isolated: IsolatedEnv,
    root: string,
    sources: set[IgnoreSource] = allIgnoreSources,
    named: seq[string] = @[],
): IgnoreStack =
  var diagnostics: seq[Diagnostic]
  newIgnoreStack(
    root,
    sources,
    diagnostics,
    tableLookup(isolated.env),
    windows = false,
    ignoreFilePaths = named,
  )

proc collectFiles(
    stack: var IgnoreStack,
    absDir, relDir: string,
    showHidden: bool,
    diagnostics: var seq[Diagnostic],
    files: var seq[string],
) =
  ## Walks a tree with the same rules a real walk applies: an ignored
  ## directory is not entered, and hidden entries are dropped only when no
  ## rule matched.
  var paths: seq[string]
  for kind, path in walkDir(absDir):
    case kind
    of pcFile, pcDir:
      paths.add path
    of pcLinkToFile, pcLinkToDir:
      discard
  paths.sort()
  for path in paths:
    let name = path.extractFilename
    let isDir = dirExists(path)
    let rel =
      if relDir.len == 0:
        name
      else:
        relDir & "/" & name
    if stack.shouldSkip(rel, isDir, not showHidden and hiddenName(name)):
      continue
    if isDir:
      stack.pushDir(rel, diagnostics)
      collectFiles(stack, path, rel, showHidden, diagnostics, files)
      stack.popDir()
    else:
      files.add rel

proc stackFiles(
    isolated: IsolatedEnv,
    root: string,
    showHidden = false,
    sources: set[IgnoreSource] = allIgnoreSources,
    named: seq[string] = @[],
): seq[string] =
  var diagnostics: seq[Diagnostic]
  var stack = newTestStack(isolated, root, sources, named)
  collectFiles(stack, root, "", showHidden, diagnostics, result)
  result.sort()

template checkFiles(
    isolated, root, expected: untyped,
    showHidden = false,
    sources = allIgnoreSources,
    named: seq[string] = @[],
) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    let actual = stackFiles(isolated, root, showHidden, sources, named)
    var wanted = newSeq[string](expected.len)
    for i in 0 ..< expected.len:
      wanted[i] = expected[i]
    wanted.sort()
    if actual != wanted:
      checkpoint "stack has: " & $actual
      checkpoint "wanted: " & $wanted
    check actual == wanted

template checkAgainstRg(
    isolated, root: untyped,
    showHidden = false,
    sources = allIgnoreSources,
    checkAncestors = true,
    named: seq[string] = @[],
) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope. rg runs in `root`, so it counts the
  ## patterns of `named` from there as the stack does.
  block:
    let sourceSet: set[IgnoreSource] = sources
    let actual = stackFiles(isolated, root, showHidden, sourceSet, named)
    var args: seq[string]
    if showHidden:
      args.add "--hidden"
    if sourceSet == {}:
      args.add "--no-ignore"
    for path in named:
      args.add "--ignore-file=" & path
    var expected = rgFiles(isolated, root, args, checkAncestors)
    # rg lists native paths; the stack takes `/` separated ones.
    when defined(windows):
      for path in expected.mitems:
        path = path.replace('\\', '/')
    expected.sort()
    if actual != expected:
      checkpoint "stack has: " & $actual
      checkpoint "rg has: " & $expected
    check actual == expected

suite "repository markers":
  test "git directory, git files, and jj mark a repository":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    for dir in ["gitdir", "gitfile", "gitdirfile", "jj"]:
      discard fixture.dir(dir)
      discard fixture.file(dir / ".gitignore", "*.log\n")
      discard fixture.file(dir / "a.log")
    discard fixture.gitDir("gitdir/.git")
    discard fixture.file("gitfile/.git")
    discard fixture.gitFile("../missing", rel = "gitdirfile/.git")
    discard fixture.jjDir("jj/.jj")

    for dir in ["plain", "hg", "svn"]:
      discard fixture.dir(dir)
      discard fixture.file(dir / ".gitignore", "*.log\n")
      discard fixture.file(dir / "a.log")
    discard fixture.dir("hg/.hg")
    discard fixture.dir("svn/.svn")

    checkFiles(isolated, fixture.root, ["plain/a.log", "hg/a.log", "svn/a.log"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "dangling git and jj links are not repository markers":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.dir("sub")
    discard fixture.dir("jj")
    var created = false
    try:
      discard fixture.symlink("sub/.git", "../missing-gitdir")
      discard fixture.symlink("jj/.jj", "../missing-jj-dir")
      created = true
    except OSError:
      discard

    if created:
      for path in ["sub/a.log", "sub/b.txt", "jj/a.log", "jj/b.txt"]:
        discard fixture.file(path)
      checkFiles(isolated, fixture.root, ["jj/b.txt", "sub/b.txt"])
      checkFiles(isolated, fixture.path("sub"), ["b.txt"])
      if hasRg():
        checkAgainstRg(isolated, fixture.root)
        checkAgainstRg(isolated, fixture.path("sub"), checkAncestors = false)

suite "source strength and depth":
  test "stronger sources win across depth":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(
      ".gitignore", "a.txt\n!d.txt\n!g.txt\ne.txt\n" & "!e.txt\nf.txt\n!f.txt\nf.txt\n"
    )
    discard fixture.file(".ignore", "!a.txt\n!b.txt\nc.txt\n")
    discard fixture.file(".rgignore", "!c.txt\n")
    discard fixture.file("sub/.gitignore", "b.txt\ng.txt\n")
    discard fixture.file("sub/.ignore", "d.txt\n")
    for path in [
      "a.txt", "c.txt", "e.txt", "f.txt", "normal.txt", "sub/b.txt", "sub/d.txt",
      "sub/g.txt",
    ]:
      discard fixture.file(path)

    checkFiles(
      isolated, fixture.root, ["a.txt", "c.txt", "e.txt", "normal.txt", "sub/b.txt"]
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "the last match in one file wins":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(
      ".gitignore", "keep.txt\n!keep.txt\n" & "drop.txt\n!drop.txt\ndrop.txt\n"
    )
    discard fixture.file("keep.txt")
    discard fixture.file("drop.txt")

    checkFiles(isolated, fixture.root, ["keep.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

suite "repository scope":
  test "gitignore needs a repository but ignore does not":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file(".ignore", "*.tmp\n")
    discard fixture.file("a.log")
    discard fixture.file("b.tmp")
    discard fixture.file("c.txt")

    discard fixture.dir("repo/.git")
    discard fixture.file("repo/.gitignore", "*.log\n")
    discard fixture.file("repo/a.log")
    discard fixture.file("repo/b.txt")

    checkFiles(isolated, fixture.root, ["a.log", "c.txt", "repo/b.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "nested repositories cut outer gitignore and exclude":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(isolated.xdgConfigHome / "git" / "ignore", "*.glob\n")

    discard fixture.gitDir(".git", infoExclude = "*.excl\n")
    discard fixture.file(".gitignore", "*.log\n")
    for path in ["a.log", "b.excl", "c.glob", "d.txt"]:
      discard fixture.file(path)
    discard fixture.dir("sub/.git")
    discard fixture.file("sub/.gitignore", "*.txt\n")
    for path in [
      "sub/inner.log", "sub/inner.excl", "sub/inner.glob", "sub/inner.txt",
      "sub/keep.bak",
    ]:
      discard fixture.file(path)

    checkFiles(
      isolated,
      fixture.root,
      ["d.txt", "sub/inner.excl", "sub/inner.log", "sub/keep.bak"],
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  when not defined(windows):
    test "a special file named .git marks a nested repository":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.gitDir(".git")
      discard fixture.file(".gitignore", "*.log\n")
      discard fixture.dir("nested")
      if mkfifo(cstring(fixture.path("nested/.git")), 0o644) != 0:
        raiseOSError(osLastError())
      discard fixture.file("a.log")
      discard fixture.file("nested/a.log")

      checkFiles(isolated, fixture.root, ["nested/a.log"])
      if hasRg():
        checkAgainstRg(isolated, fixture.root)

    test "a FIFO as an ignore file is skipped instead of waited for":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.gitDir(".git")
      for name in ["sub/.ignore", "sub/.gitignore", ".git/info/exclude"]:
        discard fixture.fifo(name)
      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      stack.pushDir("sub", diagnostics)
      check diagnostics.len == 0
      check not stack.shouldSkip("sub/a.txt", false, false)

  test "leaving a nested repository restores the outer rules":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "*.log\n")
    # The nested repository is visited before the entries below, so its
    # boundary must be popped before they are matched.
    discard fixture.dir("a-repo/.jj")
    discard fixture.file("a-repo/inner.log")
    discard fixture.file("a-repo/keep.txt")
    discard fixture.file("z.log")
    discard fixture.file("z.txt")

    checkFiles(isolated, fixture.root, ["a-repo/inner.log", "a-repo/keep.txt", "z.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "a gitignore inside a directory anchors at that directory":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file("a/.gitignore", "b/\nc/d.txt\n")
    for path in [
      "a/b/x.txt", "a/keep.txt", "b/y.txt", "a/c/d.txt", "a/c/e.txt", "a/x/c/d.txt",
      "a/other/b/z.txt",
    ]:
      discard fixture.file(path)

    # `b/` matches every directory named b below a, while `c/d.txt` counts
    # from a and does not reach a/x/c/d.txt.
    checkFiles(
      isolated, fixture.root, ["a/c/e.txt", "a/keep.txt", "a/x/c/d.txt", "b/y.txt"]
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "an ignored directory is not entered, so nothing below is re-included":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "build/\n!build/keep.txt\n")
    discard fixture.file("build/keep.txt")
    discard fixture.file("build/other.txt")

    let stack = newTestStack(isolated, fixture.root)
    check stack.match("build", true) == imIgnored
    check stack.match("build", false) == imNone
    checkFiles(isolated, fixture.root, newSeq[string]())
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

suite "hidden entries":
  test "hidden is checked after the rules":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".git/HEAD")
    discard fixture.file(".git/config")
    discard fixture.file(".gitignore", "!*/\n!.hidden\n")
    discard fixture.file(".hidden")
    discard fixture.file(".other")
    discard fixture.file("normal")

    checkFiles(
      isolated, fixture.root, [".git/HEAD", ".git/config", ".hidden", "normal"]
    )
    checkFiles(
      isolated,
      fixture.root,
      [".git/HEAD", ".git/config", ".gitignore", ".hidden", ".other", "normal"],
      showHidden = true,
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root)
      checkAgainstRg(isolated, fixture.root, showHidden = true)

  test "hidden names":
    check hiddenName(".hidden")
    check hiddenName("a/.hidden")
    check not hiddenName("hidden")
    check not hiddenName("a/b")
    check not hiddenName("a.b")
    check hiddenName("a/.hidden/")
    check not hiddenName("/")
    when defined(windows):
      check hiddenName("a\\.hidden")

suite "walker paths":
  test "pushDir and match accept trailing and native separators":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file("a/b/.gitignore", "*.o\nc/\n")
    discard fixture.dir("a/b/c")

    var diagnostics: seq[Diagnostic]
    var stack = newTestStack(isolated, fixture.root)
    stack.pushDir("a/", diagnostics)
    stack.pushDir("a/b/", diagnostics)
    check stack.match("a/b/x.o", false) == imIgnored
    check stack.match("a/b/c/", true) == imIgnored
    check stack.match("a/b/x.txt", false) == imNone
    when defined(windows):
      stack.popDir()
      stack.pushDir("a\\b", diagnostics)
      check stack.match("a\\b\\x.o", false) == imIgnored
      check stack.shouldSkip("a\\b\\x.o", false, false)
    check diagnostics.len == 0

  test "the names pushDir looks for are noted without case":
    var found: set[DirMarker]
    for name in [".git", ".JJ", ".GitIgnore", ".ignore", ".rgIgnore"]:
      noteDirMarker(name, found)
    check found == allDirMarkers
    found = {}
    for name in ["git", ".gitignores", ".", ".jjx", "x.git", ".gi", "", "\u0131.git"]:
      noteDirMarker(name, found)
    check found == {}
    noteDirMarker(".g\u0131tignore", found)
    check found == allDirMarkers

  test "pushDir reads only the files its listing showed":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file("a/.gitignore", "x\n")
    discard fixture.file("a/.ignore", "y\n")
    discard fixture.gitDir("b/.git")
    discard fixture.file("b/.gitignore", "z\n")

    var diagnostics: seq[Diagnostic]
    var stack = newTestStack(isolated, fixture.root)
    stack.pushDir("a", diagnostics, present = {dmIgnore})
    check stack.match("a/x", false) == imNone
    check stack.match("a/y", false) == imIgnored
    stack.popDir()
    # Without `.git` listed, `b` is not taken for a repository of its own,
    # so its `.gitignore` still applies, as part of the outer one.
    stack.pushDir("b", diagnostics, present = {dmGitignore})
    check stack.match("b/z", false) == imIgnored
    stack.popDir()
    stack.pushDir("b", diagnostics, present = {})
    check stack.match("b/z", false) == imNone
    check diagnostics.len == 0

suite "arena lifetime":
  test "closing one copy leaves the other stack usable":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.file(".ignore", "*.log\n")
    discard fixture.dir("sub")

    var diagnostics: seq[Diagnostic]
    var original = newTestStack(isolated, fixture.root, {isDotIgnore})
    var copied = original
    closeIgnoreStack(original)
    closeIgnoreStack(original)

    check copied.match("a.log", false) == imIgnored
    copied.pushDir("sub", diagnostics)
    check copied.match("sub/a.log", false) == imIgnored
    copied.popDir()
    check diagnostics.len == 0
    closeIgnoreStack(copied)

  test "a borrowed arena outlives the stack that used it":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.file(".ignore", "*.log\n")

    let arena = newIgnoreArena()
    var diagnostics: seq[Diagnostic]
    var first = newIgnoreStack(
      fixture.root, {isDotIgnore}, diagnostics, tableLookup(isolated.env), arena = arena
    )
    var second = newIgnoreStack(
      fixture.root, {isDotIgnore}, diagnostics, tableLookup(isolated.env), arena = arena
    )
    closeIgnoreStack(first)
    freeIgnoreArena(arena)

    check second.match("a.log", false) == imIgnored
    closeIgnoreStack(second)

  test "a warning that raises while building a stack keeps no rule box":
    # A caller may turn a warning into an exception. The boxes of the named
    # and global files are then freed, so building again and again on a
    # shared arena holds nothing more.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(isolated.xdgConfigHome / "git" / "ignore", "*.glob\n")
    let named = isolated.root / "named-ignore"
    # A line over the 4 KiB limit is skipped with a warning.
    let long = repeat('x', 5000) & "\n"
    writeFile(named, "*.log\n")
    discard fixture.gitDir(".git")
    let arena = newIgnoreArena()
    defer:
      freeIgnoreArena(arena)
    let raising: IgnoreWarning = proc(message: string) {.closure, gcsafe.} =
      raise newException(ValueError, message)
    var diagnostics: seq[Diagnostic]

    proc build(warn: IgnoreWarning): IgnoreStack =
      newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
        arena = arena,
        warn = warn,
        ignoreFilePaths = [named],
      )

    # The named file warns before the root is entered, and the root's own
    # .ignore warns while it is entered, after the boxes are in use.
    for (namedText, rootText) in [(long & "*.log\n", ""), ("*.log\n", long)]:
      writeFile(named, namedText)
      writeFile(fixture.path(".ignore"), rootText)
      for i in 0 ..< 20:
        expect ValueError:
          discard build(raising)
      check boxCount(arena) == 0

    # Without the raise the stack keeps both boxes and uses them.
    var stack = build(nil)
    check boxCount(arena) == 2
    check stack.match("a.log", false) == imIgnored
    check stack.match("a.glob", false) == imIgnored
    closeIgnoreStack(stack)
    check diagnostics.len == 1

suite "repository reuse":
  test "a walk on one thread keeps no repository it left":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    for i in 0 ..< 20:
      let repo = "r" & $i
      discard fixture.gitDir(repo & "/.git")
      discard fixture.file(repo & "/.git/info/exclude", "only" & $i & "\n")
    var diagnostics: seq[Diagnostic]
    var stack = newTestStack(isolated, fixture.root)
    let before = repoCount(stack)
    for i in 0 ..< 20:
      let repo = "r" & $i
      stack.pushDir(repo, diagnostics)
      check stack.match(repo & "/only" & $i, false) == imIgnored
      # The rules of the repository left before are gone.
      check stack.match(repo & "/only" & $(i - 1), false) == imNone
      stack.popDir()
    check repoCount(stack) == before + 1
    check diagnostics.len == 0

  test "a level and repository no copy leads to are reused":
    # A parallel walk gives each directory a copy of its parent's stack. Once
    # no copy leads to a directory's level any longer, its rules go and the
    # node is filled again, so the walk holds the rules of the directories it
    # is still below rather than of every one it entered.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.gitDir(".git")
    for i in 0 ..< 20:
      let dir = "d" & $i
      discard fixture.gitDir(dir & "/.git")
      discard fixture.file(dir & "/.git/info/exclude", "excl" & $i & "\n")
      discard fixture.file(dir & "/.ignore", "only" & $i & "\n")
      # A repository with no rules of its own, entered next on the nodes the
      # one above has just left.
      discard fixture.gitDir("e" & $i & "/.git")
    let arena = newIgnoreArena()
    defer:
      freeIgnoreArena(arena)
    var diagnostics: seq[Diagnostic]
    var base = newIgnoreStack(
      fixture.root,
      allIgnoreSources,
      diagnostics,
      tableLookup(isolated.env),
      arena = arena,
    )
    let levels = levelCount(arena)
    let repos = repoCount(base)
    for i in 0 ..< 20:
      let dir = "d" & $i
      var child = base
      child.pushDir(dir, diagnostics)
      check child.match(dir & "/only" & $i, false) == imIgnored
      check child.match(dir & "/excl" & $i, false) == imIgnored
      closeIgnoreStack(child)
      # The reused level and repository keep nothing of the directory left
      # before, though the same names are looked up under the new one.
      let empty = "e" & $i
      var next = base
      next.pushDir(empty, diagnostics)
      check next.match(empty & "/only" & $i, false) == imNone
      check next.match(empty & "/excl" & $i, false) == imNone
      closeIgnoreStack(next)
    check levelCount(arena) == levels + 1
    check repoCount(base) == repos + 1

    # A level a copy still leads to keeps its rules, though the stack that
    # entered it is gone.
    var first = base
    first.pushDir("d0", diagnostics)
    var kept = first
    closeIgnoreStack(first)
    var second = base
    second.pushDir("d1", diagnostics)
    # The level `kept` leads to is not handed to `second`.
    check levelCount(arena) == levels + 2
    check kept.match("d0/only0", false) == imIgnored
    check kept.match("d0/excl0", false) == imIgnored
    check second.match("d1/only1", false) == imIgnored
    closeIgnoreStack(kept)
    closeIgnoreStack(second)
    closeIgnoreStack(base)
    check diagnostics.len == 0

  test "a warning that raises while entering a repository keeps no node":
    # A caller may turn a warning into an exception. The repository being
    # entered is then not allocated, so raising again and again holds nothing.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.gitDir(".git")
    discard fixture.gitDir("r/.git", infoExclude = "excl\n")
    # A line over the 4 KiB limit is skipped with a warning.
    discard fixture.file("r/.ignore", repeat('x', 5000) & "\n")
    let arena = newIgnoreArena()
    defer:
      freeIgnoreArena(arena)
    var diagnostics: seq[Diagnostic]
    var base = newIgnoreStack(
      fixture.root,
      allIgnoreSources,
      diagnostics,
      tableLookup(isolated.env),
      arena = arena,
    )
    let levels = levelCount(arena)
    let repos = repoCount(base)
    let raising: IgnoreWarning = proc(message: string) {.closure, gcsafe.} =
      raise newException(ValueError, message)
    for i in 0 ..< 20:
      var child = base
      expect ValueError:
        child.pushDir("r", diagnostics, warn = raising)
      # The stack is left as it was before the directory.
      check child.match("r/excl", false) == imNone
      closeIgnoreStack(child)
    check repoCount(base) == repos
    check levelCount(arena) == levels

    # Without the raise the repository is entered as usual.
    var child = base
    child.pushDir("r", diagnostics)
    check child.match("r/excl", false) == imIgnored
    check repoCount(base) == repos + 1
    closeIgnoreStack(child)
    closeIgnoreStack(base)
    check diagnostics.len == 1

suite "info/exclude":
  test "a git directory supplies info/exclude":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git", infoExclude = "*.log\n")
    discard fixture.file("a.log")
    discard fixture.file("b.txt")

    checkFiles(isolated, fixture.root, ["b.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "a relative gitdir without commondir keeps its own info/exclude":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitFile("gitdir", rel = "work/.git")
    discard fixture.file("work/gitdir/info/exclude", "*.log\n")
    discard fixture.file("work/a.log")
    discard fixture.file("work/b.txt")

    # git reads the gitdir's exclude when commondir is absent.
    checkFiles(isolated, fixture.path("work"), ["b.txt", "gitdir/info/exclude"])

  test "commondir points worktrees at the main info/exclude":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitFile("gitdirs/wt", rel = "work/.git")
    discard fixture.file("work/gitdirs/wt/commondir", "../common\n")
    discard fixture.file("work/gitdirs/common/info/exclude", "*.log\n")
    discard fixture.file("work/gitdirs/wt/info/exclude", "*.txt\n")
    discard fixture.file("work/a.log")
    discard fixture.file("work/b.txt")

    # The common git directory wins over the worktree gitdir's own exclude.
    checkFiles(
      isolated,
      fixture.path("work"),
      [
        "b.txt", "gitdirs/common/info/exclude", "gitdirs/wt/commondir",
        "gitdirs/wt/info/exclude",
      ],
    )

  # Windows drops trailing spaces from names, so " common " cannot exist there.
  when not defined(windows):
    test "commondir keeps leading and trailing spaces like git":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      discard fixture.gitFile("gitdirs/wt", rel = "work/.git")
      discard fixture.file("work/gitdirs/wt/commondir", "../ common \r\n")
      discard fixture.file("work/gitdirs/ common /info/exclude", "*.log\n")
      discard fixture.file("work/gitdirs/common/info/exclude", "*.txt\n")
      discard fixture.file("work/a.log")
      discard fixture.file("work/b.txt")

      # git strips only the trailing CR and LF, so the spaced name is used.
      checkFiles(
        isolated,
        fixture.path("work"),
        [
          "b.txt", "gitdirs/ common /info/exclude", "gitdirs/common/info/exclude",
          "gitdirs/wt/commondir",
        ],
      )

  test "anchored exclude patterns count from the repository root":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git", infoExclude = "/sub/root-only.log\nsub/exact.log\n")
    discard fixture.file("root-only.log")
    discard fixture.file("sub/root-only.log")
    discard fixture.file("sub/exact.log")
    discard fixture.file("sub/deep/root-only.log")
    discard fixture.file("sub/deep/exact.log")

    checkFiles(isolated, fixture.path("sub"), ["deep/root-only.log", "deep/exact.log"])

  test "a malformed gitfile does not supply info/exclude":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file("tabs/.git", "gitdir: tabs-gitdir\t\n")
    discard fixture.file("tabs/tabs-gitdir/info/exclude", "*.log\n")
    discard fixture.file("tabs/a.log")
    discard fixture.file("tabs/b.txt")

    discard fixture.file("extra/.git", "gitdir: extra-gitdir\nextra\n")
    discard fixture.file("extra/extra-gitdir/info/exclude", "*.log\n")
    discard fixture.file("extra/a.log")
    discard fixture.file("extra/b.txt")

    # git rejects both gitfiles, so their info/exclude does not apply.
    checkFiles(
      isolated, fixture.path("tabs"), ["a.log", "b.txt", "tabs-gitdir/info/exclude"]
    )
    checkFiles(
      isolated, fixture.path("extra"), ["a.log", "b.txt", "extra-gitdir/info/exclude"]
    )

suite "symlinked ignore files":
  test ".gitignore symlinks are not read, dot ignore symlinks are":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file("gitignore-target", "*.log\n")
    discard fixture.file("ignore-target", "*.tmp\n")
    discard fixture.file("rgignore-target", "*.rg\n")
    discard fixture.file("a.log")
    discard fixture.file("c.tmp")
    discard fixture.file("d.rg")
    discard fixture.file("b.txt")

    var created = false
    try:
      discard fixture.symlink(".gitignore", "gitignore-target")
      discard fixture.symlink(".ignore", "ignore-target")
      discard fixture.symlink(".rgignore", "rgignore-target")
      created = true
    except OSError:
      discard

    if created:
      # git does not follow a symlinked .gitignore; shirabe reads the dot
      # ignore files through symlinks.
      checkFiles(
        isolated,
        fixture.root,
        ["a.log", "b.txt", "gitignore-target", "ignore-target", "rgignore-target"],
      )

suite "ignore files above the root":
  test "gitignore rules reach the repository root":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "*.log\nsub/x.txt\nsub/\n*.o\n")
    discard fixture.file(".ignore", "*.up\n")
    discard fixture.file(".rgignore", "*.rgi\n")
    for path in [
      "sub/a.log", "sub/x.txt", "sub/y.txt", "sub/z.o", "sub/y.up", "sub/z.rgi",
      "sub/deep/a.log", "sub/deep/keep.txt",
    ]:
      discard fixture.file(path)

    let root = fixture.path("sub")
    checkFiles(isolated, root, ["y.txt", "deep/keep.txt"])
    if hasRg():
      checkAgainstRg(isolated, root, checkAncestors = false)

  test "dot ignore reaches above a repository, gitignore does not":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file(".ignore", "*.tmp\n")
    discard fixture.dir("repo/.git")
    discard fixture.file("repo/a.log")
    discard fixture.file("repo/b.tmp")
    discard fixture.file("repo/c.txt")

    let root = fixture.path("repo")
    checkFiles(isolated, root, ["a.log", "c.txt"])
    if hasRg():
      checkAgainstRg(isolated, root, checkAncestors = false)

  test "rules from above a repository do not apply":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file(".ignore", "*.tmp\n")
    discard fixture.dir("repo")
    discard fixture.file("repo/a.log")
    discard fixture.file("repo/b.tmp")

    checkFiles(isolated, fixture.path("repo"), ["a.log"])
    if hasRg():
      checkAgainstRg(isolated, fixture.path("repo"), checkAncestors = false)

  test "the root is canonicalized before walking up":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.dir("real/repo")
    discard fixture.dir("w")
    discard fixture.file("real/.ignore", "*.o\n")
    discard fixture.file("w/.ignore", "*.txt\n")
    discard fixture.file("real/repo/a.o")
    discard fixture.file("real/repo/b.txt")

    var created = false
    try:
      discard fixture.symlink("w/link", "../real/repo")
      created = true
    except OSError:
      discard

    if created:
      checkFiles(isolated, fixture.path("w/link"), ["b.txt"])
      if hasRg():
        checkAgainstRg(isolated, fixture.path("real/repo"), checkAncestors = false)

  when not defined(windows):
    test "a deleted current directory is a diagnostic, not an exception":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      let gone = fixture.dir("gone")
      let saved = getCurrentDir()
      setCurrentDir(gone)
      defer:
        setCurrentDir(saved)
      removeDir(gone)

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        "sub", allIgnoreSources, diagnostics, tableLookup(isolated.env), windows = false
      )
      check diagnostics.len == 1
      check diagnostics[0].startsWith("unable to resolve 'sub'")
      check stack.match("x.o", false) == imNone

  test "an ignored root directory is not matched itself":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "sub/\n*.o\n")
    discard fixture.file("sub/x.o")
    discard fixture.file("sub/y.txt")

    let root = fixture.path("sub")
    checkFiles(isolated, root, ["y.txt"])
    if hasRg():
      checkAgainstRg(isolated, root, checkAncestors = false)

suite "global ignore":
  test "patterns mix basename matching with repository-root anchors":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(
      isolated.xdgConfigHome / "git" / "ignore",
      "*.glob\n/root-only.anchor\nsub/exact.anchor\n",
    )

    discard fixture.gitDir(".git")
    for path in [
      "top.glob", "root-only.anchor", "sub/x.glob", "sub/root-only.anchor",
      "sub/exact.anchor", "sub/deep/exact.anchor", "sub/deep/other.glob",
    ]:
      discard fixture.file(path)

    checkFiles(
      isolated, fixture.root, ["sub/root-only.anchor", "sub/deep/exact.anchor"]
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

    # Anchors stay at the repository root even when the walk starts below it.
    checkFiles(isolated, fixture.path("sub"), ["root-only.anchor", "deep/exact.anchor"])

  test "core.excludesFile is used":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let ignores = isolated.home / "my-ignore"
    writeFile(ignores, "*.log\n")
    writeFile(
      isolated.home / ".gitconfig",
      "[core]\n\texcludesFile = " & configPath(ignores) & "\n",
    )

    discard fixture.gitDir(".git")
    discard fixture.file("a.log")
    discard fixture.file("b.txt")

    checkFiles(isolated, fixture.root, ["b.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "the system config names an excludesFile":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let ignores = isolated.home / "system-ignore"
    writeFile(ignores, "*.log\n")
    let system = isolated.root / "systemconfig"
    writeFile(system, "[core]\n\texcludesFile = " & configPath(ignores) & "\n")
    isolated.env.del("GIT_CONFIG_NOSYSTEM")
    isolated.env["GIT_CONFIG_SYSTEM"] = system

    initRepository(isolated, fixture.root)
    discard fixture.file("a.log")
    discard fixture.file("b.txt")

    checkFiles(isolated, fixture.root, ["b.txt"])
    # rg reads GIT_CONFIG_SYSTEM since 15.2.0.
    if hasRg() and rgAtLeast(15, 2):
      checkAgainstRg(isolated, fixture.root)
    if hasGit():
      check checkIgnored(isolated, fixture.root, ["a.log", "b.txt"]) ==
        toHashSet(["a.log"])

    # GIT_CONFIG_NOSYSTEM leaves it out, as in git; rg 16.0.0 reads it anyway.
    isolated.env["GIT_CONFIG_NOSYSTEM"] = "1"
    checkFiles(isolated, fixture.root, ["a.log", "b.txt"])
    if hasGit():
      check checkIgnored(isolated, fixture.root, ["a.log", "b.txt"]).len == 0

  test "the last excludesFile inside [core] wins":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    let xdgRules = isolated.xdgConfigHome / "xdg-ignore"
    let aliasRules = isolated.home / "alias-ignore"
    let firstRules = isolated.home / "first-ignore"
    let lastRules = isolated.home / "last-ignore"
    writeFile(xdgRules, "*.xdg\n")
    writeFile(aliasRules, "*.alias\n")
    writeFile(firstRules, "*.first\n")
    writeFile(lastRules, "*.last\n")
    writeFile(
      isolated.xdgConfigHome / "git" / "config",
      "[core]\n\texcludesFile = " & configPath(xdgRules) & "\n",
    )
    writeFile(
      isolated.home / ".gitconfig",
      "[alias]\n\texcludesFile = " & configPath(aliasRules) & "\n" &
        "[core]\n\texcludesFile = " & configPath(firstRules) & "\n" &
        "[core]\n\texcludesFile = " & configPath(lastRules) & "\n",
    )

    # A real repository, so git can be asked as well.
    initRepository(isolated, fixture.root)
    for path in ["a.xdg", "b.alias", "c.first", "d.last", "e.txt"]:
      discard fixture.file(path)

    # git-aligned: only the last value in a [core] section of the later
    # config file applies, so rg is not the oracle here.
    checkFiles(isolated, fixture.root, ["a.xdg", "b.alias", "c.first", "e.txt"])
    if hasGit():
      check checkIgnored(
        isolated, fixture.root, ["a.xdg", "b.alias", "c.first", "d.last", "e.txt"]
      ) == toHashSet(["d.last"])

  test "a jj repository gets the global rules too":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(isolated.xdgConfigHome / "git" / "ignore", "*.log\n")

    discard fixture.jjDir(".jj")
    discard fixture.file("a.log")
    discard fixture.file("b.txt")

    checkFiles(isolated, fixture.root, ["b.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

  test "global rules need a repository":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(isolated.xdgConfigHome / "git" / "ignore", "*.log\n")

    discard fixture.file("a.log")
    discard fixture.file("b.txt")

    checkFiles(isolated, fixture.root, ["a.log", "b.txt"])
    if hasRg():
      checkAgainstRg(isolated, fixture.root)

suite "WalkOptions.ignoreFiles":
  test "each source can be disabled on its own":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(isolated.xdgConfigHome / "git" / "ignore", "*.glob\n")

    discard fixture.gitDir(".git", infoExclude = "*.excl\n")
    discard fixture.file(".gitignore", "*.git\n")
    discard fixture.file(".ignore", "*.dot\n")
    for name in ["a.git", "b.dot", "c.excl", "d.glob", "e.txt"]:
      discard fixture.file(name)

    proc verdicts(sources: set[IgnoreSource]): seq[bool] =
      let stack = newTestStack(isolated, fixture.root, sources)
      for name in ["a.git", "b.dot", "c.excl", "d.glob", "e.txt"]:
        result.add stack.match(name, false) == imIgnored

    check verdicts({}) == @[false, false, false, false, false]
    check verdicts(allIgnoreSources) == @[true, true, true, true, false]
    check verdicts({isGit}) == @[true, false, false, false, false]
    check verdicts({isDotIgnore}) == @[false, true, false, false, false]
    check verdicts({isGitExclude}) == @[false, false, true, false, false]
    check verdicts({isGitGlobal}) == @[false, false, false, true, false]
    check verdicts({isGit, isDotIgnore}) == @[true, true, false, false, false]

  test "no sources still drops hidden entries through shouldSkip":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()

    discard fixture.file(".hidden")
    let stack = newTestStack(isolated, fixture.root, {})
    check stack.match(".hidden", false) == imNone
    check stack.shouldSkip(".hidden", false, hidden = true)
    check not stack.shouldSkip(".hidden", false, hidden = false)
    checkFiles(isolated, fixture.root, newSeq[string](), sources = {})
    checkFiles(isolated, fixture.root, [".hidden"], showHidden = true, sources = {})

const
  randomNames = [
    "a", "b", "foo", "bar", "gen", "logs", "x.txt", "y.log", "z.txt", "a.txt", "deep",
    "sub", "mid", "keep.bak",
  ]
  randomPatterns = [
    "a", "b", "foo", "bar", "gen", "*.txt", "*.log", "a*", "?o", "[ab]", "[ab].txt",
    "gen/", "/a", "/foo", "sub/a", "**/bar", "logs/**", "a/**/b.txt", "!a", "!*.txt",
    "!foo", "!gen/", "a/*", "**/gen",
  ]

proc randomStackTrees(rng: var Rand, fixture: Fixture) =
  var dirs = @[""]
  for _ in 0 ..< rng.rand(10 .. 30):
    let parent = dirs[rng.rand(dirs.high)]
    let name = randomNames[rng.rand(randomNames.high)]
    let path =
      if parent.len == 0:
        name
      else:
        parent & "/" & name
    if fileExists(fixture.path(path)) or dirExists(fixture.path(path)):
      continue
    let isDir = path.count('/') < 3 and rng.rand(2) == 0
    if isDir:
      discard fixture.dir(path)
      dirs.add path
    else:
      discard fixture.file(path)
  for dir in dirs:
    for source in [".gitignore", ".ignore", ".rgignore"]:
      if rng.rand(2) == 0:
        continue
      var content: string
      for _ in 0 ..< rng.rand(1 .. 4):
        content.add randomPatterns[rng.rand(randomPatterns.high)]
        content.add '\n'
      let path =
        if dir.len == 0:
          source
        else:
          dir & "/" & source
      discard fixture.file(path, content)

suite "input limits":
  test "an ignore file over 8 MiB only drops its rules":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.gitDir(".git")
    discard fixture.file("a.log")
    discard fixture.file("b.txt")
    writeFile(fixture.path(".gitignore"), "*.log\n" & "#".repeat(8 * 1024 * 1024))

    var diagnostics: seq[Diagnostic]
    var stack = newIgnoreStack(
      fixture.root,
      allIgnoreSources,
      diagnostics,
      tableLookup(isolated.env),
      windows = false,
    )
    check diagnostics.len == 1
    if diagnostics.len == 1:
      check "too large" in diagnostics[0]
      check ".gitignore" in diagnostics[0]
    # The rules of the oversized file are dropped, so `a.log` shows up.
    check not stack.shouldSkip("a.log", false, false)
    check not stack.shouldSkip("b.txt", false, false)

  test "ignore files over the path's byte limit only drop their rules":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # Both files fit on their own; together they take the path past the
      # limit, so the nested file's rules are dropped. Leave headroom above
      # the files, since an ancestor's `.ignore` counts against the path too.
      discard fixture.file(".ignore", "z\n".repeat(30_000) & "*.log\n")
      discard fixture.file("sub/.ignore", "z\n".repeat(30_000) & "*.tmp\n")
      discard fixture.file("sub/deep/.ignore", "*.json\n")
      discard fixture.file("sub/a.log")
      discard fixture.file("sub/b.tmp")
      discard fixture.file("sub/c.txt")
      discard fixture.file("sub/deep/c.json")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check stack.match("sub/a.log", false) == imIgnored
      check stack.match("sub/b.tmp", false) == imNone
      stack.pushDir("sub", diagnostics)
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check "100000 bytes" in diagnostics[0]
        check ".ignore" in diagnostics[0]
      check stack.match("sub/a.log", false) == imIgnored
      check stack.match("sub/b.tmp", false) == imNone
      check stack.match("sub/c.txt", false) == imNone
      # The dropped file counts for nothing, so a file deeper down still fits.
      stack.pushDir("sub/deep", diagnostics)
      check diagnostics.len == 1
      check stack.match("sub/deep/c.json", false) == imIgnored
    else:
      skip()

  test "an ignore file of comments fits whatever room the path has left":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The comments alone are more bytes than the whole limit, but a file
      # with no rules counts for nothing.
      discard fixture.file(".ignore", "*.log\n")
      discard fixture.file("sub/.ignore", "# note\n".repeat(20_000))
      discard fixture.file("sub/deep/.ignore", "*.json\n")
      discard fixture.file("sub/a.log")
      discard fixture.file("sub/deep/c.json")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      stack.pushDir("sub", diagnostics)
      stack.pushDir("sub/deep", diagnostics)
      check diagnostics.len == 0
      check stack.match("sub/a.log", false) == imIgnored
      check stack.match("sub/deep/c.json", false) == imIgnored
    else:
      skip()

  test "only an ignore file's rule lines count against the path":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The comments are more bytes than the whole limit; the one rule beside
      # them is all the file counts, so its rules are kept.
      discard fixture.file(".ignore", "# note\n".repeat(20_000) & "*.tmp\n")
      discard fixture.file("a.tmp")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check stack.match("a.tmp", false) == imIgnored
    else:
      skip()

  test "a rule line's trailing spaces do not count against the path":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The parser drops the spaces, so the line counts only its pattern.
      discard fixture.file(".ignore", "*.o" & " ".repeat(200_000) & "\n")
      discard fixture.file("a.o")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check stack.match("a.o", false) == imIgnored
    else:
      skip()

  test "an ignore file dropped for the path's limit says only that":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The nested file's rules overrun the room left. Its too-long line is
      # not reported on its own, since the whole file is dropped.
      discard fixture.file(".ignore", "z\n".repeat(30_000))
      discard fixture.file(
        "sub/.ignore", "x".repeat(5000) & "\n" & "z\n".repeat(30_000) & "*.tmp\n"
      )
      discard fixture.file("sub/b.tmp")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      stack.pushDir("sub", diagnostics)
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
      check stack.match("sub/b.tmp", false) == imNone
    else:
      skip()

  test "an ignore file over the size limit says so when the path has less room":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # The path has far less than 8 MiB left; the file is too large for any
      # path, and the message says that rather than blaming the path.
      discard fixture.file(".ignore", "*.log\n" & "#".repeat(8 * 1024 * 1024))
      discard fixture.file("a.log")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "ignore file too large" in diagnostics[0]
        check "over 8 MiB" in diagnostics[0]
        check "for one path" notin diagnostics[0]
      check stack.match("a.log", false) == imNone
    else:
      skip()

  test "ignore files over the path's rule limit only drop their rules":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # As with the byte limit, leave headroom for the rules an ancestor's
      # `.ignore` could add: both files fit alone, together they do not.
      discard fixture.file(".ignore", "*.log\n" & "z\n".repeat(6_000))
      discard fixture.file("sub/.ignore", "*.tmp\n" & "z\n".repeat(6_000))
      discard fixture.file("sub/a.log")
      discard fixture.file("sub/b.tmp")

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check stack.match("sub/a.log", false) == imIgnored
      stack.pushDir("sub", diagnostics)
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check "10000 rules" in diagnostics[0]
      check stack.match("sub/a.log", false) == imIgnored
      check stack.match("sub/b.tmp", false) == imNone
    else:
      skip()

  test "ignore files over the path's wildcard limit only drop their rules":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # Each file holds 60 bytes of wildcard patterns and many literals,
      # which a compare decides and the limit does not count.
      discard
        fixture.file(".ignore", "*.log\n" & "x?y\n".repeat(20) & "lit\n".repeat(500))
      discard fixture.file("sub/.ignore", "*.tmp\n" & "x?z\n".repeat(20))
      discard fixture.file("sub/deep/.ignore", "*.json\n")
      discard fixture.file("sub/a.log")
      discard fixture.file("sub/b.tmp")
      discard fixture.file("sub/deep/c.json")

      let previous = pathMatcherBytesLimit
      pathMatcherBytesLimit = 100
      defer:
        pathMatcherBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check stack.match("sub/a.log", false) == imIgnored
      stack.pushDir("sub", diagnostics)
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check "100 bytes of wildcard patterns" in diagnostics[0]
      check stack.match("sub/a.log", false) == imIgnored
      check stack.match("sub/b.tmp", false) == imNone
      # A file of patterns a compare decides still fits.
      stack.pushDir("sub/deep", diagnostics)
      check diagnostics.len == 1
      check stack.match("sub/deep/c.json", false) == imIgnored
    else:
      skip()

  test "ignore files above the root count against the path's limit":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.file(".ignore", "*.log\n" & "x\n".repeat(6_000))
      discard fixture.file("sub/.ignore", "*.tmp\n" & "x\n".repeat(6_000))
      discard fixture.file("sub/a.log")
      discard fixture.file("sub/b.tmp")

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.path("sub"),
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      # The file above the root takes most of the path's rules, so the file
      # at the root does not fit.
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check ".ignore" in diagnostics[0]
      check stack.match("a.log", false) == imIgnored
      check stack.match("b.tmp", false) == imNone
    else:
      skip()

  test "the global file counts against the limit of paths in a repository":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.gitDir(".git")
      discard fixture.file(".ignore", "*.log\n" & "x\n".repeat(6_000))
      discard fixture.file("a.log")
      discard fixture.file("a.glob")
      createDir(isolated.xdgConfigHome / "git")
      writeFile(
        isolated.xdgConfigHome / "git" / "ignore", "*.glob\n" & "g\n".repeat(6_000)
      )

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      # The global file takes most of the path's rules, so the root `.ignore`
      # does not fit and only its rules are dropped.
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check ".ignore" in diagnostics[0]
      check stack.match("a.glob", false) == imIgnored
      check stack.match("a.log", false) == imNone
    else:
      skip()

  test "global rules a caller builds count against the limit too":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.gitDir(".git")
      discard fixture.file(".ignore", "*.log\n" & "x\n".repeat(6_000))
      discard fixture.file("a.log")
      discard fixture.file("a.glob")

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      # As in the test above, but with no file behind the rules: they still
      # take most of the path's rules.
      let global =
        initGlobalRules(some(parseIgnoreRules("*.glob\n" & "g\n".repeat(6_000))))
      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
        global = some(global),
      )
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check ".ignore" in diagnostics[0]
      check stack.match("a.glob", false) == imIgnored
      check stack.match("a.log", false) == imNone
    else:
      skip()

  test "global rules a caller builds over the limit are left out":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.gitDir(".git")
      discard fixture.file("a.glob")

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      let global =
        initGlobalRules(some(parseIgnoreRules("*.glob\n" & "g\n".repeat(12_000))))
      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
        global = some(global),
      )
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "global ignore file over the limit for one path" in diagnostics[0]
        check "''" notin diagnostics[0]
      check stack.match("a.glob", false) == imNone
    else:
      skip()

  test "loaded global rules cannot be swapped for others":
    # The bytes of a loaded file are kept out of reach, so rules from
    # elsewhere are built anew and counted from their own patterns.
    var global = GlobalRules()
    check compiles(some(parseIgnoreRules("*.glob\n")))
    check not compiles(global.rules = some(parseIgnoreRules("*.glob\n")))
    check compiles(global.rules.isSome)

  test "a global ignore file that fits the limit exactly still applies":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # No newline after the last rule, so the file is charged one byte less
      # than its patterns written one line each.
      let content = "x\n".repeat(500) & "*.log"
      let ignores = isolated.home / "my-ignore"
      writeFile(ignores, content)
      writeFile(
        isolated.home / ".gitconfig",
        "[core]\n\texcludesFile = " & configPath(ignores) & "\n",
      )
      discard fixture.gitDir(".git")
      discard fixture.file("a.log")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = content.len
      defer:
        pathIgnoreBytesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check stack.match("a.log", false) == imIgnored
    else:
      skip()

  test "a repository above the root is charged where the path enters it":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # Above the repository, `.ignore` is charged before the repository
      # brings in the global file, wherever the walk starts. The global file
      # then does not fit, so it is left out in the repository.
      discard fixture.file(".ignore", "*.log\n" & "x\n".repeat(6_000))
      discard fixture.gitDir("repo/.git")
      discard fixture.file("repo/sub/a.log")
      discard fixture.file("repo/sub/a.glob")
      createDir(isolated.xdgConfigHome / "git")
      writeFile(
        isolated.xdgConfigHome / "git" / "ignore", "*.glob\n" & "g\n".repeat(6_000)
      )

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      for (root, sub) in [("repo", "sub/"), ("repo/sub", "")]:
        checkpoint "rooted at " & root
        var diagnostics: seq[Diagnostic]
        var stack = newIgnoreStack(
          fixture.path(root),
          allIgnoreSources,
          diagnostics,
          tableLookup(isolated.env),
          windows = false,
        )
        if root == "repo":
          stack.pushDir("sub", diagnostics)
        check diagnostics.len == 1
        if diagnostics.len == 1:
          check "over the limit for one path" in diagnostics[0]
          check isolated.xdgConfigHome in diagnostics[0]
        check stack.match(sub & "a.log", false) == imIgnored
        check stack.match(sub & "a.glob", false) == imNone
    else:
      skip()

  test "a nested repository does not count the outer repository's rules":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.gitDir(".git")
      discard fixture.file(".gitignore", "*.a\n" & "x\n".repeat(6_000))
      discard fixture.gitDir("inner/.git")
      discard fixture.file("inner/.gitignore", "*.b\n" & "y\n".repeat(6_000))
      discard fixture.file("inner/x.b")
      discard fixture.file("other/.gitignore", "*.c\n" & "z\n".repeat(5_000))
      discard fixture.file("other/x.c")

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      # The outer `.gitignore` does not apply inside `inner`, so the inner
      # one fits whether the walk starts above it or at it.
      var diagnostics: seq[Diagnostic]
      var outer = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      outer.pushDir("inner", diagnostics)
      check diagnostics.len == 0
      check outer.match("inner/x.b", false) == imIgnored

      var inner = newIgnoreStack(
        fixture.path("inner"),
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      check diagnostics.len == 0
      check inner.match("x.b", false) == imIgnored

      # Back in the outer repository its `.gitignore` counts again.
      outer.popDir()
      outer.pushDir("other", diagnostics)
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
      check outer.match("other/x.c", false) == imNone
    else:
      skip()

  test "a global file over the limit is reported once a walk":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.file(".ignore", "x\n".repeat(6_000))
      for name in ["one", "two"]:
        discard fixture.gitDir(name & "/.git")
        discard fixture.file(name & "/a.glob")
      createDir(isolated.xdgConfigHome / "git")
      writeFile(
        isolated.xdgConfigHome / "git" / "ignore", "*.glob\n" & "g\n".repeat(6_000)
      )

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      for name in ["one", "two"]:
        stack.pushDir(name, diagnostics)
        check stack.match(name & "/a.glob", false) == imNone
        stack.popDir()
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check isolated.xdgConfigHome in diagnostics[0]
    else:
      skip()

  test "the global file counts only on paths inside a repository":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      discard fixture.file(".ignore", "*.log\n" & "x\n".repeat(3_000))
      discard fixture.file("a.log")
      discard fixture.file("a.glob")
      discard fixture.gitDir("repo/.git")
      discard fixture.file("repo/.ignore", "*.tmp\n" & "z\n".repeat(1_000))
      discard fixture.file("repo/b.glob")
      discard fixture.file("repo/b.tmp")
      discard fixture.file("plain/.ignore", "*.tmp\n" & "z\n".repeat(1_000))
      discard fixture.file("plain/c.tmp")
      createDir(isolated.xdgConfigHome / "git")
      writeFile(
        isolated.xdgConfigHome / "git" / "ignore", "*.glob\n" & "g\n".repeat(6_000)
      )

      let previous = pathIgnoreRulesLimit
      pathIgnoreRulesLimit = 10_000
      defer:
        pathIgnoreRulesLimit = previous

      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        allIgnoreSources,
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
      )
      # Outside a repository the global rules do not apply, so they leave
      # the root `.ignore` its room.
      check diagnostics.len == 0
      check stack.match("a.log", false) == imIgnored
      check stack.match("a.glob", false) == imNone

      # A repository brings them in, and with them the repository's
      # `.ignore` no longer fits.
      stack.pushDir("repo", diagnostics)
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check "repo" in diagnostics[0]
        check isolated.xdgConfigHome notin diagnostics[0]
      check stack.match("repo/b.glob", false) == imIgnored
      check stack.match("repo/b.tmp", false) == imNone

      # Leaving the repository takes them back off the path.
      stack.popDir()
      stack.pushDir("plain", diagnostics)
      check diagnostics.len == 1
      check stack.match("plain/c.tmp", false) == imIgnored
    else:
      skip()

  test "an ignore line over the length cap is skipped with a message":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.file("a.log")
    discard fixture.file("b.txt")
    discard fixture.file(".ignore", repeat('x', 4 * 1024 + 1) & "\n*.log\n")

    var diagnostics: seq[Diagnostic]
    var stack = newIgnoreStack(
      fixture.root,
      {isDotIgnore},
      diagnostics,
      tableLookup(isolated.env),
      windows = false,
    )
    defer:
      closeIgnoreStack(stack)
    check diagnostics.len == 1
    if diagnostics.len == 1:
      check "too long" in diagnostics[0]
      check ".ignore" in diagnostics[0]
    # The overlong line is dropped, so the rule after it still applies.
    check stack.shouldSkip("a.log", false, false)
    check not stack.shouldSkip("b.txt", false, false)

  test "a path past the work budget is left to the hidden flag":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.file(".ignore", "x*\n" & "!x*y\n".repeat(100))

    var diagnostics: seq[Diagnostic]
    var stack = newIgnoreStack(
      fixture.root,
      {isDotIgnore},
      diagnostics,
      tableLookup(isolated.env),
      windows = false,
    )
    defer:
      closeIgnoreStack(stack)
    check stack.shouldSkip("xxx", false, false)
    pathWorkLimit = 50
    try:
      check stack.match("xxx", false) == imUndecided
      check not stack.shouldSkip("xxx", false, false)
      check stack.shouldSkip("xxx", false, true)
      var undecided = false
      check not shouldSkipPtr(addr stack, "xxx", false, false, undecided)
      check undecided
    finally:
      pathWorkLimit = 0

suite "random trees":
  test "layered rules agree with rg":
    if not hasRg():
      skip()
    else:
      var rng = initRand(0x51A9)
      for caseIndex in 0 ..< 25:
        let fixture = newFixture()
        let isolated = newIsolatedEnv()
        try:
          discard fixture.gitDir(".git")
          randomStackTrees(rng, fixture)
          checkpoint "case " & $caseIndex
          checkAgainstRg(isolated, fixture.root)
        finally:
          fixture.remove()
          isolated.remove()

suite "matcher work per path":
  test "the last component is found once for all the files along a path":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      # Ignore files above the root, at the root and below it, so each kind
      # of base is asked about the path.
      var dir = ""
      for i in 0 ..< 4:
        discard fixture.file(dir & ".ignore", "nomatch" & $i & "\n")
        discard fixture.file(dir & ".rgignore", "nomatch" & $i & "\n")
        dir.add "d" & $i & "/"
      discard fixture.file(dir & ".ignore", "*.log\n")
      var stack = newTestStack(isolated, fixture.path("d0/d1"), {isDotIgnore})
      var diagnostics: seq[Diagnostic]
      stack.pushDir("d2", diagnostics)
      stack.pushDir("d2/d3", diagnostics)
      check diagnostics.len == 0

      let path = "d2/d3/" & repeat('n', 200) & ".log"
      nameScanBytes = 0
      check stack.match(path, false) == imIgnored
      check nameScanBytes <= path.len
      let kept = "d2/d3/" & repeat('n', 200) & ".txt"
      nameScanBytes = 0
      check stack.match(kept, false) == imNone
      check nameScanBytes <= kept.len
    else:
      skip()

  test "ignore files above the root still match after the path is shared":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    discard fixture.file(".ignore", "/b/c/top.txt\n")
    discard fixture.file("b/.ignore", "/c/mid.txt\nc/x/\n")
    discard fixture.file("b/c/.ignore", "")
    let stack = newTestStack(isolated, fixture.path("b/c"), {isDotIgnore})
    check stack.match("top.txt", false) == imIgnored
    check stack.match("mid.txt", false) == imIgnored
    check stack.match("x", true) == imIgnored
    check stack.match("x", false) == imNone
    check stack.match("y/top.txt", false) == imNone
    check stack.match("y/mid.txt", false) == imNone
    # A copy, as each walk task holds, sees the same files above the root.
    let copied = stack
    check copied.match("top.txt", false) == imIgnored
    check copied.match("mid.txt", false) == imIgnored
    check copied.match("x", true) == imIgnored
    check copied.match("y/top.txt", false) == imNone
    check stack.match("top.txt", false) == imIgnored

  test "finding a directory's files in a path is charged":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let deep = repeat('d', 100)
      discard fixture.file(deep & "/.ignore", "nomatch\n")
      var stack = newTestStack(isolated, fixture.root, {isDotIgnore})
      var diagnostics: seq[Diagnostic]
      stack.pushDir(deep, diagnostics)
      check diagnostics.len == 0

      let previous = pathWorkLimit
      defer:
        pathWorkLimit = previous
      # One pattern step fits, the comparison of the 100-byte directory
      # does not.
      pathWorkLimit = 50
      check stack.match(deep & "/f", false) == imUndecided
      pathWorkLimit = 200
      check stack.match(deep & "/f", false) == imNone
    else:
      skip()

  test "a directory the length or separator rules out is not charged":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let deep = repeat('d', 100)
      discard fixture.file(".ignore", "x\n")
      discard fixture.file(deep & "/.ignore", "nomatch\n")
      var stack = newTestStack(isolated, fixture.root, {isDotIgnore})
      var diagnostics: seq[Diagnostic]
      stack.pushDir(deep, diagnostics)
      check diagnostics.len == 0

      let previous = pathWorkLimit
      defer:
        pathWorkLimit = previous
      # "x" is shorter than the 100-byte directory, so only the root file's
      # one pattern step is charged.
      pathWorkLimit = 50
      check stack.match("x", false) == imIgnored
      # A path the length and separator let through is charged the full
      # directory, even when its prefix differs.
      let sibling = repeat('e', 100) & "/x"
      check stack.match(sibling, false) == imUndecided
    else:
      skip()

suite "named ignore files":
  test "named files lose to every other source":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    createDir(isolated.xdgConfigHome / "git")
    writeFile(isolated.xdgConfigHome / "git" / "ignore", "g.txt\n")
    let named = isolated.root / "named-ignore"
    writeFile(named, "*.log\n!a.txt\n!g.txt\n!i.txt\n!r.txt\n!x.txt\n")

    discard fixture.gitDir(".git", infoExclude = "x.txt\n")
    discard fixture.file(".gitignore", "!keep.log\na.txt\n")
    discard fixture.file(".ignore", "i.txt\n!dot.log\n")
    discard fixture.file(".rgignore", "r.txt\n")
    for path in [
      "a.txt", "b.txt", "g.txt", "i.txt", "r.txt", "x.txt", "drop.log", "dot.log",
      "keep.log",
    ]:
      discard fixture.file(path)

    checkFiles(
      isolated, fixture.root, ["b.txt", "dot.log", "keep.log"], named = @[named]
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root, named = @[named])

  test "a later named file wins over an earlier one":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let first = isolated.root / "first-ignore"
    let second = isolated.root / "second-ignore"
    writeFile(first, "*.txt\n")
    writeFile(second, "!a.txt\n")
    for path in ["a.txt", "b.txt", "c.log"]:
      discard fixture.file(path)

    checkFiles(isolated, fixture.root, ["a.txt", "c.log"], named = @[first, second])
    checkFiles(isolated, fixture.root, ["c.log"], named = @[second, first])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, named = @[first, second])
      checkAgainstRg(isolated, fixture.root, named = @[second, first])

  test "named files apply in and out of repositories":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let named = isolated.root / "named-ignore"
    writeFile(named, "*.log\n")
    discard fixture.gitDir("repo/.git")
    discard fixture.gitDir("repo/nested/.git")
    for path in ["a.log", "keep.txt", "repo/b.log", "repo/nested/c.log"]:
      discard fixture.file(path)

    checkFiles(isolated, fixture.root, ["keep.txt"], named = @[named])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, named = @[named])

  test "named patterns count from the root":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let named = isolated.root / "named-ignore"
    writeFile(named, "/top.txt\nsub/deep.txt\n")
    for path in ["top.txt", "sub/top.txt", "sub/deep.txt", "other/sub/deep.txt"]:
      discard fixture.file(path)

    checkFiles(
      isolated, fixture.root, ["other/sub/deep.txt", "sub/top.txt"], named = @[named]
    )
    # From `sub`, `/top.txt` is its own top.txt and `sub/deep.txt` names
    # nothing. rg, which runs in the root, agrees.
    checkFiles(isolated, fixture.path("sub"), ["deep.txt"], named = @[named])
    if hasRg():
      checkAgainstRg(isolated, fixture.root, named = @[named])
      checkAgainstRg(isolated, fixture.path("sub"), named = @[named])

  test "named files apply with every source off, before the hidden flag":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let named = isolated.root / "named-ignore"
    writeFile(named, "build/\n!build/keep.txt\n!.shown\n*.log\n")
    discard fixture.gitDir(".git")
    discard fixture.file(".gitignore", "b.txt\n")
    for path in [".shown", ".other", "a.log", "b.txt", "build/x.txt", "build/keep.txt"]:
      discard fixture.file(path)

    let stack = newTestStack(isolated, fixture.root, {}, @[named])
    check stack.match("a.log", false) == imIgnored
    check stack.match("build", true) == imIgnored
    check stack.match("b.txt", false) == imNone
    check not stack.shouldSkip(".shown", false, hidden = true)
    check stack.shouldSkip(".other", false, hidden = true)
    checkFiles(
      isolated, fixture.root, [".shown", "b.txt"], sources = {}, named = @[named]
    )
    if hasRg():
      checkAgainstRg(isolated, fixture.root, sources = {}, named = @[named])

  test "a named file that cannot be read is reported and left out":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    let good = isolated.root / "good-ignore"
    let missing = isolated.root / "missing-ignore"
    let comments = isolated.root / "comment-ignore"
    writeFile(good, "*.log\n")
    writeFile(comments, "# nothing\n")
    let named = @[missing, good, isolated.home, "bad\0path", comments]

    var diagnostics: seq[Diagnostic]
    var stack = newIgnoreStack(
      fixture.root,
      allIgnoreSources,
      diagnostics,
      tableLookup(isolated.env),
      windows = false,
      ignoreFilePaths = named,
    )
    check diagnostics.len == 3
    if diagnostics.len == 3:
      check diagnostics[0].startsWith("unable to read '" & missing & "': ")
      check diagnostics[1] == "unable to read '" & isolated.home & "': it is a directory"
      check "the path contains a NUL byte" in diagnostics[2]
    check stack.match("a.log", false) == imIgnored
    check stack.match("a.txt", false) == imNone

    # A copy keeps the named rules after the original lets go of them.
    var copy = stack
    closeIgnoreStack(stack)
    check copy.match("a.log", false) == imIgnored

  test "named files that give no rule leave the stack inactive":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let comments = isolated.root / "comment-ignore"
      writeFile(comments, "# nothing\n")
      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
        ignoreFilePaths = @[isolated.root / "missing-ignore", comments],
      )
      defer:
        closeIgnoreStack(stack)
      check diagnostics.len == 1
      check not stack.isActive
      check stack.match("a.log", false) == imNone

  test "a named FIFO or device is read, as rg reads them":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    var named = @[when defined(windows): "NUL" else: "/dev/null"]
    when not defined(windows):
      # A FIFO, as `--ignore-file <(...)` passes, waits for its writer.
      let fifo = isolated.root / "fifo-ignore"
      doAssert mkfifo(fifo.cstring, 0o600) == 0
      named.add fifo
      let writer =
        startProcess("/bin/sh", args = ["-c", "printf '*.log\\n' > \"$1\"", "sh", fifo])

    var diagnostics: seq[Diagnostic]
    var stack = newIgnoreStack(
      fixture.root,
      allIgnoreSources,
      diagnostics,
      tableLookup(isolated.env),
      windows = false,
      ignoreFilePaths = named,
    )
    defer:
      closeIgnoreStack(stack)
    when not defined(windows):
      check writer.waitForExit() == 0
      writer.close()
    check diagnostics.len == 0
    when not defined(windows):
      check stack.match("a.log", false) == imIgnored
    check stack.match("a.txt", false) == imNone

  test "named files count first against the path's limits":
    when defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let named = isolated.root / "named-ignore"
      let big = isolated.root / "big-ignore"
      writeFile(named, "z\n".repeat(30_000) & "*.log\n")
      writeFile(big, "z\n".repeat(60_000) & "*.json\n")
      discard fixture.file(".ignore", "z\n".repeat(30_000) & "*.tmp\n")

      let previous = pathIgnoreBytesLimit
      pathIgnoreBytesLimit = 100_000
      defer:
        pathIgnoreBytesLimit = previous

      # The named file fits and is counted first, so the root's `.ignore`
      # is the one that takes the path past the limit.
      var diagnostics: seq[Diagnostic]
      var stack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
        ignoreFilePaths = [named],
      )
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check ".ignore" in diagnostics[0]
      check stack.match("a.log", false) == imIgnored
      check stack.match("b.tmp", false) == imNone

      # A named file over the limit on its own only drops its rules.
      diagnostics.setLen(0)
      var bigStack = newIgnoreStack(
        fixture.root,
        {isDotIgnore},
        diagnostics,
        tableLookup(isolated.env),
        windows = false,
        ignoreFilePaths = [big],
      )
      check diagnostics.len == 1
      if diagnostics.len == 1:
        check "over the limit for one path" in diagnostics[0]
        check big in diagnostics[0]
      check bigStack.match("c.json", false) == imNone
      check bigStack.match("b.tmp", false) == imIgnored
    else:
      skip()
