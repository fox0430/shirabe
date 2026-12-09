## Compares the walk with git's ignore answers.
##
## `git check-ignore` answers about one path at a time. A walker prunes an
## ignored directory, so the comparison asks ancestor directories separately
## and asks inside a nested repository with that repository's own rules.

import std/[algorithm, options, os, random, sets, strtabs, strutils, tables, unittest]
import shirabe/walk
import support/[fixture, gitignore, oracle, diagtext]

type Tree = object
  dirs: seq[string] ## Slash-separated, without the root
  files: seq[string]
  repos: HashSet[string] ## Repository roots; the empty string is the root

proc tableLookup(env: StringTableRef): EnvLookup =
  result = proc(key: string): Option[string] {.closure, gcsafe.} =
    if env.hasKey(key):
      some(env[key])
    else:
      none(string)

proc joinRel(parent, name: string): string =
  if parent.len == 0:
    name
  else:
    parent & "/" & name

proc parentOf(path: string): string =
  let slash = path.rfind('/')
  if slash < 0:
    ""
  else:
    path[0 ..< slash]

proc ancestors(path: string): seq[string] =
  ## Directories strictly above `path`, nearest first, ending with the root.
  var dir = parentOf(path)
  while true:
    result.add dir
    if dir.len == 0:
      break
    dir = parentOf(dir)

proc relativeTo(path, repo: string): string =
  if repo.len == 0:
    path
  else:
    path[repo.len + 1 .. ^1]

proc repoFor(path: string, repos: HashSet[string]): string =
  ## The repository whose rules decide `path`. A directory that is itself a
  ## repository root is decided by its parent's repository, as a walker does
  ## before it enters the directory.
  for dir in ancestors(path):
    if dir in repos:
      return dir
  raise newException(ValueError, "no repository above '" & path & "'")

proc walkPaths(
    isolated: IsolatedEnv,
    root: string,
    ignoreFiles = {isGit, isGitExclude, isGitGlobal},
): seq[string] =
  var opts = defaultWalkOptions()
  opts.ignoreFiles = ignoreFiles
  opts.sorted = true
  var diagnostics: seq[Diagnostic]
  var paths: seq[string]
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    paths.add path.replace(DirSep, '/')
    true
  let status =
    walkFiles(root, opts, visit, diagnostics, env = tableLookup(isolated.env))
  doAssert status == wsDone, $status
  doAssert diagnostics.len == 0, diagnostics.join(" | ")
  paths.sort()
  paths

proc expectedPaths(
    isolated: IsolatedEnv, fixture: Fixture, tree: Tree
): tuple[kept: seq[string], dropped: int] =
  ## Asks git about every directory and file in the repository that owns
  ## it, then applies the walker's pruning rule.
  var dirSet: HashSet[string]
  for dir in tree.dirs:
    dirSet.incl dir
  var byRepo = initTable[string, seq[string]]()
  for dir in tree.dirs:
    let repo = repoFor(dir, tree.repos)
    byRepo.mgetOrPut(repo, @[]).add relativeTo(dir, repo)
  for file in tree.files:
    let repo = repoFor(file, tree.repos)
    byRepo.mgetOrPut(repo, @[]).add relativeTo(file, repo)

  var ignoredDirs, ignoredFiles: HashSet[string]
  for repo, rels in byRepo:
    let workDir =
      if repo.len == 0:
        fixture.root
      else:
        fixture.path(repo)
    for rel in checkIgnored(isolated, workDir, rels):
      let full = joinRel(repo, rel)
      if full in dirSet:
        ignoredDirs.incl full
      else:
        ignoredFiles.incl full

  for file in tree.files:
    var dropped = false
    for dir in ancestors(file):
      if dir in ignoredDirs:
        dropped = true
        break
    if dropped or file in ignoredFiles:
      inc result.dropped
    else:
      result.kept.add file
  result.kept.sort()

template checkAgainstGit(
    isolated, fixture, tree, label: untyped, droppedTotal: untyped
) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    let expected = expectedPaths(isolated, fixture, tree)
    let actual = walkPaths(isolated, fixture.root)
    if expected.kept != actual:
      var wantedSet = initHashSet[string]()
      for path in expected.kept:
        wantedSet.incl path
      var actualSet = initHashSet[string]()
      for path in actual:
        actualSet.incl path
      for path in tree.files:
        if (path in wantedSet) != (path in actualSet):
          checkpoint label & ": differs at " & path & " (git expects " &
            $(path in wantedSet) & ")"
      checkpoint label & ": dirs " & $tree.dirs
      checkpoint label & ": repos " & $tree.repos
    check expected.kept == actual
    droppedTotal += expected.dropped

const
  dirNames =
    ["a", "b", "foo", "bar", "gen", "logs", "sub", "deep", "mid", "build", "src"]
  walkPatterns = [
    "*.log", "*.txt", "*.o", "*.tmp", "a", "b", "foo", "gen/", "logs/", "sub/", "deep/",
    "mid/", "build/", "src/", "/a", "/foo", "/build", "**/gen", "**/b", "a/**/z.txt",
    "sub/*.txt", "a/*", "**/bar", "?.log", "[ab]", "[!a]*.txt", "foo/bar", "bar/foo",
    "!keep.bak", "!a", "!*.txt", "!sub/", "!gen/", "!build/", "!a.txt", "!src/",
  ]

proc randomPatterns(rng: var Rand, count: int): string =
  for _ in 0 ..< count:
    result.add walkPatterns[rng.rand(walkPatterns.high)]
    result.add '\n'

proc generateTree(rng: var Rand, fixture: Fixture, isolated: IsolatedEnv): Tree =
  ## Builds directories, files, repositories, and their ignore files.
  var dirs = @[""]
  var dirSet, fileSet: HashSet[string]
  for _ in 0 ..< rng.rand(10 .. 22):
    let parent = dirs[rng.rand(dirs.high)]
    let name = dirNames[rng.rand(dirNames.high)]
    let path = joinRel(parent, name)
    if path in dirSet or path in fileSet:
      continue
    if path.count('/') < 3 and rng.rand(2) == 0:
      discard fixture.dir(path)
      dirs.add path
      dirSet.incl path
    else:
      discard fixture.file(path)
      fileSet.incl path

  result.repos.incl ""
  # A nested repository cuts the outer rules for everything below it.
  var candidates: seq[string]
  for dir in dirs:
    if dir.len > 0:
      candidates.add dir
  for candidate in candidates:
    if rng.rand(3) == 0 and result.repos.len < 3:
      result.repos.incl candidate

  for dir in dirs:
    let path = joinRel(dir, ".gitignore")
    discard fixture.file(path, randomPatterns(rng, 1 + rng.rand(3)))

  for repo in result.repos:
    initRepository(isolated, fixture.path(repo))
    if rng.rand(3) != 0:
      let exclude = joinRel(joinRel(repo, ".git"), "info/exclude")
      discard fixture.file(exclude, randomPatterns(rng, 1 + rng.rand(2)))

  if fileSet.len == 0:
    discard fixture.file("only.txt")
    fileSet.incl "only.txt"
  for dir in dirs:
    if dir.len > 0:
      result.dirs.add dir
  for file in fileSet:
    result.files.add file
  result.files.sort()

suite "check-ignore quirks":
  test "an ignored ancestor is what a walk drops":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    initRepository(isolated, fixture.root)
    discard fixture.file(".gitignore", "build/\n!build/keep.txt\n")
    discard fixture.file("build/keep.txt")
    discard fixture.file("build/other.txt")

    let ignored = checkIgnored(
      isolated, fixture.root, ["build", "build/keep.txt", "build/other.txt"]
    )
    # git reports the files below an ignored directory as ignored; the walk
    # reaches the same result by pruning `build` itself.
    check "build" in ignored
    check "build/keep.txt" in ignored
    check "build/other.txt" in ignored
    check walkPaths(isolated, fixture.root).len == 0

  test "a nested repository is asked from the inside":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    initRepository(isolated, fixture.root)
    discard fixture.dir("inner")
    initRepository(isolated, fixture.path("inner"))
    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file("inner/.gitignore", "*.txt\n")
    discard fixture.file("inner/x.log")
    discard fixture.file("inner/x.txt")
    discard fixture.file("outer.log")
    discard fixture.file("outer.txt")

    # From outside, git applies the outer rules to the nested paths.
    let fromOuter = checkIgnored(isolated, fixture.root, ["inner/x.log", "inner/x.txt"])
    check fromOuter == toHashSet(["inner/x.log", "inner/x.txt"])
    # From inside, the nested repository's own rules decide.
    let fromInner = checkIgnored(isolated, fixture.path("inner"), ["x.log", "x.txt"])
    check "x.log" notin fromInner
    check "x.txt" in fromInner
    check walkPaths(isolated, fixture.root) == @["inner/x.log", "outer.txt"]

  test "a jj repository cuts the outer rules without git to ask":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    initRepository(isolated, fixture.root)
    discard fixture.jjDir("repo/.jj")
    discard fixture.file(".gitignore", "*.log\n")
    discard fixture.file("repo/.gitignore", "*.txt\n")
    discard fixture.file("repo/x.log")
    discard fixture.file("repo/x.txt")
    discard fixture.file("outer.log")
    discard fixture.file("outer.txt")

    # git has no jj repositories to ask, so this fixture only pins the walk.
    check walkPaths(isolated, fixture.root) == @["outer.txt", "repo/x.log"]

  test "the walk root is not matched itself, unlike check-ignore":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    initRepository(isolated, fixture.root)
    discard fixture.file(".gitignore", "sub/\n*.o\n")
    discard fixture.file("sub/x.o")
    discard fixture.file("sub/y.txt")

    # git reports everything below an excluded directory, the root included.
    let ignored = checkIgnored(isolated, fixture.root, ["sub/x.o", "sub/y.txt"])
    check "sub/x.o" in ignored
    check "sub/y.txt" in ignored
    # The walk starts inside the excluded directory, so only the rule that
    # matches the file itself applies. This is the one rg-aligned exception,
    # compared with rg by the ignore-stack tests rather than with git.
    check walkPaths(isolated, fixture.path("sub")) == @["y.txt"]

suite "git-aligned details":
  test "a trailing tab is kept, so only the literal name matches":
    when defined(windows):
      skip() # file names cannot hold a tab
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      initRepository(isolated, fixture.root)
      discard fixture.file(".gitignore", "foo\t\n")
      discard fixture.file("foo")
      discard fixture.file("foo\t")

      check checkIgnored(isolated, fixture.root, ["foo", "foo\t"]) ==
        toHashSet(["foo\t"])
      check walkPaths(isolated, fixture.root) == @["foo"]

  test "a line that is not UTF-8 does not stop the file":
    when defined(windows):
      skip() # file names are UTF-16 and pattern bytes cannot be written
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      initRepository(isolated, fixture.root)
      discard fixture.file(".gitignore", "\xFF\xFE*\nok.txt\n")
      discard fixture.file("ok.txt")
      discard fixture.file("keep.txt")

      check "ok.txt" in checkIgnored(isolated, fixture.root, ["ok.txt"])
      check walkPaths(isolated, fixture.root) == @["keep.txt"]

  test "a symlinked .gitignore is not read":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    initRepository(isolated, fixture.root)
    discard fixture.file("ignore-target", "*.log\n")
    discard fixture.file("a.log")
    discard fixture.file("b.txt")
    var created = false
    try:
      discard fixture.symlink(".gitignore", "ignore-target")
      created = true
    except OSError:
      discard

    if not created:
      skip()
    else:
      # git ignores the symlink, as the walk does. rg follows it, so this
      # fixture never runs against rg.
      check "a.log" notin checkIgnored(isolated, fixture.root, ["a.log"])
      check walkPaths(isolated, fixture.root) == @["a.log", "b.txt", "ignore-target"]

suite "walk versus git":
  test "random trees with nested repositories agree with git":
    if not hasGit():
      skip()
    else:
      var rng = initRand(0x6174)
      var droppedTotal, nestedTotal = 0
      for caseIndex in 0 ..< 12:
        let fixture = newFixture()
        let isolated = newIsolatedEnv()
        try:
          let tree = generateTree(rng, fixture, isolated)
          if tree.repos.len > 1:
            inc nestedTotal
          checkpoint "case " & $caseIndex
          checkAgainstGit(isolated, fixture, tree, "case " & $caseIndex, droppedTotal)
        finally:
          fixture.remove()
          isolated.remove()
      check droppedTotal > 0
      check nestedTotal > 0
