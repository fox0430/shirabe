## Checks the build-time contract: the parallel runs need threads and one
## heap shared by them, while the single-threaded entry points also run
## without threads and under the memory managers that give each thread its own
## heap.

import
  std/[algorithm, compilesettings, options, os, osproc, strutils, tempfiles, unittest]
import shirabe/[walk, searcher]
import support/diagtext

const
  nimExe = getCurrentCompilerExe()
  srcDir = currentSourcePath().parentDir.parentDir / "src"
  searchPaths = querySettingSeq(MultipleValueSetting.searchPaths)
  nimblePaths = querySettingSeq(MultipleValueSetting.nimblePaths)
  threadLocalHeaps = ["refc", "markAndSweep"]

proc pathArgs(): string =
  ## The paths this test was compiled with, so the inner compiler finds the
  ## same modules as the outer one. Each `--path` and `--nimblePath` goes in
  ## front of the ones before it, so both lists are passed back to front to
  ## keep their order. The packages under the nimble paths (the lazy paths)
  ## are left to `--nimblePath`: passed as `--path`, they would be searched
  ## before the standard library, and a package installed under two nimble
  ## paths could resolve to the other copy. The work tree comes last, so it
  ## is searched first and wins over an installed copy. A path spelled another
  ## way, such as `tests/../src`, is still the work tree; left in, it would
  ## make the last one a repeat that does not move to the front. `cmpPaths`
  ## matches the compiler's own check for a repeat.
  for path in nimblePaths.reversed:
    if path.len > 0:
      result.add " --nimblePath:" & quoteShell(path)
  for path in searchPaths.reversed:
    if path.len > 0 and cmpPaths(path, srcDir) != 0:
      result.add " --path:" & quoteShell(path)
  result.add " --path:" & quoteShell(srcDir)

# The inner modules sit outside `tests`, so `tests/config.nims` does not reach
# them. Without the define they would build other shirabe modules (`walk`,
# `searcher`, `beneath`) than the ones `expected` runs in this test.
const hookArgs = when defined(shirabeTestHooks): " -d:shirabeTestHooks" else: ""

proc compileWith(
    dir, mm, command, name, body: string, threads = true
): tuple[output: string, exitCode: int] =
  ## Runs `nim <command>` on a module holding `body`, with `mm` selected, and
  ## with threads off unless `threads`.
  let source = dir / (name & ".nim")
  writeFile(source, body)
  let threadArg = if threads: "" else: " --threads:off"
  let line =
    quoteShell(nimExe) & " " & command & " --mm:" & mm & threadArg & " --hints:off" &
    hookArgs & " --warnings:off --nimcache:" &
    quoteShell(dir / (name & "-" & mm & "-cache")) & " -o:" &
    quoteShell(dir / (name & "-" & mm).addFileExt(ExeExt)) & pathArgs() & " " &
    quoteShell(source)
  execCmdEx(line)

const walkAndSearch = """
import std/[options, os]
import shirabe/[diagnostic, walk, searcher]

var root {.threadvar.}: string
var files {.threadvar.}: int
var hits {.threadvar.}: int
var finder {.threadvar.}: Searcher

root = paramStr(1)
finder = newSearcher(SearchOptions(pattern: "needle"))
var diagnostics: seq[Diagnostic]
discard walkFiles(
  root,
  WalkOptions(ignoreFiles: allIgnoreSources),
  proc(path: string): bool {.gcsafe.} =
    inc files
    var found: seq[LineHit]
    var errors: seq[Diagnostic]
    discard finder.searchFile(root / path, path, found, errors)
    hits += found.len
    # A full collection with every file finds any rule the collector cannot
    # see from its roots.
    GC_fullCollect()
    true,
  diagnostics,
  env = proc(key: string): Option[string] {.gcsafe.} =
    # Leave out the host's /etc/gitconfig as well.
    if key == "GIT_CONFIG_NOSYSTEM": some("1") else: none(string),
)
echo files, " ", hits
"""

proc makeTree(root: string) =
  ## A repository with a nested one and ignore files on every level, so the
  ## walk fills levels and repositories of the arena.
  createDir(root / ".git")
  writeFile(root / ".gitignore", "*.log\n")
  for i in 0 ..< 12:
    let dir = root / ("d" & $i)
    createDir(dir / "inner")
    writeFile(dir / ".gitignore", "x*.tmp\n")
    writeFile(dir / ".ignore", "skip.txt\n")
    writeFile(dir / "keep.txt", "needle\nhay\nneedle\n")
    writeFile(dir / "x1.tmp", "needle\n")
    writeFile(dir / "skip.txt", "needle\n")
    writeFile(dir / "out.log", "needle\n")
    writeFile(dir / "inner" / "deep.txt", "needle\n")
  createDir(root / "sub" / ".git")
  writeFile(root / "sub" / ".gitignore", "local.txt\n")
  writeFile(root / "sub" / "local.txt", "needle\n")
  writeFile(root / "sub" / "kept.txt", "needle\n")

proc expected(root: string): string =
  ## The counts the default memory manager gives for the same tree.
  var files, hits: int
  var searcher = newSearcher(SearchOptions(pattern: "needle"))
  var diagnostics: seq[Diagnostic]
  discard walkFiles(
    root,
    WalkOptions(ignoreFiles: allIgnoreSources),
    proc(path: string): bool =
      inc files
      var found: seq[LineHit]
      var errors: seq[Diagnostic]
      discard searcher.searchFile(root / path, path, found, errors)
      hits += found.len
      true,
    diagnostics,
    env = proc(key: string): Option[string] {.gcsafe.} =
      # Leave out the host's /etc/gitconfig as well.
      if key == "GIT_CONFIG_NOSYSTEM":
        some("1")
      else:
        none(string),
  )
  $files & " " & $hits

suite "memory manager":
  for mm in threadLocalHeaps:
    test "a " & mm & " build that imports the pool is refused":
      let dir = createTempDir("shirabe-mm", "")
      defer:
        removeDir(dir)
      let (output, code) =
        compileWith(dir, mm, "check", "pool", "import shirabe/pool\n")
      check code != 0
      check output.contains("shared heap")

    test "a " & mm & " build that starts a walk team is refused":
      let dir = createTempDir("shirabe-mm", "")
      defer:
        removeDir(dir)
      let body =
        "import shirabe/walk\n" &
        "var team = newWalkTeam(\".\", defaultWalkOptions(), 1)\n"
      let (output, code) = compileWith(dir, mm, "check", "team", body)
      check code != 0
      check output.contains("shared heap")

    test "the walk and the searcher run under " & mm:
      let dir = createTempDir("shirabe-mm", "")
      defer:
        removeDir(dir)
      let tree = dir / "tree"
      makeTree(tree)
      let (output, code) = compileWith(dir, mm, "c", "single", walkAndSearch)
      if code != 0:
        checkpoint(output)
      require code == 0
      let exe = dir / ("single-" & mm).addFileExt(ExeExt)
      let run = execCmdEx(quoteShell(exe) & " " & quoteShell(tree))
      checkpoint(run.output)
      check run.exitCode == 0
      check run.output.strip() == expected(tree)

suite "threads off":
  test "a build that imports the pool is refused":
    let dir = createTempDir("shirabe-threads", "")
    defer:
      removeDir(dir)
    let (output, code) =
      compileWith(dir, "orc", "check", "pool", "import shirabe/pool\n", threads = false)
    check code != 0
    check output.contains("every listing and search on worker threads")

  test "the walk and the searcher run":
    let dir = createTempDir("shirabe-threads", "")
    defer:
      removeDir(dir)
    let tree = dir / "tree"
    makeTree(tree)
    let (output, code) =
      compileWith(dir, "orc", "c", "single", walkAndSearch, threads = false)
    if code != 0:
      checkpoint(output)
    require code == 0
    let exe = dir / "single-orc".addFileExt(ExeExt)
    let run = execCmdEx(quoteShell(exe) & " " & quoteShell(tree))
    checkpoint(run.output)
    check run.exitCode == 0
    check run.output.strip() == expected(tree)
