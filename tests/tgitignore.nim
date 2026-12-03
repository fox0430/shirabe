## Compares ignore matching with `git check-ignore --no-index`.

import std/[options, random, sets, strutils, unittest]
import shirabe/ignore/glob
import support/[fixture, gitignore, oracle]

type
  TreeEntry = object
    path: string
    isDir: bool

  Rule = object
    lineNo: int
    pattern: IgnorePattern

  Attribution = object
    source: string
    lineNo: int

proc numberedRules(content: string): seq[Rule] =
  ## Like `parseIgnoreFile`, but keeps the 1-based line numbers that git
  ## reports for each rule.
  var start = 0
  if content.len >= 3 and content[0] == '\xEF' and content[1] == '\xBB' and
      content[2] == '\xBF':
    start = 3
  var i = start
  var lineNo = 1
  while i <= content.len:
    var lineEnd = i
    while lineEnd < content.len and content[lineEnd] != '\n':
      inc lineEnd
    let parsed = parseIgnoreLine(content[i ..< lineEnd])
    if parsed.isSome:
      result.add Rule(lineNo: lineNo, pattern: parsed.get)
    inc lineNo
    i = lineEnd + 1

proc makeTree(fixture: Fixture, entries: openArray[TreeEntry]) =
  for entry in entries:
    if entry.isDir:
      discard fixture.dir(entry.path)
    else:
      discard fixture.file(entry.path)

proc checkAttributions(
    isolated: IsolatedEnv, root: string, paths: seq[string]
): seq[Attribution] =
  ## Reads the exclude rule that git attributes to each path. Paths without
  ## a matching rule come back with an empty source and line zero.
  let res = isolated.git(
    root,
    @[
      "-c", "core.ignorecase=false", "check-ignore", "--no-index", "-v",
      "--non-matching", "-z", "--stdin",
    ],
    some(stdinPaths(paths)),
  )
  if res.exitCode notin [0, 1]:
    raise newException(
      OSError,
      "git check-ignore -v failed with exit code " & $res.exitCode & ": " &
        res.errorOutput,
    )
  let fields = res.output.split('\0')
  var index = 0
  for path in paths:
    if index + 3 >= fields.len:
      raise newException(
        OSError,
        "git check-ignore -v output is short: " & $fields.len & " fields for " &
          $paths.len & " paths, exit code " & $res.exitCode & ", stdout " &
          escape(res.output) & ", stderr " & escape(res.errorOutput),
      )
    if fields[index + 3] != path:
      raise
        newException(OSError, "git check-ignore -v output is out of order at " & path)
    var lineNo = 0
    if fields[index + 1].len > 0:
      lineNo = parseInt(fields[index + 1])
    result.add Attribution(source: fields[index], lineNo: lineNo)
    index += 4

proc lastMatchIndex(rules: seq[Rule], path: string, isDir: bool): int =
  result = -1
  for i in 0 ..< rules.len:
    if rules[i].pattern.matches(path, isDir):
      result = i

proc attribution(
    rules: seq[Rule], path: string, isDir: bool
): tuple[ignored: bool, rule: int] =
  ## Mirrors a walk that prunes ignored directories: an ignored ancestor
  ## hides everything below it, while a re-including ancestor rule lets the
  ## walk continue.
  var pos = 0
  while true:
    let slash = path.find('/', pos)
    if slash < 0:
      break
    let match = lastMatchIndex(rules, path[0 ..< slash], true)
    if match >= 0 and not rules[match].pattern.negated:
      return (true, match)
    pos = slash + 1
  let match = lastMatchIndex(rules, path, isDir)
  if match >= 0 and not rules[match].pattern.negated:
    (true, match)
  else:
    (false, match)

template compareWithGit(
    isolated, fixture, content, entries, label: untyped,
    ignoredTotal, pathTotal: untyped,
) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    discard fixture.file(".gitignore", content)
    initRepository(isolated, fixture.root)
    makeTree(fixture, entries)

    var paths: seq[string]
    for entry in entries:
      paths.add entry.path

    let actual = checkIgnored(isolated, fixture.root, paths)
    let gitAttributes = checkAttributions(isolated, fixture.root, paths)
    let rules = numberedRules(content)

    let parsed = parseIgnoreFile(content)
    if parsed.len != rules.len:
      checkpoint label & ": parseIgnoreFile lost rules"
      check parsed.len == rules.len
    else:
      for i in 0 ..< rules.len:
        if parsed[i] != rules[i].pattern:
          checkpoint label & ": parseIgnoreFile disagrees at line " & $rules[i].lineNo
          check parsed[i] == rules[i].pattern

    var expected: HashSet[string]
    for i in 0 ..< entries.len:
      let outcome = attribution(rules, entries[i].path, entries[i].isDir)
      if outcome.ignored:
        expected.incl entries[i].path

      let wantedSource = if outcome.rule >= 0: ".gitignore" else: ""
      let wantedLine =
        if outcome.rule >= 0:
          rules[outcome.rule].lineNo
        else:
          0
      if gitAttributes[i].source != wantedSource or gitAttributes[i].lineNo != wantedLine:
        checkpoint label
        checkpoint "ignore file: " & escape(content)
        checkpoint "path: " & entries[i].path & " isDir=" & $entries[i].isDir
        checkpoint "attribution: wanted " & wantedSource & ":" & $wantedLine &
          ", git has " & gitAttributes[i].source & ":" & $gitAttributes[i].lineNo
        check gitAttributes[i].source == wantedSource
        check gitAttributes[i].lineNo == wantedLine

    ignoredTotal += expected.len
    pathTotal += paths.len
    if expected != actual:
      checkpoint label
      checkpoint "ignore file: " & escape(content)
      for path in paths:
        if (path in expected) != (path in actual):
          checkpoint "differs: " & path & " expected=" & $(path in expected) & " actual=" &
            $(path in actual)
    check expected == actual

const
  namePool = [
    "a", "b", "foo", "bar", "gen", "logs", "x.txt", "y.log", "1.txt", "12.txt", "a b",
    "!n", "#h", "d]", "-", "A", "é", "z",
  ]
  componentPool = [
    "*", "?", "**", "***", "a*", "*b", "*.txt", "a?c", "[a-c]", "[!a]", "[^b]",
    "[[:digit:]]", "[[:alpha:]]", "[]a]", "\\[", "\\*", "\\#h", "\\!n", "a b", "a\\ b",
    "-", "d]", "\\", "[", "]", "[a-c]*", "*[!x]", "**a", "a**", "foo/bar", "gen/",
    "/gen", "[[:bogus:]]", "[-a]", "[a-]", "[!-]", "[\\-]", "[\\]]", "a\\/b", "**\\/",
    "foo//", "a\\*b", "?*", "**/", "/**", "\xC3\xA9", "\xFF\xFE*", "**/**", "**/***/**",
  ]

proc component(rng: var Rand): string =
  if rng.rand(1) == 0:
    namePool[rng.rand(namePool.high)]
  else:
    componentPool[rng.rand(componentPool.high)]

proc randomPatternLine(rng: var Rand): string =
  if rng.rand(15) == 0:
    const special = ["", "#", "!", "/", "!/", "  ", "\t", "# x", "! ", " / "]
    return special[rng.rand(special.high)]
  var parts: seq[string]
  for i in 0 .. rng.rand(2):
    parts.add component(rng)
  result = parts.join("/")
  if rng.rand(9) == 0:
    result = "/" & result
  if rng.rand(9) == 0:
    result.add '/'
  if rng.rand(7) == 0:
    result = "!" & result
  elif rng.rand(12) == 0:
    result = "#" & result
  if rng.rand(10) == 0:
    result = " " & result

  case rng.rand(11)
  of 0:
    result.add ' '
  of 1:
    result.add "\\ "
  of 2:
    result.add '\t'
  of 3:
    result.add '\r'
  of 4:
    result.add "  "
  of 5:
    result.add " \r"
  else:
    discard

proc randomIgnoreFile(rng: var Rand): string =
  if rng.rand(20) == 0:
    result.add "\xEF\xBB\xBF"
  let lineCount = 1 + rng.rand(5)
  for i in 0 ..< lineCount:
    result.add randomPatternLine(rng)
    if i < lineCount - 1 or rng.rand(6) != 0:
      result.add '\n'

proc randomTree(rng: var Rand, maxDepth, entryCount: int): seq[TreeEntry] =
  var dirs = @[""]
  # Keyed case-insensitively so that the same tree can be created on a
  # case-insensitive file system, where "a" and "A" are one entry.
  var occupied: HashSet[string]
  for i in 0 ..< entryCount:
    let parent = dirs[rng.rand(dirs.high)]
    let name = namePool[rng.rand(namePool.high)]
    let path =
      if parent.len == 0:
        name
      else:
        parent & "/" & name
    if path.toLowerAscii in occupied:
      continue
    let depth = path.count('/')
    let isDir = depth < maxDepth and rng.rand(2) == 0
    occupied.incl path.toLowerAscii
    result.add TreeEntry(path: path, isDir: isDir)
    if isDir:
      dirs.add path

suite "ignore matching versus git check-ignore":
  test "fixed patterns":
    if not hasGit():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var entries: seq[TreeEntry]
      for path in [
        "top.txt", "sub/top.txt", "mid/deep.txt", "d/mid/deep.txt", "gen", "a/gen",
        "a/b/gen", "genx", "x/a/gen/y", "logs/x", "logs/a/b", "a/z.txt", "a/b/z.txt",
        "a/b/c/z.txt", "q/z", "q/m/z", "q/m/n/z", "1.txt", "12.txt", "a.txt", "d].txt",
        "foo bar", "#foo", "!foo", "a/foo", "x.log", "keep.log",
      ]:
        entries.add TreeEntry(path: path, isDir: false)
      for path in ["sub", "mid", "d", "a", "logs", "q", "x", "x/a"]:
        entries.add TreeEntry(path: path, isDir: true)
      entries.add TreeEntry(path: "dir1", isDir: true)
      entries.add TreeEntry(path: "dir1/x", isDir: false)

      let content =
        "**/gen\nlogs/**\na/**/z.txt\nq/***/z\n/top.txt\n" &
        "mid/deep.txt\n[[:digit:]].txt\n[!abc].txt\n[]a].txt\nfoo\\ \n" &
        "\\#foo\n\\!foo\ndir1/\n*.log\n!keep.log\n"
      var ignoredTotal, pathTotal: int
      compareWithGit(
        isolated, fixture, content, entries, "fixed", ignoredTotal, pathTotal
      )
      check ignoredTotal > 0
      check ignoredTotal < pathTotal

  test "random names at the root":
    if not hasGit():
      skip()
    else:
      var rng = initRand(0x5A17)
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var ignoredTotal, pathTotal: int
      for caseIndex in 0 ..< 100:
        fixture.remove()
        let entries = randomTree(rng, 0, 1 + rng.rand(24))
        let content = randomIgnoreFile(rng)
        compareWithGit(
          isolated,
          fixture,
          content,
          entries,
          "root case " & $caseIndex,
          ignoredTotal,
          pathTotal,
        )
      check pathTotal > 100
      check ignoredTotal > 0
      check ignoredTotal < pathTotal

  test "random trees":
    if not hasGit():
      skip()
    else:
      var rng = initRand(0xBEEF)
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var ignoredTotal, pathTotal: int
      for caseIndex in 0 ..< 60:
        fixture.remove()
        let entries = randomTree(rng, 3, 1 + rng.rand(36))
        let content = randomIgnoreFile(rng)
        compareWithGit(
          isolated,
          fixture,
          content,
          entries,
          "tree case " & $caseIndex,
          ignoredTotal,
          pathTotal,
        )
      check pathTotal > 100
      check ignoredTotal > 0
      check ignoredTotal < pathTotal
