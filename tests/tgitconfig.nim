## Compares the global git config reading with git itself.

import std/[options, os, random, strtabs, strutils, unittest]
import shirabe/ignore/gitconfig
import support/[fixture, oracle, diagtext]
when defined(posix):
  import std/posix

proc tableLookup(env: StringTableRef): EnvLookup =
  result = proc(key: string): Option[string] {.closure, gcsafe.} =
    if env.hasKey(key):
      some(env[key])
    else:
      none(string)

proc lookupOf(pairs: openArray[(string, string)]): EnvLookup =
  ## Leaves out the machine's system config unless a pair names
  ## `GIT_CONFIG_NOSYSTEM`.
  let env = newStringTable(modeCaseSensitive)
  env["GIT_CONFIG_NOSYSTEM"] = "1"
  for (key, value) in pairs:
    env[key] = value
  tableLookup(env)

proc readable(path: string): bool =
  try:
    discard readFile(path)
    true
  except IOError:
    false

proc writeTo(path, content: string) =
  createDir(parentDir(path))
  writeFile(path, content)

proc gitSlashes(path: Option[string]): Option[string] =
  ## git for Windows reports a path under the home with `/` separators even
  ## when `HOME` uses `\`; both name the same file, so comparisons with git
  ## use `/` throughout.
  when defined(windows):
    path.map(
      proc(p: string): string =
        p.replace('\\', '/')
    )
  else:
    path

suite "home directory":
  test "POSIX reads HOME only":
    check homeDir(lookupOf([("HOME", "/home/u")]), windows = false) == some("/home/u")
    # git uses a set but empty HOME as is.
    check homeDir(lookupOf([("HOME", "")]), windows = false) == some("")
    check homeDir(lookupOf([]), windows = false).isNone
    check homeDir(lookupOf([("USERPROFILE", "C:\\u")]), windows = false).isNone

  test "Windows reads HOME, HOMEDRIVE plus HOMEPATH, then USERPROFILE":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let drive = fixture.dir("drive")
    discard fixture.dir("drive/Users/u")
    let all = [
      ("HOME", "/h"),
      ("HOMEDRIVE", drive),
      ("HOMEPATH", "/Users/u"),
      ("USERPROFILE", "C:\\Users\\u2"),
    ]
    check homeDir(lookupOf(all), windows = true) == some("/h")
    # A set but empty HOME wins, as git for Windows only fills an unset one.
    check homeDir(
      lookupOf([("HOME", ""), ("HOMEDRIVE", drive), ("HOMEPATH", "/Users/u")]),
      windows = true,
    ) == some("")
    check homeDir(
      lookupOf(
        [
          ("HOMEDRIVE", drive),
          ("HOMEPATH", "/Users/u"),
          ("USERPROFILE", "C:\\Users\\u2"),
        ]
      ),
      windows = true,
    ) == some(drive & "/Users/u")
    # HOMEDRIVE plus HOMEPATH that is not a directory (an offline share) is
    # skipped.
    check homeDir(
      lookupOf(
        [
          ("HOMEDRIVE", drive),
          ("HOMEPATH", "/missing"),
          ("USERPROFILE", "C:\\Users\\u2"),
        ]
      ),
      windows = true,
    ) == some("C:\\Users\\u2")
    check homeDir(
      lookupOf([("HOMEDRIVE", "C:"), ("USERPROFILE", "C:\\Users\\u2")]), windows = true
    ) == some("C:\\Users\\u2")
    check homeDir(
      lookupOf([("HOMEDRIVE", ""), ("HOMEPATH", "\\u"), ("USERPROFILE", "C:\\u2")]),
      windows = true,
    ) == some("C:\\u2")
    check homeDir(lookupOf([]), windows = true).isNone

suite "git config parsing":
  test "values":
    let cases = [
      ("[core]\n\texcludesFile = /x\n", "/x"),
      ("[core]\n\texcludesFile =\n", ""),
      ("[core]\n\texcludesFile =   \n", ""),
      ("[core]\n\texcludesFile = \"~/a b.txt\"\n", "~/a b.txt"),
      ("[core]\n\texcludesFile = ~/a   b.txt\n", "~/a   b.txt"),
      ("[core]\n\texcludesFile = ~/a\t\tb.txt\n", "~/a\t\tb.txt"),
      ("[core]\n\texcludesFile = ~/a.txt   \n", "~/a.txt"),
      ("[core]\n\texcludesFile = ~/a#b ; c\n", "~/a"),
      ("[core]\n\texcludesFile = \"~/a#b\" ; c\n", "~/a#b"),
      ("[core]\n\texcludesFile = ~/a\\\\b\n", "~/a\\b"),
      ("[core]\n\texcludesFile = ~/a\\tb\n", "~/a\tb"),
      ("[core]\n\texcludesFile = ~/a\\nb\n", "~/a\nb"),
      ("[core]\n\texcludesFile = \"~/a\\\"b\"\n", "~/a\"b"),
      ("[core]\n\texcludesFile = \"~/a\"   b\n", "~/a   b"),
      ("[core]\n\texcludesFile = a   \"b\"\n", "a   b"),
      ("[core]\n\texcludesFile = a   \"\"\n", "a   "),
      ("[core]\n\texcludesFile = ~/a\\\nb\n", "~/ab"),
      ("[core]\n\texcludesFile = \"~/a\\\nb\"\n", "~/ab"),
      ("[core]\r\n\texcludesFile = ~/a\r\n", "~/a"),
      ("\xEF\xBB\xBF[core]\n\texcludesFile = a\n", "a"),
      ("[core] excludesFile = a\n", "a"),
      ("[core]\n\texcludesFile = \"\"\n", ""),
      ("[core]\n    excludesFile = a\n", "a"),
      ("[core]\n\texcludesFile = a\x0b\n", "a\x0b"),
      ("[core]\n\texcludesFile =\x0ba\n", "\x0ba"),
      ("[core]\n\texcludesFile = a\x0c\n", "a\x0c"),
      ("[core]\n\texcludesFile =\x0ca\n", "\x0ca"),
      ("[core]\n\texcludesFile = \"a\x0bb\"\n", "a\x0bb"),
      ("[core]\n\texcludesFile = a\0b\n", "a"),
      ("[core]\n\texcludesFile = :(optional)~/a\n", ":(optional)~/a"),
    ]

    for i, (content, expected) in cases:
      let parsed = parseGitConfig(content)
      if parsed.errorLine != 0 or parsed.excludesFile != some(expected):
        checkpoint "case " & $i & ": " & escape(content)
        check parsed.errorLine == 0
        check parsed.excludesFile == some(expected)

  test "sections and keys":
    for content in [
      "[alias]\n\texcludesFile = a\n", "[core \"sub\"]\n\texcludesFile = a\n",
      "[core.sub]\n\texcludesFile = a\n", "[core \"a b\"]\n\texcludesFile = a\n",
      "excludesFile = a\n", "[user]\n\texcludesFile = a\n",
    ]:
      let parsed = parseGitConfig(content)
      if parsed.errorLine != 0 or parsed.excludesFile.isSome:
        checkpoint escape(content)
        check parsed.errorLine == 0
        check parsed.excludesFile.isNone

    check parseGitConfig("[CORE]\n\tExClUdEsFiLe = a\n").excludesFile == some("a")
    check parseGitConfig("[Core]\n\texcludesfile = a\n").excludesFile == some("a")
    check parseGitConfig(
      "; comment\n# comment\n\n  \t\n[core]\n" & "\texcludesFile = a\n"
    ).excludesFile == some("a")
    check parseGitConfig(
      "[core]\n\texcludesFile = a\n" & "[core]\n\texcludesFile = b\n"
    ).excludesFile == some("b")
    check parseGitConfig(
      "[core]\n\texcludesFile = a\n\n[core]\n" & "\texcludesFile = \"b\" # last\n"
    ).excludesFile == some("b")

  test "errors":
    let cases = [
      ("[core]\n\texcludesFile = \"x\n", 2),
      ("[core]\n\texcludesFile = x\\qb\n", 2),
      ("[core\n", 1),
      ("[]\n", 1),
      ("[core]\n\tbad key = x\n", 2),
      ("[core]\n\tbad.key = x\n", 2),
      ("[core]\n\texcludesFile\n", 2),
      ("not a config\n", 1),
      ("[core]\n\tk = \"a\" b\\q\n", 2),
      ("\x0b[core]\n", 1),
      ("\x0c[core]\n", 1),
      ("[core\x0b\"sub\"]\n", 1),
    ]

    for i, (content, line) in cases:
      let parsed = parseGitConfig(content)
      if parsed.errorLine != line:
        checkpoint "case " & $i & ": " & escape(content)
        check parsed.errorLine == line

    let kept = parseGitConfig("[core]\n\texcludesFile = ~/a\n\tbad key\n")
    check kept.errorLine == 3
    check kept.excludesFile == some("~/a")

    let missing = parseGitConfig("[core]\n\texcludesFile\n")
    check missing.errorLine == 2
    check missing.excludesFile.isNone

type OracleValue = tuple[status: int, value: Option[string], line: int]

proc gitConfigFileValue(isolated: IsolatedEnv, path: string): OracleValue =
  ## Reads one file with git. 128 means git rejected the syntax, and `line`
  ## is the line it reported, when it names one.
  let res =
    isolated.git("", @["config", "-f", path, "--null", "--get", "core.excludesFile"])
  result.status = res.exitCode
  case res.exitCode
  of 0:
    doAssert res.output.endsWith('\0'), escape(res.output)
    result.value = some(res.output[0 ..< res.output.len - 1])
  of 128:
    const marker = "bad config line "
    let start = res.errorOutput.find(marker)
    if start >= 0:
      var i = start + marker.len
      while i < res.errorOutput.len and res.errorOutput[i].isDigit:
        result.line = result.line * 10 + (res.errorOutput[i].ord - '0'.ord)
        inc i
  else:
    discard

template compareWithGit(
    isolated, fixture, content, label: untyped, definedCount: untyped
) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    let path = fixture.file("cfg", content)
    let expected = gitConfigFileValue(isolated, path)
    let actual = parseGitConfig(content)
    case expected.status
    of 0:
      inc definedCount
      if actual.errorLine != 0 or actual.excludesFile != expected.value:
        checkpoint label
        checkpoint "config: " & escape(content)
        check actual.errorLine == 0
        check actual.excludesFile == expected.value
    of 1:
      if actual.errorLine != 0 or actual.excludesFile.isSome:
        checkpoint label
        checkpoint "config: " & escape(content)
        check actual.errorLine == 0
        check actual.excludesFile.isNone
    of 128:
      if actual.errorLine == 0:
        checkpoint label & ": git rejected a config that we accepted"
        checkpoint "config: " & escape(content)
        check actual.errorLine > 0
      elif expected.line > 0 and actual.errorLine != expected.line:
        checkpoint label & ": line differs from git"
        checkpoint "config: " & escape(content)
        check actual.errorLine == expected.line
    else:
      checkpoint label & ": unexpected git exit " & $expected.status
      check false

const
  sectionPool = [
    ("[core]", true),
    ("[CORE]", true),
    ("[Core]", true),
    (" [core] ", true),
    ("[alias]", false),
    ("[user]", false),
    ("[core \"sub\"]", false),
    ("[core.sub]", false),
    ("[core \"a.b\"]", false),
  ]
  coreKeys = ["excludesFile", "ExcludesFile", "EXCLUDESFILE", "excludesfile"]
  otherKeys = ["other", "excludes-file", "x1", "a-b", "k"]
  plainChars = "abzAZ09/._-~\v\f"
  quotedChars = "abzAZ09/._-~ #;:\v\f"

proc randomRun(rng: var Rand, alphabet: string, maxLen: int): string =
  for _ in 0 ..< rng.rand(maxLen + 1):
    result.add alphabet[rng.rand(alphabet.high)]

proc randomValue(rng: var Rand, tildeSafe = false): string =
  ## `tildeSafe` keeps a leading `~` out of values, since `git config --path`
  ## would expand `~user` and fail when the user does not exist.
  let plain = if tildeSafe: "abzAZ09/._-" else: plainChars
  let quoted = if tildeSafe: "abzAZ09/._- #;:" else: quotedChars
  case rng.rand(9)
  of 0:
    "\"" & randomRun(rng, quoted, 8) & "\""
  of 1:
    "~/a" & ["\\\\", "\\t", "\\\"", "\\n"][rng.rand(3)] & "b"
  of 2:
    randomRun(rng, plain, 6) & "  # tail"
  of 3:
    "~/a\\\nb"
  of 4:
    "\"" & randomRun(rng, quoted, 5) & "\"   "
  of 5:
    randomRun(rng, plain, 6) & "\t"
  of 6:
    "a   \"b c\"   d"
  else:
    var value = ""
    for _ in 0 .. rng.rand(3):
      case rng.rand(3)
      of 0:
        value.add randomRun(rng, plain, 6)
      of 1:
        value.add "\"" & randomRun(rng, quoted, 5) & "\""
      else:
        value.add ["\\\\", "\\t", "\\\""][rng.rand(2)]
    value

proc randomEntry(rng: var Rand, tildeSafe = false): string =
  let indent = ["", "\t", "  ", " \t"][rng.rand(3)]
  let key =
    if rng.rand(3) == 0:
      otherKeys[rng.rand(otherKeys.high)]
    else:
      coreKeys[rng.rand(coreKeys.high)]
  if key.toLowerAscii == "excludesfile":
    let before = ["", " ", "  "][rng.rand(2)]
    let after = ["", " ", "\t"][rng.rand(2)]
    indent & key & before & "=" & after & randomValue(rng, tildeSafe)
  elif rng.rand(6) == 0:
    indent & key
  else:
    indent & key & " = " &
      randomRun(rng, if tildeSafe: "abzAZ09/._-" else: plainChars, 5)

proc randomConfig(rng: var Rand, tildeSafe = false): string =
  var lines: seq[string]
  for _ in 0 ..< rng.rand(1 .. 7):
    case rng.rand(9)
    of 0, 1, 2:
      let section = sectionPool[rng.rand(sectionPool.high)]
      var line = ["", " ", "\t"][rng.rand(2)] & section[0]
      if rng.rand(6) == 0:
        line.add " # section"
      elif section[1] and rng.rand(5) == 0:
        line.add " excludesFile = " & randomValue(rng, tildeSafe)
      lines.add line
    of 3, 4:
      lines.add ["", "# comment", "; note", "   # x"][rng.rand(3)]
    else:
      lines.add randomEntry(rng, tildeSafe)
  let eol = if rng.rand(5) == 0: "\r\n" else: "\n"
  if rng.rand(10) == 0:
    result.add "\xEF\xBB\xBF"
  result.add lines.join(eol)
  if rng.rand(6) != 0:
    result.add eol

const damagedBytes =
  ['\x0b', '\x0c', '[', ']', '"', '\\', '=', '#', ' ', '\t', '\n', '\r', '~', 'a']

proc randomMalformedConfig(rng: var Rand): string =
  ## Damages a valid config so that the parser has to classify the bytes the
  ## way git does. Error line numbers are not compared, since git reports
  ## some incomplete section headers on the following line.
  result = randomConfig(rng)
  for _ in 0 ..< rng.rand(1 .. 4):
    case rng.rand(2)
    of 0:
      if result.len > 0:
        let i = rng.rand(result.high)
        if i < result.high:
          result = result[0 ..< i] & result[i + 1 .. ^1]
        else:
          result.setLen(i)
    of 1:
      result.insert($damagedBytes[rng.rand(damagedBytes.high)], rng.rand(result.len))
    else:
      if result.len > 0:
        result[rng.rand(result.high)] = damagedBytes[rng.rand(damagedBytes.high)]

suite "git config parsing versus git":
  test "fixed configs":
    if not hasGit():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var definedCount: int
      for i, content in [
        "", "[core]\n\texcludesFile = ~/a\n", "[core]\n\texcludesFile =\n",
        "[core]\n\texcludesFile = \"~/a b\" # c\n",
        "[alias]\n\texcludesFile = ~/wrong\n",
        "[core]\n\texcludesFile = a\n\texcludesFile = \"b\\tc\"\n",
        "[core]\n\texcludesFile = \"a\\\nb\"\n", "[core]\n\texcludesFile = a\\\nb\n",
        "\xEF\xBB\xBF[core]\r\n\texcludesFile = a\r\n",
        "[core]\n\texcludesFile = \"a\"   \"b\"\n",
        "[core]\n\texcludesFile = a   \"\"\n", "[core]\n\texcludesFile = a\x0b\n",
        "[core]\n\texcludesFile =\x0ca\n",
      ]:
        compareWithGit(isolated, fixture, content, "fixed " & $i, definedCount)
      check definedCount >= 7

      for i, content in [
        "[core]\n\texcludesFile = \"x\n", "[core]\n\texcludesFile = x\\q\n", "[core\n",
        "[]\n", "[core]\n\tbad key = x\n", "[core]\n\tbad.key = x\n", "\x0b[core]\n",
        "[core\x0b\"sub\"]\n",
      ]:
        let path = fixture.file("bad", content)
        let expected = gitConfigFileValue(isolated, path)
        check expected.status == 128
        let actual = parseGitConfig(content)
        if actual.errorLine != expected.line or actual.errorLine == 0:
          checkpoint "bad case " & $i & ": " & escape(content)
          check actual.errorLine == expected.line
          check actual.errorLine > 0

      # A valueless key parses for `git config --get`, but asking for its
      # path makes git reject the file, which is what the walker needs.
      let missingPath = fixture.file("missing", "[core]\n\texcludesFile\n")
      let missing = isolated.git(
        "",
        @["config", "-f", missingPath, "--path", "--null", "--get", "core.excludesFile"],
      )
      check missing.exitCode == 128
      check "bad config line 2" in missing.errorOutput
      check parseGitConfig("[core]\n\texcludesFile\n").errorLine == 2

  test "random configs":
    if not hasGit():
      skip()
    else:
      var rng = initRand(0xC0FFEE)
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var definedCount: int
      for caseIndex in 0 ..< 100:
        let content = randomConfig(rng)
        compareWithGit(isolated, fixture, content, "random " & $caseIndex, definedCount)
      check definedCount > 10

  test "random malformed configs":
    if not hasGit():
      skip()
    else:
      var rng = initRand(0xBAD0)
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var rejected: int
      for caseIndex in 0 ..< 80:
        let content = randomMalformedConfig(rng)
        let path = fixture.file("bad", content)
        let expected = gitConfigFileValue(isolated, path)
        let actual = parseGitConfig(content)
        case expected.status
        of 0:
          # A valueless key prints an empty value and parses for git, while
          # the parser stops there because it has no path to use.
          if not (expected.value == some("") and actual.errorLine > 0):
            if actual.errorLine != 0 or actual.excludesFile != expected.value:
              checkpoint "malformed " & $caseIndex & ": " & escape(content)
              check actual.errorLine == 0
              check actual.excludesFile == expected.value
        of 1:
          if actual.errorLine != 0 or actual.excludesFile.isSome:
            checkpoint "malformed " & $caseIndex & ": " & escape(content)
            check actual.errorLine == 0
            check actual.excludesFile.isNone
        of 128:
          inc rejected
          if actual.errorLine == 0:
            checkpoint "malformed " & $caseIndex & " accepted: " & escape(content)
            check actual.errorLine > 0
        else:
          checkpoint "malformed " & $caseIndex & ": unexpected git exit " &
            $expected.status
          check false
      check rejected > 10

suite "global ignore path":
  test "reads the XDG config first, then ~/.gitconfig":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let lookup = lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)])

    discard fixture.file("xdg/git/config", "[core]\n\texcludesFile = ~/xdg.txt\n")
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile = ~/home.txt\n")
    var resolved = globalIgnorePath(lookup)
    check resolved.path == some(home & "/home.txt")
    check resolved.diagnostics.len == 0

    removeFile(fixture.path("home/.gitconfig"))
    resolved = globalIgnorePath(lookup)
    check resolved.path == some(home & "/xdg.txt")
    check resolved.diagnostics.len == 0

  test "falls back to the default global ignore file":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let lookup = lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)])

    discard fixture.file("home/.gitconfig", "[alias]\n\tx = y\n")
    check globalIgnorePath(lookup).path == some(xdg / "git" / "ignore")

    # A cache-like default path exists only when XDG_CONFIG_HOME is unset.
    removeFile(fixture.path("home/.gitconfig"))
    var noXdg = lookupOf([("HOME", home)])
    check globalIgnorePath(noXdg).path == some(home / ".config" / "git" / "ignore")
    noXdg = lookupOf([("HOME", home), ("XDG_CONFIG_HOME", "")])
    check globalIgnorePath(noXdg).path == some(home / ".config" / "git" / "ignore")

    discard
      fixture.file("home/.config/git/config", "[core]\n\texcludesFile = ~/cfg.txt\n")
    check globalIgnorePath(lookupOf([("HOME", home)])).path == some(home & "/cfg.txt")

  test "does not fall back for an empty excludesFile":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile =\n")
    let resolved =
      globalIgnorePath(lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)]))
    check resolved.path.isNone
    check resolved.diagnostics.len == 0

  test "expands a leading tilde":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let lookup = lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)])

    for (content, expected) in [
      ("[core]\n\texcludesFile = ~\n", home),
      ("[core]\n\texcludesFile = ~/\n", home & "/"),
      ("[core]\n\texcludesFile = \"~/a b\"\n", home & "/a b"),
      ("[core]\n\texcludesFile = /abs/~/x\n", "/abs/~/x"),
    ]:
      discard fixture.file("home/.gitconfig", content)
      let resolved = globalIgnorePath(lookup)
      if resolved.path != some(expected) or resolved.diagnostics.len != 0:
        checkpoint escape(content)
        check resolved.path == some(expected)
        check resolved.diagnostics.len == 0

  test "reports a tilde with a user name":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let lookup = lookupOf([("HOME", home)])
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile = ~user/x\n")
    let resolved = globalIgnorePath(lookup)
    check resolved.path.isNone
    check resolved.diagnostics == @["failed to expand user dir in: '~user/x'"]

  test "reports a tilde that cannot be expanded":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let xdg = fixture.dir("xdg")
    discard fixture.file("xdg/git/config", "[core]\n\texcludesFile = ~/a.txt\n")
    let resolved = globalIgnorePath(lookupOf([("XDG_CONFIG_HOME", xdg)]))
    check resolved.path.isNone
    check resolved.diagnostics.len == 1
    check "failed to expand user dir in: '~/a.txt'" in resolved.diagnostics[0]

    removeFile(fixture.path("xdg/git/config"))
    check globalIgnorePath(lookupOf([("XDG_CONFIG_HOME", xdg)])).path ==
      some(xdg / "git" / "ignore")

  test "reports unreadable and malformed config files":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let lookup = lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)])

    discard fixture.file("xdg/git/config", "[core]\n\texcludesFile = ~/xdg.txt\n")
    discard fixture.dir("home/.gitconfig")
    var resolved = globalIgnorePath(lookup)
    check resolved.path == some(home & "/xdg.txt")
    check resolved.diagnostics.len == 1
    check "home" in resolved.diagnostics[0]
    check "not a regular file" in resolved.diagnostics[0]

    removeDir(fixture.path("home/.gitconfig"))
    discard fixture.file(
      "home/.gitconfig", "[core]\n\texcludesFile = ~/home.txt\n\tbad key\n"
    )
    resolved = globalIgnorePath(lookup)
    check resolved.path == some(home & "/home.txt")
    check resolved.diagnostics == @[
      "bad config line 3 in file " & (home / ".gitconfig")
    ]

  test "reports a config file over 1 MiB":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    discard fixture.file(
      "home/.gitconfig",
      "[core]\n\texcludesFile = ~/big-ignore\n" & "#".repeat(1024 * 1024),
    )

    let resolved =
      globalIgnorePath(lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)]))
    # The rules are dropped, so the default global ignore file is used.
    check resolved.path == some(xdg / "git" / "ignore")
    check resolved.diagnostics.len == 1
    if resolved.diagnostics.len == 1:
      check "config file too large" in resolved.diagnostics[0]
      check ".gitconfig" in resolved.diagnostics[0]

  when not defined(windows):
    test "skips a FIFO config file instead of waiting for it":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let home = fixture.dir("home")
      let xdg = fixture.dir("xdg")
      discard fixture.fifo("home/.gitconfig")

      let resolved =
        globalIgnorePath(lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)]))
      check resolved.path == some(xdg / "git" / "ignore")
      check resolved.diagnostics.len == 0

  test "does not follow includes or repository config":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    discard fixture.file("home/extra", "[core]\n\texcludesFile = ~/extra.txt\n")
    discard fixture.file("home/.gitconfig", "[include]\n\tpath = ~/extra\n")
    discard fixture.file(".git/config", "[core]\n\texcludesFile = ~/repo.txt\n")
    let resolved =
      globalIgnorePath(lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)]))
    check resolved.path == some(xdg / "git" / "ignore")
    check resolved.diagnostics.len == 0

  test "reads the system config before the global ones":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let system = fixture.file("system", "[core]\n\texcludesFile = ~/system.txt\n")
    let withSystem = @[
      ("HOME", home),
      ("XDG_CONFIG_HOME", xdg),
      ("GIT_CONFIG_NOSYSTEM", ""),
      ("GIT_CONFIG_SYSTEM", system),
    ]
    var resolved = globalIgnorePath(lookupOf(withSystem))
    check resolved.path == some(home & "/system.txt")
    check resolved.diagnostics.len == 0

    # A global value wins over the system one, and so does an empty one.
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile = ~/home.txt\n")
    check globalIgnorePath(lookupOf(withSystem)).path == some(home & "/home.txt")
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile =\n")
    check globalIgnorePath(lookupOf(withSystem)).path == none(string)
    removeFile(home / ".gitconfig")

    # GIT_CONFIG_GLOBAL leaves the system config in place.
    let globalConfig = fixture.file("global", "[core]\n\tother = 1\n")
    resolved =
      globalIgnorePath(lookupOf(withSystem & @[("GIT_CONFIG_GLOBAL", globalConfig)]))
    check resolved.path == some(home & "/system.txt")

    # A set but empty GIT_CONFIG_SYSTEM names no file. On Windows no default
    # is tried either, so the host's /etc/gitconfig cannot show up.
    resolved = globalIgnorePath(
      lookupOf(
        [
          ("HOME", home),
          ("XDG_CONFIG_HOME", xdg),
          ("GIT_CONFIG_NOSYSTEM", ""),
          ("GIT_CONFIG_SYSTEM", ""),
        ]
      ),
      windows = true,
    )
    check resolved.path == some(xdg / "git" / "ignore")

  test "Windows reads a system config only from GIT_CONFIG_SYSTEM":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let lookup =
      lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg), ("GIT_CONFIG_NOSYSTEM", "")])
    # On Windows no default path is tried, so nothing of the host's
    # /etc/gitconfig can show up.
    var resolved = globalIgnorePath(lookup, windows = true)
    check resolved.path == some(xdg / "git" / "ignore")
    check resolved.diagnostics.len == 0

    let system = fixture.file("system", "[core]\n\texcludesFile = ~/system.txt\n")
    resolved = globalIgnorePath(
      lookupOf(
        [
          ("HOME", home),
          ("XDG_CONFIG_HOME", xdg),
          ("GIT_CONFIG_NOSYSTEM", ""),
          ("GIT_CONFIG_SYSTEM", system),
        ]
      ),
      windows = true,
    )
    check resolved.path == some(home & "/system.txt")
    check resolved.diagnostics.len == 0

  when defined(posix):
    test "an unreadable system config is reported":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let home = fixture.dir("home")
      let xdg = fixture.dir("xdg")
      let system = fixture.file("system", "[core]\n\texcludesFile = ~/system.txt\n")
      let global = fixture.file("global", "[core]\n\texcludesFile = ~/global.txt\n")
      doAssert chmod(system.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(system.cstring, Mode(0o644))
      doAssert chmod(global.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(global.cstring, Mode(0o644))
      if geteuid() == 0:
        skip() # root can read the files anyway
      else:
        let resolved = globalIgnorePath(
          lookupOf(
            [
              ("HOME", home),
              ("XDG_CONFIG_HOME", xdg),
              ("GIT_CONFIG_NOSYSTEM", ""),
              ("GIT_CONFIG_SYSTEM", system),
              ("GIT_CONFIG_GLOBAL", global),
            ]
          )
        )
        check resolved.path == some(xdg / "git" / "ignore")
        # Only the system config is reported; an unreadable global one is
        # skipped silently, as in git.
        check resolved.diagnostics.len == 1
        check resolved.diagnostics[0].startsWith("unable to access '" & system & "': ")

  test "GIT_CONFIG_NOSYSTEM takes git's booleans":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let system = fixture.file("system", "[core]\n\texcludesFile = ~/system.txt\n")
    let fromSystem = some(home & "/system.txt")
    let fallback = some(xdg / "git" / "ignore")
    for (value, skipped) in [
      ("1", true),
      ("TRUE", true),
      ("On", true),
      ("yes", true),
      ("0x10", true),
      (" 1", true),
      ("1k", true),
      ("-1", true),
      ("010", true),
      ("0", false),
      ("no", false),
      ("off", false),
      ("false", false),
      ("", false),
      ("0x0", false),
      ("0k", false),
      ("+0", false),
    ]:
      let resolved = globalIgnorePath(
        lookupOf(
          [
            ("HOME", home),
            ("XDG_CONFIG_HOME", xdg),
            ("GIT_CONFIG_NOSYSTEM", value),
            ("GIT_CONFIG_SYSTEM", system),
          ]
        )
      )
      checkpoint "GIT_CONFIG_NOSYSTEM=" & value
      check resolved.path == (if skipped: fallback else: fromSystem)
      check resolved.diagnostics.len == 0

    # git stops on a value it cannot read; shirabe reports it and leaves the
    # system config out.
    for value in ["abc", "1 ", "08", "0x", "1kb", "3g", "99999999999999999999"]:
      let resolved = globalIgnorePath(
        lookupOf(
          [
            ("HOME", home),
            ("XDG_CONFIG_HOME", xdg),
            ("GIT_CONFIG_NOSYSTEM", value),
            ("GIT_CONFIG_SYSTEM", system),
          ]
        )
      )
      checkpoint "GIT_CONFIG_NOSYSTEM=" & value
      check resolved.path == fallback
      check resolved.diagnostics ==
        @["bad boolean environment value '" & value & "' for 'GIT_CONFIG_NOSYSTEM'"]

  test "reads GIT_CONFIG_GLOBAL instead of the default global configs":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    discard fixture.file("xdg/git/config", "[core]\n\texcludesFile = ~/xdg.txt\n")
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile = ~/home.txt\n")
    let globalConfig =
      fixture.file("globalconfig", "[core]\n\texcludesFile = ~/env.txt\n")
    let lookup = lookupOf(
      [("HOME", home), ("XDG_CONFIG_HOME", xdg), ("GIT_CONFIG_GLOBAL", globalConfig)]
    )
    let resolved = globalIgnorePath(lookup)
    check resolved.path == some(home & "/env.txt")
    check resolved.diagnostics.len == 0

    # A set but empty GIT_CONFIG_GLOBAL names no file, so no global config is
    # read at all.
    let emptyLookup =
      lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg), ("GIT_CONFIG_GLOBAL", "")])
    let emptyResolved = globalIgnorePath(emptyLookup)
    check emptyResolved.path == some(xdg / "git" / "ignore")
    check emptyResolved.diagnostics.len == 0

  test "an empty HOME is used as is":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let globalConfig = fixture.file("globalconfig", "[core]\n\texcludesFile = ~/x\n")
    let resolved =
      globalIgnorePath(lookupOf([("HOME", ""), ("GIT_CONFIG_GLOBAL", globalConfig)]))
    check resolved.path == some("/x")
    check resolved.diagnostics.len == 0

  test "an optional excludesFile is used only when it exists":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    let xdg = fixture.dir("xdg")
    let lookup = lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)])
    discard fixture.file("home/present", "")
    discard
      fixture.file("home/.gitconfig", "[core]\n\texcludesFile = :(optional)~/present\n")
    var resolved = globalIgnorePath(lookup)
    check resolved.path == some(home & "/present")
    check resolved.diagnostics.len == 0

    # A missing optional file unsets the key, even over an earlier value, so
    # git falls back to the XDG default (checked with `git check-ignore`;
    # `git config --get` keeps the earlier value instead).
    discard fixture.file(
      "home/.gitconfig",
      "[core]\n\texcludesFile = /exists\n" & "\texcludesFile = :(optional)~/missing\n",
    )
    resolved = globalIgnorePath(lookup)
    check resolved.path == some(xdg / "git" / "ignore")
    check resolved.diagnostics.len == 0

    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile = :(optional)\n")
    check globalIgnorePath(lookup).path == some(xdg / "git" / "ignore")

  test "reports a %(prefix)/ path":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let home = fixture.dir("home")
    discard fixture.file("home/.gitconfig", "[core]\n\texcludesFile = %(prefix)/x\n")
    let resolved = globalIgnorePath(lookupOf([("HOME", home)]))
    check resolved.path.isNone
    check resolved.diagnostics == @["unsupported %(prefix)/ in: '%(prefix)/x'"]

  test "skips a config file without read permission":
    when defined(posix):
      let fixture = newFixture()
      defer:
        fixture.remove()
      let home = fixture.dir("home")
      let xdg = fixture.dir("xdg")
      let config =
        fixture.file("home/.gitconfig", "[core]\n\texcludesFile = ~/home.txt\n")
      setFilePermissions(config, {})
      defer:
        setFilePermissions(config, {fpUserRead, fpUserWrite})
      if readable(config):
        skip() # running as root
      else:
        let resolved =
          globalIgnorePath(lookupOf([("HOME", home), ("XDG_CONFIG_HOME", xdg)]))
        check resolved.path == some(xdg / "git" / "ignore")
        check resolved.diagnostics.len == 0
    else:
      skip()

  test "Windows resolves paths under the resolved home":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let drive = fixture.dir("drive")
    let xdg = fixture.dir("xdg")
    let lookup = lookupOf(
      [("HOMEDRIVE", drive), ("HOMEPATH", "/missing"), ("XDG_CONFIG_HOME", xdg)]
    )
    discard fixture.file("xdg/git/config", "[core]\n\texcludesFile = ~/cfg.txt\n")
    # HOMEDRIVE plus HOMEPATH is not a directory and USERPROFILE is unset, so
    # the home is unknown and `~` cannot expand.
    var resolved = globalIgnorePath(lookup, windows = true)
    check resolved.path.isNone
    check resolved.diagnostics.len == 1

    let lookupWithDrive =
      lookupOf([("HOMEDRIVE", drive), ("HOMEPATH", ""), ("XDG_CONFIG_HOME", xdg)])
    resolved = globalIgnorePath(lookupWithDrive, windows = true)
    check resolved.path == some(drive & "/cfg.txt")

    let lookupWithHome = lookupOf([("HOME", drive), ("XDG_CONFIG_HOME", xdg)])
    resolved = globalIgnorePath(lookupWithHome, windows = true)
    check resolved.path == some(drive & "/cfg.txt")

type GitGlobalValue = tuple[status: int, value: Option[string]]

proc gitGlobalValue(isolated: IsolatedEnv): GitGlobalValue =
  ## Reads the global scope without a scope flag so that git walks both
  ## `$XDG_CONFIG_HOME/git/config` and `~/.gitconfig`; `--global` looks at
  ## only one of them.
  let res = isolated.git(
    isolated.home, @["config", "--null", "--path", "--get", "core.excludesFile"]
  )
  result.status = res.exitCode
  if res.exitCode == 0:
    doAssert res.output.endsWith('\0'), escape(res.output)
    result.value = some(res.output[0 ..< res.output.len - 1])

template checkGlobalValue(isolated, xdgContent, homeContent, label: untyped) =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status variable is in scope.
  block:
    writeTo(isolated.xdgConfigHome / "git" / "config", xdgContent)
    writeTo(isolated.home / ".gitconfig", homeContent)
    let expected = gitGlobalValue(isolated)
    let actual = globalIgnorePath(tableLookup(isolated.env))
    if actual.diagnostics.len > 0:
      checkpoint label & ": " & actual.diagnostics.join(" | ")
      check actual.diagnostics.len == 0
    case expected.status
    of 0:
      if gitSlashes(actual.path) != gitSlashes(expected.value):
        checkpoint label & ": got " & $actual.path & ", git has " & $expected.value
        check gitSlashes(actual.path) == gitSlashes(expected.value)
    of 1:
      let fallback = isolated.xdgConfigHome / "git" / "ignore"
      if actual.path != some(fallback):
        checkpoint label & ": got " & $actual.path
        check actual.path == some(fallback)
    else:
      checkpoint label & ": unexpected git exit " & $expected.status
      check false

suite "global ignore path versus git":
  test "fixed configs":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      createDir(isolated.xdgConfigHome / "git")
      for i, (xdgContent, homeContent) in [
        (
          "[core]\n\texcludesFile = ~/xdg.txt\n",
          "[core]\n\texcludesFile = ~/home.txt\n",
        ),
        ("[core]\n\texcludesFile = ~/xdg.txt\n", ""),
        ("", "[core]\n\texcludesFile = ~/home.txt\n"),
        ("", ""),
        (
          "[core]\n\texcludesFile = ~/xdg.txt\n",
          "[alias]\n\texcludesFile = ~/wrong.txt\n",
        ),
        ("[core]\n\texcludesFile = ~/\n", ""),
        ("[core]\n\texcludesFile = \"~/a b\" # c\n", ""),
        ("[CORE]\r\n\tEXCLUDESFILE = ~/a\\\r\nb\r\n", ""),
      ]:
        checkGlobalValue(isolated, xdgContent, homeContent, "fixed " & $i)

  test "GIT_CONFIG_GLOBAL":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      writeTo(
        isolated.xdgConfigHome / "git" / "config",
        "[core]\n\texcludesFile = ~/xdg.txt\n",
      )
      writeTo(isolated.home / ".gitconfig", "[core]\n\texcludesFile = ~/home.txt\n")
      let globalConfig = isolated.root / "globalconfig"
      writeTo(globalConfig, "[core]\n\texcludesFile = ~/global.txt\n")
      isolated.env["GIT_CONFIG_GLOBAL"] = globalConfig
      let expected = gitGlobalValue(isolated)
      let actual = globalIgnorePath(tableLookup(isolated.env))
      check actual.diagnostics.len == 0
      check expected.status == 0
      check gitSlashes(actual.path) == gitSlashes(expected.value)
      check actual.path == some(isolated.home & "/global.txt")

      isolated.env["GIT_CONFIG_GLOBAL"] = ""
      let emptyExpected = gitGlobalValue(isolated)
      let emptyActual = globalIgnorePath(tableLookup(isolated.env))
      check emptyExpected.status == 1
      check emptyActual.diagnostics.len == 0
      check emptyActual.path == some(isolated.xdgConfigHome / "git" / "ignore")

  test "system config":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let system = isolated.root / "systemconfig"
      writeTo(system, "[core]\n\texcludesFile = ~/system.txt\n")
      isolated.env["GIT_CONFIG_SYSTEM"] = system
      for i, (noSystem, homeContent) in [
        ("", ""),
        ("0", "[core]\n\texcludesFile = ~/home.txt\n"),
        ("off", "[core]\n\texcludesFile =\n"),
        ("1", ""),
        ("yes", "[core]\n\texcludesFile = ~/home.txt\n"),
      ]:
        isolated.env["GIT_CONFIG_NOSYSTEM"] = noSystem
        writeTo(isolated.home / ".gitconfig", homeContent)
        let expected = gitGlobalValue(isolated)
        let actual = globalIgnorePath(tableLookup(isolated.env))
        checkpoint "system " & $i
        check actual.diagnostics.len == 0
        if expected.status == 0:
          # An empty value turns the global ignore file off.
          let path =
            if expected.value == some(""):
              none(string)
            else:
              expected.value
          check gitSlashes(actual.path) == gitSlashes(path)
        else:
          check expected.status == 1
          check actual.path == some(isolated.xdgConfigHome / "git" / "ignore")

  test "without XDG_CONFIG_HOME":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      isolated.env.del("XDG_CONFIG_HOME")
      createDir(isolated.home / ".config" / "git")
      writeTo(
        isolated.home / ".config" / "git" / "config",
        "[core]\n\texcludesFile = ~/.config.txt\n",
      )
      writeTo(isolated.home / ".gitconfig", "[core]\n\texcludesFile = ~/home.txt\n")
      let expected = gitGlobalValue(isolated)
      let actual = globalIgnorePath(tableLookup(isolated.env))
      check expected.status == 0
      check gitSlashes(actual.path) == gitSlashes(expected.value)
      check actual.path == some(isolated.home & "/home.txt")

      removeFile(isolated.home / ".gitconfig")
      writeTo(isolated.home / ".config" / "git" / "config", "")
      let emptyExpected = gitGlobalValue(isolated)
      check emptyExpected.status == 1
      check globalIgnorePath(tableLookup(isolated.env)).path ==
        some(isolated.home / ".config" / "git" / "ignore")

  test "random configs":
    if not hasGit():
      skip()
    else:
      var rng = initRand(0x51A9)
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      createDir(isolated.xdgConfigHome / "git")
      var found, fallback, empty: int
      for caseIndex in 0 ..< 60:
        let xdgContent =
          if rng.rand(4) == 0:
            ""
          else:
            randomConfig(rng, tildeSafe = true)
        let homeContent =
          if rng.rand(4) == 0:
            ""
          else:
            randomConfig(rng, tildeSafe = true)
        writeTo(isolated.xdgConfigHome / "git" / "config", xdgContent)
        writeTo(isolated.home / ".gitconfig", homeContent)
        let expected = gitGlobalValue(isolated)
        let actual = globalIgnorePath(tableLookup(isolated.env))
        if actual.diagnostics.len > 0:
          checkpoint "random " & $caseIndex & ": " & actual.diagnostics.join(" | ")
          checkpoint "xdg: " & escape(xdgContent)
          checkpoint "home: " & escape(homeContent)
          check actual.diagnostics.len == 0
        case expected.status
        of 0:
          inc found
          if expected.value == some(""):
            # An empty value disables the XDG default instead of using it.
            inc empty
            check actual.path.isNone
          elif gitSlashes(actual.path) != gitSlashes(expected.value):
            checkpoint "random " & $caseIndex & ": got " & $actual.path & ", git has " &
              $expected.value
            checkpoint "xdg: " & escape(xdgContent)
            checkpoint "home: " & escape(homeContent)
            check gitSlashes(actual.path) == gitSlashes(expected.value)
        of 1:
          inc fallback
          if actual.path != some(isolated.xdgConfigHome / "git" / "ignore"):
            checkpoint "random " & $caseIndex & ": got " & $actual.path
            check actual.path == some(isolated.xdgConfigHome / "git" / "ignore")
        else:
          checkpoint "random " & $caseIndex & ": unexpected git exit " & $expected.status
          checkpoint "xdg: " & escape(xdgContent)
          checkpoint "home: " & escape(homeContent)
          check false
      check found > 5
      check fallback > 0
      check empty > 0

  test "empty XDG_CONFIG_HOME":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      isolated.env["XDG_CONFIG_HOME"] = ""
      createDir(isolated.home / ".config" / "git")
      writeTo(
        isolated.home / ".config" / "git" / "config",
        "[core]\n\texcludesFile = ~/cfg.txt\n",
      )
      writeTo(isolated.home / ".gitconfig", "")
      let expected = gitGlobalValue(isolated)
      check expected.status == 0
      check gitSlashes(expected.value) == gitSlashes(some(isolated.home & "/cfg.txt"))
      check gitSlashes(globalIgnorePath(tableLookup(isolated.env)).path) ==
        gitSlashes(expected.value)
