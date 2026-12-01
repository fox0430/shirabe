import std/[algorithm, os, sequtils, strtabs, strutils, unittest]
import support/[fixture, oracle]

suite "oracle":
  test "missing tools are reported as absent":
    check findTool("shirabe-no-such-tool").len == 0

  test "isolated environment":
    let isolated = newIsolatedEnv()
    defer:
      isolated.remove()
    check dirExists(isolated.home)
    check dirExists(isolated.xdgConfigHome)
    check isolated.env["HOME"] == isolated.home
    check isolated.env["XDG_CONFIG_HOME"] == isolated.xdgConfigHome
    check isolated.env["GIT_CONFIG_NOSYSTEM"] == "1"
    check not fileExists(isolated.env["GIT_CONFIG_SYSTEM"])
    check not isolated.env.hasKey("RIPGREP_CONFIG_PATH")

  test "git reads only the isolated home":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      writeFile(isolated.home / ".gitconfig", "[user]\n\tname = shirabe-oracle\n")
      let res =
        isolated.git(isolated.home, @["config", "--global", "--get", "user.name"])
      check res.exitCode == 0
      check res.output.strip() == "shirabe-oracle"

  test "captures exit codes":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let ok = isolated.git(isolated.home, @["--version"])
      check ok.exitCode == 0
      check "git version" in ok.output
      let bad = isolated.git(isolated.home, @["not-a-subcommand"])
      check bad.exitCode != 0

  test "stderr is kept out of stdout":
    if not hasGit():
      skip()
    else:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      let bad = isolated.git(isolated.home, @["not-a-subcommand"])
      check bad.exitCode != 0
      check bad.output.len == 0
      check "not-a-subcommand" in bad.errorOutput

  test "rg lists fixture files":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a.txt", "a")
      discard fixture.file("sub/b.txt", "b")
      discard fixture.dir("empty")
      discard fixture.file(".hidden", "h")

      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      check isolated.rgFiles(fixture.root).sorted == @["a.txt", nativePath("sub/b.txt")]
      check isolated.rgFiles(fixture.root, ["--hidden"]).sorted ==
        @[".hidden", "a.txt", nativePath("sub/b.txt")]

  test "rg ignores the parent config path":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file(".hidden", "h")
      let poison = fixture.file("poison-config", "--hidden\n")

      let saved = getEnv("RIPGREP_CONFIG_PATH")
      let had = existsEnv("RIPGREP_CONFIG_PATH")
      putEnv("RIPGREP_CONFIG_PATH", poison)
      try:
        let isolated = newIsolatedEnv()
        defer:
          isolated.remove()
        check not isolated.env.hasKey("RIPGREP_CONFIG_PATH")
        let res = isolated.rg(fixture.root, @["--files", "--null"])
        check res.exitCode == 0
        check res.output.split('\0').filterIt(it.len > 0) == @["poison-config"]
      finally:
        if had:
          putEnv("RIPGREP_CONFIG_PATH", saved)
        else:
          delEnv("RIPGREP_CONFIG_PATH")

  test "rg with no files returns an empty list":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      check isolated.rgFiles(fixture.root).len == 0
      discard fixture.file(".ignore", "*\n")
      discard fixture.file("a.txt", "a")
      check isolated.rgFiles(fixture.root).len == 0

  test "rg errors still raise":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      expect OSError:
        discard isolated.rgFiles(fixture.root, ["--no-such-rg-flag"])

  test "rg's JSON matches become triples":
    let output =
      """{"type":"begin","data":{"path":{"text":"./a.txt"}}}""" & "\n" &
      """{"type":"match","data":{"path":{"text":"./a.txt"},""" &
      """"lines":{"text":"x foo\n"},"line_number":3,"absolute_offset":0,""" &
      """"submatches":[{"match":{"text":"foo"},"start":2,"end":5}]}}""" & "\n" &
      """{"type":"match","data":{"path":{"bytes":"d2X/aXJk"},""" &
      """"lines":{"text":"abc"},"line_number":1,"absolute_offset":0,""" &
      """"submatches":[]}}""" & "\n" & """{"type":"summary","data":{}}""" & "\n"
    check parseRgJson(output) ==
      @[
        (path: "a.txt", line: 3, column: 3),
        # A path that is not UTF-8 comes as base64; a line without submatches
        # has no column.
        (path: "we\xFFird", line: 1, column: 0),
      ]

  test "a line that is not JSON raises":
    expect OracleError:
      discard parseRgJson("a.txt\x001:1:foo\n")

  test "rg searches fixture files":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("a.txt", "foo\nx foo\n")
      discard fixture.file("sub/b.txt", "bar\n")
      discard fixture.file(".hidden", "foo\n")

      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      check isolated.rgSearch(fixture.root, "foo").sorted ==
        @[(path: "a.txt", line: 1, column: 1), (path: "a.txt", line: 2, column: 3)]
      check isolated.rgSearch(fixture.root, "-bar", ["-F"]).len == 0
      check isolated.rgSearch(fixture.root, "BAR", ["-i"]) ==
        @[(path: nativePath("sub/b.txt"), line: 1, column: 1)]
      expect OSError:
        discard isolated.rgSearch(fixture.root, "(")

  test "all GIT_ variables are cleared":
    const keys = ["GIT_CONFIG_PARAMETERS", "GIT_TEMPLATE_DIR"]
    var saved: seq[(string, bool, string)]
    for key in keys:
      saved.add (key, existsEnv(key), getEnv(key))
    putEnv("GIT_CONFIG_PARAMETERS", "'core.excludesfile'='/shirabe-leak'")
    putEnv("GIT_TEMPLATE_DIR", "/shirabe-leak-templates")
    try:
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      for key in keys:
        check not isolated.env.hasKey(key)
      check isolated.env["GIT_CONFIG_NOSYSTEM"] == "1"
      if hasGit():
        let res = isolated.git(isolated.home, @["config", "--get", "core.excludesfile"])
        check res.exitCode != 0
        check "shirabe-leak" notin res.output
        check "shirabe-leak" notin res.errorOutput
    finally:
      for (key, had, value) in saved:
        if had:
          putEnv(key, value)
        else:
          delEnv(key)

  test "ignore files above the working directory are rejected":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let inner = fixture.dir("inner")
    checkCleanAncestors(inner)
    for marker in [".ignore", ".rgignore", ".gitignore"]:
      discard fixture.file(marker, "*.txt\n")
      expect OracleError:
        checkCleanAncestors(inner)
      removeFile(fixture.path(marker))
    discard fixture.gitDir()
    expect OracleError:
      checkCleanAncestors(inner)
    if hasRg():
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()
      expect OracleError:
        discard isolated.rgFiles(inner)
