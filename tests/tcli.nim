import std/[algorithm, os, strutils, unittest]
when defined(posix):
  import std/[osproc, posix]
import shirabe/cli
import shirabe/[pool, searcher]
import shirabe/walk
import support/fixture
import support/processenv

proc capture(
    fixture: Fixture, args: openArray[string], inFile: File = nil
): tuple[code: int, output, error: string] =
  let outPath = fixture.path("stdout.txt")
  let errPath = fixture.path("stderr.txt")
  var outFile = open(outPath, fmWrite)
  var errFile = open(errPath, fmWrite)
  try:
    result.code = cliMain(args, outFile, errFile, inFile)
  finally:
    outFile.close()
    errFile.close()
  result.output = readFile(outPath)
  result.error = readFile(errPath)

suite "cli parsing":
  test "defaults":
    let opts = parseArgs(["--files"])
    check opts.mode == cmFiles
    check opts.root == "."
    check not opts.walk.hidden
    check not opts.walk.sorted
    check not opts.nullTerminated
    check opts.walk.ignoreFiles == allIgnoreSources

  test "options":
    let opts =
      parseArgs(["--files", "-.", "--sort", "path", "-0", "--no-ignore-vcs", "sub/dir"])
    check opts.mode == cmFiles
    check opts.root == "sub/dir"
    check opts.walk.hidden
    check opts.walk.sorted
    check opts.nullTerminated
    check opts.walk.ignoreFiles == {isDotIgnore}

  test "sort forms":
    check not parseArgs(["--files"]).walk.sorted
    check not parseArgs(["--files", "--sort", "none"]).walk.sorted
    check parseArgs(["--files", "--sort", "path"]).walk.sorted
    check not parseArgs(["--files", "--sort=none"]).walk.sorted
    check parseArgs(["--files", "--sort=path"]).walk.sorted

  test "glob forms":
    check parseArgs(["--files"]).walk.globs.len == 0
    check parseArgs(
      ["--files", "-g", "*.nim", "-g!a", "-g=b", "--glob", "c/", "--glob=!d"]
    ).walk.globs == @["*.nim", "!a", "b", "c/", "!d"]
    expect CliError:
      discard parseArgs(["--files", "-g"])
    expect CliError:
      discard parseArgs(["--files", "--glob"])
    check parseArgs(["--files", "-g", "*.{c,h}"]).walk.globs == @["*.{c,h}"]
    # A glob rg refuses to parse is a usage error, not an empty result.
    for glob in ["a[", "a\\", "[!]", "a{b,c", "a}", "!x{", "[z-a]"]:
      checkpoint "glob: " & glob
      expect CliError:
        discard parseArgs(["--files", "-g", glob])

  test "thread forms":
    check parseArgs(["needle"]).threads == 0
    check parseArgs(["-j", "4", "needle"]).threads == 4
    check parseArgs(["-j4", "needle"]).threads == 4
    check parseArgs(["-j=4", "needle"]).threads == 4
    check parseArgs(["--threads", "3", "needle"]).threads == 3
    check parseArgs(["--threads=2", "needle"]).threads == 2
    check parseArgs(["-j0", "needle"]).threads == 0
    check parseArgs(["-j", $maxPoolThreads, "needle"]).threads == maxPoolThreads
    check threadCount(parseArgs(["-j", "5", "needle"])) == 5
    check threadCount(parseArgs(["needle"])) in 1 .. maxAutoThreads

  test "rejects a bad thread count":
    for args in [
      @["-j"],
      @["-j", "x", "needle"],
      @["-j-1", "needle"],
      @["-j=", "needle"],
      @["--threads=", "needle"],
      @["-jtwo", "needle"],
      @["-j1_0", "needle"],
      @["-j", "1_0", "needle"],
      @["--threads=1_0", "needle"],
      @["-j", $(maxPoolThreads + 1), "needle"],
      @["-j", "100000000000", "needle"],
      @["-j", $high(int), "needle"],
    ]:
      expect CliError:
        discard parseArgs(args)

  test "ignore sources":
    check parseArgs(["--files", "--no-ignore"]).walk.ignoreFiles.len == 0
    check not parseArgs(["--files"]).walk.followLinks
    check parseArgs(["--files", "-L"]).walk.followLinks
    check parseArgs(["--files", "--follow"]).walk.followLinks
    check parseArgs(["--files", "--no-ignore-vcs"]).walk.ignoreFiles ==
      allIgnoreSources - {isGit, isGitExclude, isGitGlobal}
    check parseArgs(["--files", "--no-ignore-exclude"]).walk.ignoreFiles ==
      allIgnoreSources - {isGitExclude}
    check parseArgs(["--files", "--no-ignore-global"]).walk.ignoreFiles ==
      allIgnoreSources - {isGitGlobal}
    check parseArgs(["--files", "--no-ignore-dot"]).walk.ignoreFiles ==
      allIgnoreSources - {isDotIgnore}

  test "ignore file forms":
    check parseArgs(["--files"]).walk.ignoreFilePaths.len == 0
    let opts =
      parseArgs(["--files", "--ignore-file", "a", "--no-ignore", "--ignore-file=b"])
    check opts.walk.ignoreFilePaths == @["a", "b"]
    check opts.walk.ignoreFiles.len == 0
    # As in rg, --no-ignore-files drops every --ignore-file, even a later one.
    check parseArgs(["--files", "--ignore-file", "a", "--no-ignore-files"]).walk.ignoreFilePaths.len ==
      0
    check parseArgs(["--files", "--no-ignore-files", "--ignore-file", "a"]).walk.ignoreFilePaths.len ==
      0
    expect CliError:
      discard parseArgs(["--files", "--ignore-file"])
    expect CliError:
      discard parseArgs(["--files", "--ignore-file-case-insensitive"])

  test "multiple ignore flags":
    let opts = parseArgs(["--files", "--no-ignore-dot", "--no-ignore-vcs"])
    check opts.walk.ignoreFiles.len == 0

  test "options end":
    let opts = parseArgs(["--files", "--", "-hidden-root"])
    check opts.root == "-hidden-root"
    check opts.mode == cmFiles

  test "help and version":
    check parseArgs(["--help"]).help
    check parseArgs(["-h"]).help
    check parseArgs(["--version"]).version

  test "help and version win over the arguments":
    check parseArgs(["--help", "a", "b", "c"]).help
    check parseArgs(["--files", "a", "b", "--help"]).help
    check parseArgs(["--version", "a", "b", "c"]).version
    # An unknown option is still an error, as in rg.
    expect CliError:
      discard parseArgs(["--help", "--bogus"])

  test "rejects unknown options":
    expect CliError:
      discard parseArgs(["--files", "--bogus"])

  test "short options in one cluster":
    # Checked with rg 16.0.0.
    let opts = parseArgs(["-inc", "todo", "src"])
    check opts.search.caseMode == cmInsensitive
    check opts.lineNumber
    check opts.count
    check opts.search.pattern == "todo"
    check opts.root == "src"
    let walk = parseArgs(["--files", "-.L0"])
    check walk.walk.hidden
    check walk.walk.followLinks
    check walk.nullTerminated
    # A value option takes the rest of the cluster, or the next argument.
    check parseArgs(["-ig*.nim", "x"]).walk.globs == @["*.nim"]
    check parseArgs(["-ig=*.nim", "x"]).walk.globs == @["*.nim"]
    check parseArgs(["-ig", "-in", "x"]).walk.globs == @["-in"]
    check parseArgs(["-nj2", "x"]).threads == 2
    check parseArgs(["-nj", "3", "x"]).threads == 3
    check parseArgs(["-hn"]).help

  test "rejects an unknown option in a cluster":
    for (args, name) in [
      (@["-ix", "a"], "'-x'"),
      (@["-xi", "a"], "'-x'"),
      (@["-i-", "a"], "'--'"),
      (@["-i=", "a"], "'-='"),
      (@["-é", "a"], "'-é'"),
      (@["-ié", "a"], "'-é'"),
      (@["-i\xC3", "a"], "'-\xC3'"),
    ]:
      try:
        discard parseArgs(args)
        check false
      except CliError as error:
        check error.msg == "unknown option: " & name
    expect CliError:
      discard parseArgs(["-ij"])

  test "every short option in the usage text works in a cluster":
    # parseArgs keeps its own sets of short options; this catches one added
    # to the usage text but not to them.
    var shorts: seq[char]
    for line in usageText.splitLines:
      if line.len > 4 and line.startsWith("  -") and line[4] == ',':
        shorts.add line[3]
    check shorts.len > 0
    for c in shorts:
      # A value option takes the rest of the cluster, so it goes last; a flag
      # is tried first and last.
      let clusters =
        if c in {'g', 'j'}:
          @["-n" & c & "2"]
        else:
          @["-n" & c, "-" & c & "n"]
      for cluster in clusters:
        checkpoint cluster
        discard parseArgs([cluster, "pat"])

  test "rejects a missing sort value":
    expect CliError:
      discard parseArgs(["--files", "--sort"])

  test "rejects an invalid sort value":
    expect CliError:
      discard parseArgs(["--files", "--sort", "modified"])

  test "rejects more than one path":
    expect CliError:
      discard parseArgs(["--files", "one", "two"])

  test "search defaults":
    let opts = parseArgs(["needle"])
    check opts.mode == cmSearch
    check opts.search.pattern == "needle"
    check opts.root == "."
    check not opts.rootGiven
    check opts.search.caseMode == cmSensitive
    check not opts.search.fixed
    check not opts.search.crlf
    check not opts.lineNumber
    check not opts.column
    check not opts.count
    check not opts.nullTerminated

  test "search options":
    let opts = parseArgs(
      ["-F", "-i", "-n", "--column", "--null", "-c", "--crlf", "needle", "sub"]
    )
    check opts.mode == cmSearch
    check opts.search.pattern == "needle"
    check opts.search.fixed
    check opts.search.caseMode == cmInsensitive
    check opts.search.crlf
    check opts.lineNumber
    check opts.column
    check opts.count
    check opts.nullTerminated
    check opts.root == "sub"
    check opts.rootGiven

  test "case modes and long forms":
    check parseArgs(["-s", "x"]).search.caseMode == cmSensitive
    check parseArgs(["--case-sensitive", "x"]).search.caseMode == cmSensitive
    check parseArgs(["-i", "x"]).search.caseMode == cmInsensitive
    check parseArgs(["--ignore-case", "x"]).search.caseMode == cmInsensitive
    check parseArgs(["-S", "x"]).search.caseMode == cmSmart
    check parseArgs(["--smart-case", "x"]).search.caseMode == cmSmart
    check parseArgs(["--fixed-strings", "x"]).search.fixed
    check parseArgs(["--line-number", "x"]).lineNumber
    check parseArgs(["--no-line-number", "x"]).noLineNumber
    check parseArgs(["--count", "x"]).count

  test "line number flags, the last one winning":
    let defaults = parseArgs(["x"])
    check not defaults.lineNumber
    check not defaults.noLineNumber
    check parseArgs(["-n", "x"]).lineNumber
    check parseArgs(["-N", "x"]).noLineNumber
    check not parseArgs(["-n", "x"]).noLineNumber
    check not parseArgs(["-N", "x"]).lineNumber

    let off = parseArgs(["-n", "-N", "x"])
    check not off.lineNumber
    check off.noLineNumber
    let on = parseArgs(["-N", "-n", "x"])
    check on.lineNumber
    check not on.noLineNumber

  test "line numbers follow a terminal or --column unless forced":
    check lineNumbers(parseArgs(["x"]), tty = false) == false
    check lineNumbers(parseArgs(["x"]), tty = true)
    check lineNumbers(parseArgs(["-n", "x"]), tty = false)
    check lineNumbers(parseArgs(["-n", "x"]), tty = true)
    check not lineNumbers(parseArgs(["-N", "x"]), tty = false)
    check not lineNumbers(parseArgs(["-N", "x"]), tty = true)
    check lineNumbers(parseArgs(["--column", "x"]), tty = false)
    check lineNumbers(parseArgs(["--column", "x"]), tty = true)
    check not lineNumbers(parseArgs(["-N", "--column", "x"]), tty = false)
    check not lineNumbers(parseArgs(["-N", "--column", "x"]), tty = true)
    check not lineNumbers(parseArgs(["--column", "-N", "x"]), tty = true)
    check lineNumbers(parseArgs(["-N", "-n", "--column", "x"]), tty = false)
    check not lineNumbers(parseArgs(["-n", "-N", "--column", "x"]), tty = true)

  test "an empty pattern still searches":
    let opts = parseArgs([""])
    check opts.mode == cmSearch
    check opts.search.pattern.len == 0

  test "rejects a second path when searching":
    expect CliError:
      discard parseArgs(["pattern", "one", "two"])

suite "cli output":
  test "newline terminated":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outPath = fixture.path("out")
    var outFile = open(outPath, fmWrite)
    writeFiles(outFile, ["a.txt", nativePath("sub/b.txt")], false)
    outFile.close()
    check readFile(outPath) == "a.txt\n" & nativePath("sub/b.txt") & "\n"

  test "NUL terminated":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outPath = fixture.path("out")
    var outFile = open(outPath, fmWrite)
    writeFiles(outFile, ["a.txt", "b.txt"], true)
    outFile.close()
    check readFile(outPath) == "a.txt\0b.txt\0"

  test "hit lines":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outPath = fixture.path("out")
    let hits = @[
      FileHits(
        path: "a.txt", lines: @[LineHit(line: 2, column: 3, text: "abc")], count: 1
      )
    ]
    var format =
      HitFormat(showPath: true, prefix: "r" & DirSep, lineNumber: true, column: true)
    var outFile = open(outPath, fmWrite)
    writeHits(outFile, hits, format)
    outFile.close()
    check readFile(outPath) == "r" & DirSep & "a.txt:2:4:abc\n"

    format.nullTerminated = true
    outFile = open(outPath, fmWrite)
    writeHits(outFile, hits, format)
    outFile.close()
    check readFile(outPath) == "r" & DirSep & "a.txt\0" & "2:4:abc\n"

    format.lineNumber = false
    format.column = false
    outFile = open(outPath, fmWrite)
    writeHits(outFile, hits, format)
    outFile.close()
    check readFile(outPath) == "r" & DirSep & "a.txt\0" & "abc\n"

    format.column = true
    format.nullTerminated = false
    outFile = open(outPath, fmWrite)
    writeHits(outFile, hits, format)
    outFile.close()
    check readFile(outPath) == "r" & DirSep & "a.txt:4:abc\n"

  test "hit lines without a path":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outPath = fixture.path("out")
    var outFile = open(outPath, fmWrite)
    writeHits(
      outFile,
      [
        FileHits(
          path: "a.txt", lines: @[LineHit(line: 2, column: 3, text: "abc")], count: 1
        )
      ],
      HitFormat(lineNumber: true, column: true),
    )
    outFile.close()
    check readFile(outPath) == "2:4:abc\n"

  test "a binary stop after the lines":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outPath = fixture.path("out")
    let hits = @[
      FileHits(path: "a.txt", lines: @[LineHit(line: 2, text: "abc")], count: 1),
      FileHits(path: "a.txt", binaryStop: true, nulOffset: 70),
    ]
    var outFile = open(outPath, fmWrite)
    writeHits(outFile, hits, HitFormat(showPath: true, prefix: "r" & DirSep))
    outFile.close()
    check readFile(outPath) ==
      "r" & DirSep & "a.txt:abc\n" & "r" & DirSep &
      "a.txt: WARNING: stopped searching binary file after match " &
      "(found \"\\0\" byte around offset 70)\n"

  test "count lines":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let outPath = fixture.path("out")
    # As in rg, a file that stopped at a NUL after its hits gets no count.
    # The groups of a file in a row add up to one count.
    let hits = @[
      FileHits(path: "a.txt", count: 2),
      FileHits(path: "c.txt", count: 3),
      FileHits(path: "c.txt", count: 4, binaryStop: true, nulOffset: 9),
      FileHits(path: "b.txt", count: 256),
      FileHits(path: "b.txt", count: 1),
    ]
    var outFile = open(outPath, fmWrite)
    writeCounts(outFile, hits, HitFormat(showPath: true, prefix: "r" & DirSep))
    outFile.close()
    check readFile(outPath) == "r" & DirSep & "a.txt:2\n" & "r" & DirSep & "b.txt:257\n"

    outFile = open(outPath, fmWrite)
    writeCounts(outFile, hits, HitFormat())
    outFile.close()
    check readFile(outPath) == "2\n257\n"

suite "cli main":
  test "help":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let res = capture(fixture, ["--help"])
    check res.code == QuitSuccess
    check "Usage: sb" in res.output
    check "--files" in res.output
    check res.error.len == 0

  test "version":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let res = capture(fixture, ["--version"])
    check res.code == QuitSuccess
    check res.output == "shirabe " & shirabeVersion & "\n"

  test "the version is the package's":
    const nimble = staticRead("../shirabe.nimble")
    var version = ""
    for line in nimble.splitLines:
      if line.startsWith("version"):
        version = line.split('"')[1]
    check version.len > 0
    check shirabeVersion == version

  test "exit codes are rg's":
    check QuitSuccess == 0
    check exitNoFiles == 1
    check exitError == 2
    check exitUsage == 2

  test "help and version exit 0 whatever the arguments":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let help = capture(fixture, ["--help", "a", "b", "c"])
    check help.code == 0
    check help.output == usageText
    check help.error.len == 0

    let filesHelp = capture(fixture, ["--files", "a", "b", "--help"])
    check filesHelp.code == 0
    check filesHelp.output == usageText

    let version = capture(fixture, ["--version", "a", "b", "c"])
    check version.code == 0
    check version.output == "shirabe " & shirabeVersion & "\n"

    let bogus = capture(fixture, ["--help", "--bogus"])
    check bogus.code == 2
    check bogus.output.len == 0

  test "usage error":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let res = capture(fixture, ["--bogus"])
    check res.code == exitUsage
    check "unknown option" in res.error
    check "--help" in res.error

  test "no mode":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let res = capture(fixture, [])
    check res.code == exitUsage
    check "no mode given" in res.error

var
  savedEnv: ProcessEnvSnapshot
  envScratch: Fixture

when defined(posix):
  suite "cli special paths":
    test "a FIFO or a device as PATH is taken as a file":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let fifo = fixture.fifo("pipe")
      let listed = capture(fixture, ["--files", fifo])
      check listed.code == 0
      check listed.output == fifo & "\n"
      check listed.error.len == 0

      let device = capture(fixture, ["--files", "/dev/null"])
      check device.code == 0
      check device.output == "/dev/null\n"

      let searched = capture(fixture, ["x", "/dev/null"])
      check searched.code == 1
      check searched.output.len == 0
      check searched.error.len == 0

    test "a FIFO as PATH is read as a stream":
      # Checked with rg 16.0.0, which reads a FIFO in chunks instead of
      # mapping it, so a NUL past its first 64 KiB still ends it.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let lines = "x".repeat(99) & "\n"
      let source = fixture.file("in.dat", "hit 1\n" & lines.repeat(1000) & "\0x\nhit\n")
      let fifo = fixture.fifo("pipe")
      let writer = startProcess(
        "/bin/sh", args = ["-c", "cat \"$1\" > \"$2\"", "sh", source, fifo]
      )
      defer:
        writer.close()
      let res = capture(fixture, ["-n", "hit", fifo])
      check writer.waitForExit() == 0
      check res.code == 0
      check res.output ==
        "1:hit 1\nbinary file matches (found \"\\0\" byte around offset 100006)\n"
      check res.error.len == 0

    test "a FIFO as PATH splits its lines at each NUL":
      # Checked with rg 16.0.0.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let source = fixture.file("in.dat", "hit\0hit\n")
      let fifo = fixture.fifo("pipe")
      let writer = startProcess(
        "/bin/sh", args = ["-c", "cat \"$1\" > \"$2\"", "sh", source, fifo]
      )
      defer:
        writer.close()
      let res = capture(fixture, ["-c", "hit", fifo])
      check writer.waitForExit() == 0
      check res.output == "2\n"

    test "a FIFO's first three bytes are a read of their own":
      # Checked with rg 16.0.0, which reads three bytes of a FIFO to look for
      # a byte order mark and hands them on alone.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let source =
        fixture.file("in.dat", "x\n" & ("a".repeat(99) & "\n").repeat(50) & "\0\nx\n")
      let fifo = fixture.fifo("pipe")
      let writer = startProcess(
        "/bin/sh", args = ["-c", "cat \"$1\" > \"$2\"", "sh", source, fifo]
      )
      defer:
        writer.close()
      let res = capture(fixture, ["-n", "x", fifo])
      check writer.waitForExit() == 0
      check res.output ==
        "1:x\nbinary file matches (found \"\\0\" byte around offset 5002)\n"

    test "a UTF-16 FIFO decodes 8 KiB of raw bytes at a time":
      # Checked with rg 16.0.0: with no buffer in front of a FIFO, its reads
      # decode at most 8 KiB of raw bytes, so line 1 ends its chunk before
      # the NUL at raw byte 19810.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let text =
        "hit\n" & ("a".repeat(99) & "\n").repeat(99) & "\0\n" &
        ("a".repeat(99) & "\n").repeat(300) & "hit\n"
      var data = "\xFF\xFE"
      for c in text:
        data.add c
        data.add '\0'
      let source = fixture.file("in.dat", data)
      let fifo = fixture.fifo("pipe")
      let writer = startProcess(
        "/bin/sh", args = ["-c", "cat \"$1\" > \"$2\"", "sh", source, fifo]
      )
      defer:
        writer.close()
      let res = capture(fixture, ["-n", "hit", fifo])
      check writer.waitForExit() == 0
      check res.output ==
        "1:hit\nbinary file matches (found \"\\0\" byte around offset 9904)\n"

  suite "cli standard input":
    # Checked with rg 16.0.0.
    test "a PATH of - searches standard input":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let input = fixture.file("in.txt", "hit\nx\nhit\n")
      var inFile = open(input)
      defer:
        inFile.close()
      let res = capture(fixture, ["-n", "hit", "-"], inFile)
      check res.code == QuitSuccess
      check res.output == "1:hit\n3:hit\n"
      check res.error.len == 0

    test "no PATH searches standard input that is a file, a FIFO, or a socket":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("tree/a.txt", "tree hit\n")
      let input = fixture.file("in.txt", "hit\nx\nhit\n")
      let saved = getCurrentDir()
      setCurrentDir(fixture.path("tree"))
      defer:
        setCurrentDir(saved)
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-c", "hit"], inFile).output == "2\n"

      # A FIFO is read as standard input too.
      let fifo = fixture.fifo("pipe")
      let writer =
        startProcess("/bin/sh", args = ["-c", "printf 'hit\\n' > \"$1\"", "sh", fifo])
      defer:
        writer.close()
      var fifoInput = open(fifo)
      defer:
        fifoInput.close()
      let fifoResult = capture(fixture, ["-n", "hit"], fifoInput)
      check fifoResult.code == QuitSuccess
      check fifoResult.output == "1:hit\n"
      check fifoResult.error.len == 0
      check writer.waitForExit() == 0

      # A socket is read as standard input too.
      var pair: array[0 .. 1, cint]
      doAssert socketpair(AF_UNIX, SOCK_STREAM, 0, pair) == 0
      let payload = "hit\n"
      doAssert write(pair[1], payload.cstring, payload.len) == payload.len
      doAssert close(pair[1]) == 0
      var socketInput: File
      doAssert open(socketInput, FileHandle(pair[0]), fmRead)
      defer:
        socketInput.close()
      let socketResult = capture(fixture, ["-n", "hit"], socketInput)
      check socketResult.code == QuitSuccess
      check socketResult.output == "1:hit\n"
      check socketResult.error.len == 0

      # A device is not read: the current directory is searched.
      var device = open("/dev/null")
      defer:
        device.close()
      check capture(fixture, ["hit"], device).output == "a.txt:tree hit\n"
      check capture(fixture, ["hit"]).output == "a.txt:tree hit\n"
      # --files never reads it.
      inFile.setFilePos(0)
      check capture(fixture, ["--files"], inFile).output == "a.txt\n"

    test "standard input is binary as a file read in chunks":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let lines = "x".repeat(99) & "\n"
      let input = fixture.file("in.dat", lines.repeat(1000) & "z\0\nhit\n")
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "binary file matches (found \"\\0\" byte around offset 100001)\n"

    test "standard input splits its lines at each NUL":
      # Checked with rg 16.0.0, whose line buffer turns each NUL into a
      # newline.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let twice = fixture.file("twice.dat", "hit\0hit\n")
      let after = fixture.file("after.dat", "a\0hit\n")
      var twiceFile = open(twice)
      defer:
        twiceFile.close()
      check capture(fixture, ["-c", "hit"], twiceFile).output == "2\n"
      var afterFile = open(after)
      defer:
        afterFile.close()
      let res = capture(fixture, ["^hit"], afterFile)
      check res.code == 0
      check res.output == "binary file matches (found \"\\0\" byte around offset 1)\n"

    test "standard input ends at its first match after a NUL chunk":
      # Checked with rg 16.0.0: once a line is printed, the first match from
      # the chunk with a NUL on prints a note about the first NUL, even when
      # its own line holds none.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let lines = "x".repeat(99) & "\n"
      let input = fixture.file("in.dat", "hit 1\n" & lines.repeat(1000) & "\0x\nhit\n")
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "1:hit 1\nbinary file matches (found \"\\0\" byte around offset 100006)\n"

    test "standard input ends with a note about a NUL after its last match":
      # Checked with rg 16.0.0: a printed match and a later NUL chunk end the
      # output with a note, though no match comes after that NUL. A FIFO as
      # PATH does the same; a mapped file looks past 64 KiB only in matches.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let lines = "x".repeat(99) & "\n"
      let source = fixture.file("in.dat", "hit\n" & lines.repeat(1000) & "\0\n")
      let note =
        "1:hit\nbinary file matches (found \"\\0\" byte around offset 100004)\n"
      var inFile = open(source)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output == note

      let fifo = fixture.fifo("pipe")
      let writer = startProcess(
        "/bin/sh", args = ["-c", "cat \"$1\" > \"$2\"", "sh", source, fifo]
      )
      defer:
        writer.close()
      check capture(fixture, ["-n", "hit", fifo]).output == note
      check writer.waitForExit() == 0

      when not defined(macosx):
        check capture(fixture, ["-n", "hit", source]).output == "1:hit\n"

    test "standard input keeps the lines of its first 8 KiB before a NUL chunk":
      # Checked with rg 16.0.0, whose first read of standard input is 8 KiB:
      # the lines before 8192 print and the NUL at 9200 ends the input with a
      # note. As PATH, the same file is binary from the start.
      let fixture = newFixture()
      defer:
        fixture.remove()
      var data = ""
      var expected = ""
      for i in 0 ..< 92:
        if i mod 10 == 0:
          data.add "hit" & "a".repeat(96) & "\n"
          if data.len <= 8192:
            expected.add $(i + 1) & ":hit" & "a".repeat(96) & "\n"
        else:
          data.add "a".repeat(99) & "\n"
      let input = fixture.file("in.dat", data & "\0\nhit\n")
      let note = "binary file matches (found \"\\0\" byte around offset 9200)\n"
      var inFile = open(input)
      defer:
        inFile.close()
      let res = capture(fixture, ["-n", "hit", "-"], inFile)
      check res.code == QuitSuccess
      check res.output == expected & note
      check res.error.len == 0
      check expected.count('\n') == 9
      check capture(fixture, ["-n", "hit", input]).output == note

    test "standard input reads a long first line on into 64 KiB":
      # Checked with rg 16.0.0: the first read finds no newline in its 8 KiB,
      # so the next one asks for the rest of the 64 KiB buffer (57344 bytes).
      # The first chunk ends before the hit at 69000, which shares the NUL's
      # chunk and is not printed.
      let fixture = newFixture()
      defer:
        fixture.remove()
      var data = "a".repeat(9999) & "\n"
      while data.len < 69000:
        data.add "a".repeat(99) & "\n"
      data.add "hit" & "a".repeat(96) & "\n"
      while data.len < 74500:
        data.add "a".repeat(99) & "\n"
      let input = fixture.file("in.dat", data & "\0\nhit\n")
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "binary file matches (found \"\\0\" byte around offset 74500)\n"

    test "standard input counts the carried line against the 64 KiB buffer":
      # Checked with rg 16.0.0: the first 8 KiB end 92 bytes into a line, so
      # the second read asks for 65536 - 92 bytes and its chunk ends at
      # 73600, before the line with the NUL. A full 64 KiB read would reach
      # the NUL and hide the hit on line 700.
      let fixture = newFixture()
      defer:
        fixture.remove()
      var data = ""
      for i in 1 .. 736:
        if i == 1 or i == 700:
          data.add "hit" & "a".repeat(96) & "\n"
        else:
          data.add "a".repeat(99) & "\n"
      let input = fixture.file("in.dat", data & "a".repeat(50) & "\0\nhit\n")
      var inFile = open(input)
      defer:
        inFile.close()
      let hitLine = "hit" & "a".repeat(96) & "\n"
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "1:" & hitLine & "700:" & hitLine &
        "binary file matches (found \"\\0\" byte around offset 73650)\n"

    test "standard input's first three bytes are a read of their own":
      # Checked with rg 16.0.0: it reads three bytes to look for a byte order
      # mark and hands them on alone, so the newline among them ends the
      # first chunk and line 1 prints before the NUL's chunk.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let input =
        fixture.file("in.dat", "x\n" & ("a".repeat(99) & "\n").repeat(50) & "\0\nx\n")
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "x", "-"], inFile).output ==
        "1:x\nbinary file matches (found \"\\0\" byte around offset 5002)\n"

    test "standard input goes through an 8 KiB buffer":
      # Checked with rg 16.0.0: once the carried line passes 57344 bytes,
      # the room left asks for less than 8 KiB, so the buffer reads 8 KiB and
      # hands on only the room. The next read takes the rest of those 8 KiB
      # alone, which ends the chunk at 78001, before the NUL at 80000.
      let fixture = newFixture()
      defer:
        fixture.remove()
      var data = ""
      for stop in [9, 6000, 10000, 76999]:
        data.add "a".repeat(stop - data.len) & "\n"
      data.add "hit\n"
      data.add "a".repeat(78000 - data.len) & "\n"
      data.add "a".repeat(80000 - data.len) & "\0\nhit\n"
      let input = fixture.file("in.dat", data)
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "5:hit\nbinary file matches (found \"\\0\" byte around offset 80000)\n"

    test "UTF-16 standard input prints the hits of reads before the NUL's":
      # Checked with rg 16.0.0: the NUL sits at raw byte 66002, and every
      # hit in the reads before it prints.
      let fixture = newFixture()
      defer:
        fixture.remove()
      var text = ""
      var expected = ""
      for i in 0 ..< 330:
        let line = (if i mod 30 == 0: "hit" else: "aaa") & "a".repeat(96)
        text.add line & "\n"
        if i mod 30 == 0:
          expected.add $(i + 1) & ":" & line & "\n"
      text.add "\0\nhit\n"
      var data = "\xFF\xFE"
      for c in text:
        data.add c
        data.add '\0'
      let input = fixture.file("in.dat", data)
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        expected & "binary file matches (found \"\\0\" byte around offset 33000)\n"

    test "UTF-16 standard input ends its first chunk at the 8 KiB buffer":
      # Checked with rg 16.0.0: the NUL sits at raw byte 19810, past the
      # 8 KiB buffer, so the hit in the buffer prints before the note.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let text =
        "hit\n" & ("a".repeat(99) & "\n").repeat(99) & "\0\n" &
        ("a".repeat(99) & "\n").repeat(300) & "hit\n"
      var data = "\xFF\xFE"
      for c in text:
        data.add c
        data.add '\0'
      let input = fixture.file("in.dat", data)
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "1:hit\nbinary file matches (found \"\\0\" byte around offset 9904)\n"

    test "UTF-16 standard input decodes 8 KiB of raw bytes at a time":
      # Checked with rg 16.0.0: after the 8 KiB buffer, each read decodes at
      # most 8 KiB of raw bytes, so the hit at raw byte 10002 ends its chunk
      # before the NUL at 30010. A 64 KiB read would reach the NUL and hide it.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let pad = "a".repeat(99) & "\n"
      let text = pad.repeat(50) & "hit\n" & pad.repeat(100) & "\0\n" & "hit\n"
      var data = "\xFF\xFE"
      for c in text:
        data.add c
        data.add '\0'
      let input = fixture.file("in.dat", data)
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "hit", "-"], inFile).output ==
        "51:hit\nbinary file matches (found \"\\0\" byte around offset 15004)\n"

    test "UTF-16 standard input drops a second byte order mark":
      # Checked with rg 16.0.0.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let input = fixture.file("in.dat", "\xFF\xFE\xFF\xFEh\0i\0t\0\n\0")
      var inFile = open(input)
      defer:
        inFile.close()
      check capture(fixture, ["-n", "^hit", "-"], inFile).output == "1:hit\n"

    test "without standard input - is a path":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let res = capture(fixture, ["hit", "-"])
      check res.code == exitError
      check res.error == "sb: -: No such file or directory\n"

  proc setvbuf(
    f: File, buf: pointer, mode: cint, size: csize_t
  ): cint {.importc, header: "<stdio.h>".}

  var IONBF {.importc: "_IONBF", header: "<stdio.h>".}: cint

  proc closedPipe(buffered = true): File =
    ## A pipe whose reading end is closed, so writing to it fails with EPIPE.
    ## Without `buffered` every write fails at once, as on the real stderr.
    var fds: array[2, cint]
    doAssert pipe(fds) == 0
    doAssert close(fds[0]) == 0
    doAssert open(result, FileHandle(fds[1]), fmWrite)
    if not buffered:
      doAssert setvbuf(result, nil, IONBF, 0) == 0

  proc deniedTree(fixture: Fixture, lines: int): string =
    ## A tree whose unreadable file is searched before the one that matches
    ## `lines` times, under `--sort path`.
    discard fixture.file("tree/a_denied.txt", "x\n")
    discard fixture.file("tree/z.txt", "x line\n".repeat(lines))
    let denied = fixture.path("tree/a_denied.txt")
    doAssert chmod(denied.cstring, Mode(0o000)) == 0
    fixture.path("tree")

  suite "cli closed pipes":
    test "a closed pipe ends quietly with 0":
      let output = newFixture()
      defer:
        output.remove()
      let errPath = output.path("stderr.txt")
      var outFile = closedPipe()
      var errFile = open(errPath, fmWrite)
      var code: int
      try:
        code = runMain(["--version"], outFile, errFile)
      finally:
        outFile.close()
        errFile.close()
      check code == 0
      check readFile(errPath) == ""

    test "a closed pipe keeps the exit code of diagnostics":
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        # 3 lines fail at the last flush, 100000 while the run writes.
        for lines in [3, 100_000]:
          let fixture = newFixture()
          defer:
            discard chmod(fixture.path("tree/a_denied.txt").cstring, Mode(0o644))
            fixture.remove()
          let root = deniedTree(fixture, lines)
          let errPath = fixture.path("stderr.txt")
          var outFile = closedPipe()
          var errFile = open(errPath, fmWrite)
          var code: int
          try:
            code = runMain(["--sort", "path", "x", root], outFile, errFile)
          finally:
            outFile.close()
            errFile.close()
          check code == 2
          let error = readFile(errPath)
          check "unable to read 'a_denied.txt'" in error
          check "write error" notin error

    test "a closed standard error keeps a usage error":
      let output = newFixture()
      defer:
        output.remove()
      var outFile = open(output.path("stdout.txt"), fmWrite)
      var errFile = closedPipe(buffered = false)
      var code: int
      try:
        code = runMain(["--bogus"], outFile, errFile)
      finally:
        outFile.close()
        errFile.close()
      check code == 2

when defined(linux):
  suite "cli write errors":
    test "a full disk is reported and exits 2":
      let output = newFixture()
      defer:
        output.remove()
      let errPath = output.path("stderr.txt")
      var outFile = open("/dev/full", fmWrite)
      var errFile = open(errPath, fmWrite)
      var code: int
      try:
        code = runMain(["--version"], outFile, errFile)
      finally:
        outFile.close()
        errFile.close()
      check code == exitError
      check readFile(errPath) == "sb: write error: " & "No space left on device\n"

    test "a full disk while the run writes is reported once and exits 2":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("tree/z.txt", "x line\n".repeat(100_000))
      let errPath = fixture.path("stderr.txt")
      var outFile = open("/dev/full", fmWrite)
      var errFile = open(errPath, fmWrite)
      var code: int
      try:
        code = runMain(["--sort", "path", "x", fixture.path("tree")], outFile, errFile)
      finally:
        outFile.close()
        errFile.close()
      check code == 2
      check readFile(errPath) == "sb: write error: " & "No space left on device\n"

    test "cliMain raises on an error in the last buffer":
      # `--version` fits in the buffer, so only the flush at the end writes.
      let output = newFixture()
      defer:
        output.remove()
      var outFile = open("/dev/full", fmWrite)
      var errFile = open(output.path("stderr.txt"), fmWrite)
      try:
        expect IOError:
          discard cliMain(["--version"], outFile, errFile)
      finally:
        outFile.close()
        errFile.close()

suite "cli files":
  setup:
    savedEnv = saveProcessEnv()
    envScratch = newFixture("shirabe-cli-env-")
    isolateProcessEnv(envScratch)
  teardown:
    restoreProcessEnv(savedEnv)
    envScratch.remove()

  test "lists a tree":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt")
    discard tree.file("sub/b.txt")
    discard tree.file(".hidden")

    let res = capture(output, ["--files", "--sort", "path", tree.root])
    check res.code == QuitSuccess
    let prefix = rootPrefix(tree.root)
    check res.output == prefix & "a.txt\n" & prefix & nativePath("sub/b.txt") & "\n"
    check res.error.len == 0

  test "paths past 64 KiB in one batch come out whole and in order":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    var expected: string
    let prefix = rootPrefix(tree.root)
    for i in 1 .. 1500:
      let name = align($i, 4, '0') & repeat('n', 60) & ".txt"
      discard tree.file(name)
      expected.add prefix & name & "\n"

    let res = capture(output, ["--files", "--sort", "path", tree.root])
    check res.code == QuitSuccess
    check expected.len > 64 * 1024
    check res.output == expected
    check res.error.len == 0

  test "paths carry the root only when one is given":
    # rg prints paths relative to the working directory without a PATH, and
    # prefixes the PATH as typed otherwise.
    check rootPrefix("t") == "t" & DirSep
    check rootPrefix("t" & DirSep) == "t" & DirSep
    check rootPrefix("t" & DirSep & DirSep) == "t" & DirSep & DirSep
    check rootPrefix(".") == "." & DirSep

    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt")
    discard tree.file("sub/b.txt")

    let saved = getCurrentDir()
    setCurrentDir(tree.root)
    defer:
      setCurrentDir(saved)
    check capture(output, ["--files", "--sort", "path"]).output ==
      "a.txt\n" & nativePath("sub/b.txt") & "\n"
    check capture(output, ["--files", "--sort", "path", "."]).output ==
      nativePath("./a.txt") & "\n" & nativePath("./sub/b.txt") & "\n"

  test "-j lists the same paths on several threads":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    for i in 0 ..< 200:
      discard tree.file("d" & $(i mod 5) & "/f" & $i & ".txt")
    discard tree.file(".gitignore", "*.log\n")
    discard tree.file("drop.log")

    let single = capture(output, ["--files", "--sort", "path", tree.root])
    let many = capture(output, ["--files", "-j", "4", tree.root])
    check single.code == QuitSuccess
    check many.code == QuitSuccess
    var lines = many.output.splitLines()
    check lines[^1] == ""
    lines.setLen(lines.len - 1)
    check lines.sorted() == single.output.splitLines()[0 .. ^2]

  test "honors ignore files unless disabled":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.gitDir()
    discard tree.file(".gitignore", "drop.txt\n")
    discard tree.file("drop.txt")
    discard tree.file("keep.txt")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--files", "--sort", "path", tree.root]).output ==
      prefix & "keep.txt\n"
    check capture(output, ["--files", "--sort", "path", "--no-ignore", tree.root]).output ==
      prefix & "drop.txt\n" & prefix & "keep.txt\n"

  test "honors a named ignore file, and warns of one it cannot read":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.gitDir()
    discard tree.file(".gitignore", "!keep.log\n")
    discard tree.file("a.log")
    discard tree.file("keep.log")
    discard tree.file("b.txt")
    let named = output.file("named-ignore", "*.log\n")

    let prefix = rootPrefix(tree.root)
    var res =
      capture(output, ["--files", "--sort", "path", "--ignore-file", named, tree.root])
    check res.code == QuitSuccess
    check res.output == prefix & "b.txt\n" & prefix & "keep.log\n"
    check res.error == ""
    # --no-ignore leaves the named file in effect, as in rg.
    res = capture(
      output,
      ["--files", "--sort", "path", "--no-ignore", "--ignore-file", named, tree.root],
    )
    check res.output == prefix & "b.txt\n"

    let missing = output.path("missing-ignore")
    res = capture(
      output, ["--files", "--sort", "path", "--ignore-file", missing, tree.root]
    )
    check res.code == QuitSuccess
    check res.output == prefix & "a.log\n" & prefix & "b.txt\n" & prefix & "keep.log\n"
    check "warning: unable to read '" & missing & "'" in res.error

  test "an ignore file over 8 MiB is a warning, not a failure":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.gitDir()
    discard tree.file("a.log")
    discard tree.file("b.txt")
    writeFile(tree.path(".gitignore"), "*.log\n" & "#".repeat(8 * 1024 * 1024))

    let prefix = rootPrefix(tree.root)
    let res = capture(output, ["--files", "--sort", "path", tree.root])
    check res.code == QuitSuccess
    check res.output == prefix & "a.log\n" & prefix & "b.txt\n"
    check "warning: ignore file too large" in res.error

  test "hidden and NUL options":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file(".hidden")
    discard tree.file("visible.txt")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--files", "--sort", "path", tree.root]).output ==
      prefix & "visible.txt\n"
    check capture(output, ["--files", "--sort", "path", "-.", tree.root]).output ==
      prefix & ".hidden\n" & prefix & "visible.txt\n"
    check capture(output, ["--files", "--sort", "path", "--null", tree.root]).output ==
      prefix & "visible.txt\0"

  test "a file path is listed as given":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let file = tree.file("a.txt")
    let res = capture(output, ["--files", file])
    check res.code == QuitSuccess
    check res.output == file & "\n"

  test "a missing path is an error":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let missing = tree.path("nope")
    let res = capture(output, ["--files", missing])
    check res.code == exitError
    check res.output.len == 0
    let prefix = "sb: " & missing & ": "
    check res.error.startsWith(prefix)
    when defined(windows):
      # FormatMessageW localizes its text; only require a message.
      check res.error.len > prefix.len
    else:
      check "No such file or directory" in res.error

  test "an empty directory lists nothing and exits 1":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.dir("empty")

    let res = capture(output, ["--files", "--sort", "path", tree.path("empty")])
    check res.code == exitNoFiles
    check res.output.len == 0
    check res.error.len == 0

  test "a broken global git config is a warning, not a failure":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let env = newFixture("shirabe-cli-env-")
    defer:
      env.remove()
    discard tree.file("a.txt")
    discard env.file("xdg/git/config", "bad line without section\n")

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    let res = capture(output, ["--files", "--sort", "path", tree.root])
    check res.code == QuitSuccess
    check res.output == rootPrefix(tree.root) & "a.txt\n"
    check "bad config line" in res.error

  when defined(posix):
    test "an unreadable global ignore file is a warning, not a failure":
      let tree = newFixture()
      defer:
        tree.remove()
      let output = newFixture()
      defer:
        output.remove()
      let env = newFixture("shirabe-cli-env-")
      defer:
        env.remove()
      discard tree.gitDir()
      discard tree.file("a.txt")
      let ignores = env.file("xdg/git/ignore", "*.txt\n")
      doAssert chmod(ignores.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(ignores.cstring, Mode(0o644))

      putEnv("HOME", env.path("home"))
      putEnv("XDG_CONFIG_HOME", env.path("xdg"))
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        let res = capture(output, ["--files", "--sort", "path", tree.root])
        check res.code == QuitSuccess
        check res.output == rootPrefix(tree.root) & "a.txt\n"
        check "warning: unable to read" in res.error
        check ignores in res.error

  when defined(posix):
    test "an unreadable directory is an error":
      let tree = newFixture()
      defer:
        tree.remove()
      let output = newFixture()
      defer:
        output.remove()
      discard tree.file("a.txt")
      discard tree.file("denied/b.txt")
      let denied = tree.path("denied")
      doAssert chmod(denied.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(denied.cstring, Mode(0o755))
      if geteuid() == 0:
        skip() # root can read the directory anyway
      else:
        let res = capture(output, ["--files", "--sort", "path", tree.root])
        check res.code == exitError
        check res.output == rootPrefix(tree.root) & "a.txt\n"
        check "unable to read" in res.error
        check denied in res.error

suite "cli search":
  setup:
    savedEnv = saveProcessEnv()
    envScratch = newFixture("shirabe-cli-env-")
    isolateProcessEnv(envScratch)
  teardown:
    restoreProcessEnv(savedEnv)
    envScratch.remove()

  test "prints matching lines in walk order":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt", "alpha beta\nzero\nbeta beta\n")
    discard tree.file("sub/b.txt", "beta\n")
    discard tree.file(".hidden", "beta\n")

    let prefix = rootPrefix(tree.root)
    let res = capture(output, ["--sort", "path", "-n", "--column", "beta", tree.root])
    check res.code == QuitSuccess
    check res.output ==
      prefix & "a.txt:1:7:alpha beta\n" & prefix & "a.txt:3:1:beta beta\n" & prefix &
      nativePath("sub/b.txt") & ":1:1:beta\n"
    check res.error.len == 0

    check capture(output, ["--sort", "path", "beta", tree.root]).output ==
      prefix & "a.txt:alpha beta\n" & prefix & "a.txt:beta beta\n" & prefix &
      nativePath("sub/b.txt") & ":beta\n"

  test "--column implies the line number":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt", "zero\nbeta\n")

    check capture(output, ["--sort", "path", "--column", "beta", tree.root]).output ==
      rootPrefix(tree.root) & "a.txt:2:1:beta\n"

  test "-N turns the implied line number off":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt", "alpha beta\n")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "-N", "--column", "beta", tree.root]).output ==
      prefix & "a.txt:7:alpha beta\n"
    check capture(output, ["--sort", "path", "--column", "-N", "beta", tree.root]).output ==
      prefix & "a.txt:7:alpha beta\n"
    check capture(output, ["--sort", "path", "-n", "-N", "--column", "beta", tree.root]).output ==
      prefix & "a.txt:7:alpha beta\n"
    check capture(output, ["--sort", "path", "-N", "-n", "--column", "beta", tree.root]).output ==
      prefix & "a.txt:1:7:alpha beta\n"

  test "--null terminates the path":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt", "alpha beta\n")

    check capture(
      output, ["--sort", "path", "--null", "-n", "--column", "beta", tree.root]
    ).output == rootPrefix(tree.root) & "a.txt\0" & "1:7:alpha beta\n"

  test "-c counts per file":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt", "beta\nbeta\n")
    discard tree.file("sub/b.txt", "beta\n")
    discard tree.file("sub/none.txt", "alpha\n")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "-c", "beta", tree.root]).output ==
      prefix & "a.txt:2\n" & prefix & nativePath("sub/b.txt") & ":1\n"

  test "-c keeps one count when a file's hits span takes":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    var content = ""
    for i in 0 ..< 5000:
      content.add "beta\n"
    discard tree.file("many.txt", content)
    discard tree.file("sub/one.txt", "beta\n")

    # The worker hands the 5000 hits of many.txt over in batches of 256, and
    # the CLI's take ends before the last of them, so the count is stitched
    # together across two takes.
    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "-c", "beta", tree.root]).output ==
      prefix & "many.txt:5000\n" & prefix & nativePath("sub/one.txt") & ":1\n"

  test "-F treats the pattern literally":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("dots.txt", "x.y\nxy\n")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "-n", "--column", "-F", ".", tree.root]).output ==
      prefix & "dots.txt:1:2:x.y\n"
    check capture(output, ["--sort", "path", "-n", "--column", ".", tree.root]).output ==
      prefix & "dots.txt:1:1:x.y\n" & prefix & "dots.txt:2:1:xy\n"

  test "case options":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("alpha.txt", "Alpha\n")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "alpha", tree.root]).code == exitNoFiles
    check capture(output, ["--sort", "path", "-i", "alpha", tree.root]).output ==
      prefix & "alpha.txt:Alpha\n"
    check capture(output, ["--sort", "path", "-S", "alpha", tree.root]).output ==
      prefix & "alpha.txt:Alpha\n"
    check capture(output, ["--sort", "path", "-S", "Alpha", tree.root]).output ==
      prefix & "alpha.txt:Alpha\n"
    check capture(output, ["--sort", "path", "-s", "ALPHA", tree.root]).code ==
      exitNoFiles

  test "-j searches on several threads and finds the same lines":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    var expected: seq[string]
    let prefix = rootPrefix(tree.root)
    for i in 0 ..< 200:
      let rel = "d" & $(i mod 4) & "/f" & $i & ".txt"
      discard tree.file(rel, "beta " & $i & "\nzero\nbeta\n")
      expected.add prefix & nativePath(rel) & ":1:beta " & $i
      expected.add prefix & nativePath(rel) & ":3:beta"

    let res = capture(output, ["-j", "4", "-n", "beta", tree.root])
    check res.code == QuitSuccess
    check res.error.len == 0
    var lines = res.output.splitLines()
    check lines[^1] == ""
    lines.setLen(lines.len - 1)
    check lines.sorted() == expected.sorted()

  test "--crlf makes the dollar match before the carriage return":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("crlf.txt", "foo\r\nbar\r\n")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "foo$", tree.root]).code == exitNoFiles
    check capture(output, ["--sort", "path", "--crlf", "foo$", tree.root]).output ==
      prefix & "crlf.txt:foo\r\n"

  test "prints a CRLF line as rg does without --crlf":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("crlf.txt", "foo\r\nbar\r\n")

    # Without --crlf the `\r` is a byte of the line, so it is printed before
    # the newline, byte for byte as rg prints it. Under --crlf it is not part
    # of the line and rg still prints it.
    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "foo", tree.root]).output ==
      prefix & "crlf.txt:foo\r\n"
    check capture(output, ["--sort", "path", "--crlf", "foo", tree.root]).output ==
      prefix & "crlf.txt:foo\r\n"

  test "--crlf ends a count with \\r\\n":
    # Checked with rg 16.0.0, for one file, a directory and standard input.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let file = tree.file("a.txt", "hit\nhit\n")

    check capture(output, ["--crlf", "-c", "hit", file]).output == "2\r\n"
    check capture(output, ["--crlf", "-c", "hit", tree.root]).output ==
      rootPrefix(tree.root) & "a.txt:2\r\n"
    check capture(output, ["--crlf", "-c", "--null", "hit", tree.root]).output ==
      rootPrefix(tree.root) & "a.txt\0" & "2\r\n"
    var inFile = open(file)
    defer:
      inFile.close()
    check capture(output, ["--crlf", "-c", "hit"], inFile).output == "2\r\n"

  test "--crlf ends a line the file ended as rg does":
    # Checked with rg 16.0.0: a line without a terminator gets `\r\n`, after
    # the `\r` it may end with.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let cr = tree.file("cr.txt", "foo\r\n\r\nbaz\r")
    let bare = tree.file("bare.txt", "foo")

    check capture(output, ["-n", "--column", "--crlf", "o$", cr]).output == "1:3:foo\r\n"
    check capture(output, ["-n", "--crlf", "^$", cr]).output == "2:\r\n"
    check capture(output, ["--crlf", "baz", cr]).output == "baz\r\r\n"
    check capture(output, ["baz", cr]).output == "baz\r\n"
    check capture(output, ["--crlf", "foo", bare]).output == "foo\r\n"
    check capture(output, ["foo", bare]).output == "foo\n"

  test "honors ignore rules and hidden entries":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.gitDir()
    discard tree.file(".gitignore", "drop.txt\n")
    discard tree.file("drop.txt", "beta\n")
    discard tree.file("keep.txt", "beta\n")
    discard tree.file(".hidden", "beta\n")

    let prefix = rootPrefix(tree.root)
    check capture(output, ["--sort", "path", "beta", tree.root]).output ==
      prefix & "keep.txt:beta\n"
    check capture(output, ["--sort", "path", "-.", "--no-ignore", "beta", tree.root]).output ==
      prefix & ".hidden:beta\n" & prefix & "drop.txt:beta\n" & prefix & "keep.txt:beta\n"

  test "a file path is searched without its name":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let file = tree.file("a.txt", "alpha beta\nzero\n")

    let res = capture(output, ["-n", "--column", "beta", file])
    check res.code == QuitSuccess
    check res.output == "1:7:alpha beta\n"
    check capture(output, ["-c", "beta", file]).output == "1\n"

  test "a long line is printed whole":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let line = repeat('x', 5000) & "beta" & repeat('y', 5000)
    let file = tree.file("long.txt", line & "\n")

    let res = capture(output, ["--column", "beta", file])
    check res.code == QuitSuccess
    check res.output == "1:5001:" & line & "\n"

  test "a line of 64 KiB or more keeps its path, number and terminator":
    # Such a line is written past the output buffer, between its start and
    # its terminator.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let line = repeat('x', 50_000) & "beta" & repeat('y', 50_000)
    discard tree.file("a.txt", "beta\n")
    discard tree.file("b.txt", "zero\n" & line & "\nbeta end\n")
    discard tree.file("c.txt", "beta\n")

    let prefix = rootPrefix(tree.root)
    let res = capture(output, ["--sort", "path", "-n", "beta", tree.root])
    check res.code == QuitSuccess
    check res.output ==
      prefix & "a.txt:1:beta\n" & prefix & "b.txt:2:" & line & "\n" & prefix &
      "b.txt:3:beta end\n" & prefix & "c.txt:1:beta\n"
    check res.error.len == 0

  test "lines past 64 KiB in one batch come out whole and in order":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    var content, expected: string
    let prefix = rootPrefix(tree.root)
    for i in 1 .. 3000:
      let line = "beta " & $i & " " & repeat('z', 40)
      content.add line & "\n"
      expected.add prefix & "many.txt:" & $i & ":" & line & "\n"
    discard tree.file("many.txt", content)

    let res = capture(output, ["-n", "beta", tree.root])
    check res.code == QuitSuccess
    check expected.len > 2 * 64 * 1024
    check res.output == expected
    check res.error.len == 0

  test "a line over the read limit is an error and the rest is searched":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("huge.txt", "beta\n" & "a".repeat(16 * 1024 * 1024) & "beta\n")
    discard tree.file("ok.txt", "beta\n")

    let prefix = rootPrefix(tree.root)
    let res = capture(output, ["--sort", "path", "beta", tree.root])
    check res.code == exitError
    check res.output == prefix & "huge.txt:beta\n" & prefix & "ok.txt:beta\n"
    check "line too long" in res.error
    check "huge.txt" in res.error

  test "a binary file given as PATH reports the match":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let after = tree.file("after.dat", "aaa\0hhhit\n")
    let before = tree.file("before.dat", "hit\n\0x\n")

    let res = capture(output, ["hit", after])
    check res.code == QuitSuccess
    check res.output == "binary file matches (found \"\\0\" byte around offset 3)\n"
    check res.error.len == 0

    let leading = capture(output, ["-n", "hit", before])
    check leading.code == QuitSuccess
    check leading.output == "binary file matches (found \"\\0\" byte around offset 4)\n"

    let counted = capture(output, ["-c", "hit", before])
    check counted.code == QuitSuccess
    check counted.output == "1\n"

    let none = tree.file("none.dat", "aaa\0zzz\n")
    let missing = capture(output, ["hit", none])
    check missing.code == exitNoFiles
    check missing.output.len == 0
    check missing.error.len == 0

  test "a file PATH that printed a line before its NUL goes on printing":
    # The NUL is past the first chunk. Checked with rg 16.0.0.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let filler = "a".repeat(70_000)
    let before = tree.file("before.dat", "hit\n" & filler & "\n\0zzz\n")
    let both = tree.file("both.dat", "hit\n" & filler & "\n\0\nhit\n")
    let after = tree.file("after.dat", "zzz\n" & filler & "\n\0hhhit\n")

    let res = capture(output, ["-n", "hit", before])
    check res.code == 0
    when defined(macosx):
      # Read in chunks, it still ends with a note about the NUL after its
      # last match, as rg 16.0.0 --no-mmap does.
      check res.output ==
        "1:hit\nbinary file matches (found \"\\0\" byte around offset 70005)\n"
    else:
      check res.output == "1:hit\n"

    let bothRes = capture(output, ["-n", "hit", both])
    check bothRes.code == 0
    when defined(macosx):
      # rg maps no file on macOS, so it reads this one in chunks and ends
      # at its first match from the NUL chunk on.
      check bothRes.output ==
        "1:hit\nbinary file matches (found \"\\0\" byte around offset 70005)\n"
    else:
      check bothRes.output == "1:hit\n4:hit\n"

    let afterRes = capture(output, ["-n", "hit", after])
    check afterRes.code == 0
    check afterRes.output ==
      "binary file matches (found \"\\0\" byte around offset 70005)\n"

    check capture(output, ["-c", "hit", both]).output == "2\n"
    check capture(output, ["-c", "hit", after]).output == "1\n"

  test "a regular file PATH is binary from the start only for a NUL in its first 64 KiB":
    # Checked with rg 16.0.0, which maps such a file into memory and looks
    # for a NUL only in its first 64 KiB.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let long = "a".repeat(70_000)
    let grown = tree.file("grown.dat", long & "\nhit\nz\0\nhit\n")
    let lines = "x".repeat(99) & "\n"
    let later = tree.file("later.dat", lines.repeat(1000) & "z\0\nhit\n")
    let edge = tree.file("edge.dat", "y".repeat(65_535) & "\n\0\nhit\n")
    let early = tree.file("early.dat", "y".repeat(65_534) & "\n\0\nhit\n")
    let bom = tree.file("bom.dat", "\xEF\xBB\xBF" & lines.repeat(1000) & "z\0\nhit\n")

    when defined(macosx):
      # rg maps no file on macOS, so it reads these in chunks too.
      check capture(output, ["-n", "hit", grown]).output ==
        "binary file matches (found \"\\0\" byte around offset 70006)\n"
      check capture(output, ["-n", "hit", later]).output ==
        "binary file matches (found \"\\0\" byte around offset 100001)\n"
    else:
      check capture(output, ["-n", "hit", grown]).output == "2:hit\n4:hit\n"
      check capture(output, ["-n", "hit", later]).output == "1002:hit\n"
      check capture(output, ["-n", "hit", edge]).output == "3:hit\n"
    check capture(output, ["-n", "hit", early]).output ==
      "binary file matches (found \"\\0\" byte around offset 65535)\n"
    # rg reads a file with a byte order mark in chunks instead.
    check capture(output, ["-n", "hit", bom]).output ==
      "binary file matches (found \"\\0\" byte around offset 100001)\n"

  test "a file PATH stops printing at a matching line that holds a NUL":
    # Checked with rg 16.0.0: the note names the NUL of that line.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let filler = "a".repeat(70_000)
    let inLine = tree.file("inline.dat", "hit\n" & filler & "\nxx\0hit\0hit\nzz hit\n")
    let later =
      tree.file("later.dat", "hit\n" & filler & "\n\0\nzz hit\nq\0hit\nlast hit\n")

    let res = capture(output, ["-n", "hit", inLine])
    check res.code == 0
    check res.output ==
      "1:hit\nbinary file matches (found \"\\0\" byte around offset 70007)\n"

    let laterRes = capture(output, ["-n", "hit", later])
    check laterRes.code == 0
    when defined(macosx):
      # rg reads the file in chunks on macOS, so the first match after the
      # first NUL ends it with a note about that NUL.
      check laterRes.output ==
        "1:hit\nbinary file matches (found \"\\0\" byte around offset 70005)\n"
    else:
      check laterRes.output ==
        "1:hit\n4:zz hit\nbinary file matches (found \"\\0\" byte around offset 70015)\n"

    when defined(macosx):
      # Read in chunks, each NUL ends a line, as with rg 16.0.0 --no-mmap.
      check capture(output, ["-c", "hit", inLine]).output == "4\n"
    else:
      check capture(output, ["-c", "hit", inLine]).output == "3\n"

  test "a file PATH read in chunks splits its lines at each NUL":
    # Checked with rg 16.0.0: its line buffer turns each NUL into a newline,
    # but a file it maps into memory keeps them.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let plain = tree.file("plain.dat", "hit\0hit\n")
    let bom = tree.file("bom.dat", "\xEF\xBB\xBFhit\0hit\n")

    check capture(output, ["-c", "hit", bom]).output == "2\n"
    when defined(macosx):
      check capture(output, ["-c", "hit", plain]).output == "2\n"
    else:
      check capture(output, ["-c", "hit", plain]).output == "1\n"

  test "a walked file with a NUL past its first chunk keeps its hits and warns":
    # Checked with rg 16.0.0: the warning goes to standard output after the
    # file's hits, keeps a colon under --null, and -c drops the file.
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("late.dat", "hit\n" & "a".repeat(70_000) & "\n\0\nhit\n")
    discard tree.file("plain.txt", "hit\n")

    let prefix = rootPrefix(tree.root)
    let warning =
      "late.dat: WARNING: stopped searching binary file after match " &
      "(found \"\\0\" byte around offset 70005)\n"
    let res = capture(output, ["--sort", "path", "-n", "hit", tree.root])
    check res.code == QuitSuccess
    check res.output ==
      prefix & "late.dat:1:hit\n" & prefix & warning & prefix & "plain.txt:1:hit\n"
    check res.error.len == 0

    check capture(output, ["--sort", "path", "--null", "hit", tree.root]).output ==
      prefix & "late.dat\0hit\n" & prefix & warning & prefix & "plain.txt\0hit\n"

    let counted = capture(output, ["--sort", "path", "-c", "hit", tree.root])
    check counted.code == QuitSuccess
    check counted.output == prefix & "plain.txt:1\n"

    removeFile(tree.path("plain.txt"))
    for threads in ["1", "4"]:
      let alone = capture(output, ["-j", threads, "-c", "hit", tree.root])
      check alone.code == exitNoFiles
      check alone.output.len == 0
      check alone.error.len == 0

    let none = capture(output, ["zzz", tree.root])
    check none.code == exitNoFiles
    check none.error.len == 0

  test "-c on a file PATH counts hits past a flush":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let file = tree.file("many.txt", "beta\n".repeat(600))

    let res = capture(output, ["-c", "beta", file])
    check res.code == QuitSuccess
    check res.output == "600\n"
    check res.error.len == 0

  test "a bad pattern for a file PATH is an error":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let file = tree.file("a.txt", "beta\n")

    let res = capture(output, ["(", file])
    check res.code == exitError
    check res.output.len == 0
    check res.error.startsWith("sb: ")
    check res.error.len > "sb: \n".len

  test "search warnings are printed":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.gitDir()
    discard tree.file("a.txt", "beta\n")
    let env = newFixture("shirabe-cli-env-")
    defer:
      env.remove()
    discard env.file("xdg/git/config", "bad line without section\n")

    putEnv("HOME", env.path("home"))
    putEnv("XDG_CONFIG_HOME", env.path("xdg"))
    let res = capture(output, ["--sort", "path", "beta", tree.root])
    check res.code == QuitSuccess
    check res.output == rootPrefix(tree.root) & "a.txt:beta\n"
    check "warning:" in res.error
    check "bad config line" in res.error

  when defined(posix):
    test "an unreadable ignore file is a warning, not a failure":
      let tree = newFixture()
      defer:
        tree.remove()
      let output = newFixture()
      defer:
        output.remove()
      discard tree.file("a.txt", "hit\n")
      let ignores = tree.file(".ignore", "*.txt\n")
      doAssert chmod(ignores.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(ignores.cstring, Mode(0o644))
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        for args in [
          @["--files"],
          @["hit"],
          @["--sort", "path", "hit"],
          @["-j", "1", "hit"],
          @["-j", "4", "hit"],
        ]:
          let res = capture(output, args & tree.root)
          check res.code == QuitSuccess
          check res.output.startsWith(rootPrefix(tree.root) & "a.txt")
          check "warning: unable to read" in res.error
          check ignores in res.error

  test "no match exits 1":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    discard tree.file("a.txt", "alpha\n")

    let res = capture(output, ["beta", tree.root])
    check res.code == exitNoFiles
    check res.output.len == 0
    check res.error.len == 0

  test "a bad pattern is an error":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()

    let res = capture(output, ["(", tree.root])
    check res.code == exitError
    check res.output.len == 0
    check res.error.startsWith("sb: ")
    check res.error.len > "sb: \n".len

  test "a missing path is an error":
    let tree = newFixture()
    defer:
      tree.remove()
    let output = newFixture()
    defer:
      output.remove()
    let missing = tree.path("nope")

    let res = capture(output, ["beta", missing])
    check res.code == exitError
    check res.output.len == 0
    check res.error.startsWith("sb: " & missing & ": ")

  when defined(posix):
    test "an unreadable file given as PATH is an error":
      let tree = newFixture()
      defer:
        tree.remove()
      let output = newFixture()
      defer:
        output.remove()
      let file = tree.file("denied.txt", "beta\n")
      doAssert chmod(file.cstring, Mode(0o000)) == 0
      defer:
        discard chmod(file.cstring, Mode(0o644))
      if geteuid() == 0:
        skip() # root can read the file anyway
      else:
        let res = capture(output, ["beta", file])
        check res.code == exitError
        check res.output.len == 0
        check "unable to read" in res.error
        check file in res.error

when defined(posix):
  proc posix_openpt(flags: cint): cint {.importc, header: "<stdlib.h>".}
  proc grantpt(fd: cint): cint {.importc, header: "<stdlib.h>".}
  proc unlockpt(fd: cint): cint {.importc, header: "<stdlib.h>".}
  proc ptsname(fd: cint): cstring {.importc, header: "<stdlib.h>".}

  proc openPty(): tuple[master: cint, slave: string] =
    ## A pseudo-terminal: `master` reads what a File on `slave` writes.
    result.master = posix_openpt(O_RDWR or O_NOCTTY)
    doAssert result.master >= 0
    doAssert grantpt(result.master) == 0
    doAssert unlockpt(result.master) == 0
    result.slave = $ptsname(result.master)

  proc readPty(master: cint): string =
    ## What was written to the other end of `master`, with the termios `\r`
    ## terminator taken off each line. It must be read while the other end is
    ## still open: macOS drops what is unread once that end is closed.
    var buffer = newString(4096)
    var fds = [TPollfd(fd: master, events: POLLIN)]
    while poll(addr fds[0], 1, 200) > 0 and (fds[0].revents and POLLIN) != 0:
      let n = posix.read(master, addr buffer[0], buffer.len)
      if n <= 0:
        break
      result.add buffer[0 ..< n]
    result = result.replace("\r\n", "\n")

  proc ptyRun(
      fixture: Fixture, args: openArray[string], inFile: File = nil
  ): tuple[code: int, output: string] =
    ## Runs the CLI with its standard output on a pseudo-terminal.
    let errPath = fixture.path("stderr.txt")
    let (master, slave) = openPty()
    let slaveFd = posix.open(slave.cstring, O_WRONLY or O_NOCTTY)
    doAssert slaveFd >= 0
    var outFile: File
    doAssert open(outFile, FileHandle(slaveFd), fmWrite)
    var errFile = open(errPath, fmWrite)
    try:
      result.code = cliMain(args, outFile, errFile, inFile)
      result.output = readPty(master)
    finally:
      outFile.close()
      errFile.close()
      discard posix.close(master)

  suite "cli terminal":
    test "line numbers show on a terminal":
      let tree = newFixture()
      defer:
        tree.remove()
      discard tree.file("a.txt", "alpha\nbeta\n")
      let res = ptyRun(tree, ["--sort", "path", "beta", tree.root])
      check res.code == QuitSuccess
      check res.output == rootPrefix(tree.root) & "a.txt:2:beta\n"

    test "standard input on a terminal gets no line numbers":
      let tree = newFixture()
      defer:
        tree.remove()
      let input = tree.file("in.txt", "alpha\nbeta\n")
      var inFile = open(input)
      defer:
        inFile.close()
      for args in [@["beta"], @["beta", "-"]]:
        inFile.setFilePos(0)
        let res = ptyRun(tree, args, inFile)
        check res.code == QuitSuccess
        check res.output == "beta\n"
      inFile.setFilePos(0)
      check ptyRun(tree, ["-n", "beta", "-"], inFile).output == "2:beta\n"
