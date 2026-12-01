## Runs git and ripgrep in an isolated environment for oracle comparisons.

import std/[base64, json, options, os, osproc, streams, strtabs, strutils, tempfiles]

type
  CommandResult* = object
    exitCode*: int
    output*: string ## stdout only
    errorOutput*: string ## stderr only

  IsolatedEnv* = object
    root*: string
    home*: string
    xdgConfigHome*: string
    env*: StringTableRef

  OracleError* = object of CatchableError

  RgHit* = tuple[path: string, line: int, column: int]
    ## A matching line as rg reports it: the path relative to the search
    ## root with OS separators, the 1-based line and the 1-based byte column
    ## (0 when rg reports none, see `parseRgJson`).

const
  clearedKeys = ["RIPGREP_CONFIG_PATH"] ## Removed in addition to every GIT_* variable.

  ancestorMarkers = [".git", ".gitignore", ".ignore", ".rgignore"]
    ## Entries in a parent directory that rg would read from outside a
    ## fixture.

proc findTool*(name: string): string =
  findExe(name)

proc rgPath*(): string =
  findTool("rg")

proc gitPath*(): string =
  findTool("git")

proc hasRg*(): bool =
  rgPath().len > 0

proc rgAtLeast*(major, minor: int): bool =
  ## Whether the oracle rg is at least `major.minor`, read from the first
  ## line of `rg --version` ("ripgrep 15.1.0 ..."). Unknown versions count
  ## as older.
  let path = rgPath()
  if path.len == 0:
    return false
  let (output, exitCode) = execCmdEx(quoteShell(path) & " --version")
  if exitCode != 0:
    return false
  let words = output.splitLines()[0].splitWhitespace()
  if words.len < 2 or words[0] != "ripgrep":
    return false
  let parts = words[1].split('.')
  if parts.len < 2:
    return false
  try:
    let found = (parseInt(parts[0]), parseInt(parts[1]))
    found >= (major, minor)
  except ValueError:
    false

proc hasGit*(): bool =
  gitPath().len > 0

proc isClearedKey(key: string): bool =
  ## GIT_* variables such as GIT_CONFIG_PARAMETERS (set by `git -c`) or
  ## GIT_TEMPLATE_DIR leak the caller's git setup, so all of them go.
  let upper = key.toUpperAscii
  upper.startsWith("GIT_") or upper in clearedKeys

proc checkCleanAncestors*(dir: string) =
  ## rg reads ignore files from every parent directory and does not honor
  ## GIT_CEILING_DIRECTORIES. Raises OracleError if a parent of `dir`
  ## contains anything rg would pick up.
  var current = parentDir(absolutePath(dir))
  while current.len > 0:
    for marker in ancestorMarkers:
      let candidate = current / marker
      if fileExists(candidate) or dirExists(candidate) or symlinkExists(candidate):
        raise newException(
          OracleError,
          "oracle: '" & candidate & "' is above the fixture '" & dir &
            "' and would affect rg; set TMPDIR to a directory outside any " &
            "repository or ignore file scope",
        )
    let parent = parentDir(current)
    if parent == current:
      break
    current = parent

proc newIsolatedEnv*(): IsolatedEnv =
  ## Creates a temporary HOME and XDG config directory, and removes
  ## environment variables that would point the tools elsewhere.
  result.root = createTempDir("shirabe-oracle-", "")
  result.home = result.root / "home"
  result.xdgConfigHome = result.root / "xdg"
  createDir(result.home)
  createDir(result.xdgConfigHome)

  result.env =
    newStringTable(when defined(windows): modeCaseInsensitive else: modeCaseSensitive)
  for key, value in envPairs():
    if not isClearedKey(key):
      result.env[key] = value

  result.env["HOME"] = result.home
  # rg on Windows finds the home through USERPROFILE, not HOME.
  when defined(windows):
    result.env["USERPROFILE"] = result.home
  result.env["XDG_CONFIG_HOME"] = result.xdgConfigHome
  result.env["GIT_CONFIG_NOSYSTEM"] = "1"
  # rg reads the system config even under GIT_CONFIG_NOSYSTEM.
  result.env["GIT_CONFIG_SYSTEM"] = result.root / "no-system-config"
  result.env["GIT_CEILING_DIRECTORIES"] = parentDir(result.root)
  # Tests parse "bad config line" out of git's stderr, which is translated.
  result.env["LC_ALL"] = "C"

proc remove*(isolated: IsolatedEnv) =
  if isolated.root.len > 0 and dirExists(isolated.root):
    removeDir(isolated.root)

proc readToEnd(stream: Stream): string =
  ## Reads until end of file. `Stream.readAll` stops at the first read
  ## shorter than its buffer, and a Windows pipe returns one whenever the
  ## child flushes, as `git check-ignore --stdin` does after each path.
  var buffer {.noinit.}: array[4096, char]
  while true:
    let count = stream.readData(addr buffer[0], buffer.len)
    if count <= 0:
      break
    let start = result.len
    result.setLen(start + count)
    copyMem(addr result[start], addr buffer[0], count)

proc run*(
    isolated: IsolatedEnv,
    program: string,
    args: openArray[string],
    workingDir = "",
    input = none(string),
): CommandResult =
  ## Keeps stdout and stderr apart so warnings never mix into parsed
  ## output. stdout is drained first, so a child that writes more than a
  ## pipe buffer of stderr before closing stdout would block; rg and git
  ## in these tests write only short messages there (rg over a real tree
  ## gets `--no-messages`, see `rgFiles`). A given `input` is
  ## written to the child's stdin, which is then closed; keep it below a
  ## pipe buffer since stdout is drained afterwards. Without `input`, stdin
  ## stays an open pipe, so a child that reads it blocks visibly instead of
  ## seeing empty input (rg searches a closed stdin pipe when it is given no
  ## path, and would quietly report no matches).
  let child = startProcess(
    program,
    workingDir = workingDir,
    args = args,
    env = isolated.env,
    options = {poUsePath},
  )
  try:
    if input.isSome:
      child.inputStream.write(input.get)
      child.inputStream.close()
    result.output = child.outputStream.readToEnd()
    result.errorOutput = child.errorStream.readToEnd()
    result.exitCode = child.waitForExit()
  finally:
    child.close()

proc rg*(
    isolated: IsolatedEnv, workingDir: string, args: openArray[string]
): CommandResult =
  ## Raises OracleError if a parent of `workingDir` holds ignore files or a
  ## repository, since rg would read them.
  checkCleanAncestors(workingDir)
  isolated.run(rgPath(), args, workingDir)

proc git*(
    isolated: IsolatedEnv,
    workingDir: string,
    args: openArray[string],
    input = none(string),
): CommandResult =
  isolated.run(gitPath(), args, workingDir, input)

proc rgFiles*(
    isolated: IsolatedEnv,
    root: string,
    extraArgs: openArray[string] = [],
    checkAncestors = true,
    allowErrors = false,
): seq[string] =
  ## Lists files with the oracle rg. Paths are NUL separated internally.
  ## `checkAncestors` guards against ignore files the fixture did not
  ## create; turn it off when the fixture intentionally has rules above the
  ## walk root. `allowErrors` accepts exit code 2, which rg uses for
  ## unreadable directories in a real tree while still listing the rest.
  ## It also passes `--no-messages`: rg prints a line for each unreadable
  ## entry, and enough of them would fill the stderr pipe while `run` still
  ## drains stdout. rg still exits 2, and still reports a bad pattern.
  var args = @["--no-config", "--files", "--null"]
  if allowErrors:
    args.add "--no-messages"
  args.add extraArgs
  let res =
    if checkAncestors:
      isolated.rg(root, args)
    else:
      isolated.run(rgPath(), args, root)
  # rg exits 1 when it lists nothing; errors use 2 and print a message.
  if res.exitCode == 1 and res.output.len == 0 and res.errorOutput.len == 0:
    return @[]
  if res.exitCode != 0 and not (allowErrors and res.exitCode == 2):
    raise newException(
      OSError,
      "rg --files failed with exit code " & $res.exitCode & ": " & res.errorOutput,
    )
  for item in res.output.split('\0'):
    if item.len > 0:
      result.add item

proc parseRgJson*(output: string): seq[RgHit] =
  ## Reads the `match` messages of `rg --json`, in output order. A leading
  ## `./` (or `.\`), which rg adds to paths below an explicit `.`, is
  ## dropped. A path that is not UTF-8 comes as base64 bytes and is decoded.
  ##
  ## The column is that of the first submatch, 1-based. rg reports a matching
  ## line without submatches for an empty match at the very end of a file
  ## that has no final newline (`$` on `abc`); its column is 0 then. The
  ## plain `--null --column` output drops the column in that case too, and
  ## a text starting with digits and a colon makes that output ambiguous.
  for line in output.splitLines:
    if line.len == 0:
      continue
    let message =
      try:
        parseJson(line)
      except JsonParsingError:
        raise newException(OracleError, "rg printed a line that is not JSON: " & line)
    if message{"type"}.getStr != "match":
      continue
    let data = message["data"]
    var path =
      if data["path"].hasKey("text"):
        data["path"]["text"].getStr
      else:
        decode(data["path"]["bytes"].getStr)
    if path.startsWith("./") or path.startsWith("." & DirSep):
      path = path[2 .. ^1]
    let submatches = data["submatches"]
    let column =
      if submatches.len == 0:
        0
      else:
        submatches[0]["start"].getInt + 1
    result.add (path, data["line_number"].getInt, column)

proc rgSearch*(
    isolated: IsolatedEnv,
    root, pattern: string,
    extraArgs: openArray[string] = [],
    checkAncestors = true,
    allowErrors = false,
): seq[RgHit] =
  ## Searches the files below `root` with the oracle rg, one thread unless
  ## `extraArgs` passes `-j` (the last one wins), and
  ## returns its matching lines in output order. `extraArgs` go before the
  ## pattern (`-F`, `-i`, `--crlf`, ...). `checkAncestors` and `allowErrors`
  ## mean what they mean for `rgFiles`; rg also exits 2 for unreadable
  ## files, so a real tree needs `allowErrors`.
  ##
  ## The lines are read from `--json` rather than from
  ## `--no-heading -n --column --null`: the two select the same lines and
  ## columns, and only the JSON tells a missing column apart (`parseRgJson`).
  # The explicit `.` keeps rg off stdin, which `run` leaves open; rg would
  # search it when given no path.
  var args = @["--no-config", "--json", "-j1"]
  if allowErrors:
    args.add "--no-messages"
  args.add extraArgs
  args.add ["-e", pattern, "."]
  let res =
    if checkAncestors:
      isolated.rg(root, args)
    else:
      isolated.run(rgPath(), args, root)
  # rg exits 1 when nothing matches and still prints its summary; errors use
  # 2, whatever matched.
  if res.exitCode > 1 and not (allowErrors and res.exitCode == 2):
    raise newException(
      OSError,
      "rg failed with exit code " & $res.exitCode & " for the pattern '" & pattern &
        "': " & res.errorOutput,
    )
  parseRgJson(res.output)
