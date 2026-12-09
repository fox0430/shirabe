## Reading git's global configuration to locate the global ignore file.

import std/[options, os, strutils]
import ../diagnostic
import std/syncio
import ./readlimit
when defined(posix):
  import std/posix

type
  EnvLookup* = proc(key: string): Option[string] {.closure, gcsafe.}
    ## Looks up an environment variable. `none` means unset.

  ParsedGitConfig* = object
    excludesFile*: Option[string] ## Last `core.excludesFile` value as written
    errorLine*: int ## 1-based line where parsing stopped, or 0

  GlobalIgnore* = object
    path*: Option[string] ## Global ignore file to read; none when git has none
    diagnostics*: seq[Diagnostic]

const platformWindows* = when defined(windows): true else: false

const maxConfigFileBytes = 1024 * 1024 ## Most bytes read of a git config file.

proc systemEnv*(): EnvLookup =
  ## Reads the process environment. Safe to call from a worker thread.
  result = proc(key: string): Option[string] {.closure, gcsafe.} =
    if existsEnv(key):
      some(getEnv(key))
    else:
      none(string)

proc nonEmpty(value: Option[string]): Option[string] =
  if value.isSome and value.get.len > 0:
    value
  else:
    none(string)

proc homeDir*(lookup: EnvLookup, windows: bool): Option[string] =
  ## git's home directory order. On Windows it is `HOME`, then `HOMEDRIVE`
  ## with `HOMEPATH` when that is a directory, then `USERPROFILE`;
  ## `getHomeDir` only reads `USERPROFILE` there, so it cannot be used. Like
  ## git, a set but empty `HOME` is used as is.
  result = lookup("HOME")
  if result.isSome or not windows:
    return
  # git for Windows skips HOMEDRIVE+HOMEPATH when it is not a directory, for
  # example a home share that is offline.
  let drive = lookup("HOMEDRIVE")
  let rest = lookup("HOMEPATH")
  if drive.isSome and rest.isSome and dirExists(drive.get & rest.get):
    return some(drive.get & rest.get)
  result = lookup("USERPROFILE")

proc underHome(home, rest: string): string =
  ## Joins a path under the home. An empty home gives `/rest` as in git,
  ## where `/` would give a relative path.
  if home.len == 0:
    "/" & rest
  else:
    home / rest

proc xdgConfigHome(lookup: EnvLookup, home: Option[string]): Option[string] =
  result = nonEmpty(lookup("XDG_CONFIG_HOME"))
  if result.isNone and home.isSome:
    result = some(underHome(home.get, ".config"))

type Cursor = object
  text: string
  pos: int
  line: int ## Line of the character at `pos`, 1-based
  lastLine: int ## Line of the last character returned
  eof: bool

proc nextChar(c: var Cursor): char =
  ## Returns the next character, folding CRLF to LF and a final EOF to LF.
  if c.pos >= c.text.len:
    c.eof = true
    c.lastLine = c.line
    return '\n'
  c.lastLine = c.line
  result = c.text[c.pos]
  inc c.pos
  if result == '\r' and c.pos < c.text.len and c.text[c.pos] == '\n':
    inc c.pos
    result = '\n'
  if result == '\n':
    inc c.line

proc isKeyChar(ch: char): bool =
  ch.isAlphaAscii or ch.isDigit or ch == '-'

proc isConfigSpace(ch: char): bool =
  ## Whitespace as git's config parser reads it. VT and FF are ordinary
  ## bytes there, so `isSpaceAscii` must not be used.
  ch == ' ' or ch == '\t' or ch == '\r'

proc parseExtendedSection(c: var Cursor, section: var string, first: char): bool =
  ## Parses a `[section "subsection"]` header after its first whitespace.
  var ch = first
  while true:
    if ch == '\n':
      return false
    ch = c.nextChar()
    if not ch.isConfigSpace:
      break
  if ch != '"':
    return false
  section.add '.'
  while true:
    ch = c.nextChar()
    if ch == '\n':
      return false
    if ch == '"':
      break
    if ch == '\\':
      ch = c.nextChar()
      if ch == '\n':
        return false
    section.add ch
  c.nextChar() == ']'

proc parseSection(c: var Cursor, section: var string): bool =
  ## Parses the rest of a section header into its lowercased prefix, which
  ## for `[section "sub"]` becomes `section.sub`.
  section.setLen(0)
  while true:
    let ch = c.nextChar()
    if c.eof:
      return false
    if ch == ']':
      return section.len > 0
    if ch == '\n' or ch.isConfigSpace:
      return parseExtendedSection(c, section, ch)
    if not isKeyChar(ch) and ch != '.':
      return false
    section.add ch.toLowerAscii

proc parseValue(c: var Cursor, value: var string): bool =
  ## Parses a value the way git does: quotes, comments, escapes, line
  ## continuations, and trailing whitespace trimming.
  var quote = false
  var comment = false
  var trimStart = -1
  while true:
    var ch = c.nextChar()
    if ch == '\n':
      if quote:
        return false
      if trimStart >= 0:
        value.setLen(trimStart)
      return true
    if comment:
      continue
    if not quote and ch.isConfigSpace:
      if trimStart < 0 and value.len > 0:
        trimStart = value.len
      if value.len > 0:
        value.add ch
      continue
    if not quote and (ch == ';' or ch == '#'):
      comment = true
      continue
    trimStart = -1
    if ch == '\\':
      ch = c.nextChar()
      case ch
      of '\n':
        continue
      of 't':
        ch = '\t'
      of 'b':
        ch = '\b'
      of 'n':
        ch = '\n'
      of '\\', '"':
        discard
      else:
        return false
      value.add ch
      continue
    if ch == '"':
      quote = not quote
      continue
    value.add ch

proc parseKeyLine(
    c: var Cursor, first: char, section: string, excludesFile: var Option[string]
): bool =
  ## Parses a key and its optional value after the first key character.
  var key = $toLowerAscii(first)
  var ch = c.nextChar()
  while isKeyChar(ch):
    key.add toLowerAscii(ch)
    ch = c.nextChar()
  while ch == ' ' or ch == '\t':
    ch = c.nextChar()
  var value = ""
  let hasValue = ch != '\n'
  if hasValue:
    if ch != '=':
      return false
    if not parseValue(c, value):
      return false
  if section == "core" and key == "excludesfile":
    if not hasValue:
      return false
    # git hands the value on as a C string, so it ends at the first NUL.
    let nul = value.find('\0')
    if nul >= 0:
      value.setLen(nul)
    excludesFile = some(value)
  true

proc parseGitConfig*(content: string): ParsedGitConfig =
  ## Parses git config bytes and keeps the last `core.excludesFile` value.
  ## Stops at the first syntax error, as git does. Other keys are read only
  ## far enough to skip them. `core.excludesFile` without a value is an error
  ## here because it has no path to use.
  var c = Cursor(text: content, line: 1)
  # git skips a UTF-8 BOM at the very start.
  if content.len >= 3 and content[0] == '\xEF' and content[1] == '\xBB' and
      content[2] == '\xBF':
    c.pos = 3
  var section = ""
  while true:
    let ch = c.nextChar()
    if c.eof:
      return
    if ch == '\n' or ch.isConfigSpace:
      continue
    if ch == '#' or ch == ';':
      while true:
        if c.nextChar() == '\n' or c.eof:
          break
      continue
    if ch == '[':
      if not parseSection(c, section):
        result.errorLine = c.lastLine
        return
    elif ch.isAlphaAscii:
      if not parseKeyLine(c, ch, section, result.excludesFile):
        result.errorLine = c.lastLine
        return
    else:
      result.errorLine = c.lastLine
      return

proc isAccessDenied(err: OSErrorCode): bool =
  when defined(posix):
    err == OSErrorCode(EACCES)
  else:
    err == OSErrorCode(5) # ERROR_ACCESS_DENIED

proc readConfigFile(
    path: string, diagnostics: var seq[Diagnostic], reportDenied = false
): Option[string] =
  ## Reads one config file. A missing file is skipped silently, like git, and
  ## so is a FIFO or another special file. So is one without read permission
  ## unless `reportDenied`: git stops on an unreadable system config but not
  ## on a global one. Other failures are reported so that a walk can
  ## continue.
  var file: File
  var error: OSErrorCode
  case openRegularFile(path, noFollow = false, file, error)
  of openOk:
    discard
  of openMissing, openSymlink, openNotRegular:
    return none(string)
  of openDirectory:
    diagnostics.add "unable to access '" & path & "': not a regular file"
    return none(string)
  of openFailed:
    if isAccessDenied(error) and not reportDenied:
      return none(string)
    var reason = osErrorMsg(error).strip(leading = false)
    if reason.len == 0:
      reason = "cannot open"
    diagnostics.add "unable to access '" & path & "': " & reason
    return none(string)
  try:
    try:
      var content: string
      if readAllAtMost(file, maxConfigFileBytes, content):
        result = some(content)
      else:
        diagnostics.add "config file too large: '" & path & "' (over 1 MiB); skipped"
    except IOError as e:
      # errno is not kept for the read, so use the exception's message.
      var reason = e.msg
      if reason.len == 0:
        reason = "cannot read"
      diagnostics.add "unable to access '" & path & "': " & reason
  finally:
    close(file)

proc expandUserPath(
    value: string, home: Option[string], diagnostics: var seq[Diagnostic]
): Option[string] =
  ## Expands a leading `~` or `~/` the way git does for
  ## `core.excludesFile`. A `~user` prefix or a `%(prefix)/` prefix is not
  ## expanded and is reported: git expands the latter to its install prefix,
  ## which shirabe cannot know.
  if value.startsWith("%(prefix)/"):
    diagnostics.add "unsupported %(prefix)/ in: '" & value & "'"
    return none(string)
  if value.startsWith("~"):
    if value == "~" or value.startsWith("~/"):
      if home.isSome:
        return some(home.get & value[1 .. ^1])
    diagnostics.add "failed to expand user dir in: '" & value & "'"
    return none(string)
  some(value)

proc isMissing(path: string): bool =
  ## Whether an `:(optional)` file counts as missing. Any failed check counts,
  ## so a path that denies access is missing too; git's `is_missing_file`
  ## takes only ENOENT as missing and stops on other errors.
  not (fileExists(path) or dirExists(path))

proc resolveExcludesFile(
    value: string, home: Option[string], diagnostics: var seq[Diagnostic]
): Option[Option[string]] =
  ## Turns the last `core.excludesFile` value into a path. The outer `none`
  ## means git treats the key as unset: the value was `:(optional)` and its
  ## file is missing.
  var rest = value
  let optional = rest.startsWith(":(optional)")
  if optional:
    rest = rest[":(optional)".len .. ^1]
  elif rest.len == 0:
    # An empty value disables the global ignore file; git does not fall back
    # to the XDG default then.
    return some(none(string))
  let path = expandUserPath(rest, home, diagnostics)
  if optional and path.isSome and isMissing(path.get):
    return none(Option[string])
  some(path)

proc readExcludesFile(
    path: string,
    diagnostics: var seq[Diagnostic],
    excludesFile: var Option[string],
    reportDenied = false,
) =
  let content = readConfigFile(path, diagnostics, reportDenied)
  if content.isSome:
    let parsed = parseGitConfig(content.get)
    if parsed.excludesFile.isSome:
      excludesFile = parsed.excludesFile
    if parsed.errorLine > 0:
      diagnostics.add "bad config line " & $parsed.errorLine & " in file " & path

const posixSystemConfig = "/etc/gitconfig"
  ## git reads the system config under its install prefix. A git built for
  ## `/usr` reads this one; others, such as Homebrew's, read another that
  ## shirabe cannot know. git for Windows keeps it under its install
  ## directory, so there only `$GIT_CONFIG_SYSTEM` names one.

proc parseGitInt(text: string): Option[bool] =
  ## Whether `text` is a nonzero integer as git's `git_parse_int` reads it:
  ## `strtoimax` with base 0 (leading blanks, a sign, `0x` hex or `0` octal)
  ## and an optional `k`, `m` or `g` unit. `none` when it is not one or does
  ## not fit.
  var i = 0
  while i < text.len and text[i] in {' ', '\t', '\n', '\v', '\f', '\r'}:
    inc i
  if i < text.len and text[i] in {'+', '-'}:
    inc i
  var base = 10
  if i + 1 < text.len and text[i] == '0' and text[i + 1] in {'x', 'X'} and
      i + 2 < text.len and text[i + 2] in HexDigits:
    base = 16
    i += 2
  elif i < text.len and text[i] == '0':
    base = 8
  let start = i
  var value: uint64 = 0
  var overflow = false
  while i < text.len:
    let digit =
      case text[i]
      of '0' .. '9':
        ord(text[i]) - ord('0')
      of 'a' .. 'f':
        ord(text[i]) - ord('a') + 10
      of 'A' .. 'F':
        ord(text[i]) - ord('A') + 10
      else:
        99
    if digit >= base:
      break
    if value > (high(uint64) - uint64(digit)) div uint64(base):
      overflow = true
    else:
      value = value * uint64(base) + uint64(digit)
    inc i
  if i == start:
    return none(bool)
  var factor: uint64 = 1
  if i < text.len:
    case text[i].toLowerAscii
    of 'k':
      factor = 1024'u64
    of 'm':
      factor = 1024'u64 * 1024
    of 'g':
      factor = 1024'u64 * 1024 * 1024
    else:
      return none(bool)
    inc i
    if i < text.len:
      return none(bool)
  # The value must fit in an int once the unit is applied.
  if overflow or value > uint64(high(int32)) div factor:
    return none(bool)
  some(value != 0)

proc parseGitBool(text: string): Option[bool] =
  ## git's `git_parse_maybe_bool`: true, yes, on, false, no, off or the empty
  ## string in any case, or an integer that is true when it is nonzero.
  case text.toLowerAscii
  of "true", "yes", "on":
    some(true)
  of "false", "no", "off", "":
    some(false)
  else:
    parseGitInt(text)

proc systemConfigPath(
    lookup: EnvLookup, windows: bool, diagnostics: var seq[Diagnostic]
): Option[string] =
  ## The system config git reads, or `none` when `$GIT_CONFIG_NOSYSTEM`
  ## turns it off. A value git cannot read as a boolean makes git stop; it is
  ## reported here and the system config is left out.
  let noSystem = lookup("GIT_CONFIG_NOSYSTEM")
  if noSystem.isSome:
    let parsed = parseGitBool(noSystem.get)
    if parsed.isNone:
      diagnostics.add "bad boolean environment value '" & noSystem.get &
        "' for 'GIT_CONFIG_NOSYSTEM'"
      return none(string)
    if parsed.get:
      return none(string)
  let named = lookup("GIT_CONFIG_SYSTEM")
  if named.isSome:
    return nonEmpty(named)
  if windows:
    none(string)
  else:
    some(posixSystemConfig)

proc globalIgnorePath*(
    lookup: EnvLookup = systemEnv(), windows: bool = platformWindows
): GlobalIgnore =
  ## Finds the global ignore file the way git does. It reads the system
  ## config (`$GIT_CONFIG_SYSTEM`, otherwise `/etc/gitconfig` outside
  ## Windows; none when `$GIT_CONFIG_NOSYSTEM` is true; reported when it
  ## cannot be read, where git would stop), then
  ## `$GIT_CONFIG_GLOBAL` when set, otherwise `$XDG_CONFIG_HOME/git/config`
  ## and then `~/.gitconfig`, takes the last `core.excludesFile`, and
  ## otherwise falls back to `$XDG_CONFIG_HOME/git/ignore`. A set but empty
  ## `$GIT_CONFIG_SYSTEM` or `$GIT_CONFIG_GLOBAL` names no file. Includes and
  ## repository config are not read. A config file over
  ## 1 MiB is reported in `diagnostics` and skipped. Callers on a worker
  ## thread get file failures in `diagnostics` instead of exceptions.
  let home = homeDir(lookup, windows)
  let xdg = xdgConfigHome(lookup, home)

  var excludesFile = none(string)
  let systemConfig = systemConfigPath(lookup, windows, result.diagnostics)
  if systemConfig.isSome:
    readExcludesFile(
      systemConfig.get, result.diagnostics, excludesFile, reportDenied = true
    )
  let globalConfig = lookup("GIT_CONFIG_GLOBAL")
  if globalConfig.isSome:
    if globalConfig.get.len > 0:
      readExcludesFile(globalConfig.get, result.diagnostics, excludesFile)
  else:
    if xdg.isSome:
      readExcludesFile(xdg.get / "git" / "config", result.diagnostics, excludesFile)
    if home.isSome:
      readExcludesFile(
        underHome(home.get, ".gitconfig"), result.diagnostics, excludesFile
      )

  let resolved =
    if excludesFile.isSome:
      resolveExcludesFile(excludesFile.get, home, result.diagnostics)
    else:
      none(Option[string])
  if resolved.isSome:
    result.path = resolved.get
  elif xdg.isSome:
    result.path = some(xdg.get / "git" / "ignore")
