## Command line front end.

import std/[cpuinfo, os, strutils, terminal]
when defined(posix):
  import std/posix
elif defined(windows):
  import std/winlean
  import ./winfile
import ./[diagnostic, pool, searcher]
import ./walk
import ./ignore/override

proc nimbleVersion(): string {.compileTime.} =
  ## The `version = "..."` value of shirabe.nimble, so the version lives in one
  ## place. It sits next to `src` in the repository, and next to the package's
  ## top module where nimble installs the package (nimble puts the contents of
  ## `srcDir` at the package's root).
  # The paths are joined by hand: `/` and `parentDir` use the target's
  # separators, so `--os:windows` on a POSIX host would look up a path the host
  # cannot open.
  let source = currentSourcePath()
  let here = source[0 ..< max(source.rfind('/'), source.rfind('\\'))]
  var path = ""
  # The installed layout's path goes first. In the repository it would be
  # `src/shirabe.nimble`, which never exists, whereas the repository's path in
  # an installed package points outside the package, at whatever holds it.
  for candidate in [here & "/../shirabe.nimble", here & "/../../shirabe.nimble"]:
    if fileExists(candidate):
      path = candidate
      break
  if path.len == 0:
    raiseAssert "shirabe.nimble is not beside the sources; the version is " &
      "read from it, so build from a full checkout or an installed package"
  for line in staticRead(path).splitLines:
    # Only an unindented line is the package's own; an indented one sits in a
    # task or a branch.
    let parts = line.split('=', maxsplit = 1)
    if parts.len == 2 and parts[0].strip(leading = false) == "version":
      # Only the quoted string counts, so a comment after it is left out.
      let value = parts[1].strip
      let close = value.find('"', start = 1)
      if value.startsWith('"') and close > 0:
        return value[1 ..< close]
  raiseAssert "shirabe.nimble has no version line"

const
  shirabeVersion* = nimbleVersion()

  exitUsage* = 2

  exitError* = 2 ## Matches rg's exit code for an error that left the result incomplete.

  exitNoFiles* = 1 ## Matches rg's exit code for a run that found nothing.

  maxAutoThreads* = 12 ## The most threads `-j 0` picks, the same limit as rg's.

  stdinBufferSize = 8 * 1024
    ## The buffer Rust puts in front of standard input, which rg reads
    ## through.

  usageText* = """Usage: sb --files [OPTIONS] [PATH]
       sb [OPTIONS] PATTERN [PATH]

List files or search them, honoring git ignore files.

Modes:
      --files           List files instead of searching
  PATTERN               Search for PATTERN

Search options:
  -F, --fixed-strings   Treat PATTERN as a literal string
  -i, --ignore-case     Match case insensitively
  -s, --case-sensitive  Match case sensitively (default)
  -S, --smart-case      Match case insensitively unless PATTERN has an
                        uppercase letter
      --crlf            Treat CRLF as a line terminator
  -n, --line-number     Show line numbers (default on a terminal)
  -N, --no-line-number  Do not show line numbers
      --column          Show 1-based column numbers (implies -n unless -N)
  -c, --count           Show the number of matching lines per file

Walk options:
  -j, --threads <NUM>   Use NUM threads for walking and searching; 0 (the
                        default) picks one per CPU, at most 12. The limit is
                        1024. '--sort path' uses one thread
  -., --hidden          Also list or search hidden files and directories
  -L, --follow          Follow symbolic links
  -g, --glob <GLOB>     Include or, with a leading '!', exclude the files and
                        directories that match GLOB, ahead of the ignore files;
                        repeatable, and the last match wins. GLOB is relative
                        to PATH, not to the working directory as in rg
      --sort <KIND>     Sort paths in traversal order: 'none' or 'path'
  -0, --null            Terminate each path with a NUL byte
      --no-ignore       Do not respect any ignore files but --ignore-file ones
      --no-ignore-vcs   Do not respect .gitignore, .git/info/exclude or
                        global git ignore files
      --no-ignore-exclude
                        Do not respect .git/info/exclude
      --no-ignore-global
                        Do not respect global git ignore files
      --no-ignore-dot   Do not respect .ignore or .rgignore
      --ignore-file <FILE>
                        Also respect the gitignore rules in FILE, below every
                        other ignore file; repeatable, and a later FILE wins.
                        --no-ignore keeps them. Their patterns are relative to
                        PATH, not to the working directory as in rg
      --no-ignore-files Do not respect any --ignore-file, even a later one

  -h, --help            Print this help and exit
      --version         Print the version and exit
"""

var
  cErrno {.importc: "errno", header: "<errno.h>".}: cint
  cEPIPE {.importc: "EPIPE", header: "<errno.h>".}: cint

proc cStrerror(errnum: cint): cstring {.importc: "strerror", header: "<string.h>".}

proc cFflush(f: File): cint {.importc: "fflush", header: "<stdio.h>".}

type
  CliMode* = enum
    cmNone
    cmFiles
    cmSearch

  HitFormat* = object ## What goes before a hit's line, in rg's `--no-heading` shape.
    showPath*: bool ## A directory root prints the file of each hit
    prefix*: string ## The root as typed, when one was given
    lineNumber*: bool
    column*: bool ## Follows the line number when there is one
    nullTerminated*: bool
    crlf*: bool ## A line the file ended takes `\r\n` instead of `\n`

  CliOptions* = object
    mode*: CliMode
    root*: string
    rootGiven*: bool ## PATH was on the command line, so output carries it
    walk*: WalkOptions
    search*: SearchOptions
    lineNumber*: bool
    noLineNumber*: bool ## `-N`; overrides a terminal and `--column`
    column*: bool
    count*: bool
    nullTerminated*: bool
    threads*: int ## `-j`; zero picks the count from the CPUs
    help*: bool
    version*: bool

  CliError* = object of CatchableError

  Output = ref object
    ## Standard output with the first write error kept, so a run that loses
    ## its reader can still report its diagnostics and exit code.
    file: File
    error: cint ## `errno` of the first failed write; zero while writes work
    buf: string
      ## Lines waiting for `send`. Output goes out once per batch, or sooner
      ## once `sendSize` bytes wait (see `sendIfFull`): writing it piece by
      ## piece kept the main thread busy on hit-heavy searches.

proc parseSortValue(value: string): bool =
  case value
  of "none":
    false
  of "path":
    true
  else:
    raise newException(
      CliError, "invalid value for --sort: '" & value & "' (expected 'none' or 'path')"
    )

proc parseThreads(value: string): int =
  result = -1
  if '_' notin value: # `parseInt` skips underscores
    try:
      result = parseInt(value)
    except ValueError:
      discard # Out of range
  if result < 0 or result > maxPoolThreads:
    raise newException(
      CliError,
      "invalid value for --threads: '" & value & "' (expected a number of threads up to " &
        $maxPoolThreads & ", or 0)",
    )

proc threadCount*(opts: CliOptions): int =
  ## The pool size for `opts.threads`: zero means one thread per online
  ## CPU, at most `maxAutoThreads`. Unlike rg, this does not look at the CPU
  ## affinity or a cgroup quota.
  if opts.threads > 0:
    opts.threads
  else:
    clamp(countProcessors(), 1, maxAutoThreads)

proc parseArgs*(args: openArray[string]): CliOptions =
  result = CliOptions(mode: cmNone, root: ".", walk: defaultWalkOptions())
  # rg prints whole lines, so lift the cap on a hit's text.
  result.search.maxLineBytes = high(int)
  var positional: seq[string]
  var optionsEnded = false
  var noIgnoreFiles = false
  var i = 0

  while i < args.len:
    let arg = args[i]
    inc i

    if optionsEnded or not arg.startsWith("-") or arg == "-":
      positional.add arg
    elif arg == "--":
      optionsEnded = true
    elif arg == "-h" or arg == "--help":
      result.help = true
    elif arg == "--version":
      result.version = true
    elif arg == "--files":
      result.mode = cmFiles
    elif arg == "-." or arg == "--hidden":
      result.walk.hidden = true
    elif arg == "-L" or arg == "--follow":
      result.walk.followLinks = true
    elif arg == "-g" or arg == "--glob":
      if i >= args.len:
        raise newException(CliError, "option '" & arg & "' requires a value")
      result.walk.globs.add args[i]
      inc i
    elif arg.startsWith("--glob="):
      result.walk.globs.add arg["--glob=".len .. ^1]
    elif arg.startsWith("-g"):
      result.walk.globs.add(
        if arg[2] == '=':
          arg[3 .. ^1]
        else:
          arg[2 .. ^1]
      )
    elif arg == "-0" or arg == "--null":
      result.nullTerminated = true
    elif arg == "--sort":
      if i >= args.len:
        raise newException(CliError, "option '--sort' requires a value")
      result.walk.sorted = parseSortValue(args[i])
      inc i
    elif arg.startsWith("--sort="):
      result.walk.sorted = parseSortValue(arg["--sort=".len .. ^1])
    elif arg == "-j" or arg == "--threads":
      if i >= args.len:
        raise newException(CliError, "option '" & arg & "' requires a value")
      result.threads = parseThreads(args[i])
      inc i
    elif arg.startsWith("--threads="):
      result.threads = parseThreads(arg["--threads=".len .. ^1])
    elif arg.startsWith("-j"):
      let value =
        if arg[2] == '=':
          arg[3 .. ^1]
        else:
          arg[2 .. ^1]
      result.threads = parseThreads(value)
    elif arg == "--no-ignore":
      result.walk.ignoreFiles = {}
    elif arg == "--no-ignore-vcs":
      # Like rg, this also disables .git/info/exclude and the global
      # gitignore.
      result.walk.ignoreFiles.excl {isGit, isGitExclude, isGitGlobal}
    elif arg == "--no-ignore-exclude":
      result.walk.ignoreFiles.excl isGitExclude
    elif arg == "--no-ignore-global":
      result.walk.ignoreFiles.excl isGitGlobal
    elif arg == "--no-ignore-dot":
      result.walk.ignoreFiles.excl isDotIgnore
    elif arg == "--ignore-file":
      if i >= args.len:
        raise newException(CliError, "option '--ignore-file' requires a value")
      result.walk.ignoreFilePaths.add args[i]
      inc i
    elif arg.startsWith("--ignore-file="):
      result.walk.ignoreFilePaths.add arg["--ignore-file=".len .. ^1]
    elif arg == "--no-ignore-files":
      # As in rg, this drops every --ignore-file, even one that comes later.
      noIgnoreFiles = true
    elif arg == "-F" or arg == "--fixed-strings":
      result.search.fixed = true
    elif arg == "-i" or arg == "--ignore-case":
      result.search.caseMode = cmInsensitive
    elif arg == "-s" or arg == "--case-sensitive":
      result.search.caseMode = cmSensitive
    elif arg == "-S" or arg == "--smart-case":
      result.search.caseMode = cmSmart
    elif arg == "-n" or arg == "--line-number":
      result.lineNumber = true
      result.noLineNumber = false
    elif arg == "-N" or arg == "--no-line-number":
      result.lineNumber = false
      result.noLineNumber = true
    elif arg == "--column":
      result.column = true
    elif arg == "-c" or arg == "--count":
      result.count = true
      result.search.countLines = true
    elif arg == "--crlf":
      result.search.crlf = true
    else:
      raise newException(CliError, "unknown option: '" & arg & "'")

  if noIgnoreFiles:
    result.walk.ignoreFilePaths = @[]
  if result.help or result.version:
    # Both print and exit, whatever PATTERN and PATH say, as in rg.
    return
  if result.mode == cmFiles:
    if positional.len > 1:
      raise newException(CliError, "only one PATH is supported")
    if positional.len == 1:
      result.root = positional[0]
      result.rootGiven = true
  elif positional.len > 0:
    result.mode = cmSearch
    result.search.pattern = positional[0]
    if positional.len > 1:
      result.root = positional[1]
      result.rootGiven = true
    if positional.len > 2:
      raise newException(
        CliError, "too many arguments: expected PATTERN and at most one PATH"
      )

  try:
    discard parseOverrides(result.walk.globs)
  except GlobError as error:
    raise newException(CliError, error.msg)

proc rootPrefix*(root: string): string =
  ## What rg puts before each path below an explicit root: the root as typed,
  ## plus a separator unless it already ends with one (`t//` stays `t//`).
  if root.len > 0 and root[^1] in {DirSep, AltSep}:
    root
  else:
    root & DirSep

proc addFile(buf: var string, path: string, nullTerminated: bool, prefix = "") =
  ## Appends the line `writeFiles` prints for `path`.
  buf.add prefix
  buf.add path
  buf.add(if nullTerminated: '\0' else: '\n')

proc writeFiles*(
    outFile: File, paths: openArray[string], nullTerminated: bool, prefix = ""
) =
  var buf: string
  for path in paths:
    addFile(buf, path, nullTerminated, prefix)
  outFile.write buf

proc addPath(buf: var string, format: HitFormat, path: string) =
  if format.showPath:
    buf.add format.prefix
    buf.add path
    buf.add(if format.nullTerminated: '\0' else: ':')

proc addBinaryStop(buf: var string, format: HitFormat, path: string, nulOffset: int) =
  ## rg's note on a file it stopped searching at a NUL after a match. The
  ## path ends with a colon even under `--null`.
  if format.showPath:
    buf.add format.prefix
    buf.add path
    buf.add ": "
  buf.add "WARNING: stopped searching binary file after match " &
    "(found \"\\0\" byte around offset "
  buf.addInt nulOffset
  buf.add ")\n"

proc addHitStart(buf: var string, format: HitFormat, path: string, hit: LineHit) =
  ## Appends what comes before the text of a matched line.
  addPath(buf, format, path)
  if format.lineNumber:
    buf.addInt hit.line
    buf.add ':'
  if format.column:
    buf.addInt hit.column + 1
    buf.add ':'

proc addHitEnd(buf: var string, format: HitFormat, hit: LineHit) =
  ## Appends the terminator of a matched line. rg prints the line with its
  ## own terminator, and ends one at the end of the file with the terminator
  ## it searches for.
  case hit.ending
  of leLf:
    buf.add '\n'
  of leCrLf:
    buf.add "\r\n"
  of leCr:
    buf.add "\r\r\n"
  of leNone:
    buf.add(if format.crlf: "\r\n" else: "\n")

proc addHit(buf: var string, format: HitFormat, path: string, hit: LineHit) =
  ## Appends the line `writeHits` prints for `hit`, a line of `path`.
  addHitStart(buf, format, path, hit)
  buf.add hit.text
  addHitEnd(buf, format, hit)

proc writeHits*(outFile: File, groups: openArray[FileHits], format: HitFormat) =
  ## Prints the lines of `groups`, and rg's note after a file's last group
  ## when it stopped at a NUL. A count prints nothing here; `writeCounts`
  ## prints it.
  var buf: string
  for group in groups:
    for hit in group.lines:
      addHit(buf, format, group.path, hit)
    if group.binaryStop:
      addBinaryStop(buf, format, group.path, group.nulOffset)
  outFile.write buf

proc addCount(buf: var string, format: HitFormat, path: string, count: int) =
  addPath(buf, format, path)
  buf.addInt count
  buf.add '\n'

proc addCount(buf: var string, format: HitFormat, group: FileHits) =
  ## Appends the count line of a file's group under `countLines`, which is
  ## the file's only one. As in rg, a file that stopped at a NUL after its
  ## hits gets no count.
  if not group.binaryStop:
    addCount(buf, format, group.path, group.count)

proc writeCounts*(outFile: File, groups: openArray[FileHits], format: HitFormat) =
  ## One count line per file, adding up the groups of a file in a row. A
  ## `countLines` run hands over one group per file. As in rg, a file that
  ## stopped at a NUL after its hits gets no count.
  var buf: string
  var i = 0
  while i < groups.len:
    let path = groups[i].path
    var count = 0
    var binaryStop = false
    while i < groups.len and groups[i].path == path:
      count += groups[i].count
      binaryStop = binaryStop or groups[i].binaryStop
      inc i
    if not binaryStop:
      addCount(buf, format, path, count)
  outFile.write buf

proc lineNumbers*(opts: CliOptions, tty: bool): bool =
  ## As in rg, `-n` asks for line numbers, `--column` implies them unless `-N`
  ## is given, and otherwise a terminal decides.
  opts.lineNumber or (not opts.noLineNumber and (tty or opts.column))

proc hitFormat(opts: CliOptions, showPath: bool, prefix: string): HitFormat =
  HitFormat(
    showPath: showPath,
    prefix: prefix,
    lineNumber: opts.lineNumber,
    column: opts.column,
    nullTerminated: opts.nullTerminated,
    crlf: opts.search.crlf,
  )

template writing(output: Output, body: untyped) =
  ## Runs `body`, which writes to `output.file`, unless a write already
  ## failed, and keeps the error of a failed one.
  if output.error == 0:
    try:
      body
    except IOError:
      # Nim raises right after the failed C call, so errno still holds its
      # cause.
      output.error =
        if cErrno != 0:
          cErrno
        else:
          cint(-1)

const sendSize = 64 * 1024
  ## Pending output that `sendIfFull` writes without waiting for the end of a
  ## batch. A matched line this long skips `output.buf`, so it is not held
  ## twice.

proc send(output: Output) =
  ## Writes and empties `output.buf`.
  if output.buf.len > 0:
    writing(output):
      output.file.write output.buf
    output.buf.setLen(0)

proc sendIfFull(output: Output) =
  ## Sends `output.buf` once `sendSize` bytes wait in it.
  if output.buf.len >= sendSize:
    output.send()

proc put(output: Output, path: string, hit: LineHit, format: HitFormat) =
  ## Appends what `writeHits` prints for `hit`, a line of `path`, to
  ## `output.buf`, and sends it once `sendSize` bytes wait. Does nothing once
  ## a write failed.
  if output.error != 0:
    return
  if hit.text.len >= sendSize:
    addHitStart(output.buf, format, path, hit)
    output.send()
    writing(output):
      output.file.write hit.text
    addHitEnd(output.buf, format, hit)
  else:
    addHit(output.buf, format, path, hit)
  output.sendIfFull()

proc put(output: Output, group: FileHits, format: HitFormat) =
  ## Appends what `writeHits` prints for `group` as `put` does for a line.
  for hit in group.lines:
    output.put(group.path, hit, format)
  if group.binaryStop and output.error == 0:
    addBinaryStop(output.buf, format, group.path, group.nulOffset)
    output.sendIfFull()

proc report(errFile: File, line: string) =
  ## Writes one line to standard error. A failure there has nowhere to be
  ## reported, so it is dropped and the exit code stands.
  try:
    errFile.writeLine line
  except IOError:
    discard

proc fileRoot(root: string): bool =
  ## Tells that PATH exists and is not a directory. rg takes a FIFO or a
  ## device named as PATH as it takes a regular file.
  try:
    getFileInfo(root).kind notin {pcDir, pcLinkToDir}
  except OSError:
    false

proc rootError(root: string): string =
  try:
    discard getFileInfo(root)
    "not a regular file or directory"
  except OSError as error:
    let message = osErrorMsg(OSErrorCode(error.errorCode)).strip(leading = false)
    if message.len > 0: message else: "No such file or directory"

const stopSettleMs = 2000
  ## How long a run stopped by a failed write waits for the jobs still at
  ## work, so a stuck file system cannot hang `| head`.

proc finishRun(
    warnings: seq[string], messages: seq[Diagnostic], errFile: File, produced: int
): int =
  ## Reports what a run left in `warnings` and `diagnostics` and picks the
  ## exit code: an incomplete result outranks an empty one.
  for message in warnings:
    report(errFile, "sb: warning: " & message)
  for message in messages:
    report(errFile, "sb: " & $message)
  if messages.len > 0:
    exitError
  elif produced == 0:
    exitNoFiles
  else:
    QuitSuccess

proc runFiles(opts: CliOptions, output: Output, errFile: File): int =
  let root = opts.root
  if not dirExists(root):
    if fileRoot(root):
      addFile(output.buf, root, opts.nullTerminated)
      output.send()
      return QuitSuccess
    report(errFile, "sb: " & root & ": " & rootError(root))
    return exitError

  let workers = newPool(threadCount(opts))
  var run = startFiles(workers, root, opts.walk, maxFiles = -1)
  # Like rg: paths are relative to the root only when no PATH was given.
  let prefix =
    if opts.rootGiven:
      rootPrefix(root)
    else:
      ""
  var listed = 0
  while true:
    let paths = run.take(4096)
    if paths.len > 0:
      for path in paths:
        addFile(output.buf, path, opts.nullTerminated, prefix)
        output.sendIfFull()
      output.send()
      inc listed, paths.len
      if output.error != 0:
        run.stop()
        # Files being read when the output closed still report their
        # errors, which keep the exit code.
        discard run.settle(stopSettleMs)
        break
      continue
    if run.state() != rsRunning:
      break
    run.wait()
  finishRun(run.warnings(), run.diagnostics(), errFile, listed)

proc searchOneFile(
    opts: CliOptions, output: Output, errFile: File, input: File = nil
): int =
  ## Searches a file given as PATH, or `input` when it is not nil. rg prints
  ## no file name for one, so nothing needs a walk; a binary file reports its
  ## matches instead of lines.
  var searcher: Searcher
  try:
    searcher = newSearcher(opts.search)
  except PatternError as error:
    report(errFile, "sb: " & error.msg)
    return exitError
  let format = hitFormat(opts, showPath = false, prefix = "")
  var hits: seq[LineHit]
  var diagnostics: seq[Diagnostic]
  var hadDiagnostic = false
  var printed = false
  var noteOffset = -1
  # rg maps a regular file into memory unless it starts with a byte order
  # mark, and then looks for a NUL only in its first 64 KiB. Other files it
  # reads in chunks and checks each of them. On macOS it never maps a file.
  # A FIFO, a device or a socket named as PATH is read as a stream, one read
  # at a time, so a line is searched as soon as it arrives. Unlike standard
  # input, it is read without an 8 KiB buffer in front.
  var regular = false
  var special = false
  if input == nil:
    when defined(posix):
      var info: Stat
      if stat(opts.root.cstring, info) == 0:
        regular = S_ISREG(info.st_mode)
        special = not regular and not S_ISDIR(info.st_mode)
    else:
      try:
        regular = getFileInfo(opts.root).kind == pcFile
      except OSError:
        discard
  let mapped = when defined(macosx): false else: regular
  # Whether the file is read in chunks; the byte order mark is known only
  # once the search has read the file's start.
  template chunked(): bool =
    not mapped or searcher.bom

  let flush: HitFlusher = proc(
      batch: var seq[LineHit], diags: var seq[Diagnostic]
  ): bool =
    if batch.len > 0:
      # As in rg, a file that is binary from the start prints only a note
      # about its matches. A mapped file is binary from the start when its
      # first 64 KiB hold a NUL; otherwise it prints its lines until a
      # matching line holds a NUL, and then ends with a note about that NUL.
      # A file read in chunks is binary from the start when it printed
      # nothing before its first NUL chunk; otherwise its first match from
      # that chunk on ends it with a note about the first NUL.
      let fromStart =
        searcher.binary and
        (if chunked(): not printed
        else: searcher.binaryOffset < defaultChunkSize)
      if not opts.count and not fromStart:
        if searcher.binary and chunked():
          noteOffset = searcher.binaryOffset
        elif searcher.binary and searcher.hitNulOffset >= 0:
          noteOffset = searcher.hitNulOffset
        else:
          for hit in batch:
            output.put("", hit, format)
          output.send()
          printed = true
      batch.setLen(0)
    for message in diags:
      report(errFile, "sb: " & $message)
      hadDiagnostic = true
    diags.setLen(0)
    output.error == 0 and noteOffset < 0
  # One hit at a time, so a line from a chunk before the first NUL is
  # already printed when the file turns out to be binary. A count prints
  # nothing until the end, so it needs no flush on the way.
  let flushAt = if opts.count: 0 else: 1
  if input != nil:
    # rg reads standard input through an 8 KiB buffer, so its first chunk
    # ends in the first 8 KiB when they hold a newline: a line printed from
    # it stays printed when a later chunk holds a NUL. A FIFO given as PATH
    # is read without that buffer.
    discard searchStream(
      searcher,
      input,
      "<stdin>",
      hits,
      diagnostics,
      maxHits = opts.search.maxHits,
      allowBinary = true,
      flush = flush,
      flushAt = flushAt,
      bufferSize = stdinBufferSize,
    )
  elif special:
    var file: File
    if open(file, opts.root):
      try:
        discard searchStream(
          searcher,
          file,
          opts.root,
          hits,
          diagnostics,
          maxHits = opts.search.maxHits,
          allowBinary = true,
          flush = flush,
          flushAt = flushAt,
        )
      finally:
        close(file)
    else:
      diagnostics.add "unable to read '" & opts.root & "': " &
        osErrorMsg(osLastError()).strip(leading = false)
  else:
    discard searchFile(
      searcher,
      opts.root,
      opts.root,
      hits,
      diagnostics,
      maxHits = opts.search.maxHits,
      allowBinary = true,
      flush = flush,
      flushAt = flushAt,
    )
  discard flush(hits, diagnostics)
  if opts.count:
    if searcher.hitsProduced > 0:
      addCount(output.buf, format, opts.root, searcher.hitsProduced)
      output.send()
  elif searcher.binary and searcher.hitsProduced > 0 and (
    # Like rg, a file read in chunks ends with the note whenever it matched
    # and held a NUL, even when no match came after that NUL. A mapped file
    # looks for a NUL past its first 64 KiB only in matching lines.
    noteOffset >= 0 or not printed or chunked()
  ):
    let offset = if noteOffset >= 0: noteOffset else: searcher.binaryOffset
    writing(output):
      output.file.writeLine "binary file matches (found \"\\0\" byte " & "around offset " &
        $offset & ")"
  if hadDiagnostic:
    exitError
  elif searcher.hitsProduced == 0:
    exitNoFiles
  else:
    QuitSuccess

when defined(windows):
  const
    fileTypeDisk = 0x0001'i32
    fileTypePipe = 0x0003'i32

  proc getFileType(
    handle: Handle
  ): int32 {.importc: "GetFileType", stdcall, dynlib: "kernel32", sideEffect.}

  type FileNameInfo = object
    ## FILE_NAME_INFO with room for a name of MAX_PATH characters.
    bytes: int32
    name: array[MAX_PATH, uint16]

  proc msysPty(handle: Handle): bool =
    ## Tells a pipe that stands for an MSYS2 or Cygwin terminal, as mintty
    ## gives Git Bash. Its name looks like `\msys-<id>-pty0-from-master`;
    ## this is the test of Rust's `is_terminal`, which rg uses.
    const fileNameInfoClass = 2'i32
    var info: FileNameInfo
    if getFileInformationByHandleEx(
      handle, fileNameInfoClass, addr info, int32(sizeof(info))
    ) == 0:
      return false
    var name = newString(min(int(info.bytes) div 2, MAX_PATH))
    for i in 0 ..< name.len:
      # The parts looked for are ASCII, so other characters need no decoding.
      let unit = info.name[i]
      name[i] =
        if unit < 0x80:
          char(unit)
        else:
          '?'
    ("msys-" in name or "cygwin-" in name) and "-pty" in name

proc readableInput(input: File): bool =
  ## rg's test for searching standard input when no PATH is given: it is a
  ## file, a FIFO or a socket, not a terminal or a device. On Windows it is a
  ## file or a pipe, which covers a socket too, but not the pipe of an MSYS2
  ## or Cygwin terminal.
  if input == nil:
    return false
  when defined(posix):
    var info: Stat
    if fstat(getFileHandle(input), info) != 0:
      return false
    S_ISREG(info.st_mode) or S_ISFIFO(info.st_mode) or S_ISSOCK(info.st_mode)
  elif defined(windows):
    let handle = getOsFileHandle(input)
    let kind = getFileType(handle)
    kind == fileTypeDisk or (kind == fileTypePipe and not msysPty(handle))
  else:
    false

proc terminalOutput(output: File): bool =
  ## Tells whether `output` is a terminal. On Windows this also sees the pipe
  ## of an MSYS2 or Cygwin terminal, which `isatty` alone does not.
  when defined(windows):
    let handle = getOsFileHandle(output)
    isatty(output) or (getFileType(handle) == fileTypePipe and msysPty(handle))
  else:
    isatty(output)

proc runSearch(opts: CliOptions, output: Output, errFile: File, input: File): int =
  var opts = opts
  let stdinOnly =
    input != nil and (if opts.rootGiven: opts.root == "-"
    else: readableInput(input))
  # As in rg, a terminal turns line numbers on unless only standard input
  # is searched.
  opts.lineNumber = lineNumbers(opts, not stdinOnly and terminalOutput(output.file))
  if stdinOnly:
    return searchOneFile(opts, output, errFile, input)
  let root = opts.root
  if not dirExists(root):
    if fileRoot(root):
      return searchOneFile(opts, output, errFile)
    report(errFile, "sb: " & root & ": " & rootError(root))
    return exitError

  let workers = newPool(threadCount(opts))
  var run: SearchRun
  try:
    run = startSearch(workers, root, opts.walk, opts.search)
  except PatternError as error:
    report(errFile, "sb: " & error.msg)
    return exitError
  # Like rg: paths are relative to the root only when no PATH was given.
  let prefix =
    if opts.rootGiven:
      rootPrefix(root)
    else:
      ""
  let format = hitFormat(opts, showPath = true, prefix = prefix)
  var found = 0
  while true:
    let groups = run.take(4096)
    if groups.len > 0:
      for group in groups:
        if opts.count:
          # A file's count comes in one group. rg counts nothing for a file
          # it stopped searching at a NUL, and does not take it as a match.
          if not group.binaryStop:
            inc found, group.count
          addCount(output.buf, format, group)
          output.sendIfFull()
        else:
          inc found, group.count
          output.put(group, format)
      output.send()
      if output.error != 0:
        run.stop()
        # Files being read when the output closed still report their
        # errors, which keep the exit code.
        discard run.settle(stopSettleMs)
        break
      continue
    if run.state() != rsRunning:
      break
    run.wait()
  finishRun(run.warnings(), run.diagnostics(), errFile, found)

proc cliRun(argv: openArray[string], output: Output, errFile: File, input: File): int =
  var opts: CliOptions
  try:
    opts = parseArgs(argv)
  except CliError as error:
    report(errFile, "sb: " & error.msg)
    report(errFile, "Try 'sb --help' for more information.")
    return exitUsage

  if opts.help:
    writing(output):
      output.file.write usageText
  elif opts.version:
    writing(output):
      output.file.writeLine "shirabe " & shirabeVersion
  elif opts.mode == cmNone:
    report(errFile, "sb: no mode given; use --files or a PATTERN")
    report(errFile, "Try 'sb --help' for more information.")
    return exitUsage
  elif opts.mode == cmFiles:
    return runFiles(opts, output, errFile)
  else:
    return runSearch(opts, output, errFile, input)

proc runFlushed(
    argv: openArray[string], outFile, errFile: File, inFile: File
): (int, cint) =
  ## Runs `argv` and flushes `outFile`, so an error in the last buffer
  ## counts like one while the run writes. Returns the exit code and the
  ## `errno` of the first failed write, -1 if that left `errno` at zero, or
  ## zero if none failed.
  let output = Output(file: outFile)
  let code = cliRun(argv, output, errFile, inFile)
  # `flushFile` drops the error unless built with nimPreviewCheckedFlush.
  if output.error == 0 and cFflush(outFile) != 0:
    output.error =
      if cErrno != 0:
        cErrno
      else:
        cint(-1)
  (code, output.error)

proc cliMain*(
    argv: openArray[string], outFile, errFile: File, inFile: File = nil
): int =
  ## Runs the command line in `argv` and returns its exit code. A write to
  ## `outFile` that fails stops the run, which still reports its diagnostics
  ## to `errFile`, and then raises `IOError`. A failed flush of `outFile`
  ## after the run also raises `IOError`. A failed write to `errFile` is
  ## dropped. `inFile` is the
  ## standard input a search reads for a PATH of `-`, or without a PATH when
  ## it is a file, a FIFO or a socket; nil gives the run none, and `-` is
  ## then a path like any other.
  let (code, error) = runFlushed(argv, outFile, errFile, inFile)
  if error != 0:
    raise newException(IOError, "write error: " & $cStrerror(error))
  code

proc runMain*(
    argv: openArray[string], outFile, errFile: File, inFile: File = nil
): int =
  ## `cliMain` plus rg's write-error handling. A closed pipe (`| head`, a
  ## pager that quit) ends the output quietly and keeps the exit code of what
  ## was done until then, so diagnostics still exit 2. Any other write error
  ## is reported and exits 2.
  let (code, error) = runFlushed(argv, outFile, errFile, inFile)
  result = code
  if error != 0 and error != cEPIPE:
    report(errFile, "sb: write error: " & $cStrerror(error))
    return exitError

proc main*() =
  quit(runMain(commandLineParams(), stdout, stderr, stdin))
