## The lines the CLI prints for hits, in rg's `--no-heading` shape. A search
## run can print a file's hits on the job that found them (see
## `pool.startPrintedSearch`), so the thread that writes the output only
## copies bytes.

import ./searcher

type HitFormat* = object ## What goes before a hit's line, in rg's `--no-heading` shape.
  showPath*: bool ## A directory root prints the file of each hit
  prefix*: string ## The root as typed, when one was given
  lineNumber*: bool
  column*: bool ## Follows the line number when there is one
  nullTerminated*: bool
  crlf*: bool
    ## The terminator rg adds itself is `\r\n` instead of `\n`: after
    ## a hit that ends the file without one, and after a `-c` count

const sendSize* = 64 * 1024
  ## Bytes of output the CLI gathers before writing them. A matched line this
  ## long goes to the file as it is, so it is not held twice; a job leaves a
  ## group holding one unprinted for that reason (see
  ## `pool.startPrintedSearch`).

proc addPath*(buf: var string, format: HitFormat, path: string) =
  if format.showPath:
    buf.add format.prefix
    buf.add path
    buf.add(if format.nullTerminated: '\0' else: ':')

proc addBinaryStop*(buf: var string, format: HitFormat, path: string, nulOffset: int) =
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

proc addHitStart*(buf: var string, format: HitFormat, path: string, hit: LineHit) =
  ## Appends what comes before the text of a matched line.
  addPath(buf, format, path)
  if format.lineNumber:
    buf.addInt hit.line
    buf.add ':'
  if format.column:
    buf.addInt hit.column + 1
    buf.add ':'

proc addHitEnd*(buf: var string, format: HitFormat, hit: LineHit) =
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

proc addHit*(buf: var string, format: HitFormat, path: string, hit: LineHit) =
  ## Appends the line printed for `hit`, a line of `path`.
  addHitStart(buf, format, path, hit)
  buf.add hit.text
  addHitEnd(buf, format, hit)

const binaryStopSize = 120 ## Room for `addBinaryStop` without the prefix and path.

proc printedSize*(
    format: HitFormat, path: string, hits: openArray[LineHit], binaryStop: bool
): int =
  ## An upper bound of what `addHit` appends for `hits`, and `addBinaryStop`
  ## after them when `binaryStop` is set, so the buffer is sized once.
  let pathSize =
    if format.showPath:
      format.prefix.len + path.len + 2
    else:
      0
  var perLine = pathSize + 3 # the longest terminator is `\r\r\n`
  if format.lineNumber:
    perLine += 21
  if format.column:
    perLine += 21
  for hit in hits:
    result += perLine + hit.text.len
  if binaryStop:
    result += pathSize + binaryStopSize
