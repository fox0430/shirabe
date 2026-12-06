## Compares shirabe's search with rg's.
##
## Both sides report (path, line, column) triples with the 1-based byte
## column of rg's `--column`. Where the two differ in a file, the file is read
## to see whether it, or the differing line, falls under one of the
## exclusions; only the rest counts as a difference. Checking the
## differing files alone gives the same answer as screening every file first,
## and keeps a run over a large tree cheap.

import std/[algorithm, importutils, os, sets, strutils, tables, unicode]
from reni import Regex, RegexFlag, flags
from reni/leafgate import classHoldsFoldSource
from reni/types import NodeKind
from reni/unicode_utils import foldsUnevenly
import shirabe/[matcher, pool, searcher, walk]
import ./[oracle, searchrun]

export RgHit

type
  RgCase* = object
    pattern*: string
    fixed*: bool
    caseMode*: CaseMode
    crlf*: bool

  Excluded* = tuple[path: string, reason: string]

  HitDiff* = object
    missing*: seq[RgHit] ## rg reports these and shirabe does not
    unexpected*: seq[RgHit] ## shirabe reports these and rg does not
    excluded*: seq[Excluded]
      ## Differing files, or `path:line` for single lines, kept out

const
  insideCrlfLineEnd* = "rg matched inside the CRLF line end"
  strayContinuationBoundary* = "rg put \\B past a stray continuation byte"
    ## The reasons given for single lines kept out by `compareHits`.

proc `$`*(c: RgCase): string =
  result = c.pattern.escape
  if c.fixed:
    result.add " -F"
  case c.caseMode
  of cmSensitive:
    discard
  of cmInsensitive:
    result.add " -i"
  of cmSmart:
    result.add " -S"
  if c.crlf:
    result.add " --crlf"

proc rgArgs*(c: RgCase): seq[string] =
  ## The rg options that mean what the case's search options mean.
  if c.fixed:
    result.add "-F"
  case c.caseMode
  of cmSensitive:
    result.add "-s"
  of cmInsensitive:
    result.add "-i"
  of cmSmart:
    result.add "-S"
  if c.crlf:
    result.add "--crlf"

proc searchOptions*(c: RgCase): SearchOptions =
  result = defaultSearchOptions(c.pattern)
  result.fixed = c.fixed
  result.caseMode = c.caseMode
  result.crlf = c.crlf

proc shirabeHits*(
    workers: Pool,
    root: string,
    c: RgCase,
    walk = defaultWalkOptions(),
    timeoutMs = drainTimeoutMs,
): SearchOutcome =
  ## Runs the search through the run handle, as moe does.
  var run = startSearch(workers, root, walk, searchOptions(c))
  drain(run, timeoutMs = timeoutMs)

proc triples*(hits: openArray[PathHit]): seq[RgHit] =
  ## The hits as rg reports them: the column turns 1-based.
  for hit in hits:
    result.add (hit.path, hit.line, hit.column + 1)

proc hasInlineFold(pattern: string): bool =
  ## Whether a flag group turns folding on: `(?i)`, `(?si)`, `(?i:...)`. An
  ## `i` after the `-` that turns folding off counts too, which only keeps
  ## more patterns out.
  var i = pattern.find("(?")
  while i >= 0:
    var j = i + 2
    while j < pattern.len and pattern[j] in {'a' .. 'z', 'A' .. 'Z', '-'}:
      if pattern[j] == 'i':
        return true
      inc j
    i = pattern.find("(?", i + 2)

proc smartCaseFolds(c: RgCase): bool =
  ## reni's own reading of smart case, taken off the compiled
  ## pattern: it folds when the pattern holds a literal and no uppercase
  ## one. `\x53` and `[A-Z]` are literals to it; `\S`, `\W` and `\p{Lu}`
  ## are not. A pattern reni refuses counts as folding, which only keeps more
  ## patterns out.
  try:
    let matcher = newMatcher(searchOptions(c))
    privateAccess(Matcher)
    RegexFlag.rfIgnoreCase in matcher.regex.flags
  except PatternError:
    true

proc foldsCase(c: RgCase): bool =
  ## Whether reni may compare letters without their case somewhere in the
  ## pattern: always under `-i`, under smart case when reni turns folding
  ## on, and in any mode inside a flag group with `i`.
  if c.caseMode == cmInsensitive or (not c.fixed and hasInlineFold(c.pattern)):
    return true
  c.caseMode == cmSmart and smartCaseFolds(c)

proc foldsUnevenlyInReni(c: RgCase): bool =
  ## Whether reni's compiled pattern holds something that can fold with a
  ## different number of characters, which rg never does: `(?i)strasse`
  ## finds `Straße` in reni only. The tree is read after reni has joined its
  ## literals, so `(?:s)s` and `s\x73` are the string `ss`. A character
  ## whose fold is several (`ß`, `ﬁ`, `İ`, written or escaped) and a bracket
  ## class holding one (`[ß]`) count too. Every node is read as if folding
  ## applied to it, and a pattern reni refuses counts; both only keep more
  ## patterns out.
  try:
    let matcher = newMatcher(searchOptions(c))
    privateAccess(Matcher)
    privateAccess(Regex)
    for node in matcher.regex.nodes:
      if node == nil:
        continue
      let uneven =
        case node.kind
        of NodeKind.nkString:
          foldsUnevenly(node.runes)
        of NodeKind.nkLiteral:
          foldsUnevenly([node.rune])
        of NodeKind.nkEscapedLiteral:
          foldsUnevenly([node.escapedRune])
        of NodeKind.nkCharClass:
          classHoldsFoldSource(node, {RegexFlag.rfIgnoreCase})
        else:
          false
      if uneven:
        return true
  except PatternError:
    return true

proc writesCode(pattern: string, code: int): bool =
  ## Whether an escape writes the character `code` by its number: `\x0a`,
  ## `\x{a}`, `\u000a`, `\u{a}`, `\U0000000a` or `\U{a}`. An escaped
  ## backslash (`\\x0a`) is skipped, since each escape takes the character
  ## after its backslash.
  var i = pattern.find('\\')
  while i >= 0 and i + 1 < pattern.len:
    let width =
      case pattern[i + 1]
      of 'x': 2
      of 'u': 4
      of 'U': 8
      else: 0
    if width > 0:
      let first = i + 2
      var digits = ""
      if first < pattern.len and pattern[first] == '{':
        let close = pattern.find('}', first)
        if close > first:
          digits = pattern[first + 1 ..< close]
      else:
        digits = pattern[first ..< min(first + width, pattern.len)]
      # Leading zeros are allowed in braces; past six digits no character
      # is left, and parseHexInt would wrap.
      let significant = digits.strip(trailing = false, chars = {'0'})
      if digits.len > 0 and digits.allCharsInSet(HexDigits) and significant.len <= 6 and
          parseHexInt("0" & significant) == code:
        return true
    i = pattern.find('\\', i + 2)

proc hasHighByteEscape(pattern: string): bool =
  ## A `\xHH` escape of a byte above 0x7F, which rg reads as one Latin-1
  ## letter and reni as part of a UTF-8 sequence.
  var i = pattern.find("\\x")
  while i >= 0:
    if i + 2 < pattern.len and pattern[i + 2] in {'8', '9', 'a' .. 'f', 'A' .. 'F'}:
      return true
    i = pattern.find("\\x", i + 2)

proc uncomparable*(c: RgCase): string =
  ## Why the pattern means different things to rg and reni,
  ## or an empty string when the two can be compared on it.
  let p = c.pattern
  if p.contains('\n') or (not c.fixed and (p.contains("\\n") or writesCode(p, 0x0A))):
    # `b|\n` passes rg (it folds the alternation into a class and drops the
    # newline) and fails reni; the other forms fail both.
    return "a newline in the pattern"
  if not c.fixed:
    if p.contains("\\b{"):
      return "\\b{...} is a different assertion in reni"
    if p.contains("[:"):
      return "POSIX classes differ"
    for possessive in ["*+", "++", "?+", "}+"]:
      if p.contains(possessive):
        return "possessive quantifiers exist only in reni"
    if p.contains("--") or p.contains("~~"):
      return "class set operations differ"
    if c.caseMode == cmSmart and hasHighByteEscape(p):
      return "smart case reads a UTF-8 byte escape differently"
  if foldsCase(c) and foldsUnevenlyInReni(c):
    return "reni alone folds a character with several"
  if c.crlf:
    if not c.fixed and p.contains("\\z"):
      return "\\z differs under crlf"
    if p.contains('\r') or (not c.fixed and (p.contains("\\r") or writesCode(p, 0x0D))):
      return "a carriage return in the pattern under crlf"
  ""

proc isUtf16(bytes: string): bool =
  bytes.len >= 2 and (
    (bytes[0] == '\xFF' and bytes[1] == '\xFE') or
    (bytes[0] == '\xFE' and bytes[1] == '\xFF')
  )

proc utf16HasNul(bytes: string): bool =
  var i = 2
  while i + 1 < bytes.len:
    if bytes[i] == '\0' and bytes[i + 1] == '\0':
      return true
    i += 2

proc hasCarriageReturnInLine(bytes: string): bool =
  ## A `\r` that is not part of a `\r\n` line end.
  var i = bytes.find('\r')
  while i >= 0:
    if i + 1 >= bytes.len or bytes[i + 1] != '\n':
      return true
    i = bytes.find('\r', i + 1)

proc searchedText(bytes: string): string =
  ## The text the search reads: UTF-16 decoded to UTF-8, a UTF-8 byte order
  ## mark dropped, anything else as it is.
  if not isUtf16(bytes):
    return
      if bytes.startsWith("\xEF\xBB\xBF"):
        bytes[3 .. ^1]
      else:
        bytes
  let little = bytes[0] == '\xFF'
  proc unitAt(i: int): int =
    if little:
      ord(bytes[i]) or (ord(bytes[i + 1]) shl 8)
    else:
      (ord(bytes[i]) shl 8) or ord(bytes[i + 1])

  var i = 2
  while i + 1 < bytes.len:
    let unit = unitAt(i)
    i += 2
    if unit in 0xD800 .. 0xDBFF and i + 1 < bytes.len and unitAt(i) in 0xDC00 .. 0xDFFF:
      result.add toUTF8(Rune(0x10000 + ((unit - 0xD800) shl 10) + (unitAt(i) - 0xDC00)))
      i += 2
    elif unit in 0xD800 .. 0xDFFF:
      result.add "\uFFFD"
    else:
      result.add toUTF8(Rune(unit))
  if i < bytes.len:
    result.add "\uFFFD"

proc exclusion*(bytes: string, c: RgCase): string =
  ## Why this whole file is kept out of the comparison for this case, or an
  ## empty string when it is compared. A line is kept out on its own only
  ## for rg's `\B` past a stray continuation byte (`strayContinuationLines`).
  if isUtf16(bytes):
    # rg looks for NUL in smaller pieces of a UTF-16 stream, so where it
    # stops depends on the piece.
    if utf16HasNul(bytes):
      return "UTF-16 with a NUL"
  if c.crlf and hasCarriageReturnInLine(searchedText(bytes)):
    return "a carriage return inside a line under crlf"
  ""

const
  carriedBufferStop* = "rg may stop at a later NUL with a buffer an earlier file grew"
  rgBufferCapacity* = 64 * 1024
    ## The size rg's line buffer starts at, before a long line grows it.

proc bufferStopLines*(bytes: string, nul, capacity: int): int =
  ## The number of lines rg searches in `bytes` before the read that meets
  ## the first NUL (at `nul`), with a line buffer of `capacity` bytes. rg
  ## reads a file's first three bytes alone to look for a byte order mark (a
  ## mark is dropped and asks for no read of its own), then asks for the room
  ## the buffer has left, the bytes carried past the last newline included.
  ## A read that brings no newline is followed by another before the lines
  ## are searched, and a full buffer grows to three times its size. The read
  ## that holds the NUL is not searched, nor are the bytes carried into it.
  doAssert nul in 0 ..< bytes.len
  var
    room = capacity
    start = 0 ## Where the bytes not yet searched begin.
    fin = 0 ## Where the bytes read so far end.
    first = true
  if bytes.startsWith("\xEF\xBB\xBF"):
    start = 3
    fin = 3
    first = false
  while true:
    if fin - start >= room:
      room *= 3
    let size =
      if first:
        3
      else:
        room - (fin - start)
    first = false
    let readEnd = min(fin + size, bytes.len)
    if nul < readEnd:
      break
    let nl = bytes.rfind('\n', fin, readEnd - 1)
    fin = readEnd
    if nl >= 0:
      start = nl + 1
  for i in 0 ..< start:
    if bytes[i] == '\n':
      inc result

proc carriedBufferStops(
    bytes: string, mine, other, mineSeen, otherSeen: HashSet[RgHit]
): bool =
  ## Whether rg's lines can be told apart from ours by the buffer alone. rg
  ## keeps the line buffer its searcher grew for a long line of an earlier
  ## file. Reading a later file in those larger pieces moves where every
  ## read begins, so the read that meets the first NUL can begin sooner or
  ## later than with a fresh buffer, and rg gives fewer or more lines than
  ## we do. Which file came before depends on the walk and the thread.
  ##
  ## We read with a fresh buffer, so we search exactly the lines
  ## `bufferStopLines` gives for it. rg's buffer has grown to that size times
  ## a power of three. Such a file is kept out when some grown size stops
  ## elsewhere, no hit of ours lies past our stop and none of rg's past its,
  ## and the two sides agree on every line both searched. `mineSeen` and
  ## `otherSeen` are the hits before any line was settled: a hit taken out
  ## since still shows that its side searched that line. UTF-16 files are
  ## left to `exclusion`.
  if isUtf16(bytes) or mine == other:
    return false
  let nul = bytes.find('\0')
  if nul < 0:
    return false
  let ours = bufferStopLines(bytes, nul, rgBufferCapacity)
  for hit in mineSeen:
    if hit.line > ours:
      return false
  var differing: seq[int]
  for hit in mine -+- other:
    differing.add hit.line
  var capacity = rgBufferCapacity
  # Past the file's size a larger buffer reads it the same way.
  while capacity < bytes.len and capacity <= high(int) div 3:
    capacity *= 3
    let theirs = bufferStopLines(bytes, nul, capacity)
    if theirs == ours:
      continue
    var fits = true
    for hit in otherSeen:
      if hit.line > theirs:
        fits = false
        break
    let both = min(ours, theirs)
    for line in differing:
      if line <= both:
        fits = false
        break
    if fits:
      return true
  false

proc byPath(hits: openArray[RgHit]): Table[string, HashSet[RgHit]] =
  for hit in hits:
    result.mgetOrPut(hit.path, initHashSet[RgHit]()).incl hit

proc lineSpan(text: string, line: int): tuple[first, last: int, terminated: bool] =
  ## Where the 1-based `line` lies in `text`, without its `\n`; `first` is
  ## -1 when the text has fewer lines.
  var first = 0
  for _ in 1 ..< line:
    let newline = text.find('\n', first)
    if newline < 0:
      return (-1, -1, false)
    first = newline + 1
  if first >= text.len:
    return (-1, -1, false)
  let newline = text.find('\n', first)
  if newline < 0:
    (first, text.len, false)
  else:
    (first, newline, true)

proc resolveMissingColumns(
    text, path: string,
    c: RgCase,
    mine: HashSet[RgHit],
    other: var HashSet[RgHit],
    excluded: var seq[Excluded],
) =
  ## rg reports a matching line without a column (`parseRgJson`) when its
  ## first match is empty and lies past the line's text. At the end of a
  ## file without a final newline (`$` on `abc`), that is a match at the end
  ## of the last line, which shirabe reports with its column. Under crlf,
  ## rg's CRLF mode still sees the `\r` of a `\r\n` line end, so an empty
  ## match can fall between the `\r` and the `\n` (`\B` on `c\r\n`);
  ## shirabe's search leaves that `\r` out of the line and never sees the
  ## spot, so such a line is kept out. Any other line without a column stays
  ## a difference.
  var hitLines = initHashSet[int]()
  for hit in mine:
    hitLines.incl hit.line
  var removed, added: seq[RgHit]
  for hit in other:
    if hit.column != 0:
      continue
    let span = lineSpan(text, hit.line)
    if span.first < 0:
      continue
    if not span.terminated:
      let atEnd: RgHit = (path, hit.line, span.last - span.first + 1)
      if atEnd in mine:
        removed.add hit
        added.add atEnd
    elif c.crlf and span.last > span.first and text[span.last - 1] == '\r' and
        hit.line notin hitLines:
      removed.add hit
      excluded.add (path & ":" & $hit.line, insideCrlfLineEnd)
  for hit in removed:
    other.excl hit
  for hit in added:
    other.incl hit

proc hasNotWordBoundary(pattern: string): bool =
  ## Whether the pattern holds the `\B` assertion. An escaped backslash takes
  ## the `B` as text (`\\B` is no assertion).
  var i = pattern.find('\\')
  while i >= 0 and i + 1 < pattern.len:
    if pattern[i + 1] == 'B':
      return true
    i = pattern.find('\\', i + 2)

proc leadingContinuationBytes(text: string, first, last: int): int =
  ## The number of continuation bytes that open `text[first ..< last]`.
  while first + result < last and ord(text[first + result]) in 0x80 .. 0xBF:
    inc result

proc strayContinuationLines(
    text: string, c: RgCase, mine, other: HashSet[RgHit]
): HashSet[int] =
  ## The lines kept out because rg's reading of the whole buffer steps back
  ## over the continuation bytes that open the line, finds the `\n` of the
  ## line before, and puts an empty `\B` just past them. reni reads the line
  ## as its own subject, so `\B` holds by no malformed byte there. Only `\B`
  ## can put an empty match at that spot, and rg steps back over at most
  ## three continuation bytes. The line is kept out whole, so a hit shirabe
  ## misses on it, or reports past the spot, does not count as a difference;
  ## rg's later submatches are no stand-in, since the match at the spot can
  ## eat into the next one.
  if c.fixed or not hasNotWordBoundary(c.pattern):
    return
  for hit in other - mine:
    if hit.line < 2:
      continue
    let span = lineSpan(text, hit.line)
    if span.first < 0:
      continue
    let run = leadingContinuationBytes(text, span.first, span.last)
    if run notin 1 .. 3 or hit.column != run + 1:
      continue
    # Keep the line out only while rg's match is the first on it: one reni
    # reports before that spot would be a difference of its own.
    var earlier = false
    for our in mine:
      if our.line == hit.line and our.column <= run + 1:
        earlier = true
        break
    if not earlier:
      result.incl hit.line

proc compareHits*(
    root: string,
    c: RgCase,
    ours, theirs: openArray[RgHit],
    skip: proc(path: string): bool = nil,
    carriedBuffers = false,
): HitDiff =
  ## Compares the two sides file by file. A file whose hits differ is read
  ## and kept out when `exclusion` names a reason. `skip` tells files to
  ## leave out without reading them (a file the tree changed under the run,
  ## say); they are reported as excluded too. The lists come back sorted.
  ##
  ## `carriedBuffers` keeps out a file rg may have read with a buffer an
  ## earlier file grew (`carriedBufferStops`). A tree is safe without it only
  ## when no file with a NUL can come after a line longer than rg's 64 KiB
  ## buffer: when it lacks either, or when rg reads in a fixed order
  ## (`--sort path`) that puts those files first.
  ##
  ## A differing line is kept out when rg reads a `\B` just past the
  ## continuation bytes that open it: rg sees the `\n` of the line before
  ## there, while reni reads the line as a subject of its own. See
  ## `strayContinuationLines`.
  let ourFiles = byPath(ours)
  let theirFiles = byPath(theirs)
  var paths = initHashSet[string]()
  for path in ourFiles.keys:
    paths.incl path
  for path in theirFiles.keys:
    paths.incl path
  for path in paths:
    var mine = ourFiles.getOrDefault(path)
    var other = theirFiles.getOrDefault(path)
    if mine == other:
      continue
    if skip != nil and skip(path):
      result.excluded.add (path, "skipped")
      continue
    var bytes: string
    try:
      bytes = readFile(root / path)
    except IOError as error:
      result.excluded.add (path, "unreadable for the check: " & error.msg)
      continue
    let reason = exclusion(bytes, c)
    if reason.len > 0:
      result.excluded.add (path, reason)
      continue
    let text = searchedText(bytes)
    let lineExclusions = result.excluded.len
    resolveMissingColumns(text, path, c, mine, other, result.excluded)
    if mine == other:
      continue
    let stray = strayContinuationLines(text, c, mine, other)
    if stray.len > 0:
      var dropped = initHashSet[RgHit]()
      for hit in mine:
        if hit.line in stray:
          dropped.incl hit
      for hit in other:
        if hit.line in stray:
          dropped.incl hit
      for hit in dropped:
        mine.excl hit
        other.excl hit
      for line in stray:
        result.excluded.add (path & ":" & $line, strayContinuationBoundary)
      if mine == other:
        continue
    if carriedBuffers and
        carriedBufferStops(
          bytes, mine, other, ourFiles.getOrDefault(path), theirFiles.getOrDefault(path)
        ):
      # The whole file is kept out, so its lines are not counted again.
      result.excluded.setLen(lineExclusions)
      result.excluded.add (path, carriedBufferStop)
      continue
    for hit in other - mine:
      result.missing.add hit
    for hit in mine - other:
      result.unexpected.add hit
  result.missing.sort()
  result.unexpected.sort()
  result.excluded.sort()
