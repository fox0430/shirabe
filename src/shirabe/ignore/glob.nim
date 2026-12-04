## Parsing and matching of a single ignore pattern.

import std/[bitops, options, strutils]

type
  TailCheck = object ## A literal tail of a pattern, which must end any text it matches.
    at: int ## Where the tail starts; -1 when it holds a wildcard and proves nothing
    bytes: int ## Its length once its escapes are read
    never: bool ## It ends in a lone backslash, so it ends no text

  Prefilter = object
    ## What the checks before the matcher need to know of a pattern, found
    ## once when it is parsed instead of for every path.
    ready: bool ## Filled in; a pattern built by hand finds it per match
    never: bool ## An invalid bracket expression: the pattern matches nothing
    longStarRun: bool ## Some run of stars is wider than the matcher reads
    hasStar: bool
    tail: TailCheck ## The tail after the last run of stars
    slashTail: bool ## That run is a `**/`, which may also skip its slash
    skipTail: TailCheck ## The tail after that slash

  PatternShape = enum
    psMatcher ## Goes through the matcher
    psSuffix ## `*` and then a plain tail, matched against the last component
    psPrefix ## A plain head and then `*`, matched against the last component

  IgnorePattern* = object
    ## One parsed ignore rule. It holds no references, so walkers can share
    ## it read-only between threads.
    text*: string ## Pattern with escapes kept, without `!` or a trailing `/`
    negated*: bool ## `!` prefix: the pattern re-includes matching entries
    dirOnly*: bool ## Trailing `/`: the pattern matches directories only
    anchored*: bool ## Has a `/`: relative to the ignore file's directory
    literal*: bool
      ## `text` holds no wildcard or escape, so a match is a plain compare.
      ## The parser and `withText` keep it in step with `text`; left false,
      ## the pattern goes through the matcher, which gives the same verdict.
    shape: PatternShape
      ## Set with `literal`. A `*.o` or `build*` without `/` matches one
      ## component, which a compare decides; left `psMatcher`, the matcher
      ## gives the same verdict.
    prefilter: Prefilter ## Set with `literal`

  MatchVerdict* = enum
    mvNo ## The pattern does not match
    mvYes ## The pattern matches
    mvOutOfWork ## The path's matcher work ran out before the pattern was decided

  ClassResult = object
    valid: bool
    matched: bool
    next: int

proc byteAt(s: string, i: int): char =
  if i >= 0 and i < s.len:
    s[i]
  else:
    '\0'

proc isAlpha(ch: char): bool =
  ch in {'a' .. 'z', 'A' .. 'Z'}

proc isDigit(ch: char): bool =
  ch in {'0' .. '9'}

proc classChar(name: string, ch: char): tuple[known, matched: bool] =
  ## Matches one byte against a POSIX character class name.
  result.known = true
  case name
  of "alnum":
    result.matched = ch.isAlpha or ch.isDigit
  of "alpha":
    result.matched = ch.isAlpha
  of "blank":
    result.matched = ch == ' ' or ch == '\t'
  of "cntrl":
    result.matched = ch <= '\x1F' or ch == '\x7F'
  of "digit":
    result.matched = ch.isDigit
  of "graph":
    result.matched = ch in {'\x21' .. '\x7E'}
  of "lower":
    result.matched = ch in {'a' .. 'z'}
  of "print":
    result.matched = ch in {'\x20' .. '\x7E'}
  of "punct":
    result.matched = ch in {'\x21' .. '\x7E'} and not ch.isAlpha and not ch.isDigit
  of "space":
    # git's sane_ctype isspace: no vertical tab or form feed.
    result.matched = ch in {' ', '\t', '\n', '\r'}
  of "upper":
    result.matched = ch in {'A' .. 'Z'}
  of "xdigit":
    result.matched = ch.isDigit or ch in {'a' .. 'f', 'A' .. 'F'}
  else:
    result.known = false

proc matchClass(pattern: string, start: int, ch: char): ClassResult =
  ## Matches `ch` against the bracket expression at `pattern[start]`.
  ## An unterminated or malformed expression makes the whole match fail,
  ## as it does in git.
  var i = start + 1
  var pc = byteAt(pattern, i)
  if pc == '^':
    pc = '!'
  let negated = pc == '!'
  if negated:
    inc i
    pc = byteAt(pattern, i)

  var prev = '\0'
  var matched = false
  while true:
    if pc == '\0':
      return ClassResult(valid: false)
    case pc
    of '\\':
      inc i
      pc = byteAt(pattern, i)
      if pc == '\0':
        return ClassResult(valid: false)
      if ch == pc:
        matched = true
    of '-':
      if prev != '\0' and byteAt(pattern, i + 1) != '\0' and
          byteAt(pattern, i + 1) != ']':
        inc i
        pc = byteAt(pattern, i)
        if pc == '\\':
          inc i
          pc = byteAt(pattern, i)
          if pc == '\0':
            return ClassResult(valid: false)
        if prev <= ch and ch <= pc:
          matched = true
        pc = '\0'
      elif ch == pc:
        matched = true
    of '[':
      if byteAt(pattern, i + 1) == ':':
        let nameStart = i + 2
        i = nameStart
        while true:
          pc = byteAt(pattern, i)
          if pc == '\0' or pc == ']':
            break
          inc i
        if pc == '\0':
          return ClassResult(valid: false)
        if i - nameStart - 1 < 0 or byteAt(pattern, i - 1) != ':':
          # Not a class name; the `[` is an ordinary member.
          i = nameStart - 2
          pc = '['
          if ch == pc:
            matched = true
        else:
          let name = pattern[nameStart ..< i - 1]
          let cls = classChar(name, ch)
          if not cls.known:
            return ClassResult(valid: false)
          if cls.matched:
            matched = true
          pc = '\0'
      elif ch == pc:
        matched = true
    else:
      if ch == pc:
        matched = true

    prev = pc
    inc i
    pc = byteAt(pattern, i)
    if pc == ']':
      inc i
      break

  result.valid = true
  result.next = i
  result.matched = (matched != negated) and ch != '/'

proc classMembers*(pattern: string, start: int, members: var set[char]): int =
  ## Reads the bracket expression at `pattern[start]` into the bytes it
  ## matches and returns the position just past it, or -1 when it is
  ## malformed and so makes the whole pattern fail.
  members = {}
  for ch in '\1' .. '\xFF':
    let cls = matchClass(pattern, start, ch)
    if not cls.valid:
      return -1
    if cls.matched:
      members.incl ch
    result = cls.next
  # `\0` is left out: no path holds one.

proc isStarStarAtSegmentBoundary*(pattern: string, start, after: int): bool =
  ## `start` is the first `*` of a run and `after` the position after it.
  if after - start < 2:
    return false
  if start > 0 and pattern[start - 1] != '/':
    return false
  after >= pattern.len or pattern[after] == '/' or
    (pattern[after] == '\\' and byteAt(pattern, after + 1) == '/')

const InlineWords = 8
  ## A pattern whose states fit in this many words keeps them in a `StateSet`
  ## on the stack. Eight words hold 512 states, which covers patterns up to
  ## 255 bytes.

type
  StateSet = object
    ## A set of matcher states; entry states are pattern positions and the
    ## states after `pattern.len + 1` belong to stars that are consuming input.
    nwords: int
    words: array[InlineWords, uint64]

  SparseSet = object
    ## A `StateSet` for a longer pattern. A long pattern has few of its states
    ## live at once, so the members are also listed, and a byte reads and
    ## clears those instead of every word of the set.
    bits: seq[uint64]
    members: seq[int32]

proc initSet(s: var StateSet, nwords: int) =
  assert nwords <= InlineWords
  s.nwords = nwords
  for i in 0 ..< nwords:
    s.words[i] = 0

proc clear(s: var StateSet) =
  for i in 0 ..< s.nwords:
    s.words[i] = 0

proc setBit(s: var StateSet, i: int) {.inline.} =
  s.words[i shr 6] = s.words[i shr 6] or (1'u64 shl (i and 63))

proc bitSet(s: StateSet, i: int): bool {.inline.} =
  (s.words[i shr 6] and (1'u64 shl (i and 63))) != 0

proc nextBit(s: StateSet, start: int): int =
  ## The first set bit at or after `start`, or -1.
  var w = start shr 6
  if w >= s.nwords:
    return -1
  var bits = s.words[w] and (high(uint64) shl (start and 63))
  while true:
    if bits != 0:
      return w * 64 + countTrailingZeroBits(bits)
    inc w
    if w >= s.nwords:
      return -1
    bits = s.words[w]

proc isEmpty(s: StateSet): bool =
  nextBit(s, 0) < 0

proc initSet(s: var SparseSet, nwords: int) =
  s.bits = newSeq[uint64](nwords)
  s.members = @[]

proc clear(s: var SparseSet) =
  for i in s.members:
    s.bits[i shr 6] = 0
  s.members.setLen(0)

proc bitSet(s: SparseSet, i: int): bool {.inline.} =
  (s.bits[i shr 6] and (1'u64 shl (i and 63))) != 0

proc setBit(s: var SparseSet, i: int) {.inline.} =
  if not bitSet(s, i):
    s.bits[i shr 6] = s.bits[i shr 6] or (1'u64 shl (i and 63))
    s.members.add int32(i)

proc isEmpty(s: SparseSet): bool =
  s.members.len == 0

proc clear(s: var uint64) {.inline.} =
  s = 0

proc setBit(s: var uint64, i: int) {.inline.} =
  s = s or (1'u64 shl i)

proc bitSet(s: uint64, i: int): bool {.inline.} =
  (s and (1'u64 shl i)) != 0

proc nextBit(s: uint64, start: int): int {.inline.} =
  if start >= 64:
    return -1
  let bits = s and (high(uint64) shl start)
  result =
    if bits == 0:
      -1
    else:
      countTrailingZeroBits(bits)

proc isEmpty(s: uint64): bool =
  s == 0

template forStates(s: SparseSet, lo, hi: int, state, body: untyped) =
  ## Runs `body` for each state in `lo ..< hi`, including those `body` adds.
  ## Callers add states only above the one they are on or outside the range,
  ## where this and the other sets' `forStates` visit the same states.
  var at = 0
  while at < s.members.len:
    let state {.inject.} = int(s.members[at])
    if state >= lo and state < hi:
      body
    inc at

template forStates(s: StateSet | uint64, lo, hi: int, state, body: untyped) =
  ## Runs `body` for each state in `lo ..< hi`, including those `body` adds
  ## above the state it is on. A state added below it is not visited.
  var next = nextBit(s, lo)
  while next >= 0 and next < hi:
    let state {.inject.} = next
    body
    next = nextBit(s, state + 1)

when defined(shirabeTestHooks):
  var starRunScans* {.threadvar.}: int
    ## Characters read while scanning star runs, for tests.

  var bytesWalked* {.threadvar.}: int ## Text bytes the matcher looked at, for tests.

  var sparseStates* {.threadvar.}: bool
    ## Has the matcher keep every pattern's states in a `SparseSet`, so tests
    ## can compare it with the other sets on short patterns.

const StarRunLimit = 2
  ## A run of stars this long is the widest the matcher distinguishes; longer
  ## runs carry no extra meaning and are collapsed before matching.

proc starEnd(pattern: string, start: int): int =
  result = start + 1
  while result < pattern.len and pattern[result] == '*':
    inc result
  when defined(shirabeTestHooks):
    starRunScans += result - start

proc starCrossesSlash(pattern: string, start: int): bool =
  isStarStarAtSegmentBoundary(pattern, start, starEnd(pattern, start))

type TailVerdict = enum
  tvUnknown ## The tail is not a plain literal; leave the decision to the matcher
  tvNo
  tvYes

proc tailAt(pattern: string, at: int): TailCheck =
  ## Reads the pattern tail starting at `at`.
  result.at = at
  var p = at
  while p < pattern.len:
    case pattern[p]
    of '\\':
      if p + 1 >= pattern.len:
        return TailCheck(at: -1, never: true)
      inc result.bytes
      p += 2
    of '?', '*', '[':
      return TailCheck(at: -1)
    else:
      inc result.bytes
      inc p

proc endsText(
    pattern: string, tail: TailCheck, text: string, tstart: int
): TailVerdict =
  ## Whether a literal pattern tail ends the text.
  if tail.never:
    return tvNo
  if tail.at < 0:
    return tvUnknown
  if text.len - tail.bytes < tstart:
    return tvNo
  var t = text.len - tail.bytes
  var p = tail.at
  while p < pattern.len:
    var c = pattern[p]
    if c == '\\':
      inc p
      c = pattern[p]
    if c != text[t]:
      return tvNo
    inc p
    inc t
  tvYes

proc prefilterOf(pattern: string, start: int): Prefilter =
  ## Finds the last run of stars and the tails after it, and whether a
  ## bracket expression is invalid, scanning from `start`.
  result.ready = true
  var star = -1
  var p = start
  while p < pattern.len:
    case pattern[p]
    of '\\':
      p += 2
    of '[':
      let cls = matchClass(pattern, p, '\0')
      if not cls.valid:
        result.never = true
        return
      p = cls.next
    of '*':
      star = p
      p = starEnd(pattern, p)
      if p - star > StarRunLimit:
        result.longStarRun = true
    else:
      inc p
  if star < 0:
    return
  result.hasStar = true
  let e = starEnd(pattern, star)
  result.tail = tailAt(pattern, e)
  if e < pattern.len and pattern[e] == '/' and
      isStarStarAtSegmentBoundary(pattern, star, e):
    result.slashTail = true
    result.skipTail = tailAt(pattern, e + 1)

proc suffixMatches(
    pattern: string, filter: Prefilter, text: string, tstart: int
): bool =
  ## False when the literal tail after the last `*` cannot end the text. A
  ## pattern without stars, or with a wildcard in the tail, is left to the
  ## matcher. A `**/` may also skip its slash, so that tail is tried too.
  if filter.never:
    return false
  if not filter.hasStar:
    return true
  if filter.slashTail:
    case endsText(pattern, filter.skipTail, text, tstart)
    of tvYes:
      return true
    of tvNo:
      return endsText(pattern, filter.tail, text, tstart) != tvNo
    of tvUnknown:
      return true
  endsText(pattern, filter.tail, text, tstart) != tvNo

proc headStarts(pattern: string, start: int, text: string, tstart: int): TailVerdict =
  ## Compares the plain bytes before the first wildcard with the start of the
  ## text. Most anchored patterns name a directory first, so most paths are
  ## turned down here without the matcher. A pattern with no wildcard at all
  ## is decided: `tvYes` when it is the whole text.
  var p = start
  var t = tstart
  while p < pattern.len:
    var c = pattern[p]
    case c
    of '*', '?', '[':
      return tvUnknown
    of '\\':
      if p + 1 >= pattern.len:
        # A lone backslash at the end matches nothing.
        return tvNo
      inc p
      c = pattern[p]
    else:
      discard
    if t >= text.len or text[t] != c:
      return tvNo
    inc p
    inc t
  if t == text.len: tvYes else: tvNo

proc closeEps[T](pattern: string, s: var T, work: var int) =
  ## Adds the states reachable without consuming input. A star enters its
  ## consuming state explicitly, so `**/` skips a segment only before it has
  ## consumed anything. Each state visited takes a step of `work`.
  let plen = pattern.len
  forStates(s, plen + 1, high(int), m):
    dec work
    setBit(s, starEnd(pattern, m - (plen + 1)))
  forStates(s, 0, plen, p):
    dec work
    if pattern[p] == '*':
      let e = starEnd(pattern, p)
      setBit(s, e)
      if e < plen and pattern[e] == '/' and isStarStarAtSegmentBoundary(pattern, p, e):
        setBit(s, e + 1)

proc runNfa[T](
    pattern: string, text: string, tstart: int, cur, nxt: var T, work: var int
): MatchVerdict =
  ## Propagates the matcher states one text byte at a time. The work is bounded
  ## by the product of the pattern and text lengths and no recursion is used, so
  ## long `**/` chains neither exhaust the stack nor backtrack exponentially.
  ## Each byte is charged to `work` for the words of the state set, each state
  ## it advances or closes over and the bracket expressions those states
  ## read. A `SparseSet` does not read every word, but is charged for them
  ## all, so a match takes the same budget whichever set holds its states.
  ## Once `work` runs out before a byte, the match is left undecided.
  let plen = pattern.len
  let words = (2 * plen + 1 + 63) shr 6
  closeEps(pattern, cur, work)

  for i in tstart ..< text.len:
    when defined(shirabeTestHooks):
      inc bytesWalked
    if work <= 0:
      return mvOutOfWork
    work -= words
    let c = text[i]
    if isEmpty(cur):
      # No state is left, so no later byte can bring a match back.
      break
    clear(nxt)
    forStates(cur, 0, plen, p):
      dec work
      case pattern[p]
      of '*':
        if starCrossesSlash(pattern, p) or c != '/':
          setBit(nxt, plen + 1 + p)
      of '\\':
        if p + 1 < plen and pattern[p + 1] == c:
          setBit(nxt, p + 2)
      of '?':
        if c != '/':
          setBit(nxt, p + 1)
      of '[':
        let cls = matchClass(pattern, p, c)
        work -= (if cls.valid: cls.next else: plen) - p
        if cls.valid and cls.matched:
          setBit(nxt, cls.next)
      else:
        if pattern[p] == c:
          setBit(nxt, p + 1)
    forStates(cur, plen + 1, high(int), m):
      dec work
      let star = m - (plen + 1)
      if starCrossesSlash(pattern, star) or c != '/':
        setBit(nxt, m)
    swap(cur, nxt)
    closeEps(pattern, cur, work)

  if bitSet(cur, plen): mvYes else: mvNo

proc collapseStarRuns(pattern: string): string =
  ## Copies `pattern`, replacing runs of more than two stars by `**`. A run
  ## carries no meaning beyond `**`, and short runs keep the scans in the
  ## matcher constant instead of proportional to the run.
  result = newStringOfCap(pattern.len)
  var i = 0
  while i < pattern.len:
    case pattern[i]
    of '\\':
      result.add pattern[i]
      if i + 1 < pattern.len:
        result.add pattern[i + 1]
      i += 2
    of '[':
      let cls = matchClass(pattern, i, '\0')
      if not cls.valid:
        result.add '['
        inc i
      else:
        result.add pattern[i ..< cls.next]
        i = cls.next
    of '*':
      let e = starEnd(pattern, i)
      if e - i > StarRunLimit:
        result.add "**"
      else:
        result.add pattern[i ..< e]
      i = e
    else:
      result.add pattern[i]
      inc i

const
  maxMatchPatternBytes = 1 shl 20
    ## Longest wildcard pattern the matcher reads. A longer one never
    ## matches; an ignore line this long is dropped before it is parsed.
  maxMatchWork = 32 * 1024 * 1024
    ## Most pattern-byte x text-byte steps one wildcard match may take. A
    ## pair past this never matches, so a hostile pattern cannot hold a
    ## walker. A literal pattern is a plain compare and has no such limit.

when defined(shirabeTestHooks):
  var matchWorkLimit* {.threadvar.}: int
    ## Lowers `maxMatchWork` for tests; zero keeps the built-in limit.

proc matchLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if matchWorkLimit > 0: matchWorkLimit else: maxMatchWork
  else:
    maxMatchWork

proc overMatchBudget(patternLen, textLen: int): bool {.inline.} =
  ## True when matching a pattern of `patternLen` bytes against `textLen`
  ## bytes would read more than the matcher allows.
  if patternLen > maxMatchPatternBytes:
    return true
  let text = if textLen > 0: textLen else: 1
  patternLen > matchLimit() div text

proc matchNfa(
    pattern: string,
    pstart: int,
    text: string,
    tstart: int,
    work: var int,
    filter: Prefilter,
): MatchVerdict =
  ## `filter` is `prefilterOf(pattern, pstart)`.
  if pstart >= pattern.len:
    return if tstart >= text.len: mvYes else: mvNo
  if overMatchBudget(pattern.len - pstart, text.len - tstart):
    return mvNo
  case headStarts(pattern, pstart, text, tstart)
  of tvNo:
    return mvNo
  of tvYes:
    return mvYes
  of tvUnknown:
    discard
  if not suffixMatches(pattern, filter, text, tstart):
    return mvNo
  let pat =
    if filter.longStarRun:
      collapseStarRuns(pattern)
    else:
      pattern
  let plen = pat.len
  let nwords = ((2 * plen + 1) + 63) shr 6
  var sparse = nwords > InlineWords
  when defined(shirabeTestHooks):
    sparse = sparse or sparseStates
  if sparse:
    var cur, nxt: SparseSet
    initSet(cur, nwords)
    initSet(nxt, nwords)
    setBit(cur, pstart)
    result = runNfa(pat, text, tstart, cur, nxt, work)
  elif 2 * plen < 64:
    # Patterns this short fit their whole state set in one machine word.
    var cur = 1'u64 shl pstart
    var nxt: uint64
    result = runNfa(pat, text, tstart, cur, nxt, work)
  else:
    var cur, nxt: StateSet
    initSet(cur, nwords)
    initSet(nxt, nwords)
    setBit(cur, pstart)
    result = runNfa(pat, text, tstart, cur, nxt, work)

proc matchNfa(
    pattern: string, pstart: int, text: string, tstart: int, work: var int
): MatchVerdict =
  matchNfa(pattern, pstart, text, tstart, work, prefilterOf(pattern, pstart))

proc hasWildcard(pattern: string): bool =
  for ch in pattern:
    if ch in {'*', '?', '[', '\\'}:
      return true

proc wildmatch*(pattern, text: string): bool =
  ## Matches an ignore pattern against a slash-separated path. `*`, `?`, and
  ## bracket expressions do not cross `/`; `**` at a component boundary does.
  ## A wildcard pattern past the matcher's work limit does not match.
  if not hasWildcard(pattern):
    return pattern == text
  var work = high(int)
  matchNfa(pattern, 0, text, 0, work) == mvYes

proc patternStart(text: string): int =
  ## Where `matchWithin` starts reading a pattern: past a leading `/`.
  if text.len > 0 and text[0] == '/': 1 else: 0

proc isPlain(text: string, first, last: int): bool =
  ## True when `text[first .. last]` holds no wildcard, escape or `/`.
  for i in first .. last:
    if text[i] in {'*', '?', '[', '\\', '/'}:
      return false
  true

proc shapeOf(text: string): PatternShape =
  ## A pattern of one star at either end and plain bytes otherwise matches the
  ## last component, where the star cannot meet a `/`, so a compare decides it.
  if text.len == 0:
    psMatcher
  elif text[0] == '*' and isPlain(text, 1, text.high):
    psSuffix
  elif text[^1] == '*' and isPlain(text, 0, text.high - 1):
    psPrefix
  else:
    psMatcher

proc collapseStarStarSegments(text: string): string =
  ## Copies `text`, replacing a `**` segment followed by more `**` segments
  ## with one. Each matches any number of directories, so a chain matches
  ## what one does, while the matcher would keep a state for every link.
  if text.find("**/**") < 0:
    return text
  result = newStringOfCap(text.len)
  var i = 0
  while i < text.len:
    case text[i]
    of '\\':
      result.add text[i]
      if i + 1 < text.len:
        result.add text[i + 1]
      i += 2
    of '[':
      let cls = matchClass(text, i, '\0')
      if not cls.valid:
        result.add '['
        inc i
      else:
        result.add text[i ..< cls.next]
        i = cls.next
    of '*':
      let e = starEnd(text, i)
      result.add text[i ..< e]
      var next = e
      if isStarStarAtSegmentBoundary(text, i, e):
        # Skip each `/` and `**` segment that follows, as the matcher reads
        # them: a run of two or more stars between slashes or at the end.
        while next + 1 < text.len and text[next] == '/' and text[next + 1] == '*':
          let after = starEnd(text, next + 1)
          if not isStarStarAtSegmentBoundary(text, next + 1, after):
            break
          next = after
      i = next
    else:
      result.add text[i]
      inc i

proc parseLine(line: string, stop: int, isGlob = false): Option[IgnorePattern] =
  ## Parses `line[0 ..< stop]` as one pattern line. A glob also drops the
  ## backslash before its trailing `/`, as rg does.
  if line.len == 0 or line[0] == '#':
    return none(IgnorePattern)

  var stop = stop

  # Trailing spaces are ignored unless escaped; other trailing whitespace is
  # kept. A trailing backslash ends the scan without trimming anything.
  var lastSpace = -1
  var i = 0
  while i < stop:
    case line[i]
    of ' ':
      if lastSpace < 0:
        lastSpace = i
      inc i
    of '\\':
      inc i
      if i >= stop:
        lastSpace = -1
        break
      inc i
      lastSpace = -1
    else:
      lastSpace = -1
      inc i
  if lastSpace >= 0:
    stop = lastSpace

  var start = 0
  var negated = false
  if line[start] == '!':
    negated = true
    inc start

  var dirOnly = false
  var escapedSlash = false
  if start < stop and line[stop - 1] == '/':
    dirOnly = true
    dec stop
    if isGlob and start < stop and line[stop - 1] == '\\':
      escapedSlash = true
      dec stop

  if start >= stop:
    # rg keeps the empty glob left by `\/`, and it matches every directory.
    if escapedSlash:
      return some(
        IgnorePattern(
          text: "**",
          negated: negated,
          dirOnly: true,
          shape: shapeOf("**"),
          prefilter: prefilterOf("**", 0),
        )
      )
    return none(IgnorePattern)

  var anchored = false
  for j in start ..< stop:
    if line[j] == '/':
      anchored = true
      break

  # A glob keeps its text, since rg reads it with rules of its own.
  let text =
    if isGlob:
      line[start ..< stop]
    else:
      collapseStarStarSegments(line[start ..< stop])
  result = some(
    IgnorePattern(
      text: text,
      negated: negated,
      dirOnly: dirOnly,
      anchored: anchored,
      literal: not hasWildcard(text),
      shape: shapeOf(text),
      prefilter: prefilterOf(text, patternStart(text)),
    )
  )

proc withText*(pattern: IgnorePattern, text: string): IgnorePattern =
  ## A copy of `pattern` that matches `text` instead, with the same `!`,
  ## trailing `/` and anchoring.
  result = pattern
  result.text = text
  result.literal = not hasWildcard(text)
  result.shape = shapeOf(text)
  result.prefilter = prefilterOf(text, patternStart(text))

proc matcherBytes*(pattern: IgnorePattern): int =
  ## The bytes of `pattern` the matcher may track as states when it tries a
  ## path: none for one a compare decides, a literal or a `*.o` or `build*`
  ## without `/`, and its whole text otherwise, with long runs of stars
  ## counted as the `**` the matcher reads. A path's matcher work grows with
  ## these bytes, so a walk holds a path to a limit on their sum.
  if pattern.literal or (pattern.shape != psMatcher and not pattern.anchored):
    0
  elif pattern.prefilter.longStarRun:
    collapseStarRuns(pattern.text).len
  else:
    pattern.text.len

proc parseIgnoreLine*(line: string): Option[IgnorePattern] =
  ## Parses one ignore file line without its newline. Returns none for blank
  ## lines, comments, and lines that leave an empty pattern.
  var stop = line.len
  if stop > 0 and line[stop - 1] == '\r':
    dec stop
  # git reads the line as a C string, so a NUL ends it.
  let nul = line.find('\0')
  if nul >= 0 and nul < stop:
    stop = nul
  parseLine(line, stop)

proc parseGlobLine*(glob: string): Option[IgnorePattern] =
  ## Parses a glob given on its own, as `parseIgnoreLine` parses a line but
  ## keeping a trailing CR and any NUL, which rg reads as part of the glob.
  parseLine(glob, glob.len, isGlob = true)

proc cappedBytes(content: string, start, len: int): int =
  ## Bytes of the line `content[start ..< start + len]` that count against
  ## the line cap: none for a comment, and not the trailing spaces the
  ## parser drops.
  if len == 0 or content[start] == '#':
    return 0
  result = len
  while result > 0 and content[start + result - 1] == ' ':
    dec result
  if result < len:
    var slashes = 0
    while slashes < result and content[start + result - 1 - slashes] == '\\':
      inc slashes
    if slashes mod 2 == 1:
      # The last backslash escapes the first trailing space.
      inc result

proc parseIgnoreFileAtMost*(
    content: string,
    limit: int,
    patterns: var seq[IgnorePattern],
    maxLineBytes: int,
    tooLongLines: var int,
    maxRuleBytes: int,
    ruleBytes: var int,
): bool =
  ## Parses the bytes of an ignore file into an empty `patterns`. A UTF-8 BOM
  ## at the very start is skipped, and bytes that are not valid UTF-8 are
  ## kept as they are. Returns false, with the parse stopped, once the file
  ## holds more than `limit` patterns, or once the lines that make them come
  ## to more than `maxRuleBytes`. Those bytes are summed in `ruleBytes`, each
  ## line counted as the line cap counts it, with its newline; blank lines,
  ## comments and skipped lines count for nothing. A line longer than `maxLineBytes`, counted up to a NUL and
  ## without a trailing CR or the trailing spaces the parser drops, is skipped
  ## and counted in `tooLongLines`. A comment is never counted as too long.
  tooLongLines = 0
  ruleBytes = 0
  var start = 0
  if content.len >= 3 and content[0] == '\xEF' and content[1] == '\xBB' and
      content[2] == '\xBF':
    start = 3

  var i = start
  while i <= content.len:
    var lineEnd = i
    while lineEnd < content.len and content[lineEnd] != '\n':
      inc lineEnd
    # A trailing CR and the bytes after a NUL are not part of the line
    # `parseIgnoreLine` reads, and a comment or the trailing spaces it drops
    # make no pattern, so the cap does not count them.
    var lineLen = lineEnd - i
    if lineLen > 0 and content[lineEnd - 1] == '\r':
      dec lineLen
    if lineEnd > i:
      let nul = content.find('\0', i, lineEnd - 1)
      if nul >= 0 and nul - i < lineLen:
        lineLen = nul - i
    if lineLen > maxLineBytes and cappedBytes(content, i, lineLen) > maxLineBytes:
      inc tooLongLines
    else:
      let parsed = parseIgnoreLine(content[i ..< lineEnd])
      if parsed.isSome:
        ruleBytes += cappedBytes(content, i, lineLen) + ord(lineEnd < content.len)
        if patterns.len >= limit or ruleBytes > maxRuleBytes:
          return false
        patterns.add parsed.get
    i = lineEnd + 1
  true

proc parseIgnoreFileAtMost*(
    content: string, limit: int, patterns: var seq[IgnorePattern]
): bool =
  ## Parses the bytes of an ignore file into an empty `patterns`, as the
  ## line-limited overload does without a line limit.
  var tooLongLines, ruleBytes = 0
  parseIgnoreFileAtMost(
    content, limit, patterns, high(int), tooLongLines, high(int), ruleBytes
  )

proc parseIgnoreFile*(content: string): seq[IgnorePattern] =
  ## Parses the bytes of an ignore file, as `parseIgnoreFileAtMost` does
  ## without a limit.
  discard parseIgnoreFileAtMost(content, high(int), result)

when defined(shirabeTestHooks):
  var nameScanBytes* {.threadvar.}: int
    ## Path bytes `nameStart` has read, so tests can tell how often the
    ## matchers look for the last component.

proc nameStart*(path: string): int =
  ## Where the last component of a slash-separated path starts. A caller
  ## matching one path against many patterns finds it once and passes it to
  ## `matchWithin`, so the search is not repeated, uncounted, per pattern.
  result = path.rfind('/') + 1
  when defined(shirabeTestHooks):
    nameScanBytes += path.len - max(result - 1, 0)

proc matchWithin*(
    pattern: IgnorePattern,
    path: string,
    nameAt: int,
    isDir: bool,
    work: var int,
    start = 0,
): MatchVerdict =
  ## Matches against a slash-separated path relative to the directory of the
  ## ignore file. `nameAt` is where the last component of
  ## `path[start .. ^1]` begins. A pattern without `/`
  ## matches the last component only. A wildcard pattern and path beyond the
  ## matcher's work limit do not match. The steps the match takes are charged
  ## to `work`, the path's remaining matcher work: one to turn down a pattern
  ## without reading the path (an empty one, one for directories against a
  ## file, a literal of another length, or a `*.o` or `build*` whose plain
  ## part is longer than the last component), the pattern once for a compare or
  ## for the checks before the matcher, and then the matcher's steps. Once
  ## `work` runs out before the pattern is decided, the verdict is
  ## `mvOutOfWork`. A decided match may leave `work` below zero by the last
  ## byte it read. With no `work` left, even a pattern that could not match
  ## is `mvOutOfWork`. Only `path[start .. ^1]` is matched, as if it were the
  ## whole path, so a caller need not copy it; `start` must follow a `/` or
  ## begin the path.
  assert start >= 0 and start <= nameAt and nameAt <= path.len
  assert start == 0 or path[start - 1] == '/'
  if work <= 0:
    return mvOutOfWork

  var pstart = 0
  var tstart = start
  if pattern.anchored:
    if pattern.text.len > 0 and pattern.text[0] == '/':
      pstart = 1
  else:
    tstart = nameAt
  if pstart >= pattern.text.len or (pattern.dirOnly and not isDir):
    dec work
    return mvNo

  let plen = pattern.text.len - pstart
  if pattern.literal:
    # A plain compare reads no more than the pattern, so the matcher's
    # pattern x path limit does not apply.
    if path.len - tstart != plen:
      dec work
      return mvNo
    if plen > work:
      work = 0
      return mvOutOfWork
    work -= plen
    for i in pstart ..< pattern.text.len:
      if path[tstart + i - pstart] != pattern.text[i]:
        return mvNo
    return mvYes

  if overMatchBudget(plen, path.len - tstart):
    dec work
    return mvNo
  if pattern.shape != psMatcher and not pattern.anchored:
    # The star takes what the plain part leaves of the component, so the
    # part is compared at its end and charged as a literal is. An anchored
    # pattern, such as one `withText` made from a glob with `/`, matches from
    # the start of the path, where the star could not cross a `/`.
    let fixed = plen - 1
    let nameLen = path.len - tstart
    if nameLen < fixed:
      dec work
      return mvNo
    if plen > work:
      work = 0
      return mvOutOfWork
    work -= plen
    let at =
      if pattern.shape == psSuffix:
        path.len - fixed
      else:
        tstart
    let src =
      if pattern.shape == psSuffix:
        pstart + 1
      else:
        pstart
    for i in 0 ..< fixed:
      if path[at + i] != pattern.text[src + i]:
        return mvNo
    return mvYes
  # The checks before the matcher read the pattern once.
  if plen > work:
    work = 0
    return mvOutOfWork
  work -= plen
  if pattern.prefilter.ready:
    matchNfa(pattern.text, pstart, path, tstart, work, pattern.prefilter)
  else:
    matchNfa(pattern.text, pstart, path, tstart, work)

proc matchWithin*(
    pattern: IgnorePattern, path: string, isDir: bool, work: var int
): MatchVerdict =
  ## As the overload taking `nameAt`, finding the last component itself.
  ## That search is not charged to `work`; to match one path against many
  ## patterns, call `nameStart` once and use the other overload.
  matchWithin(pattern, path, nameStart(path), isDir, work)

proc matches*(pattern: IgnorePattern, path: string, isDir: bool): bool =
  ## As `matchWithin`, without a path budget; the per-pattern limit still
  ## applies.
  var work = high(int)
  matchWithin(pattern, path, isDir, work) == mvYes
