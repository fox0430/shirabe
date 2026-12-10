## Parsing and matching of a single ignore pattern.

import std/[bitops, hashes, options, strutils, tables]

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

  WordBits = object ## What the matcher needs of 64 tokens.
    stars: uint64 ## The star tokens, which consume any byte but `/`
    crossing: uint64 ## The stars that consume `/` too
    runs: uint64 ## The tokens a state may pass over without input
    anys: uint64 ## The `?` tokens
    classFrom: int32 ## The first class at or after the word

  Compiled = object
    ## What the matcher reads of a pattern, read once when it is parsed
    ## instead of for every path. A match charges `work` for the reading and
    ## the masks as if it read and built them itself, so the verdicts and
    ## their costs stay those of a match that reads the pattern.
    eager: bool ## The match reads the whole pattern first and walks registers
    count: int32 ## Tokens
    steps: int32 ## Reads of 64 tokens the pattern takes
    words: int32 ## Words of states, with the one for the end if it needs one
    bytes: int32 ## Pattern bytes the reads take in all
    groups: int32 ## Groups of bytes the masks are kept for
    id: int
      ## Tells this pattern from every other one compiled in the process, so
      ## a thread can keep its automaton (`DfaCache`). A copy reads the
      ## same, so it shares the id.
    data: seq[uint64]
      ## The parts below one after another, so a pattern holds one buffer.
      ## Empty when the pattern is not compiled.
      ## - The masks of each group, `words` to a group.
      ## - The `WordBits` of each word, from `bitsAt`.
      ## - The group of each byte, a `uint8` each, from `groupAt`: bytes
      ##   every token reads alike share the masks of a group.
      ## - What building the masks of each group charges up to each word,
      ##   an `int32` each and `words + 1` to a group, from `costsAt`: a word
      ##   costs itself, the classes it asks and the tokens of the group's
      ##   bytes it marks.
      ## - The pattern bytes each read takes, an `int32` each, from
      ##   `stepsAt`.
    bitsAt, groupAt, costsAt, stepsAt: int32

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
    compiled: Compiled
      ## Set with `literal` for a pattern the matcher reads. Left empty, the
      ## matcher reads the text instead and gives the same verdict and cost.

  MatchVerdict* = enum
    mvNo ## The pattern does not match
    mvYes ## The pattern matches
    mvOutOfWork ## The path's matcher work ran out before the pattern was decided

proc byteAt(s: string, i: int): char =
  if i >= 0 and i < s.len:
    s[i]
  else:
    '\0'

proc classNamed(name: string): tuple[known: bool, members: set[char]] =
  ## The bytes of a POSIX character class name, or not known.
  const
    alpha = {'a' .. 'z', 'A' .. 'Z'}
    digit = {'0' .. '9'}
    graph = {'\x21' .. '\x7E'}
  result.known = true
  case name
  of "alnum":
    result.members = alpha + digit
  of "alpha":
    result.members = alpha
  of "blank":
    result.members = {' ', '\t'}
  of "cntrl":
    result.members = {'\0' .. '\x1F', '\x7F'}
  of "digit":
    result.members = digit
  of "graph":
    result.members = graph
  of "lower":
    result.members = {'a' .. 'z'}
  of "print":
    result.members = graph + {' '}
  of "punct":
    result.members = graph - alpha - digit
  of "space":
    # git's sane_ctype isspace: no vertical tab or form feed.
    result.members = {' ', '\t', '\n', '\r'}
  of "upper":
    result.members = {'A' .. 'Z'}
  of "xdigit":
    result.members = digit + {'a' .. 'f', 'A' .. 'F'}
  else:
    result.known = false

proc classSet(
    pattern: string, start: int
): tuple[valid: bool, members: set[char], next: int] =
  ## Reads the bracket expression at `pattern[start]` into the bytes it
  ## matches and the position just past it. It never matches `/`. An
  ## unterminated or malformed expression is not valid and makes the whole
  ## pattern fail, as it does in git.
  var i = start + 1
  var pc = byteAt(pattern, i)
  if pc == '^':
    pc = '!'
  let negated = pc == '!'
  if negated:
    inc i
    pc = byteAt(pattern, i)

  var prev = '\0'
  var members: set[char]
  while true:
    if pc == '\0':
      return
    case pc
    of '\\':
      inc i
      pc = byteAt(pattern, i)
      if pc == '\0':
        return
      members.incl pc
    of '-':
      if prev != '\0' and byteAt(pattern, i + 1) != '\0' and
          byteAt(pattern, i + 1) != ']':
        inc i
        pc = byteAt(pattern, i)
        if pc == '\\':
          inc i
          pc = byteAt(pattern, i)
          if pc == '\0':
            return
        if prev <= pc:
          members.incl {prev .. pc}
        pc = '\0'
      else:
        members.incl pc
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
          return
        if i - nameStart - 1 < 0 or byteAt(pattern, i - 1) != ':':
          # Not a class name; the `[` is an ordinary member.
          i = nameStart - 2
          pc = '['
          members.incl pc
        else:
          let class = classNamed(pattern.substr(nameStart, i - 2))
          if not class.known:
            return
          members.incl class.members
          pc = '\0'
      else:
        members.incl pc
    else:
      members.incl pc

    prev = pc
    inc i
    pc = byteAt(pattern, i)
    if pc == ']':
      inc i
      break

  if negated:
    members = {'\0' .. '\xFF'} - members
  result = (valid: true, members: members - {'/'}, next: i)

proc classMembers*(pattern: string, start: int, members: var set[char]): int =
  ## Reads the bracket expression at `pattern[start]` into the bytes it
  ## matches and returns the position just past it, or -1 when it is
  ## malformed and so makes the whole pattern fail.
  let cls = classSet(pattern, start)
  if not cls.valid:
    members = {}
    return -1
  # `\0` is left out: no path holds one.
  members = cls.members - {'\0'}
  cls.next

proc isStarStarAtSegmentBoundary*(pattern: string, start, after: int): bool =
  ## `start` is the first `*` of a run and `after` the position after it.
  if after - start < 2:
    return false
  if start > 0 and pattern[start - 1] != '/':
    return false
  after >= pattern.len or pattern[after] == '/' or
    (pattern[after] == '\\' and byteAt(pattern, after + 1) == '/')

when defined(shirabeTestHooks):
  var starRunScans* {.threadvar.}: int
    ## Characters read while scanning star runs, for tests.

  var bytesWalked* {.threadvar.}: int ## Text bytes the matcher looked at, for tests.

  var compiledOff* {.threadvar.}: bool
    ## Makes the matcher read each pattern again, so tests can compare.

  var compiledRuns* {.threadvar.}: int ## Matches that read a compiled pattern.

  var dfaOff* {.threadvar.}: bool
    ## Makes the matcher step a compiled pattern's states itself instead of
    ## through its automaton, so tests can compare.

  var dfaRuns* {.threadvar.}: int ## Matches that ran on an automaton.

  var dfaStarts* {.threadvar.}: int ## Automata started.

  var dfaByteLimit* {.threadvar.}: int
    ## Lowers the bytes a thread keeps in its automata, so tests can fill
    ## them mid-match; zero keeps the built-in limit.

const StarRunLimit = 2
  ## A run of stars this long is the widest the matcher distinguishes; longer
  ## runs carry no extra meaning and are collapsed before matching.

proc starEnd(pattern: string, start: int): int =
  result = start + 1
  while result < pattern.len and pattern[result] == '*':
    inc result
  when defined(shirabeTestHooks):
    starRunScans += result - start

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
      let cls = classSet(pattern, p)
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

type
  TokenKind = enum
    tkByte ## One plain or escaped byte
    tkAny ## `?`
    tkClass ## A bracket expression
    tkStar ## A run of stars

  Token = object
    kind: TokenKind
    arg: int32
      ## The byte of a `tkByte`, and for a `tkStar` its `starCrosses` and
      ## `starSkips`
    sameByte: int32 ## For a `tkByte`, the next one of the same byte, or -1

  ByteSlot = object
    ## What a match has read and built for one byte. Entries left from an
    ## older match carry a stamp other than the match's.
    tokenStamp: uint32 ## Tells the two below of this match
    firstToken: int32 ## The first `tkByte` of the byte
    lastToken: int32 ## The last `tkByte` of the byte read so far
    maskStamp: uint32 ## Tells the four below of this match
    maskAt: int32 ## Where the mask of the byte starts in `vec`
    maskBuilt: int32 ## Its words built
    maskRoom: int32 ## Its words of room in `vec`
    maskSeen: int32 ## The last `tkByte` of the byte in the words built, or -1

  BitScratch = object
    ## The part of a pattern a match has read, and buffers the matcher reuses
    ## from one match to the next on a thread. The buffers only grow; the
    ## counts say how much of them this match holds.
    stamp: uint32 ## Tells the per-byte entries of this match from older ones
    pos: int ## Where the pattern is read up to
    done: bool ## The whole pattern is read
    tokens: seq[Token]
    count: int ## Tokens read
    bits: seq[WordBits]
    words: int ## Words read: one for each 64 tokens, and for the end state
    classes: seq[set[char]] ## The members of each `tkClass`, in pattern order
    classTokens: seq[int32] ## The token of each class
    classCount: int
    slots: array[char, ByteSlot]
    vec: seq[uint64] ## The masks of the bytes
    vecLen: int
    entry, star: seq[uint64] ## The states, when they do not fit in registers

const
  starCrosses = 1'i32 ## The run is a `**` that matches `/` too
  starSkips = 2'i32 ## The run is a `**/` that may also skip its slash
  eagerWords = 4
    ## The most words of states kept in registers. A pattern that surely fits
    ## them is read whole before the match; a longer one is read as far as
    ## its states reach.
  keptScratch = 1 shl 14
    ## The most tokens, or words of masks or classes, a thread keeps buffers
    ## for after a match

var bitScratch {.threadvar.}: BitScratch
var stepScratch {.threadvar.}: seq[int32]
  ## The pattern bytes of each read while a pattern is compiled

template room(buf: seq, n: int) =
  if buf.len < n:
    buf.setLen(max(n, 2 * buf.len))

proc addToken(s: var BitScratch, kind: TokenKind, arg = 0'i32) {.inline.} =
  room(s.tokens, s.count + 1)
  s.tokens[s.count] = Token(kind: kind, arg: arg, sameByte: -1)
  inc s.count

proc addByte(s: var BitScratch, c: char) {.inline.} =
  ## Adds a `tkByte` of `c`, linked after the last one of the same byte.
  let t = int32(s.count)
  s.addToken(tkByte, int32(c))
  let slot = s.slots[c].addr
  if slot.tokenStamp != s.stamp:
    slot.tokenStamp = s.stamp
    slot.firstToken = t
  else:
    s.tokens[slot.lastToken].sameByte = t
  slot.lastToken = t

proc addWord(s: var BitScratch, bits: WordBits) {.inline.} =
  room(s.bits, s.words + 1)
  s.bits[s.words] = bits
  inc s.words

proc readWord(s: var BitScratch, pattern: string, work: var int): bool =
  ## Reads the next 64 tokens of the pattern, or what is left of it, and adds
  ## their word, with a word for the end of the pattern if it starts one.
  ## False when the pattern can match nothing: a lone backslash ends it or a
  ## bracket expression is malformed. Every match goes through every token
  ## but the slash a `**/` skips, so either one fails the whole pattern. The
  ## bytes read are charged to `work`.
  let first = s.words * 64
  let plen = pattern.len
  let start = s.pos
  var bits = WordBits(classFrom: int32(s.classCount))
  var p = start
  while s.count < first + 64 and p < plen:
    let bit = 1'u64 shl (s.count - first)
    case pattern[p]
    of '*':
      let e = starEnd(pattern, p)
      var flags = 0'i32
      bits.stars = bits.stars or bit
      bits.runs = bits.runs or bit
      if isStarStarAtSegmentBoundary(pattern, p, e):
        flags = starCrosses
        bits.crossing = bits.crossing or bit
        if e < plen and pattern[e] == '/':
          flags = flags or starSkips
      s.addToken(tkStar, flags)
      p = e
    of '\\':
      if p + 1 >= plen:
        return false
      s.addByte(pattern[p + 1])
      p += 2
    of '?':
      bits.anys = bits.anys or bit
      s.addToken(tkAny)
      inc p
    of '[':
      let cls = classSet(pattern, p)
      if not cls.valid:
        return false
      room(s.classes, s.classCount + 1)
      room(s.classTokens, s.classCount + 1)
      s.classes[s.classCount] = cls.members
      s.classTokens[s.classCount] = int32(s.count)
      inc s.classCount
      s.addToken(tkClass)
      p = cls.next
    else:
      let t = s.count
      if pattern[p] == '/' and t > 0 and s.tokens[t - 1].kind == tkStar and
          (s.tokens[t - 1].arg and starSkips) != 0:
        # The slash of a `**/`.
        bits.runs = bits.runs or bit
      s.addByte(pattern[p])
      inc p
  work -= p - start
  s.pos = p
  s.done = p >= plen
  s.addWord(bits)
  if s.done and s.count == s.words * 64:
    s.addWord(WordBits(classFrom: int32(s.classCount)))
  true

proc reserveMask(
    slot: var ByteSlot, stamp: uint32, wordsRead, last: int, work: var int
): bool {.inline.} =
  ## Readies the entry of a byte for its mask to be built up to word `last`,
  ## and tells whether the mask must move to new room, `slot.maskRoom` words
  ## at the end of the vector: room for the words read and at least twice
  ## its old room, so a mask that keeps growing is copied a few times, not
  ## once a word. The copy of the words built is charged to `work`, but the
  ## copy itself and the new `slot.maskAt` are left to the caller when this
  ## tells true. A compiled match calls this only for the room and the
  ## charge, so its `work` stays that of `buildMask`.
  if slot.maskStamp != stamp:
    slot.maskStamp = stamp
    slot.maskBuilt = 0
    slot.maskRoom = 0
    slot.maskSeen = -1
  if slot.maskBuilt > last or last < slot.maskRoom:
    return false
  work -= int(slot.maskBuilt)
  slot.maskRoom = int32(max(max(wordsRead, last + 1), 2 * int(slot.maskRoom)))
  true

proc buildMask(s: var BitScratch, c: char, last: int, work: var int) {.noinline.} =
  ## Builds the mask of the tokens other than stars that read `c` up to word
  ## `last`. Each word built is charged to `work` for itself, the classes it
  ## asks and the tokens of `c` it marks.
  let slot = s.slots[c].addr
  if reserveMask(slot[], s.stamp, s.words, last, work):
    let at = s.vecLen
    let want = int(slot.maskRoom)
    room(s.vec, at + want)
    for j in 0 ..< int(slot.maskBuilt):
      s.vec[at + j] = s.vec[int(slot.maskAt) + j]
    s.vecLen = at + want
    slot.maskAt = int32(at)
  var w = int(slot.maskBuilt)
  if w <= last:
    let at = int(slot.maskAt)
    var t =
      if slot.maskSeen >= 0:
        s.tokens[slot.maskSeen].sameByte
      elif slot.tokenStamp == s.stamp:
        slot.firstToken
      else:
        -1
    while w <= last:
      let first = w * 64
      dec work
      var m = 0'u64
      if c != '/':
        # `?` and bracket expressions do not match `/`.
        m = s.bits[w].anys
        let stop =
          if w + 1 < s.words:
            int(s.bits[w + 1].classFrom)
          else:
            s.classCount
        work -= stop - int(s.bits[w].classFrom)
        for k in int(s.bits[w].classFrom) ..< stop:
          if c in s.classes[k]:
            m = m or (1'u64 shl (int(s.classTokens[k]) - first))
      while t >= 0 and t < first + 64:
        dec work
        m = m or (1'u64 shl (int(t) - first))
        slot.maskSeen = t
        t = s.tokens[t].sameByte
      s.vec[at + w] = m
      inc w
    slot.maskBuilt = int32(w)

proc maskFor(
    s: var BitScratch, c: char, last: int, work: var int
): ptr UncheckedArray[uint64] {.inline.} =
  ## The mask of the tokens other than stars that read `c`, built up to word
  ## `last` if this match has not built that far.
  if s.slots[c].maskStamp != s.stamp or s.slots[c].maskBuilt <= last:
    buildMask(s, c, last, work)
  cast[ptr UncheckedArray[uint64]](s.vec[s.slots[c].maskAt].addr)

template stepWord(eLoc, sLoc: untyped, maskW, stepW: uint64) =
  # Moves the states of a word over a byte: a star in `stepW` consumes it,
  # and a state before a token of `maskW` moves past the token. `carry`
  # comes from the word below.
  let e = eLoc
  let moved = e and maskW
  sLoc = (e or sLoc) and stepW
  eLoc = (moved shl 1) or carry
  carry = moved shr 63

template closeWord(eLoc, sLoc: untyped, bits: WordBits) =
  # Adds the states of a word reachable without input. A star is passed
  # over, a `**/` also skips its slash when it is entered, and a star that
  # has consumed input moves to the token after it. A state on a star
  # carries along each run of tokens marked in `runs` and to the token after
  # the run, which one addition does: the carry of the state's bit runs up
  # the marked bits. The slash of a `**/` is marked, so a chain of them is
  # one run, but no state starts on it, so a star that has consumed input
  # does not skip it. `carry` and `shifted` come from the word below.
  let e = eLoc
  let x = e and bits.stars
  let sum = bits.runs + x
  let total = sum + carry
  carry = uint64(sum < bits.runs) or uint64(total < sum)
  let consumed = sLoc
  eLoc = e or (total xor bits.runs) or x or (consumed shl 1) or shifted
  shifted = consumed shr 63

type
  ScratchRun = object ## A match that reads the pattern into the scratch.
    s: ptr BitScratch
    pattern: ptr string

  CompiledRun = object ## A match that reads a compiled pattern.
    s: ptr BitScratch ## Holds the state vectors and what the masks cost
    c: ptr Compiled
    steps: int ## Reads taken
    words: int ## Words read
    masks: ptr UncheckedArray[uint64] ## The parts of `c.data`
    bits: ptr UncheckedArray[WordBits]
    groupOf: ptr UncheckedArray[uint8]
    costs: ptr UncheckedArray[int32]
    stepBytes: ptr UncheckedArray[int32]

template wordBits(r: ScratchRun, j: int): WordBits =
  r.s.bits[j]

static:
  doAssert sizeof(WordBits) mod 8 == 0, "`Compiled.data` holds `WordBits` in words"

template part(c: Compiled, T: typedesc, at: int32): ptr UncheckedArray[T] =
  ## The part of `c.data` from `at` as `T`s.
  cast[ptr UncheckedArray[T]](c.data[int(at)].unsafeAddr)

template wordBits(r: CompiledRun, j: int): WordBits =
  r.bits[j]

proc wordsRead(r: ScratchRun): int {.inline.} =
  r.s.words

proc wordsRead(r: CompiledRun): int {.inline.} =
  r.words

proc allRead(r: ScratchRun): bool {.inline.} =
  r.s.done

proc allRead(r: CompiledRun): bool {.inline.} =
  r.steps >= r.c.steps

proc tokenCount(r: ScratchRun): int {.inline.} =
  r.s.count

proc tokenCount(r: CompiledRun): int {.inline.} =
  int(r.c.count)

proc readMore(r: var ScratchRun, work: var int): bool {.inline.} =
  readWord(r.s[], r.pattern[], work)

proc readMore(r: var CompiledRun, work: var int): bool {.inline.} =
  ## Takes the next read as `readWord` does, charging its bytes.
  assert r.steps < r.c.steps
  work -= int(r.stepBytes[r.steps])
  inc r.steps
  r.words =
    if r.steps >= r.c.steps:
      int(r.c.words)
    else:
      r.steps
  true

proc maskOf(
    r: var ScratchRun, c: char, last: int, work: var int
): ptr UncheckedArray[uint64] {.inline.} =
  maskFor(r.s[], c, last, work)

proc chargeMask(r: var CompiledRun, c: char, last: int, work: var int) {.noinline.} =
  ## Charges `work` what `buildMask` charges to build the mask of `c` up to
  ## word `last`, keeping what it has built and the room it has in the
  ## scratch's entry of `c`.
  let slot = r.s.slots[c].addr
  discard reserveMask(slot[], r.s.stamp, r.words, last, work)
  let w = int(slot.maskBuilt)
  if w > last:
    return
  let at = int(r.groupOf[ord(c)]) * (int(r.c.words) + 1)
  work -= int(r.costs[at + last + 1] - r.costs[at + w])
  slot.maskBuilt = int32(last + 1)

proc maskOf(
    r: var CompiledRun, c: char, last: int, work: var int
): ptr UncheckedArray[uint64] {.inline.} =
  let slot = r.s.slots[c].addr
  if slot.maskStamp != r.s.stamp or slot.maskBuilt <= last:
    chargeMask(r, c, last, work)
  cast[ptr UncheckedArray[uint64]](r.masks[int(r.groupOf[ord(c)]) * int(r.c.words)].addr)

proc walkWords[W: static int, R](
    r: var R, text: string, tstart: int, work: var int
): MatchVerdict =
  ## Runs the states of a pattern read whole into `W` words over
  ## `text[tstart .. ^1]`, as `runBits` describes, with the vectors in
  ## registers.
  var entry, star: array[W, uint64]
  var bits: array[W, WordBits]
  for j in 0 ..< W:
    bits[j] = wordBits(r, j)

  template closeRuns() =
    block:
      var carry {.inject.} = 0'u64
      var shifted {.inject.} = 0'u64
      for j in 0 ..< W:
        closeWord(entry[j], star[j], bits[j])

  entry[0] = 1
  closeRuns()
  var live = true
  for i in tstart ..< text.len:
    when defined(shirabeTestHooks):
      inc bytesWalked
    if work <= 0:
      return mvOutOfWork
    work -= 2 * W
    if not live:
      # No state is left, so no later byte can bring a match back.
      break
    let c = text[i]
    let mask = maskOf(r, c, W - 1, work)
    let slash = c == '/'
    var carry = 0'u64
    var any = 0'u64
    for j in 0 ..< W:
      stepWord(
        entry[j],
        star[j],
        mask[j],
        if slash:
          bits[j].crossing
        else:
          bits[j].stars,
      )
      any = any or star[j] or entry[j]
    live = any != 0
    closeRuns()

  let t = tokenCount(r)
  if (entry[t shr 6] and (1'u64 shl (t and 63))) != 0: mvYes else: mvNo

proc walkLazy[R](r: var R, text: string, tstart: int, work: var int): MatchVerdict =
  ## As `walkWords`, for a pattern too long for registers. A byte steps only
  ## the words up to the highest live state and the one after it, and the
  ## pattern is read only as far as those words, so a match whose states
  ## die early costs little of a long pattern. A byte is charged for the
  ## words it steps; a carry that runs a `**/` chain up past them is not,
  ## since the words it leaves states in are charged from the next byte on.
  template s(): untyped =
    r.s[]

  var held = 0 ## Words of `s.entry` and `s.star` in use

  template hold() =
    let words = wordsRead(r)
    room(s.entry, words)
    room(s.star, words)
    for j in held ..< words:
      s.entry[j] = 0
      s.star[j] = 0
    held = words

  template grow() =
    if not readMore(r, work):
      return mvNo
    hold()

  hold()
  var hi = 0 ## The highest word that may hold a state

  template closeRuns(lim: int) =
    # As far as `lim`, and on while a carry runs up the words.
    block:
      var carry {.inject.} = 0'u64
      var shifted {.inject.} = 0'u64
      var j = 0
      hi = -1
      while j <= lim or (carry or shifted) != 0:
        if j >= held:
          if allRead(r):
            # No word is left for a carry past the end of the pattern.
            break
          grow()
        closeWord(s.entry[j], s.star[j], wordBits(r, j))
        if (s.entry[j] or s.star[j]) != 0:
          hi = j
        inc j

  s.entry[0] = 1
  closeRuns(0)
  for i in tstart ..< text.len:
    when defined(shirabeTestHooks):
      inc bytesWalked
    if work <= 0:
      return mvOutOfWork
    if hi < 0:
      # No state is left, so no later byte can bring a match back.
      break
    while hi + 1 >= held and not allRead(r):
      grow()
    let lim = min(hi + 1, held - 1)
    work -= 2 * (lim + 1)
    let c = text[i]
    let mask = maskOf(r, c, hi, work)
    let slash = c == '/'
    var carry = 0'u64
    for j in 0 .. lim:
      let bits = wordBits(r, j)
      stepWord(
        s.entry[j],
        s.star[j],
        (if j <= hi: mask[j] else: 0'u64),
        if slash: bits.crossing else: bits.stars,
      )
    closeRuns(lim)

  if not allRead(r):
    # The end of the pattern is past every state.
    return mvNo
  let t = tokenCount(r)
  if (s.entry[t shr 6] and (1'u64 shl (t and 63))) != 0: mvYes else: mvNo

proc startMatch(s: var BitScratch) =
  ## Makes the per-byte entries of older matches stale.
  inc s.stamp
  if s.stamp == 0:
    for c in '\0' .. '\xFF':
      s.slots[c].tokenStamp = 0
      s.slots[c].maskStamp = 0
    s.stamp = 1

proc startRead(s: var BitScratch, pstart: int) =
  ## Readies `s` to read a pattern from `pstart`.
  startMatch(s)
  s.pos = pstart
  s.done = false
  s.count = 0
  s.words = 0
  s.classCount = 0
  s.vecLen = 0

proc letGo(s: var BitScratch) =
  if s.tokens.len > keptScratch or s.classes.len * 4 > keptScratch or
      s.vec.len > keptScratch or s.entry.len > keptScratch:
    # A long pattern's buffers are let go rather than held by the thread.
    s = BitScratch(stamp: s.stamp)

proc runBits(
    pattern: string, pstart: int, text: string, tstart: int, work: var int
): MatchVerdict =
  ## Matches `pattern[pstart .. ^1]` against `text[tstart .. ^1]` with the
  ## states of all the tokens of the pattern in the bits of a few words, so a
  ## byte of text costs the words, not the states that are live. There is
  ## no recursion and no backtracking, so long `**/` chains neither exhaust
  ## the stack nor take exponential time. The pattern is read into tokens a
  ## word at a time, as far as the states reach, and the mask of the tokens
  ## that read a byte is built for those words the first time the byte is
  ## read. Reading is charged to `work` for the pattern bytes, each byte of
  ## text for the words of the two state vectors it steps, and each word of
  ## a mask for itself, the classes it asks and the tokens it marks. Once
  ## `work` runs out before a byte, the match is undecided.
  template s(): untyped =
    bitScratch

  startRead(s, pstart)
  var r = ScratchRun(s: s.addr, pattern: pattern.unsafeAddr)
  var ok = readWord(s, pattern, work)
  if ok and not s.done and pattern.len - s.pos < eagerWords * 64 - s.count:
    # Each byte left is at most one token, so the pattern and its end fit
    # the registers.
    while ok and not s.done:
      ok = readWord(s, pattern, work)
  result =
    if not ok:
      mvNo
    elif not s.done:
      walkLazy(r, text, tstart, work)
    else:
      case s.words
      of 1:
        walkWords[1, ScratchRun](r, text, tstart, work)
      of 2:
        walkWords[2, ScratchRun](r, text, tstart, work)
      of 3:
        walkWords[3, ScratchRun](r, text, tstart, work)
      of 4:
        walkWords[4, ScratchRun](r, text, tstart, work)
      else:
        walkLazy(r, text, tstart, work)
  letGo(s)

type
  DfaKey = array[2 * eagerWords, uint64]
    ## The vectors of a state after `closeRuns`, the entries and then the
    ## stars, with the words past them zero

  Dfa = object
    ## The states a compiled pattern's matches have reached in a
    ## `GlobAutomata`, as `walkWords` steps them, and the moves between them
    ## found so far. A byte then moves a match with one look-up instead of
    ## stepping its words. State 0 holds no state of the pattern; state 1 is
    ## where a match starts.
    id: int ## The pattern's `Compiled.id`, or 0 for an empty slot
    gaveUp: bool ## The pattern reached more states than one automaton keeps
    score: int
      ## Raised when the pattern's match asks for the slot and lowered when
      ## another's does; at 0 the other takes it
    groups: int
    count: int ## States
    vecs: seq[uint64] ## `2 * W` words to a state, as in `DfaKey`
    moves: seq[int32] ## `groups` to a state: the next state for each group, or -1
    index: Table[DfaKey, int32]

  DfaCache = object
    ## The automata of compiled patterns, a slot for each pattern by the
    ## low bits of its id. A pattern takes the slot of another, dropping its
    ## automaton, only once its matches have brought the other's `score`
    ## down to 0; till then it steps its states itself. Two patterns of a
    ## slot matched about as often so do not drop each other's automaton on
    ## each match, however many matches come between theirs, and more of
    ## them change hands about once in `dfaMaxScore` of their matches.
    slots: seq[Dfa]
    bytes: int ## About what the slots hold, as `stateBytes` counts it
    walked: int
      ## Text bytes compiled patterns have been matched against since the
      ## automata were last dropped

  MachineDfa = object
    ## The states a machine's matches have reached in a `GlobAutomata` and
    ## the moves between them found so far. State 0 holds no state; state 1 is where a
    ## match starts.
    id: int ## The machine's id
    stateBytes: int ## `stateBytes` of the machine
    gaveUp: bool ## The machine reached more states than one automaton keeps
    count: int
    vecs: seq[uint64] ## `2 * words` to a state
    moves: seq[int32] ## `classes` to a state: the next state, or -1
    best: seq[int32]
      ## Two to a state: the last pattern whose end it holds, and the last
      ## one that is not for directories only, or -1
    index: Table[seq[uint64], int32]

  GlobAutomata* = object
    ## The automata matches build of compiled patterns and of machines. Each
    ## compile gives its patterns and machines new ids, so automata are of
    ## use only while the rules they were built for are: a walk keeps them
    ## for its own rules (`useAutomata`) and frees them with the walk.
    ## Matches outside any walk keep them in the thread's own. Each keeps to
    ## `dfaMaxBytes` and `machineMaxBytes`, so a walk team keeps up to that
    ## for each of its slots until the walk ends, a slot whose job has left
    ## too, and each job that shares the last slot keeps its own on top.
    dfa: DfaCache
    machines: seq[MachineDfa]
    machineIndex: Table[int, int32] ## Where each machine's automaton is
    machineBytes: int ## About what `machines` holds

const
  dfaSlots = 1024
  dfaMaxBytes = 2 * 1024 * 1024
    ## About the most a `GlobAutomata` keeps in the automata of patterns. A
    ## state past it is not kept: the match that finds it steps its states
    ## itself to the end. Once its patterns have matched as many text bytes
    ## as this since the automata were last dropped, they are dropped to
    ## make room. A state takes some hundred bytes, so matches that keep
    ## finding new states build about one for each hundred bytes of text
    ## they match, not one for each byte.
  dfaMaxOwnStates = 1 shl 10
    ## The most states one pattern's automaton keeps. A pattern past it
    ## steps its states itself from then on.
  dfaMaxScore = 16 ## The highest `Dfa.score`
  dfaStartScore = 4 ## The `Dfa.score` of a pattern that takes a slot

var ownAutomata {.threadvar.}: GlobAutomata
  ## Where the matches of a thread keep their automata outside a walk
var activeAutomata {.threadvar.}: ptr GlobAutomata
  ## Where they keep them now; nil for `ownAutomata`

proc automata(): ptr GlobAutomata {.inline.} =
  result = activeAutomata
  if result == nil:
    result = addr ownAutomata

proc useAutomata*(target: ptr GlobAutomata): ptr GlobAutomata =
  ## Makes the thread's matches keep their automata in `target`, or in the
  ## thread's own when nil, and returns where they kept them before, for
  ## the caller to give back. `target` must stay until then, and no other
  ## thread may use it meanwhile.
  result = activeAutomata
  activeAutomata = target

var compiledIds: int ## The last `Compiled.id` given

when defined(shirabeTestHooks):
  proc dropAutomata*() =
    ## Empties the automata in use, so a test starts from none.
    automata().dfa = DfaCache()

proc byteLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if dfaByteLimit > 0: dfaByteLimit else: dfaMaxBytes
  else:
    dfaMaxBytes

proc stateBytes(d: Dfa): int {.inline.} =
  ## About what a state of `d` takes: its vectors, its moves and its entry
  ## in the index.
  sizeof(DfaKey) + 4 * d.groups + 16

proc forget(d: var Dfa) =
  automata().dfa.bytes -= d.count * stateBytes(d)
  d = Dfa()

proc makeRoom(need: int): bool =
  ## Whether the automata in use may keep `need` more bytes, dropping them
  ## when they are full and their patterns have matched enough text since
  ## they were last dropped.
  let cache = addr automata().dfa
  if cache.bytes + need <= byteLimit():
    return true
  if cache.walked < byteLimit():
    return false
  for d in cache.slots.mitems:
    if d.id != 0:
      forget(d)
  cache.walked = 0
  false

proc closeVec[W: static int](
    entry, star: var array[W, uint64], bits: array[W, WordBits]
) {.inline.} =
  ## `closeRuns` of `walkWords`.
  var carry = 0'u64
  var shifted = 0'u64
  for j in 0 ..< W:
    closeWord(entry[j], star[j], bits[j])

proc stepVec[W: static int](
    entry, star: var array[W, uint64],
    bits: array[W, WordBits],
    mask: ptr UncheckedArray[uint64],
    slash: bool,
): bool {.inline.} =
  ## Moves the states over a byte of `mask`, as `walkWords` does, and tells
  ## whether any is left.
  var carry = 0'u64
  var any = 0'u64
  for j in 0 ..< W:
    stepWord(
      entry[j],
      star[j],
      mask[j],
      if slash:
        bits[j].crossing
      else:
        bits[j].stars,
    )
    any = any or star[j] or entry[j]
  any != 0

proc stateOf[W: static int](d: var Dfa, entry, star: array[W, uint64]): int32 =
  ## The state of the vectors, added if it is new, or -1 when it would pass
  ## a limit: that of the automata in use, as `makeRoom` tells, or the
  ## pattern's own, which drops the pattern's automaton for good.
  var key: DfaKey
  for j in 0 ..< W:
    key[j] = entry[j]
    key[W + j] = star[j]
  result = d.index.getOrDefault(key, -1)
  if result >= 0:
    return
  if not makeRoom(stateBytes(d)):
    return -1
  if d.count >= dfaMaxOwnStates:
    let id = d.id
    let score = d.score
    forget(d)
    d.id = id
    d.score = score
    d.gaveUp = true
    return -1
  result = int32(d.count)
  inc d.count
  automata().dfa.bytes += stateBytes(d)
  d.index[key] = result
  for j in 0 ..< 2 * W:
    d.vecs.add key[j]
  for _ in 0 ..< d.groups:
    d.moves.add -1

proc dfaOf[W: static int](c: ptr Compiled, bits: array[W, WordBits]): ptr Dfa =
  ## The automaton of `c` in the automata in use, started if they have
  ## none, or nil when the pattern has gone past its own limit, another
  ## pattern in use holds its slot or they have no room for a new one.
  let cache = addr automata().dfa
  if cache.slots.len == 0:
    cache.slots.setLen(dfaSlots)
  result = cache.slots[c.id and (dfaSlots - 1)].addr
  if result.id == c.id:
    result.score = min(result.score + 1, dfaMaxScore)
    return if result.gaveUp: nil else: result
  let need = 2 * (sizeof(DfaKey) + 4 * int(c.groups) + 16)
  if result.id != 0:
    dec result.score
    if result.score > 0:
      return nil
    # The other keeps the slot when even its bytes leave no room for `c`.
    if cache.bytes - result.count * stateBytes(result[]) + need > byteLimit():
      discard makeRoom(need)
      return nil
    forget(result[])
  elif not makeRoom(need):
    return nil
  when defined(shirabeTestHooks):
    inc dfaStarts
  result.id = c.id
  result.score = dfaStartScore
  result.groups = int(c.groups)
  var entry, star: array[W, uint64]
  discard stateOf[W](result[], entry, star)
  entry[0] = 1
  closeVec(entry, star, bits)
  discard stateOf[W](result[], entry, star)

proc walkDfa[W: static int](
    r: var CompiledRun,
    d: ptr Dfa,
    bits: array[W, WordBits],
    text: string,
    tstart: int,
    work: var int,
): MatchVerdict =
  ## `walkWords` of a pattern read whole into `W` words, with its states
  ## moved through its automaton in use. A byte is charged as there, and a
  ## mask the first time its byte is read. Once the automaton passes a limit
  ## the match steps its states itself to the end.
  when defined(shirabeTestHooks):
    inc dfaRuns
  let groups = d.groups
  let slashGroup = int(r.groupOf[ord('/')])
  let t = tokenCount(r)
  let stamp = r.s.stamp
  var entry, star: array[W, uint64]
  var st = 1
  var i = tstart
  while i < text.len:
    when defined(shirabeTestHooks):
      inc bytesWalked
    if work <= 0:
      return mvOutOfWork
    work -= 2 * W
    if st == 0:
      # No state is left, so no later byte can bring a match back.
      break
    let c = text[i]
    let g = int(r.groupOf[ord(c)])
    let slot = r.s.slots[c].addr
    if slot.maskStamp != stamp:
      # What `maskOf` charges the first time the match reads the byte, with
      # the entry left as it leaves it.
      slot.maskStamp = stamp
      slot.maskBuilt = W
      slot.maskRoom = W
      work -= int(r.costs[g * (W + 1) + W])
    var next = int(d.moves[st * groups + g])
    if next < 0:
      let mask = cast[ptr UncheckedArray[uint64]](r.masks[g * W].addr)
      for j in 0 ..< W:
        entry[j] = d.vecs[st * 2 * W + j]
        star[j] = d.vecs[st * 2 * W + W + j]
      discard stepVec(entry, star, bits, mask, g == slashGroup)
      closeVec(entry, star, bits)
      next = int(stateOf[W](d[], entry, star))
      if next < 0:
        # `d` is dropped; the states go on in registers.
        inc i
        var live = false
        for j in 0 ..< W:
          live = live or (entry[j] or star[j]) != 0
        while i < text.len:
          when defined(shirabeTestHooks):
            inc bytesWalked
          if work <= 0:
            return mvOutOfWork
          work -= 2 * W
          if not live:
            break
          let c = text[i]
          let mask = maskOf(r, c, W - 1, work)
          live = stepVec(entry, star, bits, mask, c == '/')
          closeVec(entry, star, bits)
          inc i
        return if (entry[t shr 6] and (1'u64 shl (t and 63))) != 0: mvYes else: mvNo
      d.moves[st * groups + g] = int32(next)
    st = next
    inc i
  if (d.vecs[st * 2 * W + (t shr 6)] and (1'u64 shl (t and 63))) != 0: mvYes else: mvNo

proc walkEager[W: static int](
    r: var CompiledRun, text: string, tstart: int, work: var int
): MatchVerdict =
  ## A compiled pattern read whole into `W` words, through its automaton in
  ## use when it has one.
  var bits: array[W, WordBits]
  for j in 0 ..< W:
    bits[j] = wordBits(r, j)
  automata().dfa.walked += text.len - tstart
  var d: ptr Dfa = nil
  when defined(shirabeTestHooks):
    if not dfaOff:
      d = dfaOf[W](r.c, bits)
  else:
    d = dfaOf[W](r.c, bits)
  if d == nil:
    walkWords[W, CompiledRun](r, text, tstart, work)
  else:
    walkDfa[W](r, d, bits, text, tstart, work)

proc runCompiled(
    c: ptr Compiled, text: string, tstart: int, work: var int
): MatchVerdict =
  ## As `runBits`, for a compiled pattern. The reads the match would take
  ## are charged as `runBits` charges them, and each mask as if it were
  ## built.
  template s(): untyped =
    bitScratch

  when defined(shirabeTestHooks):
    inc compiledRuns
  startMatch(s)
  var r = CompiledRun(
    s: s.addr,
    c: c,
    masks: c[].part(uint64, 0),
    bits: c[].part(WordBits, c.bitsAt),
    groupOf: c[].part(uint8, c.groupAt),
    costs: c[].part(int32, c.costsAt),
    stepBytes: c[].part(int32, c.stepsAt),
  )
  if c.eager:
    work -= int(c.bytes)
    r.steps = int(c.steps)
    r.words = int(c.words)
    result =
      case c.words
      of 1:
        walkEager[1](r, text, tstart, work)
      of 2:
        walkEager[2](r, text, tstart, work)
      of 3:
        walkEager[3](r, text, tstart, work)
      else:
        walkEager[4](r, text, tstart, work)
  else:
    discard readMore(r, work)
    result = walkLazy(r, text, tstart, work)
  letGo(s)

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
      let cls = classSet(pattern, i)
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

iterator members(bytes: set[char]): char =
  ## The bytes in `bytes`, a step for each one rather than for each byte
  ## there could be.
  when cpuEndian == littleEndian:
    let words = cast[array[4, uint64]](bytes)
    for w in 0 ..< 4:
      var bits = words[w]
      while bits != 0:
        yield char(w * 64 + countTrailingZeroBits(bits))
        bits = bits and (bits - 1)
  else:
    # The words of a set[char] are read as little-endian above.
    for c in bytes:
      yield c

proc compileMatcher(pattern: string, pstart: int, filter: Prefilter): Compiled =
  ## Reads `pattern[pstart .. ^1]` as `runBits` does and builds the mask of
  ## every byte. Left empty for a pattern the matcher never reads whole
  ## (an invalid one or one past the matcher's limit), for one of more than
  ## 64 different bracket expressions, and for one whose masks would take
  ## more words than the larger of 64 and its bytes; the matcher then reads
  ## the text. Works in the thread's `bitScratch`, so it must not run while
  ## a match is in progress on the same thread.
  if filter.never or pstart >= pattern.len or pattern.len - pstart > maxMatchPatternBytes:
    return
  let pat =
    if filter.longStarRun:
      collapseStarRuns(pattern)
    else:
      pattern
  template s(): untyped =
    bitScratch

  var built: Compiled ## Kept only once the whole pattern is compiled
  startRead(s, pstart)
  defer:
    letGo(s)
  defer:
    if stepScratch.len > keptScratch div 64:
      stepScratch = @[]
  var work = 0
  var steps = 0
  while not s.done:
    let before = work
    if not readWord(s, pat, work):
      return
    room(stepScratch, steps + 1)
    stepScratch[steps] = int32(before - work)
    inc steps
  built.count = int32(s.count)
  built.steps = int32(steps)
  built.words = int32(s.words)
  built.bytes = int32(pat.len - pstart)
  built.eager =
    steps == 1 or pat.len - pstart - int(stepScratch[0]) < eagerWords * 64 - 64
  let words = s.words

  # `/` and each token's own byte are a group each. Other bytes are read
  # alike when the same bracket expressions hold them, so they share a
  # group: one for those no expression holds and one per set of expressions.
  # The shared groups are found by splitting the sets of bytes with each
  # different expression, so the work is the tokens, the different
  # expressions times the groups and the bytes written, not a pass over
  # every byte for each. The largest
  # shared group is group 0, where `groupOf` starts every byte. A pattern of
  # more than 64 different expressions is left to be read per match.
  var own: set[char] = {'/'}
  var ownCount = 1
  for t in 0 ..< s.count:
    if s.tokens[t].kind == tkByte:
      let c = char(s.tokens[t].arg)
      if c notin own:
        own.incl c
        inc ownCount
  var parts {.noinit.}: array[256, set[char]] ## The shared groups' bytes
  var partCount = 0
  let free = {'\0' .. '\xFF'} - own
  if free != {}:
    parts[0] = free
    partCount = 1
  # The sets are looked up by a hash of their bits, so telling a new one
  # from a kept one is a step, not a compare with each kept set.
  var seen {.noinit.}: array[64, set[char]]
  var seenCount = 0
  var table: array[128, int8]
  for e in table.mitems:
    e = -1
  # The kept set of each expression
  var setOf =
    when declared(newSeqUninit):
      newSeqUninit[uint8](s.classCount)
    else:
      newSeqUninitialized[uint8](s.classCount)
  for k in 0 ..< s.classCount:
    let cls = s.classes[k]
    let ws = cast[array[4, uint64]](cls)
    var h = (
      ws[0] xor (ws[1] * 0x9E3779B97F4A7C15'u64) xor (ws[2] * 0xC2B2AE3D27D4EB4F'u64) xor
      (ws[3] * 0x165667B19E3779F9'u64)
    )
    h = h xor (h shr 29)
    var at = int((h * 0xBF58476D1CE4E5B9'u64) shr 57)
    while table[at] >= 0 and seen[table[at]] != cls:
      at = (at + 1) and 127
    if table[at] < 0:
      if seenCount == 64:
        return
      table[at] = int8(seenCount)
      seen[seenCount] = cls
      inc seenCount
      for j in 0 ..< partCount:
        let inside = parts[j] * cls
        if inside != {} and inside != parts[j]:
          parts[j] = parts[j] - cls
          parts[partCount] = inside
          inc partCount
    setOf[k] = uint8(table[at])
  let maskWords = max(64, pat.len - pstart)
  if (partCount + ownCount) * words > maskWords:
    return
  if partCount > 1:
    var largest = 0
    var most = 0
    for j in 0 ..< partCount:
      let n = card(parts[j])
      if n > most:
        most = n
        largest = j
    swap(parts[0], parts[largest])

  let groupCount = partCount + ownCount
  built.groups = int32(groupCount)
  built.id = atomicInc(compiledIds)
  built.bitsAt = int32(groupCount * words)
  built.groupAt = built.bitsAt + int32(words * (sizeof(WordBits) div 8))
  built.costsAt = built.groupAt + 256 div 8
  built.stepsAt = built.costsAt + int32((groupCount * (words + 1) + 1) div 2)
  built.data = newSeq[uint64](int(built.stepsAt) + (steps + 1) div 2)
  let groupOf = built.part(uint8, built.groupAt)
  var firsts {.noinit.}: array[256, char] ## The first byte of each group
  var groups = 0
  template place(c: char) =
    groupOf[ord(c)] = uint8(groups)
    firsts[groups] = c
    inc groups

  for j in 0 ..< partCount:
    var first = true
    for c in members(parts[j]):
      if first:
        firsts[groups] = c
        first = false
        if j == 0:
          break
      groupOf[ord(c)] = uint8(groups)
    inc groups
  place('/')
  var placed: set[char] = {'/'}
  for t in 0 ..< s.count:
    if s.tokens[t].kind == tkByte:
      let c = char(s.tokens[t].arg)
      if c notin placed:
        placed.incl c
        place(c)

  assert groups == groupCount
  let bits = built.part(WordBits, built.bitsAt)
  for w in 0 ..< words:
    bits[w] = s.bits[w]

  # Builds the masks a word at a time, with what each word charges a match
  # that builds it as `buildMask` does: the word itself, the expressions it
  # asks and the tokens of the byte it marks. The expressions of a word are
  # gathered by kept set, and each group takes the masks of the sets that
  # hold it, or all the word's expressions but those of the sets that do
  # not, whichever is fewer sets. The work is the expressions and at most
  # 32 masks for each word of each group, not the groups times the
  # expressions.
  var holds {.noinit.}: array[256, uint64] ## The kept sets that hold each group
  var next {.noinit.}: array[256, int32] ## The group's next `tkByte`, or -1
  for g in 0 ..< groups:
    let c = firsts[g]
    holds[g] = 0
    if c != '/':
      for j in 0 ..< seenCount:
        if c in seen[j]:
          holds[g] = holds[g] or (1'u64 shl j)
    next[g] =
      if g >= partCount and s.slots[c].tokenStamp == s.stamp:
        s.slots[c].firstToken
      else:
        -1
  let costs = built.part(int32, built.costsAt)
  var setMask {.noinit.}: array[64, uint64]
  for w in 0 ..< words:
    let first = w * 64
    let start = int(s.bits[w].classFrom)
    let stop =
      if w + 1 < s.words:
        int(s.bits[w + 1].classFrom)
      else:
        s.classCount
    var asked = 0'u64
    var anyClass = 0'u64 ## The expressions of the word
    for k in start ..< stop:
      let j = int(setOf[k])
      let bit = 1'u64 shl (int(s.classTokens[k]) - first)
      anyClass = anyClass or bit
      if (asked and (1'u64 shl j)) == 0:
        asked = asked or (1'u64 shl j)
        setMask[j] = bit
      else:
        setMask[j] = setMask[j] or bit
    let askedCount = countSetBits(asked)
    for g in 0 ..< groups:
      var m = 0'u64
      var cost = 1
      if firsts[g] != '/':
        cost += stop - start
        # Each expression is in one set, so the sets that hold the group
        # mark what the others leave; the fewer of the two are read.
        let inside = holds[g] and asked
        let outside = asked and not holds[g]
        let byInside = 2 * countSetBits(inside) <= askedCount
        var sets = if byInside: inside else: outside
        var marked = 0'u64
        while sets != 0:
          marked = marked or setMask[countTrailingZeroBits(sets)]
          sets = sets and (sets - 1)
        m = s.bits[w].anys or (if byInside: marked else: anyClass and not marked)
      var t = next[g]
      while t >= 0 and t < first + 64:
        inc cost
        m = m or (1'u64 shl (int(t) - first))
        t = s.tokens[t].sameByte
      next[g] = t
      built.data[g * words + w] = m
      costs[g * (words + 1) + w + 1] = costs[g * (words + 1) + w] + int32(cost)
  let stepBytes = built.part(int32, built.stepsAt)
  for k in 0 ..< steps:
    stepBytes[k] = stepScratch[k]
  result = move built

proc matchNfa(
    pattern: string,
    pstart: int,
    text: string,
    tstart: int,
    work: var int,
    filter: Prefilter,
    compiled: ptr Compiled = nil,
): MatchVerdict =
  ## `filter` is `prefilterOf(pattern, pstart)`, and `compiled`, unless nil,
  ## is the pattern compiled from `pstart` with it.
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
  if compiled != nil and compiled.data.len > 0:
    when defined(shirabeTestHooks):
      if not compiledOff:
        return runCompiled(compiled, text, tstart, work)
    else:
      return runCompiled(compiled, text, tstart, work)
  let pat =
    if filter.longStarRun:
      collapseStarRuns(pattern)
    else:
      pattern
  runBits(pat, pstart, text, tstart, work)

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
      let cls = classSet(text, i)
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

proc setText(pattern: var IgnorePattern, text: string) =
  ## Makes `pattern` match `text`, with what is read of it once.
  pattern.text = text
  pattern.literal = not hasWildcard(text)
  pattern.shape = shapeOf(text)
  let pstart = patternStart(text)
  pattern.prefilter = prefilterOf(text, pstart)
  pattern.compiled = Compiled()

proc compile*(pattern: var IgnorePattern) =
  ## Builds what the matcher reads of `pattern`, so a match need not read
  ## its text again. Parsing leaves it out: rules are compiled only once
  ## they are kept, since a file over the limits is dropped whole. A pattern
  ## left uncompiled matches the same, reading its text per match.
  let pstart = patternStart(pattern.text)
  if pattern.literal or (pattern.shape != psMatcher and not pattern.anchored) or
      (pstart > 0 and not pattern.anchored):
    # `matchWithin` reads an unanchored pattern from its start.
    pattern.compiled = Compiled()
  else:
    pattern.compiled = compileMatcher(pattern.text, pstart, pattern.prefilter)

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
      var pattern = IgnorePattern(negated: negated, dirOnly: true)
      setText(pattern, "**")
      return some(pattern)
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
  var pattern = IgnorePattern(negated: negated, dirOnly: dirOnly, anchored: anchored)
  setText(pattern, text)
  result = some(pattern)

proc withText*(pattern: IgnorePattern, text: string): IgnorePattern =
  ## A copy of `pattern` that matches `text` instead, with the same `!`,
  ## trailing `/` and anchoring.
  result = pattern
  setText(result, text)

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

type WorkBound* = object
  ## An upper bound on what `matchWithin` charges a pattern, or `match` the
  ## patterns of a file, against `L` bytes from `start`: `fixed` +
  ## `perByte` * `L` + `perSeen` * min(`L`, 256), the last for the masks
  ## of the different bytes the match reads. A path whose bounds over all its
  ## files stay below its work cannot run out of work, so the stack matches
  ## it without counting (`matchDecided`).
  fixed*: int
  perByte*: int
  perSeen*: int

proc workBound*(pattern: IgnorePattern): WorkBound =
  ## The bound of `pattern`. A compare, or a check that turns the pattern
  ## down, reads no more than its `n` bytes of text. The matcher reads
  ## `matcherBytes`, `m` of them: it charges the text once for the checks,
  ## the `m` bytes once for its reads and once for the tokens the masks
  ## mark; a byte steps at most the `m div 64 + 1` words of states, each two
  ## vectors; and each different byte builds those words of its mask, asks
  ## each bracket expression once and moves the mask to new room at most
  ## twice its words in all.
  let n = pattern.text.len
  let m = pattern.matcherBytes
  result.fixed = n + 2 * m + 1
  if m > 0:
    let words = m div 64 + 1
    result.perByte = 2 * words
    result.perSeen = 3 * words + pattern.text.count('[')

proc `+=`*(a: var WorkBound, b: WorkBound) =
  a.fixed += b.fixed
  a.perByte += b.perByte
  a.perSeen += b.perSeen

proc charge*(bound: WorkBound, textLen: int): int =
  ## The bound on `textLen` bytes; `textLen` is not negative.
  assert textLen >= 0
  bound.fixed + bound.perByte * textLen + bound.perSeen * min(textLen, 256)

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
      var parsed = parseIgnoreLine(content[i ..< lineEnd])
      if parsed.isSome:
        ruleBytes += cappedBytes(content, i, lineLen) + ord(lineEnd < content.len)
        if patterns.len >= limit or ruleBytes > maxRuleBytes:
          return false
        patterns.add move(parsed.get)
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
    matchNfa(
      pattern.text, pstart, path, tstart, work, pattern.prefilter,
      pattern.compiled.unsafeAddr,
    )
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

type
  MachinePart = object ## A pattern in a `RuleMachine`.
    index: int32 ## The pattern's place in its file
    at: int32 ## Its first word in the machine's vectors
    words: int32
    accept: int32 ## The bit of its end state, counted from word `at`
    dirOnly: bool

  RuleMachine* = object
    ## The compiled patterns of a file that read a path from one place, the
    ## anchored ones from where the path starts for the file or the others
    ## from its last component, run as one. Each pattern's states are in
    ## words of their own in one pair of vectors, so a byte moves them all
    ## in one step, and a thread moves the vectors through its automaton of
    ## the machine (`MachineDfa`), one look-up a byte for the whole file.
    ## Bytes every pattern reads alike share a class. A file whose patterns
    ## would take too much room in one machine has them split, in file
    ## order, over several (`buildMachines`).
    id: int ## Tells this machine from every other built in the process
    parts: seq[MachinePart] ## In file order
    words: int
    classes: int
    slashClass: int
    longest: int ## The longest text of its patterns
    last: int ## The place in its file of its last pattern
    classOf: array[256, uint8]
    masks: seq[uint64] ## The tokens other than stars that read each class
    bits: seq[WordBits]
    start: seq[uint64] ## The entries and then the stars where a match starts

const
  machineMaxWords = 128
    ## The most words of states a machine holds. A state of a wider one
    ## takes so much room that a thread keeps few of them, and a file that
    ## would fill one is split over several. Its masks then take at most
    ## 256 classes of 128 words, 256 KiB.
  machineMaxBytes = 8 * 1024 * 1024
    ## About the most a `GlobAutomata` keeps in the automata of machines. A
    ## state past it is not kept; the match that finds it steps the vectors
    ## itself to the end. A machine that finds them full drops every one,
    ## those of machines no longer in use among them.
  machineMaxStates = 1 shl 12
    ## The most states one automaton keeps. A machine past it steps its
    ## vectors itself from then on.

var machineIds: int ## The last `RuleMachine.id` given
var machineKey {.threadvar.}: seq[uint64] ## The vectors a move is found in

when defined(shirabeTestHooks):
  var machineByteLimit* {.threadvar.}: int
    ## Lowers `machineMaxBytes`, so tests can fill a thread mid-match; zero
    ## keeps the built-in limit.
  var machineWordLimit* {.threadvar.}: int
    ## Lowers `machineMaxWords` while machines are built, so tests can split
    ## small files over several; zero keeps the built-in limit.
  var machineRuns* {.threadvar.}: int ## Matches that ran on a machine
  var machineStepped* {.threadvar.}: int
    ## Bytes a machine stepped its vectors over without its automaton

  proc dropMachines*() =
    ## Empties the automata in use, so a test starts from none.
    let a = automata()
    a.machines = @[]
    a.machineIndex.clear
    a.machineBytes = 0

  proc automataBytes*(automata: GlobAutomata): int =
    ## Test hook: about what `automata` keeps.
    automata.dfa.bytes + automata.machineBytes

  proc threadAutomataBytes*(): int =
    ## Test hook: about what the thread keeps in its own automata, those of
    ## matches outside any walk.
    automataBytes(ownAutomata)

proc machineWords(): int {.inline.} =
  when defined(shirabeTestHooks):
    if machineWordLimit > 0: machineWordLimit else: machineMaxWords
  else:
    machineMaxWords

proc machineLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if machineByteLimit > 0: machineByteLimit else: machineMaxBytes
  else:
    machineMaxBytes

proc closeMachine(m: RuleMachine, vecs: var seq[uint64]) =
  ## `closeRuns` of each pattern, the entries in the first `m.words` of
  ## `vecs` and the stars after them.
  let w = m.words
  for part in m.parts:
    var carry = 0'u64
    var shifted = 0'u64
    for j in int(part.at) ..< int(part.at + part.words):
      closeWord(vecs[j], vecs[w + j], m.bits[j])

proc stepMachine(m: RuleMachine, vecs: var seq[uint64], class: int) =
  ## Moves each pattern's states over a byte of `class`, as `walkWords`
  ## does, and closes them.
  let w = m.words
  let slash = class == m.slashClass
  let mask = class * w
  for part in m.parts:
    var carry = 0'u64
    for j in int(part.at) ..< int(part.at + part.words):
      stepWord(
        vecs[j],
        vecs[w + j],
        m.masks[mask + j],
        if slash:
          m.bits[j].crossing
        else:
          m.bits[j].stars,
      )
  closeMachine(m, vecs)

proc bestOf(m: RuleMachine, vecs: openArray[uint64], isDir: bool): int32 =
  ## The last pattern whose end state `vecs` holds, leaving out those for
  ## directories only when `isDir` is false, or -1.
  for k in countdown(m.parts.high, 0):
    let part = m.parts[k]
    let bit = int(part.accept)
    if (not part.dirOnly or isDir) and
        (vecs[int(part.at) + (bit shr 6)] and (1'u64 shl (bit and 63))) != 0:
      return part.index
  -1

proc splitClasses(classOf: var array[256, int], classes: var int, c: ptr Compiled) =
  ## Splits the byte classes `classOf` holds so that each is one group of
  ## `c` too: a byte's class is then its group in each pattern added so far.
  let groupOf = c[].part(uint8, c.groupAt)
  var groups = 0
  for b in 0 ..< 256:
    groups = max(groups, int(groupOf[b]) + 1)
  var pairs = newSeq[int32](classes * groups)
  for i in 0 ..< pairs.len:
    pairs[i] = -1
  var next = 0
  for b in 0 ..< 256:
    let key = classOf[b] * groups + int(groupOf[b])
    if pairs[key] < 0:
      pairs[key] = int32(next)
      inc next
    classOf[b] = int(pairs[key])
  classes = next

proc buildMachine(
    patterns: openArray[IgnorePattern],
    picks: openArray[int],
    classOf: array[256, int],
    classes, words: int,
): RuleMachine =
  ## The machine of `patterns[k]` for each `k` of `picks`, in that order,
  ## whose classes `classOf` holds and whose states take `words` words.
  result.words = words
  result.classes = classes
  result.slashClass = classOf[ord('/')]
  for b in 0 ..< 256:
    result.classOf[b] = uint8(classOf[b])
  result.masks = newSeq[uint64](classes * words)
  result.bits = newSeq[WordBits](words)
  var at = 0
  for k in picks:
    let pattern = patterns[k].unsafeAddr
    let c = pattern.compiled.unsafeAddr
    let w = int(c.words)
    let groupOf = c[].part(uint8, c.groupAt)
    let masks = c[].part(uint64, 0)
    let bits = c[].part(WordBits, c.bitsAt)
    var done = newSeq[bool](classes)
    for b in 0 ..< 256:
      let class = classOf[b]
      if not done[class]:
        done[class] = true
        let g = int(groupOf[b])
        for j in 0 ..< w:
          result.masks[class * words + at + j] = masks[g * w + j]
    for j in 0 ..< w:
      result.bits[at + j] = bits[j]
    result.parts.add MachinePart(
      index: int32(k),
      at: int32(at),
      words: int32(w),
      accept: c.count,
      dirOnly: pattern.dirOnly,
    )
    result.longest = max(result.longest, pattern.text.len)
    result.last = k
    at += w
  result.start = newSeq[uint64](2 * words)
  for part in result.parts:
    result.start[part.at] = 1
  closeMachine(result, result.start)
  result.id = atomicInc(machineIds)

proc buildMachines*(
    patterns: openArray[IgnorePattern], anchored: bool
): seq[RuleMachine] =
  ## The machines of the compiled patterns of `patterns` whose states fit
  ## registers and that are anchored or not, as `anchored` says. Each takes
  ## the patterns after those of the one before, in file order, as many as
  ## its room holds; a pattern that would be alone in a machine is left out.
  var picks: seq[int]
  var classOf: array[256, int]
  var classes = 1
  var words = 0

  template flush() =
    if picks.len >= 2:
      result.add buildMachine(patterns, picks, classOf, classes, words)
    picks.setLen(0)
    for b in 0 ..< 256:
      classOf[b] = 0
    classes = 1
    words = 0

  for k, pattern in patterns:
    let c = pattern.compiled.unsafeAddr
    if pattern.anchored != anchored or c.data.len == 0 or not c.eager:
      continue
    let w = int(c.words)
    if picks.len > 0 and words + w > machineWords():
      flush()
    splitClasses(classOf, classes, c)
    picks.add k
    words += w
  flush()

proc fits*(m: RuleMachine, textLen: int): bool =
  ## Whether each pattern of `m` is matched against `textLen` bytes, not
  ## turned down for passing the matcher's limit.
  not overMatchBudget(m.longest, textLen)

proc isEmpty*(m: RuleMachine): bool {.inline.} =
  m.parts.len == 0

proc last*(m: RuleMachine): int {.inline.} =
  ## The place in its file of the machine's last pattern.
  m.last

iterator patternIndices*(m: RuleMachine): int =
  ## The places of the machine's patterns in their file.
  for part in m.parts:
    yield int(part.index)

proc stateBytes(m: RuleMachine): int {.inline.} =
  ## About what a state of the machine takes: its vectors, twice with the
  ## index, its moves and its best.
  32 * m.words + 4 * m.classes + 40

proc forget(d: var MachineDfa) =
  automata().machineBytes -= d.count * d.stateBytes
  d = MachineDfa()

proc stateOf(d: var MachineDfa, m: RuleMachine, vecs: seq[uint64]): int32 =
  ## The state of `vecs`, added if it is new, or -1 when it would pass the
  ## limit of the automata in use or the automaton's own, which gives it up
  ## for good.
  result = d.index.getOrDefault(vecs, -1)
  if result >= 0:
    return
  if automata().machineBytes + d.stateBytes > machineLimit():
    return -1
  if d.count >= machineMaxStates:
    let id = d.id
    forget(d)
    d.id = id
    d.gaveUp = true
    return -1
  result = int32(d.count)
  inc d.count
  automata().machineBytes += d.stateBytes
  d.index[vecs] = result
  d.vecs.add vecs
  for _ in 0 ..< m.classes:
    d.moves.add -1
  d.best.add bestOf(m, vecs, true)
  d.best.add bestOf(m, vecs, false)

proc dfaOf(m: RuleMachine): ptr MachineDfa =
  ## The automaton of `m` in the automata in use, started if they have
  ## none, or nil when it has given up or they have no room for it.
  let a = automata()
  let at = a.machineIndex.getOrDefault(m.id, -1)
  if at >= 0:
    result = a.machines[at].addr
    return if result.gaveUp: nil else: result
  if a.machineBytes + 2 * stateBytes(m) > machineLimit():
    a.machines.setLen(0)
    a.machineIndex.clear
    a.machineBytes = 0
  a.machineIndex[m.id] = int32(a.machines.len)
  a.machines.add MachineDfa(id: m.id, stateBytes: stateBytes(m))
  result = a.machines[^1].addr
  discard stateOf(result[], m, newSeq[uint64](2 * m.words))
  discard stateOf(result[], m, m.start)
  if result.count < 2:
    # The thread has too little room even for these.
    forget(result[])
    result.gaveUp = true
    return nil

proc runMachine*(m: RuleMachine, text: string, tstart: int, isDir: bool): int =
  ## The last pattern of `m` that matches `text[tstart .. ^1]`, as
  ## `matchWithin` decides it with work to spare, or -1. The patterns must
  ## not pass the matcher's limit on the text (`fits`).
  assert not m.isEmpty and m.fits(text.len - tstart)
  when defined(shirabeTestHooks):
    inc machineRuns
  let d = dfaOf(m)
  var i = tstart
  if d == nil:
    machineKey = m.start
  else:
    let classes = m.classes
    let size = 2 * m.words
    var st = 1
    while true:
      if st == 0:
        # No state is left, so no later byte can bring a match back.
        return -1
      if i >= text.len:
        return d.best[2 * st + ord(not isDir)]
      let class = int(m.classOf[ord(text[i])])
      var next = d.moves[st * classes + class]
      if next < 0:
        machineKey.setLen(size)
        for j in 0 ..< size:
          machineKey[j] = d.vecs[st * size + j]
        stepMachine(m, machineKey, class)
        next = stateOf(d[], m, machineKey)
        if next < 0:
          # The automaton takes no more states; the vectors go on alone.
          inc i
          break
        d.moves[st * classes + class] = next
      st = int(next)
      inc i
  while i < text.len:
    when defined(shirabeTestHooks):
      inc machineStepped
    stepMachine(m, machineKey, int(m.classOf[ord(text[i])]))
    inc i
  bestOf(m, machineKey, isDir)
