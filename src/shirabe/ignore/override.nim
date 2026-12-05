## Globs given with a walk that take precedence over its ignore files, as
## rg's `--glob` does.

import std/[intsets, options, strutils, tables, unicode]
import ./[glob, globset]

export globset.IgnoreMatch

type
  TokenKind = enum
    tkLiteral ## One byte, given plainly or escaped
    tkAny ## `?`
    tkClass ## A bracket expression
    tkStar ## A run of `*`

  GlobNode = object
    ## One step of a trie of patterns: the token that leads here from the
    ## parent, read as git's matcher reads it in the whole pattern.
    child, sibling: int32 ## First child and next sibling, or -1
    kind: TokenKind
    ch: char ## The byte of a `tkLiteral`
    class: int32 ## Index into `classes` for a `tkClass`
    crosses: bool ## A `tkStar` that matches across `/`
    skipsSlash: bool ## A `tkStar` that may also skip the `/` after it
    final: bool ## A pattern ends here

  GlobMatcher = object
    ## The patterns one glob expands to. They share its `!`, trailing `/` and
    ## anchoring, so the glob matches when any of them does. A few are
    ## matched one by one; more are merged into a trie matched in one pass.
    negated, dirOnly, anchored: bool
    patterns: seq[IgnorePattern]
    nodes: seq[GlobNode] ## The trie, rooted at node 0, when not empty
    classes: seq[set[char]]

  Overrides* = object
    ## Parsed globs, in the order given. A glob includes the paths it matches
    ## and a glob with a leading `!` excludes them.
    globs: seq[GlobMatcher]
    count: int ## Patterns the globs expand to
    includes: int ## Globs without `!`

  GlobError* = object of ValueError ## A glob rg would refuse to parse.

const
  maxGlobAlternatives = 65536
    ## Patterns one glob may expand to, so nested `{...}` groups cannot
    ## multiply into a pattern list too long to hold. rg has no such cap; this
    ## one lets through sixteen two-way groups.
  maxGlobBytes = 1 shl 22
    ## Text all the patterns of one glob may hold together, so a long literal
    ## next to a few groups cannot fill memory with copies of itself. The trie
    ## built from them takes a node of about 20 bytes per byte at most.
  maxGlobNesting = 100 ## Depth of nested `{...}` groups rg accepts.
  maxListedPatterns = 8
    ## Patterns of one glob matched one by one; a glob that expands to more
    ## is merged into a trie, so each path is read once for all of them.
  maxGlobPatternBytes = 4 * 1024
    ## Longest pattern one glob may expand to. A longer one is refused.
  maxGlobTrieNodes = 256 * 1024
    ## Most trie nodes one glob may build. Long alternatives that share little
    ## would otherwise hold hundreds of megabytes while the trie is built.
  maxGlobsBytes = 4 * 1024 * 1024 ## Text all globs of one walk may hold together.
  maxGlobsPatterns = 65536 ## Patterns all globs of one walk may expand to together.
  maxGlobWork = 8 * 1024 * 1024
    ## Most matcher work one path may take over all its globs. A path past
    ## this does not match, so many globs cannot hold up one path.

when defined(shirabeTestHooks):
  var globTrieNodeLimit* {.threadvar.}: int
    ## Lowers `maxGlobTrieNodes` for tests; zero keeps the built-in limit.
  var globWorkLimit* {.threadvar.}: int
    ## Lowers `maxGlobWork` for tests; zero keeps the built-in limit.

proc trieNodeLimit(): int {.inline.} =
  when defined(shirabeTestHooks):
    if globTrieNodeLimit > 0: globTrieNodeLimit else: maxGlobTrieNodes
  else:
    maxGlobTrieNodes

proc globWork(): int {.inline.} =
  when defined(shirabeTestHooks):
    if globWorkLimit > 0: globWorkLimit else: maxGlobWork
  else:
    maxGlobWork

proc mulCapped(a, b: int): int =
  ## `a * b` for counts that are never negative, held at `high(int)` instead
  ## of overflowing.
  if a != 0 and b > high(int) div a:
    high(int)
  else:
    a * b

proc addCapped(a, b: int): int =
  if b > high(int) - a:
    high(int)
  else:
    a + b

proc textBytes(patterns: openArray[string]): int =
  for pattern in patterns:
    result += pattern.len

proc globError(glob, reason: string): ref GlobError =
  const maxShown = 200
  var shown = glob
  if glob.len > maxShown:
    # Cut before a whole character, so the message stays valid UTF-8.
    var cut = maxShown
    while cut > 0 and (ord(glob[cut]) and 0xC0) == 0x80:
      dec cut
    shown = glob[0 ..< cut] & "..."
  newException(GlobError, "error parsing glob '" & shown & "': " & reason)

type ClassRange = tuple[lo, hi: Rune]

proc posixRanges(name: string): seq[ClassRange] =
  ## Ranges of a `[:name:]` class as rg's globset lists them, so a `-` after
  ## the class extends its last range. Empty for a name rg does not know.
  proc r(lo, hi: char): ClassRange =
    (Rune(ord(lo)), Rune(ord(hi)))

  case name
  of "alnum":
    @[r('0', '9'), r('A', 'Z'), r('a', 'z')]
  of "alpha":
    @[r('A', 'Z'), r('a', 'z')]
  of "blank":
    @[r('\t', '\t'), r(' ', ' ')]
  of "cntrl":
    @[r('\0', '\x1F'), r('\x7F', '\x7F')]
  of "digit":
    @[r('0', '9')]
  of "graph":
    @[r('!', '~')]
  of "lower":
    @[r('a', 'z')]
  of "print":
    @[r(' ', '~')]
  of "punct":
    @[r('!', '/'), r(':', '@'), r('[', '`'), r('{', '~')]
  of "space":
    @[
      r('\t', '\t'),
      r('\n', '\n'),
      r('\v', '\v'),
      r('\f', '\f'),
      r('\r', '\r'),
      r(' ', ' '),
    ]
  of "upper":
    @[r('A', 'Z')]
  of "xdigit":
    @[r('0', '9'), r('A', 'F'), r('a', 'f')]
  else:
    @[]

proc posixName(text: string, i: int): Option[string] =
  ## The name of the `[:name:]` class at `text[i]`, read as rg's globset
  ## reads it: lowercase letters only, closed by `:]`.
  if i + 1 >= text.len or text[i] != '[' or text[i + 1] != ':':
    return none(string)
  var j = i + 2
  while j < text.len and text[j] in {'a' .. 'z'}:
    inc j
  if j + 1 < text.len and text[j] == ':' and text[j + 1] == ']':
    return some(text[i + 2 ..< j])

proc addMember(result: var string, c: Rune) =
  ## Writes `c` as one member of a bracket expression for git's matcher,
  ## escaping the ASCII bytes that matcher could read as syntax.
  if c.int < 0x80:
    let ch = char(c.int)
    if ch notin {'a' .. 'z', 'A' .. 'Z', '0' .. '9'}:
      result.add '\\'
    result.add ch
  else:
    result.add $c

proc parseClass(glob, text: string, i: var int): string =
  ## Reads the bracket expression at `text[i]` as rg's globset does and
  ## returns it in git's syntax, leaving `i` just past it. A `]` or `-` right
  ## after the opening (and any `!` or `^`) is a member, the first `]` after
  ## that closes it, and a backslash is a member, not an escape as in git.
  ## A `-` sets the end of the range before it, so `[a-c-b]` holds `a` to
  ## `b`, and an end that comes before its start is refused. A `[:name:]`
  ## class adds its ranges, the last of which a `-` extends; one rg does not
  ## know adds a `[` alone, as in rg. Every range is written out, so git's
  ## matcher sees the members rg would.
  inc i
  var negated = false
  if i < text.len and text[i] in {'!', '^'}:
    negated = true
    inc i
  var ranges: seq[ClassRange]
  var first = true
  var inRange = false
  while true:
    if i >= text.len:
      raise globError(glob, "unclosed character class; missing ']'")
    var c: Rune
    let at = i
    fastRuneAt(text, i, c)
    if c == Rune(']') and not first:
      break
    if c == Rune('-') and not first and not inRange:
      inRange = true
    elif inRange:
      if c <% ranges[^1].lo:
        raise globError(glob, "invalid range; '" & $ranges[^1].lo & "' > '" & $c & "'")
      ranges[^1].hi = c
      inRange = false
    else:
      let name = posixName(text, at)
      if name.isSome:
        i = at + name.get.len + 4
        let posix = posixRanges(name.get)
        if posix.len > 0:
          ranges.add posix
        else:
          ranges.add (c, c)
      else:
        ranges.add (c, c)
    first = false
  if inRange:
    ranges.add (Rune('-'), Rune('-'))
  result = if negated: "[!" else: "["
  for r in ranges:
    # git's matcher reads a NUL as the end of the pattern, and no path holds
    # one, so a range from NUL starts at the next byte instead.
    var lo = r.lo
    if lo == Rune(0):
      if r.hi == Rune(0):
        continue
      lo = Rune(1)
    result.addMember lo
    if r.hi != lo:
      result.add '-'
      result.addMember r.hi
  result.add ']'

proc tooLarge(glob: string): ref GlobError =
  globError(
    glob,
    "expands to too many patterns (more than " & $maxGlobAlternatives & ", or " &
      $maxGlobBytes & " bytes in all)",
  )

proc expandBraces(
    glob, text: string, i: var int, depth: int, bytes: var int
): seq[string] =
  ## Expands the `{a,b}` groups of `text` from `i` into one pattern for each
  ## choice of alternatives, keeping escapes as they are and writing each
  ## bracket expression in git's syntax. Inside a group, at a `depth` above
  ## zero, it stops at the `,` or `}` that ends the alternative. `bytes` is
  ## set to the text the patterns hold together. As in rg, an empty
  ## alternative is dropped unless all of them are empty.
  result = @[""]
  bytes = 0
  var literal = ""
  let nested = depth > 0
  template flush() =
    if literal.len > 0:
      bytes = addCapped(bytes, mulCapped(literal.len, result.len))
      if bytes > maxGlobBytes:
        raise tooLarge(glob)
      for pattern in result.mitems:
        pattern.add literal
      literal.setLen 0

  while i < text.len:
    case text[i]
    of '\\':
      if i + 1 >= text.len:
        raise globError(glob, "dangling '\\'")
      literal.add text[i .. i + 1]
      i += 2
    of '[':
      literal.add parseClass(glob, text, i)
    of '{':
      if depth >= maxGlobNesting:
        raise globError(glob, "alternate groups nested too deeply")
      flush()
      inc i
      var alternatives: seq[string]
      var alternativeBytes = 0
      while true:
        var expandedBytes = 0
        let expanded = expandBraces(glob, text, i, depth + 1, expandedBytes)
        if i >= text.len:
          raise globError(
            glob, "unclosed alternate group; missing '}' (maybe escape '{' with '[{]'?)"
          )
        # An alternative that only expands to empty text, such as `{}`,
        # compiles to nothing in rg and is dropped like an empty one.
        if expandedBytes > 0:
          # Checked before each alternative is kept, so a group of many
          # large alternatives fails before it holds them all.
          let count = alternatives.len + expanded.len
          alternativeBytes += expandedBytes
          let total =
            addCapped(mulCapped(bytes, count), mulCapped(alternativeBytes, result.len))
          if mulCapped(result.len, count) > maxGlobAlternatives or total > maxGlobBytes:
            raise tooLarge(glob)
          alternatives.add expanded
        inc i
        if text[i - 1] == '}':
          break
      if alternatives.len == 0:
        alternatives.add ""
      var product = newSeqOfCap[string](result.len * alternatives.len)
      for head in result:
        for tail in alternatives:
          product.add head & tail
      result = product
      bytes = textBytes(result)
    of '}':
      if nested:
        break
      raise globError(
        glob, "unopened alternate group; missing '{' (maybe escape '}' with '[}]'?)"
      )
    of ',':
      if nested:
        break
      literal.add ','
      inc i
    else:
      literal.add text[i]
      inc i
  flush()

type TokenKey =
  tuple[parent: int32, kind: TokenKind, data: int32, crosses, skipsSlash: bool]

proc classKey(members: set[char]): string =
  result = newString(sizeof(members))
  copyMem(addr result[0], unsafeAddr members, sizeof(members))

proc addToTrie(
    m: var GlobMatcher,
    glob: string,
    text: string,
    index: var Table[TokenKey, int32],
    classIndex: var Table[string, int32],
) =
  ## Adds one pattern to the trie, split into the tokens git's matcher would
  ## read in it. A pattern that matcher could never match is left out.
  # The matcher steps past the `/` that anchors a pattern before it reads
  # the rest.
  let text =
    if m.anchored and text.startsWith('/'):
      text[1 .. ^1]
    else:
      text
  if text.len == 0:
    return
  # The tokens are read before any is added, so a malformed pattern adds no
  # dead branch.
  var tokens: seq[TokenKey]
  var i = 0
  while i < text.len:
    var token: TokenKey
    case text[i]
    of '\\':
      if i + 1 >= text.len:
        return
      token.kind = tkLiteral
      token.data = int32(ord(text[i + 1]))
      i += 2
    of '?':
      token.kind = tkAny
      inc i
    of '[':
      var members: set[char]
      let next = classMembers(text, i, members)
      if next < 0:
        return
      let key = classKey(members)
      var class = classIndex.getOrDefault(key, -1)
      if class < 0:
        class = int32(m.classes.len)
        m.classes.add members
        classIndex[key] = class
      token.kind = tkClass
      token.data = class
      i = next
    of '*':
      var e = i + 1
      while e < text.len and text[e] == '*':
        inc e
      token.kind = tkStar
      token.crosses = isStarStarAtSegmentBoundary(text, i, e)
      token.skipsSlash = token.crosses and e < text.len and text[e] == '/'
      i = e
    else:
      token.kind = tkLiteral
      token.data = int32(ord(text[i]))
      inc i
    tokens.add token
  var node = 0'i32
  for token in tokens:
    var key = token
    key.parent = node
    var child = index.getOrDefault(key, -1)
    if child < 0:
      if m.nodes.len >= trieNodeLimit():
        raise globError(
          glob, "expands to a trie of more than " & $trieNodeLimit() & " nodes"
        )
      child = int32(m.nodes.len)
      var added = GlobNode(
        child: -1,
        sibling: m.nodes[node].child,
        kind: token.kind,
        class: -1,
        crosses: token.crosses,
        skipsSlash: token.skipsSlash,
      )
      case token.kind
      of tkLiteral:
        added.ch = char(token.data)
      of tkClass:
        added.class = token.data
      else:
        discard
      m.nodes.add added
      m.nodes[node].child = child
      index[key] = child
    node = child
  m.nodes[node].final = true

proc slashChild(m: GlobMatcher, node: int32, work: var int): int32 =
  ## The child of `node` reached by a literal `/`, or -1. Each child tried
  ## takes a step of `work`.
  var c = m.nodes[node].child
  while c >= 0:
    dec work
    if m.nodes[c].kind == tkLiteral and m.nodes[c].ch == '/':
      return c
    c = m.nodes[c].sibling
  -1

proc push(list: var seq[int32], seen: var IntSet, state: int32) =
  if not seen.containsOrIncl(state):
    list.add state

proc close(
    m: GlobMatcher, n: int32, list: var seq[int32], seen: var IntSet, work: var int
): bool =
  ## Adds the states reachable without reading a byte: a star may match
  ## nothing, and a `**/` may also skip its `/`, but only before it has
  ## read anything. Each state and child it tries takes a step of `work`;
  ## returns false when the path's work runs out.
  var j = 0
  while j < list.len:
    if work <= 0:
      return false
    dec work
    let state = list[j]
    inc j
    if state >= n:
      push(list, seen, state - n)
      continue
    var c = m.nodes[state].child
    while c >= 0:
      if work <= 0:
        return false
      dec work
      if m.nodes[c].kind == tkStar:
        push(list, seen, c)
        if m.nodes[c].skipsSlash:
          let slash = slashChild(m, c, work)
          if slash >= 0:
            push(list, seen, slash)
      c = m.nodes[c].sibling
  true

proc matchTrie(m: GlobMatcher, path: string, tstart: int, work: var int): MatchVerdict =
  ## Runs git's matcher for every pattern of the trie at once on
  ## `path[tstart .. ^1]`. A state below `nodes.len` waits at that node; one
  ## at `nodes.len + k` is the star that leads to node `k` consuming bytes.
  ## Each state and child it tries takes a step of `work`.
  let n = int32(m.nodes.len)
  var cur, next: seq[int32]
  var seen = initIntSet()

  cur.add 0
  seen.incl 0
  if not close(m, n, cur, seen, work):
    return mvOutOfWork
  for i in tstart ..< path.len:
    let ch = path[i]
    next.setLen 0
    seen = initIntSet()
    for state in cur:
      if work <= 0:
        return mvOutOfWork
      dec work
      if state >= n:
        let star = state - n
        if m.nodes[star].crosses or ch != '/':
          push(next, seen, state)
        continue
      var c = m.nodes[state].child
      while c >= 0:
        if work <= 0:
          return mvOutOfWork
        dec work
        let node = m.nodes[c]
        case node.kind
        of tkLiteral:
          if node.ch == ch:
            push(next, seen, c)
        of tkAny:
          if ch != '/':
            push(next, seen, c)
        of tkClass:
          if ch in m.classes[node.class]:
            push(next, seen, c)
        of tkStar:
          if node.crosses or ch != '/':
            push(next, seen, n + c)
        c = node.sibling
    if next.len == 0:
      return mvNo
    if not close(m, n, next, seen, work):
      return mvOutOfWork
    swap(cur, next)
  for state in cur:
    if state < n and m.nodes[state].final:
      return mvYes
  mvNo

proc matches(
    m: GlobMatcher, path: string, nameAt: int, isDir: bool, work: var int
): MatchVerdict =
  ## Whether any pattern of the glob matches, charging its steps to `work`.
  ## `nameAt` is `nameStart(path)`.
  if m.nodes.len == 0:
    for pattern in m.patterns:
      let verdict = pattern.matchWithin(path, nameAt, isDir, work)
      if verdict != mvNo:
        return verdict
    return mvNo
  if m.dirOnly and not isDir:
    dec work
    return mvNo
  matchTrie(m, path, if m.anchored: 0 else: nameAt, work)

proc parseOverrides*(globs: openArray[string]): Overrides =
  ## Parses each glob as one ignore file line, expanding its `{a,b}` groups
  ## into one pattern per alternative that keeps the line's `!`, trailing `/`
  ## and anchoring. Unlike a line read from a file, a trailing CR and a NUL
  ## stay part of the glob, as in rg; no path holds a NUL, so a glob with one
  ## matches nothing. Only a `/` that starts the line anchors it: one that
  ## starts an alternative, as in `{/a,b}`, is literal, so that alternative
  ## matches no relative path. A blank glob or one that starts with `#` is
  ## dropped, as rg drops it. A backslash before the trailing `/` is dropped
  ## too, as in rg, so `build\/` is the directory glob `build/`, and `\/` or
  ## `!\/`, which leave nothing else, match every directory. Raises
  ## `GlobError` for a glob rg refuses: an unclosed bracket expression or
  ## group, a reversed range such as `[z-a]`, a stray `}`, a trailing
  ## backslash, groups nested more than 100 deep, or a glob that is not valid
  ## UTF-8. A glob that expands to more than 65536 patterns, to more than
  ## 4 MiB of them, or to a pattern longer than 4 KiB, is refused as well, as
  ## is any set of globs whose patterns together pass 65536 or 4 MiB.
  var totalBytes, totalPatterns = 0
  for glob in globs:
    if validateUtf8(glob) >= 0:
      raise globError(glob, "glob is not valid UTF-8")
    let parsed = parseGlobLine(glob)
    if parsed.isNone:
      continue
    var i = 0
    var bytes = 0
    let texts = expandBraces(glob, parsed.get.text, i, depth = 0, bytes)
    for text in texts:
      if text.len > maxGlobPatternBytes:
        raise globError(
          glob, "expands to a pattern longer than " & $maxGlobPatternBytes & " bytes"
        )
    totalBytes = addCapped(totalBytes, bytes)
    totalPatterns = addCapped(totalPatterns, texts.len)
    if totalBytes > maxGlobsBytes or totalPatterns > maxGlobsPatterns:
      raise globError(
        glob,
        "the globs together expand to more than " & $maxGlobsPatterns & " patterns or " &
          $maxGlobsBytes & " bytes",
      )
    var m = GlobMatcher(
      negated: parsed.get.negated,
      dirOnly: parsed.get.dirOnly,
      anchored: parsed.get.anchored,
    )
    # `matches` drops a leading `/` as the anchor, so an alternative that
    # brings its own matches nothing instead.
    let ownSlash = not parsed.get.text.startsWith('/')
    if texts.len <= maxListedPatterns:
      for text in texts:
        var pattern =
          parsed.get.withText(if ownSlash and text.startsWith('/'): "" else: text)
        pattern.compile
        m.patterns.add move(pattern)
    else:
      m.nodes.add GlobNode(child: -1, sibling: -1)
      var index = initTable[TokenKey, int32]()
      var classIndex = initTable[string, int32]()
      for text in texts:
        if not (ownSlash and text.startsWith('/')):
          m.addToTrie(glob, text, index, classIndex)
    result.count += texts.len
    if not m.negated:
      inc result.includes
    result.globs.add m

proc len*(overrides: Overrides): int =
  ## Patterns the globs expand to.
  overrides.count

proc match*(overrides: Overrides, path: string, isDir: bool): IgnoreMatch =
  ## Returns the verdict of the last glob that matches `path`, which is
  ## relative to the walk root and may use native separators. A file that no
  ## glob matches is ignored once any glob includes paths; a directory is
  ## left to the ignore files, so the walk still looks for files below it.
  ## The globs are tried from the last, so a path that runs out of matcher
  ## work before one decides it is `imUndecided`.
  if overrides.globs.len == 0:
    return imNone
  when defined(windows):
    if '\\' in path:
      return match(overrides, path.replace('\\', '/'), isDir)
  var work = globWork()
  let nameAt = nameStart(path)
  for k in countdown(overrides.globs.high, 0):
    if work <= 0:
      return imUndecided
    case overrides.globs[k].matches(path, nameAt, isDir, work)
    of mvYes:
      return if overrides.globs[k].negated: imIgnored else: imWhitelisted
    of mvOutOfWork:
      return imUndecided
    of mvNo:
      discard
  if overrides.includes > 0 and not isDir:
    result = imIgnored
