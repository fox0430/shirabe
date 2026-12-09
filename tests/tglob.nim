import std/[options, random, strutils, unicode, unittest]
import shirabe/ignore/[glob, globset, override]

template parseOk(line: string): IgnorePattern =
  ## A template, not a proc: `check` only marks the test failed where the
  ## test's status is in scope.
  let parsed = parseIgnoreLine(line)
  check parsed.isSome
  parsed.get

template matchLine(line, path: string, isDir = false): bool =
  matches(parseOk(line), path, isDir)

suite "ignore pattern parsing":
  test "blank lines and comments":
    check parseIgnoreLine("").isNone
    check parseIgnoreLine("# comment").isNone
    check parseIgnoreLine("   ").isNone
    check parseIgnoreLine("\r").isNone
    check parseIgnoreLine("\t").isSome

  test "leading spaces are literal":
    let pattern = parseOk("  # not a comment")
    check pattern.text == "  # not a comment"
    check not pattern.negated

  test "negation":
    let negated = parseOk("!foo")
    check negated.negated
    check negated.text == "foo"

    let doubled = parseOk("!!foo")
    check doubled.negated
    check doubled.text == "!foo"

    let escaped = parseOk("\\!foo")
    check not escaped.negated
    check escaped.text == "\\!foo"

  test "directories only":
    let pattern = parseOk("dir/")
    check pattern.dirOnly
    check not pattern.anchored
    check pattern.text == "dir"

    let nested = parseOk("/a/dir/")
    check nested.dirOnly
    check nested.anchored
    check nested.text == "/a/dir"

  test "anchoring":
    check parseOk("/top.txt").anchored
    check parseOk("mid/deep.txt").anchored
    check parseOk("a/b/").anchored
    check not parseOk("*.log").anchored
    check not parseOk("dir/").anchored
    check parseOk("**/gen").anchored

  test "trailing spaces":
    check parseOk("foo ").text == "foo"
    check parseOk("foo   ").text == "foo"
    check parseOk("foo\\ ").text == "foo\\ "
    check parseOk("foo\\\\ ").text == "foo\\\\"
    check parseOk("foo\t").text == "foo\t"
    check parseOk("foo \t").text == "foo \t"
    check parseOk("foo \\").text == "foo \\"

  test "carriage returns":
    check parseOk("foo\r").text == "foo"
    check parseOk("foo \r").text == "foo"
    check parseOk("foo\t\r").text == "foo\t"
    check parseOk("foo\\ \r").text == "foo\\ "

  test "lines without a pattern":
    check parseIgnoreLine("!").isNone
    check parseIgnoreLine("/").isNone
    check parseIgnoreLine("!/").isNone
    check parseIgnoreLine("  \r").isNone

  test "a NUL ends the line":
    check parseOk("a\0b").text == "a"
    check parseOk("a\0b\r").text == "a"
    check parseOk("a\r\0b").text == "a\r"
    check parseOk("x \0b").text == "x"
    check parseOk("d/\0b").dirOnly
    check parseIgnoreLine("\0b").isNone
    check parseIgnoreLine("!\0b").isNone
    let patterns = parseIgnoreFile("a\0b\nc\n")
    check patterns.len == 2
    check matches(patterns[0], "a", false)

  test "negated directory pattern":
    let pattern = parseOk("!dir/")
    check pattern.negated
    check pattern.dirOnly
    check pattern.text == "dir"

  test "parsing a file":
    let patterns = parseIgnoreFile("\xEF\xBB\xBFa.txt\r\nb.txt")
    check patterns.len == 2
    check patterns[0].text == "a.txt"
    check patterns[1].text == "b.txt"

  test "the BOM is removed only at the start":
    let patterns = parseIgnoreFile("\xEF\xBB\xBF# comment\n\xEF\xBB\xBFb\n")
    check patterns.len == 1
    check patterns[0].text == "\xEF\xBB\xBFb"

  test "a line cap counts the line as the parser reads it":
    var tooLong = 0
    let crlf =
      parseIgnoreRulesAtMost("x".repeat(4096) & "\r\n", high(int), 4096, tooLong)
    check crlf.isSome
    check crlf.get.len == 1
    check tooLong == 0
    tooLong = 0
    let nul = parseIgnoreRulesAtMost(
      "*.log\0" & "x".repeat(5000) & "\n", high(int), 4096, tooLong
    )
    check nul.isSome
    check nul.get.len == 1
    check tooLong == 0
    tooLong = 0
    discard parseIgnoreRulesAtMost("x".repeat(4097) & "\r\n", high(int), 4096, tooLong)
    check tooLong == 1

  test "a line cap leaves out comments and the trailing spaces git drops":
    var tooLong = 0
    let comment = parseIgnoreRulesAtMost(
      "#" & "x".repeat(5000) & "\n*.log\n", high(int), 4096, tooLong
    )
    check comment.isSome
    check comment.get.len == 1
    check tooLong == 0
    let spaces =
      parseIgnoreRulesAtMost("foo" & " ".repeat(5000) & "\n", high(int), 4096, tooLong)
    check spaces.isSome
    check spaces.get.len == 1
    check spaces.get.patterns[0].text == "foo"
    check tooLong == 0
    # An escaped space stays in the pattern, so it counts.
    discard parseIgnoreRulesAtMost(
      "x".repeat(4095) & "\\" & " ".repeat(10) & "\n", high(int), 4096, tooLong
    )
    check tooLong == 1
    let escapedSlash = parseIgnoreRulesAtMost(
      "x".repeat(4094) & "\\\\" & " ".repeat(10) & "\n", high(int), 4096, tooLong
    )
    check escapedSlash.isSome
    check escapedSlash.get.len == 1
    check tooLong == 0

  test "invalid UTF-8 keeps the following lines":
    let patterns = parseIgnoreFile("\xFF\xFE*\nok.txt\n")
    check patterns.len == 2
    check patterns[0].text == "\xFF\xFE*"
    check patterns[1].text == "ok.txt"

  test "empty and unreadable-looking content":
    check parseIgnoreFile("").len == 0
    check parseIgnoreFile("\n\n").len == 0
    check parseIgnoreFile("\xEF\xBB\xBF").len == 0

suite "ignore pattern matching":
  test "anchored patterns":
    check matchLine("/top.txt", "top.txt")
    check not matchLine("/top.txt", "sub/top.txt")
    check matchLine("mid/deep.txt", "mid/deep.txt")
    check not matchLine("mid/deep.txt", "d/mid/deep.txt")
    check not matchLine("mid/deep.txt", "mid/deep.txt/x")
    check not matchLine("/foo/", "a/foo", true)

  test "basename patterns":
    check matchLine("*.log", "x.log")
    check matchLine("*.log", "d/x.log")
    check matchLine("*.log", "x.log", true)
    check not matchLine("*.log", "x.log/y")
    check matchLine("foo", "foo")
    check matchLine("foo", "a/foo")
    check not matchLine("foo", "a/foobar")

  test "directories only":
    check matchLine("foo/", "foo", true)
    check matchLine("foo/", "a/foo", true)
    check not matchLine("foo/", "foo", false)
    check matchLine("**/", "a", true)
    check not matchLine("**/", "a", false)

  test "wildcards do not cross slashes":
    check matchLine("a/*", "a/b")
    check not matchLine("a/*", "a/b/c")
    check matchLine("a/?", "a/b")
    check not matchLine("a/?", "a/bc")
    check not matchLine("x/a[!x]b", "x/a/b")
    check matchLine("x/a[!x]b", "x/acb")
    check not matchLine("*a*b", "xa/yb")
    check matchLine("x/*a*b", "x/yayb")
    check not matchLine("x/*a*b", "x/ya/yb")
    check matchLine("a/*/c", "a/b/c")
    check not matchLine("a/*/c", "a/b/d/c")

  test "bracket expressions":
    check matchLine("[[:digit:]].txt", "1.txt")
    check not matchLine("[[:digit:]].txt", "12.txt")
    check not matchLine("[[:digit:]].txt", "a.txt")
    check not matchLine("[[:digit:]].txt", "d].txt")
    check matchLine("[a-c].txt", "b.txt")
    check not matchLine("[a-c].txt", "d.txt")
    check matchLine("[!abc].txt", "d.txt")
    check matchLine("[!abc].txt", "].txt")
    check not matchLine("[!abc].txt", "a.txt")
    check matchLine("[^abc].txt", "d.txt")
    check matchLine("[]a].txt", "].txt")
    check matchLine("[]a].txt", "a.txt")
    check not matchLine("[]a].txt", "b.txt")
    check matchLine("[-a].txt", "-.txt")
    check matchLine("[[:alpha:]][[:digit:]].txt", "A9.txt")
    check not matchLine("[[:bogus:]].txt", "b.txt")
    check not matchLine("[abc.txt", "a.txt")
    check matchLine("\\[a\\].txt", "[a].txt")
    check matchLine("[\\]].txt", "].txt")

  test "the space class is git's":
    for ch in [' ', '\t', '\n', '\r']:
      check matchLine("sp[[:space:]]x", "sp" & ch & "x")
    for ch in ['\v', '\f']:
      check not matchLine("sp[[:space:]]x", "sp" & ch & "x")

  test "each POSIX class holds the bytes of git's sane_ctype":
    proc inClass(name: string, ch: char): bool =
      let alpha = ch in {'a' .. 'z', 'A' .. 'Z'}
      let digit = ch in {'0' .. '9'}
      let graph = ord(ch) > 32 and ord(ch) < 127
      case name
      of "alnum":
        alpha or digit
      of "alpha":
        alpha
      of "blank":
        ch == ' ' or ch == '\t'
      of "cntrl":
        ord(ch) < 32 or ord(ch) == 127
      of "digit":
        digit
      of "graph":
        graph
      of "lower":
        ch >= 'a' and ch <= 'z'
      of "print":
        graph or ch == ' '
      of "punct":
        graph and not alpha and not digit
      of "space":
        ch in {' ', '\t', '\n', '\r'}
      of "upper":
        ch >= 'A' and ch <= 'Z'
      of "xdigit":
        digit or ch in {'a' .. 'f', 'A' .. 'F'}
      else:
        false

    for name in [
      "alnum", "alpha", "blank", "cntrl", "digit", "graph", "lower", "print", "punct",
      "space", "upper", "xdigit",
    ]:
      for ch in '\x01' .. '\xFF':
        if ch == '/':
          continue
        let pattern = "x[[:" & name & ":]]"
        if wildmatch(pattern, "x" & ch) != inClass(name, ch):
          checkpoint name & " " & $ord(ch)
          check wildmatch(pattern, "x" & ch) == inClass(name, ch)

  test "double star forms":
    check matchLine("**/gen", "gen")
    check matchLine("**/gen", "a/gen")
    check matchLine("**/gen", "a/b/gen")
    check not matchLine("**/gen", "genx")
    check not matchLine("**/gen", "a/genx")

    check matchLine("logs/**", "logs/x")
    check matchLine("logs/**", "logs/a/b")
    check not matchLine("logs/**", "logs")
    check not matchLine("logs/**", "x/logs/y")

    check matchLine("a/**/z.txt", "a/z.txt")
    check matchLine("a/**/z.txt", "a/b/z.txt")
    check matchLine("a/**/z.txt", "a/b/c/z.txt")
    check not matchLine("a/**/z.txt", "b/a/z.txt")
    check not matchLine("a/**/z.txt", "a/z.txt/x")

    check matchLine("q/***/z", "q/z")
    check matchLine("q/***/z", "q/m/z")
    check matchLine("q/***/z", "q/m/n/z")
    check not matchLine("q/***/z", "r/q/z")

    check matchLine("a/a**b", "a/ab")
    check matchLine("a/a**b", "a/axb")
    check not matchLine("a/a**b", "a/x/axb")
    check matchLine("a/**b", "a/b")
    check matchLine("a/**b", "a/xb")
    check not matchLine("a/**b", "a/x/b")

    check matchLine("/**/x", "x")
    check matchLine("/**/x", "a/x")
    check not matchLine("/**/x", "a/y")

  test "failing stars give up early":
    # Without git's aborts these take exponential time.
    let many = repeat('a', 40)
    check not wildmatch(repeat("*a", 20) & "*b", many)
    check not wildmatch(repeat("**/a", 20) & "/b", repeat("a/", 40) & "c")
    check not wildmatch(repeat("*a", 20) & "*/b", many & "/c")
    check wildmatch(repeat("*a", 20) & "*b", many & "b")
    check wildmatch("**/*a*b", "x/y/zab")
    check wildmatch("*/b", "a/b")
    check not wildmatch("*b", "a/b")

  test "deep **/ chains do not exhaust the stack":
    # A chain this long overflowed the recursive matcher before it could fail.
    let chain = repeat("**/", 3000) & "x"
    check wildmatch(chain, "a/x")
    check not wildmatch(chain, "a/y")
    check wildmatch("a/" & repeat("**/", 500) & "x", "a/b/c/d/x")

  test "a chain of ** segments is read as one":
    check parseOk("a/**/**/b").text == "a/**/b"
    check parseOk("/" & repeat("**/", 1360) & "q?").text == "/**/q?"
    check parseOk("x/**/***").text == "x/**"
    check parseOk("**/***/**/y").text == "**/y"
    # The pattern stays anchored by the `/` it lost.
    check parseOk("**/**").text == "**"
    check parseOk("**/**").anchored
    # Only whole `**` segments go; escapes and classes are read past.
    check parseOk("**/**x").text == "**/**x"
    check parseOk("a\\**/**/b").text == "a\\**/**/b"
    check parseOk("[**/**]/**/**").text == "[**/**]/**"
    check parseOk("**\\/**").text == "**\\/**"

    check matchLine("a/**/**/b", "a/b")
    check matchLine("a/**/**/b", "a/m/n/b")
    check not matchLine("a/**/**/b", "x/a/b")
    check matchLine("**/**", "a/b/c")

  test "wildcard bytes count only patterns the matcher reads":
    check parseOk("foo").matcherBytes == 0
    check parseOk("*.o").matcherBytes == 0
    check parseOk("build*").matcherBytes == 0
    check parseOk("a?c").matcherBytes == 3
    check parseOk("/*.o").matcherBytes == 4
    check parseOk("!src/*.rs/").matcherBytes == 8
    let rules = parseIgnoreRules("foo\n*.o\na?c\n/*.o\n")
    check rules.matcherBytes == 7
    # A long run of stars counts as the `**` the matcher reads.
    check parseOk("a/" & repeat('*', 3000)).matcherBytes == 4
    check parseOk("/x" & repeat('*', 3000) & "y").matcherBytes == 5
    check parseOk("/x***y").matcherBytes == 5

  test "long star runs mean the same as **":
    let run = repeat('*', 1_000)
    check matchLine(run & "/x", "a/b/x")
    check not matchLine(run & "/x", "a/b/y")
    check matchLine("a/" & run & "b", "a/xb")
    check not matchLine("a/" & run & "b", "a/x/b")
    check matchLine(run, "a/b/c")
    check matchLine("a/" & run & "/b", "a/b")
    check wildmatch(run & ".log", "x.log")

  test "a long pattern matches as its short tail does":
    # A whole first segment in front of a short pattern and its path leaves
    # the verdict alone, but makes the pattern long enough that its states
    # span several words. The star keeps states live across the segment.
    var rng = initRand(20261205)
    const pieces = ["a", "b", "/", "*", "**", "**/", "?", "[ab]", "[!a]", "\\a"]
    const pathBytes = ['a', 'b', '/']
    let heads = [
      repeat('x', 150) & "?" & repeat('x', 150) & "/",
      repeat('x', 150) & "*" & repeat('x', 150) & "/",
    ]
    let pathHead = repeat('x', 301) & "/"
    for round in 0 ..< 3_000:
      var pat = ""
      for _ in 0 .. rng.rand(12):
        pat.add pieces[rng.rand(pieces.high)]
      var path = ""
      for _ in 0 .. rng.rand(24):
        path.add pathBytes[rng.rand(pathBytes.high)]
      let head = heads[rng.rand(heads.high)]
      let short = wildmatch(pat, path)
      let long = wildmatch(head & pat, pathHead & path)
      if long != short:
        checkpoint head[150] & " head, " & pat & " against " & path
        check long == short
        break

  test "the matcher agrees with a backtracking one":
    # The reference tries every way through the pattern; it is slow, but
    # plainly follows the rules: `*`, `?` and bracket expressions do not
    # match `/`, a `**` at a segment boundary does, and a `**/` may also
    # skip its slash before it has matched anything. The heads make the
    # pattern span one, two to four, and more words of states.
    proc refClass(
        p: string, pi: int, ch: char
    ): tuple[valid, matched: bool, next: int] =
      # Asks the bracket expression at `p[pi]` about one byte, step by step
      # as git's dowild does, without the set the matcher reads it into.
      proc at(i: int): char =
        if i < p.len:
          p[i]
        else:
          '\0'

      var i = pi + 1
      var pc = at(i)
      if pc == '^':
        pc = '!'
      let negated = pc == '!'
      if negated:
        inc i
        pc = at(i)
      var prev = '\0'
      var matched = false
      while true:
        if pc == '\0':
          return
        if pc == '\\':
          inc i
          pc = at(i)
          if pc == '\0':
            return
          matched = matched or ch == pc
        elif pc == '-' and prev != '\0' and at(i + 1) != '\0' and at(i + 1) != ']':
          inc i
          pc = at(i)
          if pc == '\\':
            inc i
            pc = at(i)
            if pc == '\0':
              return
          matched = matched or (ch >= prev and ch <= pc)
          pc = '\0'
        elif pc == '[' and at(i + 1) == ':':
          let s = i + 2
          i = s
          while at(i) != '\0' and at(i) != ']':
            inc i
          if at(i) == '\0':
            return
          if i - s - 1 < 0 or at(i - 1) != ':':
            i = s - 2
            pc = '['
            matched = matched or ch == '['
          else:
            let name = p[s ..< i - 1]
            let alpha = ch in {'a' .. 'z', 'A' .. 'Z'}
            let digit = ch in {'0' .. '9'}
            case name
            of "alpha":
              matched = matched or alpha
            of "digit":
              matched = matched or digit
            of "punct":
              matched =
                matched or (ord(ch) > 32 and ord(ch) < 127 and not alpha and not digit)
            else:
              return
            pc = '\0'
        else:
          matched = matched or ch == pc
        prev = pc
        inc i
        pc = at(i)
        if pc == ']':
          break
      (valid: true, matched: matched != negated and ch != '/', next: i + 1)

    proc reference(p: string, pi: int, t: string, ti: int): bool =
      if pi >= p.len:
        return ti == t.len
      case p[pi]
      of '*':
        var e = pi
        while e < p.len and p[e] == '*':
          inc e
        let crosses = isStarStarAtSegmentBoundary(p, pi, e)
        if crosses and e < p.len and p[e] == '/' and reference(p, e + 1, t, ti):
          return true
        var k = ti
        while true:
          if reference(p, e, t, k):
            return true
          if k >= t.len or (t[k] == '/' and not crosses):
            return false
          inc k
      of '\\':
        return
          pi + 1 < p.len and ti < t.len and t[ti] == p[pi + 1] and
          reference(p, pi + 2, t, ti + 1)
      of '?':
        return ti < t.len and t[ti] != '/' and reference(p, pi + 1, t, ti + 1)
      of '[':
        let cls = refClass(
          p,
          pi,
          if ti < t.len:
            t[ti]
          else:
            '\0',
        )
        return
          cls.valid and ti < t.len and cls.matched and reference(p, cls.next, t, ti + 1)
      else:
        return ti < t.len and t[ti] == p[pi] and reference(p, pi + 1, t, ti + 1)

    var rng = initRand(20261206)
    const pieces = [
      "a", "b", "/", "*", "**", "***", "**/", "/**/", "?", "[ab]", "[!a]", "[a-]",
      "[[:alpha:]]", "\\a", "\\/", "**\\/", "**/**/", "[", "\\", "[]a]", "[!/]",
      "[a-b-]", "[\\]a]", "[[:digit:]-]", "[[:punct:]]", "[[:bogus:]]", "[[:alpha]",
      "[^-b]", "[\\a-\\b]",
    ]
    const pathBytes = ['a', 'b', '/', '-', ']', '[', '1', ':']
    for round in 0 ..< 30_000:
      let width = [0, 100, 300][rng.rand(2)]
      var pat = repeat('?', width)
      for _ in 0 .. rng.rand(10):
        pat.add pieces[rng.rand(pieces.high)]
      var path = repeat('x', width)
      for _ in 0 .. rng.rand(20):
        path.add pathBytes[rng.rand(pathBytes.high)]
      let expected = reference(pat, 0, path, 0)
      if wildmatch(pat, path) != expected:
        checkpoint pat & " against " & path
        check wildmatch(pat, path) == expected
        break

  test "a match within a budget is undecided or has the unlimited verdict":
    # A budget short of the match's cost leaves it undecided or decided as
    # it is without a limit, never the other way; one that covers the cost
    # decides it and is charged the same. The heads make the pattern span
    # one, two to four, and more words of states.
    var rng = initRand(20261207)
    const pieces = [
      "a", "b", "/", "*", "**", "**/", "/**/", "?", "[ab]", "[!a]", "\\a", "**/**/",
      "[[:alpha:]]",
    ]
    const pathBytes = ['a', 'b', '/']
    for round in 0 ..< 20_000:
      let width = [0, 100, 300][rng.rand(2)]
      var line = repeat('?', width)
      for _ in 0 .. rng.rand(10):
        line.add pieces[rng.rand(pieces.high)]
      let parsed = parseIgnoreLine(line)
      if parsed.isNone:
        continue
      let pattern = parsed.get
      var path = repeat('x', width)
      for _ in 0 .. rng.rand(20):
        path.add pathBytes[rng.rand(pathBytes.high)]
      let isDir = rng.rand(1) == 1
      var work = high(int)
      let full = matchWithin(pattern, path, isDir, work)
      let cost = high(int) - work
      let budget = 1 + rng.rand(cost + 1)
      work = budget
      let limited = matchWithin(pattern, path, isDir, work)
      let ok =
        if budget >= cost:
          limited == full and work == budget - cost
        else:
          limited == mvOutOfWork or limited == full
      if not ok:
        checkpoint line & " against " & path & " within " & $budget & " of " & $cost
        check ok
        break

  when defined(shirabeTestHooks):
    test "a compiled pattern matches and costs as one read again":
      # The matcher reads a compiled pattern from what `compile` built, and
      # charges the reading and the masks as if it did them itself. The
      # heads make the pattern span one, two to four, and more words, some
      # read whole first and some as far as the states reach. The path holds
      # bytes that are no token's own, which share a mask with others the
      # same bracket expressions hold.
      var rng = initRand(20261205)
      const pieces = [
        "a", "b", "c", "/", "*", "**", "***", "**/", "/**/", "?", "[ab]", "[!a]",
        "[a-c]", "\\a", "**/**/", "[[:alpha:]]", "[b/]", "[d-z]", "[!d]", "[c-e]",
        "[\x80-\xff]",
      ]
      const pathBytes = ['a', 'b', 'c', '/', 'x', 'd', 'e', 'z', '\xff']
      compiledRuns = 0
      for round in 0 ..< 30_000:
        let width = [0, 60, 100, 190, 300, 700][rng.rand(5)]
        var line = repeat(['?', 'x', '*'][rng.rand(2)], width)
        for _ in 0 .. rng.rand(12):
          line.add pieces[rng.rand(pieces.high)]
        if rng.rand(3) == 0:
          line = "/" & line
        # A glob keeps its `**/**/` chains, and one `withText` made is
        # anchored without a leading `/`.
        let parsed =
          case rng.rand(2)
          of 0:
            parseIgnoreLine(line)
          of 1:
            parseGlobLine(line)
          else:
            some(parseGlobLine("a/b").get.withText(line))
        if parsed.isNone:
          continue
        var pattern = parsed.get
        pattern.compile
        var path = repeat('x', rng.rand(width))
        for _ in 0 .. rng.rand(30):
          path.add pathBytes[rng.rand(pathBytes.high)]
        let isDir = rng.rand(1) == 1
        let budget =
          if rng.rand(1) == 0:
            high(int)
          else:
            1 + rng.rand(4 * (pattern.text.len + path.len))
        var compiled = budget
        var read = budget
        compiledOff = false
        let a = matchWithin(pattern, path, isDir, compiled)
        compiledOff = true
        let b = matchWithin(pattern, path, isDir, read)
        compiledOff = false
        if a != b or compiled != read:
          checkpoint line & " against " & path & ": " & $a & " " & $compiled & " vs " &
            $b & " " & $read
          check false
          break
      check compiledRuns > 10_000

    test "a compiled pattern's automaton matches and costs as its stepped states":
      # Each pattern is matched against a few paths, so later matches move
      # along what earlier ones found. Some rounds lower what a thread
      # keeps, so the automata are dropped mid-match and the match goes on
      # stepping its states.
      var rng = initRand(20261209)
      const pieces = [
        "a", "b", "c", "/", "*", "**", "**/", "/**/", "?", "[ab]", "[!a]", "[a-c]",
        "\\a", "**/**/", "[[:alpha:]]", "[b/]", "[d-z]", "[\x80-\xff]",
      ]
      const pathBytes = ['a', 'b', 'c', '/', 'x', 'd', 'z', '\xff']
      dfaRuns = 0
      try:
        block rounds:
          for round in 0 ..< 20_000:
            let width = [0, 0, 60, 100, 190][rng.rand(4)]
            var line = repeat(['?', 'x', '*'][rng.rand(2)], width)
            for _ in 0 .. rng.rand(12):
              line.add pieces[rng.rand(pieces.high)]
            if rng.rand(3) == 0:
              line = "/" & line
            let parsed = parseIgnoreLine(line)
            if parsed.isNone:
              continue
            var pattern = parsed.get
            pattern.compile
            dfaByteLimit = [0, 0, 300, 600, 3000][rng.rand(4)]
            for _ in 0 .. 3:
              var path = repeat('x', rng.rand(width))
              for _ in 0 .. rng.rand(30):
                path.add pathBytes[rng.rand(pathBytes.high)]
              let isDir = rng.rand(1) == 1
              let budget =
                if rng.rand(1) == 0:
                  high(int)
                else:
                  1 + rng.rand(4 * (pattern.text.len + path.len))
              var viaDfa = budget
              var stepped = budget
              dfaOff = false
              let a = matchWithin(pattern, path, isDir, viaDfa)
              dfaOff = true
              let b = matchWithin(pattern, path, isDir, stepped)
              dfaOff = false
              if a != b or viaDfa != stepped:
                checkpoint line & " against " & path & ": " & $a & " " & $viaDfa & " vs " &
                  $b & " " & $stepped
                check false
                break rounds
      finally:
        dfaOff = false
        dfaByteLimit = 0
      check dfaRuns > 10_000

    test "a pattern of many states gives up its automaton with the same verdicts":
      # `*a` and then twelve `?` tell the last thirteen bytes apart, so random
      # paths reach more states than one automaton keeps.
      dropAutomata()
      var rng = initRand(20261210)
      var pattern = parseOk("/*a" & repeat('?', 12))
      pattern.compile
      for round in 0 ..< 20:
        var path = ""
        for _ in 0 ..< 2_000:
          path.add ['a', 'b'][rng.rand(1)]
        var viaDfa, stepped = high(int)
        dfaOff = false
        let a = matchWithin(pattern, path, false, viaDfa)
        dfaOff = true
        let b = matchWithin(pattern, path, false, stepped)
        dfaOff = false
        check a == b
        check viaDfa == stepped
      # The automaton was given up, so the pattern no longer runs on one.
      dfaRuns = 0
      var work = high(int)
      discard matchWithin(pattern, "ab", false, work)
      check dfaRuns == 0

    test "two patterns in use that share a slot keep one automaton":
      # Each compile takes the next id, so the 1024 compiles between them
      # put the two patterns in the same slot.
      var first = parseOk("/*a??")
      first.compile
      for _ in 0 ..< 1023:
        var filler = parseOk("/*c??")
        filler.compile
      var second = parseOk("/*b??")
      second.compile
      proc run(pattern: IgnorePattern, path: string, want: bool) =
        var viaDfa, stepped = high(int)
        dfaOff = false
        let a = matchWithin(pattern, path, false, viaDfa)
        dfaOff = true
        let b = matchWithin(pattern, path, false, stepped)
        dfaOff = false
        check a == b
        check (a == mvYes) == want
        check viaDfa == stepped

      dropAutomata()
      dfaStarts = 0
      dfaRuns = 0
      for _ in 0 ..< 100:
        run(first, "xaby", true)
        run(second, "xbcd", true)
        run(first, "xxb", false)
      # The first keeps its automaton; the second steps its states itself.
      check dfaStarts == 1
      check dfaRuns == 200
      # Once the first goes unused, the second takes the slot.
      for _ in 0 ..< 20:
        run(second, "xbcd", true)
      check dfaStarts == 2
      # Matched in turn, however far apart, neither takes the slot back.
      for _ in 0 ..< 1000:
        run(first, "xaby", true)
        run(second, "xbcd", true)
      check dfaStarts == 2

    test "a pattern with no room to start an automaton leaves the slot's":
      var first = parseOk("/*a??")
      first.compile
      for _ in 0 ..< 1023:
        var filler = parseOk("/*c??")
        filler.compile
      var second = parseOk("/*b??")
      second.compile
      dropAutomata()
      dfaStarts = 0
      var work = high(int)
      discard matchWithin(first, "xaby", false, work)
      check dfaStarts == 1
      # The first's states pass the limit, and too little text has been
      # matched to drop them, so the second has no room for an automaton.
      dfaByteLimit = 100
      try:
        for _ in 0 ..< 20:
          work = high(int)
          check matchWithin(second, "xbcd", false, work) == mvYes
        dfaRuns = 0
        work = high(int)
        check matchWithin(first, "xaby", false, work) == mvYes
        check dfaRuns == 1
        check dfaStarts == 1
      finally:
        dfaByteLimit = 0

    test "a match charges no more than its pattern's work bound":
      # Long runs of `?` keep many words of states live over the whole path,
      # bracket expressions make each byte's mask ask them all, and the path
      # reads many different bytes, so the masks of many bytes are built and
      # moved. Compiled and read again, as a pattern, a file and from a
      # `start`.
      var rng = initRand(20261209)
      const pieces = [
        "a", "b", "/", "*", "**", "***", "**/", "/**/", "?", "[ab]", "[!a]", "[a-z]",
        "\\a", "[[:alpha:]]", "[b/]", "[\x80-\xff]", "[!/]",
      ]
      var tight = 0.0
      var ok = true
      for round in 0 ..< 20_000:
        let width = [0, 30, 64, 130, 300, 700][rng.rand(5)]
        var line = ""
        if rng.rand(1) == 0:
          line.add "**/"
        for _ in 0 ..< width:
          line.add ["?", "[a-z]", "x", "*"][rng.rand(3)]
        for _ in 0 .. rng.rand(12):
          line.add pieces[rng.rand(pieces.high)]
        if rng.rand(3) == 0:
          line = "/" & line
        let parsed =
          if rng.rand(1) == 0:
            parseIgnoreLine(line)
          else:
            parseGlobLine(line)
        if parsed.isNone:
          continue
        var pattern = parsed.get
        pattern.compile
        var path = ""
        for _ in 0 .. rng.rand(600):
          path.add(
            if rng.rand(7) == 0:
              '/'
            elif rng.rand(1) == 0:
              char(ord('a') + rng.rand(25))
            else:
              char(rng.rand(255))
          )
        let isDir = rng.rand(1) == 1
        let bound = pattern.workBound.charge(path.len)
        for off in [false, true]:
          compiledOff = off
          var work = high(int)
          discard matchWithin(pattern, path, isDir, work)
          let cost = high(int) - work
          tight = max(tight, cost / bound)
          if cost > bound:
            checkpoint line & " against " & path & ": " & $cost & " > " & $bound
            ok = false

        # A file of a few such patterns, from the start of a component.
        var rules = IgnoreRules(patterns: @[pattern, pattern.withText("*" & line)])
        rules.compile
        let slash = path.find('/')
        let start =
          if slash >= 0:
            slash + 1
          else:
            0
        let rulesBound = rules.workBound.charge(path.len - start)
        for off in [false, true]:
          compiledOff = off
          var work = high(int)
          discard rules.match(path, isDir, work, start)
          let cost = high(int) - work
          if cost > rulesBound:
            checkpoint line & " against " & path & " from " & $start & ": " & $cost &
              " > " & $rulesBound
            ok = false
        compiledOff = false
        if not ok:
          check ok
          break
      # The bound is not so loose that every path fits it easily.
      checkpoint "tightest " & $tight
      check tight > 0.2

    test "a file's machines decide as its patterns do one by one":
      # Files of anchored and unanchored patterns, some for directories only
      # or negated, with names and `*.o` shapes among them, matched from
      # the start of the path or of a component. Every so often the thread
      # keeps few automaton states, so matches step the vectors themselves
      # from the start or part way.
      var rng = initRand(20261210)
      const pieces = [
        "a", "b", "c", "/", "*", "**", "***", "**/", "/**/", "?", "[ab]", "[!a]",
        "[a-c]", "\\a", "[b/]", "[!/]", "x",
      ]
      const pathBytes = ['a', 'b', 'c', '/', 'x', 'd', '\xff']
      machineRuns = 0
      machineStepped = 0
      # The word limits come from their own generator, so the files and
      # paths are those the seed gave before machines were split.
      var limits = initRand(20261211)
      var split = 0
      var ok = true
      for round in 0 ..< 20_000:
        var text = ""
        for _ in 0 .. rng.rand(14):
          var line = ""
          if rng.rand(5) == 0:
            line.add "!"
          if rng.rand(2) == 0:
            line.add "/"
          for _ in 0 .. rng.rand(6):
            line.add pieces[rng.rand(pieces.high)]
          if rng.rand(5) == 0:
            line.add repeat('?', rng.rand(150))
          if rng.rand(4) == 0:
            line.add "/"
          text.add line & "\n"
        var rules = parseIgnoreRules(text)
        # A lower word limit splits the patterns over several machines.
        machineWordLimit =
          if limits.rand(2) == 0:
            1 + limits.rand(8)
          else:
            0
        rules.compile
        if buildMachines(rules.patterns, anchored = true).len > 1 or
            buildMachines(rules.patterns, anchored = false).len > 1:
          inc split
        machineWordLimit = 0
        var path = ""
        for _ in 0 .. rng.rand(40):
          path.add pathBytes[rng.rand(pathBytes.high)]
        let slash = path.find('/')
        let start =
          if slash >= 0 and rng.rand(1) == 0:
            slash + 1
          else:
            0
        let isDir = rng.rand(1) == 1
        machineByteLimit =
          if rng.rand(9) == 0:
            1 + rng.rand(4000)
          else:
            0
        # A lower matcher limit turns some patterns down, so a machine that
        # holds one is passed over and its patterns tried one by one.
        matchWorkLimit =
          if rng.rand(7) == 0:
            50 + rng.rand(3000)
          else:
            0
        if rng.rand(30) == 0:
          dropMachines()
        machinesOff = false
        let fast = matchDecided(addr rules, path, isDir, start)
        machinesOff = true
        let slow = matchDecided(addr rules, path, isDir, start)
        machinesOff = false
        if fast != slow:
          checkpoint text & "against " & path & " from " & $start & ": " & $fast & " vs " &
            $slow
          ok = false
          break
      machineByteLimit = 0
      matchWorkLimit = 0
      dropMachines()
      check ok
      check machineRuns > 10_000
      check machineStepped > 0
      check split > 1000

    test "a file too wide for one machine is split over several in order":
      # 300 patterns of one word each: past the most words a machine holds,
      # so they are split, each machine taking the patterns after the last.
      var text = ""
      for k in 0 ..< 300:
        text.add "**/??????" & char(ord('a') + k mod 26) & char(ord('a') + k div 26) &
          "\n"
      text.add "!**/????????\n"
      var rules = parseIgnoreRules(text)
      rules.compile
      let machines = buildMachines(rules.patterns, anchored = true)
      check machines.len >= 3
      var next = 0
      for m in machines:
        var count = 0
        for k in m.patternIndices:
          check k == next
          inc next
          inc count
        check count >= 2
        check m.last == next - 1
      check next == rules.patterns.len
      machineRuns = 0
      for path in [
        "x/abcdefaa", "abcdefza", "abcdefzk", "q/r/abcdefbl", "abcdefgh", "abcdefg",
        "abcdefaaa", "z/abcdefnl/s",
      ]:
        for isDir in [false, true]:
          machinesOff = false
          let fast = matchDecided(addr rules, path, isDir)
          machinesOff = true
          let slow = matchDecided(addr rules, path, isDir)
          machinesOff = false
          checkpoint path
          check fast == slow
      check machineRuns > 0
      check matchDecided(addr rules, "x/abcdefaa", false) == imWhitelisted

    test "a compare's work bound does not grow with the path":
      # Names and `*.o` shapes are compared, so a file of many of them bounds
      # a long path by their text alone; a `?` is read by the matcher.
      let rules = parseIgnoreRules("build\n*.o\nfoo*\n/a/b\n")
      check rules.workBound.charge(4000) == rules.workBound.charge(0)
      check parseOk("a?").workBound.charge(4000) > parseOk("a?").workBound.charge(0)

    test "a pattern of more than 64 different bracket expressions is read per match":
      # Each expression is a union of seven ranges, so a few groups of bytes
      # tell them apart and only the count of expressions stops the compile.
      proc expressions(n: int): string =
        const ranges = ["d-e", "f-g", "h-i", "j-k", "l-m", "n-o", "p-q"]
        for m in 1 .. n:
          result.add '['
          for k in 0 ..< ranges.len:
            if (m and (1 shl k)) != 0:
              result.add ranges[k]
          result.add ']'

      for (n, compiles) in [(64, true), (65, false)]:
        var pattern = parseOk("/" & expressions(n))
        pattern.compile
        compiledRuns = 0
        var work = high(int)
        discard matchWithin(pattern, repeat('d', n), false, work)
        check (compiledRuns > 0) == compiles

  test "a match's work follows the words of its states, not the live ones":
    # Every `?` stays live along a long component, but a byte costs the
    # pattern's two words of states, with each byte's mask built once.
    let pattern = parseOk("**/" & repeat('?', 120) & "b")
    let path = repeat(repeat('x', 250) & "/", 8) & "f"
    var work = high(int)
    check matchWithin(pattern, path, false, work) == mvNo
    check high(int) - work < 6 * path.len

  test "a long pattern whose states die early is read only as far as they go":
    # The states die on the `.`, so only the first words of the pattern are
    # read, beyond the one reading of the checks before the matcher.
    let pattern = parseOk(repeat("[a-z]", 3200))
    var work = high(int)
    check matchWithin(pattern, "d/baz.nim", false, work) == mvNo
    check high(int) - work < pattern.text.len + 2_000

  when defined(shirabeTestHooks):
    test "a long star run is scanned once":
      let run = repeat('*', 10_000)
      starRunScans = 0
      check wildmatch(run & ".log", repeat('x', 40) & ".log")
      # One scan of the run and one for the collapsed copy, not one per byte.
      check starRunScans < 4 * run.len

    test "a match stops when no state remains":
      bytesWalked = 0
      check not matchLine("docs/**", "build/" & repeat('x', 400))
      check bytesWalked < 4

    test "a match past the work limit does not run":
      let pattern = parseOk("*" & repeat('a', 100))
      let path = repeat('a', 100)
      check matches(pattern, path, false)
      matchWorkLimit = 1_000
      try:
        check not matches(pattern, path, false)
        check not wildmatch("*" & path, path)
      finally:
        matchWorkLimit = 0

    test "a path past the work budget is left undecided":
      # `x*` matches, but the rules after it, which are tried first, use up
      # the budget, so its verdict is not taken as the last match.
      let rules = parseIgnoreRules("x*\n" & "!x*y\n".repeat(100))
      check rules.match("xxx", false) == imIgnored
      pathWorkLimit = 50
      try:
        check rules.match("xxx", false) == imUndecided
      finally:
        pathWorkLimit = 0

    test "the last component is found once per path, not per rule":
      # Each literal of another length costs one step; the search for the
      # name must not be repeated, uncounted, for each of them.
      let name = repeat('n', 255)
      let path = "d/" & name
      let rules = parseIgnoreRules("a\n".repeat(10_000))
      nameScanBytes = 0
      var work = high(int)
      check rules.match(path, false, work) == imNone
      check high(int) - work == 10_000
      check nameScanBytes <= path.len

    test "a directory rule is charged against a file":
      let rules = parseIgnoreRules("x/\n".repeat(10_000))
      var work = 100
      check rules.match("f", false, work) == imUndecided
      check work <= 0
      work = high(int)
      check rules.match("f", false, work) == imNone
      check high(int) - work == 10_000

    test "an empty pattern is charged":
      let pattern = IgnorePattern(text: "", anchored: true)
      var work = 5
      check matchWithin(pattern, "a", false, work) == mvNo
      check work == 4
      work = 0
      check matchWithin(pattern, "a", false, work) == mvOutOfWork

    test "a glob finds the last component once per path":
      var globs: seq[string]
      for i in 0 ..< 1000:
        globs.add "a" & $i
      let overrides = parseOverrides(globs)
      nameScanBytes = 0
      let path = "d/" & repeat('n', 255)
      check overrides.match(path, false) == imIgnored
      check nameScanBytes <= path.len

    test "a trie glob matches the last component it is given":
      # Sixteen alternatives, past the listed limit, so the glob is a trie.
      var globs: seq[string]
      for i in 0 ..< 100:
        globs.add "{a,b}{a,b}{a,b}{a,b}x" & $i
      globs.add "{a,b}{a,b}{a,b}{a,b}name"
      let overrides = parseOverrides(globs)
      nameScanBytes = 0
      check overrides.match("abab/abba/baabname", false) == imWhitelisted
      check overrides.match("abab/baab/name", false) == imIgnored
      check nameScanBytes <= 2 * "abab/abba/baabname".len

    test "a trie directory glob is charged against a file":
      var globs: seq[string]
      for i in 0 ..< 100:
        globs.add "!{a,b}{a,b}{a,b}{a,b}d" & $i & "/"
      let overrides = parseOverrides(globs)
      check overrides.match("f", false) == imNone
      globWorkLimit = 50
      try:
        check overrides.match("f", false) == imUndecided
      finally:
        globWorkLimit = 0

    test "the last matching rule decides a path within a small budget":
      let rules = parseIgnoreRules("x*\n".repeat(100) & "!xxx\n")
      pathWorkLimit = 10
      try:
        check rules.match("xxx", false) == imWhitelisted
      finally:
        pathWorkLimit = 0

  test "a match may use the whole of its budget":
    let pattern = parseOk("abc")
    var work = 3
    check matchWithin(pattern, "abc", false, work) == mvYes
    check work == 0
    work = 2
    check matchWithin(pattern, "abc", false, work) == mvOutOfWork

  test "a literal of another length costs one step":
    let rules = parseIgnoreRules("abcdefgh\n".repeat(1000))
    var work = 1001
    check rules.match("x", false, work) == imNone
    check work == 1

  test "a star at one end is compared, with the matcher's verdict":
    let lines = [
      "*.o", "*", "*o", "build*", "a*", "*.tar.gz", ".*", "*~", "!*.o", "*.o/",
      "tests/*", "src/**/*.o", "**/d/a.o", "d/\\n", "d/a\\.o", "a.o\\", "/d/*", "**/",
      "d/**", "[a].o", "[.o", "*.[", "d/***/a.o",
    ]
    let paths = [
      "a.o", "d/a.o", "a.o/b", ".o", "o", "", "build", "builder", "d/builder", "a",
      "x.tar.gz", ".tar.gz", "tar.gz", ".hidden", "f~", "d.o/", "abuild", "tests/x",
      "tests", "src/a/b.o", "src/b.o", "d/n", "d/\\n", "d/a.o/x", "x/d/a.o", "d/x/y/a.o",
    ]
    for line in lines:
      let fast = parseOk(line)
      # Built without a shape, the same pattern goes through the matcher.
      let slow = IgnorePattern(
        text: fast.text,
        negated: fast.negated,
        dirOnly: fast.dirOnly,
        anchored: fast.anchored,
      )
      for path in paths:
        for isDir in [false, true]:
          check matches(fast, path, isDir) == matches(slow, path, isDir)

  test "an anchored pattern with a star at one end goes to the matcher":
    let base = parseOk("a/b")
    for text in ["*.o", "build*", "*"]:
      let fast = base.withText(text)
      let slow = IgnorePattern(text: text, anchored: true)
      for path in ["x.o", "d/x.o", "build", "build/x", "d/build"]:
        for isDir in [false, true]:
          check matches(fast, path, isDir) == matches(slow, path, isDir)
    let overrides = parseOverrides(["{a/b,*.o}", "{a/b,build*}"])
    check overrides.match("x.o", false) == imWhitelisted
    check overrides.match("d/x.o", false) != imWhitelisted
    check overrides.match("build/x", false) != imWhitelisted

  test "a path matched from an offset has the verdict of its copy":
    let rules = parseIgnoreRules(
      "*.o\n/top\nd/*.c\n**/e/f\nname\n!keep.o\nx*\n/d/\\n\ndir/\n" &
        "a?c\n[ab].p\nd/**/x\n"
    )
    let tails = [
      "a.o", "keep.o", "top", "d/top", "d/x.c", "d/y/x.c", "e/f", "q/e/f", "name",
      "q/name", "xyz", "d/n", "dir", "q/dir", "abc", "q/axc", "ab", "a.p", "q/b.p",
      "c.p", "d/x", "d/y/z/x", "q/d/x", "d/y/xx",
    ]
    const prefix = "base/sub/"
    for tail in tails:
      for isDir in [false, true]:
        var whole = high(int)
        var offset = high(int)
        let expected = rules.match(tail, isDir, whole)
        check rules.match(prefix & tail, isDir, offset, start = prefix.len) == expected
        check offset == whole

  test "an escaped pattern is decided before the matcher":
    check matchLine("d/\\n", "d/n")
    check not matchLine("d/\\n", "d/\\n")
    check not matchLine("d/a\\", "d/a")
    check matchLine("tests/\\*", "tests/*")
    check not matchLine("tests/\\*", "tests/x")

  test "a star at one end is charged as a literal":
    var work = high(int)
    check matchWithin(parseOk("*.o"), "d/x.o", false, work) == mvYes
    check high(int) - work == 3
    work = high(int)
    check matchWithin(parseOk("*.tar.gz"), "d/x.o", false, work) == mvNo
    check high(int) - work == 1
    work = 2
    check matchWithin(parseOk("build*"), "builder", false, work) == mvOutOfWork

  test "a literal is compared whatever the path length":
    # Past the matcher's pattern x path limit, which a compare does not need.
    let path = repeat("d/", 4500) & "f"
    let pattern = parseOk("/" & path)
    check pattern.literal
    check matches(pattern, path, false)
    check wildmatch(path, path)

  test "a wildcard pattern is charged for the work it does":
    # The tail check turns the pattern down before the matcher runs.
    let pattern = parseOk("/**/" & repeat('x', 30) & "/*.o")
    let path = repeat("d/", 500) & "f.c"
    var work = 1000
    check matchWithin(pattern, path, false, work) == mvNo
    check work > 1000 - 100

  test "a pattern over the matcher length cap never matches":
    let pattern = parseOk('x'.repeat(31) & '*'.repeat((1 shl 20) + 1 - 31))
    check pattern.text.len == (1 shl 20) + 1
    check not matches(pattern, 'x'.repeat(31), false)

  test "**/ can skip its slash":
    check wildmatch("**/", "")
    check wildmatch("***/", "")
    check wildmatch("**/a", "a")
    check not wildmatch("**/a", "")

  test "stars inside a class are literal":
    check matchLine("[a\\*]", "*")
    check matchLine("[a\\*]", "a")
    check not matchLine("[a\\*]", "b")

  test "escapes":
    check matchLine("\\#foo", "#foo")
    check matchLine("\\#foo", "a/#foo")
    check matchLine("\\!foo", "!foo")
    check not matchLine("\\!foo", "foo")
    check matchLine("foo\\ bar", "foo bar")
    check matchLine("foo\\ ", "foo ")
    check not matchLine("foo\\ ", "foo")
    check matchLine("a\\\\b", "a\\b")
    check not matchLine("a\\\\b", "ab")
    check matchLine("foo\\*", "foo*")
    check not matchLine("foo\\*", "foobar")
    check not matchLine("foo\\", "foo")

  test "trailing spaces from a file":
    check matchLine("foo ", "foo")
    check not matchLine("foo ", "foo ")
    check matchLine("foo\\ ", "foo ")
    check matchLine("foo\t", "foo\t")
    check not matchLine("foo\t", "foo")

  test "crlf lines from a file":
    let patterns = parseIgnoreFile("cr\r\nspace \r\nkeep\\ \r\n")
    check patterns.len == 3
    check matches(patterns[0], "cr", false)
    check matches(patterns[1], "space", false)
    check matches(patterns[2], "keep ", false)

suite "ignore rules":
  test "rules held by value are matched, the last pattern first":
    let rules = parseIgnoreRules("*.log\n!keep.log\n")
    check rules.match("a.log", false) == imIgnored
    check rules.match("keep.log", false) == imWhitelisted
    check rules.match("a.txt", false) == imNone

suite "walk globs":
  test "a backslash in brackets is a member, as in rg":
    when not defined(windows):
      let lone = parseOverrides(["[\\]"])
      check lone.match("\\", false) == imWhitelisted
      check lone.match("a", false) == imIgnored
    let pair = parseOverrides(["[\\b]x"])
    check pair.match("bx", false) == imWhitelisted
    when not defined(windows):
      check pair.match("\\x", false) == imWhitelisted
    # The range runs from `\` to `c`, so it holds `a` but not `-`.
    let span = parseOverrides(["[\\-c]"])
    check span.match("a", false) == imWhitelisted
    check span.match("-", false) == imIgnored

  test "a dash sets the end of the range before it, as in rg":
    # `[a-c-b]` holds `a` to `b`: the second `-` moves the end to `b`.
    let moved = parseOverrides(["[a-c-b]"])
    check moved.match("b", false) == imWhitelisted
    check moved.match("c", false) == imIgnored
    check moved.match("-", false) == imIgnored
    let shrunk = parseOverrides(["[a-d-b]"])
    check shrunk.match("a", false) == imWhitelisted
    check shrunk.match("d", false) == imIgnored
    expect GlobError:
      discard parseOverrides(["[c-d-b]"])

  test "a POSIX class is one member, as in rg":
    let alpha = parseOverrides(["[[:alpha:],}]x"])
    check alpha.match("qx", false) == imWhitelisted
    check alpha.match(",x", false) == imWhitelisted
    check alpha.match("}x", false) == imWhitelisted
    check alpha.match("1x", false) == imIgnored
    # The `]` of `:]` does not close the outer class.
    expect GlobError:
      discard parseOverrides(["[[:alpha:]"])
    let grouped = parseOverrides(["{a,[[:alpha:],}]x}"])
    check grouped.match("a", false) == imWhitelisted
    check grouped.match("ax", false) == imWhitelisted
    # A `-` after a class extends its last range: `0` to `z` here.
    let extended = parseOverrides(["[[:digit:]-z]"])
    check extended.match("5", false) == imWhitelisted
    check extended.match(":", false) == imWhitelisted
    check extended.match("q", false) == imWhitelisted
    check extended.match("-", false) == imIgnored
    expect GlobError:
      discard parseOverrides(["[[:digit:]--]"])
    # A name rg does not know adds a `[` alone.
    let unknown = parseOverrides(["[[:word:]]"])
    check unknown.match("[", false) == imWhitelisted
    check unknown.match("w", false) == imIgnored
    # A name with other than lowercase letters is no class.
    let upper = parseOverrides(["[[:DIGIT:]]"])
    check upper.match("[]", false) == imWhitelisted
    check upper.match("1", false) == imIgnored

  test "a group whose alternatives together pass the cap is refused":
    let alternative = "{a,b}".repeat(16)
    let glob = "{" & (alternative & ",").repeat(2) & "x}"
    expect GlobError:
      discard parseOverrides([glob])

  test "groups nested deeper than rg allows are refused":
    let ok = "{".repeat(100) & "a" & "}".repeat(100)
    check parseOverrides([ok]).match("a", false) == imWhitelisted
    expect GlobError:
      discard parseOverrides(["{".repeat(101) & "a" & "}".repeat(101)])
    # Far past the cap, the parser fails before it recurses that deep.
    expect GlobError:
      discard parseOverrides(["{".repeat(100_000) & "a" & "}".repeat(100_000)])

  test "a glob whose patterns hold too much text is refused":
    # Few patterns, but each one copies the long literal.
    expect GlobError:
      discard parseOverrides(["{a,b}".repeat(12) & "x".repeat(100_000)])
    expect GlobError:
      discard parseOverrides(["x".repeat(100_000) & "{a,b}".repeat(12)])
    expect GlobError:
      discard parseOverrides(["{" & "x".repeat(100_000) & ",y}" & "{a,b}".repeat(12)])
    check parseOverrides(["{a,b}".repeat(4) & "x".repeat(1000)]).len == 16

  test "a glob pattern over the length cap is refused":
    expect GlobError:
      discard parseOverrides([repeat('x', 4 * 1024 + 1)])
    check parseOverrides([repeat('x', 4 * 1024)]).len == 1

  test "globs whose texts together pass the cap are refused":
    var globs: seq[string]
    for _ in 0 .. 1024:
      globs.add repeat('x', 4 * 1024)
    expect GlobError:
      discard parseOverrides(globs)

  test "globs whose patterns together pass the count cap are refused":
    expect GlobError:
      discard parseOverrides(["{a,b}".repeat(16), "x"])
    check parseOverrides(["{a,b}".repeat(16)]).len == 65536

  when defined(shirabeTestHooks):
    test "a trie over the node cap is refused":
      globTrieNodeLimit = 1_000
      try:
        expect GlobError:
          discard parseOverrides(["{a,b}".repeat(10) & "x"])
      finally:
        globTrieNodeLimit = 0
      check parseOverrides(["{a,b}".repeat(10) & "x"]).len == 1024

    test "directory globs are charged against a file":
      var globs: seq[string]
      for i in 0 ..< 100:
        globs.add "!d" & $i & "/"
      let overrides = parseOverrides(globs)
      check overrides.match("f", false) == imNone
      globWorkLimit = 50
      try:
        check overrides.match("f", false) == imUndecided
      finally:
        globWorkLimit = 0

    test "a glob path past the work budget is left undecided":
      let overrides = parseOverrides(["{a,b}".repeat(10)])
      check overrides.match("ababababab", false) == imWhitelisted
      globWorkLimit = 10
      try:
        # Not ignored as matching no include glob: the ignore files decide.
        check overrides.match("ababababab", false) == imUndecided
      finally:
        globWorkLimit = 0

    test "a glob match may use the whole of its budget":
      # The trie has nine children at its root. Matching `i` takes ten steps
      # to close the root (its state and each child), ten more on the byte,
      # and one to close the node reached: twenty-one in all.
      let trie = parseOverrides(["{a,b,c,d,e,f,g,h,i}"])
      let listed = parseOverrides(["abc"])
      try:
        globWorkLimit = 21
        check trie.match("i", false) == imWhitelisted
        globWorkLimit = 20
        check trie.match("i", false) == imUndecided
        globWorkLimit = 3
        check listed.match("abc", false) == imWhitelisted
        globWorkLimit = 2
        check listed.match("abc", false) == imUndecided
      finally:
        globWorkLimit = 0

  test "a long glob in an error is cut between characters":
    try:
      discard parseOverrides(["\u3042".repeat(100) & "["])
      check false
    except GlobError as error:
      check "..." in error.msg
      check validateUtf8(error.msg) == -1

  test "a glob keeps a trailing CR and a NUL, as in rg":
    let cr = parseOverrides(["tb\r"])
    check cr.match("tb\r", false) == imWhitelisted
    check cr.match("tb", false) == imIgnored
    let nul = parseOverrides(["a\0b"])
    check nul.match("a", false) == imIgnored
    check parseOverrides(["!a\0b"]).match("a", false) == imNone
    # A line read from an ignore file still drops both.
    check matches(parseIgnoreLine("tb\r").get, "tb", false)
    check matches(parseIgnoreLine("a\0b").get, "a", false)

  test "a glob drops the backslash before its trailing slash, as rg does":
    let build = parseOverrides(["build\\/"])
    check build.match("x/build", true) == imWhitelisted
    check build.match("build", false) == imIgnored
    check parseOverrides(["!b*\\/"]).match("bin", true) == imIgnored
    # Only one backslash goes, so an escaped one is left dangling.
    expect GlobError:
      discard parseOverrides(["build\\\\/"])
    # With nothing before it, the glob matches every directory.
    let every = parseOverrides(["!\\/"])
    check every.match("a/b", true) == imIgnored
    check every.match("a/b", false) == imNone
    # Anchored, the glob left is empty: it includes, but matches nothing.
    let anchored = parseOverrides(["/\\/"])
    check anchored.len == 1
    check anchored.match("build", true) == imNone
    check anchored.match("a.txt", false) == imIgnored
    check parseOverrides(["!/\\/"]).match("build", true) == imNone
    # A bare `!` or `/` is dropped, and a tab after the slash is kept.
    check parseOverrides(["!"]).len == 0
    check parseOverrides(["/"]).len == 0
    check parseOverrides(["!build\\/\t"]).match("build", true) == imNone
    # git keeps the backslash in an ignore file, so no directory matches.
    check not matchLine("build\\/", "build", true)

  test "a glob of many alternatives matches as its patterns do one by one":
    # Past eight patterns, the alternatives are merged into one trie.
    let many = "{a,b,c,d,e,f,g,h,i}"
    let plain = parseOverrides([many & "x"])
    check plain.len == 9
    check plain.match("dir/ix", false) == imWhitelisted
    check plain.match("jx", false) == imIgnored
    check plain.match("ax/b", false) == imIgnored
    # The `/` in one alternative anchors them all, as it anchors the glob.
    let stars = parseOverrides(["{a*,b?,[cd]e,\\*f,g/**/h,**/i,j/**,k***l,m}"])
    for path in [
      "a", "abc", "bq", "ce", "de", "*f", "g/h", "g/x/y/h", "i", "x/y/i", "j/x",
      "j/x/y", "kl", "kzl",
    ]:
      check stars.match(path, false) == imWhitelisted
    for path in ["x/ab", "b", "bqq", "ee", "xf", "g/xh", "x/g/h", "j", "k/l", "a/b"]:
      check stars.match(path, false) == imIgnored
    let dirs = parseOverrides(["!/{a,b,c,d,e,f,g,h,i}/"])
    check dirs.match("a", true) == imIgnored
    check dirs.match("a", false) == imNone
    check dirs.match("x/a", true) == imNone
    # An alternative that brings its own `/` still matches nothing.
    let slash = parseOverrides(["{/a,b,c,d,e,f,g,h,i}"])
    check slash.match("a", false) == imIgnored
    check slash.match("b", false) == imWhitelisted

  test "a glob of many groups matches each path in one pass":
    let overrides = parseOverrides(["{a,b}".repeat(15) & "*"])
    check overrides.len == 32768
    bytesWalked = 0
    check overrides.match("ab".repeat(8), false) == imWhitelisted
    check overrides.match("ab".repeat(7) & "c", false) == imIgnored
    # The trie runs outside the single-pattern matcher, which would otherwise
    # read the path once for each of the 32768 patterns.
    check bytesWalked == 0

  test "a glob that is not valid UTF-8 is refused, as in rg":
    expect GlobError:
      discard parseOverrides(["f[\xff]"])
    expect GlobError:
      discard parseOverrides(["f[\xc3]"])
    check parseOverrides(["f\xc3\xbf"]).match("f\xc3\xbf", false) == imWhitelisted
