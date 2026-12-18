## Tests compiling search options and searching a buffer with the matcher.

import std/[options, unittest]
import std/typedthreads
import shirabe/matcher

proc compileMatcher(
    pattern: string, fixed = false, caseMode = cmSensitive, crlf = false
): Matcher =
  newMatcher(
    SearchOptions(pattern: pattern, fixed: fixed, caseMode: caseMode, crlf: crlf)
  )

proc search(
    pattern, subject: string,
    fixed = false,
    caseMode = cmSensitive,
    crlf = false,
    start = 0,
): Option[Span] =
  var compiled = compileMatcher(pattern, fixed, caseMode, crlf)
  compiled.find(subject, start)

proc patternError(options: SearchOptions): string =
  ## The message the options fail to compile with; empty when they compile.
  try:
    discard newMatcher(options)
  except PatternError as error:
    result = error.msg

proc patternError(pattern: string, fixed = false, crlf = false): string =
  patternError(SearchOptions(pattern: pattern, fixed: fixed, crlf: crlf))

const
  workerCount = 4
  searchesPerWorker = 200
  evilSubject = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" & "b"
    ## More steps than the limit for the pattern `foo|(a+)+$`.

type WorkerArg = object
  hits: ptr array[workerCount, int]
  index: int

proc worker(arg: WorkerArg) {.thread.} =
  # reni's search is not proven GC-safe; this worker builds its own matcher,
  # so the result slot it writes is all it shares with the other threads.
  {.cast(gcsafe).}:
    try:
      var matcher = compileMatcher("\\<foo\\>")
      var hits = 0
      for i in 0 ..< searchesPerWorker:
        if matcher.find("a foo b\nFOO\nfoo").isSome:
          inc hits
      arg.hits[arg.index] = hits
    except CatchableError:
      arg.hits[arg.index] = -1

suite "search options":
  test "defaults":
    let options = defaultSearchOptions("foo")
    check options.pattern == "foo"
    check options.maxLineBytes == defaultMaxLineBytes
    check defaultMaxLineBytes == 512 # The documented default
    check not options.fixed
    check options.caseMode == cmSensitive
    check not options.crlf
    check options.maxHits == 0
    # Constructing the object directly leaves the same defaults.
    check SearchOptions(pattern: "foo").maxLineBytes == defaultMaxLineBytes

  test "the text cap":
    check textCap(defaultSearchOptions("foo")) == defaultMaxLineBytes
    check textCap(SearchOptions(pattern: "foo")) == defaultMaxLineBytes
    check textCap(SearchOptions(pattern: "foo", maxLineBytes: 7)) == 7
    # A var declaration and a negative value both mean the default.
    var options: SearchOptions
    check textCap(options) == defaultMaxLineBytes
    check textCap(SearchOptions(pattern: "foo", maxLineBytes: -1)) == defaultMaxLineBytes

suite "pattern errors":
  test "a newline in the pattern":
    # Every form rg refuses without -U.
    check patternError("a\nb").len > 0
    check patternError("a\\nb").len > 0
    check patternError("[\\n]").len > 0
    check patternError("\\x0a").len > 0
    check patternError("foo|\\n").len > 0
    check patternError("a\\n?").len > 0
    # rg folds the alternation into a class and drops the newline; reni
    # refuses it.
    check patternError("b|\\n").len > 0

  test "a newline among other class members is dropped":
    check patternError("[a\\n]").len == 0
    check search("[a\\n]", "xa").get == Span(a: 1, b: 2)
    check search("x[a\\n]y", "x\ny").isNone

  test "a fixed pattern with a newline":
    check patternError("a\nb", fixed = true) ==
      "the literal \"\\n\" is not allowed in a regex"

  test "an invalid expression":
    check patternError("(").len > 0
    check patternError("*").len > 0
    check patternError("[z-a]").len > 0
    check patternError("(?<name>").len > 0

  test "an invalid UTF-8 pattern":
    check patternError("\xff").len > 0
    check patternError("\xff", fixed = true).len > 0

  test "a carriage return under crlf":
    check patternError("a\rb", crlf = true).len > 0
    check patternError("a\\rb", crlf = true).len > 0
    check patternError("a\rb", fixed = true, crlf = true) ==
      "the literal \"\\r\" is not allowed in a regex"
    # A pattern holding both picks the carriage return, as rg does.
    check patternError("a\r\nb", fixed = true, crlf = true) ==
      "the literal \"\\r\" is not allowed in a regex"
    # Without crlf, a carriage return is an ordinary character.
    check patternError("a\rb").len == 0
    check patternError("a\rb", fixed = true).len == 0

suite "line mode":
  test "a match stays in its line":
    check search("a.b", "a\nb").isNone
    check search("\\s", "a\nb").isNone
    check search("a\\sb", "a\nb").isNone
    check search("a[^x]b", "a\nb").isNone
    check search("a.b", "a\rb").isSome
    check search("[^x]", "a\nb").isSome

  test "line anchors":
    check search("^b", "a\nb").get == Span(a: 2, b: 3)
    check search("b$", "a\nb").get == Span(a: 2, b: 3)

  test "absolute anchors mean the line":
    check search("\\Ab", "a\nb").get == Span(a: 2, b: 3)
    check search("\\Aa", "a\nb").get == Span(a: 0, b: 1)
    check search("b\\z", "a\nb").get == Span(a: 2, b: 3)
    check search("a\\z", "a\nb").get == Span(a: 0, b: 1)
    check search("^b", "a\nb\n").get == Span(a: 2, b: 3)

  test "a match at the start of a later line":
    check search("foo", "bar\nbaz\nfoo\n").get == Span(a: 8, b: 11)

  test "an empty pattern":
    check search("", "abc", fixed = true).get == Span(a: 0, b: 0)
    check search("", "abc").get == Span(a: 0, b: 0)
    check search("", "", fixed = true).isNone
    check search("", "").isNone

suite "word boundaries":
  test "word begin and end":
    check search("\\<foo\\>", "a foo b").get == Span(a: 2, b: 5)
    check search("\\<foo\\>", "xfoo").isNone
    check search("\\<foo\\>", "foox").isNone
    check search("\\<foo", "foobar").get == Span(a: 0, b: 3)
    check search("foo\\>", "barfoo").get == Span(a: 3, b: 6)

  test "not literal angle brackets":
    check search("\\<a", "<a").get == Span(a: 1, b: 2)
    check search("\\>", ">").isNone

  test "literal inside a bracket class":
    check search("[\\<]", "<").get == Span(a: 0, b: 1)
    check search("[\\>]", ">").get == Span(a: 0, b: 1)

suite "case":
  test "sensitive":
    check search("foo", "FOO").isNone
    check search("foo", "foo").isSome

  test "insensitive":
    check search("foo", "FOO", caseMode = cmInsensitive).get == Span(a: 0, b: 3)
    check search("Foo", "fOO", caseMode = cmInsensitive).isSome

  test "smart":
    check search("foo", "FOO", caseMode = cmSmart).get == Span(a: 0, b: 3)
    check search("Foo", "foo", caseMode = cmSmart).isNone
    check search("Foo", "Foo", caseMode = cmSmart).isSome

  test "smart reads bracket class literals":
    check search("[a-z]oo", "FOO", caseMode = cmSmart).get == Span(a: 0, b: 3)
    check search("[A-Z]oo", "foo", caseMode = cmSmart).isNone

  test "smart counts an escape for one letter as a literal":
    # `\x41` is `A`, so the pattern holds an uppercase literal.
    check search("\\x41lpha", "alpha", caseMode = cmSmart).isNone
    check search("\\x41lpha", "Alpha", caseMode = cmSmart).isSome
    check search("\\x61lpha", "ALPHA", caseMode = cmSmart).isSome

  test "smart does not count named classes":
    # Classes written by name are not literals, so the letters decide.
    check search("\\Soo", "XOO", caseMode = cmSmart).isSome
    check search("\\Woo", " OO", caseMode = cmSmart).isSome
    check search("\\p{Lu}oo", "XOO", caseMode = cmSmart).isSome
    # A pattern without literals keeps the case.
    check search("^\\p{Ll}+$", "abc", caseMode = cmSmart).isSome
    check search("^\\p{Ll}+$", "ABC", caseMode = cmSmart).isNone

  test "smart with a fixed pattern":
    check search("foo", "FOO", fixed = true, caseMode = cmSmart).get == Span(a: 0, b: 3)
    check search("Foo", "foo", fixed = true, caseMode = cmSmart).isNone

  test "insensitive with a fixed pattern":
    check search("a.b", "A.B", fixed = true, caseMode = cmInsensitive).get ==
      Span(a: 0, b: 3)

suite "crlf":
  test "dollar before the carriage return":
    check search("foo$", "foo\r\n", crlf = true).get == Span(a: 0, b: 3)
    check search("foo$", "foo\r\n").isNone
    check search("foo$", "foo\n", crlf = true).get == Span(a: 0, b: 3)

  test "a dot does not take the line-ending carriage return":
    check search("a.", "a\r\n", crlf = true).isNone
    check search("a.", "a\r\n").get == Span(a: 0, b: 2)

  test "a carriage return inside a line":
    check search("a.b", "a\rb\n", crlf = true).get == Span(a: 0, b: 3)

  test "lines after a carriage return line ending":
    check search("bar$", "foo\r\nbar\r\n", crlf = true).get == Span(a: 5, b: 8)
    check search("^bar", "foo\r\nbar\r\n", crlf = true).get == Span(a: 5, b: 8)

suite "fixed patterns":
  test "metacharacters are literal":
    check search("a.b", "axb", fixed = true).isNone
    check search("a.b", "a.b", fixed = true).get == Span(a: 0, b: 3)
    check search("a*b", "a*b", fixed = true).get == Span(a: 0, b: 3)
    check search("(foo)", "x(foo)y", fixed = true).get == Span(a: 1, b: 6)
    check search("[x]", "[x]", fixed = true).get == Span(a: 0, b: 3)
    check search("a+b?", "xa+b?y", fixed = true).get == Span(a: 1, b: 5)
    check search("^$|", "^$|", fixed = true).get == Span(a: 0, b: 3)
    check search("{}", "{}", fixed = true).get == Span(a: 0, b: 2)

  test "a backslash":
    check search("\\", "x\\y", fixed = true).get == Span(a: 1, b: 2)
    check search("\\E", "\\E", fixed = true).isSome
    check search("\\Q", "\\Q", fixed = true).isSome

  test "a carriage return without crlf":
    check search("a\rb", "a\rb", fixed = true).get == Span(a: 0, b: 3)

  test "a backslash before n and r":
    # The escapes are literal text, not line endings.
    check search("\\n", "x\\ny", fixed = true).get == Span(a: 1, b: 3)
    check search("\\n", "x\\ny", fixed = true, crlf = true).get == Span(a: 1, b: 3)
    check search("\\r", "x\\ry", fixed = true, crlf = true).get == Span(a: 1, b: 3)
    check search("a\\nb", "xa\\nby", fixed = true).get == Span(a: 1, b: 5)

  test "UTF-8":
    check search("日本", "x日本語", fixed = true).get == Span(a: 1, b: 7)

suite "spans and iterations":
  test "byte offsets":
    check search("語", "日本語").get == Span(a: 6, b: 9)
    check search("b", "abc").get == Span(a: 1, b: 2)

  test "starting from a later line":
    var matcher = compileMatcher("foo")
    check matcher.find("foo\nfoo\n").get == Span(a: 0, b: 3)
    check matcher.find("foo\nfoo\n", 4).get == Span(a: 4, b: 7)
    check matcher.find("foo\nfoo\n", 7).isNone

  test "no match":
    check search("zzz", "abc").isNone

  test "a start outside the subject":
    var matcher = compileMatcher("a")
    expect ValueError:
      discard matcher.find("abc", 4)

  test "an uninitialized matcher raises ValueError":
    var matcher: Matcher
    expect ValueError:
      discard matcher.find("abc")

  test "a step limit":
    var matcher = compileMatcher("foo|(a+)+$")
    expect RegexLimitError:
      discard matcher.find(evilSubject)
    # The limit belongs to the subject; the matcher searches on.
    check matcher.find("aaa").get == Span(a: 0, b: 3)
    expect RegexLimitError:
      discard matcher.find(evilSubject)
    check matcher.find("aaa").get == Span(a: 0, b: 3)

proc scan(
    pattern, subject: string, start = 0, stepLimit = DefaultStepLimit
): seq[Span] =
  var compiled = compileMatcher(pattern)
  for span in compiled.matches(subject, start, stepLimit):
    result.add span

proc spans(pairs: openArray[(int, int)]): seq[Span] =
  for (a, b) in pairs:
    result.add Span(a: a, b: b)

suite "scans":
  test "every match, left to right":
    check scan("fo+", "foo fooo f") == spans([(0, 3), (4, 8)])
    check scan("zzz", "abc").len == 0
    check scan("a", "").len == 0

  test "matches on later lines":
    check scan("foo", "foo\nbar foo\n") == spans([(0, 3), (8, 11)])
    check scan("^b", "ab\nb\nb") == spans([(3, 4), (5, 6)])

  test "empty matches step a character":
    check scan("x*", "ab") == spans([(0, 0), (1, 1), (2, 2)])
    check scan("x*", "日") == spans([(0, 0), (3, 3)])

  test "no empty match where the last one ended, as rg":
    check scan("a*", "baa") == spans([(0, 0), (1, 3)])
    check scan("a*", "baab") == spans([(0, 0), (1, 3), (4, 4)])

  test "a \\K resumes where its match consumed":
    check scan("a\\K", "aa") == spans([(1, 1), (2, 2)])

  test "a start keeps the bytes before it":
    check scan("^foo", "barfoo", 3).len == 0
    check scan("\\<foo", "barfoo", 3).len == 0
    check scan("\\<foo", "bar foo", 4) == spans([(4, 7)])
    check scan("(?<=bar)foo", "barfoo", 3) == spans([(3, 6)])
    check scan("o", "foo", 3).len == 0

  test "a start outside the subject":
    var matcher = compileMatcher("a")
    expect ValueError:
      for span in matcher.matches("abc", 4):
        discard
    expect ValueError:
      for span in matcher.matches("abc", -1):
        discard

  test "an uninitialized matcher raises ValueError":
    var matcher: Matcher
    expect ValueError:
      for span in matcher.matches("abc"):
        discard

  test "the step limit ends the scan after the matches before it":
    var matcher = compileMatcher("foo|(a+)+$")
    var found: seq[Span]
    expect RegexLimitError:
      for span in matcher.matches("foo " & evilSubject):
        found.add span
    check found == spans([(0, 3)])
    # The matcher scans on.
    check matcher.find("aaa").get == Span(a: 0, b: 3)
    found.setLen 0
    for span in matcher.matches("foo aaa"):
      found.add span
    check found == spans([(0, 3), (4, 7)])

  test "a lower step limit":
    let subject = "aaaaaaaaaaaaaaaa" & "b"
    check scan("foo|(a+)+$", subject).len == 0
    expect RegexLimitError:
      discard scan("foo|(a+)+$", subject, stepLimit = 100)

  test "no step limit at zero or less":
    # Past a limit of 100, and short enough to finish without one.
    let subject = "aaaaaaaaaaaaaaaa" & "b"
    for limit in [0, -1]:
      check scan("foo|(a+)+$", subject, stepLimit = limit).len == 0

  test "a scan left early":
    var matcher = compileMatcher("o")
    for span in matcher.matches("foo foo"):
      check span == Span(a: 1, b: 2)
      break
    check matcher.find("bar baz bo").get == Span(a: 9, b: 10)
    check matcher.find("foo foo", 3).get == Span(a: 5, b: 6)

suite "threads":
  test "each thread compiles its own matcher":
    var hits: array[workerCount, int]
    var threads: array[workerCount, Thread[WorkerArg]]
    for i in 0 ..< workerCount:
      createThread(threads[i], worker, WorkerArg(hits: addr hits, index: i))
    for i in 0 ..< workerCount:
      joinThread(threads[i])
    for i in 0 ..< workerCount:
      check hits[i] == searchesPerWorker
