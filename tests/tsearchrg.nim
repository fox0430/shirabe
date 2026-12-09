## Compares the search with rg on fixture trees.
##
## Each case searches the same tree with the run handle and with rg, whose
## matches are read from `rg --json` (`rgSearch`), and compares the (path,
## line, column) triples. The suite skips without rg; the fixed cases in
## tmatcher and tsearcher check the same behaviors without it.

import std/[os, random, sets, strutils, unicode, unittest]
import shirabe/[pool, searcher]
import support/[fixture, oracle, processenv, rgsearch, searchrun]

type TableCase = tuple[pattern: string, fixed: bool, caseMode: CaseMode]

const
  mayDiffer = ["midcr.txt"]
    ## The edge-case files built to fall under an exclusion. Any other
    ## file kept out of a comparison means an exclusion hides a difference.

  tableCases: seq[TableCase] = @[
    # Literals
    ("alpha", false, cmSensitive),
    ("beta", false, cmSensitive),
    ("Alpha", false, cmSensitive),
    ("日本", false, cmSensitive),
    ("café", false, cmSensitive),
    ("the end", false, cmSensitive),
    ("word", false, cmSensitive),
    # Anchors and empty matches
    ("^alpha", false, cmSensitive),
    ("alpha$", false, cmSensitive),
    ("beta$", false, cmSensitive),
    ("end$", false, cmSensitive),
    (";$", false, cmSensitive),
    ("^$", false, cmSensitive),
    ("^", false, cmSensitive),
    ("$", false, cmSensitive),
    ("", false, cmSensitive),
    ("^\\s*$", false, cmSensitive),
    # Classes and repetition
    ("[0-9]+", false, cmSensitive),
    ("\\d{3,}", false, cmSensitive),
    ("\\d{4}-\\d{2}-\\d{2}", false, cmSensitive),
    ("[a-c]+a", false, cmSensitive),
    ("\\w+$", false, cmSensitive),
    ("\\s+$", false, cmSensitive),
    ("\\S+$", false, cmSensitive),
    ("[^ ]+$", false, cmSensitive),
    ("(y )+word", false, cmSensitive),
    ("x{3}", false, cmSensitive),
    ("wo.d", false, cmSensitive),
    ("a.b", false, cmSensitive),
    ("l+o", false, cmSensitive),
    ("hello.?world", false, cmSensitive),
    ("(foo|bar)", false, cmSensitive),
    ("al(pha|so)", false, cmSensitive),
    ("^.{3}$", false, cmSensitive),
    (".$", false, cmSensitive),
    ("\\t", false, cmSensitive),
    (" {2}", false, cmSensitive),
    # Word boundaries
    ("\\bword\\b", false, cmSensitive),
    ("\\<word", false, cmSensitive),
    ("word\\>", false, cmSensitive),
    ("\\bhello\\b", false, cmSensitive),
    ("\\Bord", false, cmSensitive),
    ("\\b\\w{5}\\b", false, cmSensitive),
    # Escapes
    ("\\(bar\\)", false, cmSensitive),
    ("\\$dollar", false, cmSensitive),
    ("\\\\back", false, cmSensitive),
    ("a\\.b", false, cmSensitive),
    ("\\^caret", false, cmSensitive),
    ("a\\|b", false, cmSensitive),
    ("\\x41lpha", false, cmSensitive),
    ("\\x{65e5}本", false, cmSensitive),
    # Case
    ("ALPHA", false, cmInsensitive),
    ("alpha", false, cmSmart),
    ("Alpha", false, cmSmart),
    ("(?i)alpha", false, cmSensitive),
    ("café", false, cmInsensitive),
    ("σίσυφος", false, cmInsensitive),
    ("kelvin", false, cmInsensitive),
    ("song", false, cmInsensitive),
    ("\\x41lpha", false, cmSmart),
    ("[A-Z]lpha", false, cmSmart),
    ("\\S+ BETA", false, cmSmart),
    ("\\w+ beta", false, cmSmart),
    # Fixed strings
    ("a.b", true, cmSensitive),
    ("foo(bar)", true, cmSensitive),
    ("a*b", true, cmSensitive),
    ("$dollar", true, cmSensitive),
    ("\\back", true, cmSensitive),
    ("[baz]", true, cmSensitive),
    ("日本", true, cmSensitive),
    ("", true, cmSensitive),
    ("alpha", true, cmInsensitive),
    ("ALPHA", true, cmSmart),
    ("alpha", true, cmSmart),
    ("café", true, cmInsensitive),
  ]

let workers = newPool(4) ## One pool for the suite; a pool's threads are never joined.

proc utf16(text: string, littleEndian: bool): string =
  ## `text` as UTF-16 with a byte order mark.
  result = if littleEndian: "\xFF\xFE" else: "\xFE\xFF"
  for rune in text.runes:
    var code = int(rune)
    var units: seq[int]
    if code >= 0x10000:
      code -= 0x10000
      units = @[0xD800 + (code shr 10), 0xDC00 + (code and 0x3FF)]
    else:
      units = @[code]
    for unit in units:
      if littleEndian:
        result.add char(unit and 0xFF)
        result.add char(unit shr 8)
      else:
        result.add char(unit shr 8)
        result.add char(unit and 0xFF)

proc nulAt(offset: int): string =
  ## A file whose first line holds `alpha`, with its first NUL at `offset`
  ## and more `alpha` lines after it.
  result = "alpha first\n"
  while result.len < offset:
    result.add repeat('x', 63) & "\n"
  result.setLen(offset)
  result.add "\0\nalpha after\n"

proc manyLines(): string =
  ## More than a chunk of short lines, so line numbers cross chunks.
  for i in 1 .. 6000:
    result.add "line " & $i & (if i mod 7 == 0: " alpha" else: " beta") & "\n"

proc buildEdgeTree(fixture: Fixture) =
  discard fixture.file(
    "plain.txt",
    "alpha beta gamma\n" & "Alpha BETA Gamma ALPHA\n" &
      "  indented\tline with tabs\tand spaces  \n" &
      "foo(bar) [baz] {qux} a.b a*b a+b a?b a|b ^caret $dollar \\back\n" & "\n" &
      "word wordy sword words\n" & "numbers 123 4567 89 2026-11-24\n" &
      "hello_world hello-world helloworld\n" & "x\n" & "the end",
  )
  discard
    fixture.file("crlf.txt", "alpha beta\r\nfoo bar;\r\n\r\nend line\r\nword;\r\nlast")
  discard fixture.file("mixed.txt", "one\r\ntwo\nthree;\r\nfour;\n\r\nend")
  discard fixture.file("midcr.txt", "mid\rcarriage alpha\nalpha\rbeta\r\nend\r")
  discard fixture.file(
    "utf8.txt",
    "日本語のテキスト alpha\n" & "x日本 hit\n" & "Café café CAFÉ\n" &
      "Σίσυφος σίσυφος ΣΊΣΥΦΟΣ\n" & "straße STRASSE\n" &
      "ﬁle FILE\n" & "\u212Aelvin sign\n" & "ſong with a long s\n",
  )
  discard fixture.file("bom8.txt", "\xEF\xBB\xBFalpha bom\nsecond alpha\n")
  discard fixture.file(
    "utf16le.txt",
    utf16("alpha utf16\r\nbeta 日本 \u{1F600} x\r\nend", littleEndian = true),
  )
  discard
    fixture.file("utf16be.txt", utf16("alpha\nβeta word\n", littleEndian = false))
  discard fixture.file("latin1.txt", "caf\xE9 alpha\nbad \xC3 byte beta\n")
  discard fixture.file("empty.txt", "")
  discard fixture.file("blank.txt", "\n\n\n")
  # The table test runs rg with `--sort path` and no `carriedBuffers`, so every
  # file with a NUL must sort before `long.txt`, as `bin/` does.
  discard fixture.file(
    "long.txt",
    repeat('x', 70_000) & " alpha\nalpha after\n" & repeat("y ", 40_000) & "word\n",
  )
  discard fixture.file("many.txt", manyLines())
  discard fixture.file("sub/deep/nested.txt", "beta nested\nalpha\n")
  discard fixture.file("bin/early-nul.bin", "alpha\0beta\nalpha\n")
  discard fixture.file("bin/nul-65535.bin", nulAt(65535))
  discard fixture.file("bin/nul-65536.bin", nulAt(65536))
  discard fixture.file("bin/nul-late.bin", nulAt(200_000))
  discard fixture.file("bin/three.bin", "\nalpha\n\0")
  # A NUL just past rg's second read, which counts the carried tail in its
  # 64 KiB, and one just past 64 KiB of text after a byte order mark.
  discard fixture.file(
    "bin/carry.bin",
    ("alpha" & "x".repeat(93) & "\n").repeat(1324)[0 ..< 131040] & "\0\n",
  )
  discard fixture.file(
    "bin/bom.bin",
    "\xEF\xBB\xBF" & ("alpha" & "y".repeat(94) & "\n").repeat(656)[0 ..< 65534] & "\0\n",
  )
  discard fixture.file(".hidden.txt", "alpha\n")
  discard fixture.file(".ignore", "skipped.txt\n")
  discard fixture.file("skipped.txt", "alpha\n")

const
  randomPieces = [
    "a", "b", "c", "A", "B", " ", "\t", "1", ".", "-", "é", "日", "ab", "ba", "abc",
    "\xE9", "\xC3", "\x97", "\xF0\x9F", "\xED\xA0\x80", "\xC0\xAF", "\xFF",
  ]
    ## What the random lines are made of: ASCII letters in both cases, white
    ## space, a digit, punctuation, two multibyte letters, all UTF-8, and
    ## bytes that form no UTF-8 character: a lone lead or continuation byte,
    ## a truncated 4-byte sequence, a surrogate and an overlong form.

  randomAtoms = [
    "a", "b", "c", "A", "B", " ", "1", "é", "日", "\\.", "-", ".", "\\w", "\\W",
    "\\s", "\\S", "\\d", "[abc]", "[a-c]", "[^a]", "[^ ]", "[A-Ba]", "[0-9]", "[é日]",
  ]
  randomAssertions = ["^", "$", "\\b", "\\B", "\\<", "\\>"]
  randomQuantifiers = ["*", "+", "?", "{2}", "{1,2}", "{0,3}", "*?", "+?", "??"]

proc randomLine(rng: var Rand): string =
  for _ in 0 ..< rng.rand(0 .. 10):
    result.add rng.sample(randomPieces)

proc buildRandomTree(fixture: Fixture, rng: var Rand) =
  ## A few files of short random lines. Line ends are `\n` or `\r\n`, and
  ## some files end without one; no line holds a lone `\r`. Lines may hold
  ## bytes that are not UTF-8, alone or joined into a character.
  for i in 0 ..< 6:
    var content = ""
    let lines = rng.rand(1 .. 30)
    for j in 0 ..< lines:
      content.add randomLine(rng)
      if j < lines - 1 or rng.rand(1) == 0:
        content.add(if rng.rand(3) == 0: "\r\n" else: "\n")
    discard fixture.file("r" & $i & ".txt", content)

proc randomPiece(rng: var Rand, depth: int): string

proc randomSequence(rng: var Rand, depth: int): string =
  for _ in 0 ..< rng.rand(1 .. 4):
    result.add randomPiece(rng, depth)

proc randomAlternation(rng: var Rand, depth: int): string =
  result = randomSequence(rng, depth)
  for _ in 0 ..< rng.rand(0 .. 2):
    if rng.rand(2) == 0:
      result.add "|" & randomSequence(rng, depth)

proc randomPiece(rng: var Rand, depth: int): string =
  let roll = rng.rand(9)
  if roll == 0:
    return rng.sample(randomAssertions)
  var repeatable = true
  if roll == 1 and depth < 2:
    let open = if rng.rand(1) == 0: "(" else: "(?:"
    let inner = randomAlternation(rng, depth + 1)
    result = open & inner & ")"
    # reni refuses to repeat a group that may hold nothing but an assertion
    # (`(?:$)+`), which rg accepts; a group with any assertion is left alone.
    for assertion in randomAssertions:
      if inner.replace("[^", "").contains(assertion):
        repeatable = false
  else:
    result = rng.sample(randomAtoms)
  if repeatable and rng.rand(2) == 0:
    result.add rng.sample(randomQuantifiers)

proc randomCase(rng: var Rand): RgCase =
  result.pattern = randomAlternation(rng, 0)
  result.caseMode = rng.sample([cmSensitive, cmInsensitive, cmSmart])
  result.crlf = rng.rand(1) == 0

proc unplannedExclusions(diff: HitDiff): seq[Excluded] =
  var planned = initHashSet[string]()
  for path in mayDiffer:
    planned.incl nativePath(path)
  for item in diff.excluded:
    let colon = item.path.rfind(':')
    let path =
      if item.reason in [insideCrlfLineEnd, strayContinuationBoundary]:
        item.path[0 ..< colon]
      else:
        item.path
    if path notin planned:
      result.add item

proc showDiff(c: RgCase, diff: HitDiff) =
  checkpoint "case: " & $c
  for i in 0 ..< min(diff.missing.len, 10):
    checkpoint "rg has, shirabe misses: " & $diff.missing[i]
  for i in 0 ..< min(diff.unexpected.len, 10):
    checkpoint "shirabe has, rg misses: " & $diff.unexpected[i]
  for item in diff.excluded:
    checkpoint "excluded: " & $item

var
  envSnapshot: ProcessEnvSnapshot
  envScratch: Fixture

suite "comparison rules":
  test "files kept out as a whole":
    let plain = RgCase(pattern: "alpha")
    let crlf = RgCase(pattern: "alpha", crlf: true)
    # A file's chunks end where rg's do, so a raw NUL anywhere is compared.
    check exclusion(nulAt(65536), plain) == ""
    check exclusion(nulAt(65535), plain) == ""
    check exclusion("\nalpha\n\0", plain) == ""
    check exclusion("alpha\n\0", plain) == ""
    check exclusion("\nalpha\n", plain) == ""
    check exclusion(utf16("a\0b", littleEndian = true), plain) == "UTF-16 with a NUL"
    check exclusion(utf16("ab", littleEndian = false), plain) == ""
    check exclusion("a\rb\n", crlf) == "a carriage return inside a line under crlf"
    check exclusion("a\r", crlf) == "a carriage return inside a line under crlf"
    check exclusion("a\rb\n", plain) == ""
    check exclusion("a\r\nb\r\n", crlf) == ""
    check exclusion(utf16("a\r\nb", littleEndian = true), crlf) == ""
    # Bytes that are not UTF-8 are no reason to keep a file out.
    check exclusion("caf\xE9\n", plain) == ""

  test "patterns kept out":
    check uncomparable(RgCase(pattern: "alpha")) == ""
    check uncomparable(RgCase(pattern: "b|\\n")).len > 0
    check uncomparable(RgCase(pattern: "\\b{start}x")).len > 0
    check uncomparable(RgCase(pattern: "[[:alpha:]]")).len > 0
    check uncomparable(RgCase(pattern: "a++")).len > 0
    check uncomparable(RgCase(pattern: "[a-z--c]")).len > 0
    check uncomparable(RgCase(pattern: "\\xC3\\xA9", caseMode: cmSmart)).len > 0
    check uncomparable(RgCase(pattern: "\\xC3\\xA9")) == ""
    check uncomparable(RgCase(pattern: "strasse", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "strasse")) == ""
    check uncomparable(RgCase(pattern: "STRASSE", caseMode: cmSmart)) == ""
    check uncomparable(RgCase(pattern: "(?i)fin")).len > 0
    check uncomparable(RgCase(pattern: "(?i)fin", fixed: true)) == ""
    # Smart case folds as reni reads it: a named class (`\S`) is no
    # uppercase literal, `\x53` and `[A-Z]` are.
    check uncomparable(RgCase(pattern: "\\Sstrasse", caseMode: cmSmart)).len > 0
    check uncomparable(RgCase(pattern: "\\p{Lu}ss", caseMode: cmSmart)).len > 0
    check uncomparable(RgCase(pattern: "Strasse", caseMode: cmSmart)) == ""
    check uncomparable(RgCase(pattern: "\\x53trasse", caseMode: cmSmart)) == ""
    check uncomparable(RgCase(pattern: "[A-Z]ss", caseMode: cmSmart)) == ""
    # A flag group folds in every mode, whatever other flags it holds.
    check uncomparable(RgCase(pattern: "(?i)Strasse", caseMode: cmSmart)).len > 0
    check uncomparable(RgCase(pattern: "(?si)strasse")).len > 0
    check uncomparable(RgCase(pattern: "(?mi:fin)")).len > 0
    # Characters whose fold is several characters, either way round.
    check uncomparable(RgCase(pattern: "İstanbul", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "ǰ", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "αι", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "İstanbul")) == ""
    # reni joins literals before it folds, and folds escaped characters and
    # bracket classes too; an ordinary class keeps the pattern comparable.
    check uncomparable(RgCase(pattern: "(?:s)s", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "s\\x73", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "(?:f)i", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "\\x{DF}", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "[ß]", caseMode: cmInsensitive)).len > 0
    check uncomparable(RgCase(pattern: "[a-z]s", caseMode: cmInsensitive)) == ""
    # A newline or a carriage return written by its number in any form.
    check uncomparable(RgCase(pattern: "b|\\x{a}")).len > 0
    check uncomparable(RgCase(pattern: "b|\\x{000A}")).len > 0
    check uncomparable(RgCase(pattern: "b|\\u000a")).len > 0
    check uncomparable(RgCase(pattern: "a\\x{d}", crlf: true)).len > 0
    check uncomparable(RgCase(pattern: "a\\U{D}", crlf: true)).len > 0
    check uncomparable(RgCase(pattern: "a\\x{d}")) == ""
    # An escaped backslash takes the `x` as text.
    check uncomparable(RgCase(pattern: "a\\\\x0a")) == ""
    check uncomparable(RgCase(pattern: "a\\\\\\x0a")).len > 0
    check uncomparable(RgCase(pattern: "a\\z", crlf: true)).len > 0
    check uncomparable(RgCase(pattern: "a\\z")) == ""
    check uncomparable(RgCase(pattern: "a\\r", crlf: true)).len > 0
    # A fixed string means its text, so metacharacters and escapes do not
    # count; a newline or a carriage return in the text still does.
    check uncomparable(RgCase(pattern: "[[:a++", fixed: true)) == ""
    check uncomparable(RgCase(pattern: "\\n\\z\\r", fixed: true, crlf: true)) == ""
    check uncomparable(RgCase(pattern: "a\nb", fixed: true)).len > 0
    check uncomparable(RgCase(pattern: "a\rb", fixed: true, crlf: true)).len > 0

  test "missing columns and stray continuation bytes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("eof.txt", "x\nabc")
    discard fixture.file("crlf.txt", "c\r\nd\r\n")
    discard fixture.file("latin.txt", "ok\ncaf\xE9 alpha\n")
    discard fixture.file("stray.txt", "x\n\x97  a\n")

    # An empty match at the end of a file without a final newline: rg gives
    # no column, shirabe the end of the line.
    let atEnd = RgCase(pattern: "$")
    var diff = compareHits(
      fixture.root,
      atEnd,
      [(path: "eof.txt", line: 1, column: 2), (path: "eof.txt", line: 2, column: 4)],
      [(path: "eof.txt", line: 1, column: 2), (path: "eof.txt", line: 2, column: 0)],
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    # Another column on that line is still a difference.
    diff = compareHits(
      fixture.root,
      atEnd,
      [(path: "eof.txt", line: 2, column: 1)],
      [(path: "eof.txt", line: 2, column: 0)],
    )
    check diff.missing.len == 1 and diff.unexpected.len == 1

    # rg's empty match inside a CRLF line end.
    let boundary = RgCase(pattern: "\\B", crlf: true)
    diff =
      compareHits(fixture.root, boundary, [], [(path: "crlf.txt", line: 1, column: 0)])
    check diff.missing.len == 0
    check diff.excluded == @[(path: "crlf.txt:1", reason: insideCrlfLineEnd)]
    # Without crlf, rg sees no such spot, so the line is a difference.
    diff = compareHits(
      fixture.root, RgCase(pattern: "\\B"), [], [(path: "crlf.txt", line: 1, column: 0)]
    )
    check diff.missing.len == 1

    # A line that is not UTF-8 is compared like any other line.
    let folded = RgCase(pattern: "alpha", caseMode: cmInsensitive)
    diff =
      compareHits(fixture.root, folded, [], [(path: "latin.txt", line: 2, column: 6)])
    check diff.missing.len == 1 and diff.unexpected.len == 0
    check diff.excluded.len == 0

    # rg's reading of the whole buffer steps back over the continuation
    # bytes that open a line, finds the `\n` before it, and puts `\B` just
    # past them; shirabe reads the line alone.
    let stray = RgCase(pattern: "\\B")
    diff = compareHits(
      fixture.root,
      stray,
      [(path: "stray.txt", line: 2, column: 3)],
      [(path: "stray.txt", line: 2, column: 2)],
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "stray.txt:2", reason: strayContinuationBoundary)]
    # Only a `\B` answer at that spot is kept out.
    diff = compareHits(
      fixture.root,
      RgCase(pattern: "x"),
      [(path: "stray.txt", line: 2, column: 3)],
      [(path: "stray.txt", line: 2, column: 2)],
    )
    check diff.missing.len == 1 and diff.unexpected.len == 1
    check diff.excluded.len == 0
    # A match shirabe reports before that spot stays a difference.
    diff = compareHits(
      fixture.root,
      stray,
      [(path: "stray.txt", line: 2, column: 1)],
      [(path: "stray.txt", line: 2, column: 2)],
    )
    check diff.missing.len == 1 and diff.unexpected.len == 1
    check diff.excluded.len == 0
    # A line kept out for rg's `\B` also drops what shirabe reports on it: a
    # hit past the spot, or none, does not count as a difference. rg's second
    # submatch is no stand-in, since the match at the spot can eat into the
    # next.
    diff = compareHits(
      fixture.root,
      stray,
      [(path: "stray.txt", line: 2, column: 4)],
      [(path: "stray.txt", line: 2, column: 2)],
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "stray.txt:2", reason: strayContinuationBoundary)]
    diff =
      compareHits(fixture.root, stray, [], [(path: "stray.txt", line: 2, column: 2)])
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "stray.txt:2", reason: strayContinuationBoundary)]
    # An escaped backslash takes the `B` as text: no `\B` assertion, so the
    # line stays a difference.
    diff = compareHits(
      fixture.root,
      RgCase(pattern: "\\\\B"),
      [],
      [(path: "stray.txt", line: 2, column: 2)],
    )
    check diff.missing.len == 1 and diff.unexpected.len == 0
    check diff.excluded.len == 0

  test "where rg's line buffer stops at a NUL":
    let filler = repeat(repeat('x', 99) & "\n", 700)
    proc stops(bytes: string): seq[int] =
      let nul = bytes.find('\0')
      var capacity = rgBufferCapacity
      result.add bufferStopLines(bytes, nul, capacity)
      while capacity < bytes.len:
        capacity *= 3
        result.add bufferStopLines(bytes, nul, capacity)

    # A newline among the first three bytes ends the first read there, so a
    # grown buffer meets the NUL in its second read.
    check stops("a\nb\na a\n" & filler & "a\n\0") == @[658, 1]
    check stops("\na a\n" & filler & "\0") == @[657, 1]
    # A byte order mark is dropped and asks for no read of its own.
    check stops("\xEF\xBB\xBFa a\n" & filler & "\0") == @[656, 0]
    # A line longer than the buffer grows it.
    check stops("a" & repeat('x', 70000) & "\n" & filler & "\0") == @[0, 0]
    check stops("a\nb\0") == @[1]

  test "a NUL rg may meet with a buffer an earlier file grew":
    let fixture = newFixture()
    defer:
      fixture.remove()
    proc lines(width, count: int, special: openArray[(int, string)]): seq[string] =
      result.add "x a"
      for _ in 1 .. count:
        result.add repeat('x', width)
      for (line, text) in special:
        result[line - 1] = text & repeat('x', width - text.len)

    # A fresh buffer searches 1984 lines, one grown to three times its size
    # 1986, and one grown nine times none.
    let later = lines(98, 2001, [(1985, "a"), (1986, "a"), (1987, "a"), (2002, "a")])
    discard fixture.file("later.bin", later.join("\n") & "\n\0")
    # A fresh buffer searches 658 lines, a grown one the first alone.
    let filler = repeat(repeat('x', 99) & "\n", 700)
    discard fixture.file("sooner.bin", "a\nb\na a\n" & filler & "a\n\0")
    discard fixture.file("text.txt", "a\nb\na a\n" & filler & "a\n")
    let c = RgCase(pattern: "a")
    proc hits(path: string, spots: openArray[(int, int)]): seq[RgHit] =
      for (line, column) in spots:
        result.add (path: path, line: line, column: column)

    let first = [(1, 3)]
    let grown = [(1, 3), (1985, 1), (1986, 1)]

    # rg stopped later: kept out only when asked to.
    var diff = compareHits(
      fixture.root,
      c,
      hits("later.bin", first),
      hits("later.bin", grown),
      carriedBuffers = true,
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "later.bin", reason: carriedBufferStop)]
    diff =
      compareHits(fixture.root, c, hits("later.bin", first), hits("later.bin", grown))
    check diff.missing.len == 2 and diff.excluded.len == 0
    # rg stopped before any line.
    diff =
      compareHits(fixture.root, c, hits("later.bin", first), [], carriedBuffers = true)
    check diff.excluded.len == 1 and diff.missing.len == 0
    # rg stopped sooner.
    let head = [(1, 1), (3, 1), (3, 3)]
    diff = compareHits(
      fixture.root,
      c,
      hits("sooner.bin", head),
      hits("sooner.bin", [(1, 1)]),
      carriedBuffers = true,
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "sooner.bin", reason: carriedBufferStop)]
    # A hit rg lacks on a line both sides searched is a difference, even
    # when it gives fewer lines.
    diff = compareHits(
      fixture.root,
      c,
      hits("sooner.bin", head),
      hits("sooner.bin", [(1, 1), (3, 1)]),
      carriedBuffers = true,
    )
    check diff.unexpected.len == 1 and diff.excluded.len == 0
    diff =
      compareHits(fixture.root, c, hits("sooner.bin", head), [], carriedBuffers = true)
    check diff.unexpected.len == 3 and diff.excluded.len == 0
    # We read with a fresh buffer, so a hit of ours past its stop, or one we
    # lack before it, is a difference.
    diff = compareHits(
      fixture.root,
      c,
      hits("later.bin", [(1, 3), (1985, 1)]),
      hits("later.bin", first),
      carriedBuffers = true,
    )
    check diff.unexpected.len == 1 and diff.excluded.len == 0
    diff =
      compareHits(fixture.root, c, [], hits("later.bin", grown), carriedBuffers = true)
    check diff.missing.len == 3 and diff.excluded.len == 0
    # No buffer searches the lines past 1986.
    diff = compareHits(
      fixture.root,
      c,
      hits("later.bin", first),
      hits("later.bin", @grown & @[(1987, 1)]),
      carriedBuffers = true,
    )
    check diff.missing.len == 3 and diff.excluded.len == 0
    # Without a NUL there is nothing for rg to stop at.
    diff = compareHits(
      fixture.root,
      c,
      hits("text.txt", head),
      hits("text.txt", [(1, 1)]),
      carriedBuffers = true,
    )
    check diff.unexpected.len == 2 and diff.excluded.len == 0
    # A line rg gives without a column is settled first, and the file kept
    # out whole is not counted again for it.
    let crlf = lines(97, 2001, [(2, "b"), (1985, "a"), (1986, "a")])
    discard fixture.file("crlf.bin", crlf.join("\r\n") & "\r\n\0")
    let crlfCase = RgCase(pattern: "a", crlf: true)
    diff = compareHits(
      fixture.root,
      crlfCase,
      hits("crlf.bin", first),
      hits("crlf.bin", @grown & @[(2, 0)]),
      carriedBuffers = true,
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "crlf.bin", reason: carriedBufferStop)]
    # The settled line still shows that rg searched it.
    discard fixture.file(
      "crlf-sooner.bin",
      "a\r\nb\r\na\r\n" & repeat(repeat('x', 98) & "\r\n", 700) & "\0",
    )
    diff = compareHits(
      fixture.root,
      crlfCase,
      hits("crlf-sooner.bin", [(1, 1), (3, 1)]),
      hits("crlf-sooner.bin", [(1, 1), (2, 0)]),
      carriedBuffers = true,
    )
    check diff.unexpected.len == 1 and diff.missing.len == 0
    check diff.excluded == @[(path: "crlf-sooner.bin:2", reason: insideCrlfLineEnd)]
    # So is a line past a stray continuation byte.
    let stray = lines(98, 2001, [(2, "\x97  a"), (1985, "a"), (1986, "a")])
    discard fixture.file("stray.bin", stray.join("\n") & "\n\0")
    diff = compareHits(
      fixture.root,
      RgCase(pattern: "\\B"),
      hits("stray.bin", [(2, 3)]),
      hits("stray.bin", [(2, 2), (1985, 1), (1986, 1)]),
      carriedBuffers = true,
    )
    check diff.missing.len == 0 and diff.unexpected.len == 0
    check diff.excluded == @[(path: "stray.bin", reason: carriedBufferStop)]

  test "planned exclusions":
    var diff = HitDiff(
      excluded: @[
        (path: "midcr.txt:2", reason: insideCrlfLineEnd),
        (path: "midcr.txt:2", reason: strayContinuationBoundary),
      ]
    )
    check unplannedExclusions(diff).len == 0
    # A line of a file the edge tree does not name stays a difference.
    diff =
      HitDiff(excluded: @[(path: "plain.txt:2", reason: strayContinuationBoundary)])
    check unplannedExclusions(diff) ==
      @[(path: "plain.txt:2", reason: strayContinuationBoundary)]

suite "search agrees with rg":
  setup:
    # Keeps the process's global git configuration out of every run; rg gets
    # its own empty HOME from the isolated environment.
    envSnapshot = saveProcessEnv()
    envScratch = newFixture("shirabe-search-env-")
    isolateProcessEnv(envScratch)
  teardown:
    restoreProcessEnv(envSnapshot)
    envScratch.remove()

  test "the table of patterns over edge-case files":
    if not hasRg():
      skip()
    else:
      let fixture = newFixture()
      defer:
        fixture.remove()
      buildEdgeTree(fixture)
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var compared = 0
      for entry in tableCases:
        for crlf in [false, true]:
          let c = RgCase(
            pattern: entry.pattern,
            fixed: entry.fixed,
            caseMode: entry.caseMode,
            crlf: crlf,
          )
          let why = uncomparable(c)
          if why.len > 0:
            # Every pattern in the table is meant to be comparable without
            # crlf; under crlf some are not.
            if not crlf:
              checkpoint "case: " & $c & ": " & why
              fail()
            continue
          let ours = shirabeHits(workers, fixture.root, c)
          # rg keeps the buffer `long.txt` grows for the files it reads after
          # it, which moves where it meets the NUL of `bin/carry.bin` and
          # `bin/nul-65536.bin`. Sorting reads `bin/` first, so no file with a
          # NUL comes after `long.txt`, whatever order the file system lists.
          let theirs =
            isolated.rgSearch(fixture.root, c.pattern, rgArgs(c) & @["--sort", "path"])
          let diff = compareHits(fixture.root, c, triples(ours.hits), theirs)
          let unplanned = unplannedExclusions(diff)
          if ours.state != rsDone or ours.diagnostics.len > 0 or diff.missing.len > 0 or
              diff.unexpected.len > 0 or unplanned.len > 0:
            showDiff(c, diff)
            for message in ours.diagnostics:
              checkpoint "diagnostic: " & $message
          check ours.state == rsDone
          check ours.diagnostics.len == 0
          check diff.missing.len == 0
          check diff.unexpected.len == 0
          check unplanned.len == 0
          compared += theirs.len
      # The comparison is only worth something if rg found lines.
      check compared > 1000

  test "random patterns over random lines":
    if not hasRg():
      skip()
    else:
      # SHIRABE_SEED tries another tree and other patterns.
      let seedText = getEnv("SHIRABE_SEED")
      let seed =
        if seedText.len > 0:
          parseInt(seedText)
        else:
          0x7267
      var rng = initRand(seed)
      let fixture = newFixture()
      defer:
        fixture.remove()
      buildRandomTree(fixture, rng)
      let isolated = newIsolatedEnv()
      defer:
        isolated.remove()

      var tried, compared, failed = 0
      while tried < 400 and failed < 5:
        let c = randomCase(rng)
        if uncomparable(c).len > 0:
          continue
        inc tried
        var ourError, theirError = ""
        var ours: SearchOutcome
        var theirs: seq[RgHit]
        try:
          ours = shirabeHits(workers, fixture.root, c)
        except PatternError as error:
          ourError = error.msg
        try:
          theirs = isolated.rgSearch(fixture.root, c.pattern, rgArgs(c))
        except OSError as error:
          theirError = error.msg
        if ourError.len > 0 or theirError.len > 0:
          # A pattern both refuse says nothing; one refused by one side only
          # is a difference of dialect to look at.
          if ourError.len == 0 or theirError.len == 0:
            inc failed
            checkpoint "seed: " & $seed & ", case " & $tried & ": " & $c
            checkpoint "shirabe: " & ourError
            checkpoint "rg: " & theirError
            fail()
          continue
        let diff = compareHits(fixture.root, c, triples(ours.hits), theirs)
        compared += theirs.len
        # The random files hold no NUL, UTF-16 or lone `\r`; the differences
        # kept out are rg's matches inside a CRLF line end and the `\B` its
        # buffer reading puts past a stray continuation byte.
        var unplanned = 0
        for item in diff.excluded:
          if item.reason notin [insideCrlfLineEnd, strayContinuationBoundary]:
            inc unplanned
        if ours.state != rsDone or ours.diagnostics.len > 0 or diff.missing.len > 0 or
            diff.unexpected.len > 0 or unplanned > 0:
          inc failed
          checkpoint "seed: " & $seed & ", case " & $tried
          showDiff(c, diff)
          for message in ours.diagnostics:
            checkpoint "diagnostic: " & $message
          fail()
      check failed == 0
      check compared > 1000
