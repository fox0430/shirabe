## Tests searching one file in chunks: hit fields, encodings, binary chunks,
## long lines, the text cut, the step limit, limits and the stop flag.

import std/[atomics, os, sequtils, strutils, unicode, unittest]
import shirabe/[searcher, walk]
import support/diagtext
import support/fixture

when sharesLongLineBuffers:
  import std/algorithm

when defined(linux):
  import std/posix

  proc memoryInUse(): int =
    ## The resident bytes of the process.
    let fields = strutils.splitWhitespace(readFile("/proc/self/statm"))
    parseInt(fields[1]) * int(sysconf(SC_PAGESIZE))

elif defined(macosx):
  import std/posix

  type RusageInfoV2 {.importc: "struct rusage_info_v2", header: "<sys/resource.h>".} = object
    ri_phys_footprint: uint64

  var rusageInfoV2 {.importc: "RUSAGE_INFO_V2", header: "<sys/resource.h>".}: cint

  proc procPidRusage(
    pid: cint, flavor: cint, buffer: pointer
  ): cint {.importc: "proc_pid_rusage", header: "<libproc.h>".}

  proc memoryInUse(): int =
    ## The footprint of the process, which pages given back with
    ## MADV_FREE_REUSABLE leave at once.
    var info: RusageInfoV2
    doAssert procPidRusage(cint(getpid()), rusageInfoV2, addr info) == 0
    int(info.ri_phys_footprint)

type SearchOutcome = object
  hits: seq[LineHit]
  status: SearchStatus
  diagnostics: seq[Diagnostic]
  hitsProduced: int

proc utf16(text: string, littleEndian: bool): string =
  ## Encodes `text` as UTF-16 with a byte order mark.
  proc addUnit(dest: var string, unit: int) =
    if littleEndian:
      dest.add char(unit and 0xFF)
      dest.add char((unit shr 8) and 0xFF)
    else:
      dest.add char((unit shr 8) and 0xFF)
      dest.add char(unit and 0xFF)

  result = if littleEndian: "\xFF\xFE" else: "\xFE\xFF"
  for rune in text.runes:
    let code = int(rune)
    if code < 0x10000:
      result.addUnit code
    else:
      let pair = code - 0x10000
      result.addUnit 0xD800 + (pair shr 10)
      result.addUnit 0xDC00 + (pair and 0x3FF)

proc searchFixture(
    fixture: Fixture,
    rel, pattern: string,
    fixed = false,
    caseMode = cmSensitive,
    crlf = false,
    maxHits = 0,
    maxLineBytes = 0,
    stop: WalkSignal = nil,
    chunkSize = 0,
    countLines = false,
): SearchOutcome =
  var options = SearchOptions(
    pattern: pattern,
    fixed: fixed,
    caseMode: caseMode,
    crlf: crlf,
    countLines: countLines,
  )
  if maxLineBytes > 0:
    options.maxLineBytes = maxLineBytes
  var searcher = newSearcher(options)
  when defined(shirabeTestHooks):
    let previousChunkSize = testChunkSize
    if chunkSize > 0:
      testChunkSize = chunkSize
    defer:
      testChunkSize = previousChunkSize
  result.status = searchFile(
    searcher,
    fixture.path(rel),
    rel,
    result.hits,
    result.diagnostics,
    maxHits = maxHits,
    stop = stop,
  )
  result.hitsProduced = searcher.hitsProduced

proc flushSizes(
    path: string, flushAt: int, flushBytes = 0
): tuple[sizes: seq[int], total, hitsProduced, remaining: int] =
  ## Searches `path` with a flush callback that counts and drops the batches.
  var searcher = newSearcher(defaultSearchOptions("hit"))
  var sizes: seq[int]
  var total = 0
  let flush: HitFlusher = proc(
      hits: var seq[LineHit], diagnostics: var seq[Diagnostic]
  ): bool {.closure, gcsafe.} =
    sizes.add hits.len
    inc total, hits.len
    hits.setLen(0)
    true
  var hits: seq[LineHit]
  var diagnostics: seq[Diagnostic]
  discard searchFile(
    searcher,
    path,
    "many.txt",
    hits,
    diagnostics,
    flush = flush,
    flushAt = flushAt,
    flushBytes = flushBytes,
  )
  (sizes, total, searcher.hitsProduced, hits.len)

proc rows(hits: openArray[LineHit]): seq[tuple[line: int, column: int, text: string]] =
  for hit in hits:
    result.add (hit.line, hit.column, hit.text)

type BelowRootOutcome = object
  walkStatus: WalkStatus
  controlHits: int
  escapeStatus: SearchStatus
  hits: int
  diagnostics: seq[Diagnostic]

proc searchBelowRoot(root, inside, escapeAbs, escapeRel: string): BelowRootOutcome =
  ## Opens `root` for a walk, then searches `inside` below it and `escapeRel`,
  ## a path that climbs out of the root.
  var searcher = newSearcher(defaultSearchOptions("hit"))
  var hits: seq[LineHit]
  var diagnostics: seq[Diagnostic]
  var walkDiagnostics: seq[Diagnostic]
  var rootDir = noRootDirHandle
  var controlHits = -1
  var escapeStatus = ssStopped
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    if path == inside:
      var controlDiagnostics: seq[Diagnostic]
      discard searchFileBelow(
        searcher, rootDir, root / inside, inside, hits, controlDiagnostics
      )
      controlHits = hits.len
      hits.setLen(0)
      diagnostics.setLen(0)
      escapeStatus =
        searchFileBelow(searcher, rootDir, escapeAbs, escapeRel, hits, diagnostics)
    true
  result.walkStatus = walkFilesWithRoot(
    root, defaultWalkOptions(), visit, walkDiagnostics, rootDir = rootDir
  )
  result.controlHits = controlHits
  result.escapeStatus = escapeStatus
  result.hits = hits.len
  result.diagnostics = diagnostics

proc searchNulBelow(
    root, inside, nulRel: string
): tuple[
  walkStatus: WalkStatus, status: SearchStatus, hits: int, diagnostics: seq[Diagnostic]
] =
  ## Walks `root` and searches `nulRel`, a path that holds a NUL byte, below
  ## it once `inside` is visited.
  var searcher = newSearcher(defaultSearchOptions("hit"))
  var hits: seq[LineHit]
  var diagnostics: seq[Diagnostic]
  var walkDiagnostics: seq[Diagnostic]
  var rootDir = noRootDirHandle
  var status = ssStopped
  let visit: WalkVisitor = proc(path: string): bool {.closure, gcsafe.} =
    if path == inside:
      status = searchFileBelow(
        searcher, rootDir, root / "missing.txt", nulRel, hits, diagnostics
      )
    true
  var opts = defaultWalkOptions()
  opts.ignoreFiles = {}
  result.walkStatus =
    walkFilesWithRoot(root, opts, visit, walkDiagnostics, rootDir = rootDir)
  result.status = status
  result.hits = hits.len
  result.diagnostics = diagnostics

suite "hits":
  test "one hit per line, at the first match":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("sample.txt", "alpha beta\nzero\nbeta beta\n")

    let outcome = searchFixture(fixture, "sample.txt", "beta")
    check outcome.status == ssDone
    check outcome.diagnostics.len == 0
    check rows(outcome.hits) == @[(1, 6, "alpha beta"), (3, 0, "beta beta")]
    check outcome.hits[0].textStart == 0
    check not outcome.hits[0].truncated

  test "countLines counts the lines and adds none":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("sample.txt", "alpha beta\nzero\nbeta beta\nbeta")
    discard fixture.file("none.txt", "alpha\n")

    let outcome = searchFixture(fixture, "sample.txt", "beta", countLines = true)
    check outcome.status == ssDone
    check outcome.hits.len == 0
    check outcome.hitsProduced == 3

    # Chunks that end inside the file add to one count.
    let chunked =
      searchFixture(fixture, "sample.txt", "beta", chunkSize = 8, countLines = true)
    check chunked.hits.len == 0
    check chunked.hitsProduced == 3

    let cut =
      searchFixture(fixture, "sample.txt", "beta", maxHits = 2, countLines = true)
    check cut.status == ssCut
    check cut.hits.len == 0
    check cut.hitsProduced == 2

    let empty = searchFixture(fixture, "none.txt", "beta", countLines = true)
    check empty.status == ssDone
    check empty.hitsProduced == 0

  test "countLines calls the flush with no hits every flushAt lines":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let path = fixture.file("many.txt", "hit\n".repeat(10))
    var options = defaultSearchOptions("hit")
    options.countLines = true
    var searcher = newSearcher(options)
    var calls = 0
    let flush: HitFlusher = proc(
        hits: var seq[LineHit], diagnostics: var seq[Diagnostic]
    ): bool {.closure, gcsafe.} =
      check hits.len == 0
      inc calls
      calls < 2
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    let status = searchFile(
      searcher, path, "many.txt", hits, diagnostics, flush = flush, flushAt = 4
    )
    check status == ssStopped
    check calls == 2
    check hits.len == 0
    check searcher.hitsProduced == 8

  test "line numbers are 1-based and a final line needs no newline":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("lines.txt", "one\ntwo\nthree")

    check rows(searchFixture(fixture, "lines.txt", "three").hits) == @[(3, 0, "three")]
    check searchFixture(fixture, "lines.txt", "nothing").hits.len == 0

  test "line numbers count runs of newlines longer than a counting block":
    # The newlines are counted in blocks of 255 bytes, starting afresh at
    # each match; the gaps between matches make one count cover none, one
    # or several whole blocks, with or without bytes left over.
    let fixture = newFixture()
    defer:
      fixture.remove()
    var text = ""
    var expected: seq[(int, int, string)]
    var line = 1
    for gap in [0, 1, 254, 255, 256, 510, 511, 1000]:
      for _ in 0 ..< gap:
        text.add '\n'
      line += gap
      text.add "hit\n"
      expected.add (line, 0, "hit")
      inc line
    discard fixture.file("runs.txt", text)

    check rows(searchFixture(fixture, "runs.txt", "hit").hits) == expected

  test "an empty file has no hits":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("empty.txt", "")

    let outcome = searchFixture(fixture, "empty.txt", "")
    check outcome.status == ssDone
    check outcome.hits.len == 0

  test "without crlf the text keeps the carriage return":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("crlf.txt", "foo\r\nbar\r\nend\r")

    # `o.` takes the carriage return as its second byte, so the line the
    # matcher reads holds it, and so does the text.
    check rows(searchFixture(fixture, "crlf.txt", "o.$").hits) == @[(1, 2, "foo\r")]
    check rows(searchFixture(fixture, "crlf.txt", "bar").hits) == @[(2, 0, "bar\r")]
    check rows(searchFixture(fixture, "crlf.txt", "end").hits) == @[(3, 0, "end\r")]

  test "crlf leaves the line's last carriage return out of the text":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("crlf.txt", "foo\r\n\r\nmid\rx\r\nend\r")

    check rows(searchFixture(fixture, "crlf.txt", "foo$", crlf = true).hits) ==
      @[(1, 0, "foo")]
    # A `\r` inside the line stays; only the one that ends it goes.
    check rows(searchFixture(fixture, "crlf.txt", "x$", crlf = true).hits) ==
      @[(3, 4, "mid\rx")]
    # At the end of the file a last `\r` is a cut `\r\n` to the matcher.
    check rows(searchFixture(fixture, "crlf.txt", "end$", crlf = true).hits) ==
      @[(4, 0, "end")]
    check rows(searchFixture(fixture, "crlf.txt", "^$", crlf = true).hits) ==
      @[(2, 0, "")]

  test "columns count bytes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("jp.txt", "x日本語\n")

    check rows(searchFixture(fixture, "jp.txt", "日本").hits) ==
      @[(1, 1, "x日本語")]

  test "invalid UTF-8 stays in the text":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("bad.txt", "\xE9abc\n")

    check rows(searchFixture(fixture, "bad.txt", "abc").hits) == @[(1, 1, "\xE9abc")]

  test "search options reach the matcher":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("opts.txt", "Foo foo\nFOO\n")

    check rows(searchFixture(fixture, "opts.txt", "foo").hits) == @[(1, 4, "Foo foo")]
    check rows(searchFixture(fixture, "opts.txt", "foo", caseMode = cmInsensitive).hits) ==
      @[(1, 0, "Foo foo"), (2, 0, "FOO")]
    check searchFixture(fixture, "opts.txt", "f.o", fixed = true).hits.len == 0

  test "a second file appends after the first":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("one.txt", "a\n")
    let rel = nativePath("sub/two.txt")
    discard fixture.file(rel, "a\na\n")

    var searcher = newSearcher(defaultSearchOptions("a"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(searcher, fixture.path("one.txt"), "one.txt", hits, diagnostics) ==
      ssDone
    check searchFile(searcher, fixture.path(rel), rel, hits, diagnostics) == ssDone
    check hits.mapIt(it.line) == @[1, 1, 2]

suite "chunks":
  test "a line longer than a chunk is searched whole":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "x".repeat(100) & "needle" & "y".repeat(100)
    discard fixture.file("long.txt", line & "\nshort\n")

    let outcome = searchFixture(fixture, "long.txt", "needle", chunkSize = 16)
    check rows(outcome.hits) == @[(1, 100, line)]

  test "a line split by a chunk boundary is not searched in pieces":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "aa" & "b".repeat(70)
    discard fixture.file("span.txt", line & "\n")

    let outcome =
      searchFixture(fixture, "span.txt", "b".repeat(70), fixed = true, chunkSize = 8)
    check rows(outcome.hits) == @[(1, 2, line)]

  test "an incomplete tail is not searched before its line is complete":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "needle" & "x".repeat(100)
    discard fixture.file("tail.txt", "short\n" & line & "\ndone\n")

    # The first read ends after `needle`, inside the second line.
    let outcome = searchFixture(fixture, "tail.txt", "needle", chunkSize = 32)
    check rows(outcome.hits) == @[(2, 0, line)]

  test "line numbers continue across chunks":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("many.txt", "a\nb\nc\nd\ne\n")

    let outcome = searchFixture(fixture, "many.txt", "[a-e]", chunkSize = 2)
    check rows(outcome.hits) ==
      @[(1, 0, "a"), (2, 0, "b"), (3, 0, "c"), (4, 0, "d"), (5, 0, "e")]

  test "a match in the final line is found":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("nonl.txt", "first\nlast")

    let outcome = searchFixture(fixture, "nonl.txt", "last", chunkSize = 4)
    check rows(outcome.hits) == @[(2, 0, "last")]

  test "the next file starts with none of the last file's bytes":
    # The searcher keeps its buffers for the next file. A file cut while a
    # tail was carried, one whose long line grew the buffer past what is
    # kept, a UTF-16 file and a stream are each followed by a file that must
    # read as it would alone.
    let fixture = newFixture()
    defer:
      fixture.remove()
    # With 16-byte chunks the second chunk reads "needle two\ncd\nef" and
    # carries "ef" when its match cuts the file.
    discard fixture.file("cut.txt", "needle one\nab\nneedle two\ncd\nef\n")
    let long = "needle" & "x".repeat(300 * 1024)
    discard fixture.file("long.txt", long & "\n")
    discard fixture.file("le.txt", utf16("x\nneedle 16\n", littleEndian = true))
    let streamed = fixture.file("stream.txt", "y\nneedle s\nz")
    discard fixture.file("next.txt", "a needle\nb\n")

    var searcher = newSearcher(defaultSearchOptions("needle"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    proc searchNext(searcher: var Searcher) =
      check searchFile(
        searcher, fixture.path("next.txt"), "next.txt", hits, diagnostics
      ) == ssDone
      # A file without a long line leaves room the next one reuses.
      check searcher.keptBufferRoom.line > 0

    block:
      let previousChunkSize = testChunkSize
      testChunkSize = 16
      defer:
        testChunkSize = previousChunkSize
      check searchFile(
        searcher, fixture.path("cut.txt"), "cut.txt", hits, diagnostics, maxHits = 1
      ) == ssCut
      searcher.searchNext()
    check searchFile(searcher, fixture.path("long.txt"), "long.txt", hits, diagnostics) ==
      ssDone
    # The long line grew the read buffer past what is kept, so it went to the
    # shared buffers, or was freed where they are not shared.
    check searcher.keptBufferRoom.line == 0
    searcher.searchNext()
    check searchFile(searcher, fixture.path("le.txt"), "le.txt", hits, diagnostics) ==
      ssDone
    searcher.searchNext()
    block:
      var file = open(streamed)
      defer:
        file.close()
      check searchStream(searcher, file, "<stdin>", hits, diagnostics) == ssDone
    searcher.searchNext()
    check diagnostics.len == 0
    check rows(hits) ==
      @[
        (1, 0, "needle one"),
        (1, 2, "a needle"),
        (1, 0, long[0 ..< 512]),
        (1, 2, "a needle"),
        (2, 0, "needle 16"),
        (1, 2, "a needle"),
        (2, 0, "needle s"),
        (1, 2, "a needle"),
      ]

  # Buffers are not shared under `-d:useMalloc`, refc or Nim before 2.2.12.
  when sharesLongLineBuffers:
    test "a long line on another searcher takes the buffer without its bytes":
      # A buffer a long line grew is shared, not kept by its searcher. The
      # next long line takes it with the first file's bytes past its own end,
      # which must not be searched.
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("first.txt", "x".repeat(2 * 1024 * 1024) & "needle\n")
      discard fixture.file("second.txt", "y".repeat(1024 * 1024) & "\n")

      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      var first = newSearcher(defaultSearchOptions("needle"))
      check searchFile(first, fixture.path("first.txt"), "first.txt", hits, diagnostics) ==
        ssDone
      check first.keptBufferRoom.line == 0
      let before = sorted(sharedBufferRooms())
      check max(before) > 2 * 1024 * 1024
      var second = newSearcher(defaultSearchOptions("needle"))
      check searchFile(
        second, fixture.path("second.txt"), "second.txt", hits, diagnostics
      ) == ssDone
      # The second search took a shared buffer and gave it back.
      check sorted(sharedBufferRooms()) == before
      check hits.len == 1
      check hits[0].line == 1
      check diagnostics.len == 0

  # The pages go back from destructors, which refc does not run.
  when declared(memoryInUse) and defined(gcDestructors):
    test "a long line's buffers give back their pages once searched":
      # Nim's allocator keeps what a thread frees below a gigabyte, so each
      # thread that read a long line held its buffers' pages for good: the
      # rooms the read buffer grew out of, and the buffer itself once the
      # last searcher was gone. A shared buffer keeps its room for the next
      # long line, which must still find its hit.
      const lineBytes = 12 * 1024 * 1024
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("long.txt", "x".repeat(lineBytes) & "needle\n")

      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      let before = memoryInUse()
      block:
        var searcher = newSearcher(defaultSearchOptions("needle"))
        check searchFile(
          searcher, fixture.path("long.txt"), "long.txt", hits, diagnostics
        ) == ssDone
      let after = memoryInUse()
      checkpoint "in use before " & $before & ", after " & $after
      check after - before < 4 * 1024 * 1024
      when sharesLongLineBuffers:
        check max(sharedBufferRooms()) > lineBytes
      block:
        var searcher = newSearcher(defaultSearchOptions("needle"))
        check searchFile(
          searcher, fixture.path("long.txt"), "long.txt", hits, diagnostics
        ) == ssDone
      check hits.len == 2
      check hits[1].textStart == lineBytes - maxTextHead
      check diagnostics.len == 0

  test "a line longer than a chunk leaves its buffer for the next file":
    # A read buffer that such a line grows stays within the size that is
    # shared. It is kept for the next file, which then reads into it without
    # growing a buffer again; its pages go back when the searcher is
    # destroyed.
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("long.txt", "x".repeat(150 * 1024) & "needle\n")
    discard fixture.file("long2.txt", "y".repeat(150 * 1024) & "needle\n")

    var searcher = newSearcher(defaultSearchOptions("needle"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    when sharesLongLineBuffers:
      let shared = sharedBufferRooms()
    check searchFile(searcher, fixture.path("long.txt"), "long.txt", hits, diagnostics) ==
      ssDone
    let room = searcher.keptBufferRoom.line
    check room in 150 * 1024 .. 5 * 64 * 1024
    when sharesLongLineBuffers:
      check sharedBufferRooms() == shared
    check searchFile(
      searcher, fixture.path("long2.txt"), "long2.txt", hits, diagnostics
    ) == ssDone
    check searcher.keptBufferRoom.line == room
    check hits.len == 2
    check diagnostics.len == 0

  # The pages go back from destructors, which refc does not run.
  when declared(memoryInUse) and defined(gcDestructors):
    test "a searcher gives back the pages of the buffers it keeps":
      # A read buffer that a line longer than a chunk grew is kept for the
      # next file. Freed with its searcher, it would keep its pages in the
      # thread's region; they go back when the searcher is destroyed.
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("long.txt", "x".repeat(150 * 1024) & "needle\n")

      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      var during: int
      block:
        var searcher = newSearcher(defaultSearchOptions("needle"))
        check searchFile(
          searcher, fixture.path("long.txt"), "long.txt", hits, diagnostics
        ) == ssDone
        check searcher.keptBufferRoom.line > 150 * 1024
        during = memoryInUse()
      let after = memoryInUse()
      checkpoint "in use with the searcher " & $during & ", after it " & $after
      check during - after >= 100 * 1024
      check hits.len == 1
      check diagnostics.len == 0

  test "a UTF-16 file of CJK text leaves its buffers for the next file":
    # A raw chunk of UTF-16 CJK text decodes to half as many bytes again,
    # and each chunk carries the tail of a line cut by its end. The first
    # file grows the buffers; the second must find them big enough.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "漢字".repeat(1000) & "\n"
    discard fixture.file("cjk.txt", utf16(line.repeat(40), littleEndian = true))

    var searcher = newSearcher(defaultSearchOptions("needle"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(searcher, fixture.path("cjk.txt"), "cjk.txt", hits, diagnostics) ==
      ssDone
    let room = searcher.keptBufferRoom
    check room.line > 0
    check room.carry > 0
    check searchFile(searcher, fixture.path("cjk.txt"), "cjk.txt", hits, diagnostics) ==
      ssDone
    check searcher.keptBufferRoom == room
    check hits.len == 0
    check diagnostics.len == 0

suite "encodings":
  test "a UTF-8 byte order mark is dropped":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("bom8.txt", "\xEF\xBB\xBFfoo\nbar\n")

    check rows(searchFixture(fixture, "bom8.txt", "^foo").hits) == @[(1, 0, "foo")]
    check rows(searchFixture(fixture, "bom8.txt", "bar").hits) == @[(2, 0, "bar")]

  test "UTF-16LE is decoded to UTF-8":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("le.txt", utf16("foo\nbar\n", littleEndian = true))

    check rows(searchFixture(fixture, "le.txt", "bar").hits) == @[(2, 0, "bar")]

  test "UTF-16BE is decoded to UTF-8":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("be.txt", utf16("foo\nbar\n", littleEndian = false))

    check rows(searchFixture(fixture, "be.txt", "bar").hits) == @[(2, 0, "bar")]

  test "UTF-16 columns count the decoded bytes":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("le-jp.txt", utf16("日foo\n", littleEndian = true))

    check rows(searchFixture(fixture, "le-jp.txt", "foo").hits) == @[(1, 3, "日foo")]

  test "a surrogate pair split by a chunk boundary is carried":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("emoji.txt", utf16("A😀B\n", littleEndian = true))

    # The first read ends inside the pair, and then inside a later unit.
    check rows(searchFixture(fixture, "emoji.txt", "B", chunkSize = 3).hits) ==
      @[(1, 5, "A😀B")]

  test "UTF-16 line numbers continue across chunks":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let text = "aa\nneedle\nbb\n😀x\nneedle\ncc\nd\n"
    discard fixture.file("lines8.txt", text)
    discard fixture.file("lines16le.txt", utf16(text, littleEndian = true))
    discard fixture.file("lines16be.txt", utf16(text, littleEndian = false))

    let expected = @[(2, 0, "needle"), (5, 0, "needle")]
    check rows(searchFixture(fixture, "lines8.txt", "needle", chunkSize = 5).hits) ==
      expected
    check rows(searchFixture(fixture, "lines16le.txt", "needle", chunkSize = 5).hits) ==
      expected
    check rows(searchFixture(fixture, "lines16be.txt", "needle", chunkSize = 5).hits) ==
      expected

  test "a second UTF-16 byte order mark is dropped":
    # Checked with rg 16.0.0: its decoder removes one more mark of the same
    # byte order, so the line starts with `hit`.
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("le2.txt", "\xFF\xFE" & utf16("hit\n", littleEndian = true))
    discard fixture.file("be2.txt", "\xFE\xFF" & utf16("hit\n", littleEndian = false))
    discard fixture.file("le3.txt", "\xFF\xFE\xFF\xFE" & utf16("hit\n", true))

    check rows(searchFixture(fixture, "le2.txt", "^hit").hits) == @[(1, 0, "hit")]
    check rows(searchFixture(fixture, "be2.txt", "^hit").hits) == @[(1, 0, "hit")]
    # Only one more is dropped; the third mark stays as U+FEFF.
    check rows(searchFixture(fixture, "le3.txt", "hit").hits) == @[
      (1, 3, "\u{FEFF}hit")
    ]

  test "a lone lead surrogate cut at the end of a UTF-16 file is one U+FFFD":
    # Checked with rg 16.0.0: a lead surrogate and the first byte of the next
    # unit at the end become a single replacement character.
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("tail.txt", "\xFF\xFEx\0\x00\xD8A")

    check rows(searchFixture(fixture, "tail.txt", "x").hits) == @[(1, 0, "x\u{FFFD}")]

  test "a UTF-16 NUL makes the chunk binary":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("nul16.txt", utf16("a\0b\n", littleEndian = true))

    check searchFixture(fixture, "nul16.txt", "a").hits.len == 0

suite "binary":
  test "a NUL in the first chunk suppresses the whole chunk":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("bin1.txt", "foo\nbar\0baz\n")

    let outcome = searchFixture(fixture, "bin1.txt", "foo", chunkSize = 16)
    check outcome.status == ssDone
    check outcome.hits.len == 0

  test "a NUL in a later chunk keeps the earlier hits":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("bin2.txt", "foo\nbar\nbas\0z\n")

    let outcome = searchFixture(fixture, "bin2.txt", "ba", chunkSize = 8)
    check outcome.status == ssDone
    check rows(outcome.hits) == @[(2, 0, "bar")]

  # The next three expectations are what rg 16 prints when it searches the
  # file in a directory.
  test "a file's chunk counts the carried tail in its 64 KiB":
    # rg's second read asks for 64 KiB less the tail carried from the
    # first, so its second chunk ends before offset 131072.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "hit" & "x".repeat(95) & "\n"
    discard fixture.file("carry.dat", line.repeat(1324)[0 ..< 131040] & "\0\n")

    let outcome = searchFixture(fixture, "carry.dat", "hit")
    check outcome.status == ssDone
    check outcome.hits.len == 1322

  test "a file's chunk after a byte order mark holds 64 KiB of text":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "hit" & "y".repeat(96) & "\n"
    discard
      fixture.file("bom.dat", "\xEF\xBB\xBF" & line.repeat(656)[0 ..< 65534] & "\0\n")

    let outcome = searchFixture(fixture, "bom.dat", "hit")
    check outcome.status == ssDone
    check outcome.hits.len == 0

  test "a newline in a file's first three bytes ends its first chunk":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("early.dat", "x\n" & "hit\n".repeat(100) & "\0\n")
    discard fixture.file("plain.dat", "x\n" & "hit\n".repeat(100))

    check rows(searchFixture(fixture, "early.dat", "x").hits) == @[(1, 0, "x")]
    let plain = searchFixture(fixture, "plain.dat", "hit")
    check plain.hits.len == 100
    check plain.hits[0].line == 2
    check plain.hits[^1].line == 101

  test "bufferSize ends a stream's first chunk early":
    # Each read of a stream is a chunk for the NUL rule, so a hit before the
    # first read's end stands when a later chunk holds the NUL.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let input = fixture.file(
      "late.dat", "hit\n" & ("x".repeat(99) & "\n").repeat(90) & "\0\nhit\n"
    )
    for (bufferSize, expected) in [(0, 0), (8192, 1)]:
      var file = open(input)
      defer:
        file.close()
      var searcher = newSearcher(defaultSearchOptions("hit"))
      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      check searchStream(
        searcher, file, "<stdin>", hits, diagnostics, bufferSize = bufferSize
      ) == ssDone
      check searcher.binaryStopped
      check searcher.binaryOffset == 9004
      check hits.len == expected
      check diagnostics.len == 0

  test "a stop at a NUL chunk is reported with its offset":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("late.txt", "foo\nbar\nbas\0z\n")
    discard fixture.file("text.txt", "foo\n")

    var searcher = newSearcher(defaultSearchOptions("ba"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    let previousChunkSize = testChunkSize
    testChunkSize = 8
    defer:
      testChunkSize = previousChunkSize
    check searchFile(searcher, fixture.path("late.txt"), "late.txt", hits, diagnostics) ==
      ssDone
    check searcher.binaryStopped
    check not searcher.binary
    check searcher.binaryOffset == 11
    check searcher.hitsProduced == 1
    check rows(hits) == @[(2, 0, "bar")]

    check searchFile(searcher, fixture.path("text.txt"), "text.txt", hits, diagnostics) ==
      ssDone
    check not searcher.binaryStopped
    check searcher.binaryOffset == -1

  test "allowBinary searches the NUL chunk and reports it":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("bin3.txt", "aaa\0hhhit\n")

    var searcher = newSearcher(defaultSearchOptions("hit"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(
      searcher,
      fixture.path("bin3.txt"),
      "bin3.txt",
      hits,
      diagnostics,
      allowBinary = true,
    ) == ssDone
    # As rg reads a file in chunks, the NUL ends a line.
    check searcher.binary
    check searcher.binaryOffset == 3
    check searcher.hitsProduced == 1
    check rows(hits) == @[(2, 2, "hhhit")]

  test "keepNul leaves a NUL in its line unless the file has a byte order mark":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("bin3.txt", "aaa\0hhhit\n")
    discard fixture.file("bom.txt", "\xEF\xBB\xBFaaa\0hhhit\n")

    var searcher = newSearcher(defaultSearchOptions("hit"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(
      searcher,
      fixture.path("bin3.txt"),
      "bin3.txt",
      hits,
      diagnostics,
      allowBinary = true,
      keepNul = true,
    ) == ssDone
    check searcher.binary
    check searcher.binaryOffset == 3
    check searcher.hitNulOffset == 3
    check rows(hits) == @[(1, 6, "aaa\0hhhit")]

    hits.setLen(0)
    check searchFile(
      searcher,
      fixture.path("bom.txt"),
      "bom.txt",
      hits,
      diagnostics,
      allowBinary = true,
      keepNul = true,
    ) == ssDone
    check searcher.binary
    check searcher.binaryOffset == 3
    check searcher.hitNulOffset == -1
    check rows(hits) == @[(2, 2, "hhhit")]

suite "match end":
  test "a hit holds where its first match ends":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("end.txt", "ab needle cd needle\n")

    let hit = searchFixture(fixture, "end.txt", "needle").hits[0]
    check hit.column == 3
    check hit.matchEnd == 9

  test "an empty match ends where it starts":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("empty.txt", "abc\n")

    let hit = searchFixture(fixture, "empty.txt", "x*").hits[0]
    check hit.column == 0
    check hit.matchEnd == 0

  test "a match past a cut keeps its end in the line":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("far.txt", "x".repeat(600) & "needle\n")

    let hit = searchFixture(fixture, "far.txt", "needle", maxLineBytes = 20).hits[0]
    check hit.column == 600
    check hit.matchEnd == 606
    check hit.lineBytes == 606

  test "a match ends before the line's \\r under crlf":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("crlf.txt", "a needle\r\n")

    let hit = searchFixture(fixture, "crlf.txt", "needle\\s*$", crlf = true).hits[0]
    check hit.column == 2
    check hit.matchEnd == 8
    check hit.lineBytes == 8
    check hit.text == "a needle"

suite "text cut":
  test "a match past the cap keeps context before it":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "x".repeat(600) & "needle" & "y".repeat(600)
    discard fixture.file("cut.txt", line & "\n")

    let outcome = searchFixture(fixture, "cut.txt", "needle")
    check outcome.hits.len == 1
    let hit = outcome.hits[0]
    check hit.column == 600
    check hit.textStart == 600 - maxTextHead
    check hit.text.len == defaultMaxLineBytes
    check hit.text.find("needle") == maxTextHead
    check hit.lineBytes == line.len
    check hit.textStart + hit.text.len < hit.lineBytes
    check hit.truncated

  test "a match before the cap keeps the head":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "needle" & "y".repeat(600)
    discard fixture.file("head.txt", line & "\n")

    let hit = searchFixture(fixture, "head.txt", "needle").hits[0]
    check hit.column == 0
    check hit.textStart == 0
    check hit.text.len == defaultMaxLineBytes
    check hit.text.startsWith("needle")
    check hit.lineBytes == line.len
    check hit.truncated

  test "a short line is not cut":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("short.txt", "needle here\n")

    let hit = searchFixture(fixture, "short.txt", "needle").hits[0]
    check hit.text == "needle here"
    check hit.textStart == 0
    check hit.lineBytes == hit.text.len
    check not hit.truncated

  test "the cap comes from the options":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("cap.txt", "a".repeat(100) & "\n")

    let hit = searchFixture(fixture, "cap.txt", "a", maxLineBytes = 20).hits[0]
    check hit.text.len == 20
    check hit.textStart == 0
    check hit.truncated

  test "a cut falls on a UTF-8 character boundary":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("utf8-head.txt", "あ".repeat(10) & "\n")

    let hit = searchFixture(fixture, "utf8-head.txt", "あ", maxLineBytes = 4).hits[0]
    check hit.text == "あ"
    check hit.text.len == 3
    check hit.truncated

  test "a window around a match starts on a boundary":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "あ".repeat(200) & "needle"
    discard fixture.file("utf8-window.txt", line & "\n")

    let hit = searchFixture(fixture, "utf8-window.txt", "needle").hits[0]
    check hit.column == 600
    check hit.textStart == 474
    check hit.text.len == 132
    check hit.text.endsWith("needle")
    check validateUtf8(hit.text) == -1
    # The window reaches the line's end, so only its start is left out.
    check hit.textStart + hit.text.len == hit.lineBytes
    check hit.truncated

  test "a match on the character at the cap stays in the text":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "a".repeat(511) & "あ" & "b".repeat(10)
    discard fixture.file("straddle.txt", line & "\n")

    let hit = searchFixture(fixture, "straddle.txt", "あ").hits[0]
    check hit.column == 511
    check hit.column - hit.textStart < hit.text.len
    check hit.text.find("あ") == hit.column - hit.textStart
    check hit.truncated

  test "a window keeps room for the match's first character":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "x".repeat(600) & "日本" & "y".repeat(10)
    discard fixture.file("window-cap.txt", line & "\n")

    let hit =
      searchFixture(fixture, "window-cap.txt", "日本", maxLineBytes = 128).hits[0]
    check hit.column == 600
    check hit.text.len <= 128
    check hit.column - hit.textStart < hit.text.len
    check hit.text.find("日") == hit.column - hit.textStart
    check hit.truncated

suite "limits":
  test "maxHits stops the file":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("many.txt", "a\na\na\n")

    let cut = searchFixture(fixture, "many.txt", "a", maxHits = 2)
    check cut.status == ssCut
    check cut.hits.len == 2

    let all = searchFixture(fixture, "many.txt", "a", maxHits = 5)
    check all.status == ssDone
    check all.hits.len == 3

  test "a file with exactly maxHits hits is not cut":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("many.txt", "a\na\na\nb\n")

    let exact = searchFixture(fixture, "many.txt", "a", maxHits = 3)
    check exact.status == ssDone
    check exact.hits.len == 3

  test "maxHits cuts on a match chunks after the limit":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # With 4-byte chunks the first chunk holds both hits on lines 1 and 2,
    # the next two hold no match, and the last holds the match on line 7.
    discard fixture.file("late.txt", "a\na\nb\nb\nb\nb\na\n")
    discard fixture.file("none.txt", "a\na\nb\nb\nb\nb\n")

    let cut = searchFixture(fixture, "late.txt", "a", maxHits = 2, chunkSize = 4)
    check cut.status == ssCut
    check cut.hits.mapIt(it.line) == @[1, 2]

    let exact = searchFixture(fixture, "none.txt", "a", maxHits = 2, chunkSize = 4)
    check exact.status == ssDone
    check exact.hits.mapIt(it.line) == @[1, 2]

    let all = searchFixture(fixture, "late.txt", "a", maxHits = 3, chunkSize = 4)
    check all.status == ssDone
    check all.hits.mapIt(it.line) == @[1, 2, 7]

  test "maxHits counts only the hits of this call":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("two.txt", "a\na\n")
    var searcher = newSearcher(defaultSearchOptions("a"))
    var hits = @[LineHit(line: 9, column: 0, text: "earlier")]
    var diagnostics: seq[Diagnostic]

    check searchFile(
      searcher, fixture.path("two.txt"), "two.txt", hits, diagnostics, maxHits = 1
    ) == ssCut
    check hits.len == 2
    check hits[0].text == "earlier"
    check searcher.hitsProduced == 1

  test "a flush goes out early once the text reaches its limit":
    let fixture = newFixture()
    defer:
      fixture.remove()
    # Ten bytes of text a hit: 35 bytes are reached by the fourth.
    discard fixture.file("many.txt", repeat("hit 567890\n", 10))

    check flushSizes(fixture.path("many.txt"), 100, 35).sizes == @[4, 4]
    check flushSizes(fixture.path("many.txt"), 100, 35).remaining == 2
    check flushSizes(fixture.path("many.txt"), 3, 35).sizes == @[3, 3, 3]
    check flushSizes(fixture.path("many.txt"), 0, 35).sizes == @[4, 4]
    check flushSizes(fixture.path("many.txt"), 100).sizes.len == 0

  test "a flush callback takes the hits while the file is searched":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("many.txt", "hit\n".repeat(600))

    let outcome = flushSizes(fixture.path("many.txt"), 100)
    check outcome.total == 600
    check outcome.hitsProduced == 600
    check outcome.sizes.len == 6
    check outcome.sizes == @[100, 100, 100, 100, 100, 100]
    check outcome.remaining == 0

  test "the step limit is a diagnostic and the search carries on":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("evil.txt", "foo\n" & "a".repeat(40) & "b\n")
    discard fixture.file("ok.txt", "foo\n")

    var searcher = newSearcher(SearchOptions(pattern: "foo|(a+)+$"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(searcher, fixture.path("evil.txt"), "evil.txt", hits, diagnostics) ==
      ssDone
    check hits.len == 1
    check diagnostics.len == 1
    check diagnostics[0].contains("step limit")
    check diagnostics[0].contains("evil.txt")

    check searchFile(searcher, fixture.path("ok.txt"), "ok.txt", hits, diagnostics) ==
      ssDone
    check hits.len == 2

  test "a line over the read limit is a diagnostic and the rest is skipped":
    const limit = 16 * 1024 * 1024
    let fixture = newFixture()
    defer:
      fixture.remove()
    # The first line is found; the oversized line and the lines after it are
    # not searched, and the file is not searched in pieces.
    discard
      fixture.file("huge.txt", "needle\n" & "a".repeat(limit) & "needle\nneedle\n")
    discard fixture.file("next.txt", "needle\n")

    let huge = searchFixture(fixture, "huge.txt", "needle")
    check huge.status == ssDone
    check rows(huge.hits) == @[(1, 0, "needle")]
    check huge.diagnostics.len == 1
    if huge.diagnostics.len == 1:
      check "line too long" in huge.diagnostics[0]
      check "huge.txt" in huge.diagnostics[0]

    let next = searchFixture(fixture, "next.txt", "needle")
    check rows(next.hits) == @[(1, 0, "needle")]
    check next.diagnostics.len == 0

  test "a line of exactly the read limit is searched whole":
    const limit = 16 * 1024 * 1024
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "a".repeat(limit - "needle".len) & "needle"
    discard fixture.file("edge.txt", line & "\n")

    let outcome = searchFixture(fixture, "edge.txt", "needle")
    check outcome.status == ssDone
    check outcome.diagnostics.len == 0
    check outcome.hits.len == 1
    if outcome.hits.len == 1:
      check outcome.hits[0].line == 1
      check outcome.hits[0].column == limit - "needle".len

  test "a UTF-16 line near the limit keeps the lines after it":
    const limit = 16 * 1024 * 1024
    let fixture = newFixture()
    defer:
      fixture.remove()
    # U+3042 takes two bytes in UTF-16 and three in UTF-8, so the decoded
    # buffer outgrows the limit while the line itself stays under it.
    let line = "あ".repeat(limit div 3 - 1)
    discard
      fixture.file("near.txt", utf16(line & "\nneedle\nneedle\n", littleEndian = true))

    let outcome = searchFixture(fixture, "near.txt", "needle")
    check outcome.status == ssDone
    check outcome.diagnostics.len == 0
    check rows(outcome.hits) == @[(2, 0, "needle"), (3, 0, "needle")]

  test "a UTF-16 line near the limit when the file goes on":
    const limit = 16 * 1024 * 1024
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "あ".repeat(limit div 3 - 1)
    discard fixture.file(
      "near.txt",
      utf16(line & "\nneedle\n" & "pad\n".repeat(100_000), littleEndian = true),
    )

    let outcome = searchFixture(fixture, "near.txt", "needle")
    check outcome.status == ssDone
    check outcome.diagnostics.len == 0
    check rows(outcome.hits) == @[(2, 0, "needle")]

  test "a line of exactly the read limit with a CRLF end is searched whole":
    const limit = 16 * 1024 * 1024
    let fixture = newFixture()
    defer:
      fixture.remove()
    let line = "a".repeat(limit - "needle".len) & "needle"
    discard fixture.file("crlf.txt", line & "\r\nneedle\r\n")

    let outcome = searchFixture(fixture, "crlf.txt", "needle", crlf = true)
    check outcome.status == ssDone
    check outcome.diagnostics.len == 0
    check outcome.hits.len == 2
    if outcome.hits.len == 2:
      check outcome.hits[0].line == 1
      check outcome.hits[0].column == limit - "needle".len
      check outcome.hits[1].line == 2
      check outcome.hits[1].column == 0

suite "stop and errors":
  test "a raised stop flag ends the file at once":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("one.txt", "a\n")
    var flag: Atomic[bool]
    flag.store(true)

    let outcome = searchFixture(fixture, "one.txt", "a", stop = addr flag)
    check outcome.status == ssStopped
    check outcome.hits.len == 0

  test "an unreadable file is a diagnostic":
    let fixture = newFixture()
    defer:
      fixture.remove()

    let outcome = searchFixture(fixture, "missing.txt", "a")
    check outcome.status == ssDone
    check outcome.hits.len == 0
    check outcome.diagnostics.len == 1
    check outcome.diagnostics[0].startsWith("unable to read")

  test "an uninitialized searcher raises ValueError":
    var searcher: Searcher
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    expect ValueError:
      discard searchFile(searcher, "unused.txt", "unused.txt", hits, diagnostics)
    check hits.len == 0
    check diagnostics.len == 0

  test "a flush that searches again with the same searcher raises ValueError":
    # A second search would reset the first one's hit count and limit.
    let fixture = newFixture()
    defer:
      fixture.remove()
    let path = fixture.file("three.txt", "hit\nhit\nhit\n")
    var searcher = newSearcher(defaultSearchOptions("hit"))
    let flush: HitFlusher = proc(
        batch: var seq[LineHit], diagnostics: var seq[Diagnostic]
    ): bool {.closure, gcsafe.} =
      var inner: seq[LineHit]
      var innerDiagnostics: seq[Diagnostic]
      {.cast(gcsafe).}:
        discard searchFile(searcher, path, "three.txt", inner, innerDiagnostics)
      true
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    expect ValueError:
      discard searchFile(
        searcher, path, "three.txt", hits, diagnostics, flush = flush, flushAt = 1
      )
    # The searcher is free again once the raise has left the search.
    hits.setLen(0)
    check searchFile(searcher, path, "three.txt", hits, diagnostics, maxHits = 2) ==
      ssCut
    check hits.len == 2

  test "a symlink is not followed when the walk asks not to":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.file("target.txt", "hit\n")
    var created = false
    try:
      discard fixture.symlink("link.txt", "target.txt")
      created = true
    except OSError:
      discard

    if created:
      var searcher = newSearcher(defaultSearchOptions("hit"))
      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      check searchFile(
        searcher,
        fixture.path("link.txt"),
        "link.txt",
        hits,
        diagnostics,
        followSymlinks = false,
      ) == ssDone
      check hits.len == 0
      check diagnostics.len == 1
      check diagnostics[0].startsWith("unable to read")

      diagnostics.setLen(0)
      check searchFile(
        searcher, fixture.path("link.txt"), "link.txt", hits, diagnostics
      ) == ssDone
      check hits.len == 1
      check diagnostics.len == 0

  test "a directory is refused when links are disabled":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.dir("d")

    var searcher = newSearcher(defaultSearchOptions("hit"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(
      searcher, fixture.path("d"), "d", hits, diagnostics, followSymlinks = false
    ) == ssDone
    check hits.len == 0
    check diagnostics.len == 1
    check diagnostics[0].startsWith("unable to read")

  test "a directory is refused when links are followed":
    let fixture = newFixture()
    defer:
      fixture.remove()
    discard fixture.dir("d")

    var searcher = newSearcher(defaultSearchOptions("hit"))
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    check searchFile(searcher, fixture.path("d"), "d", hits, diagnostics) == ssDone
    check hits.len == 0
    check diagnostics.len == 1
    check diagnostics[0].startsWith("unable to read 'd': ")
    check diagnostics[0].message.len > "unable to read 'd': ".len

  when defined(posix):
    test "a FIFO is refused instead of waited for when links are followed":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.fifo("pipe")

      var searcher = newSearcher(defaultSearchOptions("hit"))
      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      check searchFile(searcher, fixture.path("pipe"), "pipe", hits, diagnostics) ==
        ssDone
      check hits.len == 0
      check diagnostics == @["unable to read 'pipe': it is not a regular file"]

    test "a FIFO is refused instead of waited for when links are disabled":
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.fifo("pipe")

      var searcher = newSearcher(defaultSearchOptions("hit"))
      var hits: seq[LineHit]
      var diagnostics: seq[Diagnostic]
      check searchFile(
        searcher,
        fixture.path("pipe"),
        "pipe",
        hits,
        diagnostics,
        followSymlinks = false,
      ) == ssDone
      check hits.len == 0
      check diagnostics.len == 1
      check diagnostics[0].startsWith("unable to read")

    test "a path that climbs out of the root is refused":
      let fixture = newFixture()
      defer:
        fixture.remove()
      let escapePath =
        fixture.root / ".." /
        ("shirabe-escape-" & extractFilename(fixture.root) & ".txt")
      writeFile(escapePath, "hit\n")
      defer:
        removeFile(escapePath)
      discard fixture.file("inside.txt", "hit\n")

      let outcome = searchBelowRoot(
        fixture.root, "inside.txt", escapePath, ".." / extractFilename(escapePath)
      )
      check outcome.walkStatus == wsDone
      check outcome.controlHits == 1
      check outcome.escapeStatus == ssDone
      check outcome.hits == 0
      check outcome.diagnostics.len == 1
      check outcome.diagnostics[0].startsWith("unable to read")

  test "a path with a NUL byte is refused instead of truncated":
    let fixture = newFixture()
    defer:
      fixture.remove()
    let escapeName = "shirabe-nul-" & extractFilename(fixture.root) & ".txt"
    let escapePath = parentDir(fixture.root) / escapeName
    writeFile(escapePath, "hit\n")
    defer:
      removeFile(escapePath)
    discard fixture.file("inside.txt", "hit\n")

    let outcome =
      searchNulBelow(fixture.root, "inside.txt", ".." & '\0' & DirSep & escapeName)
    check outcome.walkStatus == wsDone
    check outcome.status == ssDone
    check outcome.hits == 0
    check outcome.diagnostics.len == 1
    check "NUL byte" in outcome.diagnostics[0]

  test "a read refused for O_NONBLOCK clears it and is made again":
    when defined(posix) and defined(shirabeTestHooks):
      # The file system is taken for one that ignores the flag, so the file
      # keeps it, and then honors it: the first read is refused. Every
      # later read, of this chunk and the next ones, must go through.
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("lines.txt", "hit 1\nmiss\nhit 3\nmiss\nhit 5\n")
      testNonblockIgnored = 1
      testHonorNonblock = true
      testRefusedReads = 0
      defer:
        testNonblockIgnored = 0
        testHonorNonblock = false
      let outcome = searchFixture(fixture, "lines.txt", "hit", chunkSize = 8)
      check outcome.status == ssDone
      check outcome.diagnostics.len == 0
      check outcome.hits.mapIt(it.line) == @[1, 3, 5]
      check testRefusedReads == 1
    else:
      skip()

  test "a file read to its size is not read again for its end":
    when defined(posix) and defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("lines.txt", "hit 1\nmiss\nhit 3\n")
      # With reads of 8, the first read (8 + 3) takes all of `one.txt`, and
      # the fourth read of `two.txt` ends at its size: the next read is
      # asked for at the size and must not be made.
      discard fixture.file("one.txt", "hit 1\nmiss\n")
      discard fixture.file("two.txt", "hit 1\nmiss\nhit 3\nmiss\nh")
      discard fixture.file("empty.txt", "")
      testNonblockIgnored = 1
      defer:
        testNonblockIgnored = 0
      for (rel, chunkSize, lines) in [
        ("lines.txt", 0, @[1, 3]),
        ("lines.txt", 4, @[1, 3]),
        ("one.txt", 8, @[1]),
        ("two.txt", 4, @[1, 3]),
        ("empty.txt", 0, newSeq[int]()),
      ]:
        testFileReads = 0
        testEmptyReads = 0
        let outcome = searchFixture(fixture, rel, "hit", chunkSize = chunkSize)
        check outcome.status == ssDone
        check outcome.diagnostics.len == 0
        check outcome.hits.mapIt(it.line) == lines
        check testEmptyReads == 0
        if rel == "empty.txt":
          check testFileReads == 0
    else:
      skip()

  test "a file is read to its end when its size is not trusted or is off":
    when defined(posix) and defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("lines.txt", "hit 1\nmiss\nhit 3\n")
      defer:
        testNonblockIgnored = 0
        testSizeShift = 0
      # Not trusted, as for a /proc file whose size is 0; grown after the
      # open, past the size a read asks beyond; shrunk below it.
      for (ignored, shift) in [(-1, 0), (1, -3), (1, -16), (1, 5)]:
        testNonblockIgnored = ignored
        testSizeShift = shift
        for chunkSize in [0, 4]:
          testEmptyReads = 0
          let outcome =
            searchFixture(fixture, "lines.txt", "hit", chunkSize = chunkSize)
          check outcome.status == ssDone
          check outcome.diagnostics.len == 0
          check outcome.hits.mapIt(it.line) == @[1, 3]
          check testEmptyReads == 1
    else:
      skip()

  test "O_NONBLOCK is cleared at open on a file system not known to ignore it":
    when defined(posix) and defined(shirabeTestHooks):
      let fixture = newFixture()
      defer:
        fixture.remove()
      discard fixture.file("lines.txt", "hit 1\nmiss\nhit 3\n")
      testNonblockIgnored = -1
      testHonorNonblock = true
      testRefusedReads = 0
      defer:
        testNonblockIgnored = 0
        testHonorNonblock = false
      let outcome = searchFixture(fixture, "lines.txt", "hit")
      check outcome.status == ssDone
      check outcome.diagnostics.len == 0
      check outcome.hits.mapIt(it.line) == @[1, 3]
      check testRefusedReads == 0
    else:
      skip()

  test "a device's file system is asked once for its files in a row":
    when defined(posix) and defined(shirabeTestHooks):
      # The devices are made up: the file stays on one file system.
      let fixture = newFixture()
      defer:
        fixture.remove()
      let path = fixture.file("lines.txt", "hit 1\nmiss\nhit 3\n")
      testNonblockAsks = 0
      defer:
        testNonblockDev = 0
      var searcher = newSearcher(defaultSearchOptions("hit"))
      var asks: seq[int]
      for dev in [1, 1, 2, 2, 1, 1]:
        if asks.len == 5:
          # A new searcher, as for a new run, asks again.
          searcher = newSearcher(defaultSearchOptions("hit"))
        testNonblockDev = dev
        var hits: seq[LineHit]
        var diagnostics: seq[Diagnostic]
        check searchFile(searcher, path, "lines.txt", hits, diagnostics) == ssDone
        check diagnostics.len == 0
        check hits.mapIt(it.line) == @[1, 3]
        asks.add testNonblockAsks
      check asks == @[1, 1, 2, 2, 3, 4]
    else:
      skip()

  test "a file keeps O_NONBLOCK on tmpfs or APFS, not on procfs":
    when (defined(linux) or defined(macosx)) and defined(shirabeTestHooks):
      # Reads are refused while the flag is set, so a file that kept it has
      # its first read refused, once.
      testHonorNonblock = true
      defer:
        testHonorNonblock = false
      template refusedReads(fixture: Fixture, rel, pattern: string): int =
        testRefusedReads = 0
        let outcome = searchFixture(fixture, rel, pattern)
        check outcome.status == ssDone
        check outcome.diagnostics.len == 0
        check outcome.hits.len == 1
        testRefusedReads

      # /dev/shm is a tmpfs; the temporary directory of macOS is on APFS.
      let fixture = newFixture(dir = when defined(linux): "/dev/shm" else: "")
      defer:
        fixture.remove()
      discard fixture.file("lines.txt", "hit\n")
      check refusedReads(fixture, "lines.txt", "hit") == 1
      when defined(linux):
        check refusedReads(Fixture(root: "/proc/self"), "status", "Name:") == 0
    else:
      skip()

when defined(posix):
  import std/[monotimes, posix, times]

  type PipeWrite = object
    fd: cint
    pieces: seq[string]
    pause: int ## Milliseconds to wait before each piece
    closeAfter: int ## Milliseconds to wait after the last piece

  proc writePieces(job: PipeWrite) {.thread.} =
    for piece in job.pieces:
      sleep(job.pause)
      if piece.len > 0:
        doAssert write(job.fd, unsafeAddr piece[0], piece.len) == piece.len
    sleep(job.closeAfter)
    doAssert close(job.fd) == 0

  proc searchPipe(
      pieces: seq[string],
      pause: int,
      closeAfter = 0,
      stopAtFirst = false,
      bufferSize = 0,
  ): tuple[status: SearchStatus, hits: seq[LineHit], bom: bool, elapsed: Duration] =
    ## Searches a pipe for "hit" while a thread writes `pieces` into it,
    ## `pause` milliseconds apart, and closes it `closeAfter` milliseconds
    ## later. With `stopAtFirst` the flush stops the search at its first hit.
    var fds: array[2, cint]
    doAssert pipe(fds) == 0
    var reader: File
    doAssert open(reader, FileHandle(fds[0]), fmRead)
    defer:
      reader.close()
    var writer: Thread[PipeWrite]
    createThread(
      writer,
      writePieces,
      PipeWrite(fd: fds[1], pieces: pieces, pause: pause, closeAfter: closeAfter),
    )
    var searcher = newSearcher(defaultSearchOptions("hit"))
    var found: seq[LineHit]
    let flush: HitFlusher = proc(
        batch: var seq[LineHit], diagnostics: var seq[Diagnostic]
    ): bool {.closure, gcsafe.} =
      found.add batch
      batch.setLen(0)
      not stopAtFirst
    var hits: seq[LineHit]
    var diagnostics: seq[Diagnostic]
    let start = getMonoTime()
    result.status = searchStream(
      searcher,
      reader,
      "<stdin>",
      hits,
      diagnostics,
      flush = flush,
      flushAt = 1,
      bufferSize = bufferSize,
    )
    result.elapsed = getMonoTime() - start
    found.add hits
    result.hits = found
    result.bom = searcher.bom
    joinThread(writer)

  suite "streams":
    test "a line from a pipe is searched before the pipe ends":
      # rg prints it at once; a read that waits for a full chunk would wait
      # for the writer to close the pipe.
      let res =
        searchPipe(@["x\nhit\nmore"], pause = 0, closeAfter = 2000, stopAtFirst = true)
      check res.status == ssStopped
      check res.elapsed < initDuration(milliseconds = 1000)
      check res.hits.len == 1
      check res.hits[0].line == 2
      check res.hits[0].text == "hit"

    test "a UTF-16 line that fills the buffer is searched before more comes":
      # The 8 KiB buffer comes back full, so the first read would go on to
      # 64 KiB; the buffer's lines are searched before that read waits.
      var data = "\xFF\xFE"
      for c in "hit\n":
        data.add c
        data.add '\0'
      while data.len < 8192:
        data.add "a\0"
      let res = searchPipe(
        @[data], pause = 0, closeAfter = 2000, stopAtFirst = true, bufferSize = 8192
      )
      check res.status == ssStopped
      check res.elapsed < initDuration(milliseconds = 1000)
      check res.hits.len == 1
      check res.hits[0].text == "hit"

    test "a line cut across reads is searched whole":
      let res = searchPipe(@["h", "it", "\nhit"], pause = 50)
      check res.status == ssDone
      check res.hits.len == 2
      check res.hits[0].text == "hit"
      check res.hits[1].line == 2

    test "a newline several reads into a line ends the line there":
      # The line spans three reads and its newline is the first byte of the
      # third. A read that missed it would wait for the pipe to close before
      # the line is searched.
      let res = searchPipe(
        @["hit-x", "yz", "\nmore"], pause = 50, closeAfter = 2000, stopAtFirst = true
      )
      check res.status == ssStopped
      check res.elapsed < initDuration(milliseconds = 1000)
      check res.hits.len == 1
      check res.hits[0].line == 1
      check res.hits[0].text == "hit-xyz"

    test "a stream line grows the read past its first chunk":
      when defined(shirabeTestHooks):
        # With a four-byte buffer, the first read hands on the three bytes of
        # the byte order mark check and the next asks for the one byte left.
        # The full buffer leaves the line open, so it grows to 12 and the
        # next read asks for the 8 bytes left instead of four again.
        let previous = testChunkSize
        testChunkSize = 4
        testReadCount = 0
        testRecordReads = true
        defer:
          testChunkSize = previous
          testRecordReads = false
        let res = searchPipe(@["xxxx", "xxxx", "hit\n"], pause = 0)
        check res.status == ssDone
        check res.hits.len == 1
        check res.hits[0].text == "xxxxxxxxhit"
        check testReadCount >= 3
        check testReadSizes[0] == 4
        check testReadSizes[1] == 1
        check testReadSizes[2] == 8
      else:
        skip()

    test "a byte order mark cut across reads is still found":
      var res = searchPipe(@["\xEF", "\xBB", "\xBFhit\n"], pause = 50)
      check res.bom
      check res.hits.len == 1
      check res.hits[0].text == "hit"
      res = searchPipe(@["\xFF", "\xFEh\0i\0t\0\n\0"], pause = 50)
      check res.bom
      check res.hits.len == 1
      check res.hits[0].text == "hit"

    test "a stream shorter than a byte order mark":
      let res = searchPipe(@["hi", "t"], pause = 50)
      check not res.bom
      check res.hits.len == 1
      check res.hits[0].text == "hit"
