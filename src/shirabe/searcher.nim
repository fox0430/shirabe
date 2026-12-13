## Searches one file in chunks and reports its matching lines.
##
## A `Searcher` owns a compiled matcher and its scratch context, so like the
## matcher it belongs to the thread that made it: a worker builds its own.
##
## Files are read in chunks rather than mapped. A map would turn a file that
## is truncated during the search into a SIGBUS, which takes the whole process
## down, and reading in chunks keeps the memory a search holds bounded. The
## buffer grows while a line does not fit, so a minified line is still
## handed to the matcher in one piece, up to 16 MiB. A longer line is a
## diagnostic and the rest of the file is skipped.
##
## Only complete lines go to the matcher: the tail after the last newline is
## carried to the next read. If the matcher's step limit trips, the file is
## reported as a diagnostic and the search moves on to the next file.

import std/[atomics, options, os, strutils]
import ./[diagnostic, matcher, utf16, walk]

when defined(windows):
  import std/winlean
  import ./ignore/readlimit
else:
  import std/posix
  import ./beneath

export
  matcher.CaseMode, matcher.SearchOptions, matcher.PatternError,
  matcher.defaultSearchOptions, matcher.defaultMaxLineBytes, WalkSignal,
  diagnostic.Diagnostic, diagnostic.DiagnosticKind, diagnostic.`$`

const
  defaultChunkSize* = 64 * 1024 ## Bytes read at a time before a line is split.

  maxTextHead* = 128
    ## Bytes of context kept before a match when the line is cut around it.

  maxLineReadBytes = 16 * 1024 * 1024
    ## Most bytes held of a line's content, without its terminator or the
    ## `\r` of a `crlf` line end. A longer line is a diagnostic and the rest
    ## of the file is skipped; the line is never searched in pieces.

  transcodeBufferSize = 8 * 1024
    ## Raw bytes a UTF-16 stream reads at a time, as rg's transcoder does.
  tinyTranscodeSize = 7
    ## Room the transcoder decodes into when a read has less than four bytes.
  unboundedRoom = high(int) div 2 ## Room for a decode that is not limited

  keptBufferBytes = 5 * defaultChunkSize
    ## Most room a `Searcher` keeps in each of its buffers for the next file;
    ## under ORC or ARC their pages are given back when it is destroyed (see
    ## `ReadBuffers`).
    ## A buffer grown past it by a long line goes, at the end of the file, to
    ## the buffers the searchers share, where it waits for the next long line
    ## on any thread. There are at most four, kept until the process exits,
    ## their pages given back to the system each time the last `Searcher` is
    ## destroyed. One left out is freed with its pages given back, as is
    ## every such buffer where they are not shared (`-d:useMalloc`, refc,
    ## Nim before 2.2.12).
    ## Without a long line a raw file's read buffer holds a chunk and three
    ## bytes. A UTF-16 file's chunk decodes to at most one and a half chunks
    ## and a few bytes, which is also the most its carried tail holds, so its
    ## read buffer holds at most three chunks and a few bytes. A buffer grows
    ## to the larger of what it needs and half its room again, and only while
    ## its room is short of what it needs, so neither buffer's room passes
    ## four and a half chunks and a few bytes. Five chunks keeps both out of
    ## the shared buffers.

when defined(shirabeTestHooks):
  var testChunkSize* = defaultChunkSize
    ## Test hook: shorten the reads so chunk boundaries land where a test
    ## wants. Zero or a negative value means `defaultChunkSize`.
  var testReadSizes*: array[64, int]
    ## Test hook: the sizes a search asked for, in order, while
    ## `testRecordReads` is true. A raw file's first entry stands for rg's
    ## first two reads, and the read made for it asks for three bytes more.
  var testReadCount* = 0 ## Test hook: how many entries of `testReadSizes` are set.
  var testRecordReads* = false
    ## Test hook: records the read sizes while a test asks for it.
  var testHonorNonblock* = false
    ## Test hook: a file's read is refused with EAGAIN while its descriptor
    ## has O_NONBLOCK, as on a file system that honors the flag.
  var testRefusedReads* = 0 ## Test hook: how many reads `testHonorNonblock` refused.
  var testNonblockIgnored* = 0
    ## Test hook: 1 takes every file system for one known to ignore
    ## O_NONBLOCK on reads, -1 for one that is not; 0 asks the file system.
  var testNonblockAsks* = 0
    ## Test hook: how many times a file system was asked whether it ignores
    ## O_NONBLOCK on reads.
  var testNonblockDev* = 0
    ## Test hook: when not 0, taken as the device of every file opened.
  var testFileReads* = 0 ## Test hook: how many reads of a file were made.
  var testEmptyReads* = 0
    ## Test hook: how many reads of a file were made and returned nothing.
  var testSizeShift* = 0
    ## Test hook: added to a file's size when its file system is trusted
    ## with it, to stand for a file that grew or shrank after it was opened.

# Under `-d:useMalloc` a freed buffer goes back to malloc, which any thread
# can use again and which returns a large one to the system, so the buffers
# are not shared there. Nor are they where each thread has its own heap
# (refc, markAndSweep), nor before Nim 2.2.12, whose allocator frees a chunk
# into the region of the thread that allocated it even after that thread has
# exited; 2.2.12 keeps a handle for that region that outlives the thread.
const sharesBuffers =
  not defined(useMalloc) and defined(gcDestructors) and
  (NimMajor, NimMinor, NimPatch) >= (2, 2, 12)

when defined(shirabeTestHooks):
  const sharesLongLineBuffers* = sharesBuffers
    ## Test hook: whether the buffers long lines grew are shared.

when sharesBuffers:
  import std/locks

  const sharedBufferCount = 4
    ## Most buffers past `keptBufferBytes` that the searchers keep between them.

  var
    sharedBuffersLock: Lock
    sharedBuffers: array[sharedBufferCount, string]
      ## Buffers a long line grew, kept for the next long line on any thread.
      ## Nim's allocator does not give back to the system what a thread frees
      ## below a gigabyte, and only that thread can use it again; without them
      ## each thread that read a long line would hold its own buffer.
    liveSearchers: Atomic[int]
      ## The searchers built by `newSearcher` and not destroyed yet.

  initLock(sharedBuffersLock)

  type SharedBufferLease = object
    ## Counts its `Searcher` in `liveSearchers` from `newSearcher` on.
    held: bool

  proc releaseSharedPages() {.gcsafe, raises: [].}

  proc `=copy`(dest: var SharedBufferLease, src: SharedBufferLease) {.error.}

  proc `=destroy`(lease: SharedBufferLease) =
    ## Gives back the pages of the shared buffers when the last searcher
    ## goes, so that a program that searches now and then does not hold them
    ## between its searches. The buffers stay, for the next long line.
    if lease.held and liveSearchers.fetchSub(1) == 1:
      releaseSharedPages()

when not defined(windows):
  type NonblockCache = object
    ## Whether the device of the last file opened is known to ignore
    ## O_NONBLOCK on reads. It lasts as long as its `Searcher`, which is
    ## meant for one search run (see `Searcher`): a device number freed by
    ## an unmount can come back for another file system, and an answer kept
    ## longer could then be wrong. The key is st_dev, which for an overlayfs
    ## file can name its layer's device; overlayfs reads through to the
    ## layer's file, so a file there sharing that device's answer only costs
    ## speed.
    dev: Dev
    known: bool
    ignored: bool

type ReadBuffers = object
  ## The read buffer and the carried tail of a `Searcher`, kept from one
  ## search to the next so that a file does not allocate them again. Only
  ## their room is kept; each search starts them empty. Under ORC or ARC
  ## their pages are given back when they are destroyed: Nim's allocator
  ## does not give back to the system what a thread frees below a gigabyte,
  ## so a buffer that a line longer than a chunk grew would keep its pages
  ## in the thread's region after its searcher is gone. Giving them back at the end of each file
  ## instead would fault them in again for the next one.
  line, carry: string

when defined(gcDestructors):
  proc releasePages(buffer: var string) {.raises: [].}

  proc `=destroy`(buffers: var ReadBuffers) =
    releasePages(buffers.line)
    releasePages(buffers.carry)
    `=destroy`(buffers.line)
    `=destroy`(buffers.carry)

  proc `=copy`(dest: var ReadBuffers, src: ReadBuffers) {.error.}

type
  LineEnd* = enum
    ## What ended a hit's line in the file.
    leNone ## The end of the file
    leLf ## `\n`
    leCrLf ## `\r\n` under `crlf`; `text` leaves out the `\r`
    leCr ## A `\r` at the end of the file under `crlf`, left out of `text`

  LineHit* = object
    ## A matching line. It names no file: the caller of a search knows the
    ## file, and a search run hands lines over in groups that carry the path.
    line*: int ## 1-based
    column*: int ## Byte offset of the first match in the line, 0-based
    matchEnd*: int
      ## Byte offset after the first match in the line; `column` for an
      ## empty match
    text*: string
      ## The line or a cut of it, without its `\n`. Under `crlf` the line's
      ## last `\r` is left out too, as the matcher does not see it.
    textStart*: int ## Byte offset of `text` in the line
    lineBytes*: int
      ## Bytes of the line `text` is taken from, without what it leaves out
      ## at the line's end: `text` was cut where it ends short of them
    ending*: LineEnd

  SearchStatus* = enum
    ssDone ## Every chunk was read and searched
    ssCut ## The file held a hit past the caller's limit
    ssStopped ## The stop flag was raised

  HitFlusher* = proc(hits: var seq[LineHit], diagnostics: var seq[Diagnostic]): bool {.
    closure, gcsafe
  .}
    ## Takes the hits and diagnostics gathered so far and leaves both empty.
    ## A call for `flushBytes` may leave them as they are instead; the next
    ## one comes when as much text has gathered again. Returning false stops
    ## the file with `ssStopped`. Under `countLines` it is called once
    ## `flushAt` lines have been counted since the last call, with no hits.

  Searcher* = object
    ## Built by `newSearcher`; the search entry points raise `ValueError` on
    ## a zero `Searcher`, and when a flush calls them on the `Searcher` whose
    ## search it serves. Build one for each search run rather than keeping
    ## one for the life of the process: outside Windows it remembers whether
    ## the device of the last file it opened ignores O_NONBLOCK on reads, and
    ## a device number freed by an unmount can come back for another file
    ## system. It also keeps its read buffers, up to `keptBufferBytes` each,
    ## from one file to the next until it is destroyed.
    matcher: Matcher
    initialized: bool ## Set by `newSearcher`; the entry points refuse a zero value
    busy: bool ## A search is running; a second one would reset its state
    cap: int
    crlf: bool
    countLines: bool
    gatheredBytes: int ## Text of the hits gathered since the flush was last called
    binary*: bool ## The last search saw a NUL and searched past it
    binaryOffset*: int ## Offset of the first NUL in the read stream, or -1
    binaryStopped*: bool
      ## The last search stopped at a chunk holding a NUL, as it does without
      ## `allowBinary`; `binaryOffset` tells where that NUL is
    hitNulOffset*: int
      ## Once `binary` is set, the offset in the read stream of the first NUL
      ## in the line of the hit added last, or -1 when that line has none.
      ## With `flushAt = 1` the flush sees it for the hit it is handed.
      ## Not tracked under `countLines`, where it stays -1. Only a search
      ## that keeps its NULs (`keepNul`) has a line that holds one.
    hitsProduced*: int
      ## Hits the last search added, flushed ones included; under
      ## `countLines`, the matching lines it counted
    bom*: bool ## The last search read a byte order mark and dropped it
    when not defined(windows):
      nonblock: NonblockCache
    buffers: ReadBuffers
    when sharesBuffers:
      lease: SharedBufferLease

  Encoding = enum
    encRaw
    encUtf16LE
    encUtf16BE

  ChunkReader = object
    file: File ## Read on Windows; POSIX reads `fd`
    fd: FileHandle
    encoding: Encoding
    first: bool
    bom: bool ## The first read began with a byte order mark
    decoder: Utf16Decoder
    raw: string
    stream: bool
      ## Read with one system call at a time, so a line is searched as soon
      ## as it arrives instead of once a whole chunk has.
    bufferSize: int
      ## Above zero, a stream is read through a buffer of this size, as
      ## Rust reads standard input.
    ahead: string
      ## Bytes the buffer read and has not handed on, or what a file's first
      ## read took past the chunk it stands for
    aheadPos: int
    aheadEof: bool ## The read that filled `ahead` reached the file's end
    peeked: string
      ## A stream's first bytes, read to look for a byte order mark and not
      ## handed on yet.
    # A UTF-16 stream is decoded as rg's transcoder does it: from a raw
    # buffer of `transcodeBufferSize` bytes that one read fills, into
    # whatever room the line buffer has left.
    rawPos: int
    rawLen: int
    exhausted: bool ## A fill of the raw buffer read nothing
    tiny: string
      ## A character decoded for a read with less than four bytes of room,
      ## and not handed on whole yet
    tinyPos: int
    left: int
      ## The bytes of a file still to read before its size at open, or -1
      ## when its size is not trusted. At 0 a read is taken to return
      ## nothing without being made, which saves a call per file. A file
      ## that grew after the open is read to its end only when a read
      ## returns more than `left`; one that grew once it was read to its
      ## size ends there, as if it had been read a moment sooner.

  BufferOutcome = enum
    boFinished
    boCut
    boStopped ## The flush callback stopped the file
    boLimit

proc truncated*(hit: LineHit): bool =
  ## Whether `text` is a cut of the line: its start is left out when
  ## `textStart` is not zero, its end when it ends short of `lineBytes`.
  hit.textStart > 0 or hit.textStart + hit.text.len < hit.lineBytes

proc `=copy`(dest: var Searcher, src: Searcher) {.error.}
  ## A copy made during a search would keep `busy` set, and every entry
  ## point would refuse it.

proc c_memchr(
  s: pointer, c: cint, n: csize_t
): pointer {.importc: "memchr", header: "<string.h>".}

when defined(shirabeTestHooks):
  proc keptBufferRoom*(searcher: Searcher): tuple[line, carry: int] =
    ## Test hook: the room of the buffers `searcher` keeps for its next file.
    (searcher.buffers.line.capacity, searcher.buffers.carry.capacity)

proc indexOfByte(bytes: string, b: char, first, last: int): int =
  ## Index of the first `b` in `bytes[first ..< last]`, or -1.
  if first >= last:
    return -1
  let found = c_memchr(unsafeAddr bytes[first], cint(ord(b)), csize_t(last - first))
  if found == nil:
    -1
  else:
    cast[int](found) - cast[int](unsafeAddr bytes[0])

proc holdsByte(bytes: string, b: char): bool =
  ## Whether `bytes` holds `b`. `contains` reads a byte at a time, which shows
  ## in the checks every searched file's path goes through.
  indexOfByte(bytes, b, 0, bytes.len) >= 0

when defined(linux):
  proc c_memrchr(
    s: pointer, c: cint, n: csize_t
  ): pointer {.importc: "memrchr", header: "<string.h>".}

proc lastIndexOfByte(bytes: string, b: char, first, last: int): int =
  ## Index of the last `b` in `bytes[first ..< last]`, or -1.
  if first >= last:
    return -1
  when defined(linux):
    let found = c_memrchr(unsafeAddr bytes[first], cint(ord(b)), csize_t(last - first))
    if found == nil:
      -1
    else:
      cast[int](found) - cast[int](unsafeAddr bytes[0])
  else:
    result = last - 1
    while result >= first and bytes[result] != b:
      dec result
    if result < first:
      result = -1

proc growUninit(s: var string, newLen: int) {.inline.} =
  ## Grows `s` for a read to fill. Nim 2.2.10 and later leave the new bytes
  ## unset; older versions zero them.
  when compiles(setLenUninit(s, newLen)):
    s.setLenUninit(newLen)
  else:
    s.setLen(newLen)

when defined(linux) or defined(macosx):
  # macOS's malloc gives back the pages of a freed block this way: like
  # MADV_FREE, and the pages leave the task's footprint at once.
  when defined(macosx):
    var pageAdvice {.importc: "MADV_FREE_REUSABLE", header: "<sys/mman.h>".}: cint
  else:
    var pageAdvice {.importc: "MADV_DONTNEED", header: "<sys/mman.h>".}: cint

  proc c_madvise(
    address: pointer, length: csize_t, advice: cint
  ): cint {.importc: "madvise", header: "<sys/mman.h>".}

proc releasePages(buffer: var string) =
  ## Gives the whole pages inside `buffer`'s room back to the system and
  ## leaves it empty; its room stays allocated, and a page comes back when
  ## it is written. Nim's allocator does not give back to the system what a
  ## thread frees below a gigabyte, so a buffer a long line grew would keep
  ## its pages in the thread's region after it is freed. A block's bytes are
  ## its owner's until it is freed, so this assumes nothing of the allocator.
  ## Outside Linux and macOS it only empties `buffer`.
  when defined(linux) or defined(macosx):
    let room = buffer.capacity
    if room <= 0:
      return
    if buffer.len == 0:
      buffer.setLen(1)
    let page = int(sysconf(SC_PAGESIZE))
    let first = cast[int](addr buffer[0])
    let pagesStart = (first + page - 1) and not (page - 1)
    let pagesEnd = (first + room) and not (page - 1)
    if pagesEnd > pagesStart:
      {.cast(gcsafe).}:
        discard c_madvise(
          cast[pointer](pagesStart), csize_t(pagesEnd - pagesStart), pageAdvice
        )
  buffer.setLen(0)

when sharesBuffers:
  proc giveSharedBuffer(buffer: sink string) =
    ## Keeps `buffer`, grown past `keptBufferBytes`, for a later long line in
    ## place of an empty slot or of the smallest buffer kept when that one is
    ## smaller. The buffer left out is freed, its pages given back.
    var dropped = move buffer
    dropped.setLen(0)
    {.cast(gcsafe).}:
      withLock sharedBuffersLock:
        var slot = 0
        for i in 1 ..< sharedBufferCount:
          if sharedBuffers[i].capacity < sharedBuffers[slot].capacity:
            slot = i
        if sharedBuffers[slot].capacity < dropped.capacity:
          swap(sharedBuffers[slot], dropped)
    releasePages(dropped)
    # `dropped` is freed here, outside the lock.

  proc takeSharedBuffer(buffer: var string, need: int): bool =
    ## Swaps `buffer` for the smallest shared buffer with room for `need`,
    ## with its bytes copied into it, or returns false when none has. The
    ## replaced buffer is shared in turn when it grew past
    ## `keptBufferBytes`, or freed with its pages given back.
    var taken: string
    {.cast(gcsafe).}:
      withLock sharedBuffersLock:
        var fits = -1
        for i in 0 ..< sharedBufferCount:
          let room = sharedBuffers[i].capacity
          if room >= need and (fits < 0 or room < sharedBuffers[fits].capacity):
            fits = i
        if fits >= 0:
          taken = move sharedBuffers[fits]
    if taken.capacity == 0:
      return false
    let held = buffer.len
    taken.growUninit(held)
    if held > 0:
      copyMem(addr taken[0], addr buffer[0], held)
    swap(buffer, taken)
    if taken.capacity > keptBufferBytes:
      giveSharedBuffer(move taken)
    else:
      releasePages(taken)
    true

  proc releaseSharedPages() =
    ## Gives back the pages of the shared buffers, which stay shared. They
    ## are taken out while their pages go, so that the lock is not held over
    ## the system calls; a long line meanwhile grows its own buffer.
    var parked: array[sharedBufferCount, string]
    {.cast(gcsafe).}:
      withLock sharedBuffersLock:
        swap(parked, sharedBuffers)
    for buffer in parked.mitems:
      if buffer.capacity > 0:
        releasePages(buffer)
        giveSharedBuffer(move buffer)

  when defined(shirabeTestHooks):
    proc sharedBufferRooms*(): seq[int] =
      ## Test hook: the room of each shared buffer, empty slots included.
      {.cast(gcsafe).}:
        withLock sharedBuffersLock:
          for buffer in sharedBuffers:
            result.add buffer.capacity

else:
  proc takeSharedBuffer(buffer: var string, need: int): bool {.inline.} =
    false

  proc giveSharedBuffer(buffer: sink string) =
    ## Frees `buffer`, its pages given back.
    var dropped = move buffer
    releasePages(dropped)

  when defined(shirabeTestHooks):
    proc sharedBufferRooms*(): seq[int] =
      ## Test hook: no buffers are shared here.
      @[]

proc makeRoom(buffer: var string, need: int) =
  ## Gives `buffer` room for `need` bytes and keeps its bytes. Within
  ## `keptBufferBytes`, a buffer with no room yet is left for Nim to
  ## allocate when it is written, and so is any buffer under `-d:useMalloc`,
  ## whose realloc can grow a block in place and returns a large freed one
  ## to the system. Past it, a buffer first takes the smallest shared buffer
  ## with that room. Otherwise it grows here: Nim would free the room it
  ## grew out of without giving its pages back. The room left behind is shared when it
  ## grew past `keptBufferBytes`, or freed with its pages given back.
  if buffer.capacity >= need or
      (need <= keptBufferBytes and (buffer.capacity == 0 or defined(useMalloc))):
    return
  if need > keptBufferBytes and takeSharedBuffer(buffer, need):
    return
  # Half its room again at least, as Nim grows a string.
  var grown = newStringOfCap(max(need, buffer.capacity + buffer.capacity div 2))
  let held = buffer.len
  grown.growUninit(held)
  if held > 0:
    copyMem(addr grown[0], addr buffer[0], held)
  swap(buffer, grown)
  if grown.capacity > keptBufferBytes:
    giveSharedBuffer(move grown)
  else:
    releasePages(grown)

proc countNewlines(bytes: string, first, last: int): int =
  ## Counts the newlines in `bytes[first ..< last]`. A plain loop, which the
  ## C compiler vectorizes once the checks are off, beats a memchr call per
  ## newline on text whose lines are short. Each block of 255 bytes sums
  ## into a byte, which cannot overflow, so the vector adds stay in byte
  ## lanes; summing into a word widens every byte to a word lane, about five
  ## times the work.
  if first >= last:
    return 0
  {.push overflowChecks: off, rangeChecks: off, boundChecks: off.}
  let p = cast[ptr UncheckedArray[uint8]](unsafeAddr bytes[first])
  let n = last - first
  const blockLen = 255
  var count = 0'u
  var i = 0
  while n - i >= blockLen:
    var inBlock = 0'u8
    for j in i ..< i + blockLen:
      inBlock += uint8(p[j] == uint8('\n'))
    count += uint(inBlock)
    i += blockLen
  for j in i ..< n:
    count += uint(p[j] == uint8('\n'))
  {.pop.}
  int(count)

proc isContinuation(b: char): bool {.inline.} =
  (ord(b) and 0xC0) == 0x80

proc switchToUtf16(
    source: var ChunkReader, buffer: var string, offset: int, littleEndian, atEof: bool
) =
  ## Drops the byte order mark and decodes the first read as UTF-16.
  source.encoding = if littleEndian: encUtf16LE else: encUtf16BE
  source.decoder = initUtf16Decoder(littleEndian)
  let payload =
    if offset + 2 < buffer.len:
      buffer[offset + 2 .. ^1]
    else:
      ""
  buffer.setLen(offset)
  discard source.decoder.decode(payload, buffer, unboundedRoom, atEof)

when defined(windows):
  proc crtRead(
    fd: cint, buffer: pointer, count: cuint
  ): cint {.importc: "_read", header: "<io.h>".}

  var errno {.importc, header: "<errno.h>".}: cint

  proc cStrerror(error: cint): cstring {.importc: "strerror", header: "<string.h>".}

  proc clearCrtError() =
    errno = 0
    setLastError(0)

  proc crtError(fallback: string): string =
    ## The message for a failed C runtime call made after `clearCrtError`.
    ## The CRT folds many Win32 errors into a few `errno` codes, so the last
    ## error, set only when a Win32 call failed, is the precise one and is
    ## taken first.
    let code = osLastError()
    if code.int32 != 0:
      result = osErrorMsg(code).strip(leading = false)
    elif errno != 0:
      result = $cStrerror(errno)
    if result.len == 0:
      result = fallback

when not defined(windows):
  proc clearNonblock(fd: cint): bool =
    ## Clears O_NONBLOCK on a file `finishOpen` checked. Its open sets no
    ## other status flag F_SETFL changes (O_CLOEXEC is a descriptor flag), so
    ## setting none takes one call instead of reading the flags first.
    fcntl(fd, F_SETFL, cint(0)) != -1

  proc readFd(fd: cint, dest: pointer, count: int): int {.inline.} =
    when defined(shirabeTestHooks):
      if testHonorNonblock and (fcntl(fd, F_GETFL) and O_NONBLOCK) != 0:
        inc testRefusedReads
        errno = EAGAIN
        return -1
    result = int(posix.read(fd, dest, count))
    when defined(shirabeTestHooks):
      inc testFileReads
      if result == 0:
        inc testEmptyReads

proc readChunk(
    source: var ChunkReader, dest: pointer, size: int, atEof: var bool
): int =
  ## Reads up to `size` bytes into `dest`. A file is read until `size` bytes
  ## or its end. A stream gives what one read returns, and ends only with a
  ## read of nothing.
  if not source.stream:
    when defined(windows):
      clearCrtError()
      try:
        result = readBuffer(source.file, dest, size)
      except IOError:
        raise newException(IOError, crtError("cannot read"))
    else:
      # The descriptor is read without stdio, which would add an fstat and
      # a buffer per file.
      var cleared = false
      while result < size:
        if source.left == 0:
          break
        let n =
          readFd(source.fd, cast[pointer](cast[int](dest) + result), size - result)
        if n > 0:
          result += n
          if source.left > 0:
            # A file that grew past its size is read to its end as a stream
            # of unknown size would be.
            source.left =
              if n <= source.left:
                source.left - n
              else:
                -1
        elif n == 0:
          break
        elif errno == EINTR:
          discard
        elif (errno == EAGAIN or errno == EWOULDBLOCK) and not cleared:
          # The file kept O_NONBLOCK because its file system is known to
          # ignore it on reads (see `finishOpen`). If a read is refused for it
          # anyway, it is cleared here, once, and the read is made again.
          if not clearNonblock(source.fd):
            raise newException(IOError, $strerror(errno))
          cleared = true
        else:
          raise newException(IOError, $strerror(errno))
    atEof = result < size
    return
  let fd = source.fd
  while true:
    when defined(windows):
      clearCrtError()
      let n = int(crtRead(cint(fd), dest, cuint(min(size, int(high(int32))))))
    else:
      let n = int(posix.read(fd, dest, size))
    if n >= 0:
      atEof = n == 0
      return n
    when defined(windows):
      raise newException(IOError, crtError("cannot read"))
    else:
      if errno != EINTR:
        raise newException(IOError, $strerror(errno))

proc readBuffered(
    source: var ChunkReader, dest: pointer, size: int, atEof: var bool
): int =
  ## One read of a stream, or of a file as `readChunk` reads it. With a
  ## `bufferSize` it works as Rust's `BufReader`, which rg's standard input
  ## goes through: bytes left in the buffer are handed on alone, and an
  ## empty buffer is filled by one read of its size when less is asked for.
  ## A larger request reads the stream directly.
  atEof = false
  if source.aheadPos < source.ahead.len:
    result = min(size, source.ahead.len - source.aheadPos)
    copyMem(dest, addr source.ahead[source.aheadPos], result)
    source.aheadPos += result
    atEof = source.aheadEof and source.aheadPos == source.ahead.len
    if not source.stream and result < size and not atEof:
      # A file's read returns all it was asked for.
      result +=
        readChunk(source, cast[pointer](cast[int](dest) + result), size - result, atEof)
    return
  if source.aheadEof:
    atEof = true
    return
  if size >= source.bufferSize:
    return readChunk(source, dest, size, atEof)
  source.ahead.setLen(source.bufferSize)
  let n = readChunk(source, addr source.ahead[0], source.bufferSize, atEof)
  source.ahead.setLen(n)
  result = min(size, n)
  if result > 0:
    copyMem(dest, addr source.ahead[0], result)
  source.aheadPos = result

proc peekBom(source: var ChunkReader) =
  ## Reads a stream's first three bytes, or fewer at its end, and drops a
  ## byte order mark among them, as rg does. A UTF-16 one switches the
  ## decoding. What is left is handed on by the next read alone.
  source.first = false
  source.peeked.setLen(3)
  var n = 0
  var atEof = false
  while n < 3:
    let got = readBuffered(source, addr source.peeked[n], 3 - n, atEof)
    if got == 0:
      break
    n += got
  # An end seen here is not kept: the next read asks again, as rg 16 does,
  # so a terminal takes one more end of file.
  source.peeked.setLen(n)
  let p = source.peeked
  if n >= 3 and p[0] == '\xEF' and p[1] == '\xBB' and p[2] == '\xBF':
    source.peeked.setLen(0)
    source.bom = true
  elif n >= 2 and
      (p[0] == '\xFF' and p[1] == '\xFE' or p[0] == '\xFE' and p[1] == '\xFF'):
    source.encoding = if p[0] == '\xFF': encUtf16LE else: encUtf16BE
    source.decoder = initUtf16Decoder(p[0] == '\xFF')
    source.peeked = p[2 .. ^1]
    source.bom = true

proc fillRaw(source: var ChunkReader) =
  ## Refills the raw buffer of a UTF-16 stream with one read, keeping what
  ## the decoder did not take. The bytes the byte order mark check took past
  ## the mark are handed on first, as a read of their own.
  if source.rawPos < source.rawLen:
    let kept = source.rawLen - source.rawPos
    moveMem(addr source.raw[0], addr source.raw[source.rawPos], kept)
    source.rawLen = kept
  else:
    source.rawLen = 0
  source.rawPos = 0
  # The decoder takes something whenever it has four bytes of room, so the
  # buffer never stays full, as rg asserts here too.
  assert source.rawLen < transcodeBufferSize
  source.raw.setLen(transcodeBufferSize)
  let want = transcodeBufferSize - source.rawLen
  var n = 0
  if source.peeked.len > 0:
    n = min(want, source.peeked.len)
    copyMem(addr source.raw[source.rawLen], addr source.peeked[0], n)
    source.peeked.delete(0 ..< n)
  else:
    var atEof = false
    n = readBuffered(source, addr source.raw[source.rawLen], want, atEof)
  source.rawLen += n
  if source.rawLen == 0:
    source.exhausted = true

proc handTiny(source: var ChunkReader, buffer: var string, size: int): int =
  result = min(size, source.tiny.len - source.tinyPos)
  for i in 0 ..< result:
    buffer.add source.tiny[source.tinyPos + i]
  source.tinyPos += result

proc transcode(source: var ChunkReader, buffer: var string, size: int): int =
  ## One read of a UTF-16 stream as rg's transcoder makes it: appends at
  ## most `size` decoded bytes to `buffer` and returns how many, 0 at the
  ## end. The raw buffer is refilled only once the decoder took all of it,
  ## so one read of the stream may serve several reads here when the room
  ## is short. With less than four bytes of room, one character is decoded
  ## aside and handed on over as many reads as it takes, unless the stream
  ## has ended by then.
  # The end is checked before the character set aside, as encoding_rs_io's
  # `transcode` does, so rg drops what is left of a character that the last
  # read decoded with too little room, and this does the same.
  if source.exhausted or size == 0:
    return 0
  if source.tinyPos < source.tiny.len:
    return handTiny(source, buffer, size)
  if source.rawPos >= source.rawLen:
    fillRaw(source)
  let tiny = size < 4
  while true:
    var written = 0
    if tiny:
      source.tiny.setLen(0)
      source.tinyPos = 0
      let step = source.decoder.decode(
        source.raw.toOpenArray(source.rawPos, source.rawLen - 1),
        source.tiny,
        tinyTranscodeSize,
        last = false,
      )
      source.rawPos += step.read
      written = step.written
    else:
      let step = source.decoder.decode(
        source.raw.toOpenArray(source.rawPos, source.rawLen - 1),
        buffer,
        size,
        last = false,
      )
      source.rawPos += step.read
      written = step.written
    if written > 0:
      return
        if tiny:
          handTiny(source, buffer, size)
        else:
          written
    fillRaw(source)
    if source.rawLen == 0:
      if tiny:
        source.tiny.setLen(0)
        source.tinyPos = 0
        discard source.decoder.decode([], source.tiny, tinyTranscodeSize, last = true)
        return handTiny(source, buffer, size)
      return source.decoder.decode([], buffer, size, last = true).written

proc readInto(
    source: var ChunkReader, buffer: var string, size: int, atEof, nulFound: var bool
) =
  ## Appends one read to `buffer`, decoded to UTF-8. `nulFound` tells that the
  ## new bytes hold a NUL, which makes the chunk binary: unsearchable without
  ## `allowBinary`, and split at each NUL under it unless `keepNul` keeps them.
  if source.first and source.stream:
    peekBom(source)
  if source.stream and source.encoding == encRaw:
    let offset = buffer.len
    if source.peeked.len > 0:
      # rg's first read after its byte order mark check returns the checked
      # bytes alone, so a newline among them ends the first chunk.
      let n = min(size, source.peeked.len)
      buffer.add source.peeked[0 ..< n]
      source.peeked.delete(0 ..< n)
      atEof = false
    else:
      buffer.growUninit(offset + size)
      let n = readBuffered(source, addr buffer[offset], size, atEof)
      buffer.setLen(offset + n)
    nulFound = indexOfByte(buffer, '\0', offset, buffer.len) >= 0
  elif source.encoding == encRaw and source.first:
    # rg reads a file's first three bytes alone to look for a byte order
    # mark, and then asks for the rest of its buffer, or for all of it after
    # a mark. A file returns all it is asked for, so one read stands for both
    # and keeps what they would have returned; the few bytes past that wait
    # in `ahead` for the next read.
    source.first = false
    let offset = buffer.len
    buffer.growUninit(offset + size + 3)
    let n = readChunk(source, addr buffer[offset], size + 3, atEof)
    buffer.setLen(offset + n)
    var keep = min(n, size)
    var nlAt = -1
    if n >= 3 and buffer[offset] == '\xEF' and buffer[offset + 1] == '\xBB' and
        buffer[offset + 2] == '\xBF':
      source.bom = true
      keep = n
    elif n >= 2 and (
      buffer[offset] == '\xFF' and buffer[offset + 1] == '\xFE' or
      buffer[offset] == '\xFE' and buffer[offset + 1] == '\xFF'
    ):
      source.bom = true
    elif n > 3:
      # A newline in the three bytes ends the first chunk there, and the
      # next read asks for the room the carried bytes after it leave. rg
      # also ends it at a NUL there that it turns into a newline; that is
      # not followed, since both first chunks then hold the NUL and are
      # binary from the start alike.
      nlAt = lastIndexOfByte(buffer, '\n', offset, offset + 3)
      if nlAt >= 0:
        keep = min(n, size + 1 + nlAt - offset)
    if keep < n:
      source.ahead = buffer[offset + keep ..< offset + n]
      source.aheadPos = 0
      source.aheadEof = atEof
      atEof = false
      buffer.setLen(offset + keep)
    if source.bom and buffer[offset] == '\xEF':
      buffer.delete(offset .. offset + 2)
    elif source.bom:
      switchToUtf16(
        source, buffer, offset, littleEndian = buffer[offset] == '\xFF', atEof
      )
    elif nlAt >= 0 and indexOfByte(buffer, '\0', offset + 3, buffer.len) >= 0:
      # The first chunk is searched alone only when the rest holds a NUL;
      # otherwise the two chunks find the same lines.
      let rest = buffer.len - offset - 3
      let held = source.ahead.len - source.aheadPos
      var ahead = newString(rest + held)
      copyMem(addr ahead[0], addr buffer[offset + 3], rest)
      if held > 0:
        copyMem(addr ahead[rest], addr source.ahead[source.aheadPos], held)
      source.ahead = move ahead
      source.aheadPos = 0
      if held == 0:
        source.aheadEof = atEof
      atEof = false
      buffer.setLen(offset + 3)
    nulFound = indexOfByte(buffer, '\0', offset, buffer.len) >= 0
  elif source.encoding == encRaw:
    let offset = buffer.len
    buffer.growUninit(offset + size)
    let n = readBuffered(source, addr buffer[offset], size, atEof)
    buffer.setLen(offset + n)
    nulFound = indexOfByte(buffer, '\0', offset, buffer.len) >= 0
  elif not source.stream:
    source.raw.setLen(size)
    let n = readBuffered(source, addr source.raw[0], size, atEof)
    source.raw.setLen(n)
    let offset = buffer.len
    discard source.decoder.decode(source.raw, buffer, unboundedRoom, atEof)
    nulFound = indexOfByte(buffer, '\0', offset, buffer.len) >= 0
  else:
    let offset = buffer.len
    let n = transcode(source, buffer, size)
    atEof = n == 0
    nulFound = indexOfByte(buffer, '\0', offset, buffer.len) >= 0

proc cutBefore(bytes: string, stop, floor: int): int =
  ## Moves `stop` back off a cut UTF-8 character. An invalid byte stands for
  ## one character, so at most one continuation run is skipped.
  result = stop
  var steps = 0
  while result < bytes.len and result > floor and steps < 3 and
      isContinuation(bytes[result]):
    dec result
    inc steps

proc cutAfter(bytes: string, start, ceiling: int): int =
  ## Moves `start` forward off a continuation byte.
  result = start
  var steps = 0
  while result < ceiling and steps < 3 and isContinuation(bytes[result]):
    inc result
    inc steps

proc charEndAt(bytes: string, at, limit: int): int =
  ## One past the character starting at `at`, at most four bytes on and no
  ## further than `limit`.
  result = min(at + 1, limit)
  while result < limit and result - at < 4 and isContinuation(bytes[result]):
    inc result

proc copyBytes(bytes: string, start, stop: int): string =
  ## The bytes from `start` up to `stop`, copied in one block. A slice copies
  ## them one at a time with a bound check on each, and `substr` does the
  ## same before Nim 2.2.4.
  assert 0 <= start and start <= stop and stop <= bytes.len
  result = newString(stop - start)
  if stop > start:
    copyMem(addr result[0], unsafeAddr bytes[start], stop - start)

proc makeText(
    bytes: string, lineStart, contentEnd, matchStart, matchEnd, cap: int
): tuple[text: string, textStart: int] =
  ## Takes the line's text, cutting it to `cap` bytes. A match past the cut
  ## keeps up to `maxTextHead` bytes before it in the text. The first
  ## character of a non-empty match stays in the text when the cap fits it.
  let contentLen = contentEnd - lineStart
  if contentLen <= cap:
    return (copyBytes(bytes, lineStart, contentEnd), 0)
  if matchStart - lineStart < cap:
    let stop = cutBefore(bytes, lineStart + cap, lineStart)
    if matchEnd == matchStart or stop > matchStart:
      return (copyBytes(bytes, lineStart, stop), 0)
    # The cap splits the match's first character and the head cut ends
    # before it, so fall through to a window that holds that character.
  let firstCharEnd = charEndAt(bytes, matchStart, contentEnd)
  let back = min(maxTextHead, max(0, cap - (firstCharEnd - matchStart)))
  var start = max(lineStart, matchStart - back)
  start = cutAfter(bytes, start, matchStart)
  var stop = min(contentEnd, start + cap)
  stop = cutBefore(bytes, stop, start)
  (copyBytes(bytes, start, stop), start - lineStart)

proc searchBuffer(
    searcher: var Searcher,
    bytes: string,
    searchLen: int,
    path: string,
    firstLine: int,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits: int,
    flush: HitFlusher,
    flushAt, flushBytes: int,
    nextLine: var int,
    streamBase: int,
    lastChunk: bool,
): BufferOutcome =
  ## Searches the complete lines in `bytes[0 ..< searchLen]` and appends one
  ## hit per matching line. `maxHits` is the number of hits to add for the
  ## file, or zero for no limit; a match past it stops the buffer with
  ## `boCut` and is not added. `flush` is called once a positive `flushAt`
  ## of hits or a positive `flushBytes` of their text has gathered, whichever
  ## comes first. `nextLine` is the number of the line that follows the last
  ## newline, for the carried tail. It stops counting, no longer holds a line
  ## number and must not be read when any one of these holds: `maxHits` hits
  ## are in, `countLines` is set, or this is the `lastChunk` of the file.
  var pos = 0
  var line = firstLine
  while pos < searchLen:
    var found: Option[Span]
    try:
      found = searcher.matcher.find(bytes, pos)
    except RegexLimitError:
      diagnostics.add "search step limit reached in '" & path & "'"
      return boLimit
    let full = maxHits > 0 and searcher.hitsProduced >= maxHits
    if found.isNone:
      # Past the limit a match only cuts the file and adds no hit, a count
      # reads no line number, and no chunk follows the last one, so the line
      # numbers are not needed. Most files fit in one chunk, so most of the
      # counting would go to lines past a file's last hit.
      if not full and not searcher.countLines and not lastChunk:
        line += countNewlines(bytes, pos, searchLen)
      break
    if full:
      return boCut
    let span = found.get
    let matchStart = span.a
    if searcher.countLines:
      # Only the end of the line is needed, to search on past it.
      let lineEnd = indexOfByte(bytes, '\n', matchStart, searchLen)
      inc searcher.hitsProduced
      if flush != nil and flushAt > 0 and searcher.hitsProduced mod flushAt == 0:
        if not flush(hits, diagnostics):
          return boStopped
      if lineEnd < 0:
        break
      pos = lineEnd + 1
      continue
    var lineStart = pos
    let lastNl = lastIndexOfByte(bytes, '\n', pos, matchStart)
    if lastNl >= 0:
      line += countNewlines(bytes, pos, lastNl + 1)
      lineStart = lastNl + 1
    var lineEnd = indexOfByte(bytes, '\n', matchStart, searchLen)
    if lineEnd < 0:
      lineEnd = searchLen
    # The text is the line as the matcher read it. Under crlf the line's
    # last `\r`, before the `\n` or at the end of the file, is not part of
    # the line; without it the `\r` is a byte of the line like any other.
    var contentEnd = lineEnd
    if searcher.crlf and lineEnd > lineStart and bytes[lineEnd - 1] == '\r':
      dec contentEnd
    let text = makeText(bytes, lineStart, contentEnd, matchStart, span.b, searcher.cap)
    if searcher.binary:
      let nul = indexOfByte(bytes, '\0', lineStart, lineEnd)
      searcher.hitNulOffset =
        if nul >= 0:
          streamBase + nul
        else:
          -1
    searcher.gatheredBytes += text.text.len
    hits.add LineHit(
      line: line,
      column: matchStart - lineStart,
      matchEnd: span.b - lineStart,
      text: text.text,
      textStart: text.textStart,
      lineBytes: contentEnd - lineStart,
      ending:
        if lineEnd < searchLen:
          (if contentEnd < lineEnd: leCrLf else: leLf)
        else:
          (if contentEnd < lineEnd: leCr else: leNone),
    )
    inc searcher.hitsProduced
    if flush != nil and (
      (flushAt > 0 and hits.len >= flushAt) or
      (flushBytes > 0 and searcher.gatheredBytes >= flushBytes)
    ):
      searcher.gatheredBytes = 0
      if not flush(hits, diagnostics):
        return boStopped
    if lineEnd >= searchLen:
      break
    pos = lineEnd + 1
    inc line
  nextLine = line
  boFinished

proc newSearcher*(options: SearchOptions): Searcher {.raises: [PatternError].} =
  ## Compiles `options` into a searcher for the calling thread.
  result.matcher = newMatcher(options)
  result.initialized = true
  result.cap = textCap(options)
  result.crlf = options.crlf
  result.countLines = options.countLines
  result.binaryOffset = -1
  result.hitNulOffset = -1
  when sharesBuffers:
    discard liveSearchers.fetchAdd(1)
    result.lease = SharedBufferLease(held: true)

when defined(windows):
  proc openSearchFile(
      path: string, follow, walked: bool, file: var File, message: var string
  ): bool =
    ## Opens the file to search. Without `follow`, a path that is a symlink
    ## or another name-surrogate reparse point is refused, and so is an
    ## AF_UNIX socket or a FIFO or device made by WSL. A file the walk found
    ## while following links must still be a file, not a directory; one named
    ## on the command line, not `walked`, is opened as it is. A cloud
    ## placeholder is read through its filter, so its data is searched, not
    ## its stub.
    if follow and not walked:
      clearCrtError()
      if open(file, path, fmRead):
        return true
      message = crtError("cannot open")
      return false
    var error: OSErrorCode
    case openRegularFile(path, noFollow = not follow, file, error)
    of openOk:
      return true
    of openSymlink:
      message = "it is a symbolic link"
    of openDirectory:
      message = "it is a directory"
    of openNotRegular:
      message = "it is not a regular file"
    of openMissing, openFailed:
      message = osErrorMsg(error).strip(leading = false)
      if message.len == 0:
        message = "cannot open"
    false

  proc openSearchDirBelow*(
      rootDir: RootDirHandle, relDir: string, message: var string, follow = false
  ): RootDirHandle =
    ## Windows opens files by path, so a walk keeps no directory handle.
    if relDir.holdsByte('\0'):
      message = "not a path below the root"
      return noRootDirHandle
    RootDirHandle(0)

  proc closeSearchDir*(dir: RootDirHandle) =
    discard

else:
  var O_NOFOLLOW {.importc, header: "<fcntl.h>".}: cint
  var O_DIRECTORY {.importc, header: "<fcntl.h>".}: cint

  proc openAt(
    dir: cint, path: cstring, flags: cint
  ): cint {.importc: "openat", header: "<fcntl.h>", sideEffect.}

  when defined(linux):
    type StatFs {.importc: "struct statfs", header: "<sys/vfs.h>", final, pure.} = object
      f_type: clong

    proc fstatfs(
      fd: cint, buf: var StatFs
    ): cint {.importc: "fstatfs", header: "<sys/vfs.h>", sideEffect.}

  elif defined(macosx):
    type StatFs {.importc: "struct statfs", header: "<sys/mount.h>", final, pure.} = object
      f_fstypename: array[16, char]

    proc fstatfs(
      fd: cint, buf: var StatFs
    ): cint {.importc: "fstatfs", header: "<sys/mount.h>", sideEffect.}

  proc askNonblockIgnored(fd: cint, ignored: var bool): bool =
    ## Sets `ignored` to whether `fd` is on a local disk or memory file
    ## system, which reads a regular file the same with O_NONBLOCK set.
    ## Others may hand the flag on, as FUSE does to its server, so they are
    ## not trusted with it. Returns false when the file system gave no
    ## answer. A file system named here must also report a regular file's
    ## size as reads find it: `finishOpen` ends a file's reads there.
    when defined(linux) or defined(macosx):
      var info: StatFs
      while fstatfs(fd, info) != 0:
        if errno != EINTR:
          return false
      ignored =
        when defined(linux):
          case uint64(cast[culong](info.f_type)) and 0xFFFF_FFFF'u64
          of 0xEF53'u64, # ext2, ext3, ext4
              0x9123683E'u64, # btrfs
              0x58465342'u64, # xfs
              0x01021994'u64, # tmpfs
              0xF2F52010'u64, # f2fs
              0x2FC12FC1'u64, # zfs
              0xCA451A4E'u64: # bcachefs
            true
          else:
            false
        else:
          $cast[cstring](addr info.f_fstypename[0]) in ["apfs", "hfs"]
    else:
      ignored = false
    true

  proc nonblockIgnored(cache: var NonblockCache, fd: cint, dev: Dev): bool =
    ## `askNonblockIgnored`, asked once per device in a row: the files of a
    ## walk come mostly from one device. A file system that gave no answer
    ## is not trusted with the flag, and is asked again for the next file.
    when defined(shirabeTestHooks):
      if testNonblockIgnored != 0:
        return testNonblockIgnored > 0
      let dev =
        if testNonblockDev != 0:
          Dev(testNonblockDev)
        else:
          dev
    if not cache.known or cache.dev != dev:
      when defined(shirabeTestHooks):
        inc testNonblockAsks
      var ignored = false
      if not askNonblockIgnored(fd, ignored):
        return false
      cache.ignored = ignored
      cache.dev = dev
      cache.known = true
    cache.ignored

  proc finishOpen(
      cache: var NonblockCache, fd: cint, message: var string, size: var int
  ): bool =
    ## Checks that the opened handle is a regular file. Closes `fd` on
    ## failure. `size` is set to the file's size when its file system is
    ## known to report it as reads find it, and to -1 otherwise: a /proc
    ## file is 0 bytes long by fstat and still reads.
    var info: Stat
    while true:
      if fstat(fd, info) == 0:
        break
      let error = osLastError()
      if error != OSErrorCode(EINTR):
        message = osErrorMsg(error)
        discard posix.close(fd)
        return false
    if not S_ISREG(info.st_mode):
      message = "it is not a regular file"
      discard posix.close(fd)
      return false
    # O_NONBLOCK only stays set on a file system known to ignore it on a
    # regular file's reads, which saves a call per file; `readChunk` still
    # clears it if a read is refused for it. Elsewhere it is cleared now: a
    # file system that honors it might end a read short instead of refusing.
    # The same local file systems report a regular file's size as reads
    # find it, so the read that would return nothing at the end is skipped.
    if cache.nonblockIgnored(fd, info.st_dev):
      # A size past `int`, on a 32-bit build, is not taken.
      size =
        if info.st_size <= Off(high(int)):
          int(info.st_size)
        else:
          -1
      when defined(shirabeTestHooks):
        size = max(0, size + testSizeShift)
    else:
      size = -1
      discard clearNonblock(fd)
    true

  proc openSearchFile(
      cache: var NonblockCache,
      path: string,
      follow: bool,
      fd: var cint,
      message: var string,
      size: var int,
  ): bool =
    ## Opens the regular file to search. Without `follow`, a path whose last
    ## component is a symlink is refused.
    let flags =
      if follow:
        O_RDONLY or O_CLOEXEC or O_NONBLOCK
      else:
        O_RDONLY or O_NOFOLLOW or O_CLOEXEC or O_NONBLOCK
    while true:
      # Without O_NONBLOCK, opening a FIFO waits for a writer.
      fd = posix.open(path.cstring, flags)
      if fd >= 0:
        break
      let error = osLastError()
      if error != OSErrorCode(EINTR):
        message = osErrorMsg(error)
        return false
    cache.finishOpen(fd, message, size)

  proc openSearchDirBelow*(
      rootDir: RootDirHandle, relDir: string, message: var string, follow = false
  ): RootDirHandle =
    ## Opens `relDir` below `rootDir`, refusing a link in every component
    ## unless `follow`. An empty `relDir` opens the root itself.
    if relDir.holdsByte('\0') or (relDir.len > 0 and relDir[0] == DirSep):
      message = "not a path below the root"
      return noRootDirHandle
    var at = 0
    while at <= relDir.len:
      var stop = at
      while stop < relDir.len and relDir[stop] != DirSep:
        inc stop
      if stop == at + 2 and relDir[at] == '.' and relDir[at + 1] == '.':
        # `..` would leave the root.
        message = "not a path below the root"
        return noRootDirHandle
      at = stop + 1
    var fd: cint
    let flags = O_RDONLY or O_DIRECTORY or O_CLOEXEC
    let error =
      if follow:
        openFollowing(rootDir, relDir, flags, fd)
      else:
        openBeneath(rootDir, relDir, flags, fd)
    if error.int32 != 0:
      message = osErrorMsg(error)
      return noRootDirHandle
    RootDirHandle(fd)

  proc closeSearchDir*(dir: RootDirHandle) =
    ## Closes a directory `openSearchDirBelow` opened.
    if dir >= 0:
      discard posix.close(dir)

  proc openSearchFileAt(
      cache: var NonblockCache,
      dir: RootDirHandle,
      name: string,
      follow: bool,
      fd: var cint,
      message: var string,
      size: var int,
  ): bool =
    ## Opens one name below an already opened directory, refusing a link in
    ## the last component unless `follow`.
    if name.len == 0 or name == "." or name == ".." or name.holdsByte(DirSep) or
        name.holdsByte('\0'):
      message = "not a name below the directory"
      return false
    while true:
      let flags =
        if follow:
          O_RDONLY or O_CLOEXEC or O_NONBLOCK
        else:
          O_RDONLY or O_NOFOLLOW or O_CLOEXEC or O_NONBLOCK
      fd = openAt(dir, name.cstring, flags)
      if fd >= 0:
        break
      let error = osLastError()
      if error != OSErrorCode(EINTR):
        message = osErrorMsg(error)
        return false
    cache.finishOpen(fd, message, size)

  proc openSearchFileBelow(
      cache: var NonblockCache,
      rootDir: RootDirHandle,
      relPath: string,
      follow: bool,
      fd: var cint,
      message: var string,
      size: var int,
  ): bool =
    ## Opens `relPath` below `rootDir`, refusing a link in every component
    ## unless `follow`.
    if relPath.len == 0 or relPath[0] == DirSep:
      message = "not a path below the root"
      return false
    let split = rfind(relPath, DirSep)
    let parentRel =
      if split < 0:
        ""
      else:
        relPath[0 ..< split]
    let name =
      if split < 0:
        relPath
      else:
        relPath[split + 1 .. ^1]
    let dir = openSearchDirBelow(rootDir, parentRel, message, follow)
    if dir == noRootDirHandle:
      return false
    defer:
      closeSearchDir(dir)
    cache.openSearchFileAt(dir, name, follow, fd, message, size)

proc reportLongLine(path: string, diagnostics: var seq[Diagnostic]) =
  diagnostics.add "line too long in '" & path &
    "' (over 16 MiB); the rest of the file is skipped"

proc resetFileState(searcher: var Searcher) =
  if not searcher.initialized:
    raise newException(ValueError, "the searcher is not initialized")
  if searcher.busy:
    raise newException(ValueError, "the searcher is already searching")
  searcher.binary = false
  searcher.binaryOffset = -1
  searcher.binaryStopped = false
  searcher.hitNulOffset = -1
  searcher.hitsProduced = 0
  searcher.bom = false
  searcher.gatheredBytes = 0

proc searchOpened(
    searcher: var Searcher,
    file: File,
    fd: FileHandle,
    path: string,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits: int,
    stop: WalkSignal,
    allowBinary: bool,
    flush: HitFlusher,
    flushAt, flushBytes: int,
    stream = false,
    bufferSize = 0,
    knownSize = -1,
    keepNul = false,
): SearchStatus =
  ## Reads and searches an open file in chunks, or a `stream` one read at a
  ## time. Windows reads a file through `file`; a stream, and every file on
  ## POSIX, is read through `fd`. A positive `bufferSize` reads a stream
  ## through a buffer of that size. A file's `knownSize`, when not -1, ends
  ## its reads there unless one finds it grew.
  ##
  ## A stream, and a file unless it is UTF-16, is read as rg fills its line
  ## buffer: each read asks for the room left in a buffer of `capacity`
  ## bytes, the carried tail included, and a full buffer without a newline
  ## grows to three times its size. The capacity is kept from one chunk to
  ## the next. Each read that brings a newline ends a chunk for the NUL rule,
  ## and so does one that brings a NUL turned into a newline.
  ##
  ## Under `allowBinary` each NUL a read brings becomes a newline, as rg's
  ## line buffer turns them into line terminators for a file named on the
  ## command line. `keepNul` leaves them as bytes of their line instead, as
  ## rg does in a file it maps into memory, unless the file starts with a
  ## byte order mark: rg reads that one in chunks.
  let baseChunkSize =
    when defined(shirabeTestHooks):
      (if testChunkSize > 0: testChunkSize else: defaultChunkSize)
    else:
      defaultChunkSize

  var source = ChunkReader(
    file: file,
    fd: fd,
    encoding: encRaw,
    first: true,
    stream: stream,
    bufferSize: bufferSize,
    left: if stream: -1 else: knownSize,
  )
  # One buffer serves every chunk, so a capacity grown by a long line is not
  # allocated again for each later chunk. The searcher lends its buffers, so
  # that the next file does not allocate them either.
  var bytes = move searcher.buffers.line
  var carry = move searcher.buffers.carry
  bytes.setLen(0)
  carry.setLen(0)
  defer:
    if bytes.capacity <= keptBufferBytes:
      searcher.buffers.line = move bytes
    else:
      giveSharedBuffer(move bytes)
    if carry.capacity <= keptBufferBytes:
      searcher.buffers.carry = move carry
    else:
      giveSharedBuffer(move carry)
  var lineBase = 1
  var atEof = false
  var streamPos = 0
  var capacity = baseChunkSize
  # A line's terminator is not part of the limit, and under `crlf` its `\r`
  # is not either.
  let lineSlack = if searcher.crlf: 2 else: 1
  while not atEof:
    if stop != nil and stop[].load():
      return ssStopped
    bytes.setLen(carry.len)
    if carry.len > 0:
      copyMem(addr bytes[0], addr carry[0], carry.len)
    let chunkStart = streamPos
    var readSize = baseChunkSize
    var searchLen = 0
    while true:
      if stop != nil and stop[].load():
        return ssStopped
      let room = maxLineReadBytes + lineSlack - bytes.len
      if room <= 0:
        reportLongLine(path, diagnostics)
        return ssDone
      var nulFound = false
      # A UTF-16 file keeps the doubling reads below.
      let lineBuffer = source.encoding == encRaw or stream
      if lineBuffer and bytes.len >= capacity and capacity <= high(int) div 3:
        capacity *= 3
      let request = min(
        if lineBuffer:
          capacity - bytes.len
        else:
          readSize,
        room,
      )
      when defined(shirabeTestHooks):
        if testRecordReads and testReadCount < testReadSizes.len:
          testReadSizes[testReadCount] = request
          inc testReadCount
      let readFrom = bytes.len
      # A read past the kept room takes a buffer a long line grew before,
      # if one is kept, and so does not grow its own; or else it grows its
      # own here, where the room it grew out of gives back its pages.
      # Only a file's first raw read asks for three bytes more. A UTF-16
      # file decodes each two bytes it reads to at most three, and what the
      # decoder held from the last read or cuts at the end to a few more.
      let extra =
        if source.stream:
          0
        elif source.encoding == encRaw:
          (if source.first: 3 else: 0)
        else:
          request div 2 + 16
      makeRoom(bytes, bytes.len + request + extra)
      try:
        readInto(source, bytes, request, atEof, nulFound)
        searcher.bom = source.bom
      except IOError as error:
        diagnostics.add "unable to read '" & path & "': " & error.msg
        return ssDone
      if nulFound:
        if not allowBinary:
          # The chunk that holds the first NUL is binary and is not searched;
          # what earlier chunks found stands.
          searcher.binaryStopped = true
          searcher.binaryOffset = chunkStart + indexOfByte(bytes, '\0', 0, bytes.len)
          return ssDone
        searcher.binary = true
        if searcher.binaryOffset < 0:
          searcher.binaryOffset = chunkStart + indexOfByte(bytes, '\0', 0, bytes.len)
        if not keepNul or source.bom:
          # Only the new bytes can hold a NUL: an earlier read of this chunk,
          # and the carried tail, had theirs turned already.
          var at = indexOfByte(bytes, '\0', readFrom, bytes.len)
          while at >= 0:
            bytes[at] = '\n'
            at = indexOfByte(bytes, '\0', at + 1, bytes.len)
      # Only the line this read started on can pass the limit: the lines
      # after its newline fit in one read, so each is shorter than the read.
      # What came before this read holds no newline (the carried tail ends
      # after the last one, and an earlier read here found none), so only
      # the new bytes are looked at; a stream's short reads would otherwise
      # scan a long line again on every read.
      let firstNl = indexOfByte(bytes, '\n', readFrom, bytes.len)
      var lineLen = if firstNl >= 0: firstNl else: bytes.len
      if searcher.crlf and lineLen > 0 and bytes[lineLen - 1] == '\r':
        dec lineLen
      if lineLen > maxLineReadBytes:
        reportLongLine(path, diagnostics)
        return ssDone
      if atEof:
        searchLen = bytes.len
        break
      if firstNl >= 0:
        searchLen = rfind(bytes, '\n') + 1
        break
      # A UTF-16 file's read doubles until the line ends. Other sources grow
      # the line buffer above.
      if not lineBuffer and readSize <= high(int) div 2:
        readSize *= 2
    var nextLine = lineBase
    streamPos = chunkStart + searchLen
    # The matcher may only see complete lines: it would read the carried tail
    # as a line that ends with the buffer, find a match there, and the same
    # line would be searched again in the next chunk.
    let tail =
      if atEof:
        0
      else:
        bytes.len - searchLen
    # The carried bytes before are in `bytes` already.
    carry.setLen(0)
    makeRoom(carry, tail)
    carry.setLen(tail)
    if tail > 0:
      copyMem(addr carry[0], addr bytes[searchLen], tail)
    bytes.setLen(searchLen)
    if searchLen > 0:
      case searchBuffer(
        searcher, bytes, searchLen, path, lineBase, hits, diagnostics, maxHits, flush,
        flushAt, flushBytes, nextLine, chunkStart, atEof,
      )
      of boCut:
        return ssCut
      of boStopped:
        return ssStopped
      of boLimit:
        return ssDone
      of boFinished:
        discard
    if atEof:
      break
    lineBase = nextLine
  ssDone

proc searchFileBody(
    searcher: var Searcher,
    rootDir: RootDirHandle,
    dir: RootDirHandle,
    name, absPath, path: string,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits: int,
    stop: WalkSignal,
    allowBinary: bool,
    flush: HitFlusher,
    flushAt, flushBytes: int,
    followSymlinks: bool,
    keepNul = false,
): SearchStatus =
  ## Opens and searches one file. A real `dir` opens `name` below that
  ## directory; a real `rootDir` resolves `path` below it, refusing every
  ## component that became a link unless `followSymlinks`; `searchFile`,
  ## `searchFileBelow` and `searchFileAt` choose which opening policy to use.
  resetFileState(searcher)
  searcher.busy = true
  defer:
    searcher.busy = false
  if path.holdsByte('\0') or absPath.holdsByte('\0') or name.holdsByte('\0'):
    # A C string ends at the first NUL, so opening one would resolve a
    # different path than the one named here.
    diagnostics.add "unable to read '" & path & "': the path contains a NUL byte"
    return ssDone
  if stop != nil and stop[].load():
    return ssStopped
  var file: File
  var fd = FileHandle(-1)
  var message: string
  var size = -1
  let opened =
    when defined(posix):
      if dir != noRootDirHandle:
        searcher.nonblock.openSearchFileAt(dir, name, followSymlinks, fd, message, size)
      elif rootDir != noRootDirHandle:
        searcher.nonblock.openSearchFileBelow(
          rootDir, path, followSymlinks, fd, message, size
        )
      else:
        searcher.nonblock.openSearchFile(absPath, followSymlinks, fd, message, size)
    else:
      # Windows keeps no directory handle: the open checks the reparse point
      # of the last component and a swapped parent is still followed.
      openSearchFile(
        absPath,
        followSymlinks,
        dir != noRootDirHandle or rootDir != noRootDirHandle,
        file,
        message,
      )
  if not opened:
    diagnostics.add "unable to read '" & path & "': " & message
    return ssDone
  defer:
    if file != nil:
      close(file)
    else:
      when defined(posix):
        discard posix.close(fd)
  searchOpened(
    searcher,
    file,
    fd,
    path,
    hits,
    diagnostics,
    maxHits,
    stop,
    allowBinary,
    flush,
    flushAt,
    flushBytes,
    knownSize = size,
    keepNul = keepNul,
  )

proc searchFile*(
    searcher: var Searcher,
    absPath, path: string,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits = 0,
    stop: WalkSignal = nil,
    allowBinary = false,
    flush: HitFlusher = nil,
    flushAt = 0,
    flushBytes = 0,
    followSymlinks = true,
    keepNul = false,
): SearchStatus =
  ## Searches the file at `absPath` and appends its matching lines to `hits`,
  ## in line order, or under `countLines` counts them in `hitsProduced`
  ## instead. `path` is what each diagnostic names, so the caller can pass a
  ## path relative to its root. `maxHits` caps the hits added by
  ## this call; a match past it stops the file without being added and
  ## reports `ssCut`, so a file with exactly `maxHits` hits ends as `ssDone`.
  ## Unreadable files, a line over 16 MiB and the matcher's step limit become
  ## entries in `diagnostics`, and the search carries on with other files.
  ## Raises `ValueError` when `searcher` was not built by `newSearcher`, or
  ## when `flush` searches again with the same `searcher`.
  ##
  ## The file is read in chunks that end where rg's do when it reads a file
  ## instead of mapping it: its first three bytes are read alone to look for
  ## a byte order mark, and then each read fills the rest of a 64 KiB buffer
  ## that holds the tail carried from the last chunk. When a line fills the
  ## buffer, it grows to three times its size and keeps that size for the
  ## rest of the file. A UTF-16 file reads 64 KiB of raw bytes at a time
  ## instead, doubling the read for a long line. A UTF-8 byte order mark is
  ## dropped, a UTF-16 one switches the decoding to UTF-8, and other
  ## encodings are searched as raw bytes. As in rg, a second UTF-16 mark of
  ## the same byte order right after the first is dropped too. A chunk that
  ## holds a NUL byte is binary: without `allowBinary` it is not searched and
  ## the rest of the file is skipped.
  ## With it, as rg does for a file named on the command line, the chunk is
  ## searched too, with each NUL read as a newline, and `binary`/
  ## `binaryOffset` tell the caller what was seen. `keepNul` leaves each NUL
  ## a byte of its line instead, as rg searches a file it maps into memory;
  ## a file that starts with a byte order mark is still split at its NULs,
  ## since rg reads that one in chunks.
  ## Without it, `binaryStopped`/`binaryOffset` tell that the search stopped
  ## at such a chunk, which matters when earlier chunks had hits.
  ##
  ## `flush`/`flushAt`/`flushBytes` hand the hits to the caller while the file
  ## is still being searched, so a file with many matches is not held in
  ## memory whole. Either limit works alone; `flushBytes` counts the `text` of
  ## hits this call added. `hitsProduced` counts what the call added, flushed
  ## hits included, or under `countLines` the matching lines it counted.
  ##
  ## `followSymlinks` opens `absPath` through a symlink, as a path named on
  ## the command line is searched. A walker passes it false unless it follows
  ## links: its files were typed while the directory was listed, so a symlink
  ## swapped in for one is reported as unreadable instead of searched. A
  ## parent directory swapped in for a link is refused as well when the walk
  ## opens the file below its root with `searchFileBelow`. A path that holds
  ## a NUL byte is reported as unreadable instead of being truncated.
  ##
  ## On POSIX only a regular file is searched: a directory, a FIFO or a
  ## device is reported as unreadable, and `searchStream` reads one of them.
  searchFileBody(
    searcher, noRootDirHandle, noRootDirHandle, "", absPath, path, hits, diagnostics,
    maxHits, stop, allowBinary, flush, flushAt, flushBytes, followSymlinks, keepNul,
  )

proc searchFileBelow*(
    searcher: var Searcher,
    rootDir: RootDirHandle,
    absPath, path: string,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits = 0,
    stop: WalkSignal = nil,
    allowBinary = false,
    flush: HitFlusher = nil,
    flushAt = 0,
    flushBytes = 0,
    followSymlinks = false,
): SearchStatus =
  ## Searches `path` below `rootDir`, the root a walk opened. Every component
  ## is opened below that handle, so a directory replaced by a link after the
  ## walk listed it is refused instead of followed, unless `followSymlinks`.
  ## `absPath` names the same file; it is used on Windows, where a walk keeps
  ## no root handle, and when `rootDir` is `noRootDirHandle`; on POSIX with a
  ## real `rootDir` it goes unread and may be "". `path` is what each
  ## diagnostic names.
  ##
  ## Every directory below the root has to stay readable while the call runs,
  ## since it is opened again.
  ##
  ## The rest works as in `searchFile`.
  searchFileBody(
    searcher, rootDir, noRootDirHandle, "", absPath, path, hits, diagnostics, maxHits,
    stop, allowBinary, flush, flushAt, flushBytes, followSymlinks,
  )

proc searchFileAt*(
    searcher: var Searcher,
    dir: RootDirHandle,
    name, absPath, path: string,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits = 0,
    stop: WalkSignal = nil,
    allowBinary = false,
    flush: HitFlusher = nil,
    flushAt = 0,
    flushBytes = 0,
    followSymlinks = false,
): SearchStatus =
  ## Searches `name` below `dir`, a directory a walk opened. Every file of
  ## that directory is then opened by name, so its path is not resolved again
  ## and a link swapped in for the last component is refused, unless
  ## `followSymlinks`. `absPath` names the same file and is used on Windows,
  ## where a walk keeps no directory handle; on POSIX with a real `dir` it
  ## goes unread and may be "". `path` is what each diagnostic names.
  ##
  ## The rest works as in `searchFile`.
  searchFileBody(
    searcher, noRootDirHandle, dir, name, absPath, path, hits, diagnostics, maxHits,
    stop, allowBinary, flush, flushAt, flushBytes, followSymlinks,
  )

proc searchStream*(
    searcher: var Searcher,
    file: File,
    path: string,
    hits: var seq[LineHit],
    diagnostics: var seq[Diagnostic],
    maxHits = 0,
    stop: WalkSignal = nil,
    allowBinary = false,
    flush: HitFlusher = nil,
    flushAt = 0,
    flushBytes = 0,
    bufferSize = 0,
): SearchStatus =
  ## Searches what is left to read of `file`, such as standard input, and
  ## leaves it open. `path` is what each diagnostic names.
  ##
  ## The file's descriptor is read directly, one system call at a time, so a
  ## line from a pipe is searched as soon as it arrives. Bytes that Nim's
  ## buffered calls already took from `file` are not seen.
  ##
  ## The reads follow rg's, since each read that brings a newline, or a NUL
  ## turned into one, ends a chunk for the NUL rule and so decides which
  ## lines print before a NUL.
  ## The first three bytes are read alone to look for a byte order mark and
  ## handed on as a read of their own. Then each read asks for the room left
  ## in a 64 KiB buffer that holds the carried tail of the last chunk, and
  ## the buffer grows to three times its size when a line fills it. A
  ## positive `bufferSize` puts a buffer of that size in front of `file`, as
  ## Rust's standard input has one of 8 KiB: it hands on what it holds
  ## alone, and fills itself with one read when less than its size is asked
  ## for. A UTF-16 stream keeps the line buffer and decodes into its room as
  ## rg's transcoder does: one read of at most 8 KiB raw bytes at a time,
  ## refilled once the decoder took all of it. The byte after the mark comes
  ## alone first, so the first decoded read holds it and the next read of
  ## the stream.
  ##
  ## The rest works as in `searchFile`.
  resetFileState(searcher)
  searcher.busy = true
  defer:
    searcher.busy = false
  if stop != nil and stop[].load():
    return ssStopped
  searchOpened(
    searcher,
    file,
    getFileHandle(file),
    path,
    hits,
    diagnostics,
    maxHits,
    stop,
    allowBinary,
    flush,
    flushAt,
    flushBytes,
    stream = true,
    bufferSize = bufferSize,
  )
