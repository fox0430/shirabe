## Decodes UTF-16 to UTF-8 as rg does.
##
## rg decodes a file with a UTF-16 byte order mark through encoding_rs, and
## where its reads end decides which lines print before a NUL. This follows
## encoding_rs 0.8's UTF-16 decoder closely enough to end each call where it
## would for the same room: ASCII may fill the room to its last byte, but any
## other character, and every byte after a unit cut by the input's end, needs
## four bytes of room left. A malformed unit becomes U+FFFD, and at the end of
## the input a cut unit or a lone lead surrogate becomes one U+FFFD.
##
## The decoder is built with the mark already taken off, as rg's is, and
## removes one more mark of the same byte order at the start of the text.

type
  DecodeResult = enum
    drInputEmpty
    drOutputFull
    drMalformed

  Utf16Decoder* = object
    littleEndian: bool
    atStart: bool ## A second byte order mark may still start the text
    seenFirst: bool ## The first byte of a second mark ended the last input and was held
    leadByte: int ## The first byte of a cut unit, or -1
    leadSurrogate: int
      ## A lead surrogate waiting for its pair, or with `pendingBmp` a unit
      ## that followed a lone one; 0 when there is none
    pendingBmp: bool

proc initUtf16Decoder*(littleEndian: bool): Utf16Decoder =
  Utf16Decoder(littleEndian: littleEndian, atStart: true, leadByte: -1)

proc addBmp(dest: var string, unit: int) =
  if unit < 0x80:
    dest.add char(unit)
  elif unit < 0x800:
    dest.add char(0xC0 or (unit shr 6))
    dest.add char(0x80 or (unit and 0x3F))
  else:
    dest.add char(0xE0 or (unit shr 12))
    dest.add char(0x80 or ((unit shr 6) and 0x3F))
    dest.add char(0x80 or (unit and 0x3F))

proc addPair(dest: var string, lead, trail: int) =
  let code = 0x10000 + ((lead - 0xD800) shl 10) + (trail - 0xDC00)
  dest.add char(0xF0 or (code shr 18))
  dest.add char(0x80 or ((code shr 12) and 0x3F))
  dest.add char(0x80 or ((code shr 6) and 0x3F))
  dest.add char(0x80 or (code and 0x3F))

proc unitAt(src: openArray[char], i: int, littleEndian: bool): int {.inline.} =
  if littleEndian:
    ord(src[i]) or (ord(src[i + 1]) shl 8)
  else:
    (ord(src[i]) shl 8) or ord(src[i + 1])

proc copyUnits(
    d: Utf16Decoder, src: openArray[char], dest: var string, room: int
): tuple[read, written: int, malformed: bool] =
  ## The fast path over whole units, for a decoder that holds nothing. A
  ## lead surrogate in the last unit is left for the byte loop, since its
  ## pair may come with the next input.
  var units = src.len div 2
  if units == 0 or room < 4:
    return
  let last = unitAt(src, 2 * (units - 1), d.littleEndian)
  if last >= 0xD800 and last <= 0xDBFF:
    dec units
  var i = 0
  var written = 0
  let roomLess3 = room - 3
  while true:
    while i < units and written < room:
      let unit = unitAt(src, 2 * i, d.littleEndian)
      if unit >= 0x80:
        break
      dest.add char(unit)
      inc i
      inc written
    if i >= units or written >= room:
      return (2 * i, written, false)
    var unit = unitAt(src, 2 * i, d.littleEndian)
    if written >= roomLess3:
      return (2 * i, written, false)
    inc i
    while true:
      if unit < 0xD800 or unit > 0xDFFF:
        let before = dest.len
        dest.addBmp(unit)
        written += dest.len - before
      elif unit <= 0xDBFF and i < units:
        let trail = unitAt(src, 2 * i, d.littleEndian)
        if trail < 0xDC00 or trail > 0xDFFF:
          return (2 * i, written, true)
        inc i
        dest.addPair(unit, trail)
        written += 4
      else:
        return (2 * i, written, true)
      if written >= roomLess3 or i == units:
        return (2 * i, written, false)
      unit = unitAt(src, 2 * i, d.littleEndian)
      inc i
      if unit > 0x7F:
        continue
      dest.add char(unit)
      inc written
      break

proc decodeRaw(
    d: var Utf16Decoder, src: openArray[char], dest: var string, room: int, last: bool
): tuple[res: DecodeResult, read, written: int] =
  ## One call of the decoder without replacement: it stops at a malformed
  ## unit, which the caller replaces.
  var written = 0
  if d.pendingBmp:
    if room < 3:
      return (drOutputFull, 0, 0)
    let before = dest.len
    dest.addBmp(d.leadSurrogate)
    written = dest.len - before
    d.pendingBmp = false
    d.leadSurrogate = 0
  var pos = 0
  while true:
    if d.leadByte < 0 and d.leadSurrogate == 0:
      let fast = copyUnits(d, src.toOpenArray(pos, src.high), dest, room - written)
      pos += fast.read
      written += fast.written
      if fast.malformed:
        return (drMalformed, pos, written)
    if pos >= src.len:
      if last and (d.leadSurrogate != 0 or d.leadByte >= 0):
        if room - written < 3:
          return (drOutputFull, pos, written)
        d.leadSurrogate = 0
        d.leadByte = -1
        return (drMalformed, pos, written)
      return (drInputEmpty, pos, written)
    if room - written < 4:
      return (drOutputFull, pos, written)
    let b = ord(src[pos])
    inc pos
    if d.leadByte < 0:
      d.leadByte = b
      continue
    let unit =
      if d.littleEndian:
        d.leadByte or (b shl 8)
      else:
        (d.leadByte shl 8) or b
    d.leadByte = -1
    case unit and 0xFC00
    of 0xD800:
      let lone = d.leadSurrogate != 0
      d.leadSurrogate = unit
      if lone:
        return (drMalformed, pos, written)
    of 0xDC00:
      if d.leadSurrogate == 0:
        return (drMalformed, pos, written)
      dest.addPair(d.leadSurrogate, unit)
      written += 4
      d.leadSurrogate = 0
    else:
      if d.leadSurrogate != 0:
        d.leadSurrogate = unit
        d.pendingBmp = true
        return (drMalformed, pos, written)
      let before = dest.len
      dest.addBmp(unit)
      written += dest.len - before

proc decodeWithoutReplacement(
    d: var Utf16Decoder, src: openArray[char], dest: var string, room: int, last: bool
): tuple[res: DecodeResult, read, written: int] =
  ## `decodeRaw` behind the check for a second byte order mark.
  let (first, second) =
    if d.littleEndian:
      ('\xFF', '\xFE')
    else:
      ('\xFE', '\xFF')
  var offset = 0
  if d.atStart:
    if src.len == 0:
      return (drInputEmpty, 0, 0)
    d.atStart = false
    if src[0] == first:
      d.seenFirst = true
      offset = 1
  if not d.seenFirst:
    return decodeRaw(d, src, dest, room, last)
  if offset >= src.len and not last:
    return (drInputEmpty, offset, 0)
  d.seenFirst = false
  if offset < src.len and src[offset] == second:
    result = decodeRaw(d, src.toOpenArray(offset + 1, src.high), dest, room, last)
    result.read += offset + 1
  elif offset == 1:
    # The held byte is in `src`, so it is decoded with the rest.
    result = decodeRaw(d, src, dest, room, last)
  else:
    # The held byte came with the last input and starts a unit before `src`.
    let held = decodeRaw(d, [first], dest, room, false)
    if held.res == drMalformed:
      return (drMalformed, 0, held.written)
    result = decodeRaw(d, src, dest, room - held.written, last)
    result.written += held.written

proc decode*(
    d: var Utf16Decoder, src: openArray[char], dest: var string, room: int, last: bool
): tuple[read, written: int] =
  ## Appends to `dest` the UTF-8 form of `src`, at most `room` bytes of it,
  ## and tells how much of `src` was taken and how much was written. A unit
  ## cut by the end of `src` is held for the next call; with `last` it, or a
  ## lone lead surrogate, becomes U+FFFD. `room` must be at least four bytes,
  ## the most one character takes, so a call always makes progress.
  assert room >= 4
  while true:
    let step = decodeWithoutReplacement(
      d, src.toOpenArray(result.read, src.high), dest, room - result.written, last
    )
    result.read += step.read
    result.written += step.written
    if step.res != drMalformed:
      return
    # Every path to a malformed unit checked that three bytes were free.
    dest.add "\xEF\xBF\xBD"
    result.written += 3
