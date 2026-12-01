## Windows file helpers shared by the walk, the searcher and the ignore-file
## reader. The reparse-point tests decide what counts as a link and what as a
## special file, so every reader of the tree has to make the same call; they
## take plain numbers, so they build and are tested on every platform.

const
  fileAttributeReparsePoint = 0x400'i32
  reparseTagNameSurrogate* = 0x20000000'i32
  reparseTagAfUnix = 0x80000023'i32
  reparseTagLxFifo = 0x80000024'i32
  reparseTagLxChr = 0x80000025'i32
  reparseTagLxBlk = 0x80000026'i32

proc isNameSurrogate*(tag: int32): bool =
  ## Whether the tag names another path, as a symlink's or a junction's does.
  (tag and reparseTagNameSurrogate) != 0

proc isLink*(attributes, tag: int32): bool =
  ## An entry that is a symlink, a junction or another reparse point that
  ## names a path. A cloud placeholder or a deduplicated file keeps its own
  ## data and is read as a file.
  (attributes and fileAttributeReparsePoint) != 0 and isNameSurrogate(tag)

proc isSpecial*(attributes, tag: int32): bool =
  ## An AF_UNIX socket or a FIFO or device made by WSL, which are reparse
  ## points with no data to read.
  (attributes and fileAttributeReparsePoint) != 0 and
    tag in [reparseTagAfUnix, reparseTagLxFifo, reparseTagLxChr, reparseTagLxBlk]

when defined(windows):
  import std/[widestrs, winlean]

  const
    fileAttributeTagInfo* = 9'i32
    binaryFd* = 0x8000'i32 ## `_O_BINARY` for `openOsfhandle`

  type FileAttributeTagInfo* = object
    fileAttributes*: int32
    reparseTag*: int32

  proc getFileInformationByHandleEx*(
    handle: Handle, infoClass: int32, info: pointer, size: int32
  ): WINBOOL {.
    importc: "GetFileInformationByHandleEx", stdcall, dynlib: "kernel32", sideEffect
  .}

  proc reOpenFile*(
    handle: Handle, access, share, flags: int32
  ): Handle {.importc: "ReOpenFile", stdcall, dynlib: "kernel32", sideEffect.}

  proc openOsfhandle*(
    handle: Handle, flags: cint
  ): cint {.importc: "_open_osfhandle", header: "<io.h>".}

  proc closeFd*(fd: cint): cint {.importc: "_close", header: "<io.h>".}

  type FindDataW* = object
    ## The layout of WIN32_FIND_DATAW. winlean's own type keeps
    ## `dwReserved0`, which holds the reparse tag, private.
    dwFileAttributes*: int32
    ftCreationTime: FILETIME
    ftLastAccessTime: FILETIME
    ftLastWriteTime: FILETIME
    nFileSizeHigh: int32
    nFileSizeLow: int32
    dwReserved0*: int32
    dwReserved1: int32
    cFileName: array[MAX_PATH, Utf16Char]
    cAlternateFileName: array[14, Utf16Char]

  static:
    doAssert sizeof(FindDataW) == sizeof(WIN32_FIND_DATA),
      "FindDataW must stay layout-compatible with WIN32_FIND_DATA"

  proc findFirst*(
    path: WideCString, data: var FindDataW
  ): Handle {.importc: "FindFirstFileW", stdcall, dynlib: "kernel32", sideEffect.}

  proc findNext*(
    handle: Handle, data: var FindDataW
  ): WINBOOL {.importc: "FindNextFileW", stdcall, dynlib: "kernel32", sideEffect.}

  proc fileName*(data: FindDataW): string =
    $cast[WideCString](unsafeAddr data.cFileName[0])
