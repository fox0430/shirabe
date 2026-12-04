## Opening an input file and reading it into a string with a byte limit.

import std/[os, syncio]
when defined(posix):
  import std/posix

const readChunkBytes = 64 * 1024

type OpenOutcome* = enum
  openOk ## `file` holds the opened file
  openMissing ## nothing can be found at the path; `error` tells why
  openSymlink ## the last component is a link and links were refused
  openDirectory
  openNotRegular ## a FIFO, a device or a socket
  openFailed ## the open failed; `error` tells why

when defined(posix):
  var O_NOFOLLOW {.importc, header: "<fcntl.h>".}: cint
elif defined(windows):
  import std/[options, widestrs, winlean]
  import ../winfile

  var
    errno {.importc, header: "<errno.h>".}: cint
    EMFILE {.importc, header: "<errno.h>".}: cint
    ENOMEM {.importc, header: "<errno.h>".}: cint
    EINVAL {.importc, header: "<errno.h>".}: cint
    EBADF {.importc, header: "<errno.h>".}: cint

  const
    errorTooManyOpenFiles = 4'i32
    errorInvalidHandle = 6'i32
    errorNotEnoughMemory = 8'i32
    errorInvalidParameter = 87'i32
    errorCantAccessFile = 1920'i32
    # A file or directory not found, a bad name and a name too long, which
    # are what a missing path has meant.
    missingErrors = [2'i32, 3, 123, 206]

  proc crtOsError(error: cint): OSErrorCode =
    ## The Win32 error for a failed C runtime call made with the last error
    ## and `errno` cleared. The last error is set only when a Win32 call
    ## failed, and then it is the precise one; otherwise it comes from
    ## `errno`, or is 0 when that has no Win32 counterpart.
    let code = osLastError()
    if code.int32 != 0:
      code
    elif error == EMFILE:
      OSErrorCode(errorTooManyOpenFiles)
    elif error == ENOMEM:
      OSErrorCode(errorNotEnoughMemory)
    elif error == EINVAL:
      OSErrorCode(errorInvalidParameter)
    elif error == EBADF:
      OSErrorCode(errorInvalidHandle)
    else:
      OSErrorCode(0)

  proc openHandle(handle: Handle, file: var File, error: var OSErrorCode): OpenOutcome =
    ## Hands `handle` to the C runtime as `file`; the handle is closed on
    ## failure.
    errno = 0
    setLastError(0)
    let fd = openOsfhandle(handle, binaryFd)
    if fd < 0:
      error = crtOsError(errno)
      discard closeHandle(handle)
      return openFailed
    errno = 0
    setLastError(0)
    if not open(file, FileHandle(fd), fmRead):
      error = crtOsError(errno)
      discard closeFd(fd)
      return openFailed
    openOk

  proc sameFile(a, b: Handle, error: var OSErrorCode): Option[bool] =
    ## Whether two handles are on the same file, or none when either cannot
    ## be queried.
    var first, second: BY_HANDLE_FILE_INFORMATION
    if getFileInformationByHandle(a, addr first) == 0 or
        getFileInformationByHandle(b, addr second) == 0:
      error = osLastError()
      return none(bool)
    some(
      first.dwVolumeSerialNumber == second.dwVolumeSerialNumber and
        first.nFileIndexHigh == second.nFileIndexHigh and
        first.nFileIndexLow == second.nFileIndexLow
    )

  proc openNoFollow(path: string, file: var File, error: var OSErrorCode): OpenOutcome =
    ## Opens the entry at `path` itself and checks the opened handle, so a
    ## link put at the path after the check is never followed. When the
    ## reparse tag cannot be read, any reparse point is refused.
    let handle = createFileW(
      newWideCString(path),
      GENERIC_READ,
      FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
      nil,
      OPEN_EXISTING,
      FILE_FLAG_BACKUP_SEMANTICS or FILE_FLAG_OPEN_REPARSE_POINT,
      Handle(0),
    )
    if handle == INVALID_HANDLE_VALUE:
      let code = osLastError()
      # The attributes need no open, so they still tell a link or a
      # directory apart.
      let attributes = getFileAttributesW(newWideCString(path))
      if attributes == -1'i32:
        error = code
        if code.int32 in missingErrors:
          return openMissing
        let attributesCode = osLastError()
        if attributesCode.int32 in missingErrors:
          error = attributesCode
          return openMissing
        return openFailed
      if (attributes and FILE_ATTRIBUTE_REPARSE_POINT) != 0:
        # A cloud placeholder keeps the bit too, so look at the tag before
        # a failure to open it is taken for a refused link.
        var data: FindDataW
        let find = findFirst(newWideCString(path), data)
        if find == INVALID_HANDLE_VALUE:
          return openSymlink
        findClose(find)
        if isLink(data.dwFileAttributes, data.dwReserved0):
          return openSymlink
        if isSpecial(data.dwFileAttributes, data.dwReserved0):
          return openNotRegular
      if (attributes and FILE_ATTRIBUTE_DIRECTORY) != 0:
        return openDirectory
      error = code
      return openFailed
    var info: FileAttributeTagInfo
    if getFileInformationByHandleEx(
      handle, fileAttributeTagInfo, addr info, int32(sizeof(info))
    ) == 0:
      # Some file systems lack the tag query; the plain query still has the
      # reparse bit.
      var basic: BY_HANDLE_FILE_INFORMATION
      if getFileInformationByHandle(handle, addr basic) == 0:
        error = osLastError()
        discard closeHandle(handle)
        return openFailed
      info = FileAttributeTagInfo(
        fileAttributes: basic.dwFileAttributes, reparseTag: reparseTagNameSurrogate
      )
    if isLink(info.fileAttributes, info.reparseTag):
      discard closeHandle(handle)
      return openSymlink
    if isSpecial(info.fileAttributes, info.reparseTag):
      discard closeHandle(handle)
      return openNotRegular
    if (info.fileAttributes and FILE_ATTRIBUTE_DIRECTORY) != 0:
      discard closeHandle(handle)
      return openDirectory
    if (info.fileAttributes and FILE_ATTRIBUTE_REPARSE_POINT) == 0:
      # A plain file reads the same through this handle.
      return openHandle(handle, file, error)
    # A handle opened on the reparse point keeps the cloud and dedup
    # filters out, so it would read a placeholder's stub. ReOpenFile opens
    # the file again without that flag, which runs its reparse processing
    # once more, so the new handle must still be on the same file.
    let data = reOpenFile(
      handle, GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, 0
    )
    if data == INVALID_HANDLE_VALUE:
      let code = osLastError()
      discard closeHandle(handle)
      if code.int32 == errorCantAccessFile:
        # A reparse point that no filter handles has no data to read.
        return openNotRegular
      error = code
      return openFailed
    let same = sameFile(handle, data, error)
    discard closeHandle(handle)
    if same.isNone:
      discard closeHandle(data)
      return openFailed
    if not same.get:
      # The file became a link after the check, and the reopen followed it.
      discard closeHandle(data)
      return openSymlink
    openHandle(data, file, error)

proc openRegularFile*(
    path: string,
    noFollow: bool,
    file: var File,
    error: var OSErrorCode,
    special = false,
): OpenOutcome =
  ## Opens `path` for reading only when it is a regular file. With
  ## `noFollow`, a path whose last component is a link is refused. The type
  ## is checked on the opened handle, so a FIFO put at the path is never
  ## waited on. With `special`, anything but a directory is opened too, as
  ## for a file the caller named: a FIFO then waits for a writer, and a
  ## device such as `/dev/null` or `NUL` is read like a file.
  when defined(posix):
    var flags = O_RDONLY or O_CLOEXEC
    if not special:
      flags = flags or O_NONBLOCK
    if noFollow:
      flags = flags or O_NOFOLLOW
    var fd: cint
    while true:
      # Without O_NONBLOCK, opening a FIFO waits for a writer.
      fd = posix.open(path.cstring, flags)
      if fd >= 0:
        break
      let code = osLastError()
      if code == OSErrorCode(EINTR):
        continue
      if noFollow and code == OSErrorCode(ELOOP):
        return openSymlink
      when not defined(linux) and not defined(macosx):
        # FreeBSD fails O_NOFOLLOW on a link with EMLINK and NetBSD with
        # EFTYPE, which also have other causes, so look at the path itself.
        # A missing path is common for ignore files and needs no look.
        if noFollow and code.int32 notin [ENOENT, ENOTDIR, ENAMETOOLONG]:
          var link: Stat
          if lstat(path.cstring, link) == 0 and S_ISLNK(link.st_mode):
            return openSymlink
      if code.int32 in [ENOENT, ENOTDIR, ELOOP, ENAMETOOLONG]:
        # stat fails the same way, which is what a missing file has meant.
        error = code
        return openMissing
      error = code
      return openFailed
    var info: Stat
    while fstat(fd, info) != 0:
      let code = osLastError()
      if code != OSErrorCode(EINTR):
        discard posix.close(fd)
        error = code
        return openFailed
    if S_ISDIR(info.st_mode):
      discard posix.close(fd)
      return openDirectory
    if not special and not S_ISREG(info.st_mode):
      discard posix.close(fd)
      return openNotRegular
    if not special:
      # A regular file ignores O_NONBLOCK on reads; clear it for the reader.
      let current = fcntl(fd, F_GETFL)
      if current >= 0:
        discard fcntl(fd, F_SETFL, current and not O_NONBLOCK)
    if not open(file, FileHandle(fd), fmRead):
      error = osLastError()
      discard posix.close(fd)
      return openFailed
    openOk
  else:
    if noFollow:
      return openNoFollow(path, file, error)
    # Windows has no FIFOs at file paths, so checking first leaves no wait.
    if dirExists(path):
      return openDirectory
    if special:
      # A device such as NUL is not a file to fileExists, so try the open.
      errno = 0
      setLastError(0)
      if open(file, path):
        return openOk
      error = crtOsError(errno)
      if error.int32 == 0:
        error = OSErrorCode(ERROR_FILE_NOT_FOUND)
      if error.int32 in missingErrors:
        return openMissing
      return openFailed
    if not fileExists(path):
      error = OSErrorCode(ERROR_FILE_NOT_FOUND)
      return openMissing
    if not open(file, path):
      error = osLastError()
      return openFailed
    openOk

proc readAllAtMost*(file: File, limit: int, data: var string): bool =
  ## Appends the bytes of `file` to an empty `data` until the file ends or
  ## `limit` is passed. Returns false when the file holds more than `limit`
  ## bytes; `data` then holds the first `limit + 1` bytes. Raises `IOError`
  ## when a read fails.
  var chunk = newString(min(readChunkBytes, limit + 1))
  while true:
    let room = limit + 1 - data.len
    if room <= 0:
      return false
    let n = readBuffer(file, addr chunk[0], min(chunk.len, room))
    if n == 0:
      return true
    data.add chunk[0 ..< n]
    if data.len > limit:
      return false
