## Temporary directory trees for walk and ignore tests.

import std/[os, strutils, tempfiles]
when defined(posix):
  import std/posix
when defined(windows):
  import std/[widestrs, winlean, osproc]

type Fixture* = object
  root*: string

proc nativePath*(path: string): string =
  ## Converts a slash-separated relative path to the OS separators.
  path.replace('/', DirSep)

proc newFixture*(prefix = "shirabe-test-", dir = ""): Fixture =
  ## Makes the tree in `dir`, or in the temporary directory when it is empty.
  Fixture(root: createTempDir(prefix, "", dir))

proc path*(fixture: Fixture, rel: string): string =
  if rel.len == 0:
    fixture.root
  else:
    fixture.root / rel.nativePath

proc prepareParent(full: string) =
  let parent = parentDir(full)
  if parent.len > 0 and not dirExists(parent):
    createDir(parent)

proc file*(fixture: Fixture, rel: string, content = ""): string =
  result = fixture.path(rel)
  prepareParent(result)
  writeFile(result, content)

proc dir*(fixture: Fixture, rel = ""): string =
  result = fixture.path(rel)
  createDir(result)

proc symlink*(fixture: Fixture, rel, target: string): string =
  result = fixture.path(rel)
  prepareParent(result)
  when defined(windows):
    # createSymlink picks a file or directory link by looking `target` up
    # from the current directory, so a relative target to a directory got a
    # file link. Resolve it from the link's own directory instead.
    const
      symbolicLinkFlagDirectory = 1'i32
      symbolicLinkFlagAllowUnprivilegedCreate = 2'i32
    let native = target.nativePath
    let resolved =
      if isAbsolute(native):
        native
      else:
        parentDir(result) / native
    var flags = symbolicLinkFlagAllowUnprivilegedCreate
    if dirExists(resolved):
      flags = flags or symbolicLinkFlagDirectory
    if createSymbolicLinkW(newWideCString(result), newWideCString(native), flags) == 0:
      raiseOSError(osLastError(), result)
  else:
    createSymlink(target, result)

proc fifo*(fixture: Fixture, rel: string): string =
  result = fixture.path(rel)
  prepareParent(result)
  when defined(posix):
    if mkfifo(result.cstring, Mode(0o644)) != 0:
      raiseOSError(osLastError(), result)
  else:
    raise newException(OSError, "FIFOs are not supported on this platform")

proc socketFile*(fixture: Fixture, rel: string): string =
  ## Creates a Unix domain socket bound to `rel`.
  result = fixture.path(rel)
  prepareParent(result)
  when defined(posix):
    if result.len >= Sockaddr_un_path_length:
      raise newException(OSError, "socket path is too long: '" & result & "'")
    var address: Sockaddr_un
    address.sun_family = TSa_Family(AF_UNIX)
    copyMem(addr(address.sun_path[0]), result.cstring, result.len + 1)
    let handle = socket(AF_UNIX, SOCK_STREAM, 0)
    if handle == SocketHandle(-1):
      raiseOSError(osLastError(), result)
    defer:
      discard close(handle)
    if bindSocket(handle, cast[ptr SockAddr](addr address), SockLen(sizeof(address))) !=
        0:
      raiseOSError(osLastError(), result)
  else:
    raise newException(OSError, "sockets are not supported on this platform")

proc gitDir*(fixture: Fixture, rel = ".git", infoExclude = ""): string =
  result = fixture.dir(rel)
  if infoExclude.len > 0:
    discard fixture.file(rel / "info" / "exclude", infoExclude)

proc gitFile*(fixture: Fixture, gitdir: string, rel = ".git"): string =
  fixture.file(rel, "gitdir: " & gitdir & "\n")

proc jjDir*(fixture: Fixture, rel = ".jj"): string =
  fixture.dir(rel)

when defined(windows):
  proc hide*(fixture: Fixture, rel: string) =
    ## Gives an existing entry the hidden attribute.
    let path = fixture.path(rel)
    let wide = newWideCString(path)
    let attributes = getFileAttributesW(wide)
    if attributes == -1'i32:
      raiseOSError(osLastError(), path)
    if setFileAttributesW(wide, attributes or FILE_ATTRIBUTE_HIDDEN) == 0:
      raiseOSError(osLastError(), path)

  proc junction*(fixture: Fixture, rel, target: string): string =
    ## Creates a directory junction at `rel` pointing at `target`, which is
    ## relative to the fixture root. Junctions need no privilege, unlike
    ## symlinks; this raises OSError when the filesystem refuses one.
    result = fixture.path(rel)
    prepareParent(result)
    let command =
      "cmd /c mklink /J " & quoteShell(result) & " " & quoteShell(fixture.path(target))
    let code = execCmdEx(command).exitCode
    if code != 0:
      raise newException(
        OSError,
        "unable to create the junction '" & result & "' (exit code " & $code & ")",
      )

  proc removeJunction*(fixture: Fixture, rel: string) =
    ## Removes a junction link without touching its target. `removeDir`
    ## leaves the link behind, so tests have to call this first.
    let path = fixture.path(rel)
    if dirExists(path):
      let code = execCmdEx("cmd /c rmdir " & quoteShell(path)).exitCode
      if code != 0:
        raise newException(
          OSError,
          "unable to remove the junction '" & path & "' (exit code " & $code & ")",
        )

proc remove*(fixture: Fixture) =
  ## Removes the tree; does nothing if it was already removed.
  if fixture.root.len > 0 and dirExists(fixture.root):
    try:
      removeDir(fixture.root)
    except OSError:
      discard
