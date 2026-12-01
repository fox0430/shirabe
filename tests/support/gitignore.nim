## Runs `git check-ignore` against fixture paths.

import std/[options, sets, strutils]
import ./oracle

proc initRepository*(isolated: IsolatedEnv, root: string) =
  ## Makes `root` a real repository, so git can answer about its rules.
  let res = isolated.git(root, @["init", "-q"])
  doAssert res.exitCode == 0, res.errorOutput

proc configPath*(path: string): string =
  ## `path` as a git config value. git reads `\` there as an escape, so a
  ## Windows path is written with `/`, which git and Windows both accept.
  path.replace('\\', '/')

proc stdinPaths*(paths: openArray[string]): string =
  for path in paths:
    result.add path
    result.add '\0'

proc checkIgnored*(
    isolated: IsolatedEnv, root: string, paths: openArray[string]
): HashSet[string] =
  ## The paths git reports as ignored, answered from inside the repository
  ## at `root`. Paths must be relative to `root`; a path below a nested
  ## repository has to be asked from that repository instead.
  if paths.len == 0:
    return
  let res = isolated.git(
    root,
    @["-c", "core.ignorecase=false", "check-ignore", "--no-index", "-z", "--stdin"],
    some(stdinPaths(paths)),
  )
  if res.exitCode notin [0, 1]:
    raise newException(
      OSError,
      "git check-ignore failed with exit code " & $res.exitCode & ": " & res.errorOutput,
    )
  for item in split(res.output, '\0'):
    if item.len > 0:
      result.incl item
