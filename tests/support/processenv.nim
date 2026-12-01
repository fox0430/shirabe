## Isolates the process environment for tests that read HOME or GIT_*.

import std/[os, strutils]
import ./fixture

type
  SavedEnvItem = object
    key, value: string

  ProcessEnvSnapshot* = object
    saved: seq[SavedEnvItem]

proc isManagedKey(key: string): bool =
  ## The library reads HOME and XDG_CONFIG_HOME, and git-like lookups can
  ## read any GIT_* variable (GIT_CONFIG_GLOBAL names the global config).
  key == "HOME" or key == "XDG_CONFIG_HOME" or key.toUpperAscii.startsWith("GIT_")

proc clearManaged() =
  var keys: seq[string]
  for key, _ in envPairs():
    if isManagedKey(key):
      keys.add key
  for key in keys:
    delEnv key

proc saveProcessEnv*(): ProcessEnvSnapshot =
  ## Records the variables that `isolateProcessEnv` and `restoreProcessEnv`
  ## touch.
  for key, value in envPairs():
    if isManagedKey(key):
      result.saved.add SavedEnvItem(key: key, value: value)

proc isolateProcessEnv*(scratch: Fixture) =
  ## Removes every GIT_* variable and points HOME and XDG_CONFIG_HOME at
  ## empty directories below `scratch`. The machine's system config is left
  ## out: `GIT_CONFIG_NOSYSTEM` for shirabe and git, and a missing
  ## `GIT_CONFIG_SYSTEM` for rg, which does not look at the former.
  clearManaged()
  discard scratch.dir("home")
  discard scratch.dir("xdg")
  putEnv("HOME", scratch.path("home"))
  putEnv("XDG_CONFIG_HOME", scratch.path("xdg"))
  putEnv("GIT_CONFIG_NOSYSTEM", "1")
  putEnv("GIT_CONFIG_SYSTEM", scratch.path("no-system-config"))

proc restoreProcessEnv*(snapshot: ProcessEnvSnapshot) =
  clearManaged()
  for item in snapshot.saved:
    putEnv(item.key, item.value)
