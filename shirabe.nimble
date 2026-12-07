# Package

version = "0.1.1"
author = "Shuu"
description = "Gitignore-aware recursive file listing and grep"
license = "MIT"
srcDir = "src"
installExt = @["nim"]

# Not a bin: nimble would build sb for every package that requires shirabe,
# and nimble before 0.22 builds it without reni's own dependencies.
task cli, "Builds the sb command line tool":
  # Through nimble, so that the requires below are resolved first. This is the
  # nimble on PATH with its default nimble dir; the outer flags don't reach it.
  # Newer nimble also writes config.nims and nimble.paths and adds to
  # .gitignore; those are put back afterwards, so that later builds don't pin
  # the paths.
  var saved: seq[(string, bool, string)]
  for f in ["config.nims", "nimble.paths", ".gitignore"]:
    saved.add (f, fileExists(f), (if fileExists(f): readFile(f) else: ""))
  # try/finally trips an assertion in the NimScript VM when exec fails.
  var failed = false
  try:
    exec "nimble c -d:release -o:" & toExe("sb") & " src/shirabe.nim"
  except OSError:
    failed = true
  for (f, existed, content) in saved:
    if existed:
      if readFile(f) != content:
        writeFile(f, content)
    elif fileExists(f):
      rmFile(f)
  if failed:
    quit "Building sb failed", QuitFailure

task bench, "Runs the corpus benchmark (needs SHIRABE_CORPUS and rg)":
  exec "nim c -r -d:release tests/bench.nim"

# Dependencies

requires "nim >= 2.0.10"
requires "reni >= 0.4.1"
