# Package

version = "0.1.0"
author = "Shuu"
description = "Gitignore-aware recursive file listing and grep"
license = "MIT"
srcDir = "src"
namedBin["shirabe"] = "sb"
installExt = @["nim"]

task bench, "Runs the corpus benchmark (needs SHIRABE_CORPUS and rg)":
  exec "nim c -r -d:release tests/bench.nim"

# Dependencies

requires "nim >= 2.0.10"
requires "reni >= 0.4.0"
