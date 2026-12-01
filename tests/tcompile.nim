## Keeps every module compiling under `nimble test`, including ones that
## no behavior test imports yet.

{.warning[UnusedImport]: off.}
import shirabe
import shirabe/[cli, matcher, pool, searcher, walk]
import shirabe/ignore/[gitconfig, glob, globset, stack]
