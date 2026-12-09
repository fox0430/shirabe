## Pins what the lower-level modules re-export.
##
## `walk` and `searcher` export what their own signatures name, and `pool`
## exports nothing of theirs, so a module path below the facade does not hand
## out the walk team, the ignore stack or reni's types.

from shirabe/pool import nil
from shirabe/searcher import nil
from shirabe/walk import nil

const moduleSurfaceChecked* = true
  ## Lets an importing test show that the checks in this module ran.

static:
  doAssert declared(pool.newPool)
  doAssert not declared(pool.walkFiles)
  doAssert not declared(pool.WalkTeam)
  doAssert not declared(pool.Searcher)
  doAssert not declared(pool.newMatcher)
  doAssert not declared(pool.IgnoreStack)

  doAssert declared(searcher.searchFile)
  doAssert declared(searcher.SearchOptions)
  doAssert declared(searcher.CaseMode)
  doAssert declared(searcher.PatternError)
  doAssert declared(searcher.WalkSignal)
  doAssert declared(searcher.Diagnostic)
  doAssert declared(searcher.DiagnosticKind)
  doAssert not declared(searcher.Matcher)
  doAssert not declared(searcher.newMatcher)
  doAssert not declared(searcher.Span)
  doAssert not declared(searcher.RegexLimitError)
  doAssert not declared(searcher.walkFiles)
  doAssert not declared(searcher.WalkTeam)

  doAssert declared(walk.walkFiles)
  doAssert declared(walk.IgnoreSource)
  doAssert declared(walk.allIgnoreSources)
  doAssert declared(walk.EnvLookup)
  doAssert declared(walk.GlobalRules)
  doAssert declared(walk.loadGlobalRules)
  doAssert declared(walk.initGlobalRules)
  doAssert declared(walk.rules)
  doAssert declared(walk.IgnoreWarning)
  doAssert declared(walk.Diagnostic)
  doAssert declared(walk.DiagnosticKind)
  doAssert not declared(walk.IgnoreStack)
  doAssert not declared(walk.newIgnoreStack)
  doAssert not declared(walk.freeIgnoreArena)
  doAssert not declared(walk.IgnoreRules)
  doAssert not declared(walk.parseIgnoreRules)
