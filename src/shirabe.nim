## Gitignore-aware recursive file listing and grep.
##
## The facade exports the handle API: a pool, the runs started on it, the
## options they take and the results they hand over. The lower-level walk and
## searcher stay in their own modules.

import shirabe/[diagnostic, matcher, pool, searcher, walk]
import shirabe/ignore/stack

export
  # Options, results and states, with their enum values
  matcher.CaseMode,
  matcher.SearchOptions,
  matcher.PatternError,
  pool.Pool,
  pool.FilesRun,
  pool.SearchRun,
  pool.RunState,
  diagnostic.Diagnostic,
  diagnostic.DiagnosticKind,
  diagnostic.`$`,
  pool.FileHits,
  searcher.LineHit,
  searcher.truncated,
  searcher.LineEnd,
  walk.WalkOptions,
  walk.GlobError,
  stack.IgnoreSource,
  stack.allIgnoreSources,
  # Entry points
  pool.newPool,
  pool.startFiles,
  pool.startSearch,
  walk.defaultWalkOptions,
  # Run handles
  pool.take,
  pool.wait,
  pool.state,
  pool.refused,
  pool.diagnostics,
  pool.warnings,
  pool.stop,
  pool.settle

when isMainModule:
  import shirabe/cli
  cli.main()
