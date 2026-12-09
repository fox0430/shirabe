## Rules loaded from one ignore file.

import std/options
import ./glob

type
  IgnoreMatch* = enum
    imNone ## No pattern matched the path
    imIgnored ## The last matching pattern excludes the path
    imWhitelisted ## The last matching pattern re-includes the path
    imUndecided ## The path's matcher work ran out before the patterns decided it

  IgnoreRules* = object ## Parsed patterns of one file, in file order.
    patterns*: seq[IgnorePattern]
    compiled: bool ## `compile` has filled in the fields below
    bound: WorkBound ## `workBound` of the patterns
    pathMachine: RuleMachine ## The anchored patterns, read from `start`
    nameMachine: RuleMachine ## The others, read from the last component
    inMachine: seq[bool] ## Which patterns a machine decides

const maxPathWork = 64 * 1024 * 1024
  ## Most matcher steps one path may take over all the ignore files that
  ## apply to it, so hostile rules cannot hold up one path. A path that runs
  ## out is left undecided.

when defined(shirabeTestHooks):
  var pathWorkLimit* {.threadvar.}: int
    ## Lowers `maxPathWork` for tests; zero keeps the built-in limit.

proc pathWork*(): int {.inline.} =
  when defined(shirabeTestHooks):
    if pathWorkLimit > 0: pathWorkLimit else: maxPathWork
  else:
    maxPathWork

proc parseIgnoreRules*(content: string): IgnoreRules =
  IgnoreRules(patterns: parseIgnoreFile(content))

proc parseIgnoreRulesAtMost*(
    content: string,
    limit: int,
    maxLineBytes: int,
    tooLongLines: var int,
    maxRuleBytes: int,
    ruleBytes: var int,
): Option[IgnoreRules] =
  ## Parses an ignore file unless it holds more than `limit` rules or its
  ## rule lines come to more than `maxRuleBytes`, summed in `ruleBytes`, as
  ## `parseIgnoreFileAtMost` counts them. Lines longer than `maxLineBytes`
  ## are skipped and counted in `tooLongLines`.
  var rules: IgnoreRules
  if parseIgnoreFileAtMost(
    content, limit, rules.patterns, maxLineBytes, tooLongLines, maxRuleBytes, ruleBytes
  ):
    some(rules)
  else:
    none(IgnoreRules)

proc parseIgnoreRulesAtMost*(
    content: string, limit: int, maxLineBytes: int, tooLongLines: var int
): Option[IgnoreRules] =
  ## Parses an ignore file unless it holds more than `limit` rules. Lines
  ## longer than `maxLineBytes` are skipped and counted in `tooLongLines`.
  var ruleBytes = 0
  parseIgnoreRulesAtMost(
    content, limit, maxLineBytes, tooLongLines, high(int), ruleBytes
  )

proc parseIgnoreRulesAtMost*(content: string, limit: int): Option[IgnoreRules] =
  ## Parses an ignore file unless it holds more than `limit` rules.
  var tooLongLines = 0
  parseIgnoreRulesAtMost(content, limit, high(int), tooLongLines)

proc len*(rules: IgnoreRules): int =
  rules.patterns.len

proc compile*(rules: var IgnoreRules) =
  ## Compiles every pattern, as `compile` does one, finds the rules'
  ## `workBound` and builds their machines: done once the rules are kept,
  ## so rules dropped over a limit cost no more than their parse.
  for pattern in rules.patterns.mitems:
    pattern.compile
  rules.bound = WorkBound()
  for pattern in rules.patterns:
    rules.bound += pattern.workBound
  rules.pathMachine = buildMachine(rules.patterns, anchored = true)
  rules.nameMachine = buildMachine(rules.patterns, anchored = false)
  rules.inMachine = newSeq[bool](rules.patterns.len)
  for k in rules.pathMachine.patternIndices:
    rules.inMachine[k] = true
  for k in rules.nameMachine.patternIndices:
    rules.inMachine[k] = true
  rules.compiled = true

proc matcherBytes*(rules: IgnoreRules): int =
  ## The sum of `matcherBytes` over the patterns.
  for pattern in rules.patterns:
    result += pattern.matcherBytes

proc workBound*(rules: IgnoreRules): WorkBound =
  ## The sum of `workBound` over the patterns, a bound on what `match`
  ## charges.
  if rules.compiled:
    return rules.bound
  for pattern in rules.patterns:
    result += pattern.workBound

proc isCompiled*(rules: IgnoreRules): bool {.inline.} =
  rules.compiled

proc match*(
    rules: ptr IgnoreRules,
    path: string,
    isDir: bool,
    work: var int,
    start = 0,
    nameAt = -1,
): IgnoreMatch =
  ## Returns the verdict of the last pattern that matches. `path` is
  ## slash-separated and relative to the directory of the ignore file. A
  ## pointer is taken so that a walker can ask about a loaded file without
  ## copying its patterns. `work` is the remaining matcher work for this
  ## path, shared by the caller across the files that apply to it. The
  ## patterns are tried from the last, so when `work` runs out before one
  ## decides the path, an earlier one could still match and the verdict is
  ## `imUndecided`. With `start`, only `path[start .. ^1]` is matched, as if
  ## it were the whole path; it must follow a `/` or begin the path.
  ## `nameAt` is where the last component of `path` begins, as `nameStart`
  ## gives it; a caller matching one path against many files finds it once.
  ## A negative value has it found here.
  if rules == nil or rules[].patterns.len == 0:
    return imNone
  assert start == 0 or (start in 1 .. path.len and path[start - 1] == '/')
  # The last `/` is at or after `start - 1`, so the last component of the
  # tail begins where that of the whole path does.
  let nameAt =
    if nameAt < 0:
      nameStart(path)
    else:
      nameAt
  for k in countdown(rules[].patterns.high, 0):
    if work <= 0:
      return imUndecided
    case rules[].patterns[k].matchWithin(path, nameAt, isDir, work, start)
    of mvYes:
      return if rules[].patterns[k].negated: imWhitelisted else: imIgnored
    of mvOutOfWork:
      return imUndecided
    of mvNo:
      discard
  imNone

when defined(shirabeTestHooks):
  var machinesOff* {.threadvar.}: bool
    ## Makes `matchDecided` try the patterns one by one, as `match` does,
    ## so tests can compare.

proc matchDecided*(
    rules: ptr IgnoreRules, path: string, isDir: bool, start = 0, nameAt = -1
): IgnoreMatch =
  ## As `match` for a path whose work cannot run out over the files that
  ## apply to it, as their `workBound` tells, so none is counted. The
  ## machines decide the patterns in them, each in one pass over the path,
  ## and the others are tried from the last as `match` tries them, down to
  ## the last pattern a machine found.
  if rules == nil or rules[].patterns.len == 0:
    return imNone
  let nameAt =
    if nameAt < 0:
      nameStart(path)
    else:
      nameAt
  var work = high(int)
  if not rules[].compiled:
    return match(rules, path, isDir, work, start, nameAt)
  # A machine runs only when none of its patterns would be turned down for
  # passing the matcher's limit; otherwise they are tried one by one.
  var usePath =
    not rules[].pathMachine.isEmpty and rules[].pathMachine.fits(path.len - start)
  var useName =
    not rules[].nameMachine.isEmpty and rules[].nameMachine.fits(path.len - nameAt)
  when defined(shirabeTestHooks):
    if machinesOff:
      usePath = false
      useName = false
  var best = -1
  if usePath:
    best = rules[].pathMachine.runMachine(path, start, isDir)
  if useName:
    best = max(best, rules[].nameMachine.runMachine(path, nameAt, isDir))
  for k in countdown(rules[].patterns.high, best + 1):
    let pattern = rules[].patterns[k].addr
    let decided = rules[].inMachine[k] and (if pattern.anchored: usePath else: useName)
    if not decided and pattern[].matchWithin(path, nameAt, isDir, work, start) == mvYes:
      return if pattern.negated: imWhitelisted else: imIgnored
  if best >= 0:
    return if rules[].patterns[best].negated: imWhitelisted else: imIgnored
  imNone

proc match*(rules: ptr IgnoreRules, path: string, isDir: bool): IgnoreMatch =
  var work = pathWork()
  match(rules, path, isDir, work)

proc match*(
    rules: IgnoreRules, path: string, isDir: bool, work: var int, start = 0
): IgnoreMatch =
  match(unsafeAddr rules, path, isDir, work, start)

proc match*(rules: IgnoreRules, path: string, isDir: bool): IgnoreMatch =
  var work = pathWork()
  match(unsafeAddr rules, path, isDir, work)
