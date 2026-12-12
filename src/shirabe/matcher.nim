## Compiles search options into reni and runs one search step over a buffer.
##
## A `Matcher` owns reni's compiled pattern and its scratch context. Both
## carry reference counts and mutable buffers, so a matcher belongs to the
## thread that made it: a worker that searches builds its own, and no matcher
## crosses a thread boundary.

import std/options
import reni

export Span, RegexLimitError

const defaultMaxLineBytes* = 512
  ## `SearchOptions.maxLineBytes` when the caller leaves it unset.

type
  CaseMode* = enum
    cmSensitive
    cmInsensitive
    cmSmart

  SearchOptions* = object
    pattern*: string
    fixed*: bool ## Read the pattern as a literal string (`-F`)
    caseMode*: CaseMode
    crlf*: bool
      ## A line may end with `\r\n`: its last `\r` is not part of the line,
      ## so `$` matches before it and `.` does not match it. The pattern may
      ## not spell a `\r` on its own then (a literal, an escape, or a class
      ## of only `\r` and `\n`); `newMatcher` raises `PatternError`. A class
      ## with other members, such as `[a\r]`, is taken and matches a `\r`
      ## inside a line.
    maxHits*: int
      ## Hits a search run keeps; a hit past them stops the run and reports
      ## the cut. Zero means no limit. `startSearch` reads it; a `Searcher`
      ## does not, and `searchFile` takes its own `maxHits`.
    maxLineBytes*: int = defaultMaxLineBytes
      ## Cap of a hit's text; zero or less means `defaultMaxLineBytes`.
    countLines*: bool
      ## Count each file's matching lines instead of adding a hit for each:
      ## a search run hands over one group without lines for a file that
      ## matched, with the number in `count`, and a `Searcher` adds no hits
      ## and counts them in `hitsProduced`. `maxHits` and a `Searcher`'s
      ## `maxHits` still count lines.

  PatternError* = object of CatchableError

  Matcher* = object
    ## Built by `newMatcher`; `find` raises `ValueError` on a zero `Matcher`.
    regex: Regex
    ctx: MatchContext
    match: Match

const regexMetachars =
  {'\\', '*', '+', '?', '.', '(', ')', '[', ']', '{', '}', '|', '^', '$'}
  ## Bytes that mean something to reni outside a bracket class.

proc defaultSearchOptions*(pattern = ""): SearchOptions =
  SearchOptions(pattern: pattern)

proc textCap*(options: SearchOptions): int =
  ## The cap for a hit's text: `maxLineBytes` when it is positive, otherwise
  ## `defaultMaxLineBytes`. A `var` declaration leaves the field at zero.
  if options.maxLineBytes > 0: options.maxLineBytes else: defaultMaxLineBytes

proc compileFlags(options: SearchOptions): RegexFlags =
  ## `rfSmartCase` and `rfWordBeginEnd` always go together: without the
  ## latter, the former reads `\<` and `\>` as the literals `<` and `>`.
  result = {rfLineMode, rfWordBeginEnd}
  if options.crlf:
    result.incl rfCrlf
  case options.caseMode
  of cmSensitive:
    discard
  of cmInsensitive:
    result.incl rfIgnoreCase
  of cmSmart:
    result.incl rfSmartCase

proc literalPattern(options: SearchOptions): string =
  ## Escapes a fixed pattern into the literal it should match. reni's line
  ## mode scans literals with memmem, so no separate search path is needed.
  for ch in options.pattern:
    if ch == '\r' and options.crlf:
      raise newException(PatternError, "the literal \"\\r\" is not allowed in a regex")
    if ch == '\n':
      raise newException(PatternError, "the literal \"\\n\" is not allowed in a regex")
    if ch in regexMetachars:
      result.add '\\'
    result.add ch

proc newMatcher*(options: SearchOptions): Matcher {.raises: [PatternError], gcsafe.} =
  ## The pattern is matched one line at a time: a match never holds a `\n`,
  ## `^` and `\A` hold at a line's start, and `$`, `\z` and `\Z` at its end.
  ## A pattern that spells a newline, raw or as `\n`, one that spells a `\r`
  ## under `crlf`, or one that reni cannot compile raises `PatternError`.
  let pattern =
    if options.fixed:
      literalPattern(options)
    else:
      options.pattern
  # reni keeps a module-level `char` as the data pointer of an empty
  # subject. It is only ever read, so a search can run on a worker; the
  # compiler cannot prove that by itself.
  {.cast(gcsafe).}:
    try:
      # The inferred effects include Exception, which older Nim (2.0, 2.2.0) does
      # not let a handler for Exception take off the list.
      {.cast(raises: [CatchableError]).}:
        result.regex = re(pattern, compileFlags(options))
    except CatchableError as error:
      # reni reports a bad pattern as RegexError, but a table lookup on a
      # malformed reference can surface as KeyError; all of them mean the
      # pattern is unusable.
      raise newException(PatternError, error.msg)
    result.ctx = newMatchContext(result.regex.captureCount)

proc find*(matcher: var Matcher, subject: string, start = 0): Option[Span] {.gcsafe.} =
  ## Searches `subject` from `start` for the pattern. Raises
  ## `RegexLimitError` when the pattern runs past its step limit on this
  ## subject, and `ValueError` when `start` is outside `0 .. subject.len` or
  ## when `matcher` was not built by `newMatcher`.
  if matcher.ctx == nil:
    raise newException(ValueError, "the matcher is not initialized")
  # The cast covers the same reni global as in `newMatcher`.
  {.cast(gcsafe).}:
    if searchIntoCtx(matcher.ctx, subject, matcher.regex, matcher.match, start = start):
      result = some(matcher.match.boundaries[0])
    else:
      result = none(Span)
