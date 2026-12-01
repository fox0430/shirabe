## Rules loaded from one ignore file.

import std/options
import ./glob

type
  IgnoreMatch* = enum
    imNone ## No pattern matched the path
    imIgnored ## The last matching pattern excludes the path
    imWhitelisted ## The last matching pattern re-includes the path

  IgnoreRules* = object ## Parsed patterns of one file, in file order.
    patterns*: seq[IgnorePattern]

proc parseIgnoreRules*(content: string): IgnoreRules =
  IgnoreRules(patterns: parseIgnoreFile(content))

proc parseIgnoreRulesAtMost*(content: string, limit: int): Option[IgnoreRules] =
  ## Parses an ignore file unless it holds more than `limit` rules.
  var rules: IgnoreRules
  if parseIgnoreFileAtMost(content, limit, rules.patterns):
    some(rules)
  else:
    none(IgnoreRules)

proc len*(rules: IgnoreRules): int =
  rules.patterns.len

proc match*(rules: ptr IgnoreRules, path: string, isDir: bool): IgnoreMatch =
  ## Returns the verdict of the last pattern that matches. `path` is
  ## slash-separated and relative to the directory of the ignore file. A
  ## pointer is taken so that a walker can ask about a loaded file without
  ## copying its patterns.
  if rules == nil:
    return imNone
  for pattern in rules[].patterns:
    if pattern.matches(path, isDir):
      result = if pattern.negated: imWhitelisted else: imIgnored

proc match*(rules: IgnoreRules, path: string, isDir: bool): IgnoreMatch =
  match(unsafeAddr rules, path, isDir)
