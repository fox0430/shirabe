## Lets tests check diagnostics by their text, as they did when diagnostics
## were strings.

import std/strutils
import shirabe/diagnostic

export diagnostic

proc contains*(d: Diagnostic, part: string): bool =
  part in d.message

proc startsWith*(d: Diagnostic, prefix: string): bool =
  d.message.startsWith(prefix)

proc `==`*(a: openArray[Diagnostic], b: openArray[string]): bool =
  if a.len != b.len:
    return false
  for i in 0 ..< a.len:
    if a[i].message != b[i]:
      return false
  true

proc messages*(a: openArray[Diagnostic]): seq[string] =
  for d in a:
    result.add d.message

proc `==`*(d: Diagnostic, text: string): bool =
  d.message == text

proc `<`*(a, b: Diagnostic): bool =
  ## By text, so `sorted` orders them as it ordered strings.
  a.message < b.message
