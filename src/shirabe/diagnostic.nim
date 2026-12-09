## What a walk or a search reports about a path or a setting it could not use
## while it went on with the rest.

type
  DiagnosticKind* = enum
    dkFailure ## A path, an ignore file or a setting that could not be read or used
    dkBrokenLink
      ## A followed link whose target does not exist, a path through a file
      ## or a name too long included, or a chain of links that never ends or
      ## is too long for the OS to resolve; nothing there can be opened
    dkLoop ## A followed link to a directory the walk is already inside

  Diagnostic* = object
    kind*: DiagnosticKind
    message*: string ## As rg words it

proc `$`*(d: Diagnostic): string =
  d.message

proc add*(diagnostics: var seq[Diagnostic], message: sink string) =
  ## Adds a `dkFailure`.
  diagnostics.add Diagnostic(kind: dkFailure, message: message)

proc add*(
    diagnostics: var seq[Diagnostic], kind: DiagnosticKind, message: sink string
) =
  diagnostics.add Diagnostic(kind: kind, message: message)
