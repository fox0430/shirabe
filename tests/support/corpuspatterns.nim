## The patterns the real-corpus comparison and the benchmark share.
##
## Each one means the same in reni and rg, and has at most about 200,000
## matching lines in `~/git`, since rg's JSON carries every one of them.

import shirabe/searcher
import ./rgsearch

const corpusCases* = [
  # Words and anchors
  RgCase(pattern: "TODO"),
  RgCase(pattern: "\\bproc\\b"),
  RgCase(pattern: "^import "),
  RgCase(pattern: "[Ee]rror:"),
  RgCase(pattern: "\\d{4}-\\d{2}-\\d{2}"),
  RgCase(pattern: "\\<self\\>"),
  RgCase(pattern: "^#\\s*include"),
  RgCase(pattern: "\\bfn\\b"),
  RgCase(pattern: "\\t$"),
  RgCase(pattern: "\\s+$"),
  # Case
  RgCase(pattern: "(?i)license"),
  RgCase(pattern: "copyright", caseMode: cmInsensitive),
  RgCase(pattern: "Copyright", caseMode: cmSmart),
  RgCase(pattern: "todo", caseMode: cmSmart),
  RgCase(pattern: "\\bgrep\\b", caseMode: cmInsensitive),
  # Fixed strings
  RgCase(pattern: "a.b", fixed: true),
  RgCase(pattern: "todo:", fixed: true, caseMode: cmInsensitive),
  # Beyond ASCII
  RgCase(pattern: "日本"),
  RgCase(pattern: "é"),
  RgCase(pattern: "\\p{Greek}"),
  RgCase(pattern: "[α-ω]+"),
  # CRLF line ends
  RgCase(pattern: "</\\w+>$", crlf: true),
  RgCase(pattern: "\\b(true|false)\\s*$", crlf: true),
  RgCase(pattern: "\\bend$", crlf: true),
  RgCase(pattern: "^\\s*todo", caseMode: cmInsensitive, crlf: true),
]
