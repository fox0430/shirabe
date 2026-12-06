# shirabe

A Nim library for recursive file listing and grep that honors gitignore files.

It lists and searches a tree the way [ripgrep](https://github.com/BurntSushi/ripgrep)
does, on its own threads, and hands results over without blocking the caller.
Patterns are read by [reni](https://github.com/fox0430/reni), an
Oniguruma-compatible regex engine, so no external tools are needed.

## Features

- `.gitignore`, `.git/info/exclude`, the global git ignore file, `.ignore` and
  `.rgignore`; the git ones apply only inside a git repository
- Ignore files the caller names, as rg's and fd's `--ignore-file` take them
- The global ignore file is found as git finds it, from `core.excludesFile` in
  the system and global git config, honoring `GIT_CONFIG_SYSTEM`,
  `GIT_CONFIG_NOSYSTEM` and `GIT_CONFIG_GLOBAL`; includes and the repository's
  config are not read. The system config is `/etc/gitconfig` unless
  `GIT_CONFIG_SYSTEM` names another; on Windows, only a named one is read
- A parallel walk and a parallel search, or a sorted run on one thread
- Regex or literal patterns, case-insensitive and smart-case matching, CRLF lines
- Hidden files are skipped by default, and a symlink below the root is not
  listed
- A search stops at the first chunk with a NUL byte, keeping the earlier hits
  and marking the stop as rg warns of it; UTF-16 with a BOM is decoded
- Limits on files, hits and line text; an oversized ignore file, config or
  line is reported instead of read whole
- Runs can be stopped at any time with `stop`

The regex syntax is Oniguruma's; patterns are matched one line at a time, so a
pattern cannot match a newline or, under `crlf`, a `\r`.

## Known differences

Where rg and git differ in ignore rules, shirabe mostly follows git. Besides
the config files left unread (see Features) and the glob limits (see Options):

- Ignore patterns are matched case-sensitively, as in rg, even where git's
  `core.ignorecase` is on (the default on macOS and Windows).
- An ignore file line longer than 4 KiB is skipped with a warning; git has no
  such limit. A path whose matching runs out of its work budget is treated as
  matching no ignore rule, so a directory a rule such as `node_modules/` would
  prune may be walked. The first such path of a walk is reported.
- The patterns of `ignoreFilePaths` (the CLI's `--ignore-file`) count from the
  root; rg and fd count them from the process's current directory. The two
  agree when no `PATH` is given or it is `.`, and on patterns with no `/`
  other than a trailing one, such as `*.log` or `node_modules/`.
- A relative `core.excludesFile`, `GIT_CONFIG_SYSTEM` or `GIT_CONFIG_GLOBAL` is
  resolved from the process's current directory; git resolves it from the top
  of its working tree. rg resolves `core.excludesFile` as shirabe does.
- A `core.excludesFile` starting with `~user/` or `%(prefix)/`, or with `~`
  when no home directory is set, is not expanded. No global ignore file is
  read then, and a warning says so. git expands them, and stops with an
  error on a `~` form it cannot expand.
- An `:(optional)` `core.excludesFile` that cannot be checked (a directory on
  its path denies access, say) is taken as missing, and git's default ignore
  file (`$XDG_CONFIG_HOME/git/ignore` or `~/.config/git/ignore`) is read
  instead. git stops with an error, and rg reads no global ignore file.
- On Windows, a file name holding an unpaired UTF-16 surrogate is listed with
  U+FFFD in its place. That name may name no file, or another file that
  already has it.
- The CLI does not escape control characters in paths, lines or messages, as
  rg does; git always quotes such paths.

## Requirements

- Nim >= 2.0.10, with threads on (the default) for the pool. Importing the
  pool with `--threads:off`, even through `pkg/shirabe`, fails to compile;
  `walkFiles` and `Searcher.searchFile` still work.
- For the parallel runs, ORC (the default) or ARC: workers allocate the paths
  and hits that the caller frees, since the heap is shared across threads.
  Importing the pool under another memory manager, even through `pkg/shirabe`,
  fails to compile; `walkFiles` and `Searcher.searchFile` still work.

Developed on Linux; CI also runs the tests on Windows and macOS.

## Installation

```sh
nimble install shirabe
```

Or add it to your `.nimble` dependencies:

```nim
requires "shirabe >= 0.1.0"
```

## Public API

`import pkg/shirabe` exports the handle API: `Pool`, `FilesRun`,
`SearchRun`, `RunState`, `WalkOptions`, `SearchOptions`, `CaseMode`,
`FileHits`, `LineHit`, `LineEnd`, `PatternError`, `GlobError`, `IgnoreSource`,
`allIgnoreSources`, `defaultWalkOptions`, `newPool`, `startFiles`,
`startSearch` and the handle operations `take`, `wait`, `state`,
`diagnostics`, `warnings`, `stop` and `settle`. The lower-level `walkFiles` and
`Searcher.searchFile` stay in `pkg/shirabe/walk` and `pkg/shirabe/searcher`;
they run on the calling thread.

## Usage

### List files

```nim
import pkg/shirabe

let pool = newPool(4) # Keep one for the life of the process.
var run = startFiles(pool, ".", defaultWalkOptions(), maxFiles = 100_000)
while true:
  let paths = run.take(1000) # Never blocks.
  for path in paths:
    echo path
  if paths.len == 0:
    if run.state() != rsRunning:
      break
    run.wait() # Until more paths or the end: about 1 ms at most (15 on Windows).
for message in run.warnings():
  stderr.writeLine "warning: " & message
for message in run.diagnostics():
  stderr.writeLine message
```

### Search

```nim
import pkg/shirabe

let pool = newPool(4)
try:
  var run = startSearch(
    pool,
    ".",
    defaultWalkOptions(),
    SearchOptions(pattern: "todo", caseMode: cmSmart, maxHits: 100_000),
  )
  while true:
    # Up to 1000 lines in groups of one file; a group without lines, such as
    # a count under `countLines`, counts as one.
    let groups = run.take(1000)
    for group in groups:
      for hit in group.lines:
        echo group.path, ":", hit.line, ":", hit.column, ": ", hit.text
      if group.binaryStop:
        # The file's hits came before a NUL, where its search stopped.
        echo group.path, ": binary from offset ", group.nulOffset
    if groups.len == 0:
      if run.state() != rsRunning:
        break
      run.wait()
  # Read warnings and diagnostics as in the example above.
except PatternError as error:
  stderr.writeLine error.msg
```

The library's root must be a directory; anything else is reported in
`diagnostics`. Paths are relative to the root and use the OS's separators.

A symlink or special file below the root is neither listed nor followed, and a
directory must stay readable while it is walked or searched. On POSIX, a
directory or file replaced by a link as it is entered or searched is refused.
Windows checks the directory it enters and the file it opens, though a link
swapped in for a parent can still be followed; an AF_UNIX socket or a WSL-made
FIFO or device is skipped, and a cloud placeholder such as a OneDrive file is
searched for its data.

A run cannot be copied and stops when its handle is destroyed, so take all the
results before dropping it. The result queue is bounded: when it is full,
workers wait for `take`. If you need no more results, call `stop` or drop the
handle. After `stop` or a cut, `settle` waits up to a timeout in milliseconds
for the jobs still at work, so `diagnostics` and `warnings` keep their
messages, and tells whether they all ended; `settle(high(int))` waits until
they do.

A search hands its hits over in groups of one file: a `FileHits` holds the
file's `path`, its matching lines in `lines` and their number in `count`. A file
may come in several groups in a row, as a long one goes over in parts and
`take` splits a group at its limit, so a group whose `path` differs from the
one before starts the next file. `take` counts lines, and a group without lines
as one. A file whose search stopped at a NUL after a match ends with a group
that sets `binaryStop`, with the NUL's offset in `nulOffset`; it may hold no
lines. With `countLines`, a file that matched hands over one group without
lines instead, with its number of matching lines in `count`.

A `LineHit` is one matching line. `line` is 1-based; `column` is the 0-based
byte offset of the first match. `text` is cut to `maxLineBytes` (512 by
default), with `truncated` set and `textStart` giving its offset in the line.
In a UTF-16 file, `column` and `textStart` count bytes of the line decoded to
UTF-8. `ending` is `leLf`, `leNone` at the end of the file, or under `crlf`
`leCrLf` or `leCr`; `text` leaves out the `\r`.

`state` is `rsRunning` while results are left to take, even if the work is done;
after that it is `rsDone`, `rsCut` (a limit was reached) or `rsStopped`.
`rsDone` does not mean the result is complete: check `diagnostics` for what
could not be read or why a run could not start. `warnings` lists problems that
leave the result complete, such as an unreadable ignore file, though files its
rules would drop may then appear.

An ignore file over 8 MiB or a git config over 1 MiB is a warning: it is
skipped and the run carries on. So is an ignore file that would take the rules
in effect on a path past 64 MiB of rule lines (blank lines and comments do
not count), a million rules or 16 KiB of
wildcard patterns (patterns a plain compare decides, such as `foo`, `*.o` or
`build*`, do not count); the limit is per path, so a walk lists the same files
on any number of threads. A line over 16 MiB is a diagnostic, and the rest of
that file is skipped. A run keeps at most 1000 warnings and 1000 diagnostics.

### Options

Start from `defaultWalkOptions()` or a `WalkOptions(...)` constructor; both
enable every ignore file. Zero-filled storage (a `var` declaration, an
unassigned `result`, an array element) honors no ignore file.

| `WalkOptions` | Default | Meaning |
| --- | --- | --- |
| `hidden` | `false` | Also walk hidden files and directories: dot names, and on Windows those with the hidden attribute |
| `ignoreFiles` | `allIgnoreSources` | Ignore files to honor: a set of `isGit`, `isGitExclude`, `isGitGlobal` and `isDotIgnore` |
| `sorted` | `false` | Walk in the order of rg's `--sort path`, on one thread |
| `globs` | `@[]` | Paths to include, or with a leading `!` exclude, as rg's `--glob` takes them |
| `ignoreFilePaths` | `@[]` | More gitignore files to honor, as rg's and fd's `--ignore-file` take them |

`globs` are gitignore patterns matched against the path relative to the root;
the last match decides, ahead of the ignore files and the hidden flag. Once any
glob includes paths, a file no glob matches is dropped, while a directory no
glob matches is left to the ignore files and the hidden flag:
`@["*.nim", "!vendor"]` lists the Nim files outside `vendor` and outside the
ignored directories. An included path is walked even if an ignore file drops
it, as in rg. Unlike rg, `{a,b}` groups may expand one glob to at most 65536
patterns holding at most 4 MiB of text. A pattern longer than 4 KiB, a merged
trie of more than 262144 nodes, and all globs together passing 4 MiB or 65536
patterns are refused too. A path whose glob matching runs out of its work
budget is left to the ignore files and the hidden flag. A glob rg would refuse
(an unclosed `[` or `{`, a reversed range, invalid UTF-8) makes `startFiles`
and `startSearch` raise `GlobError` before any work starts.

`ignoreFilePaths` apply whatever `ignoreFiles` holds, in and out of
repositories, and their patterns count from the root. Every other ignore file
wins over them, and a later one wins over an earlier one; `globs` and the
hidden flag treat their rules as those of any ignore file. A relative path is
resolved from the process's current directory when the walk starts, and `~`
is not expanded. A FIFO or a device is read like a file, so `<(...)` and
`/dev/null` work. A file that cannot be read, a missing one included, is a
warning. The CLI reads none of them for a file `PATH` or standard input.
Every path counts them first against the limits above.

| `SearchOptions` | Default | Meaning |
| --- | --- | --- |
| `pattern` | `""` | Regex, or literal text with `fixed` |
| `fixed` | `false` | Read `pattern` as literal text |
| `caseMode` | `cmSensitive` | `cmSensitive`, `cmInsensitive` or `cmSmart` |
| `crlf` | `false` | `$` matches before a line-final `\r`, and `.` does not match it |
| `maxHits` | `0` | Most hits the run keeps; zero means no limit |
| `maxLineBytes` | `512` | Most bytes of a line kept in a hit's `text`; not a read limit |
| `countLines` | `false` | Hand over one count per file instead of its lines; `maxHits` still counts lines |

`maxFiles` of `startFiles` limits the paths; zero means no limit.

## Command line

Installing the package also builds a small CLI to compare it with rg. Its
`--column` is 1-based. As in rg, line numbers show by default when standard
output is a terminal, unless only standard input is searched; `-n` forces them
and `-N` turns them off. Exit codes are rg's: 0 when something was found, 1
when nothing was, 2 on an error, including one that left the result incomplete.

Unlike the library, it also takes a single file as PATH and searches it past
NUL bytes. A file that is binary from the start prints a note about its
matches instead of its lines; any other binary file ends with that note.
Standard input is searched for a PATH of `-`, or with no PATH when standard
input is a file, a FIFO or a socket (on Windows a file or a pipe other than an
MSYS2 or Cygwin terminal).

```sh
sb --files src
sb --files -g '*.nim' -g '!tests' .
sb -n -S 'proc \w+' src
sb --help
```

## Development

```sh
nimble test
SHIRABE_CORPUS=$HOME/src nimble bench # Needs rg and a large tree.
```

Some tests compare with `rg` (checked with 16.0.0) and `git`; those comparisons
are skipped when the tool is missing.

## License

MIT
