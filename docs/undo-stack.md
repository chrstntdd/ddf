# Undo stack

`ddf` moves files and directories out of the way with one `rename(2)`, so a discard takes the same time for one byte or one million files. Every discard is recorded, and anything discarded can be restored for 3 days. After 3 days, ddf deletes it in the background.

ddf serves two users. A person at a terminal, and an agent that runs `ddf` without a TTY. Defaults must not destroy data, must not block on input, and must ask little of either user in the common case.

This document is the design. `ddf --help` and `ddf <command> --help` are the reference for commands, options and exit codes.

## Contract

- A discard is a `rename` into a graveyard on the same filesystem. It never copies.
- A discarded item stays restorable for **3 days**. After that, ddf deletes it. Retention is not configurable in v1.
- An item expires whole or not at all. ddf never shows a partly deleted item as restorable.
- The graveyard is never in `$TMPDIR`. OS temp cleaners delete files one at a time by their own timestamps, so they gut a discarded directory long before the directory itself looks old. On Linux, `/tmp` is often tmpfs, so a rename into it fails with `EXDEV`.
- Every action is an event in an append-only log. The log keeps the history after the files are gone.

## Store

A store is one directory that holds a log and a graveyard:

```
<root>/
  ddf.db                      SQLite event log
  graveyard/
    <item_id>/<basename>      one discarded item, original name kept
    .purging/<item_id>/       items claimed for deletion
    .gc.lock                  lockf target, one GC at a time
```

ddf uses exactly one store:

1. `$DDF_HOME`, if set. A relative value is resolved against the current directory.
2. Otherwise the global store: `$XDG_DATA_HOME/ddf` if `XDG_DATA_HOME` is set, else `~/Library/Application Support/ddf` on macOS and `~/.local/share/ddf` elsewhere.

If the store is not writable, ddf fails and prints a hint. It never falls back to another location:

```
-- GRAVEYARD NOT WRITABLE

I cannot write to the graveyard at ~/.local/share/ddf:

    Operation not permitted

Hint: Point DDF_HOME at a writable directory on the same volume as your files:

    export DDF_HOME=$PWD/.ddf
```

When the store is `$DDF_HOME`, the discard summary names it: `discarded 2 items → .ddf (op 7f3a) · undo: ddf undo 7f3a`.

## Scope

`list`, and `purge` without targets, act on restorable items under the current directory. `--anywhere` drops that limit. `undo` without targets restores the newest operation in the whole store. Explicit targets of `undo` and `purge` resolve over the whole store.

## Event log

The log is the source of truth. ddf never updates or deletes a row. All state is derived from the events and a check of the filesystem.

```sql
CREATE TABLE ops (
  op_id TEXT NOT NULL PRIMARY KEY,  -- one per invocation
  cwd   TEXT NOT NULL,
  argv  TEXT NOT NULL               -- the command line, for display
);

CREATE TABLE events (
  seq     INTEGER PRIMARY KEY,
  ts      REAL    NOT NULL,   -- unix seconds, UTC
  op_id   TEXT    NOT NULL,   -- the invocation that wrote it
  item_id TEXT,               -- null for gc_ran
  kind    TEXT    NOT NULL,
  src     TEXT,               -- realpath(parent)/basename
  dest    TEXT,               -- absolute graveyard path
  detail  TEXT                -- free text: error message, sibling name, created parents
);
```

An op's first event writes its `ops` row. The working directory and command line are stored once per op, so a discard of n paths writes the command line once, not n times.

| kind | Written when |
|---|---|
| `discarded` | after a successful rename into the graveyard |
| `discard_failed` | a discard of one item fails |
| `restored` | after a successful rename out of the graveyard |
| `restore_failed` | a restore of one item fails |
| `purged` | GC or `purge` claimed the item for deletion |
| `observed_expired` | a read found the graveyard path missing; written once per item |
| `gc_ran` | a GC pass finished |

The database runs in WAL mode with `busy_timeout` of 5000 ms. `PRAGMA user_version = 2` marks the schema version. ddf refuses a log with a newer version.

Version 1 kept `cwd` and `argv` on every event. The first ddf that opens such a log migrates it under one `BEGIN IMMEDIATE` transaction: it copies each op's first `cwd` and `argv` into `ops`, then rebuilds `events` without those columns, keeping every `seq`. This rebuild is the one time ddf rewrites rows. The space the old copies used stays in the file for SQLite to reuse.

### Derived item status

The latest event of an item sets its status:

| Latest event | Status |
|---|---|
| `discarded` | restorable |
| `restored` | restored |
| `purged` | purged |
| `observed_expired` | expired |
| `restore_failed` | restorable |

A `discard_failed` item never becomes restorable. Only restorable items appear in `list`.

Before ddf trusts a restorable item, it checks that its graveyard path exists. If it does not, ddf appends `observed_expired` and treats the item as expired.

## Identifiers

- IDs are 16 lowercase hex characters from `/dev/urandom`. Operations and items share one ID space.
- Output shows the shortest unique prefix, at least 4 characters, as git does.
- A target argument resolves in this order:
  1. A unique ID prefix of an op or an item. An ambiguous prefix is an error that lists the candidates. An argument that contains `/`, or is `.` or `..`, is never an ID prefix, so `./cafe` names the path `cafe`.
  2. A path. ddf resolves it against the current directory and matches the original location. If the same path was discarded more than once, the newest restorable copy wins.

## Paths

- Subcommand names match exactly. `ddf pur` discards a path named `pur`. It never runs `purge`. `ddf ./undo` or `ddf -- undo` discards a path named `undo`.
- ddf strips trailing slashes from every argument. `ddf link/` discards the symlink `link`, never its target.
- ddf stores `src` as `realpath(parent) / basename`. The parent is fully resolved, so `/tmp` and `/private/tmp` match. The last component is kept as given, so a symlink is recorded as the link itself.
- ddf compares scope against `realpath(cwd)`.
- A path inside another path of the same discard moves with it, and a path named twice moves once. ddf compares the resolved paths, skips each covered one with a note (`skipped 'a/b': it moves with 'a'`), and leaves it out of the exit code. One discard of a tree is therefore one item, and undo puts it back whole.
- Output shows a path relative to the current directory when it is under it, and absolute otherwise. A trailing `/` marks a directory.

## Restore rules

- An operation restores its items parents first, so an operation written by an older ddf with a directory and a path inside it comes back as one tree.
- Missing parent directories are created. The output and the event `detail` name them: `restored a/b/c (created a/b)`.
- If the original path exists, the item is restored next to it as `<name>.restored-<first 8 chars of item_id>`:
  `restored src/foo.ts → src/foo.ts.restored-7f3a9c1e (original path exists)`
- A restore never replaces anything, an empty directory included. The move is one exclusive rename (`renamex_np` with `RENAME_EXCL` on macOS, `renameat2` with `RENAME_NOREPLACE` on Linux), so a path created after ddf looks is still safe. On a filesystem without the flag, ddf checks first and then renames.
- Items without a conflict are restored even when others in the same operation fail. Any failure exits 1.
- Two restores of one item at the same time: the second `rename` fails, and ddf reports `already restored`.

## Guard

A discard refuses these targets unless `-f` is given. ddf checks the resolved path:

| Target | Reason shown |
|---|---|
| `/` | it is the filesystem root |
| `$HOME` | it is your home directory |
| the current directory or one of its ancestors | it contains the current directory |
| `~/Desktop`, `~/Documents`, `~/Downloads`, `~/Library`, `~/Movies`, `~/Music`, `~/Pictures`, `~/Public`, `~/Applications`, `~/.ssh`, `~/.config`, `~/.local` | it is a top-level home directory |
| a directory that contains `.git` | it is a git repository root |
| the store root, or anything inside it | it is inside a ddf store |

```
-- PROTECTED PATH

I will not discard 'old-clone/' because it is a git repository root.

If you are sure, run:

    ddf -f old-clone/
```

The report suggests `ddf -f` for every reason except the filesystem root, the home directory and the store. For the store it points at `ddf purge --anywhere` instead.

A missing path is not a guard case, and `-f` does not skip it. ddf checks every path (exists, then the guard) before it moves any. If any path fails, ddf prints a report for each failure, moves nothing, and exits 1. A mistyped or old command word such as `ddf restore x` therefore never discards `x`. When the first argument is missing and has no `/`, its report says ddf read it as a path and lists the commands.

Once every path passes, ddf moves them in order. If a move then fails (another volume, a store that is not writable), the items already moved stay moved, ddf logs the failure, and exits 1.

## GC

- After a discard, if the store has no `gc_ran` event in the last 24 hours, ddf starts a detached copy of itself with `DDF_GC=1` and `DDF_HOME` set to the store root, and returns at once. `DDF_GC` is internal: with it set and no arguments, ddf runs one silent GC pass. With arguments, ddf ignores it, so a `DDF_GC` left in the environment never stops a discard.
- Only one GC runs per store. It takes an exclusive POSIX record lock (`lockf`) on `graveyard/.gc.lock`. A second GC that cannot get the lock exits at once.
- For each item older than 3 days (measured from its `discarded` event, never from file timestamps): rename `graveyard/<id>` to `graveyard/.purging/<id>`, append `purged`, then delete the tree.
- Anything left in `.purging/` after a crash is deleted by the next GC.
- An orphan is a `graveyard/<id>` directory with no `discarded` event, left by a crash between the rename and the log write. GC expires orphans by the directory's ctime and logs `purged` with `detail` `orphan`.
- A GC pass ends with a `gc_ran` event.
- `purge` deletes item by item from the log, never the whole graveyard at once. Each path must be inside the graveyard root, and symlinks are never followed.

## Reports

Errors and warnings go to stderr as reports in the style of the Elm compiler. A report opens with a `-- TITLE` line that names the kind of problem. Short paragraphs follow, wrapped at 80 columns, in the first person. The first one names the path or target, so the title line stays short. Commands to run and errors from the OS or SQLite sit 4 spaces in. A blank line ends each report, so several in one run stay apart. Success lines and notes such as `nothing to undo` stay single lines.

Usage errors from argument parsing keep cmdliner's own format.

## Later

Not in v1: `--json`, a `ddf log` command, configurable retention, a hint when a subcommand name matches a file in the current directory, a hint when a missing parent is itself in the graveyard, sizes in the purge prompt, log pruning, and per-volume graveyards.
