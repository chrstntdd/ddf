# Undo stack

`ddf` moves files and directories out of the way with one `rename(2)`, so a discard takes the same time for one byte or one million files. This spec adds an undo stack: every discard is recorded, and anything discarded can be restored for 3 days. After 3 days, ddf deletes it in the background.

ddf serves two users. A person at a terminal, and an agent that runs `ddf` without a TTY. Defaults must not destroy data, must not block on input, and must ask little of either user in the common case.

## Contract

- A discard is a `rename` into a graveyard on the same filesystem. It never copies.
- A discarded item stays restorable for **3 days**. After that, ddf deletes it. Retention is not configurable in v1.
- An item expires whole or not at all. ddf never shows a partly deleted item as restorable.
- The graveyard is never in `$TMPDIR`. OS temp cleaners delete files one at a time by their own timestamps, so they gut a discarded directory long before the directory itself looks old. On Linux, `/tmp` is often tmpfs, so a rename into it fails with `EXDEV`.
- Every action is an event in an append-only log. The log keeps the history after the files are gone.

## Stores

A store is one directory that holds a log and a graveyard:

```
<root>/
  ddf.db                      SQLite event log
  graveyard/
    <item_id>/<basename>      one discarded item, original name kept
    .purging/<item_id>/       items claimed for deletion
    .gc.lock                  flock target, one GC at a time
  .gitignore                  "*" (local stores only)
```

### Resolution for writes

The first match wins:

1. `$DDF_HOME`, if set (kind `Env`).
2. The nearest `.ddf/` directory, found by walking up from the current directory. The walk stops at a filesystem boundary, as git's does (kind `Local`).
3. The global store (kind `Global`): `$XDG_DATA_HOME/ddf` if `XDG_DATA_HOME` is set. Otherwise `~/Library/Application Support/ddf` on macOS and `~/.local/share/ddf` elsewhere.

When ddf creates a local store, it writes `.gitignore` with the content `*`, so the store never shows up in `git status`.

If the store is not writable, ddf fails and prints a hint. It never falls back to another location:

```
-- GRAVEYARD NOT WRITABLE

I cannot write to the graveyard at ~/.local/share/ddf:

    Operation not permitted

Hint: Point DDF_HOME at a writable directory on the same volume as your files:

    export DDF_HOME=$PWD/.ddf
```

### Resolution for reads

`list`, `undo` and `restore` read from more than one store. With `$DDF_HOME` set, they read that store only. Otherwise they read the nearest `.ddf/`, if one exists, and the global store. They merge the items by time. A store that cannot be read is skipped with a note on stderr. Each item keeps a reference to its own store, so a restore always acts in the right store.

## Event log

The log is the source of truth. ddf never updates or deletes a row. All state is derived from the events and a check of the filesystem.

```sql
CREATE TABLE events (
  seq     INTEGER PRIMARY KEY,
  ts      REAL    NOT NULL,   -- unix seconds, UTC
  op_id   TEXT    NOT NULL,   -- one per invocation
  item_id TEXT,               -- null for gc_ran
  kind    TEXT    NOT NULL,
  src     TEXT,               -- realpath(parent)/basename
  dest    TEXT,               -- absolute graveyard path
  actor   TEXT    NOT NULL,   -- $DDF_ACTOR, default "user"
  cwd     TEXT    NOT NULL,
  argv    TEXT    NOT NULL,   -- the command line, for display
  detail  TEXT                -- free text: error message, sibling name, created parents
);
```

| kind | Written when |
|---|---|
| `discarded` | after a successful rename into the graveyard |
| `discard_failed` | a discard of one item fails |
| `restored` | after a successful rename out of the graveyard |
| `restore_failed` | a restore of one item fails |
| `purged` | GC or `purge` claimed the item for deletion |
| `observed_expired` | a read found the graveyard path missing; written once per item |
| `gc_ran` | a GC pass finished |

The database runs in WAL mode with `busy_timeout` of 5000 ms. `PRAGMA user_version = 1` marks the schema version. The old `operations` table from the earlier prototype is not migrated.

### Derived item status

The latest event of an item sets its status:

| Latest event | Status | Shown by default in `list` |
|---|---|---|
| `discarded` | restorable | yes |
| `restored` | restored | no |
| `purged` | purged | no |
| `observed_expired` | expired | no |
| `restore_failed` | restorable | yes |

A `discard_failed` item never becomes restorable.

Before `list`, `undo` or `restore` trusts a restorable item, ddf checks that its graveyard path exists. If it does not, ddf appends `observed_expired` and treats the item as expired.

## Identifiers

- IDs are 16 lowercase hex characters from `/dev/urandom`. Operations and items share one ID space.
- Output shows the shortest unique prefix, at least 4 characters, as git does.
- A target argument resolves in this order:
  1. A unique ID prefix of an op or an item. An ambiguous prefix is an error that lists the candidates.
  2. A path. ddf resolves it against the current directory and matches the original location. If the same path was discarded more than once, the newest restorable copy wins.

## Paths

- ddf strips trailing slashes from every argument. `ddf link/` discards the symlink `link`, never its target.
- ddf stores `src` as `realpath(parent) / basename`. The parent is fully resolved, so `/tmp` and `/private/tmp` match. The last component is kept as given, so a symlink is recorded as the link itself.
- ddf compares scope against `realpath(cwd)`.
- Output shows a path relative to the current directory when it is under it, and absolute otherwise. A trailing `/` marks a directory.

## Commands

Subcommand names match exactly. `ddf pur` discards a path named `pur`. It never runs `purge`.

### `ddf [-i] [-y] <path>...`

Discards each path.

- No prompt by default. `-i` asks once per item, and only when stdin is a TTY.
- `-y`, `--yolo`: ignore missing paths and bypass the guard.
- A missing path is an error unless `-y` is given.
- On success, prints one summary line to stderr:
  `discarded 2 items (op 7f3a) · undo: ddf undo 7f3a`
- When the store is not the global store, the line names it: `discarded 2 items → .ddf (op 7f3a) · …`
- A source on a different filesystem from the store fails with a `DIFFERENT VOLUME` report that suggests `DDF_HOME`, and the event is logged as `discard_failed`.
- When one item fails, ddf keeps the items that moved, logs the failure, and exits 1.
- After a discard, ddf may start the background GC (see GC).

#### Guard

Without `-y`, ddf refuses these targets. ddf checks the resolved path:

| Target | Reason shown |
|---|---|
| `/` | it is the filesystem root |
| `$HOME` | it is your home directory |
| the current directory or one of its ancestors | it contains the current directory |
| `~/Desktop`, `~/Documents`, `~/Downloads`, `~/Library`, `~/Movies`, `~/Music`, `~/Pictures`, `~/Public`, `~/Applications`, `~/.ssh`, `~/.config`, `~/.local` | it is a top-level home directory |
| a directory that contains `.git` | it is a git repository root |
| a store root, or anything inside one | it is inside a ddf store |
| a directory that contains a `.ddf/` store | it contains a ddf store |

```
-- PROTECTED PATH

I will not discard 'old-clone/' because it is a git repository root.

If you are sure, run:

    ddf -y old-clone/
```

The report suggests `ddf -y` for every reason except the filesystem root and the home directory. For a store it points at `ddf purge` instead.

### `ddf undo [--anywhere] [<target>]`

Restores every restorable item of one operation.

- Without a target, it picks the newest operation that has a restorable item under the current directory. `--anywhere` drops the directory limit.
- It is a stack. A second `undo` picks the operation before that one. There is no redo.
- Operations with no restorable item are skipped.
- With nothing to undo, it prints `nothing to undo under <dir> (try --anywhere)` and exits 1.
- It prints what it did: `restored 3 items from op 7f3a (ddf dist, 4m ago)`.

### `ddf restore <target>...`

Restores single items or whole operations by ID or path.

### Restore rules (shared by `undo` and `restore`)

- Missing parent directories are created. The output and the event `detail` name them: `restored a/b/c (created a/b)`.
- If the original path exists, the item is restored next to it as `<name>.restored-<first 8 chars of item_id>`:
  `restored src/foo.ts → src/foo.ts.restored-7f3a9c1e (original path exists)`
- A restore never replaces anything, an empty directory included. The move is one exclusive rename (`renamex_np` with `RENAME_EXCL` on macOS, `renameat2` with `RENAME_NOREPLACE` on Linux), so a path created after ddf looks is still safe. On a filesystem without the flag, ddf checks first and then renames.
- Items without a conflict are restored even when others in the same operation fail. Any failure exits 1.
- Two restores of one item at the same time: the second `rename` fails, and ddf reports `already restored`.

### `ddf list [--anywhere] [--all]`

Shows restorable items under the current directory, newest operation first, grouped by operation:

```
op 7f3a · 4m ago · expires in 2d 23h · ddf dist build
  9c1e  dist/
  b20d  build/
op 2e88 · 2h ago · expires in 2d 21h · ddf node_modules
  41fa  node_modules/
```

- `--anywhere` drops the directory limit. `--all` adds restored, expired and purged items with a status column.
- When stdout is not a TTY, the output has no color.

### `ddf purge [-y] [--expired] [<target>...]`

Deletes items from the graveyard for good.

- Without targets, it purges every item. With targets, only those (same resolution as `restore`).
- On a TTY it asks: `permanently delete 42 items from 9 ops? [y/N]`. Without a TTY, it needs `-y`, or it exits 2.
- It deletes item by item from the log, never the whole graveyard at once. Each path must be inside the graveyard root, and symlinks are never followed.
- `--expired` purges only items older than the retention, with no prompt. The background GC runs this mode.

### Error reports

Errors and warnings go to stderr as reports in the style of the Elm compiler. A report opens with a `-- TITLE` line that names the kind of problem. Short paragraphs follow, wrapped at 80 columns, in the first person. The first one names the path or target, so the title line stays short. Commands to run and errors from the OS or SQLite sit 4 spaces in. A blank line ends each report, so several in one run stay apart. Success lines and notes such as `nothing to restore` stay single lines.

```
-- PATH NOT FOUND

I cannot find 'nope'.

Hint: Pass -y to skip missing paths. It also skips the safety checks.
```

`Report` renders every report. Usage errors from argument parsing keep cmdliner's own format.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | success |
| 1 | an item failed, or there was nothing to undo |
| 2 | usage error, or `-y` was required and not given |

## GC

- After a discard, if the store has no `gc_ran` event in the last 24 hours, ddf starts a detached `ddf purge --expired --quiet` for that store (with `DDF_HOME` set to the store root) and returns at once.
- Only one GC runs per store. It takes an exclusive `flock` on `graveyard/.gc.lock`. A second GC that cannot get the lock exits at once.
- For each item older than 3 days (measured from its `discarded` event, never from file timestamps): rename `graveyard/<id>` to `graveyard/.purging/<id>`, append `purged`, then delete the tree.
- Anything left in `.purging/` after a crash is deleted by the next GC.
- An orphan is a `graveyard/<id>` directory with no `discarded` event, left by a crash between the rename and the log write. GC expires orphans by the directory's ctime and logs `purged` with `detail` `orphan`.
- A GC pass ends with a `gc_ran` event.

## Later

Not in v1: `--json`, `--actor` filtering, a `ddf log` command, configurable retention, a hint when a subcommand name matches a file in the current directory, a hint when a missing parent is itself in the graveyard, sizes in the purge prompt, log pruning, and per-volume graveyards.

## Implementation plan

### Module map

The interfaces in `lib/*.mli` are fixed before any parallel work starts. Each module belongs to exactly one lane, so lanes never edit the same file.

| Module | Role | Owner |
|---|---|---|
| `Ctx` | effects passed to every command (cwd, env, clock, TTY flags, I/O) and `Exit_code` | scaffold |
| `Ids` | ID generation, short prefixes, prefix lookup | scaffold |
| `Paths` | trailing slashes, `realpath(parent)/basename`, scope, display | scaffold |
| `Prompt` | y/N confirmation | scaffold |
| `Report` | error reports on stderr | scaffold |
| `Events` | SQLite schema and append-only log | lane A |
| `Ledger` | item status projection, merged reads, target resolution, undo selection | lane A |
| `Store` | store resolution, discovery, creation | lane B |
| `Guard` | dangerous-path checks | lane B |
| `Render` | `list` output and relative times | lane C |
| `Cli` + `bin/ddf.ml` | argument parsing into a typed command, dispatch, building `Ctx` | lane C |
| `Cmd_discard` | `ddf <path>...` | lane D |
| `Cmd_restore`, `Cmd_list` | `undo`, `restore`, `list` | lane E |
| `Cmd_purge`, `Gc` | `purge` and the background GC | lane F |

### Task graph

```
T0 scaffold (lead)
 ├─ wave 1, in parallel
 │   ├─ A  Events + Ledger
 │   ├─ B  Store + Guard
 │   └─ C  Render + Cli + bin
 ├─ merge wave 1 (lead)
 ├─ wave 2, in parallel
 │   ├─ D  Cmd_discard            needs Events, Store, Guard
 │   ├─ E  Cmd_restore, Cmd_list  needs Ledger, Store, Render
 │   └─ F  Cmd_purge, Gc          needs Ledger, Store
 ├─ merge wave 2 (lead)
 └─ T9 end-to-end cram suite, real-binary check, PR, CI (lead)
```

### Throughput checkpoint

- **Blocking first steps.** The scaffold: remove the old code, fix the `.mli` interfaces, add stubs, set dependencies, predeclare every test executable, and get a green build.
- **Independent workstreams.** Three lanes per wave. Each lane owns its modules, its test executable and its cram files.
- **Shared mutable state.** `lib/dune`, `test/dune` and `dune-project` are shared, so the scaffold writes them in full. Lanes do not edit them. A stub for an effect hook (`Gc.maybe_spawn`) is a no-op, so lane D can run before lane F lands.
- **Smallest safe decomposition.** Three agents per wave is the cap. Wave 2 depends on wave 1, so the waves run in sequence.

### Proof each lane owes

- Unit tests through the module's public interface, with Alcotest, in the lane's own `test/test_<module>.ml`. Tests run against real temporary directories and real SQLite files, not mocks.
- Command lanes (D, E, F) test through `Ctx` with captured output, and add cram tests under `test/cram/` for the CLI surface.
- `dune build @all` and `dune runtest` pass, and `dune fmt` is clean.
