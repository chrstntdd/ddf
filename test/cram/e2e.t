Every command against the real binary, in the order a person or an agent uses them.

  $ export HOME=$PWD/home XDG_DATA_HOME=$PWD/xdg
  $ unset DDF_HOME
  $ mask() { sed -E -e "s|$PWD|PWD|g" -e 's/expires in [0-9dhm< ]+/expires in T/' | perl -pe 's/\b[0-9a-f]{4,16}\b/ID/g'; }
  $ run() { "$@" > "$HOME/.out" 2>&1; code=$?; mask < "$HOME/.out"; return $code; }
  $ mkdir -p home work/dist/js work/build && cd work
  $ echo app > dist/js/app.js

The binary reports its version. help.t holds its help.

  $ ddf --version
  0.1.0

Discard two directories. The summary names the op and the undo command.

  $ run ddf dist build
  discarded 2 items (op ID) · undo: ddf undo ID
  $ ls
  $ ddf list | mask
  op ID · just now · expires in T· ddf dist build
    ID  dist/
    ID  build/

Undo puts both back.

  $ run ddf undo
  restored dist
  restored build
  restored 2 items from op ID (ddf dist build, just now)
  $ cat dist/js/app.js
  app
  $ run ddf undo
  nothing to undo

A restore never overwrites. It puts the item next to the path that came back.

  $ ddf dist 2>/dev/null
  $ mkdir dist
  $ run ddf undo
  restored dist → dist.restored-ID (original path exists)
  restored 1 item from op ID (ddf dist, just now)
  $ ls -d dist* | mask
  dist
  dist.restored-ID

Undo by path brings back parents that are gone.

  $ mkdir -p a/b && echo deep > a/b/c.txt
  $ ddf a/b/c.txt 2>/dev/null
  $ ddf a 2>/dev/null
  $ run ddf undo a/b/c.txt
  restored a/b/c.txt (created a, a/b)
  restored 1 item from op ID (ddf a/b/c.txt, just now)
  $ cat a/b/c.txt
  deep

Subcommand names match exactly, so a prefix is a path.

  $ touch pur
  $ run ddf pur
  discarded 1 item (op ID) · undo: ddf undo ID
  $ test -e pur || echo gone
  gone

The guard and missing paths.

  $ run ddf .
  -- PROTECTED PATH
  
  I will not discard '.' because it contains the current directory.
  
  If you are sure, run:
  
      ddf -f .
  
  [1]
  $ run ddf nope
  -- PATH NOT FOUND
  
  I cannot find 'nope'.
  
  Hint: I read 'nope' as a path. The commands are undo, list, purge.
  
  [1]

Any bad path stops the whole batch, so a mistyped command never discards its arguments.

  $ echo keep > x
  $ run ddf restore x
  -- PATH NOT FOUND
  
  I cannot find 'restore'.
  
  Hint: I read 'restore' as a path. The commands are undo, list, purge.
  
  [1]
  $ cat x
  keep

DDF_HOME picks another store, and the summary names it.

  $ echo x > elsewhere.txt
  $ (export DDF_HOME=$PWD/other; run ddf elsewhere.txt)
  discarded 1 item → other (op ID) · undo: ddf undo ID
  $ DDF_HOME=$PWD/other ddf list | grep -c '^op '
  1
  $ ddf list --anywhere | grep -c '^op '
  2

Purge needs -y without a terminal, then deletes for good.

  $ run ddf purge < /dev/null
  -- CONFIRMATION NEEDED
  
  A purge deletes items for good, so I ask first. I cannot ask here because stdin
  is not a terminal.
  
  Hint: To purge without asking, run:
  
      ddf purge -y
  
  [1]
  $ run ddf purge -y
  purged 2 items
  $ run ddf list --anywhere
  nothing to restore
