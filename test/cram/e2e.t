Every command against the real binary, in the order a person or an agent uses them.

  $ export HOME=$PWD/home XDG_DATA_HOME=$PWD/xdg
  $ unset DDF_HOME DDF_ACTOR
  $ mask() { sed -E -e "s|$PWD|PWD|g" -e 's/expires in [0-9dhm< ]+/expires in T/' | perl -pe 's/\b[0-9a-f]{4,16}\b/ID/g'; }
  $ run() { "$@" > "$HOME/.out" 2>&1; code=$?; mask < "$HOME/.out"; return $code; }
  $ mkdir -p home work/dist/js work/build && cd work
  $ echo app > dist/js/app.js

The binary reports its version and lists the four subcommands in its help.

  $ ddf --version
  0.1.0
  $ ddf --help=plain | grep -oE '^ +(undo|restore|list|purge)' | tr -d ' '
  list
  purge
  restore
  undo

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
  nothing to undo under PWD (try --anywhere)
  [1]

A restore never overwrites. It puts the item next to the path that came back.

  $ ddf dist 2>/dev/null
  $ mkdir dist
  $ run ddf undo
  restored dist → dist.restored-ID (original path exists)
  restored 1 item from op ID (ddf dist, just now)
  $ ls -d dist* | mask
  dist
  dist.restored-ID

Restore by path brings back parents that are gone.

  $ mkdir -p a/b && echo deep > a/b/c.txt
  $ ddf a/b/c.txt 2>/dev/null
  $ ddf a 2>/dev/null
  $ run ddf restore a/b/c.txt
  restored a/b/c.txt (created a, a/b)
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
  
      ddf -y .
  
  [2]
  $ run ddf nope
  -- PATH NOT FOUND
  
  I cannot find 'nope'.
  
  Hint: Pass -y to skip missing paths. It also skips the safety checks.
  
  [1]
  $ ddf -y nope

A .ddf directory makes a local store. Reads from inside it merge the local and global stores. Reads from a parent directory see only the global store.

  $ mkdir -p repo/.ddf && cd repo && echo x > local.txt
  $ run ddf local.txt
  discarded 1 item → .ddf (op ID) · undo: ddf undo ID
  $ cat .ddf/.gitignore
  *
  $ ddf list --anywhere | grep -c '^op '
  3
  $ cd ..
  $ ddf list --anywhere | grep -c '^op '
  2

Purge needs -y without a terminal, then deletes for good.

  $ run ddf purge < /dev/null
  -- CONFIRMATION NEEDED
  
  A purge deletes items for good, so I ask first. I cannot ask here because stdin
  is not a terminal.
  
  Hint: Pass -y to purge without asking.
  
  [2]
  $ run ddf purge -y
  purged 2 items
  $ run ddf list --anywhere
  nothing to restore
