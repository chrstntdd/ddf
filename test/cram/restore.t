Undo on an empty store has nothing to undo and exits 1.

  $ export DDF_HOME=$PWD/store HOME=$PWD/home
  $ ddf undo 2>&1 | sed 's|under .* (try|under CWD (try|'
  nothing to undo under CWD (try --anywhere)
  $ ddf undo 2>/dev/null; echo $?
  1

With --anywhere the message drops the directory.

  $ ddf undo --anywhere 2>&1
  nothing to undo
  [1]
  $ ddf undo --anywhere 2>/dev/null; echo $?
  1

Restoring a target that matches nothing exits 1.

  $ ddf restore nope
  -- NOTHING MATCHES
  
  I cannot find a discarded item or operation that matches 'nope'.
  
  Hint: `ddf list --anywhere` shows everything you can restore.
  
  [1]
