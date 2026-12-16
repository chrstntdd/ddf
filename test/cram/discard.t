Discarding two paths prints one summary line on stderr and nothing on stdout.

  $ export DDF_HOME=$PWD/store HOME=$PWD/home
  $ mkdir -p home work/dir
  $ cd work
  $ echo one > a.txt
  $ echo two > dir/b.txt
  $ ddf a.txt dir 2>err >out; echo $?
  0
  $ sed "s|$DDF_HOME|STORE|" err | sed -E 's/[0-9a-f]{4,16}/ID/g'
  discarded 2 items → STORE (op ID) · undo: ddf undo ID
  $ wc -c < out | tr -d ' '
  0
  $ ls a.txt dir 2>&1 | grep -c 'No such file'
  2

The files are in the graveyard under their item ids, with their names kept.

  $ ls $DDF_HOME/graveyard/*/ | sort | grep -v '^$' | grep -v ':$'
  a.txt
  dir

A file named like a subcommand is discarded, not run as one.

  $ echo x > pur
  $ ddf pur 2>&1 | sed "s|$DDF_HOME|STORE|" | sed -E 's/[0-9a-f]{4,16}/ID/g'
  discarded 1 item → STORE (op ID) · undo: ddf undo ID
  $ ls pur 2>&1 | grep -c 'No such file'
  1

A missing path exits 1.

  $ ddf nope
  -- PATH NOT FOUND
  
  I cannot find 'nope'.
  
  Hint: Pass -y to skip missing paths. It also skips the safety checks.
  
  [1]

With -y a missing path is ignored.

  $ ddf -y nope; echo $?
  0

The guard refuses the current directory with exit 2 and leaves it alone.

  $ ddf .
  -- PROTECTED PATH
  
  I will not discard '.' because it contains the current directory.
  
  If you are sure, run:
  
      ddf -y .
  
  [2]
  $ test -d . && echo still here
  still here
