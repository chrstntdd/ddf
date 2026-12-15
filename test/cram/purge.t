Purging an empty store succeeds and says so.

  $ export DDF_HOME=$PWD/store HOME=$PWD/home
  $ ddf purge -y 2>&1; echo $?
  nothing to purge
  0

Without -y and without a terminal on stdin, purge is a usage error.

  $ ddf purge < /dev/null 2>&1; echo $?
  ddf: purge needs -y when stdin is not a terminal
  2

The usage error holds for an empty store and for explicit targets.

  $ ddf purge nothing-here < /dev/null > /dev/null 2>&1; echo $?
  2

The expired pass on a store that was never used does nothing and creates nothing.

  $ ddf purge --expired --quiet; echo $?
  0
  $ ls store 2>&1 | head -1
  ls: store: No such file or directory

The expired pass on a store with a graveyard reports its count.

  $ mkdir -p store/graveyard
  $ ddf purge --expired 2>&1; echo $?
  purged 0 items
  0
  $ ddf purge --expired --quiet 2>&1; echo $?
  0

An unknown target fails without deleting anything.

  $ ddf purge -y ffffffff 2>&1; echo $?
  ddf: no restorable item or operation matches 'ffffffff'
  1

Targets are refused together with --expired.

  $ ddf purge --expired ffffffff 2>&1; echo $?
  ddf: --expired does not take targets
  2
