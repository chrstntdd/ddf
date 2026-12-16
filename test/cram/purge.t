Purging an empty store succeeds and says so.

  $ export DDF_HOME=$PWD/store HOME=$PWD/home
  $ ddf purge -y 2>&1; echo $?
  nothing to purge
  0

Without -y and without a terminal on stdin, purge is a usage error.

  $ ddf purge < /dev/null 2>&1; echo $?
  -- CONFIRMATION NEEDED
  
  A purge deletes items for good, so I ask first. I cannot ask here because stdin
  is not a terminal.
  
  Hint: Pass -y to purge without asking.
  
  2

The usage error holds for an empty store and for explicit targets.

  $ ddf purge nothing-here < /dev/null > /dev/null 2>&1; echo $?
  2

The expired pass on a store that was never used does nothing and creates nothing.

  $ ddf purge --expired --quiet; echo $?
  0
  $ test -e store || echo absent
  absent

The expired pass on a store with a graveyard reports its count.

  $ mkdir -p store/graveyard
  $ ddf purge --expired 2>&1; echo $?
  purged 0 items
  0
  $ ddf purge --expired --quiet 2>&1; echo $?
  0

An unknown target fails without deleting anything.

  $ ddf purge -y ffffffff 2>&1; echo $?
  -- NOTHING MATCHES
  
  I cannot find a discarded item or operation that matches 'ffffffff'.
  
  Hint: `ddf list --anywhere` shows everything you can restore.
  
  1

Targets are refused together with --expired.

  $ ddf purge --expired ffffffff 2>&1; echo $?
  -- CONFLICTING OPTIONS
  
  --expired purges everything older than 3 days, so it does not take targets.
  
  2
