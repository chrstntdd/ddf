Listing an empty store prints a note on stderr and exits 0.

  $ export DDF_HOME=$PWD/store HOME=$PWD/home
  $ ddf list 2>/dev/null; echo $?
  0
  $ ddf list 2>&1 | sed 's|under .*|under CWD|'
  nothing to restore under CWD

Nothing reaches stdout.

  $ ddf list 2>/dev/null | wc -l | tr -d ' '
  0

Without the directory limit the note is shorter.

  $ ddf list --anywhere --all 2>&1
  nothing to restore
