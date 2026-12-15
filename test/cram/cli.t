The version is printed and the exit code is 0.

  $ ddf --version
  0.1.0
  $ ddf --version > /dev/null; echo $?
  0

Bare ddf is a usage error.

  $ ddf 2>/dev/null; echo $?
  2
  $ ddf 2>&1 | grep -c 'required argument PATH'
  1

An unknown flag is a usage error.

  $ ddf --bogus 2>/dev/null; echo $?
  2
  $ ddf --bogus 2>&1 | grep -c "unknown option '--bogus'"
  1

A subcommand that needs an argument reports a usage error.

  $ ddf restore 2>/dev/null; echo $?
  2

The help lists the four subcommands.

  $ ddf --help=plain | grep -oE '^ +(undo|restore|list|purge)' | tr -d ' '
  list
  purge
  restore
  undo
