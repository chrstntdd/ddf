ddf needs a working directory and a home directory before it can do anything.
Without either, it says which is missing and exits 1 without a stack trace.

  $ export XDG_DATA_HOME=$PWD/xdg
  $ unset DDF_HOME
  $ echo data > kept

A working directory that was deleted:

  $ mkdir gone
  $ (cd gone && rmdir ../gone && ddf x)
  -- NO WORKING DIRECTORY
  
  I cannot find the current directory. It may have been deleted:
  
      No such file or directory
  
  Hint: Change to a directory that exists and run the command again.
  
  [1]

HOME unset, or set to the empty string:

  $ env -u HOME ddf kept
  -- HOME NOT SET
  
  I need HOME to find the store and the directories I protect, but it is not
  set.
  
  Hint: Set HOME to your home directory and run the command again.
  
  [1]
  $ HOME= ddf kept
  -- HOME NOT SET
  
  I need HOME to find the store and the directories I protect, but it is not
  set.
  
  Hint: Set HOME to your home directory and run the command again.
  
  [1]
  $ ls kept
  kept
