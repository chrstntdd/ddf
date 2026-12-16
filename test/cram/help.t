The help a person or an agent reads. A change to a flag, a doc string, an exit code or an environment variable shows up here as a diff to review.

  $ ddf --help=plain
  NAME
         ddf - Discard files fast, and restore them for 3 days.
  
  SYNOPSIS
         ddf [-f] PATH...
  
         ddf COMMAND [OPTION]... [ARG]...
  
  DESCRIPTION
         Moves each PATH into a graveyard with one rename. A discard takes the
         same time for one byte or one million files. You can restore anything
         for 3 days. After that, ddf deletes it.
  
         A command name matches exactly. Any other first argument is a path to
         discard, so ddf pur discards a file named pur. To discard a file named
         like a command, write ddf ./undo or ddf -- undo.
  
  COMMANDS
         list [--anywhere] [OPTION]…
             Show what can be restored.
  
         purge [--anywhere] [--yes] [OPTION]… [TARGET]…
             Delete items from the graveyard for good.
  
         undo [OPTION]… [TARGET]…
             Restore discarded items.
  
  ARGUMENTS
         PATH (required)
             A file or directory to discard. At least one is required.
  
  OPTIONS
         -f, --force
             Discard paths the guard protects, such as a git repository root or
             the current directory.
  
  COMMON OPTIONS
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         ddf exits with:
  
         0   on success, or when there was nothing to do.
  
         1   when an item failed, or ddf refused: a protected path, or a purge
             that was not confirmed.
  
         2   on a usage error.
  
  ENVIRONMENT
         These environment variables affect the execution of ddf:
  
         DDF_HOME
             The store to use. Set it to a writable directory on the same
             volume as the files you discard.
  

  $ ddf undo --help=plain
  NAME
         ddf-undo - Restore discarded items.
  
  SYNOPSIS
         ddf undo [OPTION]… [TARGET]…
  
  DESCRIPTION
         Without TARGET, restores every restorable item of the newest
         operation. Run undo again to restore the operation before that one.
         There is no redo.
  
         With targets, restores each one. A target is a unique ID prefix of an
         operation or an item, with at least 4 characters, or a path. If the
         same path was discarded more than once, the newest restorable copy
         wins.
  
         Missing parent directories are created. If the original path exists,
         ddf restores the item next to it as NAME.restored-ID.
  
         Items without a conflict are restored even when others fail. Any
         failure exits 1.
  
  ARGUMENTS
         TARGET
             An operation or item ID prefix, or a path. Without targets, ddf
             restores the newest operation.
  
  COMMON OPTIONS
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         ddf undo exits with:
  
         0   on success, or when there was nothing to do.
  
         1   when an item failed, or ddf refused: a protected path, or a purge
             that was not confirmed.
  
         2   on a usage error.
  
  SEE ALSO
         ddf(1)
  

  $ ddf list --help=plain
  NAME
         ddf-list - Show what can be restored.
  
  SYNOPSIS
         ddf list [--anywhere] [OPTION]…
  
  DESCRIPTION
         Shows restorable items under the current directory, newest operation
         first, grouped by operation.
  
         Each operation shows its short ID, its age, the time left before ddf
         deletes it, and the command that made it.
  
  OPTIONS
         --anywhere
             Look at every operation, not only those under the current
             directory.
  
  COMMON OPTIONS
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         ddf list exits with:
  
         0   on success, or when there was nothing to do.
  
         1   when an item failed, or ddf refused: a protected path, or a purge
             that was not confirmed.
  
         2   on a usage error.
  
  SEE ALSO
         ddf(1)
  

  $ ddf purge --help=plain
  NAME
         ddf-purge - Delete items from the graveyard for good.
  
  SYNOPSIS
         ddf purge [--anywhere] [--yes] [OPTION]… [TARGET]…
  
  DESCRIPTION
         Deletes items from the graveyard for good. They can no longer be
         restored.
  
         Without TARGET, ddf purges every item under the current directory, or
         every item in the store with --anywhere. With targets, it purges only
         those. Targets resolve as they do for undo.
  
         On a terminal, ddf asks before it deletes. Without a terminal it needs
         -y, or it exits 1.
  
  ARGUMENTS
         TARGET
             An operation or item ID prefix, or a path. Without targets, ddf
             purges every item that list shows.
  
  OPTIONS
         --anywhere
             Look at every operation, not only those under the current
             directory.
  
         -y, --yes
             Do not ask. Required when stdin is not a terminal.
  
  COMMON OPTIONS
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         ddf purge exits with:
  
         0   on success, or when there was nothing to do.
  
         1   when an item failed, or ddf refused: a protected path, or a purge
             that was not confirmed.
  
         2   on a usage error.
  
  SEE ALSO
         ddf(1)
  

