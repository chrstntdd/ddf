# deslop_ir

Writes the IR that
[deslop-please](https://github.com/deterministic-machines/deslop-please) lints,
so its structure lints run on OCaml. deslop-please has no OCaml frontend, but it
lints any IR given with `--from-ir`.

The IR comes from the `.cmt` files dune already builds, not from the source, so
each name the compiler resolved has its symbol. That includes names reached
through `open`, `include`, module aliases and dune's library wrapping.

## Run it

From the workspace root:

```sh
dune build
dune exec tools/deslop_ir/deslop_ir.exe > ir.jsonl
deslop-please --from-ir ir.jsonl
```

The tool reads `_build/default` by default. To read another build directory,
pass it as the first argument.

## How OCaml maps to the IR

- Each dune library or executable is a `package`. Each compilation unit, and
  each `module` written in one, is a `module`.
- A unit's `.mli` decides what is `exported`. A unit with no `.mli` exports
  everything.
- A record's fields are `field`s of its type. A variant's constructors are
  `variant`s.
- OCaml has no methods. Its idiom is a module that defines `t` alongside the
  functions that work on it. A function whose first parameter is that `t` is
  written `of` it, with the parameter as its receiver. A function that builds
  and returns a `t` is its `constructor`. Without this, field-leak can't tell
  inside code from outside code.
- Constructs the IR has no word for, such as functors, objects and
  first-class modules, are `other` nodes that keep their parts.

## Limits

- deslop-please has no method tables for OCaml. It can't tell that
  `Array.set` or `Hashtbl.replace` change their argument, so field-leak only
  counts direct writes (`r.f <- v`) and method calls it can resolve.
- time-in-test has no OCaml clock names to look for, so it never fires.
- OCaml forbids cycles between compilation units, so module-cycle rarely
  fires. tangle still finds definitions that know each other across a module
  and a module nested in it.
