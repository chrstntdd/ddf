# `ddf`

[![CI](https://github.com/chrstntdd/ddf/actions/workflows/build.yml/badge.svg?branch=main)](https://github.com/chrstntdd/ddf/actions/workflows/build.yml)

> `d`iscard `d`irectories `f`ast

> [!IMPORTANT]
> `mv`s directories and files to a graveyard for quick cleanup. Anything discarded can be restored for 3 days.

## Why

Clearing out `node_modules` and other build artifacts with `rm -rf` takes too long. A `rename` takes the same time at any size, and keeping the history means a wrong discard can be undone.

## Usage

Pass the files and directories to discard. Each one moves into a graveyard with a single `rename`, so a discard takes the same time at any size. The summary names the operation and the command that undoes it.

<!-- Setup for the examples below. mdx runs it; readers never see it.
```sh
$ rm -rf demo demo-store && mkdir -p demo/node_modules/pkg demo/dist
```
-->

<!-- $MDX dir=demo,set-DDF_HOME=../demo-store -->
```sh
$ ddf node_modules dist
discarded 2 items ...
```

`ddf undo` restores the newest discard. Run it again to step further back.

<!-- $MDX dir=demo -->
```sh
$ ddf undo
restored node_modules
restored dist
restored 2 items from op ...
```

`ddf list` shows what you can restore under the current directory, newest first. Add `--anywhere` to see the whole store.

<!-- $MDX dir=demo -->
```sh
$ ddf dist
discarded 1 item ...
$ ddf list
op ...
...
```

Restore one item by its ID or its path.

<!-- $MDX dir=demo -->
```sh
$ ddf undo dist
restored dist
restored 1 item from op ...
```

Free the space now instead of waiting 3 days. `ddf purge` deletes what `ddf list` shows, after it asks. Pass `-y` when no one is at the terminal.

<!-- $MDX dir=demo -->
```sh
$ ddf node_modules
discarded 1 item ...
$ ddf purge -y
purged 1 item
```

Compose with `fd` or `find` to pick paths, for example every `node_modules` in a monorepo:

```shell
ddf $(fd -t d -d 3 -a --no-ignore --prune node_modules)
```

`ddf --help` and `ddf <command> --help` describe every command and option.

## Setup

1. [Install `opam`](https://opam.ocaml.org/doc/Install.html) 2.2 or later.

2. Create a local switch on OCaml 5.5.2 with the build, test and editor dependencies:

   ```shell
   opam switch create . 5.5.2 --deps-only --with-test --with-dev-setup
   ```

   `--with-dev-setup` installs `ocamlformat`, `ocaml-lsp-server` and `utop` into the switch. The switch lives in `_opam/`, and opam selects it whenever you are inside this directory.

3. Build the CLI:

   ```shell
   opam exec -- dune build bin
   ```

   The binary lands at `./_build/default/bin/main.exe`, installed as `ddf`.

For production, build with the release profile:

```shell
opam exec -- dune build --profile release bin
```

## Development

Run `dune` in watch mode to get a fast development feedback loop.

```shell
opam exec -- dune exec ddf --watch -- --help
```

### Editor

Any editor with an OCaml LSP client picks up `ocamllsp` from the local switch. In VS Code, install the OCaml Platform extension and select the `_opam` sandbox. `dune build @check` also writes `compile_commands.json` for `clangd` to read the C stubs in `lib/fs_stubs.c`.

### Formatting

`.ocamlformat` pins ocamlformat 0.30.0. Format everything in place with:

```shell
opam exec -- dune fmt
```

### Dependencies

`dune-project` is the source of truth; `ddf.opam` is generated from it. After editing the `depends` list, regenerate and reinstall:

```shell
opam exec -- dune build @opam
opam exec -- dune promote
opam install . --deps-only --with-test --with-dev-setup
```

CI fails when the formatting or `ddf.opam` drift from these sources.

## Testing

`dune runtest` runs the Alcotest suites, the cram tests in `test/cram`, and the examples in this README.

```shell
opam exec -- dune runtest
```

A passing run prints nothing. A failing suite prints its full Alcotest report and the qcheck seed. Replay the same property inputs with `QCHECK_SEED=<seed> opam exec -- dune runtest --force`.

## Execution

Once the built with `dune`, you can invoke the executable directly:

```shell
./_build/default/bin/main.exe --help
```

or with `dune`

```shell
opam exec -- dune exec ddf -- --help
```

If you are consuming the binary from the build artifacts, ensure you allow the `main.exe` to be executable:

```shell
chmod +x main.exe
```

## Installation

### MacOS

Install from release page for your environment. Be mindful of the platform architecture.

> [!IMPORTANT]
> If you have an M-series Mac, you must download the `*-macos-latest-arm64` build.

On MacOS, extract the binary to a directory you prefer, like `~/bin`.

Rename the file to `ddf`

```shell
mv ./main.exe ddf
```

Allow the application to be executable

```shell
chmod +x ddf
```

Attempt to run the help page and acknowledge the OS prompt

```shell
./ddf --help
```

<div align="center">
<img style="width: 100%; max-width: 600px; height: auto;" src="./docs/images/macos-0-privacy-and-security-prompt.png"/>
</div>

Press `Cancel`

Open System Preferences

Scroll down to Security section, allow `ddf`

<div align="center">
<img style="width: 100%; max-width: 600px; height: auto;" src="./docs/images/macos-1-system-preferences.png" >
</div>

Attempt to run `ddf` again

Acknowledge, AGAIN that we want to run this program

<div align="center">
<img style="width: 100%; max-width: 600px; height: auto;" src="./docs/images/macos-2-privacy-and-security-post-prompt.png" />
</div>

Return to see the output of the help page shown in your terminal.

From now on you can invoke the binary without all the interruptions.

Add the directory that holds `ddf` to your `PATH`, for example in `.bashrc`:

```shell
export PATH="$HOME/bin:$PATH"
```

## Questions and Answers

### Where is everything moved to?

Into a store: a directory with a graveyard and an event log. `DDF_HOME` names the store when it is set. Otherwise it is `$XDG_DATA_HOME/ddf`, falling back to `~/Library/Application Support/ddf` on macOS and `~/.local/share/ddf` elsewhere.

The graveyard must be on the same volume as the files you discard, because a discard is one `rename`. Point `DDF_HOME` at a directory on that volume when it is not, or when a sandbox cannot write to your home directory.

Each item stays restorable for 3 days. After that, `ddf` deletes it in the background. See [docs/undo-stack.md](docs/undo-stack.md) for the full design.

## Prior art

- [`rip`](https://github.com/nivekuil/rip)
- [`mvf`](https://github.com/chrstntdd/mvf)
  The first prototype of this same functionality in ReasonML without the nice CLI. If I can ever get the build tooling right, it would be nice to have Pastel back in the mix somehow. Maybe a single module for rendering CLI output prompts in ReasonML with native jsx? 🤔
