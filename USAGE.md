<!-- SPDX-License-Identifier: Apache-2.0 -->
# Usage

How to build and run the Goal 0022 path: Haskell source → oracle GHC with the
JSTG v2 export hook → validator → JVM compiler → linked, running program.
Everything runs inside the pinned dev shell: `nix develop`.

## Build the tools

| Command | Produces |
|---|---|
| `make oracle-gcroot` | `.gcroots/native-ghc-oracle`, a GC root for the Goal 0020 oracle |
| `make frontend` | `.build/frontend/bin/ghc-jvm-frontend` (needs `nix build --impure`, only for `builtins.storePath`) |
| `make jvm` | `.build/jvm/ghc-jvm-rts.jar`, `.build/jvm/ghc-jvm-compiler.jar` |

## Compile and run a program

```sh
python3 scripts/ghc_jvm.py build --out OUT --entry Module.entry -O1 Module.hs [Other.hs ...]
python3 scripts/ghc_jvm.py run [--stack-limit SLOTS] [--fuel N] [--check-live-extent] [--stats] \
    [--jvm -Xss256k] OUT/program.jar Module.entry N
```

`build` runs the frontend, the validator, the compiler and a link check, and
leaves `OUT/program.jar` only when all four succeed. The program's `entry` must
take one `Int#` and return one, which the link check enforces; `run` prints the
result in decimal.

### `build` exit status

| Status | Meaning |
|---|---|
| 0 | built and linked |
| 1 | the frontend failed |
| 2 | usage error, or a tool is missing |
| 3 | the validator refused a document |
| 4 | the compiler failed or refused a document, for example one that nests too deeply to compile |
| 5 | the link was refused or a class failed its load checks |

### Launcher exit status (`run`)

| Status | Meaning |
|---|---|
| 0 | the program ran to completion |
| 2 | usage error |
| 3 | link refused: a reachable refused binding, a missing identity, an import mismatch, a module cycle, cyclic top-level constructors, or an entry that does not take and return one `Int#` |
| 4 | runtime fault, including `stack limit exceeded` |
| 5 | a class or manifest failed its checks |

### Launcher options

| Option | Default | Effect |
|---|---|---|
| `--stack-limit SLOTS` | 64,000,000 | explicit-stack slots per lane before a stack-limit fault |
| `--fuel N` | 65,536 | backedge polls between two yields |
| `--check-live-extent` | off | fault if a stale reference slot survives to a safe point |
| `--stats` | off | print `yields=` and `frames=` to standard error |
| `--link-only` | off | link and load, then exit without running |

## Validator

```sh
python3 -m jstg2 DOC.jstg.json...
```

It checks each document against `docs/spec/JSTG-V2.md` and prints one line per
finding, `FILE: RULE: PATH: MESSAGE`, on standard output. It prints nothing for
a valid document. `build` shows these lines on standard error.
`make jstg2-tests` runs its tests and checks its fixtures.

| Status | Meaning |
|---|---|
| 0 | every document is valid |
| 2 | usage error, an unreadable document, or one nested too deeply to validate |
| 3 | at least one document is refused |

## Frontend

```sh
ghc-jvm-frontend [--ghc-libdir DIR] --jstg-out DIR [--jstg-no-hook] GHC-FLAGS... MODULES...
```

It compiles like `ghc --make`, always recompiling, and writes
`DIR/<Module>.jstg.json` per module. `--jstg-no-hook` runs the same driver
without the export hook. It refuses `-fobject-determinism`, `-prof`, `-g`,
`-fhpc` and `-j` above 1.

| Status | Meaning |
|---|---|
| 0 | every module compiled and has a document |
| 1 | compilation failed |
| 2 | usage error or refused flag |
| 3 | a module failed to serialize or produced no document |

## Corpus expected outputs

```sh
python3 scripts/goal0022_expected.py --check
```

Rebuilds each positive corpus program with the oracle `ghc` binary and compares
its output with `oracle/0022/expected/`. `--write` records every output, and
refuses before writing anything if any of them already exists.
