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
python3 scripts/ghc_jvm.py build --out OUT --entry Module.entry -O1 [--initial-unique N] [--unique-increment N] \
    Module.hs [Other.hs ...]
python3 scripts/ghc_jvm.py run [--stack-limit SLOTS] [--fuel N] [--check-live-extent] [--stats] \
    [--jvm -Xss256k] OUT/program.jar Module.entry N
python3 scripts/ghc_jvm.py build --io --out OUT --entry Module.main Module.hs [Other.hs ...]
python3 scripts/ghc_jvm.py run --io OUT/program.jar Module.main
python3 scripts/ghc_jvm.py bundle --bundle DIR --entry Module.entry -O1 --args=N --expected FILE Module.hs...
python3 scripts/ghc_jvm.py replay DIR
```

`build` runs the frontend, the validator, the compiler and a link check, and
leaves `OUT/program.jar` only when all four succeed. By default, the program's
`entry` must take one `Int#` and return one, which the link check enforces;
`run` prints the result in decimal. Use `--io` at both build and run to select
an `IO ()` entry through the existing target-defined IO bootstrap. The run
takes no integer argument and does not print the return value. `--out` remains
an output directory in either mode. `--initial-unique` and `--unique-increment` pass
`-dinitial-unique` and `-dunique-increment` to the frontend, for the Goal 0005
determinism builds.

### `build` exit status

| Status | Meaning |
|---|---|
| 0 | built and linked |
| 1 | the frontend failed |
| 2 | usage error, or a tool is missing |
| 3 | the validator refused a document |
| 4 | the compiler failed or refused a document, for example one that nests too deeply to compile |
| 5 | the link was refused or a class failed its load checks |
| 6 | a step ran past `--timeout SECONDS` (default 1800); the step is named, its process group is killed, and no partial JAR remains |

### Launcher exit status (`run`)

| Status | Meaning |
|---|---|
| 0 | the program ran to completion |
| 2 | usage error |
| 3 | link refused: a reachable refused binding, a missing identity, an import mismatch, a module cycle, cyclic top-level constructors, a manifest built for another RTS ABI, or an entry that does not take and return one `Int#` |
| 4 | runtime fault, including `stack limit exceeded` |
| 5 | a class or manifest failed its checks |
| 6 | the driver's own status: the launcher ran past 1800 seconds and was killed |
| 7 | the driver's own status: the launcher wrote more than 16 MiB to one stream and was killed |
| 128 + N | the driver's own status: the JVM was ended by signal N (for example 137 for SIGKILL, 134 for SIGABRT after a HotSpot crash) |

### Launcher options

| Option | Default | Effect |
|---|---|---|
| `--stack-limit SLOTS` | 64,000,000 | explicit-stack slots per lane before a stack-limit fault |
| `--fuel N` | 65,536 | backedge polls between two yields |
| `--check-live-extent` | off | fault if a stale reference slot survives to a safe point |
| `--stats` | off | print `yields=` and `frames=` to standard error |
| `--link-only` | off | link and load, then exit without running |

### Sandbox

`run` launches the JVM through `scripts/jvm_sandbox.py` (Goal 0005 freeze §8),
under a deny-default `sandbox-exec` profile written for each run. The JVM may
exec only `java`, may not fork or use the network, and may read only the
system, the JDK, the RTS JAR, the program JAR and its own fresh work
directory, which is the only place it may write. The environment is fixed
(`PATH=/usr/bin:/bin`, `LC_ALL=C`, `TMPDIR` set to the work directory), and
there is no standard input. The CPU limit is 7200 seconds. Output is passed on
when the JVM exits. A HotSpot fatal-error report is copied to standard error,
and then the work directory is removed. macOS only.

### Reproduction bundles

`bundle` builds and runs one program at one level, like `build` then `run`, and
writes DIR. DIR holds `modules/` (only the named modules), `ARGS`,
`invocation.json`, `steps.json` (the argv of the frontend, validator, compiler,
link and launch steps, with `{out}`, `{root}`, `{jdk}`, `{python}` and `{java}`
in place of paths), `hashes.json` (frontend, validator sources, compiler JAR,
RTS JAR, the JVM's path, program JAR), `profile.sb`, `jstg/`, `expected.out`
(FILE), `actual.out`, `actual.err` and `status.json`. Write the argument as
`--args=N`, since it may be negative.

`replay DIR` copies the bundle to a fresh directory. It rebuilds and reruns
from the copy alone and compares the status, steps, output, documents, program
JAR and profile with the record.

| Status | `bundle` | `replay` |
|---|---|---|
| 0 | the run matches FILE | the recorded result reproduces |
| 1 | it does not, or the build failed | it does not; the differing parts are named |
| 2 | usage error, or DIR is not empty | usage error, or a tool's hash differs from the bundle's |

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

## Compiler

```sh
java -cp .build/jvm/ghc-jvm-compiler.jar:.build/jvm/ghc-jvm-rts.jar \
    ghcjvm.compiler.Main --jar OUT.jar DOC.jstg.json...
```

`build` runs it; a negative case whose mutation alters a document runs it
directly. All documents form one program; a refused binding is recorded in its
module's link manifest. `--trace-phases` adds diagnostic-only JSON stderr
records (begin/end per phase); durations are inclusive and heap figures
are Runtime-only (not RSS).

| Status | Meaning |
|---|---|
| 0 | every module was emitted |
| 2 | usage error |
| 3 | a document was refused or a module could not be emitted, including a document that nests too deeply to compile |
| 4 | an I/O error |

## Frontend

```sh
ghc-jvm-frontend [--ghc-libdir DIR] --jstg-out DIR [--jstg-no-hook] GHC-FLAGS... MODULES...
```

It compiles like `ghc --make`, always recompiling, and writes
`DIR/<Module>.jstg.json` per module. `--jstg-no-hook` runs the same driver
without the export hook. It refuses `-fobject-determinism`, `-prof`, `-g`,
`-fhpc` and `-j` above 1, on the command line and in any module's `OPTIONS_GHC`
pragma, where the refusal names the module.

| Status | Meaning |
|---|---|
| 0 | every module compiled and has a document |
| 1 | compilation failed |
| 2 | usage error or refused flag |
| 3 | a module failed to serialize or produced no document |

## Goal 0005 tooling

These tools read JSTG v2 documents and never run the compiler.
`make goal0005-tests` runs their tests. `docs/testing/GOAL-0005-FREEZE.md`
fixes their rules.

```sh
python3 scripts/goal0005_classify.py --entry M.entry --reference REF.json \
    --level -O0 DOC.jstg.json... --level -O1 DOC.jstg.json...
python3 scripts/goal0005_audit.py --entry M.entry \
    --level -O0 DOC.jstg.json... MANIFEST.link.json... --level -O1 DOC.jstg.json... MANIFEST.link.json...
python3 scripts/goal0005_expected.py --write [PROGRAM...] | --check [PROGRAM...]
python3 scripts/goal0005_expected.py --write-status [CASE...] | --check-status [CASE...]
```

- **Classifier** (freeze §7.1, §7.5, §7.6): prints one JSON verdict. For each
  level it gives the feature vector, the categories whose predicates hold, the
  local known functions and the well-formedness errors. `REF.json` maps each
  level to a pragma-free reference module's `opt_flags`. Exit status: 0
  classified; 2 usage; 3 a document refused (wrong `opt`, differing
  `opt_flags`, no entry).
- **Audit** (freeze §7.8): prints every out-of-scope form in a reachable
  binding that its link manifest does not record as refused. Exit status: 0
  none; 1 a violation; 2 usage.
- **Capture** (freeze §7.4): the oracle `ghc` builds each positive program in
  `oracle/0005/corpus/` at both levels, or only the named programs, and runs
  it in the same sandbox, with the store directories of the libraries it links
  as its only other inputs. `--write` refuses before writing anything if an output it would write
  exists, a name is not a positive program, an `ARGS` is not a signed 64-bit
  integer, or a module carries an `OPTIONS` pragma. A later commit adds
  programs with `--write NAME...`; frozen outputs are never replaced.
  `--check` compares. `--write-status` and `--check-status` do the same for
  negative cases outside N11, recording each native run's exit status in
  `oracle/0005/expected/<N><level>.status`. Exit status: 0 success; 1 refused
  or different.
- **Differential runner** (freeze §7.1, §7.4, §7.5, §7.8):
  `tests/goal0005/test_corpus_differential.py` runs in `make goal0005-tests`
  and so in `make check`; `make goal0005-corpus` runs it alone. It
  refuses first if a corpus file or expected output is untracked or modified.
  For each positive program and level it builds with `scripts/ghc_jvm.py
  build`, runs the JAR, compares standard output byte for byte with
  `oracle/0005/expected/<P><level>.out`, and runs it again under
  `-Xverify:all`. It classifies the documents against a reference module built
  by the same frontend, checks feature-vector and within-category
  distinctness, and audits the manifests. A failing program is a failing
  subtest. Its runs are sandboxed (§8). Not yet covered: recorded standard
  error.
- **Stack and fuel** (freeze §9): `tests/goal0005/test_stack.py`, in `make
  goal0005-tests`, runs every deeply recursive positive program at its `ARGS`
  (at least 1,000,000) under `-Xss256k` and `-Xint`, and checks every tail
  loop's body for non-tail calls (`goal0005_classify.loops`), its yields at
  fuel 65,536 and 1,000, and its `frames=` count at `ARGS` and `ARGS // 10`.
- **Live extent and state scan** (freeze §11, F7):
  `tests/goal0005/test_state_and_extent.py`, in `make goal0005-tests`, runs
  every positive program at both levels with `--check-live-extent` against its
  oracle output. It also scans every generated class with `javap -c -p`.
  Outside a constructor it reports `putstatic`, a `putfield` to a field
  outside `ghcjvm/rts/`, a call of `System.arraycopy` or `java.util.Arrays`,
  and every array store except a register write (`getfield Fiber.w` or
  `Fiber.r`, an index, a value, the store) or the fill of a field array just
  created (`newarray` or `anewarray`, `dup`, an index, a value, the store).
- **Allocation scan** (AC4, freeze §7.2 P11): `tests/goal0005/test_no_abi_tuple.py`,
  in `make goal0005-tests`, builds every P11 program at both levels and reports
  any `new`, `newarray`, `anewarray` or `multianewarray` outside a constructor.
  Its control finds P05MultiField's constructor allocation.
- **Sandbox** (freeze §8): `tests/goal0005/test_sandbox.py`, in `make
  goal0005-tests`, checks the profile's rules by dropping each one. It runs a
  planted Java probe (`tests/goal0005/SandboxProbe.java`) unsandboxed and
  sandboxed, checks the wall timeout, the output cap and `RLIMIT_CPU`, sends
  SIGKILL and SIGSEGV and checks the cleanup, and runs the native harness
  sandboxed.
- **Determinism** (freeze §10): `make goal0005-heavy EVIDENCE=DIR`, outside
  `make check`, runs `scripts/goal0005_determinism.py whole` (3 fresh clones of
  HEAD, every corpus program at both levels) and `subset` (20 builds per level
  of the chosen programs under varied working directory, module order,
  TMPDIR, PYTHONHASHSEED, LC_ALL, TZ, umask and unique flags). Each compares
  build statuses and the SHA-256 of every JSTG document, JAR entry and JAR,
  and writes its records to DIR. Exit status: 0 identical; 1 a difference,
  listed; 2 usage or setup. `tests/goal0005/test_determinism_tooling.py`, in
  `make check`, holds the comparison's controls.
- **Reproduction bundles** (freeze §12): `make goal0005-bundles BUNDLES=DIR`
  runs `scripts/goal0005_bundles.py`. For every positive program and level it
  writes a bundle against the frozen output. It removes the bundle of a matching
  run, keeps and replays the bundle of a failing one, and exits 1 if any
  program fails. `tests/goal0005/test_bundle.py`, in `make check`, bundles a
  planted mismatch and replays it from the bundle alone.
- **Negative corpus** (freeze §7.3): `tests/goal0005/test_corpus_negative.py`
  runs over every case whose `CATEGORY` starts with `N`, in `make
  goal0005-tests` and so in `make check`; `make goal0005-negative` runs it
  alone. `EXPECT` is JSON: `mutation` (null, or `{"name", "args"}`) and, for
  `-O0` and `-O1`, `tool`, `argv`, `status`, `phase` and `diagnostic`, a
  substring of the tool's output. `scripts/goal0005_negative.py` holds the
  mutations and the comparison; `tests/goal0005/test_negative_tooling.py`, in
  `make check`, holds their controls.
  - Tools and phases: `build` frontend 1, validator 3, compiler 4, link 5,
    timeout 6; launcher (`ghc_jvm.py run`) link 3, fault 4, load 5; compiler
    refused 3; validator refused 3. After a build-phase failure the output
    directory holds only `src/`, `jstg/` and `ghc/`.
  - Argv placeholders, each a whole argument: `{driver}` (python3 and
    `scripts/ghc_jvm.py`), `{java}`, `{out}`, `{modules}`, `{level}`, `{jar}`
    (a clean build of the case, mutated if a mutation is named), `{rts}`,
    `{compiler_cp}`, `{docs}` (documents a document mutation produced),
    `{out_jar}`.
  - Mutations: `manifest-drop-identity` (`module`, `names`),
    `manifest-other-rts-abi` (`rts_abi`), `stale-document` (`take`: modules
    whose documents come from the case's `stale/` sources),
    `deepen-document` (`module`, `binding`, `depth`).
- **Committing corpus changes** (freeze §7.4): both corpus runners refuse
  corpus files and expected outputs that are untracked or modified at `HEAD`,
  and both run in `make check`. A commit that adds or changes files under
  `oracle/0005/corpus/` or `oracle/0005/expected/` therefore cannot pass
  `make check` while staged. Make that commit first, with no other change;
  then run `make check` on the committed tree. If it fails, `git reset --soft
  HEAD~1` undoes the unpushed commit before anything else lands. The commit
  message says that its gate ran after the commit. A program committed ahead
  of the lowering it needs (freeze §7.4 requires that order) fails the
  differential runner for exactly that program: its commit message says so,
  the failure must name nothing else, and the lowering commit follows at once
  and must pass `make check`.

## Corpus expected outputs

```sh
python3 scripts/goal0022_expected.py --check
```

Rebuilds each positive corpus program with the oracle `ghc` binary and compares
its output with `oracle/0022/expected/`. `--write` records every output, and
refuses before writing anything if any of them already exists.

## Native driver retirement gaps (provisional, bound results only)

Accepted R stays exactly scoped and unchanged: the normal command
`bin/jvm-unknown-java25-ghc` is qualified for fresh-Hello compile,
preserved failed rebuild, and two copied no-Python JAR runs,
carrying the exact `170` UX plus `4+2` evidence (record
`59be2dba`). That R scope does not cover the installed-CLI Fresh
Hello row below, which stays UNRUN on fixtures only. Accepted N
(the native CLI rows below) is likewise unchanged by the auto
work. Supported setup enters through
`nix develop -c make prepare-demo` for demo inputs and
`make install-native-command PREFIX=<new-dir>` for the opt-in
install, which keeps the `-native` dev-compat name.
Goal29 (whole native backend) is distinct from driver
retirement and stays incomplete; the Java codegen/API writer
stays intermediate. The A+B auto 3 cases passed combined on
product CLI `8e56` / compiler `da22` / prefix `656`, but the new
Auto closed-NoPython proof is still owed and genuine parked
inputs stay UNRUN. Remaining native-backend limits: plan-auto
selection, order-family captures, wakeup live pipe, and the
stale historical `42bc` provenance (retained while actual
`3d67` is authoritative; maintenance backlog, not a blocker).

| Obligation | Carries (exact inputs) | Still missing |
| Fresh Hello via installed CLI | — | UNRUN (fixtures only) |
| 4/4 basenames, 36 checks | CLI `170dac1e` + fixtures | — |
| Default-out, -o, spaces | outcomes default + `-o` | post-fix spaced requal |
| `--help`, `--version`, `-O` | `--version` at install | `--help`, CLI `-O` legs |
| Local modules, no `--home` | explicit-home pre-fix | post-fix default requal |
| Changed-source freshness | pre-fix helper change | post-fix rerun |
| Missing dep, failed fresh | refusal + 38.9s no-final | post-fix missing-module |
| Prune equivalence | `0aaaa` + NoPy 2 prune (`170` only) | — |
| Validation parity | `29f` 37+15 while closure same | — |
| No-Python denial | 4+2 PASS + audit (`170` only) | alias/Goal still gated |
| Auto ONE/ZERO/MULTIPLE (combined 3/3) | product CLI `8e56` / compiler `da22` / prefix `656`: ONE 9-row receipt, ZERO exact Hello, MULTIPLE 1/1 | closed-NoPython proof still owed |
| Goal29 whole backend | 9 plan lanes + checks wired, scoped family actuals | actuals beyond scoped families, closed proof |


## Unary floating-point native-plan checks

The separate unary source family handles the original direct `negateFloat#`
and `negateDouble#` workers with the existing v1.1 LONG bit-operation gate.
It preserves the explicit Haskell stack and word-bank transport. It does not
extend ADR 0028's addition-only source envelope.

After acquiring the existing single heavy-job lease and passing fresh resource
admission, build and run the focused checks with the pinned environment:

```sh
nix develop -c make native-fp-negate-check-build native-fp-negate-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-negate-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-negate-route-check +RTS -N1 -M384m -RTS
```

These commands and the fresh-source native/JAR acceptance cases are currently
**UNRUN** under the host resource hold. Synthetic routing and arithmetic checks
do not prove the actual GHC worker shape or successful installed compilation.
The committed original Float/Double fixtures cover signed zeros, subnormals,
finite extremes, infinities and NaNs. Non-NaN results require exact bits; NaNs
are compared by classification, without payload, sign or quieting claims.


## Raw FP bitcast native-plan checks

The four direct `Float#`/`Word32#` and `Double#`/`Word64#` bitcasts use
the existing raw LONG carrier and v1.1 gate. They do not materialize a Java
float/double or perform numeric conversion. Both 32-bit directions preserve
the canonical low32 bits; both 64-bit directions preserve all64 bits.

With the existing heavy-job lease and fresh resource admission:

```sh
nix develop -c make native-fp-bitcast-check-build native-fp-bitcast-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-bitcast-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-bitcast-route-check +RTS -N1 -M384m -RTS
```

All Haskell builds/checks, original-source captures and native/JAR cases are
currently **UNRUN**. This family requires exact raw NaN bits, including sign,
payload and signaling bits. Arithmetic's classification-only convention is
not sufficient. The four original fixtures observe immediate raw inverse
casts and unsigned word output; a mismatch remains a failure or unsupported
result pending a decision. No broader FP or compiler compatibility follows.

## Unary FP absolute-value native-plan checks

The separate `fabsFloat#` / `fabsDouble#` source family uses existing v1.1
LONG sign-clear masks. With the single heavy-job lease and fresh admission:

```sh
nix develop -c make native-fp-abs-check-build native-fp-abs-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-abs-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-abs-route-check +RTS -N1 -M384m -RTS
```

These builds/checks, fresh captures and native/JAR cases are **UNRUN**.
Non-NaN magnitude bits must match exactly, including both zero signs becoming
+0. NaNs are observed by classification for arithmetic acceptance. This does
not qualify raw fabs-to-bitcast NaN payload/sign/signaling compositions.
The separate raw-bitcast family retains its exact-all-bits requirement.
