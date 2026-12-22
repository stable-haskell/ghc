<!-- SPDX-License-Identifier: Apache-2.0 -->
# Usage

## Goal 0037 development compiler

Use the pinned GHC 9.14.1 environment with Cabal and a JDK 25. The stage 1
driver captures STG in process. For example, compile a typed integer entry
through the binary MSTG pipe.

```sh
make -f mk/goal0037-stage12.mk stage1
export GHC_JVM_GHC_LIBDIR="$(ghc --print-libdir)"
compiler=.build/goal0037/stage1/ghc
work=$(mktemp -d)
printf 'module Value where\nentry :: Int\nentry = 42\n' > "$work/Value.hs"
"$compiler" --dump-bmstg - "$work/Value.hs" |
  "$compiler" --from-bmstg - --to-target=jvm > "$work/value.jar"
java -Xverify:all -jar "$work/value.jar"
```

For direct compilation, use `"$compiler" --target=jvm -O1 -i"$work" -o
"$work/direct.jar" "$work/Value.hs"`. This development path still has
limited target coverage. A successful stage 1 build does not establish
self-hosting or production RTS compatibility.

When linking a production JVM executable, use `-with-rtsopts="-G3 -A64k"`
to supply defaults. Both the direct link and `--make` accept the flag.
The last `-with-rtsopts` value and the last explicit `-rtsopts` policy
win independently. A payload alone selects the `some` policy. Bare
`-rtsopts` selects `all`. The JAR reads its defaults first, then processes
`GHCRTS` and command-line RTS arguments according to the policy. The
compiler rejects defaults on compile-only and serialized IR routes.

The native session accepts the linked GHC library's flags. Select it
with `-fasm` for native compilation, for example
`"$compiler" -fasm -c "$work/Value.hs" -odir "$work" -hidir "$work"`.
Cabal can use the same binary with `--with-compiler` and the pinned
distribution's `--with-hc-pkg`. Keep `GHC_JVM_GHC_LIBDIR` set when
the compiler lives outside that distribution.

`make -f mk/goal0037-stage12.mk stage2` rebuilds the four local packages
with the stage 1 driver in a fresh build directory. Both stages link
against the pinned GHC library. The separate
`stage2-deterministic-rebuild` target uses pinned GHC for both builds.

For compiler-only iteration, run `make -f mk/goal0037-stage12.mk stage1-compiler`.
It reuses the stage 1 Cabal cache and publishes the checked executable at
`.build/goal0037/stage1-compiler/ghc`. The existing stage 1 pair stays intact.
Run the full `stage1` target when you need matching `ghc` and `ghcd` binaries.

## Goal 0037 production JVM compiler

Start with the matching patched 9.14 frontend, its library directory and
source tree, the pinned JDK 25 and a completed stage 1. Set
`GHC_JVM_GHC_LIBDIR` to that frontend's library directory and
`GHC_PINNED_SRC` to the matching source tree. Use a new prefix and
a clean boot output directory.

```sh
export GHC_JVM_EXE_GHC="$PWD/.build/goal0037/stage1/ghc"
inputs="$(mktemp -d)/inputs"
make production-boot-jar PRODUCTION_BOOT_CAPTURE="$inputs"
export GHC_JVM_PRODUCTION_BOOT_JAR="$PWD/.build/production-boot/boot.jar"
prefix="$(mktemp -d)/toolchain"
make -f mk/goal0037-install.mk install-unified PREFIX="$prefix"
```

The boot target captures the 207 pinned modules plus
`GHC.Internal.Prim.Panic`. It produces a library with a code class and
a link table per module. It refuses to replace an existing output.
The optional `PRODUCTION_BOOT_CAPTURE` keeps the exact documents used
to build this library for the Pixel tests below. Omit it for a compiler-only
installation with temporary documents.

The direct boot target writes `boot.jar.producer-sha256` alongside the JAR.
Keep both files together. The installer checks the compiler and archive hashes
and copies the receipt to `libexec/ghc-jvm/`. The separate
`make prepare-boot-archive-data` route records the same producer identity
in its boot archive evidence. Pixel, NoFib and the JVM wave entrypoint
reject stale evidence before constructing a closure. Rebuild into a clean
output directory and prefix when switching compilers or link versions.

To profile a NoFib program after a run, use
`scripts/nofib.sh temurin-jar@HEAD fast -- --only pidigits --keep-work`.
The runner prints the retained workspace path. Its
`shootout/pidigits/build/program.jar` and `shootout/pidigits/runs/`
remain available even if the output comparison fails. Omit `--keep-work`
to reclaim the workspace automatically.

Link manifests now use `ghc-jvm-link` version 3. A function can carry
`forwarded: true` only when the compiler established that it returns its
callee’s result unchanged. Its class binds the exact manifest bytes in
`GhcForwarders`. Preserve the pair when pruning. A v2 archive needs a
fresh build. Editing the version field cannot supply forwarding evidence.

Rebuild wired images with the current runtime. Fast replay requires epoch 2
so that an older plan cannot silently drop the Haskell exception renderer.
When the archive provides `GHC.Internal.Exception.Type.displayExceptionWithInfo`,
the pruner keeps it and its dependencies. The RTS schedules it on a Haskell
fiber with the original `SomeException`. This works with user FFI disabled.
Archives without this optional function retain the fallback diagnostic.
If reporting an exception in a Haskell callback itself raises an
`IOException`, the runtime prints GHC's fixed reporting-failure message
and exits with status 1. An explicit `ExitCode` still takes precedence.

The installer stages the JVM runtime classes, pinned bcprov, licenses
and the signal library for the current host. Keep the matching GHC
library directory available to the installed compiler.

Alternatively, `make install-demo PREFIX="$prefix"` installs the same
compiler and adds a `bin/jvm-unknown-java25-ghc` symlink to `bin/ghc`.
Choose one installation target per fresh prefix.

For a one-shot JVM run, set `JAVA_HOME` to an absolute JDK 25 home and
run `"$prefix/bin/ghc" --run -iapp app/Main.hs -- first "second arg"`.
The installed compiler builds a temporary production JAR and starts
`$JAVA_HOME/bin/java` in the same working directory and process group.
Arguments after `--` reach the program literally, including `@file` and
`+RTS`. The command returns the guest's exit status. Standard streams
and the enclosing sandbox are inherited. The child receives only
`PATH`, `HOME`, `LANG`, `LC_ALL`, `LC_CTYPE`, `TZ`, `TMPDIR` and `JAVA_HOME`.
For untrusted input, run the entire command under the same filesystem,
network and resource restrictions as the generated program.

Compile a program outside the source tree with the installed driver.

```sh
example=$(mktemp -d)
(
  cd "$example" || exit 1
  unset GHC_JVM_PRODUCTION_BOOT_JAR GHC_JVM_EXE_GHC GHC_JVM_GHC_LIBDIR
  printf '%s\n' 'module Main (main) where' 'main :: IO ()' 'main = putStr "Hello JVM!"' > Hello.hs
  "$prefix/bin/ghc" --target=jvm Hello.hs -o Hello.jar &&
    "$JAVA_HOME/bin/java" -Xverify:all --enable-native-access=ALL-UNNAMED -jar Hello.jar
)
```

The program prints `Hello JVM!`. The installed driver resolves the
production assets from its prefix. For development builds, select the
production ABI with `--rts-abi=production` and supply the boot library
with `--boot-jar`. Unsupported production requests fail without retrying
through the bridge.

To build the same program in a named home unit, specify the output explicitly.
Run this in the example directory with the same installed prefix.

```sh
"$prefix/bin/ghc" --make --target=jvm --rts-abi=production \
  --boot-jar "$prefix/libexec/ghc-jvm/boot.jar" \
  -this-unit-id=c Hello.hs -o Make.jar
"$JAVA_HOME/bin/java" -Xverify:all --enable-native-access=ALL-UNNAMED -jar Make.jar
```

The compiler records the synthetic entry as `c/:Main.main`. The entry and
declaring module must agree on the unit. Use `-main-is Other.start` to select
a different entry definition. Omitting `-this-unit-id` selects `main`.
This path accepts one home unit and refuses duplicate or malformed unit IDs.

### Reduce startup time for repeated launches

The installed compiler produces a standalone JAR. For a trusted program
that runs many times, you can prelink a copy and train a JDK 25 Leyden
cache for that exact copy. Prelinking records the link plan and the
digests of the reachable classes and manifests. The training run executes
the program, so choose arguments whose side effects are safe to repeat.

Run this Bash example in the directory containing `Hello.jar`. It keeps
the original JAR intact and stores the new files under a fresh directory.

```bash
(
  set -euo pipefail
  umask 077
  work=$(mktemp -d "$PWD/prelink.XXXXXXXX")
  mkdir -p "$work/META-INF/ghcjvm"
  app="$work/Hello.jar"
  cp Hello.jar "$app"
  java="$JAVA_HOME/bin/java"
  flags=(-Xrs -Dghcjvm.reexec.xrs=true --enable-native-access=ALL-UNNAMED
         -XX:-DontCompileHugeMethods -XX:+UseCompactObjectHeaders)
  image=META-INF/ghcjvm/wired-image.bin
  timeout 180 "$java" "${flags[@]}" -cp "$app" ghcjvm.rts.WiredImage "$app" "$work/$image"
  timeout 180 "$JAVA_HOME/bin/jar" --update --file "$app" --no-compress -C "$work" "$image"
  timeout 180 "$java" "${flags[@]}" -Xverify:all -jar "$app"
  timeout 180 "$java" "${flags[@]}" -XX:AOTMode=record \
    "-XX:AOTConfiguration=$work/app.aotconf" -jar "$app"
  timeout 180 "$java" "${flags[@]}" -XX:AOTMode=create \
    "-XX:AOTConfiguration=$work/app.aotconf" "-XX:AOTCache=$work/app.aot" -jar "$app"
  timeout 180 "$java" "${flags[@]}" -XX:AOTMode=on "-XX:AOTCache=$work/app.aot" -jar "$app"
  printf '\nPrelinked program and cache in %s\n' "$work"
)
```

Repeat the final launch with the same JDK, flags, absolute JAR path
and cache. `-XX:AOTMode=on` makes cache loading mandatory. Add
`-Xlog:aot*=info:stderr` to inspect the mapping. Rebuild from the
original program after any JAR, runtime, JDK or VM layout change.
The prelinked JAR also works without the two AOT flags. For a single
launch the extra linking and training work can outweigh the savings.

### Resume a single-module JVM executable

Use the same production boot JAR for capture and re-entry. This keeps
GHC's IO startup wrapper in the serialized module. The installed driver
also accepts literate Haskell input with a `.lhs` suffix.

```sh
(
  set -eo pipefail
  cd "$example"
  ghc="$prefix/bin/ghc"
  boot="$prefix/libexec/ghc-jvm/boot.jar"
  "$ghc" --rts-abi=production --boot-jar "$boot" --dump-bmstg - Hello.hs |
    "$ghc" --rts-abi=production --boot-jar "$boot" --from-bmstg - --to-target=jvm > resumed.jar
  cmp Hello.jar resumed.jar
)
```

To inspect the text form, use `--dump-mstg -` and `--from-mstg -`
instead. Use a file path in place of the input dash to replay a saved
module. Executable pipes support the default `main` entry.

### Inspect final STG

Use `-ddump-stg-final` on Haskell source to inspect the pinned GHC
frontend's final STG. The driver routes the dump to stderr so stdout
can carry a binary artifact. Add `-ddump-to-file` to send the dump to
GHC's dump file. For example, run the following in the example directory.

```sh
"$prefix/bin/ghc" --make -c -O -ddump-stg-final -dsuppress-uniques Hello.hs
```

Use `-ddump-mstg` to inspect the lowered module during compilation.
For a replayable stream, use `--dump-mstg -` or `--dump-bmstg -` as
above. A serialized MSTG input cannot reproduce the earlier STG dump.

### Run an upstream Pixel case

On macOS, use the matching upstream testsuite source and `ghc-pkg` in
the pinned environment. Set `GHC_JVM_TEST_COMPILER_PROFILE` and
`GHC_JVM_TEST_RUNTIME_PROFILE` to the absolute paths of the two owned,
restricted Seatbelt profiles. Use the installed compiler and matching boot
library from the same clean revision.

```sh
export GHC_JVM_BOOT_DOCS_DIR="$inputs/docs"
export GHC_JVM_PANIC_DOC="$inputs/GHC.Internal.Prim.Panic.jstg.json"
export GHC_JVM_EXE_GHC="$prefix/bin/ghc"
export GHC_JVM_PRODUCTION_BOOT_JAR="$prefix/libexec/ghc-jvm/boot.jar"
scripts/pixel.sh "temurin-jar@$(git rev-parse HEAD)" normal -- --only arith001
```

The Python test harness builds the testsuite library, combines it with
the boot library and runs the upstream test driver. The installed compiler
itself needs no Python interpreter. A single passing case only covers that
case and way.

Installed unified `temurin-jar` runs in the `normal` way start two sandboxed
`ghc --daemon` workers by default. They share the work of a six-thread run.
Each worker keeps the validated boot and library index in memory and starts
a fresh GHC session for each eligible compilation. The harness checks the
compiler, runtime, libraries, validator and daemon against the pool's SHA-256
fingerprint and file snapshots. It shuts down the pool when the run ends.

Set `GHC_JVM_PIXEL_DAEMON=0` for a cold comparison. To check actual use,
set `GHC_JVM_PIXEL_TIMING` to a fresh absolute file path outside the
installed prefix. Count completed `pixel-request` lines there. A run can
continue cold if the pool fails to start. Ineligible calls also run cold.
The harness never retries an already submitted request after a transport
failure. A dry run does not start workers.

### Plan a three-Mac rerun of unexpected failures

Use the previous full run's merged JUnit and the current registered test
names, one per line. From a clean checkout, preview the selection with

```sh
timeout 120 python3 scripts/pixel_3mac_orchestrator.py --dry-run dispatch \
  --target temurin-jar --way normal --rev "$(git rev-parse HEAD)" --threads 6 \
  --failures-from "$previous/merged-junit.xml" --registered-names "$names"
```

The preview lists each shard without syncing or enqueueing. Only unexpected
failures in the requested way enter the selection. To specify a subset
directly, replace `--failures-from FILE` with repeated `--only NAME` options.
Use `collect --fail-only --no-ingest` with the same target, way and remote
directory to collect a partial run. The merge writes
`failonly-merged-junit.xml`. Keep the last full dashboard baseline until
the next full sweep completes.

### Pixel input directories

On the unified route, directory inputs are copied into the test's private
`.run` directory. Nested symlinks stay symlinks. A symlink in place of
the input directory itself is refused. Within a home-unit file, a bare
`-i` resets that unit's import search path. Subsequent `-iDIR` options
add directories in order. The compiler also accepts `-hidden-module M`
on compile-only builds.

Use `-working-dir src -iincl Main.hs` to compile `src/Main.hs` with
`src/incl` on the search path. GHC searches `src` first unless you reset
the path. The process stays in the test directory.

For a sequence of one-shot `-c` commands in the same Pixel test, compile
dependencies first. The driver checks the private GHC interfaces and
their matching serialized modules before reuse. Explicit `--make`
loads the module graph. Add `-no-link` to compile a graph containing
`Main` without publishing an executable.

### Read ghc-ng artifact expectations

To see the reviewed JVM artifact for each native size measurement alongside
the recorded upstream result, select one exact run from the Pixel store.

```sh
python3 scripts/testsuite_pixel_matrix.py expectations \
  --catalog docs/testing/testsuite-catalog.json \
  --runs docs/reports/testsuite-pixel-normal.json \
  --target temurin-jar --way normal --commit d0ef3d9b5
```

The [ADR 0034 overlay](docs/adr/0034-ghc-ng-expectation-overlay.md) covers
the pinned normal runs for `temurin-jar` and `graal-jar`. A null upstream
value means no recorded outcome. The command leaves the run store and
scores untouched. To verify the separate artifact contracts, use the
installed compiler test environment with `GHC_SRC` set to the raw pinned
GHC testsuite source and run

```sh
python3 -m unittest tests.foundation.test_ghc_ng_expectations_triad \
  tests.foundation.test_ghc_ng_artifact_contract_triad
```

### Pixel cases with an explicit C dependency

Pixel uses the JVM path by default. A test must supply a listed C source
and declare the matching foreign import to call a companion library.
The `pixel-runner` shell sets `GHC_JVM_TEST_C_INDEX`. To set it manually
from the repository root, run

```sh
store=$(nix build --offline --no-write-lock-file --max-jobs 1 --cores 2 \
  --no-link --print-out-paths .#pixel-c-companions) &&
  export GHC_JVM_TEST_C_INDEX="$store/manifest.json"
```

The pinned manifest binds source files and library images by SHA-256.

| Required files | Symbol | Signature |
| --- | --- | --- |
| `T23034_c.c`, `T23034.h` | `t_printf` | `int64,int32,int16,int8->void` |
| `T22012_c.c` | `test` | `void->void` |
| `PrimFFIInt8_c.c`, `PrimFFIInt16_c.c`, `PrimFFIInt32_c.c` | `add_all_int8`, `add_all_int16`, `add_all_int32` | Ten signed arguments and one signed result at the named width |
| `PrimFFIWord8_c.c`, `PrimFFIWord16_c.c`, `PrimFFIWord32_c.c` | `add_all_word8`, `add_all_word16`, `add_all_word32` | Ten unsigned arguments and one unsigned result at the named width |

The integer-result imports use safe `ccall`. The compiler checks each
argument and the result against the manifest. The RTS parks the calling
fiber while a worker calls the library through the JDK foreign function
API. A negative signed result is ordinary return data.

An unlisted C source, a hash mismatch or a missing index causes the
adapter to refuse the request. It never compiles caller-provided C files
or falls back to a process symbol.

### Allocation limit grace in Pixel

The testsuite target wrapper accepts one `-xq<size>` in `+RTS ... -RTS`.
Use an integer with an optional `B/K/M/G/T/W` suffix. The wrapper checks
the size in bytes (4096 through 2^63 − 1), rounds down to a 4096-byte
block and sets `-Dghcjvm.rts.allocLimitGrace=<bytes>`. It rejects missing,
fractional, duplicate and out-of-range values. Running `java -jar`
directly bypasses the wrapper, so `RtsFlags.parse` rejects `-xq`.

## Goal 0022 toolchain (historical reference)

Older sections below describe the previous split driver and its development
checks. Commands that require `ghc-jvm-compiler.jar`, the legacy Python
installer or Java compiler entry points are obsolete. Use the unified
installation above for new builds. The retained JVM module is the runtime.

## Build the tools

| Command | Produces |
|---|---|
| `make oracle-gcroot` | `.gcroots/native-ghc-oracle`, a GC root for the Goal 0020 oracle |
| `make frontend` | `.build/frontend/bin/ghc-jvm-frontend` (needs `nix build --impure`, only for `builtins.storePath`) |
| `make jvm` | Production RTS and its test classes under `.build/jvm/` |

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

### Frontend producer seed record

The Nix-built frontend bakes the oracle store path into the binary, so
the stage sandbox must be allowed to read the oracle tree even though
the install only copies the frontend. `make prepare-demo-producer-seeds`
emits `demo-bootlib/frontend-producer-seeds.txt` from the EXISTING bound
producer (never a rebuild; refuses when the frontend binary, the
snapshot, or the accepted oracle provenance is missing): line 1 is
`frontend <64 lowercase hex>` (the emitter hashes the actual
`--frontend` file bytes and refuses on mismatch), and the remaining
1..64 lines are top-level `/nix/store/` roots (the Nix-built frontend
output root plus the oracle root from the accepted hash-bound
`artifacts/native-ghc/manifest.json`, the same source the frontend Nix
build bakes into `Paths.hs`). Overrides for existing producers:
`PROD_FRONTEND_BIN=`, `PROD_FRONTEND_ROOT=`, `PROD_ORACLE_ROOT=`.
A retained standalone (non-Nix) frontend is migrated explicitly with
`make migrate-830-producer-seeds
FRONTEND830=<binary> ORACLE830=<store root> OUT830=<record>`
(no defaults: every path is supplied, the actual oracle seed is the
only root recorded, and values come from Root-held accepted receipts).
`install-demo` carries the record into `$prefix/libexec/ghc-jvm/`;
`install-tool-runtime-roots` validates it with the helper's
`--validate` mode (strict v1, exactly the native parser bounds) BEFORE
the closure query, re-hashes the installed frontend against the bound
SHA (stale refuses), and only then appends the roots to the read-only
offline `nix path-info --recursive` query. A missing, invalid, stale,
NUL-carrying, blank, duplicate, or whitespace-split record refuses with
the query never invoked and old records preserved. Pathname expansion
is disabled after the intentional frontend-tools enumeration, so a
valid `?` root reaches the query as exact argv. Discovery binds the
record (SHA must equal the accepted index frontend hash) and requires
its seeds in the recorded query seeds and closure roots; the stage
grant then covers the oracle tree through the expanded closure with no
new executable, write, PATH, or network grant.

```sh
make frontend prepare-demo-stage prepare-demo-producer-seeds
python3 tests/e2e/test_frontend_producer_make_mock.py
```

`prepare-demo-stage` chains the emission itself once the snapshot is
staged whenever the default Nix frontend symlink (or an explicit
`PROD_FRONTEND_ROOT=` override) is present, so the normal
`prepare-demo`/`prepare-demo-stage` into `install-demo` route carries a
mandatory record; without either it warns and leaves the snapshot
record-free (emit explicitly or migrate), and `install-demo` still
refuses a record-free snapshot loudly. A standalone retained frontend
(with no store symlink at all) must use `migrate-830-producer-seeds`
with Root-supplied receipt values; the migration target never invents
a Nix frontend output.

The offline emitter and its pure grammar mirror
(`native-hs/frontend-producer/`,
`tests/e2e/test_frontend_producer_record.py`) pin the same v1 bounds;
`make native-frontend-producer-check` runs the helper checks (Haskell
build/run owned by Root). The mock-Make suite above exercises the real
recipes (prepare emit, validation gate, exact query argv with a `?`
root, refusal-before-query, stale refusal, old-record preservation)
with a logging query stub instead of the Nix daemon.

## Narrow-memory interoperability regression

After the pinned RTS/test build, run the focused regression through the
existing one-heavy controller:

```sh
nix develop -c make rts-memory-narrow-mix-check BUILD_ROOT=<owned-build-root>
```

It checks ByteArray/borrowed-Addr narrow CAS on the same pinned storage:
win/loss witnesses, signed/unsigned views, untouched neighbors and bounded
mixed contention. The recipe uses prebuilt classes; it does not rebuild RTS.
`MEMORY_NARROW_MIX_RTS_CP` and `MEMORY_NARROW_MIX_TEST_CP` can select an
unchanged qualified RTS jar and separately compiled test classes.

The maintained Java case passed45 checks against the qualified421-class RTS.
The [Haskell fixture](jvm/rts/test/ghcjvm/rts/fixtures/muse-memory/README.md)
has a fresh pinned-GHC16-row reference capture, with two initial hand-oracle
sign errors corrected explicitly. Its compiled-Haskell/JVM leg is still unrun;
these component results are not broader compatibility or official-harness passes.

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

## Upstream GHC testsuite harness

`nix develop -c make ghc-testsuite-adapter-check` runs the pure compiler/config,
JAR-wrapper and entry controls. It launches no GHC, Java or official harness;
these controls alone do not qualify compiled Haskell.

The execution milestone is in
[Goal 0029](goals/0029-minimal-jdk-haskell-backend.md#upstream-ghc-testsuite-harness-integration).
The first direct official-harness invocation passed the unchanged
`codeGen/should_run/cgrun003` using fresh source and the installed native
compiler: stdout `42\n`, empty runtime stderr and exit 0, matching fresh
native GHC. Upstream reported one normal-way pass and one `g1` skip.
The 227 declarations in the initial planning pool are not qualified by this
result. Auxiliary Git-history/uniques checks were skipped; no performance
qualification is claimed. Goal 0017's broader campaign remains separate.

The maintained entry is `scripts/ghc_testsuite_run.py`. Its Make target
`ghc-testsuite-check` defaults to that one case, normal way and explicit
`-O0`. The maintained entry/Make target passed the same one-case check: a
fresh JVM compilation matched the exact-bound native oracle, with one normal
pass and one `g1` skip. Two further fresh cases passed through this Make
entry: `codeGen/should_run/cgrun007` printed `5\n`, and
`primops/should_run/T21624` printed `True\n`. Both matched fresh native GHC,
with empty compiler/runtime stderr and exit 0. Their exact common flags
were `-O0 -v0 -dcore-lint -dstg-lint -dcmm-lint`; all flags, including
the repeated default/common `-O0`, reached the compiler in order.
The unchanged `codeGen/should_run/NonNativeSwitch` also passed normal way
with its original per-test `-O2`, producing 47 stdout bytes, empty runtime
stderr and exit 0. The observed compiler arguments retain the adapter's
default `-O0` followed by the original `-O2`; the latter wins. Its fresh
native oracle and two standalone JAR launches passed separately.
These are four distinct cases over separately bound recipes, not a
227-case pass rate. It reuses pinned upstream `runtests.py`, discovery, actions,
ways, expected outputs and normalizers. Test flags reach the compiler or
are explicitly refused; setup skips and unsupported requests are not passes.

Report cumulative official evidence without rebuilding:

```sh
nix develop -c make ghc-testsuite-ledger-report
nix develop -c make ghc-testsuite-ledger-check
```

The ledger is `state/ghc-testsuite/ledger.json`. Import a retained official
controller outcome with `python3 scripts/ghc_testsuite_ledger.py ingest RUN_DIR
--bindings ACCEPTED_BINDINGS.json --request CASE_INPUTS.json`; then use the
report target. `CASE_INPUTS.json` is the actual retained runner `run-request.json`
or fixture `inputs*.json`, not a reconstructed outcome. Future official runs
should supply `GHC_JVM_TEST_ACCEPTED_BINDINGS` for the selected installation;
the runner binds its source commit only when prefix and component hashes match.
An arbitrary source-tip environment variable is not verified attribution.

Every result retains source/artifact/profile bindings, full implementation
commit or explicit UNKNOWN, effective ordered arguments and hashed evidence.
Cohort names cannot hide later failures for the same recipe. Reports distinguish
ledger revisions from physical executions, superseded history, stale artifacts,
setup failures, skipped ways and official versus outer-fixture results. Direct
source/capture/Loader diagnostics are not official harness passes. Cursor state
stays under `.build/ghc-testsuite/`; first-report imports are baseline visibility,
not newly implemented support.

The named `ghc-testsuite:T7689:normal` selection now reports **1/1** on
implementation `e8e7c67303c83a6dfe9e259a200b62ce9b57d4ec`; its official harness
PASS and subsequent outer-fixture source-symlink error are recorded separately.
The historical global upstream total remains unavailable.
The 227-declaration planning pool is never a denominator. Each future N/M names
its actual discovered selection and preserves recipe/profile distinctions.
Missing historical timestamps or source fingerprints remain UNKNOWN.

Run the target only as the single heavy job inside the existing admitted
complete-tree resource controller, with these caller-bound inputs:

- `GHC_JVM_TEST_COMPILER`: qualified installed native target compiler.
- `GHC_JVM_TEST_COMPILER_PROFILE` and
  `GHC_JVM_TEST_RUNTIME_PROFILE`: owned, bound compiler and guest sandbox
  profiles outside the writable output directory.
- `GHC_JVM_TEST_WORK_ROOT`: existing empty canonical private owned directory.
- `GHC_JVM_NATIVE_PLAN_LEASED=1`: required selector, **not proof of admission**.

The admitted job command is:

```sh
nix develop -c make ghc-testsuite-check
```

For one different test, set `GHC_JVM_TEST_DIRECTORY` to one of
`codeGen/should_run` or `primops/should_run`, and `GHC_JVM_TEST_ONLY` to its
exact upstream name in that admitted job. Both are passed as single quoted
arguments and validated by the entry. Defaults remain `codeGen/should_run`
and `cgrun003`; upstream expected results and flags remain unchanged.

The outer controller must bind the installed tools/resources, helper/config/
profile bytes and owned paths; refresh ownership, lease and host admission;
deny network; and enforce the existing CPU60, 4GiB tree RSS, 24-process,
32MiB log, 120-second no-output and 600-second total limits, including the
90-second cleanup reserve. Profiles must cover the work root's
`discovery`, `tmp` and `home`; compiler profiles need readable working
directories. The trusted official controller stays outside the compiler and
guest sandboxes. The adapter and wrapper sandbox their own children once.

The entry creates only owned discovery/output directories, a copy of the
upstream timeout tool with its pinned-Python shebang, and a request record.
It retains raw outputs, JAR, summary and JUnit data for outer cleanup/retention;
the request record is not an outcome. Relative discovery prevents the
upstream temporary-output prefix from escaping. No native-oracle execution,
supervisor, result normalization or outcome counter is added by this entry.

For an explicitly different selection, use the same admitted controller and
pinned Python, for example:

```sh
PINNED_PY -B scripts/ghc_testsuite_run.py --work-root ABS_EMPTY_OWNED \
  --directory primops/should_run --only CmpInt16 --only CmpWord16
```

The selected source profile is pinned GHC 9.14/base 4.22, Java 25,
macOS arm64/JVM64, JSTG 2.2-draft and RTS 0.4-draft. The recipe does not claim
other ways, package databases, profiling, interpreter support or GHC's
native lint/diagnostic recipe. Upstream Python is test tooling.

The native CLI verbosity slice accepts exact `-v0` while preserving
diagnostics and explicit `--timings`. Its 28 compiled controls and fresh
default, quiet, timed-default and timed-quiet copied-JAR pairs passed,
with syntax/identity/parser refusal checks and cleanup. These results are
bound to the qualified installation; they are not broad compatibility. Under the admitted controller, its focused
build target is `native-cli-verbosity-check-build`, and its maintained
end-to-end selectors are `NativeCliVerbosity.test_auto_default`,
`test_auto_quiet`, `test_auto_timed_default` and `test_auto_timed_quiet`
in `tests/e2e/test_native_cli_verbosity.py`. Run only the required mode;
unchanged accepted evidence need not be repeated. The upstream adapter's
exact `-v0` and three lint flags were qualified by the two additional
official cases above. Other requested flags still need their own
supported implementation or an explicit refusal.

The frontend-check slice forwards exact `-dcore-lint`, `-dstg-lint` and
`-dcmm-lint` through the pinned producer. Its 42 compiled controls passed;
fresh Hello with all three flags passed against a native oracle, including
two standalone launches and a syntax-error refusal. Cmm lint checks GHC's native Cmm,
not JVM lowering; the JSTG-only producer does not support Cmm lint.
The focused build target is `native-cli-frontend-checks-check-build`.

`native-cli-opt-level-check-build` builds the focused native `-O0`/`-O1`/`-O2`
parser and frontend-argv controls with that same strict CLI closure. Its
output is `.build/native-cli/bin/native-cli-opt-level-check`. The strict build,
59 optimization controls, 28 verbosity controls and 42 frontend-check controls
passed before installation. The original upstream `NonNativeSwitch`
source-to-JAR check then passed against fresh native GHC `-O2`, followed by
two copied standalone JAR launches. The official harness passed that same
unchanged case through the maintained Make entry. These results do not
establish general `-O2` program compatibility; exact bindings and the preserved
outer-reporting correction are recorded in Goal 0028's CURRENT status.

## Native driver retirement gaps (provisional, bound results only)

The original pinned upstream `cgrun005` now compiles freshly at `-O0` through
`/private/tmp/jvm-ghc-install-0029-cgrun005/bin/jvm-unknown-java25-ghc`.
Its fresh native GHC reference and two copied-only JAR launches print exactly
`196596\n`, with empty runtime stderr and exit 0. The maintained selector is
`NativeClosedLetPipeline.test_cgrun005_matches_fresh_native_and_two_copied_jar_runs`
in `tests/e2e/test_native_closed_let_pipeline.py` (requires the existing bounded
lease and compiler profile). Its three lexical local thunks stay private,
ordinary non-CAF allocations. Retained evidence and JAR are under
`.build/deliverables/cgrun005-batch-20261030/`. The official upstream normal
case also passed; its separate wrapper source-symlink post-check failure and
focused correction remain recorded in CURRENT. This is one program, not
general local-let or Goal 0029 completion.

The original `cgrun004` local-list program now passes fresh native versus
installed compilation and two copied-JAR launches printing exact `9\n`, with
empty runtime stderr and exit 0. Its official upstream normal case also passes
(one normal pass, one skipped `g1` way). The source-construction regression is
maintained as `nix develop -c make compiler-native-list-constructor-check`, run
under the existing bounded controller. It generates the native envelope from
the pinned repository fixture, verifies the real generated class and checks
its `9..1` list, explicit tail frame and logical allocation charge.

The original `cgrun006` lazy-list program also passes fresh native and installed
compilation at `-O0`, with two copied-only JAR launches printing exact `13\n`,
empty runtime stderr and exit 0. The accepted installation is
`/private/tmp/jvm-ghc-install-0029-cgrun006`; source/JSTG/JAR receipts and 667
installed bindings are retained in `.build/deliverables/cgrun006-batch-20261030/`.
The official upstream case passes one normal way with one skipped `g1` way.
Run the maintained source, refusal and generated-thunk protocol checks under the
existing bounded controller with
`nix develop -c make compiler-native-lazy-list-take-check`. A subsequent focused
repair closes malformed private-leaf reservation/frame refusals; the earlier
installed valid-source result is kept bound to its original installation.

The copied native-only installation also passed fresh Hello and changed-greeting
compilation, with bound production source/JSTG/JAR receipts and two copied-JAR
launches each. Evidence is under
`.build/deliverables/no-python-assets-batch-20261030/`. This tests absence of
production Python assets, with Python available to independent test tooling;
global Python execution/read denial is not required by the current acceptance decision.

Installed native `--prune` now passes fresh multi-module Hello, a changed
greeting, four copied-only JAR launches, and failed-fresh/failed-rebuild
publication checks. The maintained selectors are
`PruneWithoutPythonAssets.test_prune_fresh_changed` and
`PruneWithoutPythonAssets.test_prune_failure_atomicity` in
`tests/e2e/test_native_prune_without_python_assets.py`; the existing admitted
controller target is `native-prune-without-python-assets-check`.
Evidence and runnable `Hello.jar` / `Hello.changed.jar` are retained in
`.build/deliverables/pruning-6a064-20261030/`. This candidate combines the
qualified `92b00f346` compiler components with native planner `6a0642b9b`,
built with `-O1`, on pinned GHC/base, Temurin 25.0.3 and macOS arm64.
For the retained `Main.hs` and `Greeting.hs`, the demonstrated compile command
uses the installed `jvm-unknown-java25-ghc` with
`+RTS -M384m -RTS -O1 --timings --prune Main.hs -o Main.jar`.
The standalone JAR needs none of the compiler installation at runtime.
This establishes the bound Python-assets-absent route. The 2026-10-30 operator
acceptance requires the practical companion checks: invocation-recording failing
Python interpreter shims first on PATH, plus inspection of bound executables,
dependency records and observed production child commands for absolute Python
interpreters. Reuse unchanged successful compile/prune/publication/JAR evidence.
Global OS-level Python execution/read denial is not required; the old nested-
sandbox failures are historical evidence and no longer gate Goal 0029.

The maintained practical companion command is
`nix develop -c make native-practical-no-python-check`, under the existing
exclusive heavy lease with `GHC_JVM_NATIVE_PLAN_LEASED=1`,
`GHC_JVM_DEMO_CMD`, `GHC_JVM_TEST_COMPILER_PROFILE` and
`GHC_JVM_NATIVE_ONLY_FIXTURE` bound to the copied candidate. It compiles fresh
and changed sources with `--prune`, tests the failing recording interpreter
shims, and runs the copied JARs. Unchanged publication-failure evidence is
carried separately. The retained command records observe the test harness's
CLI/JAR launches; native-driver descendant dependencies also receive code and
installed-record inspection. This is practical dependency acceptance, not
complete descendant tracing or global interpreter exclusion. The companion
passed in 219.814 seconds on the bound native-only `92b00f346` installation
with planner `6a0642b9b`: fresh and changed `--prune` compiles, three copied-JAR
runs, empty interpreter-shim log, absent Python helpers and no absolute Python
interpreter in the inspected outer command records. Native-driver/tool-record
review supplies the stated inner dependency check; no descendant tracing claim.
The already-bound failure-atomicity result remains carried unchanged.

The local-function batch also passed fresh installed Hello and the original
upstream `cgrun008` at `-O0`, with two copied-JAR launches each (123.617 seconds):
exact `Hello JVM!\n` and `12\n`, empty runtime stderr, exit 0. Its new native
producer is `1109a6096`, API consumer `948d301bf`, native CLI `92b00f346`, and
planner `6a0642b9b`; exact component hashes and runnable `Hello.jar` /
`cgrun008.jar` are in `.build/deliverables/local-functions-da50-20261030/`.
The official pinned GHC harness subsequently passed `cgrun008(normal)` at `-O0`
(1/1, 49.053 seconds; `g1` skipped) on integrated source
`014576701746c35931ce46d76826148500b9eaf1`. Demonstrated profile: pinned GHC
9.14 source `2c2ebfa8a18a017f023d3681efc98e6731281abd`, base 4.22.0.0,
JSTG 2.2 draft / RTS 0.4 draft, Temurin 25.0.3, macOS 26.5.2 arm64 / 64-bit
native profile. These are early selected results, not full Goal 0029 or
arbitrary Haskell compatibility.

The next closed-predicate batch passed fresh installed Hello, `cgrun008`
and `cgrun009`, with two copied-JAR launches each (293.690 seconds): exact
`Hello JVM!\n`, `12\n` and `5\n`, empty runtime stderr, exit 0. The native
producer author commit is `e8093d90b`, integrated as
`acc3821aac4653ad47193ac9c7e7a2237c2d3ddd`; its formal-scope fix preserves
closure capture and escape refusal. The Java API consumer and RTS are unchanged.
The installed candidate is `/private/tmp/jvm-ghc-install-0029-closed-predicate-acc382`.
Exact 668-file bindings, component lineage, sources and runnable JARs are in
`.build/deliverables/closed-predicate-acc382-20261030/`. The official pinned
harness then passed `cgrun009(normal)` at `-O0` (1/1, 84.505 seconds; `g1`
skipped, zero unexpected/framework failures). The ledger retains the earlier
compile failure and names the implementation commit on this new attempt.
The demonstrated profile above still applies; other named selections carry
at their own tested commits. This does not establish whole-goal completion.

The closed literal-CAF slice at
`09dcd63d7090cb1e4b3f5dc44168724a58d1497c` additionally passed fresh installed
Hello, original `cgrun010` (output `7\n`) and its changed-source twin
(output `11\n`), with two copied-JAR launches each, empty runtime stderr,
exit 0 and the maintained owned-process/extraction cleanup assertions.
The three-case batch reached its 300-second work deadline after Hello and
original 010 passed; only the unfinished twin was rerun, passing in 90.111 s.
The earlier stale boot-archive producer-input refusal is retained. The archive
was rebuilt with the current consumer (33.324 s), then installed and validated
in a fresh prefix (398.955 s); no producer hashes were patched to claim reuse.
The official pinned harness passed `cgrun010(normal)/-O0` (1/1, 72.290 s;
`g1` skipped, zero unexpected/framework failures). The ledger preserves its
historical failures and attributes this pass to the commit above.

The qualified prefix is
`/private/tmp/jvm-ghc-install-0029-literal-caf-current-09dcd63`.
Exact 668-file bindings, source programs and runnable `Hello.jar`,
`cgrun010.jar`, `cgrun010-twin.jar` are retained under
`.build/deliverables/literal-caf-09dcd63-20261031/`. For example:

```sh
/private/tmp/jvm-ghc-install-0029-literal-caf-current-09dcd63/bin/jvm-unknown-java25-ghc Main.hs
java -jar Main.jar
```

Use the demonstrated Java 25 profile above. GHC removes the source tuple in
010 before JSTG: this qualifies closed literal-constructor CAF support, not
a general tuple implementation. Existing CLI/pruner/RTS components retain
their separately recorded lineage. Other upstream selections remain carried
at their own tested commits; full Goal 0029 and broad compatibility remain open.

The original two-source ByteArray lifecycle program now passes at
`fd1fc2f01db1fd774bd7aec30d14969831da3712`. Fresh native GHC `-O0` and
`-O1` agree with the protected golden. Fresh installed `-O0` compilation and
two copied standalone-JAR launches print exactly `122097059465\n`, with
empty runtime stderr, exit 0 and maintained cleanup assertions (92.266 s).
This qualifies that program, not all ByteArray operations or full Goal 0029.

The qualified prefix is `/private/tmp/jvm-ghc-install-0029-public-info`.
Its exact 668-file bindings, `Main.hs`, `PinnedLifecycle.hs` and runnable
`PinnedLifecycle.jar` are preserved in
`.build/deliverables/pinned-lifecycle-public-info-20261031/`. With those two
sources in a fresh directory:

```sh
/private/tmp/jvm-ghc-install-0029-public-info/bin/jvm-unknown-java25-ghc -O0 Main.hs -o PinnedLifecycle.jar
java -jar PinnedLifecycle.jar
```

The maintained acceptance is
`python3 -m unittest tests.e2e.test_native_pinned_lifecycle_pipeline.NativePinnedLifecyclePipeline.test_pinned_lifecycle -v`,
with `GHC_JVM_DEMO_CMD` and `GHC_JVM_TEST_COMPILER` set to that installed
command and the existing caller-bound compiler profile. Run it through the
one-heavy bounded project controller. Setup used existing
`prepare-boot-archive-data` / `install-native-command` targets via the retained
`/private/tmp/jvm-ghc-public-info-install-batch.py` command; the actual bound
argv and results are in `/private/tmp/jvm-ghc-public-info-installed-setup-1/`.
A further fresh external Hello compile on the same installation passed in
90.413 s: two copied-JAR launches, exact `Hello JVM!\n`, empty runtime
stderr, exit 0 and maintained cleanup assertions. `Hello.hs` / `Hello.jar`
are preserved in the same artifact directory; evidence is
`/private/tmp/jvm-ghc-public-info-fresh-hello-1/`.
That setup took 480.872 s and rebuilt the mint helper through recursive Make;
no skipped-build or startup-speedup claim is made. Previous native tool and
public-Info linker failures remain recorded in acceptance attempts 1–3.
The demonstrated Java 25/macOS arm64 profile above still applies.

The method-envelope signed-int64 transport regression uses an actual native
Float envelope (generated by `ModuleBoxedFpCaseRouteCheck`). Under the existing
bounded controller, run `nix develop -c make compiler-envelope-long-check
METHOD_ENVELOPE_JSON=/absolute/path/to/envelope.json`. It exercises full envelope
assembly and signed-long boundaries while preserving RTS metadata restrictions.

The native Float FMA Main batch (source `9ba664630`) passed the maintained
`NativeFmaMainPipeline.test_tiny_main_matches_native_exact_fma_row_zero` and
fresh Hello in 127.825 seconds. Its freshly compiled native GHC reference and
copied standalone JAR both printed exact `2826960896\n`; two JAR launches had
empty stderr and exit 0. Source capture proves a real call to the NOINLINE
fused worker. The accepted installation is
`/private/tmp/jvm-ghc-install-0029-fma-main`, with source, JAR, raw streams and
667 installed bindings under `.build/deliverables/fma-main-batch-20261030/`.
The subsequent source `5418739ec` batch also passed all three remaining
Float FMA Main variants (`fmsub`, `fnmadd`, `fnmsub`) against fresh native GHC,
each with two copied-JAR launches, exact output, empty runtime stderr and exit
0 (3/3 tests, 207.125 seconds outer). The installation is
`/private/tmp/jvm-ghc-install-0029-fma-float4`; retained evidence is under
`.build/deliverables/fma-float4-batch-20261030/`. These are four full Float
programs across bound installations, separate from eight-worker Float/Double
coverage; full Double Main qualification remains pending.

The Double `fmaddDouble#` full Main (source `c6603e285`) also passed fresh
native compilation and installed source-to-JAR acceptance, including two copied
JAR launches printing exact `-5084563979301289984\n`, empty stderr and exit 0.
The fresh 385-observation native oracle matched its unchanged frozen bytes.
The accepted prefix is `/private/tmp/jvm-ghc-install-0029-double-fma`; retained
artifacts and 667 installed bindings are in
`.build/deliverables/double-fma-main-batch-20261030/`. The maintained selector is
`NativeDoubleFmaMainPipeline.test_installed_native_double_fma_main` in
`tests/e2e/test_native_double_fma_main.py`, under the existing bounded controller.
This uses the established 1 GiB JAR heap profile. The earlier 384 MiB metadata
parse OOME is preserved; lower-heap support is not claimed. The other three Double full-Main variants also passed in source `a2d662336`
with fresh native references and two copied JAR launches each. The separate
installation is `/private/tmp/jvm-ghc-install-0029-list-double4`; retained
evidence is under `.build/deliverables/list-double4-batch-20261030/`.

The repository worker-library regression generates its envelope afresh from
maintained pinned JSTG and executes all eight Float/Double FMA variants against
the frozen native oracle (192 input cases, 768 assertions). Under the existing
bounded controller, run:

```sh
nix develop -c make compiler-native-fma-worker-check
```

The subsequent Float/Double case batch (source `be88767fa`) passed three
maintained tests in 173.436 seconds: fresh native and installed compilation of
the Float and Double minimum-subnormal bit-observer programs, copied JARs with
exact `1\n`, empty stderr and exit 0, plus fresh Hello launched twice. The
separate installation is `/private/tmp/jvm-ghc-install-0029-fp-cases`; retained
source, JARs, raw output and 667 exact installed bindings are under
`.build/deliverables/fp-cases-batch-20261030/`. The maintained selectors are
`NativeStaticFpEdgeAcceptance.test_static_float_min_subnormal_payload` and
`test_static_double_min_subnormal_payload` in `tests/e2e/test_native_static_fp_edges.py`.
This covers these source-bound case paths, not all floating-point edge fixtures.

The later nested-Int candidate (source `372534b98`) passed the maintained
value-sensitive test and fresh Hello in one 136.907-second supervised batch.
Fresh source compiled independently with pinned native GHC and with the installed
native command. The copied JAR printed exact `9223372036854775807\n`, with empty
stderr and exit 0, preserving the outer word through the inner case and a fresh
local `I#` allocation. Hello passed twice in that same batch. The installation is
`/private/tmp/jvm-ghc-install-0029-int-value`; retained source, JARs, raw streams
and exact installed bindings are under `.build/deliverables/int-value-batch-20261030/`.
Reproduce under the existing admitted controller using selector
`tests.e2e.test_native_boxed_int_cases.NativeBoxedIntCaseAcceptance.test_nested_int_value_sensitive_result`,
with both compiler environment selectors bound to that installed command.
This is a focused result, not full upstream T7689 or general boxed-Int support.


The 2026-10-29 verified prepared installation used pinned GHC `9.14`, source
`2c2ebfa8a18a017f023d3681efc98e6731281abd`, base `4.22.0.0`,
Temurin `25.0.3`, JSTG `jstg-2.2-draft`, RTS `ghc-jvm-rts-0.4-draft`,
and the 64-bit native profile on macOS `26.5.2` / ARM64. Its normal native
command had SHA-256 `2b79abd2c7e32997410f6e72a912a4c7b67fe7de7269af5bb65d684b8f949336`;
the refreshed native envelope helper had SHA-256
`acea821c003cbf23d5ea5245bdc5ad08dd0f4bae622db9b8743848e4b2dff47d`.
The maintained `native-installed-hello-check` passed on that installation in
80.060 seconds. Fresh external `Main.hs` compiled; only its JAR was copied to
unrelated directories and launched twice with exact `Hello JVM!\n`, empty
runtime stderr and exit 0. The local-module regression also passed in 61.412
seconds: new `Main.hs` and `Greeting.hs` in the same source directory compiled,
and the copied JAR printed exact `Hello Local!\n`, empty stderr and exit 0.
The accepted JARs and source are retained under
`.build/deliverables/native-role-batch-20261029/{hello,local}/` in the integration
worktree. These are selected native compiler results, not full compatibility.

Earlier bound installations passed changed-greeting recompilation, `-o` and
paths containing spaces, failed-build atomicity and four installed option checks.
A copied installation without Python assets passed a fresh compile and two
copied-JAR runs. Their original bindings remain in Goal 0028 CURRENT; they are
not fresh executions of every vector on the latest helper. The old whole-CLI
Python execution/read denial test failed before compilation under differing
nested sandbox policies. It is historical platform evidence, not a current
acceptance gate. Practical no-Python-dependency acceptance is described above;
broader compatibility remains unqualified.

The later reviewed REF-case batch refreshed that prepared installation with
native envelope helper `a0f77fd08ec01485c75e4b0a5c58c09b1dc242c0f310aa536795c21fb21cfac1`,
compiler JAR `cda6470da304bcea118b4c63c8202146c6feb53312bc227d2cf505af087c59d0`,
RTS JAR `66eefb32be3fc86740839ca1c1f3eef068ca89845acf315b066c11a7c966a45d`,
and matching native receipt `d728c42d4f3ed68a39267779f71e45d64a86cdc89bc6d258dc64ee4d177f7146`.
The ordinary installed native command then passed fresh Hello in 65.518 seconds,
changed-greeting recompilation and arguments in 164.438 seconds (two tests),
and a fresh `exitWith (ExitFailure 7)` program in 51.502 seconds. Each result
uses the actual compiled source and a copied standalone JAR; Hello has exact
`Hello JVM!\n`, arguments have exact `alpha\nbeta\n`, and exit 7 has empty
stdout/stderr and status 7. The fresh Hello artifact and source are retained in
`.build/deliverables/native-case-batch-20261029/fresh-hello/`.
The subsequent source-proven static-reference fix `3593ec2d4` refreshed only
the native helper (`71dd680c5b7eed73852120c84c47b0d2fdb7f610a9fecfa55031ad4927dbb2af`)
and its bound receipt (`eb33a4da5f2f3bc62dfbe9951d217a6ef6fa711deb0100c1bf94cb0b7eefe326`);
Java/RTS/boot archive bytes stayed unchanged. `native-installed-user-error-check`
then passed in 58.356 seconds: freshly compiled `ioError (userError
"native-exit-boom")` ran from its copied JAR with exit 1, empty stdout, and the
original exception diagnostic and Haskell call stack. The same installation
passed `native-installed-hello-check` in 67.314 seconds, including two standalone
launches. Source/JAR bindings are retained under
`.build/deliverables/native-static-import-batch-20261029/{hello,user-error}/`.
`native-static-import-check` maintains the captured-source field-provenance and
request-forgery component checks; these are distinct from installed acceptance. These results do not close
Goal 0029 or establish arbitrary Haskell support.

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
install, which installs the native binary under both the normal name and the
`-native` dev-compat name. It copies the prepared compiler, RTS, validator,
provider, native libraries, licenses, frontend and producer records, boot
documents, index and validation receipt through `install-demo-resources`, then
installs the supervisor and tool-runtime records. It also builds the native
metadata planner with `native-metadata-prune-transport-cli-build` unless
`NATIVE_METADATA_PLANNER_BIN=/absolute/prebuilt/helper` is supplied. The helper
is installed as `libexec/ghc-jvm/metadata-planner` with mode `0555`; the pinned
hasher records the installed bytes in `metadata-planner.sha256` as exactly 64
lowercase hexadecimal digits and a newline. This is a setup build dependency,
not a helper invocation during installation. The install does not install or
first run the legacy Python command, helper modules, `jstg2`, or
`validator-pythonpath.txt`. Setup still uses the existing build tools; this
layout does not claim global Python execution/read exclusion, which is not required.

`install-demo` remains the explicit legacy Python installation, and
`install-demo-native` retains that legacy normal command alongside the native
compatibility command. The shared `install-demo-resources` target only copies
already-prepared inputs; it does not build a compiler or install a driver.
`tests/foundation/` contains no `install-demo` test and expects nothing of
the legacy Python install: no foundation gate covers, requires, or pins
`install-demo` behavior.
The incremental `install-native-cli` target does not add the metadata planner.
The native pruning route requires both fixed planner resources and refuses
`--prune` when they are absent; ordinary compilation does not require them.

Setup may also bind a prebuilt boot library with `prepare-boot-archive`
(after `prepare-demo-stage`, heavy setup only): it compiles the validated
boot documents once with the reference Java compiler into
`boot-archive/boot-archive.jar`, then emits the installer-owned
`boot-archive-manifest.json` plus the `boot-archive.jar.sha256` and
`boot-archive-producer-receipt.sha256` records. `install-demo-resources`
copies all four into `share/ghc-jvm/` when the setup ran, and notes
their absence otherwise. The manifest uses schema `boot-archive-manifest/2`:
besides the class inventory it carries the exact-paired per-class Linker
metadata (`link_metadata`, one `.link.json` per class, refused when
unpaired or uninventoried) and the bound compiler-artifact inputs
(`producer_inputs`: exactly `compiler.jar`, `rts.jar`, `bcprov.jar` with
digests, cross-checked against the driver's verified snapshots).
A native claim then reuses the bound archive
instead of recompiling boot documents: the driver binds the expectation
from the installer records plus freshly verified snapshots, verifies
every stored byte at use, publishes the owned copy into the program JAR,
and carries the typed archive receipt (no compile argv is fabricated).
A missing manifest keeps the ordinary boot-docs-only Java compile;
any selected-but-inconsistent archive refuses with no fallback. Check
with `make boot-archive-setup-check` (stdlib Python only) and the
installed-resource, reuse, driver and live checks in a Root window.

When refreshing a prepared native installation, `make prepare-boot-archive-data`
builds the archive, manifest and exact producer records without creating a
temporary installation's native validation receipt. Install those artifacts
and run `make install-native-command-mint-receipt PREFIX=<final-prefix>` against
the final installation before compilation acceptance. The data target alone
does not qualify native validation. `prepare-boot-archive` retains its complete
setup operation, including the temporary receipt.

Run `nix develop -c make native-install-resource-layout-check` for the bounded
installer fixture checks. They exercise the public recipes with version-only
fixtures and a mocked runtime-root recorder; they do not qualify a real compiler
or installed Haskell program.

### Finite supported Goal 0029 migration baseline (2026-11-01)

The following five installed-native results define the qualified Goal 0029
native migration surface. Each was freshly compiled with the installed
`jvm-unknown-java25-ghc` and run from copied standalone JARs, with pinned
native GHC references where noted. This baseline is the supported migration
scope, not universal GHC/base compatibility.

1. Fresh external `Hello JVM!\n` (11B, `528f52c57` / `985ce26d1`).
2. Installed `--prune` fresh/changed-source + local module `Greeting` +
   failed-publication preservation (`6a0642b9b` / `fb4470348`).
3. Practical no-Python `--prune` acceptance with failing interpreter shims
   first on PATH (`57fcc0aab`,
   `/private/tmp/jvm-ghc-practical-no-python-fresh-changed-1`, `219.81s`
   PASS + `PracticalNoPythonPipelineControls` `9/9` PASS).
4. Original parked-input 10B DATA-before-EOF (`24680f011`,
   `/private/tmp/jvm-ghc-install-0029-parked-24680f0`,
   `Parked-data-24680.jar` SHA256
   `2a29dcbd8c5baa13b45e8f5319e94e17bc34b3ad8630ca9ae81e4d263f8af9f3`,
   `60.92s` PASS).
5. Original two-module STM `catchSTM`/`orElse` 70B (`d865f485b` +
   `d81e07696`, `/private/tmp/jvm-ghc-install-0029-stm-d81e07696`,
   `CatchStm-d81e07696.jar` SHA256
   `cc0d1e6594f0b488e7502233b0554d655b9bb86fffe469184db05fc99e0d6088`,
   `native-installed-catch-stm-check` `11/11` PASS in `78.60s`).

The Java Class-File API writer remains selectable and tested as a reference
oracle via Make targets; this finite baseline defines the qualified Goal 0029
native migration surface (not universal GHC/base compatibility).

The following is a historical, source-specific migration snapshot, not the
current gate list. Current installed results and owners are in Goal0028 CURRENT;
whole-CLI Python denial is retired in favor of practical acceptance.

Goal29 (whole native backend) is distinct from driver
retirement and stays incomplete; the Java codegen/API writer
stays intermediate. The A+B auto 3 cases passed combined on
product CLI `8e56` / compiler `da22` / prefix `656`, and the former
Auto closed-NoPython proof is retired; practical no-Python acceptance applies.
Genuine parked-input results remain separately qualified. Remaining native-backend limits: plan-auto
selection, order-family captures, wakeup live pipe, and the
stale historical `42bc` provenance (retained while actual
`3d67` is authoritative; maintenance backlog, not a blocker).

| Obligation | Carries (exact inputs) | Still missing |
| Fresh Hello via installed CLI | source 651 / native 82c / prefix e936: default f905 compile + copied-only Java25 `-jar`, exact 11B `Hello JVM!\n` LF, empty err, exit 0 (terminal 8fdf23ac); --timings recompile to same JAR SHA + exact Hello (terminal decf992b) | args/signals/exceptions/exit still owed |
| 4/4 basenames, 36 checks | CLI `170dac1e` + fixtures | — |
| Default-out, -o, spaces | outcomes default + `-o` | post-fix spaced requal |
| `--help`, `--version`, `-O` | `--version` at install | `--help`, CLI `-O` legs |
| Local modules, no `--home` | explicit-home pre-fix | post-fix default requal |
| Changed-source freshness | pre-fix helper change | post-fix rerun |
| Missing dep, failed fresh | refusal + 38.9s no-final | post-fix missing-module |
| Prune equivalence | `0aaaa` + NoPy 2 prune (`170` only) | — |
| Validation parity | `29f` 37+15 while closure same | — |
| Historical no-Python denial | 4+2 PASS + audit (`170` only) | Retired as a Goal 0029 gate; practical acceptance above applies |
| Auto ONE/ZERO/MULTIPLE (combined 3/3) | product CLI `8e56` / compiler `da22` / prefix `656`: ONE 9-row receipt, ZERO exact Hello, MULTIPLE 1/1 | Historical stronger proof retired; practical acceptance applies |
| Goal29 whole backend | 9 plan lanes + checks wired, scoped family actuals | Haskell lowering beyond scoped families; no whole-CLI denial requirement |


### FullValidation parity component build (qualification only, not normal user flow)

The `Validation parity` row above is qualified in two steps under the
admitted one-heavy controller. First fresh-build the 19-module
production closure from current source, then link the checker against
the sealed objects; the old GHC 9.14 `fresh-fullval-obj` tree is stale
and is never relabelled:

```sh
make native-full-validation-core-build
make native-full-validation-check-build FULLVAL_REUSE_OBJDIR=.build/native-cli/full-validation-core-obj
.build/native-cli/bin/full-validation-check SCHEMA DOC...
```

`tests/e2e/test_native_full_validation_parity.py` compares current
native verdicts against the unchanged independent Python oracle with
explicit case/stage/category denominators (UNSUPPORTED/UNCOVERED kept
separate). No full-schema/Python-retirement claim follows from these
focused cases.

### Schema/canonical component checker builds (qualification only, not normal user flow)

The broader validator-corpus qualification builds the two existing
component checkers against the same sealed read-only 19-module core,
then runs the unchanged maintained oracle scripts with the exact fresh
binaries and the exact historical retained actual (`ae554...`, never a
fresh producer):

```sh
make native-schema-validation-check-build FULLVAL_REUSE_OBJDIR=.build/native-cli/full-validation-core-obj
make native-canonical-validation-check-build FULLVAL_REUSE_OBJDIR=.build/native-cli/full-validation-core-obj
python3 native-hs/jstg-validate/fixtures/schema-native/check_oracle.py --actual <retained-ae554-actual> --native .build/native-cli/bin/schema-validation-check
python3 native-hs/jstg-validate/fixtures/canonical-native/check_oracle.py --actual <retained-ae554-actual> --native .build/native-cli/bin/canonical-validation-check
```

Documented corpora: schema 657 oracle rows + 208 existing + 4 real
documents + 15 boundary cases; canonical 168 vectors + 211 existing +
4 real + 5 native probes. Byte-only UTF-8 cases are SKIPPED separately;
exact counts bind from the unchanged tables at run time, no pass is
assumed. The checkers run under the existing `jvm_sandbox.launch`
default sandbox; the trusted Python parents run directly under the Root
guard (CPU60, clean env, owned paths) and are not claimed sandboxed. No
full-schema, Python-retirement, or Goal-completion claim follows from
these component cases.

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

## FP subtraction native-plan checks

The separate direct `minusFloat#` / `-##` family uses existing v1.4 operations.
It flips the right raw LONG sign, then uses the established ordered FP-add
conversions. Existing Add projectors and tests remain unchanged.

With the single heavy-job lease and fresh resource admission:

```sh
nix develop -c make native-fp-subtract-check-build native-fp-subtract-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-subtract-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/fp-subtract-route-check +RTS -N1 -M384m -RTS
```

All builds/checks, captures and native/JAR cases are **UNRUN**. Fresh-source
qualification requires exact non-NaN subtraction bits and NaN classification
in these new fixtures. No raw NaN composition or FP-status claim follows;
the separate raw-bitcast family still requires every raw bit to match.

## Word byte-swap native-plan checks

With the single heavy-job lease and fresh resource admission:

```sh
nix develop -c make native-word-byte-swap-check-build native-word-byte-swap-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-byte-swap-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-byte-swap-route-check +RTS -N1 -M384m -RTS
```

All builds/checks, fresh captures and native/JAR acceptance remain **UNRUN**.
The direct byte-swap source family uses existing v1.2 LONG bit operations:
25/37/61 operations for16/32/64 bits. The machine Word and Word64 cases
require exact full64 results. Pinned GHC leaves upper result bits undefined
for16/32; original narrow programs observe only low16/32 bits. Zero upper
bits are the JVM target choice, not a full-word native compatibility claim.
No post-run stdout normalization is used.

## Narrow Word bit-reversal native-plan checks

With the single heavy-job lease and fresh resource admission:

~~~sh
nix develop -c make native-word-bit-reverse-check-build native-word-bit-reverse-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-bit-reverse-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-bit-reverse-route-check +RTS -N1 -M384m -RTS
~~~

All builds/checks, captures and native/JAR acceptance remain **UNRUN**.
Only original bitReverse8#/16# word-to-word source rows use existing v1.2
LONG stages,47/59 ops,slots2/4. Original observers mask only defined low8/16
bits before stdout; JVM zero upper bits are a separate target choice.
32/64/full-word reversals remain outside this slice; no cap/ABI/gate changes.

## Word population-count native-plan checks

With the single heavy-job lease and fresh resource admission:

~~~sh
nix develop -c make native-word-pop-count-check-build native-word-pop-count-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-pop-count-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-pop-count-route-check +RTS -N1 -M384m -RTS
~~~

All builds/checks, captures and native/JAR acceptance remain **UNRUN**.
Five original population-count rows use existing v1.2 LONG arithmetic and
literal shifts:45 full-width/47 narrow-input ops. popCnt64# takes word64
and returns word; all other rows take/return word. Every result bit is defined.
Original programs print FULL counts without observer/output masks. SWAR uses
actual modulo64 multiplication; this is feature lowering, not a measured speedup.

## Word trailing-zero native-plan checks

With the single heavy-job lease and fresh resource admission:

~~~sh
nix develop -c make native-word-ctz-check-build native-word-ctz-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-ctz-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-ctz-route-check +RTS -N1 -M384m -RTS
~~~

All builds/checks, captures and native/JAR acceptance remain **UNRUN**.
Five original rows use existing v1.2 LONG arithmetic:53 full-width/55 narrow
ops. ctz64# takes word64 and returns word; other rows take/return word.
Zero LOW-N input, including high-only narrow inputs, returns N. The narrow
mask follows (~x)&(x-1); all result bits are defined, with no observer mask.
An independent oracle scans original low bits. No new ABI or performance claim.

## Word8 leading-zero native-plan checks

With the single heavy-job lease and fresh resource admission:

~~~sh
nix develop -c make native-word-clz8-check-build native-word-clz8-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-clz8-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-clz8-route-check +RTS -N1 -M384m -RTS
~~~

All builds/checks, captures and native/JAR acceptance remain **UNRUN**.
Only original clz8#word->word is admitted:61 existing v1.2 ops/peak6 words.
Low8 zero, including high-only input, returns8. Every result bit is defined;
the original observer prints FULL Word. Final shifted-term-first addition
keeps the declared stack bound. Wider assessed templates exceed64 ops;
no wider impossibility, ABI change or performance claim is established.

## Word32 leading-zero native-plan checks

With the single heavy-job lease and fresh resource admission:

~~~sh
nix develop -c make native-word-clz32-check-build native-word-clz32-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-clz32-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-clz32-route-check +RTS -N1 -M384m -RTS
~~~

All builds/checks, captures and native/JAR acceptance remain **UNRUN**.
Only original clz32# word->word is admitted: 64 existing v1.4 ops/peak-5 words.
Its original-source acceptance target is `native-word-clz32-pipeline-check`
(selector `NativeWordClz32Pipeline.test_Word32` in
`tests/e2e/test_native_word_clz32_pipeline.py`), under the same existing
controller setup. It needs a newly built installed family CLI; the current
651 binary cannot qualify this family.

## Word64 leading-zero native-plan checks

With the single heavy-job lease and fresh resource admission:

~~~sh
nix develop -c make native-word-clz64-check-build native-word-clz64-route-check-build
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-clz64-check +RTS -N1 -M384m -RTS
nix develop -c timeout -k 10 60 .build/native-cli/bin/word-clz64-route-check +RTS -N1 -M384m -RTS
~~~

All builds/checks, captures and native/JAR acceptance remain **UNRUN**.
Only original clz64# with mixed Word64# formal/Word result is admitted: 54
existing v1.4 ops/peak-4 words, FULL Word observer, no mask. Its
original-source acceptance target is `native-word-clz64-pipeline-check`
(selector `NativeWordClz64Pipeline.test_Word64` in
`tests/e2e/test_native_word_clz64_pipeline.py`), under the same existing
controller setup. It needs a newly built installed family CLI; the current
651 binary cannot qualify this family.

### Experimental two-method native plan candidate

`--native-plan-pair` opts the installed native command into exactly two
independent closed return-only workers in one entry document/class. It is
accepted before or after the source and cannot be combined with `--prune`.
No flag keeps the existing default route. This candidate does not migrate
ordinary IO, closures or general control flow out of the Java backend.

Build focused constructor, selector, parser and sidecar checks in one serial
batch, under the existing resource controller:

```sh
nix develop -c make native-plan-collection-check-build native-plan-auto-check-build native-cli-plan-pair-check-build native-plan-pair-sidecar-check-build
```

The resulting sidecar check takes an absolute existing caller-owned output
parent: `source-to-jar-pair-sidecar-check /owned/output-parent`.
The Java decoder/replay/refusal target is
`make compiler-plan-collection-check PAIR_CHECK_OUTPUT_PARENT=/owned/output-parent`.

The focused writer narrow target runs only `ModuleCodeWriterCheck` over the
hello-tail vectors through the existing `compiler-test-build` driver (heavy
Java; run batched under an owned lease):

```sh
nix develop -c make compiler-module-code-writer-check
```

The maintained actual-scheduling regression decodes the real 31-method
native scheduling envelope through the exact production rendering, builds
its collection, and pins focused refusals (field writes, wrong
descriptors, missing/duplicate scopes, foreign continuation edges):

```sh
nix develop -c make compiler-module-scheduling-envelope-check SCHEDULING_ENVELOPE=/abs/scheduling-envelope.json
```

The captured-scheduling narrow target builds only
`ModuleSchedulingCapturedCheck` with the existing strict Haskell closure and
caps. The `-build` target compiles only and never executes the capture; the
run target requires the real admitted capture (no fake acceptance from
mini cases):

```sh
nix develop -c make native-scheduling-captured-check-build
nix develop -c make native-scheduling-captured-check SCHEDULING_CAPTURED_JSTG=/abs/captured-Main.jstg.json
```

The terminal-forward family (owned dispatch of a lifted formal to a proven
terminal @raise#@ worker, e.g. the CatchStmEntry @bomb@ wrapper) is pinned
by a focused source-only check with no fixture or JVM execution:

```sh
nix develop -c make native-terminal-forward-check-build
```

The STM terminal-worker family (writeTVar# sequencing with an owned
nullary transfer target, the terminal raise# CAF, and the terminal
retry# signal, e.g. the CatchStmEntry @discardBody@/@lvl3@/@retryBody@
workers) is pinned by a focused source-only check with no fixture or
JVM execution. STM application dispatch (@catchSTM#@/@catchRetry#@/
@atomically#@) stays outside the producer scope until its S4 lowering
lands; the check asserts the precise deferral:

```sh
nix develop -c make native-stm-seq-check-build
```
These component controls do not qualify a fresh Haskell program or prove
general atomic-move behavior. The maintained original-program acceptance
selector is `NativePlanCollectionPipeline.test_two_return_workers` in
`tests/e2e/test_native_plan_collection_pipeline.py`, with the installed
candidate command and the existing caller-bound sandbox/one-heavy lease.
Run that original-source regression through the maintained Make driver inside
the existing admitted controller, with `GHC_JVM_DEMO_CMD`,
`GHC_JVM_TEST_COMPILER_PROFILE` and `GHC_JVM_NATIVE_PLAN_LEASED=1` bound by
that controller:

```sh
nix develop -c make native-plan-collection-pipeline-check
```

These environment values select the already admitted run; setting them alone
does not establish admission. The target refuses missing setup and adds a
390-second wall bound.

The original two-worker program passed on 2026-10-19: fresh pinned GHC
compilation, 32 full signed arithmetic observations, both native-lowered
methods in the same final class, and two copied-JAR launches with identical
native/JVM stdout, empty runtime stderr and exit 0. Recorded entry and
`runMainIO` reachability, process cleanup and extracted-asset cleanup passed.
The demonstrated profile is pinned GHC source `2c2ebfa8`, JSTG `2.2-draft`,
RTS `0.4-draft`, Java 25.0.3, macOS/aarch64 and the 64-bit native profile.
Goal0028's CURRENT roster records the exact source/tool/artifact bindings.
This is a focused two-method result; ordinary IO and general closure/control
flow lowering still use the Java backend. The Make target uses the same
qualified test selector; its wiring was checked without replaying unchanged
compiled-program evidence.

The unary primitive `Int#` case slice uses one original Haskell source with
24 signed inputs, both literal alternatives and the default branch. It uses
the existing v1 plan and automatic worker selection. Build its focused checks
with `native-int-primitive-case-check-build` and
`native-int-primitive-case-route-check-build`. Inside the existing admitted
controller, with the same three environment selectors described above, run:

```sh
nix develop -c make native-int-primitive-case-pipeline-check
```

This target requires an installed candidate containing the new family. An
older qualified compiler does not qualify this slice. Its fresh native-GHC,
source-capture and copied-JAR acceptance results are still pending; Goal0028's
CURRENT roster records their status and bindings.

The Queue2 void checks pin the single-void and exact-two-void unknown-apply
lowering. Run the existing `Queue2VoidCheck` then the new `Queue2VvCheck`
in one serial job through the normal `compiler-test-build` route (heavy
Java; run under an owned lease):

```sh
nix develop -c make queue2-void-checks
```

The broader `compiler-test` gate stays unchanged. Actual runs are UNRUN
until a legitimate admitted cohort.

The corresponding full-width `Word#` case slice uses zero and `maxWord` tags
with `maxWord` and high-bit return values. Its focused build targets are
`native-word-primitive-case-check-build` and
`native-word-primitive-case-route-check-build`; its original-source acceptance
target is `native-word-primitive-case-pipeline-check`, under the same existing
controller setup. It preserves unsigned source values and the existing signed
LONG wire representation. Fresh capture/native/JAR qualification is pending;
the CURRENT roster records the demonstrated scope.

The native catchSTM acceptance reuses the protected four-row Haskell fixtures
and expected output. `make native-catch-stm-controls-check` checks their real
file bindings and the execution route. Inside the admitted controller, with
the installed-command and sandbox selectors described above, run
`make native-installed-catch-stm-check`. It runs native GHC at `-O0` and `-O1`,
then the ordinary native installed compiler and two copied standalone JARs.
Native/reference success is reported separately from JVM execution. The first
run against installed source `fd1fc2f01` passed both native references and the
nine controls, then refused `CatchStmEntry.$wbomb` as a dead-end body; no JAR
was produced and JVM qualification remains open. Original fixtures are intact.

The fresh native-installed Hello leg compiles one generated `Main.hs`
outside the checkout with the installed native command at default flags
(no `--timings`), expects the default `Main.jar`, copies ONLY the jar to
an unrelated owned dir, and runs it: exact 11-byte `Hello JVM!\n`
stdout including the trailing LF, empty stderr, exit 0. The native
command is checked (absolute, resolved, executable, native magic) and
reported; the compiler profile comes from the caller's
`GHC_JVM_TEST_COMPILER_PROFILE`, never from install discovery; the
installed JDK is discovered from the install's own record. Inside the
existing admitted controller, with the same three environment selectors
described above, run:

```sh
nix develop -c make native-installed-hello-check
```

Missing inputs refuse with exit 2 before any child runs; the selectors
mark an already admitted run and do not establish admission. This leg
now PASSES on source 651 / native CLI 82c / prefix e936 (default
compile, terminal 8fdf23ac; --timings comparison terminal decf992b
with resource-digests 1.09s vs old 35.13s — single before/after,
no settled-state claim). `native-installed-hello-check` stays the
user-facing evidence; normal installed use is still `compiler
Main.hs` + `java -jar`, with no test-environment knowledge.
The native `--timings` flag is default-off measurement tooling.
`native-installed-cgrun003-timings-check` uses the same installed-command
boundary to compile the exact pinned upstream cgrun003 source at `-O0`, retain
phase/exit observations, and run only its copied JAR against the original
`42\n` golden. This diagnostic passed in 60.010 seconds on the later REF-case
batch above. Separately, `official-smoke-check` passed that batch through the
original upstream harness: one normal-way pass, one skipped way, zero failures,
52.321 seconds; the original 120-second limit stayed unchanged.

The unchanged `scripts/measure_jar_startup.py` measured its fresh Hello JAR
(SHA-256 `93c38e8de7ccc84235db67516217f0d789003dea8a63aad9f04779b9c0fddf6a`,
14,055,673 bytes) in two traced standalone launches: 20.777 and 19.986 seconds.
These are a baseline, with no cache flush or startup-speedup claim. Linking
includes class loading; much of the outer launch time is outside the current
image-phase timers. Both runs preserved exact Hello streams/status, same-PID
re-exec, clean owned process groups and empty extracted-asset directories.
Later attribution (2026-10-31) showed an important sandbox effect: first
JDK UUID/SecureRandom seeding took about8 seconds when the standard entropy
devices were unreadable. The maintained sandbox now permits only read-only
literals `/dev/random` and `/dev/urandom`; network/fork/write confinement stays
unchanged. On the same newer native-produced Hello JAR (SHA `6e9b3c6a…`,
source `2e3c220f1`), original-profile untraced launches took12.190/12.525s;
controlled entropy-readable launches took4.114/4.037s. Tracing also seeds UUIDs,
so earlier ~22s traced measurements were not ordinary startup or isolated JVM
boot cost. After the maintained correction, two traced launches took2.750/2.752s
with exact Hello stdout, empty stderr and exit0. Samples used no cache flush;
these observations are specific to this artifact, JDK25 and macOS arm64, not a
portable benchmark or a JAR/code-size improvement claim. Retained bindings:
`.build/deliverables/hello-startup-entropy-20261031/accepted-bindings.json`.

The same installed native2e3c220f1 compiler also passes the four maintained
option cases: exact `--help`, truthful `--version`, unknown-option refusal and
missing `-o` value refusal, with no work artifacts left. The guarded batch took
2.070s (four tests1.659s), with no rebuild. Exact bindings:
`.build/deliverables/native-installed-cli-baseline-20261031/options-bindings-20261031.json`.

On that same unchanged installed2e3c220f1 compiler, the maintained exit tests
also pass: fresh `exitWith (ExitFailure 7)` compiles to a copied standalone JAR
with empty stdout/stderr and exit7; fresh `ioError (userError
"native-exit-boom")` compiles to a copied JAR with empty stdout, the original
error diagnostic and exit1. The guarded two-case batch took127.005s (tests
126.557s), without rebuilding the installation. These are current-prefix
behavior checks; they do not qualify the new STM compiler changes. Bindings:
`.build/deliverables/native-installed-cli-baseline-20261031/exits-bindings-20261031.json`.

The native `--save-main-jstg DIR` flag is default-off diagnostics:
DIR must be absolute and fresh (any preexisting object refuses);
it receives the exact validated `Main.jstg.json` supplied to
emission plus a `receipt.json` attesting assembly only
(`schema_version: 1`, actual source/JSTG/JAR hashes). Absent,
behavior and streams are unchanged; `--prune` refuses the
combination. Check with `native-cli-save-jstg-check-build`.
Four maintained follow-on groups use the same caller admission:
`native-installed-cli-recompile-args-check` (changed greeting,
program args), `native-installed-cli-paths-modules-check` (local
import, -o/spaces, default output),
`native-installed-cli-atomicity-check` (failed-build atomicity), and
`native-installed-cli-options-check` (actual installed help/version and
unknown or incomplete option refusal) —
test tooling only, run by the admitted controller. A fourth group,
`native-tool-runtime-roots-pipeline-check`, clones the installed
prefix, removes exactly the Root-bound `GHC_JVM_TEST_HASHER_DEP_ROOT`
store root from the clone's read-only record, and requires the real
BootJava digest refusal (`tool digest snapshot refused:` /
`DigestUnavailable`, one ordered BEGIN then END, no JAR published)
with the original install byte-identical; missing admission inputs
loud-skip, never acceptance. The installed native2e3c220f1 profile now passes fresh argument forwarding
(`alpha\nbeta\n`), local-module imports (`Hello Local!\n`), `-o` with
spaces in source/output paths, syntax-error fresh-build cleanup and failed
rebuild preservation (the prior JAR still runs exact Hello). These are five
maintained cases; the successful and preserved JARs run from unrelated directories; guard times were53.522s,
94.359s and62.505s for the three batches. Commands use the installed native
CLI and discover its resources automatically. Bindings and exact commands:
`.build/deliverables/native-installed-cli-baseline-20261031/accepted-bindings.json`.
Earlier fresh/changed/prune evidence remains separately bound. Further official
upstream, signal and genuine parked-input qualifications remain distinct;
Goal0028's CURRENT roster records the next functional work.
Full fresh-Nix setup (`prepare-demo`/`install-native-command`
route) is the existing documented setup but is NOT qualified by
this candidate-prefix copy; full-setup verification stays pending.

The captured `Int#` local-join slice uses one original 24-pair source
with a jumped-to same-method join. Its focused build targets are
`native-int-join-check-build` and `native-int-join-route-check-build`;
its original-source acceptance target is `native-int-join-pipeline-check`,
under the same existing controller setup. It needs a newly built
installed family; the old RZM compiler cannot qualify JOIN. Fresh
capture/native/JAR qualification is pending; the CURRENT roster records
the demonstrated scope.

The captured `Word#` local-join slice is analogous: one original
24-probe unsigned source with a jumped-to same-method join over
`plusWord#`/`minusWord#`/`eqWord#` and machine64 wrap. Its focused
build targets are `native-word-join-check-build` and
`native-word-join-route-check-build`; its original-source acceptance
target is `native-word-join-pipeline-check`, under the same existing
controller setup. It needs a newly built installed family; the old
RZM compiler cannot qualify WordJoin, and the installed IntJoin
compiler does not qualify it either. Fresh capture, unsigned native
observations, and the two JAR launches are pending; the CURRENT roster
records the demonstrated scope.

The wide Word bit-reverse slice uses two original 47-observation
sources with direct `bitReverse32#`/`bitReverse64#` workers. Its
focused build targets are `native-word-bit-reverse-wide-check-build`
and `native-word-bit-reverse-wide-route-check-build`; its
original-source acceptance target is
`native-word-bit-reverse-wide-pipeline-check` (both the `test_Word32`
and `test_Word64` selectors), under the same existing controller
setup. It needs a newly built installed family; older qualified
compilers do not qualify this slice. Fresh capture, native
observations, and the two JAR launches are pending; the CURRENT
roster records the demonstrated scope.

The generic `Word#` bit-reverse slice is analogous: one original
47-observation source with a direct `bitReverse#` worker over the
full machine word. Its focused build targets are
`native-word-bit-reverse-native-check-build` and
`native-word-bit-reverse-native-route-check-build`; its
original-source acceptance target is
`native-word-bit-reverse-native-pipeline-check`, under the same
existing controller setup. It is distinct from the wide 32/64 lanes.
Fresh capture, native observations, and the two JAR launches are
pending; the CURRENT roster records the demonstrated scope.

The sized bit slice already carries a 15-case maintained corpus
(and/or/xor over word8/16/32, negate over int8/16/32, not over
word8/16/32) with direct NOINLINE workers, native FIRST differentials,
runMainIO entries, and copied-JAR checks. Its first-runnable
acceptance target is `native-sized-bitnegate-pipeline-check` (the
`test_and_word8_fresh_pipeline` and `test_negate_int8_fresh_pipeline`
selectors only; remaining widths are follow-up), under the same
existing controller setup. No duplicate E2E was created for these
lanes. Fresh capture and JAR launches are pending; the CURRENT roster
records the demonstrated scope.

The Char slices cover the six direct `Char#` comparisons
(`lt/le/gt/ge/eq/neChar#`, unsigned order over word reps), the
unary `ord#` (word-to-int identity), and the unary `chr#` (direct
identity, no range check, valid-range payloads only). Their
focused build targets are `native-char-predicate-check-build`,
`native-char-ord-check-build`, and `native-char-chr-check-build`
plus the lane/classifier control `native-char-chr-route-check-build`;
their first-runnable acceptance targets
are `native-char-predicate-pipeline-check` (the `test_lt` and `test_eq`
selectors), `native-char-ord-pipeline-check` (the `test_ord`
selector), and `native-char-chr-pipeline-check` (the `test_chr`
selector), under the same existing controller setup. The `chr#`
lane is source-only: the fresh FIRST capture must still confirm the
retained worker shape, and native observations and JAR launches are
pending; the CURRENT roster records the demonstrated scope.

The sized Word8/Word16/Word32 arithmetic-literal slice covers direct
`plusWord8#`/`subWord8#`/`timesWord8#`,
`plusWord16#`/`subWord16#`/`timesWord16#`, and
`plusWord32#`/`subWord32#`/`timesWord32#` with one matching-width
formal and one bounded canonical `number` literal (0..255 for
`word8`, 0..65535 for `word16`, 0..4294967295 for `word32`; the
var-var lanes refuse literals, so no double-admit).
Its focused build target is
`native-sized-word-arithmetic-literal-check-build`; its first-runnable
acceptance target is
`native-sized-word-arithmetic-literal-pipeline-check` (the
`test_plus_word8_literal` selector), under the same existing
controller setup. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The sized Int8/Int16/Int32 arithmetic-literal slice covers direct
`plusInt8#`/`subInt8#`/`timesInt8#`,
`plusInt16#`/`subInt16#`/`timesInt16#`, and
`plusInt32#`/`subInt32#`/`timesInt32#` with one matching-width
formal and one bounded canonical `number` literal (-128..127 for
`int8`, -32768..32767 for `int16`, -2147483648..2147483647 for
`int32`; either operand position, source order preserved; the
var-var lanes refuse literals, so no double-admit).
Its focused build target is
`native-sized-int-arithmetic-literal-check-build`; its first-runnable
acceptance target is
`native-sized-int-arithmetic-literal-pipeline-check` (the
`test_plus_int8_literal` selector), under the same existing
controller setup. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The Char predicate-literal slice covers direct `eqChar#`/`ltChar#`
with one `word` formal and one canonical `char` literal (scalar range
enforced, surrogates refused; the two-var lane refuses literals, so
no double-admit). Its focused build target is
`native-char-predicate-literal-check-build`; its first-runnable
acceptance target is `native-char-predicate-literal-pipeline-check`
(the `test_eq` and `test_lt` selectors), under the same existing
controller setup. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The Float add-literal slice covers direct `plusFloat#` with one
`Float#` formal and one canonical 8-hex raw-bit literal in either
operand position (bits decoded as exact signed `Int32`, never
through decimal or host FP; the two-formal v1.4 lane refuses
literals, so no double-admit). Its focused build targets are
`native-float-add-literal-check-build` plus the lane/classifier
control `native-float-add-literal-route-check-build`; its
first-runnable acceptance target is
`native-float-add-literal-pipeline-check` (the
`test_native_first_two_literal_workers` selector), under the same
existing controller setup. Fresh capture, native observations, and
the JAR launches are pending; the CURRENT roster records the
demonstrated scope.

The Double add-literal slice covers direct `+##` with one `Double#`
formal and one canonical 16-hex raw-bit literal in either operand
position (bits decoded as exact signed `Int64`, raw 64-bit result
with no Float-style mask, never through decimal or host FP; the
two-formal v1.4 lane refuses literals, so no double-admit). Its
focused build targets are `native-double-add-literal-check-build`
plus the lane/classifier control
`native-double-add-literal-route-check-build`; its first-runnable
acceptance target is `native-double-add-literal-pipeline-check`
(the `test_native_first_two_literal_workers` selector), under the
same existing controller setup. Fresh capture, native observations,
and the JAR launches are pending; the CURRENT roster records the
demonstrated scope.

The Float multiply-literal slice covers direct `timesFloat#` with
one `Float#` formal and one canonical 8-hex raw-bit literal in
either operand position (bits decoded as exact signed `Int32`,
never through decimal or host FP; the two-formal v1.x multiply lane
refuses literals, so no double-admit). Its focused build targets
are `native-float-mul-literal-check-build` plus the
lane/classifier control
`native-float-mul-literal-route-check-build`; its first-runnable
acceptance target is `native-float-mul-literal-pipeline-check`
(the `test_native_first_two_literal_workers` selector), under the
same existing controller setup. Both compilers run through the
caller-bound compiler profile before any child (see the
`_compiler_profile` no-child control). Fresh capture, native
observations, and the JAR launches are pending; the CURRENT roster
records the demonstrated scope.

The Double multiply-literal slice covers direct `*##` with one
`Double#` formal and one canonical 16-hex raw-bit literal in
either operand position (bits decoded as exact signed `Int64`,
raw 64-bit result with no Float-style mask, never through decimal
or host FP; `timesDouble#` is a phantom name and is explicitly
refused; the two-formal v1.x multiply lane refuses literals, so no
double-admit). Its focused build targets are
`native-double-mul-literal-check-build` plus the lane/classifier
control `native-double-mul-literal-route-check-build`; its
first-runnable acceptance target is
`native-double-mul-literal-pipeline-check` (the
`test_native_first_two_literal_workers` selector), under the same
existing controller setup, likewise compiler-profile-bound before
any child. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The Float divide-literal slice covers direct `divideFloat#` with
one `Float#` formal and one canonical 8-hex raw-bit literal in
either operand position (bits decoded as exact signed `Int32`,
never through decimal or host FP; the two-formal v1.8 divide lane
refuses literals, so no double-admit; 0/0 stays explicitly
uncovered by compiled artifact). Its focused build targets are
`native-float-div-literal-check-build` plus the lane/classifier
control `native-float-div-literal-route-check-build`; its
first-runnable acceptance target is
`native-float-div-literal-pipeline-check` (the
`test_native_first_two_literal_workers` selector), under the same
existing controller setup, likewise compiler-profile-bound before
any child. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The Double divide-literal slice covers direct `/##` with one
`Double#` formal and one canonical 16-hex raw-bit literal in
either operand position (bits decoded as exact signed `Int64`,
raw 64-bit result with no Float-style mask, never through decimal
or host FP; the two-formal v1.8 divide lane refuses literals, so
no double-admit). Its focused build targets are
`native-double-div-literal-check-build` plus the lane/classifier
control `native-double-div-literal-route-check-build`; its
first-runnable acceptance target is
`native-double-div-literal-pipeline-check` (the
`test_native_first_two_literal_workers` selector), under the same
existing controller setup, likewise compiler-profile-bound before
any child. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The Word unsigned quot/rem slice covers direct `quotWord#` /
`remWord#` over two `Word#` formals in either operand position
(actual AST order preserved, including reversed and repeated
formals; the `quotRemWord#` multi-result form refuses), emitting
the exact 22-op v1.13 `ludiv` / `lurem` bank template replayed as
the fixed `Long.divideUnsigned` / `Long.remainderUnsigned`
`(JJ)J` calls under gate `native-plan-v1.13`. Its focused build
target is `native-word-quot-rem-check-build`; its acceptance
target is `native-word-quot-rem-pipeline-check` (the
`test_WordQuot` / `test_WordRem` selectors), under the same
existing controller setup, likewise compiler-profile-bound before
any child. The pure fixture/oracle/shape controls run lease-free via
`native-word-quot-rem-evidence-check` (the `WordQuotRemEvidenceChecks`
class only, same existing Python file, no harness or build). The focused Java gate is `native-word-quot-rem-compiler-check`,
which runs the prebuilt `PlanWordQuotRemCheck` class only (60s plus
5s cleanup, Xmx256m, 4 CPUs, stdin closed; `compiler-test` itself
only runs `CompilerAbiCheck`, so one assembled `compiler-test-build`
elsewhere precedes focused runs). Divide-by-zero stays out of the live pool: only the
boxed Catch control pins it. Fresh capture, native observations,
and the JAR launches are pending; the CURRENT roster records the
demonstrated scope.

The Float subtract-literal slice covers direct `minusFloat#` with
one `Float#` formal and one canonical 8-hex raw-bit literal in
either operand position (ordered subtraction never commuted: the
subtrahend sign bit flips via XOR then `OFAdd`; bits decoded as
exact signed `Int32`, never through decimal or host FP; the
two-formal v1.8 subtract lane refuses literals, so no
double-admit). Its focused build targets are
`native-float-sub-literal-check-build` plus the lane/classifier
control `native-float-sub-literal-route-check-build`; its
first-runnable acceptance target is
`native-float-sub-literal-pipeline-check` (the
`test_native_first_two_literal_workers` selector), under the same
existing controller setup, likewise compiler-profile-bound before
any child. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The Double subtract-literal slice covers direct `-##` with one
`Double#` formal and one canonical 16-hex raw-bit literal in
either operand position (ordered subtraction never commuted: the
subtrahend sign bit flips via XOR then `ODAdd`; bits decoded as
exact signed `Int64`, raw 64-bit result with no Float-style mask,
never through decimal or host FP; the two-formal v1.8 subtract
lane refuses literals, so no double-admit). Its focused build
targets are `native-double-sub-literal-check-build` plus the
lane/classifier control
`native-double-sub-literal-route-check-build`; its first-runnable
acceptance target is `native-double-sub-literal-pipeline-check`
(the `test_native_first_two_literal_workers` selector), under the
same existing controller setup, likewise compiler-profile-bound
before any child. Fresh capture, native observations, and the JAR
launches are pending; the CURRENT roster records the demonstrated
scope.

The boot-validation slice natively re-checks every installed boot
index document through the existing FullValidation pipeline with
deterministic first failure (bounded reads, typed path/stage
refusals; historical receipts never count as passes). Its focused
build target is `native-boot-validation-check-build`. Genuine
all-documents-Pass traversal remains UNRUN against the bound schema
and ordered index documents; decoder-only evidence does not admit them.

The native boot-only larger decoder (`BootCanonicalJson`,
exposed additively as `FullValidation.validateBootPipelineStages`)
preserves the same semantic barrier stages; the Java boot
production consumer remains intermediate until exact native
qualification/wiring. Pure text callers own the strict-UTF8 and
16 MiB byte-cap prerequisites.

The boot-envelope census slice reports bounded parser counters for one
caller-owned producer document per probe invocation (64MiB bound); it is
envelope census only, not canonical/schema/JSTG admission and not native
full207 qualification. Its focused build targets are
`native-boot-envelope-census-check-build` (literal controls, pure legs)
and `native-boot-envelope-census-probe-build`. Resolve each BOOT document
path from the installed resource layout's `share/ghc-jvm/bootlib.index.json`
`docs[].path` entry (relative paths resolve against the index directory),
then pass one JSON document per probe invocation. Timings stay off unless
`--timings` is given:

```sh
BOOT_DOC=/absolute/path/to/document.json
make native-boot-envelope-census-check-build
make native-boot-envelope-census-probe-build
.build/native-cli/bin/bootenvelopecensuscheck
.build/native-cli/bin/bootenvelopecensusprobe "$BOOT_DOC"
.build/native-cli/bin/bootenvelopecensusprobe --timings "$BOOT_DOC"
```

GHC execution UNRUN.

The boot-validator-cli slice holds pure command/result contracts for
the compiler-owned Java validator CLI (pinned engine/schema, exact
argv gate, strict TSV and exit-code parsing with `TIMEOUT`
disambiguation). Its focused build target is
`native-boot-validator-cli-check-build`. It spawns no process;
supervised execution and jar binding stay future integration work.
GHC execution UNRUN.

The supervised boot-validator consumer (`BootValidatorRun` over
private immutable snapshots, launch preflight, version pin, exact
ordered coverage, both-stream completeness, strict UTF-8 decoding)
has its focused build target
`native-boot-validator-run-check-build` (base/directory/filepath/unix
consumer package set; snapshot IO legs use an owned temp staging
dir). No production caller is wired yet. GHC execution UNRUN.

The read-only sandbox helper (`BootValidatorSandbox`) supplies the
fixed deny-all-writes policy bytes and prefixes an absolute Java tool
argv with `/usr/bin/sandbox-exec -f <profile>` (no shell, bounded
lexical validation; caller binds profile/Java inputs and keeps the
existing supervisor envelope). Its focused build target is
`native-boot-validator-sandbox-check-build` (base/filepath only).
`BootValidatorRun` has one opt-in production caller: the
`runSourceToJarBootJava` entry validates installed boot documents
through it (UNRUN, uncompiled, unqualified); the normal installed
CLI does not wire it yet, and native-final validation stays owed.
When a caller binds a policy directory, both the version pin and the
validation run execute under the fixed policy, staged outside the
snapshot stage. GHC execution UNRUN.

The validator policy-file helper (`BootValidatorPolicyFile`)
materializes the fixed policy bytes in a caller-owned private empty
0700 directory for one callback (exclusive creation, inode-verified
cleanup; the callback keeps children reaped before returning) and
never relies on file modes for the child-write boundary. Its focused
build target is `native-boot-validator-policy-check-build`
(base/directory/filepath/unix). GHC execution UNRUN.

The bounded Java read-only boundary test
(`tests/e2e/test_boot_validator_java_readonly_pipeline.py`) runs the
actual version, VALID, and malformed-refusal probes under the fixed
policy with owner-bound pinned Java and compiler/rts/validator
classpath hashes; its maintained command is
`native-boot-validator-java-readonly-pipeline-check` (admitted
controller only, macOS sandbox-exec required). Actual Java invocation
UNRUN until admitted.

The metadata-prune-transport slice stages link pruning without a
fallback graph: the native helper converts a canonical EXPORT
document to a PLAN (`planMetadataTransport`), and the Java adapter
exports/applies staged JARs with mandatory production Linker
postvalidation downstream. Its focused build targets are
`native-metadata-prune-transport-check-build`,
`native-metadata-prune-compact-check-build`, and
`native-metadata-prune-transport-cli-build`; its stage-only acceptance
target is `native-metadata-prune-transport-pipeline-check` (round-trip
and refusal selectors), under the same existing controller setup plus
`GHC_JVM_METADATA_PRUNE_HELPER` (native helper binary) and
`GHC_JVM_METADATA_PRUNE_CLASSPATH` (JSON array of absolute JARs).
Phase timings are a default-off private helper diagnostic: with
`GHC_JVM_METADATA_PRUNE_TIMINGS=1` the helper emits bounded flushed
START/END lines per fine phase (read, outer_parse, one
`inner_doc_<document>_<stage>` line per embedded document in archive
order, reachability_filter, render_output, publish) to stderr; normal
runs stay quiet, and the lines are not part of installed prune
completion. The entry document reports `inner_doc_entry_decode_size`,
`unpack_parse`, `roundtrip`, and `validate_entry`; each link reports
`inner_doc_linkN_decode_size`, `unpack_parse`, and `roundtrip` with N
the zero-based archive ordinal. The outcome label carries a completed
document count (`ok_completed_docs=`/`refused_completed_docs=`, bumped
by entry validation and each link roundtrip) and the byte size measured
at that point. Entry decode moved out of the old outer phase into the
first inner document stage, so old outer timings are not comparable as
identical work. Across the index pass the retained set is one owned
per-link text copy plus one compact reachability skeleton per validated
link; the small entry text and program digest are likewise detached, so
the outer envelope and its lexemes are released before reachability
allocates. Canonical validation and projection stream over each owned copy
without constructing a per-link JSON DOM. Schema outcomes are deferred until
the global size/path checks, then interleaved with indexing in archive order
to preserve the legacy first refusal. The render pass splices retained raw
rows into the output, with strict per-link counts. The same 209-link,
56,266,110-byte export passes at `+RTS -M384m` with the qualified `-O1`
helper. That is a configured Haskell heap bound, not a measured RSS or
live-set peak. Every planned link payload matches the independent Python
oracle, and the applied JAR passes production Linker validation and full
archive-payload parity. The reachability_filter phase covers graph
resolution plus key-set forcing; render_output covers validation, row
splicing and plan assembly. Earlier phases measured different work and are
not directly comparable as phase speedups. Memory diagnostics are a second
default-off helper diagnostic: with `GHC_JVM_METADATA_PRUNE_MEMDIAG=1`
the timed CLI additionally emits `metadata-prune-memdiag:` lines to
stderr. Each link emits a `pre_decode:linkN` boundary line BEFORE its
decode (so a decode failure still leaves the last RTS observation), then
on success a `link:linkN` line with that link's decoded size and logical
transient bytes plus a second boundary line with owned and skeleton byte
sizes. The rollup emits `index_retained` (owned copies plus skeletons)
with its boundary line. Beside every boundary line the CLI emits one
`cumulative` RTS sample line (total allocated bytes and GC count since
process start, plus the live-bytes and generation snapshot from the most
recent GC of any generation), or an explicit `cumulative unavailable`
marker when RTS stats are disabled (no `+RTS -T`). All byte counters are
logical sizes, never residency; unchanged GC counts do not imply fresh
residency, and no line states any failure cause. The pure normal route
stays line-silent; the timed path characterizes the shared primitives
for both modes. The focused build
target `native-metadata-prune-memdiag-check-build` compiles the
`MetadataPruneMemDiagCheck` accounting checks only; run the checker
binary separately inside the existing admitted one-heavy controller.
The focused build target
`native-metadata-prune-timing-check-build` compiles the existing
`MetadataPruneTimingCheck` family checker only; run the checker binary
separately inside the existing admitted one-heavy controller.
Actual helper/native/JVM qualification is pending; the CURRENT roster
records the demonstrated scope.

The unary `Float#`/`Double#` conversion slice uses two original 24-probe
sources with direct `float2Double#`/`double2Float#` applications. Its
focused build targets are `native-fp-convert-check-build` and
`native-fp-convert-route-check-build`; its original-source acceptance
target is reserved for the pending Root E2E delivery
(`tests/e2e/test_native_fp_convert_pipeline.py`, family `fp-convert`),
under the same existing controller setup. It needs a newly built
installed family; the old RZM compiler cannot qualify CONVERT. Fresh
capture, native observations, and JAR qualification are pending; the
CURRENT roster records the demonstrated scope. Value-level RNE,
signed-zero, subnormal, and overflow semantics beyond the exact
replayed cases stay owed to that qualification.

The unary `Float#`/`Double#` square-root slice uses two original 24-probe
sources with direct `sqrtFloat#`/`sqrtDouble#` applications. Its focused
build targets are `native-fp-sqrt-check-build` and
`native-fp-sqrt-route-check-build`; its original-source acceptance
target is reserved for the pending E2E delivery (family `fp-sqrt`),
under the same existing controller setup. The float lane composes the
existing `f2d`/`dsqrt`/`d2f` ops under gate `native-plan-v1.10`; the
double lane is the single `dsqrt` op. It needs a newly built installed
family; the old RZM compiler cannot qualify SQRT. Fresh capture,
native observations, and JAR qualification are pending; the CURRENT
roster records the demonstrated scope. Exact roots, signed zeros,
subnormal, infinity, and negative-domain NaN semantics beyond the
exact replayed cases stay owed to that qualification.

The stronger parked-input regression is `packaged-stdin-data-wakeup-check`.
Inside the admitted one-heavy controller, it uses the existing
`GHC_JVM_WAKEUP_COMPILER=native`, `GHC_JVM_WAKEUP_INSTALL_HOME`,
`GHC_JVM_WAKEUP_NATIVE_GHC` and `GHC_JVM_WAKEUP_COMPILER_PROFILE` selectors,
plus `GHC_JVM_DEMO_CMD` naming that install's native command and the same
`GHC_JVM_NATIVE_PLAN_LEASED=1` admission marker. These values
select an admitted run; they do not establish admission. Run:

```sh
nix develop -c make packaged-stdin-data-wakeup-check
```

The native oracle and copied JAR must observe the park marker with empty
stdout, then print the exact wakeup result and exit successfully while stdin
remains open. The controller closes stdin only after exit. This tests
data-triggered wakeup before EOF; it does not assert byte consumption.
The original protected wakeup test and Haskell source remain unchanged.
The native reference passed this protocol on 2026-10-31. The installed
`2e3c220f1` candidate then failed in its frontend C stage: pinned clang could
not read `/dev/fd/63`. No JAR was published, and JVM data-before-EOF wakeup
remains unqualified. The test reuses the qualified native tool bindings and
authenticated native-driver route; generated stages and guest runs stay
sandboxed. Exact results are in CURRENT and
`.build/deliverables/native-installed-cli-baseline-20261031/stdin-data-blocker-20261031.json`.

The frontend FD rule is integrated in `528f52c57` (maintained probe in
`454b4ac9b`). Its new installed command is
`/private/tmp/jvm-ghc-install-0029-frontend-fd-528f52c-r1/bin/jvm-unknown-java25-ghc`.
Fresh external Hello compilation and two copied-JAR launches passed on that
installation: exact `Hello JVM!\n`, empty runtime stderr and exit 0. The retained
artifact is `.build/deliverables/native-installed-cli-baseline-20261031/Hello-frontend-fd-528f52c-r1.jar`.
This demonstrates the declared Java25/macOS arm64 profile only. The parked
source advances past the FD read but now fails spawning the pinned frontend
linker; JVM data-before-EOF wakeup remains unqualified. The existing baseline
directory contains separate `frontend-fd-528f52c-r1-{hello,data}-bindings.json`
records, so the Hello pass does not conceal that failure.

The linker chain is integrated in `a1d5ad8d6`. On the new
`/private/tmp/jvm-ghc-install-0029-linker-a1d5ad8` installation, the original
parked-input source now passes the CAPI frontend and fails later in native
lowering: `nested case is outside the producer scope`. No JAR or JVM wakeup
pass is claimed. The separate `linker-a1d5ad8-data-bindings.json` preserves
this result and its successful native reference.


The native signed Int# quotient/remainder slice has focused build leaves
native-int-quot-rem-check-build and native-int-quot-rem-route-check-build.
They exercise the existing v1.13 plan vocabulary and typed route. The maintained
tests/e2e/test_native_int_quot_rem_pipeline.py uses the existing admitted
native/JAR driver; a skip is unrun evidence. Fresh source capture and an actual
selected-worker receipt remain separate from functional output agreement.


Boot decoder and barrier regression build leaves are native-boot-canonical-json-check-build,
native-boot-canonical-json-probe-build and native-boot-full-validation-check-build.
They use the existing root Make driver with separate owned object/dump directories.
The existing native-boot-validation-check-build builds the bounded file/document
consumer. Its --documents SCHEMA MAX_BYTES DOCUMENT... mode accepts an explicit
1..16777216 byte cap; schema reads retain a separate 1 MiB cap. These maintained
checks remain unrun for the new semantic seam; all-207 syntax decode evidence
does not establish schema/semantic acceptance or installed no-Python compilation.


The native typed dispatcher now includes the delivered Int64, Word64, sized
signed and sized unsigned quotient/remainder projectors. The focused build
leaves are native-int64-quot-rem-check-build, native-word64-quot-rem-check-build,
native-sized-int-quot-rem-check-build, native-sized-word-quot-rem-check-build
and native-quot-rem-families-route-check-build. These migrate already registered
RTS operations to native backend plans; they add no new RTS primop registrations.
The 512 route controls, new family model checks and compiled Haskell pipeline
cases remain UNRUN. Prior direct Int64 model evidence does not qualify the new
dispatch wiring or native/JVM execution. No new IR/carrier contract is introduced.

The additive `PruneStage.runPruneStageWithNativePlanner` component composes
original validation, metadata export, the native planner, archive application,
and staged validation under one bounded operation. This is source development;
its focused checks and real-tool qualification remain unrun. It does not enable
a new installed/default pruning route or retire the reference implementation.
Build the maintained component check with
`nix develop -c make native-prune-stage-native-check-build`; its execution
requires the explicitly bound supervisor/runtime inputs and owned work root
documented in `native-hs/prune-stage/NativePruneStageCheck.hs`.

### Deferred migration abort regression

After one admitted `rts-test-build`, run the focused prebuilt-artifact selector
under the existing bounded heavy lease:

```sh
nix develop -c make rts-migration-abort-multi-pending-check
```

It checks multiple affected pending migrations and preservation of an unrelated
owner queue across abort. This JVM component check does not qualify compiled
Haskell scheduling or full Goal0023.

After one RTS/test build, `nix develop -c make rts-catch-mask-restore-check`
runs the existing catch-mask checks plus the AP_STACK mask-resume component.
The latter has 44 checks on real thunk UPDATE, MVar park, throwTo delivery,
unwind and re-entry under two masks. Its named mask observations match fresh
pinned GHC `-O0`/`-O1` runs of
`tests/e2e/fixtures/ap_stack_mask_resume/Main.hs`: the suspended body observes
the resumer mask, then the original mask frame restores `Unmasked`. This is
specific to the pinned unsafePerformIO scenario, not a universal mask rule.
The separate compiled-Haskell/JVM pipeline (`native-ap-stack-mask-pipeline-check`)
is not qualified by the component result.

After one RTS/test build, the nested `orElse` async-abort regression runs with:

```sh
nix develop -c make rts-catchretry-async-abort-check
```

It checks left/right child read retention, child-write discard, parent
transaction restoration, stale-read validation and underflow. The old abort
arm loses four read-retention checks; the repaired arm passes all 40.
The same target also runs `StmOrElseUpdateBoundaryCheck`: 12 assertions cover
an inner lazy thunk forced in the left `orElse` branch under an outer thunk
and transaction, async abort, fresh-transaction restart, commit and sharing
without replay. Both checks use the real runtime stack paths. These are JVM
component results; broader boundary combinations and
compiled-Haskell STM qualification remain separate.

After the same admitted RTS/test build, the ATOMICALLY restart boundary suite
uses the maintained prebuilt-artifact selector:

```sh
nix develop -c make rts-atomically-restart-boundary-check
```

It covers nested UPDATE, outer masking, underflow and both pre-claim and
in-run reserve failure, alongside the independent
`rts-async-stm-thunk-recovery-check` reproducer. These JVM component checks
do not establish compiled-Haskell STM qualification.
