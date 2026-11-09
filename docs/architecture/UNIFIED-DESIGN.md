# Unified driver design

- **Status:** design, not implemented as a GHC-tree change
- **Date:** 2026-11-09
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Profile:** `stable-ghc-9.14`, target triple `jvm-unknown-java25`, Java 25

This document records how the JVM compiler sits inside GHC's own driver.
It does not replace the JSTG contract, the post-unarise seam, or the RTS.
ADR 0010 remains the description of the current oracle-hook route. The end
state below is that route expressed as a target and a pipeline phase, rather
than as a second compiler wrapped around GHC.

## 1. One cross compiler

`jvm-unknown-java25-ghc` is GHC configured with `--target=jvm-unknown-java25`.
It is not a separate product that happens to invoke GHC.

GHC selects the target when that compiler is built. The installed
`settings` file records `target arch`, `target os`, and the word size, and
the backend follows from that platform. The installed program is named
`<target>-ghc`. A native `ghc`, a `wasm32-wasi-ghc`, and a
`javascript-unknown-ghcjs-ghc` are different compilers. None of them
retargets itself because of a flag on one invocation. There is no runtime
`ghc --target=` that switches NCG, LLVM, the JavaScript backend, and the
JVM backend inside one binary, and this design does not add one.

This repository builds that GHC with cabal-install. The pinned tool is
cabal-install 3.17 (`nix/native-ghc.nix`, `nix/cabal-install-317.nix`).
Hadrian is at best a legacy build system. It is not how this compiler is
built, and a Hadrian flag or a Hadrian target is not a constraint on this
design. Upstream documents that still say `hadrian/build` describe that
legacy path, not this one.

So the user-facing statement is:

```text
jvm-unknown-java25-ghc Main.hs     ≡     ghc Main.hs
```

when that `ghc` is the bindist whose target triple is `jvm-unknown-java25`.
The triple is parsed as architecture `jvm`, vendor `unknown`, OS `java25`.
It is the name already used by this repository. The `settings` file of that
bindist records it. `ghc --info` reports it. A native bindist's `settings`
do not.

GHC already uses both axes for a non-CPU target. `ArchJavaScript` with
`OSGhcjs` is `javascript-unknown-ghcjs`. `ArchWasm32` with `OSWasi` is
`wasm32-wasi`. Architecture is the code's machine, which need not be a
physical CPU. OS is the target execution environment, which need not be a
kernel. Library CPP sees `*_HOST_ARCH` and `*_HOST_OS`, and in code compiled
by a cross compiler those macros name that code's target. Cabal's `arch()`
and `os()` test the same two axes. Vendor is not a branch GHC's libraries use.

For this target the predicates are:

| Axis | Value | Predicate, once the target exists | Meaning |
|---|---|---|---|
| Architecture | `jvm` | Cabal `arch(jvm)`, CPP `jvm_HOST_ARCH` | The code is JVM bytecode. This is the backend test. |
| OS | `java25` | Cabal `os(java25)`, CPP `java25_HOST_OS` | The Java 25 baseline this bindist targets. Not a kernel and not a JVM vendor. |
| Vendor | `unknown` | none | Left unused, as GHC leaves it. |

There is no `os(jvm)`, no `jvm_HOST_OS`, and no second architecture test for
the same fact. `if(os(jvm))` would put the machine on the environment axis
and then collide with `os(java25)`.

An ABI that cannot be linked or loaded with the vanilla objects is a
separate compiler, configured as its own target. Upstream GHC instead
keeps one `ghc` and selects that ABI with a way. `-prof` changes closure
and info-table layout, so a profiled object does not link with a vanilla
one. This design does not offer that mix. The profiled compiler is a
second bindist:

```text
aarch64-unknown-linux-prof-ghc
jvm-unknown-java25-prof-ghc
```

`prof` is the bindist's ABI tag. The vanilla compiler refuses `-prof`
rather than emitting the other ABI. `-threaded` stays a link of the
vanilla compiler where the objects match. The JVM RTS is the threaded
one. It is not a `thr` compiler.

Cabal's platform is only `arch` and `os`. Its triple parser skips the
vendor and treats the rest as the OS, hyphens included, so the string
`aarch64-unknown-linux-prof` would be `os(linux-prof)` and every
`if os(linux)` stanza would go false. Profiling does not want different
sources. It wants the same `.cabal` file compiled by the other compiler
into that compiler's package database. The profiled compiler therefore
reports `arch(aarch64)` and `os(linux)`, and its program name is the
only place `prof` appears.

GraalVM JIT and Temurin execute one vanilla ABI. Same class files, same
compiler: `jvm-unknown-java25-ghc`. Pinned Temurin 25 is the qualified run
of that ABI. GraalVM JIT is another run of it. Neither is `os(graal)` or
an ABI tag. No `arch(graal)`, `os(graal)`, `graal_HOST_ARCH`, or
`graal_HOST_OS`. Graal native-image is a different substrate and is not an
output of this backend.

Linux, Darwin, and Windows remain the OS of the JVM process. Haskell
`os(linux)` and `os(windows)` are the question a library asks when it
still contains the host-kernel CPP that `unix`, `Win32`, `process`, and
the FFI imports use today. On this target that question belongs to the
native profile inside the RTS, at the foreign call, the path, the signal,
or the process. Ordinary Haskell sees `os(java25)`. It does not see
`linux_HOST_OS` because the compiler happened to run on Linux. Whether a
package that still contains that CPP is built as POSIX, as the real host
OS, or refused until it is ported is the open gap in
`docs/research/review-2026-09-21/09-roadmap-parallelism.md`. This design
does not close it.

A library that ships its own class files lists them with `jvm-sources`.
The field is the JVM counterpart of `c-sources`: Cabal does not have it
yet, the entries append across matching conditionals, and each entry is
a `.java` file or a `.class` file. A `.java` file is compiled for the
target VM. A `.class` file is installed as built.

A class that loads on both Temurin and the GraalVM JIT is one entry
under `if arch(jvm)`. The Graal call sits in its own class, loaded only
after the running VM has been seen. Both runs share that package, and
the `.cabal` file has no second branch.

A class HotSpot cannot load belongs to the compiler
`jvm-unknown-java25-graal-ghc`. The `.cabal` file then names two
different files. Cabal as of 3.16 can express that with `os` and
`arch` only. An `abi()` test would express the same files without
overloading the OS. Both spellings follow. Neither lets the vanilla
compiler swap the file in with a flag.

Cabal today. `Distribution.System.Platform` is `Platform Arch OS`.
`platformFromTriple` skips the vendor and takes the remainder, hyphens
included, as the OS. The triple `jvm-unknown-java25-graal` is therefore
`arch(jvm)` and `os(java25-graal)`. No Cabal change is required, and
`os(java25)` is false when that compiler configures the package. Shared
files must sit under `arch(jvm)`. A package that listed its only JVM
files under `if os(java25)` would drop them on the graal compiler. The
OS condition is carrying an ABI.

```cabal
if arch(jvm)
  jvm-sources: common/Support.class
if arch(jvm) && os(java25)
  jvm-sources: stock/Vm.class
if arch(jvm) && os(java25-graal)
  jvm-sources: graal/Vm.class
```

With an `abi()` extension. The graal compiler would report the same
platform as the stock compiler, `arch(jvm)` and `os(java25)`, plus an
ABI tag `graal`. `os(java25)` stays true for both, so a library that
means "any Java 25 ABI" writes that one test. The same test would let a
profiling compiler keep reporting `os(linux)` and still expose
`abi(prof)` to the rare package that has a profiling-only source.
Cabal 3.16 has no such condition, and `ghc --info` would have to grow a
field Cabal reads. This spelling is not implemented.

The default compiler reports `abi(vanilla)`. That is GHC's existing name
for the way with no profiling and no other ABI suffix, and the program
name does not grow a `-vanilla` component: `jvm-unknown-java25-ghc` and
`aarch64-unknown-linux-ghc` are the vanilla bindists. A missing ABI
field in `ghc --info` means vanilla, so a compiler that predates the
field still matches `abi(vanilla)`.

`!abi(graal)` is the wrong way to name the stock file. It is also true
for `abi(prof)` and for any later tag. Once two non-default ABIs exist,
the stock class belongs only under `abi(vanilla)`.

```cabal
if arch(jvm)
  jvm-sources: common/Support.class
if arch(jvm) && os(java25) && abi(vanilla)
  jvm-sources: stock/Vm.class
if arch(jvm) && os(java25) && abi(graal)
  jvm-sources: graal/Vm.class
```

The `os()` spelling has no separate vanilla tag. `os(java25)` is that
compiler, and `os(java25-graal)` is the other one.

What changes inside that compiler, relative to a native one, is the backend
pipeline and the link products. Parser, renamer, typechecker, plugins, Core,
STG, and unarisation stay GHC's. The branch is the same place
`stgToCmmHook` occupies today: after unarisation, before Cmm. Cmm has
already chosen a native stack, native registers, and info tables. The JVM
backend does not implement `backendCodeOutput` beside NCG.

The JavaScript backend is the precedent. It is a `Pipeline` of its own
(`jsPipeline` in GHC 9.14's `GHC.Driver.Pipeline`), reached only when the
compiler's target is JavaScript. The JVM backend is a pipeline of that
shape, reached only when the target is `jvm-unknown-java25`.

The two programs that exist now are the bootstrap of this compiler, not a
second design:

| Program today | Role in the end state |
|---|---|
| `frontend/app/Main.hs` (`ghc-jvm-frontend`) | A GHC API session. It calls `GHC.runGhc` and `Make.load'` and installs `stgToCmmHook`. ADR 0010 chains that hook to native `codeGen`. `--jstg-only` emits no Cmm groups and still runs the rest of the native pipeline on an empty Cmm stream. Neither route is "stop at the hook" for every compile. The JVM pipeline replaces that branch: after unarisation, produce `Jstg.Doc` and do not enter Cmm. |
| `native-hs/classfile-writer/PureCompilerMain.hs` (`jvm-unknown-java25-ghc`) | Flags, package database, JSTG inputs, class emission, JAR assembly, and the daemon. Those become the JVM phase pipeline and link, plus a driver mode. Putting a flag in `ghc/Main.hs` alone would leave this wrapper in place. The integration is target `settings`, phase dispatch, the compilation manager, and the link plan. `jsPipeline` is the shape of that pipeline. |

Until that move lands, both binaries stay. This document does not claim the
move has been made. The oracle GHC in `artifacts/native-ghc` is still not
rebuilt.

## 2. Products

On this target the link products replace the native ones. They do not join
them.

| Native phase product | JVM phase product |
|---|---|
| `.o` object | `.class` files for that module |
| `.a` archive | library JAR, no entry point |
| linked executable | executable JAR |
| kept `.s` or `.cmm` | kept `.jstg.json` |

`-c` stops after the per-module product, as it does for objects. The default
mode links, and `-o` names the executable JAR. A library JAR is the archive
step, not a second kind of executable.

## 3. JSTG is a pipeline phase

JSTG stays a language this compiler writes and reads. Goal 0032 already
built that on the out-of-tree driver and marked it complete: in-memory
`Jstg.Doc` for a normal compile, `-ddump-jstg` and `--jstg-out <dir|->` to
emit it, and `.jstg` / `.jstg.json` / stdin `-` as inputs. A JAR built from
`Main.hs`, from `Main.jstg.json`, and from a pipe of `--jstg-out -` is
byte-identical. This section places that behavior on GHC's phase table so
the driver stops being a special case.

GHC's driver (`GHC.Driver.Phases.startPhase`, `GHC.Driver.Pipeline`) picks
the first phase from the file suffix. `.cmm` starts at `CmmCpp`. `.s` starts
at `As`. `.o` starts at link (`StopLn`). `-E`, `-C`, `-S`, and `-c` are
`StopPhase` values: they choose where a one-shot pipeline stops. Text dumps
such as `-ddump-simpl`, `-ddump-stg-final`, and `-ddump-cmm` are not phase
products. GHC cannot read them back. JSTG is in the other category, the
category `.cmm` and `.s` are in.

On the JVM target the pipeline is:

```text
Haskell source
  parser, renamer, typechecker, plugins, Core, STG, unarise
  ↓
Jstg          phase value: normalized Jstg.Doc
  ↓
Class         .class files
  ↓
JarLink       library JAR or executable JAR
```

`Jstg.Doc` is the in-memory phase value. Canonical JSON is its file form.
Ordinary compilation passes the value and does not write the file, which is
Goal 0032's in-memory handoff. The bytes on disk are that same document.
They are not a pretty-print.

What the driver does today, and what this design keeps
(`PureCompilerMain.runCompiler`):

- `-ddump-jstg` writes `<Module>.jstg.json` beside the JAR and still
  compiles the JAR. It is a dump of the phase product. It is not a
  `StopPhase`. GHC's `-ddump-cmm` is the flag family. The difference is
  that these bytes are valid input.
- `--jstg-out DIR` or `--jstg-out -` writes the documents and does not
  compile a JAR, unless `-o` is also set. With `-o`, it writes the
  documents and compiles. That is the implemented stop, and it stays.
- stdin `-` is a stream of one or more JSON documents, not a single
  document. `parseJstgStreamDocs` splits that stream. A `.jstg.json`
  file is the same reader. The compound suffix has to be recognized as
  JSTG, not as `.json` of unknown type.

The GHC-shaped stop, which the wrapper does not spell as `-E`/`-C`/`-S`/`-c`
today:

| Request | JVM target | Native meaning being followed |
|---|---|---|
| `-E` | Stop after preprocessing, as GHC does. No JSTG yet. | `-E` |
| `-C`, `-S` | Refused. This target has no C and no assembly. | those products |
| `-c` | Stop after `.class`, before the JAR link. | stop after `.o` |
| `--jstg-out` without `-o` | Stop after the JSTG file is written. | a stop phase, not a dump |
| `-ddump-jstg` | Write JSTG and continue through the JAR. | `-ddump-*` |

Suffixes, JVM target only:

| Input | First phase | Same idea in a native GHC |
|---|---|---|
| `.hs` / `.lhs` | the usual Haskell phases, then `Jstg` | `.hs` → `Hsc`, then NCG or LLVM |
| `.jstg`, `.jstg.json` | `Jstg` | `.cmm` → `Cmm` |
| `.class` | `JarLink` | `.o` → link |
| stdin `-` | `Jstg`, one or more documents | not an upstream suffix; kept from Goal 0032 |

The native, JavaScript, and WebAssembly pipelines do not grow a `Jstg`
phase. Their dumps stay lossy. Feeding a `.jstg.json` to a native `ghc` is
a usage error, as feeding a `.cmm` file to a compiler that cannot parse Cmm
is.

Validation stays part of entering and leaving the phase. A document that is
not canonical, not the admitted ABI, or not a closed module is refused
before any class is written. The lowering reads the validated `Jstg.Doc`.
It does not import `CgStgTopBinding`. That is `INV-COMP-002`, and Goal 0032
already states it for the in-memory path. An in-tree backend does not relax
it: the adapter still normalizes, and the class-file writer still consumes
only the normalized document.

## 4. The daemon is a driver mode

`ghcd` is a mode of `ghc`, in the same list as `--make` and `--interactive`.
It is not a JVM program and not a second executable. Every target-named
compiler can be started as a daemon of itself:

```text
# today
jvm-unknown-java25-ghc --daemon-serve
jvm-unknown-java25-ghc --daemon Main.hs

# proposed: a plain invocation uses the daemon when it is already listening
jvm-unknown-java25-ghc Main.hs
```

A native GHC does not have this mode today. Adding it is a driver change,
beside `DoMake` and `DoInteractive` in the mode flag table. The JVM compiler
is the first implementation, under the flags below. The protocol does not
mention class files, JARs, or JSTG. A native daemon, if ported, is a
different process: its warm state is not this compiler's boot JAR.

What the current daemon already does (`PureCompilerDaemon`, Goal 0034
Stage B), and what the generic mode keeps:

- One binary is client and server.
- The server listens on a Unix socket of mode `0600` inside a directory of
  mode `0700`. The directory is owned by the calling uid. A `flock` on
  `<socket>.daemon.lock` decides which process is the server.
- Frames are length-prefixed. Request tags are compile `1`, status `2`,
  stop `3`. Response tags are `101`, `102`, `103`. A frame larger than
  256 MiB is refused.
- The compile request carries the client cwd, the normalized argv, and
  stdin bytes when the argv contains a positional `-`. The response carries
  the exit code, stdout, and stderr.
- Forwarded argv drops `-j`, `--jobs`, `-jsem`, and the daemon's own flags.
  The server runs jobs on a bounded pool (`--daemon-cores`, default 4).
- `--daemon-status` and `--daemon-stop` speak the status and stop tags.
- `--help` and `--version` never contact the daemon.

`--daemon` stays what it is: the client. It auto-spawns `--daemon-serve`
when the socket is cold. Renaming that flag into "start the server and
return" would change a working command. `-daemon` is a proposed extra
spelling for the foreground-or-detached server start, and it is not an
alias that redefines `--daemon`. `--daemon-serve` stays the foreground
server.

A later plain `<target>-ghc` connecting by itself is proposed driver
policy, not current behavior. Today a compile contacts the daemon only
when `--daemon` was passed or `GHC_JVM_USE_DAEMON` is set, and only when
`--no-daemon` was not passed. `GHC_NO_DAEMON` and `GHC_JVM_NO_DAEMON` also
force one process. Explicit mode flags win over the environment
(`shouldUseDaemonByEnv`).

Socket resolution today is `--socket`, else `GHC_JVM_DAEMON_SOCKET`, else
`/tmp/ghc-jvm-ghcd-<uid>/ghcd.sock`. The proposed default adds the target
and the bindist: `/tmp/ghc-daemon-<uid>/<target>/<compiler-id>/ghcd.sock`.
Precedence for the proposed names is `--socket`, else `GHC_DAEMON_SOCKET`,
else `GHC_JVM_DAEMON_SOCKET`, else that default. The old variable remains
an alias so current trees keep working.

A distinct default path keeps two ordinary daemons apart. It does not
authenticate the client. The compile frame carries the client cwd, the
argv, and stdin (`encodeCompileReq`). It does not carry the client
executable. An explicit `--socket` can point two compilers at one server
on purpose. The server keeps today's check: the flock, the uid-owned
directory, and the socket mode.

The warm state stays behind the job runner. Today that runner preloads
`PreloadedBootCache` and compiles in the server process. A native daemon
would preload whatever its pipeline reuses. The frame protocol does not
change.

The JVM bindist already has this mode under `--daemon`, `--daemon-serve`,
`--daemon-status`, and `--daemon-stop`. Upstream native GHC does not.
Porting the same protocol there is a later driver change, not a requirement
for dropping a separate `ghcd` binary from this bindist. `-daemon` remains
a proposed spelling. Until it exists, the server is `--daemon-serve` and
the client that auto-spawns it is `--daemon`.

## 5. What stays outside the driver

- JSTG remains the normalized, versioned, deterministic document of
  architecture plan §5.2 and §5.3. The phase value is that document, whether
  it crosses a function call or a file.
- Linearity, refinement checking, and documentation comments end in the
  frontend phases, before `Jstg`. They do not become JSTG fields.
- The Java RTS, the scheduler, and the class-file writer stay outside
  Cmm. The compiler that produces the JAR is a native host program
  (architecture plan §5.5). Temurin and the GraalVM JIT are two runs of
  the vanilla `jvm-unknown-java25` ABI. A Graal-only ABI that HotSpot
  cannot load is the separate compiler `jvm-unknown-java25-graal-ghc`.
  Profiling is `jvm-unknown-java25-prof-ghc`, not `-prof` on the vanilla
  compiler.
- Python stays off the installed compiler, the daemon, and the link phase
  (`INV-COMP-006`).

## 6. Current code this design is aligning

These are the pieces the end state absorbs. They are the behavior to keep
while the entry point changes.

- Target name and host compiler: architecture plan §5.5.
- Separate API driver and `stgToCmmHook`: ADR 0010. The hook exports JSTG
  and, except on `--jstg-only`, chains to native codegen. Still the built
  route.
- In-memory `Jstg.Doc`, `-ddump-jstg`, `--jstg-out`, `.jstg` / `.jstg.json`
  / stdin `-`, byte-identical JARs: Goal 0032, recorded complete.
- Daemon process, socket, frames, flock, argv stripping, boot cache:
  `native-hs/classfile-writer/PureCompilerDaemon.hs`.

The gap is structural. The phase exists in a wrapper driver, the target
exists as a program name outside `settings`, and the daemon connects only
when a JVM-specific environment variable or `--daemon` asks it to. Closing
the gap means putting the target in `settings`, dispatching a JVM pipeline
the way `jsPipeline` is dispatched, and linking from that driver. A new
flag in `ghc/Main.hs` by itself would leave the wrapper in place. The JVM
runtime does not learn any of this.

Reviewed against the current driver on 2026-11-09. The corrections in
this revision are the ones that review required: the architecture and OS
axes above, dump flags separated from stop phases, `--daemon` left as the
client, and both frontend routes described as they are built.
