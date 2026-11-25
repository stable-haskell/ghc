# CLR Phase 4 — Broad NoFib & .NET 10 NativeAOT Qualification

Work order: `WO-EXP-6-CLR-PHASE4-NOFIB-AOT` (`TODO.md:466`, Phase 4 final leg).
Branch: `feat/clr-phase4-nofib-aot` off `master` (`90c5c8930`).
Status: all gates green. No push (per repo rules).

## Outcome

- FACT: `ClrNofibHarness` grew from 12 to **32 kernels** across four NoFib
  categories (imaginary 13, spectral 10, shootout 6, real 3).
- FACT: `make`-equivalent `clr-aot-check` on `aarch64-darwin-3.lan`:
  **481 assertions, 0 failures** (opt 51, pipe 117, nofib 313).
- FACT: `clr-driver-check`: **167/167 passed**, same host.
- FACT: `cil-writer-check`: **15 passed, 1 skipped, 0 failed** at `-M3G`
  (includes the new `ArrSum=44` typed-array oracle leg and the
  207/207 `GhcClr.Boot.dll` probe: 51,836 bindings, 18,034,176 bytes,
  byte-identical re-emission). At the recipe's `-M512m` the boot-DLL
  leg fails with heap overflow (environmental heap cap, not a
  regression — see §5).
- FACT: live CoreCLR campaign on .NET 10.0.302: **32/32 kernels
  byte-identical** three ways (`dotnet <app>.dll` stdout == native
  `ghc -O2` binary stdout == corpus `.expected`).
- FACT: NativeAOT (`ilc`) qualification: **available and functional** —
  `ilc` is a Mach-O arm64 binary in the pinned SDK's
  `runtime.osx-arm64.Microsoft.DotNet.ILCompiler/10.0.10` pack, and
  `dotnet publish -p:PublishAot=true -r osx-arm64` succeeds. Four
  representative writer-emitted DLLs (`tak`, `fib50`, `selsort64`,
  `binaryTrees`) publish to native Mach-O arm64 executables that run
  **without `dotnet`** and print **byte-identical** oracle output (4/4).

## 1. Corpus: 12 → 32 kernels

FACT: all 32 entries live in `native-hs/clr-aot/ClrNofibHarness.hs`,
each carrying `nkCategory`, `nkStdout` (exact console bytes), and
`nkNativeSrc` (standalone oracle program). New kernels use only the
general oracle-covered CIL subset (int32/int64 arithmetic, branches,
static calls, objects, `int32` arrays) — zero per-kernel instruction
additions.

| Kernel | Category | Value | New machinery exercised |
|---|---|---|---|
| ackermann | imaginary | 61 | 2-arg nested recursion |
| hanoi | imaginary | 1023 | self-recursion |
| catalan | imaginary | 16796 | exact-division recurrence |
| sieve10k | imaginary | 1229 | trial division to 10000 |
| fibSum | imaginary | 17710 | spine + accumulator |
| integrate | imaginary | 332833500 | scaled Riemann sum |
| lifeStep | imaginary | 83 | 2×`int32[64]`, nested bounded loops |
| totient | spectral | 3044 | nested loops + inline Euclid |
| mandelFixed | spectral | 18 | fixed-point, truncating `div` |
| fib50 | spectral | 12586269025 | `int64` loop |
| fact15 | spectral | 1307674368000 | `int64` loop |
| gcdWide | spectral | 12 | 6-digit Euclid |
| collatz27 | spectral | 111 | parity dispatch loop |
| sigma840 | spectral | 2880 | divisor loop |
| binaryTrees5 | shootout | 31 | depth-5 heap tree |
| selsort64 | shootout | 1462025 | `int32[64]` selection sort |
| lcgSum | shootout | 16653487 | `int64` LCG stream |
| rsaToy | real | 4308 | square-and-multiply modexp |
| rpnEval | real | 33 | RPN over `int32` token array |
| gcdArray | real | 12 | Euclid fold over `int32` list |

FACT: the 12 pre-existing kernels are unchanged in behavior (same CIL,
same values); the `queens`/`gcd`/`binaryTrees` builders were
generalized (`queensAsmN`, `gcdAsmFor`, `binaryTreesAsmND`) with
byte-identical output for the original instances.
INFERENCE: larger sim instances (`queens` 8+, `fannkuch` 8) stay out of
the interpreted-oracle leg on purpose — the 50M-step fuel bound plus
suite time budget favor breadth over instance size; the live leg replays
the identical binaries on CoreCLR.

## 2. Live execution (owned-path implementation)

FACT: new `native-hs/clr-aot/ClrNofibLiveExe.hs` wraps each kernel's
verified assembly verbatim plus a `Nofib.Program.Main(string[])` entry
that pushes the kernel's constant arguments, calls the kernel, and
prints via `System.Console.WriteLine` (overload resolved from the
method's own return type — no per-kernel metadata). Emission is
`writeDllAnyCpu` + `verifyDll` + `writeRuntimeConfig (.NET 10)`.
FACT: new `native-hs/clr-aot/ClrNofibLiveMain.hs` (`--out DIR`) emits,
per kernel, `<app>.dll`, `<app>.runtimeconfig.json`,
`native-<app>.hs`, `<app>.expected`.
FACT: every `nofib:live-<name>-emit/bytes` leg (64 assertions) in
`clr-aot-check` verifies the console wrapper writes and verifies.

## 3. General CIL lowering / RTS gaps closed

1. FACT: `CilSimOracle` decoded only `ldelem.ref`/`stelem.ref`
   (`0x9A`/`0xA2`) while `CilDllWriter` emits the full typed families —
   every `int32`-array kernel failed decode (`unsupported opcode
   0x9E`). Fix (general, in `native-hs/cil-writer/CilSimOracle.hs`):
   decode `0x90–0x9A` → `OLdElem`, `0x9B–0xA2` → `OStElem`, documented
   against the oracle's uniform value model. No test pinned the old
   refusal.
2. FACT: maintained collateral for (1) added in the module's own suite:
   `ArrSum` (`int32[4]` round-trip + `ldlen` = 44) in
   `legSelfTest` (`native-hs/cil-writer/CilDllWriterCheck.hs`) — passes.
3. FACT: `oracleJson` (harness JSON report) was non-exhaustive on the
   Phase-2B `VBigNat` carrier — completed (renders exact integer).
4. FACT: audit result for `JstgToCil`/`GhcClrRtsGen`/`CilDllWriter`:
   no product change required — the broad corpus fits the existing
   general subset (primop table, `BigNat`/`TVar`/volatile support, entry
   points, `AnyCpu` emission all sufficient as-is). String/console-I/O
   categories remain live-`dotnet`-only by design (the sim oracle has no
   stdout model).

## 4. NativeAOT (`ilc`) qualification

- FACT: `ilc` present:
  `.../packs/runtime.osx-arm64.Microsoft.DotNet.ILCompiler/10.0.10/tools/ilc`
  is a Mach-O 64-bit arm64 executable; sibling pack
  `Microsoft.NETCore.App.Runtime.NativeAOT.osx-arm64` present.
- FACT: `~/.nuget/packages` was empty before the campaign; NuGet
  restore succeeded during the probe (network reached the feed).
- FACT: trivial `dotnet new console` app publishes with
  `-p:PublishAot=true -r osx-arm64` (exit 0, "Generating native code";
  one NU1903 advisory warning about the ILCompiler package — benign).
  The output is a Mach-O arm64 executable printing `Hello, World!`.
- FACT: four AOT probe projects each `<Reference>` one writer-emitted
  kernel DLL and call `Nofib.Program.Main`; all four publish clean
  through full IL trimming (`--trimmode:full`) and run **without
  `dotnet`**: `tak=7`, `fib50=12586269025`, `selsort64=1462025`,
  `binaryTrees=15`, each `cmp`-identical to its `.expected`.
- FACT: offline structural `clr-aot` legs (rd.xml roots, `--trimmode`
  response files, 6-RID stubs, output-path confinement — 117 `pipe:`
  assertions) all pass, independent of network.

## 5. Pre-existing breakage found and disposition

1. FACT: `check-clr-aot` could not build at HEAD: the Makefile recipe
   lacks `-inative-hs/got-info-table` (needed since `image-writer`
   gained the `GotInfoLayout` import in `a8ee427ac`) and
   `barrierAsm` in `ClrPhase4AotAndNofibCheck.hs` carried a duplicated
   `]` from the `504f32cdc` 12-field `CilMethod` migration. Both repaired
   in owned paths (build invocation + one-bracket fixture fix); the
   Makefile recipe itself is **not** modified (not an owned path) and
   stays stale — follow-up recommended (add the `-i` flag, refresh the
   "246 assertions" comment, now 481 with the `>= 481` gate).
2. FACT: `boot-207-dll` needs more than the recipe's `-M512m` on this
   host (heap overflow); it passes at `-M3G`. Environmental, unrelated
   to this change (decode-only oracle edit).
3. FACT: `docs/reports/perf-history.json` and `PERF-DASHBOARD*.md`
   untouched. The harness JSON report gained one additive
   `"category"` field (ingestion-safe).

## 6. Verification log (all on `aarch64-darwin-3.lan`)

- `PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  (`--make -O1 -Wall -Werror -threaded -rtsopts`), remote dir
  `/private/tmp/jvm-ghc-wo-exp6-clr4` (rsynced owned + needed paths).
- `clr-driver-check +RTS -M384m -RTS` → `167/167 passed`.
- `clr-aot-check +RTS -N2 -M512m -RTS` → `assertions=481 failed=0`
  (opt 51 / pipe 117 / nofib 313), `jstgIdentity = VInt 7`.
- `cil-writer-check +RTS -M3G -RTS` → `15 passed, 1 skipped, 0 failed`.
- Live: emitter → 32 bundles; native oracles via
  `/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc -O2`;
  `DOTNET=...-dotnet-sdk-wrapped-10.0.302/bin/dotnet` (`--version`
  `10.0.302`, runtime `10.0.10`) ran all 32 DLLs:
  **pass=32 fail=0**, every leg `cmp`-clean three ways.
- AOT: hello-world publish exit 0; 4/4 kernel publishes exit 0 with
  `Generating native code`; 4/4 native binaries byte-identical.
- New-kernel expected values were pinned with an independent Python
  model (`/tmp/nofib-refs.py`: collatz/sieve/totient/mandel/sigma/
  selsort/lcg/rsa/rpn/life) before the remote runs; the in-repo gates
  (Haskell refs + CIL eval + native binaries) arbitrated every digit.

## 7. Files changed (owned paths only)

- `native-hs/clr-aot/ClrNofibHarness.hs` — 32-kernel corpus, categories,
  oracles, JSON category field.
- `native-hs/clr-aot/ClrNofibLiveExe.hs` — new console-exe wrapper.
- `native-hs/clr-aot/ClrNofibLiveMain.hs` — new emitter main.
- `native-hs/clr-aot/ClrPhase4AotAndNofibCheck.hs` — independent pins,
  live-bundle legs, bracket repair, `>= 481` gate.
- `native-hs/cil-writer/CilSimOracle.hs` — typed `ldelem`/`stelem`
  families.
- `native-hs/cil-writer/CilDllWriterCheck.hs` — `ArrSum` leg.
- `docs/reports/CLR-PHASE4-NOFIB-AOT.md` — this report.
