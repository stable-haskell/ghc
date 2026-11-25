# Canonical Multi-Backend Compilation — Progress (Track F, WO-TRUE-TRACK-F)

Date: 2026-11-25. Host for verification: `aarch64-darwin-3.lan`
(`arm64`). Work order: `WO-TRUE-TRACK-F-CANONICAL-COMPILE`.

Labels: **FACT** = observed this session (command output, file bytes,
test results). **INFERENCE** = conclusion drawn from facts, marked as
such. Nothing in this report overwrites `perf-history.json` or any
existing `*-summary.json`: each campaign wrote one NEW receipt,
`docs/reports/canonical-multibackend-receipt.json` (69 cells each;
slice 2 overwrote the slice-1 receipt with the post-fix campaign).

## 1. What was built

- **FACT**: `native-hs/canonical-multibackend/CanonicalMultibackendCompile.hs`
  is a new `Main` that compiles one canonical `benchmarks/suite/**`
  `.hs` program through the real shared in-tree pipeline —
  `compileHsToMstg` (`GHC 9.14 -> StgToMstg -> MstgLint -> MstgOpt`,
  default 6-pass pipeline, lint and commute verification on) — merges
  every home module with `mergeForLink`, and emits runnable bytes with
  `emitDllBytes` / `emitWasmBytes` / `emitBcBytes`. It owns no lowering;
  it only wires the shared pipeline (disjoint from
  `native-hs/mstg-backend-bridge/` and `native-hs/mstg-ir/MstgOpt.hs`).
  Build: `make canonical-multibackend-build`
  (`PINNED_GHC --make`, `-O1 -Wall -Werror`); guard tests:
  `make canonical-multibackend-check` (13/13 pass, no GHC needed).
- **FACT**: `scripts/run_canonical_multibackend.py` compiles the EXACT
  SAME `.hs` with native `ghc -O2` and with the pipeline compiler,
  executes both with the EXACT SAME argv, asserts byte-identical
  stdout (`INV-TEST-001`), and records `native_ms`/`target_ms` (means
  of the `--metrics-out` sidecar `wall_ns` samples) ONLY on identical
  stdout. Any refusal (compiler exit 3 + `CANONICAL_COMPILE_UNSUPPORTED`)
  becomes `unsupported-canonical-gap` with the refusing stage named. The
  runner refuses to write `perf-history.json` or any `*-summary.json`.
- **FACT**: `tests/bench/test_canonical_multibackend.py` (13 tests)
  pins the fail-closed guards: mismatched/missing source hashes raise
  instead of pairing (`INV-TEST-003`); differing stdout never pairs;
  gap cells record no timings; protected outputs are refused.

## 2. Audit: how far does a canonical program get today?

- **FACT**: The suite slice is tier1 (8 programs, 10 variants) + tier2
  (7 programs, 13 variants) = 23 program-variants x 3 targets
  (`clr`, `wasmgc`, `llvm-pb`) = 69 cells. (The "35-cell" dashboard
  grid counts a different backend x mode cut; the canonical program set
  worked here is enumerated in the receipt.)
- **FACT**: Every canonical program links `BenchmarkHarness`, which
  needs `getArgs`, `GHC.Clock.getMonotonicTimeNSec`, `Handle` stdout,
  and `Text.Printf` — i.e. real RTS/FFI surface on every target.
- **FACT**: `compileHsToMstg` succeeds on canonical `fib` + harness:
  2 home modules captured, per-module `MstgLint` clean, default
  `MstgOpt` pipeline clean, commute verification clean.
- **FACT**: GHC designates the program entry with a `:Main`-module
  wrapper. Observed in GHC's own `-ddump-stg-final` for canonical
  `fib`: `Main.main = \void -> Main.main1 void#` (user binding),
  `Main.main11 = \void -> runMainIO Main.main1 void#` (adapter), and
  `:Main.main = \void -> Main.main11 void#` (true entry). The merged
  unit therefore carries two same-named `main` binders BY DESIGN.
- **FACT**: `pruneDeadFromEntry` refused this with
  `prune: ambiguous entry name across modules: main`, blocking every
  multi-module program at link. Fixed (small, general, in
  `native-hs/stg-to-mstg/StgMultiTargetPipeline.hs`, outside the two
  forbidden areas): when several tops share the entry occurrence name,
  the single `:Main`-module candidate wins; anything else still fails
  closed. This matches GHC's entry designation, the in-tree `:Main`
  entry convention (`plan-model`, `classfile-writer`), and the LLVM
  backend's `runMainIO1` action-shape support.
- **FACT**: Past prune, linking canonical `fib` stops at
  `link: top-level name collision after pruning: $lgo3`. Both binders
  are GHC-distinct loop workers inside `BenchmarkHarness` (different
  uniques; one takes a lifted arg, the other an `Int`), both survive
  `MstgOpt`, both are entry-reachable. Backends key symbols by bare
  binder name (e.g. WasmGC `FunDef (miName ident)`), so this is a
  genuine link blocker, not a spurious check.
- **INFERENCE**: Renaming colliding tops at link (alpha-rename + total
  reference rewrite) is NOT a small fix, and it would unlock zero
  paired cells: behind it every backend still refuses the harness RTS
  surface (clock/argv/Handle IO via foreign calls — refused by all
  three emitters). The honest record is therefore
  `unsupported-canonical-gap` at the link stage for harness programs,
  with the stage named per cell. No mini-kernel was substituted anywhere.

## 3. Toolchain pins used on darwin-3 (FACT, observed)

- `PINNED_GHC`: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  (`The Glorious Glasgow Haskell Compilation System, version 9.14`).
- `DOTNET`: `/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet`
  (`10.0.302`). NOTE: the work order spells these hashes with one
  character missing (`...5xkh8ylrw3...` / `...47jhqsb43...`); the paths
  above are the store paths that actually exist on darwin-3.
- `WASMTIME`: `/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3/bin/wasmtime`
  (`wasmtime 47.0.3`).
- `LLVM_21`: `/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin`
  (`clang` etc. present).

## 4. Campaign receipt

- **FACT**: Full campaign on darwin-3 (background run, per-command
  timeout 600 s): 23 program-variants (tier1 + tier2 `Main.hs`, exact
  canonical sources incl. `BenchmarkHarness`) x 3 targets
  (`clr`, `wasmgc`, `llvm-pb`) = **69 cells**, argv
  `--warmup=1 --iterations=3 --seed=1` + benchmark parameters, IDENTICAL
  for both sides of every cell. Result: **0 paired, 69
  `unsupported-canonical-gap`**. Receipt:
  `docs/reports/canonical-multibackend-receipt.json`.
- **FACT**: All 69 gaps refuse at the SAME stage: `link`
  (`top-level name collision after pruning`), `$lgo3` x 66 and `$lgo1`
  x 3 (`thunk-sieve:default` on all three targets — its harness loop
  optimizes to a different surviving worker name). Uniform across
  `clr`, `wasmgc`, `llvm-pb`: no cell on any target reached emit or
  execute.
- **FACT**: The native side succeeded on all 69 cells (native `ghc -O2`
  compile of the exact same `.hs` + hash recorded): the canonical
  sources are valid programs; zero native failures, zero timeouts, zero
  stdout mismatches (no target binary ever executed, so no ratio was
  recorded anywhere — `INV-TEST-003` held by construction and by the
  `check_source_pairing` fail-closed guard).
- **FACT**: Pilot (tier1 x `clr`, 10 cells) showed the same uniform
  link-stage gap before the full run; a per-cell `workdir` is recorded
  in every receipt cell for forensics (kept under darwin-3 `$TMPDIR`,
  e.g. `/var/folders/.../T/canonical-multibackend-lwjb7j4s/...`).
- **INFERENCE**: The `:Main` entry fix (§2) moved every cell from a
  spurious prune refusal to the true blocker. The remaining blocker —
  same-named GHC-distinct loop workers colliding under bare-name symbol
  tables — plus the harness RTS surface behind it (clock/argv/Handle
  IO, refused by all three emitters) means no canonical harness program
  pairs today. Closing that needs either link-time alpha-rename (not a
  small fix; touches reference rewriting) or backend RTS support —
  both beyond this slice. No ratio in this report pairs a target timing
  with a canonical native timing.

## 5. Slice 2: module-qualified worker disambiguation (WO-P2-TRUE-TRACK-F-SLICE2)

Date: 2026-11-25. Campaign host: `aarch64-darwin-3` (receipt `host`
field; reached via `scripts/remote_ssh.sh`). Compiler binary built in
this worktree with `make canonical-multibackend-build` (`PINNED_GHC
--make`, `-O1 -Wall -Werror`) and shipped to darwin-3 with the runner
plus `benchmarks/`; both machines are `aarch64-darwin` on the same
pinned nix closure.

- **FACT**: `disambiguateTopBinders` (new, in
  `native-hs/canonical-multibackend/CanonicalMultibackendCompile.hs`,
  the only production file touched) renames every top-level value
  binder that does not carry the link entry's occurrence name,
  qualifying it by (unit, module, namespace, ordinal) as
  `<name>__<ns>[_p<parent>]_<unit>_<module>_u<ord>` (non-symbol chars
  mapped to `_`; ordinal-less external identities get a deterministic
  per-group index; a final deterministic pass appends `__cN` if two
  distinct identities ever spell the same name). Entry-named binders
  (`main`: GHC's `:Main.main` wrapper plus the user's `Main.main`)
  keep their bare name so `pruneDeadFromEntry` still resolves the
  entry by name. References are rewritten by EXACT `MstgIdent` match
  over the whole link unit (binders, bodies, closure free-variable
  rows, externals — so home-resolving externals still match their
  renamed binders at merge — constructor/tycon rows); module-local
  binders (no unit/module) and RTS/prim externals (never map keys) pass
  through unchanged. Unmapped identities stay as-is (fail closed).
  Same inputs always produce same outputs. The pass runs on the
  post-`MstgOpt` modules immediately before `mergeForLink`; the
  `CANONICAL_COMPILE_OK` line gained a `renamed=` forensic count.
- **FACT**: `fib` x `clr` smoke test (local and darwin-3, same binary):
  before, `stage=link ... top-level name collision after pruning:
  $lgo3`; after, `stage=emit-target ... unbound variable:
  ghc-internal.GHC.Internal.Types.[] [in data case wild1
  alts=["data:[]","data::"]]`. Entry resolution still works (link and
  prune complete); the refusal moved exactly one stage down.
- **FACT**: Full campaign on darwin-3 (same 69 cells as slice 1 —
  verified identical cell keys, identical `source_sha256` per cell,
  identical harness hash, identical argv `--warmup=1 --iterations=3
  --seed=1` + benchmark parameters; native side is the exact same
  canonical `ghc -O2` binary per `INV-TEST-001..003`): **69 cells, 0
  paired, 69 `unsupported-canonical-gap`**, `≈2 min` wall after the
  smoke test warmed the store/FS cache. Receipt:
  `docs/reports/canonical-multibackend-receipt.json`.
- **FACT**: Zero cells mention `top-level name collision` anywhere.
  All 69 gaps refuse at `stage=emit-target`, uniform per target (one
  distinct note each, 23 cells each):
  - `clr`: `unbound variable: ghc-internal.GHC.Internal.Types.[]
    [in data case wild1 alts=["data:[]","data::"]]`
  - `wasmgc`: `refuse-wasmgc: unsupported representation spelling:
    lifted`
  - `llvm-pb`: `MstgToLlvmBitcode: unknown callee (external calls
    unsupported): ... GHC.Internal.CString.unpackCString#`
  (all three name harness RTS/ADT surface: the list ADT, lifted
  values, and a CString primop external).
- **FACT**: Toolchain pins observed on darwin-3 (receipt `toolchain`
  + store paths that exist there):
  - `ghc`: `...-ghc-jvm-native-oracle-9.14/bin/ghc` (version 9.14)
  - `dotnet`: `10.0.302`
    (`/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet`)
  - `wasmtime`: `wasmtime 47.0.3`
  - `clang`: `clang version 21.1.8` (clang-wrapper
    `/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang`;
    the slice-1 report's dotnet/clang store paths do not exist on
    darwin-3 — the hashes above are the ones that do).
- **FACT**: Guard suite `make canonical-multibackend-check` is 17/17
  green (13 slice-1 + 4 new `ModuleQualifiedDisambiguationTests` in
  `tests/bench/test_canonical_multibackend.py` reading the committed
  receipt: zero link-collision notes, every gap names an honest stage
  with no timings recorded, receipt counts match cells, every paired
  cell — none today — pairs identical source hashes with both
  timings).
- **INFERENCE**: The link-unit worker collision class is closed: no
  `$lgo1`/`$lgo3`/`go` binder collides on any cell on any target. The
  remaining 69 gaps are backend RTS-surface refusals on the harness
  program (uniform per target, as predicted in §2), not pairing
  failures — no target binary executed, so no ratio was recorded
  anywhere (`INV-TEST-003` held by construction and by the
  `check_source_pairing` guard). Pairing canonical harness programs
  needs backend support for that surface (list ADT scrutiny, lifted
  values, CString/Handle/clock/argv externals), which is beyond this
  slice.
