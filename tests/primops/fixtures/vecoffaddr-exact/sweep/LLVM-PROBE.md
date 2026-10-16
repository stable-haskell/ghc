<!-- SPDX-License-Identifier: Apache-2.0 -->
# LLVM repair probe: adopted `-fllvm` route on the OffAddr sweep (RED, new blocker)

Lease: `state/leases/0028-simdllvm.json` (single heavy lease: byte leg
first, then lane; serial; this task). Base `574262ca`, isolated worktree,
no commits, no push. Lineage: sweep-exec `01a1427e` (ROOT 5-climb setup
fixes intaken via read-only copy of `sweep/`; its NCG failure preserved
in `NCG-BLOCKER.md`, NOT repeated).

## Verdict

**RED on both legs at the native-build step, with a NEW exact blocker
that supersedes the NCG panic for these fixtures.** GHC 9.14 refuses the
fixtures in STG→Cmm (`checkVecCompatibility`/`checkAArch64`,
backend-independent) before any backend lowering runs:

```text
[1 of 3] Compiling VecOffAddrByteEntry ( VecOffAddrByteEntry.hs, out/VecOffAddrByteEntry.o )
<no location info>: error:
    sorry! (unimplemented feature or known bug)
  GHC version 9.14:
	256-bit wide SIMD vector instructions are not supported.
```

- Native rows: **byte 0, lane 0** (no binary linked on either leg).
- The lane leg fails byte-identically (stderr sha256 identical, see below).
- No flag-level repair exists inside pinned GHC 9.14 for THESE fixtures
  as written: the refusal fires before the NCG/LLVM split, so neither
  backend can be reached on W256+ shapes. The prior 128-bit 17-row LLVM
  PASS (`tests/primops/llvmtrial/`) is unaffected and now confirmed as
  the width boundary: W128 lowers through LLVM, W256+ is refused by GHC
  itself on AArch64.

## Probe commands (the ONE explicit repair probe, serial)

Haskell sources and oracle requirements UNCHANGED (`inputs.sha256` 10/10
OK before any heavy step; log `00-inputs-sha256.log`).

OUTROOT (integrator-owned): `/tmp/vecsweep-llvm-out`.
Driver logs (full, never tail-only): `/tmp/vecsweep-logs/`.

```sh
SWEEP=tests/primops/fixtures/vecoffaddr-exact/sweep
OUT=/tmp/vecsweep-llvm-out
export VEC_SWEEP_HEAVY=1
/usr/bin/time -l timeout 600 sh $SWEEP/capture-byte.sh $OUT   # leg 1
/usr/bin/time -l timeout 600 sh $SWEEP/capture-lane.sh $OUT   # leg 2
```

Exact per-leg build argv (from the repaired scripts; staging tmp holding
Entry+Main copies; owned mirror symlinks-only under `/tmp`, trap-cleaned):

```sh
ghc --make -O1 -B<mirror>/lib -fllvm \
  -pgmlo /nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/opt \
  -pgmlc /nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llc \
  -pgmlas /nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang \
  -outputdir out -o prog VecOffAddr{Byte,Lane}NativeMain.hs \
  -L/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib
```

under `timeout -k 10 180`, credential-stripped ambient env, foreground-only.

## Bindings (every hash verified before use)

| Binding | Value (sha256 unless noted) |
|---|---|
| Oracle GHC `...-ghc-jvm-native-oracle-9.14/bin/ghc` | `4239868a...4e6cb483` (matches manifest pin) |
| LLVM `...-llvm-21.1.8/bin/opt` | `edf045b1...e697236` (matches 0028-llvmtrial lease) |
| LLVM `...-llvm-21.1.8/bin/llc` | `9832d8bd...14c4842` (matches lease) |
| Clang wrapper `...-clang-wrapper-21.1.8/bin/clang` | `e9df6087...31edba68d` (matches lease) |
| Mirror `settings` (through mirror) | `0c89773c...cea3a` (matches lease) |
| Mirror `llvm-targets` (GHC source) | `a98a271b...5648f8` (matches lease) |
| Mirror `llvm-passes` (GHC source) | `4ce393c8...20ba6fb` (matches lease) |
| libiconv dir `...-libiconv-115.100.1/lib` | exists (dir check) |
| `inputs.sha256` | 10/10 OK |
| `validate.py --with-ghc --with-jstg2` | PREP-DRYRUN green (4/4 `-fno-code` clean; jstg2 schema still environmentally deferred, no jsonschema: structural 4/4 green) |
| `compare.py --selftest` | 7/7 green (via validator) |

(Full 64-hex digits are embedded as literals in `capture-*.sh`; verified
at runtime by the scripts themselves before the build.)

## Per-leg verdicts

### Leg 1 (byte): RED at build

- Build rc=1 in 4.15 s wall (peak RSS 149,635,072 bytes), inside the
  180 s wall. No timeout, nothing killed.
- `native-byte.build.log` (93 bytes,
  `c39b0303...d14e8`): `[1 of 3] Compiling VecOffAddrByteEntry ...`.
- `native-byte.build.err` (155 bytes,
  `8e36021e...8741a6a`): the `sorry! ... 256-bit wide SIMD ...` above.
- Rows: 0. Run step never reached (stopped at first red). Full driver
  log: `/tmp/vecsweep-logs/09-leg-capture-byte.log`.

### Leg 2 (lane): RED at build, byte-identical stderr

- Build rc=1 in 2.49 s wall (peak RSS 144,310,272 bytes), inside the
  180 s wall. No timeout, nothing killed.
- `native-lane.build.log` (93 bytes,
  `3e7f11a3...13b2e9`): `[1 of 3] Compiling VecOffAddrLaneEntry ...`.
- `native-lane.build.err` (155 bytes,
  `8e36021e...8741a6a`): IDENTICAL sha256 to the byte stderr.
- Rows: 0. Run step never reached (stopped at first red). Full driver
  log: `/tmp/vecsweep-logs/10-leg-capture-lane.log`.

### Not run (blocked, recorded exactly)

- Byte-model qualification (`VecOffAddrByteModel.py` + `cmp`): needs
  `native-byte.out` — absent. Queued behind native rows.
- `jvm-byte.sh`: needs `native-byte.out` AND `.build` fast modules —
  both absent; script proven to fail closed rc=1 (missing-module message
  recorded). Queued behind native rows + D3 + a sandbox-capable runner
  (see environmental notes).
- `jvm-lane.sh`: BLOCKED rc=3 (no `VecOffAddrLaneCheck` consumer;
  Main-owned). Unchanged.
- `export-*.sh` (informational): frontend absent (`.build` missing; nix
  daemon unreachable per sweep-exec evidence; rebuilding is NOT a
  prerequisite); both scripts proven to fail closed rc=1 with the exact
  `frontend missing: ...` message. The sweep consumes the retained
  exact-hash JSTG (hashes verified).
- `compare.py` row comparisons: need native+JVM rows — absent.
  `--selftest` green (see bindings).

## Why LLVM also fails (FACT from GHC source, read-only)

`compiler/GHC/StgToCmm/Prim.hs:2598` (`checkVecCompatibility`), called by
all 19 vector-primop translators including `VecIndexOffAddrOp`,
`VecReadOffAddrOp`, `VecWriteOffAddrOp` and the scalar OffAddr variants
(:1005–:1079):

```haskell
checkAArch64 W256 = sorry $ "256-bit wide SIMD vector instructions are not supported."
checkAArch64 W512 = sorry $ "512-bit wide SIMD vector instructions are not supported."
```

`backendSimdValidity` (`GHC/Driver/Backend.hs:558`) is `IsValid` for
BOTH NCG and LLVM, so `vec_err = Nothing` for both and the AArch64 width
check runs identically under either backend. Both fixtures contain W256+
shapes (`Int8X32` is the first wide shape in corpus order on both legs),
so both backends refuse the same way at the same place.

INFERENCE (from the two observations + source, not separately traced):
binds are lowered+codegen'd in order, so NCG dies printing the first
W128 bind (`Invalid Reg W128 13`, `NCG-BLOCKER.md`) before any W256 bind
is translated, while LLVM sails through the W128 binds (128-bit route
proven by llvmtrial) and sorrys on the first W256 bind. Either way, GHC
9.14 on AArch64 cannot compile these fixtures through any backend flag.

## Environmental findings (this runner, exact)

1. Nested `sandbox-exec` is denied: even
   `sandbox-exec -p '(version 1)(allow default)' /bin/echo ok` fails
   `sandbox_apply: Operation not permitted` rc=71. The declared
   `jvm_sandbox.launch(sandbox=True)` path therefore cannot execute
   here. The repaired run steps keep the declared route and fail closed
   with an `ENVIRONMENTAL: ...` diagnostic (proven by smoke;
   `04-sandbox-smoke.log`). No generated program was run unsandboxed.
2. `agent_supervisor.run_supervised` cannot execute here either: its
   `ps`-based descendant accounting fails `Operation not permitted:
   'ps'` (same denial the llvmtrial ledger records). Build steps
   therefore enforce wall via foreground `timeout(1) -k 10` (the
   accepted llvmtrial pattern) with credential-stripped env, observed
   exits, and trap cleanup; the no-output/proc-count/log-cap/
   group-cleanup sub-bounds are documented in-script as unenforceable
   where `ps` is denied. No background jobs; every child reaped with an
   observed status; per-run `/tmp` staging trap-cleaned (verified: only
   `/tmp/vecsweep-llvm-out` + `/tmp/vecsweep-logs` remain).
3. Full jstg2 schema validation still deferred: no `jsonschema` module
   in system python3 or any realized nix python env; nix daemon
   unreachable; must not pip-install. Structural checks 4/4 green.

## Owned files (this worktree, uncommitted)

- `tests/primops/fixtures/vecoffaddr-exact/sweep/capture-byte.sh`
  `deb1f242...9aa18`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/capture-lane.sh`
  `e3966a17...b5ec8c`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/export-byte.sh`
  `f82a8e48...73366b`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/export-lane.sh`
  `2b311ad6...567b83`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/jvm-byte.sh`
  `81dce1a7...e51d4`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/jvm-lane.sh`
  `1e27fea7...5035`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/NCG-BLOCKER.md`
  `acf18477...ac2`
- `tests/primops/fixtures/vecoffaddr-exact/sweep/LLVM-PROBE.md` (this file)

Seed files (`validate.py`, `compare.py`, `inputs.sha256`, both `Entry.hs`
files, all four JSTG docs) byte-identical to intake; emitters,
registration, oracles, and expected outputs untouched (qualification
only). No push, no commits.

## What remains queued (for the integrator)

1. Native rows for these fixtures cannot come from pinned GHC 9.14 on
   AArch64 through any backend flag (StgToCmm W256+ sorry). Next route
   is a coordinator decision: narrowed W128-only fixtures (LLVM route
   proven), scalar-model qualification for wide rows, a newer/different
   GHC with AArch64 wide-vector support, or x86_64 runners (where
   AVX2/AVX512F-gated W256/W512 paths exist in the same function).
2. When rows exist: byte-model qual, `.build` fast modules (D3), JVM
   legs (byte runnable; lane needs the Main-owned `VecOffAddrLaneCheck`
   consumer, D2), `compare.py` row verdicts.
3. Re-run this probe's scripts verbatim where nested `sandbox-exec`
   works to execute the sandboxed run legs; re-run full jstg2 schema
   validation where `jsonschema` is available.
