# SUMMARY — Unique-flag fix surface residual classification

Evidence: `/Users/angerman/Projects/zw3rk/jvm-ghc/oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface`
GHC: 9.8.4 (`fddf91s2…-ghc-9.8.4`)
Program: Hub + M1..M20, `-O0 --make`, fixed `-dinitial-unique=0 -dunique-increment=1`

## Capture

Prior run3 objects were cleaned from `/tmp/ghc-unique-repro.uH1zVa`. Recaptured DIFFER on attempt 3; saved under `runs/nondet-pair/{a,b}/` (all `.o`).

- Hub.o a: `eca801edea8bfb7be7b31d8d4fd10a3432cde43efd77aaa4556416d73f0420a9`
- Hub.o b: `63535b16345bbe85d1d2fafda6a8c20fb39646386798afbf4f19aa0fcbd16fd8`

## Concurrency

| Mode | Result |
|------|--------|
| `-j1` twice, fixed Unique | **EQUAL** (`34f4…9f77`) |
| `-j8` until DIFFER (cap 15) | **DIFFER at attempt 2** |

Concurrency effect: residual nondet is **parallel-only** on this surface.

## Classification verdict

**Both class A and class B appear under one fixed Unique config.** Class C (code/text payload) was **not** observed.

### (A) Local label spelling / strtab-only — all 20 leaf `Mi.o`

- `__TEXT,__text` and `__DATA,__data` payloads byte-identical
- `nm -ap` local `_L*` name sets disjoint (Unique spelling)
- Occasional size change (e.g. M15 2176 vs 2184) from longer Unique encodings in symtab/strtab

### (B) Stable DATA reloc swap of externals — `Hub.o`

- Section payloads identical; local `_L*` names identical
- Exactly **2** raw file bytes differ
- `otool -rv`: DATA relocs at `0x50`/`0x58` swap `_M2_v2_closure` ↔ `_base_GHCziNum_zdfNumInt_closure`

### (C) Other/code

Not observed (earlier otool TEXT/DATA “DIFFER” was path-header noise).

## GHC Unique flag semantics (9.8.4)

From `docs/users_guide/debugging.rst`:

> `-dinitial-unique=⟨s⟩` — Start `UniqSupply` allocation from ⟨s⟩.
> `-dunique-increment=⟨i⟩` — Set the increment for the generated `Unique`'s to ⟨i⟩.
> Useful … to test if the generated files depend on the order of `Unique`'s.
> `-dinitial-unique=0 -dunique-increment=1` — current sequential `UniqSupply`.

From `compiler/GHC/Types/Unique.hs` **Note [Unique Determinism]**:

> The order of allocated `Uniques` is not stable across rebuilds. … When you add parallelism this makes `Uniques` hopelessly random. As such, to get deterministic builds, the order of the allocated `Uniques` should not affect the final result.

**Note [Unique Determinism and code generation]**:

> … weaker than bit-for-bit identical binaries … we don't care about nondeterminism that happens after the interface files are created, in particular we don't care about register allocation and code generation.

From `Unique/Supply.hs` **Note [How the unique supply works]**:

> When you poke on one of the thunks, it does a foreign call to get a fresh Word64 from a thread-safe counter…

`Session.hs` wires the flags to `DynFlags.{initialUnique,uniqueIncrement}`.

## Can wrapper Unique flags close both residual classes?

**No.** Fixing `-dinitial-unique` / `-dunique-increment` does **not** close A or B under `-j8`. The flags only set supply start/step; parallel `--make` still races Unique allocation (A) and external reloc operand order in Hub (B). Closing both on this surface requires serialization (`-j1`) or a true object-determinism / ordered-emission fix — not a Unique wrapper alone.

## Candidate surfaces → named minimal change

See `candidate-surfaces.json` / `conclusion.json`:

| ID | Status |
|----|--------|
| C1 Unique-flag inject | **REJECTED** (proven insufficient) |
| C2 `-fobject-determinism` on 9.8.4 | **IMPOSSIBLE** |
| C3 bootstrap coerce `-j1` at `nix/optp_out_stable.py::ghc_argv_after_transform` | **NAMED_MINIMAL_CANDIDATE** |
| C4 Ord patch / C5 backport | rejected as non-wrapper |

Unique-flag wrapper surface: **none**. Broader wrapper-only surface: **C3** (Hub-proven; stage1 transfer = inference). `implementation_permitted=false` until fresh review.

Artifacts: `runs/nondet-pair/`, `runs/nondet-pair/analysis/`, `residual-classification.json`, `repro-results.json`, `candidate-surfaces.json`, `conclusion.json`.
