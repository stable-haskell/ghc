# Goal 0002 completion record — GHC-to-JSTG adapter

**Status: COMPLETE.** All ten acceptance criteria are satisfied. AC10 was
marked on the thirteenth independent review's verdict at `63dd6c82`
(`5336d6a4`).

## The criteria, and what each rests on

| AC | State | Rests on |
|---|---|---|
| 1 | DEMONSTRATED | sentinel compare, witness BOUND in both phases, binder counts equal |
| 2 | DEMONSTRATED (thin) | allowlist over Haskell sources; `backend/` holds one placeholder |
| 3 | DEMONSTRATED (thin) | Cmm scan, `scanned=7`; six emit files are 20-21 bytes |
| 4 | DEMONSTRATED | 3 builds at 3 distinct paths, one hash `9917dd52`, control moves it |
| 5 | DEMONSTRATED | 15 exports, 3 refs, duplicate top-level binder is a COLLISION |
| 6 | DEMONSTRATED | six ACCEPT, C7Reject REFUSE with source line, form and reason |
| 7 | DEMONSTRATED | disabled compile emits 0 bytes and no adapter header, with products |
| 8 | DEMONSTRATED | Core, typechecker AND frontend plugin rewrites visible in exported STG |
| 9 | DEMONSTRATED (patch only) | 7 added lines, 0 removed, 3 `compiler/GHC/Driver/` files |
| 10 | SATISFIED | thirteen reviews; rounds 11, 12, 13 each no CRITICAL, no HIGH |

Reproduce: `python3 patches/ghc/rerun_criteria.py` (15 arms),
`patches/ghc/adapter/ac4_rerun.py`, `patches/ghc/ac8_rerun.py`,
`patches/ghc/ac8_plugin_rerun.py`, `patches/ghc/ac8_more_plugins_rerun.py`.
76 unit tests across five suites. `make ready` green.

## What is NOT closed, and is not an acceptance criterion

  * **`int2Addr#` / `addr2Int#` are UNRESOLVED.** Both lower to `opNop` with
    `code_size = 0` — identical to the four width conversions that ARE
    allow-able — so the lowering argument provably cannot separate them. Only
    the result type can, and `Addr#` is the type `unpackClosure#` uses for an
    info-table pointer. Whether a JVM backend could turn such an `Addr#` into a
    closure reference is an architectural decision for the operator. Fail-closed
    meanwhile: such a module REFUSES.
  * **Corpus coverage.** One unboxed-sum shape. A width-only module is
    addable, and the `identity.CORPUS_MOD` block recorded here (review 3, R8)
    was REMOVED in `d17c4446`, with propagation tests in `07db1987`. This
    record was written before that landed and was true when written;
    corrected by the 2026-09-06 periodic review, finding M2.
  * **AC9's scope.** The overlay was built WITHOUT the E4 wrapper, so its tool
    paths are not normalised and it is not byte-comparable with the pinned
    oracle. AC9 speaks about the PATCH. Nothing here claims reproducibility of
    the built compiler. See `../2026-09-06-overlay-blocker/UNRESOLVED.md`.
  * **AC2 and AC3 are thin**, and say so in their rows.

## What thirteen reviews cost, and why the number is the point

Rounds 1-10 each found a defect inside the previous round's repair. Six of
those were in one predicate, `_in_type_position`. Rounds 11, 12 and 13 each
returned no CRITICAL and no HIGH.

**Four were false claims by the supervisor, not code defects:**

  1. **AC8 marked DEMONSTRATED on a measurement of AC1** — the hook firing
     post-unarise is AC1's property, credited to a criterion about plugins.
  2. **F1 recorded closed against part of its content** — review 1 named
     `ccall stg_unpackClosurezh` explicitly and the repair did not cover it.
  3. **A frontend verdict of UNRESOLVED-BY-CONSTRUCTION accepted because it was
     convenient** — the fixture never called `GHC.load`, so the absence of STG
     was its own choice, and the arm asserted the absence of output it had
     declined to generate.
  4. **Three no-op repairs shipped as done** — the `DUMP_HEADERS` anchor, the
     `BINDER_SIG`/`SIG_PREFIX` interaction, and the `lstrip` fix, each asserted
     in a commit message while the edit never applied. The third was asserted in
     three places at once.

The countermeasure adopted, and now habit: grep every edit back out of the tree
after making it, and grep for the CLASS rather than re-reading the instance. The
periodic whole-tree review named that process gap — repairs closed against the
instance — and it recurred six times, twice AFTER it was named.

**One genuinely reassuring negative:** FAIL-OPEN — a real application hidden
inside a signature region and silently ACCEPTED — was attacked with real
compiler output by rounds 7, 8, 9, 10 and 11, and none produced a case. Round 10
swept 222 tokens across 7 corpus dumps, 8 fixtures and 12 scratch dumps: all 12
application-shaped suppressions were genuine type mentions. Every defect found
in thirteen rounds was fail-CLOSED.

## Artifacts

Thirteen review records under `../2026-09-06-ac10-review*/`, a periodic
whole-tree review under `../2026-09-06-periodic-review/`, the phase-mismatch and
corpus-shapes findings, the overlay blocker, and `../2026-09-06-overlay-built/`.
