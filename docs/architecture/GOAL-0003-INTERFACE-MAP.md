# Goal 0003 interface, path and ownership map

Required by the goal's pre-execution reconciliation gate, step 5: *"Fill in and
commit an interface/path/ownership map for existing relevant code before broad
changes."* Written before any Goal 0003 implementation.

## What already exists, and what Goal 0003 must not disturb

Goal 0002 built an adapter that exports post-unarise STG through a compiler
hook and classifies it. Goal 0003 turns that output into a specified contract.
The existing pieces and their standing:

| Path | Role | Ownership under 0003 |
|---|---|---|
| `patches/ghc/0001-adapter-export-hook.patch` | the GHC hook, 7 added lines, 3 Driver files | FROZEN — 0003 adds no compiler change |
| `patches/ghc/adapter/refuse.py` | STG form classifier, DENY/ALLOW sets | INPUT — validator reads its verdicts; not a validator |
| `patches/ghc/adapter/bundle.py` | canonical bundle, membership before hash | PRECEDENT — 0003's canonical encoding supersedes it |
| `patches/ghc/identity/identity.py` | `module.occ` symbol scheme, collision detection | INPUT — the symbol layer 0003 must specify |
| `patches/ghc/identity/boundary.py` | GHC-internal import allowlist | UNCHANGED — enforces the no-GHC-internals rule |
| `patches/ghc/sentinel/observe.py` | phase comparison, `stg_body`, witness | SHARED — 0003 reuses the banner/fail-closed discipline |
| `patches/ghc/corpus/observed/*-stg.txt` | 7 post-unarise dumps | **FIXTURE, read-only** |
| `patches/ghc/corpus/observed/*-stg-initial.txt` | 7 pre-unarise dumps | **FIXTURE, read-only** — AC8's two-phase comparison |
| `oracle/0002/corpus/*.hs` | the 7 corpus sources | **FIXTURE, read-only** |
| `patches/ghc/rerun_criteria.py` | 15-arm criteria harness | EXTEND, do not rewrite |

**Protected surface, from the goal:** JSTG major/minor semantics and canonical
projection are governor-owned. Adapter fixtures are inputs; a validator writer
may not edit a fixture to make a validator pass. Trace and safe-point
categories follow the Goal 0001 ADRs.

## The delegation rule this goal states, and what it means here

> The governor must add exact path allow/deny lists to every delegated task.

Every Goal 0003 delegation carries an explicit allow list. The default deny
set, from experience in Goal 0002:

  * `nix/` — holds the determinism harness the Goal 0001 oracle rests on. A
    delegate editing it could invalidate six PASS-WITH-BOUND verdicts.
  * `oracle/` — fixtures and evidence. Read-only to delegates.
  * `goals/`, `docs/adr/`, `state/` — coordinator-owned.
  * `patches/ghc/corpus/observed/`, `patches/ghc/sentinel/observed/` — pinned
    artifacts. Regenerating them is a governor action with a byte-identity
    check.

## Operational hazards carried forward from Goal 0002

These cost real time and are recorded so 0003 does not rediscover them:

  1. **Corpus Make targets rewrite committed files** unless `OUT`, `BUILD` AND
     `EMIT` are all redirected. Redirecting `OUT` alone is insufficient — that
     was believed and was wrong.
  2. **`make hashes` then `make ready`, and do not touch the tree during the
     run.** Four gate failures came from stale manifests and two more from
     commits landing mid-run.
  3. **A task notification's exit code is not the gate's.** Capture the exit
     immediately after the command; the notification reflects the wrapper's
     last command and misreported five times.
  4. **Re-run a delegate's green gate in the main checkout.** A delegate suite
     passed 34 tests in its worktree and errored in main on a missing fixture.
  5. **Grep every edit back out of the tree.** Three repairs were shipped as
     done while the edit never applied.
  6. **Grep for the CLASS, not the instance.** Six times a repair was applied
     to one of several identical sites, twice after that gap was named.

## Open inputs Goal 0003 inherits

  * `int2Addr#`/`addr2Int#` UNRESOLVED — an architectural decision, not a bug.
    JSTG v1 must either specify their treatment or record them as out of scope.
  * The corpus exercises one unboxed-sum shape, so the allowlist is
    under-exercised. The `identity.CORPUS_MOD` blocker is GONE — generalised
    in `d17c4446`, with propagation tests in `07db1987`. Adding a module is
    now a scope decision, not a technical block. (Stale claim corrected by the
    2026-09-06 periodic review, finding M2.)
  * The overlay was built without the E4 wrapper, so no determinism claim
    attaches to the built compiler — only to the patch.
