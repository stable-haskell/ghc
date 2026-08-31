# 020000Z — Bootstrap Unique fix-surface study (DESIGN-ONLY)

Bound parent: `15cf1a4`. No production behavior edit. No heavy build / Rule-14 retry.

## Question

Does one wrapper-level deterministic-Unique configuration on bootstrap GHC 9.8.4 close **both**:

1. local label spelling (NoRegs-like / class A), and
2. stable external SRT/reloc ordering (Message-like / class B)?

## Answer

**No** for Unique flags. `-dinitial-unique` / `-dunique-increment` are supported and affect objects (diverge proof), but under fixed flags `--make -j8` still produces **both** residual classes. `-fobject-determinism` is **rejected** by 9.8.4.

Concurrency/order **does** affect both: `-j1` twice is EQUAL; `-j8` differs with A+B.

## Named minimal repository change (candidate)

| Field | Value |
|-------|--------|
| ID | `C3_bootstrap_force_j1` |
| Location | `nix/optp_out_stable.py::ghc_argv_after_transform` |
| Predicate | `inject_object_determinism == False` (bootstrap `--no-object-determinism`) |
| Behavior | Coerce GHC parallelism to `-j1` |
| Not | Unique-flag injection |

Unique-flag wrapper surface: **does not exist** (proven insufficient).  
Broader wrapper-only surface: **named** as C3 (Hub-proven; stage1 transfer = inference).

## Artifacts

- `repro-results.json` — flag support, diverge, five-repeat nondet under fixed Unique
- `residual-classification.json` / `SUMMARY.md` — A+B under one fixed Unique `-j8` pair
- `runs/nondet-pair/` — captured DIFFER objects
- `candidate-surfaces.json` — C1–C5 comparison
- `conclusion.json` — design conclusion (`implementation_permitted=false` until fresh review)

## Guardrails

No Option A / T1b / L1 / AC6 / ADR edits. No push. No nix behavior change in this evidence slice.
