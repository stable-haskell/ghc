<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.3-r3 named follow-up work packages

Recorded so open items from the r2 independent review and the Wave 0 batch
gate stopgap are not silently dropped. STATUS under `jvm-ghc-gates/coord` is
governor-owned; this file is the tracked ledger (WAVE0-CLOSE SG-5;
`NOTE-2026-09-23-dca6cc78-c2ecf430.md`).

## Index

| Review ID | Named WP | Owner | Scope |
|---|---|---|---|
| B3-7 | `W0.3b-module-manifests` | W0.3 | Per-module MANIFEST (already recorded) |
| B3-9 / B3R-12 | `W0.3c-coreutils-timeout` | W0.3 | Add `coreutils` to the Nix devShell; assert `timeout` in `scripts/doctor.py` |
| B3-10 / B3R-10 | `W0.3d-nix-module-timeout` | W0.3 | Wall-clock + process-group supervision for `jvm_module_install_nix.py` |
| B3-11 / B3R-11 | `W0.3e-frontend-module-gate` | W0.3 | `frontend-test` must depend on `frontend-build` and run a real smoke (not only `test -x`); residual after B3R-4 closed `compiler-test` |
| **B3-12** | **`W0.3f-heavy-gate-lease`** | W0.3 / governor | Machine-wide heavy-gate lease (DROPPED from r2 with no WP — must not stay unnamed) |
| B3-13 / B3R-13 | `W0.3g-build-root-sweep` | W0.3 | Shared `scripts/build_root.py`; migrate hardcoded `.build` sites |
| B3R-5 | `W0.3h-jstg-reader-make-jvm` | W0.3 / W0.9 | Landed partially in r3 (`$(MAKE) jvm` in `jstg-reader-check`); confirm with W0.9 once present |
| B3R-7 | `W0.3i-atomic-module-publish` | W0.3 | Link-swap publish so module roots never disappear mid-replace |
| GATE-STOPGAP / SG-1 | **`W0.3j-nix-jvm-module-pin`** | W0.3 | Retire LOUD Nix→fast stopgap — full text below |
| GATE-STOPGAP / SG-5 | **`W0.3k-forensics-prune`** | W0.3 / operator | Reviewed `.cache/forensics` prune — full text below |
| GATE-STOPGAP / SG-5 | **`W0.3l-check-out-stimulus-roots`** | W0.3 / governor | Keep `CHECK_OUT` (`3fmn626j`) and d9c stimulus `.drv` (`gskyp8xb…`) realised and rooted under `.gcroots/`; assert in `make doctor`. |
| W0.10-94581a27 N10-2 | **`W0.10b-sample-manifest-fields`** | W0.10 | **CLOSED** — schema_version=2 host/jvm/provenance fields |
| W0.8-e3a33719 | **`W0.8b-whole-corpus-byte-identity`** | W0.8 | Whole-corpus byte identity gate |
| W0.7-3705a62a F7D-1 | **`W1.2-F7D-1-scheduler-wake-ready`** | W1.2 | Production wake writes READY (first W1.2 obligation) |
| W0.7-3705a62a F7D-2 | **`W1.6-F7D-2-mask1-deferred-delivery`** | W1.6 | Mask-1 deferred LOST delivery vs GHC interruptibility |
| W0.8-e3a33719 A8T-2 | **`W1.10-A8T-2-primop-spec-guard`** | W1.10 | `Primops.spec` throw inside `case "primop"`; size-limit pre-check |
| W1.1-8f887eeb H1-11 | **`W0.3m-check-rts-conc-ledger`** | W0.3 / governor | Record coordinator Makefile `check-rts-conc` / `rts-wait-litmus` leaf when W1.1-r2 lands it (unrecorded on DNI tip) |
| W1.1-8f887eeb H1-12 | **`W1.1-H1-12-model-protect`** | governor | **CLOSED** this commit — `oracle/0010/model/` in `PROTECTED_PREFIXES` + FILE-OWNERSHIP + digest/mixed-commit guard |
| W1.1-8f887eeb H1-13 | **`W0.3n-min-unittest-count`** | W0.3 | W0.3 leaves must assert a minimum test count (`unittest discover` on empty dir exits green) |

B3-14 (bootstrap overwrite without asking) is closed by B3R-9 on the r3 tip.

## Loud-failure guard (NOTE dca6cc78 / c2ecf430)

Unmocked test reachable from `d9c-attribution-probe-check` / `check` that
FAILS when the pinned stimulus `.drv` is unrealised:

`tests.provenance.test_d9c_attribution_probe_stimulus_recipe.D9cAttributionProbeStimulusRecipeTests.test_pinned_stimulus_drv_present_in_local_store`

Root: `.gcroots/d9c-attribution-probe-stimulus` via `make d9c-stimulus-gcroot`.

## Folded: W0.3j — retire LOUD Nix→fast stopgap (option c)

Scheduled: 2026-09-22T13:35:00Z  
Authority: `coord/verdicts/GATE-STOPGAP-903c26e4.md` item 4.  
Folded from coordinator-side `coord/W0.3-FOLLOWUP-nix-jvm-module-pin.md`.

Stopgap on master: `scripts/jvm_module_install_nix.py` uses
`nix build --offline --max-jobs 0`, then LOUD banner +
`BUILD_ROOT/W0.3-NIX-OFFLINE-FALLBACK-*.txt` + `jvm_module_build_fast.py`.

**Required before Wave 1 RTS slices ship:** pin nixpkgs to a revision
whose `temurin-bin-25` / Darwin stdenv closure is realised on this host,
**or** make the JVM module derivation use the dev-shell JDK, with its own
delta review. Gate path must be the Nix path per the wave plan.

Visible gate: `nix-gate-path-check` fails while any fallback marker exists.

## Folded: W0.3k — reviewed pruning of `.cache/forensics` (~66 GB)

Scheduled: 2026-09-22T13:35:00Z  
Authority: `coord/verdicts/GATE-STOPGAP-903c26e4.md` item 3.  
Folded from coordinator-side `coord/W0.3-FOLLOWUP-forensics-prune.md`.  
**Do not execute the prune in a gate slice.** Operator-visible schedule only.

### Why

Volume sat at **94%** during W0.3-R2. Unrooted store paths (including
wire-19 CHECK_OUT) were collected. `.cache/forensics` is **66 GB** and is
the dominant local disk consumer next to the Nix store.

### Inventory (2026-09-22, `du -sh`)

| Size | Path | Notes |
|---|---|---|
| 6.6G | `rev49-104500Z` | GATE_INPUTS / bootstrap |
| 6.4G | `v6z9j82r…` oracle copy | |
| 6.4G | `rev47-170000Z` | |
| 6.4G | `c06nhi03…` oracle copy | |
| 6.3G | `wire-19` | **KEEP** — source of CHECK_OUT reimport |
| 6.3G | `rxsnqlz7…` / `9zx9g6p3…` | worktree-bootstrap GATE_INPUTS |
| 3–4G | `rev42`–`rev46` first-realization trees | incomplete outs |
| <1G | misc / empty rev49 dirs | |

`scripts/worktree_bootstrap.py` still lists `9zx9g6p3…` and
`rev49-104500Z/0jjr0d6j…` as GATE_INPUTS — any prune must keep what
bootstrap and live provenance tests require, or update those pins first.

### Proposed review steps (separate WP / delta review)

1. Enumerate `.gcroots/` + `/nix/var/nix/gcroots/auto` targets under
   `.cache` (`make protect-gcroots`).
2. Cross-check every `tests/provenance/**` and `oracle/0001/evidence/**`
   path that reads `.cache/forensics/…`.
3. Classify each forensics dir: **rooted / test-required / evidence-only /
   disposable**.
4. Operator approval before delete; prefer APFS clone of keep-set to a
   cold archive if uncertain.
5. After prune: re-`df`, confirm wire-19 forensics retained until a
   `nix-store --export` of the CA check out exists.

### Non-goals

- Not a silent `rm -rf .cache/forensics`.
- Not part of the Wave 0 gate close criteria beyond scheduling.

Coordinator-side copies may remain under `jvm-ghc-gates/coord/W0.3-FOLLOWUP-*.md`
for operator visibility; **this ledger is authoritative**.
