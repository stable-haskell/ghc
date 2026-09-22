<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.3-r3 named follow-up work packages

Recorded so open items from the r2 independent review and the Wave 0 batch
gate stopgap are not silently dropped. STATUS under `jvm-ghc-gates/coord` is
governor-owned; this file is the tracked ledger (WAVE0-CLOSE SG-5).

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
| GATE-STOPGAP / SG-1 | **`W0.3j-nix-jvm-module-pin`** | W0.3 | Pin nixpkgs to a realised temurin-bin-25 / Darwin stdenv closure **or** share the dev-shell JDK so `nix build --offline` is the gate path; retire LOUD `*-fast` stopgap and clear `BUILD_ROOT/W0.3-NIX-OFFLINE-FALLBACK-*.txt`. Delta review required before Wave 1 RTS slices treat the Nix path as green. Authority: `coord/W0.3-FOLLOWUP-nix-jvm-module-pin.md`, `GATE-STOPGAP-903c26e4.md` item 4. |
| GATE-STOPGAP / SG-5 | **`W0.3k-forensics-prune`** | W0.3 / operator | Reviewed pruning of `.cache/forensics` (~66 GB): enumerate `.gcroots` + provenance readers; classify rooted / test-required / disposable; operator approval before delete. Authority: `coord/W0.3-FOLLOWUP-forensics-prune.md`. |
| GATE-STOPGAP / SG-5 | **`W0.3l-check-out-stimulus-roots`** | W0.3 / governor | Keep `CHECK_OUT` (wire-19 CA reimport `3fmn626j`) and d9c stimulus `.drv` (`gskyp8xb…`) realised and rooted under `.gcroots/` (`cache-native-ghc-wire-19-check`, `d9c-attribution-probe-stimulus`); assert in `make doctor`. Unmocked guard: `tests.provenance.test_d9c_attribution_probe_stimulus_recipe.D9cAttributionProbeStimulusRecipeTests.test_pinned_stimulus_drv_present_in_local_store`. |
| W0.10-94581a27 N10-2 | **`W0.10b-sample-manifest-fields`** | W0.10 | **CLOSED** on master with schema_version=2 host/jvm/provenance fields (CPU/cores/RAM/OS build, JDK/VM lines, JVM flags, GC/heap/warmup, clock, git tip, program hash). Authority was `coord/W0.10-OBLIGATION-N10-2-manifest-fields.md`. |
| W0.8-e3a33719 | **`W0.8b-whole-corpus-byte-identity`** | W0.8 | Whole-corpus byte identity gate (residual after A8T / PR-3/PR-7 primop path). |
| W0.7-3705a62a F7D-1 | **`W1.2-F7D-1-scheduler-wake-ready`** | W1.2 | Production wake writes READY; scheduler-route park/wake hand-off (first W1.2 obligation). |
| W0.7-3705a62a F7D-2 | **`W1.6-F7D-2-mask1-deferred-delivery`** | W1.6 | Mask-1 deferred LOST delivery vs GHC interruptibility; tests at mask 0/1/2. |
| W0.8-e3a33719 A8T-2 | **`W1.10-A8T-2-primop-spec-guard`** | W1.10 | Move PR-3/PR-7 `Primops.spec` throw inside `case "primop"` so foreign/primcall cannot trip unchecked; size-limit pre-check on the W1.10 path. |

B3-14 (bootstrap overwrite without asking) is closed by B3R-9 on the r3 tip.

Coordinator-side copies of the stopgap schedules remain under
`jvm-ghc-gates/coord/W0.3-FOLLOWUP-*.md` for operator visibility; this ledger
is authoritative for WP id + owner.
