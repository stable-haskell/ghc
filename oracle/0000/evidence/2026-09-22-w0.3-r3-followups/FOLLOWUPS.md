<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.3-r3 named follow-up work packages

Recorded so open items from the r2 independent review are not silently
dropped. STATUS under `jvm-ghc-gates/coord` is governor-owned; this file
is the branch-local catalog.

| Review ID | Named WP | Scope |
|---|---|---|
| B3-7 | `W0.3b-module-manifests` | Per-module MANIFEST (already recorded) |
| B3-9 / B3R-12 | `W0.3c-coreutils-timeout` | Add `coreutils` to the Nix devShell; assert `timeout` in `scripts/doctor.py` |
| B3-10 / B3R-10 | `W0.3d-nix-module-timeout` | Wall-clock + process-group supervision for `jvm_module_install_nix.py` |
| B3-11 / B3R-11 | `W0.3e-frontend-module-gate` | `frontend-test` must depend on `frontend-build` and run a real smoke (not only `test -x`); residual after B3R-4 closed `compiler-test` |
| **B3-12** | **`W0.3f-heavy-gate-lease`** | Machine-wide heavy-gate lease (DROPPED from r2 with no WP — must not stay unnamed) |
| B3-13 / B3R-13 | `W0.3g-build-root-sweep` | Shared `scripts/build_root.py`; migrate hardcoded `.build` sites |
| B3R-5 | `W0.3h-jstg-reader-make-jvm` | Landed partially in r3 (`$(MAKE) jvm` in `jstg-reader-check`); confirm with W0.9 once present |
| B3R-7 | `W0.3i-atomic-module-publish` | Link-swap publish so module roots never disappear mid-replace |

B3-14 (bootstrap overwrite without asking) is closed by B3R-9 on this tip.
