.DEFAULT_GOAL := help
PYTHON ?= python3
# W0.3: per-worktree build outputs. Never share .build across worktrees.
# Resolve to an absolute path once so exported tool paths survive cwd changes
# in the frontend step (B3-1). `override` so a CLI-relative BUILD_ROOT is
# absolutised too.
BUILD_ROOT ?= .build
override BUILD_ROOT := $(abspath $(BUILD_ROOT))
export BUILD_ROOT
# Bound for the slower local check legs (emit + verify); override on the
# make command line for constrained hosts.
LOCAL_CHECK_TIMEOUT ?= timeout -k 10 300

.PHONY: oracle-gcroot frontend frontend-build frontend-test jvm jvm-fast protect-gcroots \
  rts-build rts-build-fast rts-test compiler-build compiler-build-fast compiler-test \
  compiler-test-build compiler-test-build-fast rts-iface-check rts-xsfill-check rts-mutation-check \
  conformance-mutation-check \
  array-mutation-check \
  rts-wait-litmus check-rts-conc w1.1-r3-evidence jar-hello prepare-demo prepare-demo-stage prepare-demo-tools install-demo-resources install-demo install-demo-java install-demo-native install-native-cli install-native-command supervisor-build native-jar-build native-jar-check-build native-jar-prunecheck-build native-jar-cliprunecheck-build native-word64-cast-check-build native-int64-word64-cast-check-build native-int64-arithmetic-literal-check-build native-int64-chain-check-build native-int64-equalitycase-check-build native-int64-predicate-literal-check-build native-int64-shift-check-build native-int64-shift-literal-check-build native-word64-arithmetic-literal-check-build native-word64-bit-literal-check-build native-word64-equalitycase-check-build native-word64-predicate-literal-check-build native-word64-shift-check-build native-word64-shift-literal-check-build native-int64-ordercase-check-build native-word64-ordercase-check-build native-sized-word-cast-check-build native-sized-int-cast-check-build native-sized-int-negate-check-build native-sized-word-bit-check-build native-sized-int-negate-route-check-build native-sized-word-bit-route-check-build native-int-case-tree-check-build native-word-case-tree-check-build native-int64-case-tree-check-build native-word64-case-tree-check-build native-sized-int-case-tree-check-build native-int-bit-case-tree-check-build native-word-bit-case-tree-check-build native-word64-bit-case-tree-check-build native-sized-word-case-tree-check-build native-sized-word-bit-case-tree-check-build native-sized-word-complement-check-build native-sized-word-shift-check-build native-sized-int-shift-check-build native-int-narrow-check-build native-word-narrow-check-build native-word-chain-check-build native-int8-arithmetic-check-build native-word8-arithmetic-check-build native-int16-32-arithmetic-check-build native-word16-32-arithmetic-check-build native-float-add-check-build native-double-add-check-build native-float-mul-check-build native-double-mul-check-build native-float-div-check-build native-double-div-check-build native-fp-compare-check-build native-fp-compare-emit-check-build native-fp-compare-case-check-build native-fp-compare-case-route-check-build native-int-nontail-call-shape-check-build native-int-nontail-frame-check-build native-int-nontail-codec-check-build native-fp-negate-check-build native-fp-negate-route-check-build native-fp-bitcast-check-build native-fp-bitcast-route-check-build native-fp-abs-check-build native-fp-abs-route-check-build native-fp-subtract-check-build native-fp-subtract-route-check-build native-word-byte-swap-check-build native-word-byte-swap-route-check-build native-word-bit-reverse-check-build native-word-bit-reverse-native-check-build native-word-bit-reverse-native-route-check-build native-word-bit-reverse-wide-check-build native-word-bit-reverse-wide-route-check-build native-word-bit-reverse-route-check-build native-char-predicate-check-build native-char-ord-check-build native-char-chr-check-build native-char-chr-route-check-build native-float-add-literal-check-build native-float-add-literal-route-check-build native-double-add-literal-check-build native-double-add-literal-route-check-build native-float-mul-literal-check-build native-float-mul-literal-route-check-build native-double-mul-literal-check-build native-double-mul-literal-route-check-build native-float-div-literal-check-build native-float-div-literal-route-check-build native-double-div-literal-check-build native-double-div-literal-route-check-build native-word-quot-rem-check-build native-int-quot-rem-check-build native-int-quot-rem-route-check-build native-sized-word-arithmetic-literal-check-build native-char-predicate-literal-check-build native-sized-int-arithmetic-literal-check-build native-boot-validation-check-build native-boot-validator-cli-check-build native-boot-validator-run-check-build native-boot-validator-sandbox-check-build native-boot-validator-policy-check-build native-word-pop-count-check-build native-word-pop-count-route-check-build native-word-ctz-check-build native-word-ctz-route-check-build native-word-clz-check-build native-word-clz-route-check-build native-word-clz8-check-build native-word-clz8-route-check-build native-word8-predicate-check-build native-int8-predicate-check-build native-word16-32-predicate-check-build native-int16-32-predicate-check-build native-int64-arithmetic-check-build native-word64-arithmetic-check-build native-word-ordercase-check-build native-word64-bit-check-build native-int64-predicate-check-build native-word64-predicate-check-build native-int64-negate-check-build native-word64-not-check-build native-resource-digest-batch-check-build native-pipeline-timing-check-build native-canonical-depth-check-build native-prune-stage-java-check-build native-jar-autoplancheck-build native-jar-outcomecheck-build native-jar-localmodulecheck-build native-jar-clioutcomecheck-build native-plan-targetaccept-check-build native-plan-encoder-build native-plan-route-check-build native-plan-auto-check-build native-plan-auto-ast-check-build native-plan-target-lookup-check-build native-full-validation-check-build native-int-arithmetic-check-build native-int-predicate-check-build native-int-chain-check-build native-int-chain-three-check-build native-int-ordercase-check-build native-int-negate-check-build native-word-check-build native-word-complement-check-build native-word-literal-check-build native-word-cast-check-build native-schema-probe-build native-schema-probecheck-build native-schema-workcheck-build native-word-bit-check-build native-word-bit-literal-check-build native-int-bit-check-build native-int-bit-literal-check-build native-int64-to-int-check-build native-int-shift-literal-check-build native-int-shift-check-build native-word-shift-literal-check-build native-word-shift-check-build native-word-equality-check-build native-word-order-check-build native-int-arithmetic-literal-check-build native-int-complement-check-build native-int-predicate-literal-check-build native-word-predicate-literal-check-build native-int-to-int64-check-build \
  w1.1-r3-mutation-check \
  rts-test-build rts-test-build-fast rts-contents-check rts-startup-check rts-stdio-check rts-threadid-check rts-decode-check rts-addr-effective-offset-check rts-thunk-claim-reserve-check rts-active-inbox-throwto-check rts-stm-multi-tvar-retry-check rts-post-owner-migration-check rts-migration-ownership-check rts-migration-executing-repro-check rts-aligned-pinned-bytearray-check rts-async-stm-thunk-recovery-check rts-device-check jstg-build jstg-test \
  gate-records gate-adapter gate-infra gate-jvm gate-jstg gate-goals gate-provenance \
  gate-bench gate-primops gate-conformance gate-jstg-reader \
  check-rts check-compiler check-jstg check-frontend check-infra check-records \
  worktree-bootstrap wp-next \
  bench-check primops-check conformance-check jstg-reader-check \
  jstg2-tests goal0000-tests goal0005-tests goal0005-corpus goal0005-negative goal0005-heavy goal0005-bundles goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e adapter-tests help validate check check-report ready doctor resources review-status manifest-fresh-check goal-list goal-next hashes clean source-verify foundation-tests progress-report-check develop agent-status native-ghc oracle-smoke oracle-0001 native-ghc-provenance native-ghc-nix native-ghc-recipe native-ghc-prefetch cabal-install-317-nix cabal-install-317-provenance cabal-install-317-recipe cabal-install-317-prefetch d9c-attribution-probe-run d9c-stimulus-gcroot nix-realization-evaluate-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check goal-status-consistency-check no-live-authorized-check manifest-inputs-check no-tracked-build-artifacts-check supervise-realization-check corpus-phase-check d9c-attribution-probe-check spikes-build-check supervisor-launch-check nix-gate-path-check

help: ## Show documented targets
	@awk 'BEGIN {FS = ":.*## "; printf "GHC-JVM handoff targets:\n"} /^[a-zA-Z0-9_.-]+:.*## / {printf "  %-18s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

validate: ## Validate handoff structure, goals, links, schemas, and manifest
	@$(PYTHON) scripts/validate_handoff.py

source-verify: ## Verify GHC/JDK/profile pins; fail closed on origin or hash mismatch
	@$(PYTHON) scripts/verify_sources.py --require-hashes

backend-tests: ## Goal 0004 backend suites under backend/tests/
	@$(PYTHON) -m unittest discover -s backend/tests -t . -p "test_*.py" -v

foundation-tests: ## Run Goal 0000 unit tests for manifests, later leases/runner
	@$(PYTHON) -m unittest discover -s tests/foundation -v

progress-report-check: ## Validate the Goal 0020 HTML progress report
	@$(PYTHON) -m unittest tests.docs.test_progress_report -v

supervisor-launch-check: ## Audit standing-auth launch-verification evidence rules
	@$(PYTHON) -m unittest tests.provenance.test_supervisor_launch_verification -v

nix-realization-evaluate-check: ## Default-store path-info evaluator; raw 047 frozen
	@$(PYTHON) -m unittest tests.provenance.test_nix_path_info_store_local_049000Z -v

phase0-ac6-check-unsoundness-check: ## Phase 0 AC6 same-drv --check unsoundness fixture recipe + recorded-outcome pins
	@$(PYTHON) -m unittest tests.provenance.test_phase0_ac6_check_unsoundness_recipe -v

host-link-serial-jobs-check: ## Host --make link-order C3 serial-jobs extension: predicate + coercion + trace tests
	@$(PYTHON) -m unittest tests.provenance.test_optp_stage2_host_link_serial_jobs_073000Z -v

d9c-attribution-probe-check: ## D9c live attribution probe design + implementation tests (no live execution)
	@$(PYTHON) -m unittest tests.provenance.test_d9c_live_attribution_probe_design tests.provenance.test_d9c_live_attribution_probe_stimulus_design tests.provenance.test_d9c_live_attribution_probe_impl tests.provenance.test_d9c_live_attribution_probe_p1_regressions tests.provenance.test_d9c_live_attribution_probe_p1_audit2_regressions tests.provenance.test_d9c_live_attribution_probe_p1_audit3_regressions tests.provenance.test_d9c_live_attribution_probe_execution_preflight tests.provenance.test_d9c_live_attribution_probe_execution_review_binding tests.provenance.test_d9c_live_attribution_probe_execution_clearance_evidence tests.provenance.test_d9c_bounded_sampler_design tests.provenance.test_d9c_attribution_probe_stimulus_recipe tests.provenance.test_d9c_preflight_deadline_monotonic_portability_054000Z -v
	@PYTHONWARNINGS=error::ResourceWarning $(PYTHON) -m unittest tests.provenance.test_d9c_p0_slice1_subprocess_deadlines -v
	@PYTHONWARNINGS=error::ResourceWarning $(PYTHON) -m unittest tests.provenance.test_d9c_p0_slice2_stable_supervisor tests.provenance.test_d9c_p0_slice2_parent_red_characterization -v
	@PYTHONWARNINGS=error::ResourceWarning $(PYTHON) -m unittest tests.provenance.test_d9c_p0_slice3_daemon_disappearance -v
	@PYTHONWARNINGS=error::ResourceWarning $(PYTHON) -m unittest tests.provenance.test_d9c_p0_slice4_daemon_tree_disappearance -v
	@PYTHONWARNINGS=error::ResourceWarning $(PYTHON) -m unittest tests.provenance.test_d9c_clearance_prep_105_75_180 -v
	@PYTHONWARNINGS=error::ResourceWarning $(PYTHON) -m unittest tests.provenance.test_d9c_one_shot_execution_clearance -v

d9c-attribution-probe-run: ## Supervised D9c probe (requires EVIDENCE_DIR; all gates; never creates permission files)
ifndef EVIDENCE_DIR
	$(error EVIDENCE_DIR is required: existing evidence directory with AUTHORIZED, authorized.json, and bound execution-review.json)
endif
	@$(PYTHON) scripts/d9c_live_attribution_probe.py --evidence-dir "$(EVIDENCE_DIR)" $(if $(CONTRACT_PATH),--contract-path "$(CONTRACT_PATH)",)

manifest-inputs-check: ## Fail if the manifest's drv-derived inputs describe a different derivation than it binds
	@$(PYTHON) -m unittest tests.provenance.test_manifest_inputs_match_live_drv -v

goal-status-consistency-check: ## Fail if goal status disagrees between state, goal files, and INDEX
	@$(PYTHON) -m unittest tests.foundation.test_goal_status_consistency -v

.PHONY: stackage-conformance-build check-stackage-conformance
stackage-conformance-build: ## Build ghc-stackage-conformance and stackage-conformance-check pure-Haskell CLIs
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stackage-conformance-obj"; mkdir -p "$$OUTDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 30 300 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/stackage-conformance -inative-hs/jstg-cas \
	  native-hs/stackage-conformance/StackageConformanceMain.hs \
	  $(CAS_CRYPTO_LD) \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/ghc-stackage-conformance"; \
	timeout -k 30 300 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/stackage-conformance -inative-hs/jstg-cas \
	  native-hs/stackage-conformance/StackageConformanceCheck.hs \
	  $(CAS_CRYPTO_LD) \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stackage-conformance-check"

check-stackage-conformance: ## Validate the committed Stackage 9.14 campaign reports (JSON/Markdown/pixel facet) and pinned snapshots
	@$(PYTHON) -m unittest tests.foundation.test_stackage_conformance_report -v

no-live-authorized-check: ## Fail if any live AUTHORIZED launch gate remains in the evidence tree
	@$(PYTHON) -m unittest tests.provenance.test_no_live_authorized_markers -v

no-tracked-build-artifacts-check: ## Fail if the git index carries any build-artifact class (pyc, __pycache__, .DS_Store, stray .o/.hi, swap files, result symlinks)
	@$(PYTHON) -m unittest tests.provenance.test_no_tracked_build_artifacts -v

nix-gate-path-check: ## Fail while any BUILD_ROOT/W0.3-NIX-OFFLINE-FALLBACK-*.txt marker exists (SG-1; red until W0.3j)
	@$(PYTHON) scripts/nix_gate_path_check.py

nix-artefact-check: ## Goal 0026 NX-1: static suite for the ghc-internal artefact gate (two-build/self-test stay manual, see tests/nix-artefact/README.md)
	@$(PYTHON) tests/nix-artefact/test_nix_artefact.py

supervise-realization-check: ## Unit-test the supervised-realization progress detector and evaluator call site
	@$(PYTHON) -m unittest tests.provenance.test_supervise_nix_realization -v

spikes-build-check: ## Each spike's own gate, without rewriting tracked artifacts
	@# 2026-09-05. Option (b): run into .gate-run/ via SPIKE_ARTIFACT_DIR /
	@# RESULTS=, then compare against frozen tracked copies. A failing spike
	@# still fails this target. Tracked results/out are not written.
	@# FFI-005 1-in-18 start-order flake is NOT hidden: if it fires, ready is red.
	@$(PYTHON) scripts/run_spike_gates.py --repo . --scratch .gate-run

corpus-phase-check: ## AC1 two-phase dump comparison + self-compare control (committed artifacts only)
	@# AC10 round 16, M1. rerun_criteria.py was the only consumer of
	@# *-stg-initial.txt and no Makefile target ran it. --gate-committed
	@# is the subset that does not need the overlay or sentinel/build
	@# (H8). The control arm (initial dump compared with itself must
	@# fail) is in that subset.
	@$(PYTHON) patches/ghc/rerun_criteria.py --gate-committed

adapter-tests: ## Goal 0002/0003 suites under patches/ghc/ (347 tests)
	@# 2026-09-06 periodic review H2. These suites -- essentially all the
	@# executable evidence behind Goal 0002's completion and Goal 0003's
	@# acceptance -- were run by NO gate. `make check` never mentioned
	@# patches/ghc at all, while completion records cited "make ready green"
	@# for tests it did not run. A `cd` is required: these directories have no
	@# __init__.py, so `discover -s patches/ghc/jstg -t .` fails to import.
	@set -e; for d in adapter identity sentinel jstg; do \
	  echo "== patches/ghc/$$d"; \
	  (cd patches/ghc/$$d && PYTHONDONTWRITEBYTECODE=1 $(PYTHON) -m unittest discover -s . -p 'test_*.py') || exit 1; \
	done

# Wave 0 suite leaves (B3R-3): unguarded. unittest discover exits non-zero on a
# missing directory (rc 1) or an empty one (rc 5). Integrate in one batch with
# the WPs that add the directories (W0.5/W0.6 present on this tip; W0.9/W0.10
# still absent until their batch partners land).
bench-check: ## Run measurement-only bench suite (W0.10)
	@$(PYTHON) -m unittest discover -s tests/bench

.PHONY: support-matrix-check release-manifest-check
support-matrix-check: ## Verify Goal 0017 machine-generated support/known-limit claim matrix and unit tests
	@$(PYTHON) scripts/generate_support_matrix.py --check
	@$(PYTHON) -m unittest tests.foundation.test_support_matrix -v

# Focused standalone release gate: tests/foundation/test_release_manifest_and_adapter_drill.py
# is discovered by `foundation-tests` (via `unittest discover -s tests/foundation`,
# part of `make check`); `make release-manifest-check` runs that same suite
# directly alongside `scripts/build_release_manifest.py --check` without the
# rest of `make check`.
release-manifest-check: ## Verify Goal 0019 reproducible release manifest, SPDX SBOM, patch inventory, and next-GHC adapter drill
	@$(PYTHON) scripts/build_release_manifest.py --check
	@$(PYTHON) -m unittest tests.foundation.test_release_manifest_and_adapter_drill -v

# Focused standalone Phase 27 gate: tests/foundation/test_upstream_testsuite_campaign.py
# is discovered by `foundation-tests` (via `unittest discover -s tests/foundation`,
# part of `make check`); `make upstream-testsuite-campaign-check` runs that same suite
# directly alongside `scripts/run_upstream_testsuite_campaign.py --check` without the
# rest of `make check` (and without re-running the 563 upstream tests).
.PHONY: upstream-testsuite-campaign-check
upstream-testsuite-campaign-check: ## Verify Phase 27 upstream GHC testsuite campaign reports and unit tests
	@$(PYTHON) scripts/run_upstream_testsuite_campaign.py --check
	@$(PYTHON) -m unittest tests.foundation.test_upstream_testsuite_campaign -v

# Focused standalone Phase 28 gate: tests/foundation/test_stock_ghc_testsuite.py
# is discovered by `foundation-tests` (via `unittest discover -s tests/foundation`,
# part of `make check`); `make stock-ghc-testsuite-check` runs that same suite
# directly alongside `scripts/run_stock_ghc_testsuite.py --check` without the
# rest of `make check` (and without re-running the 670 upstream tests).
# The suite is unittest.TestCase-based (the repo-standard runner; pytest
# collects it unchanged where available, but pytest is not a repo dependency).
.PHONY: stock-ghc-testsuite-check
stock-ghc-testsuite-check: ## Verify Phase 28 stock runtests.py reports and unit tests
	@$(PYTHON) -m unittest tests.foundation.test_stock_ghc_testsuite -v
	@$(PYTHON) -B scripts/run_stock_ghc_testsuite.py --check

# Focused standalone perf dashboard audit gate: tests/bench/test_audit_perf_dashboard.py
# is discovered by `bench-check` (via `unittest discover -s tests/bench`,
# part of `make check`); `make check-perf-dashboard-audit` runs that suite
# directly alongside `scripts/audit_perf_dashboard.py --check` (advisory:
# exits 0 even when anomalies are found; add `--fail-on-critical` or
# `--enforce-cadence` for hard gates) without the rest of `make check`.
.PHONY: check-perf-dashboard-audit
check-perf-dashboard-audit: ## Verify periodic (100-commit) perf dashboard anomaly auditor and unit tests
	@$(PYTHON) scripts/audit_perf_dashboard.py --check
	@$(PYTHON) -m unittest tests.bench.test_audit_perf_dashboard -v

primops-check: ## Primop table regen/mapping gates (W0.5)
	@$(PYTHON) -m unittest discover -s tests/primops -v && \
	  $(PYTHON) scripts/check_primops.py

package-overlay-check: ## Check Phase 24 versioned 60-package overlay manifest (pure 15, bytes-text 8, compression 2, network-process-time 12, crypto-ffi 5, boot-core 16, build-tool 2; shim-required 25, unchanged-pure 6, ffi-allowlisted 7, unsupported-private-rts 9, boot-precompiled 13; scanner-verified-source 49, cabal-metadata-pinned 11) and unsupported-surface scanner (Goals 0016/0026)
	@$(PYTHON) -m unittest tests.packages.test_package_overlay_and_scanner -v

conformance-check: ## Conformance harness + exception/numeric/addr/array/bytearray/mutvar/letrec/mvar/fork-mvar/stm/tag/tagtoenum/stable/touch validate/census/native; JVM exception+numeric+array+bytearray+mutvar+letrec+mvar+fork-mvar+stm+tag+tagtoenum/stable/touch
	@$(PYTHON) -m unittest discover -s tests/conformance -v
	@$(PYTHON) scripts/run_conformance.py --validate --features exception,numeric,addr,array,bytearray,mutvar,letrec,mvar,fork-mvar,stm,tag,tagtoenum,stable,touch --no-adapters
	@$(PYTHON) scripts/run_conformance.py --census --features exception,numeric,addr,array,bytearray,mutvar,letrec,mvar,fork-mvar,stm,tag,tagtoenum,stable,touch --no-adapters
	@$(PYTHON) scripts/run_conformance.py --check-native --features exception,numeric,addr,array,bytearray,mutvar,letrec,mvar,fork-mvar,stm,tag,tagtoenum,stable,touch --no-adapters --jobs 2
	@test -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" -a -f "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" -a -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" || \
	  (echo "conformance-check: missing frontend/jars under BUILD_ROOT=$(BUILD_ROOT); run make frontend jvm" >&2; exit 1)
	# Addr has no jvm_entry yet — check-jvm refuses addr.
	@$(PYTHON) scripts/run_conformance.py --check-jvm --features exception,numeric,array,bytearray,mutvar,letrec,mvar,fork-mvar,stm,tag,tagtoenum,stable,touch --no-adapters --jobs 1

testsuite-exec-check: ## Upstream GHC testsuite executable-JAR route (selected T6026/T21624/cgrun003/cgrun007; needs GHC_JVM_EXEC_NATIVE_GHC + GHC_JVM_EXEC_INSTALL_HOME, otherwise loud skips)
	@$(PYTHON) -m unittest tests.e2e.test_ghc_testsuite_exec -v

GHC_TESTSUITE_LEDGER ?= state/ghc-testsuite/ledger.json
GHC_TESTSUITE_LEDGER_CURSOR ?= $(BUILD_ROOT)/ghc-testsuite/ledger-report-cursor.json
.PHONY: ghc-testsuite-ledger-report ghc-testsuite-ledger-check
ghc-testsuite-ledger-report: ## Report cumulative upstream evidence and exact implementation bindings; no compiler build
	@mkdir -p "$(dir $(GHC_TESTSUITE_LEDGER_CURSOR))"
	@$(PYTHON) -B scripts/ghc_testsuite_ledger.py --ledger "$(GHC_TESTSUITE_LEDGER)" report --repo "$(CURDIR)" --cursor "$(GHC_TESTSUITE_LEDGER_CURSOR)"

ghc-testsuite-ledger-check: ## Focused ledger provenance/counting and runner controls; no compiler build
	@$(PYTHON) -B tests/foundation/test_ghc_testsuite_ledger.py -v
	@$(PYTHON) -B tests/e2e/test_ghc_testsuite_run.py -v
	@$(PYTHON) -B tests/e2e/test_ghc_testsuite_official_smoke.py LedgerProvenanceControls -v

.PHONY: ghc-testsuite-adapter-check
ghc-testsuite-adapter-check: ## Pure controls for the official upstream harness adapters; no GHC, JVM or harness execution
	@$(PYTHON) -B tests/e2e/test_ghc_testsuite_compiler_adapter.py -v
	@$(PYTHON) -B tests/e2e/test_ghc_testsuite_target_wrapper.py -v
	@$(PYTHON) -B tests/e2e/test_ghc_testsuite_run.py -v

.PHONY: tool-runtime-roots-check
tool-runtime-roots-check: ## Doc-mirror format controls for tool-runtime records; stdlib only, no GHC/JVM; NOT parser qualification (see native-tool-runtime-roots-check)
	@$(PYTHON) -B tests/e2e/test_tool_runtime_roots_format.py -v

.PHONY: demo-highlights-build
.NOTPARALLEL: demo-highlights-build
demo-highlights-build: ## Strict single-job build of the WO72 demo-highlights builder CLI + acceptance check (PINNED_GHC -Wall -Werror; base/bytestring/containers/directory/filepath/process/time; exact -i closure demo-highlights + jstg-cas; separate owned obj/bin)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/demo-highlights-obj"; mkdir -p "$$OUTDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 900 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package time \
	  -inative-hs/demo-highlights -inative-hs/jstg-cas \
	  native-hs/demo-highlights/DemoHighlightsMain.hs \
	  $(CAS_CRYPTO_LD) \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/ghc-demo-highlights"; \
	timeout -k 60 900 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package time \
	  -inative-hs/demo-highlights -inative-hs/jstg-cas \
	  native-hs/demo-highlights/DemoHighlightsCheck.hs \
	  $(CAS_CRYPTO_LD) \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/demo-highlights-check"; \
	FEOUTDIR="$(BUILD_ROOT)/frontend-obj"; mkdir -p "$$FEOUTDIR" "$(BUILD_ROOT)/frontend/bin"; \
	timeout -k 60 900 "$(PINNED_GHC)" --make -O1 -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package transformers \
	  -package ghc -package ghc-boot -package ghc-boot-th \
	  -ifrontend/src -ifrontend/app \
	  frontend/app/Main.hs \
	  -outputdir "$$FEOUTDIR" -o "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"

.PHONY: demo-highlights-check
demo-highlights-check: demo-highlights-build ## Run the WO72 demo-highlights differential acceptance campaign (writes docs/reports/demo-highlights-results.json + DEMO-HIGHLIGHTS-SUITE.md)
	@set -eu; \
	if [ -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" ]; then export DH_FRONTEND="$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"; fi; \
	if [ -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" ]; then export DH_COMPILER_JAR="$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar"; fi; \
	if [ -f "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" ]; then export DH_RTS_JAR="$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar"; fi; \
	timeout -k 60 7200 "$(BUILD_ROOT)/native-cli/bin/demo-highlights-check" native-hs/demo-highlights nix/demo-highlights-lock.json nix/demo-highlights-sources.nix docs/reports/demo-highlights-results.json docs/reports/DEMO-HIGHLIGHTS-SUITE.md

.PHONY: native-tool-runtime-roots-check-build
.NOTPARALLEL: native-tool-runtime-roots-check-build
native-tool-runtime-roots-check-build: ## Strict single-job build of the tool-runtime-roots parser check (same qualified argv/packages as native-stage-policy-io-check-build with the base/directory/filepath/unix package set; exact -i closure installed-resources + jstg-reader; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/toolruntimerootscheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/tool-runtime-roots-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/installed-resources -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix tool-runtime-roots-check \
	  native-hs/installed-resources/ToolRuntimeRootsCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/tool-runtime-roots-check"

.PHONY: native-tool-runtime-roots-check
native-tool-runtime-roots-check: native-tool-runtime-roots-check-build ## Run the tool-runtime-roots parser check (pure legs, owned binary, stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/tool-runtime-roots-check" </dev/null

.PHONY: native-installed-resources-check-build
.NOTPARALLEL: native-installed-resources-check-build
native-installed-resources-check-build: ## Strict single-job build of the installed-resources parser/layout check (same qualified argv/packages as native-tool-runtime-roots-check-build; exact -i closure installed-resources + jstg-reader + proc-adapter for the ProjectedProductionOps binding; separate owned obj/dumps; fixture legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/installedresourcescheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/installed-resources-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/proc-adapter \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix installed-resources-check \
	  native-hs/installed-resources/InstalledResourcesCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/installed-resources-check"

.PHONY: native-installed-resources-check
native-installed-resources-check: native-installed-resources-check-build ## Run the installed-resources parser/layout check (pure legs, owned binary, stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/installed-resources-check" </dev/null

.PHONY: native-boot-archive-reuse-check-build
.NOTPARALLEL: native-boot-archive-reuse-check-build
native-boot-archive-reuse-check-build: ## Strict single-job build of the boot-archive reuse check (same qualified argv/packages as native-installed-resources-check-build; exact -i closure installed-resources + jstg-reader; module Main in BootArchiveReuseCheck.hs; separate owned obj/dumps/bin; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootarchivereusecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/boot-archive-reuse-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/installed-resources -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-archive-reuse-check \
	  native-hs/installed-resources/BootArchiveReuseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-archive-reuse-check"

.PHONY: native-boot-archive-reuse-check
native-boot-archive-reuse-check: native-boot-archive-reuse-check-build ## Run the boot-archive reuse check (pure legs, owned binary, stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/boot-archive-reuse-check" </dev/null

.PHONY: native-planner-resource-check-build
.NOTPARALLEL: native-planner-resource-check-build
native-planner-resource-check-build: ## Strict single-job build of the installed planner-resource check (same qualified argv/packages as native-installed-resources-check-build; exact -i closure installed-resources + jstg-reader; module Main in PlannerResourceCheck.hs; separate owned obj/dumps/bin; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/plannerresourcecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/planner-resource-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/installed-resources -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix planner-resource-check \
	  native-hs/installed-resources/PlannerResourceCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/planner-resource-check"

.PHONY: native-planner-resource-check
native-planner-resource-check: native-planner-resource-check-build ## Run the installed planner-resource check (pure legs, owned binary, stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/planner-resource-check" </dev/null

.PHONY: native-frontend-producer-check-build
.NOTPARALLEL: native-frontend-producer-check-build
native-frontend-producer-check-build: ## Strict single-job build of the frontend producer seed record helper checks (same qualified argv/packages as native-tool-runtime-roots-check-build; exact -i closure frontend-producer + installed-resources + jstg-reader; base-only helper/check modules; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/frontendproducercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/frontend-producer-check-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/frontend-producer -inative-hs/installed-resources -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix frontend-producer-check \
	  native-hs/frontend-producer/FrontendProducerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/frontend-producer-check"

.PHONY: native-frontend-producer-check
native-frontend-producer-check: native-frontend-producer-check-build ## Run the frontend producer seed record helper checks (pure legs, owned binary, stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/frontend-producer-check" </dev/null

.PHONY: compiler-assemble-loader-check
compiler-assemble-loader-check: compiler-build-fast ## Validate generated classes before executable publication, including refused rebuild preservation
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@timeout -k 5 120 java -Xmx384m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler" ghcjvm.compiler.AssembleExecutableLoaderCheck

.PHONY: ghc-testsuite-check
ghc-testsuite-check: ## Run pinned official JVM normal/O0 cgrun003 inside the admitted controller
	@$(PYTHON) -B scripts/ghc_testsuite_run.py --work-root "$$GHC_JVM_TEST_WORK_ROOT" \
	  --directory "$${GHC_JVM_TEST_DIRECTORY:-codeGen/should_run}" \
	  --only "$${GHC_JVM_TEST_ONLY:-cgrun003}"

# MemCheck-only array mutants (ignore-init, unsafeFreeze-write-trap): crash corpus, not value DIFFERENT.
array-mutation-check: ## MemCheck-only HsArray mutants (AT-1 labelled; not CM corpus kills)
	@$(PYTHON) scripts/array_mutation_check.py $(if $(EVIDENCE),--evidence "$(EVIDENCE)",)

jstg-reader-check: ## Reader FE-2/3/5 refusal tests (W0.9)
	@$(MAKE) --no-print-directory jvm
	@$(PYTHON) -m unittest discover -s tests/jstg_reader -v

# The checks `check-report` runs. `check` keeps its LITERAL
# prerequisite list, because tests/foundation/test_gate_covers_all_suites.py
# parses that line to prove adapter-tests is gated, and a guard must not be
# bent to fit a refactor. test_check_report_covers_every_check binds the two
# lists instead, so they cannot drift. The gate-* units' union must equal
# this leaf set (B3-5); foundation tests compute that union.
CHECKS := validate source-verify adapter-tests backend-tests foundation-tests corpus-phase-check \
  progress-report-check supervisor-launch-check nix-realization-evaluate-check \
  d9c-attribution-probe-check phase0-ac6-check-unsoundness-check \
  host-link-serial-jobs-check no-live-authorized-check \
  goal-status-consistency-check manifest-inputs-check \
  no-tracked-build-artifacts-check supervise-realization-check native-ghc-recipe \
  support-matrix-check \
  jstg2-tests goal0000-tests goal0005-tests goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e \
  bench-check primops-check conformance-check jstg-reader-check \
  rts-iface-check rts-xsfill-check compiler-test nix-gate-path-check nix-artefact-check rts-wait-litmus rts-opt-gc-check r3-checks

check: validate source-verify adapter-tests backend-tests foundation-tests corpus-phase-check progress-report-check supervisor-launch-check nix-realization-evaluate-check d9c-attribution-probe-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check no-live-authorized-check goal-status-consistency-check manifest-inputs-check no-tracked-build-artifacts-check supervise-realization-check native-ghc-recipe support-matrix-check jstg2-tests goal0000-tests goal0005-tests goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e bench-check primops-check conformance-check jstg-reader-check rts-iface-check rts-xsfill-check compiler-test nix-gate-path-check nix-artefact-check rts-wait-litmus rts-opt-gc-check r3-checks ## Run all currently available checks
	@echo "check: validation, source pins, and foundation tests passed"

check-report: ## Run every check INDEPENDENTLY and report all outcomes (no fail-fast)
	@# `check` is a normal prerequisite list, so make stops at the first failure.
	@# On a clean clone that is adapter-tests, third in the list, so every
	@# check after it never runs -- which is exactly when their result is
	@# wanted. No count is written here: review 928's M1 found 'sixteen' in
	@# five places three lines above a recipe printing 17/17, and a number
	@# maintained by hand in a comment is a number that drifts. Every target
	@# in CHECKS has NO prerequisites of its own (verified), so running
	@# them one at a time costs the same as one `check` pass, not two.
	@d=$$(mktemp -d); fail=0; n=0; \
	for t in $(CHECKS); do \
	  n=$$((n+1)); \
	  $(MAKE) --no-print-directory $$t > "$$d/$$t.log" 2>&1; \
	  rc=$$?; \
	  if [ $$rc -eq 0 ]; then \
	    printf '  %-44s PASS\n' "$$t"; \
	  else \
	    fail=$$((fail+1)); \
	    printf '  %-44s FAIL (rc=%s)\n' "$$t" "$$rc"; \
	  fi; \
	done; \
	echo; \
	echo "check-report: $$((n-fail))/$$n passed, $$fail failed"; \
	echo "=== W0.3 NIX-OFFLINE FALLBACK MARKERS (BUILD_ROOT=$(BUILD_ROOT)) ==="; \
	ls -la "$(BUILD_ROOT)"/W0.3-NIX-OFFLINE-FALLBACK-*.txt 2>/dev/null || echo "(none)"; \
	for m in "$(BUILD_ROOT)"/W0.3-NIX-OFFLINE-FALLBACK-*.txt; do \
	  [ -f "$$m" ] || continue; \
	  echo "--- $$m ---"; \
	  cat "$$m"; \
	done; \
	echo "=== END FALLBACK MARKERS ==="; \
	if [ $$fail -ne 0 ]; then \
	  echo "logs: $$d"; \
	  exit 1; \
	fi; \
	rm -rf "$$d"

# Aggregate gates (W0.3). `check` keeps a LITERAL leaf prerequisite list because
# tests/foundation/test_gate_covers_all_suites.py parses that line; the gate-*
# targets are the module units agents run, and their union is that list (B3-5).
gate-records: validate source-verify goal-status-consistency-check no-tracked-build-artifacts-check support-matrix-check ## Handoff / records module gate
gate-adapter: adapter-tests corpus-phase-check ## patches/ghc adapter + corpus phase gate
gate-infra: backend-tests foundation-tests progress-report-check supervisor-launch-check ## Foundation / supervisor / backend gate
gate-jvm: goal0000-tests e2e rts-iface-check rts-xsfill-check compiler-test rts-wait-litmus rts-opt-gc-check r3-checks ## JVM runtime/compiler smoke reachable from check
gate-jstg: jstg2-tests ## Independent JSTG v2 validator gate
gate-goals: goal0005-tests goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests ## Goal corpus gates
gate-provenance: nix-realization-evaluate-check d9c-attribution-probe-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check no-live-authorized-check manifest-inputs-check supervise-realization-check native-ghc-recipe nix-gate-path-check nix-artefact-check ## Provenance / bootstrap recipe gate
gate-bench: bench-check ## Measurement-only bench suite (W0.10)
gate-primops: primops-check ## Primop table regen/mapping (W0.5)
gate-conformance: conformance-check ## Conformance harness (W0.6)
gate-jstg-reader: jstg-reader-check ## JSTG reader FE refusal (W0.9)

check-records: gate-records ## Alias
check-infra: gate-infra ## Alias
check-jstg: gate-jstg ## Alias
check-frontend: frontend-build frontend-test ## Frontend module gate
check-rts: rts-build rts-test ## RTS module gate (Nix build + RTS tests)
check-compiler: compiler-build compiler-test ## Compiler module gate

rts-contents-check: rts-test-build ## Run ContentsCheck pinned-contents bridge harness (Goal 0024)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ContentsCheck

rts-threadid-check: rts-test-build ## Run ThreadIdSeamCheck frozen-allocator/factory/HRP-edge harness (Goal 0024)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThreadIdSeamCheck

rts-decode-check: rts-test-build ## Run StackDecode RTS checks facade/walk/itbl/bitmap-pool (Goal 0024)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StackDecodeFacadeCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StackDecodeWalkCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StackDecodeItblCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StackDecodeBitmapPoolCheck

ready: spikes-build-check check-report conformance-mutation-check class-size-mutation-check sdr-mutation-check manifest-fresh-check review-status resources ## Scaffold + spike gates + mutants (no-fail-fast report; CM builds jars)
	@echo "ready: scaffold gates and spike gates passed"

worktree-bootstrap: ## Copy untracked gate inputs from DONOR= tree (D10; never a .cache symlink)
	@# GATE_INPUTS (exact; scripts/worktree_bootstrap.py; never whole .cache; never symlink):
	@#   file patches/ghc/sentinel/build/Sentinel.o
	@#   file patches/ghc/sentinel/build/Sentinel.hi
	@#   file oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/Hub.o
	@#   file oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/Hub.o
	@#   file .cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc
	@#   dir  .cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14
	@# APFS clone (cp -Rc); refuses main tree / existing inputs without FORCE=1.
	@# Also sets core.hooksPath=.githooks when .githooks/commit-msg is present (trailer IWFU).
	@donor="$(DONOR)"; if [ -z "$$donor" ]; then donor="$$GHC_JVM_DONOR"; fi; \
	  test -n "$$donor" || { echo "worktree-bootstrap: set DONOR=/path/to/donor-tree (or GHC_JVM_DONOR)" >&2; exit 2; }; \
	  $(PYTHON) scripts/worktree_bootstrap.py --donor "$$donor" --dest . $(if $(FORCE),--force,)

pre-integrate-trailer-check: ## Refuse master..TIP commits that touch LOWERING without a line-start Goal-0005 trailer (BASE= TIP=)
	@test -n "$(TIP)" || { echo "pre-integrate-trailer-check: set TIP=<sha>" >&2; exit 2; }; \
	  base="$(BASE)"; if [ -z "$$base" ]; then base="master"; fi; \
	  $(PYTHON) scripts/pre_integrate_trailer_check.py --base "$$base" --tip "$(TIP)"

wp-next: ## List unblocked work packages from state/goal-state.json (W0.1 schema)
	@$(PYTHON) scripts/wp_next.py

develop: ## Enter the pinned Nix development shell
	nix develop

agent-status: ## Show active leases and agent run directories
	@$(PYTHON) scripts/run_agent.py status

oracle-gcroot: ## Root the Goal 0020 oracle store path under .gcroots/ (path from artifacts/native-ghc/manifest.json)
	@o=$$($(PYTHON) -c 'import json; print(json.load(open("artifacts/native-ghc/manifest.json"))["nix_output_path"])'); \
	  mkdir -p .gcroots && nix-store --option substitute false --add-root .gcroots/native-ghc-oracle --indirect --realise "$$o"

d9c-stimulus-gcroot: ## Realise+root pinned d9c stimulus.drv (network OK here only; not a CHECKS leaf)
	@$(PYTHON) scripts/d9c_stimulus_gcroot.py

# Frontend reuse (governor-bound; DRAFT unadopted). Selector presence is tested
# with $(origin): ABSENT => default Nix route (byte-identical command);
# PRESENT (any value incl. empty) => identity-checked reuse via
# scripts/frontend_reuse_check.py, which refuses (rc2) before any Nix runs.
# No `?=` default on GHC_JVM_FRONTEND_REUSE: a default would make origin=file
# and erase the absent/present distinction (old both-empty authorizes bug).
# Expected identity values live ONLY in the root-bound config named by
# FRONTEND_REUSE_CONFIG (argv); this Makefile freezes no tip/tree/artifact
# hash. FRONTEND_REUSE_ARTIFACT names the retained-artifact file to stage.
# FRONTEND_REUSE_CONFIG_SHA256 pins the exact config bytes; the helper
# re-hashes the config file before parsing it. The single $(if) recipe line
# below keeps the default Nix text byte-identical AND visible to the
# protected parser test (tests/foundation/test_goal0022_make_recipes.py
# stops the recipe at the first non-tab line, so no ifeq may sit inside
# the recipe). Partial opt-in (selector set, bindings incomplete) is a
# parse-time $(error), never a silent fallback to a heavy Nix build.
FRONTEND_REUSE_CONFIG ?=
FRONTEND_REUSE_ARTIFACT ?=
FRONTEND_REUSE_CONFIG_SHA256 ?=
ifneq ($(origin GHC_JVM_FRONTEND_REUSE),undefined)
ifeq ($(strip $(FRONTEND_REUSE_CONFIG)),)
$(error Partial frontend-reuse opt-in: GHC_JVM_FRONTEND_REUSE is set but FRONTEND_REUSE_CONFIG is empty)
endif
ifeq ($(strip $(FRONTEND_REUSE_ARTIFACT)),)
$(error Partial frontend-reuse opt-in: GHC_JVM_FRONTEND_REUSE is set but FRONTEND_REUSE_ARTIFACT is empty)
endif
ifeq ($(strip $(FRONTEND_REUSE_CONFIG_SHA256)),)
$(error Partial frontend-reuse opt-in: GHC_JVM_FRONTEND_REUSE is set but FRONTEND_REUSE_CONFIG_SHA256 is empty)
endif
else
ifneq ($(strip $(FRONTEND_REUSE_CONFIG)$(FRONTEND_REUSE_ARTIFACT)$(FRONTEND_REUSE_CONFIG_SHA256)),)
$(error Partial frontend-reuse opt-in: reuse bindings set but GHC_JVM_FRONTEND_REUSE is absent; unset the bindings or pass the selector)
endif
endif
frontend: ## Build the JSTG v2 frontend into $(BUILD_ROOT)/frontend (Goal 0022; --impure only for builtins.storePath)
	@mkdir -p "$(BUILD_ROOT)"
	$(if $(filter undefined,$(origin GHC_JVM_FRONTEND_REUSE)),timeout 1200 nix build --impure --offline --max-jobs 1 -L .#ghc-jvm-frontend -o "$(BUILD_ROOT)/frontend",@$(PYTHON) scripts/frontend_reuse_check.py --selector "$(GHC_JVM_FRONTEND_REUSE)" --config "$(FRONTEND_REUSE_CONFIG)" --artifact "$(FRONTEND_REUSE_ARTIFACT)" --build-root "$(BUILD_ROOT)" --config-sha256 "$(FRONTEND_REUSE_CONFIG_SHA256)" || exit $$?)
frontend-build: frontend ## Module-named alias for frontend

frontend-test: ## Frontend smoke: binary exists under BUILD_ROOT
	@test -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"

.PHONY: s0-profile-check
s0-profile-check: ## Run the unwired S0Profile renderer/composition/refusal check with the pinned oracle GHC (UNRUN here)
	@timeout -k 10 390 $(PYTHON) -B -u frontend/test/s0-profile/check.py --ghc "$(PINNED_GHC)"

.PHONY: native-s0-oracle-probe-check-build
.NOTPARALLEL: native-s0-oracle-probe-check-build
native-s0-oracle-probe-check-build: prepare-demo-tools ## Strict build of the native-only S0 C-oracle FFI probe (recorded NIX_CC clang + pinned GHC; all objects under BUILD_ROOT)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/s0-prep/oracle-probe-obj"; mkdir -p "$$OUTDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	TOOLS_DIR=$$(cat "$(BUILD_ROOT)/demo-bootlib/frontend-tools-path.txt"); \
	"$$TOOLS_DIR/clang" --version > /dev/null 2>&1 || { echo "native-s0-oracle-probe-check-build: recorded clang not runnable: $$TOOLS_DIR/clang" >&2; exit 2; }; \
	timeout -k 60 600 "$$TOOLS_DIR/clang" -std=c11 -Wall -Wextra -pedantic -Werror=vla -Werror -c s0-prep/managed-span/s0_oracle.c -o "$$OUTDIR/s0_oracle.o"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -O0 -Wall -Werror -hide-all-packages \
	  -package base \
	  s0-prep/managed-span/NativeOracleProbe.hs "$$OUTDIR/s0_oracle.o" \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/native-s0-oracle-probe"

.PHONY: native-s0-oracle-probe-check
native-s0-oracle-probe-check: native-s0-oracle-probe-check-build ## Run the native-only S0 C-oracle probe (fails on the known release-code defect; no JVM claim)
	@timeout -k 10 120 "$(BUILD_ROOT)/native-cli/bin/native-s0-oracle-probe"

# Per-module Java builds (W0.3). Nix path is the gate; *-fast is the inner loop.
# Each target writes only its own subtree under $(BUILD_ROOT)/jvm/ via atomic rename.
rts-build-fast: ## Host-javac RTS into $(BUILD_ROOT)/jvm/rts (atomic; no sibling wipe)
	@$(PYTHON) scripts/jvm_module_build_fast.py rts

compiler-build-fast: validator-build-fast ## Host-javac compiler into $(BUILD_ROOT)/jvm/compiler (requires rts-build-fast)
	@$(PYTHON) scripts/jvm_module_build_fast.py compiler

.PHONY: compiler-envelope-long-check
compiler-envelope-long-check: compiler-build-fast ## Check signed-int64 method transport; METHOD_ENVELOPE_JSON=<native-produced Float envelope>
	@test -n "$(METHOD_ENVELOPE_JSON)" && test -f "$(METHOD_ENVELOPE_JSON)" || { echo "METHOD_ENVELOPE_JSON=<existing native-produced Float envelope> is required" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx512m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts" ghcjvm.compiler.finished.ModuleEnvelopeLongCheck "$(METHOD_ENVELOPE_JSON)"

.PHONY: compiler-native-local-function-envelope-check
compiler-native-local-function-envelope-check: compiler-build-fast ## Validate a native local-function envelope through the production collector and Loader
	@test -n "$(LOCAL_FUNCTION_ENVELOPE_JSON)" && test -f "$(LOCAL_FUNCTION_ENVELOPE_JSON)" || { echo "LOCAL_FUNCTION_ENVELOPE_JSON=<native-produced executable envelope> is required" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts" ghcjvm.compiler.finished.LocalFunctionEnvelopeCheck "$(LOCAL_FUNCTION_ENVELOPE_JSON)"

.PHONY: compiler-boxed-word-call-envelope-check
compiler-boxed-word-call-envelope-check: compiler-build-fast ## Validate captured boxed-word-call envelopes through the new consumer lane with mutation controls
	@test -n "$(BOXED_WORD_CALL_MAIN_JSON)" && test -f "$(BOXED_WORD_CALL_MAIN_JSON)" || { echo "BOXED_WORD_CALL_MAIN_JSON=<captured Main envelope> is required" >&2; exit 2; }
	@test -n "$(BOXED_WORD_CALL_HELPER_JSON)" && test -f "$(BOXED_WORD_CALL_HELPER_JSON)" || { echo "BOXED_WORD_CALL_HELPER_JSON=<captured helper envelope> is required" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts" ghcjvm.compiler.finished.BoxedWordCallEnvelopeCheck "$(BOXED_WORD_CALL_MAIN_JSON)" "$(BOXED_WORD_CALL_HELPER_JSON)"

.PHONY: compiler-boxed-word-call-public-info-check
compiler-boxed-word-call-public-info-check: compiler-build-fast ## Validate public Info identity (entry public, resume bN) on captured boxed-word-call envelopes
	@test -n "$(BOXED_WORD_CALL_MAIN_JSON)" && test -f "$(BOXED_WORD_CALL_MAIN_JSON)" || { echo "BOXED_WORD_CALL_MAIN_JSON=<captured Main envelope> is required" >&2; exit 2; }
	@test -n "$(BOXED_WORD_CALL_HELPER_JSON)" && test -f "$(BOXED_WORD_CALL_HELPER_JSON)" || { echo "BOXED_WORD_CALL_HELPER_JSON=<captured helper envelope> is required" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts" ghcjvm.compiler.finished.BoxedWordCallPublicInfoCheck "$(BOXED_WORD_CALL_HELPER_JSON)" "$(BOXED_WORD_CALL_MAIN_JSON)"

validator-build-fast: ## Host-javac independent validator into $(BUILD_ROOT)/jvm/validator (pure JDK, no classpath)
	@$(PYTHON) scripts/jvm_module_build_fast.py validator

# Executable-jar packaging (Goal 0028): retained validated JSTG inputs.
# HELLO_DOCS_LIST names a file listing the 205 Hello JSTG documents (kept
# out of the repo at 86MB; override to reproduce from other inputs).
# GHC_PINNED_SRC is read at BUILD time only; the runtime jar carries the
# license texts and needs no store path.
# Variants (frozen with the E2E driver): FIXTURE=<name> selects
# tests/e2e/fixtures/jarhello/<name>/ case sources, OPT=O0|O1 selects
# optimization, MAIN_IS=Other.start selects -main-is routing (only with
# FIXTURE=othermain). The default FIXTURE=hello OPT=O1 uses the retained
# Hello docs directly; any other variant exports per-case docs through
# scripts/jarhello_case_export.py (pinned frontend + retained base docs).
HELLO_DOCS_LIST ?= /tmp/hello-keepalive1-docs.txt
# Variant closure extension (Environment, Exit, ExecutablePath), exported
# per-build by the helper's bounded --extra-module mode at the exact
# retained fd1 recipe (byte-identical to the hash-verified manual export,
# 203/203 overlapping interface hashes). The default hello path never
# reads these; the immutable 204 base docs are never modified.
HELLO_EXTRA_MODULES ?= GHC.Internal.System.Environment GHC.Internal.System.Environment.ExecutablePath GHC.Internal.System.Exit
# The retained base docs are O1; extras extend the base, so generated
# extras always compile at the base profile (O0 extras mislink: unboxing
# changes field representations, e.g. SrcLoc).
HELLO_BASE_OPT ?= O1
# Explicit optional batch input: reuse an already-exported extra-docs list
# (one path per line) instead of regenerating per variant. Empty by
# default, in which case the helper exports reproducibly every build.
HELLO_EXTRA_DOCS_LIST ?=
GHC_PINNED_SRC ?= /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source
HELLO_BASE_DOCS_DIR ?= /tmp/hello-closure-fd2/out
PINNED_GHC ?= /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
FIXTURE ?= hello
OPT ?= O1
MAIN_IS ?=
jar-hello: rts-build-fast compiler-build-fast ## Assemble executable Hello.jar (JAR_OUT=<path> required; FIXTURE/OPT/MAIN_IS select variants; run: java -jar <path>)
	@if [ -z "$(JAR_OUT)" ]; then echo "jar-hello: JAR_OUT=<path> is required" >&2; exit 2; fi
	@if [ -z "$${JAVA_HOME:-}" ] || [ ! -x "$$JAVA_HOME/bin/java" ]; then echo "jar-hello: JAVA_HOME must name a JDK with bin/java" >&2; exit 2; fi
	@if [ "$(OPT)" != "O0" ] && [ "$(OPT)" != "O1" ]; then echo "jar-hello: OPT must be O0|O1" >&2; exit 2; fi
	@if [ -n "$(MAIN_IS)" ] && [ "$(FIXTURE)" != "othermain" ]; then echo "jar-hello: MAIN_IS is only valid with FIXTURE=othermain" >&2; exit 2; fi
	@if [ -n "$(MAIN_IS)" ] && [ "$(MAIN_IS)" != "Other.start" ]; then echo "jar-hello: MAIN_IS must be Other.start" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" ]; then echo "jar-hello: missing $(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" >&2; exit 2; fi
	@set -eu; \
	STAGE="$(BUILD_ROOT)/jar-hello-stage"; rm -rf "$$STAGE"; mkdir -p "$$STAGE"; \
	DOCS_LIST="$(HELLO_DOCS_LIST)"; \
	if [ "$(FIXTURE)" != "hello" ] || [ "$(OPT)" != "O1" ] || [ -n "$(MAIN_IS)" ]; then \
	  if [ ! -f scripts/jarhello_case_export.py ]; then echo "jar-hello: variant $(FIXTURE)/$(OPT)/$(MAIN_IS) needs scripts/jarhello_case_export.py" >&2; exit 2; fi; \
	  if [ ! -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" ]; then echo "jar-hello: variant needs make frontend first" >&2; exit 2; fi; \
	  if [ ! -d "$(HELLO_BASE_DOCS_DIR)" ]; then echo "jar-hello: missing base docs $(HELLO_BASE_DOCS_DIR)" >&2; exit 2; fi; \
	  MAIN_IS_FLAG=""; if [ -n "$(MAIN_IS)" ]; then MAIN_IS_FLAG="--main-is $(MAIN_IS)"; fi; \
	  EXTRA_FLAGS="--extra-opt $(HELLO_BASE_OPT)"; for m in $(HELLO_EXTRA_MODULES); do EXTRA_FLAGS="$$EXTRA_FLAGS --extra-module $$m"; done; \
	  if [ -n "$(HELLO_EXTRA_DOCS_LIST)" ]; then \
	    [ -f "$(HELLO_EXTRA_DOCS_LIST)" ] || { echo "jar-hello: HELLO_EXTRA_DOCS_LIST=$(HELLO_EXTRA_DOCS_LIST) not found" >&2; exit 1; }; \
	    $(PYTHON) scripts/jarhello_case_export.py --fixture "$(FIXTURE)" --opt "$(OPT)" $$MAIN_IS_FLAG --base-docs "$(HELLO_BASE_DOCS_DIR)" --frontend "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" --ghc "$(PINNED_GHC)" --out "$$STAGE/case" --docs-list "$$STAGE/case-docs.txt"; \
	    LC_ALL=C sort -u "$$STAGE/case-docs.txt" "$(HELLO_EXTRA_DOCS_LIST)" > "$$STAGE/variant-docs.txt"; DOCS_LIST="$$STAGE/variant-docs.txt"; \
	  else \
	    $(PYTHON) scripts/jarhello_case_export.py --fixture "$(FIXTURE)" --opt "$(OPT)" $$MAIN_IS_FLAG --base-docs "$(HELLO_BASE_DOCS_DIR)" --frontend "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" --ghc "$(PINNED_GHC)" --out "$$STAGE/case" --docs-list "$$STAGE/case-docs.txt" $$EXTRA_FLAGS; \
	    DOCS_LIST="$$STAGE/case-docs.txt"; \
	  fi; \
	fi; \
	if [ ! -f "$$DOCS_LIST" ]; then echo "jar-hello: missing docs list $$DOCS_LIST" >&2; exit 2; fi; \
	JAVA="$$JAVA_HOME/bin/java"; \
	CP="$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar"; \
	"$$JAVA" --enable-native-access=ALL-UNNAMED -Xmx1g -cp "$$CP" ghcjvm.compiler.Main --require-entry --jar "$$STAGE/hello205.jar" $$(cat "$$DOCS_LIST"); \
	ASSET_LINE=$$(sh scripts/build_native_assets.sh --out "$$STAGE/native-build" | grep '^ASSET '); \
	ASSET_PATH=$$(echo "$$ASSET_LINE" | sed 's/.*path=\([^ ]*\).*/\1/'); \
	ASSET_SHA=$$(echo "$$ASSET_LINE" | sed 's/.*sha256=\([0-9a-f]*\).*/\1/'); \
	ASSET_KEY=$$(basename $$(dirname "$$ASSET_PATH")); \
	ASSET_FILE=$$(basename "$$ASSET_PATH"); \
	mkdir -p "$$STAGE/nativedir/native/$$ASSET_KEY"; \
	cp "$$ASSET_PATH" "$$STAGE/nativedir/native/$$ASSET_KEY/$$ASSET_FILE"; \
	printf '{"schema":1,"assets":[{"path":"native/%s/%s","sha256":"%s","role":"signal"}]}' "$$ASSET_KEY" "$$ASSET_FILE" "$$ASSET_SHA" > "$$STAGE/nativedir/native.json"; \
	mkdir -p "$$STAGE/licenses/ghcjvm" "$$STAGE/licenses/bcprov-jdk18on-1.83" "$$STAGE/licenses/ghc-9.14"; \
	cp LICENSE "$$STAGE/licenses/ghcjvm/LICENSE"; \
	cp nix/bcprov-1.83.LICENSE.txt "$$STAGE/licenses/bcprov-jdk18on-1.83/LICENSE.txt"; \
	for f in LICENSE libraries/base/LICENSE libraries/ghc-internal/LICENSE libraries/ghc-prim/LICENSE libraries/ghc-bignum/LICENSE; do \
	  d="$$STAGE/licenses/ghc-9.14/$$(dirname $$f)"; mkdir -p "$$d"; cp "$(GHC_PINNED_SRC)/$$f" "$$d/"; \
	done; \
	{ echo "# Bundled license texts (build-time copies; the runtime jar needs no store path)"; \
	  echo "# ghcjvm/LICENSE: Apache-2.0 (this repository)"; \
	  echo "# bcprov-jdk18on-1.83/LICENSE.txt: Bouncy Castle MIT-style (see text)"; \
	  echo "# ghc-9.14/*: GHC libraries BSD-3-Clause (see texts)"; \
	  echo "# Pinned GHC source: $(GHC_PINNED_SRC)"; \
	  (cd "$$STAGE/licenses" && shasum -a 256 $$(find . -type f ! -name 'README.md' | sort)); } > "$$STAGE/licenses/README.md"; \
	"$$JAVA" --enable-native-access=ALL-UNNAMED -Xmx1g -cp "$$CP" ghcjvm.compiler.AssembleExecutable --program "$$STAGE/hello205.jar" --rts "$(BUILD_ROOT)/jvm/rts" --dep "$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" --native "$$STAGE/nativedir" --licenses "$$STAGE/licenses" --out "$(JAR_OUT)"

DEMO_BOOTLIB_SEED_LIST ?= /tmp/hello-keepalive1-docs.txt
DEMO_JSTG_ABI ?= jstg-2.2-draft
# The 3 verified O1 extras (args-case dependencies) bound from the
# jar-hello case export. Base 204 + these 3 = 207 library docs, no Main.
# SHAs are pinned below and fail closed; the index tool additionally
# validates every doc (jstg2 + producer/ABI pins + Main refusal).
DEMO_EXTRA_DOCS_DIR ?= $(BUILD_ROOT)/jar-hello-stage/case
# DEMO_SNAPSHOT_FROM: reuse an accepted snapshot dir (bootlib.index.json +
# docs/) instead of rebuilding + revalidating the library. Copy-integrity
# (hash check) still runs; full JSTG validation is inherited, never
# repeated for cosmetic/metadata-only changes. Empty = full build.
DEMO_SNAPSHOT_FROM ?=
prepare-demo: frontend rts-build-fast compiler-build-fast prepare-demo-stage ## Build + stage the source-to-JAR demo install inputs (bootlib snapshot+index, native assets, licenses)
prepare-demo-tools: ## Record the declared frontend tool PATH (NIX_CC) into the demo snapshot
	@if [ ! -f "$(BUILD_ROOT)/demo-bootlib/bootlib.index.json" ]; then echo "prepare-demo-tools: no snapshot; run prepare-demo-stage first" >&2; exit 2; fi
	@if [ -z "$${NIX_CC:-}" ]; then echo "prepare-demo-tools: NIX_CC is unset; run inside the pinned Nix environment" >&2; exit 2; fi
	@set -eu; \
	case "$$NIX_CC" in /nix/store/*) ;; *) echo "prepare-demo-tools: NIX_CC is not a store path: $$NIX_CC" >&2; exit 2;; esac; \
	if [ ! -x "$$NIX_CC/bin/clang" ]; then echo "prepare-demo-tools: no clang under $$NIX_CC/bin" >&2; exit 2; fi; \
	CLANG_LINE=$$("$$NIX_CC/bin/clang" --version 2>&1 | head -1); \
	echo "$$NIX_CC/bin" > "$(BUILD_ROOT)/demo-bootlib/frontend-tools-path.txt"; \
	echo "prepare-demo-tools: NIX_CC=$$NIX_CC ($$CLANG_LINE)"
PROD_FRONTEND_BIN ?= $(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend
PROD_FRONTEND_ROOT ?=
PROD_ORACLE_ROOT ?=
.PHONY: prepare-demo-producer-seeds
prepare-demo-producer-seeds: ## Emit the SHA-bound frontend producer seed record into the demo snapshot inputs (offline; from the EXISTING bound producer, never a rebuild: refuses when the frontend binary, snapshot, or accepted oracle provenance is missing).
	@if [ ! -x "$(PROD_FRONTEND_BIN)" ]; then echo "prepare-demo-producer-seeds: missing frontend binary $(PROD_FRONTEND_BIN) (explicit setup when missing: make frontend)" >&2; exit 2; fi
	@if [ ! -f "artifacts/native-ghc/manifest.json" ]; then echo "prepare-demo-producer-seeds: missing accepted oracle provenance artifacts/native-ghc/manifest.json" >&2; exit 2; fi
	@if [ ! -d "$(BUILD_ROOT)/demo-bootlib" ]; then echo "prepare-demo-producer-seeds: no snapshot; run make prepare-demo-stage first" >&2; exit 2; fi
	@set -eu; set -f; \
	FE_BIN="$(PROD_FRONTEND_BIN)"; \
	FE_SHA=$$("$(PYTHON)" -c 'import hashlib,sys; print(hashlib.sha256(open(sys.argv[1],"rb").read()).hexdigest())' "$$FE_BIN"); \
	ORACLE="$(PROD_ORACLE_ROOT)"; \
	if [ -z "$$ORACLE" ]; then ORACLE=$$($(PYTHON) -c 'import json; print(json.load(open("artifacts/native-ghc/manifest.json"))["nix_output_path"])'); fi; \
	case "$$ORACLE" in /nix/store/?*) ;; *) echo "prepare-demo-producer-seeds: oracle is not a store path: $$ORACLE" >&2; exit 2;; esac; \
	case "$$ORACLE" in /nix/store/*/*) echo "prepare-demo-producer-seeds: oracle is not a top-level root: $$ORACLE" >&2; exit 2;; esac; \
	if [ ! -d "$$ORACLE" ]; then echo "prepare-demo-producer-seeds: oracle root is missing: $$ORACLE" >&2; exit 2; fi; \
	FE_ROOT="$(PROD_FRONTEND_ROOT)"; \
	if [ -z "$$FE_ROOT" ]; then \
	  if [ -L "$(BUILD_ROOT)/frontend" ]; then FE_ROOT=$$(readlink "$(BUILD_ROOT)/frontend"); \
	  else echo "prepare-demo-producer-seeds: $(BUILD_ROOT)/frontend is not a Nix store symlink; pass PROD_FRONTEND_ROOT=<store root>, or migrate a standalone frontend with migrate-830-producer-seeds" >&2; exit 2; fi; \
	fi; \
	case "$$FE_ROOT" in /nix/store/?*) ;; *) echo "prepare-demo-producer-seeds: frontend root is not a store path: $$FE_ROOT" >&2; exit 2;; esac; \
	case "$$FE_ROOT" in /nix/store/*/*) echo "prepare-demo-producer-seeds: frontend root is not a top-level root: $$FE_ROOT" >&2; exit 2;; esac; \
	PROD_ROOTS=$$(printf '%s\n' "$$FE_ROOT" "$$ORACLE" | LC_ALL=C sort -u | tr '\n' ' '); \
	"$(PYTHON)" scripts/emit_frontend_producer_seeds.py \
	  --frontend "$$FE_BIN" --frontend-sha "$$FE_SHA" --roots $$PROD_ROOTS \
	  --out "$(BUILD_ROOT)/demo-bootlib/frontend-producer-seeds.txt"; \
	"$(PYTHON)" scripts/emit_frontend_producer_seeds.py --validate "$(BUILD_ROOT)/demo-bootlib/frontend-producer-seeds.txt"; \
	echo "prepare-demo-producer-seeds: wrote $(BUILD_ROOT)/demo-bootlib/frontend-producer-seeds.txt"
.PHONY: migrate-830-producer-seeds
migrate-830-producer-seeds: ## Emit a producer seed record for a retained standalone (non-Nix) frontend from explicit accepted receipt paths (no defaults, no guessing): FRONTEND830=<binary> ORACLE830=<store root> OUT830=<record>. Records the actual oracle seed only.
	@if [ -z "$(FRONTEND830)" ]; then echo "migrate-830-producer-seeds: FRONTEND830=<retained standalone frontend binary> is required" >&2; exit 2; fi
	@if [ -z "$(ORACLE830)" ]; then echo "migrate-830-producer-seeds: ORACLE830=<accepted oracle store root> is required (Root supplies it from the accepted build receipts)" >&2; exit 2; fi
	@if [ -z "$(OUT830)" ]; then echo "migrate-830-producer-seeds: OUT830=<record path to write> is required" >&2; exit 2; fi
	@set -eu; set -f; \
	if [ ! -f "$(FRONTEND830)" ]; then echo "migrate-830-producer-seeds: frontend binary is missing: $(FRONTEND830)" >&2; exit 2; fi; \
	case "$(ORACLE830)" in /nix/store/?*) ;; *) echo "migrate-830-producer-seeds: oracle is not a store path: $(ORACLE830)" >&2; exit 2;; esac; \
	case "$(ORACLE830)" in /nix/store/*/*) echo "migrate-830-producer-seeds: oracle is not a top-level root: $(ORACLE830)" >&2; exit 2;; esac; \
	if [ ! -d "$(ORACLE830)" ]; then echo "migrate-830-producer-seeds: oracle root is missing: $(ORACLE830)" >&2; exit 2; fi; \
	FE_SHA=$$("$(PYTHON)" -c 'import hashlib,sys; print(hashlib.sha256(open(sys.argv[1],"rb").read()).hexdigest())' "$(FRONTEND830)"); \
	"$(PYTHON)" scripts/emit_frontend_producer_seeds.py \
	  --frontend "$(FRONTEND830)" --frontend-sha "$$FE_SHA" --roots "$(ORACLE830)" \
	  --out "$(OUT830)"; \
	"$(PYTHON)" scripts/emit_frontend_producer_seeds.py --validate "$(OUT830)"; \
	echo "migrate-830-producer-seeds: wrote $(OUT830) (actual oracle seed only, no Nix frontend output)"
prepare-demo-stage: ## Stage demo inputs from the existing BUILD_ROOT (no rebuild; caller records reuse bindings) and emit the producer record when the default frontend is present
	@if [ ! -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" ]; then echo "prepare-demo: missing $(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend (explicit setup when missing: make frontend)" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" ] || [ ! -f "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" ]; then echo "prepare-demo: missing jars under $(BUILD_ROOT)/jvm" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" ]; then echo "prepare-demo: missing $(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" >&2; exit 2; fi
	@if [ -n "$(DEMO_SNAPSHOT_FROM)" ]; then \
	  if [ ! -f "$(DEMO_SNAPSHOT_FROM)/bootlib.index.json" ] || [ ! -d "$(DEMO_SNAPSHOT_FROM)/docs" ]; then echo "prepare-demo: DEMO_SNAPSHOT_FROM=$(DEMO_SNAPSHOT_FROM) lacks bootlib.index.json/docs" >&2; exit 2; fi; \
	else \
	  if [ ! -f "$(DEMO_BOOTLIB_SEED_LIST)" ]; then echo "prepare-demo: missing seed list $(DEMO_BOOTLIB_SEED_LIST)" >&2; exit 2; fi; \
	fi
	@if [ -z "$${JAVA_HOME:-}" ] || [ ! -x "$$JAVA_HOME/bin/java" ]; then echo "prepare-demo: JAVA_HOME must name a JDK with bin/java" >&2; exit 2; fi
	@set -eu; \
	SNAP="$(BUILD_ROOT)/demo-bootlib"; rm -rf "$$SNAP"; mkdir -p "$$SNAP"; \
	GHC_VER=$$("$(PINNED_GHC)" --numeric-version); \
	JSON_VER=$$($(PYTHON) -c 'import importlib.metadata; print(importlib.metadata.version("jsonschema"))'); \
	echo "prepare-demo: REUSE qualified frontend $$(shasum -a 256 $(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend | cut -d' ' -f1) (no rebuild; explicit setup when missing: make frontend)"; \
	if [ -n "$(DEMO_SNAPSHOT_FROM)" ]; then \
	  echo "prepare-demo: REUSE accepted snapshot $(DEMO_SNAPSHOT_FROM) (copy-integrity hash check only; library validation inherited)"; \
	  cp "$(DEMO_SNAPSHOT_FROM)/bootlib.index.json" "$$SNAP/bootlib.index.json"; \
	  cp -R "$(DEMO_SNAPSHOT_FROM)/docs" "$$SNAP/docs"; \
	  if [ -f "$(DEMO_SNAPSHOT_FROM)/validation-receipt.json" ]; then \
	    cp "$(DEMO_SNAPSHOT_FROM)/validation-receipt.json" "$$SNAP/validation-receipt.json"; \
	    echo "prepare-demo: carried validation receipt along (driver re-checks it per compile)"; \
	  else \
	    echo "prepare-demo: no carried receipt; compiles will fully validate until one is minted"; \
	  fi; \
	  { echo "snapshot_from=$(DEMO_SNAPSHOT_FROM)"; \
	    echo "index_sha256=$$(shasum -a 256 "$$SNAP/bootlib.index.json" | cut -d' ' -f1)"; } > "$$SNAP/reuse.txt"; \
	  $(PYTHON) scripts/demo_bootlib_index.py validate --index "$$SNAP/bootlib.index.json"; \
	else \
	  LIB_LIST="$$SNAP/seed-lib-docs.txt"; grep -v '/Main\.jstg\.json$$' "$(DEMO_BOOTLIB_SEED_LIST)" > "$$LIB_LIST"; \
	  BASE_N=$$(wc -l < "$$LIB_LIST" | tr -d ' '); \
	  if [ "$$BASE_N" != "204" ]; then echo "prepare-demo: base library count drift: want 204, got $$BASE_N" >&2; exit 2; fi; \
	  for f in GHC.Internal.System.Environment.jstg.json GHC.Internal.System.Environment.ExecutablePath.jstg.json GHC.Internal.System.Exit.jstg.json; do \
	    if [ ! -f "$(DEMO_EXTRA_DOCS_DIR)/$$f" ]; then echo "prepare-demo: missing extra $$f" >&2; exit 2; fi; \
	    echo "$(DEMO_EXTRA_DOCS_DIR)/$$f" >> "$$LIB_LIST"; \
	  done; \
	  [ "$$(shasum -a 256 "$(DEMO_EXTRA_DOCS_DIR)/GHC.Internal.System.Environment.jstg.json" | cut -d' ' -f1)" = "b90ef29f8d4b5f08d298b40bbb39ec7bbefcacbc4af66462e437219f16225c0f" ] || { echo "prepare-demo: Environment extra sha drift" >&2; exit 2; }; \
	  [ "$$(shasum -a 256 "$(DEMO_EXTRA_DOCS_DIR)/GHC.Internal.System.Environment.ExecutablePath.jstg.json" | cut -d' ' -f1)" = "2a6d0348990f230d9102279250d64bd7db60dc0ffa35c5e4c7f66dba35d83bc2" ] || { echo "prepare-demo: ExecutablePath extra sha drift" >&2; exit 2; }; \
	  [ "$$(shasum -a 256 "$(DEMO_EXTRA_DOCS_DIR)/GHC.Internal.System.Exit.jstg.json" | cut -d' ' -f1)" = "c9a76d3d416a67166db888f20321d61bf4d52f47bf331f43964ede9e431842f7" ] || { echo "prepare-demo: Exit extra sha drift" >&2; exit 2; }; \
	  LIB_N=$$(wc -l < "$$LIB_LIST" | tr -d ' '); \
	  if [ "$$LIB_N" != "207" ]; then echo "prepare-demo: library count drift: want 207, got $$LIB_N" >&2; exit 2; fi; \
	  echo "prepare-demo: seed $$(wc -l < "$(DEMO_BOOTLIB_SEED_LIST)" | tr -d ' ') docs, base 204 + 3 verified O1 extras = 207 library docs (Main program docs filtered by name; the index tool still refuses any by content)"; \
	  $(PYTHON) scripts/demo_bootlib_index.py build --docs-list "$$LIB_LIST" --snapshot-dir "$$SNAP" --ghc-version "$$GHC_VER" --ghc-src "$(GHC_PINNED_SRC)" --frontend "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" --jstg-abi "$(DEMO_JSTG_ABI)" --out "$$SNAP/bootlib.index.json"; \
	  $(PYTHON) scripts/demo_bootlib_index.py validate --index "$$SNAP/bootlib.index.json"; \
	  { echo "snapshot_from="; \
	    echo "seed_list=$(DEMO_BOOTLIB_SEED_LIST) sha256=$$(shasum -a 256 "$(DEMO_BOOTLIB_SEED_LIST)" | cut -d' ' -f1)"; \
	    echo "lib_list_filter=grep -v '/Main\.jstg\.json$$' lib_list_sha256=$$(shasum -a 256 "$$SNAP/seed-lib-docs.txt" | cut -d' ' -f1)"; \
	    echo "index_sha256=$$(shasum -a 256 "$$SNAP/bootlib.index.json" | cut -d' ' -f1)"; } > "$$SNAP/reuse.txt"; \
	fi; \
	case "$$JAVA_HOME" in /*) ;; *) echo "prepare-demo: JAVA_HOME must be absolute" >&2; exit 2;; esac; \
	echo "$$JAVA_HOME" > "$$SNAP/jdk-home.txt"; \
	JAVA_LINE=$$("$$JAVA_HOME/bin/java" -version 2>&1 | head -1); \
	VPP="$$($(PYTHON) -c 'import site,os; print(":".join(p for p in site.getsitepackages() if os.path.isdir(p)))')"; \
	for p in $$(echo "$${PYTHONPATH:-}" | tr ':' ' '); do case "$$p" in /nix/store/*) VPP="$$VPP:$$p";; *) echo "prepare-demo: ignoring non-store PYTHONPATH entry $$p";; esac; done; \
	echo "$$VPP" > "$$SNAP/validator-pythonpath.txt"; \
	PY_ABS=$$(command -v $(PYTHON)); case "$$PY_ABS" in /*) ;; *) echo "prepare-demo: cannot resolve absolute $(PYTHON)" >&2; exit 2;; esac; \
	env -i PATH=/usr/bin:/bin PYTHONPATH="$$VPP" "$$PY_ABS" -c "import jsonschema" || { echo "prepare-demo: validator python cannot import jsonschema" >&2; exit 2; }; \
	$(MAKE) prepare-demo-tools; \
	STAGE="$(BUILD_ROOT)/demo-stage"; rm -rf "$$STAGE"; mkdir -p "$$STAGE"; \
	ASSET_LINE=$$(sh scripts/build_native_assets.sh --out "$$STAGE/native-build" | grep '^ASSET '); \
	ASSET_PATH=$$(echo "$$ASSET_LINE" | sed 's/.*path=\([^ ]*\).*/\1/'); \
	ASSET_SHA=$$(echo "$$ASSET_LINE" | sed 's/.*sha256=\([0-9a-f]*\).*/\1/'); \
	ASSET_KEY=$$(basename $$(dirname "$$ASSET_PATH")); \
	ASSET_FILE=$$(basename "$$ASSET_PATH"); \
	mkdir -p "$$STAGE/nativedir/native/$$ASSET_KEY"; \
	cp "$$ASSET_PATH" "$$STAGE/nativedir/native/$$ASSET_KEY/$$ASSET_FILE"; \
	printf '{"schema":1,"assets":[{"path":"native/%s/%s","sha256":"%s","role":"signal"}]}' "$$ASSET_KEY" "$$ASSET_FILE" "$$ASSET_SHA" > "$$STAGE/nativedir/native.json"; \
	mkdir -p "$$STAGE/licenses/ghcjvm" "$$STAGE/licenses/bcprov-jdk18on-1.83" "$$STAGE/licenses/ghc-9.14"; \
	cp LICENSE "$$STAGE/licenses/ghcjvm/LICENSE"; \
	cp nix/bcprov-1.83.LICENSE.txt "$$STAGE/licenses/bcprov-jdk18on-1.83/LICENSE.txt"; \
	for f in LICENSE libraries/base/LICENSE libraries/ghc-internal/LICENSE libraries/ghc-prim/LICENSE libraries/ghc-bignum/LICENSE; do \
	  d="$$STAGE/licenses/ghc-9.14/$$(dirname $$f)"; mkdir -p "$$d"; cp "$(GHC_PINNED_SRC)/$$f" "$$d/"; \
	done; \
	{ echo "# Bundled license texts (build-time copies; the runtime jar needs no store path)"; \
	  echo "# ghcjvm/LICENSE: Apache-2.0 (this repository)"; \
	  echo "# bcprov-jdk18on-1.83/LICENSE.txt: Bouncy Castle MIT-style (see text)"; \
	  echo "# ghc-9.14/*: GHC libraries BSD-3-Clause (see texts)"; \
	  echo "# Pinned GHC source: $(GHC_PINNED_SRC)"; \
	  (cd "$$STAGE/licenses" && shasum -a 256 $$(find . -type f ! -name 'README.md' | sort)); } > "$$STAGE/licenses/README.md"; \
	{ echo "frontend=$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend sha256=$$(shasum -a 256 $(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend | cut -d' ' -f1)"; \
	  echo "ghc=$(PINNED_GHC) version=$$GHC_VER"; \
	  echo "ghc_src=$(GHC_PINNED_SRC)"; \
	  echo "jstg_abi=$(DEMO_JSTG_ABI)"; \
	  echo "validator_python=$(PYTHON) jsonschema=$$JSON_VER"; \
	  echo "compiler_jar_sha256=$$(shasum -a 256 $(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar | cut -d' ' -f1)"; \
	  echo "rts_jar_sha256=$$(shasum -a 256 $(BUILD_ROOT)/jvm/ghc-jvm-rts.jar | cut -d' ' -f1)"; \
	  echo "bcprov_jar_sha256=$$(shasum -a 256 $(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar | cut -d' ' -f1)"; \
	  echo "jdk_home=$$JAVA_HOME ($$JAVA_LINE)"; \
	  cat "$$SNAP/reuse.txt"; } > "$$SNAP/provenance.txt"; \
	echo "prepare-demo: snapshot $$SNAP + stage $$STAGE ready"; \
	if [ -L "$(BUILD_ROOT)/frontend" ] || [ -n "$(PROD_FRONTEND_ROOT)" ]; then \
	  $(MAKE) prepare-demo-producer-seeds BUILD_ROOT="$(BUILD_ROOT)"; \
	else \
	  echo "prepare-demo-stage: no Nix frontend symlink (and no PROD_FRONTEND_ROOT override): snapshot has no producer record; emit explicitly with PROD_* overrides or migrate-830-producer-seeds" >&2; \
	fi

.PHONY: prepare-boot-archive prepare-boot-archive-data
prepare-boot-archive: prepare-boot-archive-data ## SETUP ONLY (heavy, Root window): build boot archive data and mint its temporary setup validation receipt; ordinary compiles reuse installed artifacts.
	@set -eu; \
	OUT="$(BUILD_ROOT)/boot-archive"; \
	RECEIPT_SHA=$$(cat "$$OUT/boot-archive-producer-receipt.sha256"); \
	MINT_TMP="$(BUILD_ROOT)/boot-receipt-prefix"; if [ -d "$$MINT_TMP" ]; then chmod -R u+w "$$MINT_TMP"; rm -rf "$$MINT_TMP"; fi; \
	$(MAKE) install-demo-resources PREFIX="$$MINT_TMP"; \
	$(MAKE) supervisor-build; \
	SHA_BIN=$$(command -v sha256sum); \
	case "$$SHA_BIN" in /nix/store/*) ;; *) echo "prepare-boot-archive: sha256sum is not the pinned Nix coreutils: $$SHA_BIN" >&2; exit 2;; esac; \
	install -m 755 "$(SUPERVISOR_BIN_DEFAULT)" "$$MINT_TMP/libexec/ghc-jvm/supervisor"; \
	printf '%s\n' "$$MINT_TMP/libexec/ghc-jvm/supervisor" > "$$MINT_TMP/libexec/ghc-jvm/supervisor-path.txt"; \
	printf '%s\n' "$$SHA_BIN" > "$$MINT_TMP/libexec/ghc-jvm/sha256sum-path.txt"; \
	$(MAKE) install-tool-runtime-roots PREFIX="$$MINT_TMP"; \
	$(MAKE) boot-native-mint-build; \
	timeout -k 60 1800 "$(BUILD_ROOT)/native-cli/bin/boot-native-mint" +RTS -A32M -RTS --home "$$MINT_TMP" --java "$$JAVA_HOME/bin/java" --supervisor "$(SUPERVISOR_BIN_DEFAULT)" --sha256sum "$$SHA_BIN" --out "$$OUT"; \
	if [ ! -f "$$OUT/boot-native-receipt.json" ] || [ ! -f "$$OUT/boot-native-receipt.json.sha256" ]; then echo "prepare-boot-archive: native receipt mint left no receipt; refusing" >&2; exit 2; fi; \
	if [ -d "$$MINT_TMP" ]; then chmod -R u+w "$$MINT_TMP"; rm -rf "$$MINT_TMP"; fi; \
	echo "prepare-boot-archive: wrote $$OUT (archive + manifest + sha records; producer receipt $$RECEIPT_SHA; native receipt + sha)"

# Refreshing a final native installation uses this data-only operation, then
# install-native-command-mint-receipt against that final prefix. No temporary
# prefix's validation receipt is claimed or substituted for final validation.
prepare-boot-archive-data: ## SETUP ONLY (heavy, Root window): build the boot archive, manifest and exact producer records; leaves native validation to the final installation.
	@if [ ! -f "$(BUILD_ROOT)/demo-bootlib/bootlib.index.json" ]; then echo "prepare-boot-archive: run make prepare-demo-stage first (missing demo-bootlib/bootlib.index.json)" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" ] || [ ! -f "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" ]; then echo "prepare-boot-archive: missing compiler/rts jars under $(BUILD_ROOT)/jvm" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" ]; then echo "prepare-boot-archive: missing $(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" >&2; exit 2; fi
	@if [ -z "$${JAVA_HOME:-}" ] || [ ! -x "$$JAVA_HOME/bin/java" ]; then echo "prepare-boot-archive: JAVA_HOME must name a JDK with bin/java" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/demo-stage/nativedir/native.json" ]; then echo "prepare-boot-archive: run make prepare-demo-stage first (missing demo-stage native.json)" >&2; exit 2; fi
	@if [ ! -d "$(BUILD_ROOT)/demo-stage/licenses" ]; then echo "prepare-boot-archive: run make prepare-demo-stage first (missing demo-stage licenses)" >&2; exit 2; fi
	@set -eu; \
	SNAP="$(BUILD_ROOT)/demo-bootlib"; OUT="$(BUILD_ROOT)/boot-archive"; rm -rf "$$OUT"; mkdir -p "$$OUT"; \
	CP="$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar:$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar:$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar"; \
	DOCS=$$("$(PYTHON)" -c 'import json,os,sys; snap=sys.argv[1]; idx=json.load(open(snap+"/bootlib.index.json")); print(" ".join(p if os.path.isabs(p) else os.path.join(snap, p) for p, s in [(d["path"], d["sha256"]) for d in idx["docs"]]))' "$$SNAP"); \
	if [ -z "$$DOCS" ]; then echo "prepare-boot-archive: boot index lists no docs" >&2; exit 2; fi; \
	"$$JAVA_HOME/bin/java" -Xmx1g -cp "$$CP" ghcjvm.compiler.Main --jar "$$OUT/boot-archive.jar" $$DOCS > "$$OUT/setup-build.log" 2>&1; \
	cp "$$SNAP/bootlib.index.json" "$$OUT/bootlib.index.json"; \
	ARCH_SHA=$$(shasum -a 256 "$$OUT/boot-archive.jar" | cut -d' ' -f1); \
	INDEX_SHA=$$(shasum -a 256 "$$OUT/bootlib.index.json" | cut -d' ' -f1); \
	FRONT_SHA=$$("$(PYTHON)" -c 'import json,sys; print(json.load(open(sys.argv[1]))["profile"]["frontend_sha256"])' "$$OUT/bootlib.index.json"); \
	if [ -f "$$SNAP/bootlib.consumer.json" ]; then \
	  FRONT_SHA=$$("$(PYTHON)" -c 'import json,sys; print(json.load(open(sys.argv[1]))["consumer"]["frontend_sha256"])' "$$SNAP/bootlib.consumer.json"); \
	  echo "prepare-boot-archive: bridged setup; manifest binds the serving consumer frontend ($$FRONT_SHA), not the index producer frontend"; \
	fi; \
	FEATURE_SHA=$$(shasum -a 256 "$(BUILD_ROOT)/demo-stage/nativedir/native.json" | cut -d' ' -f1); \
	GHC_VER=$$("$(PINNED_GHC)" --numeric-version); \
	COMPILER_SHA=$$(shasum -a 256 "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" | cut -d' ' -f1); \
	RTS_SHA=$$(shasum -a 256 "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" | cut -d' ' -f1); \
	BCPROV_SHA=$$(shasum -a 256 "$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" | cut -d' ' -f1); \
	JAVA_VERSION=$$("$$JAVA_HOME/bin/java" -version 2>&1 | head -3 | tr '\n' ';'); \
	{ echo "producer reference-java-bootstrap"; \
	  echo "argv: $$JAVA_HOME/bin/java -Xmx1g -cp $$CP ghcjvm.compiler.Main --jar $$OUT/boot-archive.jar $$DOCS"; \
	  echo "archive_sha256: $$ARCH_SHA"; \
	  echo "output_bytes: $$(wc -c < "$$OUT/boot-archive.jar" | tr -d ' ')"; \
	  echo "compiler_jar_sha256: $$COMPILER_SHA"; \
	  echo "rts_jar_sha256: $$RTS_SHA"; \
	  echo "bcprov_jar_sha256: $$BCPROV_SHA"; \
	  echo "java_version: $$JAVA_VERSION"; } > "$$OUT/producer-evidence.txt"; \
	RECEIPT_SHA=$$(shasum -a 256 "$$OUT/producer-evidence.txt" | cut -d' ' -f1); \
	LIC_ARGS=""; for f in $$(cd "$(BUILD_ROOT)/demo-stage/licenses" && find . -type f | sort); do \
	  rel=$${f#./}; sha=$$(shasum -a 256 "$(BUILD_ROOT)/demo-stage/licenses/$$rel" | cut -d' ' -f1); \
	  LIC_ARGS="$$LIC_ARGS --license $$rel=$$sha"; \
	done; \
	if [ -z "$$LIC_ARGS" ]; then echo "prepare-boot-archive: license tree is empty" >&2; exit 2; fi; \
	cd "$$OUT" && "$(PYTHON)" "$(CURDIR)/scripts/emit_boot_archive_manifest.py" \
	  --index-index-json bootlib.index.json --archive boot-archive.jar \
	  --archive-sha256 "$$ARCH_SHA" --index-sha256 "$$INDEX_SHA" --frontend-sha256 "$$FRONT_SHA" \
	  --ghc-version "$$GHC_VER" --jdk-profile "jdk-25" --writer-version "boot-archiver-1" \
	  --producer "reference-java-bootstrap" --producer-receipt-sha256 "$$RECEIPT_SHA" \
	  --producer-input "compiler.jar=$$COMPILER_SHA" --producer-input "rts.jar=$$RTS_SHA" \
	  --producer-input "bcprov.jar=$$BCPROV_SHA" \
	  --feature-sha256 "$$FEATURE_SHA" $$LIC_ARGS \
	  --profile-key "source_profile=stable-ghc-9.14" --profile-key "ghc_version=9.14" \
	  --profile-key "base=4.22.0.0" --profile-key "jstg_abi=jstg-2.2-draft" \
	  --profile-key "rts_abi=ghc-jvm-rts-0.4-draft" --profile-key "jdk_profile=jdk-25" \
	  --profile-key "machine_model=jvm64" --profile-key "word_bits=64" \
	  --out boot-archive-manifest.json; \
	printf '%s\n' "$$ARCH_SHA" > "$$OUT/boot-archive.jar.sha256"; \
	printf '%s\n' "$$RECEIPT_SHA" > "$$OUT/boot-archive-producer-receipt.sha256"; \
	"$(PYTHON)" "$(CURDIR)/scripts/boot_archive_stamp.py" stamp --evidence "$$OUT/producer-evidence.txt" --closure-dir "$(BUILD_ROOT)/testsuite-closure"; \
	echo "prepare-boot-archive-data: wrote $$OUT (archive + manifest + producer SHA records; no native validation receipt)"

.PHONY: native-install-resource-layout-check
native-install-resource-layout-check: ## Test public installer recipes with tiny version-only fixtures (no compiler/JVM or real runtime-root query)
	@timeout -k 5 30 "$(PYTHON)" -B tests/test_native_install_resource_layout.py -v

.PHONY: boot-archive-setup-check
boot-archive-setup-check: ## Pure setup-manifest emitter checks (stdlib Python only; no GHC/JVM/builds)
	@"$(PYTHON)" -B -m py_compile scripts/emit_boot_archive_manifest.py tests/e2e/test_boot_archive_manifest_emit.py
	@timeout -k 10 120 "$(PYTHON)" -B tests/e2e/test_boot_archive_manifest_emit.py

.PHONY: testsuite-closure-stamp boot-archive-stamp-check
testsuite-closure-stamp: ## Stamp the testsuite-closure freshness marker for the current compiler+RTS (stdlib Python only; no JVM/builds)
	"$(PYTHON)" "$(CURDIR)/scripts/boot_archive_stamp.py" stamp --evidence "$(BUILD_ROOT)/boot-archive/producer-evidence.txt" --closure-dir "$(BUILD_ROOT)/testsuite-closure"

boot-archive-stamp-check: ## Report boot-archive/testsuite-closure freshness vs current compiler+RTS digests (stdlib Python only; no JVM/builds)
	"$(PYTHON)" "$(CURDIR)/scripts/boot_archive_stamp.py" check --evidence "$(BUILD_ROOT)/boot-archive/producer-evidence.txt" --closure-dir "$(BUILD_ROOT)/testsuite-closure"

.PHONY: native-boot-native-receipt-check-build
.NOTPARALLEL: native-boot-native-receipt-check-build
native-boot-native-receipt-check-build: ## Strict single-job build of the persisted native receipt format check (gate closure plus installed-resources; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootnativereceiptcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootnative-receipt-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package directory -package filepath -package text -package unix \
	  -inative-hs/boot-validation -inative-hs/installed-resources -inative-hs/jstg-input -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-native-receipt-check \
	  native-hs/boot-validation/BootNativeReceiptCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-native-receipt-check"

.PHONY: native-boot-native-receipt-check
native-boot-native-receipt-check: native-boot-native-receipt-check-build ## Focused native receipt format legs (exact keys, refusal classes, reuse predicate; no builds beyond the check binary, no JVM)
	@timeout -k 10 120 "$(BUILD_ROOT)/native-cli/bin/boot-native-receipt-check"

# BOOT_PRODUCER_FRONTEND names the actual producer frontend binary the
# consumer record bridges from (explicit, never defaulted from the build:
# the producer is a historical artifact, not the current build output).
BOOT_PRODUCER_FRONTEND ?= /Users/angerman/Projects/zw3rk/jvm-ghc-wt-0028-standalone-adopt/.build/frontend/bin/ghc-jvm-frontend
.PHONY: boot-consumer-record-check
boot-consumer-record-check: ## Strict audit of the snapshot producer/consumer bridge record (stdlib Python only; grammar plus live SHA/row cross-checks, no builds)
	@if [ ! -f "$(BUILD_ROOT)/demo-bootlib/bootlib.consumer.json" ]; then echo "boot-consumer-record-check: no $(BUILD_ROOT)/demo-bootlib/bootlib.consumer.json" >&2; exit 2; fi
	@timeout -k 10 120 "$(PYTHON)" -B scripts/emit_boot_consumer_record.py --validate "$(BUILD_ROOT)/demo-bootlib/bootlib.consumer.json"
	@timeout -k 10 300 "$(PYTHON)" -B scripts/emit_boot_consumer_record.py --audit --snapshot-dir "$(BUILD_ROOT)/demo-bootlib" --record "$(BUILD_ROOT)/demo-bootlib/bootlib.consumer.json" --producer-frontend "$(BOOT_PRODUCER_FRONTEND)" --consumer-frontend "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"

install-demo-resources: ## Copy prepared compiler/frontend/boot/native resources to PREFIX without a driver or legacy Python assets (no builds)
	@if [ -z "$(PREFIX)" ]; then echo "install-demo-resources: PREFIX=<dir> is required" >&2; exit 2; fi
	@if [ ! -f "$(BUILD_ROOT)/demo-bootlib/bootlib.index.json" ]; then echo "install-demo-resources: run make prepare-demo first" >&2; exit 2; fi
	@set -eu; \
	P="$(PREFIX)"; mkdir -p "$$P/bin" "$$P/libexec/ghc-jvm" "$$P/share/ghc-jvm"; \
	mkdir -p "$$P/libexec/ghc-jvm/schemas"; cp schemas/jstg-v2.schema.json "$$P/libexec/ghc-jvm/schemas/"; \
	cp "$(BUILD_ROOT)/demo-bootlib/jdk-home.txt" "$$P/libexec/ghc-jvm/jdk-home.txt"; \
	if [ ! -f "$(BUILD_ROOT)/demo-bootlib/frontend-tools-path.txt" ]; then echo "install-demo-resources: no frontend-tools record; run prepare-demo-tools" >&2; exit 2; fi; \
	cp "$(BUILD_ROOT)/demo-bootlib/frontend-tools-path.txt" "$$P/libexec/ghc-jvm/frontend-tools-path.txt"; \
	if [ ! -f "$(BUILD_ROOT)/demo-bootlib/frontend-producer-seeds.txt" ]; then echo "install-demo-resources: no frontend-producer-seeds record; run make prepare-demo-producer-seeds" >&2; exit 2; fi; \
	cp "$(BUILD_ROOT)/demo-bootlib/frontend-producer-seeds.txt" "$$P/libexec/ghc-jvm/frontend-producer-seeds.txt"; \
	rm -rf "$$P/libexec/ghc-jvm/frontend"; cp -RL "$(BUILD_ROOT)/frontend" "$$P/libexec/ghc-jvm/frontend"; \
	mkdir -p "$$P/libexec/ghc-jvm/jvm" "$$P/libexec/ghc-jvm/deps"; \
	cp "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" "$(BUILD_ROOT)/jvm/ghc-jvm-validator.jar" "$$P/libexec/ghc-jvm/jvm/"; \
	rm -rf "$$P/libexec/ghc-jvm/jvm/rts"; cp -R "$(BUILD_ROOT)/jvm/rts" "$$P/libexec/ghc-jvm/jvm/rts"; \
	cp "$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" "$$P/libexec/ghc-jvm/deps/"; \
	rm -rf "$$P/libexec/ghc-jvm/native" "$$P/libexec/ghc-jvm/licenses"; \
	cp -R "$(BUILD_ROOT)/demo-stage/nativedir" "$$P/libexec/ghc-jvm/native"; \
	cp -R "$(BUILD_ROOT)/demo-stage/licenses" "$$P/libexec/ghc-jvm/licenses"; \
	rm -rf "$$P/share/ghc-jvm/docs" "$$P/share/ghc-jvm/bootlib.index.json" "$$P/share/ghc-jvm/provenance.txt"; \
	cp -R "$(BUILD_ROOT)/demo-bootlib/docs" "$$P/share/ghc-jvm/docs"; \
	cp "$(BUILD_ROOT)/demo-bootlib/bootlib.index.json" "$(BUILD_ROOT)/demo-bootlib/provenance.txt" "$$P/share/ghc-jvm/"; \
	if [ -f "$(BUILD_ROOT)/demo-bootlib/validation-receipt.json" ]; then \
	  cp "$(BUILD_ROOT)/demo-bootlib/validation-receipt.json" "$$P/share/ghc-jvm/validation-receipt.json"; \
	else \
	  echo "install-demo-resources: no validation receipt; run a full prepare-demo-stage first (compiles would revalidate everything)" >&2; exit 2; \
	fi; \
	if [ -f "$(BUILD_ROOT)/demo-bootlib/bootlib.consumer.json" ]; then \
	  cp "$(BUILD_ROOT)/demo-bootlib/bootlib.consumer.json" "$$P/share/ghc-jvm/bootlib.consumer.json"; \
	  echo "install-demo-resources: installed producer/consumer bridge record"; \
	else \
	  echo "install-demo-resources: no producer/consumer bridge record (single-frontend snapshot)"; \
	fi; \
	if [ -f "$(BUILD_ROOT)/boot-archive/boot-archive.jar" ]; then \
	  for f in boot-archive.jar boot-archive.jar.sha256 boot-archive-manifest.json boot-archive-producer-receipt.sha256; do \
	    if [ ! -f "$(BUILD_ROOT)/boot-archive/$$f" ]; then echo "install-demo-resources: incomplete bound boot archive ($$f missing); run make prepare-boot-archive" >&2; exit 2; fi; \
	    cp "$(BUILD_ROOT)/boot-archive/$$f" "$$P/share/ghc-jvm/"; \
	  done; \
	  echo "install-demo-resources: installed bound boot archive (manifest + sha records)"; \
	else \
	  echo "install-demo-resources: no bound boot archive (make prepare-boot-archive not run); ordinary compile owns boot docs"; \
	fi; \
	if [ -f "$(BUILD_ROOT)/boot-archive/boot-native-receipt.json" ]; then \
	  for f in boot-native-receipt.json boot-native-receipt.json.sha256; do \
	    if [ ! -f "$(BUILD_ROOT)/boot-archive/$$f" ]; then echo "install-demo-resources: incomplete bound native receipt ($$f missing); run make prepare-boot-archive" >&2; exit 2; fi; \
	    cp "$(BUILD_ROOT)/boot-archive/$$f" "$$P/share/ghc-jvm/"; \
	  done; \
	  echo "install-demo-resources: installed bound native receipt (installer-owned validated reuse; missing or drifting receipts fall back to full validation)"; \
	else \
	  echo "install-demo-resources: no bound native receipt (make prepare-boot-archive not run); compiles will fully validate"; \
	fi; \
	TOOLS_DIR=$$(cat "$(BUILD_ROOT)/demo-bootlib/frontend-tools-path.txt"); \
	"$$TOOLS_DIR/clang" --version > /dev/null 2>&1 || { echo "install-demo-resources: recorded clang not runnable: $$TOOLS_DIR/clang" >&2; exit 2; }; \
	CLANG_VER=$$("$$TOOLS_DIR/clang" --version 2>&1 | head -1); \
	{ echo "install_prefix=$$P"; echo "install_utc=$$(date -u +%Y-%m-%dT%H:%M:%SZ)"; echo "frontend_tools=$$TOOLS_DIR ($$CLANG_VER)"; } >> "$$P/share/ghc-jvm/provenance.txt"; \
	echo "install-demo-resources: installed to $$P"

install-demo: validator-build-fast ## Install jvm-unknown-java25-ghc (Java launcher) to PREFIX=<dir> (outside the checkout)
	@if [ -z "$(PREFIX)" ]; then echo "install-demo: PREFIX=<dir> is required" >&2; exit 2; fi
	@if [ ! -f scripts/jvm_unknown_java25_ghc.py ]; then echo "install-demo: missing scripts/jvm_unknown_java25_ghc.py" >&2; exit 2; fi
	@$(MAKE) install-demo-resources PREFIX="$(PREFIX)"
	@set -eu; \
	P="$(PREFIX)"; mkdir -p "$$P/bin" "$$P/libexec/ghc-jvm" "$$P/share/ghc-jvm"; \
	install -m 755 scripts/jvm_unknown_java25_ghc.py "$$P/bin/jvm-unknown-java25-ghc-legacy-py"; \
	PYBIN=$$(command -v "$(PYTHON)"); \
	case "$$PYBIN" in /*) ;; *) echo "install-demo: cannot resolve absolute python for $(PYTHON)" >&2; exit 2;; esac; \
	{ echo "#!$$PYBIN"; tail -n +2 "$$P/bin/jvm-unknown-java25-ghc-legacy-py"; } > "$$P/bin/jvm-unknown-java25-ghc-legacy-py.new"; \
	mv "$$P/bin/jvm-unknown-java25-ghc-legacy-py.new" "$$P/bin/jvm-unknown-java25-ghc-legacy-py"; \
	chmod 755 "$$P/bin/jvm-unknown-java25-ghc-legacy-py"; \
	if [ -f scripts/jvm_java_toolchain.sh ]; then cp scripts/jvm_java_toolchain.sh "$$P/bin/jvm-unknown-java25-ghc"; chmod 755 "$$P/bin/jvm-unknown-java25-ghc"; fi; \
	cp scripts/ghc_jvm.py scripts/procgroup.py scripts/agent_env.py scripts/demo_bootlib_index.py scripts/prune_executable_metadata.py "$$P/libexec/ghc-jvm/"; \
	rm -rf "$$P/libexec/ghc-jvm/jstg2"; mkdir -p "$$P/libexec/ghc-jvm/jstg2"; \
	for f in jstg2/*.py; do case "$$f" in *test_*) continue;; *) cp "$$f" "$$P/libexec/ghc-jvm/jstg2/";; esac; done; \
	cp "$(BUILD_ROOT)/demo-bootlib/validator-pythonpath.txt" "$$P/libexec/ghc-jvm/validator-pythonpath.txt"; \
	echo "install_python=$$PYBIN" >> "$$P/share/ghc-jvm/provenance.txt"; \
	if [ -x "$$P/bin/jvm-unknown-java25-ghc" ]; then echo "install_main=jvm_java_toolchain.sh (Java launcher; no Python on this path)" >> "$$P/share/ghc-jvm/provenance.txt"; else echo "install_main=jvm-unknown-java25-ghc-legacy-py (Python wrapper; Java launcher source absent)" >> "$$P/share/ghc-jvm/provenance.txt"; fi; \
	if [ -x "$$P/bin/jvm-unknown-java25-ghc" ]; then "$$P/bin/jvm-unknown-java25-ghc" --version; fi; \
	"$$P/bin/jvm-unknown-java25-ghc-legacy-py" --version; \
	echo "install-demo: installed to $$P"

install-demo-java: install-demo ## Install experimental Java-owned CLI as bin/jvm-unknown-java25-ghc-java (same PREFIX layout; legacy Python wrapper untouched)
	@if [ -z "$(PREFIX)" ]; then echo "install-demo-java: PREFIX=<dir> is required" >&2; exit 2; fi
	@set -eu; \
	P="$(PREFIX)"; \
	if [ ! -f "$$P/libexec/ghc-jvm/jdk-home.txt" ]; then echo "install-demo-java: no jdk-home.txt; run make install-demo first" >&2; exit 2; fi; \
	for j in ghc-jvm-compiler.jar ghc-jvm-rts.jar ghc-jvm-validator.jar; do \
	  if [ ! -f "$$P/libexec/ghc-jvm/jvm/$$j" ]; then echo "install-demo-java: missing $$j; run make install-demo first" >&2; exit 2; fi; \
	done; \
	if [ ! -f "$$P/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar" ]; then echo "install-demo-java: missing bcprov; run make install-demo first" >&2; exit 2; fi; \
	install -m 755 scripts/jvm_java_toolchain.sh "$$P/bin/jvm-unknown-java25-ghc-java"; \
	"$$P/bin/jvm-unknown-java25-ghc-java" --version; \
	echo "install-demo-java: installed to $$P"

# Shared GHC -i closure for the native source-to-JAR seam (driver gate +
# plan lanes). native-jar-build and boot-native-mint-build consume it so
# the receipt mint binds exactly what the gate validates; keep the two
# builds on the same closure.
NATIVE_SEAM_INCLUDES := \
 -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
 -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
 -inative-hs/proc-adapter -inative-hs/prune-stage \
 -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
 -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
 -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
 -inative-hs/resource-digest-batch \
 -inative-hs/boot-phase-timing \
 -inative-hs/boot-validation
NATIVE_JAR_BIN_DEFAULT := $(BUILD_ROOT)/native-cli/bin/jvm-unknown-java25-ghc-native
.NOTPARALLEL: install-demo-native install-native-cli install-tool-runtime-roots install-native-command supervisor-build native-jar-build native-jar-check-build native-jar-prunecheck-build native-jar-cliprunecheck-build native-word64-cast-check-build native-int64-word64-cast-check-build native-int64-arithmetic-literal-check-build native-int64-chain-check-build native-int64-equalitycase-check-build native-int64-predicate-literal-check-build native-int64-shift-check-build native-int64-shift-literal-check-build native-word64-arithmetic-literal-check-build native-word64-bit-literal-check-build native-word64-equalitycase-check-build native-word64-predicate-literal-check-build native-word64-shift-check-build native-word64-shift-literal-check-build native-int64-ordercase-check-build native-word64-ordercase-check-build native-sized-word-cast-check-build native-sized-int-cast-check-build native-int-case-tree-check-build native-word-case-tree-check-build native-int64-case-tree-check-build native-word64-case-tree-check-build native-sized-int-case-tree-check-build native-int-bit-case-tree-check-build native-word-bit-case-tree-check-build native-word64-bit-case-tree-check-build native-sized-word-case-tree-check-build native-sized-word-bit-case-tree-check-build native-sized-word-complement-check-build native-sized-word-shift-check-build native-sized-int-shift-check-build native-int-narrow-check-build native-word-narrow-check-build native-word-chain-check-build native-int8-arithmetic-check-build native-word8-arithmetic-check-build native-int16-32-arithmetic-check-build native-word16-32-arithmetic-check-build native-float-add-check-build native-double-add-check-build native-float-mul-check-build native-double-mul-check-build native-float-div-check-build native-double-div-check-build native-fp-compare-check-build native-fp-compare-emit-check-build native-fp-compare-case-check-build native-int-nontail-call-shape-check-build native-int-nontail-frame-check-build native-int-nontail-codec-check-build native-word8-predicate-check-build native-int8-predicate-check-build native-word16-32-predicate-check-build native-int16-32-predicate-check-build native-int64-arithmetic-check-build native-word64-arithmetic-check-build native-word-ordercase-check-build native-word64-bit-check-build native-int64-predicate-check-build native-word64-predicate-check-build native-int64-negate-check-build native-word64-not-check-build native-resource-digest-batch-check-build native-pipeline-timing-check-build native-canonical-depth-check-build native-prune-stage-java-check-build native-jar-autoplancheck-build native-jar-outcomecheck-build native-jar-localmodulecheck-build native-jar-clioutcomecheck-build native-plan-targetaccept-check-build native-plan-encoder-build native-plan-route-check-build native-plan-auto-check-build native-plan-auto-ast-check-build native-plan-target-lookup-check-build native-full-validation-check-build native-int-arithmetic-check-build native-int-predicate-check-build native-int-chain-check-build native-int-chain-three-check-build native-int-ordercase-check-build native-int-negate-check-build native-word-check-build native-word-complement-check-build native-word-literal-check-build native-word-cast-check-build native-schema-probe-build native-schema-probecheck-build native-schema-workcheck-build native-word-bit-check-build native-word-bit-literal-check-build native-int-bit-check-build native-int-bit-literal-check-build native-int64-to-int-check-build native-int-shift-literal-check-build native-int-shift-check-build native-word-shift-literal-check-build native-word-shift-check-build native-word-equality-check-build native-word-order-check-build native-int-arithmetic-literal-check-build native-int-complement-check-build native-int-predicate-literal-check-build native-word-predicate-literal-check-build native-int-to-int64-check-build

.PHONY: native-plan-collection-check-build native-cli-plan-pair-check-build native-plan-pair-sidecar-check-build compiler-plan-collection-check
.NOTPARALLEL: native-plan-collection-check-build native-cli-plan-pair-check-build native-plan-pair-sidecar-check-build compiler-plan-collection-check
native-plan-collection-check-build: ## Strict base-only opaque two-method collection constructor/encoding controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/plan-collection-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/plan-collection-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -inative-hs/plan-collection -inative-hs/plan-model -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix plan-collection \
	  native-hs/plan-collection/PlanCollectionCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-collection-check"

native-cli-plan-pair-check-build: ## Build the native CLI two-method opt-in parser/prechild-refusal regression with the existing CLI closure and caps; source checks only, no source-to-JAR acceptance
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/plan-pair-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/plan-pair-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-plan-pair \
	  -main-is NativeCliPlanPairCheck native-hs/native-jar-cli/NativeCliPlanPairCheck.hs \
	  native-hs/native-jar-cli/JarMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/native-cli-plan-pair-check"

native-plan-pair-sidecar-check-build: ## Strict pair-sidecar filesystem regression build; caller-owned output parent required at execution
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/pair-sidecar-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/pair-sidecar-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix pair-sidecar \
	  native-hs/native-jar-accept/SourceToJarPairSidecarCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-pair-sidecar-check"


compiler-plan-collection-check: ## Collection decode/replay/second-member refusal controls; owned PAIR_CHECK_OUTPUT_PARENT required
	@test -n "$(PAIR_CHECK_OUTPUT_PARENT)" || (echo "set PAIR_CHECK_OUTPUT_PARENT to an absolute existing caller-owned directory"; exit 2)
	@$(MAKE) --no-print-directory compiler-test-build
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.plan.PlanCollectionCheck
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.PlanCollectionGlueCheck "$(PAIR_CHECK_OUTPUT_PARENT)"

.PHONY: compiler-module-code-writer-check
compiler-module-code-writer-check: compiler-test-build ## Focused ModuleCodeWriterCheck over the hello-tail vectors (existing driver build; heavy, run batched under owned lease)
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.finished.ModuleCodeWriterCheck

.PHONY: compiler-module-stm-seq-check
compiler-module-stm-seq-check: compiler-test-build ## Focused StmSeqMethodsCheck over the STM terminal-worker vectors (existing driver build; heavy, run batched under owned lease)
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.finished.StmSeqMethodsCheck

# Extra linker input for the CAS Slice 1 Haskell parity check: OpenSSL
# libcrypto everywhere except Darwin (CommonCrypto lives in libSystem, so no
# extra flag). Never via {-# OPTIONS_GHC #-} in the source: a pragma after the
# module header is ignored and trips -Wmisplaced-pragmas under -Wall -Werror.
CAS_CRYPTO_LD := $(if $(filter Darwin,$(shell uname -s)),,-optl-lcrypto)

.PHONY: check-cas-slice1-build
check-cas-slice1-build: ## Strict single-job build of the MSTG CAS Slice 1 Haskell parity check (PINNED_GHC -Wall -Werror; base/bytestring/containers/process; separate owned obj/bin)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/casslice1check-obj"; mkdir -p "$$OUTDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package process \
	  -inative-hs/jstg-cas \
	  native-hs/jstg-cas/MstgCasHasherCheck.hs \
	  $(CAS_CRYPTO_LD) \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/mstg-cas-hasher-check"

.PHONY: check-cas-slice1
check-cas-slice1: rts-build-fast compiler-build-fast compiler-test-build-fast check-cas-slice1-build ## CAS Slice 1: Java WaveCasSlice1MstgHasherCheck plus Haskell MstgCasHasherCheck live Java==Haskell parity
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.WaveCasSlice1MstgHasherCheck
	@"$(BUILD_ROOT)/native-cli/bin/mstg-cas-hasher-check" --java-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test"

.PHONY: check-cas-slice2
check-cas-slice2: rts-build-fast compiler-build-fast compiler-test-build-fast ## CAS Slice 2: ADR 0031 Loader.check, --link-mode=cas-condy parity, 5000-mutation weak hidden-class GC unloading, and AOT byte-identity
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.cas.WaveCasSlice2CondyHotEvalCheck

.PHONY: check-cas-slice3
check-cas-slice3: rts-build-fast rts-test-build-fast ## CAS Slice 3: Info.lexicalCostCenterId (0B/Thunk), Fiber causal JFR telemetry, and pre-claim SpaceLeakDetectedEvent (default + fastRuntime)
	@java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.WaveCasSlice3CausalJfrCheck
	@java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -Dghcjvm.rts.fastRuntime=true -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.WaveCasSlice3CausalJfrCheck

.PHONY: rts-nofib-fiber-stack-fast-check
rts-nofib-fiber-stack-fast-check: rts-build-fast rts-test-build-fast ## WO-NOFIB-FIBER-STACK-FAST: Fiber reserve/pop/special-push + Pap.enterFromStack regression (default + fastRuntime)
	@java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.NofibFiberStackFastCheck
	@java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -Dghcjvm.fastRuntime=true -Dghcjvm.rts.fastRuntime=true -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.NofibFiberStackFastCheck

.PHONY: compiler-wave26b-check
compiler-wave26b-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Wave 26B: allocation-free 1-2 limb BigNat div/mod differential, mega-switch cold-arm outlining, suspend/unwind (heavy, run batched under owned lease)
	@java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave26BBigNatDivAndMethodSplitCheck

SCHEDULING_ENVELOPE ?=
.PHONY: compiler-module-scheduling-envelope-check
compiler-module-scheduling-envelope-check: compiler-test-build ## Actual 31-method scheduling envelope positive/refusal regression (requires SCHEDULING_ENVELOPE; heavy, run batched under owned lease)
	@test -n "$(SCHEDULING_ENVELOPE)" || (echo "compiler-module-scheduling-envelope-check: set SCHEDULING_ENVELOPE to the actual native scheduling envelope JSON" >&2; exit 2)
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.finished.ModuleCodeWriterCheck --native-scheduling-envelope "$(SCHEDULING_ENVELOPE)"

SCHEDULING_CAPTURED_JSTG ?=
.PHONY: native-scheduling-captured-check-build
native-scheduling-captured-check-build: ## Build-only: compile the strict captured-scheduling check (no capture execution; use native-scheduling-captured-check to run)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/scheduling-captured-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/scheduling-captured-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleSchedulingCapturedCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/scheduling-captured-check"

.PHONY: native-scheduling-captured-check
native-scheduling-captured-check: native-scheduling-captured-check-build ## Run the strict captured-scheduling check against the real admitted capture (requires SCHEDULING_CAPTURED_JSTG)
	@test -n "$(SCHEDULING_CAPTURED_JSTG)" || { echo "native-scheduling-captured-check: set SCHEDULING_CAPTURED_JSTG to the admitted captured Main.jstg.json" >&2; exit 2; }
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/scheduling-captured-check" "$(SCHEDULING_CAPTURED_JSTG)" +RTS -M384m -RTS

.PHONY: check-cas-slice4-build check-cas-slice4
check-cas-slice4-build: ## Build the Slice 4 Core semantic-hash acceptance check (pinned GHC 9.14, -O1 -Wall -Werror)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/core-sem-cas-obj"; mkdir -p "$$OUTDIR" "$(BUILD_ROOT)/core-sem-cas/bin"; \
	CRYPTO=""; if [ "$$(uname -s)" = "Linux" ]; then CRYPTO="-lcrypto"; fi; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -O1 -Wall -Werror -package ghc \
	  -inative-hs/core-sem-cas \
	  native-hs/core-sem-cas/CoreSemHasherCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/core-sem-cas/bin/core-sem-hasher-check" $$CRYPTO

check-cas-slice4: check-cas-slice4-build ## Run the Slice 4 Core semantic-hash acceptance check (8/8, exit nonzero on failure)
	@timeout -k 10 600 "$(BUILD_ROOT)/core-sem-cas/bin/core-sem-hasher-check"

.PHONY: check-llvm-bitcode-build
check-llvm-bitcode-build: ## Build-only: LLVM bitcode writer/driver/phase-A checks (no execution)
	@mkdir -p "$(BUILD_ROOT)/llvm-bitcode-check/bin" "$(BUILD_ROOT)/llvm-bitcode-check/obj-writer" "$(BUILD_ROOT)/llvm-bitcode-check/obj-driver" "$(BUILD_ROOT)/llvm-bitcode-check/obj-check"
	@$(PINNED_GHC) -O1 -Wall -Werror -outputdir "$(BUILD_ROOT)/llvm-bitcode-check/obj-writer" -inative-hs/llvm-bitcode --make native-hs/llvm-bitcode/LlvmBitcodeWriterCheck.hs -o "$(BUILD_ROOT)/llvm-bitcode-check/bin/LlvmBitcodeWriterCheck"
	@$(PINNED_GHC) -O1 -Wall -Werror -package ghc -outputdir "$(BUILD_ROOT)/llvm-bitcode-check/obj-driver" -inative-hs/llvm-bitcode --make native-hs/llvm-bitcode/LlvmBitcodeDriver.hs -o "$(BUILD_ROOT)/llvm-bitcode-check/bin/llvm-bitcode-driver"
	@$(PINNED_GHC) -O1 -Wall -Werror -outputdir "$(BUILD_ROOT)/llvm-bitcode-check/obj-check" --make native-hs/llvm-bitcode/CmmLlvmToBitcodeCheck.hs -o "$(BUILD_ROOT)/llvm-bitcode-check/bin/CmmLlvmToBitcodeCheck"

.PHONY: canonical-multibackend-build
canonical-multibackend-build: ## Build the Track F canonical multibackend compiler (GHC -> StgToMstg -> MstgLint -> MstgOpt -> clr|wasmgc|llvm-pb)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/canonical-multibackend-obj"; DUMPDIR="$(BUILD_ROOT)/canonical-multibackend-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 1800 "$(PINNED_GHC)" --make -O1 -Wall -Werror \
	  -package ghc -package ghc-boot -package ghc-boot-th \
	  -package base -package bytestring -package containers -package directory -package filepath \
	  -inative-hs/canonical-multibackend -inative-hs/intree-mstg-driver \
	  -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge \
	  -inative-hs/cil-writer -inative-hs/wasmgc-writer -inative-hs/wasmgc-link \
	  -inative-hs/llvm-bitcode -inative-hs/llvm-proto \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/classfile-writer \
	  -inative-hs/image-writer -inative-hs/x86_64-codegen \
	  -inative-hs/jstg-cas -inative-hs/got-info-table \
	  -ifrontend/src \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix canonical-multibackend-compile \
	  native-hs/canonical-multibackend/CanonicalMultibackendCompile.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/canonical-multibackend-compile"

.PHONY: canonical-multibackend-check
canonical-multibackend-check: ## Run the canonical multibackend INV-TEST-003 guard tests (no GHC, no backend execution)
	@timeout -k 10 600 "$(PYTHON)" -B -m unittest tests.bench.test_canonical_multibackend -v

.PHONY: check-llvm-bitcode
check-llvm-bitcode: check-llvm-bitcode-build ## Run the LLVM bitcode writer oracle plus the driver/CmmLlvmToBitcode phase-A check
	@timeout -k 30 1500 "$(BUILD_ROOT)/llvm-bitcode-check/bin/LlvmBitcodeWriterCheck"
	@BITCODE_DRIVER_BIN="$(abspath $(BUILD_ROOT)/llvm-bitcode-check/bin/llvm-bitcode-driver)" timeout -k 30 1200 "$(BUILD_ROOT)/llvm-bitcode-check/bin/CmmLlvmToBitcodeCheck"

.PHONY: native-plan-collection-pipeline-check
native-plan-collection-pipeline-check: ## Run the original two-worker Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-plan-collection-pipeline-check: requires the installed command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_plan_collection_pipeline.py NativePlanCollectionPipeline.test_two_return_workers -v

.PHONY: native-int-primitive-case-pipeline-check
native-int-primitive-case-pipeline-check: ## Run the original unary Int-case Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-int-primitive-case-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_int_primitive_case_pipeline.py NativeIntPrimitiveCasePipeline.test_choose -v

.PHONY: native-word-primitive-case-pipeline-check
native-word-primitive-case-pipeline-check: ## Run the original full-Word Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-primitive-case-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_primitive_case_pipeline.py NativeWordPrimitiveCasePipeline.test_choose -v

.PHONY: native-installed-hello-check
native-installed-hello-check: ## Run the fresh native-installed Hello source/compile/copied-JAR leg inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-hello-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_basics.py NativeInstalledCliBasics.test_01_fresh_hello_outside_checkout -v

.PHONY: native-catch-stm-controls-check native-installed-catch-stm-check
native-catch-stm-controls-check: ## Check native catchSTM fixture bindings and execution-route controls without compiling
	@timeout -k 5 30 $(PYTHON) -B -u tests/e2e/test_native_installed_catch_stm.py CatchStmNativeOracleControls -v

native-installed-catch-stm-check: ## Run pinned native O0/O1 catchSTM references, then native-installed compilation and two copied JAR launches
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-catch-stm-check: requires the installed native command, caller-bound sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_catch_stm.py CatchStmNativeOracleControls CatchStmNativeReferenceOnly.test_catch_stm_native_reference_only_O0 NativeInstalledCatchStm.test_catch_stm_native_first_installed_cli_copied_jar_twice -v

.PHONY: native-installed-user-error-check
native-installed-user-error-check: ## Run a fresh installed-native userError program and require its standalone JAR exit 1 plus original diagnostic
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-user-error-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_exits.py NativeInstalledExitStatus.test_uncaught_user_error_exits_one_with_diagnostic -v

.PHONY: native-installed-exit-seven-check
native-installed-exit-seven-check: ## Run a fresh installed-native ExitFailure 7 program and require standalone status 7 with empty streams
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-exit-seven-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_exits.py NativeInstalledExitStatus.test_exit_failure_seven_propagates_without_output -v

.PHONY: native-installed-cli-timings-check
native-installed-cli-timings-check: ## Run the fresh native-installed --timings Hello compile/copied-JAR leg inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cli-timings-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_timings.py NativeInstalledCliTimings.test_fresh_hello_with_timings -v

.PHONY: native-static-fp-literals-pipeline-check
native-static-fp-literals-pipeline-check: ## Compile original static Float#/Double# sources with installed native CLI and native GHC; compare copied standalone JARs
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-static-fp-literals-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_static_fp_literals.py NativeStaticFpLiteralAcceptance -v

.PHONY: native-installed-cgrun003-timings-check
native-installed-cgrun003-timings-check: ## Measure fresh installed-native cgrun003 compile phases and run its copied JAR (diagnostic, not official-harness qualification)
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cgrun003-timings-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_timings.py NativeInstalledCliTimings.test_fresh_cgrun003_with_timings -v

.PHONY: native-installed-cgrun007-check
native-installed-cgrun007-check: ## Run fresh native GHC vs installed-native cgrun007 with two copied-JAR launches inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cgrun007-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_algebraic_tree_pipeline.py NativeAlgebraicTreePipeline.test_cgrun007_matches_fresh_native_and_two_copied_jar_runs -v

.PHONY: native-installed-renamed-check
native-installed-renamed-check: ## Run fresh native GHC vs installed-native renamed Grove/Tip/Fork/depth with two copied-JAR launches inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-renamed-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_algebraic_renamed_pipeline.py NativeRenamedTreePipeline.test_renamed_matches_fresh_native_and_two_copied_jar_runs -v

.PHONY: native-installed-cli-recompile-args-check
native-installed-cli-recompile-args-check: ## Run the installed-CLI changed-greeting and program-args legs inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cli-recompile-args-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_basics.py -f -v NativeInstalledCliBasics.test_02_changed_greeting_rerun_output NativeInstalledCliBasics.test_03_program_args

.PHONY: native-installed-cli-paths-modules-check
native-installed-cli-paths-modules-check: ## Run the installed-CLI local-import, output-flag/spaces and default-output legs inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cli-paths-modules-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_basics.py -f -v NativeInstalledCliBasics.test_04_local_import NativeInstalledCliBasics.test_05_output_flag_and_spaces NativeInstalledCliBasics.test_06_default_output_name

.PHONY: native-installed-cli-options-check
native-installed-cli-options-check: ## Check actual installed-native help, version and option refusals inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cli-options-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_options.py NativeInstalledCliOptions -v

.PHONY: native-installed-cli-atomicity-check
native-installed-cli-atomicity-check: ## Run the installed-CLI failed-build atomicity legs inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-installed-cli-atomicity-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_installed_cli_basics.py -f -v NativeInstalledCliBasics.test_07_failed_fresh_build_no_partials NativeInstalledCliBasics.test_08_failed_rebuild_preserves_artifact

.PHONY: native-without-python-assets-check
native-without-python-assets-check: ## Run the native-only/legacy Python-asset installation selector (exactly one of GHC_JVM_NATIVE_ONLY_FIXTURE / GHC_JVM_PYTHON_ASSETS_FIXTURE bound by the controller) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" || \
	  { echo "native-without-python-assets-check: requires the installed candidate command and existing admitted one-heavy controller" >&2; exit 2; }; \
	  { test -n "$${GHC_JVM_NATIVE_ONLY_FIXTURE:-}" || test -n "$${GHC_JVM_PYTHON_ASSETS_FIXTURE:-}"; } || \
	  { echo "native-without-python-assets-check: requires exactly one controller-bound fixture record" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_without_python_assets.py -v

.PHONY: native-prune-without-python-assets-check
native-prune-without-python-assets-check: ## Run maintained installed --prune fresh/changed-source and publication regressions on a controller-bound native-only installation
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && \
	  test -n "$${GHC_JVM_NATIVE_ONLY_FIXTURE:-}" && \
	  test -z "$${GHC_JVM_PYTHON_ASSETS_FIXTURE:-}" || \
	  { echo "native-prune-without-python-assets-check: requires an admitted controller, installed native command and native-only fixture record" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_prune_without_python_assets.py -f -v

.PHONY: native-practical-no-python-check
native-practical-no-python-check: ## Practical no-Python fresh/changed --prune acceptance with failing interpreter shims (one heavy lease; bound native-only installation)
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" && \
	  test -n "$${GHC_JVM_NATIVE_ONLY_FIXTURE:-}" && test -z "$${GHC_JVM_PYTHON_ASSETS_FIXTURE:-}" || \
	  { echo "native-practical-no-python-check: requires the admitted one-heavy controller, native-only fixture, installed command and caller-bound profile" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_practical_no_python_pipeline.py -f -v PracticalNoPythonPipeline.test_practical_fresh_changed

.PHONY: native-tool-runtime-roots-pipeline-check
native-tool-runtime-roots-pipeline-check: ## Run the missing-root negative E2E (resource clone minus one declared store root refuses pre-JAR) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" && \
	  test -n "$${GHC_JVM_TEST_HASHER_DEP_ROOT:-}" || \
	  { echo "native-tool-runtime-roots-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox, existing admitted one-heavy controller, and bound GHC_JVM_TEST_HASHER_DEP_ROOT" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_tool_runtime_roots_pipeline.py NativeToolRuntimeRootsPipeline.test_missing_declared_hasher_runtime_root_refuses -v

.PHONY: compiled-simd-integer-smoke-check
compiled-simd-integer-smoke-check: ## Run the compiled Int8X16 pack/add/unpack vs scalar-reference singleton inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "compiled-simd-integer-smoke-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_compiled_simd_integer_smoke.py CompiledSimdIntegerSmoke.test_pack_add_unpack -v

.PHONY: compiled-simd-fma-smoke-check
compiled-simd-fma-smoke-check: ## Run the compiled FloatX4 fmadd vs scalar-reference singleton inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "compiled-simd-fma-smoke-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_compiled_simd_fma_smoke.py CompiledSimdFmaSmoke.test_float_x4_fmadd -v

.PHONY: official-smoke-check
official-smoke-check: ## Run the one official pinned-GHC-harness cgrun003 case through the installed adapters inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_TEST_COMPILER:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" && \
	  test -n "$${GHC_JVM_TEST_RUNTIME_PROFILE:-}" || \
	  { echo "official-smoke-check: requires the installed compiler, caller-bound compiler/runtime sandboxes and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_ghc_testsuite_official_smoke.py GhcTestsuiteOfficialSmoke.test_cgrun003_normal -v

.PHONY: packaged-stdin-data-wakeup-check
packaged-stdin-data-wakeup-check: ## Prove compiled Haskell fd0 wakeup and exit before EOF inside an admitted native controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && \
	  test "$${GHC_JVM_WAKEUP_COMPILER:-}" = native && \
	  test -n "$${GHC_JVM_WAKEUP_INSTALL_HOME:-}" && \
	  test -n "$${GHC_JVM_WAKEUP_NATIVE_GHC:-}" && \
	  test -n "$${GHC_JVM_WAKEUP_COMPILER_PROFILE:-}" || \
	  { echo "packaged-stdin-data-wakeup-check: requires qualified native install, pinned GHC, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@PYTHONPATH="$(CURDIR)$${PYTHONPATH:+:$$PYTHONPATH}" timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_packaged_stdin_data_wakeup.py PackagedStdinDataWakeup.test_data_wakeup_before_eof -v

native-jar-build: ## Strict single-job build of the experimental native source-to-JAR CLI (qualified PINNED_GHC argv incl owned dumps; wall 600s TERM + 60s KILL backstop; outputs under $(BUILD_ROOT)/native-cli)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  $(NATIVE_SEAM_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-cli \
	  native-hs/native-jar-cli/JarMain.hs \
	  -outputdir "$$OUTDIR" -o "$(NATIVE_JAR_BIN_DEFAULT)"

.PHONY: boot-native-mint-build
.NOTPARALLEL: boot-native-mint-build
boot-native-mint-build: ## SETUP ONLY (heavy, Root window): build the installer-owned native receipt mint tool on the shared seam closure (same GHC argv as native-jar-build; separate owned obj/dumps)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootnativemint-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootnative-mint-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  $(NATIVE_SEAM_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-native-mint \
	  native-hs/boot-validation/BootNativeMint.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-native-mint"

# Shared PlanRoute projector lane closure (the -i list of
# native-plan-route-check-build plus plan-int-nontail-frame and
# plan-int-nontail-call for PlanRoute.classifyFrameWorker; ModuleCollection
# imports PlanRoute, so every target compiling it transitively needs these
# lanes, jstg-lowerer and worker-encoder included; narrow roots keep their
# own -i roots alongside).
PLAN_ROUTE_LANE_INCLUDES := \
  -inative-hs/plan-bytearray-lifecycle \
 -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic \
  -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three \
  -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word \
  -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast \
  -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit \
  -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal \
  -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order \
  -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement \
  -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal \
  -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain \
  -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic \
  -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate \
  -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not \
  -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic \
  -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add \
  -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case \
  -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs \
  -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide \
  -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap \
  -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz \
  -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 \
  -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide \
  -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal \
  -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal \
  -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr \
  -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal \
  -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal \
  -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal \
  -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal \
  -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem \
  -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem \
  -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate \
  -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate \
  -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic \
  -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case \
  -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join \
  -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree \
  -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree \
  -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree \
  -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree \
  -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain \
  -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal \
  -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal \
  -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal \
  -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal \
  -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal \
  -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase \
  -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast \
  -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit \
  -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call \
  -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement \
  -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift \
  -inative-hs/plan-word-shift -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer \
  -inative-hs/worker-encoder \
  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call

.PHONY: native-module-envelope-build
.NOTPARALLEL: native-module-envelope-build
native-module-envelope-build: ## Strict single-job build of the native finished-module envelope producer CLI (qualified PINNED_GHC argv incl owned dumps; wall 600s TERM + 60s KILL backstop; outputs under $(BUILD_ROOT)/native-cli; plus shared PlanRoute lane closure for ModuleCollection)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/envelope-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/envelope-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-envelope \
	  native-hs/native-jar-cli/EnvelopeMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope"

.PHONY: native-list-constructor-envelope-check compiler-native-list-constructor-check
.NOTPARALLEL: native-list-constructor-envelope-check compiler-native-list-constructor-check
native-list-constructor-envelope-check: native-module-envelope-build ## Emit the source-bound upstream cgrun004 native envelope
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope" +RTS -M384m -RTS \
	  --doc tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json \
	  --source tests/e2e/fixtures/upstream-cgrun004/cgrun004.hs \
	  --out "$(BUILD_ROOT)/native-cli/list-constructor-envelope.json" \
	  --sha256sum "$$(command -v sha256sum)"

compiler-native-list-constructor-check: native-list-constructor-envelope-check compiler-build-fast ## Verify and execute native list construction against the unchanged source fixture
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 \
	  -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler" \
	  ghcjvm.compiler.finished.NativeListConstructorExecutionCheck \
	  "$(BUILD_ROOT)/native-cli/list-constructor-envelope.json"

.PHONY: native-lazy-list-take-check compiler-native-lazy-list-take-check
.NOTPARALLEL: native-lazy-list-take-check compiler-native-lazy-list-take-check
native-lazy-list-take-check: native-module-envelope-build ## Check source-derived lazy take plans, native methods and refusal behavior
	@mkdir -p "$(BUILD_ROOT)/native-cli/lazy-list-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; for CHECK in ModuleLazyListTakePlanCheck ModuleLazyListTakeMethodsCheck; do \
	  timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	    -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	    -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	    "native-hs/plan-model/$$CHECK.hs" -outputdir "$(BUILD_ROOT)/native-cli/lazy-list-check-obj" \
	    -o "$(BUILD_ROOT)/native-cli/bin/lazy-list-check"; \
	  timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/lazy-list-check" +RTS -M384m -RTS; \
	done
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope" +RTS -M384m -RTS \
	  --doc tests/e2e/fixtures/upstream-cgrun006/Main.jstg.json \
	  --source tests/e2e/fixtures/upstream-cgrun006/cgrun006.hs \
	  --out "$(BUILD_ROOT)/native-cli/lazy-list-take-envelope.json" \
	  --sha256sum "$$(command -v sha256sum)"

compiler-native-lazy-list-take-check: native-lazy-list-take-check compiler-build-fast ## Verify and execute the native lazy-take thunk protocol from unchanged upstream source
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 \
	  -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler" \
	  ghcjvm.compiler.finished.NativeLazyListTakeExecutionCheck \
	  "$(BUILD_ROOT)/native-cli/lazy-list-take-envelope.json"

.PHONY: native-local-function-plan-check
.NOTPARALLEL: native-local-function-plan-check
native-local-function-plan-check: ## Check source-derived recursive local-function environments and refusals without rebuilding the envelope CLI
	@mkdir -p "$(BUILD_ROOT)/native-cli/local-function-plan-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleLocalFunctionPlanCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/local-function-plan-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/local-function-plan-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/local-function-plan-check" +RTS -M384m -RTS

.PHONY: native-closed-literal-caf-check
.NOTPARALLEL: native-closed-literal-caf-check
native-closed-literal-caf-check: ## Check source-derived closed I#-literal CAF entries and refusals without rebuilding the envelope CLI
	@mkdir -p "$(BUILD_ROOT)/native-cli/literal-caf-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleClosedLiteralCafPlanCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/literal-caf-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/literal-caf-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/literal-caf-check" +RTS -M384m -RTS

.PHONY: native-local-function-caf-check
.NOTPARALLEL: native-local-function-caf-check
native-local-function-caf-check: ## Check private local-function CAF ownership and refusal geometry
	@mkdir -p "$(BUILD_ROOT)/native-cli/local-function-caf-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleLocalFunctionCafCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/local-function-caf-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/local-function-caf-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/local-function-caf-check" +RTS -M384m -RTS

SCHEDULING_JSTG ?=
.PHONY: native-sched-seq-check
.NOTPARALLEL: native-sched-seq-check
native-sched-seq-check: ## Check source-derived MVar-sequencing spine facts, refusals and emission order
	@mkdir -p "$(BUILD_ROOT)/native-cli/sched-seq-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleSchedSeqCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/sched-seq-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/sched-seq-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/sched-seq-check" +RTS -M384m -RTS
	@if [ -n "$(SCHEDULING_JSTG)" ]; then timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/sched-seq-check" "$(SCHEDULING_JSTG)" +RTS -M384m -RTS; fi
.PHONY: native-sched-sat-check
.NOTPARALLEL: native-sched-sat-check
native-sched-sat-check: ## Check sat-action capture plans and staged construction
	@mkdir -p "$(BUILD_ROOT)/native-cli/sched-sat-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleSchedSatCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/sched-sat-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/sched-sat-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/sched-sat-check" +RTS -M384m -RTS
	@if [ -n "$(SCHEDULING_JSTG)" ]; then timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/sched-sat-check" "$(SCHEDULING_JSTG)" +RTS -M384m -RTS; fi
.PHONY: native-sched-catch-check
.NOTPARALLEL: native-sched-catch-check
native-sched-catch-check: ## Check catch-frame emission helpers
	@mkdir -p "$(BUILD_ROOT)/native-cli/sched-catch-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleSchedCatchCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/sched-catch-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/sched-catch-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/sched-catch-check" +RTS -M384m -RTS
.PHONY: native-boxed-word-call-check
.NOTPARALLEL: native-boxed-word-call-check
native-boxed-word-call-check: ## Check source-derived imported word-call CAF lowering, I# boxing and refusals without rebuilding the envelope CLI
	@mkdir -p "$(BUILD_ROOT)/native-cli/boxed-word-call-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleBoxedWordCallCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/boxed-word-call-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/boxed-word-call-check"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/boxed-word-call-check" +RTS -M384m -RTS

.PHONY: native-lexical-thunk-check compiler-native-lexical-thunk-check
.NOTPARALLEL: native-lexical-thunk-check compiler-native-lexical-thunk-check
native-lexical-thunk-check: native-module-envelope-build ## Check source-owned captured thunks, mixed resumes and complete T7689 assembly refusals
	@mkdir -p "$(BUILD_ROOT)/native-cli/lexical-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; for CHECK in ModuleLexicalThunkMethodsCheck ModuleLexicalThunkRouteCheck; do \
	  timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	    -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	    -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	    "native-hs/plan-model/$$CHECK.hs" -outputdir "$(BUILD_ROOT)/native-cli/lexical-check-obj" \
	    -o "$(BUILD_ROOT)/native-cli/bin/lexical-check"; \
	  timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/lexical-check" +RTS -M384m -RTS; \
	done
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope" +RTS -M384m -RTS \
	  --doc tests/e2e/fixtures/upstream-T7689/T7689.jstg.json \
	  --source tests/e2e/fixtures/upstream-T7689/T7689.hs \
	  --out "$(BUILD_ROOT)/native-cli/lexical-thunk-envelope.json" \
	  --sha256sum "$$(command -v sha256sum)"

compiler-native-lexical-thunk-check: native-lexical-thunk-check compiler-build-fast ## Consume and verify the complete source-produced T7689 lexical class
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 \
	  -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler" \
	  ghcjvm.compiler.finished.LexicalFinishedChecksCheck --actual-envelope \
	  "$(BUILD_ROOT)/native-cli/lexical-thunk-envelope.json"
	@timeout -k 5 60 java -Xmx384m -XX:ActiveProcessorCount=4 \
	  -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler" \
	  ghcjvm.compiler.finished.NativeLexicalLoaderExecutionCheck \
	  "$(BUILD_ROOT)/native-cli/lexical-thunk-envelope.json" tests/e2e/fixtures/upstream-T7689/T7689.hs

.PHONY: rts-heap-capture-check
.NOTPARALLEL: rts-heap-capture-check
rts-heap-capture-check: rts-build-fast ## Check bounded lexical capture prefixes and the canonical mixed constructor
	@mkdir -p "$(BUILD_ROOT)/jvm/rts-test"
	@timeout -k 5 60 javac --release 25 -Xlint:all -Werror -cp "$(BUILD_ROOT)/jvm/rts" \
	  -d "$(BUILD_ROOT)/jvm/rts-test" jvm/rts/test/ghcjvm/rts/HeapClosureCaptureCheck.java
	@timeout -k 5 60 java -Xmx384m -Xverify:all -XX:ActiveProcessorCount=4 \
	  -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.HeapClosureCaptureCheck

.PHONY: native-fma-worker-check-build native-fma-worker-check compiler-native-fma-worker-check
.NOTPARALLEL: native-fma-worker-check-build
native-fma-worker-check-build: ## Build the source-bound native FMA worker-library regression
	@mkdir -p "$(BUILD_ROOT)/native-cli/fma-worker-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  native-hs/plan-model/ModuleFmaWorkerRouteCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/fma-worker-check-obj" -o "$(BUILD_ROOT)/native-cli/bin/fma-worker-check"

native-fma-worker-check: native-fma-worker-check-build ## Produce the complete eight-worker envelope from maintained source-bound JSTG
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/fma-worker-check" --all8 "$(BUILD_ROOT)/native-cli/fma-worker-library-envelope.json"

compiler-native-fma-worker-check: native-fma-worker-check compiler-build-fast ## Verify/execute eight native FMA workers against the frozen native-GHC oracle
	@timeout -k 5 60 java -Xmx512m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts" \
	  ghcjvm.compiler.finished.NativeFmaExecutionCheck --all8 "$(BUILD_ROOT)/native-cli/fma-worker-library-envelope.json" \
	  tests/primops/fixtures/fma-exact-oracle/native-exact385.expected tests/e2e/fixtures/native-fma-workers/NativeFma.hs

.PHONY: native-stm-app-check-build
.NOTPARALLEL: native-stm-app-check-build
native-stm-app-check-build: ## Build the source-bound STM application-shape regression (synthetic fixtures only, no JVM)
	@mkdir -p "$(BUILD_ROOT)/native-cli/stm-app-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmAppCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/stm-app-check-obj" -o "$(BUILD_ROOT)/native-cli/bin/stm-app-check"

.PHONY: native-module-envelope-check-build
.NOTPARALLEL: native-module-envelope-check-build
native-module-envelope-check-build: ## Strict envelope producer checks (exact -i closure plan-model, link-metadata, jstg-ast, jstg-reader, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs plus fixture hashing, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/envelopecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/envelopecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/jstg-ast -inative-hs/jstg-reader $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-envelope-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleEnvelopeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-envelope-check"

# Bound reuse objects for the envelope project closure: the exact 142
# sealed v24 check objects reused by native-envelope-reuse-build
# (verified byte-identical against the sealed manifest; no Main, no
# glob). Shared by the envelope reuse targets below; the qualified
# native-envelope-reuse-build keeps its own inline copy untouched.
ENVELOPE_REUSE_142_OBJS = CharChr.o CharOrd.o CharPredicate.o CharPredicateLiteral.o DoubleAdd.o DoubleAddLiteral.o DoubleDiv.o DoubleDivLiteral.o DoubleMul.o DoubleMulLiteral.o DoubleSubLiteral.o EqualProject.o FloatAdd.o FloatAddLiteral.o FloatDiv.o FloatDivLiteral.o FloatMul.o FloatMulLiteral.o FloatSubLiteral.o FpAbs.o FpBitcast.o FpCompare.o FpCompareCase.o FpCompareEmit.o FpConvert.o FpNegate.o FpSqrt.o FpSubtract.o Int1632Arithmetic.o Int1632Predicate.o Int64Arithmetic.o Int64ArithmeticLiteral.o Int64CaseTree.o Int64Chain.o Int64EqualityCase.o Int64Negate.o Int64OrderCase.o Int64Predicate.o Int64PredicateLiteral.o Int64QuotRem.o Int64Shift.o Int64ShiftLiteral.o Int64ToInt.o Int64Word64Cast.o Int8Arithmetic.o Int8Predicate.o IntArithmetic.o IntArithmeticLiteral.o IntBit.o IntBitCaseTree.o IntBitLiteral.o IntCaseTree.o IntChain.o IntChainThree.o IntComplement.o IntJoin.o IntNarrow.o IntNegate.o IntNonTailCallFrame.o IntNonTailCallShape.o IntOrderCase.o IntPredicate.o IntPredicateLiteral.o IntPrimitiveCase.o IntQuotRem.o IntShift.o IntShiftLiteral.o IntTailCall.o IntToInt64.o Jstg/Ast.o Jstg/Gate.o Jstg/Json.o LowerAddLiteral.o Lowerer.o PlanAdmission.o PlanLower.o PlanModel.o PlanRoute.o SizedIntArithmeticLiteral.o SizedIntCaseTree.o SizedIntCast.o SizedIntNegate.o SizedIntQuotRem.o SizedIntShift.o SizedWordArithmeticLiteral.o SizedWordBit.o SizedWordBitCaseTree.o SizedWordCaseTree.o SizedWordCast.o SizedWordComplement.o SizedWordQuotRem.o SizedWordShift.o T1Encoder.o Word1632Arithmetic.o Word1632Predicate.o Word64Arithmetic.o Word64ArithmeticLiteral.o Word64Bit.o Word64BitCaseTree.o Word64BitLiteral.o Word64CaseTree.o Word64Cast.o Word64EqualityCase.o Word64Not.o Word64OrderCase.o Word64Predicate.o Word64PredicateLiteral.o Word64QuotRem.o Word64Shift.o Word64ShiftLiteral.o Word8Arithmetic.o Word8Predicate.o WordBit.o WordBitCaseTree.o WordBitLiteral.o WordBitReverse.o WordBitReverseNative.o WordBitReverseWide.o WordByteSwap.o WordCaseTree.o WordCast.o WordChain.o WordClz.o WordClz16.o WordClz32.o WordClz64.o WordClz8.o WordComplement.o WordCtz.o WordEquality.o WordJoin.o WordLiteral.o WordNarrow.o WordOrder.o WordOrderCase.o WordPopCount.o WordPredicateLiteral.o WordPrimitiveCase.o WordProject.o WordQuotRem.o WordShift.o WordShiftLiteral.o

# Reuse-only envelope check build. ModuleEnvelopeCheck is module Main;
# its project closure beyond the check itself is exactly the 14
# envelope-delta modules (the 13 below plus Jstg.SrcLocRewrite, pulled
# in by ModuleEnvelope) plus Jstg.Ast/Jstg.Json from the sealed v24
# check objects (statically verified from the check's import list:
# LinkMetadata, FinishedMethod, Jstg.Ast, Jstg.Json, ModuleCollection,
# ModuleEnvelope, ModuleScaffold, ModuleTailLower). The current
# ModuleEnvelope source is NEWER than the caller-bound delta objects,
# so it is recompiled here with ghc -c into the owned objdir FIRST
# (dependency order for .hi visibility), then the check (same
# PINNED_GHC flags/packages as native-module-envelope-check-build,
# with -main-is Main mirroring production; -i reset plus reuse,
# owned, then delta dirs so the new code/interface has priority;
# no --make, no rebuild of sealed objects), then explicitly links
# the new check .o with the recompiled ModuleEnvelope.o, the other
# 11 delta library .o and the bound 142 reuse objects above (no glob,
# no old Main anywhere, no old/new ModuleEnvelope duplicate; the
# envelope entry Main is excluded because the check itself is the
# single Main of this link). Owned obj/dumps/binary only; both
# caller-bound dirs are never written.
.PHONY: native-module-envelope-check-reuse-build
.NOTPARALLEL: native-module-envelope-check-reuse-build
native-module-envelope-check-reuse-build: ## Strict envelope check build reusing sealed objects (ghc -c the changed ModuleEnvelope plus Jstg.SrcLocRewrite plus ModuleEnvelopeCheck.hs against caller-bound READONLY reuse .hi + envelope-delta .hi with owned objdir first, then explicit link of the new check .o + recompiled ModuleEnvelope.o + recompiled Jstg.SrcLocRewrite.o + 11 delta library .o + bound 142 reuse .o; caller supplies JAR_REUSE_OBJDIR and ENVELOPE_REUSE_OBJDIR)
	@set -eu; \
	: "$${JAR_REUSE_OBJDIR:?caller must supply JAR_REUSE_OBJDIR}"; \
	: "$${ENVELOPE_REUSE_OBJDIR:?caller must supply ENVELOPE_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/envelopecheckreuse-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/envelopecheckreuse-dumps"; mkdir -p "$$OUTDIR" "$$OUTDIR/Jstg" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" -i"$$ENVELOPE_REUSE_OBJDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-check-reuse \
	  native-hs/jstg-ast/Jstg/SrcLocRewrite.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Jstg/SrcLocRewrite.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" -i"$$ENVELOPE_REUSE_OBJDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-check-reuse \
	  native-hs/plan-model/ModuleEnvelope.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleEnvelope.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" -i"$$ENVELOPE_REUSE_OBJDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-check-reuse \
	  -main-is Main \
	  native-hs/plan-model/ModuleEnvelopeCheck.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi"; \
	test -r "$$OUTDIR/Main.o"; \
	test -r "$$OUTDIR/Jstg/SrcLocRewrite.o"; \
	test -r "$$OUTDIR/ModuleEnvelope.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/LinkMetadata.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/FinishedMethod.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/FinishedBodyAdapter.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleBody.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleRequest.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleCollection.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleRefTailLower.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleRefTailJoin.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleProduce.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleTailLower.o"; \
	test -r "$$ENVELOPE_REUSE_OBJDIR/ModuleScaffold.o"; \
	set -- "$$OUTDIR/Main.o" "$$OUTDIR/ModuleEnvelope.o" "$$OUTDIR/Jstg/SrcLocRewrite.o" "$$ENVELOPE_REUSE_OBJDIR/LinkMetadata.o" "$$ENVELOPE_REUSE_OBJDIR/FinishedMethod.o" "$$ENVELOPE_REUSE_OBJDIR/FinishedBodyAdapter.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleBody.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleRequest.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleCollection.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleRefTailLower.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleRefTailJoin.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleProduce.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleTailLower.o" "$$ENVELOPE_REUSE_OBJDIR/ModuleScaffold.o"; \
	for obj in $(ENVELOPE_REUSE_142_OBJS); do \
	  test -r "$$JAR_REUSE_OBJDIR/$$obj"; set -- "$$@" "$$JAR_REUSE_OBJDIR/$$obj"; \
	done; \
	timeout -k 60 600 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  "$$@" \
	  -o "$(BUILD_ROOT)/native-cli/bin/module-envelope-check"

.PHONY: native-module-envelope-check-reuse-run
native-module-envelope-check-reuse-run: ## Run the reuse-built envelope checks with maintained fixtures (admitted controller; stdin closed; default doc/vector legs plus a --write-envelope leg to a temp file)
	@set -eu; \
	test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || \
	  { echo "native-module-envelope-check-reuse-run: requires the admitted one-heavy controller (GHC_JVM_NATIVE_PLAN_LEASED=1); the check spawns bounded sha256sum/yes/sh children"; exit 2; }; \
	BIN="$(BUILD_ROOT)/native-cli/bin/module-envelope-check"; test -x "$$BIN" || \
	  { echo "native-module-envelope-check-reuse-run: missing $$BIN (build it first via native-module-envelope-check-reuse-build)"; exit 2; }; \
	timeout -k 10 300 "$$BIN" </dev/null; \
	T="$$(mktemp -d)"; trap 'rm -rf "$$T"' EXIT INT TERM; \
	timeout -k 10 300 "$$BIN" --write-envelope "$$T/envelope.json" </dev/null; \
	test -s "$$T/envelope.json"

.PHONY: native-envelope-cli-reuse-run
native-envelope-cli-reuse-run: ## Focused envelope CLI regression on the reuse-built binary (admitted controller; stdin closed; help/usage/invalid/missing/refused legs plus valid write and failed-rerun atomic preservation)
	@set -eu; \
	test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || \
	  { echo "native-envelope-cli-reuse-run: requires the admitted one-heavy controller (GHC_JVM_NATIVE_PLAN_LEASED=1)"; exit 2; }; \
	BIN="$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope"; test -x "$$BIN" || \
	  { echo "native-envelope-cli-reuse-run: missing $$BIN (build it first via native-envelope-reuse-build)"; exit 2; }; \
	SHA="$$(command -v sha256sum)" || { echo "native-envelope-cli-reuse-run: needs sha256sum on PATH"; exit 2; }; \
	FIX=tests/e2e/fixtures-finished-method/hello-main.jstg.json; \
	SRC=tests/e2e/fixtures-fresh-hello/Hello.hs; \
	REFUSED=tests/e2e/fixtures-finished-method/ref-tail-refused.jstg.json; \
	T="$$(mktemp -d)"; trap 'rm -rf "$$T"' EXIT INT TERM; \
	if "$$BIN" --help </dev/null >"$$T/help.out" 2>"$$T/help.err"; then :; else echo "help leg failed"; exit 1; fi; \
	test -s "$$T/help.out" || { echo "help wrote no stdout"; exit 1; }; \
	test ! -s "$$T/help.err" || { echo "help wrote stderr"; exit 1; }; \
	code=0; "$$BIN" </dev/null >/dev/null 2>&1 || code=$$?; test "$$code" -eq 2 || { echo "no-args leg exited $$code, want 2"; exit 1; }; \
	code=0; "$$BIN" --doc "$$T/missing.json" --source "$$SRC" --out "$$T/o.json" --sha256sum "$$SHA" </dev/null >/dev/null 2>&1 || code=$$?; test "$$code" -eq 3 || { echo "missing-doc leg exited $$code, want 3"; exit 1; }; \
	test ! -e "$$T/o.json" || { echo "missing-doc leg wrote output"; exit 1; }; \
	printf '{not json' >"$$T/bad.json"; \
	code=0; "$$BIN" --doc "$$T/bad.json" --source "$$SRC" --out "$$T/o.json" --sha256sum "$$SHA" </dev/null >/dev/null 2>&1 || code=$$?; test "$$code" -eq 3 || { echo "invalid-doc leg exited $$code, want 3"; exit 1; }; \
	test ! -e "$$T/o.json" || { echo "invalid-doc leg wrote output"; exit 1; }; \
	code=0; "$$BIN" --doc "$$REFUSED" --source "$$SRC" --out "$$T/o.json" --sha256sum "$$SHA" </dev/null >/dev/null 2>&1 || code=$$?; test "$$code" -ne 0 || { echo "refused-doc leg unexpectedly admitted"; exit 1; }; \
	test ! -e "$$T/o.json" || { echo "refused-doc leg wrote output"; exit 1; }; \
	"$$BIN" --doc "$$FIX" --source "$$SRC" --out "$$T/o.json" --sha256sum "$$SHA" </dev/null >/dev/null 2>&1 || { echo "valid leg failed"; exit 1; }; \
	test -s "$$T/o.json" || { echo "valid leg wrote empty output"; exit 1; }; \
	cp "$$T/o.json" "$$T/before.json"; \
	code=0; "$$BIN" --doc "$$T/bad.json" --source "$$SRC" --out "$$T/o.json" --sha256sum "$$SHA" </dev/null >/dev/null 2>&1 || code=$$?; test "$$code" -ne 0 || { echo "overwrite leg unexpectedly admitted"; exit 1; }; \
	cmp "$$T/before.json" "$$T/o.json" || { echo "failed rerun clobbered the output"; exit 1; }; \
	echo "native-envelope-cli-reuse-run: all legs passed"

.PHONY: native-cli-verbosity-check-build
.NOTPARALLEL: native-cli-verbosity-check-build
native-cli-verbosity-check-build: ## Build the native CLI parser/verbosity callback regression with the existing CLI closure and caps; source checks only, no source-to-JAR acceptance
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/verbosity-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/verbosity-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-verbosity \
	  -main-is NativeCliVerbosityCheck native-hs/native-cli-verbosity/NativeCliVerbosityCheck.hs \
	  native-hs/native-jar-cli/JarMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/native-cli-verbosity-check"

.PHONY: native-cli-save-jstg-check-build
.NOTPARALLEL: native-cli-save-jstg-check-build
native-cli-save-jstg-check-build: ## Build the native CLI --save-main-jstg parser/export-refusal regression with the existing CLI closure and caps; source checks only, no source-to-JAR acceptance
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/savejstg-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/savejstg-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-save-jstg \
	  -main-is NativeCliSaveJstgCheck native-hs/native-jar-cli/NativeCliSaveJstgCheck.hs \
	  native-hs/native-jar-cli/JarMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/native-cli-save-jstg-check"

.PHONY: native-cli-frontend-checks-check-build
.NOTPARALLEL: native-cli-frontend-checks-check-build
native-cli-frontend-checks-check-build: ## Build the native CLI frontend lint-option parser/argv regression with the existing CLI closure and caps; source checks only, no source-to-JAR acceptance
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/frontend-checks-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/frontend-checks-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-frontend-checks \
	  -main-is NativeCliFrontendChecksCheck native-hs/native-cli-frontend-checks/NativeCliFrontendChecksCheck.hs \
	  native-hs/native-jar-cli/JarMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/native-cli-frontend-checks-check"

.PHONY: native-cli-opt-level-check-build
.NOTPARALLEL: native-cli-opt-level-check-build
native-cli-opt-level-check-build: ## Build the native CLI optimisation-level parser/argv regression with the existing CLI closure and caps; source checks only, no source-to-JAR acceptance
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/opt-level-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/opt-level-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-opt-level \
	  -main-is NativeCliOptLevelCheck native-hs/native-jar-cli/NativeCliOptLevelCheck.hs \
	  native-hs/native-jar-cli/JarMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/native-cli-opt-level-check"

native-jar-check-build: ## Strict single-job build of the source-to-JAR check binary (same qualified argv/closure as native-jar-build; separate owned obj/dumps; self-contained legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/check-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-check \
	  native-hs/native-driver/SourceToJarCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-check"

.PHONY: native-jar-live-check-build
.NOTPARALLEL: native-jar-live-check-build
native-jar-live-check-build: ## Strict single-job build of the native source-to-JAR live acceptance check (same qualified argv/closure as native-jar-check-build plus the accept dir; separate owned obj/dumps; build needs no tools, execution needs a functional GHC_JVM_HOME install plus Java 25)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/livecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/livecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-word64-predicate -inative-hs/plan-word64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-livecheck \
	  native-hs/native-jar-accept/SourceToJarLiveCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-livecheck"

# Reuse-only production CLI build. The sealed v24 check objects
# (190 .o + 190 .hi, manifest-bound, Main deliberately excluded)
# already cover every dependency of the production entry:
# JarMain's project closure adds exactly Main (JarMain.hs),
# PipelineDigestBatch and ResourceDigestBatch (statically verified
# from current module headers; zero .hs drift since the qualified
# source). This target compiles ONLY those three modules with
# ghc -c against the caller-bound READONLY reuse .hi (same
# PINNED_GHC, flags and packages as native-jar-check-build; -i
# reset plus reuse dir; no --make, no rebuild, no timestamp
# assumption), in dependency order so each new .hi is visible to
# the next (ResourceDigestBatch, then PipelineDigestBatch, then
# JarMain; GHC rejects incompatible .hi fingerprints on its own).
# It then explicitly links the three new .o with the bound 190
# reuse .o named below (nested Jstg/ paths included; no glob, no
# Main anywhere). Owned obj/dumps only; the reuse dir is never
# written.
.PHONY: native-jar-cli-reuse-build
.NOTPARALLEL: native-jar-cli-reuse-build
native-jar-cli-reuse-build: ## Strict CLI-only production build reusing the sealed check objects (ghc -c ONLY ResourceDigestBatch then PipelineDigestBatch then JarMain against caller-bound READONLY reuse .hi into owned obj/dumps, then explicit link of the 3 new .o + the bound 190 reuse .o; same qualified flags/packages as native-jar-check-build; caller supplies JAR_REUSE_OBJDIR)
	@set -eu; \
	: "$${JAR_REUSE_OBJDIR:?caller must supply JAR_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/cli-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/cli-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-jar-cli-reuse \
	  native-hs/resource-digest-batch/ResourceDigestBatch.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ResourceDigestBatch.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-jar-cli-reuse \
	  native-hs/native-pipeline/PipelineDigestBatch.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/PipelineDigestBatch.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-jar-cli-reuse \
	  native-hs/native-jar-cli/JarMain.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi"; \
	test -r "$$OUTDIR/Main.o"; \
	test -r "$$OUTDIR/PipelineDigestBatch.o"; \
	test -r "$$OUTDIR/ResourceDigestBatch.o"; \
	set -- "$$OUTDIR/Main.o" "$$OUTDIR/PipelineDigestBatch.o" "$$OUTDIR/ResourceDigestBatch.o"; \
	for obj in \
	  AtomicOutput.o BinderValidate.o BootArchiveReuse.o BootCanonicalJson.o BootNativeGate.o BootPhaseTiming.o \
	  BootValidation.o BootValidatorCli.o BootValidatorLaunch.o BootValidatorPolicyFile.o BootValidatorRun.o BootValidatorSandbox.o \
	  BootValidatorSnapshot.o BoundedInput.o CanonicalValidate.o Capture.o CaseValidate.o CharChr.o \
	  CharOrd.o CharPredicate.o CharPredicateLiteral.o CompilerPolicy.o Composer.o DoubleAdd.o \
	  DoubleAddLiteral.o DoubleDiv.o DoubleDivLiteral.o DoubleMul.o DoubleMulLiteral.o DoubleSubLiteral.o \
	  DriverBinding.o EqualProject.o ExprValidate.o ExternalValidate.o FeatureValidate.o FloatAdd.o \
	  FloatAddLiteral.o FloatDiv.o FloatDivLiteral.o FloatMul.o FloatMulLiteral.o FloatSubLiteral.o \
	  FpAbs.o FpBitcast.o FpCompare.o FpCompareCase.o FpCompareEmit.o FpConvert.o \
	  FpNegate.o FpSqrt.o FpSubtract.o FreeValidate.o FrontendExecBinding.o FrontendWrapperSupport.o \
	  FullValidation.o HeaderValidate.o InstalledResources.o Int1632Arithmetic.o Int1632Predicate.o Int64Arithmetic.o \
	  Int64ArithmeticLiteral.o Int64CaseTree.o Int64Chain.o Int64EqualityCase.o Int64Negate.o Int64OrderCase.o \
	  Int64Predicate.o Int64PredicateLiteral.o Int64QuotRem.o Int64Shift.o Int64ShiftLiteral.o Int64ToInt.o \
	  Int64Word64Cast.o Int8Arithmetic.o Int8Predicate.o IntArithmetic.o IntArithmeticLiteral.o IntBit.o \
	  IntBitCaseTree.o IntBitLiteral.o IntCaseTree.o IntChain.o IntChainThree.o IntComplement.o \
	  IntJoin.o IntNarrow.o IntNegate.o IntNonTailCallFrame.o IntNonTailCallFrameFamily.o IntNonTailCallShape.o \
	  IntOrderCase.o IntPredicate.o IntPredicateLiteral.o IntPrimitiveCase.o IntQuotRem.o IntShift.o \
	  IntShiftLiteral.o IntTailCall.o IntToInt64.o Jstg/Ast.o Jstg/Gate.o Jstg/Json.o \
	  LetValidate.o LiteralValidate.o LowerAddLiteral.o Lowerer.o MetadataValidate.o NativePlanAuto.o \
	  Pipeline.o PipelineTiming.o PlanAdmission.o PlanCollection.o PlanLower.o PlanModel.o \
	  PlanRoute.o ProcAdapter.o PruneStage.o ResourceAdmission.o SchemaValidate.o ScopeValidate.o \
	  SizedIntArithmeticLiteral.o SizedIntCaseTree.o SizedIntCast.o SizedIntNegate.o SizedIntQuotRem.o SizedIntShift.o \
	  SizedWordArithmeticLiteral.o SizedWordBit.o SizedWordBitCaseTree.o SizedWordCaseTree.o SizedWordCast.o SizedWordComplement.o \
	  SizedWordQuotRem.o SizedWordShift.o SourceToJar.o StagePolicyIO.o SupervisedCapture.o T1Encoder.o \
	  TableValidate.o TickValidate.o Validate.o Word1632Arithmetic.o Word1632Predicate.o Word64Arithmetic.o \
	  Word64ArithmeticLiteral.o Word64Bit.o Word64BitCaseTree.o Word64BitLiteral.o Word64CaseTree.o Word64Cast.o \
	  Word64EqualityCase.o Word64Not.o Word64OrderCase.o Word64Predicate.o Word64PredicateLiteral.o Word64QuotRem.o \
	  Word64Shift.o Word64ShiftLiteral.o Word8Arithmetic.o Word8Predicate.o WordBit.o WordBitCaseTree.o \
	  WordBitLiteral.o WordBitReverse.o WordBitReverseNative.o WordBitReverseWide.o WordByteSwap.o WordCaseTree.o \
	  WordCast.o WordChain.o WordClz.o WordClz16.o WordClz32.o WordClz64.o \
	  WordClz8.o WordComplement.o WordCtz.o WordEquality.o WordJoin.o WordLiteral.o \
	  WordNarrow.o WordOrder.o WordOrderCase.o WordPopCount.o WordPredicateLiteral.o WordPrimitiveCase.o \
	  WordProject.o WordQuotRem.o WordShift.o WordShiftLiteral.o \
	; do \
	  test -r "$$JAR_REUSE_OBJDIR/$$obj"; set -- "$$@" "$$JAR_REUSE_OBJDIR/$$obj"; \
	done; \
	timeout -k 60 600 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  "$$@" \
	  -o "$(or $(NATIVE_JAR_BIN),$(NATIVE_JAR_BIN_DEFAULT))"

# Reuse-only envelope CLI build. The envelope entry's project closure
# adds exactly Main (EnvelopeMain.hs) plus 12 library modules
# (LinkMetadata, FinishedMethod, FinishedBodyAdapter, ModuleBody,
# ModuleRequest, ModuleCollection, ModuleRefTailLower,
# ModuleRefTailJoin, ModuleProduce, ModuleTailLower,
# ModuleScaffold, ModuleEnvelope) over the sealed v24 check
# objects (statically verified from current module headers; zero
# .hs drift since the qualified source). Compiles ONLY those 13
# with ghc -c in dependency order against the caller-bound
# READONLY reuse .hi (same PINNED_GHC and flags as
# native-module-envelope-build, plus process for System.Process;
# -i reset plus reuse and owned dirs; no --make, no rebuild, no
# timestamp assumption), then explicitly links the 13 new .o with
# the bound 142 reuse .o below (no glob, no Main anywhere).
# Owned obj/dumps only; the reuse dir is never written.
.PHONY: native-envelope-reuse-build
.NOTPARALLEL: native-envelope-reuse-build
native-envelope-reuse-build: ## Strict CLI-only envelope build reusing the sealed check objects (ghc -c ONLY the 14 envelope-delta modules in dependency order against caller-bound READONLY reuse .hi into owned obj/dumps, then explicit link of the 14 new .o + the bound 142 reuse .o; same qualified flags/packages as native-module-envelope-build; caller supplies JAR_REUSE_OBJDIR)
	@set -eu; \
	: "$${JAR_REUSE_OBJDIR:?caller must supply JAR_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/envelope-reuse-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/envelope-reuse-dumps"; mkdir -p "$$OUTDIR" "$$OUTDIR/Jstg" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/jstg-ast/Jstg/SrcLocRewrite.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Jstg/SrcLocRewrite.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/link-metadata/LinkMetadata.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/LinkMetadata.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/FinishedMethod.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/FinishedMethod.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/FinishedBodyAdapter.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/FinishedBodyAdapter.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleBody.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleBody.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleRequest.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleRequest.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleCollection.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleCollection.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleRefTailLower.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleRefTailLower.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleRefTailJoin.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleRefTailJoin.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleProduce.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleProduce.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleTailLower.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleTailLower.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleScaffold.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleScaffold.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/plan-model/ModuleEnvelope.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/ModuleEnvelope.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-envelope-reuse \
	  native-hs/native-jar-cli/EnvelopeMain.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi"; \
	test -r "$$OUTDIR/Main.o"; \
	test -r "$$OUTDIR/Jstg/SrcLocRewrite.o"; \
	test -r "$$OUTDIR/LinkMetadata.o"; \
	test -r "$$OUTDIR/FinishedMethod.o"; \
	test -r "$$OUTDIR/FinishedBodyAdapter.o"; \
	test -r "$$OUTDIR/ModuleBody.o"; \
	test -r "$$OUTDIR/ModuleRequest.o"; \
	test -r "$$OUTDIR/ModuleCollection.o"; \
	test -r "$$OUTDIR/ModuleRefTailLower.o"; \
	test -r "$$OUTDIR/ModuleRefTailJoin.o"; \
	test -r "$$OUTDIR/ModuleProduce.o"; \
	test -r "$$OUTDIR/ModuleTailLower.o"; \
	test -r "$$OUTDIR/ModuleScaffold.o"; \
	test -r "$$OUTDIR/ModuleEnvelope.o"; \
	set -- "$$OUTDIR/Main.o" "$$OUTDIR/Jstg/SrcLocRewrite.o" "$$OUTDIR/LinkMetadata.o" "$$OUTDIR/FinishedMethod.o" "$$OUTDIR/FinishedBodyAdapter.o" "$$OUTDIR/ModuleBody.o" "$$OUTDIR/ModuleRequest.o" "$$OUTDIR/ModuleCollection.o" "$$OUTDIR/ModuleRefTailLower.o" "$$OUTDIR/ModuleRefTailJoin.o" "$$OUTDIR/ModuleProduce.o" "$$OUTDIR/ModuleTailLower.o" "$$OUTDIR/ModuleScaffold.o" "$$OUTDIR/ModuleEnvelope.o"; \
	for obj in \
	  CharChr.o CharOrd.o CharPredicate.o CharPredicateLiteral.o DoubleAdd.o DoubleAddLiteral.o \
	  DoubleDiv.o DoubleDivLiteral.o DoubleMul.o DoubleMulLiteral.o DoubleSubLiteral.o EqualProject.o \
	  FloatAdd.o FloatAddLiteral.o FloatDiv.o FloatDivLiteral.o FloatMul.o FloatMulLiteral.o \
	  FloatSubLiteral.o FpAbs.o FpBitcast.o FpCompare.o FpCompareCase.o FpCompareEmit.o \
	  FpConvert.o FpNegate.o FpSqrt.o FpSubtract.o Int1632Arithmetic.o Int1632Predicate.o \
	  Int64Arithmetic.o Int64ArithmeticLiteral.o Int64CaseTree.o Int64Chain.o Int64EqualityCase.o Int64Negate.o \
	  Int64OrderCase.o Int64Predicate.o Int64PredicateLiteral.o Int64QuotRem.o Int64Shift.o Int64ShiftLiteral.o \
	  Int64ToInt.o Int64Word64Cast.o Int8Arithmetic.o Int8Predicate.o IntArithmetic.o IntArithmeticLiteral.o \
	  IntBit.o IntBitCaseTree.o IntBitLiteral.o IntCaseTree.o IntChain.o IntChainThree.o \
	  IntComplement.o IntJoin.o IntNarrow.o IntNegate.o IntNonTailCallFrame.o IntNonTailCallShape.o \
	  IntOrderCase.o IntPredicate.o IntPredicateLiteral.o IntPrimitiveCase.o IntQuotRem.o IntShift.o \
	  IntShiftLiteral.o IntTailCall.o IntToInt64.o Jstg/Ast.o Jstg/Gate.o Jstg/Json.o \
	  LowerAddLiteral.o Lowerer.o PlanAdmission.o PlanLower.o PlanModel.o PlanRoute.o \
	  SizedIntArithmeticLiteral.o SizedIntCaseTree.o SizedIntCast.o SizedIntNegate.o SizedIntQuotRem.o SizedIntShift.o \
	  SizedWordArithmeticLiteral.o SizedWordBit.o SizedWordBitCaseTree.o SizedWordCaseTree.o SizedWordCast.o SizedWordComplement.o \
	  SizedWordQuotRem.o SizedWordShift.o T1Encoder.o Word1632Arithmetic.o Word1632Predicate.o Word64Arithmetic.o \
	  Word64ArithmeticLiteral.o Word64Bit.o Word64BitCaseTree.o Word64BitLiteral.o Word64CaseTree.o Word64Cast.o \
	  Word64EqualityCase.o Word64Not.o Word64OrderCase.o Word64Predicate.o Word64PredicateLiteral.o Word64QuotRem.o \
	  Word64Shift.o Word64ShiftLiteral.o Word8Arithmetic.o Word8Predicate.o WordBit.o WordBitCaseTree.o \
	  WordBitLiteral.o WordBitReverse.o WordBitReverseNative.o WordBitReverseWide.o WordByteSwap.o WordCaseTree.o \
	  WordCast.o WordChain.o WordClz.o WordClz16.o WordClz32.o WordClz64.o \
	  WordClz8.o WordComplement.o WordCtz.o WordEquality.o WordJoin.o WordLiteral.o \
	  WordNarrow.o WordOrder.o WordOrderCase.o WordPopCount.o WordPredicateLiteral.o WordPrimitiveCase.o \
	  WordProject.o WordQuotRem.o WordShift.o WordShiftLiteral.o \
	; do \
	  test -r "$$JAR_REUSE_OBJDIR/$$obj"; set -- "$$@" "$$JAR_REUSE_OBJDIR/$$obj"; \
	done; \
	timeout -k 60 600 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  "$$@" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope"

# Reuse-only prune-transport CLI build. The prune entry's project
# closure adds exactly MetadataPruneMain plus 9 library modules
# (LinkMetadata, MetadataReachability, MetadataPrunePlan,
# MetadataPruneCompact, MetadataPruneEnvelope, MetadataPruneMemDiag,
# MetadataPruneMemDiagPhaseAlloc, MetadataPruneTransport,
# MetadataPruneTiming) over the sealed v24 check objects, which
# already hold BoundedInput (statically verified from current
# module headers; zero .hs drift since the qualified source).
# Compiles ONLY those 10 with ghc -c in dependency order against
# the caller-bound READONLY reuse .hi (same PINNED_GHC and flags
# as native-metadata-prune-transport-cli-build, plus containers
# for Data.Map/Set; -i reset plus reuse and owned dirs; no
# --make, no rebuild, no timestamp assumption), then explicitly
# links the 10 new .o with the single bound reuse
# BoundedInput.o (no glob, no Main anywhere; -main-is selects the
# MetadataPruneMain entry). Owned obj/dumps only; the reuse dir
# is never written.
.PHONY: native-prune-transport-reuse-build
.NOTPARALLEL: native-prune-transport-reuse-build
native-prune-transport-reuse-build: ## Strict CLI-only prune-transport build reusing the sealed check objects (ghc -c ONLY the 10 prune-delta modules in dependency order against caller-bound READONLY reuse .hi into owned obj/dumps, then explicit link of the 10 new .o + the bound BoundedInput.o reuse object; same qualified flags/packages as native-metadata-prune-transport-cli-build; caller supplies JAR_REUSE_OBJDIR)
	@set -eu; \
	: "$${JAR_REUSE_OBJDIR:?caller must supply JAR_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prune-reuse-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prune-reuse-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/link-metadata/LinkMetadata.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/LinkMetadata.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-reachability/MetadataReachability.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataReachability.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-reachability/MetadataPrunePlan.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPrunePlan.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-prune-transport/MetadataPruneCompact.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneCompact.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-prune-transport/MetadataPruneEnvelope.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneEnvelope.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-prune-transport/MetadataPruneMemDiag.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneMemDiag.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-prune-transport/MetadataPruneMemDiagPhaseAlloc.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneMemDiagPhaseAlloc.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-prune-transport/MetadataPruneTransport.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneTransport.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  native-hs/metadata-prune-transport/MetadataPruneTiming.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneTiming.hi"; \
	timeout -k 60 300 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-reuse \
	  -main-is MetadataPruneMain \
	  native-hs/metadata-prune-transport/MetadataPruneMain.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneMain.hi"; \
	test -r "$$OUTDIR/MetadataPruneMain.o"; \
	test -r "$$OUTDIR/LinkMetadata.o"; \
	test -r "$$OUTDIR/MetadataReachability.o"; \
	test -r "$$OUTDIR/MetadataPrunePlan.o"; \
	test -r "$$OUTDIR/MetadataPruneCompact.o"; \
	test -r "$$OUTDIR/MetadataPruneEnvelope.o"; \
	test -r "$$OUTDIR/MetadataPruneMemDiag.o"; \
	test -r "$$OUTDIR/MetadataPruneMemDiagPhaseAlloc.o"; \
	test -r "$$OUTDIR/MetadataPruneTransport.o"; \
	test -r "$$OUTDIR/MetadataPruneTiming.o"; \
	test -r "$$JAR_REUSE_OBJDIR/BoundedInput.o"; \
	timeout -k 60 600 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -main-is MetadataPruneMain \
	  "$$OUTDIR/MetadataPruneMain.o" "$$OUTDIR/LinkMetadata.o" "$$OUTDIR/MetadataReachability.o" "$$OUTDIR/MetadataPrunePlan.o" "$$OUTDIR/MetadataPruneCompact.o" "$$OUTDIR/MetadataPruneEnvelope.o" "$$OUTDIR/MetadataPruneMemDiag.o" "$$OUTDIR/MetadataPruneMemDiagPhaseAlloc.o" "$$OUTDIR/MetadataPruneTransport.o" "$$OUTDIR/MetadataPruneTiming.o" "$$JAR_REUSE_OBJDIR/BoundedInput.o" \
	  -o "$(BUILD_ROOT)/native-cli/bin/prune-transport-cli"

.PHONY: native-driver-at-use-check-build
.NOTPARALLEL: native-driver-at-use-check-build
native-driver-at-use-check-build: ## Strict single-job build of the driver at-use regression check (same qualified argv/closure as native-jar-check-build plus process for the injected digest helper runner; separate owned obj/dumps; build needs no tools, execution needs a functional GHC_JVM_HOME install)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/driveratusecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/driveratuse-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix driver-at-use-check \
	  native-hs/native-driver/DriverAtUseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/driver-at-use-check"

.PHONY: native-compiler-frontend-policy-check-build
.NOTPARALLEL: native-compiler-frontend-policy-check-build
native-compiler-frontend-policy-check-build: ## Strict single-job build of the frontend-only compiler policy seam check (same qualified argv/closure as native-jar-check-build; separate owned obj/dumps/bin; pure in-memory legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/frontendpolicycheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/frontend-policy-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix frontend-policy-check \
	  native-hs/boot-validator-sandbox/CompilerFrontendPolicyCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/compiler-frontend-policy-check"

.PHONY: native-compiler-frontend-fd-policy-check
.NOTPARALLEL: native-compiler-frontend-fd-policy-check
native-compiler-frontend-fd-policy-check: native-compiler-frontend-policy-check-build ## Run the frontend-only compiler policy seam check incl. the numeric-FD grant (owned binary, stdin closed, no tools needed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/compiler-frontend-policy-check" </dev/null

.PHONY: native-frontend-fd-policy-probe
.NOTPARALLEL: native-frontend-fd-policy-probe
native-frontend-fd-policy-probe: ## Run the maintained frontend /dev/fd OS boundary probe (process-substitution allow, old-profile refusal, no /dev wholesale; owned scratch, bounded)
	@timeout -k 10 300 $(PYTHON) -B -u tests/e2e/test_native_frontend_fd_policy.py NativeFrontendFdPolicy.test_fd_grant_boundaries -v

.PHONY: native-pipeline-verifier-check-build
.NOTPARALLEL: native-pipeline-verifier-check-build
native-pipeline-verifier-check-build: ## Strict single-job build of the pipeline verifier wiring check (same qualified argv/closure as native-jar-check-build; separate owned obj/dumps/bin; spawn-free legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/verifiercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/verifiercheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix pipeline-verifier-check \
	  native-hs/native-pipeline/PipelineVerifierCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/pipeline-verifier-check"

.PHONY: native-boot-resource-verifier-check-build
.NOTPARALLEL: native-boot-resource-verifier-check-build
native-boot-resource-verifier-check-build: ## Strict single-job build of the boot resource verifier check (same qualified argv/closure as native-jar-check-build; separate owned obj/dumps/bin; spawn-free legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootresourceverifiercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootresourceverifier-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-cli -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/resource-digest-batch \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-resource-verifier-check \
	  native-hs/native-driver/SourceToJarVerifierCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-resource-verifier-check"

.PHONY: native-pipeline-digest-batch-check-build
.NOTPARALLEL: native-pipeline-digest-batch-check-build
native-pipeline-digest-batch-check-build: ## Strict single-job build of the pipeline batch-digest binding check (resource-digest-batch helper closure plus native-pipeline; separate owned obj/dumps/bin; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/digestbatchcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/digestbatch-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/resource-digest-batch -inative-hs/native-pipeline -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/proc-adapter \
	  -inative-hs/installed-resources -inative-hs/jstg-input -inative-hs/jstg-reader \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix pipeline-digest-batch-check \
	  native-hs/native-pipeline/PipelineDigestBatchCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/pipeline-digest-batch-check"

native-jar-prunecheck-build: ## Strict single-job build of the pruned source-to-JAR acceptance helper (same qualified argv/packages as native-jar-check-build, own -i closure incl native-jar-accept, no native-jar-cli; separate owned obj/dumps; real tools bound by the caller at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-check \
	  native-hs/native-jar-accept/SourceToJarPruneCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-prunecheck"

native-jar-cliprunecheck-build: ## Strict single-job build of the public installed-CLI --prune acceptance check (exact -i closure installed-resources, jstg-input, jstg-reader, native-driver, native-jar-accept, proc-adapter, boot-phase-timing, native-pipeline per the module header; separate owned obj/dumps; caller binds INSTALL_HOME/PUBLIC_NATIVE_CLI/PINNED_GHC/SUPERVISOR/SHA256SUM/PYTHON/REPOSITORY/RELOCATED_JDK/COMPILER_PROFILE/CLOSED_CLI_PROFILE/FRESH_OWNED_DIR at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/cliprunecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/cliprunecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/installed-resources -inative-hs/jstg-input -inative-hs/jstg-reader -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox \
	  -inative-hs/native-jar-accept -inative-hs/proc-adapter -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix cli-prune-check \
	  native-hs/native-jar-accept/SourceToJarCliPruneCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-cliprunecheck"

native-prune-stage-java-check-build: ## Strict single-job build of the real-tool prune-stage component check (same qualified argv/packages as native-jar-check-build; exact -i closure prune-stage, proc-adapter, installed-resources, native-driver, jstg-input, jstg-reader, jstg-validate, boot-phase-timing, native-pipeline per the module header; separate owned obj/dumps; caller binds JAVA/COMPILER_JAR/RTS_JAR/BCPROV_JAR/SUPERVISOR/SHA256SUM/ORIGINAL_NATIVE_JAR/FRESH_OWNED_DIR plus owned TMPDIR at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunestagejavacheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunestagejava-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/prune-stage -inative-hs/proc-adapter -inative-hs/installed-resources -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox \
	  -inative-hs/jstg-input -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-stage-java-check \
	  native-hs/prune-stage/PruneStageJavaCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-stage-java-check"

# No documented fresh-build port exists for the 19-module production
# closure below: native-full-validation-check-build consumes ONLY a
# caller-bound read-only FULLVAL_REUSE_OBJDIR and never rebuilds it,
# and no other target emits those 19 .hi/.o (old 9.14 fresh-fullval-obj
# is stale canonical+schema and must NOT be relabelled 9.8.4). This
# target fills exactly that gap: fresh --make -no-link of the
# FullValidation production closure into an owned dir Root seals
# read-only. Static closure verified from current imports: FullValidation
# -> Canonical/Composer/External/Feature/Header/Literal/Metadata/Schema/
# Table/Validate/Jstg.Json; Composer -> Binder/Case/Expr/Free/Let/Scope/
# Tick/Validate/Jstg.Json; every other closure module -> Validate/
# Jstg.Json/base only; Jstg.Json -> base only. Exactly the fixed 19 link
# objects, no Main/program/CLI/install/JVM/full123 module build.
.PHONY: native-full-validation-core-build
.NOTPARALLEL: native-full-validation-core-build
native-full-validation-core-build: ## Fresh --make -no-link of the 19-module FullValidation production closure into owned obj/dumps for Root sealing (no Main/link; caller binds host bootstrap via PINNED_GHC; then FULLVAL_REUSE_OBJDIR=<objdir> make native-full-validation-check-build)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/full-validation-core-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/full-validation-core-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR"; \
	timeout -k 60 120 "$(PINNED_GHC)" --make -no-link -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix full-validation-core \
	  native-hs/jstg-validate/FullValidation.hs \
	  -outputdir "$$OUTDIR"

# Reuse input FULLVAL_REUSE_OBJDIR (caller-bound read-only dir holding the 19
# verified bound .hi/.o; sibling .hi resolve the check's imports). The 19
# relative names below are fixed: each is readability-gated and appended
# quoted, so paths with spaces work and no caller shell syntax can enter
# the link line. No --make/dependency autobuild.
native-full-validation-check-build: ## Strict two-step build of FullValidationCheck (ghc -c ONLY the Main against caller-bound READONLY reuse .hi into owned obj/dumps, then explicit link of Main.o + fixed 19 bound .o; no --make/rebuild/timestamp assumption; same qualified packages/SDK/threaded/rtsopts, link-only -with-rtsopts=-M384m)
	@set -eu; \
	: "$${FULLVAL_REUSE_OBJDIR:?caller must supply FULLVAL_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/full-validation-check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/full-validation-check-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -i"$$FULLVAL_REUSE_OBJDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix full-validation-check \
	  native-hs/jstg-validate/FullValidationCheck.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi" -o "$$OUTDIR/Main.o"; \
	set --; \
	for obj in FullValidation.o Composer.o Validate.o CanonicalValidate.o SchemaValidate.o HeaderValidate.o BinderValidate.o ExprValidate.o ExternalValidate.o FeatureValidate.o FreeValidate.o CaseValidate.o LetValidate.o LiteralValidate.o MetadataValidate.o ScopeValidate.o TableValidate.o TickValidate.o "Jstg/Json.o"; do \
	  test -r "$$FULLVAL_REUSE_OBJDIR/$$obj"; \
	  set -- "$$@" "$$FULLVAL_REUSE_OBJDIR/$$obj"; \
	done; \
	timeout -k 60 600 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -with-rtsopts=-M384m \
	  "$$OUTDIR/Main.o" "$$@" \
	  -o "$(BUILD_ROOT)/native-cli/bin/full-validation-check"

# Component checker builds for the broader validator-corpus qualification:
# native-schema-validation-check-build and
# native-canonical-validation-check-build reuse ONLY the caller-bound
# read-only FULLVAL_REUSE_OBJDIR sealed by native-full-validation-core-build
# (the same 19-module 9.8.4 closure the qualified full-validation check
# links). Each compiles ONLY its existing Main with ghc -c against the reuse
# .hi (-i reset + reuse dir, separate owned obj/dumps) then explicitly links
# the fixed bound .o for its verified import closure; no --make, no
# imported-source or core rebuild. Static closures verified from current
# module headers: SchemaValidateCheck -> SchemaValidate/Jstg.Json/Validate
# (3 objects); CanonicalValidateCheck -> CanonicalValidate/Validate/Jstg.Json
# (3 objects: Validate and CanonicalValidate both import Jstg.Json).
# Same qualified PINNED_GHC flags/packages as
# native-full-validation-check-build; each phase bounded <= 30s.
.PHONY: native-schema-validation-check-build native-canonical-validation-check-build
.NOTPARALLEL: native-schema-validation-check-build native-canonical-validation-check-build
native-schema-validation-check-build: ## Strict two-step build of SchemaValidateCheck (ghc -c ONLY the Main against caller-bound READONLY reuse .hi into owned obj/dumps, then explicit link of Main.o + SchemaValidate/Validate/Jstg.Json bound .o; no --make/rebuild; same qualified packages/SDK/threaded/rtsopts, link-only -with-rtsopts=-M384m)
	@set -eu; \
	: "$${FULLVAL_REUSE_OBJDIR:?caller must supply FULLVAL_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/schema-validation-check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/schema-validation-check-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 30 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -i"$$FULLVAL_REUSE_OBJDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix schema-validation-check \
	  native-hs/jstg-validate/SchemaValidateCheck.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi" -o "$$OUTDIR/Main.o"; \
	set --; \
	for obj in SchemaValidate.o Validate.o "Jstg/Json.o"; do \
	  test -r "$$FULLVAL_REUSE_OBJDIR/$$obj"; \
	  set -- "$$@" "$$FULLVAL_REUSE_OBJDIR/$$obj"; \
	done; \
	timeout -k 60 30 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -with-rtsopts=-M384m \
	  "$$OUTDIR/Main.o" "$$@" \
	  -o "$(BUILD_ROOT)/native-cli/bin/schema-validation-check"

native-canonical-validation-check-build: ## Strict two-step build of CanonicalValidateCheck (ghc -c ONLY the Main against caller-bound READONLY reuse .hi into owned obj/dumps, then explicit link of Main.o + CanonicalValidate/Validate/Jstg.Json bound .o; no --make/rebuild; same qualified packages/SDK/threaded/rtsopts, link-only -with-rtsopts=-M384m)
	@set -eu; \
	: "$${FULLVAL_REUSE_OBJDIR:?caller must supply FULLVAL_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/canonical-validation-check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/canonical-validation-check-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 30 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -i -i"$$FULLVAL_REUSE_OBJDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix canonical-validation-check \
	  native-hs/jstg-validate/CanonicalValidateCheck.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi" -o "$$OUTDIR/Main.o"; \
	set --; \
	for obj in CanonicalValidate.o Validate.o "Jstg/Json.o"; do \
	  test -r "$$FULLVAL_REUSE_OBJDIR/$$obj"; \
	  set -- "$$@" "$$FULLVAL_REUSE_OBJDIR/$$obj"; \
	done; \
	timeout -k 60 30 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -with-rtsopts=-M384m \
	  "$$OUTDIR/Main.o" "$$@" \
	  -o "$(BUILD_ROOT)/native-cli/bin/canonical-validation-check"

.PHONY: native-module-request-check-build
.NOTPARALLEL: native-module-request-check-build
native-module-request-check-build: ## Strict finished-module request contract checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/modulerequestcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/modulerequest-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-request-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleRequestCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-request-check"

.PHONY: native-terminal-forward-check-build
.NOTPARALLEL: native-terminal-forward-check-build
native-terminal-forward-check-build: ## Strict terminal-forward shape/lowering checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/terminalforwardcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/terminalforward-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix terminal-forward-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleTerminalForwardCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/terminal-forward-check"

.PHONY: native-stm-seq-check-build
.NOTPARALLEL: native-stm-seq-check-build
native-stm-seq-check-build: ## Strict STM terminal-worker shape/lowering checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmseqcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stmseq-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-seq-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmSeqCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-seq-check"

.PHONY: native-stm-sat-nest-check-build
.NOTPARALLEL: native-stm-sat-nest-check-build
native-stm-sat-nest-check-build: ## Strict nested-sat STM lowering checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmsatnestcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-sat-nest-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-sat-nest-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmSatNestCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-sat-nest-check"

.PHONY: native-stm-nested-private-child-check-build
.NOTPARALLEL: native-stm-nested-private-child-check-build
native-stm-nested-private-child-check-build: ## Strict nested private child-action checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmnestedprivatechildcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-nested-private-child-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-nested-private-child-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmNestedPrivateChildCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-nested-private-child-check"

.PHONY: native-stm-nested-private-handler-check-build
.NOTPARALLEL: native-stm-nested-private-handler-check-build
native-stm-nested-private-handler-check-build: ## Strict nested private handler-triple checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmnestedprivatehandlercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-nested-private-handler-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-nested-private-handler-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmNestedPrivateHandlerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-nested-private-handler-check"

.PHONY: native-stm-sat-action-check-build
.NOTPARALLEL: native-stm-sat-action-check-build
native-stm-sat-action-check-build: ## Strict STM sat-action lowering checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmsatactioncheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-sat-action-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-sat-action-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmSatActionLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-sat-action-check"

.PHONY: native-stm-app-lower-check-build
.NOTPARALLEL: native-stm-app-lower-check-build
native-stm-app-lower-check-build: ## Strict STM application lowering checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmapplowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stmapp-lower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-app-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmAppLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-app-lower-check"

STM_CAPTURED_JSTG ?=
.PHONY: native-stm-app-captured-check-build
native-stm-app-captured-check-build: ## Build-only: compile the strict captured-STM-helper check (no capture execution; use native-stm-app-captured-check to run)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmappcapturedcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stmapp-captured-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-app-captured-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmAppCapturedCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-app-captured-check"

.PHONY: native-stm-app-captured-check
native-stm-app-captured-check: native-stm-app-captured-check-build ## Run the strict captured-STM-helper check against the real admitted helper capture (requires STM_CAPTURED_JSTG)
	@test -n "$(STM_CAPTURED_JSTG)" || { echo "native-stm-app-captured-check: set STM_CAPTURED_JSTG to the admitted captured CatchStmEntry.jstg.json" >&2; exit 2; }
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/stm-app-captured-check" "$(STM_CAPTURED_JSTG)" +RTS -M384m -RTS

.PHONY: native-stm-main-lower-check-build
.NOTPARALLEL: native-stm-main-lower-check-build
native-stm-main-lower-check-build: ## Strict STM Main lowering checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmmainlowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-main-lower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-main-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmMainLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-main-lower-check"

.PHONY: native-stm-entry-seq-check-build
.NOTPARALLEL: native-stm-entry-seq-check-build
native-stm-entry-seq-check-build: ## Strict whole-entry STM sequencing checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-check"

.PHONY: native-stm-entry-seq-worker-check-build
.NOTPARALLEL: native-stm-entry-seq-worker-check-build
native-stm-entry-seq-worker-check-build: ## Strict entry-seq worker-body checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqworkercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-worker-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-worker-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqWorkerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-worker-check"

.PHONY: native-stm-entry-seq-bypass-check-build
.NOTPARALLEL: native-stm-entry-seq-bypass-check-build
native-stm-entry-seq-bypass-check-build: ## Strict no-newTVar retry-bypass entry checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqbypasscheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-bypass-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-bypass-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqBypassCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-bypass-check"

.PHONY: native-stm-entry-seq-forward-check-build
.NOTPARALLEL: native-stm-entry-seq-forward-check-build
native-stm-entry-seq-forward-check-build: ## Strict int-forward wrapper checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqforwardcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-forward-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-forward-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqForwardCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-forward-check"

.PHONY: native-stm-entry-seq-literal-check-build
.NOTPARALLEL: native-stm-entry-seq-literal-check-build
native-stm-entry-seq-literal-check-build: ## Strict literal-worker checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-literal-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-literal-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-literal-check"

.PHONY: native-stm-entry-seq-handler-check-build
.NOTPARALLEL: native-stm-entry-seq-handler-check-build
native-stm-entry-seq-handler-check-build: ## Strict discard-handler checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqhandlercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-handler-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-handler-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqHandlerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-handler-check"

.PHONY: native-stm-sat-direct-app-check-build
.NOTPARALLEL: native-stm-sat-direct-app-check-build
native-stm-sat-direct-app-check-build: ## Strict direct-application sat checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmsatdirectappcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-sat-direct-app-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-sat-direct-app-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmSatDirectAppCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-sat-direct-app-check"

.PHONY: native-stm-entry-seq-rebox-check-build
.NOTPARALLEL: native-stm-entry-seq-rebox-check-build
native-stm-entry-seq-rebox-check-build: ## Strict solo-rebox wrapper checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqreboxcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-rebox-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-rebox-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmEntrySeqReboxCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-rebox-check"

.PHONY: native-parked-input-lower-check-build
.NOTPARALLEL: native-parked-input-lower-check-build
native-parked-input-lower-check-build: ## Strict parked awaitPark/readerChild checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/parkedinputlowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/parked-input-lower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix parked-input-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleParkedInputLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/parked-input-lower-check"

.PHONY: native-parked-input-foreign-check-build
.NOTPARALLEL: native-parked-input-foreign-check-build
native-parked-input-foreign-check-build: ## Strict parked foreign-leaf checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/parkedinputforeigncheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/parked-input-foreign-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix parked-input-foreign-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleParkedInputForeignCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/parked-input-foreign-check"

.PHONY: native-module-body-check-build
.NOTPARALLEL: native-module-body-check-build
native-module-body-check-build: ## Strict additive body/block contract checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/modulebodycheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/modulebody-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-body-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleBodyCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-body-check"

.PHONY: native-module-produce-check-build
.NOTPARALLEL: native-module-produce-check-build
native-module-produce-check-build: ## Strict structural producer checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/moduleproducecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/moduleproduce-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-produce-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleProduceCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-produce-check"

# A focused selector leaves the default full producer checks and refusals intact.
.PHONY: native-parked-input-routing-check
.NOTPARALLEL: native-parked-input-routing-check
native-parked-input-routing-check: native-module-produce-check-build ## Check source-proven parked producer routing and altered-shape/layout refusals (component only)
	@timeout -k 5 30 "$(BUILD_ROOT)/native-cli/bin/module-produce-check" --parked-routing-only +RTS -M384m -RTS

.PHONY: native-apply-tail-check-build
.NOTPARALLEL: native-apply-tail-check-build
native-apply-tail-check-build: ## Source-derived generic tail application checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/applytailcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/applytail-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix apply-tail-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleApplyTailLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/apply-tail-check"

.PHONY: native-apply-tail-check
native-apply-tail-check: native-apply-tail-check-build ## Run source-derived Apply/VOID/frame-order and refusal regressions (component checks, not compiled-Haskell qualification)
	@timeout -k 5 30 "$(BUILD_ROOT)/native-cli/bin/apply-tail-check" +RTS -M384m -RTS

.PHONY: native-static-import-check-build native-static-import-check
.NOTPARALLEL: native-static-import-check-build
native-static-import-check-build: ## Build exact source-field provenance and refusal regressions for imported static values
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/staticimportcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/staticimportcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix static-import-check \
	  -main-is Main native-hs/plan-model/StaticImportSourceCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/static-import-check"

native-static-import-check: native-static-import-check-build ## Run actual captured-userError metadata and exact source/request forgery refusals (not installed/JVM qualification)
	@timeout -k 5 30 "$(BUILD_ROOT)/native-cli/bin/static-import-check" +RTS -M384m -RTS

.PHONY: native-ref-case-check-build
.NOTPARALLEL: native-ref-case-check-build
native-ref-case-check-build: ## Source-derived REF case and continuation checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/refcasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/refcase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix ref-case-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleRefCaseLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/ref-case-check"

.PHONY: native-ref-case-check
native-ref-case-check: native-ref-case-check-build ## Run source-derived REF case/source-layout/frame-rooting and refusal regressions (component checks, not compiled-Haskell qualification)
	@ulimit -t 60 && timeout -k 5 30 "$(BUILD_ROOT)/native-cli/bin/ref-case-check" +RTS -M384m -RTS

PARKED_INPUT_JSTG ?= tests/e2e/fixtures/source-to-jar-demo/stdin-wakeup/Main.jstg.json
.PHONY: native-parked-input-check-build
native-parked-input-check-build: ## Source-derived parked-input nested-case family checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/parkedinputcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/parked-input-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix parked-input-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleParkedInputLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/parked-input-check"

.PHONY: native-parked-input-check
native-parked-input-check: native-parked-input-check-build ## Run source-derived parked-input nested-case family and refusal regressions (component checks, not compiled-Haskell qualification)
	@ulimit -t 60 && timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/parked-input-check" "$(PARKED_INPUT_JSTG)" +RTS -M384m -RTS

.PHONY: native-parked-input-foreign-check-build
native-parked-input-foreign-check-build: ## Source-derived parked-input foreign-call family checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/parkedinputforeigncheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/parked-input-foreign-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix parked-input-foreign-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleParkedInputForeignCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/parked-input-foreign-check"

.PHONY: native-parked-input-foreign-check
native-parked-input-foreign-check: native-parked-input-foreign-check-build ## Run source-derived parked-input foreign-call family regressions (component checks, not compiled-Haskell qualification)
	@ulimit -t 60 && timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/parked-input-foreign-check" "$(PARKED_INPUT_JSTG)" +RTS -M384m -RTS

.PHONY: native-module-tail-lower-check-build
native-module-tail-lower-check-build: ## Strict Hello tail-call producer checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/moduletailcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/moduletail-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-tail-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleTailLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-tail-lower-check"

.PHONY: native-module-scaffold-check-build
.NOTPARALLEL: native-module-scaffold-check-build
native-module-scaffold-check-build: ## Strict module scaffold assembly checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/modulescaffoldcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/modulescaffold-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-scaffold-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleScaffoldCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-scaffold-check"

.PHONY: native-module-tail-vs-vector-check-build
.NOTPARALLEL: native-module-tail-vs-vector-check-build
native-module-tail-vs-vector-check-build: ## Strict producer-vs-vector acceptance checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/moduletailvsvectorcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/moduletailvsvector-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-tail-vs-vector-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleTailVsVectorCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-tail-vs-vector-check"

.PHONY: native-module-collection-mutant-check-build
.NOTPARALLEL: native-module-collection-mutant-check-build
native-module-collection-mutant-check-build: ## Strict bound-collection mutant checks (exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata, plus shared PlanRoute lane closure for ModuleCollection; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/modulecollectionmutantcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/modulecollectionmutant-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-collection-mutant-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleCollectionMutantCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-collection-mutant-check"

.PHONY: native-module-production-check-build
.NOTPARALLEL: native-module-production-check-build
native-module-production-check-build: ## Strict production-path regression checks (same closure/packages as native-module-collection-mutant-check-build; hand-built modules through the collection seam plus envelope refusal gate; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/moduleproductioncheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/moduleproduction-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix module-production-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleProductionCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/module-production-check"

.PHONY: native-finished-method-check-build
.NOTPARALLEL: native-finished-method-check-build
native-finished-method-check-build: ## Strict finished-method carrier checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/finishedmethodcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/finishedmethod-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix finished-method-check \
	  -main-is Main \
	  native-hs/plan-model/FinishedMethodCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/finished-method-check"

.NOTPARALLEL: native-finished-body-adapter-check-build
native-finished-body-adapter-check-build: ## Strict single-job build of the pure closed-body adapter check (same qualified argv/packages as native-finished-method-check-build; exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/finishedbodyadaptercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/finishedbodyadapter-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix finished-body-adapter-check \
	  -main-is Main \
	  native-hs/plan-model/FinishedBodyAdapterCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/finished-body-adapter-check"

.PHONY: native-classfile-writer-check-build
.NOTPARALLEL: native-classfile-writer-check-build
native-classfile-writer-check-build: ## Strict single-job build of the pure-Haskell classfile writer check (same qualified argv shape as native-finished-body-adapter-check-build; exact -i closure classfile-writer, plan-model, jstg-reader, jstg-ast, link-metadata, metadata-reachability plus the producer lane closure (ModuleEnvelope general-path parity); base/bytestring/containers/directory/filepath/process/unix packages; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/classfilewritercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/classfilewriter-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/classfile-writer -inative-hs/cli-help -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata -inative-hs/metadata-reachability $(PLAN_ROUTE_LANE_INCLUDES) \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix classfile-writer-check \
	  -main-is Main \
	  native-hs/classfile-writer/ghcd_posix_ipc.c \
	  native-hs/classfile-writer/ClassFileWriterCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/classfile-writer-check"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/classfile-writer -inative-hs/cli-help -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata -inative-hs/metadata-reachability \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix jvm-unknown-java25-ghc \
	  -main-is Main \
	  native-hs/classfile-writer/ghcd_posix_ipc.c \
	  native-hs/classfile-writer/PureCompilerMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/jvm-unknown-java25-ghc"

.PHONY: native-classfile-writer-check
native-classfile-writer-check: native-classfile-writer-check-build rts-build ## Run the pure-Haskell classfile writer check, then verify and execute the emitted ArithSample/RichSample classes with ClassFile.verify plus the real RTS Fiber (pure legs, owned binary and scratch dir, stdin closed)
	@set -eu; \
	timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/classfile-writer-check" </dev/null; \
	OUT="$(BUILD_ROOT)/tmp/native-classfile-writer-jvm"; rm -rf "$$OUT"; mkdir -p "$$OUT/classes" "$$OUT/emit"; \
	$(LOCAL_CHECK_TIMEOUT) "$(BUILD_ROOT)/native-cli/bin/classfile-writer-check" --emit-arithmetic-dir "$$OUT/emit" </dev/null; \
	timeout -k 60 600 javac --release 25 -Xlint:all -Werror -cp "$(BUILD_ROOT)/jvm/rts" -d "$$OUT/classes" jvm/compiler/test/ghcjvm/compiler/finished/NativeClassFileWriterJvmCheck.java; \
	timeout -k 10 300 java -Xmx1g -Xverify:all -XX:ActiveProcessorCount=4 -cp "$$OUT/classes:$(BUILD_ROOT)/jvm/rts:$$OUT/emit" ghcjvm.compiler.finished.NativeClassFileWriterJvmCheck "$$OUT/emit" </dev/null

.PHONY: check-cli-help
.NOTPARALLEL: check-cli-help
check-cli-help: ## Build and run the structured CLI help/completions check (pure Haskell, no runtime needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/clihelpcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/cli-help-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package process -package directory \
	  -inative-hs/cli-help \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix cli-help-and-completions-check \
	  -main-is Main \
	  native-hs/cli-help/CliHelpAndCompletionsCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/cli-help-and-completions-check"; \
	timeout -k 10 120 "$(BUILD_ROOT)/native-cli/bin/cli-help-and-completions-check" </dev/null

.PHONY: native-ref-tail-lower-check-build
.NOTPARALLEL: native-ref-tail-lower-check-build
native-ref-tail-lower-check-build: ## Strict single-job build of the closed REF/VOID tail producer check (same qualified argv/packages as native-finished-method-check-build; exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/reftaillowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/reftaillower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix ref-tail-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleRefTailLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/ref-tail-lower-check"

.PHONY: native-ref-tail-join-check-build
.NOTPARALLEL: native-ref-tail-join-check-build
native-ref-tail-join-check-build: ## Strict single-job build of the coordinator-owned REF/VOID assembly join check (same qualified argv/packages as native-ref-tail-lower-check-build; exact -i closure plan-model, jstg-reader, jstg-ast, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/reftailjoincheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/reftailjoin-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix ref-tail-join-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleRefTailJoinCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/ref-tail-join-check"

native-int-arithmetic-check-build: ## Strict single-job build of the Int# arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intarithmetic-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intarithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-arithmetic-check \
	  native-hs/plan-int-arithmetic/IntArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-arithmetic-check"

native-int-predicate-check-build: ## Strict single-job build of the Int# predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intpredicate-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intpredicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-predicate-check \
	  native-hs/plan-int-predicate/IntPredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-predicate-check"

native-int-chain-check-build: ## Strict single-job build of the Int# chain projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-chain, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intchain-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intchain-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-chain -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-chain-check \
	  native-hs/plan-int-chain/IntChainCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-chain-check"

native-int-negate-check-build: ## Strict single-job build of the Int# negate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-negate, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intnegate-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intnegate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-negate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-negate-check \
	  native-hs/plan-int-negate/IntNegateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-negate-check"

native-int-chain-three-check-build: ## Strict single-job build of the Int# chain-three projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-chain-three, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intchainthree-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intchainthree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-chain-three -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-chain-three-check \
	  native-hs/plan-int-chain-three/IntChainThreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-chain-three-check"

native-int-ordercase-check-build: ## Strict single-job build of the Int# order/neq-case projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-ordercase, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intordercase-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intordercase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-ordercase -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-ordercase-check \
	  native-hs/plan-int-ordercase/IntOrderCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-ordercase-check"

native-word-check-build: ## Strict single-job build of the Word# projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-check \
	  native-hs/plan-word/WordProjectCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-check"

native-word-complement-check-build: ## Strict single-job build of the Word# complement projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-complement, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordcomplementcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordcomplement-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-complement -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-complement-check \
	  native-hs/plan-word-complement/WordComplementCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-complement-check"

native-word-literal-check-build: ## Strict single-job build of the Word# literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-literal, plan-word, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-literal -inative-hs/plan-word -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-literal-check \
	  native-hs/plan-word-literal/WordLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-literal-check"

native-word-cast-check-build: ## Strict single-job build of the Word cast projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-cast, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordcastcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordcast-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-cast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-cast-check \
	  native-hs/plan-word-cast/WordCastCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-cast-check"

native-word-bit-check-build: ## Strict single-job build of the Word bitwise projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-bit, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-bit -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-check \
	  native-hs/plan-word-bit/WordBitCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-check"

native-word-bit-literal-check-build: ## Strict single-job build of the Word bitwise-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-bit-literal, plan-word-bit, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-bit-literal -inative-hs/plan-word-bit -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-literal-check \
	  native-hs/plan-word-bit-literal/WordBitLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-literal-check"

native-int-bit-check-build: ## Strict single-job build of the Int bitwise projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-bit, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intbitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intbit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-bit -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-bit-check \
	  native-hs/plan-int-bit/IntBitCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-bit-check"

native-int-bit-literal-check-build: ## Strict single-job build of the Int bitwise-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-bit-literal, plan-int-bit, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intbitliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intbitliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-bit-literal-check \
	  native-hs/plan-int-bit-literal/IntBitLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-bit-literal-check"

native-int64-to-int-check-build: ## Strict single-job build of the Int64-to-Int projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-to-int, plan-int-bit, plan-int-bit-literal, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64tointcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64toint-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-to-int -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-to-int-check \
	  native-hs/plan-int64-to-int/Int64ToIntCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-to-int-check"

native-int-shift-literal-check-build: ## Strict single-job build of the Int shift-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-shift-literal, plan-int-bit, plan-int-bit-literal, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intshiftliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intshiftliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-shift-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-shift-literal-check \
	  native-hs/plan-int-shift-literal/IntShiftLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-shift-literal-check"

native-word-shift-literal-check-build: ## Strict single-job build of the Word shift-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-shift-literal, plan-int-bit, plan-int-bit-literal, plan-int64-to-int, plan-int-shift-literal, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordshiftliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordshiftliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-shift-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-shift-literal-check \
	  native-hs/plan-word-shift-literal/WordShiftLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-shift-literal-check"

native-int-shift-check-build: ## Strict single-job build of the dynamic Int shift projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-shift, plan-int-arithmetic, plan-int-shift-literal, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intshiftcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intshift-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-shift -inative-hs/plan-int-arithmetic -inative-hs/plan-int-shift-literal -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-shift-check \
	  native-hs/plan-int-shift/IntShiftCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-shift-check"

native-word-shift-check-build: ## Strict single-job build of the dynamic Word shift projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-shift, plan-equality, plan-int-arithmetic, plan-int-shift-literal, plan-word-shift-literal, plan-word, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordshiftcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordshift-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-shift -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-shift-check \
	  native-hs/plan-word-shift/WordShiftCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-shift-check"

native-word-equality-check-build: ## Strict single-job build of the Word equality projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-equality, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordequalitycheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordequality-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-equality -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-equality-check \
	  native-hs/plan-word-equality/WordEqualityCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-equality-check"

native-word-order-check-build: ## Strict single-job build of the Word order projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-order, plan-word, plan-int-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordordercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordorder-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-order -inative-hs/plan-word -inative-hs/plan-int-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-order-check \
	  native-hs/plan-word-order/WordOrderCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-order-check"

native-char-predicate-check-build: ## Strict single-job build of the Char# predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-char-predicate, plan-word-order, plan-int-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/charpredicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/charpredicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-char-predicate -inative-hs/plan-word-order -inative-hs/plan-int-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix char-predicate-check \
	  native-hs/plan-char-predicate/CharPredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/char-predicate-check"

native-char-ord-check-build: ## Strict single-job build of the Char# ord projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-char-ord, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/charordcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/charord-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-char-ord -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix char-ord-check \
	  native-hs/plan-char-ord/CharOrdCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/char-ord-check"

native-char-chr-check-build: ## Strict single-job build of the Char# chr projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-char-chr, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/charchrcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/charchr-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-char-chr -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix char-chr-check \
	  native-hs/plan-char-chr/CharChrCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/char-chr-check"

native-float-add-literal-check-build: ## Strict single-job build of the Float# plus-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-float-add-literal, plan-float-add, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floataddliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floataddliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-float-add-literal -inative-hs/plan-float-add -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-add-literal-check \
	  native-hs/plan-float-add-literal/FloatAddLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-add-literal-check"

native-double-add-literal-check-build: ## Strict single-job build of the Double# plus-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-double-add-literal, plan-double-add, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doubleaddliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doubleaddliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-double-add-literal -inative-hs/plan-double-add -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-add-literal-check \
	  native-hs/plan-double-add-literal/DoubleAddLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-add-literal-check"

native-float-mul-literal-check-build: ## Strict single-job build of the Float# times-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-float-mul-literal, plan-fp-multiply, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatmulliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatmulliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-float-mul-literal -inative-hs/plan-fp-multiply -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-mul-literal-check \
	  native-hs/plan-float-mul-literal/FloatMulLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-mul-literal-check"

native-double-mul-literal-check-build: ## Strict single-job build of the Double# star-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-double-mul-literal, plan-fp-multiply, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doublemulliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doublemulliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-double-mul-literal -inative-hs/plan-fp-multiply -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-mul-literal-check \
	  native-hs/plan-double-mul-literal/DoubleMulLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-mul-literal-check"

native-float-div-literal-check-build: ## Strict single-job build of the Float# divide-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-float-div-literal, plan-fp-divide, plan-model, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatdivliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatdivliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-float-div-literal -inative-hs/plan-fp-divide -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-div-literal-check \
	  native-hs/plan-float-div-literal/FloatDivLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-div-literal-check"

native-double-div-literal-check-build: ## Strict single-job build of the Double# divide-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-double-div-literal, plan-fp-divide, plan-model, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doubledivliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doubledivliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-double-div-literal -inative-hs/plan-fp-divide -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-div-literal-check \
	  native-hs/plan-double-div-literal/DoubleDivLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-div-literal-check"

native-float-sub-literal-check-build: ## Strict single-job build of the Float# subtract-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-float-sub-literal, plan-fp-subtract, plan-model, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatsubliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatsubliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-float-sub-literal -inative-hs/plan-fp-subtract -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-sub-literal-check \
	  native-hs/plan-float-sub-literal/FloatSubLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-sub-literal-check"

native-double-sub-literal-check-build: ## Strict single-job build of the Double# subtract-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-double-sub-literal, plan-fp-subtract, plan-model, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doublesubliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doublesubliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-double-sub-literal -inative-hs/plan-fp-subtract -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-sub-literal-check \
	  native-hs/plan-double-sub-literal/DoubleSubLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-sub-literal-check"

native-word-quot-rem-check-build: ## Strict single-job build of the Word unsigned quot/rem projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-quot-rem, plan-model, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordquotremcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordquotrem-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-quot-rem-check \
	  native-hs/plan-word-quot-rem/WordQuotRemCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-quot-rem-check"

.PHONY: native-int-quot-rem-check-build native-int-quot-rem-route-check-build
.NOTPARALLEL: native-int-quot-rem-check-build native-int-quot-rem-route-check-build
native-int-quot-rem-check-build: ## Strict single-job build of the Int signed quot/rem projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-quot-rem, plan-word-quot-rem, plan-model, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intquotremcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intquotrem-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word-quot-rem -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-quot-rem-check \
	  native-hs/plan-int-quot-rem/IntQuotRemCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-quot-rem-check"

native-int-quot-rem-route-check-build: ## Strict signed Int quot/rem and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intquotremroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intquotremroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-quot-rem-route-check \
	  native-hs/plan-int-quot-rem/IntQuotRemRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-quot-rem-route-check"

native-char-chr-route-check-build: ## Strict Char# chr lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/charchrroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/charchrroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix char-chr-route-check \
	  native-hs/plan-char-chr/CharChrRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/char-chr-route-check"

native-float-mul-literal-route-check-build: ## Strict Float# times-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatmulliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatmulliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-mul-literal-route-check \
	  native-hs/plan-float-mul-literal/FloatMulLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-mul-literal-route-check"

native-double-mul-literal-route-check-build: ## Strict Double# times-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doublemulliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doublemulliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-mul-literal-route-check \
	  native-hs/plan-double-mul-literal/DoubleMulLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-mul-literal-route-check"

native-float-div-literal-route-check-build: ## Strict Float# divide-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatdivliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatdivliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-div-literal-route-check \
	  native-hs/plan-float-div-literal/FloatDivLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-div-literal-route-check"

native-double-div-literal-route-check-build: ## Strict Double# divide-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doubledivliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doubledivliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-div-literal-route-check \
	  native-hs/plan-double-div-literal/DoubleDivLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-div-literal-route-check"

native-float-sub-literal-route-check-build: ## Strict Float# subtract-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatsubliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatsubliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-int64-predicate-literal -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-div-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-sub-literal-route-check \
	  native-hs/plan-float-sub-literal/FloatSubLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-sub-literal-route-check"

native-double-sub-literal-route-check-build: ## Strict Double# subtract-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doublesubliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doublesubliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-int64-predicate-literal -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-sub-literal-route-check \
	  native-hs/plan-double-sub-literal/DoubleSubLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-sub-literal-route-check"

native-float-add-literal-route-check-build: ## Strict Float# plus-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floataddliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floataddliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-add-literal-route-check \
	  native-hs/plan-float-add-literal/FloatAddLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-add-literal-route-check"

native-double-add-literal-route-check-build: ## Strict Double# plus-literal lane and existing-lane classifier controls (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doubleaddliteralroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doubleaddliteralroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-add-literal-route-check \
	  native-hs/plan-double-add-literal/DoubleAddLiteralRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-add-literal-route-check"

native-sized-word-arithmetic-literal-check-build: ## Strict single-job build of the sized Word8/Word16/Word32 arithmetic-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-arithmetic-literal, plan-word8-arithmetic, plan-word16-32-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordarithlitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordarithlit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-word8-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-arithmetic-literal-check \
	  native-hs/plan-sized-word-arithmetic-literal/SizedWordArithmeticLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-arithmetic-literal-check"

native-char-predicate-literal-check-build: ## Strict single-job build of the Char# predicate-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-char-predicate-literal, plan-char-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/charpredicatelitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/charpredicatelit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-char-predicate-literal -inative-hs/plan-char-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix char-predicate-literal-check \
	  native-hs/plan-char-predicate-literal/CharPredicateLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/char-predicate-literal-check"

native-sized-int-arithmetic-literal-check-build: ## Strict single-job build of the sized Int8 arithmetic-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-int-arithmetic-literal, plan-int8-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintarithlitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintarithlit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-int8-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-arithmetic-literal-check \
	  native-hs/plan-sized-int-arithmetic-literal/SizedIntArithmeticLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-arithmetic-literal-check"

native-boot-validation-check-build: ## Strict single-job build of the boot-validation module check (same qualified argv/packages as native-jar-check-build; exact -i closure boot-validation, jstg-input, jstg-validate, jstg-reader; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidationcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidation-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package directory -package filepath -package text \
	  -inative-hs/boot-validation -inative-hs/jstg-input -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validation-check \
	  native-hs/boot-validation/BootValidationCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validation-check"

.PHONY: native-boot-native-gate-check-build
.NOTPARALLEL: native-boot-native-gate-check-build
native-boot-native-gate-check-build: ## Strict single-job build of the automatic native boot gate check (same argv/closure as native-boot-validation-check-build plus text package; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootnativegatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootnativegate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package directory -package filepath -package text \
	  -inative-hs/boot-validation -inative-hs/jstg-input -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-native-gate-check \
	  -main-is Main \
	  native-hs/boot-validation/BootNativeGateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-native-gate-check"

native-boot-validator-cli-check-build: ## Strict single-job build of the validator-CLI contract check (same qualified argv/packages as native-jar-check-build; exact -i closure boot-validator-cli; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidatorclicheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidatorcli-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/boot-validator-cli \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validator-cli-check \
	  native-hs/boot-validator-cli/BootValidatorCliCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validator-cli-check"

native-boot-validator-run-check-build: ## Strict single-job build of the supervised boot-validator consumer check (same qualified argv as native-jar-check-build with the base/directory/filepath/unix consumer package set; exact -i closure boot-validator-cli + boot-validator-sandbox + proc-adapter + boot-phase-timing; separate owned obj/dumps; snapshot IO legs use an owned temp staging dir, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidatorruncheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidatorrun-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/proc-adapter -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validator-run-check \
	  native-hs/boot-validator-cli/BootValidatorRunCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validator-run-check"

native-boot-validator-diag-check-build: ## Strict single-job build of the validator refusal diagnostic-context check (same qualified argv as native-boot-validator-run-check-build with the base/directory/filepath/unix package set; exact -i closure boot-validator-cli + boot-validator-sandbox + proc-adapter + native-pipeline + boot-phase-timing; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidatordiagcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidator-diag-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/proc-adapter -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validator-diag-check \
	  -main-is BootValidatorDiagCheck.main native-hs/boot-validator-cli/BootValidatorDiagCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validator-diag-check"

native-boot-validator-sandbox-check-build: ## Strict single-job build of the read-only sandbox argv/policy check (same qualified argv as native-jar-check-build with the base/filepath package set; exact -i closure boot-validator-sandbox; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidatorsandboxcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidator-sandbox-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package filepath \
	  -inative-hs/boot-validator-sandbox \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validator-sandbox-check \
	  native-hs/boot-validator-sandbox/BootValidatorSandboxCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validator-sandbox-check"

native-boot-validator-policy-check-build: ## Strict single-job build of the validator policy-file ownership check (same qualified argv as native-jar-check-build with the base/directory/filepath/unix consumer package set; exact -i closure boot-validator-sandbox; separate owned obj/dumps; policy IO legs use owned temp dirs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidatorpolicycheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidator-policy-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/boot-validator-sandbox \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validator-policy-check \
	  native-hs/boot-validator-sandbox/BootValidatorPolicyFileCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validator-policy-check"

native-compiler-policy-check-build: ## Strict single-job build of the per-stage compiler policy/argv helper check (same qualified argv as native-boot-validator-policy-check-build with the base/directory/filepath/unix package set; exact -i closure boot-validator-sandbox; separate owned obj/dumps; staging legs use owned temp dirs, no tools needed; source lands via the compiler-policy loan intake, do NOT wire into aggregates before then)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/compilerpolicycheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/compiler-policy-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/boot-validator-sandbox \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix compiler-policy-check \
	  native-hs/boot-validator-sandbox/CompilerPolicyCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/compiler-policy-check"

.PHONY: native-supervised-capture-check-build
.NOTPARALLEL: native-supervised-capture-check-build
native-supervised-capture-check-build: ## Strict single-job build of the supervised capture check (same qualified argv as native-compiler-policy-check-build with the base/unix package set only; exact -i closure proc-adapter + boot-phase-timing + native-pipeline; separate owned obj/dumps; noargs refusal legs spawn nothing)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/supervisedcapturecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/supervised-capture-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package unix \
	  -inative-hs/proc-adapter -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix supervised-capture-check \
	  native-hs/proc-adapter/SupervisedCaptureCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/supervised-capture-check"

.PHONY: native-supervised-capture-check
native-supervised-capture-check: native-supervised-capture-check-build ## Run the capture check refusal legs (cwd refusals included; spawns nothing), bounded
	@timeout -k 10 120 "$(BUILD_ROOT)/native-cli/bin/supervised-capture-check"

.PHONY: native-supervised-capture-check-machinery
.NOTPARALLEL: native-supervised-capture-check-machinery
native-supervised-capture-check-machinery: native-supervised-capture-check-build ## Run the capture check live-machinery legs (yes-child cancel/fd probes), bounded, stdin closed
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/supervised-capture-check" --live-machinery </dev/null

.PHONY: native-supervised-capture-check-live
.NOTPARALLEL: native-supervised-capture-check-live
native-supervised-capture-check-live: native-supervised-capture-check-build supervisor-build ## Run the capture check live-supervisor legs (old positives plus new child-dir probes) with the frozen supervisor, bounded, stdin closed
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/supervised-capture-check" --live-supervisor "$(SUPERVISOR_BIN_DEFAULT)" </dev/null

native-stage-policy-io-check-build: ## Strict single-job build of the per-stage policy IO staging check (same qualified argv as native-compiler-policy-check-build with the base/directory/filepath/unix package set; exact -i closure boot-validator-sandbox + installed-resources + jstg-reader; separate owned obj/dumps; staging legs use owned temp dirs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stagepolicyiocheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stage-policy-io-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/boot-validator-sandbox -inative-hs/installed-resources -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stage-policy-io-check \
	  native-hs/boot-validator-sandbox/StagePolicyIOCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stage-policy-io-check"

native-stage-policy-os-probe-check-build: ## Strict single-job build of the staged-policy host OS probe check (same qualified argv as native-stage-policy-io-check-build with the base/directory/filepath/unix/bytestring/text package set; exact -i closure stage-policy-os-probe + boot-validator-sandbox + proc-adapter + native-driver + installed-resources + jstg-input + jstg-reader + boot-phase-timing + native-pipeline; separate owned obj/dumps; the built check takes bound tool/hash argv from the qualification harness and stages real sandboxed children, no tools baked in)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stagepolicyosprobecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stage-policy-os-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/stage-policy-os-probe -inative-hs/boot-validator-sandbox -inative-hs/proc-adapter -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/installed-resources -inative-hs/jstg-input -inative-hs/jstg-reader -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stage-policy-os-probe-check \
	  native-hs/stage-policy-os-probe/StagePolicyOsProbeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stage-policy-os-probe-check"

native-boot-validator-snapshot-timing-check-build: ## Strict single-job build of the snapshot phase-timing check (same qualified argv as native-boot-validator-run-check-build with the base/directory/filepath/unix package set; exact -i closure boot-validator-cli + native-pipeline; separate owned obj/dumps; timing IO legs use owned temp dirs, no tools needed; source lands via the snapshot-phase-timing loan intake, do NOT wire into aggregates before then)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootvalidatorsnapshottimingcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootvalidator-snapshot-timing-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix \
	  -inative-hs/boot-validator-cli -inative-hs/native-pipeline \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-validator-snapshot-timing-check \
	  native-hs/boot-validator-cli/BootValidatorSnapshotTimingCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-validator-snapshot-timing-check"

native-int-arithmetic-literal-check-build: ## Strict single-job build of the Int arithmetic-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-arithmetic-literal, plan-int-arithmetic, plan-int-bit-literal, plan-int-negate, plan-word-literal, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intarithmeticliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intarithmeticliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-arithmetic -inative-hs/plan-int-bit-literal -inative-hs/plan-int-negate -inative-hs/plan-word-literal -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-arithmetic-literal-check \
	  native-hs/plan-int-arithmetic-literal/IntArithmeticLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-arithmetic-literal-check"

native-int-complement-check-build: ## Strict single-job build of the Int complement projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-complement, plan-int-bit, plan-int-negate, plan-word-complement, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intcomplementcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intcomplement-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-complement -inative-hs/plan-int-bit -inative-hs/plan-int-negate -inative-hs/plan-word-complement -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-complement-check \
	  native-hs/plan-int-complement/IntComplementCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-complement-check"

native-int-predicate-literal-check-build: ## Strict single-job build of the Int predicate-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-predicate-literal, plan-equality, plan-int64-to-int, plan-int-arithmetic, plan-int-bit, plan-int-bit-literal, plan-int-chain, plan-int-chain-three, plan-int-negate, plan-int-ordercase, plan-int-shift-literal, plan-word-bit, plan-word-bit-literal, plan-word-cast, plan-word-complement, plan-word-equality, plan-word-literal, plan-word-order, plan-word, plan-word-shift-literal, plan-int-arithmetic-literal, plan-int-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intpredicateliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intpredicateliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-predicate-literal -inative-hs/plan-equality -inative-hs/plan-int64-to-int -inative-hs/plan-int-arithmetic -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-negate -inative-hs/plan-int-ordercase -inative-hs/plan-int-shift-literal -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-word-cast -inative-hs/plan-word-complement -inative-hs/plan-word-equality -inative-hs/plan-word-literal -inative-hs/plan-word-order -inative-hs/plan-word -inative-hs/plan-word-shift-literal -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-predicate-literal-check \
	  native-hs/plan-int-predicate-literal/IntPredicateLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-predicate-literal-check"

native-word-predicate-literal-check-build: ## Strict single-job build of the Word predicate-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-predicate-literal, plan-word-order, plan-word-equality, plan-word-bit-literal, plan-word-literal, plan-word, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordpredicateliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordpredicateliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-predicate-literal -inative-hs/plan-word-order -inative-hs/plan-word-equality -inative-hs/plan-word-bit-literal -inative-hs/plan-word-literal -inative-hs/plan-word -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-predicate-literal-check \
	  native-hs/plan-word-predicate-literal/WordPredicateLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-predicate-literal-check"

native-int-to-int64-check-build: ## Strict single-job build of the Int-to-Int64 projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, plan-int-arithmetic, plan-int64-to-int, plan-int-bit, plan-int-bit-literal, plan-int-chain, plan-int-chain-three, plan-int-negate, plan-int-ordercase, plan-int-predicate, plan-word-bit, plan-word-bit-literal, plan-word-cast, plan-word-complement, plan-word-literal, plan-word, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/inttoint64check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/inttoint64-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-arithmetic -inative-hs/plan-int64-to-int -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-negate -inative-hs/plan-int-ordercase -inative-hs/plan-int-predicate -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-word-cast -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word -inative-hs/plan-model -inative-hs/plan-equality \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-to-int64-check \
	  native-hs/plan-int-to-int64/IntToInt64Check.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-to-int64-check"

native-word64-cast-check-build: ## Strict single-job build of the Word64-cast projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-cast, plan-int-narrow, plan-word-narrow, plan-int-arithmetic, plan-int-chain, plan-int-chain-three, plan-int-negate, plan-int-ordercase, plan-int-predicate, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, plan-int64-to-int, plan-word-cast, plan-word-complement, plan-word-literal, plan-word, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64castcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64cast-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-cast -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-arithmetic -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-negate -inative-hs/plan-int-ordercase -inative-hs/plan-int-predicate -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int64-to-int -inative-hs/plan-word-cast -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word -inative-hs/plan-model -inative-hs/plan-equality \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-cast-check \
	  native-hs/plan-word64-cast/Word64CastCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-cast-check"

native-int64-word64-cast-check-build: ## Strict single-job build of the Int64-Word64-cast projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-word64-cast, plan-int64-to-int, plan-int-arithmetic, plan-int-bit, plan-int-bit-literal, plan-int-chain, plan-int-chain-three, plan-int-negate, plan-int-ordercase, plan-int-predicate, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, plan-word-bit, plan-word-bit-literal, plan-word-cast, plan-word-complement, plan-word-literal, plan-word, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64word64castcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64word64cast-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-to-int -inative-hs/plan-int-arithmetic -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-negate -inative-hs/plan-int-ordercase -inative-hs/plan-int-predicate -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-word-cast -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word -inative-hs/plan-model -inative-hs/plan-equality \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-word64-cast-check \
	  native-hs/plan-int64-word64-cast/Int64Word64CastCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-word64-cast-check"

native-int-narrow-check-build: ## Strict single-job build of the Int-narrow projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-narrow, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intnarrowcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intnarrow-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-narrow -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-model -inative-hs/plan-equality \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-narrow-check \
	  native-hs/plan-int-narrow/IntNarrowCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-narrow-check"

native-word-narrow-check-build: ## Strict single-job build of the Word-narrow projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-narrow, plan-int-arithmetic, plan-int-chain, plan-int-chain-three, plan-int-negate, plan-int-ordercase, plan-int-predicate, plan-word-cast, plan-word-complement, plan-word-literal, plan-word, plan-word-shift-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordnarrowcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordnarrow-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-narrow -inative-hs/plan-int-arithmetic -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-negate -inative-hs/plan-int-ordercase -inative-hs/plan-int-predicate -inative-hs/plan-word-cast -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word -inative-hs/plan-word-shift-literal -inative-hs/plan-model -inative-hs/plan-equality \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-narrow-check \
	  native-hs/plan-word-narrow/WordNarrowCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-narrow-check"

native-word-chain-check-build: ## Strict single-job build of the Word-chain projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-chain, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordchaincheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordchain-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-chain -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-chain-check \
	  native-hs/plan-word-chain/WordChainCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-chain-check"

native-int64-arithmetic-check-build: ## Strict single-job build of the Int64 arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64arithmeticcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64arithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-arithmetic-check \
	  native-hs/plan-int64-arithmetic/Int64ArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-arithmetic-check"

native-int8-arithmetic-check-build: ## Strict single-job build of the Int8 arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int8-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int8arithmeticcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int8arithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int8-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int8-arithmetic-check \
	  native-hs/plan-int8-arithmetic/Int8ArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int8-arithmetic-check"

native-word8-arithmetic-check-build: ## Strict single-job build of the Word8 arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word8-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word8arithmeticcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word8arithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word8-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word8-arithmetic-check \
	  native-hs/plan-word8-arithmetic/Word8ArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word8-arithmetic-check"

native-int16-32-arithmetic-check-build: ## Strict single-job build of the Int16/32 arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int16-32-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int1632arithmeticcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int1632arithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int16-32-arithmetic-check \
	  native-hs/plan-int16-32-arithmetic/Int1632ArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int16-32-arithmetic-check"

native-word16-32-arithmetic-check-build: ## Strict single-job build of the Word16/32 arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word16-32-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word1632arithmeticcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word1632arithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word16-32-arithmetic-check \
	  native-hs/plan-word16-32-arithmetic/Word1632ArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word16-32-arithmetic-check"

native-float-add-check-build: ## Strict single-job build of the Float addition projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-float-add, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floataddcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatadd-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-float-add -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-add-check \
	  native-hs/plan-float-add/FloatAddCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-add-check"

native-double-add-check-build: ## Strict single-job build of the Double addition projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-double-add, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doubleaddcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doubleadd-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-add-check \
	  native-hs/plan-double-add/DoubleAddCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-add-check"

native-float-mul-check-build: ## Strict single-job build of the Float multiply projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-fp-multiply, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatmulcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatmul-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-mul-check \
	  native-hs/plan-fp-multiply/FloatMulCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-mul-check"

native-double-mul-check-build: ## Strict single-job build of the Double multiply projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-fp-multiply, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doublemulcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doublemul-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-mul-check \
	  native-hs/plan-fp-multiply/DoubleMulCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-mul-check"

native-float-div-check-build: ## Strict single-job build of the Float divide projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-fp-divide, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/floatdivcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/floatdiv-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-divide -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix float-div-check \
	  native-hs/plan-fp-divide/FloatDivCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/float-div-check"

native-double-div-check-build: ## Strict single-job build of the Double divide projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-fp-divide, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/doubledivcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/doublediv-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-divide -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix double-div-check \
	  native-hs/plan-fp-divide/DoubleDivCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/double-div-check"

.PHONY: native-fp-convert-check-build native-fp-convert-route-check-build
.NOTPARALLEL: native-fp-convert-check-build native-fp-convert-route-check-build
native-fp-convert-check-build: ## Strict Float<->Double conversion projector/model/refusal checks (exact -i closure plan-fp-convert, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder; no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpconvertcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpconvert-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-convert-check \
	  native-hs/plan-fp-convert/FpConvertCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-convert-check"

native-fp-convert-route-check-build: ## Strict Float<->Double conversion and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpconvertroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpconvertroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-convert-route-check \
	  native-hs/plan-fp-convert/FpConvertRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-convert-route-check"


.PHONY: native-fp-sqrt-check-build native-fp-sqrt-route-check-build
.NOTPARALLEL: native-fp-sqrt-check-build native-fp-sqrt-route-check-build
native-fp-sqrt-check-build: ## Strict Float/Double sqrt projector/model/refusal checks (exact -i closure plan-fp-sqrt, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder; no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpsqrtcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpsqrt-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-fp-sqrt -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-sqrt-check \
	  native-hs/plan-fp-sqrt/FpSqrtCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-sqrt-check"

native-fp-sqrt-route-check-build: ## Strict Float/Double sqrt lane and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpsqrtroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpsqrtroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-sqrt-route-check \
	  native-hs/plan-fp-sqrt/FpSqrtRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-sqrt-route-check"

native-fp-compare-check-build: ## Strict single-job build of the Float#/Double# comparison projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-fp-compare, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpcomparecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpcompare-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-compare -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-compare-check \
	  native-hs/plan-fp-compare/FpCompareCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-compare-check"

native-fp-compare-emit-check-build: ## Strict single-job build of the Float#/Double# comparison emitter check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-fp-compare-emit, plan-fp-compare, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpcompareemitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpcompareemit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-compare-emit-check \
	  native-hs/plan-fp-compare-emit/FpCompareEmitCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-compare-emit-check"

native-fp-compare-case-check-build: ## Strict single-job build of the Float#/Double# comparison-case projector check (same qualified argv/packages as native-fp-compare-check-build; exact -i closure plan-fp-compare-case, plan-model, jstg-reader, jstg-lowerer, worker-encoder, jstg-ast; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpcomparecasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpcomparecase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-compare-case -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-compare-case-check \
	  native-hs/plan-fp-compare-case/FpCompareCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-compare-case-check"

# Reuse input FP_COMPARE_CASE_REUSE_OBJDIR (caller-bound read-only dir holding
# the 115 verified passed route .hi/.o from the sealed
# fpcomparecaseroutecheck-obj closure: 112 top-level modules + Jstg/Ast,
# Jstg/Gate, Jstg/Json; sibling .hi resolve the check Main's imports). The 115
# relative names below are fixed and derived once from that sealed dir: each
# is readability-gated and appended quoted, so paths with spaces work and no
# caller shell syntax can enter the link line. No --make/dependency autobuild,
# no writes to the reuse dir, no copy-time/flags freshness guess; reuse only,
# no speedup claim (cache copies previously recompiled on Flags-changed).
# Without the variable the ELSE branch keeps the original fresh --make build
# byte for byte. Each reuse phase bounded <= 30s.
native-fp-compare-case-route-check-build: ## Strict Float#/Double# comparison-case/legacy routing checks (same route import closure; focused checks, no fixture/JVM execution; optional FP_COMPARE_CASE_REUSE_OBJDIR=<sealed 115-objdir> reuses exact passed .hi/.o: Main -c + explicit link, no --make)
	@set -eu; \
	if [ -n "$${FP_COMPARE_CASE_REUSE_OBJDIR:-}" ]; then \
	  OUTDIR="$(BUILD_ROOT)/native-cli/fpcomparecaseroutecheck-reuse-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpcomparecaseroutecheck-reuse-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	  timeout -k 60 30 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	    -package base -package directory -package filepath -package unix -package bytestring -package text \
	    -i -i"$$FP_COMPARE_CASE_REUSE_OBJDIR" \
	    -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-compare-case-route-check \
	    native-hs/plan-fp-compare-case/FpCompareCaseRouteCheck.hs \
	    -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi" -o "$$OUTDIR/Main.o"; \
	  set --; \
	  for obj in DoubleAdd.o DoubleDiv.o DoubleMul.o EqualProject.o FloatAdd.o FloatDiv.o FloatMul.o FpAbs.o FpBitcast.o FpCompare.o FpCompareCase.o FpCompareEmit.o FpConvert.o FpNegate.o FpSqrt.o FpSubtract.o Int1632Arithmetic.o Int1632Predicate.o Int64Arithmetic.o Int64ArithmeticLiteral.o Int64CaseTree.o Int64Chain.o Int64EqualityCase.o Int64Negate.o Int64OrderCase.o Int64Predicate.o Int64PredicateLiteral.o Int64Shift.o Int64ShiftLiteral.o Int64ToInt.o Int64Word64Cast.o Int8Arithmetic.o Int8Predicate.o IntArithmetic.o IntArithmeticLiteral.o IntBit.o IntBitCaseTree.o IntBitLiteral.o IntCaseTree.o IntChain.o IntChainThree.o IntComplement.o IntJoin.o IntNarrow.o IntNegate.o IntOrderCase.o IntPredicate.o IntPredicateLiteral.o IntPrimitiveCase.o IntShift.o IntShiftLiteral.o IntTailCall.o IntToInt64.o IntNonTailCallFrame.o IntNonTailCallShape.o "Jstg/Ast.o" "Jstg/Gate.o" "Jstg/Json.o" LowerAddLiteral.o Lowerer.o PlanAdmission.o PlanLower.o PlanModel.o PlanRoute.o SizedIntCaseTree.o SizedIntCast.o SizedIntShift.o SizedWordBitCaseTree.o SizedWordCaseTree.o SizedWordCast.o SizedWordComplement.o SizedWordShift.o T1Encoder.o Word1632Arithmetic.o Word1632Predicate.o Word64Arithmetic.o Word64ArithmeticLiteral.o Word64Bit.o Word64BitCaseTree.o Word64BitLiteral.o Word64CaseTree.o Word64Cast.o Word64EqualityCase.o Word64Not.o Word64OrderCase.o Word64Predicate.o Word64PredicateLiteral.o Word64Shift.o Word64ShiftLiteral.o Word8Arithmetic.o Word8Predicate.o WordBit.o WordBitCaseTree.o WordBitLiteral.o WordBitReverse.o WordByteSwap.o WordCaseTree.o WordCast.o WordChain.o WordClz16.o WordClz32.o WordClz64.o WordClz8.o WordComplement.o WordCtz.o WordEquality.o WordJoin.o WordLiteral.o WordNarrow.o WordOrder.o WordOrderCase.o WordPopCount.o WordPredicateLiteral.o WordPrimitiveCase.o WordProject.o WordShift.o WordShiftLiteral.o; do \
	    test -r "$$FP_COMPARE_CASE_REUSE_OBJDIR/$$obj"; \
	    set -- "$$@" "$$FP_COMPARE_CASE_REUSE_OBJDIR/$$obj"; \
	  done; \
	  timeout -k 60 30 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	    -package base -package directory -package filepath -package unix -package bytestring -package text \
	    -with-rtsopts=-M384m \
	    "$$OUTDIR/Main.o" "$$@" \
	    -o "$(BUILD_ROOT)/native-cli/bin/fp-compare-case-route-check"; \
	else \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpcomparecaseroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpcomparecaseroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-compare-case -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-compare-case-route-check \
	  native-hs/plan-fp-compare-case/FpCompareCaseRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-compare-case-route-check"; \
	fi


native-int-nontail-call-shape-check-build: ## Strict single-job build of the captured Int non-tail source-shape check (same qualified argv/packages as native-fp-compare-case-check-build; exact -i closure plan-int-nontail-call, plan-model, jstg-reader, jstg-lowerer, worker-encoder, jstg-ast; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intnontailcallshapecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intnontailcallshape-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-nontail-call -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-nontail-call-shape-check \
	  native-hs/plan-int-nontail-call/IntNonTailCallShapeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-nontail-call-shape-check"

native-int-nontail-frame-check-build: ## Strict single-job build of the v1.11 non-tail frame projector/pair check (same qualified argv/packages; exact -i closure plan-int-nontail-frame, plan-int-nontail-call plus the shared closure; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intnontailframecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intnontailframe-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-nontail-frame-check \
	  native-hs/plan-int-nontail-frame/IntNonTailCallFrameCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-nontail-frame-check"

native-int-nontail-codec-check-build: ## Strict single-job build of the v1.11 non-tail frame codec regression check (same qualified argv/packages and -i closure as native-int-nontail-frame-check-build; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intnontailcodeccheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intnontailcodec-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-nontail-codec-check \
	  native-hs/plan-int-nontail-frame/IntNonTailCallCodecRegressionCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-nontail-codec-check"

native-fp-negate-check-build: ## Strict build of unary FP negation source/physical-plan checks (existing v1.1 LONG bit gate; no GHC fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpnegatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpnegatecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-fp-negate -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-negate-check \
	  native-hs/plan-fp-negate/FpNegateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-negate-check"

native-word8-predicate-check-build: ## Strict single-job build of the Word8 predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word8-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word8predicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word8predicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word8-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word8-predicate-check \
	  native-hs/plan-word8-predicate/Word8PredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word8-predicate-check"

native-int8-predicate-check-build: ## Strict single-job build of the Int8 predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int8-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int8predicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int8predicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int8-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int8-predicate-check \
	  native-hs/plan-int8-predicate/Int8PredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int8-predicate-check"

native-word16-32-predicate-check-build: ## Strict single-job build of the Word16/32 predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word16-32-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word1632predicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word1632predicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word16-32-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word16-32-predicate-check \
	  native-hs/plan-word16-32-predicate/Word1632PredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word16-32-predicate-check"

native-int16-32-predicate-check-build: ## Strict single-job build of the Int16/32 predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int16-32-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int1632predicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int1632predicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int16-32-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int16-32-predicate-check \
	  native-hs/plan-int16-32-predicate/Int1632PredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int16-32-predicate-check"

native-word64-arithmetic-check-build: ## Strict single-job build of the Word64 arithmetic projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-arithmetic, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64arithmeticcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64arithmetic-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-arithmetic-check \
	  native-hs/plan-word64-arithmetic/Word64ArithmeticCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-arithmetic-check"

native-word-ordercase-check-build: ## Strict single-job build of the Word order-case projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-ordercase, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordordercasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordordercase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-ordercase -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-ordercase-check \
	  native-hs/plan-word-ordercase/WordOrderCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-ordercase-check"

native-word64-bit-check-build: ## Strict single-job build of the Word64 bit projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-bit, plan-word64-arithmetic, plan-word-bit, plan-word, plan-int-arithmetic, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64bitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64bit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-bit -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-bit -inative-hs/plan-word -inative-hs/plan-int-arithmetic -inative-hs/plan-model -inative-hs/plan-equality \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-bit-check \
	  native-hs/plan-word64-bit/Word64BitCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-bit-check"

native-int64-predicate-check-build: ## Strict single-job build of the Int64 predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64predicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64predicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-predicate-check \
	  native-hs/plan-int64-predicate/Int64PredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-predicate-check"

native-word64-predicate-check-build: ## Strict single-job build of the Word64 predicate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-predicate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64predicatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64predicate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-predicate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-predicate-check \
	  native-hs/plan-word64-predicate/Word64PredicateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-predicate-check"

native-int64-negate-check-build: ## Strict single-job build of the Int64 negate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-negate, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64negatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64negate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-negate -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-negate-check \
	  native-hs/plan-int64-negate/Int64NegateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-negate-check"

native-word64-not-check-build: ## Strict single-job build of the Word64 not projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-not, plan-model, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64notcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64not-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-not-check \
	  native-hs/plan-word64-not/Word64NotCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-not-check"

native-int64-arithmetic-literal-check-build: ## Strict single-job build of the Int64 arithmetic-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-arithmetic-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64arithmeticliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64arithmeticliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-arithmetic-literal-check \
	  native-hs/plan-int64-arithmetic-literal/Int64ArithmeticLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-arithmetic-literal-check"

native-int64-chain-check-build: ## Strict single-job build of the Int64 chain projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-chain, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64chaincheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64chain-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-chain -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-chain-check \
	  native-hs/plan-int64-chain/Int64ChainCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-chain-check"

native-int64-equalitycase-check-build: ## Strict single-job build of the Int64 equality-case projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-equalitycase, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64equalitycasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64equalitycase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-equalitycase -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-equalitycase-check \
	  native-hs/plan-int64-equalitycase/Int64EqualityCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-equalitycase-check"

native-int64-predicate-literal-check-build: ## Strict single-job build of the Int64 predicate-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-to-int, plan-int64-predicate, plan-int64-predicate-literal, plan-int-arithmetic, plan-int-bit, plan-int-bit-literal, plan-int-chain, plan-int-chain-three, plan-int-negate, plan-int-ordercase, plan-int-shift-literal, plan-word-bit, plan-word-bit-literal, plan-word-cast, plan-word-complement, plan-word-equality, plan-word-literal, plan-word-order, plan-word, plan-word-shift-literal, plan-int-arithmetic-literal, plan-int-predicate, plan-int-predicate-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64predicateliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64predicateliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-to-int -inative-hs/plan-int64-predicate -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int-arithmetic -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-negate -inative-hs/plan-int-ordercase -inative-hs/plan-int-shift-literal -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-word-cast -inative-hs/plan-word-complement -inative-hs/plan-word-equality -inative-hs/plan-word-literal -inative-hs/plan-word-order -inative-hs/plan-word -inative-hs/plan-word-shift-literal -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-predicate -inative-hs/plan-int-predicate-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-predicate-literal-check \
	  native-hs/plan-int64-predicate-literal/Int64PredicateLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-predicate-literal-check"

native-int64-shift-check-build: ## Strict single-job build of the Int64 shift projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-shift, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64shiftcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64shift-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-shift -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-shift-check \
	  native-hs/plan-int64-shift/Int64ShiftCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-shift-check"

native-int64-shift-literal-check-build: ## Strict single-job build of the Int64 shift-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-shift-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64shiftliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64shiftliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-shift-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-shift-literal-check \
	  native-hs/plan-int64-shift-literal/Int64ShiftLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-shift-literal-check"

native-word64-arithmetic-literal-check-build: ## Strict single-job build of the Word64 arithmetic-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-arithmetic, plan-word64-arithmetic-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64arithmeticliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64arithmeticliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-arithmetic -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-arithmetic-literal-check \
	  native-hs/plan-word64-arithmetic-literal/Word64ArithmeticLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-arithmetic-literal-check"

native-word64-bit-literal-check-build: ## Strict single-job build of the Word64 bit-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-arithmetic, plan-word64-arithmetic-literal, plan-word64-bit, plan-word64-bit-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64bitliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64bitliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-arithmetic -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit -inative-hs/plan-word64-bit-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-bit-literal-check \
	  native-hs/plan-word64-bit-literal/Word64BitLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-bit-literal-check"

native-word64-equalitycase-check-build: ## Strict single-job build of the Word64 equality-case projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-equalitycase, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64equalitycasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64equalitycase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-equalitycase -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-equalitycase-check \
	  native-hs/plan-word64-equalitycase/Word64EqualityCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-equalitycase-check"

native-word64-predicate-literal-check-build: ## Strict single-job build of the Word64 predicate-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-predicate-literal, plan-word64-predicate, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64predicateliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64predicateliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-predicate -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-predicate-literal-check \
	  native-hs/plan-word64-predicate-literal/Word64PredicateLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-predicate-literal-check"

native-word64-shift-check-build: ## Strict single-job build of the Word64 shift projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-shift, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64shiftcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64shift-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-shift -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-shift-check \
	  native-hs/plan-word64-shift/Word64ShiftCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-shift-check"

native-word64-shift-literal-check-build: ## Strict single-job build of the Word64 shift-literal projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-shift-literal, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64shiftliteralcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64shiftliteral-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-shift-literal -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-shift-literal-check \
	  native-hs/plan-word64-shift-literal/Word64ShiftLiteralCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-shift-literal-check"

native-int64-ordercase-check-build: ## Strict single-job build of the Int64 order-case projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-ordercase, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64ordercasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64ordercase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-ordercase -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-ordercase-check \
	  native-hs/plan-int64-ordercase/Int64OrderCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-ordercase-check"

native-word64-ordercase-check-build: ## Strict single-job build of the Word64 order-case projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-ordercase, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64ordercasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64ordercase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-ordercase -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-ordercase-check \
	  native-hs/plan-word64-ordercase/Word64OrderCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-ordercase-check"

native-sized-word-cast-check-build: ## Strict single-job build of the sized Word cast projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-cast, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordcastcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordcast-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-cast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-cast-check \
	  native-hs/plan-sized-word-cast/SizedWordCastCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-cast-check"

native-sized-int-cast-check-build: ## Strict single-job build of the sized Int cast projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-int-cast, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintcastcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintcast-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-int-cast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-cast-check \
	  native-hs/plan-sized-int-cast/SizedIntCastCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-cast-check"

native-sized-int-negate-check-build: ## Strict single-job build of the sized Int negate projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-int-negate, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintnegatecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintnegate-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-int-negate -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-negate-check \
	  native-hs/plan-sized-int-negate/SizedIntNegateCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-negate-check"

native-sized-int-negate-route-check-build: ## Strict sized Int negate lane and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintnegateroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintnegateroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-negate-route-check \
	  native-hs/plan-sized-int-negate/SizedIntNegateRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-negate-route-check"

native-sized-word-bit-check-build: ## Strict single-job build of the sized Word bit projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-bit, plan-model, plan-equality, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordbitcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordbit-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-bit -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-bit-check \
	  native-hs/plan-sized-word-bit/SizedWordBitCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-bit-check"

native-sized-word-bit-route-check-build: ## Strict sized Word bit lane and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordbitroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordbitroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-bit-route-check \
	  native-hs/plan-sized-word-bit/SizedWordBitRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-bit-route-check"

native-int-case-tree-check-build: ## Strict single-job build of the Int case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-case-tree, plan-model, plan-equality, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the explicit cross-lane legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-case-tree-check \
	  native-hs/plan-int-case-tree/IntCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-case-tree-check"

native-word-case-tree-check-build: ## Strict single-job build of the Word case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the explicit unsigned-ordering legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-case-tree-check \
	  native-hs/plan-word-case-tree/WordCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-case-tree-check"

native-int64-case-tree-check-build: ## Strict single-job build of the Int64 nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int64-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the explicit signed-comparison legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64casetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64casetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int64-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-case-tree-check \
	  native-hs/plan-int64-case-tree/Int64CaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-case-tree-check"

native-word64-case-tree-check-build: ## Strict single-job build of the Word64 nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the explicit unsigned-ordering legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64casetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64casetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-case-tree-check \
	  native-hs/plan-word64-case-tree/Word64CaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-case-tree-check"

native-sized-int-case-tree-check-build: ## Strict single-job build of the sized-Int nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-int-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the explicit v1.2 narrow-shift legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-int-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-case-tree-check \
	  native-hs/plan-sized-int-case-tree/SizedIntCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-case-tree-check"

native-int-bit-case-tree-check-build: ## Strict single-job build of the Int-bit nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-int-bit-case-tree, plan-int-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the reciprocal-disjointness legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intbitcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intbitcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-bit-case-tree -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-bit-case-tree-check \
	  native-hs/plan-int-bit-case-tree/IntBitCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-bit-case-tree-check"

native-word-bit-case-tree-check-build: ## Strict single-job build of the Word-bit nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word-bit-case-tree, plan-word-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the reciprocal-disjointness legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-case-tree-check \
	  native-hs/plan-word-bit-case-tree/WordBitCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-case-tree-check"

native-word64-bit-case-tree-check-build: ## Strict single-job build of the Word64-bit nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-word64-bit-case-tree, plan-word64-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the arithmetic-lane disjointness legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64bitcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64bitcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-bit-case-tree-check \
	  native-hs/plan-word64-bit-case-tree/Word64BitCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-bit-case-tree-check"

native-sized-word-case-tree-check-build: ## Strict single-job build of the sized-Word nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-case-tree-check \
	  native-hs/plan-sized-word-case-tree/SizedWordCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-case-tree-check"

native-sized-word-bit-case-tree-check-build: ## Strict single-job build of the sized-Word-bit nested case-tree projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-bit-case-tree, plan-sized-word-case-tree, plan-model, jstg-ast, jstg-reader, jstg-lowerer, worker-encoder for the arithmetic-lane disjointness legs; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordbitcasetreecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordbitcasetree-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-bit-case-tree-check \
	  native-hs/plan-sized-word-bit-case-tree/SizedWordBitCaseTreeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-bit-case-tree-check"

native-sized-word-complement-check-build: ## Strict single-job build of the sized-word complement projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-complement, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordcomplementcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordcomplement-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-complement -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-complement-check \
	  native-hs/plan-sized-word-complement/SizedWordComplementCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-complement-check"

native-sized-word-shift-check-build: ## Strict single-job build of the sized-word shift projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-word-shift, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordshiftcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordshift-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-word-shift -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-shift-check \
	  native-hs/plan-sized-word-shift/SizedWordShiftCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-shift-check"

native-sized-int-shift-check-build: ## Strict single-job build of the sized-int shift projector check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-sized-int-shift, plan-model, jstg-reader, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintshiftcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintshift-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-sized-int-shift -inative-hs/plan-model -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-shift-check \
	  native-hs/plan-sized-int-shift/SizedIntShiftCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-shift-check"

native-resource-digest-batch-check-build: ## Strict single-job build of the resource digest batch helper check (same qualified argv/packages as native-jar-check-build; exact -i closure resource-digest-batch, native-driver, proc-adapter, installed-resources, jstg-input, jstg-reader, boot-phase-timing, native-pipeline; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/resourcedigestbatchcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/resourcedigestbatch-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/resource-digest-batch -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/proc-adapter \
	  -inative-hs/installed-resources -inative-hs/jstg-input -inative-hs/jstg-reader -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix resource-digest-batch-check \
	  native-hs/resource-digest-batch/ResourceDigestBatchCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/resource-digest-batch-check"

native-pipeline-timing-check-build: ## Strict single-job build of the pipeline timing helper check (same qualified argv as native-jar-check-build but base-only packages; exact -i closure native-pipeline; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/pipelinetimingcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/pipelinetiming-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/native-pipeline \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix pipeline-timing-check \
	  native-hs/native-pipeline/PipelineTimingCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/pipeline-timing-check"

native-boot-phase-timing-check-build: ## Strict single-job build of the boot-phase gap-timer helper check (same qualified argv as native-pipeline-timing-check-build, base-only packages; exact -i closure boot-phase-timing + native-pipeline; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootphasetimingcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootphase-timing-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/boot-phase-timing -inative-hs/native-pipeline \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-phase-timing-check \
	  native-hs/boot-phase-timing/BootPhaseTimingCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-phase-timing-check"

native-boot-phase-timing-fallback-check-build: ## Strict single-job build of the untimed mandatory fallback regression check (same qualified argv as native-boot-phase-timing-check-build, base-only packages; exact -i closure boot-phase-timing + native-pipeline; separate owned obj/dumps; thread legs only, no tools or filesystem needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootphasetimingfallbackcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootphase-timing-fallback-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/boot-phase-timing -inative-hs/native-pipeline \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-phase-timing-fallback-check \
	  native-hs/boot-phase-timing/BootPhaseTimingFallbackCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-phase-timing-fallback-check"

native-frontend-exec-binding-check-build: ## Strict single-job build of the assembler exec-chain policy check (same qualified argv as native-pipeline-timing-check-build, base + filepath; exact -i closure frontend-exec-binding; separate owned obj/dumps; pure legs, no tools or filesystem needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/frontendexecbindingcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/frontend-exec-binding-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package filepath \
	  -inative-hs/frontend-exec-binding \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix frontend-exec-binding-check \
	  native-hs/frontend-exec-binding/FrontendExecBindingCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/frontend-exec-binding-check"

native-canonical-depth-check-build: ## Strict single-job build of the bounded canonical depth coverage check (same qualified argv/packages as native-jar-check-build; exact -i closure canonical-depth-check, jstg-validate (19 prod modules), jstg-reader; separate owned obj/dumps; caller binds exact pinned schema (byte identity caller-owned) + retained abb48786 document; run with +RTS -M384m -RTS; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/canonicaldepthcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/canonicaldepth-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/canonical-depth-check -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix canonical-depth-check \
	  native-hs/canonical-depth-check/CanonicalDepthCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/canonical-depth-check"

.PHONY: native-jstg-ast-check-build native-canonical-reader-check
native-jstg-ast-check-build: ## Build the focused structured JSTG decoder checks with the pinned GHC
	@mkdir -p "$(BUILD_ROOT)/native-cli/astcheck-obj" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 5 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-validate \
	  native-hs/jstg-ast/AstCheck.hs -outputdir "$(BUILD_ROOT)/native-cli/astcheck-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ast-check"

native-canonical-reader-check: native-canonical-depth-check-build native-jstg-ast-check-build ## Check canonical/AST admission and refusal boundaries; SCHEMA_JSON and ACTUAL_JSTG must name bound inputs (one heavy lease)
	@test -f "$(SCHEMA_JSON)" && test -f "$(ACTUAL_JSTG)" || { echo "SCHEMA_JSON=<bound schema> ACTUAL_JSTG=<bound retained document> required" >&2; exit 2; }
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/canonical-depth-check" +RTS -M384m -RTS "$(SCHEMA_JSON)" "$(ACTUAL_JSTG)"
	@timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/ast-check" +RTS -M384m -RTS

.PHONY: native-bytearray-lifecycle-chain-check-build
native-bytearray-lifecycle-chain-check-build: ## Build the focused native ByteArray chain check and typecheck its emission helper (one heavy lease)
	@mkdir -p "$(BUILD_ROOT)/native-cli/bytearray-chain-obj" "$(BUILD_ROOT)/native-cli/bytearray-emit-check" "$(BUILD_ROOT)/native-cli/bin"
	@timeout -k 5 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text \
	  -inative-hs/plan-bytearray-lifecycle -inative-hs/plan-model -inative-hs/link-metadata \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-validate \
	  native-hs/plan-bytearray-lifecycle/ByteArrayLifecycleChainCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/bytearray-chain-obj" -o "$(BUILD_ROOT)/native-cli/bin/bytearray-lifecycle-chain-check"
	@timeout -k 5 120 "$(PINNED_GHC)" --make -fno-code -Wall -Werror -hide-all-packages \
	  -package base -package bytestring -package text \
	  -inative-hs/plan-bytearray-lifecycle -inative-hs/plan-model -inative-hs/link-metadata \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  native-hs/plan-bytearray-lifecycle/ByteArrayLifecycleEmit.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/bytearray-emit-check"

native-schema-probe-build: ## Strict single-job build of the recurring schema-evaluation probe (pinned GHC argv with owned dumps; recurring command: $(BUILD_ROOT)/native-cli/bin/schema-probe [--stats|--timings] SCHEMA DOC with caller-bound bytes; exact -i closure schema-probe, jstg-validate, jstg-reader, jstg-input; separate owned obj/dumps; source-only until F batch)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/schemaprobe-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/schemaprobe-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text \
	  -inative-hs/schema-probe -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix schema-probe \
	  native-hs/schema-probe/SchemaProbe.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/schema-probe"

native-schema-probecheck-build: ## Strict single-job build of the schema probe check (same qualified argv/packages/closure as native-schema-probe-build; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/schemaprobecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/schemaprobecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text \
	  -inative-hs/schema-probe -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix schema-probecheck \
	  native-hs/schema-probe/SchemaProbeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/schema-probecheck"

.PHONY: native-boot-pipeline-probecheck-run
native-boot-pipeline-probecheck-run: native-schema-probecheck-build ## Run the schema probe check incl. boot-schema domain regressions (pure legs, owned binary, known-positive fixture, stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/schema-probecheck" native-hs/boot-validation/fixtures/synthetic-schema.json native-hs/boot-validation/fixtures/sample-a.json </dev/null

.PHONY: native-boot-largest-doc-probe
native-boot-largest-doc-probe: native-boot-validation-check-build ## Stage one bound document through validateBootPipelineStages with stats (admitted controller; caller-bound schema/doc/ref)
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_BOOT_SCHEMA:-}" && test -n "$${GHC_JVM_BOOT_DOC:-}" || \
	  { echo "native-boot-largest-doc-probe: requires the admitted one-heavy controller plus GHC_JVM_BOOT_SCHEMA and GHC_JVM_BOOT_DOC (optional GHC_JVM_BOOT_REF)"; exit 2; }; \
	  if [ -n "$${GHC_JVM_BOOT_REF:-}" ]; then \
	    timeout -k 10 900 "$(BUILD_ROOT)/native-cli/bin/boot-validation-check" --probe-largest "$$GHC_JVM_BOOT_SCHEMA" "$$GHC_JVM_BOOT_DOC" "$$GHC_JVM_BOOT_REF"; \
	  else \
	    timeout -k 10 900 "$(BUILD_ROOT)/native-cli/bin/boot-validation-check" --probe-largest "$$GHC_JVM_BOOT_SCHEMA" "$$GHC_JVM_BOOT_DOC"; \
	  fi

.PHONY: native-boot-corpus-denominator
native-boot-corpus-denominator: native-boot-validation-check-build ## Classify the listed corpus independently (admitted controller; caller-bound schema/list/cap)
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_BOOT_SCHEMA:-}" && test -n "$${GHC_JVM_BOOT_CORPUS_LIST:-}" && test -n "$${GHC_JVM_BOOT_CAP:-}" || \
	  { echo "native-boot-corpus-denominator: requires the admitted one-heavy controller plus GHC_JVM_BOOT_SCHEMA, GHC_JVM_BOOT_CORPUS_LIST and GHC_JVM_BOOT_CAP"; exit 2; }; \
	  timeout -k 10 1800 "$(BUILD_ROOT)/native-cli/bin/boot-validation-check" --corpus-denominator "$$GHC_JVM_BOOT_SCHEMA" "$$GHC_JVM_BOOT_CORPUS_LIST" "$$GHC_JVM_BOOT_CAP"

native-schema-workcheck-build: ## Strict single-job build of the schema tail-ref work check (same qualified argv/packages/closure as native-schema-probe-build; separate owned obj/dumps; source-only until G batch)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/schemaworkcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/schemaworkcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text \
	  -inative-hs/schema-probe -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix schema-workcheck \
	  native-hs/schema-probe/SchemaWorkCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/schema-workcheck"

.PHONY: native-boot-envelope-census-check-build
.NOTPARALLEL: native-boot-envelope-census-check-build
native-boot-envelope-census-check-build: ## Strict single-job build of the boot-envelope census literal-control check (same qualified argv/packages as native-canonical-depth-check-build; exact -i closure boot-envelope-census + jstg-input for BoundedInput; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootenvelopecensuscheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootenvelopecensuscheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/boot-envelope-census -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix bootenvelopecensuscheck \
	  native-hs/boot-envelope-census/BootEnvelopeCensusCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/bootenvelopecensuscheck"

.PHONY: native-boot-envelope-census-probe-build
.NOTPARALLEL: native-boot-envelope-census-probe-build
native-boot-envelope-census-probe-build: ## Strict single-job build of the boot-envelope census probe (same qualified argv/packages/closure as native-boot-envelope-census-check-build; separate owned obj/dumps; one caller-owned JSON document per invocation, 64MiB bound; source-only, not admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootenvelopecensusprobe-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootenvelopecensusprobe-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/boot-envelope-census -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix bootenvelopecensusprobe \
	  native-hs/boot-envelope-census/BootEnvelopeCensusProbe.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/bootenvelopecensusprobe"

native-plan-auto-check-build: ## Strict single-job build of the plan-auto decision check (same qualified argv/packages as native-jar-check-build; exact -i closure plan-auto, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, plan-int-bit, plan-int-bit-literal, plan-int64-to-int, plan-int-shift-literal, plan-word-shift-literal, plan-word-equality, plan-word-order, plan-int-arithmetic-literal, plan-int-complement, plan-int-predicate-literal, plan-word-predicate-literal, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/planauto-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/planauto-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix plan-auto-check \
	  native-hs/plan-auto/NativePlanAutoCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-auto-check"
native-plan-auto-ast-check-build: ## Strict single-job build of the plan-auto typed-entry acceptance check (same qualified argv/packages/closure as native-plan-auto-check-build; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/planautoast-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/planautoast-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix plan-auto-ast-check \
	  native-hs/plan-auto/NativePlanAutoAstCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-auto-ast-check"

native-plan-target-lookup-check-build: ## Strict single-job build of the plan-auto target-lookup acceptance check (same qualified argv/packages/closure as native-plan-auto-check-build; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/plantargetlookup-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/plantargetlookup-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix plan-target-lookup-check \
	  native-hs/plan-auto/NativePlanTargetLookupCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-target-lookup-check"


native-plan-route-check-build: ## Strict single-job build of the lane-pairing route regression (same qualified argv/packages as native-jar-check-build; exact -i closure plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, plan-int-bit, plan-int-bit-literal, plan-int64-to-int, plan-int-shift-literal, plan-word-shift-literal, plan-word-equality, plan-word-order, plan-int-arithmetic-literal, plan-int-complement, plan-int-predicate-literal, plan-word-predicate-literal, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder, plan-int-nontail-frame, plan-int-nontail-call; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/planroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/planroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix plan-route-check \
	  native-hs/plan-model/PlanRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-route-check"

native-fp-negate-route-check-build: ## Strict unary FP negation/legacy routing checks (same route import closure; focused checks, no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpnegateroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpnegateroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-negate-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-negate-route-check \
	  native-hs/plan-fp-negate-route/FpNegateRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-negate-route-check"

native-word-byte-swap-check-build: ## Strict unary Word byte-swap source/physical-plan checks (existing v1.2; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbyteswapcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbyteswapcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-byte-swap -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-byte-swap-check \
	  native-hs/plan-word-byte-swap/WordByteSwapCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-byte-swap-check"

native-word-byte-swap-route-check-build: ## Strict Word byte-swap/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbyteswaproutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbyteswaproutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-byte-swap-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-byte-swap-route-check \
	  native-hs/plan-word-byte-swap-route/WordByteSwapRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-byte-swap-route-check"

native-word-bit-reverse-check-build: ## Strict unary narrow Word bit-reversal source/physical-plan checks (existing v1.2; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitreversecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitreversecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-bit-reverse -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-reverse-check \
	  native-hs/plan-word-bit-reverse/WordBitReverseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-reverse-check"

.PHONY: native-word-bit-reverse-wide-check-build
.NOTPARALLEL: native-word-bit-reverse-wide-check-build
native-word-bit-reverse-wide-check-build: ## Strict wide Word bit-reversal v1.12 source/physical-plan checks (fixed lreverse; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitreversewidecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitreversewide-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-reverse-wide-check \
	  native-hs/plan-word-bit-reverse-wide/WordBitReverseWideCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-reverse-wide-check"

.PHONY: native-word-bit-reverse-native-check-build
.NOTPARALLEL: native-word-bit-reverse-native-check-build
native-word-bit-reverse-native-check-build: ## Strict generic Word bit-reversal v1.12 source/physical-plan checks (fixed lreverse; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitreversenativecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitreversenative-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-reverse-native-check \
	  native-hs/plan-word-bit-reverse-native/WordBitReverseNativeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-reverse-native-check"

native-word-bit-reverse-route-check-build: ## Strict narrow Word bit-reversal/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitreverseroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitreverseroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-bit-reverse-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-reverse-route-check \
	  native-hs/plan-word-bit-reverse-route/WordBitReverseRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-reverse-route-check"

native-word-bit-reverse-wide-route-check-build: ## Strict wide Word bit-reversal v1.12 typed-route checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitreversewideroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitreversewideroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-bit-reverse-wide-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-reverse-wide-route-check \
	  native-hs/plan-word-bit-reverse-wide-route/WordBitReverseWideRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-reverse-wide-route-check"
native-word-bit-reverse-native-route-check-build: ## Strict generic Word bit-reversal v1.12 typed-route checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordbitreversenativeroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordbitreversenativeroute-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-bit-reverse-native-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-bit-reverse-native-route-check \
	  native-hs/plan-word-bit-reverse-native-route/WordBitReverseNativeRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-bit-reverse-native-route-check"

native-word-pop-count-check-build: ## Strict unary Word population-count source/physical-plan checks (existing v1.2; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordpopcountcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordpopcountcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-pop-count -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-pop-count-check \
	  native-hs/plan-word-pop-count/WordPopCountCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-pop-count-check"

native-word-pop-count-route-check-build: ## Strict Word population-count/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordpopcountroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordpopcountroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-pop-count-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-pop-count-route-check \
	  native-hs/plan-word-pop-count-route/WordPopCountRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-pop-count-route-check"

native-word-ctz-check-build: ## Strict unary Word trailing-zero source/physical-plan checks (existing v1.2; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordctzcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordctzcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-ctz -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-ctz-check \
	  native-hs/plan-word-ctz/WordCtzCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-ctz-check"

native-word-ctz-route-check-build: ## Strict Word trailing-zero/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordctzroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordctzroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-ctz-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-ctz-route-check \
	  native-hs/plan-word-ctz-route/WordCtzRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-ctz-route-check"

native-word-clz8-check-build: ## Strict unary Word8 leading-zero source/physical-plan checks (existing v1.2; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz8check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz8check-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz8-check \
	  native-hs/plan-word-clz8/WordClz8Check.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz8-check"

native-word-clz8-route-check-build: ## Strict Word8 leading-zero/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz8routecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz8routecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-clz8-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz8-route-check \
	  native-hs/plan-word-clz8-route/WordClz8RouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz8-route-check"


.PHONY: native-word-clz16-check-build native-word-clz16-route-check-build
.NOTPARALLEL: native-word-clz16-check-build native-word-clz16-route-check-build
native-word-clz16-check-build: ## Strict unary Word16 leading-zero source/model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz16check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz16-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz16-check \
	  native-hs/plan-word-clz16/WordClz16Check.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz16-check"

native-word-clz16-route-check-build: ## Strict Word16 leading-zero and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz16routecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz16routecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz16-route-check \
	  native-hs/plan-word-clz16/WordClz16RouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz16-route-check"

.PHONY: native-word-clz32-check-build native-word-clz32-route-check-build
.NOTPARALLEL: native-word-clz32-check-build native-word-clz32-route-check-build
native-word-clz32-check-build: ## Strict unary Word32 leading-zero source/model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz32check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz32-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz32-check \
	  native-hs/plan-word-clz32/WordClz32Check.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz32-check"

native-word-clz32-route-check-build: ## Strict Word32 leading-zero and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz32routecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz32routecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz32-route-check \
	  native-hs/plan-word-clz32/WordClz32RouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz32-route-check"

.PHONY: native-word-clz64-check-build native-word-clz64-route-check-build
.NOTPARALLEL: native-word-clz64-check-build native-word-clz64-route-check-build
native-word-clz64-check-build: ## Strict unary Word64 leading-zero source/model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz64check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz64-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz64-check \
	  native-hs/plan-word-clz64/WordClz64Check.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz64-check"

native-word-clz64-route-check-build: ## Strict Word64 leading-zero and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclz64routecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz64routecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz64-route-check \
	  native-hs/plan-word-clz64/WordClz64RouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz64-route-check"

.PHONY: native-word-clz-check-build
.NOTPARALLEL: native-word-clz-check-build
native-word-clz-check-build: ## Strict unary Word leading-zero source/physical-plan checks (existing v1.4 LONG/Double; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclzcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclz-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz-check \
	  native-hs/plan-word-clz/WordClzCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz-check"
.PHONY: native-word-clz-route-check-build
.NOTPARALLEL: native-word-clz-route-check-build
native-word-clz-route-check-build: ## Strict Word leading-zero and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordclzroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordclzroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-clz-route-check \
	  native-hs/plan-word-clz/WordClzRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-clz-route-check"


native-fp-subtract-check-build: ## Strict FP subtraction source/physical-plan checks (existing v1.4; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpsubtractcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpsubtractcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-subtract-check \
	  native-hs/plan-fp-subtract/FpSubtractCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-subtract-check"

native-fp-subtract-route-check-build: ## Strict FP subtraction/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpsubtractroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpsubtractroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-subtract-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-subtract-route-check \
	  native-hs/plan-fp-subtract-route/FpSubtractRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-subtract-route-check"

native-fp-abs-check-build: ## Strict unary FP absolute-value source/physical-plan checks (v1.1 LONG-only; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpabscheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpabscheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-fp-abs -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-abs-check \
	  native-hs/plan-fp-abs/FpAbsCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-abs-check"

native-fp-abs-route-check-build: ## Strict unary FP absolute-value/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpabsroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpabsroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-abs-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-abs-route-check \
	  native-hs/plan-fp-abs-route/FpAbsRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-abs-route-check"

native-fp-bitcast-check-build: ## Strict raw FP bitcast source/physical-plan checks (v1.1 LONG-only, exact raw bits; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpbitcastcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpbitcastcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-negate -inative-hs/plan-model -inative-hs/jstg-ast \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-bitcast-check \
	  native-hs/plan-fp-bitcast/FpBitcastCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-bitcast-check"

native-fp-bitcast-route-check-build: ## Strict raw FP bitcast/legacy routing checks (same route import closure; no fixture/JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/fpbitcastroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/fpbitcastroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-fp-bitcast-route -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix fp-bitcast-route-check \
	  native-hs/plan-fp-bitcast-route/FpBitcastRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/fp-bitcast-route-check"

native-plan-encoder-build: ## Strict single-job build of the thirty-six-lane production plan encoder (same qualified argv/packages as native-jar-check-build; exact -i closure plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, plan-int-bit, plan-int-bit-literal, plan-int64-to-int, plan-int-shift-literal, plan-word-shift-literal, plan-word-equality, plan-word-order, plan-int-arithmetic-literal, plan-int-complement, plan-int-predicate-literal, plan-word-predicate-literal, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder; separate owned obj/dumps; no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/planencoder-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/planencoder-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix plan-encoder \
	  native-hs/plan-model/EncoderMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-encoder"

native-jar-outcomecheck-build: ## Strict single-job build of the source-to-JAR outcome acceptance helper (same qualified argv/packages as native-jar-check-build; -i closure as native-jar-check-build with native-jar-accept instead of native-jar-cli; separate owned obj/dumps; tools bound by the caller at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/outcomecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/outcome-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate \
	  -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix outcome-check \
	  native-hs/native-jar-accept/SourceToJarOutcomeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-outcomecheck"

native-plan-targetaccept-check-build: ## Strict single-job build of the recorded-target family acceptance check (same qualified argv/packages as native-jar-check-build; -i closure plan-auto, plan-model, plan-equality, plan-int-arithmetic, plan-int-predicate, plan-int-chain, plan-int-chain-three, plan-int-ordercase, plan-int-negate, plan-word, plan-word-complement, plan-word-literal, plan-word-cast, plan-word-bit, plan-word-bit-literal, plan-int-bit, plan-int-bit-literal, plan-int64-to-int, plan-int-shift-literal, plan-word-shift-literal, plan-word-equality, plan-word-order, plan-int-arithmetic-literal, plan-int-complement, plan-int-predicate-literal, plan-word-predicate-literal, plan-int-to-int64, plan-word64-cast, plan-int-narrow, plan-word-narrow, jstg-reader, jstg-ast, jstg-lowerer, worker-encoder, native-driver, native-pipeline, driver-slice, jstg-input, installed-resources, jstg-validate, proc-adapter, prune-stage; separate owned obj/dumps; tools bound by the caller at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/targetaccept-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/targetaccept-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-auto -inative-hs/plan-collection -inative-hs/jstg-ast -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-int-nontail-call -inative-hs/plan-int-nontail-frame -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/boot-phase-timing \
	  -inative-hs/boot-validation \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix targetaccept-check \
	  native-hs/plan-model/PlanTargetAcceptCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/plan-targetaccept-check"

native-jar-localmodulecheck-build: ## Strict single-job build of the local-module acceptance helper (same qualified argv/packages/closure as native-jar-outcomecheck-build; separate owned obj/dumps; public installed command bound by the caller at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/localmodulecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/localmodule-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix localmodule-check \
	  native-hs/native-jar-accept/SourceToJarLocalModuleCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-localmodulecheck"

native-jar-clioutcomecheck-build: ## Strict single-job build of the public installed CLI outcome check (same qualified argv/packages/closure as native-jar-localmodulecheck-build; separate owned obj/dumps; public installed command and no-overrides argv bound by the caller at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/clioutcomecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/clioutcome-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix clioutcome-check \
	  native-hs/native-jar-accept/SourceToJarCliOutcomeCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-clioutcomecheck"

native-jar-autoplancheck-build: ## Strict single-job build of the public auto-plan acceptance helper (same qualified argv/packages as native-jar-clioutcomecheck-build plus plan-model for strict canonical plan decode; separate owned obj/dumps; public installed normal command bound by the caller at run time)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/autoplancheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/autoplan-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/native-jar-accept -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox -inative-hs/native-pipeline -inative-hs/driver-slice \
	  -inative-hs/jstg-input -inative-hs/installed-resources -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json \
	  -inative-hs/proc-adapter -inative-hs/prune-stage -inative-hs/plan-model \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix autoplan-check \
	  native-hs/native-jar-accept/SourceToJarAutoPlanCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/source-to-jar-autoplancheck"

SUPERVISOR_BIN_DEFAULT := $(BUILD_ROOT)/native-cli/bin/supervisor
supervisor-build: ## Build the frozen C supervisor with the recorded build-tree clang (no install)
	@set -eu; \
	mkdir -p "$(BUILD_ROOT)/native-cli/bin"; \
	TOOLS_DIR=$$(cat "$(BUILD_ROOT)/demo-bootlib/frontend-tools-path.txt"); \
	"$$TOOLS_DIR/clang" --version > /dev/null 2>&1 || { echo "supervisor-build: recorded clang not runnable: $$TOOLS_DIR/clang" >&2; exit 2; }; \
	"$$TOOLS_DIR/clang" -O2 -std=c11 -Wall -Werror -I jvm/compiler/native -o "$(SUPERVISOR_BIN_DEFAULT)" jvm/compiler/native/supervisor.c

install-native-cli: ## Install native CLI + supervisor + tool records into an already-validated PREFIX (no boot/frontend rebuild, no install-demo rerun)
	@if [ -z "$(PREFIX)" ]; then echo "install-native-cli: PREFIX=<dir> is required" >&2; exit 2; fi
	@set -eu; \
	P="$(PREFIX)"; JAR_BIN="$(or $(NATIVE_JAR_BIN),$(NATIVE_JAR_BIN_DEFAULT))"; SUP_BIN="$(or $(SUPERVISOR_BIN),$(SUPERVISOR_BIN_DEFAULT))"; BIN_NAME="$(or $(NATIVE_CMD_NAME),jvm-unknown-java25-ghc-native)"; \
	case "$$BIN_NAME" in jvm-unknown-java25-ghc|jvm-unknown-java25-ghc-native) ;; *) echo "install-native-cli: unsupported command name (normal or -native only): $$BIN_NAME" >&2; exit 2;; esac; \
	if [ ! -f "$$P/libexec/ghc-jvm/jdk-home.txt" ]; then echo "install-native-cli: no jdk-home.txt ($$P is not a validated install)" >&2; exit 2; fi; \
	if [ ! -f "$$P/libexec/ghc-jvm/schemas/jstg-v2.schema.json" ]; then echo "install-native-cli: no schema ($$P is not a validated install)" >&2; exit 2; fi; \
	if [ ! -f "$$P/libexec/ghc-jvm/frontend-tools-path.txt" ]; then echo "install-native-cli: no frontend-tools record ($$P is not a validated install)" >&2; exit 2; fi; \
	case "$$JAR_BIN" in /*) ;; *) echo "install-native-cli: CLI binary path must be absolute: $$JAR_BIN" >&2; exit 2;; esac; \
	if [ ! -x "$$JAR_BIN" ]; then echo "install-native-cli: CLI binary not executable: $$JAR_BIN" >&2; exit 2; fi; \
	case "$$SUP_BIN" in /*) ;; *) echo "install-native-cli: supervisor path must be absolute: $$SUP_BIN" >&2; exit 2;; esac; \
	if [ ! -x "$$SUP_BIN" ]; then echo "install-native-cli: supervisor not executable: $$SUP_BIN" >&2; exit 2; fi; \
	SHA_BIN=$$(command -v sha256sum); \
	case "$$SHA_BIN" in /nix/store/*) ;; *) echo "install-native-cli: sha256sum is not the pinned Nix coreutils: $$SHA_BIN" >&2; exit 2;; esac; \
	install -m 755 "$$SUP_BIN" "$$P/libexec/ghc-jvm/supervisor"; \
	printf '%s\n' "$$P/libexec/ghc-jvm/supervisor" > "$$P/libexec/ghc-jvm/supervisor-path.txt"; \
	printf '%s\n' "$$SHA_BIN" > "$$P/libexec/ghc-jvm/sha256sum-path.txt"; \
	install -m 755 "$$JAR_BIN" "$$P/bin/$$BIN_NAME.new"; \
	"$$P/bin/$$BIN_NAME.new" --version > /dev/null; \
	mv -f "$$P/bin/$$BIN_NAME.new" "$$P/bin/$$BIN_NAME"; \
	"$$P/bin/$$BIN_NAME" --version; \
	$(MAKE) install-tool-runtime-roots PREFIX="$(PREFIX)"; \
	echo "install-native-cli: installed to $$P"

install-tool-runtime-roots: ## Record transitive Nix runtime closures of declared stage tools for the stage sandbox (read-only offline query; no fetch/build). TOOL_RUNTIME_NIX=<cmd> overrides nix for failure-harness tests only; production canonicalizes PATH nix to its /nix/store target (dev shell provides pkgs.nix).
	@if [ -z "$(PREFIX)" ]; then echo "install-tool-runtime-roots: PREFIX=<dir> is required" >&2; exit 2; fi
	@set -eu; \
	P="$(PREFIX)"; L="$$P/libexec/ghc-jvm"; \
	if [ ! -f "$$L/jdk-home.txt" ]; then echo "install-tool-runtime-roots: no jdk-home.txt ($$P is not a validated install)" >&2; exit 2; fi; \
	if [ ! -f "$$L/frontend-tools-path.txt" ]; then echo "install-tool-runtime-roots: no frontend-tools record ($$P is not a validated install)" >&2; exit 2; fi; \
	if [ ! -f "$$L/sha256sum-path.txt" ]; then echo "install-tool-runtime-roots: no sha256sum record ($$P is not a validated install)" >&2; exit 2; fi; \
	if [ ! -f "$$L/frontend-producer-seeds.txt" ]; then echo "install-tool-runtime-roots: no frontend-producer-seeds record ($$P is not a validated install; run make prepare-demo-producer-seeds before install-demo)" >&2; exit 2; fi; \
	if ! "$(PYTHON)" scripts/emit_frontend_producer_seeds.py --validate "$$L/frontend-producer-seeds.txt"; then echo "install-tool-runtime-roots: frontend producer record fails strict v1 validation; query not run, old records preserved" >&2; exit 2; fi; \
	if [ -z "$${TOOL_RUNTIME_NIX:-}" ]; then \
	  NIX_RAW=$$(command -v nix 2>/dev/null || true); \
	  if [ -z "$$NIX_RAW" ]; then echo "install-tool-runtime-roots: nix is not on PATH (dev shell must provide pkgs.nix)" >&2; exit 2; fi; \
	  NIX_BIN="$$NIX_RAW"; NIX_DEPTH=0; \
	  while [ "$$NIX_DEPTH" -lt 16 ] && [ -L "$$NIX_BIN" ]; do \
	    NIX_LINK=$$(readlink "$$NIX_BIN" 2>/dev/null || true); \
	    if [ -z "$$NIX_LINK" ]; then break; fi; \
	    case "$$NIX_LINK" in /*) NIX_BIN="$$NIX_LINK";; *) NIX_BIN="$$(dirname "$$NIX_BIN")/$$NIX_LINK";; esac; \
	    NIX_DEPTH=$$((NIX_DEPTH+1)); \
	  done; \
	  case "$$NIX_BIN" in /nix/store/*) ;; *) echo "install-tool-runtime-roots: resolved nix is not a Nix store binary: $$NIX_BIN (found at $$NIX_RAW)" >&2; exit 2;; esac; \
	  if [ ! -x "$$NIX_BIN" ]; then echo "install-tool-runtime-roots: resolved nix is not executable: $$NIX_BIN" >&2; exit 2; fi; \
	else NIX_BIN="$$TOOL_RUNTIME_NIX"; fi; \
	SHA_BIN=$$(cat "$$L/sha256sum-path.txt"); \
	case "$$SHA_BIN" in /nix/store/*) ;; *) echo "install-tool-runtime-roots: sha256sum record is not a Nix store path" >&2; exit 2;; esac; \
	if [ ! -x "$$SHA_BIN" ]; then echo "install-tool-runtime-roots: sha256sum record is not executable" >&2; exit 2; fi; \
	JDK_HOME=$$(cat "$$L/jdk-home.txt"); \
	JAVA_BIN="$$JDK_HOME/bin/java"; \
	if [ ! -x "$$JAVA_BIN" ]; then echo "install-tool-runtime-roots: JDK java is not executable: $$JAVA_BIN" >&2; exit 2; fi; \
	SEED_EXECS="$$SHA_BIN $$JAVA_BIN"; \
	IFS=":"; \
	for d in $$(cat "$$L/frontend-tools-path.txt"); do \
	  case "$$d" in /*) ;; *) echo "install-tool-runtime-roots: frontend tools entry is not absolute: $$d" >&2; exit 2;; esac; \
	  if [ ! -d "$$d" ]; then echo "install-tool-runtime-roots: frontend tools dir is missing: $$d" >&2; exit 2; fi; \
	  count=0; \
	  for f in "$$d"/*; do \
	    if [ -f "$$f" ] && [ -x "$$f" ]; then SEED_EXECS="$$SEED_EXECS $$f"; count=$$((count+1)); fi; \
	  done; \
	  if [ "$$count" -eq 0 ]; then echo "install-tool-runtime-roots: no executables in frontend tools dir: $$d" >&2; exit 2; fi; \
	done; \
	unset IFS; \
	set -f; \
	nseeds=$$(printf '%s\n' $$SEED_EXECS | wc -l); \
	if [ "$$nseeds" -gt 1024 ]; then echo "install-tool-runtime-roots: too many seed tools: $$nseeds" >&2; exit 2; fi; \
	CR=$$(printf '\r'); \
	case "$$SEED_EXECS" in *"$$CR"*) echo "install-tool-runtime-roots: seed tool path contains CR" >&2; exit 2;; esac; \
	SEED_ROOTS=""; \
	for s in $$SEED_EXECS; do \
	  case "$$s" in /nix/store/*/*) ;; *) echo "install-tool-runtime-roots: seed tool is not a Nix store subpath: $$s" >&2; exit 2;; esac; \
	  rest="$${s#/nix/store/}"; \
	  SEED_ROOTS="$$SEED_ROOTS /nix/store/$${rest%%/*}"; \
	done; \
	SEED_ROOTS=$$(printf '%s\n' $$SEED_ROOTS | LC_ALL=C sort -u | tr '\n' ' '); \
	set -- $$SEED_ROOTS; nseedroots=$$#; \
	if [ "$$nseedroots" -eq 0 ] || [ "$$nseedroots" -gt 1024 ]; then echo "install-tool-runtime-roots: seed root count out of bounds: $$nseedroots" >&2; exit 2; fi; \
	FE_EXE="$$P/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"; \
	if [ ! -x "$$FE_EXE" ]; then echo "install-tool-runtime-roots: installed frontend is not executable: $$FE_EXE" >&2; exit 2; fi; \
	IFS= read -r PROD_LINE < "$$L/frontend-producer-seeds.txt"; \
	PROD_SHA=$${PROD_LINE#frontend }; \
	FE_SHA=$$("$$SHA_BIN" "$$FE_EXE" | cut -d' ' -f1); \
	if [ "$$FE_SHA" != "$$PROD_SHA" ]; then echo "install-tool-runtime-roots: frontend producer record is stale (installed frontend mismatch); query not run, old records preserved" >&2; exit 2; fi; \
	PROD_SEEDS=""; PROD_SKIP=1; while IFS= read -r prodline || [ -n "$$prodline" ]; do if [ "$$PROD_SKIP" -eq 1 ]; then PROD_SKIP=0; continue; fi; PROD_SEEDS="$$PROD_SEEDS $$prodline"; done < "$$L/frontend-producer-seeds.txt"; \
	SEED_ROOTS="$$SEED_ROOTS $$PROD_SEEDS"; \
	SEED_ROOTS=$$(printf '%s\n' $$SEED_ROOTS | LC_ALL=C sort -u | tr '\n' ' '); \
	set -- $$SEED_ROOTS; nseedroots=$$#; \
	if [ "$$nseedroots" -eq 0 ] || [ "$$nseedroots" -gt 1024 ]; then echo "install-tool-runtime-roots: seed root count out of bounds after producer seeds: $$nseedroots" >&2; exit 2; fi; \
	ENV_BIN="$$L/module-envelope"; ENV_REC="$$L/envelope-producer-seeds.txt"; \
	if [ -e "$$ENV_BIN" ] || [ -L "$$ENV_BIN" ] || [ -e "$$ENV_REC" ] || [ -L "$$ENV_REC" ]; then \
	  if [ ! -x "$$ENV_BIN" ]; then echo "install-tool-runtime-roots: installed envelope is not executable: $$ENV_BIN" >&2; exit 2; fi; \
	  if [ ! -f "$$ENV_REC" ]; then echo "install-tool-runtime-roots: no envelope-producer-seeds record for the installed envelope; query not run, old records preserved" >&2; exit 2; fi; \
	  if ! "$(PYTHON)" scripts/emit_envelope_producer_seeds.py --validate "$$ENV_REC"; then echo "install-tool-runtime-roots: envelope producer record fails strict v1 validation; query not run, old records preserved" >&2; exit 2; fi; \
	  IFS= read -r ENV_LINE < "$$ENV_REC"; \
	  ENV_SHA=$${ENV_LINE#envelope }; \
	  GOT_SHA=$$("$$SHA_BIN" "$$ENV_BIN" | cut -d' ' -f1); \
	  if [ "$$GOT_SHA" != "$$ENV_SHA" ]; then echo "install-tool-runtime-roots: envelope producer record is stale (installed envelope mismatch); query not run, old records preserved" >&2; exit 2; fi; \
	  ENV_SEEDS=""; ENV_SKIP=1; while IFS= read -r envline || [ -n "$$envline" ]; do if [ "$$ENV_SKIP" -eq 1 ]; then ENV_SKIP=0; continue; fi; ENV_SEEDS="$$ENV_SEEDS $$envline"; done < "$$ENV_REC"; \
	  SEED_ROOTS="$$SEED_ROOTS $$ENV_SEEDS"; \
	  SEED_ROOTS=$$(printf '%s\n' $$SEED_ROOTS | LC_ALL=C sort -u | tr '\n' ' '); \
	  set -- $$SEED_ROOTS; nseedroots=$$#; \
	  if [ "$$nseedroots" -eq 0 ] || [ "$$nseedroots" -gt 1024 ]; then echo "install-tool-runtime-roots: seed root count out of bounds after envelope seeds: $$nseedroots" >&2; exit 2; fi; \
	fi; \
	if "$$NIX_BIN" --store 'local?read-only=true' --extra-experimental-features 'nix-command read-only-local-store' path-info --recursive --offline $$SEED_ROOTS > "$$L/tool-runtime-read-roots.txt.raw"; then \
	  :; \
	else \
	  rc=$$?; \
	  rm -f "$$L/tool-runtime-read-roots.txt.raw" "$$L/tool-runtime-read-roots.txt.new" "$$L/tool-runtime-read-seeds.txt.new"; \
	  echo "install-tool-runtime-roots: closure query failed (exit $$rc); old records preserved" >&2; \
	  exit 2; \
	fi; \
	if grep -qv '^/nix/store/' "$$L/tool-runtime-read-roots.txt.raw"; then \
	  rm -f "$$L/tool-runtime-read-roots.txt.raw" "$$L/tool-runtime-read-roots.txt.new" "$$L/tool-runtime-read-seeds.txt.new"; \
	  echo "install-tool-runtime-roots: closure query returned non-store paths; old records preserved" >&2; exit 2; \
	fi; \
	LC_ALL=C sort -u "$$L/tool-runtime-read-roots.txt.raw" > "$$L/tool-runtime-read-roots.txt.new"; \
	nroots=$$(wc -l < "$$L/tool-runtime-read-roots.txt.new"); \
	if [ "$$nroots" -eq 0 ] || [ "$$nroots" -gt 4096 ]; then \
	  rm -f "$$L/tool-runtime-read-roots.txt.raw" "$$L/tool-runtime-read-roots.txt.new" "$$L/tool-runtime-read-seeds.txt.new"; \
	  echo "install-tool-runtime-roots: closure root count out of bounds: $$nroots; old records preserved" >&2; exit 2; \
	fi; \
	printf '%s\n' $$SEED_ROOTS | LC_ALL=C sort -u > "$$L/tool-runtime-read-seeds.txt.new"; \
	mv -f "$$L/tool-runtime-read-roots.txt.new" "$$L/tool-runtime-read-roots.txt"; \
	mv -f "$$L/tool-runtime-read-seeds.txt.new" "$$L/tool-runtime-read-seeds.txt"; \
	rm -f "$$L/tool-runtime-read-roots.txt.raw"; \
	echo "install-tool-runtime-roots: recorded $$nroots runtime roots from $$nseedroots seed roots"

# ENVELOPE_PRODUCER_ROOT names the envelope producer seed root.
# Provenance rule (supplied vs built): when NATIVE_ENVELOPE_BIN is supplied,
# this recipe did NOT build the artifact, so defaulting to the current
# PINNED_GHC would assert an unproved historical relationship. A supplied
# binary therefore requires an explicit accepted ENVELOPE_PRODUCER_ROOT
# (fail fast, before any build/install work). The PINNED_GHC top-level
# store root default applies ONLY when the recipe builds the artifact
# itself (NATIVE_ENVELOPE_BIN empty), i.e. the actual toolchain that
# compiled the installed binary. Explicit accepted root only, never
# guessed, never derived from the binary path or a /tmp query.
ENVELOPE_PRODUCER_ROOT ?=
.PHONY: install-native-envelope-provenance-gate
install-native-envelope-provenance-gate: ## Fail fast when a supplied envelope binary lacks explicit accepted roots (no build/install work, no PINNED_GHC default).
	@if [ -n "$(strip $(NATIVE_ENVELOPE_BIN))" ] && [ -z "$(strip $(ENVELOPE_PRODUCER_ROOT))" ]; then echo "install-native-command: supplied NATIVE_ENVELOPE_BIN requires explicit ENVELOPE_PRODUCER_ROOT=<accepted store root>; refusing to default to PINNED_GHC" >&2; exit 2; fi
install-native-command: install-native-envelope-provenance-gate validator-build-fast ## Install native normal + -native commands and prepared resources in a NEW PREFIX, without legacy Python assets; experimental, scoped USAGE evidence only
	@if [ -z "$(PREFIX)" ]; then echo "install-native-command: PREFIX=<new dir> is required" >&2; exit 2; fi
	@if [ -e "$(PREFIX)" ] || [ -L "$(PREFIX)" ]; then echo "install-native-command: PREFIX must be new: $(PREFIX)" >&2; exit 2; fi
	@$(MAKE) install-demo-resources PREFIX="$(PREFIX)"
ifeq ($(strip $(NATIVE_JAR_BIN)),)
	@$(MAKE) native-jar-build
endif
ifeq ($(strip $(SUPERVISOR_BIN)),)
	@$(MAKE) supervisor-build
endif
ifeq ($(strip $(NATIVE_METADATA_PLANNER_BIN)),)
	@$(MAKE) native-metadata-prune-transport-cli-build
endif
ifeq ($(strip $(NATIVE_ENVELOPE_BIN)),)
	@$(MAKE) native-module-envelope-build
endif
	@set -eu; \
	L="$(PREFIX)/libexec/ghc-jvm"; \
	ENVELOPE_BIN="$(or $(NATIVE_ENVELOPE_BIN),$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope)"; \
	case "$$ENVELOPE_BIN" in /*) ;; *) echo "install-native-command: envelope path must be absolute: $$ENVELOPE_BIN" >&2; exit 2;; esac; \
	if [ ! -f "$$ENVELOPE_BIN" ] || [ ! -x "$$ENVELOPE_BIN" ]; then echo "install-native-command: module envelope is not an executable file: $$ENVELOPE_BIN" >&2; exit 2; fi; \
	ENV_ROOT="$(ENVELOPE_PRODUCER_ROOT)"; \
	if [ -z "$$ENV_ROOT" ]; then \
	  if [ -n "$(strip $(NATIVE_ENVELOPE_BIN))" ]; then echo "install-native-command: supplied NATIVE_ENVELOPE_BIN requires explicit ENVELOPE_PRODUCER_ROOT=<accepted store root>; refusing to default to PINNED_GHC" >&2; exit 2; fi; \
	  GHC_BIN="$(PINNED_GHC)"; \
	  case "$$GHC_BIN" in /nix/store/?*) ;; *) echo "install-native-command: PINNED_GHC is not a Nix store path: $$GHC_BIN (pass ENVELOPE_PRODUCER_ROOT=<store root>)" >&2; exit 2;; esac; \
	  rest="$${GHC_BIN#/nix/store/}"; ENV_ROOT="/nix/store/$${rest%%/*}"; \
	fi; \
	case "$$ENV_ROOT" in /nix/store/?*) ;; *) echo "install-native-command: envelope producer root is not a store path: $$ENV_ROOT" >&2; exit 2;; esac; \
	case "$$ENV_ROOT" in /nix/store/*/*) echo "install-native-command: envelope producer root is not a top-level root: $$ENV_ROOT" >&2; exit 2;; esac; \
	if [ ! -d "$$ENV_ROOT" ]; then echo "install-native-command: envelope producer root is missing: $$ENV_ROOT" >&2; exit 2; fi; \
	ENV_SHA=$$("$(PYTHON)" -c 'import hashlib,sys; print(hashlib.sha256(open(sys.argv[1],"rb").read()).hexdigest())' "$$ENVELOPE_BIN"); \
	"$(PYTHON)" scripts/emit_envelope_producer_seeds.py \
	  --envelope "$$ENVELOPE_BIN" --envelope-sha "$$ENV_SHA" --roots "$$ENV_ROOT" \
	  --out "$$L/envelope-producer-seeds.txt"; \
	"$(PYTHON)" scripts/emit_envelope_producer_seeds.py --validate "$$L/envelope-producer-seeds.txt"; \
	install -m 555 "$$ENVELOPE_BIN" "$$L/module-envelope"; \
	echo "install-native-command: installed module-envelope plus envelope-producer-seeds.txt ($$ENV_ROOT)"
	@$(MAKE) install-native-cli PREFIX="$(PREFIX)" NATIVE_CMD_NAME=jvm-unknown-java25-ghc-native
	@$(MAKE) install-native-cli PREFIX="$(PREFIX)" NATIVE_CMD_NAME=jvm-unknown-java25-ghc
	@set -eu; \
	L="$(PREFIX)/libexec/ghc-jvm"; PLANNER_BIN="$(or $(NATIVE_METADATA_PLANNER_BIN),$(BUILD_ROOT)/native-cli/bin/prune-transport-cli)"; \
	case "$$PLANNER_BIN" in /*) ;; *) echo "install-native-command: metadata planner path must be absolute: $$PLANNER_BIN" >&2; exit 2;; esac; \
	if [ ! -f "$$PLANNER_BIN" ] || [ ! -x "$$PLANNER_BIN" ]; then echo "install-native-command: metadata planner is not an executable file: $$PLANNER_BIN" >&2; exit 2; fi; \
	SHA_BIN=$$(cat "$$L/sha256sum-path.txt"); \
	case "$$SHA_BIN" in /nix/store/*) ;; *) echo "install-native-command: sha256sum record is not a Nix store path" >&2; exit 2;; esac; \
	if [ ! -x "$$SHA_BIN" ]; then echo "install-native-command: sha256sum record is not executable" >&2; exit 2; fi; \
	install -m 555 "$$PLANNER_BIN" "$$L/metadata-planner"; \
	DIGEST_LINE=$$("$$SHA_BIN" -- "$$L/metadata-planner"); DIGEST=$${DIGEST_LINE%% *}; \
	case "$$DIGEST" in ''|*[!0-9a-f]*) echo "install-native-command: metadata planner digest is not lowercase hex" >&2; exit 2;; esac; \
	if [ "$${#DIGEST}" -ne 64 ]; then echo "install-native-command: metadata planner digest must have 64 digits" >&2; exit 2; fi; \
	printf '%s\n' "$$DIGEST" > "$$L/metadata-planner.sha256"; \
	if [ ! -x "$$L/module-envelope" ]; then echo "install-native-command: module envelope missing after install (envelope installs before install-native-cli)" >&2; exit 2; fi; \
	if [ ! -f "$$L/envelope-producer-seeds.txt" ]; then echo "install-native-command: envelope-producer-seeds record missing after install" >&2; exit 2; fi
	@$(MAKE) install-native-command-mint-receipt PREFIX="$(PREFIX)"

# Mint staging requires canonical owned directories (verifyOwnedDir), so the
# recipe canonicalizes PREFIX first: /tmp is a symlink on macOS and a
# symlinked --home/--out would refuse before any hashing. The mint's output
# uses a fresh private directory; only a successful complete pair replaces
# the installed receipt files.
.PHONY: install-native-command-mint-receipt
install-native-command-mint-receipt: supervisor-build boot-native-mint-build ## Mint the installer-owned bound native receipt against the FINAL install PREFIX (post-install; the mint tree == the serve tree, so the gate's exact reuse check can fire; any skew still falls back to full validation)
	@if [ -z "$(PREFIX)" ]; then echo "install-native-command-mint-receipt: PREFIX=<dir> is required" >&2; exit 2; fi
	@set -eu; \
	P="$(PREFIX)"; if [ ! -d "$$P" ]; then echo "install-native-command-mint-receipt: PREFIX is not a directory: $$P" >&2; exit 2; fi; \
	P=$$(cd "$$P" && pwd -P); L="$$P/libexec/ghc-jvm"; S="$$P/share/ghc-jvm"; \
	if [ ! -f "$$L/jdk-home.txt" ]; then echo "install-native-command-mint-receipt: no jdk-home record; refusing receipt mint" >&2; exit 2; fi; \
	JAVA_EXE="$$(cat "$$L/jdk-home.txt")/bin/java"; \
	if [ ! -x "$$JAVA_EXE" ]; then echo "install-native-command-mint-receipt: recorded java is not executable: $$JAVA_EXE" >&2; exit 2; fi; \
	if [ ! -f "$$L/supervisor-path.txt" ]; then echo "install-native-command-mint-receipt: no supervisor record; refusing receipt mint" >&2; exit 2; fi; \
	SUP_BIN=$$(cat "$$L/supervisor-path.txt"); \
	if [ ! -x "$$SUP_BIN" ]; then echo "install-native-command-mint-receipt: recorded supervisor is not executable: $$SUP_BIN" >&2; exit 2; fi; \
	if [ ! -f "$$L/sha256sum-path.txt" ]; then echo "install-native-command-mint-receipt: no sha256sum record; refusing receipt mint" >&2; exit 2; fi; \
	SHA_BIN=$$(cat "$$L/sha256sum-path.txt"); \
	if [ ! -x "$$SHA_BIN" ]; then echo "install-native-command-mint-receipt: recorded sha256sum is not executable: $$SHA_BIN" >&2; exit 2; fi; \
	MINT_LOG="$(BUILD_ROOT)/install-native-command-mint.log"; \
	"$(PYTHON)" scripts/mint_native_receipt_publish.py \
	  --prefix "$$P" --mint "$(abspath $(BUILD_ROOT))/native-cli/bin/boot-native-mint" \
	  --java "$$JAVA_EXE" --supervisor "$$SUP_BIN" --sha256sum "$$SHA_BIN" \
	  --log "$$MINT_LOG"

# The negative probe below passes ENVELOPE_PRODUCER_ROOT= explicitly: a
# parent command line, MAKEFLAGS, or exported environment would otherwise
# satisfy the gate and let the negative pass vacuously.
.PHONY: install-native-command-supplied-envelope-provenance-check
install-native-command-supplied-envelope-provenance-check: ## Negative: a supplied envelope binary without explicit accepted roots refuses at the provenance gate (fail fast; no build/install work, no PINNED_GHC default).
	@set -eu; \
	T=$$(mktemp -d); trap 'rm -rf "$$T"' EXIT INT TERM; \
	printf '#!/bin/sh\nexit 0\n' > "$$T/supplied-envelope"; chmod 755 "$$T/supplied-envelope"; \
	if $(MAKE) --no-print-directory install-native-envelope-provenance-gate NATIVE_ENVELOPE_BIN="$$T/supplied-envelope" ENVELOPE_PRODUCER_ROOT= > "$$T/refuse.txt" 2>&1; then \
	  echo "install-native-command-supplied-envelope-provenance-check: UNEXPECTED PASS for supplied binary without ENVELOPE_PRODUCER_ROOT" >&2; exit 1; \
	fi; \
	grep -q "requires explicit ENVELOPE_PRODUCER_ROOT" "$$T/refuse.txt" || { echo "install-native-command-supplied-envelope-provenance-check: refusal message missing" >&2; cat "$$T/refuse.txt" >&2; exit 1; }; \
	$(MAKE) --no-print-directory install-native-envelope-provenance-gate NATIVE_ENVELOPE_BIN="$$T/supplied-envelope" ENVELOPE_PRODUCER_ROOT=/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-accepted > "$$T/gate.txt" 2>&1; \
	echo "install-native-command-supplied-envelope-provenance-check: PASS (supplied binary without accepted roots refuses; explicit roots pass the gate)"

install-demo-native: install-demo $(if $(NATIVE_JAR_BIN),,native-jar-build) $(if $(SUPERVISOR_BIN),,supervisor-build) install-native-cli ## Full native setup: install-demo + CLI build + supervisor build + CLI install into PREFIX (legacy Python wrapper untouched)
	echo "install-demo-native: installed to $(PREFIX)"

rts-test-build-fast: ## Host-javac RTS tests into $(BUILD_ROOT)/jvm/rts-test
	@$(PYTHON) scripts/jvm_module_build_fast.py rts-test

rts-build: ## Nix-pinned RTS (temurin-bin-25) installed under $(BUILD_ROOT)/jvm/rts
	@$(PYTHON) scripts/jvm_module_install_nix.py rts

compiler-build: rts-build ## Nix-pinned compiler installed under $(BUILD_ROOT)/jvm/compiler
	@$(PYTHON) scripts/jvm_module_install_nix.py compiler

rts-test-build: rts-build ## Nix-pinned RTS test classes under $(BUILD_ROOT)/jvm/rts-test
	@$(PYTHON) scripts/jvm_module_install_nix.py rts-test

compiler-test-build-fast: ## Host-javac compiler tests into $(BUILD_ROOT)/jvm/compiler-test
	@$(PYTHON) scripts/jvm_module_build_fast.py compiler-test

compiler-test-build: compiler-build ## Nix-pinned compiler tests under $(BUILD_ROOT)/jvm/compiler-test
	@$(PYTHON) scripts/jvm_module_install_nix.py compiler-test

rts-test: rts-test-build ## Run RTS Java harnesses (SelfCheck when present)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.SelfCheck

rts-startup-check: rts-test-build ## Run StartupCheck bootstrap harness (Goal 0024 synthetic)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StartupCheck

.PHONY: rts-addr-effective-offset-check
rts-addr-effective-offset-check: rts-test-build ## Run AddrEffectiveOffsetCheck D-011 effective-dereference overflow regression (Goal 0011)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.AddrEffectiveOffsetCheck </dev/null

rts-thunk-claim-reserve-check: rts-test-build ## Run ThunkClaimReserveFailureCheck D-013 entry-reserve regression (Goal 0023)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThunkClaimReserveFailureCheck </dev/null

.PHONY: rts-frame-stable-reserve-check
rts-frame-stable-reserve-check: rts-test-build-fast ## Check non-spilling resume reserve, typed roots, limits and ordinary spill/underflow behavior
	@ulimit -t 60 && timeout -k 5 60 java -Xmx512m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.FrameStableReserveCheck </dev/null

.PHONY: rts-s0-managed-snapshot-check
rts-s0-managed-snapshot-check: rts-build-fast rts-test-build-fast ## Check Goal 0031 S0 managed byte-span snapshot table and bounded lease protocol
	@ulimit -t 60 && timeout -k 5 120 java -Xmx512m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.S0ManagedSnapshotCheck </dev/null

.PHONY: rts-opt-gc-check
rts-opt-gc-check: rts-build-fast rts-test-build-fast ## Run Goal 0017/0018 runtime trampoline/stack-bounce invariants and multi-GC (G1GC, ParallelGC, SerialGC) semantic equivalence check
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@( ulimit -t 120 2>/dev/null || true; exec timeout -k 10 180 java --enable-native-access=ALL-UNNAMED -Xmx384m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RuntimeOptimizationAndGcCheck ) </dev/null

.PHONY: compiler-s0-managed-span-check
compiler-s0-managed-span-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Check Goal 0031 S0 end-to-end compiler/codegen admission & lowering + managed-span round trip
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 1200 && timeout -k 10 1500 java -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.S0ManagedSpanCompilerCheck </dev/null

.PHONY: rts-weak-check
rts-weak-check: rts-build-fast rts-test-build-fast ## Check Goals 0027/0012 semantic reachability: WeakCheck + accessors + snapshot taker + thread-observe census
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.WeakCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.WeakAccessorsCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.WeakSnapshotTakerCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThreadObserveCheck </dev/null

.PHONY: rts-wave-perf-check
rts-wave-perf-check: rts-build-fast compiler-build-fast rts-test-build-fast ## Run Perf Wave 4..11 and Defects RTS regression suites
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BigNatBridgePerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave4ByteArrayConcurrencyCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave5RtsPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave5AddrCopyNofibCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave6FfiThreadPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave6RtsCatchStmPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave7ByteArrayAddrPapPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave7StmMVarPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave7UnwindAndJarReadPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave8ThrowToCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave8IntegerCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave8ScalarMemoryCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave8FfiPlanCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9BigNatCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9ListOpsCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9ApplyCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9ApplyCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9StackUpdateCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9StackUpdateCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9PackagedFastAndSchedDefectsCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.DefectsRtsIoLinkWaveCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10IngressCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10IngressCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10PapMetadataCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10PapMetadataCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10PapApplyCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10PapApplyCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10IntegerPathsCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10ForeignBoundaryCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10MVarFastPathCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave10MVarFastPathCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave11BigNatPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave11FfiCriticalCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave11ContinuationSliceCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave11FlatPapCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave11FlatPapCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave11CompactHeadersCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave12JvmFlagsCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave12FfiHeapCriticalCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave12BigNatPowModCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -XX:+UseCompactObjectHeaders -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave12SlimConCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave13SwitchPointsCheck </dev/null
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave13ByteArrayLockFreeCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -XX:+UseCompactObjectHeaders -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave13SlimAddrCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -XX:+UseCompactObjectHeaders -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave14SlimThunkCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -XX:+UseCompactObjectHeaders -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave40ZeroCasSingleCapThunkCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -XX:+UseCompactObjectHeaders -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave40ZeroCasSingleCapThunkCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave14CapabilityScratchCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave15HiddenClassPapSpecCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave15CowPromptStackCheck </dev/null
	@mkdir -p "$(BUILD_ROOT)/tmp/w15-leyden"
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave15LeydenShardsValhallaTruffleCheck "$(BUILD_ROOT)/tmp/w15-leyden" </dev/null

.PHONY: rts-wave15-check
rts-wave15-check: rts-build-fast compiler-build-fast rts-test-build-fast ## Run Wave 15 RTS checks (hidden-class Pap spec, CoW prompt stacks, Leyden/valhalla/Truffle)
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave15HiddenClassPapSpecCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave15CowPromptStackCheck </dev/null
	@mkdir -p "$(BUILD_ROOT)/tmp/w15-leyden"
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave15LeydenShardsValhallaTruffleCheck "$(BUILD_ROOT)/tmp/w15-leyden" </dev/null

.PHONY: rts-wave16-check
rts-wave16-check: rts-build-fast compiler-build-fast rts-test-build-fast ## Run Wave 16 RTS checks (FFI leaf verifier+indy, Pap direct+clone, ByteArray litmus/simd, BigNat+Ratio, intrusive Weak)
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave16FfiLeafVerifierAndIndyCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck </dev/null
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ByteArrayLockFreeLitmusCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave16ByteArraySimdAndSlimCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave16BigNatAndRatioCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave16IntrusiveWeakCheck </dev/null

.PHONY: rts-wave17-check
rts-wave17-check: rts-build-fast compiler-build-fast rts-test-build-fast ## Run Wave 17 RTS checks (CatchFrame range-unwind skips, lock-free MVar, pooled StmTxn)
	@ulimit -t 120 && timeout -k 5 240 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave17CatchMVarStmCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck </dev/null

.PHONY: rts-wave19-inline-con-tag-check
rts-wave19-inline-con-tag-check: rts-build-fast rts-test-build-fast ## Run Wave 19 Track 3 checks (inline Con.tag, single-acquire Thunk peek, dead-lane pins)
	@ulimit -t 120 && timeout -k 5 300 java --enable-native-access=ALL-UNNAMED -XX:+UseCompactObjectHeaders -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave19InlineConTagAndThunkCheck </dev/null

.PHONY: rts-wave20-check
rts-wave20-check: rts-build-fast compiler-build-fast rts-test-build-fast compiler-test-build-fast ## Run Wave 20 RTS checks (Pap coalescing extension + widened CombinatorSpecializer; lock-free Thunk.publish, guarded quot/rem, unwind snapshot cache, Fiber stack pool, fast timeout)
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck </dev/null
	@ulimit -t 120 && timeout -k 5 240 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck </dev/null
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave20ThunkOptimisticAndUnwindCheck </dev/null

.PHONY: rts-wave28f-check
rts-wave28f-check: rts-build-fast rts-test-build-fast ## Wave 28F: pure-JDK BigInteger >=32-limb crossover differential + microbenchmark
	@ulimit -t 120 && timeout -k 5 240 java --enable-native-access=ALL-UNNAMED -Xmx2g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave28FBigIntegerCrossoverCheck </dev/null
	@ulimit -t 120 && timeout -k 5 240 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave12BigNatPowModCheck </dev/null

.PHONY: compiler-wave-perf-check
compiler-wave-perf-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Perf Wave 7..12 and Defects compiler and boot-refresh regression suites
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave7BootAndConcSyncCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave7ConShapesAndCodegenCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave8ContinuationCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave9BigNatIntrinsicCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave9ListIntrinsicCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave9LoopRegionCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave9DirectWorkerCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.DefectsAdmissionWaveCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.DefectsFinishedWaveCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test:$(BUILD_ROOT)/deps/bcprov-jdk18on-1.83.jar" ghcjvm.compiler.DefectsPlanPruneWaveCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave10IntegerIntrinsicCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave10PapEmissionCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave10AddrScalarizationCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave10RegionCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave11CodegenPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave12CodegenAndAllocPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Dghcjvm.fastRuntime=true -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave12CodegenAndAllocPerfCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave13IndyPicAndLoaderCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave14ShadowFramesAndPureWorkerCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave15OptimisticEvalCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave17RegionEscapeCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave20PapCoalesceCheck </dev/null

.PHONY: wave20-addr-hoist-check
wave20-addr-hoist-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 20 Addr hoist/lane-fusion/pack check
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave20AddrHoistAndPlusFusionCheck </dev/null

.PHONY: compiler-wave15-check
compiler-wave15-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 15 compiler check (optimistic let evaluation, default enabled)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave15OptimisticEvalCheck </dev/null

.PHONY: compiler-wave16-check
compiler-wave16-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 16 compiler checks (ByteArray direct lowering, BigNat inline spec, recursive pure+bitops, Con box escape)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave16ByteArrayDirectLoweringCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave16BigNatInlineSpecCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave16RecursivePureAndBitopsCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave16ConBoxEscapeCheck </dev/null

.PHONY: compiler-wave17-check
compiler-wave17-check: rts-build-fast compiler-build-fast compiler-test-build-fast validator-build-fast ## Run Wave 17 compiler checks (jstg-2.3-draft opt facts + ImportBootstrap $direct, region escape, SCC supermethods)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test:$(BUILD_ROOT)/jvm/validator" ghcjvm.compiler.Wave17Jstg23AndImportBootstrapCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave17RegionEscapeCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave17SccSupermethodCheck </dev/null

.PHONY: rts-wave18-check
rts-wave18-check: rts-build-fast compiler-build-fast rts-test-build-fast compiler-test-build-fast ## Run Wave 18 checks (frontend co-tuning + memchr, Truffle PE + Valhalla multi-return, native-hs parity and warm daemon)
	@mkdir -p "$(BUILD_ROOT)/tmp/w18-tv"
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave18TrufflePeAndValhallaMultiReturnCheck "$(BUILD_ROOT)/tmp/w18-tv" </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave18FrontendCoTuningAndMemchrCheck </dev/null
	@timeout -k 60 1800 $(PYTHON) -B -u -m unittest tests/e2e/test_wave18_native_hs_parity_and_warm_daemon.py -v </dev/null

.PHONY: compiler-wave18-check
compiler-wave18-check: rts-build-fast compiler-build-fast compiler-test-build-fast rts-test-build-fast ## Run Wave 18 checks (frontend co-tuning + memchr, Truffle PE + Valhalla multi-return, native-hs parity and warm daemon)
	@mkdir -p "$(BUILD_ROOT)/tmp/w18-tv"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave18FrontendCoTuningAndMemchrCheck </dev/null
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave18TrufflePeAndValhallaMultiReturnCheck "$(BUILD_ROOT)/tmp/w18-tv" </dev/null
	@timeout -k 60 1800 $(PYTHON) -B -u -m unittest tests/e2e/test_wave18_native_hs_parity_and_warm_daemon.py -v </dev/null

.PHONY: compiler-wave26a-check
compiler-wave26a-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 26A check (dispatch-observed single-cap Thunk claim, flat Pap, TMC on map/filter/++/replicate, Double/nested stream fusion)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave26AThunkPapTmcStreamCheck </dev/null

.PHONY: compiler-wave20-check
compiler-wave20-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 20 checks (indy FFI + small mem intrinsics, unpoisoned $pure/$pureRec, curried Pap coalescing) plus Wave 14/16 pure-worker gates
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave20FfiIndyAndSmallMemIntrinsicCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave14ShadowFramesAndPureWorkerCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave16RecursivePureAndBitopsCheck </dev/null
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave20PureWorkerUnpoisonCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave20PapCoalesceCheck </dev/null

.PHONY: compiler-wave24-check
compiler-wave24-check: rts-build-fast compiler-build-fast compiler-test-build-fast rts-test-build-fast ## Run Wave 24 checks ($jvmDirect structured recursion over strict ADTs/arrays) plus Wave14 shadow-frame, stack, async, weak, and Wave21 gates
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave24JvmDirectAdtRecursionCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave14ShadowFramesAndPureWorkerCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave21ConFlatAndInlineCaseCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.AsyncCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.WeakCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.AnnotateStackCheck </dev/null

.PHONY: compiler-nofib-e-check
compiler-nofib-e-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run NoFib Track E checks (generalized $pureRec/$jvmDirect/$unboxed admission: mutual lifted SCCs, wide multi-scalar tuples, wide constructor fields)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.NofibEGeneralizedAdmissionCheck </dev/null

.PHONY: compiler-wave22a-check
compiler-wave22a-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 22A check (promoted ISO-02a/03 winners default-on, BigNatOps AOT warmup, boot-archive --frontend-cotune recording)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave22APromotedIsoAndBootCotuneCheck </dev/null

.PHONY: compiler-wave25-check
compiler-wave25-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 25 checks (default frontend co-tuning + funbox-small-strict-fields, wide-flat Con W3R1/R5-R8)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave25UnboxStrictAndWideConCheck </dev/null

.PHONY: compiler-wave27-check
compiler-wave27-check: rts-build-fast compiler-build-fast compiler-test-build-fast rts-test-build-fast ## Run Wave 27 checks (pure <init> for C2/Graal PEA, basic-block coalesced alloc charging, compact headers + --gc profiles) plus SelfCheck green
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 300 && timeout -k 10 600 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave27PureInitAndCoalescedAllocCheck </dev/null
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.SelfCheck </dev/null

.PHONY: compiler-wave22b-crossmodule-condy-check
compiler-wave22b-crossmodule-condy-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Wave 22B -XX:AOTCache-clean cross-module linking + LinkerCondy/CafBootstrap check (ADR 0012 §1a/§1c, INV-RTS-003)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave22BCrossModuleAndCondyCheck </dev/null

.PHONY: compiler-closedworld-crossmodule-check
compiler-closedworld-crossmodule-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Track C closed-world link-closure cross-module resolution check (static $sdirect + condy constructors, absent-target fallback, link/run parity)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.ClosedWorldCrossModuleCheck </dev/null

.PHONY: compiler-wave11-codegen-perf-check
compiler-wave11-codegen-perf-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Run Perf Wave 11-1 compiler lowering slice (Wave11CodegenPerfCheck)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 60 && timeout -k 5 120 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Wave11CodegenPerfCheck </dev/null

.PHONY: compiler-weak-qual-source-check
compiler-weak-qual-source-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Check Goals 0027/0012 weak end-to-end compiler/codegen admission & performGC lowering + qualification programs
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 1200 && timeout -k 10 1500 java -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.WeakQualSourceCheck </dev/null

.PHONY: compiler-boot-closure-services-check
compiler-boot-closure-services-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Check Phase 21 boot-closure expansion: panic/absentError + rintDouble/rintFloat admission & lowering + Fingerprint/Typeable/Natural/UnboxedSums/RealFrac qualification programs
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 1200 && timeout -k 10 1500 java -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.BootClosureServicesCheck </dev/null

.PHONY: compiler-bco-reflection-qual-check
compiler-bco-reflection-qual-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Check Phase 23 BCO/registered-mode + stack-inspection/closure-reflection/compact-region end-to-end -O0/-O1 Haskell qualification
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 1200 && timeout -k 10 1500 java -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.BcoAndReflectionQualCheck </dev/null

.PHONY: compiler-multi-unit-package-qual-check
compiler-multi-unit-package-qual-check: rts-build-fast compiler-build-fast compiler-test-build-fast ## Check Phase 24 multi-unit package DAG (3-unit -O0/-O1), deterministic rebuild, interface/link invalidation, and hs-boot mutual recursion (Goals 0016/0026)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@ulimit -t 1200 && timeout -k 10 1500 java -Xmx2g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.MultiUnitPackageQualCheck </dev/null

rts-active-inbox-throwto-check: rts-test-build ## Run ActiveInboxThrowToCheck D-014 self-dispatch repro (Goal 0023)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ActiveInboxThrowToCheck </dev/null

rts-stm-multi-tvar-retry-check: rts-test-build ## Run StmMultiTVarRetryCheck D-028 non-last-write wake family (Goal 0023)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StmMultiTVarRetryCheck </dev/null

.PHONY: rts-muse-stm-retry-check
rts-muse-stm-retry-check: ## Run multi-carrier STM retry races against prebuilt RTS/test classes
	@ulimit -t 60 && timeout -k 5 60 java --enable-native-access=ALL-UNNAMED -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MuseStmMultiCarrierRetryCheck </dev/null

.PHONY: rts-muse-nio-failure-check
rts-muse-nio-failure-check: ## Run terminal NIO failure, fatal teardown and exact-owner-close regressions against prebuilt classes
	@ulimit -t 60 && timeout -k 5 60 java --enable-native-access=ALL-UNNAMED -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MuseWaitWakeNioFailureCheck </dev/null

.PHONY: rts-muse-stm-snapshot-check
rts-muse-stm-snapshot-check: ## Run bounded TVar snapshot fallback and retained R5 oracle against prebuilt classes
	@ulimit -t 60 && timeout -k 5 60 java --enable-native-access=ALL-UNNAMED -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MuseStmSnapshotFallbackCheck </dev/null

# Prebuilt classes: compile once with the existing RTS/test build, then
# select this focused interoperability regression under the shared controller.
MEMORY_NARROW_MIX_RTS_CP ?= $(BUILD_ROOT)/jvm/rts
MEMORY_NARROW_MIX_TEST_CP ?= $(BUILD_ROOT)/jvm/rts-test
.PHONY: rts-memory-narrow-mix-check
rts-memory-narrow-mix-check: ## Check narrow ByteArray/Addr CAS coherence on shared pinned storage (prebuilt classes)
	@ulimit -t 60 && timeout -k 5 30 java --enable-native-access=ALL-UNNAMED -Xmx384m -XX:ActiveProcessorCount=4 -Xverify:all -cp "$(MEMORY_NARROW_MIX_RTS_CP):$(MEMORY_NARROW_MIX_TEST_CP)" ghcjvm.rts.MuseMemoryNarrowMixCheck </dev/null

.PHONY: rts-muse-runtime-check
rts-muse-runtime-check: ## Run the three Muse runtime regressions serially after one admitted RTS/test build
	@$(MAKE) --no-print-directory rts-muse-stm-retry-check
	@$(MAKE) --no-print-directory rts-muse-nio-failure-check
	@$(MAKE) --no-print-directory rts-muse-stm-snapshot-check

.PHONY: rts-post-owner-migration-check
rts-post-owner-migration-check: ## Run PostToOwnerMigrationCheck D-015 atomic-publication regression against prebuilt RTS/test artifacts (no rebuild here; one batched rts-test-build after admission, then focused runs)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.PostToOwnerMigrationCheck </dev/null

.PHONY: rts-migration-ownership-check
rts-migration-ownership-check: ## Run MigrationOwnershipCheck D-015 deferred-migration regression against prebuilt RTS/test artifacts (no rebuild here; one batched rts-test-build after admission, then focused runs)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MigrationOwnershipCheck </dev/null

.PHONY: rts-migration-abort-multi-pending-check
rts-migration-abort-multi-pending-check: ## Run D-015 multi-pending abort regression against prebuilt RTS/test artifacts (one admitted build, no implicit rebuild)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MuseMigrationAbortMultiPendingCheck </dev/null

.PHONY: rts-migration-executing-repro-check
rts-migration-executing-repro-check: ## Run MigrationExecutingRepro old-API witness standalone against prebuilt RTS/test artifacts (parent RED builds only this file against old RTS; no rebuild here)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MigrationExecutingRepro </dev/null

.PHONY: rts-aligned-pinned-bytearray-check
rts-aligned-pinned-bytearray-check: ## Run AlignedPinnedByteArrayCheck D-008 alignment regression against prebuilt RTS/test artifacts (no rebuild here; one batched rts-test-build after admission, then focused runs)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.AlignedPinnedByteArrayCheck </dev/null

.PHONY: rts-catchretry-async-abort-check
rts-catchretry-async-abort-check: ## Check nested orElse async-abort read retention and nested UPDATE recovery (prebuilt RTS/test artifacts; no implicit rebuild)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.CatchRetryAsyncAbortBoundaryCheck </dev/null
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.StmOrElseUpdateBoundaryCheck </dev/null

.PHONY: rts-atomically-restart-boundary-check
rts-atomically-restart-boundary-check: ## Check ATOMICALLY restart inner-update/mask/underflow/reserve boundaries (prebuilt RTS/test artifacts; one admitted build)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.AtomicallyRestartBoundaryCheck </dev/null

.PHONY: rts-async-stm-thunk-recovery-check
rts-async-stm-thunk-recovery-check: ## Run AsyncStmThunkRecoveryCheck D-002 thunk witness against prebuilt RTS/test artifacts (no rebuild here; one batched rts-test-build after admission, then focused runs)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.AsyncStmThunkRecoveryCheck </dev/null

.PHONY: rts-device-check
rts-device-check: ## Run DeviceCheck full parent harness (FD1 worker-death/dequeue/current windows; self-forks probes via java.home + /dev/null; prebuilt artifacts only, no rebuild here; one batched rts-test-build after admission, then focused runs)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.DeviceCheck </dev/null

# Prebuilt-only defect regressions: the admitted controller builds the assembled
# candidate once, then invokes focused leaves without another compilation.
.PHONY: rts-mvar-put-lifetime-check compiler-mvar-put-lifetime-check compiler-thunk-result-admission-check
.NOTPARALLEL: rts-mvar-put-lifetime-check compiler-mvar-put-lifetime-check compiler-thunk-result-admission-check
rts-mvar-put-lifetime-check: ## Run D-041 put staging/cancellation checks on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-mvar-put-lifetime-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.MVarPutRegisterCheck </dev/null

compiler-mvar-put-lifetime-check: ## Run D-041 emitted put/tryPut checked-extent regressions on admitted prebuilt artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "compiler-mvar-put-lifetime-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.MVarPutEmitCheck </dev/null

compiler-thunk-result-admission-check: ## Run D-048 malformed heap-thunk refusal and legal result controls on admitted prebuilt artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "compiler-thunk-result-admission-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.ThunkResultAdmissionCheck </dev/null

.PHONY: rts-revoked-async-drain-check rts-jar-duplicate-check compiler-program-jar-duplicate-check
.NOTPARALLEL: rts-revoked-async-drain-check rts-jar-duplicate-check compiler-program-jar-duplicate-check
rts-revoked-async-drain-check: ## Run D-045 revoked-request stack-depth and delivery controls on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-revoked-async-drain-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RevokedAsyncDrainCheck </dev/null

rts-jar-duplicate-check: ## Run D-034 runtime program-JAR exact-name refusal on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && test -d "$(BUILD_ROOT)/tmp" || { echo "rts-jar-duplicate-check: requires the existing admitted one-heavy controller and owned scratch directory" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.JarDuplicateCheck </dev/null

compiler-program-jar-duplicate-check: ## Run D-034 real extraction, failed-publication and frame-evidence controls on admitted prebuilt artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && test -d "$(BUILD_ROOT)/tmp" || { echo "compiler-program-jar-duplicate-check: requires the existing admitted one-heavy controller and owned scratch directory" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.AssembleFrameEvidenceCheck </dev/null

.PHONY: rts-throwto-revoke-arbitration-check compiler-literal-range-admission-check
.NOTPARALLEL: rts-throwto-revoke-arbitration-check compiler-literal-range-admission-check
rts-throwto-revoke-arbitration-check: ## Reproduce the existing throwTo claim/revoke window on admitted prebuilt artifacts (no repaired-runtime claim)
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-throwto-revoke-arbitration-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThrowToRevokeArbitrationCheck </dev/null

compiler-literal-range-admission-check: ## Run D-046 direct-compiler literal refusal and legal lowering controls on admitted prebuilt artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && test -d "$(BUILD_ROOT)/tmp" || { echo "compiler-literal-range-admission-check: requires the existing admitted one-heavy controller and owned scratch directory" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.LiteralAdmissionRangeCheck </dev/null

.PHONY: compiler-constructor-layout-check compiler-string-hex-refusal-check rts-throwto-atomic-arbitration-check
.NOTPARALLEL: compiler-constructor-layout-check compiler-string-hex-refusal-check rts-throwto-atomic-arbitration-check
compiler-constructor-layout-check: ## Run D-038 boxed layout admission, typed lowering backstops and positive bytecode verification on admitted prebuilt artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "compiler-constructor-layout-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.ConstructorLayoutAdmissionCheck </dev/null

compiler-string-hex-refusal-check: ## Run D-027 Reader and compiler refusal/publication controls on admitted prebuilt artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && test -d "$(BUILD_ROOT)/tmp" || { echo "compiler-string-hex-refusal-check: requires the existing admitted one-heavy controller and owned scratch directory" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.ReaderHexRefusalCheck </dev/null

rts-throwto-atomic-arbitration-check: ## Run repaired throwTo arbitration schedules on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-throwto-atomic-arbitration-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThrowToAtomicArbitrationCheck </dev/null


.PHONY: native-mvar-put-lifetime-pipeline-check
native-mvar-put-lifetime-pipeline-check: ## Run D-041 native O0/O1 vs installed-source copied-JAR put/cancel/replay acceptance inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-mvar-put-lifetime-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_mvar_put_lifetime_pipeline.py NativeMVarPutLifetimePipeline.test_put_lifetime -v

.PHONY: native-throwto-arbitration-pipeline-check
.NOTPARALLEL: native-throwto-arbitration-pipeline-check
native-throwto-arbitration-pipeline-check: ## Run throwTo delivery/cancellation native O0/O1 vs fresh installed copied-JAR controls inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-throwto-arbitration-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_throwto_arbitration_pipeline.py NativeThrowToArbitrationPipeline.test_throwto_cancellation -v

.PHONY: rts-catch-mask-restore-check compiler-case-alternative-admission-check rts-spark-accounting-check
.NOTPARALLEL: rts-catch-mask-restore-check compiler-case-alternative-admission-check rts-spark-accounting-check
rts-catch-mask-restore-check: ## Check catch-mask restoration and pinned AP_STACK mask parity (prebuilt RTS/test artifacts)
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-catch-mask-restore-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.CatchMaskRestoreCheck </dev/null
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ApStackMaskResumeCheck </dev/null

compiler-case-alternative-admission-check: ## Run D-018 case-kind refusal and positive bytecode controls on admitted prebuilt compiler artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "compiler-case-alternative-admission-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.CaseAlternativeAdmissionCheck </dev/null

rts-spark-accounting-check: ## Run D-006 spark publication/accounting controls on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-spark-accounting-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.SparkAccountingCheck </dev/null

.PHONY: rts-linker-static-admission-check native-pinned-bytearray-overlap-pipeline-check
.NOTPARALLEL: rts-linker-static-admission-check native-pinned-bytearray-overlap-pipeline-check
rts-linker-static-admission-check: ## Run D-021/D-026 malformed static-manifest refusals on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-linker-static-admission-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.LinkerStaticAdmissionCheck </dev/null

native-pinned-bytearray-overlap-pipeline-check: ## Run D-016 pinned overlap native O0/O1 vs fresh installed copied-JAR controls inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-pinned-bytearray-overlap-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_pinned_bytearray_overlap_pipeline.py NativePinnedByteArrayOverlapPipeline.test_pinned_overlap -v

.PHONY: rts-fiber-segment-count-check
.NOTPARALLEL: rts-fiber-segment-count-check
rts-fiber-segment-count-check: ## Run D-040 attached stack-segment counting controls on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-fiber-segment-count-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.FiberSegmentCountCheck </dev/null

.PHONY: rts-compact-indirection-check native-compact-settled-indirection-pipeline-check
.NOTPARALLEL: rts-compact-indirection-check native-compact-settled-indirection-pipeline-check
rts-compact-indirection-check: ## Run settled compact-indirection and refusal controls on admitted prebuilt RTS/test artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "rts-compact-indirection-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.CompactIndirectionCheck </dev/null

native-compact-settled-indirection-pipeline-check: ## Run settled compact Haskell native O0/O1 vs fresh installed copied-JAR controls inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-compact-settled-indirection-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_compact_settled_indirection_pipeline.py NativeCompactSettledIndirectionPipeline.test_settled_indirection -v

.PHONY: compiler-plan-bridge-word-quot-rem-check
.NOTPARALLEL: compiler-plan-bridge-word-quot-rem-check
compiler-plan-bridge-word-quot-rem-check: ## Run v1.13 single-plan bridge selection and typed refusal controls on admitted prebuilt compiler artifacts
	@test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 || { echo "compiler-plan-bridge-word-quot-rem-check: requires the existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.PlanBridgeWordQuotRemCheck </dev/null

.PHONY: native-checked-array-bounds-pipeline-check
.NOTPARALLEL: native-checked-array-bounds-pipeline-check
native-checked-array-bounds-pipeline-check: ## Run checked base-array native O0/O1 vs fresh installed copied-JAR controls inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-checked-array-bounds-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_checked_array_bounds_pipeline.py NativeCheckedArrayBoundsPipeline.test_checked_array_bounds -v

rts-stdio-check: rts-test-build ## Run LibcStdioCheck libc putchar lane (Goal 0029)
	@java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.LibcStdioCheck

# B3R-4: W0.7 RtsIfaceCheck. Recipe builds (not make prereqs) so CHECKS stays
# leaf-only for check-report. Fails loud until W0.7 lands the class.
rts-iface-check: ## W0.7 RTS interface freeze harness (RtsIfaceCheck) + W1.2 ownership
	@$(MAKE) --no-print-directory rts-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RtsIfaceCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.OwnershipCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThrowToDeliveryCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.HarnessSeamDriver
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ByteArrayCorpusProbe
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeHelloCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.H2aCStringCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.FdWriteProbe 68656c6c6f 3 2 > /dev/null

# X-STATICS XF-5: the linker fill-pass harness runs green on its own leaf,
# not folded into SelfCheck (EXPECTED_CHECKS stays 270). Recipe builds (not
# make prereqs) so CHECKS stays leaf-only for check-report.
rts-xsfill-check: ## X-statics linker fill-pass harness (XsFillCheck)
	@$(MAKE) --no-print-directory rts-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.XsFillCheck

# W1.7-R3 R3-8: blackhole/Thunk regression harnesses. Recipe builds
# (not make prereqs) so CHECKS stays leaf-only for check-report.
r3-checks: ## W1.7-R3 blackhole/Thunk harnesses (race/reentry/loop/raise-share/stack-overflow/revert-spill/cancel/publish-order)
	@$(MAKE) --no-print-directory rts-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeApStackRaceCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeApStackReentryCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeLoopCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeRaiseShareCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeStackOverflowCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RevertSpillCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThunkCancelCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThunkPublishOrderCheck

# W1.1-r3: A′ owner-step wait/wake harness + RC-4 layer 3. No expectDefect.
# Closes W0.3m-check-rts-conc-ledger. Donor builds never reachable from check.
rts-wait-litmus: ## Goal 0023 W1.1-r3 A′ harness + RC-4 (real RTS; invariants)
	@$(MAKE) --no-print-directory rts-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.HarnessSeamDriver --gate
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Rc4RealThreadLitmus all 400
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.ThunkPayloadLitmusCheck
	@$(PYTHON) -m unittest discover -s tests/rts_conc -v
	@n=$$(grep -c 'def test_' tests/rts_conc/test_*.py); \
	  test "$$n" -ge 9 || { echo "rts-wait-litmus: expected >=9 tests, got '$$n'" >&2; exit 1; }

check-rts-conc: rts-wait-litmus ## Alias: W1.1-r3 concurrency harness module gate

# Non-check: regenerable baseline observation evidence (item 22; not failing-first).
w1.1-r3-evidence: ## Write oracle/0000/evidence/2026-09-23-w1.1-r3-failing-first baseline (NOT a gate)
	@$(MAKE) --no-print-directory rts-test-build
	@GHC_JVM_PARENT_SHA=$$(/usr/bin/git rev-parse --short=8 HEAD 2>/dev/null); \
	  export GHC_JVM_PARENT_SHA; \
	  java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.HarnessSeamDriver \
	    --evidence oracle/0000/evidence/2026-09-23-w1.1-r3-failing-first

# Non-check: HR-3 production mutants M1..M10 (scratch export); RED next to green baseline.
w1.1-r3-mutation-check: ## Scratch-export W1.1-r3 M1..M10; assert required RED (NOT a gate)
	@$(PYTHON) scripts/w11_r3_mutation_check.py $(if $(EVIDENCE),--evidence "$(EVIDENCE)",) $(if $(ONLY),--only "$(ONLY)",)

# W1.2-r3 delta O2T-1: scripted source mutations in BUILD_ROOT/mutants/<name>;
# never flags in production. Optional EVIDENCE=dir records logs.
rts-mutation-check: ## Scratch-export RTS mutations; assert named OwnershipCheck FAILs go RED
	@$(PYTHON) scripts/rts_mutation_check.py $(if $(EVIDENCE),--evidence "$(EVIDENCE)",)

# Family wrong-answer mutants: conformance/mutants/<feature>/<name>.patch
# (scratch jvm export + --check-jvm; all-same fails). Twin of rts-mutation-check.
# Wired into `ready` (builds jars); intentionally NOT in `check` / CHECKS.
conformance-mutation-check: ## Scratch-export conformance mutants; require ≥1 check-jvm DIFFERENT + exit=1 (ready-only; not check)
	@$(PYTHON) scripts/conformance_mutation_check.py $(if $(EVIDENCE),--evidence "$(EVIDENCE)",) $(if $(FEATURE),--feature "$(FEATURE)",) $(if $(ONLY),--only "$(ONLY)",) $(if $(ALLOW_EMPTY),--allow-empty,)

class-size-mutation-check: ## Batch-5b LOW: replay tests/class-size/mutants/*.patch in scratch worktrees; require rc=1 + FAIL row each (ready-only; not check)
	@$(PYTHON) scripts/jvm_patch_mutation_check.py tests/class-size/mutants

sdr-mutation-check: ## SHOW-A1 SDRA-5: replay fixtures/mutants/sdr-*.patch in scratch worktrees; require rc=1 + FAIL row each (ready-only; not check)
	@$(PYTHON) scripts/jvm_patch_mutation_check.py jvm/compiler/test/ghcjvm/compiler/fixtures/mutants

# B3R-4: compile jvm/compiler/test and run W0.8 CompilerAbiCheck (not test -f).
compiler-test: ## W0.8 CompilerAbiCheck (compiles jvm/compiler/test)
	@$(MAKE) --no-print-directory compiler-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.CompilerAbiCheck

# Queue2 void checks (Goal 0024 VV): run the existing Queue2VoidCheck then
# the new Queue2VvCheck in one serial job through the normal
# compiler-test-build route. Heavy Java: run under an owned lease; the
# broader compiler-test gate stays unchanged. Actual runs UNRUN until then.
.PHONY: queue2-void-checks
queue2-void-checks: compiler-test-build ## Queue2VoidCheck + Queue2VvCheck, serial, one job
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Queue2VoidCheck
	@java -Xmx1g -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.Queue2VvCheck

# Focused FFI regression (Goal 0029 stdio-putchar): run the existing
# FFIAdmissionCheck.run() thin main through the normal compiler-test-build
# route, without rerunning the full CompilerAbiCheck groups. Uses an owned
# java.io.tmpdir under BUILD_ROOT (only that owned dir is created). Heavy
# Java: run under an owned lease; the broader compiler-test gate stays
# unchanged. Actual runs UNRUN until then.
.PHONY: compiler-ffi-check
compiler-ffi-check: compiler-test-build ## Focused FFIAdmissionCheck leaf (owned tmpdir, bounded wall)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@timeout -k 10 300 java -Xmx1g -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.FFIAdmissionCheck

# PlanTargetRecordCheck: TEST ONLY structured target-record seam over supplied
# REAL pinned-producer documents (default-off identity, byte-identical program
# JARs, full row/classfile/link bindings, failure publication). Built by the
# existing compiler-test-build driver (strict -Xlint:all -Werror); no new
# framework. Caller supplies an absent owned dir, the entry document, and at
# least one dependency document whose module differs from the entry's; all
# paths absolute. Heavy Java run: schedule as a later batch under an owned
# lease, never concurrent with another heavy job.
# Usage: make compiler-plan-target-record-check PLAN_TARGET_ABSENT_DIR=/absent/owned ENTRY_DOC=/abs/entry.jstg.json DEP_DOCS="/abs/dep1.jstg.json [...]"
compiler-plan-target-record-check: ## PlanTargetRecordCheck over caller-supplied real documents (existing driver build; heavy, run batched under owned lease)
	@$(MAKE) --no-print-directory compiler-test-build
	@test -n "$(PLAN_TARGET_ABSENT_DIR)" -a -n "$(ENTRY_DOC)" -a -n "$(DEP_DOCS)" || (echo "UNRUN: set PLAN_TARGET_ABSENT_DIR ENTRY_DOC DEP_DOCS to absolute caller-bound paths"; exit 2)
	@test ! -e "$(PLAN_TARGET_ABSENT_DIR)" || (echo "UNRUN: PLAN_TARGET_ABSENT_DIR must be absent"; exit 2)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.PlanTargetRecordCheck "$(PLAN_TARGET_ABSENT_DIR)" "$(ENTRY_DOC)" $(DEP_DOCS)

plan-tailcall-check: ## Run PlanTailCallCheck v1.5 tail-call controls over the corrected Java cohort (existing driver build; UNRUN under HOLD)
	@$(MAKE) --no-print-directory compiler-test-build
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.plan.PlanTailCallCheck

# Frame evidence checks (Goal 0029 v1.11): compile ONLY the compiler-test
# module once via the existing compiler-test-build-fast driver (which fails
# loud unless already-built rts/compiler classes are present -- Root runs
# compiler-build-fast first in the same batch) and run each real main ONCE,
# serial, over the real selection/extraction/boundary/consumer paths:
# FrameBridgeCheck (bounded selection), AssembleFrameEvidenceCheck (real
# extractProgram), PlanFrame111BoundaryCheck (pair fixture),
# PlanFrame111EntryConsumerCheck (entry consumer). No core RTS/validator
# rebuild here, no new framework, no whole-CompilerAbiCheck prerequisite.
# Every java run carries explicit -Xmx256m -XX:ActiveProcessorCount=4 bounds
# plus -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" (owned tmpdir; JVM ignores TMPDIR).
# Heavy Java: Root owns the SINGLE assembled
# new-Java/nativeCLI/install/source-native/JAR run under an owned lease,
# never concurrent with another heavy job. Actual runs UNRUN until then.
.PHONY: frame-evidence-checks
frame-evidence-checks: compiler-test-build-fast ## FrameBridgeCheck + AssembleFrameEvidenceCheck + PlanFrame111BoundaryCheck + PlanFrame111EntryConsumerCheck (existing fast-driver build; heavy, run batched under owned lease)
	@test -d "$(BUILD_ROOT)/jvm/rts" -a -d "$(BUILD_ROOT)/jvm/compiler" -a -d "$(BUILD_ROOT)/jvm/compiler-test" || (echo "frame-evidence-checks: missing built classes under $(BUILD_ROOT)/jvm (need rts, compiler, compiler-test); run make compiler-build-fast first" >&2; exit 2)
	@mkdir -p "$(BUILD_ROOT)/tmp"
	@java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.FrameBridgeCheck
	@java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.AssembleFrameEvidenceCheck
	@java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.plan.PlanFrame111BoundaryCheck
	@java -Xmx256m -XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.plan.PlanFrame111EntryConsumerCheck

jstg-build: ## JSTG validator is pure Python; nothing to build
	@true

jstg-test: jstg2-tests ## Alias

jvm-fast: rts-build-fast compiler-build-fast rts-test-build-fast ## Fast host-javac path into $(BUILD_ROOT)/jvm/
	@echo "jvm-fast: $(BUILD_ROOT)/jvm/ghc-jvm-rts.jar $(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar"

jvm: rts-build compiler-build rts-test-build ## Nix-pinned JVM modules under $(BUILD_ROOT)/jvm/ (no shared wipe)
	@echo "jvm: $(BUILD_ROOT)/jvm/ghc-jvm-rts.jar $(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar"

jstg2-tests: ## Goal 0022 AC4: the independent JSTG v2 validator's tests and rule fixtures (run inside nix develop)
	@$(PYTHON) -m unittest discover -s jstg2 -t . -p "test_*.py" -v
	@$(PYTHON) -m jstg2.make_fixtures --check

goal0005-tests: ## Goal 0005 suites under tests/goal0005/: classifier, audit, oracle capture, order, differential and negative corpus, stack and fuel, live extent and state scan, allocation scan, sandbox (builds the frontend and JARs first; run inside nix develop)
	@# The tools are built by the recipe, not as prerequisites, as for e2e.
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0005 -v

goal0005-corpus: ## Goal 0005 differential runner alone, over oracle/0005/corpus at -O0 and -O1 (also part of goal0005-tests; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0005 -p 'test_corpus_*.py' -v

goal0005-negative: ## Goal 0005 negative corpus runner alone, over oracle/0005/corpus N cases at -O0 and -O1 (also part of goal0005-tests; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0005 -p 'test_corpus_negative.py' -v

goal0005-heavy: ## Goal 0005 freeze §10 determinism builds: 3 detached clones and the varied subset (hours; not in check; EVIDENCE=DIR; run inside nix develop)
	@test -n "$(EVIDENCE)" || { echo "goal0005-heavy: set EVIDENCE=oracle/0005/evidence/<date>-determinism" >&2; exit 2; }
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) scripts/goal0005_determinism.py whole --evidence "$(EVIDENCE)"
	@$(PYTHON) scripts/goal0005_determinism.py subset --evidence "$(EVIDENCE)"

goal0005-bundles: ## Goal 0005 freeze §12 in CI form: a replayed reproduction bundle for every failing positive program (BUNDLES=DIR; run inside nix develop)
	@test -n "$(BUNDLES)" || { echo "goal0005-bundles: set BUNDLES=DIR" >&2; exit 2; }
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) scripts/goal0005_bundles.py --bundles "$(BUNDLES)"

goal0000-tests: ## Periodic-review / CG-1 suites under tests/goal0000/ (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0000 -v
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.PapUnsafeSharingEnvTest

goal0006-tests: ## Goal 0006 suites under tests/goal0006/: lazy/PAP differential corpus (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0006 -v

goal0007-tests: ## Goal 0007 suites under tests/goal0007/: stack/continuation differential corpus (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0007 -v

goal0008-tests: ## Goal 0008 suites under tests/goal0008/: async/mask/update state machine (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0008 -v

goal0009-tests: ## Goal 0009 suites under tests/goal0009/: scheduler/MVar/throwTo state machine (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0009 -v

goal0010-tests: ## Goal 0010 suites under tests/goal0010/: STM/sparks/timers/NIO/bound (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0010 -v

goal0011-tests: ## Goal 0011 suites under tests/goal0011/: memory/arrays/atomics/addresses/stable (builds the frontend and JARs first; run inside nix develop)
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/goal0011 -v

e2e: ## Goal 0022 suites under tests/e2e/ (builds the frontend and JARs first; run inside nix develop)
	@# The tools are built by the recipe, not as prerequisites, so every
	@# target in CHECKS keeps no prerequisites of its own (see check-report).
	@$(MAKE) --no-print-directory frontend jvm
	@$(PYTHON) -m unittest discover -s tests/e2e -v

# Historical optional extra-denial fixture, superseded as Goal 0029 acceptance
# by the explicit 2026-10-30 practical no-Python-dependency decision.
# Maintained no-Python fresh-source pipeline leaf: the exact documented
# unittest from test_native_no_python_pipeline.py (no second
# pipeline/framework). Heavy: schedule as a later batch under an owned
# lease, never concurrent with another heavy job. Qualification uses the
# exact documented unittest, not this wrapper's existence.
native-no-python-pipeline-check: ## Historical optional whole-CLI denial fixture (not Goal 0029 acceptance; heavy, owned lease required)
	@cd tests/e2e && $(PYTHON) -B -m unittest -v test_native_no_python_pipeline.NativeNoPythonPipeline.test_fresh_source_without_python

native-ghc: ## Bootstrap pinned Stable Haskell GHC (long; one heavy job)
	@bash scripts/build_native_ghc.sh

cabal-install-317-recipe: ## Recipe tests for offline cabal-install 3.17.0.1 (no tool build)
	@$(PYTHON) -m unittest tests.provenance.test_cabal_install_317_recipe -v

cabal-install-317-prefetch: ## Fetch hashed cabal 3.17.0.1 bootstrap tarballs (fixed-output)
	nix build .#cabal-317-bootstrap-sources -L --max-jobs 1

cabal-install-317-nix: ## Build offline cabal-install 3.17.0.1 (Goal 0020 gate; one heavy job)
	nix build .#cabal-install-317 -L --max-jobs 1 --cores 4 --offline

cabal-install-317-provenance: ## Verify cabal-install 3.17.0.1 identity/CLI (fail-closed)
	@$(PYTHON) -m unittest tests.provenance.test_cabal_install_317_identity -v
	@$(PYTHON) scripts/verify_cabal_install_317.py

native-ghc-recipe: ## Recipe tests for native GHC using cabal-install-317 (no compiler build)
	@$(PYTHON) -m unittest tests.provenance.test_native_ghc_recipe tests.provenance.test_cabal_7107_hpc tests.provenance.test_hpc_0702_stage1_inject tests.provenance.test_hpc_inject_happy_residual tests.provenance.test_stage1_index_units_inject tests.provenance.test_ci_solver_matrix tests.provenance.test_ghc_boot_git_setup tests.provenance.test_index_not_used tests.provenance.test_rebuild_nondeterminism tests.provenance.test_iface_determinism tests.provenance.test_e1_storedir tests.provenance.test_e2_builddir tests.provenance.test_e3_c_filemap tests.provenance.test_e4_object_determinism tests.provenance.test_e4_host_ghc_wrapper tests.provenance.test_e4_host_ghc_farm tests.provenance.test_e5_threads tests.provenance.test_e5_threads_forensics tests.provenance.test_hi_flags_root_cause tests.provenance.test_cabal_dummy_rsp_argv tests.provenance.test_hi_semantic_diff tests.provenance.test_stage1_fwrite_ifacedynflags tests.provenance.test_stage1_codesign_repair tests.provenance.test_dx1_stage2_fwrite tests.provenance.test_dx2_opt_p_signature tests.provenance.test_dx3_optp_strings tests.provenance.test_optp_out_stable tests.provenance.test_optp_shadow_lifecycle tests.provenance.test_optp_stage2_configure tests.provenance.test_optp_stage2_make_semantic tests.provenance.test_optp_stage2_base_capture_proposal tests.provenance.test_optp_stage2_libffi_c_src_keep_relative_123900Z tests.provenance.test_optp_stage2_out_includes_stable_020000Z tests.provenance.test_optp_stage2_rev42_out_includes_stable_adversarial_review_021500Z tests.provenance.test_optp_stage2_rev42_check_rebuild_preflight_hold_030000Z tests.provenance.test_optp_stage2_rev42_preflight_hold_adversarial_review_031500Z tests.provenance.test_optp_stage2_rev42_first_realization_032000Z tests.provenance.test_optp_stage2_rev42_first_realization_failure_adversarial_review_033500Z tests.provenance.test_review_346_window_reassessment_050000Z tests.provenance.test_optp_stage2_rev43_build_include_characterization_060000Z tests.provenance.test_optp_stage2_rev43_build_include_materialize_060000Z tests.provenance.test_optp_stage2_rev43_build_include_adversarial_review_063000Z tests.provenance.test_optp_stage2_rev48_bootstrap_optp_reuse_063000Z tests.provenance.test_optp_stage2_rev49_host_bootstrap_with_compiler_125500Z tests.provenance.test_paths_out_placeholder_043000Z tests.provenance.test_cabal_placeholder_residual_114500Z tests.provenance.test_iface_hash_only_causal_edge_114800Z tests.provenance.test_opaque_iface_hash_usagefile_out_114900Z tests.provenance.test_opaque_usagefile_out_stabilization_adversarial_132000Z tests.provenance.test_platform_noregs_argv_cpp_i_order_133500Z tests.provenance.test_l1_rts_headers_inject_I_134500Z tests.provenance.test_l1_same_drv_check_residual_151800Z tests.provenance.test_tool_paths_sticky_hi_162000Z tests.provenance.test_t1_check_haddock_hpc_sticky_170000Z tests.provenance.test_optp_stage2_rev49_t1b_check_stage1_macho_residual_223500Z tests.provenance.test_optp_stage2_rev49_t1b_check_stage1_macho_mechanism_230500Z tests.provenance.test_optp_stage2_rev49_t1b_check_stage1_macho_locus_003000Z tests.provenance.test_optp_stage2_rev49_t1b_bootstrap_unique_fix_surface_020000Z tests.provenance.test_optp_stage2_rev49_t1b_bootstrap_c3_serial_jobs_021500Z tests.provenance.test_optp_simple_out_include_materialize_210000Z tests.provenance.test_optp_fs1_source_argv_tdd_015000Z tests.provenance.test_optp_fs1_source_argv_tdd_017000Z tests.provenance.test_optp_fs1_package_env_rebase_sentinel_024000Z tests.provenance.test_optp_fs1_leading_dash_rebase_028000Z tests.provenance.test_optp_stage2_host_link_serial_jobs_073000Z tests.provenance.test_optp_f1_attached_equals_restore_042000Z tests.provenance.test_optp_rts_include_ghcversion_usagefile_039000Z tests.provenance.test_optp_unit_backpack_host_make_exclusion -v

native-ghc-prefetch: ## Fetch hashed Hackage sdists for the offline native GHC recipe (fixed-output)
	nix build .#ghc-hackage-offline-tarballs -L --max-jobs 1

native-ghc-nix: ## Build the offline Nix native GHC oracle (Goal 0020; one heavy job)
	nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline

native-ghc-provenance: ## Verify the native GHC oracle binary bind (Goal 0020; fail-closed)
	@$(PYTHON) -m unittest tests.provenance.test_native_ghc_provenance -v
	@$(PYTHON) scripts/verify_native_ghc_provenance.py

oracle-smoke: ## Compile and run the native GHC oracle smoke corpus
	@$(PYTHON) scripts/run_oracle_smoke.py

oracle-0001: ## Compile Goal 0001 native oracle programs (fails closed if expected is absent)
	@$(PYTHON) scripts/run_oracle_0001.py

doctor: ## Report required host commands for bootstrapping
	@$(PYTHON) scripts/doctor.py

resources: ## Show conservative resource guidance and current filesystem usage
	@$(PYTHON) scripts/resources.py

review-status: ## ADR 0014 review clocks (per-module 50 / tree 200 / events; honor parallel-review waiver)
	@$(PYTHON) scripts/review_status.py

manifest-fresh-check: ## Fail if content commits landed after the last MANIFEST.json refresh (ADR 0014 §6)
	@$(PYTHON) scripts/check_manifest_fresh.py

goal-list: ## List goals and dependency states
	@$(PYTHON) scripts/next_goal.py --list

goal-next: ## Print the next dependency-satisfied goal
	@$(PYTHON) scripts/next_goal.py

hashes: ## Regenerate MANIFEST.json and SHA256SUMS
	@$(PYTHON) scripts/update_hashes.py

protect-gcroots: ## List auto-root targets under .cache (IN-1)
	@$(PYTHON) scripts/cache_gcroots.py protect

clean: ## Remove disposable .cache entries; never destroy Nix GC roots (IN-1)
	@$(PYTHON) scripts/cache_gcroots.py protect
	@$(PYTHON) scripts/cache_gcroots.py clean

regsuite-list: ## List Goal 0024 regression-suite cases (validates manifests)
	@$(PYTHON) tests/primops/reg_suite.py --list

regsuite-narrow: ## Goal 0024 regression suite, narrow legs only (heavy SKIP; OUTROOT=dir)
	@$(PYTHON) tests/primops/reg_suite.py --outroot $${OUTROOT:-/tmp/regsuite-own}

regsuite-family: ## Goal 0024 regression suite for one family: make regsuite-family FAMILY=word
	@$(PYTHON) tests/primops/reg_suite.py --family $(FAMILY) --outroot $${OUTROOT:-/tmp/regsuite-own}

regsuite-case: ## Goal 0024 regression suite for one case: make regsuite-case CASE=word-carry
	@$(PYTHON) tests/primops/reg_suite.py --case $(CASE) --outroot $${OUTROOT:-/tmp/regsuite-own}

regsuite-heavy: ## Goal 0024 regression suite incl. heavy captures (ONE heavy job globally; slot grant required)
	@$(PYTHON) tests/primops/reg_suite.py --permit-heavy --outroot $${OUTROOT:-/tmp/regsuite-batch}

.PHONY: native-int-primitive-case-check-build native-int-primitive-case-route-check-build
.NOTPARALLEL: native-int-primitive-case-check-build native-int-primitive-case-route-check-build
native-int-primitive-case-check-build: ## Strict unary Int primitive-case source/branch-model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intprimitivecasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intprimitivecase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-primitive-case-check \
	  native-hs/plan-int-primitive-case/IntPrimitiveCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-primitive-case-check"

native-int-primitive-case-route-check-build: ## Strict primitive Int-case and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intprimitivecaseroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intprimitivecaseroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-primitive-case-route-check \
	  native-hs/plan-int-primitive-case/IntPrimitiveCaseRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-primitive-case-route-check"

.PHONY: native-word-primitive-case-check-build native-word-primitive-case-route-check-build
.NOTPARALLEL: native-word-primitive-case-check-build native-word-primitive-case-route-check-build
native-word-primitive-case-check-build: ## Strict unary Word primitive-case source/branch-model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordprimitivecasecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordprimitivecase-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-primitive-case-check \
	  native-hs/plan-word-primitive-case/WordPrimitiveCaseCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-primitive-case-check"

native-word-primitive-case-route-check-build: ## Strict primitive Word-case and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordprimitivecaseroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordprimitivecaseroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-primitive-case-route-check \
	  native-hs/plan-word-primitive-case/WordPrimitiveCaseRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-primitive-case-route-check"

.PHONY: native-int-join-check-build native-int-join-route-check-build
.NOTPARALLEL: native-int-join-check-build native-int-join-route-check-build
native-int-join-check-build: ## Strict captured Int local-join source/model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intjoincheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intjoin-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-join-check \
	  native-hs/plan-int-join/IntJoinCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-join-check"

native-int-join-route-check-build: ## Strict captured Int-join and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/intjoinroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/intjoinroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int-join-route-check \
	  native-hs/plan-int-join/IntJoinRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int-join-route-check"

.PHONY: native-int-join-pipeline-check
native-int-join-pipeline-check: ## Run the original captured Int-join Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-int-join-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_int_join_pipeline.py NativeIntJoinPipeline.test_join -v

.PHONY: native-word-bit-reverse-wide-pipeline-check
native-word-bit-reverse-wide-pipeline-check: ## Run the original wide Word bit-reverse Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-bit-reverse-wide-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_bit_reverse_wide_pipeline.py NativeWordBitReverseWidePipeline.test_Word32 NativeWordBitReverseWidePipeline.test_Word64 -v

.PHONY: native-word-bit-reverse-native-pipeline-check
native-word-bit-reverse-native-pipeline-check: ## Run the original generic-Word bit-reverse Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-bit-reverse-native-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_bit_reverse_native_pipeline.py NativeWordBitReverseNativePipeline.test_Word -v

.PHONY: native-sized-bitnegate-pipeline-check
native-sized-bitnegate-pipeline-check: ## Run the original sized bit first-runnable Haskell/native/copied-JAR regression (and-word8, negate-int8) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-sized-bitnegate-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_sized_bitnegate_pipeline.py NativeSizedBitnegatePipeline.test_and_word8_fresh_pipeline NativeSizedBitnegatePipeline.test_negate_int8_fresh_pipeline -v

.PHONY: native-boot-validator-java-readonly-pipeline-check
native-boot-validator-java-readonly-pipeline-check: ## Run the bounded real-ValidatorCli read-only boundary check (version, VALID, malformed refusal under the fixed deny-write policy) inside an admitted controller with owner-bound Java/classpath
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_BOOT_VALIDATOR_JAVA:-}" && test -n "$${GHC_JVM_BOOT_VALIDATOR_JAVA_SHA256:-}" && test -n "$${GHC_JVM_BOOT_VALIDATOR_CLASSPATH_JSON:-}" || \
	  { echo "native-boot-validator-java-readonly-pipeline-check: requires the admitted controller plus owner-bound pinned Java, Java SHA-256 and compiler/rts/validator classpath JSON" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_boot_validator_java_readonly_pipeline.py BootValidatorJavaReadOnlyPipeline.test_actual_validator_cli_readonly -v

.PHONY: native-char-predicate-pipeline-check
native-char-predicate-pipeline-check: ## Run the original Char# predicate Haskell/native/copied-JAR regression (lt, eq first-runnable selectors) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-char-predicate-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_char_predicate_pipeline.py NativeCharPredicatePipeline.test_lt NativeCharPredicatePipeline.test_eq -v

.PHONY: native-char-ord-pipeline-check
native-char-ord-pipeline-check: ## Run the original Char# ord Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-char-ord-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_char_ord_pipeline.py NativeCharOrdPipeline.test_ord -v

.PHONY: native-char-chr-pipeline-check
native-char-chr-pipeline-check: ## Run the original Char# chr Haskell/native/copied-JAR regression (test_chr first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-char-chr-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_char_chr_pipeline.py NativeCharChrPipeline.test_chr -v

.PHONY: native-float-add-literal-pipeline-check
native-float-add-literal-pipeline-check: ## Run the Float# plus-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-float-add-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_float_add_literal_pipeline.py NativeFloatAddLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-double-add-literal-pipeline-check
native-double-add-literal-pipeline-check: ## Run the Double# plus-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-double-add-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_double_add_literal_pipeline.py NativeDoubleAddLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-float-mul-literal-pipeline-check
native-float-mul-literal-pipeline-check: ## Run the Float# times-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-float-mul-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_float_mul_literal_pipeline.py NativeFloatMulLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-double-mul-literal-pipeline-check
native-double-mul-literal-pipeline-check: ## Run the Double# star-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-double-mul-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_double_mul_literal_pipeline.py NativeDoubleMulLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-float-div-literal-pipeline-check
native-float-div-literal-pipeline-check: ## Run the Float# divide-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-float-div-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_float_div_literal_pipeline.py NativeFloatDivLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-double-div-literal-pipeline-check
native-double-div-literal-pipeline-check: ## Run the Double# divide-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-double-div-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_double_div_literal_pipeline.py NativeDoubleDivLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-float-sub-literal-pipeline-check
native-float-sub-literal-pipeline-check: ## Run the Float# subtract-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-float-sub-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_float_sub_literal_pipeline.py NativeFloatSubLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-double-sub-literal-pipeline-check
native-double-sub-literal-pipeline-check: ## Run the Double# subtract-literal Haskell/native/copied-JAR regression (test_native_first_two_literal_workers first-runnable selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-double-sub-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_double_sub_literal_pipeline.py NativeDoubleSubLiteralPipeline.test_native_first_two_literal_workers -v

.PHONY: native-async-stm-thunk-pipeline-check
native-async-stm-thunk-pipeline-check: ## Run the async STM thunk Haskell/native/copied-JAR regression (test_async_stm_atomically_thunk selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-async-stm-thunk-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_async_stm_thunk_pipeline.py NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk -v

.PHONY: native-stm-or-else-parent-write-pipeline-check
native-stm-or-else-parent-write-pipeline-check: ## Run the STM orElse parent-write Haskell/native/copied-JAR regression (test_parent_write selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-stm-or-else-parent-write-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_stm_or_else_parent_write_pipeline.py NativeStmOrElseParentWritePipeline.test_parent_write -v

.PHONY: native-ap-stack-mask-pipeline-check
native-ap-stack-mask-pipeline-check: ## Run the AP_STACK mask Haskell/native/copied-JAR regression (test_mask_resume selector) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-ap-stack-mask-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_ap_stack_mask_pipeline.py NativeApStackMaskPipeline.test_mask_resume -v

.PHONY: native-word-quot-rem-pipeline-check
native-word-quot-rem-pipeline-check: ## Run the Word unsigned quot/rem Haskell/native/copied-JAR regression (test_WordQuot/test_WordRem selectors) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-quot-rem-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_quot_rem_pipeline.py NativeWordQuotRemPipeline.test_WordQuot NativeWordQuotRemPipeline.test_WordRem -v

.PHONY: native-word-quot-rem-compiler-check
native-word-quot-rem-compiler-check: ## Focused PlanWordQuotRemCheck run against prebuilt compiler/test artifacts (no rebuild here; one assembled compiler-test build elsewhere, then focused runs; compiler-test itself only runs CompilerAbiCheck)
	@timeout -k 5 60 java -Xmx256m -XX:ActiveProcessorCount=4 -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" ghcjvm.compiler.PlanWordQuotRemCheck < /dev/null

.PHONY: native-word-quot-rem-evidence-check
native-word-quot-rem-evidence-check: ## Pure fixture/oracle/shape controls only (WordQuotRemEvidenceChecks class; same existing Python, no new harness/build, no compiler, no child, no lease)
	@timeout -k 5 120 $(PYTHON) -B -u tests/e2e/test_native_word_quot_rem_pipeline.py WordQuotRemEvidenceChecks -v < /dev/null

.PHONY: native-sized-word-arithmetic-literal-pipeline-check
native-sized-word-arithmetic-literal-pipeline-check: ## Run the original sized Word8 arithmetic-literal Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-sized-word-arithmetic-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_sized_word_arithmetic_literal_pipeline.py NativeSizedWordArithmeticLiteralPipeline.test_plus_word8_literal -v

.PHONY: native-char-predicate-literal-pipeline-check
native-char-predicate-literal-pipeline-check: ## Run the original Char# predicate-literal Haskell/native/copied-JAR regression (eq, lt first-runnable selectors) inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-char-predicate-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_char_predicate_literal_pipeline.py NativeCharPredicateLiteralPipeline.test_eq NativeCharPredicateLiteralPipeline.test_lt -v

.PHONY: native-sized-int-arithmetic-literal-pipeline-check
native-sized-int-arithmetic-literal-pipeline-check: ## Run the original sized Int8 arithmetic-literal Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-sized-int-arithmetic-literal-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_sized_int_arithmetic_literal_pipeline.py NativeSizedIntArithmeticLiteralPipeline.test_plus_int8_literal -v

.PHONY: native-fp-multiply-pipeline-check
native-fp-multiply-pipeline-check: ## Run the original Float/Double multiply Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-fp-multiply-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_fp_multiply_pipeline.py NativeFpMultiplyPipeline.test_Float NativeFpMultiplyPipeline.test_Double -v

.PHONY: native-fp-divide-pipeline-check
native-fp-divide-pipeline-check: ## Run the original Float/Double divide Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-fp-divide-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_fp_divide_pipeline.py NativeFpDividePipeline.test_Float NativeFpDividePipeline.test_Double -v

.PHONY: native-fp-convert-pipeline-check
native-fp-convert-pipeline-check: ## Run the original Float<->Double conversion Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-fp-convert-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_fp_convert_pipeline.py NativeFpConvertPipeline.test_FloatToDouble NativeFpConvertPipeline.test_DoubleToFloat -v

.PHONY: native-fp-sqrt-pipeline-check
native-fp-sqrt-pipeline-check: ## Run the original Float/Double sqrt Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-fp-sqrt-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_fp_sqrt_pipeline.py NativeFpSqrtPipeline.test_Double NativeFpSqrtPipeline.test_Float -v

.PHONY: native-word-clz16-pipeline-check
native-word-clz16-pipeline-check: ## Run the original Word16 clz Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-clz16-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_clz16_pipeline.py NativeWordClz16Pipeline.test_Word16 -v

.PHONY: native-word-clz32-pipeline-check
native-word-clz32-pipeline-check: ## Run the original Word32 clz Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-clz32-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_clz32_pipeline.py NativeWordClz32Pipeline.test_Word32 -v

.PHONY: native-word-clz64-pipeline-check
native-word-clz64-pipeline-check: ## Run the original Word64 clz Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-clz64-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_clz64_pipeline.py NativeWordClz64Pipeline.test_Word64 -v

.PHONY: native-word-join-check-build native-word-join-route-check-build
.NOTPARALLEL: native-word-join-check-build native-word-join-route-check-build
native-word-join-check-build: ## Strict captured Word local-join source/model/refusal checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordjoincheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordjoin-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-word-join -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-join-check \
	  native-hs/plan-word-join/WordJoinCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-join-check"

native-word-join-route-check-build: ## Strict captured Word-join and existing-lane classifier controls
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/wordjoinroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/wordjoinroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \ \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word-join-route-check \
	  native-hs/plan-word-join/WordJoinRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word-join-route-check"

.PHONY: native-word-join-pipeline-check
native-word-join-pipeline-check: ## Run the original captured Word-join Haskell/native/copied-JAR regression inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" || \
	  { echo "native-word-join-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox and existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_word_join_pipeline.py NativeWordJoinPipeline.test_join -v

.PHONY: native-metadata-prune-transport-check-build native-metadata-prune-transport-cli-build
.NOTPARALLEL: native-metadata-prune-transport-check-build native-metadata-prune-transport-cli-build
# Qualified native planner profile: the streaming projection and installed
# fresh/changed-source regressions pass at -O1 with the unchanged 384 MiB heap.
# Overrides are helper-only; use a separate BUILD_ROOT for comparison builds.
NATIVE_METADATA_PRUNE_GHC_FLAGS ?= -O1
native-metadata-prune-transport-check-build: ## Strict metadata-prune-transport focused checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunetransportcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunetransport-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make $(NATIVE_METADATA_PRUNE_GHC_FLAGS) -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -inative-hs/metadata-prune-transport -inative-hs/metadata-reachability -inative-hs/link-metadata -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-transport-check \
	  -main-is Main \
	  native-hs/metadata-prune-transport/MetadataPruneTransportCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-transport-check"

# Reuse-only prune-transport check build. MetadataPruneTransportCheck
# is module Main; its project closure beyond the check itself is
# exactly the 10 prune-delta modules plus BoundedInput from the sealed
# v24 check objects (statically verified from the check's import list:
# BoundedInput, LinkMetadata and the seven MetadataPrune* modules).
# Compiles the check plus one ordinary-module recompile of the prune
# entry with ghc -c against the caller-bound READONLY reuse .hi plus
# the caller-bound prune-delta .hi (same PINNED_GHC flags/packages as
# native-metadata-prune-transport-check-build; -i reset plus reuse,
# delta and owned dirs; no --make, no rebuild of sealed objects). The
# check imports outputAbsent/publishStagedNoReplace from the entry
# module, but the v29 entry object was compiled as the program entry
# (-main-is MetadataPruneMain); linking it beside the check's own Main
# would duplicate the program entry. So the entry source is compiled
# once more here as an ordinary module (-main-is Main, which matches
# only the check) into the owned objdir; the v29 objects and binary
# are untouched and NOT rebuilt. The link then takes the new check .o
# with the recompiled ordinary entry .o, the 9 other delta .o and the
# bound BoundedInput.o (no glob, no old Main anywhere). Owned
# obj/dumps/binary only; both caller-bound dirs are never written.
.PHONY: native-prune-transport-check-reuse-build
.NOTPARALLEL: native-prune-transport-check-reuse-build
native-prune-transport-check-reuse-build: ## Strict prune-transport check build reusing sealed objects (ghc -c the check plus an ordinary-module recompile of the prune entry against caller-bound READONLY reuse .hi + prune-delta .hi, then explicit link of the new check .o + recompiled entry .o + 9 delta .o + bound BoundedInput.o; caller supplies JAR_REUSE_OBJDIR and PRUNE_REUSE_OBJDIR)
	@set -eu; \
	: "$${JAR_REUSE_OBJDIR:?caller must supply JAR_REUSE_OBJDIR}"; \
	: "$${PRUNE_REUSE_OBJDIR:?caller must supply PRUNE_REUSE_OBJDIR}"; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunecheckreuse-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunecheckreuse-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$PRUNE_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-check-reuse \
	  -main-is Main \
	  native-hs/metadata-prune-transport/MetadataPruneMain.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/MetadataPruneMain.hi"; \
	timeout -k 60 600 "$(PINNED_GHC)" -c -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -i -i"$$JAR_REUSE_OBJDIR" -i"$$PRUNE_REUSE_OBJDIR" -i"$$OUTDIR" \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix native-prune-check-reuse \
	  -main-is Main \
	  native-hs/metadata-prune-transport/MetadataPruneTransportCheck.hs \
	  -odir "$$OUTDIR" -ohi "$$OUTDIR/Main.hi"; \
	test -r "$$OUTDIR/Main.o"; \
	test -r "$$OUTDIR/MetadataPruneMain.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/LinkMetadata.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataReachability.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPrunePlan.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPruneCompact.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPruneEnvelope.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPruneMemDiag.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPruneMemDiagPhaseAlloc.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPruneTransport.o"; \
	test -r "$$PRUNE_REUSE_OBJDIR/MetadataPruneTiming.o"; \
	test -r "$$JAR_REUSE_OBJDIR/BoundedInput.o"; \
	timeout -k 60 600 "$(PINNED_GHC)" -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -main-is Main \
	  "$$OUTDIR/Main.o" "$$OUTDIR/MetadataPruneMain.o" "$$PRUNE_REUSE_OBJDIR/LinkMetadata.o" "$$PRUNE_REUSE_OBJDIR/MetadataReachability.o" "$$PRUNE_REUSE_OBJDIR/MetadataPrunePlan.o" "$$PRUNE_REUSE_OBJDIR/MetadataPruneCompact.o" "$$PRUNE_REUSE_OBJDIR/MetadataPruneEnvelope.o" "$$PRUNE_REUSE_OBJDIR/MetadataPruneMemDiag.o" "$$PRUNE_REUSE_OBJDIR/MetadataPruneMemDiagPhaseAlloc.o" "$$PRUNE_REUSE_OBJDIR/MetadataPruneTransport.o" "$$PRUNE_REUSE_OBJDIR/MetadataPruneTiming.o" "$$JAR_REUSE_OBJDIR/BoundedInput.o" \
	  -o "$(BUILD_ROOT)/native-cli/bin/prune-transport-check"

.PHONY: native-prune-transport-check-reuse-run
native-prune-transport-check-reuse-run: ## Run the reuse-built prune-transport checks (self-contained; optional full-input mirror stays unset; stdin closed)
	@timeout -k 10 300 "$(BUILD_ROOT)/native-cli/bin/prune-transport-check" </dev/null

.PHONY: native-metadata-prune-compact-check-build
.NOTPARALLEL: native-metadata-prune-compact-check-build
native-metadata-prune-compact-check-build: ## Strict metadata-prune compact-core focused checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunecompactcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunecompact-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -inative-hs/metadata-prune-transport -inative-hs/metadata-reachability -inative-hs/link-metadata -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-compact-check \
	  -main-is Main \
	  native-hs/metadata-prune-transport/MetadataPruneCompactCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-compact-check"

.PHONY: native-metadata-prune-memdiag-check-build
.NOTPARALLEL: native-metadata-prune-memdiag-check-build
native-metadata-prune-memdiag-check-build: ## Strict metadata-prune memory-diagnostic accounting checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunememdiagcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunememdiag-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/metadata-prune-transport \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-memdiag-check \
	  -main-is Main \
	  native-hs/metadata-prune-transport/MetadataPruneMemDiagCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-memdiag-check"

.PHONY: native-metadata-prune-timing-check-build
.NOTPARALLEL: native-metadata-prune-timing-check-build
native-metadata-prune-timing-check-build: ## Strict metadata-prune timing focused checks (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunetransporttimingcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunetransporttiming-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -inative-hs/metadata-prune-transport \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-transport-timing-check \
	  -main-is MetadataPruneTimingCheck \
	  native-hs/metadata-prune-transport/MetadataPruneTimingCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-transport-timing-check"

native-metadata-prune-transport-cli-build: ## Strict metadata-prune-transport helper CLI (no fixture or JVM execution)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunetransportcli-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunetransportcli-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make $(NATIVE_METADATA_PRUNE_GHC_FLAGS) -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package text -package containers -package directory -package filepath -package unix \
	  -inative-hs/metadata-prune-transport -inative-hs/metadata-reachability -inative-hs/link-metadata -inative-hs/jstg-input \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-transport-cli \
	  -main-is MetadataPruneMain \
	  native-hs/metadata-prune-transport/MetadataPruneMain.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-transport-cli"

.PHONY: native-metadata-prune-transport-pipeline-check
native-metadata-prune-transport-pipeline-check: ## Run the stage-only metadata-prune-transport round-trip and refusal regressions inside an admitted controller
	@set -eu; \
	  test "$${GHC_JVM_NATIVE_PLAN_LEASED:-}" = 1 && \
	  test -n "$${GHC_JVM_DEMO_CMD:-}" && test -n "$${GHC_JVM_TEST_COMPILER_PROFILE:-}" && \
	  test -n "$${GHC_JVM_METADATA_PRUNE_HELPER:-}" && test -n "$${GHC_JVM_METADATA_PRUNE_CLASSPATH:-}" || \
	  { echo "native-metadata-prune-transport-pipeline-check: requires the installed candidate command, caller-bound compiler sandbox, native helper binary and helper classpath inside an existing admitted one-heavy controller" >&2; exit 2; }
	@timeout -k 10 390 $(PYTHON) -B -u tests/e2e/test_native_metadata_prune_transport.py NativeMetadataPruneTransport.test_round_trip NativeMetadataPruneTransport.test_refusals -v

.PHONY: native-boot-canonical-json-check-build
.NOTPARALLEL: native-boot-canonical-json-check-build
native-boot-canonical-json-check-build: ## Build bounded boot canonical JSON controls (strict single-job build; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootcanonicaljsoncheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootcanonicaljsoncheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package directory -package filepath -package text \
	  -inative-hs/boot-validation -inative-hs/jstg-input -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-canonical-json-check \
	  native-hs/boot-canonical-json/BootCanonicalJsonCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-canonical-json-check"

.PHONY: native-boot-canonical-json-probe-build
.NOTPARALLEL: native-boot-canonical-json-probe-build
native-boot-canonical-json-probe-build: ## Build bounded boot canonical JSON syntax probe with default-off phase timers (strict single-job build; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootcanonicaljsonprobe-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootcanonicaljsonprobe-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package directory -package filepath -package text \
	  -inative-hs/boot-validation -inative-hs/jstg-input -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-canonical-json-probe \
	  native-hs/boot-canonical-json/BootCanonicalJsonProbe.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-canonical-json-probe"

.PHONY: native-boot-full-validation-check-build
.NOTPARALLEL: native-boot-full-validation-check-build
native-boot-full-validation-check-build: ## Build boot-only canonical and shared semantic-barrier regression controls (strict single-job build; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/bootfullvalidationcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/bootfullvalidationcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package directory -package filepath -package text \
	  -inative-hs/boot-validation -inative-hs/jstg-input -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/jstg-reader \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix boot-full-validation-check \
	  native-hs/boot-canonical-json/BootFullValidationCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/boot-full-validation-check"

.PHONY: native-int64-quot-rem-check-build
.NOTPARALLEL: native-int64-quot-rem-check-build
native-int64-quot-rem-check-build: ## Build Int64QuotRem projector/model controls (strict single job; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/int64quotremcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/int64quotremcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word-quot-rem -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix int64-quot-rem-check \
	  native-hs/plan-int64-quot-rem/Int64QuotRemCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/int64-quot-rem-check"

.PHONY: native-word64-quot-rem-check-build
.NOTPARALLEL: native-word64-quot-rem-check-build
native-word64-quot-rem-check-build: ## Build Word64QuotRem projector/model controls (strict single job; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/word64quotremcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/word64quotremcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word-quot-rem -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix word64-quot-rem-check \
	  native-hs/plan-word64-quot-rem/Word64QuotRemCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/word64-quot-rem-check"

.PHONY: native-sized-int-quot-rem-check-build
.NOTPARALLEL: native-sized-int-quot-rem-check-build
native-sized-int-quot-rem-check-build: ## Build SizedIntQuotRem projector/model controls (strict single job; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedintquotremcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedintquotremcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word-quot-rem -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-int-quot-rem-check \
	  native-hs/plan-sized-int-quot-rem/SizedIntQuotRemCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-int-quot-rem-check"

.PHONY: native-sized-word-quot-rem-check-build
.NOTPARALLEL: native-sized-word-quot-rem-check-build
native-sized-word-quot-rem-check-build: ## Build SizedWordQuotRem projector/model controls (strict single job; execution requires resource admission)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/sizedwordquotremcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/sizedwordquotremcheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word-quot-rem -inative-hs/plan-model \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix sized-word-quot-rem-check \
	  native-hs/plan-sized-word-quot-rem/SizedWordQuotRemCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/sized-word-quot-rem-check"

.PHONY: native-quot-rem-families-route-check-build
.NOTPARALLEL: native-quot-rem-families-route-check-build
native-quot-rem-families-route-check-build: ## Build typed quotient/remainder family dispatch regressions (512 declared controls; execution UNRUN)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/quotremfamiliesroutecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/quotremfamiliesroutecheck-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-model -inative-hs/plan-equality -inative-hs/plan-int-arithmetic -inative-hs/plan-int-predicate -inative-hs/plan-int-chain -inative-hs/plan-int-chain-three -inative-hs/plan-int-ordercase -inative-hs/plan-int-negate -inative-hs/plan-word -inative-hs/plan-word-complement -inative-hs/plan-word-literal -inative-hs/plan-word-cast -inative-hs/plan-word-bit -inative-hs/plan-word-bit-literal -inative-hs/plan-int-bit -inative-hs/plan-int-bit-literal -inative-hs/plan-int64-to-int -inative-hs/plan-int-shift-literal -inative-hs/plan-word-shift-literal -inative-hs/plan-word-equality -inative-hs/plan-word-order -inative-hs/plan-int-arithmetic-literal -inative-hs/plan-int-complement -inative-hs/plan-int-predicate-literal -inative-hs/plan-word-predicate-literal -inative-hs/plan-int-to-int64 -inative-hs/plan-word64-cast -inative-hs/plan-word-chain -inative-hs/plan-int64-arithmetic -inative-hs/plan-word64-arithmetic -inative-hs/plan-word-ordercase -inative-hs/plan-word64-bit -inative-hs/plan-int64-predicate -inative-hs/plan-word64-predicate -inative-hs/plan-int64-negate -inative-hs/plan-word64-not -inative-hs/plan-word8-arithmetic -inative-hs/plan-int16-32-arithmetic -inative-hs/plan-word16-32-arithmetic -inative-hs/plan-float-add -inative-hs/plan-double-add -inative-hs/plan-fp-compare -inative-hs/plan-fp-compare-emit -inative-hs/plan-fp-compare-case -inative-hs/plan-fp-negate -inative-hs/plan-fp-bitcast -inative-hs/plan-fp-abs -inative-hs/plan-fp-subtract -inative-hs/plan-fp-multiply -inative-hs/plan-fp-divide -inative-hs/plan-fp-convert -inative-hs/plan-fp-sqrt -inative-hs/plan-word-byte-swap -inative-hs/plan-word-bit-reverse -inative-hs/plan-word-pop-count -inative-hs/plan-word-ctz -inative-hs/plan-word-clz8 -inative-hs/plan-word-clz16 -inative-hs/plan-word-clz32 -inative-hs/plan-word-clz64 -inative-hs/plan-word-clz -inative-hs/plan-word-bit-reverse-wide -inative-hs/plan-word-bit-reverse-native -inative-hs/plan-sized-word-arithmetic-literal -inative-hs/plan-char-predicate-literal -inative-hs/plan-sized-int-arithmetic-literal -inative-hs/plan-char-predicate -inative-hs/plan-char-ord -inative-hs/plan-char-chr -inative-hs/plan-float-add-literal -inative-hs/plan-double-add-literal -inative-hs/plan-float-mul-literal -inative-hs/plan-double-mul-literal -inative-hs/plan-float-div-literal -inative-hs/plan-double-div-literal -inative-hs/plan-float-sub-literal -inative-hs/plan-double-sub-literal -inative-hs/plan-word-quot-rem -inative-hs/plan-int-quot-rem -inative-hs/plan-int64-quot-rem -inative-hs/plan-word64-quot-rem -inative-hs/plan-sized-int-quot-rem -inative-hs/plan-sized-word-quot-rem -inative-hs/plan-word8-predicate -inative-hs/plan-int8-predicate -inative-hs/plan-word16-32-predicate -inative-hs/plan-int16-32-predicate -inative-hs/plan-int8-arithmetic -inative-hs/plan-int-case-tree -inative-hs/plan-int-primitive-case -inative-hs/plan-word-primitive-case -inative-hs/plan-int-join -inative-hs/plan-word-join -inative-hs/plan-int64-case-tree -inative-hs/plan-word64-case-tree -inative-hs/plan-sized-int-case-tree -inative-hs/plan-int-bit-case-tree -inative-hs/plan-word-bit-case-tree -inative-hs/plan-word64-bit-case-tree -inative-hs/plan-sized-word-case-tree -inative-hs/plan-sized-word-bit-case-tree -inative-hs/plan-int64-arithmetic-literal -inative-hs/plan-int64-chain -inative-hs/plan-int64-equalitycase -inative-hs/plan-int64-predicate-literal -inative-hs/plan-int64-shift -inative-hs/plan-int64-shift-literal -inative-hs/plan-word64-arithmetic-literal -inative-hs/plan-word64-bit-literal -inative-hs/plan-word64-equalitycase -inative-hs/plan-word64-predicate-literal -inative-hs/plan-word64-shift -inative-hs/plan-word64-shift-literal -inative-hs/plan-int64-word64-cast -inative-hs/plan-int64-ordercase -inative-hs/plan-word64-ordercase -inative-hs/plan-sized-word-cast -inative-hs/plan-sized-int-cast -inative-hs/plan-sized-int-negate -inative-hs/plan-sized-word-bit -inative-hs/plan-int-narrow -inative-hs/plan-word-narrow -inative-hs/plan-int-tail-call -inative-hs/plan-word-case-tree -inative-hs/plan-sized-word-complement -inative-hs/plan-sized-word-shift -inative-hs/plan-sized-int-shift -inative-hs/plan-int-shift -inative-hs/plan-word-shift \
	  -inative-hs/jstg-reader -inative-hs/jstg-ast -inative-hs/jstg-lowerer -inative-hs/worker-encoder \
	  -inative-hs/plan-int-nontail-frame -inative-hs/plan-int-nontail-call \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix quot-rem-families-route-check \
	  native-hs/plan-int64-quot-rem/QuotRemFamiliesRouteCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/quot-rem-families-route-check"

.PHONY: native-prune-stage-native-check-build
.NOTPARALLEL: native-prune-stage-native-check-build
native-prune-stage-native-check-build: ## Build native-planner stage ordering, evidence and refusal regressions (strict single job; run under an admitted controller with explicit supervisor/runtime bindings)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/prunestagenativecheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/prunestagenative-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package directory -package filepath -package unix -package bytestring -package text \
	  -inative-hs/prune-stage -inative-hs/proc-adapter -inative-hs/installed-resources -inative-hs/native-driver -inative-hs/frontend-exec-binding -inative-hs/boot-validator-cli -inative-hs/boot-validator-sandbox \
	  -inative-hs/jstg-input -inative-hs/jstg-reader -inative-hs/jstg-validate -inative-hs/boot-canonical-json -inative-hs/native-pipeline \
	  -inative-hs/boot-phase-timing \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix prune-stage-native-check \
	  native-hs/prune-stage/NativePruneStageCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/prune-stage-native-check"

.PHONY: native-bytearray-lifecycle-lower-check-build
.NOTPARALLEL: native-bytearray-lifecycle-lower-check-build
native-bytearray-lifecycle-lower-check-build: ## Build and run the native ByteArray lifecycle lowering checks (qualified PINNED_GHC with lane closure; +RTS -M384m; wall backstops; one focused lease)
	@mkdir -p "$(BUILD_ROOT)/native-cli/lifecycle-lowercheck-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-bytearray-lifecycle -inative-hs/plan-model -inative-hs/link-metadata \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-validate $(PLAN_ROUTE_LANE_INCLUDES) \
	  -main-is Main native-hs/plan-bytearray-lifecycle/ByteArrayLifecycleLowerCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/lifecycle-lowercheck-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/bytearray-lifecycle-lower-check"; \
	timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/bytearray-lifecycle-lower-check" +RTS -M384m -RTS

.PHONY: native-closed-literal-caf-check
.NOTPARALLEL: native-closed-literal-caf-check
native-closed-literal-caf-check: ## Build and run the source-derived literal-CAF checks (qualified PINNED_GHC with lane closure; +RTS -M384m; wall backstops; one focused lease)
	@mkdir -p "$(BUILD_ROOT)/native-cli/literal-caf-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package containers -package directory -package filepath -package process -package unix -package bytestring -package text \
	  -inative-hs/plan-bytearray-lifecycle -inative-hs/plan-model -inative-hs/link-metadata \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-validate $(PLAN_ROUTE_LANE_INCLUDES) \
	  -main-is Main native-hs/plan-model/ModuleClosedLiteralCafPlanCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/literal-caf-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/closed-literal-caf-check"; \
	timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/closed-literal-caf-check" +RTS -M384m -RTS

.PHONY: check-cil-writer check-artifact-abi
.NOTPARALLEL: check-cil-writer check-artifact-abi
check-cil-writer: ## Build and run the pure-Haskell CLR PE32+/CIL writer, GhcClr.Rts, JSTG lowerer, verifier, and oracle suite (11 suites + 11 kernels + boot-probe)
	@mkdir -p "$(BUILD_ROOT)/native-cli/cil-writer-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/cil-writer -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/cil-writer/CilDllWriterCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/cil-writer-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/cil-writer-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/cil-writer-check" +RTS -M512m -RTS

check-artifact-abi: ## Build and run the layered ArtifactABI stamp & cross-compiler-rebuild reuse suite (2,368 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/artifact-abi-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/artifact-abi -inative-hs/jstg-cas -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/artifact-abi/ArtifactAbiCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/artifact-abi-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/artifact-abi-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/artifact-abi-check" +RTS -M512m -RTS

.PHONY: check-direct-image-writer check-clr-driver check-mstg-ir check-resumable-irs check-llvm-proto check-decl-scc-frontend check-clr-aot check-flag-sprawl check-arm32-ncg check-got-info-table check-llvm-phase-b-build check-mstg-backend-bridge check-mstg-phase0-cutover check-mstg-canonical-rts
.NOTPARALLEL: check-direct-image-writer check-clr-driver check-mstg-ir check-resumable-irs check-llvm-proto check-decl-scc-frontend check-clr-aot check-flag-sprawl check-arm32-ncg check-got-info-table check-llvm-phase-b-build check-mstg-backend-bridge check-mstg-phase0-cutover check-mstg-canonical-rts
check-direct-image-writer: ## Build and run the pure-Haskell Direct Native Mach-O/ELF/PE-COFF Image Writer + Post-TNTC GOT check suite (569 checks + 9 live empty-env Mach-O/dlopen programs)
	@mkdir -p "$(BUILD_ROOT)/native-cli/direct-image-writer-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package process -package unix \
	  -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/jstg-cas \
	  -main-is Main native-hs/image-writer/DirectImageWriterCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/direct-image-writer-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/direct-image-writer-check"; \
	timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/direct-image-writer-check" +RTS -M384m -RTS

check-clr-driver: ## Build and run the pure-Haskell CLR Phase 3 unified driver, SuppressGCTransition FFI, Cabal clr-sources, and daemon suite (167 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/clr-driver-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package unix \
	  -inative-hs/clr-driver \
	  -main-is Main native-hs/clr-driver/ClrDriverAndFfiCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/clr-driver-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/clr-driver-check"; \
	timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/clr-driver-check" +RTS -M384m -RTS

check-mstg-ir: ## Build and run the MSTG 3.0 closed IR, binary/text codec, MstgLint, 10-pass Mstg2Mstg optimizer, and mstg-opt pipe suite (42/42 groups + 186 boot modules)
	@mkdir -p "$(BUILD_ROOT)/native-cli/mstg-pipe-obj" "$(BUILD_ROOT)/native-cli/mstg-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/mstg-ir/MstgPipeMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-pipe-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-opt"; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/mstg-ir/MstgCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-check"; \
	timeout -k 5 120 "$(BUILD_ROOT)/native-cli/bin/mstg-check" --mstg-opt "$(BUILD_ROOT)/native-cli/bin/mstg-opt" +RTS -M512m -RTS

check-resumable-irs: ## Build and run the Resumable Round-Trippable IRs (Core/STG/USTG/Cmm), ghc-ir-pipe CLI, commutation, and sub-2ms bisector suite (362 checks)
	@mkdir -p "$(BUILD_ROOT)/native-cli/resumable-ir-pipe-obj" "$(BUILD_ROOT)/native-cli/resumable-ir-check-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/resumable-irs -inative-hs/cil-writer -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/resumable-irs/ResumableIrPipeMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/resumable-ir-pipe-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-ir-pipe"; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/resumable-irs -inative-hs/cil-writer -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/resumable-irs/ResumableIrCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/resumable-ir-check-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/resumable-ir-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/resumable-ir-check" +RTS -M512m -RTS

check-llvm-proto: ## Build and run the Whole-Module LLVM Prototype Canonicalizer, Cast-Soup Eliminator, and IR-Quality Gate suite (123 assertions + LLVM 21 O2 IPO/GVN proof)
	@mkdir -p "$(BUILD_ROOT)/native-cli/llvm-proto-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/llvm-proto -inative-hs/llvm-bitcode \
	  -main-is Main native-hs/llvm-proto/LlvmProtoCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/llvm-proto-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/llvm-proto-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/llvm-proto-check" +RTS -M512m -RTS

check-decl-scc-frontend: ## Build and run the Module-Free Declaration-SCC Frontend suite (.hs-boot-free cycles, cut-point depth=1, -N4 god-module sharding, 137 checks)
	@mkdir -p "$(BUILD_ROOT)/native-cli/decl-scc-frontend-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package stm \
	  -inative-hs/decl-scc-frontend -inative-hs/core-sem-cas -inative-hs/jstg-cas -inative-hs/cil-writer \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/decl-scc-frontend/DeclSccFrontendCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/decl-scc-frontend-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/decl-scc-frontend-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/decl-scc-frontend-check" +RTS -N4 -M512m -RTS

check-clr-aot: ## Build and run the CLR Phase 4 NativeAOT ilc pipeline, IsFixedSingleCap optimizer, multi-RID native stubs, and 12-kernel NoFib suite (246 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/clr-aot-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/clr-aot -inative-hs/cil-writer -inative-hs/clr-driver -inative-hs/image-writer -inative-hs/jstg-cas \
	  -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/clr-aot/ClrPhase4AotAndNofibCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/clr-aot-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/clr-aot-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/clr-aot-check" +RTS -N2 -M512m -RTS

check-flag-sprawl: ## Verify the 371-toggle Flag Sprawl Audit registry & unit suite (30 tests + live repo --check)
	@timeout -k 5 90 python3 -m unittest discover -s tests/foundation -p "test_flag_sprawl_audit.py"
	@timeout -k 5 60 python3 scripts/audit_flag_sprawl.py --check

check-arm32-ncg: ## Build and run the ARMv7-A (A32) Native Code Generator suite (HARD/SOFTFP/SOFT, 64-bit, LDREX/STREX, PIC, Thumb-2, 419 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/arm32-ncg-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers \
	  -inative-hs/arm32-ncg \
	  -main-is Main native-hs/arm32-ncg/Arm32NcgCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/arm32-ncg-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/arm32-ncg-check"; \
	timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/arm32-ncg-check" +RTS -M384m -RTS

check-got-info-table: ## Build and run the Post-TNTC Split Info-Table & GOT-Indexed Closure Dispatch suite (218 assertions + LLVM 21/16 + live Mach-O GOT hot-swap)
	@mkdir -p "$(BUILD_ROOT)/native-cli/got-info-table-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 120 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/got-info-table -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/image-writer -inative-hs/jstg-cas \
	  -main-is Main native-hs/got-info-table/GotSplitInfoTableCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/got-info-table-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/got-info-table-check"; \
	timeout -k 5 90 "$(BUILD_ROOT)/native-cli/bin/got-info-table-check" +RTS -M384m -RTS

check-llvm-phase-b-build: ## Build the LLVM Phase B post-STG bitcode driver, differential check, 8-kernel GOT benchmark suite, and 12-program NoFib harness (-Wall -Werror)
	@mkdir -p "$(BUILD_ROOT)/llvm-phase-b/obj-drv" "$(BUILD_ROOT)/llvm-phase-b/obj-chk" "$(BUILD_ROOT)/llvm-phase-b/obj-suite" "$(BUILD_ROOT)/llvm-phase-b/obj-nofib" "$(BUILD_ROOT)/llvm-phase-b/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  native-hs/llvm-bitcode/MstgLlvmDriver.hs \
	  -outputdir "$(BUILD_ROOT)/llvm-phase-b/obj-drv" \
	  -o "$(BUILD_ROOT)/llvm-phase-b/bin/mstg-llvm-driver"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  native-hs/llvm-bitcode/MstgToLlvmBitcodeCheck.hs \
	  -outputdir "$(BUILD_ROOT)/llvm-phase-b/obj-chk" \
	  -o "$(BUILD_ROOT)/llvm-phase-b/bin/mstg-llvm-check"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  native-hs/llvm-bitcode/MstgLlvmBenchSuite.hs \
	  -outputdir "$(BUILD_ROOT)/llvm-phase-b/obj-suite" \
	  -o "$(BUILD_ROOT)/llvm-phase-b/bin/mstg-llvm-bench-suite"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  native-hs/llvm-bitcode/MstgLlvmNofibHarness.hs \
	  -outputdir "$(BUILD_ROOT)/llvm-phase-b/obj-nofib" \
	  -o "$(BUILD_ROOT)/llvm-phase-b/bin/mstg-llvm-nofib"

.PHONY: check-adr0033-fastcc-s390x
check-adr0033-fastcc-s390x: check-llvm-phase-b-build ## Build and run the ADR 0033 stock fastcc tail/GC/arity guarantees and s390x big-endian bitcode readiness check (-Wall -Werror)
	@mkdir -p "$(BUILD_ROOT)/adr0033/obj" "$(BUILD_ROOT)/adr0033/bin"
	@set -eu; \
	timeout -k 10 300 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  native-hs/llvm-bitcode/Adr0033FastccS390xCheck.hs \
	  -outputdir "$(BUILD_ROOT)/adr0033/obj" \
	  -o "$(BUILD_ROOT)/adr0033/bin/adr0033-fastcc-s390x-check"; \
	timeout -k 10 600 "$(BUILD_ROOT)/adr0033/bin/adr0033-fastcc-s390x-check"

check-mstg-backend-bridge: ## Build and run the MSTG 3.0 Phase 0 207-boot envelope, driver pipeline, pure-JVM 207-boot jar, and JVM/CIL backend bridge suite (2,234 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/mstg-bridge-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/mstg-backend-bridge -inative-hs/mstg-ir -inative-hs/classfile-writer -inative-hs/cil-writer -inative-hs/clr-driver -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
	  -main-is Main native-hs/mstg-backend-bridge/MstgBackendBridgeCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-bridge-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-bridge-check"; \
	timeout -k 10 360 "$(BUILD_ROOT)/native-cli/bin/mstg-bridge-check" +RTS -N4 -M6144m -RTS --java "$(JAVA_HOME)/bin/java" --javap "$(JAVA_HOME)/bin/javap"

check-mstg-canonical-rts: ## Build and run the MSTG 3.0 canonical ghcjvm.rts.* in-tree consolidation suite (Track H Slice 1: production ABI, unified driver, live RTS execution)
	@mkdir -p "$(BUILD_ROOT)/native-cli/canonical-rts-obj" "$(BUILD_ROOT)/native-cli/canonical-drv-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 600 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package ghc -package ghc-boot \
	  -inative-hs/mstg-backend-bridge -inative-hs/mstg-ir -inative-hs/unified-mstg-driver -inative-hs/classfile-writer -inative-hs/cil-writer -inative-hs/clr-driver -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas -inative-hs/declscc-multitarget -inative-hs/decl-scc-frontend -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/stg-to-mstg -inative-hs/link-metadata -inative-hs/wasmgc-writer -inative-hs/host-vm-ffi -inative-hs/cli-help -inative-hs/pure-th -inative-hs/bcov2 \
	  -main-is Main native-hs/unified-mstg-driver/UnifiedMstgDriverMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/canonical-drv-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/jvm-unknown-java25-ghc-canonical"; \
	timeout -k 10 600 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package ghc -package ghc-boot \
	  -inative-hs/mstg-backend-bridge -inative-hs/mstg-ir -inative-hs/unified-mstg-driver -inative-hs/classfile-writer -inative-hs/cil-writer -inative-hs/clr-driver -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas -inative-hs/declscc-multitarget -inative-hs/decl-scc-frontend -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/stg-to-mstg -inative-hs/link-metadata -inative-hs/wasmgc-writer -inative-hs/host-vm-ffi -inative-hs/cli-help -inative-hs/pure-th -inative-hs/bcov2 \
	  -main-is Main native-hs/mstg-backend-bridge/MstgCanonicalRtsCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/canonical-rts-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-canonical-rts-check"; \
	RTS_CLASSES="$${RTS_CLASSES:-$(BUILD_ROOT)/jvm/rts}"; \
	timeout -k 10 1200 "$(BUILD_ROOT)/native-cli/bin/mstg-canonical-rts-check" +RTS -N4 -M6144m -RTS --cli "$(BUILD_ROOT)/native-cli/bin/jvm-unknown-java25-ghc-canonical" --rts-classes "$$RTS_CLASSES" --native-ghc "$(PINNED_GHC)" --java "$(JAVA_HOME)/bin/java" --javap "$(JAVA_HOME)/bin/javap"

check-mstg-phase0-cutover: native-classfile-writer-check-build ## Build and run the MSTG 3.0 Phase 0 unified driver cutover suite (1,782 assertions, zero java/python compile-time calls)
	@mkdir -p "$(BUILD_ROOT)/native-cli/phase0-cutover-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/classfile-writer -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/plan-model -inative-hs/link-metadata -inative-hs/metadata-reachability $(PLAN_ROUTE_LANE_INCLUDES) \
	  -main-is Main native-hs/classfile-writer/MstgPhase0CutoverCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/phase0-cutover-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-phase0-cutover-check"; \
	timeout -k 10 420 "$(BUILD_ROOT)/native-cli/bin/mstg-phase0-cutover-check" \
	  --driver "$(BUILD_ROOT)/native-cli/bin/jvm-unknown-java25-ghc" \
	  --boot-docs "$(BUILD_ROOT)/boot-archive/docs" \
	  --java "$(JAVA_HOME)/bin/java" \
	  --native-ghc "$(PINNED_GHC)" \
	  --classfile-check "$(BUILD_ROOT)/native-cli/bin/classfile-writer-check" \
	  +RTS -N4 -M2048m -RTS

.PHONY: check-mstg-direct-native
check-mstg-direct-native: ## Build and run the General MSTG 3.0 -> CAS CodeAtom -> Direct Native Image compiler & check suite (771 assertions across Mach-O/ELF64/PE32+)
	@mkdir -p "$(BUILD_ROOT)/native-cli/mstg-direct-cli-obj" "$(BUILD_ROOT)/native-cli/mstg-direct-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath \
	  -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas -inative-hs/llvm-bitcode -inative-hs/llvm-proto \
	  -main-is Main native-hs/image-writer/DirectNativeCompilerMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-direct-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-direct-native"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas -inative-hs/llvm-bitcode -inative-hs/llvm-proto \
	  -main-is Main native-hs/image-writer/MstgDirectNativeCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-direct-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-direct-native-check"; \
	MSTG_DIRECT_CLI="$(BUILD_ROOT)/native-cli/bin/mstg-direct-native" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/mstg-direct-native-check" +RTS -N4 -M1024m -RTS

.PHONY: check-stg-to-mstg check-x86_64-codegen
check-stg-to-mstg: ## Build and run the direct in-memory GHC.StgToMstg post-unarise producer & commutation suite (689 assertions across 16 real .hs fixtures)
	@mkdir -p "$(BUILD_ROOT)/native-cli/stg-to-mstg-drv-obj" "$(BUILD_ROOT)/native-cli/stg-to-mstg-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package ghc -package ghc-boot -package base -package bytestring -package containers -package directory -package filepath \
	  -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/stg-to-mstg/StgToMstgDriver.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/stg-to-mstg-drv-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/stg-to-mstg"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package ghc -package ghc-boot -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/clr-driver -inative-hs/classfile-writer -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas -inative-hs/llvm-bitcode -inative-hs/llvm-proto -ifrontend/src \
	  -main-is Main native-hs/stg-to-mstg/StgToMstgCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/stg-to-mstg-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/stg-to-mstg-check"; \
	timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/stg-to-mstg-check" +RTS -N2 -M1024m -RTS

check-x86_64-codegen: ## Build and run the pure-Haskell MSTG 3.0 -> x86-64 CodeAtom -> direct ELF64 PIE / PE32+ compiler & X86_64SimOracle suite (677 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/x86_64-cli-obj" "$(BUILD_ROOT)/native-cli/x86_64-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package unix -package array \
	  -inative-hs/x86_64-codegen -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/x86_64-codegen/X86_64DirectCompilerMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/x86_64-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-x86_64-native"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package array \
	  -inative-hs/x86_64-codegen -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/x86_64-codegen/X86_64CodegenCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/x86_64-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/x86_64-codegen-check"; \
	MSTG_X86_64_CLI="$(BUILD_ROOT)/native-cli/bin/mstg-x86_64-native" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/x86_64-codegen-check" +RTS -N2 -M1024m -RTS

.PHONY: check-riscv64-codegen check-wasmgc-writer check-wasmgc-phase2 check-multiarch-native check-stg-multitarget check-arm32-mstg-direct check-clr-bench check-mstg-omni check-bitcode-pipe check-pure-jvm-suite check-declscc-multitarget
check-riscv64-codegen: ## Build and run the pure-Haskell MSTG 3.0 -> RISC-V RV64IM CodeAtom -> direct ELF64 PIE compiler & Rv64SimOracle suite (778 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/rv64-cli-obj" "$(BUILD_ROOT)/native-cli/rv64-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package unix \
	  -inative-hs/riscv64-codegen -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas \
	  -main-is Main native-hs/riscv64-codegen/Rv64DirectCompilerMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/rv64-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-rv64-native"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/riscv64-codegen -inative-hs/image-writer -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas \
	  -main-is Main native-hs/riscv64-codegen/Rv64CodegenCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/rv64-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/rv64-codegen-check"; \
	MSTG_RV64_CLI="$(BUILD_ROOT)/native-cli/bin/mstg-rv64-native" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/rv64-codegen-check" +RTS -N2 -M1024m -RTS

check-wasmgc-writer: ## Build and run the pure-Haskell MSTG 3.0 -> WebAssembly 3.0 WasmGC + Tail-Call emitter, verifier & WasmGcSimOracle suite (408 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/wasmgc-cli-obj" "$(BUILD_ROOT)/native-cli/wasmgc-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath \
	  -inative-hs/wasmgc-writer -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/wasmgc-writer/WasmGcDriverMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/wasmgc-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-wasmgc"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/wasmgc-writer -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/wasmgc-writer/WasmGcWriterCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/wasmgc-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/wasmgc-writer-check"; \
	MSTG_WASMGC_BIN="$(BUILD_ROOT)/native-cli/bin/mstg-wasmgc" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/wasmgc-writer-check" +RTS -N2 -M1024m -RTS

check-wasmgc-phase2: ## Build and run the Phase 2 multi-module WasmGC linker, return_call tail-call, WASI Preview 1 bridge & 15-kernel benchmark suite (763 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/wasmgc-p2-cli-obj" "$(BUILD_ROOT)/native-cli/wasmgc-p2-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/wasmgc-link -inative-hs/wasmgc-writer -inative-hs/mstg-ir -inative-hs/jstg-cas -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/wasmgc-link/WasmGcBenchMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/wasmgc-p2-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/wasmgc-bench-runner"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/wasmgc-link -inative-hs/wasmgc-writer -inative-hs/mstg-ir -inative-hs/jstg-cas -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/wasmgc-link/WasmGcPhase2Check.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/wasmgc-p2-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/wasmgc-phase2-check"; \
	WASMGC_BENCH_RUNNER="$(BUILD_ROOT)/native-cli/bin/wasmgc-bench-runner" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/wasmgc-phase2-check" +RTS -N2 -M1024m -RTS

check-multiarch-native: ## Build and run the unified 6-target multi-architecture (H_mstg x ArchABI x BackendPassEpoch) direct native cross-compiler suite (777 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/multiarch-cli-obj" "$(BUILD_ROOT)/native-cli/multiarch-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package unix -package array \
	  -inative-hs/multiarch-native -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/multiarch-native/MultiArchNativeMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/multiarch-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-multiarch-native"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package array \
	  -inative-hs/multiarch-native -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/multiarch-native/MultiArchNativeCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/multiarch-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/multiarch-native-check"; \
	MSTG_MULTIARCH_CLI="$(BUILD_ROOT)/native-cli/bin/mstg-multiarch-native" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/multiarch-native-check" +RTS -N2 -M1024m -RTS

check-stg-multitarget: ## Build and run the unified GHC.StgToMstg -> 6-target pure-Haskell compiler driver suite (547 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/stg-mt-drv-obj" "$(BUILD_ROOT)/native-cli/stg-mt-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package ghc -package ghc-boot -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package array \
	  -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/classfile-writer -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/got-info-table -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/stg-to-mstg/StgMultiTargetDriver.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/stg-mt-drv-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-stg-multitarget"; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package ghc -package ghc-boot -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package array \
	  -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/classfile-writer -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/got-info-table -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/stg-to-mstg/StgMultiTargetCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/stg-mt-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/stg-multitarget-check"; \
	timeout -k 5 300 "$(BUILD_ROOT)/native-cli/bin/stg-multitarget-check" \
	  --driver "$(BUILD_ROOT)/native-cli/bin/ghc-stg-multitarget" \
	  --ghc "$(PINNED_GHC)" \
	  --java "$(JAVA_HOME)/bin/java" +RTS -N2 -M2048m -RTS

check-arm32-mstg-direct: ## Build and run the pure-Haskell MSTG 3.0 -> ARMv7-A Post-TNTC GOT -> direct ELF32 PIE compiler & Arm32SimOracle suite (1,073 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/arm32-direct-cli-obj" "$(BUILD_ROOT)/native-cli/arm32-direct-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/arm32-mstg-direct -inative-hs/arm32-ncg -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/arm32-mstg-direct/Arm32DirectCompilerMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/arm32-direct-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-arm32-direct"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix \
	  -inative-hs/arm32-mstg-direct -inative-hs/arm32-ncg -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/arm32-mstg-direct/Arm32DirectCodegenCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/arm32-direct-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/arm32-direct-codegen-check"; \
	MSTG_ARM32_CLI="$(BUILD_ROOT)/native-cli/bin/mstg-arm32-direct" \
	  timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/arm32-direct-codegen-check" +RTS -N2 -M2048m -RTS

check-clr-bench: ## Build and run the 12-kernel CLR differential benchmark, MstgOpt telemetry & perf_dashboard preview suite (563 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/clr-bench-cli-obj" "$(BUILD_ROOT)/native-cli/clr-bench-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/clr-bench -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/clr-bench/ClrBenchMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/clr-bench-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/clr-bench-runner"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/clr-bench -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/clr-bench/ClrBenchCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/clr-bench-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/clr-bench-check"; \
	timeout -k 5 180 "$(BUILD_ROOT)/native-cli/bin/clr-bench-check" \
	  --runner "$(BUILD_ROOT)/native-cli/bin/clr-bench-runner" +RTS -N2 -M1024m -RTS

check-mstg-omni: ## Build and run the pure-Haskell 8-target MSTG 3.0 omni-compiler & 1,217-check differential execution matrix
	@mkdir -p "$(BUILD_ROOT)/native-cli/mstg-omni-cli-obj" "$(BUILD_ROOT)/native-cli/mstg-omni-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package array \
	  -inative-hs/mstg-omni -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/classfile-writer -inative-hs/cil-writer -inative-hs/wasmgc-writer -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/got-info-table -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/mstg-omni/MstgOmniMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-omni-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-mstg-omni"; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -package array \
	  -inative-hs/mstg-omni -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/classfile-writer -inative-hs/cil-writer -inative-hs/wasmgc-writer -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/got-info-table -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/mstg-omni/MstgOmniCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/mstg-omni-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/mstg-omni-check"; \
	timeout -k 5 300 "$(BUILD_ROOT)/native-cli/bin/mstg-omni-check" \
	  --cli="$(BUILD_ROOT)/native-cli/bin/ghc-mstg-omni" \
	  --java="$(JAVA_HOME)/bin/java" +RTS -N2 -M2048m -RTS

check-bitcode-pipe: check-llvm-phase-b-build ## Build and run the pure-Haskell LLVM bitcode thaw, zero-cast linter & Post-TNTC GOT Bitcode2Bitcode optimizer suite (538 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/bc-pipe-cli-obj" "$(BUILD_ROOT)/native-cli/bc-pipe-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/bitcode-pipe -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-cas -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/bitcode-pipe/BitcodePipeMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/bc-pipe-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-bc-pipe"; \
	timeout -k 10 180 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -inative-hs/bitcode-pipe -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/got-info-table -inative-hs/mstg-ir -inative-hs/jstg-cas -inative-hs/jstg-ast -inative-hs/jstg-reader \
	  -main-is Main native-hs/bitcode-pipe/BitcodePipeCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/bc-pipe-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/bitcode-pipe-check"; \
	BC_PIPE_BIN="$(BUILD_ROOT)/native-cli/bin/ghc-bc-pipe" \
	MSTG_DRIVER_BIN="$(BUILD_ROOT)/native-cli/bin/mstg-llvm-driver" \
	MSTG_HS_PRODUCER="$(BUILD_ROOT)/native-cli/bin/stg-to-mstg" \
	  timeout -k 5 240 "$(BUILD_ROOT)/native-cli/bin/bitcode-pipe-check" +RTS -N2 -M1024m -RTS

check-pure-jvm-suite: ## Build and run the 20-workload pure-Haskell StgToMstg -> ClassFile v69 boot-linked suite (797 assertions)
	@mkdir -p "$(BUILD_ROOT)/native-cli/pure-jvm-run-obj" "$(BUILD_ROOT)/native-cli/pure-jvm-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	LIBDIR=$$("$(PINNED_GHC)" --print-libdir); \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package ghc -package ghc-boot \
	  -inative-hs/pure-jvm-suite -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/classfile-writer -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/pure-jvm-suite/PureJvmSuiteRunner.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/pure-jvm-run-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-pure-jvm-suite"; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base -package bytestring -package containers -package directory -package filepath -package process -package ghc -package ghc-boot \
	  -inative-hs/pure-jvm-suite -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/mstg-backend-bridge -inative-hs/classfile-writer -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \
	  -main-is Main native-hs/pure-jvm-suite/PureJvmSuiteCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/pure-jvm-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/pure-jvm-suite-check"; \
	timeout -k 5 300 "$(BUILD_ROOT)/native-cli/bin/pure-jvm-suite-check" \
	  --ghc "$(PINNED_GHC)" \
	  --java "$(JAVA_HOME)/bin/java" \
	  --ghc-libdir "$$LIBDIR" \
	  --runner "$(BUILD_ROOT)/native-cli/bin/ghc-pure-jvm-suite" +RTS -N2 -M2048m -RTS

check-declscc-multitarget: ## Build and run the module-free DeclSCC -> ArtifactABI -> 6-target content-addressed compiler suite (998 assertions, 0 skips)
	@mkdir -p "$(BUILD_ROOT)/native-cli/declscc-mt-cli-obj" "$(BUILD_ROOT)/native-cli/declscc-mt-chk-obj" "$(BUILD_ROOT)/native-cli/bin"
	@set -eu; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/declscc-multitarget -inative-hs/decl-scc-frontend -inative-hs/artifact-abi -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/classfile-writer -inative-hs/wasmgc-writer -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/got-info-table \
	  -main-is Main native-hs/declscc-multitarget/DeclSccMultiTargetMain.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/declscc-mt-cli-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/ghc-declscc-build"; \
	timeout -k 10 240 "$(PINNED_GHC)" --make -O1 -Wall -Werror -threaded -rtsopts \
	  -package base -package bytestring -package containers -package directory -package filepath -package process \
	  -inative-hs/declscc-multitarget -inative-hs/decl-scc-frontend -inative-hs/artifact-abi -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/classfile-writer -inative-hs/wasmgc-writer -inative-hs/image-writer -inative-hs/x86_64-codegen -inative-hs/riscv64-codegen -inative-hs/got-info-table \
	  -main-is Main native-hs/declscc-multitarget/DeclSccMultiTargetCheck.hs \
	  -outputdir "$(BUILD_ROOT)/native-cli/declscc-mt-chk-obj" \
	  -o "$(BUILD_ROOT)/native-cli/bin/declscc-multitarget-check"; \
	timeout -k 5 240 "$(BUILD_ROOT)/native-cli/bin/declscc-multitarget-check" \
	  --cli="$(BUILD_ROOT)/native-cli/bin/ghc-declscc-build" \
	  --java="$(JAVA_HOME)/bin/java" +RTS -N2 -M2048m -RTS

.PHONY: bench-native-vs-jvm bench-native-vs-jvm-check
bench-native-vs-jvm: ## Run Native GHC vs JVM-GHC benchmark campaign (pass BENCH_ARGS="--tier 1 --mode warm")
	@nix develop --offline --ignore-environment -c python3 scripts/run_native_vs_jvm_bench.py $(BENCH_ARGS)

bench-native-vs-jvm-check: ## Self-test the Native vs JVM benchmark harness, protocol, and statistics
	@nix develop --offline --ignore-environment -c python3 -m unittest discover -s tests/bench -p "test_*.py" -v

