.DEFAULT_GOAL := help
PYTHON ?= python3

.PHONY: oracle-gcroot frontend jvm jstg2-tests goal0000-tests goal0005-tests goal0005-corpus goal0005-negative goal0005-heavy goal0005-bundles goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e adapter-tests help validate check check-report ready doctor resources review-status goal-list goal-next hashes clean protect-gcroots source-verify foundation-tests progress-report-check develop agent-status native-ghc oracle-smoke oracle-0001 native-ghc-provenance native-ghc-nix native-ghc-recipe native-ghc-prefetch cabal-install-317-nix cabal-install-317-provenance cabal-install-317-recipe cabal-install-317-prefetch d9c-attribution-probe-run nix-realization-evaluate-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check goal-status-consistency-check no-live-authorized-check manifest-inputs-check no-tracked-build-artifacts-check supervise-realization-check corpus-phase-check d9c-attribution-probe-check spikes-build-check supervisor-launch-check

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

no-live-authorized-check: ## Fail if any live AUTHORIZED launch gate remains in the evidence tree
	@$(PYTHON) -m unittest tests.provenance.test_no_live_authorized_markers -v

no-tracked-build-artifacts-check: ## Fail if the git index carries any build-artifact class (pyc, __pycache__, .DS_Store, stray .o/.hi, swap files, result symlinks)
	@$(PYTHON) -m unittest tests.provenance.test_no_tracked_build_artifacts -v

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

# The checks `check-report` runs. `check` keeps its LITERAL
# prerequisite list, because tests/foundation/test_gate_covers_all_suites.py
# parses that line to prove adapter-tests is gated, and a guard must not be
# bent to fit a refactor. test_check_report_covers_every_check binds the two
# lists instead, so they cannot drift.
CHECKS := validate source-verify adapter-tests backend-tests foundation-tests corpus-phase-check \
  progress-report-check supervisor-launch-check nix-realization-evaluate-check \
  d9c-attribution-probe-check phase0-ac6-check-unsoundness-check \
  host-link-serial-jobs-check no-live-authorized-check \
  goal-status-consistency-check manifest-inputs-check \
  no-tracked-build-artifacts-check supervise-realization-check native-ghc-recipe \
  jstg2-tests goal0000-tests goal0005-tests goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e

check: validate source-verify adapter-tests backend-tests foundation-tests corpus-phase-check progress-report-check supervisor-launch-check nix-realization-evaluate-check d9c-attribution-probe-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check no-live-authorized-check goal-status-consistency-check manifest-inputs-check no-tracked-build-artifacts-check supervise-realization-check native-ghc-recipe jstg2-tests goal0000-tests goal0005-tests goal0006-tests goal0007-tests goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e ## Run all currently available checks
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
	if [ $$fail -ne 0 ]; then \
	  echo "logs: $$d"; \
	  exit 1; \
	fi; \
	rm -rf "$$d"

ready: spikes-build-check check review-status resources ## Scaffold AND spike gates
	@echo "ready: scaffold gates and spike gates passed"

develop: ## Enter the pinned Nix development shell
	nix develop

agent-status: ## Show active leases and agent run directories
	@$(PYTHON) scripts/run_agent.py status

oracle-gcroot: ## Root the Goal 0020 oracle store path under .gcroots/ (path from artifacts/native-ghc/manifest.json)
	@o=$$($(PYTHON) -c 'import json; print(json.load(open("artifacts/native-ghc/manifest.json"))["nix_output_path"])'); \
	  mkdir -p .gcroots && nix-store --option substitute false --add-root .gcroots/native-ghc-oracle --indirect --realise "$$o"

frontend: ## Build the JSTG v2 frontend against the bound oracle (Goal 0022; --impure only for builtins.storePath)
	@mkdir -p .build
	timeout 1200 nix build --impure --offline --max-jobs 1 -L .#ghc-jvm-frontend -o .build/frontend

jvm: ## Build the Goal 0022 runtime and compiler JARs under .build/jvm/ (javac --release 25 -Werror, deterministic)
	@rm -rf .build/jvm && mkdir -p .build/jvm/rts .build/jvm/compiler .build/jvm/rts-test
	@javac --release 25 -Xlint:all -Werror -d .build/jvm/rts $$(find jvm/rts/src -name '*.java' | LC_ALL=C sort)
	@javac --release 25 -Xlint:all -Werror -cp .build/jvm/rts -d .build/jvm/compiler $$(find jvm/compiler/src -name '*.java' | LC_ALL=C sort)
	@javac --release 25 -Xlint:all -Werror -cp .build/jvm/rts -d .build/jvm/rts-test $$(find jvm/rts/test -name '*.java' | LC_ALL=C sort)
	@# Sorted entries, a fixed date and no manifest: the same sources give
	@# byte-identical JARs.
	@cd .build/jvm/rts && jar --create --no-manifest --date=2000-01-01T00:00:00Z --file ../ghc-jvm-rts.jar $$(find . -name '*.class' | LC_ALL=C sort)
	@cd .build/jvm/compiler && jar --create --no-manifest --date=2000-01-01T00:00:00Z --file ../ghc-jvm-compiler.jar $$(find . -name '*.class' | LC_ALL=C sort)
	@echo "jvm: .build/jvm/ghc-jvm-rts.jar .build/jvm/ghc-jvm-compiler.jar"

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
	@java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.PapUnsafeSharingEnvTest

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

review-status: ## Report commits since the most recent review-* tag when in Git
	@$(PYTHON) scripts/review_status.py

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
