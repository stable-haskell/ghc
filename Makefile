.DEFAULT_GOAL := help
PYTHON ?= python3

.PHONY: help validate check ready doctor resources review-status goal-list goal-next hashes clean source-verify foundation-tests progress-report-check develop agent-status native-ghc oracle-smoke oracle-0001 native-ghc-provenance native-ghc-nix native-ghc-recipe native-ghc-prefetch cabal-install-317-nix cabal-install-317-provenance cabal-install-317-recipe cabal-install-317-prefetch d9c-attribution-probe-run nix-realization-evaluate-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check goal-status-consistency-check no-live-authorized-check goal-status-consistency-check manifest-inputs-check no-tracked-build-artifacts-check supervise-realization-check

help: ## Show documented targets
	@awk 'BEGIN {FS = ":.*## "; printf "GHC-JVM handoff targets:\n"} /^[a-zA-Z0-9_.-]+:.*## / {printf "  %-18s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

validate: ## Validate handoff structure, goals, links, schemas, and manifest
	@$(PYTHON) scripts/validate_handoff.py

source-verify: ## Verify GHC/JDK/profile pins; fail closed on origin or hash mismatch
	@$(PYTHON) scripts/verify_sources.py --require-hashes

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

spikes-build-check: ## Compile and run every spike through ITS OWN gate target
	@# 2026-09-05. Added after a reachability change (Defect.java) broke
	@# spikes/deadlock's pinned source list and shipped under TWO consecutive
	@# `make ready 0`, because no root target compiled or ran any spike.
	@#
	@# NOT yet a prerequisite of `check`. An adversarial review established that
	@# spikes/ffi FFI-005 fails a GRADED assertion in 4 of 85 runs (~4.7%) on a
	@# start-order race, so wiring this into the root gate now would convert a
	@# spike-local flake into a repo-wide one -- red roughly 1 run in 21. It also
	@# dirties the tree every invocation, because some spikes write tracked
	@# result files containing PIDs and SIGSEGV addresses. Wire it in after
	@# FFI-005 is repaired and the tracked-artifact question is settled.
	@#
	@# Each spike is run through its OWN gate target, not a guessed one: a first
	@# version used `test || run`, which ran `run` for ffi/stack/storage (skipping
	@# ffi's bytecode `forbidden` gate) and `test` for reachability (skipping the
	@# 18 R7 controls and the mutation harness). It also swallowed a red `test`
	@# whenever a spike had both targets.
	@set -e; for d in spikes/*/; do \
	  [ -f "$$d/Makefile" ] || continue; \
	  if   grep -qE '^check:'  "$$d/Makefile"; then g=check; \
	  elif grep -qE '^verify:' "$$d/Makefile"; then g=verify; \
	  elif grep -qE '^test:'   "$$d/Makefile"; then g=test; \
	  else echo "NO GATE TARGET: $$d"; exit 2; fi; \
	  echo "== $$d ($$g)"; \
	  $(MAKE) -C "$$d" $$g || { echo "SPIKE GATE FAILED: $$d ($$g)"; exit 2; }; \
	done; echo "spikes: all gates passed"

check: validate source-verify foundation-tests progress-report-check supervisor-launch-check nix-realization-evaluate-check d9c-attribution-probe-check phase0-ac6-check-unsoundness-check host-link-serial-jobs-check no-live-authorized-check goal-status-consistency-check manifest-inputs-check no-tracked-build-artifacts-check supervise-realization-check native-ghc-recipe ## Run all currently available checks
	@echo "check: validation, source pins, and foundation tests passed"

ready: check review-status resources ## Verify the scaffold is ready for the next goal
	@echo "ready: all scaffold gates passed"

develop: ## Enter the pinned Nix development shell
	nix develop

agent-status: ## Show active leases and agent run directories
	@$(PYTHON) scripts/run_agent.py status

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

clean: ## Remove only disposable local scaffold caches
	rm -rf .cache
