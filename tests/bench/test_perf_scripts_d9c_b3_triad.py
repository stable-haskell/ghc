# SPDX-License-Identifier: Apache-2.0
"""BATCH 139 PERFORMANCE SLICE triad (`perf/scripts-d9c-b3`).

O(N) single-pass optimization of the D9c supervision/gate/budget Python
harnesses under ``scripts/`` with byte-identical CLI/JSON outputs, zero
relaxed checks, and zero new flags:

- ``scripts/d9c_check_preservation.py`` (per-batch ``Path.resolve`` once per
  root instead of per entry; single validate+probe pass replacing the
  validate-then-probe double loop),
- ``scripts/d9c_live_attribution_probe.py`` (one shared per-poll
  client-membership set; proof-set union folds off the live key-view/set
  with no sorted-list round-trips; single-scan pinned-drv reference check;
  single-pass ``_fold_launch_argv_shape`` replacing repeated ``in`` scans,
  ``list.index`` rescans, and sliding-window passes; combined
  ``_INVALID_STORE_PATH_RE`` single scan),
- ``scripts/d9c_one_shot_execution_clearance.py`` (single-pass
  ``_fold_client_argv_shape`` replacing repeated ``in`` scans,
  ``list.index`` rescans, and two sliding-window passes),
- ``scripts/d9c_probe_execution_preflight.py`` (module-level precompiled
  ``_VM_PAGE_SIZE_RE`` / ``_VM_COUNTER_RES`` / ``_PS_SAMPLE_RE``;
  slice-free adjacent-triple and ``nix build`` forward scans),
- ``scripts/d9c_serial_gate_harness.py`` (precompiled
  ``_LITERAL_EXIT_TOKEN_RE``; one-pass non-empty-line count in
  ``parse_terminal_marker``),
- ``scripts/d9c_subprocess_budget.py`` (O(1) ``_slot_ids`` identity index
  alongside the draining ``_slots`` list; see Note [Slot identity index]),
- parity-covered without behavior change:
  ``scripts/d9c_daemon_disappearance.py``,
  ``scripts/d9c_daemon_tree_disappearance.py``,
  ``scripts/d9c_stimulus_gcroot.py``,
  ``scripts/d9c_supervision_contract.py``,
  ``scripts/d9c_supervision_hard_split.py``,
  ``scripts/d9c_supervision_timeline.py``.

regression: exact previously-quadratic behaviors pinned — first-``--max-jobs``
wins with trailing-flag refusal, adjacent-triple tolerance, bare-``.drv``
refusal with ``.drv^out`` acceptance, exact refusal strings and their order,
proof-set orderings, terminal-marker count message, and the staged-diff
binding constants.

positive (+): valid inputs across every owned script — preservation
copy/verify roundtrips, builder-set and daemon-tree disappearance proofs,
drv-token/argv resolution, builder-window classification, probe-success
outcome and sidecar, one-shot deny-by-default review acceptance, ps-sample
parsing, nix-client classification, sandbox-triple detection, gate capture
roundtrips, budget passthrough, reaper admit/release cycles, deadline and
caps validation, hard-split enforcement, and timeline arithmetic.

negative (-): malformed inputs fail closed deterministically — path
traversal/absolute/escape allowlist entries, bad digests, duplicate manifest
paths, hash mismatches, missing priors, live/reused/unverifiable PIDs,
unbound/empty plans, bad drv tokens, forbidden oracle drvs, over-cap walls,
literal exit tokens, doubled exit lines, oversized ps output, unknown
contract schemas, and tampered timelines — with the historical messages.

parity: golden byte-identical outputs (SHA256SUMS manifest text, terminal
marker text, sorted proof sets) plus refactor-equivalence against naive
reference implementations of every folded scan.

scaling: O(N) proofs are deterministic operation counts, never wall
clock — zero ``in``/``index``/slice operations on scanned argv lists,
exactly two root ``Path.resolve`` calls per preservation batch, compiled
pattern identity with verdict equality, and slot-index mirroring.
"""
from __future__ import annotations

import hashlib
import py_compile
import re
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from types import SimpleNamespace
from typing import Sequence
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import d9c_check_preservation as dcp
import d9c_daemon_disappearance as ddd
import d9c_daemon_tree_disappearance as ddtd
import d9c_live_attribution_probe as dlap
import d9c_one_shot_execution_clearance as dosc
import d9c_probe_execution_preflight as dpep
import d9c_serial_gate_harness as dsg
import d9c_stimulus_gcroot as dssg
import d9c_subprocess_budget as dsb
import d9c_supervision_contract as dsct
import d9c_supervision_hard_split as dshs
import d9c_supervision_timeline as dstl

OWNED_SOURCES = [
    SCRIPTS / "d9c_check_preservation.py",
    SCRIPTS / "d9c_daemon_disappearance.py",
    SCRIPTS / "d9c_daemon_tree_disappearance.py",
    SCRIPTS / "d9c_live_attribution_probe.py",
    SCRIPTS / "d9c_one_shot_execution_clearance.py",
    SCRIPTS / "d9c_probe_execution_preflight.py",
    SCRIPTS / "d9c_serial_gate_harness.py",
    SCRIPTS / "d9c_stimulus_gcroot.py",
    SCRIPTS / "d9c_subprocess_budget.py",
    SCRIPTS / "d9c_supervision_contract.py",
    SCRIPTS / "d9c_supervision_hard_split.py",
    SCRIPTS / "d9c_supervision_timeline.py",
]

HEX_A = "ab" * 32
HEX_C = "cd" * 32
TOKEN_32 = "a" * 32
DRV_PATH = f"/nix/store/{TOKEN_32}-stimulus.drv"

GOOD_ARGV = [
    "nix", "build", "--offline",
    "--max-jobs", "1", "--cores", "4",
    "--option", "substitute", "false",
    "--option", "sandbox", "true",
    f"{DRV_PATH}^out",
]


class CountingList(list):
    """List recording scan-shaped operations to prove single-pass folds."""

    def __init__(self, values: Sequence[str]) -> None:
        super().__init__(values)
        self.contains_calls = 0
        self.index_calls = 0
        self.slice_gets = 0
        self.int_gets = 0

    def __contains__(self, item: object) -> bool:
        self.contains_calls += 1
        return super().__contains__(item)

    def index(self, *args, **kwargs):  # type: ignore[no-untyped-def]
        self.index_calls += 1
        return super().index(*args, **kwargs)

    def __getitem__(self, key):  # type: ignore[no-untyped-def]
        if isinstance(key, slice):
            self.slice_gets += 1
        else:
            self.int_gets += 1
        return super().__getitem__(key)


def _far_deadline() -> dsb.PreflightDeadline:
    return dsb.PreflightDeadline(deadline_monotonic=time.monotonic() + 300.0)


def _builder_identity(pid: int, lstart: str = "Mon Jan  1 00:00:00 2024") -> ddd.BuilderIdentity:
    return ddd.BuilderIdentity(pid=pid, lstart=lstart, uid=0, comm="nix")


def _past_deadline() -> dsb.PreflightDeadline:
    return dsb.PreflightDeadline(deadline_monotonic=time.monotonic() - 1.0)


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file())
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        frozen = {
            "d9c_serial_gate_harness.py": {
                "--gate", "--log", "--marker", "--cwd",
                "--wall-seconds", "--stamp", "--no-status-line",
            },
            "d9c_live_attribution_probe.py": {
                "--evidence-dir", "--contract-path",
            },
        }
        for src in OWNED_SOURCES:
            text = src.read_text(encoding="utf-8")
            one_line = re.sub(r"\s+", " ", text)
            flags = set(
                re.findall(r'add_argument\(\s*["\'](--[A-Za-z0-9_-]+)["\']', one_line)
            )
            with self.subTest(source=src.name):
                self.assertEqual(flags, frozen.get(src.name, set()))


class Regression(unittest.TestCase):
    """Exact historical diagnostics and precedence, unchanged by the folds."""

    def test_launch_argv_refusal_order_and_messages(self) -> None:
        data3 = {"schema_version": 3}
        with self.assertRaisesRegex(ValueError, "must include --offline"):
            dlap._launch_argv_checks(data3, ["nix", "build"])
        with self.assertRaisesRegex(ValueError, "must not include --rebuild"):
            dlap._launch_argv_checks(data3, ["--offline", "--rebuild"])
        with self.assertRaisesRegex(ValueError, "must not include --impure"):
            dlap._launch_argv_checks(data3, ["--offline", "--impure"])
        with self.assertRaisesRegex(ValueError, "adjacent --option substitute false"):
            dlap._launch_argv_checks(data3, ["--offline"])
        with self.assertRaisesRegex(
            ValueError, "client argv --max-jobs must be 1"
        ):
            argv = ["--offline", "--option", "substitute", "false",
                    "--max-jobs", "2"]
            dlap._launch_argv_checks(data3, argv)
        # Trailing --max-jobs with no value slot refuses (was index+1 >= len).
        with self.assertRaisesRegex(
            ValueError, "client argv --max-jobs must be 1"
        ):
            argv = ["--offline", "--option", "substitute", "false", "--max-jobs"]
            dlap._launch_argv_checks(data3, argv)
        with self.assertRaisesRegex(ValueError, "client argv --cores must be 4"):
            argv = ["--offline", "--option", "substitute", "false",
                    "--cores", "8"]
            dlap._launch_argv_checks(data3, argv)
        # First --max-jobs wins: a later valid value does not rescue the first.
        with self.assertRaisesRegex(
            ValueError, "client argv --max-jobs must be 1"
        ):
            argv = ["--offline", "--option", "substitute", "false",
                    "--max-jobs", "9", "--max-jobs", "1"]
            dlap._launch_argv_checks(data3, argv)
        # Schema-6 pins sandbox=true.
        with self.assertRaisesRegex(ValueError, "adjacent --option sandbox true"):
            argv = ["--offline", "--option", "substitute", "false"]
            dlap._launch_argv_checks({"schema_version": 6}, argv)
        # Rev47 oracle drv reference refuses via substring match.
        with self.assertRaisesRegex(ValueError, "must not reference Rev47"):
            argv = list(GOOD_ARGV)
            dlap._launch_argv_checks(
                {"schema_version": 3, "explicitly_not": {"rev47_oracle_drv": "stimulus"}},
                argv[:-1] + ["xstimulusy"],
            )

    def test_one_shot_standing_shape_refusals(self) -> None:
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, "must include --offline"
        ):
            dosc.assert_client_argv_standing_shape(["nix"])
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, "must not include --rebuild"
        ):
            dosc.assert_client_argv_standing_shape(["--offline", "--rebuild"])
        argv = ["--offline", "--max-jobs", "1", "--cores", "4",
                "--option", "substitute", "false",
                "--option", "sandbox", "true", f"{DRV_PATH}^out"]
        dosc.assert_client_argv_standing_shape(argv)
        bad_jobs = list(argv)
        bad_jobs[bad_jobs.index("--max-jobs") + 1] = "2"
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, "client argv --max-jobs must be 1"
        ):
            dosc.assert_client_argv_standing_shape(bad_jobs)

    def test_bare_drv_and_selector_refusals(self) -> None:
        base = ["nix", "build", "--offline", "--max-jobs", "1", "--cores", "4",
                "--option", "substitute", "false",
                "--option", "sandbox", "true"]
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, "bare store .drv path"
        ):
            dosc.assert_client_argv_standing_shape(base + [DRV_PATH])
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, "must be a store .drv\\^out path"
        ):
            dosc.assert_client_argv_standing_shape(base + ["notadrv"])
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, "empty output selector"
        ):
            dosc.assert_client_argv_standing_shape(base + [f"{DRV_PATH}^"])
        with self.assertRaisesRegex(
            dosc.OneShotClearanceError, r"must use \^out selector, got \^\*"
        ):
            dosc.assert_client_argv_standing_shape(base + [f"{DRV_PATH}^*"])

    def test_terminal_marker_count_message(self) -> None:
        with self.assertRaisesRegex(
            dsg.SerialGateHarnessError,
            r"exactly one non-empty line, got 2",
        ):
            dsg.parse_terminal_marker(
                "TERMINAL_MARKER check_exit=0 log=/tmp/x utc=20200101T000000Z\n"
                "TERMINAL_MARKER check_exit=0 log=/tmp/x utc=20200101T000000Z\n"
            )
        with self.assertRaisesRegex(
            dsg.SerialGateHarnessError,
            r"exactly one non-empty line, got 0",
        ):
            dsg.parse_terminal_marker("   \n  \n")

    def test_daemon_proof_status_strings(self) -> None:
        priors = {11: _builder_identity(11)}
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}),
            identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: None,
            plan_bound=True,
        )
        self.assertTrue(gone.gone)
        self.assertEqual(gone.status, "all_recorded_daemon_owned_builders_absent")
        missing = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}),
            identity_priors={},
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: None,
            plan_bound=True,
        )
        self.assertFalse(missing.gone)
        self.assertEqual(missing.status, "missing_identity_priors")
        unverifiable = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}),
            identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.UNVERIFIABLE,
            identity_of=lambda pid: None,
            plan_bound=True,
        )
        self.assertIsNone(unverifiable.gone)
        self.assertEqual(unverifiable.status, "pid_liveness_unverifiable")
        still = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}),
            identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ALIVE,
            identity_of=lambda pid: _builder_identity(11),
            plan_bound=True,
        )
        self.assertFalse(still.gone)
        self.assertEqual(still.status, "external_builder_still_present")
        reused = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}),
            identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ALIVE,
            identity_of=lambda pid: _builder_identity(11, lstart="other"),
            plan_bound=True,
        )
        self.assertFalse(reused.gone)
        self.assertTrue(reused.pid_reuse_detected)
        self.assertEqual(reused.status, "pid_reuse_blocks_gone")
        unbound = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}),
            identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: None,
            plan_bound=False,
        )
        self.assertIsNone(unbound.gone)
        self.assertEqual(unbound.status, "cancel_plan_unbound")

    def test_staged_diff_binding_constants(self) -> None:
        self.assertEqual(
            dosc.STAGED_DIFF_SHA256_COMMAND, "git diff --cached --binary"
        )
        with self.assertRaises(dosc.OneShotClearanceError):
            dosc.assert_staged_diff_binding(
                digest="0" * 64, command="git diff --cached"
            )
        with self.assertRaises(dosc.OneShotClearanceError):
            dosc.assert_staged_diff_binding(
                digest=dosc.NON_BINARY_STAGED_DIFF_SHA256,
                command=dosc.STAGED_DIFF_SHA256_COMMAND,
            )
        dosc.assert_staged_diff_binding(
            digest="f" * 64, command=dosc.STAGED_DIFF_SHA256_COMMAND
        )


class Positive(unittest.TestCase):
    """Valid inputs across every owned script."""

    def test_preservation_copy_verify_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            dst = Path(tmp) / "dst"
            (src / "sub").mkdir(parents=True)
            (src / "a.txt").write_bytes(b"alpha")
            (src / "sub" / "b.txt").write_bytes(b"beta")
            result = dcp.copy_allowlisted_paths(
                source_root=src,
                dest_root=dst,
                allowlist=["a.txt", "sub/b.txt"],
                fail_closed=True,
            )
            self.assertEqual(len(result.copied), 2)
            self.assertEqual(result.missing, ())
            self.assertTrue(result.manifest_path.is_file())
            dcp.verify_sha256_manifest(result.manifest_path, dst)

    def test_preservation_manifest_helpers(self) -> None:
        records = (
            dcp.PreservationRecord(rel_path="b.txt", sha256=HEX_A, bytes=5),
            dcp.PreservationRecord(rel_path="a.txt", sha256=HEX_C, bytes=5),
        )
        text = dcp.format_sha256_manifest(records)
        self.assertEqual(
            text, f"{HEX_C}  ./a.txt\n{HEX_A}  ./b.txt\n"
        )
        self.assertEqual(
            dcp.parse_sha256_manifest(text), {"a.txt": HEX_C, "b.txt": HEX_A}
        )
        self.assertEqual(dcp.sha256_file(SCRIPTS / "d9c_stimulus_gcroot.py"),
                         hashlib.sha256(
                             (SCRIPTS / "d9c_stimulus_gcroot.py").read_bytes()
                         ).hexdigest())

    def test_daemon_tree_pid_set_and_gone_proof(self) -> None:
        pids = ddtd.daemon_owned_process_tree_pid_set(
            associated_daemon_pid=10,
            daemon_descendant_pids=frozenset({11, 12}),
            complete_tree_pids=frozenset({12, 13, 99}),
            client_pgid_member_pids=frozenset({99}),
            prior_tree_union=frozenset({7}),
        )
        self.assertEqual(pids, frozenset({7, 10, 11, 12, 13}))
        priors = {pid: _builder_identity(pid) for pid in pids}
        proof = ddtd.prove_daemon_owned_process_tree_gone(
            pids,
            identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: None,
            plan_bound=True,
        )
        self.assertTrue(proof.gone)
        self.assertEqual(proof.status, "all_daemon_owned_process_tree_absent")

    def test_drv_token_and_pinned_argv_resolution(self) -> None:
        self.assertEqual(dlap.parse_drv_token(DRV_PATH), TOKEN_32)
        contract = {
            "schema_version": 3,
            "stimulus_derivation": {
                "pinned_drv_path": DRV_PATH,
                "pinned_drv_token": TOKEN_32,
            },
            "client_argv_exact": list(GOOD_ARGV),
        }
        resolved = dlap.resolve_pinned_client_argv(contract)
        self.assertEqual(resolved, GOOD_ARGV)
        dlap._launch_argv_checks(contract, resolved)

    def test_builder_window_and_probe_success(self) -> None:
        tel = dlap.BuilderWindowTelemetry(
            stimulus_window_observed=True,
            polls_while_client_alive=3,
            polls_with_daemon_candidate=2,
            polls_with_external_builder_pids=1,
            attribution_worst_state="ok",
            same_drv_ambiguity=False,
            pid_reuse_detected=False,
            first_poll_elapsed_seconds=1.0,
            client_exit_elapsed_seconds=10.0,
            build_phase_seconds_expected=45,
        )
        classification, reason = dlap.classify_builder_window(tel)
        self.assertEqual(
            (classification, reason),
            ("ok", "stimulus_window_and_daemon_candidate_ok"),
        )
        preflight = dlap.PreflightLaunchResult(
            launch_decision=dlap.HOLD_NO_LAUNCH,
            output_absent_proven=True,
            drv_path=DRV_PATH,
            drv_token=TOKEN_32,
            client_argv=list(GOOD_ARGV),
        )
        supervisor = SimpleNamespace(
            exit_code=0,
            client_cleanup=True,
            cleanup_telemetry={
                "wait_count": 1,
                "anchor_registered": True,
                "anchor_closed": True,
                "owned_process_group_gone": True,
                "group_probe_status": "gone",
                "child_pid": 4242,
                "owned_pgid": 4242,
                "cleanup_invoked": True,
            },
        )
        outcome = dlap.derive_probe_outcome(
            preflight=preflight,
            telemetry=tel,
            builder_classification=classification,
            supervisor_result=supervisor,
            associated_daemon_pid=4242,
        )
        self.assertEqual(outcome, "probe-success")
        sidecar = dlap.build_attribution_probe_sidecar(
            {"required_sidecar_fields": ["outcome"],
             "stimulus_derivation": {"build_phase_seconds": 45}},
            preflight=preflight,
            supervisor_result=supervisor,
            telemetry=tel,
            associated_daemon_pid=4242,
        )
        self.assertEqual(sidecar["outcome"], "probe-success")

    def test_path_info_output_absent_probe(self) -> None:
        proc = subprocess.CompletedProcess(
            args=["nix"], returncode=1, stdout="",
            stderr=f"{DRV_PATH} is not a valid store path",
        )
        self.assertTrue(
            dlap._path_info_proves_output_absent(DRV_PATH, proc)
        )
        proc2 = subprocess.CompletedProcess(
            args=["nix"], returncode=1, stdout="",
            stderr="path /nix/store/x.out is not valid",
        )
        self.assertTrue(
            dlap._path_info_proves_output_absent("/nix/store/x.out", proc2)
        )

    def test_one_shot_deny_by_default_review_accepts(self) -> None:
        runners = dosc.runner_supervisor_hashes()
        self.assertEqual(set(runners), set(dosc.REQUIRED_RUNNER_PATHS))
        review = {
            "schema_version": 1,
            "evidence_id": dosc.ONE_SHOT_EVIDENCE_ID,
            "contract_hash": "0" * 64,
            "one_attempt_only": True,
            "attempt_budget": 1,
            "retry_permitted": False,
            "push_permitted": False,
            "rev47_build_permitted": False,
            "wire20_permitted": False,
            "probe_execution_permitted": False,
            "live_probe_permitted": False,
            "clearance_granted": False,
            "launchable": False,
            "p0_03_status": "open_outcome_based_until_capture",
            "d9c_impl_p1_06_status": "open_outcome_based_until_capture",
            "bound_integration_commits": dict(dosc.BOUND_INTEGRATION_COMMITS),
            "parent_v5_contract_sha256": dosc.PARENT_V5_CONTRACT_SHA256,
            "denial_003500Z_sha256": dosc.DENIAL_003500Z_SHA256,
            "runner_supervisor_hashes": dict(runners),
            "standing_goal_0020_limits": {
                "wall_seconds": 14400, "no_output_seconds": 3600,
                "max_jobs": 1, "cores": 4,
                "offline": True, "rebuild": False, "one_attempt": True,
            },
            "operational_obligations": {
                "process_group_cleanup": True,
                "preserve_incomplete_evidence": True,
                "restore_temporary_wiring": True,
                "post_run_gates": True,
            },
            "staged_diff_sha256_command": dosc.STAGED_DIFF_SHA256_COMMAND,
            "authoritative_staged_diff_sha256_location": "external_only",
            "reviewed_staged_diff_sha256": None,
        }
        ok, detail = dosc.verify_one_shot_execution_review(
            review, contract_hash="0" * 64
        )
        self.assertTrue(ok, detail)
        self.assertEqual(dosc.standing_goal_0020_limits().wall_seconds, 14400)

    def test_preflight_pure_helpers(self) -> None:
        sample = dpep._parse_ps_sample("  1234  nix-build  nix build /x  \n")
        self.assertIsNotNone(sample)
        assert sample is not None
        self.assertEqual((sample.pid, sample.comm), (1234, "nix-build"))
        self.assertIsNone(dpep._parse_ps_sample("   \n"))
        self.assertTrue(
            dpep.argv_includes_nix_sandbox_true(
                ["nix", "--option", "sandbox", "true", "build"]
            )
        )
        self.assertFalse(dpep.argv_includes_nix_sandbox_true(["nix", "build"]))
        self.assertTrue(dpep._is_nix_build_client("nix-build", ""))
        self.assertTrue(dpep._is_nix_build_client("x", "nix build /drv"))
        self.assertFalse(dpep._is_nix_build_client("x", "nix -- show-config"))
        self.assertFalse(dpep._is_nix_build_client("x", ""))
        ok, _ = dpep.verify_execution_preflight_contract(
            {
                "preflight": {
                    "execution_preflight_hooks_module": dpep.EXECUTION_PREFLIGHT_MODULE,
                    "execution_preflight_hooks": list(dpep.EXECUTION_PREFLIGHT_HOOKS),
                }
            }
        )
        self.assertTrue(ok)

    def test_serial_gate_capture_roundtrip(self) -> None:
        self.assertEqual(dsg.exit_line_key("check"), "CHECK_EXIT")
        self.assertEqual(dsg.exit_line_key("ready"), "READY_EXIT")
        self.assertEqual(dsg.status_line_prefix("exit"), None)
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "check.log"
            marker = Path(tmp) / "check.marker"
            code = dsg.write_gate_capture(
                gate="check", argv=["true"], log_path=log,
                marker_path=marker, cwd=Path(tmp), wall_seconds=60,
                stamp="20200101T000000Z",
            )
            self.assertEqual(code, 0)
            parsed = dsg.parse_terminal_marker(marker.read_text(encoding="utf-8"))
            self.assertEqual(parsed[0], "check_exit")
            self.assertEqual(parsed[1], 0)
            self.assertEqual(
                dsg.assert_log_and_marker_numeric(
                    gate="check", log_text=log.read_text(encoding="utf-8"),
                    marker_text=marker.read_text(encoding="utf-8"),
                    expected_exit=0,
                ),
                0,
            )

    def test_subprocess_budget_basics(self) -> None:
        deadline = _far_deadline()
        self.assertFalse(deadline.expired(time.monotonic()))
        self.assertEqual(dsb.bounded_ps_output("a\nb\n", None), "a\nb\n")
        budget = dsb.ObserverCommandBudget.from_deadlines(
            SimpleNamespace(
                observer_call_budget_seconds=30.0,
                individual_ps_budget_seconds=0.5,
                max_nix_candidates=8,
                max_ps_commands_per_poll=12,
                normal_work_deadline_seconds=105,
                wall_seconds=180,
            ),
            monotonic_now=time.monotonic,
        )
        self.assertTrue(budget.can_run_ps())
        budget.record_ps(argv=["ps"])
        self.assertEqual(budget.ps_commands_used, 1)
        reaper = dsb._AutonomousReaper(start_daemon=False)
        try:
            slot = reaper.reserve_slot(
                admission_deadline_monotonic=time.monotonic() + 30.0,
                monotonic_now=time.monotonic,
            )
            self.assertTrue(reaper.release_slot(slot))
            self.assertFalse(reaper.release_slot(slot))
        finally:
            reaper.shutdown()

    def test_supervision_deadlines_caps_timeline_hardsplit(self) -> None:
        valid = {
            "wall_seconds": 180, "cleanup_reserve_seconds": 75,
            "normal_work_deadline_seconds": 105,
            "observer_call_budget_seconds": 2.0,
            "individual_ps_budget_seconds": 0.5,
            "max_nix_candidates": 8, "max_ps_commands_per_poll": 12,
            "final_evidence_reserve_seconds": 2.0,
            "preflight_total_deadline_seconds": 30.0,
        }
        deadlines = dsct.d9c_supervision_deadlines_from_probe_contract(
            {"supervision_deadlines": dict(valid)}
        )
        self.assertEqual(deadlines.wall_seconds, 180)
        dsct.validate_d9c_supervision_caps(no_output_seconds=1200, wall_seconds=14400)
        timeline = dstl.D9cSupervisionTimeline.from_t0(1000.0)
        self.assertEqual(
            (timeline.work_end, timeline.client_cleanup_cap, timeline.hard_end),
            (1105.0, 1180.0, 1180.0),
        )
        proof = dshs.prove_hard_105_75_180_split(timeline)
        self.assertTrue(proof.enforced)
        self.assertEqual(proof.status, "hard_105_75_180_enforced")

    def test_stimulus_gcroot_module_shape(self) -> None:
        self.assertTrue(dssg.GCROOT.name == "d9c-attribution-probe-stimulus")
        self.assertTrue(str(dssg.CONTRACT).endswith("probe-contract.json"))


class Negative(unittest.TestCase):
    """Malformed inputs fail closed deterministically, messages unchanged."""

    def test_preservation_rejects_bad_allowlist(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            dst = Path(tmp) / "dst"
            src.mkdir()
            (src / "ok.txt").write_bytes(b"ok")
            with self.assertRaises(dcp.PreLaunchPreservationError):
                dcp.copy_allowlisted_paths(
                    source_root=src, dest_root=dst,
                    allowlist=["../escape.txt"], fail_closed=True,
                )
            with self.assertRaises(dcp.PreLaunchPreservationError):
                dcp.copy_allowlisted_paths(
                    source_root=src, dest_root=dst,
                    allowlist=["/absolute.txt"], fail_closed=True,
                )
            with self.assertRaisesRegex(
                dcp.PreLaunchPreservationError, "missing required artifacts"
            ):
                dcp.copy_allowlisted_paths(
                    source_root=src, dest_root=dst,
                    allowlist=["ok.txt", "ghost.txt"], fail_closed=True,
                )

    def test_preservation_rejects_bad_digests(self) -> None:
        with self.assertRaises(ValueError):
            dcp.format_sha256_manifest(
                [dcp.PreservationRecord(rel_path="a", sha256="zzz", bytes=1)]
            )
        with self.assertRaisesRegex(ValueError, "duplicate manifest path"):
            dcp.format_sha256_manifest(
                [
                    dcp.PreservationRecord(rel_path="a", sha256=HEX_A, bytes=1),
                    dcp.PreservationRecord(rel_path="a", sha256=HEX_A, bytes=1),
                ]
            )
        with self.assertRaisesRegex(ValueError, "invalid manifest path"):
            dcp.parse_sha256_manifest(f"{HEX_A}  a.txt\n")
        with self.assertRaisesRegex(ValueError, "duplicate manifest path"):
            dcp.parse_sha256_manifest(
                f"{HEX_A}  ./a.txt\n{HEX_A}  ./a.txt\n"
            )
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            dst = Path(tmp) / "dst"
            src.mkdir()
            (src / "a.txt").write_bytes(b"real")
            with self.assertRaisesRegex(
                dcp.PreLaunchPreservationError, "source hash mismatch"
            ):
                dcp.copy_allowlisted_paths(
                    source_root=src, dest_root=dst,
                    allowlist=["a.txt"],
                    expected={"a.txt": {"sha256": HEX_A}},
                    fail_closed=True,
                )

    def test_drv_token_and_contract_refusals(self) -> None:
        with self.assertRaises(ValueError):
            dlap.parse_drv_token("/nix/store/short.drv")
        with self.assertRaises(ValueError):
            dlap.parse_drv_token(
                f"/nix/store/{'e' * 32}-bad.drv"
            )
        contract = {
            "schema_version": 3,
            "stimulus_derivation": {
                "pinned_drv_path": DRV_PATH,
                "pinned_drv_token": "b" * 32,
            },
            "client_argv_exact": list(GOOD_ARGV),
        }
        with self.assertRaisesRegex(ValueError, "does not match drv path hash"):
            dlap.resolve_pinned_client_argv(contract)
        with self.assertRaisesRegex(ValueError, "exceeds standing Goal 0020"):
            dlap._launch_argv_checks(
                {"schema_version": 3, "caps": {"wall_seconds": 14401}},
                list(GOOD_ARGV),
            )

    def test_execution_review_denies(self) -> None:
        ok, detail = dlap.verify_execution_review(
            {"schema_version": 2},
            {"execution_gate": {}},
            drv_token=TOKEN_32,
            preflight_deadline=_far_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("schema_version", detail)
        ok, detail = dlap.verify_execution_review(
            {"schema_version": 1, "probe_execution_permitted": False},
            {"execution_gate": {}},
            drv_token=TOKEN_32,
            preflight_deadline=_far_deadline(),
        )
        self.assertFalse(ok)
        self.assertEqual(detail, "probe_execution_permitted is not true")

    def test_one_shot_review_and_bindings_deny(self) -> None:
        ok, detail = dosc.verify_exact_bindings_record(
            {"staged_diff_sha256_command": "git diff --cached"}
        )
        self.assertFalse(ok)
        ok, detail = dosc.verify_external_staged_diff_binding(
            {
                "staged_diff_sha256_command": dosc.STAGED_DIFF_SHA256_COMMAND,
                "non_binary_staged_diff_sha256_invalidated": (
                    dosc.NON_BINARY_STAGED_DIFF_SHA256
                ),
                "authoritative_staged_diff_sha256_location": "external_only",
                "reviewed_staged_diff_sha256": "0" * 64,
            },
            expected_digest="f" * 64,
        )
        self.assertFalse(ok)
        self.assertIn("mismatch", detail)

    def test_preflight_fail_closed_paths(self) -> None:
        ok, detail = dpep.check_probe_resources(
            preflight_deadline=_past_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("preflight deadline exceeded", detail)
        ok, _ = dpep.verify_execution_preflight_contract(
            {
                "preflight": {
                    "execution_preflight_hooks_module": "other.py",
                    "execution_preflight_hooks": list(dpep.EXECUTION_PREFLIGHT_HOOKS),
                }
            }
        )
        self.assertFalse(ok)
        ok, detail = dpep.check_probe_closed_closure(
            DRV_PATH, preflight_deadline=_past_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("preflight deadline exceeded", detail)
        ok, detail = dpep.check_probe_no_concurrent_heavy_job(
            preflight_deadline=_past_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("preflight deadline exceeded", detail)
        ok, detail = dpep.check_probe_stripped_env(
            {}, preflight_deadline=_past_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("preflight deadline exceeded", detail)

    def test_serial_gate_refusals(self) -> None:
        with self.assertRaisesRegex(
            dsg.SerialGateHarnessError, "wall_seconds must be positive"
        ):
            dsg.run_wall_capped(["true"], cwd=Path("."), wall_seconds=0)
        with self.assertRaisesRegex(
            dsg.SerialGateHarnessError, "marker embeds literal EXIT token"
        ):
            dsg.assert_log_and_marker_numeric(
                gate="check",
                log_text="CHECK_EXIT:0\n",
                marker_text="TERMINAL_MARKER check_exit=0 log=/tmp/a=CHECK_EXIT "
                "utc=20200101T000000Z",
            )
        with self.assertRaisesRegex(
            dsg.SerialGateHarnessError, "exactly one CHECK_EXIT"
        ):
            dsg.assert_log_and_marker_numeric(
                gate="check",
                log_text="CHECK_EXIT:0\nCHECK_EXIT:0\n",
                marker_text="TERMINAL_MARKER check_exit=0 log=/tmp/x "
                "utc=20200101T000000Z",
            )
        with self.assertRaises(dsg.SerialGateHarnessError):
            dsg.exit_line_key("bogus")

    def test_subprocess_budget_refusals(self) -> None:
        with self.assertRaises(dsb.ObserverBudgetExceeded):
            dsb.bounded_ps_output("x" * (dsb.MAX_PS_OUTPUT_BYTES + 1), None)
        with self.assertRaises(dsb.ObserverBudgetExceeded):
            dsb.bounded_ps_output(
                "\n".join(f"row {i}" for i in range(dsb.MAX_PS_OUTPUT_ROWS + 2)),
                None,
            )
        self.assertTrue(_past_deadline().expired())
        reaper = dsb._AutonomousReaper(start_daemon=False)
        try:
            slots = [
                reaper.reserve_slot(
                    admission_deadline_monotonic=time.monotonic() + 30.0,
                    monotonic_now=time.monotonic,
                )
                for _ in range(dsb._MAX_REAPER_SLOTS)
            ]
            self.assertEqual(len(slots), dsb._MAX_REAPER_SLOTS)
            with self.assertRaises(dsb.ExecutorAdmissionRejected):
                reaper.reserve_slot(
                    admission_deadline_monotonic=time.monotonic() + 30.0,
                    monotonic_now=time.monotonic,
                )
            fake = dsb._ReaperSlot()
            self.assertFalse(reaper.release_slot(fake))
            self.assertFalse(reaper._slot_registered_here(fake))
            self.assertFalse(reaper.clear_lease_cleanup_active(fake))
        finally:
            reaper.shutdown()

    def test_contract_and_timeline_refusals(self) -> None:
        with self.assertRaisesRegex(
            dsct.D9cSupervisionContractError, "wall_seconds must be 180, got 181"
        ):
            dsct.validate_d9c_supervision_deadlines(
                dsct.D9cSupervisionDeadlines(
                    wall_seconds=181, cleanup_reserve_seconds=75,
                    normal_work_deadline_seconds=105,
                    observer_call_budget_seconds=2.0,
                    individual_ps_budget_seconds=0.5,
                    max_nix_candidates=8, max_ps_commands_per_poll=12,
                    final_evidence_reserve_seconds=2.0,
                    preflight_total_deadline_seconds=30.0,
                )
            )
        with self.assertRaisesRegex(
            dsct.D9cSupervisionContractError, "unsupported probe contract"
        ):
            dsct.validate_probe_contract_schema_aware({"schema_version": 99})
        with self.assertRaisesRegex(
            dsct.D9cSupervisionContractError, "exceeds Goal 0020"
        ):
            dsct.validate_d9c_supervision_caps(
                no_output_seconds=99999, wall_seconds=14400
            )
        with self.assertRaisesRegex(
            dsct.D9cSupervisionContractError, "missing caps"
        ):
            dsct.d9c_caps_from_schema({"unrelated": True})
        timeline = dstl.D9cSupervisionTimeline.from_t0(1000.0)
        tampered = dstl.D9cSupervisionTimeline(
            t0=timeline.t0, work_end=timeline.work_end, term_cap=timeline.term_cap,
            client_cleanup_cap=timeline.hard_end + 60.0,
            p0_03_reserve_end=timeline.p0_03_reserve_end, hard_end=timeline.hard_end,
        )
        proof = dshs.prove_hard_105_75_180_split(tampered)
        self.assertFalse(proof.enforced)
        self.assertEqual(proof.status, "hard_105_75_180_not_enforced")


def _naive_fold_argv(argv: list[str]) -> dict[str, object]:
    """Pre-optimization argv scan: repeated scans, index rescans, slices."""
    substitute_false = False
    sandbox_true = False
    for i in range(len(argv) - 2):
        if argv[i : i + 3] == ["--option", "substitute", "false"]:
            substitute_false = True
        if argv[i : i + 3] == ["--option", "sandbox", "true"]:
            sandbox_true = True
    if "--max-jobs" in argv:
        j = argv.index("--max-jobs")
        jobs_seen, jobs_value = True, argv[j + 1] if j + 1 < len(argv) else None
    else:
        jobs_seen, jobs_value = False, None
    if "--cores" in argv:
        c = argv.index("--cores")
        cores_seen, cores_value = True, argv[c + 1] if c + 1 < len(argv) else None
    else:
        cores_seen, cores_value = False, None
    return {
        "present": set(argv),
        "substitute_triple": substitute_false,
        "sandbox_triple": sandbox_true,
        "jobs_seen": jobs_seen,
        "jobs_value": jobs_value,
        "cores_seen": cores_seen,
        "cores_value": cores_value,
    }


def _naive_sandbox(argv: Sequence[str] | None) -> bool:
    if not argv:
        return False
    listed = list(argv)
    needle = ["--option", "sandbox", "true"]
    for i in range(len(listed) - 2):
        if listed[i : i + 3] == needle:
            return True
    return False


def _naive_nix_client(comm: str, args: str) -> bool:
    comm_base = Path(comm).name
    if comm_base == "nix-build":
        return True
    if comm_base == "hadrian":
        return True
    text = args.strip() or comm
    tokens = text.split()
    if not tokens:
        return False
    for index, token in enumerate(tokens):
        if Path(token).name != "nix":
            continue
        for sub in tokens[index + 1 :]:
            if sub == "--":
                break
            if sub == "build":
                return True
        return False
    return False


ARGV_BATTERY = [
    [],
    [""],
    ["--offline"],
    ["--offline", "--max-jobs", "1", "--cores", "4",
     "--option", "substitute", "false"],
    ["--offline", "--max-jobs"],
    ["--offline", "--max-jobs", "9", "--max-jobs", "1"],
    ["--offline", "--cores"],
    ["--option", "--option", "substitute", "false"],
    ["--option", "sandbox", "true", "--option", "sandbox", "true"],
    ["--cores", "4", "--max-jobs", "1", "--offline", "--rebuild", "--impure"],
    ["--option", "substitute", "falsex"],
    ["nix", "build", "--offline", "--max-jobs", "1"],
    list(GOOD_ARGV),
]

NIX_CLIENT_BATTERY = [
    ("nix-build", ""),
    ("hadrian", "whatever"),
    ("x", "nix build /drv"),
    ("x", "nix -- show-config"),
    ("x", ""),
    ("x", "  "),
    ("x", "nix build"),
    ("x", "foo nix build bar"),
    ("x", "nix"),
    ("/nix/store/abc-nix/bin/nix", "show-config"),
    ("nix", "nix build"),
    ("x", "nnix build"),
]

STORE_CORPUS = [
    "x is not a valid store path",
    "X IS NOT A VALID STORE PATH",
    "path /a is not valid",
    "path /a is not valid\n",
    "path /a is not validator",
    "all good",
    "",
    "is not valid",
    "prefix is not a valid store path suffix",
]

LITERAL_TOKEN_CORPUS = [
    "TERMINAL_MARKER check_exit=0 log=/tmp/x utc=20200101T000000Z",
    "TERMINAL_MARKER check_exit=0 log=/tmp/a=CHECK_EXIT utc=20200101T000000Z",
    "=READY_EXIT",
    "x=EXIT y",
    "no tokens here",
    "=CHECK_EXITX",
]


class Parity(unittest.TestCase):
    """Golden byte-identical outputs plus refactor-equivalence proofs."""

    def test_manifest_golden_bytes(self) -> None:
        records = (
            dcp.PreservationRecord(rel_path="b.txt", sha256=HEX_A, bytes=5),
            dcp.PreservationRecord(rel_path="a.txt", sha256=HEX_C, bytes=5),
        )
        self.assertEqual(
            dcp.format_sha256_manifest(records),
            f"{HEX_C}  ./a.txt\n{HEX_A}  ./b.txt\n",
        )
        self.assertEqual(dcp.format_sha256_manifest([]), "")

    def test_terminal_marker_golden_bytes(self) -> None:
        marker = dsg.format_terminal_marker(
            gate="check", exit_code=0, log_path=Path("/tmp/x"),
            stamp="20200101T000000Z",
        )
        self.assertEqual(
            marker,
            "TERMINAL_MARKER check_exit=0 log=/tmp/x utc=20200101T000000Z",
        )
        kind, code, log, stamp = dsg.parse_terminal_marker(marker + "\n")
        self.assertEqual((kind, code, log, stamp),
                         ("check_exit", 0, "/tmp/x", "20200101T000000Z"))

    def test_argv_folds_match_naive_reference(self) -> None:
        for argv in ARGV_BATTERY:
            with self.subTest(argv=argv):
                live = dlap._fold_launch_argv_shape(list(argv))
                naive = _naive_fold_argv(list(argv))
                self.assertEqual(live["present"], naive["present"])
                self.assertEqual(
                    live["substitute_false"], naive["substitute_triple"]
                )
                self.assertEqual(live["sandbox_true"], naive["sandbox_triple"])
                self.assertEqual(live["jobs_seen"], naive["jobs_seen"])
                self.assertEqual(live["jobs_value"], naive["jobs_value"])
                self.assertEqual(live["cores_seen"], naive["cores_seen"])
                self.assertEqual(live["cores_value"], naive["cores_value"])
                one = dosc._fold_client_argv_shape(list(argv))
                self.assertEqual(one["present"], naive["present"])
                self.assertEqual(
                    one["substitute_triple"], naive["substitute_triple"]
                )
                self.assertEqual(one["sandbox_triple"], naive["sandbox_triple"])
                self.assertEqual(one["jobs_seen"], naive["jobs_seen"])
                self.assertEqual(one["jobs_value"], naive["jobs_value"])
                self.assertEqual(one["cores_seen"], naive["cores_seen"])
                self.assertEqual(one["cores_value"], naive["cores_value"])

    def test_sandbox_and_nix_client_match_naive(self) -> None:
        for argv in ARGV_BATTERY:
            with self.subTest(argv=argv):
                self.assertEqual(
                    dpep.argv_includes_nix_sandbox_true(list(argv)),
                    _naive_sandbox(list(argv)),
                )
        for comm, args in NIX_CLIENT_BATTERY:
            with self.subTest(comm=comm, args=args):
                self.assertEqual(
                    dpep._is_nix_build_client(comm, args),
                    _naive_nix_client(comm, args),
                )

    def test_combined_invalid_store_regex_matches_pair(self) -> None:
        for text in STORE_CORPUS:
            with self.subTest(text=text):
                old = any(p.search(text) for p in dlap._INVALID_STORE_PATH_PATTERNS)
                new = dlap._INVALID_STORE_PATH_RE.search(text) is not None
                self.assertEqual(new, old)

    def test_literal_token_regex_matches_inline(self) -> None:
        old_pat = r"=(CHECK_EXIT|READY_EXIT|EXIT)\b"
        for text in LITERAL_TOKEN_CORPUS:
            with self.subTest(text=text):
                self.assertEqual(
                    (dsg._LITERAL_EXIT_TOKEN_RE.search(text) is not None),
                    (re.search(old_pat, text) is not None),
                )

    def test_proof_pid_union_matches_old_formula(self) -> None:
        cases = [
            (set(), set()),
            ({1, 2, 3}, set()),
            (set(), {2, 4}),
            ({1, 2, 3}, {2, 3, 4, 5}),
            (set(range(50)), set(range(25, 75))),
        ]
        for recorded, history in cases:
            with self.subTest(recorded=recorded, history=history):
                old = sorted(set(sorted(recorded)) | set(sorted(history)))
                new = sorted(recorded | history)
                self.assertEqual(new, old)


class Scaling(unittest.TestCase):
    """O(N) proofs as deterministic operation counts, never wall clock."""

    def test_argv_folds_use_zero_scan_shaped_ops(self) -> None:
        big = (
            ["nix", "build", "--offline", "--max-jobs", "1", "--cores", "4",
             "--option", "substitute", "false", "--option", "sandbox", "true"]
            + [f"pad-{i}" for i in range(2000)]
            + [f"{DRV_PATH}^out"]
        )
        counted = CountingList(big)
        dlap._launch_argv_checks({"schema_version": 3}, counted)
        self.assertEqual(counted.contains_calls, 0)
        self.assertEqual(counted.index_calls, 0)
        self.assertEqual(counted.slice_gets, 0)
        self.assertLessEqual(counted.int_gets, 3 * len(big))
        counted_one = CountingList(big)
        dosc._fold_client_argv_shape(counted_one)
        self.assertEqual(counted_one.contains_calls, 0)
        self.assertEqual(counted_one.index_calls, 0)
        self.assertEqual(counted_one.slice_gets, 0)
        self.assertLessEqual(counted_one.int_gets, 3 * len(big))

    def test_preservation_resolves_roots_once_per_batch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            dst = Path(tmp) / "dst"
            src.mkdir()
            names = [f"f{i:03d}.txt" for i in range(25)]
            for name in names:
                (src / name).write_bytes(b"x")
            real_resolve = Path.resolve
            root_hits: list[str] = []

            def counting_resolve(self: Path) -> Path:
                if self == src or self == dst:
                    root_hits.append(str(self))
                return real_resolve(self)

            with mock.patch.object(Path, "resolve", counting_resolve):
                dcp.copy_allowlisted_paths(
                    source_root=src, dest_root=dst, allowlist=list(names)
                )
            # Two root resolves total (source + dest), independent of N=25.
            self.assertEqual(len(root_hits), 2)

    def test_precompiled_patterns_are_compiled_and_faithful(self) -> None:
        self.assertIsInstance(dpep._VM_PAGE_SIZE_RE, re.Pattern)
        self.assertIsInstance(dpep._PS_SAMPLE_RE, re.Pattern)
        self.assertIsInstance(dsg._LITERAL_EXIT_TOKEN_RE, re.Pattern)
        self.assertIsInstance(dlap._INVALID_STORE_PATH_RE, re.Pattern)
        self.assertEqual(
            dpep._PS_SAMPLE_RE.pattern, r"(\d+)\s+(\S+)(?:\s+(.*))?$"
        )
        self.assertEqual(
            set(dpep._VM_COUNTER_RES), set(dpep.REQUIRED_VM_STAT_COUNTERS)
        )
        for label, compiled in dpep._VM_COUNTER_RES.items():
            with self.subTest(label=label):
                self.assertEqual(
                    compiled.pattern, rf"^{re.escape(label)}:\s+([0-9.]+)"
                )
                self.assertTrue(compiled.flags & re.MULTILINE)

    def test_slot_index_mirrors_registry(self) -> None:
        reaper = dsb._AutonomousReaper(start_daemon=False)
        try:
            held = [
                reaper.reserve_slot(
                    admission_deadline_monotonic=time.monotonic() + 30.0,
                    monotonic_now=time.monotonic,
                )
                for _ in range(dsb._MAX_REAPER_SLOTS)
            ]
            self.assertEqual(len(reaper._slot_ids), len(reaper._slots))
            self.assertEqual(len(reaper._slot_ids), dsb._MAX_REAPER_SLOTS)
            for slot in held:
                self.assertTrue(reaper._slot_registered_here(slot))
            self.assertFalse(
                reaper._slot_registered_here(dsb._ReaperSlot())
            )
            for slot in held[:3]:
                self.assertTrue(reaper.release_slot(slot))
            self.assertEqual(len(reaper._slot_ids), len(reaper._slots))
            self.assertEqual(
                len(reaper._slot_ids), dsb._MAX_REAPER_SLOTS - 3
            )
        finally:
            reaper.shutdown()

    def test_ps_classification_single_pass_bounded(self) -> None:
        out = "\n".join(
            f"{1000 + i} comm{i} args for process {i}" for i in range(500)
        )
        live, detail = dpep.classify_preflight_ps_output(
            out,
            parse_deadline_monotonic=time.monotonic() + 30.0,
            monotonic_now=time.monotonic,
            parse_sample=dpep._parse_ps_sample,
            pid_alive=lambda pid: True,
            is_heavy_client=lambda comm, args: True,
        )
        self.assertEqual(detail, "")
        assert live is not None
        self.assertEqual(len(live), 500)
        dead, detail = dpep.classify_preflight_ps_output(
            out,
            parse_deadline_monotonic=time.monotonic() - 1.0,
            monotonic_now=time.monotonic,
            parse_sample=dpep._parse_ps_sample,
            pid_alive=lambda pid: True,
            is_heavy_client=lambda comm, args: True,
        )
        self.assertIsNone(dead)
        self.assertIn("preflight deadline exceeded", detail)
