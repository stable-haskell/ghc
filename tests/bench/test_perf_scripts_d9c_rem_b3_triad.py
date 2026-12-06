# SPDX-License-Identifier: Apache-2.0
"""PERFORMANCE SLICE triad (`perf/scripts-d9c-rem-b3`).

O(N) single-pass optimization of the remaining D9c supervision/daemon,
codec, runner, lease, and RCA worker harnesses under ``scripts/`` with
byte-identical CLI/JSON outputs, zero relaxed checks, and zero new flags:

- ``scripts/quiet_runner.py`` (hoisted ``_SANITIZE_RE``/``_ENV_EXACT_SET``;
  single ``relevant_env()`` snapshot in the failure packet replacing the
  per-key rescan; ``itertools.chain`` single pass over both warning deques),
- ``scripts/rca_worker.py`` (hoisted ``_FENCE_RE``; single-pass escalation
  field reads; per-job heuristic cache; one in-flight snapshot per sweep),
- ``scripts/process_sample_codec.py`` (``_HEX_DIGITS_SET`` O(1) membership;
  per-sample sha256 digest cache; single ``bindings.get`` per row),
- ``scripts/d9c_supervision_contract.py`` (ordered ``_DEADLINE_FIELDS``
  table single pass with identical missing-key order/messages),
- ``scripts/owned_process_group_lease.py`` (shared ``_parse_pid_set`` /
  ``_merge_identity_priors`` / ``_coerce_liveness``; top-level
  ``PidLiveness`` import; dead ``term_already_sent`` scan removed),
- ``scripts/d9c_daemon_disappearance.py`` (``_NO_SUCH_PROCESS_NEEDLES``
  single lowered scan; documented O(N) single proof pass),
- ``scripts/d9c_daemon_tree_disappearance.py`` (set-difference single pass),
- ``scripts/d9c_stimulus_gcroot.py`` (module-level nix argv constants),
- ``scripts/procgroup.py`` / ``scripts/d9c_supervision_timeline.py`` /
  ``scripts/d9c_supervision_hard_split.py`` (``_STREAM_NAMES`` single
  tuple; ``Note [B3 ...]`` O(1)/O(N) invariants; unchanged behavior),

regression: exact historical diagnostics — disappearance tri-state proofs
and statuses, tree pid-set membership, hard-split boundary verdicts,
timeline arithmetic, deadline/caps refusal strings and their order, codec
refusal strings, procgroup truncation/reap errors, quiet-runner usage
errors and exit codes, and RCA job-id/prompt/escalation behavior.

positive (+): valid inputs across every owned script — builder-set and
daemon-tree disappearance proofs, deadline validation, hard-split
enforcement, timeline boundaries, codec encode/decode roundtrips with
reference reuse, procgroup capture, quiet-runner success summaries,
lease pid-set/prior binding, RCA prompt/extract/escalate/sweep paths.

negative (-): malformed inputs fail closed deterministically — unbound/
empty plans, missing priors, live/reused/unverifiable PIDs, tampered
deadlines, unknown schemas, over-cap walls, empty contracts, bad codec
rows/digests/versions, oversized captures, wrapper misuse, invalid job
ids, and at-capacity sweeps — with the historical messages.

parity: structural equality against naive reference implementations
(tree-set filter, codec digest behavior, deadline conversion) and
byte-identical helper outputs (sanitizer vs ``re.sub``, env snapshot,
argv constants).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — one liveness probe per PID, one sha256 per distinct command per
sample, one heuristic load per job id, one in-flight snapshot per sweep,
one env scan per failure packet, and zero ``re.compile`` calls on the
steady-state parse paths.
"""
from __future__ import annotations

import io
import json
import os
import py_compile
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import d9c_daemon_disappearance as ddd
import d9c_daemon_tree_disappearance as ddtd
import d9c_stimulus_gcroot as dssg
import d9c_supervision_contract as dsct
import d9c_supervision_hard_split as dshs
import d9c_supervision_timeline as dstl
import owned_process_group_lease as opgl
import procgroup as pg
import process_sample_codec as psc
import quiet_runner as qr
import rca_worker as rca

OWNED_SOURCES = [
    SCRIPTS / "d9c_daemon_disappearance.py",
    SCRIPTS / "d9c_daemon_tree_disappearance.py",
    SCRIPTS / "d9c_stimulus_gcroot.py",
    SCRIPTS / "d9c_supervision_contract.py",
    SCRIPTS / "d9c_supervision_hard_split.py",
    SCRIPTS / "d9c_supervision_timeline.py",
    SCRIPTS / "owned_process_group_lease.py",
    SCRIPTS / "procgroup.py",
    SCRIPTS / "process_sample_codec.py",
    SCRIPTS / "quiet_runner.py",
    SCRIPTS / "rca_worker.py",
]

OWNED_BASENAMES = frozenset(p.name for p in OWNED_SOURCES)

GOOD_DEADLINES = {
    "wall_seconds": 180,
    "cleanup_reserve_seconds": 75,
    "normal_work_deadline_seconds": 105,
    "observer_call_budget_seconds": 2,
    "individual_ps_budget_seconds": 0.5,
    "max_nix_candidates": 8,
    "max_ps_commands_per_poll": 12,
    "final_evidence_reserve_seconds": 2,
    "preflight_total_deadline_seconds": 30,
}

GOOD_V3_CONTRACT = {
    "schema_version": 3,
    "execution_gate": {
        "required_execution_evidence_id":
            "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-execution-v3",
    },
    "supervision_enforcement": {
        "normal_work_deadline_enforced_via": "observer_clamping",
        "cleanup_reserve_seconds_status": "target_pending_p0_02",
        "final_evidence_reserve_seconds_status": "target_pending_p0_03",
        "wall_seconds_supervisor_check": True,
        "hard_105_75_180_split_enforced_by_supervisor": False,
    },
    "supervision_deadlines": dict(GOOD_DEADLINES),
}


def _builder_identity(pid: int,
                      lstart: str = "Mon Jan  1 00:00:00 2024") -> ddd.BuilderIdentity:
    return ddd.BuilderIdentity(pid=pid, lstart=lstart, uid=0, comm="nix")


def _all_absent_pids(pids: set[int]):
    def liveness(pid: int) -> ddd.PidLiveness:
        assert pid in pids
        return ddd.PidLiveness.ABSENT
    return liveness


class SliceHygiene(unittest.TestCase):
    def test_owned_files_scope_guard(self) -> None:
        self.assertEqual(OWNED_BASENAMES, frozenset({
            "d9c_daemon_disappearance.py",
            "d9c_daemon_tree_disappearance.py",
            "d9c_stimulus_gcroot.py",
            "d9c_supervision_contract.py",
            "d9c_supervision_hard_split.py",
            "d9c_supervision_timeline.py",
            "owned_process_group_lease.py",
            "procgroup.py",
            "process_sample_codec.py",
            "quiet_runner.py",
            "rca_worker.py",
        }))
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file())

    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        frozen = {
            "quiet_runner.py": {
                "--heartbeat-secs", "--no-heartbeat", "--show-warnings",
                "--tail-lines", "--log-dir", "--label",
            },
            "rca_worker.py": {
                "--id", "--repo", "--dry-run", "--force", "--limit",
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

    def test_git_status_clean_on_owned_paths(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True,
        )
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")

    def test_b3_notes_present(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertIn("Note [B3", src.read_text(encoding="utf-8"))


class Regression(unittest.TestCase):
    """Exact historical diagnostics and precedence, unchanged by the folds."""

    def test_disappearance_unbound_empty_missing(self) -> None:
        priors = {101: _builder_identity(101)}
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({101}), identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: priors[pid], plan_bound=False)
        self.assertIsNone(gone.gone)
        self.assertEqual(gone.status, "cancel_plan_unbound")
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset(), identity_priors={},
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: None, plan_bound=True)
        self.assertIsNone(gone.gone)
        self.assertEqual(gone.status, "cancel_plan_empty")
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({7, 8}), identity_priors={7: _builder_identity(7)},
            pid_liveness=lambda pid: ddd.PidLiveness.ABSENT,
            identity_of=lambda pid: None, plan_bound=True)
        self.assertFalse(gone.gone)
        self.assertEqual(gone.status, "missing_identity_priors")
        self.assertEqual(gone.still_present, (8,))

    def test_disappearance_live_reuse_unverifiable(self) -> None:
        priors = {11: _builder_identity(11), 12: _builder_identity(12)}
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}), identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ALIVE,
            identity_of=lambda pid: priors[pid], plan_bound=True)
        self.assertFalse(gone.gone)
        self.assertEqual(gone.status, "external_builder_still_present")
        self.assertEqual(gone.still_present, (11,))
        self.assertFalse(gone.pid_reuse_detected)
        other = ddd.BuilderIdentity(pid=12, lstart="Tue Jan  2 00:00:00 2024",
                                    uid=0, comm="nix")
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({12}), identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ALIVE,
            identity_of=lambda pid: other, plan_bound=True)
        self.assertFalse(gone.gone)
        self.assertEqual(gone.status, "pid_reuse_blocks_gone")
        self.assertTrue(gone.pid_reuse_detected)
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({11}), identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.UNVERIFIABLE,
            identity_of=lambda pid: priors[pid], plan_bound=True)
        self.assertIsNone(gone.gone)
        self.assertEqual(gone.status, "pid_liveness_unverifiable")
        self.assertEqual(gone.unverifiable_pids, (11,))

    def test_tree_pid_set_and_gone_status(self) -> None:
        got = ddtd.daemon_owned_process_tree_pid_set(
            associated_daemon_pid=100,
            daemon_descendant_pids={101, 102},
            complete_tree_pids=[100, 101, 102, 103, 900],
            client_pgid_member_pids={900},
            prior_tree_union={103},
        )
        self.assertEqual(got, frozenset({100, 101, 102, 103}))
        priors = {pid: _builder_identity(pid) for pid in (100, 101, 102, 103)}
        proof = ddtd.prove_daemon_owned_process_tree_gone(
            frozenset({100, 101}), identity_priors=priors,
            pid_liveness=_all_absent_pids({100, 101}),
            identity_of=lambda pid: priors[pid], plan_bound=True)
        self.assertTrue(proof.gone)
        self.assertEqual(proof.status, "all_daemon_owned_process_tree_absent")
        proof = ddtd.prove_daemon_owned_process_tree_gone(
            frozenset({100}), identity_priors={},
            pid_liveness=_all_absent_pids({100}),
            identity_of=lambda pid: None, plan_bound=True)
        self.assertFalse(proof.gone)
        self.assertEqual(proof.status, "missing_identity_priors")

    def test_hard_split_and_timeline_arithmetic(self) -> None:
        tl = dstl.D9cSupervisionTimeline.from_t0(1000.0)
        self.assertEqual((tl.work_end, tl.term_cap, tl.client_cleanup_cap,
                          tl.p0_03_reserve_end, tl.hard_end),
                         (1105.0, 1110.0, 1180.0, 1178.0, 1180.0))
        self.assertEqual(tl.term_deadline_for_entry(1000.0), 1005.0)
        self.assertEqual(tl.client_cleanup_deadline_for_entry(1000.0), 1015.0)
        self.assertEqual(tl.term_deadline_for_entry(1179.0), 1110.0)
        proof = dshs.prove_hard_105_75_180_split(tl)
        self.assertTrue(proof.enforced)
        self.assertEqual(proof.status, "hard_105_75_180_enforced")
        bad = dstl.D9cSupervisionTimeline(
            t0=1000.0, work_end=1106.0, term_cap=1111.0,
            client_cleanup_cap=1181.0, p0_03_reserve_end=1179.0,
            hard_end=1181.0)
        proof = dshs.prove_hard_105_75_180_split(bad)
        self.assertFalse(proof.enforced)
        self.assertEqual(proof.status, "hard_105_75_180_not_enforced")

    def test_deadline_refusal_order_and_messages(self) -> None:
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "explicit empty contract"):
            dsct.d9c_supervision_deadlines_from_probe_contract({})
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "missing supervision_deadlines$"):
            dsct.d9c_supervision_deadlines_from_probe_contract({"schema_version": 3})
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError,
                r"missing supervision_deadlines\.wall_seconds"):
            dsct.d9c_supervision_deadlines_from_probe_contract(
                {"supervision_deadlines": {}})
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError,
                r"wall_seconds must be 180, got 181"):
            bad = dict(GOOD_DEADLINES, wall_seconds=181)
            dsct.d9c_supervision_deadlines_from_probe_contract(
                {"supervision_deadlines": bad})
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError,
                r"unsupported probe contract schema_version: 9"):
            dsct.validate_probe_contract_schema_aware({"schema_version": 9})
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "missing execution_gate"):
            dsct.validate_d9c_supervision_enforcement({"schema_version": 3})
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "exceeds Goal 0020 hard cap 1200"):
            dsct.validate_d9c_supervision_caps(
                no_output_seconds=1201, wall_seconds=14400)
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "exceeds Goal 0020 hard cap 14400"):
            dsct.validate_d9c_supervision_caps(
                no_output_seconds=1200, wall_seconds=14401)

    def test_codec_refusals(self) -> None:
        state = psc.new_state()
        with self.assertRaisesRegex(
                psc.SampleCodecError,
                "reserved sample version field already present"):
            psc.encode_sample({"_process_sample_codec": 1, "processes": []}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "sample processes must be an array"):
            psc.encode_sample({"processes": {}}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "positive integer pid"):
            psc.encode_sample(
                {"processes": [{"pid": "x", "start": "s", "command": "c"}]}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "reserved command reference"):
            psc.encode_sample(
                {"processes": [{"pid": 1, "start": "s", "command": "c",
                                "_command_ref": "ab" * 32}]}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "unknown process sample codec version"):
            psc.decode_sample(
                {"_process_sample_codec": 2, "processes": []}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "both full command and reference"):
            psc.decode_sample(
                {"_process_sample_codec": 1, "processes": [
                    {"pid": 1, "start": "s", "command": "c",
                     "_command_ref": "ab" * 32}]}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "invalid command reference hash"):
            psc.decode_sample(
                {"_process_sample_codec": 1, "processes": [
                    {"pid": 1, "start": "s", "_command_ref": "zz"}]}, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "dangling command reference"):
            psc.decode_sample(
                {"_process_sample_codec": 1, "processes": [
                    {"pid": 9, "start": "s", "_command_ref": "ab" * 32}]}, state)

    def test_procgroup_truncation_and_reap_errors(self) -> None:
        big = "x" * (pg.MAX_CAPTURE_BYTES + 1)
        with self.assertRaisesRegex(
                pg.CaptureTruncatedError, "refusing silent clip"):
            pg._accept(big, text=True, stream="stdout")
        try:
            pg._accept(b"y" * (pg.MAX_CAPTURE_BYTES + 1),
                       text=False, stream="stderr", timed_out=True)
            self.fail("expected CaptureTruncatedError")
        except pg.CaptureTruncatedError as exc:
            self.assertTrue(exc.timed_out)
            self.assertEqual(exc.stream, "stderr")
        err = pg.ProcessGroupNotReapedError(4242)
        self.assertIn("4242", str(err))
        self.assertIn("not reaped within", str(err))

    def test_quiet_runner_misuse_errors(self) -> None:
        self.assertEqual(qr.main([]), 2)
        self.assertEqual(
            qr.main(["--heartbeat-secs", "0", "--no-heartbeat",
                     "--log-dir", "/tmp", "--", "true"]), 2)
        self.assertEqual(
            qr.main(["--tail-lines", "-1", "--log-dir", "/tmp",
                     "--", "true"]), 2)
        with self.assertRaises(SystemExit):
            qr.build_parser().parse_args(["--heartbeat-secs", "bogus"])

    def test_rca_job_id_and_extract_refusals(self) -> None:
        self.assertFalse(rca.valid_job_id(""))
        self.assertFalse(rca.valid_job_id("../escape"))
        self.assertFalse(rca.valid_job_id("a" * 81))
        self.assertTrue(rca.valid_job_id("job-1_2.3"))
        self.assertIsNone(rca.extract_agent_json("no json here"))
        self.assertIsNone(rca.extract_agent_json('{"unrelated": 1}'))
        res = rca.trigger_rca("../escape", ROOT)
        self.assertFalse(res["ok"])
        self.assertIn("invalid job id", res["error"])


class Positive(unittest.TestCase):
    """Valid general, boundary, and real-shape inputs (+)."""

    def test_disappearance_all_absent(self) -> None:
        pids = {21, 22, 23}
        priors = {pid: _builder_identity(pid) for pid in pids}
        proof = ddd.prove_recorded_external_builder_pids_gone(
            frozenset(pids), identity_priors=priors,
            pid_liveness=_all_absent_pids(pids),
            identity_of=lambda pid: priors[pid], plan_bound=True)
        self.assertTrue(proof.gone)
        self.assertEqual(proof.status,
                         "all_recorded_daemon_owned_builders_absent")
        self.assertFalse(proof.pid_reuse_detected)
        self.assertEqual(proof.still_present, ())
        self.assertEqual(proof.unverifiable_pids, ())
        self.assertEqual(ddd.proof_pid_set(
            recorded_identity_pids={21, 22},
            observer_history_pids={22, 23}), frozenset({21, 22, 23}))

    def test_tree_pid_set_boundaries(self) -> None:
        self.assertEqual(ddtd.daemon_owned_process_tree_pid_set(
            associated_daemon_pid=None, daemon_descendant_pids=set(),
            complete_tree_pids=[], client_pgid_member_pids=set(),
            prior_tree_union=None), frozenset())
        self.assertEqual(ddtd.daemon_owned_process_tree_pid_set(
            associated_daemon_pid="200", daemon_descendant_pids=["201"],
            complete_tree_pids=["202"], client_pgid_member_pids=[],
            prior_tree_union=None), frozenset({200, 201, 202}))

    def test_deadlines_valid_contract(self) -> None:
        deadlines = dsct.d9c_supervision_deadlines_from_probe_contract(
            {"supervision_deadlines": dict(GOOD_DEADLINES)})
        self.assertEqual(deadlines.wall_seconds, 180)
        self.assertEqual(deadlines.cleanup_reserve_seconds, 75)
        self.assertEqual(deadlines.normal_work_deadline_seconds, 105)
        self.assertEqual(deadlines.observer_call_budget_seconds, 2)
        self.assertEqual(deadlines.individual_ps_budget_seconds, 0.5)
        self.assertEqual(deadlines.max_nix_candidates, 8)
        self.assertEqual(deadlines.max_ps_commands_per_poll, 12)
        self.assertEqual(deadlines.final_evidence_reserve_seconds, 2)
        self.assertEqual(deadlines.preflight_total_deadline_seconds, 30)
        dsct.validate_d9c_supervision_enforcement(dict(GOOD_V3_CONTRACT))
        dsct.validate_d9c_supervision_caps(
            no_output_seconds=1200, wall_seconds=14400)
        self.assertEqual(dsct.effective_d9c_no_output_seconds(7), 7)
        if dsct.LAUNCH_CONTRACT_SCHEMA.is_file():
            self.assertEqual(dsct.effective_d9c_no_output_seconds(None),
                             dsct.d9c_caps_from_schema().no_output_seconds)
        self.assertEqual(
            dsct.d9c_supervision_deadlines_from_probe_contract(
                {"supervision_deadlines": dict(GOOD_DEADLINES),
                 "schema_version": 3}).wall_seconds, 180)

    def test_codec_encode_decode_roundtrip_with_refs(self) -> None:
        state = psc.new_state()
        sample = {"processes": [
            {"pid": 1, "start": "s1", "command": "nix-build"},
            {"pid": 2, "start": "s2", "command": "other"},
        ], "note": "kept"}
        encoded, state = psc.encode_sample(sample, state)
        self.assertEqual(encoded["_process_sample_codec"], 1)
        self.assertEqual(encoded["note"], "kept")
        self.assertEqual(sample["processes"][0]["command"], "nix-build")
        again = {"processes": [
            {"pid": 1, "start": "s1", "command": "nix-build"},
            {"pid": 2, "start": "s2", "command": "changed"},
        ]}
        encoded2, state = psc.encode_sample(again, state)
        ref_rows = [p for p in encoded2["processes"]]
        self.assertEqual(ref_rows[0]["_command_ref"],
                         psc._digest("nix-build"))
        self.assertNotIn("command", ref_rows[0])
        self.assertEqual(ref_rows[1]["command"], "changed")
        decoded, _ = psc.decode_sample(encoded2, state)
        self.assertEqual(decoded["processes"], again["processes"])
        legacy, _ = psc.decode_sample(sample, psc.new_state())
        self.assertEqual(legacy["processes"], sample["processes"])

    def test_procgroup_run_and_accept(self) -> None:
        self.assertEqual(pg._size("héllo"), len("héllo".encode("utf-8")))
        self.assertEqual(pg._size(b"abc"), 3)
        self.assertEqual(pg._size(None), 0)
        self.assertEqual(pg._accept("hi", text=True, stream="stdout"), "hi")
        self.assertEqual(pg._accept("hi", text=False, stream="stdout"),
                         b"hi")
        self.assertIsNone(pg._accept(None, text=True, stream="stdout"))
        done = pg.run([sys.executable, "-c", "pass"], timeout=30)
        self.assertEqual(done.returncode, 0)

    def test_quiet_runner_success_summary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out, err = io.StringIO(), io.StringIO()
            rc = qr.run_quiet(
                [sys.executable, "-c", "pass"], label="slice-probe",
                heartbeat_secs=10, no_heartbeat=True, show_warnings=False,
                tail_lines=5, log_dir=tmp, out=out, err=err)
            self.assertEqual(rc, 0)
            lines = out.getvalue().splitlines()
            self.assertEqual(len(lines), 1)
            self.assertTrue(lines[0].startswith("quiet-runner: ok"))
            self.assertEqual(qr._sanitize_label("a b!"), "a_b_")
            self.assertEqual(qr._sanitize_label(""), "run")

    def test_lease_pid_set_and_prior_binding(self) -> None:
        self.assertEqual(opgl._parse_pid_set([1, "2", "x", None, 3.7]),
                         {1, 2, 3})
        self.assertEqual(opgl._parse_pid_set({"a": 1}), set())
        ident = _builder_identity(5)
        merged = opgl._merge_identity_priors(
            {5: ident},
            {"6": {"pid": 6, "lstart": "s", "uid": 0, "comm": "nix"},
             "bad": {"pid": "x"}, 7: "notmapping"})
        self.assertEqual(set(merged), {5, 6})
        self.assertEqual(merged[6].pid, 6)
        as_live = opgl._coerce_liveness(lambda pid: "weird")
        self.assertEqual(as_live(1), ddd.PidLiveness.UNVERIFIABLE)
        as_live2 = opgl._coerce_liveness(
            lambda pid: ddd.PidLiveness.ALIVE)
        self.assertEqual(as_live2(1), ddd.PidLiveness.ALIVE)
        lease = opgl.OwnedProcessGroupLease.__new__(
            opgl.OwnedProcessGroupLease)
        lease.record_external_builders_from_cancel_plan(None)
        self.assertEqual(lease.daemon_builder_binding_state, "unbound")
        lease.record_external_builders_from_cancel_plan(
            {"plan_bound": True, "external_pids": [31],
             "external_pids_observer_history_union": [32],
             "external_identity_priors": {
                 "31": {"pid": 31, "lstart": "s", "uid": 0,
                        "comm": "nix"}}})
        self.assertEqual(lease.daemon_builder_binding_state, "bound")
        self.assertEqual(lease.recorded_external_builder_pids,
                         frozenset({31, 32}))
        lease.record_daemon_tree_from_binding(
            {"plan_bound": True, "tree_pids": [41],
             "tree_identity_priors": {
                 "41": {"pid": 41, "lstart": "s", "uid": 0,
                        "comm": "nix"}}})
        self.assertEqual(lease.daemon_tree_binding_state, "bound")
        self.assertEqual(lease.recorded_daemon_owned_tree_pids,
                         frozenset({41}))
        lease.record_daemon_tree_from_binding(None)
        self.assertEqual(lease.daemon_tree_binding_state, "unbound")

    def test_rca_prompt_extract_escalate(self) -> None:
        prompt = rca.build_prompt(
            "job-1", "tail",
            {"category": "timeout", "severity": "error",
             "summary": "slow"}, ROOT)
        self.assertIn("job-1", prompt)
        self.assertIn("timeout", prompt)
        fenced = ("noise\n```json\n"
                  '{"category": "timeout", "summary": "s", '
                  '"likely_files": ["a/b.py"], "suggested_fix": "f", '
                  '"prevention": "p"}\n```\ntail')
        data = rca.extract_agent_json(fenced)
        self.assertIsNotNone(data)
        assert data is not None
        self.assertEqual(data["category"], "timeout")
        self.assertEqual(data["likely_files"], ["a/b.py"])
        esc, reason = rca.should_escalate_to_neon(
            {"needs_senior_rca": True})
        self.assertTrue(esc)
        self.assertEqual(reason, "muse flagged needs_senior_rca")
        esc, _ = rca.should_escalate_to_neon({"confidence": "high"})
        self.assertFalse(esc)

    def test_stimulus_argv_constants(self) -> None:
        self.assertEqual(list(dssg._NIX_EVAL_ARGV),
                         ["nix", "eval", "--raw",
                          ".#d9c-attribution-probe-stimulus.drvPath"])
        self.assertEqual(list(dssg._NIX_BUILD_ARGV_PREFIX),
                         ["nix", "--extra-experimental-features",
                          "nix-command", "build", "--out-link"])
        self.assertEqual(list(dssg._NIX_STORE_ROOTS_ARGV_PREFIX),
                         ["nix-store", "-q", "--roots"])


class NegativeExtra(unittest.TestCase):
    """Further fail-closed edges with historical messages (-)."""

    def test_deadline_each_field_refuses(self) -> None:
        cases = [
            ("cleanup_reserve_seconds", 74, "cleanup_reserve_seconds"),
            ("observer_call_budget_seconds", 3, "observer_call_budget"),
            ("individual_ps_budget_seconds", 9, "individual_ps_budget"),
            ("max_nix_candidates", 9, "max_nix_candidates"),
            ("max_ps_commands_per_poll", 13, "max_ps_commands"),
            ("final_evidence_reserve_seconds", 3, "final_evidence_reserve"),
            ("preflight_total_deadline_seconds", 31, "preflight_total"),
            ("normal_work_deadline_seconds", 106, "normal_work_deadline"),
        ]
        for key, bad_value, fragment in cases:
            with self.subTest(field=key):
                with self.assertRaisesRegex(
                        dsct.D9cSupervisionContractError, fragment):
                    dsct.d9c_supervision_deadlines_from_probe_contract(
                        {"supervision_deadlines":
                             dict(GOOD_DEADLINES, **{key: bad_value})})

    def test_v3_enforcement_tamper_refuses(self) -> None:
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "must be true"):
            bad = dict(GOOD_V3_CONTRACT)
            bad["supervision_enforcement"] = dict(
                GOOD_V3_CONTRACT["supervision_enforcement"],
                wall_seconds_supervisor_check=False)
            dsct.validate_d9c_supervision_enforcement(bad)
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError, "must be false"):
            bad = dict(GOOD_V3_CONTRACT)
            bad["supervision_enforcement"] = dict(
                GOOD_V3_CONTRACT["supervision_enforcement"],
                hard_105_75_180_split_enforced_by_supervisor=True)
            dsct.validate_d9c_supervision_enforcement(bad)
        with self.assertRaisesRegex(
                dsct.D9cSupervisionContractError,
                "schema_version must be 4, got 3"):
            dsct.validate_d9c_v4_supervision_enforcement(
                {"schema_version": 3})

    def test_codec_digest_mismatch_refuses(self) -> None:
        state = psc.new_state()
        sample = {"processes": [{"pid": 1, "start": "s",
                                 "command": "nix-build"}]}
        encoded, state = psc.encode_sample(sample, state)
        again = {"processes": [{"pid": 1, "start": "s",
                                "command": "nix-build"}]}
        encoded2, state = psc.encode_sample(again, state)
        tampered = {"_process_sample_codec": 1, "processes": [
            dict(encoded2["processes"][0],
                 _command_ref="00" * 32)]}
        with self.assertRaisesRegex(
                psc.SampleCodecError, "does not match"):
            psc.decode_sample(tampered, state)
        with self.assertRaisesRegex(
                psc.SampleCodecError, "full process command must be a string"):
            psc.encode_sample(
                {"processes": [{"pid": 1, "start": "s",
                                "command": 42}]}, psc.new_state())

    def test_disappearance_identity_probe_failures_unverifiable(self) -> None:
        priors = {51: _builder_identity(51)}

        def boom(pid: int) -> ddd.BuilderIdentity | None:
            raise OSError("ps gone")

        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({51}), identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ALIVE,
            identity_of=boom, plan_bound=True)
        self.assertIsNone(gone.gone)
        self.assertEqual(gone.status, "pid_liveness_unverifiable")
        gone = ddd.prove_recorded_external_builder_pids_gone(
            frozenset({51}), identity_priors=priors,
            pid_liveness=lambda pid: ddd.PidLiveness.ALIVE,
            identity_of=lambda pid: None, plan_bound=True)
        self.assertIsNone(gone.gone)
        self.assertEqual(gone.status, "pid_liveness_unverifiable")

    def test_procgroup_timeout_reports_outputs(self) -> None:
        with self.assertRaises(subprocess.TimeoutExpired) as ctx:
            pg.run([sys.executable, "-c",
                    "import sys, time; sys.stdout.write('boot'); "
                    "sys.stdout.flush(); time.sleep(30)"],
                   timeout=2.0)
        self.assertEqual(ctx.exception.output, "boot")
        self.assertIsNotNone(ctx.exception.stderr)

    def test_quiet_runner_spawn_failure_is_127(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out, err = io.StringIO(), io.StringIO()
            rc = qr.run_quiet(
                ["/nonexistent-zw3rk-binary-xyz", "--x"], label="missing",
                heartbeat_secs=10, no_heartbeat=True, show_warnings=False,
                tail_lines=5, log_dir=tmp, out=out, err=err)
            self.assertEqual(rc, 127)
            self.assertIn("spawn failed", err.getvalue())

    def test_sweep_at_capacity_skips(self) -> None:
        rows = [{"id": "job-x", "status": "failed", "rc": 1}]
        fake_rq = mock.Mock()
        fake_rq.snapshot.return_value = {"recent": rows, "running": []}
        with mock.patch.object(rca, "_import", return_value=fake_rq), \
                mock.patch.object(rca, "_cached_tail", return_value="t"), \
                mock.patch.object(rca, "_heuristic_rca",
                                  return_value={"severity": "error"}), \
                mock.patch.object(rca, "in_flight_jobs",
                                  return_value={"a": {}, "b": {}}), \
                mock.patch.object(rca, "trigger_rca") as trig:
            out = rca.sweep(ROOT, dry_run=False)
        self.assertEqual(out["triggered"], [])
        self.assertEqual(out["skipped"], 1)
        trig.assert_not_called()


class Parity(unittest.TestCase):
    """Byte-identical outputs vs naive reference implementations."""

    def test_tree_set_matches_naive_filter(self) -> None:
        inputs = [
            (100, {101, 102}, [100, 101, 103, 900], {900}, {103, 104}),
            (None, set(), [], set(), None),
            ("300", ["301"], ["300", "301", "302"], ["302"], ["303"]),
            (400, {401}, [400, 401, 402], {401, 402}, set()),
        ]
        for assoc, desc, tree, client, hist in inputs:
            with self.subTest(assoc=assoc):
                got = ddtd.daemon_owned_process_tree_pid_set(
                    associated_daemon_pid=assoc,
                    daemon_descendant_pids=desc,
                    complete_tree_pids=tree,
                    client_pgid_member_pids=client,
                    prior_tree_union=hist)
                out: set[int] = set(int(pid) for pid in (hist or ()))
                if assoc is not None:
                    out.add(int(assoc))
                out.update(int(pid) for pid in desc)
                members = {int(pid) for pid in client}
                for pid in tree:
                    if int(pid) not in members:
                        out.add(int(pid))
                self.assertEqual(got, frozenset(out))

    def test_codec_digest_matches_hashlib_directly(self) -> None:
        import hashlib
        for cmd in ("nix-build", "ghc --make", "x" * 500):
            self.assertEqual(psc._digest(cmd), hashlib.sha256(
                cmd.encode("utf-8", errors="surrogatepass")).hexdigest())
        state = psc.new_state()
        sample = {"processes": [
            {"pid": 1, "start": "s", "command": "nix-build"}]}
        encoded, state = psc.encode_sample(sample, state)
        encoded2, _ = psc.encode_sample(
            {"processes": [{"pid": 1, "start": "s",
                            "command": "nix-build"}]}, state)
        row = encoded2["processes"][0]
        self.assertEqual(row, {"pid": 1, "start": "s",
                               "_command_ref": psc._digest("nix-build")})
        self.assertEqual(encoded["processes"][0]["command"], "nix-build")

    def test_deadline_table_order_and_values_match_naive(self) -> None:
        keys = [k for k, _ in dsct._DEADLINE_FIELDS]
        self.assertEqual(keys, [
            "wall_seconds", "cleanup_reserve_seconds",
            "normal_work_deadline_seconds", "observer_call_budget_seconds",
            "individual_ps_budget_seconds", "max_nix_candidates",
            "max_ps_commands_per_poll", "final_evidence_reserve_seconds",
            "preflight_total_deadline_seconds"])
        raw = dict(GOOD_DEADLINES)
        got = dsct.d9c_supervision_deadlines_from_probe_contract(
            {"supervision_deadlines": dict(raw)})
        for key in keys:
            with self.subTest(field=key):
                self.assertEqual(getattr(got, key), raw[key])

    def test_sanitizer_matches_resub_reference(self) -> None:
        labels = ["plain", "a b!c@d", "x" * 100, "a/b\\c:d",
                  "héllo wörld!", "", "a" * 59 + "!!"]
        for label in labels:
            with self.subTest(label=label[:10]):
                self.assertEqual(qr._sanitize_label(label),
                                 re.sub(r"[^A-Za-z0-9._-]+", "_", label)[:60]
                                 or "run")

    def test_env_snapshot_deterministic(self) -> None:
        first = qr.relevant_env()
        second = qr.relevant_env()
        self.assertEqual(first, second)
        self.assertNotIn("PATH_SECRET_X", first)
        with mock.patch.dict(os.environ, {"JVM_GHC_QUIET_SENTINEL": "zz",
                                          "MY_SECRET_TOKEN": "shh"}):
            snap = qr.relevant_env()
        self.assertEqual(snap.get("JVM_GHC_QUIET_SENTINEL"), "zz")
        self.assertNotIn("MY_SECRET_TOKEN", snap)

    def test_escalation_keyword_precedence_is_tuple_order(self) -> None:
        esc, reason = rca.should_escalate_to_neon(
            {"agent_summary": "segfault then deadlock", "summary": ""})
        self.assertTrue(esc)
        self.assertEqual(reason, "complex failure signature (deadlock)")
        esc, reason = rca.should_escalate_to_neon(
            {"agent_summary": "all green", "summary": "clean",
             "confidence": "high", "category": "test-failure"})
        self.assertFalse(esc)
        self.assertEqual(reason, "")

    def test_sweep_dry_run_output_shape(self) -> None:
        rows = [{"id": "job-p", "status": "failed", "rc": 1}]
        fake_rq = mock.Mock()
        fake_rq.snapshot.return_value = {"recent": rows, "running": []}
        with mock.patch.object(rca, "_import", return_value=fake_rq), \
                mock.patch.object(rca, "_cached_tail", return_value="t"), \
                mock.patch.object(rca, "_heuristic_rca",
                                  return_value={"severity": "error"}), \
                mock.patch.object(rca, "in_flight_jobs") as inflight, \
                mock.patch.object(rca, "trigger_rca",
                                  return_value={"ok": True, "status": "planned",
                                                "job_id": "job-p"}):
            out = rca.sweep(ROOT, dry_run=True)
        self.assertTrue(out["ok"])
        self.assertEqual(out["triggered"], ["job-p"])
        self.assertEqual(out["skipped"], 0)
        inflight.assert_not_called()

    def test_list_fixes_newest_first_skips_bad_lines(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            queue = Path(tmp) / "queue.jsonl"
            queue.write_text(
                json.dumps({"job_id": "old"}) + "\n"
                "not json\n" +
                json.dumps({"job_id": "new"}) + "\n",
                encoding="utf-8")
            with mock.patch.object(rca, "fix_queue_path",
                                   return_value=queue):
                items = rca.list_fixes(limit=10)
        self.assertEqual([i["job_id"] for i in items], ["new", "old"])


class Scaling(unittest.TestCase):
    """Deterministic single-pass operation counts (no wall clock)."""

    def test_disappearance_probes_each_pid_once(self) -> None:
        pids = set(range(1000, 1300))
        priors = {pid: _builder_identity(pid) for pid in pids}
        calls: dict[int, int] = {}
        real_absent = _all_absent_pids(pids)

        def counting(pid: int) -> ddd.PidLiveness:
            calls[pid] = calls.get(pid, 0) + 1
            return real_absent(pid)

        proof = ddd.prove_recorded_external_builder_pids_gone(
            frozenset(pids), identity_priors=priors,
            pid_liveness=counting,
            identity_of=lambda pid: priors[pid], plan_bound=True)
        self.assertTrue(proof.gone)
        self.assertEqual(len(calls), 300)
        self.assertTrue(all(n == 1 for n in calls.values()))

    def test_codec_one_digest_per_distinct_command(self) -> None:
        real_digest = psc._digest
        calls: list[str] = []

        def counting(command: str) -> str:
            calls.append(command)
            return real_digest(command)

        rows = [{"pid": 1, "start": "s", "command": "same-cmd"}
                for _ in range(200)]
        with mock.patch.object(psc, "_digest", new=counting):
            encoded, state = psc.encode_sample({"processes": rows},
                                               psc.new_state())
        self.assertEqual(len(calls), 1)
        refs = [p for p in encoded["processes"] if "_command_ref" in p]
        self.assertEqual(len(refs), 199)
        calls.clear()
        with mock.patch.object(psc, "_digest", new=counting):
            decoded, _ = psc.decode_sample(encoded, state)
        self.assertEqual(len(calls), 1)
        self.assertEqual(len(decoded["processes"]), 200)

    def test_sweep_single_inflight_snapshot_and_cached_heuristics(self) -> None:
        rows = [
            {"id": "job-a", "status": "failed", "rc": 1},
            {"id": "job-b", "status": "ok", "rc": 0},
            {"id": "job-c", "status": "ok", "rc": 0},
            {"id": "job-d", "status": "failed", "rc": 1},
            {"id": "job-e", "status": "failed", "rc": 2},
        ]
        fake_rq = mock.Mock()
        fake_rq.snapshot.return_value = {
            "recent": rows,
            "running": [{"id": "job-a", "status": "failed", "rc": 1}],
        }
        heur_calls: list[str] = []
        real_heur = rca._heuristic_rca

        def counting_heur(jid: str):  # type: ignore[no-untyped-def]
            heur_calls.append(jid)
            return {"severity": "error"}

        self.assertIsNotNone(real_heur)
        with mock.patch.object(rca, "_import", return_value=fake_rq), \
                mock.patch.object(rca, "_heuristic_rca",
                                  new=counting_heur), \
                mock.patch.object(rca, "_cached_tail",
                                  return_value="log"), \
                mock.patch.object(rca, "in_flight_jobs",
                                  return_value={}) as inflight, \
                mock.patch.object(
                    rca, "trigger_rca",
                    side_effect=lambda jid, repo, **kw: {
                        "ok": True, "status": "triggered", "job_id": jid,
                    }) as trig:
            out = rca.sweep(ROOT, dry_run=False)
        self.assertEqual(sorted(heur_calls), sorted({r["id"] for r in rows}))
        self.assertEqual(len(heur_calls), 5)
        self.assertEqual(inflight.call_count, 1)
        self.assertEqual(len(out["triggered"]), 2)
        self.assertEqual(trig.call_count, 2)
        self.assertEqual(out["skipped"], 3)

    def test_quiet_runner_failure_scans_env_once(self) -> None:
        real_env = qr.relevant_env
        calls: list[None] = []

        def counting() -> dict[str, str]:
            calls.append(None)
            return real_env()

        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(qr, "relevant_env", new=counting):
                rc = qr.run_quiet(
                    [sys.executable, "-c", "import sys; sys.exit(3)"],
                    label="fail-probe", heartbeat_secs=10,
                    no_heartbeat=True, show_warnings=False, tail_lines=5,
                    log_dir=tmp, out=io.StringIO(), err=io.StringIO())
        self.assertEqual(rc, 3)
        self.assertEqual(len(calls), 1)

    def test_no_recompile_on_steady_state_parses(self) -> None:
        real_compile = re.compile
        calls: list[str] = []

        def counting(*args, **kwargs):  # type: ignore[no-untyped-def]
            calls.append(str(args[0]) if args else "")
            return real_compile(*args, **kwargs)

        with mock.patch("re.compile", new=counting):
            for _ in range(20):
                rca.extract_agent_json(
                    'x\n```json\n{"category": "timeout", "summary": "s", '
                    '"likely_files": [], "suggested_fix": "f", '
                    '"prevention": "p"}\n```\ny')
                qr._sanitize_label("a b!")
                ddd._stderr_positively_no_such_process(
                    "kill: no such process")
        self.assertEqual(calls, [])

    def test_deadline_table_is_single_ordered_pass(self) -> None:
        self.assertEqual(len(dsct._DEADLINE_FIELDS), 9)
        self.assertEqual(len({k for k, _ in dsct._DEADLINE_FIELDS}), 9)


if __name__ == "__main__":
    unittest.main()
