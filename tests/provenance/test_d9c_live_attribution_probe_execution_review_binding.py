#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Execution-review dual-commit binding and supervised probe CLI regressions."""
from __future__ import annotations

import hashlib
import json
import subprocess
import sys
import time
import tempfile
import unittest
from contextlib import contextmanager
from pathlib import Path
from subprocess import CompletedProcess
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_subprocess_budget import BoundedSubprocessResult, PreflightDeadline  # noqa: E402
from d9c_live_attribution_probe import (  # noqa: E402
    HOLD_EXECUTION_REVIEW,
    ProbePreflightHold,
    load_probe_contract,
    preflight_probe_execution,
    probe_contract_hash,
    run_probe_cli,
    run_supervised_attribution_probe,
    validate_probe_evidence_directory,
    verify_execution_review,
)

PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
PROBE_COMMIT = "277ae6c467ed2a1c2e3cfe95dff4a3e243616e5b"
PREFLIGHT_COMMIT = "4f8d801ded975c7c1b7871de3659c2ca239c578a"
IMPLEMENTATION_EVIDENCE_ID = (
    "2026-08-26T211500Z-0020-rev47-d9c-live-attribution-probe-implementation"
)
CONTRACT_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)


def _preflight_deadline(*, started: float | None = None) -> PreflightDeadline:
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    start = time.monotonic() if started is None else started
    return PreflightDeadline.from_deadlines(
        d9c_supervision_deadlines_from_probe_contract(load_probe_contract()),
        started_monotonic=start,
    )


def _completed(
    args,
    *,
    returncode=0,
    stdout="",
    stderr="",
    deadline_monotonic: float | None = None,
) -> BoundedSubprocessResult:
    return BoundedSubprocessResult(
        args=list(args),
        returncode=returncode,
        stdout=stdout,
        stderr=stderr,
        child_pid=4242,
        reaped=True,
        deadline_monotonic=deadline_monotonic,
    )


def _absent_preflight_side_effect(out_path: str):
    def side_effect(cmd, **kwargs):
        args = list(cmd)
        deadline = kwargs.get("deadline")
        dm = (
            deadline.deadline_monotonic
            if deadline is not None and hasattr(deadline, "deadline_monotonic")
            else None
        )
        if args[:3] == ["nix-store", "-q", "--outputs"]:
            return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
        if args[:2] == ["nix", "path-info"] and "--recursive" not in args:
            return _completed(
                args,
                returncode=1,
                stderr=f"error: path '{out_path}' is not a valid store path",
                deadline_monotonic=dm,
            )
        if args[:2] == ["nix", "path-info"]:
            return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
        if args[:2] == ["nix", "show-config"]:
            return _completed(args, stdout="sandbox = true\n", deadline_monotonic=dm)
        if args[:3] == ["ps", "-ax", "-o"]:
            return _completed(args, stdout="    1 launchd\n", deadline_monotonic=dm)
        if args == ["vm_stat"]:
            return _completed(
                args,
                stdout=(
                    "Mach Virtual Memory Statistics: (page size of 4096 bytes)\n"
                    "Pages active: 100.\nPages wired down: 100.\n"
                    "Pages occupied by compressor: 100.\n"
                ),
                deadline_monotonic=dm,
            )
        raise AssertionError(args)

    return side_effect


def _absent_output_runner(out_path: str):
    raise AssertionError("use run_preflight_subprocess patch instead of runner")


def _absent_bounded_side_effect(out_path: str):
    return _absent_preflight_side_effect(out_path)


def _completed_legacy(args, *, returncode=0, stdout="", stderr="") -> CompletedProcess[str]:
    return CompletedProcess(args=list(args), returncode=returncode, stdout=stdout, stderr=stderr)


def _contract_hash() -> str:
    return probe_contract_hash(
        CONTRACT_PATH,
        preflight_deadline=_preflight_deadline(),
    )


def _execution_evidence_id(contract: dict[str, object]) -> str:
    gate = contract["execution_gate"]
    return str(gate["required_execution_evidence_id"])


def _execution_evidence_dir_at(root: Path, contract: dict[str, object]) -> Path:
    return root / _execution_evidence_id(contract)


@contextmanager
def _patched_oracle_evidence_root():
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        with mock.patch(
            "d9c_live_attribution_probe.ORACLE_0001_EVIDENCE_ROOT",
            root,
        ):
            yield root


@contextmanager
def _temporary_execution_evidence_dir(
    contract: dict[str, object],
    *,
    root: Path,
):
    evidence = _execution_evidence_dir_at(root, contract)
    created = False
    if not evidence.is_dir():
        evidence.mkdir(parents=True)
        created = True
    try:
        yield evidence
    finally:
        if created and evidence.is_dir():
            evidence.rmdir()


def _bound_execution_review(**overrides: object) -> dict[str, object]:
    contract = load_probe_contract()
    gate = contract["execution_gate"]
    review: dict[str, object] = {
        "schema_version": 1,
        "probe_execution_permitted": True,
        "pinned_drv_token": PINNED_TOKEN,
        "evidence_id": gate["required_execution_evidence_id"],
        "contract_hash": _contract_hash(),
        "baseline_commit": gate["implementation_baseline_commit"],
        "implementation_commit": gate["integrated_implementation_commit"],
        "preflight_implementation_commit": gate["integrated_preflight_implementation_commit"],
        "rev47_build_permitted": False,
        "wire20_permitted": False,
        "retry_permitted": False,
        "push_permitted": False,
    }
    review.update(overrides)
    return review


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _write_execution_review(evidence: Path, review: dict[str, object]) -> None:
    (evidence / "execution-review.json").write_text(
        json.dumps(review, indent=2) + "\n",
        encoding="utf-8",
    )


class D9cExecutionReviewBindingTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()
        gate = self.contract["execution_gate"]
        self.assertEqual(gate["integrated_implementation_commit"], PROBE_COMMIT)
        self.assertEqual(gate["integrated_preflight_implementation_commit"], PREFLIGHT_COMMIT)
        self.assertNotEqual(
            gate["required_execution_evidence_id"],
            gate["required_evidence_id"],
        )

    def test_verify_execution_review_requires_preflight_commit(self) -> None:
        review = _bound_execution_review()
        del review["preflight_implementation_commit"]
        ok, detail = verify_execution_review(
            review,
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("preflight_implementation_commit", detail)

    def test_verify_execution_review_rejects_stale_preflight_commit(self) -> None:
        review = _bound_execution_review(
            preflight_implementation_commit="a5d9f7291ecf4e865dd9d4698e9e70643b2d07a5"
        )
        ok, detail = verify_execution_review(
            review,
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("preflight_implementation_commit", detail)

    def test_verify_execution_review_rejects_partial_probe_commit_only(self) -> None:
        review = _bound_execution_review(
            implementation_commit="a5d9f7291ecf4e865dd9d4698e9e70643b2d07a5",
            preflight_implementation_commit=PREFLIGHT_COMMIT,
        )
        ok, detail = verify_execution_review(
            review,
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("implementation_commit", detail)

    def test_verify_execution_review_rejects_stale_implementation_evidence_id(self) -> None:
        review = _bound_execution_review(evidence_id=IMPLEMENTATION_EVIDENCE_ID)
        ok, detail = verify_execution_review(
            review,
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("execution evidence_id mismatch", detail)

    def test_verify_execution_review_accepts_dual_commit_binding(self) -> None:
        ok, detail = verify_execution_review(
            _bound_execution_review(),
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertTrue(ok, detail)

    def test_validate_probe_evidence_directory_rejects_missing_path(self) -> None:
        with _patched_oracle_evidence_root() as root:
            missing = _execution_evidence_dir_at(root, self.contract)
            ok, detail = validate_probe_evidence_directory(missing, self.contract)
        self.assertFalse(ok)
        self.assertIn("does not exist", detail)

    def test_validate_probe_evidence_directory_rejects_outside_oracle(self) -> None:
        with _patched_oracle_evidence_root():
            with tempfile.TemporaryDirectory() as tmp:
                ok, detail = validate_probe_evidence_directory(Path(tmp), self.contract)
        self.assertFalse(ok)
        self.assertIn("oracle/0001/evidence", detail)

    def test_validate_probe_evidence_directory_rejects_evidence_root(self) -> None:
        with _patched_oracle_evidence_root() as root:
            ok, detail = validate_probe_evidence_directory(root, self.contract)
        self.assertFalse(ok)
        self.assertIn("evidence root directory", detail)

    def test_validate_probe_evidence_directory_rejects_nested_child(self) -> None:
        with _patched_oracle_evidence_root() as root:
            with _temporary_execution_evidence_dir(self.contract, root=root) as evidence:
                nested = evidence / "nested"
                nested.mkdir()
                try:
                    ok, detail = validate_probe_evidence_directory(nested, self.contract)
                finally:
                    nested.rmdir()
        self.assertFalse(ok)
        self.assertIn("direct child", detail)

    def test_validate_probe_evidence_directory_rejects_mismatched_basename(self) -> None:
        with _patched_oracle_evidence_root() as root:
            wrong = root / "2026-08-27T999999Z-wrong-evidence-id"
            wrong.mkdir(parents=True, exist_ok=True)
            try:
                ok, detail = validate_probe_evidence_directory(wrong, self.contract)
            finally:
                wrong.rmdir()
        self.assertFalse(ok)
        self.assertIn("required_execution_evidence_id", detail)

    def test_validate_probe_evidence_directory_rejects_symlink_escape(self) -> None:
        with _patched_oracle_evidence_root() as root:
            with tempfile.TemporaryDirectory() as tmp:
                outside = Path(tmp) / "outside"
                outside.mkdir()
                link = root / "symlink-escape-probe-test"
                link.symlink_to(outside)
                try:
                    ok, detail = validate_probe_evidence_directory(link, self.contract)
                finally:
                    link.unlink()
        self.assertFalse(ok)
        self.assertIn("oracle/0001/evidence", detail)

    def test_validate_probe_evidence_directory_accepts_exact_allowed_child(self) -> None:
        with _patched_oracle_evidence_root() as root:
            with _temporary_execution_evidence_dir(self.contract, root=root) as evidence:
                ok, detail = validate_probe_evidence_directory(evidence, self.contract)
        self.assertTrue(ok, detail)

    def test_cli_requires_evidence_dir_argument(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            run_probe_cli([])
        self.assertEqual(ctx.exception.code, 2)

    def test_cli_rejects_contract_override(self) -> None:
        with _patched_oracle_evidence_root() as root:
            with _temporary_execution_evidence_dir(self.contract, root=root) as evidence:
                with self.assertRaises(SystemExit) as ctx:
                    run_probe_cli(
                        [
                            "--evidence-dir",
                            str(evidence),
                            "--contract",
                            str(CONTRACT_PATH),
                        ]
                    )
                self.assertEqual(ctx.exception.code, 2)

    def test_cli_rejects_missing_evidence_directory(self) -> None:
        with _patched_oracle_evidence_root() as root:
            missing = _execution_evidence_dir_at(root, self.contract)
            with self.assertRaises(SystemExit) as ctx:
                run_probe_cli(["--evidence-dir", str(missing)])
            self.assertEqual(ctx.exception.code, 2)

    def test_cli_validates_before_probe_call(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch(
                "d9c_live_attribution_probe.run_supervised_attribution_probe",
            ) as supervised:
                with self.assertRaises(SystemExit):
                    run_probe_cli(["--evidence-dir", tmp])
                supervised.assert_not_called()

    def test_cli_never_creates_permission_files(self) -> None:
        from d9c_supervision_contract import load_v4_probe_contract

        v4 = load_v4_probe_contract()
        with _patched_oracle_evidence_root() as root:
            with _temporary_execution_evidence_dir(v4, root=root) as evidence:
                before = {p.name for p in evidence.iterdir()}
                with mock.patch(
                    "d9c_live_attribution_probe.run_supervised_attribution_probe",
                    side_effect=ProbePreflightHold(
                        HOLD_EXECUTION_REVIEW,
                        "missing review",
                    ),
                ):
                    code = run_probe_cli(["--evidence-dir", str(evidence)])
                self.assertEqual(code, 2)
                after = {p.name for p in evidence.iterdir()}
                self.assertEqual(before, after)
                self.assertFalse((evidence / "AUTHORIZED").exists())
                self.assertFalse((evidence / "authorized.json").exists())
                self.assertFalse((evidence / "execution-review.json").exists())

    def test_makefile_run_target_requires_evidence_dir(self) -> None:
        result = subprocess.run(
            ["make", "-f", str(ROOT / "Makefile"), "d9c-attribution-probe-run"],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("EVIDENCE_DIR is required", result.stderr)

    def test_preflight_execution_holds_on_partial_dual_commit_binding(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            partial = _bound_execution_review()
            del partial["preflight_implementation_commit"]
            _write_execution_review(evidence, partial)
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ):
                result = preflight_probe_execution(
                    evidence,
                    self.contract,
                )
        self.assertEqual(result.launch_decision, HOLD_EXECUTION_REVIEW)
        self.assertIn("preflight_implementation_commit", result.detail)

    def test_run_supervised_holds_on_stale_preflight_commit_binding(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(
                evidence,
                _bound_execution_review(
                    preflight_implementation_commit=(
                        "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef"
                    )
                ),
            )
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ):
                with self.assertRaises(ProbePreflightHold) as ctx:
                    run_supervised_attribution_probe(
                        evidence,
                        contract=self.contract,
                    )
            self.assertEqual(ctx.exception.outcome, HOLD_EXECUTION_REVIEW)


if __name__ == "__main__":
    unittest.main()
