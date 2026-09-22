#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Execution preflight hook regressions for D9c live attribution probe."""
from __future__ import annotations

import hashlib
import json
import os
import sys
import time
import subprocess
import tempfile
import unittest
from pathlib import Path
from subprocess import CompletedProcess
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_subprocess_budget import BoundedSubprocessResult, PreflightDeadline  # noqa: E402
from d9c_live_attribution_probe import (  # noqa: E402
    HOLD_PREFLIGHT_INCONCLUSIVE,
    OUTCOME_EXECUTION_PREFLIGHT_HOLD,
    default_execution_preflight_deps,
    load_probe_contract,
    preflight_probe_execution,
    probe_contract_hash,
    run_supervised_attribution_probe,
    verify_execution_review,
)
from d9c_probe_execution_preflight import (  # noqa: E402
    DISK_FREE_SOFT_BYTES,
    MEMORY_HARD_FRACTION,
    build_default_execution_preflight_deps,
    check_probe_closed_closure,
    check_probe_no_concurrent_heavy_job,
    check_probe_resources,
    NIX_SANDBOX_TRUE_OPTION_ARGV,
    argv_includes_nix_sandbox_true,
    check_probe_sandbox_config,
    show_config_argv_for_client,
    check_probe_stripped_env,
    physical_memory_used_fraction,
    resolve_subprocess_env,
    sanitize_probe_launch_env,
)

PINNED_DRV = (
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv"
)
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
CONTRACT_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
INTEGRATED_COMMIT = "277ae6c467ed2a1c2e3cfe95dff4a3e243616e5b"
PREFLIGHT_COMMIT = "4f8d801ded975c7c1b7871de3659c2ca239c578a"
FORBIDDEN_ENV_KEYS = (
    "GITHUB_TOKEN",
    "SSH_AUTH_SOCK",
    "OPENAI_API_KEY",
    "AWS_SECRET_ACCESS_KEY",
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
        env = kwargs.get("env")
        if isinstance(env, dict):
            side_effect.env_snapshots = getattr(side_effect, "env_snapshots", [])
            side_effect.env_snapshots.append(dict(env))
        deadline = kwargs.get("deadline")
        dm = (
            deadline.deadline_monotonic
            if deadline is not None and hasattr(deadline, "deadline_monotonic")
            else None
        )
        if args[:3] == ["nix-store", "-q", "--outputs"]:
            return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
        if args[:2] == ["nix", "path-info"]:
            if len(args) > 2 and args[2] == "--recursive":
                return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
            return _completed(
                args,
                returncode=1,
                stderr=f"error: path '{out_path}' is not a valid store path",
                deadline_monotonic=dm,
            )
        if args[:2] == ["nix", "show-config"]:
            return _completed(args, stdout="sandbox = true\n", deadline_monotonic=dm)
        if args[:3] == ["ps", "-ax", "-o"]:
            return _completed(args, stdout="    1 launchd\n", deadline_monotonic=dm)
        if args == ["vm_stat"]:
            return _completed(
                args,
                stdout=(
                    "Mach Virtual Memory Statistics: (page size of 16384 bytes)\n"
                    "Pages active: 100.\n"
                    "Pages wired down: 50.\n"
                    "Pages occupied by compressor: 25.\n"
                ),
                deadline_monotonic=dm,
            )
        raise AssertionError(args)

    return side_effect


def _absent_bounded_side_effect(out_path: str):
    return _absent_preflight_side_effect(out_path)


def _contract_hash() -> str:
    return probe_contract_hash(
        CONTRACT_PATH,
        preflight_deadline=_preflight_deadline(),
    )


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


def _preflight_deadline(*, started: float | None = None):
    from d9c_subprocess_budget import PreflightDeadline
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    deadlines = d9c_supervision_deadlines_from_probe_contract(load_probe_contract())
    start = time.monotonic() if started is None else started
    return PreflightDeadline.from_deadlines(deadlines, started_monotonic=start)


def _absent_output_runner(out_path: str):
    raise AssertionError("use run_preflight_subprocess patch instead of runner")


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _write_execution_review(evidence: Path, review: dict[str, object]) -> None:
    (evidence / "execution-review.json").write_text(
        json.dumps(review, indent=2) + "\n",
        encoding="utf-8",
    )


class D9cExecutionPreflightHookTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def test_contract_binds_integrated_implementation_commit(self) -> None:
        gate = self.contract["execution_gate"]
        self.assertEqual(gate["integrated_implementation_commit"], INTEGRATED_COMMIT)
        hooks = self.contract["preflight"]["execution_preflight_hooks"]
        self.assertEqual(len(hooks), 5)

    def test_default_execution_preflight_deps_are_concrete(self) -> None:
        deps = default_execution_preflight_deps(preflight_deadline=_preflight_deadline())
        ok, detail = deps.check_resources()
        self.assertNotIn("not verified without injectable preflight hook", detail)
        launch_env = sanitize_probe_launch_env(None)
        ok_env, detail_env = deps.check_stripped_env(launch_env)
        self.assertNotIn("not verified without injectable preflight hook", detail_env)

    def test_check_probe_resources_fails_when_memory_unavailable(self) -> None:
        with mock.patch(
            "d9c_probe_execution_preflight.physical_memory_used_fraction",
            return_value=None,
        ):
            ok, detail = check_probe_resources(preflight_deadline=_preflight_deadline())
        self.assertFalse(ok)
        self.assertIn("memory usage unavailable", detail)

    def test_check_probe_resources_fails_memory_stop_threshold(self) -> None:
        with mock.patch(
            "d9c_probe_execution_preflight.physical_memory_used_fraction",
            return_value=0.81,
        ):
            ok, detail = check_probe_resources(preflight_deadline=_preflight_deadline())
        self.assertFalse(ok)
        self.assertIn("memory stop threshold exceeded", detail)

    def test_check_probe_resources_fails_memory_hard_cap(self) -> None:
        with mock.patch(
            "d9c_probe_execution_preflight.physical_memory_used_fraction",
            return_value=MEMORY_HARD_FRACTION + 0.01,
        ):
            ok, detail = check_probe_resources(preflight_deadline=_preflight_deadline())
        self.assertFalse(ok)
        self.assertIn("memory hard cap exceeded", detail)

    def test_check_probe_no_concurrent_heavy_job_fails_when_ps_unavailable(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=OSError("ps blocked"),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("process enumeration unavailable", detail)

    def test_verify_execution_preflight_contract_matches_probe_contract(self) -> None:
        from d9c_probe_execution_preflight import verify_execution_preflight_contract

        ok, detail = verify_execution_preflight_contract(self.contract)
        self.assertTrue(ok)
        self.assertEqual(detail, "")

    def test_preflight_probe_execution_rejects_contract_hook_drift(self) -> None:
        drifted = dict(self.contract)
        preflight = dict(drifted["preflight"])
        preflight["execution_preflight_hooks"] = list(
            preflight["execution_preflight_hooks"]
        )[:-1]
        drifted["preflight"] = preflight
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            result = preflight_probe_execution(evidence, drifted)
        self.assertEqual(result.launch_decision, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertIn("does not match bound contract bytes", result.detail)

    def test_check_probe_resources_fails_disk_soft_threshold(self) -> None:
        with mock.patch(
            "d9c_probe_execution_preflight.physical_memory_used_fraction",
            return_value=0.1,
        ), mock.patch(
            "d9c_probe_execution_preflight.shutil.disk_usage",
            return_value=mock.Mock(free=DISK_FREE_SOFT_BYTES - 1),
        ):
            ok, detail = check_probe_resources(preflight_deadline=_preflight_deadline())
        self.assertFalse(ok)
        self.assertIn("disk free below soft threshold", detail)

    def test_check_probe_closed_closure_passes_capture_output_to_runner(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["nix", "path-info"], stdout="/nix/store/x-out\n"),
        ) as bounded:
            ok, detail = check_probe_closed_closure(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(ok)
        self.assertEqual(detail, "")
        bounded.assert_called_once()

    def test_default_deps_closed_closure_uses_capture_output_with_subprocess_run(self) -> None:
        launch_env = sanitize_probe_launch_env(None)
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed([], stdout="/nix/store/x-out\n"),
        ) as preflight:
            deps = build_default_execution_preflight_deps(
                launch_env=launch_env,
                preflight_deadline=_preflight_deadline(),
            )
            ok, detail = deps.check_closed_closure(PINNED_DRV, None)
        self.assertTrue(ok)
        self.assertEqual(detail, "")
        preflight.assert_called_once()

    def test_check_probe_closed_closure_requires_offline_recursive_output(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["nix", "path-info", "--recursive", "--offline", PINNED_DRV],
                stdout="/nix/store/x-out\n",
            ),
        ) as bounded:
            ok, detail = check_probe_closed_closure(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(ok)
        self.assertEqual(detail, "")
        bounded.assert_called_once()

    def test_check_probe_closed_closure_fails_on_nonzero(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["nix", "path-info"],
                returncode=1,
                stderr="offline closure incomplete",
            ),
        ):
            ok, detail = check_probe_closed_closure(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("offline closure incomplete", detail)

    def test_check_probe_sandbox_config_accepts_show_config_true(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["nix", "show-config"], stdout="sandbox = true\n"),
        ) as runner:
            ok, detail = check_probe_sandbox_config(
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(ok)
        self.assertEqual(detail, "")
        self.assertEqual(list(runner.call_args.args[0]), ["nix", "show-config"])

    def test_check_probe_sandbox_config_requires_option_when_pinned_and_fails_without(self) -> None:
        ok, detail = check_probe_sandbox_config(
            client_argv=["nix", "build", "--offline"],
            require_sandbox_true_option=True,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("--option sandbox true", detail)

    def test_check_probe_sandbox_config_uses_pinned_option_in_show_config_argv(self) -> None:
        client = [
            "nix",
            "build",
            "--option",
            "sandbox",
            "true",
            "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv",
        ]
        self.assertTrue(argv_includes_nix_sandbox_true(client))
        self.assertEqual(
            show_config_argv_for_client(client),
            ["nix", "show-config", *NIX_SANDBOX_TRUE_OPTION_ARGV],
        )
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["nix", "show-config", "--option", "sandbox", "true"],
                stdout="sandbox = true\n",
            ),
        ) as runner:
            ok, detail = check_probe_sandbox_config(
                client_argv=client,
                require_sandbox_true_option=True,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(ok, detail)
        self.assertEqual(
            list(runner.call_args.args[0]),
            ["nix", "show-config", "--option", "sandbox", "true"],
        )

    def test_check_probe_sandbox_config_fails_when_effective_false_even_with_option_query(self) -> None:
        client = ["nix", "build", "--option", "sandbox", "true"]
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["nix", "show-config", "--option", "sandbox", "true"],
                stdout="sandbox = false\n",
            ),
        ):
            ok, detail = check_probe_sandbox_config(
                client_argv=client,
                require_sandbox_true_option=True,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("sandbox not true", detail)

    def test_check_probe_sandbox_config_fails_when_show_config_unavailable(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["nix", "show-config"], returncode=1, stderr="offline"),
        ):
            ok, detail = check_probe_sandbox_config(
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("effective sandbox config unavailable", detail)

    def test_check_probe_sandbox_config_does_not_use_static_nix_conf(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            conf = Path(tmp) / "nix.conf"
            conf.write_text("sandbox = true\n", encoding="utf-8")
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                return_value=_completed(["nix", "show-config"], returncode=1, stderr="offline"),
            ):
                ok, detail = check_probe_sandbox_config(
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertFalse(ok)
        self.assertNotIn("nix.conf", detail)

    def test_check_probe_no_concurrent_heavy_job_detects_nix_build_argv(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["ps", "-ax", "-o", "pid=,comm=,args="],
                stdout=" 4242 nix nix build --no-link /nix/store/foo.drv\n",
            ),
        ), mock.patch("d9c_probe_execution_preflight._pid_alive", return_value=True):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("concurrent heavy build processes", detail)
        self.assertIn("4242", detail)

    def test_check_probe_no_concurrent_heavy_job_allows_nix_show_config(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["ps", "-ax", "-o", "pid=,comm=,args="],
                stdout=" 4242 nix nix show-config\n",
            ),
        ), mock.patch("d9c_probe_execution_preflight._pid_alive", return_value=True):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(ok)
        self.assertEqual(detail, "")

    def test_check_probe_no_concurrent_heavy_job_detects_nix_build(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["ps", "-ax", "-o", "pid=,comm=,args="], stdout="  4242 nix-build\n"),
        ), mock.patch("d9c_probe_execution_preflight._pid_alive", return_value=True):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("concurrent heavy build processes", detail)

    def test_check_probe_no_concurrent_heavy_job_detects_live_supervise_pid(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ev = Path(tmp) / "2026-test-evidence"
            ev.mkdir()
            (ev / "supervise.pid").write_text("5151\n", encoding="utf-8")
            with mock.patch(
                "d9c_probe_execution_preflight._supervised_evidence_pid_is_active",
                return_value=True,
            ), mock.patch(
                "d9c_probe_execution_preflight._live_heavy_build_processes",
                return_value=([], ""),
            ):
                ok, detail = check_probe_no_concurrent_heavy_job(
                    evidence_root=Path(tmp),
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertFalse(ok)
        self.assertIn("concurrent supervised heavy jobs", detail)

    def test_check_probe_ignores_recycled_supervise_pid_unrelated_process(self) -> None:
        """PID reuse: supervise.pid points at a live host helper, not our job."""
        with tempfile.TemporaryDirectory() as tmp:
            ev = Path(tmp) / "2026-test-evidence"
            ev.mkdir()
            (ev / "supervise.pid").write_text("63803\n", encoding="utf-8")
            with mock.patch(
                "d9c_probe_execution_preflight._supervised_evidence_pid_is_active",
                return_value=False,
            ), mock.patch(
                "d9c_probe_execution_preflight._live_heavy_build_processes",
                return_value=([], ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.Path.is_file",
                return_value=False,
            ):
                # leases_path default may exist; point leases to missing via patch of path check
                ok, detail = check_probe_no_concurrent_heavy_job(
                    evidence_root=Path(tmp),
                    leases_path=Path(tmp) / "no-leases.json",
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertTrue(ok)
        self.assertEqual(detail, "")

    def test_check_probe_stripped_env_requires_usable_path(self) -> None:
        ok, detail = check_probe_stripped_env(
            {}, preflight_deadline=_preflight_deadline()
        )
        self.assertFalse(ok)
        self.assertIn("missing usable PATH", detail)

    def test_check_probe_stripped_env_rejects_unsanitized_credentials(self) -> None:
        ok, detail = check_probe_stripped_env(
            {"PATH": os.environ["PATH"], "GITHUB_TOKEN": "secret"},
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("sanitized", detail)

    def test_sanitize_probe_launch_env_strips_ssh_and_provider_keys(self) -> None:
        raw = sanitize_probe_launch_env(None)
        raw = dict(raw)
        raw["SSH_AUTH_SOCK"] = "/tmp/agent.sock"
        raw["GITHUB_TOKEN"] = "secret-value"
        raw["OPENAI_API_KEY"] = "secret-value"
        raw["AWS_SECRET_ACCESS_KEY"] = "secret-value"
        cleaned = sanitize_probe_launch_env(raw)
        for forbidden in (
            "SSH_AUTH_SOCK",
            "GITHUB_TOKEN",
            "OPENAI_API_KEY",
            "AWS_SECRET_ACCESS_KEY",
        ):
            self.assertNotIn(forbidden, cleaned)

    def test_sanitize_probe_launch_env_none_strips_from_os_environ(self) -> None:
        with mock.patch.dict(
            os.environ,
            {
                "GITHUB_TOKEN": "secret-value",
                "SSH_AUTH_SOCK": "/tmp/agent.sock",
                "PATH": os.environ["PATH"],
            },
            clear=False,
        ):
            cleaned = sanitize_probe_launch_env(None)
        self.assertNotIn("GITHUB_TOKEN", cleaned)
        self.assertNotIn("SSH_AUTH_SOCK", cleaned)
        self.assertIn("PATH", cleaned)

    def test_physical_memory_fails_closed_without_compressor_counter(self) -> None:
        vm_out = (
            "Mach Virtual Memory Statistics: (page size of 16384 bytes)\n"
            "Pages active: 100.\n"
            "Pages wired down: 50.\n"
        )

        def vm_stat_runner(cmd, **kwargs):
            return _completed(cmd, stdout=vm_out)

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=vm_stat_runner,
        ):
            self.assertIsNone(
                physical_memory_used_fraction(preflight_deadline=_preflight_deadline())
            )

    def test_verify_execution_review_requires_integrated_implementation_commit(self) -> None:
        review = _bound_execution_review(
            implementation_commit="a5d9f7291ecf4e865dd9d4698e9e70643b2d07a5"
        )
        ok, detail = verify_execution_review(
            review,
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("integrated_implementation_commit", detail)

    def test_verify_execution_review_accepts_bound_integrated_commit(self) -> None:
        review = _bound_execution_review()
        ok, detail = verify_execution_review(
            review,
            self.contract,
            drv_token=PINNED_TOKEN,
            contract_path=CONTRACT_PATH,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertTrue(ok)
        self.assertEqual(detail, "")

    def test_preflight_probe_execution_fails_closed_on_default_hook_failure(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(evidence, _bound_execution_review())
            out_path = "/nix/store/x-out"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_resources",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_closed_closure",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_no_concurrent_heavy_job",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_stripped_env",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_sandbox_config",
                return_value=(False, "sandbox false"),
            ):
                result = preflight_probe_execution(
                    evidence,
                    self.contract,
                    env={"PATH": os.environ["PATH"], "GITHUB_TOKEN": "secret"},
                )
        self.assertEqual(result.launch_decision, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertEqual(result.outcome, OUTCOME_EXECUTION_PREFLIGHT_HOLD)
        self.assertIn("sandbox_config", result.detail)

    def test_preflight_probe_execution_passes_with_passing_default_hooks(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(evidence, _bound_execution_review())
            out_path = "/nix/store/x-out"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_resources",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_closed_closure",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_sandbox_config",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_no_concurrent_heavy_job",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_stripped_env",
                return_value=(True, ""),
            ):
                result = preflight_probe_execution(
                    evidence,
                    self.contract,
                    env={"PATH": os.environ["PATH"]},
                )
        self.assertEqual(result.launch_decision, "LAUNCH_OK")
        self.assertTrue(result.output_absent_proven)
        self.assertNotIn("GITHUB_TOKEN", result.launch_env)

    def test_run_supervised_passes_sanitized_launch_env_to_child(self) -> None:
        fake_result = SimpleNamespace(exit_code=0, stop_reason=None, wall_seconds=0.5)
        supervise = mock.Mock(return_value=fake_result)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(evidence, _bound_execution_review())
            out_path = "/nix/store/x-out"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_resources",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_closed_closure",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_sandbox_config",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_no_concurrent_heavy_job",
                return_value=(True, ""),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_stripped_env",
                return_value=(True, ""),
            ):
                run_supervised_attribution_probe(
                    evidence,
                    contract=self.contract,
                    supervise=supervise,
                    env={"PATH": os.environ["PATH"], "GITHUB_TOKEN": "secret"},
                )
        child_env = supervise.call_args[0][2]
        self.assertNotIn("GITHUB_TOKEN", child_env)
        self.assertNotIn("SSH_AUTH_SOCK", child_env)


class D9cExecutionPreflightEnvPropagationTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def _assert_sanitized_env_snapshots(
        self,
        snapshots: list[dict[str, str]],
        expected: dict[str, str],
    ) -> None:
        self.assertTrue(snapshots, "expected at least one subprocess env snapshot")
        for snap in snapshots:
            for key in FORBIDDEN_ENV_KEYS:
                self.assertNotIn(key, snap)
            self.assertEqual(snap, expected)

    def test_full_default_preflight_subprocesses_receive_sanitized_env(self) -> None:
        env_snapshots: list[dict[str, str]] = []
        vm_stat_envs: list[dict[str, str]] = []
        ps_envs: list[dict[str, str]] = []
        out_path = "/nix/store/x-out"

        def budget_bounded_subprocess(cmd, **kwargs):
            env = kwargs.get("env")
            if isinstance(env, dict):
                env_snapshots.append(dict(env))
            snap = dict(env) if isinstance(env, dict) else {}
            if cmd[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(cmd, stdout=f"{out_path}\n")
            if cmd[:2] == ["nix", "path-info"]:
                if len(cmd) > 2 and cmd[2] == "--recursive":
                    return _completed(cmd, stdout=f"{out_path}\n")
                return _completed(
                    cmd,
                    returncode=1,
                    stderr=f"error: path '{out_path}' is not a valid store path",
                )
            if cmd[:2] == ["nix", "show-config"]:
                return _completed(cmd, stdout="sandbox = true\n")
            if cmd[0] == "vm_stat":
                vm_stat_envs.append(snap)
                return _completed(
                    cmd,
                    stdout=(
                        "Mach Virtual Memory Statistics: (page size of 16384 bytes)\n"
                        "Pages active: 100.\n"
                        "Pages wired down: 50.\n"
                        "Pages occupied by compressor: 25.\n"
                    ),
                )
            if cmd[0] == "ps":
                ps_envs.append(snap)
                return _completed(cmd, stdout="    1 launchd\n")
            raise AssertionError(cmd)

        with mock.patch.dict(
            os.environ,
            {
                "GITHUB_TOKEN": "secret-value",
                "SSH_AUTH_SOCK": "/tmp/agent.sock",
                "OPENAI_API_KEY": "secret-value",
                "AWS_SECRET_ACCESS_KEY": "secret-value",
                "PATH": os.environ["PATH"],
            },
            clear=False,
        ), mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=budget_bounded_subprocess,
        ):
            expected = sanitize_probe_launch_env(None)
            with tempfile.TemporaryDirectory() as tmp:
                evidence = Path(tmp)
                _write_authorized_gate(evidence)
                _write_execution_review(evidence, _bound_execution_review())
                result = preflight_probe_execution(
                    evidence,
                    self.contract,
                )
        self.assertEqual(result.launch_decision, "LAUNCH_OK")
        self._assert_sanitized_env_snapshots(env_snapshots, expected)
        self._assert_sanitized_env_snapshots(vm_stat_envs, expected)
        self._assert_sanitized_env_snapshots(ps_envs, expected)

    def test_build_default_preserves_explicit_empty_launch_env(self) -> None:
        deps = build_default_execution_preflight_deps(
            launch_env={},
            preflight_deadline=_preflight_deadline(),
        )
        seen: list[dict[str, str]] = []

        def bounded(cmd, **kwargs):
            seen.append(dict(kwargs.get("env") or {}))
            return _completed(cmd, stdout="/nix/store/x-out\n")

        with mock.patch.dict(
            os.environ,
            {"GITHUB_TOKEN": "secret-value", "PATH": os.environ["PATH"]},
            clear=False,
        ), mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=bounded,
        ):
            ok, detail = deps.check_closed_closure(PINNED_DRV, None)
        self.assertTrue(ok)
        self.assertEqual(detail, "")
        self.assertEqual(seen, [{}])

    def test_direct_helpers_sanitize_subprocess_env_when_none(self) -> None:
        nix_seen: list[dict[str, str]] = []
        vm_stat_envs: list[dict[str, str]] = []
        ps_envs: list[dict[str, str]] = []

        def runner(cmd, **kwargs):
            nix_seen.append(dict(kwargs["env"]))
            if cmd[:2] == ["nix", "show-config"]:
                return _completed(cmd, stdout="sandbox = true\n")
            return _completed(cmd, stdout="/nix/store/x-out\n")

        def budget_subprocess_run(cmd, **kwargs):
            env = kwargs.get("env")
            snap = dict(env) if isinstance(env, dict) else {}
            if cmd[0] == "vm_stat":
                vm_stat_envs.append(snap)
                return _completed(
                    cmd,
                    stdout=(
                        "Mach Virtual Memory Statistics: (page size of 16384 bytes)\n"
                        "Pages active: 100.\n"
                        "Pages wired down: 50.\n"
                        "Pages occupied by compressor: 25.\n"
                    ),
                )
            if cmd[0] == "ps":
                ps_envs.append(snap)
                return _completed(cmd, stdout="    1 launchd\n")
            if cmd[:2] == ["nix", "show-config"]:
                nix_seen.append(snap)
                return _completed(cmd, stdout="sandbox = true\n")
            if cmd[:2] == ["nix", "path-info"]:
                nix_seen.append(snap)
                return _completed(cmd, stdout="/nix/store/x-out\n")
            raise AssertionError(cmd)

        with mock.patch.dict(
            os.environ,
            {
                "GITHUB_TOKEN": "secret-value",
                "SSH_AUTH_SOCK": "/tmp/agent.sock",
                "PATH": os.environ["PATH"],
            },
            clear=False,
        ), mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=budget_subprocess_run,
        ):
            expected = sanitize_probe_launch_env(None)
            deadline = _preflight_deadline()
            check_probe_closed_closure(PINNED_DRV, preflight_deadline=deadline)
            check_probe_sandbox_config(preflight_deadline=deadline)
            check_probe_resources(preflight_deadline=deadline)
            check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=deadline,
            )

        self._assert_sanitized_env_snapshots(nix_seen, expected)
        self._assert_sanitized_env_snapshots(vm_stat_envs, expected)
        self._assert_sanitized_env_snapshots(ps_envs, expected)

    def test_resolve_subprocess_env_preserves_explicit_empty_mapping(self) -> None:
        self.assertEqual(resolve_subprocess_env({}), {})
        with mock.patch.dict(
            os.environ,
            {"GITHUB_TOKEN": "secret-value", "PATH": os.environ["PATH"]},
            clear=False,
        ):
            self.assertEqual(resolve_subprocess_env({}), {})
            sanitized = resolve_subprocess_env(None)
        self.assertNotIn("GITHUB_TOKEN", sanitized)

    def test_output_absent_queries_receive_launch_env(self) -> None:
        seen: list[dict[str, str]] = []
        launch_env = sanitize_probe_launch_env({"PATH": os.environ["PATH"]})
        out_path = "/nix/store/x-out"

        def preflight_side_effect(cmd, **kwargs):
            env = kwargs.get("env")
            if isinstance(env, dict):
                seen.append(dict(env))
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out_path}\n")
            return _completed(
                args,
                returncode=1,
                stderr=f"error: path '{out_path}' is not a valid store path",
            )

        with mock.patch.dict(os.environ, {"GITHUB_TOKEN": "secret-value"}, clear=False):
            from d9c_live_attribution_probe import preflight_probe_output_absent

            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=preflight_side_effect,
            ):
                result = preflight_probe_output_absent(
                    PINNED_DRV,
                    preflight_deadline=_preflight_deadline(),
                    launch_env=launch_env,
                )
        self.assertTrue(result.output_absent_proven)
        self.assertEqual(len(seen), 2)
        for snap in seen:
            self.assertNotIn("GITHUB_TOKEN", snap)
            self.assertEqual(snap, launch_env)

    def test_hook_evaluation_fail_fast_on_resource_hold(self) -> None:
        closure_calls = [0]
        sandbox_calls = [0]
        heavy_calls = [0]

        def track_closure(*args, **kwargs):
            closure_calls[0] += 1
            return True, ""

        def track_sandbox():
            sandbox_calls[0] += 1
            return True, ""

        def track_heavy():
            heavy_calls[0] += 1
            return True, ""

        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(evidence, _bound_execution_review())
            out_path = "/nix/store/x-out"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_resources",
                return_value=(False, "memory stop threshold exceeded"),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_closed_closure",
                side_effect=track_closure,
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_sandbox_config",
                side_effect=track_sandbox,
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_no_concurrent_heavy_job",
                side_effect=track_heavy,
            ):
                result = preflight_probe_execution(
                    evidence,
                    self.contract,
                )
        self.assertEqual(result.launch_decision, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertIn("resources:", result.detail)
        self.assertEqual(closure_calls[0], 0)
        self.assertEqual(sandbox_calls[0], 0)
        self.assertEqual(heavy_calls[0], 0)


if __name__ == "__main__":
    unittest.main()
