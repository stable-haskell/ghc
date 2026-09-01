#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""049000Z: reusable default-store path-info evaluator; raw 047 frozen.

047 evaluate_success hardcoded:

    nix path-info --store local EXPECTED_OUT

On multi-user Nix that argv fails with big-lock Permission denied while
default-store ``nix path-info EXPECTED_OUT`` succeeds. Raw 047
outcome.json records path_info_ok=false / success=false (INVALID as
recorded).

Production ``path_info_ok`` calls exactly ``['nix','path-info',EXPECTED]``.
It must not probe ``--store local`` first or fall back.
``legacy_path_info_ok`` is the 047-as-run characterization only.

This suite must not import or wire the evaluator into 047 supervisor
scripts.

Explicit noncoverage of 34 minority seeds and 88 stage1 non-hi. Not AC6.
No nix-build. No same-drv --check.
"""
from __future__ import annotations

import hashlib
import importlib
import inspect
import json
import sys
import unittest
from pathlib import Path
from types import SimpleNamespace


def makefile_target_prerequisites(text: str, target: str) -> list[str]:
    """Parse GNU Make prerequisite names from the first ``target:`` rule line.

    Comment-stripped RHS split. Ignores recipe lines and other targets whose
    names merely contain ``target`` as a substring.
    """
    prefix = target + ":"
    for raw in text.splitlines():
        if not raw.startswith(prefix):
            continue
        rest = raw[len(prefix) :]
        if rest.startswith("="):
            continue
        return rest.split("##", 1)[0].split()
    raise AssertionError(f"no {target!r} rule line")

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
MAKEFILE = ROOT / "Makefile"
EV047 = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-09-01T047000Z-0020-rev49-o3-f1-first-realization-standing-auth-package"
)
EV049 = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-09-01T049000Z-0020-rev49-o3-f1-path-info-evaluator-tdd"
)
EXPECTED = "/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14"
LOCAL_LOCK_ERR = (
    'error: opening lock file "/nix/var/nix/db/big-lock": Permission denied\n'
)
PRODUCTION_ARGV = ["nix", "path-info", EXPECTED]
# SHA-256 of a685b12 raw 047 execution files. Do not edit those files.
RAW_047_SHA256 = {
    "outcome.json": (
        "e5c696007d3e5934563f42910005571222e892644dc2d719b86a2110dc94f253"
    ),
    "supervise_nix_build.py": (
        "157df7eb64868b85b21bae2afc078df376a9a297048572ce3feb698a618d57dd"
    ),
    "reattach_supervise.py": (
        "b76a24e63ab1f16ac6698d2c048826e14460b85275c7e089fc46392f91ebb3de"
    ),
}
# Genuine RED captured while scripts/nix_realization_evaluate.py was absent.
# Do not overwrite oracle/.../049000Z.../red-unittest.log.
RED_UNITTEST_LOG_SHA256 = (
    "4882018b08bdd6d1c224a0df56fc7ebaf2b7db424a8e21c99e9f0dbe132b3bf4"
)
# Rejected local-first/fallback draft. Not production.
PRESERVED_FALLBACK_EVALUATOR_SHA256 = (
    "89cda90452b84c604127fdbed90e65f737fd75669997c7b29cd7fdd18e1b8f6d"
)


def _proc(*, rc: int, stdout: str = "", stderr: str = "") -> SimpleNamespace:
    return SimpleNamespace(returncode=rc, stdout=stdout, stderr=stderr)


def _runner(
    *,
    local_rc: int = 1,
    local_err: str = LOCAL_LOCK_ERR,
    default_rc: int = 1,
    default_out: str = "",
    default_err: str = "",
    raise_exc: BaseException | None = None,
):
    calls: list[list[str]] = []

    def run(argv, **_kwargs):
        calls.append(list(argv))
        if raise_exc is not None:
            raise raise_exc
        if argv[:4] == ["nix", "path-info", "--store", "local"]:
            local_out = EXPECTED + "\n" if local_rc == 0 else ""
            return _proc(rc=local_rc, stdout=local_out, stderr=local_err)
        if list(argv) == PRODUCTION_ARGV:
            return _proc(rc=default_rc, stdout=default_out, stderr=default_err)
        if argv[:2] == ["nix", "path-info"]:
            raise AssertionError(f"non-production path-info argv {argv!r}")
        raise AssertionError(f"unexpected argv {argv!r}")

    run.calls = calls  # type: ignore[attr-defined]
    return run


def _load_nre():
    if str(SCRIPTS) not in sys.path:
        sys.path.insert(0, str(SCRIPTS))
    import nix_realization_evaluate as nre  # noqa: PLC0415

    return importlib.reload(nre)


class Raw047ByteIdentityTests(unittest.TestCase):
    """Raw 047 execution files stay a685b12 bytes. No evaluator wiring."""

    def test_raw_047_execution_files_sha256(self) -> None:
        for name, expected_sha in RAW_047_SHA256.items():
            path = EV047 / name
            got = hashlib.sha256(path.read_bytes()).hexdigest()
            self.assertEqual(got, expected_sha, name)

    def test_047_outcome_json_remains_invalid_as_recorded(self) -> None:
        raw = json.loads((EV047 / "outcome.json").read_text(encoding="utf-8"))
        self.assertIs(raw["path_info_ok"], False)
        self.assertIs(raw["success"], False)
        self.assertIs(raw["valid_realization"], False)
        self.assertIs(raw["bin_ghc_ok"], True)
        self.assertEqual(raw["nix_exit"], 0)
        self.assertIn("Permission denied", raw.get("path_info_stderr") or "")

    def test_047_supervisors_do_not_import_reusable_evaluator(self) -> None:
        for name in ("supervise_nix_build.py", "reattach_supervise.py"):
            src = (EV047 / name).read_text(encoding="utf-8")
            self.assertNotIn("nix_realization_evaluate", src, name)


class PreservedRedRecordTests(unittest.TestCase):
    """RED from before scripts/nix_realization_evaluate.py existed."""

    def test_red_unittest_log_sha256_frozen(self) -> None:
        path = EV049 / "red-unittest.log"
        got = hashlib.sha256(path.read_bytes()).hexdigest()
        self.assertEqual(got, RED_UNITTEST_LOG_SHA256)

    def test_red_record_is_modulenotfound_before_evaluator_existed(self) -> None:
        text = (EV049 / "red-unittest.log").read_text(encoding="utf-8")
        self.assertIn(
            "ModuleNotFoundError: No module named 'nix_realization_evaluate'",
            text,
        )
        self.assertIn("FAILED (errors=4)", text)
        self.assertIn("Ran 7 tests", text)

    def test_production_evaluator_is_not_preserved_fallback_draft(self) -> None:
        prod = hashlib.sha256(
            (SCRIPTS / "nix_realization_evaluate.py").read_bytes()
        ).hexdigest()
        preserved = hashlib.sha256(
            (EV049 / "preserved-nix_realization_evaluate.py").read_bytes()
        ).hexdigest()
        self.assertEqual(preserved, PRESERVED_FALLBACK_EVALUATOR_SHA256)
        self.assertNotEqual(prod, PRESERVED_FALLBACK_EVALUATOR_SHA256)


class MakefileWiringTests(unittest.TestCase):
    def test_check_runs_this_suite(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("nix-realization-evaluate-check", text)
        self.assertIn(
            "tests.provenance.test_nix_path_info_store_local_049000Z",
            text,
        )

    def test_nix_realization_evaluate_check_is_prerequisite_of_check(self) -> None:
        prereqs = makefile_target_prerequisites(
            MAKEFILE.read_text(encoding="utf-8"), "check"
        )
        self.assertIn("nix-realization-evaluate-check", prereqs)

    def test_separated_substrings_are_not_check_prerequisites(self) -> None:
        fake = (
            "nix-realization-evaluate-check: ## not a check prereq\n"
            "\t@$(PYTHON) -m unittest "
            "tests.provenance.test_nix_path_info_store_local_049000Z -v\n"
            "check: validate source-verify\n"
        )
        self.assertIn("nix-realization-evaluate-check", fake)
        self.assertIn(
            "tests.provenance.test_nix_path_info_store_local_049000Z", fake
        )
        prereqs = makefile_target_prerequisites(fake, "check")
        self.assertEqual(prereqs, ["validate", "source-verify"])
        self.assertNotIn("nix-realization-evaluate-check", prereqs)


class LegacyStoreLocalOnlyTests(unittest.TestCase):
    """047-as-run exclusive --store local, via reusable legacy helper."""

    def test_legacy_probe_false_when_local_permission_denied_even_if_default_ok(self) -> None:
        nre = _load_nre()
        run = _runner(
            local_rc=1,
            local_err=LOCAL_LOCK_ERR,
            default_rc=0,
            default_out=EXPECTED + "\n",
        )
        ok, err = nre.legacy_path_info_ok(EXPECTED, run=run)
        self.assertFalse(ok)
        self.assertIn("Permission denied", err)
        self.assertEqual(
            run.calls,  # type: ignore[attr-defined]
            [["nix", "path-info", "--store", "local", EXPECTED]],
        )


class PathInfoProbeTests(unittest.TestCase):
    def test_production_argv_is_exactly_nix_path_info_expected(self) -> None:
        nre = _load_nre()
        run = _runner(default_rc=0, default_out=EXPECTED + "\n")
        ok, err = nre.path_info_ok(EXPECTED, run=run)
        self.assertTrue(ok)
        self.assertEqual(err, "")
        self.assertEqual(run.calls, [PRODUCTION_ARGV])  # type: ignore[attr-defined]

    def test_ok_when_store_local_would_fail_and_default_store_succeeds(self) -> None:
        nre = _load_nre()
        run = _runner(
            local_rc=1,
            local_err=LOCAL_LOCK_ERR,
            default_rc=0,
            default_out=EXPECTED + "\n",
        )
        ok, err = nre.path_info_ok(EXPECTED, run=run)
        self.assertTrue(ok)
        self.assertEqual(err, "")
        self.assertEqual(run.calls, [PRODUCTION_ARGV])  # type: ignore[attr-defined]

    def test_production_source_does_not_probe_or_fall_back_to_store_local(self) -> None:
        nre = _load_nre()
        src = inspect.getsource(nre.path_info_ok)
        self.assertNotIn("--store", src)
        self.assertNotIn("local", src)
        self.assertNotIn("legacy_path_info_ok", src)

    def test_legacy_source_is_exclusive_store_local(self) -> None:
        nre = _load_nre()
        src = inspect.getsource(nre.legacy_path_info_ok)
        self.assertIn("--store", src)
        self.assertIn("local", src)

    def test_does_not_probe_store_local(self) -> None:
        nre = _load_nre()
        run = _runner(
            local_rc=0,
            local_err="",
            default_rc=0,
            default_out=EXPECTED + "\n",
        )
        nre.path_info_ok(EXPECTED, run=run)
        for argv in run.calls:  # type: ignore[attr-defined]
            self.assertNotEqual(argv[:4], ["nix", "path-info", "--store", "local"])
        self.assertEqual(run.calls, [PRODUCTION_ARGV])  # type: ignore[attr-defined]

    def test_adjacent_success_exact_line(self) -> None:
        nre = _load_nre()
        run = _runner(
            default_rc=0,
            default_out=EXPECTED + "\n/nix/store/other-unrelated\n",
        )
        ok, err = nre.path_info_ok(EXPECTED, run=run)
        self.assertTrue(ok)
        self.assertEqual(err, "")

    def test_default_store_failure_is_not_ok(self) -> None:
        nre = _load_nre()
        run = _runner(
            local_rc=0,
            local_err="",
            default_rc=1,
            default_out="",
            default_err="error: path does not exist\n",
        )
        ok, err = nre.path_info_ok(EXPECTED, run=run)
        self.assertFalse(ok)
        self.assertTrue(err)
        self.assertEqual(run.calls, [PRODUCTION_ARGV])  # type: ignore[attr-defined]

    def test_prefix_containing_output_line_rejected(self) -> None:
        nre = _load_nre()
        run = _runner(default_rc=0, default_out=EXPECTED + "-extra\n")
        ok, _err = nre.path_info_ok(EXPECTED, run=run)
        self.assertFalse(ok)

    def test_wrong_store_path_line_rejected(self) -> None:
        nre = _load_nre()
        run = _runner(
            default_rc=0,
            default_out="/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14\n",
        )
        ok, _err = nre.path_info_ok(EXPECTED, run=run)
        self.assertFalse(ok)

    def test_truncated_prefix_of_expected_rejected(self) -> None:
        nre = _load_nre()
        run = _runner(default_rc=0, default_out=EXPECTED[:-1] + "\n")
        ok, _err = nre.path_info_ok(EXPECTED, run=run)
        self.assertFalse(ok)

    def test_runner_exception_fails_closed(self) -> None:
        nre = _load_nre()
        run = _runner(raise_exc=OSError("nix unavailable"))
        ok, err = nre.path_info_ok(EXPECTED, run=run)
        self.assertFalse(ok)
        self.assertIn("OSError", err)
        self.assertIn("nix unavailable", err)


if __name__ == "__main__":
    unittest.main()
