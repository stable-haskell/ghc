#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase D4 (w257-11) stage1/stage2 wiring.

``unified-ghc-flags`` (Phase C2 flag surface) and ``unified-ghc-pkgdb``
(Phase C3 package-db resolver) join the Hadrian-free stage1/stage2
bootstrap fold: both ``cabal.project.stage1`` / ``cabal.project.stage2``
name all seven unified packages, ``mk/goal0037-stage12.mk`` builds both
libraries explicitly in each stage, and
``scripts/run_goal0037_linux9_stage12.py`` refuses locally (preflight)
and remotely (wiring probes) when any unified package is unwired.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module; every leg runs locally with the network mocked out):

* regression: the exact pre-slice failure (five-package project files
  with no flag surface and no package-db resolver in the fold) is
  repaired: both project files list all seven packages, the makefile
  builds both new libraries explicitly, and the driver gates the wiring.
* positive (+): all seven ``packages:`` entries resolve to tracked
  package directories whose ``.cabal`` ``name:`` matches; ``make -n``
  dry-runs both stages with the new lib targets; the remote shell
  carries anchored wiring probes for every package plus the staged
  build and smokes; the exempt contract phrase scans clean; preflight
  passes on this checkout; a fully mocked run lands a ``pass`` receipt.
* negative (-): a legs-only project text still reports the base, flag,
  and pkgdb packages missing (token-exact, defeating the
  ``unified-ghc``-prefix substring trap); unwired project text fails
  preflight; unpinned hosts, legacy-builder mentions, and unknown argv
  fail closed; a mocked remote failure lands a ``fail`` receipt; the
  driver never invokes the legacy builder.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import py_compile
import re
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "scripts" / "run_goal0037_linux9_stage12.py"
STAGE1 = ROOT / "cabal.project.stage1"
STAGE2 = ROOT / "cabal.project.stage2"
STAGE_MK = ROOT / "mk" / "goal0037-stage12.mk"


def load_driver():
    """Import the offload driver as a module (no subprocess needed)."""
    spec = importlib.util.spec_from_file_location(
        "run_goal0037_linux9_stage12", DRIVER
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


mod = load_driver()

EXPECTED_PACKAGES = (
    "native-hs/unified-ghc",
    "native-hs/unified-ghc-backend",
    "native-hs/unified-ghc-targets",
    "native-hs/unified-ghc-services",
    "native-hs/unified-ghc-mcp",
    "native-hs/unified-ghc-flags",
    "native-hs/unified-ghc-pkgdb",
)

# Exact pre-slice shape: the five-package fold with no flag surface and
# no package-db resolver (the regression these slices repair).
FIVE_PACKAGE_TEXT = """packages: native-hs/unified-ghc
        , native-hs/unified-ghc-backend
        , native-hs/unified-ghc-targets
        , native-hs/unified-ghc-services
        , native-hs/unified-ghc-mcp
"""


def ok_proc(stdout: str = "ok\n", stderr: str = "") -> subprocess.CompletedProcess:
    """Successful fake ``run_cmd`` result."""
    return subprocess.CompletedProcess(
        args=["remote_ssh.sh"], returncode=0, stdout=stdout, stderr=stderr
    )


def fail_proc(code: int, stderr: str) -> subprocess.CompletedProcess:
    """Failed fake ``run_cmd`` result."""
    return subprocess.CompletedProcess(
        args=["remote_ssh.sh"], returncode=code, stdout="", stderr=stderr
    )


def quiet_main(argv: list[str]) -> tuple[int, str, str]:
    """Run ``main`` capturing stdio (keeps the test log readable)."""
    out, err = io.StringIO(), io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        code = mod.main(argv)
    return code, out.getvalue(), err.getvalue()


def git_show_head(path: str) -> str:
    """Read a HEAD blob (works in sparse checkouts without network)."""
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "show", f"HEAD:{path}"],
        capture_output=True, text=True, timeout=60,
    )
    assert proc.returncode == 0, f"git show HEAD:{path}: {proc.stderr}"
    return proc.stdout


class TestGoal0037W257WireRegression(unittest.TestCase):
    """Regression: the five-package fold left flags/pkgdb out of the build."""

    def test_regression_project_files_wire_all_seven(self) -> None:
        for project in (STAGE1, STAGE2):
            text = project.read_text(encoding="utf-8")
            self.assertEqual(mod.find_missing_packages(text), [],
                             f"{project.name} unwired")
            self.assertEqual(tuple(mod.UNIFIED_STAGE_PACKAGES), EXPECTED_PACKAGES)

    def test_regression_five_package_shape_is_unwired(self) -> None:
        missing = mod.find_missing_packages(FIVE_PACKAGE_TEXT)
        self.assertIn("native-hs/unified-ghc-flags", missing)
        self.assertIn("native-hs/unified-ghc-pkgdb", missing)

    def test_regression_makefile_builds_new_libs_explicitly(self) -> None:
        text = STAGE_MK.read_text(encoding="utf-8")
        for target in ("exe:unified-ghc",
                       "lib:unified-ghc-flags", "lib:unified-ghc-pkgdb"):
            self.assertIn(target, text, target)
        self.assertIn("seven-package closure", text)

    def test_regression_driver_gates_wiring(self) -> None:
        self.assertIn("native-hs/unified-ghc-flags",
                      mod.build_remote_shell("/build/x"))
        self.assertIn("native-hs/unified-ghc-pkgdb",
                      mod.build_remote_shell("/build/x"))
        notes = mod.preflight_local(ROOT)
        self.assertEqual(notes["violations"], [])


class TestGoal0037W257WirePositive(unittest.TestCase):
    """Positive (+): wired packages resolve, dry-run, probes, pass receipt."""

    def test_plus_every_package_resolves_to_tracked_cabal(self) -> None:
        for pkg in EXPECTED_PACKAGES:
            listing = subprocess.run(
                ["git", "-C", str(ROOT), "ls-tree", "HEAD", "--name-only",
                 "--", f"{pkg}/"],
                capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(listing.returncode, 0, pkg)
            self.assertIn(f"{pkg}/", listing.stdout, pkg)
            cabal_name = pkg.rsplit("/", 1)[-1]
            cabal_text = git_show_head(f"{pkg}/{cabal_name}.cabal")
            match = re.search(r"^name:\s*(\S+)\s*$", cabal_text, re.MULTILINE)
            self.assertIsNotNone(match, f"{pkg}: no name: stanza")
            self.assertEqual(match.group(1), cabal_name)

    def test_plus_make_dry_run_carries_new_lib_targets(self) -> None:
        proc = subprocess.run(
            ["make", "-n", "-f", str(STAGE_MK), "stage1", "stage2"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for target in ("exe:unified-ghc",
                       "lib:unified-ghc-flags", "lib:unified-ghc-pkgdb"):
            self.assertIn(target, proc.stdout, target)
        self.assertIn("cabal.project.stage1", proc.stdout)
        self.assertIn("cabal.project.stage2", proc.stdout)

    def test_plus_remote_shell_probes_every_package_anchored(self) -> None:
        shell = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        mod.assert_text_clean(shell, "remote build shell")
        for pkg in EXPECTED_PACKAGES:
            for project in ("cabal.project.stage1", "cabal.project.stage2"):
                self.assertIn(f"grep -q '{pkg}$' {project}", shell,
                              f"{pkg} in {project}")
        self.assertIn("make -f mk/goal0037-stage12.mk stage1 stage2", shell)
        self.assertIn("--version", shell)
        self.assertIn("--daemon", shell)

    def test_plus_exempt_contract_phrase_scans_clean(self) -> None:
        self.assertEqual(mod.find_missing_packages(""), list(EXPECTED_PACKAGES))
        mod.assert_text_clean(
            "Hadrian-free Cabal/Makefile stage1/stage2 build", "stage files"
        )

    def test_plus_preflight_passes_on_this_checkout(self) -> None:
        notes = mod.preflight_local(ROOT)
        self.assertEqual(notes["violations"], [])
        for name in ("cabal.project.stage1", "cabal.project.stage2",
                     "mk/goal0037-stage12.mk"):
            self.assertIn(name, notes["checked"], name)

    def test_plus_check_only_passes_without_network(self) -> None:
        with mock.patch.object(
            mod, "run_cmd", side_effect=AssertionError("network touched")
        ):
            code, out, _ = quiet_main(["--check-only"])
        self.assertEqual(code, 0)
        self.assertIn("check-only: ok", out)

    def test_plus_mocked_full_run_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            with mock.patch.object(
                mod, "run_cmd", side_effect=lambda argv, timeout_s: ok_proc()
            ):
                code, out, _ = quiet_main(["--out", str(receipt)])
            self.assertEqual(code, 0, out)
            self.assertIn("offload: pass", out)
            payload = json.loads(
                receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["status"], "pass")
            self.assertEqual(payload["schema"], mod.RECEIPT_SCHEMA)


class TestGoal0037W257WireNegative(unittest.TestCase):
    """Negative (-): unwired text, unpinned hosts, failures refuse."""

    def test_minus_prefix_trap_base_still_missing(self) -> None:
        # Every leg name contains ``native-hs/unified-ghc`` as a
        # substring; a substring gate would wrongly pass a file that
        # wires only the legs. Token matching still reports the base.
        legs_only = FIVE_PACKAGE_TEXT.replace(
            "packages: native-hs/unified-ghc\n", "packages: ")
        # The trap is real: substring search sees the base package here.
        self.assertIn("native-hs/unified-ghc", legs_only)
        missing = mod.find_missing_packages(legs_only)
        self.assertIn("native-hs/unified-ghc", missing)
        self.assertIn("native-hs/unified-ghc-flags", missing)
        self.assertIn("native-hs/unified-ghc-pkgdb", missing)

    def test_minus_unwired_project_text_fails_preflight(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "cabal.project.stage1").write_text(
                FIVE_PACKAGE_TEXT, encoding="utf-8")
            (root / "cabal.project.stage2").write_text(
                FIVE_PACKAGE_TEXT, encoding="utf-8")
            notes = mod.preflight_local(root)
        self.assertNotEqual(notes["violations"], [])
        self.assertTrue(any("unified-ghc-flags" in v
                            for v in notes["violations"]))

    def test_minus_unwired_preflight_refuses_offload(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            with mock.patch.object(mod, "REPO", Path(tmp)), mock.patch.object(
                mod, "run_cmd", side_effect=AssertionError("network touched")):
                (Path(tmp) / "cabal.project.stage1").write_text(
                    FIVE_PACKAGE_TEXT, encoding="utf-8")
                (Path(tmp) / "cabal.project.stage2").write_text(
                    FIVE_PACKAGE_TEXT, encoding="utf-8")
                code, _, err = quiet_main(["--out", str(receipt)])
            self.assertEqual(code, 1)
            self.assertIn("misses unified packages", err)

    def test_minus_unpinned_hosts_refused(self) -> None:
        for host in ("", "localhost", "x86_64-linux-10", "linux-10"):
            with self.assertRaises(mod.OffloadError, msg=host):
                mod.normalize_host(host)

    def test_minus_legacy_builder_mentions_refused(self) -> None:
        for dirty in ("make -f hadrian/build.mk stage1",
                      "run hadrian stage1 stage2"):
            self.assertNotEqual(mod.find_forbidden_spans(dirty), [], dirty)
            with self.assertRaises(mod.OffloadError, msg=dirty):
                mod.assert_text_clean(dirty, "remote build shell")

    def test_minus_unknown_argv_exits_two(self) -> None:
        code, _, err = quiet_main(["--bogus-flag"])
        self.assertEqual(code, 2)
        self.assertNotEqual(err, "")

    def test_minus_remote_failure_lands_fail_receipt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            steps = [ok_proc(), fail_proc(2, "make: *** [stage1] Error 2")]

            def fake_run(argv: list[str], timeout_s: float):
                return steps.pop(0)

            with mock.patch.object(mod, "run_cmd", side_effect=fake_run):
                code, _, err = quiet_main(["--out", str(receipt)])
            self.assertEqual(code, 1)
            self.assertIn("stage1/stage2", err)
            payload = json.loads(
                receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["status"], "fail")
            self.assertEqual(payload["remote_build"]["returncode"], 2)

    def test_minus_driver_never_invokes_legacy_builder(self) -> None:
        text = DRIVER.read_text(encoding="utf-8")
        lines = text.splitlines()
        docstring_end = 0
        for index, line in enumerate(lines):
            if index > 0 and line.strip().endswith('"""'):
                docstring_end = index
                break
        for match in re.finditer(r"hadrian", text, re.IGNORECASE):
            window = text[max(0, match.start() - 8):match.end() + 8].lower()
            if "hadrian-free" in window:
                continue  # exempt contract phrase, same window rule as Phase A
            line_no = text.count("\n", 0, match.start())
            line = lines[line_no]
            self.assertTrue(
                line.lstrip().startswith("#")
                or line_no <= docstring_end
                or "FORBIDDEN_BUILD_RE" in line,
                f"executable legacy-builder mention at line {line_no + 1}: "
                f"{line.strip()!r}",
            )

    def test_minus_owned_files_compile(self) -> None:
        py_compile.compile(str(DRIVER), doraise=True)
        py_compile.compile(str(__file__), doraise=True)


if __name__ == "__main__":
    unittest.main()
