# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane 36 (``pureth-pixel-unblock``).

``scripts/pureth_testsuite_bridge.py`` wires the eligible upstream
``th/`` and ``quasiquotation/`` testsuite cases through PureTH with
zero ``iserv`` and zero splice IO, turning previously ``BLOCKED``
matrix pixels into decided verdicts (``PURETH_PASS`` /
``PURETH_REFUSED_IMPURE`` / ``PURETH_DEFERRED_NEEDS_REIFY``).

Regression: the eligible universe is exactly the ``th`` +
``quasiquotation`` families, every eligible id carries a verdict, and
bridge verdicts agree byte-for-byte with the committed
``docs/reports/pureth-burndown.json`` buckets; the known effect probes
(``TH_runIO``, ``TH_Depends``, ``TH_StaticPointers``) refuse by design
while ``quasiquotation/qq001`` and ``TH_spliceE1`` pass.

Positive (+): real TH/QQ expansion through the built ``ghc-pure-th``
driver -- quote ``[| 1 + 2 |]`` and blessed quasiquote
``[sql|select 1|]`` gate clean, expand deterministically, and leave a
failing ``iserv`` shim on ``PATH`` uninvoked.

Negative (-): genuinely impure ``$(runIO x)`` and unknown-quoter
``[evil|payload|]`` splices refuse fail-closed (nonzero exit, gate
category on stderr) with the same ``iserv`` shim untouched, and empty
input fails closed as a parse error.

Zero-``iserv`` (``INV-COMP-006``): every live leg runs with a ``PATH``
whose only entries are logging toolchain shims and
``/nonexistent-poison``, then asserts the shim log stayed empty.
"""

from __future__ import annotations

import ast
import importlib.util
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BRIDGE = ROOT / "scripts" / "pureth_testsuite_bridge.py"
CATALOG = ROOT / "docs/testing/testsuite-catalog.json"
REPORT = ROOT / "docs/reports" / "pureth-burndown.json"
GATE_SOURCE = ROOT / "native-hs" / "pure-th" / "PureThImpurityGate.hs"
DRIVER = ROOT / ".build" / "native-cli" / "bin" / "ghc-pure-th"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "pure-th-check"
BURN_DOWN_SCRIPT = ROOT / "scripts" / "run_pureth_burndown.py"

PURETH_PASS = "PURETH_PASS"
PURETH_REFUSED = "PURETH_REFUSED_IMPURE"
PURETH_DEFERRED = "PURETH_DEFERRED_NEEDS_REIFY"

# (test id, expected verdict): the exact-effect regression corpus.
REFUSE_CORPUS = [
    "th:TH_runIO",
    "th:TH_Depends",
    "th:TH_StaticPointers",
    "th:TH_StaticPointers02",
    "th:TH_finalizer",
    "th:TH_foreignCallingConventions",
    "th:TH_ghci1",
]
PASS_CORPUS = [
    "quasiquotation/qq001:qq001",
    "quasiquotation/T4491:T4491",
    "th:TH_spliceE1",
    "th:TH_Lift",
    "th:TH_mkName",
]
DEFER_CORPUS = [
    "th:TH_reifyInstances",
    "th:TH_lookupName",
    "th:TH_Roles1",
    "th:TH_TyInstWhere1",
]

# (label, unit source): pure shapes expanded live through the driver.
PURE_LIVE = [
    ("expr-quote", "[| 1 + 2 |]"),
    ("blessed-qq", "[sql|select 1|]"),
    ("typed-quote", "[|| 1 + 2 ||]"),
    ("decl-quote", "[d| f x = x + 1 |]"),
    ("pat-quote", "[p| Just y |]"),
    ("type-quote", "[t| Int -> Bool |]"),
]

# (label, unit source, expected gate category): impure shapes refused live.
IMPURE_LIVE = [
    ("runio", "$(runIO x)", "CatRunIO"),
    ("runq", "$(runQ x)", "CatRunIO"),
    ("unknown-quoter", "[evil|payload|]", "CatRunIO"),
    ("foreign-import", "[d| foreign import ccall foo :: Int -> IO Int |]", "CatForeignImport"),
    ("sysinfo", "[| System.Info.os |]", "CatSystemInfo"),
]

SHIM_NAMES = (
    "iserv",
    "ghc-iserv",
    "ghc-iserv-dyn",
    "java",
    "dotnet",
    "wasmtime",
    "python3",
)


def _load_bridge():
    spec = importlib.util.spec_from_file_location("pureth_testsuite_bridge", BRIDGE)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["pureth_testsuite_bridge"] = mod
    spec.loader.exec_module(mod)
    return mod


bridge = _load_bridge()


def _catalog_tests():
    return json.loads(CATALOG.read_text(encoding="utf-8"))["tests"]


def _report():
    return json.loads(REPORT.read_text(encoding="utf-8"))


def _poisoned_env(shimdir: Path) -> dict:
    shimdir.mkdir(parents=True, exist_ok=True)
    log = shimdir / "shim.log"
    if log.exists():
        log.unlink()
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n" + 'echo "SHIM_HIT $0 $@" >> "' + str(log) + '"\n' + "exit 99\n",
            encoding="utf-8",
        )
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    env = {"PATH": str(shimdir) + ":/nonexistent-poison"}
    for key in ("HOME", "TMPDIR", "LANG", "LC_ALL", "TZ"):
        if key in os.environ:
            env[key] = os.environ[key]
    return env


def _shim_hits(shimdir: Path) -> int:
    log = shimdir / "shim.log"
    if not log.exists():
        return 0
    return len([line for line in log.read_text(encoding="utf-8").splitlines() if line.strip()])


def _ensure_binaries() -> None:
    if DRIVER.is_file() and CHECK_BIN.is_file():
        return
    proc = subprocess.run(
        [sys.executable, str(BURN_DOWN_SCRIPT), "--no-verify"],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=ROOT,
    )
    assert proc.returncode == 0, "burndown build failed:\n" + proc.stderr[-3000:]


def _pinned_ghc() -> Path | None:
    try:
        manifest = json.loads((ROOT / "artifacts/native-ghc/manifest.json").read_text())
        candidate = Path(str(manifest["binary_path"]))
        if candidate.is_file():
            return candidate
    except (OSError, ValueError, KeyError, TypeError):
        pass
    import shutil as _shutil

    found = _shutil.which("ghc")
    return Path(found) if found else None


class RegressionTest(unittest.TestCase):
    def test_eligible_universe_is_exactly_th_and_qq(self):
        """Only th/ and quasiquotation/ suites route through the bridge."""
        tests = _catalog_tests()
        universe = bridge.select_eligible(tests)
        self.assertGreater(len(universe), 0, "eligible universe must be non-empty")
        for test in universe:
            suite = str(test.get("s", ""))
            self.assertTrue(
                suite == "th" or suite.startswith("th/")
                or suite == "quasiquotation" or suite.startswith("quasiquotation/"),
                "ineligible suite in bridge universe: " + suite,
            )
        by_id = {t["id"] for t in universe}
        for test in tests:
            suite = str(test.get("s", ""))
            if suite == "th" or suite.startswith("th/") \
                    or suite == "quasiquotation" or suite.startswith("quasiquotation/"):
                self.assertIn(test["id"], by_id, "eligible test missing: " + test["id"])

    def test_every_eligible_id_carries_a_verdict(self):
        """No eligible pixel stays unclassified (the lane-36 defect)."""
        tests = _catalog_tests()
        for test in bridge.select_eligible(tests):
            verdict, _reason, _hint = bridge.classify(test)
            self.assertIn(verdict, (PURETH_PASS, PURETH_REFUSED, PURETH_DEFERRED))

    def test_verdicts_agree_with_committed_burndown(self):
        """Bridge verdicts match the burndown buckets for the eligible universe."""
        report = _report()
        by_id = {e["id"]: e["bucket"] for e in report.get("tests", [])}
        bucket_of = {
            PURETH_PASS: "pure-admitted",
            PURETH_REFUSED: "impure-refused-by-design",
            PURETH_DEFERRED: "needs-reify-extension",
        }
        for test in bridge.select_eligible(_catalog_tests()):
            verdict, _reason, _hint = bridge.classify(test)
            self.assertIn(test["id"], by_id, "eligible test missing from burndown: " + test["id"])
            self.assertEqual(by_id[test["id"]], bucket_of[verdict],
                             "bridge/burndown disagree on " + test["id"])

    def test_effect_corpus_verdicts(self):
        by_id = {t["id"]: t for t in _catalog_tests()}
        for test_id in REFUSE_CORPUS:
            self.assertIn(test_id, by_id, test_id + " missing from catalog")
            self.assertEqual(bridge.classify(by_id[test_id])[0], PURETH_REFUSED,
                             test_id + " must refuse by design")
        for test_id in PASS_CORPUS:
            self.assertIn(test_id, by_id, test_id + " missing from catalog")
            self.assertEqual(bridge.classify(by_id[test_id])[0], PURETH_PASS,
                             test_id + " must pass")
        for test_id in DEFER_CORPUS:
            self.assertIn(test_id, by_id, test_id + " missing from catalog")
            self.assertEqual(bridge.classify(by_id[test_id])[0], PURETH_DEFERRED,
                             test_id + " must defer to the reify extension")

    def test_burndown_carries_lane36_bridge_section(self):
        """The committed burndown records the lane-36 bridge summary."""
        section = _report().get("bridge", {})
        self.assertEqual(section.get("lane"), "lane36-pureth-pixel-unblock")
        self.assertEqual(section.get("generator"), "scripts/pureth_testsuite_bridge.py")
        live = bridge.run_bridge(verify=False)
        self.assertEqual(section.get("eligible_th_qq"), live["universe"]["eligible"])
        self.assertEqual(section.get("unblocked_pass"), live["verdicts"][PURETH_PASS])
        self.assertEqual(section.get("refused_impure_by_design"), live["verdicts"][PURETH_REFUSED])
        self.assertEqual(section.get("deferred_needs_reify"), live["verdicts"][PURETH_DEFERRED])
        verification = section.get("verification", {})
        self.assertEqual(verification.get("shim_invocations"), 0,
                         "bridge section must record zero iserv")

    def test_bridge_module_is_stdlib_only(self):
        """The matrix seam stays dependency-free (stdlib only, like its sibling)."""
        tree = ast.parse(BRIDGE.read_text(encoding="utf-8"))
        allowed = {"__future__", "argparse", "hashlib", "json", "os", "shutil", "stat",
                   "subprocess", "sys", "tempfile", "pathlib", "run_pureth_burndown"}
        imported = set()
        for node in ast.walk(tree):
            if isinstance(node, ast.Import):
                imported.update(a.name.split(".")[0] for a in node.names)
            elif isinstance(node, ast.ImportFrom) and node.module:
                imported.add(node.module.split(".")[0])
        self.assertEqual(imported - allowed, set(),
                         "bridge must stay stdlib-only, found: %r" % (imported - allowed,))


class PositiveTest(unittest.TestCase):
    def test_classification_deterministic(self):
        tests = bridge.select_eligible(_catalog_tests())
        first = [(t["id"],) + bridge.classify(t) for t in tests]
        second = [(t["id"],) + bridge.classify(t) for t in tests]
        self.assertEqual(first, second, "bridge classify must be a pure function")

    def test_check_mode_green(self):
        proc = subprocess.run(
            [sys.executable, str(BRIDGE), "--check"],
            capture_output=True, text=True, timeout=120, cwd=ROOT,
        )
        self.assertEqual(proc.returncode, 0, "bridge --check failed:\n" + proc.stderr[-2000:])

    def test_live_expansion_under_failing_iserv_shim(self):
        """Real TH/QQ expansion with iserv shadowed by a failing shim."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned compiler available; live expansion deferred")
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-pixel-live-") as tmp:
            tmpdir = Path(tmp)
            shimdir = tmpdir / "shims"
            env = _poisoned_env(shimdir)
            for label, source in PURE_LIVE:
                probe = tmpdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                gate = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(gate.returncode, 0,
                                 label + " must gate clean:\n" + gate.stderr[-2000:])
                self.assertEqual(gate.stdout.strip(), "hermetic: clean")
                first = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                second = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(first.returncode, 0,
                                 label + " must expand:\n" + first.stderr[-2000:])
                self.assertEqual(first.stdout, second.stdout,
                                 label + " expansion must be deterministic")
                self.assertTrue(first.stdout.strip(), label + " expansion must be non-empty")
            self.assertEqual(_shim_hits(shimdir), 0, "iserv shim must stay uninvoked")


class NegativeTest(unittest.TestCase):
    def test_impure_splices_refuse_fail_closed(self):
        """runIO / unknown-quoter / FFI shapes fail closed with attribution."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned compiler available; live refusal deferred")
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-pixel-refuse-") as tmp:
            tmpdir = Path(tmp)
            shimdir = tmpdir / "shims"
            env = _poisoned_env(shimdir)
            for label, source, category in IMPURE_LIVE:
                probe = tmpdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                proc = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertNotEqual(proc.returncode, 0, label + " must refuse")
                combined = proc.stdout + proc.stderr
                self.assertIn(category, combined,
                              label + " must name " + category + ":\n" + combined[-2000:])
                twice = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual((proc.returncode, combined),
                                 (twice.returncode, twice.stdout + twice.stderr),
                                 label + " refusal must be deterministic")
            self.assertEqual(_shim_hits(shimdir), 0, "iserv shim must stay uninvoked")
            gate_src = GATE_SOURCE.read_text(encoding="utf-8")
            for _label, _source, category in IMPURE_LIVE:
                self.assertIn(category, gate_src,
                              category + " must be a banned-table category")

    def test_empty_input_fails_closed(self):
        if _pinned_ghc() is None:
            self.skipTest("no pinned compiler available; live refusal deferred")
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-pixel-empty-") as tmp:
            tmpdir = Path(tmp)
            shimdir = tmpdir / "shims"
            env = _poisoned_env(shimdir)
            probe = tmpdir / "empty.unit"
            probe.write_text("", encoding="utf-8")
            proc = subprocess.run(
                [str(DRIVER), "--check-hermetic", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            self.assertNotEqual(proc.returncode, 0, "empty input must fail")
            self.assertIn("parse error", proc.stdout + proc.stderr,
                          "empty input must report a parse error")
            self.assertEqual(_shim_hits(shimdir), 0, "iserv shim must stay uninvoked")


if __name__ == "__main__":
    unittest.main()
