# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the PureTH TH/QuasiQuotes burndown runner.

``scripts/run_pureth_burndown.py`` categorizes every upstream TH/QQ test
from ``docs/testing/testsuite-catalog.json`` (the ``req_th``-gated tests
plus the ``th`` / ``quasiquotation`` / ``template-haskell`` family
suites) into ``pure-admitted``, ``impure-refused-by-design`` and
``needs-reify-extension``, runs the pure-admitted subset through the
real PureTH stack with zero ``iserv``, and writes
``docs/reports/pureth-burndown.json``.

Regression: the stale work-order figure (~334 ``req_th`` tests) is not
the contract -- the contract is *every* ``req_th``-gated catalog test
appears in the report, the three buckets partition the universe, and
the known effect/reify probes (``TH_runIO``, ``TH_Depends``,
``TH_finalizer*``, ``TH_foreign*``, ``TH_ghci1``, ``TH_StaticPointers``,
``TH_reifyInstances``, ``TH_lookupName``, ``TH_Roles1``,
``TH_TyInstWhere1``) land in their documented buckets.

Positive (+): classification is deterministic across runs and matches
the committed report (``--check`` green); every pure-admitted shape
passes the real ``ghc-pure-th`` gate and expands byte-identically under
a poisoned ``PATH`` with zero shim invocations; the committed
``pure-th-check`` acceptance counts hold.

Negative (-): a truncated catalog fails closed; impure, unknown-quoter
and ill-scoped probes refuse fail-closed under the poisoned ``PATH``;
every impure reason maps to a banned-table category in
``PureThImpurityGate.hs``.

Zero-``iserv`` (``INV-COMP-006``): the live legs run with a ``PATH``
whose only entries are logging toolchain shims and
``/nonexistent-poison``, then assert the shim log stayed empty.
"""

from __future__ import annotations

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
SCRIPT = ROOT / "scripts" / "run_pureth_burndown.py"
CATALOG = ROOT / "docs/testing/testsuite-catalog.json"
REPORT = ROOT / "docs/reports" / "pureth-burndown.json"
GATE_SOURCE = ROOT / "native-hs" / "pure-th" / "PureThImpurityGate.hs"
DRIVER = ROOT / ".build" / "native-cli" / "bin" / "ghc-pure-th"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "pure-th-check"

PURE = "pure-admitted"
IMPURE = "impure-refused-by-design"
REIFY = "needs-reify-extension"

SHIM_NAMES = (
    "iserv",
    "ghc-iserv",
    "ghc-iserv-dyn",
    "java",
    "dotnet",
    "wasmtime",
    "python3",
)

# (test id, expected bucket): the exact-effect regression corpus.
IMPURE_CORPUS = [
    "th:TH_runIO",
    "th:TH_Depends",
    "th:TH_finalizer",
    "th:TH_finalizer2",
    "th:TH_foreignCallingConventions",
    "th:TH_foreignInterruptible",
    "th:TH_ghci1",
    "th:TH_StaticPointers",
    "th:TH_StaticPointers02",
]
REIFY_CORPUS = [
    "th:TH_reifyDecl1",
    "th:TH_reifyInstances",
    "th:TH_reifyLocalDefs",
    "th:TH_lookupName",
    "th:TH_nameSpace",
    "th:TH_Roles1",
    "th:TH_TyInstWhere1",
    "th:TH_implicitParams",
    "th:TH_overlaps",
]
PURE_CORPUS = [
    "th:TH_spliceE1",
    "th:TH_spliceDecl1",
    "th:TH_mkName",
    "th:TH_Lift",
    "th:TH_dataD1",
]


def _load_script():
    spec = importlib.util.spec_from_file_location("run_pureth_burndown", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["run_pureth_burndown"] = mod
    spec.loader.exec_module(mod)
    return mod


burndown = _load_script()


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
        [sys.executable, str(SCRIPT), "--no-verify"],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=ROOT,
    )
    assert proc.returncode == 0, "burndown build failed:\n" + proc.stderr[-3000:]


class RegressionTest(unittest.TestCase):
    def test_every_req_th_test_covered(self):
        """The stale ~334 figure is not the contract: all live req_th tests classify."""
        tests = _catalog_tests()
        required = sorted(t["id"] for t in tests if "req_th" in (t.get("g") or []))
        self.assertGreater(len(required), 0, "catalog has no req_th tests")
        by_id = {e["id"]: e for e in _report()["tests"]}
        missing = [i for i in required if i not in by_id]
        self.assertEqual(missing, [], "req_th tests missing from burndown")

    def test_buckets_partition_universe(self):
        report = _report()
        tests = _catalog_tests()
        universe = sorted(t["id"] for t in burndown.select_universe(tests))
        table_ids = sorted(e["id"] for e in report["tests"])
        self.assertEqual(table_ids, universe, "report table must equal the universe")
        for bucket, payload in report["categories"].items():
            self.assertEqual(
                sorted(payload["test_ids"]),
                sorted(e["id"] for e in report["tests"] if e["bucket"] == bucket),
                "category index disagrees with table for " + bucket,
            )
        total = sum(payload["count"] for payload in report["categories"].values())
        self.assertEqual(total, len(universe), "bucket counts must sum to the universe")

    def test_impure_corpus_refused_by_design(self):
        by_id = {e["id"]: e for e in _report()["tests"]}
        for test_id in IMPURE_CORPUS:
            self.assertIn(test_id, by_id, test_id + " missing from burndown")
            self.assertEqual(
                by_id[test_id]["bucket"], IMPURE, test_id + " must refuse by design"
            )

    def test_reify_corpus_needs_extension(self):
        by_id = {e["id"]: e for e in _report()["tests"]}
        for test_id in REIFY_CORPUS:
            self.assertIn(test_id, by_id, test_id + " missing from burndown")
            self.assertEqual(
                by_id[test_id]["bucket"], REIFY, test_id + " must need reify extension"
            )

    def test_pure_corpus_admitted(self):
        by_id = {e["id"]: e for e in _report()["tests"]}
        for test_id in PURE_CORPUS:
            self.assertIn(test_id, by_id, test_id + " missing from burndown")
            entry = by_id[test_id]
            self.assertEqual(entry["bucket"], PURE, test_id + " must admit")
            self.assertIn("shape_hint", entry, test_id + " needs a verified shape hint")


class PositiveTest(unittest.TestCase):
    def test_classification_deterministic(self):
        tests = _catalog_tests()
        first = [(t["id"],) + burndown.classify(t) for t in burndown.select_universe(tests)]
        second = [(t["id"],) + burndown.classify(t) for t in burndown.select_universe(tests)]
        self.assertEqual(first, second, "classifier must be a pure function of the catalog")

    def test_check_mode_green(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), "--check"],
            capture_output=True,
            text=True,
            timeout=120,
            cwd=ROOT,
        )
        self.assertEqual(proc.returncode, 0, "--check must pass:\n" + proc.stderr[-2000:])
        self.assertIn("in sync", proc.stdout)

    def test_report_verification_green(self):
        verification = _report()["verification"]
        self.assertIsNotNone(verification, "report must carry live verification")
        counts = verification["pure_th_check"]
        self.assertGreaterEqual(counts["assertions"], 1000, "acceptance must run 1000+ assertions")
        self.assertEqual(counts["failures"], 0, "acceptance must have zero failures")
        self.assertEqual(counts["skips"], 0, "acceptance must have zero skips")
        self.assertEqual(verification["shim_invocations"], 0, "zero shim hits required")

    def test_every_pure_shape_verified_live(self):
        verification = _report()["verification"]
        live_shapes = {
            p["label"] for p in verification["probes"] if p["mode"] == "pure"
        }
        needed = set()
        for entry in _report()["tests"]:
            if entry["bucket"] == PURE:
                needed.add(entry["shape_hint"])
        hint_to_probe = {
            "expr-splice": "expr-quote",
            "decl-splice": "decl-quote",
            "typed-quote": "typed-quote",
            "quote-pat": "pat-quote",
            "quote-type": "type-quote",
            "reify-expr": "expr-quote",
            "blessed-qq": "blessed-qq-sql",
        }
        for hint in needed:
            self.assertIn(
                hint_to_probe[hint], live_shapes, "shape hint " + hint + " has no live probe"
            )

    def test_pure_probes_pass_poisoned(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-burndown-test-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            cases = [
                ("expr-quote", "[| 1 + 2 |]", "(1 + 2)"),
                ("blessed-qq", "[sql|select 1|]", '(Database.query "select 1")'),
                ("decl-quote", "[d| f x = x |]", "f x = x where"),
            ]
            for label, source, want_fragment in cases:
                probe = workdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                gate = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                    env=env,
                )
                self.assertEqual(gate.returncode, 0, label + " gate refused:\n" + gate.stderr)
                expand = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                    env=env,
                )
                self.assertEqual(expand.returncode, 0, label + " expand failed:\n" + expand.stderr)
                self.assertIn(want_fragment, expand.stdout, label + " expansion changed")
                again = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                    env=env,
                )
                self.assertEqual(expand.stdout, again.stdout, label + " must expand deterministically")
            self.assertEqual(_shim_hits(workdir / "shims"), 0, "no shim may fire")


class NegativeTest(unittest.TestCase):
    def test_truncated_catalog_fails_closed(self):
        with tempfile.TemporaryDirectory(prefix="pureth-burndown-neg-") as tmp:
            broken = Path(tmp) / "catalog.json"
            broken.write_text('{"tests": [{"id": ', encoding="utf-8")
            proc = subprocess.run(
                [
                    sys.executable,
                    str(SCRIPT),
                    "--catalog",
                    str(broken),
                    "--out",
                    str(Path(tmp) / "out.json"),
                    "--no-verify",
                ],
                capture_output=True,
                text=True,
                timeout=120,
                cwd=ROOT,
            )
            self.assertNotEqual(proc.returncode, 0, "truncated catalog must fail closed")
            self.assertFalse((Path(tmp) / "out.json").exists(), "no report on corrupt input")

    def test_impure_probes_refuse_poisoned(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-burndown-neg-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            cases = [
                ("runio", "$(runIO x)", "CatRunIO"),
                ("staticptr", "[| StaticPtr x |]", "CatForeignPtr"),
                ("dependent-file", "[| qAddDependentFile x |]", "CatFileIO"),
                ("storable", "[| peekByteOff x |]", "CatStorable"),
                ("iserv", "[| iserv x |]", "CatIservRpc"),
                ("foreign-import", "[d| foreign import ccall f :: Int -> IO Int |]", "CatForeignImport"),
                ("unknown-quoter", "[evil|runIO now|]", "CatRunIO"),
                ("empty", "", "parse error"),
                ("unclosed-quasi", "[sql|select 1", "parse error"),
            ]
            for label, source, want in cases:
                probe = workdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                proc = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                    env=env,
                )
                self.assertNotEqual(proc.returncode, 0, label + " must refuse")
                self.assertIn(want, proc.stderr + proc.stdout, label + " must name " + want)
            self.assertEqual(_shim_hits(workdir / "shims"), 0, "refusals must not exec shims")

    def test_impure_reasons_match_gate_banned_table(self):
        source = GATE_SOURCE.read_text(encoding="utf-8")
        report = _report()
        reasons = {e["reason"] for e in report["tests"] if e["bucket"] == IMPURE}
        # Every impure reason names a gate-level effect family documented in
        # the banned-symbol table (or the module header contract).
        anchors = {
            "runio": "runIO",
            "runq-escape": "runQ",
            "dependent-file": "qAddDependentFile",
            "storable-layout": "Storable",
            "pointer": "Foreign.Ptr",
            "finalizer": "finalizer",
            "foreign-import": "foreign import",
            "linker-iserv": "iserv",
            "unsafe-io": "unsafePerformIO",
            "static-pointers": "StaticPtr",
            "system-probe": "getSystemEndianness",
            "os-io": "getEnv",
        }
        for reason in reasons:
            self.assertIn(reason, anchors, "undocumented impure reason: " + reason)
            self.assertIn(
                anchors[reason],
                source,
                reason + " has no banned-table anchor in PureThImpurityGate.hs",
            )


if __name__ == "__main__":
    unittest.main()
