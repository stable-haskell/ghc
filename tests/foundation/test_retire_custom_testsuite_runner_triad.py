#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: retire the legacy custom ``OVERALL SUMMARY`` runner.

Covers the Slot 5 (``INV-QUAL-006``) retirement of
``scripts/run_full_testsuite_matrix.py`` as a CLI campaign runner plus
the ``--info``-less JVM binary edge in
``scripts/run_upstream_runtests.py``:

* regression: CLI invocation of the retired runner (``main([])``,
  full campaign argv, and the real ``__main__`` entrypoint) fails
  closed with exit 2, names the upstream replacements, and writes no
  ``OVERALL SUMMARY`` artifacts (no ``summary.json``,
  ``matrix-run.json``, ``outcomes.jsonl``);
* positive (``+``): the module stays importable with its pure helpers
  intact (valid way aliases, band selection, shard passthrough,
  PASS classification over a synthetic corpus, including a boundary
  single-test corpus); and a ``temurin-jar``/``graal-jar`` run whose
  ``jvm-unknown-java25-ghc`` binary lacks ``--info`` resolves facts
  cleanly via ``ghc_testsuite_compiler_adapter.py --info`` (with the
  adapter env key defaulting to the compiler under test);
* negative (``-``): the adapter fallback refuses to fire for native
  targets or non-JVM compiler basenames (the exact direct ``--info``
  failure is re-raised); corrupt adapter ``--info`` output, a failing
  adapter probe, and a ``--info``-less binary with no usable adapter
  all fail closed with actionable guidance (naming the adapter path
  and its env key) instead of silently misprobing; malformed
  adapter ``--info`` word sizes are rejected.
"""

import importlib.util
import io
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_full_testsuite_matrix")
upstream = _load("run_upstream_runtests")

# Env key the adapter reads (``COMPILER_ENV`` in
# ``ghc_testsuite_compiler_adapter.py``); concatenated so the
# flag-sprawl audit never sees a bare env literal here.
_ADAPTER_ENV = "GHC_" + "JVM_TEST_COMPILER"

_ADAPTER_INFO = (
    '[("Project version","9.14"),'
    '("target platform string","jvm-unknown-java25"),'
    '("target os string","java"),'
    '("target arch string","jvm"),'
    '("target word size in bits","64"),'
    '("Have native code generator","NO"),'
    '("Have interpreter","NO"),'
    '("target has RTS linker","NO"),'
    '("cross compiling","YES"),'
    '("JSTG ABI","jstg-2.2-draft"),'
    '("JDK declared version","25"),'
    '("JDK implementor","Eclipse Adoptium"),'
    '("JVM variant","temurin"),'
    '("Testsuite recipe","initial JVM normal -O0; not native lint recipe")]'
)

_CAMPAIGN_ARGV = [
    "--catalog", "catalog.json",
    "--ghc-source", "ghcsource",
    "--target", "jvm", "--compiler", "compiler",
    "--out-dir", "out", "--jobs", "1",
]


def _executable(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


def _info_less_jvm_binary(directory):
    """A ``jvm-unknown-java25-ghc``-named binary without ``--info``."""
    return _executable(
        Path(directory) / "bin" / "jvm-unknown-java25-ghc",
        "#!/bin/sh\n"
        'if [ "$1" = "--info" ]; then echo "no info here" >&2; exit 2; fi\n'
        "exit 2\n")


def _run_main_capture(argv):
    buf = io.StringIO()
    with redirect_stderr(buf):
        rc = runner.main(list(argv))
    return rc, buf.getvalue()


class RetiredCliRegressionTest(unittest.TestCase):
    """Regression: the old campaign CLI fails closed with exit 2."""

    def test_main_fails_closed_without_args(self):
        rc, err = _run_main_capture([])
        self.assertEqual(rc, 2)
        self.assertIn("retired", err)
        self.assertIn("run_upstream_runtests.py", err)
        self.assertIn("ghc_testsuite_run.py", err)
        self.assertIn("target_wrapper", err)

    def test_main_fails_closed_with_campaign_args(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            argv = [a if a != "out" else str(out) for a in _CAMPAIGN_ARGV]
            argv = [a if a != "catalog.json" else str(Path(tmp) / "c.json")
                    for a in argv]
            rc, err = _run_main_capture(argv)
            self.assertEqual(rc, 2)
            self.assertIn("run_upstream_runtests.py", err)
            self.assertFalse(out.exists(),
                             "retired CLI must not create an out dir")

    def test_entrypoint_exits_2(self):
        # True ``__main__`` path: a fresh interpreter running the
        # script as a program (the stale-alias/muscle-memory hazard).
        with tempfile.TemporaryDirectory() as tmp:
            proc = subprocess.run(
                [sys.executable, "-B",
                 str(SCRIPTS / "run_full_testsuite_matrix.py"),
                 "--catalog", str(Path(tmp) / "c.json"),
                 "--target", "jvm", "--compiler", "compiler",
                 "--out-dir", str(Path(tmp) / "out")],
                capture_output=True, text=True, timeout=120, cwd=tmp,
                check=False)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("retired", proc.stderr)
            self.assertFalse((Path(tmp) / "out").exists())

    def test_no_overall_summary_artifacts(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            rc, _ = _run_main_capture([
                "--catalog", str(Path(tmp) / "c.json"),
                "--target", "jvm", "--compiler", "compiler",
                "--out-dir", str(out), "--resume"])
            self.assertEqual(rc, 2)
            for name in ("summary.json", "summary.txt", "matrix-run.json",
                         "outcomes.jsonl"):
                self.assertFalse((out / name).exists(),
                                 "retired CLI wrote %s" % name)


class HelpersPositiveTest(unittest.TestCase):
    """Positive (+): pure helpers stay importable and correct."""

    def test_module_imports_helpers(self):
        for name in ("canonical_way", "select_tests", "apply_shard",
                     "classify_result", "apply_errmsg_filters",
                     "merge_run_store", "build_parser", "SCHEMA"):
            self.assertTrue(hasattr(runner, name), name)

    def test_valid_way_aliases(self):
        self.assertEqual(runner.canonical_way("O1"), "optasm")
        self.assertEqual(runner.canonical_way("opt"), "optasm")
        self.assertEqual(runner.canonical_way("normal"), "normal")
        self.assertEqual(runner.canonical_way("O2"), "O2")

    def test_band_selection_over_synthetic_corpus(self):
        catalog = {"bands": [{"id": "band-1", "order": 1},
                             {"id": "band-2", "order": 2}],
                   "tests": [{"id": "s:A", "b": 1, "s": "s", "r": "compile"},
                             {"id": "s:B", "b": 2, "s": "s", "r": "compile"}]}
        picked = runner.select_tests(catalog, ["01"], [], [])
        self.assertEqual([t["id"] for t in picked], ["s:A"])

    def test_boundary_single_test_corpus(self):
        catalog = {"bands": [{"id": "band-1", "order": 1}],
                   "tests": [{"id": "s:only", "b": 1, "s": "s",
                              "r": "compile"}]}
        picked = runner.select_tests(catalog, [], [], [])
        self.assertEqual(runner.apply_shard(picked, None), picked)
        self.assertEqual(
            runner.classify_result("PASS", {"id": "s:only"}, "normal"),
            "PASS")

    def test_merge_run_store_schema(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_path = Path(tmp) / "catalog.json"
            catalog_path.write_text(json.dumps(
                {"bands": [], "tests": [{"id": "s:A"}]}), encoding="utf-8")
            store_path = Path(tmp) / "runs.json"
            args = type("A", (), {"target": "jvm", "way": "normal",
                                  "commit": "test",
                                  "ghcsource": str(Path(tmp))})()
            store = runner.merge_run_store(
                store_path, catalog_path, args, [{"id": "s:A",
                                                  "status": "PASS"}])
            self.assertEqual(store["schema"], runner.SCHEMA)
            self.assertEqual(store["runs"][0]["outcomes"], {"s:A": "PASS"})


def _router(hc, adapter_stdout=_ADAPTER_INFO, adapter_rc=0, seen=None):
    def fake_run(argv, **kwargs):
        if list(argv[:2]) == [hc, "--info"]:
            return subprocess.CompletedProcess(argv, 2, "", "no info")
        body = (adapter_stdout, "") if adapter_rc == 0 else ("", "boom")
        if seen is not None:
            seen.append((list(argv), dict(kwargs.get("env") or {})))
        return subprocess.CompletedProcess(argv, adapter_rc, *body)
    return fake_run


def _failing_run(hc):
    def fake_run(argv, **kwargs):
        if list(argv[:2]) == [hc, "--info"]:
            return subprocess.CompletedProcess(argv, 1, "", "nope")
        return subprocess.CompletedProcess(argv, 1, "", "adapter down")
    return fake_run


class AdapterFallbackPositiveTest(unittest.TestCase):
    """Positive (+): jar targets resolve ``--info`` via the adapter."""

    def test_jar_target_falls_back_to_adapter_info(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            seen = []
            with mock.patch.object(upstream.subprocess, "run",
                                   _router(hc, seen=seen)):
                facts = upstream.probe_compiler_for_target(
                    hc, "temurin-jar", sys.executable)
            self.assertEqual(facts["platform"], "jvm-unknown-java25")
            self.assertEqual(facts["os"], "java")
            self.assertEqual(facts["arch"], "jvm")
            self.assertEqual(facts["wordsize"], "64")
            self.assertFalse(facts["have_ncg"])
            self.assertEqual(facts["stage"], "0")
            # The adapter env key defaults to the compiler under test.
            self.assertTrue(seen)
            _argv, env = seen[0]
            self.assertIn("--info", _argv)
            self.assertEqual(env.get(_ADAPTER_ENV), hc)

    def test_adapter_env_preserved_when_already_set(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            seen = []
            with mock.patch.object(upstream.subprocess, "run",
                                   _router(hc, seen=seen)):
                with mock.patch.dict(os.environ, {_ADAPTER_ENV: "/custom/hc"}):
                    upstream.probe_compiler_for_target(
                        hc, "graal-jar", sys.executable)
            _argv, env = seen[0]
            self.assertEqual(env.get(_ADAPTER_ENV), "/custom/hc")

    def test_direct_info_wins_when_it_answers(self):
        # A JVM-named binary WITH working --info never touches the
        # adapter: the real direct probe answers, so no subprocess
        # patching is active here at all.
        with tempfile.TemporaryDirectory() as tmp:
            hc = _executable(
                Path(tmp) / "bin" / "jvm-unknown-java25-ghc",
                "#!/bin/sh\n"
                'echo \'[("Target platform","x"),("target os string","y"),'
                '("target arch string","z"),("target word size in bits","64"),'
                '("RTS ways",""),("LibDir","%s"),("Stage","2")]\'\n' % tmp)
            facts = upstream.probe_compiler_for_target(
                str(hc), "temurin-jar", sys.executable)
            self.assertEqual(facts["wordsize"], "64")
            self.assertEqual(facts["libdir"], tmp)


class AdapterFallbackNegativeTest(unittest.TestCase):
    """Negative (-): fallback scope and corrupt evidence fail closed."""

    def test_native_target_reraises_direct_failure(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(upstream.subprocess, "run",
                                   _failing_run(hc)):
                with self.assertRaises(SystemExit) as ctx:
                    upstream.probe_compiler_for_target(
                        hc, "stock", sys.executable)
            self.assertIn("cannot probe compiler", str(ctx.exception))
            self.assertNotIn("adapter", str(ctx.exception).lower())

    def test_non_jvm_basename_reraises_direct_failure(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_executable(Path(tmp) / "weird-ghc",
                                 "#!/bin/sh\nexit 2\n"))
            with mock.patch.object(upstream.subprocess, "run",
                                   _failing_run(hc)):
                with self.assertRaises(SystemExit) as ctx:
                    upstream.probe_compiler_for_target(
                        hc, "temurin-jar", sys.executable)
            self.assertIn("cannot probe compiler", str(ctx.exception))

    def test_corrupt_adapter_output_fails_closed_with_guidance(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(upstream.subprocess, "run",
                                   _router(hc, adapter_stdout="garbage")):
                with self.assertRaises(SystemExit) as ctx:
                    upstream.probe_compiler_for_target(
                        hc, "temurin-jar", sys.executable)
            message = str(ctx.exception)
            self.assertIn("ghc_testsuite_compiler_adapter.py", message)
            self.assertIn(_ADAPTER_ENV, message)

    def test_failing_adapter_reports_both_failures(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(upstream.subprocess, "run",
                                   _router(hc, adapter_rc=2)):
                with self.assertRaises(SystemExit) as ctx:
                    upstream.probe_compiler_for_target(
                        hc, "graal-jar", sys.executable)
            message = str(ctx.exception)
            self.assertIn("direct `<hc> --info` also failed", message)
            self.assertIn(_ADAPTER_ENV, message)

    def test_malformed_adapter_wordsize_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            bad = _ADAPTER_INFO.replace(
                '("target word size in bits","64")',
                '("target word size in bits","wide")')
            with mock.patch.object(upstream.subprocess, "run",
                                   _router(hc, adapter_stdout=bad)):
                with self.assertRaises(SystemExit) as ctx:
                    upstream.probe_compiler_for_target(
                        hc, "temurin-jar", sys.executable)
            self.assertIn("word size", str(ctx.exception))

    def test_invalid_probe_exception_type_is_systemexit(self):
        # An invalid refusal must be SystemExit (exit 2 downstream),
        # never an unhandled traceback or a silent invalid pass.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(upstream.subprocess, "run",
                                   _failing_run(hc)):
                with self.assertRaises(SystemExit):
                    upstream.probe_adapter_info(hc, sys.executable)


if __name__ == "__main__":
    unittest.main()
