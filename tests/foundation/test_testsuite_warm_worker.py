# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Warm batch worker: pool mechanics, reuse guard, and matrix wiring triad.

Covers ``scripts/testsuite_warm_worker.py`` (``WarmCompilerPool`` +
``load_reuse_outcomes``) and the ``--warm-worker`` /
``--worker-recycle-every`` / ``--reuse-compile-from`` wiring in
``scripts/run_full_testsuite_matrix.py``.

INV-QUAL-007 triad layout:

* positive (+): sequential requests share one worker JVM; recycle,
  crash/timeout/garbage respawn, matching-store load, and the
  matrix reusing compile-only verdicts while running ``*_run`` live;
  ``env=`` reaches the worker JVM and the startup probe passes clean;
* negative (-): missing/malformed/mismatched/forged reuse stores fail
  closed; ``main`` exits 2 on every half-wired flag combination;
  unknown and run runners are never reusable; a missing/broken
  ``GHC_JVM_HOME`` or a dead worker fails the startup probe (exit 2)
  before one outcome is written;
* regression: warm responses carry the exact cold ``(rc, stdout,
  stderr)`` (no pool verdict of its own), and one bad line never
  poisons later requests on the same logical worker; ``--warm-worker``
  without ``GHC_JVM_HOME`` infers the home from
  ``<prefix>/bin/jvm-unknown-java25-ghc*`` and appends
  ``deps/*.jar`` (the darwin-3 5,410-compile discovery failure).

The pool tests speak to a stub worker over the same JSONL protocol
(the real ``ResidentSourceWorker`` JVM is covered by
``ResidentSourceWorkerCheck``); no real toolchain, pinned checkout, or
committed report is touched.
"""
from __future__ import annotations

import importlib.util
import json
import os
import stat
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


warm = _load("testsuite_warm_worker")
runner = _load("run_full_testsuite_matrix")

# Stub worker modes, keyed by request argv tokens. Speaks the exact
# ResidentSourceWorker JSONL protocol: ping echoes, CRASH exits without
# answering (EOF), TIMEOUT answers rc 124 then halts (like the real
# worker after its bound fires), GARBAGE emits a non-JSON line,
# anything else echoes rc 0.
STUB_WORKER = """#!/usr/bin/env python3
import json
import sys
for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    try:
        req = json.loads(line)
    except Exception:
        sys.stdout.write(json.dumps({"id": None, "rc": 2, "stdout": "",
                                     "stderr": "malformed request",
                                     "elapsed_ms": 0}) + "\\n")
        sys.stdout.flush()
        continue
    if not isinstance(req, dict):
        sys.stdout.write("[]\\n")
        sys.stdout.flush()
        continue
    if req.get("op") == "ping":
        sys.stdout.write(json.dumps({"ok": True,
                                     "id": req.get("id")}) + "\\n")
        sys.stdout.flush()
        continue
    argv = req.get("argv", [])
    if "CRASH" in argv:
        sys.exit(3)
    if "TIMEOUT" in argv:
        sys.stdout.write(json.dumps({"id": req.get("id"), "rc": 124,
                                     "stdout": "",
                                     "stderr": "request timed out",
                                     "elapsed_ms": 1}) + "\\n")
        sys.stdout.flush()
        sys.exit(124)
    if "GARBAGE" in argv:
        sys.stdout.write("this is not json\\n")
        sys.stdout.flush()
        continue
    sys.stdout.write(json.dumps({"id": req.get("id"), "rc": 0,
                                 "stdout": "ok:" + " ".join(argv),
                                 "stderr": "", "elapsed_ms": 1}) + "\\n")
    sys.stdout.flush()
"""


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _executable(path, text):
    p = _write(path, text)
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


def _stub_worker(tmp):
    return _executable(Path(tmp) / "stub-worker", STUB_WORKER)


def _pool(tmp, **kwargs):
    kwargs.setdefault("worker_argv", [sys.executable, str(_stub_worker(tmp))])
    return warm.WarmCompilerPool(**kwargs)


def _mini_catalog(specs, suite="s", band=1):
    tests = []
    for i, (name, runnertype, gates, wl) in enumerate(specs):
        rec = {"id": "%s:%s" % (suite, name), "b": band, "s": suite,
               "f": "%s/all.T" % suite, "l": i + 1, "n": name,
               "r": runnertype, "col": i}
        if gates:
            rec["g"] = list(gates)
        if wl:
            rec["wl"] = dict(wl)
        tests.append(rec)
    return {"bands": [{"id": "band-%d" % band, "order": band}], "tests": tests}


def _ghcsource_with(tmp, suite, names):
    src = Path(tmp) / "ghcsource" / "testsuite" / "tests" / suite
    src.mkdir(parents=True, exist_ok=True)
    (src / "all.T").write_text("", encoding="utf-8")
    for name in names:
        (src / ("%s.hs" % name)).write_text("main = return ()\n",
                                            encoding="utf-8")
    return Path(tmp) / "ghcsource"


def _args(tmp, compiler, way="normal", target="jvm", ghcsource=None,
          **extra):
    ns = types.SimpleNamespace(
        way=way, target=target,
        ghcsource=str(ghcsource or (Path(tmp) / "ghcsource")),
        compiler=str(compiler), test_timeout=30)
    ns.reuse_outcomes = None
    ns.reuse_compile_from = None
    ns.warm_pool = None
    for key, value in extra.items():
        setattr(ns, key, value)
    return ns


def _out_dir(tmp):
    out = Path(tmp) / "out"
    (out / ".scratch").mkdir(parents=True, exist_ok=True)
    return out


EXIT_ZERO_COMPILER = "#!/bin/sh\nexit 0\n"
EXIT_ONE_COMPILER = "#!/bin/sh\nexit 1\n"
EMIT_EXIT3_COMPILER = (
    "#!/bin/sh\n"
    "out=\"\"\nprev=\"\"\n"
    "for a in \"$@\"; do\n"
    "  if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi\n"
    "  prev=\"$a\"\n"
    "done\n"
    "printf '#!/bin/sh\\nexit 3\\n' > \"$out\"\n"
    "chmod +x \"$out\"\n"
    "exit 0\n"
)


def _reuse_store(tmp, name="reuse.json", way="normal", commit="abc123",
                 outcomes=None):
    return _write(Path(tmp) / name, json.dumps({
        "commit": commit, "target": "jvm", "way": way,
        "timestamp": "2026-01-01T00:00:00Z",
        "outcomes": outcomes if outcomes is not None else {}}))


class PoolPositiveTest(unittest.TestCase):
    """+ : the pool serves batches on one JVM with bounded respawn."""

    def test_sequential_requests_share_one_worker(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                seen = [pool.compile(["--help"], tmp, 5000) for _ in range(3)]
            finally:
                pool.close()
            for rc, out, _ in seen:
                self.assertEqual(rc, 0)
                self.assertTrue(out.startswith("ok:"))
            self.assertEqual(pool.spawn_count, 1)

    def test_recycle_retires_worker_after_limit(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp, recycle_every=2)
            try:
                for _ in range(3):
                    rc, _, _ = pool.compile(["A.hs"], tmp, 5000)
                    self.assertEqual(rc, 0)
            finally:
                pool.close()
            # Two requests retire the first JVM; the third spawns fresh.
            self.assertEqual(pool.spawn_count, 2)

    def test_default_recycle_every_is_500(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                self.assertEqual(pool._recycle_every, 500)
            finally:
                pool.close()

    def test_close_reaps_workers_from_all_threads(self):
        import concurrent.futures as futures
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                with futures.ThreadPoolExecutor(max_workers=3) as ex:
                    results = list(ex.map(
                        lambda i: pool.compile(["T%d.hs" % i], tmp, 5000),
                        range(6)))
                self.assertTrue(all(rc == 0 for rc, _, _ in results))
                self.assertGreater(pool.live_count, 0)
            finally:
                pool.close()
            self.assertEqual(pool.live_count, 0)

    def test_crash_respawns_and_serves_next(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                rc, _, err = pool.compile(["CRASH"], tmp, 5000)
                self.assertIsNone(rc)
                self.assertIn("warm worker failed", err)
                rc2, out2, _ = pool.compile(["B.hs"], tmp, 5000)
                self.assertEqual(rc2, 0)
                self.assertIn("B.hs", out2)
            finally:
                pool.close()

    def test_timeout_rc_discards_worker(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                before = pool.spawn_count
                rc, _, _ = pool.compile(["TIMEOUT"], tmp, 5000)
                self.assertEqual(rc, 124)
                rc2, _, _ = pool.compile(["C.hs"], tmp, 5000)
                self.assertEqual(rc2, 0)
                # The halted worker was discarded; the next request
                # spawned a fresh JVM.
                self.assertGreaterEqual(pool.spawn_count, before + 1)
            finally:
                pool.close()


class ReuseGuardTest(unittest.TestCase):
    """+ / - : the reuse store loads on match and fails closed."""

    def test_matching_store_loads(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _reuse_store(tmp, outcomes={"s:A": "PASS",
                                               "s:B": "FAIL:COMPILE"})
            self.assertEqual(
                warm.load_reuse_outcomes(path, "normal", "abc123"),
                {"s:A": "PASS", "s:B": "FAIL:COMPILE"})

    def test_missing_file_fails_closed(self):
        with self.assertRaises(warm.ReuseStoreError):
            warm.load_reuse_outcomes("/tmp/does-not-exist-warm.json",
                                     "normal", "abc123")

    def test_malformed_json_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp) / "bad.json", "{not json")
            with self.assertRaises(warm.ReuseStoreError):
                warm.load_reuse_outcomes(path, "normal", "abc123")

    def test_way_mismatch_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _reuse_store(tmp, way="normal")
            with self.assertRaises(warm.ReuseStoreError):
                warm.load_reuse_outcomes(path, "optasm", "abc123")

    def test_commit_mismatch_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _reuse_store(tmp, commit="abc123")
            with self.assertRaises(warm.ReuseStoreError):
                warm.load_reuse_outcomes(path, "normal", "other")

    def test_non_object_or_missing_outcomes_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            for payload in ("[]", json.dumps({"way": "normal",
                                              "commit": "abc123"})):
                path = _write(Path(tmp) / "s.json", payload)
                with self.assertRaises(warm.ReuseStoreError):
                    warm.load_reuse_outcomes(path, "normal", "abc123")

    def test_unknown_status_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _reuse_store(tmp, outcomes={"s:A": "PASS (trust me)"})
            with self.assertRaises(warm.ReuseStoreError):
                warm.load_reuse_outcomes(path, "normal", "abc123")

    def test_only_non_run_runners_are_reusable(self):
        for good in ("compile", "compile_fail", "multimod_compile",
                     "multi_compile", "backpack_compile",
                     "backpack_compile_fail", "backpack_typecheck",
                     "backpack_typecheck_fail"):
            self.assertTrue(warm.is_reusable_runner(good), good)
        for bad in ("compile_and_run", "multimod_compile_and_run",
                    "multi_compile_and_run", "warn_and_run", "run",
                    "compile_run", "compile_and_link", "ghci_script", "",
                    "compile_fail_extra", "backpack_run",
                    "backpack-compile", "backpack-compile-fail"):
            self.assertFalse(warm.is_reusable_runner(bad), bad)


class MatrixWiringTest(unittest.TestCase):
    """+ : matrix reuses compile-only verdicts and runs *_run live."""

    def test_compile_reused_without_invoking_compiler(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            # A compiler that fails every invocation: a reused PASS
            # proves the compiler was never invoked.
            comp = _executable(Path(tmp) / "compiler", EXIT_ONE_COMPILER)
            store = _reuse_store(tmp, outcomes={"s:A": "PASS"})
            catalog = _mini_catalog([("A", "compile", [], None)])
            args = _args(tmp, comp, ghcsource=src,
                         reuse_outcomes={"s:A": "PASS"},
                         reuse_compile_from=str(store))
            rec = runner.run_one(catalog["tests"][0], args, _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")
            self.assertTrue(rec["detail"].startswith("REUSED:PASS"))

    def test_run_runner_always_executes_live(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            # The store claims PASS, but the live program exits 3, so a
            # live execution must report FAIL:RUNTIME -- reuse would
            # have returned PASS.
            comp = _executable(Path(tmp) / "compiler",
                               EMIT_EXIT3_COMPILER)
            catalog = _mini_catalog([("A", "compile_and_run", [], None)])
            args = _args(tmp, comp, ghcsource=src,
                         reuse_outcomes={"s:A": "PASS"},
                         reuse_compile_from="<store>")
            rec = runner.run_one(catalog["tests"][0], args, _out_dir(tmp))
            self.assertTrue(rec["status"].startswith("FAIL"),
                            rec["status"])

    def test_bracket_wrapped_runner_reuses_by_base(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ONE_COMPILER)
            catalog = _mini_catalog(
                [("A", "[fragile, multimod_compile]", [], None)])
            args = _args(tmp, comp, ghcsource=src,
                         reuse_outcomes={"s:A": "PASS"})
            rec = runner.run_one(catalog["tests"][0], args, _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")

    def test_missing_id_runs_live(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("A", "compile", [], None)])
            args = _args(tmp, comp, ghcsource=src,
                         reuse_outcomes={"s:OTHER": "PASS"})
            rec = runner.run_one(catalog["tests"][0], args, _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")
            self.assertFalse(rec["detail"].startswith("REUSED"))

    def test_warm_pool_receives_driver_argv(self):
        seen = []

        class FakePool:
            def compile(self, argv, cwd, timeout_ms):
                seen.append((list(argv), str(cwd), timeout_ms))
                return 0, "", ""

            def close(self):
                pass

        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("A", "compile", [], None)])
            args = _args(tmp, comp, ghcsource=src, warm_pool=FakePool())
            rec = runner.run_one(catalog["tests"][0], args, _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")
            self.assertEqual(len(seen), 1)
            driver_argv, _, timeout_ms = seen[0]
            # The cold launcher is stripped: the worker gets the exact
            # driver argv (opt flag, entry source, -c), never the
            # launcher path.
            self.assertNotIn(str(comp), driver_argv)
            self.assertIn("A.hs", driver_argv)
            self.assertIn("-c", driver_argv)
            self.assertEqual(timeout_ms, 30 * 1000)

    def test_warm_failure_never_fakes_pass(self):
        class FailPool:
            def compile(self, argv, cwd, timeout_ms):
                raise RuntimeError("boom")

        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("A", "compile", [], None)])
            args = _args(tmp, comp, ghcsource=src, warm_pool=FailPool())
            rec = runner.run_one(catalog["tests"][0], args, _out_dir(tmp))
            self.assertTrue(rec["status"].startswith("BLOCKED"), rec)


class MatrixCLIGuardTest(unittest.TestCase):
    """- : half-wired warm/reuse invocations exit 2 before any test runs."""

    def _main(self, tmp, *flags, way="normal", commit="abc123",
              target="jvm"):
        src = _ghcsource_with(tmp, "s", ["A"])
        comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
        catalog = _write(Path(tmp) / "catalog.json",
                         json.dumps(_mini_catalog(
                             [("A", "compile", [], None)])))
        out = Path(tmp) / "out"
        argv = ["--catalog", str(catalog), "--ghc-source", str(src),
                "--target", target, "--compiler", str(comp),
                "--way", way, "--commit", commit,
                "--out-dir", str(out), "--jobs", "1", *flags]
        return runner.main(argv)

    def test_recycle_every_zero_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(
                self._main(tmp, "--worker-recycle-every", "0"), 2)

    def test_warm_without_classpath_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(self._main(tmp, "--warm-worker"), 2)

    def test_warm_on_native_target_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(
                self._main(tmp, "--warm-worker", "--worker-classpath", "x",
                           target="stock-ghc-oracle"), 2)

    def test_missing_reuse_store_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(
                self._main(tmp, "--reuse-compile-from",
                           str(Path(tmp) / "absent.json")), 2)

    def test_malformed_reuse_store_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = _write(Path(tmp) / "bad.json", "{oops")
            self.assertEqual(
                self._main(tmp, "--reuse-compile-from", str(bad)), 2)

    def test_reuse_way_mismatch_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = _reuse_store(tmp, way="normal")
            self.assertEqual(
                self._main(tmp, "--reuse-compile-from", str(store),
                           way="optasm"), 2)

    def test_reuse_commit_mismatch_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = _reuse_store(tmp, commit="abc123")
            self.assertEqual(
                self._main(tmp, "--reuse-compile-from", str(store),
                           commit="other"), 2)


class WarmColdEquivalenceTest(unittest.TestCase):
    """regression: the warm path carries the exact cold (rc, out, err)."""

    def test_pool_echo_matches_cold_triple(self):
        import subprocess as _sp
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                rc, out, err = pool.compile(["-O2", "A.hs"], tmp, 5000)
            finally:
                pool.close()
            # The stub echoes rc 0 with the joined argv on stdout and
            # empty stderr: the pool adds no verdict of its own.
            self.assertEqual((rc, out, err), (0, "ok:-O2 A.hs", ""))

    def test_matrix_warm_rec_matches_cold_rec(self):
        class ReplayPool:
            """Replays exactly what the cold fake compiler produces."""

            def compile(self, argv, cwd, timeout_ms):
                return 0, "", ""

            def close(self):
                pass

        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("A", "compile", [], None)])
            cold = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                  ghcsource=src), _out_dir(tmp))
            wr = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                ghcsource=src, warm_pool=ReplayPool()),
                                _out_dir(tmp))
            for key in ("status", "detail", "actual_exit"):
                self.assertEqual(wr[key], cold[key], key)

    def test_bad_line_never_poisons_later_requests(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _pool(tmp)
            try:
                rc, _, _ = pool.compile(["GARBAGE"], tmp, 5000)
                self.assertIsNone(rc)
                first_spawns = pool.spawn_count
                for _ in range(3):
                    rc, out, _ = pool.compile(["A.hs"], tmp, 5000)
                    self.assertEqual(rc, 0)
                    self.assertIn("A.hs", out)
                # The corrupted worker was discarded, not reused.
                self.assertGreater(pool.spawn_count, first_spawns)
            finally:
                pool.close()


# Stub worker variant that reports its own environment: the compile
# echo carries GHC_JVM_HOME (and a merge marker) so tests observe
# exactly what the spawned JVM received.
ENV_STUB_WORKER = """#!/usr/bin/env python3
import json
import os
import sys
for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    try:
        req = json.loads(line)
    except Exception:
        sys.stdout.write(json.dumps({"id": None, "rc": 2, "stdout": "",
                                     "stderr": "malformed request",
                                     "elapsed_ms": 0}) + "\\n")
        sys.stdout.flush()
        continue
    if not isinstance(req, dict):
        sys.stdout.write("[]\\n")
        sys.stdout.flush()
        continue
    if req.get("op") == "ping":
        sys.stdout.write(json.dumps({"ok": True,
                                     "id": req.get("id")}) + "\\n")
        sys.stdout.flush()
        continue
    sys.stdout.write(json.dumps({"id": req.get("id"), "rc": 0,
                                 "stdout": "HOME=" + os.environ.get("GHC_JVM_HOME", "") + ";MARKER=" + os.environ.get("WARM_PROBE_MARKER", ""),
                                 "stderr": "", "elapsed_ms": 0}) + "\\n")
    sys.stdout.flush()
"""


def _env_pool(tmp, home, **kwargs):
    worker = _executable(Path(tmp) / "env-worker", ENV_STUB_WORKER)
    kwargs.setdefault("worker_argv", [sys.executable, str(worker)])
    kwargs.setdefault("env", {"GHC_JVM_HOME": str(home)})
    return warm.WarmCompilerPool(**kwargs)


def _clean_env():
    """os.environ without GHC_JVM_HOME (the darwin-3 starting state)."""
    return {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}


def _prefix_tree(tmp):
    """Fake install tree: <prefix>/bin/jvm-unknown-java25-ghc-java + deps."""
    prefix = Path(tmp) / "pixel-prefix"
    (prefix / "bin").mkdir(parents=True)
    comp = _executable(prefix / "bin" / "jvm-unknown-java25-ghc-java",
                       "#!/bin/sh\nexit 0\n")
    deps = prefix / "libexec" / "ghc-jvm" / "deps"
    deps.mkdir(parents=True)
    (deps / "b.jar").write_text("b", encoding="utf-8")
    (deps / "a.jar").write_text("a", encoding="utf-8")
    return prefix, comp


class WarmEnvProbePositiveTest(unittest.TestCase):
    """+ : ``env=`` reaches the worker JVM; the startup probe passes clean."""

    def test_env_propagates_ghc_jvm_home_to_worker(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "prefix"
            home.mkdir()
            pool = _env_pool(tmp, home)
            try:
                pool.probe(timeout_ms=5000, cwd=tmp)
                rc, out, _ = pool.compile(["--version"], tmp, 5000)
            finally:
                pool.close()
            self.assertEqual(rc, 0)
            self.assertIn("HOME=" + str(home), out)

    def test_pool_env_merges_onto_process_env(self):
        # env= overrides merge: ambient entries survive, the pinned
        # home wins.
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "prefix"
            home.mkdir()
            with mock.patch.dict(os.environ, {"WARM_PROBE_MARKER": "m1"}):
                pool = _env_pool(tmp, home)
                try:
                    rc, out, _ = pool.compile(["--version"], tmp, 5000)
                finally:
                    pool.close()
            self.assertEqual(rc, 0)
            self.assertIn("HOME=" + str(home), out)
            self.assertIn("MARKER=m1", out)

    def test_no_env_inherits_process_home(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "prefix"
            home.mkdir()
            worker = _executable(Path(tmp) / "env-worker", ENV_STUB_WORKER)
            with mock.patch.dict(os.environ, {"GHC_JVM_HOME": str(home)}):
                pool = warm.WarmCompilerPool(
                    worker_argv=[sys.executable, str(worker)])
                try:
                    pool.probe(timeout_ms=5000, cwd=tmp)
                    rc, out, _ = pool.compile(["--version"], tmp, 5000)
                finally:
                    pool.close()
            self.assertEqual(rc, 0)
            self.assertIn("HOME=" + str(home), out)


class WarmEnvProbeNegativeTest(unittest.TestCase):
    """- : missing/broken home or dead worker fails the probe, exit 2."""

    def test_probe_refuses_missing_home(self):
        with tempfile.TemporaryDirectory() as tmp:
            worker = _executable(Path(tmp) / "env-worker", ENV_STUB_WORKER)
            with mock.patch.dict(os.environ, _clean_env(), clear=True):
                pool = warm.WarmCompilerPool(
                    worker_argv=[sys.executable, str(worker)],
                    spawn_timeout_s=5.0)
                try:
                    with self.assertRaises(warm.WarmWorkerError):
                        pool.probe(timeout_ms=5000, cwd=tmp)
                finally:
                    pool.close()

    def test_probe_refuses_broken_home(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = _env_pool(tmp, Path(tmp) / "absent-prefix")
            try:
                with self.assertRaises(warm.WarmWorkerError):
                    pool.probe(timeout_ms=5000, cwd=tmp)
            finally:
                pool.close()

    def test_probe_refuses_unstartable_worker(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "prefix"
            home.mkdir()
            pool = warm.WarmCompilerPool(
                worker_argv=["/nonexistent-warm-worker-binary-xyz"],
                env={"GHC_JVM_HOME": str(home)}, spawn_timeout_s=5.0)
            try:
                with self.assertRaises(warm.WarmWorkerError):
                    pool.probe(timeout_ms=5000, cwd=tmp)
            finally:
                pool.close()

    def test_matrix_probe_failure_exits_2_without_outcomes(self):
        import contextlib
        import io
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "prefix"
            home.mkdir()
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _write(Path(tmp) / "catalog.json",
                             json.dumps(_mini_catalog(
                                 [("A", "compile", [], None)])))
            out = Path(tmp) / "out"
            argv = ["--catalog", str(catalog), "--ghc-source", str(src),
                    "--target", "jvm", "--compiler", str(comp),
                    "--way", "normal", "--commit", "abc123",
                    "--out-dir", str(out), "--jobs", "1",
                    "--warm-worker", "--worker-classpath", "no-such-cp"]
            with mock.patch.dict(os.environ, {"GHC_JVM_HOME": str(home)}):
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    rc = runner.main(argv)
            # Fail closed before one test runs: no per-test results,
            # no checkpoint stream, no summary or shard doc.
            self.assertEqual(rc, 2)
            self.assertIn("startup probe failed", err.getvalue())
            self.assertEqual(list(out.rglob("result.json")), [])
            self.assertFalse((out / "summary.json").exists())
            self.assertFalse((out / "matrix-run.json").exists())
            self.assertFalse((out / "outcomes.jsonl").exists())


class WarmDiscoveryRegressionTest(unittest.TestCase):
    """regression: darwin-3 --warm-worker infers home + deps, else exits 2."""

    def _matrix(self, tmp, compiler, classpath, way="normal"):
        src = _ghcsource_with(tmp, "s", ["A"])
        catalog = _write(Path(tmp) / "catalog.json",
                         json.dumps(_mini_catalog(
                             [("A", "compile", [], None)])))
        out = Path(tmp) / "out"
        return (["--catalog", str(catalog), "--ghc-source", str(src),
                 "--target", "jvm", "--compiler", str(compiler),
                 "--way", way, "--commit", "abc123",
                 "--out-dir", str(out), "--jobs", "1",
                 "--warm-worker", "--worker-classpath", classpath], out)

    def test_infers_home_and_appends_deps_sorted_deduped(self):
        with tempfile.TemporaryDirectory() as tmp:
            prefix, comp = _prefix_tree(tmp)
            deps = prefix / "libexec" / "ghc-jvm" / "deps"
            # b.jar is already on the classpath: it must not duplicate,
            # and a.jar joins in sorted order after the existing entries.
            argv, out = self._matrix(
                tmp, comp, os.pathsep.join(["base", str(deps / "b.jar")]))
            seen: dict = {}

            class RecPool:
                def __init__(self, **kwargs):
                    seen.update(kwargs)

                def probe(self):
                    seen["probed"] = True

                def compile(self, argv, cwd, timeout_ms):
                    return 0, "", ""

                def close(self):
                    seen["closed"] = True

            real_pool = runner._warm.WarmCompilerPool
            runner._warm.WarmCompilerPool = RecPool
            try:
                with mock.patch.dict(os.environ, _clean_env(), clear=True):
                    rc = runner.main(argv)
                    self.assertEqual(os.environ["GHC_JVM_HOME"], str(prefix))
            finally:
                runner._warm.WarmCompilerPool = real_pool
            self.assertEqual(rc, 0)
            self.assertTrue(seen.get("probed"))
            self.assertEqual(seen.get("env"), {"GHC_JVM_HOME": str(prefix)})
            self.assertEqual(seen.get("classpath"),
                             os.pathsep.join(["base", str(deps / "b.jar"),
                                              str(deps / "a.jar")]))
            # The campaign ran live on the worker: exactly one PASS.
            summary = json.loads((out / "summary.json").read_text(
                encoding="utf-8"))
            self.assertEqual(summary["summary"], {"PASS": 1})

    def test_no_env_no_prefix_exits_2_without_outcomes(self):
        import contextlib
        import io
        with tempfile.TemporaryDirectory() as tmp:
            # A bare compiler name carries no install prefix to infer.
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            argv, out = self._matrix(tmp, comp, "base-cp")
            with mock.patch.dict(os.environ, _clean_env(), clear=True):
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    rc = runner.main(argv)
            self.assertEqual(rc, 2)
            self.assertIn("GHC_JVM_HOME", err.getvalue())
            self.assertEqual(list(out.rglob("result.json")), [])
            self.assertFalse((out / "summary.json").exists())
            self.assertFalse((out / "matrix-run.json").exists())

    def test_infer_prefix_helpers(self):
        with tempfile.TemporaryDirectory() as tmp:
            prefix, comp = _prefix_tree(tmp)
            self.assertEqual(runner.infer_install_prefix(str(comp)), prefix)
            # Wrong driver name, missing bin/ parent, or missing
            # libexec/ghc-jvm all refuse (None) instead of guessing.
            self.assertIsNone(runner.infer_install_prefix(
                str(Path(tmp) / "compiler")))
            self.assertIsNone(runner.infer_install_prefix(
                str(prefix / "jvm-unknown-java25-ghc-java")))
            bare = Path(tmp) / "other-prefix" / "bin"
            bare.mkdir(parents=True)
            other = _executable(bare / "jvm-unknown-java25-ghc",
                                "#!/bin/sh\nexit 0\n")
            self.assertIsNone(runner.infer_install_prefix(str(other)))

    def test_augment_classpath_helpers(self):
        with tempfile.TemporaryDirectory() as tmp:
            prefix, _ = _prefix_tree(tmp)
            deps = prefix / "libexec" / "ghc-jvm" / "deps"
            self.assertEqual(
                runner.augment_worker_classpath("base", prefix),
                os.pathsep.join(["base", str(deps / "a.jar"),
                                 str(deps / "b.jar")]))
            # Absent deps dir: unchanged, never a crash.
            self.assertEqual(
                runner.augment_worker_classpath("base", Path(tmp) / "nope"),
                "base")


if __name__ == "__main__":
    unittest.main()
