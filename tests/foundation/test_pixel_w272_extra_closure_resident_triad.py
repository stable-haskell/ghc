#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w272-px1: extra-closure env on the Java/resident lane.

``pixel.sh`` exports ``GHC_JVM_EXTRA_CLOSURE_*``; only the native driver
read them, so the resident Java lane refused closure-only bindings
(``System.Mem.performGC``, ``Control.Monad.unless``, tcrun021 ``Data.Map``)
as ``not in the program``. ``SourceDriver`` now resolves/validates the
pair per compile and publishes scoped properties; the resident worker
applies a request's ``env`` pair keyed on its exact values and restores
it after; the adapter carries ``clean``'s pair on both worker routes.
The w271 cold fallback for closure-backed ``-package`` is retained.

* Regression: tcrun021-shaped argv still falls back cold, socket untouched.
* Positive (+): valid pair resolves sorted docs; unset re-keys (no stale
  hit); worker requests carrying the pair pass closure resolution.
* Negative (-): half/missing pair refuses naming the variable (worker
  rc 3); unknown ``env`` keys refuse rc 2; a later env-free request in
  the same worker JVM sees no leaked pair (fails at discovery, not closure).
"""
from __future__ import annotations

import json, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(REPO / "scripts"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

BUILD = REPO / ".build" / "jvm"
DOCS_ENV, JAR_ENV = adapter.EXTRA_CLOSURE_DOCS_ENV, adapter.EXTRA_CLOSURE_JAR_ENV
TARGET = adapter.InstalledTarget(Path("/tmp/p/bin/j"), Path("/tmp/p"), Path("/tmp/jdk"), "9.14", "a" * 64, "b" * 64, "25")
HARNESS = """\
import ghcjvm.compiler.SourceDriver;
public class W272Probe {
  static String trial(String d, String j) {
    try { return "OK " + SourceDriver.resolveExtraClosure(d, j)
        .map(c -> c.docs().size() + ":" + c.jar().getFileName()).orElse("EMPTY"); }
    catch (IllegalStateException e) { return "REFUSE " + e.getMessage(); } }
  public static void main(String[] a) {
    System.out.println(trial(null, null)); System.out.println(trial(a[0], null));
    System.out.println(trial(null, a[1])); System.out.println(trial(a[0], a[1]));
    System.out.println(trial(a[0], a[2])); System.out.println(trial(a[3], a[1]));
    System.out.println(trial(null, null)); System.out.println(trial(a[0], a[1])); } }
"""


def _gate() -> bool:
    try: resolve_javac()
    except Exception: return False
    return all((BUILD / d).is_dir() for d in ("compiler", "rts", "validator"))


def _fake_closure(root: Path) -> tuple[Path, Path]:
    docs = root / "docs"; docs.mkdir(parents=True)
    (docs / "containers_Data.Map.jstg.json").write_text("{}", encoding="utf-8")
    (docs / "base_System.Mem.jstg.json").write_text("{}", encoding="utf-8")
    jar = root / "closure-archive.jar"; jar.write_bytes(b"jar")
    return docs, jar


class AdapterCarriageTest(unittest.TestCase):
    """Always-on legs: adapter routing/env carriage (no JVM needed)."""

    def test_regression_tcrun021_falls_back_cold(self):
        calls = []
        def fake(*a, **k): calls.append((a, k)); return (0, "served", "")
        clean = {adapter.RESIDENT_WORKER_ENV: "/tmp/w272.sock"}
        with mock.patch.object(adapter, "_run_via_resident_socket", fake):
            out = adapter.maybe_run_via_resident_worker(
                ["tcrun021.hs", "-o", "t.jar", "-package", "containers"], clean, TARGET)
        self.assertIsNone(out); self.assertEqual(calls, [])

    def test_positive_socket_carries_clean_pair(self):
        seen = {}
        def fake(sock, argv, cwd, timeout_ms, env=None): seen["env"] = env; return (0, "", "")
        clean = {adapter.RESIDENT_WORKER_ENV: "/tmp/w272.sock", DOCS_ENV: "/docs", JAR_ENV: "/c.jar"}
        with mock.patch.object(adapter, "_run_via_resident_socket", fake):
            out = adapter.maybe_run_via_resident_worker(["Main.hs"], clean, TARGET)
        self.assertEqual(out, (0, "", "")); self.assertEqual(seen["env"], clean)

    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


@unittest.skipUnless(_gate(), "needs javac and .build/jvm/{compiler,rts,validator}")
class JavaClosureTest(unittest.TestCase):
    def test_positive_resolution_no_stale_cache(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); docs, jar = _fake_closure(root)
            src = root / "W272Probe.java"; src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src, *sorted((REPO / "jvm/compiler/src").rglob("*.java"))],
                                   classpath=[BUILD / "rts", BUILD / "validator"], timeout_s=900)
            java = str(Path(resolve_javac()).with_name("java"))
            out = subprocess.run([java, "-cp", f"{classes}:{BUILD / 'rts'}:{BUILD / 'validator'}",
                                  "W272Probe", str(docs), str(jar),
                                  str(root / "absent.jar"), str(root / "nope")],
                                 capture_output=True, text=True, timeout=120)
            lines = out.stdout.splitlines()
            self.assertEqual(out.returncode, 0, out.stderr[-1000:])
            self.assertEqual(lines[0], "OK EMPTY")
            self.assertIn("REFUSE", lines[1]); self.assertIn(JAR_ENV, lines[1])
            self.assertIn("REFUSE", lines[2]); self.assertIn(DOCS_ENV, lines[2])
            self.assertEqual(lines[3], "OK 2:closure-archive.jar")
            self.assertIn("REFUSE", lines[4]); self.assertIn(JAR_ENV, lines[4])
            self.assertIn("REFUSE", lines[5]); self.assertIn(DOCS_ENV, lines[5])
            self.assertEqual(lines[6], "OK EMPTY")  # unset re-keys: no stale docs
            self.assertEqual(lines[7], "OK 2:closure-archive.jar")

    def test_worker_per_request_env_keyed_and_restored(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); docs, jar = _fake_closure(root)
            (root / "Main.hs").write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
            java = str(Path(resolve_javac()).with_name("java"))
            cp = ":".join(str(BUILD / d) for d in ("compiler", "rts", "validator"))
            proc = subprocess.Popen([java, "-cp", cp, adapter.RESIDENT_WORKER_MAIN],
                                    stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                    text=True, cwd=str(root), env={"PATH": "/usr/bin:/bin"})
            def ask(payload):
                proc.stdin.write(json.dumps(payload) + "\n"); proc.stdin.flush()
                return json.loads(proc.stdout.readline())
            try:
                base = {"id": 1, "argv": ["Main.hs", "-o", "out.jar"], "cwd": str(root)}
                half = ask({**base, "env": {DOCS_ENV: str(docs)}})
                self.assertEqual(half["rc"], 3)
                self.assertIn(JAR_ENV, half["stderr"]); self.assertIn("refusing", half["stderr"])
                self.assertEqual(ask({**base, "id": 2, "env": {"BOGUS": "x"}})["rc"], 2)
                plain = ask({**base, "id": 3})  # no env: half pair must not leak
                self.assertNotEqual(plain["rc"], 3); self.assertNotIn("EXTRA_CLOSURE", plain["stderr"])
                valid = ask({**base, "id": 4, "env": {DOCS_ENV: str(docs), JAR_ENV: str(jar)}})
                self.assertNotIn("EXTRA_CLOSURE", valid["stderr"])  # resolution passed
                self.assertIn("resource discovery", valid["stderr"])  # no GHC_JVM_HOME here
            finally:
                proc.stdin.close(); proc.wait(timeout=30); proc.stdout.close()


if __name__ == "__main__":
    unittest.main()
