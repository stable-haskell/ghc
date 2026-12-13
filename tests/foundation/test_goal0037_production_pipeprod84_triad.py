#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Direct and resumed production JVM code must agree on pinned modules.

Without --boot-jar the production endpoint emits a nullary kernel.
Exercise two real boxed Int constants, refuse unapplied functions and
malformed streams, and compare the direct and streamed artifacts.
Set G37_PIPEPROD84_GHC to a built compiler and G37_PIPEPROD84_CORPUS
to the captured testsuite closure.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

BIN = os.environ.get("G37_PIPEPROD84_GHC", "")
CORPUS = Path(os.environ.get(
    "G37_PIPEPROD84_CORPUS", str(Path(__file__).resolve().parents[2] / ".build/testsuite-closure")))
MODULES = [
    "bytestring-0.12.2.0_Data.ByteString.Builder.Internal.jstg.json",
    "text-2.1.3_Data.Text.Internal.Lazy.jstg.json",
]
FUNCTIONS = [
    "base-4.22.0.0_System.CPUTime.jstg.json",
    "process-1.6.29.0_System.Process.Posix.jstg.json",
]
ENTRIES = dict(zip(MODULES + FUNCTIONS, ("maximalCopySize", "defaultChunkSize",
                                      "getCPUTime", "createProcess_Internal")))
MAGIC = b"BMSTG\x03"


def _run(args, data=b""):
    return subprocess.run([BIN, *args], input=data, capture_output=True,
                          timeout=300)


@unittest.skipUnless(BIN and Path(BIN).is_file() and os.access(BIN, os.X_OK),
                     "G37_PIPEPROD84_GHC must name an executable stage1 ghc")
class ProductionPipeProd84Triad(unittest.TestCase):
    def setUp(self):
        missing = [m for m in MODULES + FUNCTIONS if not (CORPUS / m).is_file()]
        if missing:
            self.skipTest(f"pinned corpus not under {CORPUS}: {missing}")
        tmp = tempfile.TemporaryDirectory(prefix="pipeprod84-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)

    def _dump(self, module):
        r = _run(["--dump-bmstg", "-", "--entry", ENTRIES[module], str(CORPUS / module)])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))
        self.assertTrue(r.stdout.startswith(MAGIC), r.stdout[:16])
        return r.stdout

    def test_positive_dump_reentry_equals_direct_production(self):
        for module in MODULES:
            with self.subTest(module=module):
                bmstg = self._dump(module)
                pipe = _run(["--from-bmstg", "-", "--entry", ENTRIES[module], "--rts-abi=production",
                             "--to-target=jvm"], bmstg)
                self.assertEqual(pipe.returncode, 0,
                                 pipe.stderr.decode("utf-8", "replace"))
                self.assertTrue(pipe.stdout.startswith(b"PK\x03\x04"))
                direct = self.dir / (module + ".direct.jar")
                r = _run(["--target=jvm", "--entry", ENTRIES[module], "--rts-abi=production",
                          str(CORPUS / module), "-o", str(direct)])
                self.assertEqual(r.returncode, 0,
                                 r.stderr.decode("utf-8", "replace"))
                self.assertEqual(pipe.stdout, direct.read_bytes())

    def test_regression_dump_is_deterministic_and_reusable(self):
        module = MODULES[0]
        first = self._dump(module)
        self.assertEqual(first, self._dump(module))
        artifacts = []
        for _ in range(2):
            pipe = _run(["--from-bmstg", "-", "--entry", ENTRIES[module], "--rts-abi=production",
                         "--to-target=jvm"], first)
            self.assertEqual(pipe.returncode, 0,
                             pipe.stderr.decode("utf-8", "replace"))
            self.assertTrue(pipe.stdout.startswith(b"PK\x03\x04"))

            artifacts.append(pipe.stdout)
        self.assertEqual(*artifacts)

    def test_negative_unapplied_functions(self):
        for module, arity in zip(FUNCTIONS, (1, 3)):
            with self.subTest(module=module):
                r = _run(["--from-bmstg", "-", "--entry", ENTRIES[module],
                          "--rts-abi=production", "--to-target=jvm"], self._dump(module))
                self.assertNotEqual(r.returncode, 0)
                self.assertEqual(r.stdout, b"")
                self.assertIn(f"entry takes {arity} arguments".encode(), r.stderr)

    def test_negative_malformed_bmstg_fails_closed(self):
        good = self._dump(MODULES[0])
        bad_version = bytearray(good)
        bad_version[5] = 0xFF
        cases = {
            "empty": b"",
            "text-mstg": b"(mstg 3\n",
            "garbage": b"not a bmstg stream\n",
            "truncated": good[:-3],
            "bad-version": bytes(bad_version),
            "trailing": good + b"\x00",
            "bad-magic": b"XXXXX" + good[5:],
        }
        for label, data in cases.items():
            with self.subTest(case=label):
                r = _run(["--from-bmstg", "-", "--entry", ENTRIES[MODULES[0]], "--rts-abi=production",
                          "--to-target=jvm"], data)
                self.assertNotEqual(r.returncode, 0, label)
                self.assertEqual(r.stdout, b"", label)

    def test_negative_production_needs_jvm_target(self):
        good = self._dump(MODULES[0])
        cases = {
            "production-no-target": ["--from-bmstg", "-", "--rts-abi=production"],
            "bogus-target": ["--from-bmstg", "-", "--to-target=bogus"],
        }
        for label, args in cases.items():
            with self.subTest(case=label):
                r = _run(args, good)
                self.assertNotEqual(r.returncode, 0, label)
                self.assertEqual(r.stdout, b"", label)


if __name__ == "__main__":
    unittest.main()
