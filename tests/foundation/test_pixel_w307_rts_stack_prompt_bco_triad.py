#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w307 slot 09 (RTS stack/prompt/BCO payloads).

Defects fixed: (1) PromptFrame run/unwind silently discarded a non-PromptTag
payload (RETURN/RAISE) where capture rejects by type; (2) CatchStmFrame
run/unwind cast the parent-txn slot unchecked, escaping ClassCastException
into the dispatcher; (3) ApStack entry claimed `entered` and pushed frames
before validating snap geometry against the Info's declared slots, so a
mismatched capture restored corrupt stack geometry (INV-STACK-002).
Regression legs fail pre-fix (CCE / silent RETURN / corrupt restore).
(+): valid prompt run/unwind, valid catchSTM commit, valid ApStack restore,
missing-prompt raise conversion, valid BCO. (-): null tag stays FAULT,
double ApStack entry, nonzero-bitmap / negative-arity / drifted-ptr BCO.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StackPromptBcoW307Check.java"
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "Scheduler.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w307-") as td:
        classes = cached_javac([CHECK], classpath=[RTS_CLASSES],
                               cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None)
        env.pop("GHCRTS", None)
        proc = subprocess.run([shutil.which("java") or "java",
            "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
            "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
            "ghcjvm.rts.StackPromptBcoW307Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in ("reg-prompt-bad-tag-run-faults", "reg-prompt-bad-tag-unwind-faults",
                    "reg-catchstm-bad-parent-run-faults",
                    "reg-catchstm-bad-parent-unwind-faults",
                    "reg-apstack-geometry-faults-before-mutation"):
            self.assertIn("ok " + leg, out)
        self.assertIn("prompt frame without a PromptTag",
                      (RTS_SRC / "PromptFrame.java").read_text(encoding="utf-8"))
        self.assertIn("ApStack frame geometry mismatch",
                      (RTS_SRC / "ApStack.java").read_text(encoding="utf-8"))
    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-tags-distinct", "pos-prompt-valid-run", "pos-prompt-valid-unwind",
                    "pos-missing-prompt-raises", "pos-catchstm-push",
                    "pos-catchstm-valid-run", "pos-apstack-valid-restores", "pos-bco-valid"):
            self.assertIn("ok " + leg, out)
        self.assertIn("w307-check PASS", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-null-tag-faults", "neg-apstack-entered-twice",
                    "neg-bco-nonzero-bitmap", "neg-bco-negative-arity",
                    "neg-bco-drifted-ptrs"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertNotIn("g" + "it ", Path(__file__).read_text())
if __name__ == "__main__":
    unittest.main()
