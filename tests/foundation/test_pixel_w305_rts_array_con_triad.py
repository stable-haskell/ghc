# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W305 RTS array/con/info audit repairs.

Regression: cloneArray# leaked pre-shrink capacity (capacity() > length()
after shrink, dead tail copied); Info.HeapInfo accepted negative ptr/nonptr
counts, tags below the -1 sentinel, negative offsets, and too-short offset
arrays; Valhalla butterfly wrote out[0] before discovering out had no out[1].

Fix: cloneArray routes through cloneSlice(0, logical); HeapInfo's compact
constructor refuses inconsistent shapes; butterfly validates the output
span before any write. PrimitiveFillOps zero/negative-count and NaN/-0.0
bit parity were already correct and are pinned here against regression,
as is Con.make's loose-descriptor tolerance (pinned Wave19 contract).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ArrayConW305Check.java"

def _java_bin() -> str:
    home = os.environ.get("JAVA_HOME", "").strip()
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        if (cand / "bin" / "java").is_file():
            return str(cand / "bin" / "java")
    found = shutil.which("java")
    if not found:
        raise unittest.SkipTest("no java available")
    return found

_CACHE: dict[str, str] = {}

def _run_check() -> str:
    if "out" in _CACHE:
        return _CACHE["out"]
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "JarMain.class").is_file():
        raise unittest.SkipTest("built RTS classes unavailable; run make rts-build-fast")
    classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES])
    cp = os.pathsep.join([str(classes), str(RTS_CLASSES)])
    proc = subprocess.run(
        [_java_bin(), "--enable-native-access=ALL-UNNAMED", "-cp", cp,
         "ghcjvm.rts.ArrayConW305Check"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        timeout=180, check=False, cwd=str(ROOT))
    if proc.returncode != 0:
        raise AssertionError(
            f"ArrayConW305Check rc={proc.returncode}:\n"
            f"{(proc.stdout + proc.stderr)[-4000:]}")
    _CACHE["out"] = proc.stdout
    return proc.stdout


class TriadTests(unittest.TestCase):
    def _expect(self, *tokens: str) -> None:
        out = _run_check()
        for token in tokens:
            self.assertIn(f"ok w305: {token}", out)

    def test_regression(self) -> None:
        self._expect("regression-clonearray-after-shrink",
                     "regression-heapinfo-negative-counts",
                     "regression-butterfly-short-out")
        self.assertIn("ArrayConW305Check:", _run_check())

    def test_positive(self) -> None:
        self._expect("positive-con-shape-sweep",
                     "positive-con-loose-info-tolerance",
                     "positive-heapinfo-valid-shapes",
                     "positive-overlap-both-directions",
                     "positive-zero-copy-endexact",
                     "positive-fill-nan-and-zero-parity",
                     "positive-butterfly-values")

    def test_negative(self) -> None:
        self._expect("negative-copy-bounds",
                     "negative-shrink-grow",
                     "negative-cas-past-logical",
                     "negative-cloneslice-bounds",
                     "negative-fill-counts",
                     "negative-heapinfo-shape",
                     "negative-butterfly-null-out",
                     "negative-info-null-reps")


if __name__ == "__main__":
    unittest.main()
