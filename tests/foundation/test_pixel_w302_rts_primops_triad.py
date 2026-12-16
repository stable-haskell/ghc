# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w302 slot 10): UnalignedAddrPrimOps Addr# arm.

Regression: writeWord8OffAddrAsAddr# of a pure token over a pinned
ByteArray contents Addr# at offsets 0..16 read back stale-refused
(aligned) / unaligned-refused, crashing UnalignedAddrPrimOps (bad exit
4). Fix: pinned-contents lane in OffAddrPointerOps via the
ByteArrayAddrCopyOps probe (registered cells keep provenance,
unregistered nonzero words reinterpret as pure tokens; zero unaligned
still refuses). Arena-owned segments keep the strict F-A2 contract.
Neighbours not routed through owned files (documented, not claimed):
scalar Word8As arms -> Addr.java; Monoid_ByteArray stimes overflow ->
compiler timesInt2# + ByteArrayOps.newByteArray#; overflow1 ->
ByteArrayOps/ByteArray checkSize; cgrun066 indexCharOffAddr# -> Addr.
Owned copy legs pin fail-closed size validation + STATIC NUL copy.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm/rts/test/ghcjvm/rts/PrimOpsW302Check.java"


def _java() -> str:
    found = shutil.which("java")
    if found:
        return found
    return "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"


class W302RtsPrimOpsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm/rts/OffAddrPointerOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.check_dir = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES],
            cache_root=Path(cls._tmp.name) / "cache")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _run_check(self) -> subprocess.CompletedProcess:
        env = dict(os.environ)
        env.pop("JAVA_TOOL_OPTIONS", None)
        return subprocess.run(
            [_java(), "-Xmx1g", "--enable-native-access=ALL-UNNAMED", "-cp",
             f"{self.check_dir}{os.pathsep}{RTS_CLASSES}",
             "ghcjvm.rts.PrimOpsW302Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)

    def test_regression_pinned_pure_roundtrip(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("PrimOpsW302Check PASS", p.stdout)
        for leg in ("reg-pinned-pure-off0", "reg-pinned-pure-off1",
                    "reg-pinned-pure-off8", "reg-pinned-pure-off16",
                    "pos-frozen-contents-roundtrip",
                    "pos-pinned-registered-unaligned",
                    "pos-pinned-registered-aligned",
                    "pos-pinned-aligned-zero-null"):
            self.assertIn(f"ok {leg}", p.stdout)

    def test_positive_copy_and_static_nul(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ok pos-static-nul-copy", p.stdout)
        self.assertIn("ok pos-pinned-frozen-writeVisible", p.stdout)

    def test_negative_fail_closed(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for leg in ("neg-arena-aligned-pure-unregistered", "neg-arena-unaligned",
                    "neg-pure-base", "neg-pinned-unaligned-zero",
                    "neg-pinned-numeric-only-unaligned",
                    "neg-pinned-unaligned-span", "neg-pinned-aligned-span",
                    "neg-copy-huge-len", "neg-copy-negative-len",
                    "neg-copy-pure-dst", "neg-copy-dst-unchanged",
                    "neg-static-overrun-keeps-dst",
                    "neg-static-overrun-tail-intact"):
            self.assertIn(f"ok {leg}", p.stdout)


if __name__ == "__main__":
    unittest.main()
