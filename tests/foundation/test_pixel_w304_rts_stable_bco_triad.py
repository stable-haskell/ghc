#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w304 RTS StablePtr/StableName lifecycle + BCO primops.

Regression (pre-fix observed): (1) a fabricated StableName (arbitrary id,
cloned referent) was honoured by stableNameToInt#/equals and a foreign-table
name likewise — no mint ownership, unlike forged StablePtr refusal;
(2) StableName strongly rooted its referent forever (name table + carrier),
so the referent was never GC-cleared (native freeSnEntry) and WeakTrace's
"a stable name must not retain" rule was physically false; (3) id allocation
wrapped past Long.MAX_VALUE into negative ids that requireOwned misreported
as foreign (eventual ABA aliasing). Fix (See Note [W304 StableName weak
identity and mint ownership] in StableTable.java): identity-weak name keys
expunged on access, NAME_MINT-gated carriers recording their owning table,
dead names keep id/hash but never equate, freshId refuses at exhaustion.
(+) StablePtr strong-root-until-free lifecycle, StableName hash-cons/chase,
BCO admit/wrap/entry parity. (-) double-free, use-after-free, forged/null
carriers, nonzero/short bitmap, negative arity, ptr-unlink drift at wrap
and at AP_UPD entry all refuse loudly.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StableBcoW304Check.java"
REG_LEGS = ("reg-name-forged-mint-refuses", "reg-name-foreign-table-toint-refuses",
            "reg-name-referent-collected-while-named", "reg-name-entry-expunged",
            "reg-id-overflow-ptr-refuses", "reg-id-overflow-name-refuses")
POS_LEGS = ("pos-ptr-deref-identity", "pos-ptr-strong-root", "pos-name-same-referent-same-entry",
            "pos-name-indirection-chase", "pos-dead-name-keeps-id", "pos-bco-entry-selects-ptr",
            "pos-bco-bitmap-input-copied")
NEG_LEGS = ("neg-ptr-double-free-refuses", "neg-ptr-deref-after-free-refuses",
            "neg-ptr-forged-carrier-refuses", "neg-name-toint-nonname-refuses",
            "neg-bco-nonzero-bitmap-refuses", "neg-bco-negative-arity-refuses",
            "neg-bco-unlink-refuses-wrap", "neg-bco-unlink-refuses-entry")
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "StableTable.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w304-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                               cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None)
        proc = subprocess.run([shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
            "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.StableBcoW304Check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in REG_LEGS:
            self.assertIn("ok " + leg, out)
        src = (RTS_SRC / "StableTable.java").read_text(encoding="utf-8")
        self.assertIn("W304 StableName weak identity and mint ownership", src)
    def test_positive(self) -> None:
        out = _run(self)
        for leg in POS_LEGS:
            self.assertIn("ok " + leg, out)
        self.assertIn("stable-bco-w304-cases", out)
        self.assertNotIn("FAIL ", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in NEG_LEGS:
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
if __name__ == "__main__": unittest.main()
