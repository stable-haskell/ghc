#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 w179 ``native-hs/codegen/`` arch audit.

Defect: ``CodeAtom.applyCodeReloc`` patched ``Arm64PageOff12`` for *every*
word that was not ``LDR Xt`` as an unscaled ``ADD`` imm12, so ``STR Xt``
(scale 8) was mis-patched 8x and ``LDR Wt``/``LDRB``/``NOP`` were silently
rewritten. It now dispatches on opcode (LDR/STR X scaled, ADD X unscaled)
and refuses everything else (``Note [Arm64PageOff12 opcode dispatch]``).
``Arm64MstgCodegen`` gains ``enc{Str,Ldr}64Checked`` /
``enc{StpPre,LdpPost}64Checked`` that refuse misaligned / out-of-range
offsets the masking encoders would silently wrap
(``Note [Checked A64 offset encoders]``).

* regression: STR X low12 is scaled; notes defined once and referenced;
  touched modules compile under the strict warning family.
* positive (+): LDR/STR/ADD patch and in-range checked encoders agree with
  the masking encoders.
* negative (-): LDR W / LDRB / NOP / ADD LSL#12 and misaligned STR refused;
  misaligned and out-of-range checked offsets refused.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
STRICT = [
    "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
]
PKGS = [
    "-hide-all-packages", "-package", "base", "-package", "bytestring",
    "-package", "containers", "-package", "directory", "-package", "filepath",
    "-package", "array", "-package", "process",
]

HARNESS = r"""
module Main (main) where
import CodeAtom
import Arm64MstgCodegen
import Data.Word (Word32, Word64)
import System.Environment (getArgs)

pageoff :: Word64 -> Word32 -> String
pageoff target old = either ("REFUSED " ++) (\w -> "OK " ++ show w) (applyCodeReloc 0x1000 Arm64PageOff12 target old)

res :: Either String Word32 -> String
res = either ("REFUSED " ++) (\w -> "OK " ++ show w)

main :: IO ()
main = do
  [m] <- getArgs
  putStrLn $ case m of
    "str-ok" -> pageoff 0x2008 (encStr64 3 4 0)
    "ldr-ok" -> pageoff 0x2008 (encLdr64 3 4 0)
    "add-ok" -> pageoff 0x2123 (encAddImm64 9 9 0)
    "str-misaligned" -> pageoff 0x2004 (encStr64 3 4 0)
    "ldr-w" -> pageoff 0x2008 0xB9400083
    "ldrb" -> pageoff 0x2008 0x39400083
    "nop" -> pageoff 0x2008 encNop
    "add-lsl12" -> pageoff 0x2008 (encAddImm64 9 9 0 + 0x400000)
    "chk-str-ok" -> res (encStr64Checked 3 4 32760)
    "chk-ldr-ok" -> res (encLdr64Checked 3 4 16)
    "chk-stp-ok" -> res (encStpPre64Checked 29 30 31 (-16))
    "chk-ldp-ok" -> res (encLdpPost64Checked 29 30 31 504)
    "plain-str" -> res (Right (encStr64 3 4 16))
    "plain-stp" -> res (Right (encStpPre64 29 30 31 (-16)))
    "plain-ldp" -> res (Right (encLdpPost64 29 30 31 504))
    "chk-str-unaligned" -> res (encStr64Checked 3 4 4)
    "chk-str-big" -> res (encStr64Checked 3 4 32768)
    "chk-ldr-unaligned" -> res (encLdr64Checked 3 4 12)
    "chk-stp-big" -> res (encStpPre64Checked 29 30 31 512)
    "chk-stp-small" -> res (encStpPre64Checked 29 30 31 (-520))
    "chk-ldp-unaligned" -> res (encLdpPost64Checked 29 30 31 4)
    _ -> "UNKNOWN"
"""


def _find_ghc() -> str:
    import os
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


class UnifiedW179ArchCodegenTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-arch-"))
        src = cls.tmp / "Harness.hs"
        src.write_text(HARNESS)
        obj = cls.tmp / "obj"
        obj.mkdir()
        cls.exe = cls.tmp / "harness"
        build = subprocess.run(
            [cls.ghc, "--make", *STRICT, *PKGS, "-inative-hs/codegen",
             "-inative-hs/mstg", "-inative-hs/jstg", "-main-is", "Main",
             str(src), "-outputdir", str(obj), "-o", str(cls.exe)],
            capture_output=True, text=True, timeout=900, cwd=str(ROOT))
        assert build.returncode == 0, build.stdout[-2000:] + build.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _run(self, mode: str) -> str:
        return subprocess.run(
            [str(self.exe), mode], capture_output=True, text=True,
            timeout=60, cwd=str(self.tmp)).stdout.strip()

    def _word(self, mode: str) -> int:
        out = self._run(mode)
        self.assertTrue(out.startswith("OK "), out)
        return int(out[3:])

    # -- regression --------------------------------------------------------

    def test_regression_str_low12_scaled_by_8(self) -> None:
        """Before the fix STR X got lo<<10 (8x too large): 0x008 -> 0x2000."""
        self.assertEqual(self._word("str-ok"), 0xF9000000 | (1 << 10) | (4 << 5) | 3)

    def test_regression_notes_defined_once_and_referenced(self) -> None:
        for path, note in (
            (CODEGEN / "CodeAtom.hs", "Note [Arm64PageOff12 opcode dispatch]"),
            (CODEGEN / "Arm64MstgCodegen.hs", "Note [Checked A64 offset encoders]"),
        ):
            src = path.read_text(encoding="utf-8")
            self.assertEqual(len(re.findall(r"^-- " + re.escape(note), src, re.M)), 1)
            self.assertIn("See " + note, src)

    # -- positive (+) ------------------------------------------------------

    def test_positive_ldr_and_add_still_patch(self) -> None:
        self.assertEqual(self._word("ldr-ok"), 0xF9400000 | (1 << 10) | (4 << 5) | 3)
        self.assertEqual(self._word("add-ok"), 0x91000000 | (0x123 << 10) | (9 << 5) | 9)

    def test_positive_checked_equals_plain_in_range(self) -> None:
        self.assertEqual(self._word("chk-str-ok"), 0xF9000000 | (0xFFF << 10) | (4 << 5) | 3)
        self.assertEqual(self._word("chk-ldr-ok"), 0xF9400000 | (2 << 10) | (4 << 5) | 3)
        self.assertEqual(self._word("chk-stp-ok"), self._word("plain-stp"))
        self.assertEqual(self._word("chk-ldp-ok"), self._word("plain-ldp"))
        self.assertEqual(self._word("chk-str-ok") & ~(0xFFF << 10), self._word("plain-str") & ~(2 << 10))

    # -- negative (-) ------------------------------------------------------

    def test_negative_unsupported_opcodes_refused(self) -> None:
        for mode in ("ldr-w", "ldrb", "nop", "add-lsl12"):
            self.assertIn("REFUSED Arm64PageOff12: unsupported opcode", self._run(mode), mode)

    def test_negative_misaligned_str_refused(self) -> None:
        self.assertIn("not 8-aligned", self._run("str-misaligned"))

    def test_negative_checked_offsets_refused(self) -> None:
        for mode in ("chk-str-unaligned", "chk-str-big", "chk-ldr-unaligned",
                     "chk-stp-big", "chk-stp-small", "chk-ldp-unaligned"):
            self.assertTrue(self._run(mode).startswith("REFUSED refuse-a64:"), mode)


if __name__ == "__main__":
    unittest.main()
