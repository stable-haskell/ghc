#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: upstream simpl021 big-Integer external (no synth).

Regression (simplCore/should_compile/simpl021, upstream Makefile:
``-c Simpl021A.hs -O`` then ``-c Simpl021B.hs -O``): compiling Main
was refused with ``production-rts: Main: invalid static literal for
unlifted``.  The imported constant ``j = 12345678901234567890123``
(> 2^64) carries a pre-CorePrep interface unfolding
``IP# (LitNumber LitNumBigNat ...)``; ``synthManifest`` materialized
it in Main as a static whose ``ByteArray#`` field rep is
``unlifted``, a shape the static wire cannot carry (no byte-array
payload in a static argument).  The fix refuses BigNat literal
arguments in both manifest adapters' ``argLit`` and keeps the plain
external entry -- never synthesizing a value the wire cannot
represent.  ``JvmProductionStatics`` is unchanged and still refuses
the static shape fail-closed (pinned in
``JvmProductionStaticsCheck``); this installed triad proves the
end-to-end consequence instead: ``j`` resolves as an actual external
from its home module ``Simpl021A`` (same-run sibling at link time,
not a boot-archive import), so no manifest-validation change is
needed.

Positive (+): a real linked run of the verbatim upstream pair
prints exactly ``123`` and ``12345678901234567890123``.

Negative (-): a missing home module and a reference to a binding
``Simpl021A`` does not export are both refused with no jar; the
static refusal assertion is retained unchanged.

Generated programs run only through the fixture's bounded,
sandboxed launcher (``sandbox-exec`` on darwin, timeout); compiles
run in the fixture's poison-shimmed cold child env.
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

CORPUS = (Path(os.environ.get("GHC_SRC", str(ad.PINNED_SOURCE)))
          / "testsuite/tests/simplCore/should_compile")
STG_TO_MSTG = ROOT / "native-hs/mstg/StgToMstg.hs"
EXPORT = ROOT / "frontend/src/GhcJvm/Frontend/Export.hs"
STATICS = ROOT / "native-hs/mstg/JvmProductionStatics.hs"
EXPECTED_STDOUT = b"123\n12345678901234567890123\n"


class BigNatExternalSourcePin(unittest.TestCase):
    """No-compiler pin: both adapters refuse BigNat synthesis,
    statics refusal retained verbatim (no bignat lane added)."""

    def test_regression_adapters_keep_bignat_external(self):
        stg = STG_TO_MSTG.read_text()
        exp = EXPORT.read_text()
        self.assertIn("argLit (Lit (LitNumber LitNumBigNat _)) = Nothing",
                      stg)
        self.assertIn("compatLitNumIsBigNat nt", exp)
        self.assertIn("argLit (Lit (CompatLitNumber nt _))", exp)

    def test_negative_statics_refusal_retained_no_bignat_lane(self):
        statics = STATICS.read_text()
        self.assertIn('"invalid static literal for "', statics)
        self.assertNotIn("bignat", statics)


class Simpl021BignatExternalInstalledTriad(InstalledCompilerFixture):
    def _run(self, land, args):
        if self.hits.exists():
            self.hits.unlink()
        res = subprocess.run([str(self.ghc), *args], cwd=land,
                             env=self.child, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def _argv(self, tail):
        return ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar")] + list(tail)

    def _stage_upstream(self, land):
        for name in ("Simpl021A.hs", "Simpl021B.hs"):
            src = CORPUS / name
            if not src.is_file():
                self.skipTest(f"pinned corpus not present: {src}")
            (land / name).write_bytes(src.read_bytes())

    def test_regression_simpl021_c_O_separate_invocations(self):
        land = self.workdir("simpl021-c")
        self._stage_upstream(land)
        # Upstream Makefile recipe verbatim: separate -c -O per file.
        res_a = self._run(land, self._argv(
            ["-v0", "-c", "Simpl021A.hs", "-O"]))
        self.assertEqual(res_a.returncode, 0, res_a.stderr[-1000:])
        res_b = self._run(land, self._argv(
            ["-v0", "-c", "Simpl021B.hs", "-O"]))
        self.assertEqual(res_b.returncode, 0, res_b.stderr[-1000:])
        # Pre-fix refusal text must not appear on either invocation.
        self.assertNotIn(b"invalid static literal",
                         res_a.stdout + res_a.stderr)
        self.assertNotIn(b"invalid static literal",
                         res_b.stdout + res_b.stderr)

    def test_positive_linked_run_prints_both_integers(self):
        land = self.workdir("simpl021-linked")
        self._stage_upstream(land)
        jar = land / "Simpl021.jar"
        res = self._run(land, self._argv(
            ["-v0", "Simpl021B.hs", "-O", "-o", "Simpl021.jar"]))
        self.assertEqual(res.returncode, 0, res.stderr[-1000:])
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0)
        # Sandboxed, bounded run (fixture run_jar): j must arrive as
        # a real external from home module Simpl021A in this link --
        # broken linkage would refuse the link or corrupt the value.
        run = self.run_jar(jar)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, EXPECTED_STDOUT, b""),
                         run.stderr[-1000:])

    def test_negative_missing_home_and_unknown_binding(self):
        # Missing home module: B alone cannot resolve its import.
        land = self.workdir("simpl021-nohome")
        src_b = CORPUS / "Simpl021B.hs"
        if not src_b.is_file():
            self.skipTest(f"pinned corpus not present: {src_b}")
        (land / "Simpl021B.hs").write_bytes(src_b.read_bytes())
        res = self._run(land, self._argv(
            ["-v0", "-c", "Simpl021B.hs", "-O"]))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        self.assertIn(b"Simpl021A", res.stdout + res.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])
        # Unexported binding: A present, B references a name it
        # does not define -- refused, no jar, never synthesized.
        land2 = self.workdir("simpl021-unknown")
        self._stage_upstream(land2)
        bad_b = (land2 / "Simpl021B.hs").read_text().replace(
            "print j", "print missingBinding")
        self.assertNotEqual(bad_b, (land2 / "Simpl021B.hs").read_text())
        (land2 / "Simpl021B.hs").write_text(bad_b)
        res2 = self._run(land2, self._argv(
            ["-v0", "Simpl021B.hs", "-O", "-o", "Simpl021.jar"]))
        self.assertNotEqual(res2.returncode, 0, res2.stderr[-1000:])
        self.assertIn(b"missingBinding", res2.stdout + res2.stderr)
        self.assertEqual(list(land2.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
