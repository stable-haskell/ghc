# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w272-s2a): capi libm wrappers admitted (cgrun078).

Regression: ``codeGen/should_run/cgrun078`` compares ``log1p``/``expm1``
primops against ``foreign capi unsafe`` imports. GHC lowers capi imports
to generated wrapper symbols (``ghczuwrapperZC3ZCmainZCMainZClog1p``,
conv ``capi``), but ``Admission.libmForeign`` admitted only ``ccall``
with bare C labels (``log1p``), so every capi libm binding was refused
and the linker rejected the reachable ``Main.main``. Boot-library libm
rows ride bare ``ccall`` labels and already worked; user-module capi
rows did not. Full-lane probe at HEAD: 10queens/ArithInt8/16/32 and
cgrun071/072/074/075/076/077/079/080 pass Main+link+run; only cgrun078
refused (its MachDeps.h siblings are gated earlier by PureTh, out of
scope here).

Fix (general, no workload special-casing): resolve the frozen libm
stem from either carrier -- bare label, or the suffix after the last
``ZC`` of a ``ghczuwrapperZC...`` capi symbol -- and admit the capi
shape under the identical safety/target/function/arity/rep checks.
The Codegen emitter guard mirrors the same stem rule.

Positive (+): bare ccall stems keep their lane methods
(``exp->expDouble``, ``pow->powerDouble``, ``powf->powerFloat``,
``sinf->sinFloat``); capi wrappers for log1p/expm1/log1pf/expm1f/pow
resolve likewise, under any module prefix.
Negative (-): unknown stems, stem-prefix traps (``powx``, ``exp2``),
missing-``ZC`` spellings, bare unknown labels, empty/null all refuse.
"""
from __future__ import annotations
import os, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build"))) / "jvm"
CP = [BUILD / "compiler", BUILD / "rts"]
CG = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
AD = ROOT / "jvm/compiler/src/ghcjvm/compiler/Admission.java"
PROBE = r'''
package ghcjvm.compiler;
public class W272LibmProbe {
  static int fails;
  static void ck(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) fails++;
  }
  static void yes(String label, String method) {
    ck("yes:" + label, Admission.isLibmLabel(label) && method.equals(Admission.libmMethod(label)));
  }
  static void no(String label) {
    ck("no:" + label, !Admission.isLibmLabel(label) && Admission.libmMethod(label) == null);
  }
  public static void main(String[] a) {
    // Regression: exact cgrun078 capi wrapper spellings.
    yes("ghczuwrapperZC3ZCmainZCMainZClog1p", "log1pDouble");
    yes("ghczuwrapperZC2ZCmainZCMainZCexpm1", "expm1Double");
    yes("ghczuwrapperZC1ZCmainZCMainZClog1pf", "log1pFloat");
    yes("ghczuwrapperZC0ZCmainZCMainZCexpm1f", "expm1Float");
    // Positive: bare ccall carriers unchanged; capi under any prefix.
    yes("exp", "expDouble");
    yes("pow", "powerDouble");
    yes("powf", "powerFloat");
    yes("sinf", "sinFloat");
    yes("log1p", "log1pDouble");
    yes("ghczuwrapperZC9ZCfooZCbarZCpow", "powerDouble");
    yes("ghczuwrapperZC4ZCmainZCMainZCsin", "sinDouble");
    // Negative: unknown/prefix-trap/malformed carriers refuse.
    no("ghczuwrapperZC3ZCmainZCMainZCfoobar");
    no("ghczuwrapperZC3ZCmainZCMainZCpowx");
    no("ghczuwrapperZC3ZCmainZCMainZCexp2");
    no("ghczuwrapperlog1p");
    no("logx");
    no("exp2");
    no("");
    no(null);
    System.out.println(fails == 0 ? "w272-libm PASS" : "w272-libm FAIL " + fails);
    if (fails != 0) System.exit(1);
  }
}
'''


class CapiLibmTriad(unittest.TestCase):
    def test_admission_libm_stems(self):
        with tempfile.TemporaryDirectory(prefix="w272-libm-") as td:
            src = Path(td) / "W272LibmProbe.java"
            src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=CP)
            cp = os.pathsep.join([str(classes), *(str(p) for p in CP)])
            p = subprocess.run(
                ["java", "-cp", cp, "ghcjvm.compiler.W272LibmProbe"],
                capture_output=True, text=True, timeout=120, check=False)
            self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
            self.assertIn("w272-libm PASS", p.stdout)

    def test_emitter_mirrors_stem_rule(self):
        cg = CG.read_text(encoding="utf-8")
        ad = AD.read_text(encoding="utf-8")
        emit = cg.split("void emitLibmForeign", 1)[1].split("emitStrlenCString", 1)[0]
        self.assertIn("Admission.libmStem", emit)
        self.assertIn('"capi".equals', emit)
        libm = ad.split("boolean libmForeign", 1)[1].split("boolean strlenCString", 1)[0]
        self.assertIn("libmStem", libm)
        self.assertIn('"capi".equals', libm)


if __name__ == "__main__":
    unittest.main()
