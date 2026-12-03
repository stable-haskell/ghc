# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for pixel-opt-specialize-drain.

Lane scope (``Goal-0005-Category: none``): six MSTG opt passes only --
``ConstructorSpecializePass``, ``PeepholeLicmPass``,
``ForwarderCallThroughPass``, ``DemandThunkElisionPass``,
``DemandProducerCloningPass``, ``KnownHofSpecializePass`` -- plus
``jvm/compiler/test/`` and this file. No benchmark, symbol, or constant
special-casing anywhere (INV-QUAL-006); no ``benchmarks/suite/**``,
``.hs`` kernel, or hand-emitted AST/IR edits (INV-TEST-004); no weakened
test, oracle, threshold, normalizer, or assertion (INV-TEST-003).

Defects repaired (general form, binder keys and expression shapes only):

1. ``DemandProducerCloningPass`` demand collection (``Planner``) and
   call-site retargeting (``Retargeter``) resolved producer references by
   bare binder key with no lexical scope. A nested binder reusing a
   producer's top-level key (case binder, alternative binder, ``let``
   binding, or closure formal -- all verifier-legal shadowing, cf. the
   ``FwdShadow`` fixture in ``ForwarderCallThroughCheck``) made a
   demanding scrutinee of the *local* value attribute demand to, and
   retarget at, the top-level producer's clone: a miscompile. Both
   phases now thread one lexical ``Scope`` (see
   ``Note [Clone retarget shadowing]``); suppression is
   suppression-only, so documents without shadowing are unaffected.
2. ``ForwarderCallThroughPass`` registered a forwarder whose key is bound
   twice only when *both* bindings were forwarder-shaped (the
   duplicate-key guard sat after the shape early-returns). A mixed-shape
   duplicate (one forwarder-shaped, one not) stayed registered and
   retargeted calls at the wrong target. Registration now refuses any
   key bound twice at top level, unconditionally (``JstgVerify`` already
   rejects such documents; the pass itself now fails closed too).
3. ``PeepholeLicmPass`` loop-worker harvest ran one full-tree
   ``occursFree`` scan per group key per body (``mentionsNoGroupKey``)
   and again per key per body to build the cycle-detection edges
   (``recursiveBindKeys``): ``O(V^2 * N)`` per top-level ``rec`` group
   and per nested ``rec`` let. Both now build one single-pass
   ``freeKeys`` set per body (see ``Note [Single-pass free keys]``) and
   test membership: identical answers, ``O(V * N)`` edge work.

* regression: the exact failing-first repros -- the shadowed demanding
  scrutinee retargeted at the top-level clone before the fix (demand
  recorded + ``callsite-retargeted`` fired), the mixed-shape duplicate
  forwarder registered and rewrote before the fix, and the per-key scan
  cluster paid the quadratic -- all fail closed after the fix.
* positive (+): unshadowed demanding sites still clone (``$cpr`` and
  ``$strictFields``) and retarget; every transformed program passes
  ``Loader.check`` and pre/post execution agrees exactly; the
  ``freeKeys``/``occursFree`` differential holds on shadowing torture
  documents; a second full pass application is the identical document
  (fixpoint convergence, no redundant rework).
* negative (-): shadowed sites (case binder, alt binder, ``let`` bind,
  closure formal, top-level formal) never record demand nor retarget;
  duplicate-key forwarders never register; ``"none"`` (``-O0``) stays
  identity; corrupt/foreign shapes fail closed with zero crashes.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OPT_DIR = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"
TEST_DIR = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
TEST_OPT_DIR = TEST_DIR / "opt"

JAVA_CHECK = "ghcjvm.compiler.PixelOptSpecializeCheck"
JAVA_FREEKEYS_CHECK = "ghcjvm.compiler.opt.PixelOptSpecializeFreeKeysCheck"

CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_java(check: str) -> str:
    """Run the Java triad check; cache stdout per check class + args."""
    if check in CHECK_OUT:
        return CHECK_OUT[check]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, check],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (check, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    CHECK_OUT[check] = out
    return out


def _read(name: str) -> str:
    return (OPT_DIR / name).read_text(encoding="utf-8")


class PixelOptSpecializeFiles(unittest.TestCase):
    def test_lane_files_present_and_scoped(self) -> None:
        for name in ("ConstructorSpecializePass.java",
                     "PeepholeLicmPass.java",
                     "ForwarderCallThroughPass.java",
                     "DemandThunkElisionPass.java",
                     "DemandProducerCloningPass.java",
                     "KnownHofSpecializePass.java"):
            self.assertTrue((OPT_DIR / name).is_file(), name)
        self.assertTrue(
            (TEST_DIR / "PixelOptSpecializeCheck.java").is_file())
        self.assertTrue(
            (TEST_OPT_DIR / "PixelOptSpecializeFreeKeysCheck.java").is_file())
        # Lane forbids touching neighboring passes/rts/validator/benchmarks.
        for forbidden in ("StreamFoldFusionPass.java",
                          "JvmDirectWorkerLowering.java"):
            text = _read(forbidden) if (OPT_DIR / forbidden).exists() else ""
            self.assertNotIn("Clone retarget shadowing", text, forbidden)
            self.assertNotIn("Single-pass free keys", text, forbidden)

    def test_no_benchmark_symbol_special_casing(self) -> None:
        blob = "\n".join(_read(n) for n in (
            "ConstructorSpecializePass.java", "PeepholeLicmPass.java",
            "ForwarderCallThroughPass.java", "DemandThunkElisionPass.java",
            "DemandProducerCloningPass.java", "KnownHofSpecializePass.java"))
        for token in ("nofib", "NoFib", "benchmark", "Benchmark",
                      "json-parse-render", "ffi-downcall-upcall"):
            # Historical gate comments may name the workload that motivated
            # a rule; no *matching* on such names is what INV-QUAL-006 bans.
            for m in re.finditer(re.escape(token), blob):
                window = blob[max(0, m.start() - 120):m.start()]
                self.assertNotRegex(
                    window,
                    r"(?i)(equals|matches|contains|startsWith|endsWith|case|switch)\s*\(?[^;]{0,80}$",
                    "special-casing near %r" % token)

    def test_note_anchors_present(self) -> None:
        producer = _read("DemandProducerCloningPass.java")
        self.assertIn("Note [Clone retarget shadowing]", producer)
        self.assertIn("See Note [Clone retarget shadowing]", producer)
        peephole = _read("PeepholeLicmPass.java")
        self.assertIn("Note [Single-pass free keys]", peephole)
        self.assertIn("See Note [Single-pass free keys]", peephole)
        forwarder = _read("ForwarderCallThroughPass.java")
        self.assertIn("bound twice", forwarder)


class PixelOptSpecializeRegression(unittest.TestCase):
    def test_java_triad_green(self) -> None:
        out = _run_java(JAVA_CHECK)
        self.assertIn("pixel-opt-specialize-cases ok", out)
        fails = re.findall(r"^FAIL .*$", out, re.MULTILINE)
        self.assertEqual(fails, [])
        free = _run_java(JAVA_FREEKEYS_CHECK)
        self.assertIn("pixel-opt-specialize-freekeys-cases ok", free)
        self.assertEqual(re.findall(r"^FAIL .*$", free, re.MULTILINE), [])


class PixelOptSpecializePositive(unittest.TestCase):
    def test_clone_and_retarget_leg(self) -> None:
        out = _run_java(JAVA_CHECK)
        self.assertIn("ok reg: both clone kinds emitted", out)
        self.assertIn("ok reg: only unshadowed sites retarget", out)
        self.assertIn("ok loader-pos-pre", out)
        self.assertIn("ok loader-pos-post", out)
        self.assertIn("ok pos: pre/post execution agrees", out)
        self.assertIn("ok pos: shadowed entry agrees", out)

    def test_efficiency_leg(self) -> None:
        free = _run_java(JAVA_FREEKEYS_CHECK)
        self.assertIn("ok eff: freeKeys matches occursFree", free)
        self.assertIn("ok eff: shadowed keys excluded, free keys kept", free)
        out = _run_java(JAVA_CHECK)
        self.assertIn("ok eff: second apply is identity", out)


class PixelOptSpecializeNegative(unittest.TestCase):
    def test_shadow_and_duplicate_legs(self) -> None:
        out = _run_java(JAVA_CHECK)
        self.assertIn("ok reg: shadowed sites keep the producer call", out)
        self.assertIn("ok reg: shadow-only demand emits no clone", out)
        self.assertIn("ok reg: duplicate forwarder never registers", out)
        self.assertIn("ok reg: duplicate top-level keys stay refused", out)
        self.assertIn("ok neg: none spec is the identical document", out)
        self.assertIn("ok neg: fornames resolve", out)


if __name__ == "__main__":
    unittest.main()
