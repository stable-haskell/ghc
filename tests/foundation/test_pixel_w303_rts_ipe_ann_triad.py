# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w303-06): ghc-heap carrier unpack + IPE + annotate.

Regression: heap_all/T21622 decode every closure through unpackClosure#
but only pointer-free constructors and thunks decoded (PAP, pointer-field
constructors, ByteArray/HsArray/cells/Weak/BCO/AP refused FAULT);
ann_frame/T26507 lane: the annotate bracket masked body failures that
had already unwound the frame, and pop half-popped corrupt stacks.
Positive (+): pinned native tipes/layouts for PAP/FUN, CONSTR_1_0,
ARR_WORDS, MUT_ARR, MUT_VAR, MVAR, TVAR, WEAK, BCO, AP; whereFrom miss
legs; IPE miss/hit; BCO/AP closureSize. Negative (-): non-guest refs,
null carriers, bare-FUN without heap info, corrupt annotate pop.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "IpeAnnotateW303Check.java"
HEAP_CHECKS = {
  "UnpackDeadWeakCheck": "67 checks passed",
  "UnpackWeakLinkCheck": "40 checks passed",
  "UnpackPapDescriptorCheck": "45 checks passed",
  "InfoHeapInfoNullaryW504Check": "7 passed, 0 failed",
}

def _run(cp: str, cls: str = "ghcjvm.rts.IpeAnnotateW303Check") -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  argv = [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-Xverify:all",
          "-cp", cp, cls]
  return subprocess.run(argv, cwd=str(ROOT), capture_output=True, text=True,
                        timeout=300, env=env)

class W303RtsIpeAnnTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "UnpackClosureOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    probes = [CHECK, *(CHECK.with_name(f"{name}.java") for name in HEAP_CHECKS)]
    cls.probe_dir = cached_javac(probes, classpath=[RTS],
                                 cache_root=Path(cls._tmp.name) / "cache")
    cls.cp = f"{cls.probe_dir}{os.pathsep}{RTS}"
    cls.out = _run(cls.cp)

  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()

  def test_positive(self):
    p = self.out
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("IpeAnnotateW303Check: 85 checks passed", p.stdout)
    for leg in ("con-ref tipe CONSTR_1_0", "pap tipe PAP", "pap split arity|nargs",
                "barefun tipe FUN", "fun-info tipe FUN", "bytearray tipe ARR_WORDS",
                "hsarray tipe MUT_ARR_DIRTY", "mutvar tipe", "mvar tipe MVAR_DIRTY",
                "tvar tipe", "weak tipe WEAK", "weak ptrs key/value/action",
                "bco tipe BCO", "ap0 tipe AP", "bco closureSize", "ap0 closureSize",
                "wherefrom-weak miss", "wherefrom-bytearray miss",
                "ipe miss untouched", "ipe hit", "annotate bracket value",
                "annotate no-mask"):
      self.assertIn(f"ok {leg}", p.stdout, leg)

  def test_negative(self):
    p = self.out
    for leg in ("pap-dirty-ref refused", "pap-dirty-ref banks preserved",
                "wherefrom-barefun-noheap refused", "wherefrom-null refused",
                "annotate pop corrupt refused", "annotate pop empty refused",
                "null-carrier refused", "null-carrier banks preserved",
                "con-nonguest-ref refused", "con-nonguest-ref banks preserved"):
      self.assertIn(f"ok {leg}", p.stdout, leg)

  def test_heap_layouts(self):
    for name, expected in HEAP_CHECKS.items():
      with self.subTest(check=name):
        out = _run(self.cp, f"ghcjvm.rts.{name}")
        self.assertEqual(out.returncode, 0, out.stdout + out.stderr)
        self.assertIn(f"{name}: {expected}", out.stdout)

  def test_regression_sources(self):
    pins = {
      "UnpackClosureOps.java": ("unpackCarrier", "unpackPap", "unpackAp0",
                                "carrierStructAddr", "Wave 303 ghc-heap Carrier Unpack",
                                "publishUnpackedCon", "isGuestValue"),
      "WhereFromOps.java": ("whereFromCarrier", "refuseFunNoHeap", "carrierKeyAddr"),
      "HeapClosureOps.java": ("W303 closureSize# BCO Admission",
                              "W303 closureSize# AP Admission"),
      "AnnotateStackOps.java": ("Annotate Bracket No-Mask", "stackDepthRefs() < 2"),
      "IpeOps.java": ("lookupWord8", "OFF_CLOSURE_DESC"),
      "IpeRegistry.java": ("publish", "equalTo"),
    }
    for name, sigs in pins.items():
      src = (SRC / name).read_text(encoding="utf-8")
      for sig in sigs:
        self.assertIn(sig, src, f"{name}:{sig}")

if __name__ == "__main__":
  unittest.main()
