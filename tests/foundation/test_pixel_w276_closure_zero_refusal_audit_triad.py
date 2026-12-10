# SPDX-License-Identifier: Apache-2.0
"""W276-s2a triad: closure refusal audit + CombinatorSpecializer HOF guards.

Regression (Java): ``guardKont`` accepted a captured-lane continuation Pap
and ``methodOf`` returned any zero-capture Pap at the slot without checking
dict-info/method-fun identity -- the same typed-HOF misapply class w275
fixed in guardDict/guardWidePap/scanExtract, left open in the remaining
guards (containers/binary HOF continuations carry captured lanes).
Positive: zero-capture guards hit; audit classifies watched refusals.
Negative: captured/wrong-fun/wrong-dict miss; strict zero-refusal gate
refuses watched refusals only, junk stderr never crashes the audit.
"""
import json, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

HARNESS = r'''
import ghcjvm.rts.*;
import java.util.*;
public final class W276Check {
  static Info mk(String n) { return new Info(null, 0, Abi.FUNCTION, n, 1, 0, 0, 0, 0, new byte[0]); }
  static Info mkPap() { return new Info(null, 0, Abi.PAP, "pap", 0, 0, 0, 0, 0, new byte[0]); }
  static void ok(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) {
    Info meth = mk("Data.Map.Internal.$fFoldableMap$hofspec3");
    Info other = mk("other"); Info papInfo = mkPap();
    Pap zero = Pap.of0(papInfo, meth, 1);
    Pap captured = Pap.ofW1R1(papInfo, meth, 65L, new Object(), new byte[]{5, 0}, 1);
    ok(CombinatorSpecializer.guardKont(zero, meth), "zero-capture kont hits");
    ok(!CombinatorSpecializer.guardKont(captured, meth), "captured-lane kont must miss");
    ok(!CombinatorSpecializer.guardKont(zero, other), "wrong-fun kont must miss");
    ok(!CombinatorSpecializer.guardKont(null, meth), "null kont must miss");
    Con dict = Con.ofRef1(0, zero);
    List<Object> data = Arrays.asList(null, null, dict.info, meth);
    ok(CombinatorSpecializer.methodOf(data, dict, 0) == zero, "methodOf hits");
    Con wrongFun = Con.ofRef1(0, Pap.of0(papInfo, other, 1));
    ok(CombinatorSpecializer.methodOf(data, wrongFun, 0) == null, "methodOf wrong-fun");
    Con wrongDict = Con.ofRef1(0, zero);
    List<Object> wrongData = Arrays.asList(null, null, mk("nope"), meth);
    ok(CombinatorSpecializer.methodOf(wrongData, wrongDict, 0) == null, "methodOf wrong-dict");
    System.out.println("W276 OK");
  }
}
'''


def _line(mod, binding, reason):
    return f"ghc-jvm-compiler: {mod}: refused {binding}: {reason}"


WATCHED_STDERR = "\n".join([
    _line("Data.Text.Encoding", "Data.Text.Encoding.encodeUtf8",
          "call of Data.Text.Internal.encodeUtf8 from unit text-2.1.3, which is not in the program"),
    _line("Data.ByteString.Internal", "Data.ByteString.Internal.packChars_$spackChunks",
          "primop memcpy# argument 1 expects Addr#, got Word8#"),
    _line("Data.Map.Internal", "Data.Map.Internal.fromList", "unsupported shape: saturated let"),
    _line("System.Posix.Files", "System.Posix.Files.getFileStatus", "opaque refusal"),
    _line("System.Process.Posix", "System.Process.Posix.createProcess", "opaque refusal"),
    _line("System.Directory", "System.Directory.createDirectory", "opaque refusal"),
    "junk line that must never crash the audit",
])
DOCS = [Path(f".build/testsuite-closure/{s}.jstg.json") for s in (
    "text-2.1.3_Data.Text.Encoding", "bytestring-0.12.2.0_Data.ByteString.Internal",
    "containers-0.8_Data.Map.Internal", "unix-2.8.8.0_System.Posix.Files",
    "process-1.6.29.0_System.Process.Posix", "directory-1.3.10.0_System.Directory",
    "Data.Fixed")]


class RefusalAudit(unittest.TestCase):
    def test_positive_classifies_watched_and_covers_all_docs(self):
        audit = jar.audit_refusals(WATCHED_STDERR, DOCS)
        self.assertEqual(audit["docs"], len(DOCS))
        self.assertEqual(set(audit["modules"]), {p.stem.removesuffix(".jstg") for p in DOCS})
        self.assertEqual(audit["watched_refusals"],
                         {"bytestring": 1, "containers": 1, "directory": 1,
                          "process": 1, "text": 1, "unix": 1})
        mods = audit["modules"]
        self.assertEqual(mods["text-2.1.3_Data.Text.Encoding"]["refusals"][0]["category"],
                         "missing-binding")
        self.assertEqual(mods["bytestring-0.12.2.0_Data.ByteString.Internal"]["refusals"][0]["category"], "primop")
        self.assertEqual(mods["containers-0.8_Data.Map.Internal"]["refusals"][0]["category"], "unsupported")
        self.assertEqual(mods["Data.Fixed"]["refusals"], [])
        self.assertEqual(mods["Data.Fixed"]["watched"], None)

    def test_regression_all_315_modules_audited_deterministically(self):
        docs = [Path(f"text-2.1.3_Data.Text.M{i}.jstg.json") for i in range(315)]
        lines = WATCHED_STDERR.splitlines()
        a1 = jar.audit_refusals(WATCHED_STDERR, docs)
        a2 = jar.audit_refusals("\n".join(reversed(lines)), docs)
        # 315 inputs plus the 6 stderr modules with no input document
        # (recorded, never dropped); every input stem present.
        self.assertEqual(a1["docs"], 321)
        self.assertTrue({p.name.removesuffix(".jstg.json") for p in docs} <= set(a1["modules"]))
        self.assertEqual(a1, a2)
        self.assertEqual(jar.audit_json(a1), jar.audit_json(a2))
        self.assertIn('"docs": 321', jar.audit_json(a1))

    def test_negative_strict_gate_refuses_watched_only(self):
        watched = jar.audit_refusals(WATCHED_STDERR, DOCS)
        self.assertTrue(jar.zero_refusal_refuses(watched, strict=True))
        self.assertFalse(jar.zero_refusal_refuses(watched, strict=False))
        unwatched = jar.audit_refusals(
            _line("Data.Fixed", "Data.Fixed.floor", "opaque refusal"), DOCS)
        self.assertFalse(jar.zero_refusal_refuses(unwatched, strict=True))
        empty = jar.audit_refusals("", DOCS)
        self.assertFalse(jar.zero_refusal_refuses(empty, strict=True))
        self.assertEqual(empty["watched_refusals"]["text"], 0)


class CombinatorGuardShape(unittest.TestCase):
    def test_java_guards_refuse_captured_lane_and_wrong_identity(self):
        rts = ROOT / ".build/jvm/rts"
        if not rts.is_dir() or not shutil.which("javac"):
            self.skipTest("rts classes/javac absent: run make rts-build-fast")
        with tempfile.TemporaryDirectory(prefix="w276-") as td:
            src = Path(td) / "W276Check.java"; src.write_text(HARNESS, encoding="utf-8")
            spec = ROOT / "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java"
            out = cached_javac([spec, src], classpath=[rts])
            java = Path(shutil.which("javac")).parent / "java"
            run = subprocess.run([str(java), "-cp", f"{out}:{rts}", "W276Check"],
                                 capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout)
            self.assertIn("W276 OK", run.stdout)


if __name__ == "__main__":
    unittest.main()
