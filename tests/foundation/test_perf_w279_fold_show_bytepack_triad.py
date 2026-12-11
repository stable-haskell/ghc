#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w279-s3d: unboxed Word8 fold-show lane + $w* pack workers.

Gaps repaired: FoldShow fused loop always paid indexWord8Array# + chr# + a
C# box per digit byte, even for a let-bound consumer whose char formal is
already WORD8 (json-parse-render / builder kernels); BytePack recognized
pack/packBytes/unsafePackLenBytes but not their GHC strict workers
$wpack/$wpackBytes/$wunsafePackLenBytes that hot loops actually call.
(+): WORD8 consumer fuses chr#-free feeding indexWord8Array# directly;
$w* workers hit PACK_SPINE/PACK_LEN_SPINE. (-): WORD64/DOUBLE char formal
keeps legacy chr# call; Char8.pack (Char spine), unknown $w*, null decline.
Regression: boxed-Char/unboxed-Char consumers and pack/index keep fusing.
Run after ``make compiler-build-fast``."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / ".build" / "jvm" / "compiler"
RTS = ROOT / ".build" / "jvm" / "rts"
FS = ROOT / "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java"
BP = ROOT / "jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.reflect.Method;
import java.util.*;
public final class W279S3dCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static List<String> bad = new ArrayList<>();
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad.add(n); }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("C#", new Constructor(con("C#"), id("Char"), 0, 1, List.of(Rep.INT), null));
    return m;
  }
  static LetE foldLet(Rep chRep) {
    Ident nilId = new Ident("nil-key", "const", "u", "GHC.Types", "const", "[]", null, 0);
    Closure showCl = fn(List.of(), new App(con("$fShowInteger_integerToString'"), List.of(v("n"), new VarArg(nilId))), List.of(Rep.LIFTED));
    Closure cons = fn(List.of(b("acc", Rep.INT), b("c", chRep)),
        new App(id("ext"), List.of(v("acc"), v("c"))), List.of(Rep.INT));
    Ident f = new Ident("foldl'-key", "var", "u", "Data.List", "var", "foldl'", null, 0);
    App fold = new App(f, List.of(v("f"), new LitArg(new Lit("number", "int", "0", null, null, null, null, null)), v("xs")));
    return new LetE(false, false, List.of(
        new Bind(new Binder(id("n"), List.of(Rep.LIFTED), false), fn(List.of(), new LitE(new Lit("number", "int", "7", null, null, null, null, null)), List.of(Rep.LIFTED))),
        new Bind(new Binder(id("xs"), List.of(Rep.LIFTED), false), showCl),
        new Bind(new Binder(id("f"), List.of(Rep.LIFTED), false), cons)), fold);
  }
  static String kind(String mod, String name) throws Exception {
    Method m = BytePackIntrinsic.class.getDeclaredMethod("match", String.class, String.class);
    m.setAccessible(true);
    Object r = m.invoke(null, mod, name);
    return r == null ? "null" : r.toString();
  }
  public static void main(String[] x) throws Exception {
    Map<String, Constructor> ctors = ctors();
    LetE w8 = foldLet(Rep.WORD8);
    String w8s = FoldShowLowering.rewriteLet(w8, ctors, new HashSet<>()).toString();
    ck(w8s.contains("indexWord8Array#") && !w8s.contains("chr#"), "word8-consumer-chr-free");
    LetE boxed = foldLet(Rep.LIFTED);
    String boxedS = FoldShowLowering.rewriteLet(boxed, ctors, new HashSet<>()).toString();
    ck(boxedS.contains("chr#"), "regression boxed-char still fuses with chr");
    LetE unboxed = foldLet(Rep.INT);
    ck(FoldShowLowering.rewriteLet(unboxed, ctors, new HashSet<>()).toString().contains("chr#"), "regression unboxed-char fuses");
    String dbl = FoldShowLowering.rewriteLet(foldLet(Rep.DOUBLE), ctors, new HashSet<>()).toString();
    ck(dbl.contains("chr#"), "negative double-formal keeps legacy chr call");
    String w64 = FoldShowLowering.rewriteLet(foldLet(Rep.WORD64), ctors, new HashSet<>()).toString();
    ck(w64.contains("chr#"), "negative word64-formal keeps legacy chr call");
    ck(kind("Data.ByteString", "$wpack").equals("PACK_SPINE"), "wpack worker");
    ck(kind("Data.ByteString.Internal.Type", "$wpackBytes").equals("PACK_SPINE"), "wpackBytes worker");
    ck(kind("Data.ByteString.Internal.Type", "$wunsafePackLenBytes").equals("PACK_LEN_SPINE"), "wunsafePackLenBytes worker");
    ck(kind("Data.ByteString", "pack").equals("PACK_SPINE"), "regression pack");
    ck(kind("Data.ByteString", "$windex").equals("INDEX"), "regression windex");
    ck(kind("Data.ByteString.Char8", "pack").equals("null"), "negative Char8 pack Char-spine declines");
    ck(kind("Data.ByteString", "$wfoo").equals("null"), "negative unknown worker declines");
    ck(kind(null, "pack").equals("null"), "negative null module declines");
    System.out.println(bad.isEmpty() ? "ALL OK" : "FAILURES " + bad);
    if (!bad.isEmpty()) System.exit(1);
  }
}
'''
class W279S3d(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (COMP / "ghcjvm/compiler/FoldShowLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-s3d-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W279S3dCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        fs, bp = FS.read_text(), BP.read_text()
        self.assertIn("word8Char", fs)
        for good in ('"$wpack"', '"$wpackBytes"', '"$wunsafePackLenBytes"'):
            self.assertIn(good, bp)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run([shutil.which("java") or "java", "-cp",
                            f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.W279S3dCheck"],
                           capture_output=True, text=True, timeout=300, cwd=str(ROOT))
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
