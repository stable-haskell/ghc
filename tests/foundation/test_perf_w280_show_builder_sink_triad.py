#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s3d: show/builder sink lanes w/o per-char Con/thunk.

Gaps repaired: FoldShow boxed-Char inline always paid a per-byte
``let chL = C# cw`` ConRhs thunk+box, even when the builder-sink consumer
only destructures the char (``case c of C# w -> sink acc w``) or discards it
(counting sink); BytePack re-scanned the ctor table per constructor and
allocated filtered lists on every pack attempt.
(+): case-only consumer feeds chr# field binder directly (no ConRhs, no
C# case); unused-char consumer skips chr#+C# entirely. (-): char escaping
as a boxed value, multi-use char, wrong-rep field binder keep boxed let.
Regression: WORD8 lane stays chr#-free; $wpack/$windex dispatch unchanged.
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
public final class W280S3dCheck {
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
  static Expr charCase(Rep fieldRep, boolean alsoUseBoxed) {
    List<Arg> args = new ArrayList<>(List.of(v("acc"), v("w")));
    if (alsoUseBoxed) { args.add(v("c")); }
    return new CaseE(new App(id("c"), List.of()), b("cr", Rep.LIFTED),
        new AltType("alg", 0, con("Char"), null),
        List.of(new Alt("data", con("C#"), null, List.of(b("w", fieldRep)),
            new App(id("ext"), args))));
  }
  static LetE foldLet(Rep chRep, Expr consBody) {
    Ident nilId = new Ident("nil-key", "const", "u", "GHC.Types", "const", "[]", null, 0);
    Closure showCl = fn(List.of(), new App(con("$fShowInteger_integerToString'"), List.of(v("n"), new VarArg(nilId))), List.of(Rep.LIFTED));
    Closure cons = fn(List.of(b("acc", Rep.INT), b("c", chRep)), consBody, List.of(Rep.INT));
    Ident f = new Ident("foldl'-key", "var", "u", "Data.List", "var", "foldl'", null, 0);
    App fold = new App(f, List.of(v("f"), new LitArg(new Lit("number", "int", "0", null, null, null, null, null)), v("xs")));
    return new LetE(false, false, List.of(
        new Bind(new Binder(id("n"), List.of(Rep.LIFTED), false), fn(List.of(), new LitE(new Lit("number", "int", "7", null, null, null, null, null)), List.of(Rep.LIFTED))),
        new Bind(new Binder(id("xs"), List.of(Rep.LIFTED), false), showCl),
        new Bind(new Binder(id("f"), List.of(Rep.LIFTED), false), cons)), fold);
  }
  static String fused(Rep chRep, Expr body) {
    return FoldShowLowering.rewriteLet(foldLet(chRep, body), ctors(), new HashSet<>()).toString();
  }
  static String kind(String mod, String name) throws Exception {
    Method m = BytePackIntrinsic.class.getDeclaredMethod("match", String.class, String.class);
    m.setAccessible(true);
    Object r = m.invoke(null, mod, name);
    return r == null ? "null" : r.toString();
  }
  public static void main(String[] x) throws Exception {
    String caseOnly = fused(Rep.LIFTED, charCase(Rep.INT, false));
    ck(caseOnly.contains("indexWord8Array#") && caseOnly.contains("chr#"), "case-only fuses via chr field");
    ck(!caseOnly.contains("ConRhs") && !caseOnly.contains("ConE["), "case-only no per-char Con thunk/box");
    String unused = fused(Rep.LIFTED, new App(id("ext"), List.of(v("acc"))));
    ck(unused.contains("indexWord8Array#") && !unused.contains("chr#"), "unused-char sink skips chr");
    ck(!unused.contains("ConRhs"), "unused-char sink no Con thunk");
    String escape = fused(Rep.LIFTED, new App(id("ext"), List.of(v("acc"), v("c"))));
    ck(escape.contains("chr#") && escape.contains("ConRhs"), "negative boxed-escape keeps let box");
    String multi = fused(Rep.LIFTED, charCase(Rep.INT, true));
    ck(multi.contains("chr#") && multi.contains("ConE["), "negative multi-use char keeps legacy box");
    String wrongRep = fused(Rep.LIFTED, charCase(Rep.WORD64, false));
    ck(wrongRep.contains("chr#") && wrongRep.contains("ConE["), "negative wrong field rep keeps legacy box");
    String w8 = fused(Rep.WORD8, new App(id("ext"), List.of(v("acc"), v("c"))));
    ck(w8.contains("indexWord8Array#") && !w8.contains("chr#"), "regression word8 lane chr-free");
    ck(kind("Data.ByteString", "$wpack").equals("PACK_SPINE"), "regression wpack worker");
    ck(kind("Data.ByteString", "$windex").equals("INDEX"), "regression windex");
    ck(kind("Data.ByteString.Char8", "pack").equals("null"), "negative Char8 pack declines");
    ck(kind(null, "pack").equals("null"), "negative null module declines");
    System.out.println(bad.isEmpty() ? "ALL OK" : "FAILURES " + bad);
    if (!bad.isEmpty()) System.exit(1);
  }
}
'''
class W280S3d(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (COMP / "ghcjvm/compiler/FoldShowLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-s3d-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W280S3dCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        fs, bp = FS.read_text(), BP.read_text()
        self.assertIn("charDirect", fs)
        self.assertIn("SHAPE_NIL", bp)
        self.assertIn("resolvePackCtors", bp)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run([shutil.which("java") or "java", "-cp",
                            f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.W280S3dCheck"],
                           capture_output=True, text=True, timeout=300, cwd=str(ROOT))
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
