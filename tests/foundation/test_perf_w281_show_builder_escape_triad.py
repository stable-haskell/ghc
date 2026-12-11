#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w281-s3d: show/builder/escape buffer reuse.

Regression: FoldShow copied scope maps per binder-free case/empty let;
BytePack allocated cons-index lambdas + a scruts map/int[] per index
attempt; RegionEscape copied the manifest set then list and allocated
a singleton rep list per constructor field.
(+): binder-free case/empty-let folds still fuse; index slots resolve
packed (pair and $dIP triple); manifest union order/dedup preserved;
scalar rep singletons are shared. (-): null alt binders refuse; bad
dict/conflicting ByteString scruts decline (-1); missing descriptors
stay out of the manifest; vector reps never alias scalar singletons.
Run after ``make validator-build-fast compiler-build-fast``."""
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
RE = ROOT / "jvm/compiler/src/ghcjvm/compiler/RegionEscapeLowering.java"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.reflect.Method;
import java.util.*;
public final class W281S3dCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident named(String k, String n) { return new Ident(k, "binder", null, null, "var", n, null, 0); }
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
  static LetE foldLet(Expr body) {
    Ident nilId = new Ident("nil-key", "const", "u", "GHC.Types", "const", "[]", null, 0);
    Closure showCl = fn(List.of(), new App(con("$fShowInteger_integerToString'"), List.of(v("n"), new VarArg(nilId))), List.of(Rep.LIFTED));
    Closure cons = fn(List.of(b("acc", Rep.INT), b("c", Rep.WORD8)), new App(id("ext"), List.of(v("acc"), v("c"))), List.of(Rep.INT));
    Ident f = new Ident("foldl'-key", "var", "u", "Data.List", "var", "foldl'", null, 0);
    App fold = new App(f, List.of(v("f"), new LitArg(new Lit("number", "int", "0", null, null, null, null, null)), v("xs")));
    List<Bind> binds = List.of(
        new Bind(new Binder(id("n"), List.of(Rep.LIFTED), false), fn(List.of(), new LitE(new Lit("number", "int", "7", null, null, null, null, null)), List.of(Rep.LIFTED))),
        new Bind(new Binder(id("xs"), List.of(Rep.LIFTED), false), showCl),
        new Bind(new Binder(id("f"), List.of(Rep.LIFTED), false), cons));
    return new LetE(false, false, binds, body == null ? fold : body);
  }
  static Expr foldApp() { return foldLet(null).body(); }
  static String kind(String mod, String name) throws Exception {
    Method m = BytePackIntrinsic.class.getDeclaredMethod("match", String.class, String.class);
    m.setAccessible(true);
    Object r = m.invoke(null, mod, name);
    return r == null ? "null" : r.toString();
  }
  static CaseE algCase(String scrutKey, String tycon, Expr rhs) {
    return new CaseE(new App(id(scrutKey), List.of()), b("cs", Rep.LIFTED),
        new AltType("alg", 0, con(tycon), null),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }
  static int slots(Closure cl, List<Binder> live) throws Exception {
    Method m = BytePackIntrinsic.class.getDeclaredMethod("matchIndexFormals", Closure.class, List.class);
    m.setAccessible(true);
    return (Integer) m.invoke(null, cl, live);
  }
  public static void main(String[] x) throws Exception {
    // FoldShow (+): scopeless case (null binder, binder-free alt) and empty let still fuse.
    Expr inCase = new CaseE(new App(id("ext"), List.of()), null,
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), foldApp())));
    String c1 = FoldShowLowering.rewriteLet(foldLet(inCase), ctors(), new HashSet<>()).toString();
    ck(c1.contains("indexWord8Array#"), "plus binder-free case fuses");
    String c2 = FoldShowLowering.rewriteLet(foldLet(new LetE(false, false, List.of(), foldApp())), ctors(), new HashSet<>()).toString();
    ck(c2.contains("indexWord8Array#"), "plus empty let fuses");
    // FoldShow (-): null alt binders refuse fail-closed, input unchanged.
    Expr nullAlt = new CaseE(new App(id("ext"), List.of()), null,
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, null, foldApp())));
    LetE in3 = foldLet(nullAlt);
    LetE out3 = FoldShowLowering.rewriteLet(in3, ctors(), new HashSet<>());
    ck(out3 == in3 && FoldShowLowering.drainRefusal().contains("binder list"), "minus null alt binders refuse");
    // BytePack (+): $dIP triple (bs=1,idx=2 -> 6) and swapped pair (bs=1,idx=0 -> 4).
    Binder dict = new Binder(named("dict", "$dIP"), List.of(Rep.LIFTED), false);
    Closure idxBody = fn(List.of(), algCase("bs", "ByteString", algCase("idx", "Int", new App(id("ext"), List.of()))), List.of(Rep.LIFTED));
    ck(slots(idxBody, List.of(dict, b("bs", Rep.LIFTED), b("idx", Rep.LIFTED))) == 6, "plus $dIP triple packed");
    ck(slots(idxBody, List.of(b("idx", Rep.LIFTED), b("bs", Rep.LIFTED))) == 4, "plus pair packed");
    Binder plain = new Binder(named("dict", "plain"), List.of(Rep.LIFTED), false);
    ck(slots(idxBody, List.of(plain, b("bs", Rep.LIFTED), b("idx", Rep.LIFTED))) == -1, "minus non-$d triple declines");
    Closure conflict = fn(List.of(), algCase("bs", "ByteString", algCase("bs2", "ByteString", algCase("idx", "Int", new App(id("ext"), List.of())))), List.of(Rep.LIFTED));
    ck(slots(conflict, List.of(dict, b("bs", Rep.LIFTED), b("bs2", Rep.LIFTED))) == -1, "minus conflicting ByteString declines");
    ck(kind("Data.ByteString", "$wpack").equals("PACK_SPINE"), "regression $wpack worker");
    ck(kind("Data.ByteString", "$windex").equals("INDEX"), "regression $windex worker");
    // RegionEscape (+/-): manifest union, dedup, descriptor gate, immutability.
    Map<String, Constructor> desc = new LinkedHashMap<>();
    for (String k : List.of("a", "b", "c")) desc.put(k, new Constructor(con(k), null, 0, 0, List.of(), null));
    Set<String> emitted = new LinkedHashSet<>(List.of("a", "b"));
    List<String> keys = RegionEscapeLowering.manifestConstructorKeys(desc, emitted, List.of(List.of("b", "c"), List.of("c", "missing")));
    ck(keys.equals(List.of("a", "b", "c")), "plus manifest union order");
    boolean frozen = false; try { keys.add("x"); } catch (UnsupportedOperationException e) { frozen = true; }
    ck(frozen && emitted.equals(Set.of("a", "b")), "minus manifest immutable, emitted untouched");
    Method ar = RegionEscapeLowering.class.getDeclaredMethod("argRepsFor", List.class); ar.setAccessible(true);
    List<?> r1 = (List<?>) ar.invoke(null, List.of(Rep.INT, Rep.WORD8, Rep.DOUBLE)); List<?> r2 = (List<?>) ar.invoke(null, List.of(Rep.INT, Rep.WORD8, Rep.DOUBLE));
    ck(r1.get(0) == r2.get(0) && r1.get(1) == r2.get(1) && r1.equals(r2), "plus scalar rep singletons shared");
    List<?> rv = (List<?>) ar.invoke(null, List.of(Rep.vec(2, "int")));
    ck(rv.equals(List.of(List.of(Rep.vec(2, "int")))) && rv.get(0) != r1.get(0), "minus vec rep never aliases");
    System.out.println(bad.isEmpty() ? "ALL OK" : "FAILURES " + bad);
    if (!bad.isEmpty()) System.exit(1);
  }
}
'''
class W281S3d(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (COMP / "ghcjvm/compiler/FoldShowLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281-s3d-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W281S3dCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        fs, bp, re_ = FS.read_text(), BP.read_text(), RE.read_text()
        self.assertIn("W281-s3d Scope Copy Elision", fs)
        self.assertIn("consIndex", bp); self.assertNotIn("new LinkedHashMap<>();\n    collectAlgScruts", bp)
        self.assertIn("W281-s3d Manifest Buffer Reuse", re_); self.assertIn("unmodifiableList", re_)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run([shutil.which("java") or "java", "-cp",
                            f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.W281S3dCheck"],
                           capture_output=True, text=True, timeout=300, cwd=str(ROOT))
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
