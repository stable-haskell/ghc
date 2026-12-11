#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287: use dup2/pop2 on category-2 tile bound in emitTileGuard.

Regression: word-bitops b9$pureRec failed HotSpot StackMapTable verification
('Stack size mismatch at bytecode offset 78') because PureWorkerLowering.emitTileGuard
used single-slot dup() on the category-2 long bound and merged a [fuel, long]
range-bail path with a [fuel] stride-bail path using pop(); pop().
Fix: emit dup2() for the long bound, split guardPopBoundBail (pop2) from
guardBail (pop), and parameterize all 6 cond/direction branches cleanly.
(+): LT/LE/GT/GE/NE tiled pureRec loops pass Bytecode/ClassFile/HotSpot verify
across dynamic ClassLoader.defineClass. (-): overflow bounds near
Long.MAX_VALUE/MIN_VALUE verify & bail cleanly; null Codegen doc fails closed."""
from __future__ import annotations

import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA_HOME = Path("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")
LEGS = ("reg-gt-tile-verify", "pos-all-conds-verify", "neg-overflow-bail", "neg-null-doc")

JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W287TileGuardCheck {
  static int fails;
  static void leg(String n, Runnable r) {
    try { r.run(); System.out.println("ok " + n); }
    catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); t.printStackTrace(System.out); }
  }
  static Ident id(String n) {
    return new Ident(ghcjvm.rts.Json.render(Map.of("entity","binding","module","hs/test/TileMod","name",n,"ns","v","unit","u")),
        "binding", "u", "hs/test/TileMod", "v", n, null, -1);
  }
  static Ident lid(String n) { return new Ident(n, "binding", null, null, "v", n, null, 0); }
  static Lit lit(long v) { return new Lit("number", "int", Long.toString(v), null, null, null, null, null); }
  static Binder ib(Ident i, boolean top) { return new Binder(i, List.of(Rep.INT), top); }
  static Doc tileDoc(String op, long lim, long step) {
    Ident f = id("fn"), n = lid("n"), s = lid("s"), cb = lid("cb");
    Op cmp = new Op("primop", op, null, null, null, null, null);
    Op add = new Op("primop", "+#", null, null, null, null, null);
    Expr nextN = new CaseE(new OpE(add, List.of(new VarArg(n), new LitArg(lit(step))), List.of(Rep.INT), null),
        ib(lid("n1"), false), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(add, List.of(new VarArg(s), new LitArg(lit(1L))), List.of(Rep.INT), null),
                ib(lid("s1"), false), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(), new App(f, List.of(new VarArg(lid("n1")), new VarArg(lid("s1"))))))))));
    Expr body = new CaseE(new OpE(cmp, List.of(new VarArg(n), new LitArg(lit(lim))), List.of(Rep.INT), null),
        ib(cb, false), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of())),
                new Alt("lit", null, lit(1L), List.of(), nextN)));
    Bind bf = new Bind(new Binder(f, List.of(Rep.LIFTED), true), new Closure("reentrant", "none", List.of(), List.of(ib(n, false), ib(s, false)), body, List.of(Rep.INT), false));
    Bind entry = new Bind(new Binder(id("entry"), List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), List.of(ib(lid("k"), false)),
            new App(f, List.of(new VarArg(lid("k")), new LitArg(lit(0L)))), List.of(Rep.INT), false));
    return new Doc("u", "hs/test/TileMod", List.of(), List.of(new BindGroup(true, List.of(bf)), new BindGroup(false, List.of(entry))), Map.of(), Map.of(), Map.of(), new Interface("a".repeat(64), Map.of()));
  }
  static void compileAndVerify(Doc doc) throws Exception {
    Admission adm = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> vs = new LinkedHashMap<>();
    for (Item it : doc.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) {
      var v = adm.admitBind(doc, b);
      if (v.refusal() != null) throw new AssertionError("refused: " + v.refusal());
      vs.put(v.id().key(), v);
    }
    long before = PureWorkerLowering.tiledLoopCount();
    Codegen cg = new Codegen(adm, doc, vs);
    byte[] clsBytes = cg.compile();
    ghcjvm.rts.Loader.check(cg.className, cg.className, clsBytes);
    Class<?> c = new ClassLoader(W287TileGuardCheck.class.getClassLoader()) {
      Class<?> def(String name, byte[] b) { return defineClass(name, b, 0, b.length); }
    }.def(cg.className.replace('/', '.'), clsBytes);
    boolean hasPureRec = Arrays.stream(c.getDeclaredMethods()).anyMatch(m -> m.getName().contains("pureRec"));
    if (!hasPureRec || PureWorkerLowering.tiledLoopCount() <= before)
      throw new AssertionError("expected tiled pureRec on " + cg.className + " methods=" + Arrays.toString(c.getDeclaredMethods()));
  }
  public static void main(String[] a) {
    leg("reg-gt-tile-verify", () -> { try { compileAndVerify(tileDoc(">#", 0L, -1L)); } catch (Exception e) { throw new RuntimeException(e); } });
    leg("pos-all-conds-verify", () -> {
      try {
        for (String op : List.of("<#", "<=#", ">#", ">=#", "/=#")) {
          compileAndVerify(tileDoc(op, op.startsWith(">") ? 0L : 2500L, op.startsWith(">") ? -1L : 1L));
        }
      } catch (Exception e) { throw new RuntimeException(e); }
    });
    leg("neg-overflow-bail", () -> {
      try {
        compileAndVerify(tileDoc(">#", Long.MAX_VALUE - 5L, -1L));
        compileAndVerify(tileDoc("<#", Long.MIN_VALUE + 5L, 1L));
      } catch (Exception e) { throw new RuntimeException(e); }
    });
    leg("neg-null-doc", () -> {
      boolean failed = false;
      try { new Codegen(null, null, Map.of()).compile(); } catch (Throwable expected) { failed = true; }
      if (!failed) throw new AssertionError("accepted null doc");
    });
    if (fails != 0) System.exit(1);
  }
}"""


class TestW287TileGuardDup2Triad(unittest.TestCase):
    def test_triad(self) -> None:
        self.assertEqual([], find_banned_git_log_s([Path(__file__)]))
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "W287TileGuardCheck.java"
            src.write_text(JAVA, encoding="utf-8")
            cp = cached_javac([src], classpath=[COMP, RTS])
            r = subprocess.run(
                [str(JAVA_HOME / "bin/java"), "-cp", f"{cp}:{COMP}:{RTS}", "ghcjvm.compiler.W287TileGuardCheck"],
                capture_output=True, text=True, check=False,
            )
            self.assertEqual(0, r.returncode, r.stdout + r.stderr)
            for leg in LEGS:
                self.assertIn(f"ok {leg}", r.stdout, r.stdout)


if __name__ == "__main__":
    unittest.main()
