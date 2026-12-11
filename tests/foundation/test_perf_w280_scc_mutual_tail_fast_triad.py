#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s2d: SCC mutual-tail fast path + CasLink linkage.
Pre-fix: Tarjan frames were Object[] with (String)/(List)/(int) casts+boxing per
edge, forwarder state always ldc-long (cp entry), CasLink re-queried types.
(+): mutual/chain/self SCCs, forwarder lconst_0/1 vs ldc>=2, condy/indy resolve.
(-): empty graph, missing/wrong-type/negative depSlots refuse BootstrapMethodError."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SCC = ROOT / "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java"
CAS = ROOT / "jvm/rts/src/ghcjvm/rts/CasLinkBootstrap.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA_C = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import java.lang.classfile.*; import java.lang.constant.*;
import java.util.*;
public final class W280SccCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static Ident id(String k) { return new Ident(k, "fn", "u", "M", "value", k, null, 0); }
  static SccSupermethodLowering.Member mem(String k, int st, int w, int r) {
    return new SccSupermethodLowering.Member(id(k),
      new Closure(null, null, List.of(), List.of(), null, List.of(), false), st, w, r); }
  static List<List<String>> sccs(String[][] pairs) {
    Map<String, Set<String>> e = new TreeMap<>();
    for (String[] p : pairs) e.computeIfAbsent(p[0], k -> new TreeSet<>()).addAll(List.of(p).subList(1, p.length));
    for (String[] p : pairs) e.putIfAbsent(p[0], Set.of());
    return SccSupermethodLowering.tarjan(e); }
  static Set<String> ops(byte[] bytes, String mname) {
    Set<String> out = new HashSet<>();
    for (var el : java.lang.classfile.ClassFile.of().parse(bytes))
      if (el instanceof java.lang.classfile.MethodModel mm && mm.methodName().stringValue().equals(mname))
        mm.code().ifPresent(cd -> cd.elementStream().forEach(i -> {
          if (i instanceof java.lang.classfile.Instruction ins) out.add(ins.opcode().name()); }));
    return out; }
  static byte[] forwarderBytes(SccSupermethodLowering.Plan p, int idx, int w, int r) {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W280Fake");
    var md = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
      ConstantDescs.CD_long, ConstantDescs.CD_Object);
    return ClassFile.of().build(cd, clb -> clb.withMethodBody("fwd" + idx, md,
      ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
      cb -> SccSupermethodLowering.emitForwarder(cb, cd, p, idx, w, r))); }
  public static void main(String[] z) throws Exception {
    ck(sccs(new String[][] {{"a","b"},{"b","a","c"},{"c","b"},{"d","d"}})
      .equals(List.of(List.of("a","b","c"), List.of("d"))), "mutual+self");
    ck(sccs(new String[][] {{"x","y"},{"y"}}).equals(List.of(List.of("x"), List.of("y"))), "chain");
    ck(sccs(new String[0][]).isEmpty(), "empty");
    Map<String, Set<String>> hm = new HashMap<>();
    hm.put("b", Set.of("a")); hm.put("a", Set.of("b"));
    ck(SccSupermethodLowering.tarjan(hm).equals(List.of(List.of("a","b"))), "hashmap-roots-sorted");
    var p3 = new SccSupermethodLowering.Plan("scc$0",
      List.of(mem("f",0,1,1), mem("g",1,1,0), mem("h",2,0,1)), 1, 1, 0, 0);
    ck(p3.indexOf("f") == 0 && p3.indexOf("g") == 1 && p3.indexOf("h") == 2 && p3.indexOf("zzz") == -1, "indexOf");
    ck(SccSupermethodLowering.supermethodMt(2,1) == SccSupermethodLowering.supermethodMt(2,1), "mt-cache-hit");
    ck(SccSupermethodLowering.supermethodMt(2,1) != SccSupermethodLowering.supermethodMt(1,1), "mt-shape-miss");
    ck(ops(forwarderBytes(p3,0,1,1), "fwd0").contains("LCONST_0"), "state0-lconst0");
    ck(!ops(forwarderBytes(p3,0,1,1), "fwd0").contains("LDC2_W"), "state0-no-ldc");
    ck(ops(forwarderBytes(p3,1,1,0), "fwd1").contains("LCONST_1"), "state1-lconst1");
    ck(ops(forwarderBytes(p3,2,0,1), "fwd2").contains("LDC2_W"), "state2-ldc2w");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
JAVA_R = r"""package ghcjvm.rts;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.invoke.*;
import java.util.*;
public final class W280CasCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  public static int direct(Fiber f, long w, Object r) { return 7; }
  static boolean refuses(Runnable r) { try { r.run(); return false; }
    catch (BootstrapMethodError e) { return true; } }
  public static void main(String[] z) throws Exception {
    Info info = Info.constructor("I", 0, new byte[0]);
    MethodHandle h = MethodHandles.lookup().findStatic(W280CasCheck.class, "direct",
      MethodType.methodType(int.class, Fiber.class, long.class, Object.class));
    var data = new CasClassData(Map.of(0, info), Map.of(1, "settled"),
      Map.of(3, h));
    byte[] hb = ClassFile.of().build(ClassDesc.of("ghcjvm.rts.W280Hidden"),
      clb -> clb.withMethodBody("<init>", MethodTypeDesc.of(ConstantDescs.CD_void),
        ClassFile.ACC_PUBLIC, cb -> { cb.aload(0);
          cb.invokespecial(ConstantDescs.CD_Object, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
          cb.return_(); }));
    var lk = MethodHandles.lookup().defineHiddenClassWithClassData(hb, data, false);
    ck(CasLinkBootstrap.condyInfo(lk, "i", Info.class, 0) == info, "condyInfo");
    ck(CasLinkBootstrap.condyInfo(lk, "i", Object.class, 0) == info, "condyInfo-Object");
    ck("settled".equals(CasLinkBootstrap.condyClosure(lk, "c", Object.class, 1)), "condyClosure-Object");
    ck("settled".equals(CasLinkBootstrap.condyClosure(lk, "c", String.class, 1)), "condyClosure-String");
    ck(((java.lang.invoke.ConstantCallSite) CasLinkBootstrap.indyDirect(lk, "d", h.type(), 3))
      .getTarget().equals(h), "indyDirect");
    ck(refuses(() -> CasLinkBootstrap.condyInfo(lk, "i", Info.class, -1)), "neg-info");
    ck(refuses(() -> CasLinkBootstrap.condyInfo(lk, "i", String.class, 0)), "wrong-info-type");
    ck(refuses(() -> CasLinkBootstrap.condyInfo(lk, "i", Info.class, 99)), "missing-info");
    ck(refuses(() -> CasLinkBootstrap.condyClosure(lk, "c", Object.class, -1)), "neg-closure");
    ck(refuses(() -> CasLinkBootstrap.condyClosure(lk, "c", Integer.class, 1)), "closure-type-mismatch");
    ck(refuses(() -> CasLinkBootstrap.condyClosure(lk, "c", Object.class, 99)), "missing-closure");
    ck(refuses(() -> CasLinkBootstrap.indyDirect(lk, "d", h.type(), -1)), "neg-indy");
    ck(refuses(() -> CasLinkBootstrap.indyDirect(lk, "d", h.type(), 99)), "missing-indy");
    var badRet = MethodType.methodType(long.class, Fiber.class, long.class, Object.class);
    ck(refuses(() -> CasLinkBootstrap.indyDirect(lk, "d", badRet, 3)), "indy-bad-return");
    var badLane = MethodType.methodType(int.class, Fiber.class, long.class);
    ck(refuses(() -> CasLinkBootstrap.indyDirect(lk, "d", badLane, 3)), "indy-type-mismatch");
    ck(CasLinkBootstrap.condyInfoForTest(data, Info.class, 0) == info, "forTest-ok");
    ck(refuses(() -> CasLinkBootstrap.condyInfoForTest(data, String.class, 0)), "forTest-wrong-type");
    ck(refuses(() -> CasLinkBootstrap.condyInfoForTest(data, Info.class, -2)), "forTest-neg");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
def _ensure(targets: list[str]) -> None:
    for t in targets:
        p = subprocess.run(["make", t], cwd=str(ROOT), capture_output=True, text=True, timeout=900,
                           env={**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"})
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
class W280Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        need = [("rts-build-fast", RTS / "ghcjvm/rts/CasLinkBootstrap.class", CAS),
                ("compiler-build-fast", COMP / "ghcjvm/compiler/SccSupermethodLowering.class", SCC)]
        for t, cls_file, src in need:
            if not cls_file.is_file() or cls_file.stat().st_mtime < src.stat().st_mtime:
                _ensure([t])
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-s2d-"); cls.addClassCleanup(cls.tmp.cleanup)
        c = Path(cls.tmp.name) / "W280SccCheck.java"; c.write_text(JAVA_C, encoding="utf-8")
        r = Path(cls.tmp.name) / "W280CasCheck.java"; r.write_text(JAVA_R, encoding="utf-8")
        cls.cp_c = cached_javac([c], classpath=[COMP, RTS]); cls.cp_r = cached_javac([r], classpath=[RTS])
    def test_regression_shape(self) -> None:
        scc, cas = SCC.read_text(), CAS.read_text()
        self.assertNotIn("Object[] frame", scc); self.assertNotIn("(String) frame[0]", scc)
        self.assertIn("lconst_0()", scc); self.assertIn("lconst_1()", scc)
        self.assertIn("type != Object.class && !type.isInstance(value)", cas)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        for cp, main in ((self.cp_c, "ghcjvm.compiler.W280SccCheck"), (self.cp_r, "ghcjvm.rts.W280CasCheck")):
            p = subprocess.run(["java", "-cp", f"{cp}{os.pathsep}{COMP}{os.pathsep}{RTS}", main],
                               capture_output=True, text=True, timeout=300)
            self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
