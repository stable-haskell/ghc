#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 charge220: ABI member contract for constructor charging.

Regression (09615116a): production lowering emitted Info.chargeBytes:J but
productionRtsMembers omitted it; standalone --boot-archive also lacked the
boot index so [] in mkCons refused unknown. Via --make -c --boot-jar (installed).
Positive (+): refs covered by JvmRtsAbi.hs contract, triples exact, counters
exact (-48 cons with discriminating xs-vs-u forceTail via linkUnion, -32 T3). Negative (-): J->I mutation named
by contract check and refused at JVM run; absent binding Linker-refused.
"""
from __future__ import annotations
import json, os, re, shutil, struct, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, RTS, find_jdk_bin
ROOT = Path(__file__).resolve().parents[2]
HS = """module ChargeMod where
data T3 = T3 Int Int Int
{-# NOINLINE mkCons #-}
mkCons :: Int -> Int -> [Int]
mkCons x y = x : y : []
{-# NOINLINE forceTail #-}
forceTail :: [Int] -> [Int]
forceTail xs@(_ : ts) = case ts of { [] -> xs; u@(_ : _) -> u }
{-# NOINLINE mkT3 #-}
mkT3 :: Int -> Int -> Int -> T3
mkT3 x y z = T3 x y z
"""
PROBE_JAVA = """
package ghcjvm.rts;
import java.util.List;
public class Charge220Probe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber run(Info info, Object... refs) {
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 3), "reserve");
    for (int i = 0; i < refs.length; i++) f.r[i] = refs[i];
    f.pushInfo(Stop.frame(0, 1)); f.next = info;
    ck(Dispatcher.run(f) == Abi.DONE, "DONE fault=" + f.faultMessage()); return f; }
  public static void main(String[] a) throws Exception {
    try (var jars = Main.LazyJar.scan(a[1], "boot.jar")) {
      Linker linker = new Linker(jars);
      switch (a[0]) {
        case "mkCons" -> { Info[] both = linker.linkUnion("ChargeMod", "mkCons", 2, List.of("lifted", "lifted"), List.of("lifted"), "ChargeMod", "forceTail", 1, List.of("lifted"), List.of("lifted")); Info i = both[0], ft = both[1];
          Object x = new Object(), y = new Object(); Fiber f = run(i, x, y); Con c = (Con) f.r[0];
          ck(c.ref(0) == x, "cons head identity"); Fiber f2 = run(ft, c); Object tail = Thunk.unwrapIfCon(f2.r[0]);
          ck(f.allocCounter.get() + f2.allocCounter.get() == -48, "forced cons charge 48, got " + f.allocCounter.get() + "+" + f2.allocCounter.get());
          Fiber f3 = run(ft, tail); ck(Thunk.unwrapIfCon(f3.r[0]) == tail && f3.allocCounter.get() == 0, "empty-tail branch returns original list, no new cons");
          ck(tail instanceof Con && ((Con) tail).ref(0) == y && Thunk.unwrapIfCon(c.ref(1)) == tail, "forced tail identity"); }
        case "mkT3" -> { Info i = linker.link("ChargeMod", "mkT3", 3, List.of("lifted", "lifted", "lifted"), List.of("lifted"));
          Object x = new Object(), y = new Object(), z = new Object(); Fiber f = run(i, x, y, z); Con c = (Con) f.r[0];
          ck(f.allocCounter.get() == -32, "T3 charge 32, got " + f.allocCounter.get()); ck(c.ref(0) == x && c.ref(1) == y && c.ref(2) == z, "T3 identity"); }
        case "absent" -> { try { linker.link("ChargeMod", "absentBinding", 0, List.of(), List.of("lifted")); throw new AssertionError("absent binding linked"); }
          catch (Linker.Refused r) { ck("no exported binding ChargeMod.absentBinding".equals(r.getMessage()), "absent refusal: " + r.getMessage()); } }
        default -> throw new AssertionError("INFO-MISSING " + a[0]);
      }
      System.out.println("CHARGE220-OK " + a[0]);
    }
  }
}
"""
CHARGE_TRIPLES = {("ghcjvm/rts/Info", "chargeBytes", "J"), ("ghcjvm/rts/Con", "info", "Lghcjvm/rts/Info;"),
  ("ghcjvm/rts/AllocationCharge", "chargeAfterSuccess", "(Lghcjvm/rts/Fiber;J)V")}
def abi_contract():
    src = (ROOT / "native-hs/mstg/JvmRtsAbi.hs").read_text(encoding="utf-8")
    owners = {o for _, o in re.findall(r'\("([\w-]+)",\s*"(ghcjvm/[^"]+)"\)', src)}
    members = set(re.findall(r'\("([^"]+)",\s*"([^"]+)",\s*"([^"]+)"\)', src))
    return owners, members
def member_refs(data):
    """Constant-pool (owner,name,desc) field/method refs plus Utf8 payload offsets."""
    count = struct.unpack_from(">H", data, 8)[0]; pos, i = 10, 1
    utf8, classes, nametypes, refs, offsets = {}, {}, {}, [], {}
    while i < count:
        tag = data[pos]; pos += 1
        if tag == 1:
            n = struct.unpack_from(">H", data, pos)[0]; offsets[i] = pos + 2
            utf8[i] = data[pos + 2:pos + 2 + n].decode("utf-8", "replace"); pos += 2 + n
        elif tag in (7, 8, 16, 19, 20):
            if tag == 7: classes[i] = struct.unpack_from(">H", data, pos)[0]
            pos += 2
        elif tag in (9, 10, 11, 12, 17, 18):
            a, b = struct.unpack_from(">HH", data, pos); pos += 4
            if tag == 12: nametypes[i] = (a, b)
            else: refs.append((a, b))
        elif tag == 15: pos += 3
        elif tag in (3, 4): pos += 4
        elif tag in (5, 6): pos += 8; i += 1
        else: raise AssertionError(f"bad CP tag {tag}")
        i += 1
    out, desc_idx = set(), {}
    for cls, nat in refs:
        if cls in classes and nat in nametypes:
            triple = (utf8[classes[cls]], utf8[nametypes[nat][0]], utf8[nametypes[nat][1]]); out.add(triple); desc_idx[triple] = nametypes[nat][1]
    return out, utf8, offsets, desc_idx
class Charge220TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-charge220-", dir=Path.cwd()); cls.addClassCleanup(tmp.cleanup)  # under CWD per charge218 log
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "ChargeMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "Charge220Probe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "Charge220Probe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--make", "-c", "--boot-jar", str(BOOT), "-o", "charges.jar", "ChargeMod.hs"], cwd=cls.cwd, timeout=300, capture_output=True, env=cls.env)
        self = cls(); self.assertEqual(res.returncode, 0, res.stderr[:2000]); self.assertFalse((cls.cwd / "hits").exists(), "external tool invoked")
    def java_raw(self, case, jar="charges.jar"):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", f"rts.jar:.:boot.jar:{jar}", "ghcjvm.rts.Charge220Probe", case, jar]
        if sys.platform == "darwin":  # cwd under ROOT may sit under /Users: carve its reads back after the deny
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))' f'(allow file-read* (subpath "{self.cwd}"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, case):
        res = self.java_raw(case); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def class_bytes(self, jar="charges.jar", name="hs/main/ChargeMod.class"):
        with zipfile.ZipFile(self.cwd / jar) as z: return z.read(name)
    def test_regression_abi_contract_covers_emitted_charge_refs(self):
        owners, members = abi_contract(); self.assertTrue(CHARGE_TRIPLES <= members, f"contract lacks {CHARGE_TRIPLES - members}")
        man = json.loads(self.class_bytes("charges.jar", "hs/main/ChargeMod.link.json")); ids = {(r["id"]["module"], r["id"]["name"]) for sec in ("imports", "constructors", "statics") for r in man.get(sec, [])}
        self.assertTrue({("GHC.Internal.Types", ":"), ("GHC.Internal.Types", "[]")} <= ids, f"boot constructors not in link descriptor: {sorted(ids)}")
        refs, _, _, _ = member_refs(self.class_bytes())
        self.assertTrue(CHARGE_TRIPLES <= refs, f"emitted class lacks {CHARGE_TRIPLES - refs}")
        defects = sorted(r for r in refs if r[0] in owners and r not in members and not r[1].startswith("invokeDirect"))
        self.assertEqual(defects, [], "canonical-owner refs outside productionRtsMembers")
    def test_positive_exact_charges(self):
        for case in ("mkCons", "mkT3"):
            with self.subTest(case=case): self.assertEqual(self.java(case).strip(), f"CHARGE220-OK {case}")
    def test_negative_mutated_descriptor_and_absent_binding(self):
        data = bytearray(self.class_bytes()); refs, utf8, offsets, desc_idx = member_refs(bytes(data))
        owners, members = abi_contract(); target = ("ghcjvm/rts/Info", "chargeBytes", "J"); self.assertIn(target, refs)
        data[offsets[desc_idx[target]]] = ord("I")  # in-place J->I on that descriptor Utf8 only
        refs2, _, _, _ = member_refs(bytes(data))
        self.assertIn(("ghcjvm/rts/Info", "chargeBytes", "I"), [r for r in refs2 if r[0] in owners and r not in members])
        with zipfile.ZipFile(self.cwd / "charges.jar") as zin, zipfile.ZipFile(self.cwd / "bad.jar", "w") as zout:
            for item in zin.infolist(): zout.writestr(item.filename, bytes(data) if item.filename.endswith("ChargeMod.class") else zin.read(item.filename))
        res = self.java_raw("mkCons", "bad.jar")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"CHARGE220-OK", res.stdout)
        self.assertEqual(self.java("absent").strip(), "CHARGE220-OK absent")
if __name__ == "__main__": unittest.main()
