#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 java125 triad: GhcForwarders evidence, eager and on the lazy
wired replay (LazyJar + linkRootFast). Regression: replay accepted a
pre-epoch v2 pair, malformed v3 rows and missing/wrong proof. Positive
(+): exact payload, legacy unmarked, epoch-current replay (fast=true).
Negative (-): swapped/corrupt/duplicate/missing/stray proof, stale epoch,
v2 manifest, bad ABI, malformed forwarded rows refuse on both paths."""
from __future__ import annotations
import hashlib, json, os, shutil, subprocess, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = """
import ghcjvm.rts.*; import java.nio.charset.StandardCharsets; import java.nio.file.*; import java.util.*;
public class Java125Probe {
  public static void main(String[] a) throws Exception {
    var files = new HashMap<String, byte[]>();
    files.put("hs/main/Lib.link.json", a[0].getBytes(StandardCharsets.UTF_8));
    files.put("hs/main/Lib.class", Files.readAllBytes(Path.of(a[1])));
    try { new Linker(files).link("Lib", "g", 0, List.of(), List.of("lifted")); System.out.println("accepted"); }
    catch (Linker.Refused e) { System.out.println("link: " + e.getMessage()); }
    catch (Loader.Rejected e) { System.out.println("loader: " + e.getMessage()); }
    catch (Json.Refused e) { System.out.println("json: " + e.getMessage()); }
  }
}
"""
LAZY = """
package ghcjvm.rts;
import java.nio.file.*; import java.util.*;
public class Lazy125Probe {
  static Map<String, Object> root() { var m = new LinkedHashMap<String, Object>(); m.put("entity", "binding"); m.put("unit", "main"); m.put("module", "Lib"); m.put("name", "r"); m.put("ns", "v"); return m; }
  public static void main(String[] a) throws Exception {
    try {
      if (a[0].equals("emit")) { var f = new HashMap<String, byte[]>(); f.put("hs/main/Lib.link.json", Files.readAllBytes(Path.of(a[1]))); f.put("hs/main/Lib.class", Files.readAllBytes(Path.of(a[2]))); var l = new Linker(f); l.linkRoot(root(), "Lib", 1, List.of(), List.of("lifted")); Files.write(Path.of(a[3]), l.emitWiredImage()); System.out.println("emitted");
      } else { try (var lazy = Main.LazyJar.scan(a[1])) { var l = new Linker(lazy); l.linkRoot(root(), "Lib", 1, List.of(), List.of("lifted")); System.out.println("accepted fast=" + l.fastPathEngagedForTest()); } }
    } catch (Linker.Refused e) { System.out.println("link: " + e.getMessage()); }
      catch (Loader.Rejected e) { System.out.println("loader: " + e.getMessage()); }
      catch (Json.Refused e) { System.out.println("json: " + e.getMessage()); }
  }
}
"""
FIXTURE = """
package hs.main;
public class Lib extends ghcjvm.rts.Code {
  public Lib(ghcjvm.rts.Info[] a, Object[] b, ghcjvm.rts.Info[] c) { super(); }
  public int run(int label, ghcjvm.rts.Fiber f) { return 0; }
  public ghcjvm.rts.Info info(int label) {
    int formal = label == 0 ? 3 : label == 2 ? 1 : 0; return ghcjvm.rts.Info.blockWithFormal(this, label, 1, "g", 0, 0, formal, 0, 0);
  }
}
"""
def ident(name): return dict(entity="binding", unit="main", module="Lib", name=name, ns="v")
def manifest(rows, version=3, abi="ghc-jvm-rts-0.4-draft"):
    doc = dict(format="ghc-jvm-link", version=version, rts_abi=abi, module="Lib", unit="main",
               bindings=rows, imports=[], statics=[], constructors=[], static_defs=[])
    doc["class"] = "hs/main/Lib"; return json.dumps(doc, sort_keys=True, separators=(",", ":"))
def _members(b, p):
    n = int.from_bytes(b[p:p+2], "big"); p += 2
    for _ in range(n):
        p += 6; c = int.from_bytes(b[p:p+2], "big"); p += 2
        for _ in range(c): p += 6 + int.from_bytes(b[p+2:p+6], "big")
    return p
def add_forwarders(data, payloads):
    count = int.from_bytes(data[8:10], "big"); p = 10; i = 1
    while i < count:
        t = data[p]; p += 1
        if t in (5, 6): p += 8; i += 1
        elif t == 1: p += 2 + int.from_bytes(data[p:p+2], "big")
        elif t == 15: p += 3
        elif t in (3, 4, 9, 10, 11, 12, 17, 18): p += 4
        elif t in (7, 8, 16, 19, 20): p += 2
        else: raise AssertionError("cp tag %d" % t)
        i += 1
    name = b"GhcForwarders"; entry = b"\x01" + len(name).to_bytes(2, "big") + name
    out = bytearray(data[:8] + (count + 1).to_bytes(2, "big") + data[10:p] + entry + data[p:])
    q = p + len(entry) + 8 + 2 * int.from_bytes(out[p+len(entry)+6:p+len(entry)+8], "big")
    q = _members(out, _members(out, q))
    attrs = b"".join(count.to_bytes(2, "big") + len(x).to_bytes(4, "big") + x for x in payloads)
    acount = int.from_bytes(out[q:q+2], "big"); out[q:q+2] = (acount + len(payloads)).to_bytes(2, "big")
    return bytes(out[:q+2] + attrs + out[q+2:])
F = dict(id=ident("f"), kind="function", refs=[], label=0, arity=3, arg_reps=["lifted", "int"])
FM = dict(F, forwarded=True); H = dict(id=ident("h"), kind="function", refs=[], label=2, arity=1, arg_reps=["int"])
HM = dict(H, forwarded=True); G = dict(id=ident("g"), kind="function", refs=[], label=1, arity=0, arg_reps=[], result_reps=["lifted"])
R = dict(id=ident("r"), kind="function", refs=[F["id"]], label=2, arity=1, arg_reps=[], result_reps=["lifted"])
def sha(x): return hashlib.sha256(x if isinstance(x, bytes) else x.encode()).digest()
def digest(rows, **kw): return sha(manifest(rows, **kw))
def swap(data, old, new):
    i = data.index(old); return data[:i] + new + data[i+len(old):]
def reswap(wired, ot, oc, nt, nc): return swap(swap(wired, sha(ot), sha(nt)), sha(oc), sha(nc))
class Java125TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jdk = Path(os.environ["JAVA_HOME"]) / "bin" if os.getenv("JAVA_HOME") else None
        cls.java = str(jdk / "java") if jdk else shutil.which("java"); javac = str(jdk / "javac") if jdk else shutil.which("javac")
        if not javac or not cls.java: raise unittest.SkipTest("JDK 25 required")
        tmp = tempfile.TemporaryDirectory(prefix="g37-java125-"); cls.addClassCleanup(tmp.cleanup); cls.root = Path(tmp.name)
        for name, text in (("Java125Probe.java", PROBE), ("Lazy125Probe.java", LAZY)):
            (cls.root / name).write_text(text)
        subprocess.run([javac, "-sourcepath", str(ROOT / "jvm/rts/src"), "-d", str(cls.root), str(cls.root / "Java125Probe.java"), str(cls.root / "Lazy125Probe.java")], check=True, cwd=cls.root, timeout=300)
        src = cls.root / "hs/main"; src.mkdir(parents=True); (src / "Lib.java").write_text(FIXTURE)
        subprocess.run([javac, "-cp", str(cls.root), "-d", str(cls.root), str(src / "Lib.java")], check=True, cwd=cls.root, timeout=120)
        cls.plain = (cls.root / "hs/main/Lib.class").read_bytes()
        cls.rows = [FM, G, R]; cls.m3 = manifest(cls.rows); cls.c3 = add_forwarders(cls.plain, [sha(cls.m3)])
        mp, cp, wp = cls.root / "emit.json", cls.root / "emit.class", cls.root / "emit.wired"
        mp.write_text(cls.m3); cp.write_bytes(cls.c3)
        got = subprocess.run([cls.java, "-cp", str(cls.root), "ghcjvm.rts.Lazy125Probe", "emit", str(mp), str(cp), str(wp)], cwd=cls.root, capture_output=True, text=True, timeout=60)
        if got.stdout.strip() != "emitted": raise AssertionError(got.stdout + got.stderr)
        cls.wired = wp.read_bytes()
    def probe(self, rows, payloads=None, version=3):
        f = self.root / "case.class"; f.write_bytes(self.plain if payloads is None else add_forwarders(self.plain, payloads))
        got = subprocess.run([self.java, "-Xverify:all", "-Xmx256m", "-cp", str(self.root), "Java125Probe", manifest(rows, version=version), str(f)], cwd=self.root, capture_output=True, text=True, timeout=60)
        self.assertEqual(got.returncode, 0, got.stderr); return got.stdout.strip()
    def lazy(self, text, cls, wired):
        jar = self.root / "case.jar"
        with zipfile.ZipFile(jar, "w", zipfile.ZIP_DEFLATED) as z:
            z.writestr("hs/main/Lib.link.json", text); z.writestr("hs/main/Lib.class", cls); z.writestr("META-INF/ghcjvm/wired-image.bin", wired)
        got = subprocess.run([self.java, "-Xverify:all", "-Xmx256m", "-cp", str(self.root), "ghcjvm.rts.Lazy125Probe", "lazy", str(jar)], cwd=self.root, capture_output=True, text=True, timeout=60)
        self.assertEqual(got.returncode, 0, got.stderr); return got.stdout.strip()
    def test_positive_correct_class_real_path(self): self.assertEqual(self.probe([FM, G, HM], [digest([FM, G, HM])]), "accepted")
    def test_positive_legacy_unmarked_no_attribute(self): self.assertEqual(self.probe([dict(F, result_reps=["lifted"]), G]), "accepted")
    def test_regression_swapped_marker_order_refused(self):
        self.assertRegex(self.probe([FM, G, HM], [digest([HM, G, FM])]), r"link: .*GhcForwarders payload mismatch")
    def test_regression_dependency_ref_replaced(self):
        self.assertRegex(self.probe([dict(FM, refs=[H["id"]]), G, HM], [digest([FM, G, HM])]), r"link: .*GhcForwarders payload mismatch")
    def test_negative_corrupt_payload_refused(self):
        self.assertRegex(self.probe([FM, G], [b"not-json{"]), r"link: .*GhcForwarders payload mismatch")
        self.assertRegex(self.probe([FM, G], [digest([dict(FM, label=9), G])]), r"link: .*GhcForwarders payload mismatch")
    def test_negative_missing_duplicate_and_stray_refused(self):
        self.assertRegex(self.probe([FM, G]), r"link: .*missing GhcForwarders")
        self.assertRegex(self.probe([dict(FM, id=dict(FM["id"], module="Foreign")), G]), r"link: .*missing GhcForwarders")
        good = digest([FM, G])
        self.assertRegex(self.probe([FM, G], [good, good]), r"link: .*duplicate GhcForwarders")
        self.assertRegex(self.probe([dict(F, result_reps=["lifted"]), G], [good]), r"link: .*carries GhcForwarders but")
    def test_lazy_positive_replay_engaged(self): self.assertEqual(self.lazy(self.m3, self.c3, self.wired), "accepted fast=true")
    def test_regression_lazy_pre_epoch_v2_refused(self):
        m2 = manifest(self.rows, version=2); c2 = add_forwarders(self.plain, [sha(m2)])
        stale = reswap(self.wired, self.m3, self.c3, m2, c2); stale = stale[:8] + (4).to_bytes(2, "big") + stale[14:]; self.assertIn(sha(m2), stale); self.assertIn(sha(c2), stale)  # genuine v4: matching v2 digests, no epoch (pre-fix accepted)
        self.assertRegex(self.lazy(m2, c2, stale), r"link: .*stale replay epoch")
        self.assertRegex(self.lazy(m2, c2, reswap(self.wired, self.m3, self.c3, m2, c2)), r"link: .*not a version 3 link manifest")
    def test_negative_lazy_malformed_v3_refused(self):
        bad = manifest(self.rows, abi="ghc-jvm-rts-0.0"); cb = add_forwarders(self.plain, [sha(bad)])
        self.assertRegex(self.lazy(bad, cb, reswap(self.wired, self.m3, self.c3, bad, cb)), r"link: .*built for RTS ABI")
        mb = manifest([dict(FM, result_reps=["lifted"]), G, R]); cbb = add_forwarders(self.plain, [sha(mb)])
        self.assertRegex(self.lazy(mb, cbb, reswap(self.wired, self.m3, self.c3, mb, cbb)), r'link: .*forwarded.*forbids "result_reps"')
    def test_negative_lazy_invalid_forwarding_proof_refused(self):
        self.assertRegex(self.lazy(self.m3, self.plain, swap(self.wired, sha(self.c3), sha(self.plain))), r"link: .*missing GhcForwarders")
        wrong = add_forwarders(self.plain, [b"x" * 32])
        self.assertRegex(self.lazy(self.m3, wrong, swap(self.wired, sha(self.c3), sha(wrong))), r"link: .*GhcForwarders payload mismatch")
if __name__ == "__main__":
    unittest.main()
