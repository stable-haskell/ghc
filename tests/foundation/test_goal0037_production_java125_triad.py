#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 java125 triad: checked GhcForwarders evidence in Linker.
Regression: marked binding linked with swapped/wrong/missing payload.
Positive (+): real module class with exact canonical payload links;
legacy unmarked without attribute links as before. Negative (-):
swapped, corrupt, duplicate, missing, stray attribute refuse."""
from __future__ import annotations
import hashlib, json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PROBE = """
import ghcjvm.rts.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
public class Java125Probe {
  public static void main(String[] a) throws Exception {
    var files = new HashMap<String, byte[]>();
    files.put("hs/main/Lib.link.json", a[0].getBytes(StandardCharsets.UTF_8));
    files.put("hs/main/Lib.class", Files.readAllBytes(Path.of(a[1])));
    try {
      new Linker(files).link("Lib", "g", 0, List.of(), List.of("lifted"));
      System.out.println("accepted");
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
    return ghcjvm.rts.Info.blockWithFormal(this, label, 1 /* Abi.FUNCTION */, "g", 0, 0, 0, 0, 0);
  }
}
"""
def ident(name):
    return dict(entity="binding", unit="main", module="Lib", name=name, ns="v")
def manifest(rows):
    doc = dict(format="ghc-jvm-link", version=2, rts_abi="ghc-jvm-rts-0.4-draft",
               module="Lib", unit="main", bindings=rows, imports=[], statics=[],
               constructors=[], static_defs=[])
    doc["class"] = "hs/main/Lib"
    return json.dumps(doc, sort_keys=True, separators=(",", ":"))
def _members(b, p):
    n = int.from_bytes(b[p:p+2], "big"); p += 2
    for _ in range(n):
        p += 6; c = int.from_bytes(b[p:p+2], "big"); p += 2
        for _ in range(c):
            p += 6 + int.from_bytes(b[p+2:p+6], "big")
    return p
def add_forwarders(data, payloads):
    """Append GhcForwarders class-level attribute(s) to class bytes."""
    count = int.from_bytes(data[8:10], "big"); p = 10; i = 1
    while i < count:
        t = data[p]; p += 1
        if t == 5 or t == 6: p += 8; i += 1
        elif t == 1: p += 2 + int.from_bytes(data[p:p+2], "big")
        elif t == 15: p += 3
        elif t in (3, 4, 9, 10, 11, 12, 17, 18): p += 4
        elif t in (7, 8, 16, 19, 20): p += 2
        else: raise AssertionError("cp tag %d" % t)
        i += 1
    name = b"GhcForwarders"
    entry = b"\x01" + len(name).to_bytes(2, "big") + name
    out = bytearray(data[:8] + (count + 1).to_bytes(2, "big") + data[10:p] + entry + data[p:])
    q = p + len(entry) + 8 + 2 * int.from_bytes(out[p+len(entry)+6:p+len(entry)+8], "big")
    q = _members(out, _members(out, q))
    attrs = b"".join(count.to_bytes(2, "big") + len(x).to_bytes(4, "big") + x for x in payloads)
    acount = int.from_bytes(out[q:q+2], "big")
    out[q:q+2] = (acount + len(payloads)).to_bytes(2, "big")
    return bytes(out[:q+2] + attrs + out[q+2:])
F = dict(id=ident("f"), kind="function", refs=[], label=0, arity=3, arg_reps=["lifted", "int"])
FM = dict(F, forwarded=True)
H = dict(id=ident("h"), kind="function", refs=[], label=2, arity=1, arg_reps=["int"])
HM = dict(H, forwarded=True)
G = dict(id=ident("g"), kind="function", refs=[], label=1, arity=0, arg_reps=[], result_reps=["lifted"])
def digest(*rows):
    return hashlib.sha256(manifest(rows).encode()).digest()
class Java125TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jdk = Path(os.environ["JAVA_HOME"]) / "bin" if os.getenv("JAVA_HOME") else None
        cls.java = str(jdk / "java") if jdk else shutil.which("java")
        javac = str(jdk / "javac") if jdk else shutil.which("javac")
        if not javac or not cls.java:
            raise unittest.SkipTest("JDK 25 required")
        tmp = tempfile.TemporaryDirectory(prefix="g37-java125-")
        cls.addClassCleanup(tmp.cleanup)
        cls.root = Path(tmp.name)
        probe = cls.root / "Java125Probe.java"
        probe.write_text(PROBE)
        subprocess.run([javac, "-sourcepath", str(ROOT / "jvm/rts/src"), "-d", str(cls.root), str(probe)],
                       check=True, cwd=cls.root, timeout=300)
        src = cls.root / "hs/main"; src.mkdir(parents=True)
        (src / "Lib.java").write_text(FIXTURE)
        subprocess.run([javac, "-cp", str(cls.root), "-d", str(cls.root), str(src / "Lib.java")],
                       check=True, cwd=cls.root, timeout=120)
        cls.plain = (cls.root / "hs/main/Lib.class").read_bytes()

    def probe(self, rows, payloads=None):
        clsfile = self.root / "case.class"
        data = self.plain if payloads is None else add_forwarders(self.plain, payloads)
        clsfile.write_bytes(data)
        got = subprocess.run([self.java, "-Xverify:all", "-Xmx256m", "-cp", str(self.root),
                              "Java125Probe", manifest(rows), str(clsfile)],
                             cwd=self.root, capture_output=True, text=True, timeout=60)
        self.assertEqual(got.returncode, 0, got.stderr)
        return got.stdout.strip()

    def test_positive_correct_class_real_path(self):
        self.assertEqual(self.probe([FM, G, HM], [digest(FM, G, HM)]), "accepted")

    def test_positive_legacy_unmarked_no_attribute(self):
        legacy_f = dict(F, result_reps=["lifted"])
        self.assertEqual(self.probe([legacy_f, G]), "accepted")

    def test_regression_swapped_marker_order_refused(self):
        swapped = digest(HM, G, FM)
        self.assertRegex(self.probe([FM, G, HM], [swapped]),
                         r"link: .*GhcForwarders payload mismatch")

    def test_regression_dependency_ref_replaced(self):
        self.assertRegex(self.probe([dict(FM, refs=[H["id"]]), G, HM], [digest(FM, G, HM)]),
                         r"link: .*GhcForwarders payload mismatch")
    def test_negative_corrupt_payload_refused(self):
        self.assertRegex(self.probe([FM, G], [b"not-json{"]),
                         r"link: .*GhcForwarders payload mismatch")
        wrong = digest(dict(FM, label=9), G)
        self.assertRegex(self.probe([FM, G], [wrong]),
                         r"link: .*GhcForwarders payload mismatch")

    def test_negative_missing_duplicate_and_stray_refused(self):
        self.assertRegex(self.probe([FM, G]), r"link: .*missing GhcForwarders")
        copy = dict(FM, id=dict(FM["id"], module="Foreign"))
        self.assertRegex(self.probe([copy, G]), r"link: .*missing GhcForwarders")
        good = digest(FM, G)
        self.assertRegex(self.probe([FM, G], [good, good]),
                         r"link: .*duplicate GhcForwarders")
        legacy_f = dict(F, result_reps=["lifted"])
        self.assertRegex(self.probe([legacy_f, G], [good]),
                         r"link: .*carries GhcForwarders but")

if __name__ == "__main__":
    unittest.main()
