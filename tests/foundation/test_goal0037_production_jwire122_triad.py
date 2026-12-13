# SPDX-License-Identifier: Apache-2.0
"""Check forwarding metadata through the RTS linker with canonical v3 manifests."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
PROBE = """
import ghcjvm.rts.*;
import java.nio.charset.StandardCharsets;
import java.util.*;
public class JWire122Probe {
  public static void main(String[] a) throws Exception {
    var files = new HashMap<String, byte[]>();
    files.put("hs/main/Lib.link.json", a[0].getBytes(StandardCharsets.UTF_8));
    if (a.length == 2) files.put("hs/main/Main.link.json", a[1].getBytes(StandardCharsets.UTF_8));
    try {
      var linker = new Linker(files);
      if (a.length == 2) linker.link("Main", "entry", 1, List.of("int"), List.of("lifted"));
      System.out.println("accepted");
    } catch (Linker.Refused e) { System.out.println("link: " + e.getMessage()); }
      catch (Loader.Rejected e) { System.out.println("loader: " + e.getMessage()); }
      catch (Json.Refused e) { System.out.println("json: " + e.getMessage()); }
  }
}
"""


def ident(module, name):
    return dict(entity="binding", unit="main", module=module, name=name, ns="v")


def manifest(module, bindings, imports=()):
    doc = dict(format="ghc-jvm-link", version=3, rts_abi="ghc-jvm-rts-0.4-draft",
               module=module, unit="main", bindings=bindings, imports=imports,
               statics=[], constructors=[], static_defs=[])
    doc["class"] = "hs/main/" + module
    return json.dumps(doc, sort_keys=True, separators=(",", ":"))


ARGS = dict(arity=3, arg_reps=["lifted", "int"])
BASE = dict(id=ident("Lib", "f"), kind="function", refs=[], label=0, **ARGS)
MARKED = dict(BASE, forwarded=True)


class JWire122TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jdk = Path(os.environ["JAVA_HOME"]) / "bin" if os.getenv("JAVA_HOME") else None
        cls.java = str(jdk / "java") if jdk else shutil.which("java")
        javac = str(jdk / "javac") if jdk else shutil.which("javac")
        if not javac or not cls.java:
            raise unittest.SkipTest("JDK 25 required")
        tmp = tempfile.TemporaryDirectory(prefix="g37-jwire122-")
        cls.addClassCleanup(tmp.cleanup)
        cls.root = Path(tmp.name)
        probe = cls.root / "JWire122Probe.java"
        probe.write_text(PROBE)
        subprocess.run([javac, "-sourcepath", ROOT / "jvm/rts/src", "-d", cls.root, probe],
                       check=True, cwd=cls.root, timeout=300)

    def probe(self, rows, imported=None):
        args = [manifest("Lib", rows)]
        if imported is not None:
            entry = dict(id=ident("Main", "entry"), kind="function", label=0, arity=1,
                         arg_reps=["int"], result_reps=["lifted"], refs=[BASE["id"]])
            args.append(manifest("Main", [entry], [dict(id=BASE["id"], **ARGS, **imported)]))
        got = subprocess.run([self.java, "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
                              "-cp", self.root, "JWire122Probe", *args],
                             cwd=self.root, capture_output=True, text=True, timeout=60)
        self.assertEqual(got.returncode, 0, got.stderr)
        return got.stdout.strip()

    def test_regression_concrete_result_with_forwarding_marker(self):
        row = dict(MARKED, result_reps=["int"])
        self.assertRegex(self.probe([row]), "link: .*forwarded.*result_reps")
        self.assertRegex(self.probe([MARKED, row]), "link: .*forwarded.*result_reps")

    def test_positive_valid_marked_and_legacy_unmarked_ingest(self):
        legacy = dict(BASE, id=ident("Lib", "g"), arity=0, label=1, arg_reps=[])
        self.assertEqual(self.probe([MARKED, legacy]), "accepted")
        self.assertEqual(self.probe([dict(MARKED, arity=1, arg_reps=[])]), "accepted")

    def test_positive_real_import_validation_reaches_class_loader(self):
        # Deliberately omit the class. Only the specific post-planning lookup counts.
        concrete = dict(result_reps=["lifted"])
        for row, imp in [(MARKED, {}), (dict(BASE, **concrete), concrete)]:
            self.assertEqual(self.probe([row], imp), "loader: no class hs/main/Main")

    def test_negative_hostile_markers(self):
        for change in [dict(forwarded="true"), dict(forwarded=False), dict(kind="caf"),
                       dict(arity=0), dict(arity=1), dict(arg_reps="int"), dict(arg_reps=[1]),
                       dict(arg_reps=["bogus"]), dict(arg_reps=["void"]), dict(dead_end=True), dict(result_reps=[]),
                       dict(refusal="x"), dict(bytes="AA"), dict(label="0")]:
            with self.subTest(change=change):
                self.assertRegex(self.probe([dict(MARKED, **change)]), "link: .*forwarded")
        self.assertRegex(self.probe([{k: v for k, v in MARKED.items() if k != "label"}]),
                         "link: .*forwarded")
        self.assertRegex(self.probe([dict(MARKED, label=-1)]), "json: .*unexpected character '-'")

    def test_negative_concrete_and_forwarded_imports(self):
        self.assertRegex(self.probe([MARKED], dict(result_reps=["int"])),
                         "link: .*result representations")
        for flag in (True, False, "true"):
            self.assertRegex(self.probe([MARKED], dict(forwarded=flag)), "link: .*forwarded")
