# SPDX-License-Identifier: Apache-2.0
"""ghc-jvm-link v2->v3: Java test builders emit v3; stale v2 still refused."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
ABI = "ghc-jvm-rts-0.4-draft"
PROBE = """
import ghcjvm.rts.*;
import java.nio.charset.StandardCharsets;
import java.util.*;
public class JTests239Probe {
  public static void main(String[] a) throws Exception {
    var files = new HashMap<String, byte[]>();
    files.put("hs/main/A.link.json", a[0].getBytes(StandardCharsets.UTF_8));
    // Linker(Map) declares only Refused/Json.Refused, so a Loader.Rejected
    // catch around it alone is a javac error (JDK 25). materializeAuxiliary
    // and Loader.check declare Rejected; only then is the catch reachable.
    try { new Linker(files).materializeAuxiliary();
      if (a.length > 1) Loader.check("hs/main/A", "hs/main", a[1].getBytes(StandardCharsets.UTF_8));
      System.out.println("accepted"); }
    catch (Linker.Refused e) { System.out.println("link: " + e.getMessage()); }
    catch (Loader.Rejected e) { System.out.println("loader: " + e.getMessage()); }
    catch (Json.Refused e) { System.out.println("json: " + e.getMessage()); }
  }
}
"""


def manifest(version=3, fmt="ghc-jvm-link", abi=ABI, constructors=()):
    return json.dumps(dict(format=fmt, version=version, rts_abi=abi, unit="main",
                           module="A", **{"class": "hs/main/A"}, bindings=[], imports=[],
                           statics=[], constructors=list(constructors), static_defs=[]),
                      sort_keys=True, separators=(",", ":"))


class SourceScanTest(unittest.TestCase):
    def test_regression_no_v2_valid_builders_remain(self):
        stale = []
        for p in (ROOT / "jvm/rts/test").rglob("*.java"):
            t = p.read_text()
            for pat in ('Map.entry("version", 2)', 'manifest.put("version", 2)',
                        '\\"version\\":2', "not a version 2 link manifest"):
                if pat in t:
                    stale.append(f"{p.relative_to(ROOT)}:{pat}")
        self.assertEqual(stale, [])

    def test_positive_v3_builders_and_proof_assertion(self):
        texts = {p: p.read_text() for p in (ROOT / "jvm/rts/test").rglob("*.java")}
        joined = "\n".join(texts.values())
        self.assertIn('Map.entry("version", 3)', joined)
        self.assertIn('manifest.put("version", 3)', joined)
        self.assertIn('\\"version\\":3', joined)
        self.assertIn('Integer.valueOf(3).equals(link.get("version"))', joined)

    def test_negative_stale_v1_case_kept(self):
        self_check = (ROOT / "jvm/rts/test/ghcjvm/rts/SelfCheck.java").read_text()
        self.assertIn('Map.entry("version", 1)', self_check)
        self.assertIn('"not a version 3 link manifest"', self_check)
        self.assertIn('"R-9 LR-2: version 1 manifest refused"', self_check)


class ProbeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jdk = Path(os.environ["JAVA_HOME"]) / "bin" if os.getenv("JAVA_HOME") else None
        cls.java = str(jdk / "java") if jdk else shutil.which("java")
        javac = str(jdk / "javac") if jdk else shutil.which("javac")
        if not javac or not cls.java:
            raise unittest.SkipTest("JDK 25 required")
        tmp = tempfile.TemporaryDirectory(prefix="g37-jtests239-")
        cls.addClassCleanup(tmp.cleanup)
        cls.root = Path(tmp.name)
        probe = cls.root / "JTests239Probe.java"
        probe.write_text(PROBE)
        subprocess.run([javac, "-sourcepath", ROOT / "jvm/rts/src", "-d", cls.root, probe],
                       check=True, cwd=cls.root, timeout=300)

    def probe(self, raw, extra=None):
        argv = [self.java, "-Xverify:all", "-Xmx256m",
                "-XX:ActiveProcessorCount=2", "-cp", self.root,
                "JTests239Probe", raw] + ([extra] if extra is not None else [])
        got = subprocess.run(argv,
                             cwd=self.root, capture_output=True, text=True, timeout=60)
        self.assertEqual(got.returncode, 0, got.stderr)
        return got.stdout.strip()

    def test_regression_v3_builder_accepted_stale_v2_refused(self):
        self.assertEqual(self.probe(manifest(3)), "accepted")
        self.assertRegex(self.probe(manifest(2)), r"link: .*not a version 3 link manifest")

    # Regression (hs240): setUpClass javac failed with "exception Rejected
    # is never thrown" because the ctor-only try declared no Rejected.
    # + valid v3 (no class bytes) accepted; - garbage class bytes refused
    # by Loader alone, while a stale manifest still refuses as link first.
    def test_regression_loader_distinguished(self):
        self.assertEqual(self.probe(manifest(3)), "accepted")
        self.assertRegex(self.probe(manifest(3), "not-a-class"),
                         r"^loader: hs/main/A: does not parse: ")
        self.assertRegex(self.probe(manifest(2), "not-a-class"),
                         r"^link: .*not a version 3 link manifest")

    def test_positive_valid_v3_with_constructor(self):
        con = dict(id=dict(entity="constructor", unit="main", module="A", name="Pair", ns="d"),
                   tag=1, field_reps=["lifted"])
        self.assertEqual(self.probe(manifest(3, constructors=[con])), "accepted")

    def test_negative_stale_and_malformed_versions(self):
        for version in (1, 0, 4, "3"):
            with self.subTest(version=version):
                self.assertRegex(self.probe(manifest(version)),
                                 r"link: .*not a version 3 link manifest")

    def test_negative_malformed_proof_cases(self):
        cases = [manifest(3, fmt="opaque"), manifest(3, abi="ghc-jvm-rts-0.0"),
                 manifest(3) + " ", manifest(3)[:-3],
                 manifest(3).replace('"constructors":[]',
                                     '"constructors":[{"id":null,"tag":1,"field_reps":[]}]')]
        for raw in cases:
            with self.subTest(raw=raw[:60]):
                out = self.probe(raw)
                self.assertNotEqual(out, "accepted")
                self.assertRegex(out, r"^(link|json|loader): ")


if __name__ == "__main__":
    unittest.main()
