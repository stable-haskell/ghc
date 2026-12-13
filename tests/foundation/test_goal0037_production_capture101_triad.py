#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 capture101: PRODUCTION_BOOT_CAPTURE triad for mk/goal0037-boot.mk.
Regression: pre-existing capture (dir/file/broken symlink) refuses before any
work, byte-identical; default (unset/empty) stays ephemeral and cleans up.
Positive (+): one fresh capture at a literal absolute path (spaces and shell
metacharacters included) holds docs/*.jstg.json (207 pinned modules) plus the
sibling Panic doc, is consumed by the jar step from that same invocation
(single docs call, token/count observed by the jar), and is retained.
Negative (-): relative capture, missing capture parent, refusing docs script
(publishes nothing) and refusing jar script (capture evidence retained, no
second capture) fail closed. All writes under a temporary directory; the
docs/jar scripts and exe:ghc are fakes injected through the public make
variables, so no real compiler runs."""
from __future__ import annotations
import json, os, stat, subprocess, tempfile, unittest, uuid
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
MK = ROOT / "mk/goal0037-boot.mk"; MODULES = ROOT / "scripts/production_boot_modules.txt"
PANIC = "GHC.Internal.Prim.Panic"
SCRUB = ("MAKEFLAGS", "GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_PINNED_SRC", "GHC_JVM_SANDBOX_PROFILE",
         "GHC_JVM_BOOT_DOCS_DIR", "GHC_JVM_PANIC_DOC", "PRODUCTION_BOOT_CAPTURE", "PRODUCTION_BOOT_OUT",
         "PRODUCTION_BOOT_DOCS_SH", "PRODUCTION_BOOT_JAR_SH", "FAKE_DOCS_MODE", "FAKE_JAR_MODE", "TMPDIR")
FAKE_DOCS = r'''#!/usr/bin/env python3
import os, sys
from pathlib import Path
LOG = __LOG__; MODULES = __MODULES__; TOKEN = __TOKEN__
out = Path(sys.argv[sys.argv.index("--out") + 1])
Path(LOG).open("a").write("docs " + str(out) + "\n")
if out.exists() or out.is_symlink(): sys.exit(3)
if os.environ.get("FAKE_DOCS_MODE") == "refuse": sys.exit(3)
(out / "docs").mkdir(parents=True)
for name in Path(MODULES).read_text().splitlines():
    (out / "docs" / (name + ".jstg.json")).write_text(TOKEN + " " + name)
(out / __PANIC__).write_text(TOKEN + " panic")
'''
FAKE_JAR = r'''#!/usr/bin/env python3
import os, sys
from pathlib import Path
LOG = __LOG__
out = Path(sys.argv[sys.argv.index("--out") + 1])
docs = Path(os.environ["GHC_JVM_BOOT_DOCS_DIR"]); panic = Path(os.environ["GHC_JVM_PANIC_DOC"])
token = panic.read_text().split()[0] if panic.is_file() else "NONE"
count = len(list(docs.glob("*.jstg.json"))) if docs.is_dir() else -1
Path(LOG).open("a").write("jar " + str(docs) + "\n")
if os.environ.get("FAKE_JAR_MODE") == "refuse": sys.exit(3)
out.write_text("docs=%s\npanic=%s\ncount=%d\ntoken=%s\n" % (docs, panic, count, token))
'''
def snap(t: Path): return {str(p.relative_to(t)): p.read_bytes() for p in sorted(t.rglob("*")) if p.is_file()}
class ProductionBootCapture101TriadTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="g37-capture101-"); self.addCleanup(self.tmp.cleanup)
        self.dir = Path(self.tmp.name).resolve()
        self.names = MODULES.read_text(encoding="utf-8").splitlines()
        self.assertEqual(len(self.names), 207)
        self.token = "tok-" + uuid.uuid4().hex
        self.log = self.dir / "calls.log"; self.tmpbase = self.dir / "tmpbase"; self.tmpbase.mkdir()
        subs = {"__LOG__": json.dumps(str(self.log)), "__MODULES__": json.dumps(str(MODULES)),
                "__TOKEN__": json.dumps(self.token), "__PANIC__": json.dumps(PANIC + ".jstg.json")}
        self.scripts = {}
        for key, src in (("docs", FAKE_DOCS), ("jar", FAKE_JAR)):
            for sub, val in subs.items(): src = src.replace(sub, val)
            p = self.dir / f"fake-{key}"; p.write_text(src); p.chmod(p.stat().st_mode | stat.S_IEXEC); self.scripts[key] = p
        self.exe = self.dir / "fake-exe-ghc"; self.exe.write_text("#!/bin/sh\nexit 0\n"); self.exe.chmod(0o755)
    def run_make(self, out, capture="UNSET", extra=None):
        env = {k: v for k, v in os.environ.items() if k not in SCRUB}
        env["TMPDIR"] = str(self.tmpbase)
        if extra: env.update(extra)
        argv = ["make", "--no-print-directory", "-f", str(MK), "production-boot-jar",
                f"GHC_JVM_EXE_GHC={self.exe}", f"PRODUCTION_BOOT_DOCS_SH={self.scripts['docs']}",
                f"PRODUCTION_BOOT_JAR_SH={self.scripts['jar']}", f"PRODUCTION_BOOT_OUT={out}"]
        if capture != "UNSET": argv.append(f"PRODUCTION_BOOT_CAPTURE={capture}")
        return subprocess.run(argv, cwd=self.dir, env=env, capture_output=True, text=True, timeout=60)
    def calls(self):
        return self.log.read_text().splitlines() if self.log.exists() else []
    def assert_capture_shape(self, cap):
        got = {str(p.relative_to(cap)) for p in cap.rglob("*.jstg.json")}
        want = {f"docs/{n}.jstg.json" for n in self.names} | {PANIC + ".jstg.json"}
        self.assertEqual(got, want)
        for p in cap.rglob("*.jstg.json"): self.assertTrue(p.read_text().startswith(self.token + " "))
    def test_positive_capture_retained_and_consumed_by_jar(self):
        cap = self.dir / "capture"; out = self.dir / "boot.jar"; res = self.run_make(out, cap)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assert_capture_shape(cap)
        self.assertEqual(self.calls(), [f"docs {cap}", f"jar {cap}/docs"])
        jar = dict(line.split("=", 1) for line in out.read_text().splitlines())
        self.assertEqual(jar, {"docs": f"{cap}/docs", "panic": f"{cap}/{PANIC}.jstg.json", "count": "207", "token": self.token})
        self.assertEqual(list(self.tmpbase.iterdir()), [])
    def test_positive_spaces_and_shell_metacharacters_are_literal(self):
        weird = self.dir / "sp ace $(touch INJECTED) `tick` ; * ~"
        weird.mkdir(parents=True); cap = weird / "cap ture $HOME * ; `id` $(touch INJECTED2)"
        out = self.dir / "boot jar.jar"; res = self.run_make(out, cap)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assert_capture_shape(cap)
        self.assertEqual(self.calls(), [f"docs {cap}", f"jar {cap}/docs"])
        self.assertEqual(list(self.dir.rglob("INJECTED*")), [])
        self.assertIn(f"docs={cap}/docs", out.read_text())
    def test_regression_default_stays_ephemeral(self):
        for label, capture in (("unset", "UNSET"), ("empty", "")):
            with self.subTest(label=label):
                self.log.unlink(missing_ok=True); out = self.dir / f"boot-{label}.jar"
                res = self.run_make(out, capture); self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                jar = dict(line.split("=", 1) for line in out.read_text().splitlines())
                self.assertEqual((jar["count"], jar["token"]), ("207", self.token))
                docs = Path(jar["docs"]); self.assertTrue(docs.name == "docs" and docs.parent.name == "out")
                self.assertFalse(docs.parent.parent.exists(), "ephemeral tempdir must be removed")
                self.assertEqual(list(self.tmpbase.iterdir()), [])
    def test_regression_existing_capture_refused_before_any_work(self):
        cases = []
        d = self.dir / "cap-dir"; (d / "docs").mkdir(parents=True); (d / "docs/keep.txt").write_text("sentinel\n"); cases.append(("dir", d, snap(d)))
        f = self.dir / "cap-file"; f.write_text("sentinel\n"); cases.append(("file", f, snap(self.dir)))
        broken = self.dir / "cap-broken"; os.symlink(self.dir / "missing-target", broken); cases.append(("broken-symlink", broken, None))
        for label, cap, before in cases:
            with self.subTest(label=label):
                self.log.unlink(missing_ok=True); out = self.dir / f"out-{label}.jar"
                res = self.run_make(out, cap)
                self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertIn("PRODUCTION_BOOT_CAPTURE", res.stderr); self.assertEqual(self.calls(), [])
                self.assertFalse(out.exists()); self.assertEqual(list(self.tmpbase.iterdir()), [])
                if label == "dir": self.assertEqual(snap(cap), before)
                elif label == "file": self.assertEqual(cap.read_text(), "sentinel\n")
                else: self.assertTrue(cap.is_symlink() and not cap.exists())
    def test_negative_relative_and_missing_parent_refused_before_work(self):
        for label, cap in (("relative", "relative/cap"), ("missing-parent", str(self.dir / "no-parent" / "cap"))):
            with self.subTest(label=label):
                self.log.unlink(missing_ok=True); out = self.dir / f"out-{label}.jar"; res = self.run_make(out, cap)
                self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertIn("PRODUCTION_BOOT_CAPTURE", res.stderr); self.assertEqual(self.calls(), []); self.assertFalse(out.exists())
        self.assertFalse((self.dir / "relative").exists() or (self.dir / "no-parent").exists())
    def test_negative_jar_failure_retains_capture_evidence_no_second_capture(self):
        cap = self.dir / "capture"; out = self.dir / "boot.jar"
        res = self.run_make(out, cap, {"FAKE_JAR_MODE": "refuse"})
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assert_capture_shape(cap); self.assertFalse(out.exists())
        self.assertEqual(self.calls(), [f"docs {cap}", f"jar {cap}/docs"]); self.assertEqual(list(self.tmpbase.iterdir()), [])
    def test_negative_docs_failure_publishes_no_capture(self):
        cap = self.dir / "capture"; out = self.dir / "boot.jar"
        res = self.run_make(out, cap, {"FAKE_DOCS_MODE": "refuse"})
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertFalse(cap.exists() or cap.is_symlink()); self.assertFalse(out.exists())
        self.assertEqual(self.calls(), [f"docs {cap}"]); self.assertEqual(list(self.tmpbase.iterdir()), [])
if __name__ == "__main__": unittest.main()
