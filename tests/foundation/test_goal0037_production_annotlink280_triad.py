#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (annot280) triad: scoped exception-renderer root in Linker.

Regression: a corrupt present GHC.Internal.Exception.Type.
displayExceptionWithInfo (ffi008/annot278) was silently ignored by
Linker.link() because nothing rooted it; the launch proceeded past it
and no scoped renderer Info existed for MallocOps to consume.
Positive (+): a valid function, arity 1, [lifted] -> [lifted], is
findEntry + checkEntryShape + reached like flushStdHandles in every
link path (link, union, CAF union, root, CAF root, wired fast root via
the existing extras encoding), resolves to the same-session FUNCTION
Info (formalArity 1), and never leaks across Linker instances (no
static/global; Scheduler.programLinker().exceptionRenderer()).
Negative (-): wrong arg/result reps refuse at link naming the renderer;
a wrong-formal-arity live Info fails closed (accessor null); a live Info
with a missing ref lane or a word lane refuses naming required lanes; an
absent (pruned) renderer never refuses the link and stays null.
Real LinkRenderer280Test (javac over jvm/rts/src, empty cwd).

Epoch leg (INV-COMP-008): WiredImage.REPLAY_EPOCH is 2, so an epoch-1
image (which may lack the renderer extra) parses for the legacy path
but Linker.verifyFastRows refuses it before fast replay; fresh renders
stamp 2 with formation otherwise unchanged; malformed extras
(negative label, empty name, duplicate (module,name) twin, bogus kind)
and future epochs refuse fail-closed. Real WiredReplayEpoch280Test.

Fast-plan leg: with user FFI off, Linker.populateFastPlan keeps the
renderer + ordinary exception CAFs and drops only $fstableZC* foreign
extras; the replayed renderer resolves and re-emit from the same linker
still carries it, with no MallocOps foreign leak and no static sharing.
Real FastPlanFfiOff280Test.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
TEST = ROOT / "jvm/rts/test/ghcjvm/rts/LinkRenderer280Test.java"
TEST2 = ROOT / "jvm/rts/test/ghcjvm/rts/WiredReplayEpoch280Test.java"
TEST3 = ROOT / "jvm/rts/test/ghcjvm/rts/FastPlanFfiOff280Test.java"
SRC = ROOT / "jvm/rts/src"
LINKER = (SRC / "ghcjvm/rts/Linker.java").read_text()
WIRED = (SRC / "ghcjvm/rts/WiredImage.java").read_text()

def find_tool(name):
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", name)] if os.environ.get("JAVA_HOME") else [])
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/" + name)) + [shutil.which(name) or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")

def run(cmd, cwd):
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        pol = ("(version 1)(allow default)(deny network*)(deny file-write*)"
               f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
               '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", pol, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=600)

class AnnotLink280Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        assert len(TEST.read_text().splitlines()) <= 150, "Java triad must stay <=150 LOC"
        assert len(TEST2.read_text().splitlines()) <= 150, "Java epoch triad must stay <=150 LOC"
        assert len(TEST3.read_text().splitlines()) <= 150, "Java fast-plan triad must stay <=150 LOC"
        tmp = tempfile.TemporaryDirectory(prefix="annotlink280-"); cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name); (cls.work / "classes").mkdir(); (cls.work / "empty-cwd").mkdir()
        p = run([cls.javac, "-d", str(cls.work / "classes"), "-sourcepath", str(SRC),
                 str(TEST), str(TEST2), str(TEST3)], cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
        base = [cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
                "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all",
                "-cp", str(cls.work / "classes")]
        cls.proc = run(base + ["ghcjvm.rts.LinkRenderer280Test"], cls.work / "empty-cwd")
        cls.out = cls.proc.stdout + cls.proc.stderr
        cls.proc2 = run(base + ["ghcjvm.rts.WiredReplayEpoch280Test"], cls.work / "empty-cwd")
        cls.out2 = cls.proc2.stdout + cls.proc2.stderr
        cls.proc3 = run(base + ["ghcjvm.rts.FastPlanFfiOff280Test"], cls.work / "empty-cwd")
        cls.out3 = cls.proc3.stdout + cls.proc3.stderr

    def test_regression_corrupt_present_renderer_refused_at_link(self):
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.corrupt-present-renderer-refused-at-link", self.out)
        self.assertIn("linkrenderer280 passed=3 failed=0", self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_rooted_every_link_path_same_session(self):
        self.assertIn("ok positive.valid-renderer-rooted-scoped-info", self.out)
        # Five validating reach sites (link, linkUnion, linkCafUnion,
        # linkRoot, linkCafRoot); the fast root replays via extras.
        self.assertEqual(LINKER.count("reachExceptionRenderer(starts"), 5)
        self.assertGreaterEqual(LINKER.count("resolveExceptionRenderer();"), 6)
        self.assertIn("Info exceptionRenderer()", LINKER)
        self.assertIn("fastRendererExtraPresent()", LINKER)
        self.assertNotIn("static Info exceptionRenderer", LINKER)
        self.assertNotIn("exceptionRenderer", WIRED)

    def test_negative_absent_ok_and_bad_live_info_fails_closed(self):
        self.assertIn("ok negative.absent-null-and-bad-live-info-fails-closed", self.out)
        src = TEST.read_text()
        self.assertIn("must take 1 argument(s) of [lifted]", src)
        self.assertIn("must return [lifted]", src)
        self.assertIn("wrong formal arity must fail closed to null", src)
        self.assertIn("renderer leaked across linkers (global)", src)
        self.assertIn("new StubCode(0, 1, 1)", src)
        self.assertIn("got.wordArgs == 0 && got.refArgs == 1", src)
        self.assertIn("requires word=0,ref=1", LINKER)
        self.assertIn("info.wordArgs != 0 || info.refArgs != 1", LINKER)

    def test_epoch2_stale_refused_fresh_roundtrip_malformed_refused(self):
        self.assertEqual(self.proc2.returncode, 0, self.out2[-3000:])
        self.assertIn("ok regression.stale-epoch1-refused-before-fast-replay", self.out2)
        self.assertIn("ok positive.fresh-epoch2-roundtrip-preserves-formation", self.out2)
        self.assertIn("ok negative.malformed-extras-and-future-epoch-refused", self.out2)
        self.assertIn("wiredreplayepoch280 passed=3 failed=0", self.out2)
        self.assertNotIn("FAIL ", self.out2)
        self.assertIn("static final int REPLAY_EPOCH = 2;", WIRED)
        self.assertIn("label < 0", WIRED)
        self.assertIn("name.isEmpty()", WIRED)
        self.assertIn("extraIds.add", WIRED)
        self.assertIn("stale replay epoch", LINKER)
        src = TEST2.read_text()
        self.assertIn("patchEpoch(stale, 1)", src)
        self.assertIn("duplicate (module,name) twin passed parse", src)

    def test_fastplan_ffi_off_keeps_renderer_drops_only_foreign(self):
        self.assertEqual(self.proc3.returncode, 0, self.out3[-3000:])
        self.assertIn("ok regression.ffi-off-replay-keeps-renderer-and-exception-cafs", self.out3)
        self.assertIn("ok positive.reemit-same-program-keeps-renderer-no-ffi-leak", self.out3)
        self.assertIn("ok negative.renderer-lane-adversarials-refused", self.out3)
        self.assertIn("fastplan280 passed=3 failed=0", self.out3)
        self.assertNotIn("FAIL ", self.out3)
        self.assertIn('e.name.startsWith("$fstableZC")', LINKER)
        self.assertIn("if (!allowFfi && foreignExport)", LINKER)
        src = TEST3.read_text()
        self.assertIn('clearProperty("ghcjvm.allowUserFfi")', src)
        self.assertIn("new StubCode(0, 0, 1)", src)
        self.assertIn("new StubCode(1, 1, 1)", src)
        self.assertIn("renderer shared statically across linkers", src)

if __name__ == "__main__":
    unittest.main()
