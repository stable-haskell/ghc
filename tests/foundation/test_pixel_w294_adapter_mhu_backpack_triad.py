# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad (W294): MHU/T20030/backpack/rtsflags002 adapter burn-down.

Regression: hyphenated multiunit dummy targets refused as
non-targets; T20030 test1j's per-test ``-j`` refused although the
downstream wrapper consumes it. Positive: those shapes ride;
``-with-rtsopts`` ``-B`` payloads ride to the (w274-fixed) RTS.
Negative: ``Main.hi``, trailing-hyphen targets, ``-j0``/``-jx``, off-``--make``
``-j``, traversing ``-unit``, default ``--backpack`` (exact shape rides only
gated), shared identity flags refuse.
"""
import importlib.util, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402


def _load(name, fn):
    spec = importlib.util.spec_from_file_location(name, REPO / "scripts" / fn)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod

ad = _load("w294_adapter", "ghc_testsuite_compiler_adapter.py")
rn = _load("w294_runner", "run_upstream_runtests.py")
def comp(argv):
    return ad.restore_no_link_make(list(argv), ad.compile_arguments(list(argv)))


class W294AdapterTriad(unittest.TestCase):
    def test_regression_hyphenated_mhu_dummy_targets(self):
        for name in ("multipleHomeUnits_unit-clash", "multipleHomeUnits_unit-cycles"):
            got = comp(["--make", "-unit", "@unitA", name, "-fhide-source-paths"])
            self.assertIn(name, got); self.assertEqual(got[0], "--make")

    def test_regression_t20030_multisource_and_j(self):
        got = comp(["--make", "I.hs", "K.hs", "-v1", "-j"])
        self.assertEqual(got, ["--make", "-O0", "I.hs", "K.hs", "-v1", "-j"])
        got = comp(["--make", "I.hs", "K.hs", "-v1", "-j2"])
        self.assertIn("-j2", got)

    def test_positive_rtsflags002_with_rtsopts_rides(self):
        for argv in (["-o", "rtsflags002", "rtsflags002.hs", "-with-rtsopts=-B -B -B"],
                     ["-o", "rtsflags002", "rtsflags002.hs", "-with-rtsopts", "-B -B -B"]):
            self.assertIn("-B -B -B", " ".join(ad.compile_arguments(list(argv))))

    def test_negative_targets_and_j_refuse(self):
        for argv in (["--make", "-unit", "@unitA", "Main.hi"],
                     ["--make", "-unit", "@unitA", "foo-"],
                     ["--make", "-unit", "@unitA", "foo--bar"],
                     ["--make", "multipleHomeUnits_unit-clash"],
                     ["--make", "I.hs", "K.hs", "-j0"],
                     ["--make", "I.hs", "K.hs", "-jx"],
                     ["-o", "prog", "Main.hs", "-j"],
                     ["--make", "-unit", "@../esc", "Main.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(list(argv))

    def test_backpack_default_refuses_gated_shape_rides(self):
        shape = ["--backpack", "Foo.bkp", "-outputdir", "Foo.out"]
        with self.assertRaisesRegex(ad.AdapterError, r"unsupported.*--backpack"):
            ad.compile_arguments(list(shape))  # jar/default lane: unchanged refusal
        for argv in (shape, ["--backpack", "Foo.bkp", "-fno-code", "-fwrite-interface", "-outputdir", "Foo.out"],
                     ["-o", "Foo", "--backpack", "Foo.bkp", "-outputdir", "Foo.out"]):
            self.assertIn("Foo.bkp", ad.compile_arguments(list(argv), backpack_lane=True))
        for argv in (["--backpack", "Foo.bkp"], ["--backpack", "Foo.bkp", "-outputdir", "Bar.out"],
                     ["--backpack", "../Foo.bkp", "-outputdir", "Foo.out"],
                     ["--make", "--backpack", "Foo.bkp", "-outputdir", "Foo.out"]):
            with self.assertRaisesRegex(ad.AdapterError, r"unsupported.*--backpack"):
                ad.compile_arguments(list(argv), backpack_lane=True)

    def test_negative_runner_shared_identity_refuses(self):
        self.assertEqual(rn.validate_always_flags_for_multimod("-O1 -v0"), "-O1 -v0")
        for flags in ("-this-package-name p1", "-this-package-name=p1",
                      "-reexported-module Data.Text", "--backpack Foo.bkp"):
            with self.subTest(flags=flags):
                with self.assertRaises(SystemExit):
                    rn.validate_always_flags_for_multimod(flags)


_PROBE = """
package ghcjvm.rts;
import java.util.List;
public final class W294Probe {
  public static void main(String[] a) {
    RtsFlags.resetForTest();
    boolean ok = RtsFlags.parse(List.of("+RTS", "-B", "-B", "-B", "-RTS")).isEmpty()
        && RtsFlags.ringBell();
    boolean neg = false;
    try { RtsFlags.parse(List.of("+RTS", "-Bfoo", "-RTS")); }
    catch (IllegalStateException e) { neg = true; }
    System.out.println(ok && neg ? "w294-probe PASS" : "w294-probe FAIL");
    if (!(ok && neg)) System.exit(1);
  }
}
"""
class W294RtsFlagsBLeg(unittest.TestCase):
    """Java leg: runtime ``-B`` (rtsflags002) via cached_javac."""

    @classmethod
    def setUpClass(cls):
        cls.classes = REPO / ".build" / "jvm" / "rts"
        if not (cls.classes / "ghcjvm/rts/RtsFlags.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast")
        cls._tmp = tempfile.TemporaryDirectory()
        work = Path(cls._tmp.name)
        (work / "W294Probe.java").write_text(_PROBE, encoding="utf-8")
        try:
            cls.probe_dir = cached_javac([work / "W294Probe.java"],
                                         classpath=[cls.classes],
                                         cache_root=work / "cache")
        except (RuntimeError, FileNotFoundError) as exc:
            raise unittest.SkipTest(f"javac unavailable: {exc}")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_rts_bell_positive_and_negative(self):
        java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
        env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
        env.pop("JAVA_TOOL_OPTIONS", None)
        p = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
                            "-cp", f"{self.probe_dir}{os.pathsep}{self.classes}",
                            "ghcjvm.rts.W294Probe"], cwd=str(REPO),
                           capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("w294-probe PASS", p.stdout)


if __name__ == "__main__":
    unittest.main()
