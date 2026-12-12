# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w298): make-lane adapter flag burn-down.

Regression: d0ef residual rows died rc=2 at the adapter seam on
byte-code selectors, the breakpoint-off polarity, joined
``-rtsopts=`` payloads, custom-category ``-Werror=`` payloads (whose
``should_fail`` goldens then mismatched: adapter banner, not the
frontend diagnostic) and recipe ``-outputdir`` -- the triage bucket
mislabels all of them ``unsupported-flag -testsuite`` (first dash
token of the ``ghc-testsuite`` banner prefix). Positive (+): each
family rides verbatim on the ``--make`` lane only. Negative (-):
off-lane profiles keep their pins; ``-rtsopts=all``, ``-fbreak-points``,
``-shell`` (no such GHC flag), unpinned ``-Werror=`` names, doubled
``=`` payloads and unsafe ``-outputdir`` values refuse fail-closed.
The baked ``-with-rtsopts -A<bad>`` exit drift is not adapter-side:
the wrapper's runtime ``+RTS -A`` sibling (valid drops, malformed
refuses) is pinned below, incl. a ``cached_javac`` grammar probe
against the wrapper's own regex.
"""
import importlib.util
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))


def _load(name, rel):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


ad = _load("adapter_w298", "scripts/ghc_testsuite_compiler_adapter.py")
wrap = _load("wrapper_w298", "scripts/ghc_testsuite_target_wrapper.py")


class W298Triad(unittest.TestCase):
    def test_regression_make_lane_families_ride(self):
        got = ad.compile_arguments(
            ["--make", "-o", "prog", "M", "-fbyte-code-and-object-code",
             "-fprefer-byte-code", "-fbyte-code", "-fno-break-points",
             "-rtsopts=ignoreAll", "-Werror=x-dangerous",
             "-Wwarn=x-mostly-harmless", "-Wno-error=x-harmless"])
        for tok in ("-fbyte-code-and-object-code", "-fprefer-byte-code",
                    "-fbyte-code", "-fno-break-points", "-rtsopts=ignoreAll",
                    "-Werror=x-dangerous", "-Wwarn=x-mostly-harmless",
                    "-Wno-error=x-harmless"):
            self.assertIn(tok, got)

    def test_positive_outputdir_recipe_and_rtsopts_payloads(self):
        got = ad.compile_arguments(
            ["-outputdir", "pkg.x", "--make", "-v0", "-o", "pkg.x/setup",
             "Setup.hs"])
        self.assertIn("-outputdir", got)
        self.assertIn("pkg.x", got)
        got = ad.compile_arguments(["--make", "M.hs", "-outputdir=out.dir"])
        self.assertIn("-outputdir=out.dir", got)
        for payload in ("none", "some", "ignore"):
            got = ad.compile_arguments(["--make", "M", "-rtsopts=" + payload])
            self.assertIn("-rtsopts=" + payload, got)

    def test_negative_off_lane_and_unsafe_refuse(self):
        for argv in (["-c", "M.hs", "-fprefer-byte-code"],
                     ["-o", "prog", "Main.hs", "-fprefer-byte-code"],
                     ["-c", "M.hs", "-fno-break-points"],
                     ["-c", "M.hs", "-outputdir", "out"],
                     ["-o", "prog", "Main.hs", "-outputdir", "out"],
                     ["-o", "prog", "Main.hs", "-Werror=x-dangerous"],
                     ["--make", "M", "-rtsopts=all"],
                     ["--make", "M", "-rtsopts=ignoreAllx"],
                     ["--make", "M", "-fbreak-points"],
                     ["--make", "M", "-fno-byte-code"],
                     ["--make", "M", "-shell"],
                     ["--make", "M", "-Werror=bogus-name"],
                     ["--make", "M", "-Werror=x-dangerous=x"],
                     ["--make", "M", "-outputdir", "../up"],
                     ["--make", "M", "-outputdir", "/abs"],
                     ["--make", "M", "-outputdir"],
                     ["--make", "M", "-outputdir="]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(list(argv))

    def test_wrapper_runtime_alloc_area_grammar(self):
        opts, rest = wrap.translate_rts_args(["+RTS", "-A32k", "-RTS", "x"])
        self.assertEqual(opts, [])
        self.assertEqual(rest, ["x"])
        for bad in ("-AturtlesM", "-A64z"):
            with self.subTest(bad=bad):
                with self.assertRaises(wrap.Refused):
                    wrap.translate_rts_args(["+RTS", bad, "-RTS"])

    def test_java_grammar_probe_matches_wrapper_regex(self):
        from _jvm_test_cache import cached_javac, find_banned_git_log_s
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        pat = re.search(r'_GC_ALLOC_AREA_RE = re\.compile\(r"([^"]+)"\)',
                        (ROOT / "scripts/ghc_testsuite_target_wrapper.py")
                        .read_text(encoding="utf-8")).group(1)
        src = ("public class W298Probe { public static void main(String[] a) {"
               " java.util.regex.Pattern p = java.util.regex.Pattern.compile(\""
               + pat + "\");"
               " for (String s : a) System.out.println(p.matcher(s).matches());"
               " } }")
        with tempfile.TemporaryDirectory() as td:
            f = Path(td) / "W298Probe.java"
            f.write_text(src, encoding="utf-8")
            classes = cached_javac([f])
            java = os.path.join(os.environ.get("JAVA_HOME", ""), "bin", "java") \
                if os.environ.get("JAVA_HOME") else "java"
            proc = subprocess.run(
                [java, "-cp", str(classes), "W298Probe",
                 "-A32k", "-AturtlesM", "-A64z", "-A64"],
                capture_output=True, text=True, check=False)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["true", "false", "false", "true"])


if __name__ == "__main__":
    unittest.main()
