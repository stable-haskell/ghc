# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for job-0119.

Defect 1 -- ``tabulate_metrics`` ``NoneType`` crash loses every
verdict: upstream ``testsuite/driver/runtests.py`` runs
``tabulate_metrics(stats)`` BEFORE writing ``--junit`` /
``--summary-file``, formatting every collected ``PerfMetric`` with
``int(x.stat.value)``. On lanes where perf compiles fail closed at
the adapter, those stats are absent (``None``) and the driver dies
with ``TypeError: int() argument must be ... 'NoneType'`` at the
very end of a long run -- leaving ``junit.xml`` 0 bytes and no
``summary.txt``, so all 10,463 ``temurin-jar/normal`` verdicts were
lost (``ensure_driver_outputs`` could only write an empty harness
error afterwards).

Fix (general, zero test-name special-casing):
``scripts/run_upstream_runtests.py`` launches the pinned driver
through a minimal inline ``-c`` transport
(``build_driver_launch_argv``) that re-execs the driver's own source
with a single in-memory None-guard (``None`` renders as ``0``;
every non-``None`` value formats exactly as before), preserving
``sys.argv``, ``__file__``, ``__name__``, ``sys.path[0]``, stdio,
exit code, and every ``--config`` / ``-e`` payload
byte-identically; ``ensure_driver_outputs`` stays as the safety net
for drivers that genuinely die earlier.

Defect 2 -- refused per-test flags: the same job carried 9
evidenced-but-refused flag families in per-test ``extra_hc_opts``
(``-haddock`` x62, ``-ddump-types`` x58, ``-fhide-source-paths``
x19, ``-ddump-rule-firings`` x10, ``-ddump-rules`` x10,
``-ddump-parsed-ast`` x9, ``-ddump-spec`` x5, ``-ddump-to-file`` x5,
``-with-rtsopts`` x6). Each is a genuine pinned-GHC spelling (the
sibling driver ``scripts/ghc_jvm.py`` already forwards ``-haddock``
as a boolean and ``-with-rtsopts`` as a value flag from the pinned
GHC flag table; the dumps are the same unbounded-dump family as the
already-evidened ``-ddump-simpl``), validated loudly by the pinned
frontend -- so the adapter forwards them verbatim. ``-with-rtsopts``
rides in space form (consumed literally, even dash-led, exactly
like GHC) and ``=``-joined form. Not relaxed: ``--backpack``,
non-``template-haskell`` ``-package``, ``.cmm``/``.lhs`` inputs,
and every unevidenced payload spelling (``-Werror=x-dangerous``,
``-rtsopts=all``, ``-dppr-cols=200``, ...).

Regression legs: a fake ``runtests.py`` with the exact crash shape
dies under a direct launch (``TypeError``, no usable outputs) and
completes under the transport (real non-fallback ``junit.xml`` +
``summary.txt``); the exact job-0119 flag shapes forward (the
``readFail048`` ``-cpp``/``-haddock`` shape, the five newly-evidenced
dumps, ``-ddump-to-file`` dump control, ``-fhide-source-paths``
rendering, both ``-with-rtsopts`` forms).

Positive (+) legs: normal non-``None`` metrics keep their exact
table (``1,234,567`` formats identically with and without the
guard); ``sys.argv[0]`` / ``__file__`` / ``sys.path[0]`` / stdio /
exit code survive the transport; the transport maps argv positions
exactly and rejects short argvs; the guard pattern is single-sourced;
non-matching ``int(...)`` calls are untouched; new flags repeat and
combine with old shapes in every profile.

Negative (-) legs: a driver that genuinely crashes before writing
still yields ``ensure_driver_outputs`` fallbacks (rc 1, honest
harness FAIL, never invented verdicts); refused neighbors
(``--backpack``, ``-package ghc``, ``.cmm``, payload spellings,
``-ddump-tc-trace``, ``-ddump-json=payload`` (exact
``-ddump-json`` rides since ``087249ece`` -- see
``test_pixel_ddump_json_triad.py``), ``-no-haddock``, empty
``-with-rtsopts=``, trailing ``-with-rtsopts``, NUL/newline
payloads) still refuse; a ``-with-rtsopts`` value that looks like a
source is consumed as the value (exactly like GHC), failing the
sourceless invocation closed.

Execution note: adapter legs are in-process calls (milliseconds);
the transport legs spawn the current interpreter on small fake
drivers (subprocess, well under a minute total).
"""

import importlib.util as _ilu
import re as _re
import subprocess as _subprocess
import sys as _sys
import tempfile as _tempfile
import unittest as _unittest
import xml.etree.ElementTree as _ET
from pathlib import Path as _Path
from types import SimpleNamespace as _SimpleNamespace

REPO = _Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
RUNNER_PATH = REPO / "scripts" / "run_upstream_runtests.py"


def _load_adapter():
    spec = _ilu.spec_from_file_location("job0119_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["job0119_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_runner():
    spec = _ilu.spec_from_file_location("job0119_runner",
                                        str(RUNNER_PATH))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["job0119_runner"] = mod
    spec.loader.exec_module(mod)
    return mod


# Fake upstream driver with the exact job-0119 crash shape:
# tabulate BEFORE writing outputs, formatting int(x.stat.value).
FAKE_DRIVER_OK = """\
import sys

class _Stat:
    def __init__(self, value):
        self.value = value

class _PerfMetric:
    def __init__(self, value):
        self.stat = _Stat(value)

def tabulate_metrics(stats):
    for x in stats:
        print("{:13,d}".format(int(x.stat.value)))

def main(argv):
    junit = argv[argv.index("--junit") + 1]
    summary = argv[argv.index("--summary-file") + 1]
    print("ARGV0=" + argv[0])
    print("FILE=" + __file__)
    print("PATH0=" + sys.path[0])
    print("NAME=" + __name__, file=sys.stderr)
    stats = [_PerfMetric(None), _PerfMetric(1234567)]
    tabulate_metrics(stats)
    with open(junit, "w", encoding="utf-8") as fh:
        fh.write('<?xml version="1.0" encoding="UTF-8"?>\\n'
                 '<testsuite name="fake" tests="2" failures="0" errors="0">\\n'
                 '  <testcase classname="perf" name="T1(normal)"/>\\n'
                 '  <testcase classname="perf" name="T2(normal)"/>\\n'
                 '</testsuite>\\n')
    with open(summary, "w", encoding="utf-8") as fh:
        fh.write("All 2 tests passed\\n")
    return 0

sys.exit(main(sys.argv))
"""

# Fake driver that genuinely dies before writing anything.
FAKE_DRIVER_CRASH = """\
import sys
raise RuntimeError("boom before outputs")
"""

# Fake driver proving exit-code passthrough.
FAKE_DRIVER_EXIT = "import sys; sys.exit(7)\n"


class NoneMetricTransportRegressionTest(_unittest.TestCase):
    """Regression: the None-metric crash shape survives the transport."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def _write_fake(self, tmp, name, text):
        path = _Path(tmp) / name
        path.write_text(text, encoding="utf-8")
        return str(path)

    def _driver_args(self, tmp, fake):
        return [fake, "--junit", str(_Path(tmp) / "junit.xml"),
                "--summary-file", str(_Path(tmp) / "summary.txt")]

    def test_direct_launch_dies_with_type_error_and_no_outputs(self):
        # Failing-first: the unguarded driver dies exactly like
        # job-0119 (TypeError over the None stat, before writing).
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            fake = self._write_fake(tmp, "runtests.py", FAKE_DRIVER_OK)
            junit = str(_Path(tmp) / "junit.xml")
            summary = str(_Path(tmp) / "summary.txt")
            proc = _subprocess.run(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("TypeError", proc.stderr)
            self.assertIn("NoneType", proc.stderr)
            self.assertFalse(runner._is_usable_junit(junit))
            self.assertFalse(runner._is_usable_summary(summary))

    def test_transport_completes_and_writes_real_outputs(self):
        # The fix: the same source through the inline transport
        # renders the None stat as 0 and writes real (non-fallback)
        # junit.xml + summary.txt.
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            fake = self._write_fake(tmp, "runtests.py", FAKE_DRIVER_OK)
            junit = str(_Path(tmp) / "junit.xml")
            summary = str(_Path(tmp) / "summary.txt")
            launch = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary])
            proc = _subprocess.run(launch, capture_output=True,
                                   text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            # Real verdicts, not the harness-error fallback.
            root = _ET.fromstring(_Path(junit).read_bytes())
            self.assertEqual(root.tag, "testsuite")
            self.assertEqual(root.get("name"), "fake")
            self.assertEqual(len(list(root.iter("testcase"))), 2)
            self.assertFalse(list(root.iter("error")))
            self.assertIn("All 2 tests passed",
                          _Path(summary).read_text(encoding="utf-8"))
            # The None stat renders as 0 in the tabulated table.
            self.assertIn("            0", proc.stdout.splitlines())
            self.assertEqual(runner.ensure_driver_outputs(
                _SimpleNamespace(junit=junit, summary_file=summary), 0), 0)


class TransportFidelityPositiveTest(_unittest.TestCase):
    """Positive (+): the transport preserves driver semantics exactly."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def test_normal_metrics_keep_exact_table(self):
        # Non-None values format byte-identically with the guard:
        # the transport never rewords honest numbers.
        runner = self.runner
        table = '"{:13,d}".format(int(x.stat.value))'
        guarded = _re.sub(runner.DRIVER_NONE_GUARD_PATTERN,
                          runner.DRIVER_NONE_GUARD_REPLACEMENT, table)
        for value, want in ((1234567, "    1,234,567"),
                            (0, "            0"),
                            (-42, "          -42")):
            ns = {"x_stat_value": value}
            direct = eval(table.replace("x.stat.value", "x_stat_value"), ns)
            guarded_out = eval(
                guarded.replace("x.stat.value", "x_stat_value"), ns)
            self.assertEqual(guarded_out, direct)
            self.assertEqual(guarded_out, want)

    def test_guard_pattern_is_single_sourced(self):
        # The documented pair is the pair the transport runs (no
        # drift between docs and behavior), and the transport
        # compiles standalone.
        runner = self.runner
        self.assertIn(runner.DRIVER_NONE_GUARD_PATTERN,
                      runner.DRIVER_RUNNER_CODE)
        self.assertIn(runner.DRIVER_NONE_GUARD_REPLACEMENT,
                      runner.DRIVER_RUNNER_CODE)
        compile(runner.DRIVER_RUNNER_CODE, "<driver-runner>", "exec")

    def test_non_matching_int_calls_untouched(self):
        # The guard only touches ``int(<name>.stat.value)``: counts,
        # sizes, and other int() calls pass through verbatim.
        runner = self.runner
        text = "n = int(count)\nm = int(x.other)\nk = int(stat.value)\n"
        self.assertEqual(
            _re.sub(runner.DRIVER_NONE_GUARD_PATTERN,
                    runner.DRIVER_NONE_GUARD_REPLACEMENT, text), text)

    def test_launch_argv_maps_positions_and_rejects_short(self):
        runner = self.runner
        argv = ["/p/python", "-B", "-u", "/d/runtests.py",
                "--junit", "j.xml", "--config", "a=b", "-e", "c=d"]
        launch = runner.build_driver_launch_argv(argv)
        self.assertEqual(launch[:4],
                         ["/p/python", "-B", "-u", "-c"])
        self.assertEqual(launch[4], runner.DRIVER_RUNNER_CODE)
        self.assertEqual(launch[5:], argv[3:])
        for short in ([], ["a"], ["a", "b", "c"]):
            with self.assertRaises(ValueError):
                runner.build_driver_launch_argv(short)

    def test_argv_file_path_exit_streams_preserved(self):
        # sys.argv[0] is the driver path, __file__ is the driver
        # path, sys.path[0] is the driver dir, __name__ is
        # __main__, stdout/stderr flow, and the exit code passes
        # through -- exactly like a direct launch.
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            fake = _Path(tmp) / "runtests.py"
            fake.write_text(FAKE_DRIVER_OK, encoding="utf-8")
            junit = str(_Path(tmp) / "junit.xml")
            summary = str(_Path(tmp) / "summary.txt")
            launch = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", str(fake),
                 "--junit", junit, "--summary-file", summary])
            proc = _subprocess.run(launch, capture_output=True,
                                   text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("ARGV0=" + str(fake), proc.stdout)
            self.assertIn("FILE=" + str(fake), proc.stdout)
            self.assertIn("PATH0=" + str(_Path(tmp)), proc.stdout)
            self.assertIn("NAME=__main__", proc.stderr)
            self.assertIn("    1,234,567", proc.stdout)
            # Exit-code passthrough on a nonzero driver.
            code_fake = _Path(tmp) / "exit7.py"
            code_fake.write_text(FAKE_DRIVER_EXIT, encoding="utf-8")
            proc2 = _subprocess.run(
                runner.build_driver_launch_argv(
                    [_sys.executable, "-B", "-u", str(code_fake)]),
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc2.returncode, 7)


class GenuineCrashNegativeTest(_unittest.TestCase):
    """Negative (-): a genuinely dying driver still gets fallbacks."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def test_crash_before_outputs_still_writes_fallbacks(self):
        # The transport cannot save a driver that dies before
        # writing: ensure_driver_outputs stays the safety net (rc 1,
        # honest harness FAIL, never invented verdicts).
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            fake = _Path(tmp) / "runtests.py"
            fake.write_text(FAKE_DRIVER_CRASH, encoding="utf-8")
            junit = str(_Path(tmp) / "junit.xml")
            summary = str(_Path(tmp) / "summary.txt")
            proc = _subprocess.run(
                runner.build_driver_launch_argv(
                    [_sys.executable, "-B", "-u", str(fake),
                     "--junit", junit, "--summary-file", summary]),
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(runner._is_usable_junit(junit))
            args = _SimpleNamespace(junit=junit, summary_file=summary)
            self.assertEqual(
                runner.ensure_driver_outputs(args, proc.returncode), 1)
            self.assertTrue(runner._is_usable_junit(junit))
            self.assertTrue(runner._is_usable_summary(summary))
            root = _ET.fromstring(_Path(junit).read_bytes())
            self.assertEqual(root.tag, "testsuite")
            cases = list(root.iter("testcase"))
            self.assertEqual(len(cases), 1)
            self.assertTrue(list(cases[0].iter("error")))


class Job0119FlagRegressionTest(_unittest.TestCase):
    """Regression: the exact job-0119 refused shapes now forward."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_haddock_shape_forwards(self):
        # parser:readFail048: '-cpp -haddock' (job-0119: -haddock x62).
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "readFail048.hs", "-O0", "-cpp", "-haddock"]),
            ["-c", "readFail048.hs", "-O0", "-cpp", "-haddock"])

    def test_new_dump_shapes_forward(self):
        # The five newly-evidenced unbounded dumps ride in one
        # invocation, order-preserved.
        argv = ["-c", "M.hs", "-O0", "-ddump-types",
                "-ddump-rule-firings", "-ddump-rules",
                "-ddump-parsed-ast", "-ddump-spec"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv)

    def test_dump_to_file_rides_dump_control(self):
        argv = ["-c", "M.hs", "-O0", "-ddump-to-file"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv)

    def test_hide_source_paths_rides(self):
        argv = ["-o", "prog", "Main.hs", "-fhide-source-paths"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)),
            ["-O0", "-o", "prog", "Main.hs", "-fhide-source-paths"])

    def test_with_rtsopts_space_form_consumes_literally(self):
        # Even a dash-led RTS value is the value (exactly like GHC).
        argv = ["--make", "-o", "prog", "Foo.hs", "-with-rtsopts", "-T"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)),
            ["-O0", "-o", "prog", "Foo.hs", "-with-rtsopts", "-T"])

    def test_with_rtsopts_equals_form_rides_whole(self):
        argv = ["--make", "-o", "prog", "Foo.hs",
                "-with-rtsopts=-K1M -A16m"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)),
            ["-O0", "-o", "prog", "Foo.hs", "-with-rtsopts=-K1M -A16m"])


class Job0119FlagPositiveTest(_unittest.TestCase):
    """Positive (+): the new lanes behave generally, not per-test."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_new_flags_repeat_combine_and_preserve_order(self):
        argv = ["--make", "-o", "prog", "Foo.hs", "-haddock",
                "-ddump-types", "-ddump-types", "-fhide-source-paths",
                "-with-rtsopts", "-T", "-with-rtsopts=-A16m",
                "-ddump-to-file", "-O1"]
        # '-O1' counts as the explicit opt level, so no '-O0'
        # default is injected; '--make' is consumed, never forwarded.
        self.assertEqual(self.adapter.compile_arguments(list(argv)),
                         ["-o", "prog", "Foo.hs", "-haddock",
                          "-ddump-types", "-ddump-types",
                          "-fhide-source-paths",
                          "-with-rtsopts", "-T", "-with-rtsopts=-A16m",
                          "-ddump-to-file", "-O1"])

    def test_new_flags_ride_compile_only_and_multimod(self):
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "A.hs", "B.hs", "-ddump-rules", "-haddock"]),
            ["-O0", "-c", "A.hs", "B.hs", "-ddump-rules", "-haddock"])
        # '--make' is consumed by the adapter, never forwarded.
        self.assertEqual(
            self.adapter.compile_arguments(
                ["--make", "M", "-ddump-spec", "-with-rtsopts", "-K8M"]),
            ["-O0", "M", "-ddump-spec", "-with-rtsopts", "-K8M"])

    def test_with_rtsopts_quoted_value_rides(self):
        # The optasm-corpus =-form precedent:
        # '-with-rtsopts="--generate-stack-traces=no"'.
        argv = ["--make", "-o", "prog", "Foo.hs",
                '-with-rtsopts="--generate-stack-traces=no"']
        self.assertEqual(self.adapter.compile_arguments(list(argv)),
                         ["-O0"] + argv[1:])


class Job0119FlagNegativeTest(_unittest.TestCase):
    """Negative (-): the contract around the new lanes stays closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_refused_neighbors_still_refuse(self):
        # ZERO dropping, ZERO relaxation: --backpack, non-TH
        # -package, .cmm inputs, payload spellings, unevidenced
        # dumps, and the -haddock negation all still refuse -- even
        # beside newly-riding flags (no partial forwarding).
        # Exact-token companion rides (087249ece; see
        # test_pixel_ddump_json_triad.py); =payload stays refused.
        self.assertIn("-ddump-json", self.adapter.compile_arguments(
            ["--make", "-o", "prog", "Foo.hs", "-ddump-json",
             "-ddump-rules"]))
        for argv in (["--make", "-o", "prog", "Foo.hs", "--backpack",
                      "-ddump-types"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-package", "ghc", "-haddock"],
                     ["-o", "prog", "Foo.cmm", "-no-hs-main",
                      "-ddump-rules"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-Werror=x-dangerous", "-ddump-spec"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-rtsopts=all", "-fhide-source-paths"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-ddump-json=payload", "-ddump-rules"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-with-rtsopts=", "-ddump-types"],
                     ["--make", "-o", "prog", "Foo.hs", "-with-rtsopts"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-with-rtsopts=a\0b"],
                     ["--make", "-o", "prog", "Foo.hs",
                      "-with-rtsopts=a\nb"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_value_swallowing_source_fails_closed(self):
        # '-with-rtsopts Foo.hs' consumes the source as the value
        # (exactly like GHC), so the sourceless invocation fails
        # the profile closed instead of compiling half a program.
        with self.assertRaises(self.adapter.AdapterError):
            self.adapter.compile_arguments(
                ["--make", "-with-rtsopts", "Foo.hs"])


if __name__ == "__main__":
    _unittest.main()

