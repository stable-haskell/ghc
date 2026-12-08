# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for d3 job-1592 / d4 job-1610.

Defect -- ``perf_notes.get_commit_metric`` ``'None'`` crash loses a
finished run: at the end of 4+ hour full ``runtests.py`` runs with
``--skip-perf-tests``, upstream ``testsuite/driver/perf_notes.py:587``
runs ``currentValues.append(float(perfStat.value))`` over every
collected stat.  On lanes where perf compiles fail closed the stat
value is the string ``'None'`` (or ``None``), so the driver dies with
``ValueError: could not convert string to float: 'None'`` AFTER all
verdicts were computed and exits ``rc=1`` with no usable outputs.

The existing ``re.sub`` over the ``runtests.py`` source (job-0119
transport) can never reach this crash: ``perf_notes.py`` is IMPORTED
as a module by ``testlib.py``.  Fix (general, zero test-name
special-casing): the inline ``-c`` transport in
``scripts/run_upstream_runtests.py`` installs a ``sys.meta_path``
finder BEFORE executing the driver; when the driver imports
``perf_notes``, the hook loads that module's own file with a single
in-memory statement guard (an ``<list>.append(float(<expr>.value))``
runs only when the value is neither ``None`` nor ``'None'``), so a
missing stat contributes no value instead of killing the tabulation.
``builtins.float`` is never touched and every other statement --
including ``float(...)`` over genuinely corrupt values -- runs
unmodified.

Regression legs: a fake driver tree (``runtests.py`` importing a
``perf_notes.py`` with the exact crash shape) dies under a direct
launch (``ValueError`` over ``'None'``, no usable outputs) and
completes under the transport (``rc=0``, real non-fallback
``junit.xml`` + ``summary.txt``, only honest values tabulated).

Positive (+) legs: honest numeric stats keep their exact floats (no
``0``-fabrication: skipped stats contribute no value); the ``None``
singleton is skipped exactly like the ``'None'`` string; the guard
pair is single-sourced in ``DRIVER_RUNNER_CODE`` and the transport
compiles standalone; non-matching statements (bare ``float(...)``,
other ``.append(...)`` shapes, other module names) pass through
verbatim.

Negative (-) legs: a genuinely corrupt stat (``'bad-num'``) still
dies under the transport with the exact upstream ``ValueError``
(``rc=1``, no usable outputs -- never silently skipped); the hook
never fires for other module names (same crash shape in
``other_mod.py`` still raises); ``builtins.float`` is never patched
(the transport source never mentions it).

Execution note: the transport legs spawn the current interpreter on
small fake drivers (subprocess, well under a minute total).
"""

import importlib.util as _ilu
import re as _re
import subprocess as _subprocess
import sys as _sys
import tempfile as _tempfile
import unittest as _unittest
import xml.etree.ElementTree as _ET
from pathlib import Path as _Path

REPO = _Path(__file__).resolve().parents[2]
RUNNER_PATH = REPO / "scripts" / "run_upstream_runtests.py"


def _load_runner():
    spec = _ilu.spec_from_file_location("perf_none_runner",
                                        str(RUNNER_PATH))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["perf_none_runner"] = mod
    spec.loader.exec_module(mod)
    return mod


# Fake upstream ``perf_notes.py`` with the exact d3/d4 crash shape:
# ``get_commit_metric`` appends ``float(perfStat.value)`` per stat.
FAKE_PERF_NOTES = """\
class PerfStat:
    def __init__(self, value):
        self.value = value

def get_commit_metric(perfStats):
    currentValues = []
    for perfStat in perfStats:
        currentValues.append(float(perfStat.value))
    return currentValues
"""

# Fake driver importing ``perf_notes`` like upstream ``testlib.py``
# does, tabulating AFTER verdicts are known but BEFORE writing
# outputs (the d3/d4 shape).  ``STATS`` is formatted in.
FAKE_DRIVER = """\
import sys
import perf_notes

STATS = [{stats}]

def main(argv):
    junit = argv[argv.index("--junit") + 1]
    summary = argv[argv.index("--summary-file") + 1]
    perf_stats = [perf_notes.PerfStat(v) for v in STATS]
    values = perf_notes.get_commit_metric(perf_stats)
    print("VALUES=%r" % (values,))
    with open(junit, "w", encoding="utf-8") as fh:
        fh.write('<?xml version="1.0" encoding="UTF-8"?>\\n'
                 '<testsuite name="fake" tests="1" failures="0" errors="0">\\n'
                 '  <testcase classname="perf" name="T1(normal)"/>\\n'
                 '</testsuite>\\n')
    with open(summary, "w", encoding="utf-8") as fh:
        fh.write("All 1 tests passed\\n")
    return 0

sys.exit(main(sys.argv))
"""

# Same crash shape under a module name the hook must NOT touch.
FAKE_OTHER_MOD = FAKE_PERF_NOTES

FAKE_DRIVER_OTHER_MOD = """\
import sys
import other_mod

def main(argv):
    junit = argv[argv.index("--junit") + 1]
    summary = argv[argv.index("--summary-file") + 1]
    values = other_mod.get_commit_metric(
        [other_mod.PerfStat('None')])
    print("VALUES=%r" % (values,))
    with open(junit, "w", encoding="utf-8") as fh:
        fh.write('<?xml version="1.0" encoding="UTF-8"?>\\n'
                 '<testsuite name="fake" tests="1" failures="0" errors="0">\\n'
                 '  <testcase classname="perf" name="T1(normal)"/>\\n'
                 '</testsuite>\\n')
    with open(summary, "w", encoding="utf-8") as fh:
        fh.write("All 1 tests passed\\n")
    return 0

sys.exit(main(sys.argv))
"""

NONE_STATS = "'None', None, '1.5', '2.25'"
BAD_STATS = "'1.5', 'bad-num'"


class _stat:
    def __init__(self, value):
        self.value = value


def _mk_args(junit, summary):
    from types import SimpleNamespace as _SimpleNamespace
    return _SimpleNamespace(junit=junit, summary_file=summary)


class PerfNoneTransportRegressionTest(_unittest.TestCase):
    """Regression: the d3/d4 ``perf_notes`` crash shape survives."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def _write_tree(self, tmp, driver_text, notes_text=None,
                    mod_name="perf_notes"):
        tmp = _Path(tmp)
        (tmp / "runtests.py").write_text(driver_text, encoding="utf-8")
        (tmp / (mod_name + ".py")).write_text(
            notes_text if notes_text is not None else FAKE_PERF_NOTES,
            encoding="utf-8")
        return str(tmp / "runtests.py")

    def test_direct_launch_dies_with_value_error_and_no_outputs(self):
        # Failing-first: the unguarded tree dies exactly like d3
        # job-1592 / d4 job-1610 (ValueError over 'None', rc=1,
        # before writing).
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            fake = self._write_tree(
                tmp, FAKE_DRIVER.format(stats=NONE_STATS))
            junit = str(_Path(tmp) / "junit.xml")
            summary = str(_Path(tmp) / "summary.txt")
            proc = _subprocess.run(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ValueError", proc.stderr)
            self.assertIn("'None'", proc.stderr)
            self.assertFalse(runner._is_usable_junit(junit))
            self.assertFalse(runner._is_usable_summary(summary))

    def test_transport_completes_and_writes_real_outputs(self):
        # The fix: the same tree through the inline transport
        # completes (rc=0) with real (non-fallback) junit.xml +
        # summary.txt; the None/'None' stats contribute no value
        # while honest floats are tabulated exactly.
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            fake = self._write_tree(
                tmp, FAKE_DRIVER.format(stats=NONE_STATS))
            junit = str(_Path(tmp) / "junit.xml")
            summary = str(_Path(tmp) / "summary.txt")
            launch = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary])
            proc = _subprocess.run(launch, capture_output=True,
                                   text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("VALUES=[1.5, 2.25]", proc.stdout)
            root = _ET.fromstring(_Path(junit).read_bytes())
            self.assertEqual(root.tag, "testsuite")
            self.assertEqual(len(list(root.iter("testcase"))), 1)
            self.assertFalse(list(root.iter("error")))
            self.assertIn("All 1 tests passed",
                          _Path(summary).read_text(encoding="utf-8"))
            self.assertEqual(runner.ensure_driver_outputs(
                _mk_args(junit, summary), 0), 0)


class PerfNoneTransportPositiveTest(_unittest.TestCase):
    """Positive (+): the hook guards exactly the crash shape."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def test_guard_pair_is_single_sourced(self):
        # The documented pairs are the pairs the transport runs (no
        # drift between docs and behavior), and the transport
        # compiles standalone.
        runner = self.runner
        self.assertIn(runner.PERF_NOTES_NONE_GUARD_PATTERN,
                      runner.DRIVER_RUNNER_CODE)
        self.assertIn(runner.PERF_NOTES_NONE_GUARD_REPLACEMENT,
                      runner.DRIVER_RUNNER_CODE)
        self.assertIn(runner.PERF_NOTES_NONEMPTY_BASELINE_PATTERN,
                      runner.DRIVER_RUNNER_CODE)
        self.assertIn(runner.PERF_NOTES_NONEMPTY_BASELINE_REPLACEMENT,
                      runner.DRIVER_RUNNER_CODE)
        compile(runner.DRIVER_RUNNER_CODE, "<driver-runner>", "exec")
        # The pre-existing job-0119 pair is still the pair the
        # transport runs (re.sub preservation).
        self.assertIn(runner.DRIVER_NONE_GUARD_PATTERN,
                      runner.DRIVER_RUNNER_CODE)
        self.assertIn(runner.DRIVER_NONE_GUARD_REPLACEMENT,
                      runner.DRIVER_RUNNER_CODE)

    def test_nonempty_baseline_guard_prevents_zero_division(self):
        # d4 job-1641 / d5 job-1642 regression + / - legs:
        # 1. Exact upstream perf_notes.py:581-601 shape with ONLY 'None'
        #    for key 'T_none' (so currentValues stays []) and honest
        #    values for key 'T_ok'.
        # 2. Direct launch raises ValueError; ONLY the None-append guard
        #    without PERF_NOTES_NONEMPTY_BASELINE raises ZeroDivisionError;
        #    full transport succeeds (rc=0), returns None baseline for
        #    'T_none' (no bogus 0.0), and returns honest average for 'T_ok'.
        # 3. Real empty-denominator bugs elsewhere in perf_notes remain
        #    unguarded (fail closed with ZeroDivisionError).
        runner = self.runner
        upstream_shape_notes = (
            "class PerfStat:\n"
            "    def __init__(self, env, name, way, metric, value):\n"
            "        self.test_env = env\n"
            "        self.test = name\n"
            "        self.way = way\n"
            "        self.metric = metric\n"
            "        self.value = value\n\n"
            "def get_commit_metric(stats, wanted_key):\n"
            "    values_by_cache_key_b = {}\n"
            "    for perfStat in stats:\n"
            "        currentCacheKey = (perfStat.test_env, perfStat.test, perfStat.metric, perfStat.way)\n"
            "        currentValues = values_by_cache_key_b.setdefault(currentCacheKey, [])\n"
            "        currentValues.append(float(perfStat.value))\n"
            "    baseline_by_cache_key_b = {}\n"
            "    for currentCacheKey, currentValues in values_by_cache_key_b.items():\n"
            "        baseline_by_cache_key_b[currentCacheKey] = PerfStat(\n"
            "            currentCacheKey[0], currentCacheKey[1], currentCacheKey[3], currentCacheKey[2],\n"
            "            sum(currentValues) / len(currentValues))\n"
            "    return baseline_by_cache_key_b.get(wanted_key)\n"
            "\n"
            "def unrelated_div(xs):\n"
            "    return sum(xs) / len(xs)\n"
        )
        driver = (
            "import sys\n"
            "import perf_notes\n"
            "stats = [\n"
            "    perf_notes.PerfStat('e', 'T_none', 'normal', 'bytes', 'None'),\n"
            "    perf_notes.PerfStat('e', 'T_none', 'normal', 'bytes', None),\n"
            "    perf_notes.PerfStat('e', 'T_ok', 'normal', 'bytes', '10.0'),\n"
            "    perf_notes.PerfStat('e', 'T_ok', 'normal', 'bytes', '20.0'),\n"
            "]\n"
            "none_res = perf_notes.get_commit_metric(stats, ('e', 'T_none', 'bytes', 'normal'))\n"
            "ok_res = perf_notes.get_commit_metric(stats, ('e', 'T_ok', 'bytes', 'normal'))\n"
            "print('NONE_RES=%r OK_VAL=%r' % (none_res, ok_res.value if ok_res else None))\n"
            "if '--trigger-unrelated' in sys.argv:\n"
            "    perf_notes.unrelated_div([])\n"
            "junit = sys.argv[sys.argv.index('--junit') + 1]\n"
            "summary = sys.argv[sys.argv.index('--summary-file') + 1]\n"
            "with open(junit, 'w', encoding='utf-8') as fh:\n"
            "    fh.write('<?xml version=\"1.0\" encoding=\"UTF-8\"?>\\n'\n"
            "             '<testsuite name=\"fake\" tests=\"1\" failures=\"0\" errors=\"0\">\\n'\n"
            "             '  <testcase classname=\"perf\" name=\"T1(normal)\"/>\\n'\n"
            "             '</testsuite>\\n')\n"
            "with open(summary, 'w', encoding='utf-8') as fh:\n"
            "    fh.write('All 1 tests passed\\n')\n"
        )
        with _tempfile.TemporaryDirectory() as tmp:
            tmp = _Path(tmp)
            (tmp / "runtests.py").write_text(driver, encoding="utf-8")
            (tmp / "perf_notes.py").write_text(upstream_shape_notes, encoding="utf-8")
            fake = str(tmp / "runtests.py")
            junit = str(tmp / "junit.xml")
            summary = str(tmp / "summary.txt")

            # Positive + Regression: full transport finishes rc=0, T_none -> None, T_ok -> 15.0
            launch = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary])
            proc = _subprocess.run(launch, capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("NONE_RES=None OK_VAL=15.0", proc.stdout)
            self.assertTrue(runner._is_usable_junit(junit))

            # Negative: unrelated ZeroDivisionError is NOT masked
            launch_bad = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary, "--trigger-unrelated"])
            proc_bad = _subprocess.run(launch_bad, capture_output=True, text=True, timeout=120)
            self.assertNotEqual(proc_bad.returncode, 0)
            self.assertIn("ZeroDivisionError", proc_bad.stderr)

            # Negative control (proves job-1641/1642 guard is load-bearing):
            # Applying ONLY PERF_NOTES_NONE_GUARD without PERF_NOTES_NONEMPTY_BASELINE crashes.
            half_patched = _re.sub(
                runner.PERF_NOTES_NONE_GUARD_PATTERN,
                runner.PERF_NOTES_NONE_GUARD_REPLACEMENT,
                upstream_shape_notes,
                flags=_re.M,
            )
            (tmp / "perf_notes.py").write_text(half_patched, encoding="utf-8")
            direct = _subprocess.run(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(direct.returncode, 0)
            self.assertIn("ZeroDivisionError", direct.stderr)

    def test_non_matching_statements_untouched(self):
        # The guard only touches ``<list>.append(float(<e>.value))``:
        # bare float() calls, other append shapes, and other
        # attribute names pass through verbatim.
        runner = self.runner
        text = ("y = float(count)\n"
                "z = float(x.other)\n"
                "ys.append(x)\n"
                "ys.append(float(x))\n"
                "y = float(z.value)\n")
        self.assertEqual(
            _re.sub(runner.PERF_NOTES_NONE_GUARD_PATTERN,
                    runner.PERF_NOTES_NONE_GUARD_REPLACEMENT,
                    text, flags=_re.M), text)

    def test_crash_line_guards_both_none_spellings(self):
        # Both the ``None`` singleton and the ``'None'`` string skip
        # the append; honest values still append exactly.
        runner = self.runner
        line = "    currentValues.append(float(perfStat.value))\n"
        guarded = _re.sub(runner.PERF_NOTES_NONE_GUARD_PATTERN,
                          runner.PERF_NOTES_NONE_GUARD_REPLACEMENT,
                          line, flags=_re.M)
        self.assertTrue(
            guarded.startswith(
                "    if perfStat.value not in (None, 'None'): "
                "currentValues.append(float(perfStat.value))"),
            guarded)
        # ``exec`` needs top-level statements: the guard preserves
        # the indent group, so dedent only for execution.
        for value, want in ((None, []), ("None", []),
                            ("1.5", [1.5]), ("0", [0.0])):
            ns = {"perfStat": _stat(value), "currentValues": []}
            exec(compile(guarded.lstrip(), "<guard>", "exec"),  # noqa: S102
                 ns)
            self.assertEqual(ns["currentValues"], want,
                             "value=%r" % (value,))

    def test_no_builtin_float_monkeypatch(self):
        # The transport never touches ``builtins.float`` globally:
        # the guard is purely a source-level statement skip.
        self.assertNotIn("builtins", self.runner.DRIVER_RUNNER_CODE)


class PerfNoneTransportNegativeTest(_unittest.TestCase):
    """Negative (-): real corruption still fails closed."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def test_corrupt_stat_still_raises_value_error(self):
        # ``'bad-num'`` is not a missing stat: the transport must
        # surface the exact upstream ``ValueError`` (rc=1, no usable
        # outputs) rather than silently skipping it.
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            tmp = _Path(tmp)
            (tmp / "runtests.py").write_text(
                FAKE_DRIVER.format(stats=BAD_STATS), encoding="utf-8")
            (tmp / "perf_notes.py").write_text(FAKE_PERF_NOTES,
                                               encoding="utf-8")
            fake = str(tmp / "runtests.py")
            junit = str(tmp / "junit.xml")
            summary = str(tmp / "summary.txt")
            launch = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary])
            proc = _subprocess.run(launch, capture_output=True,
                                   text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ValueError", proc.stderr)
            self.assertIn("bad-num", proc.stderr)
            self.assertFalse(runner._is_usable_junit(junit))
            self.assertFalse(runner._is_usable_summary(summary))

    def test_hook_scoped_to_perf_notes_module(self):
        # The same crash shape under another module name is NOT
        # patched: the hook fires for ``perf_notes`` only, so the
        # ``other_mod`` tree still raises through the transport.
        runner = self.runner
        with _tempfile.TemporaryDirectory() as tmp:
            tmp = _Path(tmp)
            (tmp / "runtests.py").write_text(FAKE_DRIVER_OTHER_MOD,
                                             encoding="utf-8")
            (tmp / "other_mod.py").write_text(FAKE_OTHER_MOD,
                                              encoding="utf-8")
            fake = str(tmp / "runtests.py")
            junit = str(tmp / "junit.xml")
            summary = str(tmp / "summary.txt")
            launch = runner.build_driver_launch_argv(
                [_sys.executable, "-B", "-u", fake,
                 "--junit", junit, "--summary-file", summary])
            proc = _subprocess.run(launch, capture_output=True,
                                   text=True, timeout=120)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ValueError", proc.stderr)


if __name__ == "__main__":
    _unittest.main()
