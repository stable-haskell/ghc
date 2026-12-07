# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w183 multimod/multiunit always-flags isolation.

The ``temurin-jar/normal`` pixel run fails its ``multimod_compile`` /
``multiunit_compile`` tests: upstream ``multimod_compile`` compiles
several modules in one driver invocation under its own ``-i`` search
paths, ``multiunit_compile`` schedules several home units under its
own unit-identity flags, and each test's artifacts land in that test's
directory (``-outputdir`` / ``-odir`` / ``-hidir`` chosen per test by
the testlib).  The runner's shared ``ghc_compiler_always_flags``
channel (``--always-flags`` plus ``$EXTRA_HC_OPTS`` plus the
repo-level opt flag) is prepended to EVERY test compile, so a
per-invocation token there corrupts the whole lane: a global ``-i``
rewrites module resolution for every multimod test, a global ``-j``
oversubscribes (and reorders) the unit schedule the driver already
parallelises via ``--threads``, a global unit-identity token
re-identifies every multiunit build, and a global output-dir token
funnels every parallel test's artifacts into one shared directory.

Defect: :func:`build_argv` embedded ``args.always_flags`` verbatim
with no isolation check, so any of those tokens rode silently into
every ``multimod_compile`` / ``multiunit_compile`` invocation on the
``jvm`` / ``temurin-jar`` / ``graal-jar`` lanes.

Fix (runner-only, zero adapter/runner-driver changes, zero new product
flags): :func:`validate_always_flags_for_multimod` refuses the
``-i`` / ``-j`` / unit-identity / output-dir families fail-closed
naming the lane, wired into :func:`build_argv` so both the driver
``-e`` channel and the ``TEST_HC_OPTS`` bundle (same
``args.always_flags``) stay clean.  Everything else rides verbatim:
no silent rewrite, no dropped token.

Scope: this lane stages no ``docs/`` pixel store, so no store row
counts are read here; the regression leg is the old-code-accepts /
new-code-refuses pair.  No oracle, threshold, golden, or existing pin
is touched: every previously-valid channel still embeds
byte-identically.
"""

import importlib.util
import subprocess
import sys
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
RUNNER_PATH = SCRIPTS / "run_upstream_runtests.py"

# Exact pickaxe marker for :func:`_head_source`: the validator this fix
# adds.  It never appears in the pre-fix runner, and the ``git log -S``
# below is path-limited to the runner so this file's own citations of
# the name cannot affect the pickaxe.
MARKER = "validate_always_flags_for_multimod"

# Corrupting spellings: refused naming the lane after the fix, embedded
# verbatim (silently accepted) before it.
SEARCH_PATH_CHANNELS = (
    "-isrc",
    "-i src",
    "-i",
)
PARALLEL_CHANNELS = (
    "-j",
    "-j4",
    "-j 4",
)
UNIT_CHANNELS = (
    "-unit-id foo-1.0",
    "-unit-id=foo-1.0",
    "-this-unit-id main",
    "-this-unit-id=main",
    "-unit u",
    "-instantiated-with S=s-1.0",
    "-instantiated-with=S=s-1.0",
    "--unit u",
    "--unit-id=x",
)
OUTPUT_DIR_CHANNELS = (
    "-odir od",
    "-odir=od",
    "-odirobj",
    "-hidir hd",
    "-hidir=hd",
    "-outputdir od",
    "-outputdir=od",
    "-outputdir=.",
    "-o prog",
    "-oprog",
    "-ohi M.hi",
    "-stubdir s",
    "-dumpdir d",
    "-dynodir o",
    "-dynohi h",
)
CORRUPTING_CHANNELS = (
    SEARCH_PATH_CHANNELS + PARALLEL_CHANNELS
    + UNIT_CHANNELS + OUTPUT_DIR_CHANNELS
)


def _load(name, path):
    key = "_w183_multimod_" + name
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


def _current_runner():
    return _load("runner", RUNNER_PATH)


def _head_source():
    """Pre-change runner source for the failing-first comparison.

    Resolves the parent commit before this lane's marker
    (``git log --reverse --format=%P -S <marker>``, first line) so
    the comparison never pins bare ``HEAD:`` once later commits
    land; falls back to ``HEAD`` while the fix is still uncommitted.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", MARKER, "--",
             "scripts/run_upstream_runtests.py"],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git unavailable: %s" % exc)
    if proc.returncode != 0:
        raise unittest.SkipTest("git log failed: %s"
                                % ((proc.stderr or proc.stdout or "").strip()))
    lines = [(line or "").strip().split()
             for line in (proc.stdout or "").splitlines()]
    lines = [words for words in lines if words]
    parent = lines[0] if lines else []
    rev = parent[0] if parent else "HEAD"
    try:
        blob = subprocess.run(
            ["git", "show",
             "%s:scripts/run_upstream_runtests.py" % rev],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git show unavailable: %s" % exc)
    if blob.returncode != 0 or not blob.stdout:
        raise unittest.SkipTest("no pre-change runner at %s" % rev)
    key = "_w183_multimod_head_runner"
    spec = importlib.util.spec_from_file_location(key, RUNNER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    exec(compile(blob.stdout, str(RUNNER_PATH), "exec"), mod.__dict__)
    return mod


def _facts():
    return {
        "platform": "aarch64-apple-darwin", "os": "darwin",
        "arch": "aarch64", "wordsize": "64",
        "windows": False, "darwin": True,
        "have_ncg": True, "have_interp": True,
        "unregisterised": False, "have_rts_linker": True,
        "ghc_dynamic": False, "compiler_profiled": False,
        "compiler_debugged": False, "debug_rts": False,
        "threaded_rts": True, "dynamic_rts": False,
        "target_has_smp": True, "tables_next_to_code": True,
        "leading_underscore": True,
        "libdir": "/tmp/fake-lib", "stage": "2",
    }


def _tools():
    return {
        "target_wrapper": "", "test_hc": "/tmp/fake-hc",
        "ghc_pkg": "/tmp/fake-ghc-pkg", "haddock": "",
        "hp2ps": "", "hpc": "", "gs": "",
        "timeout_prog": "/tmp/fake-timeout",
        "have_fast_bignum": False, "have_gdb": False,
        "have_readelf": False, "cross": False,
    }


def _args(always_flags=""):
    return SimpleNamespace(
        ghc_src="/tmp/fake-ghc-src", top=None, rootdir=[],
        only=[], python="python3", way="normal", threads=8,
        junit="/tmp/j.xml", summary_file="/tmp/s.txt",
        config_file="/tmp/fake-config", always_flags=always_flags,
        timeout=None, speed=None, local=False, hc="/tmp/fake-hc")


def _channel_payload(argv):
    """The embedded ``ghc_compiler_always_flags`` payload, or ``None``."""
    for i, token in enumerate(argv):
        if token == "-e" and i + 1 < len(argv):
            payload = argv[i + 1]
            if payload.startswith("ghc_compiler_always_flags="):
                return payload.split("=", 1)[1]
    return None


class MultimodIsolationRegressionTest(unittest.TestCase):
    """Regression: the old code accepted corrupting shared channels."""

    def test_validator_absent_before_fix(self):
        old = _head_source()
        self.assertFalse(hasattr(old, MARKER))

    def test_corrupting_channels_embedded_verbatim_before_fix(self):
        # Failing-first reproducer: before the fix every corrupting
        # channel rode silently into the driver argv.
        old = _head_source()
        for channel in CORRUPTING_CHANNELS:
            with self.subTest(channel=channel):
                argv = old.build_argv(_args(channel), _facts(), _tools())
                payload = _channel_payload(argv)
                self.assertIsNotNone(payload)
                self.assertIn(channel.split()[0].split("=")[0], payload)

    def test_marker_introduced_by_this_lane(self):
        runner = _current_runner()
        self.assertTrue(hasattr(runner, MARKER))
        self.assertTrue(callable(runner.validate_always_flags_for_multimod))


class MultimodIsolationPositiveTest(unittest.TestCase):
    """Positive (+): valid shared channels ride verbatim in every shape."""

    def test_valid_channels_pass_through_identical(self):
        runner = _current_runner()
        valid = [
            "",
            runner.DEFAULT_COMPILER_ALWAYS_FLAGS,
            runner.TEST_MK_CANONICAL_FLAGS,
            runner.DEFAULT_COMPILER_ALWAYS_FLAGS + " -O1",
            runner.DEFAULT_COMPILER_ALWAYS_FLAGS + " -O2",
            "-pgmL/tmp/fake-lib/../bin/unlit",
            "-optc-D_GNU_SOURCE -optP-include -I/tmp/inc",
            "-Werror=compat -Wno-error=xx -w",
            "-dcore-lint -dsuppress-uniques -ddump-rn",
        ]
        for channel in valid:
            with self.subTest(channel=channel[:40]):
                self.assertEqual(
                    runner.validate_always_flags_for_multimod(channel),
                    channel)

    def test_build_argv_embeds_valid_channel_byte_identical(self):
        runner = _current_runner()
        channel = runner.DEFAULT_COMPILER_ALWAYS_FLAGS + " -O1"
        argv = runner.build_argv(_args(channel), _facts(), _tools())
        self.assertIn(
            "ghc_compiler_always_flags=%r" % channel,
            " ".join(argv))

    def test_way_threads_and_local_passthrough_unchanged(self):
        # Characterization: --way / --threads / per-test working
        # directory wiring is untouched by the isolation check.
        runner = _current_runner()
        argv = runner.build_argv(_args(""), _facts(), _tools())
        self.assertIn("--way", argv)
        self.assertEqual(argv[argv.index("--way") + 1], "normal")
        self.assertEqual(argv[argv.index("--threads") + 1], "8")
        self.assertIn("-e", argv)
        self.assertIn("config.local=False", argv)
        local = _args("")
        local.local = True
        self.assertIn(
            "config.local=True",
            runner.build_argv(local, _facts(), _tools()))

    def test_opt_phase_family_never_confused_with_output(self):
        # ``-opt*`` phase options share the ``-o`` prefix but are not
        # outputs: they keep riding.
        runner = _current_runner()
        channel = "-optc-Dfoo -optP-include -optl-Wl,-x -optsomething"
        self.assertEqual(
            runner.validate_always_flags_for_multimod(channel), channel)


class MultimodIsolationNegativeTest(unittest.TestCase):
    """Negative (-): corrupting channels refuse closed, never rewritten."""

    def test_corrupting_channels_refused_by_validator(self):
        runner = _current_runner()
        for channel in CORRUPTING_CHANNELS:
            with self.subTest(channel=channel):
                with self.assertRaises(SystemExit):
                    runner.validate_always_flags_for_multimod(channel)

    def test_corrupting_channels_refused_by_build_argv(self):
        # The driver argv choke point fails closed too: nothing
        # corrupting reaches ``-e ghc_compiler_always_flags=``.
        runner = _current_runner()
        for channel in CORRUPTING_CHANNELS:
            with self.subTest(channel=channel):
                with self.assertRaises(SystemExit):
                    runner.build_argv(_args(channel), _facts(), _tools())

    def test_refusal_names_the_multimod_lane(self):
        runner = _current_runner()
        seen = set()
        for channel in ("-isrc", "-j4", "-unit-id foo",
                        "-outputdir=.", "-odir od"):
            with self.subTest(channel=channel):
                try:
                    runner.validate_always_flags_for_multimod(channel)
                    self.fail("expected SystemExit")
                except SystemExit as exc:
                    message = str(exc)
                self.assertTrue(
                    "multimod_compile" in message
                    or "multiunit_compile" in message,
                    "lane unnamed in %r" % message)
                for lane in ("multimod_compile", "multiunit_compile"):
                    if lane in message:
                        seen.add(lane)
        # Across the families both lanes are named: search-path and
        # output-dir refusals name multimod_compile, parallelism and
        # unit-identity refusals name multiunit_compile.
        self.assertEqual(seen, {"multimod_compile", "multiunit_compile"})

    def test_malformed_and_nonstring_channels_refused(self):
        runner = _current_runner()
        for channel in ('-dcore-lint "unbalanced', "-O1 'half"):
            with self.subTest(channel=channel):
                with self.assertRaises(SystemExit):
                    runner.validate_always_flags_for_multimod(channel)
        # Unset (``parse_args`` default; ``main`` composes the real
        # channel later) is preserved verbatim, exactly as before.
        self.assertIsNone(runner.validate_always_flags_for_multimod(None))
        for channel in (["-O1"], b"-O1", 42):
            with self.subTest(channel=repr(channel)):
                with self.assertRaises(SystemExit):
                    runner.validate_always_flags_for_multimod(channel)

    def test_no_silent_rewrite_or_drop(self):
        # The validator is total: it returns the input identical or
        # raises; a corrupting token is never stripped leaving a
        # partially-forwarded channel behind.
        runner = _current_runner()
        for channel in ("-dcore-lint -O1", "", "-optc -Iinc"):
            with self.subTest(channel=channel):
                self.assertEqual(
                    runner.validate_always_flags_for_multimod(channel),
                    channel)
        for channel in CORRUPTING_CHANNELS:
            with self.subTest(channel=channel):
                with self.assertRaises(SystemExit):
                    runner.validate_always_flags_for_multimod(
                        "-dcore-lint " + channel + " -O1")


if __name__ == "__main__":
    unittest.main()
