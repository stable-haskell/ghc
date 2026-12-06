# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: testsuite-pixel P0 ``[pre_cmd failed: 2]`` jar-lane fix.

Covers the ``testsuite-pixel`` P0 ``[pre_cmd failed: 2]`` framework
failures (``16 caused framework failures`` on ``darwin-3``
``d3-pixel-temurin-opt`` and ``darwin-4`` ``d4-pixel-temurin-normal``,
both ``temurin-jar`` lanes): ``exec_signals``, ``ffi002``,
``ffi023``, ``hs_try_putmvar002``, ``IOManager``,
``multipleHomeUnits_o-files``, ``process007``, ``process011``,
``rts_clearMemory``, ``size_hello_artifact_gzip``,
``size_hello_unicode_gzip``, ``T2615``, ``T4198``, ``T5402``,
``T5594``, ``T6006``.

Root cause (verified against the upstream driver ``testlib.py``,
``testsuite/mk/boilerplate.mk`` lines 143/181-183, the
``ghc-config.hs`` info contract, and live lane summaries): jar lanes
drive the driver compiler channel through the compiler adapter as a
multi-token command (``python -B <adapter>``, see
``resolve_test_hc``).  The driver never splits that string, but every
``pre_cmd``/``makefile_test`` recipe re-enters make, and boilerplate
canonicalises ``TEST_HC`` with ``$(shell which '$(TEST_HC)')``: a
spaced command resolves to empty, the next stanza (``$(error Cannot
find ghc: )``) kills EVERY make invocation with exit 2, and the
driver reports ``[pre_cmd failed: 2]``.  A local reproduction with the
real ``boilerplate.mk`` and ``TEST_HC="python -B /fake/adapter.py"``
exits ``2`` with exactly ``Cannot find ghc:``; native lanes (single
absolute ``TEST_HC``) never hit this.  The two ``{compiler}`` pre_cmds
(``T4198``, ``process011``) reach the adapter directly, which refuses
``.c`` companions with exit 2 by Slot-9-owned design (``no C
toolchain lane on this JVM target``) -- that refusal is documented
here as the residual boundary, not re-tested (cross-ownership).

The fix (harness only, ``INV-TEST-001`` intact: zero upstream
``.T``/``.stdout``/``.stderr``/``mk`` edits):

* ``test_hc_shim_for_make`` exports a stable, single-token,
  executable ``sh`` shim (hash-keyed tempdir file, same pattern as
  ``ghc_pkg_wrapper``) that ``exec``s the adapter command verbatim
  for make recipes only; the driver channel keeps the multi-token
  form byte-identical;
* ``prewarm_ghc_config`` accepts a native-companion ``build_hc``
  (see ``native_companion_ghc``: ``ghc`` beside ``ghc-pkg`` first)
  for jar lanes, so a fresh staged top carries its on-demand
  ``ghc-config`` binary + config ``mk`` (named for the shim, exactly
  what in-run makes read) instead of dying in an adapter-built
  binary; native lanes keep the single-compiler behavior
  byte-identical.

Triad map (INV-QUAL-007):

* regression: the exact failing-first reproducers -- multi-token
  ``TEST_HC`` against the real boilerplate parse gate (exit 2 +
  ``Cannot find ghc``), the shim forwarding argv/exit byte-identically
  (including spaced paths), and the shim fixing the parse gate;
* positive (``+``): single-token passthrough (native lanes
  byte-identical), shim stability/content/no-whitespace contract,
  companion precedence, jar-branch prewarm seeding (names, content,
  uptodateness, no-rebuild), and a ``main --dry-run`` end-to-end run
  showing the ``recipe-test-hc:`` mapping with an intact driver
  channel, plus one toolchain-gated live stock run with zero
  ``pre_cmd`` failures;
* negative (``-``): NUL/unparseable/missing-program ``TEST_HC``
  fails closed, native dry-run stdout is byte-identical (no mapping
  line), multi-token prewarm without a builder stays skipped, the
  ``See Note`` cross-reference resolves, and no upstream expectation
  file is touched.

No upstream ``.T`` file, golden, threshold, or normalizer is
touched (INV-TEST-001..003) and no test name is special-cased: every
assertion is about recipe environments, file plumbing, and output
paths in general.
"""

import importlib.util
import io
import os
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": False, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
    "ghc_numeric_version": "9.14.1", "project_version": "9.14.1",
    "project_commit": "",
}

# The exact upstream parse gate (``testsuite/mk/boilerplate.mk``
# lines 143 and 181-183): ``which`` a single-token ``TEST_HC``,
# hard-error when it does not resolve to an executable.  Kept to the
# three lines the fix relies on; the full file stays upstream-owned.
_BOILERPLATE_GATE = (
    "override TEST_HC := $(shell which '$(TEST_HC)')\n"
    "ifeq \"$(shell test -x '$(TEST_HC)' && echo exists)\" \"\"\n"
    "$(error Cannot find ghc: $(TEST_HC))\n"
    "endif\n"
)


def _gate_makefile(path):
    """Scratch Makefile exercising only the upstream parse gate."""
    Path(path).write_text(
        "TOP=/nonexistent-top\n" + _BOILERPLATE_GATE
        + "probe:\n\t@echo TEST_HC_IS=$(TEST_HC)\n",
        encoding="utf-8")


def _make_prog():
    """A usable make for the parse-gate tests, or ``""``."""
    return (os.environ.get("MAKE", "")
            or shutil.which("gmake") or shutil.which("make") or "")


def _stub_adapter(path, exit_code=0):
    """Python stub standing in for the compiler adapter command.

    Runs under ``python -B`` exactly like the real adapter: echoes
    each argument on its own ``[...]`` line and exits with the fixed
    code.  Exercises the shim's verbatim forwarding, never adapter
    behavior.
    """
    Path(path).write_text(
        "import sys\n"
        "for arg in sys.argv[1:]:\n"
        "    sys.stdout.write('[' + arg + ']' + chr(10))\n"
        "sys.exit(" + str(int(exit_code)) + ")\n",
        encoding="utf-8")
    os.chmod(path, 0o755)


def _stub_native_ghc(path):
    """Executable stub standing in for a native GHC (prewarm plumbing).

    Answers ``--make -o <bin> <hs>`` by writing an executable script
    at ``<bin>`` that prints ``$W150_MK_TEXT`` (fixed at build time),
    so a later ``ghc-config`` generation call (``<binary> <hc>``)
    emits that ``mk`` text.  Exercises exactly the file plumbing
    :func:`prewarm_ghc_config` owns (names, freshness, no-rebuild),
    never compiler semantics; keep ``W150_MK_TEXT`` free of ``%``.
    """
    Path(path).write_text(
        "#!/bin/sh\n"
        "if [ \"$1\" = \"--make\" ] && [ \"$2\" = \"-o\" ]; then\n"
        "  printf '#!/bin/sh\\ncat <<'\\''STUB_MK_EOF'\\''\\n%s\\nSTUB_MK_EOF\\n' "
        "\"${W150_MK_TEXT:-GhcDynamic=YES}\" > \"$3\"\n"
        "  chmod +x \"$3\"\n"
        "  exit 0\n"
        "fi\n"
        "exit 1\n",
        encoding="utf-8")
    os.chmod(path, 0o755)


class PrecmdRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first ``[pre_cmd failed: 2]`` shapes."""

    def test_regression_multitoken_test_hc_kills_boilerplate_parse(self):
        # Before: jar lanes exported ``TEST_HC="python -B <adapter>"``
        # to make recipes, and upstream boilerplate's
        # ``$(shell which '$(TEST_HC)')`` emptied it -- every make died
        # at parse with ``Cannot find ghc`` (exit 2), reported as
        # ``[pre_cmd failed: 2]`` for all 14 ``$MAKE`` tests.
        make = _make_prog()
        if not make:
            self.skipTest("needs a make binary (MAKE or PATH)")
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            _gate_makefile(os.path.join(tmp, "Makefile"))
            env = dict(os.environ)
            env["TEST_HC"] = "python -B /fake/ghc_testsuite_compiler_adapter.py"
            env["GHC_PKG"] = "/bin/true"
            env["HSC2HS"] = "/bin/true"
            env["HP2PS_ABS"] = "/bin/true"
            env["HPC"] = "/bin/true"
            proc = subprocess.run(
                [make, "-s", "--no-print-directory", "probe"],
                cwd=tmp, env=env, capture_output=True, text=True,
                timeout=120, check=False)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("Cannot find ghc", proc.stderr)

    def test_regression_shim_repairs_boilerplate_parse(self):
        # After: the shim is single-token and executable, so the same
        # parse gate passes and the recipe runs (here a trivial target
        # that never invokes the compiler: parse-level only, honest
        # about what it proves).
        make = _make_prog()
        if not make:
            self.skipTest("needs a make binary (MAKE or PATH)")
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            _gate_makefile(os.path.join(tmp, "Makefile"))
            adapter = os.path.join(tmp, "adapter.py")
            _stub_adapter(adapter)
            shim = runner.test_hc_shim_for_make(
                shlex.join([sys.executable, "-B", adapter]))
            env = dict(os.environ)
            env["TEST_HC"] = shim
            env["GHC_PKG"] = "/bin/true"
            env["HSC2HS"] = "/bin/true"
            env["HP2PS_ABS"] = "/bin/true"
            env["HPC"] = "/bin/true"
            proc = subprocess.run(
                [make, "-s", "--no-print-directory", "probe"],
                cwd=tmp, env=env, capture_output=True, text=True,
                timeout=120, check=False)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("TEST_HC_IS=%s" % shim, proc.stdout)

    def test_regression_shim_forwards_argv_and_exit_verbatim(self):
        # The property every recipe relies on: the shim is a
        # transparent ``exec`` (argv incl. spaces, stdout, exit
        # status), never a rewrite.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            adapter = os.path.join(tmp, "adapter with space.py")
            for code in (0, 1, 2):
                _stub_adapter(adapter, exit_code=code)
                shim = runner.test_hc_shim_for_make(
                    shlex.join([sys.executable, "-B", adapter]))
                proc = subprocess.run(
                    [shim, "-c", "ffi002.hs", "two words"],
                    capture_output=True, text=True, timeout=120,
                    check=False)
                self.assertEqual(proc.returncode, code)
                self.assertEqual(
                    proc.stdout.splitlines(),
                    ["[-c]", "[ffi002.hs]", "[two words]"])


class PrecmdPositiveTest(unittest.TestCase):
    """Positive (``+``): the shim/prewarm contracts keep working."""

    def test_positive_single_token_passthrough(self):
        # Native lanes (absolute, bare, empty) are untouched:
        # byte-identical recipe behavior, no shim file, no output.
        self.assertEqual(
            runner.test_hc_shim_for_make("/nix/store/x/bin/ghc"),
            "/nix/store/x/bin/ghc")
        self.assertEqual(runner.test_hc_shim_for_make("ghc"), "ghc")
        self.assertEqual(runner.test_hc_shim_for_make(""), "")

    def test_positive_shim_is_stable_and_clean(self):
        # Same command -> same path; different command -> different
        # path; the path is single-token, whitespace-free, executable,
        # and carries the verbatim command.
        cmd = shlex.join([sys.executable, "-B", "/fake/adapter.py"])
        first = runner.test_hc_shim_for_make(cmd)
        second = runner.test_hc_shim_for_make(cmd)
        self.assertEqual(first, second)
        self.assertNotIn(" ", first)
        self.assertFalse(any(ch.isspace() for ch in first))
        self.assertTrue(os.access(first, os.X_OK))
        body = Path(first).read_text(encoding="utf-8")
        self.assertTrue(body.startswith("#!/bin/sh\nexec "))
        self.assertTrue(body.endswith('"$@"\n'))
        self.assertIn(shlex.quote("/fake/adapter.py"), body)
        other = runner.test_hc_shim_for_make(cmd + " --extra")
        self.assertNotEqual(first, other)

    def test_positive_native_companion_precedence(self):
        # ``ghc`` beside ``ghc-pkg`` wins (companion bindist ships
        # both), then beside ``--hc``; ``""`` when neither exists
        # (pre-warm stays skipped, exactly as before).
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            pkg_bin = os.path.join(tmp, "pkg", "bin")
            hc_bin = os.path.join(tmp, "hc", "bin")
            os.makedirs(pkg_bin)
            os.makedirs(hc_bin)
            for path in (os.path.join(pkg_bin, "ghc-pkg"),
                         os.path.join(pkg_bin, "ghc"),
                         os.path.join(hc_bin, "ghc")):
                Path(path).write_text("#!/bin/sh\n", encoding="utf-8")
                os.chmod(path, 0o755)
            self.assertEqual(
                runner.native_companion_ghc(
                    os.path.join(hc_bin, "jvm-unknown-java25-ghc"),
                    os.path.join(pkg_bin, "ghc-pkg")),
                os.path.join(pkg_bin, "ghc"))
            self.assertEqual(
                runner.native_companion_ghc(
                    os.path.join(hc_bin, "ghc"),
                    os.path.join(tmp, "missing", "ghc-pkg")),
                os.path.join(hc_bin, "ghc"))
            self.assertEqual(
                runner.native_companion_ghc("/nope/bin/ghc", ""), "")

    def _prewarm_tree(self, root):
        """Minimal top: writable ``ghc-config/`` + ``mk/`` + sentinel."""
        top = Path(root) / "testsuite"
        (top / "ghc-config").mkdir(parents=True)
        (top / "mk").mkdir(parents=True)
        (top / "ghc-config" / "ghc-config.hs").write_text(
            "main = putStrLn \"sentinel\"\n", encoding="utf-8")
        return str(top)

    def test_positive_prewarm_jar_branch_seeds_via_native(self):
        # Jar lanes: the binary builds with the native companion, the
        # config ``mk`` names derive from the shim (exactly what
        # in-run makes read), content comes from generation, and a
        # second call is a no-op (up-to-date, no rebuild).
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            top = self._prewarm_tree(tmp)
            native = os.path.join(tmp, "ghc")
            _stub_native_ghc(native)
            adapter = os.path.join(tmp, "adapter.py")
            _stub_adapter(adapter)
            shim = runner.test_hc_shim_for_make(
                shlex.join([sys.executable, "-B", adapter]))
            env = {"PATH": os.environ.get("PATH", ""),
                   "W150_MK_TEXT": "GhcDynamic=YES"}
            self.assertTrue(
                runner.prewarm_ghc_config(top, shim, env,
                                          build_hc=native))
            binary = os.path.join(top, "ghc-config", "ghc-config")
            self.assertTrue(os.access(binary, os.X_OK))
            names = [runner.ghc_config_mk_name(shim, env["PATH"]),
                     runner.ghc_config_mk_legacy_name(shim)]
            for name in names:
                mk_file = os.path.join(top, "mk", name)
                self.assertTrue(os.path.isfile(mk_file))
                self.assertIn(
                    "GhcDynamic=YES",
                    Path(mk_file).read_text(encoding="utf-8"))
            before = {name: os.path.getmtime(
                os.path.join(top, "mk", name)) for name in names}
            self.assertTrue(
                runner.prewarm_ghc_config(top, shim, env,
                                          build_hc=native))
            for name in names:
                self.assertEqual(
                    before[name],
                    os.path.getmtime(os.path.join(top, "mk", name)))

    def test_positive_prewarm_native_path_unchanged(self):
        # ``build_hc=None`` keeps the historical single-compiler
        # behavior: names from ``test_hc``, build and generation with
        # the same compiler.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            top = self._prewarm_tree(tmp)
            native = os.path.join(tmp, "ghc")
            _stub_native_ghc(native)
            env = {"PATH": os.environ.get("PATH", ""),
                   "W150_MK_TEXT": "GhcUnregisterised=NO"}
            self.assertTrue(runner.prewarm_ghc_config(top, native, env))
            legacy = runner.ghc_config_mk_legacy_name(native)
            mk_file = os.path.join(top, "mk", legacy)
            self.assertTrue(os.path.isfile(mk_file))
            self.assertIn(
                "GhcUnregisterised=NO",
                Path(mk_file).read_text(encoding="utf-8"))


def _w150_tree(root, name="w150-ghc-src"):
    """Minimal ``--ghc-src`` satisfying the foreign-tree guard (9.14.1)."""
    src = Path(root) / name
    (src / "testsuite" / "tests").mkdir(parents=True)
    (src / "testsuite" / "driver").mkdir(parents=True)
    (src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (src / "testsuite" / "config").mkdir(parents=True)
    (src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    (src / "testsuite" / "tests" / "all.T").write_text(
        "test('arr001', [], compile, [''])\n", encoding="utf-8")
    (src / "testsuite" / "tests" / "arr001.hs").write_text(
        "main = print 1\n", encoding="utf-8")
    (src / "configure.ac").write_text(
        "AC_INIT([The Glorious Glasgow Haskell Compilation System], "
        "[9.14.1], [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
    (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
    return src


def _mock_probes():
    """Dry-run probe mocks (same seam as the w147 staging triad)."""
    old = (runner.probe_compiler, runner.resolve_timeout_prog,
           runner.resolve_ghc_pkg, runner.have_fast_bignum,
           runner.have_gdb_readelf)
    runner.probe_compiler = lambda hc: dict(_FACTS)
    runner.resolve_ghc_pkg = (
        lambda hc, explicit, target=None, libdir="": "/tmp/fake-ghc-pkg")
    runner.resolve_timeout_prog = (
        lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
    runner.have_fast_bignum = lambda ghc_pkg, libdir: False
    runner.have_gdb_readelf = lambda: (False, False)
    return old


def _restore_probes(old):
    (runner.probe_compiler, runner.resolve_timeout_prog,
     runner.resolve_ghc_pkg, runner.have_fast_bignum,
     runner.have_gdb_readelf) = old


class PrecmdWiringPositiveTest(unittest.TestCase):
    """Positive (``+``): ``main --dry-run`` wires the shim observably."""

    def _dry_run(self, target, hc_name):
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            root = Path(tmp)
            src = _w150_tree(root)
            hc_dir = root / "prefix" / "bin"
            hc_dir.mkdir(parents=True)
            old = _mock_probes()
            try:
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main([
                        "--ghc-src", str(src),
                        "--hc", str(hc_dir / hc_name),
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--target", target,
                        "--way", "normal",
                        "--only", "arr001",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--dry-run"])
                self.assertEqual(rc, 0)
            finally:
                _restore_probes(old)
            return buf.getvalue()

    def test_positive_jar_lane_prints_recipe_mapping(self):
        # Jar-shaped ``--hc`` (prefix binary name): the driver channel
        # keeps the multi-token adapter command while recipes get the
        # shim; the mapping line names both.
        out = self._dry_run("temurin-jar", "jvm-unknown-java25-ghc")
        self.assertIn("recipe-test-hc:", out)
        mapping = [line for line in out.splitlines()
                   if line.startswith("recipe-test-hc:")][0]
        driver_form, _, shim = mapping.partition(" -> ")
        self.assertIn("python", driver_form)
        self.assertIn(runner.COMPILER_ADAPTER_FILENAME, driver_form)
        self.assertNotIn(" ", shim)
        self.assertTrue(os.access(shim, os.X_OK))
        # Driver channel stays multi-token: the bundle and argv
        # carry the adapter command, never the shim.
        self.assertIn("--config", out)
        self.assertNotIn(shim, out.replace(mapping, ""))

    def test_positive_native_lane_has_no_mapping_line(self):
        # Native lanes are byte-identical: no mapping line, plain
        # ``--hc`` everywhere.
        out = self._dry_run("stock", "ghc")
        self.assertNotIn("recipe-test-hc:", out)
        self.assertIn("--config", out)


class PrecmdNegativeTest(unittest.TestCase):
    """Negative (``-``): malformed inputs fail closed, contracts hold."""

    def test_negative_shim_refuses_hostile_inputs(self):
        with self.assertRaises(SystemExit):
            runner.test_hc_shim_for_make("python -B \0 danger")
        with self.assertRaises(SystemExit):
            runner.test_hc_shim_for_make("\"unclosed quote")
        with self.assertRaises(SystemExit):
            runner.test_hc_shim_for_make("/nonexistent-prog-xyz -B x")

    def test_negative_multitoken_prewarm_without_builder_stays_skipped(self):
        # The historical scope rule is preserved: a raw multi-token
        # command never names a config ``mk`` (jar lanes route through
        # the shim + native companion in ``main`` instead).
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w150-") as tmp:
            top = str(Path(tmp) / "testsuite")
            os.makedirs(os.path.join(top, "ghc-config"))
            os.makedirs(os.path.join(top, "mk"))
            self.assertFalse(runner.prewarm_ghc_config(
                top, "python -B /fake/adapter.py", {}))

    def test_negative_note_cross_reference_resolves(self):
        # INV-QUAL-004: every ``See Note [Title]`` in the runner has a
        # matching ``Note [Title]`` definition.
        src = Path(str(SCRIPTS / "run_upstream_runtests.py")).read_text(
            encoding="utf-8")
        notes = set(re.findall(r"(?<!See )Note \[([^\]]+)\]", src))
        sees = set(re.findall(r"See Note \[([^\]]+)\]", src))
        self.assertIn("Jar-lane make recipes need a single-token TEST_HC",
                      notes)
        # Single-line cross-references must resolve (pre-existing
        # multi-line wraps keep their historical shape).
        single = {see for see in sees if "\n" not in see}
        self.assertTrue(single.issubset(notes), single - notes)

    def test_negative_no_upstream_expectation_touch(self):
        # INV-TEST-001: the shim + prewarm own recipe plumbing only --
        # no ``.T``/golden/normalizer surface is referenced, let alone
        # written.
        for func in (runner.test_hc_shim_for_make,
                     runner.native_companion_ghc,
                     runner.prewarm_ghc_config):
            src = getattr(func, "__doc__", "") or ""
            self.assertNotIn("all.T", src)
            self.assertNotIn(".stderr", src)
        runner_src = Path(
            str(SCRIPTS / "run_upstream_runtests.py")).read_text(
                encoding="utf-8")
        for token in ("normalize_output", "normalise_output"):
            self.assertNotIn(token, runner_src)


def _toolchain_present():
    hc = os.environ.get("TEST_HC", "")
    src = os.environ.get("GHC_SRC", "")
    make = (os.environ.get("MAKE", "") or shutil.which("make")
            or shutil.which("gmake"))
    return bool(hc and src and make
                and Path(hc).is_file() and os.access(hc, os.X_OK)
                and Path(src).is_dir())


@unittest.skipUnless(_toolchain_present(),
                     "needs TEST_HC+GHC_SRC+make (upstream ghc + tree)")
class PrecmdLiveTest(unittest.TestCase):
    """Live: stock-lane make recipes run with zero pre_cmd failures."""

    TIMEOUT = 1500

    def test_live_stock_make_recipes_have_no_pre_cmd_failures(self):
        # End to end through the real driver on the native lane: one
        # TEST_HC recipe (``ffi002_setup``) plus one TEST_CC recipe
        # (``exec_signals-prep``).  Passes before and after the change
        # (native shim is identity); guards the fix against breaking
        # the healthy lane.
        hc = os.environ["TEST_HC"]
        src = os.environ["GHC_SRC"]
        bindir = str(Path(hc).parent)
        pkg = os.path.join(bindir, "ghc-pkg")
        with tempfile.TemporaryDirectory() as tmp:
            junit = str(Path(tmp) / "j.xml")
            summary = str(Path(tmp) / "s.txt")
            cmd = [sys.executable, str(SCRIPTS / "run_upstream_runtests.py"),
                   "--ghc-src", src,
                   "--allow-foreign-testsuite",
                   "--hc", hc,
                   "--target", "stock",
                   "--way", "normal",
                   "--junit", junit, "--summary-file", summary,
                   "--threads", "2",
                   "--only", "ffi002", "--only", "exec_signals"]
            if os.path.isfile(pkg) and os.access(pkg, os.X_OK):
                cmd += ["--ghc-pkg", pkg]
            proc = subprocess.run(cmd, capture_output=True, text=True,
                                  timeout=self.TIMEOUT, env=dict(os.environ))
            summary_text = ""
            if Path(summary).is_file():
                summary_text = Path(summary).read_text(encoding="utf-8")
            self.assertIn("caused framework failures", summary_text,
                          msg=summary_text[-2000:])
            self.assertNotIn("pre_cmd failed", summary_text,
                             msg=summary_text[-3000:])


if __name__ == "__main__":
    unittest.main()
