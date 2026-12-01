# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Lane 106 test-infra upstream-native cleanup slice 3.

Covers the three owned-script changes of this lane:

* adapter (``scripts/ghc_testsuite_compiler_adapter.py``): the
  native-cross route already probed the caller-bound compiler's real
  ``--info`` but then discarded every capability answer and rendered a
  hardcoded table (``Have interpreter`` NO, ``Support SMP`` YES, ...).
  The probe pairs are now bound onto ``NativeTarget`` and rendered
  verbatim; only key-omitting minimal probes fall back to the historical
  constants, and present-but-foreign spellings refuse. The JVM route is
  untouched (the configured prefix wrapper answers no ``--info``; its
  no-probe query contract stays pinned by
  ``test_ghc_testsuite_run_ways_triad``);
* runner (``scripts/run_upstream_runtests.py``): ``--use-test-mk`` drives
  the unmodified upstream driver as a direct subprocess rooted at
  ``testsuite/tests``; no in-memory ``testlib`` monkey-patching exists
  anywhere in the runner, and this suite pins that absence with a static
  scan plus a ``--dry-run`` direct-invocation check;
* audit (``scripts/testsuite_t_parser.py`` /
  ``scripts/run_full_testsuite_matrix.py``): neither module can be
  retired -- the parser feeds ``scripts/testsuite_pixel_matrix.py``
  (outside this lane's ownership) and the matrix keeps shared pure
  helpers under an already-retired CLI. This suite records that audit
  as executable evidence.

* regression: a probe whose capability answers contradict the old
  hardcoded table binds them (old code renders the constants), and
  foreign capability spellings refuse (old code silently accepts);
* positive (``+``): a full live probe binds end-to-end
  (``load_target`` fields, ``--info`` rendering, harness ``config``),
  while a key-omitting minimal probe keeps the exact historical
  constants and ``--use-test-mk`` emits a direct driver invocation;
* negative (``-``): foreign YES/NO spellings and non-word ``RTS ways``
  refuse fail-closed, and both audited modules are proven
  still-needed (live importer / shared helpers + retired CLI).
"""

import ast
import importlib.util
import io
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    try:
        spec.loader.exec_module(mod)
    finally:
        del sys.modules[name]
    return mod


adapter = _load("ghc_testsuite_compiler_adapter")
runner = _load("run_upstream_runtests")
matrix = _load("run_full_testsuite_matrix")


# A live probe whose capability answers contradict every historical
# constant (so the pre-fix renderer, which ignores them, fails each
# assertion below).
LIVE_INFO = [
    ("Project version", "9.14.1"),
    ("Target platform", "aarch64-apple-darwin"),
    ("target os string", "darwin"),
    ("target arch string", "aarch64"),
    ("target word size in bits", "64"),
    ("LibDir", "/tmp/slice3/lib"),
    ("Have native code generator", "NO"),
    ("Have interpreter", "YES"),
    ("target has RTS linker", "NO"),
    ("Unregisterised", "YES"),
    ("GHC Dynamic", "YES"),
    ("GHC Profiled", "YES"),
    ("Debug on", "YES"),
    ("RTS ways", "thr debug"),
    ("Support SMP", "NO"),
    ("Tables next to code", "NO"),
    ("Leading underscore", "NO"),
]

# The historical constants a key-omitting minimal probe keeps.
MINIMAL_INFO = [pair for pair in LIVE_INFO[:6]]
HISTORICAL_CAPABILITIES = {
    "Have native code generator": "YES",  # ncg backend derivation
    "Have interpreter": "NO",
    "target has RTS linker": "YES",
    "Unregisterised": "NO",
    "GHC Dynamic": "NO",
    "GHC Profiled": "NO",
    "Debug on": "NO",
    "RTS ways": "thr",
    "Support SMP": "YES",
    "Tables next to code": "YES",
    "Leading underscore": "YES",
}


def _native_prefix(root):
    """Real on-disk native install skeleton (probe itself is mocked)."""
    prefix = Path(root) / "prefix"
    compiler = prefix / "bin" / "ghc-ng"
    compiler.parent.mkdir(parents=True, exist_ok=True)
    compiler.write_bytes(b"\x7fELF" + b"fake-native-compiler")
    compiler.chmod(0o755)
    return prefix, compiler


def _procs(info_pairs, version=b"9.14.1\n", rc=0):
    body = ("[" + ",".join('("%s", "%s")' % kv for kv in info_pairs)
            + "]\n").encode()
    return [SimpleNamespace(returncode=rc, stdout=version, stderr=b""),
            SimpleNamespace(returncode=rc, stdout=body, stderr=b"")]


def _mocked_probe(info_pairs, version=b"9.14.1\n"):
    """Mock the two bounded probe spawns (``--numeric-version``/``--info``)."""
    return mock.patch.object(adapter.subprocess, "run",
                             side_effect=_procs(info_pairs, version))


def _load_native(root, info_pairs, variant="ghc-ng-ncg", version=b"9.14.1\n"):
    prefix, compiler = _native_prefix(root)
    env = {adapter.COMPILER_ENV: str(compiler),
           adapter.VARIANT_ENV: variant}
    with _mocked_probe(info_pairs, version):
        return adapter.load_target(env), env


def _query_fields(target):
    return dict(ast.literal_eval(adapter.query("--info", target)))


class NativeProbeRegressionTest(unittest.TestCase):
    """Regression: live capability answers win over the old constants."""

    def test_regression_live_capabilities_render_verbatim(self):
        # Failing-first reproducer: the pre-fix renderer ignored every
        # probed capability pair, so each assertion below fails on the
        # old code and passes once the probe is bound.
        with tempfile.TemporaryDirectory() as tmp:
            target, _ = _load_native(tmp, LIVE_INFO)
        fields = _query_fields(target)
        for key, want in LIVE_INFO:
            with self.subTest(key=key):
                self.assertEqual(fields[key], want)

    def test_regression_foreign_capability_spelling_refuses(self):
        # The pre-fix binder accepted any spelling silently (and
        # rendered NO); a compiler answering outside the YES/NO
        # vocabulary is foreign evidence and must refuse.
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(adapter.AdapterError):
                _load_native(tmp, MINIMAL_INFO + [("Have interpreter", "maybe")])

    def test_regression_foreign_rts_ways_refuse(self):
        with tempfile.TemporaryDirectory() as tmp:
            for ways in ("thr;evil", "thr\ndebug", "thr$(id)"):
                with self.subTest(ways=ways), \
                        self.assertRaises(adapter.AdapterError):
                    _load_native(tmp, MINIMAL_INFO + [("RTS ways", ways)])


class NativeProbePositiveTest(unittest.TestCase):
    """Positive (+): real facts bind end-to-end; minimal probes keep working."""

    def test_positive_full_probe_binds_fields_and_harness(self):
        with tempfile.TemporaryDirectory() as tmp:
            target, _ = _load_native(tmp, LIVE_INFO)
        self.assertFalse(target.have_ncg)
        self.assertTrue(target.have_interp)
        self.assertFalse(target.have_rts_linker)
        self.assertTrue(target.unregisterised)
        self.assertTrue(target.ghc_dynamic)
        self.assertTrue(target.compiler_profiled)
        self.assertTrue(target.compiler_debugged)
        self.assertEqual(target.rts_ways, "thr debug")
        self.assertFalse(target.target_has_smp)
        self.assertFalse(target.tables_next_to_code)
        self.assertFalse(target.leading_underscore)

    @unittest.skipUnless(
        (adapter.PINNED_SOURCE / "testsuite/config/ghc").is_file(),
        "needs the pinned upstream checkout")
    def test_positive_harness_config_carries_probed_facts(self):
        with tempfile.TemporaryDirectory() as tmp:
            _, compiler = _native_prefix(tmp)
            env = {adapter.COMPILER_ENV: str(compiler),
                   adapter.VARIANT_ENV: "ghc-ng-ncg"}
            namespace = {"config": SimpleNamespace(speed=1, unregisterised=False),
                         "__name__": "slice3_probe"}
            with _mocked_probe(LIVE_INFO):
                adapter.configure_harness(
                    namespace, SCRIPTS / "ghc_testsuite_compiler_adapter.py",
                    env, [])
        config = namespace["config"]
        self.assertFalse(config.have_ncg)
        self.assertTrue(config.have_interp)
        self.assertFalse(config.have_RTS_linker)
        self.assertTrue(config.unregisterised)
        self.assertTrue(config.debug_rts)
        self.assertTrue(config.ghc_with_threaded_rts)
        self.assertFalse(config.target_has_smp)
        self.assertFalse(config.tables_next_to_code)
        self.assertFalse(config.leading_underscore)

    def test_positive_minimal_probe_keeps_historical_constants(self):
        # Key-omitting probes (old doubles, LLVM-backend compilers
        # without the keys) bind the exact historical table, never a
        # refusal and never a guess.
        with tempfile.TemporaryDirectory() as tmp:
            target, _ = _load_native(tmp, MINIMAL_INFO,
                                     variant="ghc-ng-llvm")
        fields = _query_fields(target)
        self.assertEqual(fields["Have native code generator"], "NO")
        for key, want in HISTORICAL_CAPABILITIES.items():
            if key == "Have native code generator":
                continue
            with self.subTest(key=key):
                self.assertEqual(fields[key], want)

    def test_positive_use_test_mk_invokes_driver_directly(self):
        # --use-test-mk roots the unmodified upstream driver directly
        # at testsuite/tests with the canonical recipe; nothing is
        # imported or patched in memory (see the static scan below).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "ghc-src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            (src / "testsuite" / "tests").mkdir(parents=True)
            (src / "utils" / "check-exact").mkdir(parents=True)
            (src / "utils" / "check-exact" / "ExactPrint.hs").write_text(
                "-- fake\n", encoding="utf-8")
            facts = {"platform": "x", "os": "linux", "arch": "x86_64",
                     "wordsize": "64", "windows": False, "darwin": False,
                     "have_ncg": True, "have_interp": False,
                     "unregisterised": False, "have_rts_linker": True,
                     "ghc_dynamic": False, "compiler_profiled": False,
                     "compiler_debugged": False, "debug_rts": False,
                     "threaded_rts": False, "dynamic_rts": False,
                     "target_has_smp": False, "tables_next_to_code": True,
                     "leading_underscore": True,
                     "libdir": "/tmp/fake-lib", "stage": "2"}
            old = (runner.probe_compiler, runner.resolve_ghc_pkg,
                   runner.resolve_timeout_prog, runner.have_fast_bignum,
                   runner.have_gdb_readelf)
            runner.probe_compiler = lambda hc: dict(facts)  # noqa: E731
            runner.resolve_ghc_pkg = (  # noqa: E731
                lambda hc, explicit, target=None, libdir="": "/tmp/fake-ghc-pkg")
            runner.resolve_timeout_prog = (  # noqa: E731
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False  # noqa: E731
            runner.have_gdb_readelf = lambda: (False, False)  # noqa: E731
            hermetic = {"GHC_SRC": "", "TEST_HC": "", "GHC_PKG": "",
                        "TOP": "", "PYTHON": "", "CC": "", "HSC2HS": "",
                        "RUNGHC": "", "TIMEOUT_PROG": "", "MAKE": "",
                        "SHELL": "", "EXTRA_HC_OPTS": "",
                        "SKIP_PERF_TESTS": ""}
            try:
                buf = io.StringIO()
                with mock.patch.dict(os.environ, hermetic):
                    os.environ.pop("CONFIG", None)
                    with redirect_stdout(buf):
                        rc = runner.main([
                            "--ghc-src", str(src), "--hc", "/tmp/fake-hc",
                            "--use-test-mk", "--dry-run",
                            "--junit", str(root / "j.xml"),
                            "--summary-file", str(root / "s.txt")])
            finally:
                (runner.probe_compiler, runner.resolve_ghc_pkg,
                 runner.resolve_timeout_prog, runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
            self.assertEqual(rc, 0)
            out = buf.getvalue()
            self.assertIn(str(src / "testsuite" / "driver" / "runtests.py"), out)
            self.assertIn("--rootdir %s" % (src / "testsuite" / "tests"), out)
            self.assertIn(runner.TEST_MK_CANONICAL_FLAGS, out)
            self.assertIn("--skip-perf-tests", out)

    def test_positive_no_in_memory_testlib_patching(self):
        # Static pin: the runner drives the driver as a subprocess and
        # never imports testlib, never writes sys.modules, and never
        # execs testlib source in memory. The only in-memory source
        # executions are the documented seams outside testlib: the
        # None-safe driver transport (execs the driver's own file) and
        # the adapter's hash-pinned upstream config evaluation.
        tree = ast.parse((SCRIPTS / "run_upstream_runtests.py").read_text(
            encoding="utf-8"))
        for node in ast.walk(tree):
            if isinstance(node, ast.Import):
                for alias in node.names:
                    self.assertFalse(
                        alias.name == "testlib"
                        or alias.name.startswith("testlib."),
                        "runner must not import testlib")
            elif isinstance(node, ast.ImportFrom):
                self.assertFalse(
                    (node.module or "") == "testlib"
                    or (node.module or "").startswith("testlib."),
                    "runner must not import testlib")
            elif isinstance(node, ast.Subscript):
                value = node.value
                if (isinstance(value, ast.Attribute)
                        and value.attr == "modules"
                        and isinstance(value.value, ast.Name)
                        and value.value.id == "sys"
                        and isinstance(node.ctx, ast.Store)):
                    self.fail("runner must not patch sys.modules")


class NativeProbeNegativeTest(unittest.TestCase):
    """Negative (-): foreign probe evidence refuses; audits stay honest."""

    def test_negative_each_capability_key_rejects_third_spelling(self):
        for key in ("Have native code generator", "Have interpreter",
                    "target has RTS linker", "Unregisterised",
                    "GHC Dynamic", "GHC Profiled", "Debug on",
                    "Support SMP", "Tables next to code",
                    "Leading underscore"):
            with self.subTest(key=key):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(adapter.AdapterError):
                        _load_native(tmp, MINIMAL_INFO + [(key, "sometimes")])

    def test_negative_standard_key_requirements_unchanged(self):
        # The pre-existing structural requirements still refuse first:
        # a probe omitting the platform/libdir keys never reaches the
        # capability binding.
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(adapter.AdapterError):
                _load_native(tmp, [pair for pair in MINIMAL_INFO
                                   if pair[0] != "Target platform"])
            with self.assertRaises(adapter.AdapterError):
                _load_native(tmp, [pair for pair in MINIMAL_INFO
                                   if pair[0] != "LibDir"])


class RetirementAuditTest(unittest.TestCase):
    """Audit (-): both candidate modules are still needed, so neither retires."""

    def test_audit_testsuite_t_parser_has_live_external_importer(self):
        # scripts/testsuite_pixel_matrix.py (outside this lane) imports
        # the parser; retiring it would break a live consumer.
        pixel = (SCRIPTS / "testsuite_pixel_matrix.py").read_text(
            encoding="utf-8")
        self.assertIn("from testsuite_t_parser import", pixel)
        parser = _load("testsuite_t_parser")
        self.assertTrue(callable(parser.parse_t_file))
        self.assertTrue(callable(parser.classify_c_source_file))

    def test_audit_matrix_runner_cli_retired_but_helpers_shared(self):
        # The campaign CLI stays retired (exit 2, never a run) while the
        # pure helpers stay importable for the pixel matrix and triads:
        # removing the module would orphan live callers either way.
        from contextlib import redirect_stderr  # noqa: PLC0415
        with redirect_stderr(io.StringIO()):
            self.assertEqual(matrix.main([]), 2)
        for helper in ("canonical_way", "select_tests", "apply_shard",
                       "classify_result", "apply_errmsg_filters",
                       "merge_run_store"):
            with self.subTest(helper=helper):
                self.assertTrue(callable(getattr(matrix, helper)))


if __name__ == "__main__":
    unittest.main()
