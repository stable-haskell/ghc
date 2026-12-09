#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression test triad: w259 adapter flags and heap.

Pixel ``junit.xml`` (``job-1702``) plus the senior RCA (``job-1693``:
``java.lang.OutOfMemoryError: Java heap space`` cascading into the
``T13727k`` multimod compile) exposed the compiler-adapter / runner
seam gaps this slice closes:

* Allocator/loop codegen toggles (``codeGen`` ``T23002`` /
  ``T22798`` / ``T24295a`` / ``T24295b`` / ``T26537``):
  ``-fregs-graph`` and ``-floopification`` are ordinary GHC 9.14
  ``Session.hs`` ``flagSpec`` entries acting before the JSTG handoff,
  exactly like the riding ``_PIXEL_W173_TOGGLES`` /
  ``_OPTIMIZER_TOGGLES`` families. They ride verbatim now (see Note
  [Adapter allocator and loop codegen toggles]).
* Unique-seed value flags (``polykinds`` ``T11362``, ``determinism``
  ``determ004``): ``-dunique-increment=`` / ``-dinitial-unique=``
  ride under one shared signed-decimal grammar (see Note [Adapter
  unique-seed value flags]); bare, empty, non-decimal, and
  whitespace/NUL-carrying payloads refuse.
* Safe Haskell trust lane (``safeHaskell/flags`` ``SafeFlags20`` and
  the ``safeHaskell/check`` multi-compile lanes, 4x each on the
  command line): ``-trust`` / ``-distrust`` (space and ``=``
  spellings) plus ``-fpackage-trust`` / ``-distrust-all-packages``
  already ride since w255 and keep riding byte-identical.
* ``-fdistinct-constructor-tables`` already rides since w255 and
  keeps riding byte-identical.
* Heap (job-1693 RCA): the target wrapper
  (``ghc_testsuite_target_wrapper.target_heap``) and the
  ``ResidentSourceWorker`` spawn
  (``ghc_testsuite_compiler_adapter.resident_worker_heap``) both
  default to ``-Xmx4g`` since w256, honor an explicit larger
  override verbatim, and refuse malformed values fail-closed. This
  lane pins that contract against backslide (the ``T13727k``-scale
  multimod compile forwards and runs under the 4g default) without
  re-proving the w256 1g->4g change.

Deliberately still refused (examined, not overlooked):

* ``-Wfoo`` / ``-Wbar`` / ``-Wfoobar``: deliberate invalid-warning
  probes (``driver`` ``T11429a/b/c``, ``T12056a/b/c``, ``T21682``).
  GHC itself answers those with its own ``unrecognised warning
  flag`` diagnostic on the warning-emission lane; this seam has no
  warning-emission lane by design, so the adapter fails closed
  before exec instead of forging a quietly passing compile (w172 /
  w255 / w257 / w258 pins hold).
* ``WarningCategory1`` itself (``multimod_compile_fail
  ['WarningCategory1', '-v0 -Werror']``) already forwards: ``-v0``
  and ``-Werror`` ride, so that row is unblocked. Its siblings
  (``WarningCategory2..7``) need warning-category group/payload
  semantics (``-Wno-extended-warnings``, ``-Werror=x-dangerous``,
  ``-Wwarn=...``, ...) plus multi-module warning elaboration that
  live outside this seam's contract; they keep refusing, pinned by
  the batch4 triad, and belong to a future warning-category lane.
* ``-fPIC``: a native object-format selector with no JVM lane;
  pinned refused by the w172 and w258 triads (their rationale
  holds: forwarding would silently run a different pipeline than
  the row asks for).
* ``-dunique-increment`` aside, ``-F`` (bare custom-preprocessor
  flag, live only as ``{-# OPTIONS -F -pgmF ./prog #-}`` pragmas)
  has no lane: ``-pgmF`` names an arbitrary program to exec, which
  the batch4 C-toolchain refusal already closes. ``-F`` keeps
  refusing with it.
* ``-outputdir`` / ``-hidir`` / ``-odir``: no output-dir lane on
  this seam (single-tree staging); the only upstream row pairing
  ``-outputdir`` with a compile (``driver`` ``T9050``) is a refused
  ``cmm_src`` lane, so riding it would unblock zero rows. Pinned
  refused by the batch4 / batch5 / w258 triads.

Supersession (pins in files owned by other slices, left untouched;
their refusal lists predate the job-1702 evidence, w172 precedent):
``test_pixel_adapter_residual_triad.py`` (``STILL_REFUSED`` entries
``-fregs-graph`` / ``-floopification``;
``test_equals_payloads_still_refuse`` ``-dunique-increment=-1``) and
``test_pixel_adapter_batch3_triad.py``
(``test_negative_warn_family_and_payloads_refuse``
``-dunique-increment=-1``).

Triad map (INV-QUAL-007):

* regression: the pre-w259 adapter (loaded at the pre-change commit
  by ``git show``, never by hash slicing of the working tree)
  refuses the four newly-riding shapes with ``unsupported`` while
  the fixed adapter rides them; the pre-w259 tree already carries
  the w256 4g heap defaults (cited, not re-proved); every
  deliberately-preserved refusal reads byte-identical old-vs-new;
* positive (``+``): the allocator/loop toggles and unique-seed
  values ride in ``-c``, ``--make``, explicit-``-O``, and combined
  lanes (order and repeats kept, default ``-O0`` still yielded
  exactly when no opt level is present); the trust lane, the
  info-table toggle, and a ``T13727k``-shaped multimod argv ride;
  both heap seams default to ``-Xmx4g``, honor an explicit larger
  override verbatim in generated argv, and place the flag
  deterministically;
* negative (``-``): malformed new shapes (reverse polarities,
  ``=``-payloads on the toggles, bare/empty/non-decimal/
  whitespace-carrying seeds, unsplit shell words), the
  deliberately-closed set above, and malformed heap values on both
  seams all fail closed with the exact ``unsupported`` /
  misconfigured refusal -- never a GHC banner, never silent
  staging, never an ``execve``.

Stdlib only, no toolchain: both modules are exercised in-process
with synthetic argv/env; the worker JVM is never spawned (only its
spawn argv is asserted) and the wrapper ``execve`` is mocked.
"""

from __future__ import annotations

import importlib.util as _ilu
import os
import stat
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_target_wrapper as wrapper

#: The pre-w259 commit: the adapter below it refuses the four newly
#: riding shapes (failing-first proof loads it by content).
_PRE_W259_COMMIT = "4b1ce72102acc53135339e3707925c9ddfa16350"

#: The upstream default compile line every driver compile carries
#: (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
_ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
           "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
           "-fshow-warning-groups -fdiagnostics-color=never "
           "-fno-diagnostics-show-caret -fprint-error-index-links=never "
           "-Werror=compat -dno-debug-output").split()


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w259_pre_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


def _source_at(commit: str, path: str) -> str:
    out = subprocess.run(
        ["git", "show", "%s:%s" % (commit, path)],
        capture_output=True, check=True, cwd=str(REPO))
    return out.stdout.decode("utf-8")


class W259RegressionTest(unittest.TestCase):
    """Pre-change contract witness plus byte-identical fallback proof."""

    def test_regression_new_shapes_refused_before_fix(self):
        try:
            old = _adapter_at(_PRE_W259_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = (
            ["-c", "T23002.hs", "-fregs-graph"],
            ["-c", "T22798.hs", "-fregs-graph"],
            ["-c", "T24295a.hs", "-O", "-floopification"],
            ["-c", "T11362.hs",
             "-dunique-increment=-1", "-dinitial-unique=16777215"],
            ["-c", "M.hs",
             "-dinitial-unique=8388608", "-dunique-increment=-1"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                    old.compile_arguments(list(argv))
                # ... and each rides after the fix (default -O0 kept
                # exactly when no explicit opt level is present).
                forwarded = adapter.compile_arguments(list(argv))
                self.assertEqual(forwarded[0], "-O0"
                                 if not any(t in ("-O", "-O0", "-O1", "-O2")
                                            for t in argv) else forwarded[0])
                for token in argv[1:]:
                    if token == "-c":
                        continue
                    self.assertIn(token, forwarded)

    def test_regression_heap_4g_default_predates_this_lane(self):
        # job-1693's 1g default died in w256, not here: the pre-w259
        # tree already defaults both seams to -Xmx4g (cited via
        # content, not re-proved). This lane pins against backslide.
        try:
            old_adapter = _source_at(
                _PRE_W259_COMMIT, "scripts/ghc_testsuite_compiler_adapter.py")
            old_wrapper = _source_at(
                _PRE_W259_COMMIT, "scripts/ghc_testsuite_target_wrapper.py")
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertIn('RESIDENT_WORKER_HEAP_DEFAULT = "-Xmx4g"', old_adapter)
        self.assertIn('TARGET_JVM_HEAP_DEFAULT = "-Xmx4g"', old_wrapper)
        self.assertEqual(adapter.RESIDENT_WORKER_HEAP_DEFAULT, "-Xmx4g")
        self.assertEqual(wrapper.TARGET_JVM_HEAP_DEFAULT, "-Xmx4g")

    def test_regression_preserved_refusals_byte_identical(self):
        # Lanes this slice deliberately does NOT move: unknown -W
        # probes, warning-category groups/payloads, native codegen
        # selectors, the custom-preprocessor flag, output-dir lanes,
        # and dependency/Cmm/C-companion lanes refuse exactly as
        # before (exit-2 AdapterError wording, never a GHC banner).
        try:
            old = _adapter_at(_PRE_W259_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = (
            ["-c", "M.hs", "-Wfoo"],
            ["-c", "M.hs", "-Wbar"],
            ["-c", "M.hs", "-Wfoobar"],
            ["-c", "M.hs", "-Werror=foo"],
            ["-c", "M.hs", "-Werror=x-dangerous"],
            ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
            ["-c", "M.hs", "-Wwarn=extended-warnings"],
            ["-c", "M.hs", "-Wno-error=bogus"],
            ["-c", "M.hs", "-Wno-extended-warnings"],
            ["-c", "M.hs", "-Wextended-warnings"],
            ["-c", "M.hs", "-Wdeprecations"],
            ["-c", "M.hs", "-Wwarnings-deprecations"],
            ["-c", "M.hs", "-Werror=warnings-deprecations"],
            ["--make", "WarningCategory1", "-v0", "-Werror",
             "-Wno-x-harmless", "-Wwarn=x-mostly-harmless",
             "-Werror=x-dangerous"],
            ["-c", "M.hs", "-fasm"],
            ["-c", "M.hs", "-fllvm"],
            ["-c", "M.hs", "-fvia-c"],
            ["-c", "M.hs", "-fPIC"],
            ["-c", "M.hs", "-F"],
            ["-c", "M.hs", "-pgmF", "prog"],
            ["--make", "-o", "prog", "Main.hs", "-outputdir", "out"],
            ["--make", "-o", "prog", "Main.hs", "-outputdir=."],
            ["--make", "-o", "prog", "Main.hs", "-outputdir=out"],
            ["--make", "-o", "prog", "Main.hs", "-hidir", "hi"],
            ["-c", "M.hs", "--backpack"],
            ["-c", "M.hs", "-M"],
            ["--make", "-o", "prog", "Boot.cmm"],
            ["--make", "-o", "prog", "Helper.c"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaises(old.AdapterError) as old_ctx:
                    old.compile_arguments(list(argv))
                with self.assertRaises(adapter.AdapterError) as new_ctx:
                    adapter.compile_arguments(list(argv))
                self.assertIsNot(type(new_ctx.exception), adapter.GhcCliError)
                self.assertEqual(str(new_ctx.exception),
                                 str(old_ctx.exception))


def _write_exe(path: Path, text: str) -> str:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return str(path)


def _write_target_jar(path: Path) -> None:
    manifest = ("Manifest-Version: 1.0\r\n"
                "Main-Class: ghcjvm.rts.JarMain\r\n"
                "Enable-Native-Access: ALL-UNNAMED\r\n"
                "\r\n").encode("utf-8")
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as jar:
        jar.writestr("META-INF/MANIFEST.MF", manifest)
        jar.writestr("ghcjvm/rts/JarMain.class", b"\xca\xfe\xba\xbe")


def _installed_target(prefix: Path, java_home: Path):
    return adapter.InstalledTarget(
        compiler=prefix / "bin" / "hc", prefix=prefix,
        java_home=java_home, ghc_version="9.14",
        compiler_sha256="0" * 64, index_sha256="0" * 64,
        java_version="25.0.0")


class W259PositiveTest(unittest.TestCase):
    """Newly-riding shapes forward verbatim; heap defaults hold."""

    def test_positive_allocator_loop_toggles_ride_live_rows(self):
        cases = (
            (["-c", "T23002.hs", "-fregs-graph"],
             ["-O0", "-c", "T23002.hs", "-fregs-graph"]),
            (["-c", "T22798.hs", "-fregs-graph"],
             ["-O0", "-c", "T22798.hs", "-fregs-graph"]),
            # T24295a: an explicit -O level suppresses the -O0
            # default (order preserved exactly like every -O<n>).
            (["--make", "-o", "T24295a", "T24295a.hs",
              "-O", "-floopification"],
             ["-o", "T24295a", "T24295a.hs",
              "-O", "-floopification"]),
            (["--make", "-o", "T24295b", "T24295b.hs",
              "-O", "-floopification", "-fpedantic-bottoms"],
             ["-o", "T24295b", "T24295b.hs",
              "-O", "-floopification", "-fpedantic-bottoms"]),
            (["-c", "T26537.hs", "-O2", "-fregs-graph"],
             ["-c", "T26537.hs", "-O2", "-fregs-graph"]),
        )
        for argv, wanted in cases:
            with self.subTest(argv=argv):
                self.assertEqual(adapter.compile_arguments(list(argv)), wanted)

    def test_positive_allocator_loop_order_repeats_and_combined(self):
        argv = ["--make", "M", "-fregs-graph", "-floopification",
                "-fregs-graph"] + _ALWAYS
        forwarded = adapter.compile_arguments(list(argv))
        self.assertEqual(
            forwarded,
            ["-O0", "M", "-fregs-graph", "-floopification",
             "-fregs-graph"] + _ALWAYS)

    def test_positive_unique_seeds_ride_live_rows(self):
        cases = (
            # polykinds:T11362 (compile, negative increment).
            (["-c", "T11362.hs",
              "-dunique-increment=-1", "-dinitial-unique=16777215"],
             ["-O0", "-c", "T11362.hs",
              "-dunique-increment=-1", "-dinitial-unique=16777215"]),
            # determinism:determ004 (compile, positive pair).
            (["-c", "A.hs",
              "-dinitial-unique=8388608", "-dunique-increment=-1"],
             ["-O0", "-c", "A.hs",
              "-dinitial-unique=8388608", "-dunique-increment=-1"]),
            # Signed payloads share the one grammar; repeats kept.
            (["-c", "M.hs", "-dunique-increment=+7",
              "-dinitial-unique=+0"],
             ["-O0", "-c", "M.hs", "-dunique-increment=+7",
              "-dinitial-unique=+0"]),
        )
        for argv, wanted in cases:
            with self.subTest(argv=argv):
                self.assertEqual(adapter.compile_arguments(list(argv)), wanted)

    def test_positive_trust_lane_rides(self):
        # job-1702 Safe Haskell rows: SafeFlags20 carries
        # ``-trust base`` on the command line beside the in-source
        # ``-fpackage-trust`` pragma; the check lanes pair per-module
        # trust with a lane ``-fpackage-trust``.
        cases = (
            (["-c", "SafeFlags20.hs", "-trust", "base"],
             ["-O0", "-c", "SafeFlags20.hs", "-trust", "base"]),
            (["-c", "SafeFlags20.hs", "-trust=base"],
             ["-O0", "-c", "SafeFlags20.hs", "-trust=base"]),
            (["-c", "M.hs", "-distrust", "base"],
             ["-O0", "-c", "M.hs", "-distrust", "base"]),
            (["-c", "M.hs", "-distrust=base"],
             ["-O0", "-c", "M.hs", "-distrust=base"]),
            (["-c", "M.hs", "-fpackage-trust"],
             ["-O0", "-c", "M.hs", "-fpackage-trust"]),
            (["-c", "M.hs", "-distrust-all-packages"],
             ["-O0", "-c", "M.hs", "-distrust-all-packages"]),
            (["--make", "Check02", "-no-hs-main", "-trust", "base",
              "-fpackage-trust"],
             ["-O0", "Check02", "-no-hs-main", "-trust", "base",
              "-fpackage-trust"]),
        )
        for argv, wanted in cases:
            with self.subTest(argv=argv):
                self.assertEqual(adapter.compile_arguments(list(argv)), wanted)

    def test_positive_info_table_toggle_rides(self):
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-O0", "-g3",
                 "-fdistinct-constructor-tables", "-finfo-table-map"]),
            ["-c", "M.hs", "-O0", "-g3",
             "-fdistinct-constructor-tables", "-finfo-table-map"])

    def test_positive_t13727k_multimod_shape_forwards(self):
        # The job-1693 cascade row: a big multimod compile that must
        # forward (and run under the 4g default, pinned below).
        # ``--make`` itself is swallowed here and re-attached by main
        # for the no-link lane.
        argv = ["--make", "AltMain", "-main-is", "AltMain.alt_main",
                "M1", "Main", "-isrc-exe", "-isrc-lib",
                "-Wmissing-home-modules"]
        self.assertEqual(
            adapter.compile_arguments(list(argv)),
            ["-O0", "AltMain", "-main-is", "AltMain.alt_main",
             "M1", "Main", "-isrc-exe", "-isrc-lib",
             "-Wmissing-home-modules"])

    def test_positive_heap_defaults_and_larger_override(self):
        self.assertEqual(adapter.RESIDENT_WORKER_HEAP_ENV,
                         "GHC_JVM_RUNNER_HEAP")
        self.assertEqual(wrapper.TARGET_JVM_HEAP_ENV,
                         "GHC_JVM_RUNNER_HEAP")
        for env in ({}, {"GHC_JVM_RUNNER_HEAP": ""},
                    {"GHC_JVM_RUNNER_HEAP": "   "}):
            with self.subTest(env=env):
                self.assertEqual(adapter.resident_worker_heap(dict(env)),
                                 "-Xmx4g")
                self.assertEqual(wrapper.target_heap(dict(env)), "-Xmx4g")
        for flag in ("-Xmx8g", "-Xmx16g", "-Xmx8192m"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    adapter.resident_worker_heap(
                        {"GHC_JVM_RUNNER_HEAP": flag}), flag)
                self.assertEqual(
                    wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": flag}), flag)
        # An explicit larger override is honored verbatim with
        # surrounding whitespace trimmed (never dropped to a floor).
        self.assertEqual(
            wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": "  -Xmx8g  "}),
            "-Xmx8g")

    def test_positive_worker_spawn_argv_carries_heap(self):
        with tempfile.TemporaryDirectory() as tmpd:
            root = Path(tmpd)
            java_home = root / "jdk"
            (java_home / "bin").mkdir(parents=True)
            _write_exe(java_home / "bin" / "java",
                       "#!%s\n" % sys.executable)
            prefix = root / "prefix"
            (prefix / "bin").mkdir(parents=True)
            target = _installed_target(prefix, java_home)
            cp = root / "worker.jar"
            cp.write_bytes(b"stub-classpath-entry")
            clean = {"GHC_JVM_RUNNER_HEAP": "-Xmx8g",
                     "GHC_JVM_WORKER_CLASSPATH": str(cp)}
            argv = adapter.resident_worker_argv(dict(clean), target)
            self.assertEqual(argv[1:2], ["-Xmx8g"])
            self.assertEqual(argv[-1], adapter.RESIDENT_WORKER_MAIN)
            argv_default = adapter.resident_worker_argv(
                {"GHC_JVM_WORKER_CLASSPATH": str(cp)}, target)
            self.assertEqual(argv_default[1:2], ["-Xmx4g"])

    def test_positive_wrapper_argv_carries_heap(self):
        with tempfile.TemporaryDirectory() as tmpd:
            jar = Path(tmpd) / "target.jar"
            _write_target_jar(jar)
            for env, want in (({"PATH": "/usr/bin:/bin"}, "-Xmx4g"),
                              ({"PATH": "/usr/bin:/bin",
                                "GHC_JVM_RUNNER_HEAP": "-Xmx8g"}, "-Xmx8g")):
                with self.subTest(env=env):
                    with mock.patch.object(wrapper, "resolve_java",
                                           return_value="/fake/java"), \
                         mock.patch.object(wrapper, "runtime_profile",
                                           return_value="/fake/profile.sb"), \
                         mock.patch("os.execve") as execve:
                        with self.assertRaises(RuntimeError):
                            wrapper.main([str(jar)], dict(env))
                    sent = execve.call_args[0][1]
                    java = sent.index("/fake/java")
                    self.assertEqual(sent[java + 1:java + 3],
                                     [want, "-XX:ActiveProcessorCount=4"])
                    self.assertEqual(sent[-2:], ["-jar", str(jar)])


class W259NegativeTest(unittest.TestCase):
    """Out-of-contract shapes fail closed with exit 2, never a banner."""

    def _refuses_adapter_error(self, argv, pattern="unsupported"):
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.compile_arguments(list(argv))
        self.assertNotIsInstance(ctx.exception, adapter.GhcCliError)
        code, text = adapter.render_cli_error(ctx.exception)
        self.assertEqual(code, 2)
        self.assertTrue(text.startswith(
            "ghc-testsuite compiler adapter: "))
        self.assertRegex(str(ctx.exception), pattern)
        return str(ctx.exception)

    def test_negative_malformed_new_shapes_refuse(self):
        # Unevidenced polarities, =-payloads on the exact toggles,
        # and malformed seed payloads fail closed -- no polarity or
        # namespace escape.
        for argv in (
                ["-c", "M.hs", "-fno-regs-graph"],
                ["-c", "M.hs", "-fno-loopification"],
                ["-c", "M.hs", "-fregs-graph=x"],
                ["-c", "M.hs", "-floopification=1"],
                ["-c", "M.hs", "-Fregs-graph"],
                ["-c", "M.hs", "-dunique-increment"],
                ["-c", "M.hs", "-dinitial-unique"],
                ["-c", "M.hs", "-dunique-increment="],
                ["-c", "M.hs", "-dinitial-unique="],
                ["-c", "M.hs", "-dunique-increment=abc"],
                ["-c", "M.hs", "-dinitial-unique=1.5"],
                ["-c", "M.hs", "-dunique-increment=0x10"],
                ["-c", "M.hs", "-dunique-increment= 1"],
                ["-c", "M.hs", "-dinitial-unique=1 "],
                ["-c", "M.hs", "-dunique-increment=1\n"],
                # An unsplit shell word never rides as one token: the
                # space refuses here, the split tokens ride above.
                ["-c", "T11362.hs",
                 "-dunique-increment=-1 -dinitial-unique=16777215"],
        ):
            with self.subTest(argv=argv):
                self._refuses_adapter_error(
                    list(argv), pattern="unsupported|needs one nonempty")

    def test_negative_warning_probes_and_groups_refuse(self):
        # Deliberate invalid-warning probes (driver T11429/T12056/
        # T21682): GHC answers those with its own unrecognised-flag
        # diagnostic on the warning-emission lane, which this seam
        # deliberately lacks -- failing closed before exec instead of
        # forging a quietly passing compile. WarningCategory2..7 need
        # group/payload semantics plus multi-module elaboration that
        # live outside this seam (batch4 pin holds).
        for argv in (
                ["-c", "M.hs", "-Wfoo"],
                ["-c", "M.hs", "-Wbar"],
                ["-c", "M.hs", "-Wfoobar"],
                ["-c", "M.hs", "-Wfoo=bar"],
                ["-c", "M.hs", "-Werror=foo"],
                ["-c", "M.hs", "-Werror=x-dangerous"],
                ["-c", "M.hs", "-Werror=warnings-deprecations"],
                ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
                ["-c", "M.hs", "-Wwarn=extended-warnings"],
                ["-c", "M.hs", "-Wno-error=x-harmless"],
                ["-c", "M.hs", "-Wno-extended-warnings"],
                ["-c", "M.hs", "-Wextended-warnings"],
                ["-c", "M.hs", "-Wdeprecations"],
                ["-c", "M.hs", "-Wwarnings-deprecations"],
                ["--make", "WarningCategory1", "-v0", "-Werror",
                 "-Wno-x-harmless", "-Wwarn=x-mostly-harmless",
                 "-Werror=x-dangerous"],
                ["--make", "WarningCategory1", "-v0", "-Wall",
                 "-Werror", "-Wno-extended-warnings"],
        ):
            with self.subTest(argv=argv):
                self._refuses_adapter_error(list(argv))

    def test_negative_native_preprocessor_and_output_lanes_refuse(self):
        # No native codegen lane (w172/w258 pins hold), no custom
        # preprocessor lane (live only as -pgmF pragma companions,
        # and -pgmF names an arbitrary program to exec), and no
        # output-dir lane (the lone -outputdir compile row is the
        # refused cmm_src T9050 lane).
        for argv in (
                ["-c", "M.hs", "-fasm"],
                ["-c", "M.hs", "-fllvm"],
                ["-c", "M.hs", "-fvia-c"],
                ["-c", "M.hs", "-fPIC"],
                ["-c", "M.hs", "-fpic"],
                ["-c", "M.hs", "-F"],
                ["-c", "M.hs", "-pgmF", "prog"],
                ["-c", "M.hs", "-pgmF=/bin/cpp"],
                ["--make", "-o", "prog", "Main.hs", "-outputdir", "out"],
                ["--make", "-o", "prog", "Main.hs", "-outputdir=."],
                ["--make", "-o", "prog", "Main.hs", "-outputdir=out"],
                ["--make", "-o", "prog", "Main.hs", "-hidir", "hi"],
                ["--make", "-o", "prog", "Main.hs", "-odir", "o"],
        ):
            with self.subTest(argv=argv):
                self._refuses_adapter_error(list(argv))

    def test_negative_heap_misconfig_refuses_both_seams(self):
        bad = ("-Xmx", "-Xmxfoo", "-Xmx4gg", "-Xmx4.5g", "-Xmx-4g",
               "-Xmx 4g", "-Xmx4 g", "4g", "-Xms4g", "--Xmx4g",
               "-Xmx4g -Xmx2g", "-Xmx0x10", "-XX:MaxHeap=4g")
        for flag in bad:
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError):
                    adapter.resident_worker_heap(
                        {"GHC_JVM_RUNNER_HEAP": flag})
                with self.assertRaises(wrapper.Refused):
                    wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": flag})
        with tempfile.TemporaryDirectory() as tmpd:
            jar = Path(tmpd) / "target.jar"
            _write_target_jar(jar)
            env = {"PATH": "/usr/bin:/bin",
                   "GHC_JVM_RUNNER_HEAP": "-Xmxbanana"}
            with mock.patch.object(wrapper, "resolve_java",
                                   return_value="/fake/java"), \
                 mock.patch.object(wrapper, "runtime_profile",
                                   return_value="/fake/profile.sb"), \
                 mock.patch("os.execve") as execve:
                self.assertEqual(wrapper.main([str(jar)], dict(env)), 2)
                execve.assert_not_called()

    def test_negative_worker_heap_misconfig_refuses(self):
        with tempfile.TemporaryDirectory() as tmpd:
            root = Path(tmpd)
            java_home = root / "jdk"
            (java_home / "bin").mkdir(parents=True)
            _write_exe(java_home / "bin" / "java",
                       "#!%s\n" % sys.executable)
            target = _installed_target(root / "prefix", java_home)
            with self.assertRaises(adapter.AdapterError):
                adapter.resident_worker_heap(
                    {"GHC_JVM_RUNNER_HEAP": "-Xmxbanana"})


if __name__ == "__main__":
    unittest.main()
