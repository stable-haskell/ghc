# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: slot-7 real/ corpus.

Defect class (``d3-w89-nofib-norm-118-dedup`` campaign, run at commit
``7b48a706``): six ``real/`` benchmarks failed genuine GHC 9.14 native
compilation while ``real/maillist`` failed the JVM run:

* ``real/grep``, ``real/hpg``, ``real/lift``, ``real/linear``,
  ``real/mkhprog`` — every one a ``Main.lhs`` plus a
  ``NofibUtils.hs -> ../../common/NofibUtils.hs`` symlink — failed
  native compilation with the recorded settings-baked ``unlit`` error::

      ghc: Literate pre-processor: could not execute:
      `.../ghc-jvm-native-oracle-9.14/lib/../bin/unlit'

  while their JVM twins compiled ``ok`` (the frontend consumes the
  Python-unliterated ``.hs`` twins, never the external ``unlit``).
  Fixed at HEAD by the ``-pgmL`` companion injection (``7161bf38``):
  ``resolve_unlit_companion`` finds the same-toolchain
  ``e4-host-ghc/bin/unlit`` and ``compile_native`` carries
  ``-pgmL<unlit>`` for ``.lhs`` plans.

* ``real/ben-raytrace`` failed on both sides with
  ``Could not find module 'System.Random.Stateful'`` (vendored
  tarballs absent in that environment — the strict allowlist
  fail-closed path). Fixed at HEAD by ``_NOFIB_SRC_DEPS`` staging
  (``6a3d5e46``); with the pinned tarballs present both compilers
  resolve the identical vendored sources.

* ``real/maillist`` compiled on both sides but every JVM fork died
  (``status=-9``/``ended=timeout``) at norm speed: the IO-bound
  ``replicateM_ 100`` leg legitimately burns several CPU seconds per
  wall second on the 4-wide JVM while the sandbox budget counted one.
  Fixed at HEAD by ``jvm_cpu_seconds`` scaling (``6a3d5e46``).

This triad pins the slot-7 corpus wiring at campaign shape — the exact
five ``Main.lhs`` benchmarks through the real ``stage_benchmark`` +
``compile_native`` path (not synthetic probes), the ``.hs``-never-gains
a flag boundary, the dangling-symlink fail-closed shape the five share
via ``common/NofibUtils.hs``, and the zero benchmark-name branching
rule (INV-QUAL-006) over the compile/staging helpers — plus a live
``ben-raytrace`` native leg through the real vendored-deps staging.

Regression legs anchor failing-first: with the companion wiring
disabled the staged ``real/grep`` corpus fails with the exact recorded
``unlit`` blocker; with it, all five compile. Heavy legs need the real
pinned oracle and a real nofib tree (``NOFIB_ROOT`` env or
``discover_nofib_root``) and skip honestly otherwise; data absence is
never green.
"""

from __future__ import annotations

import inspect
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402

#: The five slot-7 literate benchmarks: ``Main.lhs`` + symlinked
#: ``common/NofibUtils.hs`` in every directory.
SLOT7_LHS = ("grep", "hpg", "lift", "linear", "mkhprog")

#: Slot-7 ``.hs`` benchmarks: never gain a literate flag.
SLOT7_HS = ("maillist", "ben-raytrace")

#: All slot-7 names (regression scope + no-special-casing scope).
SLOT7_ALL = SLOT7_LHS + SLOT7_HS

#: Canonical pinned oracle (single source: ``scripts/compiler_variants.py``
#: / ``Makefile`` ``PINNED_GHC``). Live legs skip honestly when absent.
PINNED_ORACLE = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi"
    "-ghc-jvm-native-oracle-9.14/bin/ghc"
)

#: Exact recorded pre-fix native blocker for the five (d3-w89).
UNLIT_BLOCKER = "could not execute"


def _nofib_tree() -> Path | None:
    """Slot-7 nofib tree: ``NOFIB_ROOT`` wins, else pinned discovery."""
    explicit = os.environ.get("NOFIB_ROOT")
    if explicit:
        candidate = Path(explicit)
        if (candidate / "real").is_dir():
            return candidate
        if (candidate / "nofib" / "real").is_dir():
            return candidate / "nofib"
        return None
    try:
        return nofib.discover_nofib_root()
    except FileNotFoundError:
        return None


def _stage_corpus(root: Path, tree: Path,
                  name: str) -> tuple[nofib.NofibBenchmark, dict]:
    """Stage ``real/<name>`` exactly like the campaign does.

    Mirrors ``run_benchmark`` staging: the ``hartel``-style group flag
    comes from the parent ``Makefile`` (``real/Makefile`` carries
    ``SUBDIRS``, so ``real/`` children stage group-shaped with
    ``src/``), and the plan feeds ``compile_native`` unchanged.
    """
    bench_dir = tree / "real" / name
    bench = nofib.NofibBenchmark(
        category="real",
        name=name,
        directory=bench_dir,
        make=nofib._read_makefile_assignments(bench_dir / "Makefile"),
    )
    is_group = bool(nofib._read_subdirs(bench_dir.parent / "Makefile"))
    plan = nofib.stage_benchmark(
        bench, root / f"stage-{name}", group=is_group)
    return bench, plan


def _campaign_native_flags(bench: nofib.NofibBenchmark, plan: dict,
                           ghc: str, timeout: float
                           ) -> tuple[list[str], list[str], dict]:
    """``(extra_flags, hc_opts, dep_staged)`` exactly like ``run_benchmark``.

    The ``dep_staged`` record is returned (not just consumed) so callers
    can fail closed with its note when vendored tarballs are absent.
    """
    bench_id = f"{bench.category}/{bench.name}"
    dep_staged = nofib.stage_nofib_deps(bench_id, plan, ghc, timeout)
    lang_flags, _, _ = nofib.language_flags(
        plan, bench.make.get("text", ""))
    if dep_staged["needs_xcpp"] and "-XCPP" not in lang_flags:
        lang_flags = [*lang_flags, "-XCPP"]
    hc_opts = nofib.strip_dep_packages(
        list(bench.make.get("hc_opts", [])), dep_staged["units"])
    return lang_flags, hc_opts, dep_staged


class Slot7RealRegressionTest(unittest.TestCase):
    """Regression: the exact d3-w89 blockers fail before / pass after."""

    def test_grep_without_companion_flag_reproduces_recorded_blocker(self):
        # Failing-first anchor with zero toolchain dependence: the staged
        # ``real/grep`` corpus through ``compile_native`` with the
        # companion wiring disabled reports the recorded ``unlit``
        # blocker (``compile-failed``, never skipped or weakened).
        tree = _nofib_tree()
        if tree is None:
            self.skipTest("no nofib tree (NOFIB_ROOT or discovery)")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _, plan = _stage_corpus(root, tree, "grep")

            def _fail_run_tracked(argv, *, cwd, env, timeout):
                self.assertNotIn("-pgmL", " ".join(argv))
                return subprocess.CompletedProcess(
                    argv, 1, b"",
                    b"ghc: Literate pre-processor: could not execute: "
                    b"`/fake/bin/unlit'\n")

            with mock.patch.object(nofib, "native_unlit_flags",
                                   return_value=[]):
                with mock.patch.object(nofib, "run_tracked",
                                        side_effect=_fail_run_tracked):
                    result = nofib.compile_native(
                        "/fake/ghc", plan, [], [],
                        root / "program_native", root / "obj", 300.0)
            self.assertEqual(result["status"], "compile-failed")
            self.assertIn(UNLIT_BLOCKER, result["note"])

    def test_dep_staged_roots_stay_paths_for_farm(self):
        # Regression for the secretary parity-check ``blocked:
        # harness-error`` (``'str' object has no attribute
        # 'iterdir'``): ``stage_nofib_deps`` stringified the vendored
        # roots while ``plan["roots"]`` is a ``list[Path]`` contract
        # (``stage_benchmark`` builds ``Path`` roots,
        # ``build_command(include_dirs: list[Path])`` declares it), so
        # ``farm_entries`` crashed on both sides before either
        # compiler ran. Staging must keep ``Path`` roots end to end.
        if not nofib._NOFIB_HACKAGE_TARBALLS.is_dir():
            self.skipTest("vendored tarballs absent")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            base = root / "stage"
            base.mkdir()
            (base / "Main.hs").write_text(
                "module Main where\nmain = putStrLn \"x\"\n",
                encoding="utf-8")
            (base / "runtime.dat").write_text("data", encoding="utf-8")
            plan = {"main": base / "Main.hs", "base": base,
                    "roots": [base], "hs_files": [base / "Main.hs"],
                    "c_files": []}
            staged = nofib.stage_nofib_deps(
                "spectral/secretary", plan, "/fake/ghc", 60.0)
            if not staged["roots"]:
                self.skipTest(
                    f"vendored tarballs absent: {staged['note']}")
            self.assertTrue(
                all(isinstance(entry, Path) for entry in plan["roots"]),
                [type(entry) for entry in plan["roots"]])
            # The exact crashing call from the campaign path.
            entries = nofib.farm_entries(plan)
            self.assertIn("runtime.dat",
                           [entry.name for entry in entries])

    def test_slot7_lhs_corpus_compiles_natively_with_companion(self):
        # Live passing-after legs over the exact d3-w89 corpus: every
        # slot-7 ``Main.lhs`` benchmark compiles under the real pinned
        # 9.14 oracle through the real ``compile_native`` path (real
        # Makefiles, real flags, symlinked ``NofibUtils.hs`` resolved
        # by campaign staging). Skips honestly without oracle or tree.
        if not (PINNED_ORACLE.is_file()
                and os.access(str(PINNED_ORACLE), os.X_OK)):
            self.skipTest(f"pinned oracle absent: {PINNED_ORACLE}")
        tree = _nofib_tree()
        if tree is None:
            self.skipTest("no nofib tree (NOFIB_ROOT or discovery)")
        ghc = str(PINNED_ORACLE)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name in SLOT7_LHS:
                with self.subTest(benchmark=name):
                    bench, plan = _stage_corpus(root, tree, name)
                    # The campaign never compiles a dangling symlink:
                    # ``copy2`` dereferences the ``common/NofibUtils.hs``
                    # links, so every staged source resolves to a file.
                    for path in plan["hs_files"]:
                        self.assertTrue(
                            path.is_file(),
                            f"dangling staged source: {path}")
                    extra_flags, hc_opts, _ = _campaign_native_flags(
                        bench, plan, ghc, 300.0)
                    result = nofib.compile_native(
                        ghc, plan, extra_flags, hc_opts,
                        root / f"program-{name}", root / f"obj-{name}",
                        600.0)
                    self.assertEqual(result["status"], "ok", result)
                    self.assertTrue(
                        (root / f"program-{name}").is_file())

    def test_ben_raytrace_compiles_natively_with_vendored_deps(self):
        # Live passing-after leg for the second d3-w89 blocker: with
        # the pinned Hackage tarballs present, ``real/ben-raytrace``
        # compiles natively with the vendored ``random``/``splitmix``/
        # ``parallel``/``primitive`` sources on ``-i`` (both compilers
        # resolve the identical sources). Fails closed with the
        # recorded missing-module note when tarballs are absent (never
        # a stub, never a skip-as-pass).
        if not (PINNED_ORACLE.is_file()
                and os.access(str(PINNED_ORACLE), os.X_OK)):
            self.skipTest(f"pinned oracle absent: {PINNED_ORACLE}")
        tree = _nofib_tree()
        if tree is None:
            self.skipTest("no nofib tree (NOFIB_ROOT or discovery)")
        ghc = str(PINNED_ORACLE)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bench, plan = _stage_corpus(root, tree, "ben-raytrace")
            extra_flags, hc_opts, dep_staged = _campaign_native_flags(
                bench, plan, ghc, 300.0)
            # The vendored roots ride the plan exactly like the
            # campaign: both compilers chase the same sources. When
            # the pinned tarballs are absent the staging note says so
            # and the honest outcome is a skip (never a stub, never a
            # pass on missing sources).
            if not any("dep-src" in str(r) for r in plan["roots"]):
                self.skipTest(
                    "vendored tarballs absent: "
                    f"{dep_staged['note']}")
            result = nofib.compile_native(
                ghc, plan, extra_flags, hc_opts,
                root / "program-ben-raytrace", root / "obj-ben-raytrace",
                900.0)
            self.assertEqual(result["status"], "ok", result)
            self.assertTrue((root / "program-ben-raytrace").is_file())


class Slot7RealPositiveTest(unittest.TestCase):
    """Positive (``+``): valid boundary and real-corpus behavior."""

    def test_hs_plans_never_gain_pgml(self):
        # ``real/maillist`` / ``real/ben-raytrace`` are pure ``.hs``:
        # no companion flag runs for them even when the settings-baked
        # gap is present and a ``PATH`` companion resolves (guards the
        # ``.lhs``-only check against a refactor that reorders it past
        # gap resolution).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            compat = root / "compat-bin"
            compat.mkdir()
            unlit = compat / "unlit"
            unlit.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            unlit.chmod(0o755)
            env = {"PATH": str(compat), "JVM_GHC_ISOLATED_TOOLS": ""}
            for name in SLOT7_HS:
                main = root / f"{name}-Main.hs"
                main.write_text(
                    "module Main where\nmain = putStrLn \"hs-ok\"\n",
                    encoding="utf-8")
                plan = {"main": main, "roots": [root],
                        "hs_files": [main], "c_files": []}
                with mock.patch.dict(os.environ, env, clear=False):
                    with mock.patch.object(
                            nofib, "native_libdir",
                            return_value=str(root / "lib")):
                        self.assertEqual(
                            nofib.native_unlit_flags("/fake/ghc", plan),
                            [])

    def test_lhs_argv_carries_exactly_one_attached_flag(self):
        # The override travels as one attached argv word
        # (``-pgmL<unlit>``, never split), plus the campaign's
        # ``-main-is`` — pinned at the argv level with a hermetic
        # fake toolchain.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            obin = root / "oracle" / "bin"
            obin.mkdir(parents=True)
            for tool in ("ghc", "unlit"):
                exe = obin / tool
                exe.write_text("#!/bin/sh\nexit 0\n",
                               encoding="utf-8")
                exe.chmod(0o755)
            # The fake compiler ships only ``ghc`` in ``bin/`` while its
            # libdir points elsewhere, so the settings-baked
            # ``../bin/unlit`` is missing (the gap) and the sibling
            # ``unlit`` beside ``ghc`` is the resolving companion.
            libdir = root / "fakelib"
            libdir.mkdir(parents=True)
            main = root / "Main.lhs"
            main.write_text(
                "> module Main where\n>\n> main = putStrLn \"x\"\n",
                encoding="utf-8")
            plan = {"main": main, "roots": [root],
                    "hs_files": [main], "c_files": []}
            seen: dict = {}

            def _ok_run_tracked(argv, *, cwd, env, timeout):
                seen["argv"] = list(argv)
                (root / "program_native").touch()
                return subprocess.CompletedProcess(argv, 0, b"", b"")

            with mock.patch.object(nofib, "native_libdir",
                                    return_value=str(libdir)):
                with mock.patch.object(nofib, "run_tracked",
                                        side_effect=_ok_run_tracked):
                    result = nofib.compile_native(
                        str(obin / "ghc"), plan, [], [],
                        root / "program_native", root / "obj", 300.0)
            self.assertEqual(result["status"], "ok")
            pgml = [tok for tok in seen["argv"]
                    if tok.startswith("-pgmL")]
            self.assertEqual(len(pgml), 1)
            self.assertEqual(pgml[0], "-pgmL" + str(obin / "unlit"))
            self.assertIn("-main-is", seen["argv"])

    def test_source_wiring_pinned(self):
        # The campaign path carries the override for ``.lhs`` only:
        # pinned in source so a refactor cannot silently drop it.
        text = (ROOT / "scripts" / "run_nofib.py").read_text(
            encoding="utf-8")
        self.assertIn("argv += native_unlit_flags(ghc, plan)", text)
        self.assertIn('return "-pgmL" + resolved_unlit', text)
        self.assertIn('suffix == ".lhs"', text)


class Slot7RealNegativeTest(unittest.TestCase):
    """Negative (``-``): corrupt/absent inputs fail closed, loudly."""

    def test_dangling_symlink_source_fails_closed(self):
        # Refusal shape for the symlink class all five slot-7
        # benchmarks share: a dangling ``.hs`` symlink beside a
        # ``Main.lhs`` must never crash the stager and must never
        # silently pass — the stager skips the unresolvable entry and
        # the downstream compile reports the missing module
        # (``compile-failed``, never ``ok``, never an exception).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bench_dir = root / "bench"
            bench_dir.mkdir()
            (bench_dir / "Main.lhs").write_text(
                "> module Main where\n>\n> import Helper\n"
                "> main = putStrLn Helper.msg\n",
                encoding="utf-8")
            dangling = bench_dir / "Helper.hs"
            try:
                dangling.symlink_to(root / "does-not-exist" / "Helper.hs")
            except OSError as exc:
                self.skipTest(f"symlinks unavailable: {exc}")
            bench = nofib.NofibBenchmark(
                category="real",
                name="symlink-probe",
                directory=bench_dir,
                make=nofib._read_makefile_assignments(
                    bench_dir / "Makefile"),
            )
            # Staging itself never raises on the corrupt entry.
            plan = nofib.stage_benchmark(
                bench, root / "stage", group=False)
            self.assertNotIn(
                "Helper",
                [path.stem for path in plan["hs_files"]])

            def _missing_module(argv, *, cwd, env, timeout):
                return subprocess.CompletedProcess(
                    argv, 1, b"",
                    b"Main.lhs:5:1: error: Could not find module 'Helper'\n")

            with mock.patch.object(nofib, "native_unlit_flags",
                                   return_value=[]):
                with mock.patch.object(nofib, "run_tracked",
                                        side_effect=_missing_module):
                    result = nofib.compile_native(
                        "/fake/ghc", plan, [], [],
                        root / "program_native", root / "obj", 300.0)
            self.assertEqual(result["status"], "compile-failed")
            self.assertIn("Helper", result["note"])

    def test_no_benchmark_name_branching_in_compile_path(self):
        # INV-QUAL-006: the fix is general literate-Haskell handling —
        # no slot-7 benchmark name steers the compile/staging helpers
        # (vendored-dep *data* tables name benchmarks by design and are
        # outside this span).
        helpers = "".join(
            inspect.getsource(getattr(nofib, name))
            for name in ("native_libdir", "resolve_unlit_companion",
                         "unlit_pgm_flag_for_ghc", "native_unlit_flags",
                         "stage_benchmark", "compile_native",
                         "split_hc_opts", "language_flags"))
        for name in SLOT7_ALL:
            self.assertNotIn(
                name, helpers,
                f"benchmark name {name!r} steers generic handling")


if __name__ == "__main__":
    unittest.main()
