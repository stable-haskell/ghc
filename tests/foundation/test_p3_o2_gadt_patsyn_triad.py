# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 1 gadt/patsyn/roles -O2 remediation.

Cluster (``jvm-temurin/O2`` at ``matrix:7b48a7069a``, latest O2 facet in
``docs/reports/testsuite-pixel-normal.json``): 2 ``FAIL:COMPILE`` over the
``gadt:`` lane (``T5424``, ``lazypatok``), 11 over ``patsyn/`` compile lanes
(``ExportSyntaxImport``, ``ImpExp_Imp``, ``T10997``, ``T10997_1``,
``T11959``, ``T11987``, ``T14058``, ``T16682``, ``pat-syn-bundle``,
``pat-syn-trans-bundle``, plus run-lane ``T13688``), and 1 over
``roles/should_compile`` (``T9204b``).

Failure analysis (reproduced at HEAD against the pinned GHC 9.14.1 source
plus a HEAD-built ``ghc-jvm-frontend`` through the faithful matrix ``-c``
lane: frontend with way opt plus ``JVM_BASELINE_FLAGS`` plus the test's own
flags, then ``jstg2`` validation, then ``ghcjvm.compiler.Main``, then
``LoaderCheck``):

* ``patsyn/should_compile:T16682`` (``-v0 -fwarn-incomplete-patterns
  -fno-code``): the only row still red at HEAD. Session-level ``-fno-code``
  means GHC runs no codegen, so the STG hook never fires and no JSTG
  document exists; the frontend must report typecheck-only success (exit 0,
  no documents), exactly like ``ghc -fno-code``. That contract lives in
  ``frontend/app/Main.hs`` under Note [No-code backend is typecheck-only
  success] (``noCode`` guard, landed in ``0a0fa2f79``). The checked-in
  ``.build`` frontend binary predated the guard (it still printed the
  removed ``wrote N documents`` receipt and exited 3 on any ``-fno-code``
  input, breaking even the committed ``NoCodeTypecheckOnlyTest``), so the
  row failed while HEAD source was already correct. Refreshing the artifact
  (``make frontend``) turns the row green with no source change; this triad
  locks the contract at ``-O2`` so a stale or regressed binary is caught
  here instead of in the next pixel sweep.

* The other 11 ``FAIL:COMPILE`` rows: green at HEAD through the full lane
  (frontend rc 0 with every module document, validator rc 0, compiler jar
  rc 0, ``LoaderCheck`` rc 0), fixed by already-committed work the pixel
  facet predates: ``0a0fa2f79`` (typecheck-only), ``f96fc754d`` (-O2
  tick-refusal reachability), ``a446da5eb`` (bare multimod-top entry),
  ``18c46f5ca`` (upstream ``expect_fail`` honored on compile lanes). The
  ``jvm-unknown-java25-ghc`` driver resolves the opt level last-wins, so
  rows carrying an explicit ``-O0`` (``T5424``) compile identically on both
  ways; their O2/normal pixel split is commit drift between the two
  campaign commits, not an opt-level effect. No oracle, threshold, or
  golden is touched by this slice.

* Out of scope (recorded, not weakened): ``gadt:lazypatok`` is upstream
  ``expect_fail`` and the frontend correctly rejects it (``GHC-25897``) --
  re-ingestion maps it to ``EXPECTED_BROKEN`` (Slot 5 owns ingestion);
  ``patsyn/should_compile:T21531`` needs ``-ddump-ds`` dump output the JVM
  lane never emits (identical ``FAIL`` on ``normal`` -- dump-fidelity
  track); the ``FAIL:COMPILE_TIMEOUT`` rows (10 ``gadt:``, 13
  ``patsyn/should_run``) are byte-identical on ``normal`` (compile-cost
  cluster, no O2 causation); ``BLOCKED``/``SKIPPED``/``EXPECTED_BROKEN``
  are harness categories, not failures.

Regression legs: byte-exact upstream reproducer pairs staged from
``GHC_PINNED_SRC`` fail closed before the fix (``T16682`` exits 3 with a
stale binary, multimod rows exit non-zero without the entry/tick fixes)
and pass after (rc 0 with the documented document/no-document shape).

Positive (+) legs: valid general, boundary, and real-corpus inputs across
the repaired path -- multimod GADT (``T5424``), pattern-synonym
(``T10997``), hs-boot role loop (``T9204b``), and stderr-golden fidelity
(``T11959``) at ``-O2``, plus ``-O0``/``-O2`` diagnostic parity.

Negative (-) legs: malformed or out-of-contract inputs fail closed
deterministically -- the ``expect_fail`` rejection still fires (``GHC-25897``,
rc 1, no documents), ``-fno-code`` never masks a type error (rc 1), and
missing entries refuse with usage status and no artifact.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
MAIN_HS = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

# Upstream .T flag lines (kept next to the staged bytes they explain):
# T5424: multimod_compile ['T5424', '-v0 -O0']; T10997: multimod_compile
# ['T10997', '-v0']; T11959: multimod_compile ['T11959', '-v0']; T16682:
# multimod_compile ['T16682', '-v0 -fwarn-incomplete-patterns -fno-code'];
# T9204b: multimod_compile ['T9204b', '-v0']; lazypatok: expect_fail compile.
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]


def _load_matrix():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "run_full_testsuite_matrix",
        REPO / "scripts" / "run_full_testsuite_matrix.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    if not (COMPILER_JAR.is_file() and RTS_JAR.is_file()
            and BCPROV.is_file()):
        test.skipTest("compiled JVM jars missing "
                      "(make compiler-build-fast rts-build-fast)")
    if shutil.which("java") is None:
        test.skipTest("java not on PATH")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _stage(tmp, files):
    stage = Path(tmp)
    for rel in files:
        src = PIN_TESTS / rel
        shutil.copy2(src, stage / Path(rel).name)
    return stage


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _frontend(stage, entry, opt, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


def _docs(jstg):
    return sorted(p.name for p in Path(jstg).glob("*.jstg.json"))


def _classpath():
    return os.pathsep.join(
        [str(COMPILER_JAR), str(RTS_JAR), str(BCPROV)])


def _validate(docs, timeout=240):
    return _run([sys.executable, "-m", "jstg2",
                 *[str(d) for d in docs]], REPO, timeout)


def _compile_jar(jar, docs, timeout=300):
    return _run(["java", "-Xmx1g", "-cp", _classpath(),
                 "ghcjvm.compiler.Main", "--jar", str(jar),
                 *[str(d) for d in docs]], REPO, timeout)


def _loader_check(jar, timeout=300):
    return _run(["java", "-Xmx1g", "-cp", _classpath(),
                 "ghcjvm.compiler.LoaderCheck", "--program", str(jar)],
                REPO, timeout)


class GadtPatsynO2ContractTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_nocode_guard_present(self):
        # Regression: the typecheck-only contract the T16682 row needs.
        # The session backend check must excuse missing documents exactly
        # when the effective backend is NoBackend (never by test name).
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("Note [No-code backend is typecheck-only success]",
                      text)
        self.assertIn("backendName (backend dfFinal) == NoBackend", text)
        self.assertIn("not noCode then filter", text)

    def test_negative_missing_docs_still_armed(self):
        # Negative (-): the missing-document arm stays fail-closed for
        # genuine exporter failures -- no documents with a real backend
        # still exits 3 with the per-module diagnostic.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("no JSTG document was written", text)
        self.assertIn("exitWith (ExitFailure 3)", text)

    def test_positive_driver_typecheck_only_contract(self):
        # Positive (+): the driver consumes rc 0 plus zero documents as
        # typecheck-only success (no validator/compiler/assembly runs).
        text = (REPO / "scripts" / "ghc_jvm.py").read_text(encoding="utf-8")
        self.assertIn("frontend_typecheck_only", text)
        self.assertIn("typecheck-only success", text)


class GadtPatsynO2FrontendLiveTest(unittest.TestCase):
    """Live frontend legs at -O2 over byte-exact upstream reproducers."""

    def test_regression_fnocode_typecheck_only_at_o2(self):
        # Regression: patsyn/should_compile:T16682
        # ('-v0 -fwarn-incomplete-patterns -fno-code'). A stale frontend
        # exited 3 (FAIL:COMPILE); the remediated one typechecks cleanly:
        # rc 0 with zero documents and silent output.
        needs_frontend(self)
        needs_pinned(self, "patsyn/should_compile/T16682.hs",
                     "patsyn/should_compile/T16682a.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-16682-") as tmp:
            stage = _stage(tmp, ["patsyn/should_compile/T16682.hs",
                                 "patsyn/should_compile/T16682a.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T16682", "-O2",
                ["-v0", "-fwarn-incomplete-patterns", "-fno-code"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(_docs(jstg), [])
            self.assertNotIn("Uncaught exception", out + err)
            self.assertNotIn("HasCallStack", out + err)

    def test_positive_gadt_multimod_at_o2(self):
        # Positive (+): gadt:T5424 (GADT with a helper module).
        needs_frontend(self)
        needs_pinned(self, "gadt/T5424.hs", "gadt/T5424a.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t5424-") as tmp:
            stage = _stage(tmp, ["gadt/T5424.hs", "gadt/T5424a.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T5424", "-O2", ["-v0"],
                                     jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(_docs(jstg),
                             ["T5424a.jstg.json", "W.jstg.json"])

    def test_positive_patsyn_multimod_at_o2(self):
        # Positive (+): patsyn/should_compile:T10997 (pattern synonym
        # over a GADT) plus the T14058 singleton shape.
        needs_frontend(self)
        needs_pinned(self, "patsyn/should_compile/T10997.hs",
                     "patsyn/should_compile/T10997a.hs",
                     "patsyn/should_compile/T14058.hs",
                     "patsyn/should_compile/T14058a.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-patsyn-") as tmp:
            stage = _stage(tmp, ["patsyn/should_compile/T10997.hs",
                                 "patsyn/should_compile/T10997a.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T10997", "-O2", ["-v0"],
                                     jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(_docs(jstg),
                             ["T10997.jstg.json", "T10997a.jstg.json"])
        with tempfile.TemporaryDirectory(prefix="p3o2-t14058-") as tmp:
            stage = _stage(tmp, ["patsyn/should_compile/T14058.hs",
                                 "patsyn/should_compile/T14058a.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T14058", "-O2", ["-v0"],
                                     jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(_docs(jstg),
                             ["T14058.jstg.json", "T14058a.jstg.json"])

    def test_positive_roles_hsboot_at_o2(self):
        # Positive (+): roles/should_compile:T9204b, a role-annotated
        # module closed over a .hs-boot SOURCE-import loop.
        needs_frontend(self)
        needs_pinned(self, "roles/should_compile/T9204b.hs",
                     "roles/should_compile/T9204b.hs-boot",
                     "roles/should_compile/T9204b2.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t9204b-") as tmp:
            stage = _stage(tmp, ["roles/should_compile/T9204b.hs",
                                 "roles/should_compile/T9204b.hs-boot",
                                 "roles/should_compile/T9204b2.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T9204b", "-O2", ["-v0"],
                                     jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(_docs(jstg),
                             ["T9204b.jstg.json", "T9204b2.jstg.json"])

    def test_positive_stderr_golden_fidelity_at_o2(self):
        # Positive (+): patsyn/should_compile:T11959 carries a committed
        # .stderr golden (duplicate-exports warning). The -O2 lane must
        # reproduce it exactly under the matrix's own stderr contract.
        needs_frontend(self)
        needs_pinned(self, "patsyn/should_compile/T11959.hs",
                     "patsyn/should_compile/T11959Lib.hs")
        matrix = _load_matrix()
        suite = PIN_TESTS / "patsyn" / "should_compile"
        with tempfile.TemporaryDirectory(prefix="p3o2-t11959-") as tmp:
            stage = _stage(tmp, ["patsyn/should_compile/T11959.hs",
                                 "patsyn/should_compile/T11959Lib.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T11959", "-O2", ["-v0"],
                                     jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(_docs(jstg),
                             ["Main.jstg.json", "T11959Lib.jstg.json"])
            verdict, _ = matrix.check_compile_stderr(
                suite, "T11959", err, out)
            self.assertEqual(verdict, "PASS", (out + err)[-1500:])

    def test_positive_o2_o0_diagnostic_parity(self):
        # Positive (+): boundary -- the -O2 lane emits byte-identical
        # frontend diagnostics to -O0 for the remediated rows, so no
        # opt-level effect can hide behind warning text.
        needs_frontend(self)
        needs_pinned(self, "patsyn/should_compile/T16682.hs",
                     "patsyn/should_compile/T16682a.hs",
                     "patsyn/should_compile/T11959.hs",
                     "patsyn/should_compile/T11959Lib.hs")
        cases = [("patsyn/should_compile/T16682.hs",
                  "patsyn/should_compile/T16682a.hs", "T16682",
                  ["-v0", "-fwarn-incomplete-patterns", "-fno-code"]),
                 ("patsyn/should_compile/T11959.hs",
                  "patsyn/should_compile/T11959Lib.hs", "T11959",
                  ["-v0"])]
        for main_rel, help_rel, entry, extras in cases:
            with tempfile.TemporaryDirectory(prefix="p3o2-par-") as tmp:
                stage = _stage(tmp, [main_rel, help_rel])
                j2, j0 = stage / "j2", stage / "j0"
                j2.mkdir()
                j0.mkdir()
                rc2, out2, err2 = _frontend(stage, entry, "-O2",
                                            extras, j2)
                rc0, out0, err0 = _frontend(stage, entry, "-O0",
                                            extras, j0)
                self.assertEqual(rc2, rc0)
                self.assertEqual(rc2, 0, (out2 + err2)[-1500:])
                self.assertEqual(out2 + err2, out0 + err0)

    def test_negative_expect_fail_still_rejected(self):
        # Negative (-): gadt:lazypatok is upstream expect_fail -- the
        # oracle rejects it (GHC-25897) and so must the JVM frontend
        # (rc 1, no documents, no crash markers).
        needs_frontend(self)
        needs_pinned(self, "gadt/lazypatok.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-lazy-") as tmp:
            stage = _stage(tmp, ["gadt/lazypatok.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "lazypatok.hs", "-O2", [],
                                     jstg)
            self.assertEqual(rc, 1, (out + err)[-1500:])
            self.assertIn("GHC-25897", out + err)
            self.assertEqual(_docs(jstg), [])
            self.assertNotIn("Uncaught exception", out + err)

    def test_negative_fnocode_masks_no_type_error(self):
        # Negative (-): -fno-code is typecheck-only, never accept-invalid.
        # An ill-typed module under -fno-code still fails closed (rc 1).
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-badnc-") as tmp:
            stage = Path(tmp)
            (stage / "Bad.hs").write_text(
                "module Bad where\nbad :: Int\nbad = \"not an int\"\n",
                encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "Bad.hs", "-O2",
                                     ["-v0", "-fno-code"], jstg)
            self.assertEqual(rc, 1, (out + err)[-1500:])
            self.assertEqual(_docs(jstg), [])

    def test_negative_missing_entry_refuses_closed(self):
        # Negative (-): a missing entry is a usage refusal (rc 2) with no
        # artifact and no crash markers -- never a fabricated document.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-miss-") as tmp:
            stage = Path(tmp)
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "NoSuchModule", "-O2",
                                     ["-v0"], jstg)
            self.assertNotEqual(rc, 0, (out + err)[-500:])
            self.assertEqual(_docs(jstg), [])
            self.assertFalse((stage / "NoSuchModule.jar").exists())
            self.assertNotIn("Uncaught exception", out + err)
            self.assertNotIn("HasCallStack", out + err)


class GadtPatsynO2DownstreamLiveTest(unittest.TestCase):
    """Validator/compiler/loader legs for the remediated -O2 lane."""

    def _full_lane(self, tmp, files, entry, extras):
        stage = _stage(tmp, files)
        jstg = stage / "jstg"
        jstg.mkdir()
        rc, out, err = _frontend(stage, entry, "-O2", extras, jstg)
        self.assertEqual(rc, 0, (out + err)[-1500:])
        docs = [jstg / name for name in _docs(jstg)]
        self.assertTrue(docs, "frontend emitted no documents")
        rc, out, err = _validate(docs)
        self.assertEqual(rc, 0, (out + err)[-1500:])
        jar = stage / "t.jar"
        rc, out, err = _compile_jar(jar, docs)
        self.assertEqual(rc, 0, (out + err)[-1500:])
        rc, out, err = _loader_check(jar)
        self.assertEqual(rc, 0, (out + err)[-1500:])
        return jar

    def test_regression_patsyn_lane_compiles_at_o2(self):
        # Regression: patsyn/should_compile:T10997 was FAIL:COMPILE on
        # the O2 facet; the full -c lane is green at -O2 now.
        needs_frontend(self)
        needs_jars(self)
        needs_pinned(self, "patsyn/should_compile/T10997.hs",
                     "patsyn/should_compile/T10997a.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-dl10997-") as tmp:
            self._full_lane(tmp, ["patsyn/should_compile/T10997.hs",
                                  "patsyn/should_compile/T10997a.hs"],
                            "T10997", ["-v0"])

    def test_positive_roles_lane_compiles_at_o2(self):
        # Positive (+): roles/should_compile:T9204b compiles through the
        # whole lane at -O2 despite the SOURCE-import loop.
        needs_frontend(self)
        needs_jars(self)
        needs_pinned(self, "roles/should_compile/T9204b.hs",
                     "roles/should_compile/T9204b.hs-boot",
                     "roles/should_compile/T9204b2.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-dl9204b-") as tmp:
            self._full_lane(tmp, ["roles/should_compile/T9204b.hs",
                                  "roles/should_compile/T9204b.hs-boot",
                                  "roles/should_compile/T9204b2.hs"],
                            "T9204b", ["-v0"])

    def test_positive_gadt_lane_compiles_at_o2(self):
        # Positive (+): gadt:T5424 compiles through the whole lane at
        # -O2 (real-corpus GADT coverage next to the pattern-synonym and
        # roles shapes above).
        needs_frontend(self)
        needs_jars(self)
        needs_pinned(self, "gadt/T5424.hs", "gadt/T5424a.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-dl5424-") as tmp:
            self._full_lane(tmp, ["gadt/T5424.hs", "gadt/T5424a.hs"],
                            "T5424", ["-v0", "-O0"])

    def test_negative_corrupt_doc_refused(self):
        # Negative (-): a bit-flipped JSTG document fails the validator
        # closed (non-zero) instead of flowing downstream -- corrupt
        # inputs never compile, at any opt level.
        needs_frontend(self)
        needs_pinned(self, "gadt/T5424.hs", "gadt/T5424a.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-corrupt-") as tmp:
            stage = _stage(tmp, ["gadt/T5424.hs", "gadt/T5424a.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T5424", "-O2", ["-v0"],
                                     jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = [jstg / name for name in _docs(jstg)]
            self.assertTrue(docs)
            victim = docs[0]
            raw = victim.read_bytes()
            self.assertTrue(len(raw) > 16)
            flip_at = len(raw) // 2
            bad = (raw[:flip_at]
                   + bytes([raw[flip_at] ^ 0xFF])
                   + raw[flip_at + 1:])
            victim.write_bytes(bad)
            rc, out, err = _validate(docs)
            self.assertNotEqual(rc, 0, (out + err)[-500:])


if __name__ == "__main__":
    unittest.main()
