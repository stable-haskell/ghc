# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-10-4A.

Defect: the JVM pipeline failed every testsuite entry compiled with an
effective no-code backend (``-fno-code`` on the command line or via an
``OPTIONS_GHC`` pragma) where the pinned oracle succeeds. The frontend
accepted the flag, GHC typechecked cleanly, the codegen hook never fired,
and the driver then failed closed -- frontend exit 3 (``no JSTG document
was written``) and, past that, driver exit 1 (``frontend produced no JSTG
document``) -- where ``ghc -fno-code`` exits 0.

Triage over ``docs/reports/testsuite-pixel-normal.json`` (``optasm``:
``stock-ghc-oracle`` PASS against ``jvm-temurin`` FAIL/FAIL:COMPILE,
replayed through the current ``extract_frontend_passthrough`` +
``extract_opt_level`` + unknown-token classification so the ``3149ffada``
/ ``539297c22`` / ``5693037e2`` / ``86bd187db`` / ``6fbcf2ffc`` shapes
stay excluded) leaves exactly this row at the frontend boundary: 17
entries (15 ``hiefile/should_compile`` + ``driver:T8101`` +
``parser/should_compile:read039``) whose ``hc`` line carries a literal
``-fno-code`` token. Ground truth was reproduced locally: the pinned
oracle compiles ``hie007.hs`` / ``T8101.hs`` / ``read039.hs`` with
``-fno-code`` to exit 0, while the real frontend exited 3 with byte
``no JSTG document was written`` (now 0 with byte-identical
stdout+stderr on ``hie007`` and ``read039``).

The fix gives the effective ``NoBackend`` session a typecheck-only
success lane (see Note [No-code backend is typecheck-only success] in
``frontend/app/Main.hs``): the frontend exits 0 with no documents after
a successful load, and both drivers (``executable_build`` in
``scripts/ghc_jvm.py``, ``DriverPipeline.run``) treat ``frontend rc 0 +
no documents`` as the whole result -- no validator, compiler, assembly,
or publish stage runs and no artifact is produced. ``--jstg-only`` keeps
its own stricter boundary (literal and effective ``-fno-code`` are still
refused loudly there). No oracle, normalizer, or golden is touched.

Regression leg: the exact failing-first ``-fno-code`` repro -- the
cluster is exactly the 17 catalog ids whose ``hc`` carries the token,
every one of them FAIL/FAIL:COMPILE in the pixel report while stock
passes, and the ``hie007`` matrix argv carries ``-fno-code`` through to
the frontend-bound extras (the condition the fix keys on).

Positive (+) leg: valid boundary and real-corpus inputs behave exactly
-- the ``frontend_typecheck_only`` truth table (rc 0 with no documents
succeeds; documents present take the normal lane), and every one of the
17 cluster entries is a ``compile`` runner whose companions (``-Wall``,
``-ddump-hie``, ``-fwrite-ide-info``) ride along verbatim.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- a nonzero frontend status with no documents is
never masked as success, documents present never take the typecheck-only
lane (even when ``-fno-code`` merely rides as a downstream-phase value
such as ``-optc -fno-code``), and ``-fno-code`` lookalikes are never
mistaken for the backend flag by the extractor.
"""

import importlib.util
import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")

# The exact failing-first cluster: every stock-PASS / jvm-FAIL row whose
# catalog ``hc`` line carries a literal ``-fno-code`` token (prior-fixed
# -w/-v0/-package-db/-with-rtsopts/.c shapes excluded, as in triage).
FNO_CODE_CLUSTER = frozenset({
    "driver:T8101",
    "hiefile/should_compile:CPP",
    "hiefile/should_compile:Constructors",
    "hiefile/should_compile:Scopes",
    "hiefile/should_compile:T18425",
    "hiefile/should_compile:T22416",
    "hiefile/should_compile:T24493",
    "hiefile/should_compile:hie001",
    "hiefile/should_compile:hie003",
    "hiefile/should_compile:hie004",
    "hiefile/should_compile:hie005",
    "hiefile/should_compile:hie006",
    "hiefile/should_compile:hie007",
    "hiefile/should_compile:hie008",
    "hiefile/should_compile:hie009",
    "hiefile/should_compile:hie010",
    "parser/should_compile:read039",
})


def _catalog():
    return {t["id"]: t for t in json.loads(
        (REPO / "docs/testing/testsuite-catalog.json").read_text(
            encoding="utf-8"))["tests"]}


def _pixel_runs():
    return {r["target"] + ":" + r["way"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _prior_fixed(toks):
    return ("-w" in toks or "-v0" in toks or "-package-db" in toks
            or "-with-rtsopts" in toks
            or any(Path(x).suffix in (".c", ".s", ".S", ".cmm", ".o", ".a")
                   for x in toks))


def _frontend_bound(argv):
    """Split a matrix driver argv exactly like ``executable_command``.

    Returns ``(rest, extra)``: ``extra`` is the frontend-bound set --
    the passthrough ``extra`` plus the surviving GHC-namespaced
    ``-d``/``-f``/``-W``/``-X`` single tokens the driver forwards
    verbatim (``scripts/ghc_jvm.py``). Raises on extractor errors so a
    silently-misparsed argv can never read as a pass.
    """
    rest, extra, _verbose, pass_err = ghc_jvm.extract_frontend_passthrough(argv)
    assert pass_err is None, pass_err
    rest, _opt, opt_err = ghc_jvm.extract_opt_level(rest)
    assert opt_err is None, opt_err
    extra = list(extra)
    for tok in rest:
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extra.append(tok)
    return rest, extra


class FnoCodeRegressionTest(unittest.TestCase):
    """Regression leg: the exact failing-first -fno-code repro."""

    def test_cluster_is_exactly_the_fno_code_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-FAIL(FAIL:COMPILE) optasm row, the ones whose hc carries a
        # literal -fno-code token are exactly the 17-entry cluster --
        # the excluded prior slices stay excluded and nothing else
        # moves. Pre-fix every one of these died as FAIL:COMPILE where
        # the oracle exits 0.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm = runs["jvm-temurin:optasm"]
        found = set()
        for key, verdict in stock.items():
            if verdict != "PASS" or jvm.get(key) not in ("FAIL", "FAIL:COMPILE"):
                continue
            test = byid.get(key, {})
            hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
            toks = hc.split()
            if _prior_fixed(toks):
                continue
            if "-fno-code" in toks:
                found.add(key)
        self.assertEqual(found, set(FNO_CODE_CLUSTER))

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row is FAIL or FAIL:COMPILE on jvm-temurin
        # optasm while stock-ghc-oracle normal passes it.
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm = runs["jvm-temurin:optasm"]
        for key in sorted(FNO_CODE_CLUSTER):
            with self.subTest(key=key):
                self.assertEqual(stock.get(key), "PASS")
                self.assertIn(jvm.get(key), ("FAIL", "FAIL:COMPILE"))

    def test_hie007_argv_carries_fno_code_to_frontend(self):
        # Exact repro at the driver boundary: the hie007 matrix argv
        # parses cleanly and -fno-code lands in the frontend-bound
        # extras with a single positional source -- the condition the
        # typecheck-only lane keys on.
        byid = _catalog()
        test = byid["hiefile/should_compile:hie007"]
        entry = "hie007.hs"
        argv = (list(matrix.JVM_WRAPPER_OPT_FLAGS["optasm"])
                + list(matrix.JVM_BASELINE_FLAGS)
                + matrix.jvm_entry_unique(test["hc"].split(), Path(entry), [])
                + [entry, "-c"])
        rest, extra = _frontend_bound(argv)
        positionals = [t for t in rest
                       if not t.startswith("-")
                       and t not in ("-o", "--output", "--timeout", "--home")]
        self.assertEqual(positionals, [entry])
        self.assertIn("-fno-code", extra)


class TypecheckOnlyPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs."""

    def test_typecheck_only_truth_table(self):
        # Boundary (+): rc 0 with no documents is typecheck-only
        # success; every other outcome keeps its existing lane.
        self.assertTrue(ghc_jvm.frontend_typecheck_only(0, []))
        self.assertFalse(ghc_jvm.frontend_typecheck_only(0, ["M.jstg.json"]))
        self.assertFalse(ghc_jvm.frontend_typecheck_only(1, []))
        self.assertFalse(ghc_jvm.frontend_typecheck_only(2, []))
        self.assertFalse(ghc_jvm.frontend_typecheck_only(3, []))

    def test_cluster_runners_need_no_artifact(self):
        # Corpus (+): every cluster entry is a compile-only runner, so
        # the typecheck-only outcome (rc + stderr oracle, no emitted
        # program) is verdict-complete -- no link lane waits on a jar.
        byid = _catalog()
        for key in sorted(FNO_CODE_CLUSTER):
            with self.subTest(key=key):
                self.assertEqual(byid[key].get("r"), "compile")

    def test_cluster_companions_ride_verbatim(self):
        # Corpus (+): the real companion flags beside -fno-code
        # (-Wall, -ddump-hie, -fwrite-ide-info, -fvalidate-ide-info)
        # survive extraction into the frontend-bound extras so GHC
        # itself validates and renders them.
        cases = {
            "driver:T8101": ("T8101.hs", {"-Wall", "-fno-code"}),
            "hiefile/should_compile:hie007": (
                "hie007.hs",
                {"-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info"}),
            "hiefile/should_compile:T24493": (
                "T24493.hs",
                {"-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info",
                 "-ddump-hie"}),
            "parser/should_compile:read039": ("read039.hs", {"-fno-code"}),
        }
        byid = _catalog()
        for key, (entry, want) in cases.items():
            with self.subTest(key=key):
                test = byid[key]
                argv = (list(matrix.JVM_WRAPPER_OPT_FLAGS["optasm"])
                        + list(matrix.JVM_BASELINE_FLAGS)
                        + matrix.jvm_entry_unique(
                            test["hc"].split(), Path(entry), [])
                        + [entry, "-c"])
                _rest, extra = _frontend_bound(argv)
                self.assertTrue(want <= set(extra),
                                "missing %s in %s" % (want - set(extra), extra))


class TypecheckOnlyNegativeTest(unittest.TestCase):
    """Negative (-) leg: adversarial inputs fail closed, never masked."""

    def test_nonzero_status_is_never_typecheck_only(self):
        # Adversarial (-): a failed typecheck with no documents (rc 1
        # diagnostics, rc 2 usage, rc 3 legacy no-doc failure) must
        # never be masked as typecheck-only success.
        for rc in (1, 2, 3, 124):
            with self.subTest(rc=rc):
                self.assertFalse(ghc_jvm.frontend_typecheck_only(rc, []))

    def test_documents_present_never_typecheck_only(self):
        # Adversarial (-): documents present always take the normal
        # validator/compiler lane -- even when -fno-code merely rides
        # along as a downstream-phase value (``-optc -fno-code`` passes
        # the token to the C compiler; GHC still emits code).
        self.assertFalse(
            ghc_jvm.frontend_typecheck_only(0, ["M.jstg.json"]))

    def test_fno_code_lookalikes_are_not_the_backend_flag(self):
        # Adversarial (-): lookalike spellings are not consumed as the
        # backend flag by the extractor -- they ride to the frontend,
        # which (real GHC) refuses them loudly instead of the driver
        # silently entering the typecheck-only lane.
        for token in ("-fno-codes", "-fno-code=1", "-fno-codec"):
            with self.subTest(token=token):
                rest, extra, _verbose, pass_err = \
                    ghc_jvm.extract_frontend_passthrough(
                        ["-O1", token, "Main.hs", "-c"])
                self.assertIsNone(pass_err)
                self.assertNotIn(token, extra)
                self.assertIn(token, rest)


if __name__ == "__main__":
    unittest.main()
