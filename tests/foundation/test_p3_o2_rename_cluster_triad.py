# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 10 rename O2 cluster.

Cluster (``jvm-temurin/O2`` at ``matrix:7b48a7069a``, latest O2 facet in
``docs/reports/testsuite-pixel-normal.json``): 56 ``rename/`` rows
``FAIL:COMPILE``. Newest O2 facet (``matrix:ca79117dd2``) shows 48 of
them already ``PASS`` (fixed by drift plus earlier slots, including the
literate ``pgm_L`` repair); 8 residuals reproduced at HEAD against the
pinned GHC 9.14.1 source plus a HEAD-built ``ghc-jvm-frontend``
through the faithful matrix ``-c`` lane (frontend with way opt plus
``JVM_BASELINE_FLAGS`` plus the test's own flags, then ``jstg2``
validation, then the compiler jar, then ``LoaderCheck``):

* 7 multimod rows green end-to-end at HEAD with golden-identical
  ``.stderr`` (``T17832``/``T22581c``/``T24027``/``T11624``/``T14881``/
  ``RecordWildCardDeprecation``/``T5592``: frontend rc 0, validator
  rc 0, compiler jar rc 0, ``LoaderCheck`` rc 0);
* 1 row still red at HEAD: ``rename/should_compile:T24732``
  (``compile_and_run ['-package "base(Prelude, Text.Printf as P\')"']``)
  died ``FAIL:COMPILE`` with
  ``<command line>: Can't parse package flag: "base(Prelude,``.

Failure analysis: upstream ``.T`` flag strings are shell words -- the
stock driver splices ``extra_hc_opts`` into a shell command line, so
quoting is significant and the same test passes all three recorded
stock-oracle facets. The matrix tokenized every ``hc`` fragment with a
naive whitespace ``split()``, shredding the quoted thinning into five
garbage tokens. Stock ``ghc`` rejects that identical shredded stream
with the identical diagnostic (verified live against the pinned
oracle: proper tokens compile rc 0, shredded tokens fail with the same
``Can't parse package flag`` line), so the lane disagreed with the
oracle on its own argv, not on program semantics. The same shredding
hit every quoted carrier in the catalog (``-this-unit-id="me"``,
``-with-rtsopts="..."``, ``-package "containers (...)"``,
``-main-is "..."``), which owns the matching ``FAIL:COMPILE`` rows in
``overloadedrecflds``/``package``/``lib/base``/``rts``/
``driver/should_fail`` on the same facet.

The fix (``scripts/run_full_testsuite_matrix.py``, Note [Shell-quoted
hc flags ride one token]): one ``_split_hc_flags`` helper tokenizes
every ``hc`` fragment with POSIX ``shlex.split`` and ``_effective_hc_extra``
uses it for file flags, parser fragments, and the catalog fallback
alike. Quote-free fragments split byte-identically to before
(a whole-catalog property asserted below), so only the 35
quote-carrying fragments across 10796 tests change -- exactly the
intended class. An unbalanced fragment keeps the historical split so
the driver stays the loud judge; staging keeps its existence-guarded
scan and run opts are untouched. No parser, catalog, golden, or
frontend change (the catalog still carries the raw shell-quoted
strings; the frontend already accepts the faithful tokens).

This supersedes the ``T24732`` out-of-scope note in
``test_p3_o2_parser_rename_triad.py`` (shell quotes are significant
upstream, and the list-argv lane must produce the tokens a shell
would).

Regression legs: the exact pre-fix reproducer (shredded tokens fail
the frontend with the golden diagnostic and no documents) plus source
pins on the helper, its three call sites, and the untouched catalog
string.

Positive (+) legs: the faithful tokens for ``T24732`` and every other
quoted compile-lane row, the full ``-c`` lane for ``T24732`` and a
real-corpus multimod row at ``-O2`` through ``LoaderCheck``, and the
quote-free byte-identity property over the whole catalog.

Negative (-) legs: unbalanced fragments fall back instead of
refusing, the shredded stream still fails closed post-fix (never
silently accepted), empty fragments tokenize to nothing, and
quoted-empty values ride as one empty token the way a shell passes
them.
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
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
LIBDIR = Path(os.environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Upstream .T flag line (kept next to the staged bytes it explains):
# T24732: compile_and_run ['-package "base(Prelude, Text.Printf as P\')"'].
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# The pre-fix shredding of the T24732 flag line: what the naive
# whitespace split fed the driver (and what stock ghc rejects with the
# identical diagnostic).
SHREDDED_T24732 = ['-package', '"base(Prelude,', 'Text.Printf', 'as',
                   'P\')"']
# The faithful tokens a shell produces from the same line.
FAITHFUL_T24732 = ['-package', "base(Prelude, Text.Printf as P')"]

# Other quoted compile-lane carriers fixed by the same rule
# (catalog id -> faithful tokens).
QUOTED_CARRIERS = {
    "package:package09e": ['-package',
                            'containers (Data.Map as M, Data.Set as M)'],
    "package:package10": ['-hide-all-packages', '-package',
                           'ghc (GHC.Types.Unique.FM as Prelude)'],
    "overloadedrecflds/should_compile:T22424": ['-this-unit-id=me'],
    "lib/base:T16916": ['-O2', '-threaded', '-with-rtsopts=-I0',
                         '-rtsopts'],
    "rts:derefnull": ['-with-rtsopts=--generate-stack-traces=no'],
    "rts/continuations:cont_stack_overflow": ['-with-rtsopts',
                                               '-ki1k -kc2k -kb256'],
    "driver/should_fail:main-is": ['-main-is',
                                    'This could never fail, could it?'],
}


def _load_matrix():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "run_full_testsuite_matrix", MATRIX_PY)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_libdir(test):
    if not LIBDIR.is_dir():
        test.skipTest("oracle libdir missing (%s): %s" % (_LIBDIR_ENV, LIBDIR))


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
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), opt, *BASELINE,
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


class RenameClusterO2ContractTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_split_helper_present(self):
        # Regression: the shell-aware tokenizer the quoted rows need.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("Note [Shell-quoted hc flags ride one token]", text)
        self.assertIn("def _split_hc_flags(", text)
        self.assertIn("import shlex", text)

    def test_regression_helper_used_on_all_fragment_sources(self):
        # Regression: file flags, parser fragments, and the catalog
        # fallback all ride the helper -- no source keeps the naive
        # split.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertEqual(text.count("_split_hc_flags(frag)"), 2)
        self.assertIn("_split_hc_flags(hc)", text)
        self.assertNotIn("frag.split()", text)
        self.assertNotIn("hc.split()", text)

    def test_regression_unbalanced_fallback_documented(self):
        # Regression: an unbalanced fragment is never a refusal -- it
        # keeps the historical split so the driver stays the loud
        # judge of the raw tokens.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("except ValueError", text)
        self.assertIn("return text.split()", text)

    def test_positive_catalog_string_untouched(self):
        # Positive (+): the fix is consumer-side -- the catalog keeps
        # the raw shell-quoted string, so no oracle data moved.
        import json as _json
        catalog = _json.loads(CATALOG.read_text(encoding="utf-8"))
        rows = {t["id"]: t for t in catalog["tests"]}
        self.assertEqual(
            rows["rename/should_compile:T24732"]["hc"],
            '-package "base(Prelude, Text.Printf as P\')"')

    def test_negative_staging_and_run_opts_untouched(self):
        # Negative (-): staging keeps its existence-guarded scan and
        # run opts keep theirs -- the rule never widens beyond
        # compile-flag tokenization.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("for tok in (hc_raw or \"\").split():", text)
        self.assertIn("(test.get(\"ro\") or \"\").split()", text)


class RenameClusterO2PureTest(unittest.TestCase):
    """Pure tokenization legs needing only the matrix module."""

    def test_regression_t24732_faithful_tokens(self):
        # Regression: the exact pre-fix shredding resolves to the two
        # faithful shell tokens.
        m = _load_matrix()
        self.assertEqual(
            m._split_hc_flags(
                '-package "base(Prelude, Text.Printf as P\')"'),
            FAITHFUL_T24732)

    def test_positive_other_quoted_carriers(self):
        # Positive (+): every other quoted compile-lane carrier in the
        # catalog tokenizes to the faithful shell reading.
        m = _load_matrix()
        for tid, faithful in QUOTED_CARRIERS.items():
            with self.subTest(tid=tid):
                import json as _json
                catalog = _json.loads(
                    CATALOG.read_text(encoding="utf-8"))
                rows = {t["id"]: t for t in catalog["tests"]}
                self.assertIn(tid, rows)
                self.assertEqual(
                    m._effective_hc_extra(rows[tid], PINNED), faithful,
                    tid)

    def test_positive_quotefree_identity_over_catalog(self):
        # Positive (+): quote-free fragments split byte-identically to
        # before -- only quote-carrying fragments change, so no
        # passing row flips.
        import json as _json
        import shlex as _shlex
        m = _load_matrix()
        catalog = _json.loads(CATALOG.read_text(encoding="utf-8"))
        changed = 0
        for t in catalog["tests"]:
            file_flags, frags = m._t_file_hc_opts(t, PINNED)
            srcs = (list(file_flags) + (frags if frags is not None
                                         else [t.get("hc") or ""]))
            for frag in srcs:
                old = str(frag).split()
                try:
                    new = _shlex.split(str(frag))
                except ValueError:
                    new = old
                if old != new:
                    changed += 1
                    self.assertTrue(
                        '"' in str(frag) or "'" in str(frag),
                        (t["id"], frag))
        self.assertGreater(changed, 0)

    def test_negative_unbalanced_falls_back(self):
        # Negative (-): an unbalanced quote falls back to the
        # historical split instead of refusing the test.
        m = _load_matrix()
        self.assertEqual(m._split_hc_flags('-foo "bar'),
                         ['-foo', '"bar'])

    def test_negative_empty_fragment_is_nothing(self):
        # Negative (-): an empty fragment contributes no tokens.
        m = _load_matrix()
        self.assertEqual(m._split_hc_flags(''), [])

    def test_negative_quoted_empty_rides_one_token(self):
        # Negative (-): a quoted-empty value rides as the one empty
        # token a shell passes, never as literal quotes.
        m = _load_matrix()
        self.assertEqual(m._split_hc_flags('-pgmi ""'), ['-pgmi', ''])


class RenameClusterO2LiveTest(unittest.TestCase):
    """Live frontend legs at -O2 over byte-exact upstream reproducers."""

    def test_regression_t24732_full_lane_at_o2(self):
        # Regression: rename/should_compile:T24732 with the faithful
        # tokens. Before the fix the lane fed the shredded stream and
        # the frontend died with "Can't parse package flag"
        # (FAIL:COMPILE); now it compiles with documents through
        # validator, compiler jar, and LoaderCheck.
        needs_frontend(self)
        needs_libdir(self)
        needs_jars(self)
        needs_pinned(self, "rename/should_compile/T24732.hs")
        m = _load_matrix()
        import json as _json
        catalog = _json.loads(CATALOG.read_text(encoding="utf-8"))
        rows = {t["id"]: t for t in catalog["tests"]}
        self.assertEqual(
            m._effective_hc_extra(
                rows["rename/should_compile:T24732"], PINNED),
            FAITHFUL_T24732)
        with tempfile.TemporaryDirectory(prefix="p3o2-t24732-") as tmp:
            stage = _stage(tmp, ["rename/should_compile/T24732.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T24732", "-O2", FAITHFUL_T24732, jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual(len(docs), 1)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            jar = stage / "out.jar"
            rc, out, err = _compile_jar(jar, docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            rc, out, err = _loader_check(jar)
            self.assertEqual(rc, 0, (out + err)[-1500:])

    def test_positive_rename_multimod_full_lane_at_o2(self):
        # Positive (+): rename/should_compile:T22581c (ExplicitNamespaces
        # plus TypeData/TypeFamilies helper) end-to-end at -O2 through
        # LoaderCheck.
        needs_frontend(self)
        needs_libdir(self)
        needs_jars(self)
        needs_pinned(self, "rename/should_compile/T22581c.hs",
                     "rename/should_compile/T22581c_helper.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t22581c-") as tmp:
            stage = _stage(tmp, ["rename/should_compile/T22581c.hs",
                                 "rename/should_compile/T22581c_helper.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T22581c", "-O2", ["-v0"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual(len(docs), 2)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            jar = stage / "out.jar"
            rc, out, err = _compile_jar(jar, docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            rc, out, err = _loader_check(jar)
            self.assertEqual(rc, 0, (out + err)[-1500:])

    def test_negative_shredded_stream_fails_closed(self):
        # Negative (-): the pre-fix shredded stream still fails closed
        # post-fix -- rc 1, no documents, the compiler's own
        # diagnostic, never a silent accept.
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "rename/should_compile/T24732.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-shredded-") as tmp:
            stage = _stage(tmp, ["rename/should_compile/T24732.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T24732", "-O2", SHREDDED_T24732, jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(_docs(jstg), [])
            self.assertIn("Can't parse package flag", out + err)


if __name__ == "__main__":
    unittest.main()
