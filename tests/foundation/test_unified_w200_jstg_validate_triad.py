#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for w200 JSTG validate audit.

Owned scope: ``native-hs/jstg/ExprValidate.hs``,
``native-hs/jstg/HeaderValidate.hs``, ``native-hs/jstg/LetValidate.hs``,
``native-hs/jstg/LiteralValidate.hs`` (Goal 0037 / upstream-GHC
``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists`` cleanliness, GHC 9.8.4 + 9.14 compatibility).

Audit outcome: ``ExprValidate.hs`` used a bare ``foldl'`` with no import,
which resolves only through the modern Prelude (base-4.20 and later):
GHC 9.8.4 refuses it with ``Variable not in scope``, while GHC 9.14
accepts it by accident of its newer Prelude -- non-portable either
way. ``LetValidate.hs`` used the lazy Prelude ``foldl`` for the
``nat`` conversion, risking a thunk pile-up on long digit strings
instead of the strict left fold the sibling validators
(``Validate.hs``, ``ScopeValidate.hs``) pin. The fix adds
``import qualified Data.List (foldl')`` and routes both ``natValue``
definitions through ``Data.List.foldl'``. ``HeaderValidate.hs`` and
``LiteralValidate.hs`` were already clean; the only ``foldl`` left in
scope is ``LiteralValidate.readDecimal``'s Prelude fold, which stays
bounded behind the ``decimal`` grammar gate plus the 20-digit /
7-char short-circuit length bound. No other genuine defect was found,
so no behavior changes: every committed ``*Check`` vector passes as
before (the single ``header-native`` corpus divergence is a
pre-existing stale expectation row, pinned below, not a slice
verdict change).

* regression: the pre-change tree pins the defect shape (bare
  ``foldl'`` in ``ExprValidate``, lazy Prelude ``foldl`` in
  ``LetValidate``, neither with the qualified import) while the
  repaired tree carries it; on any GHC whose Prelude predates
  base-4.20 (e.g. GHC 9.8.4) the pre-change slice is additionally
  refused with ``Variable not in scope: foldl'``, reproduced exactly.
* positive (``+``): all four modules compile clean under the full
  strict flag set on GHC 9.8.4 and 9.14; the committed
  ``ExprValidateCheck`` / ``LetValidateCheck`` embedded vectors and the
  ``header-native`` / ``literals`` corpus drivers pass unchanged, except
  the single pre-existing stale row ``neg-version-25.json`` (pre-Wave-22A
  ``V1.2=1`` expectation; current protected oracle and this slice agree
  on ``fail V2.6=1`` -- pinned verbatim, corpus artefact owned
  elsewhere, never edited here); every owned module carries an explicit
  export list and every ``foldl'`` use in ``ExprValidate`` /
  ``LetValidate`` is ``Data.List``-qualified.
* negative (``-``): wrong-shape fragments fail closed, recursive /
  unknown shapes stay ``Uncovered`` (never a pass), over-long ``nat``
  text and out-of-range literals fail closed within bounds, and no
  ``.hi`` / ``.o`` build product remains under ``native-hs/``.

Builds use a tempdir ``-outputdir``; the slice closures link no CAS
unit, so no ``-optl-lcrypto`` link opt is needed on any platform.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
OWNED = ["ExprValidate.hs", "HeaderValidate.hs", "LetValidate.hs",
         "LiteralValidate.hs"]
MARKER = "import qualified Data.List (foldl')"

STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities",
          "-Wredundant-constraints", "-Wmissing-export-lists",
          "-hide-all-packages"]
PACKAGES = ["base", "containers", "directory", "process", "filepath"]

PARTIAL = re.compile(
    r"(?<![\w'.])(head|tail|init|last|fromJust|read|foldr1|foldl1)(?![\w'])"
    r"|!!|\bMap\.!|\bM\.!\b")
BARE_FOLD = re.compile(r"(?<![\w.])(foldl'?)")

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import ExprValidate (validateArg, validateExpr, validateIdentity,
                     validateLit, validateLocalBinder, validateOp)
import HeaderValidate (validateHeader)
import LetValidate (validateLet)
import LiteralValidate (validateLiterals)
import Jstg.Json (JVal, parseJson)
import Validate (Verdict (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
cls :: Verdict -> String
cls Pass = "pass"
cls (Fail _) = "fail"
cls (Uncovered _) = "uncovered"
apply :: String -> JVal -> Verdict
apply "expr" = validateExpr
apply "arg" = validateArg
apply "lit" = validateLit
apply "op" = validateOp
apply "ident" = validateIdentity
apply "binder" = validateLocalBinder
apply "let" = validateLet
apply "header" = validateHeader
apply "litdoc" = validateLiterals
apply sel = const (Uncovered ("unknown selector: " ++ sel))
main :: IO ()
main = do
  args <- getArgs
  case args of
    (sel : files) -> mapM_ (one sel) files
    _ -> do
      hPutStrLn stderr "usage: probe SEL FILE..."
      exitFailure
  where
    one sel path = do
      raw <- readFile path
      putStrLn (case parseJson raw of
        Left err -> "parse-error " ++ err ++ " " ++ path
        Right val -> cls (apply sel val) ++ " " ++ path)
"""

_S: dict = {}


def _ghcs() -> list[str]:
    """Available GHC binaries covering the 9.8.4 + 9.14 compat claim."""
    found = []
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        found.append(pinned)
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc-9.8.4", "ghc"):
        path = shutil.which(name)
        if path is not None and path not in found:
            found.append(path)
    if not found:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return found


def _flags() -> list[str]:
    return STRICT + [x for p in PACKAGES for x in ("-package", p)]


def _compile(ghc: str, outdir: Path, args: list[str],
             timeout: int = 600) -> subprocess.CompletedProcess:
    return subprocess.run(
        [ghc, *_flags(), "-outputdir", str(outdir), *args],
        capture_output=True, text=True, timeout=timeout, cwd=ROOT)


def _run_git(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", "-C", str(ROOT), *args],
                          capture_output=True, text=True, timeout=60)


def _run_git_bin(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", "-C", str(ROOT), *args],
                          capture_output=True, timeout=60)


def _worktree_differs(rel: str) -> bool:
    proc = _run_git("status", "--porcelain", "--", rel)
    if proc.returncode != 0 or proc.stdout.strip():
        return True
    return _run_git("diff", "--cached", "--quiet", "--", rel).returncode != 0


def _pre_change_tree() -> Path:
    """Materialise the pre-change ``native-hs`` tree from git history.

    Never bare ``HEAD:`` once committed: resolve the parent of the
    commit that introduced the repair marker, falling back to ``HEAD``
    only while the fix is still uncommitted.
    """
    if "pretree" in _S:
        return _S["pretree"]
    rel = "native-hs/jstg/ExprValidate.hs"
    if _worktree_differs(rel):
        rev = "HEAD"
    else:
        proc = _run_git("log", "-n", "1", "--reverse", "--format=%P",
                        "-S", MARKER, "--", rel)
        parents = (proc.stdout or "").strip().split()
        if proc.returncode != 0 or not parents:
            raise unittest.SkipTest(f"no pre-change history for {rel}")
        rev = parents[0]
    tmp = Path(tempfile.mkdtemp(prefix="unified-w200-pre-"))
    arc = _run_git_bin("archive", rev, "native-hs")
    if arc.returncode != 0:
        raise unittest.SkipTest(f"cannot archive {rev}:native-hs")
    subprocess.run(["tar", "-x", "-C", str(tmp)], input=arc.stdout,
                   check=True, timeout=120)
    _S["pretree"] = tmp
    return tmp


def _probe() -> Path:
    """Build the slice probe once (tempdir -outputdir and binary)."""
    if "probe" in _S:
        return _S["probe"]
    ghc = _ghcs()[0]
    tmp = Path(tempfile.mkdtemp(prefix="unified-w200-probe-"))
    src = tmp / "Probe.hs"
    src.write_text(_probe_source(), encoding="utf-8")
    outdir = tmp / "obj"
    outdir.mkdir()
    exe = tmp / "probe"
    proc = subprocess.run(
        [ghc, "-Wall", "-hide-all-packages", "-package", "base",
         "-inative-hs/jstg", "--make", str(src),
         "-outputdir", str(outdir), "-o", str(exe)],
        capture_output=True, text=True, timeout=600, cwd=ROOT)
    if proc.returncode != 0:
        raise AssertionError("probe build failed: " + proc.stderr[-3000:])
    _S["probe"] = exe
    return exe


def _probe_source() -> str:
    return PROBE


def _try_bare_fold(ghc: str, source: str) -> str:
    """Compile ``source`` (bare ``foldl'``) and return stderr text."""
    tmp = Path(tempfile.mkdtemp(prefix="unified-w200-tiny-"))
    src = tmp / "Tiny.hs"
    src.write_text(source, encoding="utf-8")
    proc = subprocess.run(
        [ghc, "-fno-code", "-fwrite-interface", "-hide-all-packages",
         "-package", "base", str(src), "-outputdir", str(tmp / "obj")],
        capture_output=True, text=True, timeout=300, cwd=ROOT)
    return proc.stderr


class W200JstgValidateTriad(unittest.TestCase):
    # ---- regression ---------------------------------------------------
    def test_regression_defect_shape_pinned_pre_and_post(self) -> None:
        pre = _pre_change_tree()
        old_expr = (pre / "native-hs" / "jstg" / "ExprValidate.hs") \
            .read_text(encoding="utf-8")
        old_let = (pre / "native-hs" / "jstg" / "LetValidate.hs") \
            .read_text(encoding="utf-8")
        self.assertIn("natValue = foldl' (", old_expr)
        self.assertNotIn(MARKER, old_expr)
        self.assertIn("natValue = foldl (", old_let)
        self.assertNotIn(MARKER, old_let)
        for name in ("ExprValidate.hs", "LetValidate.hs"):
            new = (JSTG / name).read_text(encoding="utf-8")
            self.assertIn(MARKER, new, name)
            self.assertIn("Data.List.foldl'", new, name)

    def test_regression_old_prelude_refuses_bare_fold(self) -> None:
        # ``foldl'`` entered the Prelude only with base-4.20: a GHC
        # whose Prelude lacks it refuses the pre-change slice with
        # ``Variable not in scope``. Reproduce exactly there.
        tiny = ("module Main (main) where\n"
                "main :: IO ()\n"
                "main = print (foldl' (+) 0 [1::Int,2,3])\n")
        pre = _pre_change_tree()
        repro = [ghc for ghc in _ghcs()
                 if "not in scope" in _try_bare_fold(ghc, tiny).lower()]
        if not repro:
            raise unittest.SkipTest("no GHC with pre-base-4.20 Prelude")
        for ghc in repro:
            outdir = Path(tempfile.mkdtemp(prefix="unified-w200-repro-"))
            proc = subprocess.run(
                [ghc, *_flags(), "-fno-code", "-fwrite-interface",
                 "-inative-hs/jstg",
                 str(pre / "native-hs" / "jstg" / "ExprValidate.hs"),
                 "-outputdir", str(outdir)],
                capture_output=True, text=True, timeout=600, cwd=pre)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("foldl'", proc.stderr)

    # ---- positive -----------------------------------------------------
    def test_positive_all_modules_compile_strict(self) -> None:
        failures = []
        for ghc in _ghcs():
            for name in OWNED:
                outdir = Path(tempfile.mkdtemp(prefix="unified-w200-ok-"))
                proc = subprocess.run(
                    [ghc, *_flags(), "-fno-code", "-fwrite-interface",
                     "-inative-hs/jstg", str(JSTG / name),
                     "-outputdir", str(outdir)],
                    capture_output=True, text=True, timeout=600, cwd=ROOT)
                if proc.returncode != 0:
                    failures.append(f"{ghc} {name}: {proc.stderr[-600:]}")
        self.assertEqual(failures, [])

    def test_positive_export_lists_and_qualified_fold(self) -> None:
        for name in OWNED:
            text = (JSTG / name).read_text(encoding="utf-8")
            self.assertRegex(text, r"(?m)^module\s+\S+\s*\([^)]*\)\s*where",
                             name)
        for name in ("ExprValidate.hs", "LetValidate.hs"):
            text = (JSTG / name).read_text(encoding="utf-8")
            self.assertIn(MARKER, text, name)
            self.assertIn("Data.List.foldl'", text, name)

    def test_positive_no_partial_functions_in_owned(self) -> None:
        # ``LiteralValidate.readDecimal`` keeps its Prelude ``foldl``:
        # the ``decimal`` grammar gate plus the 20-digit / 7-char
        # short-circuit length bound (Note [W179 total decimal reading])
        # keeps every conversion bounded, so only ``ExprValidate`` and
        # ``LetValidate`` (unbounded ``nat`` text) must use the strict
        # qualified fold.
        offenders = {}
        for name in OWNED:
            text = (JSTG / name).read_text(encoding="utf-8")
            code = re.sub(r"\{-.*?-\}", "", text, flags=re.S)
            lines = []
            for line in code.splitlines():
                if line.lstrip().startswith("import "):
                    continue
                line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
                line = re.sub(r"--.*$", "", line)
                lines.append(line)
            code = "\n".join(lines)
            hits = [m.group(0) for m in PARTIAL.finditer(code)]
            bare = []
            if name in ("ExprValidate.hs", "LetValidate.hs"):
                bare = [m.group(0) for m in BARE_FOLD.finditer(code)
                        if not code[max(0, m.start() - 10):m.start(
                        )].endswith("Data.List.")]
            if hits or bare:
                offenders[name] = hits + bare
        self.assertEqual(offenders, {})

    def _build_check(self, ghc: str, base: Path, name: str) -> Path:
        # The committed ``*Check`` drivers are out of this lane's owned
        # scope (bare ``module Main`` by repo convention), so they build
        # under their own ``-Wall -Werror`` gate; the full strict set
        # including ``-Wmissing-export-lists`` applies only to the four
        # owned validation modules (see
        # ``test_positive_all_modules_compile_strict``).
        flags = [f for f in _flags() if f != "-Wmissing-export-lists"]
        obj = base / ("obj-" + name)
        obj.mkdir(parents=True, exist_ok=True)
        exe = base / name.replace(".hs", "")
        proc = subprocess.run(
            [ghc, *flags, "-O1", "-inative-hs/jstg", "--make",
             str(JSTG / name), "-outputdir", str(obj), "-o", str(exe)],
            capture_output=True, text=True, timeout=600, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        return exe

    def test_positive_embedded_vectors_unchanged(self) -> None:
        ghc = _ghcs()[0]
        base = Path(tempfile.mkdtemp(prefix="unified-w200-checks-"))
        for name in ("ExprValidateCheck.hs", "LetValidateCheck.hs"):
            exe = self._build_check(ghc, base, name)
            run = subprocess.run([str(exe)], capture_output=True, text=True,
                                 timeout=280, cwd=ROOT)
            self.assertEqual(run.returncode, 0,
                             run.stdout[-1500:] + run.stderr[-1500:])

    def test_positive_corpus_drivers_unchanged(self) -> None:
        ghc = _ghcs()[0]
        base = Path(tempfile.mkdtemp(prefix="unified-w200-corpus-"))
        header = self._build_check(ghc, base, "HeaderValidateCheck.hs")
        run = subprocess.run(
            [str(header), str(JSTG / "fixtures" / "header-native"
                             / "pos-baseline.json"),
             str(JSTG / "fixtures" / "header-native")],
            capture_output=True, text=True, timeout=280, cwd=ROOT)
        rows = [line.split("\t")[0] for line in
                (JSTG / "fixtures" / "header-native" / "oracle.tsv")
                .read_text(encoding="utf-8").splitlines()]
        passed = [line.split(" ")[1] for line in run.stdout.splitlines()
                  if line.startswith("PASS ")]
        bad = [line for line in run.stderr.splitlines()
               if line.startswith("MISMATCH ")]
        # The committed corpus carries exactly one pre-existing stale
        # row outside this lane's owned scope (corpus artefact, never
        # edited here): ``neg-version-25.json`` pins the pre-Wave-22A
        # expectation ``fail V1.2=1``, while both the current protected
        # oracle (``ACCEPTED_VERSIONS`` includes ``2.3-draft`` since
        # ``fb3a5745e``) and this slice agree on ``fail V2.6=1``
        # (accepted version, mismatched ``jstg_abi``). Every other
        # committed row passes unchanged.
        self.assertEqual(len(bad), 1, run.stderr[-1500:])
        self.assertTrue(bad[0].startswith(
            "MISMATCH neg-version-25.json: want fail V1.2=1, got Fail "),
            bad[0])
        self.assertTrue(bad[0].rstrip().endswith("V2.6=1"), bad[0])
        self.assertEqual(sorted(passed), sorted(
            (set(rows) | {"actual-ae554"}) - {"neg-version-25.json"}))
        literal = self._build_check(ghc, base, "LiteralValidateCheck.hs")
        run = subprocess.run(
            [str(literal), str(JSTG / "fixtures" / "literals"
                              / "pos-int-min.json"),
             str(JSTG / "fixtures" / "literals")],
            capture_output=True, text=True, timeout=280, cwd=ROOT)
        self.assertEqual(run.returncode, 0,
                         run.stdout[-1500:] + run.stderr[-1500:])
        self.assertIn("literal checks passed", run.stdout)

    # ---- negative -----------------------------------------------------
    def _verdicts(self, selector: str, docs: list[str]) -> list[str]:
        probe = _probe()
        tmp = Path(tempfile.mkdtemp(prefix="unified-w200-neg-"))
        paths = []
        for i, doc in enumerate(docs):
            path = tmp / f"case-{i}.json"
            path.write_text(doc, encoding="utf-8")
            paths.append(str(path))
        run = subprocess.run([str(probe), selector, *paths],
                             capture_output=True, text=True, timeout=120,
                             cwd=ROOT)
        self.assertEqual(run.returncode, 0, run.stderr[-1500:])
        return [line.split(" ", 1)[0] for line in run.stdout.splitlines()]

    def test_negative_wrong_shapes_fail_closed(self) -> None:
        local = ('{"entity":"binding","name":"n","ns":"v","ord":0}')
        docs = [
            '{"l":"bigint","value":"1"}',
            '{"l":"number","type":"int","value":"01"}',
            '{"l":"null-addr","zzz":1}',
            '["not","an","object"]',
        ]
        self.assertEqual(self._verdicts("lit", docs), ["fail"] * len(docs))
        self.assertEqual(self._verdicts("expr", [
            '{"args":[],"e":"app","fun":' + local + ',"zzz":1}',
            '{"e":"lit","lit":{"l":"bigint","value":"1"}}',
        ]), ["fail", "fail"])
        self.assertEqual(self._verdicts("let", [
            '{"binds":[],"body":{"e":"lit","lit":{"l":"null-addr"}},'
            '"e":"let","rec":false}',
        ]), ["fail"])

    def test_negative_out_of_slice_never_passes(self) -> None:
        self.assertEqual(self._verdicts("expr", [
            '{"e":"case","alts":[],"alt_type":{"t":"prim","rep":"int"},'
            '"binder":{"id":{"entity":"binding","name":"x","ns":"v","ord":0},'
            '"reps":["int"]},"scrut":{"e":"lit","lit":{"l":"null-addr"}}}',
            '{"e":"seq","x":1}',
            '{"lit":{"l":"null-addr"}}',
        ]), ["uncovered"] * 3)
        self.assertEqual(self._verdicts("let", [
            '{"e":"app","args":[],"fun":{"entity":"binding","name":"n",'
            '"ns":"v","ord":0}}',
        ]), ["uncovered"])

    def test_negative_bounded_inputs_fail_fast(self) -> None:
        # Long inputs stay linear and fail closed: a 3000-digit ``ord``
        # exceeds the ``nat`` bound, and a 100-char ``value`` with a
        # leading zero breaks the canonical-decimal grammar. (Range
        # fit of a canonical number belongs to V7.2, not this slice.)
        big_ord = "9" * 3000
        local_big = ('{"entity":"binding","name":"n","ns":"v","ord":'
                     + big_ord + '}')
        self.assertEqual(self._verdicts("expr", [
            '{"args":[],"e":"app","fun":' + local_big + '}',
            '{"e":"lit","lit":{"l":"number","type":"int","value":"0'
            + "1" * 99 + '"}}',
        ]), ["fail", "fail"])

    def test_negative_header_and_literal_docs_fail_closed(self) -> None:
        import json
        base = json.loads((JSTG / "fixtures" / "header-native"
                           / "pos-baseline.json").read_text())
        missing = dict(base)
        del missing["profile"]
        bad_version = dict(base)
        bad_version["version"] = "9.9-future"
        tmp = Path(tempfile.mkdtemp(prefix="unified-w200-negdoc-"))
        paths = []
        for i, doc in enumerate((missing, bad_version)):
            path = tmp / f"doc-{i}.json"
            path.write_text(json.dumps(doc), encoding="utf-8")
            paths.append(str(path))
        probe = _probe()
        run = subprocess.run([str(probe), "header", *paths],
                             capture_output=True, text=True, timeout=120,
                             cwd=ROOT)
        self.assertEqual(run.returncode, 0, run.stderr[-1500:])
        self.assertEqual([line.split(" ", 1)[0]
                          for line in run.stdout.splitlines()],
                         ["fail", "fail"])
        self.assertEqual(self._verdicts("litdoc", [
            (JSTG / "fixtures" / "literals"
             / "neg-int64-above.json").read_text(),
            (JSTG / "fixtures" / "literals"
             / "neg-char-9999999.json").read_text(),
        ]), ["fail", "fail"])

    def test_no_build_artifacts_under_native_hs(self) -> None:
        leftovers = sorted(
            str(p) for p in JSTG.rglob("*")
            if p.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"))
        self.assertEqual(leftovers, [])


if __name__ == "__main__":
    unittest.main()
