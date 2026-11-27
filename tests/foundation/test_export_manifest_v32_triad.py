# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the manifest-synthesis
Rule V3.2 fix (Batch 24 Slot 2B).

Regression: commit ``27dbe6aa2`` taught both adapters
(``frontend/src/GhcJvm/Frontend/Export.hs`` and
``native-hs/mstg/StgToMstg.hs``) to materialize closed external manifest
constants (for example ``GHC.Internal.Real.$fEnumRatio1``,
``GHC.Internal.Show.$fShowCallStack2``/``$fShowCallStack3``,
``GHC.Internal.Float.minExpt``) as synthesized non-recursive home
bindings -- but the binder carried the *foreign* unit's identity inside
a ``main:...`` document. The ``jstg2`` validator refuses that shape
under Rule V3.2 (``top-level binder ghc-internal:... is not in this
document's module main:...``), so ``codeGen/should_compile:jmp_tbl``
and ``numeric/should_compile:T23019`` failed validation, and the
foreign binder additionally risked duplicate-binding collisions when a
``--ref-doc`` already supplied that module.

The fix re-homes every synthesized manifest binding under a home-unit
alias (``manifestAlias`` in both adapters): uses recorded during the
traversal resolve to the alias, ``synthManifest`` defines the alias
with ``exported: False``, and no foreign external entry is recorded.

Coverage contract (INV-QUAL-007): regression (exact failing-first
``jmp_tbl`` / ``T23019`` replays now emit zero foreign-unit binders,
pass ``jstg2``, compile to a JAR and pass ``LoaderCheck``), positive
(``+``: alias binders are home-unit ``con`` bindings with
``exported: False`` whose uses resolve to the alias, and multi-doc
``Main`` linking with ``--ref-doc`` stays collision-free),
negative (``-``: an injected foreign-unit binder, and an injected
duplicate binder, both fail closed deterministically under Rule V3.2
with zero crashes).
"""

import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
CLOSURE_DIR = REPO / ".build" / "testsuite-closure"
TRIAGE_DIR = (
    REPO / ".build" / "boot-archive-triage"
    if (REPO / ".build" / "boot-archive-triage").is_dir()
    else REPO / ".build" / "boot-archive" / "docs"
)
EXPORT_HS = REPO / "frontend" / "src" / "GhcJvm" / "Frontend" / "Export.hs"
STG_TO_MSTG = REPO / "native-hs" / "mstg" / "StgToMstg.hs"

# The two failing-first rows: real frontend compilations whose
# interface unfoldings reference external manifest constants.
REGRESSION_ROWS = (
    "codeGen/should_compile:jmp_tbl",
    "numeric/should_compile:T23019",
)

WAY_OPT = "-O0"

JVM_BASELINE = [
    "-fshow-warning-groups",
    "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never",
    "-fdiagnostics-color=never",
    "-fno-warn-missed-specialisations",
    "-fno-dump-with-ways",
    "-Werror=compat",
    "-dno-debug-output",
    "-dcore-lint",
    "-dstg-lint",
]

CRASH_MARKERS = ("Uncaught exception", "HasCallStack", "Traceback",
                 "Exception in thread",
                 "java.lang.NullPointerException")


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")

if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))
from jstg2.canonical import render as _canonical_render

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}


def _ref_docs():
    seen, out = set(), []
    for root in (CLOSURE_DIR, TRIAGE_DIR):
        for path in sorted(root.glob("*.jstg.json")):
            try:
                mod = json.loads(path.read_text(encoding="utf-8")).get(
                    "module", {})
            except (OSError, ValueError):
                continue
            name = mod.get("name") if isinstance(mod, dict) else mod
            if name and name not in seen:
                seen.add(name)
                out.append(str(path))
    return out


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    for jar in (COMPILER_JAR, RTS_JAR, BCPROV):
        if not jar.is_file():
            test.skipTest("compiled JVM jars missing (make compiler-build-fast)")


def needs_closure(test):
    if not _ref_docs():
        test.skipTest("closure/boot reference documents missing")


def _java(test):
    exe = shutil.which("java")
    if exe is None:
        test.skipTest("java not on PATH")
    return exe


def stage_case(tid, dest):
    t = CATALOG[tid]
    name, dest = t.get("n"), Path(dest)
    try:
        siblings = sorted(os.listdir(PINNED / "testsuite" / "tests" / t["s"]))
    except OSError:
        siblings = []
    for f in siblings:
        if f.startswith(name) and f != name and not f.endswith(".run"):
            src = PINNED / "testsuite" / "tests" / t["s"] / f
            if src.is_file():
                shutil.copy2(src, dest / f)
    for stem in [name, t.get("mm") or ""]:
        if not stem:
            continue
        cands = ([PINNED / "testsuite" / "tests" / t["s"] / stem]
                 if stem.endswith((".hs", ".lhs"))
                 else [PINNED / "testsuite" / "tests" / t["s"] / (stem + e)
                       for e in (".hs", ".lhs", ".hs-boot")])
        for c in cands:
            if c.is_file() and not (dest / c.name).exists():
                shutil.copy2(c, dest / c.name)
                break
    for extra in list(t.get("ef") or []):
        src = PINNED / "testsuite" / "tests" / t["s"] / extra
        if src.is_file() and not (dest / src.name).exists():
            shutil.copy2(src, dest / src.name)


def entry_of(t, stage):
    stage = Path(stage)
    top = t.get("mm") or ""
    for p in sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs")):
        if top and (p.name == top or p.stem == top
                    or p.stem == Path(top).stem):
            return p
    for p in sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs")):
        if p.stem == t.get("n") or p.name == t.get("n"):
            return p
    hs = sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs"))
    if not hs:
        raise AssertionError("no Haskell source staged for %s" % t.get("n"))
    return hs[0]


def driver_argv(t, entry):
    hc = (t.get("hc") or "").split()
    src_names = {entry.name}
    src_stems = {entry.stem}
    hc_unique = [x for x in hc
                 if x not in src_names
                 and (Path(x).suffix != "" or x not in src_stems)
                 and not x.endswith((".c", ".s", ".S", ".o", ".a"))]
    return [WAY_OPT] + JVM_BASELINE + hc_unique + [entry.name, "-c"]


def driver_parse(argv):
    rest, pass_extra, pass_verbose, pass_err = \
        ghc_jvm.extract_frontend_passthrough(list(argv))
    if pass_err is not None:
        return None, "passthrough refused: %s" % pass_err
    rest, opt, opt_err = ghc_jvm.extract_opt_level(rest)
    if opt_err is not None:
        return None, "opt refused: %s" % opt_err
    extra, positionals = [], []
    for tok in rest:
        if tok in ("-c", "-fno-link", "-v", "--verbose", "-O0", "-O1",
                   "-O2", "-O", "-Onot", "--prune-metadata", "--timings",
                   "--version", "--help", "--frontend-cotune",
                   "--no-frontend-cotune", "--pkg-cas-dir"):
            continue
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extra.append(tok)
            continue
        if tok.startswith("-"):
            return None, "unrecognized arguments: %s" % tok
        positionals.append(tok)
    return {"opt": opt or "-O1", "verbose": bool(pass_verbose),
            "extra": list(pass_extra) + extra,
            "positionals": positionals}, None


def frontend_run(stage, entry_name, parsed, extras=(), timeout=180):
    stage = Path(stage)
    jstg, ghc = stage / "jstg", stage / "ghc"
    jstg.mkdir(exist_ok=True)
    argv = [str(FRONTEND), "--jstg-out", str(jstg), parsed["opt"],
            *parsed["extra"], "-no-link", "-outputdir", str(ghc),
            "-i" + str(stage), entry_name, *extras, "-v0"]
    try:
        proc = subprocess.run(argv, cwd=stage, capture_output=True,
                              timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", "", ""
    return (proc.returncode,
            proc.stdout.decode("utf-8", "replace"),
            proc.stderr.decode("utf-8", "replace"))


def run_validator(docs, timeout=120):
    try:
        proc = subprocess.run([sys.executable, "-m", "jstg2", *docs],
                              cwd=str(REPO), capture_output=True,
                              timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    return (proc.returncode,
            (proc.stdout.decode("utf-8", "replace")
             + proc.stderr.decode("utf-8", "replace")))


def run_main(jar, docs, refdocs, java, timeout=300):
    argv = [java, "-Xmx1g", "-cp",
            os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR),
                             str(BCPROV)]),
            "ghcjvm.compiler.Main", "--jar", jar]
    for ref in refdocs:
        argv += ["--ref-doc", ref]
    argv += list(docs)
    try:
        proc = subprocess.run(argv, capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    return (proc.returncode,
            (proc.stdout.decode("utf-8", "replace")
             + proc.stderr.decode("utf-8", "replace")))


def run_loader(jar, java, timeout=120):
    argv = [java, "-Xmx1g", "-cp",
            os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR),
                             str(BCPROV)]),
            "ghcjvm.compiler.LoaderCheck", "--program", jar]
    try:
        proc = subprocess.run(argv, capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    return (proc.returncode,
            (proc.stdout.decode("utf-8", "replace")
             + proc.stderr.decode("utf-8", "replace")))


def _assert_no_crash(test, blob):
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


def _walk_vars(node):
    """Yield every binding use under a JSTG JSON node: ``{"var": ident}``
    arguments and bare ``"fun"`` application heads (``"con"`` heads live
    in the constructor table, not the binding namespace)."""
    if isinstance(node, dict):
        if isinstance(node.get("var"), dict):
            yield node["var"]
        if isinstance(node.get("fun"), dict):
            yield node["fun"]
        for value in node.values():
            yield from _walk_vars(value)
    elif isinstance(node, list):
        for value in node:
            yield from _walk_vars(value)


def _top_binders(doc):
    """Yield ``(binder, rhs)`` for every top-level binding in a document."""
    for item in doc.get("bindings", []):
        if item.get("kind") == "string":
            yield item["binder"], None
        else:
            for bind in item.get("binds", []):
                yield bind["binder"], bind.get("rhs")


def compile_row(tid, work):
    """Frontend-compile one catalog row; return ``(stage, docs)``.

    Raises the unittest failure on any lane refusal so regression and
    positive tests share one driver path.
    """
    t = CATALOG[tid]
    stage = Path(work) / "stage"
    stage.mkdir(parents=True)
    stage_case(tid, stage)
    entry = entry_of(t, stage)
    argv = driver_argv(t, entry)
    parsed, err = driver_parse(argv)
    if err is not None:
        raise AssertionError("%s driver parse refused: %s" % (tid, err))
    positionals = [p for p in parsed["positionals"]
                   if p != entry.name]
    rc, out, err_text = frontend_run(
        stage, entry.name, parsed, positionals)
    if rc == "TIMEOUT":
        raise AssertionError("%s frontend timeout" % tid)
    if rc != 0:
        raise AssertionError(
            "%s frontend rc=%s: %s" % (tid, rc, (out + err_text)[-500:]))
    _assert_no_crash_global(out + err_text)
    suite_dir = PINNED / "testsuite" / "tests" / t["s"]
    verdict, detail = matrix.check_compile_stderr(
        suite_dir, t["n"], err_text, out)
    if verdict != "PASS":
        raise AssertionError(
            "%s stderr mismatch: %s" % (tid, detail))
    docs = sorted(str(p) for p in (stage / "jstg").glob("*.jstg.json"))
    if not docs:
        raise AssertionError("%s emitted no JSTG documents" % tid)
    return stage, docs


def _assert_no_crash_global(blob):
    for marker in CRASH_MARKERS:
        if marker in blob:
            raise AssertionError("crash marker: %s" % marker)


class ManifestSourceContractTests(unittest.TestCase):
    """Regression (source contract): the home-alias rule lives in both
    adapters with the required symbol names intact."""

    @staticmethod
    def _read(path):
        if not path.is_file():
            raise AssertionError("missing owned source: %s" % path)
        return path.read_text(encoding="utf-8")

    def test_alias_rule_in_direct_mstg_adapter(self):
        src = self._read(STG_TO_MSTG)
        self.assertIn("Note [External Manifest Constants]", src)
        for symbol in ("manifestConst", "noteManifest", "synthManifest",
                       "ManifestConst", "manifestKey", "manifestAlias"):
            self.assertIn(symbol, src,
                          msg="missing manifest symbol: %s" % symbol)
        self.assertIn("isEvaldUnfolding", src)
        self.assertIn("isDataConId_maybe", src)

    def test_alias_rule_mirrored_in_jstg_adapter(self):
        src = self._read(EXPORT_HS)
        self.assertIn("See Note [External Manifest Constants]", src)
        for symbol in ("manifestConst", "noteManifest", "synthManifest",
                       "ManifestConst", "manifestAlias"):
            self.assertIn(symbol, src,
                          msg="JSTG adapter must mirror: %s" % symbol)

    def test_foreign_identity_binder_shape_is_gone(self):
        # The old shape defined the foreign unit's own identity as a
        # binder of this document; the alias rule must have replaced
        # every statement of that shape in both adapters.
        for path in (EXPORT_HS, STG_TO_MSTG):
            src = self._read(path)
            self.assertNotIn(
                "carrying the external's own global identity", src,
                msg="%s still defines foreign-identity binders" % path)


class ManifestV32RegressionTests(unittest.TestCase):
    """Regression: the failing-first ``jmp_tbl`` / ``T23019`` replays emit
    zero foreign-unit binders and flow through the whole lane."""

    def _replay(self, tid, java):
        tmp = Path(tempfile.mkdtemp(prefix="w30-manifest-v32-"))
        try:
            stage, docs = compile_row(tid, tmp)
            home_units = set()
            for raw in docs:
                doc = json.loads(Path(raw).read_text(encoding="utf-8"))
                home = (doc["module"]["unit"], doc["module"]["name"])
                home_units.add(home)
                binders = list(_top_binders(doc))
                self.assertTrue(binders, "%s has no binders" % raw)
                for binder, _rhs in binders:
                    ident = binder["id"]
                    self.assertEqual(
                        (ident.get("unit"), ident.get("module")), home,
                        "%s defines foreign-unit binder %s" % (tid, ident))
            vrc, vtext = run_validator(docs)
            self.assertNotEqual(vrc, "TIMEOUT", "%s validator timeout" % tid)
            self.assertEqual(vrc, 0, "%s validator refused: %s"
                             % (tid, vtext[-800:]))
            self.assertNotIn("V3.2", vtext)
            _assert_no_crash(self, vtext)
            jar = str(tmp / "out.jar.building")
            crc, ctext = run_main(jar, docs, _ref_docs(), java)
            self.assertNotEqual(crc, "TIMEOUT", "%s Main timeout" % tid)
            self.assertEqual(crc, 0, "%s Main failed: %s"
                             % (tid, ctext[-800:]))
            _assert_no_crash(self, ctext)
            refused = [ln for ln in ctext.splitlines()
                       if "refused" in ln]
            self.assertEqual(refused, [],
                             "%s refusals: %s" % (tid, refused[:3]))
            lrc, ltext = run_loader(jar, java)
            self.assertNotEqual(lrc, "TIMEOUT", "%s loader timeout" % tid)
            self.assertEqual(lrc, 0, "%s LoaderCheck failed: %s"
                             % (tid, ltext[-500:]))
            return docs
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_jmp_tbl_zero_foreign_binders_full_lane(self):
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        self._replay("codeGen/should_compile:jmp_tbl", java)

    def test_T23019_zero_foreign_binders_full_lane(self):
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        self._replay("numeric/should_compile:T23019", java)


class ManifestAliasPositiveTests(unittest.TestCase):
    """Positive (``+``): synthesized aliases are home-unit ``con``
    bindings with ``exported: False`` whose uses resolve to the alias,
    and multi-doc ``--ref-doc`` linking stays collision-free."""

    def _alias_binders(self, test, docs):
        """Ord-less home binders over ``con``/``caf`` right-hand sides,
        i.e. the synthesized manifest aliases (``synthManifest`` emits
        exactly that shape; genuine home binders carry ``ord`` or a
        closure right-hand side)."""
        found = []
        for raw in docs:
            doc = json.loads(Path(raw).read_text(encoding="utf-8"))
            home = (doc["module"]["unit"], doc["module"]["name"])
            uses = list(_walk_vars(doc.get("bindings", [])))
            for binder, rhs in _top_binders(doc):
                ident = binder["id"]
                if ((ident.get("unit"), ident.get("module")) == home
                        and "ord" not in ident
                        and isinstance(rhs, dict)
                        and rhs.get("kind") == "con"
                        and rhs.get("ccs") == "caf"):
                    test.assertFalse(
                        binder.get("exported"),
                        "alias %s must not be exported" % ident)
                    hits = [u for u in uses
                            if (u.get("unit"), u.get("module"),
                                u.get("name")) == (home[0], home[1],
                                                   ident.get("name"))]
                    test.assertTrue(
                        hits, "alias %s has no home-unit use" % ident)
                    found.append((raw, ident))
        return found

    def test_aliases_are_home_private_and_used(self):
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-manifest-alias-"))
        try:
            aliases = []
            for tid in REGRESSION_ROWS:
                _stage, docs = compile_row(tid, tmp / tid.split(":")[1])
                aliases.extend(self._alias_binders(self, docs))
            self.assertTrue(
                aliases, "no synthesized manifest alias found; "
                "the manifest rule did not fire on the regression rows")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_ref_doc_linking_has_no_duplicate_binders(self):
        # Standalone and multi-doc (--ref-doc) Main links both accept
        # the aliased documents: home-unit aliases cannot collide with
        # a reference document supplying the foreign module.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-manifest-link-"))
        try:
            for tid in REGRESSION_ROWS:
                stage, docs = compile_row(tid, tmp / tid.split(":")[1])
                del stage
                seen = set()
                for raw in docs:
                    doc = json.loads(Path(raw).read_text(encoding="utf-8"))
                    for binder, _rhs in _top_binders(doc):
                        rendering = json.dumps(binder["id"], sort_keys=True)
                        self.assertNotIn(
                            rendering, seen,
                            "duplicate binder in %s: %s" % (tid, rendering))
                        seen.add(rendering)
                for refdocs in ((), _ref_docs()):
                    jar = str(tmp / (tid.split(":")[1] + ".jar.building"))
                    crc, ctext = run_main(jar, docs, list(refdocs), java)
                    self.assertNotEqual(crc, "TIMEOUT")
                    self.assertEqual(crc, 0,
                                     "%s Main(%sref-docs) failed: %s"
                                     % (tid, "" if refdocs else "no ",
                                        ctext[-800:]))
                    _assert_no_crash(self, ctext)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class ManifestV32NegativeTests(unittest.TestCase):
    """Negative (``-``): foreign-unit and duplicate binders fail closed
    deterministically under Rule V3.2 with zero crashes."""

    def _evil_doc(self, mutate):
        """Compile ``T23019``, apply ``mutate`` to a copy of its
        document, and return the mutated document path."""
        needs_frontend(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-manifest-neg-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        _stage, docs = compile_row("numeric/should_compile:T23019",
                                   tmp / "work")
        raw = Path(docs[0])
        doc = json.loads(raw.read_text(encoding="utf-8"))
        evil = mutate(doc)
        out = tmp / "evil.jstg.json"
        # Canonical bytes (Rule V1.1), so the refusal lands on Rule
        # V3.2 instead of tripping the byte gate first.
        out.write_bytes(_canonical_render(evil))
        return str(out)

    def _refused_v32(self, doc):
        first_rc, first_text = run_validator([doc])
        self.assertNotEqual(first_rc, "TIMEOUT")
        self.assertNotEqual(first_rc, 0,
                            "validator accepted the injected binder")
        self.assertIn("V3.2", first_text)
        _assert_no_crash(self, first_text)
        second_rc, second_text = run_validator([doc])
        self.assertEqual((second_rc, second_text), (first_rc, first_text),
                         "validator refusal is not deterministic")

    def test_foreign_unit_binder_fails_closed(self):
        def inject_foreign(doc):
            for item in doc["bindings"]:
                if item.get("kind") == "bind" and item.get("binds"):
                    victim = item["binds"][0]
                    ident = dict(victim["binder"]["id"])
                    ident["unit"] = "ghc-internal"
                    ident["module"] = "GHC.Internal.Real"
                    doc["bindings"].append({
                        "kind": "bind", "rec": False,
                        "binds": [{"binder": {
                            "id": ident,
                            "reps": victim["binder"]["reps"],
                            "exported": False},
                            "rhs": victim["rhs"]}],
                    })
                    return doc
            raise AssertionError("no bind item to corrupt")
        evil = self._evil_doc(inject_foreign)
        self._refused_v32(evil)

    def test_duplicate_binder_fails_closed(self):
        def inject_duplicate(doc):
            for item in doc["bindings"]:
                if item.get("kind") == "bind" and item.get("binds"):
                    doc["bindings"].append({
                        "kind": "bind", "rec": False,
                        "binds": [dict(item["binds"][0])],
                    })
                    return doc
            raise AssertionError("no bind item to duplicate")
        evil = self._evil_doc(inject_duplicate)
        self._refused_v32(evil)


if __name__ == "__main__":
    unittest.main()
