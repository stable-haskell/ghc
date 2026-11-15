# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 AC3, first part: JSTG v2 export is complete, deterministic and well formed.

- Every run writes one document for every module it compiles; the frontend
  fails a run that does not (exit status 3).
- Three runs at fixed paths give byte-identical documents (ADR 0010 section 6).
- Every document is canonical JSON (spec V1.1) and has the structure of
  `schemas/jstg-v2.schema.json`.
- No document carries a GHC unique: identities have only the keys spec
  section 3 allows, which the schema enforces.

The corpus is the Goal 0002 corpus (C1-C6) and every program module of the
frozen Goal 0022 corpus. The scope, ordinal and identity-uniqueness rules
(spec V3, V4) are the independent validator's job (`jstg2/`, AC4), not this
suite's.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import jsonschema

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
SCHEMA = ROOT / "schemas" / "jstg-v2.schema.json"
PROFILE = ROOT / "profiles" / "initial-profile.json"
FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "review-1215"
CORPUS = ROOT / "oracle" / "0002" / "corpus"
CORPUS_0022 = ROOT / "oracle" / "0022" / "corpus"
SOURCES = [CORPUS / f"{m}.hs" for m in ["C1Prim", "C2Data", "C3Clos", "C4Rec", "C5Unar", "C6Xmod"]] + sorted(
    p for p in CORPUS_0022.glob("*/*.hs") if p.name != "Main.hs")
MODULES = [p.stem for p in SOURCES]
LEVELS = ["-O0", "-O1"]
TIMEOUT = 600


def export(work: Path, level: str) -> dict[str, bytes]:
    """Export the corpus at fixed paths under `work` and return name -> bytes."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    for p in SOURCES:
        shutil.copy(p, src / p.name)
    jstg = work / "jstg"
    shutil.rmtree(jstg, ignore_errors=True)
    r = procgroup.run(
        [str(FRONTEND), "--jstg-out", str(jstg), level, "-no-link", "-outputdir", str(work / "out"),
         *[p.name for p in SOURCES]],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"frontend exited {r.returncode}: {r.stderr}")
    return {p.name: p.read_bytes() for p in sorted(jstg.iterdir())}


def canonical(value) -> bytes:
    """Canonical rendering (V1.1). Python's short escapes for control
    characters differ from V1.1, so the caller asserts none occur."""
    return json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode("utf-8")


class ExportIsCompleteAndDeterministic(unittest.TestCase):
    def test_three_runs_write_every_document_byte_identically(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                runs = [export(work, level) for _ in range(3)]
                self.assertEqual(sorted(runs[0]), sorted(f"{m}.jstg.json" for m in MODULES))
                for i, run in enumerate(runs[1:], start=2):
                    self.assertEqual(sorted(run), sorted(runs[0]), f"run {i} wrote a different set")
                    changed = [n for n in run if run[n] != runs[0][n]]
                    self.assertEqual(changed, [], f"{level}: run {i} differs from run 1 in {changed}")

    def test_the_run_comparison_can_fail(self) -> None:
        """Control: the -O0 and -O1 documents of C4Rec differ, and a byte comparison sees it."""
        with tempfile.TemporaryDirectory() as tmp:
            a = export(Path(tmp) / "a", "-O0")["C4Rec.jstg.json"]
            b = export(Path(tmp) / "b", "-O1")["C4Rec.jstg.json"]
            self.assertNotEqual(a, b)


class DocumentsAreWellFormed(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))
        cls.docs: dict[str, bytes] = {}
        cls._tmp = tempfile.TemporaryDirectory()
        for level in LEVELS:
            for name, data in export(Path(cls._tmp.name) / level, level).items():
                cls.docs[f"{level}/{name}"] = data

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_documents_are_canonical_json(self) -> None:
        self.assertEqual(len(self.docs), 2 * len(MODULES))
        for name, data in self.docs.items():
            with self.subTest(document=name):
                self.assertFalse(any(b < 0x20 for b in data), "control byte: the V1.1 check here would be unsound")
                self.assertFalse(data.endswith(b"\n"), "trailing newline")
                self.assertEqual(data, canonical(json.loads(data)))

    def test_documents_match_the_schema(self) -> None:
        for name, data in self.docs.items():
            with self.subTest(document=name):
                errors = sorted(self.validator.iter_errors(json.loads(data)), key=lambda e: list(e.path))
                self.assertEqual([f"{list(e.path)}: {e.message}" for e in errors[:5]], [])

    def test_the_schema_refuses_a_unique_in_an_identity(self) -> None:
        """Control: an identity carrying a key outside spec section 3 is refused."""
        doc = json.loads(next(iter(self.docs.values())))
        item = next(i for i in doc["bindings"] if i["kind"] == "bind")
        item["binds"][0]["binder"]["id"]["unique"] = 12345
        self.assertTrue(any(True for _ in self.validator.iter_errors(doc)))

    def test_the_canonical_check_refuses_reordered_keys(self) -> None:
        """Control: the canonical check used above fails on bytes whose keys are out of order."""
        data = next(iter(self.docs.values()))
        value = json.loads(data)
        shuffled = json.dumps(dict(reversed(list(value.items()))), separators=(",", ":"), ensure_ascii=False).encode()
        with self.assertRaises(AssertionError):
            self.assertEqual(shuffled, canonical(json.loads(shuffled)))


def export_one(work: Path, source: Path, *flags: str) -> dict:
    """Export one module with the given flags and return its parsed document."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    shutil.copy(source, src / source.name)
    jstg = work / "jstg"
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(jstg), *flags, "-no-link", "-outputdir", str(work / "out"),
                        source.name], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"frontend exited {r.returncode}: {r.stderr}")
    return json.loads((jstg / f"{source.stem}.jstg.json").read_bytes())


V1_READER = ROOT / "patches" / "ghc" / "jstg"
V1_BUNDLE = ROOT / "patches" / "ghc" / "corpus" / "observed" / "bundle.txt"


def v1_validate(path: Path) -> subprocess.CompletedProcess:
    """The Goal 0003 JSTG v1 reader, `jstg validate FILE`, in its own process."""
    code = "import sys; sys.path.insert(0, sys.argv[1]); import cli; sys.exit(cli.main(['validate', sys.argv[2]]))"
    return procgroup.run([sys.executable, "-c", code, str(V1_READER), str(path)], timeout=TIMEOUT)


class ReadersRefuseTheOtherVersion(unittest.TestCase):
    """Goal 0022 AC4, both directions. The v1 reader (patches/ghc/jstg) refuses
    a v2 document, and refuses it by its first line (JSTG-V1 R1.2) once the
    document's missing trailing newline (R1.1) is supplied; the v2 reader
    (jstg2) refuses the v1 bundle (V1.3). Controls: each reader accepts a
    document of its own version."""

    def test_the_v1_reader_refuses_a_v2_document_by_its_first_line(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            export_one(Path(tmp), CORPUS_0022 / "S01Lit" / "S01Lit.hs", "-O0")
            doc = Path(tmp) / "jstg" / "S01Lit.jstg.json"
            as_is = v1_validate(doc)
            self.assertNotEqual(as_is.returncode, 0, as_is.stdout + as_is.stderr)
            with_newline = Path(tmp) / "with-newline.json"
            with_newline.write_bytes(doc.read_bytes() + b"\n")
            by_magic = v1_validate(with_newline)
            self.assertNotEqual(by_magic.returncode, 0, by_magic.stdout + by_magic.stderr)
            self.assertIn("R1.2", by_magic.stdout + by_magic.stderr)

    def test_the_v2_reader_refuses_the_v1_bundle(self) -> None:
        r = procgroup.run([sys.executable, "-m", "jstg2", str(V1_BUNDLE)], cwd=ROOT, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 3, r.stdout + r.stderr)
        self.assertIn("V1.3", r.stdout)

    def test_each_reader_accepts_its_own_version(self) -> None:
        """Control: the invocations above can succeed."""
        v1 = v1_validate(V1_BUNDLE)
        self.assertEqual(v1.returncode, 0, v1.stdout + v1.stderr)
        with tempfile.TemporaryDirectory() as tmp:
            export_one(Path(tmp), CORPUS_0022 / "S01Lit" / "S01Lit.hs", "-O0")
            v2 = procgroup.run([sys.executable, "-m", "jstg2", str(Path(tmp) / "jstg" / "S01Lit.jstg.json")], cwd=ROOT,
                               timeout=TIMEOUT)
            self.assertEqual(v2.returncode, 0, v2.stdout + v2.stderr)


class HeaderRecordsTheEffectiveFlagsAndProfile(unittest.TestCase):
    """Regression, periodic review of c6d5c74d (R3): `opt_flags` came from the
    command line, so a module's `OPTIONS_GHC` and general flags outside the
    optimisation levels were not recorded, and the header had no profile
    tuple (ADR 0010 section 3). Spec V2.3 and V2.6."""

    S01 = CORPUS_0022 / "S01Lit" / "S01Lit.hs"

    def test_options_ghc_decides_the_recorded_flags(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            source = FIXTURES / "R3Options" / "R3Options.hs"
            at_o1 = export_one(Path(tmp) / "a", source, "-O1")
            at_o0 = export_one(Path(tmp) / "b", source, "-O0")
            self.assertEqual(at_o1["opt"], "-O1")
            self.assertEqual(at_o1["opt_flags"], at_o0["opt_flags"])

    def test_without_a_pragma_the_levels_record_different_flags(self) -> None:
        """Control: the flag comparison above can fail."""
        with tempfile.TemporaryDirectory() as tmp:
            at_o1 = export_one(Path(tmp) / "a", self.S01, "-O1")
            at_o0 = export_one(Path(tmp) / "b", self.S01, "-O0")
            self.assertNotEqual(at_o1["opt_flags"], at_o0["opt_flags"])

    def test_a_general_flag_outside_the_optimisation_levels_is_recorded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            plain = export_one(Path(tmp) / "a", self.S01, "-O0")
            flagged = export_one(Path(tmp) / "b", self.S01, "-O0", "-dno-typeable-binds")
            self.assertNotIn("Opt_NoTypeableBinds", plain["opt_flags"])
            self.assertIn("Opt_NoTypeableBinds", flagged["opt_flags"])

    def test_the_profile_header_equals_the_profile(self) -> None:
        profile = json.loads(PROFILE.read_text(encoding="utf-8"))
        with tempfile.TemporaryDirectory() as tmp:
            doc = export_one(Path(tmp), self.S01, "-O0")
        keys = ("jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits")
        self.assertEqual(doc["profile"], {k: profile[k] for k in keys})
        self.assertEqual(doc["profile"]["jstg_abi"], "jstg-" + doc["version"])


OPT_FACT_KEYS = ("tag_sig", "one_shot", "strictness", "cpr")


def _binds_entries(node):
    """Every binds[] entry under node, top-level or let-nested."""
    if isinstance(node, dict):
        binds = node.get("binds")
        if isinstance(binds, list):
            for entry in binds:
                yield entry
        for value in node.values():
            yield from _binds_entries(value)
    elif isinstance(node, list):
        for value in node:
            yield from _binds_entries(value)


class ExportedDocumentsCarry23DraftOptFacts(unittest.TestCase):
    """W22A Step 0: the exporter stamps 2.3-draft and populates opt_facts.

    Every emitted document carries version 2.3-draft with a matching
    profile ABI, and at least one binds[] entry carries a 2.3-draft
    optimization fact. jstg2 validates the fresh export cleanly
    (V-opt included)."""

    C3 = CORPUS / "C3Clos.hs"

    def test_emitted_version_is_2_3_draft_with_matching_profile(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            doc = export_one(Path(tmp), self.C3, "-O1")
        self.assertEqual(doc["version"], "2.3-draft")
        self.assertEqual(doc["profile"]["jstg_abi"], "jstg-2.3-draft")

    def test_opt_facts_populate_and_validate_cleanly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            doc = export_one(Path(tmp), self.C3, "-O1")
            having = [e for e in _binds_entries(doc) if any(k in e for k in OPT_FACT_KEYS)]
            self.assertNotEqual(having, [], "no binds[] entry carries opt_facts")
            path = Path(tmp) / "C3Clos.jstg.json"
            path.write_bytes(
                json.dumps(doc, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode("utf-8")
            )
            r = procgroup.run([sys.executable, "-m", "jstg2", str(path)], cwd=ROOT, timeout=TIMEOUT)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)


if __name__ == "__main__":
    unittest.main()
