# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 AC3, first part: JSTG v2 export is complete, deterministic and well formed.

- Every run writes one document for every module it compiles; the frontend
  fails a run that does not (exit status 3).
- Three runs at fixed paths give byte-identical documents (ADR 0010 section 6).
- Every document is canonical JSON (spec V1.1) and has the structure of
  `schemas/jstg-v2.schema.json`.
- No document carries a GHC unique: identities have only the keys spec
  section 3 allows, which the schema enforces.

The scope, ordinal and identity-uniqueness rules (spec V3, V4) are the
independent validator's job; its suite covers them.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

import jsonschema

ROOT = Path(__file__).resolve().parents[2]
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
SCHEMA = ROOT / "schemas" / "jstg-v2.schema.json"
CORPUS = ROOT / "oracle" / "0002" / "corpus"
MODULES = ["C1Prim", "C2Data", "C3Clos", "C4Rec", "C5Unar", "C6Xmod"]
LEVELS = ["-O0", "-O1"]
TIMEOUT = 600


def export(work: Path, level: str) -> dict[str, bytes]:
    """Export the corpus at fixed paths under `work` and return name -> bytes."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    for m in MODULES:
        shutil.copy(CORPUS / f"{m}.hs", src / f"{m}.hs")
    jstg = work / "jstg"
    shutil.rmtree(jstg, ignore_errors=True)
    r = subprocess.run(
        [str(FRONTEND), "--jstg-out", str(jstg), level, "-no-link", "-outputdir", str(work / "out"),
         *[f"{m}.hs" for m in MODULES]],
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
        """Control: a document with its keys out of order is not canonical."""
        data = next(iter(self.docs.values()))
        value = json.loads(data)
        shuffled = json.dumps(dict(reversed(list(value.items()))), separators=(",", ":"), ensure_ascii=False).encode()
        self.assertNotEqual(shuffled, canonical(value))


if __name__ == "__main__":
    unittest.main()
