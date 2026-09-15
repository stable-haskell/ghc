# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A, finding 7: a document too deep to compile is refused
with a diagnostic that names the input (freeze §1: a typed refusal names the
refused identity or input).

N11DeepDocument's `deepen-document` mutation builds a document 50,000 cases
deep. The compiler, run with the argv its EXPECT records, exits 3 at both
levels. Its diagnostic still contains the frozen phrase "a document nests too
deeply to compile", so the EXPECT verdict is unchanged, and now names
N11DeepDocument, the document's file or module.

Control: the negative runner's own comparison (`goal0005_negative.verdict`)
accepts the run, so naming the input does not break the frozen case.

Not covered: which pass overflowed (the reader, admission or code generation).
The diagnostic names the file for the reader and the module for the later
passes, and this case reaches only one of them per level.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

_SPEC = importlib.util.spec_from_file_location("goal0005_negative", ROOT / "scripts" / "goal0005_negative.py")
negative = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(negative)

CASE = ROOT / "oracle" / "0005" / "corpus" / "N11DeepDocument"
TIMEOUT = 900


class DeepDocumentNamed(unittest.TestCase):
    def test_the_refusal_names_the_deep_document(self) -> None:
        expect = json.loads((CASE / "EXPECT").read_bytes())
        with tempfile.TemporaryDirectory() as tmp:
            for level in ("-O0", "-O1"):
                with self.subTest(level=level):
                    work = Path(tmp) / level
                    work.mkdir()
                    e = expect["levels"][level]
                    values = negative.prepare(CASE, level, work, expect.get("mutation"), e["argv"])
                    r = procgroup.run(negative.expand(e["argv"], values), cwd=ROOT, timeout=TIMEOUT)
                    self.assertEqual(r.returncode, 3, r.stderr[-2000:])
                    lines = [line for line in r.stderr.splitlines() if "a document nests too deeply to compile" in line]
                    self.assertTrue(lines, r.stderr[-2000:])
                    self.assertTrue(any("N11DeepDocument" in line for line in lines), lines)
                    self.assertEqual(negative.verdict(e, r, None), [], r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
