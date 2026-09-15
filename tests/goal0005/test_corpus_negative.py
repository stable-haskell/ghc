# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.3, §7.4: the negative corpus, case by case.

A negative case is a directory under `oracle/0005/corpus/` whose `CATEGORY`
names a §7.3 row. Its `EXPECT` (JSON) gives an optional mutation and, per
level, the tool, its argv, the exit status, the phase and a diagnostic
substring. A case counts only if it is refused as `EXPECT` states at both
levels. After a build-phase failure no partial JAR remains and the output
directory holds nothing but `src/`, `jstg/` and `ghc/`. Every case outside N11
has an oracle exit status per level in `oracle/0005/expected/<N><level>.status`.

Not covered, as freeze §2 requires stating:
* the diagnostic is a substring of standard output and error; the rest of the
  output is not checked;
* a case that runs the compiler, the validator or the launcher directly skips
  the earlier phases, so whether they would refuse the same input is not
  checked (for a `build` case, a refusal at an earlier phase changes the exit
  status and fails the verdict);
* for cases outside N11, the oracle `.status` file must exist; its value is
  not compared with the JVM run;
* leftovers: a build's output directory here, and `{out_jar}` in
  tests/goal0005/test_negative_leftovers.py; launcher and validator cases write
  no artifact;
* mutations are the governor's chosen edits of documents and manifests; other
  corruptions of the same artifacts are not run.

The comparison, the placeholders and the mutations are in
`scripts/goal0005_negative.py`; their controls run in `make check`
(`test_negative_tooling.py`). This file runs in `make goal0005-tests`, and so
in `make check`; `make goal0005-negative` runs it alone. Inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import json
import subprocess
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

CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
LEVELS = ("-O0", "-O1")
TIMEOUT = 900


def cases() -> list[Path]:
    return sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text().strip().startswith("N"))


def unclean() -> str:
    return subprocess.run(["git", "status", "--porcelain", "--untracked-files=all", "--", str(CORPUS), str(EXPECTED)],
                          cwd=ROOT, capture_output=True, text=True, check=True, timeout=120).stdout


class NegativeCorpus(unittest.TestCase):
    def test_every_negative_case_is_refused_as_expected_at_both_levels(self) -> None:
        self.assertEqual(unclean(), "", "oracle/0005 corpus or expected outputs are untracked or modified at HEAD")
        found = cases()
        self.assertTrue(found, "no negative cases")
        with tempfile.TemporaryDirectory() as tmp:
            for case in found:
                expect = json.loads((case / "EXPECT").read_bytes())
                category = (case / "CATEGORY").read_text().strip()
                for level in LEVELS:
                    with self.subTest(case=case.name, level=level):
                        if category != "N11":
                            self.assertTrue((EXPECTED / f"{case.name}{level}.status").is_file(), "no oracle status")
                        work = Path(tmp) / f"{case.name}{level}"
                        work.mkdir()
                        e = expect["levels"][level]
                        values = negative.prepare(case, level, work, expect.get("mutation"), e["argv"])
                        r = procgroup.run(negative.expand(e["argv"], values), cwd=ROOT, timeout=TIMEOUT)
                        out = Path(values["out"][0]) if e["tool"] == "build" else None
                        self.assertEqual(negative.verdict(e, r, out), [], r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
