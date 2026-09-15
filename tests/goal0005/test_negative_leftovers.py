# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 periodic review (review-1222..3217a684), finding M4: no negative case
leaves a partial executable artifact behind, including the cases that run the
compiler directly (acceptance criterion 2).

The negative runner checks leftover JARs only when the tool is the driver's
`build`. This test covers every negative case whose argv writes `{out_jar}`,
at both levels. It prepares and runs each case exactly as the runner does
(`goal0005_negative.prepare`, `expand`), then checks that neither `{out_jar}` nor
`{out_jar}.tmp` exists.

Control: the same compiler invocation on a case's unmutated documents builds a
JAR at `{out_jar}`, so the check can see one.

Not covered: artifacts other than `{out_jar}` and its `.tmp`, and cases whose
argv names no output JAR (the launcher and validator cases write none).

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

CORPUS = ROOT / "oracle" / "0005" / "corpus"
LEVELS = ("-O0", "-O1")
TIMEOUT = 900


def jar_writing_cases() -> list[Path]:
    out = []
    for case in sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text().strip().startswith("N")):
        expect = json.loads((case / "EXPECT").read_bytes())
        if any("{out_jar}" in expect["levels"][lv]["argv"] for lv in LEVELS):
            out.append(case)
    return out


class NoLeftoverJar(unittest.TestCase):
    def test_compiler_cases_leave_no_jar(self) -> None:
        cases = jar_writing_cases()
        self.assertTrue(cases, "no negative case writes {out_jar}")
        with tempfile.TemporaryDirectory() as tmp:
            for case in cases:
                expect = json.loads((case / "EXPECT").read_bytes())
                for level in LEVELS:
                    with self.subTest(case=case.name, level=level):
                        work = Path(tmp) / f"{case.name}{level}"
                        work.mkdir()
                        e = expect["levels"][level]
                        values = negative.prepare(case, level, work, expect.get("mutation"), e["argv"])
                        r = procgroup.run(negative.expand(e["argv"], values), cwd=ROOT, timeout=TIMEOUT)
                        self.assertEqual(negative.verdict(e, r, None), [], r.stderr[-2000:])
                        jar = Path(values["out_jar"][0])
                        self.assertFalse(jar.exists(), jar)
                        self.assertFalse(jar.with_name(jar.name + ".tmp").exists())

    def test_the_check_sees_a_jar_when_one_is_built(self) -> None:
        """Control: the same compiler argv on a case's unmutated documents writes {out_jar}."""
        case = jar_writing_cases()[0]
        expect = json.loads((case / "EXPECT").read_bytes())
        e = expect["levels"]["-O0"]
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            values = negative.prepare(case, "-O0", work, expect.get("mutation"), e["argv"])
            negative.clean_build(case, "-O0", work / "control-clean")
            values["docs"] = sorted(str(p) for p in (work / "control-clean" / "jstg").glob("*.jstg.json"))
            self.assertTrue(values["docs"], "the clean build wrote no documents")
            r = procgroup.run(negative.expand(e["argv"], values), cwd=ROOT, timeout=TIMEOUT)
            self.assertEqual(r.returncode, 0, r.stderr[-2000:])
            self.assertTrue(Path(values["out_jar"][0]).exists(), values["out_jar"][0])


if __name__ == "__main__":
    unittest.main()
