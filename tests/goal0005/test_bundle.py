# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §12: reproduction bundles and their control.

* A planted mismatch: P07TwoArgs at -O1 against its frozen output with one byte
  changed. `ghc_jvm.py bundle` exits 1 and writes a bundle holding only
  P07TwoArgs's modules, `ARGS`, the invocation, the argv of every step (with
  paths replaced by placeholders), the tool and JAR hashes, the profile, the
  JSTG documents and both outputs. After the bundle moves to another directory,
  `ghc_jvm.py replay` reproduces the mismatch from the bundle alone.
* A matching run: the same program against its true frozen output. `bundle`
  exits 0 and `replay` reproduces the match.
* Controls: a bundle whose `actual.out` is altered is not reproduced (exit 1,
  naming it). A bundle whose recorded RTS JAR hash is altered is refused as
  another tool set (exit 2). A non-empty bundle directory is refused.

Not covered, as freeze §2 requires stating: `make goal0005-bundles` over the
whole corpus (outside `make check`); a bundle of a build failure (the same code
path, not exercised here); a replay on another machine, which the tool hashes
refuse rather than attempt; `actual.err` is recorded but not compared.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
PROGRAM = "P07TwoArgs"
TIMEOUT = 900
BUNDLE_FILES = ["ARGS", "actual.err", "actual.out", "expected.out", "hashes.json", "invocation.json", "jstg", "modules",
                "profile.sb", "status.json", "steps.json"]


def driver(*args: str):
    return procgroup.run([sys.executable, str(DRIVER), *args], timeout=TIMEOUT)


def modules() -> list[Path]:
    return sorted(p for p in (CORPUS / PROGRAM).glob("*.hs") if p.name != "Main.hs")


def bundle(target: Path, expected: Path):
    arg = (CORPUS / PROGRAM / "ARGS").read_text(encoding="utf-8").strip()
    return driver("bundle", "--bundle", str(target), "--entry", f"{PROGRAM}.entry", "-O1", f"--args={arg}",
                  "--expected", str(expected), *map(str, modules()))


class Bundles(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        base = Path(cls.tmp.name)
        frozen = (EXPECTED / f"{PROGRAM}-O1.out").read_bytes()
        wrong = base / "wrong.out"
        wrong.write_bytes(frozen[:-2] + bytes([frozen[-2] ^ 1]) + frozen[-1:])
        cls.mismatch = bundle(base / "written" / "mismatch", wrong)
        cls.match = bundle(base / "written" / "match", EXPECTED / f"{PROGRAM}-O1.out")
        cls.moved = base / "elsewhere"
        cls.moved.mkdir()
        for name in ("mismatch", "match"):
            if (base / "written" / name).exists():
                shutil.move(str(base / "written" / name), str(cls.moved / name))
        shutil.rmtree(base / "written", ignore_errors=True)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def test_a_planted_mismatch_is_bundled(self) -> None:
        self.assertEqual(self.mismatch.returncode, 1, self.mismatch.stderr[-3000:])
        b = self.moved / "mismatch"
        self.assertEqual(sorted(p.name for p in b.iterdir()), BUNDLE_FILES)
        self.assertEqual(sorted(p.name for p in (b / "modules").iterdir()), [p.name for p in modules()])
        steps = json.loads((b / "steps.json").read_text(encoding="utf-8"))
        self.assertEqual([s["step"] for s in steps], ["frontend", "validator", "compiler", "link", "launch"])
        self.assertIn("{out}", " ".join(steps[0]["argv"]))
        self.assertNotIn(self.tmp.name, (b / "steps.json").read_text(encoding="utf-8"))
        hashes = json.loads((b / "hashes.json").read_text(encoding="utf-8"))
        self.assertLessEqual({"frontend", "validator", "compiler.jar", "rts.jar", "java", "program.jar"}, set(hashes))
        self.assertTrue(sorted((b / "jstg").glob("*.jstg.json")))
        self.assertIn("(deny default)", (b / "profile.sb").read_text(encoding="utf-8"))
        self.assertNotEqual((b / "actual.out").read_bytes(), (b / "expected.out").read_bytes())

    def test_the_mismatch_replays_from_the_bundle_alone(self) -> None:
        r = driver("replay", str(self.moved / "mismatch"))
        self.assertEqual(r.returncode, 0, r.stderr[-3000:])
        self.assertIn("reproduced; the run does not match expected.out", r.stderr)

    def test_a_match_is_bundled_and_replayed(self) -> None:
        self.assertEqual(self.match.returncode, 0, self.match.stderr[-3000:])
        r = driver("replay", str(self.moved / "match"))
        self.assertEqual(r.returncode, 0, r.stderr[-3000:])
        self.assertIn("reproduced; the run matches expected.out", r.stderr)

    def test_an_altered_output_is_not_reproduced(self) -> None:
        """Control."""
        copy = Path(self.tmp.name) / "altered"
        shutil.copytree(self.moved / "mismatch", copy)
        (copy / "actual.out").write_bytes(b"0\n")
        r = driver("replay", str(copy))
        self.assertEqual(r.returncode, 1, r.stderr[-3000:])
        self.assertIn("not reproduced; differs in actual.out", r.stderr)

    def test_another_tool_set_is_refused(self) -> None:
        """Control."""
        copy = Path(self.tmp.name) / "retooled"
        shutil.copytree(self.moved / "match", copy)
        hashes = json.loads((copy / "hashes.json").read_text(encoding="utf-8"))
        hashes["rts.jar"] = "0" * 64
        (copy / "hashes.json").write_text(json.dumps(hashes), encoding="utf-8")
        r = driver("replay", str(copy))
        self.assertEqual(r.returncode, 2, r.stderr[-3000:])
        self.assertIn("these tools differ from the bundle's: rts.jar", r.stderr)

    def test_a_non_empty_bundle_directory_is_refused(self) -> None:
        r = bundle(self.moved / "match", EXPECTED / f"{PROGRAM}-O1.out")
        self.assertEqual(r.returncode, 2, r.stderr[-3000:])
        self.assertIn("exists and is not empty", r.stderr)


if __name__ == "__main__":
    unittest.main()
