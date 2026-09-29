# SPDX-License-Identifier: Apache-2.0
"""TAGTOENUM-CODE TC-3 execution: the lowering runs end to end on the JVM.

Builds ``fixtures/TagEnumExec.hs`` (frontend -> compiler -> jar -> link)
at -O0 and -O1 and launches its three entries. ``mapT`` proves the t+1
mapping (22); ``catchOor`` proves a computed out-of-range tag raises the
catchable placeholder (7 via a seq-only handler); ``oorTop`` proves the
uncaught rendering is exactly the profile's
``target_defined.tagtoenum_out_of_range`` class and message (exit 1).

The build intentionally runs the compiler directly on the exported
document instead of ``ghc_jvm.build``: the jstg2 validator in this tree
still refuses 2.1-draft documents, and its dual acceptance arrives with
the ADR-batch merge (which the corpus ``--check-jvm`` covers instead).
Every run asserts the ``tagToEnum#`` sites survived STG, so no case can
pass vacuously if GHC ever folds them away.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))

sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

FIXTURES = Path(__file__).resolve().parent / "fixtures"
SOURCE = FIXTURES / "TagEnumExec.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

# TopHandler.report("program", tagToEnumOutOfRange()): the prog name is the
# program jar's basename; the class and message are byte-equal to native's
# literal-OOR path (measured on the pinned oracle at -O0 and -O1) and are
# what the profile's target_defined.tagtoenum_out_of_range entry records.
WANT_STDERR = (
    "program: Uncaught exception "
    "ghc-internal:GHC.Internal.Exception.ErrorCall:\n"
    "\n"
    "tagToEnum: Argument out of range\n"
)


def _java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def _ensure_toolchain() -> None:
    if RTS_JAR.is_file() and COMPILER_JAR.is_file() and FRONTEND.is_file():
        return
    r = subprocess.run(
        ["make", "--no-print-directory", "frontend", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(
            f"make frontend jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}"
        )


def _build(level: str, work: Path) -> tuple[Path, str]:
    """Frontend -> compiler -> link (no jstg2 step, see module docstring)."""
    out = work / "out"
    src = out / "src"
    jstg = out / "jstg"
    src.mkdir(parents=True)
    shutil.copy(SOURCE, src / SOURCE.name)
    fe = subprocess.run(
        [str(FRONTEND), "--jstg-out", str(jstg), level, "-no-link",
         "-outputdir", str(out / "ghc"), SOURCE.name],
        cwd=src,
        capture_output=True,
        text=True,
        timeout=300,
    )
    if fe.returncode != 0:
        raise AssertionError(f"frontend {level} failed:\n{fe.stderr[-2000:]}")
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    blob = "".join(Path(p).read_text(encoding="utf-8") for p in docs)
    if '"name":"tagToEnum#"' not in blob.replace(" ", ""):
        raise AssertionError(
            f"tagToEnum# eliminated from {level} JSTG; test would be vacuous"
        )
    tmp = out / "program.jar.building"
    classpath = os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)])
    cc = subprocess.run(
        [_java(), "-Xmx1g", "-cp", classpath, "ghcjvm.compiler.Main",
         "--jar", str(tmp), *docs],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=300,
    )
    if cc.returncode != 0:
        raise AssertionError(
            f"compiler {level} failed:\n{cc.stderr[-2000:]}")
    entry = "TagEnumExec.mapT"
    link = subprocess.run(
        [_java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main",
         "--link-only", str(tmp), entry, "0"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=120,
    )
    if link.returncode != 0:
        raise AssertionError(f"link {level} failed:\n{link.stderr[-2000:]}")
    jar = out / "program.jar"
    tmp.rename(jar)
    return jar, blob


def _launch(jar: Path, entry: str, arg: str) -> tuple[int, str, str]:
    record = ghc_jvm.launch(
        [ghc_jvm.RTS_JAR],
        "ghcjvm.rts.Main",
        [],
        [str(jar), entry, arg],
        [jar],
        timeout=120,
        cpu_seconds=240,
    )
    if record.ended is not None:
        raise AssertionError(f"JVM run ended by the {record.ended}")
    err = record.stderr.decode("utf-8", "replace") if record.stderr else ""
    outs = record.stdout.decode("utf-8", "replace") if record.stdout else ""
    return record.status, outs, err


class TagToEnumExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def _jar(self, level: str) -> Path:
        work = Path(tempfile.mkdtemp(prefix="tagtoenum-exec-"))
        self.addCleanup(shutil.rmtree, work, True)
        jar, _ = _build(level, work)
        return jar

    def test_O0_map_runs(self) -> None:
        status, out, err = _launch(self._jar("-O0"), "TagEnumExec.mapT", "2")
        self.assertEqual(status, 0, err[-2000:])
        self.assertEqual(out.strip(), "22", f"stdout={out!r} stderr={err[-1000:]}")

    def test_O1_map_runs(self) -> None:
        status, out, err = _launch(self._jar("-O1"), "TagEnumExec.mapT", "2")
        self.assertEqual(status, 0, err[-2000:])
        self.assertEqual(out.strip(), "22", f"stdout={out!r} stderr={err[-1000:]}")

    def test_O0_catch_computed_oor_answers_7(self) -> None:
        status, out, err = _launch(self._jar("-O0"), "TagEnumExec.catchOor", "0")
        self.assertEqual(status, 0, err[-2000:])
        self.assertEqual(out.strip(), "7", f"stdout={out!r} stderr={err[-1000:]}")

    def test_O1_catch_computed_oor_answers_7(self) -> None:
        status, out, err = _launch(self._jar("-O1"), "TagEnumExec.catchOor", "0")
        self.assertEqual(status, 0, err[-2000:])
        self.assertEqual(out.strip(), "7", f"stdout={out!r} stderr={err[-1000:]}")

    def test_O0_uncaught_oor_renders_and_exits_1(self) -> None:
        status, out, err = _launch(self._jar("-O0"), "TagEnumExec.oorTop", "0")
        self.assertEqual(status, 1, f"stdout={out!r} stderr={err[-1000:]}")
        self.assertEqual(out, "")
        self.assertEqual(err, WANT_STDERR)

    def test_O1_uncaught_oor_renders_and_exits_1(self) -> None:
        status, out, err = _launch(self._jar("-O1"), "TagEnumExec.oorTop", "0")
        self.assertEqual(status, 1, f"stdout={out!r} stderr={err[-1000:]}")
        self.assertEqual(out, "")
        self.assertEqual(err, WANT_STDERR)


if __name__ == "__main__":
    unittest.main()
