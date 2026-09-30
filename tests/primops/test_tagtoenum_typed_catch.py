# SPDX-License-Identifier: Apache-2.0
"""Goal 0026 TC-R2 placeholder step (re-scoped, ER-7; NOT XU-D5): ``catch#``
observes the disclosed CP-2 C0 placeholder without matching it.

Builds ``fixtures/TagEnumTypedCatch.hs`` (frontend -> compiler -> jar ->
link) at -O0 and -O1 and launches its three entries. No handler types the
payload as ``ErrorCall``: ``catchPoly`` uses a polymorphic seq-only handler
(the placeholder is WHNF-observable), ``catchSome`` a ``SomeException``-
ascribed but argument-ignoring handler (7 with no fault, as native on the
literal path), and ``catchNeg`` the polymorphic handler over a negative
out-of-range tag (the ``0 <= t`` bound raises too). Each answers 7. A
matching handler still faults (GHC specializes typed ``seq`` to a
constructor match); typed matching stays open until CP-2 retirement. TC-R2
and Goal 0026 AC4 stay open; CP-2 retirement is pending X-statics/X-cycle
and linked ghc-internal.

The build intentionally runs the compiler directly on the exported
document instead of ``ghc_jvm.build`` (see test_tagtoenum_exec). Every
run asserts the ``tagToEnum#`` sites survived STG, so no case can pass
vacuously if GHC ever folds them away.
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
SOURCE = FIXTURES / "TagEnumTypedCatch.hs"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

# "caught" marker each entry answers (a broken raise never yields it).
WANT = {
    "catchPoly": "7",
    "catchSome": "7",
    "catchNeg": "7",
}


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


def _build(level: str, work: Path) -> Path:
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
    entry = "TagEnumTypedCatch.catchPoly"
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
    return jar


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


class TagToEnumTypedCatch(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_toolchain()

    def _jar(self, level: str) -> Path:
        work = Path(tempfile.mkdtemp(prefix="tagtoenum-typed-"))
        self.addCleanup(shutil.rmtree, work, True)
        return _build(level, work)

    def _entry_answers(self, level: str, entry: str) -> None:
        status, out, err = _launch(self._jar(level), f"TagEnumTypedCatch.{entry}", "0")
        self.assertEqual(status, 0, f"stdout={out!r} stderr={err[-2000:]}")
        self.assertEqual(out.strip(), WANT[entry], f"stdout={out!r} stderr={err[-1000:]}")

    def test_O0_catchPoly_answers_7(self) -> None:
        self._entry_answers("-O0", "catchPoly")

    def test_O1_catchPoly_answers_7(self) -> None:
        self._entry_answers("-O1", "catchPoly")

    def test_O0_catchSome_answers_7(self) -> None:
        self._entry_answers("-O0", "catchSome")

    def test_O1_catchSome_answers_7(self) -> None:
        self._entry_answers("-O1", "catchSome")

    def test_O0_catchNeg_answers_7(self) -> None:
        self._entry_answers("-O0", "catchNeg")

    def test_O1_catchNeg_answers_7(self) -> None:
        self._entry_answers("-O1", "catchNeg")


if __name__ == "__main__":
    unittest.main()
