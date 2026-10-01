# SPDX-License-Identifier: Apache-2.0
"""HVA-3: the M-PAP return-frame mutant stays killed by the pap case.

The pap fixture calls the PAP-valued CAF getP twice through non-tail
call sites with live variables across the call (``acc`` in addP, ``q``
and ``n`` in entry). The M-PAP mutant drops the ``pushReturnFrameIfNeeded``
call from ``Codegen.thunkApplyVoid`` (the reviewer's M2, re-applied after
the HVA-2 merge): the program still links, but the saved variables are
lost and pap/-O0 prints 41 instead of 130 -- a silent miscompile, which
only a value assertion catches. At -O1 the same mutant dies with a
NullPointerException on the run (measured, not pinned here).

Method (production tree untouched): copy ``jvm/compiler/src`` to a scratch
dir, apply the one-line edit, rebuild with host javac (``--release 25
-Xlint:all -Werror``, mirroring ``scripts/jvm_module_build_fast.py``),
then build and run pap/-O0 with the mutant classes first on the compiler
classpath (same steps as ``scripts/ghc_jvm.py build``: frontend export,
validator, compiler, link-only). The kill is pinned to: mutant links
(rc 0) and runs (rc 0) but prints bytes other than the committed
EXPECTED-O0 -- the miscompile signature, not a refusal.

The anchor must occur exactly once in the production source; any drift
fails the test (fail-closed) instead of silently testing nothing. The
anchor only exists after the HVA-2 merge, so this test also pins that
refactor.

Note (measured, not asserted): the M1 mutant (applyVoid replaced by
applyRef(target, null)) SURVIVES pap -- it still prints 130 -- exactly
as the review's lane analysis predicts for an Int#-result PAP: nothing
reads the stray null ref lane. M1 stays killed by refarg alone.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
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
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

TIMEOUT = 600

# Exact M-PAP edit: the return-frame push in thunkApplyVoid becomes dead.
# The anchor must occur exactly once in the production source.
ANCHOR = "    pushReturnFrameIfNeeded(k, m);\n"
MUTANT_LINE = "    if (false) pushReturnFrameIfNeeded(k, m); // M-PAP: return frame dropped\n"

CODEGEN_REL = Path("jvm/compiler/src/ghcjvm/compiler/Codegen.java")
FIX = ROOT / "tests" / "e2e" / "fixtures" / "void-apply" / "pap"
MODULES = ("PLib.hs", "PEntry.hs")
ENTRY = "PEntry.entry"
LEVEL = "-O0"


def build_root() -> Path:
    import build_root_guard  # noqa: E402

    return build_root_guard.resolve_build_root(ROOT)


def java_home_bin(tool: str) -> str:
    home = os.environ.get("JAVA_HOME")
    assert home, "JAVA_HOME is not set"
    return str(Path(home) / "bin" / tool)


def mutant_classes(br: Path, scratch: Path) -> Path:
    """Rebuild the compiler from a scratch copy carrying the M-PAP edit."""
    shutil.copytree(ROOT / "jvm" / "compiler" / "src", scratch / "src")
    target = scratch / "src" / "ghcjvm" / "compiler" / "Codegen.java"
    text = target.read_text(encoding="utf-8")
    assert text.count(ANCHOR) == 1, "M-PAP anchor drifted in scratch copy"
    target.write_text(text.replace(ANCHOR, MUTANT_LINE), encoding="utf-8")
    classes = scratch / "classes"
    classes.mkdir()
    sources = sorted((scratch / "src").rglob("*.java"), key=lambda p: p.as_posix())
    assert sources, "no .java sources in scratch copy"
    javac = procgroup.run(
        [java_home_bin("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", str(br / "jvm" / "rts"),
         *(str(p) for p in sources)],
        capture_output=True, text=True, timeout=TIMEOUT)
    javac_out = (javac.stdout or "") + (javac.stderr or "")
    assert javac.returncode == 0, f"mutant javac failed:\n{javac_out[-3000:]}"
    return classes


def build_pap(br: Path, work: Path, compiler_cp: list[Path]) -> tuple[int, str]:
    """Frontend export + validator + compiler + link-only for pap/-O0.

    Same steps as `ghc_jvm.py build`, with an explicit compiler
    classpath. Returns (stage-rc, log): 0 with the program.jar path on
    success, else the failing stage's return code and output.
    """
    src, jstg = work / "src", work / "jstg"
    src.mkdir(parents=True)
    for m in MODULES:
        shutil.copy(FIX / m, src / m)
    fe = procgroup.run(
        [str(br / "frontend" / "bin" / "ghc-jvm-frontend"),
         "--jstg-out", str(jstg), LEVEL, "-no-link",
         "-outputdir", str(work / "ghc"), *MODULES],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if fe.returncode != 0:
        return fe.returncode, f"frontend failed:\n{fe.stderr}"
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    assert docs, "frontend exported no JSTG"
    v = procgroup.run([sys.executable, "-m", "jstg2", *docs], cwd=ROOT,
                      capture_output=True, text=True, timeout=TIMEOUT)
    if v.returncode != 0:
        return v.returncode, f"validator failed:\n{v.stdout}\n{v.stderr}"
    tmp = work / "program.jar.building"
    cp = os.pathsep.join([*(str(p) for p in compiler_cp),
                          str(br / "jvm" / "ghc-jvm-compiler.jar"),
                          str(br / "jvm" / "ghc-jvm-rts.jar")])
    c = procgroup.run(
        [java_home_bin("java"), "-Xmx1g", "-cp", cp, "ghcjvm.compiler.Main",
         "--jar", str(tmp), *docs],
        cwd=ROOT, capture_output=True, text=True, timeout=TIMEOUT)
    if c.returncode != 0:
        return c.returncode, f"compiler failed:\n{c.stdout}\n{c.stderr}"
    link = procgroup.run(
        [java_home_bin("java"), "-Xmx1g", "-cp", str(br / "jvm" / "ghc-jvm-rts.jar"),
         "ghcjvm.rts.Main", "--link-only", str(tmp), ENTRY, "0"],
        cwd=ROOT, capture_output=True, text=True, timeout=TIMEOUT)
    if link.returncode != 0:
        return link.returncode, f"link failed:\n{link.stdout}\n{link.stderr}"
    jar = work / "program.jar"
    tmp.rename(jar)
    return 0, str(jar)


def run_pap(jar: str) -> subprocess.CompletedProcess:
    return procgroup.run(
        [sys.executable, str(ROOT / "scripts" / "ghc_jvm.py"), "run",
         "--jvm", "-Xmx1g", jar, ENTRY, "3"],
        capture_output=True, text=True, timeout=TIMEOUT)


class PapMutant(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.br = build_root()
        for mod in ("rts", "compiler"):
            assert (cls.br / "jvm" / mod).is_dir(), f"module classes missing: {cls.br / 'jvm' / mod}"
        for tool in (cls.br / "frontend" / "bin" / "ghc-jvm-frontend",
                     cls.br / "jvm" / "ghc-jvm-compiler.jar",
                     cls.br / "jvm" / "ghc-jvm-rts.jar"):
            assert tool.exists(), f"build output missing: {tool}"
        src = (ROOT / CODEGEN_REL).read_text(encoding="utf-8")
        hits = src.count(ANCHOR)
        assert hits == 1, f"M-PAP anchor occurs {hits}x, want exactly once"

    def test_baseline_pap_o0_prints_expected(self) -> None:
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-papm-base-") as tmp:
            rc, log = build_pap(self.br, Path(tmp), [])
            self.assertEqual(rc, 0, f"baseline pap/-O0 did not link; kill would be vacuous:\n{log[-3000:]}")
            r = run_pap(log)
            self.assertEqual(r.returncode, 0, f"baseline pap/-O0 run failed:\n{(r.stderr or '')[-2000:]}")
            self.assertEqual(r.stdout.encode(), (FIX / "EXPECTED-O0.out").read_bytes())

    def test_dropped_return_frame_is_killed_by_pap_o0(self) -> None:
        expected = (FIX / "EXPECTED-O0.out").read_bytes()
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-papm-") as tmp:
            scratch = Path(tmp)
            classes = mutant_classes(self.br, scratch / "mut")
            work = scratch / "work"
            work.mkdir()
            rc, log = build_pap(self.br, work, [classes])
            # The kill log travels with the test: quote it on success too.
            print(f"\nM-PAP build: rc={rc} {log[-200:] if rc else 'linked'}")
            self.assertEqual(rc, 0, f"M-PAP refused at build; want the silent miscompile:\n{log[-3000:]}")
            r = run_pap(log)
            print(f"M-PAP run: rc={r.returncode} stdout={r.stdout!r}")
            self.assertEqual(r.returncode, 0,
                             f"M-PAP crashed at -O0; want the wrong-value kill:\n{(r.stderr or '')[-2000:]}")
            self.assertNotEqual(r.stdout.encode(), expected,
                                "M-PAP SURVIVED: mutant pap/-O0 prints the expected bytes")


if __name__ == "__main__":
    unittest.main()
