"""Pixel temurin-jar module-envelope ADTs triad (INV-QUAL-007 + / - / regression).

Defect: compiling ``data Bit = O | I deriving Eq`` through
``ghc-jvm-module-envelope`` declined cleanly with
``Main.$c==#0: nested case is outside the producer scope``. The
derived ``$c==``/``$c/=`` workers compare nullary constructors by tag:
nested ``PrimAlt``-``DEFAULT`` chains over ``dataToTagSmall#`` and
``==#`` ending in a ``tagToEnum#`` terminal (or a ``Bool`` dispatch
over one). The REF case lane admitted neither tag primop, so the
worker fell through to the scalar extractor, which refuses nested
cases.

Fix (general, zero per-test special-casing): Note [Tag-conversion
primop family] in ``native-hs/plan/ModuleRefCaseLower.hs``.
``dataToTag[#Small][#Large]`` suspends exactly like an application
scrutinee (the lifted operand is entered; the resume computes
``info.tag - 1`` into the case binder word local) while ``tagToEnum#``
evaluates inline (its word operand is reloaded per alternative, the
dispatch covers the result tycon's nullary constructors exactly, and
each arm allocates through the established boxed path). Every gate
keys on primop identity plus representation and tycon-table structure,
never binding names. Along the way this also repaired the inline
comparison materialization the family needs: the ``==#``/``/=#``/
``<#``/``<=#`` (and unsigned ``<``/``<=``) join emitted a jump to a
``primTN`` label it never defined, so any worker using one failed the
finished-method assembly; the true-target arms now own their label.
The ``>#``/``>=#`` arms were already correct and are byte-identical.

Triad:
  +  bit admits end to end; single/manual still admit (pinned as
     no-behavior-change witnesses). The exact tag gates are pinned by
     ``checkTagConversionFamily`` in ``ModuleRefCaseLowerCheck``.
  -  pair (let-bound worker) still declines; every structural
     violation of the family refuses with the producer-scope
     diagnostic (Haskell pins); no ``--`` flags are added; no binding
     names leak into the lane.
  regression  the pre-fix decline diagnostic is gone for the Eq
     workers, and the Note cross-references resolve.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD_ROOT = ROOT / ".build"
FRONTEND_BIN = BUILD_ROOT / "frontend" / "bin" / "ghc-jvm-frontend"
ENVELOPE_BIN = BUILD_ROOT / "native-cli" / "bin" / "ghc-jvm-module-envelope"
SHA256SUM = "/etc/profiles/per-user/angerman/bin/sha256sum"
LOWER = ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs"

BIT_SOURCE = """\
data Bit = O | I deriving Eq
main :: IO ()
main = print (O == I) >> print (O == O)
"""

SINGLE_SOURCE = """\
data One = One Int deriving Eq
main :: IO ()
main = print (One 1 == One 2) >> print (One 1 == One 1)
"""

MANUAL_SOURCE = """\
data Bit = O | I
eqBit :: Bit -> Bit -> Bool
eqBit O O = True
eqBit O I = False
eqBit I O = False
eqBit I I = True
main :: IO ()
main = print (eqBit O I)
"""

PAIR_SOURCE = """\
data P = P Int Int deriving Eq
main :: IO ()
main = print (P 1 2 == P 1 3)
"""

FRONTEND_TIMEOUT_S = 240
ENVELOPE_TIMEOUT_S = 180


def run_child(argv: list[str], timeout_s: int, cwd: Path | None = None):
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd) if cwd is not None else None,
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def have_toolchain() -> str | None:
    """None when the frontend/envelope binaries can run, else a skip reason."""
    if not FRONTEND_BIN.is_file():
        return "ghc-jvm-frontend not built here"
    if not ENVELOPE_BIN.is_file():
        return "ghc-jvm-module-envelope not built here"
    if not Path(SHA256SUM).is_file() and shutil.which("sha256sum") is None:
        return "sha256sum not available here"
    return None


def export_jstg(source: str, workdir: Path) -> tuple[Path, Path]:
    """Export ``Main.hs`` through the real pinned frontend."""
    srcdir = workdir / "src"
    jstgdir = workdir / "jstg"
    outdir = workdir / "ghc-out"
    srcdir.mkdir(parents=True, exist_ok=True)
    jstgdir.mkdir(parents=True, exist_ok=True)
    outdir.mkdir(parents=True, exist_ok=True)
    main_hs = srcdir / "Main.hs"
    main_hs.write_text(source, encoding="utf-8")
    code, out = run_child(
        [str(FRONTEND_BIN), "--jstg-out", str(jstgdir),
         "-O0", "-no-link", "-no-user-package-db", "-package-env", "-",
         "-outputdir", str(outdir), f"-i{srcdir}", str(main_hs)],
        FRONTEND_TIMEOUT_S,
        cwd=ROOT,
    )
    doc = jstgdir / "Main.jstg.json"
    if code != 0 or not doc.is_file():
        raise unittest.SkipTest(f"frontend export unavailable here:\n{out}")
    return doc, main_hs


def run_envelope(doc: Path, source: Path, workdir: Path) -> tuple[bool, str]:
    """Run the real module-envelope binary; return (admitted, output)."""
    out = workdir / "envelope.json"
    code, text = run_child(
        [str(ENVELOPE_BIN), "--doc", str(doc), "--source", str(source),
         "--out", str(out), "--sha256sum", str(SHA256SUM)],
        ENVELOPE_TIMEOUT_S,
        cwd=ROOT,
    )
    admitted = code == 0 and out.is_file() and out.stat().st_size > 0
    return admitted, text


def refusal_binding(output: str) -> str | None:
    """The ``Main.<name>#<ord>`` identity a decline diagnostic names."""
    match = re.search(r"Main\.([A-Za-z_][A-Za-z0-9_']*)#(\d+)", output)
    return match.group(0) if match else None


class TagRegressionTests(unittest.TestCase):
    """Regression leg: the pre-fix decline is gone."""

    def test_note_definition_and_cross_references(self) -> None:
        text = LOWER.read_text(encoding="utf-8")
        definitions = [
            line for line in text.splitlines()
            if re.match(r"\s*--\s*Note \[Tag-conversion primop family\]\s*$", line)
        ]
        self.assertEqual(len(definitions), 1,
                         "regression: the lane Note is missing or duplicated")
        joined = re.sub(r"\n\s*--\s*", " ", text)
        references = re.findall(r"see note \[tag-conversion primop family\]",
                                joined, flags=re.IGNORECASE)
        self.assertGreaterEqual(len(references), 10,
                                "regression: the lane gates lost their Note references")

    def test_tag_chain_no_longer_declines_as_scalar(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-adts-regression-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(BIT_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertNotIn(
                "nested case is outside the producer scope", output,
                f"regression: the Main.$c==#0 scalar refusal is back:\n{output}",
            )
            if not admitted:
                binding = refusal_binding(output)
                self.assertIsNotNone(binding,
                                     f"regression: decline names no binding:\n{output}")
                assert binding is not None
                for worker in ("Main.$c==#", "Main.$c/=#"):
                    self.assertFalse(
                        binding.startswith(worker),
                        f"regression: Eq worker {binding} still refused:\n{output}",
                    )

    def test_tag_workers_lower(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-adts-regression-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(BIT_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            if not admitted:
                binding = refusal_binding(output)
                self.assertIsNotNone(binding,
                                     f"regression: decline names no binding:\n{output}")
                assert binding is not None
                for worker in ("Main.$c==#", "Main.$c/=#", "Main.$fEqBit#"):
                    self.assertFalse(
                        binding.startswith(worker),
                        f"regression: Eq worker {binding} still refused:\n{output}",
                    )
                self.skipTest(f"envelope stops past the Eq workers: {binding}")


class TagPositiveTests(unittest.TestCase):
    """Positive (+) leg: the general family admits end to end."""

    def test_derived_eq_admits(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-adts-positive-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(BIT_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertTrue(admitted,
                            f"positive: derived Eq module still declined:\n{output}")

    def test_sibling_workers_still_admit(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        for name, source in (("single", SINGLE_SOURCE), ("manual", MANUAL_SOURCE)):
            with self.subTest(sibling=name):
                with tempfile.TemporaryDirectory(
                        prefix=f"pixel-adts-positive-{name}-") as tmp:
                    workdir = Path(tmp)
                    doc, main_hs = export_jstg(source, workdir)
                    admitted, output = run_envelope(doc, main_hs, workdir)
                    self.assertTrue(
                        admitted,
                        f"positive: {name} sibling unexpectedly declined:\n{output}",
                    )


class TagNegativeTests(unittest.TestCase):
    """Negative (-) leg: unsupported shapes fail closed; nothing leaks in."""

    def test_let_worker_still_declines(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-adts-negative-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(PAIR_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertFalse(admitted,
                             "negative: let-bound worker unexpectedly admitted")
            self.assertTrue(
                "let is outside the producer scope" in output
                or "lexical variable has no unique JVM local" in output,
                f"negative: let decline lost its diagnostic:\n{output}",
            )

    def test_no_name_based_special_casing(self) -> None:
        for line in LOWER.read_text(encoding="utf-8").splitlines():
            stripped = line.lstrip()
            if stripped.startswith("--") or stripped.startswith("{-"):
                continue
            for token in ("$dEq", "$fEq", "$c==", "$c/="):
                self.assertNotIn(token, line,
                                 f"negative: lane keys on binding name {token}")
            if "Bit" in line:
                self.assertTrue("Large" in line or "Small" in line,
                                f"negative: lane mentions Bit outside tag primops: {line}")

    def test_no_new_flags(self) -> None:
        code, out = run_child(["git", "diff", "--", "native-hs/plan/"], 60,
                              cwd=ROOT)
        self.assertEqual(code, 0)
        for line in out.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            self.assertNotIn('"--', line,
                             f"negative: new flag literal leaks into the lane: {line}")


if __name__ == "__main__":
    unittest.main()
