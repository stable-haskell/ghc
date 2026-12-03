"""Pixel temurin-jar static char literal triad (INV-QUAL-007 + / - / regression).

Defect (T14163, temurin-jar Wave 1 job-1147): a module with a static
``CharLiteral`` constructor argument (a top-level ``C# 'a'`` cell)
declined cleanly with ``module-envelope: declined: invalid document:
envelope request disagrees with itself: constructor argument literal
has no static-argument shape (char)``. ``staticArgOf`` in
``native-hs/plan/ModuleProduce.hs``, ``native-hs/plan/ModuleEnvelope.hs``
and ``helloStaticArg`` in ``native-hs/codegen/EnvelopePackager.hs``
handled ``NumberLiteral`` but refused ``CharLiteral``, even though a
``Char#`` codepoint encodes a static 32-bit word exactly like the
``C#``/RTS carrier. The envelope reuses the ``ModuleProduce`` request
construction, so the refusal surfaced through the request-refusal
taxonomy as a self-contradiction instead of admitting.

Fix (general, zero benchmark/test special-casing): Note [Static char
literal] admits the decimal codepoint spelling (canonical JSTG JSON)
and the single-character spelling (in-memory producers) as
``LM.ArgWord`` in all three lanes; every other spelling refuses
fail-closed.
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
PRODUCE = ROOT / "native-hs" / "plan" / "ModuleProduce.hs"
ENVELOPE = ROOT / "native-hs" / "plan" / "ModuleEnvelope.hs"
PACKAGER = ROOT / "native-hs" / "codegen" / "EnvelopePackager.hs"

CHAR_SOURCE = """\
module Main (main) where

{-# NOINLINE cBmp #-}
cBmp :: Char
cBmp = 'a'

{-# NOINLINE cSup #-}
cSup :: Char
cSup = '\\x1F600'

{-# NOINLINE cNul #-}
cNul :: Char
cNul = '\\0'

main :: IO ()
main = print cBmp >> print cSup >> print cNul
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


class CharRegressionTests(unittest.TestCase):
    """Regression leg: the pre-fix decline is gone."""

    def test_note_definition_and_cross_references(self) -> None:
        definitions = []
        references = 0
        for path in (PRODUCE, ENVELOPE, PACKAGER):
            text = path.read_text(encoding="utf-8")
            definitions += [
                line for line in text.splitlines()
                if re.match(r"\s*--\s*Note \[Static char literal\]\s*$", line)
            ]
            joined = re.sub(r"\n\s*--\s*", " ", text)
            references += len(re.findall(
                r"See Note \[Static char literal\]", joined))
        self.assertEqual(len(definitions), 1,
                         "regression: the lane Note is missing or duplicated")
        self.assertGreaterEqual(references, 3,
                                "regression: the lane gates lost their Note references")

    def test_char_static_no_longer_declines_as_shapeless(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-charlit-regression-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(CHAR_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertNotIn(
                "has no static-argument shape (char)", output,
                f"regression: the T14163 char refusal is back:\n{output}",
            )
            if not admitted:
                self.skipTest(f"envelope stops past the char statics:\n{output}")


class CharPositiveTests(unittest.TestCase):
    """Positive (+) leg: BMP, supplementary and NUL admit end to end."""

    def test_char_statics_admit(self) -> None:
        # One module carries all three boundary cells: BMP 'a', the
        # supplementary plane and NUL. Any refusal declines the whole
        # module, so admission covers every boundary. The exact
        # codepoint words are pinned by ``staticCharAssembly`` in
        # ``ModuleProduceCheck``.
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-charlit-positive-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(CHAR_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertTrue(admitted,
                            f"positive: char static module still declined:\n{output}")

class CharNegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed char shapes fail closed."""

    def test_out_of_range_codepoint_still_declines(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="pixel-charlit-negative-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(CHAR_SOURCE, workdir)
            text = doc.read_text(encoding="utf-8")
            tampered, count = re.subn(r'"value"\s*:\s*"97"', '"value": "1114112"', text)
            self.assertEqual(count, 1,
                             "negative: expected exactly one BMP char literal to tamper")
            doc.write_text(tampered, encoding="utf-8")
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertFalse(admitted,
                             "negative: out-of-range char unexpectedly admitted")
            self.assertIn("static char literal is not a Unicode codepoint", output,
                          f"negative: char decline lost its diagnostic:\n{output}")

    def test_no_new_flags(self) -> None:
        code, out = run_child(["git", "diff", "--", "native-hs/plan/",
                               "native-hs/codegen/"], 60, cwd=ROOT)
        self.assertEqual(code, 0)
        for line in out.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            self.assertNotIn('"--', line,
                             f"negative: new flag literal leaks into the lane: {line}")

    def test_lane_keys_on_literal_kind_never_names(self) -> None:
        code, out = run_child(["git", "diff", "--", "native-hs/plan/ModuleProduce.hs",
                               "native-hs/plan/ModuleEnvelope.hs",
                               "native-hs/codegen/EnvelopePackager.hs"], 60, cwd=ROOT)
        self.assertEqual(code, 0)
        for line in out.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            stripped = line[1:].lstrip()
            if stripped.startswith("--"):
                continue
            for token in ("cBmp", "cSup", "cNul", "$c", '"Main"'):
                self.assertNotIn(token, line,
                                 f"negative: lane keys on binding name {token}")


if __name__ == "__main__":
    unittest.main()
