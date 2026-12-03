# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
``arith001`` nested-``let`` slice (``main_sat`` lone-``DEFAULT`` and
multi-field unpack resumes).

Defect: upstream GHC testsuite ``arith001`` (``Data.Ratio`` conversions
with ``where``-bound ``Rational``/``Integer``/``Double`` thunks) refused
in ``ghc-jvm-module-envelope`` with ``invalid document: lexical resume
source is not one boxed-Int case``. The lexical plan walk already
admitted the whole ``main_sat`` (nested ``let`` thunks, lone-``DEFAULT``
suspension, two-field ``(,)`` unpacks), but the emitter's resume
lowering only projected the single boxed-``Int`` shape, so the four
pair unpacks and the lone ``DEFAULT`` had no lowering.

Fix (general, zero per-test special-casing): the resume binds the
delivered object and projects exactly the source fields the
alternative binds, resolved through the request's own constructor
table against the document's declared layout, limited to the carrier
read set the native validator admits (``C0``/``W1``/``R1``/``R2``).
Anything wider refuses loudly instead of emitting an unchecked cast.

Scope (``INV-TEST-001..004``): this triad pins the nested-``let`` resume
lowering -- See Note [General lexical resume unpacking] -- plus the real
frontend/envelope
binaries on the pinned upstream fixture and small self-generated
programs, JVM execution under ``-Xverify:all`` against native GHC
differential stdout, and fail-closed negatives. The ``+`` variants stay
inside the validated carrier read set; wider layouts keep refusing.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

METHODS = ROOT / "native-hs" / "plan" / "ModuleLexicalThunkMethods.hs"
CHECK = ROOT / "native-hs" / "plan" / "ModuleLexicalThunkMethodsCheck.hs"

BIN = ROOT / ".build" / "native-cli" / "bin"
ENVELOPE_BIN = BIN / "ghc-jvm-module-envelope"
FRONTEND_BIN = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
DRIVER_BIN = BIN / "jvm-unknown-java25-ghc"
SHA256SUM = shutil.which("sha256sum") or "/etc/profiles/per-user/angerman/bin/sha256sum"

FIXTURE = ROOT / "tests" / "e2e" / "fixtures" / "upstream-arith001"
FIXTURE_HS = FIXTURE / "Main.hs"
FIXTURE_STDOUT = FIXTURE / "Main.stdout"

NOTE_TITLE = "General lexical resume unpacking"
OLD_REFUSAL = "lexical resume source is not one boxed-Int case"
NEW_REFUSAL = "lexical resume source is outside the suspended data/DEFAULT family"
READ_SET_REFUSAL = "lexical resume unpack layout is outside the validated carrier read set"

# A smaller sibling of upstream arith001: nested lets over two
# lifted-pair unpacks. Both resumes sit inside the validated carrier
# read set, so the envelope must admit.
PAIR_UNPACK_SOURCE = """\
main :: IO ()
main = print (s + fromIntegral e)
  where
    (s, e) = decodeFloat (1.5 :: Double)
"""

# A three-field tuple unpack over an opaque application: the plan
# walk admits the single-constructor shape, but the carrier read set
# stops at pairs, so the envelope must keep refusing loudly.
TRIPLE_SOURCE = """\
main :: IO ()
main = print tot
  where
    t = unzip3 [(1::Int, 2::Int, 3::Int)]
    tot = case unzip3 [(4::Int, 5::Int, 6::Int)] of (a,b,c) -> length a + length b + length c
"""

# A multi-constructor dispatch needing a real tag check: the
# opaque static scrutinee keeps a two-alternative case over an
# application inside the thunk body, so the plan walk admits it but
# the emitter (which only lowers tag-free single-constructor and
# DEFAULT resumes) must refuse.
EITHER_SOURCE = """\
{-# NOINLINE e #-}
e :: Either Int Int
e = Left 1

main :: IO ()
main = print (tot + t)
  where
    t = length (show (1 :: Int))
    tot = case e of { Left v -> v; Right w -> w }
"""

FRONTEND_TIMEOUT_S = 240
ENVELOPE_TIMEOUT_S = 180
DRIVER_TIMEOUT_S = 600
RUN_TIMEOUT_S = 120
NATIVE_TIMEOUT_S = 300


def run_child(argv: list[str], timeout_s: int, cwd: Path | None = None,
              env: dict | None = None):
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd) if cwd is not None else None,
        stdin=subprocess.DEVNULL,
        text=True,
        env=env,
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


def _driver_bin() -> Path:
    raw = os.environ.get("TEST_HC", "").strip()
    return Path(raw) if raw else DRIVER_BIN


def have_driver() -> str | None:
    """None when the JVM driver pipeline can run, else a skip reason."""
    reason = have_toolchain()
    if reason is not None:
        return reason
    if not _driver_bin().is_file():
        return "jvm-unknown-java25-ghc not built here"
    if find_java() is None:
        return "java not available here"
    return None


def find_java() -> str | None:
    """Resolve the JVM launcher the same way scripts/bounded_jar_run.py does."""
    import os

    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        candidate = Path(java_home) / "bin" / "java"
        if candidate.is_file():
            return str(candidate)
    found = shutil.which("java")
    return found


def find_native_ghc() -> str | None:
    """Resolve a native GHC for differential execution, else None."""
    candidates = [
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
        shutil.which("ghc"),
    ]
    for candidate in candidates:
        if candidate and Path(candidate).is_file():
            return candidate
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
    admitted = out.is_file() and out.stat().st_size > 0
    return admitted, text


def build_jar(source: Path, workdir: Path) -> tuple[Path | None, str]:
    """Build a jar through the real JVM driver; return (jar, output)."""
    jar = workdir / "prog.jar"
    code, text = run_child(
        [str(_driver_bin()), "--no-daemon", "-O0", str(source),
         "-o", str(jar)],
        DRIVER_TIMEOUT_S,
        cwd=ROOT,
    )
    if code == 0 and jar.is_file():
        return jar, text
    return None, text


def run_jar(jar: Path, extra: list[str] | None = None) -> tuple[int, str]:
    """Run a jar under HotSpot with full verification; return (rc, output)."""
    java = find_java()
    assert java is not None
    code, text = run_child(
        [java, "-Xverify:all", "-jar", str(jar)] + (extra or []),
        RUN_TIMEOUT_S,
        cwd=ROOT,
    )
    return code, text


def run_native(source: Path, workdir: Path) -> tuple[str | None, str]:
    """Compile and run through native GHC; return (stdout, log)."""
    ghc = find_native_ghc()
    if ghc is None:
        return None, "native GHC not available here"
    prog = workdir / "native-prog"
    code, text = run_child(
        [ghc, "-O0", str(source), "-o", str(prog)],
        NATIVE_TIMEOUT_S,
        cwd=workdir,
    )
    if code != 0:
        return None, f"native build failed:\n{text}"
    code, text = run_child([str(prog)], RUN_TIMEOUT_S, cwd=workdir)
    if code != 0:
        return None, f"native run failed:\n{text}"
    return text, ""


class NestedLetRegressionTests(unittest.TestCase):
    """Regression leg: the exact quoted defect is gone."""

    def test_note_definition_and_cross_references(self) -> None:
        methods = METHODS.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", methods,
                      "regression: the resume-unpacking Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", methods,
                      "regression: the lowering lost its Note reference")
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn(f"See Note [{NOTE_TITLE}]", check,
                      "regression: the checks lost their Note reference")

    def test_old_boxed_int_only_refusal_gone(self) -> None:
        methods = METHODS.read_text(encoding="utf-8")
        self.assertNotIn(OLD_REFUSAL, methods,
                         "regression: the boxed-Int-only refusal is back")
        self.assertIn(NEW_REFUSAL, methods,
                      "regression: the general resume refusal is missing")

    def test_no_name_based_special_casing(self) -> None:
        text = METHODS.read_text(encoding="utf-8")
        for lineno, line in enumerate(text.splitlines(), start=1):
            stripped = line.strip()
            if stripped.startswith("--"):
                continue
            for token in ("arith001", "r42", "nu42", "de42", "main_sat"):
                self.assertNotIn(
                    token, line,
                    f"regression: ModuleLexicalThunkMethods.hs:{lineno} "
                    f"special-cases a test name",
                )

    def test_arith001_envelope_admits(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        if not FIXTURE_HS.is_file():
            self.skipTest("upstream arith001 fixture not checked out here")
        with tempfile.TemporaryDirectory(prefix="arith001-let-regression-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(
                FIXTURE_HS.read_text(encoding="utf-8"), workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertTrue(
                admitted,
                f"regression: upstream arith001 still refused:\n{output}",
            )

    def test_arith001_executes_with_exact_stdout(self) -> None:
        reason = have_driver()
        if reason is not None:
            self.skipTest(reason)
        if not FIXTURE_HS.is_file() or not FIXTURE_STDOUT.is_file():
            self.skipTest("upstream arith001 fixture not checked out here")
        expected = FIXTURE_STDOUT.read_text(encoding="utf-8")
        with tempfile.TemporaryDirectory(prefix="arith001-let-exec-") as tmp:
            workdir = Path(tmp)
            srcdir = workdir / "src"
            srcdir.mkdir(parents=True, exist_ok=True)
            main_hs = srcdir / "Main.hs"
            main_hs.write_text(FIXTURE_HS.read_text(encoding="utf-8"),
                               encoding="utf-8")
            jar, log = build_jar(main_hs, workdir)
            self.assertIsNotNone(jar, f"regression: jar build failed:\n{log}")
            assert jar is not None
            code, output = run_jar(jar)
            self.assertEqual(
                code, 0, f"regression: JVM run failed:\n{output}")
            self.assertEqual(
                output, expected,
                "regression: JVM stdout differs from upstream "
                "arith001.stdout",
            )
            native, log = run_native(main_hs, workdir)
            if native is None:
                self.skipTest(log)
            self.assertEqual(
                output, native,
                "regression: JVM stdout differs from native GHC execution",
            )


class NestedLetPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid nested-let/resume shapes lower and run."""

    def test_pair_unpack_lowers_and_runs(self) -> None:
        reason = have_driver()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="arith001-let-positive-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(PAIR_UNPACK_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertTrue(
                admitted,
                f"positive: pair-unpack variant refused:\n{output}",
            )
            jar, log = build_jar(main_hs, workdir)
            self.assertIsNotNone(jar, f"positive: jar build failed:\n{log}")
            assert jar is not None
            code, jvm_out = run_jar(jar)
            self.assertEqual(code, 0, f"positive: JVM run failed:\n{jvm_out}")
            native, log = run_native(main_hs, workdir)
            if native is None:
                self.skipTest(log)
            self.assertEqual(
                jvm_out, native,
                "positive: JVM stdout differs from native GHC execution",
            )

    def test_haskell_checks_cover_resume_table(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for needle in ("resumeUnpackControls",
                       "arith001LexicalControls",
                       "r0\",obj",
                       "leaves the validated carrier read set"):
            self.assertIn(needle, text,
                          f"positive: methods check lacks {needle}")
        methods = METHODS.read_text(encoding="utf-8")
        self.assertIn("outside the validated carrier read set", methods,
                      "positive: emitter lacks the read-set refusal")


class NestedLetNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract shapes still fail closed."""

    def test_triple_unpack_refuses_read_set(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="arith001-let-negative-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(TRIPLE_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertFalse(
                admitted,
                "negative: three-field unpack admitted outside the read set",
            )
            self.assertIn(
                READ_SET_REFUSAL, output,
                f"negative: triple refusal changed shape:\n{output}",
            )

    def test_multi_way_dispatch_refuses(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="arith001-let-negative-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(EITHER_SOURCE, workdir)
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertFalse(
                admitted, "negative: multi-way tag dispatch admitted")
            self.assertIn(
                NEW_REFUSAL, output,
                f"negative: dispatch refusal changed shape:\n{output}",
            )

    def test_corrupt_scope_refuses(self) -> None:
        reason = have_toolchain()
        if reason is not None:
            self.skipTest(reason)
        if not FIXTURE_HS.is_file():
            self.skipTest("upstream arith001 fixture not checked out here")
        import json

        with tempfile.TemporaryDirectory(prefix="arith001-let-negative-") as tmp:
            workdir = Path(tmp)
            doc, main_hs = export_jstg(
                FIXTURE_HS.read_text(encoding="utf-8"), workdir)
            payload = json.loads(doc.read_text(encoding="utf-8"))
            corrupted = False
            for group in payload.get("bindings", []):
                for bind in group.get("binds", []):
                    ident = bind.get("binder", {}).get("id", {})
                    if (ident.get("module") == "Main"
                            and ident.get("name") == "main_sat"
                            and ident.get("ord") == 0):
                        bind["binder"]["id"]["ord"] = 999999
                        corrupted = True
            self.assertTrue(corrupted, "negative: fixture shape changed")
            doc.write_text(json.dumps(payload), encoding="utf-8")
            admitted, output = run_envelope(doc, main_hs, workdir)
            self.assertFalse(
                admitted, "negative: corrupt scope admitted")
            self.assertTrue(
                len(output.strip()) > 0,
                "negative: corrupt scope refused silently",
            )


if __name__ == "__main__":
    unittest.main()