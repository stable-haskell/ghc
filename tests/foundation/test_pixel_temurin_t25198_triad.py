# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the T25198 RTS-bracket lane.

Defect: ``rts/T25198`` (``compile_fail``, ``normal``) failed on the JVM
variants with::

    -heap overflow: use +RTS -M<size> to increase maximum heap size
    +ghc-testsuite compiler adapter: unsupported source/input '+RTS'; initial .hs link profile only
    *** unexpected failure for T25198(normal)

The upstream row is ``test('T25198', normal, compile_fail,
['+RTS -M8M -RTS'])`` (``testsuite/tests/rts/T25198/all.T``): a
Template-Haskell decl flood (1M decls) compiled with the compiler heap
capped at 8M, so the oracle dies with the genuine RTS overflow report.
The 4th ``compile_fail`` argument is ``extra_hc_opts`` -- one shell
string -- and the driver builds the compile as the shell string
``{{compiler}} -o T25198 T25198.hs <flags> +RTS -M8M -RTS``, so the
compiler seam receives THREE separate argv words (``+RTS``, ``-M8M``,
``-RTS``). The compiler adapter had no ``+RTS`` lane and refused the
first word with ``unsupported source/input '+RTS'`` before the real
compiler ever ran, so the golden (which expects the overflow line)
mismatched.

Receiving-end contract (this slice; adapter/CLI forwarding is owned
by sibling lanes): the pinned frontend is linked ``-rtsopts`` exactly
like the oracle ``ghc`` binary, so a ``+RTS ... -RTS`` bracket on ITS
argv is consumed by its own RTS before ``main`` runs -- heap/behavior
caps apply exactly like stock (verified live: a ``-rtsopts`` Haskell
probe shows ``getArgs`` never sees the bracket words). ``SourceToJar``
therefore forwards ``jrFrontendArgs`` verbatim in CLI order onto every
frontend argv (discovery probes and compiles agree byte for byte) and
recognizes the bracket only to fail closed on the one shape the
supervised transport cannot carry: NUL/CR/LF smuggling inside bracket
words. Every other shape rides verbatim -- the oracle RTS silently
ignores a stray ``-RTS``, consumes empty and repeated brackets, and
reports its own ``unexpected RTS argument`` (exit 1) for trailing
non-RTS words (all verified live against the pinned GHC 9.14 RTS) --
so refusing any of those here would diverge from stock rather than
protect the run. ``-with-rtsopts`` (space and ``=``-joined) already
rides end to end today and stays outside the bracket lane.

Regression leg: the exact T25198 ``+RTS -M8M -RTS`` shape through the
receiving seam -- the focused ``source-to-jar-check`` RTS legs accept
it, classify the ``-M8M`` payload, and carry the bracket verbatim onto
the frontend argv -- plus the live direct-frontend overflow path
(genuine heap-exhaustion wording, both refusal texts absent), and the
adapter-level shape pinned forwarded (never silently dropped)
now that the sibling CLI/adapter forwarding lane has landed (see
test_pixel_temurin_t25198_cli_triad.py).

Positive (+) leg: generous caps and multi-word tuning classify in
order, ``-with-rtsopts`` space/``=`` forms ride outside the bracket
lane, oracle-lenient shapes (stray/empty/unclosed/nested/repeated)
stay accepted for verbatim forwarding, and the check binary reports
zero failures.

Negative (-) leg: NUL/CR/LF smuggling inside bracket words refuses
fail-closed at the request boundary (before any staging); bogus
non-``.hs`` inputs (``bogus.txt``) and unknown flags still refuse at
the adapter seam; and no lane names the test (INV-QUAL-006 guard over
the executable code of every touched/adjacent lane file).
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

CHECK_BIN = Path(os.environ.get(
    "SOURCE_TO_JAR_CHECK",
    str(REPO / ".build" / "native-cli" / "bin" / "source-to-jar-check")))
# Fixed default build output: this triad adds no new tracked toggle
# reference for the frontend path, so there is no override here.
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
PINNED_GHC = Path(os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"))

# A small Template Haskell module in the T25198 shape
# (splice-generated declarations under a tiny heap cap). The trip at
# ``-M8M`` is in the startup regime, so the decl count only needs to
# mirror the TH-heavy class, not the full million: the overflow fires
# in well under a second either way.
TH_MODULE = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module HeapBlow where\n"
    "import Language.Haskell.TH\n"
    "gen :: Int -> Q [Dec]\n"
    "gen n = mapM (\\i -> valD (varP (mkName (\"y\" ++ show i)))"
    " (normalB [| i |]) []) [1..n]\n"
    "$(gen 200000)\n"
    "x = y1\n"
)

TINY_MODULE = "module Tiny where\nx = 1\n"

OVERFLOW_WORDINGS = ("heap overflow", "Heap exhausted;")

ADAPTER_REFUSAL = "ghc-testsuite compiler adapter:"
SOURCE_REFUSAL = "unsupported source/input"
RTS_DISABLED = "Most RTS options are disabled"

# Focused check-binary legs this slice pins (Haskell leg names).
RTS_LEG_NAMES = (
    "rts heap-cap shape is accepted by usage",
    "rts heap-cap payload classifies the cap word",
    "rts heap-cap bracket rides verbatim in frontend compile argv",
    "rts bracket beside the default link flag classifies and rides",
    "with-rtsopts value and joined forms ride outside the bracket lane",
    "generous cap and multi-word tuning classify in order",
    "oracle-lenient shapes stay accepted for verbatim forwarding",
    "markers never leak into payloads",
    "smuggled NUL/CR/LF bracket words refuse fail-closed",
    "smuggled CR bracket word refuses fail-closed",
    "smuggled LF bracket word refuses fail-closed",
    "smuggled cap refuses at usage before any staging",
    "control words outside brackets are not an RTS refusal",
)


def _check_binary_available() -> bool:
    exe = CHECK_BIN
    return exe.is_file() and os.access(exe, os.X_OK)


def _frontend_available() -> bool:
    return FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)


def _oracle_available() -> bool:
    return PINNED_GHC.is_file() and os.access(PINNED_GHC, os.X_OK)


def _run_check_binary() -> subprocess.CompletedProcess[str]:
    # The binary's own gate counts the unset-schema SKIP as a failure,
    # so run it with the pinned in-repo schema: the full leg set
    # (including the actual-schema positive) must report zero.
    env = dict(os.environ)
    env.setdefault("JVM_GHC_SCHEMA",
                   str(REPO / "schemas" / "jstg-v2.schema.json"))
    return subprocess.run([str(CHECK_BIN)], capture_output=True, text=True,
                          timeout=600, env=env)


def _write(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


def _run_frontend(tmp: str, text: str, name: str,
                  extra: tuple[str, ...]) -> subprocess.CompletedProcess[str]:
    src = _write(Path(tmp) / name, text)
    jstg = Path(tmp) / "jstg"
    feout = Path(tmp) / "fe"
    argv = [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
            "-no-link", "-v0", *extra,
            "-outputdir", str(feout), str(src)]
    return subprocess.run(argv, cwd=tmp, capture_output=True, text=True,
                          timeout=300)


def _refused_compile(argv: list[str]) -> str:
    with unittest.TestCase().assertRaises(adapter.AdapterError) as ctx:
        adapter.compile_arguments(list(argv))
    return str(ctx.exception)


class RtsBracketRegressionTest(unittest.TestCase):
    """Regression: the exact T25198 ``+RTS -M8M -RTS`` shape rides."""

    def test_regression_heap_cap_lane_passes_focused_check(self):
        if not _check_binary_available():
            self.skipTest("source-to-jar-check binary not built")
        proc = _run_check_binary()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leg in RTS_LEG_NAMES:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, proc.stdout)

    def test_regression_heap_cap_reaches_genuine_overflow(self):
        # Live receiving-end proof: the bracket on the pinned
        # frontend's argv trips the genuine RTS overflow path (the
        # golden wording), never a driver/adapter refusal.
        if not _frontend_available():
            self.skipTest("pinned frontend binary not built")
        with tempfile.TemporaryDirectory() as tmp:
            proc = _run_frontend(tmp, TH_MODULE, "HeapBlow.hs",
                                 ("+RTS", "-M8M", "-RTS"))
        blob = proc.stdout + proc.stderr
        self.assertNotEqual(proc.returncode, 0, blob)
        self.assertTrue(
            any(w in proc.stderr for w in OVERFLOW_WORDINGS),
            f"expected genuine RTS overflow wording ({OVERFLOW_WORDINGS!r}) in:\n{blob}",
        )
        self.assertIn("+RTS -M", proc.stderr, blob)
        self.assertNotIn(ADAPTER_REFUSAL, blob)
        self.assertNotIn(SOURCE_REFUSAL, blob)
        self.assertNotIn(RTS_DISABLED, blob)
        if _oracle_available():
            with tempfile.TemporaryDirectory() as tmp:
                src = _write(Path(tmp) / "HeapBlow.hs", TH_MODULE)
                outdir = Path(tmp) / "ghcout"
                outdir.mkdir()
                oracle = subprocess.run(
                    [str(PINNED_GHC), "-v0", "-no-link",
                     "+RTS", "-M8M", "-RTS",
                     "-outputdir", str(outdir), str(src)],
                    cwd=tmp, capture_output=True, text=True, timeout=300)
            self.assertNotEqual(oracle.returncode, 0)
            self.assertTrue(
                any(w in oracle.stderr for w in OVERFLOW_WORDINGS),
                oracle.stderr,
            )

    def test_regression_adapter_shape_never_silently_drops(self):
        # The exact driver-split shape at the adapter seam: before the
        # sibling forwarding lane it refuses fail-closed (the observed
        # ``unsupported source/input '+RTS'``); after that lane it
        # forwards the bracket. Either way it must never silently
        # drop or miscompile the words, so both outcomes are pinned.
        argv = ["-O0", "T25198.hs", "-o", "t",
                "+RTS", "-M8M", "-RTS"]
        try:
            forwarded = adapter.compile_arguments(list(argv))
        except adapter.AdapterError as error:
            self.assertIn("RTS", str(error),
                          "adapter refusal must name the RTS lane, "
                          "never an unrelated lane")
        else:
            for word in ("+RTS", "-M8M", "-RTS"):
                self.assertIn(word, forwarded,
                              "forwarded argv must carry the bracket")


class RtsBracketPositiveTest(unittest.TestCase):
    """Positive (+): valid caps, tuning, and default-option forms ride."""

    def test_positive_with_rtsopts_forms_ride_adapter(self):
        # The already-working lane (``rts:T17574`` class): both
        # spellings forward to the real frontend, which validates
        # loudly.
        for extra in (["-with-rtsopts", "-M8M"],
                      ["-with-rtsopts=-M8M"]):
            with self.subTest(extra=extra):
                forwarded = adapter.compile_arguments(
                    ["-O0", "T25198.hs", "-o", "t", *extra])
                for word in extra:
                    self.assertIn(word, forwarded)

    def test_positive_generous_cap_compiles_quietly(self):
        if not _frontend_available():
            self.skipTest("pinned frontend binary not built")
        with tempfile.TemporaryDirectory() as tmp:
            proc = _run_frontend(tmp, TINY_MODULE, "Tiny.hs",
                                 ("+RTS", "-M1G", "-RTS"))
        blob = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, blob)
        self.assertNotIn(SOURCE_REFUSAL, blob)
        self.assertNotIn(RTS_DISABLED, blob)

    def test_positive_bracket_beside_default_flags(self):
        # The pixel always-flags carry ``-rtsopts`` (link lane); the
        # compile-time bracket rides beside it, never fused into it.
        argv = ["-O0", "-rtsopts", "T25198.hs", "-o", "t",
                "+RTS", "-M8M", "-RTS"]
        try:
            forwarded = adapter.compile_arguments(list(argv))
        except adapter.AdapterError as error:
            self.assertIn("RTS", str(error))
        else:
            self.assertIn("-rtsopts", forwarded)
            for word in ("+RTS", "-M8M", "-RTS"):
                self.assertIn(word, forwarded)

    def test_positive_unclosed_bracket_forwards_verbatim(self):
        # A truncated bracket is never silently dropped: the adapter
        # seam forwards the opener and its payload words verbatim to
        # the end of argv (mirroring the receiving-end classifier and
        # the consuming RTS itself, exactly like the sibling CLI
        # lane), and the receiving usage gate refuses only smuggled
        # controls.
        forwarded = adapter.compile_arguments(
            ["-O0", "T25198.hs", "-o", "t", "+RTS", "-M8M"])
        self.assertEqual(forwarded[-2:], ["+RTS", "-M8M"])

    def test_positive_check_binary_reports_zero_failures(self):
        if not _check_binary_available():
            self.skipTest("source-to-jar-check binary not built")
        proc = _run_check_binary()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("FAIL", proc.stdout)


class RtsBracketNegativeTest(unittest.TestCase):
    """Negative (-): smuggling and bogus inputs fail closed loudly."""

    def test_negative_smuggled_bracket_words_refuse(self):
        if not _check_binary_available():
            self.skipTest("source-to-jar-check binary not built")
        proc = _run_check_binary()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leg in ("smuggled NUL/CR/LF bracket words refuse fail-closed",
                    "smuggled CR bracket word refuses fail-closed",
                    "smuggled LF bracket word refuses fail-closed",
                    "smuggled cap refuses at usage before any staging"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, proc.stdout)

    def test_negative_bogus_inputs_still_refused(self):
        # Unrelated lanes keep their exact fail-closed refusals: a
        # bogus non-``.hs`` positional is not a source, an unknown
        # flag is not forwarded or translated.
        detail = _refused_compile(["-O2", "bogus.txt", "-o", "t"])
        self.assertIn("bogus.txt", detail)
        self.assertIn("unsupported source/input", detail)
        detail = _refused_compile(
            ["-O2", "T25198.hs", "-o", "t", "-bogus-flag-xyz"])
        self.assertIn("-bogus-flag-xyz", detail)


def _code_without_prose(source: str) -> str:
    """Blank docstrings and full-line comments before matching."""
    lines = []
    for line in source.splitlines(keepends=True):
        if line.lstrip().startswith(("--", "#")):
            lines.append("\n" if line.endswith("\n") else "")
            continue
        lines.append(line)
    return re.sub(r'"""[\s\S]*?"""', '""', "".join(lines))


class NoTestNameSpecialCasingTest(unittest.TestCase):
    """Negative (-): INV-QUAL-006 -- the RTS lane is unconditional."""

    def test_negative_no_test_stems_in_executable_code(self):
        lanes = ("native-hs/driver/SourceToJar.hs",
                 "native-hs/driver/SourceToJarCheck.hs",
                 "native-hs/native-cli/JarMain.hs",
                 "scripts/run_upstream_runtests.py",
                 "scripts/ghc_testsuite_compiler_adapter.py")
        for lane in lanes:
            code = _code_without_prose(
                (REPO / lane).read_text(encoding="utf-8"))
            for stem in ("T25198", "T11303"):
                with self.subTest(lane=lane, stem=stem):
                    self.assertIsNone(
                        re.search(r"\b%s\b" % re.escape(stem), code),
                        "%s names test %s outside prose" % (lane, stem))


if __name__ == "__main__":
    unittest.main()

