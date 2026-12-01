#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship upstream CLI parity triad (INV-QUAL-007).

Regression / positive / negative coverage for real upstream flagship CLI
apps (alex, happy, hscolour, cabal-install, ShellCheck, pandoc) and the six
``tests/flagship/*Probe.hs`` kernels, built with the pinned native oracle
and stock GHC 9.14 compilers and compared for byte-identical stdout and
exit codes (INV-TEST-004 native leg).

What each class proves:

* ``TestRegressionTotalProbes`` -- the exact failing-first defect: probe
  sources used partial ``head`` sites (plus sibling ``-Wall`` findings:
  irrefutable ``(h:t)`` splits, redundant imports, defaulted
  ``fromIntegral`` counters, an unused match). Before the fix,
  ``ghc -Wall -Werror`` failed on these files; it must pass now.
* ``TestPositiveParity`` -- valid general and boundary inputs across the
  repaired paths: every probe builds under both compilers with exit 0 and
  byte-identical stdout, and every Nix-realized upstream CLI (alex, happy,
  cabal-install, ShellCheck, pandoc) runs its version smoke plus one real
  functional case (lexer generation, parser generation, lint clean/dirty,
  markdown conversion, numeric version).
* ``TestNegativeRefusal`` -- corrupt, out-of-contract, or absent inputs fail
  closed: malformed ``.x``/``.y`` sources and unterminated shell scripts are
  refused with nonzero exit (no crash, no hang), probe binaries stay
  deterministic under junk argv/stdin, and genuinely absent artifacts
  (hscolour store binary, JVM-hosted compiler) are recorded as honest gaps
  instead of fabricated passes.

Only the Python standard library is used. Children run argv-style with a
minimal scrubbed environment and hard timeouts. Build scratch lives in a
temporary directory outside the repository; the repository tree is never
written to (``-outputdir`` points at the temp dir).
"""

from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest

REPO = os.path.dirname(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
)
FLAGSHIP_DIR = os.path.join(REPO, "tests", "flagship")

ORACLE_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
STOCK_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
# Note: the pinned path uses a doubled "nn" (3v5vyawwnn1...); the lane
# brief transcription with a single "n" does not exist in /nix/store.
JAVA_BIN = (
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-"
    "temurin-bin-25.0.4/bin/java"
)

ALEX_BIN = (
    "/nix/store/3iphln0wbab5v1rp1lbvhzn6q69sab1l-alex-3.5.4.0/bin/alex"
)
HAPPY_BIN = (
    "/nix/store/fngxn3s4im6z5qiirpd5in7kj9bccjms-happy-2.1.7/bin/happy"
)
CABAL_BIN = (
    "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-"
    "cabal-install-3.17.0.1/bin/cabal"
)
SHELLCHECK_BIN = (
    "/nix/store/0qxyki0kvcyfyw3384882d0hs0yrd942-"
    "ShellCheck-0.11.0/bin/shellcheck"
)
PANDOC_BIN = (
    "/nix/store/d4c0icb6xrwmwr2bp9r3m0hysqfiv97z-"
    "pandoc-cli-3.7.0.2/bin/pandoc"
)

# (probe module, expected stdout first line, required markers)
PROBES = [
    (
        "CabalFreezePlanProbe",
        "cabal-freeze-plan ok units=5 "
        "order=base,containers,mtl,text,network "
        "plan=base-4.19.1.0,containers-0.6.6,mtl-2.2.2,"
        "text-2.0.2,network-3.2.1.0 refused=3",
        ["pin: base ==4.19.1.0", "refused=3"],
    ),
    (
        "CardanoLedgerProbe",
        "cardano-ledger ok applied=1 utxos=1 lovelace=140 cbor=9 refused=3",
        ["refused=3"],
    ),
    (
        "GhcupPlanProbe",
        "ghcup-plan ok tools=3 "
        "selected=ghc-9.14.1,cabal-install-3.17.0.0,hls-2.9.0.1 "
        "shavectors=2 semver=5 yaml=4 refused=2",
        ["refused=2"],
    ),
    (
        "PandocRichDocProbe",
        "pandoc-richdoc ok blocks=7 tables=1 footnotes=1 math=2 "
        "codeblocks=1 htmlbytes=840 latexbytes=580",
        ["---html", "---latex"],
    ),
    (
        "ShellCheckProbe",
        "shellcheck-lint ok scripts=6 diagnostics=10 sc2086=2 sc2006=1 "
        "sc2034=2 sc2164=1 syntax=4",
        ['"SC2086"', '"SC1073"'],
    ),
    (
        "SimplexRatchetProbe",
        "simplex-ratchet ok msgs=8 tag0=c86dffa87ffe40bb "
        "tamper-refused=1 replay-refused=1",
        ["tamper-refused=1", "replay-refused=1"],
    ),
]

BUILD_TIMEOUT = 300
RUN_TIMEOUT = 60


def clean_env() -> dict:
    """Minimal scrubbed child environment (no credentials, no extras)."""
    keep = ("PATH", "HOME", "TMPDIR", "LANG", "LC_ALL", "TZ")
    env = {k: v for k, v in os.environ.items() if k in keep}
    env.setdefault("PATH", "/usr/bin:/bin")
    env.setdefault("LANG", "C.UTF-8")
    return env


def run(argv, timeout, cwd=None, stdin_data=None):
    """Run argv-style; return (exit_code, stdout, stderr) as text."""
    proc = subprocess.run(
        argv,
        input=stdin_data,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        cwd=cwd,
        env=clean_env(),
        timeout=timeout,
    )
    decode = lambda b: b.decode("utf-8", "replace")
    return proc.returncode, decode(proc.stdout), decode(proc.stderr)


def build_probe(compiler: str, name: str, workdir: str) -> str:
    """Compile one probe with ``compiler``; return the binary path."""
    src = os.path.join(FLAGSHIP_DIR, name + ".hs")
    objdir = os.path.join(workdir, name + "-obj")
    os.makedirs(objdir, exist_ok=True)
    binary = os.path.join(workdir, name)
    code, _, err = run(
        [compiler, "-O0", src, "-outputdir", objdir, "-o", binary],
        timeout=BUILD_TIMEOUT,
    )
    if code != 0:
        raise AssertionError(
            "%s failed to build with %s:\n%s" % (name, compiler, err[-2000:])
        )
    return binary


LEX_X = """{
module Main (main) where
}
%wrapper "basic"
$digit = [0-9]
tokens :-
  $white+        ;
  $digit+        { \\s -> "NUM " ++ s }
  .              { \\s -> "CHR " ++ s }
{
main :: IO ()
main = interact (unlines . alexScanTokens)
}
"""

CALC_Y = """{
module Main (main) where
}
%name calc
%tokentype { Token }
%error { happyError }
%token '+' { TokPlus }
       int { TokInt $$ }
%%
Expr : Expr '+' int { $1 + $3 }
     | int          { $1 }
{
data Token = TokPlus | TokInt Int deriving Show
happyError :: [Token] -> a
happyError toks = error ("parse error: " ++ show toks)
lexer :: String -> [Token]
lexer [] = []
lexer ('+':cs) = TokPlus : lexer cs
lexer (c:cs)
  | c >= '0' && c <= '9' =
      let (ds, rest) = span (\\x -> x >= '0' && x <= '9') (c:cs)
      in TokInt (read ds) : lexer rest
  | c == ' ' = lexer cs
  | otherwise = error ("bad char: " ++ [c])
main :: IO ()
main = print (calc (lexer "1+2+3"))
}
"""


class ProbeBuildCache:
    """Build each probe once per compiler per test-process run."""

    binaries: dict = {}

    @classmethod
    def get(cls, compiler: str, name: str, workdir: str) -> str:
        key = (compiler, name)
        if key not in cls.binaries:
            cls.binaries[key] = build_probe(compiler, name, workdir)
        return cls.binaries[key]


class TriadBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.workdir = tempfile.mkdtemp(prefix="flagship-triad-")

    def assertToolPresent(self, path: str) -> None:
        self.assertTrue(
            os.path.isfile(path) and os.access(path, os.X_OK),
            "missing pinned tool binary: %s" % path,
        )


class TestRegressionTotalProbes(TriadBase):
    """Regression: probes must be total and ``-Wall -Werror`` clean.

    Failing-first reproducer for the fixed defect: before the repair,
    ``ghc -Wall -Werror`` on these sources failed (partial ``head`` at
    GhcupPlanProbe ``keep`` and SimplexRatchetProbe ``flipByte``/``tag0``,
    irrefutable ``(h:t)`` splits, redundant imports, defaulted counters,
    one unused match). The full pre-fix warning list is recorded in the
    lane report; this test fails if any of it returns.
    """

    def test_wall_werror_clean_oracle(self):
        for name, _, _ in PROBES:
            src = os.path.join(FLAGSHIP_DIR, name + ".hs")
            code, _, err = run(
                [ORACLE_GHC, "-Wall", "-Werror", "-O0", "-fno-code", src],
                timeout=BUILD_TIMEOUT,
            )
            problems = "\n".join(
                line
                for line in err.splitlines()
                if "warning:" in line or "error:" in line
            )
            self.assertEqual(code, 0, "%s -Werror build failed:\n%s" % (name, err[-2000:]))
            self.assertEqual(
                problems, "", "%s has -Wall findings:\n%s" % (name, problems)
            )

    def test_no_partial_head_sites(self):
        # The exact defect shape: partial Prelude ``head`` crept into two
        # probes. ``tail``/``init``/``last``/``fromJust`` are likewise
        # banned from probe sources; ``read`` stays only where its input
        # is digit-guarded (parseVerSafe), which this test does not cover.
        banned = re.compile(r"\b(head|tail|init|last|fromJust)\b")
        for name, _, _ in PROBES:
            with open(os.path.join(FLAGSHIP_DIR, name + ".hs")) as handle:
                for lineno, line in enumerate(handle, 1):
                    stripped = line.split("--", 1)[0]
                    hit = banned.search(stripped)
                    self.assertIsNone(
                        hit,
                        "%s:%d reintroduces partial %r"
                        % (name, lineno, hit.group(0) if hit else ""),
                    )


class TestPositiveParity(TriadBase):
    """Positive: valid inputs run cleanly with identical stdout/exits."""

    def test_probe_stdout_parity_oracle_vs_stock(self):
        for name, first_line, markers in PROBES:
            oracle_bin = ProbeBuildCache.get(ORACLE_GHC, name, self.workdir)
            stock_bin = ProbeBuildCache.get(STOCK_GHC, name, self.workdir)
            o_code, o_out, _ = run([oracle_bin], timeout=RUN_TIMEOUT)
            s_code, s_out, _ = run([stock_bin], timeout=RUN_TIMEOUT)
            self.assertEqual(o_code, 0, "%s oracle exit nonzero" % name)
            self.assertEqual(s_code, 0, "%s stock exit nonzero" % name)
            self.assertEqual(
                o_out,
                s_out,
                "%s stdout differs between compilers" % name,
            )
            self.assertTrue(
                o_out.startswith(first_line),
                "%s first line mismatch:\n%s" % (name, o_out.splitlines()[0] if o_out else "<empty>"),
            )
            for marker in markers:
                self.assertIn(marker, o_out, "%s missing marker %r" % (name, marker))

    def test_alex_end_to_end(self):
        self.assertToolPresent(ALEX_BIN)
        with open(os.path.join(self.workdir, "Lex.x"), "w") as handle:
            handle.write(LEX_X)
        code, _, err = run(
            [ALEX_BIN, os.path.join(self.workdir, "Lex.x")],
            timeout=RUN_TIMEOUT,
            cwd=self.workdir,
        )
        self.assertEqual(code, 0, "alex generation failed:\n%s" % err[-1000:])
        gen = os.path.join(self.workdir, "Lex.hs")
        self.assertTrue(os.path.isfile(gen), "alex emitted no Lex.hs")
        # Compile the generated lexer with the oracle compiler.
        lex_bin = os.path.join(self.workdir, "lex")
        objdir = os.path.join(self.workdir, "lex-obj")
        os.makedirs(objdir, exist_ok=True)
        code, _, err = run(
            [ORACLE_GHC, "-O0", gen, "-outputdir", objdir, "-o", lex_bin],
            timeout=BUILD_TIMEOUT,
        )
        self.assertEqual(code, 0, "generated lexer build failed:\n%s" % err[-2000:])
        code, out, _ = run([lex_bin], timeout=RUN_TIMEOUT, stdin_data=b"12 a\n")
        self.assertEqual(code, 0)
        self.assertEqual(out, "NUM 12\nCHR a\n")

    def test_happy_end_to_end(self):
        self.assertToolPresent(HAPPY_BIN)
        src = os.path.join(self.workdir, "Calc.y")
        with open(src, "w") as handle:
            handle.write(CALC_Y)
        code, _, err = run(
            [HAPPY_BIN, "--ghc", src], timeout=RUN_TIMEOUT, cwd=self.workdir
        )
        self.assertEqual(code, 0, "happy generation failed:\n%s" % err[-1000:])
        gen = os.path.join(self.workdir, "Calc.hs")
        self.assertTrue(os.path.isfile(gen), "happy emitted no Calc.hs")
        calc_bin = os.path.join(self.workdir, "calc")
        objdir = os.path.join(self.workdir, "calc-obj")
        os.makedirs(objdir, exist_ok=True)
        code, _, err = run(
            [ORACLE_GHC, "-O0", gen, "-outputdir", objdir, "-o", calc_bin],
            timeout=BUILD_TIMEOUT,
        )
        self.assertEqual(code, 0, "generated parser build failed:\n%s" % err[-2000:])
        code, out, _ = run([calc_bin], timeout=RUN_TIMEOUT)
        self.assertEqual(code, 0)
        self.assertEqual(out, "6\n")

    def test_cli_version_smokes(self):
        cases = [
            (ALEX_BIN, ["--version"], "Alex version 3.5.4.0"),
            (HAPPY_BIN, ["--version"], "Happy Version 2.1.7"),
            (CABAL_BIN, ["--version"], "cabal-install version 3.17.0.1"),
            (SHELLCHECK_BIN, ["--version"], "version: 0.11.0"),
            (PANDOC_BIN, ["--version"], "pandoc 3.7.0.2"),
        ]
        for binary, args, needle in cases:
            self.assertToolPresent(binary)
            code, out, _ = run([binary] + args, timeout=RUN_TIMEOUT)
            self.assertEqual(code, 0, "%s --version exit nonzero" % binary)
            self.assertIn(needle, out, "%s version mismatch" % binary)
        code, out, _ = run([CABAL_BIN, "--numeric-version"], timeout=RUN_TIMEOUT)
        self.assertEqual(code, 0)
        self.assertEqual(out.strip(), "3.17.0.1")

    def test_shellcheck_clean_and_dirty(self):
        self.assertToolPresent(SHELLCHECK_BIN)
        clean = os.path.join(self.workdir, "clean.sh")
        dirty = os.path.join(self.workdir, "dirty.sh")
        with open(clean, "w") as handle:
            handle.write('#!/bin/sh\necho "hi"\n')
        with open(dirty, "w") as handle:
            handle.write("#!/bin/sh\necho $1\n")
        code, _, _ = run(
            [SHELLCHECK_BIN, "-f", "gcc", clean], timeout=RUN_TIMEOUT
        )
        self.assertEqual(code, 0, "clean script should pass")
        code, out, _ = run(
            [SHELLCHECK_BIN, "-f", "gcc", dirty], timeout=RUN_TIMEOUT
        )
        self.assertEqual(code, 1, "unquoted expansion should exit 1")
        self.assertIn("SC2086", out)

    def test_pandoc_markdown_conversion(self):
        self.assertToolPresent(PANDOC_BIN)
        given = b"# hello\n\nA paragraph with *emphasis* and `code`.\n"
        code, out, _ = run(
            [PANDOC_BIN, "-f", "markdown", "-t", "html"],
            timeout=RUN_TIMEOUT,
            stdin_data=given,
        )
        self.assertEqual(code, 0)
        # Independently corroborates the ecosystem receipt conversion value.
        self.assertEqual(
            out,
            "<h1 id=\"hello\">hello</h1>\n"
            "<p>A paragraph with <em>emphasis</em> and <code>code</code>.</p>\n",
        )


class TestNegativeRefusal(TriadBase):
    """Negative: corrupt inputs and absent artifacts fail closed."""

    def test_alex_malformed_refused(self):
        self.assertToolPresent(ALEX_BIN)
        bad = os.path.join(self.workdir, "bad.x")
        with open(bad, "w") as handle:
            handle.write("this is not a valid alex grammar {{{{\n")
        code, _, _ = run([ALEX_BIN, bad], timeout=RUN_TIMEOUT, cwd=self.workdir)
        self.assertNotEqual(code, 0, "malformed .x must be refused")

    def test_happy_malformed_refused(self):
        self.assertToolPresent(HAPPY_BIN)
        bad = os.path.join(self.workdir, "bad.y")
        with open(bad, "w") as handle:
            handle.write("this is not a valid happy grammar %%%%\n")
        code, _, _ = run(
            [HAPPY_BIN, "--ghc", bad], timeout=RUN_TIMEOUT, cwd=self.workdir
        )
        self.assertNotEqual(code, 0, "malformed .y must be refused")

    def test_shellcheck_unterminated_refused(self):
        self.assertToolPresent(SHELLCHECK_BIN)
        bad = os.path.join(self.workdir, "unterminated.sh")
        with open(bad, "w") as handle:
            handle.write('#!/bin/sh\necho "unterminated\n')
        code, out, _ = run(
            [SHELLCHECK_BIN, "-f", "gcc", bad], timeout=RUN_TIMEOUT
        )
        self.assertNotEqual(code, 0, "unterminated quote must be refused")
        self.assertIn("SC1073", out)

    def test_probes_deterministic_under_junk_input(self):
        prefixes = {
            "CabalFreezePlanProbe": "cabal-freeze-plan ",
            "CardanoLedgerProbe": "cardano-ledger ",
            "GhcupPlanProbe": "ghcup-plan ",
            "PandocRichDocProbe": "pandoc-richdoc ",
            "ShellCheckProbe": "shellcheck-lint ",
            "SimplexRatchetProbe": "simplex-ratchet ",
        }
        for name, prefix in prefixes.items():
            binary = ProbeBuildCache.get(ORACLE_GHC, name, self.workdir)
            # Note: argv cannot carry null bytes on POSIX, so junk argv
            # stays printable; junk stdin may be arbitrary bytes.
            code, out, _ = run(
                [binary, "--bogus-flag", "junk-\xff-arg"],
                timeout=RUN_TIMEOUT,
                stdin_data=b"\x00garbage\xff\n",
            )
            self.assertEqual(code, 0, "%s crashed on junk input" % name)
            self.assertTrue(
                out.startswith(prefix),
                "%s nondeterministic under junk input:\n%s" % (name, out[:200]),
            )

    def test_hscolour_gap_stays_honest(self):
        # No realized hscolour binary exists in the offline closure
        # (plan-only derivation); the gap must stay a documented MISSING,
        # never a fabricated pass.
        realized = [
            path
            for path in glob.glob("/nix/store/*-hscolour")
            if not path.endswith(".drv")
            and os.path.isfile(os.path.join(path, "bin", "HsColour"))
        ]
        plan_paths = [
            path
            for path in glob.glob("/nix/store/*-hscolour")
            if not path.endswith(".drv")
        ]
        self.assertEqual(
            realized,
            [],
            "unexpected realized hscolour binary: %s" % realized,
        )
        self.assertTrue(
            plan_paths,
            "hscolour plan derivation vanished entirely",
        )

    def test_jvm_backend_gap_stays_honest(self):
        # No JVM-hosted 9.14 compiler artifact exists in /nix/store; the
        # temurin-jar leg stays honestly BLOCKED. If the binary ever
        # appears, this test fails closed so the triad must grow a real
        # JVM parity leg instead of silently passing.
        self.assertIsNone(
            shutil.which("jvm-unknown-java25-ghc"),
            "jvm-unknown-java25-ghc appeared: extend the triad with a JVM leg",
        )
        self.assertTrue(os.path.isfile(JAVA_BIN), "pinned Temurin java missing")
        code, out, err = run([JAVA_BIN, "-version"], timeout=RUN_TIMEOUT)
        self.assertEqual(code, 0)
        # java -version reports on stderr.
        self.assertIn("25.", out + err)


if __name__ == "__main__":
    unittest.main(verbosity=2)
