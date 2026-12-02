#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship real-workload differential triad (INV-QUAL-007).

Deep real-workload coverage for the upstream flagship CLIs (alex, happy,
cabal-install, ShellCheck, pandoc), complementing the smoke-level
``test_flagship_upstream_cli_triad.py`` with multi-rule grammars, real
repository scripts, and byte-exact document goldens.

* ``TestRegressionRealWorkloads`` -- the exact failing-first defects: a
  single-rule lexer conflates keywords and identifiers, a precedence-free
  calculator mis-evaluates ``2+3*4``, and ``\\s ->`` constant actions in
  ``.x`` sources break ``-Wall -Werror`` on the generated code. Each test
  fails if the naive shape returns.
* ``TestPositiveRealWorkloads`` -- valid general and boundary inputs across
  the repaired paths: the multi-rule lexer and the precedence calculator
  build under both compilers with exit 0 and byte-identical stdout,
  ``cabal check``/``sdist`` verify a minimal package offline, ShellCheck
  JSON covers every real ``scripts/*.sh`` file, and pandoc native/HTML/
  LaTeX conversions match pinned goldens.
* ``TestNegativeRealWorkloads`` -- corrupt, out-of-contract, or absent
  inputs fail closed: malformed ``.x``/``.y`` sources, runtime parse
  errors, broken ``.cabal`` files, unknown pandoc readers, and genuinely
  absent artifacts (hscolour store binary, JVM-hosted compiler) are
  recorded as honest gaps instead of fabricated passes.

Only the Python standard library is used. Children run argv-style with a
minimal scrubbed environment and hard timeouts. Build scratch lives in a
temporary directory outside the repository; the repository tree is never
written to (``-outputdir`` points at the temp dir).
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import subprocess
import tarfile
import tempfile
import unittest

REPO = os.path.dirname(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
)
FLAGSHIP_DIR = os.path.join(REPO, "tests", "flagship")
SCRIPTS_DIR = os.path.join(REPO, "scripts")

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

# Real repository shell scripts under test (sorted for determinism).
REAL_SCRIPTS = [
    "build_native_assets.sh",
    "build_native_ghc.sh",
    "install_dropin_toolchain.sh",
    "jvm_java_toolchain.sh",
    "remote_ssh.sh",
]
# Scripts currently clean under ShellCheck JSON (exit 0, ``[]``).
CLEAN_SCRIPTS = [
    "build_native_assets.sh",
    "build_native_ghc.sh",
    "remote_ssh.sh",
]
# Scripts with known findings: {name: (line, code)}; each currently yields
# exactly one warning diagnostic. Fails closed if the scripts change.
WARN_SCRIPTS = {
    "install_dropin_toolchain.sh": (91, 1007),
    "jvm_java_toolchain.sh": (6, 1007),
}

BUILD_TIMEOUT = 300
RUN_TIMEOUT = 60


# Multi-rule lexer: keywords must win over the identifier rule, numbers
# over the catch-all, and operators stay distinct. Constant actions use
# ``\_ ->`` so the generated code stays ``-Wall -Werror`` clean (a naive
# ``\s ->`` constant trips ``-Wunused-matches`` on every keyword rule).
LEX_X = """{
module Main (main) where
}
%wrapper "basic"
$digit = [0-9]
$alpha = [a-zA-Z]
tokens :-
  $white+        ;
  "if"           { \\_ -> "KW_IF" }
  "then"         { \\_ -> "KW_THEN" }
  "else"         { \\_ -> "KW_ELSE" }
  $digit+        { \\s -> "NUM " ++ s }
  $alpha [$alpha $digit \\_]* { \\s -> "ID " ++ s }
  "+"            { \\_ -> "PLUS" }
  "*"            { \\_ -> "STAR" }
  "("            { \\_ -> "LPAREN" }
  ")"            { \\_ -> "RPAREN" }
  .              { \\s -> "CHR " ++ s }
{
main :: IO ()
main = interact (unlines . alexScanTokens)
}
"""

# Precedence-climbing calculator: ``*`` binds tighter than ``+`` and
# parentheses override. Stdin-driven (one expression per line) so runtime
# parse failures are observable as nonzero exits.
CALC_Y = """{
module Main (main) where
}
%name calc
%tokentype { Token }
%error { happyError }
%token '+' { TokPlus }
       '*' { TokStar }
       '(' { TokLParen }
       ')' { TokRParen }
       int { TokInt $$ }
%left '+'
%left '*'
%%
Expr : Expr '+' Term { $1 + $3 }
     | Term          { $1 }
Term : Term '*' Factor { $1 * $3 }
     | Factor          { $1 }
Factor : '(' Expr ')' { $2 }
       | int          { $1 }
{
data Token = TokPlus | TokStar | TokLParen | TokRParen | TokInt Int deriving (Show, Eq)
happyError :: [Token] -> a
happyError toks = error ("parse error: " ++ show toks)
lexer :: String -> [Token]
lexer [] = []
lexer ('+':cs) = TokPlus : lexer cs
lexer ('*':cs) = TokStar : lexer cs
lexer ('(':cs) = TokLParen : lexer cs
lexer (')':cs) = TokRParen : lexer cs
lexer (c:cs)
  | c >= '0' && c <= '9' =
      let (ds, rest) = span (\\x -> x >= '0' && x <= '9') (c:cs)
      in TokInt (read ds) : lexer rest
  | c == ' ' || c == '\\n' || c == '\\t' = lexer cs
  | otherwise = error ("bad char: " ++ [c])
evalExpr :: String -> Int
evalExpr = calc . lexer
main :: IO ()
main = do
  contents <- getContents
  mapM_ (print . evalExpr) (lines contents)
}
"""

# Keyword/identifier regression input and its exact token stream. A naive
# single-rule lexer emits ``ID if`` / ``ID then`` here instead of keywords.
LEX_REGRESSION_INPUT = b"if iffy thenx else2\n"
LEX_REGRESSION_EXPECTED = "KW_IF\nID iffy\nID thenx\nID else2\n"

# General lexer workload: keywords, multi-digit numbers, identifiers with
# digits/underscores, operators, and parentheses.
LEX_GENERAL_INPUT = b"if foo then 42 else 7\n12 + 3 * (4 + x1)\n"
LEX_GENERAL_EXPECTED = (
    "KW_IF\nID foo\nKW_THEN\nNUM 42\nKW_ELSE\nNUM 7\n"
    "NUM 12\nPLUS\nNUM 3\nSTAR\nLPAREN\nNUM 4\nPLUS\nID x1\nRPAREN\n"
)

# Calculator workload: precedence (``2+3*4=14``, not 20), parentheses
# (``(1+2)*3=9``), and left-associative chaining (``10+20+30=60``).
CALC_INPUT = b"2+3*4\n(1+2)*3\n10+20+30\n"
CALC_EXPECTED = "14\n9\n60\n"

RICH_MD = (
    b"# Report\n\nSummary with *emphasis*, **strong**, and `code`.\n\n"
    b"- alpha\n- beta\n- gamma\n\n1. first\n2. second\n\n"
    b"| A | B |\n|---|---|\n| 1 | 2 |\n"
)

# Pinned pandoc 3.7.0.2 goldens for RICH_MD (byte-exact; raw strings so
# LaTeX backslashes stay literal). Regenerate only with the pinned binary.
NATIVE_GOLDEN = r"""[ Header 1 ( "report" , [] , [] ) [ Str "Report" ]
, Para
    [ Str "Summary"
    , Space
    , Str "with"
    , Space
    , Emph [ Str "emphasis" ]
    , Str ","
    , Space
    , Strong [ Str "strong" ]
    , Str ","
    , Space
    , Str "and"
    , Space
    , Code ( "" , [] , [] ) "code"
    , Str "."
    ]
, BulletList
    [ [ Plain [ Str "alpha" ] ]
    , [ Plain [ Str "beta" ] ]
    , [ Plain [ Str "gamma" ] ]
    ]
, OrderedList
    ( 1 , Decimal , Period )
    [ [ Plain [ Str "first" ] ] , [ Plain [ Str "second" ] ] ]
, Table
    ( "" , [] , [] )
    (Caption Nothing [])
    [ ( AlignDefault , ColWidthDefault )
    , ( AlignDefault , ColWidthDefault )
    ]
    (TableHead
       ( "" , [] , [] )
       [ Row
           ( "" , [] , [] )
           [ Cell
               ( "" , [] , [] )
               AlignDefault
               (RowSpan 1)
               (ColSpan 1)
               [ Plain [ Str "A" ] ]
           , Cell
               ( "" , [] , [] )
               AlignDefault
               (RowSpan 1)
               (ColSpan 1)
               [ Plain [ Str "B" ] ]
           ]
       ])
    [ TableBody
        ( "" , [] , [] )
        (RowHeadColumns 0)
        []
        [ Row
            ( "" , [] , [] )
            [ Cell
                ( "" , [] , [] )
                AlignDefault
                (RowSpan 1)
                (ColSpan 1)
                [ Plain [ Str "1" ] ]
            , Cell
                ( "" , [] , [] )
                AlignDefault
                (RowSpan 1)
                (ColSpan 1)
                [ Plain [ Str "2" ] ]
            ]
        ]
    ]
    (TableFoot ( "" , [] , [] ) [])
]
"""

HTML_GOLDEN = r"""<h1 id="report">Report</h1>
<p>Summary with <em>emphasis</em>, <strong>strong</strong>, and
<code>code</code>.</p>
<ul>
<li>alpha</li>
<li>beta</li>
<li>gamma</li>
</ul>
<ol type="1">
<li>first</li>
<li>second</li>
</ol>
<table>
<thead>
<tr>
<th>A</th>
<th>B</th>
</tr>
</thead>
<tbody>
<tr>
<td>1</td>
<td>2</td>
</tr>
</tbody>
</table>
"""

LATEX_GOLDEN = r"""\section{Report}\label{report}

Summary with \emph{emphasis}, \textbf{strong}, and \texttt{code}.

\begin{itemize}
\tightlist
\item
  alpha
\item
  beta
\item
  gamma
\end{itemize}

\begin{enumerate}
\def\labelenumi{\arabic{enumi}.}
\tightlist
\item
  first
\item
  second
\end{enumerate}

\begin{longtable}[]{@{}ll@{}}
\toprule\noalign{}
A & B \\
\midrule\noalign{}
\endhead
\bottomrule\noalign{}
\endlastfoot
1 & 2 \\
\end{longtable}
"""

REALWORK_CABAL = """cabal-version: 3.0
name: realwork
version: 0.1.0.0
synopsis: real workload probe
description: Minimal offline probe for cabal check and sdist verification.
license: Apache-2.0
author: flagship-triad
maintainer: flagship-triad@example.com
category: Testing
extra-source-files: README.md
library
  exposed-modules: RealWork
  hs-source-dirs: src
  build-depends: base >=4.18 && <5
  default-language: Haskell2010
"""

REALWORK_HS = """module RealWork (calc) where

calc :: Int -> Int
calc x = x * 2
"""

REALWORK_README = "realwork probe package\n"

# ShellCheck JSON diagnostics must carry these keys (pinned 0.11.0 schema).
SC_REQUIRED_KEYS = ("file", "line", "column", "level", "code", "message")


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


def build_lexer(compiler: str, workdir: str) -> str:
    """Generate the multi-rule lexer and compile it ``-Wall -Werror``."""
    src = os.path.join(workdir, "LexMulti.x")
    if not os.path.isfile(src):
        with open(src, "w") as handle:
            handle.write(LEX_X)
    gen = os.path.join(workdir, "LexMulti.hs")
    code, _, err = run([ALEX_BIN, src, "-o", gen], timeout=RUN_TIMEOUT)
    if code != 0:
        raise AssertionError("alex generation failed:\n%s" % err[-2000:])
    binary = os.path.join(workdir, "lexmulti")
    objdir = os.path.join(workdir, "lexmulti-obj")
    os.makedirs(objdir, exist_ok=True)
    code, _, err = run(
        [compiler, "-Wall", "-Werror", "-O0", gen,
         "-outputdir", objdir, "-o", binary],
        timeout=BUILD_TIMEOUT,
    )
    if code != 0:
        raise AssertionError(
            "lexer -Wall -Werror build failed with %s:\n%s"
            % (compiler, err[-2000:])
        )
    return binary


def build_calc(compiler: str, workdir: str) -> str:
    """Generate the precedence calculator and compile ``-Wall -Werror``."""
    src = os.path.join(workdir, "CalcPrec.y")
    if not os.path.isfile(src):
        with open(src, "w") as handle:
            handle.write(CALC_Y)
    gen = os.path.join(workdir, "CalcPrec.hs")
    code, _, err = run(
        [HAPPY_BIN, "--ghc", src, "-o", gen], timeout=RUN_TIMEOUT
    )
    if code != 0:
        raise AssertionError("happy generation failed:\n%s" % err[-2000:])
    binary = os.path.join(workdir, "calcprec")
    objdir = os.path.join(workdir, "calcprec-obj")
    os.makedirs(objdir, exist_ok=True)
    code, _, err = run(
        [compiler, "-Wall", "-Werror", "-O0", gen,
         "-outputdir", objdir, "-o", binary],
        timeout=BUILD_TIMEOUT,
    )
    if code != 0:
        raise AssertionError(
            "calculator -Wall -Werror build failed with %s:\n%s"
            % (compiler, err[-2000:])
        )
    return binary


class WorkloadBuildCache:
    """Build each workload binary once per compiler per test-process run."""

    binaries: dict = {}

    @classmethod
    def get(cls, kind: str, compiler: str, workdir: str) -> str:
        key = (kind, compiler)
        if key not in cls.binaries:
            if kind == "lexer":
                cls.binaries[key] = build_lexer(compiler, workdir)
            elif kind == "calc":
                cls.binaries[key] = build_calc(compiler, workdir)
            else:
                raise AssertionError("unknown workload kind: %s" % kind)
        return cls.binaries[key]


class TriadBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.workdir = tempfile.mkdtemp(prefix="flagship-realwork-")

    def assertToolPresent(self, path: str) -> None:
        self.assertTrue(
            os.path.isfile(path) and os.access(path, os.X_OK),
            "missing pinned tool binary: %s" % path,
        )


class TestRegressionRealWorkloads(TriadBase):
    """Regression: exact failing-first defects of the real workloads.

    Each test encodes the naive shape that must stay fixed: keyword
    conflation, precedence-free evaluation, and ``-Wall``-dirty generated
    code. If any naive shape returns, the corresponding test fails.
    """

    def test_lexer_keyword_vs_identifier_regression(self):
        self.assertToolPresent(ALEX_BIN)
        self.assertToolPresent(ORACLE_GHC)
        binary = WorkloadBuildCache.get("lexer", ORACLE_GHC, self.workdir)
        code, out, _ = run(
            [binary], timeout=RUN_TIMEOUT, stdin_data=LEX_REGRESSION_INPUT
        )
        self.assertEqual(code, 0)
        # Failing-first: a single-rule lexer emits "ID if" instead of
        # "KW_IF" and "ID then" instead of "KW_THEN".
        self.assertEqual(out, LEX_REGRESSION_EXPECTED)

    def test_calc_precedence_regression(self):
        self.assertToolPresent(HAPPY_BIN)
        self.assertToolPresent(ORACLE_GHC)
        binary = WorkloadBuildCache.get("calc", ORACLE_GHC, self.workdir)
        code, out, _ = run(
            [binary], timeout=RUN_TIMEOUT, stdin_data=CALC_INPUT
        )
        self.assertEqual(code, 0)
        # Failing-first: a precedence-free grammar evaluates 2+3*4 as 20
        # (left-to-right) instead of 14, and (1+2)*3 as 6 instead of 9.
        self.assertEqual(out, CALC_EXPECTED)

    def test_generated_wall_werror_clean_regression(self):
        self.assertToolPresent(ALEX_BIN)
        self.assertToolPresent(HAPPY_BIN)
        self.assertToolPresent(ORACLE_GHC)
        # Regenerate into this class workdir (fresh sources per class).
        lex_src = os.path.join(self.workdir, "LexMulti.x")
        with open(lex_src, "w") as handle:
            handle.write(LEX_X)
        lex_gen = os.path.join(self.workdir, "LexMulti.hs")
        code, _, err = run(
            [ALEX_BIN, lex_src, "-o", lex_gen], timeout=RUN_TIMEOUT
        )
        self.assertEqual(code, 0, "alex regen failed:\n%s" % err[-1000:])
        calc_src = os.path.join(self.workdir, "CalcPrec.y")
        with open(calc_src, "w") as handle:
            handle.write(CALC_Y)
        calc_gen = os.path.join(self.workdir, "CalcPrec.hs")
        code, _, err = run(
            [HAPPY_BIN, "--ghc", calc_src, "-o", calc_gen],
            timeout=RUN_TIMEOUT,
        )
        self.assertEqual(code, 0, "happy regen failed:\n%s" % err[-1000:])
        for gen in (lex_gen, calc_gen):
            code, _, err = run(
                [ORACLE_GHC, "-Wall", "-Werror", "-O0", "-fno-code", gen],
                timeout=BUILD_TIMEOUT,
            )
            problems = "\n".join(
                line
                for line in err.splitlines()
                if "warning:" in line or "error:" in line
            )
            self.assertEqual(
                code, 0, "%s -Werror check failed:\n%s" % (gen, err[-2000:])
            )
            self.assertEqual(
                problems, "",
                "generated file has -Wall findings:\n%s" % problems,
            )


class TestPositiveRealWorkloads(TriadBase):
    """Positive: valid inputs run cleanly with identical stdout/exits."""

    def test_lexer_parity_oracle_vs_stock(self):
        self.assertToolPresent(ALEX_BIN)
        oracle_bin = WorkloadBuildCache.get("lexer", ORACLE_GHC, self.workdir)
        stock_bin = WorkloadBuildCache.get("lexer", STOCK_GHC, self.workdir)
        for given, expected in (
            (LEX_REGRESSION_INPUT, LEX_REGRESSION_EXPECTED),
            (LEX_GENERAL_INPUT, LEX_GENERAL_EXPECTED),
        ):
            o_code, o_out, _ = run(
                [oracle_bin], timeout=RUN_TIMEOUT, stdin_data=given
            )
            s_code, s_out, _ = run(
                [stock_bin], timeout=RUN_TIMEOUT, stdin_data=given
            )
            self.assertEqual(o_code, 0, "oracle lexer exit nonzero")
            self.assertEqual(s_code, 0, "stock lexer exit nonzero")
            self.assertEqual(o_out, s_out, "lexer stdout differs")
            self.assertEqual(o_out, expected, "lexer output mismatch")

    def test_calc_parity_oracle_vs_stock(self):
        self.assertToolPresent(HAPPY_BIN)
        oracle_bin = WorkloadBuildCache.get("calc", ORACLE_GHC, self.workdir)
        stock_bin = WorkloadBuildCache.get("calc", STOCK_GHC, self.workdir)
        o_code, o_out, _ = run(
            [oracle_bin], timeout=RUN_TIMEOUT, stdin_data=CALC_INPUT
        )
        s_code, s_out, _ = run(
            [stock_bin], timeout=RUN_TIMEOUT, stdin_data=CALC_INPUT
        )
        self.assertEqual(o_code, 0, "oracle calc exit nonzero")
        self.assertEqual(s_code, 0, "stock calc exit nonzero")
        self.assertEqual(o_out, s_out, "calc stdout differs")
        self.assertEqual(o_out, CALC_EXPECTED)

    def test_calc_boundary_inputs(self):
        self.assertToolPresent(HAPPY_BIN)
        self.assertToolPresent(ORACLE_GHC)
        binary = WorkloadBuildCache.get("calc", ORACLE_GHC, self.workdir)
        cases = [
            (b"42\n", "42\n"),
            (b"  7  \n", "7\n"),
            (b"((2))\n", "2\n"),
            (b"0+0*0\n", "0\n"),
            (b"100*200+300\n", "20300\n"),
        ]
        for given, expected in cases:
            code, out, _ = run(
                [binary], timeout=RUN_TIMEOUT, stdin_data=given
            )
            self.assertEqual(code, 0, "calc failed on %r" % given)
            self.assertEqual(out, expected, "calc wrong on %r" % given)

    def test_cabal_check_and_sdist_offline(self):
        self.assertToolPresent(CABAL_BIN)
        pkgdir = os.path.join(self.workdir, "realwork")
        srcdir = os.path.join(pkgdir, "src")
        os.makedirs(srcdir, exist_ok=True)
        with open(os.path.join(pkgdir, "realwork.cabal"), "w") as handle:
            handle.write(REALWORK_CABAL)
        with open(os.path.join(srcdir, "RealWork.hs"), "w") as handle:
            handle.write(REALWORK_HS)
        with open(os.path.join(pkgdir, "README.md"), "w") as handle:
            handle.write(REALWORK_README)
        # cabal check needs no network; the scrubbed env carries no
        # proxy credentials, so a pass is an offline deterministic pass.
        code, out, err = run([CABAL_BIN, "check"], timeout=RUN_TIMEOUT,
                             cwd=pkgdir)
        self.assertEqual(
            code, 0, "cabal check failed:\n%s" % (out + err)[-2000:]
        )
        self.assertNotIn("Error", out + err)
        distdir = os.path.join(self.workdir, "realwork-dist")
        os.makedirs(distdir, exist_ok=True)
        code, out, err = run(
            [CABAL_BIN, "sdist", "--output-directory=" + distdir],
            timeout=RUN_TIMEOUT, cwd=pkgdir,
        )
        self.assertEqual(
            code, 0, "cabal sdist failed:\n%s" % (out + err)[-2000:]
        )
        tarballs = sorted(
            name for name in os.listdir(distdir) if name.endswith(".tar.gz")
        )
        self.assertEqual(
            tarballs, ["realwork-0.1.0.0.tar.gz"],
            "unexpected sdist contents: %s" % tarballs,
        )
        members = set()
        with tarfile.open(os.path.join(distdir, tarballs[0])) as tar:
            members = set(tar.getnames())
        for wanted in (
            "realwork-0.1.0.0/realwork.cabal",
            "realwork-0.1.0.0/src/RealWork.hs",
            "realwork-0.1.0.0/README.md",
        ):
            self.assertIn(wanted, members, "sdist missing %s" % wanted)

    def test_shellcheck_json_real_scripts(self):
        self.assertToolPresent(SHELLCHECK_BIN)
        for name in REAL_SCRIPTS:
            path = os.path.join(SCRIPTS_DIR, name)
            self.assertTrue(os.path.isfile(path), "missing script %s" % name)
        for name in CLEAN_SCRIPTS:
            path = os.path.join(SCRIPTS_DIR, name)
            code, out, err = run(
                [SHELLCHECK_BIN, "-f", "json", path], timeout=RUN_TIMEOUT
            )
            self.assertEqual(
                code, 0, "%s should be ShellCheck-clean:\n%s" % (name, err[-1000:])
            )
            try:
                diags = json.loads(out)
            except json.JSONDecodeError:
                self.fail("%s JSON unparseable:\n%s" % (name, out[:500]))
            self.assertEqual(diags, [], "%s should yield no diagnostics" % name)
        for name, (line, scode) in WARN_SCRIPTS.items():
            path = os.path.join(SCRIPTS_DIR, name)
            code, out, err = run(
                [SHELLCHECK_BIN, "-f", "json", path], timeout=RUN_TIMEOUT
            )
            self.assertEqual(
                code, 1, "%s should exit 1 with findings" % name
            )
            try:
                diags = json.loads(out)
            except json.JSONDecodeError:
                self.fail("%s JSON unparseable:\n%s" % (name, out[:500]))
            self.assertEqual(
                len(diags), 1, "%s should yield exactly one diagnostic" % name
            )
            diag = diags[0]
            for key in SC_REQUIRED_KEYS:
                self.assertIn(key, diag, "%s diag missing %r" % (name, key))
            self.assertEqual(diag["code"], scode, "%s code mismatch" % name)
            self.assertEqual(diag["line"], line, "%s line mismatch" % name)
            self.assertEqual(diag["level"], "warning")

    def test_pandoc_ast_html_latex_goldens(self):
        self.assertToolPresent(PANDOC_BIN)
        for fmt, golden in (
            ("native", NATIVE_GOLDEN),
            ("html", HTML_GOLDEN),
            ("latex", LATEX_GOLDEN),
        ):
            code, out, err = run(
                [PANDOC_BIN, "-f", "markdown", "-t", fmt],
                timeout=RUN_TIMEOUT, stdin_data=RICH_MD,
            )
            self.assertEqual(code, 0, "pandoc -t %s failed:\n%s" % (fmt, err[-1000:]))
            self.assertEqual(out, golden, "pandoc -t %s drift" % fmt)

    def test_pandoc_empty_input_stable(self):
        self.assertToolPresent(PANDOC_BIN)
        code, out, _ = run(
            [PANDOC_BIN, "-f", "markdown", "-t", "html"],
            timeout=RUN_TIMEOUT, stdin_data=b"",
        )
        self.assertEqual(code, 0)
        self.assertEqual(out, "\n")


class TestNegativeRealWorkloads(TriadBase):
    """Negative: corrupt inputs and absent artifacts fail closed."""

    def test_alex_malformed_refused(self):
        self.assertToolPresent(ALEX_BIN)
        bad = os.path.join(self.workdir, "bad-multi.x")
        with open(bad, "w") as handle:
            handle.write(
                "{\nmodule Main (main) where\n}\n"
                "%wrapper \"basic\"\n"
                "tokens :-\n"
                "  \"unterminated [[[[ \n"
                "  $bad-directive-%%% \n"
            )
        code, _, _ = run([ALEX_BIN, bad], timeout=RUN_TIMEOUT,
                         cwd=self.workdir)
        self.assertNotEqual(code, 0, "malformed .x must be refused")

    def test_happy_malformed_refused(self):
        self.assertToolPresent(HAPPY_BIN)
        bad = os.path.join(self.workdir, "bad-prec.y")
        with open(bad, "w") as handle:
            handle.write(
                "{\nmodule Main (main) where\n}\n"
                "%name calc\n"
                "%%\n"
                "Expr : Expr '+' '+' '+' Term {{{{\n"
            )
        code, _, _ = run(
            [HAPPY_BIN, "--ghc", bad], timeout=RUN_TIMEOUT, cwd=self.workdir
        )
        self.assertNotEqual(code, 0, "malformed .y must be refused")

    def test_calc_runtime_parse_error_refused(self):
        self.assertToolPresent(HAPPY_BIN)
        self.assertToolPresent(ORACLE_GHC)
        binary = WorkloadBuildCache.get("calc", ORACLE_GHC, self.workdir)
        for given in (b"2+*3\n", b"(1+2\n", b"1++2\n"):
            code, _, err = run(
                [binary], timeout=RUN_TIMEOUT, stdin_data=given
            )
            self.assertNotEqual(
                code, 0, "calc must refuse %r with nonzero exit" % given
            )
            self.assertIn("parse error", err)

    def test_calc_bad_char_refused(self):
        self.assertToolPresent(HAPPY_BIN)
        self.assertToolPresent(ORACLE_GHC)
        binary = WorkloadBuildCache.get("calc", ORACLE_GHC, self.workdir)
        code, _, err = run(
            [binary], timeout=RUN_TIMEOUT, stdin_data=b"2+@\n"
        )
        self.assertNotEqual(code, 0, "calc must refuse bad char")
        self.assertIn("bad char", err)

    def test_cabal_broken_refused(self):
        self.assertToolPresent(CABAL_BIN)
        pkgdir = os.path.join(self.workdir, "broken")
        os.makedirs(pkgdir, exist_ok=True)
        with open(os.path.join(pkgdir, "broken.cabal"), "w") as handle:
            handle.write("cabal-version: 3.0\nname: broken\n")
        code, out, err = run(
            [CABAL_BIN, "check"], timeout=RUN_TIMEOUT, cwd=pkgdir
        )
        self.assertNotEqual(code, 0, "broken cabal check must fail")
        self.assertIn("version", (out + err).lower())
        code, out, err = run(
            [CABAL_BIN, "sdist",
             "--output-directory=" + os.path.join(self.workdir, "broken-dist")],
            timeout=RUN_TIMEOUT, cwd=pkgdir,
        )
        self.assertNotEqual(code, 0, "broken cabal sdist must fail")

    def test_shellcheck_json_stays_valid_on_dirty(self):
        self.assertToolPresent(SHELLCHECK_BIN)
        dirty = os.path.join(self.workdir, "dirty-real.sh")
        with open(dirty, "w") as handle:
            handle.write("#!/bin/sh\necho $1\ncd /tmp\n")
        code, out, _ = run(
            [SHELLCHECK_BIN, "-f", "json", dirty], timeout=RUN_TIMEOUT
        )
        self.assertNotEqual(code, 0, "dirty script must exit nonzero")
        try:
            diags = json.loads(out)
        except json.JSONDecodeError:
            self.fail("dirty JSON unparseable:\n%s" % out[:500])
        self.assertTrue(diags, "dirty script must yield diagnostics")
        codes = {diag["code"] for diag in diags if "code" in diag}
        self.assertIn(2086, codes, "expected SC2086 in %s" % codes)
        for diag in diags:
            for key in SC_REQUIRED_KEYS:
                self.assertIn(key, diag, "dirty diag missing %r" % key)
        gcc_code, gcc_out, _ = run(
            [SHELLCHECK_BIN, "-f", "gcc", dirty], timeout=RUN_TIMEOUT
        )
        self.assertNotEqual(gcc_code, 0)
        self.assertIn("SC2086", gcc_out)

    def test_pandoc_unknown_format_refused(self):
        self.assertToolPresent(PANDOC_BIN)
        code, _, err = run(
            [PANDOC_BIN, "-f", "bogus-reader-xyz", "-t", "html"],
            timeout=RUN_TIMEOUT, stdin_data=b"# x\n",
        )
        self.assertNotEqual(code, 0, "unknown reader must be refused")
        self.assertIn("Unknown input format", err)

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
