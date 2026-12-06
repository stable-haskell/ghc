#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Differential oracle: in-process NativeHsCpp + NativeUnlit vs system clang/cpp.

Track #4 (zero-io-pkg-cas): the shipped toolchain must preprocess Haskell
``CPP`` without subprocesses or temp files, so this harness checks the
in-process implementation against the real external reference tool
(``clang -E -undef -traditional -x c``, falling back to ``cpp -undef
-traditional``) over real Haskell ``CPP`` modules.

For every ``parity`` case both sides must succeed with byte-for-byte
identical stdout. For every ``neg`` case both sides must refuse (reference
exits nonzero, native exits nonzero): malformed directives and unclosed
``#if`` blocks fail closed, never silently accepted. Reference stderr is
never compared; native stderr is only a diagnostic.

Coverage has two legs:

* the committed ``native-hs/frontend-tools/corpus/manifest.txt`` corpus (basic
  directives, ``MIN_VERSION_*`` function macros, quotes, traditional
  entry spacing, ``#if`` expressions, includes, predefined macros, plus
  the malformed-input refusal battery), copied into a scratch work dir;
* generated ``feat-*`` cases exercising real-module ``CPP`` patterns
  seen across ``native-hs/`` (``LlvmBitcodeWriter`` / ``IncrementalChecker``):
  ``DataKinds`` promotion with primes, ``/* */`` block comments,
  ``#``-suffixed primops vs ``(# #)`` unboxed tuples, ``#ifdef`` /
  ``#elif`` / ``#define`` batteries, one Bird-track ``.lhs`` module
  (unlittered first on both sides, line counts preserved), and two
  fail-closed negatives (malformed directive, unclosed ``#if``).

``.lhs`` pipeline note: neither ``clang`` nor ``NativeHsCpp`` unlitters,
so both sides preprocess the unlittered bytes. The reference side uses
:func:`reference_unlit` (an exact port of ``NativeUnlit``); the native
side unlitters in-process inside the driver. A port disagreement fails
the case exactly like a ``CPP`` divergence would.

The only calibrated input is the toolchain ``<built-in>`` padding run
(``NativeHsCpp`` documents this under "Toolchain built-in padding"): it
is measured from the reference probe output on every run, passed to the
native driver, recorded in the report, and every other byte is compared
exactly.

The native side runs inside one compiled Haskell driver (built once from
``native-hs/frontend-tools/*.hs`` with the pinned system GHC) that calls
``NativeHsCpp.cppPreprocess`` and ``NativeUnlit.unlit`` in-process: the
driver itself is a subprocess boundary, the preprocessing is not.

Usage::

    python3 scripts/run_hs_cpp_oracle.py [--report PATH] [--work-dir DIR]
        [--keep-work] [--tool clang]

Exit 0 iff every case passes. Writes ``docs/reports/hs-cpp-oracle.json``
by default. Only the Python standard library is used.
"""

from __future__ import annotations

import argparse
import json
import os
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
CORPUS_DIR = ROOT / "native-hs/frontend-tools" / "corpus"
HS_SRC_DIR = ROOT / "native-hs/frontend-tools"
MANIFEST_PATH = CORPUS_DIR / "manifest.txt"
DEFAULT_REPORT = ROOT / "docs" / "reports" / "hs-cpp-oracle.json"

REF_TIMEOUT_S = 120
NATIVE_TIMEOUT_S = 120
PROBE_REL = "__probe__.hs"

BEGIN_MARKER = "\\begin{code}"
END_MARKER = "\\end{code}"

# The driver is scaffolding, not product code: it links the real
# NativeHsCpp / NativeUnlit modules and performs the whole
# unlit-then-preprocess pipeline in-process. Any IOException (missing
# file, undecodable bytes) fails closed with exit 2, never a crash
# traceback on stdout (exit 1 on every refusal path).
DRIVER_SRC = """-- SPDX-License-Identifier: Apache-2.0
-- Scratch oracle worker: in-process NativeHsCpp + NativeUnlit.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import NativeHsCpp
  ( CppConfig (..)
  , CppFlag (..)
  , cppPreprocess
  )
import NativeUnlit (UnlitError (..), unlit)
import System.Directory (setCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..))
import System.IO (hPutStrLn, stderr)

data Opts = Opts
  { optRoot :: !FilePath
  , optFile :: !FilePath
  , optDisplay :: !FilePath
  , optLhs :: !Bool
  , optPadding :: !Int
  , optIncDirs :: ![FilePath]
  , optFlags :: ![CppFlag]
  }

emptyOpts :: Opts
emptyOpts = Opts "" "" "" False 4 [] []

parseInt :: String -> Maybe Int
parseInt s = case reads s of
  [(n, "")] -> if n >= 0 then Just n else Nothing
  _ -> Nothing

parseArgs :: [String] -> Maybe Opts
parseArgs = go emptyOpts
  where
    go acc args = case args of
      [] -> if null (optRoot acc) || null (optFile acc)
        then Nothing
        else Just acc
      "--root" : v : rest -> go (acc { optRoot = v }) rest
      "--file" : v : rest -> go (acc { optFile = v }) rest
      "--display" : v : rest -> go (acc { optDisplay = v }) rest
      "--padding" : v : rest -> case parseInt v of
        Just n -> go (acc { optPadding = n }) rest
        Nothing -> Nothing
      "--lhs" : rest -> go (acc { optLhs = True }) rest
      "--inc" : v : rest ->
        go (acc { optIncDirs = optIncDirs acc ++ [v] }) rest
      "--define" : v : rest ->
        go (acc { optFlags = optFlags acc ++ [CppDefine v] }) rest
      "--undef" : v : rest ->
        go (acc { optFlags = optFlags acc ++ [CppUndef v] }) rest
      _ -> Nothing

failClosed :: String -> IO a
failClosed msg = do
  hPutStrLn stderr ("hs-cpp-oracle-driver: " ++ msg)
  exitWith (ExitFailure 1)

main :: IO ()
main = do
  argv <- getArgs
  case parseArgs argv of
    Nothing -> failClosed
      "usage: driver --root DIR --file REL [--display REL] [--lhs] [--padding N] [--inc D]... [--define S]... [--undef N]..."
    Just opts -> do
      let display = if null (optDisplay opts) then optFile opts
            else optDisplay opts
      outcome <- try (runOpts opts display)
        :: IO (Either SomeException (Either String String))
      case outcome of
        Left exc -> failClosed ("io error: " ++ show exc)
        Right (Left msg) -> failClosed msg
        Right (Right out) -> putStr out

runOpts :: Opts -> FilePath -> IO (Either String String)
runOpts opts display = do
  setCurrentDirectory (optRoot opts)
  content <- readFile (optFile opts)
  _ <- evaluate (length content)
  code <- if optLhs opts
    then case unlit content of
      Left err -> return (Left ("unlit refused: " ++ show err))
      Right ok -> return (Right ok)
    else return (Right content)
  case code of
    Left msg -> return (Left msg)
    Right src -> do
      let cfg = CppConfig (optFlags opts) (optIncDirs opts)
            (optPadding opts)
      r <- cppPreprocess cfg display src
      case r of
        Left err -> return (Left ("cpp refused: " ++ show err))
        Right out -> return (Right out)
"""


class UnlitError(Exception):
    """Reference-unlit refusal, mirroring NativeUnlit constructors."""

    def __init__(self, kind: str, line: int) -> None:
        super().__init__(f"{kind} at line {line}")
        self.kind = kind
        self.line = line


def _split_lines(text: str) -> list[str]:
    """NativeUnlit.splitLines: '' -> [], 'a\\n' -> ['a'] (drops one
    trailing newline, so unlines . splitLines == id on terminated
    input)."""
    if text == "":
        return []
    parts = text.split("\n")
    if text.endswith("\n"):
        parts = parts[:-1]
    return parts


def _strip_cr(line: str) -> str:
    if line.endswith("\r"):
        return line[:-1]
    return line


def reference_unlit(text: str) -> str:
    """Exact port of NativeUnlit.unlit (bird-track + code blocks).

    Raises UnlitError on mixed styles, unterminated blocks, stray
    ``\\end{code}`` or nested ``\\begin{code}``. Output preserves the
    input line count so CPP diagnostics keep their line numbers.
    """
    raw = [_strip_cr(l) for l in _split_lines(text)]
    has_begin = any(l == BEGIN_MARKER for l in raw)
    has_bird = any(l.startswith(">") for l in raw)
    if has_begin and has_bird:
        for n, line in enumerate(raw, start=1):
            if line.startswith(">"):
                raise UnlitError("MixedBlocks", n)
        raise UnlitError("MixedBlocks", len(raw))
    if has_begin:
        return _latex_lines(raw)
    if has_bird:
        out: list[str] = []
        for line in raw:
            if line.startswith("> "):
                out.append(line[2:])
            elif line.startswith(">"):
                out.append(line[1:])
            else:
                out.append("")
        return "\n".join(out) + "\n" if out else ""
    return "\n" * len(raw)


def _latex_lines(raw: list[str]) -> str:
    out: list[str] = []
    inside = False
    begin_line = 0
    for n, line in enumerate(raw, start=1):
        if line == BEGIN_MARKER:
            if inside:
                raise UnlitError("NestedBegin", n)
            inside = True
            begin_line = n
            out.append("")
        elif line == END_MARKER:
            if not inside:
                raise UnlitError("StrayEnd", n)
            inside = False
            out.append("")
        elif inside:
            out.append(line)
        else:
            out.append("")
    if inside:
        raise UnlitError("UnterminatedBegin", begin_line)
    return "\n".join(out) + "\n" if out else ""


@dataclass
class CorpusCase:
    """One differential case: parity (byte-identical) or neg (both refuse)."""

    case_id: str
    kind: str  # "parity" | "neg"
    rel: str  # path of the source file inside the work root
    args: list[str] = field(default_factory=list)  # clang-spelling extra args
    lhs: bool = False
    display: str = ""  # linemarker name; defaults to rel

    def effective_display(self) -> str:
        return self.display or self.rel


def parse_manifest(text: str) -> list[CorpusCase]:
    """Parse corpus/manifest.txt (skips blanks and '#' comments)."""
    cases: list[CorpusCase] = []
    for line in text.splitlines():
        words = line.split()
        if not words or words[0].startswith("#"):
            continue
        if words[0] not in ("parity", "neg"):
            continue
        rel = words[1] if len(words) > 1 else ""
        rest = words[2:]
        if rest and rest[0] == "--":
            rest = rest[1:]
        if not rel:
            continue
        cases.append(CorpusCase(case_id=rel, kind=words[0], rel=rel, args=rest))
    return cases


# -D spelling shared by the MIN_VERSION-style feature case and the
# committed minver.hs corpus case.
MINVER_DEF = "MIN_VERSION_base(maj,min,pl)=((maj)*1000000+(min)*1000+(pl))"

FEAT_DATAKINDS = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
-- Feature case: DataKinds promotion, primes sieve, MIN_VERSION-style -D
-- function macros and an ifdef/elif/else battery (patterns seen in
-- native-hs IncrementalChecker / LlvmBitcodeWriter).
module FeatDataKinds where
#if MIN_VERSION_base(4,18,0)
newEnough = True
#elif defined(darwin_HOST_OS)
appleLegacy = True
#else
oldFallback = True
#endif
#ifdef darwin_HOST_OS
hostTag = "darwin"
#else
hostTag = "other"
#endif
data Nat = Z | S Nat
data Vec (n :: Nat) a = MkVec [a]
primes :: [Int]
primes = sieve [2 ..]
  where
    sieve (p : xs) = p : sieve [x | x <- xs, x `rem` p /= 0]
    sieve [] = []
two = S (S Z)
"""

FEAT_BLOCKCOMMENT = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
-- Feature case: C block comments, hash-suffixed primops and (# #)
-- unboxed tuples. Comments never trigger expansion and never survive.
module FeatBlockComment where
#define ADD(a,b) ((a)+(b))
#define FOO 42
#define ID(x) [x]
/* a block comment naming FOO and ADD must not expand here */
x1 = ADD(1, 2) /* trailing comment with FOO inside */
y1 = ID (1)
/* ID above has a space before ( so it stays verbatim */
w1 = ID/*c*/(1)
/* comment between name and paren defeats the call above */
s1 = "/* not a comment */ FOO stays"
c1 = '#'
tup = (# 1, 2 #)
prim x# = x#
lit = 3#
"""

FEAT_BIRDTRACK = """-- SPDX-License-Identifier: Apache-2.0
> {-# LANGUAGE CPP #-}
> module FeatBirdTrack where
Literate commentary naming FOO and /* blocks */ vanishes below.
> #define FOO 42
> foo = FOO
More commentary with #if-looking text that is not code.
> #ifdef FOO
> hasFoo = 1
> #else
> noFoo = 0
> #endif
"""

FEAT_NEG_MALFORMED = """{-# LANGUAGE CPP #-}
#define
x = 1
"""

FEAT_NEG_UNCLOSED = """{-# LANGUAGE CPP #-}
#define FOO 1
#ifdef FOO
x = 1
"""


def feature_cases() -> list[tuple[CorpusCase, str]]:
    """Generated real-pattern cases: (case, source bytes)."""
    return [
        (
            CorpusCase(
                case_id="feat-datakinds",
                kind="parity",
                rel="feat_datakinds.hs",
                args=["-D", MINVER_DEF, "-D", "darwin_HOST_OS=1"],
            ),
            FEAT_DATAKINDS,
        ),
        (
            CorpusCase(
                case_id="feat-blockcomment",
                kind="parity",
                rel="feat_blockcomment.hs",
            ),
            FEAT_BLOCKCOMMENT,
        ),
        (
            CorpusCase(
                case_id="feat-birdtrack",
                kind="parity",
                rel="feat_birdtrack.lhs",
                lhs=True,
                display="feat_birdtrack.unlit.hs",
            ),
            FEAT_BIRDTRACK,
        ),
        (
            CorpusCase(
                case_id="feat-neg-malformed-directive",
                kind="neg",
                rel="feat_neg_malformed_directive.hs",
            ),
            FEAT_NEG_MALFORMED,
        ),
        (
            CorpusCase(
                case_id="feat-neg-unclosed-if",
                kind="neg",
                rel="feat_neg_unclosed_if.hs",
            ),
            FEAT_NEG_UNCLOSED,
        ),
    ]


#: A real committed CPP-using module (no includes, branch selected by
#: the undefined-probe rule both sides share). Bytes are copied
#: verbatim into the work root; the oracle compares full outputs.
REAL_MODULES = ("native-hs/llvm/LlvmBitcodeWriter.hs",)


def pick_tool(override: str | None = None) -> tuple[str, bool]:
    """Return (binary, is_clang_style). Raises RuntimeError when missing."""
    if override:
        return override, True
    for binary in ("clang", "cpp"):
        try:
            proc = subprocess.run(
                [binary, "--version"],
                capture_output=True,
                timeout=30,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0:
            return binary, binary == "clang"
    raise RuntimeError("hs-cpp oracle: neither clang nor cpp is available")


def reference_argv(
    is_clang: bool, binary: str, rel: str, args: list[str]
) -> list[str]:
    if is_clang:
        return [binary, "-E", "-undef", "-traditional", "-x", "c", rel] + args
    return [binary, "-undef", "-traditional", rel] + args


def measure_padding(output: str) -> int | None:
    """Count blank lines between <built-in> and <command line> markers."""
    # Note [B3 single-pass padding scan]: the inner loop re-sliced
    # ``lines[i + 1:]`` per ``<built-in>`` hit (O(N^2) rescans on large
    # preprocessed outputs). One forward pass tracks the same
    # first-marker state machine with identical results.
    blanks: int | None = None
    for line in output.split("\n"):
        if blanks is None:
            if line == '# 1 "<built-in>" 3':
                blanks = 0
        elif line == '# 1 "<command line>" 1':
            return blanks
        elif line == "":
            blanks += 1
        else:
            return blanks
    return None


def tool_version(binary: str) -> str:
    try:
        proc = subprocess.run(
            [binary, "--version"], capture_output=True, timeout=30, text=True
        )
        first = proc.stdout.splitlines()
        return first[0].strip() if first else binary
    except (OSError, subprocess.SubprocessError):
        return binary


def split_native_args(args: list[str]) -> tuple[list[str], list[str], list[str]]:
    """Map clang-spelling args to driver flags: (incs, defines, undefs)."""
    incs: list[str] = []
    defines: list[str] = []
    undefs: list[str] = []
    i = 0
    while i < len(args):
        tok = args[i]
        if tok == "-I" and i + 1 < len(args):
            incs.append(args[i + 1])
            i += 2
        elif tok == "-D" and i + 1 < len(args):
            defines.append(args[i + 1])
            i += 2
        elif tok == "-U" and i + 1 < len(args):
            undefs.append(args[i + 1])
            i += 2
        elif tok.startswith("-D"):
            defines.append(tok[2:])
            i += 1
        elif tok.startswith("-U"):
            undefs.append(tok[2:])
            i += 1
        elif tok.startswith("-I"):
            incs.append(tok[2:])
            i += 1
        else:
            i += 1
    return incs, defines, undefs


def ensure_driver(work: Path) -> Path:
    """Build the in-process driver once (rebuilds on source change)."""
    gen = work / ".gen"
    gen.mkdir(parents=True, exist_ok=True)
    src = gen / "HsCppOracleDriver.hs"
    src.write_text(DRIVER_SRC, encoding="utf-8")
    binary = work / "hs-cpp-oracle-driver"
    sources = [
        src,
        HS_SRC_DIR / "NativeHsCpp.hs",
        HS_SRC_DIR / "NativeUnlit.hs",
    ]
    if binary.is_file() and all(
        binary.stat().st_mtime >= s.stat().st_mtime for s in sources
    ):
        return binary
    ghc = shutil.which("ghc")
    if ghc is None:
        raise RuntimeError("hs-cpp oracle: ghc not on PATH")
    proc = subprocess.run(
        [
            ghc,
            "-O1",
            "--make",
            str(src),
            "-i" + str(HS_SRC_DIR),
            "-o",
            str(binary),
        ],
        capture_output=True,
        text=True,
        timeout=600,
    )
    if proc.returncode != 0:
        raise RuntimeError(
            "hs-cpp oracle: driver build failed:\n" + proc.stderr[-4000:]
        )
    return binary


def run_reference(
    binary: str, is_clang: bool, root: Path, rel: str, args: list[str]
) -> tuple[int, bytes]:
    """Run the external reference tool; (exit, stdout bytes)."""
    try:
        proc = subprocess.run(
            reference_argv(is_clang, binary, rel, args),
            cwd=str(root),
            capture_output=True,
            timeout=REF_TIMEOUT_S,
        )
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError(f"reference tool timed out on {rel}") from exc
    return proc.returncode, proc.stdout


def run_native(
    driver: Path, root: Path, case: CorpusCase, padding: int
) -> tuple[int, bytes, str]:
    """Run the in-process driver; (exit, stdout bytes, stderr text)."""
    incs, defines, undefs = split_native_args(case.args)
    argv = [
        str(driver),
        "--root",
        str(root),
        "--file",
        case.rel,
        "--display",
        case.effective_display(),
        "--padding",
        str(padding),
    ]
    if case.lhs:
        argv.append("--lhs")
    for inc in incs:
        argv += ["--inc", inc]
    for define in defines:
        argv += ["--define", define]
    for undef in undefs:
        argv += ["--undef", undef]
    try:
        proc = subprocess.run(
            argv, capture_output=True, timeout=NATIVE_TIMEOUT_S
        )
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError(f"native driver timed out on {case.rel}") from exc
    return proc.returncode, proc.stdout, proc.stderr.decode("utf-8", "replace")


def first_diff_line(expected: bytes, actual: bytes) -> str:
    exp_lines = expected.split(b"\n")
    act_lines = actual.split(b"\n")
    for n, (exp, act) in enumerate(zip(exp_lines, act_lines), start=1):
        if exp != act:
            return (
                f"first diff at line {n}: ref={exp[:160]!r} "
                f"native={act[:160]!r}"
            )
    if len(exp_lines) != len(act_lines):
        return (
            f"line count differs: ref={len(exp_lines)} "
            f"native={len(act_lines)}"
        )
    return "outputs differ only in trailing newline handling"


def run_case(
    binary: str,
    is_clang: bool,
    driver: Path,
    root: Path,
    case: CorpusCase,
    padding: int,
) -> dict:
    """Run one case; returns a JSON-serializable record (never raises)."""
    record: dict = {
        "id": case.case_id,
        "kind": case.kind,
        "source": case.rel,
        "args": list(case.args),
        "status": "fail",
        "detail": "",
    }
    try:
        ref_rel = case.rel
        if case.lhs:
            try:
                unlitted = reference_unlit(
                    (root / case.rel).read_text(encoding="utf-8")
                )
            except UnlitError as exc:
                record["detail"] = f"reference unlit refused: {exc}"
                return record
            except (OSError, UnicodeDecodeError) as exc:
                record["detail"] = f"reference unlit io error: {exc}"
                return record
            ref_rel = case.effective_display()
            (root / ref_rel).write_text(unlitted, encoding="utf-8")
        ref_exit, ref_out = run_reference(binary, is_clang, root, ref_rel, case.args)
        if case.kind == "neg":
            if ref_exit == 0:
                record["detail"] = "reference accepted malformed input"
                return record
            nat_exit, _, nat_err = run_native(driver, root, case, padding)
            if nat_exit == 0:
                record["detail"] = "native accepted malformed input"
                return record
            record["status"] = "pass"
            record["detail"] = (
                f"both refused (ref exit {ref_exit}, "
                f"native exit {nat_exit}): {nat_err.strip()[-160:]}"
            )
            return record
        if ref_exit != 0:
            record["detail"] = f"reference refused valid input (exit {ref_exit})"
            return record
        nat_exit, nat_out, nat_err = run_native(driver, root, case, padding)
        if nat_exit != 0:
            record["detail"] = (
                f"native refused valid input: {nat_err.strip()[-300:]}"
            )
            return record
        if nat_out != ref_out:
            record["detail"] = (
                f"byte mismatch ({len(ref_out)} vs {len(nat_out)} bytes): "
                + first_diff_line(ref_out, nat_out)
            )
            return record
        record["status"] = "pass"
        record["detail"] = f"byte-identical ({len(ref_out)} bytes)"
        return record
    except RuntimeError as exc:
        record["detail"] = str(exc)
        return record


def copy_tree(src: Path, dst: Path) -> None:
    for entry in sorted(src.iterdir()):
        target = dst / entry.name
        if entry.is_dir():
            target.mkdir(parents=True, exist_ok=True)
            copy_tree(entry, target)
        else:
            target.write_bytes(entry.read_bytes())


def prepare_workdir(work: Path) -> list[CorpusCase]:
    """Copy the corpus, stage feature + real-module cases; return all cases."""
    if work.exists():
        shutil.rmtree(work)
    work.mkdir(parents=True, exist_ok=True)
    copy_tree(CORPUS_DIR, work)
    cases = parse_manifest(MANIFEST_PATH.read_text(encoding="utf-8"))
    for case, source in feature_cases():
        (work / case.rel).write_text(source, encoding="utf-8")
        cases.append(case)
    for mod in REAL_MODULES:
        src = ROOT / mod
        rel = "real_" + Path(mod).name
        (work / rel).write_bytes(src.read_bytes())
        cases.append(CorpusCase(case_id="real-" + Path(mod).stem.lower(),
                               kind="parity", rel=rel))
    return cases


def run_all(
    work: Path, tool_override: str | None = None
) -> tuple[list[dict], dict, str, str, int]:
    """Run the full oracle; returns (records, summary, tool, version, pad)."""
    binary, is_clang = pick_tool(tool_override)
    cases = prepare_workdir(work)
    (work / PROBE_REL).write_text("x = 1\n", encoding="utf-8")
    probe_exit, probe_out = run_reference(binary, is_clang, work, PROBE_REL, [])
    if probe_exit != 0:
        raise RuntimeError("reference probe refused valid input")
    padding = measure_padding(probe_out.decode("utf-8", "replace"))
    if padding is None or not 0 <= padding <= 64:
        raise RuntimeError("could not measure toolchain padding run")
    driver = ensure_driver(work)
    records = [run_case(binary, is_clang, driver, work, c, padding) for c in cases]
    passed = sum(1 for r in records if r["status"] == "pass")
    summary = {"total": len(records), "passed": passed,
               "failed": len(records) - passed}
    return records, summary, binary, tool_version(binary), padding


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Differential oracle: NativeHsCpp+NativeUnlit vs clang/cpp."
    )
    parser.add_argument("--report", type=Path, default=DEFAULT_REPORT)
    parser.add_argument("--work-dir", type=Path, default=None)
    parser.add_argument("--keep-work", action="store_true")
    parser.add_argument("--tool", default=None)
    args = parser.parse_args(argv)
    work = args.work_dir
    temp_work = work is None
    if temp_work:
        work = Path(tempfile.mkdtemp(prefix="hs-cpp-oracle-"))
    try:
        try:
            records, summary, binary, version, padding = run_all(
                work, args.tool
            )
        except RuntimeError as exc:
            print(f"hs-cpp-oracle: environment error: {exc}", file=sys.stderr)
            return 2
        payload = {
            "generated_by": "scripts/run_hs_cpp_oracle.py",
            "tool": binary,
            "tool_version": version,
            "padding": padding,
            "cases": records,
            "summary": summary,
        }
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps(payload, indent=2) + "\n",
                               encoding="utf-8")
        for record in records:
            mark = "PASS" if record["status"] == "pass" else "FAIL"
            print(f"{mark} {record['kind']} {record['id']}: {record['detail']}")
        print(f"hs-cpp-oracle: {summary['passed']}/{summary['total']} passed "
              f"(tool={binary} padding={padding})")
        return 0 if summary["failed"] == 0 else 1
    finally:
        if temp_work and not args.keep_work:
            shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())

