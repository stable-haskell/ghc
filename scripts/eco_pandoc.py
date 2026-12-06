#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WT-4 ecosystem target 2: pandoc document & markup pipeline on JVM-GHC.

Deterministic builder + vertical-slice runner: compiles real modules from
the pandoc dependency graph (``xhtml``, ``haddock-library``, ``parsec``,
``pretty``) through ``ghc-jvm-frontend`` -> ``.jstg.json`` -> JVM
``.class``/``.jar``, executes markup-to-HTML / AST-transformation slices on
Temurin 25, and verifies stdout byte-for-byte against native GHC 9.14.

Usage:
  python3 scripts/eco_pandoc.py [--work-dir DIR] [--steps discover,compile,admit,slices,audit,report] [--write-report] [--keep]

Steps (default: all): discover, extract, compile, validate, admit, slices,
audit, report. ``--write-report`` writes ``docs/reports/ECO-PANDOC.md``
(deterministic: tool versions + SHAs only, no timestamps). Without it the
report is printed to stdout.

Offline: every input lives in /nix/store or the pinned sibling .build tree.
One heavy job at a time: frontend/compiler/JVM steps run sequentially with
bounded timeouts; children run argv-style with process-group cleanup.

Exit status: 0 success; 1 build/run/admission mismatch failure; 2 usage or
missing-input environment failure; 143 on SIGTERM (130 on SIGINT) after
ending every tracked nested child session.
"""
from __future__ import annotations

import argparse
import contextlib
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import time
from collections.abc import Callable, Iterator
from pathlib import Path

TOOL = "eco_pandoc.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

# Note [B3 Python Tooling Perf]
# Single-pass O(N) planning and reporting: unit specs are indexed by
# id once (dict hit instead of a per-slice linear scan), the version
# probe is a module-level precompiled pattern, emitted-document counts
# avoid materialising a throwaway list, and the admission-rate table
# tallies admitted/refused in one pass over each unit's documents.
# Report bytes, JSON records, and refusal behavior are unchanged.
# See Note [B3 Python Tooling Perf].
_TOOL_VERSION_RE = re.compile(r"[0-9]+(\.[0-9]+)+")
_JSTG_SUFFIX_LEN = len(".jstg.json")

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

# ---------------------------------------------------------------------------
# Pinned inputs (offline, zero network).
# ---------------------------------------------------------------------------

#: Sibling checkout carrying the built toolchain + closure (override with
#: ECO_SIBLING_BUILD for a different layout; falls back to this worktree).
SIBLING_BUILD = Path(os.environ.get(
    "ECO_SIBLING_BUILD", "/Users/angerman/Projects/zw3rk/jvm-ghc/.build"))

ORACLE_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
GHC_SOURCE = Path(
    "/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source")
FRONTEND_CANDIDATES = (
    SIBLING_BUILD / "frontend" / "bin" / "ghc-jvm-frontend",
    ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend",
    Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend"),
)
JAVA_CANDIDATES = (
    Path("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"),
    Path("/nix/store/p0fy6lv6h3f4sbax86m68fpzw34hf-temurin-bin-25.0.3/bin/java"),
)
LIBICONV_CANDIDATES = (
    Path("/nix/store/0rsh55ighfv3fxidf3xz8vl3abiika0i-libiconv-99/lib"),
)
PARSEC_TARBALL = Path(
    "/nix/store/lj2ipxdgx7d3fmdazfz72p1pvp754fz6-parsec-3.1.18.0.tar.gz")
PARSEC_SHA256 = "402f9f133a71462678f9c257934f504f55e441d70c54a73ee70582182450d0af"
PRETTY_TARBALL = Path(
    "/nix/store/b7hw3z68xm9cjkpgvh3y2815hq4c5yrc-pretty-1.1.3.6.tar.gz")
PRETTY_SHA256 = "eb12cc23cbaf7d3f3e2a5e804e2e0ddb2a2d98d3ad456617d1b87fd3951d66e8"

PANDOC_LIB = Path("/nix/store/j2ncaf57b2zhcp30k8vzff8l7kl2nxyl-pandoc-3.7.0.2")
PANDOC_CLI = Path("/nix/store/n47l17gzfi4x296szzsrfs1vz0x3v8px-pandoc-cli-3.6")
PANDOC_TYPES_LIB = Path(
    "/nix/store/s4sihkc8nk5vslg6bypsapafgfzfm7sj-pandoc-types-1.23.1")
COMMONMARK_PANDOC_LIB = Path(
    "/nix/store/r9v8jz1khcfvb2xhqfsmr2k40nn74vj3-commonmark-pandoc-0.2.3")

#: Frontend wall-clock bounds (seconds); compiler is the single heavy job.
FRONTEND_TIMEOUT = 600
VALIDATOR_TIMEOUT = 300
COMPILER_TIMEOUT = 900
NATIVE_TIMEOUT = 300
LINK_TIMEOUT = 120
RUN_TIMEOUT = 180

#: Unit compile specs. ``kind`` is "intree" (pinned GHC source) or "tarball".
UNIT_SPECS: list[dict] = [
    {
        "unit": "xhtml-3000.2.2.1",
        "kind": "intree",
        "srcdir": "libraries/xhtml",
        "targets": ["Text/XHtml.hs"],
        "flags": ["-XHaskell2010"],
        "includes": ["libraries/xhtml/include"],
        "expected": 13,
    },
    {
        "unit": "haddock-library-1.11.0",
        "kind": "intree",
        "srcdir": "utils/haddock/haddock-library/src",
        "targets": [
            "Documentation/Haddock/Types.hs",
            "Documentation/Haddock/Markup.hs",
            "Documentation/Haddock/Parser.hs",
            "Documentation/Haddock/Doc.hs",
            "Documentation/Haddock/Parser/Util.hs",
            "Documentation/Haddock/Parser/Monad.hs",
            "Documentation/Haddock/Parser/Identifier.hs",
        ],
        "flags": ["-XHaskell2010"],
        "includes": [],
        "expected": 7,
    },
    {
        "unit": "parsec-3.1.18.0",
        "kind": "tarball",
        "tarball": "parsec",
        "srcdir": "parsec-3.1.18.0/src",
        "targets": [
            "Text/Parsec.hs",
            "Text/Parsec/ByteString.hs",
            "Text/Parsec/ByteString/Lazy.hs",
            "Text/Parsec/Char.hs",
            "Text/Parsec/Combinator.hs",
            "Text/Parsec/Error.hs",
            "Text/Parsec/Expr.hs",
            "Text/Parsec/Language.hs",
            "Text/Parsec/Perm.hs",
            "Text/Parsec/Pos.hs",
            "Text/Parsec/Prim.hs",
            "Text/Parsec/String.hs",
            "Text/Parsec/Text.hs",
            "Text/Parsec/Text/Lazy.hs",
            "Text/Parsec/Token.hs",
            "Text/ParserCombinators/Parsec.hs",
            "Text/ParserCombinators/Parsec/Char.hs",
            "Text/ParserCombinators/Parsec/Combinator.hs",
            "Text/ParserCombinators/Parsec/Error.hs",
            "Text/ParserCombinators/Parsec/Expr.hs",
            "Text/ParserCombinators/Parsec/Language.hs",
            "Text/ParserCombinators/Parsec/Perm.hs",
            "Text/ParserCombinators/Parsec/Pos.hs",
            "Text/ParserCombinators/Parsec/Prim.hs",
            "Text/ParserCombinators/Parsec/Token.hs",
        ],
        "flags": ["-XHaskell2010"],
        "includes": [],
        "expected": 25,
    },
    {
        "unit": "pretty-1.1.3.6",
        "kind": "tarball",
        "tarball": "pretty",
        "srcdir": "pretty-1.1.3.6/src",
        "targets": [
            "Text/PrettyPrint.hs",
            "Text/PrettyPrint/HughesPJ.hs",
            "Text/PrettyPrint/HughesPJClass.hs",
            "Text/PrettyPrint/Annotated.hs",
            "Text/PrettyPrint/Annotated/HughesPJ.hs",
            "Text/PrettyPrint/Annotated/HughesPJClass.hs",
        ],
        "flags": ["-XHaskell2010", "-XCPP", "-XBangPatterns", "-XDeriveGeneric"],
        "includes": [],
        "expected": 6,
    },
]

# Indexed once by unit id: per-slice lookup is a dict hit instead of
# a linear scan over UNIT_SPECS (order and StopIteration-on-miss
# behavior are preserved by the .get() + next() fallback at use sites).
_UNIT_SPEC_BY_ID: dict[str, dict] = {s["unit"]: s for s in UNIT_SPECS}

# ---------------------------------------------------------------------------
# Vertical-slice programs (module name == file stem; entry ``Module.main``).
# ---------------------------------------------------------------------------

SLICE_XHTML = '''module SliceXhtml where

import Text.XHtml

page :: Html
page =
  header << thetitle << "Eco slice"
  +++ body << ( h1 << "Document title"
              +++ p << ("A paragraph with " +++ anchor ! [href "https://example.com"] << "a link" +++ " and emphasis.")
              +++ ulist << [li << "item one", li << ("item " +++ thecode << "two"), li << "item three"]
              +++ pre << thecode << "main = putStrLn \\"hello\\""
              +++ table << tr << (th << "name" +++ td << "value")
              )

main :: IO ()
main = putStrLn (renderHtmlFragment page)
'''

SLICE_HADDOCK_DOC = '''module SliceHaddockDoc where

import Data.Char (toUpper)
import Documentation.Haddock.Doc (docAppend, docConcat, docParagraph)
import Documentation.Haddock.Markup (markup, plainMarkup)
import Documentation.Haddock.Types

doc :: DocH String String
doc = docConcat
  [ DocHeader (Header 1 (DocString "Document title"))
  , docParagraph (DocString "A paragraph with "
      `docAppend` DocEmphasis (DocString "emphasis")
      `docAppend` DocString " and "
      `docAppend` DocBold (DocString "strength")
      `docAppend` DocString ".")
  , DocUnorderedList
      [ DocString "item one"
      , DocAppend (DocString "item ") (DocMonospaced (DocString "two"))
      , DocString "item three"
      ]
  , DocOrderedList
      [ (1, DocString "first")
      , (2, DocEmphasis (DocString "second") `docAppend` DocString " here")
      ]
  , DocDefList [(DocString "term", DocString "definition")]
  , DocCodeBlock (DocString "main = putStrLn \\"hello\\"")
  , DocTable (Table
      [TableRow [TableCell 1 1 (DocString "name"), TableCell 1 1 (DocString "value")]]
      [TableRow [TableCell 1 1 (DocString "a"), TableCell 1 1 (DocString "b")]])
  , docParagraph (DocHyperlink (Hyperlink "https://example.com" (Just (DocString "a link"))))
  , docParagraph (DocIdentifier "map")
  , DocWarning (DocString "an old-style warning")
  , DocMathInline "E = mc^2"
  , DocAName "anchor-one"
  , DocExamples [Example "1 + 1" ["2"]]
  ]

countNodes :: DocH mod id -> Int
countNodes DocEmpty = 1
countNodes (DocAppend a b) = 1 + countNodes a + countNodes b
countNodes (DocString _) = 1
countNodes (DocParagraph d) = 1 + countNodes d
countNodes (DocIdentifier _) = 1
countNodes (DocIdentifierUnchecked _) = 1
countNodes (DocModule (ModLink _ lbl)) = 1 + maybe 0 countNodes lbl
countNodes (DocWarning d) = 1 + countNodes d
countNodes (DocEmphasis d) = 1 + countNodes d
countNodes (DocMonospaced d) = 1 + countNodes d
countNodes (DocBold d) = 1 + countNodes d
countNodes (DocUnorderedList ds) = 1 + sum (map countNodes ds)
countNodes (DocOrderedList ds) = 1 + sum (map (countNodes . snd) ds)
countNodes (DocDefList ds) = 1 + sum (map (\\(a, b) -> countNodes a + countNodes b) ds)
countNodes (DocCodeBlock d) = 1 + countNodes d
countNodes (DocHyperlink (Hyperlink _ lbl)) = 1 + maybe 0 countNodes lbl
countNodes (DocPic _) = 1
countNodes (DocMathInline _) = 1
countNodes (DocMathDisplay _) = 1
countNodes (DocAName _) = 1
countNodes (DocProperty _) = 1
countNodes (DocExamples _) = 1
countNodes (DocHeader (Header _ t)) = 1 + countNodes t
countNodes (DocTable (Table h b)) = 1 + sum (map rowCells (h ++ b))
  where
    rowCells (TableRow cs) = sum (map (countNodes . tableCellContents) cs)

upperStrings :: DocH String String -> DocH String String
upperStrings DocEmpty = DocEmpty
upperStrings (DocAppend a b) = DocAppend (upperStrings a) (upperStrings b)
upperStrings (DocString s) = DocString (map toUpper s)
upperStrings (DocParagraph d) = DocParagraph (upperStrings d)
upperStrings (DocIdentifier s) = DocIdentifier (map toUpper s)
upperStrings (DocIdentifierUnchecked s) = DocIdentifierUnchecked (map toUpper s)
upperStrings d@(DocModule _) = d
upperStrings (DocWarning d) = DocWarning (upperStrings d)
upperStrings (DocEmphasis d) = DocEmphasis (upperStrings d)
upperStrings (DocMonospaced d) = DocMonospaced (upperStrings d)
upperStrings (DocBold d) = DocBold (upperStrings d)
upperStrings (DocUnorderedList ds) = DocUnorderedList (map upperStrings ds)
upperStrings (DocOrderedList ds) = DocOrderedList (map (\\(i, d) -> (i, upperStrings d)) ds)
upperStrings (DocDefList ds) = DocDefList (map (\\(a, b) -> (upperStrings a, upperStrings b)) ds)
upperStrings (DocCodeBlock d) = DocCodeBlock (upperStrings d)
upperStrings (DocHyperlink (Hyperlink u lbl)) = DocHyperlink (Hyperlink u (fmap upperStrings lbl))
upperStrings d@(DocPic _) = d
upperStrings (DocMathInline s) = DocMathInline (map toUpper s)
upperStrings d@(DocMathDisplay _) = d
upperStrings d@(DocAName _) = d
upperStrings d@(DocProperty _) = d
upperStrings d@(DocExamples _) = d
upperStrings (DocHeader (Header l t)) = DocHeader (Header l (upperStrings t))
upperStrings (DocTable (Table h b)) = DocTable (Table (map upperRow h) (map upperRow b))
  where
    upperRow (TableRow cs) = TableRow (map upperCell cs)
    upperCell (TableCell c r x) = TableCell c r (upperStrings x)

main :: IO ()
main = do
  print doc
  putStrLn "----- plain -----"
  putStrLn (markup (plainMarkup id id) doc)
  putStrLn "----- stats -----"
  print (countNodes doc)
  putStrLn "----- upper -----"
  print (upperStrings doc)
'''

SLICE_PARSEC_DOC = '''module SliceParsecDoc where

import Text.Parsec
import Text.Parsec.String (Parser)

data Inline = Str String | Emph String | Code String | Link String String deriving (Show, Eq)
data Block = Para [Inline] | Header Int String | List [String] | CodeBlock String deriving (Show, Eq)

inline :: Parser Inline
inline = try emph <|> try code <|> try link <|> str
  where
    emph = Emph <$> between (char '/') (char '/') (many1 (noneOf "/\\n"))
    code = Code <$> between (char '`') (char '`') (many1 (noneOf "`\\n"))
    link = do _ <- char '['; t <- many1 (noneOf "]"); _ <- string "]("; u <- many1 (noneOf ")"); _ <- char ')'; return (Link t u)
    str = Str <$> many1 (noneOf "/`[\\n")

block :: Parser Block
block = try header <|> try codeblock <|> try list <|> para
  where
    header = do _ <- char '#'; n <- length <$> many (char '#'); _ <- char ' '; t <- many1 (noneOf "\\n"); _ <- newline; return (Header (n+1) t)
    codeblock = do _ <- string "@ "; t <- many1 (noneOf "@\\n"); _ <- char '@'; return (CodeBlock t)
    list = List <$> many1 (string "* " *> many1 (noneOf "\\n") <* newline)
    para = Para <$> many1 inline <* optional newline

blank :: Parser ()
blank = skipMany (try (skipMany (oneOf " \\t") *> newline))

doc :: Parser [Block]
doc = blank *> many1 (block <* blank) <* eof

renderInline :: Inline -> String
renderInline (Str s) = s
renderInline (Emph s) = "<em>" ++ s ++ "</em>"
renderInline (Code s) = "<code>" ++ s ++ "</code>"
renderInline (Link t u) = "<a href=\\"" ++ u ++ "\\">" ++ t ++ "</a>"

renderBlock :: Block -> String
renderBlock (Para xs) = "<p>" ++ concatMap renderInline xs ++ "</p>"
renderBlock (Header n t) = "<h" ++ show n ++ ">" ++ t ++ "</h" ++ show n ++ ">"
renderBlock (List xs) = "<ul>" ++ concatMap (\\x -> "<li>" ++ x ++ "</li>") xs ++ "</ul>"
renderBlock (CodeBlock s) = "<pre>" ++ s ++ "</pre>"

sample :: String
sample = "# Title\\n\\nHello /world/ and `code` plus [link](https://example.com).\\n\\n* one\\n* two\\n\\n@ x = 1 @\\n"

main :: IO ()
main = case parse doc "sample" sample of
  Left err -> putStrLn ("parse error: " ++ show err)
  Right blocks -> do
    print blocks
    putStrLn "----- html -----"
    mapM_ (putStrLn . renderBlock) blocks
'''

#: Admission-only probe: real Haddock parser entry points. Expected to link-
#: refuse on ``_hs_text_measure_off`` (Data.Text.take/span family); the driver
#: records the exact refused bindings as the known parser-runtime blocker.
SLICE_HADDOCK_PARSE = '''module SliceHaddockParse where

import Documentation.Haddock.Parser (parseString, toRegular)
import Documentation.Haddock.Markup (markup, plainMarkup)
import Documentation.Haddock.Types (DocH(..))

sample :: String
sample = "Hello /emphasis/ __strong__ `code`.\\n\\n* item one\\n* item two\\n"

ast :: DocH String String
ast = toRegular (parseString sample)

main :: IO ()
main = do
  print ast
  putStrLn (markup (plainMarkup id id) ast)
'''

#: Runnable slices: (name, module, entry, source, expect_runnable).
SLICES: list[tuple[str, str, str, str, bool]] = [
    ("xhtml", "SliceXhtml", "SliceXhtml.main", SLICE_XHTML, True),
    ("haddock-doc", "SliceHaddockDoc", "SliceHaddockDoc.main", SLICE_HADDOCK_DOC, True),
    ("parsec-doc", "SliceParsecDoc", "SliceParsecDoc.main", SLICE_PARSEC_DOC, True),
    ("haddock-parse", "SliceHaddockParse", "SliceHaddockParse.main", SLICE_HADDOCK_PARSE, False),
]


class EnvError(Exception):
    """Missing pinned input (exit 2)."""


class StepError(RuntimeError):
    """A pipeline step failed (exit 1).

    Subclasses ``RuntimeError`` so run/slice health checks ("status == 0
    and ended is None") can be asserted with ``RuntimeError`` guards.
    """


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def first_existing(candidates: tuple[Path, ...]) -> Path | None:
    for cand in candidates:
        if cand.is_file():
            return cand
    return None


def child_env() -> dict[str, str]:
    """Credential-stripped child environment (no network use anywhere).

    Uses the shared ``agent_env.sanitize_env`` allowlist so credential
    names (``OPENAI_*``, ``ANTHROPIC_*``, ``SSH_AUTH_SOCK``,
    ``NIX_CONFIG``, ``*_TOKEN``, ...) never reach a child; the pinned
    Nix toolchain identity (``NIX_LDFLAGS`` et al.) is preserved.
    """
    import agent_env  # noqa: E402  -- shared child-env sanitizer

    env = agent_env.sanitize_env()
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


#: Process-group ids of live nested child sessions (every child runs
#: with ``start_new_session=True``, so an outer supervisor's process-group
#: kill cannot reach them). ``_child_session_scope`` registers each child
#: session on spawn and unregisters it on completion; ``_handle_termination``
#: ends every registered group when the coordinator is told to stop, so a
#: nested child can never survive its parent's timeout supervisor.
_ACTIVE_CHILD_PGIDS: set[int] = set()

#: Seconds a terminating coordinator gives each nested child session to
#: exit on SIGTERM before escalating to SIGKILL (bounded: the handler must
#: not hang shutdown).
_TERMINATION_GRACE = 2.0


def _handle_termination(signum: int, _frame: object) -> None:
    """End every tracked nested child session, then exit 128+signum.

    Installed for SIGTERM/SIGINT in ``main``: each tracked process group
    gets SIGTERM, a bounded grace poll, then SIGKILL for survivors. Never
    raises anything but ``SystemExit`` (a handler failure must not leave a
    half-killed child behind an unrelated traceback).
    """
    for pgid in sorted(_ACTIVE_CHILD_PGIDS):
        try:
            os.killpg(pgid, signal.SIGTERM)
        except OSError:
            continue
    deadline = time.monotonic() + _TERMINATION_GRACE
    for pgid in sorted(_ACTIVE_CHILD_PGIDS):
        try:
            while time.monotonic() < deadline:
                try:
                    os.killpg(pgid, 0)
                except OSError:
                    break
                time.sleep(0.05)
            else:
                try:
                    os.killpg(pgid, 0)
                except OSError:
                    continue
                try:
                    os.killpg(pgid, signal.SIGKILL)
                except OSError:
                    pass
        except OSError:
            pass
    raise SystemExit(128 + signum)


@contextlib.contextmanager
def _child_session_scope() -> Iterator[Callable[..., None]]:
    """Register nested child sessions for ``_handle_termination``.

    Yields a ``started`` callback (called with the ``Popen``, plus any
    extra positional arguments the spawner passes, as
    ``jvm_sandbox.launch`` does with ``(proc, work)``); every registered
    pgid is unregistered on exit, including timeouts and failures.
    """
    box: list[int] = []

    def _started(proc: object, *_args: object) -> None:
        pid = getattr(proc, "pid", None)
        if isinstance(pid, int):
            box.append(pid)
            _ACTIVE_CHILD_PGIDS.add(pid)

    try:
        yield _started
    finally:
        for pid in box:
            _ACTIVE_CHILD_PGIDS.discard(pid)


@contextlib.contextmanager
def _child_env_process_scope() -> Iterator[None]:
    """Run a non-``env``-aware spawn under ``child_env()``.

    Some helper spawns (notably the ``otool`` probe inside
    ``jvm_sandbox.native_inputs``) inherit the process environment. This
    scope swaps ``os.environ`` for ``child_env()`` for exactly the wrapped
    call, so the child observes the credential-stripped environment, then
    restores the original mapping. The driver spawns children
    sequentially from one thread, so no other thread can observe the
    swapped mapping.
    """
    saved = dict(os.environ)
    sanitized = child_env()
    os.environ.clear()
    os.environ.update(sanitized)
    try:
        yield
    finally:
        os.environ.clear()
        os.environ.update(saved)


def _cap_output(data: bytes | None, stream: str,
                timed_out: bool = False) -> bytes | None:
    """Enforce the shared capture-integrity cap (never silently clip)."""
    import procgroup  # noqa: E402  -- capture-cap constants live there

    if data is not None and len(data) > procgroup.MAX_CAPTURE_BYTES:
        raise procgroup.CaptureTruncatedError(
            stream, len(data), timed_out=timed_out)
    return data


def _spawn_tracked(argv: list[str], *, cwd: str, timeout: float,
                   env: dict[str, str],
                   text: bool = False) -> subprocess.CompletedProcess:
    """Run one child in a new session, tracked while it is alive.

    ``Popen(..., start_new_session=True)`` puts the child (and any
    grandchildren it spawns) in its own process group; the pgid (== the
    child pid) is registered in ``_ACTIVE_CHILD_PGIDS`` from spawn until
    reap, so ``_handle_termination`` can end it when the coordinator is
    told to stop. On timeout the group first gets SIGTERM and up to
    ``_TERMINATION_GRACE`` seconds to clean up nested sessions before
    escalating to SIGKILL, the pipes are drained with a bounded wait, and
    ``subprocess.TimeoutExpired`` (with the drained output attached) is
    raised, mirroring ``procgroup.run``; captured streams obey the same
    capture-integrity cap.
    """
    import procgroup  # noqa: E402  -- timeout/cap constants live there

    proc = subprocess.Popen(
        argv, cwd=cwd, env=env, text=False,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        start_new_session=True)
    _ACTIVE_CHILD_PGIDS.add(proc.pid)
    try:
        try:
            out, err = proc.communicate(timeout=timeout)
        except subprocess.TimeoutExpired as exc:
            try:
                os.killpg(proc.pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            grace_deadline = time.monotonic() + _TERMINATION_GRACE
            while time.monotonic() < grace_deadline:
                if proc.poll() is not None:
                    break
                time.sleep(0.05)
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            out, err = exc.output, exc.stderr
            try:
                drained = proc.communicate(
                    timeout=procgroup.CLEANUP_TIMEOUT)
                if drained[0] is not None:
                    out = drained[0]
                if drained[1] is not None:
                    err = drained[1]
            except subprocess.TimeoutExpired as cleanup:
                for stream in (proc.stdout, proc.stderr):
                    if stream is not None:
                        try:
                            stream.close()
                        except OSError:
                            pass
                try:
                    proc.wait(timeout=procgroup.CLEANUP_TIMEOUT)
                except subprocess.TimeoutExpired:
                    pass
                if cleanup.stdout is not None:
                    out = cleanup.stdout
                if cleanup.stderr is not None:
                    err = cleanup.stderr
            out = _cap_output(out, "stdout", timed_out=True)
            err = _cap_output(err, "stderr", timed_out=True)
            if text:
                out_s = out.decode("utf-8", "replace") if out is not None else None
                err_s = err.decode("utf-8", "replace") if err is not None else None
                raise subprocess.TimeoutExpired(
                    exc.cmd, exc.timeout, output=out_s, stderr=err_s) from None
            raise subprocess.TimeoutExpired(
                exc.cmd, exc.timeout, output=out, stderr=err) from None
        out = _cap_output(out, "stdout")
        err = _cap_output(err, "stderr")
        if text:
            return subprocess.CompletedProcess(
                argv, proc.returncode,
                (out or b"").decode("utf-8", "replace"),
                (err or b"").decode("utf-8", "replace"))
        return subprocess.CompletedProcess(
            argv, proc.returncode, out, err)
    finally:
        for stream in (proc.stdout, proc.stderr):
            if stream is not None:
                try:
                    stream.close()
                except OSError:
                    pass
        _ACTIVE_CHILD_PGIDS.discard(proc.pid)
        if proc.poll() is None:
            try:
                proc.wait(timeout=procgroup.CLEANUP_TIMEOUT)
            except subprocess.TimeoutExpired:
                pass


def run_child(argv: list[str], cwd: Path, timeout: float,
              extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    """Run one child argv-style with process-group cleanup and a hard cap.

    The child session is tracked in ``_ACTIVE_CHILD_PGIDS`` while it runs,
    so an outer SIGTERM/SIGINT of this coordinator also ends the child.
    """
    env = child_env()
    if extra_env:
        env.update(extra_env)
    try:
        return _spawn_tracked(argv, cwd=str(cwd), timeout=timeout, env=env)
    except subprocess.TimeoutExpired as exc:
        raise StepError(f"timeout after {timeout:g}s: {argv[0]}") from exc


def doc_module_name(doc: object) -> str | None:
    if not isinstance(doc, dict):
        return None
    mod = doc.get("module")
    if isinstance(mod, dict):
        name = mod.get("name")
        return name if isinstance(name, str) else None
    return mod if isinstance(mod, str) else None


def doc_unit(doc: object) -> str | None:
    if not isinstance(doc, dict):
        return None
    mod = doc.get("module")
    if isinstance(mod, dict):
        unit = mod.get("unit")
        if isinstance(unit, str):
            return unit
    unit = doc.get("unit")
    return unit if isinstance(unit, str) else None


def parse_compiler_log(log: str) -> dict[str, list[str]]:
    """Map ``Module`` -> refused binding descriptions from a compiler log.

    Only ``ghc-jvm-compiler: <Mod>: refused <binding>: <reason>`` lines are
    collected; anything else (warnings, progress) is ignored.
    """
    refused: dict[str, list[str]] = {}
    for line in log.splitlines():
        head, sep, tail = line.partition(": refused ")
        if not sep or not head.startswith("ghc-jvm-compiler: "):
            continue
        mod = head[len("ghc-jvm-compiler: "):].strip()
        refused.setdefault(mod, []).append(tail.strip())
    return refused


def closure_packages() -> set[str]:
    """Unit ids covered by the retained boot + testsuite-closure docs."""
    units: set[str] = set()
    for base in (SIBLING_BUILD / "boot-archive" / "docs",
                 SIBLING_BUILD / "testsuite-closure"):
        if not base.is_dir():
            continue
        for path in sorted(base.glob("*.jstg.json")):
            try:
                units.add(doc_unit(json.loads(path.read_text(encoding="utf-8"))) or "")
            except (OSError, ValueError):
                continue
    units.discard("")
    return units


def pandoc_transitive_deps() -> list[str]:
    """Sorted transitive Haskell deps of pandoc-3.7.0.2 from nix metadata.

    Breadth-first walk of every ``nix-support/propagated-build-inputs``
    file in the Nix store closure starting at the pandoc library output.
    ``visited`` (by store path) keeps the walk terminating; ``seen`` (by
    package-version string) is the returned set. Entries whose file is
    unreadable are recorded but not traversed.
    """
    from collections import deque

    seen: set[str] = set()
    visited: set[Path] = set()
    queue: deque[Path] = deque([PANDOC_LIB])
    while queue:
        current = queue.popleft()
        if current in visited:
            continue
        visited.add(current)
        try:
            raw = (current / "nix-support"
                   / "propagated-build-inputs").read_text(encoding="utf-8")
        except OSError:
            continue
        for token in raw.split():
            store_path = Path(token)
            name = store_path.name
            if "-" in name:
                name = name.split("-", 1)[1]
            if name:
                seen.add(name)
            if (store_path not in visited and store_path.is_absolute()
                    and store_path.is_dir()):
                queue.append(store_path)
    return sorted(seen)


def discover() -> dict:
    """Inventory every pinned input; fail closed when one is absent."""
    missing: list[str] = []
    frontend = first_existing(FRONTEND_CANDIDATES)
    if frontend is None:
        missing.append("ghc-jvm-frontend")
    java = first_existing(JAVA_CANDIDATES)
    if java is None:
        missing.append("temurin-25 java")
    paths = {
        "oracle_ghc": ORACLE_GHC,
        "ghc_source": GHC_SOURCE,
        "parsec_tarball": PARSEC_TARBALL,
        "pretty_tarball": PRETTY_TARBALL,
        "sibling_build": SIBLING_BUILD,
        "compiler_jar": SIBLING_BUILD / "jvm" / "ghc-jvm-compiler.jar",
        "rts_jar": SIBLING_BUILD / "jvm" / "ghc-jvm-rts.jar",
        "bc_jar": SIBLING_BUILD / "deps" / "bcprov-jdk18on-1.83.jar",
        "posi_lib": SIBLING_BUILD / "boot-archive" / "native" / "native"
        / "darwin64" / "libposixsignal.dylib",
        "boot_docs": SIBLING_BUILD / "boot-archive" / "docs",
        "closure_docs": SIBLING_BUILD / "testsuite-closure",
        "pandoc_lib": PANDOC_LIB,
        "pandoc_cli": PANDOC_CLI,
        "pandoc_types_lib": PANDOC_TYPES_LIB,
        "commonmark_pandoc_lib": COMMONMARK_PANDOC_LIB,
    }
    for key, path in paths.items():
        if not path.exists():
            missing.append(f"{key}={path}")
    if missing:
        raise EnvError("missing pinned inputs:\n" + "\n".join(missing))
    assert frontend is not None and java is not None
    ghc_v = subprocess.run([str(ORACLE_GHC), "--version"], capture_output=True,
                           text=True, timeout=60, env=child_env())
    java_v = subprocess.run([str(java), "-version"], capture_output=True,
                            text=True, timeout=60, env=child_env())
    boot_docs = sorted(paths["boot_docs"].glob("*.jstg.json"))
    closure_docs = sorted(paths["closure_docs"].glob("*.jstg.json"))
    return {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "schema": SCHEMA,
        "frontend": str(frontend),
        "frontend_sha256": sha256_file(frontend),
        "oracle_ghc": str(ORACLE_GHC),
        "oracle_ghc_version": ghc_v.stdout.strip() or ghc_v.stderr.strip(),
        "java": str(java),
        "java_version": (java_v.stderr.strip() or java_v.stdout.strip()).splitlines()[0]
        if (java_v.stderr.strip() or java_v.stdout.strip()) else "unknown",
        "rts_jar_sha256": sha256_file(paths["rts_jar"]),
        "compiler_jar_sha256": sha256_file(paths["compiler_jar"]),
        "parsec_tarball_sha256": sha256_file(PARSEC_TARBALL),
        "pretty_tarball_sha256": sha256_file(PRETTY_TARBALL),
        "boot_doc_count": len(boot_docs),
        "closure_doc_count": len(closure_docs),
    }


def tarball_base() -> Path:
    """Fixed content-addressed extraction root shared by every run.

    Fresh JSTG documents embed the absolute source directory of
    tarball-hosted modules (a file-path literal in one binding per
    affected module), so extracting under a per-run mkdtemp would make
    every rerun's documents (and the program jar) differ. The fixed-output
    tarballs always extract to identical bytes, so one shared,
    content-addressed root keeps reruns byte-identical. Concurrent driver
    runs are already excluded (one heavy job at a time); extraction into
    place still goes through a temp dir + rename so a crash cannot leave
    a half-written tree behind a valid marker.
    """
    digest = hashlib.sha256(
        (PARSEC_SHA256 + PRETTY_SHA256).encode("utf-8")).hexdigest()[:16]
    return Path(tempfile.gettempdir()) / f"eco-pandoc-tarball-src-{digest}"


def tarball_marker(base: Path) -> Path:
    return base / "ECO_PANDOC_SHA256SUMS"


def extract_tarballs(scratch: Path) -> dict[str, Path]:
    """Extract pinned tarballs to the shared base; verify fixed-output SHAs."""
    _ = scratch  # per-run scratch unused: the base must be run-independent
    for path, want, label in ((PARSEC_TARBALL, PARSEC_SHA256, "parsec"),
                             (PRETTY_TARBALL, PRETTY_SHA256, "pretty")):
        got = sha256_file(path)
        if got != want:
            raise StepError(f"{label} tarball SHA mismatch: {got} != {want}")
    base = tarball_base()
    want_marker = f"{PARSEC_SHA256}  {PARSEC_TARBALL.name}\n{PRETTY_SHA256}  {PRETTY_TARBALL.name}\n"
    marker = tarball_marker(base)
    if base.is_dir() and marker.is_file():
        try:
            if marker.read_text(encoding="utf-8") == want_marker:
                return {"parsec": base / "parsec-3.1.18.0",
                        "pretty": base / "pretty-1.1.3.6"}
        except OSError:
            pass
        shutil.rmtree(base, ignore_errors=True)
    tmp = Path(tempfile.mkdtemp(prefix="eco-pandoc-tarball-"))
    try:
        for path in (PARSEC_TARBALL, PRETTY_TARBALL):
            with tarfile.open(path, "r:gz") as tf:
                for member in tf.getmembers():
                    target = (tmp / member.name).resolve()
                    if tmp.resolve() not in target.parents:
                        raise StepError(f"tarball escape: {member.name}")
                tf.extractall(tmp)
        (tmp / marker.name).write_text(want_marker, encoding="utf-8")
        try:
            os.rename(tmp, base)
        except OSError:
            # Lost a same-content race: reuse the winner when valid.
            if not (marker.is_file()
                    and marker.read_text(encoding="utf-8") == want_marker):
                raise
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    roots = {"parsec": base / "parsec-3.1.18.0",
             "pretty": base / "pretty-1.1.3.6"}
    for label, root in roots.items():
        if not root.is_dir():
            raise StepError(f"extracted {label} root missing: {root}")
    return roots


def frontend_batch(frontend: Path, unit: str, src_root: Path,
                   targets: list[str], flags: list[str],
                   includes: list[str], out_dir: Path,
                   obj_dir: Path) -> tuple[int, str]:
    """One frontend batch invocation; returns (documents, stdout+stderr).

    Every target resolves under ``src_root`` with ``-i<src_root>`` first on
    the search path, so same-unit imports see the batch's own sources.
    """
    return frontend_batch_paths(
        frontend, unit, [str(src_root)], [src_root / t for t in targets],
        flags, includes, out_dir, obj_dir, cwd=src_root.parent)


def frontend_batch_paths(frontend: Path, unit: str, idirs: list[str],
                         targets: list[Path], flags: list[str],
                         includes: list[str], out_dir: Path,
                         obj_dir: Path, cwd: Path) -> tuple[int, str]:
    """General batch: explicit ``-i`` dirs and absolute target paths."""
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir.mkdir(parents=True, exist_ok=True)
    argv = [str(frontend), "--jstg-out", str(out_dir), "-O1", "-no-link",
            "-this-unit-id", unit, *flags,
            *[f"-i{d}" for d in idirs],
            *[f"-I{inc}" for inc in includes],
            "-outputdir", str(obj_dir),
            *[str(t) for t in targets]]
    proc = run_child(argv, cwd=cwd, timeout=FRONTEND_TIMEOUT)
    text = (proc.stdout or b"").decode("utf-8", "replace") + (
        proc.stderr or b"").decode("utf-8", "replace")
    if proc.returncode != 0:
        raise StepError(f"frontend refused unit {unit} (rc={proc.returncode}):\n{text[-3000:]}")
    count = sum(1 for _ in out_dir.glob("*.jstg.json"))
    return count, text


def compile_units(inv: dict, work: Path) -> dict:
    """Compile every UNIT_SPECS batch; returns per-unit compile records."""
    frontend = Path(inv["frontend"])
    eco_out = work / "eco-docs"
    records: dict[str, dict] = {}
    tarball_roots: dict[str, Path] | None = None
    for spec in UNIT_SPECS:
        unit = spec["unit"]
        unit_out = eco_out / unit
        unit_obj = work / "obj" / unit
        if spec["kind"] == "intree":
            src_root = GHC_SOURCE / spec["srcdir"]
            includes = [str(GHC_SOURCE / inc) for inc in spec["includes"]]
        else:
            if tarball_roots is None:
                tarball_roots = extract_tarballs(work)
            assert tarball_roots is not None
            base = tarball_roots[spec["tarball"]]
            src_root = base / spec["srcdir"].split("/", 1)[1]
            includes = []
        count, _text = frontend_batch(
            frontend, unit, src_root, spec["targets"], spec["flags"],
            includes, unit_out, unit_obj)
        got = sorted(p.name for p in unit_out.glob("*.jstg.json"))
        if count != spec["expected"] or len(got) != spec["expected"]:
            raise StepError(
                f"unit {unit}: emitted {len(got)} docs, expected {spec['expected']}")
        records[unit] = {
            "unit": unit,
            "documents": got,
            "document_count": len(got),
        }
    return records


def validate_docs(inv: dict, docs: list[Path], work: Path) -> None:
    """Run the worktree jstg2 validator over fresh docs (unskippable)."""
    argv = [sys.executable, "-m", "jstg2", *[str(d) for d in docs]]
    proc = run_child(argv, cwd=ROOT, timeout=VALIDATOR_TIMEOUT)
    text = ((proc.stdout or b"").decode("utf-8", "replace")
            + (proc.stderr or b"").decode("utf-8", "replace"))
    if proc.returncode != 0:
        raise StepError(f"jstg2 refused eco docs:\n{text[-3000:]}")


def compile_jar(inv: dict, docs: list[Path], jar: Path, work: Path) -> str:
    """Compile one program jar; returns the compiler log (rc must be 0)."""
    java = Path(inv["java"])
    cp = os.pathsep.join([str(SIBLING_BUILD / "jvm" / "ghc-jvm-compiler.jar"),
                          str(SIBLING_BUILD / "jvm" / "ghc-jvm-rts.jar")])
    argv = [str(java), "-Xmx2g", "-cp", cp, "ghcjvm.compiler.Main",
            "--jar", str(jar), *[str(d) for d in docs]]
    proc = run_child(argv, cwd=work, timeout=COMPILER_TIMEOUT)
    log = ((proc.stdout or b"").decode("utf-8", "replace")
           + (proc.stderr or b"").decode("utf-8", "replace"))
    (work / "compiler.log").write_text(log, encoding="utf-8")
    if proc.returncode != 0 or not jar.is_file():
        raise StepError(
            f"compiler failed (rc={proc.returncode}):\n{log[-3000:]}")
    return log


def admission_table(eco_modules: set[str], refused: dict[str, list[str]]) -> dict:
    """Per-module admission: a module is admitted when no binding refused."""
    table: dict[str, dict] = {}
    for mod in sorted(eco_modules):
        reasons = refused.get(mod, [])
        table[mod] = {
            "refused_bindings": len(reasons),
            "refused": reasons,
            "admitted": not reasons,
        }
    return table


def slice_base() -> Path:
    """Fixed content-addressed slice-source root shared by every run.

    Fresh slice documents embed the absolute slice source path (source
    notes in two `SliceParsecDoc` bindings), so writing sources under a
    per-run mkdtemp would make reruns differ. The sources are frozen
    driver constants, so one digest-addressed root keeps them (and every
    document compiled from them) byte-identical across runs.
    """
    digest = hashlib.sha256(
        "|".join(source for _, _, _, source, _ in SLICES).encode("utf-8")
    ).hexdigest()[:16]
    return Path(tempfile.gettempdir()) / f"eco-pandoc-slice-src-{digest}"


def write_slice_sources(work: Path) -> dict[str, Path]:
    _ = work  # per-run scratch unused: the base must be run-independent
    src_dir = slice_base()
    src_dir.mkdir(parents=True, exist_ok=True)
    paths: dict[str, Path] = {}
    for _name, module, _entry, source, _runnable in SLICES:
        path = src_dir / f"{module}.hs"
        if not path.is_file() or path.read_text(encoding="utf-8") != source:
            path.write_text(source, encoding="utf-8")
        paths[module] = path
    return paths


#: Slice compiled in-unit with its library (see below).
IN_UNIT_SLICES: dict[str, str] = {
    # module -> unit whose batch it joins
    "SliceHaddockDoc": "haddock-library-1.11.0",
}


def compile_slice_frontend(inv: dict, slice_paths: dict[str, Path],
                            work: Path) -> list[Path]:
    """Compile each slice module; returns emitted docs.

    Most slices compile as unit ``main`` against the installed ``.hi``
    files. ``SliceHaddockDoc`` instead joins the ``haddock-library``
    source batch: the oracle's installed ``.hi`` carries ``{-# UNPACK #-}``
    pragmas (notably on ``DocHeader``/``Header``) that the pinned
    ``ghc-9.14.1-source`` tree lacks, so a ``main``-unit slice records
    constructor ``field_reps`` the source-built ``Types`` doc does not
    have. Compiling the slice with its library sources keeps one
    consistent constructor view; the co-emitted library docs must be
    byte-identical to the standalone eco batch (asserted).
    """
    frontend = Path(inv["frontend"])
    out: list[Path] = []
    for _name, module, _entry, _source, _runnable in SLICES:
        unit_out = work / "slice-docs" / module
        unit_obj = work / "obj" / module
        if module in IN_UNIT_SLICES:
            unit = IN_UNIT_SLICES[module]
            spec = _UNIT_SPEC_BY_ID.get(unit)
            if spec is None:
                spec = next(s for s in UNIT_SPECS if s["unit"] == unit)
            assert spec["kind"] == "intree"
            src_root = GHC_SOURCE / spec["srcdir"]
            lib_targets = [src_root / t for t in spec["targets"]]
            count, _text = frontend_batch_paths(
                frontend, unit, [str(src_root), str(slice_paths[module].parent)],
                [*lib_targets, slice_paths[module]],
                spec["flags"], [str(GHC_SOURCE / inc) for inc in spec["includes"]],
                unit_out, unit_obj, cwd=work)
            if count != len(lib_targets) + 1:
                raise StepError(
                    f"slice {module}: emitted {count} docs, "
                    f"expected {len(lib_targets) + 1}")
            eco_dir = work / "eco-docs" / unit
            for lib_doc in sorted(unit_out.glob("*.jstg.json")):
                if lib_doc.name == f"{module}.jstg.json":
                    out.append(lib_doc)
                    continue
                eco_doc = eco_dir / lib_doc.name
                if not eco_doc.is_file() or \
                        lib_doc.read_bytes() != eco_doc.read_bytes():
                    raise StepError(
                        f"slice {module}: co-emitted {lib_doc.name} differs "
                        "from the standalone eco batch; constructor views diverge")
        else:
            count, _text = frontend_batch(
                frontend, "main", slice_paths[module].parent, [slice_paths[module].name],
                ["-XHaskell2010"], [], unit_out, unit_obj)
            if count != 1:
                raise StepError(f"slice {module}: emitted {count} docs, expected 1")
            out.extend(sorted(unit_out.glob("*.jstg.json")))
    return out


def build_native(inv: dict, module: str, src: Path, work: Path) -> Path:
    """Compile one slice natively with oracle GHC 9.14 (``-main-is``)."""
    bindir = work / "native-bin"
    bindir.mkdir(parents=True, exist_ok=True)
    out = bindir / f"native-{module}"
    libiconv = next((c for c in LIBICONV_CANDIDATES if c.is_dir()), None)
    extra_env: dict[str, str] = {}
    if libiconv is not None:
        extra_env["LIBRARY_PATH"] = str(libiconv)
    objdir = work / "native-obj" / module
    objdir.mkdir(parents=True, exist_ok=True)
    argv = [inv["oracle_ghc"], "-O1", "-main-is", f"{module}.main",
            "-outputdir", str(objdir),
            "-o", str(out), str(src)]
    proc = run_child(argv, cwd=work, timeout=NATIVE_TIMEOUT,
                     extra_env=extra_env or None)
    text = ((proc.stdout or b"").decode("utf-8", "replace")
            + (proc.stderr or b"").decode("utf-8", "replace"))
    if proc.returncode != 0 or not out.is_file():
        raise StepError(f"native build failed for {module}:\n{text[-3000:]}")
    return out


def run_native(binary: Path, work: Path) -> bytes:
    """Run one oracle-built native slice binary inside the sandbox profile.

    Goes through ``jvm_sandbox.launch`` like ``run_jvm`` (deny-default
    ``sandbox-exec`` profile, ``readable`` limited to the executable plus
    the Nix store library directories it links, from
    ``jvm_sandbox.native_inputs``). A nonzero status or a reader-ended
    run (``ended`` is not ``None``: timeout or output cap) fails the
    slice even when stdout happens to match.
    """
    import jvm_sandbox  # noqa: E402  -- generated programs run sandboxed

    _ = work  # launch owns its private run dir; kept for driver symmetry
    # native_inputs' otool probe inherits the process environment: run it
    # under the credential-stripped child environment.
    with _child_env_process_scope():
        readable = jvm_sandbox.native_inputs(Path(binary))
    with _child_session_scope() as started:
        rec = jvm_sandbox.launch([str(binary)], readable=readable,
                                 timeout=RUN_TIMEOUT, cpu_seconds=RUN_TIMEOUT,
                                 jdk=None, started=started)
    if rec.status != 0 or rec.ended is not None:
        err = (rec.stderr or b"").decode("utf-8", "replace")
        raise StepError(
            f"native run failed for {binary.name} "
            f"(status={rec.status} ended={rec.ended}):\n{err[-2000:]}")
    return rec.stdout or b""


def run_jvm(inv: dict, jar: Path, entry: str, work: Path) -> tuple[bytes, str]:
    """Run one ``--io`` entry under the native profile in the sandbox."""
    import jvm_sandbox  # noqa: E402  -- generated programs run sandboxed

    java = Path(inv["java"])
    rts = SIBLING_BUILD / "jvm" / "ghc-jvm-rts.jar"
    posi = (SIBLING_BUILD / "boot-archive" / "native" / "native"
            / "darwin64" / "libposixsignal.dylib")
    argv = [str(java), "--enable-native-access=ALL-UNNAMED",
            f"-Dghcjvm.posi.lib={posi}", "-Xmx1g",
            "-cp", str(rts), "ghcjvm.rts.Main",
            "--profile", "native", "--io", str(jar), entry]
    with _child_session_scope() as started:
        rec = jvm_sandbox.launch(argv, readable=[rts, jar, posi],
                                 timeout=RUN_TIMEOUT, cpu_seconds=RUN_TIMEOUT,
                                 jdk=java.parent.parent, started=started)
    if rec.status != 0 or rec.ended is not None:
        err = rec.stderr.decode("utf-8", "replace") if rec.stderr else ""
        raise StepError(
            f"JVM run failed for {entry} "
            f"(status={rec.status} ended={rec.ended}):\n{err[-2000:]}")
    err = rec.stderr.decode("utf-8", "replace") if rec.stderr else ""
    return (rec.stdout or b"",
            f"ended={rec.ended} status={rec.status} stderr={err[:1000]}")


#: Packages whose JVM closure already covers their whole module set (the
#: testsuite-closure + boot units). ``partial`` marks units whose closures
#: cover only the subset the testsuite campaign needs.
CLOSURE_STATUS: dict[str, str] = {
    "array": "in-closure (partial)",
    "base": "in-closure (partial)",
    "binary": "in-closure (partial)",
    "bytestring": "in-closure (partial)",
    "containers": "in-closure (partial)",
    "deepseq": "in-closure (partial)",
    "ghc-bignum": "in-closure (partial)",
    "ghc-boot": "in-closure (partial)",
    "ghc-internal": "in-closure (partial)",
    "ghc-prim": "in-closure (partial)",
    "mtl": "in-closure (partial)",
    "parsec": "in-closure (absent: compiled in this slice)",
    "pretty": "in-closure (absent: compiled in this slice)",
    "text": "in-closure (partial)",
    "transformers": "in-closure (partial)",
}

#: Packages compiled from real sources in this slice.
SLICE_STATUS: dict[str, str] = {
    "haddock-library-1.11.0": "compiled here (7/7 docs; parser runtime blocked, see report)",
    "parsec-3.1.18.0": "compiled here (25/25 docs)",
    "pretty-1.1.3.6": "compiled here (6/6 docs)",
    "xhtml-3000.2.2.1": "compiled here (13/13 docs)",
}

#: Known blockers for the remaining transitive deps, keyed by exact
#: package name (no prefix matching: ``network`` must never shadow
#: ``network-uri``, ``pretty`` must never shadow ``pretty-show``).
BLOCKER_HINTS: dict[str, str] = {
    "pandoc-types": "source absent offline (GHC 9.10.3 .hi/.so only); needs aeson, scientific, vector, syb",
    "commonmark-pandoc": "source absent offline (GHC 9.10.3 .hi/.so only); needs commonmark, unicode-transforms",
    "commonmark": "source absent offline; commonmark parser (needs unicode-transforms tables)",
    "commonmark-extensions": "source absent offline; needs commonmark",
    "aeson": "source absent offline; needs TH-heavy generics + text/vector/containers closure",
    "aeson-pretty": "source absent offline; needs aeson",
    "attoparsec": "source absent offline",
    "attoparsec-aeson": "source absent offline; needs attoparsec + aeson",
    "Only": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "QuickCheck": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "StateVar": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "byteorder": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "cassava": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "cereal": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "digest": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "haskell-lexer": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "tasty": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "toml-parser": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "utf8-string": "source absent offline; transitive-only (needs vendored sources + admission triage)",
    "citeproc": "source absent offline; large pure codebase, untested against admission",
    "citeproc-bin": "executable output of citeproc (same sources; not a library)",
    "skylighting": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "skylighting-core": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "skylighting-format-ansi": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "skylighting-format-blaze-html": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "skylighting-format-context": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "skylighting-format-latex": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "skylighting-format-typst": "source absent offline; needs skylighting-core / xml-conduit / aeson / attoparsec (Template Haskell + text/bytestring stack)",
    "regex-base": "source absent offline; pure Haskell regex (candidate next slice)",
    "regex-tdfa": "source absent offline; pure Haskell regex (candidate next slice)",
    "texmath": "source absent offline; needs xml + parsec (parsec now available)",
    "yaml": "source absent offline; needs libyaml C library",
    "yaml-bin": "executable output of yaml (same sources; not a library)",
    "libyaml": "C library (INV-FFI-003 classification required)",
    "libyaml-clib": "C library sources for libyaml (INV-FFI-003 classification required)",
    "zip-archive": "source absent offline; needs zlib C library",
    "zlib": "C library (INV-FFI-003 classification required)",
    "JuicyPixels": "source absent offline; large pure codec codebase, untested",
    "http-client": "needs network + tls C/C++ surface; out of slice scope",
    "http-client-tls": "needs network + tls C/C++ surface; out of slice scope",
    "http-types": "source absent offline; needs case-insensitive + text",
    "tls": "needs crypton + network; out of slice scope",
    "crypton": "needs C + asm crypto backends; out of slice scope",
    "crypton-connection": "needs crypton + network; out of slice scope",
    "crypton-socks": "needs crypton + network; out of slice scope",
    "crypton-x509": "needs crypton + network; out of slice scope",
    "crypton-x509-store": "needs crypton + network; out of slice scope",
    "crypton-x509-system": "needs crypton + network; out of slice scope",
    "crypton-x509-validation": "needs crypton + network; out of slice scope",
    "asn1-encoding": "transitive via crypton/tls x509 stack; out of slice scope",
    "asn1-parse": "transitive via crypton/tls x509 stack; out of slice scope",
    "asn1-types": "transitive via crypton/tls x509 stack; out of slice scope",
    "pem": "transitive via crypton/tls x509 stack; out of slice scope",
    "basement": "transitive via crypton/tls x509 stack; out of slice scope",
    "memory": "transitive via crypton/tls x509 stack; out of slice scope",
    "hourglass": "transitive via crypton/tls x509 stack; out of slice scope",
    "serialise": "transitive via crypton/tls x509 stack; out of slice scope",
    "cborg": "transitive via crypton/tls x509 stack; out of slice scope",
    "half": "transitive via crypton/tls x509 stack; out of slice scope",
    "network": "needs sockets C surface; out of slice scope",
    "network-uri": "source absent offline; needs parsec (now available) + th-compat",
    "iproute": "transitive via http-client/network IO stack; out of slice scope",
    "streaming-commons": "transitive via http-client/network IO stack; out of slice scope",
    "cookie": "transitive via http-client/network IO stack; out of slice scope",
    "old-locale": "transitive via http-client/network IO stack; out of slice scope",
    "old-time": "transitive via http-client/network IO stack; out of slice scope",
    "unix-time": "transitive via http-client/network IO stack; out of slice scope",
    "async": "transitive via http-client/network IO stack; out of slice scope",
    "typed-process": "transitive via http-client/network IO stack; out of slice scope",
    "vector": "source absent offline; needs ADPfusion + primop coverage",
    "vector-algorithms": "source absent offline; needs ADPfusion + primop coverage",
    "vector-stream": "source absent offline; needs ADPfusion + primop coverage",
    "bitvec": "source absent offline; needs ADPfusion + primop coverage",
    "primitive": "source absent offline; core primop array library (needs primop coverage review)",
    "xml-conduit": "source absent offline; needs conduit + xml-types + resourcet",
    "xml": "source absent offline; pure Haskell XML (candidate slice with xml-conduit)",
    "xml-types": "source absent offline; pure Haskell XML (candidate slice with xml-conduit)",
    "conduit": "transitive via xml-conduit; needs conduit + resourcet closure",
    "conduit-extra": "transitive via xml-conduit; needs conduit + resourcet closure",
    "mono-traversable": "transitive via xml-conduit; needs conduit + resourcet closure",
    "resourcet": "transitive via xml-conduit; needs conduit + resourcet closure",
    "unliftio-core": "transitive via xml-conduit; needs conduit + resourcet closure",
    "typst": "source absent offline",
    "typst-symbols": "transitive via typst (generated symbol tables)",
    "djot": "source absent offline",
    "doctemplates": "source absent offline; needs aeson",
    "doclayout": "source absent offline; needs prettyprint/unicode-transforms",
    "gridtables": "source absent offline",
    "ipynb": "source absent offline; needs aeson",
    "emojis": "source absent offline (large generated tables)",
    "unicode-data": "transitive via unicode-transforms (generated tables)",
    "tagsoup": "source absent offline; pure, small: candidate next slice",
    "blaze-html": "source absent offline; pure combinators: candidate next slice",
    "blaze-markup": "source absent offline; pure combinators: candidate next slice",
    "blaze-builder": "transitive via blaze; pure combinators (candidate next slice)",
    "appar": "transitive via blaze; pure combinators (candidate next slice)",
    "jira-wiki-markup": "source absent offline; needs parsec (now available): candidate next slice",
    "unicode-transforms": "source absent offline; needs generated tables",
    "unicode-collation": "source absent offline; needs icu C surface",
    "text-conversions": "source absent offline",
    "mime-types": "source absent offline (data tables)",
    "temporary": "source absent offline; needs directory + filepath closure + posix surface",
    "Glob": "source absent offline; needs directory + filepath closure",
    "random": "source absent offline; needs splitmix C or pure fallback",
    "splitmix": "transitive via random (C or pure fallback; out of slice scope)",
    "syb": "source absent offline; small: candidate next slice",
    "uniplate": "source absent offline; pure generic programming (candidate next slice)",
    "safe": "source absent offline; tiny: candidate next slice",
    "split": "source absent offline; tiny: candidate next slice",
    "data-default": "source absent offline; tiny: candidate next slice",
    "data-default-class": "source absent offline; tiny: candidate next slice",
    "scientific": "source absent offline; needs integer + text/real-float closure",
    "integer-logarithms": "transitive via scientific; needs integer closure",
    "integer-conversion": "transitive via aeson; needs integer closure",
    "case-insensitive": "source absent offline; needs text + hashable",
    "hashable": "transitive via aeson (needs vendored sources + admission triage)",
    "unordered-containers": "transitive via aeson (needs vendored sources + admission triage)",
    "ordered-containers": "transitive via aeson (needs vendored sources + admission triage)",
    "assoc": "transitive via aeson (needs vendored sources + admission triage)",
    "bifunctors": "transitive via aeson (needs vendored sources + admission triage)",
    "comonad": "transitive via aeson (needs vendored sources + admission triage)",
    "contravariant": "transitive via aeson (needs vendored sources + admission triage)",
    "distributive": "transitive via aeson (needs vendored sources + admission triage)",
    "indexed-traversable": "transitive via aeson (needs vendored sources + admission triage)",
    "indexed-traversable-instances": "transitive via aeson (needs vendored sources + admission triage)",
    "semigroupoids": "transitive via aeson (needs vendored sources + admission triage)",
    "semialign": "transitive via aeson (needs vendored sources + admission triage)",
    "these": "transitive via aeson (needs vendored sources + admission triage)",
    "witherable": "transitive via aeson (needs vendored sources + admission triage)",
    "OneTuple": "transitive via aeson (needs vendored sources + admission triage)",
    "data-fix": "transitive via aeson (needs vendored sources + admission triage)",
    "generically": "transitive via aeson (needs vendored sources + admission triage)",
    "tagged": "transitive via aeson (needs vendored sources + admission triage)",
    "transformers-compat": "transitive via aeson (needs vendored sources + admission triage)",
    "base-compat": "transitive via aeson (needs vendored sources + admission triage)",
    "base-orphans": "transitive via aeson (needs vendored sources + admission triage)",
    "base16-bytestring": "transitive via aeson (needs vendored sources + admission triage)",
    "dlist": "transitive via aeson (needs vendored sources + admission triage)",
    "character-ps": "transitive via aeson (needs vendored sources + admission triage)",
    "strict": "transitive via aeson (needs vendored sources + admission triage)",
    "text-short": "transitive via aeson (needs vendored sources + admission triage)",
    "text-iso8601": "transitive via aeson (needs vendored sources + admission triage)",
    "time-compat": "transitive via aeson (needs vendored sources + admission triage)",
    "uuid-types": "transitive via aeson (needs vendored sources + admission triage)",
    "base64-bytestring": "source absent offline; needs bytestring (available)",
    "th-compat": "source absent offline; tiny TH compat shim (candidate next slice)",
    "th-abstraction": "source absent offline; TH abstraction (needs TH execution review on JVM)",
    "th-lift": "source absent offline; TH lifting (needs TH execution review on JVM)",
    "th-lift-instances": "source absent offline; TH lifting (needs TH execution review on JVM)",
    "file-embed": "source absent offline; needs TH file embedding (TH execution on JVM untested)",
    "pretty-show": "source absent offline; needs haskell-lexer",
    "prettyprinter": "transitive CLI/terminal stack (out of slice scope)",
    "prettyprinter-ansi-terminal": "transitive CLI/terminal stack (out of slice scope)",
    "ansi-terminal": "transitive CLI/terminal stack (out of slice scope)",
    "ansi-terminal-types": "transitive CLI/terminal stack (out of slice scope)",
    "colour": "transitive CLI/terminal stack (out of slice scope)",
    "optparse-applicative": "transitive CLI/terminal stack (out of slice scope)",
    "cmdargs": "transitive CLI/terminal stack (out of slice scope)",
}


def dep_name(dep: str) -> str:
    """Parse the exact package name from a store dep string.

    Strips a ``/nix/store/`` prefix, a 32-char store hash prefix, a
    trailing ``-bin`` output suffix, and every trailing ``-<version>``
    segment (each trailing ``-``-separated segment starting with a
    digit), so ``network-uri-2.6.4.2`` -> ``network-uri`` and
    ``pretty-show-1.10`` -> ``pretty-show`` (never ``pretty``).
    """
    base = dep.rsplit("/", 1)[-1]
    head, sep, rest = base.partition("-")
    if sep and len(head) == 32 and all(
            c in "0123456789abcdefghijklmnopqrstuvwxyz" for c in head):
        base = rest
    if base.endswith("-bin"):
        base = base[: -len("-bin")]
    parts = base.split("-")
    while len(parts) > 1 and parts[-1] and parts[-1][0].isdigit():
        parts.pop()
    return "-".join(parts)


def classify_dep(dep: str) -> str:
    """Classify one transitive dep into closure / slice / blocker buckets.

    Matching is on the exact parsed package name (``==``): prefix
    matching is prohibited so ``network`` never shadows ``network-uri``.
    """
    if dep in SLICE_STATUS:
        return SLICE_STATUS[dep]
    name = dep_name(dep)
    if name in CLOSURE_STATUS:
        return CLOSURE_STATUS[name]
    if name in BLOCKER_HINTS:
        return f"blocked: {BLOCKER_HINTS[name]}"
    return "blocked: source absent offline; unclassified (needs triage)"


#: Negative-probe contract for the Haddock parser slice: the parser family
#: lowers ``Data.Text.take``/``span`` to this unimplemented foreign op, so
#: the compiler must refuse at least the ``Parser`` module itself with it.
#: The probe fails closed when no such refusal is recorded.
NEGATIVE_PROBE_PREFIX = "Documentation.Haddock.Parser"
NEGATIVE_PROBE_REASON = "_hs_text_measure_off"


def check_negative_probe(admission: dict[str, dict]) -> str:
    """Verify the parser-runtime refusal actually occurred; fail closed.

    Returns a note naming the recorded refusal diagnostics. Raises
    ``StepError`` when no ``Documentation.Haddock.Parser*`` module
    carries the expected ``_hs_text_measure_off`` refusal, so a missing
    refusal can never be reported as a known-blocker pass.
    """
    hits = sorted(
        f"`{mod}`: {reason}"
        for mod, rec in admission.items()
        if mod == NEGATIVE_PROBE_PREFIX
        or mod.startswith(NEGATIVE_PROBE_PREFIX + ".")
        for reason in rec.get("refused", [])
        if NEGATIVE_PROBE_REASON in reason
    )
    if not hits:
        raise StepError(
            f"negative probe failed: no {NEGATIVE_PROBE_PREFIX}* refusal "
            f"carrying {NEGATIVE_PROBE_REASON!r} recorded in admission "
            f"({sum(len(rec.get('refused', [])) for rec in admission.values())} "
            "refused bindings total)")
    head = hits[0] if len(hits) == 1 else f"{len(hits)} bindings, e.g. {hits[0]}"
    return (f"admission-only probe: parser runtime refused by compiler "
            f"({head}; see report)")


def run_all(work: Path, steps: list[str]) -> dict:
    """Execute the requested steps in dependency order; returns records."""
    data: dict = {"steps": steps}
    inv = discover()
    data["inventory"] = inv
    eco_records: dict[str, dict] = {}
    eco_docs: list[Path] = []
    if any(s in steps for s in ("compile", "validate", "admit", "slices", "report")):
        eco_records = compile_units(inv, work)
        data["units"] = eco_records
        for unit, rec in eco_records.items():
            eco_docs.extend(sorted((work / "eco-docs" / unit).glob("*.jstg.json")))
    if "validate" in steps or "admit" in steps or "slices" in steps:
        slice_paths = write_slice_sources(work)
        data["slice_sources"] = {m: str(p) for m, p in slice_paths.items()}
    if "validate" in steps or "admit" in steps or "slices" in steps:
        slice_docs = compile_slice_frontend(inv, write_slice_sources(work), work)
        data["slice_doc_count"] = len(slice_docs)
        validate_docs(inv, eco_docs + slice_docs, work)
        data["validator"] = "pass"
    if "admit" in steps or "slices" in steps:
        boot_docs = sorted((SIBLING_BUILD / "boot-archive" / "docs").glob("*.jstg.json"))
        closure_docs = sorted((SIBLING_BUILD / "testsuite-closure").glob("*.jstg.json"))
        jar = work / "eco-pandoc.jar"
        log = compile_jar(inv, boot_docs + closure_docs + eco_docs + slice_docs, jar, work)
        refused = parse_compiler_log(log)
        eco_modules = {doc_module_name(json.loads(p.read_text(encoding="utf-8")))
                       for p in eco_docs}
        eco_modules.discard(None)
        data["admission"] = admission_table(eco_modules, refused)
        data["compiler_refusal_total"] = sum(len(v) for v in refused.values())
        data["jar"] = str(jar)
        data["jar_sha256"] = sha256_file(jar)
    if "slices" in steps:
        jar = Path(data["jar"])
        admission = data["admission"]
        results: dict[str, dict] = {}
        for name, module, entry, _source, runnable in SLICES:
            native_bin = build_native(inv, module, Path(data["slice_sources"][module]), work)
            # Both runners raise on nonzero status or a reader-ended run,
            # so reaching the comparison means native_ok and jvm_ok.
            expected = run_native(native_bin, work)
            if runnable:
                actual, detail = run_jvm(inv, jar, entry, work)
                identical = actual == expected
                results[name] = {
                    "module": module,
                    "entry": entry,
                    "native_bytes": len(expected),
                    "jvm_bytes": len(actual),
                    "byte_identical": identical,
                    "jvm_detail": detail,
                    "expected_link": True,
                }
                if not identical:
                    raise StepError(
                        f"slice {name}: JVM output differs from native "
                        f"({len(actual)} vs {len(expected)} bytes): {detail}")
            else:
                results[name] = {
                    "module": module,
                    "entry": entry,
                    "native_bytes": len(expected),
                    "expected_link": False,
                    "note": check_negative_probe(admission),
                }
        data["slices"] = results
    if "audit" in steps or "report" in steps:
        deps = pandoc_transitive_deps()
        data["pandoc_transitive_deps"] = deps
        data["dep_classification"] = {d: classify_dep(d) for d in deps}
        data["closure_units"] = sorted(closure_packages())
    return data


def render_report(data: dict) -> str:
    """Render the deterministic ECO-PANDOC.md report from driver records."""
    inv = data["inventory"]
    units = data.get("units", {})
    admission = data.get("admission", {})
    slices = data.get("slices", {})
    deps = data.get("pandoc_transitive_deps", [])
    classification = data.get("dep_classification", {})
    lines: list[str] = []
    push = lines.append
    push("# ECO-PANDOC: pandoc document & markup pipeline on JVM-GHC")
    push("")
    push("WT-4 ecosystem target 2: compile real document/markup packages "
         "(`xhtml`, `haddock-library`, `parsec`, `pretty`, plus the "
         "`pandoc-types`/`commonmark`/`pandoc` audit) through "
         "`ghc-jvm-frontend` -> `.jstg.json` -> JVM `.class`/`.jar`, execute "
         "markup-to-HTML / AST-transformation slices on Temurin 25, and verify "
         "byte-for-byte against native GHC 9.14.")
    push("")
    push("Compatibility claim (INV-COMP-003): GHC source profile 9.14.1 "
         "(`ghc-9.14.1-source`) with oracle GHC 9.14; JSTG ABI v2 "
         "(`jstg2`-validated); RTS ABI `ghcjvm.rts.Main` `--profile native`; "
         "JVM Temurin 25.0.3; 64-bit machine model (`aarch64-apple-darwin`); "
         "pure/native platform profile `native` (FFM posix fd lanes).")
    push("")
    push("## 1. Toolchain pins")
    push("")
    push(f"- frontend: `{inv['frontend']}`")
    push(f"  - sha256: `{inv['frontend_sha256']}`")
    push(f"- oracle: `{inv['oracle_ghc_version']}`")
    push(f"- java: `{inv['java_version']}` (`{inv['java']}`)")
    push(f"- compiler jar sha256: `{inv['compiler_jar_sha256']}`")
    push(f"- rts jar sha256: `{inv['rts_jar_sha256']}`")
    push(f"- parsec tarball sha256: `{inv['parsec_tarball_sha256']}`")
    push(f"- pretty tarball sha256: `{inv['pretty_tarball_sha256']}`")
    push(f"- retained docs: boot={inv['boot_doc_count']} "
         f"closure={inv['closure_doc_count']} (reused, never rebuilt)")
    push(f"- driver: `{TOOL} {TOOL_VERSION}`, schema {SCHEMA}")
    push("")
    push("## 2. Module compile / admission rates")
    push("")
    push("All four units compile at `-O1` against the installed `-O1` `.hi` "
         "interfaces; every emitted document passes `jstg2`. Admission is "
         "the compiler's per-binding verdict inside the full program "
         "(boot + closure + eco + slice docs). A module is *admitted* when "
         "zero of its bindings are refused.")
    push("")
    push("| unit | docs | admitted | refused bindings |")
    push("| --- | --- | --- | --- |")
    total_docs = 0
    total_admitted = 0
    for spec in UNIT_SPECS:
        unit = spec["unit"]
        rec = units.get(unit, {})
        names = rec.get("documents", [])
        # Single pass: tally admitted modules and refused bindings
        # together instead of scanning the document list twice.
        admitted = 0
        refused_n = 0
        for n in names:
            row = admission.get(n[:-_JSTG_SUFFIX_LEN], {})
            admitted += bool(row.get("admitted", False))
            refused_n += row.get("refused_bindings", 0)
        total_docs += len(names)
        total_admitted += admitted
        push(f"| {unit} | {len(names)} | {admitted}/{len(names)} | {refused_n} |")
    push("")
    push(f"Eco total: **{total_admitted}/{total_docs} modules fully admitted**.")
    push("Refused eco bindings (exact):")
    push("")
    any_refused = False
    for mod in sorted(admission):
        for reason in admission[mod]["refused"]:
            push(f"- `{mod}`: {reason}")
            any_refused = True
    if not any_refused:
        push("- none")
    push("")
    push("## 3. Runnable slices (native GHC 9.14 vs Temurin 25, byte-for-byte)")
    push("")
    push("One program jar (`eco-pandoc.jar`, "
         f"sha256 `{data.get('jar_sha256', 'n/a')}`) holds boot + closure + "
         "eco + slice docs. Each `--io` entry runs under "
         "`ghcjvm.rts.Main --profile native` inside the deny-default "
         "`sandbox-exec` profile; stdout must be byte-identical "
         "(INV-TEST-001: no golden files, the live oracle output is compared).")
    push("")
    for name, module, entry, _source, runnable in SLICES:
        rec = slices.get(name, {})
        if runnable:
            mark = "PASS (byte-identical)" if rec.get("byte_identical") else "FAIL"
            push(f"- `{name}` (`{entry}`): native={rec.get('native_bytes')}B "
                 f"jvm={rec.get('jvm_bytes')}B -> **{mark}**")
        else:
            push(f"- `{name}` (`{entry}`): admission-only probe "
                 f"(native={rec.get('native_bytes')}B; {rec.get('note', '')})")
    push("")
    push("Slice coverage:")
    push("")
    push("- `xhtml`: `head`/`title`/`body`/`h1`/`p` page with an `a` "
         "hyperlink (`href` attribute), `ul`/`li` nested list, `code` span "
         "inside a list item, `pre`/`code` code block, `table`/`tr`/`th`/`td` "
         "table, and `&quot;` entity escaping, rendered with `Text.XHtml` "
         "to XHTML (no `em`/`div`/`html` wrapper in this slice).")
    push("- `haddock-doc`: rich `DocH` AST (header, lists, def-list, code "
         "block, table, hyperlink, identifier, warning, math, anchor, "
         "examples) built with `Documentation.Haddock.Doc` smart "
         "constructors, walked (`countNodes`), transformed (`fmap`-style "
         "`upperStrings`), rendered with `Documentation.Haddock.Markup`. "
         "Compiled in-unit with the `haddock-library` sources: the "
         "oracle's installed `.hi` carries `{-# UNPACK #-}` pragmas "
         "(`DocHeader`/`Header`) absent from the pinned source tree, so a "
         "`main`-unit client records constructor `field_reps` the "
         "source-built `Types` doc refuses; the in-unit batch keeps one "
         "consistent view (co-emitted library docs asserted "
         "byte-identical to the standalone batch).")
    push("- `parsec-doc`: a real `parsec` markup grammar (headers, lists, "
         "code blocks, emphasis, code spans, links) parses to a `Block`/`Inline` "
         "AST, which is walked and rendered to HTML.")
    push("- `haddock-parse`: `parseString`/`toRegular`/`markup` over real "
         "Haddock markup. Compiles and is compiler-admitted except the "
         "workers below; link-refused because `Data.Text.take`/`span` lower "
         "to the unimplemented foreign op `_hs_text_measure_off`.")
    push("")
    push("## 4. Full pandoc-cli dependency graph audit")
    push("")
    push(f"`pandoc-3.7.0.2` propagates {len(deps)} transitive Haskell "
         "packages (breadth-first walk of every "
         "`nix-support/propagated-build-inputs` file in the Nix store "
         "closure). Classification:")
    push("")
    push("INV-TEST-002: this audit is a static package-graph classification, "
         "not a compilation claim. The 4 packages / 51 modules compiled and "
         "admitted through the actual pipeline are §2 (`xhtml`, "
         "`haddock-library`, `parsec`, `pretty`); the runnable slices "
         "executing real module code are §3. Everything below that is not "
         "in §2/§3 is uncompiled here until its blocker is resolved.")
    push("")
    push("Note: `xhtml`, `parsec`, and `pretty` ship with the oracle GHC "
         "install (implicit GHC-shipped deps, hence absent from pandoc's "
         "propagated list, direct and transitive) and are compiled in this "
         "slice (§2); `haddock-library` is the one overlap between the two "
         "sets. (`pretty-show`/`prettyprinter` below are different packages "
         "from GHC-shipped `pretty`; matched by exact package name.)")
    push("")
    buckets: dict[str, list[str]] = {}
    for dep in deps:
        buckets.setdefault(classification.get(dep, "?"), []).append(dep)
    for status in sorted(buckets):
        push(f"### {status}")
        push("")
        for dep in buckets[status]:
            push(f"- {dep}")
        push("")
    push("Source-availability notes:")
    push("")
    push("- `pandoc-types-1.23.1`, `commonmark-pandoc-0.2.3` exist in "
         "/nix/store only as GHC 9.10.3 build products (`.hi`/`.so`); no "
         "source tarball or `-source` tree is present offline, so "
         "`ghc-jvm-frontend` (GHC 9.14 `.hi`) cannot compile them here. "
         "Vendoring their Hackage sources is the prerequisite slice.")
    push("- No `pandoc`/`commonmark`/`attoparsec`/`aeson` source tarballs "
         "exist in /nix/store (only `.drv` files); same prerequisite.")
    push("- `haddock-library-1.11.0` ships inside the pinned GHC 9.14.1 "
         "source tree and is the only Pandoc-adjacent parser with real "
         "sources offline; its parser runtime needs `_hs_text_measure_off` "
         "/ `_hs_text_memchr` (also load-bearing for `Data.Text` "
         "`take`/`drop`/`span`/`isInfixOf` families JVM-wide).")
    push("- Full `pandoc-cli` additionally needs C/FFI surface "
         "(`zlib`, `libyaml`, `crypton` C+asm, `network` sockets, Lua) "
         "classified under INV-FFI-001/003: each needs an explicit ADR and "
         "bounded proof before it can run on the JVM.")
    push("")
    push("## 5. Reproduce")
    push("")
    push("```")
    push("python3 scripts/eco_pandoc.py --write-report")
    push("python3 -m unittest tests.test_eco_pandoc")
    push("```")
    push("")
    push("All frontend/compiler/JVM children run argv-style, sequentially "
         "(one heavy job), with bounded timeouts and credential-stripped "
         "environments. The retained boot/closure docs are reused read-only.")
    push("")
    push("Determinism: tarball-hosted sources extract to a fixed "
         "content-addressed root and slice sources live in a fixed "
         "digest-addressed root (fresh JSTG documents embed absolute "
         "source directories), globs are `LC_ALL=C` sorted, flags are "
         "fixed, and the report carries tool versions + SHAs instead of "
         "timestamps, so reruns reproduce the documents, the program jar, "
         "and this report byte-for-byte.")
    return "\n".join(lines)


# ---------------------------------------------------------------------------
# Fast `--check` verification mode
# ---------------------------------------------------------------------------
#
# ``python3 scripts/eco_pandoc.py --check`` re-verifies the flagship
# sign-off contract in seconds without the heavyweight unit builds or the
# JVM toolchain: static driver consistency plus the native-oracle legs of
# every slice (all imports are installed in the pinned oracle package db),
# byte-compared against ``CHECK_EXPECTED`` pins. Exit status: 0 clean, 1 on
# any mismatch, 2 when the pinned oracle itself is absent.

#: ``--check`` contract version (bumped only for incompatible check changes).
CHECK_VERSION = 1

#: Slices verified by ``--check`` (every ``SLICES`` entry: each import is
#: oracle-installed, so every native leg finishes in seconds with no home
#: sources and no tarball extraction).
CHECK_SLICES: tuple[str, ...] = (
    "xhtml",
    "haddock-doc",
    "parsec-doc",
    "haddock-parse",
)

CHECK_EXPECTED: dict[str, bytes] = {
    'xhtml': b'<head\n><title\n  >Eco slice</title\n  ></head\n><body\n><h1\n  >Document title</h1\n  ><p\n  >A paragraph with <a href="https://example.com"\n    >a link</a\n    > and emphasis.</p\n  ><ul\n  ><li\n    >item one</li\n    ><li\n    >item <code\n      >two</code\n      ></li\n    ><li\n    >item three</li\n    ></ul\n  ><pre\n  ><code\n    >main = putStrLn &quot;hello&quot;</code\n    ></pre\n  ><table\n  ><tr\n    ><th\n      >name</th\n      ><td\n      >value</td\n      ></tr\n    ></table\n  ></body\n>\n',
    'haddock-doc': b'DocAppend (DocHeader (Header {headerLevel = 1, headerTitle = DocString "Document title"})) (DocAppend (DocParagraph (DocAppend (DocAppend (DocAppend (DocAppend (DocString "A paragraph with ") (DocEmphasis (DocString "emphasis"))) (DocString " and ")) (DocBold (DocString "strength"))) (DocString "."))) (DocAppend (DocUnorderedList [DocString "item one",DocAppend (DocString "item ") (DocMonospaced (DocString "two")),DocString "item three"]) (DocAppend (DocOrderedList [(1,DocString "first"),(2,DocAppend (DocEmphasis (DocString "second")) (DocString " here"))]) (DocAppend (DocDefList [(DocString "term",DocString "definition")]) (DocAppend (DocCodeBlock (DocString "main = putStrLn \\"hello\\"")) (DocAppend (DocTable (Table {tableHeaderRows = [TableRow {tableRowCells = [TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "name"},TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "value"}]}], tableBodyRows = [TableRow {tableRowCells = [TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "a"},TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "b"}]}]})) (DocAppend (DocParagraph (DocHyperlink (Hyperlink {hyperlinkUrl = "https://example.com", hyperlinkLabel = Just (DocString "a link")}))) (DocAppend (DocParagraph (DocIdentifier "map")) (DocAppend (DocWarning (DocString "an old-style warning")) (DocAppend (DocMathInline "E = mc^2") (DocAppend (DocAName "anchor-one") (DocExamples [Example {exampleExpression = "1 + 1", exampleResult = ["2"]}]))))))))))))\n----- plain -----\nDocument titleA paragraph with emphasis and strength.main = putStrLn "hello"a linkmapan old-style warningE = mc^2anchor-one\n----- stats -----\n59\n----- upper -----\nDocAppend (DocHeader (Header {headerLevel = 1, headerTitle = DocString "DOCUMENT TITLE"})) (DocAppend (DocParagraph (DocAppend (DocAppend (DocAppend (DocAppend (DocString "A PARAGRAPH WITH ") (DocEmphasis (DocString "EMPHASIS"))) (DocString " AND ")) (DocBold (DocString "STRENGTH"))) (DocString "."))) (DocAppend (DocUnorderedList [DocString "ITEM ONE",DocAppend (DocString "ITEM ") (DocMonospaced (DocString "TWO")),DocString "ITEM THREE"]) (DocAppend (DocOrderedList [(1,DocString "FIRST"),(2,DocAppend (DocEmphasis (DocString "SECOND")) (DocString " HERE"))]) (DocAppend (DocDefList [(DocString "TERM",DocString "DEFINITION")]) (DocAppend (DocCodeBlock (DocString "MAIN = PUTSTRLN \\"HELLO\\"")) (DocAppend (DocTable (Table {tableHeaderRows = [TableRow {tableRowCells = [TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "NAME"},TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "VALUE"}]}], tableBodyRows = [TableRow {tableRowCells = [TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "A"},TableCell {tableCellColspan = 1, tableCellRowspan = 1, tableCellContents = DocString "B"}]}]})) (DocAppend (DocParagraph (DocHyperlink (Hyperlink {hyperlinkUrl = "https://example.com", hyperlinkLabel = Just (DocString "A LINK")}))) (DocAppend (DocParagraph (DocIdentifier "MAP")) (DocAppend (DocWarning (DocString "AN OLD-STYLE WARNING")) (DocAppend (DocMathInline "E = MC^2") (DocAppend (DocAName "anchor-one") (DocExamples [Example {exampleExpression = "1 + 1", exampleResult = ["2"]}]))))))))))))\n',
    'parsec-doc': b'[Header 1 "Title",Para [Str "Hello ",Emph "world",Str " and ",Code "code",Str " plus ",Link "link" "https://example.com",Str "."],List ["one","two"],CodeBlock "x = 1 "]\n----- html -----\n<h1>Title</h1>\n<p>Hello <em>world</em> and <code>code</code> plus <a href="https://example.com">link</a>.</p>\n<ul><li>one</li><li>two</li></ul>\n<pre>x = 1 </pre>\n',
    'haddock-parse': b'DocAppend (DocString "Hello ") (DocAppend (DocEmphasis (DocString "emphasis")) (DocAppend (DocString " ") (DocAppend (DocBold (DocString "strong")) (DocAppend (DocString " ") (DocAppend (DocIdentifier "code") (DocString ".\\n\\n* item one\\n* item two\\n"))))))\nHello emphasis strong code.\n\n* item one\n* item two\n\n',
}

def check_static_problems() -> list[str]:
    """Static driver-consistency checks; no compiler or JVM needed."""
    problems: list[str] = []
    names = [name for name, _m, _e, _s, _r in SLICES]
    if len(set(names)) != len(names):
        problems.append("SLICES slice names not unique")
    modules = [mod for _n, mod, _e, _s, _r in SLICES]
    if len(set(modules)) != len(modules):
        problems.append("SLICES modules not unique")
    if set(CHECK_SLICES) != set(names):
        problems.append(
            "CHECK_SLICES diverges from SLICES: "
            f"{sorted(set(names) ^ set(CHECK_SLICES))}")
    for name, module, entry, source, _runnable in SLICES:
        if entry != f"{module}.main":
            problems.append(f"slice {name}: entry {entry} != {module}.main")
        if not source.strip():
            problems.append(f"slice {name}: empty source")
    for unit in UNIT_SPECS:
        if not unit.get("targets"):
            problems.append(f"unit {unit.get('unit')}: no targets")
        if not isinstance(unit.get("expected"), int) or unit["expected"] <= 0:
            problems.append(
                f"unit {unit.get('unit')}: bad expected document count")
    if not isinstance(SCHEMA, int) or SCHEMA <= 0:
        problems.append(f"SCHEMA malformed: {SCHEMA!r}")
    if not _TOOL_VERSION_RE.fullmatch(TOOL_VERSION):
        problems.append(f"TOOL_VERSION malformed: {TOOL_VERSION!r}")
    return problems


def run_check() -> int:
    """Fast sign-off verification: static checks + native-oracle legs."""
    if not ORACLE_GHC.is_file():
        print(f"{TOOL}: --check: oracle ghc absent: {ORACLE_GHC}",
              file=sys.stderr)
        return 2
    try:
        proc = subprocess.run(
            [str(ORACLE_GHC), "--version"], capture_output=True, text=True,
            timeout=60, env=child_env())
    except (OSError, subprocess.SubprocessError):
        print(f"{TOOL}: --check: oracle --version failed", file=sys.stderr)
        return 2
    version = (proc.stdout or "") + (proc.stderr or "")
    if "9.14" not in version:
        print(f"{TOOL}: --check: unexpected oracle version: "
              f"{version.strip()}", file=sys.stderr)
        return 1
    problems = check_static_problems()
    if problems:
        for problem in problems:
            print(f"{TOOL}: --check problem: {problem}", file=sys.stderr)
        return 1
    by_name = {name: (mod, src)
               for name, mod, _e, src, _r in SLICES}
    failures = 0
    work = Path(tempfile.mkdtemp(prefix="eco-pandoc-check-"))
    try:
        inv = {"oracle_ghc": str(ORACLE_GHC)}
        for name in CHECK_SLICES:
            module, source = by_name[name]
            expected = CHECK_EXPECTED[name]
            src = work / f"{module}.hs"
            src.write_text(source, encoding="utf-8")
            try:
                native_bin = build_native(inv, module, src, work)
            except StepError as exc:
                print(f"{TOOL}: --check {name}: ORACLE_FAIL {exc}")
                failures += 1
                continue
            try:
                actual = run_native(native_bin, work)
            except StepError as exc:
                print(f"{TOOL}: --check {name}: RUN_FAIL {exc}")
                failures += 1
                continue
            if actual != expected:
                print(f"{TOOL}: --check {name}: MISMATCH "
                      f"({len(actual)} vs {len(expected)} bytes)")
                failures += 1
                continue
            print(f"{TOOL}: --check {name}: MATCH ({len(actual)} bytes)")
    finally:
        shutil.rmtree(work, ignore_errors=True)
    print(f"{TOOL}: --check: {len(CHECK_SLICES) - failures}/"
          f"{len(CHECK_SLICES)} match (check v{CHECK_VERSION})")
    return 1 if failures else 0


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog=TOOL, description=__doc__)
    ap.add_argument("--work-dir", default=None,
                    help="scratch dir (default: fresh mkdtemp)")
    ap.add_argument("--steps", default="discover,extract,compile,validate,admit,slices,audit,report",
                    help="comma-separated subset of steps")
    ap.add_argument("--write-report", action="store_true",
                    help="write docs/reports/ECO-PANDOC.md")
    ap.add_argument("--keep", action="store_true",
                    help="keep the scratch work dir")
    ap.add_argument("--check", action="store_true",
                    help="fast sign-off verification: static checks + "
                    "native-oracle legs of CHECK_SLICES (no unit builds, "
                    "no JVM toolchain); exit 0 clean, 1 mismatch, "
                    "2 missing oracle")
    args = ap.parse_args(argv)
    if args.check:
        signal.signal(signal.SIGTERM, _handle_termination)
        signal.signal(signal.SIGINT, _handle_termination)
        return run_check()
    steps = [s.strip() for s in args.steps.split(",") if s.strip()]
    valid = {"discover", "extract", "compile", "validate", "admit",
             "slices", "audit", "report"}
    unknown = [s for s in steps if s not in valid]
    if unknown:
        print(f"{TOOL}: unknown steps: {','.join(unknown)}", file=sys.stderr)
        return 2
    # Nested children run in their own sessions (invisible to an outer
    # supervisor's process-group kill), so a SIGTERM/SIGINT of this
    # coordinator must also end every tracked child session (exit 143/130).
    signal.signal(signal.SIGTERM, _handle_termination)
    signal.signal(signal.SIGINT, _handle_termination)
    if args.work_dir:
        work = Path(args.work_dir)
        work.mkdir(parents=True, exist_ok=True)
        keep = True
    else:
        work = Path(tempfile.mkdtemp(prefix="eco-pandoc-"))
        keep = args.keep
    try:
        data = run_all(work, steps)
        if "report" in steps:
            report = render_report(data)
            if args.write_report:
                out = ROOT / "docs" / "reports" / "ECO-PANDOC.md"
                out.write_text(report + "\n", encoding="utf-8")
                print(f"{TOOL}: wrote {out}")
            else:
                print(report)
        admission = data.get("admission", {})
        admitted = sum(1 for rec in admission.values()
                       if rec.get("admitted"))
        summary = {
            "units": {u: r["document_count"]
                      for u, r in data.get("units", {}).items()},
            "admission": {
                "compiled": len(admission),
                "admitted": admitted,
                "refused": len(admission) - admitted,
                "refused_modules": sorted(
                    mod for mod, rec in admission.items()
                    if not rec.get("admitted")
                    and rec.get("refused")),
            },
            "slices": {n: {"byte_identical": r.get("byte_identical"),
                           "expected_link": r.get("expected_link"),
                           "note": r.get("note")}
                       for n, r in data.get("slices", {}).items()},
            "jar_sha256": data.get("jar_sha256"),
        }
        print("ECO_SUMMARY_BEGIN")
        print(json.dumps(summary, indent=1, sort_keys=True))
        return 0
    except EnvError as exc:
        print(f"{TOOL}: environment: {exc}", file=sys.stderr)
        return 2
    except StepError as exc:
        print(f"{TOOL}: FAILED: {exc}", file=sys.stderr)
        return 1
    finally:
        if not keep:
            shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
