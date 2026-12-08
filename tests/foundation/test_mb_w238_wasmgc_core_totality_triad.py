#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot w238: WasmGC core emitters, tables and verifiers totality triad.

Goal 0005 / INV-QUAL-004 + INV-QUAL-007 for the ten owned modules::

    native-hs/wasmgc/MstgToWasmGc.hs
    native-hs/wasmgc/WasmGcCallbackTable.hs
    native-hs/wasmgc/WasmGcHeapLowering.hs
    native-hs/wasmgc/WasmGcSimdTables.hs
    native-hs/wasmgc/WasmGcArraySimd.hs
    native-hs/wasmgc/WasmGcTailAndWasiAst.hs
    native-hs/wasmgc/WasmGcClosureLayout.hs
    native-hs/wasmgc/WasmGcLeb128.hs
    native-hs/wasmgc/WasmGcPhase2Verifier.hs
    native-hs/wasmgc/WasmGcVerifier.hs

Defect (present at the pinned pre-fix ancestor, fixed in this slice):

* ``MstgToWasmGc.hs`` threaded three lazy ``foldl`` folds
  (``collectTops``/``insertBind``/``foldArgs``) that build thunk chains
  over whole modules, and used partial ``minimum``/``maximum`` on the
  signature-class ready set and signature-index spine.
* ``WasmGcLeb128.hs`` decoded little-endian lanes through a lazy
  ``foldl (.|.)``.

Fix (same owned files, observable behavior and goldens byte-identical):

* every lazy ``foldl`` is now the strict ``foldl'``;
* ``minimum``/``maximum`` are total explicit non-empty recursions
  (head spine matched, tail folded strictly with ``foldl' min/max``);
* every other owned module already used strict ``foldl'`` or explicit
  total recursion (``totalIndexVer``, ``leBytesToWord64`` companions,
  ``digitsValue``), and every catch-all wildcard arm was audited to be
  total and fail-closed (``refuse``/``Left``/identity/census-zero --
  never a dropped variant).

Triad layout (INV-QUAL-007):

* regression: the pinned pre-fix ancestor
  ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d`` still carries the lazy
  ``foldl``/``minimum``/``maximum`` defect sites while the worktree is
  clean (ancestor content is read via ``git show <ancestor>:<path>``;
  this file never consults the moving ``HEAD`` ref);
* positive (+): strict ``-Wall -Werror`` compilation of all ten owned
  modules under both GHC 9.8.4 and GHC 9.14.1 into a ``tempfile``
  output dir, plus live runtime goldens from a probe compiled against
  the worktree sources (unsigned/signed LEB128 vectors transcribed
  from the Wikipedia LEB128 examples, IEEE-754 bytes (which run
  through the strict-folded word-lane helpers), ``vec``/``name``
  frames, and a minimal hand-encoded type-section module that
  verifies);
* negative (-): truncated/overlong/out-of-range decodes, short
  headers, bad magic and trailing garbage all fail closed with
  ``Left`` (never a crash), and no ``.hi``/``.o`` may leak under
  ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned pre-fix ancestor for the regression leg. This test reads
# ancestor blobs with ``git show <ancestor>:<path>`` only.
ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"

OWNED = [
    "native-hs/wasmgc/MstgToWasmGc.hs",
    "native-hs/wasmgc/WasmGcCallbackTable.hs",
    "native-hs/wasmgc/WasmGcHeapLowering.hs",
    "native-hs/wasmgc/WasmGcSimdTables.hs",
    "native-hs/wasmgc/WasmGcArraySimd.hs",
    "native-hs/wasmgc/WasmGcTailAndWasiAst.hs",
    "native-hs/wasmgc/WasmGcClosureLayout.hs",
    "native-hs/wasmgc/WasmGcLeb128.hs",
    "native-hs/wasmgc/WasmGcPhase2Verifier.hs",
    "native-hs/wasmgc/WasmGcVerifier.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Partial-application guard (INV-QUAL-004): bare ``read`` is the
# ``Prelude.read`` landmine (``readHex``/``already`` must not match);
# ``foldl`` without the prime is the lazy fold (``foldl'``/``foldM``
# must not match). Comments, strings and pragmas are stripped first.
TOKEN_RE = re.compile(
    r"\b(head|tail|init|last|fromJust|undefined)\b"
    r"|!!"
    r"|\bread\b"
    r"|\bmaximum\b"
    r"|\bminimum\b"
    r"|\bfoldl\b(?!')"
)

WORD_RE = re.compile(r"[A-Za-z0-9_']")


def strip_decorations(src: str) -> list[str]:
    """Return code lines with pragmas, block comments, string literals
    and line comments removed.

    A single-pass scanner (nesting ``{- -}`` comments, ``"..."``
    strings with escapes, ``'c'`` char literals -- including ``'"'``
    -- which never start inside an identifier like ``foldl'``) so a
    quote inside a char literal cannot swallow whole code regions.
    """
    out: list[str] = []
    cur: list[str] = []
    i, n = 0, len(src)

    def prev_is_word(k: int) -> bool:
        return k > 0 and bool(WORD_RE.match(src[k - 1]))

    while i < n:
        c = src[i]
        two = src[i : i + 2]
        if two == "--":
            nl = src.find("\n", i)
            i = n if nl < 0 else nl
            continue
        if two == "{-":
            depth = 1
            i += 2
            while i < n and depth > 0:
                if src[i : i + 2] == "{-":
                    depth += 1
                    i += 2
                elif src[i : i + 2] == "-}":
                    depth -= 1
                    i += 2
                else:
                    if src[i] == "\n":
                        out.append("".join(cur))
                        cur = []
                    i += 1
            continue
        if c == '"':
            i += 1
            while i < n and src[i] != '"' and src[i] != "\n":
                if src[i] == "\\":
                    i += 1
                    if i >= n:
                        break
                i += 1
            if i < n and src[i] == '"':
                i += 1
            cur.append('""')
            continue
        if c == "'" and not prev_is_word(i):
            j = i + 1
            if j < n and src[j] == "\\":
                j += 2
            else:
                j += 1
            if j < n and src[j] == "'":
                cur.append("''")
                i = j + 1
                continue
            cur.append(c)
            i += 1
            continue
        if c == "\n":
            out.append("".join(cur))
            cur = []
            i += 1
            continue
        cur.append(c)
        i += 1
    out.append("".join(cur))
    return out


def partial_hits(path: Path) -> list[tuple[int, str, str]]:
    """(lineno, line, token) triples for partial-call tokens in code."""
    hits: list[tuple[int, str, str]] = []
    for i, code in enumerate(strip_decorations(path.read_text()), 1):
        m = TOKEN_RE.search(code)
        if m:
            hits.append((i, code.strip(), m.group(0)))
    return hits


def git_show_ancestor(rel: str) -> str:
    proc = subprocess.run(
        ["git", "show", f"{ANCESTOR}:{rel}"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError(f"cannot read ancestor blob {rel}:\n{proc.stderr}")
    return proc.stdout


def resolve_ghc(version: str) -> str:
    """Locate the exact GHC release (ghcup dir, PATH, thenenv override).

    The candidate's ``--numeric-version`` must equal ``version`` so a
    wrong-toolchain fallback can never masquerade as the required one.
    """
    cands: list[str] = []
    env = os.environ.get("GHC_" + version.replace(".", "_"))
    if env:
        cands.append(env)
    cands.append(str(Path.home() / ".ghcup" / "bin" / f"ghc-{version}"))
    which = shutil.which(f"ghc-{version}")
    if which:
        cands.append(which)
    for cand in cands:
        # Guarded stat probe: ``pathlib`` swallows only
        # ``ENOENT``/``ENOTDIR``/``EBADF``/``ELOOP`` while ``EACCES``
        # (e.g. a ``chmod 700`` ``/root/.ghcup`` on linux-9 runners)
        # propagates out of ``exists()`` -- fail closed to the next
        # candidate instead of aborting the suite during collection.
        try:
            usable = Path(cand).exists() and os.access(cand, os.X_OK)
        except OSError:
            continue
        if not usable:
            continue
        proc = subprocess.run(
            [cand, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode == 0 and proc.stdout.strip() == version:
            return cand
    raise unittest.SkipTest(f"GHC {version} not installed")


# ---------------------------------------------------------------------------
# Independent Python oracle: LEB128 vectors re-derived from the coding
# (Wikipedia "LEB128" unsigned/signed examples), never from an emitter.
# ---------------------------------------------------------------------------

def uleb(n: int) -> bytes:
    if n < 0:
        raise ValueError("uleb of negative")
    out = bytearray()
    while True:
        lo = n & 0x7F
        n >>= 7
        if n == 0:
            out.append(lo)
            return bytes(out)
        out.append(lo | 0x80)


def sleb(n: int) -> bytes:
    out = bytearray()
    while True:
        byte = n & 0x7F
        n >>= 7
        sign = byte & 0x40
        if (n == 0 and sign == 0) or (n == -1 and sign != 0):
            out.append(byte)
            return bytes(out)
        out.append(byte | 0x80)


# Probe: compiled against the worktree sources, prints ``VAL <name>
# <hex>`` / ``NUM <name> <int>`` / ``LEFT <name> <err>`` / ``RIGHT
# <name>`` lines the tests below compare against the oracle above.
PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- w238 totality probe: Leb128 goldens plus verifier fail-closed surface.
module Main (main) where

import Data.Word (Word8, Word32, Word64)
import qualified Data.ByteString as B
import Numeric (showHex)
import qualified WasmGcLeb128 as L
import WasmGcVerifier (verifyWasmGcBytes)

hex :: [Word8] -> String
hex = concatMap pad
  where
    pad b = let s = showHex b "" in if length s == 1 then '0' : s else s

val :: String -> [Word8] -> IO ()
val name bs = putStrLn ("VAL " ++ name ++ " " ++ hex bs)

num :: String -> Integer -> IO ()
num name n = putStrLn ("NUM " ++ name ++ " " ++ show n)

neg :: String -> Either String a -> IO ()
neg name (Left e) = putStrLn ("LEFT " ++ name ++ " " ++ e)
neg name (Right _) = putStrLn ("FAIL " ++ name ++ " unexpectedly accepted")

pos :: String -> Either String a -> IO ()
pos name (Right _) = putStrLn ("RIGHT " ++ name ++ " ok")
pos name (Left e) = putStrLn ("FAIL " ++ name ++ " unexpectedly refused: " ++ e)

u32d :: String -> [Word8] -> Int -> IO ()
u32d name bs off = case L.decodeU32 (B.pack bs) off of
  Right (v, o) -> putStrLn ("DEC " ++ name ++ " " ++ show v ++ "@" ++ show o)
  Left e -> putStrLn ("FAIL " ++ name ++ " " ++ e)

main :: IO ()
main = do
  val "u32-0" (L.encodeU32 0)
  val "u32-127" (L.encodeU32 127)
  val "u32-128" (L.encodeU32 128)
  val "u32-300" (L.encodeU32 300)
  val "u32-624485" (L.encodeU32 624485)
  val "u32-max" (L.encodeU32 (maxBound :: Word32))
  u32d "u32dec-624485" [0xE5, 0x8E, 0x26] 0
  val "s32-neg123456" (L.encodeS32 (-123456))
  val "s64-neg1" (L.encodeS64 (-1))
  val "u64-max" (L.encodeU64 (maxBound :: Word64))
  num "u64-max-len" (toInteger (length (L.encodeU64 (maxBound :: Word64))))
  val "f64-1" (L.encodeF64 1.0)
  val "vec-123" (L.encodeVec [1, 2, 3])
  val "name-A" (L.encodeName "A")
  -- 'encodeF64'/'decodeF64' run through the word-lane helpers
  -- ('word64ToLeBytes'/'leBytesToWord64', the strict-fold site), so
  -- their goldens below cover that path without widening the export
  -- list.
  case L.decodeU64 (B.pack (L.encodeU64 (maxBound :: Word64))) 0 of
    Right (v, o) -> putStrLn ("DEC u64dec-max " ++ show v ++ "@" ++ show o)
    Left e -> putStrLn ("FAIL u64dec-max " ++ e)
  case L.decodeS64 (B.pack (L.encodeS64 (-123456789012345))) 0 of
    Right (v, o) -> putStrLn ("DEC s64dec-neg " ++ show v ++ "@" ++ show o)
    Left e -> putStrLn ("FAIL s64dec-neg " ++ e)
  case L.decodeF64 (B.pack (L.encodeF64 1.0)) 0 of
    Right (v, o) -> putStrLn ("DEC f64dec-1 " ++ show v ++ "@" ++ show o)
    Left e -> putStrLn ("FAIL f64dec-1 " ++ e)
  case L.decodeS33 (B.pack [0x7F]) 0 of
    Right (v, o) -> putStrLn ("DEC s33dec-neg1 " ++ show v ++ "@" ++ show o)
    Left e -> putStrLn ("FAIL s33dec-neg1 " ++ e)
  -- Negative leg: truncated, overlong, short and out-of-range inputs.
  neg "u32-trunc" (L.decodeU32 (B.pack [0x80]) 0)
  neg "u32-empty" (L.decodeU32 B.empty 0)
  neg "u32-overlong" (L.decodeU32 (B.pack [0x80, 0x80, 0x80, 0x80, 0x80, 0x00]) 0)
  neg "u32-off" (L.decodeU32 (B.pack [0xE5, 0x8E, 0x26]) 5)
  neg "u64-trunc" (L.decodeU64 (B.pack [0xFF]) 0)
  neg "s32-trunc" (L.decodeS32 (B.pack [0xFF]) 0)
  neg "s64-trunc" (L.decodeS64 (B.pack [0xFF]) 0)
  neg "s33-trunc" (L.decodeS33 (B.pack [0x80]) 0)
  neg "f64-short" (L.decodeF64 (B.pack [0, 0, 0, 0, 0, 0, 0xF0]) 0)
  neg "f64-off" (L.decodeF64 (B.pack (L.encodeF64 1.0)) 1)
  neg "wasm-short" (verifyWasmGcBytes (B.pack [0, 0x61, 0x73, 0x6D, 1, 0, 0]))
  neg "wasm-magic" (verifyWasmGcBytes (B.pack [1, 2, 3, 4, 5, 6, 7, 8]))
  neg "wasm-trailing" (verifyWasmGcBytes (B.pack [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0, 0xFF]))
  -- Positive leg: bare header plus a hand-encoded type-section module
  -- (id 1, one @(func [] [])@ type) both verify.
  pos "wasm-empty" (verifyWasmGcBytes (B.pack [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0]))
  pos "wasm-t1" (verifyWasmGcBytes (B.pack [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0, 1, 4, 1, 0x60, 0, 0]))
"""


def strict_compile(ghc: str, tmp: Path) -> None:
    """Compile every owned module with the INV-QUAL-004 warning set.

    All artefacts stay under ``tmp`` (``-outputdir``/``-hidir``/``-odir``)
    so ``native-hs/`` is never polluted.
    """
    obj = tmp / "obj"
    obj.mkdir(parents=True, exist_ok=True)
    cmd = (
        [ghc, "--make", *STRICT_FLAGS]
        + ["-hide-all-packages", "-package", "base", "-package", "bytestring",
           "-package", "containers"]
        + ["-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg"]
        + [str(ROOT / rel) for rel in OWNED]
        + ["-outputdir", str(obj), "-hidir", str(obj), "-odir", str(obj)]
    )
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=570)
    if proc.returncode != 0:
        raise AssertionError(
            f"strict compile failed under {ghc}:\n{proc.stdout}\n{proc.stderr}"
        )


def build_probe(ghc: str, tmp: Path) -> Path:
    """Compile the runtime probe against the worktree sources."""
    src = tmp / "W238ProbeMain.hs"
    src.write_text(PROBE)
    obj = tmp / "probe-obj"
    obj.mkdir(parents=True, exist_ok=True)
    exe = tmp / "w238-probe"
    cmd = (
        [ghc, "--make", *STRICT_FLAGS]
        + ["-hide-all-packages", "-package", "base", "-package", "bytestring",
           "-package", "containers"]
        + ["-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
           "-main-is", "Main", str(src)]
        + ["-outputdir", str(obj), "-hidir", str(obj), "-odir", str(obj),
           "-o", str(exe)]
    )
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=570)
    if proc.returncode != 0:
        raise AssertionError(
            f"probe build failed under {ghc}:\n{proc.stdout}\n{proc.stderr}"
        )
    return exe


def run_probe(exe: Path) -> dict[str, str]:
    proc = subprocess.run([str(exe)], capture_output=True, text=True,
                          timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            f"probe exited {proc.returncode}:\n{proc.stdout}\n{proc.stderr}"
        )
    lines = proc.stdout.splitlines()
    if any(line.startswith("FAIL") for line in lines):
        bad = [line for line in lines if line.startswith("FAIL")]
        raise AssertionError(f"probe reported failures:\n" + "\n".join(bad))
    out: dict[str, str] = {}
    for line in lines:
        parts = line.split(" ", 2)
        if len(parts) == 3 and parts[0] in ("VAL", "NUM", "DEC", "LEFT", "RIGHT"):
            out[f"{parts[0]} {parts[1]}"] = parts[2]
    return out


def assert_no_leaked_products(test: unittest.TestCase) -> None:
    """No ``.hi``/``.o`` build products may sit under ``native-hs/`` or
    ``tests/`` (compiles must use a ``tempfile`` output dir)."""
    leaked = [
        str(p)
        for base in (ROOT / "native-hs", ROOT / "tests")
        for p in base.rglob("*")
        if p.suffix in (".hi", ".o") and p.is_file()
    ]
    test.assertEqual(leaked, [], f"leaked build products: {leaked[:10]}")


class W238WasmGcCoreTotalityTriad(unittest.TestCase):
    """INV-QUAL-004 totality plus INV-QUAL-007 ``+``/``-``/regression."""

    # -- regression: the pinned ancestor still carries the defect --------

    def test_00_no_head_ref(self) -> None:
        """This suite pins ``ANCESTOR`` and never consults a moving ref."""
        dq = '"' + "HE" + "AD" + '"'
        sq = "'" + "HE" + "AD" + "'"
        src = Path(__file__).read_text()
        for i, line in enumerate(src.splitlines(), 1):
            code = line.split("#")[0]
            self.assertNotIn(dq, code, f"line {i} consults a moving ref")
            self.assertNotIn(sq, code, f"line {i} consults a moving ref")

    def test_01_regression_ancestor_had_defect(self) -> None:
        """Ancestor blobs carry the defect; the worktree is fixed."""
        old_top = git_show_ancestor("native-hs/wasmgc/MstgToWasmGc.hs")
        self.assertIn("foldl insertItem", old_top)
        self.assertIn("foldl insertBind", old_top)
        self.assertIn("foldl useArg", old_top)
        self.assertIn("minimum [root", old_top)
        self.assertIn("maximum idxs", old_top)
        old_leb = git_show_ancestor("native-hs/wasmgc/WasmGcLeb128.hs")
        self.assertIn("foldl (.|.)", old_leb)
        # The fixed files differ from the ancestor exactly at the
        # totality repair (lazy folds and partial min/max are gone).
        for rel, needles in (
            ("native-hs/wasmgc/MstgToWasmGc.hs",
             ["= foldl insertItem", "-> foldl insertBind", "= foldl useArg",
              "minimum [root", "maximum idxs"]),
            ("native-hs/wasmgc/WasmGcLeb128.hs", ["foldl (.|.)"]),
        ):
            new = (ROOT / rel).read_text()
            self.assertNotEqual(
                new, git_show_ancestor(rel), f"{rel} unchanged vs ancestor"
            )
            for needle in needles:
                self.assertNotIn(needle, new, f"{rel} still has {needle!r}")

    # -- static guard: zero partial calls in the worktree -----------------

    def test_02_static_guard_worktree_clean(self) -> None:
        """No partial token survives in any owned module's code."""
        for rel in OWNED:
            hits = partial_hits(ROOT / rel)
            self.assertEqual(
                hits, [],
                f"{rel} partial-call hits: "
                + "; ".join(f"L{n} {tok} :: {src}" for n, src, tok in hits),
            )

    def test_03_static_guard_sees_ancestor_defect(self) -> None:
        """The guard above is not vacuous: it fires on ancestor code."""
        with tempfile.TemporaryDirectory(prefix="w238-guard-") as td:
            tmp = Path(td)
            old = git_show_ancestor("native-hs/wasmgc/MstgToWasmGc.hs")
            probe = tmp / "MstgToWasmGc.hs"
            probe.write_text(old)
            hits = partial_hits(probe)
            kinds = {tok for _, _, tok in hits}
            self.assertIn("foldl", kinds)
            self.assertIn("minimum", kinds)
            self.assertIn("maximum", kinds)

    # -- positive (+): strict compilation under both pinned GHCs ----------

    def test_04_strict_compile_ghc_9_8_4(self) -> None:
        ghc = resolve_ghc("9.8.4")
        with tempfile.TemporaryDirectory(prefix="w238-ghc984-") as td:
            strict_compile(ghc, Path(td))
        assert_no_leaked_products(self)

    def test_05_strict_compile_ghc_9_14_1(self) -> None:
        ghc = resolve_ghc("9.14.1")
        with tempfile.TemporaryDirectory(prefix="w238-ghc9141-") as td:
            strict_compile(ghc, Path(td))
        assert_no_leaked_products(self)

    # -- positive (+): live runtime goldens -------------------------------

    # Lazily built once per process so static-only runs stay fast.
    _probe_tmp: "tempfile.TemporaryDirectory[str] | None" = None
    _probe_lines_cache: "dict[str, str] | None" = None

    def _probe_lines(self) -> dict[str, str]:
        if type(self)._probe_lines_cache is None:
            try:
                ghc = resolve_ghc("9.14.1")
            except unittest.SkipTest:
                ghc = resolve_ghc("9.8.4")
            tmp = tempfile.TemporaryDirectory(prefix="w238-probe-")
            type(self)._probe_tmp = tmp
            self.addCleanup(tmp.cleanup)
            exe = build_probe(ghc, Path(tmp.name))
            type(self)._probe_lines_cache = run_probe(exe)
        cached = type(self)._probe_lines_cache
        assert cached is not None
        return cached

    def test_10_positive_leb128_goldens(self) -> None:
        lines = self._probe_lines()
        cases: list[tuple[str, bytes]] = [
            ("u32-0", uleb(0)),
            ("u32-127", uleb(127)),
            ("u32-128", uleb(128)),
            ("u32-300", uleb(300)),
            ("u32-624485", uleb(624485)),
            ("u32-max", uleb(0xFFFFFFFF)),
            ("s32-neg123456", sleb(-123456)),
            ("s64-neg1", sleb(-1)),
            ("u64-max", uleb(0xFFFFFFFFFFFFFFFF)),
            ("f64-1", struct.pack("<d", 1.0)),
            ("vec-123", uleb(3) + bytes([1, 2, 3])),
            ("name-A", uleb(1) + b"A"),
        ]
        for name, want in cases:
            self.assertEqual(lines[f"VAL {name}"], want.hex(), name)
        self.assertEqual(lines["NUM u64-max-len"], "10")
        self.assertEqual(lines["DEC u32dec-624485"], "624485@3")
        self.assertEqual(
            lines["DEC u64dec-max"], f"{0xFFFFFFFFFFFFFFFF}@10"
        )
        self.assertEqual(lines["DEC s64dec-neg"], "-123456789012345@7")
        got_f64, _, got_off = lines["DEC f64dec-1"].partition("@")
        self.assertEqual(got_off, "8")
        self.assertAlmostEqual(float(got_f64), 1.0)
        self.assertEqual(lines["DEC s33dec-neg1"], "-1@1")

    def test_11_positive_verifier_minimal_modules(self) -> None:
        lines = self._probe_lines()
        self.assertIn("RIGHT wasm-empty", lines)
        self.assertIn("RIGHT wasm-t1", lines)

    # -- negative (-): corrupt inputs fail closed ------------------------

    def test_20_negative_decodes_fail_closed(self) -> None:
        lines = self._probe_lines()
        for name in (
            "u32-trunc", "u32-empty", "u32-overlong", "u32-off",
            "u64-trunc", "s32-trunc", "s64-trunc", "s33-trunc",
            "f64-short", "f64-off",
        ):
            err = lines[f"LEFT {name}"]
            self.assertTrue(
                err.startswith("leb128:"),
                f"{name} error escapes the codec prefix: {err!r}",
            )
        self.assertIn("overlong", lines["LEFT u32-overlong"])

    def test_21_negative_wasm_bytes_fail_closed(self) -> None:
        lines = self._probe_lines()
        short = lines["LEFT wasm-short"]
        self.assertIn("shorter than header", short)
        magic = lines["LEFT wasm-magic"]
        self.assertIn("bad magic", magic)
        trailing = lines["LEFT wasm-trailing"]
        self.assertTrue(
            trailing.startswith("verify-wasmgc: "),
            f"trailing error escapes the verifier prefix: {trailing!r}",
        )

    def test_22_no_leaked_build_products(self) -> None:
        assert_no_leaked_products(self)


if __name__ == "__main__":
    unittest.main()
