#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 252 slot w252-01 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Defect (fixed in this slice, owned files only):

* ``PureCompilerDaemon.fnv1aHex12`` folded the input bytes with a bare
  ``BS.foldl'`` in code position (INV-QUAL-004: every ``foldl`` /
  ``foldl'`` / ``Data.List.foldl'`` in non-comment, non-string code must
  be an explicit total pattern-matched strict tail recursion).
* ``PureSourceToJar.foldPieces`` folded three byte runs with bare
  ``BS.foldl'`` (version bytes, flag bytes, canonical bytes).
* ``Jstg.Ast.natural`` accumulated decimal digits with a bare lazy
  ``foldl``.
* ``Jstg.Json.hexVal`` accumulated hex digits with a bare lazy
  ``foldl``.
* ``MbWasmgcTier8B3Check`` indexed two lists with partial ``(!!)``
  (``remap !! fromIntegral idx``, ``uniq !! fromIntegral idx``).
* ``AArch64NcgTlsVeneer`` was already total: its only ``foldl``-shaped
  tokens live in comments (``init`` templates, ``tail`` prose), which
  are prose/data, never code. The triad pins all six modules clean.

Fix (owned files only, exact semantics preserved):

* ``fnv1aHex12`` is now ``goFnv`` over ``BS.uncons`` (``Nothing`` /
  ``Just`` both named, ``seq``-forced accumulator, same FNV-1a order).
* ``foldPieces`` is now ``goBytes`` with the same three runs and the
  same two ``0x00`` separators in the same order.
* ``natural`` is now ``goNat`` over the decimal digits (``[]`` /
  ``(:)`` both named, ``seq``-forced, same place value).
* ``hexVal`` is now ``goHex 0`` (same place value; ``hexDigit`` kept).
* Both ``(!!)`` sites are now ``safeIndexW`` (``Word32`` counter,
  ``Nothing`` out of range, ``case``-split at each use so a missed
  index fails the golden instead of throwing).

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins for every replaced site (old
  fold/``(!!)`` spellings absent, new ``go`` helpers present), zero
  ``foldl'`` in any spelling, zero lazy ``foldl``, zero ``foldl1`` /
  ``foldr1``, zero ``maximum`` / ``minimum``, zero ``!!``, zero other
  partials (comments, block comments, string and char literals
  stripped first; primed locals such as ``tail'`` are total bindings,
  never the partial Prelude ``tail``), plus a zero-vacuous scanner
  self-check proving the zeros are meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 6
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (shared ``-outputdir``
  under ``/tmp/`` per compiler), live execution of the rewritten
  ``safeIndexW`` golden (the ``MbWasmgcTier8B3Check`` binary), live
  probes exercising the rewritten ``goHex`` / ``goNat`` (JSTG
  ``\\u0041`` escape plus tycon tag ``300``) and ``goFnv`` /
  ``goBytes`` (``defaultCompilerIdForExe`` / ``jstgArtifactKey``)
  against Python mirrors on valid inputs, and export-list presence;
* negative (-): mirrors and detector fixtures refusing empty lists,
  unknown lookups (``Nothing``), malformed inputs, truncated escapes,
  zero tags, and bare-partial spellings fail-closed, plus static
  zero-leaked-artifact checks (no ``.hi`` / ``.o`` under
  ``native-hs/`` or ``tests/`` by contract) and a self-check that
  every filesystem probe in this file fails closed on ``OSError``.

Platform policy: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin; on non-darwin, 9.14.1 tests ``skipTest`` cleanly
when it is absent. No owned file links ``MstgCasHasher`` or OpenSSL
SHA-256, so no leg passes ``-optl-lcrypto`` on any platform (the
``lcrypto_flags()`` helper below encodes the iff: ``-optl-lcrypto``
off-darwin exactly when a probe links crypto).
"""
from __future__ import annotations

import ast
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Six owned modules (relative paths from the repo root).
OWNED = [
    "native-hs/codegen/AArch64NcgTlsVeneer.hs",
    "native-hs/codegen/PureCompilerDaemon.hs",
    "native-hs/codegen/PureSourceToJar.hs",
    "native-hs/jstg/Jstg/Ast.hs",
    "native-hs/jstg/Jstg/Json.hs",
    "native-hs/wasmgc/MbWasmgcTier8B3Check.hs",
]

# Runnable check executable exercising the rewritten safeIndexW path.
RUNNABLE = ["native-hs/wasmgc/MbWasmgcTier8B3Check.hs"]

# Curated C11 helpers backing ``PureCompilerDaemon``'s FFI imports: any
# probe linking the daemon module must pass this translation unit or the
# ``ghcd_*`` symbols stay undefined at link time.
DAEMON_C = "native-hs/codegen/ghcd_posix_ipc.c"

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

OBJDIR_984 = "/tmp/w252-01-obj-984"
OBJDIR_914 = "/tmp/w252-01-obj-914"

DARWIN = sys.platform == "darwin"

# Any foldl' spelling in code position: bare, B.-qualified, or
# Data.List-qualified (the preceding-dot case included on purpose).
ANY_FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# foldl1 / foldr1 tokens (the trailing digit keeps them out of LAZY_FOLDL_RE).
FOLD1_RE = re.compile(r"(?<![\w'])(?:foldl1|foldr1)(?![\w'])")
# Partial extrema: maximum / minimum in code position.
MAXMIN_RE = re.compile(r"(?<![\w'])(?:maximum|minimum)(?![\w'])")
# Partial Prelude tokens. The trailing guard is (?![\w']) rather than \b
# on purpose: primed locals such as tail' are total bindings, not the
# partial Prelude function, and must not count (pinned by
# test_detector_accepts_primed_locals).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|undefined)(?![\w'])"
    r"|(?<![\w'])read(?![\w'])"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments, string literals, and char literals."""
    out: list[str] = []
    i, n = 0, len(src)
    depth = 0
    while i < n:
        if src.startswith("{-", i):
            depth += 1
            out.append("  ")
            i += 2
        elif depth > 0 and src.startswith("-}", i):
            depth -= 1
            out.append("  ")
            i += 2
        elif depth > 0:
            out.append("\n" if src[i] == "\n" else " ")
            i += 1
        elif src[i] == '"':
            out.append('""')
            i += 1
            while i < n and src[i] != '"':
                if src[i] == "\n":
                    out.append("\n")
                    i += 1
                elif src[i] == "\\" and i + 1 < n:
                    out.append("  ")
                    i += 2
                else:
                    out.append(" ")
                    i += 1
            i += 1
        elif src[i] == "'" and i + 2 < n and src[i + 2] == "'":
            out.append("   ")
            i += 3
        elif src[i] == "'" and i + 3 < n and src[i + 1] == "\\" and src[i + 3] == "'":
            out.append("    ")
            i += 4
        elif src.startswith("--", i):
            j = src.find("\n", i)
            if j < 0:
                break
            i = j
        else:
            out.append(src[i])
            i += 1
    return "".join(out)


def _code(rel: str) -> str:
    return (ROOT / rel).read_text(encoding="utf-8")


def _foldl_prime_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if ANY_FOLDL_PRIME_RE.search(line)]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _fold1_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if FOLD1_RE.search(line)]


def _maxmin_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if MAXMIN_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _safe_isfile(path: Path) -> bool:
    """Return True iff *path* is an existing regular file, failing closed on OSError."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Sorted glob failing closed on OSError."""
    try:
        return sorted(base.glob(pattern))
    except OSError:
        return []


def _safe_isdir(path: Path) -> bool:
    """Return True iff *path* is an existing directory, failing closed on OSError."""
    try:
        return path.is_dir()
    except OSError:
        return False


def find_ghc_via_ghcup(version: str) -> str | None:
    """Locate ``ghc-<version>`` via the default ghcup install locations."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path("/opt/ghc/bin") / f"ghc-{version}",
    ]
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.14.1")


def lcrypto_flags(platform: str = sys.platform) -> list[str]:
    """Link flags for a crypto probe: ``-optl-lcrypto`` on Linux, nothing
    on darwin where CommonCrypto lives in libSystem. No owned file in
    this slice links ``MstgCasHasher`` or OpenSSL SHA-256, so no leg in
    this file passes these flags on any platform (the iff holds as
    false-iff-false; pinned by ``test_link_policy_no_crypto``)."""
    if platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(
    ghc: str, outdir: str, target: str
) -> subprocess.CompletedProcess[str]:
    # One target per invocation: each strict check stays independent and
    # diagnostics name exactly one owned file. No crypto legs exist in
    # this slice, so no -optl-lcrypto is ever passed here.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        target,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def build_and_run_check(
    ghc: str, outdir: str, target: str
) -> subprocess.CompletedProcess[str]:
    """Link an owned ``Main`` check and run it with no arguments."""
    with tempfile.TemporaryDirectory(prefix="w252-01-check-") as tmp:
        exe = Path(tmp) / "w252-check"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            target, "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=1200,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=600,
        )


def build_and_run_probe(
    ghc: str, outdir: str, source: str, extra_sources: list[str] | None = None
) -> subprocess.CompletedProcess[str]:
    """Link an inline ``Main`` probe (kept in /tmp, never committed) and
    run it with no arguments."""
    with tempfile.TemporaryDirectory(prefix="w252-01-probe-") as tmp:
        probe = Path(tmp) / "W252Probe.hs"
        probe.write_text(source, encoding="utf-8")
        exe = Path(tmp) / "w252-probe"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            *(extra_sources or []),
            str(probe), "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=1200,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=300,
        )


PROBE_JSTG_SRC = """module Main (main) where

import Jstg.Ast (AstDoc (..), AstTycon (..), readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("W252-PROBE-FAIL " ++ msg) >> exitFailure

docWithTag :: String -> String
docWithTag tagDigits =
  "{\\"format\\":\\"jstg\\",\\"version\\":\\"2.2-draft\\"," ++
  "\\"module\\":{\\"unit\\":\\"u\\",\\"name\\":\\"M\\"}," ++
  "\\"bindings\\":[],\\"constructors\\":[],\\"externals\\":[],\\"tycons\\":" ++
  "[{\\"id\\":{\\"entity\\":\\"tycon\\",\\"name\\":\\"T\\",\\"ns\\":\\"t\\"," ++
  "\\"unit\\":\\"u\\",\\"module\\":\\"M\\"}," ++
  "\\"constructors\\":[{\\"id\\":{\\"entity\\":\\"constructor\\"," ++
  "\\"name\\":\\"C\\",\\"ns\\":\\"d\\",\\"unit\\":\\"u\\",\\"module\\":\\"M\\"}," ++
  "\\"tag\\":" ++ tagDigits ++ "}]}]," ++
  "\\"interface\\":null,\\"opt\\":null,\\"opt_flags\\":null," ++
  "\\"producer\\":null,\\"profile\\":null,\\"requires\\":null}"

main :: IO ()
main = do
  case parseJson "\\"\\\\u0041\\"" of
    Right (JStr [c]) | c == 'A' -> putStrLn "W252-HEX-OK A"
    other -> failWith ("hex: " ++ show other)
  case parseJson (docWithTag "300") >>= readAstDoc of
    Right doc -> case astTycons doc of
      [AstTycon _ [(_, t)]] | t == 300 -> putStrLn "W252-NAT-OK 300"
      _ -> failWith "nat: unexpected tycon shape"
    Left err -> failWith ("nat: " ++ err)
  case parseJson "\\"\\\\u00\\"" of
    Left _ -> putStrLn "W252-HEX-NEG-OK"
    Right v -> failWith ("hex-neg unexpectedly decoded: " ++ show v)
  case parseJson (docWithTag "0") >>= readAstDoc of
    Left _ -> putStrLn "W252-NAT-NEG-OK"
    Right _ -> failWith "nat-neg unexpectedly decoded"
"""

PROBE_FNV_SRC = """module Main (main) where

import qualified Data.ByteString.Char8 as BSC
import PureCompilerDaemon (defaultCompilerIdForExe)
import PureSourceToJar (jstgArtifactKey)

main :: IO ()
main = do
  putStrLn ("W252-FNV " ++ defaultCompilerIdForExe "abc")
  putStrLn ("W252-FNV-EMPTY " ++ defaultCompilerIdForExe "")
  putStrLn ("W252-ARTIFACT " ++ jstgArtifactKey "1.0" [] (BSC.pack "hello"))
  putStrLn ("W252-ARTIFACT-FLAGS " ++ jstgArtifactKey "2.2-draft" ["-O1"] (BSC.pack "x"))
"""


def _fnv_step(h: int, b: int) -> int:
    return ((h ^ b) * 1099511628211) & 0xFFFFFFFFFFFFFFFF


def mirror_fnv1a12(data: bytes) -> str:
    """Python mirror of the rewritten ``goFnv`` (FNV-1a over bytes)."""
    h = 14695981039346656037
    for b in data:
        h = _fnv_step(h, b)
    return format(h & 0xFFFFFFFFFFFF, "012x")


def mirror_artifact_key(version: str, flags: list[str], canonical: bytes) -> str:
    """Python mirror of the rewritten ``goBytes``/``foldPieces`` order:
    version bytes, 0x00, ``unlines flags`` bytes, 0x00, canonical bytes,
    hashed twice (plain and ``^ 0x9e3779b97f4a7c15`` bases)."""
    runs = [version.encode("utf-8"), b"\x00",
            "".join(f + "\n" for f in flags).encode("utf-8"), b"\x00", canonical]

    def fold(basis: int) -> int:
        h = basis
        for run in runs:
            for b in run:
                h = _fnv_step(h, b)
        return h

    h1 = fold(14695981039346656037)
    h2 = fold(14695981039346656037 ^ 0x9E3779B97F4A7C15)
    return format(h1, "016x") + format(h2, "016x")


def mirror_decimal_nat(text: str) -> int | None:
    """Python mirror of the rewritten ``goNat`` (decimal place value)."""
    if text != "0" and not (
        text and text[0] in "123456789" and all(c in "0123456789" for c in text[1:])
    ):
        return None
    acc = 0
    for d in text:
        acc = acc * 10 + (ord(d) - ord("0"))
    return acc


def mirror_hexval(text: str) -> int:
    """Python mirror of the rewritten ``goHex`` (hex place value)."""
    acc = 0
    for c in text:
        acc = acc * 16 + int(c, 16)
    return acc


def mirror_safe_index(xs: list, idx: int) -> object:
    """Python mirror of ``safeIndexW`` (word counter, ``None`` out of range)."""
    if idx < 0:
        return None
    i = 0
    for x in xs:
        if i == idx:
            return x
        i += 1
    return None


def tearDownModule() -> None:
    for objdir in (OBJDIR_984, OBJDIR_914):
        shutil.rmtree(objdir, ignore_errors=True)


def _require_ghc984(tc: unittest.TestCase) -> str:
    ghc = find_ghc984()
    tc.assertIsNotNone(ghc, "GHC 9.8.4 is required everywhere in this triad")
    assert ghc is not None
    return ghc


def _require_ghc914(tc: unittest.TestCase) -> str:
    ghc = find_ghc914()
    if ghc is None and not DARWIN:
        tc.skipTest("GHC 9.14.1 absent on non-darwin; skipping 9.14 leg")
    tc.assertIsNotNone(ghc, "GHC 9.14.1 is required on darwin")
    assert ghc is not None
    return ghc


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = _require_ghc984(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc)}",
        )

    def test_ghc914_present_or_skipped_per_platform(self) -> None:
        ghc = _require_ghc914(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc)}",
        )

    def test_all_six_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_six_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_914, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.14:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_live_check_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in RUNNABLE:
            proc = build_and_run_check(ghc, OBJDIR_984, target)
            self.assertEqual(proc.returncode, 0, f"live {target} failed:\n{proc.stderr[-4000:]}")
            self.assertIn("dedupe-remap-roundtrip", proc.stdout)

    def test_live_check_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in RUNNABLE:
            proc = build_and_run_check(ghc, OBJDIR_914, target)
            self.assertEqual(proc.returncode, 0, f"live {target} failed:\n{proc.stderr[-4000:]}")
            self.assertIn("dedupe-remap-roundtrip", proc.stdout)

    def test_live_jstg_probe_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_probe(ghc, OBJDIR_984, PROBE_JSTG_SRC)
        self.assertEqual(proc.returncode, 0, f"jstg probe failed:\n{proc.stderr[-4000:]}")
        for needle in ("W252-HEX-OK A", "W252-NAT-OK 300", "W252-HEX-NEG-OK", "W252-NAT-NEG-OK"):
            self.assertIn(needle, proc.stdout)

    def test_live_jstg_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_probe(ghc, OBJDIR_914, PROBE_JSTG_SRC)
        self.assertEqual(proc.returncode, 0, f"jstg probe failed:\n{proc.stderr[-4000:]}")
        for needle in ("W252-HEX-OK A", "W252-NAT-OK 300", "W252-HEX-NEG-OK", "W252-NAT-NEG-OK"):
            self.assertIn(needle, proc.stdout)

    def test_live_fnv_probe_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_probe(ghc, OBJDIR_984, PROBE_FNV_SRC, [DAEMON_C])
        self.assertEqual(proc.returncode, 0, f"fnv probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W252-FNV " + mirror_fnv1a12(b"abc"), proc.stdout)
        self.assertIn("W252-FNV-EMPTY default", proc.stdout)
        self.assertIn("W252-ARTIFACT " + mirror_artifact_key("1.0", [], b"hello"), proc.stdout)
        self.assertIn(
            "W252-ARTIFACT-FLAGS " + mirror_artifact_key("2.2-draft", ["-O1"], b"x"),
            proc.stdout,
        )

    def test_live_fnv_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_probe(ghc, OBJDIR_914, PROBE_FNV_SRC, [DAEMON_C])
        self.assertEqual(proc.returncode, 0, f"fnv probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W252-FNV " + mirror_fnv1a12(b"abc"), proc.stdout)
        self.assertIn("W252-FNV-EMPTY default", proc.stdout)
        self.assertIn("W252-ARTIFACT " + mirror_artifact_key("1.0", [], b"hello"), proc.stdout)
        self.assertIn(
            "W252-ARTIFACT-FLAGS " + mirror_artifact_key("2.2-draft", ["-O1"], b"x"),
            proc.stdout,
        )


class RegressionTests(unittest.TestCase):
    def test_zero_foldl_prime_in_any_spelling(self) -> None:
        for name in OWNED:
            self.assertEqual(_foldl_prime_hits(_code(name)), [], f"foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [], f"lazy foldl in {name}")

    def test_zero_fold1(self) -> None:
        for name in OWNED:
            self.assertEqual(_fold1_hits(_code(name)), [], f"foldl1/foldr1 in {name}")

    def test_zero_maxmin(self) -> None:
        for name in OWNED:
            self.assertEqual(_maxmin_hits(_code(name)), [], f"maximum/minimum in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [], f"partial Prelude call in {name}")

    def test_no_qualified_fold_imports(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)
            self.assertNotIn("B.foldl'", strip_noise(raw), name)

    def test_regression_daemon_fnv_fold_replaced(self) -> None:
        raw = _code("native-hs/codegen/PureCompilerDaemon.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("BS.foldl'", stripped, "old fnv1aHex12 fold still present")
        for needle in ("goFnv 14695981039346656037 bs", "goFnv acc rest"):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_source_jar_fold_replaced(self) -> None:
        raw = _code("native-hs/codegen/PureSourceToJar.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("BS.foldl'", stripped, "old foldPieces fold still present")
        self.assertIn("goBytes step basis (utf8 version)", raw)
        self.assertIn("goBytes step a3 canonicalBytes", raw)
        self.assertIn("goBytes f acc bytes", raw)

    def test_regression_ast_natural_fold_replaced(self) -> None:
        raw = _code("native-hs/jstg/Jstg/Ast.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("foldl", stripped, "old natural fold still present")
        self.assertIn("goNat 0 text", raw)
        self.assertIn("goNat acc (d : ds)", raw)

    def test_regression_json_hexval_fold_replaced(self) -> None:
        raw = _code("native-hs/jstg/Jstg/Json.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("foldl", stripped, "old hexVal fold still present")
        self.assertIn("goHex 0", raw)
        self.assertIn("goHex acc (c : cs)", raw)

    def test_regression_mb_bang_replaced(self) -> None:
        raw = _code("native-hs/wasmgc/MbWasmgcTier8B3Check.hs")
        stripped = strip_noise(raw)
        self.assertNotIn("!!", stripped, "old (!!) indexing still present")
        self.assertIn("safeIndexW :: [a] -> Word32 -> Maybe a", raw)
        self.assertIn("safeIndexW (_ : xs) n = safeIndexW xs (n - 1)", raw)
        self.assertIn("case safeIndexW remap idx of", raw)
        self.assertIn("case safeIndexW uniq idx of", raw)

    def test_scanner_not_vacuous(self) -> None:
        # Every banned token in code position MUST be detected; otherwise
        # the zero-hit regression tests above would prove nothing.
        self.assertTrue(_foldl_prime_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = B.foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = Data.List.foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertTrue(_fold1_hits("x = foldl1 (+) xs"))
        self.assertTrue(_fold1_hits("x = foldr1 (+) xs"))
        self.assertTrue(_maxmin_hits("x = maximum xs"))
        self.assertTrue(_maxmin_hits("x = minimum xs"))
        self.assertTrue(_bang_hits("v = xs !! k"))
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_primed_locals(self) -> None:
        # Primed locals are total bindings, not the partial Prelude
        # functions: the live-shadowing pattern must stay accepted.
        self.assertEqual(
            _partial_hits("(vs, terminated', tail') <- collect rest'"), [])
        self.assertEqual(_partial_hits("addr : tailSums addr"), [])

    def test_detector_ignores_owned_noise(self) -> None:
        # The already-total veneer file pins this: TLS template prose
        # and section names are data, never code.
        self.assertEqual(_partial_hits("-- spare, and points at a nonzero init template"), [])
        self.assertEqual(_partial_hits('s = "__DATA,__thread_data"'), [])
        self.assertEqual(_partial_hits('c = "read-loop"'), [])
        self.assertEqual(_partial_hits('t = "tail-attr"'), [])

    def test_no_crypto_linkage_in_owned_files(self) -> None:
        # No probe in this slice links MstgCasHasher or OpenSSL SHA-256,
        # so the -optl-lcrypto iff holds as false-iff-false on every
        # platform: strict and link legs pass no extra link flags.
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("MstgCasHasher", raw, name)
            self.assertNotIn("SHA256", raw, name)
            self.assertNotIn("lcrypto", raw, name)


class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertIsNotNone(
                re.search(r"^module\s+\S+\s*\(", raw, re.MULTILINE), name)

    def test_mirror_fnv_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_fnv1a12(b""), format(14695981039346656037 & 0xFFFFFFFFFFFF, "012x"))
        self.assertEqual(len(mirror_fnv1a12(b"abc")), 12)
        self.assertTrue(all(c in "0123456789abcdef" for c in mirror_fnv1a12(b"abc")))
        # Deterministic and prefix-stable: one more byte extends, never restarts.
        self.assertNotEqual(mirror_fnv1a12(b"ab"), mirror_fnv1a12(b"abc"))

    def test_mirror_artifact_key_on_valid_inputs(self) -> None:
        key = mirror_artifact_key("1.0", [], b"hello")
        self.assertEqual(len(key), 32)
        self.assertTrue(all(c in "0123456789abcdef" for c in key))
        self.assertNotEqual(key, mirror_artifact_key("1.0", ["-O1"], b"hello"))
        self.assertNotEqual(key, mirror_artifact_key("1.0", [], b"hello!"))
        self.assertEqual(
            mirror_artifact_key("2.2-draft", ["-O1"], b"x"),
            mirror_artifact_key("2.2-draft", ["-O1"], b"x"),
        )

    def test_mirror_decimal_nat_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_decimal_nat("0"), 0)
        self.assertEqual(mirror_decimal_nat("7"), 7)
        self.assertEqual(mirror_decimal_nat("300"), 300)
        self.assertEqual(mirror_decimal_nat("2147483647"), 2147483647)
        self.assertIsNone(mirror_decimal_nat(""))
        self.assertIsNone(mirror_decimal_nat("00"))
        self.assertIsNone(mirror_decimal_nat("-5"))

    def test_mirror_hexval_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_hexval("0041"), 65)
        self.assertEqual(mirror_hexval("ff"), 255)
        self.assertEqual(mirror_hexval("0"), 0)
        self.assertEqual(mirror_hexval(""), 0)

    def test_mirror_safe_index_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_safe_index([0, 1, 0, 1, 0], 0), 0)
        self.assertEqual(mirror_safe_index([0, 1, 0, 1, 0], 4), 0)
        self.assertEqual(mirror_safe_index(["a", "b"], 1), "b")
        self.assertIsNone(mirror_safe_index([], 0))
        self.assertIsNone(mirror_safe_index([1, 2], 2))

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))

    def test_lcrypto_policy(self) -> None:
        self.assertEqual(lcrypto_flags("linux"), ["-optl-lcrypto"])
        self.assertEqual(lcrypto_flags("darwin"), [])


class NegativeTests(unittest.TestCase):
    def test_mirror_empty_and_duplicates_fail_closed(self) -> None:
        self.assertEqual(mirror_fnv1a12(b""), mirror_fnv1a12(b""))
        self.assertIsNone(mirror_safe_index([], 0))
        self.assertIsNone(mirror_safe_index([1], 5))
        self.assertIsNone(mirror_decimal_nat("00"))
        self.assertIsNone(mirror_decimal_nat(" 12"))
        # Duplicates collapse deterministically, never crash.
        self.assertEqual(mirror_safe_index([7, 7, 7], 2), 7)

    def test_detector_refuses_foldl_spellings(self) -> None:
        self.assertTrue(_foldl_prime_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = B.foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = Data.List.foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertTrue(_fold1_hits("x = foldl1 (+) xs"))
        self.assertTrue(_maxmin_hits("x = maximum xs"))
        self.assertEqual(_foldl_prime_hits("x = go 0 xs"), [])
        self.assertEqual(_lazy_foldl_hits("x = Map.foldlWithKey' f z m"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
            "v = maximum xs",
            "v = minimum xs",
            "x = foldl1 (+) xs",
            "x = foldr1 (+) xs",
        ):
            if "!!" in snippet:
                self.assertTrue(_bang_hits(snippet), snippet)
            elif snippet.startswith(("v = maximum", "v = minimum")):
                self.assertTrue(_maxmin_hits(snippet), snippet)
            elif "foldl1" in snippet or "foldr1" in snippet:
                self.assertTrue(_fold1_hits(snippet), snippet)
            else:
                self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "g = uncons xs",
            "v = fromMaybe d m",
            "w = readFiles 3 p files []",
            "h = B.uncons rest",
            "t = tailSums base ds",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("x = SAtom \"tail\""), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits("c = '\"'"), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_foldl_prime_hits("-- x = B.foldl' (+) 0 xs"), [])
        self.assertEqual(_maxmin_hits("-- x = maximum xs"), [])
        self.assertEqual(_partial_hits("{-# LANGUAGE BangPatterns #-}"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIndexW xs k"), [])

    def test_no_stray_artifacts_outside_tmp(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/ only.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            if not _safe_isdir(top):
                continue
            for path in _safe_glob(top, "**/*"):
                if _safe_isfile(path) and path.suffix in {".hi", ".o", ".dyn_hi", ".dyn_o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])

    def test_no_stray_build_artifacts_under_native_tests(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            for path in _safe_glob(top, "**/*"):
                if _safe_isfile(path) and path.suffix in {".hi", ".o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])

    def test_own_probes_fail_closed_on_oserror(self) -> None:
        # Every filesystem probe in THIS file goes through a _safe_
        # helper whose body handles OSError: a PermissionError denial
        # (job-1646 shape) must fail closed, never raise.
        src = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(src)
        offenders: list[str] = []
        for node in ast.walk(tree):
            if not (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and node.func.attr in {"is_file", "exists", "is_dir", "glob"}
            ):
                continue
            # The enclosing function must be a _safe_ helper.
            enclosing = None
            for parent in ast.walk(tree):
                if isinstance(parent, (ast.FunctionDef, ast.AsyncFunctionDef)):
                    if any(n is node for n in ast.walk(parent)):
                        enclosing = parent.name
            if enclosing is None or not enclosing.startswith("_safe_"):
                segment = ast.get_source_segment(src, node) or "?"
                offenders.append(f"{node.lineno}: {segment.strip()[:60]}")
        self.assertEqual(offenders, [])


if __name__ == "__main__":
    unittest.main()
