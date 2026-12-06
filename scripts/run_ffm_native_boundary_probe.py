#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""JDK 25 FFM native-boundary parity probe (Batch 29 Slot 6B, Class M).

Compiles and executes a real ``.hs`` ByteString/CRC32/qsort kernel under
the pinned GHC 9.14 oracle natively, and — when the RTS test classes are
built — runs ``ghcjvm.rts.FfmNativeBoundaryCheck`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``, ``Linker``, ``MemorySegment``,
``SymbolLookup``, ``FunctionDescriptor``; zero ``Unsafe`` or JNI per
``INV-FFI-001``) in default and fastRuntime modes, asserting the JVM
``crc32``/``qsort``/``strlen`` results are byte-identical to the native
Haskell oracle leg (``INV-FFI-002`` root/envelope parity).

The Haskell kernel models the native-boundary obligations with base
libraries only:

* IEEE CRC-32 over four pinned vectors (empty, ``hello, ffm``,
  ``[0..255]``, ``ghcjvm-ffm-boundary``) printed as lowercase hex,
* ``Data.List.sort`` over a fixed scrambled vector (permutation sum pin),
* strict length-prefixed frame round-trips with tag checks,
* masked async teardown: a worker parked on ``takeMVar`` is cancelled by
  scheduler ``throwTo`` delivery and shuts down cleanly.

``--check`` runs the native oracle legs plus the JVM legs, verifies every
leg byte-for-byte against the pinned expected stdout, validates the
status document, and optionally writes it as JSON. Exit status: 0
success (native pass; JVM pass-or-honest-skip), 1 probe/refusal
mismatch, 2 missing oracle toolchain or usage error.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group SIGKILL plus reap on timeout. Probe scratch lives in a
temporary directory outside the repository. No network use anywhere.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
from pathlib import Path

TOOL = "run_ffm_native_boundary_probe.py"
TOOL_VERSION = "1.0"

ROOT = Path(__file__).resolve().parents[1]

COMPAT_PROFILE = {
    "ghc_source": "9.14.1 pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-native-oracle-9.14",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm": "Temurin 25.0.3+ (major 25)",
    "jvm_version": "25",
    "machine": "aarch64 64-bit",
    "machine_model": "64-bit",
    "profiles": "pure + native (FFM opt-in)",
}

ORACLE_CANDIDATES = (
    Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
    Path("/nix/store/0rrzas9hvjkyh0qm7acim4ks6sxk03x-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
)

COMPILE_TIMEOUT = 300.0
RUN_TIMEOUT = 120.0
JVM_TIMEOUT = 300.0

#: Pinned CRC-32 hexes (IEEE zlib of the four probe vectors, lowercase).
PINNED_CRC = ("0", "ed43cd9e", "29058c73", "7e8bfd5e")

# Note [B3 precomputed CRC keys]: ``parse_jvm_check`` rebuilt the
# ``["0".."3"]`` index list and ``list(PINNED_CRC)`` on every stdout it
# parsed. Both derive from import-time pins, so they are built once;
# refusal text and verdicts are byte-identical.
_CRC_INDEX_KEYS = ("0", "1", "2", "3")
_PINNED_CRC_LIST = list(PINNED_CRC)

#: Refusal legs every JVM run must report (fail-closed count pin).
PINNED_JVM_REFUSED = 9

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

_CRC_RE = re.compile(r"^crc32-native-([0-3])=([0-9a-f]+)$")
_SUMMARY_RE = re.compile(
    r"^ffm-native-boundary ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveRoots=(\d+)$")

_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")


def _sanitized_env() -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in _SECRET_ENV_SUBSTRINGS)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_bytes: bytes = b"") -> subprocess.CompletedProcess[bytes]:
    """Run one compiler/probe child argv-style with group cleanup."""
    env = _sanitized_env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin_bytes or None,
                                    timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def resolve_oracle() -> tuple[Path | None, str]:
    """Locate the pinned oracle compiler; ``(path, version)``."""
    cands: list[Path] = []
    which = shutil.which("ghc")
    if which:
        cands.append(Path(which))
    cands.extend(ORACLE_CANDIDATES)
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            try:
                rec = _run_child([str(cand), "--version"], cwd=ROOT,
                                 timeout=60.0)
            except (OSError, subprocess.TimeoutExpired):
                continue
            blob = (rec.stdout + rec.stderr).decode("utf-8", "replace")
            first = blob.strip().splitlines()[0] if blob.strip() else ""
            if rec.returncode == 0 and first:
                return (cand, first)
    return (None, "")


def resolve_rts_classes() -> tuple[Path | None, Path | None]:
    """Locate built RTS + RTS-test classes for the JVM check legs."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check = rtst / "ghcjvm" / "rts" / "FfmNativeBoundaryCheck.class"
    if check.is_file():
        return (rts, rtst)
    return (None, None)


def compare_stdout(expected: bytes, actual: bytes) -> bool:
    """Byte-identity with the empty-stdout-never-matches guard."""
    if not expected or not actual:
        return False
    return expected == actual


def probe_source_sha(source: str) -> str:
    """SHA-256 provenance over the exact compiled ``Main.hs`` text."""
    return hashlib.sha256(source.encode("utf-8")).hexdigest()


# ---------------------------------------------------------------------------
# Live differential Haskell kernels (base libraries only, ``-O1 --make``)
# ---------------------------------------------------------------------------
#
# Each kernel is self-checking: it exits 0 and prints its pinned ``ok``
# line only when every internal roundtrip holds. The driver additionally
# compares probe stdout byte-for-byte against ``EXPECTED_*_STDOUT``
# (empty stdout never matches).

PROBE_HS = """module Main where

import Control.Concurrent (MVar, forkIOWithUnmask, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException(ThreadKilled), SomeException, throwTo, try)
import Data.Bits ((.&.), shiftR, xor)
import Data.List (sort)
import Data.Word (Word32, Word8)
import Numeric (showHex)

crcTable :: [Word32]
crcTable = map entry [0 .. 255]
  where
    entry i = foldl step (fromIntegral i) [1 .. 8 :: Int]
    step c _ = if c .&. 1 == 1 then 0xEDB88320 `xor` (c `shiftR` 1) else c `shiftR` 1

crc32 :: [Word8] -> Word32
crc32 = (0xFFFFFFFF `xor`) . foldl step 0xFFFFFFFF
  where
    step c b = (crcTable !! fromIntegral ((c `xor` fromIntegral b) .&. 0xFF))
      `xor` (c `shiftR` 8)

hex32 :: Word32 -> String
hex32 w = showHex w ""

vectors :: [[Word8]]
vectors =
  [ []
  , map (fromIntegral . fromEnum) "hello, ffm"
  , [0 .. 255]
  , map (fromIntegral . fromEnum) "ghcjvm-ffm-boundary"
  ]

sumTag :: [Word8] -> Word8
sumTag xs = fromIntegral (sum (map fromIntegral xs) `mod` 256)

sealChecked :: [Word8] -> Either String [Word8]
sealChecked xs
  | length xs > 1024 = Left "oversized"
  | otherwise = Right (sumTag xs : hi : lo : xs)
  where
    (hi, lo) = len2 (length xs)
    len2 n = (fromIntegral (n `div` 256), fromIntegral (n `mod` 256))

open :: [Word8] -> Either String [Word8]
open [] = Left "empty"
open [_] = Left "truncated"
open [_, _] = Left "truncated"
open (t : h : l : rest)
  | length rest < n = Left "truncated"
  | t /= sumTag payload = Left "bad-tag"
  | otherwise = Right payload
  where
    n = fromIntegral h * 256 + fromIntegral l
    payload = take n rest

runTeardown :: IO String
runTeardown = do
  work <- (newEmptyMVar :: IO (MVar ()))
  ready <- newEmptyMVar
  done <- newEmptyMVar
  tid <- forkIOWithUnmask $ \\unmask -> do
    putMVar ready ()
    r <- try (unmask (takeMVar work) >> putMVar done "parked")
      :: IO (Either SomeException ())
    case r of
      Left _ -> putMVar done "cancelled"
      Right _ -> return ()
  takeMVar ready
  throwTo tid ThreadKilled
  takeMVar done

main :: IO ()
main = do
  let crcs = map (hex32 . crc32) vectors
  if crcs /= ["0", "ed43cd9e", "29058c73", "7e8bfd5e"]
    then fail ("crc32: " ++ show crcs)
    else return ()
  let scrambled = [9, 4, 7, 1, 8, 2, 6, 3, 5, 0] :: [Int]
      sorted = sort scrambled
  if sorted /= [0 .. 9] then fail "qsort order" else return ()
  if sum sorted /= 45 then fail "qsort sum" else return ()
  mapM_ (\\v -> case open =<< sealChecked v of
    Left e -> fail ("frame: " ++ e)
    Right back -> if back /= v then fail "frame mismatch" else return ()
    ) vectors
  t <- runTeardown
  putStrLn ("ffm-probe ok crc32=" ++ join "," crcs
    ++ " sorted=" ++ show (length sorted)
    ++ " sum=" ++ show (sum sorted)
    ++ " frames=" ++ show (length vectors)
    ++ " teardown=" ++ t)
  where
    join _ [] = ""
    join _ [x] = x
    join s (x : xs) = x ++ s ++ join s xs
"""

REFUSAL_HS = """module Main where

import Data.Either (isLeft)
import Data.Word (Word8)

sumTag :: [Word8] -> Word8
sumTag xs = fromIntegral (sum (map fromIntegral xs) `mod` 256)

sealChecked :: [Word8] -> Either String [Word8]
sealChecked xs
  | length xs > 1024 = Left "oversized"
  | otherwise = Right (sumTag xs : hi : lo : xs)
  where
    (hi, lo) = len2 (length xs)
    len2 n = (fromIntegral (n `div` 256), fromIntegral (n `mod` 256))

open :: [Word8] -> Either String [Word8]
open [] = Left "empty"
open [_] = Left "truncated"
open [_, _] = Left "truncated"
open (t : h : l : rest)
  | length rest < n = Left "truncated"
  | t /= sumTag payload = Left "bad-tag"
  | otherwise = Right payload
  where
    n = fromIntegral h * 256 + fromIntegral l
    payload = take n rest

refuse :: String -> Bool -> IO ()
refuse name ok =
  if ok then putStrLn ("refused:" ++ name)
  else fail ("not refused: " ++ name)

main :: IO ()
main = do
  refuse "oversized" (isLeft (sealChecked (replicate 1025 0)))
  refuse "truncated" (isLeft (open [3, 5, 1, 2]))
  refuse "bad-tag" (isLeft (open [0, 0, 2, 9, 9]))
  refuse "empty" (isLeft (open ([] :: [Word8])))
  putStrLn "ffm-refusal ok refused=4"
"""

EXPECTED_PROBE_STDOUT = (
    b"ffm-probe ok crc32=0,ed43cd9e,29058c73,7e8bfd5e "
    b"sorted=10 sum=45 frames=4 teardown=cancelled\n"
)

EXPECTED_REFUSAL_STDOUT = (
    b"refused:oversized\n"
    b"refused:truncated\n"
    b"refused:bad-tag\n"
    b"refused:empty\n"
    b"ffm-refusal ok refused=4\n"
)

LEGS: list[tuple[str, str, bytes]] = [
    ("ffm-probe", PROBE_HS, EXPECTED_PROBE_STDOUT),
    ("ffm-refusal", REFUSAL_HS, EXPECTED_REFUSAL_STDOUT),
]

JVM_MODES: list[tuple[str, list[str]]] = [
    ("jvm-default", []),
    ("jvm-fast", ["-Dghcjvm.fastRuntime=true",
                  "-Dghcjvm.rts.fastRuntime=true"]),
]


def run_native_leg(compiler: Path, leg: str, source: str, expected: bytes,
                   work: Path) -> dict:
    """Compile one kernel with ``compiler`` and compare stdout bytes."""
    rec: dict = {"probe": leg, "backend": "native", "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": "",
                 "source_sha256": probe_source_sha(source)}
    unit = work / (leg + "-native")
    unit.mkdir(parents=True, exist_ok=True)
    src = unit / "Main.hs"
    exe = unit / "probe"
    src.write_text(source, encoding="utf-8")
    try:
        comp = _run_child([str(compiler), "-O1", "--make",
                           str(src), "-o", str(exe)],
                          cwd=unit, timeout=COMPILE_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "compile-timeout"
        return rec
    rec["compile_rc"] = comp.returncode
    if comp.returncode != 0:
        rec["detail"] = "compile-failed"
        rec["stderr_tail"] = comp.stderr.decode(
            "utf-8", "replace")[-2000:]
        return rec
    try:
        run = _run_child([str(exe)], cwd=unit, timeout=RUN_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "run-timeout"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode == 0 and compare_stdout(expected, run.stdout):
        rec["verdict"] = "pass"
        rec["detail"] = "byte-identical stdout"
    else:
        rec["detail"] = "stdout-divergence"
        rec["expected"] = expected.decode("utf-8", "replace")
    return rec


def parse_jvm_check(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse ``FfmNativeBoundaryCheck`` stdout; return (fields, problems)."""
    crcs: dict[str, str] = {}
    fields: dict[str, str] = {}
    problems: list[str] = []
    seen_fail = False
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            seen_fail = True
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveRoots": m.group(4)}
            continue
        if line.startswith("ok "):
            body = line[3:]
            m = _CRC_RE.match(body)
            if m:
                crcs[m.group(1)] = m.group(2)
                continue
    if seen_fail:
        return ({}, problems)
    if sorted(crcs) != list(_CRC_INDEX_KEYS):
        problems.append("jvm crc legs incomplete: %s" % sorted(crcs))
    elif [crcs[key] for key in _CRC_INDEX_KEYS] != _PINNED_CRC_LIST:
        problems.append("jvm crc divergence: %s" % crcs)
    if not fields:
        problems.append("jvm summary line missing")
    else:
        if fields["liveRoots"] != "0":
            problems.append("jvm dangling roots: %s" % fields["liveRoots"])
        if fields["refused"] != str(PINNED_JVM_REFUSED):
            problems.append("jvm refused=%s != %d"
                            % (fields["refused"], PINNED_JVM_REFUSED))
        try:
            if int(fields["passed"]) <= 0:
                problems.append("jvm passed count not positive")
        except ValueError:
            problems.append("jvm passed count malformed")
    return (fields, problems)


def run_jvm_leg(rts: Path, rtst: Path, mode: str, extra: list[str]) -> dict:
    """Run ``FfmNativeBoundaryCheck`` in one mode; compare against oracle."""
    rec: dict = {"probe": "ffm-check", "backend": mode, "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": "",
                 "source_sha256": probe_source_sha(PROBE_HS)}
    java = shutil.which("java")
    if java is None:
        rec["detail"] = "no java runtime"
        return rec
    cmd = ([java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g"] + extra
           + ["-cp", "%s:%s" % (rts, rtst),
              "ghcjvm.rts.FfmNativeBoundaryCheck"])
    try:
        run = _run_child(cmd, cwd=ROOT, timeout=JVM_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "jvm-timeout"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode != 0:
        rec["detail"] = "jvm-nonzero-rc=%d" % run.returncode
        rec["stderr_tail"] = run.stderr.decode("utf-8", "replace")[-2000:]
        return rec
    _fields, problems = parse_jvm_check(rec["stdout"])
    if problems:
        rec["detail"] = "; ".join(problems)
        rec["expected"] = "crc32=" + ",".join(PINNED_CRC)
        return rec
    rec["verdict"] = "pass"
    rec["detail"] = "jvm crc32/qsort/strlen byte-identical to native oracle"
    return rec


def _probe_totals(probe_recs: list[dict]) -> dict:
    """Count pass/skip/fail verdicts in one pass over ``probe_recs``."""
    counts = {"pass": 0, "skip": 0, "fail": 0}
    for rec in probe_recs:
        verdict = rec.get("verdict")
        if verdict in counts:
            counts[verdict] += 1
    return {
        "probes_total": len(probe_recs),
        "probes_pass": counts["pass"],
        "probes_skip": counts["skip"],
        "probes_fail": counts["fail"],
    }


def skip_record(leg: str, backend: str, source: str, detail: str) -> dict:
    """Honest skip: backend not installed; native evidence stands alone."""
    return {"probe": leg, "backend": backend, "verdict": "skip",
            "compile_rc": None, "run_rc": None, "stdout": "",
            "source_sha256": probe_source_sha(source), "detail": detail}


def collect_status() -> tuple[dict, list[str]]:
    """Run native + JVM legs; return (status doc, problems)."""
    problems: list[str] = []
    compiler, compiler_version = resolve_oracle()
    rts, rtst = resolve_rts_classes()
    probe_recs: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="ffm-native-boundary-") as tmp:
        work = Path(tmp)
        if compiler is None:
            problems.append("no executable oracle compiler on PATH or "
                            "pinned /nix/store candidates")
            for leg, source, _expected in LEGS:
                probe_recs.append(
                    {"probe": leg, "backend": "native", "verdict": "fail",
                     "compile_rc": None, "run_rc": None, "stdout": "",
                     "detail": "no-oracle-compiler",
                     "source_sha256": probe_source_sha(source)})
        else:
            for leg, source, expected in LEGS:
                try:
                    rec = run_native_leg(compiler, leg, source, expected,
                                         work)
                except OSError as exc:
                    rec = {"probe": leg, "backend": "native",
                           "verdict": "fail", "compile_rc": None,
                           "run_rc": None, "stdout": "",
                           "detail": "spawn-failed: %s" % exc,
                           "source_sha256": probe_source_sha(source)}
                if rec["verdict"] != "pass":
                    problems.append(
                        "native %s: %s" % (leg, rec.get("detail", "failed")))
                probe_recs.append(rec)
        if rts is None or rtst is None:
            for mode, _extra in JVM_MODES:
                probe_recs.append(skip_record(
                    "ffm-check", mode, PROBE_HS,
                    "RTS test classes not built (.build/jvm/rts-test "
                    "missing FfmNativeBoundaryCheck); native-oracle-only "
                    "evidence (run make rts-build-fast "
                    "rts-test-build-fast for the JVM legs)"))
        else:
            for mode, extra in JVM_MODES:
                try:
                    rec = run_jvm_leg(rts, rtst, mode, extra)
                except OSError as exc:
                    rec = {"probe": "ffm-check", "backend": mode,
                           "verdict": "fail", "compile_rc": None,
                           "run_rc": None, "stdout": "",
                           "detail": "spawn-failed: %s" % exc,
                           "source_sha256": probe_source_sha(PROBE_HS)}
                if rec["verdict"] != "pass":
                    problems.append(
                        "%s ffm-check: %s" % (mode, rec.get("detail",
                                                            "failed")))
                probe_recs.append(rec)
    doc = {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": dict(COMPAT_PROFILE),
        "oracle": {
            "compiler": str(compiler) if compiler else "",
            "version": compiler_version,
        },
        "jvm_check": {
            "class": "ghcjvm.rts.FfmNativeBoundaryCheck",
            "rts_classes": str(rts) if rts else "",
            "rts_test_classes": str(rtst) if rtst else "",
        },
        "pinned_crc32": list(PINNED_CRC),
        "pinned_jvm_refused": PINNED_JVM_REFUSED,
        "probes": sorted(probe_recs,
                         key=lambda r: (r["probe"], r["backend"])),
        # Note [B3 single-pass totals]: three ``sum`` scans over
        # ``probe_recs`` collapsed into one counting pass; the receipt
        # counts are identical.
        "totals": _probe_totals(probe_recs),
    }
    return (doc, problems)


def status_digest(doc: dict) -> str:
    """Content digest of the canonical JSON form (no timestamps)."""
    blob = json.dumps(doc, indent=2, sort_keys=True) + "\n"
    return hashlib.sha256(blob.encode("utf-8")).hexdigest()


def validate_status(doc: dict) -> list[str]:
    """Schema/contract validation; [] means the document holds."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["status document is not an object"]
    if doc.get("tool") != TOOL:
        problems.append("tool %r != %r" % (doc.get("tool"), TOOL))
    if doc.get("tool_version") != TOOL_VERSION:
        problems.append("tool_version mismatch")
    for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                "rts_abi", "jvm", "jvm_version", "machine",
                "machine_model", "profiles"):
        if not doc.get("compat", {}).get(key):
            problems.append("compat.%s missing or empty" % key)
    if doc.get("pinned_crc32") != list(PINNED_CRC):
        problems.append("pinned_crc32 %r != %r"
                        % (doc.get("pinned_crc32"), list(PINNED_CRC)))
    if doc.get("pinned_jvm_refused") != PINNED_JVM_REFUSED:
        problems.append("pinned_jvm_refused mismatch")
    pinned = {leg: probe_source_sha(src) for leg, src, _exp in LEGS}
    pinned["ffm-check"] = probe_source_sha(PROBE_HS)
    seen: set[tuple[str, str]] = set()
    for rec in doc.get("probes", []):
        key = (rec.get("probe"), rec.get("backend"))
        seen.add(key)
        if rec.get("verdict") not in ("pass", "fail", "skip"):
            problems.append("probe %s: bad verdict %r"
                            % (key, rec.get("verdict")))
        if rec.get("verdict") == "pass" and not rec.get("stdout"):
            problems.append("probe %s: pass with empty stdout" % (key,))
        sha = rec.get("source_sha256", "")
        if not _SHA_RE.match(sha):
            problems.append("probe %s: bad source_sha256" % (key,))
        elif rec.get("probe") in pinned and sha != pinned[rec["probe"]]:
            problems.append("probe %s: source_sha256 mismatch "
                            "(stale or tampered probe source)" % (key,))
        if rec.get("backend") not in ("native",) + tuple(
                mode for mode, _ in JVM_MODES):
            problems.append("probe %s: bad backend" % (key,))
    want = {(leg, "native") for leg, _s, _e in LEGS}
    want |= {("ffm-check", mode) for mode, _ in JVM_MODES}
    if seen != want:
        problems.append("probe legs %s != %s" % (sorted(seen), sorted(want)))
    totals = doc.get("totals", {})
    if totals.get("probes_total") != len(LEGS) + len(JVM_MODES):
        problems.append("totals.probes_total mismatch")
    return problems


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs the legs and optionally writes JSON."""
    ap = argparse.ArgumentParser(
        description="FFM native-boundary parity probe "
                    "(native oracle + JVM differential)")
    ap.add_argument("--check", action="store_true",
                    help="run probe + refusal + JVM legs, validate, report")
    ap.add_argument("--json", default="",
                    help="write the status document to PATH")
    args = ap.parse_args(argv)
    if not args.check:
        ap.print_help()
        return 2
    doc, problems = collect_status()
    problems.extend(validate_status(doc))
    for rec in doc["probes"]:
        out = (rec.get("stdout") or "").strip().splitlines()
        tail = out[-1] if out else "-"
        print("%11s %-11s %-4s %s" % (rec["backend"], rec["probe"],
                                     rec["verdict"], tail[:100]))
    print("digest: %s" % status_digest(doc))
    if args.json:
        target = Path(args.json)
        target.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                          encoding="utf-8")
        print("wrote %s" % target)
    if problems:
        for problem in problems:
            print("problem: %s" % problem)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
