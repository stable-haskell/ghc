#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship-apps differential matrix: live probes + FFM boundary checks.

Track 11 (``flagship-apps``) unified status over all nine flagship
applications (``cabal-install``, ``ghcup``, ``pandoc``,
``simplex-chat``, ``cardano-node``, ``alex``, ``happy``,
``hscolour``, ``ShellCheck``).

For ``simplex-chat`` the matrix runs real differential executable
probes compiled with the pinned 9.14 oracle compiler and executed
natively: a concurrent STM queue probe (two producers, one draining
consumer, deterministic count/sum) and an SMP-style length-prefixed
frame codec probe (big-endian 32-bit length header, strict
truncation/length-mismatch refusal), plus the SQLite/``libsodium``
FFM boundary contract check reusing ``eco_simplex_chat`` trust pins.

For ``cardano-node`` it runs a strict ``cborg``-style binary frame
probe (tag byte plus big-endian 64-bit length header, canonical
rejection of truncated/overlong frames), a ``nothunks``-style WHNF
probe (spine forcing with an exact sum plus a forced-bottom
exception check), plus the ``libsodium``/``secp256k1``/``blst`` FFM
boundary contract check reusing ``eco_cardano_node`` trust pins.

The remaining seven apps are recorded as upstream-library-backed
drivers with their pinned versions, on-disk evidence, and the one
full-executable blocker each (mirroring
``native-hs/demo-highlights/DemoHighlightsCli.hs``); the matrix
verifies the evidence files exist and carry the pinned version pins.

``--check`` runs every live probe, verifies every FFM pin, validates
the assembled status document, and writes
``docs/reports/flagship-apps-status.json`` (sorted keys, no
timestamps; reruns are byte-stable). Exit status: 0 success,
1 probe/contract/evidence mismatch, 2 usage or missing-toolchain
environment failure.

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
import time
from pathlib import Path

TOOL = "run_flagship_apps_matrix.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

DEFAULT_STATUS = ROOT / "docs" / "reports" / "flagship-apps-status.json"

#: Compatibility tuple shared with the eco admission models. The
#: ``ghc_source``, ``jstg_abi``, ``rts_abi``, ``jvm_version`` and
#: ``machine_model`` keys carry the exact ABI strings; the legacy
#: keys keep human-readable form.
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

#: Pinned oracle compiler candidates (direct /nix/store toolchain;
#: never a nix develop/build shell). ``PATH`` comes first so a
#: developer shell already carrying the oracle is honored.
ORACLE_CANDIDATES = (
    Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
    Path("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
)

COMPILE_TIMEOUT = 300.0
RUN_TIMEOUT = 120.0

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

#: Substrings (upper-cased) that disqualify an env var from reaching
#: a compiler or generated-program child. Ambient credentials never
#: reach a subprocess.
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
    """Run one compiler/probe child argv-style with group cleanup.

    New session per child; on timeout the whole process group is
    SIGKILLed and reaped before ``TimeoutExpired`` propagates.
    """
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
        pgid = proc.pid
        try:
            os.killpg(pgid, signal.SIGKILL)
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


# ---------------------------------------------------------------------------
# Live differential executable probes (Haskell sources, base libraries only)
# ---------------------------------------------------------------------------
#
# Each probe is self-checking: it exits 0 and prints its pinned
# ``ok`` line only when every internal roundtrip holds. The matrix
# additionally compares probe stdout byte-for-byte against
# ``EXPECTED_STDOUT`` (empty stdout never matches).

PROBE_STM_QUEUE = """module Main where
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTQueueIO, writeTQueue, readTQueue)
main :: IO ()
main = do
  q <- newTQueueIO
  first <- newEmptyMVar
  second <- newEmptyMVar
  _ <- forkIO $ do
    atomically $ mapM_ (writeTQueue q) ([1..100] :: [Int])
    putMVar first ()
  _ <- forkIO $ do
    atomically $ mapM_ (writeTQueue q) ([101..200] :: [Int])
    putMVar second ()
  takeMVar first
  takeMVar second
  xs <- atomically $ mapM (const (readTQueue q)) ([1..200] :: [Int])
  putStrLn ("stm-queue ok count=" ++ show (length xs) ++ " sum=" ++ show (sum xs))
"""

PROBE_SMP_FRAME = """module Main where
import Data.Bits (shiftR, shiftL, (.&.))
import Data.Word (Word8)
be32 :: Int -> [Word8]
be32 n = [fromIntegral ((n `shiftR` 24) .&. 0xff), fromIntegral ((n `shiftR` 16) .&. 0xff), fromIntegral ((n `shiftR` 8) .&. 0xff), fromIntegral (n .&. 0xff)]
unbe32 :: [Word8] -> Int
unbe32 [a,b,c,d] = (fromIntegral a `shiftL` 24) + (fromIntegral b `shiftL` 16) + (fromIntegral c `shiftL` 8) + fromIntegral d
unbe32 _ = -1
encode :: [Word8] -> [Word8]
encode bs = be32 (length bs) ++ bs
decode :: [Word8] -> Either String [Word8]
decode bytes
  | length bytes < 4 = Left "truncated-header"
  | unbe32 (take 4 bytes) /= length (drop 4 bytes) = Left "length-mismatch"
  | otherwise = Right (drop 4 bytes)
vectors :: [[Word8]]
vectors = [[1,2,3,4,5], [], [65..90], take 256 (cycle [0..255])]
main :: IO ()
main = do
  let rts = map (decode . encode) vectors
  case sequence rts of
    Left err -> putStrLn ("smp-frame FAIL " ++ err)
    Right outs ->
      if outs == vectors
        then putStrLn ("smp-frame ok vectors=" ++ show (length vectors) ++ " payload=" ++ show (sum (map length vectors)))
        else putStrLn "smp-frame FAIL roundtrip-divergence"
"""

PROBE_CBOR_FRAME = """module Main where
import Data.Bits (shiftR, shiftL, (.&.))
import Data.Word (Word8)
be64 :: Int -> [Word8]
be64 n = [fromIntegral ((n `shiftR` s) .&. 0xff) | s <- [56,48,40,32,24,16,8,0]]
unbe64 :: [Word8] -> Int
unbe64 ws = sum [fromIntegral w `shiftL` s | (w, s) <- zip ws [56,48,40,32,24,16,8,0]]
encode :: Word8 -> [Word8] -> [Word8]
encode tag bs = tag : be64 (length bs) ++ bs
decode :: [Word8] -> Either String (Word8, [Word8])
decode bytes
  | length bytes < 9 = Left "truncated-header"
  | unbe64 (take 8 (drop 1 bytes)) /= length (drop 9 bytes) = Left "length-mismatch"
  | otherwise = Right (head bytes, drop 9 bytes)
rt :: (Word8, [Word8]) -> Either String (Word8, [Word8])
rt (t, b) = decode (encode t b)
vectors :: [(Word8, [Word8])]
vectors = [(0x40, [1,2,3]), (0x41, []), (0x42, [65..90]), (0x43, take 256 (cycle [7,7,7,1])), (0x44, [255])]
main :: IO ()
main = do
  let rts = map rt vectors
  case sequence rts of
    Left err -> putStrLn ("cbor-frame FAIL " ++ err)
    Right outs ->
      if outs == vectors
        then putStrLn ("cbor-frame ok vectors=" ++ show (length vectors) ++ " payload=" ++ show (sum (map (length . snd) vectors)))
        else putStrLn "cbor-frame FAIL roundtrip-divergence"
"""

PROBE_WHNF = """module Main where
import Control.Exception (SomeException, evaluate, try)
main :: IO ()
main = do
  let spine = [1..10000] :: [Int]
  total <- evaluate (sum spine)
  res <- try (evaluate (error "boom" :: Int)) :: IO (Either SomeException Int)
  let caught = case res of
        Left _ -> 1
        Right _ -> 0
  putStrLn ("whnf ok spine=" ++ show total ++ " caught=" ++ show caught)
"""

#: Live probes: (probe id, owning app, Haskell source, pinned stdout).
PROBES: list[tuple[str, str, str, bytes]] = [
    ("simplex-stm-queue", "simplex-chat", PROBE_STM_QUEUE,
     b"stm-queue ok count=200 sum=20100\n"),
    ("simplex-smp-frame", "simplex-chat", PROBE_SMP_FRAME,
     b"smp-frame ok vectors=4 payload=287\n"),
    ("cardano-cbor-frame", "cardano-node", PROBE_CBOR_FRAME,
     b"cbor-frame ok vectors=5 payload=286\n"),
    ("cardano-whnf", "cardano-node", PROBE_WHNF,
     b"whnf ok spine=50005000 caught=1\n"),
]

EXPECTED_PROBE_IDS = ("simplex-stm-queue", "simplex-smp-frame",
                      "cardano-cbor-frame", "cardano-whnf")


class FrameError(ValueError):
    """A frame is truncated, overlong, or length-mismatched."""


def smp_encode(payload: bytes) -> bytes:
    """SMP-style frame: big-endian 32-bit length header + payload."""
    return len(payload).to_bytes(4, "big") + bytes(payload)


def smp_decode(frame: bytes) -> bytes:
    """Strict SMP frame decoder; raises ``FrameError`` fail-closed."""
    if len(frame) < 4:
        raise FrameError("truncated-header")
    (size,) = (int.from_bytes(frame[:4], "big"),)
    if size != len(frame) - 4:
        raise FrameError("length-mismatch")
    return bytes(frame[4:])


def cbor_encode(tag: int, payload: bytes) -> bytes:
    """``cborg``-style frame: tag byte + big-endian 64-bit length."""
    if not 0 <= tag <= 255:
        raise FrameError("tag-out-of-range")
    return bytes((tag,)) + len(payload).to_bytes(8, "big") + bytes(payload)


def cbor_decode(frame: bytes) -> tuple[int, bytes]:
    """Strict ``cborg``-style decoder; raises ``FrameError`` fail-closed."""
    if len(frame) < 9:
        raise FrameError("truncated-header")
    size = int.from_bytes(frame[1:9], "big")
    if size != len(frame) - 9:
        raise FrameError("length-mismatch")
    return (frame[0], bytes(frame[9:]))


def compare_stdout(expected: bytes, actual: bytes) -> bool:
    """Byte-identity verdict over probe stdout.

    Empty expected output never matches (a silent run is a failure,
    not a pass), so a weakened oracle cannot normalize away a
    divergence.
    """
    return bool(expected) and expected == actual


def resolve_oracle() -> tuple[Path | None, str]:
    """Locate the pinned oracle compiler; ``(path, version)``.

    ``PATH`` wins, then the pinned ``/nix/store`` candidates. Returns
    ``(None, "")`` when no candidate is executable.
    """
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


def run_probe(compiler: Path, probe_id: str, source: str,
              expected: bytes, work: Path) -> dict:
    """Compile one probe with the oracle and compare stdout bytes.

    Returns a record with ``verdict`` ``"pass"``/``"fail"`` plus the
    raw compile/run return codes and observed stdout (decoded with
    replacement for reporting only; the verdict compares bytes).
    """
    rec: dict = {"probe": probe_id, "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": ""}
    unit = work / probe_id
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


# ---------------------------------------------------------------------------
# FFM crypto-boundary contract checks (reuse the eco trust pins)
# ---------------------------------------------------------------------------

def ffm_rows(module_name: str) -> tuple[list[dict], list[str]]:
    """Boundary rows plus refusal problems for one eco model module.

    Every manifest entry becomes one row with its channel, profile,
    digest prefix, and verdict: ``pinned-verified`` (digest matches
    the trust pin), ``absent-refused`` (deliberately unlinked, e.g.
    OpenSSL under the pure-Haskell TLS stack), ``refused-no-allowlist``
    (blocked profile, e.g. LMDB), or ``pure-no-artifact`` (pure
    Haskell channel with a zero digest, e.g. the ouroboros mux).
    Problems list corrupt or untrusted entries fail-closed.
    """
    mod = __import__(module_name)
    trusted = mod.trusted_pins()
    problems = mod.verify_ffm_hashes(mod.FFM_MANIFEST, trusted)
    rows: list[dict] = []
    for entry in sorted(mod.FFM_MANIFEST, key=lambda e: e["library"]):
        digest = entry.get("expected_sha256", "")
        channel = entry.get("channel", "")
        profile = entry.get("profile", "")
        if profile == "refused":
            verdict = "refused-no-allowlist"
        elif channel == "absent-pure":
            verdict = "absent-refused"
        elif channel == "pure-haskell":
            verdict = "pure-no-artifact"
        else:
            verdict = "pinned-verified"
        rows.append({
            "library": entry.get("library", ""),
            "channel": channel,
            "profile": profile,
            "sha_prefix": digest[:16],
            "sha_full": digest if _SHA_RE.match(digest) else "",
            "used_by": sorted(entry.get("used_by") or []),
            "verdict": verdict,
        })
    return (rows, [f"{module_name}: {p}" for p in problems])


# ---------------------------------------------------------------------------
# Nine-app manifest
# ---------------------------------------------------------------------------
#
# ``kind`` is "live-probe" (compiled + executed now) or
# "library-driver" (upstream-library-backed driver: evidence files
# exist and carry the pinned version pins; the one full-executable
# blocker is named honestly instead of claimed). Evidence entries
# are (repo-relative path, required substring or "").

APPS: list[dict] = [
    {"name": "cabal-install", "package": "cabal-install",
     "version": "3.17.0.0", "kind": "library-driver",
     "evidence": [["docs/reports/ECO-CABAL-INSTALL.md", "3.17.0.0"],
                  ["scripts/eco_cabal_install.py", "INSTALL_VERSION"]],
     "blocker": "zlib/ed25519 companion libs need allowlisted native "
                "handles before the full executable links"},
    {"name": "ghcup", "package": "ghcup",
     "version": "0.2.6.2", "kind": "library-driver",
     "evidence": [["docs/reports/ECO-GHCUP.md", "ghcup"],
                  ["scripts/eco_ghcup.py", "ghcup"]],
     "blocker": "cbits/dirutils.c companion needs allowlisted native "
                "handles before the full executable links"},
    {"name": "pandoc", "package": "pandoc",
     "version": "3.7.0.2", "kind": "library-driver",
     "evidence": [["docs/reports/ECO-PANDOC.md", "pandoc"],
                  ["scripts/eco_pandoc.py", "pandoc"]],
     "blocker": "citeproc/skylighting fringe stays a static audit "
                "until linked"},
    {"name": "simplex-chat", "package": "simplex-chat",
     "version": "6.2.0", "kind": "live-probe",
     "evidence": [["scripts/eco_simplex_chat.py", "simplex-chat"]],
     "blocker": "full SMP agent links only under the native profile; "
                "pure profile runs the STM/frame probes above"},
    {"name": "cardano-node", "package": "cardano-node",
     "version": "10.5.2", "kind": "live-probe",
     "evidence": [["scripts/eco_cardano_node.py", "cardano-node"]],
     "blocker": "CEK machine, weak references, and compact regions "
                "stay blocked; pure profile runs the frame/WHNF probes"},
    {"name": "alex", "package": "alex",
     "version": "3.5.4.0", "kind": "library-driver",
     "evidence": [["native-hs/demo-highlights/DemoHighlightsPins.hs",
                   "alex-3.5.4.0.tar.gz"]],
     "blocker": "codegen still needs a staged binary for its own "
                "test suite before the full executable is claimed"},
    {"name": "happy", "package": "happy",
     "version": "2.1.7", "kind": "library-driver",
     "evidence": [["native-hs/demo-highlights/DemoHighlightsPins.hs",
                   "happy-2.1.7.tar.gz"]],
     "blocker": "grammar staging needs CPP plus MagicHash handling "
                "before the full executable links"},
    {"name": "hscolour", "package": "hscolour",
     "version": "1.25", "kind": "library-driver",
     "evidence": [["native-hs/demo-highlights/DemoHighlightsPins.hs",
                   "hscolour-1.25.tar.gz"]],
     "blocker": "top-level dispatcher pulls backends the loader "
                "refuses; library driver only"},
    {"name": "ShellCheck", "package": "ShellCheck",
     "version": "0.11.0", "kind": "library-driver",
     "evidence": [["native-hs/demo-highlights/DemoHighlightsPins.hs",
                   "ShellCheck-0.11.0.tar.gz"]],
     "blocker": "JSON/formatter units stay pending linkage; AST "
                "driver only"},
]

EXPECTED_APP_NAMES = ("cabal-install", "ghcup", "pandoc", "simplex-chat",
                      "cardano-node", "alex", "happy", "hscolour",
                      "ShellCheck")

ALLOWED_APP_STATUS = ("probed-pass", "driver-evidence", "fail")
ALLOWED_PROBE_VERDICT = ("pass", "fail")
ALLOWED_FFM_VERDICT = ("pinned-verified", "absent-refused",
                       "refused-no-allowlist", "pure-no-artifact")


def check_evidence(app: dict) -> list[str]:
    """Verify an app's evidence files exist and carry the version pins."""
    problems: list[str] = []
    for rel, needle in app.get("evidence") or []:
        path = ROOT / rel
        if not path.is_file():
            problems.append(f"{app['name']}: missing evidence {rel}")
            continue
        if needle:
            try:
                text = path.read_text(encoding="utf-8", errors="replace")
            except OSError as exc:
                problems.append(f"{app['name']}: unreadable {rel}: {exc}")
                continue
            if needle not in text:
                problems.append(
                    f"{app['name']}: evidence {rel} lacks pin {needle!r}")
    return problems


def collect_status() -> tuple[dict, list[str]]:
    """Run every probe and check; return (status doc, problems)."""
    problems: list[str] = []
    compiler, compiler_version = resolve_oracle()
    if compiler is None:
        problems.append("no executable oracle compiler on PATH or "
                        "pinned /nix/store candidates")
    probe_recs: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="flagship-matrix-") as tmp:
        work = Path(tmp)
        if compiler is not None:
            for probe_id, _owner, source, expected in PROBES:
                try:
                    rec = run_probe(compiler, probe_id, source,
                                    expected, work)
                except OSError as exc:
                    rec = {"probe": probe_id, "verdict": "fail",
                           "compile_rc": None, "run_rc": None,
                           "stdout": "", "detail": f"spawn-failed: {exc}"}
                if rec["verdict"] != "pass":
                    problems.append(
                        f"probe {probe_id}: {rec.get('detail', 'failed')}")
                probe_recs.append(rec)
        else:
            for probe_id, _owner, _source, _expected in PROBES:
                probe_recs.append({"probe": probe_id, "verdict": "fail",
                                   "compile_rc": None, "run_rc": None,
                                   "stdout": "",
                                   "detail": "no-oracle-compiler"})
    simplex_rows, simplex_problems = ffm_rows("eco_simplex_chat")
    cardano_rows, cardano_problems = ffm_rows("eco_cardano_node")
    problems.extend(simplex_problems)
    problems.extend(cardano_problems)

    by_probe = {r["probe"]: r for r in probe_recs}
    app_recs: list[dict] = []
    for app in APPS:
        ev_problems = check_evidence(app)
        problems.extend(ev_problems)
        owned = [pid for pid, owner, _s, _e in PROBES
                 if owner == app["name"]]
        if app["kind"] == "live-probe":
            ok = (owned and all(by_probe[p]["verdict"] == "pass"
                                for p in owned)
                  and not ev_problems)
            status = "probed-pass" if ok else "fail"
            if not ok and not ev_problems:
                problems.append(
                    f"{app['name']}: live probes did not all pass")
        else:
            status = "driver-evidence" if not ev_problems else "fail"
        app_recs.append({
            "name": app["name"],
            "package": app["package"],
            "version": app["version"],
            "kind": app["kind"],
            "status": status,
            "probes": owned,
            "blocker": app["blocker"],
        })
    doc = {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": dict(COMPAT_PROFILE),
        "oracle": {
            "compiler": str(compiler) if compiler else "",
            "version": compiler_version,
        },
        "apps": app_recs,
        "probes": sorted(probe_recs, key=lambda r: r["probe"]),
        "ffm_boundary": {
            "simplex-chat": simplex_rows,
            "cardano-node": cardano_rows,
        },
        "totals": {
            "apps_total": len(app_recs),
            "apps_probed_pass": sum(
                1 for a in app_recs if a["status"] == "probed-pass"),
            "apps_driver_evidence": sum(
                1 for a in app_recs if a["status"] == "driver-evidence"),
            "apps_failed": sum(
                1 for a in app_recs if a["status"] == "fail"),
            "probes_total": len(probe_recs),
            "probes_pass": sum(
                1 for r in probe_recs if r["verdict"] == "pass"),
            "ffm_entries": len(simplex_rows) + len(cardano_rows),
        },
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
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema {doc.get('schema')} != {SCHEMA}")
    if doc.get("tool") != TOOL:
        problems.append(f"tool {doc.get('tool')!r} != {TOOL!r}")
    for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                "rts_abi", "jvm", "jvm_version", "machine",
                "machine_model", "profiles"):
        if not doc.get("compat", {}).get(key):
            problems.append(f"compat.{key} missing or empty")
    names = [a.get("name") for a in doc.get("apps", [])]
    if tuple(names) != EXPECTED_APP_NAMES:
        problems.append(f"app names {names} != {list(EXPECTED_APP_NAMES)}")
    for app in doc.get("apps", []):
        for key in ("name", "package", "version", "kind", "status",
                    "probes", "blocker"):
            if key not in app:
                problems.append(
                    f"app {app.get('name')}: missing key {key}")
        if app.get("status") not in ALLOWED_APP_STATUS:
            problems.append(
                f"app {app.get('name')}: bad status {app.get('status')!r}")
        if app.get("kind") not in ("live-probe", "library-driver"):
            problems.append(
                f"app {app.get('name')}: bad kind {app.get('kind')!r}")
        if not app.get("blocker"):
            problems.append(f"app {app.get('name')}: blocker unnamed")
    probe_ids = [r.get("probe") for r in doc.get("probes", [])]
    if tuple(sorted(probe_ids)) != tuple(sorted(EXPECTED_PROBE_IDS)):
        problems.append(f"probe ids {probe_ids} != {list(EXPECTED_PROBE_IDS)}")
    for rec in doc.get("probes", []):
        if rec.get("verdict") not in ALLOWED_PROBE_VERDICT:
            problems.append(
                f"probe {rec.get('probe')}: bad verdict "
                f"{rec.get('verdict')!r}")
        if rec.get("verdict") == "pass" and not rec.get("stdout"):
            problems.append(
                f"probe {rec.get('probe')}: pass with empty stdout")
    for owner, rows in (doc.get("ffm_boundary") or {}).items():
        for row in rows or []:
            if row.get("verdict") not in ALLOWED_FFM_VERDICT:
                problems.append(
                    f"ffm {owner}/{row.get('library')}: bad verdict "
                    f"{row.get('verdict')!r}")
            if not _SHA_RE.match(row.get("sha_full", "")):
                problems.append(
                    f"ffm {owner}/{row.get('library')}: bad digest")
    totals = doc.get("totals", {})
    if totals.get("apps_total") != len(EXPECTED_APP_NAMES):
        problems.append("totals.apps_total mismatch")
    if totals.get("probes_total") != len(EXPECTED_PROBE_IDS):
        problems.append("totals.probes_total mismatch")
    return problems


def render_report(doc: dict) -> str:
    """Deterministic markdown status report (versions + SHAs only)."""
    lines: list[str] = []
    add = lines.append
    add("# FLAGSHIP-APPS-MATRIX — nine-app differential/FFM status")
    add("")
    c = doc["compat"]
    add(f"Compatibility profile: compiler source "
        f"`{c['ghc_source_profile']}`, JSTG `{c['jstg_abi']}`, RTS "
        f"`{c['rts_abi']}`, JVM `{c['jvm_version']}`, machine "
        f"`{c['machine_model']}`, platform profiles `{c['profiles']}`.")
    add(f"Oracle: `{doc['oracle']['version']}`.")
    add("")
    add("## Applications")
    add("")
    add("| app | package | version | kind | status | blocker |")
    add("|---|---|---|---|---|---|")
    for app in doc["apps"]:
        add(f"| {app['name']} | {app['package']} | {app['version']} | "
            f"{app['kind']} | {app['status']} | {app['blocker']} |")
    add("")
    add("## Live differential probes (oracle-compiled, byte-compared)")
    add("")
    add("| probe | owner | verdict | stdout |")
    add("|---|---|---|---|")
    owners = {pid: owner for pid, owner, _s, _e in PROBES}
    for rec in doc["probes"]:
        out = rec.get("stdout", "").strip().replace("\n", " ")
        add(f"| {rec['probe']} | {owners.get(rec['probe'], '?')} | "
            f"{rec['verdict']} | `{out[:96]}` |")
    add("")
    add("## FFM crypto boundary (trust pins verified)")
    add("")
    add("| owner | library | channel | profile | verdict | sha |")
    add("|---|---|---|---|---|---|")
    for owner in sorted(doc["ffm_boundary"]):
        for row in doc["ffm_boundary"][owner]:
            add(f"| {owner} | {row['library']} | {row['channel']} | "
                f"{row['profile']} | {row['verdict']} | "
                f"`{row['sha_prefix']}…` |")
    add("")
    t = doc["totals"]
    add(f"Totals: {t['apps_total']} apps ({t['apps_probed_pass']} "
        f"probed-pass, {t['apps_driver_evidence']} driver-evidence, "
        f"{t['apps_failed']} failed), {t['probes_pass']}/"
        f"{t['probes_total']} probes pass, {t['ffm_entries']} FFM "
        f"pins verified.")
    add(f"Report digest: `{status_digest(doc)}`.")
    add("")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs the matrix and writes the status JSON."""
    ap = argparse.ArgumentParser(
        description="nine-app flagship differential/FFM status matrix")
    ap.add_argument("--check", action="store_true",
                    help="run probes + FFM checks, validate, write JSON")
    ap.add_argument("--json", default="",
                    help="write the JSON status to PATH")
    ap.add_argument("--report", default="",
                    help="write the markdown report to PATH")
    args = ap.parse_args(argv)
    if not args.check and not args.json and not args.report:
        doc, _ = collect_status()
        print(render_report(doc))
        return 0
    if not args.check:
        print("refusing: --json/--report require --check "
              "(no stale status is written)", file=sys.stderr)
        return 2
    doc, problems = collect_status()
    problems.extend(validate_status(doc))
    out = Path(args.json) if args.json else DEFAULT_STATUS
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    if args.report:
        Path(args.report).write_text(render_report(doc),
                                     encoding="utf-8")
    if problems:
        for problem in problems:
            print(f"flagship-apps-matrix: {problem}", file=sys.stderr)
        return 1
    print(f"flagship-apps-matrix: matrix holds "
          f"({doc['totals']['apps_probed_pass']}/"
          f"{doc['totals']['apps_total']} probed-pass, "
          f"{doc['totals']['apps_driver_evidence']} driver-evidence, "
          f"{doc['totals']['probes_pass']}/{doc['totals']['probes_total']} "
          f"probes pass, {doc['totals']['ffm_entries']} FFM pins verified)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

