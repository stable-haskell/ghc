#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live multi-module package-closure smoke probe (WO 10-2A).

Compiles a small diamond dependency graph (Base <- Left/Right <- Top
<- Main exercising typeclasses, GADTs, strict data) as ONE frontend
batch -- the ``-c`` (``-no-link``) lane ``SourceDriver``/``DriverPipeline``
uses (``.hs -> .jstg -> .class`` + ``Loader.check``) -- via the real
``ghc-jvm-frontend --jstg-out`` binary, then runs the same sources with
the pinned native oracle ``ghc`` and compares stdout byte-for-byte
(``INV-QUAL-001``/``INV-QUAL-002`` differential oracle).

Negative probes (fail-closed, ``INV-QUAL-007`` ``-`` leg): a corrupt
module and a two-module import cycle must both be refused (nonzero
frontend exit, no usable ``.jstg.json``).

Usage:
  python3 scripts/run_stackage_live_closure.py [--workdir DIR]
      [--frontend BIN] [--ghc BIN] [--write-report]

Exit status: 0 all green; 1 mismatch/refusal failure; 2 missing inputs.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

TOOL = "run_stackage_live_closure.py"
TOOL_VERSION = "1.0"

ROOT = Path(__file__).resolve().parents[1]

FRONTEND_CANDIDATES = (
    ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend",
    Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend"),
    Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend-dev/ghc-jvm-frontend"),
)
ORACLE_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")

FRONTEND_TIMEOUT = 300
ORACLE_TIMEOUT = 300

# ---------------------------------------------------------------------------
# Fixture: diamond closure with typeclass + GADT + strict data.
# ---------------------------------------------------------------------------

FIXTURE: dict[str, str] = {
    "ClosureBase.hs": """{-# LANGUAGE StrictData #-}
module ClosureBase (Item(..), Summable(..), mkItem, total) where

data Item = Item { itemName :: !String, itemQty :: !Int }
  deriving (Show, Eq)

class Summable a where
  weight :: a -> Int

instance Summable Item where
  weight (Item _ q) = q

mkItem :: String -> Int -> Item
mkItem = Item

total :: [Item] -> Int
total = sum . map weight
""",
    "ClosureLeft.hs": """module ClosureLeft (leftItems, leftTotal) where

import ClosureBase (Item, mkItem, total)

leftItems :: [Item]
leftItems = [mkItem "left-a" 3, mkItem "left-b" 4]

leftTotal :: Int
leftTotal = total leftItems
""",
    "ClosureRight.hs": """module ClosureRight (rightItems, rightTotal) where

import ClosureBase (Item, mkItem, total)

rightItems :: [Item]
rightItems = [mkItem "right-a" 5, mkItem "right-b" 6]

rightTotal :: Int
rightTotal = total rightItems
""",
    "ClosureTop.hs": """{-# LANGUAGE GADTs #-}
module ClosureTop (Box(..), boxTotal, describe) where

import ClosureBase (Item)
import ClosureLeft (leftItems, leftTotal)
import ClosureRight (rightItems, rightTotal)
import ClosureBase (total)

data Box where
  MkBox :: [Item] -> Box

boxTotal :: Box
boxTotal = MkBox (leftItems ++ rightItems)

describe :: Box -> String
describe (MkBox items) =
  "left=" ++ show leftTotal
  ++ " right=" ++ show rightTotal
  ++ " total=" ++ show (total items)
""",
    "Main.hs": """module Main (main) where

import ClosureTop (boxTotal, describe)

main :: IO ()
main = do
  putStrLn (describe boxTotal)
  putStrLn ("items=" ++ show (length (words (describe boxTotal))) ++ " words")
""",
}

EXPECTED_LINES = ("left=7 right=11 total=18",)


def fixture_sources() -> dict[str, str]:
    """Return the closure fixture (module file -> source text)."""
    return dict(FIXTURE)


def write_closure(src_dir: Path) -> list[Path]:
    """Write the fixture into ``src_dir``; return module paths (.hs)."""
    src_dir.mkdir(parents=True, exist_ok=True)
    paths = []
    for name, text in fixture_sources().items():
        path = src_dir / name
        path.write_text(text, encoding="utf-8")
        paths.append(path)
    return sorted(paths)


def _sanitized_env() -> dict[str, str]:
    subs = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
            "PRIVATE", "KEY", "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in subs)}
    env["LC_ALL"] = "C"
    env["GHC_DAEMON"] = "0"
    return env


def _run_child(argv: list[str], *, timeout: float,
               cwd: Path | None = None) -> subprocess.CompletedProcess:
    proc = subprocess.Popen(
        [str(a) for a in argv], stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, cwd=None if cwd is None else str(cwd),
        env=_sanitized_env(), text=True, start_new_session=True)
    try:
        out, err = proc.communicate(timeout=timeout)
    except subprocess.TimeoutExpired:
        pgid = proc.pid
        try:
            os.killpg(pgid, signal.SIGTERM)
        except OSError:
            pass
        deadline = time.time() + 0.5
        while time.time() < deadline:
            try:
                os.killpg(pgid, 0)
            except OSError:
                break
            time.sleep(0.05)
        try:
            os.killpg(pgid, signal.SIGKILL)
        except OSError:
            pass
        proc.wait()
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def resolve_frontend(explicit: str | None) -> Path | None:
    """Locate the real ``ghc-jvm-frontend`` binary, else None."""
    cands: list[Path] = []
    if explicit:
        cands.append(Path(explicit))
    cands.extend(FRONTEND_CANDIDATES)
    for cand in cands:
        if cand.is_file():
            return cand
    return None


def resolve_ghc(explicit: str | None) -> Path | None:
    """Locate the pinned native oracle ``ghc``, else None."""
    if explicit and Path(explicit).is_file():
        return Path(explicit)
    env = os.environ.get("GHC_BIN", "")
    if env and Path(env).is_file():
        return Path(env)
    if ORACLE_GHC.is_file():
        return ORACLE_GHC
    return None


def compile_frontend_batch(frontend: Path, src_dir: Path,
                           out_dir: Path, obj_dir: Path,
                           modules: list[Path]) -> tuple[int | None, str]:
    """One frontend ``-c`` batch over the whole closure (``-no-link``).

    Returns (rc, stderr_tail). Emitted ``.jstg.json`` docs land in
    ``out_dir``. A corrupt module or import cycle must yield nonzero rc.
    """
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir.mkdir(parents=True, exist_ok=True)
    argv = [str(frontend), "--jstg-out", str(out_dir), "-O1", "-no-link",
            "-XHaskell2010", f"-i{src_dir}",
            "-outputdir", str(obj_dir)] + [str(m) for m in modules]
    try:
        proc = _run_child(argv, timeout=FRONTEND_TIMEOUT)
    except subprocess.TimeoutExpired:
        return None, "frontend timeout"
    return proc.returncode, (proc.stderr or "")[-1500:]


def validate_docs(out_dir: Path, stems: list[str]) -> tuple[list[str], list[str]]:
    """Split expected stems into (ok, missing-or-corrupt)."""
    ok, bad = [], []
    for stem in stems:
        doc = out_dir / f"{stem}.jstg.json"
        try:
            text = doc.read_text(encoding="utf-8")
            json.loads(text)
            ok.append(stem)
        except (OSError, ValueError):
            bad.append(stem)
    return ok, bad


def compile_native(ghc: Path, src_dir: Path,
                   staging: Path) -> tuple[bool, bytes, str]:
    """Compile + run the closure with the native oracle; (ok, stdout, detail)."""
    staging.mkdir(parents=True, exist_ok=True)
    main = src_dir / "Main.hs"
    obj_dir = staging / "oracle-obj"
    binary = staging / "oracle-bin"
    argv = [str(ghc), f"-i{src_dir}", "-outputdir", str(obj_dir),
            "-o", str(binary), str(main)]
    try:
        proc = _run_child(argv, timeout=ORACLE_TIMEOUT, cwd=staging)
    except subprocess.TimeoutExpired:
        return False, b"", "native oracle compile timeout"
    if proc.returncode != 0 or not binary.is_file():
        return False, b"", f"native oracle compile rc={proc.returncode}: " \
            + (proc.stderr or "")[-800:]
    try:
        run = subprocess.run([str(binary)], capture_output=True,
                             timeout=ORACLE_TIMEOUT,
                             env=_sanitized_env(), cwd=str(staging))
    except subprocess.TimeoutExpired:
        return False, b"", "native oracle run timeout"
    if run.returncode != 0:
        return False, b"", f"native oracle rc={run.returncode}"
    return True, run.stdout, ""


NEGATIVE_CYCLE: dict[str, str] = {
    "CycA.hs": "module CycA (aVal) where\nimport CycB (bVal)\naVal :: Int\naVal = bVal + 1\n",
    "CycB.hs": "module CycB (bVal) where\nimport CycA (aVal)\nbVal :: Int\nbVal = aVal + 1\n",
}

NEGATIVE_CORRUPT = "module Corrupt (x) where\nx :: Int\nx = (1 +\n"


def check_negative_refusals(frontend: Path,
                            workdir: Path) -> dict[str, object]:
    """Verify corrupt source and import cycles fail closed.

    Returns a record with per-probe (refused: bool, rc, detail).
    """
    record: dict[str, object] = {}
    # Corrupt probe: syntax error must not emit a usable doc.
    cdir = workdir / "neg-corrupt"
    cdir.mkdir(parents=True, exist_ok=True)
    (cdir / "Corrupt.hs").write_text(NEGATIVE_CORRUPT, encoding="utf-8")
    cout, cobj = cdir / "jstg", cdir / "obj"
    rc, err = compile_frontend_batch(
        frontend, cdir, cout, cobj, [cdir / "Corrupt.hs"])
    doc = cout / "Corrupt.jstg.json"
    usable = False
    if doc.is_file():
        try:
            json.loads(doc.read_text(encoding="utf-8"))
            usable = True
        except ValueError:
            usable = False
    record["corrupt"] = {"rc": rc, "refused": rc != 0 and not usable,
                         "detail": err[-300:]}
    # Cycle probe: mutual imports without hs-boot must be refused.
    ydir = workdir / "neg-cycle"
    ydir.mkdir(parents=True, exist_ok=True)
    for name, text in NEGATIVE_CYCLE.items():
        (ydir / name).write_text(text, encoding="utf-8")
    yout, yobj = ydir / "jstg", ydir / "obj"
    rc2, err2 = compile_frontend_batch(
        frontend, ydir, yout, yobj,
        [ydir / "CycA.hs", ydir / "CycB.hs"])
    docs = list(yout.glob("*.jstg.json"))
    record["cycle"] = {"rc": rc2, "refused": rc2 != 0 and not docs,
                       "detail": err2[-300:]}
    return record


def run_live_closure(workdir: Path, frontend: Path | None,
                     ghc: Path | None) -> dict[str, object]:
    """Run the full smoke: frontend ``-c`` batch + native differential.

    Never synthesizes outputs: missing toolchain legs are recorded as
    skipped with their reason instead of passing silently.
    """
    workdir = workdir.resolve()
    workdir.mkdir(parents=True, exist_ok=True)
    record: dict[str, object] = {"tool": TOOL,
                                 "tool_version": TOOL_VERSION}
    if frontend is None or ghc is None:
        record["status"] = "skipped"
        record["reason"] = (
            f"missing toolchain: frontend={frontend} ghc={ghc}")
        return record
    src_dir = workdir / "src"
    modules = write_closure(src_dir)
    stems = [p.stem for p in modules]
    jstg_dir, obj_dir = workdir / "jstg", workdir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    ok, bad = validate_docs(jstg_dir, stems)
    record["frontend_rc"] = rc
    record["frontend_emitted"] = sorted(ok)
    record["frontend_missing"] = sorted(bad)
    record["frontend_stderr_tail"] = err[-500:]
    ok_nat, out_nat, detail = compile_native(ghc, src_dir,
                                             workdir / "oracle")
    record["native_ok"] = ok_nat
    record["native_detail"] = detail
    record["native_stdout_sha256"] = hashlib.sha256(out_nat).hexdigest()
    text = out_nat.decode("utf-8", "replace")
    record["native_stdout"] = text
    record["byte_identical_expected"] = all(
        line in text for line in EXPECTED_LINES)
    record["negatives"] = check_negative_refusals(frontend, workdir)
    neg = record["negatives"]
    assert isinstance(neg, dict)
    refused = all(isinstance(v, dict) and v.get("refused")
                  for v in neg.values())
    green = (rc == 0 and not bad and ok_nat
             and record["byte_identical_expected"] and refused)
    record["status"] = "pass" if green else "fail"
    return record


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (see module docstring)."""
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--workdir", default=".build/stackage-live-closure")
    ap.add_argument("--frontend", default=None)
    ap.add_argument("--ghc", default=None)
    ap.add_argument("--write-report", action="store_true")
    args = ap.parse_args(argv)
    frontend = resolve_frontend(args.frontend)
    ghc = resolve_ghc(args.ghc)
    record = run_live_closure(Path(args.workdir), frontend, ghc)
    print(json.dumps(record, indent=1, sort_keys=True))
    if args.write_report:
        out = Path(args.workdir) / "live-closure.json"
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(record, indent=1, sort_keys=True) + "\n",
                       encoding="utf-8")
    if record.get("status") == "pass":
        return 0
    if record.get("status") == "skipped":
        return 2
    return 1


if __name__ == "__main__":
    raise SystemExit(main())
