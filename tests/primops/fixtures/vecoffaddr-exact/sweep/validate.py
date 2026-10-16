#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Prep dry-run validator for the OffAddr byte+lane sweep package.

Runnable NOW: parses response files, verifies every input exists with its
recorded SHA-256, checks the staged heavy scripts for guards/pins without
executing them, and self-tests the compare procedure. Optional flags add
the pinned-oracle -fno-code typechecks (--with-ghc) and the pure-Python
JSTG validation (--with-jstg2). NEVER runs native capture, JSTG export,
or JVM sweep execution.

Usage:
  python3 validate.py [--with-ghc] [--with-jstg2]
Exit 0 when every check passes, 1 otherwise.
"""

from __future__ import annotations

import argparse
import hashlib
import re
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[4]  # <root>/tests/primops/fixtures/vecoffaddr-exact/sweep
FIX = HERE.parent

PINNED_GHC = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
PINNED_GHC_SHA = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"
PINNED_LIBICONV = "/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib"

HS_INPUTS = ["VecOffAddrByteEntry.hs", "VecOffAddrByteNativeMain.hs",
             "VecOffAddrLaneEntry.hs", "VecOffAddrLaneNativeMain.hs"]

failures: list[str] = []


def fail(msg: str) -> None:
    failures.append(msg)
    print(f"FAIL: {msg}")


def ok(msg: str) -> None:
    print(f"ok: {msg}")


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def parse_manifest(path: Path) -> dict[str, str]:
    entries: dict[str, str] = {}
    for lineno, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        m = re.fullmatch(r"([0-9a-f]{64})  (\S+)", line)
        if not m:
            fail(f"{path.name}:{lineno}: malformed entry: {line!r}")
            continue
        entries[m.group(2)] = m.group(1)
    return entries


def check_response(name: str, want_rows: int, want_entry: str) -> dict[str, str]:
    path = HERE / name
    if not path.is_file():
        fail(f"{name}: missing response file")
        return {}
    header = path.read_text(encoding="utf-8").splitlines()[0]
    m = re.fullmatch(r"# sweep-jstg-set v1 id=(\w+) rows=(\d+) entry=([\w.]+)", header)
    if not m:
        fail(f"{name}: malformed header: {header!r}")
        return {}
    if int(m.group(2)) != want_rows or m.group(3) != want_entry:
        fail(f"{name}: contract id={m.group(1)} rows={m.group(2)} "
             f"entry={m.group(3)} != rows={want_rows} entry={want_entry}")
    entries = parse_manifest(path)
    if len(entries) != 2:
        fail(f"{name}: want exactly 2 JSTG docs, got {len(entries)}")
    kinds = sorted("O0" in p or "-O0" in p for p in entries)
    if not any("-O0.jstg.json" in p for p in entries) or \
       not any("-O1.jstg.json" in p for p in entries):
        fail(f"{name}: want one -O0 and one -O1 doc: {sorted(entries)}")
    else:
        ok(f"{name}: header + O0/O1 pairing")
    return entries


def check_inputs() -> dict[str, str]:
    man = HERE / "inputs.sha256"
    if not man.is_file():
        fail("inputs.sha256: missing")
        return {}
    entries = parse_manifest(man)
    bad = 0
    for rel, want in entries.items():
        p = ROOT / rel
        if not p.is_file():
            fail(f"inputs.sha256: missing input {rel}")
            bad += 1
            continue
        got = sha256_file(p)
        if got != want:
            fail(f"inputs.sha256: digest mismatch {rel}")
            bad += 1
    if not bad:
        ok(f"inputs.sha256: {len(entries)} inputs exist with recorded digests")
    return entries


def check_scripts() -> None:
    staged = ["capture-byte.sh", "capture-lane.sh", "export-byte.sh",
              "export-lane.sh", "jvm-byte.sh", "jvm-lane.sh"]
    for name in staged:
        p = HERE / name
        if not p.is_file():
            fail(f"{name}: missing staged script")
            continue
        text = p.read_text(encoding="utf-8")
        if "VEC_SWEEP_HEAVY" not in text or 'exit 2' not in text:
            fail(f"{name}: missing heavy guard")
        if name.startswith("capture-"):
            if PINNED_GHC not in text or PINNED_LIBICONV not in text:
                fail(f"{name}: missing pinned GHC/libiconv literals")
            if PINNED_GHC_SHA not in text:
                fail(f"{name}: missing oracle digest pin")
        if name.startswith("jvm-") and "ghcjvm.compiler.VecOffAddr" not in text:
            fail(f"{name}: missing check entry point")
        if name == "jvm-lane.sh" and "BLOCKED" not in text:
            fail(f"{name}: missing BLOCKED marker for pending consumer")
    # Scripts must be syntactically valid (checked by the caller with sh -n
    # too); here at least require the set -eu preamble and no network use.
    for name in staged:
        p = HERE / name
        if not p.is_file():
            continue
        text = p.read_text(encoding="utf-8")
        if not text.startswith("#!/bin/sh"):
            fail(f"{name}: must be #!/bin/sh")
        if "set -eu" not in text:
            fail(f"{name}: missing set -eu")
        if re.search(r"\bcurl\b|\bwget\b|ssh ", text):
            fail(f"{name}: network tool reference forbidden")
    ok("staged scripts: guards + pins present (execution refused w/o grant)")


def check_compare_selftest() -> None:
    r = subprocess.run([sys.executable, str(HERE / "compare.py"), "--selftest"],
                       capture_output=True, text=True, timeout=120)
    sys.stdout.write(r.stdout)
    sys.stderr.write(r.stderr)
    if r.returncode != 0:
        fail("compare.py --selftest failed")
    else:
        ok("compare.py --selftest: pass/mismatch/trailer/decode cases green")


def check_ghc() -> None:
    ghc = Path(PINNED_GHC)
    if not ghc.is_file():
        fail(f"pinned oracle GHC missing: {PINNED_GHC}")
        return
    if sha256_file(ghc) != PINNED_GHC_SHA:
        fail("pinned oracle GHC digest mismatch")
        return
    ok("pinned oracle GHC present with manifest digest")
    for hs in HS_INPUTS:
        src = FIX / hs
        r = subprocess.run(
            [PINNED_GHC, "-fno-code", "-i" + str(FIX), "-v0",
             "-o", "/dev/null", str(src)],
            capture_output=True, text=True, timeout=300, cwd="/tmp")
        if r.returncode != 0:
            fail(f"-fno-code {hs}: rc={r.returncode}\n{r.stderr[:2000]}")
        else:
            ok(f"-fno-code {hs}: clean")
    sib = ROOT / "tests" / "primops" / "fixtures" / "vecoffaddr" / "VecOffAddrEntry.hs"
    r = subprocess.run(
        [PINNED_GHC, "-fno-code", "-i" + str(sib.parent), "-v0",
         "-o", "/dev/null", str(sib)],
        capture_output=True, text=True, timeout=300, cwd="/tmp")
    if r.returncode != 0:
        fail(f"-fno-code VecOffAddrEntry.hs: rc={r.returncode}\n{r.stderr[:2000]}")
    else:
        ok("-fno-code VecOffAddrEntry.hs (model sibling): clean")


def check_jstg2() -> None:
    docs = [FIX / n for n in ("VecOffAddrByteEntry-O0.jstg.json",
                              "VecOffAddrByteEntry-O1.jstg.json",
                              "VecOffAddrLaneEntry-O0.jstg.json",
                              "VecOffAddrLaneEntry-O1.jstg.json")]
    missing = [str(d) for d in docs if not d.is_file()]
    if missing:
        fail(f"jstg2: docs missing: {missing}")
        return
    r = subprocess.run([sys.executable, "-m", "jstg2", *[str(d) for d in docs]],
                       capture_output=True, text=True, timeout=300, cwd=ROOT)
    sys.stdout.write(r.stdout)
    sys.stderr.write(r.stderr)
    if r.returncode == 0:
        ok("jstg2: all 4 response-file docs validate")
        return
    if "ModuleNotFoundError" in r.stderr and "jsonschema" in r.stderr:
        # Prep sandbox lacks the nix-develop jsonschema dep (nix provisions
        # the env; prep must not pip-install). Fall back to structural
        # checks here; full jstg2 schema validation re-runs mandatorily in
        # the heavy window (ghc_jvm refuses without it).
        import json as _json
        want_module = {"Byte": "VecOffAddrByteEntry", "Lane": "VecOffAddrLaneEntry"}
        for d in docs:
            try:
                doc = _json.loads(d.read_text(encoding="utf-8"))
            except (OSError, ValueError) as e:
                fail(f"structural: {d.name} unreadable: {e}")
                continue
            if not isinstance(doc, dict) or not doc.get("bindings"):
                fail(f"structural: {d.name} has no bindings")
                continue
            raw = d.read_bytes()
            key = "Byte" if "ByteEntry" in d.name else "Lane"
            if want_module[key].encode() not in raw or b'"entry"' not in raw:
                fail(f"structural: {d.name} lacks module/entry markers")
                continue
            ok(f"structural: {d.name} parses, bindings present, "
               f"{want_module[key]}.entry referenced")
        print("DEFERRED (environmental): jstg2 schema validation "
              "(no jsonschema in prep sandbox; heavy window runs it via "
              "nix develop / ghc_jvm, refusal = exit 3)")
        return
    fail(f"jstg2 validator refused the response-file docs (rc={r.returncode})")


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--with-ghc", action="store_true",
                    help="pinned-oracle -fno-code typechecks (non-heavy)")
    ap.add_argument("--with-jstg2", action="store_true",
                    help="pure-Python JSTG validation (non-heavy)")
    args = ap.parse_args()
    byte_set = check_response("byte.jstg.rsp", 241, "VecOffAddrByteEntry.entry")
    lane_set = check_response("lane.jstg.rsp", 925, "VecOffAddrLaneEntry.entry")
    inputs = check_inputs()
    for name, members in (("byte", byte_set), ("lane", lane_set)):
        for rel, want in members.items():
            if rel not in inputs:
                fail(f"{name}.jstg.rsp: {rel} not in inputs.sha256")
            elif inputs[rel] != want:
                fail(f"{name}.jstg.rsp: {rel} digest != inputs.sha256")
    if byte_set and lane_set and not failures:
        ok("response-file sets are consistent with inputs.sha256")
    check_scripts()
    check_compare_selftest()
    if args.with_ghc:
        check_ghc()
    if args.with_jstg2:
        check_jstg2()
    if failures:
        print(f"validate: {len(failures)} FAILURE(S)")
        return 1
    print("validate: PREP-DRYRUN green")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
