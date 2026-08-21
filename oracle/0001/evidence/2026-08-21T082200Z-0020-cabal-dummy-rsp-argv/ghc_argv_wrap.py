#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Temp fail-closed GHC wrapper for Cabal Dummy rsp probes.

Logs argv, copies/expands @response files, injects
-fwrite-if-self-recomp-flags on compile invocations only, then execs
PROBE_REAL_GHC. Never used by the live native-ghc recipe.
"""
from __future__ import annotations

import json
import os
import re
import sys
from pathlib import Path

DENY = re.compile(
    r"(?i)(key|token|secret|password|passwd|credential|cookie|authorization|"
    r"aws_|ssh_|github|gitlab|openai|anthropic|grok|xai|netrc|pgp|gpg|"
    r"askpass|nix_ssl)"
)
FWRITE = "-fwrite-if-self-recomp-flags"


def die(msg: str, code: int = 2) -> None:
    print(f"PROBE_GHC_WRAP: {msg}", file=sys.stderr)
    raise SystemExit(code)


def unescape_cabal_rsp_line(line: str) -> str:
    out: list[str] = []
    i = 0
    s = line.rstrip("\n")
    while i < len(s):
        if s[i] == "\\" and i + 1 < len(s):
            out.append(s[i + 1])
            i += 2
            continue
        out.append(s[i])
        i += 1
    return "".join(out)


def expand_argv(argv: list[str], logdir: Path, seq: int) -> tuple[list[str], list[dict]]:
    expanded: list[str] = []
    records: list[dict] = []
    for arg in argv:
        if not arg.startswith("@") or len(arg) == 1:
            expanded.append(arg)
            continue
        src = Path(arg[1:])
        if not src.is_file():
            die(f"response file missing: {src}")
        dest = logdir / f"{seq:04d}-{src.name}"
        dest.write_bytes(src.read_bytes())
        raw = dest.read_text(encoding="utf-8", errors="replace")
        inner = [unescape_cabal_rsp_line(line) for line in raw.splitlines() if line != ""]
        records.append(
            {
                "arg": arg,
                "src": str(src),
                "copy": str(dest),
                "bytes": dest.stat().st_size,
                "n_args": len(inner),
            }
        )
        expanded.extend(inner)
    return expanded, records


def is_compile(argv: list[str]) -> bool:
    if any(a in {"--numeric-version", "--info", "--supported-languages", "--print-libdir", "--version"} for a in argv):
        return False
    if "-e" in argv:
        return False
    if "--make" in argv or "-c" in argv:
        return True
    return any(a.endswith((".hs", ".lhs", ".hsc")) for a in argv)


def secret_hit(text: str) -> str | None:
    m = DENY.search(text)
    return m.group(0) if m else None


def main() -> None:
    real = os.environ.get("PROBE_REAL_GHC")
    logdir_s = os.environ.get("PROBE_LOGDIR")
    if not real:
        die("PROBE_REAL_GHC unset")
    if not logdir_s:
        die("PROBE_LOGDIR unset")
    real_p = Path(real)
    if not real_p.is_file():
        die(f"real ghc missing: {real}")
    logdir = Path(logdir_s)
    logdir.mkdir(parents=True, exist_ok=True)

    argv = sys.argv[1:]
    blob = "\n".join(argv)
    hit = secret_hit(blob)
    if hit:
        die(f"secret-like argv rejected ({hit})")
    for k, v in os.environ.items():
        if secret_hit(k) or secret_hit(v):
            # Presence of denied env is fail-closed: do not exec.
            # Cabal child should have been sanitized by the runner.
            die(f"secret-like environment rejected ({k})")

    seq_path = logdir / "seq"
    seq = int(seq_path.read_text(encoding="utf-8")) if seq_path.is_file() else 0
    seq += 1
    seq_path.write_text(str(seq) + "\n", encoding="utf-8")

    expanded, rsp_records = expand_argv(argv, logdir, seq)
    compile_inv = is_compile(expanded)
    injected = False
    exec_argv = list(expanded)
    if compile_inv and FWRITE not in exec_argv:
        exec_argv.append(FWRITE)
        injected = True

    rec = {
        "seq": seq,
        "raw_argv": argv,
        "expanded_argv": expanded,
        "exec_argv": exec_argv,
        "response_files": rsp_records,
        "compile": compile_inv,
        "injected_fwrite": injected,
        "real_ghc": real,
        "cwd": os.getcwd(),
    }
    (logdir / f"{seq:04d}-argv.json").write_text(json.dumps(rec, indent=2) + "\n", encoding="utf-8")
    os.execv(real, [real, *exec_argv])


if __name__ == "__main__":
    main()
