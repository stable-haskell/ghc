#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rewrite GHC cabal.project files to local hashed inputs (no git/Hackage)."""
from __future__ import annotations

import argparse
import re
from pathlib import Path

SRP = re.compile(
    r"source-repository-package\n"
    r"  type: git\n"
    r"  location: (?P<loc>[^\n]+)\n"
    r"  tag: [^\n]+\n"
    r"  subdir:(?P<sub>(?:\n          [^\n]+)+)\n?",
    re.MULTILINE,
)
URL = re.compile(
    r"(?m)^( *)https://hackage\.haskell\.org/package/[^ \n]+\.tar\.gz"
)

LOCATION_MAP = {
    "https://github.com/stable-haskell/Cabal.git": "cabal",
    "https://github.com/stable-haskell/hackage-security.git": "hackage-security",
    "https://github.com/stable-haskell/hsc2hs.git": "hsc2hs",
    "https://github.com/stable-haskell/hpc-bin.git": "hpc-bin",
}


def srp_to_packages(text: str, roots: dict[str, str]) -> str:
    def repl(match: re.Match[str]) -> str:
        loc = match.group("loc")
        key = LOCATION_MAP.get(loc)
        if key is None:
            raise SystemExit(f"unmapped source-repository-package {loc}")
        root = roots[key]
        subdirs = [s.strip() for s in match.group("sub").splitlines() if s.strip()]
        lines = ["packages:"] + [f"  {root}/{sub}" for sub in subdirs]
        return "\n".join(lines) + "\n"

    return SRP.sub(repl, text)


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--cabal-src", required=True)
    parser.add_argument("--hsc2hs-src", required=True)
    parser.add_argument("--hackage-security-src", required=True)
    parser.add_argument("--hpc-bin-src", required=True)
    parser.add_argument("--tarball-dir", required=True)
    parser.add_argument("--root", default=".")
    args = parser.parse_args()
    roots = {
        "cabal": args.cabal_src,
        "hsc2hs": args.hsc2hs_src,
        "hackage-security": args.hackage_security_src,
        "hpc-bin": args.hpc_bin_src,
    }
    tarball_dir = Path(args.tarball_dir)
    root = Path(args.root)

    def sub_url(match: re.Match[str]) -> str:
        indent = match.group(1)
        url = match.group(0).strip()
        name = url.rsplit("/", 1)[-1]
        local = tarball_dir / name
        if not local.is_file():
            raise SystemExit(f"missing hashed tarball {local} for {url}")
        return f"{indent}{local}"

    for proj in sorted(root.glob("cabal.project.stage*")):
        text = proj.read_text(encoding="utf-8")
        text = srp_to_packages(text, roots)
        text = URL.sub(sub_url, text)
        proj.write_text(text, encoding="utf-8")
        print(f"patched {proj}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
