#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rewrite GHC cabal.project files to local hashed inputs (no git/Hackage)."""
from __future__ import annotations

import argparse
import re
from pathlib import Path

URL = re.compile(
    r"(?m)^( *)https://hackage\.haskell\.org/package/[^ \n]+\.tar\.gz"
)

LOCATION_MAP = {
    "https://github.com/stable-haskell/Cabal.git": "cabal",
    "https://github.com/stable-haskell/hackage-security.git": "hackage-security",
    "https://github.com/stable-haskell/hsc2hs.git": "hsc2hs",
    "https://github.com/stable-haskell/hpc-bin.git": "hpc-bin",
}

HACKAGE_SECURITY_DEFAULT_SUB = "hackage-security"
STAGE1_INDEX_TARBALLS = (
    "hpc-0.7.0.2.tar.gz",
    "happy-lib-2.1.7.tar.gz",
    "happy-2.1.7.tar.gz",
    "alex-3.5.4.0.tar.gz",
)


def parse_srp_block(lines: list[str], start: int) -> tuple[dict[str, object], int]:
    i = start + 1
    loc: str | None = None
    subdirs: list[str] = []
    in_subdir = False
    while i < len(lines):
        raw = lines[i]
        stripped = raw.strip()
        if stripped == "source-repository-package":
            break
        if stripped and not raw.startswith((" ", "\t")):
            break
        if not stripped:
            i += 1
            break
        if stripped.startswith("location:"):
            loc = stripped.split(":", 1)[1].strip()
            in_subdir = False
        elif stripped.startswith("tag:") or stripped.startswith("type:"):
            in_subdir = False
        elif stripped.startswith("subdir:"):
            in_subdir = True
            rest = stripped.split(":", 1)[1].strip()
            if rest:
                subdirs.append(rest)
        elif in_subdir:
            subdirs.append(stripped)
        i += 1
    if loc is None:
        raise SystemExit("source-repository-package without location")
    return {"loc": loc, "subdirs": subdirs}, i


def render_packages(block: dict[str, object], roots: dict[str, str]) -> str:
    loc = str(block["loc"])
    key = LOCATION_MAP.get(loc)
    if key is None:
        raise SystemExit(f"unmapped source-repository-package {loc}")
    root = roots[key].rstrip("/")
    subdirs = list(block["subdirs"])  # type: ignore[arg-type]
    if not subdirs:
        if key == "hackage-security":
            subdirs = [HACKAGE_SECURITY_DEFAULT_SUB]
        else:
            return f"packages:\n  {root}\n"
    lines = ["packages:"]
    for sub in subdirs:
        lines.append(f"  {root}/{sub}")
    return "\n".join(lines) + "\n"


def srp_to_packages(text: str, roots: dict[str, str]) -> str:
    lines = text.splitlines(keepends=True)
    out: list[str] = []
    i = 0
    while i < len(lines):
        if lines[i].strip() == "source-repository-package":
            block, i = parse_srp_block(lines, i)
            out.append(render_packages(block, roots))
            continue
        out.append(lines[i])
        i += 1
    result = "".join(out)
    if re.search(r"(?m)^source-repository-package\s*$", result) or re.search(
        r"(?m)^  type: git\s*$", result
    ):
        raise SystemExit("leftover git source-repository-package after rewrite")
    return result


def rewrite_file(path: Path, roots: dict[str, str], tarball_dir: Path) -> None:
    text = path.read_text(encoding="utf-8")
    text = srp_to_packages(text, roots)

    def sub_url(match: re.Match[str]) -> str:
        indent = match.group(1)
        url = match.group(0).strip()
        name = url.rsplit("/", 1)[-1]
        local = tarball_dir / name
        if not local.is_file():
            raise SystemExit(f"missing hashed tarball {local} for {url}")
        return f"{indent}{local}"

    text = URL.sub(sub_url, text)
    if path.name == "cabal.project.stage1":
        text = inject_stage1_index_units(text, tarball_dir)
    path.write_text(text, encoding="utf-8")


def inject_stage1_hpc(text: str, tarball_dir: Path) -> str:
    """Keep the hpc-only name; stage1 injects the full index-unit set."""
    return inject_stage1_index_units(text, tarball_dir)


def inject_stage1_index_units(text: str, tarball_dir: Path) -> str:
    """Add hashed CI stage1 index units as packages: paths (not a 01-index)."""
    missing: list[str] = []
    add: list[str] = []
    present = set(text.splitlines())
    for name in STAGE1_INDEX_TARBALLS:
        local = tarball_dir / name
        if not local.is_file():
            missing.append(str(local))
            continue
        line = f"  {local}"
        if line not in present:
            add.append(line)
    if missing:
        raise SystemExit(
            "missing hashed tarball for stage1 index units: " + ",".join(missing)
        )
    if not add:
        return text
    needle = "packages:\n"
    idx = text.find(needle)
    if idx < 0:
        raise SystemExit("cabal.project.stage1 has no packages: stanza")
    return text[:idx] + needle + "\n".join(add) + "\n" + text[idx + len(needle) :]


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
    for proj in sorted(root.glob("cabal.project.stage*")):
        rewrite_file(proj, roots, tarball_dir)
        print(f"patched {proj}")
    leftover = []
    for proj in sorted(root.glob("cabal.project.stage*")):
        text = proj.read_text(encoding="utf-8")
        if re.search(r"(?m)^source-repository-package\s*$", text):
            leftover.append(str(proj))
    if leftover:
        raise SystemExit("leftover source-repository-package in " + ",".join(leftover))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
