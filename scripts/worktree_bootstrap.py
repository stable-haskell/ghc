#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Copy untracked gate inputs into a worktree (D10). Never creates a .cache symlink.

B3R-2: APFS clone via ``cp -Rc`` for directory inputs; refuse when free space
is below the RESOURCE-BUDGETS single-worktree soft floor (20 GiB).
B3R-9: refuse the main working tree; never delete an existing destination
without ``--force`` (which prints a dry-run listing first).
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# Listed explicitly in make worktree-bootstrap / BUILD-LAYOUT.md (B3-3).
# Never whole .cache; never a symlink.
GATE_INPUTS: tuple[tuple[str, str], ...] = (
    ("file", "patches/ghc/sentinel/build/Sentinel.o"),
    ("file", "patches/ghc/sentinel/build/Sentinel.hi"),
    (
        "file",
        "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/Hub.o",
    ),
    (
        "file",
        "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/Hub.o",
    ),
    (
        "file",
        ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/"
        "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc",
    ),
    (
        "dir",
        ".cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14",
    ),
)

# docs/operations/RESOURCE-BUDGETS.md — single worktree soft floor.
FREE_SPACE_FLOOR_BYTES = 20 * 1024 * 1024 * 1024


def free_bytes(path: Path) -> int:
    """Available bytes on the volume hosting ``path``."""
    st = os.statvfs(path)
    return int(st.f_bavail) * int(st.f_frsize)


def is_main_working_tree(dest: Path) -> bool:
    """True when ``dest`` is a main working tree (not a linked worktree)."""
    try:
        common = subprocess.run(
            ["git", "rev-parse", "--git-common-dir"],
            cwd=str(dest),
            capture_output=True,
            text=True,
            check=True,
        ).stdout.strip()
        git_dir = subprocess.run(
            ["git", "rev-parse", "--git-dir"],
            cwd=str(dest),
            capture_output=True,
            text=True,
            check=True,
        ).stdout.strip()
    except (subprocess.CalledProcessError, FileNotFoundError):
        return False
    common_p = Path(common)
    git_p = Path(git_dir)
    if not common_p.is_absolute():
        common_p = (dest / common_p).resolve()
    else:
        common_p = common_p.resolve()
    if not git_p.is_absolute():
        git_p = (dest / git_p).resolve()
    else:
        git_p = git_p.resolve()
    return common_p == git_p


def copy_file(src: Path, dest: Path) -> None:
    # Refuse a symlink destination BEFORE writing: copy2 would follow it
    # and overwrite the link target outside dest, and only then notice.
    if dest.is_symlink():
        raise SystemExit(f"REFUSE: destination is a symlink: {dest}")
    dest.parent.mkdir(parents=True, exist_ok=True)
    # Destination must already be cleared by the force/exist policy.
    shutil.copy2(src, dest, follow_symlinks=True)
    if dest.is_symlink():
        dest.unlink()
        raise SystemExit(f"REFUSE: destination became a symlink: {dest}")


def clone_or_copy_tree(src: Path, dest: Path) -> str:
    """Materialise ``src`` at ``dest`` preferring APFS clone (``cp -Rc``).

    Returns ``"clone"`` or ``"copy"`` describing which path succeeded.
    """
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists() or dest.is_symlink():
        raise SystemExit(
            f"REFUSE: destination already exists (internal): {dest}"
        )
    # APFS clonefile via BSD/GNU cp -c (macOS). Costs no extra blocks when
    # clone succeeds; still produces regular files, not symlinks (D10/IF-2).
    cloned = subprocess.run(
        ["cp", "-Rc", str(src), str(dest)],
        capture_output=True,
        text=True,
    )
    if cloned.returncode == 0 and dest.exists() and not dest.is_symlink():
        return "clone"
    # Fall back to a byte copy only when clone is unavailable.
    if dest.exists() or dest.is_symlink():
        if dest.is_dir() and not dest.is_symlink():
            shutil.rmtree(dest)
        else:
            dest.unlink(missing_ok=True)
    shutil.copytree(src, dest, symlinks=False, ignore_dangling_symlinks=False)
    if dest.is_symlink():
        shutil.rmtree(dest, ignore_errors=True)
        raise SystemExit(f"REFUSE: destination became a symlink: {dest}")
    return "copy"


def _remove_dest(dest: Path) -> None:
    """Remove a destination path that --force has already listed."""
    if dest.is_symlink():
        dest.unlink()
    elif dest.is_dir():
        shutil.rmtree(dest)
    elif dest.exists():
        dest.unlink()


def configure_hooks_path(dest: Path) -> str:
    """Set ``core.hooksPath=.githooks`` when dest is a git checkout with the hook.

    Returns ``"set"``, ``"skip-no-git"``, or ``"skip-missing-hook"``.
    """
    hooks_msg = dest / ".githooks" / "commit-msg"
    if not hooks_msg.is_file():
        return "skip-missing-hook"
    try:
        subprocess.run(
            ["git", "rev-parse", "--git-dir"],
            cwd=str(dest),
            capture_output=True,
            check=True,
        )
    except (subprocess.CalledProcessError, FileNotFoundError):
        return "skip-no-git"
    subprocess.run(
        ["git", "config", "core.hooksPath", ".githooks"],
        cwd=str(dest),
        check=True,
    )
    return "set"


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument(
        "--donor",
        type=Path,
        default=None,
        help="Donor tree that already holds the gate products (required unless GHC_JVM_DONOR is set)",
    )
    p.add_argument(
        "--dest",
        type=Path,
        default=ROOT,
        help="Destination worktree root (default: this repository)",
    )
    p.add_argument(
        "--also-cache",
        action="store_true",
        help="REFUSED: historical hazard; keeping the flag to fail closed with a clear message",
    )
    p.add_argument(
        "--list-inputs",
        action="store_true",
        help="Print GATE_INPUTS (kind\\trelpath) and exit 0",
    )
    p.add_argument(
        "--force",
        action="store_true",
        help="Replace existing destination inputs after printing a dry-run listing",
    )
    p.add_argument(
        "--dry-run",
        action="store_true",
        help="List planned copies / replacements and exit without writing",
    )
    args = p.parse_args(argv)

    if args.list_inputs:
        for kind, rel in GATE_INPUTS:
            print(f"{kind}\t{rel}")
        return 0

    if args.also_cache:
        print(
            "REFUSE: worktree-bootstrap must never create or copy a .cache symlink "
            "(D10 / IF-2). Copy only the listed gate inputs.",
            file=sys.stderr,
        )
        return 2

    donor = args.donor
    if donor is None:
        env = os.environ.get("GHC_JVM_DONOR")
        if not env:
            print(
                "usage: worktree_bootstrap.py --donor /path/to/main-tree "
                "(or set GHC_JVM_DONOR)",
                file=sys.stderr,
            )
            return 2
        donor = Path(env)
    donor = donor.resolve()
    dest = args.dest.resolve()

    if not donor.is_dir():
        print(f"REFUSE: donor is not a directory: {donor}", file=sys.stderr)
        return 2
    if dest == donor:
        print("REFUSE: dest must differ from donor", file=sys.stderr)
        return 2
    if is_main_working_tree(dest):
        print(
            f"REFUSE: dest is the main working tree ({dest}); "
            "bootstrap only into a linked worktree",
            file=sys.stderr,
        )
        return 2

    probe = dest
    while not probe.exists():
        probe = probe.parent
    avail = free_bytes(probe)
    if avail < FREE_SPACE_FLOOR_BYTES:
        print(
            f"REFUSE: free space {avail} bytes below floor "
            f"{FREE_SPACE_FLOOR_BYTES} (RESOURCE-BUDGETS 20 GiB soft per worktree)",
            file=sys.stderr,
        )
        return 2

    existing: list[str] = []
    for _kind, rel in GATE_INPUTS:
        target = dest / rel
        if target.exists() or target.is_symlink():
            existing.append(rel)

    if existing and not args.force and not args.dry_run:
        print(
            "REFUSE: destination already has gate inputs; "
            "pass --force (prints a dry-run listing) or --dry-run",
            file=sys.stderr,
        )
        for rel in existing:
            print(f"  exists {rel}", file=sys.stderr)
        return 2

    if args.force or args.dry_run:
        print("worktree-bootstrap dry-run listing:")
        for kind, rel in GATE_INPUTS:
            src = donor / rel
            target = dest / rel
            action = "replace" if (target.exists() or target.is_symlink()) else "create"
            present = "present" if (
                (kind == "file" and src.is_file())
                or (kind == "dir" and src.is_dir())
            ) else "MISSING"
            print(f"  {action}\t{kind}\t{rel}\tdonor={present}")
        if args.dry_run and not args.force:
            return 0
        if args.dry_run and args.force:
            # --dry-run wins: list only.
            return 0

    missing: list[str] = []
    for kind, rel in GATE_INPUTS:
        src = donor / rel
        target = dest / rel
        if kind == "file":
            if not src.is_file():
                missing.append(rel)
                continue
            if target.exists() or target.is_symlink():
                if not args.force:
                    raise SystemExit(f"REFUSE: exists without --force: {target}")
                _remove_dest(target)
            copy_file(src, target)
        elif kind == "dir":
            if not src.is_dir():
                missing.append(rel)
                continue
            if target.exists() or target.is_symlink():
                if not args.force:
                    raise SystemExit(f"REFUSE: exists without --force: {target}")
                _remove_dest(target)
            mode = clone_or_copy_tree(src, target)
            print(f"copied {rel} ({mode})")
            continue
        else:
            raise SystemExit(f"internal: unknown GATE_INPUTS kind {kind!r}")
        print(f"copied {rel}")

    if missing:
        for rel in missing:
            print(f"missing donor product: {rel}", file=sys.stderr)
        return 1

    # Hard refuse if a prior operator left a .cache symlink in dest.
    cache = dest / ".cache"
    if cache.is_symlink():
        print(
            f"REFUSE: {cache} is a symlink; remove it before relying on this worktree "
            "(worktree-bootstrap will not create or replace .cache).",
            file=sys.stderr,
        )
        return 2

    # W1.GOV-trailer-check IWFU: tracked hooks under .githooks.
    hook_status = configure_hooks_path(dest)
    if hook_status == "set":
        print("worktree-bootstrap: core.hooksPath=.githooks")
    elif hook_status == "skip-missing-hook":
        print(
            "worktree-bootstrap: warning: .githooks/commit-msg missing; "
            "core.hooksPath not set",
            file=sys.stderr,
        )
    # skip-no-git: hermetic tests use plain dirs; linked worktrees always set.

    print("worktree-bootstrap: ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
