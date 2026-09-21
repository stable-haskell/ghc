#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Protect Nix GC roots under .cache and clean only disposable entries (IN-1 redo).

Authoritative discovery (IF-1): enumerate ``/nix/var/nix/gcroots/auto``, resolve
each link, and treat every target whose path lies under this tree's real
``.cache`` (any depth) as protected.

Symlink safety (IF-2): if ``.cache`` itself is a symlink, refuse to traverse it
and only remove the link. If the real path of ``.cache`` lies outside the tree,
refuse entirely (exit non-zero, delete nothing).

Fail-closed (IF-3): any enumeration, resolution, or move error exits non-zero
and deletes nothing. Unreadable entries are not classified as disposable.
"""
from __future__ import annotations

import argparse
import os
import shutil
import sys
from pathlib import Path


def _auto_dir() -> Path:
    return Path(os.environ.get("NIX_GCROOTS_AUTO", "/nix/var/nix/gcroots/auto"))


def _repo_cache(root: Path) -> Path:
    return root / ".cache"


def refuse_symlink_or_escape(root: Path) -> str | None:
    """Return a refusal reason, or None if ``.cache`` is a safe real directory.

    When ``.cache`` is a symlink the caller must only unlink the link — this
    function still returns a reason so ``clean`` can take that branch without
    walking through the link.
    """
    cache = _repo_cache(root)
    if not cache.exists() and not cache.is_symlink():
        return None
    if cache.is_symlink():
        return "symlink"
    try:
        real = cache.resolve(strict=True)
        repo_real = root.resolve(strict=True)
    except OSError as e:
        raise SystemExit(f"REFUSE: cannot resolve .cache: {e}") from e
    try:
        real.relative_to(repo_real)
    except ValueError:
        raise SystemExit(
            f"REFUSE: .cache real path {real} is outside tree {repo_real}"
        ) from None
    return None


def _norm_cache_path(path: Path) -> Path:
    """Absolute path under the real tree without following a final symlink."""
    return path.parent.resolve() / path.name


def protected_targets(cache_real: Path, auto: Path) -> set[Path]:
    """Targets of auto GC roots whose link text lies under ``cache_real``.

    Uses the path recorded in the auto root, normalized via the parent directory
    (so a final store symlink is not followed into ``/nix/store``).
    """
    if not auto.is_dir():
        raise SystemExit(f"REFUSE: cannot enumerate gcroots auto dir {auto}")
    out: set[Path] = set()
    try:
        entries = sorted(auto.iterdir())
    except OSError as e:
        raise SystemExit(f"REFUSE: cannot list {auto}: {e}") from e
    for link in entries:
        try:
            raw = os.readlink(link)
        except OSError as e:
            raise SystemExit(f"REFUSE: cannot readlink {link}: {e}") from e
        target = Path(raw)
        if not target.is_absolute():
            target = link.parent / target
        try:
            normalized = _norm_cache_path(target)
        except OSError as e:
            raise SystemExit(f"REFUSE: cannot normalize {link} -> {target}: {e}") from e
        try:
            normalized.relative_to(cache_real)
        except ValueError:
            continue
        out.add(normalized)
    return out


def _is_protected(path: Path, protected: set[Path]) -> bool:
    """True if ``path`` is a protected target or an ancestor of one."""
    for p in protected:
        if path == p:
            return True
        try:
            p.relative_to(path)
            return True
        except ValueError:
            continue
    return False


def clean(root: Path, *, auto: Path | None = None, dry_run: bool = False) -> int:
    """Remove disposable ``.cache`` entries; never destroy registered roots."""
    auto = auto or _auto_dir()
    cache = _repo_cache(root)
    kind = refuse_symlink_or_escape(root)
    if kind == "symlink":
        print(f"clean: .cache is a symlink -> {os.readlink(cache)}; removing link only")
        if not dry_run:
            cache.unlink()
        return 0
    if not cache.exists():
        print("clean: no .cache; nothing to do")
        return 0
    try:
        cache_real = cache.resolve(strict=True)
    except OSError as e:
        raise SystemExit(f"REFUSE: cannot resolve .cache: {e}") from e

    try:
        protected = protected_targets(cache_real, auto)
    except SystemExit:
        raise

    print(f"clean: {len(protected)} auto-root target(s) under .cache protected")
    removed = 0
    # Walk bottom-up so directories can be removed after their disposable children.
    try:
        for dirpath, dirnames, filenames in os.walk(cache_real, topdown=False, followlinks=False):
            base = Path(dirpath)
            # Symlinks to directories appear in dirnames; treat them as leaf links.
            for name in list(dirnames):
                path = base / name
                if path.is_symlink():
                    dirnames.remove(name)
                    filenames = (*filenames, name)
            for name in filenames:
                path = _norm_cache_path(base / name)
                if _is_protected(path, protected):
                    continue
                if dry_run:
                    print(f"clean: would remove {path}")
                else:
                    try:
                        if path.is_symlink() or path.is_file():
                            path.unlink()
                        elif path.is_dir():
                            shutil.rmtree(path)
                        else:
                            path.unlink()
                    except OSError as e:
                        raise SystemExit(f"REFUSE: cannot remove {path}: {e}") from e
                removed += 1
            for name in dirnames:
                path = _norm_cache_path(base / name)
                if _is_protected(path, protected):
                    continue
                try:
                    if any(path.iterdir()):
                        continue
                except OSError as e:
                    raise SystemExit(f"REFUSE: cannot inspect {path}: {e}") from e
                if dry_run:
                    print(f"clean: would remove dir {path}")
                else:
                    try:
                        path.rmdir()
                    except OSError as e:
                        raise SystemExit(f"REFUSE: cannot rmdir {path}: {e}") from e
                removed += 1
    except SystemExit:
        raise
    except OSError as e:
        raise SystemExit(f"REFUSE: walk failed under {cache_real}: {e}") from e

    print(f"clean: removed {removed} disposable path(s)")
    return 0


def protect(root: Path, *, auto: Path | None = None) -> int:
    """Report protected auto-root targets under .cache (authoritative list).

    Does not mutate the main tree's nix-store roots. Idempotent listing for
    operators; clean consults the same discovery path.
    """
    auto = auto or _auto_dir()
    kind = refuse_symlink_or_escape(root)
    if kind == "symlink":
        print("protect: .cache is a symlink; refuse deep protect (remove link via clean)")
        return 0
    cache = _repo_cache(root)
    if not cache.exists():
        print("protect: no .cache")
        return 0
    cache_real = cache.resolve(strict=True)
    protected = protected_targets(cache_real, auto)
    for p in sorted(protected):
        print(f"protect: keep {p}")
    print(f"protect: {len(protected)} auto-root target(s) under .cache")
    return 0


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--root", type=Path, default=Path.cwd())
    ap.add_argument(
        "--auto-dir",
        type=Path,
        default=None,
        help="Override gcroots auto directory (tests only)",
    )
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_clean = sub.add_parser("clean")
    p_clean.add_argument("--dry-run", action="store_true")
    sub.add_parser("protect")
    args = ap.parse_args(argv)
    auto = args.auto_dir
    try:
        if args.cmd == "clean":
            return clean(args.root.resolve(), auto=auto, dry_run=args.dry_run)
        if args.cmd == "protect":
            return protect(args.root.resolve(), auto=auto)
    except SystemExit as e:
        if isinstance(e.code, int):
            return e.code
        print(str(e), file=sys.stderr)
        return 2
    return 2


if __name__ == "__main__":
    sys.exit(main())
