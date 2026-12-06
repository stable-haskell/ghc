#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Protect Nix GC roots under .cache and clean only disposable entries (IN-1 redo).

Authoritative discovery (IF-1): enumerate ``/nix/var/nix/gcroots/auto``, resolve
each link, and treat every target whose path lies under this tree's real
``.cache`` (any depth) as protected.

Symlink safety (IF-2): if ``.cache`` itself is a symlink, refuse to traverse it
and only remove the link. If the real path of ``.cache`` lies outside the tree,
refuse entirely (exit non-zero, delete nothing).

Symlinked subdirectory (I2-3): if an auto root is *lexically* under ``.cache``
but its parent-resolved form lies outside ``.cache``, refuse clean (do not
silently drop the root and then delete the symlink). Lexical and resolved
forms that both lie under ``.cache`` are both protected so a symlink *inside*
``.cache`` that still points under ``.cache`` keeps its root.

Fail-closed (IF-3): any enumeration, resolution, or move error exits non-zero
and deletes nothing further. Unreadable entries are not classified as disposable.
"""
from __future__ import annotations

import argparse
import os
import shutil
import stat
import sys
from pathlib import Path

# Note [B3 Python Tooling Perf]
# Single-pass O(N) discovery and protection checks. ``protected_targets``
# resolves each auto entry once; per-file parent resolutions during the
# ``clean`` walk are memoized in a call-local cache (many files share a
# parent, so this replaces one ``resolve()`` syscall per file with a dict
# hit); the per-file ``_is_protected`` O(P) scan is replaced by a
# one-time ancestor-prefix index plus O(1) set lookups. Outputs,
# refusal cases, and exit codes are unchanged.
# See Note [B3 Python Tooling Perf].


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


def _cached_resolve(path: Path, memo: dict[Path, Path]) -> Path:
    """Resolve ``path`` once per ``memo`` lifetime; dict hits after that."""
    hit = memo.get(path)
    if hit is None:
        hit = path.resolve()
        memo[path] = hit
    return hit


def _norm_cache_path(
    path: Path, _parent_cache: dict[Path, Path] | None = None
) -> Path:
    """Absolute path under the real tree without following a final symlink.

    When ``_parent_cache`` is given, the parent resolution is memoized so
    a directory walk over many files in one directory pays one
    ``resolve()`` syscall instead of one per file.
    """
    parent = path.parent
    if _parent_cache is None:
        resolved = parent.resolve()
    else:
        resolved = _parent_cache.get(parent)
        if resolved is None:
            resolved = parent.resolve()
            _parent_cache[parent] = resolved
    return resolved / path.name


def _lexical_under_cache(target: Path, cache_real: Path) -> Path | None:
    """If ``target`` names a path under ``.cache``, return it rebased onto ``cache_real``.

    Walks parents until one resolves to ``cache_real``. That tolerates macOS
    ``/var`` vs ``/private/var`` without resolving symlinks *inside* ``.cache``
    (I2-3). Returns None when the link text is not under this tree's ``.cache``.
    """
    cur = Path(os.path.abspath(os.path.normpath(str(target))))
    below: list[str] = []
    memo: dict[Path, Path] = {}
    while True:
        try:
            if _cached_resolve(cur, memo) == cache_real:
                return cache_real.joinpath(*reversed(below)) if below else cache_real
        except OSError:
            pass
        if cur.parent == cur:
            return None
        below.append(cur.name)
        cur = cur.parent


def protected_targets(cache_real: Path, auto: Path, *, cache_lexical: Path | None = None) -> set[Path]:
    """Targets of auto GC roots whose link text lies under ``cache_real``.

    A root that is lexically under ``.cache`` but whose parent-resolved form
    lies outside is a hard refusal (I2-3). Both the lexical path (rebased onto
    ``cache_real``) and the parent-resolved form are protected when they lie
    under ``.cache``, so an internal symlink subdirectory does not lose its root.
    """
    del cache_lexical  # kept for call-site compatibility; canonicalisation uses cache_real
    if not auto.is_dir():
        raise SystemExit(f"REFUSE: cannot enumerate gcroots auto dir {auto}")
    out: set[Path] = set()
    try:
        entries = sorted(auto.iterdir())
    except OSError as e:
        raise SystemExit(f"REFUSE: cannot list {auto}: {e}") from e
    for link in entries:
        try:
            st = os.lstat(link)
        except FileNotFoundError:
            # I5-2: the Nix daemon rotates gcroots/auto. An entry that
            # vanishes between iterdir and lstat protects nothing. Refusing
            # here bricks `make clean`. Every other OSError still refuses.
            print(
                f"warning: gcroots auto entry vanished: {link}",
                file=sys.stderr,
            )
            continue
        except OSError as e:
            # Path.is_symlink() swallows lstat errors and returns False, which
            # would skip an unreadable entry and let clean continue (I4-4).
            raise SystemExit(
                f"REFUSE: cannot stat gcroots auto entry {link}: {e}"
            ) from e
        if not stat.S_ISLNK(st.st_mode):
            # I2-12: a stray regular file cannot name a path under .cache.
            # Skipping it keeps `make clean` usable; a readlink error on a
            # real symlink still refuses below.
            print(
                f"warning: skipping non-symlink gcroots auto entry {link}",
                file=sys.stderr,
            )
            continue
        try:
            raw = os.readlink(link)
        except OSError as e:
            raise SystemExit(f"REFUSE: cannot readlink {link}: {e}") from e
        target = Path(raw)
        if not target.is_absolute():
            target = link.parent / target
        lexical = _lexical_under_cache(target, cache_real)
        resolved_under = False
        normalized: Path | None = None
        try:
            normalized = _norm_cache_path(target)
            try:
                normalized.relative_to(cache_real)
                resolved_under = True
            except ValueError:
                resolved_under = False
        except OSError as e:
            raise SystemExit(f"REFUSE: cannot normalize {link} -> {target}: {e}") from e
        if lexical is not None and not resolved_under:
            raise SystemExit(
                f"REFUSE: auto root {link} -> {target} is lexically under .cache "
                f"but resolves outside (symlinked subdirectory on the path); "
                f"refusing clean so the GC root is not silently orphaned"
            )
        if resolved_under and normalized is not None:
            out.add(normalized)
        if lexical is not None:
            out.add(lexical)
            cur = lexical
            while cur != cache_real and cur.parent != cur:
                out.add(cur)
                cur = cur.parent
            out.add(cache_real)
    return out


def _ancestor_prefixes(protected: set[Path], cache_real: Path) -> set[Path]:
    """All in-tree ancestors of ``protected`` targets (one-time index).

    ``protected_targets`` records every lexical ancestor up to
    ``cache_real`` but only the normalized form itself, so a directory
    ancestor of a resolved-only target is not a set member. Indexing
    those ancestors once turns the per-file protection check from an
    O(P) scan into O(1) set lookups.
    """
    prefixes: set[Path] = set()
    for target in protected:
        for ancestor in target.parents:
            if ancestor == cache_real:
                prefixes.add(ancestor)
                break
            if cache_real in ancestor.parents:
                prefixes.add(ancestor)
                continue
            break
    return prefixes


def _is_protected_indexed(
    path: Path, protected: set[Path], prefixes: set[Path]
) -> bool:
    """O(1) form of ``_is_protected`` given a ``_ancestor_prefixes`` index."""
    return path in protected or path in prefixes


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
    prefixes = _ancestor_prefixes(protected, cache_real)
    parent_cache: dict[Path, Path] = {}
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
                path = _norm_cache_path(base / name, parent_cache)
                if _is_protected_indexed(path, protected, prefixes):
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
                path = _norm_cache_path(base / name, parent_cache)
                if _is_protected_indexed(path, protected, prefixes):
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
