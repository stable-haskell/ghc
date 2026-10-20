#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""emit_frontend_producer_seeds: emit the v1 frontend producer seed record.

The Nix-built frontend bakes the oracle store path into the binary, so the
stage sandbox must be allowed to read the oracle tree. This tool emits
``frontend-producer-seeds.txt`` binding the installed frontend binary
(SHA-256) to its producer store roots (the Nix-built frontend output root
plus the oracle root from accepted hash-bound provenance).

Grammar (strict v1, mirrors ``parseFrontendProducerSeeds``; nothing is
stripped): line 1 is exactly ``frontend <64 lowercase hex>`` naming the
installed frontend binary this record was emitted for; lines 2..n are
top-level ``/nix/store/`` roots in the exact ``parseToolRuntimeRoots``
entry format. Bounds: exactly one ``frontend`` line plus 1..64 root lines,
each line <= 512 bytes, no blanks, ASCII-only, canonical store names, no
duplicates. Output always ends with a trailing newline.

Usage::

    python3 scripts/emit_frontend_producer_seeds.py \\
        --frontend PATH --frontend-sha 64HEX --roots R1 [R2 ...] --out PATH

``--frontend`` names the installed frontend binary the record is emitted
for (identity label; the SHA binding itself is checked by discovery
against the accepted index, and the binary stays digest-bound through
the existing ``frontend`` request). Any malformed input refuses with a
clear message on stderr and exit status 2; nothing is written then.
Only the standard library is used. No Nix, no network, no execution.
"""
from __future__ import annotations

import argparse
import posixpath
import sys

#: Exact Nix base32 alphabet: omits e, o, t and u.
NIX32_CHARS = frozenset("0123456789abcdfghijklmnpqrsvwxyz")

#: Store name tail charset after the 32-char hash and dash (ASCII only).
STORE_TAIL_CHARS = frozenset(
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+-_.?="
)

HEX_CHARS = frozenset("0123456789abcdef")

MAX_ROOTS = 64
MAX_LINE_BYTES = 512


def refuse(message: str) -> int:
    """Report a refusal on stderr; all refusals exit nonzero (2)."""
    print(f"emit_frontend_producer_seeds: refusing: {message}", file=sys.stderr)
    return 2


def check_sha(sha: str) -> str | None:
    """Return a refusal message for a bad frontend SHA, else None."""
    if len(sha) != 64 or any(c not in HEX_CHARS for c in sha):
        return (
            "--frontend-sha must be exactly 64 lowercase hex digits "
            f"(got {sha!r})"
        )
    return None


def check_root(root: str) -> str | None:
    """Return a refusal message for a bad seed root, else None.

    Mirrors the ``parseToolRuntimeRoots`` entry grammar: ASCII-only,
    canonical absolute ``/nix/store/`` top-level root with an exact
    32-character nix-base32 hash, a dash, and a nonempty name.
    """
    if not root or "\0" in root:
        return f"seed root is blank or carries NUL (got {root!r})"
    if any(ord(c) > 127 for c in root):
        return f"seed root must be ASCII-only (got {root!r})"
    if any(c.isspace() for c in root):
        return f"seed root must not contain whitespace (got {root!r})"
    if len(root.encode("utf-8")) > MAX_LINE_BYTES:
        return f"seed root exceeds {MAX_LINE_BYTES} bytes (got {root!r})"
    if not root.startswith("/"):
        return f"seed root must be absolute (got {root!r})"
    if posixpath.normpath(root) != root:
        return f"seed root must be canonical (got {root!r})"
    if not root.startswith("/nix/store/"):
        return f"seed root is outside the Nix store (got {root!r})"
    name = root[len("/nix/store/"):]
    digest, dash, tail = name[:32], name[32:33], name[33:]
    if (
        len(name) < 34
        or dash != "-"
        or any(c not in NIX32_CHARS for c in digest)
        or not tail
        or any(c not in STORE_TAIL_CHARS for c in tail)
    ):
        return (
            "seed root is not a valid top-level store name "
            "(want 32 nix-base32 chars, a dash, a nonempty name; "
            f"got {root!r})"
        )
    return None


def parse_argv(argv: list[str] | None = None) -> argparse.Namespace:
    """Parse the fixed emit argv (no other interface is offered)."""
    parser = argparse.ArgumentParser(
        description="Emit the v1 frontend producer seed record."
    )
    parser.add_argument(
        "--frontend",
        required=True,
        help="installed frontend binary this record is emitted for",
    )
    parser.add_argument(
        "--frontend-sha",
        required=True,
        help="SHA-256 (64 lowercase hex) of the installed frontend binary",
    )
    parser.add_argument(
        "--roots",
        nargs="*",
        default=[],
        metavar="R",
        help="1..64 top-level /nix/store/ seed roots",
    )
    parser.add_argument("--out", required=True, help="record path to write")
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    """Emit the record or refuse; returns the process exit status."""
    args = parse_argv(argv)
    if not args.frontend or "\0" in args.frontend:
        return refuse("--frontend must name the installed frontend binary")
    sha_problem = check_sha(args.frontend_sha)
    if sha_problem is not None:
        return refuse(sha_problem)
    roots: list[str] = list(args.roots)
    if not roots:
        return refuse("at least one seed root is required (want 1..64)")
    if len(roots) > MAX_ROOTS:
        return refuse(
            f"{len(roots)} seed roots exceed the {MAX_ROOTS}-root bound"
        )
    for root in roots:
        root_problem = check_root(root)
        if root_problem is not None:
            return refuse(root_problem)
    if len(set(roots)) != len(roots):
        return refuse("seed roots list duplicate entries")
    record = "frontend " + args.frontend_sha + "\n" + "".join(
        root + "\n" for root in roots
    )
    try:
        with open(args.out, "w", encoding="utf-8", newline="\n") as handle:
            handle.write(record)
    except OSError as exc:
        return refuse(f"cannot write {args.out!r}: {exc}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
