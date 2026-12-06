#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""emit_envelope_producer_seeds: emit (or validate) the v1 seed record.

The installed envelope tool is built outside the Nix frontend closure
(by the pinned build GHC in the installer), so the stage sandbox must
be allowed to read its build-closure tree. This tool emits
``envelope-producer-seeds.txt`` binding the installed envelope binary
(SHA-256) to its producer store roots (the top-level store root of the
pinned build GHC that compiled the installed binary, or an explicitly
accepted original Nix output root).

Grammar (strict v1, mirrors ``parseEnvelopeProducerSeeds``; nothing is
stripped): line 1 is exactly ``envelope <64 lowercase hex>`` naming the
installed envelope binary this record was emitted for; lines 2..n are
top-level ``/nix/store/`` roots in the exact ``parseToolRuntimeRoots``
entry format. Bounds: exactly one ``envelope`` line plus 1..64 root lines,
each line <= 512 bytes, whole file <= 65536 bytes, no blanks, ASCII-only,
canonical store names, no duplicates. Emitted output always ends with a
trailing newline. A missing final newline still validates (like the native
``lines`` parser); emit always writes the trailing newline.

Usage::

    python3 scripts/emit_envelope_producer_seeds.py \\
        --envelope PATH --envelope-sha 64HEX --roots R1 [R2 ...] --out PATH
    python3 scripts/emit_envelope_producer_seeds.py --validate PATH

``--envelope`` names the installed envelope binary the record is emitted
for. Its actual file bytes are hashed: a ``--envelope-sha`` that does not
match the file's SHA-256 refuses (exit 2) with a mismatch marker, and the
previous ``--out`` bytes are left untouched. Successful emits are written
atomically (temp file in the target directory plus rename). Any malformed
input refuses with a clear message on stderr and exit status 2; nothing is
written then. Only the standard library is used. No Nix, no network, no
execution.

``--validate PATH`` checks an existing record file against the strict v1
grammar (exit 0 iff it parses exactly like the native parser, refusing
NUL anywhere); it takes no other flags.
"""
from __future__ import annotations

import argparse
import hashlib
import os
import posixpath
import sys
import tempfile

#: Exact Nix base32 alphabet: omits e, o, t and u.
NIX32_CHARS = frozenset("0123456789abcdfghijklmnpqrsvwxyz")

#: Store name tail charset after the 32-char hash and dash (ASCII only).
STORE_TAIL_CHARS = frozenset(
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+-_.?="
)

HEX_CHARS = frozenset("0123456789abcdef")

# Note [B3 byte-set membership]
# ``bytes in bytes`` scans the 16-byte haystack per lookup; the frozenset
# below makes every per-byte hex check O(1). The accepted language is
# unchanged (exactly the 16 ASCII lowercase hex bytes).
_HEX_BYTE_SET = frozenset(b"0123456789abcdef")

MAX_ROOTS = 64
MAX_LINE_BYTES = 512
MAX_RECORD_BYTES = 65536


def refuse(message: str) -> int:
    """Report a refusal on stderr; all refusals exit nonzero (2)."""
    print(f"emit_envelope_producer_seeds: refusing: {message}", file=sys.stderr)
    return 2


def check_sha(sha: str) -> str | None:
    """Return a refusal message for a bad envelope SHA, else None."""
    if len(sha) != 64 or any(c not in HEX_CHARS for c in sha):
        return (
            "--envelope-sha must be exactly 64 lowercase hex digits "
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


def check_record_bytes(raw: bytes) -> str | None:
    """Return a refusal message for a bad v1 record body, else None.

    Mirrors ``parseEnvelopeProducerSeeds`` over the native
    ``parseToolRuntimeRoots`` entry grammar: total bytes <= 65536,
    nonempty, NUL-free, line 1 exactly ``envelope <64 lowercase hex>``,
    1..64 roots each <= 512 bytes, no blanks, no whitespace (CR
    included), ASCII-only, absolute posix-canonical, top-level
    ``/nix/store/`` names with a 32-char nix-base32 hash, a dash and a
    nonempty name, no duplicates. A missing final newline is accepted
    (native ``lines``). A leading ``//`` is non-canonical (native
    ``normalise`` collapses it; ``normpath`` alone would preserve it).
    """
    if not raw:
        return "record is empty (want an envelope line plus 1..64 seed roots)"
    if b"\x00" in raw:
        return "record carries NUL (refusing)"
    if len(raw) > MAX_RECORD_BYTES:
        return f"record exceeds {MAX_RECORD_BYTES} bytes (got {len(raw)})"
    lines = raw.split(b"\n")
    if raw.endswith(b"\n"):
        lines = lines[:-1]
    hexpart = b""
    first = lines[0]
    if first.startswith(b"envelope "):
        hexpart = first[len(b"envelope "):]
    if len(hexpart) != 64 or any(byte not in _HEX_BYTE_SET for byte in hexpart):
        return (
            "record first line must be 'envelope <64 lowercase hex>' "
            f"(got {first!r})"
        )
    roots = lines[1:]
    if not roots:
        return "at least one seed root is required (want 1..64)"
    if len(roots) > MAX_ROOTS:
        return f"{len(roots)} seed roots exceed the {MAX_ROOTS}-root bound"
    for root in roots:
        if root.startswith(b"//"):
            return f"seed root must be canonical (got {root!r})"
        if any(byte > 127 for byte in root):
            return f"seed root must be ASCII-only (got {root!r})"
        root_problem = check_root(root.decode("ascii"))
        if root_problem is not None:
            return root_problem
    if len(set(roots)) != len(roots):
        return "seed root list duplicate entries"
    return None


def sha256_file(path: str) -> str:
    """Return the lowercase hex SHA-256 of a file's raw bytes."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def write_atomic_text(path: str, text: str) -> None:
    """Write text to path atomically (temp file in place plus rename)."""
    parent = os.path.dirname(os.path.abspath(path))
    fd, tmp_name = tempfile.mkstemp(
        dir=parent, prefix=".envelope-producer-seeds-", suffix=".tmp"
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as handle:
            handle.write(text)
        os.replace(tmp_name, path)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def validate_path(path: str | None) -> int:
    """Validate one record file; exit status 0 iff it is strict v1."""
    if not path or "\0" in path:
        return refuse(f"--validate must name a record file (got {path!r})")
    try:
        with open(path, "rb") as handle:
            raw = handle.read(MAX_RECORD_BYTES + 1)
    except OSError as exc:
        return refuse(f"cannot read {path!r}: {exc}")
    problem = check_record_bytes(raw)
    if problem is not None:
        return refuse(problem)
    return 0


def parse_argv(argv: list[str] | None = None) -> argparse.Namespace:
    """Parse the fixed emit/validate argv (no other interface is offered)."""
    parser = argparse.ArgumentParser(
        description="Emit or validate the v1 envelope producer seed record."
    )
    parser.add_argument(
        "--envelope",
        default=None,
        help="installed envelope binary this record is emitted for",
    )
    parser.add_argument(
        "--envelope-sha",
        default=None,
        help="SHA-256 (64 lowercase hex) of the --envelope file bytes",
    )
    parser.add_argument(
        "--roots",
        nargs="*",
        default=None,
        metavar="R",
        help="1..64 top-level /nix/store/ seed roots",
    )
    parser.add_argument("--out", default=None, help="record path to write")
    parser.add_argument(
        "--validate",
        default=None,
        metavar="PATH",
        help="validate an existing record file (exit 0 iff strict v1)",
    )
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    """Emit the record, or validate one file; returns the exit status."""
    args = parse_argv(argv)
    if args.validate is not None:
        offenders = []
        if args.envelope is not None:
            offenders.append("--envelope")
        if args.envelope_sha is not None:
            offenders.append("--envelope-sha")
        if args.roots is not None:
            offenders.append("--roots")
        if args.out is not None:
            offenders.append("--out")
        if offenders:
            return refuse(
                "--validate takes no other flags (got "
                + " ".join(offenders)
                + " with --validate)"
            )
        return validate_path(args.validate)
    if not args.envelope or "\0" in args.envelope:
        return refuse("--envelope must name the installed envelope binary")
    if not args.envelope_sha:
        return refuse(
            "--envelope-sha is required "
            "(64 lowercase hex of the --envelope file bytes)"
        )
    sha_problem = check_sha(args.envelope_sha)
    if sha_problem is not None:
        return refuse(sha_problem)
    try:
        actual_sha = sha256_file(args.envelope)
    except OSError as exc:
        return refuse(f"cannot read --envelope {args.envelope!r}: {exc}")
    if actual_sha != args.envelope_sha:
        return refuse(
            "envelope SHA mismatch: --envelope-sha "
            f"{args.envelope_sha!r} does not match the SHA-256 of "
            f"--envelope {args.envelope!r} (got {actual_sha})"
        )
    roots: list[str] = list(args.roots or [])
    if not roots:
        return refuse("at least one seed root is required (want 1..64)")
    if len(roots) > MAX_ROOTS:
        return refuse(
            f"{len(roots)} seed roots exceed the {MAX_ROOTS}-root bound"
        )
    # Note [B3 single-pass root validation]
    # Validation and duplicate detection share one pass: every root is
    # validated in input order (first bad root refuses exactly as before)
    # while a ``seen`` set records duplicates for the trailing refusal, so
    # no second ``set(roots)`` walk is needed. Refusal precedence is
    # unchanged: any invalid root refuses before any duplicate does.
    seen: set[str] = set()
    duplicate = False
    for root in roots:
        root_problem = check_root(root)
        if root_problem is not None:
            return refuse(root_problem)
        if root in seen:
            duplicate = True
        else:
            seen.add(root)
    if duplicate:
        return refuse("seed root list duplicate entries")
    if not args.out or "\0" in args.out:
        return refuse("--out must name the record path to write")
    record = "envelope " + args.envelope_sha + "\n" + "".join(
        root + "\n" for root in roots
    )
    try:
        write_atomic_text(args.out, record)
    except OSError as exc:
        return refuse(f"cannot write {args.out!r}: {exc}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
