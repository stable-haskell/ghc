# SPDX-License-Identifier: Apache-2.0
"""Doc-mirror of the install-bound tool runtime record format.

Mirrors parseToolRuntimeRoots in
native-hs/installed-resources/InstalledResources.hs (pure, stdlib only):
one canonical absolute /nix/store/ root per line; the seeds file holds
the exact queried top-level roots in the same format. Bounds: file <=
1 MiB, <= 4096 lines, each line <= 512 bytes, no empty lines, no
whitespace of any kind (rejected BEFORE any trimming; nothing is
stripped), ASCII-only store charset, absolute, normalised, inside
/nix/store/ with an exact 32-character nix-base32 hash, a dash, and a
nonempty name. Duplicates are rejected. No subprocess, no network.

This file is DOCUMENTATION, not product parser qualification: passing
these cases proves nothing about the Haskell parser. Haskell behavior
is pinned by native-hs/installed-resources/ToolRuntimeRootsCheck.hs
(built via `make native-tool-runtime-roots-check-build`, run by Root).
"""
from __future__ import annotations

import posixpath
import string
import unittest

# Synthetic exact-32 nix-base32 hashes (nix base32 omits e, o, t, u).
_HASH_A = "0123456789abcdfghijklmnpqrsvwxyz"
_HASH_B = _HASH_A[16:] + _HASH_A[:16]
ROOT_A = "/nix/store/" + _HASH_A + "-coreutils-9.11"
ROOT_B = "/nix/store/" + _HASH_B + "-gmp-with-cxx-6.3.0"

_NIX32_CHARS = frozenset("0123456789abcdfghijklmnpqrsvwxyz")
_NAME_CHARS = frozenset(string.ascii_letters + string.digits + "+-_.?=")


class Refusal(Exception):
    pass


def parse_tool_runtime_roots(record: str, raw: str) -> list[str]:
    if len(raw.encode("utf-8")) > 1048576:
        raise Refusal(f"{record}: exceeds 1 MiB")
    if not raw:
        raise Refusal(f"{record}: empty")
    roots = raw.split("\n")
    if raw.endswith("\n"):
        roots = roots[:-1]
    if len(roots) > 4096:
        raise Refusal(f"{record}: too many roots")
    for root in roots:
        if not root:
            raise Refusal(f"{record}: blank line")
        if "\0" in root:
            raise Refusal(f"{record}: NUL in path")
        if len(root.encode("utf-8")) > 512:
            raise Refusal(f"{record}: entry overlong")
        if any(ch.isspace() for ch in root):
            raise Refusal(f"{record}: entry contains whitespace")
        if not posixpath.isabs(root) or posixpath.normpath(root) != root:
            raise Refusal(f"{record}: must be canonical absolute")
        if not root.startswith("/nix/store/"):
            raise Refusal(f"{record}: outside the Nix store")
        name = root[len("/nix/store/"):]
        head, dash, rest = name[:32], name[32:33], name[33:]
        if (len(head) != 32 or any(c not in _NIX32_CHARS for c in head)
                or dash != "-" or not rest
                or any(c not in _NAME_CHARS for c in rest)):
            raise Refusal(f"{record}: invalid store name")
    if len(set(roots)) != len(roots):
        raise Refusal(f"{record}: duplicate entries")
    return roots


def seeds_covered_by(seeds: list[str], roots: list[str]) -> bool:
    return all(seed in roots for seed in seeds)


class ToolRuntimeRootsFormat(unittest.TestCase):
    def test_valid_multi_root_exact_list(self) -> None:
        self.assertEqual(
            parse_tool_runtime_roots("roots", ROOT_A + "\n" + ROOT_B + "\n"),
            [ROOT_A, ROOT_B])

    def test_empty_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "")

    def test_blank_line_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", ROOT_A + "\n\n" + ROOT_B + "\n")

    def test_too_many_lines_refuse(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", (ROOT_A + "\n") * 4097)

    def test_overlong_line_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/" + "a" * 502 + "\n")

    def test_padded_entry_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "  " + ROOT_A + "\n")

    def test_cr_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", ROOT_A + "\r\n")

    def test_relative_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots(
                "roots", "nix/store/0123456789abcdfghijklmnpqrsvwxyz-name\n")

    def test_dot_dot_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/name/../other\n")

    def test_outside_store_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/etc/passwd\n")

    def test_nul_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/bad\0name\n")

    def test_bad_store_chars_refuse(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/bad!name\n")

    def test_short_hash_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/abc-name\n")

    def test_unicode_alnum_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/" + "é" * 32 + "-name\n")

    def test_duplicate_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", ROOT_A + "\n" + ROOT_A + "\n")

    def test_seeds_covered_by(self) -> None:
        self.assertTrue(seeds_covered_by([ROOT_A], [ROOT_A, ROOT_B]))
        self.assertFalse(seeds_covered_by([ROOT_A], [ROOT_B]))
        self.assertTrue(seeds_covered_by([], [ROOT_B]))


if __name__ == "__main__":
    unittest.main()
