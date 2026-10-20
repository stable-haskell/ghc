# SPDX-License-Identifier: Apache-2.0
"""Format documentation table for tool runtime read-roots.

Mirrors parseToolRuntimeRoots in
native-hs/installed-resources/InstalledResources.hs (pure, stdlib only):
one canonical absolute /nix/store/ root per line; file <= 1 MiB,
<= 4096 lines, each line <= 512 bytes, no NUL/CR, absolute, normalised,
inside /nix/store/ with a valid store name (nonempty, no slash, chars
in [A-Za-z0-9+-_.?=]). No subprocess, no network.
"""
from __future__ import annotations

import posixpath
import string
import unittest

ROOT_A = "/nix/store/0y55d4qc8fmdhhmn3c890m0zbakspyrcj-coreutils-9.11"
ROOT_B = "/nix/store/xm36788bm9i0s7fd2x24ny6r215mf59p-gmp-with-cxx-6.3.0"

_STORE_CHARS = frozenset(string.ascii_letters + string.digits + "+-_.?=")


class Refusal(Exception):
    pass


def parse_tool_runtime_roots(record: str, raw: str) -> list[str]:
    if len(raw.encode("utf-8")) > 1048576:
        raise Refusal(f"{record}: exceeds 1 MiB")
    roots = [line.strip() for line in raw.splitlines()]
    roots = [r for r in roots if r]
    if not roots:
        raise Refusal(f"{record}: empty")
    if len(roots) > 4096:
        raise Refusal(f"{record}: too many roots")
    for root in roots:
        if not root or "\0" in root:
            raise Refusal(f"{record}: empty path or NUL")
        if len(root.encode("utf-8")) > 512:
            raise Refusal(f"{record}: entry overlong")
        if "\r" in root or "\n" in root:
            raise Refusal(f"{record}: entry spans lines")
        if not posixpath.isabs(root) or posixpath.normpath(root) != root:
            raise Refusal(f"{record}: must be canonical absolute")
        if ".." in root.split("/"):
            raise Refusal(f"{record}: dot-dot non-normal path")
        if not root.startswith("/nix/store/"):
            raise Refusal(f"{record}: outside the Nix store")
        name = root[len("/nix/store/"):]
        if not name or "/" in name or any(c not in _STORE_CHARS for c in name):
            raise Refusal(f"{record}: invalid store name")
    return roots


class ToolRuntimeRootsFormat(unittest.TestCase):
    def test_valid_multi_root_exact_list(self) -> None:
        self.assertEqual(
            parse_tool_runtime_roots("roots", ROOT_A + "\n" + ROOT_B + "\n"),
            [ROOT_A, ROOT_B])

    def test_empty_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "")

    def test_too_many_lines_refuse(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", (ROOT_A + "\n") * 4097)

    def test_overlong_line_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots("roots", "/nix/store/" + "a" * 502 + "\n")

    def test_relative_refuses(self) -> None:
        with self.assertRaises(Refusal):
            parse_tool_runtime_roots(
                "roots", "nix/store/0y55d4qc8fmdhhmn3c890m0zbakspyrcj-name\n")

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


if __name__ == "__main__":
    unittest.main()
