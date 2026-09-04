# SPDX-License-Identifier: Apache-2.0
"""sanitize_env must preserve the Nix toolchain variables.

2026-09-04. The Goal 0001 oracle capture
(`scripts/run_oracle_0001.py --write-expected`) failed on every one of the five
programs with:

    ld: library not found for -liconv
    clang: error: linker command failed with exit code 1

Root cause, established by controlled experiment rather than inference: the
runner builds its subprocess environment with `sanitize_env()`, whose KEEP set
listed NIX_PATH and NIX_SSL_CERT_FILE but not the variables the Nix cc/bintools
wrappers read to find libraries. On aarch64-darwin, NIX_LDFLAGS carries the
`-L .../libiconv-*/lib` entry that `-liconv` resolves through. Compiling with
NIX_LDFLAGS present succeeded (exit 0); the identical compile with only
NIX_LDFLAGS, NIX_LDFLAGS_FOR_TARGET and NIX_CFLAGS_COMPILE removed reproduced
the exact failure (exit 1, "library not found for -liconv").

The sanitizer's job is to strip credentials and ambient influence, not to
disassemble the pinned toolchain. These variables ARE the toolchain: several
libiconv builds exist in the store simultaneously, so which one is on
NIX_LDFLAGS is a provenance fact, not an incidental.
"""
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_env import KEEP, sanitize_env  # noqa: E402

# The wrapper variables a Nix-built compiler needs to link. Named explicitly so
# a future edit to KEEP that drops one fails here rather than in a capture.
REQUIRED_NIX_TOOLCHAIN = (
    "NIX_LDFLAGS",
    "NIX_CFLAGS_COMPILE",
    "NIX_CC",
    "NIX_BINTOOLS",
)


class NixToolchainEnvTests(unittest.TestCase):
    def test_keep_lists_the_linker_wrapper_variables(self) -> None:
        missing = [k for k in REQUIRED_NIX_TOOLCHAIN if k not in KEEP]
        self.assertEqual(
            missing,
            [],
            "sanitize_env would strip these, breaking `-liconv` at link time",
        )

    def test_sanitize_env_passes_them_through(self) -> None:
        src = {
            "NIX_LDFLAGS": "-L/nix/store/deadbeef-libiconv-115.100.1/lib",
            "NIX_CFLAGS_COMPILE": "-isystem /nix/store/deadbeef-foo/include",
            "NIX_CC": "/nix/store/deadbeef-clang-wrapper",
            "NIX_BINTOOLS": "/nix/store/deadbeef-bintools-wrapper",
            "PATH": "/usr/bin",
        }
        out = sanitize_env(src)
        for key, value in src.items():
            self.assertEqual(out.get(key), value, f"{key} was dropped")

    def test_secrets_are_still_denied(self) -> None:
        """The widening must not weaken the sanitizer's actual job."""
        out = sanitize_env(
            {
                "NIX_LDFLAGS": "-L/nix/store/x-libiconv/lib",
                "AWS_SECRET_ACCESS_KEY": "nope",
                "GITHUB_API_KEY": "nope",
                "MY_PASSWORD": "nope",
                "SSH_AUTH_SOCK": "/tmp/agent.sock",
            }
        )
        self.assertIn("NIX_LDFLAGS", out)
        for denied in (
            "AWS_SECRET_ACCESS_KEY",
            "GITHUB_API_KEY",
            "MY_PASSWORD",
            "SSH_AUTH_SOCK",
        ):
            self.assertNotIn(denied, out)


if __name__ == "__main__":
    unittest.main()
