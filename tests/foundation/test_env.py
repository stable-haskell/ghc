#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_env import sanitize_env  # noqa: E402


class EnvSanitizeTests(unittest.TestCase):
    def test_strips_tokens_and_keeps_path(self) -> None:
        env = {
            "PATH": "/bin",
            "HOME": "/Users/secret",
            "GITHUB_TOKEN": "ghp_example",
            "OPENAI_API_KEY": "sk-example",
            "SSH_AUTH_SOCK": "/tmp/ssh",
            "AWS_SECRET_ACCESS_KEY": "wxyz",
            "XAI_API_KEY": "xai-example",
            "LANG": "en_US.UTF-8",
        }
        out = sanitize_env(env, home="/tmp/agent-home")
        self.assertEqual(out["PATH"], "/bin")
        self.assertEqual(out["HOME"], "/tmp/agent-home")
        self.assertEqual(out["LANG"], "en_US.UTF-8")
        for denied in (
            "GITHUB_TOKEN",
            "OPENAI_API_KEY",
            "SSH_AUTH_SOCK",
            "AWS_SECRET_ACCESS_KEY",
            "XAI_API_KEY",
        ):
            self.assertNotIn(denied, out)

    def test_extra_deny_patterns(self) -> None:
        env = {"PATH": "/bin", "CUSTOM_FOO": "1"}
        out = sanitize_env(env, extra_deny=["CUSTOM_FOO"])
        self.assertNotIn("CUSTOM_FOO", out)

    def test_nix_and_lc_prefixes_do_not_keep_tokens(self) -> None:
        """R02: NIX_/LC_ must not retain credential-bearing names.

        Positive control: NIX_LDFLAGS still reaches the child (wrapper needs it).
        """
        env = {
            "PATH": "/bin",
            "NIX_LDFLAGS": "-L/nix/store/x-libiconv/lib",
            "NIX_CONFIG": "access-tokens = example.invalid=SYNTHETIC",
            "NIX_TOKEN": "SYNTHETIC",
            "LC_TOKEN": "SYNTHETIC",
            "NIX_SECRET": "GONE",
            "LC_ALL": "C",
        }
        out = sanitize_env(env)
        self.assertEqual(out.get("NIX_LDFLAGS"), "-L/nix/store/x-libiconv/lib")
        self.assertEqual(out.get("LC_ALL"), "C")
        for denied in ("NIX_CONFIG", "NIX_TOKEN", "LC_TOKEN", "NIX_SECRET"):
            self.assertNotIn(denied, out, f"{denied} survived sanitize_env")


class R02CredentialBearingPrefixTests(unittest.TestCase):
    """R02, Goal 0021. KEEP_PREFIXES retained NIX_ and LC_ without restriction.

    The sanitizer is allowlist-shaped for exact names and DENYLIST-shaped for
    these two prefixes: any NIX_* or LC_* name was kept unless it happened to
    match a deny pattern. The patterns cover ACCESS_TOKEN, AUTH_TOKEN,
    GITHUB_TOKEN and GITLAB_TOKEN, but not a bare TOKEN -- while the comment
    beside them promised that "a NIX_-prefixed name matching
    SECRET/API_KEY/TOKEN/PASSWORD is still stripped". That promise was false for
    exactly the names an attacker would choose.

    Synthetic values only.
    """

    def test_nix_config_carrying_access_tokens_is_not_inherited(self) -> None:
        out = sanitize_env({"NIX_CONFIG": "access-tokens = example.invalid=SYNTHETIC"})
        self.assertNotIn("NIX_CONFIG", out)

    def test_bare_token_names_are_stripped_under_kept_prefixes(self) -> None:
        for name in ("NIX_TOKEN", "LC_TOKEN"):
            with self.subTest(name=name):
                self.assertNotIn(name, sanitize_env({name: "SYNTHETIC"}))

    def test_no_live_nix_variable_is_dropped_unnoticed(self) -> None:
        """L1/M-D: make "zero drift" a TESTED claim, not a stated one.

        Every NIX_ name this shell sets must be either kept or **named** in
        `DELIBERATELY_EXCLUDED` with a recorded reason. An earlier version
        asserted only "kept", with a hardcoded NIX_GCROOT escape; that fails on
        any host setting NIX_CONFIG or NIX_REMOTE, and NIX_CONFIG is the
        credential vector R02 exists to strip -- so the guard would have
        pressured the allowlist toward re-admitting it.
        """
        import os

        from agent_env import deliberately_excluded  # noqa: WPS433

        live = {k for k in os.environ if k.startswith("NIX_")}
        if not live:
            self.skipTest("not inside the pinned dev shell; nothing to compare")
        kept = set(sanitize_env(dict(os.environ)))
        unexplained = sorted(k for k in live - kept if not deliberately_excluded(k))
        self.assertEqual(
            unexplained, [],
            "NIX_ variables set by this shell are dropped and unexplained; "
            "either they are needed and the allowlist must grow, or they must "
            "be named in DELIBERATELY_EXCLUDED with the reason",
        )

    def test_the_exclusion_list_does_not_readmit_the_credential_vector(self) -> None:
        """M-D: the escape hatch must not become the hole.

        `deliberately_excluded` is what stops the drift guard forcing the
        allowlist open. It must never mark a name that `sanitize_env` actually
        keeps -- an excluded-but-kept name would be a contradiction that reads
        as safe.
        """
        from agent_env import DELIBERATELY_EXCLUDED  # noqa: WPS433

        for name in sorted(DELIBERATELY_EXCLUDED):
            with self.subTest(name=name):
                self.assertNotIn(
                    name, sanitize_env({name: "SYNTHETIC"}),
                    f"{name} is listed as deliberately excluded but is kept",
                )

    def test_the_toolchain_identity_still_survives(self) -> None:
        """Positive control. Passes in both directions, by design.

        These variables ARE the pinned toolchain -- several libiconv builds
        exist in the store at once, so which one NIX_LDFLAGS names is a
        provenance fact. Removing them reproduced
        `ld: library not found for -liconv`.
        """
        marker = "NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin"
        env = {
            marker: "1",
            "NIX_BINTOOLS_WRAPPER_TARGET_HOST_arm64_apple_darwin": "1",
            "NIX_LDFLAGS": "-L/nix/store/synthetic/lib",
            "NIX_CFLAGS_COMPILE": "-isystem /nix/store/synthetic/include",
            "LC_ALL": "C",
            "LC_CTYPE": "UTF-8",
        }
        out = sanitize_env(env)
        for key in env:
            with self.subTest(key=key):
                self.assertIn(key, out)

    def test_an_unknown_nix_name_is_not_kept_merely_for_its_prefix(self) -> None:
        """The property is 'toolchain identity', not 'starts with NIX_'."""
        out = sanitize_env({"NIX_TOTALLY_MADE_UP_AMBIENT_THING": "SYNTHETIC"})
        self.assertNotIn("NIX_TOTALLY_MADE_UP_AMBIENT_THING", out)

    def test_an_unknown_lc_name_is_not_kept_merely_for_its_prefix(self) -> None:
        out = sanitize_env({"LC_MADE_UP": "SYNTHETIC"})
        self.assertNotIn("LC_MADE_UP", out)


if __name__ == "__main__":
    unittest.main()
