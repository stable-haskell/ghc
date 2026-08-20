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


if __name__ == "__main__":
    unittest.main()
