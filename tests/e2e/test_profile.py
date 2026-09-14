# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 AC12: the profile records the route and the execution ABI.

`profiles/initial-profile.json` must validate against
`schemas/profile.schema.json`, and its ABI fields must equal the constants the
runtime was built with, as printed by `ghcjvm.rts.AbiReport`. Controls show the
schema refuses an unknown key, an unknown route and a missing ABI field.
"""
from __future__ import annotations

import copy
import json
import os
import subprocess
import sys
import unittest
from pathlib import Path

import jsonschema

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
PROFILE = ROOT / "profiles" / "initial-profile.json"
SCHEMA = ROOT / "schemas" / "profile.schema.json"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
TEST_CLASSES = ROOT / ".build" / "jvm" / "rts-test"


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


class Profile(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.profile = json.loads(PROFILE.read_text(encoding="utf-8"))
        cls.validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))

    def errors(self, instance: dict) -> list[str]:
        return [e.message for e in self.validator.iter_errors(instance)]

    def test_the_profile_validates(self) -> None:
        self.assertEqual(self.errors(self.profile), [])

    def test_the_schema_refuses_bad_profiles(self) -> None:
        extra = copy.deepcopy(self.profile)
        extra["stack_depth"] = 1
        route = copy.deepcopy(self.profile)
        route["integration_route"] = "text-dump"
        missing = copy.deepcopy(self.profile)
        del missing["register_capacity"]
        for label, instance in (("extra key", extra), ("unknown route", route), ("missing field", missing)):
            with self.subTest(label=label):
                self.assertNotEqual(self.errors(instance), [])

    def test_the_route_is_the_frontend_driver(self) -> None:
        self.assertEqual(self.profile["integration_route"], "ghc-api-stg-hook")

    def test_the_profile_equals_the_runtime_constants(self) -> None:
        self.assertTrue(RTS_CLASSES.is_dir() and TEST_CLASSES.is_dir(), "run `make jvm` first")
        r = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(RTS_CLASSES), str(TEST_CLASSES)]), "ghcjvm.rts.AbiReport"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr)
        runtime = json.loads(r.stdout)
        self.assertEqual(sorted(runtime), ["default_stack_limit_slots", "java_lang_allowlist", "jstg_abi", "poll_fuel",
                                           "register_capacity", "rts_abi"])
        self.assertEqual({k: self.profile[k] for k in runtime}, runtime)


if __name__ == "__main__":
    unittest.main()
