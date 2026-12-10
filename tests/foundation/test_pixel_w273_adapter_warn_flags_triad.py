# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w273 ``-W*`` warning-group payload flags.

Regression: pinned GHC 9.14.1 ``--show-options`` lists, for each
warning group (``compat``, ``unused-binds``, ``extended-warnings``,
``default``, ``extra``, ``all``, ``everything`` and
``warnings-deprecations``), the payload spellings ``-Werror=<g>``,
``-Wwarn=<g>`` and ``-Wno-error=<g>`` beside the bare spellings.
The adapter forwarded only ``-Werror=compat`` (exact lane) and the
bare groups from w272, refusing every other payload form (incl.
``-Werror=warnings-deprecations``) and bare ``-Wunused-binds``,
although the genuine frontend accepts each silently (rc 0, empty
stderr on a trivial compile). Unknown ``-W`` names still refuse
here and never reach the frontend to raise spurious
``[GHC-93741]`` stderr lines. The ``deprecations`` category
spelling is not a ``--show-options`` group and stays refused.
w272/w150/batch payload-group refusal pins are superseded here
(w268/w272 precedent); their other pins are unaffected.
"""
from __future__ import annotations

import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"
GROUPS = ("compat", "unused-binds", "extended-warnings", "default",
          "extra", "all", "everything", "warnings-deprecations")
BARE = tuple(f"-W{g}" for g in GROUPS if g != "all") + (
    "-Wall", "-Wno-all", "-Wno-warnings-deprecations", "-Wno-unused-binds")
PAYLOAD = tuple(f"{p}={g}" for g in GROUPS
                for p in ("-Werror", "-Wwarn", "-Wno-error"))
NEGATIVE = (
    "-Wdeprecations", "-Wno-deprecations", "-Wfoo", "-Wbar",
    "-Werror=foo", "-Wwarn=foo", "-Wno-error=foo", "-Werror=",
    "-Wwarn=", "-Wno-error=", "-Werror=deprecations",
    "-Wwarn=x-custom", "-Werror=x-dangerous", "-Wno-error=x-custom",
    "-Wwarnings-deprecations=x", "-Werror=warnings-deprecationss",
    "-Werror=extra=1", "-Werror=EXTRA", "-WWarn=extra",
    "-Werror=extra\n", "-Wwarn=compat\x00", "-Wunused-bind",
    "-Wno-unused-bind", "-Wwarn", "-Wnot", "-Wnot=compat",
)


def _load_adapter():
    spec = importlib.util.spec_from_file_location("w273_adapter", ADAPTER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["w273_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _genuine_ghc():
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if not found:
            continue
        try:
            proc = subprocess.run([found, "--numeric-version"],
                                  capture_output=True, text=True,
                                  timeout=60, check=False)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"):
            return found
    return None


class W273WarnFlagsTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.adapter = _load_adapter()

    def forwarded(self, *flags: str):
        return self.adapter.compile_arguments(["-c", "M.hs", *flags])

    # -- regression ------------------------------------------------------
    def test_regression_group_payloads_forward(self) -> None:
        for flag in ("-Werror=warnings-deprecations",
                     "-Wwarn=warnings-deprecations",
                     "-Wno-error=warnings-deprecations",
                     "-Wunused-binds", "-Wno-unused-binds",
                     "-Werror=extra", "-Wwarn=compat"):
            with self.subTest(flag=flag):
                self.assertEqual(self.forwarded(flag),
                                 ["-O0", "-c", "M.hs", flag])

    # -- positive (+) ----------------------------------------------------
    def test_positive_all_group_spellings_ride_verbatim(self) -> None:
        for flag in BARE + PAYLOAD:
            with self.subTest(flag=flag):
                self.assertEqual(self.forwarded(flag),
                                 ["-O0", "-c", "M.hs", flag])
        flags = ["-Wwarnings-deprecations", "-Werror=extra",
                 "-Wno-error=warnings-deprecations", "-Wwarn=all"]
        self.assertEqual(self.forwarded(*flags), self.forwarded(*flags))

    @unittest.skipUnless(_genuine_ghc() is not None,
                         "no genuine GHC 9.14 oracle bound")
    def test_positive_genuine_frontend_accepts_silently(self) -> None:
        ghc = _genuine_ghc()
        self.assertIsNotNone(ghc)
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\nx = 1\n", encoding="utf-8")
            for flag in BARE + PAYLOAD:
                with self.subTest(flag=flag):
                    proc = subprocess.run(
                        [ghc, "-c", str(src), flag, "-v0",
                         "-outputdir", tmp],
                        capture_output=True, text=True, timeout=120,
                        cwd=tmp, check=False)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertEqual(proc.stderr, "")

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_payload_category_refuse(self) -> None:
        for flag in NEGATIVE:
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(self.adapter.AdapterError,
                                            "unsupported"):
                    self.forwarded(flag)

    def test_negative_mixed_admitted_and_refused_refuses_whole(self) -> None:
        with self.assertRaises(self.adapter.AdapterError):
            self.forwarded("-Werror=warnings-deprecations", "-Wfoo")


if __name__ == "__main__":
    unittest.main()
