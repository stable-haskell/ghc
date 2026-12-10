# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w272 ``-Wwarnings-deprecations`` warning groups.

Regression: ``graal-jar`` XML rows carry ``-Wwarnings-deprecations``
in per-test opts; the adapter refused it (``unsupported compiler
flag``) although pinned GHC 9.14.1 accepts it silently
(``--show-options`` lists it; a genuine-frontend compile of a
trivial module exits 0 with empty stderr). Sibling bare warning
groups (``compat``, ``extra``, ``extended-warnings`` and the
``-Wno-all`` negation of ``-Wall``) refused the same way, while
``-Wdefault`` / ``-Weverything`` already ride (w268).

Fix (general, no per-test carve-out): the remaining pinned bare
groups join ``_WARNING_GROUPS`` and ride verbatim through
``_is_warning_flag``; the pinned frontend validates each loudly.
Payload spellings (``-Werror=<group>``, ``-Wwarn=<group>``) and
the ``deprecations`` category spelling stay refused under the
existing w150 pins -- no generic ``-W`` escape, so unknown names
(``-Wfoo``) never reach the frontend to raise spurious
``[GHC-93741]`` stderr lines. Older refusal pins covering the
bare groups in ``test_pixel_w150_*`` / ``test_pixel_w173_*`` /
``test_pixel_adapter_batch4_*`` are superseded by this slice
(w268 precedent); their other pins are unaffected.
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

GROUPS = (
    "-Wwarnings-deprecations", "-Wno-warnings-deprecations",
    "-Wextended-warnings", "-Wno-extended-warnings",
    "-Wextra", "-Wno-extra", "-Wcompat", "-Wno-compat",
    "-Wno-all", "-Wall", "-Wdefault", "-Weverything",
)
NEGATIVE = (
    "-Wdeprecations", "-Wno-deprecations", "-Wfoo", "-Wbar",
    "-Wwarnings-deprecation", "-Wwarnings-deprecationss",
    "-Wwarnings-deprecations=x", "-Wextra=1", "-Wcompat=1",
    "-Werror=warnings-deprecations", "-Wno-error=extra",
    "-Wwarn=warnings-deprecations", "-Werror=extended-warnings",
    "-Wwarnings-deprecations\n", "-Wwarnings-deprecations\x00",
    "-WWarnings-Deprecations", "-Wno-warn",
)


def _load_adapter():
    spec = importlib.util.spec_from_file_location("w272_adapter", ADAPTER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["w272_adapter"] = mod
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


class W272WarnDeprecationsTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.adapter = _load_adapter()

    def forwarded(self, *flags: str):
        return self.adapter.compile_arguments(["-c", "M.hs", *flags])

    # -- regression ------------------------------------------------------
    def test_regression_warnings_deprecations_forwards(self) -> None:
        flag = "-Wwarnings-deprecations"
        self.assertEqual(self.forwarded(flag), ["-O0", "-c", "M.hs", flag])
        self.assertIn(flag, self.adapter._WARNING_GROUPS)

    # -- positive (+) ----------------------------------------------------
    def test_positive_all_bare_groups_ride_verbatim(self) -> None:
        for flag in GROUPS:
            with self.subTest(flag=flag):
                self.assertEqual(self.forwarded(flag),
                                 ["-O0", "-c", "M.hs", flag])

    def test_positive_groups_ride_make_lanes_and_repeats(self) -> None:
        a = self.adapter
        flags = ["-Wwarnings-deprecations", "-Wextra", "-Wcompat",
                 "-Wno-warnings-deprecations"]
        self.assertEqual(
            a.compile_arguments(["--make", "-o", "prog", "M", "-O0", *flags]),
            ["-o", "prog", "M", "-O0", *flags])
        self.assertEqual(
            a.compile_arguments(["--make", "M", "-O0", *flags]),
            ["M", "-O0", *flags])
        self.assertEqual(self.forwarded(*flags), self.forwarded(*flags))

    @unittest.skipUnless(_genuine_ghc() is not None,
                         "no genuine GHC 9.14 oracle bound")
    def test_positive_genuine_frontend_accepts_silently(self) -> None:
        # Forwarded spellings must match native GHC: rc 0, no stderr.
        ghc = _genuine_ghc()
        self.assertIsNotNone(ghc)
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\nx = 1\n", encoding="utf-8")
            for flag in GROUPS:
                with self.subTest(flag=flag):
                    proc = subprocess.run(
                        [ghc, "-c", str(src), flag, "-v0"],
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
            self.forwarded("-Wwarnings-deprecations", "-Wfoo")


if __name__ == "__main__":
    unittest.main()
