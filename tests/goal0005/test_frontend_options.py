# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §11 ("OPTIONS_GHC bypasses the frontend's refused flags")
and N11: a flag the frontend refuses is refused when a module's OPTIONS_GHC
pragma sets it, not only on the command line, and the refusal names the module.

Before the fix the pragma's -fhpc reached code generation and the link refused
"tick hpc". Controls: the same module without the pragma compiles, and a module
that does not parse still fails as a compilation failure (exit 1).

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
TIMEOUT = 600
BODY = "{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\nmodule Flagged (entry) where\nimport GHC.Exts\n\nentry :: Int# -> Int#\nentry n = n +# 1#\n"


class OptionsPragma(unittest.TestCase):
    def frontend(self, tmp: Path, text: str, level: str = "-O0"):
        src = tmp / "src"
        src.mkdir(exist_ok=True)
        (src / "Flagged.hs").write_text(text, encoding="utf-8")
        return procgroup.run([str(FRONTEND), "--jstg-out", str(tmp / "jstg"), level, "-no-link",
                              "-outputdir", str(tmp / "ghc"), "Flagged.hs"], cwd=src, timeout=TIMEOUT, env=sanitize_env())

    def test_a_refused_flag_in_options_ghc_is_refused_naming_the_module(self) -> None:
        # ``-g`` and ``-fhpc`` graduated out of the refusal set (accepted
        # per Note [Debug info is backend-transparent] and Note [Profiling
        # ticks are backend-transparent] in frontend/app/Main.hs);
        # ``-fobject-determinism`` stays refused as the unmeasured-effects
        # representative, still naming the module.
        for flag in ("-fobject-determinism",):
            for level in ("-O0", "-O1"):
                with self.subTest(flag=flag, level=level), tempfile.TemporaryDirectory() as tmp:
                    r = self.frontend(Path(tmp), f"{{-# OPTIONS_GHC {flag} #-}}\n" + BODY, level)
                    self.assertEqual(r.returncode, 2, r.stderr[-2000:])
                    self.assertIn(f"Flagged: refused flags: {flag}", r.stderr)
                    self.assertFalse((Path(tmp) / "jstg" / "Flagged.jstg.json").exists())

    def test_the_same_module_without_the_pragma_compiles(self) -> None:
        """Control."""
        with tempfile.TemporaryDirectory() as tmp:
            r = self.frontend(Path(tmp), BODY)
            self.assertEqual(r.returncode, 0, r.stderr[-2000:])
            self.assertTrue((Path(tmp) / "jstg" / "Flagged.jstg.json").is_file())

    def test_a_module_that_does_not_parse_is_still_a_compilation_failure(self) -> None:
        """Control: the per-module check leaves parse errors to the compilation."""
        with tempfile.TemporaryDirectory() as tmp:
            r = self.frontend(Path(tmp), "module Flagged (entry) where\nentry = = 1\n")
            self.assertEqual(r.returncode, 1, r.stderr[-2000:])
            self.assertNotIn("refused flags", r.stderr)


if __name__ == "__main__":
    unittest.main()
