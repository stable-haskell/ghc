# SPDX-License-Identifier: Apache-2.0
"""JSTG v2 spec V2.7: the frontend records each module's ABI hash and the hashes
of the program modules it imports (Goal 0005 review round A2, finding 3).

One frontend run over `Lib` and `Use`, at -O0 and -O1:
* each document's `interface.hash` is 32 lowercase hexadecimal digits;
* `Lib` imports no program module (`GHC.Exts` is not one), so its `imports` is
  empty;
* `Use` imports `Lib`, and its entry for `Lib` equals `Lib`'s own `hash` from the
  same run.

A second run, in which `get`'s parameter type changed from `T` to `U` (both one
`Int#` field; review round A2, case E3b, which JSTG v2 had no way to show):
* `Lib`'s hash differs from the first run's;
* the second run's `Use` records `Lib`'s new hash.
Control: a third run of the first sources gives the first run's hashes, so the
difference comes from the type change, not from the run.

Not covered, as freeze §2 requires stating: whether a change GHC's ABI hash
does not record (for example a binding the module does not export) leaves the
hash unchanged, which the spec states as a bound; modules of other units; source
imports (`{-# SOURCE #-}`), which Goal 0005 refuses.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import json
import re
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
HEX32 = re.compile(r"^[0-9a-f]{32}$")
HEADER = "-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
LIB_HEAD = HEADER + "module Lib (T (..), U (..), get) where\nimport GHC.Exts\ndata T = A Int# | B Int#\ndata U = U Int#\n"
LIB_T = LIB_HEAD + "get :: T -> Int#\nget (A x) = x +# 1000#\nget (B x) = x +# 2000#\n{-# NOINLINE get #-}\n"
LIB_U = LIB_HEAD + "get :: U -> Int#\nget (U x) = x\n{-# NOINLINE get #-}\n"
USE_T = HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\nentry :: Int# -> Int#\nentry n = get (A n)\n"
USE_U = HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\nentry :: Int# -> Int#\nentry n = get (U n)\n"


def export(work: Path, sources: dict[str, str], level: str) -> dict[str, dict]:
    src = work / "src"
    src.mkdir(parents=True)
    for name, text in sources.items():
        (src / f"{name}.hs").write_text(text, encoding="utf-8")
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[f"{n}.hs" for n in sources]], cwd=src, timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"frontend failed at {level}:\n{r.stderr[-2000:]}")
    return {n: json.loads((work / "jstg" / f"{n}.jstg.json").read_bytes()) for n in sources}


class InterfaceHashes(unittest.TestCase):
    def test_documents_record_their_hash_and_their_imports_hashes(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                docs = export(Path(tmp) / "t", {"Lib": LIB_T, "Use": USE_T}, level)
                lib, use = docs["Lib"]["interface"], docs["Use"]["interface"]
                self.assertRegex(lib["hash"], HEX32)
                self.assertRegex(use["hash"], HEX32)
                self.assertEqual(lib["imports"], [])
                self.assertEqual(use["imports"], [{"hash": lib["hash"], "module": "Lib"}])

    def test_a_changed_exported_type_changes_the_hash(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                first = export(Path(tmp) / "t", {"Lib": LIB_T, "Use": USE_T}, level)
                changed = export(Path(tmp) / "u", {"Lib": LIB_U, "Use": USE_U}, level)
                self.assertNotEqual(changed["Lib"]["interface"]["hash"], first["Lib"]["interface"]["hash"])
                self.assertEqual(changed["Use"]["interface"]["imports"],
                                 [{"hash": changed["Lib"]["interface"]["hash"], "module": "Lib"}])

    def test_the_same_sources_give_the_same_hashes(self) -> None:
        """Control."""
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                first = export(Path(tmp) / "a", {"Lib": LIB_T, "Use": USE_T}, level)
                again = export(Path(tmp) / "b", {"Lib": LIB_T, "Use": USE_T}, level)
                self.assertEqual(again["Lib"]["interface"], first["Lib"]["interface"])
                self.assertEqual(again["Use"]["interface"], first["Use"]["interface"])


if __name__ == "__main__":
    unittest.main()
