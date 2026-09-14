# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 finding F4, Goal 0005 freeze §11 and N08: a join point whose
arguments and free variables need more registers than a lane has refuses its
top-level binding, not its module.

`finish` is a join point with 33 free word variables, each bound by a case on
a separate call, so none can be duplicated into it. Where `entry` does not
reach the offender, the offender is refused in its manifest and the program
links and runs; where `entry` is the offender, the link is refused naming the
join point. Before F4 both builds failed in the compiler (exit 4, "more word
values than registers").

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

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
LEVELS = ("-O0", "-O1")
TIMEOUT = 900
WIDTH = 33


def offender(name: str) -> str:
    """`name` binds 33 words by case and passes them all to one join point, used from three alternatives."""
    opens = "".join(f"case mix n {i}# of {{ v{i} -> " for i in range(WIDTH))
    total = " +# ".join(f"v{i}" for i in range(WIDTH))
    body = (f"let {{ finish :: Int# -> Int#; finish x = x +# {total} }} in "
            "case pick n of { 0# -> finish 1#; 1# -> finish 2#; _ -> finish 3# }")
    return f"{name} :: Int# -> Int#\n{name} n = {opens}{body}{' }' * WIDTH}\n{{-# NOINLINE {name} #-}}\n"


def source(module: str, exports: str, rest: str) -> str:
    return ("-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
            f"module {module} ({exports}) where\nimport GHC.Exts\n\n"
            "mix :: Int# -> Int# -> Int#\nmix a b = xorI# (a *# 31#) b\n{-# NOINLINE mix #-}\n\n"
            "pick :: Int# -> Int#\npick k = remInt# k 3#\n{-# NOINLINE pick #-}\n\n" + rest)


class RegisterCapacity(unittest.TestCase):
    def build(self, tmp: Path, module: str, text: str, level: str):
        src = tmp / f"{module}.hs"
        src.write_text(text, encoding="utf-8")
        out = tmp / f"{module}{level}"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{module}.entry", level,
                           str(src)], timeout=TIMEOUT)
        return r, out

    def test_an_unreachable_offender_is_refused_alone_and_the_program_runs(self) -> None:
        """Control for the reachable case: the same join point, not reached from entry."""
        text = source("Unreached", "entry, unused", offender("unused") + "\nentry :: Int# -> Int#\nentry n = n *# 3#\n")
        with tempfile.TemporaryDirectory() as tmp:
            for level in LEVELS:
                with self.subTest(level=level):
                    r, out = self.build(Path(tmp), "Unreached", text, level)
                    self.assertEqual(r.returncode, 0, r.stderr[-3000:])
                    self.assertIn("refused Unreached.unused", r.stderr)
                    self.assertIn("join point finish#0 needs more than 32 registers per lane", r.stderr)
                    run = procgroup.run([sys.executable, str(DRIVER), "run", str(out / "program.jar"), "Unreached.entry",
                                         "7"], timeout=TIMEOUT)
                    self.assertEqual((run.returncode, run.stdout), (0, "21\n"), run.stderr[-2000:])

    def test_a_reachable_offender_is_refused_at_link_naming_the_join_point(self) -> None:
        text = source("Reached", "entry", offender("entry"))
        with tempfile.TemporaryDirectory() as tmp:
            for level in LEVELS:
                with self.subTest(level=level):
                    r, out = self.build(Path(tmp), "Reached", text, level)
                    self.assertEqual(r.returncode, 5, r.stderr[-3000:])
                    self.assertIn("reachable binding Reached.entry is refused: join point finish#0 needs more than 32 "
                                  "registers per lane", r.stderr)
                    self.assertFalse((out / "program.jar").exists())


if __name__ == "__main__":
    unittest.main()
