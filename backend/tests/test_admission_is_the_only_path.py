# SPDX-License-Identifier: Apache-2.0
"""No kernel module may reach lowering except through admission.

AC1 requires the backend consume only validated JSTG. `backend/admit/` provides
the admitted entry (`lower_bundle`), but `lowering.lower` remains callable, and
a hand-built `Binding` lowers with no admission at all -- measured:

    lower(Binding(identity="Ghost.f", ...), profile)
      -> ghcjvm.p000….Ghost.f$s0        # Ghost is not a corpus module

Threading an admission receipt through `lower()` would churn 20 test call sites
that legitimately build `Binding` values to test lowering in isolation, and
`lower()` being callable is not itself the defect. The defect would be **kernel
code reaching past admission**, which under the 0004 freeze's severity rule is
a HIGH rather than a bound: steps 6-8 will call into lowering, so it is a
plausible non-adversarial change, not an adversarial one.

This asserts the structural property instead: the only modules that may call
`lower` are `lowering/` itself and `admit/`. Drift is caught; a test that
deliberately exercises lowering in isolation is not.

STATED BOUND (freeze §2): this is a static call-site scan over `backend/**.py`.
It does not see a call built by `getattr`, `eval`, or an alias, and it says
nothing about callers outside `backend/`.
"""
from __future__ import annotations

import ast
import pathlib
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
BACKEND = ROOT / "backend"
PERMITTED = {"lowering", "admit", "tests"}


def _modules_calling_lower() -> dict[str, list[int]]:
    out: dict[str, list[int]] = {}
    for p in sorted(BACKEND.rglob("*.py")):
        if "__pycache__" in p.parts:
            continue
        try:
            tree = ast.parse(p.read_text(encoding="utf-8"))
        except SyntaxError:
            continue
        lines = [
            n.lineno for n in ast.walk(tree)
            if isinstance(n, ast.Call)
            and ((isinstance(n.func, ast.Name) and n.func.id == "lower")
                 or (isinstance(n.func, ast.Attribute) and n.func.attr == "lower"))
        ]
        if lines:
            out[p.relative_to(BACKEND).as_posix()] = lines
    return out


class AdmissionIsTheOnlyPathTests(unittest.TestCase):
    def test_the_scan_finds_the_known_callers(self) -> None:
        """Control. A scan finding nothing would make the assertion vacuous."""
        found = _modules_calling_lower()
        self.assertTrue(
            found, "the call-site scan found no call to lower() anywhere, so "
                   "it is not scanning what it claims to scan")

    def test_no_module_outside_lowering_or_admit_calls_lower(self) -> None:
        offenders = {
            mod: lines for mod, lines in _modules_calling_lower().items()
            if pathlib.PurePosixPath(mod).parts[0] not in PERMITTED
        }
        self.assertEqual(
            offenders, {},
            "these kernel modules call lowering directly, bypassing admission:\n"
            + "\n".join(f"  {m}: lines {ls}" for m, ls in offenders.items())
            + "\nAC1 requires the backend consume only validated JSTG. Reach "
              "lowering through admit.lower_bundle, which refuses a bad magic "
              "(R1.2), a declared feature (R2.6) and a validation error.")


if __name__ == "__main__":
    unittest.main()
