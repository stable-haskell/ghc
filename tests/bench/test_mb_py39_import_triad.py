from __future__ import annotations

"""P0 test-runner hygiene triad: Python 3.9 import compatibility guard.

``test_mb_clr_tier7_b3_triad`` shells out to its sibling
``test_mb_clr_cil_emit_b3_triad``, which failed to import under macOS
``/usr/bin/python3`` (3.9) with ``TypeError: unsupported operand
type(s) for |: 'type' and 'NoneType'`` on ``def find_dotnet() ->
str | None:`` (PEP-604 unions evaluate eagerly on 3.9 without
``from __future__ import annotations``).

Owned paths (this test plus)::

    tests/bench/test_mb_clr_cil_emit_b3_triad.py
    tests/bench/test_mb_clr_malloc_cast_triad.py
    tests/bench/test_mb_clr_tier5_b3_triad.py
    tests/bench/test_mb_clr_tier6_b3_triad.py
    tests/bench/test_mb_py39_import_triad.py

Run::

    python3 -m unittest tests.bench.test_mb_py39_import_triad -v

Legs: (1) regression pins the exact sibling import that failed before
the fix; (2) positive imports every ``tests/bench/test_mb_*.py``
module under ``/usr/bin/python3`` with zero ``TypeError``; (3)
negative proves the guard discriminates: a PEP-604 probe *without*
the future import still fails closed on 3.9 while the same probe
*with* it imports clean.
"""

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
BENCH_DIR = REPO / "tests" / "bench"
#: The macOS system interpreter this guard pins (3.9 series).
PY39 = Path("/usr/bin/python3")
#: Sibling whose eager ``str | None`` annotation was the exact 3.9
#: failure (``def find_dotnet() -> str | None:``).
REGRESSION_MODULE = "tests.bench.test_mb_clr_cil_emit_b3_triad"


def _modules() -> list[str]:
    """All ``test_mb_*.py`` bench modules as dotted names, sorted."""
    return sorted(
        "tests.bench." + p.stem for p in BENCH_DIR.glob("test_mb_*.py")
    )


def _run_py39(args: list[str], timeout: int = 600) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(PY39)] + args,
        cwd=REPO,
        capture_output=True,
        text=True,
        timeout=timeout,
    )


class RegressionPy39ImportTests(unittest.TestCase):
    """Regression leg: the exact sibling import that failed on 3.9."""

    def test_cil_emit_sibling_imports_on_py39(self) -> None:
        """``test_mb_clr_cil_emit_b3_triad`` imports under ``/usr/bin/python3``."""
        if not PY39.is_file():
            self.skipTest(f"no {PY39} (macOS 3.9 leg)")
        try:
            proc = _run_py39(
                ["-c", f"import {REGRESSION_MODULE}"])
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.fail(f"py39 import probe failed to run: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        self.assertNotIn("TypeError", combined,
                         msg=f"PEP-604 TypeError on 3.9:\n{combined[-2000:]}")
        self.assertEqual(proc.returncode, 0,
                         msg=f"sibling import failed on 3.9:\n{combined[-2000:]}")


class PositivePy39ImportTests(unittest.TestCase):
    """Positive leg: every ``test_mb_*.py`` module imports on 3.9."""

    def test_all_mb_modules_import_on_py39(self) -> None:
        """No ``test_mb_*.py`` module raises ``TypeError`` on 3.9."""
        if not PY39.is_file():
            self.skipTest(f"no {PY39} (macOS 3.9 leg)")
        modules = _modules()
        self.assertGreater(len(modules), 0, msg="no test_mb_*.py modules found")
        # One interpreter spawn imports everything; failures are
        # reported per module for a discriminating message.
        script = (
            "import importlib, traceback\n"
            "mods = " + repr(modules) + "\n"
            "bad = []\n"
            "for m in mods:\n"
            "    try:\n"
            "        importlib.import_module(m)\n"
            "    except Exception as e:\n"
            "        bad.append(f'{m}: {type(e).__name__}: {e}')\n"
            "print('\\n'.join(bad))\n"
            "raise SystemExit(1 if bad else 0)\n"
        )
        try:
            proc = _run_py39(["-c", script])
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.fail(f"py39 sweep probe failed to run: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        self.assertEqual(proc.returncode, 0,
                         msg=f"modules failing on 3.9:\n{combined[-3000:]}")
        self.assertNotIn("TypeError", combined,
                         msg=f"PEP-604 TypeError on 3.9:\n{combined[-3000:]}")

    def test_all_mb_modules_have_future_import_when_needed(self) -> None:
        """Any module using ``X | Y`` annotations carries the future import."""
        import ast

        offenders = []
        for dotted in _modules():
            path = REPO.joinpath(*dotted.split(".")).with_suffix(".py")
            text = path.read_text(encoding="utf-8")
            if "from __future__ import annotations" in text:
                continue
            tree = ast.parse(text)
            found = False
            for node in ast.walk(tree):
                anns: list[ast.AST] = []
                if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                    for a in list(node.args.args) + list(
                            node.args.kwonlyargs):
                        if a.annotation is not None:
                            anns.append(a.annotation)
                    if node.returns is not None:
                        anns.append(node.returns)
                elif isinstance(node, ast.AnnAssign):
                    anns.append(node.annotation)
                for ann in anns:
                    for sub in ast.walk(ann):
                        if isinstance(sub, ast.BinOp) and isinstance(
                                sub.op, ast.BitOr):
                            found = True
                            break
                    if found:
                        break
                if found:
                    break
            if found:
                offenders.append(dotted)
        self.assertEqual(offenders, [],
                         msg=f"PEP-604 unions without future import: {offenders}")


class NegativePy39ImportTests(unittest.TestCase):
    """Negative leg: the guard discriminates real 3.9 failures."""

    def test_pep604_without_future_fails_closed_on_py39(self) -> None:
        """A probe lacking the future import must fail with ``TypeError``."""
        if not PY39.is_file():
            self.skipTest(f"no {PY39} (macOS 3.9 leg)")
        with tempfile.TemporaryDirectory() as tmp:
            probe = Path(tmp) / "probe_no_future.py"
            probe.write_text(
                "def find_dotnet() -> str | None:\n"
                "    return None\n",
                encoding="utf-8",
            )
            try:
                proc = _run_py39(["-c",
                                  "import sys; sys.path.insert(0, "
                                  + repr(tmp) + "); "
                                  "import probe_no_future"])
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"py39 probe failed to run: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        self.assertNotEqual(proc.returncode, 0,
                            msg="probe without future import unexpectedly "
                                "imported on 3.9 (guard would not discriminate)")
        self.assertIn("TypeError", combined,
                      msg=f"expected PEP-604 TypeError, got:\n{combined[-2000:]}")

    def test_pep604_with_future_imports_clean_on_py39(self) -> None:
        """The same probe *with* the future import must import clean."""
        if not PY39.is_file():
            self.skipTest(f"no {PY39} (macOS 3.9 leg)")
        with tempfile.TemporaryDirectory() as tmp:
            probe = Path(tmp) / "probe_with_future.py"
            probe.write_text(
                "from __future__ import annotations\n"
                "def find_dotnet() -> str | None:\n"
                "    return None\n",
                encoding="utf-8",
            )
            try:
                proc = _run_py39(["-c",
                                  "import sys; sys.path.insert(0, "
                                  + repr(tmp) + "); "
                                  "import probe_with_future"])
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"py39 probe failed to run: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        self.assertEqual(proc.returncode, 0,
                         msg=f"future-import probe failed on 3.9:\n"
                             f"{combined[-2000:]}")


if __name__ == "__main__":
    unittest.main()
