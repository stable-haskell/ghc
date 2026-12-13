# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for W182 libm/memcpy/getenv.

Defects: three live ``testsuite-pixel`` foreign-operation refusals
(``d4``/``d3``):

* ``cgrun035: foreign operation cos`` -- the C ``libm`` lane has no
  foreign row (only the ``cosDouble#`` primop exists, over
  ``NativeMath``).
* ``foreign operation memcpy`` -- ``GHC.Internal.Event.Array`` /
  ``GHC.Internal.IO.Handle.Text`` copy loops refuse (only ``memmove``
  is admitted).
* ``GHC.Internal.System.Environment.getEnv14: foreign operation
  getenv`` -- the ``$wlvl`` environment probe refuses (verified in
  ``.build/boot-archive/docs/GHC.Internal.System.Environment.jstg.json``:
  ``ccall unsafe static getenv(addr, void#) -> [addr]``; the memcpy
  shape ``(addr, addr, len, void#) -> [addr]`` is verified the same way
  in ``GHC.Internal.Event.Array`` / ``GHC.Internal.IO.Handle.Text``).

Fix (no new flags, no new native dependencies): admit the exact pinned
shapes in ``Admission`` (34-symbol ``LIBM_*`` rows onto the frozen
``NativeMath`` facade, ``MEMCPY_LABEL`` with ``word64``/``int64``
length onto ``MemMoveOps.move``, ``GETENV_LABEL`` onto the new
pure-JDK ``EnvOps.getenv``), lower them in ``Codegen``, and fence them
out of the ``$jvmDirect`` user-FFI path in ``JvmDirectWorkerLowering``.
``setenv``/``putenv``/``unsetenv``/``system`` stay refused.

Scope (``INV-TEST-001``): the oracles here are the pinned
boot-archive JSTG documents and the ``NativeMath`` frozen 34-symbol
table -- both read, never edited, by this triad. Live compile/link
proof lives in ``W182LibmMemcpyGetenvCheck`` (compiler) and
``EnvOpsCheck`` (RTS); this triad pins the source contract.
"""

from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMPILER_TEST = ROOT / "jvm/compiler/test/ghcjvm/compiler"
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
DOCS = ROOT / ".build/boot-archive/docs"
FIXTURES = ROOT / "tests/fixtures/ghcjvm/compiler/w182-libm-memcpy-getenv"

ADMISSION = (COMPILER / "Admission.java").read_text()
CODEGEN = (COMPILER / "Codegen.java").read_text()
WORKER = (COMPILER / "JvmDirectWorkerLowering.java").read_text()
NATIVE_MATH = (RTS / "NativeMath.java").read_text()
ENV_OPS = (RTS / "EnvOps.java").read_text()

# The frozen 34 libm C symbols, in NativeMath TABLE order.
LIBM_DOUBLE = ["exp", "expm1", "log", "log1p", "pow", "sin", "cos",
               "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh",
               "asinh", "acosh", "atanh"]
LIBM_FLOAT = [s + "f" for s in LIBM_DOUBLE]


def foreign_ops(doc_path: Path, label: str) -> list[dict]:
    """Every ``e == op`` node with the given foreign label in a JSTG doc."""
    doc = json.loads(doc_path.read_text())
    hits: list[dict] = []

    def walk(node: object) -> None:
        if isinstance(node, dict):
            if "op" in node and "args" in node:
                op = node["op"]
                if isinstance(op, dict) and op.get("label") == label:
                    hits.append(node)
            for value in node.values():
                walk(value)
        elif isinstance(node, list):
            for value in node:
                walk(value)

    walk(doc)
    return hits


class W182RegressionTests(unittest.TestCase):
    def test_refused_labels_are_now_gated(self) -> None:
        # The exact live refusal strings name labels that must now be
        # allowlisted: cos (cgrun035), memcpy, getenv (getEnv14).
        for label in ("cos", "memcpy", "getenv"):
            self.assertIn(
                f'"{label}"', ADMISSION,
                f"regression: {label} has no Admission row")

    def test_new_predicates_join_the_allowlist_gate(self) -> None:
        for predicate in ("memcpyCopy(op)", "getenvForeign(op)",
                          "libmForeign(op)"):
            self.assertIn(
                predicate, ADMISSION,
                f"regression: {predicate} is not in the foreign gate")

    def test_codegen_dispatches_all_three(self) -> None:
        self.assertIn("Admission.MEMCPY_LABEL", CODEGEN)
        self.assertIn("Admission.GETENV_LABEL", CODEGEN)
        self.assertIn("Admission.isLibmLabel(label)", CODEGEN)
        self.assertIn("emitMemcpyCopy(op, k, m)", CODEGEN)
        self.assertIn("emitGetenvForeign(op, k, m)", CODEGEN)
        self.assertIn("emitLibmForeign(op, k, m)", CODEGEN)

    def test_worker_fences_all_three_from_user_ffi(self) -> None:
        self.assertIn("Admission.MEMCPY_LABEL", WORKER)
        self.assertIn("Admission.GETENV_LABEL", WORKER)
        self.assertIn("Admission.isLibmLabel(label)", WORKER)

    def test_getenv_shape_matches_pinned_jstg(self) -> None:
        # Independent oracle: the pinned boot-archive document carries
        # the exact shape the new row must admit.
        ops = foreign_ops(
            DOCS / "GHC.Internal.System.Environment.jstg.json", "getenv")
        self.assertTrue(ops, "regression: no pinned getenv op found")
        for node in ops:
            self.assertEqual(node["op"]["conv"], "ccall")
            self.assertEqual(node["op"]["safety"], "unsafe")
            self.assertEqual(node["op"]["target"], "static")
            self.assertTrue(node["op"]["is_function"])
            self.assertEqual(len(node["args"]), 2)
            self.assertEqual(node["result_reps"], ["addr"])

    def test_memcpy_shape_matches_pinned_jstg(self) -> None:
        ops = foreign_ops(
            DOCS / "GHC.Internal.Event.Array.jstg.json", "memcpy")
        text_ops = foreign_ops(
            DOCS / "GHC.Internal.IO.Handle.Text.jstg.json", "memcpy")
        self.assertTrue(ops and text_ops,
                        "regression: no pinned memcpy ops found")
        for node in ops + text_ops:
            self.assertEqual(node["op"]["conv"], "ccall")
            self.assertEqual(node["op"]["safety"], "unsafe")
            self.assertEqual(node["op"]["target"], "static")
            self.assertTrue(node["op"]["is_function"])
            self.assertEqual(len(node["args"]), 4)
            self.assertEqual(node["result_reps"], ["addr"])


class W182PositiveTests(unittest.TestCase):
    def test_all_34_libm_symbols_map_to_real_facades(self) -> None:
        # Every frozen C symbol resolves through libmMethod to a
        # NativeMath lane that exists with the exact (long)->long or
        # (long,long)->long transport (bit-transparent, no conversion).
        for symbol in LIBM_DOUBLE + LIBM_FLOAT:
            if symbol == "pow":
                method, desc = "powerDouble", "(long xBits, long yBits)"
            elif symbol == "powf":
                method, desc = "powerFloat", "(long xBits, long yBits)"
            elif symbol.endswith("f"):
                method = symbol[:-1] + "Float"
                desc = "(long bits)"
            else:
                method = symbol + "Double"
                desc = "(long bits)"
            self.assertIn(
                f"public static long {method}{desc}", NATIVE_MATH,
                f"positive: NativeMath.{method} lane missing")

    def test_libm_table_matches_admission_sets(self) -> None:
        rows = re.findall(r'"([a-z0-9]+):f(?:32|64):[12]"', NATIVE_MATH)
        self.assertEqual(len(rows), 34)
        for symbol in rows:
            self.assertTrue(
                f'"{symbol}"' in ADMISSION,
                f"positive: frozen symbol {symbol} not admitted")

    def test_memcpy_accepts_both_length_reps(self) -> None:
        predicate = ADMISSION.split("boolean memcpyCopy")[1].split(
            "boolean getenvForeign")[0]
        self.assertIn("ONE_WORD64", predicate)
        self.assertIn("ONE_INT64", predicate)

    def test_getenv_leg_covers_present_unset_empty(self) -> None:
        self.assertIn("System.getenv(key)", ENV_OPS)
        self.assertIn("Addr.nullAddr()", ENV_OPS)
        self.assertIn("key.isEmpty()", ENV_OPS)
        self.assertIn("Addr.staticBytes(bytes)", ENV_OPS)

    def test_getenv_leg_is_pure_jdk(self) -> None:
        code = re.sub(r"/\*.*?\*/", "", ENV_OPS, flags=re.DOTALL)
        code = re.sub(r"//[^\n]*", "", code)
        for token in ("MemorySegment", "SymbolLookup", "FunctionDescriptor",
                      "MethodHandle", "NativeAccess", "Unsafe",
                      "loadLibrary", "isNativeProfile",
                      "selectNativeProfile"):
            self.assertNotIn(token, code)
        self.assertNotIn("import java.lang.foreign", code)

    def test_fixtures_and_checks_exist(self) -> None:
        for name in ("LibmCosOk", "LibmCosfOk", "LibmPowOk", "MemcpyOk",
                     "MemcpyInt64Ok", "GetenvOk"):
            self.assertTrue((FIXTURES / f"{name}.jstg.json").exists())
        self.assertTrue(
            (COMPILER_TEST / "W182LibmMemcpyGetenvCheck.java").exists())


class W182NegativeTests(unittest.TestCase):
    def test_write_paths_stay_refused(self) -> None:
        # No label, constant, or predicate admits the mutating
        # environment/process surface.
        self.assertIsNone(
            re.search(r'=\s*"(setenv|putenv|__hsbase_unsetenv|system)"',
                      ADMISSION),
            "negative: a write-path label is admitted")

    def test_new_rows_pin_calling_convention(self) -> None:
        for predicate in ("memcpyCopy", "getenvForeign", "libmForeign"):
            body = ADMISSION.split(f"boolean {predicate}")[1].split(
                "\n    }\n")[0]
            self.assertIn('"ccall"', body)
            self.assertIn('"unsafe"', body)
            self.assertIn('"static"', body)
            self.assertIn("Boolean.TRUE.equals(o.isFunction())", body)

    def test_no_math_fallback_in_native_math(self) -> None:
        # Goal 0024 pure-vs-native invariant: the pure profile refuses
        # loudly; java.lang.Math/StrictMath must never fill the lane.
        self.assertNotIn("StrictMath.", NATIVE_MATH)
        self.assertNotIn("import java.lang.Math", NATIVE_MATH)
        self.assertEqual(
            re.findall(r"(?<![A-Za-z])Math\.[a-z]+", NATIVE_MATH), [])

    def test_env_ops_exposes_only_getenv(self) -> None:
        self.assertEqual(len(re.findall(r"public static \w+ \w+\(",
                                        ENV_OPS)), 1)
        self.assertIn("public static Addr getenv(Addr name)", ENV_OPS)

    def test_safe_and_dynamic_variants_stay_out(self) -> None:
        # The new shapes admit unsafe/static only; every other
        # safety/target still dies in needFeature with the attributed
        # foreign-operation kind.
        for predicate in ("memcpyCopy", "getenvForeign", "libmForeign"):
            body = ADMISSION.split(f"boolean {predicate}")[1].split(
                "\n    }\n")[0]
            self.assertNotIn('"safe"', body)
            self.assertNotIn('"dynamic"', body)
            self.assertNotIn('"capi"', body)


if __name__ == "__main__":
    unittest.main()
