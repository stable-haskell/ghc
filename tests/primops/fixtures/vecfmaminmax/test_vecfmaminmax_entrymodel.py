# SPDX-License-Identifier: Apache-2.0
"""601-row entry/model contract checks for the FMA+min/max corpus.

Runnable NOW: pure stdlib Python, no GHC/java/nix/network. The Haskell
corpus under test (tests/primops/fixtures/vecfmaminmax/*.hs) is staged
(sources only; the coordinator runs the GHC/native legs). This suite
pins the VecFmaMinMaxEntry 601-row contract (selector geometry, frozen
worker/case-range map verbatim against the Slice/Model headers, dispatch
agreement row-for-row, default-arm probe), the scalar-model provenance
(VecFmaMinMaxModelMain imports the Model alone and prints rows 0..600),
and the consumer/capture agreement (VecFmaMinMaxHaskellCheck row count
and link names, reg-case febuild ENTRY+SLICE wiring).

Run from the repository root:
`python3 tests/primops/fixtures/vecfmaminmax/test_vecfmaminmax_entrymodel.py`
or via pytest collection.
"""

from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
ENTRY = HERE / "VecFmaMinMaxEntry.hs"
SLICE = HERE / "VecFmaMinMaxSlice.hs"
MODEL = HERE / "VecFmaMinMaxModel.hs"
MAIN = HERE / "VecFmaMinMaxModelMain.hs"
REPO = HERE.parents[3]
REG = REPO / "tests" / "primops" / "reg_cases" / "vec-fmaminmax.json"
CHECK = (REPO / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
         / "VecFmaMinMaxHaskellCheck.java")

CASE_COUNT = 600
ROWS = 601

MAP_RE = re.compile(r"^-- (w\w+) / (m\w+): cases (\d+)-(\d+)$")
SLICE_ARM_RE = re.compile(r"^  (\d+)# -> (w\w+) (\d+)# (\d+)#$", re.M)
MODEL_ARM_RE = re.compile(r"^  (\d+)# -> (m\w+) (\d+)# (\d+)#$", re.M)
# Symbolic primops are infix-only; a `case <op>` scrutinee never parses.
PREFIX_OP_RE = re.compile(r"case\s+(==#|/=#|<#|>#|<=#|>=#|\+#|-#|\*#)\s")


def read_text(path):
    return Path(path).read_text(encoding="utf-8")


def strip_comments(text):
    return "\n".join(line.split("--", 1)[0] for line in text.split("\n"))


def frozen_block(text):
    lines = text.split("\n")
    begin = lines.index("-- BEGIN frozen map")
    end = lines.index("-- END frozen map")
    block = lines[begin + 1:end]
    assert len(block) == 84, len(block)
    return block


def dispatch_arms(text, header, arm_re):
    start = text.index(header)
    arms = arm_re.findall(text[start:])
    default = re.findall(r"^  _ -> -1#$", text[start:], re.M)
    return arms, default


class EntryContract(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = read_text(ENTRY)
        cls.code = strip_comments(cls.text)

    def test_spdx_module_imports(self):
        self.assertTrue(self.text.startswith(
            "-- SPDX-License-Identifier: Apache-2.0\n"))
        self.assertIn("module VecFmaMinMaxEntry (entry) where", self.text)
        self.assertIn("import qualified VecFmaMinMaxSlice as Slice", self.text)
        self.assertNotIn("VecFmaMinMaxModel", self.code)
        self.assertIn("{-# NOINLINE entry #-}", self.text)
        self.assertIn("entry :: Int# -> Int#", self.code)
        nopragma = "\n".join(l for l in self.text.split("\n")
                               if not l.startswith("{-#"))
        self.assertNotIn("{-", nopragma)

    def test_selector_geometry(self):
        self.assertIn("let n = andI# n0 0x7FFFFFFF#", self.code)
        self.assertIn("in case n of", self.code)
        # Committed default-arm probe delegates to the Slice default.
        self.assertIn("600# -> Slice.entry 600#", self.code)
        # In-contract selectors ride the flat passthrough bound.
        self.assertIn("case n <# 600# of", self.code)
        self.assertIn("1# -> Slice.entry n", self.code)
        # Out-of-contract selectors mirror the Slice default.
        self.assertIn("_ -> -1#", self.code)

    def test_no_prefix_operator_misuse(self):
        # Regression shape for the VecFmaEdgeEntry :84 parse error:
        # symbolic primops never open a scrutinee in this entry.
        self.assertEqual(PREFIX_OP_RE.findall(self.code), [])
        self.assertEqual(PREFIX_OP_RE.findall(read_text(MAIN)), [])

    def test_no_reimplementation(self):
        self.assertEqual(re.findall(r"^w(?:Fmadd|Fmsub|Fnmadd|Fnmsub|Min|Max)",
                                    self.code, re.M), [])
        self.assertEqual(re.findall(r"^m(?:Fmadd|Fmsub|Fnmadd|Fnmsub|Min|Max)",
                                    self.code, re.M), [])
        vec = re.findall(r"(?:pack|unpack|fmadd|fmsub|fnmadd|fnmsub|min|max)"
                         r"(?:Int|Word|Float|Double)\w*X\d+#", self.code)
        self.assertEqual(vec, [])

    def test_ascii_and_delimiters(self):
        raw = ENTRY.read_bytes()
        self.assertEqual(raw, raw.decode("ascii").encode("ascii"))
        self.assertNotIn(b"\t", raw)
        for a, b in (("(", ")"), ("[", "]"), ("{", "}")):
            self.assertEqual(self.text.count(a), self.text.count(b), a)


class FrozenMap(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.entry_map = frozen_block(read_text(ENTRY))
        cls.slice_text = read_text(SLICE)
        cls.model_text = read_text(MODEL)

    def test_map_verbatim_in_slice_and_model(self):
        parsed = []
        for line in self.entry_map:
            match = MAP_RE.match(line)
            self.assertIsNotNone(match, line)
            parsed.append(match.groups())
            self.assertIn(line, self.slice_text, line)
            self.assertIn(line, self.model_text, line)
        self.assertEqual(len(parsed), 84)

    def test_map_tiles_corpus(self):
        ranges = [(int(lo), int(hi)) for _, _, lo, hi
                  in (MAP_RE.match(line).groups() for line in self.entry_map)]
        covered = [0] * CASE_COUNT
        for lo, hi in ranges:
            for n in range(lo, hi + 1):
                covered[n] += 1
        self.assertEqual(covered, [1] * CASE_COUNT)
        # Window census: 24 FMA x 12, 48 integer min/max x 4, 12 FP x 10.
        widths = sorted(hi - lo + 1 for lo, hi in ranges)
        self.assertEqual(widths, [4] * 48 + [10] * 12 + [12] * 24)

    def test_worker_names_disjoint_and_complete(self):
        pairs = [MAP_RE.match(line).groups()[:2] for line in self.entry_map]
        workers, models = zip(*pairs)
        self.assertEqual(len(set(workers)), 84)
        self.assertEqual(len(set(models)), 84)
        self.assertTrue(all(w.startswith("w") for w in workers))
        self.assertTrue(all(m.startswith("m") for m in models))
        self.assertEqual(set(workers) & set(models), set())

    def test_slice_dispatch_agrees_row_for_row(self):
        owner = {}
        for line in self.entry_map:
            worker, _, lo, hi = MAP_RE.match(line).groups()
            for n in range(int(lo), int(hi) + 1):
                owner[n] = worker
        arms, default = dispatch_arms(self.slice_text,
                                      "entry n = case n of", SLICE_ARM_RE)
        self.assertEqual(len(arms), CASE_COUNT)
        self.assertEqual([int(n) for n, _, _, _ in arms],
                         list(range(CASE_COUNT)))
        for n, worker, _, _ in arms:
            self.assertEqual(worker, owner[int(n)], n)
        self.assertEqual(len(default), 1)

    def test_model_dispatch_agrees_row_for_row(self):
        owner = {}
        for line in self.entry_map:
            _, model, lo, hi = MAP_RE.match(line).groups()
            for n in range(int(lo), int(hi) + 1):
                owner[n] = model
        arms, default = dispatch_arms(self.model_text,
                                      "modelEntry n = case n of",
                                      MODEL_ARM_RE)
        self.assertEqual(len(arms), CASE_COUNT)
        self.assertEqual([int(n) for n, _, _, _ in arms],
                         list(range(CASE_COUNT)))
        for n, worker, _, _ in arms:
            self.assertEqual(worker, owner[int(n)], n)
        self.assertEqual(len(default), 1)

    def test_case_counts(self):
        self.assertIn("caseCount = 600", self.slice_text)
        self.assertIn("caseCount = 600", self.model_text)


class ModelMainProvenance(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = read_text(MAIN)
        cls.code = strip_comments(cls.text)

    def test_model_alone_and_601_rows(self):
        self.assertIn("module Main where", self.text)
        self.assertIn("import VecFmaMinMaxModel (modelEntry)", self.code)
        self.assertNotIn("VecFmaMinMaxSlice", self.code)
        self.assertIn("mapM_ observe [0 .. 600]", self.code)
        self.assertEqual(CASE_COUNT + 1, ROWS)

    def test_capture_provenance_recorded(self):
        # The capture recipe (flags must match any slice-native leg) is
        # recorded in the driver header for the coordinator-owned run.
        self.assertIn("ghc --make -O1 -mfma -itests/primops/fixtures/"
                      "vecfmaminmax", self.text)
        self.assertIn("VecFmaMinMaxModelMain.hs -o vecfmaminmax-model-probe",
                      self.text)


class ConsumerAgreement(unittest.TestCase):
    def test_haskell_check_row_contract(self):
        text = read_text(CHECK)
        self.assertIn("private static final int CASE_COUNT = 600;", text)
        self.assertIn('ENTRY_MODULE = "VecFmaMinMaxEntry";', text)
        self.assertIn('ENTRY_CLOSURE = "entry";', text)
        self.assertIn("link(ENTRY_MODULE, ENTRY_CLOSURE, 1,", text)
        self.assertIn('List.of("int"), List.of("int")', text)

    def test_reg_febuild_wiring(self):
        doc = json.loads(REG.read_text(encoding="utf-8"))
        legs = {leg["name"]: leg for leg in doc["legs"]}
        for name in ("febuild-O0", "febuild-O1"):
            leg = legs[name]
            self.assertEqual(leg["entry"], "VecFmaMinMaxEntry.entry")
            self.assertEqual(leg["sources"], [
                "{fixtures}/vecfmaminmax/VecFmaMinMaxEntry.hs",
                "{fixtures}/vecfmaminmax/VecFmaMinMaxSlice.hs"])

    def test_reg_provenance_reasons(self):
        doc = json.loads(REG.read_text(encoding="utf-8"))
        legs = {leg["name"]: leg for leg in doc["legs"]}
        # The scalar-model driver is a persisted author-supplied input;
        # only the GHC capture run stays coordinator-owned.
        self.assertIn("VecFmaMinMaxModelMain.hs",
                      legs["native-scalar-model"]["reason"])
        for name in ("scalar-model-diff-O0", "scalar-model-diff-O1"):
            self.assertIn("VecFmaMinMaxHaskellCheck", legs[name]["reason"])

    def test_required_members_present(self):
        names = {p.name for p in HERE.iterdir() if p.is_file()}
        for required in ("VecFmaMinMaxEntry.hs", "VecFmaMinMaxModel.hs",
                         "VecFmaMinMaxModelMain.hs", "VecFmaMinMaxSlice.hs"):
            self.assertIn(required, names)


if __name__ == "__main__":
    unittest.main()
