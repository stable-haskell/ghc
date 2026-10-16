#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W0.5 primop table: regeneration gate and implemented-name mapping."""
from __future__ import annotations

import copy
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "scripts" / "check_primops.py"
TABLE = ROOT / "primops" / "generated" / "table.jsonl"
PIN = ROOT / "primops" / "PIN.json"
MANIFEST = ROOT / "sources" / "manifest.json"
VENDOR = ROOT / "primops" / "vendor" / "primops.txt.pp"

sys.path.insert(0, str(ROOT / "scripts"))
import generate_primops as gen  # noqa: E402


class PrimopTableTests(unittest.TestCase):
    def test_checked_in_table_exists(self) -> None:
        self.assertTrue(TABLE.is_file(), "primops/generated/table.jsonl missing")
        lines = TABLE.read_text(encoding="utf-8").splitlines()
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        self.assertEqual(len(lines), pin["expected_primop_rows"])

    def test_pin_present(self) -> None:
        self.assertTrue(PIN.is_file())
        data = PIN.read_text(encoding="utf-8")
        self.assertIn("8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a", data)

    def test_pin_matches_manifest_ghc_src(self) -> None:
        """P5-4: PIN.json must not drift from sources/manifest.json ghc-src."""
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
        ghc = next(s for s in manifest["sources"] if s["id"] == "ghc-src")
        self.assertEqual(pin["rev"], ghc["rev"])
        self.assertEqual(pin["origin"], ghc["origin"])
        self.assertEqual(pin["ref"], ghc["ref"])
        self.assertEqual(pin["ghc_source_id"], ghc["id"])

    def test_row_count_matches_independent_count(self) -> None:
        """P5-1: rows == primop lines + AccessOps expansions + VBA + VINT
        + VARITH + VFMA + VSTRUCT + VOFFADDR concrete; corrupt reps gone."""
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        text = VENDOR.read_text(encoding="utf-8")
        independent = gen.independent_expected_row_count(text)
        self.assertEqual(independent, 765)
        catalog = json.loads(
            (ROOT / "tests" / "primops" / "fixtures" / "vec-bytearray"
             / "concrete-shapes.json").read_text(encoding="utf-8")
        )
        vba_rows = len(catalog["operations"])
        self.assertEqual(vba_rows, 180)
        vint_catalog = json.loads(
            (ROOT / "tests" / "primops" / "fixtures" / "vecintdiv"
             / "concrete-shapes.json").read_text(encoding="utf-8")
        )
        vint_rows = len(vint_catalog["operations"])
        self.assertEqual(vint_rows, 48)
        varith_catalog = json.loads(
            (ROOT / "tests" / "primops" / "fixtures" / "vecarith"
             / "concrete-shapes.json").read_text(encoding="utf-8")
        )
        varith_rows = len(varith_catalog["operations"])
        self.assertEqual(varith_rows, 114)
        vfma_catalog = json.loads(
            (ROOT / "tests" / "primops" / "fixtures" / "vecfmaminmax"
             / "concrete-shapes.json").read_text(encoding="utf-8")
        )
        vfma_rows = len(vfma_catalog["operations"])
        self.assertEqual(vfma_rows, 84)
        vstruct_catalog = json.loads(
            (ROOT / "tests" / "primops" / "fixtures" / "vecstruct"
             / "concrete-shapes.json").read_text(encoding="utf-8")
        )
        vstruct_rows = len(vstruct_catalog["operations"])
        self.assertEqual(vstruct_rows, 150)
        voffaddr_catalog = json.loads(
            (ROOT / "tests" / "primops" / "fixtures" / "vecoffaddr"
             / "concrete-shapes.json").read_text(encoding="utf-8")
        )
        voffaddr_rows = len(voffaddr_catalog["operations"])
        self.assertEqual(voffaddr_rows, 180)
        self.assertEqual(
            pin["expected_primop_rows"], independent + vba_rows + vint_rows + varith_rows + vfma_rows + vstruct_rows + voffaddr_rows)
        self.assertEqual(gen.access_ops_expansion_count(), 90)
        self.assertEqual(len(gen.bytearray_access_ops()), 90)
        self.assertEqual(len(gen.addr_access_ops()), 90)

        rows = [json.loads(line) for line in TABLE.read_text(encoding="utf-8").splitlines()]
        self.assertEqual(len(rows), independent + vba_rows + vint_rows + varith_rows + vfma_rows + vstruct_rows + voffaddr_rows)
        by_name = {r["name"]: r for r in rows}
        sizeof = by_name["getSizeofMutableByteArray#"]
        self.assertEqual(
            sizeof["result_reps"],
            ["State# s", "Int#"],
            msg="directive text must not leak into getSizeofMutableByteArray#",
        )
        self.assertNotIn("bytearray_access_ops", sizeof["type_sig"])
        le = by_name["leAddr#"]
        self.assertEqual(le["result_reps"], ["Int#"])
        self.assertNotIn("addr_access_ops", le["type_sig"])
        # Spot-check expanded AccessOps names.
        self.assertIn("indexCharArray#", by_name)
        self.assertIn("readWord8ArrayAsInt#", by_name)
        self.assertIn("writeDoubleOffAddr#", by_name)
        self.assertEqual(by_name["indexCharArray#"]["effect_class"], "CanFail")
        self.assertEqual(by_name["readCharArray#"]["can_fail_warning"], "YesWarnCanFail")
        self.assertTrue(
            any(r["name"].startswith("indexWord8ArrayAs") for r in rows),
            "unaligned bytearray AccessOps missing",
        )
        # Spot-check MEM180-ByteArray concrete expansion.
        vint_prefixes = ("VecQuotOp_", "VecRemOp_")
        varith_prefixes = ("VecAddOp_", "VecSubOp_", "VecMulOp_", "VecDivOp_", "VecNegOp_")
        vfma_prefixes = ("VecFMAdd_", "VecFMSub_", "VecFNMAdd_", "VecFNMSub_", "VecMinOp_", "VecMaxOp_")
        vstruct_prefixes = ("VecBroadcastOp_", "VecPackOp_", "VecUnpackOp_", "VecInsertOp_", "VecShuffleOp_")
        voffaddr_prefixes = ("VecIndexOffAddrOp_", "VecReadOffAddrOp_", "VecWriteOffAddrOp_",
                             "VecIndexScalarOffAddrOp_", "VecReadScalarOffAddrOp_", "VecWriteScalarOffAddrOp_")
        vba = [r for r in rows if r["internal_name"].startswith("Vec")
               and r["vector"] == "[]"
               and not r["internal_name"].startswith(vint_prefixes)
               and not r["internal_name"].startswith(varith_prefixes)
               and not r["internal_name"].startswith(vfma_prefixes)
               and not r["internal_name"].startswith(vstruct_prefixes)
               and not r["internal_name"].startswith(voffaddr_prefixes)]
        self.assertEqual(len(vba), 180)
        # Spot-check INTDIV48 concrete expansion.
        vint = [r for r in rows if r["internal_name"].startswith(vint_prefixes)
                and r["vector"] == "[]"]
        self.assertEqual(len(vint), 48)
        idx = by_name["indexInt8X16Array#"]
        self.assertEqual(idx["operand_reps"], ["ByteArray#", "Int#"])
        self.assertEqual(idx["result_reps"], ["Int8X16#"])
        self.assertEqual(idx["effect_class"], "CanFail")
        self.assertTrue(idx["can_fail"])
        wr = by_name["writeFloatX4Array#"]
        self.assertEqual(
            wr["operand_reps"],
            ["MutableByteArray# s", "Int#", "FloatX4#", "State# s"])
        self.assertEqual(wr["result_reps"], ["State# s"])
        tmpl = next(r for r in rows if r["internal_name"] == "VecReadByteArrayOp")
        self.assertNotEqual(tmpl["vector"], "[]")
        self.assertFalse(tmpl["implemented"])
        quot = by_name["quotInt8X16#"]
        self.assertEqual(quot["operand_reps"], ["Int8X16#", "Int8X16#"])
        self.assertEqual(quot["result_reps"], ["Int8X16#"])
        self.assertEqual(quot["effect_class"], "CanFail")
        # Spot-check STRUCT150/OffAddr180 concrete expansion.
        vstruct = [r for r in rows if r["internal_name"].startswith(vstruct_prefixes)
                   and r["vector"] == "[]"]
        self.assertEqual(len(vstruct), 150)
        voffaddr = [r for r in rows if r["internal_name"].startswith(voffaddr_prefixes)
                    and r["vector"] == "[]"]
        self.assertEqual(len(voffaddr), 180)
        pack = by_name["packInt8X16#"]
        self.assertEqual(pack["operand_reps"], ["Int8#"] * 16)
        self.assertEqual(pack["result_reps"], ["Int8X16#"])
        self.assertEqual(pack["effect_class"], "NoEffect")
        unpack = by_name["unpackFloatX4#"]
        self.assertEqual(unpack["operand_reps"], ["FloatX4#"])
        self.assertEqual(unpack["result_reps"], ["Float#"] * 4)
        ins = by_name["insertWord32X4#"]
        self.assertEqual(ins["operand_reps"], ["Word32X4#", "Word32#", "Int#"])
        self.assertTrue(ins["can_fail"])
        read = by_name["readInt8X16OffAddr#"]
        self.assertEqual(read["operand_reps"], ["Addr#", "Int#", "State# s"])
        self.assertEqual(read["result_reps"], ["State# s", "Int8X16#"])
        self.assertEqual(read["effect_class"], "ReadWriteEffect")
        write = by_name["writeDoubleOffAddrAsDoubleX2#"]
        self.assertEqual(
            write["operand_reps"], ["Addr#", "Int#", "DoubleX2#", "State# s"])
        self.assertEqual(write["result_reps"], ["State# s"])
        self.assertTrue(quot["can_fail"])
        rem = by_name["remWord64X2#"]
        self.assertEqual(rem["operand_reps"], ["Word64X2#", "Word64X2#"])
        self.assertEqual(rem["result_reps"], ["Word64X2#"])
        qtmpl = next(r for r in rows if r["internal_name"] == "VecQuotOp")
        self.assertNotEqual(qtmpl["vector"], "[]")
        self.assertFalse(qtmpl["implemented"])
        # Spot-check ARITH114 concrete expansion.
        varith = [r for r in rows if r["internal_name"].startswith(varith_prefixes)
                and r["vector"] == "[]"]
        self.assertEqual(len(varith), 114)
        plus = by_name["plusInt8X16#"]
        self.assertEqual(plus["operand_reps"], ["Int8X16#", "Int8X16#"])
        self.assertEqual(plus["result_reps"], ["Int8X16#"])
        neg = by_name["negateFloatX4#"]
        self.assertEqual(neg["operand_reps"], ["FloatX4#"])
        self.assertEqual(neg["result_reps"], ["FloatX4#"])
        div = by_name["divideDoubleX8#"]
        self.assertEqual(div["operand_reps"], ["DoubleX8#", "DoubleX8#"])
        self.assertEqual(div["result_reps"], ["DoubleX8#"])
        self.assertEqual(div["effect_class"], "CanFail")
        self.assertTrue(div["can_fail"])
        atmpl = next(r for r in rows if r["internal_name"] == "VecAddOp")
        self.assertNotEqual(atmpl["vector"], "[]")
        self.assertFalse(atmpl["implemented"])
        # Spot-check FMAMINMAX84 concrete expansion.
        vfma = [r for r in rows if r["internal_name"].startswith(vfma_prefixes)
                and r["vector"] == "[]"]
        self.assertEqual(len(vfma), 84)
        fma = by_name["fmaddFloatX4#"]
        self.assertEqual(fma["operand_reps"], ["FloatX4#", "FloatX4#", "FloatX4#"])
        self.assertEqual(fma["result_reps"], ["FloatX4#"])
        mm = by_name["minInt32X4#"]
        self.assertEqual(mm["operand_reps"], ["Int32X4#", "Int32X4#"])
        self.assertEqual(mm["result_reps"], ["Int32X4#"])
        fmtmpl = next(r for r in rows if r["internal_name"] == "VecFMAdd")
        self.assertNotEqual(fmtmpl["vector"], "[]")
        self.assertFalse(fmtmpl["implemented"])

    def test_vba_catalog_mutants_fail_closed(self) -> None:
        """Catalog validation branch discriminators: bad name/formula/
        geometry each die instead of generating rows."""
        catalog_path = (
            ROOT / "tests" / "primops" / "fixtures" / "vec-bytearray"
            / "concrete-shapes.json"
        )
        good = json.loads(catalog_path.read_text(encoding="utf-8"))

        def mutate(fn):
            doc = copy.deepcopy(good)
            fn(doc)
            with tempfile.NamedTemporaryFile(
                    mode="w", suffix=".json", delete=False) as handle:
                json.dump(doc, handle)
                path = Path(handle.name)
            self.addCleanup(os.unlink, path)
            return path

        dup = mutate(lambda d: d["operations"].append(
            dict(d["operations"][0])))
        with self.assertRaises(SystemExit):
            gen.load_vba_catalog(dup)
        rep = mutate(lambda d: d["operations"][0].update(
            {"rep": "vec:16:int16"}))
        with self.assertRaises(SystemExit):
            gen.load_vba_catalog(rep)
        shape = mutate(lambda d: d["operations"][0].update(
            {"element": "Int8", "lanes": 3,
             "rep": "vec:3:int8"}))
        with self.assertRaises(SystemExit):
            gen.load_vba_catalog(shape)

    def test_unknown_toplevel_token_fails_closed(self) -> None:
        """P5-1: future bare directives must not be swallowed."""
        text = 'section "X"\nfuture_cpp_directive\nprimop Fake "fake#" GenPrimOp Int# -> Int#\n'
        with self.assertRaises(SystemExit) as ctx:
            gen.parse_primops(text, target_defined=set(), implemented=set())
        self.assertNotEqual(ctx.exception.code, 0)

    def test_can_fail_warning_column_retained(self) -> None:
        """P5-5: can_fail_warning is a table column, not discarded."""
        rows = [json.loads(line) for line in TABLE.read_text(encoding="utf-8").splitlines()]
        self.assertTrue(all("can_fail_warning" in r for r in rows))
        warned = [r for r in rows if r["can_fail_warning"] == "YesWarnCanFail"]
        self.assertGreaterEqual(len(warned), 71)
        read_array = next(r for r in rows if r["name"] == "readArray#" and "VECTOR" not in r["type_sig"])
        self.assertEqual(read_array["can_fail_warning"], "YesWarnCanFail")
        self.assertEqual(read_array["effect_class"], "ReadWriteEffect")
        self.assertFalse(read_array["can_fail"])

    def test_module_gate(self) -> None:
        # TMPDIR outside the tree under test (project rule).
        with tempfile.TemporaryDirectory(prefix="primops-test-", dir="/tmp") as td:
            env = os.environ.copy()
            env["TMPDIR"] = td
            proc = subprocess.run(
                [sys.executable, str(CHECK)],
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
            )
            if proc.returncode != 0:
                self.fail(proc.stdout + proc.stderr)
            self.assertIn("PASS", proc.stdout)

    def test_tmpdir_sibling_prefix_is_not_inside_tree(self) -> None:
        """GATE attempt 3: ``jvm-ghc-gates/...`` must not match ``jvm-ghc``.

        Positive boundary: a sibling-shaped TMPDIR passes (no host-parent
        writes; the guard resolves non-strict before any temp creation and
        tempfile falls back to usable /tmp).
        """
        sibling = ROOT.parent / f"{ROOT.name}-gates-primops-boundary-test"
        ghost = sibling / "primops-sib-nonexistent"
        env = os.environ.copy()
        env["TMPDIR"] = str(ghost)
        proc = subprocess.run(
            [sys.executable, str(CHECK)],
            cwd=ROOT,
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(
            proc.returncode,
            0,
            "sibling TMPDIR under *-gates must not trip the tree fence:\n"
            + proc.stdout
            + proc.stderr,
        )
        self.assertIn("PASS", proc.stdout)
        self.assertNotIn("inside the worktree", proc.stderr)

    def test_fail_closed_without_pin(self) -> None:
        """P5-3: resolving with no matching source must fail (not succeed)."""
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        with tempfile.TemporaryDirectory(prefix="primops-nopin-", dir="/tmp") as td:
            td_path = Path(td)
            bad = td_path / "bad.txt.pp"
            bad.write_text("-- not the pin\n", encoding="utf-8")
            original = gen.candidate_sources

            def only_bad(_p):
                return [bad]

            gen.candidate_sources = only_bad  # type: ignore[assignment]
            try:
                with self.assertRaises(SystemExit) as ctx:
                    gen.resolve_source(pin, require=True)
                self.assertNotEqual(ctx.exception.code, 0)
            finally:
                gen.candidate_sources = original  # type: ignore[assignment]

    def test_wrong_hash_rejected_when_only_source(self) -> None:
        import hashlib

        with tempfile.TemporaryDirectory(prefix="primops-badhash-", dir="/tmp") as td:
            td_path = Path(td)
            pin = json.loads(PIN.read_text(encoding="utf-8"))
            bad = td_path / "primops.txt.pp"
            bad.write_text("primop Fake \"fake#\" GenPrimOp Int# -> Int#\n", encoding="utf-8")
            digest = hashlib.sha256(bad.read_bytes()).hexdigest()
            self.assertNotEqual(digest, pin["sha256"])
            original = gen.candidate_sources

            def only_env(_p):
                return [bad]

            gen.candidate_sources = only_env  # type: ignore[assignment]
            try:
                with self.assertRaises(SystemExit):
                    gen.resolve_source(pin, require=True)
            finally:
                gen.candidate_sources = original  # type: ignore[assignment]

    def test_vector_bytearray_rows_not_marked_implemented(self) -> None:
        """AR-6 / AS-5: name collision must not flag Vec*ByteArrayOp rows.

        D9 (SG4-5): routed through the LIVE overlay (the tree's implemented
        set), not a handmade three-name set.
        """
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        source = gen.resolve_source(pin, require=True)
        assert source is not None
        text = source.read_text(encoding="utf-8")
        rows = gen.parse_primops(
            text, target_defined=set(), implemented=gen.load_implemented()
        )
        by_internal = {r.internal_name: r for r in rows}
        for internal in (
            "IndexArrayOp",
            "ReadArrayOp",
            "WriteArrayOp",
        ):
            self.assertTrue(by_internal[internal].implemented, internal)
            self.assertFalse(gen.is_vector_row(by_internal[internal].vector), internal)
        for internal in (
            "VecIndexByteArrayOp",
            "VecReadByteArrayOp",
            "VecWriteByteArrayOp",
        ):
            self.assertFalse(
                by_internal[internal].implemented,
                f"{internal} must stay unimplemented under Array name collision",
            )
            self.assertTrue(gen.is_vector_row(by_internal[internal].vector), internal)
        vector_impl = [r for r in rows if r.implemented and gen.is_vector_row(r.vector)]
        self.assertEqual(vector_impl, [])

    def test_vector_trap_bites_when_guard_removed(self) -> None:
        """D9/SG4-5 discrimination: with the vector guard disabled, the trap
        above goes red (single-hunk monkeypatch, restored after)."""
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        source = gen.resolve_source(pin, require=True)
        assert source is not None
        text = source.read_text(encoding="utf-8")
        original = gen.is_vector_row
        gen.is_vector_row = lambda vector: False  # type: ignore[assignment]
        try:
            rows = gen.parse_primops(
                text, target_defined=set(), implemented=gen.load_implemented()
            )
            by_internal = {r.internal_name: r for r in rows}
            self.assertTrue(
                by_internal["VecIndexByteArrayOp"].implemented,
                "mutant must flip the Vec flag",
            )
            with self.assertRaises(AssertionError):
                self.assertFalse(
                    by_internal["VecIndexByteArrayOp"].implemented,
                    "trap must bite when the guard is removed",
                )
        finally:
            gen.is_vector_row = original  # type: ignore[assignment]

    def test_implemented_count_matches_names_file(self) -> None:
        names = [
            ln.strip()
            for ln in (ROOT / "primops" / "implemented-names.txt")
            .read_text(encoding="utf-8")
            .splitlines()
            if ln.strip()
        ]
        # D1 (SG4-4): the expectation is derived from the baseline plus
        # family claims, never a per-WP literal.
        expected = gen.IMPLEMENTED_COUNT
        self.assertEqual(len(names), expected)
        self.assertEqual(len(set(names)), expected)


if __name__ == "__main__":
    unittest.main()
