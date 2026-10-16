#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""SPEC-GEN baseline guard (D1/D12, SPEED section 5): additive rows are green.

Compares the LIVE Spec inventory (probed from ``jvm/compiler/src``) against
the ratified baseline ``primops/baseline/spec-inventory.txt``:

- (i) every baseline row must be present in live with an identical shape
  (removed or reshaped rows FAIL);
- (ii) live rows absent from the baseline must equal the family-file claims
  absent from the baseline (added rows are OK iff a family JSON claims them);
- (iii) live count == |baseline| + |family-claimed new| (the count comes
  from the Java probe, the new names from the family JSON: each side is
  independent, so the arm bites in isolation).

Baseline format is exactly the ``Primops.inventoryDigest()`` preimage:
sorted ``name|arity|results|argReps|resultReps`` lines (comma-joined rep
lanes), ``\\n``-terminated, UTF-8, no header. At the ratified base its
sha256 equals ``SPEC_INVENTORY_DIGEST``; the guard never asserts that
equality (added rows legitimately move the live digest — that is D1).

Failing-first: single-hunk mutants remove-a-row (red), reshape-a-row (red)
and add-a-row (green, claimed through scratch family files). A fourth test
proves arm (ii) bites (unclaimed add goes red) and a fifth proves the live
arm reads live code (a single-hunk scratch-tree Spec change goes red).

Scope note (M3c precedent): a family-claimed add whose live shape disagrees
with the table stays green here; per-row shape agreement for added rows is
the A1 gate's job (``test_shapes_match_live_all_rows`` over all rows), not
the guard's. The guard owns baseline rows only.

S2b note: the probe compiles with ``SRC_ROOT + RTS_ROOT`` on the
``--source-path`` (S2b moves emitters behind RTS references), so the
positive arm is S2b-proof. The live-source discrimination hunk below uses
post-S2b ``binarySpec(...)`` text (SG4-1; this branch merges S2b); it
fail-closes via ``assertIn``.
"""
from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TABLE = ROOT / "primops" / "generated" / "table.jsonl"
FAMILIES = ROOT / "primops" / "families"
BASELINE = ROOT / "primops" / "baseline" / "spec-inventory.txt"
SRC_ROOT = ROOT / "jvm" / "compiler" / "src"
RTS_ROOT = ROOT / "jvm" / "rts" / "src"

sys.path.insert(0, str(ROOT / "scripts"))
import spec_gen  # noqa: E402

PROBE = r"""
import ghcjvm.compiler.Primops;
import java.util.List;

public class SpecBaselineProbe {
  static String join(List<ghcjvm.compiler.Jstg.Rep> reps) {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < reps.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(reps.get(i).name());
    }
    return sb.toString();
  }

  public static void main(String[] args) {
    System.out.println("DIGEST " + Primops.inventoryDigest());
    List<String> names = Primops.names();
    System.out.println("COUNT " + names.size());
    for (String n : names) {
      var s = Primops.spec(n);
      System.out.println("ROW " + n + "\t" + s.arity() + "\t" + s.results() + "\t"
          + join(s.argReps()) + "\t" + join(s.resultReps()));
    }
  }
}
"""

_PROBE_CACHE: dict[str, dict] = {}


def javac() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "javac")
    return "javac"


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "java")
    return "java"


def run_live_probe(src_root: Path) -> dict:
    """Compile SpecBaselineProbe against src_root and parse its output."""
    key = str(src_root)
    if key in _PROBE_CACHE:
        return _PROBE_CACHE[key]
    with tempfile.TemporaryDirectory(prefix="specbase-probe-") as td:
        root = Path(td)
        (root / "SpecBaselineProbe.java").write_text(PROBE, encoding="utf-8")
        out = root / "out"
        out.mkdir()
        compiled = subprocess.run(
            [javac(), "--release", "25", "-d", str(out),
             "--source-path", str(src_root) + os.pathsep + str(RTS_ROOT),
             str(root / "SpecBaselineProbe.java")],
            capture_output=True, text=True, timeout=300,
        )
        if compiled.returncode != 0:
            raise AssertionError("probe javac failed:\n" + compiled.stdout + compiled.stderr)
        proc = subprocess.run(
            [java(), "-cp", str(out), "SpecBaselineProbe"],
            capture_output=True, text=True, timeout=120,
        )
        if proc.returncode != 0:
            raise AssertionError("probe run failed:\n" + proc.stdout + proc.stderr)
        parsed = parse_probe(proc.stdout)
    _PROBE_CACHE[key] = parsed
    return parsed


def parse_probe(text: str) -> dict:
    digest = None
    count = None
    rows: dict[str, dict] = {}
    for line in text.splitlines():
        if line.startswith("DIGEST "):
            if digest is not None:
                raise AssertionError("probe: duplicate DIGEST")
            digest = line[len("DIGEST "):]
        elif line.startswith("COUNT "):
            if count is not None:
                raise AssertionError("probe: duplicate COUNT")
            count = int(line[len("COUNT "):])
        elif line.startswith("ROW "):
            fields = line[len("ROW "):].split("\t")
            if len(fields) != 5:
                raise AssertionError(f"probe: bad ROW arity: {line!r}")
            name, arity, results, args, res = fields
            if name in rows:
                raise AssertionError(f"probe: duplicate ROW {name}")
            rows[name] = {
                "arity": int(arity), "results": int(results),
                "arg_reps": args.split(",") if args else [],
                "result_reps": res.split(",") if res else [],
            }
            want = rows[name]
            if len(want["arg_reps"]) != want["arity"]:
                raise AssertionError(f"probe: arg rep/arity mismatch: {line!r}")
            if len(want["result_reps"]) != want["results"]:
                raise AssertionError(f"probe: result rep/arity mismatch: {line!r}")
        elif line.strip():
            raise AssertionError(f"probe: unexpected line: {line!r}")
    if digest is None or count is None:
        raise AssertionError("probe: missing DIGEST/COUNT")
    if len(rows) != count:
        raise AssertionError(f"probe: {len(rows)} ROWs != COUNT {count}")
    return {"digest": digest, "count": count, "rows": rows}


def load_baseline(path: Path = BASELINE) -> dict[str, dict]:
    """Parse the baseline file strictly (sorted, exact 5-field rows)."""
    raw = path.read_bytes()
    text = raw.decode("utf-8")
    if not text.endswith("\n") or text.startswith("\n"):
        raise AssertionError("baseline: must be newline-terminated non-empty lines")
    rows: dict[str, dict] = {}
    prev: str | None = None
    for line in text.splitlines():
        fields = line.split("|")
        if len(fields) != 5:
            raise AssertionError(f"baseline: bad row shape: {line!r}")
        name, arity, results, args, res = fields
        if not name or name in rows:
            raise AssertionError(f"baseline: empty/duplicate name: {line!r}")
        if prev is not None and not prev < name:
            raise AssertionError(f"baseline: not strictly sorted at {name!r}")
        prev = name
        rows[name] = {
            "arity": int(arity), "results": int(results),
            "arg_reps": args.split(",") if args else [],
            "result_reps": res.split(",") if res else [],
        }
        want = rows[name]
        if len(want["arg_reps"]) != want["arity"]:
            raise AssertionError(f"baseline: arg rep/arity mismatch: {line!r}")
        if len(want["result_reps"]) != want["results"]:
            raise AssertionError(f"baseline: result rep/arity mismatch: {line!r}")
    if not rows:
        raise AssertionError("baseline: empty inventory")
    return rows


def emit_baseline_lines(live_rows: dict[str, dict]) -> str:
    """Render live rows as digest-preimage bytes (the G-1 generator)."""
    lines = []
    for name in sorted(live_rows):
        row = live_rows[name]
        lines.append(
            f"{name}|{row['arity']}|{row['results']}|"
            f"{','.join(row['arg_reps'])}|{','.join(row['result_reps'])}"
        )
    return "\n".join(lines) + "\n"


def first_unclaimed_scalar() -> tuple[str, str]:
    """One (internal_name, external name) no family file claims.

    The mutant arms below need a genuinely unclaimed row; hardcoding one
    goes stale whenever a work package claims it (Int8QuotRemOp was
    claimed by the Integer S2 slice after the mutants were written).
    Scalar non-vector rows only, deterministic table order.
    """
    table = spec_gen.load_table(TABLE)
    claimed: set[str] = set()
    for fam in spec_gen.load_families(FAMILIES):
        claims = fam["claims"]
        assert isinstance(claims, dict)
        claimed.update(claims)
    for internal in sorted(table):
        row = table[internal]
        vector = row["vector"]
        assert isinstance(vector, str)
        if internal in claimed or internal.startswith("Vec"):
            continue
        import generate_primops as gen  # noqa: E402
        if gen.is_vector_row(vector):
            continue
        return internal, str(row["name"])
    raise AssertionError("no unclaimed scalar table row for the mutant arm")


def first_claimed_scalar() -> tuple[str, str, str]:
    """One (family, internal_name, external name) claimed scalar new row.

    Fully-claimed revision: all 1491 names are source-claimed so
    first_unclaimed_scalar finds nothing. The mutant arms temp-unclaim
    this row in a scratch families copy, then re-add (green) or leave
    absent (red). Deterministic table order, scalar non-vector, NOT in
    the ratified baseline (so the unclaim exercises the additive arm).
    """
    table = spec_gen.load_table(TABLE)
    baseline_names = set(load_baseline())
    claim_to_family: dict[str, str] = {}
    for fam in spec_gen.load_families(FAMILIES):
        claims = fam["claims"]
        assert isinstance(claims, dict)
        for internal in claims:
            claim_to_family[internal] = str(fam["family"])
    import generate_primops as gen  # noqa: E402
    for internal in sorted(table):
        if internal not in claim_to_family:
            continue
        if internal.startswith("Vec"):
            continue
        row = table[internal]
        vector = row["vector"]
        assert isinstance(vector, str)
        if gen.is_vector_row(vector):
            continue
        external = str(row["name"])
        if external in baseline_names:
            continue
        return claim_to_family[internal], internal, external
    raise AssertionError("no claimed scalar non-baseline row for the mutant arm")


def unclaim_in_temp(temp_families: Path, family: str, internal: str) -> dict:
    """Remove one claim from a temp families copy; return the removed claim.

    Private-unclaim path for the fully-claimed mutant arms: the live tree
    stays intact while the temp emission lacks the row.
    """
    path = temp_families / f"{family}.json"
    doc = json.loads(path.read_text(encoding="utf-8"))
    assert internal in doc["claims"], f"{internal} not claimed in {family}.json"
    saved = doc["claims"].pop(internal)
    path.write_text(
        json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8"
    )
    assert isinstance(saved, dict)
    return saved


def check_baseline(
    baseline: dict[str, dict],
    live: dict[str, dict],
    emitted_names: set[str],
) -> None:
    """R6 arms (i)-(iii). Raises AssertionError naming the divergence."""
    removed = sorted(set(baseline) - set(live))
    if removed:
        raise AssertionError(
            f"baseline guard: {len(removed)} baseline row(s) removed from live: "
            f"{removed[:5]}"
        )
    reshaped = sorted(
        n for n in baseline
        if any(baseline[n][k] != live[n][k]
               for k in ("arity", "results", "arg_reps", "result_reps"))
    )
    if reshaped:
        detail = "; ".join(
            f"{n}: baseline={baseline[n]} live={live[n]}" for n in reshaped[:3]
        )
        raise AssertionError(
            f"baseline guard: {len(reshaped)} baseline row(s) reshaped: {detail}"
        )
    added = set(live) - set(baseline)
    family_new = set(emitted_names) - set(baseline)
    unclaimed = sorted(added - family_new)
    if unclaimed:
        raise AssertionError(
            f"baseline guard: {len(unclaimed)} live row(s) not claimed by any "
            f"family file: {unclaimed[:5]}"
        )
    missing = sorted(family_new - added)
    if missing:
        raise AssertionError(
            f"baseline guard: {len(missing)} family-claimed row(s) absent from "
            f"live: {missing[:5]}"
        )
    if len(live) != len(baseline) + len(family_new):
        raise AssertionError(
            f"baseline guard: live count {len(live)} != "
            f"|baseline| {len(baseline)} + |family-claimed new| {len(family_new)}"
        )


class SpecBaselineGuardTests(unittest.TestCase):
    maxDiff = 4096

    @classmethod
    def setUpClass(cls) -> None:
        cls.live_probe = run_live_probe(SRC_ROOT)
        cls.live = cls.live_probe["rows"]
        cls.baseline = load_baseline()
        cls.emitted = spec_gen.check(TABLE, FAMILIES)
        cls.emitted_names = {str(r["name"]) for r in cls.emitted}

    def test_live_matches_baseline(self) -> None:
        """Arms (i)-(iii): live == baseline at the ratified base.

        The 385 is a governor re-pin value: it moves only with the
        baseline file at review tags (D12), never per family WP.
        """
        self.assertEqual(len(self.baseline), 385)
        check_baseline(self.baseline, self.live, self.emitted_names)

    def test_indexchar_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed indexCharOffAddr# row carries
        the independently pinned declaration 2|1|ADDR,INT|WORD. Baseline
        arms above keep every old row exact; this pins only the new name."""
        self.assertIn("indexCharOffAddr#", self.live)
        self.assertEqual(
            self.live["indexCharOffAddr#"],
            {"arity": 2, "results": 1, "arg_reps": ["ADDR", "INT"],
             "result_reps": ["WORD"]},
        )

    def test_mutablecontents_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed mutableByteArrayContents# row
        carries the independently pinned declaration 1|1|UNLIFTED|ADDR.
        Baseline arms above keep every old row exact; this pins only the
        new name."""
        self.assertIn("mutableByteArrayContents#", self.live)
        self.assertEqual(
            self.live["mutableByteArrayContents#"],
            {"arity": 1, "results": 1, "arg_reps": ["UNLIFTED"],
             "result_reps": ["ADDR"]},
        )

    def test_writewidechar_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed writeWideCharOffAddr# row
        carries the independently pinned declaration
        4|1|ADDR,INT,WORD,VOID|VOID. Baseline arms above keep every old
        row exact; this pins only the new name."""
        self.assertIn("writeWideCharOffAddr#", self.live)
        self.assertEqual(
            self.live["writeWideCharOffAddr#"],
            {"arity": 4, "results": 1,
             "arg_reps": ["ADDR", "INT", "WORD", "VOID"],
             "result_reps": ["VOID"]},
        )

    def test_bytecontents_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed byteArrayContents# row
        carries the independently pinned declaration 1|1|UNLIFTED|ADDR.
        Baseline arms above keep every old row exact; this pins only the
        new name."""
        self.assertIn("byteArrayContents#", self.live)
        self.assertEqual(
            self.live["byteArrayContents#"],
            {"arity": 1, "results": 1, "arg_reps": ["UNLIFTED"],
             "result_reps": ["ADDR"]},
        )

    def test_killthread_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed killThread# row carries the
        independently pinned declaration 3|1|UNLIFTED,LIFTED,VOID|VOID
        (blocking codegen-owned handler)."""
        self.assertIn("killThread#", self.live)
        self.assertEqual(
            self.live["killThread#"],
            {"arity": 3, "results": 1,
             "arg_reps": ["UNLIFTED", "LIFTED", "VOID"],
             "result_reps": ["VOID"]},
        )

    def test_labelthread_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed labelThread# row carries the
        independently pinned declaration 3|1|UNLIFTED,UNLIFTED,VOID|VOID
        (plain L1 alias store)."""
        self.assertIn("labelThread#", self.live)
        self.assertEqual(
            self.live["labelThread#"],
            {"arity": 3, "results": 1,
             "arg_reps": ["UNLIFTED", "UNLIFTED", "VOID"],
             "result_reps": ["VOID"]},
        )

    def test_threadlabel_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed threadLabel# row carries the
        independently pinned declaration 2|3|UNLIFTED,VOID|VOID,INT,
        UNLIFTED (single-snapshot tag + carrier)."""
        self.assertIn("threadLabel#", self.live)
        self.assertEqual(
            self.live["threadLabel#"],
            {"arity": 2, "results": 3,
             "arg_reps": ["UNLIFTED", "VOID"],
             "result_reps": ["VOID", "INT", "UNLIFTED"]},
        )

    def test_iscurrentthreadbound_declaration_pinned(self) -> None:
        """Additive scope: the family-claimed isCurrentThreadBound# row
        carries the independently pinned declaration 1|2|VOID|VOID,INT
        (osBound read only)."""
        self.assertIn("isCurrentThreadBound#", self.live)
        self.assertEqual(
            self.live["isCurrentThreadBound#"],
            {"arity": 1, "results": 2,
             "arg_reps": ["VOID"],
             "result_reps": ["VOID", "INT"]},
        )

    def test_vecbytearray_index_declaration_pinned(self) -> None:
        """Additive scope: indexInt8X16Array# carries 2|1|UNLIFTED,INT|
        vec:16:int8. Pins one ordinary index lane of the MEM180 set."""
        self.assertIn("indexInt8X16Array#", self.live)
        self.assertEqual(
            self.live["indexInt8X16Array#"],
            {"arity": 2, "results": 1, "arg_reps": ["UNLIFTED", "INT"],
             "result_reps": ["vec:16:int8"]},
        )

    def test_vecbytearray_read_declaration_pinned(self) -> None:
        """Additive scope: readFloatX8Array# carries 3|2|UNLIFTED,INT,VOID|
        VOID,vec:8:float. Pins one ordinary read lane of the MEM180 set."""
        self.assertIn("readFloatX8Array#", self.live)
        self.assertEqual(
            self.live["readFloatX8Array#"],
            {"arity": 3, "results": 2,
             "arg_reps": ["UNLIFTED", "INT", "VOID"],
             "result_reps": ["VOID", "vec:8:float"]},
        )

    def test_vecbytearray_write_declaration_pinned(self) -> None:
        """Additive scope: writeWord64X2Array# carries 4|1|UNLIFTED,INT,
        vec:2:word64,VOID|VOID. Pins one ordinary write lane."""
        self.assertIn("writeWord64X2Array#", self.live)
        self.assertEqual(
            self.live["writeWord64X2Array#"],
            {"arity": 4, "results": 1,
             "arg_reps": ["UNLIFTED", "INT", "vec:2:word64", "VOID"],
             "result_reps": ["VOID"]},
        )

    def test_vecbytearray_as_declaration_pinned(self) -> None:
        """Additive scope: indexInt8ArrayAsInt8X16# carries the same shape
        as its ordinary twin; only the index scale differs (emitter-side).
        Pins one Scalar (As) lane of the MEM180 set."""
        self.assertIn("indexInt8ArrayAsInt8X16#", self.live)
        self.assertEqual(
            self.live["indexInt8ArrayAsInt8X16#"],
            {"arity": 2, "results": 1, "arg_reps": ["UNLIFTED", "INT"],
             "result_reps": ["vec:16:int8"]},
        )

    def test_vecintegral_quot_declaration_pinned(self) -> None:
        """Additive scope: quotInt8X16# carries 2|1|vec:16:int8,
        vec:16:int8|vec:16:int8. Pins one quot lane of INTDIV48."""
        self.assertIn("quotInt8X16#", self.live)
        self.assertEqual(
            self.live["quotInt8X16#"],
            {"arity": 2, "results": 1,
             "arg_reps": ["vec:16:int8", "vec:16:int8"],
             "result_reps": ["vec:16:int8"]},
        )

    def test_vecintegral_rem_declaration_pinned(self) -> None:
        """Additive scope: remWord64X2# carries 2|1|vec:2:word64,
        vec:2:word64|vec:2:word64. Pins one rem lane of INTDIV48."""
        self.assertIn("remWord64X2#", self.live)
        self.assertEqual(
            self.live["remWord64X2#"],
            {"arity": 2, "results": 1,
             "arg_reps": ["vec:2:word64", "vec:2:word64"],
             "result_reps": ["vec:2:word64"]},
        )

    def test_vecarith_plus_declaration_pinned(self) -> None:
        """Additive scope: plusInt8X16# carries 2|1|vec:16:int8."""
        self.assertIn("plusInt8X16#", self.live)
        self.assertEqual(
            self.live["plusInt8X16#"],
            {"arity": 2, "results": 1,
             "arg_reps": ["vec:16:int8", "vec:16:int8"],
             "result_reps": ["vec:16:int8"]},
        )

    def test_vecarith_negate_declaration_pinned(self) -> None:
        """Additive scope: negateFloatX4# carries 1|1|vec:4:float."""
        self.assertIn("negateFloatX4#", self.live)
        self.assertEqual(
            self.live["negateFloatX4#"],
            {"arity": 1, "results": 1,
             "arg_reps": ["vec:4:float"],
             "result_reps": ["vec:4:float"]},
        )

    def test_vecfmaminmax_fmadd_declaration_pinned(self) -> None:
        """Additive scope: fmaddFloatX4# carries 3|1|vec:4:float x3."""
        self.assertIn("fmaddFloatX4#", self.live)
        self.assertEqual(
            self.live["fmaddFloatX4#"],
            {"arity": 3, "results": 1,
             "arg_reps": ["vec:4:float", "vec:4:float", "vec:4:float"],
             "result_reps": ["vec:4:float"]},
        )

    def test_vecfmaminmax_min_declaration_pinned(self) -> None:
        """Additive scope: minInt32X4# carries 2|1|vec:4:int32."""
        self.assertIn("minInt32X4#", self.live)
        self.assertEqual(
            self.live["minInt32X4#"],
            {"arity": 2, "results": 1,
             "arg_reps": ["vec:4:int32", "vec:4:int32"],
             "result_reps": ["vec:4:int32"]},
        )

    def test_mutant_remove_a_row_red(self) -> None:
        """Single-hunk mutant: one live row deleted goes red naming the row."""
        live = dict(self.live)
        del live["+#"]
        with self.assertRaisesRegex(AssertionError, r"removed.*\+#"):
            check_baseline(self.baseline, live, self.emitted_names)

    def test_mutant_reshape_a_row_red(self) -> None:
        """Single-hunk mutant: one live row reshaped goes red naming it."""
        live = {n: dict(r) for n, r in self.live.items()}
        live["+#"] = dict(live["+#"], arg_reps=["WORD", "INT"])
        with self.assertRaisesRegex(AssertionError, r"reshaped.*\+#"):
            check_baseline(self.baseline, live, self.emitted_names)

    def test_mutant_add_a_row_green(self) -> None:
        """Single-hunk mutant: one family-claimed row added stays green.

        Fully-claimed revision: temp-unclaim one scalar new row, then
        re-add it as the mutant; assert against the temp before/after
        emissions (the live tree stays intact throughout).
        """
        family, internal, external = first_claimed_scalar()
        td = tempfile.mkdtemp(prefix="specbase-fam-")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "families"
        shutil.copytree(FAMILIES, dest)
        unclaim_in_temp(dest, family, internal)
        rows_before = spec_gen.check(TABLE, dest)
        names_before = {str(r["name"]) for r in rows_before}
        self.assertNotIn(external, names_before)
        target = dest / "sized.json"
        doc = json.loads(target.read_text(encoding="utf-8"))
        self.assertNotIn(internal, doc["claims"])
        doc["claims"][internal] = {
            "codegen_owned": False, "control_effect": False, "parks": False,
        }
        target.write_text(
            json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8"
        )
        rows = spec_gen.check(TABLE, dest)
        names = {str(r["name"]) for r in rows}
        self.assertIn(external, names)
        self.assertNotIn(external, names_before)
        added_shape = next(r for r in rows if r["name"] == external)
        live = dict(self.live)
        live[external] = {
            "arity": added_shape["arity"], "results": added_shape["results"],
            "arg_reps": added_shape["arg_reps"],
            "result_reps": added_shape["result_reps"],
        }
        check_baseline(self.baseline, live, names)

    def test_unclaimed_add_red(self) -> None:
        """Arm (ii) bites: a live row with no family claim goes red.

        Fully-claimed revision: temp-unclaim one scalar new row; the
        live tree stays intact while the temp emission lacks the row,
        so check_baseline goes red naming it.
        """
        family, internal, external = first_claimed_scalar()
        td = tempfile.mkdtemp(prefix="specbase-fam-")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "families"
        shutil.copytree(FAMILIES, dest)
        unclaim_in_temp(dest, family, internal)
        rows_temp = spec_gen.check(TABLE, dest)
        names_temp = {str(r["name"]) for r in rows_temp}
        self.assertNotIn(external, names_temp)
        with self.assertRaisesRegex(AssertionError, r"not claimed.*" + re.escape(external)):
            check_baseline(self.baseline, self.live, names_temp)

    def test_live_probe_sees_source_change(self) -> None:
        """The live arm reads live code: a single-hunk Spec change in a
        scratch tree copy goes red. Post-S2b hunk (SG4-1 retarget onto the
        merged S2b text; S2b's own A1 discrimination retarget is the precedent)."""
        td = tempfile.mkdtemp(prefix="specbase-src-")
        self.addCleanup(shutil.rmtree, td, True)
        scratch = Path(td) / "src"
        shutil.copytree(SRC_ROOT, scratch)
        primops = scratch / "ghcjvm" / "compiler" / "Primops.java"
        text = primops.read_text(encoding="utf-8")
        hunk = 'binarySpec(intEmitters, "+#", Rep.INT);'
        self.assertIn(hunk, text)
        mutated = text.replace(hunk, 'binarySpec(intEmitters, "+#", Rep.WORD);', 1)
        self.assertNotEqual(mutated, text)
        primops.write_text(mutated, encoding="utf-8")
        live = run_live_probe(scratch)["rows"]
        with self.assertRaisesRegex(AssertionError, r"reshaped.*\+#"):
            check_baseline(self.baseline, live, self.emitted_names)


if __name__ == "__main__":
    unittest.main()
