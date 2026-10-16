#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""SPEC-GEN slice A1 gate: generator emission equals the live inventory.

Proves, against the LIVE tree, that ``scripts/spec_gen.py`` emission over
``primops/families/*.json`` reproduces the hand-written Spec block:

- emitted digest == live ``Primops.inventoryDigest()`` (equality only;
  the digest pin moved to the D1 baseline guard + freeze pin, SG4-4);
- emitted/live count == the D1 derived count (|baseline| + family-claimed
  new, single definition in ``generate_primops``); emitted names
  byte-identical to ``primops/implemented-names.txt``;
- per-row arity/results/reps plus ``argRepPoly``/``resultRepPoly``/
  ``isControlEffect`` equal for all rows (SG-9-style probe);
- one single-hunk schema mutant per SG-16 rule, each proven red;
- every positive check is shown to catch a seeded divergence
  (discrimination evidence; nothing reads the new files yet, so there is
  no failing-first behaviour to pin).

Live Java state comes from a probe compiled against the live
``jvm/compiler/src`` tree in a temp dir (the AR-6 test precedent).
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TABLE = ROOT / "primops" / "generated" / "table.jsonl"
FAMILIES = ROOT / "primops" / "families"
NAMES = ROOT / "primops" / "implemented-names.txt"
GEN = ROOT / "scripts" / "spec_gen.py"
SRC_ROOT = ROOT / "jvm" / "compiler" / "src"
RTS_ROOT = ROOT / "jvm" / "rts" / "src"

sys.path.insert(0, str(ROOT / "scripts"))
import spec_gen  # noqa: E402
import generate_primops as gen  # noqa: E402

# D1 (SG4-4): no count/digest literals here. The count expectation is the
# derived inventory count (|baseline| + family-claimed new); digest equality
# is emitted-vs-live only. The former pins moved onto the baseline guard +
# freeze pin (D12).

PROBE = r"""
import ghcjvm.compiler.Primops;
import java.util.List;

public class SpecGenProbe {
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
      StringBuilder ap = new StringBuilder();
      for (int i = 0; i < s.arity(); i++) {
        ap.append(Primops.argRepPoly(n, i) ? '1' : '0');
      }
      StringBuilder rp = new StringBuilder();
      for (int i = 0; i < s.results(); i++) {
        rp.append(Primops.resultRepPoly(n, i) ? '1' : '0');
      }
      System.out.println("ROW " + n + "\t" + s.arity() + "\t" + s.results() + "\t"
          + join(s.argReps()) + "\t" + join(s.resultReps()) + "\t" + ap + "\t" + rp + "\t"
          + (Primops.isControlEffect(n) ? '1' : '0'));
    }
  }
}
"""

_PROBE_CACHE: dict[str, dict] = {}
_EMITTED_CACHE: list[dict] | None = None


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
    """Compile SpecGenProbe against src_root and parse its strict output."""
    key = str(src_root)
    if key in _PROBE_CACHE:
        return _PROBE_CACHE[key]
    with tempfile.TemporaryDirectory(prefix="specgen-probe-", dir="/tmp") as td:
        root = Path(td)
        (root / "SpecGenProbe.java").write_text(PROBE, encoding="utf-8")
        out = root / "out"
        out.mkdir()
        compiled = subprocess.run(
            [javac(), "--release", "25", "-d", str(out),
             "--source-path", str(src_root) + os.pathsep + str(RTS_ROOT),
             str(root / "SpecGenProbe.java")],
            capture_output=True, text=True, timeout=300,
        )
        if compiled.returncode != 0:
            raise AssertionError("probe javac failed:\n" + compiled.stdout + compiled.stderr)
        proc = subprocess.run(
            [java(), "-cp", str(out), "SpecGenProbe"],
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
            if len(fields) != 8:
                raise AssertionError(f"probe: bad ROW arity: {line!r}")
            name, arity, results, args, res, ap, rp, eff = fields
            if name in rows:
                raise AssertionError(f"probe: duplicate ROW {name}")
            rows[name] = {
                "arity": int(arity), "results": int(results),
                "arg_reps": args.split(",") if args else [],
                "result_reps": res.split(",") if res else [],
                "arg_poly": [c == "1" for c in ap],
                "res_poly": [c == "1" for c in rp],
                "effect": eff == "1",
            }
            want = rows[name]
            if len(want["arg_reps"]) != want["arity"] or len(want["result_reps"]) != want["results"]:
                raise AssertionError(f"probe: rep/arity mismatch: {line!r}")
            if len(want["arg_poly"]) != want["arity"] or len(want["res_poly"]) != want["results"]:
                raise AssertionError(f"probe: poly/arity mismatch: {line!r}")
            if set(ap) - {"0", "1"} or set(rp) - {"0", "1"} or eff not in ("0", "1"):
                raise AssertionError(f"probe: bad poly/effect bits: {line!r}")
        elif line.strip():
            raise AssertionError(f"probe: unexpected line: {line!r}")
    if digest is None or count is None:
        raise AssertionError("probe: missing DIGEST/COUNT")
    if len(rows) != count:
        raise AssertionError(f"probe: {len(rows)} ROWs != COUNT {count}")
    return {"digest": digest, "count": count, "rows": rows}


def emitted() -> list[dict]:
    global _EMITTED_CACHE
    if _EMITTED_CACHE is None:
        _EMITTED_CACHE = spec_gen.check(TABLE, FAMILIES)
    return _EMITTED_CACHE


# Comparison helpers: raise AssertionError with diff detail. Positive tests
# call them directly; discrimination tests wrap them in assertRaises.
def check_digest(rows: list[dict], live: dict) -> None:
    got = spec_gen.inventory_digest(rows)
    if got != live["digest"]:
        raise AssertionError(f"digest mismatch: emitted {got} live {live['digest']}")


def check_count(rows: list[dict], live: dict) -> None:
    expected = gen.IMPLEMENTED_COUNT
    if len(rows) != expected:
        raise AssertionError(f"emitted {len(rows)} rows != derived {expected}")
    if live["count"] != expected:
        raise AssertionError(f"live {live['count']} rows != derived {expected}")


def check_names(rows: list[dict]) -> None:
    got = spec_gen.emit_names(rows).encode("utf-8")
    want = NAMES.read_bytes()
    if got != want:
        g, w = got.decode().splitlines(), want.decode().splitlines()
        raise AssertionError(
            "emitted names != implemented-names.txt: "
            f"only-emitted={sorted(set(g) - set(w))[:5]} "
            f"only-file={sorted(set(w) - set(g))[:5]}"
        )


def check_shapes(rows: list[dict], live: dict) -> None:
    live_rows = live["rows"]
    if [r["name"] for r in rows] != sorted(live_rows):
        raise AssertionError("emitted name set != live name set")
    bad = []
    for row in rows:
        want = live_rows[row["name"]]
        for key in ("arity", "results", "arg_reps", "result_reps"):
            if row[key] != want[key]:
                bad.append(f"{row['name']}: {key} emitted={row[key]} live={want[key]}")
    if bad:
        raise AssertionError("shape mismatches:\n  " + "\n  ".join(bad[:10]))


def check_poly_effect(rows: list[dict], live: dict) -> None:
    live_rows = live["rows"]
    bad = []
    for row in rows:
        want = live_rows[row["name"]]
        if row["arg_poly"] != want["arg_poly"]:
            bad.append(f"{row['name']}: arg_poly {row['arg_poly']} != {want['arg_poly']}")
        # Pinned control0# res_poly exemption (ONLY this row, ONLY res_poly):
        # the table result is genuinely b_reppoly (primops.txt.pp 3061-3066),
        # so emitted res_poly[1]=True is truth; the live representative Spec
        # is documented INERT (Primops.registerContinuationFamily: no fixed
        # resultReps is honest) with a dedicated variable-result handler
        # (Admission intercepts before the fixed-size gate, S4 bypasses the
        # fixed result comparison), so live res_poly[1]=False is a known
        # representative limitation, not a divergence. Every other row
        # compares exactly.
        if row["name"] != "control0#" and row["res_poly"] != want["res_poly"]:
            bad.append(f"{row['name']}: res_poly {row['res_poly']} != {want['res_poly']}")
        if row["control_effect"] != want["effect"]:
            bad.append(
                f"{row['name']}: control_effect {row['control_effect']} != {want['effect']}"
            )
    if bad:
        raise AssertionError("poly/effect mismatches:\n  " + "\n  ".join(bad[:10]))


def check_parks_implication(rows: list[dict]) -> None:
    bad = [r["name"] for r in rows if r["parks"] and not r["codegen_owned"]]
    if bad:
        raise AssertionError(f"parks without codegen_owned: {bad[:5]}")


class ScratchDirs(unittest.TestCase):
    maxDiff = 4096

    def scratch_families(self) -> Path:
        td = tempfile.mkdtemp(prefix="specgen-fam-", dir="/tmp")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "families"
        shutil.copytree(FAMILIES, dest)
        return dest

    def scratch_table(self) -> Path:
        td = tempfile.mkdtemp(prefix="specgen-tab-", dir="/tmp")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "table.jsonl"
        shutil.copyfile(TABLE, dest)
        return dest

    def scratch_java(self, skip: str | None = None, extra: str | None = None) -> Path:
        td = tempfile.mkdtemp(prefix="specgen-java-", dir="/tmp")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "primops"
        dest.mkdir()
        for fam in spec_gen.load_families(FAMILIES):
            cls = str(fam["java_class"])
            if cls == skip:
                continue
            (dest / f"{cls}.java").write_text(f"// scratch {cls}\n", encoding="utf-8")
        if extra:
            (dest / f"{extra}.java").write_text("// scratch extra\n", encoding="utf-8")
        return dest

    def rewrite(self, path: Path, mutate) -> None:
        doc = json.loads(path.read_text(encoding="utf-8"))
        before = json.dumps(doc, sort_keys=True)
        mutate(doc)
        after = json.dumps(doc, sort_keys=True)
        self.assertNotEqual(after, before, "mutant hunk did not apply")
        path.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")


class SpecGenA1Tests(ScratchDirs):
    @classmethod
    def setUpClass(cls) -> None:
        cls.live = run_live_probe(SRC_ROOT)
        cls.rows = emitted()

    # Live emission proofs.
    def test_emitted_digest_matches_live(self) -> None:
        check_digest(self.rows, self.live)

    def test_count_matches_derived_inventory(self) -> None:
        check_count(self.rows, self.live)

    def test_derived_count_matches_spec_gen_emission(self) -> None:
        """The D1 helper's name set equals spec_gen.check's emission.

        ``generate_primops.family_claimed_names`` mirrors spec_gen's name
        logic without importing it (import cycle); this pins the two
        together so they cannot silently diverge.
        """
        emitted_names = {str(r["name"]) for r in self.rows}
        self.assertEqual(gen.family_claimed_names(), emitted_names)
        self.assertEqual(
            gen.IMPLEMENTED_COUNT,
            len(gen.load_baseline_names())
            + len(emitted_names - gen.load_baseline_names()),
        )

    def test_emitted_names_byte_identical(self) -> None:
        check_names(self.rows)

    def test_shapes_match_live_all_rows(self) -> None:
        check_shapes(self.rows, self.live)

    def test_poly_and_effect_match_live_all_rows(self) -> None:
        check_poly_effect(self.rows, self.live)

    def test_parks_implies_codegen_owned(self) -> None:
        check_parks_implication(self.rows)

    def test_claims_cover_implemented_table_rows(self) -> None:
        """Claimed internal_names == table rows flagged implemented.

        (S4/R4 retires the table ``implemented`` flag for the live overlay;
        until then the flag is the independent partition oracle.)
        """
        table = spec_gen.load_table(TABLE)
        flagged = {k for k, r in table.items() if r.get("implemented") is True}
        claimed = {str(r["internal_name"]) for r in self.rows}
        self.assertEqual(claimed, flagged)
        self.assertEqual(len(claimed), gen.IMPLEMENTED_COUNT)

    def test_family_files_canonical(self) -> None:
        for path in sorted(FAMILIES.glob("*.json")):
            raw = path.read_bytes()
            doc = json.loads(raw.decode("utf-8"))
            canon = (json.dumps(doc, indent=2, sort_keys=True, ensure_ascii=False) + "\n").encode(
                "utf-8"
            )
            self.assertEqual(raw, canon, f"{path.name} not canonical")

    def test_cli_check_passes_live(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(GEN), "check"],
            cwd=ROOT, capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn(spec_gen.inventory_digest(self.rows), proc.stdout)
        self.assertIn(str(gen.IMPLEMENTED_COUNT), proc.stdout)

    def test_cli_block_matches_api(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(GEN), "block"],
            cwd=ROOT, capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertEqual(proc.stdout, spec_gen.emit_spec_block(self.rows))

    def test_java_correspondence_scratch_positive(self) -> None:
        spec_gen.validate_java_classes(
            spec_gen.load_families(FAMILIES), self.scratch_java()
        )

    def test_java_check_passes_with_live_s2_classes(self) -> None:
        """SG16-6 live arm (S2 flip, reviewed): the 12 S2 family classes
        exist, so the live --java-dir check must pass."""
        live_dir = SRC_ROOT / "ghcjvm" / "compiler"
        self.assertTrue((live_dir / "MVarFamily.java").is_file(), "S2 family classes missing?")
        proc = subprocess.run(
            [sys.executable, str(GEN), "check", "--java-dir", str(live_dir)],
            cwd=ROOT, capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    # SG-16 schema mutants: one single-hunk mutant per rule, each red.
    def test_mutant_duplicate_across_files(self) -> None:
        """SG16-1: one claim copied into a second file (single hunk)."""
        fams = self.scratch_families()
        claim = json.loads((fams / "exception.json").read_text())["claims"]["CatchOp"]
        def add(doc):
            doc["claims"]["CatchOp"] = claim
        self.rewrite(fams / "array.json", add)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-1"):
            spec_gen.check(TABLE, fams)

    def test_mutant_duplicate_within_file(self) -> None:
        """SG16-1: one claim key repeated in its own file (single hunk)."""
        fams = self.scratch_families()
        path = fams / "exception.json"
        text = path.read_text(encoding="utf-8")
        hunk = '    "CatchOp": {\n      "codegen_owned": true,\n      "control_effect": true,\n      "parks": true\n    },\n'
        self.assertIn(hunk, text)
        mutated = text.replace(hunk, hunk + hunk, 1)
        self.assertNotEqual(mutated, text)
        path.write_text(mutated, encoding="utf-8")
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"duplicate key"):
            spec_gen.check(TABLE, fams)

    def test_mutant_unknown_name(self) -> None:
        """SG16-2: one unknown internal_name claimed (single hunk)."""
        fams = self.scratch_families()
        def add(doc):
            doc["claims"]["NoSuchOp"] = {
                "codegen_owned": False, "control_effect": False, "parks": False}
        self.rewrite(fams / "int.json", add)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-2"):
            spec_gen.check(TABLE, fams)

    def test_mutant_vector_claim(self) -> None:
        """SG16-3: one vector row claimed outside its owning family."""
        fams = self.scratch_families()
        # Every vector template is now claimed by its owning family, so
        # the mutant moves ownership instead of copying it (a copy
        # trips SG16-1 first): VecBroadcastOp leaves vecstruct.json
        # for array.json, and array's claim must still trip SG16-3.
        internal = "VecBroadcastOp"
        def drop(doc):
            del doc["claims"][internal]
        self.rewrite(fams / "vecstruct.json", drop)
        def add(doc, internal=internal):
            doc["claims"][internal] = {
                "codegen_owned": False, "control_effect": False, "parks": False}
        self.rewrite(fams / "array.json", add)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-3"):
            spec_gen.check(TABLE, fams)

    def test_mutant_unknown_top_key(self) -> None:
        """SG16-4: one unknown top-level key (single hunk)."""
        fams = self.scratch_families()
        self.rewrite(fams / "mvar.json", lambda doc: doc.update(owner="W1.17"))
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-4"):
            spec_gen.check(TABLE, fams)

    def test_mutant_unknown_claim_key(self) -> None:
        """SG16-4: one unknown per-claim key (single hunk)."""
        fams = self.scratch_families()
        def add(doc):
            doc["claims"]["TakeMVarOp"]["rts_class"] = "ghcjvm.rts.MVar"
        self.rewrite(fams / "mvar.json", add)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-4"):
            spec_gen.check(TABLE, fams)

    def test_mutant_nonbool_flag(self) -> None:
        """SG16-5: one flag set to 1 instead of true (single hunk)."""
        fams = self.scratch_families()
        def flip(doc):
            doc["claims"]["TakeMVarOp"]["parks"] = 1
        self.rewrite(fams / "mvar.json", flip)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-5"):
            spec_gen.check(TABLE, fams)

    def test_mutant_bad_schema_version(self) -> None:
        """SG16-5: schema_version bumped (single hunk)."""
        fams = self.scratch_families()
        self.rewrite(fams / "stm.json", lambda doc: doc.update(schema_version=2))
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-5"):
            spec_gen.check(TABLE, fams)

    def test_mutant_family_stem_mismatch(self) -> None:
        """SG16-5: family id disagrees with filename (single hunk)."""
        fams = self.scratch_families()
        self.rewrite(fams / "mvar.json", lambda doc: doc.update(family="mvar2"))
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-5"):
            spec_gen.check(TABLE, fams)

    def test_mutant_missing_claim_key(self) -> None:
        """SG16-5: one required per-claim key dropped (single hunk)."""
        fams = self.scratch_families()
        def drop(doc):
            del doc["claims"]["NewTVarOp"]["parks"]
        self.rewrite(fams / "stm.json", drop)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-5"):
            spec_gen.check(TABLE, fams)

    def test_mutant_missing_java_class(self) -> None:
        """SG16-6: one declared class file absent (single hunk)."""
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-6"):
            spec_gen.validate_java_classes(
                spec_gen.load_families(FAMILIES), self.scratch_java(skip="MVarFamily")
            )

    def test_mutant_extra_java_class(self) -> None:
        """SG16-6: one undeclared *Family.java present (single hunk)."""
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"SG16-6"):
            spec_gen.validate_java_classes(
                spec_gen.load_families(FAMILIES), self.scratch_java(extra="ZetaFamily")
            )

    # Discrimination: each positive check catches a seeded divergence.
    def test_discrimination_dropped_claim_caught(self) -> None:
        fams = self.scratch_families()
        def drop(doc):
            del doc["claims"]["IntAddOp"]
        self.rewrite(fams / "int.json", drop)
        rows = spec_gen.check(TABLE, fams)
        self.assertEqual(len(rows), gen.IMPLEMENTED_COUNT - 1)
        with self.assertRaises(AssertionError):
            check_count(rows, self.live)
        with self.assertRaises(AssertionError):
            check_names(rows)
        with self.assertRaises(AssertionError):
            check_digest(rows, self.live)

    def test_discrimination_flipped_effect_caught(self) -> None:
        fams = self.scratch_families()
        def flip(doc):
            doc["claims"]["RaiseOp"]["control_effect"] = False
        self.rewrite(fams / "exception.json", flip)
        rows = spec_gen.check(TABLE, fams)
        with self.assertRaises(AssertionError):
            check_poly_effect(rows, self.live)

    def test_discrimination_table_rep_change_caught(self) -> None:
        tab = self.scratch_table()
        lines = tab.read_text(encoding="utf-8").splitlines()
        for i, line in enumerate(lines):
            if '"internal_name":"IntAddOp"' in line:
                row = json.loads(line)
                row["operand_reps"] = ["Word#", "Word#"]
                lines[i] = json.dumps(row, sort_keys=True)
                break
        else:
            self.fail("IntAddOp row not found")
        tab.write_text("\n".join(lines) + "\n", encoding="utf-8")
        rows = spec_gen.check(tab, FAMILIES)
        with self.assertRaises(AssertionError):
            check_digest(rows, self.live)
        with self.assertRaises(AssertionError):
            check_shapes(rows, self.live)

    def test_discrimination_parks_without_owned_caught(self) -> None:
        fams = self.scratch_families()
        def bad(doc):
            doc["claims"]["IntAddOp"]["parks"] = True
        self.rewrite(fams / "int.json", bad)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"parks without codegen_owned"):
            spec_gen.check(TABLE, fams)

    def test_discrimination_live_probe_sees_primops_change(self) -> None:
        """The live arm compares against live code: a single-hunk Spec
        change in a scratch tree copy goes red."""
        td = tempfile.mkdtemp(prefix="specgen-src-", dir="/tmp")
        self.addCleanup(shutil.rmtree, td, True)
        # Post-S2b Primops resolves emitters from the family classes, so the
        # scratch tree is a full live copy with one shape hunk flipped.
        scratch = Path(td) / "src"
        shutil.copytree(SRC_ROOT, scratch)
        live_primops = scratch / "ghcjvm" / "compiler" / "Primops.java"
        text = live_primops.read_text(encoding="utf-8")
        hunk = 'binarySpec(intEmitters, "+#", Rep.INT);'
        self.assertIn(hunk, text)
        mutated = text.replace(hunk, 'binarySpec(intEmitters, "+#", Rep.WORD);', 1)
        self.assertNotEqual(mutated, text)
        live_primops.write_text(mutated, encoding="utf-8")
        live = run_live_probe(scratch)
        with self.assertRaises(AssertionError):
            check_digest(self.rows, live)
        with self.assertRaises(AssertionError):
            check_shapes(self.rows, live)


if __name__ == "__main__":
    unittest.main()
