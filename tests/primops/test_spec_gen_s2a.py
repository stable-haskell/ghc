#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""SPEC-GEN slice S2a gate: A1-2 JSON-vs-live flag equality (SG2-7).

Proves, against the LIVE tree, that the family JSONs' lowering-role flags
match the Spec/Codegen state they will replace:

- JSON ``codegen_owned`` externals == live refusing-emitter set (a probe
  calls each live ``Spec`` emitter; the MF17-4-style lambdas throw
  ``IllegalStateException("... must be emitted by Codegen")``);
- JSON ``codegen_owned`` externals == live ``Codegen.primop`` dispatch set
  (the union of the live ``PrimopFamilySpi.handlers()`` registries — the
  dispatch itself post-S2b);
- JSON ``control_effect`` externals == live ``Primops.isControlEffect``
  (row-level equality is already pinned by the A1 gate; this adds the
  SG2-7 flag-flip mutant);
- JSON ``parks`` externals ⊆ live dispatch set (parks-without-owned is
  already pinned by the A1 gate plus the generator's fail-closed rule).

Checkable subset (stated per the S2a task): no live per-name ``parks``
accessor exists pre-S2 — return-frame behavior lives in handler bodies —
so live parks equality awaits the SG3-7 golden. S2b re-pointed the Java
side of the bijection at ``PrimopFamilySpi.handlers()`` (S3 gates it).

Every check bites on seeded divergence: one single-hunk flag flip per
flag goes red naming the diverged primop, plus a synthetic live-side
divergence for the live-live check.

Live Java state comes from a probe compiled against the live
``jvm/compiler/src`` tree in a temp dir (the A1 test precedent).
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
SRC_ROOT = ROOT / "jvm" / "compiler" / "src"
RTS_ROOT = ROOT / "jvm" / "rts" / "src"

sys.path.insert(0, str(ROOT / "scripts"))
import spec_gen  # noqa: E402

PROBE = r"""
public class SpecGenS2aProbe {
  public static void main(String[] args) {
    var names = ghcjvm.compiler.Primops.names();
    System.out.println("COUNT " + names.size());
    for (String n : names) {
      var s = ghcjvm.compiler.Primops.spec(n);
      boolean refusing = false;
      try {
        s.emitter().emit(null, new int[0], new int[0]);
      } catch (IllegalStateException e) {
        String msg = e.getMessage();
        refusing = msg != null && msg.contains("must be emitted by Codegen");
      } catch (Throwable t) {
        refusing = false;
      }
      System.out.println("ROW " + n + "\t" + (refusing ? '1' : '0') + "\t"
          + (ghcjvm.compiler.Primops.isControlEffect(n) ? '1' : '0'));
    }
    java.util.List<ghcjvm.compiler.PrimopFamilySpi> fams = new java.util.ArrayList<>();
{FAMILY_NEWS}
    for (var f : fams) {
      System.out.println("FAM " + f.id());
      for (String h : new java.util.TreeSet<>(f.handlers().keySet())) {
        System.out.println("HANDLER " + h);
      }
    }
  }
}
"""


def probe_source() -> str:
    """Probe with the live family list filled from the family JSONs.

    The JSONs name the families (``java_class``); every handler key comes
    from live ``handlers()`` calls. ``registry_dispatch`` cross-checks the
    probed ids against the JSON family ids so a missing family fails
    closed instead of silently dropping its keys.
    """
    fams = spec_gen.load_families(FAMILIES)
    news = "\n".join(
        f"    fams.add(new ghcjvm.compiler.{fam['java_class']}());"
        for fam in sorted(fams, key=lambda f: str(f["family"]))
    )
    return PROBE.replace("{FAMILY_NEWS}", news)

_PROBE_CACHE: dict[str, dict] = {}

_FLAGS = ("codegen_owned", "control_effect", "parks")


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
    """Compile SpecGenS2aProbe against src_root and parse its strict output."""
    key = str(src_root)
    if key in _PROBE_CACHE:
        return _PROBE_CACHE[key]
    with tempfile.TemporaryDirectory(prefix="specgen-s2a-probe-", dir="/tmp") as td:
        root = Path(td)
        (root / "SpecGenS2aProbe.java").write_text(probe_source(), encoding="utf-8")
        out = root / "out"
        out.mkdir()
        compiled = subprocess.run(
            [javac(), "--release", "25", "-d", str(out),
             "--source-path", str(src_root) + os.pathsep + str(RTS_ROOT),
             str(root / "SpecGenS2aProbe.java")],
            capture_output=True, text=True, timeout=300,
        )
        if compiled.returncode != 0:
            raise AssertionError("probe javac failed:\n" + compiled.stdout + compiled.stderr)
        proc = subprocess.run(
            [java(), "-cp", str(out), "SpecGenS2aProbe"],
            capture_output=True, text=True, timeout=120,
        )
        if proc.returncode != 0:
            raise AssertionError("probe run failed:\n" + proc.stdout + proc.stderr)
        parsed = parse_probe(proc.stdout)
    _PROBE_CACHE[key] = parsed
    return parsed


def parse_probe(text: str) -> dict:
    count = None
    rows: dict[str, dict] = {}
    fam_ids: set[str] = set()
    handlers: set[str] = set()
    for line in text.splitlines():
        if line.startswith("COUNT "):
            if count is not None:
                raise AssertionError("probe: duplicate COUNT")
            count = int(line[len("COUNT "):])
        elif line.startswith("ROW "):
            fields = line[len("ROW "):].split("\t")
            if len(fields) != 3:
                raise AssertionError(f"probe: bad ROW arity: {line!r}")
            name, refusing, effect = fields
            if name in rows:
                raise AssertionError(f"probe: duplicate ROW {name}")
            if refusing not in ("0", "1") or effect not in ("0", "1"):
                raise AssertionError(f"probe: bad ROW bits: {line!r}")
            rows[name] = {"refusing": refusing == "1", "effect": effect == "1"}
        elif line.startswith("FAM "):
            fam = line[len("FAM "):]
            if not fam or fam in fam_ids:
                raise AssertionError(f"probe: bad/duplicate FAM: {line!r}")
            fam_ids.add(fam)
        elif line.startswith("HANDLER "):
            name = line[len("HANDLER "):]
            if not name or "\t" in name or " " in name:
                raise AssertionError(f"probe: bad HANDLER: {line!r}")
            handlers.add(name)
        elif line.strip():
            raise AssertionError(f"probe: unexpected line: {line!r}")
    if count is None:
        raise AssertionError("probe: missing COUNT")
    if len(rows) != count:
        raise AssertionError(f"probe: {len(rows)} ROWs != COUNT {count}")
    return {"count": count, "rows": rows, "fam_ids": fam_ids, "handlers": handlers}


def registry_dispatch(probe: dict) -> set[str]:
    """Live Codegen dispatch set: the handler-registry union (post-S2b).

    Fails closed when the probed family ids differ from the JSON family
    ids — a family missing from the probe would otherwise silently drop
    its handler keys from the dispatch set.
    """
    json_fams = {str(fam["family"]) for fam in spec_gen.load_families(FAMILIES)}
    if probe["fam_ids"] != json_fams:
        only_probe = sorted(probe["fam_ids"] - json_fams)
        only_json = sorted(json_fams - probe["fam_ids"])
        raise AssertionError(
            f"registry families != JSON families: only-probe={only_probe} only-json={only_json}"
        )
    return set(probe["handlers"])


def flag_sets(rows: list[dict]) -> dict[str, set[str]]:
    """External names carrying each flag, from validated inventory rows."""
    out = {flag: set() for flag in _FLAGS}
    for row in rows:
        for flag in _FLAGS:
            if row[flag]:
                out[flag].add(str(row["name"]))
    return out


def flag_sets_loaded(table: dict, families: list[dict]) -> dict[str, set[str]]:
    """Flag sets from loaded (not inventory-validated) families.

    Used only by the parks mutant to isolate this gate's own check past
    the generator's fail-closed parks rule (which spec_gen.check raises
    first by design).
    """
    out: dict[str, set[str]] = {flag: set() for flag in _FLAGS}
    for fam in families:
        claims = fam["claims"]
        assert isinstance(claims, dict)
        for internal, claim in claims.items():
            assert isinstance(claim, dict)
            name = str(table[internal]["name"])
            for flag in _FLAGS:
                if claim[flag]:
                    out[flag].add(name)
    return out


def live_sets(probe: dict) -> dict[str, set[str]]:
    """Live flag sets. Test stubs are excluded (the specInventory precedent):
    every JSON-flagged name is a production name, so the filter cannot mask
    a production divergence."""
    rows = probe["rows"]
    prod = {n for n in rows if not n.startswith("__test_")}
    return {
        "refusing": {n for n in prod if rows[n]["refusing"]},
        "effect": {n for n in prod if rows[n]["effect"]},
    }


# Comparison helpers: raise AssertionError with diff detail. Positive tests
# call them directly; discrimination tests wrap them in assertRaises.
def check_equal(what: str, json_set: set[str], live_set: set[str]) -> None:
    only_json = sorted(json_set - live_set)
    only_live = sorted(live_set - json_set)
    if only_json or only_live:
        raise AssertionError(
            f"{what}: only-json={only_json[:5]} only-live={only_live[:5]}"
        )


def check_subset(what: str, sub: set[str], sup: set[str]) -> None:
    outside = sorted(sub - sup)
    if outside:
        raise AssertionError(f"{what}: outside={outside[:5]}")


class SpecGenS2aTests(unittest.TestCase):
    maxDiff = 4096

    @classmethod
    def setUpClass(cls) -> None:
        cls.live = run_live_probe(SRC_ROOT)
        cls.rows = spec_gen.check(TABLE, FAMILIES)
        cls.json = flag_sets(cls.rows)
        cls.probe = live_sets(cls.live)
        cls.dispatch = registry_dispatch(cls.live)

    def scratch_families(self) -> Path:
        td = tempfile.mkdtemp(prefix="specgen-s2a-fam-", dir="/tmp")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "families"
        shutil.copytree(FAMILIES, dest)
        return dest

    def rewrite(self, path: Path, mutate) -> None:
        doc = json.loads(path.read_text(encoding="utf-8"))
        before = json.dumps(doc, sort_keys=True)
        mutate(doc)
        after = json.dumps(doc, sort_keys=True)
        self.assertNotEqual(after, before, "mutant hunk did not apply")
        path.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")

    # Inputs are non-vacuous (shape guards, not pins: no counts asserted).
    def test_inputs_nonvacuous(self) -> None:
        for flag in _FLAGS:
            self.assertTrue(self.json[flag], f"JSON {flag} set is empty")
        self.assertTrue(self.probe["refusing"], "live refusing set is empty")
        self.assertTrue(self.probe["effect"], "live effect set is empty")
        self.assertTrue(self.dispatch, "live dispatch parse is empty")

    # Positive: JSON == live.
    def test_owned_equals_live_refusing(self) -> None:
        check_equal("owned-vs-refusing", self.json["codegen_owned"], self.probe["refusing"])

    def test_owned_equals_live_dispatch(self) -> None:
        check_equal("owned-vs-dispatch", self.json["codegen_owned"], self.dispatch)

    def test_effect_equals_live(self) -> None:
        check_equal("effect-vs-live", self.json["control_effect"], self.probe["effect"])

    def test_parks_subset_live_dispatch(self) -> None:
        check_subset("parks-vs-dispatch", self.json["parks"], self.dispatch)

    def test_live_refusing_equals_live_dispatch(self) -> None:
        check_equal("refusing-vs-dispatch", self.probe["refusing"], self.dispatch)

    # Mutants: one single-hunk flag flip per flag, each red naming the primop.
    def test_mutant_owned_flip_red(self) -> None:
        """codegen_owned true->false on one claim breaks both owned equalities.

        RetryOp is the only owned-but-not-parking claim, so the single-hunk
        flip stays past the generator's parks rule and isolates this gate.
        """
        fams = self.scratch_families()

        def flip(doc):
            doc["claims"]["RetryOp"]["codegen_owned"] = False

        self.rewrite(fams / "stm.json", flip)
        owned = flag_sets(spec_gen.check(TABLE, fams))["codegen_owned"]
        with self.assertRaisesRegex(AssertionError, r"retry#"):
            check_equal("owned-vs-refusing", owned, self.probe["refusing"])
        with self.assertRaisesRegex(AssertionError, r"retry#"):
            check_equal("owned-vs-dispatch", owned, self.dispatch)

    def test_mutant_effect_flip_red(self) -> None:
        """control_effect true->false on one claim breaks effect equality."""
        fams = self.scratch_families()

        def flip(doc):
            doc["claims"]["RaiseOp"]["control_effect"] = False

        self.rewrite(fams / "exception.json", flip)
        effect = flag_sets(spec_gen.check(TABLE, fams))["control_effect"]
        with self.assertRaisesRegex(AssertionError, r"raise#"):
            check_equal("effect-vs-live", effect, self.probe["effect"])

    def test_mutant_parks_flip_red(self) -> None:
        """parks false->true on a non-owned claim: generator and gate red."""
        fams = self.scratch_families()

        def flip(doc):
            doc["claims"]["RaiseOp"]["parks"] = True

        self.rewrite(fams / "exception.json", flip)
        with self.assertRaisesRegex(spec_gen.SpecGenError, r"parks without codegen_owned"):
            spec_gen.check(TABLE, fams)
        table = spec_gen.load_table(TABLE)
        loaded = spec_gen.load_families(fams)
        parks = flag_sets_loaded(table, loaded)["parks"]
        with self.assertRaisesRegex(AssertionError, r"raise#"):
            check_subset("parks-vs-dispatch", parks, self.dispatch)

    def test_live_divergence_red(self) -> None:
        """Seeded live-side divergence goes red (discrimination, live arm)."""
        tampered = set(self.dispatch)
        tampered.discard("takeMVar#")
        self.assertNotEqual(tampered, self.dispatch)
        with self.assertRaisesRegex(AssertionError, r"takeMVar#"):
            check_equal("owned-vs-dispatch", self.json["codegen_owned"], tampered)
        with self.assertRaisesRegex(AssertionError, r"takeMVar#"):
            check_equal("refusing-vs-dispatch", self.probe["refusing"], tampered)

    # S2b-shape simulation (S2-2): the SG16-6 scan passes once S2b lands.
    def test_scan_passes_with_family_classes_and_spi_present(self) -> None:
        """All declared family stubs plus the live S2a SPI files scan green.

        Simulates the post-S2b tree shape: every declared ``java_class``
        stub plus the SPI files share the scan directory. The SPI files
        must not trip the reverse arm (none is named ``*Family.java``);
        an undeclared family class still fails closed.
        """
        td = tempfile.mkdtemp(prefix="specgen-s2a-s2bshape-", dir="/tmp")
        self.addCleanup(shutil.rmtree, td, True)
        dest = Path(td) / "compiler"
        dest.mkdir()
        families = spec_gen.load_families(FAMILIES)
        for fam in families:
            cls = str(fam["java_class"])
            (dest / f"{cls}.java").write_text(f"// S2b-shape stub {cls}\n", encoding="utf-8")
        live_dir = SRC_ROOT / "ghcjvm" / "compiler"
        for name in ("Handler.java", "CodegenCtx.java", "PrimopFamilySpi.java"):
            src = live_dir / name
            self.assertTrue(src.is_file(), f"S2a SPI file missing: {name}")
            shutil.copy(src, dest / name)
        spec_gen.validate_java_classes(families, dest)
        (dest / "BogusFamily.java").write_text("// undeclared\n", encoding="utf-8")
        with self.assertRaisesRegex(
            spec_gen.SpecGenError, r"undeclared Java family class BogusFamily\.java"
        ):
            spec_gen.validate_java_classes(families, dest)


if __name__ == "__main__":
    unittest.main()
