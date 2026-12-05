from __future__ import annotations
"""INV-QUAL-007 triad for the run_nofib P0 duplicate boot module defect.

Defect: `scripts/run_nofib.py` calls `ensure_testsuite_closure(BUILD_ROOT)`
(`scripts/build_testsuite_closure.py`), which minted
`.build/testsuite-closure/GHC.Internal.System.Mem.jstg.json` (CLOSURE_SPECS),
while `UpstreamTestsuiteBatchDriver` (default path, no `--closure-doc`)
explicitly loads `tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json`
before scanning the whole testsuite-closure dir. Same module twice in
`closureDocs` tripped `fatal("duplicate boot module GHC.Internal.System.Mem")`
at startup, blocking all 118 NoFib benchmarks.

Fix: single-provider coordination. `ensure_testsuite_closure` never emits
documents for `DRIVER_VENDORED_CLOSURE_MODULES` (unlinks stale ones, skips
those specs; rows stay in CLOSURE_SPECS), and the driver deduplicates
exact-byte duplicates at filename and module level while still refusing
genuinely different same-module/same-filename files closed. `CString`
(`GHC.Internal.CString`, boot-shipped filename) keeps the pre-existing
boot-filename unlink path; `refresh_boot_archive.py` needs no change (its
default rebuild mints no docs and its pinned TH staging list holds
neither vendored module).

regression leg: the exact pre-fix startup set fatals with the reported
message, and `ensure_testsuite_closure` now removes the stale reserved
file that caused it.

positive (+) leg: clean startup after the fix (vendored single provider
+ byte-identical duplicates deduplicated), distinct modules retained,
and the three sources (driver defaults, vendored docs, closure builder)
agree on the reserved set.

negative (-) leg: genuinely conflicting same-module / same-filename
files are still refused closed, and the driver's fatal strings stay
in place (no weakened fail-closed checks, INV-TEST-003).
"""

import json
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import build_testsuite_closure as btc  # noqa: E402
from refresh_boot_archive import load_inventory_list  # noqa: E402

DRIVER_JAVA = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "UpstreamTestsuiteBatchDriver.java"
)

VENDORED_REL = (
    "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json",
    "tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json",
    "s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json",
)


def _read_module_name(path: Path) -> str:
    doc = json.loads(path.read_text(encoding="utf-8"))
    mod = doc["module"]
    return mod["name"] if isinstance(mod, dict) else mod


def _synthetic_doc(module: str, unit: str, payload: str) -> dict:
    return {
        "module": {"name": module, "unit": unit},
        "interface": {"hash": "h-" + payload, "imports": []},
        "bindings": [payload],
    }


def _write_doc(path: Path, module: str, unit: str, payload: str) -> Path:
    path.write_text(
        json.dumps(_synthetic_doc(module, unit, payload)), encoding="utf-8"
    )
    return path


def driver_default_closure_relpaths() -> list[str]:
    """Vendored default closure paths parsed from the real driver source."""
    text = DRIVER_JAVA.read_text(encoding="utf-8")
    found = re.findall(r'root\.resolve\("((?:tests|s0-prep)/[^"]+)"\)', text)
    return [name for name in found if name.endswith(".jstg.json")]


def old_startup_rule(files: list[tuple[str, bytes, str]]) -> str | None:
    """Pre-fix registration: second put of a module fatals (driver ~line 532)."""
    program: dict[str, str] = {}
    for _name, _raw, module in files:
        if module in program:
            return f"duplicate boot module {module}"
        program[module] = module
    return None


def new_startup_rule(
    files: list[tuple[str, bytes, str]],
) -> tuple[dict[str, str], str | None]:
    """Post-fix rule mirror: byte-identical duplicates dedupe, conflicts fatal.

    `files` entries are (filename, raw bytes, module name), in driver
    assembly order (vendored defaults first, testsuite-closure scan after).
    """
    program: dict[str, tuple[str, bytes]] = {}
    seen_names: dict[str, bytes] = {}
    for name, raw, module in files:
        prev = seen_names.get(name)
        if prev is not None:
            if prev != raw:
                return {}, f"conflicting closure doc {name}"
            if program[module][1] != raw:  # pragma: no cover - same bytes
                return {}, f"duplicate boot module {module}"
            continue
        seen_names[name] = raw
        slot = program.get(module)
        if slot is not None:
            if slot[1] != raw:
                return {}, f"duplicate boot module {module}"
            continue
        program[module] = (name, raw)
    return {module: name for module, (name, _raw) in program.items()}, None


def _vendored_startup_files() -> list[tuple[str, bytes, str]]:
    out: list[tuple[str, bytes, str]] = []
    for rel in VENDORED_REL:
        path = ROOT / rel
        out.append((path.name, path.read_bytes(), _read_module_name(path)))
    return out


class RegressionDuplicateClosureTests(unittest.TestCase):
    """Regression leg: the exact reported startup failure, then its repair."""

    def test_defect_pair_exists_in_tree(self) -> None:
        spec = next(
            s for s in btc.CLOSURE_SPECS if s[3] == "GHC.Internal.System.Mem"
        )
        vendored = ROOT / VENDORED_REL[1]
        self.assertTrue(vendored.is_file(), "vendored System.Mem doc missing")
        self.assertEqual(spec[0], vendored.name)
        self.assertEqual(spec[3], _read_module_name(vendored))

    def test_old_rule_fatals_on_reported_startup_set(self) -> None:
        files = _vendored_startup_files()
        # Freshly minted closure doc: same module, different bytes.
        files.append((
            "GHC.Internal.System.Mem.jstg.json",
            json.dumps(_synthetic_doc(
                "GHC.Internal.System.Mem", "ghc-internal", "fresh-mint")).encode(),
            "GHC.Internal.System.Mem",
        ))
        fatal = old_startup_rule(files)
        self.assertEqual(
            fatal, "duplicate boot module GHC.Internal.System.Mem",
            "regression: pre-fix rule must reproduce the reported startup fatal",
        )

    def test_ensure_removes_stale_reserved_module_file(self) -> None:
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="nofib-dup-") as tmp:
            build = Path(tmp)
            closure = build / "testsuite-closure"
            closure.mkdir(parents=True)
            stale = _write_doc(
                closure / "GHC.Internal.System.Mem.jstg.json",
                "GHC.Internal.System.Mem", "ghc-internal", "stale-mint",
            )
            keep = _write_doc(
                closure / "System.Mem.jstg.json",
                "System.Mem", "base-4.22.0.0", "wrapper",
            )
            ensure_testsuite_closure(build)
            self.assertFalse(
                stale.exists(),
                "regression: stale reserved System.Mem still emitted/kept "
                "(driver would fatal at startup)",
            )
            self.assertTrue(keep.is_file())

    def test_ensure_skips_reserved_specs_without_toolchain(self) -> None:
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="nofib-dup-") as tmp:
            build = Path(tmp)
            (build / "testsuite-closure").mkdir(parents=True)
            ensure_testsuite_closure(build)
            self.assertFalse(
                (build / "testsuite-closure"
                 / "GHC.Internal.System.Mem.jstg.json").exists(),
                "regression: reserved System.Mem spec must never be emitted",
            )


class PositiveDeduplicatedStartupTests(unittest.TestCase):
    """Positive leg: clean startup with the single provider, dupes tolerated."""

    def test_three_sources_agree_on_reserved_set(self) -> None:
        defaults = driver_default_closure_relpaths()
        self.assertEqual(
            sorted(defaults), sorted(VENDORED_REL),
            "positive: driver default closure set changed; "
            "DRIVER_VENDORED_CLOSURE_MODULES no longer covers it",
        )
        declared = {_read_module_name(ROOT / rel) for rel in defaults}
        self.assertEqual(
            declared, set(btc.DRIVER_VENDORED_CLOSURE_MODULES),
            "positive: vendored docs declare modules outside the reserved set",
        )

    def test_new_rule_starts_clean_on_fixed_tree(self) -> None:
        files = _vendored_startup_files()
        # A distinct closure module alongside: the normal fixed tree.
        files.append((
            "System.Mem.jstg.json",
            json.dumps(_synthetic_doc(
                "System.Mem", "base-4.22.0.0", "wrapper")).encode(),
            "System.Mem",
        ))
        program, fatal = new_startup_rule(files)
        self.assertIsNone(fatal)
        self.assertIn("GHC.Internal.System.Mem", program)
        self.assertEqual(len(program), 4)

    def test_new_rule_dedupes_byte_identical_module(self) -> None:
        files = _vendored_startup_files()
        raw = next(raw for name, raw, _ in files if name == "GHC.Internal.System.Mem.jstg.json")
        files.append((
            "unit-prefixed_GHC.Internal.System.Mem.jstg.json", raw,
            "GHC.Internal.System.Mem",
        ))
        program, fatal = new_startup_rule(files)
        self.assertIsNone(fatal)
        self.assertEqual(
            program["GHC.Internal.System.Mem"],
            "GHC.Internal.System.Mem.jstg.json",
        )

    def test_refresh_staging_list_disjoint_from_reserved(self) -> None:
        staged = load_inventory_list(
            SCRIPTS / "boot_inventory_th_support.txt"
        )
        overlap = set(staged) & set(btc.DRIVER_VENDORED_CLOSURE_MODULES)
        self.assertEqual(overlap, set())

    def test_cstring_boot_filename_overlap_stays_owned_by_boot(self) -> None:
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="nofib-dup-") as tmp:
            build = Path(tmp)
            boot_docs = build / "boot-archive" / "docs"
            closure = build / "testsuite-closure"
            boot_docs.mkdir(parents=True)
            closure.mkdir(parents=True)
            (boot_docs / "GHC.Internal.CString.jstg.json").write_text(
                json.dumps(_synthetic_doc(
                    "GHC.Internal.CString", "ghc-internal", "boot")),
                encoding="utf-8",
            )
            dup = _write_doc(
                closure / "GHC.Internal.CString.jstg.json",
                "GHC.Internal.CString", "ghc-internal", "stale",
            )
            ensure_testsuite_closure(build)
            self.assertFalse(dup.exists())


class NegativeConflictingDuplicateTests(unittest.TestCase):
    """Negative leg: genuine conflicts still refuse closed (INV-TEST-003)."""

    def test_new_rule_refuses_different_bytes_same_module(self) -> None:
        files = _vendored_startup_files()
        files.append((
            "other-name.jstg.json",
            json.dumps(_synthetic_doc(
                "GHC.Internal.System.Mem", "ghc-internal", "tampered")).encode(),
            "GHC.Internal.System.Mem",
        ))
        _program, fatal = new_startup_rule(files)
        self.assertEqual(
            fatal, "duplicate boot module GHC.Internal.System.Mem")

    def test_new_rule_refuses_different_bytes_same_filename(self) -> None:
        files = _vendored_startup_files()
        files.append((
            "GHC.Internal.System.Mem.jstg.json",
            json.dumps(_synthetic_doc(
                "GHC.Internal.System.Mem", "ghc-internal", "tampered")).encode(),
            "GHC.Internal.System.Mem",
        ))
        _program, fatal = new_startup_rule(files)
        self.assertTrue(
            fatal is not None and fatal.startswith("conflicting closure doc"))

    def test_driver_keeps_both_fail_closed_refusals(self) -> None:
        text = DRIVER_JAVA.read_text(encoding="utf-8")
        self.assertIn('"duplicate boot module " +', text)
        self.assertIn('"conflicting closure doc " +', text)

    def test_ensure_scan_ignores_malformed_closure_json(self) -> None:
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="nofib-dup-") as tmp:
            build = Path(tmp)
            closure = build / "testsuite-closure"
            closure.mkdir(parents=True)
            (closure / "Broken.jstg.json").write_text(
                "{not valid json", encoding="utf-8")
            keep = _write_doc(
                closure / "System.Mem.jstg.json",
                "System.Mem", "base-4.22.0.0", "wrapper",
            )
            ensure_testsuite_closure(build)
            self.assertTrue(keep.is_file())
            self.assertTrue((closure / "Broken.jstg.json").is_file())


if __name__ == "__main__":
    unittest.main()
