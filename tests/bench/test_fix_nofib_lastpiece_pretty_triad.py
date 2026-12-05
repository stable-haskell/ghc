# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the run_nofib P0 `spectral/last-piece` refusal.

Defect: `scripts/build_testsuite_closure.py` gained whole-unit
``pretty-1.1.3.6`` specs, so current `.build/testsuite-closure/` ships all
six ``Text.PrettyPrint*`` documents into the warm batch driver's frozen
program — while `scripts/run_nofib.py::export_support_jstg` unconditionally
re-exported the same six modules as request documents. The driver's D-121
admission check refuses any request module already in the frozen program
(``Main``: no shadowing of frozen modules), so every `spectral/last-piece`
compile died with::

    batch driver refused: admission-refused: module Text.PrettyPrint given twice

Fix: single-provider coordination on the request side.
`export_support_jstg` now scans the frozen-program inputs
(``<build>/boot-archive/docs`` plus ``<build>/testsuite-closure``,
parsed with the closure builder's own module key) and skips
already-provided support modules before invoking the frontend. The
``pretty`` entry stays in `_SUPPORT_EXPORTS` as the fallback for trees
whose closure predates the pretty specs; the driver's admission check is
untouched.

regression leg: the pre-fix request set collides with the frozen set under
a D-121 mirror with the exact reported message, and the fixed exporter —
against a frozen tree shipping all six pretty modules — emits nothing
without ever invoking the frontend.

positive (+) leg: the fallback still exports everything when the frozen
program lacks the modules (full pretty batch via a stubbed frontend),
partial overlap exports exactly the missing modules (boundary), the
unrelated `transformers` entry still flows, the scanner agrees with the
closure builder's module key, and the support entry is retained for
stale trees.

negative (-) leg: unknown benchmarks still return `([], [], None)`,
corrupt frozen documents never crash the scan nor veto an export (the
driver still fails closed with the exact module name), no fixed export
ever names a frozen-provided module, the exporter gains no required
surface (INV-QUAL-006), and the change touches only the owned files.
"""
from __future__ import annotations

import inspect
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_nofib as nofib  # noqa: E402
import build_testsuite_closure as btc  # noqa: E402

OWNED_SOURCES = [
    SCRIPTS / "run_nofib.py",
]
NEW_CHECKS = [
    ROOT / "tests" / "bench" / "test_fix_nofib_lastpiece_pretty_triad.py",
]

PRETTY_UNIT = "pretty-1.1.3.6"
PRETTY_MODULES = [
    "Text.PrettyPrint",
    "Text.PrettyPrint.HughesPJ",
    "Text.PrettyPrint.HughesPJClass",
    "Text.PrettyPrint.Annotated",
    "Text.PrettyPrint.Annotated.HughesPJ",
    "Text.PrettyPrint.Annotated.HughesPJClass",
]
VSM_MODULE = "Control.Monad.Trans.State.Strict"


def _synthetic_doc(module: str, unit: str, payload: str) -> dict:
    return {
        "module": {"name": module, "unit": unit},
        "interface": {"hash": "h-" + payload, "imports": []},
        "bindings": [payload],
    }


def _write_doc(directory: Path, filename: str, payload: object) -> Path:
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / filename
    if isinstance(payload, dict):
        path.write_text(json.dumps(payload), encoding="utf-8")
    else:
        path.write_text(str(payload), encoding="utf-8")
    return path


def _write_module_doc(
    directory: Path, filename: str, module: str, unit: str
) -> Path:
    return _write_doc(
        directory, filename, _synthetic_doc(module, unit, "doc"))


def admit_request(
    request_modules: list[str], frozen: frozenset[str] | set[str]
) -> str | None:
    """D-121 mirror: a request module already frozen is refused as given twice."""
    for module in request_modules:
        if module in frozen:
            return "admission-refused: module %s given twice" % module
    return None


def _install_fake_toolchain(
    case: unittest.TestCase, src_roots: dict[str, Path]
) -> list[list[str]]:
    """Stub the frontend + source lookup so exports run without nix/GHC.

    ``src_roots`` maps store glob to a prepared source root. The stubbed
    frontend writes one minimal `.jstg.json` per `.hs` target it is given.
    Returns the recorded frontend argv list.
    """
    calls: list[list[str]] = []

    def fake_source_root(store_glob: str) -> Path | None:
        return src_roots.get(store_glob)

    def fake_run_tracked(argv: list[str], **kwargs: object) -> object:
        calls.append(list(argv))
        out = Path(argv[argv.index("--jstg-out") + 1])
        includes = [
            arg[2:] for arg in argv
            if arg.startswith("-i") and not arg.startswith("-I")
        ]
        for target in [arg for arg in argv if arg.endswith(".hs")]:
            for base in includes:
                try:
                    rel = Path(target).relative_to(base)
                except ValueError:
                    continue
                module = str(rel.with_suffix("")).replace("/", ".")
                out.mkdir(parents=True, exist_ok=True)
                (out / f"{module}.jstg.json").write_text(
                    json.dumps(
                        _synthetic_doc(module, "stub-unit", "stub")),
                    encoding="utf-8",
                )
        return SimpleNamespace(returncode=0, stderr=b"")

    case.addCleanup(setattr, nofib, "run_tracked", nofib.run_tracked)
    case.addCleanup(
        setattr, nofib, "_support_source_root", nofib._support_source_root)
    nofib.run_tracked = fake_run_tracked  # type: ignore[method-assign]
    nofib._support_source_root = fake_source_root  # type: ignore[method-assign]
    return calls


def _prepare_sources(root: Path, subdir: str, modules: list[str]) -> Path:
    mod_dir = root / subdir if subdir else root
    for module in modules:
        hs = mod_dir / (module.replace(".", "/") + ".hs")
        hs.parent.mkdir(parents=True, exist_ok=True)
        hs.write_text(
            "module %s where\n" % module, encoding="utf-8")
    return root


class RegressionLastPiecePrettyTests(unittest.TestCase):
    """Regression leg: the exact job-1364 refusal, then its repair."""

    def test_pre_fix_request_collides_with_frozen_pretty(self) -> None:
        frozen = frozenset(PRETTY_MODULES + ["Data.Char"])
        pre_fix_names = [f"{PRETTY_UNIT} {m}" for m in PRETTY_MODULES]
        pre_fix_modules = [name.split(" ", 1)[1] for name in pre_fix_names]
        self.assertEqual(
            admit_request(pre_fix_modules, frozen),
            "admission-refused: module Text.PrettyPrint given twice",
            "regression: pre-fix support set must reproduce the "
            "reported D-121 refusal",
        )

    def test_export_skips_frozen_pretty_without_frontend(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            closure = build / "testsuite-closure"
            for module in PRETTY_MODULES:
                _write_module_doc(
                    closure,
                    f"{PRETTY_UNIT}_{module}.jstg.json",
                    module, PRETTY_UNIT)
            support = build / "support"
            docs, names, note = nofib.export_support_jstg(
                "spectral/last-piece", "/nonexistent-frontend",
                support, build / "obj", 5.0, build_root=build)
            self.assertEqual(docs, [])
            self.assertEqual(names, [])
            self.assertIsNotNone(note)
            assert note is not None
            self.assertIn("already in frozen program", note)
            self.assertIn("Text.PrettyPrint", note)
            self.assertIn(PRETTY_UNIT, note)
            # Nothing reached the driver, so D-121 cannot fire.
            self.assertIsNone(
                admit_request([], nofib.frozen_program_modules(build)))

    def test_support_entry_retained_for_stale_trees(self) -> None:
        entries = nofib._bench_entry(
            nofib._SUPPORT_EXPORTS, "spectral/last-piece", [])
        self.assertEqual(len(entries), 1)
        unit_id, _glob, _sub, modules, _flags = entries[0]
        self.assertEqual(unit_id, PRETTY_UNIT)
        self.assertEqual(modules, PRETTY_MODULES)


class PositiveSupportFallbackTests(unittest.TestCase):
    """Positive leg: the fallback still exports exactly what is missing."""

    def test_full_pretty_batch_when_frozen_lacks_it(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            src = _prepare_sources(
                build / "src-root", "src", PRETTY_MODULES)
            calls = _install_fake_toolchain(
                self, {"*-pretty-1.1.3.6-src": src})
            docs, names, note = nofib.export_support_jstg(
                "spectral/last-piece", "ghc-jvm-frontend",
                build / "support", build / "obj", 5.0, build_root=build)
            self.assertEqual(
                names, [f"{PRETTY_UNIT} {m}" for m in PRETTY_MODULES])
            self.assertEqual(len(docs), len(PRETTY_MODULES))
            for doc in docs:
                self.assertTrue(doc.is_file())
            self.assertIsNone(note)
            self.assertEqual(len(calls), 1)
            self.assertIn("-this-unit-id", calls[0])
            self.assertIn(PRETTY_UNIT, calls[0])

    def test_partial_overlap_exports_only_missing(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            boot_docs = build / "boot-archive" / "docs"
            _write_module_doc(
                boot_docs, "Text.PrettyPrint.jstg.json",
                "Text.PrettyPrint", PRETTY_UNIT)
            src = _prepare_sources(
                build / "src-root", "src", PRETTY_MODULES)
            _install_fake_toolchain(
                self, {"*-pretty-1.1.3.6-src": src})
            docs, names, note = nofib.export_support_jstg(
                "spectral/last-piece", "ghc-jvm-frontend",
                build / "support", build / "obj", 5.0, build_root=build)
            self.assertNotIn(
                f"{PRETTY_UNIT} Text.PrettyPrint", names)
            self.assertEqual(
                sorted(names),
                sorted(f"{PRETTY_UNIT} {m}" for m in PRETTY_MODULES[1:]))
            self.assertEqual(len(docs), len(PRETTY_MODULES) - 1)
            self.assertIsNotNone(note)
            assert note is not None
            self.assertIn("already in frozen program", note)
            self.assertIn("Text.PrettyPrint", note)

    def test_vsm_transformers_entry_still_flows(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            src = _prepare_sources(build / "t-root", "", [VSM_MODULE])
            _install_fake_toolchain(
                self, {"*-transformers-0.6.1.2-src": src})
            docs, names, note = nofib.export_support_jstg(
                "real/eff/VSM", "ghc-jvm-frontend",
                build / "support", build / "obj", 5.0, build_root=build)
            self.assertEqual(
                names, ["transformers-0.6.1.2 %s" % VSM_MODULE])
            self.assertEqual(len(docs), 1)
            self.assertTrue(docs[0].is_file())
            self.assertIsNone(note)

    def test_scanner_agrees_with_closure_builder_key(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            closure = build / "testsuite-closure"
            boot_docs = build / "boot-archive" / "docs"
            _write_module_doc(
                closure, "pretty-1.1.3.6_Text.PrettyPrint.jstg.json",
                "Text.PrettyPrint", PRETTY_UNIT)
            _write_doc(
                boot_docs, "Data.Char.jstg.json",
                {"module": "Data.Char",
                 "interface": {"hash": "h", "imports": []}})
            raw: dict[str, dict] = {}
            for path in (
                closure / "pretty-1.1.3.6_Text.PrettyPrint.jstg.json",
                boot_docs / "Data.Char.jstg.json",
            ):
                raw[path.name] = json.loads(
                    path.read_text(encoding="utf-8"))
            expected = {
                btc._doc_module_name(doc)
                for doc in raw.values()
            }
            scanned = nofib.frozen_program_modules(build)
            self.assertEqual(scanned, expected)
            self.assertIn("Text.PrettyPrint", scanned)
            self.assertIn("Data.Char", scanned)


class NegativeRefusalPreservedTests(unittest.TestCase):
    """Negative leg: fail-closed behavior is preserved, never weakened."""

    def test_unknown_benchmark_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            docs, names, note = nofib.export_support_jstg(
                "spectral/no-such-bench", "ghc-jvm-frontend",
                build / "support", build / "obj", 5.0, build_root=build)
            self.assertEqual((docs, names, note), ([], [], None))

    def test_corrupt_frozen_docs_neither_crash_nor_veto(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            closure = build / "testsuite-closure"
            closure.mkdir(parents=True)
            (closure / "Broken.jstg.json").write_text(
                "{not valid json", encoding="utf-8")
            _write_doc(closure, "NoModule.jstg.json",
                       {"interface": {"hash": "h"}})
            _write_doc(closure, "NullModule.jstg.json",
                       {"module": None, "interface": {}})
            _write_doc(closure, "NumModule.jstg.json",
                       {"module": 42, "interface": {}})
            _write_doc(closure, "EmptyModule.jstg.json",
                       {"module": {"name": ""}, "interface": {}})
            provided = nofib.frozen_program_modules(build)
            self.assertEqual(provided, frozenset())
            # Nothing vetoed: the export proceeds to source lookup and
            # fails closed there (no store sources outside nix).
            docs, names, note = nofib.export_support_jstg(
                "spectral/last-piece", "ghc-jvm-frontend",
                build / "support", build / "obj", 5.0, build_root=build)
            self.assertEqual((docs, names), ([], []))
            self.assertIsNotNone(note)
            assert note is not None
            self.assertNotIn("already in frozen program", note)
            self.assertIn("support source missing", note)

    def test_fixed_export_never_names_a_frozen_module(self) -> None:
        with tempfile.TemporaryDirectory(prefix="nofib-pretty-") as tmp:
            build = Path(tmp)
            closure = build / "testsuite-closure"
            for module in PRETTY_MODULES:
                _write_module_doc(
                    closure,
                    f"{PRETTY_UNIT}_{module}.jstg.json",
                    module, PRETTY_UNIT)
            provided = nofib.frozen_program_modules(build)
            _docs, names, _note = nofib.export_support_jstg(
                "spectral/last-piece", "/nonexistent-frontend",
                build / "support", build / "obj", 5.0, build_root=build)
            exported = [name.split(" ", 1)[1] for name in names]
            self.assertEqual(
                [m for m in exported if m in provided], [])
            self.assertIsNone(admit_request(exported, provided))

    def test_exporter_gains_no_required_surface(self) -> None:
        params = inspect.signature(nofib.export_support_jstg).parameters
        self.assertIn("build_root", params)
        self.assertEqual(
            params["build_root"].default, None,
            "INV-QUAL-006: the frozen-program root must stay optional "
            "(no new required flags/arguments)")

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = {str(p.relative_to(ROOT)) for p in OWNED_SOURCES + NEW_CHECKS}
        for line in proc.stdout.splitlines():
            with self.subTest(line=line):
                _status, _, name = line[:2], line[2:3], line[3:].strip()
                name = name.strip('"')
                self.assertIn(name, allowed, f"unexpected dirty file: {line}")


if __name__ == "__main__":
    unittest.main()
