#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 livetriage77: live-capture check for production_boot_docs.sh output.
Regression: script --out <existing> refuses, tree byte-identical, no compile.
Positive (+): GHC_JVM_COLD_DOCS = preproduced script output root (docs/ with the
207 tracked modules + sibling GHC.Internal.Prim.Panic.jstg.json); true headers
(format jstg, version 2.2/2.3-draft, module.name==stem, unit==ghc-internal,
32-hex interface.hash, bindings list) and, when reference boot docs are supplied,
all 207 interface records match. Compare bytes across two same-producer captures
via GHC_JVM_REPEAT_COLD_DOCS. Panic must match its tracked reference document.
Negative (-): truncated/wrong-version/unit/module/hash/bindings/format docs and
extra/missing-file inventories rejected. Cold tests skip when env absent."""
from __future__ import annotations
import hashlib, json, os, re, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/production_boot_docs.sh"
MODULES_FILE = ROOT / "scripts/production_boot_modules.txt"
REF_DOCS = Path(os.environ.get("GHC_JVM_PINNED_BOOT_DOCS_DIR", ROOT / ".build/demo-bootlib/docs"))
PANIC = "GHC.Internal.Prim.Panic"
PANIC_REF = ROOT / "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"
VERSIONS = {"2.2-draft", "2.3-draft"}

def header_error(path: Path, module: str) -> str | None:
    if not path.is_file() or path.stat().st_size == 0: return f"missing/empty {path.name}"
    try: doc = json.loads(path.read_text(encoding="utf-8"))
    except Exception as exc: return f"unparseable {path.name}: {exc}"
    if doc.get("format") != "jstg": return f"{path.name}: format != jstg"
    if doc.get("version") not in VERSIONS: return f"{path.name}: bad version {doc.get('version')!r}"
    mod = doc.get("module") or {}
    if mod.get("name") != module: return f"{path.name}: module.name {mod.get('name')!r} != {module}"
    if mod.get("unit") != "ghc-internal": return f"{path.name}: module.unit {mod.get('unit')!r}"
    if not re.fullmatch(r"[0-9a-f]{32}", str((doc.get("interface") or {}).get("hash", ""))):
        return f"{path.name}: interface.hash not 32-hex"
    if not isinstance(doc.get("bindings"), list): return f"{path.name}: bindings not a list"
    return None

def inventory_error(root: Path, modules: list[str]) -> str | None:
    docs = root / "docs"
    if not docs.is_dir(): return "docs/ missing"
    found = {p.name.removesuffix(".jstg.json") for p in docs.iterdir() if p.is_file()}
    if found != set(modules):
        return f"inventory extra={sorted(found - set(modules))} missing={sorted(set(modules) - found)}"
    if not (root / (PANIC + ".jstg.json")).is_file(): return "sibling Panic missing"
    extra = {p.name for p in root.glob("*.jstg.json")} - {PANIC + ".jstg.json"}
    return f"unexpected root docs {sorted(extra)}" if extra else None

def hash_map(docs: Path, names: list[str]) -> dict[str, str]:
    return {n: hashlib.sha256((docs / (n + ".jstg.json")).read_bytes()).hexdigest() for n in names}

def cold_root() -> Path | None:
    raw = os.environ.get("GHC_JVM_COLD_DOCS", "")
    if not raw: return None
    env = Path(raw)
    return env.parent if env.name == "docs" and env.is_dir() else env

def sha(p: Path) -> str: return hashlib.sha256(p.read_bytes()).hexdigest()

class LiveCapture77TriadTest(unittest.TestCase):
    def setUp(self):
        self.modules = MODULES_FILE.read_text(encoding="utf-8").splitlines()
        self.assertEqual((len(self.modules), PANIC in self.modules), (207, False))
    def require_cold(self) -> Path:
        root = cold_root()
        if root is None: self.skipTest("GHC_JVM_COLD_DOCS unset; not compiling cold docs here")
        return root
    def test_positive_cold_docs_exact_207_plus_panic_and_hashes(self):
        root = self.require_cold()
        self.assertIsNone(inventory_error(root, self.modules))
        for name in self.modules:
            self.assertIsNone(header_error(root / "docs" / (name + ".jstg.json"), name), name)
        self.assertIsNone(header_error(root / (PANIC + ".jstg.json"), PANIC))
        if REF_DOCS.is_dir():
            self.assertEqual(sorted(p.name.removesuffix(".jstg.json") for p in REF_DOCS.glob("*.jstg.json")), self.modules)
            for name in self.modules:
                with self.subTest(module=name):
                    reference, current = [json.loads((p / (name + ".jstg.json")).read_bytes())
                                          for p in (REF_DOCS, root / "docs")]
                    self.assertEqual(reference["module"], current["module"])
                    self.assertEqual(reference["interface"], current["interface"])
        repeat = os.environ.get("GHC_JVM_REPEAT_COLD_DOCS")
        if repeat:
            other = Path(repeat)
            self.assertFalse(root.samefile(other))
            self.assertIsNone(inventory_error(other, self.modules))
            self.assertEqual(hash_map(root / "docs", self.modules), hash_map(other / "docs", self.modules))
            self.assertEqual(sha(root / (PANIC + ".jstg.json")), sha(other / (PANIC + ".jstg.json")))
        if PANIC_REF.is_file(): self.assertEqual(sha(root / (PANIC + ".jstg.json")), sha(PANIC_REF))
    def test_regression_cli_refuses_existing_out_without_overwrite(self):
        if not SCRIPT.is_file(): self.skipTest(f"missing {SCRIPT}")
        with tempfile.TemporaryDirectory(prefix="g37-livetriage77-") as td:
            out = Path(td) / "existing"; (out / "docs").mkdir(parents=True)
            (out / "docs" / "keep.txt").write_text("sentinel\n"); (out / (PANIC + ".jstg.json")).write_text("{}\n")
            snap = lambda: {str(p.relative_to(out)): p.read_bytes() for p in sorted(out.rglob("*")) if p.is_file()}
            before = snap()
            scrub = ("GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_PINNED_SRC", "GHC_JVM_COLD_DOCS")
            env = {k: v for k, v in os.environ.items() if k not in scrub}
            res = subprocess.run(["bash", str(SCRIPT), "--out", str(out)], cwd=td, env=env,
                                 capture_output=True, text=True, timeout=60)
            self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr); self.assertEqual(snap(), before)
    def test_negative_corrupt_docs_and_inventories_rejected(self):
        root = self.require_cold()
        with tempfile.TemporaryDirectory(prefix="g37-livetriage77-neg-") as td:
            work = Path(td); src = root / "docs" / (self.modules[0] + ".jstg.json")
            self.assertIsNone(header_error(src, self.modules[0]))
            clean = json.loads(src.read_text(encoding="utf-8")); raw = src.read_bytes()
            variants = {"truncated": raw[: len(raw) // 2]}
            for label, mutate in [("version", lambda d: d.update(version="9.9-draft")),
                ("unit", lambda d: d["module"].update(unit="base")),
                ("module", lambda d: d["module"].update(name="Wrong.Module")),
                ("hash", lambda d: d["interface"].update(hash="zz")),
                ("bindings", lambda d: d.pop("bindings")), ("format", lambda d: d.update(format="x"))]:
                doc = json.loads(json.dumps(clean)); mutate(doc); variants[label] = json.dumps(doc).encode()
            for label, blob in variants.items():
                with self.subTest(label=label):
                    bad = work / src.name; bad.write_bytes(blob)
                    self.assertIsNotNone(header_error(bad, self.modules[0]))
            fake = work / "fake"; (fake / "docs").mkdir(parents=True)
            for p in (root / "docs").iterdir(): (fake / "docs" / p.name).symlink_to(p)
            (fake / (PANIC + ".jstg.json")).symlink_to(root / (PANIC + ".jstg.json"))
            (fake / "docs" / "Extra.Module.jstg.json").write_text("{}\n")
            self.assertIsNotNone(inventory_error(fake, self.modules))
            (fake / "docs" / "Extra.Module.jstg.json").unlink()
            (fake / "docs" / (self.modules[0] + ".jstg.json")).unlink()
            self.assertIsNotNone(inventory_error(fake, self.modules))

if __name__ == "__main__":
    unittest.main()
