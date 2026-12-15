#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 bootdocs75: production_boot_docs.sh cold-capture triad.
Regression: pre-existing --out must refuse (no stale reuse/topping-up), byte-identical.
Positive (+): cold --out via temp fake producer (GHC_JVM_EXE_GHC) + fake oracle/pinned-src
tree yields docs/ with exactly 207 pinned modules + sibling Panic doc, nothing else.
Negative (-): incomplete/refusing producer, unset/missing exe, missing libdir/pinned-src,
bogus sandbox profile fail closed with no output. Inventory oracle: sha256 of canonical
sorted-LF pinned list from real corpus == tracked production_boot_modules.txt bytes.
Fake producer is protocol-broad: per-module/all-at-once, names in argv or modules file,
out-flag/existing-dir/cwd destinations, --print-*/--version probes."""
from __future__ import annotations
import hashlib, json, os, stat, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/production_boot_docs.sh"; MODULES = ROOT / "scripts/production_boot_modules.txt"
PINNED = Path(os.environ.get("GHC_JVM_PINNED_BOOT_DOCS_DIR", ROOT / ".build/demo-bootlib/docs"))
PANIC = "GHC.Internal.Prim.Panic"
SHA256 = "d958521364a68459314bd975227fda30b12f496a4d5164ea69c3ae6348e912cb"
SCRUB = ("GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_PINNED_SRC", "GHC_JVM_SANDBOX_PROFILE", "GHC_JVM_BOOT_DOCS_DIR", "FAKE_MODULES_FILE")
PRODUCER = r'''#!/usr/bin/env python3
import json, os, re, sys
from pathlib import Path
MODE = "__MODE__"; PANIC = "GHC.Internal.Prim.Panic"; DROP = "GHC.Internal.Word"; argv = sys.argv[1:]
if MODE == "refuse": print("fake producer refusal", file=sys.stderr); sys.exit(3)
stage = Path(argv[argv.index("--jstg-out")+1])
assert argv.count("--ghc-libdir")==1 and "-O1" in argv
assert argv[argv.index("-this-unit-id")+1]=="ghc-internal"
for tok in argv:
    if not tok.endswith(".hs"): continue
    path=Path(tok)
    assert path.is_file()
    mod = path.read_text().strip()
    assert mod.startswith("GHC.Internal.")
    if MODE=="missing" and mod==DROP: continue
    data = {"format":"jstg","version":"2.3-draft" if mod == PANIC else "2.2-draft",
            "module":{"name":mod,"unit":"ghc-internal"},"bindings":[],
            "interface":{"hash":"ab"*16,"imports":[]}}
    (stage / (mod+".jstg.json")).write_text(json.dumps(data,separators=(",",":")))
'''
def sha(b: bytes) -> str: return hashlib.sha256(b).hexdigest()
def snap(t: Path): return {str(p.relative_to(t)): p.read_bytes() for p in sorted(t.rglob("*")) if p.is_file()}
class ProductionBootDocs75TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.pinned = sorted(p.name.removesuffix(".jstg.json") for p in PINNED.glob("*.jstg.json")) if PINNED.is_dir() else None
        cls.listed = MODULES.read_text(encoding="utf-8").splitlines() if MODULES.is_file() else None
        if cls.pinned is None and cls.listed is None: raise unittest.SkipTest("no pinned corpus / modules list")
        cls.names = cls.pinned or cls.listed
    def setUp(self):
        if not SCRIPT.is_file(): raise unittest.SkipTest(f"missing {SCRIPT}")
        tmp = tempfile.TemporaryDirectory(prefix="g37-bootdocs75-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name).resolve(); oracle = self.dir / "oracle"; self.libdir = oracle / "lib"
        host = "aarch64-apple-darwin"
        (self.libdir / host / "rts-1.0.3/include").mkdir(parents=True)
        (self.libdir / "settings").write_text("settings")
        gen = oracle / "stage2/build/host" / host / "ghc-internal-9.1400.0/build"
        (gen / "include").mkdir(parents=True)
        (gen / "autogen").mkdir()
        (gen / "autogen/cabal_macros.h").touch()
        (gen / "GHC/Internal").mkdir(parents=True)
        (gen / "GHC/Internal/Prim.hs").write_text("GHC.Internal.Prim")
        self.src = self.dir / "pinned-src"
        pkg = self.src / "libraries/ghc-internal"
        (pkg / "include").mkdir(parents=True)
        for mod in (*self.names, PANIC):
            source = (gen if mod == PANIC else pkg / "src") / (mod.replace(".", "/") + ".hs")
            source.parent.mkdir(exist_ok=True, parents=True)
            source.write_text(mod)
        self.mods = self.dir / "modules.txt"; self.mods.write_text("\n".join([*self.names, PANIC]) + "\n")
        self.producers = {}
        for mode in ("ok", "missing", "refuse"):
            p = self.dir / f"fake-{mode}"; p.write_text(PRODUCER.replace("__MODE__", mode)); p.chmod(p.stat().st_mode | stat.S_IEXEC); self.producers[mode] = p
    def run_docs(self, out, mode="ok", drop=(), extra=None):
        env = {k: v for k, v in os.environ.items() if k not in SCRUB}
        env.update({"GHC_JVM_EXE_GHC": str(self.producers[mode]), "GHC_JVM_GHC_LIBDIR": str(self.libdir), "GHC_PINNED_SRC": str(self.src), "FAKE_MODULES_FILE": str(self.mods), "PRODUCTION_BOOT_TIMEOUT": "60"})
        for k in drop: env.pop(k, None)
        if extra: env.update(extra)
        return subprocess.run(["bash", str(SCRIPT), "--out", str(out)], cwd=self.dir, env=env, capture_output=True, text=True, timeout=60)
    def _profile_env(self, version, level):
        # Mirror the generated include tree from the stable oracle even
        # when the capture package database belongs to the release compiler.
        oracle_db = self.libdir / "package.conf.d"
        oracle_db.mkdir()
        (oracle_db / "package.cache").touch()
        (oracle_db / "ghc-internal-9.1400.0.conf").write_text(
            "name: ghc-internal\nversion: 9.1400.0\nid: ghc-internal-9.1400.0\n")
        release = self.dir / "release lib"
        db = release / "package.conf.d"
        db.mkdir(parents=True)
        (release / "settings").write_text("settings")
        (db / "package.cache").touch()
        (db / "ghc-internal-9.1401.0-9891.conf").write_text(
            "name: ghc-internal\nversion: 9.1401.0\nid: ghc-internal-9.1401.0-9891\n")
        ghc = self.dir / "ghc"
        ghc.write_text('#!/bin/sh\ncase "$1" in\n'
                       '  --numeric-version) echo 9.14.1 ;;\n'
                       '  --print-libdir) echo "$RELEASE_LIBDIR" ;;\n'
                       '  *) exit 2 ;;\nesac\n')
        ghc.chmod(0o700)
        expected = release if version == "9.14.1" else self.libdir
        wrapper = self.dir / "capture"
        wrapper.write_text(
            '#!/usr/bin/env python3\nimport sys\n'
            f'if sys.argv[1:] == ["--numeric-version"]: print({version!r}); sys.exit(0)\n'
            'args = sys.argv[1:]\n'
            f'assert args[args.index("--ghc-libdir") + 1] == {str(expected)!r}\n'
            f'assert [a for a in args if a.startswith("-O")] == [{level!r}]\n'
            'from pathlib import Path\n'
            'Path("capture-called").touch()\n'
            + PRODUCER[PRODUCER.index("import json"):].replace(
                'and "-O1" in argv', 'and "' + level + '" in argv'))
        wrapper.chmod(0o700)
        return {"PATH": str(self.dir) + os.pathsep + os.environ["PATH"],
                "GHC_JVM_EXE_GHC": str(wrapper),
                "GHC_JVM_CAPTURE_LIBDIR": "",
                "RELEASE_LIBDIR": str(release)}

    def test_regression_release_client_specializations(self):
        env = self._profile_env("9.14.1", "-O2")
        result = self.run_docs(self.dir / "release", extra=env)
        self.assertEqual(result.returncode, 0, result.stderr)
        # Capture runs from the pinned GHC source root.
        self.assertTrue((self.src / "capture-called").is_file())

    def test_positive_oracle_keeps_own_db_and_flags(self):
        result = self.run_docs(self.dir / "stable", extra=self._profile_env("9.14", "-O1"))
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_negative_release_rejects_wrong_or_ambiguous_database(self):
        env = self._profile_env("9.14.1", "-O2")
        release = Path(env["RELEASE_LIBDIR"])
        db = release / "package.conf.d"
        (db / "ghc-internal-9.1401.0-abcd.conf").write_text(
            "name: ghc-internal\nversion: 9.1401.0\nid: ghc-internal-9.1401.0-abcd\n")
        for libdir in (self.libdir, release):
            with self.subTest(libdir=libdir):
                env["GHC_JVM_CAPTURE_LIBDIR"] = str(libdir)
                out = self.dir / "bad"
                result = self.run_docs(out, extra=env)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("ghc-internal-9.1401.0", result.stderr)
                self.assertFalse((self.dir / "capture-called").exists())
                self.assertFalse((self.src / "capture-called").exists())
                self.assertFalse(out.exists())

    def test_pinned_inventory_sha256_independent(self):
        if self.pinned is not None:
            self.assertEqual((len(self.pinned), self.pinned == sorted(set(self.pinned)), PANIC in self.pinned), (207, True, False))
            self.assertEqual(sha(("\n".join(self.pinned) + "\n").encode()), SHA256)
        raw = MODULES.read_bytes(); self.assertEqual(sha(raw), SHA256)
        self.assertTrue(raw.endswith(b"\n") and b"\r" not in raw)
        lines = raw.decode().splitlines()
        self.assertEqual((len(lines), lines == sorted(lines), PANIC in lines), (207, True, False))
        if self.pinned is not None: self.assertEqual(lines, self.pinned)
    def test_positive_cold_capture_exact_207_plus_panic(self):
        out = self.dir / "cold"; res = self.run_docs(out); self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(sorted(p.name for p in (out / "docs").glob("*.jstg.json")), sorted(n + ".jstg.json" for n in self.names))
        self.assertEqual(len(list((out / "docs").iterdir())), 207); self.assertTrue((out / (PANIC + ".jstg.json")).is_file())
        want = {f"docs/{n}.jstg.json" for n in self.names} | {PANIC + ".jstg.json"}
        self.assertEqual({str(p.relative_to(out)) for p in out.rglob("*.jstg.json")}, want)
        for p in sorted(out.rglob("*.jstg.json")): self.assertEqual(json.loads(p.read_text())["module"]["name"], p.name.removesuffix(".jstg.json"))
    def test_regression_no_stale_reuse_existing_out_untouched(self):
        out = self.dir / "stale"; (out / "docs").mkdir(parents=True)
        (out / "docs/keep.txt").write_text("sentinel\n"); (out / "docs/Old.jstg.json").write_text("{}\n")
        before = snap(out); res = self.run_docs(out)
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr); self.assertEqual(snap(out), before)
        fresh = self.dir / "fresh"; self.assertEqual(self.run_docs(fresh).returncode, 0)
        made = snap(fresh); res2 = self.run_docs(fresh)
        self.assertNotEqual(res2.returncode, 0, res2.stdout + res2.stderr); self.assertEqual(snap(fresh), made)
    def test_negative_incomplete_and_refusal_fail_closed(self):
        for mode in ("missing", "refuse"):
            with self.subTest(mode=mode):
                out = self.dir / f"neg-{mode}"; res = self.run_docs(out, mode)
                self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr); self.assertFalse(out.exists())
    def test_negative_missing_env_and_source_fail_closed(self):
        cases = [("unset-exe", {"GHC_JVM_EXE_GHC": None}), ("missing-exe", {"GHC_JVM_EXE_GHC": str(self.dir / "no-exe")}),
                 ("missing-libdir", {"GHC_JVM_GHC_LIBDIR": str(self.dir / "no-libdir")}), ("missing-src", {"GHC_PINNED_SRC": str(self.dir / "no-src")}),
                 ("bogus-sandbox", {"GHC_JVM_SANDBOX_PROFILE": str(self.dir / "no.sb")})]
        for label, extra in cases:
            with self.subTest(label=label):
                out = self.dir / f"neg-{label}"
                res = self.run_docs(out, drop=[k for k, v in extra.items() if v is None], extra={k: v for k, v in extra.items() if v is not None})
                self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr); self.assertFalse(out.exists())
if __name__ == "__main__": unittest.main()
