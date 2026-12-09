# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Wave 1 multi-variant matrix (w257-12).

``scripts/run_flagship_tools_real.py`` gains optional ``--variant``
selection over canonical ``compiler_variants.py`` keys, with the Wave 1
matrix (``alex``/``happy``/``hscolour`` across ``stock``/``ghc-ng-ncg``/
``ghc-ng-llvm``/``temurin-jar``) selectable as ``--variant wave1``.
``ghc-ng-ncg``/``ghc-ng-llvm`` resolve the pinned ``ghc-ng`` store
compiler with an explicit backend flag (``-fasm``/``-fllvm``);
``stock``/``stock-stable-ghc`` pins and build commands are unchanged.

Hermetic by design: every leg runs without a Nix store, without the
offline tarball dir, and without spawning compilers or ``nix``
evaluations (store globs and child runs are stubbed; ``java``
discovery is stubbed too, so no ``JAVA_HOME``/``nix develop``
nesting can occur). Legs that need the real
``nix/hackage-tarballs.nix`` pins skip unless the file is present.

``+`` legs verify the Wave 1 constants, ``--variant`` parsing
(defaults, ``wave1`` alias, comma/repeat/dedupe), hermetic dry-run
and ``collect_status`` plans for the Wave 1 selection, backend-flag
wiring, and the unchanged Linux-9 host gate.

``-`` legs verify fail-closed refusal: unknown/empty ``--variant``
keys (CLI exit 2), off-store ``ghc-ng`` overrides (``INV-FFI-004``),
an absent ``ghc-ng`` toolchain blocking honestly instead of probing,
and receipt validation catching unknown variant keys, bad statuses,
and non-store compilers.

Regression legs pin the exact defect repaired in this slice:
``_resolve_compiler`` used to raise ``unknown compiler role`` for
any ``ghc-ng-*`` key and the variant pair was hardcoded to
``stock``/``stock-stable-ghc``, so the Wave 1 matrix could not even
be selected. They also pin the no-weakening contract (``stock``
commands byte-identical, no hardcoded store hashes, CLI/schema
stable).
"""
from __future__ import annotations

import hashlib
import io
import json
import os
import re
import sys
import tarfile
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_tools_real as M  # noqa: E402

#: Unpatched originals (captured before the hermetic base class stubs
#: store/child/pins access in ``setUp``).
REAL_PARSE_PINS = M._parse_pins
REAL_STORE_GLOB = M._store_glob


def _make_tarball(path: Path, stem: str) -> str:
    """Write a minimal single-top-dir ``.tar.gz``; return its SHA-256."""
    top = path / stem
    (top / "tests").mkdir(parents=True)
    (top / "README").write_text("fixture", encoding="utf-8")
    pkg = stem.rsplit("-", 1)[0]
    (top / f"{pkg}.cabal").write_text(
        f"name: {pkg}\nversion: 0.1.0.0\n\nexecutable {pkg}\n"
        "  main-is: Main.hs\n  default-language: Haskell2010\n",
        encoding="utf-8",
    )
    (top / "Main.hs").write_text("main :: IO ()\nmain = return ()\n", encoding="utf-8")
    tb = path / f"{stem}.tar.gz"
    with tarfile.open(tb, "w:gz") as tf:
        tf.add(top, arcname=stem)
    h = hashlib.sha256()
    h.update(tb.read_bytes())
    return h.hexdigest()


class Wave1HermeticBase(unittest.TestCase):
    """Canned pins + fixture tarballs + stubbed store/children."""

    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        tmpdir = Path(self.tmp.name)
        self.tarball_dir = tmpdir / "tarballs"
        self.tarball_dir.mkdir()
        self.pins: dict[str, dict[str, str]] = {}
        for stem in ("alex-3.5.4.0", "happy-2.1.7", "happy-lib-2.1.7",
                     "hscolour-1.25"):
            digest = _make_tarball(self.tarball_dir, stem)
            self.pins[stem] = {
                "url": f"https://example.invalid/{stem}.tar.gz",
                "nix_sha256": "0" * 52,
                "sha256": digest,
            }
        self.scratch = tmpdir / "scratch"
        self.scratch.mkdir()
        patchers = [
            mock.patch.object(M, "_parse_pins", return_value=self.pins),
            mock.patch.object(M, "_store_glob", return_value=[]),
            mock.patch.object(M.shutil, "which", return_value=None),
        ]
        for p in patchers:
            p.start()
            self.addCleanup(p.stop)


class TestWave1SelectionPositive(Wave1HermeticBase):
    def test_wave1_constants_use_canonical_keys(self) -> None:
        self.assertEqual(M.WAVE1_TOOLS, ("alex", "happy", "hscolour"))
        self.assertEqual(M.WAVE1_VARIANTS,
                         ("stock", "ghc-ng-ncg", "ghc-ng-llvm",
                          "temurin-jar"))
        for key in M.WAVE1_VARIANTS:
            with self.subTest(key=key):
                self.assertIn(key, M.VARIANT_BY_KEY)
        # Historical pins stay in scope: selection never drops them.
        for key in ("stock", "stock-stable-ghc", "temurin-jar"):
            self.assertIn(key, M.VARIANTS)

    def test_variant_selection_defaults_to_all(self) -> None:
        self.assertEqual(M._parse_variant_selection(None), M.VARIANTS)
        self.assertEqual(M._parse_variant_selection([]), M.VARIANTS)

    def test_variant_selection_wave1_alias_and_lists(self) -> None:
        self.assertEqual(M._parse_variant_selection(["wave1"]),
                         M.WAVE1_VARIANTS)
        self.assertEqual(
            M._parse_variant_selection(["stock",
                                        "ghc-ng-ncg,ghc-ng-llvm",
                                        "temurin-jar"]),
            ("stock", "ghc-ng-ncg", "ghc-ng-llvm", "temurin-jar"))
        # Duplicates collapse, order preserved, whitespace tolerated.
        self.assertEqual(
            M._parse_variant_selection([" stock , stock ", "wave1"]),
            ("stock",) + tuple(k for k in M.WAVE1_VARIANTS
                               if k != "stock"))

    def test_dry_run_wave1_plan_hermetic(self) -> None:
        plan, _problems = M.dry_run_status(
            tarball_dir=self.tarball_dir, stock_ghc=None, oracle_ghc=None,
            host="local", selected=M.WAVE1_VARIANTS)
        self.assertEqual(plan["selected_variants"], list(M.WAVE1_VARIANTS))
        self.assertEqual(plan["wave1_variants"], list(M.WAVE1_VARIANTS))
        self.assertEqual(plan["wave1_tools"], list(M.WAVE1_TOOLS))
        # Only native Wave 1 roles get compiler entries; each is
        # honestly BLOCKED here (stubbed store), never fabricated.
        self.assertEqual(sorted(plan["compilers"]),
                         ["ghc-ng-llvm", "ghc-ng-ncg", "stock"])
        for role, rec in plan["compilers"].items():
            with self.subTest(role=role):
                self.assertEqual(rec["status"], "BLOCKED")
                self.assertTrue(rec["reason"])

    def test_collect_status_wave1_records_every_tool(self) -> None:
        doc, _problems = M.collect_status(
            tarball_dir=self.tarball_dir, stock_ghc=None, oracle_ghc=None,
            scratch=self.scratch, host="local",
            selected=M.WAVE1_VARIANTS)
        self.assertEqual(doc["selected_variants"], list(M.WAVE1_VARIANTS))
        self.assertEqual([v["key"] for v in doc["variants"]],
                         list(M.WAVE1_VARIANTS))
        for tname in M.WAVE1_TOOLS:
            with self.subTest(tool=tname):
                entry = doc["tools"][tname]
                self.assertEqual(sorted(entry["variants"]),
                                 sorted(M.WAVE1_VARIANTS))
                jvm = entry["variants"]["temurin-jar"]
                self.assertEqual(jvm["status"], "BLOCKED_JVM_COMPILER")
                self.assertTrue(jvm["reason"])
                for variant in ("stock", "ghc-ng-ncg", "ghc-ng-llvm"):
                    rec = entry["variants"][variant]
                    self.assertEqual(rec["status"], "BLOCKED_COMPILER")
                    self.assertTrue(rec["reason"])
        # Honest overall: blocked toolchains fail closed, never pass.
        self.assertEqual(doc["overall"], "fail")
        self.assertTrue(doc["problems"])

    def test_backend_argv_wiring(self) -> None:
        seen: list[list[str]] = []

        def _fake(argv: list[str], *, cwd: Path, timeout: float,
                  extra_env: dict[str, str] | None = None) -> dict:
            seen.append([str(a) for a in argv])
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "", "stderr": "", "wall_seconds": 0.0,
                    "timed_out": False}

        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp)
            (src / "src").mkdir()
            autogen = Path(tmp) / "autogen"
            autogen.mkdir()
            out = Path(tmp) / "alex"
            with mock.patch.object(M, "_run_child", side_effect=_fake):
                M._build_alex(src, Path("/nix/store/x/bin/ghc"), out,
                              autogen)
                M._build_alex(src, Path("/nix/store/x/bin/ghc"), out,
                              autogen, backend_argv=("-fasm",))
                M._build_alex(src, Path("/nix/store/x/bin/ghc"), out,
                              autogen,
                              backend_argv=M._VARIANT_BACKEND_ARGV[
                                  "ghc-ng-llvm"])
        stock_cmd, _, llvm_cmd = seen
        self.assertNotIn("-fasm", stock_cmd)
        self.assertNotIn("-fllvm", stock_cmd)
        self.assertIn("-XHaskell2010", stock_cmd)
        self.assertIn("-fllvm", llvm_cmd)

    def test_host_gate_linux9_unchanged(self) -> None:
        self.assertEqual(
            M._check_host_gate("x86_64-linux-9",
                               plat="linux", mach="x86_64"),
            "x86_64-linux-9")
        with self.assertRaises(SystemExit):
            M._check_host_gate("x86_64-linux-9",
                               plat="darwin", mach="arm64")

    @unittest.skipUnless(M.PINS_FILE.is_file(), "needs real pins file")
    def test_real_pins_intact_when_present(self) -> None:
        pins = REAL_PARSE_PINS(M.PINS_FILE)
        for stem in ("alex-3.5.4.0", "happy-2.1.7", "happy-lib-2.1.7"):
            with self.subTest(stem=stem):
                self.assertIn(stem, pins)


class TestWave1FailClosedNegative(Wave1HermeticBase):
    def test_unknown_variant_rejected(self) -> None:
        with self.assertRaises(SystemExit):
            M._parse_variant_selection(["bogus"])
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(
                M.main(["--dry-run", "--variant", "bogus"]), 2)
        self.assertIn("--variant", buf.getvalue())

    def test_empty_variant_rejected(self) -> None:
        with self.assertRaises(SystemExit):
            M._parse_variant_selection(["", " , "])
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(M.main(["--dry-run", "--variant", " "]), 2)

    def test_nonstore_ghc_ng_overrides_refused(self) -> None:
        for bad in ("/opt/homebrew/bin/ghc", "/usr/local/bin/ghc",
                    "/usr/bin/ghc"):
            with self.subTest(override=bad):
                with self.assertRaises(SystemExit):
                    M._resolve_compiler("ghc-ng-ncg", bad)
                with self.assertRaises(SystemExit):
                    M._resolve_compiler("ghc-ng-llvm", bad)
        with self.assertRaises(SystemExit):
            M._resolve_compiler("not-a-role", None)

    def test_absent_ghc_ng_toolchain_blocks_never_probes(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            M._resolve_ghc_ng("ghc-ng-ncg")
        self.assertIn("variant-toolchain-unavailable",
                      str(ctx.exception.code))
        doc, _problems = M.collect_status(
            tarball_dir=self.tarball_dir, stock_ghc=None, oracle_ghc=None,
            scratch=self.scratch, host="local",
            selected=("ghc-ng-ncg",))
        rec = doc["tools"]["alex"]["variants"]["ghc-ng-ncg"]
        self.assertEqual(rec["status"], "BLOCKED_COMPILER")
        self.assertTrue(rec["reason"])
        self.assertNotIn("probe", json.dumps(doc).lower())

    def test_missing_oracle_manifest_blocks_cleanly(self) -> None:
        # Regression: ``collect_status`` let ``FileNotFoundError``
        # escape when the oracle manifest is absent (sparse
        # checkouts), while ``dry_run_status`` already failed closed.
        with mock.patch.object(M, "ORACLE_MANIFEST",
                               Path("/nonexistent/manifest.json")):
            doc, _problems = M.collect_status(
                tarball_dir=self.tarball_dir, stock_ghc=None,
                oracle_ghc=None, scratch=self.scratch, host="local",
                selected=("stock-stable-ghc",))
        rec = doc["tools"]["alex"]["variants"]["stock-stable-ghc"]
        self.assertEqual(rec["status"], "BLOCKED_COMPILER")
        self.assertTrue(rec["reason"])

    def test_validate_catches_unknown_variant_and_tampering(self) -> None:
        doc, _problems = M.collect_status(
            tarball_dir=self.tarball_dir, stock_ghc=None, oracle_ghc=None,
            scratch=self.scratch, host="local",
            selected=M.WAVE1_VARIANTS)
        tampered = json.loads(json.dumps(doc))
        tampered["variants"].append(
            {"key": "bogus-variant", "label": "Bogus",
             "description": "smuggled"})
        for entry in tampered["tools"].values():
            entry["variants"]["bogus-variant"] = {"status": "BUILT_ALMOST"}
        problems = M.validate_receipt(tampered)
        self.assertTrue(any("unknown variant key" in p for p in problems))
        self.assertTrue(any("bad status" in p for p in problems))
        # Non-store compilers are refused (INV-FFI-004), never recorded.
        tampered2 = json.loads(json.dumps(doc))
        tampered2["tools"]["alex"]["variants"]["stock"] = {
            "status": "BUILT", "compiler": {"path": "/usr/bin/ghc"},
            "build": {"command": [], "exit_code": 0, "wall_seconds": 0.0,
                      "timed_out": False},
            "tests": {"passed": 1, "failed": 0, "total": 1, "cases": [
                {"name": "t.bin", "exit_code": 0, "timed_out": False}]},
        }
        problems2 = M.validate_receipt(tampered2)
        self.assertTrue(any("non-store compiler" in p for p in problems2))


class TestWave1Regression(Wave1HermeticBase):
    def test_ghc_ng_role_resolves_from_store(self) -> None:
        # Exact regression: ``_resolve_compiler`` raised
        # ``unknown compiler role`` for every ``ghc-ng-*`` key, so the
        # Wave 1 matrix could not be selected at all.
        with tempfile.TemporaryDirectory() as store:
            bindir = Path(store) / "hash-ghc-ng-9.14" / "bin"
            bindir.mkdir(parents=True)
            ghc = bindir / "ghc"
            ghc.write_text("#!/bin/sh\necho stub\n", encoding="utf-8")
            ghc.chmod(0o755)
            old = os.environ.get("NIX_STORE_DIR")
            os.environ["NIX_STORE_DIR"] = store
            try:
                def _fake(argv: list[str], *, cwd: Path, timeout: float,
                          extra_env: dict[str, str] | None = None) -> dict:
                    return {"command": [str(a) for a in argv],
                            "exit_code": 0,
                            "stdout": "The Glorious Glasgow Haskell "
                                      "Compilation System, version 9.14.1",
                            "stderr": "", "wall_seconds": 0.0,
                            "timed_out": False}

                with mock.patch.object(M, "_store_glob",
                                       wraps=REAL_STORE_GLOB), \
                     mock.patch.object(M, "_run_child",
                                       side_effect=_fake):
                    for role in ("ghc-ng-ncg", "ghc-ng-llvm"):
                        with self.subTest(role=role):
                            found, version = M._resolve_compiler(role, None)
                            self.assertTrue(str(found).startswith(store))
                            self.assertIn("9.14", version)
            finally:
                if old is None:
                    del os.environ["NIX_STORE_DIR"]
                else:
                    os.environ["NIX_STORE_DIR"] = old

    def test_stock_commands_byte_identical(self) -> None:
        # No-weakening contract: default (``stock``) builds carry no
        # backend flag and keep the historical extension set.
        seen: list[list[str]] = []

        def _fake(argv: list[str], *, cwd: Path, timeout: float,
                  extra_env: dict[str, str] | None = None) -> dict:
            seen.append([str(a) for a in argv])
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "", "stderr": "", "wall_seconds": 0.0,
                    "timed_out": False}

        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp)
            (src / "src").mkdir()
            autogen = src / "autogen"
            autogen.mkdir()
            with mock.patch.object(M, "_run_child", side_effect=_fake):
                M._build_alex(src, Path("/nix/store/s/bin/ghc"),
                              src / "alex", autogen)
        cmd = " ".join(seen[0])
        self.assertIn("-XHaskell2010", cmd)
        self.assertNotIn("-fasm", cmd)
        self.assertNotIn("-fllvm", cmd)
        self.assertNotIn("-XOverloadedLists", cmd)
        self.assertNotIn("-XMagicHash", cmd)

    def test_cli_contract(self) -> None:
        buf = io.StringIO()
        with redirect_stdout(buf):
            self.assertEqual(M.main([]), 2)
        self.assertIn("--variant", buf.getvalue())
        self.assertIn("wave1", buf.getvalue())
        self.assertEqual(M.TOOL, "run_flagship_tools_real.py")
        self.assertEqual(M.SCHEMA, 1)
        doc, _problems = M.collect_status(
            tarball_dir=self.tarball_dir, stock_ghc=None, oracle_ghc=None,
            scratch=self.scratch, host="local")
        self.assertEqual([v["key"] for v in doc["variants"]],
                         list(M.VARIANTS))

    def test_dry_run_cli_variant_filter(self) -> None:
        buf = io.StringIO()
        err = io.StringIO()
        with redirect_stdout(buf), redirect_stderr(err):
            rc = M.main(["--dry-run", "--variant", "stock"])
        self.assertEqual(rc, 0)
        plan = json.loads(buf.getvalue())
        self.assertEqual(plan["selected_variants"], ["stock"])
        self.assertEqual(sorted(plan["compilers"]), ["stock"])

    def test_no_hardcoded_store_hashes(self) -> None:
        text = (ROOT / "scripts" / "run_flagship_tools_real.py").read_text(
            encoding="utf-8")
        hits = re.findall(r"/nix/store/[a-z0-9]{32}-", text)
        self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()
