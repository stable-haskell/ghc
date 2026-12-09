#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Flagships Wave 2 preflight (w262-09).

``scripts/flagships_wave2_probe.py`` is the offline (no-network,
read-only) Nix-flake preflight for the Wave 2 flagship apps
(``cabal-install``, ``pandoc``, ``postgrest``, ``xmonad``, ``agda``,
``darcs``): it checks ``nix/hackage-tarballs.nix``, ``flake.nix``,
``flake.lock``, ``scripts/compiler_variants.py`` and
``docs/reports/flagship-apps-status.json``, enforces ``INV-FFI-004``
(C libs only from the pinned Nix flake -- Homebrew/ad-hoc prefixes
refused) and ``INV-TEST-004`` (``ready`` only when tarball pin +
compiler + all C deps verify; otherwise the honest
``missing-offline-tarball`` / ``missing-nix-c-lib`` /
``missing-compiler`` / ``refused-non-nix-path`` gap), and never
mutates ``docs/reports/flagship-apps-status.json``.

``+`` legs build fixture roots that fully verify (``ready``),
pin-parse variants, and check the real repository invariants.
``-`` legs verify fail-closed refusal: Homebrew provisioning,
missing tarball/C-lib/input, corrupt lock, unknown app/variant and
the status-file overwrite guard.  Regression legs pin the exact
defect class this slice closes: a probe that would report ``ready``
on a missing tarball, count a Homebrew path as provisioning, or
write through the status file.  No ``git log -S``; no network; no
build lock (the pure-Python probe needs no heavy job).
"""
from __future__ import annotations

import ast
import hashlib
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import flagships_wave2_probe as P  # noqa: E402

SCRIPT = ROOT / "scripts" / "flagships_wave2_probe.py"


def _fixture_root(tmp: str, *, tarball: bool = True,
                  flake_libs: str = "zlib sqlite libffi gmp ncurses",
                  homebrew: bool = False,
                  lock_text: str | None = None,
                  omit: str | None = None) -> Path:
    root = Path(tmp)
    (root / "nix").mkdir(parents=True, exist_ok=True)
    (root / "scripts").mkdir(parents=True, exist_ok=True)
    (root / "docs" / "reports").mkdir(parents=True, exist_ok=True)
    (root / "scripts" / "compiler_variants.py").write_text(
        (ROOT / "scripts" / "compiler_variants.py").read_text(
            encoding="utf-8"), encoding="utf-8")
    pin = ""
    if tarball:
        pin = ('  "pandoc-3.7.0.2" = fetchurl {\n'
               '    url = "https://hackage.haskell.org/package/'
               'pandoc-3.7.0.2/pandoc-3.7.0.2.tar.gz";\n'
               '    sha256 = "' + "0" * 52 + '";\n  };\n')
    (root / "nix" / "hackage-tarballs.nix").write_text(
        "{ fetchurl }:\n{\n" + pin + "}\n", encoding="utf-8")
    hb = ('\n    pandoc-zlib = "/opt/homebrew/opt/zlib";\n' if homebrew
          else "")
    (root / "flake.nix").write_text(
        '{ outputs = { pkgs }: { devShells = { default = pkgs.mkShell { '
        "packages = with pkgs; [ " + flake_libs + " ];" + hb +
        " }; }; }; }\n", encoding="utf-8")
    lock = lock_text if lock_text is not None else json.dumps({
        "nodes": {
            "nixpkgs": {"locked": {"rev": "abc123",
                                   "narHash": "sha256-x"}},
            "ghc-src": {"locked": {"rev": "def456"}},
            "root": {"inputs": {"nixpkgs": "nixpkgs"}},
        }, "root": "root", "version": 7})
    (root / "flake.lock").write_text(lock, encoding="utf-8")
    (root / "docs" / "reports" / "flagship-apps-status.json").write_text(
        json.dumps({"apps": [
            {"name": "pandoc", "version": "3.7.0.2",
             "status": "probed-pass"},
            {"name": "cabal-install", "version": "3.17.0.0",
             "status": "probed-pass"},
        ]}), encoding="utf-8")
    if omit:
        (root / omit).unlink(missing_ok=True)
    return root


def _run(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(SCRIPT), *args],
                          capture_output=True, text=True, timeout=60)


class TestPositive(unittest.TestCase):
    def test_fixture_fully_verified_app_is_ready(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp)
            report = P.build_preflight(root, ["pandoc"], "stock")
            [app] = report["apps"]
            self.assertEqual(app["status"], "ready")
            self.assertEqual(app["gaps"], [])
            self.assertTrue(app["tarball"]["pinned"])
            self.assertEqual(app["tarball"]["stem"], "pandoc-3.7.0.2")
            self.assertEqual(
                [c["status"] for c in app["required_c_libs"]],
                ["pinned-flake", "pinned-flake"])
            self.assertEqual(report["summary"]["ready"], 1)

    def test_pin_parse_roundtrip(self) -> None:
        pins = P.parse_tarball_pins(
            '"x-1.0" = fetchurl {\n url = "https://h/x-1.0.tar.gz";\n'
            ' sha256 = "abc";\n};\n')
        self.assertEqual(pins["x-1.0"]["sha256"], "abc")

    def test_real_repo_invariants_hold(self) -> None:
        report = P.build_preflight(ROOT, list(P.WAVE2_APPS), "stock")
        self.assertEqual(report["summary"]["total"], 6)
        self.assertEqual(report["schema"], 1)
        for app in report["apps"]:
            # INV-TEST-004: ready implies every leg verified.
            if app["status"] == "ready":
                self.assertTrue(app["tarball"]["pinned"])
                self.assertTrue(all(
                    c["status"] == "pinned-flake"
                    for c in app["required_c_libs"]))
                self.assertTrue(app["compiler"]["known"])
            else:
                self.assertIn(app["status"], app["gaps"])
            for lib in app["required_c_libs"]:
                self.assertNotEqual(lib["status"], "ready")

    def test_real_repo_xmonad_and_postgrest_not_ready_without_nix(self) -> None:
        report = P.build_preflight(
            ROOT, ["xmonad", "postgrest"], "temurin-jar")
        by_name = {a["name"]: a for a in report["apps"]}
        # X11 stack / libpq are not provisioned in the pinned flake.
        self.assertEqual(by_name["xmonad"]["status"],
                         "missing-offline-tarball")
        self.assertIn("missing-nix-c-lib", by_name["xmonad"]["gaps"])
        self.assertIn("libXext",
                      [c["lib"] for c in by_name["xmonad"]
                       ["required_c_libs"]])
        self.assertIn("missing-nix-c-lib", by_name["postgrest"]["gaps"])
        self.assertIn("libpq",
                      [c["lib"] for c in by_name["postgrest"]
                       ["required_c_libs"]])

    def test_cli_check_writes_json_out_without_mutating_status(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp)
            status_path = (root / "docs" / "reports" /
                           "flagship-apps-status.json")
            before = hashlib.sha256(status_path.read_bytes()).hexdigest()
            out = Path(tmp) / "preflight.json"
            proc = _run("--root", str(root), "--check", "--app", "pandoc",
                        "--variant", "stock", "--json-out", str(out))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(json.loads(out.read_text())["apps"][0]
                             ["status"], "ready")
            self.assertEqual(
                hashlib.sha256(status_path.read_bytes()).hexdigest(), before)

    def test_dry_run_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "should-not-exist.json"
            proc = _run("--dry-run", "--json-out", str(out),
                        "--app", "agda", "--variant", "graal-jar")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            plan = json.loads(proc.stdout)
            self.assertEqual(plan["mode"], "dry-run")
            self.assertEqual(plan["writes"], [])
            self.assertEqual(plan["apps"], ["agda"])
            self.assertFalse(out.exists())


class TestNegative(unittest.TestCase):
    def test_missing_tarball_is_honest_gap_not_crash(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, tarball=False)
            report = P.build_preflight(root, ["pandoc"], "stock")
            [app] = report["apps"]
            self.assertEqual(app["status"], "missing-offline-tarball")
            self.assertFalse(app["tarball"]["pinned"])

    def test_missing_c_lib_gap(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, flake_libs="zlib gmp")
            report = P.build_preflight(root, ["pandoc"], "stock")
            [app] = report["apps"]
            self.assertEqual(app["status"], "missing-nix-c-lib")
            self.assertIn("sqlite", app["gaps"] if False else
                          [c["lib"] for c in app["required_c_libs"]
                           if c["status"] == "missing-nix-c-lib"])

    def test_homebrew_provisioning_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, homebrew=True)
            report = P.build_preflight(root, ["pandoc"], "stock")
            [app] = report["apps"]
            self.assertEqual(app["status"], "refused-non-nix-path")
            self.assertIn("refused-non-nix-path", app["gaps"])

    def test_stock_libsodium_refused_for_vrf(self) -> None:
        evidence = {"flake.nix": "packages = [ libsodium ]; # vrf"}
        resolved = P.resolve_c_lib("libsodium-vrf", evidence, True)
        self.assertEqual(resolved["status"], "missing-nix-c-lib")
        self.assertIn("iohk-nix", resolved["detail"])

    def test_refused_prefix_line_without_assignment_is_not_provision(
            self) -> None:
        # Refusal declarations naming /opt/homebrew must not poison a
        # legitimately pinned lib (mirrors flagship-native-deps.nix).
        evidence = {"flake.nix": "zlib # never /opt/homebrew\nzlib = 1;"}
        resolved = P.resolve_c_lib("zlib", evidence, True)
        self.assertEqual(resolved["status"], "pinned-flake")

    def test_unknown_app_and_variant_fail_closed(self) -> None:
        proc = _run("--check", "--app", "not-an-app")
        self.assertEqual(proc.returncode, 2)
        proc = _run("--check", "--variant", "not-a-variant")
        self.assertEqual(proc.returncode, 2)

    def test_missing_input_and_corrupt_lock_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, omit="flake.nix")
            proc = _run("--root", str(root), "--check", "--app", "pandoc")
            self.assertEqual(proc.returncode, 2)
            self.assertIn("missing required input", proc.stderr)
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, lock_text="{not json")
            proc = _run("--root", str(root), "--check", "--app", "pandoc")
            self.assertEqual(proc.returncode, 2)

    def test_json_out_onto_status_file_refused(self) -> None:
        proc = _run("--check", "--json-out",
                    "docs/reports/flagship-apps-status.json")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("refusing to overwrite", proc.stderr)

    def test_strict_exits_1_when_not_ready(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, tarball=False)
            proc = _run("--root", str(root), "--check", "--strict",
                        "--app", "pandoc", "--variant", "stock")
            self.assertEqual(proc.returncode, 1)


class TestRegression(unittest.TestCase):
    def test_probe_exists_and_exports_contract(self) -> None:
        # Regression: before this slice the probe did not exist, so any
        # Wave 2 readiness claim was unverified prose (INV-TEST-004).
        self.assertTrue(SCRIPT.is_file())
        tree = ast.parse(SCRIPT.read_text(encoding="utf-8"))
        names = {n.name for n in ast.walk(tree)
                 if isinstance(n, (ast.FunctionDef,))}
        for needed in ("build_preflight", "resolve_c_lib",
                       "parse_tarball_pins", "main"):
            self.assertIn(needed, names)
        src = SCRIPT.read_text(encoding="utf-8")
        self.assertIn("INV-FFI-004", src)
        self.assertIn("INV-TEST-004", src)
        for app in P.WAVE2_APPS:
            self.assertIn(app, P.REQUIRED_C_LIBS)

    def test_ready_never_reported_on_missing_tarball_regression(
            self) -> None:
        # The exact fail-open this probe must never reintroduce:
        # pinned C libs + known compiler, but no tarball pin.
        with tempfile.TemporaryDirectory() as tmp:
            root = _fixture_root(tmp, tarball=False)
            [app] = P.build_preflight(root, ["pandoc"], "stock")["apps"]
            self.assertNotEqual(app["status"], "ready")
            self.assertEqual(app["status"], "missing-offline-tarball")

    def test_status_file_unchanged_by_real_check(self) -> None:
        status_path = ROOT / "docs" / "reports" / "flagship-apps-status.json"
        before = hashlib.sha256(status_path.read_bytes()).hexdigest()
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out.json"
            proc = _run("--check", "--json-out", str(out))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(out.is_file())
        self.assertEqual(
            hashlib.sha256(status_path.read_bytes()).hexdigest(), before)


if __name__ == "__main__":
    unittest.main()
