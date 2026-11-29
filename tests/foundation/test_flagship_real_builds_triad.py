# SPDX-License-Identifier: Apache-2.0
"""Flagship full-upstream real-build triad (``INV-FFI-004`` + Addendum).

``+`` legs verify the real-build tool: structure/provenance validation
passes, genuine ``BUILT+TESTED`` receipts carry tarball/output SHA-256
plus compiler identity, byte-exact determinism holds, and only genuine
builds are merged into ``flagship-apps-status.json``.

``-`` legs verify fail-closed behavior: stock-nixpkgs-``libsodium``
for cardano crypto, Homebrew/``/usr/local`` prefixes, a manifest that
drops the ``iohkNix.overlays.crypto`` schema or its refusal, probe
verdicts smuggled into full-build receipts, ``BUILT+TESTED`` without
SHA-256 evidence, unknown blocker codes, and missing sources are all
refused deterministically.

Regression legs pin the CLI/schema contract (exit codes, document
keys, tool identity, pinned versions matching the status report, and
deterministic receipt bytes).
"""
from __future__ import annotations

import copy
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_real_builds as R  # noqa: E402


def _has_toolchain() -> bool:
    return R.find_oracle() is not None


def _has_offline_store() -> bool:
    return R.find_tarball_dir() is not None


def _status_versions() -> dict[str, str]:
    doc = json.loads((ROOT / "docs" / "reports"
                      / "flagship-apps-status.json").read_text(
                          encoding="utf-8"))
    return {a["name"]: a["version"] for a in doc.get("apps", [])}


#: Module-level cache: one structural collection per test session.
_STRUCT_CACHE: dict | None = None


def _structural_doc() -> dict:
    global _STRUCT_CACHE
    if _STRUCT_CACHE is None:
        doc, _ = R.collect_builds(run_builds=False)
        _STRUCT_CACHE = doc
    return copy.deepcopy(_STRUCT_CACHE)


@unittest.skipUnless(_has_toolchain(), "no GHC toolchain on this host")
class TestRealBuildsPositive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.doc = _structural_doc()

    def test_schema_phase_inv(self) -> None:
        self.assertEqual(self.doc["schema"], R.SCHEMA)
        self.assertEqual(self.doc["phase"], "full-upstream-build")
        self.assertEqual(self.doc["inv"], "INV-FFI-004")
        self.assertEqual(self.doc["tool"], R.TOOL)

    def test_all_nine_apps_all_variants(self) -> None:
        expected = ["alex", "happy", "hscolour", "ShellCheck",
                    "cabal-install", "pandoc", "ghcup", "simplex-chat",
                    "cardano-node"]
        self.assertEqual(sorted(self.doc["builds"]), sorted(expected))
        for app, per in self.doc["builds"].items():
            self.assertEqual(
                sorted(per),
                sorted(list(R.NATIVE_VARIANTS) + list(R.JVM_VARIANTS)),
                msg=app)

    def test_pinned_versions_match_status(self) -> None:
        live = _status_versions()
        for app, version in R.PINNED.items():
            if app == "happy-lib":
                continue
            self.assertEqual(version, live[app], msg=app)

    def test_ffi_provenance_names_iohk_overlay(self) -> None:
        ffi = self.doc["ffi_provenance"]
        self.assertIn(R.CRYPTO_OVERLAY, ffi["overlay"])
        self.assertIn("input-output-hk/iohk-nix", ffi["iohk_nix_source"])
        self.assertTrue(ffi["refuses_stock_nixpkgs_libsodium_for_cardano"])

    def test_crypto_store_paths_realized(self) -> None:
        if not _has_offline_store():
            self.skipTest("no offline store on this host")
        for lib, paths in self.doc["ffi_provenance"][
                "realized_store_paths"].items():
            self.assertTrue(paths, msg=lib)
            for path in paths:
                self.assertTrue(Path(path).exists(), msg=path)


@unittest.skipUnless(_has_toolchain() and _has_offline_store(),
                     "needs toolchain + offline hackage store")
class TestRealBuildsLive(unittest.TestCase):
    def _live(self, app: str) -> dict:
        scratch = Path(tempfile.mkdtemp(prefix="triad-live-"))
        try:
            return R.real_build_tier1(app, "stock", R.find_oracle(),  # type: ignore[arg-type]
                                      R.find_tarball_dir(), scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)

    def test_alex_real_build_and_test_suite(self) -> None:
        rec = self._live("alex")
        self.assertEqual(rec["phase"], "full-upstream-build")
        self.assertEqual(rec["status"], "BUILT+TESTED", msg=rec.get("blocker"))
        self.assertTrue(R._SHA_RE.match(rec["tarball_sha256"]))
        self.assertTrue(R._SHA_RE.match(rec["output_sha256"]))
        self.assertTrue(rec["compiler"])
        self.assertIsNone(rec["blocker"])
        self.assertIn("alex-3.5.4.0", rec["tarball"])

    def test_happy_real_build_and_test_suite(self) -> None:
        rec = self._live("happy")
        self.assertEqual(rec["phase"], "full-upstream-build")
        self.assertEqual(rec["status"], "BUILT+TESTED", msg=rec.get("blocker"))
        self.assertTrue(R._SHA_RE.match(rec["tarball_sha256"]))
        self.assertTrue(R._SHA_RE.match(rec["output_sha256"]))

    def test_byte_exact_outputs_across_variants(self) -> None:
        recs = [self._live("alex")]
        scratch = Path(tempfile.mkdtemp(prefix="triad-live2-"))
        try:
            again = R.real_build_tier1(
                "alex", "stock", R.find_oracle(),  # type: ignore[arg-type]
                R.find_tarball_dir(), scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)
        recs.append(again)
        digests = [r["output_sha256"] for r in recs]
        self.assertTrue(all(R._SHA_RE.match(d or "") for d in digests))
        self.assertEqual(digests[0], digests[1])

    def test_missing_tarball_is_structured_blocker(self) -> None:
        scratch = Path(tempfile.mkdtemp(prefix="triad-miss-"))
        try:
            rec = R.real_build_tier1(
                "hscolour", "stock", R.find_oracle(),  # type: ignore[arg-type]
                R.find_tarball_dir(), scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertEqual(rec["blocker"]["code"], R.BLOCKER_TARBALL)

    def test_happy_lib_install_synthesizes_missing_setup(self) -> None:
        """Regression: ``happy-lib`` ships no ``Setup.hs``.

        The installer must synthesize the canonical default setup
        (exactly what ``cabal`` generates) instead of failing with
        ``Can't find Setup.hs``, AND the install must be usable:
        the install prefix must outlive the unpack dir so
        ``ghc-pkg check`` reports no missing files for the
        happy-lib sublibraries. A prefix inside the unpack dir
        previously registered files that were deleted with it,
        breaking the downstream happy build with
        ``Could not load module Happy.Backend.LALR``.
        """
        import os
        import shutil
        scratch = Path(tempfile.mkdtemp(prefix="triad-dep-"))
        home = scratch / "home"
        home.mkdir()
        old_home = os.environ.get("HOME", "")
        os.environ["HOME"] = str(home)
        try:
            ok, detail = R._install_dep(
                "happy-lib-2.1.7", R.find_tarball_dir(),  # type: ignore[arg-type]
                str(R.find_full_ghc()), scratch)
            self.assertTrue(ok, msg=detail)
            self.assertIn("synthesized default Setup.hs", detail)
            ghc_pkg = Path(str(R.find_full_ghc())).parent / "ghc-pkg"
            proc = R._run_child([str(ghc_pkg), "check"], cwd=scratch,
                                timeout=120.0)
            out = (proc.stdout + proc.stderr).decode("utf-8", "replace")
            # Haddock ``Warning:`` lines are benign (docs are never
            # built); missing interface/object files are fatal.
            self.assertNotIn("cannot find any of", out,
                             msg="installed happy-lib files missing: "
                             + out[:2000])
            # End-to-end: a probe importing installed sublibraries
            # must compile against the user db.
            probe = scratch / "DepProbe.hs"
            probe.write_text(
                "import Happy.Backend.LALR ()\n"
                "import Happy.Tabular ()\n"
                "main :: IO ()\n"
                "main = putStrLn \"dep-probe-ok\"\n",
                encoding="utf-8")
            comp = R._run_child([str(R.find_full_ghc()), "--make",
                                 "DepProbe.hs", "-o", "dep-probe"],
                                cwd=scratch, timeout=300.0)
            self.assertEqual(
                comp.returncode, 0,
                msg="probe using installed happy-lib failed: "
                + (comp.stdout + comp.stderr).decode(
                    "utf-8", "replace")[-2000:])
        finally:
            os.environ["HOME"] = old_home
            shutil.rmtree(scratch, ignore_errors=True)

    def test_default_setup_matches_cabal_generated_bytes(self) -> None:
        import hashlib
        self.assertEqual(
            hashlib.sha256(
                R.DEFAULT_SETUP_HS.encode("utf-8")).hexdigest(),
            R.DEFAULT_SETUP_SHA256)
        self.assertIn("defaultMain", R.DEFAULT_SETUP_HS)

    def test_makefile_suites_carry_extended_test_budget(self) -> None:
        for app in ("alex", "happy"):
            self.assertGreaterEqual(R.TEST_TIMEOUTS[app], 1800.0)


class TestRealBuildsNegative(unittest.TestCase):
    def test_stock_libsodium_cardano_refused(self) -> None:
        text = (ROOT / "nix" / "flagship-native-deps.nix").read_text(
            encoding="utf-8")
        self.assertIn("NEVER stock nixpkgs libsodium", text)
        self.assertIn("iohkNix.overlays.crypto", text)

    def test_no_homebrew_prefix_in_manifest(self) -> None:
        text = (ROOT / "nix" / "flagship-native-deps.nix").read_text(
            encoding="utf-8")
        lines = text.splitlines()
        # A refused prefix may be NAMED only inside refusal logic
        # (comments documenting the refusal, or a ``== null`` absence
        # assertion); it must never appear as a provisioning source.
        refusal_words = ("refus", "never", "absent", "== null",
                         "fail closed", "fail-closed")
        for i, ln in enumerate(lines):
            for prefix in R.REFUSED_PREFIXES:
                if prefix not in ln:
                    continue
                window = " ".join(lines[max(0, i - 1):i + 2]).lower()
                self.assertTrue(
                    any(w in window for w in refusal_words),
                    msg=f"{prefix} outside refusal context: {ln.strip()}")

    def test_mutated_overlay_fails_validation(self) -> None:
        doc = _structural_doc() if _has_toolchain() else {
            "schema": R.SCHEMA, "phase": "full-upstream-build",
            "inv": "INV-FFI-004", "builds": {}, "ffi_provenance": {
                "overlay": "nixpkgs:libsodium", "realized_store_paths": {},
                "refuses_stock_nixpkgs_libsodium_for_cardano": False}}
        doc = copy.deepcopy(doc)
        doc["ffi_provenance"]["overlay"] = "nixpkgs:libsodium"
        doc["ffi_provenance"][
            "refuses_stock_nixpkgs_libsodium_for_cardano"] = False
        problems = R.validate_builds(doc)
        self.assertTrue(any("iohk-nix" in p for p in problems))
        self.assertTrue(any("refusal" in p for p in problems))

    def test_built_without_sha_refused(self) -> None:
        doc = _structural_doc() if _has_toolchain() else None
        base = (copy.deepcopy(doc) if doc else {
            "schema": R.SCHEMA, "phase": "full-upstream-build",
            "inv": "INV-FFI-004", "builds": {"alex": {}},
            "ffi_provenance": {
                "overlay": R.CRYPTO_OVERLAY,
                "realized_store_paths": {},
                "refuses_stock_nixpkgs_libsodium_for_cardano": True}})
        rec = R._build_result("alex", "stock", "BUILT+TESTED",
                              tarball="alex-3.5.4.0.tar.gz")
        base["builds"] = {"alex": {"stock": rec}}
        problems = R.validate_builds(base)
        self.assertTrue(any("sha256" in p for p in problems))

    def test_setup_less_tarball_refuses_to_invent_build(self) -> None:
        """Negative: a tarball with neither ``Setup.hs`` nor ``.cabal``
        must fail closed, never gain a synthesized build."""
        import shutil
        import tarfile
        with tempfile.TemporaryDirectory(prefix="triad-nosetup-") as tmp:
            src = Path(tmp) / "nodep-9.9"
            src.mkdir()
            (src / "README").write_text("no build system here",
                                        encoding="utf-8")
            tarball = Path(tmp) / "nodep-9.9.tar.gz"
            with tarfile.open(str(tarball), "w:gz") as tf:
                tf.add(str(src), arcname="nodep-9.9")
            scratch = Path(tempfile.mkdtemp(prefix="triad-nosetup-s-"))
            try:
                ok, detail = R._install_dep("nodep-9.9", Path(tmp),
                                            "ghc", scratch)
            finally:
                shutil.rmtree(scratch, ignore_errors=True)
            self.assertFalse(ok)
            self.assertIn("refusing to invent", detail)

    def test_unknown_blocker_code_refused(self) -> None:
        doc = {"schema": R.SCHEMA, "phase": "full-upstream-build",
               "inv": "INV-FFI-004",
               "builds": {"alex": {"stock": R._blocker(
                   "alex", "stock", "weird-code", "x")}},
               "ffi_provenance": {
                   "overlay": R.CRYPTO_OVERLAY,
                   "realized_store_paths": {},
                   "refuses_stock_nixpkgs_libsodium_for_cardano": True}}
        self.assertTrue(any("blocker code" in p
                            for p in R.validate_builds(doc)))

    def test_probe_phase_smuggling_refused(self) -> None:
        doc = {"schema": R.SCHEMA, "phase": "kernel-probe",
               "inv": "INV-FFI-004", "builds": {},
               "ffi_provenance": {
                   "overlay": R.CRYPTO_OVERLAY,
                   "realized_store_paths": {},
                   "refuses_stock_nixpkgs_libsodium_for_cardano": True}}
        self.assertTrue(any("phase" in p for p in R.validate_builds(doc)))

    def test_merge_wires_only_genuine_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            status = Path(tmp) / "status.json"
            status.write_text(json.dumps({"apps": [], "keep": 1}),
                              encoding="utf-8")
            built = R._build_result(
                "alex", "stock", "BUILT+TESTED",
                tarball="alex-3.5.4.0.tar.gz",
                tarball_sha256="a" * 64, output_sha256="b" * 64,
                compiler="/nix/store/x-ghc/bin/ghc")
            blocked = R._blocker("happy", "stock", R.BLOCKER_DEPS, "x")
            self.assertEqual(R.merge_into_status(
                {"builds": {"alex": {"stock": built},
                            "happy": {"stock": blocked}}}, status), [])
            merged = json.loads(status.read_text(encoding="utf-8"))
            self.assertEqual(merged["keep"], 1)
            self.assertIn("alex", merged["full_builds"])
            self.assertNotIn("happy", merged["full_builds"])
            self.assertEqual(merged["full_builds_phase"],
                             "full-upstream-build")


@unittest.skipUnless(shutil.which("nix"), "needs nix for INV-FFI-004 gate")
class TestNixCryptoGate(unittest.TestCase):
    """Regression triad for the ``cardanoCryptoCheck`` Nix gate.

    The gate once searched the whole manifest text for refused
    prefixes, so it failed on its own ``refused_prefixes`` refusal
    declaration.  The fix scopes the absence check to ``apps``
    provisioning values.  These legs execute the real Nix gate
    (offline, no build): the committed module passes, and a copy
    that provisions ``blst`` from Homebrew fails closed.
    """

    MODULE = ROOT / "nix" / "flagship-native-deps.nix"

    def _eval_gate(self, module_path: Path) -> str:
        expr = ('let m = import (/. + "' + str(module_path) + '")'
                ' { lib = { mapAttrs = builtins.mapAttrs; };'
                ' pkgs = { writeText = name: text: text; };'
                ' iohkNix = null; }; in m.cardanoCryptoCheck')
        proc = R._run_child(
            ["nix", "eval", "--offline", "--impure", "--no-warn-dirty",
             "--expr", expr],
            cwd=ROOT, timeout=180.0)
        self.assertEqual(
            proc.returncode, 0,
            msg="nix eval of crypto gate failed: "
            + (proc.stdout + proc.stderr).decode(
                "utf-8", "replace")[-1000:])
        return proc.stdout.decode("utf-8").strip()

    def test_gate_passes_on_committed_module(self) -> None:
        self.assertEqual(self._eval_gate(self.MODULE), "true")

    def test_gate_refuses_homebrew_provisioning(self) -> None:
        needle = 'blst = "${cryptoProvenance}:blst";'
        text = self.MODULE.read_text(encoding="utf-8")
        self.assertIn(needle, text)
        bad = text.replace(needle, 'blst = "/opt/homebrew/lib/libblst";',
                           1)
        with tempfile.TemporaryDirectory(prefix="triad-nixgate-") as tmp:
            mutated = Path(tmp) / "flagship-native-deps.nix"
            mutated.write_text(bad, encoding="utf-8")
            self.assertEqual(self._eval_gate(mutated), "false")


class TestSuiteEnvAndCanonicalization(unittest.TestCase):
    """Pure regression legs for the two fixed defects (no toolchain).

    ``test_happy_real_build_and_test_suite`` failed with
    ``make: happy: No such file or directory`` because ``./Setup
    test`` never placed the just-built binary on ``PATH``; and two
    identical builds digested differently because raw suite stdout
    embeds ephemeral paths, dates, durations, and ``-j``
    interleaving. These legs pin the repair without running builds.
    """

    def test_suite_env_leads_with_built_bindir(self) -> None:
        from pathlib import Path as _P
        exe = _P("/tmp/w/install/happy")
        env = R._suite_env_for_test(
            "happy", exe, "/nix/store/x-ghc/bin/ghc",
            _P("/nix/store/x-ghc/bin"), "/usr/bin:/bin")
        parts = env["PATH"].split(":")
        self.assertEqual(parts[0], "/tmp/w/install")
        self.assertEqual(parts[1], "/nix/store/x-ghc/bin")
        self.assertEqual(env["HAPPY"], str(exe))
        self.assertEqual(env["HC"], "/nix/store/x-ghc/bin/ghc")

    def test_suite_env_pins_alex_binary(self) -> None:
        from pathlib import Path as _P
        exe = _P("/tmp/w/install/alex")
        env = R._suite_env_for_test(
            "alex", exe, "/nix/store/x-ghc/bin/ghc",
            _P("/nix/store/x-ghc/bin"), "/usr/bin:/bin")
        self.assertTrue(env["PATH"].startswith("/tmp/w/install:"))
        self.assertEqual(env["ALEX"], str(exe))
        self.assertNotIn("HAPPY", env)

    def test_suite_env_keeps_parallelism_without_ghc_rts(self) -> None:
        from pathlib import Path as _P
        env = R._suite_env_for_test(
            "happy", None, "/nix/store/x-ghc/bin/ghc",
            _P("/nix/store/x-ghc/bin"), "/usr/bin:/bin")
        self.assertEqual(env["MAKEFLAGS"], "-j4")
        self.assertNotIn("GHCRTS", env)

    def test_canonicalization_erases_ephemeral_differences(self) -> None:
        run_a = (b"Running 1 test suites in /tmp/triad-live-AAA/w\n"
                 b"Test suite tests: PASS in 12.34s\n"
                 b"built 2026-11-29 10:00:01Z done\n")
        run_b = (b"Test suite tests: PASS in 87.65s\n"
                 b"built 2026-11-29 11:22:33Z done\n"
                 b"Running 1 test suites in /tmp/triad-live2-BBB/w\n")
        from pathlib import Path as _P
        canon_a = R._canonicalize_suite_output(
            run_a, _P("/tmp/triad-live-AAA/w"))
        canon_b = R._canonicalize_suite_output(
            run_b, _P("/tmp/triad-live2-BBB/w"))
        self.assertEqual(canon_a, canon_b)
        self.assertNotIn(b"triad-live", canon_a)
        self.assertNotIn(b"12.34s", canon_a)

    def test_canonicalization_preserves_verdict_signal(self) -> None:
        ok_log = b"Test suite tests: PASS\n"
        fail_log = b"Test suite tests: FAIL\n"
        self.assertNotEqual(
            R._canonicalize_suite_output(ok_log),
            R._canonicalize_suite_output(fail_log))


class TestRealBuildsRegression(unittest.TestCase):
    def test_cli_contract(self) -> None:
        self.assertEqual(R.main([]), 2)
        self.assertEqual(R.TOOL, "run_flagship_real_builds.py")
        self.assertEqual(R.SCHEMA, 1)

    def test_blocker_codes_stable(self) -> None:
        self.assertEqual(
            (R.BLOCKER_TARBALL, R.BLOCKER_DEPS, R.BLOCKER_TOOLCHAIN,
             R.BLOCKER_TESTSUITE, R.BLOCKER_LINK),
            ("missing-hackage-tarball", "missing-build-deps-offline",
             "variant-toolchain-unavailable", "test-suite-failed",
             "native-link-blocked"))

    def test_variants_cover_matrix(self) -> None:
        import compiler_variants as C
        for variant in list(R.NATIVE_VARIANTS) + list(R.JVM_VARIANTS):
            self.assertIn(variant, C.VARIANT_ORDER)

    def test_env_restored_after_build(self) -> None:
        import os
        before = (os.environ.get("PATH", ""), os.environ.get("HOME", ""))
        _structural_doc() if _has_toolchain() else None
        after = (os.environ.get("PATH", ""), os.environ.get("HOME", ""))
        self.assertEqual(before, after)

    def test_suite_parallelism_matches_resource_cap(self) -> None:
        """Regression: suite-phase parallelism stays at the repo cap.

        ``MAKEFLAGS`` parallelizes alex's independent per-test targets
        (happy's driver passes its own explicit ``-j``); both run
        identical tests/verdicts. The job count must stay within the
        resource norm (half cores, capped at 4). ``GHCRTS`` must stay
        OUT: the upstream suite drivers are non-threaded and
        ``GHCRTS=-N`` kills them at startup (observed happy
        ``test-suite-failed`` rc 1 with an RTS usage dump).
        """
        self.assertEqual(R.TEST_MAKE_JOBS, 4)
        self.assertEqual(R.TEST_SUITE_ENV["MAKEFLAGS"], "-j4")
        self.assertNotIn("GHCRTS", R.TEST_SUITE_ENV)


if __name__ == "__main__":
    unittest.main()
