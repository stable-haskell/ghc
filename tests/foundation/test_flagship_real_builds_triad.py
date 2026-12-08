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
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_real_builds as R  # noqa: E402
import ghc_jvm as G  # noqa: E402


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
        old_home = os.environ.get("HOME")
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
            if old_home is None:
                os.environ.pop("HOME", None)
            else:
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

    def test_merge_adds_variant_preserves_sibling(self) -> None:
        """Regression: adding ``stock-stable-ghc`` keeps ``stock``.

        A run that genuinely builds only the ``stock-stable-ghc``
        variant for ``alex`` must merge per variant
        (``full_builds[app][variant]``): the previously recorded
        verified ``stock`` entry is preserved byte-for-byte and the
        new ``stock-stable-ghc`` entry is added. The old whole-app
        overwrite (``full[app] = built``) wiped ``stock`` here.
        """
        with tempfile.TemporaryDirectory() as tmp:
            status = Path(tmp) / "status.json"
            old_stock = R._build_result(
                "alex", "stock", "BUILT+TESTED",
                tarball="alex-3.5.4.0.tar.gz",
                tarball_sha256="a" * 64, output_sha256="b" * 64,
                compiler="/nix/store/x-ghc/bin/ghc")
            status.write_text(json.dumps(
                {"apps": [],
                 "full_builds": {"alex": {"stock": old_stock}}}),
                encoding="utf-8")
            new_stable = R._build_result(
                "alex", "stock-stable-ghc", "BUILT+TESTED",
                tarball="alex-3.5.4.0.tar.gz",
                tarball_sha256="c" * 64, output_sha256="d" * 64,
                compiler="/Users/x/.ghcup/ghc/x/bin/ghc")
            self.assertEqual(R.merge_into_status(
                {"builds": {"alex": {"stock-stable-ghc": new_stable}}},
                status), [])
            merged = json.loads(status.read_text(encoding="utf-8"))
            self.assertEqual(merged["full_builds"]["alex"]["stock"],
                             old_stock)
            self.assertEqual(
                merged["full_builds"]["alex"]["stock-stable-ghc"],
                new_stable)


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


class TestAppFilterAndDiscovery(unittest.TestCase):
    """Regression legs for ``--app``, source discovery, merge safety.

    Pure (temporary directories + the committed ``nix/`` manifest):
    no toolchain or store needed.
    """

    def test_parse_apps_defaults_all(self) -> None:
        for spec in (None, "", "all"):
            self.assertEqual(R.parse_apps(spec), R.ALL_APPS)

    def test_parse_apps_subset_dedup_order(self) -> None:
        self.assertEqual(R.parse_apps("happy,alex,happy"),
                         ["happy", "alex"])

    def test_parse_apps_unknown_raises(self) -> None:
        with self.assertRaises(ValueError):
            R.parse_apps("alex,nope")

    def test_cli_help_lists_app(self) -> None:
        self.assertIn("--app", R._cli_parser().format_help())

    def test_nix_pin_status(self) -> None:
        self.assertTrue(R.nix_pin_present("alex-3.5.4.0"))
        self.assertTrue(R.nix_pin_present("happy-2.1.7"))
        self.assertFalse(R.nix_pin_present("hscolour-1.25"))
        self.assertFalse(R.nix_pin_present("no-such-pkg-0.0"))

    def test_resolve_scans_every_store_dir(self) -> None:
        import tarfile
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "first-store"
            second = Path(tmp) / "second-store"
            first.mkdir()
            second.mkdir()
            src = Path(tmp) / "alex-3.5.4.0"
            src.mkdir()
            (src / "Main.hs").write_text("module Main where\n",
                                         encoding="utf-8")
            tarball = second / "alex-3.5.4.0.tar.gz"
            with tarfile.open(str(tarball), "w:gz") as tf:
                tf.add(str(src), arcname="alex-3.5.4.0")
            # Only the SECOND dir holds the tarball: discovery must
            # scan past the first instead of stopping early.
            rec = R.resolve_app_source("alex", "3.5.4.0",
                                       tarball_dirs=[first, second])
            self.assertEqual(rec["kind"], "tarball")
            self.assertEqual(rec["path"], str(tarball))

    def test_resolve_missing_names_checked_and_pin(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "empty-store"
            empty.mkdir()
            rec = R.resolve_app_source("hscolour", "1.25",
                                       tarball_dirs=[empty])
            self.assertEqual(rec["kind"], "missing")
            self.assertIn(str(empty), rec["checked"])
            self.assertFalse(rec["nix_pin"])

    def test_jvm_program_sources_excludes_setup_and_tests(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "pkg-1.0"
            (src / "src").mkdir(parents=True)
            (src / "tests").mkdir(parents=True)
            main = src / "src" / "Main.hs"
            main.write_text("module Main where\n", encoding="utf-8")
            (src / "Setup.hs").write_text("import Distribution.Simple\n",
                                          encoding="utf-8")
            (src / "tests" / "Test.hs").write_text("module Test where\n",
                                                   encoding="utf-8")
            units = R._jvm_program_sources(src)
            self.assertEqual(units, [main])

    def test_stock_variant_uses_setup_capable_ghc(self) -> None:
        """Regression: ``stock`` is the Setup-capable GHC from nix/PATH.

        The pinned oracle bindir ships ``ghc`` only, so ``Setup
        configure`` (which needs ``ghc-pkg``) cannot run under it;
        ``stock`` must resolve to a compiler with ``ghc-pkg``
        beside it. Fails closed when no such GHC exists.
        """
        comp, _note = R.compiler_for_variant("stock")
        if comp is None:
            self.skipTest("no Setup-capable stock GHC on this host")
        self.assertTrue(
            (comp.parent / "ghc-pkg").exists(),
            msg=f"{comp} has no ghc-pkg beside it")

    def test_merge_subset_preserves_other_apps(self) -> None:
        """Regression: an ``--app`` subset never wipes other receipts.

        Merging a run that only covered ``alex`` (blocked) must keep
        a previously recorded ``happy`` genuine build and must drop
        a stale ``alex`` entry.
        """
        with tempfile.TemporaryDirectory() as tmp:
            status = Path(tmp) / "status.json"
            old_built = R._build_result(
                "happy", "stock", "BUILT+TESTED",
                tarball="happy-2.1.7.tar.gz",
                tarball_sha256="a" * 64, output_sha256="b" * 64,
                compiler="/nix/store/x-ghc/bin/ghc")
            stale = R._build_result(
                "alex", "stock", "BUILT+TESTED",
                tarball="alex-3.5.4.0.tar.gz",
                tarball_sha256="c" * 64, output_sha256="d" * 64,
                compiler="/nix/store/x-ghc/bin/ghc")
            status.write_text(json.dumps(
                {"apps": [], "full_builds": {"happy": {"stock": old_built},
                                             "alex": {"stock": stale}}}),
                encoding="utf-8")
            blocked = R._blocker("alex", "stock", R.BLOCKER_DEPS, "x")
            self.assertEqual(R.merge_into_status(
                {"builds": {"alex": {"stock": blocked}}}, status), [])
            merged = json.loads(status.read_text(encoding="utf-8"))
            self.assertEqual(merged["full_builds"]["happy"]["stock"],
                             old_built)
            self.assertNotIn("alex", merged["full_builds"])

    def test_validate_accepts_app_subset(self) -> None:
        """Regression: ``--app`` receipts validate as a subset."""
        rec = R._build_result(
            "alex", "stock", "BUILT+TESTED",
            tarball="alex-3.5.4.0.tar.gz",
            tarball_sha256="a" * 64, output_sha256="b" * 64,
            compiler="/nix/store/x-ghc/bin/ghc")
        doc = {"schema": R.SCHEMA, "phase": "full-upstream-build",
               "inv": "INV-FFI-004",
               "builds": {"alex": {
                   "stock": rec,
                   "stock-stable-ghc": R._blocker(
                       "alex", "stock-stable-ghc",
                       R.BLOCKER_TOOLCHAIN, "x"),
                   "ghc-ng-ncg": R._blocker(
                       "alex", "ghc-ng-ncg", R.BLOCKER_TOOLCHAIN, "x"),
                   "temurin-jar": R._blocker(
                       "alex", "temurin-jar", R.BLOCKER_TOOLCHAIN, "x"),
                   "graal-jar": R._blocker(
                       "alex", "graal-jar", R.BLOCKER_TOOLCHAIN, "x")}},
               "ffi_provenance": {
                   "overlay": R.CRYPTO_OVERLAY,
                   "realized_store_paths": {},
                   "refuses_stock_nixpkgs_libsodium_for_cardano": True}}
        problems = [p for p in R.validate_builds(doc)
                    if "subset" in p or "empty" in p]
        self.assertEqual(problems, [])

    def test_validate_rejects_unknown_app(self) -> None:
        doc = {"schema": R.SCHEMA, "phase": "full-upstream-build",
               "inv": "INV-FFI-004",
               "builds": {"nope": {}},
               "ffi_provenance": {
                   "overlay": R.CRYPTO_OVERLAY,
                   "realized_store_paths": {},
                   "refuses_stock_nixpkgs_libsodium_for_cardano": True}}
        self.assertTrue(any("subset" in p for p in R.validate_builds(doc)))

    def test_main_unknown_app_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit) as ctx:
                R.main(["--check", "--app", "nope",
                        "--json", str(Path(tmp) / "r.json"),
                        "--status", str(Path(tmp) / "s.json")])
            self.assertEqual(ctx.exception.code, 2)

    def test_graal_jar_stays_toolchain_blocked(self) -> None:
        """Negative: ``graal-jar`` never builds (no GraalVM here)."""
        scratch = Path(tempfile.mkdtemp(prefix="triad-graal-"))
        try:
            rec = R.real_build_tier1(
                "alex", "graal-jar", Path("/nonexistent-ghc"),
                None, scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertEqual(rec["blocker"]["code"], R.BLOCKER_TOOLCHAIN)
        self.assertIn("GraalVM", rec["blocker"]["detail"])

    def test_jvm_launch_failure_blocks_without_crash(self) -> None:
        """Negative: an unusable backend path fails closed, no crash.

        A synthesized minimal tarball plus a nonexistent operation
        path must yield ``BLOCKED`` (real launch error in the
        detail), never an exception and never a pass.
        """
        import tarfile
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "alex-3.5.4.0"
            src.mkdir()
            (src / "Main.hs").write_text("module Main where\n",
                                         encoding="utf-8")
            tarball = Path(tmp) / "alex-3.5.4.0.tar.gz"
            with tarfile.open(str(tarball), "w:gz") as tf:
                tf.add(str(src), arcname="alex-3.5.4.0")
            scratch = Path(tempfile.mkdtemp(prefix="triad-jvmbad-"))
            try:
                rec = R.real_build_tier1_jvm(
                    "alex", "3.5.4.0", "temurin-jar", tarball,
                    scratch, {"ok": True, "operation": "/nonexistent/"
                              "ghc_jvm.py", "java_version": "",
                              "java": "", "detail": "absent"})
            finally:
                import shutil
                shutil.rmtree(scratch, ignore_errors=True)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertEqual(rec["phase"], "full-upstream-build")
        self.assertTrue(rec["blocker"]["detail"])


@unittest.skipUnless(_has_toolchain() and _has_offline_store(),
                     "needs toolchain + offline hackage store")
class TestRealBuildsJvmAndHscolour(unittest.TestCase):
    """Live ``+``/``-`` legs for the new tier-1 coverage.

    ``stock`` on ``alex``/``happy`` exercises the Setup-capable GHC
    from nix/PATH; ``temurin-jar`` runs the real ``ghc_jvm.py``
    backend pipeline (genuine verdict either way, never a stub);
    ``hscolour`` stays honestly ``BLOCKED`` on both (no offline
    tarball, no nix pin).
    """

    def _live(self, app: str, variant: str) -> dict:
        scratch = Path(tempfile.mkdtemp(prefix="triad-jvm-"))
        try:
            return R.real_build_tier1(
                app, variant, R.find_oracle(),  # type: ignore[arg-type]
                R.find_tarball_dir(), scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)

    def test_stock_alex_is_genuine_native_build(self) -> None:
        rec = self._live("alex", "stock")
        self.assertEqual(rec["status"], "BUILT+TESTED", msg=rec.get("blocker"))
        self.assertTrue((Path(rec["compiler"]).parent / "ghc-pkg").exists())

    def test_temurin_jar_alex_runs_real_pipeline(self) -> None:
        """Positive-or-honest: the real backend verdict for alex.

        Either the genuine pipeline built and ran the jar
        (``BUILT+TESTED`` with SHAs + ``ghc_jvm.py`` identity) or it
        refused with real tool output in the detail. Both are live
        results of the real toolchain; a stub pass would fail here.
        """
        rec = self._live("alex", "temurin-jar")
        self.assertEqual(rec["phase"], "full-upstream-build")
        self.assertIn("ghc_jvm", rec["compiler"])
        if rec["status"] == "BUILT+TESTED":
            self.assertTrue(R._SHA_RE.match(rec["tarball_sha256"]))
            self.assertTrue(R._SHA_RE.match(rec["output_sha256"]))
            self.assertIsNone(rec["blocker"])
        else:
            self.assertEqual(rec["status"], "BLOCKED")
            self.assertIn(rec["blocker"]["code"],
                          (R.BLOCKER_DEPS, R.BLOCKER_TARBALL,
                           R.BLOCKER_TOOLCHAIN, R.BLOCKER_TESTSUITE,
                           R.BLOCKER_LINK))
            self.assertTrue(rec["blocker"]["detail"].strip())

    def test_hscolour_blocked_on_stock_and_jvm(self) -> None:
        """Negative: ``hscolour`` is unbuildable offline, both paths.

        No tarball in any realized store dir and no pin in
        ``nix/hackage-tarballs.nix``: the receipts must stay
        ``missing-hackage-tarball`` and name where the tool looked.
        """
        for variant in ("stock", "temurin-jar"):
            with self.subTest(variant=variant):
                rec = self._live("hscolour", variant)
                self.assertEqual(rec["status"], "BLOCKED")
                self.assertEqual(rec["blocker"]["code"],
                                 R.BLOCKER_TARBALL)
                self.assertIn("nix pin: absent",
                              rec["blocker"]["detail"])

    def test_jvm_toolchain_status_shape(self) -> None:
        """Regression: the toolchain verdict is real evidence.

        Either the toolchain verifies (paths exist on disk, version
        line is real ``java -version`` output) or it honestly
        reports the missing piece — never an empty claim.
        """
        scratch = Path(tempfile.mkdtemp(prefix="triad-jvmstat-"))
        try:
            status = R.jvm_toolchain_status(scratch, refresh=True)
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)
        self.assertNotIn("phase", status)
        if status["ok"]:
            self.assertTrue(Path(status["java"]).exists())
            self.assertTrue(Path(status["operation"]).exists())
            self.assertTrue(status["java_version"].strip())
            self.assertIn("ghc_jvm", status["detail"])
        else:
            self.assertTrue(status["detail"].strip())


class TestRealBuildsReceiptRunTriad(unittest.TestCase):
    """``+`` / ``-`` / regression for the 4-app receipt run (this slice).

    The commanded ``--check --app alex,happy,hscolour,ShellCheck
    --json docs/reports/flagship-real-builds-receipt.json`` run writes
    a subset receipt that is ingested only via ``validate_builds`` +
    ``merge_into_status`` (genuine ``BUILT+TESTED`` only). ``hscolour``
    / ``ShellCheck`` have no offline source, so their honest record is
    ``BLOCKED``/``missing-hackage-tarball`` — a fabricated pass for
    either must fail closed here.
    """

    COMMANDED_APPS = ["alex", "happy", "hscolour", "ShellCheck"]
    RECEIPT = ROOT / "docs" / "reports" / "flagship-real-builds-receipt.json"

    def _subset_doc(self) -> dict:
        """Synthetic commanded-subset doc: one genuine build, rest honest."""
        genuine = R._build_result(
            "alex", "stock", "BUILT+TESTED",
            tarball="alex-3.5.4.0.tar.gz",
            tarball_sha256="a" * 64, output_sha256="b" * 64,
            compiler="/nix/store/x-ghc/bin/ghc")
        builds: dict[str, dict[str, dict]] = {}
        for app in self.COMMANDED_APPS:
            builds[app] = {}
            for variant in list(R.NATIVE_VARIANTS) + list(R.JVM_VARIANTS):
                if app == "alex" and variant == "stock":
                    builds[app][variant] = genuine
                else:
                    builds[app][variant] = R._blocker(
                        app, variant, R.BLOCKER_TARBALL, "absent offline")
        # hscolour/ShellCheck carry the honest missing-tarball detail the
        # real discovery produces (checked locations + pin status).
        for app in ("hscolour", "ShellCheck"):
            for variant in builds[app]:
                builds[app][variant]["blocker"]["detail"] = (
                    f"{app} absent from offline store (checked: <store>); "
                    "nix pin: absent; network fetch refused (offline)")
        return {"schema": R.SCHEMA, "phase": "full-upstream-build",
                "inv": "INV-FFI-004", "builds": builds,
                "ffi_provenance": {
                    "overlay": R.CRYPTO_OVERLAY,
                    "realized_store_paths": {},
                    "refuses_stock_nixpkgs_libsodium_for_cardano": True}}

    def test_commanded_subset_parses_in_order(self) -> None:
        """Positive: the exact commanded ``--app`` filter selects 4 apps."""
        self.assertEqual(R.parse_apps("alex,happy,hscolour,ShellCheck"),
                         self.COMMANDED_APPS)
        parser = R._cli_parser()
        self.assertIn("--json", parser.format_help())
        self.assertIn("--status", parser.format_help())
        self.assertEqual(parser.get_default("json"),
                         str(R.DEFAULT_RECEIPTS))
        self.assertEqual(parser.get_default("status"), str(R.DEFAULT_STATUS))

    def test_subset_receipt_validates_and_merges_genuine_only(self) -> None:
        """Positive: subset receipt round-trips and ingests genuine only."""
        doc = self._subset_doc()
        self.assertEqual(R.validate_builds(doc), [])
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "flagship-real-builds-receipt.json"
            status = Path(tmp) / "status.json"
            status.write_text(json.dumps({"apps": []}), encoding="utf-8")
            receipt.write_text(json.dumps(doc, indent=2, sort_keys=True)
                               + "\n", encoding="utf-8")
            ingested = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(R.validate_builds(ingested), [])
            self.assertEqual(R.merge_into_status(ingested, status), [])
            merged = json.loads(status.read_text(encoding="utf-8"))
            self.assertEqual(sorted(merged["full_builds"]), ["alex"])
            self.assertEqual(merged["full_builds_phase"],
                             "full-upstream-build")
            raw = receipt.read_bytes()
            self.assertEqual(
                raw, (json.dumps(json.loads(raw), indent=2, sort_keys=True)
                      + "\n").encode())

    def test_live_receipt_honest_when_present(self) -> None:
        """Positive-or-skip: the real receipt validates; missing sources
        stay honestly blocked, genuine passes carry SHA-256 evidence."""
        if not self.RECEIPT.is_file():
            self.skipTest("live 4-app receipt not yet written")
        doc = json.loads(self.RECEIPT.read_text(encoding="utf-8"))
        self.assertEqual(R.validate_builds(doc), [])
        self.assertEqual(sorted(doc["builds"]),
                         sorted(self.COMMANDED_APPS))
        for app in ("hscolour", "ShellCheck"):
            for variant, rec in doc["builds"][app].items():
                with self.subTest(app=app, variant=variant):
                    self.assertEqual(rec["phase"], "full-upstream-build")
                    if rec["status"] == "BUILT+TESTED":
                        self.assertTrue(
                            R._SHA_RE.match(rec["tarball_sha256"] or ""))
                        self.assertTrue(
                            R._SHA_RE.match(rec["output_sha256"] or ""))
                    elif variant == "graal-jar":
                        # No GraalVM toolchain exists on this host, so
                        # ``graal-jar`` blocks on the toolchain before
                        # source discovery ever runs (honest, distinct).
                        self.assertEqual(rec["blocker"]["code"],
                                         R.BLOCKER_TOOLCHAIN)
                    else:
                        self.assertEqual(
                            rec["blocker"]["code"], R.BLOCKER_TARBALL)
                        self.assertIn("nix pin:",
                                      rec["blocker"]["detail"])
        for app, per in doc["builds"].items():
            for variant, rec in per.items():
                if rec["status"] == "BUILT+TESTED":
                    with self.subTest(app=app, variant=variant):
                        self.assertTrue(
                            R._SHA_RE.match(rec["tarball_sha256"] or ""))
                        self.assertTrue(
                            R._SHA_RE.match(rec["output_sha256"] or ""))
                        self.assertTrue(rec["compiler"])
                        self.assertIsNone(rec["blocker"])

    def test_fabricated_hscolour_pass_refused(self) -> None:
        """Negative: inventing a pass for a sourceless app fails closed.

        A ``BUILT+TESTED`` without SHA-256 evidence is refused by the
        gate; a shape-valid fabrication additionally contradicts honest
        discovery (no tarball anywhere, no nix pin), which the live
        receipt leg above pins end to end.
        """
        doc = self._subset_doc()
        doc["builds"]["hscolour"]["stock"] = R._build_result(
            "hscolour", "stock", "BUILT+TESTED",
            tarball="hscolour-1.25.tar.gz",
            compiler="/nix/store/x-ghc/bin/ghc")
        self.assertTrue(any("sha256" in p
                            for p in R.validate_builds(doc)))
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "empty-store"
            empty.mkdir()
            src = R.resolve_app_source("hscolour", "1.25",
                                       tarball_dirs=[empty])
            self.assertEqual(src["kind"], "missing")
            self.assertFalse(src["nix_pin"])
            rec = doc["builds"]["hscolour"]["stock"]
            self.assertEqual(rec["status"], "BUILT+TESTED")
            self.assertNotIn(rec["tarball"], src.get("path", ""))

    def test_tampered_probe_phase_and_blocker_refused(self) -> None:
        """Negative: smuggled probe phase / unknown blocker fail closed."""
        doc = self._subset_doc()
        tampered = copy.deepcopy(doc)
        tampered["phase"] = "kernel-probe"
        self.assertTrue(any("phase" in p
                            for p in R.validate_builds(tampered)))
        tampered = copy.deepcopy(doc)
        tampered["builds"]["ShellCheck"]["stock"] = R._blocker(
            "ShellCheck", "stock", "PROBED", "smuggled probe verdict")
        self.assertTrue(any("blocker code" in p
                            for p in R.validate_builds(tampered)))

    def test_hscolour_discovery_names_checked_and_pin(self) -> None:
        """Regression: missing-source detail keeps checked dirs + pin.

        Guards the honest-``BLOCKED`` contract for ``hscolour`` (no
        offline tarball, no nix pin): the detail must name where the
        tool looked so a silent skip can never pass as evidence.
        """
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "empty-store"
            empty.mkdir()
            rec = R.resolve_app_source("hscolour", "1.25",
                                       tarball_dirs=[empty])
            self.assertEqual(rec["kind"], "missing")
            self.assertIn(str(empty), rec["checked"])
            self.assertFalse(rec["nix_pin"])


class TestCabalBuildInfoTriad(unittest.TestCase):
    """``+`` / ``-`` / regression for general ``.cabal`` build-info.

    ``+`` legs: real alex/happy-shaped stanza text parses to the
    exact forwarded flags, units resolve under ``hs-source-dirs``,
    ``ghc-pkg`` resolves beside a Setup-capable GHC, and the
    ``ghc_jvm.py build`` parser forwards ``-X`` flags while refusing
    unknown ones.

    ``-`` legs: malformed extension names, unforwardable
    ``ghc-options`` / ``cpp-options`` tokens, unresolvable units,
    and component mismatches all fail closed
    (``refused``/``missing``/``None``), never guessed.

    Regression legs pin this slice's reported defects: the
    ``alex``/``temurin-jar`` ``CharSet.hs`` ``pattern (:|)`` failure
    (extensions never reached the JVM frontend), ``./Setup
    configure`` without ``--with-ghc-pkg``, and the BSD-``sed``
    suite ``PATH``.
    """

    ALEX_CABAL = """\
cabal-version: 1.18
name: alex
version: 3.5.4.0
build-type: Simple

executable alex
  hs-source-dirs: src
  main-is: Main.hs
  default-language: Haskell2010
  default-extensions:
    DeriveFunctor
    PatternSynonyms
    ScopedTypeVariables
    TupleSections
  other-extensions:
    CPP
    FlexibleContexts
    MagicHash
    NondecreasingIndentation
    OverloadedLists
  ghc-options: -Wall -Wcompat -rtsopts
  other-modules:
    AbsSyn
    CharSet
    Paths_alex

test-suite tests
  type: exitcode-stdio-1.0
  main-is: test.hs
  ghc-options: -threaded
  default-language: Haskell2010
"""

    def _alex_fields(self) -> dict[str, str]:
        top, stanzas = R.parse_cabal_stanzas(self.ALEX_CABAL)
        self.assertEqual(top.get("name"), "alex")
        self.assertEqual(top.get("version"), "3.5.4.0")
        selected = R.select_cabal_component(stanzas, "Main")
        self.assertIsNotNone(selected)
        assert selected is not None
        header, fields = selected
        self.assertEqual(header, "executable alex")
        return fields

    def test_component_flags_forward_alex_extensions(self) -> None:
        """Positive: the exact alex flag set forwards, refused stays empty.

        ``other-extensions`` (``OverloadedLists`` et al.) is NOT
        forwarded: those live in per-file ``LANGUAGE`` pragmas,
        exactly like ``Distribution.Simple``. The old expectation
        (global ``-XCPP``/``-XFlexibleContexts``) encoded the
        ``GHC-83865`` defect: a global ``-XOverloadedLists`` rejects
        ``Main.hs`` list literals that the real ``./Setup build``
        accepts (``alex/stock`` is ``BUILT+TESTED``).
        """
        flags, refused = R.cabal_component_flags(self._alex_fields())
        self.assertEqual(refused, [])
        for flag in ("-XHaskell2010", "-XDeriveFunctor", "-XPatternSynonyms",
                     "-XScopedTypeVariables", "-XTupleSections",
                     "-Wall", "-Wcompat", "-rtsopts"):
            self.assertIn(flag, flags)
        for flag in ("-XOverloadedLists", "-XCPP", "-XFlexibleContexts",
                     "-XMagicHash", "-XNondecreasingIndentation"):
            self.assertNotIn(flag, flags)
        # The test-suite's ``-threaded`` must not leak into the exe build.
        self.assertNotIn("-threaded", flags)

    def test_default_language_unknown_refused(self) -> None:
        """Negative: an unknown language never reaches a compiler argv."""
        flags, refused = R.cabal_component_flags(
            {"default-language": "GHC2099"})
        self.assertEqual(flags, [])
        self.assertEqual(refused, ["GHC2099"])
        flags, refused = R.cabal_component_flags(
            {"default-language": "-XHaskell2010"})
        self.assertEqual(flags, [])
        self.assertEqual(refused, ["-XHaskell2010"])

    def test_component_units_resolve_with_paths_autogen(self) -> None:
        """Positive: unit closure resolves; ``Paths_alex`` is separable."""
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "pkg-1.0" / "src"
            src.mkdir(parents=True)
            (src / "Main.hs").write_text(
                "module Main where\nimport Paths_alex (version)\n"
                "main :: IO ()\nmain = print version\n",
                encoding="utf-8")
            (src / "AbsSyn.hs").write_text(
                "module AbsSyn where\n", encoding="utf-8")
            (src / "CharSet.hs").write_text(
                "module CharSet where\n"
                "import Data.List.NonEmpty (pattern (:|))\n",
                encoding="utf-8")
            units, missing = R.cabal_component_units(
                Path(tmp) / "pkg-1.0", self._alex_fields())
            self.assertEqual(missing, ["Paths_alex"])
            self.assertEqual(
                sorted(u.name for u in units),
                ["AbsSyn.hs", "CharSet.hs", "Main.hs"])
            self.assertEqual(
                [u.name for u in R.units_importing(
                    units, "Paths_alex")],
                ["Main.hs"])
            stub = R.synthesize_paths_module("alex", "3.5.4.0")
            self.assertIn("module Paths_alex", stub)
            self.assertIn("versionBranch = [3, 5, 4, 0]", stub)
            self.assertIn("getDataFileName", stub)

    def test_ghc_pkg_resolution(self) -> None:
        """Positive: ``ghc-pkg`` resolves beside its compiler only."""
        with tempfile.TemporaryDirectory() as tmp:
            bindir = Path(tmp) / "bin"
            bindir.mkdir()
            ghc = bindir / "ghc"
            ghc.write_text("#!/bin/sh\n", encoding="utf-8")
            self.assertIsNone(R.ghc_pkg_for_compiler(str(ghc)))
            argv = R.setup_configure_argv(str(ghc), Path(tmp) / "prefix")
            self.assertIn("--with-compiler=" + str(ghc), argv)
            self.assertIn("--user", argv)
            self.assertNotIn("--with-ghc-pkg", " ".join(argv))
            pkg = bindir / "ghc-pkg"
            pkg.write_text("#!/bin/sh\n", encoding="utf-8")
            self.assertEqual(R.ghc_pkg_for_compiler(str(ghc)), pkg)
            argv = R.setup_configure_argv(str(ghc), Path(tmp) / "prefix")
            self.assertIn("--with-ghc-pkg=" + str(pkg), argv)

    def test_ghc_pkg_versioned_fallback(self) -> None:
        """Positive: a ``ghc-pkg-<ver>`` spelling is accepted generally."""
        with tempfile.TemporaryDirectory() as tmp:
            bindir = Path(tmp) / "bin"
            bindir.mkdir()
            ghc = bindir / "ghc"
            ghc.write_text("#!/bin/sh\n", encoding="utf-8")
            (bindir / "ghc-pkg-9.14.1").write_text("#!/bin/sh\n",
                                                  encoding="utf-8")
            found = R.ghc_pkg_for_compiler(str(ghc))
            self.assertIsNotNone(found)
            assert found is not None
            self.assertTrue(found.name.startswith("ghc-pkg"))

    def test_build_parser_forwards_X_flags(self) -> None:
        """Positive: ``build`` forwards ``-X``/``-W``/``-rtsopts``."""
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main",
             "-XPatternSynonyms", "-XExplicitNamespaces",
             "-Wall", "-Wcompat", "-rtsopts", "A.hs", "B.hs"])
        self.assertEqual(args.modules, ["A.hs", "B.hs"])
        self.assertEqual(args.opt, "-O0")
        for flag in ("-XPatternSynonyms", "-XExplicitNamespaces",
                     "-Wall", "-Wcompat", "-rtsopts"):
            self.assertIn(flag, args.extra_frontend_args)

    def test_build_parser_refuses_unknown_flag(self) -> None:
        """Negative: an unknown dash-led token fails closed with exit 2."""
        with self.assertRaises(SystemExit) as ctx:
            G.parse_build_argv(
                ["build", "--out", "o", "--entry", "Main.main",
                 "--frobnicate", "A.hs"])
        self.assertEqual(ctx.exception.code, 2)

    def test_malformed_extensions_refused(self) -> None:
        """Negative: non-identifier extension names never reach an argv."""
        flags, refused = R.cabal_component_flags(
            {"default-extensions": "PatternSynonyms -XFoo Foo-Bar A;B"})
        self.assertEqual(flags, ["-XPatternSynonyms"])
        self.assertEqual(refused, ["-XFoo", "Foo-Bar", "A;B"])

    def test_unforwardable_options_refused(self) -> None:
        """Negative: value-taking/dash-led options fail closed, not dropped."""
        flags, refused = R.cabal_component_flags(
            {"ghc-options": "-Wall --make -package base -main-is Foo",
             "cpp-options": "-DVERSION=1 -optP-foo"})
        self.assertEqual(flags, ["-Wall", "-DVERSION=1"])
        for tok in ("--make", "-package", "-main-is", "-optP-foo"):
            self.assertIn(tok, refused)

    def test_unresolvable_unit_fails_closed(self) -> None:
        """Negative: a missing non-autogen module is reported, not guessed."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "pkg-1.0"
            src = root / "src"
            src.mkdir(parents=True)
            (src / "Main.hs").write_text("module Main where\n",
                                        encoding="utf-8")
            units, missing = R.cabal_component_units(
                root, {"hs-source-dirs": "src", "main-is": "Main.hs",
                       "other-modules": "Nope.Missing Paths_pkg"})
            self.assertEqual(sorted(u.name for u in units), ["Main.hs"])
            self.assertIn("Nope.Missing", missing)
            # ``Paths_pkg`` stays separable so the caller can decide
            # the autogen case; anything else is a hard missing.
            self.assertIn("Paths_pkg", missing)

    def test_component_mismatch_selects_none(self) -> None:
        """Negative: no matching ``main-is`` means no component, no guess."""
        _, stanzas = R.parse_cabal_stanzas(
            "name: x\nversion: 1\n\nexecutable other\n  main-is: Other.hs\n")
        self.assertIsNone(R.select_cabal_component(stanzas, "Main"))
        _, stanzas = R.parse_cabal_stanzas("name: x\nversion: 1\n")
        self.assertIsNone(R.select_cabal_component(stanzas, "Main"))

    def test_paths_stub_names_dashed_packages(self) -> None:
        """Positive: dashes in the package name become underscores."""
        self.assertEqual(R.paths_module_name("my-pkg"), "Paths_my_pkg")
        stub = R.synthesize_paths_module("my-pkg", "1.0")
        self.assertIn("module Paths_my_pkg", stub)

    def test_gnu_sed_discovery_honest(self) -> None:
        """Positive-or-absent: GNU sed resolves to a real dir or ``None``."""
        found = R.find_gnu_sed()
        if found is not None:
            self.assertTrue(found.is_dir(), msg=str(found))
            proc = R._run_child([str(found / "sed"), "--version"],
                                cwd=Path("."), timeout=60.0)
            self.assertIn(b"GNU", proc.stdout)

    def test_suite_env_keeps_ghc_order_with_gnu_sed(self) -> None:
        """Regression: the GNU-sed repair never reorders the tool bindirs."""
        from pathlib import Path as _P
        env = R._suite_env_for_test(
            "happy", _P("/tmp/w/install/happy"),
            "/nix/store/x-ghc/bin/ghc",
            _P("/nix/store/x-ghc/bin"), "/usr/bin:/bin")
        parts = env["PATH"].split(":")
        self.assertEqual(parts[0], "/tmp/w/install")
        self.assertEqual(parts[1], "/nix/store/x-ghc/bin")
        self.assertIn("/usr/bin:/bin", env["PATH"])
        self.assertEqual(len(parts), len(set(parts)))

    def test_alex_charsat_regression_flag_present(self) -> None:
        """Regression: the exact ``temurin-jar`` failure is now forwarded.

        ``CharSet.hs:45:48: parse error on input ':|'`` happened
        because no ``-XPatternSynonyms`` ever reached the JVM
        frontend. The cabal stanza that ships that import must yield
        exactly that flag for the ``build`` driver.
        """
        flags, refused = R.cabal_component_flags(self._alex_fields())
        self.assertEqual(refused, [])
        self.assertIn("-XPatternSynonyms", flags)
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main"]
            + flags + ["Main.hs"])
        self.assertIn("-XPatternSynonyms", args.extra_frontend_args)

    def test_alex_rangedset_regression_language_present(self) -> None:
        """Regression: the second ``temurin-jar`` failure is now forwarded.

        Past ``CharSet``, the JVM frontend stopped at
        ``RangedSet.hs:44:9: [GHC-87429] Illegal datatype context``
        because no ``default-language`` ever reached it: the frontend
        defaulted to GHC2021 while the package declares Haskell2010
        (which still permits datatype contexts). The cabal stanza
        must yield ``-XHaskell2010`` and the ``build`` driver must
        forward it to the frontend.
        """
        flags, refused = R.cabal_component_flags(self._alex_fields())
        self.assertEqual(refused, [])
        self.assertIn("-XHaskell2010", flags)
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main"]
            + flags + ["Main.hs"])
        self.assertIn("-XHaskell2010", args.extra_frontend_args)

    def test_configure_argv_pins_ghc_pkg_for_setup_capable_ghc(self) -> None:
        """Regression: ``./Setup configure`` pins ``--with-ghc-pkg``.

        The oracle bindir ships ``ghc`` only (no ``ghc-pkg`` beside
        it), so its argv must NOT name one; a Setup-capable GHC must
        get the explicit pin instead of inheriting one from ``PATH``.
        """
        oracle = R.find_oracle()
        if oracle is not None:
            self.assertIsNone(R.ghc_pkg_for_compiler(str(oracle)))
            argv = " ".join(R.setup_configure_argv(
                str(oracle), Path("/tmp/prefix")))
            self.assertNotIn("--with-ghc-pkg", argv)
        full = R.find_full_ghc()
        if full is None:
            self.skipTest("no Setup-capable stock GHC on this host")
        pkg = R.ghc_pkg_for_compiler(str(full))
        self.assertIsNotNone(pkg)
        self.assertTrue(
            (full.parent / "ghc-pkg").exists() or
            str(pkg).startswith(str(full.parent)))
        argv = R.setup_configure_argv(str(full), Path("/tmp/prefix"))
        self.assertIn("--with-ghc-pkg=" + str(pkg), argv)


class TestFlagshipAdvanceTriad(unittest.TestCase):
    """``+`` / ``-`` / regression for the flagship-advance slice.

    Regression legs pin the four investigated blockers with exact
    failing-first reproducers: ``other-extensions`` must never ride
    as global ``-X`` flags (``alex`` ``GHC-83865``), bird-track
    ``> import`` lines must count for the autogen stub (``happy``
    ``Main.lhs``), ``-pgmL`` must reach the ``ghc_jvm.py build``
    frontend, and ``ghc-ng-ncg`` must never borrow the oracle
    (honest ``variant-toolchain-unavailable`` instead of a
    misleading missing-deps blocker).

    ``+`` legs validate the repaired paths against the real pinned
    corpus (offline tarballs) and the real discovered toolchains;
    ``-`` legs verify corrupt/refused inputs fail closed.
    """

    # -- regression: other-extensions never forwarded (GHC-83865) ----

    def test_other_extensions_never_forwarded(self) -> None:
        """Regression: ``other-extensions`` is not global ``-X`` state.

        ``alex`` lists ``OverloadedLists`` under
        ``other-extensions`` (only ``CharSet``/``UTF8`` opt in via
        pragma); forwarding it globally rejects ``Main.hs`` list
        literals with ``GHC-83865`` while ``./Setup build`` stays
        clean. The old code forwarded every entry.
        """
        flags, refused = R.cabal_component_flags(
            {"default-language": "Haskell2010",
             "default-extensions": "PatternSynonyms",
             "other-extensions": "CPP OverloadedLists",
             "ghc-options": "-Wall"})
        self.assertEqual(refused, [])
        self.assertIn("-XPatternSynonyms", flags)
        self.assertNotIn("-XOverloadedLists", flags)
        self.assertNotIn("-XCPP", flags)

    def test_legacy_extensions_alias_still_forwarded(self) -> None:
        """Positive: the deprecated ``extensions`` alias keeps working."""
        flags, refused = R.cabal_component_flags(
            {"extensions": "CPP"})
        self.assertEqual(refused, [])
        self.assertIn("-XCPP", flags)

    # -- regression: bird-track imports (.lhs) ------------------------

    def test_bird_track_import_counts_for_autogen(self) -> None:
        """Regression: ``> import Paths_pkg`` needs the stub too.

        ``happy``'s ``Main.lhs`` imports ``Paths_happy`` behind a
        bird-track marker; the old line-anchored regex missed it, so
        no stub was synthesized and the module silently dropped out
        of the closure.
        """
        with tempfile.TemporaryDirectory() as tmp:
            lhs = Path(tmp) / "Main.lhs"
            lhs.write_text("> module Main where\n"
                           "> import Paths_happy\n"
                           "> main = print version\n",
                           encoding="utf-8")
            self.assertEqual(
                [u.name for u in R.units_importing([lhs], "Paths_happy")],
                ["Main.lhs"])
            self.assertEqual(
                R.units_importing([lhs], "Paths_happy_missing"), [])

    def test_bird_track_qualified_import_counts(self) -> None:
        """Positive: qualified bird-track imports count as well."""
        with tempfile.TemporaryDirectory() as tmp:
            lhs = Path(tmp) / "M.lhs"
            lhs.write_text("> import qualified Paths_pkg as P\n",
                           encoding="utf-8")
            self.assertEqual(
                [u.name for u in R.units_importing([lhs], "Paths_pkg")],
                ["M.lhs"])

    # -- regression: -pgmL reaches the frontend -----------------------

    def test_pgmL_rides_to_frontend(self) -> None:
        """Regression: ``-pgmL <unlit>`` must survive ``build`` parsing.

        The old ``_FRONTEND_VALUE_FLAGS`` had no ``-pgmL``, so the
        literate-preprocessor pin died with ``unrecognized
        arguments`` (exit 2) instead of reaching the frontend.
        """
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main",
             "-pgmL", "/nix/store/x/bin/unlit", "Main.lhs"])
        self.assertEqual(
            args.extra_frontend_args[:2],
            ["-pgmL", "/nix/store/x/bin/unlit"])
        self.assertEqual(args.modules, ["Main.lhs"])

    def test_pgmL_eq_shape_rides_whole(self) -> None:
        """Positive: the ``-pgmL=path`` glued shape rides verbatim."""
        args = G.parse_build_argv(
            ["build", "--out", "o", "--entry", "Main.main",
             "-pgmL=/nix/store/x/bin/unlit", "Main.hs"])
        self.assertIn("-pgmL=/nix/store/x/bin/unlit",
                      args.extra_frontend_args)

    def test_pgmL_glued_shape_rides_whole(self) -> None:
        """Positive: the glued ``-pgmL<cmd>`` shape rides verbatim.

        The sibling tools-real harness pins the oracle companion as
        ``-pgmL<path>`` (no space); the ``build`` driver must accept
        the same GHC ``HasArg`` spelling instead of dying with
        ``unrecognized arguments``.
        """
        args = G.parse_build_argv(
            ["build", "--out", "o", "--entry", "Main.main",
             "-pgmL/nix/store/x/bin/unlit", "Main.hs"])
        self.assertIn("-pgmL/nix/store/x/bin/unlit",
                      args.extra_frontend_args)
        self.assertEqual(args.modules, ["Main.hs"])

    def test_jvm_pgm_args_decision(self) -> None:
        """``-``/``+``: the ``-pgmL`` decision never guesses.

        Literate units plus a discovered ``unlit`` pin it; plain
        units, or no discoverable ``unlit``, pass nothing (GHC then
        fails closed with its standard diagnostic).
        """
        unlit = Path("/nix/store/x-host-ghc/bin/unlit")
        self.assertEqual(
            R.jvm_pgm_args([Path("a/Main.lhs")], unlit),
            ["-pgmL", str(unlit)])
        self.assertEqual(R.jvm_pgm_args([Path("a/Main.hs")], unlit), [])
        self.assertEqual(R.jvm_pgm_args([Path("a/Main.lhs")], None), [])
        self.assertEqual(R.jvm_pgm_args([], unlit), [])

    def test_jvm_child_env_pins_verified_jdk(self) -> None:
        """Regression: backend children run the verified JDK.

        ``alex/temurin-jar`` compiled all 19 units and then died in
        the compiler step with ``Unable to locate a Java Runtime``:
        the backend resolves ``java`` itself
        (``$JAVA_HOME/bin/java`` else ``PATH``), but the harness
        never passed its verified Temurin path down, so an ambient
        stub won. Both variables must pin the verified JDK; an
        empty ``java`` pins nothing.
        """
        env = R._jvm_child_env(
            {"java": "/nix/store/x-temurin-bin-25.0.4/bin/java"})
        self.assertEqual(env["JAVA_HOME"],
                         "/nix/store/x-temurin-bin-25.0.4")
        self.assertTrue(env["PATH"].startswith(
            "/nix/store/x-temurin-bin-25.0.4/bin:"))
        self.assertEqual(R._jvm_child_env({"java": ""}), {})

    def test_find_unlit_never_invents_path(self) -> None:
        """Negative: discovery yields a store executable or ``None``.

        Only ``/nix/store`` executables qualify (``INV-FFI-004``:
        no silent host ``unlit``, mirroring the sibling tools-real
        harness); anything else fails closed downstream.
        """
        found = R.find_unlit()
        if found is None:
            self.skipTest("no unlit discovered on this host")
        self.assertTrue(found.is_file())
        self.assertTrue(os.access(found, os.X_OK))
        self.assertTrue(str(found.resolve()).startswith("/nix/store/"))

    # -- regression: ghc-ng-ncg honest blocker ------------------------

    def test_ghc_ng_variant_never_borrows_oracle(self) -> None:
        """Regression: ``ghc-ng-ncg`` without a toolchain is TOOLCHAIN.

        The old dispatch returned the pinned oracle, so ``./Setup
        configure`` failed with a misleading ``missing-build-deps``
        (``Cabal-7620``) under another variant's name. Now it is
        either a Setup-capable toolchain or ``None``.
        """
        comp, note = R.compiler_for_variant("ghc-ng-ncg")
        if comp is None:
            self.assertIn("ghc-ng", note)
        else:
            self.assertTrue((comp.parent / "ghc-pkg").exists())

    def test_ghc_ng_blocked_with_toolchain_code(self) -> None:
        """Negative: no ``ghc-ng`` on this host blocks fast, no crash."""
        comp, _ = R.compiler_for_variant("ghc-ng-ncg")
        if comp is not None:
            self.skipTest("ghc-ng toolchain realized on this host")
        scratch = Path(tempfile.mkdtemp(prefix="triad-ghcng-"))
        try:
            rec = R.real_build_tier1(
                "alex", "ghc-ng-ncg", R.find_oracle(),  # type: ignore[arg-type]
                R.find_tarball_dir(), scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertEqual(rec["blocker"]["code"], R.BLOCKER_TOOLCHAIN)
        self.assertIn("ghc-ng", rec["blocker"]["detail"])

    def test_stable_variant_setup_capable_when_present(self) -> None:
        """Positive: ``stock-stable-ghc`` pins ``--with-ghc-pkg``."""
        comp, _note = R.compiler_for_variant("stock-stable-ghc")
        if comp is None:
            self.skipTest("no Setup-capable Stable-Haskell GHC here")
        self.assertTrue((comp.parent / "ghc-pkg").exists())
        argv = R.setup_configure_argv(str(comp), Path("/tmp/prefix"))
        self.assertIn("--with-ghc-pkg=" + str(comp.parent / "ghc-pkg"),
                      argv)

    # -- positive: real pinned corpus ---------------------------------

    @unittest.skipUnless(_has_offline_store(),
                         "needs offline hackage store")
    def test_real_alex_corpus_flags_match_setup(self) -> None:
        """Positive: the real ``alex`` stanza maps to Setup's flags."""
        import tarfile
        cands = sorted(R.find_tarball_dir().glob("alex-3.5.4.0.tar.gz"))  # type: ignore[union-attr]
        with tarfile.open(str(cands[0]), "r:gz") as tf:
            member = "alex-3.5.4.0/alex.cabal"
            text = tf.extractfile(member).read().decode("utf-8")  # type: ignore[union-attr]
        _top, stanzas = R.parse_cabal_stanzas(text)
        selected = R.select_cabal_component(stanzas, "Main")
        self.assertIsNotNone(selected)
        assert selected is not None
        _header, fields = selected
        flags, refused = R.cabal_component_flags(fields)
        self.assertEqual(refused, [])
        for flag in ("-XHaskell2010", "-XDeriveFunctor",
                     "-XPatternSynonyms", "-XScopedTypeVariables",
                     "-XTupleSections"):
            self.assertIn(flag, flags)
        for flag in ("-XOverloadedLists", "-XCPP", "-XMagicHash",
                     "-XNondecreasingIndentation", "-XFlexibleContexts"):
            self.assertNotIn(flag, flags)

    @unittest.skipUnless(_has_offline_store(),
                         "needs offline hackage store")
    def test_real_happy_corpus_lhs_unit_and_paths_import(self) -> None:
        """Positive: the real ``happy`` stanza resolves ``Main.lhs``."""
        import tarfile
        cands = sorted(R.find_tarball_dir().glob("happy-2.1.7.tar.gz"))  # type: ignore[union-attr]
        with tempfile.TemporaryDirectory(prefix="triad-happycab-") as tmp:
            with tarfile.open(str(cands[0]), "r:gz") as tf:
                tf.extractall(str(tmp))
            src = Path(tmp) / "happy-2.1.7"
            cabal_files = sorted(src.glob("*.cabal"))
            self.assertEqual(len(cabal_files), 1)
            text = cabal_files[0].read_text(encoding="utf-8")
            _top, stanzas = R.parse_cabal_stanzas(text)
            selected = R.select_cabal_component(stanzas, "Main")
            self.assertIsNotNone(selected)
            assert selected is not None
            _header, fields = selected
            flags, refused = R.cabal_component_flags(fields)
            self.assertEqual(refused, [])
            self.assertIn("-XHaskell98", flags)
            units, missing = R.cabal_component_units(src, fields)
            self.assertTrue(any(u.suffix == ".lhs" for u in units),
                            msg=[u.name for u in units])
            self.assertIn(R.paths_module_name("happy"), missing)
            self.assertTrue(R.units_importing(
                units, R.paths_module_name("happy")))
            pgm = R.jvm_pgm_args(units, Path("/x/bin/unlit"))
            self.assertEqual(pgm, ["-pgmL", "/x/bin/unlit"])

    # -- negative: refused tokens + absent offline sources ------------

    def test_value_taking_options_refused_not_consumed(self) -> None:
        """Negative: value-taking tokens never ride or eat a neighbor."""
        flags, refused = R.cabal_component_flags(
            {"ghc-options": "-Wall -package base -main-is Main.hs"})
        self.assertIn("-Wall", flags)
        self.assertNotIn("-package", flags)
        self.assertIn("-package", refused)
        self.assertIn("-main-is", refused)

    def test_absent_offline_sources_have_no_pin(self) -> None:
        """Negative: ``hscolour``/``ShellCheck``/``cabal-install``.

        None is pinned in the committed offline manifest, so an
        empty store resolves ``missing`` with a negative pin status:
        the honest ``missing-hackage-tarball`` blocker, never a
        guessed source.
        """
        for app, version in (("hscolour", R.PINNED["hscolour"]),
                             ("ShellCheck", R.PINNED["ShellCheck"]),
                             ("cabal-install",
                              R.PINNED["cabal-install"])):
            with self.subTest(app=app):
                self.assertFalse(
                    R.nix_pin_present(f"{app}-{version}"))
                with tempfile.TemporaryDirectory() as tmp:
                    rec = R.resolve_app_source(
                        app, version,
                        tarball_dirs=[Path(tmp)])
                    self.assertEqual(rec["kind"], "missing")
                    self.assertFalse(rec["nix_pin"])


@unittest.skipUnless(_has_toolchain() and _has_offline_store(),
                     "needs toolchain + offline hackage store")
class TestAdvanceLiveJvm(unittest.TestCase):
    """Live ``+``-or-honest legs for the repaired JVM tier-1 path."""

    def _live(self, app: str, variant: str) -> dict:
        scratch = Path(tempfile.mkdtemp(prefix="triad-advance-"))
        try:
            return R.real_build_tier1(
                app, variant, R.find_oracle(),  # type: ignore[arg-type]
                R.find_tarball_dir(), scratch)  # type: ignore[arg-type]
        finally:
            import shutil
            shutil.rmtree(scratch, ignore_errors=True)

    def test_temurin_jar_happy_runs_real_pipeline(self) -> None:
        """Positive-or-honest: the real backend verdict for happy.

        Either the genuine pipeline built and ran the jar
        (``BUILT+TESTED``) or it refused with real tool output in
        the detail (e.g. the next missing module past ``unlit``).
        Both are live results of the real toolchain; a stub pass or
        an ``unlit``-era refusal would fail here.
        """
        rec = self._live("happy", "temurin-jar")
        self.assertEqual(rec["phase"], "full-upstream-build")
        self.assertIn("ghc_jvm", rec["compiler"])
        if rec["status"] == "BUILT+TESTED":
            self.assertTrue(R._SHA_RE.match(rec["tarball_sha256"]))
            self.assertTrue(R._SHA_RE.match(rec["output_sha256"]))
            self.assertIsNone(rec["blocker"])
        else:
            self.assertEqual(rec["status"], "BLOCKED")
            self.assertIn(rec["blocker"]["code"],
                          (R.BLOCKER_DEPS, R.BLOCKER_TARBALL,
                           R.BLOCKER_TOOLCHAIN, R.BLOCKER_TESTSUITE,
                           R.BLOCKER_LINK))
            detail = rec["blocker"]["detail"]
            self.assertTrue(detail.strip())
            self.assertNotIn("could not execute", detail)
            self.assertNotIn("unlit", detail)


def _has_jvm_build() -> bool:
    """The real ``ghc_jvm.py build`` lane is runnable on this host."""
    try:
        if R.jvm_toolchain_status(Path(tempfile.gettempdir()),
                                  refresh=True)["ok"] is not True:
            return False
    except Exception:  # noqa: BLE001 - any probe failure skips live legs
        return False
    return all((ROOT / rel).is_file() for rel in (
        ".build/frontend/bin/ghc-jvm-frontend",
        ".build/jvm/ghc-jvm-compiler.jar",
        ".build/jvm/ghc-jvm-rts.jar"))


class TestBootDocsVisibilityTriad(unittest.TestCase):
    """``+`` / ``-`` / regression for base-unit visibility (slot7).

    Defect: the ``ghc_jvm.py build`` lane compiled a package's own
    units only, so every ``base``/``ghc-internal`` reference refused
    at link time (``call of ... from unit ghc-internal, which is not
    in the program``) -- the exact ``alex/temurin-jar`` compiler-step
    refusal past the ``GHC-83865`` fix. The repair compiles the
    pinned boot snapshot positionally with the user documents
    (``--boot-docs``), generally for every package: no app, module,
    or flag name is special-cased.

    ``+`` legs: the flag parses (space/``=``/absent), the resolver
    maps a missing flag to a closed program, the checkout helper
    finds the pinned snapshot, and a real base-importing program
    builds end to end (live).

    ``-`` legs: a missing path, a file, and an empty directory all
    fail closed, and a checkout without the snapshot blocks before
    unpacking instead of linking a base-less jar.

    Regression leg: the exact failing-first shape -- a base-importing
    program built WITHOUT ``--boot-docs`` refuses with the
    byte-identical ``not in the program`` diagnostic.
    """

    HELLO = ("module Main where\n"
             "main :: IO ()\n"
             "main = putStrLn \"hi\"\n")

    def _hello_src(self, tmp: str) -> Path:
        src = Path(tmp) / "Hello.hs"
        src.write_text(self.HELLO, encoding="utf-8")
        return src

    def _jvm_env(self, scratch: Path) -> dict[str, str]:
        return R._jvm_child_env(
            R.jvm_toolchain_status(scratch, refresh=True))

    # -- positive: flag shapes --------------------------------------

    def test_boot_docs_parser_space_glued_absent(self) -> None:
        """Positive: ``--boot-docs`` parses in every spelling."""
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main",
             "--boot-docs", ".build/boot-archive/docs", "Main.hs"])
        self.assertEqual(args.boot_docs, [".build/boot-archive/docs"])
        self.assertEqual(args.modules, ["Main.hs"])
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main",
             "--boot-docs=.build/boot-archive/docs", "Main.hs"])
        self.assertEqual(args.boot_docs, [".build/boot-archive/docs"])
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main",
             "--boot-docs", "boot-docs",
             "--boot-docs", "closure-docs", "Main.hs"])
        self.assertEqual(args.boot_docs, ["boot-docs", "closure-docs"])
        args = G.parse_build_argv(
            ["build", "--io", "--out", "o", "--entry", "Main.main",
             "Main.hs"])
        self.assertIsNone(args.boot_docs)

    def test_resolve_boot_docs_absent_means_closed(self) -> None:
        """Positive: no flag is a closed program, not a guess."""
        docs, err = G.resolve_boot_docs(None)
        self.assertEqual(docs, [])
        self.assertIsNone(err)

    def test_boot_snapshot_dir_found(self) -> None:
        """Positive: the helper maps the checkout snapshot faithfully."""
        saved = R.BOOT_SNAPSHOT_DOCS
        try:
            with tempfile.TemporaryDirectory() as tmp:
                empty = Path(tmp) / "empty"
                empty.mkdir()
                R.BOOT_SNAPSHOT_DOCS = empty  # type: ignore[assignment]
                self.assertIsNone(R.boot_snapshot_dir())
                (empty / "GHC.Internal.Base.jstg.json").write_text(
                    "{}", encoding="utf-8")
                self.assertEqual(R.boot_snapshot_dir(), empty)
                R.BOOT_SNAPSHOT_DOCS = Path(tmp) / "missing"  # type: ignore[assignment]
                self.assertIsNone(R.boot_snapshot_dir())
        finally:
            R.BOOT_SNAPSHOT_DOCS = saved  # type: ignore[assignment]
        if R.BOOT_SNAPSHOT_DOCS.is_dir() and any(
                R.BOOT_SNAPSHOT_DOCS.glob("*.jstg.json")):
            self.assertEqual(R.boot_snapshot_dir(),
                             R.BOOT_SNAPSHOT_DOCS)
        else:
            self.assertIsNone(R.boot_snapshot_dir())

    # -- negative: fail closed ---------------------------------------

    def test_resolve_boot_docs_refusals(self) -> None:
        """Negative: unusable snapshot locations fail closed."""
        with tempfile.TemporaryDirectory() as tmp:
            docs, err = G.resolve_boot_docs([str(Path(tmp) / "missing")])
            self.assertEqual(docs, [])
            self.assertIn("not a directory", err or "")
            probe = Path(tmp) / "file.txt"
            probe.write_text("x", encoding="utf-8")
            docs, err = G.resolve_boot_docs([str(probe)])
            self.assertEqual(docs, [])
            self.assertIn("not a directory", err or "")
            docs, err = G.resolve_boot_docs([tmp])
            self.assertEqual(docs, [])
            self.assertIn("no .jstg.json documents", err or "")

    def test_resolve_boot_docs_concatenates_dirs(self) -> None:
        """Positive: every snapshot directory compiles positionally."""
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "boot"
            second = Path(tmp) / "closure"
            first.mkdir()
            second.mkdir()
            (first / "A.jstg.json").write_text("{}", encoding="utf-8")
            (second / "B.jstg.json").write_text("{}", encoding="utf-8")
            (second / "C.jstg.json").write_text("{}", encoding="utf-8")
            docs, err = G.resolve_boot_docs([str(first), str(second)])
            self.assertIsNone(err)
            self.assertEqual([Path(p).name for p in docs],
                             ["A.jstg.json", "B.jstg.json", "C.jstg.json"])

    def test_snapshot_doc_dirs_wires_boot_and_closure(self) -> None:
        """Positive: the checkout wiring names boot plus the closure."""
        boot, extras = R.snapshot_doc_dirs()
        self.assertIsNotNone(boot)
        assert boot is not None
        self.assertTrue(boot.is_dir())
        self.assertEqual(extras, [R.LIBRARY_CLOSURE_DOCS]
                         if R.LIBRARY_CLOSURE_DOCS.is_dir() and any(
                             R.LIBRARY_CLOSURE_DOCS.glob("*.jstg.json"))
                         else [])
        saved_boot, saved_closure = R.BOOT_SNAPSHOT_DOCS, R.LIBRARY_CLOSURE_DOCS
        try:
            with tempfile.TemporaryDirectory() as tmp:
                R.BOOT_SNAPSHOT_DOCS = Path(tmp) / "no-boot"  # type: ignore[assignment]
                R.LIBRARY_CLOSURE_DOCS = Path(tmp) / "no-closure"  # type: ignore[assignment]
                empty_boot, empty_extras = R.snapshot_doc_dirs()
                self.assertIsNone(empty_boot)
                self.assertEqual(empty_extras, [])
        finally:
            R.BOOT_SNAPSHOT_DOCS = saved_boot  # type: ignore[assignment]
            R.LIBRARY_CLOSURE_DOCS = saved_closure  # type: ignore[assignment]

    def test_partition_snapshot_docs_routes_index_members_to_refs(self) -> None:
        """Positive: index members ride --ref-doc, the rest positionally."""
        import hashlib
        import json
        with tempfile.TemporaryDirectory() as tmp:
            snap = Path(tmp) / "snap.json"
            covered = Path(tmp) / "Covered.jstg.json"
            covered.write_bytes(b'{"module":"Covered"}\n')
            extra = Path(tmp) / "Extra.jstg.json"
            extra.write_bytes(b'{"module":"Extra"}\n')
            snap.write_text(json.dumps({"docs": [
                {"path": "Covered.jstg.json",
                 "sha256": hashlib.sha256(
                     covered.read_bytes()).hexdigest()}]}) + "\n",
                encoding="utf-8")
            refs, positional = G.partition_snapshot_docs(
                [str(covered), str(extra)], snap)
            self.assertEqual(refs, [str(covered)])
            self.assertEqual(positional, [str(extra)])

    def test_partition_snapshot_docs_unreadable_index_falls_back(self) -> None:
        """Negative: a corrupt index degrades to all-positional, loudly
        downstream -- never a silent empty program."""
        with tempfile.TemporaryDirectory() as tmp:
            snap = Path(tmp) / "snap.json"
            snap.write_bytes(b"{not json")
            doc = Path(tmp) / "A.jstg.json"
            doc.write_text("{}", encoding="utf-8")
            refs, positional = G.partition_snapshot_docs([str(doc)], snap)
            self.assertEqual(refs, [])
            self.assertEqual(positional, [str(doc)])

    def _write_jar(self, path: Path,
                   entries: list[tuple[str, bytes]]) -> None:
        import zipfile
        with zipfile.ZipFile(path, "w",
                             compression=zipfile.ZIP_DEFLATED) as jar:
            for name, data in entries:
                jar.writestr(name, data)

    def test_merge_boot_archive_appends_entries_deterministically(
            self) -> None:
        """Positive: the user image plus bound classes merge byte-stable."""
        with tempfile.TemporaryDirectory() as tmp:
            user = Path(tmp) / "user.jar"
            archive = Path(tmp) / "boot.jar"
            self._write_jar(user, [
                ("META-INF/MANIFEST.MF", b"Manifest-Version: 1.0\n"),
                ("hs/Main.class", b"user-main")])
            self._write_jar(archive, [
                ("hs/base/GHC/Internal/Base.class", b"base-class"),
                ("hs/base/GHC/Internal/Base.link.json", b"{}")])
            self.assertIsNone(
                G.merge_boot_archive_into_program(user, archive))
            import zipfile
            with zipfile.ZipFile(user) as merged:
                names = merged.namelist()
            self.assertEqual(names, ["META-INF/MANIFEST.MF", "hs/Main.class",
                                     "hs/base/GHC/Internal/Base.class",
                                     "hs/base/GHC/Internal/Base.link.json"])
            first = user.read_bytes()
            # Re-merge over a fresh copy: identical bytes, so a no-op.
            again = Path(tmp) / "user2.jar"
            again.write_bytes(first)
            self.assertIsNone(
                G.merge_boot_archive_into_program(again, archive))
            self.assertEqual(again.read_bytes(), first)

    def test_merge_boot_archive_refuses_collision_and_garbage(
            self) -> None:
        """Negative: same-name clashes and corrupt archives fail closed."""
        with tempfile.TemporaryDirectory() as tmp:
            user = Path(tmp) / "user.jar"
            archive = Path(tmp) / "boot.jar"
            self._write_jar(user, [("hs/X.class", b"user-bytes")])
            self._write_jar(archive, [("hs/X.class", b"archive-bytes")])
            err = G.merge_boot_archive_into_program(user, archive)
            self.assertIsNotNone(err)
            self.assertIn("collides", err or "")
            bad = Path(tmp) / "bad.jar"
            bad.write_bytes(b"not a zip")
            self._write_jar(user, [("hs/Main.class", b"m")])
            err = G.merge_boot_archive_into_program(user, bad)
            self.assertIsNotNone(err)
            empty = Path(tmp) / "empty.jar"
            self._write_jar(empty, [])
            err = G.merge_boot_archive_into_program(user, empty)
            self.assertIsNotNone(err)
            self.assertIn("no entries", err or "")

    def test_bound_checkout_boot_archive_binds_and_refuses(self) -> None:
        """Positive/negative: the strict binding accepts a matching
        mint and refuses a stale producer, never assuming reuse."""
        import hashlib
        import json
        saved = (G.CHECKOUT_BOOT_SNAPSHOT_DIR, G.COMPILER_JAR,
                 G.RTS_JAR, G.BCPROV_JAR)
        try:
            with tempfile.TemporaryDirectory() as tmp:
                snap = Path(tmp)
                fake = snap / "tool.jar"
                fake.write_bytes(b"fake-tool")
                digest = hashlib.sha256(b"fake-tool").hexdigest()
                index = snap / "bootlib.index.json"
                index.write_text(json.dumps({"docs": []}), encoding="utf-8")
                archive = snap / "boot-archive.jar"
                self._write_jar(archive, [("hs/A.class", b"a")])
                (snap / "boot-archive.jar.sha256").write_text(
                    hashlib.sha256(archive.read_bytes()).hexdigest()
                    + "\n", encoding="utf-8")
                manifest = {
                    "manifest": G.BOOT_ARCHIVE_MANIFEST_VERSION,
                    "archive": {"sha256": hashlib.sha256(
                        archive.read_bytes()).hexdigest()},
                    "index": {"sha256": hashlib.sha256(
                        index.read_bytes()).hexdigest()},
                    "producer_inputs": [
                        {"name": "compiler.jar", "sha256": digest},
                        {"name": "rts.jar", "sha256": digest},
                        {"name": "bcprov.jar", "sha256": digest}],
                }
                (snap / "boot-archive-manifest.json").write_text(
                    json.dumps(manifest), encoding="utf-8")
                G.CHECKOUT_BOOT_SNAPSHOT_DIR = snap  # type: ignore[assignment]
                G.COMPILER_JAR = fake  # type: ignore[assignment]
                G.RTS_JAR = fake  # type: ignore[assignment]
                G.BCPROV_JAR = fake  # type: ignore[assignment]
                self.assertEqual(G.bound_checkout_boot_archive(), archive)
                manifest["producer_inputs"][0]["sha256"] = "0" * 64
                (snap / "boot-archive-manifest.json").write_text(
                    json.dumps(manifest), encoding="utf-8")
                self.assertIsNone(G.bound_checkout_boot_archive())
        finally:
            (G.CHECKOUT_BOOT_SNAPSHOT_DIR, G.COMPILER_JAR, G.RTS_JAR,
             G.BCPROV_JAR) = saved  # type: ignore[assignment]

    def test_jvm_build_missing_snapshot_blocks_before_unpack(self) -> None:
        """Negative: no snapshot blocks before any package work."""
        saved = R.snapshot_doc_dirs
        try:
            R.snapshot_doc_dirs = lambda: (None, [])  # type: ignore[assignment]
            with tempfile.TemporaryDirectory() as tmp:
                tarball = Path(tmp) / "alex-3.5.4.0.tar.gz"
                tarball.write_bytes(b"not-a-tarball")
                scratch = Path(tmp) / "scratch"
                scratch.mkdir()
                rec = R.real_build_tier1_jvm(
                    "alex", "3.5.4.0", "temurin-jar", tarball, scratch,
                    {"operation": "ghc_jvm.py",
                     "java_version": "java",
                     "detail": "fake-ok",
                     "ok": True})
        finally:
            R.snapshot_doc_dirs = saved  # type: ignore[assignment]
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertEqual(rec["blocker"]["code"], R.BLOCKER_TOOLCHAIN)
        self.assertIn("boot-snapshot", rec["blocker"]["detail"])

    # -- live: failing-first regression + repaired positive -----------

    @unittest.skipUnless(_has_toolchain() and _has_offline_store()
                         and _has_jvm_build(),
                         "needs GHC + store + runnable JVM build lane")
    def test_no_boot_docs_refuses_base_imports(self) -> None:
        """Regression: without the snapshot, base is not in the program.

        The exact failing-first shape of the slot7 defect: a program
        importing ``base`` compiles its own units and then refuses
        with ``which is not in the program`` -- the diagnostic the
        ``alex/temurin-jar`` compiler step carried past ``GHC-83865``.
        """
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hello_src(tmp)
            outdir = Path(tmp) / "out"
            proc = R._run_child(
                [sys.executable, str(ROOT / "scripts" / "ghc_jvm.py"),
                 "build", "--io", "--out", str(outdir),
                 "--entry", "Main.main", str(src)],
                cwd=Path(tmp), timeout=600.0,
                extra_env=self._jvm_env(Path(tmp)))
            combined = (proc.stdout + proc.stderr).decode(
                "utf-8", "replace")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("not in the program", combined)

    @unittest.skipUnless(_has_toolchain() and _has_offline_store()
                         and _has_jvm_build(),
                         "needs GHC + store + runnable JVM build lane")
    def test_boot_docs_build_links_hello(self) -> None:
        """Positive: with the snapshot, a base program builds + links.

        The repaired lane compiles the pinned snapshot positionally
        with the user program, so admission sees ``ghc-internal`` and
        the link step (inside ``build``) accepts the entry.
        """
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hello_src(tmp)
            outdir = Path(tmp) / "out"
            boot, extras = R.snapshot_doc_dirs()
            assert boot is not None
            snapshot_args: list[str] = []
            for snap in [boot, *extras]:
                snapshot_args += ["--boot-docs", str(snap)]
            proc = R._run_child(
                [sys.executable, str(ROOT / "scripts" / "ghc_jvm.py"),
                 "build", "--io", "--out", str(outdir),
                 "--entry", "Main.main",
                 *snapshot_args, str(src)],
                cwd=Path(tmp), timeout=R.JVM_BUILD_TIMEOUT,
                extra_env=self._jvm_env(Path(tmp)))
            combined = (proc.stdout + proc.stderr).decode(
                "utf-8", "replace")
            self.assertEqual(proc.returncode, 0, msg=combined[-3000:])
            self.assertTrue((outdir / "program.jar").is_file())


class TestReceiptsFileMergeTriad(unittest.TestCase):
    """``+`` / ``-`` / regression for receipts-file merging (slot7).

    Defect: ``main`` wrote the fresh ``--app`` subset document
    straight over ``flagship-real-builds.json``, so a single-app run
    dropped every other app (nine apps became one). The repair merges
    per ``(app, variant)``: the fresh run replaces what it executed
    and everything else is preserved verbatim.

    ``+`` legs: fresh variants replace same-key entries, new apps are
    added, and an end-to-end ``main`` run with a stubbed collection
    keeps unselected apps.

    ``-`` legs: a missing, corrupt, or non-object previous file never
    blocks the write -- the fresh document wins.

    Regression leg: the exact failing-first shape -- a one-app fresh
    document merged over a two-app previous document keeps the other
    app byte-for-byte.
    """

    def _doc(self, builds: dict) -> dict:
        return {"schema": R.SCHEMA, "tool": R.TOOL,
                "tool_version": R.TOOL_VERSION,
                "phase": "full-upstream-build", "inv": "INV-FFI-004",
                "compat": {}, "ffi_provenance": {},
                "builds": builds}

    def _variant_blocked(self, app: str, variant: str) -> dict:
        return R._blocker(app, variant, R.BLOCKER_TOOLCHAIN,
                          "pending in this subset run")

    def test_single_app_merge_preserves_other_apps(self) -> None:
        """Regression: a one-app fresh doc keeps the other app intact."""
        old_happy = R._build_result(
            "happy", "stock", "BUILT+TESTED",
            tarball="happy-2.1.7.tar.gz",
            tarball_sha256="a" * 64, output_sha256="b" * 64,
            compiler="/nix/store/x-ghc/bin/ghc")
        prev = self._doc({"alex": {"stock": self._variant_blocked(
            "alex", "stock")},
            "happy": {"stock": old_happy}})
        fresh_alex = R._build_result(
            "alex", "stock", "BUILT+TESTED",
            tarball="alex-3.5.4.0.tar.gz",
            tarball_sha256="c" * 64, output_sha256="d" * 64,
            compiler="/nix/store/x-ghc/bin/ghc")
        fresh = self._doc({"alex": {"stock": fresh_alex}})
        merged = R.merge_receipts_docs(prev, fresh)
        self.assertEqual(merged["builds"]["happy"]["stock"], old_happy)
        self.assertEqual(merged["builds"]["alex"]["stock"], fresh_alex)
        self.assertEqual(sorted(merged["builds"]), ["alex", "happy"])

    def test_fresh_variants_replace_same_keys(self) -> None:
        """Positive: executed variants supersede, siblings survive."""
        old_stock = R._build_result(
            "alex", "stock", "BUILT+TESTED",
            tarball="alex-3.5.4.0.tar.gz",
            tarball_sha256="a" * 64, output_sha256="b" * 64,
            compiler="/nix/store/x-ghc/bin/ghc")
        prev = self._doc({"alex": {
            "stock": old_stock,
            "temurin-jar": self._variant_blocked(
                "alex", "temurin-jar")}})
        new_jar = R._blocker("alex", "temurin-jar", R.BLOCKER_DEPS,
                             "JVM backend build timed out after 600s")
        merged = R.merge_receipts_docs(
            prev, self._doc({"alex": {"temurin-jar": new_jar}}))
        self.assertEqual(merged["builds"]["alex"]["stock"], old_stock)
        self.assertEqual(merged["builds"]["alex"]["temurin-jar"], new_jar)

    def test_unusable_previous_file_yields_fresh(self) -> None:
        """Negative: missing/corrupt/non-object prev never blocks."""
        fresh = self._doc({"alex": {"stock": self._variant_blocked(
            "alex", "stock")}})
        self.assertEqual(R.merge_receipts_docs({}, fresh)["builds"],
                         fresh["builds"])
        self.assertEqual(
            R.merge_receipts_docs({"builds": None}, fresh)["builds"],
            fresh["builds"])
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "absent.json"
            self.assertEqual(R._load_receipts(missing), {})
            corrupt = Path(tmp) / "corrupt.json"
            corrupt.write_text("{not json", encoding="utf-8")
            self.assertEqual(R._load_receipts(corrupt), {})
            non_object = Path(tmp) / "list.json"
            non_object.write_text("[1, 2]", encoding="utf-8")
            self.assertEqual(R._load_receipts(non_object), {})

    def test_main_subset_run_keeps_unselected_apps(self) -> None:
        """Regression: ``main --app alex`` preserves other receipts."""
        old_happy = R._build_result(
            "happy", "stock", "BUILT+TESTED",
            tarball="happy-2.1.7.tar.gz",
            tarball_sha256="a" * 64, output_sha256="b" * 64,
            compiler="/nix/store/x-ghc/bin/ghc")
        fresh_alex = {
            variant: (R._build_result(
                "alex", variant, "BUILT+TESTED",
                tarball="alex-3.5.4.0.tar.gz",
                tarball_sha256="c" * 64, output_sha256="d" * 64,
                compiler="/nix/store/x-ghc/bin/ghc")
                if variant == "stock"
                else self._variant_blocked("alex", variant))
            for variant in list(R.NATIVE_VARIANTS) + list(R.JVM_VARIANTS)}
        fresh_doc = {"schema": R.SCHEMA, "tool": R.TOOL,
                     "tool_version": R.TOOL_VERSION,
                     "phase": "full-upstream-build", "inv": "INV-FFI-004",
                     "compat": {}, "builds": {"alex": fresh_alex},
                     "ffi_provenance": {
                         "overlay": R.CRYPTO_OVERLAY,
                         "realized_store_paths": {},
                         "refuses_stock_nixpkgs_libsodium_for_cardano":
                         True}}
        saved = R.collect_builds
        try:
            R.collect_builds = lambda **kwargs: (fresh_doc, [])  # type: ignore[assignment]
            with tempfile.TemporaryDirectory() as tmp:
                receipts = Path(tmp) / "receipts.json"
                status = Path(tmp) / "status.json"
                prev_happy = dict(
                    {"stock": old_happy},
                    **{variant: self._variant_blocked("happy", variant)
                       for variant in list(R.NATIVE_VARIANTS)
                       + list(R.JVM_VARIANTS)
                       if variant != "stock"})
                prev = dict(fresh_doc)
                prev["builds"] = {"happy": prev_happy}
                receipts.write_text(json.dumps(prev), encoding="utf-8")
                status.write_text(json.dumps({"apps": []}),
                                  encoding="utf-8")
                self.assertEqual(R.main(
                    ["--check", "--app", "alex",
                     "--json", str(receipts),
                     "--status", str(status)]), 0)
                written = json.loads(receipts.read_text(encoding="utf-8"))
                self.assertEqual(written["builds"]["happy"]["stock"],
                                 old_happy)
                self.assertEqual(written["builds"]["alex"],
                                 fresh_alex)
        finally:
            R.collect_builds = saved  # type: ignore[assignment]


if __name__ == "__main__":
    unittest.main()
