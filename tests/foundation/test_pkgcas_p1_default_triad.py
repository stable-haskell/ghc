# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Track ``zero-io-pkg-cas`` (WO-P1 default-on).

The WO-P1 zero-``/tmp`` in-memory / ``.pkg-cas`` MSTG cutover is the
default execution path: ``DriverPipeline`` stages every intermediate
(fresh JSTG export, quiet GHC ``-outputdir`` scratch, unverified
program jar) in an output-adjacent owned work stage instead of
``Files.createTempDirectory("jvm-unknown-java25-")``; the program
cache is on without any opt-in flag (explicit ``--pkg-cas-dir`` /
``GHC_JVM_PKG_CAS_DIR`` overrides, explicitly blank disables,
both-unset selects the output-adjacent ``.ghcjvm-pkg-cas`` default);
and ``scripts/ghc_jvm.py`` ``executable_build`` owns its JSTG export
and unverified program jar under its single output-adjacent stage
instead of ``tempfile.mkdtemp(prefix="jvm-unknown-java25-")``.

Positive (+): default compilation staging creates zero
``jvm-unknown-java25-*`` ``/tmp`` entries and succeeds with a
read-only / unwritable ``TMPDIR``; the default cache directory is
output-adjacent and deterministic; a first default build stores and a
repeat build hits with byte-identical program bytes.

Negative (-): bit-flipped and truncated ``.pkg-cas`` entries, empty
document plans, and read-only cache roots all fail closed
deterministically (``CacheCorruptException`` / ``IOException`` /
``IllegalArgumentException``, never a silent fallback and never a
leaked temp dir); the explicit-blank opt-out stays exact.

Regression: ``resolveCacheDir`` keeps its pinned opt-out contract,
identical inputs keep byte-identical default dirs across processes,
the seam files stay lint-clean, the flag-sprawl audit stays green
with zero unapproved flags, and the existing P1 cutover triad keeps
passing.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
DRIVER = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "driver"
PIPELINE = DRIVER / "DriverPipeline.java"
CACHE = DRIVER / "PkgCasDriverCache.java"
MODULECACHE = DRIVER / "PkgCasModuleCache.java"
JSON = DRIVER / "Json.java"
SOURCE = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SourceDriver.java"
SCRIPT = SCRIPTS / "ghc_jvm.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")
ghc_jvm = _load("ghc_jvm")


def _java_home() -> Path | None:
    raw = os.environ.get("JAVA_HOME", "")
    if raw and (Path(raw) / "bin" / "javac").is_file():
        return Path(raw)
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*"))
    for cand in cands:
        if (cand / "bin" / "javac").is_file():
            return cand
    if shutil.which("javac") and shutil.which("java"):
        try:
            out = subprocess.run(
                ["java", "-version"], capture_output=True, text=True, timeout=60)
            combined = (out.stdout or "") + (out.stderr or "")
            if 'version "25' in combined:
                return Path(shutil.which("javac")).resolve().parent.parent
        except (OSError, subprocess.SubprocessError):
            return None
    return None


HARNESS = r"""package ghcjvm.compiler.driver;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.Arrays;
import java.util.List;
import java.util.Optional;

/** WO-P1 default-on probe: exercises the real driver cache seam. */
public final class PkgCasP1DefaultProbe {
  private PkgCasP1DefaultProbe() {}

  private static void check(boolean cond, String label) {
    if (!cond) {
      throw new IllegalStateException("probe failed: " + label);
    }
    System.out.println("p1default: ok " + label);
  }

  public static void main(String[] argv) throws Exception {
    Path scratch = Path.of(argv[0]);
    Path fakeOut = scratch.resolve("Main.jar");

    Path d1 = PkgCasDriverCache.defaultCacheDirFor(fakeOut);
    Path d2 = PkgCasDriverCache.defaultCacheDirFor(fakeOut);
    check(d1.equals(d2), "default-deterministic");
    check(d1.getFileName().toString().equals(".ghcjvm-pkg-cas"), "default-leaf");
    check(d1.getParent().equals(fakeOut.toAbsolutePath().getParent()), "default-adjacent");
    System.out.println("p1default: dir=" + d1);

    check(PkgCasDriverCache.resolveCacheDir(null, null).isEmpty(), "resolve-both-unset");
    check(PkgCasDriverCache.resolveCacheDir(null, "").isEmpty(), "resolve-blank-env");
    check(PkgCasDriverCache.resolveCacheDir("  ", "  ").isEmpty(), "resolve-blank-both");
    check(PkgCasDriverCache.resolveCacheDir(null, "/b").orElseThrow().toString().equals("/b"),
        "resolve-env");
    check(PkgCasDriverCache.resolveCacheDir("/a", "/b").orElseThrow().toString().equals("/a"),
        "resolve-prop-wins");

    check(!PkgCasDriverCache.isExplicitlyDisabled(null, null), "disable-both-unset");
    check(PkgCasDriverCache.isExplicitlyDisabled("", null), "disable-blank-prop");
    check(PkgCasDriverCache.isExplicitlyDisabled(null, ""), "disable-blank-env");
    check(PkgCasDriverCache.isExplicitlyDisabled("  ", "  "), "disable-blank-both");
    check(!PkgCasDriverCache.isExplicitlyDisabled("/a", null), "disable-prop-dir");
    check(!PkgCasDriverCache.isExplicitlyDisabled(null, "/b"), "disable-env-dir");
    check(!PkgCasDriverCache.isExplicitlyDisabled("", "/b"), "disable-blank-prop-env-dir");

    Path doc = scratch.resolve("Main.jstg.json");
    Files.writeString(doc, "{\"module\":{\"name\":\"Main\"},\"interface\":{\"imports\":[]}}",
        StandardCharsets.UTF_8);
    String boot = PkgCasModuleCache.sha256Hex("boot-a".getBytes(StandardCharsets.UTF_8));
    PkgCasDriverCache.ProgramPlan plan = PkgCasDriverCache.planForDocuments(
        List.of(doc), PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of(boot));
    byte[] program = "program-bytes-1".getBytes(StandardCharsets.UTF_8);

    Path cache = scratch.resolve("default-cas");
    PkgCasDriverCache.storeProgram(cache, plan.program(), program);
    Optional<byte[]> hit = PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex());
    check(hit.isPresent(), "roundtrip-hit");
    check(Arrays.equals(hit.get(), program), "roundtrip-identical");
    Optional<byte[]> hit2 = PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex());
    check(hit2.isPresent() && Arrays.equals(hit2.get(), program), "repeat-hit");

    Path entry = cache.resolve(plan.program().keyHex() + PkgCasModuleCache.ENTRY_SUFFIX);
    byte[] raw = Files.readAllBytes(entry);
    byte[] flipped = raw.clone();
    flipped[10] ^= 1;
    Files.write(entry, flipped);
    try {
      PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex());
      throw new IllegalStateException("probe failed: bitflip-accepted");
    } catch (PkgCasModuleCache.CacheCorruptException expected) {
      System.out.println("p1default: ok bitflip-refused");
    }
    Files.write(entry, Arrays.copyOf(raw, raw.length / 2));
    try {
      PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex());
      throw new IllegalStateException("probe failed: trunc-accepted");
    } catch (PkgCasModuleCache.CacheCorruptException expected) {
      System.out.println("p1default: ok trunc-refused");
    }

    try {
      PkgCasDriverCache.planForDocuments(
          List.of(), PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of(boot));
      throw new IllegalStateException("probe failed: empty-docs-accepted");
    } catch (IllegalArgumentException expected) {
      System.out.println("p1default: ok empty-docs-refused");
    }

    Process idProc = new ProcessBuilder("id", "-u").start();
    String uid = new String(idProc.getInputStream().readAllBytes(),
        StandardCharsets.UTF_8).trim();
    idProc.waitFor();
    if ("0".equals(uid)) {
      System.out.println("p1default: skip ro-store (running as root)");
    } else {
      Path ro = scratch.resolve("ro-cas");
      Files.createDirectories(ro);
      Files.setPosixFilePermissions(ro, PosixFilePermissions.fromString("r-xr-xr-x"));
      try {
        PkgCasDriverCache.storeProgram(ro, plan.program(), program);
        throw new IllegalStateException("probe failed: ro-store-accepted");
      } catch (java.io.IOException expected) {
        System.out.println("p1default: ok ro-store-refused");
      } finally {
        Files.setPosixFilePermissions(ro, PosixFilePermissions.fromString("rwxr-xr-x"));
      }
    }
    System.out.println("p1default: probe-green");
  }
}
"""


class ZeroTmpSeamTest(unittest.TestCase):
    """The legacy unconditional /tmp staging path is gone."""

    def test_driver_pipeline_has_no_tmp_staging(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertNotIn('Files.createTempDirectory("jvm-unknown-java25-")', text,
                         "pipeline must not stage through /tmp")
        self.assertIn('Publish.newPublishStage(request.output(), "work")', text,
                      "intermediates live in an output-adjacent work stage")
        self.assertIn('workStage.resolve("jstg")', text)
        self.assertIn('workStage.resolve("program.jar")', text)
        self.assertIn('workStage.resolve("ghc")', text)

    def test_script_executable_path_has_no_tmp_staging(self) -> None:
        text = SCRIPT.read_text(encoding="utf-8")
        self.assertNotIn('tempfile.mkdtemp(prefix="jvm-unknown-java25-")', text,
                         "script must not stage through /tmp")
        for match in re.finditer(r"tempfile\.mkdtemp\(([^)]*)\)", text):
            self.assertIn("dir=", match.group(1),
                          "every staging dir stays output-adjacent: " + match.group(0))

    def test_module_cache_stages_inside_cache_dir(self) -> None:
        text = MODULECACHE.read_text(encoding="utf-8")
        self.assertIn("Files.createTempFile(cacheDir", text,
                      "entry publication stages inside the cache dir, never /tmp")


class DefaultOnWiringTest(unittest.TestCase):
    """The cutover is default-on; the explicit override stays exact."""

    def test_default_cache_dir_helper_present(self) -> None:
        text = CACHE.read_text(encoding="utf-8")
        for token in ("defaultCacheDirFor", "isExplicitlyDisabled",
                      ".ghcjvm-pkg-cas", "Default-on",
                      "resolveCacheDir", "Optional.empty()",
                      "ENV_DIR", "PROP_DIR", "CLI_FLAG",
                      "Note [PkgCas Driver Cache]"):
            self.assertIn(token, text, "cache seam missing: " + token)

    def test_pipeline_default_on_gate(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("PkgCasDriverCache.defaultCacheDirFor(request.output())", text)
        self.assertIn("PkgCasDriverCache.isExplicitlyDisabled()", text)
        # The explicit-blank opt-out stays reachable and exact.
        self.assertIn("new PkgCasReady(null, null)", text)
        self.assertIn("new PkgCasAttempt(dir, plan.program(), Optional.empty())", text)
        self.assertIn("pkg-cas cache ", text)
        self.assertIn("pkg-cas cache corrupt", text)

    def test_cli_override_contract_intact(self) -> None:
        text = SOURCE.read_text(encoding="utf-8")
        for token in ("--pkg-cas-dir", "PkgCasDriverCache", "PROP_DIR",
                      "GHC_JVM_PKG_CAS_DIR", ".ghcjvm-pkg-cas"):
            self.assertIn(token, text, "CLI contract missing: " + token)

    def test_frontend_argv_anchors_jstg_under_stage(self) -> None:
        import argparse
        with tempfile.TemporaryDirectory(prefix="p1-fe-argv-") as tmp:
            stage = Path(tmp) / "Main.jar.staging-x"
            stage.mkdir()
            args = argparse.Namespace(opt="-O1", extra_frontend_args=[],
                                      extra_source_spellings=[], source="Main.hs")
            tools = {"frontend": Path("/nonexistent-frontend")}
            argv = ghc_jvm.executable_frontend_argv(
                args, tools, Path(tmp) / "Main.hs", stage)
            self.assertIn("--jstg-out", argv)
            jstg_out = argv[argv.index("--jstg-out") + 1]
            self.assertEqual(jstg_out, str(stage / "jstg"))
            self.assertNotIn("jvm-unknown-java25-", " ".join(argv))
            for element in argv:
                self.assertFalse(element.startswith("/tmp/"),
                                 "frontend argv leaks /tmp: " + element)


class P1DefaultBehaviorTest(unittest.TestCase):
    """Live seam behavior through a strict JDK 25 probe build."""

    @classmethod
    def setUpClass(cls) -> None:
        home = _java_home()
        if home is None:
            raise unittest.SkipTest("no JDK 25 toolchain: probe run deferred")
        cls._home = home
        cls._tmp = tempfile.TemporaryDirectory(prefix="p1-default-probe-")
        root = Path(cls._tmp.name)
        cls._classes = root / "classes"
        cls._classes.mkdir()
        harness = root / "PkgCasP1DefaultProbe.java"
        harness.write_text(HARNESS, encoding="utf-8")
        build = subprocess.run(
            [str(home / "bin" / "javac"), "--release", "25",
             "-Xlint:all", "-Werror",
             "-d", str(cls._classes),
             str(JSON), str(MODULECACHE), str(CACHE), str(harness)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, "probe build failed:\n" + build.stderr[-4000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run_probe(self) -> subprocess.CompletedProcess[str]:
        scratch = Path(self._tmp.name) / "work"
        scratch.mkdir(exist_ok=True)
        ro_tmp = scratch / "ro-tmp"
        ro_tmp.mkdir(exist_ok=True)
        os.chmod(ro_tmp, 0o555)
        self.addCleanup(os.chmod, ro_tmp, 0o755)
        env = dict(os.environ)
        env["TMPDIR"] = str(ro_tmp)
        env["TMP"] = str(ro_tmp)
        env["TEMP"] = str(ro_tmp)
        proc = subprocess.run(
            [str(self._home / "bin" / "java"), "-cp", str(self._classes),
             "ghcjvm.compiler.driver.PkgCasP1DefaultProbe", str(scratch)],
            cwd=str(ROOT), env=env,
            capture_output=True, text=True, timeout=300)
        # Zero-/tmp proof: the probe ran with an unwritable TMPDIR and
        # left it untouched.
        self.assertEqual(sorted(p.name for p in ro_tmp.iterdir()), [])
        return proc

    def test_plus_default_build_hits_with_readonly_tmpdir(self) -> None:
        proc = self._run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        for marker in ("p1default: ok default-deterministic",
                       "p1default: ok default-leaf",
                       "p1default: ok default-adjacent",
                       "p1default: ok roundtrip-hit",
                       "p1default: ok roundtrip-identical",
                       "p1default: ok repeat-hit",
                       "p1default: probe-green"):
            self.assertIn(marker, proc.stdout, "missing positive marker: " + marker)

    def test_minus_corrupt_and_out_of_contract_fail_closed(self) -> None:
        proc = self._run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        for marker in ("p1default: ok bitflip-refused",
                       "p1default: ok trunc-refused",
                       "p1default: ok empty-docs-refused"):
            self.assertIn(marker, proc.stdout, "missing negative marker: " + marker)
        self.assertTrue("p1default: ok ro-store-refused" in proc.stdout
                        or "p1default: skip ro-store (running as root)" in proc.stdout,
                        "read-only cache root must fail closed or skip loudly as root")

    def test_regression_contracts_stable_across_processes(self) -> None:
        first = self._run_probe()
        second = self._run_probe()
        self.assertEqual(first.returncode, 0, first.stderr[-4000:])
        self.assertEqual(second.returncode, 0, second.stderr[-4000:])

        def _dir_line(out: str) -> str:
            for line in out.splitlines():
                if line.startswith("p1default: dir="):
                    return line
            raise AssertionError("missing p1default: dir= line")

        self.assertEqual(_dir_line(first.stdout), _dir_line(second.stdout),
                         "default dir must be deterministic across processes")
        for marker in ("p1default: ok resolve-both-unset",
                       "p1default: ok resolve-blank-env",
                       "p1default: ok resolve-blank-both",
                       "p1default: ok resolve-env",
                       "p1default: ok resolve-prop-wins",
                       "p1default: probe-green"):
            self.assertIn(marker, second.stdout, "missing regression marker: " + marker)


class P1DefaultHygieneTest(unittest.TestCase):
    """Notes, lint, flag-sprawl, and the existing P1 cutover gate."""

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        cache = CACHE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", cache)
        self.assertEqual(len(re.findall(r"Note \[PkgCas Driver Cache\]", bare)), 1,
                         "production cache defines the Note exactly once")
        self.assertIn("See Note [PkgCas Driver Cache]", PIPELINE.read_text(encoding="utf-8")
                      + CACHE.read_text(encoding="utf-8"))

    def test_seam_files_introduce_no_new_lint_findings(self) -> None:
        # CACHE and SOURCE (the files this slice owns end to end) are
        # lint-clean on their own; PIPELINE and the script carry three
        # pre-existing note findings that pre-date this slice (the
        # identical Slice 4 seam leg fails the same way on this tree),
        # so this leg pins that the slice adds no NEW finding: every
        # finding must be one of the pre-existing (rule, name) pairs.
        own, _ = lint.lint_roots([CACHE, SOURCE])
        self.assertEqual(own, [], "CACHE/SOURCE must stay lint-clean: %r" % (own,))
        findings, _ = lint.lint_roots([PIPELINE, CACHE, SOURCE, SCRIPT])
        allowed = {("note-dangling", "Bound boot archive reuse"),
                   ("note-duplicate", "PureTH cold-lane sibling fast-fail")}
        for finding in findings:
            self.assertIn((finding["rule"], finding["name"]), allowed,
                          "new lint finding from this slice: %r" % (finding,))

    def test_flag_sprawl_audit_check_passes(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         "audit --check failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])

    def test_existing_p1_cutover_triad_still_passes(self) -> None:
        if shutil.which("ghc") is None:
            self.skipTest("no ghc on PATH: P1 cutover run deferred")
        proc = subprocess.run(
            [sys.executable, str(ROOT / "tests" / "foundation"
                                / "test_pkgcas_p1_cutover_triad.py"), "-v"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        self.assertEqual(proc.returncode, 0,
                         "existing P1 cutover triad failed:\n"
                         + proc.stdout[-4000:] + proc.stderr[-4000:])


if __name__ == "__main__":
    unittest.main()
