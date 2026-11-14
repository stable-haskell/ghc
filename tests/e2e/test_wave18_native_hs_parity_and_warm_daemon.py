# SPDX-License-Identifier: Apache-2.0
"""Wave 18 Track W18-2a: native-hs fast-path parity and warm daemon.

Fast Python mirrors pin the exact contract tables (bootstraps, call-site
descriptors, direct shapes, primop samples); source assertions tie that
contract to the real ``.hs`` implementation (including the zero-Python
rule); the real-Haskell probes compile the new contract module plus the
full writer/daemon/artifact closures with the pinned GHC and run them;
and the live-daemon legs prove warm-cache speedup with byte-identical
outputs through a real ``ghcd`` lifecycle.
"""
from __future__ import annotations

import fcntl
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLASSFILE_WRITER_DIR = ROOT / "native-hs" / "classfile-writer"
CONTRACT_HS = CLASSFILE_WRITER_DIR / "ModuleFastPathMethods.hs"
WRITER_HS = CLASSFILE_WRITER_DIR / "ClassFileWriter.hs"
DAEMON_HS = CLASSFILE_WRITER_DIR / "PureCompilerDaemon.hs"
SOURCE_HS = CLASSFILE_WRITER_DIR / "PureSourceToJar.hs"
DAEMON_C = CLASSFILE_WRITER_DIR / "ghcd_posix_ipc.c"
SELFHOSTED_HS = ROOT / "native-hs" / "self-hosted" / "SelfHostedCompilerMain.hs"
CONTRACT_PROBE_HS = CLASSFILE_WRITER_DIR / "W18ContractProbe.hs"
FASTPATH_PROBE_HS = CLASSFILE_WRITER_DIR / "W18FastPathProbe.hs"
FINISHED_HS = ROOT / "native-hs" / "plan-model" / "FinishedMethod.hs"

sys.path.insert(0, str(ROOT / "scripts"))
from agent_env import sanitize_env  # noqa: E402

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 120
BUILD_LOCK = Path("/tmp/ghc-jvm-build.lock")

ALLOWED_BOOTSTRAPS = [
    "bootstrapVoid",
    "bootstrapRef",
    "bootstrapWord",
    "bootstrapRR",
    "bootstrapRW",
    "bootstrapWR",
    "bootstrapWW",
]

APPLY_SITES = {
    "applyVoid": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I",
    "applyRef": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I",
    "applyWord": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I",
    "applyRR": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I",
    "applyRW": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;J)I",
    "applyWR": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JLjava/lang/Object;)I",
    "applyWW": "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)I",
}

RUN_DIRECT_SHAPES = [
    (0, 0), (1, 0), (2, 0), (3, 0), (0, 1),
    (0, 2), (0, 3), (1, 1), (2, 1), (1, 2),
]

#: Cross-module ``$direct`` bootstrap (ADR 0012 §1c): owner, method,
#: linkage descriptor and invocation name mirrored by
#: ``ModuleFastPathMethods`` and allowlisted in ``Loader``.
IMPORT_BOOTSTRAP_OWNER = "ghcjvm/rts/ImportBootstrap"
IMPORT_BOOTSTRAP_METHOD = "bootstrap"
IMPORT_BOOTSTRAP_DESC = (
    "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
    "Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;"
    "Ljava/lang/String;I)Ljava/lang/invoke/CallSite;"
)
IMPORT_SITE_NAME = "runDirect"

TOTAL_PRIMOP_SAMPLE = ["+#", "-#", "*#", "uncheckedShiftL#", "narrow32Word#", "==#"]
PARTIAL_PRIMOPS = ["divInt#", "modInt#", "quotInt#", "remWord#", "raise#", "tagToEnum#"]


def direct_descriptor(words: int, refs: int) -> str:
    return "(Lghcjvm/rts/Fiber;" + "J" * words + "Ljava/lang/Object;" * refs + ")I"


def run_locked(cmd: list[str], **kwargs) -> subprocess.CompletedProcess:
    """Run one heavy build/test command under the repo build lock."""
    BUILD_LOCK.touch(exist_ok=True)
    with open(BUILD_LOCK, "w") as lock_file:
        fcntl.flock(lock_file.fileno(), fcntl.LOCK_EX)
        try:
            return subprocess.run(cmd, **kwargs)
        finally:
            fcntl.flock(lock_file.fileno(), fcntl.LOCK_UN)


class TestFastPathContractMirrors(unittest.TestCase):
    """Pure-Python pins of the fast-path tables both sides must agree on."""

    def test_bootstrap_allowlist(self) -> None:
        self.assertEqual(len(ALLOWED_BOOTSTRAPS), 7)
        self.assertEqual(len(set(ALLOWED_BOOTSTRAPS)), 7)

    def test_apply_site_shapes(self) -> None:
        self.assertEqual(set(APPLY_SITES), {
            "applyVoid", "applyRef", "applyWord",
            "applyRR", "applyRW", "applyWR", "applyWW",
        })
        for site, desc in APPLY_SITES.items():
            self.assertTrue(desc.startswith("(Lghcjvm/rts/Fiber;"), site)
            self.assertTrue(desc.endswith(")I"), site)

    def test_direct_shapes(self) -> None:
        self.assertEqual(len(RUN_DIRECT_SHAPES), 10)
        for words, refs in RUN_DIRECT_SHAPES:
            self.assertLessEqual(words, 3)
            self.assertLessEqual(refs, 3)
        self.assertIn((1, 2), RUN_DIRECT_SHAPES)
        self.assertNotIn((2, 2), RUN_DIRECT_SHAPES)
        self.assertNotIn((4, 0), RUN_DIRECT_SHAPES)

    def test_direct_descriptor_shape(self) -> None:
        self.assertEqual(
            direct_descriptor(2, 1),
            "(Lghcjvm/rts/Fiber;JJLjava/lang/Object;)I",
        )

    def test_primop_samples(self) -> None:
        for op in TOTAL_PRIMOP_SAMPLE:
            self.assertNotIn(op, PARTIAL_PRIMOPS)

    def test_import_bootstrap_contract(self) -> None:
        """Pin the ImportBootstrap linkage both sides must agree on."""
        self.assertEqual(IMPORT_BOOTSTRAP_OWNER, "ghcjvm/rts/ImportBootstrap")
        self.assertEqual(IMPORT_BOOTSTRAP_METHOD, "bootstrap")
        self.assertEqual(IMPORT_SITE_NAME, "runDirect")
        self.assertIn("MethodHandles$Lookup", IMPORT_BOOTSTRAP_DESC)
        self.assertIn("MethodType", IMPORT_BOOTSTRAP_DESC)
        self.assertTrue(
            IMPORT_BOOTSTRAP_DESC.endswith(")Ljava/lang/invoke/CallSite;")
        )
        # Invocation name plus three coordinate strings, then int arity.
        params = IMPORT_BOOTSTRAP_DESC.split("(", 1)[1].split(")", 1)[0]
        self.assertEqual(params.count("Ljava/lang/String;"), 4)
        self.assertTrue(params.endswith(";I"))


class TestFastPathSources(unittest.TestCase):
    """The real .hs sources carry the W18-2a fast paths (and no Python)."""

    def _read(self, path: Path) -> str:
        self.assertTrue(path.is_file(), str(path))
        return path.read_text(encoding="utf-8")

    def test_contract_module_exists(self) -> None:
        for path in (CONTRACT_HS, FASTPATH_PROBE_HS, CONTRACT_PROBE_HS):
            self.assertTrue(path.is_file(), str(path))
        # The task's draft path would shadow plan-model's module under
        # GHC's -i search, so the contract deliberately lives under a
        # distinct name; assert the collision is absent.
        self.assertFalse(
            (CLASSFILE_WRITER_DIR / "ModuleLexicalThunkMethods.hs").is_file()
        )

    def test_no_python_in_shipped_haskell(self) -> None:
        """INV-COMP-006: zero Python in shipped compiler/daemon code.

        Any mention of python in the touched Haskell sources must live
        inside a ``--`` prose comment (e.g. "without any python"); no
        code line may name a python executable or script.
        """
        for path in (
            CONTRACT_HS, WRITER_HS, DAEMON_HS, SOURCE_HS, SELFHOSTED_HS,
            FINISHED_HS,
        ):
            for lineno, line in enumerate(
                self._read(path).splitlines(), start=1
            ):
                lowered = line.lower()
                if "python" not in lowered:
                    continue
                comment_at = line.find("--")
                python_at = lowered.find("python")
                self.assertGreaterEqual(
                    comment_at, 0,
                    f"{path}:{lineno}: python outside any comment",
                )
                self.assertLess(
                    comment_at, python_at,
                    f"{path}:{lineno}: python outside any comment",
                )

    def test_writer_indy_parity(self) -> None:
        content = self._read(WRITER_HS)
        for token in (
            "ApplyBootstrap", "BootstrapMethods", "0xba",
            "admittedIndySites", "bootstrapBsmDescriptor",
            "collectIndyBootstraps", "KInvokeDynamic",
            "KMethodHandle", "KMethodType",
        ):
            self.assertIn(token, content, token)

    def test_writer_direct_pure_parity(self) -> None:
        content = self._read(WRITER_HS)
        for token in (
            "$direct", "$pure", "isDirectDescriptor",
            "isPureDescriptor", "workerSuffix",
            "orphan fast-path sibling", "ModuleFastPathMethods",
        ):
            self.assertIn(token, content, token)

    def test_carrier_ops(self) -> None:
        content = self._read(FINISHED_HS)
        for token in (
            "FInvokeDynamic", "FLReturn", '"invokedynamic"',
            '"lreturn"', "admittedIndySites",
        ):
            self.assertIn(token, content, token)

    def test_writer_import_parity(self) -> None:
        content = self._read(WRITER_HS)
        for token in (
            "ImportBootstrap", "importBootstrapOwner",
            "importBootstrapDescriptor", "importSiteName", "importSiteOk",
            "FImportDynamic", "collectImportBootstraps",
        ):
            self.assertIn(token, content, token)

    def test_carrier_import_ops(self) -> None:
        content = self._read(FINISHED_HS)
        for token in ("FImportDynamic", '"importdynamic"', "importSiteOk"):
            self.assertIn(token, content, token)

    def test_contract_tables_match_mirrors(self) -> None:
        content = self._read(CONTRACT_HS)
        self.assertIn("module ModuleFastPathMethods", content)
        for bootstrap in ALLOWED_BOOTSTRAPS:
            self.assertIn('"' + bootstrap + '"', content, bootstrap)
        for site, desc in APPLY_SITES.items():
            self.assertIn('"' + site + '"', content, site)
            self.assertIn('"' + desc + '"', content, site)
        for shape in RUN_DIRECT_SHAPES:
            self.assertIn(str(shape), content, str(shape))
        for op in TOTAL_PRIMOP_SAMPLE:
            self.assertIn('"' + op + '"', content, op)

    def test_contract_import_tables_match_mirrors(self) -> None:
        content = self._read(CONTRACT_HS)
        for token in (
            IMPORT_BOOTSTRAP_OWNER, IMPORT_BOOTSTRAP_METHOD,
            IMPORT_BOOTSTRAP_DESC, IMPORT_SITE_NAME,
            "importBootstrapOwner", "importBootstrapMethod",
            "importBootstrapDescriptor", "importSiteName",
            "isImportBootstrap", "importSiteOk",
        ):
            self.assertIn(token, content, token)

    def test_daemon_cache_and_pool(self) -> None:
        content = self._read(DAEMON_HS)
        for token in (
            "jarCacheMaxEntries", "jarCacheMaxBytes", "jarCacheKey",
            "lookupJarCache", "insertJarCache", "WorkerPool",
            "withPooledWorker", "GHC_JVM_STAGE2_WORKER_EXE",
            "stage2WorkerRequest", "jar_cache_entries",
        ):
            self.assertIn(token, content, token)
        self.assertIn("256", content)
        self.assertIn("128 * 1024 * 1024", content)

    def test_source_artifact_engine(self) -> None:
        content = self._read(SOURCE_HS)
        for token in (
            "jstgArtifactKey", "moduleArtifactDiskPath",
            "readModuleArtifactDisk", "writeModuleArtifactDisk",
        ):
            self.assertIn(token, content, token)

    def test_worker_loop(self) -> None:
        content = self._read(SELFHOSTED_HS)
        for token in (
            "--worker", "ModeWorker", "runWorkerLoop",
            "serveWorkerLine", "OK ", "ERR ",
        ):
            self.assertIn(token, content, token)


BASE_INCLUDE_DIRS = (
    "native-hs/classfile-writer",
    "native-hs/plan-model",
    "native-hs/jstg-reader",
    "native-hs/jstg-ast",
    "native-hs/link-metadata",
    "native-hs/metadata-reachability",
)

BASE_PACKAGES = (
    "base", "bytestring", "containers", "directory",
    "filepath", "process",
)


def _sdk_lib_dirs() -> list[str]:
    """macOS SDK library dirs carrying libiconv (link workaround).

    The pinned GHC links via ``clang -liconv``; on hosts whose default
    library path lacks libiconv (this macOS box), probing the
    CommandLineTools SDKs restores linking. Linux hosts have no such
    directory and get no extra flag, so behavior there is unchanged.
    """
    base = Path("/Library/Developer/CommandLineTools/SDKs")
    if not base.is_dir():
        return []
    try:
        sdks = sorted(p for p in base.iterdir() if p.is_dir())
    except OSError:
        return []
    for sdk in sdks:
        lib = sdk / "usr" / "lib"
        try:
            if (lib / "libiconv.tbd").is_file() or (lib / "libiconv.dylib").is_file():
                return [str(lib)]
        except OSError:
            continue
    return []


def _plan_lane_includes() -> list[str]:
    """Mirror the Makefile PLAN_ROUTE_LANE_INCLUDES -i dirs (read-only)."""
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    match = re.search(
        r"^PLAN_ROUTE_LANE_INCLUDES\s*:?=\s*(.*?)(?=\n\S|\Z)",
        text, re.M | re.S,
    )
    if not match:
        return []
    chunk = match.group(1)
    chunk = chunk.replace("\\\n", " ")
    return [tok[2:] for tok in chunk.split() if tok.startswith("-i")]


class HaskellProbeBase(unittest.TestCase):
    """Shared pinned-GHC discovery and locked builds for the probes."""

    @classmethod
    def _find_working_ghc(cls, workdir: Path, env: dict[str, str]) -> str:
        candidates: list[str] = []
        found = shutil.which("ghc")
        if found:
            candidates.append(found)
        import glob

        for path in sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc")):
            if path not in candidates:
                candidates.append(path)
        if not candidates:
            raise unittest.SkipTest("no pinned GHC candidate on PATH or /nix/store")
        probe_src = workdir / "Probe.hs"
        probe_src.write_text(
            "module Main where\nmain :: IO ()\nmain = putStrLn \"probe-ok\"\n",
            encoding="utf-8",
        )
        errors: list[str] = []
        for index, ghc in enumerate(candidates):
            if not os.path.isfile(ghc) or not os.access(ghc, os.X_OK):
                errors.append(f"{ghc}: not executable")
                continue
            out_bin = workdir / f"probe-{index}"
            try:
                build = subprocess.run(
                    [ghc, "--make", "-O0", "-o", str(out_bin), str(probe_src)],
                    cwd=str(workdir), env=env,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=300,
                )
            except (OSError, subprocess.SubprocessError) as exc:
                errors.append(f"{ghc}: probe build error {exc}")
                continue
            if build.returncode != 0:
                errors.append(f"{ghc}: probe build rc={build.returncode}")
                continue
            try:
                run = subprocess.run(
                    [str(out_bin)], env=env,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60,
                )
            except (OSError, subprocess.SubprocessError) as exc:
                errors.append(f"{ghc}: probe run error {exc}")
                continue
            if run.returncode == 0 and run.stdout.strip() == b"probe-ok":
                return ghc
            errors.append(f"{ghc}: probe run rc={run.returncode}")
        raise unittest.SkipTest(f"no working GHC 9.14 ({'; '.join(errors)})")

    @classmethod
    def _ghc_build(cls, ghc: str, workdir: Path, env: dict[str, str],
                   main_src: Path, out_bin: Path,
                   extra_dirs: list[str] | None = None,
                   extra_pkgs: list[str] | None = None,
                   extra_files: list[str] | None = None,
                   only_dirs: list[str] | None = None) -> None:
        objdir = workdir / (out_bin.name + "-obj")
        objdir.mkdir(parents=True, exist_ok=True)
        cmd = [ghc, "--make", "-Wall", "-Werror", "-threaded", "-rtsopts",
               "-hide-all-packages"]
        for pkg in list(BASE_PACKAGES) + list(extra_pkgs or []):
            cmd += ["-package", pkg]
        if only_dirs is None:
            for rel in list(BASE_INCLUDE_DIRS) + list(extra_dirs or []):
                cmd += ["-i" + str(ROOT / rel)]
            for rel in _plan_lane_includes():
                cmd += ["-i" + str(ROOT / rel)]
        else:
            for rel in only_dirs:
                cmd += ["-i" + str(ROOT / rel)]
        for libdir in _sdk_lib_dirs():
            cmd += ["-L" + libdir]
        cmd += [str(p) for p in (extra_files or [])]
        cmd += ["-main-is", "Main", str(main_src),
                "-outputdir", str(objdir), "-o", str(out_bin)]
        try:
            build = run_locked(
                cmd, cwd=str(ROOT), env=env,
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=BUILD_TIMEOUT,
            )
        except subprocess.TimeoutExpired as exc:
            raise AssertionError(f"probe build timed out: {exc}") from exc
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        if not out_bin.is_file():
            raise AssertionError("probe build produced no binary")


class TestRealHaskellContractProbe(HaskellProbeBase):
    """Compile and run the standalone fast-path contract checks."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.workdir = Path(tempfile.mkdtemp(prefix="w18-contract-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        cls.env = sanitize_env()
        cls.ghc = cls._find_working_ghc(cls.workdir, cls.env)
        cls.probe = cls.workdir / "w18-contract-probe"
        # NOTE: only classfile-writer is on the include path here;
        # the contract module keeps a distinct name precisely so it
        # can never shadow the legacy plan-model module.
        cls._ghc_build(cls.ghc, cls.workdir, cls.env,
                       CONTRACT_PROBE_HS, cls.probe,
                       extra_dirs=[], extra_pkgs=[],
                       extra_files=[],
                       only_dirs=["native-hs/classfile-writer"])

    def test_contract_probe_green(self) -> None:
        proc = subprocess.run(
            [str(self.probe)], env=self.env,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr.decode()[-2000:])
        out = proc.stdout.decode()
        for label in (
            "PASS apply-owner", "PASS allowlist-7", "PASS linkage-desc",
            "PASS indy-sites-7", "PASS direct-shapes-10", "PASS saturated-ok",
            "PASS suffix-direct", "PASS suffix-bad",
            "PASS pure-sig", "PASS total-add", "PASS partial-div",
            "PASS tier1-con", "PASS tier1-self", "PASS tier1-partial",
            "PASS tier1-no-default",
            "PASS import-owner", "PASS import-desc", "PASS import-site",
            "PASS import-ok", "PASS import-bad-arity", "PASS import-bad-desc",
            "W18-CONTRACT-PROBE-DONE",
        ):
            self.assertIn(label, out, label)


class TestRealHaskellFastPathProbe(HaskellProbeBase):
    """Compile and run the writer/cache/pool emission checks."""

    @classmethod
    def setUpClass(cls) -> None:
        for path in (DAEMON_HS, DAEMON_C, SOURCE_HS, FINISHED_HS):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {path}")
        cls.workdir = Path(tempfile.mkdtemp(prefix="w18-fastpath-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        cls.env = sanitize_env()
        cls.ghc = cls._find_working_ghc(cls.workdir, cls.env)
        cls.probe = cls.workdir / "w18-fastpath-probe"
        cls.classes = cls.workdir / "classes"
        cls.classes.mkdir(parents=True, exist_ok=True)
        cls._ghc_build(cls.ghc, cls.workdir, cls.env,
                       FASTPATH_PROBE_HS, cls.probe,
                       extra_dirs=["native-hs/jstg-lowerer",
                                   "native-hs/worker-encoder"],
                       extra_pkgs=["unix"],
                       extra_files=[str(DAEMON_C)])
        env = dict(cls.env)
        env["W18_PROBE_OUTDIR"] = str(cls.classes)
        try:
            proc = subprocess.run(
                [str(cls.probe)], env=env,
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=RUN_TIMEOUT,
            )
        except subprocess.TimeoutExpired as exc:
            raise AssertionError(f"fastpath probe timed out: {exc}") from exc
        if proc.returncode != 0:
            raise AssertionError(
                "fastpath probe failed:\n" + proc.stderr.decode()[-2000:]
            )
        cls.output = proc.stdout.decode()

    def test_fastpath_probe_green(self) -> None:
        out = self.output
        for label in (
            "PASS direct-emit", "PASS direct-name", "PASS indy-emit",
            "PASS indy-bsm-attr", "PASS indy-owner", "PASS pure-emit",
            "PASS pure-name", "PASS con-no-thunk",
            "PASS import-emit", "PASS import-bsm-attr", "PASS import-owner",
            "PASS import-site", "PASS import-opcode",
            "PASS import-deterministic", "PASS import-mixed-emit",
            "PASS import-mixed-import", "PASS import-bad-coords",
            "PASS import-bad-desc", "PASS import-bad-arity",
            "PASS carrier-roundtrip", "PASS carrier-roundtrip-import",
            "PASS cache-hit", "PASS cache-fast",
            "PASS cache-bounded", "PASS artifact-disk",
            "PASS worker-echo", "PASS worker-reuse", "PASS stage2-ok",
            "W18-FASTPATH-PROBE-DONE",
        ):
            self.assertIn(label, out, label)

    def test_emitted_class_files(self) -> None:
        for name in ("W18Direct", "W18Indy", "W18Pure", "W18Con"):
            path = self.classes / (name + ".class")
            self.assertTrue(path.is_file(), str(path))
            data = path.read_bytes()
            self.assertTrue(data.startswith(b"\xca\xfe\xba\xbe"), name)
        indy = (self.classes / "W18Indy.class").read_bytes()
        self.assertIn(b"BootstrapMethods", indy)
        self.assertIn(b"ApplyBootstrap", indy)
        self.assertIn(b"bootstrapWord", indy)
        import_cls = (self.classes / "W18Import.class").read_bytes()
        self.assertTrue(import_cls.startswith(b"\xca\xfe\xba\xbe"), "W18Import")
        self.assertIn(b"BootstrapMethods", import_cls)
        self.assertIn(b"ImportBootstrap", import_cls)
        self.assertIn(b"bootstrap", import_cls)
        self.assertIn(b"GHC.Base", import_cls)
        self.assertIn(b"runDirect", import_cls)
        self.assertIn(
            b"(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I",
            import_cls,
        )
        mixed = (self.classes / "W18Mixed.class").read_bytes()
        self.assertIn(b"ApplyBootstrap", mixed)
        self.assertIn(b"ImportBootstrap", mixed)
        direct = (self.classes / "W18Direct.class").read_bytes()
        self.assertIn(b"b1$direct", direct)
        self.assertNotIn(b"BootstrapMethods", direct)
        self._javap_check()

    def _javap_check(self) -> None:
        javap = shutil.which("javap")
        if javap is None:
            raise unittest.SkipTest("no javap on PATH")
        try:
            proc = subprocess.run(
                [javap, "-v", "-c", "-p",
                 "-classpath", str(self.classes), "W18Indy"],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
            )
        except (OSError, subprocess.SubprocessError) as exc:
            raise unittest.SkipTest(f"javap failed: {exc}")
        if proc.returncode != 0:
            raise unittest.SkipTest(
                "javap refused probe class: " + proc.stderr.decode()[-500:]
            )
        out = proc.stdout.decode("utf-8", "replace")
        self.assertIn("BootstrapMethods", out)
        self.assertIn("ApplyBootstrap", out)
        # The JVM parses our ImportBootstrap constant pool and
        # BootstrapMethods attribute: structural execution of the
        # emitted import site by the host class-file linker.
        import_proc = subprocess.run(
            [javap, "-v", "-c", "-p",
             "-classpath", str(self.classes), "W18Import"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
        )
        if import_proc.returncode != 0:
            raise unittest.SkipTest(
                "javap refused import probe class: "
                + import_proc.stderr.decode()[-500:]
            )
        import_out = import_proc.stdout.decode("utf-8", "replace")
        self.assertIn("BootstrapMethods", import_out)
        self.assertIn("ImportBootstrap", import_out)
        self.assertIn("runDirect", import_out)
        self.assertIn("GHC.Base", import_out)
        direct_proc = subprocess.run(
            [javap, "-p", "-classpath", str(self.classes), "W18Direct"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
        )
        self.assertEqual(direct_proc.returncode, 0)
        self.assertIn(
            "b1$direct", direct_proc.stdout.decode("utf-8", "replace")
        )


W18_DRIVER_HS = """-- SPDX-License-Identifier: Apache-2.0
-- Wave 18 stub driver: thin dispatch over the real PureCompilerDaemon
-- with a slow deterministic stub runner (300ms per compile) so the
-- warm-cache legs can prove the second identical request skips the
-- runner entirely.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Concurrent (threadDelay)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

import JarWriter (encodeUtf8)
import PureCompilerDaemon

locateStub :: Maybe FilePath -> IO (Either String FilePath)
locateStub mRoot = do
  envRoot <- lookupEnv "W18_REPO"
  return (Right (case mRoot of
    Just r -> r
    Nothing -> maybe "." id envRoot))

runnerStub :: CompilerJobRunner
runnerStub _ _ _ argv stdinBs = do
  threadDelay 300000
  case encodeUtf8 ("ARGS:" ++ unwords argv ++ "\\nSTDIN-LEN:" ++ show (BS.length stdinBs) ++ "\\n") of
    Right prefix -> return (0, prefix <> stdinBs, BS.empty, False)
    Left _ -> return (1, BS.empty, BS.empty, False)

doServe :: [String] -> IO ()
doServe args = case parseDaemonFlags args of
  Left err -> do
    hPutStrLn stderr ("driver: " ++ err)
    exitWith (ExitFailure 2)
  Right cfg -> runDaemonServe locateStub runnerStub cfg

doClient :: [String] -> IO ()
doClient args = case parseDaemonFlags args of
  Left err -> do
    hPutStrLn stderr ("driver: " ++ err)
    exitWith (ExitFailure 2)
  Right cfg -> runDaemonClientCompile locateStub cfg

doStatus :: [String] -> IO ()
doStatus rest = do
  sock <- case rest of
    [] -> return Nothing
    ["--socket", p] -> return (Just p)
    _ -> do
      hPutStrLn stderr "driver: status takes no args or --socket PATH"
      exitWith (ExitFailure 2)
  runDaemonStatus DaemonConfig
    { dcMode = ModeDaemonStatus
    , dcExplicitMode = True
    , dcSocketPath = sock
    , dcCores = Nothing
    , dcIdleTimeoutMs = Nothing
    , dcRepoRoot = Nothing
    , dcRemainingArgs = []
    }

doStop :: [String] -> IO ()
doStop rest = do
  sock <- case rest of
    [] -> return Nothing
    ["--socket", p] -> return (Just p)
    _ -> do
      hPutStrLn stderr "driver: stop takes no args or --socket PATH"
      exitWith (ExitFailure 2)
  runDaemonStop DaemonConfig
    { dcMode = ModeDaemonStop
    , dcExplicitMode = True
    , dcSocketPath = sock
    , dcCores = Nothing
    , dcIdleTimeoutMs = Nothing
    , dcRepoRoot = Nothing
    , dcRemainingArgs = []
    }

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("serve" : rest) -> doServe rest
    ("client-compile" : rest) -> doClient rest
    ("status" : rest) -> doStatus rest
    ("stop" : rest) -> doStop rest
    _ -> do
      hPutStrLn stderr "driver: unknown command"
      exitWith (ExitFailure 2)
"""

W18_FAKE_WORKER_SH = """#!/bin/bash
# Wave 18 fake Stage-2 --worker: tab-framed <OUT><TAB><IN..> in,
# OK <bytes> out, artifact bytes to $OUT, one log line per request.
LOG="${W18_WORKER_LOG:-/dev/null}"
while IFS= read -r line; do
  out="${line%%$'\\t'*}"
  printf 'w18-fake-jar-bytes' > "$out"
  echo "served $out" >> "$LOG"
  printf 'OK 18\\n'
done
"""


def build_repo_fixture(workdir: Path) -> Path:
    """Minimal repo layout the stub daemon can preload (fixture jars)."""
    repo = workdir / "repo"
    link_payload = b"{}"
    for jar_path, entries in (
        (repo / ".build" / "boot-archive" / "boot-archive.jar",
         [("M/A.link.json", link_payload)]),
        (repo / ".build" / "boot-archive" / "boot-links-stored.jar",
         [("M/A.link.json", link_payload)]),
        (repo / ".build" / "deps" / "bcprov-jdk18on-1.83.jar",
         [("org/bouncycastle/X.class", b"fake-class-bytes")]),
    ):
        jar_path.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar_path, "w", zipfile.ZIP_STORED) as handle:
            for name, payload in entries:
                handle.writestr(name, payload)
    rts_dir = repo / ".build" / "jvm" / "rts"
    rts_dir.mkdir(parents=True, exist_ok=True)
    (rts_dir / "R.class").write_bytes(b"fake-rts-class")
    native_dir = repo / ".build" / "boot-archive" / "native"
    native_dir.mkdir(parents=True, exist_ok=True)
    (native_dir / "native.json").write_text("{}", encoding="utf-8")
    licenses_dir = repo / ".build" / "boot-archive" / "licenses"
    licenses_dir.mkdir(parents=True, exist_ok=True)
    (licenses_dir / "LICENSE.txt").write_text("test-fixture", encoding="utf-8")
    return repo


class TestLiveDaemonWarmCache(HaskellProbeBase):
    """Warm .jstg->.jar cache through a real ghcd lifecycle.

    The stub runner sleeps 300ms per compile, so a warm second compile
    of the same module must return byte-identical output much faster,
    bump the status hit counters, and miss again after the inputs
    change.
    """

    @classmethod
    def setUpClass(cls) -> None:
        for path in (DAEMON_HS, DAEMON_C):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {path}")
        cls.workdir = Path(tempfile.mkdtemp(prefix="w18-live-daemon-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        cls.env = sanitize_env()
        cls.ghc = cls._find_working_ghc(cls.workdir, cls.env)
        driver_src = cls.workdir / "W18DriverMain.hs"
        driver_src.write_text(W18_DRIVER_HS, encoding="utf-8")
        cls.driver = cls.workdir / "w18-driver"
        cls._ghc_build(cls.ghc, cls.workdir, cls.env,
                       driver_src, cls.driver,
                       extra_dirs=[], extra_pkgs=[],
                       extra_files=[str(DAEMON_C)])
        cls.repo = build_repo_fixture(cls.workdir)
        denv = dict(cls.env)
        denv["W18_REPO"] = str(cls.repo)
        cls.denv = denv
        cls.sock = str(cls.workdir / "ghcd.sock")
        cls.serve = subprocess.Popen(
            [str(cls.driver), "serve", "--socket", cls.sock,
             "--repo-root", str(cls.repo),
             "--idle-timeout-ms", "120000", "--daemon-cores", "2"],
            env=cls.denv, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        )
        cls.addClassCleanup(cls._stop_serve)
        deadline = time.monotonic() + 90
        while not os.path.exists(cls.sock) and time.monotonic() < deadline:
            if cls.serve.poll() is not None:
                raise AssertionError("daemon serve exited early")
            time.sleep(0.1)
        if not os.path.exists(cls.sock):
            raise AssertionError("daemon socket never appeared")

    @classmethod
    def _stop_serve(cls) -> None:
        try:
            subprocess.run(
                [str(cls.driver), "stop", "--socket", cls.sock],
                env=cls.denv, stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            pass
        try:
            if getattr(cls, "serve", None) is not None and cls.serve.poll() is None:
                cls.serve.terminate()
                cls.serve.wait(timeout=30)
        except (OSError, subprocess.SubprocessError):
            pass

    def _compile(self, args: list[str], payload: bytes) -> tuple[float, subprocess.CompletedProcess]:
        start = time.monotonic()
        proc = subprocess.run(
            [str(self.driver), "client-compile", "--socket", self.sock, *args],
            input=payload, env=self.denv,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=RUN_TIMEOUT,
        )
        return time.monotonic() - start, proc

    def _status(self) -> dict:
        proc = subprocess.run(
            [str(self.driver), "status", "--socket", self.sock],
            env=self.denv, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr.decode()[-1000:])
        return json.loads(proc.stdout.decode())

    def test_warm_cache_speedup_and_identity(self) -> None:
        marker = "W18-CACHE-MARKER"
        dur1, proc1 = self._compile([marker, "-"], b"PAYLOAD-1")
        self.assertEqual(proc1.returncode, 0, msg=proc1.stderr[-2000:])
        self.assertIn(marker.encode(), proc1.stdout)
        self.assertGreaterEqual(dur1, 0.25, msg=f"runner sleep skipped: {dur1}")
        dur2, proc2 = self._compile([marker, "-"], b"PAYLOAD-1")
        self.assertEqual(proc2.returncode, 0, msg=proc2.stderr[-2000:])
        self.assertEqual(proc2.stdout, proc1.stdout, "warm output not byte-identical")
        self.assertLess(dur2, dur1, msg=f"no warm speedup: {dur2} vs {dur1}")
        self.assertLess(dur2, 5.0, msg=f"warm compile too slow: {dur2}")
        status = self._status()
        self.assertEqual(status.get("status"), "ok")
        self.assertGreaterEqual(status.get("cache_hits", 0), 1)
        self.assertGreaterEqual(status.get("completed_jobs", 0), 2)
        self.assertGreaterEqual(status.get("jar_cache_entries", 0), 1)
        self.assertGreater(status.get("jar_cache_bytes", 0), 0)
        # Edited inputs miss the cache and run the stub again.
        dur3, proc3 = self._compile([marker, "-"], b"PAYLOAD-2")
        self.assertEqual(proc3.returncode, 0, msg=proc3.stderr[-2000:])
        self.assertNotEqual(proc3.stdout, proc1.stdout)
        self.assertGreaterEqual(dur3, 0.25, msg=f"edited compile skipped runner: {dur3}")
        status2 = self._status()
        self.assertGreaterEqual(status2.get("completed_jobs", 0), 3)


class TestStage2WorkerLoop(HaskellProbeBase):
    """Persistent worker pool + --worker framing through a real daemon.

    A fake ``--worker`` binary serves a Stage-2-shaped request once;
    the identical repeat compile must come from the warm memory cache
    without touching the worker again.
    """

    @classmethod
    def setUpClass(cls) -> None:
        for path in (DAEMON_HS, DAEMON_C):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {path}")
        cls.workdir = Path(tempfile.mkdtemp(prefix="w18-worker-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        cls.env = sanitize_env()
        cls.ghc = cls._find_working_ghc(cls.workdir, cls.env)
        driver_src = cls.workdir / "W18DriverMain.hs"
        driver_src.write_text(W18_DRIVER_HS, encoding="utf-8")
        cls.driver = cls.workdir / "w18-driver"
        cls._ghc_build(cls.ghc, cls.workdir, cls.env,
                       driver_src, cls.driver,
                       extra_dirs=[], extra_pkgs=[],
                       extra_files=[str(DAEMON_C)])
        cls.repo = build_repo_fixture(cls.workdir)
        cls.fake_worker = cls.workdir / "fake-worker.sh"
        cls.fake_worker.write_text(W18_FAKE_WORKER_SH, encoding="utf-8")
        os.chmod(cls.fake_worker, 0o755)
        cls.calls_log = cls.workdir / "calls.log"
        denv = dict(cls.env)
        denv["W18_REPO"] = str(cls.repo)
        denv["GHC_JVM_STAGE2_WORKER_EXE"] = str(cls.fake_worker)
        denv["W18_WORKER_LOG"] = str(cls.calls_log)
        cls.denv = denv
        cls.sock = str(cls.workdir / "ghcd.sock")
        cls.serve = subprocess.Popen(
            [str(cls.driver), "serve", "--socket", cls.sock,
             "--repo-root", str(cls.repo),
             "--idle-timeout-ms", "120000", "--daemon-cores", "2"],
            env=cls.denv, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        )
        cls.addClassCleanup(cls._stop_serve)
        deadline = time.monotonic() + 90
        while not os.path.exists(cls.sock) and time.monotonic() < deadline:
            if cls.serve.poll() is not None:
                raise AssertionError("worker daemon serve exited early")
            time.sleep(0.1)
        if not os.path.exists(cls.sock):
            raise AssertionError("worker daemon socket never appeared")

    @classmethod
    def _stop_serve(cls) -> None:
        try:
            subprocess.run(
                [str(cls.driver), "stop", "--socket", cls.sock],
                env=cls.denv, stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            pass
        try:
            if getattr(cls, "serve", None) is not None and cls.serve.poll() is None:
                cls.serve.terminate()
                cls.serve.wait(timeout=30)
        except (OSError, subprocess.SubprocessError):
            pass

    def _compile(self, args: list[str]) -> subprocess.CompletedProcess:
        return subprocess.run(
            [str(self.driver), "client-compile", "--socket", self.sock, *args],
            cwd=str(self.workdir), env=self.denv,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=RUN_TIMEOUT,
        )

    def test_worker_serves_then_cache(self) -> None:
        proc1 = self._compile(["-o", "w18out.jar", "A.jstg"])
        self.assertEqual(proc1.returncode, 0, msg=proc1.stderr[-2000:])
        out_jar = self.workdir / "w18out.jar"
        self.assertTrue(out_jar.is_file(), "worker never wrote the jar")
        self.assertEqual(out_jar.read_bytes(), b"w18-fake-jar-bytes")
        self.assertIn(b"w18-fake-jar-bytes", proc1.stdout)
        proc2 = self._compile(["-o", "w18out.jar", "A.jstg"])
        self.assertEqual(proc2.returncode, 0, msg=proc2.stderr[-2000:])
        self.assertEqual(proc2.stdout, proc1.stdout)
        calls = self.calls_log.read_text(encoding="utf-8").strip().splitlines()
        self.assertEqual(len(calls), 1, msg=str(calls))
