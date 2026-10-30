# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and copied-JAR acceptance for the pinned lifecycle.

Full case status: PASS for the original pinned program at fd1fc2f01.

Current evidence (2026-10-31): fresh independent native -O0 and -O1
references, fresh installed original two-source -O0 compilation, and two
copied standalone-JAR launches all pass. Exact stdout is 122097059465 LF,
empty runtime stderr, exit 0, with maintained cleanup assertions. Evidence:
/private/tmp/jvm-ghc-pinned-lifecycle-installed-acceptance-4 (92.266 s).
The bound installation is /private/tmp/jvm-ghc-install-0029-public-info.
The public runtime Info name correction preserves strict Linker admission;
no source, optimization flag, golden or runtime sandbox was weakened.

Historical runtime blocker at e3ef3dcd1: both original sources compiled,
but the first copied-JAR run refused "closure slot PinnedLifecycle.entry
label resolves to b0" (exit 3, empty stdout). Preserved evidence:
/private/tmp/jvm-ghc-pinned-lifecycle-installed-acceptance-3.
The maintained native-reference fixture now binds libiconv and otool from
the exact pinned toolchain. Earlier parser/lowering failures below remain
historical evidence, not current blockers or additional qualified families.

Historical diagnosis: The original two-file program
(conformance/bytearray/PinnedLifecycle/Main.hs +
PinnedLifecycle.hs) prints ``122097059465`` under fresh pinned native
GHC at both -O0 and -O1 (admitted reference 6.125s, stdout
3132323039373035393436350a hex, goldens intact). The real installed
diagnostic at -O0 (11.275s, returncode 1, no JAR) refuses before codegen::

  source-to-jar refused: canonical: Uncovered
  "canonical container depth/token bound exceeded"

That historical refusal was a producer/validator restriction on the
captured source shape, NOT a proven ByteArray behavior bug. No bound
is raised and no oracle is weakened here: this file keeps the full
historical lifecycle claim BLOCKED pending a real installed -O0 compile +
two copied-JAR runs. That acceptance now passes against the native oracle.
Only -O0 is the observed refusal recipe; installed -O1 is unobserved
here and is not claimed. Observed bindings: frontend capture PASS
(3.217s) at /private/tmp/jvm-ghc-pinned-lifecycle-frontend-capture-1,
Main 7403 bytes sha 257366cc..076327ab85, PinnedLifecycle 47394 bytes
depth 263 tokens 4204 sha f73d6938..64d495; native reference O0/O1
PASS (6.125s) stdout 122097059465; installed -O0 diagnostic FAIL
(11.275s, no JAR).

What this file maintains (parent-owned exclusive path
tests/e2e/test_native_pinned_lifecycle_pipeline.py; no child used):

  heavy  NativePinnedLifecyclePipeline.test_pinned_lifecycle --
         fresh copies of BOTH sources into independent native-O0,
         native-O1, and installed dirs; independent pinned native GHC
         oracle at -O0 and -O1 with the BIND-recorded frontend tools
         PATH prepend (fail if wrong; generated sandbox/notools
         fallback otherwise; exact bytes, O0==O1, golden match);
         ordinary installed source compile at -O0 DIRECT through the
         frozen ``basics._compile`` boundary (trusted native CLI,
         caller-bound profile, no outer whole-CLI sandbox); ONLY the
         JAR copied
         elsewhere (hash equality, single-entry run dir); two
         deny-default sandboxed copied-JAR launches with exact output,
         empty stderr, rc 0, native/JVM agreement, and owned-dir
         cleanup. Run under the exclusive normal resource admission;
         a missing prerequisite is a failure, never acceptance.
  pure   PinnedLifecyclePureControls -- fast source-only checks that run
         here: fixture/golden hashes intact, fingerprint decomposition,
         recorded capture classification (depth NOT token, exact
         counts), observed -O0 recipe exactness, prefix layouts, and
         the direct-CLI / dual-source structural gate.

Consumed diagnosis (Root actual capture; no source inference left):
the full lifecycle module emits depth 263 at offset 12151
(depth-before-open 256, tokens-consumed 1167) against the 256-depth
limit, while its 4204 tokens sit well below the 65536 token bound.
Main stays small (depth 13, tokens 531). No further source/capture
retry is needed for this blocker.

REQUEST (Root-owned; no --save-main-jstg retry): that receipt is
publish-after-assembly and cannot expose this prevalidation failure.
Consume the retained qualified pinned frontend route above (both
documents retained). Next is ``python3 -B -m unittest
test_native_pinned_lifecycle_pipeline -v`` (pure controls green here;
heavy UNRUN in this shell); Root runs the maintained heavy leg when
admitted and holds the validator-bound/shared-source-profile decision.

No smaller slice replaces the failed full claim: no actual source
evidence supports a passing installed slice yet. Original fixtures,
goldens, the Java PinnedByteArrayLifecycleCheck, and the overlap
pipeline stay intact.
"""
from __future__ import annotations

import ast
import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import sys
import unittest
import uuid
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_pinned_lifecycle",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
common = basics.common
demo = basics.demo
PINNED_GHC, PINNED_GHC_SHA256 = basics.PINNED_GHC, basics.PINNED_GHC_SHA256

MAIN_FIXTURE = ROOT / "conformance/bytearray/PinnedLifecycle/Main.hs"
MODULE_FIXTURE = ROOT / "conformance/bytearray/PinnedLifecycle/PinnedLifecycle.hs"
GOLDEN_O0 = ROOT / "conformance/bytearray/PinnedLifecycle/expected/PinnedLifecycle-O0.out"
GOLDEN_O1 = ROOT / "conformance/bytearray/PinnedLifecycle/expected/PinnedLifecycle-O1.out"
MAIN_SHA256 = "8cc3133f92a3e0d461678c6688d00ab9a1fc90c0851350c68c750744b6aecdbc"
MODULE_SHA256 = "66ff3da55027c402b96928e8d5389d6792388f1e8b468f8de309dee376be1753"
GOLDEN_SHA256 = "00c88a5bdbc96575c2a28b0f9d0dd9fa4837cf0ec9106ab5b0d7c69ced07e75c"
EXPECTED_EXACT = b"122097059465\n"
REFUSAL_NEEDLE = "canonical container depth/token bound exceeded"
COMPILE_TIMEOUT = 300

REQUIRED_MAIN_MARKERS = ("PinnedLifecycle (entry)", "print (I# (entry 0#))")
REQUIRED_MODULE_MARKERS = (
    "newAlignedPinnedByteArray#",
    "writeWord8Array#",
    "copyMutableByteArray#",
    "unsafeFreezeByteArray#",
    "copyByteArray#",
    "resizeMutableByteArray#",
    "getSizeofMutableByteArray#",
    "touch#",
)

INSTALLED_ARGV_TAIL = ["+RTS", "-M384m", "-RTS", "-O0", "Main.hs", "-o"]
JAVA_ARGV_HEAD = ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar"]


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _read_fixtures(test: unittest.TestCase) -> tuple[bytes, bytes]:
    test.assertTrue(MAIN_FIXTURE.is_file(), f"missing maintained Main: {MAIN_FIXTURE}")
    test.assertTrue(MODULE_FIXTURE.is_file(), f"missing maintained module: {MODULE_FIXTURE}")
    main = MAIN_FIXTURE.read_bytes()
    module = MODULE_FIXTURE.read_bytes()
    test.assertEqual(_sha(main), MAIN_SHA256, "the maintained Main.hs changed")
    test.assertEqual(_sha(module), MODULE_SHA256, "the maintained PinnedLifecycle.hs changed")
    main_text = main.decode("utf-8")
    module_text = module.decode("utf-8")
    for marker in REQUIRED_MAIN_MARKERS:
        test.assertIn(marker, main_text, f"Main.hs lost marker {marker!r}")
    for marker in REQUIRED_MODULE_MARKERS:
        test.assertIn(marker, module_text, f"PinnedLifecycle.hs lost marker {marker!r}")
    for golden in (GOLDEN_O0, GOLDEN_O1):
        test.assertTrue(golden.is_file(), f"missing golden: {golden}")
        test.assertEqual(_sha(golden.read_bytes()), GOLDEN_SHA256,
                         f"protected golden changed: {golden}")
        test.assertEqual(golden.read_bytes(), EXPECTED_EXACT,
                         f"golden bytes differ from exact output: {golden}")
    return main, module


OBSERVED_FRONTEND_CAPTURE = {
    "result": "/private/tmp/jvm-ghc-0029-admitted/shell-tmp/pinned-lifecycle-frontend-capture-1/result.json",
    "work": "/private/tmp/jvm-ghc-pinned-lifecycle-frontend-capture-1",
    "main_bytes": 7403,
    "main_depth": 13,
    "main_tokens": 531,
    "main_sha256": "257366cc9217564a7e0aaf21d2ac8e7b2f98094dff52130f56b011076327ab85",
    "module_bytes": 47394,
    "module_depth": 263,
    "module_tokens": 4204,
    "module_sha256": "f73d69386ab880775fc216bae7b60745133b3cb4c7828e3f6e875cd5ae64d495",
    "first_excess_offset": 12151,
    "first_excess_depth_before_open": 256,
    "first_excess_tokens": 1167,
    "depth_limit": 256,
    "token_limit": 65536,
    "verdict": "depth",
}
OBSERVED_INSTALLED_DIAGNOSTIC = {
    "result": "/private/tmp/jvm-ghc-0029-admitted/shell-tmp/pinned-lifecycle-installed-diagnostic-1/result.json",
    "work": "/private/tmp/jvm-ghc-pinned-lifecycle-installed-diagnostic-1",
    "opt": "-O0",
    "returncode": 1,
    "jar_exists": False,
    "elapsed_s": 11.275,
}
OBSERVED_NATIVE_REFERENCE = {
    "result": "/private/tmp/jvm-ghc-0029-admitted/shell-tmp/pinned-lifecycle-native-reference-1/result.json",
    "elapsed_s": 6.125,
    "stdout_hex": "3132323039373035393436350a",
}


def _installed_prefix(executable: Path) -> Path:
    # Exact two layouts from InstalledResources.selectInstallHome; no ambient
    # guessing. The native oracle needs the BIND-recorded clang/otool dir.
    if executable.parent.name == "bin":
        return executable.parent.parent
    if executable.parent.name == "ghc-jvm" and executable.parent.parent.name == "libexec":
        return executable.parent.parent.parent
    raise ValueError("native command does not have an installed resource layout")


def _native_env_with_tools(test: unittest.TestCase, cli: Path,
                           tmpdir: Path, homedir: Path) -> tuple[dict[str, str], dict]:
    """Sealed native env with the BIND-recorded frontend tools PATH prepend.

    Reads ``libexec/ghc-jvm/frontend-tools-path.txt`` from the installed
    prefix (Root actual native O0/O1 prepended this recorded clang path;
    the bare sealed PATH omits clang/otool). Fails when the record is
    present but wrong (empty, relative, or missing dir). When the record
    file itself is absent, preserves the generated sandbox/notools
    fallback and records ``absent`` instead of guessing a toolchain.
    """
    env = basics._sealed_env(test, tmpdir, homedir)
    record = _installed_prefix(cli).resolve(strict=False) / "libexec/ghc-jvm/frontend-tools-path.txt"
    if not record.is_file():
        return env, {"frontend_tools_record": str(record), "frontend_tools": "absent (generated sandbox/notools fallback)"}
    text = record.read_text(encoding="utf-8").strip()
    test.assertTrue(text, f"frontend tools record is empty: {record}")
    entries = [entry for entry in text.split(os.pathsep) if entry]
    test.assertTrue(entries, f"frontend tools record has no entries: {record}")
    for entry in entries:
        candidate = Path(entry)
        test.assertTrue(candidate.is_absolute(), f"recorded tools entry is not absolute: {entry!r}")
        test.assertTrue(candidate.is_dir(), f"recorded tools directory is missing: {entry}")
    # The pinned Darwin GHC declares -liconv in ghc-internal's package
    # record but omits its search directory. Bind the library GHC itself
    # loads; do not inherit ambient linker flags or change oracle options.
    otool = Path("/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/otool")
    # GHC also invokes otool by name after linking. Keep that invocation
    # on the same bound Nix tool instead of the denied ambient host tool.
    env["PATH"] = text + os.pathsep + str(otool.parent) + os.pathsep + env.get("PATH", "/usr/bin:/bin")
    selected_otool = shutil.which("otool", path=env["PATH"])
    test.assertIsNotNone(selected_otool, "bound otool is missing from native PATH")
    test.assertEqual(Path(selected_otool).resolve(), otool.resolve())
    probe = subprocess.run([str(otool), "-L", str(PINNED_GHC)],
                           check=True, capture_output=True, text=True, timeout=5)
    iconv = [Path(line.split()[0]) for line in probe.stdout.splitlines()[1:]
             if line.split() and Path(line.split()[0]).name == "libiconv.2.dylib"]
    test.assertEqual(len(iconv), 1, "pinned GHC must bind exactly one libiconv")
    library = iconv[0].resolve(strict=True)
    test.assertTrue(str(library).startswith("/nix/store/"))
    env["NIX_LDFLAGS_arm64_apple_darwin"] = "-L" + str(library.parent)
    binding = common._file_binding(record)
    return env, {"frontend_tools_record": str(record),
                 "frontend_tools_binding": binding,
                 "frontend_tools_text": text,
                 "frontend_tools_sha256": binding["sha256"],
                 "native_linker_flags": env["NIX_LDFLAGS_arm64_apple_darwin"],
                 "native_iconv": common._file_binding(library),
                 "native_otool": common._file_binding(otool),
                 "native_otool_argv": [str(otool), "-L", str(PINNED_GHC)],
                 "native_otool_stdout": probe.stdout}


def _installed_argv(cli: Path, jar: Path) -> list[str]:
    return [str(cli), *INSTALLED_ARGV_TAIL, str(jar)]


class NativePinnedLifecyclePipeline(unittest.TestCase):
    """Full lifecycle E2E: fresh native references and installed copied JARs."""

    def test_pinned_lifecycle(self) -> None:
        main_src, module_src = _read_fixtures(self)
        try:
            pro = basics._prologue(self, "pinned-lifecycle")
        except unittest.SkipTest as exc:
            self.fail(f"acceptance prerequisites are missing; refusing skip: {exc}")
        work = {
            name: demo.fresh_work(self, f"pinned-lifecycle-{name}-")
            for name in ("native-o0", "native-o1", "installed", "copy", "run",
                         "native-o0-tmp", "native-o0-home",
                         "native-o1-tmp", "native-o1-home")
        }
        for name in ("native-o0", "native-o1", "installed"):
            (work[name] / "Main.hs").write_bytes(main_src)
            (work[name] / "PinnedLifecycle.hs").write_bytes(module_src)
            self.assertEqual((work[name] / "Main.hs").read_bytes(), main_src)
            self.assertEqual((work[name] / "PinnedLifecycle.hs").read_bytes(), module_src)
        self.assertEqual(list(work["copy"].iterdir()), [])
        self.assertEqual(list(work["run"].iterdir()), [])

        native_envs: dict[str, dict[str, str]] = {}
        native_tool_records: dict[str, dict] = {}
        for level in ("o0", "o1"):
            env, record = _native_env_with_tools(
                self, pro.cli, work[f"native-{level}-tmp"], work[f"native-{level}-home"])
            native_envs[level] = env
            native_tool_records[level] = record
            if "frontend_tools_text" in record:
                self.assertTrue(env["PATH"].startswith(record["frontend_tools_text"]),
                                "recorded frontend tools must lead native PATH")
            else:
                self.assertEqual(record["frontend_tools"],
                                 "absent (generated sandbox/notools fallback)")
        native_bins = {level: work[f"native-{level}"] / "pinned-lifecycle"
                       for level in ("o0", "o1")}
        jar = work["installed"] / "PinnedLifecycle.jar"
        copied = work["copy"] / f"PinnedLifecycle-{uuid.uuid4().hex}.jar"
        commands = {
            "native_o0_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                  "-O0", "-rtsopts", "Main.hs", "-o",
                                  str(native_bins["o0"])],
            "native_o1_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                  "-O1", "-rtsopts", "Main.hs", "-o",
                                  str(native_bins["o1"])],
            "installed_compile": _installed_argv(pro.cli, jar),
            "native_o0_run": [str(native_bins["o0"]), "+RTS", "-M384m", "-RTS"],
            "native_o1_run": [str(native_bins["o1"]), "+RTS", "-M384m", "-RTS"],
            "java_run_1": [str(pro.java), *JAVA_ARGV_HEAD, str(copied)],
            "java_run_2": [str(pro.java), *JAVA_ARGV_HEAD, str(copied)],
        }
        helpers = {
            "acceptance_test": Path(__file__),
            "installed_cli_basics": Path(basics.__file__),
            "generic_e2e_helpers": Path(common.__file__),
            "demo_helper": Path(demo.__file__),
            "pinned_main": MAIN_FIXTURE,
            "pinned_module": MODULE_FIXTURE,
            "golden_o0": GOLDEN_O0,
            "golden_o1": GOLDEN_O1,
            "compiler_profile": pro.profile,
            "pinned_native_ghc": PINNED_GHC,
            "installed_native_cli": pro.cli,
            "installed_java": pro.java,
            "installed_jdk_record": pro.jdk_record,
            "installed_jdk_release": pro.jdk_release,
            "native_o0_main": work["native-o0"] / "Main.hs",
            "native_o0_module": work["native-o0"] / "PinnedLifecycle.hs",
            "native_o1_main": work["native-o1"] / "Main.hs",
            "native_o1_module": work["native-o1"] / "PinnedLifecycle.hs",
            "installed_main": work["installed"] / "Main.hs",
            "installed_module": work["installed"] / "PinnedLifecycle.hs",
        }
        bindings = {name: common._file_binding(path) for name, path in helpers.items()}
        (pro.logdir / "inputs.json").write_text(json.dumps({
            "files": bindings,
            "commands": commands,
            "main_sha256": MAIN_SHA256,
            "module_sha256": MODULE_SHA256,
            "golden_sha256": GOLDEN_SHA256,
            "expected_stdout_sha256": _sha(EXPECTED_EXACT),
            "expected_lines": 1,
            "native_optimization_levels": ["-O0", "-O1"],
            "installed_selection": "ordinary source compile at -O0 (observed refusal recipe); -O1 unobserved here",
            "native_tool_records": native_tool_records,
            "observed_frontend_capture": OBSERVED_FRONTEND_CAPTURE,
            "observed_installed_diagnostic": OBSERVED_INSTALLED_DIAGNOSTIC,
            "observed_native_reference": OBSERVED_NATIVE_REFERENCE,
            "historical_blocker": f"installed -O0 source-to-jar refused: canonical: Uncovered {REFUSAL_NEEDLE!r}; "
                                  "fixed before fd1fc2f01 acceptance; original evidence retained",
            "jar_copy_rule": "only the compiled jar is copied to the isolated run area",
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        native_results = {}
        for level in ("o0", "o1"):
            native_work = work[f"native-{level}"]
            compiled = common._run_compiler(
                self, pro.logdir, f"native-{level}-compile",
                commands[f"native_{level}_compile"], native_work, COMPILE_TIMEOUT,
                native_envs[level], pro.profile)
            demo.retain_build(pro.logdir, f"native-{level}",
                              native_work / "Main.hs", native_bins[level])
            self.assertEqual(compiled.returncode, 0,
                             f"fresh pinned native GHC -{level.upper()} compile failed: {pro.logdir}")
            self.assertTrue(native_bins[level].is_file(), f"native -{level} executable missing")
            run_log = pro.logdir / f"native-{level}-run"
            run_log.mkdir()
            native = common._run_native_oracle(
                self, run_log, commands[f"native_{level}_run"], native_bins[level],
                work[f"native-{level}-home"])
            self.assertIsNone(native.ended, f"native -{level} ended abnormally: {native.ended!r}")
            self.assertEqual(native.status, 0, f"native -{level} status={native.status}")
            self.assertEqual(native.stderr, b"", f"native -{level} stderr={native.stderr!r}")
            self.assertEqual(native.stdout, EXPECTED_EXACT,
                             f"native -{level} differs from the protected golden")
            native_results[level] = native.stdout
        self.assertEqual(native_results["o0"], native_results["o1"],
                         "native GHC optimization levels disagree")

        installed = basics._compile(self, pro, "installed-compile",
                                    commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / "Main.hs", jar)
        self.assertEqual(installed.returncode, 0,
                         f"fresh installed lifecycle compile failed (BLOCKED): {pro.logdir}")
        self.assertTrue(jar.is_file(), f"installed compiler did not emit the JAR: {pro.logdir}")
        self.assertFalse(copied.is_relative_to(pro.cli.parent.parent),
                         "copied JAR must be outside the installed prefix")
        shutil.copy2(jar, copied)
        jar_sha256 = _sha(jar.read_bytes())
        self.assertEqual(_sha(copied.read_bytes()), jar_sha256)
        self.assertEqual(list(work["copy"].iterdir()), [copied],
                         "the run area must contain only the copied JAR")

        jar_outputs = []
        for number in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            argv = demo.sandboxed_argv(self, pro.logdir, f"jar-run-{number}",
                                       commands[f"java_run_{number}"], work["run"],
                                       pro.env)
            result = demo.run_child(self, pro.logdir, f"jar-run-{number}",
                                    common._limited(argv), work["run"],
                                    demo.RUN_TIMEOUT, pro.env)
            self.assertEqual(result.returncode, 0,
                             f"copied JAR run {number} status={result.returncode}")
            self.assertEqual(result.stderr, b"",
                             f"copied JAR run {number} stderr={result.stderr!r}")
            self.assertEqual(result.stdout, EXPECTED_EXACT,
                             f"copied JAR run {number} must print the exact fingerprint")
            self.assertEqual(result.stdout, native_results["o0"],
                             f"copied JAR run {number} differs from native GHC")
            self.assertEqual(result.stdout, native_results["o1"],
                             f"copied JAR run {number} differs from native GHC -O1")
            jar_outputs.append(result.stdout)
            self.assertEqual(demo.snapshot_tree(pro.tmp), before_tmp,
                             f"copied JAR run {number} left owned TMPDIR residue")
            self.assertEqual(demo.snapshot_tree(pro.home), before_home,
                             f"copied JAR run {number} left owned HOME residue")
        self.assertEqual(jar_outputs[0], jar_outputs[1])
        self.assertEqual(list(work["run"].iterdir()), [],
                         "copied JAR launches must leave the unrelated cwd empty")
        self.assertEqual(_sha(MAIN_FIXTURE.read_bytes()), MAIN_SHA256)
        self.assertEqual(_sha(MODULE_FIXTURE.read_bytes()), MODULE_SHA256)
        common._assert_file_bindings(self, bindings)
        self.assertEqual(list(work["copy"].iterdir()), [copied])


class PinnedLifecyclePureControls(unittest.TestCase):
    """Fast source-only checks. No compiler, JVM, sandbox, or capture runs."""

    def test_current_result_and_historical_refusal_are_distinct(self) -> None:
        doc = ast.get_docstring(ast.parse(Path(__file__).read_text(encoding="utf-8")))
        assert doc is not None
        for marker in ("Full case status: PASS", "Historical", "BLOCKED", REFUSAL_NEEDLE, "NOT a proven ByteArray",
                       "No bound", "no oracle is weakened"):
            self.assertIn(marker, doc)

    def test_fixtures_and_goldens_intact(self) -> None:
        main, module = _read_fixtures(self)
        self.assertEqual(len(EXPECTED_EXACT), 13)
        self.assertEqual(EXPECTED_EXACT, b"122097059465\n")
        self.assertEqual(_sha(main), MAIN_SHA256)
        self.assertEqual(_sha(module), MODULE_SHA256)

    def test_fingerprint_decomposition(self) -> None:
        frozen = [1, 1, 2, 3, 4]
        rev = [2, 3, 4, 5, 5]
        packed = (frozen[0] + frozen[1] * 8 + frozen[2] * 64
                  + frozen[3] * 512 + frozen[4] * 4096
                  + rev[0] * 32768 + rev[1] * 262144 + rev[2] * 2097152
                  + rev[3] * 16777216 + rev[4] * 134217728
                  + 1 * 1073741824 + 6 * 8589934592 + 1 * 68719476736)
        self.assertEqual(packed, 122097059465)
        self.assertEqual(f"{packed}\n".encode("ascii"), EXPECTED_EXACT)

    def test_observed_capture_is_depth_not_token(self) -> None:
        # Useful classification from Root's retained capture: depth fired,
        # tokens are far below the limit. No source inference needed.
        cap = OBSERVED_FRONTEND_CAPTURE
        self.assertEqual(cap["verdict"], "depth")
        self.assertGreater(cap["module_depth"], cap["depth_limit"])
        self.assertLess(cap["module_tokens"], cap["token_limit"])
        self.assertEqual(cap["module_depth"], 263)
        self.assertEqual(cap["module_tokens"], 4204)
        self.assertEqual(cap["first_excess_offset"], 12151)
        self.assertEqual(cap["first_excess_depth_before_open"], 256)
        self.assertEqual(cap["first_excess_tokens"], 1167)
        self.assertEqual(cap["main_depth"], 13)
        self.assertEqual(cap["main_tokens"], 531)
        self.assertEqual(cap["main_sha256"],
                         "257366cc9217564a7e0aaf21d2ac8e7b2f98094dff52130f56b011076327ab85")
        self.assertEqual(cap["module_sha256"],
                         "f73d69386ab880775fc216bae7b60745133b3cb4c7828e3f6e875cd5ae64d495")
        diag = OBSERVED_INSTALLED_DIAGNOSTIC
        self.assertEqual(diag["opt"], "-O0")
        self.assertEqual(diag["returncode"], 1)
        self.assertFalse(diag["jar_exists"])

    def test_refusal_signature_is_producer_restriction(self) -> None:
        self.assertEqual(REFUSAL_NEEDLE,
                         "canonical container depth/token bound exceeded")
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, ast.ClassDef)
                     and node.name == "NativePinnedLifecyclePipeline")
        heavy_source = ast.get_source_segment(text, heavy) or ""
        for banned in ("validateCanonical", "BoundedInput", "preflight(",
                       "Uncovered(", "depth = 256", "65536"):
            self.assertNotIn(banned, heavy_source)

    def test_installed_argv_matches_observed_o0_recipe(self) -> None:
        argv = _installed_argv(Path("/owned/copy/bin/jvm-unknown-java25-ghc"),
                               Path("/owned/work/PinnedLifecycle.jar"))
        self.assertEqual(argv, ["/owned/copy/bin/jvm-unknown-java25-ghc",
                               "+RTS", "-M384m", "-RTS", "-O0",
                               "Main.hs", "-o", "/owned/work/PinnedLifecycle.jar"])
        self.assertNotIn("--save-main-jstg", argv)
        self.assertNotIn("--prune", argv)
        self.assertNotIn("sandbox-exec", argv[0])

    def test_installed_prefix_layouts(self) -> None:
        self.assertEqual(_installed_prefix(Path("/owned/prefix/bin/compiler")),
                         Path("/owned/prefix"))
        self.assertEqual(_installed_prefix(Path("/owned/prefix/libexec/ghc-jvm/compiler")),
                         Path("/owned/prefix"))
        with self.assertRaises(ValueError):
            _installed_prefix(Path("/arbitrary/compiler"))

    def test_heavy_leg_uses_direct_cli_without_outer_sandbox(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, ast.ClassDef)
                     and node.name == "NativePinnedLifecyclePipeline")
        source = ast.get_source_segment(text, heavy) or ""
        for marker in ("basics._compile", "_native_env_with_tools",
                       "PinnedLifecycle.hs", "jar_copy_rule"):
            self.assertIn(marker, source)
        for banned in ("sandbox-exec", "SANDBOX_EXEC",
                       "--save-main-jstg", "--prune",
                       "PinnedLifecycleSlice", "cached", "Hello"):
            self.assertNotIn(banned, source)


if __name__ == "__main__":
    unittest.main()
