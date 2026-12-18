#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: resident bare ``-c`` one-shot support (a70).

Regression: the translated bare shape ``--target=jvm
--rts-abi=production --boot-jar <boot> -c cc011.hs`` (``production_argv``
omits the synthesized ``--make`` so GhcdMain keeps stock OneShot
semantics) was warm-ineligible at every resident gate (adapter
``_is_pixel_production_argv``, broker ``_eligible_argv``/handler,
Haskell ``PixelDaemon.validArgv``), so ffi/should_compile ``-c``
compiles paid a cold sandboxed start each.  Fix: admit exactly that
minimal single-source shape verbatim (never a synthesized ``--make``)
through the adapter seam and ``pixel_daemon`` to the resident worker,
whose cached immutable production snapshot serves it on the same
``bootLibMode`` door as cold.  Positive (+): cc011-like bare round-trip
split/merged with byte-exact forwarding and verbatim argv.  Negative
(-): multi-source/-o/-fno-code/+RTS bare shapes stay cold, a missing
import verdict forwards exactly with no cold replay, and a stale
client epoch raises ``OSError`` with zero submissions.  Real installed
compiles (cc011 itself, missing-import diagnostics) are coordinator-run.

Tightening (review blocker): the minimal shape is a finite ordinary
grammar, identical in the adapter, the broker and the Haskell worker.
Every tail token must classify as the one ``-c``, the one ``.hs``/
``.lhs`` root, a claimed operand of a known operand-taking flag, or a
known ordinary flag family (``-O``/``-v``/``-N``/``-g``/``-f``/``-d``/
``-W``/``-X``/``-D``/``-U``/``-I`` spellings and the exact no-operand
selectors).  Arbitrary unrecognized tokens, duplicate prefix selectors
(``--boot-jar``/``--target=``/``--rts-abi=`` restated in the tail),
non-Haskell positionals, other mode tokens, plugin/output/identity
selectors, empty tokens and dash-led claimed operands (``-i`` claiming
``-c``) stay cold.  The exact observed ``production_argv`` lane for
cc011 (lint/diagnostic flags after the root) stays eligible through
the broker; the actual installed compile is coordinator-run.
"""
import importlib.util
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


adapter = _load("ghc_testsuite_compiler_adapter")
argv_mod = _load("unified_testsuite_argv")
pixel = _load("pixel_daemon")

SANDBOX = "/usr/bin/sandbox-exec"
PROFILE = "/tmp/a70-profile.sb"
EXE = "/x/bin/ghc"
TAIL = ["--target=jvm", "--rts-abi=production", "--boot-jar"]


def bare_argv(boot, *rest):
    return [SANDBOX, "-f", PROFILE, EXE, *TAIL, str(boot), *rest]


class BareGate(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="barec-gate-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "cc011.hs").write_text("module Cc011 where\n")

    def test_regression_translated_cc011_shape_is_eligible(self):
        translated = argv_mod.production_argv(["-c", "cc011.hs"], self.boot)
        self.assertNotIn("--make", translated)
        full = [SANDBOX, "-f", PROFILE, EXE, *translated]
        self.assertTrue(adapter._is_pixel_production_argv(full))
        self.assertEqual(pixel._eligible_argv(full), translated)

    def test_positive_flags_before_c_stay_verbatim(self):
        translated = argv_mod.production_argv(
            ["-O0", "-c", "-i", "sub", "cc011.hs"], self.boot)
        full = [SANDBOX, "-f", PROFILE, EXE, *translated]
        self.assertTrue(adapter._is_pixel_production_argv(full))
        self.assertEqual(pixel._eligible_argv(full), translated)
        # An -i operand ending in .hs is claimed, never a second root.
        translated2 = argv_mod.production_argv(
            ["-c", "-i", "dir.hs", "cc011.hs"], self.boot)
        full2 = [SANDBOX, "-f", PROFILE, EXE, *translated2]
        self.assertTrue(adapter._is_pixel_production_argv(full2))

    def test_negative_cold_controls_stay_ineligible(self):
        cold = [
            ["-c", "cc011.hs", "Other.hs"],          # two roots
            ["-c", "cc011.hs", "-o", "cc011.o"],     # output selector
            ["-c", "cc011.hs", "-odir", "out"],
            ["-c", "cc011.hs", "-fno-code"],
            ["-c", "cc011.hs", "+RTS", "-K1m", "-RTS"],
            ["-c", "cc011.hs", "-working-dir", "sub"],
            ["-c", "cc011.hs", "-this-unit-id", "abc"],
            ["-c", "cc011.hs", "@resp.rsp"],
        ]
        for rest in cold:
            with self.subTest(rest=rest):
                full = bare_argv(self.boot, *rest)
                self.assertFalse(adapter._is_pixel_production_argv(full))
                self.assertIsNone(pixel._eligible_argv(full))
        # Head (unsandboxed) bare shape never reaches the pool.
        head = [EXE, *TAIL, str(self.boot), "-c", "cc011.hs"]
        self.assertFalse(adapter._is_pixel_production_argv(head))

    # Exact observed installed lane (prompt): production_argv of the
    # cc011 should_compile invocation and its lint/diagnostic tail.
    CC011_ARGV = ["-O0", "-c", "cc011.hs", "-dcore-lint", "-dstg-lint",
                  "-dcmm-lint", "-fno-dump-with-ways",
                  "-no-user-package-db", "-rtsopts",
                  "-fno-warn-missed-specialisations",
                  "-fshow-warning-groups", "-fdiagnostics-color=never",
                  "-fno-diagnostics-show-caret",
                  "-fprint-error-index-links=never", "-Werror=compat",
                  "-dno-debug-output"]

    def test_regression_observed_cc011_lane_eligible_through_broker(self):
        translated = argv_mod.production_argv(list(self.CC011_ARGV), self.boot)
        self.assertNotIn("--make", translated)
        self.assertEqual(translated[4:], self.CC011_ARGV)
        full = [SANDBOX, "-f", PROFILE, EXE, *translated]
        self.assertTrue(adapter._is_pixel_production_argv(full))
        self.assertEqual(pixel._eligible_argv(full), translated)
        self.assertTrue(pixel._bare_c_oneshot_tail(translated))
        self.assertTrue(adapter._bare_c_oneshot_tail(translated))

    def test_positive_ordinary_flag_families_stay_eligible(self):
        positives = [
            ["-c", "cc011.hs", "-ignore-package", "base",
             "-package", "bytestring"],          # claimed operands
            ["-c", "-dinline-check", "foo", "cc011.hs"],
            ["-c", "cc011.hs", "-XFlexibleInstances", "-Wall",
             "-Wcompat", "-DFOO=1", "-Iinc"],
            ["-c", "-i.", "cc011.hs"],             # attached -i
            ["-O2", "-v1", "-c", "cc011.lhs", "-cpp", "-threaded"],
        ]
        for rest in positives:
            with self.subTest(rest=rest):
                full = bare_argv(self.boot, *rest)
                self.assertTrue(adapter._is_pixel_production_argv(full))
                self.assertIsNotNone(pixel._eligible_argv(full))

    def test_negative_ambiguous_tokens_stay_cold_everywhere(self):
        boot = str(self.boot)
        cold = [
            ["-c", "cc011.hs", "--boot-jar", boot],      # duplicate selector
            ["-c", "cc011.hs", "--target=jvm"],          # restated selector
            ["--rts-abi=production", "-c", "cc011.hs"],  # restated selector
            ["-c", "cc011.hs", "frobnicate"],            # arbitrary token
            ["-c", "cc011.hs", "notes.txt"],             # non-Haskell input
            ["-c", "cc011.hs", "--frobnicate"],          # unknown long flag
            ["-c", "cc011.hs", "-Zfrobnicate"],          # unknown short flag
            ["-E", "cc011.hs"],                          # other mode, no -c
            ["-c", "-E", "cc011.hs"],                    # other mode token
            ["-c", "cc011.hs", "-e", "main"],            # eval mode token
            ["--show-iface", "cc011.hs"],                # other long mode
            ["-i", "-c", "cc011.hs"],                    # -i claims -c
            ["-i", "--boot-jar", "x", "-c", "cc011.hs"],  # -i claims selector
            ["-c", "cc011.hs", "-i"],                    # dangling -i
            ["-c", "@resp.hs"],                          # response file as root
            ["-c", "", "cc011.hs"],                      # empty token
            ["-c", "cc011.hs", "-fplugin=Foo"],          # plugin selector
            ["-c", "-ddump-dir", "out", "cc011.hs"],     # operand selector unclaimed
            ["-c", "cc011.hs", "-ofoo.o"],               # attached output
            ["-c", "cc011.hs", "-main-is", "Main"],      # entry trigger
            ["-c", "cc011.hs", "-"],                     # stdin root
        ]
        for rest in cold:
            with self.subTest(rest=rest):
                full = bare_argv(self.boot, *rest)
                translated = full[4:]
                self.assertFalse(adapter._is_pixel_production_argv(full))
                self.assertFalse(adapter._bare_c_oneshot_tail(translated))
                self.assertIsNone(pixel._eligible_argv(full))
                self.assertFalse(pixel._bare_c_oneshot_tail(translated))


    def test_regression_reviewed_tokens_refused_everywhere(self):
        # Review blockers admitted pre-fix by the broad -f/-d plain
        # family and the -i prefix scan (the Haskell copy also
        # admitted -fplugin=Foo through its inverted prefix test).
        cold = [
            ["-c", "cc011.hs", "-fakeUnknown"],
            ["-c", "cc011.hs", "-ddump-to-file"],
            ["-c", "cc011.hs", "-ddump-splices"],
            ["-c", "cc011.hs", "-ignore-packageX"],
            ["-c", "cc011.hs", "-include"],
            ["-c", "cc011.hs", "-fplugin"],
            ["-c", "cc011.hs", "-fplugin=Foo"],
            ["-c", "cc011.hs", "-fpluginFoo"],
            ["-c", "cc011.hs", "-fPIC"],
            ["-c", "cc011.hs", "-dunknown"],
        ]
        for rest in cold:
            with self.subTest(rest=rest):
                full = bare_argv(self.boot, *rest)
                translated = full[4:]
                self.assertFalse(adapter._is_pixel_production_argv(full))
                self.assertFalse(adapter._bare_c_oneshot_tail(translated))
                self.assertIsNone(pixel._eligible_argv(full))
                self.assertFalse(pixel._bare_c_oneshot_tail(translated))

    def test_positive_single_sign_numeric_and_unambiguous_paths(self):
        positives = [
            ["-c", "cc011.hs", "-dppr-cols", "80"],
            ["-c", "cc011.hs", "-dppr-cols=80"],
            ["-c", "cc011.hs", "-dppr-cols80"],
            ["-c", "cc011.hs", "-dppr-cols", "-80"],
            ["-c", "-i./sub", "cc011.hs"],
            ["-c", "-i", "/abs/inc", "cc011.hs"],
            ["-c", "-I/abs/inc", "cc011.hs"],
        ]
        for rest in positives:
            with self.subTest(rest=rest):
                full = bare_argv(self.boot, *rest)
                self.assertTrue(adapter._is_pixel_production_argv(full))
                self.assertIsNotNone(pixel._eligible_argv(full))

    def test_negative_repeated_signs_and_ambiguous_claims(self):
        cold = [
            ["-c", "cc011.hs", "-dppr-cols", "²"],
            ["-c", "cc011.hs", "-package", "@response"],
            ["-c", "cc011.hs", "-dppr-cols", "++80"],
            ["-c", "cc011.hs", "-dppr-cols=++80"],
            ["-c", "cc011.hs", "-dppr-cols++80"],
            ["-c", "cc011.hs", "-dppr-cols", "--80"],
            ["-c", "cc011.hs", "-dppr-cols", "+-80"],
            ["-c", "cc011.hs", "-I-foo"],
            ["-c", "-isub", "cc011.hs"],
            ["-c", "cc011.hs", "-packagebase"],
            ["-c", "cc011.hs", "-package"],
            ["-c", "cc011.hs", "-ignore-package"],
        ]
        for rest in cold:
            with self.subTest(rest=rest):
                full = bare_argv(self.boot, *rest)
                translated = full[4:]
                self.assertFalse(adapter._is_pixel_production_argv(full))
                self.assertFalse(adapter._bare_c_oneshot_tail(translated))
                self.assertIsNone(pixel._eligible_argv(full))
                self.assertFalse(pixel._bare_c_oneshot_tail(translated))

FAKE_PIXEL = r'''
import json, os, subprocess
def run_pixel_request(argv, env, merged):
    with open(os.environ["FAKE_PIXEL_LOG"], "a") as fh:
        fh.write(json.dumps({"argv": argv, "merged": merged}) + "\n")
    if os.environ.get("FAKE_PIXEL_MODE") == "missing":
        if merged:
            return subprocess.CompletedProcess(
                argv, 1, b"cc011.hs:2:8: error: Could not find module\n", b"")
        return subprocess.CompletedProcess(
            argv, 1, b"", b"cc011.hs:2:8: error: Could not find module\n")
    if merged:
        return subprocess.CompletedProcess(argv, 0, b"PIXEL-MERGED\n", b"")
    return subprocess.CompletedProcess(argv, 0, b"PIXEL-OUT\n", b"PIXEL-ERR\n")
'''
FAKE_COMPILER = r'''
import os, sys
open(os.environ["FAKE_MARKER"], "w").write("cold")
sys.stdout.write("COLD-OUT\n"); sys.stderr.write("COLD-ERR\n")
'''
FAKE_SANDBOX = "import os, sys\nos.execv(sys.argv[3], sys.argv[3:])\n"
DRIVER = r'''
import os, sys
sys.path.insert(0, sys.argv[2])
import pixel_daemon as broker
sys.modules.pop("pixel_daemon")
sys.path.insert(0, sys.argv[1])
import pixel_daemon as transport
transport._bare_c_oneshot_tail = broker._bare_c_oneshot_tail
import ghc_testsuite_compiler_adapter as adapter
fake, sandbox, boot = sys.argv[3], sys.argv[4], sys.argv[5]
prod = ["--target=jvm", "--rts-abi=production", "--boot-jar", boot,
        "-O0", "-c", "cc011.hs"]
argv = [sandbox, "-f", "profile.sb", fake, *prod]
sys.exit(adapter.run_compiler_and_forward(argv, dict(os.environ)))
'''


class BareSeam(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="barec-seam-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        for name, body in (("pixel_daemon.py", FAKE_PIXEL),
                           ("fake_compiler.py", FAKE_COMPILER),
                           ("fake_sandbox.py", FAKE_SANDBOX),
                           ("driver.py", DRIVER)):
            path = self.dir / name
            path.write_text("#!%s\n%s" % (sys.executable, body)
                            if name.startswith("fake_") else body)
            if name.startswith("fake_"):
                path.chmod(path.stat().st_mode | stat.S_IEXEC)
        self.log = self.dir / "pixel.log"
        self.marker = self.dir / "cold.marker"

    def run_driver(self, mode="ok"):
        env = {"PATH": os.environ.get("PATH", "/usr/bin:/bin"),
               "FAKE_PIXEL_MODE": mode,
               "FAKE_PIXEL_LOG": str(self.log),
               "FAKE_MARKER": str(self.marker),
               "GHC_JVM_PIXEL_DAEMON": "1",
               "GHC_JVM_PIXEL_ENDPOINT": "/tmp/pixel-a70.sock"}
        return subprocess.run(
            [sys.executable, str(self.dir / "driver.py"), str(self.dir),
             str(SCRIPTS), str(self.dir / "fake_compiler.py"),
             str(self.dir / "fake_sandbox.py"), "/boot/boot.jar"],
            env=env, cwd=self.dir, capture_output=True, timeout=30)

    def test_positive_bare_result_forwarded_verbatim(self):
        r = self.run_driver()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout, b"PIXEL-OUT\n")
        self.assertEqual(r.stderr, b"PIXEL-ERR\n")
        self.assertFalse(self.marker.exists())  # never replayed cold
        seen = json.loads(self.log.read_text().splitlines()[0])
        self.assertEqual(seen["argv"][4:7],
                         ["--target=jvm", "--rts-abi=production", "--boot-jar"])
        self.assertNotIn("--make", seen["argv"])
        self.assertEqual(seen["argv"][-2:], ["-c", "cc011.hs"])
        self.assertFalse(seen["merged"])

    def test_negative_missing_import_verdict_no_replay(self):
        r = self.run_driver(mode="missing")
        self.assertEqual(r.returncode, 1)
        self.assertIn(b"Could not find module", r.stderr)
        self.assertFalse(self.marker.exists())


_FAKE_DAEMON = '''#!/usr/bin/env python3
import json, os, sys
epoch = os.environ.get("GHC_JVM_PIXEL_EPOCH", "")
if os.environ.get("GHC_JVM_PIXEL_SERVER") != "1" or len(epoch) != 64:
    sys.exit(2)
out = sys.stdout.buffer
out.write(("pixel-ready-v1 %s\\n" % epoch).encode("ascii")); out.flush()
for line in sys.stdin.buffer:
    req = json.loads(line.decode("utf-8"))
    count = req.get("env", {}).get("PIXEL_TEST_COUNT")
    if count:
        with open(count, "a", encoding="utf-8") as fh:
            fh.write(req["id"] + "\\n")
    body_out = ("out:" + req["args"][-1]).encode("utf-8")
    body_err = b"" if req["merged"] else b"err-bytes"
    header = ("pixel-result-v1 %s %s %d %d %d\\n"
              % (req["id"], req["epoch"], 0, len(body_out),
                 len(body_err))).encode("ascii")
    out.write(header + body_out + body_err); out.flush()
'''
_FAKE_SBX = '''#!/usr/bin/env python3
import os, sys
argv = sys.argv[1:]
os.execv(argv[2], argv[2:])
'''


def _exe(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    path.chmod(path.stat().st_mode | stat.S_IEXEC | stat.S_IXGRP
               | stat.S_IXOTH)
    return path


def _w(root: Path, rel: str, data: bytes) -> Path:
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return path


class BarePool(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="barec-pool-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.exe = _exe(self.root / "stage1" / "ghc", _FAKE_DAEMON)
        self.sbx = _exe(self.root / "fake-sandbox-exec", _FAKE_SBX)
        self.profile = _w(self.root, "compiler.sb", b"(version 1)\n")
        self.boot = _w(self.root, "boot.jar", b"boot-v1")
        _w(self.root, "rts/JarMain.class", b"\xca\xfe\xba\xbe fake")
        _w(self.root, "native/native.json", b"{}\n")
        _w(self.root, "licenses/LICENSE", b"license\n")
        _w(self.root, "bcprov.jar", b"bcprov-v1")
        _w(self.root, "libdir/settings", b"settings\n")
        _w(self.root, "libdir/package.conf.d/pkg.conf", b"name: x\n")
        (self.root / "jdk").mkdir(parents=True, exist_ok=True)
        self.count = self.root / "count.txt"
        self._saved = (pixel.SANDBOX, pixel.STARTUP_TIMEOUT_S,
                       pixel.REQUEST_TIMEOUT_S)
        pixel.SANDBOX = str(self.sbx)
        pixel.STARTUP_TIMEOUT_S = 10.0
        pixel.REQUEST_TIMEOUT_S = 10.0
        self.addCleanup(self._restore)

    def _restore(self):
        (pixel.SANDBOX, pixel.STARTUP_TIMEOUT_S,
         pixel.REQUEST_TIMEOUT_S) = self._saved

    def _env(self):
        return {
            "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
            "JAVA_HOME": str(self.root / "jdk"),
            "GHC_JVM_PIXEL_DAEMON": "1",
            "GHC_JVM_BACKEND_DRIVER": "exe-ghc",
            "GHC_JVM_EXE": str(self.exe),
            "GHC_JVM_TEST_COMPILER": str(self.exe),
            "GHC_JVM_PRODUCTION_BOOT_JAR": str(self.boot),
            "GHC_JVM_TEST_COMPILER_PROFILE": str(self.profile),
            "GHC_JVM_GHC_LIBDIR": str(self.root / "libdir"),
            "GHC_JVM_RTS_CLASSES": str(self.root / "rts"),
            "GHC_JVM_BCPROV_JAR": str(self.root / "bcprov.jar"),
            "GHC_JVM_NATIVE_DIR": str(self.root / "native"),
            "GHC_JVM_LICENSES_DIR": str(self.root / "licenses"),
            "PIXEL_TEST_COUNT": str(self.count),
        }

    def _args(self):
        return type("A", (), {"target": "temurin-jar",
                              "hc": str(SCRIPTS / "ghc_testsuite_compiler_adapter.py"),
                              "dry_run": False})()

    def _bare(self, *rest):
        return [str(self.sbx), "-f", str(self.profile), str(self.exe),
                *TAIL, str(self.boot), *rest]

    def _count(self):
        if not self.count.is_file():
            return 0
        return len(self.count.read_text().splitlines())

    def test_positive_bare_cc011_roundtrip_split_and_merged(self):
        with pixel.managed_pixel_pool(self._args(), self._env()) as d:
            split = pixel.run_pixel_request(
                self._bare("-c", "cc011.hs"), d, merged=False)
            self.assertIsNotNone(split)
            self.assertEqual(split.stdout, b"out:cc011.hs")
            self.assertEqual(split.stderr, b"err-bytes")
            merged = pixel.run_pixel_request(
                self._bare("-O0", "-c", "cc011.hs"), d, merged=True)
            self.assertIsNotNone(merged)
            self.assertEqual(merged.stdout, b"out:cc011.hs")
            self.assertEqual(merged.stderr, b"")
        self.assertEqual(self._count(), 2)

    def test_negative_ambiguous_bare_never_submitted(self):
        with pixel.managed_pixel_pool(self._args(), self._env()) as d:
            result = pixel.run_pixel_request(
                self._bare("-c", "cc011.hs", "frobnicate"), d, merged=False)
            self.assertIsNone(result)
            self.assertEqual(self._count(), 0)

    def test_positive_ordinary_families_roundtrip(self):
        with pixel.managed_pixel_pool(self._args(), self._env()) as d:
            result = pixel.run_pixel_request(
                self._bare("-O2", "-i.", "-Iinc", "-DFOO=1",
                           "-XFlexibleInstances", "-Wall",
                           "-dcore-lint", "-c", "cc011.hs"),
                d, merged=False)
            self.assertIsNotNone(result)
            self.assertEqual(result.stdout, b"out:cc011.hs")
        self.assertEqual(self._count(), 1)

    def test_negative_reviewed_tokens_never_submitted(self):
        reviewed = ["-fakeUnknown", "-ddump-to-file",
                    "-ignore-packageX", "-include", "-fplugin=Foo"]
        with pixel.managed_pixel_pool(self._args(), self._env()) as d:
            for token in reviewed:
                with self.subTest(token=token):
                    result = pixel.run_pixel_request(
                        self._bare("-c", "cc011.hs", token), d, merged=False)
                    self.assertIsNone(result)
        self.assertEqual(self._count(), 0)

    def test_negative_stale_epoch_bare_never_submitted(self):
        with pixel.managed_pixel_pool(self._args(), self._env()) as d:
            stale = dict(d, GHC_JVM_PIXEL_CLIENT_EPOCH="1" * 64)
            with self.assertRaises(OSError):
                pixel.run_pixel_request(
                    self._bare("-c", "cc011.hs"), stale, merged=False)
            self.assertEqual(self._count(), 0)


if __name__ == "__main__":
    unittest.main()
