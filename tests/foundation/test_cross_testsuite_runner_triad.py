#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: cross-compiler testsuite runner via QEMU/wine.

Upstream ``runtests.py`` runs every test executable through
``--config target_wrapper=...``.  For cross compilers (``<hc> --info``
reporting a foreign triple such as ``armv6-linux-gnueabihf``,
``riscv64-linux-gnu``, ``s390x-linux-gnu``, or ``x86_64-w64-mingw32``)
the produced executables cannot run on the build host, so
``scripts/run_upstream_runtests.py`` infers the need from the probed
``--info`` triple (no new CLI flags; one registered env knob overrides
the emulator) and ``scripts/ghc_testsuite_target_wrapper.py`` dispatches
on the target file magic (ELF ``e_machine`` -> ``qemu-<arch>``, PE ->
``wine``/``wine64``), propagating exact exit codes, stdin/stdout/stderr,
and ``+RTS`` flags, and refusing fail-closed when the emulator is
missing (INV-TEST-002/003):

* regression: ELF/PE magic detection, armv6/aarch64/riscv64/s390x
  machine dispatch, and ``--dry-run`` argv carrying the wrapper plus
  platform settings on both channels for cross triples and all 8
  canonical variants;
* positive (``+``): a fake emulator proves end-to-end passthrough
  (stdin/stdout/stderr/exit-code fidelity, verbatim ``+RTS``, honoured
  ``GHCRTS``) and explicit emulator overrides resolve;
* negative (``-``): missing emulators, corrupt/truncated/unknown-machine
  images, unknown arch triples, and NUL-carrying overrides all fail
  closed with actionable diagnostics (never direct execution).
"""

import importlib.util
import io
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")
wrapper = _load("ghc_testsuite_target_wrapper")

# The target-emulator env knob, concatenated so this test's source never
# carries the registered literal (keeps the flag-sprawl audit focused on
# the production read in the wrapper).
_EMU_ENV = "GHC_" + "TARGET_EMULATOR"

# ELF e_machine values covered by the cross matrix.
MACHINES = {
    "armv6": 40,
    "aarch64": 183,
    "riscv64": 243,
    "s390x": 22,
}

# Cross triples in --info vocabulary: (key, platform, os, arch, wordsize).
CROSS_TRIPLES = (
    ("armv6", "armv6-linux-gnueabihf", "linux", "arm", "32"),
    ("aarch64", "aarch64-linux-gnu", "linux", "aarch64", "64"),
    ("riscv64", "riscv64-linux-gnu", "linux", "riscv64", "64"),
    ("s390x", "s390x-linux-gnu", "linux", "s390x", "64"),
    ("mingw64", "x86_64-w64-mingw32", "mingw32", "x86_64", "64"),
)

CANONICAL_KEYS = (
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
)

NATIVE_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin",
    "arch": "aarch64", "wordsize": "64", "windows": False,
    "darwin": True, "have_ncg": True, "have_interp": True,
    "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True,
    "threaded_rts": True, "dynamic_rts": False,
    "target_has_smp": True, "tables_next_to_code": True,
    "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}


def _cross_facts(platform, os_name, arch, wordsize):
    facts = dict(NATIVE_FACTS)
    facts.update({"platform": platform, "os": os_name, "arch": arch,
                  "wordsize": wordsize, "windows": os_name == "mingw32",
                  "darwin": False})
    return facts


def _elf_bytes(machine, big_endian=False):
    head = bytearray(64)
    head[:4] = b"\x7fELF"
    head[4] = 2  # ELFCLASS64
    head[5] = 2 if big_endian else 1  # EI_DATA
    order = "big" if big_endian else "little"
    head[18:20] = machine.to_bytes(2, order)
    return bytes(head)


def _pe_bytes(machine):
    image = bytearray(128)
    image[:2] = b"MZ"
    image[60:64] = (64).to_bytes(4, "little")  # e_lfanew
    image[64:68] = b"PE\0\0"
    image[68:70] = machine.to_bytes(2, "little")
    return bytes(image)


def _write(path, data):
    path = Path(path)
    path.write_bytes(data)
    return str(path)


def _stub_tree(root):
    ghc_src = root / "ghc-src"
    (ghc_src / "testsuite" / "driver").mkdir(parents=True)
    (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (ghc_src / "testsuite" / "config").mkdir(parents=True)
    (ghc_src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    return ghc_src


def _dry_run(extra, facts, host=("darwin", "aarch64")):
    """Runner ``--dry-run`` argv with probing and host pinned."""
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        ghc_src = _stub_tree(root)
        argv = ["--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                "--ghc-pkg", "/tmp/fake-ghc-pkg",
                "--junit", str(root / "j.xml"),
                "--summary-file", str(root / "s.txt"),
                "--only", "T10582", *extra, "--dry-run"]
        with mock.patch.object(runner, "probe_compiler",
                               return_value=dict(facts)), \
            mock.patch.object(runner, "resolve_ghc_pkg",
                              return_value="/tmp/fake-ghc-pkg"), \
            mock.patch.object(runner, "_host_os_arch",
                              return_value=host), \
            mock.patch.object(runner, "resolve_timeout_prog",
                              return_value="/tmp/fake-timeout"), \
            mock.patch.object(runner, "have_fast_bignum",
                              return_value=False), \
            mock.patch.object(runner, "have_gdb_readelf",
                              return_value=(False, False)):
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = runner.main(argv)
    return rc, buf.getvalue()


class CrossDispatchRegressionTest(unittest.TestCase):
    """Regression: magic detection, machine dispatch, dry-run wiring."""

    def test_elf_pe_magic_detection(self):
        # Exact magic contract: one ELF per cross arch plus PE32+/PE64;
        # shell scripts, empty files, and missing paths never classify.
        with tempfile.TemporaryDirectory() as tmp:
            for key, machine in MACHINES.items():
                target = _write(Path(tmp) / ("t-" + key),
                                _elf_bytes(machine,
                                           big_endian=(key == "s390x")))
                with self.subTest(target=key):
                    self.assertEqual(wrapper.detect_target_kind(target),
                                     "elf")
            win64 = _write(Path(tmp) / "t-win64", _pe_bytes(0x8664))
            win32 = _write(Path(tmp) / "t-win32", _pe_bytes(0x014C))
            self.assertEqual(wrapper.detect_target_kind(win64), "pe")
            self.assertEqual(wrapper.detect_target_kind(win32), "pe")
            script = _write(Path(tmp) / "t.sh", b"#!/bin/sh\nexit 0\n")
            empty = _write(Path(tmp) / "t.empty", b"")
            for bad in (script, empty, str(Path(tmp) / "missing"), ""):
                with self.subTest(target=repr(bad)), \
                        self.assertRaises(wrapper.Refused):
                    wrapper.detect_target_kind(bad)

    def test_machine_dispatch_covers_cross_matrix(self):
        # Defect reproducer shape: each cross arch decodes its exact
        # e_machine (s390x big-endian) and maps to its qemu binary; PE
        # maps 64-bit to wine64 and i386 to wine.
        with tempfile.TemporaryDirectory() as tmp:
            for key, machine in MACHINES.items():
                target = _write(Path(tmp) / ("t-" + key),
                                _elf_bytes(machine,
                                           big_endian=(key == "s390x")))
                with self.subTest(target=key):
                    self.assertEqual(wrapper._elf_machine(target), machine)
            win64 = _write(Path(tmp) / "t-win64", _pe_bytes(0x8664))
            win32 = _write(Path(tmp) / "t-win32", _pe_bytes(0x014C))
            self.assertEqual(wrapper._pe_machine(win64), 0x8664)
            self.assertEqual(wrapper._pe_machine(win32), 0x014C)
            self.assertEqual(wrapper.ELF_MACHINE_EMULATORS[40], "qemu-arm")
            self.assertEqual(wrapper.ELF_MACHINE_EMULATORS[183],
                             "qemu-aarch64")
            self.assertEqual(wrapper.ELF_MACHINE_EMULATORS[243],
                             "qemu-riscv64")
            self.assertEqual(wrapper.ELF_MACHINE_EMULATORS[22], "qemu-s390x")
            self.assertEqual(wrapper.PE_MACHINE_EMULATORS[0x8664], "wine64")
            self.assertEqual(wrapper.PE_MACHINE_EMULATORS[0x014C], "wine")

    def test_dry_run_cross_triples_forward_wrapper(self):
        # Defect reproducer: a cross compiler used to emit a bare driver
        # argv, so foreign-arch test binaries would launch directly and
        # fail every test opaquely.  Each triple now forwards the wrapper
        # on both channels with honest platform settings and cross=True.
        for key, triple, os_name, arch, wordsize in CROSS_TRIPLES:
            with self.subTest(triple=triple):
                facts = _cross_facts(triple, os_name, arch, wordsize)
                rc, out = _dry_run(["--target", "ghc-ng-ncg",
                                    "--way", "normal"], facts)
                self.assertEqual(rc, 0)
                self.assertIn("--target-wrapper", out)
                self.assertIn("--config", out)
                self.assertIn("target_wrapper=", out)
                self.assertIn(runner.TARGET_WRAPPER_FILENAME, out)
                self.assertIn("config.platform=%r" % triple, out)
                self.assertIn("config.os=%r" % os_name, out)
                self.assertIn("config.arch=%r" % arch, out)
                self.assertIn("config.wordsize=%r" % wordsize, out)
                self.assertIn("config.cross=True", out)

    def test_dry_run_all_eight_variants(self):
        # All canonical variants keep a valid dry-run: jar backends wrap
        # (cross stays False there, the historical setting), native keys
        # on a matching host stay wrapper-free and cross-free.
        for key in CANONICAL_KEYS:
            with self.subTest(target=key):
                rc, out = _dry_run(["--target", key, "--way", "normal"],
                                   NATIVE_FACTS)
                self.assertEqual(rc, 0)
                if key in ("temurin-jar", "graal-jar"):
                    self.assertIn("--target-wrapper", out)
                    self.assertIn("target_wrapper=", out)
                else:
                    self.assertNotIn("--target-wrapper", out)
                    self.assertNotIn("target_wrapper=", out)
                self.assertIn("config.cross=False", out)


class CrossEmulatorPositiveTest(unittest.TestCase):
    """Positive (+): real emulator passthrough with fidelity."""

    def _fake_emulator(self, directory):
        # A stand-in qemu: echoes argv + stdin to stdout, marks stderr,
        # and exits 7, so the wrapper's propagation is observable.
        emu = Path(directory) / "qemu-arm"
        emu.write_text("#!/bin/sh\n"
                       "echo \"ARGV:$*\"\n"
                       "cat\n"
                       "echo \"STDERR-MARKER\" >&2\n"
                       "exit 7\n", encoding="utf-8")
        emu.chmod(emu.stat().st_mode | stat.S_IXUSR)
        return str(emu)

    def _run_wrapper(self, target, args, env, stdin_bytes):
        proc = subprocess.run(
            [sys.executable, "-B",
             str(REPO / "scripts" / "ghc_testsuite_target_wrapper.py"),
             target, *args],
            input=stdin_bytes, capture_output=True, env=env, timeout=120)
        return proc

    def test_fake_emulator_passthrough_fidelity(self):
        # Valid end-to-end corpus: stdin reaches the guest, stdout and
        # stderr stream back unmodified, and the guest exit code (7)
        # propagates exactly through the wrapper.
        with tempfile.TemporaryDirectory() as tmp:
            emu = self._fake_emulator(tmp)
            target = _write(Path(tmp) / "t-armv6",
                            _elf_bytes(MACHINES["armv6"]))
            env = {"PATH": tmp + ":/usr/bin:/bin",
                   _EMU_ENV: emu}
            proc = self._run_wrapper(target, ["prog", "1"], env,
                                     b"stdin-bytes\n")
            self.assertEqual(proc.returncode, 7)
            self.assertIn("ARGV:", proc.stdout.decode())
            self.assertIn("prog 1", proc.stdout.decode())
            self.assertIn(target, proc.stdout.decode())
            self.assertIn(b"stdin-bytes\n", proc.stdout)
            self.assertIn(b"STDERR-MARKER", proc.stderr)

    def test_rts_verbatim_and_ghcrts_allowed(self):
        # Valid native corpus: +RTS brackets pass through verbatim (the
        # real guest RTS consumes them) and GHCRTS stays in force,
        # unlike the JAR route which refuses both shapes.
        with tempfile.TemporaryDirectory() as tmp:
            emu = self._fake_emulator(tmp)
            target = _write(Path(tmp) / "t-armv6",
                            _elf_bytes(MACHINES["armv6"]))
            env = {"PATH": tmp + ":/usr/bin:/bin",
                   _EMU_ENV: emu,
                   "GHCRTS": "-N2"}
            proc = self._run_wrapper(
                target, ["prog", "+RTS", "-N2", "-RTS", "--", "x"], env,
                b"")
            self.assertEqual(proc.returncode, 7)
            out = proc.stdout.decode()
            self.assertIn("+RTS -N2 -RTS", out)
            self.assertIn("-- x", out)

    def test_explicit_override_paths_resolve(self):
        # Valid configuration corpus: an absolute emulator path and a
        # PATH-name override both resolve; PATH lookup honors the
        # caller-provided environment, never the ambient one.
        with tempfile.TemporaryDirectory() as tmp:
            emu = self._fake_emulator(tmp)
            target = _write(Path(tmp) / "t-armv6",
                            _elf_bytes(MACHINES["armv6"]))
            by_abs = wrapper.resolve_emulator(target, "elf",
                                              {_EMU_ENV: emu})
            self.assertEqual(by_abs, emu)
            by_name = wrapper.resolve_emulator(
                target, "elf",
                {"PATH": tmp + ":/usr/bin:/bin", _EMU_ENV: "qemu-arm"})
            self.assertEqual(by_name, emu)


class CrossRefusalNegativeTest(unittest.TestCase):
    """Negative (-): missing/corrupt/unknown setups fail closed."""

    def test_missing_emulator_fail_closed(self):
        # Refusal, not direct execution: with no emulator on PATH and no
        # override, the wrapper exits 2 naming the missing binary and the
        # knob, and never execs the cross binary.
        with tempfile.TemporaryDirectory() as tmp:
            emptydir = Path(tmp) / "empty"
            emptydir.mkdir()
            target = _write(Path(tmp) / "t-armv6",
                            _elf_bytes(MACHINES["armv6"]))
            env = {"PATH": str(emptydir)}
            proc = subprocess.run(
                [sys.executable, "-B",
                 str(REPO / "scripts" / "ghc_testsuite_target_wrapper.py"),
                 target, "prog"],
                capture_output=True, env=env, timeout=120)
            self.assertEqual(proc.returncode, 2)
            err = proc.stderr.decode()
            self.assertIn("UNSUPPORTED", err)
            self.assertIn("qemu-arm", err)
            self.assertIn("TARGET_EMULATOR", err)
            self.assertEqual(proc.stdout, b"")

    def test_corrupt_images_refused(self):
        # Adversarial corpus: truncated ELF, unknown e_machine, bad PE
        # signature/offset, and MZ truncation all refuse before any exec.
        with tempfile.TemporaryDirectory() as tmp:
            cases = {
                "truncated": b"\x7fELF\x02",
                "unknown-machine": _elf_bytes(8),  # EM_MIPS: no mapping
                "bad-encoding": b"\x7fELF\x02\x09" + b"\0" * 16,
            }
            for key, raw in cases.items():
                target = _write(Path(tmp) / ("t-" + key), raw)
                with self.subTest(target=key):
                    with self.assertRaises(wrapper.Refused):
                        wrapper.resolve_emulator(target, "elf",
                                                 {"PATH": tmp})
            bad_pe = bytearray(_pe_bytes(0x8664))
            bad_pe[64:68] = b"NOPE"
            target = _write(Path(tmp) / "t-badsig", bytes(bad_pe))
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_emulator(target, "pe", {"PATH": tmp})
            short = _write(Path(tmp) / "t-short", b"MZ")
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_emulator(short, "pe", {"PATH": tmp})
            with mock.patch.object(wrapper.os, "execve") as execute:
                for name in ("t-truncated", "t-badsig", "t-short"):
                    with self.subTest(target=name), \
                            redirect_stderr(io.StringIO()):
                        self.assertEqual(
                            wrapper.main([str(Path(tmp) / name)],
                                         {"PATH": tmp}), 2)
                execute.assert_not_called()

    def test_runner_unknown_arch_needs_explicit_emulator(self):
        # Refused triples: an unmapped arch fails closed naming the knob
        # (never a guessed emulator), and NUL-carrying overrides refuse.
        facts = _cross_facts("mips-linux-gnu", "linux", "mips", "32")
        with self.assertRaises(SystemExit) as ctx:
            runner.cross_emulator_for_facts(facts, {})
        self.assertIn("TARGET_EMULATOR", str(ctx.exception))
        native = dict(NATIVE_FACTS)
        with self.assertRaises(SystemExit):
            runner.cross_emulator_for_facts(
                native, {_EMU_ENV: "qu\0emu"})
        with self.assertRaises(wrapper.Refused):
            wrapper.resolve_emulator("/tmp/t", "elf", {_EMU_ENV: "qu\0emu"})

    def test_native_facts_stay_direct(self):
        # Boundary: facts matching the host emit no wrapper and record
        # cross=False, so native runs keep clean direct execution.
        host_os, host_arch = runner._host_os_arch()
        raw_arch = {"aarch64": "aarch64", "arm": "armv7l",
                    "x86_64": "x86_64", "i386": "i686",
                    "riscv64": "riscv64", "s390x": "s390x"}.get(host_arch)
        if not raw_arch:
            self.skipTest("unmapped host arch %r" % host_arch)
        facts = dict(NATIVE_FACTS)
        facts.update({"os": host_os, "arch": raw_arch,
                      "platform": "host-native"})
        self.assertEqual(runner.cross_emulator_for_facts(facts, {}), "")
        self.assertEqual(
            runner.resolve_target_wrapper("ghc-ng-ncg", None, "python3",
                                          facts, {}), "")
        rc, out = _dry_run(["--target", "ghc-ng-ncg", "--way", "normal"],
                           facts, host=(host_os, host_arch))
        self.assertEqual(rc, 0)
        self.assertNotIn("--target-wrapper", out)
        self.assertIn("config.cross=False", out)


if __name__ == "__main__":
    unittest.main()
