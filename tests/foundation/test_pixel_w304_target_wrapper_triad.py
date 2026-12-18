#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad w304: wrapper exit codes, +RTS/GHCRTS forwarding, env parity.

Regression: malformed pinned-RTS options (T9839_01 ``-T-s``,
rtsflags001 ``-H0m``) and T20006 ``--eventlog-flush-interval=1``
died as exit-2 UNSUPPORTED instead of the native exit-1 usage
banner / a dropped unobservable interval; nonempty GHCRTS
(T12870g/h) was blanket-refused although its supported tokens
translate exactly like a command-line bracket.
Positive: T12870a bracket/``--RTS`` passthrough, GHCRTS tokens
mapped to launch properties with command-line precedence, guest
env parity (LANG/GHCRTS kept, injection stripped), execve argv0.
Negative: unsupported-but-valid controls (-N4, in-range -H,
bare --eventlog-flush-interval, GHCRTS -T) still refuse exit 2.
"""
import io, os, sys, tempfile, unittest, warnings, zipfile
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_target_wrapper as w  # noqa: E402

MANIFEST = (b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
            b"Enable-Native-Access: ALL-UNNAMED\r\n\r\n")

class ExecSentinel(RuntimeError):
    pass

class Harness:
    def __init__(self, root_name="T9839_01"):
        self.td = tempfile.TemporaryDirectory(); self.root = Path(self.td.name)
        for rel, data, exe in (
            ("bin/jvm-unknown-java25-ghc", b"\x7fELF\x02" + b"\0" * 32, True),
            ("jdk/bin/java", b"", True),
            ("jdk/release", b'JAVA_VERSION="25.0.3"\n', False),
            ("runtime.sb", b"(version 1)\n", False),
        ):
            p = self.root / rel; p.parent.mkdir(parents=True, exist_ok=True)
            p.write_bytes(data)
            if exe: p.chmod(0o755)
        (self.root / "libexec/ghc-jvm").mkdir(parents=True)
        (self.root / "libexec/ghc-jvm/jdk-home.txt").write_text(str(self.root / "jdk"))
        self.target = self.root / root_name
        with zipfile.ZipFile(self.target, "w") as z:
            z.writestr("META-INF/MANIFEST.MF", MANIFEST)
        self.env = {w.COMPILER_ENV: str(self.root / "bin/jvm-unknown-java25-ghc"),
                    w.PROFILE_ENV: str(self.root / "runtime.sb"),
                    "PATH": "/usr/bin:/bin", "LANG": "C.UTF-8"}
    def cleanup(self): self.td.cleanup()
    def run_main(self, args, env_extra=None):
        order, seen = [], {}
        def fake_execve(path, argv, env):
            order.append("execve"); seen.update(path=path, argv=list(argv), env=dict(env))
            raise ExecSentinel
        env = {**self.env, **(env_extra or {})}
        err = io.StringIO()
        with mock.patch.object(w.os, "execve", fake_execve), \
             mock.patch.object(w, "restore_python_signals",
                               lambda: order.append("restore")), \
             redirect_stderr(err):
            try:
                rc = w.main([str(self.target), *args], env)
            except ExecSentinel:
                rc = "exec"
        return rc, err.getvalue(), seen, order

class W304(unittest.TestCase):
    def setUp(self):
        self.h = Harness(); self.addCleanup(self.h.cleanup)

    def test_regression_malformed_rts_exit1_native_banner(self):
        rc, err, seen, _ = self.h.run_main(["+RTS", "-T-s"])
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T9839_01: flag -T given an argument "
                              "when none was expected: -T-s\n")
        self.assertEqual(seen, {})
        h2 = Harness("rtsflags001"); self.addCleanup(h2.cleanup)
        rc, err, _, _ = h2.run_main(["+RTS", "-H0m", "-RTS"])
        self.assertEqual(rc, 1)
        self.assertEqual(err, "rtsflags001: error in RTS option -H0m: size "
                              "outside allowed range (4096 - 18446744073709551615)\n")

    def test_regression_eventlog_interval_and_ghcrts_refused_before(self):
        opts, rest = w.translate_rts_args(["+RTS", "--eventlog-flush-interval=1"])
        self.assertEqual((opts, rest), ([], []))
        rc, err, seen, _ = self.h.run_main(
            ["+RTS", "--eventlog-flush-interval=1", "-RTS"])
        self.assertEqual(rc, "exec"); self.assertIn("-jar", seen["argv"])
        self.assertEqual(w.translate_ghcrts_args({"GHCRTS": "-G7 -K1m"}),
                         ["-Dghcjvm.rts.stackLimit=131072"])

    def test_positive_t12870a_passthrough_and_exec_shape(self):
        args = ["+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"]
        self.assertEqual(w.translate_rts_args(args), ([], ["arg1", "+RTS", "arg2"]))
        rc, _, seen, order = self.h.run_main(args)
        self.assertEqual(rc, "exec")
        self.assertEqual(order, ["restore", "execve"])
        self.assertEqual(seen["path"], w.SANDBOX_EXEC)
        self.assertEqual(seen["argv"][seen["argv"].index("-jar"):],
                         ["-jar", str(self.h.target), "arg1", "+RTS", "arg2"])

    def test_positive_ghcrts_precedence_and_env_parity(self):
        rc, _, seen, _ = self.h.run_main(
            ["+RTS", "-K2m", "-RTS"],
            {"GHCRTS": "-G7 -K1m", "JAVA_TOOL_OPTIONS": "-Xmx1g"})
        self.assertEqual(rc, "exec")
        self.assertEqual([a for a in seen["argv"]
                          if a.startswith("-Dghcjvm.rts.stackLimit")],
                         ["-Dghcjvm.rts.stackLimit=262144"])
        self.assertEqual(seen["env"]["GHCRTS"], "-G7 -K1m")
        self.assertEqual(seen["env"]["LANG"], "C.UTF-8")
        self.assertNotIn("JAVA_TOOL_OPTIONS", seen["env"])

    def test_negative_unsupported_valid_controls_still_refuse2(self):
        for args, extra in ((["+RTS", "--eventlog-flush-interval"], None),
                            (["+RTS", "-N4", "-RTS"], None),
                            (["+RTS", "-H4k", "-RTS"], None),
                            ([], {"GHCRTS": "-T"}),
                            ([""], None)):
            with self.subTest(args=args, extra=extra):
                rc, err, seen, _ = self.h.run_main(args, extra)
                self.assertEqual(rc, 2); self.assertIn("UNSUPPORTED", err)
                self.assertEqual(seen, {})
        rc, err, _, _ = self.h.run_main(["+RTS", "--eventlog-flush-interval=abc"])
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T9839_01: bad value for "
                              "--eventlog-flush-interval\n")



MARKER = "META-INF/ghc-jvm-rts-options"
ARGS = ["+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"]


def marker(policy, payload=b""):
    return b"GHCRTS1\n" + policy.encode() + b"\n" + payload + b"\n"


class LinkedHarness(Harness):
    def __init__(self, markers):
        super().__init__("T12870")
        stage = self.root / "goal0037/stage1/ghc"
        stage.parent.mkdir(parents=True)
        stage.write_bytes(b"\xcf\xfa\xed\xfe" + b"\0" * 32)
        stage.chmod(0o755)
        self.legacy_env = self.env
        self.prod_env = {w.COMPILER_ENV: str(stage), w.EXE_GHC_ENV: str(stage),
                         w.BACKEND_DRIVER_ENV: w.BACKEND_DRIVER_EXE_GHC,
                         "JAVA_HOME": str(self.root / "jdk")}
        with warnings.catch_warnings(), zipfile.ZipFile(self.target, "a") as jar:
            warnings.filterwarnings("ignore", "Duplicate name:", UserWarning)
            for raw in markers:
                jar.writestr(MARKER, raw)

    def run_main(self, args, env):
        with mock.patch.object(w.zipfile, "ZipFile", wraps=zipfile.ZipFile) as opened:
            rc, err, seen, _ = super().run_main(args, env)
        return rc, err, seen, [call.args[0] for call in opened.call_args_list]

    @staticmethod
    def after_jar(seen):
        argv = seen["argv"]
        return argv[argv.index("-jar") + 2:]

    @staticmethod
    def rts_props(seen):
        return [a for a in seen["argv"] if a.startswith("-Dghcjvm.rts.")]


class T12870ProductionTriad(unittest.TestCase):
    def harness(self, markers=()):
        h = LinkedHarness(markers)
        self.addCleanup(h.cleanup)
        return h

    def test_regression_locked_policies_verbatim_on_production(self):
        for policy in ("none", "some", "ignore", "ignoreAll"):
            with self.subTest(policy=policy):
                h = self.harness([marker(policy)])
                rc, err, seen, opens = h.run_main(
                    ARGS, {**h.prod_env, "GHCRTS": "-K1m"})
                self.assertEqual(rc, "exec", err)
                self.assertEqual(h.after_jar(seen), ARGS)
                self.assertEqual(seen["env"]["GHCRTS"], "-K1m")
                self.assertEqual(h.rts_props(seen), [])
                self.assertEqual(opens, [str(h.target)])

    def test_regression_rts_terminator_retained_on_production(self):
        self.assertEqual(w.translate_rts_args(ARGS),
                         ([], ["arg1", "+RTS", "arg2"]))
        for markers in ((), [marker("all")]):
            with self.subTest(markers=len(markers)):
                h = self.harness(markers)
                rc, err, seen, opens = h.run_main(ARGS, h.prod_env)
                self.assertEqual(rc, "exec", err)
                self.assertEqual(h.after_jar(seen),
                                 ["arg1", "--RTS", "+RTS", "arg2"])
                self.assertEqual(opens, [str(h.target)])

    def test_terminator_inside_bracket_and_max_payload(self):
        h = self.harness([marker("all", b"-G2" + b" " * 16381)])
        args = ["+RTS", "-G2", "--RTS", "+RTS", "arg2"]
        rc, err, seen, opens = h.run_main(args, h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.after_jar(seen), args[2:])
        self.assertEqual(opens, [str(h.target)])

    def test_positive_production_all_translation_and_ghcrts_precedence(self):
        h = self.harness([marker("all")])
        rc, _, seen, _ = h.run_main(["+RTS", "-K2m", "-RTS", "x"],
                                    {**h.prod_env, "GHCRTS": "-K1m"})
        self.assertEqual(rc, "exec")
        self.assertEqual(h.rts_props(seen),
                         ["-Dghcjvm.rts.stackLimit=262144"])
        self.assertEqual(h.after_jar(seen), ["x"])

    def test_positive_legacy_route_unchanged(self):
        for markers in ((), [marker("ignoreAll")]):
            with self.subTest(markers=len(markers)):
                h = self.harness(markers)
                rc, err, seen, opens = h.run_main(ARGS, h.legacy_env)
                self.assertEqual(rc, "exec", err)
                self.assertEqual(h.after_jar(seen), ["arg1", "+RTS", "arg2"])
                self.assertEqual(opens, [str(h.target)])

    def test_negative_malformed_duplicate_oversized_marker_refuses(self):
        cases = {
            "bogus-policy": [marker("bogus")],
            "blank-payload": [b"GHCRTS1\nall\n  \n"],
            "non-ascii": [marker("all", b"\xff")],
            "extra-byte": [marker("all", b"x" * 16385)],
            "bad-magic": [b"GHCRTS2\nall\n\n"],
            "duplicate": [marker("ignoreAll"), marker("ignoreAll")],
            "oversized": [marker("all", b"-G3" + b" " * 16400)],
        }
        for name, markers in cases.items():
            with self.subTest(case=name):
                h = self.harness(markers)
                rc, err, seen, _ = h.run_main(ARGS, h.prod_env)
                self.assertEqual(rc, 2)
                self.assertIn("UNSUPPORTED", err)
                self.assertEqual(seen, {})

    def test_negative_diagnostic_precedence_preserved(self):
        h = self.harness([marker("bogus")])
        # RTS bracket error wins over the deferred marker refusal.
        rc, err, seen, _ = h.run_main(["+RTS", "-M1m", "-RTS"], h.prod_env)
        self.assertEqual(rc, 2)
        self.assertIn("-M1m", err)
        self.assertEqual(seen, {})
        # Production-java binding error wins over the marker refusal.
        bad = {**h.prod_env, "JAVA_HOME": str(h.root / "missing-jdk")}
        rc, err, seen, _ = h.run_main([], bad)
        self.assertEqual(rc, 2)
        self.assertIn("JAVA_HOME", err)
        self.assertEqual(seen, {})


class W314BellTriad(unittest.TestCase):
    def harness(self, policy="all"):
        h = LinkedHarness([marker(policy)])
        self.addCleanup(h.cleanup)
        return h

    def test_regression_three_bells_set_one_launch_property(self):
        h = self.harness()
        rc, err, seen, _ = h.run_main(["+RTS", "-B", "-B", "-B", "-RTS"],
                                      h.prod_env)
        self.assertEqual((rc, err), ("exec", ""))
        self.assertEqual(h.rts_props(seen), ["-Dghcjvm.rts.ringBell=true"])
        self.assertEqual(h.after_jar(seen), [])

    def test_positive_ghcrts_brackets_and_program_arguments(self):
        h = self.harness()
        args = ["+RTS", "-B", "-RTS", "x", "+RTS", "-B", "--RTS", "-BB"]
        rc, err, seen, _ = h.run_main(args, {**h.prod_env, "GHCRTS": "-B"})
        self.assertEqual((rc, err), ("exec", ""))
        self.assertEqual(h.rts_props(seen), ["-Dghcjvm.rts.ringBell=true"])
        self.assertEqual(h.after_jar(seen), ["x", "--RTS", "-BB"])

    def test_negative_attached_argument_is_a_native_usage_error(self):
        h = self.harness()
        for bad in ("-BB", "-Bfoo"):
            with self.subTest(bad=bad):
                rc, err, seen, _ = h.run_main(["+RTS", "-B", bad], h.prod_env)
                self.assertEqual((rc, seen), (1, {}))
                self.assertEqual(err, "T12870: flag -B given an argument "
                                 f"when none was expected: {bad}\n")

    def test_negative_restricted_link_keeps_policy_enforcement_in_jar(self):
        h = self.harness("some")
        args = ["+RTS", "-B", "-RTS"]
        rc, err, seen, _ = h.run_main(args, h.prod_env)
        self.assertEqual((rc, err), ("exec", ""))
        self.assertEqual(h.rts_props(seen), [])
        self.assertEqual(h.after_jar(seen), args)


if __name__ == "__main__":
    unittest.main()
