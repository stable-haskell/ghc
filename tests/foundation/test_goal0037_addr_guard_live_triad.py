#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check wide address loops through the installed compiler.

Before join-budget propagation there were only two guarded backedges
in Main and neither worker contained the two address loops. Check the
generated loops and compare both JVMs with native GHC and an independent
checksum at byte boundaries and across a fuel refill.
"""
import os
import re
import subprocess
import unittest
import zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
BENCH = ("benchmarks/harness/BenchmarkHarness.hs", "benchmarks/suite/tier2/addr-scan-copy/Main.hs")
SMALL_ROWS = [(0, 1, 0), (1, 1, 0), (251, 2, 249), (252, 3, 7)]  # (bytes, rounds, seed)
LONG_ROWS = [(262144, 1, 0)]


def bench_output(nbytes, rounds, seed_base, iters=1):
    """Independent oracle from Main.hs + harness: ``prepare`` runs
    ``roundOp bytes rounds (seed+k)`` for ``k=rounds..1`` (Main.hs:57-62);
    ``roundOp`` fills seed ``rounds+seed+k``, copies all bytes, checksums
    ``(j*31+fill)%251`` (Main.hs:24-48). Seeds/mix: BenchmarkHarness.hs:80-100.
    """
    def round_checksum(seed):
        return sum(sum((j * 31 + rounds + seed + k) % 251 for j in range(nbytes))
                   for k in range(rounds, 0, -1))

    lines, mix = [], 0
    for i in range(iters):
        seed = 1 + ((seed_base + 104729 * i) % 2147483646)
        result = round_checksum(seed)
        lines.append(f"{seed} {result}\n")
        mix = (1664525 * mix + result + 1013904223) % 2**64
    return ("".join(lines) + f"checksum {mix & 0x7FFFFFFF}\n").encode()


class AddrGuardLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms, cls._jars, cls._nat = (temurin, graal), {}, {}

    def _compile_args(self):
        return ["-O1", "--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main", "-o", "app.jar"]

    def _bench(self):
        if "bench" not in self._jars:
            land = self.workdir("bench")
            for rel in BENCH:
                (land / Path(rel).name).write_bytes((ROOT / rel).read_bytes())
            self.compile(self.ghc, self._compile_args() + list(Path(p).name for p in BENCH),
                         "app.jar", land)
            self._jars["bench"] = (land / "app.jar", land, [Path(p).name for p in BENCH])
        return self._jars["bench"]

    def _run_vm(self, java, jar, *args):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
                                 f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2",
                                 "-XX:-UsePerfData", "-jar", str(jar), *args])

    def _run_native(self, key, land, srcs, *args):
        if key not in self._nat:
            native = land / "native_app"
            comp = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *srcs],
                                  cwd=land, timeout=300, capture_output=True,
                                  env={k: os.environ[k] for k in ("HOME", "TMPDIR", "PATH", "LANG",
                                          "LIBRARY_PATH", "NIX_LDFLAGS") if k in os.environ})
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self._nat[key] = native
        return self.run_program([str(self._nat[key]), *args])

    def _check(self, jar, land, srcs, argv, want):
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
        r = self._run_native("bench", land, srcs, *argv)
        self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")

    def _check_bench(self, rows):
        jar, land, srcs = self._bench()
        for nbytes, rounds, seed_base in rows:
            argv = ("--warmup=0", "--iterations=1", f"--seed={seed_base}", f"--bytes={nbytes}", f"--rounds={rounds}")
            self._check(jar, land, srcs, argv, (0, bench_output(nbytes, rounds, seed_base), b""))

    def _loops(self, jar, land):
        """[(name, guard_sites, backward_gotos)] from fixture-JDK javap -c -p."""
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(z.read("hs/main/Main.class"))
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
                                "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
                                "-c", "-p", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        methods, name, sites, backs = [], None, 0, 0
        for ln in res.stdout.decode().splitlines():
            s = ln.strip()
            if s.endswith(");") and "(" in s and ln.startswith("  ") and not ln.startswith("   "):
                if name is not None:
                    methods.append((name, sites, backs))
                name, sites, backs = s.rsplit("(", 1)[0].rsplit(" ", 1)[-1], 0, 0
                continue
            if name is None:
                continue
            if "Method ghcjvm/rts/Fiber.tryEnterBoundedTail:" in s:
                sites += 1
            m = re.match(r"(\d+): goto(?:_w)?\s+(\d+)$", s)
            if m and int(m.group(2)) < int(m.group(1)):
                backs += 1
        if name is not None:
            methods.append((name, sites, backs))
        return methods

    def test_regression_wide_addr_loops_and_byte_boundaries(self):
        jar, land, _ = self._bench()
        methods = self._loops(jar, land)
        wide = [m for m in methods if m[1] >= 2 and m[2] >= m[1] and m[0].endswith("$direct")]
        # Measured delta: baseline 2 guard invokes / 0 wide methods;
        # candidate 4 guard invokes / 1 wide method (see docstring).
        self.assertGreaterEqual(sum(m[1] for m in methods), 4)
        self.assertGreaterEqual(len(wide), 1, f"wide addr workers: {wide}")
        self._check_bench(SMALL_ROWS)

    def test_positive_long_path_across_fuel(self):
        self._check_bench(LONG_ROWS)

    def test_negative_malformed_bytes_fail_closed(self):
        jar, land, srcs = self._bench()
        argv = ("--warmup=0", "--iterations=1", "--seed=0", "--bytes=abc", "--rounds=1")
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertNotEqual(r.returncode, 0, f"{java}: malformed argv ran")
            self.assertEqual(r.stdout, b"")
        r = self._run_native("bench", land, srcs, *argv)
        self.assertNotEqual(r.returncode, 0, "native: malformed argv ran")
        self.assertEqual(r.stdout, b"")


if __name__ == "__main__":
    unittest.main()
