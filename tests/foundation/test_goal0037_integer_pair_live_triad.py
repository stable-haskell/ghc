#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production integerQuotRem#/integerDivMod# pair path: live triad.

Regression: before 975345406 production lowering never linked
``IntegerFastOps.evalPairBoundedToScratch`` for the unboxed pair workers
(quot/rem mode 0, div/mod mode 1), so the linkage assertion fails
there. Positive (+): the canonical ``integer-divmod`` benchmark,
compiled unmodified with the harness at ``-O1``, on signed multi-limb
values around powers of two; its ``checkPair`` reconstructs and
sign-checks truncated and flooring results, and every row here is
checked byte-exactly against a Python oracle and pinned native GHC
on Temurin and GraalVM under ``-Xverify:all``. Negative (-): spoofed
endpoint, malformed numeric argv, and zero modulus (``--bits=0``)
fail closed with empty stdout on both JVMs.
"""
import os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
PAIR, SPOOF = b"evalPairBoundedToScratch", b"evalPairBoundedToScratcX"
PAIR_LINK = ("Method ghcjvm/rts/IntegerFastOps.evalPairBoundedToScratch:"
             "(Lghcjvm/rts/Fiber;ILjava/lang/Object;Ljava/lang/Object;"
             "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)Z")
BENCH = ("benchmarks/harness/BenchmarkHarness.hs", "benchmarks/suite/tier2/integer-divmod/Main.hs")
# (seed_base, bits, pairs, iterations, warmup)
SMALL_ROWS = [(0, 64, 8, 1, 0), (0, 128, 32, 1, 0)]
POSITIVE_ROWS = [(1, 128, 24, 2, 0), (12345, 256, 48, 1, 1), (999983, 257, 32, 2, 0)]


def _signed_around(seed, i, k):
    mag = 1 << k
    return ((seed * 1103515245 + i * 12345) % (2 * mag + 1)) - mag


def _kernel(seed, bits, pairs):
    a = b = 0
    for i in range(pairs):
        k = 1 + ((seed + i) % bits)
        n = _signed_around(seed, i, k)
        d = _signed_around(seed + 7, i * 3 + 1, k) or 1
        q = abs(n) // abs(d)
        if (n < 0) != (d < 0): q = -q
        r = n - q * d
        q2, m = n // d, n - (n // d) * d
        a += q + q2
        b += r + m
    return ((a + b + 2**63) % 2**64) - 2**63


def bench_output(seed_base, bits, pairs, iters, warmup):
    """Independent oracle mirroring BenchmarkHarness seed/mix/output."""
    lines, mix = [], 0
    for idx in range(warmup, warmup + iters):
        seed = 1 + ((seed_base + 104729 * idx) % 2147483646)
        result = _kernel(seed, bits, pairs)
        lines.append(f"{seed} {result}\n")
        mix = (1664525 * mix + (result % 2**64) + 1013904223) % 2**64
    return ("".join(lines) + f"checksum {mix & 0x7FFFFFFF}\n").encode()


class IntegerPairLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms, cls._jars, cls._nat = (temurin, graal), {}, {}
    def _compile_args(self):
        return ["-O1", "--make", "--target=jvm", "--rts-abi=production", "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main", "-o", "app.jar"]
    def _bench(self):
        if "bench" not in self._jars:
            land = self.workdir("bench")
            for rel in BENCH:
                (land / Path(rel).name).write_bytes((ROOT / rel).read_bytes())
            self.compile(self.ghc, self._compile_args() + list(Path(p).name for p in BENCH), "app.jar", land)
            self._jars["bench"] = (land / "app.jar", land, [Path(p).name for p in BENCH])
        return self._jars["bench"]
    def _run_vm(self, java, jar, *args):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
                                 f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2",
                                 "-XX:-UsePerfData", "-jar", str(jar), *args])
    def _check_fail_closed(self, jar, land, srcs, argv):
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertNotEqual(r.returncode, 0, f"{argv}: {java} ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"", f"{argv}: {java} printed")
        if srcs is not None:
            r = self._run_native(land, srcs, *argv)
            self.assertNotEqual(r.returncode, 0, f"{argv}: native ran")
            self.assertEqual(r.stdout, b"", f"{argv}: native printed")
    def _run_native(self, land, srcs, *args):
        if "bench" not in self._nat:
            native = land / "native_app"
            comp = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *srcs],
                                  cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:]); self._nat["bench"] = native
        return self.run_program([str(self._nat["bench"]), *args])
    def _check_bench(self, rows):
        jar, land, srcs = self._bench()
        for seed_base, bits, pairs, iters, warmup in rows:
            argv = ("--warmup=%d" % warmup, "--iterations=%d" % iters, "--seed=%d" % seed_base,
                    "--bits=%d" % bits, "--pairs=%d" % pairs)
            want = (0, bench_output(seed_base, bits, pairs, iters, warmup), b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self._run_native(land, srcs, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")
    def _pair_opcodes(self, jar, land):
        """Both pair opcodes: pushInt right after aload_1 (Fiber) at each bounded invoke."""
        clsdir = land / "cls"; (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z: (clsdir / "hs" / "main" / "Main.class").write_bytes(z.read("hs/main/Main.class"))
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m", "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData", "-c", "-p", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:]); lines = res.stdout.decode().splitlines(); ops = set()
        for i, line in enumerate(lines):
            if PAIR_LINK not in line: continue
            for j in range(i - 1, max(-1, i - 25), -1):
                push = lines[j + 1].split(":")[-1].strip() if lines[j].rstrip().endswith("aload_1") else ""
                if push in ("iconst_0", "iconst_1", "bipush 0", "bipush 1"): ops.add(int(push[-1])); break
        return ops
    def test_regression_pair_linkage_and_small_rows(self):
        jar, land, _ = self._bench()
        self.assertEqual(self._pair_opcodes(jar, land), {0, 1},
                         "quotRem/divMod pair workers must both link evalPairBoundedToScratch (pairOp 0 and 1)")
        self._check_bench(SMALL_ROWS)
    def test_positive_multilimb_near_powers_of_two(self):
        self._check_bench(POSITIVE_ROWS)
    def test_negative_spoofed_endpoint_refused(self):
        jar, land, _ = self._bench(); bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(PAIR, data); data = data.replace(PAIR, SPOOF, 1)
                zout.writestr(item, data)
        argv = ("--warmup=0", "--iterations=1", "--seed=0", "--bits=64", "--pairs=4")
        self._check_fail_closed(bad, land, None, argv)
    def test_negative_malformed_and_zero_modulus_fail_closed(self):
        jar, land, srcs = self._bench()
        base = ["--warmup=0", "--iterations=1", "--seed=0", "--bits=64", "--pairs=4"]
        for argv in [tuple("--bits=abc" if a.startswith("--bits=") else a for a in base),
                     tuple("--pairs=x" if a.startswith("--pairs=") else a for a in base),
                     tuple("--bits=0" if a.startswith("--bits=") else a for a in base),
                     tuple("--iterations=0" if a.startswith("--iterations=") else a for a in base)]:
            self._check_fail_closed(jar, land, srcs, argv)


if __name__ == "__main__":
    unittest.main()
