#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise the byte-store strip through the installed JVM compiler.

Regression: at 0344cdae8 the real ByteArray module failed verification
on both JVMs (``Bad type operand stack laload`` in ``b60$direct``): after
the status branches the out slot's stack-map type was ``Object``, not
``[J``, so the committed-index ``laload`` had no ``long[]`` operand. The
fix casts the out slot to ``[J`` before that load. Check the actual
``ByteArrayOps.writeWord8Strip`` invoke in a ``$direct`` method with
javap, then compare both JVMs (``-Xverify:all``) and native against an
independent oracle on seeded canonical cases; reject a spoofed strip
name and malformed argv, and prove a near-miss program runs exactly.
"""
import os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
STRIP, SPOOF = b"writeWord8Strip", b"writeWord8StriX"
BENCH = ("benchmarks/harness/BenchmarkHarness.hs", "benchmarks/suite/tier2/bytearray-compare-copy/Main.hs")
SMALL_ROWS = [("eq", 0, 1, 0, 1), ("eq", 251, 2, 0, 1), ("eq", 252, 1, 249, 1),
              ("copy", 251, 2, 249, 1), ("first-diff", 251, 1, 248, 1),
              ("last-diff", 251, 1, 249, 1), ("last-diff", 1, 1, 249, 1)]
LONG_ROWS = [("eq", 8193, 2, 7, 1), ("copy", 262144, 1, 12345, 1)]
SMALL_SRC = ("module Main where\nimport System.Environment (getArgs)\nmain :: IO ()\nmain = do\n"
             "  args <- getArgs\n  case args of\n    (\"len\" : xs : _) -> print (length xs)\n"
             "    _ -> putStrLn \"usage-small\"\n")


def bench_output(variant, nbytes, rounds, seed_base, iters=1):
    """Independent oracle: fill (i+seed+r)%251, sign-only compare, checksum."""
    def round_op(seed, r):
        t = sum((i + seed + r) % 251 for i in range(nbytes))
        if variant not in ("first-diff", "last-diff"):
            return 0, t
        fa = ((0 if variant == "first-diff" else nbytes - 1) + seed + r) % 251
        w = (seed + r + 1) % 251
        return (fa > w) - (fa < w), t - fa + w
    lines, mix = [], 0
    for i in range(iters):
        seed, sign, chk = 1 + ((seed_base + 104729 * i) % 2147483646), 0, 0
        for k in range(rounds):
            s, c = round_op(seed, k); sign += s; chk += c
        lines.append(f"{seed} {sign + chk}\n"); mix = (1664525 * mix + sign + chk + 1013904223) % 2**64
    return ("".join(lines) + f"checksum {mix & 0x7FFFFFFF}\n").encode()


class StripLiveTriad(InstalledCompilerFixture):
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
    def _run_native(self, key, land, srcs, *args):
        if key not in self._nat:
            native = land / "native_app"
            comp = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *srcs],
                                  cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:]); self._nat[key] = native
        return self.run_program([str(self._nat[key]), *args])
    def _check(self, jar, land, srcs, key, argv, want):
        for java in self.vms:
            r = self._run_vm(java, jar, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
        r = self._run_native(key, land, srcs, *argv)
        self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")
    def _check_bench(self, rows):
        jar, land, srcs = self._bench()
        for variant, nbytes, rounds, seed_base, iters in rows:
            argv = ("--warmup=0", f"--iterations={iters}", f"--seed={seed_base}",
                    f"--bytes={nbytes}", f"--rounds={rounds}", f"--variant={variant}")
            self._check(jar, land, srcs, "bench", argv, (0, bench_output(variant, nbytes, rounds, seed_base, iters), b""))
    def _strip_sites(self, jar, land):
        """[(name, strip_invokes)] from fixture-JDK javap -c -p on Main."""
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(z.read("hs/main/Main.class"))
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
                                "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
                                "-c", "-p", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        methods, name, sites = [], None, 0
        for ln in res.stdout.decode().splitlines():
            s = ln.strip()
            if s.endswith(");") and "(" in s and ln.startswith("  ") and not ln.startswith("   "):
                if name is not None:
                    methods.append((name, sites))
                name, sites = s.rsplit("(", 1)[0].rsplit(" ", 1)[-1], 0
                continue
            if name is not None and "Method ghcjvm/rts/ByteArrayOps.writeWord8Strip:" in s:
                sites += 1
        if name is not None:
            methods.append((name, sites))
        return methods
    def test_regression_strip_marker_verifies_and_matches(self):
        jar, land, _ = self._bench(); methods = self._strip_sites(jar, land)
        self.assertGreaterEqual(sum(m[1] for m in methods), 1, f"no strip invoke: {methods}")
        self.assertTrue(any(m[1] >= 1 and m[0].endswith("$direct") for m in methods), f"strip not in $direct: {methods}")
        self._check_bench(SMALL_ROWS)
    def test_positive_long_chunk_and_fuel(self):
        self._check_bench(LONG_ROWS)
    def test_negative_spoofed_strip_and_malformed_refused(self):
        jar, land, srcs = self._bench(); bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(STRIP, data); data = data.replace(STRIP, SPOOF, 1)
                zout.writestr(item, data)
        argv = ("--warmup=0", "--iterations=1", "--seed=0", "--bytes=251", "--rounds=1", "--variant=eq")
        for java in self.vms:
            r = self._run_vm(java, bad, *argv)
            self.assertNotEqual(r.returncode, 0, f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed jar printed")
        for bad_argv in [("--warmup=0", "--iterations=1", "--seed=0", "--bytes=abc", "--rounds=1", "--variant=eq"),
                         ("--warmup=0", "--iterations=1", "--seed=abc", "--bytes=251", "--rounds=1", "--variant=eq")]:
            for java in self.vms:
                r = self._run_vm(java, jar, *bad_argv)
                self.assertNotEqual(r.returncode, 0, f"{java}: malformed argv ran"); self.assertEqual(r.stdout, b"")
            r = self._run_native("bench", land, srcs, *bad_argv)
            self.assertNotEqual(r.returncode, 0, "native: malformed argv ran"); self.assertEqual(r.stdout, b"")
    def test_negative_near_miss_declines_without_strip(self):
        land = self.workdir("small"); (land / "Main.hs").write_text(SMALL_SRC, encoding="utf-8")
        self.compile(self.ghc, self._compile_args() + ["Main.hs"], "app.jar", land)
        jar = land / "app.jar"
        sites = [(m, n) for m, n in self._strip_sites(jar, land) if n]
        self.assertEqual(sites, [], f"unexpected strip invokes: {sites}")
        for argv, expected in [(("len", ""), b"0\n"), (("len", "a b"), b"3\n")]:
            self._check(jar, land, ["Main.hs"], "small", argv, (0, expected, b""))


if __name__ == "__main__":
    unittest.main()
