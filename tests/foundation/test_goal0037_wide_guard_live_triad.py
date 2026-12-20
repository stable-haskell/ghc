#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise captured worker loops through the installed JVM compiler.

The original bytearray kernel had four bounded tail guards, with only
one backedge per method. Both fill workers now loop through two exit
join sites in a single method. Check the actual invoke instructions
and backward branches with javap, independently of worker numbering.

Compare the native program and both JVMs against an independent oracle
for wraparound, sign changes, equal writes, and long runs crossing fuel
boundaries. Reject a damaged guard and malformed input.
"""
import os, re, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
GUARD, SPOOF = b"tryEnterBoundedTail", b"tryEnterBoundedTaiX"
BENCH = ("benchmarks/harness/BenchmarkHarness.hs", "benchmarks/suite/tier2/bytearray-compare-copy/Main.hs")
SMALL_ROWS = [("eq", 0, 1, 0, 1), ("eq", 1, 1, 249, 1), ("eq", 251, 2, 0, 1), ("eq", 252, 1, 249, 1),
              ("eq", 251, 1, 0, 2), ("copy", 251, 2, 249, 1), ("copy", 2, 3, 248, 1),
              ("first-diff", 1, 1, 249, 1), ("first-diff", 251, 1, 248, 1), ("first-diff", 2, 2, 249, 1),
              ("last-diff", 1, 1, 249, 1), ("last-diff", 251, 1, 0, 1), ("last-diff", 252, 2, 248, 1),
             ("last-diff", 251, 1, 249, 1), ("last-diff", 253, 1, 0, 1)]
LONG_ROWS = [("eq", 262144, 2, 7, 1), ("copy", 262144, 1, 12345, 1)]
SMALL_SRC = ("module Main where\nimport System.Environment (getArgs)\nmain :: IO ()\nmain = do\n"
             "  args <- getArgs\n  case args of\n    (\"len\" : xs : _) -> print (length xs)\n"
             "    (\"calc\" : _) -> print ((17 + 25) * 3 - 1000)\n    _ -> putStrLn \"usage-small\"\n")


def bench_output(variant, nbytes, rounds, seed_base, iters=1):
    """Independent oracle: fill (i+seed+r)%251, sign-only compare, checksum.

    Both diff sites write (seed+r+1)%251 (Main.hs:92,97) -- at the last
    index that is not (original+1)%251 unless nbytes%251==1.
    """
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
            s, c = round_op(seed, k)
            sign += s
            chk += c
        lines.append(f"{seed} {sign + chk}\n"); mix = (1664525 * mix + sign + chk + 1013904223) % 2**64
    return ("".join(lines) + f"checksum {mix & 0x7FFFFFFF}\n").encode()


class WideGuardLiveTriad(InstalledCompilerFixture):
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
    def _wide(self, jar, land):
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
    def test_regression_wide_linkage_and_small_boundaries(self):
        jar, land, _ = self._bench(); methods = self._wide(jar, land)
        wide = [m for m in methods if m[1] >= 2 and m[2] >= m[1] and m[0].endswith("$direct")]
        self.assertGreaterEqual(sum(m[1] for m in methods), 8)
        self.assertGreaterEqual(sum(m[2] for m in methods), 8)
        self.assertGreaterEqual(len(wide), 2, f"two-site wide workers: {wide}")
        self._check_bench(SMALL_ROWS)
        # --subvariant is the canonical fallback spelling (Main.hs:73-75).
        jar, land, srcs = self._bench()
        argv = ("--warmup=0", "--iterations=1", "--seed=249", "--bytes=251",
                "--rounds=1", "--subvariant=last-diff")
        self._check(jar, land, srcs, "bench", argv,
                    (0, bench_output("last-diff", 251, 1, 249, 1), b""))
    def test_positive_long_fuel_exit(self):
        self._check_bench(LONG_ROWS)
    def test_negative_spoofed_guard_refused(self):
        jar, land, _ = self._bench(); bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(GUARD, data); data = data.replace(GUARD, SPOOF, 1)
                zout.writestr(item, data)
        argv = ("--warmup=0", "--iterations=1", "--seed=0", "--bytes=251", "--rounds=1", "--variant=eq")
        for java in self.vms:
            r = self._run_vm(java, bad, *argv)
            self.assertNotEqual(r.returncode, 0, f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed jar printed")
    def test_negative_decline_and_malformed_fail_closed(self):
        land = self.workdir("small"); (land / "Main.hs").write_text(SMALL_SRC, encoding="utf-8")
        self.compile(self.ghc, self._compile_args() + ["Main.hs"], "app.jar", land)
        jar = land / "app.jar"
        wide = [m for m in self._wide(jar, land) if m[1] >= 2 and m[2] >= m[1]]
        self.assertEqual(wide, [], f"unexpected wide workers: {wide}")
        for argv, expected in [(("len", ""), b"0\n"), (("len", "a b"), b"3\n"), (("calc",), b"-874\n")]:
            self._check(jar, land, ["Main.hs"], "small", argv, (0, expected, b""))
        jar, land, srcs = self._bench()
        for argv in [("--warmup=0", "--iterations=1", "--seed=0", "--bytes=abc", "--rounds=1", "--variant=eq"),
                     ("--warmup=0", "--iterations=1", "--seed=abc", "--bytes=251", "--rounds=1", "--variant=eq")]:
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertNotEqual(r.returncode, 0, f"{java}: malformed argv ran"); self.assertEqual(r.stdout, b"")
            r = self._run_native("bench", land, srcs, *argv)
            self.assertNotEqual(r.returncode, 0, "native: malformed argv ran"); self.assertEqual(r.stdout, b"")
if __name__ == "__main__":
    unittest.main()
