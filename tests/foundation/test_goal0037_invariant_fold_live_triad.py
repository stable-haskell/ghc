#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Invariant-capturing strict fold: live triad.

Regression: canonical ``higher-order-pap`` fusion (``-O1``) folds
``[0..items-1]`` reusing captured ``seed`` per element. Production
lowering must run it as an inline ``long`` accumulator over the
realized spine linked to ``Thunk.strictFoldReady(Fiber)Z`` every
iteration, leaving ``seed`` unchanged. Pre-fix no such linkage
exists: the linkage assertion fails, and the spoofed-endpoint
check fails cleanly on a bounded count (never a class-bytes dump).
All legs byte-check against independent Python and native-GHC
oracles on Temurin+GraalVM 25 under ``-Xverify:all``. Positive:
exact per-seed fusion incl. near-minimum seed/items, changed
arithmetic, incl. Int64-boundary overflow (``maxBound``/``minBound``
seed and elements, accumulation crossing the wrap). Negative: poison
invariant on empty spine never demanded; a lazy spine's raising
element is caught with stable output iff demanded (undemanded beyond
a runtime ``take`` prefix, or at ``take 0``/negative counts, never
fires); closure-escape spine declines; spoofing only the
``strictFoldReady`` endpoint makes the real fusion run fail with
that corrupted method's linkage error (class checks pass, no
JVM crash). The opaque application uses the same arithmetic. Its
additional gate must be live only in the forwarding worker. Breaking
that reference must leave the fusion variant runnable.
"""
import os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
FOLD_NAME = b"strictFoldReady"
APPLY_NAME = b"strictFoldApplyReady"
FOLD_LINK = "Thunk.strictFoldReady:(Lghcjvm/rts/Fiber;)Z"
# Same length as FOLD_NAME, so the spoofed class stays well-formed.
SPOOFED_NAME = b"strictFoldReadX"
# Exact loader refusals acceptable for a corrupted method reference.
LINKAGE_ERRORS = (b"NoSuchMethodError", b"IncompatibleClassChangeError", b"AbstractMethodError")
# Stderr markers meaning verification failed or the JVM crashed, i.e.
# anything other than a clean linkage refusal of the spoofed run.
NOT_LINKAGE = (b"VerifyError", b"ClassFormatError", b"hs_sigsegv", b"Internal Error", b"fatal error")
SUITE = ROOT / "benchmarks/suite/tier1/higher-order-pap/Main.hs"
HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

def wrap64(n): return ((n + 2**63) % 2**64) - 2**63

def fusion(seed, items):
    acc = 0
    for i in range(items):
        term = wrap64(wrap64(wrap64(seed + i) + wrap64(seed + 7919 * i)) * 33 + wrap64(seed * 31 + 104729 * i))
        acc = wrap64(acc + term)
    return acc

def bench_out(n, items):
    seeds = [1 + (104729 * i) % 2147483646 for i in range(n)]
    res = [fusion(s, items) for s in seeds]
    chk = 0
    for r in res:
        chk = (1664525 * chk + r % 2**64 + 1013904223) % 2**64
    rows = [f"{s} {r}" for s, r in zip(seeds, res)] + [f"checksum {chk & 0x7FFFFFFF}"]
    return ("\n".join(rows) + "\n").encode()

def inv_oracle(seed, xs):
    acc = 0
    for x in xs: acc = wrap64(acc + seed * 5 + x * 11 - 3)
    return acc

def lazy_oracle(seed, k):
    # take k [10, error "demanded-poison", 30]: the raising element
    # is demanded iff k >= 2; otherwise only the taken prefix folds.
    if k >= 2:
        return b"caught\n"
    return f"{inv_oracle(seed, [10][:max(k, 0)])}\n".encode()

def esc_oracle(seed):
    acc = 0
    for t in (seed + 1, seed * 3, seed - 10): acc = wrap64(acc + t)
    return acc

POS_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE invFold #-}
invFold :: Int -> [Int] -> IO Int
invFold seed xs = pure $! foldl' (\\acc i -> acc + (seed * 5 + i * 11) - 3) 0 xs
{-# NOINLINE lazyFold #-}
lazyFold :: Int -> Int -> Int
lazyFold seed k = foldl' (\\acc i -> acc + (seed * 5 + i * 11) - 3) 0 (take k [10, error "demanded-poison", 30])
runLazy :: Int -> Int -> IO ()
runLazy seed k = do
  r <- (try (evaluate (lazyFold seed k)) :: IO (Either SomeException Int))
  case r of
    Left _ -> putStrLn "caught"
    Right v -> print v
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("inv" : s : vs : _) -> invFold (read s) (read vs) >>= print
    ("empty" : _) -> invFold (error "poison-seed") [] >>= print
    ("lazy" : s : ks : _) -> runLazy (read s) (read ks)
    _ -> putStrLn "usage-pos"
"""
ESC_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE escFold #-}
escFold :: Int -> IO Int
escFold seed = pure $! foldl' (\\acc g -> acc + g seed) 0 [(\\x -> x + 1), (\\x -> x * 3), (\\x -> x - 10)]
main :: IO ()
main = do
  args <- getArgs
  case args of
    (s : _) -> escFold (read s) >>= print
    _ -> putStrLn "usage-esc"
"""

class InvariantFoldLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._built = {}

    def _compile(self, name, files):
        if name in self._built:
            return self._built[name]
        land = self.workdir(name)
        for src, dst in files:
            data = Path(src).read_bytes() if isinstance(src, Path) else src.encode()
            (land / dst).write_bytes(data)
        names = [d for _, d in files]
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar", *names]
        self.compile(self.ghc, args, "app.jar", land)
        native = land / "native_app"
        c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *names],
                           cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(c.returncode, 0, c.stderr[-2000:])
        built = (land / "app.jar", land, native)
        return self._built.setdefault(name, built)

    def _run_vm(self, java, jar, *a):
        argv = [str(java), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
                f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2",
                "-XX:-UsePerfData", "-jar", str(jar), *a]
        return self.run_program(argv)

    def _check(self, built, rows):
        jar, _land, native = built
        for argv, wantb in rows:
            want = (0, wantb, b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self.run_program([str(native), *argv])
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")

    def _assert_link(self, built, present, endpoint=FOLD_LINK):
        jar, land, _native = built
        clsdir = land / "cls"
        (clsdir / "hs/main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs/main/Main.class").write_bytes(z.read("hs/main/Main.class"))
        r = self.run_program([
            str(self.jdk / "javap"),
            "-J-Xmx192m", "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main",
        ])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        linked = endpoint.encode() in r.stdout
        self.assertEqual(linked, present, f"linkage={linked} want={present}")

    def _suite(self):
        return self._compile(
            "suite", [(HARNESS, "BenchmarkHarness.hs"), (SUITE, "Main.hs")]
        )

    def test_regression_fusion_invariant_seed_over_real_spine(self):
        self._check_suite_variant("fusion", FOLD_LINK)

    def test_regression_opaque_worker_over_real_spine(self):
        self._check_suite_variant("opaque-pap", "Thunk.strictFoldApplyReady:(Lghcjvm/rts/Fiber;)Z")

    def _check_suite_variant(self, variant, endpoint):
        built = self._suite()
        self._assert_link(built, True, endpoint)
        cases = ((8, 3), (1, 2), (0, 2), (65_537, 3))  # (items, iterations)
        rows = []
        for items, n in cases:
            argv = (
                "--warmup", "0", "--iterations", str(n), "--seed", "0",
                f"--items={items}", f"--variant={variant}",
            )
            rows.append((argv, bench_out(n, items)))
        self._check(built, rows)

    def test_negative_spoofed_endpoint_refused_on_real_fusion_run(self):
        self._check_spoofed("fusion", FOLD_NAME, SPOOFED_NAME)

    def test_negative_broken_apply_gate_is_specific_to_opaque_worker(self):
        bad = self._check_spoofed("opaque-pap", APPLY_NAME, b"strictFoldApplyReadX")
        for java in self.vms:
            result = self._run_vm(java, bad, "--warmup", "0", "--iterations", "3",
                                  "--seed", "0", "--items=8", "--variant=fusion")
            self.assertEqual((result.returncode, result.stdout, result.stderr),
                             (0, bench_out(3, 8), b""))

    def _check_spoofed(self, variant, real, spoofed):
        self.assertEqual(len(real), len(spoofed))
        jar, land, _native = self._suite()
        bad = land / f"spoofed-{variant}.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for it in zin.infolist():
                data = zin.read(it.filename)
                if it.filename == "hs/main/Main.class":
                    # Count first: assertIn would dump the whole class
                    # bytes into the failure message when linkage is
                    # absent (the pre-fix baseline).
                    count = data.count(real)
                    self.assertGreaterEqual(
                        count, 1,
                        f"{real!r} occurs {count}x in Main.class; "
                        "cannot spoof the strict-fold endpoint",
                    )
                    # Corrupt every Utf8 occurrence, same length, so
                    # the class remains well-formed and verifiable.
                    data = data.replace(real, spoofed)
                zout.writestr(it, data)
        argv = (
            "--warmup", "0", "--iterations", "3", "--seed", "0",
            "--items=8", f"--variant={variant}",
        )
        for java in self.vms:
            r = self._run_vm(java, bad, *argv)
            err = r.stderr[-2000:]  # bounded tail for failure messages
            # A signal death is a JVM crash, not a clean refusal.
            self.assertGreater(r.returncode, 0, f"{java}: died by signal: {err!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed run printed output")
            # The failure must name the corrupted method's linkage
            # error, not be an arbitrary non-zero exit.
            self.assertIn(spoofed, r.stderr, f"{java}: refusal lacks {spoofed!r}: {err!r}")
            self.assertTrue(any(m in r.stderr for m in LINKAGE_ERRORS),
                            f"{java}: refusal is not a linkage error: {err!r}")
            # Class checks (-Xverify:all) passed; no JVM crash.
            for marker in NOT_LINKAGE:
                self.assertNotIn(marker, r.stderr, f"{java}: shows {marker!r}, not clean linkage: {err!r}")
        return bad

    def test_positive_changed_arithmetic_and_empty_poison_invariant(self):
        built = self._compile("pos", [(POS_SRC, "Main.hs")])
        self._assert_link(built, True)
        # Boundary rows wrap at Int64: max/min seed, max element, and
        # accumulation crossing the wrap; Python + native oracles agree.
        cases = ((0, []), (1, [0]), (7, [1, -2, 3]), (-5, [10, -20]), (2**62, [3]),
                 (2**63 - 1, [1]), (2**63 - 1, [2**63 - 1]),
                 (-2**63, [1]), (-2**63, [-1, 2]), (2**62, [2**62, 2**62]))
        rows = [(("inv", str(s), str(xs)), f"{inv_oracle(s, xs)}\n".encode()) for s, xs in cases]
        rows.append((("empty",), b"0\n"))
        self._check(built, rows)

    def test_negative_lazy_spine_demanded_poison_caught(self):
        # Runtime take count: k<2 never demands the raising element
        # (prefix folds exactly, incl. an Int64-boundary seed at k=1);
        # k>=2 demands it and the catch yields stable "caught" output
        # on both JVMs and native, never a crash or partial number.
        built = self._compile("pos", [(POS_SRC, "Main.hs")])
        cases = ((7, -1), (7, 0), (7, 1), (7, 2), (7, 3), (2**63 - 1, 1), (-2**63, 2))
        rows = [(("lazy", str(s), str(k)), lazy_oracle(s, k)) for s, k in cases]
        self._check(built, rows)

    def test_negative_closure_escape_declines(self):
        built = self._compile("esc", [(ESC_SRC, "Main.hs")])
        self._assert_link(built, False)
        rows = [((str(s),), f"{esc_oracle(s)}\n".encode()) for s in (0, 1, -7, 2**62)]
        self._check(built, rows)

if __name__ == "__main__": unittest.main()
