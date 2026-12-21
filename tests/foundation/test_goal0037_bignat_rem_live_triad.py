#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""BigNat rem live triad: boot ``bigNatRem`` must invoke
``BigNatOps.tryRemEntry`` (ABI as ``tryAddEntry``). Fixture: OPAQUE
``step`` applying the direct unlifted ``bigNatRem`` to operands from
``bigNatFromWordList`` (comma-separated limbs, MS first), printed via
``bigNatToWordList``; divide-by-zero prints caught ``DivideByZero``.
Python-int oracle + native GHC on both JVMs (``-Xverify:all``).
Negatives patch only a copy of ``app.jar``: spoofed name -> linkage
error; same-length lookalike ``tryAddEntry`` -> sums, not remainder.
Pre-fix regression: carrier lacks ``tryRemEntry``. Out-of-scope shapes
(zero/exact, divisor one, multi-limb divisor, wide) use the fallback.
"""
import os, subprocess, unittest, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

REM_NAME = b"tryRemEntry"; ADD_NAME = b"tryAddEntry"
REM_SPOOF = REM_NAME[:-1] + b"X"
REM_LINK = "BigNatOps.tryRemEntry:(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
LINKAGE_ERRORS = (b"NoSuchMethodError", b"IncompatibleClassChangeError", b"AbstractMethodError")
NOT_LINKAGE = (b"VerifyError", b"ClassFormatError", b"hs_sigsegv", b"Internal Error", b"fatal error")
MAX_W = 2**64 - 1; BOOT_BIGNAT = "hs/ghc-internal/GHC/Internal/Bignum/BigNat.class"

SRC = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Internal.Bignum.BigNat (BigNat#, bigNatFromWordList, bigNatRem, bigNatToWordList)
import GHC.Internal.Types (Word (..))
import Control.Exception (ArithException (DivideByZero), evaluate, try)
import System.Environment (getArgs)
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : r) -> a : splitOn c r
parse :: String -> [Word]
parse s = map read (splitOn ',' s)
{-# OPAQUE step #-}
step :: BigNat# -> BigNat# -> BigNat#
step a b = bigNatRem a b
main :: IO ()
main = do
  (sa : sb : _) <- getArgs
  r <- try (evaluate (bigNatToWordList
        (step (bigNatFromWordList (parse sa)) (bigNatFromWordList (parse sb)))))
        :: IO (Either ArithException [Word])
  case r of
    Left DivideByZero -> putStrLn "DivideByZero"
    Left e -> ioError (userError (show e))
    Right xs -> print xs
"""

def val(limbs):
    v = 0
    for limb in limbs: v = (v << 64) | limb
    return v

def ora(alimbs, blimbs):
    a, b = val(alimbs), val(blimbs)
    if b == 0: return b"DivideByZero\n"
    r = a % b; limbs = []
    while r:
        limbs.append(r & MAX_W); r >>= 64
    limbs.reverse()  # bigNatToWordList is most-significant first; zero is []
    return ("[" + ",".join(map(str, limbs)) + "]\n").encode()

def row(alimbs, blimbs):
    return ((",".join(map(str, alimbs)), ",".join(map(str, blimbs))), ora(alimbs, blimbs))

class BigNatRemLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal); cls._built = None; cls._entries = None

    def _compile(self):  # cached on the class: fresh instance per test
        if type(self)._built: return type(self)._built
        land = self.workdir("bignat_rem"); (land / "Main.hs").write_text(SRC, encoding="utf-8")
        self.compile(self.ghc, ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"], "app.jar", land)
        native = land / "native_app"
        c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                           cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(c.returncode, 0, c.stderr[-2000:])
        type(self)._built = (land / "app.jar", land, native); return type(self)._built

    def _java_args(self):
        return ["-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
                f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData"]

    def _run_vm(self, java, jar, *a):
        return self.run_program([str(java), *self._java_args(), "-jar", str(jar), *a])

    def _check(self, built, rows):
        jar, _land, native = built
        for argv, wantb in rows:
            want = (0, wantb, b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self.run_program([str(native), *argv])
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")

    def _boot_data(self, jar):  # carrier: installed boot.jar; app.jar must embed it
        boot = self.libexec / "boot.jar"
        with zipfile.ZipFile(boot) as z:
            self.assertIn(BOOT_BIGNAT, z.namelist(), f"installed boot.jar lacks {BOOT_BIGNAT}")
            data = z.read(BOOT_BIGNAT)
        with zipfile.ZipFile(jar) as z:
            self.assertIn(BOOT_BIGNAT, z.namelist(),
                          f"executable app.jar lacks embedded boot carrier {BOOT_BIGNAT}")
        return data

    def _assert_entries(self, built):
        if type(self)._entries: return type(self)._entries
        jar, land, _native = built
        data = self._boot_data(jar)
        if REM_NAME not in data:
            self.fail(f"missing BigNatOps.tryRemEntry linkage in boot carrier {BOOT_BIGNAT} "
                      f"from installed boot.jar (count={data.count(REM_NAME)}, want >=1)")
        clsdir = land / "cls"; target = clsdir / BOOT_BIGNAT
        target.parent.mkdir(parents=True, exist_ok=True); target.write_bytes(data)
        clsname = BOOT_BIGNAT[:-6].replace("/", ".")
        r = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), clsname])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        self.assertIn(REM_LINK.encode(), r.stdout,
                      f"boot carrier {BOOT_BIGNAT}: no {REM_LINK} invocation")
        type(self)._entries = data; return data

    def _patched(self, built, data, subs, tag):  # patch a copy of app.jar only
        jar, land, _native = built
        for old, _new in subs:
            self.assertGreaterEqual(data.count(old), 1, f"{old!r} cannot spoof endpoint")
            self.assertEqual(len(old), len(_new), f"{old!r}: spoof must keep constant-pool size")
        for old, new in subs:
            data = data.replace(old, new)
        bad = land / f"spoofed-{tag}.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for it in zin.infolist():
                zout.writestr(it, data if it.filename == BOOT_BIGNAT else zin.read(it.filename))
        return bad

    def _assert_refusal(self, built, data, subs, spoofed, tag):
        patched = self._patched(built, data, subs, tag)
        argv = ("100", "7")
        for java in self.vms:
            r = self._run_vm(java, patched, *argv); err = r.stderr[-2000:]
            self.assertGreater(r.returncode, 0, f"{java}: died by signal: {err!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed run printed output")
            self.assertTrue(any(s in r.stderr for s in spoofed), f"{java}: refusal lacks spoofed name: {err!r}")
            self.assertTrue(any(m in r.stderr for m in LINKAGE_ERRORS), f"{java}: refusal is not a linkage error: {err!r}")
            for marker in NOT_LINKAGE:
                self.assertNotIn(marker, r.stderr, f"{java}: shows {marker!r}, not clean linkage: {err!r}")

    def test_regression_entry_present_in_carrier(self):
        self._assert_entries(self._compile())

    def test_positive_rem_boundaries(self):
        built = self._compile()
        # zero/exact/<, one-limb (divisor one), high-bit divisor, two-limb
        # high-bit dividends, multi-limb divisor + wide dividends (fallback)
        cases = [([0], [5]), ([0], [MAX_W]), ([10], [5]), ([MAX_W], [MAX_W]),
            ([3], [7]), ([7], [3]), ([100], [7]), ([100], [1]), ([1], [1]),
            ([MAX_W], [2]), ([MAX_W], [2**63]), ([MAX_W], [2**63 + 5]),
            ([2**63], [MAX_W]), ([2**63, 0], [MAX_W]), ([MAX_W, MAX_W], [2**63 + 5]),
            ([MAX_W, 0], [10]), ([1, 0], [MAX_W]), ([MAX_W, MAX_W, MAX_W], [1, 0]),
            ([MAX_W, 0, 0], [MAX_W, 1]), ([5, 6, 7, 8], [9, 10]),
            ([2**64 - 1, 2**63, 12345], [2**63, 7])]
        self._check(built, [row(a, b) for a, b in cases])
        self._assert_entries(built)

    def test_positive_divide_by_zero_exception(self):
        built = self._compile()
        self._check(built, [row([100], [0]), row([0], [0]), row([MAX_W, MAX_W], [0])])

    def test_negative_spoofed_rem_entry_load_bearing(self):
        built = self._compile(); data = self._assert_entries(built)
        self._assert_refusal(built, data, [(REM_NAME, REM_SPOOF)], (REM_SPOOF,), "rem")

    def test_negative_lookalike_add_entry_is_not_rem(self):
        # Same length, same descriptor, real method: must sum, proving the
        # rem call site is bound to tryRemEntry itself, not any (Fiber,..)Z.
        built = self._compile(); data = self._assert_entries(built)
        patched = self._patched(built, data, [(REM_NAME, ADD_NAME)], "lookalike")
        for java in self.vms:
            r = self._run_vm(java, patched, "100", "7")
            self.assertEqual((r.returncode, r.stderr), (0, b""), f"{java}: {r.stderr[-1000:]!r}")
            self.assertEqual(r.stdout, b"[107]\n", f"{java}: lookalike must add, not remainder")

if __name__ == "__main__": unittest.main()
