#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""BigNat entry live triad.

Boot ``BigNat`` must invoke ``BigNatOps.tryMulWordEntry`` /
``tryAddEntry``. Fixture: ``acc = bigNatAdd (bigNatMulWord# acc m) c``
(``step`` OPAQUE, so -O1 keeps the calls), printed as
``bigNatToWordList``: most-significant limb first, Haskell list
show (commas, no spaces). Checked against a Python ``int`` oracle
and native GHC on both JVMs. Negatives spoof the entry name in a
copy of ``app.jar`` only. Pre-fix regression: carrier lacks entries.
"""
import os, subprocess, unittest, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

MUL_NAME = b"tryMulWordEntry"; ADD_NAME = b"tryAddEntry"
MUL_SPOOF = MUL_NAME[:-1] + b"X"; ADD_SPOOF = ADD_NAME[:-1] + b"X"
MUL_LINK = "BigNatOps.tryMulWordEntry:(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)Z"
ADD_LINK = "BigNatOps.tryAddEntry:(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
LINKAGE_ERRORS = (b"NoSuchMethodError", b"IncompatibleClassChangeError", b"AbstractMethodError")
NOT_LINKAGE = (b"VerifyError", b"ClassFormatError", b"hs_sigsegv", b"Internal Error", b"fatal error")
MAX_W = 2**64 - 1; BOOT_BIGNAT = "hs/ghc-internal/GHC/Internal/Bignum/BigNat.class"

SRC = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Internal.Bignum.BigNat (BigNat#, bigNatAdd, bigNatFromWord, bigNatMulWord#, bigNatToWordList)
import GHC.Internal.Types (Word (..))
import System.Environment (getArgs)
{-# OPAQUE step #-}
step :: BigNat# -> Word -> Word -> BigNat#
step acc (W# w) c = bigNatAdd (bigNatMulWord# acc w) (bigNatFromWord c)
{-# NOINLINE go #-}
go :: Int -> BigNat# -> Word -> Word -> BigNat#
go 0 acc _ _ = acc
go n acc m c = go (n - 1) (step acc m c) m c
main :: IO ()
main = do
  (s : m : c : ns : _) <- getArgs
  print (bigNatToWordList (go (read ns) (bigNatFromWord (read s)) (read m) (read c)))
"""

def ora(seed, mul, add, n):
    acc = seed
    for _ in range(n):
        acc = acc * mul + add
    limbs = []
    while acc:
        limbs.append(acc & MAX_W); acc >>= 64
    limbs.reverse()  # bigNatToWordList is most-significant first
    return ("[" + ",".join(map(str, limbs)) + "]\n").encode()

class BigNatEntryLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal); cls._built = None; cls._entries = None

    def _compile(self):  # cached on the class: fresh instance per test
        if type(self)._built: return type(self)._built
        land = self.workdir("bignat_entry"); (land / "Main.hs").write_text(SRC, encoding="utf-8")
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
        if MUL_NAME not in data or ADD_NAME not in data:
            self.fail(f"missing BigNatOps entry linkage in boot carrier {BOOT_BIGNAT} "
                      f"from installed boot.jar (mul={data.count(MUL_NAME)} "
                      f"add={data.count(ADD_NAME)}, want >=1 each)")
        clsdir = land / "cls"; target = clsdir / BOOT_BIGNAT
        target.parent.mkdir(parents=True, exist_ok=True); target.write_bytes(data)
        clsname = BOOT_BIGNAT[:-6].replace("/", ".")
        r = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), clsname])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        # Search raw bytes in place: javap stdout can be large, and
        # strict/locale decoding is unnecessary (and can fail).
        self.assertIn(MUL_LINK.encode(), r.stdout,
                      f"boot carrier {BOOT_BIGNAT}: no {MUL_LINK} invocation")
        self.assertIn(ADD_LINK.encode(), r.stdout,
                      f"boot carrier {BOOT_BIGNAT}: no {ADD_LINK} invocation")
        type(self)._entries = data; return data

    def _patched(self, built, data, subs, tag):  # patch a copy of app.jar only
        jar, land, _native = built
        for old, _new in subs:
            self.assertGreaterEqual(data.count(old), 1, f"{old!r} cannot spoof endpoint")
        for old, new in subs:
            data = data.replace(old, new)
        bad = land / f"spoofed-{tag}.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for it in zin.infolist():
                zout.writestr(it, data if it.filename == BOOT_BIGNAT else zin.read(it.filename))
        return bad

    def _assert_refusal(self, built, data, subs, spoofed, tag):
        patched = self._patched(built, data, subs, tag)
        argv = ("1", str(MAX_W), "1", "30")
        for java in self.vms:
            r = self._run_vm(java, patched, *argv); err = r.stderr[-2000:]
            self.assertGreater(r.returncode, 0, f"{java}: died by signal: {err!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed run printed output")
            self.assertTrue(any(s in r.stderr for s in spoofed), f"{java}: refusal lacks spoofed name: {err!r}")
            self.assertTrue(any(m in r.stderr for m in LINKAGE_ERRORS), f"{java}: refusal is not a linkage error: {err!r}")
            for marker in NOT_LINKAGE:
                self.assertNotIn(marker, r.stderr, f"{java}: shows {marker!r}, not clean linkage: {err!r}")

    def test_regression_entries_present_in_carrier(self):
        self._assert_entries(self._compile())

    def test_positive_mulword_add_boundaries(self):
        built = self._compile()
        cases = [(0, 0, 0, 3), (0, MAX_W, 1, 2), (1, 0, 5, 2), (1, 1, MAX_W, 3),
                 (MAX_W, MAX_W, MAX_W, 20), (2**64 - 1, 2, 1, 30),
                 (123456789, MAX_W, 987654321, 50), (1, 3, 0, 100),
                 (7, 10, 9, 0), (2**63, 2**63, 2**63, 12)]
        rows = [((str(s), str(m), str(c), str(n)), ora(s, m, c, n)) for s, m, c, n in cases]
        self._check(built, rows)
        self._assert_entries(built)

    def test_negative_spoofed_mulword_entry_load_bearing(self):
        built = self._compile(); data = self._assert_entries(built)
        self._assert_refusal(built, data, [(MUL_NAME, MUL_SPOOF)], (MUL_SPOOF,), "mul")

    def test_negative_spoofed_add_entry_load_bearing(self):
        built = self._compile(); data = self._assert_entries(built)
        self._assert_refusal(built, data, [(ADD_NAME, ADD_SPOOF)], (ADD_SPOOF,), "add")

if __name__ == "__main__": unittest.main()
