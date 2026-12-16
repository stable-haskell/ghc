# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Private per-test BMSTG cache: opt-in only, payload-bound, epoch-checked.

Upstream ``safeHaskell/check/Check04`` (``multi_compile``) compiles
dependencies with one-shot ``-c`` steps, then bare ``--make``; stock
GHC reuses the persisted ``.hi`` files and prints no ``Compiling``
line for them.  The sealed BMSTG cache that lets the production
capture lanes fill such modules is enabled ONLY by the explicit
private testsuite-adapter env (``GHCJVM_TESTSUITE_BMSTG_*``) on the
supported production auto-link / no-link lanes with no custom
output dirs.  The adapter strips ambient values, validates the
target (compiler SHA-256, boot index SHA-256, real RTS classes in
the verified boot layout) into one epoch, and the capture keeps
``.hi``/object/BMSTG in a private per-test namespace derived from
the canonical cwd + checked epoch + semantic flags -- never beside
the user sources.  The seal is full SHA-256 (``PkgCasHash``) over
source, own ``.hi``, the BMSTG payload itself, unit/module, opt,
all semantic flags (package operands and order included; trust
toggles excluded -- GHC rechecks trust against the real ``.hi``)
and the adapter epoch.

Regression: preliminary ``-c`` steps leave the private cache; the
final ``--make`` prints no ``Compiling`` line for reused
dependencies, genuinely compiles ``Main``, links, jar runs.
Positive (+): a body-only dependency edit (same type/interface)
recompiles only the edited module and reuses downstream caches;
a changed dependency ABI with an unchanged consumer recompiles the
downstream module; a missing ``.o`` recaptures just that module
(stock GHC ``OutOfDate(MissingObjectFile)``) with restored,
seal-bound artifacts; epoch change recaptures in a fresh namespace
instead of refusing.
Negative (-): corrupt payload, forged payload hash, or missing
cache refuse fail-closed; deactivation (no/garbage ambient env)
conservatively recompiles everything with no sidecars written.
Object damage is distinct by presence: a corrupt-but-present
``.o`` with its timestamp preserved must refuse fail-closed
(stock GHC's date-only ``checkObjects`` would reuse it, so the
sealed payload-SHA binding is the only guard), while a missing
``.o`` regenerates successfully and is never a refusal.
Real Check04: the exact upstream sources/flags/golden lines.
ImpSafe03 (safeHaskell/check/pkg01, multi_compile_fail): upstream
trust flags reach the main compile unchanged (Wave-299 extras trust
propagation retired; no staged gate appends extras ``-trust`` after
the main compile's own ``-distrust bytestring``); the cache-lane
capture itself rechecks trust against the real ``.hi`` and rejects
with GHC-08674, as stock GHC does. The preliminary trusted build's
``ImpSafe03_A.jar`` is preserved byte-for-byte and no
``ImpSafe03`` executable is produced.
"""
import hashlib
import os
import re
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture  # noqa: E402,F401

LIB = b'module Lib (message) where\nmessage :: String\nmessage = "graph main"\n'
LIB_EDITED = b'module Lib (message) where\nmessage :: String\nmessage = "edited lib"\n'
UTIL = b'module Util where\nimport Lib\nutil :: String\nutil = message\n'
APP = b'module Main where\nimport Util\nmain :: IO ()\nmain = putStrLn util\n'
# Change the exported type without editing its consumer. Util still
# specializes message to String, but needs the new polymorphic binding.
LIB_ABI = b'module Lib (message) where\nmessage :: [a]\nmessage = []\n'
CHECK04 = {
    "Check04.hs": b"{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Unsafe #-}\nmodule Main ( main ) where\n\nimport Check04_1\n\nmain = main'\n",
    "Check04_A.hs": b"{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Trustworthy #-}\nmodule Check04_A (\n        trace\n    ) where\n\nimport qualified Debug.Trace as D\nimport qualified Data.ByteString.Lazy.Char8 as BS\n\ntrace :: String -> a -> a\ntrace s = D.trace $ s ++ show a3\n\na3 :: BS.ByteString\na3 = BS.take 3 $ BS.repeat 'a'\n",
    "Check04_B.hs": b"{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Safe #-}\nmodule Check04_B where\n\nimport Check04_A\n\nmainM :: Int -> Int\nmainM n = trace \"Allowed Leak\" $ n * 2\n",
    "Check04_1.hs": b"{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Unsafe #-}\nmodule Check04_1 ( main' ) where\n\nimport safe Check04_B\n\nmain' = do\n    let n = mainM 1\n    print $ n\n",
}
IMPSAFE03 = {
    "ImpSafe03.hs": b"{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Trustworthy #-}\nmodule Main where\n\nimport safe Prelude\nimport safe ImpSafe03_A\n\nmain = putStrLn \"test\"\n",
    "ImpSafe03_A.hs": b"{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Trustworthy #-}\nmodule ImpSafe03_A where\n\nimport safe Prelude\nimport safe qualified Data.ByteString.Char8 as BS\n\ns = BS.pack \"Hello World\"\n",
}
EPOCH_A = hashlib.sha256(b"bmstg-test-epoch-a").hexdigest()
EPOCH_B = hashlib.sha256(b"bmstg-test-epoch-b").hexdigest()
TRUST_PAIR = ["-trust", "base"]


def rts_sha(classes):
    h = hashlib.sha256()
    for name in ("ghcjvm/rts/Addr.class", "ghcjvm/rts/JarMain.class"):
        h.update(name.encode() + b"\0")
        h.update(hashlib.sha256((classes / name).read_bytes()).digest())
    return h.hexdigest()


class BmstgAdapterEnv(unittest.TestCase):
    def make_rts(self, td):
        classes = Path(td) / "rts-classes"
        rts = classes / "ghcjvm/rts"
        rts.mkdir(parents=True)
        (rts / "JarMain.class").write_bytes(b"launcher")
        (rts / "Addr.class").write_bytes(b"addr")
        return classes

    def test_separate_rts_drift_invalidates_unchanged_boot(self):
        with tempfile.TemporaryDirectory() as td:
            classes = self.make_rts(td)
            def read_epoch():
                return adapter.bmstg_cache_env(
                    "a" * 64, "b" * 64, classes, ["--make", "-c", "Lib.hs"],
                    root=Path(td) / "root")
            original = read_epoch()
            self.assertIn("GHCJVM_TESTSUITE_BMSTG_EPOCH", original)
            (classes / "ghcjvm/rts/Addr.class").write_bytes(b"changed")
            self.assertNotEqual(original, read_epoch())
            (classes / "ghcjvm/rts/JarMain.class").unlink()
            self.assertEqual(read_epoch(), {})

    def test_ambient_values_stripped(self):
        env = {"GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
               "GHCJVM_TESTSUITE_BMSTG_ROOT": "/tmp/ambient",
               "GHCJVM_TESTSUITE_BMSTG_EPOCH": "0" * 64, "PATH": "/bin"}
        target = type("T", (), {"prefix": Path("/p"),
                                "java_home": Path("/j")})()
        clean = adapter.compiler_environment(env, target)
        for key in ("GHCJVM_TESTSUITE_BMSTG_ENABLE",
                    "GHCJVM_TESTSUITE_BMSTG_ROOT",
                    "GHCJVM_TESTSUITE_BMSTG_EPOCH"):
            self.assertNotIn(key, clean)

    def test_epoch_binds_compiler_index_and_rts_classes(self):
        with tempfile.TemporaryDirectory() as td:
            classes = self.make_rts(td)
            got = adapter.bmstg_cache_env(
                "a" * 64, "b" * 64, classes,
                ["--make", "--testsuite-auto-link", "--entry", "main"],
                root=Path(td) / "root")
            want = hashlib.sha256(
                ("a" * 64 + "\n" + "b" * 64 + "\n" + rts_sha(classes) + "\n")
                .encode()).hexdigest()
            self.assertEqual(got, {
                "GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
                "GHCJVM_TESTSUITE_BMSTG_ROOT": str(Path(td) / "root"),
                "GHCJVM_TESTSUITE_BMSTG_EPOCH": want})

    def test_gate_supported_lanes_no_custom_dirs(self):
        with tempfile.TemporaryDirectory() as td:
            classes = self.make_rts(td)
            root = Path(td) / "root"
            nolink = adapter.bmstg_cache_env(
                "a" * 64, "b" * 64, classes, ["--make", "-c", "A.hs"], root=root)
            self.assertEqual(nolink["GHCJVM_TESTSUITE_BMSTG_ENABLE"], "1")
            for argv in (["--make", "--testsuite-auto-link", "-odir", "out"],
                         ["--make", "-c", "-hidir", "out", "A.hs"],
                         ["--make", "-o", "out", "A.hs"],
                         ["--make", "A.hs"],
                         # Driver-accepted spellings the gate must also
                         # refuse: double-dash dirs (pair and =) and the
                         # attached -oFILE form.
                         ["--make", "-c", "--hidir", "out", "A.hs"],
                         ["--make", "--testsuite-auto-link", "--hidir=out"],
                         ["--make", "-c", "--odir", "out", "A.hs"],
                         ["--make", "-c", "--odir=out", "A.hs"],
                         ["--make", "-c", "-oout.o", "A.hs"]):
                self.assertEqual(adapter.bmstg_cache_env(
                    "a" * 64, "b" * 64, classes, argv, root=root), {}, argv)


class Check04Bmstg(InstalledCompilerFixture):
    def bmstg_env(self, tag="bmstg-root", epoch=EPOCH_A):
        root = self.cwd / tag
        return root, {"GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
                      "GHCJVM_TESTSUITE_BMSTG_ROOT": str(root),
                      "GHCJVM_TESTSUITE_BMSTG_EPOCH": epoch}

    def compile_argv(self, *roots, clean, extra=(), boot=None):
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(boot or self.libexec / "boot.jar")]
        argv += ["-c"] if clean else ["--testsuite-auto-link", "--entry", "main"]
        return argv + list(extra) + [str(a) for a in roots]

    def launch(self, work, argv, env_extra=None):
        if self.hits.exists():
            self.hits.unlink()
        env = dict(self.child)
        env.update(env_extra or {})
        p = subprocess.run(argv, cwd=work, env=env, timeout=900,
                           capture_output=True)
        self.assertFalse(self.hits.exists())
        return p

    def trio(self, tag):
        work = self.workdir(tag)
        (work / "Lib.hs").write_bytes(LIB)
        (work / "Util.hs").write_bytes(UTIL)
        (work / "App.hs").write_bytes(APP)
        return work

    def preliminary(self, work, root, env_extra, extra=()):
        r = self.launch(work, self.compile_argv(root, "-v1", clean=True,
                                                 extra=extra), env_extra)
        self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        return r

    def final(self, work, env_extra, extra=()):
        return self.launch(work, self.compile_argv("App.hs", clean=False,
                                                   extra=extra), env_extra)

    def final_fresh(self, work, env_extra, extra=()):
        # Repeated builds must not mistake a prior App jar for this
        # build's output: remove only the previous local App output.
        app = work / "App"
        if app.exists():
            app.unlink()
        return self.final(work, env_extra, extra=extra)

    def cache_file(self, root, suffix):
        hits = sorted(root.rglob(suffix)) if root.exists() else []
        self.assertTrue(hits, f"no {suffix} under private root {root}")
        return hits[0]

    def no_sidecars(self, work):
        for pat in ("*.hi", "*.hi.bmstg", "*.o"):
            self.assertEqual(list(work.glob(pat)), [], pat)

    def depleted(self, work, env_extra, root):
        first = self.preliminary(work, "Lib.hs", env_extra)
        self.assertIn(b"[1 of 1] Compiling Lib", first.stdout + first.stderr)
        second = self.preliminary(work, "Util.hs", env_extra)
        out = second.stdout + second.stderr
        self.assertIn(b"Compiling Util", out)
        self.assertNotIn(b"Compiling Lib", out)
        self.cache_file(root, "Lib.hi.bmstg")
        self.cache_file(root, "Util.hi.bmstg")
        self.cache_file(root, "Util.o")
        self.no_sidecars(work)
        return work

    def check_jar(self, result, artifact, expected=b"graph main\n"):
        self.assertEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertTrue(zipfile.is_zipfile(artifact))
        ran = self.run_jar(artifact)
        self.assertEqual(ran.returncode, 0, ran.stderr[-1200:])
        self.assertEqual(ran.stdout, expected)

    def test_regression_reused_dependencies_not_recompiled(self):
        root, env = self.bmstg_env("root-reuse")
        work = self.depleted(self.trio("check04-reuse"), env, root)
        r = self.final(work, env)
        out = r.stdout + r.stderr
        self.assertNotIn(b"Compiling Lib", out)
        self.assertNotIn(b"Compiling Util", out)
        self.assertIn(b"[3 of 4] Compiling Main", out)
        self.assertIn(b"[4 of 4] Linking App", out)
        self.check_jar(r, work / "App")
        self.no_sidecars(work)

    def test_positive_body_only_lib_edit_recompiles_lib_only(self):
        # Body-only Lib edit (same exported type and interface):
        # Lib recompiles, the unchanged Util cache is reused, Main
        # recompiles and App relinks with the edited stdout. This is
        # the verified candidate outcome and stock GHC's behaviour:
        # downstream recompilation follows interface changes, not
        # body-only changes.
        root, env = self.bmstg_env("root-edit")
        work = self.depleted(self.trio("check04-edit"), env, root)
        (work / "Lib.hs").write_bytes(LIB_EDITED)
        r = self.final(work, env)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"Compiling Lib", out)
        self.assertNotIn(b"Compiling Util", out)
        self.assertIn(b"Compiling Main", out)
        self.assertIn(b"Linking App", out)
        self.check_jar(r, work / "App", b"edited lib\n")

    def test_positive_lib_abi_edit_recompiles_util(self):
        # Only Lib changes. Editing Util would independently trigger
        # recompilation and hide a missing interface dependency.
        root, env = self.bmstg_env("root-abi")
        work = self.depleted(self.trio("check04-abi"), env, root)
        (work / "Lib.hs").write_bytes(LIB_ABI)
        r = self.final(work, env)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"Compiling Lib", out)
        self.assertIn(b"Compiling Util", out)
        self.assertIn(b"Compiling Main", out)
        self.assertIn(b"Linking App", out)
        self.check_jar(r, work / "App", b"\n")

    def test_positive_epoch_change_recaptures_fresh(self):
        root, env = self.bmstg_env("root-epoch")
        work = self.depleted(self.trio("check04-epoch"), env, root)
        _, env_b = self.bmstg_env("root-epoch", epoch=EPOCH_B)
        r = self.final(work, env_b)
        self.assertIn(b"Compiling Lib", r.stdout + r.stderr)
        self.check_jar(r, work / "App")

    def test_negative_corrupt_payload_refuses_closed(self):
        root, env = self.bmstg_env("root-corrupt")
        work = self.depleted(self.trio("check04-corrupt"), env, root)
        cache = self.cache_file(root, "Util.hi.bmstg")
        data = bytearray(cache.read_bytes())
        data[-1] ^= 0xFF
        cache.write_bytes(bytes(data))
        r = self.final(work, env)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"bmstg-cache", r.stdout + r.stderr)
        self.assertFalse((work / "App").exists())

    def test_negative_forged_payload_hash_refuses_closed(self):
        root, env = self.bmstg_env("root-forge")
        work = self.depleted(self.trio("check04-forge"), env, root)
        cache = self.cache_file(root, "Util.hi.bmstg")
        forged, n = re.subn(rb"payload=[0-9a-f]{64}", b"payload=" + b"0" * 64,
                            cache.read_bytes())
        self.assertEqual(n, 1)
        cache.write_bytes(forged)
        r = self.final(work, env)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"bmstg-cache", r.stdout + r.stderr)
        self.assertFalse((work / "App").exists())

    def test_negative_missing_cache_refuses_closed(self):
        root, env = self.bmstg_env("root-missing")
        work = self.depleted(self.trio("check04-missing"), env, root)
        self.cache_file(root, "Util.hi.bmstg").unlink()
        r = self.final(work, env)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"bmstg-cache", r.stdout + r.stderr)
        self.assertFalse((work / "App").exists())

    def sealed_payload_sha(self, root):
        cache = self.cache_file(root, "Util.hi.bmstg")
        m = re.search(rb"(?m)^payload=([0-9a-f]{64})$", cache.read_bytes())
        self.assertIsNotNone(m, "no payload= seal in Util BMSTG cache")
        return m.group(1).decode()

    def test_negative_corrupt_object_refuses_closed(self):
        # Corrupt-present, not missing: flip a byte but restore the
        # exact timestamps, so stock GHC's date-only checkObjects
        # (obj_date >= iface_date) would reuse the object. Only the
        # sealed payload-SHA == object-SHA binding can refuse it.
        root, env = self.bmstg_env("root-corruptobj")
        work = self.depleted(self.trio("check04-corruptobj"), env, root)
        obj = self.cache_file(root, "Util.o")
        before = obj.stat()
        original = obj.read_bytes()
        self.assertTrue(original)
        self.assertEqual(hashlib.sha256(original).hexdigest(),
                         self.sealed_payload_sha(root))
        damaged = bytearray(original)
        damaged[-1] ^= 0xFF
        obj.write_bytes(bytes(damaged))
        os.utime(obj, ns=(before.st_atime_ns, before.st_mtime_ns))
        after = obj.stat()
        self.assertEqual(after.st_mtime_ns, before.st_mtime_ns)
        self.assertEqual(after.st_size, before.st_size)
        self.assertNotEqual(obj.read_bytes(), original)
        r = self.final(work, env)
        out = r.stdout + r.stderr
        self.assertNotEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"bmstg-cache", out)
        self.assertNotIn(b"Compiling Util", out)
        self.assertFalse((work / "App").exists())

    def test_positive_missing_object_recaptures(self):
        # Missing-object recapture (verified candidate outcome and
        # stock GHC): a missing .o is OutOfDate(MissingObjectFile),
        # so just that module recompiles successfully -- it is not
        # a refusal. (The distinct refusal case is a corrupt but
        # present .o with its timestamp preserved, above.) Proof:
        # real "Compiling Util" progress, no Lib recompile, a jar
        # that runs, and a regenerated Util.o whose SHA-256 again
        # matches the sealed payload hash.
        root, env = self.bmstg_env("root-recapture")
        work = self.depleted(self.trio("check04-recapture"), env, root)
        obj = self.cache_file(root, "Util.o")
        original_sha = hashlib.sha256(obj.read_bytes()).hexdigest()
        self.assertEqual(original_sha, self.sealed_payload_sha(root))
        obj.unlink()
        self.assertFalse(obj.exists())
        r = self.final(work, env)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"Compiling Util", out)
        self.assertNotIn(b"Compiling Lib", out)
        self.assertIn(b"Compiling Main", out)
        self.assertIn(b"Linking App", out)
        self.check_jar(r, work / "App")
        restored = self.cache_file(root, "Util.o")
        self.assertTrue(restored.read_bytes())
        self.assertEqual(hashlib.sha256(restored.read_bytes()).hexdigest(),
                         self.sealed_payload_sha(root))
        # The regenerated cache must be live, not stale: a body-only
        # Lib edit then recompiles only Lib, reuses the regenerated
        # Util cache, and yields the edited output. Remove only the
        # previous local App output first so a stale jar from the
        # recapture build cannot be mistaken for this build's.
        (work / "Lib.hs").write_bytes(LIB_EDITED)
        r = self.final_fresh(work, env)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"Compiling Lib", out)
        self.assertNotIn(b"Compiling Util", out)
        # App was compiled once already. Removing its executable
        # should trigger only a relink when its imports are unchanged.
        self.assertNotIn(b"Compiling Main", out)
        self.assertIn(b"Linking App", out)
        self.check_jar(r, work / "App", b"edited lib\n")

    def test_deactivation_without_env_recompiles_conservatively(self):
        root, _ = self.bmstg_env("root-off")
        work = self.trio("check04-off")
        self.preliminary(work, "Lib.hs", None)
        self.preliminary(work, "Util.hs", None)
        r = self.final(work, None)
        self.assertIn(b"Compiling Lib", r.stdout + r.stderr)
        self.check_jar(r, work / "App")
        self.no_sidecars(work)
        self.assertFalse(list(root.rglob("*.bmstg")) if root.exists() else [])

    def test_deactivation_garbage_ambient_env_neutralized(self):
        _, env = self.bmstg_env("root-garbage")
        env.update({"GHCJVM_TESTSUITE_BMSTG_ROOT": "relative/root",
                    "GHCJVM_TESTSUITE_BMSTG_EPOCH": "bogus"})
        work = self.trio("check04-garbage")
        self.preliminary(work, "Lib.hs", env)
        self.preliminary(work, "Util.hs", env)
        r = self.final(work, env)
        self.assertIn(b"Compiling Lib", r.stdout + r.stderr)
        self.check_jar(r, work / "App")
        self.no_sidecars(work)

    def pixel_boot(self):
        # Both upstream fixtures use bytestring. The minimal installation
        # lacks BS.pack. Use the real companion built by scripts/pixel.sh
        # and require a successful preliminary compile before testing reuse.
        from production_boot_closure import combine_boot_closure
        closure = ROOT / ".build/testsuite-closure/closure-archive.jar"
        self.assertTrue(closure.is_file(), "build the matching Pixel closure first")
        output = self.cwd / (self._testMethodName + ".jar")
        return combine_boot_closure(self.libexec / "boot.jar", closure, output)

    def test_real_check04_upstream_golden(self):
        boot = self.pixel_boot()
        root, env = self.bmstg_env("root-check04")
        work = self.workdir("check04-real")
        for name, data in CHECK04.items():
            (work / name).write_bytes(data)
        for src, flags in (("Check04_A.hs", []),
                           ("Check04_B.hs", TRUST_PAIR),
                           ("Check04_1.hs", TRUST_PAIR)):
            r = self.launch(work, self.compile_argv(src, "-v1", clean=True, boot=boot,
                                                    extra=flags), env)
            self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        r = self.launch(work, self.compile_argv("Check04.hs", clean=False, boot=boot,
                                                extra=["-fpackage-trust"]), env)
        out = r.stdout + r.stderr
        self.assertEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"[4 of 5] Compiling Main", out)
        self.assertIn(b"[5 of 5] Linking Check04", out)
        for name in (b"Check04_A", b"Check04_B", b"Check04_1"):
            self.assertNotIn(b"Compiling " + name, out)
        ran = self.run_jar(work / "Check04")
        self.assertEqual(ran.returncode, 0, ran.stderr[-1200:])
        self.assertEqual(ran.stdout, b"2\n")
        self.no_sidecars(work)
    def test_real_impsafe03_trust_change_rejected(self):
        root = self.cwd / "root-impsafe03"
        env = {"GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
               "GHCJVM_TESTSUITE_BMSTG_ROOT": str(root),
               "GHCJVM_TESTSUITE_BMSTG_EPOCH": EPOCH_A}
        work = self.workdir("impsafe03-real")
        for name, data in IMPSAFE03.items():
            (work / name).write_bytes(data)
        base = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.pixel_boot())]
        pre = self.launch(work, base + ["-c", "-trust", "base", "-trust",
                                        "bytestring", "-fpackage-trust",
                                        "ImpSafe03_A.hs"], env)
        self.assertEqual(pre.returncode, 0, pre.stderr[-1200:])
        self.cache_file(root, "ImpSafe03_A.hi")
        # The preliminary trusted -c build legitimately leaves
        # ImpSafe03_A.jar in the work dir (verified). Capture the
        # exact preliminary jar set and bytes so the trust rejection
        # below must prove them unchanged, instead of asserting a
        # jar-free work dir.
        self.assertTrue((work / "ImpSafe03_A.jar").is_file())
        before_jars = {p.name: hashlib.sha256(p.read_bytes()).hexdigest()
                       for p in sorted(work.glob("*.jar"))}
        self.assertIn("ImpSafe03_A.jar", before_jars)
        argv = base + ["--testsuite-auto-link", "--entry", "main",
                       "-trust", "base", "-distrust", "bytestring",
                       "-fpackage-trust", "ImpSafe03.hs"]
        r = self.launch(work, argv, env)
        out = r.stdout + r.stderr
        self.assertNotEqual(r.returncode, 0, out[-1200:])
        self.assertIn(b"[GHC-08674]", out)
        self.assertIn(b"bytestring", out)
        self.assertIn(b"Compiling Main", out)
        self.assertNotIn(b"Compiling ImpSafe03_A", out)
        self.assertFalse((work / "ImpSafe03").exists())
        # No executable was produced, and the preliminary jar set --
        # including ImpSafe03_A.jar -- is unchanged in both names
        # and bytes after the trust rejection.
        after_jars = {p.name: hashlib.sha256(p.read_bytes()).hexdigest()
                      for p in sorted(work.glob("*.jar"))}
        self.assertEqual(before_jars, after_jars)


if __name__ == "__main__":
    unittest.main()
