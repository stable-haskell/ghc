# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 live triad for the pinned ``hs_try_putmvar`` lane (T15427).

Regression: the exact ``ccall unsafe static hs_try_putmvar :: CInt ->
StablePtr PrimMVar -> IO ()`` shape was refused in production
lowering (``unsupported foreign call or signature
("ccall","unsafe","hs_try_putmvar",[])``, delta3122 T15427), although
the pinned RTS semantics (rts/RtsAPI.c) are a non-blocking
``tryPutMVar mvar ()`` with ownership of the StablePtr transferred to
the RTS.

Positive (+): the production emitter accepts the exact
``[int32, addr, State#] -> []`` shape onto
``StablePtrOps.hsTryPutMVar(Fiber,int,Object)V``; behaviorally the
specified call is bounded-asynchronous, so every submission (idle,
busy, or same-capability) is owner-deferred invisible until the target
capability's owner drains at a safe point, which fills the shared
Haskell unit exactly once, consumes the carrier exactly once (also for
a full MVar, never overwritten), normalizes capabilities modulo the
enabled count (negative routes to the caller's capability), hands off
to a parked taker only at drain, keeps a queued put bound to its target
across caller migration, signals a parked bound carrier on enqueue,
lets two capabilities progress independently, and resolves concurrent
claim/free/deRef and legacy-vs-claim races to exactly one linearization
under one lock with exactly one winner.

Negative (-): safe/capi/non-function twins, wrong result reps,
missing or word state tokens, lifted or literal carriers,
wrong-width capabilities, wrong arity, the ``_with_value`` sibling,
and null / non-carrier / raw-word / stale / wrapped / non-MVar
carriers and a null fiber all fail closed deterministically before
any claim, leaving the carrier live and MVar state intact; a claimed
carrier refuses deRef/free/second-claim while rooted pending, and the
legacy foreign lane after a lost claim (or on a stale id) is a harmless
silent no-op that neither consumes nor applies.
"""
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
HS = ROOT / "native-hs"
RTS = ROOT / ".build" / "jvm" / "rts"
JAVA_TEST = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StablePtrTryPutMVarCheck.java"
GHC = os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
JAVA = shutil.which("java")

JAVA_LEGS = (
    "pos-same-cap-owner-deferred",
    "pos-claimed-carrier-rooted-pending",
    "neg-double-call-claimed",
    "pos-empty-fill-unit",
    "pos-unit-shared-identity",
    "pos-carrier-consumed",
    "neg-double-call-stale",
    "pos-cap-modulo-deferred",
    "pos-cap-modulo",
    "pos-full-no-overwrite",
    "pos-full-carrier-consumed",
    "pos-taker-parked",
    "pos-taker-deferred-before-drain",
    "pos-waiting-taker-handoff",
    "pos-busy-deferred-invisible",
    "neg-busy-claimed-deref-refused",
    "neg-busy-claimed-free-refused",
    "pos-busy-pending-witness",
    "neg-busy-double-claim",
    "pos-busy-drain-performs",
    "pos-busy-drain-frees-carrier",
    "pos-busy-witness-cleared",
    "pos-busy-taker-parked",
    "pos-busy-taker-deferred",
    "pos-busy-taker-handoff-on-drain",
    "pos-cap-negative-routes-caller-cap",
    "pos-negcap-drain-performs",
    "pos-queued-put-survives-caller-migration",
    "pos-busy-two-queued-drain",
    "pos-carrierbound-deferred",
    "pos-carrierbound-drain-performs",
    "pos-concurrent-single-winner",
    "pos-concurrent-winner-drain-performs",
    "pos-two-cap-both-pending",
    "pos-two-cap-independent-drain",
    "pos-two-cap-owner-progress",
    "pos-owner-wake-signal",
    "pos-owner-wake-drain-performs",
    "pos-free-claim-race-linearizable",
    "pos-deref-claim-race-linearizable",
    "neg-legacy-claimed-noop",
    "pos-legacy-claimed-drain-performs",
    "pos-legacy-stale-noop",
    "pos-legacy-claim-race-linearizable",
    "neg-null-carrier",
    "neg-noncarrier",
    "neg-raw-word-carrier",
    "neg-boxed-id-carrier",
    "neg-stale-carrier",
    "neg-non-mvar-referent",
    "neg-wrapped-referent-untouched",
    "neg-null-fiber-carrier-live",
    "neg-state-intact",
)


class HsTryPutProductionTriad(unittest.TestCase):
    @unittest.skipUnless(GHC, "requires host GHC")
    def test_production_lowering_triad(self):
        with tempfile.TemporaryDirectory(prefix="trypu44-") as td:
            binary = Path(td) / "check"
            includes = [f"-i{HS / part}" for part in ("codegen", "mstg", "driver", "jstg")]
            cmd = [GHC, "--make", "-O0", "-outputdir", td, "-o", binary,
                   *includes, HS / "mstg" / "JvmProductionTryPutCheck.hs"]
            build = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run([binary], cwd=td, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertEqual(run.stdout.splitlines(), ["JvmProductionTryPutCheck: ok"])


class HsTryPutBehaviorTriad(unittest.TestCase):
    def test_rts_behavior(self):
        # Fail, never skip: absent RTS classes are a broken build, not a pass.
        self.assertTrue(JAVA, "java not found on PATH")
        self.assertTrue(
            (RTS / "ghcjvm" / "rts" / "StablePtrOps.class").is_file(),
            "RTS classes absent; run make rts-build-fast first")
        with tempfile.TemporaryDirectory(prefix="trypu44j-") as td:
            work = Path(td)
            classes = cached_javac([JAVA_TEST], classpath=[RTS], cache_root=work / "cache")
            env = {k: v for k, v in os.environ.items()
                   if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            env.pop("JAVA_TOOL_OPTIONS", None)
            out = subprocess.run(
                [JAVA, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
                 "-cp", f"{classes}:{RTS}", "ghcjvm.rts.StablePtrTryPutMVarCheck"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300, env=env)
            self.assertEqual(out.returncode, 0, out.stdout[-2000:] + out.stderr[-1000:])
            for leg in JAVA_LEGS:
                self.assertIn(f"ok {leg}", out.stdout)


if __name__ == "__main__":
    unittest.main()
