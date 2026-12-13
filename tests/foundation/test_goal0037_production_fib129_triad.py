#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""
Goal 0037 (fib129) triad: safe adjustor calls ride a child RTS fiber and settle under the
publication lock.  Regression: six-deep nested dynamic calls (beyond the four safe-io workers)
complete on the caller scheduler with constant Java depth (worker path wedged at depth four); a
single callback driven through stepCapability and through the production batch path settles with
the value in w[0] (the pre-fix capture read the wiped r[0] bank and stranded every completion
outside step()); a raised ExitFailure publishes the ordered terminal request instead of a
synchronous exit, including a lazy payload whose forcing calls dynamic, a lazy ExitFailure field
forced as scheduled work (pre-fix silently 1), and a second throw during terminal forcing
re-handled by the retained terminal handler (pre-fix uncaught, caller stranded). Positive (+):
freed-while-pending and batch completions land in w[0] on the settle root, released exactly
once; callbacks run fresh-unmasked and truly bound via a distinct BoundTask on the current
carrier (proven by isCurrentThreadBound, not the osBound bit alone), detached at publication.
Negative (-): freed-before-submit, unsupported signature, non-Long arguments, and a 32-argument
call exceeding the 64-slot stack limit refuse without parking or leaking the accepted root;
rollback and shutdown with a pending call detach the bound child with no wake, exit, or leaked
root. Nested timer wakes for a grandchild callback reach the outermost carrier loop (pre-fix
signalled only the first bound ancestor, stranding the outer task); a single-level wake still
lands, and a timer cancelled before firing never runs the leaf. The delay leaf parks on the
timer service from its bound carrier behind a RETURN_POINT resume frame (pre-fix the timer lane
refused every non-capability carrier as foreign and stranded the leaf undelivered), while a
stranger thread still cannot park another carrier's fiber. A throwTo queued while a callback is
still dispatching (the owner defers bound dispatching targets) is delivered at that callback's
BLOCK without another wake (pre-fix stranded off-queue), while one arriving before a timer wake
still delivers at the wake and a revoked request never delivers. The timer cases are
barrier-controlled like the at-block regression (leaf held in dispatch on latches, released into
its timer park before the owner pumps), so the initial capability-owner binding never races the
carrier's first dispatch (pre-fix: calls=0). An ExitFailure field already updated behind an
indirection publishes its real code silently (pre-fix reread the raw thunk and published 1), a
field blackholed by a concurrent evaluator waits for its owner then publishes 9, and an
unreadable nested field fails closed to 1. A lazy field thunk that already raised ENTERs and
re-delivers its cached RaiseClosure (silent 9, pre-fix silent 1), through SomeException too; a
blackholed SomeException payload waits for its evaluator (pre-fix reported 1). Real
AdjFiber129Check + AdjSettle129Check + the AdjWake129 checks (wake / pending / exit mains over
AdjWake129Codes + AdjWake129Support), empty cwd. A target dying between the throwTo
probe/enqueue decision and the sender park (deterministic park-pause schedule,
OwnerDeath182Check) completes the sender "dead" unparked on both arms (pre-fix parked BLOCKED
after the final RELEASED ack), while a sender parked before the drain still wakes and a live
target still parks and carrier-delivers.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
CHECKS = [ROOT / "jvm/rts/test/ghcjvm/rts/AdjFiber129Check.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjSettle129Check.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129Check.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129PendingCheck.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129ExitCheck.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjTerminal129Check.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129Codes.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129Support.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/OwnerDeath182Check.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/Owner178Support.java"]
SRC = ROOT / "jvm/rts/src"

def find_tool(name):
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", name)] if os.environ.get("JAVA_HOME") else [])
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")) + [shutil.which(name) or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")

def run(cmd, cwd):
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        pol = ("(version 1)(allow default)(deny network*)(deny file-write*)"
               f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
               '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", pol, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=600)

class AdjFiber129Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        for check in CHECKS:
            assert len(check.read_text().splitlines()) <= 150, f"{check.name} must stay <=150 LOC"
        tmp = tempfile.TemporaryDirectory(prefix="adjfiber129-"); cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name); (cls.work / "classes").mkdir(); (cls.work / "empty-cwd").mkdir()
        assert not (cls.work / "empty-cwd" / "jvm").exists()
        p = run([cls.javac, "-d", str(cls.work / "classes"), "-sourcepath", str(SRC), *[str(c) for c in CHECKS]], cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
        cls.procs, cls.out = {}, ""
        for main in ("AdjFiber129Check", "AdjSettle129Check", "AdjWake129Check",
                     "AdjWake129PendingCheck", "AdjWake129ExitCheck", "AdjTerminal129Check",
                     "OwnerDeath182Check"):
            extra = ["-Dghcjvm.fastRuntime=true"] if main == "OwnerDeath182Check" else []
            proc = run([cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData", *extra,
                        "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all",
                        "-cp", str(cls.work / "classes"), f"ghcjvm.rts.{main}"],
                       cls.work / "empty-cwd")
            cls.procs[main], cls.out = proc, cls.out + proc.stdout + proc.stderr
    def test_regression_nested_six_deep_completes(self):
        self.assertEqual(self.procs["AdjFiber129Check"].returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.nested-six-deep-completes", "\n" + self.out)
        self.assertNotIn("FAIL ", self.out)
        self.assertIn("adjfiber129 passed=3 failed=0", self.out)
    def test_regression_stepcapability_batch_and_terminal(self):
        self.assertEqual(self.procs["AdjSettle129Check"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.stepcapability-w0-unmasked", self.out)
        self.assertIn("ok regression.raised-exitfailure-terminal", self.out)
        self.assertIn("ok regression.lazy-exitfailure-field", self.out)
        self.assertIn("ok regression.nested-second-throw", self.out)
        self.assertIn("adjsettle129 passed=8 failed=0", self.out)
    def test_positive_free_pending_batch_and_lazy_nested(self):
        self.assertIn("ok positive.free-while-pending-completes", self.out)
        self.assertIn("ok positive.batch-w0", self.out)
        self.assertIn("ok positive.raised-lazy-nested-dynamic", self.out)
    def test_nested_carrier_wake_triad(self):
        self.assertEqual(self.procs["AdjWake129Check"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.nested-callback-timer-wake", self.out)
        self.assertIn("ok positive.single-callback-timer-wake", self.out)
        self.assertIn("ok negative.nested-timer-cancelled-before-fire", self.out)
        self.assertIn("ok negative.foreign-carrier-timer-refused", self.out)
        self.assertIn("adjwake129 passed=4 failed=0", self.out)
    def test_pending_throwto_at_block_triad(self):
        self.assertEqual(self.procs["AdjWake129PendingCheck"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.pending-throwto-at-block", self.out)
        self.assertIn("ok positive.pending-throwto-delivered-at-wake", self.out)
        self.assertIn("ok negative.revoked-throwto-never-delivered", self.out)
        self.assertIn("adjwakepending129 passed=3 failed=0", self.out)
    def test_exitfailure_field_triad(self):
        self.assertEqual(self.procs["AdjWake129ExitCheck"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.exitfailure-indirection-field", self.out)
        self.assertIn("ok positive.exitfailure-blackhole-field-waits", self.out)
        self.assertIn("ok negative.exitfailure-unreadable-field-fails-closed", self.out)
        self.assertIn("adjwakeexit129 passed=3 failed=0", self.out)
    def test_terminal_cached_raise_someexception_blackhole_triad(self):
        self.assertEqual(self.procs["AdjTerminal129Check"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.cached-raise-exitfailure-field", self.out)
        self.assertIn("ok regression.someexception-blackhole-waits", self.out)
        self.assertIn("ok positive.someexception-unevaluated-exitfailure", self.out)
        self.assertIn("ok positive.cached-raise-through-someexception", self.out)
        self.assertIn("ok negative.cached-raise-nonexit-field-fails-closed", self.out)
        self.assertIn("adjterminal129 passed=5 failed=0", self.out)
    def test_death_released_sender_triad(self):
        self.assertEqual(self.procs["OwnerDeath182Check"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.slow-owner-death-before-park", self.out)
        self.assertIn("ok positive.parked-then-death-drain-wakes-sender", self.out)
        self.assertIn("ok negative.live-target-parks-not-dead", self.out)
        self.assertIn("ok regression.masked-death-released-sender", self.out)
        self.assertIn("ownerdeath182fast passed=4 failed=0", self.out)
    def test_negative_refusals_and_shutdown_detach(self):
        self.assertIn("ok negative.refusals-before-park", self.out)
        self.assertIn("ok negative.arg31-ok-arg32-stack-refused", self.out)
        self.assertIn("ok negative.shutdown-detaches-pending", self.out)

if __name__ == "__main__":
    unittest.main()
