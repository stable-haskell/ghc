# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w307-05): RTS bound-task/capability ownership.
Regression: Capability.casBind/casUnbind silently accepted a null carrier;
BoundThread accepted a null trace and spawned a carrier for a null action,
and a carrier dying on a refusing trace list before started.countDown left
the waiter on a 5s start-timeout masking the real failure with the scope
orphaned; BoundTaskHelper.Session.acquire adopted its generation through a
non-atomic phase/epoch/isLive read race that could leak a HELD, revoked, or
re-offered generation. Positive (+): self bind/unbind, second-live-carrier
fault, foreign unbind no-op, bound run round-trip, session
acquire/bind/RELEASED-ACK, carrier-signal wakeup, bound/helper eligibility
verdicts and search outcomes. Negative (-): null carrier/trace/action and
null eligibility arguments refuse fail-closed with no mutation; revoked and
HELD-by-other generations cannot be adopted, bound, or ACKed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "BoundCapW307Check.java"
REG = ("reg-cap-casbind-null", "reg-cap-casunbind-null", "reg-boundthread-null-trace",
       "reg-boundthread-null-action", "reg-boundthread-immutable-trace-prompt")
POS = ("pos-cap-bind-self", "pos-cap-unbind-self", "pos-inbox-partial-raises",
       "pos-boundthread-run", "pos-session-acquire", "pos-session-bind",
       "pos-session-release-ack", "pos-await-already-signaled", "pos-await-signal-wakeup",
       "pos-await-interrupt-consumed", "pos-elig-bound-task", "pos-elig-helper-search")
NEG = ("neg-cap-second-live-carrier", "neg-cap-unbind-foreign-noop", "neg-inbox-addall-null-refused",
       "neg-session-no-offer", "neg-session-release-twice", "neg-session-held-by-other",
       "neg-session-revoked", "neg-elig-bound-off-task", "neg-elig-helper-bound-fiber",
       "neg-elig-helper-search-on-bound-carrier", "neg-elig-empty", "neg-elig-null-guards")


def _run(cp):
    java = shutil.which("java")
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    env.pop("JAVA_TOOL_OPTIONS", None)
    return subprocess.run([java, "-Xmx512m", "-cp", cp, "ghcjvm.rts.BoundCapW307Check"],
                          cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)


class W307RtsBoundCapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "Capability.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.probe_dir = cached_javac([CHECK], classpath=[RTS],
                                     cache_root=Path(cls._tmp.name) / "cache")
        cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_regression(self):
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
        self.assertIn("w307-bound-cap PASS", self.out.stdout)
        for leg in REG:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_positive(self):
        for leg in POS:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_negative(self):
        for leg in NEG:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_regression_sources(self):
        cas = (SRC / "Capability.java").read_text(encoding="utf-8")
        self.assertIn("rejectNullCarrier", cas)
        bt = (SRC / "BoundThread.java").read_text(encoding="utf-8")
        for sig in ("rejectNullTrace", "rejectNullAction"):
            self.assertIn(sig, bt)
        task = (SRC / "BoundTask.java").read_text(encoding="utf-8")
        for sig in ("adoptOfferedGeneration", "while (carrierSignalGeneration == generation)"):
            self.assertIn(sig, task)
        helper = (SRC / "BoundTaskHelper.java").read_text(encoding="utf-8")
        self.assertIn("task.adoptOfferedGeneration()", helper)


if __name__ == "__main__":
    unittest.main()
