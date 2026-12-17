# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w304-06): RTS POSIX dir/identity/userdb cluster.

Regression: PosixSessionOps had no getsid leg at all (compile probe
failed: cannot find symbol getsid), and PosixPidOps.getppid fabricated
pid 1 for an absent parent where libc pid-1 getppid reads 0.
Positive (+): readdir EOF (Darwin rc0 / Linux rc-1, null cell, errno 0
after reset), mkstemp 0600 / mkdtemp 0700 / mkstemps suffix / relative
template, getpwuid_r/getgrgid_r ERANGE=34 then retry succeeds,
not-found rc0+null, uname Darwin/Linux fields + short-span refusal,
getgroups size-0 query equals fill, getpid/getppid agreement, getpgid
self, sysconf open-max, fchown EBADF, setegid no-op, setsid then
EPERM, getsid self/ESRCH.
Negative (-): double closedir refused with errno preserved, opendir /
mkstemp ENOENT, X-less and embedded-NUL templates refused before any
downcall, uname short span refused, getgroups bad size/null refused,
getpgid negative, sysconf bogus name EINVAL, credential id-lane refusal.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixIdentityW304Check.java"
POSITIVE = ("pos-opendir", "pos-mkstemp-mode0600", "pos-mkdtemp-mode0700",
            "pos-mkstemps-suffix", "pos-mkstemp-relative", "pos-pwuid-retry-found",
            "pos-pwuid-notfound-null", "pos-uname-rc0", "pos-uname-fields",
            "pos-getgroups-count0", "pos-getgroups-count0-span", "pos-getgroups-fill",
            "pos-getpid", "pos-getppid-agree", "pos-getpgid-self", "pos-sysconf-openmax",
            "pos-ids-agree", "pos-setegid-noop", "pos-setsid-or-eperm",
            "pos-getsid-self")
REGRESSION = ("reg-readdir-eof-null-errno0", "reg-pwuid-erange", "reg-grgid-erange")
NEGATIVE = ("neg-double-closedir-refused-errno-preserved", "neg-opendir-enoent",
            "neg-temp-noX-embeddedNUL", "neg-mkstemp-enoent", "neg-uname-short-refused",
            "neg-getgroups-badsize", "neg-getpgid-negative", "neg-getpgid-esrch",
            "neg-sysconf-badname", "neg-fchown-badf", "neg-credential-id-lane",
            "neg-setsid-again-eperm", "neg-getsid-negative", "neg-getsid-esrch")


def _run(cp):
    java = shutil.which("java")
    env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
    env.pop("JAVA_TOOL_OPTIONS", None)
    env.pop("GHCRTS", None)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp,
         "ghcjvm.rts.PosixIdentityW304Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)


class W304RtsPosixIdTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "PosixSessionOps.class").is_file():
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
        self.assertIn("PosixIdentityW304Check: PASS", self.out.stdout)
        for leg in REGRESSION:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_positive(self):
        for leg in POSITIVE:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_negative(self):
        # setsid-again only runs when the first setsid succeeded (probe
        # already a group leader skips it); every other negative is exact.
        for leg in NEGATIVE:
            if leg == "neg-setsid-again-eperm" and f"ok {leg}" not in self.out.stdout:
                continue
            self.assertIn(f"ok {leg}", self.out.stdout)
        self.assertNotIn("FAIL ", self.out.stdout)

    def test_regression_sources(self):
        session = (SRC / "PosixSessionOps.java").read_text(encoding="utf-8")
        for sig in ('"getsid"', "public static int getsid(int pid)", "ID_GETSID = 2"):
            self.assertIn(sig, session)
        pidops = (SRC / "PosixPidOps.java").read_text(encoding="utf-8")
        self.assertIn("orElse(0L)", pidops)
        self.assertNotIn("orElse(1L)", pidops)


if __name__ == "__main__":
    unittest.main()
