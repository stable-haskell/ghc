# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round B2, findings 1 and 2: the run applies freeze §8's heap
bound, and what a sandboxed program can still reach.

Freeze §8 names `-Xmx1g` among the run's bounds. Every §8 instrument passed
`--jvm -Xmx1g` itself, so none observed the shipped path, which ran with the
default maximum heap: measured 8192 MB on this host against 1024 MB with the
bound. This launches a planted probe through `ghc_jvm.launch`, the one function
every run of a generated program goes through, passing no JVM option of its own.

* With no JVM option the probe reports a maximum heap of at most 1 GiB. Control:
  with `-Xmx4g` it reports more, so the check reads the real value and a later
  `--jvm -Xmx...` still wins.
* `RUN_JVM_OPTIONS` carries the bound, so `bundle` records it in the launch
  step's argv (freeze §12) and `replay` uses it.
* The JDK's route to the host process table is denied -- and only that route
  (round C, finding 3). As shipped, a sandboxed program listed 765
  processes and 525 command lines, one of them another session's `git remote
  get-url origin`. It is read through `sysctl`, not through file metadata, so the
  profile keeps `(allow sysctl-read)` -- the JVM's ergonomics needs it, and
  without it the JVM dies with "FLAG_SET_ERGO cannot be used to set an invalid
  value for ReservedCodeCacheSize" -- and denies `kern.proc` after it, a later
  rule winning. Control: the same probe unsandboxed lists them.
* File metadata outside the program's inputs is still reachable, and this test
  records that deliberately: it is a declared bound, not an oversight, so a
  future change that narrows it should come here and revise the declaration.
  Measured on 2026-09-16: dropping `file-read-metadata` and scoping it to a list
  of system subpaths each stop the JVM from starting (SIGSEGV, no output);
  denying it under `/Users` gives `ClassNotFoundException`, because the RTS and
  program JARs live there; and `sandbox-exec` cannot report which path it
  wanted. Symlink reads and writes, a `..` write, and content reads and
  listings elsewhere are denied (`test_sandbox.py`), but two are granted on
  purpose and the first wording of this docstring wrongly omitted them
  (round C, finding 2): `/` is listable (18 entries) and everything under
  `/System/Library/CoreServices` is readable (`SystemVersion.plist`, 20
  lines). A non-JDK route to the process table also remains open: `pgrep`
  enumerated 733 processes under this profile against 733 unsandboxed, and no
  deny tried changed that. `test_the_profile_not_only_the_jdk_is_measured`
  pins both, so a narrowing of either comes back here.

Not covered, as freeze §2 requires stating: the governing sandbox operation for
the non-JDK process-table route was not identified, and no escape by a
generated program or the native harness was demonstrated -- `Loader` confines
generated classes to a fixed allowlist; macOS only, one host and one JDK;
the probe asks for one path and one process listing; whether a narrower metadata
rule exists that another JDK would accept; `mach*`, which is unrestricted and
whose reach is not demonstrated here; the heap bound is read from the JVM's own
`maxMemory()`, not from the process's resident size.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402  -- the profile, driven without the JDK
import procgroup  # noqa: E402  -- a timeout ends the whole process group


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / "scripts" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


driver = _load("ghc_jvm")

HEAP_MB = 1024
TIMEOUT = 300
_WORK = tempfile.TemporaryDirectory()
PROBE = """// SPDX-License-Identifier: Apache-2.0
// Goal 0005 freeze §8 probe for round B2 findings 1 and 2, launched through
// ghc_jvm.launch. It prints the JVM's maximum heap, then one line per reach
// attempt: `<name>=ok ...` or `<name>=denied <exception class>`.
import java.nio.file.Files;
import java.nio.file.Path;

public final class ReachProbe {
  public static void main(String[] args) {
    System.out.println("maxMemoryMB=" + (Runtime.getRuntime().maxMemory() >> 20));
    try {
      System.out.println("metadata=ok size=" + Files.size(Path.of(args[0])));
    } catch (Throwable t) {
      System.out.println("metadata=denied " + t.getClass().getSimpleName());
    }
    try {
      System.out.println("processes=ok count=" + ProcessHandle.allProcesses().count());
    } catch (Throwable t) {
      System.out.println("processes=denied " + t.getClass().getSimpleName());
    }
  }
}
"""


class Reach(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base = Path(_WORK.name)
        source = base / "ReachProbe.java"
        source.write_text(PROBE, encoding="utf-8")
        cls.classes = base / "classes"
        r = procgroup.run([str(driver.java_path().parent / "javac"), "-d", str(cls.classes), str(source)],
                          timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(r.stderr)
        # A path the program never names as an input, and so is outside the
        # profile's read allows.
        cls.outside = ROOT / "README.md"

    def under_profile(self, argv: list[str], **controls):
        """Run a real binary under the same profile text, without the JDK."""
        return jvm_sandbox.launch(argv, readable=[Path(argv[0])], timeout=60,
                                  cpu_seconds=60, jdk=None, **controls)

    def probe(self, jvm_opts: list[str] | None = None, **controls) -> dict[str, str]:
        r = driver.launch([self.classes], "ReachProbe", jvm_opts or [], [str(self.outside)], [],
                          timeout=TIMEOUT, **controls)
        self.assertEqual((r.status, r.ended), (0, None), r.stderr[-2000:])
        lines = dict(line.split("=", 1) for line in r.stdout.decode().splitlines())
        self.assertEqual(sorted(lines), ["maxMemoryMB", "metadata", "processes"], lines)
        return lines

    def test_the_shipped_launch_bounds_the_heap(self) -> None:
        self.assertLessEqual(int(self.probe()["maxMemoryMB"]), HEAP_MB)

    def test_a_later_heap_option_still_wins(self) -> None:
        """Control: the probe reads the real value, and `--jvm` overrides the bound."""
        self.assertGreater(int(self.probe(["-Xmx4g"])["maxMemoryMB"]), HEAP_MB)

    def test_the_bound_is_in_the_argv_a_bundle_records(self) -> None:
        argv = driver.launch_argv([driver.RTS_JAR], "ghcjvm.rts.Main", [], ["/x/program.jar", "X.entry", "7"])
        self.assertIn("-Xmx1g", driver.RUN_JVM_OPTIONS)
        self.assertIn("-Xmx1g", argv)

    def test_the_process_table_is_denied(self) -> None:
        self.assertTrue(self.probe()["processes"].startswith("denied"), self.probe()["processes"])

    def test_the_process_table_is_readable_unsandboxed(self) -> None:
        """Control: the deny, not the absence of a process table, is what stops it."""
        self.assertTrue(self.probe(sandbox=False)["processes"].startswith("ok"))

    def test_metadata_outside_the_inputs_is_still_reachable(self) -> None:
        """A declared bound, recorded so that narrowing it revisits the declaration."""
        self.assertTrue(self.probe()["metadata"].startswith("ok"), self.probe()["metadata"])

    def test_the_profile_not_only_the_jdk_is_measured(self) -> None:
        """Round C, findings 2 and 3: what the profile grants, measured without the JDK.

        `test_the_process_table_is_denied` above asks the JDK's `ProcessHandle`,
        so it cannot tell a profile that denies the process table from one that
        denies only that API. These three run real binaries under the same
        profile text and pin what it actually grants, so a later narrowing of
        the `root` or `coreservices` rules fails here first.

        It does **not** pin the `process-table` rule, and an earlier version of
        this docstring wrongly said it did (round D, finding 4): with that rule
        omitted all three assertions below still hold, because none of them
        observes the process table. Nor can a `pgrep` count stand in for one --
        measured over five runs each, 842-848 processes with the rule against
        848-851 without it, ranges that overlap, so the count is host noise
        rather than a signal. What the rule denies is the JDK route, which
        `test_the_process_table_is_denied` covers.
        """
        listing = self.under_profile(["/bin/ls", "/"])
        self.assertEqual(listing.status, 0, listing.stderr[-400:])
        self.assertGreater(len(listing.stdout.splitlines()), 1, "`/` should be listable")

        core = self.under_profile(["/bin/cat", "/System/Library/CoreServices/SystemVersion.plist"])
        self.assertEqual(core.status, 0, core.stderr[-400:])
        self.assertIn(b"ProductVersion", core.stdout)

        # The control: the same profile denies a listing of the user's home.
        denied = self.under_profile(["/bin/ls", str(Path.home())])
        self.assertNotEqual(denied.status, 0, "the profile is not enforced at all")


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
