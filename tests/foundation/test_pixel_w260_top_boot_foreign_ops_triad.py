#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Pixel top-boot foreign-op gaps (w260).

Remaining gaps inspected (``Admission.java`` / ``Codegen.java`` /
``EnvOps.java``):

* ``GHC.Internal.System.Environment`` (T5930): only ``getenv`` was
  admitted; ``setenv`` / ``__hsbase_unsetenv`` stayed refused and
  ``EnvOps`` was read-only. The 9.14 shapes are POSIX ``setenv(name,
  value, overwrite:CInt) -> CInt`` — the overwrite lane is int32,
  never word64 — and ``__hsbase_unsetenv(name) -> CInt`` (the plain
  ``unsetenv`` label and ``putenv`` stay refused).
* ``GHC.Internal.Event.Thread`` / ``TimerManager``: ``setTimerManager-
  ControlFd`` and ``setIOManagerWakeupFd`` were admitted (W254), but
  ``setIOManagerControlFd`` — the io-control twin the ``cleanup1`` /
  {@code cleanupManager} {@code -1} publish homes on — had an RTS leg
  ({@code EventManagerStore}) and no admission/codegen row.
* ``GHC.Internal.IO.FD.lockFile``: already admitted and lowered as
  {@code (word64, word64, word64, int32, void#) -> int32} into
  {@code PosixFdTable.lockFile(int,long,long,int)} (W250); the shape
  is pinned here so a word64/int32 lane drift fails loudly.

Fix (owned paths only): ``EnvOps`` gains {@code setenv}/{@code
unsetenv} over a guest overlay (recorded value / tombstone consulted
by {@code getenv} before the host snapshot; zero-overwrite keeps an
existing variable; empty or {@code '='} names answer {@code -1});
``Admission`` gains the three exact-shape rows; ``Codegen`` gains
their emitters (setenv/unsetenv into {@code EnvOps}, io-control into
the record-only {@code EventManagerStore} cell with an {@code l2i}
narrow).

Triad mapping:

* regression: the new markers (``SETENV_LABEL``,
  ``IO_MANAGER_CONTROL_FD_LABEL``, {@code emitSetenvForeign},
  {@code EnvOps.setenv}) are present now and absent at the pre-fix
  parent tree; dynamically the runtime probe's setenv/getenv
  round-trip fails before the fix (no such method).
* positive (+): setenv new -> 0 and getenv round-trips; zero
  overwrite leaves an existing (host) variable unchanged, nonzero
  overwrite replaces a guest value; unsetenv -> 0 then getenv is
  {@code nullAddr#}; unsetenv of an absent name -> 0; static pins
  for the admission rows, gate wiring, codegen dispatch/emitters,
  the lockFile shape, and the pre-existing getenv/timer rows.
* negative (-): empty/{@code '='} names answer {@code -1} for both
  write rows; null Addr arguments and an out-of-int32 overwrite lane
  refuse loudly; the plain {@code unsetenv}/{@code putenv} labels
  carry no admission constant; this file carries no banned slow
  history scan (checked via {@code _jvm_test_cache}).

Portability: the runtime probe compiles a scratch Java check against
the built RTS classes via {@code cached_javac} and runs on the build
JVM; no native profile, no network, no Haskell compilation. The
guest overlay never mutates the host environment, so the probe
process environment is untouched.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
ADMISSION = COMP / "Admission.java"
CODEGEN = COMP / "Codegen.java"
ENVOPS = RTS / "EnvOps.java"
SELF = Path(__file__).resolve()

MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, '"setenv"'),
    (ADMISSION, '"__hsbase_unsetenv"'),
    (ADMISSION, '"setIOManagerControlFd"'),
    (ADMISSION, "boolean setenvForeign(OpE op)"),
    (ADMISSION, "boolean unsetenvForeign(OpE op)"),
    (ADMISSION, "boolean ioManagerControlFd(OpE op)"),
    (CODEGEN, "emitSetenvForeign"),
    (CODEGEN, "emitUnsetenvForeign"),
    (CODEGEN, "emitIOManagerControlFd"),
    (ENVOPS, "public static int setenv(Addr name, Addr value, long overwrite)"),
    (ENVOPS, "public static int unsetenv(Addr name)"),
)

GATE_PINS: tuple[str, ...] = (
    "setenvForeign(op)",
    "unsetenvForeign(op)",
    "ioManagerControlFd(op)",
    "getenvForeign(op)",
    "timerManagerControlFd(op)",
    "ioManagerWakeupFd(op)",
    "fdLock(op)",
)

JAVA_CHECK = r"""
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;

public final class W260EnvCheck {
  private static int failures = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + " " + detail);
    }
  }

  private static Addr subst(String s) {
    return Addr.staticBytes(s.getBytes(StandardCharsets.UTF_8));
  }

  private static boolean isNull(Addr a) {
    return a == Addr.nullAddr();
  }

  private static String decode(Addr a) {
    byte[] payload = (byte[]) a.owner;
    int start = (int) a.token;
    return new String(payload, start, payload.length - start, StandardCharsets.UTF_8);
  }

  public static void main(String[] args) {
    String key = "W260_TRIAD_ENV_KEY";
    // Positive: setenv new variable, then getenv round-trips.
    int rc = EnvOps.setenv(subst(key), subst("alpha"), 1L);
    check("setenv.new", rc == 0, "rc=" + rc);
    Addr got = EnvOps.getenv(subst(key));
    check("getenv.roundtrip", !isNull(got) && "alpha".equals(decode(got)),
        "got=" + (isNull(got) ? "null" : decode(got)));
    // Positive: zero overwrite leaves the guest value unchanged.
    rc = EnvOps.setenv(subst(key), subst("beta"), 0L);
    got = EnvOps.getenv(subst(key));
    check("setenv.nooverwrite-keeps", rc == 0 && "alpha".equals(decode(got)),
        "rc=" + rc + " got=" + decode(got));
    // Positive: nonzero overwrite replaces it.
    rc = EnvOps.setenv(subst(key), subst("beta"), 1L);
    got = EnvOps.getenv(subst(key));
    check("setenv.overwrite", rc == 0 && "beta".equals(decode(got)),
        "rc=" + rc + " got=" + decode(got));
    // Positive: unsetenv removes; getenv answers nullAddr#.
    rc = EnvOps.unsetenv(subst(key));
    check("unsetenv.known", rc == 0 && isNull(EnvOps.getenv(subst(key))),
        "rc=" + rc);
    // Positive: unsetenv of an absent name still answers 0.
    rc = EnvOps.unsetenv(subst(key));
    check("unsetenv.absent", rc == 0, "rc=" + rc);
    // Positive: zero overwrite does not shadow a host variable.
    String hostPath = System.getenv("PATH");
    if (hostPath != null) {
      rc = EnvOps.setenv(subst("PATH"), subst("w260-shadow"), 0L);
      Addr p = EnvOps.getenv(subst("PATH"));
      check("setenv.host-nooverwrite", rc == 0 && hostPath.equals(decode(p)),
          "rc=" + rc);
    } else {
      check("setenv.host-nooverwrite", true, "no host PATH to pin");
    }
    // Negative: empty and '='-bearing names answer -1 (C EINVAL).
    check("setenv.empty-name", EnvOps.setenv(subst(""), subst("v"), 1L) == -1, "rc");
    check("setenv.equals-name", EnvOps.setenv(subst("A=B"), subst("v"), 1L) == -1, "rc");
    check("unsetenv.empty-name", EnvOps.unsetenv(subst("")) == -1, "rc");
    check("unsetenv.equals-name", EnvOps.unsetenv(subst("A=B")) == -1, "rc");
    // Negative: null Addr arguments refuse loudly.
    try {
      EnvOps.setenv(null, subst("v"), 1L);
      check("setenv.null-name", false, "no throw");
    } catch (IllegalStateException e) {
      check("setenv.null-name", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    try {
      EnvOps.unsetenv(null);
      check("unsetenv.null", false, "no throw");
    } catch (IllegalStateException e) {
      check("unsetenv.null", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    // Negative: an overwrite lane outside int32 refuses loudly.
    try {
      EnvOps.setenv(subst(key), subst("v"), 0x1_0000_0000L);
      check("setenv.overwrite-lane", false, "no throw");
    } catch (IllegalStateException e) {
      check("setenv.overwrite-lane", e.getMessage().contains("int32"), e.getMessage());
    }
    if (failures > 0) {
      System.out.println("W260ENV-FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("W260ENV-ALL-OK");
  }
}
"""


def _env() -> dict[str, str]:
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY", "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8", errors="replace")


def _built_classes() -> tuple[Path, Path]:
    rts = ROOT / ".build" / "jvm" / "rts"
    comp = ROOT / ".build" / "jvm" / "compiler"
    if not rts.is_dir() or not comp.is_dir():
        raise unittest.SkipTest("built classes unavailable (.build/jvm/...)")
    return (rts, comp)


class TestW260ForeignOpsTriad(unittest.TestCase):
    # ---- regression: markers absent in the pre-fix parent tree ----
    def test_regression_markers_absent_at_parent(self) -> None:
        try:
            intro = subprocess.run(
                ["git", "log", "--diff-filter=A", "-n", "1", "--format=%P",
                 "--", "tests/foundation/test_pixel_w260_top_boot_foreign_ops_triad.py"],
                cwd=str(ROOT), env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=60, check=False)
            rev = (intro.stdout or "").strip().split()[0] if intro.stdout and intro.stdout.strip() else ""
            if not rev:
                parent = subprocess.run(
                    ["git", "rev-parse", "HEAD^"], cwd=str(ROOT), env=_env(),
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    text=True, timeout=60, check=False)
                if parent.returncode != 0:
                    raise unittest.SkipTest("no parent commit to compare against")
                rev = parent.stdout.strip()
        except OSError as exc:
            raise unittest.SkipTest(f"git unavailable: {exc}") from exc
        for path, marker in MARKERS:
            rel = str(path.relative_to(ROOT))
            shown = subprocess.run(
                ["git", "show", f"{rev}:{rel}"], cwd=str(ROOT), env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=60, check=False)
            if shown.returncode != 0:
                continue  # path itself is new in this fix; nothing to regress
            self.assertNotIn(
                marker, shown.stdout,
                f"marker {marker!r} already present at parent in {rel}")

    # ---- positive: static wiring pins ----
    def test_positive_markers_present(self) -> None:
        for path, marker in MARKERS:
            self.assertIn(marker, _read(path), f"{marker!r} missing from {path.name}")

    def test_positive_gate_wiring(self) -> None:
        text = _read(ADMISSION)
        for pin in GATE_PINS:
            self.assertIn(pin, text, f"gate pin {pin!r} missing from Admission")

    def test_positive_codegen_dispatch_and_legs(self) -> None:
        text = _read(CODEGEN)
        for pin in (
            "Admission.SETENV_LABEL.equals(label)",
            "Admission.UNSETENV_LABEL.equals(label)",
            "Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(label)",
            '"setenv", MT_ENVOPS_SETENV',
            '"unsetenv", MT_ENVOPS_UNSETENV',
            '"setIOManagerControlFd", MT_EVENTMANAGERSTORE_SET_IO_CONTROL_FD',
            "MT_POSIXFDTABLE_LOCK",
        ):
            self.assertIn(pin, text, f"codegen pin {pin!r} missing")

    def test_positive_lockfile_shape_pinned(self) -> None:
        # lockFile stays (word64, word64, word64, int32, void#) -> int32.
        text = _read(ADMISSION)
        self.assertIn("lockFile(word64, word64, word64, int32, void#)", text)
        self.assertIn("boolean fdLock(OpE op)", text)

    # ---- positive: runtime EnvOps probe against built RTS classes ----
    def test_positive_envops_runtime(self) -> None:
        rts_dir, _comp = _built_classes()
        with tempfile.TemporaryDirectory() as td:
            src_dir = Path(td) / "ghcjvm" / "rts"
            src_dir.mkdir(parents=True)
            src = src_dir / "W260EnvCheck.java"
            src.write_text(JAVA_CHECK, encoding="utf-8")
            classes = cached_javac([src], classpath=[rts_dir])
            java_home = os.environ.get("JAVA_HOME", "")
            java = str(Path(java_home) / "bin" / "java") if java_home else "java"
            cp = os.pathsep.join([str(classes), str(rts_dir)])
            proc = subprocess.run(
                [java, "-cp", cp, "ghcjvm.rts.W260EnvCheck"], env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=120, check=False)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("W260ENV-ALL-OK", proc.stdout)
            self.assertNotIn("FAIL ", proc.stdout)

    # ---- negative: refusals stay refused, loudly ----
    def test_negative_plain_unsetenv_and_putenv_unadmitted(self) -> None:
        text = _read(ADMISSION)
        self.assertIsNone(re.search(r'"unsetenv"', text),
                          "plain unsetenv label must stay unadmitted")
        self.assertIsNone(re.search(r'PUTENV_LABEL|"(putenv)"', text),
                          "putenv must stay unadmitted")

    def test_negative_no_banned_history_scan(self) -> None:
        hits = find_banned_git_log_s([SELF])
        self.assertEqual(hits, [], f"banned slow history scan in triad: {hits}")


if __name__ == "__main__":
    unittest.main()
