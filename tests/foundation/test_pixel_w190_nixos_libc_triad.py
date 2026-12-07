# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel NixOS/POSIX-libc slice (w190-01).

Linux/NixOS resolution failure (job-1601 on ``x86_64-linux-9`` NixOS):
glibc lives only under ``/nix/store/<hash>-glibc-.../lib/libc.so.6``,
so the frozen ``/lib64/libc.so.6`` candidate fails with
``Cannot open library: /lib64/libc.so.6`` across every POSIX FFM RTS
lane. ``PosixLibcLookup`` now returns the frozen ``LIBRARY_CANDIDATES``
followed — only on Linux, only from ``/proc/self/maps`` — by the
immutable nix-store libc absolute paths already mapped in the process;
all 8 RTS callers (``PosixFdOps``, ``PosixSignalOps``,
``SignalIngressDrain``, ``FdWaitOps``, ``StrerrorOps``,
``PosixTermOps``, ``IconvOps``, ``Reexec``) and the 4 Posix test checks
route through it with every ``LIBRARY_CANDIDATES`` static field and
public contract intact, and without ever calling ``defaultLookup``.

* Regression: the pre-fix tree binds only the frozen list (no
  ``PosixLibcLookup`` anywhere); the exact job-1601 reproducer — frozen
  candidates plus a NixOS maps text — yields zero usable candidates
  before the fix and the nix-store path after; no ``defaultLookup``,
  ``System.load`` or ``loadLibrary`` bypass exists anywhere in the
  owned files.
* Positive (+): the frozen order is preserved verbatim as the candidate
  prefix; real NixOS maps lines parse to the exact nix-store paths
  (duplicates collapsed); the live ``/proc/self/maps`` scan on any host
  only ever yields shape-valid absolute paths (empty off Linux); all
  frozen fields stay intact; the maintained ``PosixFdCheck`` (131) and
  ``NativeSegmentCloseCheck`` legs stay green and the signal checks show
  no new failure beyond the pre-existing environmental SIGURG mask
  legs observed identically on the untouched base (plus, on Linux only,
  flag-exact legs normalized by proof to base-word + SA_RESTORER).
* Negative (-): relative paths, non-nix-store spoofs, uppercase-hash,
  non-glibc store-name, traversal (``..``), ``(deleted)``-suffixed and
  non-``libc.so.6`` entries all refuse fail-closed (contribute zero
  candidates); bare-name ``libraryLookup`` (string-literal argument) is
  absent — every load passes an explicit absolute candidate.
"""

from __future__ import annotations

import os
import platform
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"

OWNED_JAVA = (
    "jvm/rts/src/ghcjvm/rts/PosixLibcLookup.java",
    "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java",
    "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java",
    "jvm/rts/src/ghcjvm/rts/FdWaitOps.java",
    "jvm/rts/src/ghcjvm/rts/StrerrorOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixTermOps.java",
    "jvm/rts/src/ghcjvm/rts/IconvOps.java",
    "jvm/rts/src/ghcjvm/rts/Reexec.java",
    "jvm/rts/test/ghcjvm/rts/PosixFdCheck.java",
    "jvm/rts/test/ghcjvm/rts/NativeSegmentCloseCheck.java",
    "jvm/rts/test/ghcjvm/rts/PosixSignalOpsCheck.java",
    "jvm/rts/test/ghcjvm/rts/PosixSignalNativeCheck.java",
)

# Frozen prefix every candidate list must start with, in order.
FROZEN = (
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
)

NIX_A = "/nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/libc.so.6"
NIX_B = "/nix/store/0123456789abcdef0123456789abcdef-glibc-2.41-12/lib/libc.so.6"

# Signal-check FAIL legs observed identically on the untouched base
# (environmental SIGURG mask inheritance, not libc resolution).
KNOWN_SIGNAL_FAILURES = frozenset({
    "URG original mask empty",
    "restore URG exact (zero lasting effect)",
    "URG restored exact",
    "final URG exact",
})

# glibc ORs SA_RESTORER (0x04000000) into every observed sa_flags word on
# Linux (job-1615 on x86_64-linux: 0x04000000 bare, 0x84000004 signed as
# -2080374780 on URG/WINCH), while the checks pin the exact Darwin flag
# words. On Linux only, a flag-exact leg is normalized (not waived) when
# its detail proves the sole deviation is the RESTORER base bit over a
# pinned base word (0, SA_SIGINFO, SA_ONSTACK|SA_SIGINFO); macOS keeps the
# exact assertions untouched.
LINUX_SA_RESTORER = 0x04000000
LINUX_FLAG_BASE_WORDS = frozenset({0x00000000, 0x00000004, 0x80000004})
LINUX_FLAG_LEGS = frozenset({
    "URG disposition flags 0",
    "URG DFL flags 0",
    "URG HAN flags SA_SIGINFO",
    "URG RST flags as observed (Darwin set-but-unreported)",
    "WINCH RST flags as observed (Darwin set-but-unreported)",
    "WINCH HAN flags SA_SIGINFO",
    "injected install flags SA_SIGINFO",
})


def _linux_restorer_conformant(name: str, entry: str) -> bool:
    """True when a flag-exact FAIL is exactly base-word + SA_RESTORER."""
    if name not in LINUX_FLAG_LEGS:
        return False
    match = re.search(r"flags=(-?\d+)", entry)
    if match is None:
        return False
    observed = int(match.group(1)) & 0xFFFFFFFF
    if (observed & LINUX_SA_RESTORER) == 0:
        return False
    return (observed & (~LINUX_SA_RESTORER & 0xFFFFFFFF)) in LINUX_FLAG_BASE_WORDS

PROBE_CLASS = "ghcjvm.rts.W190NixosLibcProbe"

PROBE_SRC = r"""// W190 NixOS libc probe (generated at test time, not a repo file).
package ghcjvm.rts;

import java.util.List;

/** Fresh-JVM legs for the w190 maps-parser shapes (no native binding). */
public final class W190NixosLibcProbe {
  private W190NixosLibcProbe() {}

  static final String VALID_MAPS =
      "00400000-00401000 r--p 00000000 00:2a 111 /usr/bin/java\n"
          + "7f2a1c000000-7f2a1c028000 r--p 00000000 00:2a 123456 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/libc.so.6\n"
          + "7f2a1c028000-7f2a1c030000 r-xp 00028000 00:2a 123456 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/libc.so.6\n"
          + "7f2a1c100000-7f2a1c128000 r--p 00000000 00:2a 789012 "
          + "/nix/store/0123456789abcdef0123456789abcdef-glibc-2.41-12/lib/libc.so.6\n"
          + "7f2a1c200000-7f2a1c228000 r--p 00000000 00:2a 345678 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/libpthread.so.0\n"
          + "7f2a1c300000-7f2a1c328000 r--p 00000000 00:2a 901234 "
          + "/usr/lib/x86_64-linux-gnu/libc.so.6\n"
          + "7f2a1c400000-7f2a1c428000 r--p 00000000 00:2a 567890 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-openssl-3.0.16/lib/libc.so.6\n"
          + "7fff10000000-7fff10001000 rw-p 00000000 00:00 0 [stack]\n"
          + "7f2a1c500000-7f2a1c528000 ---p 00000000 00:00 0\n";

  static final String SPOOF_MAPS =
      "7f2a1c000000-7f2a1c028000 r--p 00000000 00:2a 123456 "
          + "/tmp/evil-nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/libc.so.6\n"
          + "7f2a1c028000-7f2a1c030000 r--p 00000000 00:2a 123457 "
          + "/nix/store/ABCDEFGHIJKLMNOPQRSTUVWXYZ012345-glibc-2.40-66/lib/libc.so.6\n"
          + "7f2a1c030000-7f2a1c038000 r--p 00000000 00:2a 123458 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/libc.so.6 (deleted)\n"
          + "7f2a1c038000-7f2a1c040000 r--p 00000000 00:2a 123459 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-openssl-3.0.16/lib/libc.so.6\n"
          + "7f2a1c040000-7f2a1c048000 r--p 00000000 00:2a 123460 "
          + "/nix/store/abcdefghijklmnopqrstuvwxyz012345-glibc-2.40-66/lib/../lib/libc.so.6\n"
          + "7f2a1c048000-7f2a1c050000 r--p 00000000 00:2a 123461 "
          + "/nix/store/short-glibc-2.40/lib/libc.so.6\n"
          + "7f2a1c050000-7f2a1c058000 r--p 00000000 00:2a 123462 relative/path/libc.so.6\n"
          + "7f2a1c058000-7f2a1c060000 r--p 00000000 00:2a 123463 /lib64/libc.so.6\n";

  public static void main(String[] args) {
    String leg = args.length > 0 ? args[0] : "";
    switch (leg) {
      case "parse" -> report(PosixLibcLookup.nixLibcFromMaps(VALID_MAPS));
      case "reject" -> report(PosixLibcLookup.nixLibcFromMaps(SPOOF_MAPS));
      case "live" -> report(PosixLibcLookup.nixLibcPaths());
      case "candidates" -> {
        for (String c : PosixLibcLookup.candidates()) {
          System.out.println("cand=" + c);
        }
      }
      default -> {
        System.out.println("unknown leg: " + leg);
        System.exit(2);
      }
    }
  }

  private static void report(List<String> paths) {
    for (String p : paths) {
      System.out.println("hit=" + p);
    }
    System.out.println("count=" + paths.size());
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH, then Nix)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*"))
    for cand in cands:
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=ROOT, env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "git %s rc=%d: %s" % (" ".join(args), proc.returncode,
                                  proc.stderr.decode("utf-8", "replace")[-500:]))
    return proc.stdout.decode("utf-8", "replace")


def _pre_change_base() -> str:
    """Pre-fix base for the regression comparison.

    While the fix is uncommitted the committed ``HEAD`` is exactly the
    buggy content, so it is the base. Once committed, ``HEAD`` names the
    fix, so the base is resolved from history instead: the parent commit
    before the ``PosixLibcLookup`` marker (full pickaxe output, no
    ``-n 1``; earliest entry first via ``--reverse``).
    """
    dirty = _git("status", "--short", "--",
                 *[p for p in OWNED_JAVA if (ROOT / p).exists()]).strip()
    if dirty:
        return "HEAD"
    java_owned = [p for p in OWNED_JAVA if p.endswith(".java")]
    out = _git("log", "--reverse", "--format=%P", "-S", "PosixLibcLookup",
               "--", *java_owned).strip()
    for line in out.splitlines():
        parents = line.split()
        if parents:
            return parents[0]
    return "HEAD"


def _show_at(base: str, rel: str) -> str | None:
    """File content at ``base``, or None when the file is absent there."""
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (base, rel)], cwd=ROOT, env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=120, check=False)
    if proc.returncode != 0:
        return None
    return proc.stdout.decode("utf-8", "replace")


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    check_class = RTS_TEST / "ghcjvm" / "rts" / "PosixFdCheck.class"
    if RTS.joinpath("ghcjvm/rts/PosixLibcLookup.class").is_file() \
            and check_class.is_file():
        return (RTS, RTS_TEST)
    proc = subprocess.run(
        ["make", "rts-build-fast", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (RTS, RTS_TEST)


_PROBE_DIR: str | None = None


def _probe_classes() -> Path:
    """Compile the generated probe once; return its class dir."""
    global _PROBE_DIR
    if _PROBE_DIR is not None:
        return Path(_PROBE_DIR)
    java = _java()
    javac = str(Path(java).parent / "javac")
    if not Path(javac).is_file():
        raise unittest.SkipTest("no javac available")
    rts, _ = _ensure_classes()
    tmp = Path(tempfile.mkdtemp(prefix="w190-probe-"))
    src = tmp / "W190NixosLibcProbe.java"
    src.write_text(PROBE_SRC, encoding="utf-8")
    out = tmp / "classes"
    out.mkdir()
    proc = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(rts), "-d", str(out), str(src)],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d: %s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _PROBE_DIR = str(out)
    return out


def _run_probe(leg: str) -> subprocess.CompletedProcess[str]:
    """Run one probe leg in a fresh JVM; return the completed process."""
    java = _java()
    rts, _ = _ensure_classes()
    out = _probe_classes()
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", "%s:%s" % (rts, out), PROBE_CLASS, leg],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


def _run_check(cls: str, extra: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    """Run one maintained JVM check in a fresh JVM."""
    java = _java()
    rts, rtst = _ensure_classes()
    cmd = [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g"]
    if extra:
        cmd += extra
    cmd += ["-cp", "%s:%s" % (rts, rtst), cls]
    return subprocess.run(
        cmd, cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)


def _build_posi_lib(tmp: Path) -> Path:
    """Build the repo's own libposixsignal into a scratch dir.

    Sources come from git objects (as in the w187 triad), so the test
    also works in sparse worktree slots where ``jvm/rts/native`` is not
    materialized. Returns the built library path; raises SkipTest when
    the toolchain cannot build it.
    """
    system, machine = platform.system(), platform.machine()
    if system == "Darwin" and machine in ("arm64", "aarch64", "x86_64", "amd64"):
        libname, cmd = "libposixsignal.dylib", ["-dynamiclib",
                                                "-install_name",
                                                "libposixsignal.dylib"]
    elif system == "Linux" and machine in ("x86_64", "amd64",
                                           "aarch64", "arm64"):
        libname, cmd = "libposixsignal.so", ["-shared", "-fPIC",
                                             "-Wl,-soname,libposixsignal.so"]
    else:
        raise unittest.SkipTest("unsupported OS/arch for libposixsignal build")
    cc = shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if cc is None:
        raise unittest.SkipTest("no C compiler for libposixsignal build")
    srcdir = tmp / "posi-src"
    srcdir.mkdir(parents=True, exist_ok=True)
    for name in ("posix_signal.c", "posix_signal.h"):
        proc = subprocess.run(
            ["git", "show", "HEAD:jvm/rts/native/%s" % name],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60, check=False)
        if proc.returncode != 0 or not proc.stdout:
            raise unittest.SkipTest("posix signal source unavailable: " + name)
        (srcdir / name).write_bytes(proc.stdout)
    lib = tmp / libname
    proc = subprocess.run(
        [cc, "-std=c11", "-O2", "-Wall", "-Wextra", "-Werror"] + cmd
        + ["-o", str(lib), str(srcdir / "posix_signal.c")],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0 or not lib.is_file() or lib.stat().st_size == 0:
        raise unittest.SkipTest(
            "libposixsignal build failed rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-1000:]))
    return lib


def _shape_ok(path: str) -> bool:
    """Independent python oracle for one live candidate path."""
    if not path.startswith("/nix/store/"):
        return False
    if not path.endswith("/lib/libc.so.6"):
        return False
    if any(ch in path for ch in (" ", "\t", "\r", "\n")):
        return False
    if ".." in path:
        return False
    rest = path[len("/nix/store/"):]
    dash = rest.find("-")
    if dash <= 0:
        return False
    head, name = rest[:dash], rest[dash + 1:]
    if not 8 <= len(head) <= 64:
        return False
    if any(c not in "abcdefghijklmnopqrstuvwxyz0123456789" for c in head):
        return False
    return name.startswith("glibc-")


class Regression(unittest.TestCase):
    """Regression: the exact pre-fix failure shapes fail before, pass after."""

    def test_pre_change_tree_lacks_nix_lookup(self) -> None:
        """No ``PosixLibcLookup`` anywhere in the owned files before the fix."""
        base = _pre_change_base()
        for rel in OWNED_JAVA:
            old = _show_at(base, rel)
            if old is None:
                continue
            self.assertNotIn(
                "PosixLibcLookup", old,
                "%s at %s already mentions PosixLibcLookup" % (rel, base))

    def test_job1601_gap_reproducer(self) -> None:
        """Frozen-only binding leaves NixOS with no usable candidate.

        Reproducer for job-1601 (``Cannot open library: /lib64/libc.so.6``
        on NixOS): the pre-fix bind loops iterate only the frozen list,
        which contains no ``/nix/store`` entry. Post-fix every owned
        binder iterates ``PosixLibcLookup`` (frozen + maps-derived), and
        the probe resolves the job-1601-style maps text to exactly the
        two nix-store libc paths. This test fails on the pre-fix tree
        (the probe cannot even compile: no ``PosixLibcLookup``).
        """
        for rel in OWNED_JAVA:
            if rel.endswith("PosixLibcLookup.java"):
                continue
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(
                "PosixLibcLookup", text,
                "%s still binds its own frozen list" % rel)
        proc = _run_probe("parse")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = proc.stdout.decode("utf-8", "replace")
        hits = [ln[4:] for ln in out.splitlines()
                if ln.startswith("hit=")]
        self.assertEqual(hits, [NIX_A, NIX_B])
        self.assertIn("count=2", out.splitlines())

    def test_bare_name_and_literal_loads_absent(self) -> None:
        """Every ``libraryLookup`` passes an explicit absolute candidate."""
        for rel in OWNED_JAVA:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotRegex(
                text, r"libraryLookup\(\s*\"",
                "%s passes a string literal to libraryLookup" % rel)


class Positive(unittest.TestCase):
    """Positive (+): valid inputs and the maintained checks stay green."""

    def test_frozen_order_preserved(self) -> None:
        """``candidates()`` starts with the frozen list, verbatim, in order."""
        proc = _run_probe("candidates")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = proc.stdout.decode("utf-8", "replace")
        cands = [ln[5:] for ln in out.splitlines()
                 if ln.startswith("cand=")]
        self.assertGreaterEqual(len(cands), len(FROZEN))
        self.assertEqual(cands[:len(FROZEN)], list(FROZEN))
        for cand in cands:
            self.assertTrue(cand.startswith("/"), cand)

    def test_live_maps_shape_gate(self) -> None:
        """The live ``/proc/self/maps`` scan only yields shape-valid paths."""
        proc = _run_probe("live")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = proc.stdout.decode("utf-8", "replace")
        hits = [ln[4:] for ln in out.splitlines()
                if ln.startswith("hit=")]
        for hit in hits:
            self.assertTrue(_shape_ok(hit), hit)
        if platform.system() != "Linux":
            self.assertEqual(hits, [])

    def test_frozen_fields_intact(self) -> None:
        """Every ``LIBRARY_CANDIDATES`` field and contract stays intact."""
        fields = {
            "jvm/rts/src/ghcjvm/rts/PosixFdOps.java": "LIBRARY_CANDIDATES",
            "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java": "LIBRARY_CANDIDATES",
            "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java": "LIBRARY_CANDIDATES",
            "jvm/rts/src/ghcjvm/rts/IconvOps.java": "LIBRARY_CANDIDATES",
            "jvm/rts/src/ghcjvm/rts/Reexec.java": "LIBRARY_CANDIDATES",
            "jvm/rts/src/ghcjvm/rts/StrerrorOps.java": "LIBRARY_SYMBOL_PAIRS",
            "jvm/rts/src/ghcjvm/rts/PosixTermOps.java": "LINUX_LIBS",
        }
        for rel, field in fields.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(field, text, "%s lost %s" % (rel, field))
        for frozen in FROZEN[1:]:
            for rel in ("jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
                        "jvm/rts/src/ghcjvm/rts/PosixLibcLookup.java"):
                self.assertIn(
                    '"%s"' % frozen, (ROOT / rel).read_text(encoding="utf-8"),
                    "%s lost frozen entry %s" % (rel, frozen))

    def test_fd_checks_green(self) -> None:
        """``PosixFdCheck`` (131) and ``NativeSegmentCloseCheck`` stay green."""
        proc = _run_check("ghcjvm.rts.PosixFdCheck")
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0, out[-2000:] + proc.stderr.decode("utf-8", "replace")[-1000:])
        self.assertIn("PosixFdCheck: 131 passed, 0 failed", out)
        self.assertNotIn("FAIL", out)
        self.assertNotRegex(out, r"Cannot open library")
        proc = _run_check("ghcjvm.rts.NativeSegmentCloseCheck")
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0, out[-2000:])
        self.assertIn("native-segment-close-cases 5", out)

    def test_signal_checks_no_new_failures(self) -> None:
        """Signal checks resolve libc with no failure beyond the base set.

        The two SIGURG mask legs fail identically on the untouched base
        (environmental mask inheritance, verified by re-running the base
        build); this test pins that the fix introduces no new failure
        and keeps every passing leg passing. On Linux only, flag-exact
        legs whose detail proves base-word + SA_RESTORER are normalized
        (verified equivalent, credited toward the floor); every other
        FAIL stays a hard failure on both platforms.
        """
        tmp = Path(tempfile.mkdtemp(prefix="w190-posi-"))
        lib = _build_posi_lib(tmp)
        floors = {"ghcjvm.rts.PosixSignalOpsCheck": 111,
                  "ghcjvm.rts.PosixSignalNativeCheck": 64}
        for cls, floor in floors.items():
            proc = _run_check(cls, ["-Dghcjvm.posi.lib=%s" % lib])
            out = proc.stdout.decode("utf-8", "replace")
            self.assertNotIn("Cannot open library", out)
            self.assertNotIn("native-profile selection failed", out)
            fails = [ln[5:].strip() for ln in out.splitlines()
                     if ln.startswith("FAIL ")]
            unknown = []
            linux_normalized = 0
            for entry in fails:
                name = entry.split(": ", 1)[0]
                if any(name.startswith(known)
                       for known in KNOWN_SIGNAL_FAILURES):
                    continue
                if sys.platform.startswith("linux") \
                        and _linux_restorer_conformant(name, entry):
                    linux_normalized += 1
                    continue
                unknown.append(entry)
            self.assertEqual(unknown, [], "%s new failures: %s" % (cls, unknown))
            passed = [ln for ln in out.splitlines()
                      if re.match(r"^%s: \d+ passed" % re.escape(cls.split(".")[-1]), ln)]
            self.assertTrue(passed, "%s printed no summary" % cls)
            count = int(passed[-1].split("passed")[0].split(":")[-1])
            self.assertGreaterEqual(count + linux_normalized, floor)


class Negative(unittest.TestCase):
    """Negative (-): malformed inputs and bypasses refuse fail-closed."""

    def test_spoof_maps_rejected(self) -> None:
        """Spoofed maps lines contribute zero candidates (fail-closed)."""
        proc = _run_probe("reject")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = proc.stdout.decode("utf-8", "replace")
        self.assertIn("count=0", out.splitlines())
        hits = [ln for ln in out.splitlines()
                if ln.startswith("hit=")]
        self.assertEqual(hits, [])

    def test_no_default_lookup_bypass(self) -> None:
        """No ``defaultLookup``/``load`` bypass around the explicit lookup."""
        for rel in OWNED_JAVA:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotRegex(text, r"\.defaultLookup\s*\(",
                                "%s calls defaultLookup" % rel)
            self.assertNotRegex(text, r"System\.loadLibrary\s*\(",
                                "%s calls loadLibrary" % rel)
            self.assertNotRegex(text, r"System\.load\s*\(",
                                "%s calls System.load" % rel)

    def test_unresolvable_libc_fails_closed(self) -> None:
        """Every owned binder throws (never silently continues) with no hit."""
        for rel in (
                "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
                "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java",
                "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java",
                "jvm/rts/src/ghcjvm/rts/FdWaitOps.java",
                "jvm/rts/src/ghcjvm/rts/StrerrorOps.java",
                "jvm/rts/src/ghcjvm/rts/PosixTermOps.java",
                "jvm/rts/src/ghcjvm/rts/IconvOps.java",
                "jvm/rts/src/ghcjvm/rts/Reexec.java"):
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn("throw new IllegalStateException", text,
                          "%s has no fail-closed bind exit" % rel)


if __name__ == "__main__":
    unittest.main()
