#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w255-01 POSIX open/stat/fcntl constants.

Covers ``jvm/rts/src/ghcjvm/rts/PosixOpenFlags.java``. All goldens below
are transcribed from the system headers (Apple ``<sys/fcntl.h>`` for
Darwin, asm-generic ``<linux/fcntl.h>`` for Linux, POSIX
``<sys/stat.h>`` for the type bits, glibc/Darwin ABI notes for
``sizeof(struct stat)``, ``sizeof(struct termios)`` and the ``d_name``
offset) -- never from the implementation. One cached Java probe execution
serves every test; no per-test JVM launch.

* regression: the exact Darwin-vs-Linux ABI goldens (``O_NONBLOCK``
  ``0x4`` on Darwin vs ``0x800`` on Linux, ``O_APPEND`` ``0x8`` vs
  ``0x400``, ``O_CREAT`` ``0x200`` vs ``0x40``, ``O_TRUNC`` ``0x400``
  vs ``0x200``, ``O_EXCL`` ``0x800`` vs ``0x80``, ``O_NOCTTY``
  ``0x20000`` vs ``0x100``), host-resolution consistency, and the
  ``lookupConstant`` unknown-symbol refusal a silent-zero table fails.
* positive (+): every ``__hscore_*`` / short spelling resolves on both
  OS tables, the ``s_is*`` predicates accept exact modes and modes with
  permission bits set, and the Java probe executes end to end.
* negative (-): unknown, empty, whitespace-padded and wrongly-cased
  symbols refuse closed; predicate selectors refuse with no invented
  integer; unsupported platforms refuse; ``null`` inputs refuse.
"""

from __future__ import annotations

import functools
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "PosixOpenFlags.java"

IS_LINUX = sys.platform.startswith("linux")

# (hscore suffix, short spelling, darwin value, linux value), transcribed
# from Apple <sys/fcntl.h> (Darwin) and asm-generic <linux/fcntl.h>
# (Linux); POSIX-identical rows carry the same value twice.
INTEGER_ROWS: tuple[tuple[str, str, int, int], ...] = (
    ("o_rdonly", "O_RDONLY", 0x0, 0x0),
    ("o_wronly", "O_WRONLY", 0x1, 0x1),
    ("o_rdwr", "O_RDWR", 0x2, 0x2),
    ("o_binary", "O_BINARY", 0x0, 0x0),
    ("o_append", "O_APPEND", 0x8, 0x400),
    ("o_creat", "O_CREAT", 0x200, 0x40),
    ("o_excl", "O_EXCL", 0x800, 0x80),
    ("o_trunc", "O_TRUNC", 0x400, 0x200),
    ("o_noctty", "O_NOCTTY", 0x20000, 0x100),
    ("o_nonblock", "O_NONBLOCK", 0x4, 0x800),
    ("f_getfd", "F_GETFD", 0x1, 0x1),
    ("f_setfd", "F_SETFD", 0x2, 0x2),
    ("f_getfl", "F_GETFL", 0x3, 0x3),
    ("f_setfl", "F_SETFL", 0x4, 0x4),
    ("fd_cloexec", "FD_CLOEXEC", 0x1, 0x1),
    ("d_name", "D_NAME", 21, 19),
    ("sizeof_stat", "SIZEOF_STAT", 144, 144),
    ("sizeof_termios", "SIZEOF_TERMIOS", 72, 60),
)

# Predicate selectors: lookup must refuse these (no integer value).
PREDICATE_ROWS: tuple[tuple[str, str], ...] = (
    ("s_isreg", "S_ISREG"),
    ("s_isdir", "S_ISDIR"),
    ("s_isfifo", "S_ISFIFO"),
    ("s_ischr", "S_ISCHR"),
    ("s_isblk", "S_ISBLK"),
    ("s_issock", "S_ISSOCK"),
)

# (helper suffix, S_IF* octal value) from POSIX <sys/stat.h>.
MODE_ROWS: tuple[tuple[str, int], ...] = (
    ("isreg", 0o100000),
    ("isdir", 0o040000),
    ("isfifo", 0o010000),
    ("ischr", 0o020000),
    ("isblk", 0o060000),
    ("issock", 0o140000),
    ("islnk", 0o120000),
)

UNKNOWN_SYMBOLS: tuple[str, ...] = (
    "__hscore_o_sync",
    "__hscore_o_cloexec",
    "__hscore_o_directory",
    "__hscore_o_nofollow",
    "__hscore_o_dsync",
    "__hscore_f_dupfd",
    "__hscore_f_getlk",
    "__hscore_seek_set",
    "__hscore_sizeof_dirent",
    "O_SYNC",
    "O_CLOEXEC",
    "F_DUPFD",
    "SEEK_SET",
    "__hscore_",
    "__hscore_o_NONBLOCK",
    "__HSCORE_O_NONBLOCK",
    "o_NonBlock",
    "__hscore_o_nonblock ",
    " __hscore_o_nonblock",
    "",
)

OS_STRINGS: tuple[tuple[str, str], ...] = (
    ("Mac OS X", "darwin"),
    ("Darwin", "darwin"),
    ("macOS", "darwin"),
    ("Linux", "linux"),
    ("linux-gnu", "linux"),
)


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _jdk() -> tuple[str, str] | None:
    """Pinned (or PATH) javac/java pair, or None when unavailable."""
    home = os.environ.get("JAVA_HOME", "")
    if home:
        javac, java = Path(home) / "bin" / "javac", Path(home) / "bin" / "java"
        if javac.is_file() and java.is_file():
            return str(javac), str(java)
    javac, java = shutil.which("javac"), shutil.which("java")
    if javac and java:
        return javac, java
    return None


def _java_string(value: str) -> str:
    return '"%s"' % value.replace("\\", "\\\\").replace('"', '\\"')


def _build_probe() -> str:
    lines = [
        "public final class PixelProbe255 {",
        "  static void emit(String os, String name) {",
        "    try {",
        "      System.out.println(\"C[\" + os + \"][\" + name + \"]=\"",
        "          + ghcjvm.rts.PosixOpenFlags.constantFor(os, name));",
        "    } catch (Throwable t) {",
        "      System.out.println(\"C[\" + os + \"][\" + name + \"] REFUSED \"",
        "          + t.getClass().getSimpleName());",
        "    }",
        "  }",
        "  static void pred(String helper, int mode) {",
        "    boolean v = switch (helper) {",
        "      case \"isreg\" -> ghcjvm.rts.PosixOpenFlags.s_isreg(mode);",
        "      case \"isdir\" -> ghcjvm.rts.PosixOpenFlags.s_isdir(mode);",
        "      case \"isfifo\" -> ghcjvm.rts.PosixOpenFlags.s_isfifo(mode);",
        "      case \"ischr\" -> ghcjvm.rts.PosixOpenFlags.s_ischr(mode);",
        "      case \"isblk\" -> ghcjvm.rts.PosixOpenFlags.s_isblk(mode);",
        "      case \"issock\" -> ghcjvm.rts.PosixOpenFlags.s_issock(mode);",
        "      case \"islnk\" -> ghcjvm.rts.PosixOpenFlags.s_islnk(mode);",
        "      default -> throw new IllegalArgumentException(helper);",
        "    };",
        "    System.out.println(\"P \" + helper + \" \" + mode + \"=\" + v);",
        "  }",
        "  public static void main(String[] args) {",
        "    String host = System.getProperty(\"os.name\", \"\");",
        "    System.out.println(\"H host=\" + host);",
        "    System.out.println(\"H O_NONBLOCK=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_NONBLOCK);",
        "    System.out.println(\"H O_APPEND=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_APPEND);",
        "    System.out.println(\"H O_CREAT=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_CREAT);",
        "    System.out.println(\"H lookup=\" + ghcjvm.rts.PosixOpenFlags",
        "        .lookupConstant(\"__hscore_o_nonblock\"));",
        "    System.out.println(\"H lookupShort=\" + ghcjvm.rts.PosixOpenFlags",
        "        .lookupConstant(\"O_CREAT\"));",
        "    System.out.println(\"F O_RDONLY=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_RDONLY);",
        "    System.out.println(\"F O_WRONLY=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_WRONLY);",
        "    System.out.println(\"F O_RDWR=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_RDWR);",
        "    System.out.println(\"F O_BINARY=\"",
        "        + ghcjvm.rts.PosixOpenFlags.O_BINARY);",
        "    System.out.println(\"F F_GETFD=\"",
        "        + ghcjvm.rts.PosixOpenFlags.F_GETFD);",
        "    System.out.println(\"F F_SETFD=\"",
        "        + ghcjvm.rts.PosixOpenFlags.F_SETFD);",
        "    System.out.println(\"F F_GETFL=\"",
        "        + ghcjvm.rts.PosixOpenFlags.F_GETFL);",
        "    System.out.println(\"F F_SETFL=\"",
        "        + ghcjvm.rts.PosixOpenFlags.F_SETFL);",
        "    System.out.println(\"F FD_CLOEXEC=\"",
        "        + ghcjvm.rts.PosixOpenFlags.FD_CLOEXEC);",
        "    System.out.println(\"F S_IFMT=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFMT);",
        "    System.out.println(\"F S_IFREG=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFREG);",
        "    System.out.println(\"F S_IFDIR=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFDIR);",
        "    System.out.println(\"F S_IFIFO=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFIFO);",
        "    System.out.println(\"F S_IFCHR=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFCHR);",
        "    System.out.println(\"F S_IFBLK=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFBLK);",
        "    System.out.println(\"F S_IFSOCK=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFSOCK);",
        "    System.out.println(\"F S_IFLNK=\"",
        "        + ghcjvm.rts.PosixOpenFlags.S_IFLNK);",
        "    System.out.println(\"F SIZEOF_STAT=\"",
        "        + ghcjvm.rts.PosixOpenFlags.SIZEOF_STAT);",
        "    System.out.println(\"F SIZEOF_TERMIOS=\"",
        "        + ghcjvm.rts.PosixOpenFlags.SIZEOF_TERMIOS);",
        "    System.out.println(\"F D_NAME=\"",
        "        + ghcjvm.rts.PosixOpenFlags.D_NAME);",
        "    emit(null, \"__hscore_o_nonblock\");",
        "    emit(\"Linux\", null);",
    ]
    for suffix, short, _, _ in INTEGER_ROWS:
        lines.append('    emit("Mac OS X", "__hscore_%s");' % suffix)
        lines.append('    emit("Mac OS X", "%s");' % short)
        lines.append('    emit("Linux", "__hscore_%s");' % suffix)
        lines.append('    emit("Linux", "%s");' % short)
    for suffix, short in PREDICATE_ROWS:
        lines.append('    emit("Mac OS X", "__hscore_%s");' % suffix)
        lines.append('    emit("Linux", "%s");' % short)
    for index, bogus in enumerate(UNKNOWN_SYMBOLS):
        lines.append('    emit("Linux", %s); // u%d'
                     % (_java_string(bogus), index))
    lines.append('    emit("Mac OS X", "__hscore_o_sync");')
    lines.append('    emit("Windows 11", "__hscore_o_nonblock");')
    lines.append('    emit("SunOS", "O_CREAT");')
    for helper, mode in MODE_ROWS:
        lines.append("    pred(%s, 0%o);" % (_java_string(helper), mode))
        lines.append("    pred(%s, 0%o | 0644);"
                     % (_java_string(helper), mode))
        other = MODE_ROWS[(MODE_ROWS.index((helper, mode)) + 3)
                          % len(MODE_ROWS)][1]
        lines.append("    pred(%s, 0%o);" % (_java_string(helper), other))
    for probe_os, _ in OS_STRINGS:
        lines.append(
            '    System.out.println("O[%s]=" + %s + "," + %s);'
            % (probe_os,
               "ghcjvm.rts.PosixOpenFlags.isDarwin(%s)"
               % _java_string(probe_os),
               "ghcjvm.rts.PosixOpenFlags.isLinux(%s)"
               % _java_string(probe_os)))
    lines.append("  }")
    lines.append("}")
    return "\n".join(lines) + "\n"


@functools.lru_cache(maxsize=1)
def _probe_lines() -> dict[str, str]:
    """Compile the RTS file plus a scratch probe; run once, cache output."""
    found = _jdk()
    if found is None:
        raise unittest.SkipTest("no JDK available")
    javac, java = found
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="pixel-probe-255-") as tmp:
        src = Path(tmp) / "PixelProbe255.java"
        src.write_text(_build_probe(), encoding="utf-8")
        build = subprocess.run(
            [javac, "-Xlint:all", "-d", tmp, str(SRC), str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError(
                "probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", tmp, "PixelProbe255"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError(
                "probe run failed: %s" % run.stderr[-2000:])
        for line in run.stdout.splitlines():
            if " REFUSED " in line:
                key, _, value = line.partition(" REFUSED ")
                out[key.strip()] = "REFUSED " + value.strip()
            elif "=" in line:
                key, _, value = line.partition("=")
                out[key.strip()] = value.strip()
    return out


class PixelRegression(unittest.TestCase):
    """The exact ABI goldens fail before the fix, pass after."""

    def test_source_file_exists(self) -> None:
        self.assertTrue(SRC.is_file(), "missing PosixOpenFlags.java")

    def test_spdx_header_present(self) -> None:
        self.assertIn("SPDX-License-Identifier: Apache-2.0",
                      SRC.read_text(encoding="utf-8"))

    def test_package_declaration(self) -> None:
        self.assertIn("package ghcjvm.rts;",
                      SRC.read_text(encoding="utf-8"))

    def test_lookup_constant_entry_present(self) -> None:
        self.assertIn("lookupConstant(String",
                      SRC.read_text(encoding="utf-8"))

    def test_host_resolution_present(self) -> None:
        text = SRC.read_text(encoding="utf-8")
        self.assertIn("os.name", text)
        self.assertIn("UnsupportedOperationException", text)

    def test_fail_closed_refusal_present(self) -> None:
        self.assertIn("unknown constant",
                      SRC.read_text(encoding="utf-8"))

    def test_host_lookup_refuses_bogus(self) -> None:
        out = _probe_lines()
        host = out.get("H host", "")
        self.assertTrue(host, "probe printed no host")
        self.assertTrue(
            out.get("C[Mac OS X][__hscore_o_sync]", "")
            .startswith("REFUSED"),
            "bogus darwin symbol admitted")
        self.assertTrue(
            out.get("C[Linux][__hscore_f_dupfd]", "").startswith("REFUSED"),
            "bogus linux symbol admitted")

    def test_os_tables_differ_where_expected(self) -> None:
        for suffix, _short, darwin, linux in INTEGER_ROWS:
            if suffix in ("o_append", "o_creat", "o_excl", "o_trunc",
                          "o_noctty", "o_nonblock", "d_name",
                          "sizeof_termios"):
                self.assertNotEqual(
                    darwin, linux,
                    "collapsed OS table for %s" % suffix)

    def test_os_tables_agree_where_posix(self) -> None:
        for suffix, _short, darwin, linux in INTEGER_ROWS:
            if suffix in ("o_rdonly", "o_wronly", "o_rdwr", "o_binary",
                          "f_getfd", "f_setfd", "f_getfl", "f_setfl",
                          "fd_cloexec", "sizeof_stat"):
                self.assertEqual(
                    darwin, linux, "POSIX row diverged: %s" % suffix)

    def test_host_resolution_matches_table(self) -> None:
        out = _probe_lines()
        host = out.get("H host", "")
        if "Mac" in host or "Darwin" in host:
            self.assertEqual(out.get("H O_NONBLOCK"), "4")
            self.assertEqual(out.get("H O_APPEND"), "8")
            self.assertEqual(out.get("H O_CREAT"), "512")
        elif "Linux" in host:
            self.assertEqual(out.get("H O_NONBLOCK"), "2048")
            self.assertEqual(out.get("H O_APPEND"), "1024")
            self.assertEqual(out.get("H O_CREAT"), "64")
        else:
            self.fail("unexpected probe host: %r" % host)

    def test_host_lookup_matches_active_constant(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("H lookup"), out.get("H O_NONBLOCK"))
        self.assertEqual(out.get("H lookupShort"), out.get("H O_CREAT"))


class PixelPositive(unittest.TestCase):
    """Valid inputs across the repaired paths (goldens generated below)."""

    def test_probe_executes_end_to_end(self) -> None:
        out = _probe_lines()
        self.assertTrue(out.get("H host"), "empty probe output")


class PixelNegative(unittest.TestCase):
    """Refusal paths (cases generated below)."""

    def test_unsupported_platforms_refuse(self) -> None:
        out = _probe_lines()
        self.assertTrue(
            out.get("C[Windows 11][__hscore_o_nonblock]", "")
            .startswith("REFUSED"))
        self.assertTrue(
            out.get("C[SunOS][O_CREAT]", "").startswith("REFUSED"))


def _register_generated() -> None:
    """One test method per golden cell: symbol x OS x spelling, and more."""
    index = 0

    def add(cls: type, name: str, fn) -> None:  # noqa: ANN001
        fn.__name__ = name
        setattr(cls, name, fn)

    for suffix, short, darwin, linux in INTEGER_ROWS:
        for os_name, want in (("Mac OS X", darwin), ("Linux", linux)):
            for spelling in ("__hscore_" + suffix, short):
                key = "C[%s][%s]" % (os_name, spelling)
                want_s = str(want)

                def test(self: unittest.TestCase, key: str = key,
                         want_s: str = want_s) -> None:
                    self.assertEqual(_probe_lines().get(key), want_s)

                index += 1
                add(PixelPositive, "test_pos_golden_%03d" % index, test)

    for suffix, short in PREDICATE_ROWS:
        for os_name, spelling in (("Mac OS X", "__hscore_" + suffix),
                                  ("Linux", short)):
            key = "C[%s][%s]" % (os_name, spelling)

            def test(self: unittest.TestCase, key: str = key) -> None:
                got = _probe_lines().get(key, "")
                self.assertTrue(got.startswith("REFUSED"),
                                "%s admitted with %r" % (key, got))
                self.assertIn("IllegalArgumentException", got)

            index += 1
            add(PixelNegative, "test_neg_predicate_%03d" % index, test)

    for helper, mode in MODE_ROWS:
        for extra, want in (("", "true"), ("|0644", "true")):
            key = "P %s %d" % (helper, mode | (0o644 if extra else 0))

            def test(self: unittest.TestCase, key: str = key,
                     want: str = want) -> None:
                self.assertEqual(_probe_lines().get(key), want)

            index += 1
            add(PixelPositive, "test_pos_predicate_%03d" % index, test)
        other = MODE_ROWS[(MODE_ROWS.index((helper, mode)) + 3)
                          % len(MODE_ROWS)][1]
        key = "P %s %d" % (helper, other)

        def test_neg(self: unittest.TestCase, key: str = key,
                     helper: str = helper) -> None:
            self.assertEqual(_probe_lines().get(key), "false",
                             "%s misclassified foreign mode" % helper)

        index += 1
        add(PixelNegative, "test_neg_predicate_%03d" % index, test_neg)

    for bogus_index, _ in enumerate(UNKNOWN_SYMBOLS):
        key = "C[Linux][%s]" % UNKNOWN_SYMBOLS[bogus_index]

        def test(self: unittest.TestCase, key: str = key) -> None:
            got = _probe_lines().get(key, "")
            self.assertTrue(got.startswith("REFUSED"),
                            "admitted unknown symbol %r" % key)

        index += 1
        add(PixelNegative, "test_neg_unknown_%03d" % index, test)

    for probe_os, want_table in OS_STRINGS:
        key = "O[%s]" % probe_os

        def test(self: unittest.TestCase, key: str = key,
                 want_table: str = want_table) -> None:
            want = "%s,%s" % (str(want_table == "darwin").lower(),
                              str(want_table == "linux").lower())
            self.assertEqual(_probe_lines().get(key), want)

        index += 1
        add(PixelPositive, "test_pos_osclass_%03d" % index, test)

    field_goldens: tuple[tuple[str, str], ...] = (
        ("F O_RDONLY", "0"),
        ("F O_WRONLY", "1"),
        ("F O_RDWR", "2"),
        ("F O_BINARY", "0"),
        ("F F_GETFD", "1"),
        ("F F_SETFD", "2"),
        ("F F_GETFL", "3"),
        ("F F_SETFL", "4"),
        ("F FD_CLOEXEC", "1"),
        ("F S_IFMT", str(0o170000)),
        ("F S_IFREG", str(0o100000)),
        ("F S_IFDIR", str(0o040000)),
        ("F S_IFIFO", str(0o010000)),
        ("F S_IFCHR", str(0o020000)),
        ("F S_IFBLK", str(0o060000)),
        ("F S_IFSOCK", str(0o140000)),
        ("F S_IFLNK", str(0o120000)),
    )
    for field_key, want_s in field_goldens:
        def test(self: unittest.TestCase, field_key: str = field_key,
                 want_s: str = want_s) -> None:
            self.assertEqual(_probe_lines().get(field_key), want_s)

        index += 1
        add(PixelPositive, "test_pos_field_%03d" % index, test)

    for null_key in ("C[null][__hscore_o_nonblock]", "C[Linux][null]"):
        def test(self: unittest.TestCase,
                 null_key: str = null_key) -> None:
            got = _probe_lines().get(null_key, "")
            self.assertTrue(got.startswith("REFUSED"),
                            "%s admitted null input" % null_key)

        index += 1
        add(PixelNegative, "test_neg_null_%03d" % index, test)


_register_generated()


if __name__ == "__main__":
    unittest.main()
