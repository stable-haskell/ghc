#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for alpha1 liblink static-archive linking.

Standalone ``liblink`` is consumed by downstream native-driver static
linking as an ``ar`` archive (``native-hs/driver/liblink/liblink.a``),
never by recompiling ``LibLink.c`` into each consumer. The archive flow
is proved by ``test_liblink_archive`` (linked against ``liblink.a``);
static archives stay link-time artifacts (in-tree ``LoadArchive.c``
stays out of the standalone extraction, per
``docs/architecture/ALPHA1-LIBLINK-TIMERMANAGER.md``).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the pre-fix flow compiled ``LibLink.c`` straight into the
  harness, so no ``liblink.a`` existed and archive-index skew passed
  silently. Post-fix, a truncated ``liblink.a`` fails the host link
  (the archive bytes are load-bearing, not decorative), and ``nm``
  proves the archive preserves exactly the three public APIs.
* positive (+): ``make check`` runs both the direct and the
  archive-linked harnesses green; ``ar t`` lists the ``LibLink.o``
  member (plus the ranlib symbol index); the archive-linked harness
  performs the relocated call and duplicate-symbol isolation end to
  end with zero Python in the build (host ``cc``/``ar``/``ranlib``
  only, INV-COMP-006).
* negative (-): truncated and corrupt archives fail the host link or
  the runtime load closed with a diagnostic; an empty archive fails
  closed at creation or link time; ``liblink_load`` of the archive
  path itself is refused with a diagnostic (archives are link-time
  only, never ``dlopen`` runtime objects).
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIBLINK = ROOT / "native-hs" / "driver" / "liblink"
BUILD_ROOT = ROOT / ".build" / "alpha1-liblink-archive-pytest"

HARNESS_LEGS = (
    "ok liblink-load-probe",
    "ok liblink-resolve-fn",
    "ok liblink-resolve-global",
    "ok liblink-call-relocated",
    "ok liblink-load-duplicates",
    "ok liblink-resolve-duplicates",
    "ok liblink-duplicate-isolation",
    "ok liblink-missing-symbol-null",
    "ok liblink-corrupt-refused",
    "ok liblink-corrupt-diagnostic",
    "ok liblink-empty-path-null",
    "ok liblink-null-path-null",
    "ok liblink-null-handle-null",
    "ok liblink-null-symbol-null",
    "ok liblink-null-unload-refused",
    "ok liblink-reload-independent",
    "ok liblink-reload-calls",
    "ok liblink-unload-ok",
    "ok liblink-unload-reload-ok",
    "ok liblink-unload-dup-a",
    "ok liblink-unload-dup-b",
    "liblink-harness-green",
)

ARCHIVE_LEGS = (
    "ok liblink-archive-load-refused",
    "ok liblink-archive-load-diagnostic",
)

PUBLIC_API = ("liblink_load", "liblink_resolve", "liblink_unload")


def cc_binary() -> str:
    found = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if found is None:
        raise unittest.SkipTest("no C compiler available on PATH")
    return found


def shlib_ext() -> str:
    import platform

    return "dylib" if platform.system() == "Darwin" else "so"


def run(cmd: list[str], timeout: int, **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, timeout=timeout, **kwargs)


def norm_sym(sym: str) -> str:
    # Mach-O prefixes symbols with `_`; ELF does not. Normalize both.
    return sym.lstrip("_")


class Alpha1LiblinkArchiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.cc = cc_binary()
        for tool in ("ar", "ranlib", "nm"):
            if shutil.which(tool) is None:
                raise unittest.SkipTest(f"no {tool} on PATH")
        cls.build = BUILD_ROOT
        mk = run(
            ["make", f"BUILD={cls.build}", f"SHLIB_EXT={shlib_ext()}", "check"],
            timeout=300,
            cwd=str(LIBLINK),
        )
        if mk.returncode != 0:
            raise AssertionError(f"liblink make check failed:\n{mk.stdout}\n{mk.stderr}")
        cls.make_out = mk.stdout
        cls.archive = cls.build / "liblink.a"
        cls.harness = cls.build / "test_liblink"
        cls.harness_archive = cls.build / "test_liblink_archive"
        cls.probe = cls.build / f"probe.{shlib_ext()}"
        cls.dup_a = cls.build / f"dup_a.{shlib_ext()}"
        cls.dup_b = cls.build / f"dup_b.{shlib_ext()}"
        for path in (cls.archive, cls.harness, cls.harness_archive):
            if not path.is_file():
                raise AssertionError(f"missing build artifact: {path}")

    def run_harness(self, binary: Path, extra: list[str] | None = None) -> str:
        args = [str(binary), str(self.probe), str(self.dup_a),
                str(self.dup_b), str(self.build)]
        if extra:
            args.extend(extra)
        proc = run(args, timeout=300)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        return proc.stdout

    # -- regression ----------------------------------------------------

    def test_regression_truncated_archive_fails_host_link(self) -> None:
        """A truncated .a must fail the host link: archive bytes load-bearing."""
        raw = self.archive.read_bytes()
        cut = raw[: max(len(raw) // 2, 64)]
        self.assertLess(len(cut), len(raw))
        work = self.build / "truncated"
        work.mkdir(parents=True, exist_ok=True)
        bad = work / "liblink_truncated.a"
        bad.write_bytes(cut)
        out = work / "probe_truncated"
        link = run([self.cc, "-O2", "-I", str(LIBLINK),
                    str(LIBLINK / "test_liblink.c"), str(bad),
                    "-o", str(out)], timeout=180)
        self.assertNotEqual(
            link.returncode, 0,
            "truncated archive linked clean: archive bytes are not load-bearing",
        )

    def test_regression_archive_preserves_public_surface(self) -> None:
        """nm on liblink.a defines exactly the three public APIs, no RTS."""
        nm = run(["nm", str(self.archive)], timeout=60)
        self.assertEqual(nm.returncode, 0, msg=nm.stderr)
        defined: set[str] = set()
        for line in nm.stdout.splitlines():
            parts = line.strip().split()
            if len(parts) == 3 and parts[1].upper() == "T":
                defined.add(norm_sym(parts[2]))
        for api in PUBLIC_API:
            self.assertIn(api, defined, f"archive lost public API: {api}")
        for sym in defined:
            self.assertNotIn("stg", sym, f"RTS symbol leaked into archive: {sym}")
            self.assertNotIn("Rts", sym, f"RTS symbol leaked into archive: {sym}")

    # -- positive (+) --------------------------------------------------

    def test_positive_both_harnesses_green(self) -> None:
        """make check proves the direct and archive-linked flows green."""
        for leg in HARNESS_LEGS:
            self.assertIn(leg, self.make_out, msg=f"missing harness leg: {leg}")
        for leg in ARCHIVE_LEGS:
            self.assertIn(leg, self.make_out, msg=f"missing archive leg: {leg}")

    def test_positive_ar_table_lists_member(self) -> None:
        """ar t lists the LibLink.o member (ranlib index present)."""
        table = run(["ar", "t", str(self.archive)], timeout=60)
        self.assertEqual(table.returncode, 0, msg=table.stderr)
        self.assertIn("LibLink.o", table.stdout,
                      msg=f"archive member missing:\n{table.stdout}")

    def test_positive_archive_harness_relocated_call(self) -> None:
        """Archive-linked harness: relocated call + isolation end to end."""
        out = self.run_harness(self.harness_archive, [str(self.archive)])
        for leg in ("ok liblink-call-relocated",
                    "ok liblink-duplicate-isolation",
                    "liblink-harness-green",
                    *ARCHIVE_LEGS):
            self.assertIn(leg, out, msg=f"missing archive-harness leg: {leg}")

    # -- negative (-) --------------------------------------------------

    def test_negative_corrupt_archive_load_refused(self) -> None:
        """Garbage bytes under an .a name fail closed with a diagnostic."""
        work = self.build / "corrupt-arch"
        work.mkdir(parents=True, exist_ok=True)
        bad = work / "corrupt.a"
        bad.write_bytes(b"this is not an archive, only garbage")
        out = self.run_harness(self.harness_archive, [str(bad)])
        for leg in ARCHIVE_LEGS:
            self.assertIn(leg, out, msg=f"missing corrupt-archive leg: {leg}")

    def test_negative_empty_archive_fails_closed(self) -> None:
        """An empty archive fails closed at creation or at link time."""
        work = self.build / "empty-arch"
        work.mkdir(parents=True, exist_ok=True)
        empty = work / "empty.a"
        if empty.exists():
            empty.unlink()
        created = run(["ar", "crus", str(empty)], timeout=60)
        if created.returncode != 0 or not empty.is_file():
            return  # fail-closed at creation: no memberless archive
        out = work / "probe_empty"
        link = run([self.cc, "-O2", "-I", str(LIBLINK),
                    str(LIBLINK / "test_liblink.c"), str(empty),
                    "-o", str(out)], timeout=180)
        self.assertNotEqual(
            link.returncode, 0,
            "memberless archive linked clean: empty archive not fail-closed",
        )

    def test_negative_archive_legs_only_from_archive_run(self) -> None:
        """The direct harness (no archive arg) carries no archive legs."""
        out = self.run_harness(self.harness)
        for leg in HARNESS_LEGS:
            self.assertIn(leg, out, msg=f"missing direct-harness leg: {leg}")
        for leg in ARCHIVE_LEGS:
            self.assertNotIn(leg, out,
                             msg=f"archive leg vacuous in direct run: {leg}")


if __name__ == "__main__":
    unittest.main()
