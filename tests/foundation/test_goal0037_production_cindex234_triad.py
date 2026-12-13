#!/usr/bin/env python3
"""cindex234: pinned-manifest refusals must happen at the descriptor.

Regression: every temporary-tree negative in cindex229 failed on the
writable, non-root temporary *parent* directory, so the manifest
stat/open and the opened-fd fstat were never reached.  Here a targeted
mock rewrites only st_uid (to 0) and st_mode write bits on stat/fstat
results, so a chmod-0444 temporary fixture reaches the real
os.open/os.read path of ``_read_pinned_manifest``.  Adversarial cases
change exactly one identity field (UID, type, mode, inode, size) on
the opened-fd fstat or the after-read stat and must refuse there with
the descriptor count unchanged.  The real store positive stays
mandatory in routed runs via ``GHC_JVM_TEST_C_INDEX`` (no hard-coded
path).
"""
import os, stat, sys, tempfile, types, unittest
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402

SIG23034, SIG22012 = "int64,int32,int16,int8->void", "void->void"
REAL_PINNED = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
PAYLOAD = b'{"version":1,"libraries":[]}\n-pinned-manifest-bytes-'


def fd_count() -> int:
    # listdir holds its own scan fd in both readings: comparable.
    return len(os.listdir("/dev/fd"))
def trusted(info):
    """Copy of a stat result with only ownership/write bits trusted."""
    return types.SimpleNamespace(
        st_mode=info.st_mode & ~0o222, st_uid=0, st_dev=info.st_dev,
        st_ino=info.st_ino, st_size=info.st_size)
def apply_overrides(info, overrides):
    for field, value in (overrides or {}).items():
        if isinstance(value, tuple):  # ("+", delta)
            setattr(info, field, getattr(info, field) + value[1])
        else:
            setattr(info, field, value)
    return info


class CIndex234Test(unittest.TestCase):
    def _fixture(self, td):
        m = Path(td) / "manifest.json"
        m.write_bytes(PAYLOAD)
        m.chmod(0o444)
        return m

    def _read(self, td, opened=None, after=None, trust=True):
        """Run real _read_pinned_manifest under the mock; returns
        (bytes-or-None, recorder).  Refusals return None."""
        rec = {"dir_fstats": 0, "manifest_fstats": 0, "stat_calls": 0}
        real_fstat, real_stat = os.fstat, os.stat

        def fake_fstat(fd):
            info = real_fstat(fd)
            if stat.S_ISDIR(info.st_mode):
                rec["dir_fstats"] += 1
                return trusted(info) if trust else info
            rec["manifest_fstats"] += 1
            return apply_overrides(trusted(info), opened) if trust else info

        def fake_stat(*args, **kwargs):
            info = real_stat(*args, **kwargs)
            rec["stat_calls"] += 1
            if not trust:
                return info
            # First manifest stat is `before`; the second is `after`.
            return trusted(info) if rec["stat_calls"] == 1 \
                else apply_overrides(trusted(info), after)

        before_fds = fd_count()
        try:
            with patch.object(os, "fstat", fake_fstat), \
                    patch.object(os, "stat", fake_stat):
                data = cc._read_pinned_manifest(Path(td))
        except cc.CheckedCError:
            self.assertEqual(fd_count(), before_fds)
            return None, rec
        self.assertEqual(fd_count(), before_fds)
        return data, rec

    def test_regression_temp_parent_refusal_never_reached_fstat(self):
        # Failing-first shape of cindex229: with a pass-through
        # recorder the temp tree refuses on the parent directory and
        # the manifest is never stat'ed, opened or fstat'ed.
        with tempfile.TemporaryDirectory() as td:
            self._fixture(td)
            data, rec = self._read(td, trust=False)
            self.assertIsNone(data)
            self.assertEqual(
                (rec["dir_fstats"], rec["manifest_fstats"], rec["stat_calls"]),
                (1, 0, 0))

    def test_positive_trusted_temp_fixture_reaches_real_read(self):
        with tempfile.TemporaryDirectory() as td:
            self._fixture(td)
            data, rec = self._read(td)
            self.assertEqual(data, PAYLOAD)
            self.assertEqual(
                (rec["dir_fstats"], rec["manifest_fstats"], rec["stat_calls"]),
                (1, 1, 2))

    def test_negative_opened_and_after_identity_changes_refused_at_fd(self):
        fifo = stat.S_IFIFO | 0o444
        writable = stat.S_IFREG | 0o644
        cases = [  # (label, opened-fstat overrides, after-stat overrides)
            ("opened-uid", {"st_uid": 501}, None),
            ("opened-type", {"st_mode": fifo}, None),
            ("opened-writable", {"st_mode": writable}, None),
            ("opened-inode", {"st_ino": ("+", 1)}, None),
            ("opened-size-oversize", {"st_size": cc.MAX_INDEX_BYTES + 1}, None),
            ("opened-size-mismatch", {"st_size": ("+", 1)}, None),
            ("after-uid", None, {"st_uid": 501}),
            ("after-type", None, {"st_mode": fifo}),
            ("after-inode", None, {"st_ino": ("+", 1)}),
            ("after-size", None, {"st_size": ("+", 1)}),
        ]
        for label, opened, after in cases:
            with self.subTest(case=label), \
                    tempfile.TemporaryDirectory() as td:
                self._fixture(td)
                data, rec = self._read(td, opened=opened, after=after)
                self.assertIsNone(data, label)
                # Refusal came after the manifest fd was opened and
                # fstat'ed; after-stage cases also re-stat'ed.
                self.assertEqual(rec["manifest_fstats"], 1, label)
                self.assertEqual(rec["stat_calls"], 2 if after else 1, label)

    @unittest.skipUnless(REAL_PINNED, "requires real pinned manifest")
    def test_positive_real_pinned_manifest_loads(self):
        loaded = cc.load_index(REAL_PINNED)
        self.assertEqual([r["symbols"] for r in loaded],
                         [{"t_printf": SIG23034}, {"test": SIG22012}])
        self.assertEqual(
            cc._read_pinned_manifest(Path(REAL_PINNED).parent),
            Path(REAL_PINNED).read_bytes())


if __name__ == "__main__":
    unittest.main()
