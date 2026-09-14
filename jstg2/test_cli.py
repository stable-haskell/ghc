# SPDX-License-Identifier: Apache-2.0
"""The command line: python3 -m jstg2 DOC... and its exit statuses."""

import contextlib
import io
import pathlib
import subprocess
import sys
import tempfile
import unittest

ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from jstg2.__main__ import main  # noqa: E402

FIXTURES = ROOT / "jstg2" / "fixtures"
VALID = FIXTURES / "pos.C5Unar-O1.json"
REFUSED = FIXTURES / "V3.4.neg.merged-local-binders.json"


def run(*args):
    out, err = io.StringIO(), io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        status = main([str(a) for a in args])
    return status, out.getvalue(), err.getvalue()


class Cli(unittest.TestCase):
    def test_valid_documents_exit_0_silently(self):
        status, out, _ = run(VALID, FIXTURES / "pos.C4Rec-O0.json")
        self.assertEqual((status, out), (0, ""))

    def test_refused_document_exits_3_with_one_line_per_finding(self):
        status, out, _ = run(VALID, REFUSED)
        self.assertEqual(status, 3)
        lines = out.splitlines()
        self.assertTrue(lines)
        for line in lines:
            name, rule, path, message = line.split(": ", 3)
            self.assertEqual((name, rule), (str(REFUSED), "V3.4"))
            self.assertTrue(path.startswith("#/bindings/"), path)
            self.assertTrue(message)

    def test_usage_errors_exit_2(self):
        self.assertEqual(run()[0], 2)
        self.assertEqual(run("--bogus", VALID)[0], 2)

    def test_unreadable_document_exits_2_even_with_refusals(self):
        with tempfile.TemporaryDirectory() as tmp:
            missing = pathlib.Path(tmp) / "missing.json"
            status, _, err = run(REFUSED, missing)
        self.assertEqual(status, 2)
        self.assertIn("cannot read", err)

    def test_help_exits_0(self):
        status, out, _ = run("--help")
        self.assertEqual(status, 0)
        self.assertIn("usage:", out)

    def test_module_entry_point(self):
        base = [sys.executable, "-m", "jstg2"]
        valid = subprocess.run(base + [str(VALID)], cwd=ROOT, capture_output=True, timeout=120)
        refused = subprocess.run(base + [str(REFUSED)], cwd=ROOT, capture_output=True, timeout=120)
        self.assertEqual((valid.returncode, valid.stdout), (0, b""))
        self.assertEqual(refused.returncode, 3)
        self.assertIn(b": V3.4: ", refused.stdout)


if __name__ == "__main__":
    unittest.main()
