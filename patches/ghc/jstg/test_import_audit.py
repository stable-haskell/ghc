# SPDX-License-Identifier: Apache-2.0
"""R1.6 instrument 2 of A-prime: what the shipped tool actually LOADS.

Rounds 11-18 were a losing game against spelling. Each round extended a
syntactic enumeration and the next round wrote around it: a zip on `sys.path`,
a `.so` extension module, `SourceFileLoader` on a non-`.py` name, a tracked
directory symlink `Path.rglob` does not descend, a `test_`-named module the
scan exempts. `test_single_model.py` answers these by enumerating names and
locations, so reading it tells an adversary what to spell differently.

This asks a different question, and it is the question those evasions cannot
dodge: **every one of them must be IMPORTED to do anything.** A codec in a zip
that is never loaded computes nothing. So instead of enumerating where code may
live, run each shipped subcommand and record every module it actually loads
from inside the repository.

The bound is not extensible by reading this file. Its bound is input coverage --
the frozen bundle and default options -- which is a stated, finite thing, not an
adversary's imagination. That is the property the Fable review of decision 11
identified as materially changing R1.6's picture, and the reason it is worth
having alongside the syntactic scans rather than instead of them.

What it does NOT do: decide R1.6. A second model reachable only under inputs
this test does not supply is outside its bound, and that bound is stated here
rather than implied.
"""
from __future__ import annotations

import json
import pathlib
import subprocess
import sys
import unittest

HERE = pathlib.Path(__file__).resolve().parent
# patches/ghc/jstg -> parents[2] is the repo root. Review 983 H4 was exactly
# this off-by-one in scripts/supervise_nix_realization.py, and I reproduced it
# here within the hour; the assertion below is what caught it, which is the
# argument for having a vacuity control at all.
ROOT = HERE.parents[2]
CLI = HERE / "cli.py"
BUNDLE = HERE.parents[0] / "corpus/observed/bundle.txt"

#: Repo-local modules the shipped tool is permitted to load. A subset of
#: test_single_model.ADAPTER_MODULES, pinned here in the terms this test
#: observes: a path relative to the repository root.
PERMITTED_LOADS = frozenset({
    "patches/ghc/jstg/canonical.py",
    "patches/ghc/jstg/cli.py",
    "patches/ghc/jstg/features.py",
    "patches/ghc/jstg/schema.py",
    "patches/ghc/jstg/validate.py",
    "patches/ghc/jstg/view.py",
})

#: Each shipped subcommand and the arguments it needs. `diff` takes two.
INVOCATIONS = {
    "validate": [str(BUNDLE)],
    "pretty": [str(BUNDLE)],
    "canonicalize": [str(BUNDLE)],
    "hash": [str(BUNDLE)],
    "feature-inventory": [str(BUNDLE)],
    "fuzz": [str(BUNDLE)],
    "diff": [str(BUNDLE), str(BUNDLE)],
}

_RUNNER = '''
import json, runpy, sys, pathlib
repo = pathlib.Path(sys.argv[1]).resolve()
cli = pathlib.Path(sys.argv[2]).resolve()
sys.argv = [str(cli)] + sys.argv[3:]
sys.path.insert(0, str(cli.parent))
try:
    runpy.run_path(str(cli), run_name="__main__")
except SystemExit:
    pass
except Exception as exc:
    print(json.dumps({"crash": f"{type(exc).__name__}: {exc}"}), file=sys.stderr)
loaded = []
for _n, _m in list(sys.modules.items()):
    _f = getattr(_m, "__file__", None)
    if not _f:
        continue
    try:
        _p = pathlib.Path(_f).resolve()
    except (OSError, ValueError):
        continue
    if _p.is_relative_to(repo):
        loaded.append(_p.relative_to(repo).as_posix())
print("AUDIT " + json.dumps(sorted(set(loaded))), file=sys.stderr)
'''


def _loads_for(cmd: str) -> tuple[list[str], str]:
    """Return (repo-local modules loaded, stderr) for one subcommand."""
    proc = subprocess.run(
        [sys.executable, "-c", _RUNNER, str(ROOT), str(CLI), cmd,
         *INVOCATIONS[cmd]],
        capture_output=True, text=True, timeout=120)
    line = [l for l in proc.stderr.splitlines() if l.startswith("AUDIT ")]
    if not line:
        raise AssertionError(
            f"the audit runner produced no module list for {cmd!r}; it cannot "
            f"report a clean result it never observed. stderr:\n{proc.stderr}")
    return json.loads(line[-1][len("AUDIT "):]), proc.stderr


class ImportAuditTests(unittest.TestCase):
    def test_the_audit_observes_something(self) -> None:
        """Control. A runner that loaded nothing would pass every assertion."""
        loaded, _ = _loads_for("validate")
        self.assertIn(
            "patches/ghc/jstg/canonical.py", loaded,
            "the audit did not observe the parser the tool cannot run without; "
            "it is not watching what it claims to watch")

    def test_no_subcommand_loads_an_UNDECLARED_repo_module(self) -> None:
        """The instrument. Location and spelling are irrelevant here.

        A second encoding must be imported to run, whatever it is named and
        wherever it is stored, so it appears in this list.
        """
        offenders = {}
        for cmd in sorted(INVOCATIONS):
            loaded, _ = _loads_for(cmd)
            extra = sorted(set(loaded) - PERMITTED_LOADS)
            if extra:
                offenders[cmd] = extra
        self.assertEqual(
            offenders, {},
            "these subcommands loaded repo modules that are not declared:\n"
            + json.dumps(offenders, indent=2)
            + "\nA module the shipped tool loads is part of the shipped tool. "
              "Either it is legitimate and belongs in PERMITTED_LOADS as a "
              "deliberate line in a diff, or it is a second semantic model.")

    def test_every_shipped_subcommand_is_audited(self) -> None:
        """The set audited here must equal the set the tool ships."""
        import test_cli_surface
        self.assertEqual(
            set(INVOCATIONS), set(test_cli_surface.V1_SUBCOMMANDS),
            "the audited set and the shipped set have drifted; a subcommand "
            "that ships without being audited is unobserved")

    def test_no_subcommand_crashed_while_being_audited(self) -> None:
        """WA2's lesson: a crashed invocation is not a clean observation."""
        for cmd in sorted(INVOCATIONS):
            with self.subTest(cmd=cmd):
                _, err = _loads_for(cmd)
                self.assertNotIn(
                    '"crash"', err,
                    f"{cmd} raised while under audit, so its module list "
                    "describes a run that did not complete")


if __name__ == "__main__":
    unittest.main()
