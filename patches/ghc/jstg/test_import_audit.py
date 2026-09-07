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

# Adversarial round A-prime-1, F3. This used to read sys.modules AFTER
# runpy returned, in the same process the audited code controls, so one line
# -- sys.modules.pop(name) -- blinded it while its own control still passed
# because canonical.py was still loaded. An audit hook records each import AS
# IT HAPPENS; nothing the tool does afterwards can un-record it.
_seen = []

def _hook(event, args):
    if event == "import":
        _seen.append(("name", args[0]))
    elif event == "exec":
        # Round 18's H2: a codec in a NON-.py file loaded by
        # SourceFileLoader(...).load_module() raises NO "import" event, so a
        # name-only hook misses it entirely. It does raise "exec", carrying a
        # code object whose co_filename is the real source. Recording that
        # filename catches any load that ends in executing code from a file,
        # whatever machinery got it there.
        code = args[0] if args else None
        fn = getattr(code, "co_filename", None)
        if fn:
            _seen.append(("file", fn))
    elif event == "open":
        # AC10 round 19, HIGH 1. The golden's file check digests a temp
        # directory the process does not run in, so a write to CWD, /tmp or any
        # absolute path was invisible. This records every path opened for
        # WRITING, wherever it points -- the channel, not one directory.
        # AC10 round 20, HIGH 1. This read only the string `mode`, so
        # `os.open` -- which passes mode=None and carries write intent in the
        # integer FLAGS -- was invisible, and with it tempfile.mkstemp and
        # Path.touch, which both funnel through it. Both places are read now.
        import os as _os
        _W = (_os.O_WRONLY | _os.O_RDWR | _os.O_CREAT | _os.O_APPEND
              | _os.O_TRUNC)
        path, mode, flags = (tuple(args) + (None, None, None))[:3]
        if ((isinstance(mode, str) and any(c in mode for c in "wxa+"))
                or (isinstance(flags, int) and flags & _W)):
            _seen.append(("wrote", str(path)))

sys.addaudithook(_hook)

sys.argv = [str(cli)] + sys.argv[3:]
sys.path.insert(0, str(cli.parent))
try:
    runpy.run_path(str(cli), run_name="__main__")
except SystemExit:
    pass
except Exception as exc:
    print(json.dumps({"crash": f"{type(exc).__name__}: {exc}"}), file=sys.stderr)

# Resolve each imported NAME to a file via the loader's origin, recorded from
# the spec rather than from a __file__ the module can rewrite.
loaded = []
import importlib.util as _iu
for kind, name in dict.fromkeys(_seen):
    if kind == "wrote":
        continue
    if kind == "file":
        try:
            fp = pathlib.Path(name)
            if not fp.is_absolute():
                fp = (pathlib.Path.cwd() / fp)
            fp = fp.resolve()
        except (OSError, ValueError):
            continue
        if fp.is_relative_to(repo) and fp.is_file():
            loaded.append(fp.relative_to(repo).as_posix())
        continue
    mod = sys.modules.get(name)
    origin = None
    if mod is not None:
        spec = getattr(mod, "__spec__", None)
        origin = getattr(spec, "origin", None) or getattr(mod, "__file__", None)
    if origin is None:
        try:
            spec = _iu.find_spec(name)
            origin = getattr(spec, "origin", None) if spec else None
        except (ImportError, ValueError, AttributeError):
            origin = None
    # "built-in" and "frozen" are not paths; resolving them relative to the
    # cwd puts them inside the repo and makes every subcommand look dirty.
    if not origin or origin in ("built-in", "frozen") or not pathlib.Path(origin).is_absolute():
        continue
    try:
        p = pathlib.Path(origin).resolve()
    except (OSError, ValueError):
        continue
    if p.is_relative_to(repo):
        loaded.append(p.relative_to(repo).as_posix())
wrote = sorted({n for k, n in _seen if k == "wrote"})
print("WROTE " + json.dumps(wrote), file=sys.stderr)
print("AUDIT " + json.dumps(sorted(set(loaded))), file=sys.stderr)
'''


def _writes_for(cmd: str) -> list:
    """Every path the subcommand opened for writing, wherever it points."""
    _, err = _loads_for(cmd)
    line = [l for l in err.splitlines() if l.startswith("WROTE ")]
    if not line:
        raise AssertionError(f"no write list for {cmd!r}")
    return json.loads(line[-1][len("WROTE "):])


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

    def test_no_subcommand_OPENS_A_FILE_FOR_WRITING(self) -> None:
        """AC10 round 19, HIGH 1 — the file channel, closed at the channel.

        The golden's file check digests a temp directory the process does not
        run in, so a payload written to CWD, `/tmp`, `$HOME` or any absolute
        path was invisible. Writing a scratch or cache file is also the most
        plausible NON-adversarial slip of any evasion found so far, which under
        the threat model makes it HIGH rather than a bound.

        This observes the channel instead of one directory: every path opened
        for writing, wherever it points.

        Round 20 then showed "the channel" was one PRIMITIVE: only a string
        `mode` was read, so `os.open` -- and `tempfile.mkstemp` and
        `Path.touch`, which funnel through it -- passed unseen. Both the mode
        and the integer flags are read now.

        STATED BOUND, because an in-process audit hook cannot see it: a write
        performed by another process (`subprocess`), or by a C library that
        does not route through Python's io (`sqlite3`, `ctypes` on libc
        `fopen`), raises no `open` event here at all.
        """
        offenders = {}
        for cmd in sorted(INVOCATIONS):
            w = [p for p in _writes_for(cmd)
                 if "__pycache__" not in p and not p.endswith(".pyc")]
            if w:
                offenders[cmd] = w
        self.assertEqual(
            offenders, {},
            "these subcommands opened a file for writing:\n"
            + json.dumps(offenders, indent=2)
            + "\nA shipped subcommand that writes is emitting on a channel no "
              "byte-golden can see. If the write is legitimate, it belongs in "
              "this test as a deliberate exception.")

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
