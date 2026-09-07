# SPDX-License-Identifier: Apache-2.0
"""R1.6 instrument 3 of A-prime: the argument surface, read from the PARSER.

Instruments 1 and 2 pin what the tool emits and what it loads under DEFAULT
options. Their stated bound is the residual this closes: an encoding reachable
only under an argument those tests do not supply -- `jstg hash --wire`, the
shape a reviewer demonstrated surviving both syntactic and surface guards.

Two design choices, each answering a defect this project has already paid for:

* **Read `sub.choices` and `_actions`, not `--help` text.** `test_cli_surface`
  scrapes the help output, and a reviewer showed a `metavar=` on
  `add_subparsers` hides a subcommand from that scrape while leaving it fully
  callable. The parser is the thing that decides what runs; the help text is a
  rendering of it. Ask the decider.
* **Pin positionals too.** A second encoding can hide behind an extra
  positional as easily as behind a flag.

Bound: this observes the argument surface, not behaviour under it. A codec
reachable through an ALREADY-PINNED option is outside this test and inside
instrument 1's, provided the option is one instrument 1 exercises -- which for
`fuzz --seed`/`--cases` it is not. That residual is stated here rather than
implied, and is the honest remaining gap in the A-prime set.
"""
from __future__ import annotations

import argparse
import importlib.util
import pathlib
import sys
import unittest

HERE = pathlib.Path(__file__).resolve().parent
CLI = HERE / "cli.py"

#: The complete argument surface. Adding a flag or a positional to any
#: subcommand is a deliberate line in this diff.
PINNED_SURFACE = {
    "canonicalize":      {"options": ["--help", "-h"], "positionals": ["file"]},
    "diff":              {"options": ["--help", "-h"], "positionals": ["a", "b"]},
    "feature-inventory": {"options": ["--help", "-h"], "positionals": ["file"]},
    "fuzz":              {"options": ["--cases", "--help", "--seed", "-h"],
                          "positionals": ["file"]},
    "hash":              {"options": ["--help", "-h"], "positionals": ["file"]},
    "pretty":            {"options": ["--help", "-h"], "positionals": ["file"]},
    "validate":          {"options": ["--help", "-h"], "positionals": ["file"]},
}


class _Captured(Exception):
    """Raised from a patched parse_args once the parser is fully built."""


def _live_surface() -> dict:
    """Build cli.py's parser and read its real subcommand/argument tables."""
    captured: dict = {}
    real = argparse.ArgumentParser.parse_args

    def _capture(self, *a, **k):
        captured["parser"] = self
        raise _Captured

    argparse.ArgumentParser.parse_args = _capture  # type: ignore[assignment]
    try:
        spec = importlib.util.spec_from_file_location("_jstg_cli_probe", CLI)
        assert spec and spec.loader
        mod = importlib.util.module_from_spec(spec)
        sys.modules["_jstg_cli_probe"] = mod
        old_path = list(sys.path)
        sys.path.insert(0, str(HERE))
        try:
            spec.loader.exec_module(mod)
            try:
                mod.main([])
            except _Captured:
                pass
        finally:
            sys.path[:] = old_path
            sys.modules.pop("_jstg_cli_probe", None)
    finally:
        argparse.ArgumentParser.parse_args = real  # type: ignore[assignment]

    parser = captured.get("parser")
    if parser is None:
        raise AssertionError(
            "never captured cli.py's parser; this test cannot report a clean "
            "surface it did not observe")

    out = {}
    for action in parser._actions:
        if isinstance(action, argparse._SubParsersAction):
            for name, sub in action.choices.items():
                out[name] = {
                    "options": sorted({s for act in sub._actions
                                       for s in act.option_strings}),
                    "positionals": [act.dest for act in sub._actions
                                    if not act.option_strings],
                }
    return out


class CliArgumentSurfaceTests(unittest.TestCase):
    def setUp(self) -> None:
        self.live = _live_surface()

    def test_the_probe_actually_read_a_parser(self) -> None:
        """Control. An empty read would make every comparison below vacuous."""
        self.assertGreaterEqual(
            len(self.live), 7,
            f"the probe found {len(self.live)} subcommands; it is not reading "
            "the parser it claims to read")

    def test_the_subcommand_set_matches_the_shipped_set(self) -> None:
        """Read from the parser, so a metavar= cannot hide a subcommand."""
        import test_cli_surface
        self.assertEqual(
            set(self.live), set(test_cli_surface.V1_SUBCOMMANDS),
            "the parser's subcommands and the pinned shipped set differ. Note "
            "this is read from sub.choices, so it sees a subcommand that a "
            "metavar= would hide from the --help scrape.")

    def test_no_subcommand_grew_an_ARGUMENT(self) -> None:
        """The instrument. A flag-reached codec needs a flag to reach it."""
        self.assertEqual(
            self.live, PINNED_SURFACE,
            "the argument surface changed. Every new option or positional is a "
            "new way to reach code that the default-invocation instruments "
            "never exercise. If it is legitimate, pin it here in the same "
            "commit that adds it.")


if __name__ == "__main__":
    unittest.main()
