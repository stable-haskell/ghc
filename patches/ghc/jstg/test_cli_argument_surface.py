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
import ast
import importlib.util
import pathlib
import subprocess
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


    def test_ARGPARSE_is_the_sole_dispatcher(self) -> None:
        """Adversarial round A′-1, F2. The parser is not automatically the decider.

        A reviewer had `main()` read `sys.argv` and dispatch BEFORE
        `argparse.ArgumentParser` was constructed, producing a working
        `jstg hash --wire` while the parser honestly held seven subcommands and
        no `--wire`. This test asked the parser and the parser answered
        truthfully, so it passed. Reading the surface is only meaningful if the
        surface is what decides.
        """
        tree = ast.parse(CLI.read_text(encoding="utf-8"))
        main = next((n for n in tree.body
                     if isinstance(n, ast.FunctionDef) and n.name == "main"), None)
        self.assertIsNotNone(main, "cli.py defines no main()")
        assert main is not None

        parse_line = None
        for node in ast.walk(main):
            if (isinstance(node, ast.Call)
                    and isinstance(node.func, ast.Attribute)
                    and node.func.attr == "parse_args"):
                parse_line = node.lineno if parse_line is None else min(parse_line, node.lineno)
        self.assertIsNotNone(
            parse_line, "main() never calls parse_args; nothing pins dispatch")
        assert parse_line is not None

        early_returns = [n.lineno for n in ast.walk(main)
                         if isinstance(n, ast.Return) and n.lineno < parse_line]
        self.assertEqual(
            early_returns, [],
            f"main() returns at line(s) {early_returns} BEFORE parse_args at "
            f"line {parse_line}. A command dispatched there never reaches the "
            "parser, so pinning the parser's surface says nothing about it.")

        # AC10 round 19, HIGH 2. This used to walk only main()'s subtree, so
        # factoring the pre-argparse dispatch into a HELPER that reads sys.argv
        # there defeated it: main referenced only its own `argv` parameter.
        # cli.py has no legitimate use of sys.argv at all -- argparse reads it
        # internally when argv is None -- so the invariant is module-wide, and
        # a helper has nowhere left to stand.
        # AC10 round 20, HIGH 2. Banning the attribute name "argv" caught
        # sys.argv and nothing else: `sys.orig_argv` is a different attribute,
        # and `getattr(sys, "ar" + "gv")` is no Attribute node at all. Both
        # were demonstrated dispatching a hidden subcommand before argparse.
        # The ban now covers every attribute whose name contains "argv", and
        # any getattr() on the sys module regardless of how its name is built.
        argv_reads = [n.lineno for n in ast.walk(tree)
                      if isinstance(n, ast.Attribute) and "argv" in n.attr]
        self.assertEqual(
            argv_reads, [],
            f"cli.py reads an argv-like attribute at line(s) {argv_reads}. "
            "argparse reads the command line on its own; any other read is a "
            "dispatch path that does not go through the parser, so pinning "
            "the parser's surface would say nothing about it.")

        getattrs = [n.lineno for n in ast.walk(tree)
                    if isinstance(n, ast.Call)
                    and isinstance(n.func, ast.Name) and n.func.id == "getattr"
                    and n.args and isinstance(n.args[0], ast.Name)
                    and n.args[0].id == "sys"]
        self.assertEqual(
            getattrs, [],
            f"cli.py calls getattr() on the sys module at line(s) {getattrs}. "
            "A computed attribute name defeats a static ban on the name "
            "itself, so reaching the command line that way is barred outright.")

    def test_an_UNKNOWN_token_is_refused_BY_ARGPARSE(self) -> None:
        """The runtime half of F2: a token off the surface must not work."""
        # Round 19, HIGH 2: probing four names is an enumerated set. A wider,
        # structured sweep costs nothing and does not depend on guessing the
        # attacker's vocabulary.
        tokens = ("wire", "unwire", "dump", "encode", "brine", "pack",
                  "emit", "serialize", "export", "x", "wire2", "Wire",
                  "--wire", "-w")
        for token in tokens:
            with self.subTest(token=token):
                p = subprocess.run(
                    [sys.executable, str(CLI), token, str(HERE.parents[0] /
                     "corpus/observed/bundle.txt")],
                    capture_output=True, text=True, timeout=120)
                self.assertEqual(
                    p.returncode, 2,
                    f"`jstg {token} …` did not fail with argparse's usage "
                    f"error; it returned {p.returncode}. A token that is not on "
                    "the pinned surface must not be dispatchable.")
                self.assertIn(
                    "invalid choice", p.stderr,
                    f"`jstg {token} …` failed, but not with argparse's "
                    "invalid-choice error, so something other than the parser "
                    "handled it")


if __name__ == "__main__":
    unittest.main()
