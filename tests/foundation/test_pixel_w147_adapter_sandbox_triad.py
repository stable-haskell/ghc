"""Wave-1 sandbox/stage path-resolution triad (w147 adapter-sandbox).

P0 ``testsuite-pixel`` Wave-1 cluster (32 sandbox/stage path
resolution failures) root-caused to three ``--make`` shapes the
upstream driver emits on every compile and stock GHC 9.14 accepts
(verified against the pinned oracle):

* multi-unit response files (``--make -unit @<file>`` with relative
  paths such as ``@unitB`` and ``@t25139/u1``);
* multi-root builds (``--make`` with several ``.hs`` files, e.g. the
  ``dynamic_flags_002Many`` three-module shape);
* bare module roots over several source directories (``--make Main
  -isrc-exe -isrc-lib``, e.g. ``T13727a`` resolving ``src-lib/M1.hs``
  through ``-i``).

Before the fix the adapter refused ``-unit @<dir/file>`` values (the
unit-id grammar had no ``@``-relative-path lane, so ``t25139``-style
subdirectory lanes died with exit 2), and the installed wrapper
(``scripts/ghc_jvm.py`` ``executable_command``, i.e. the
``jvm-unknown-java25-ghc`` binary) refused every one of them:
``--make`` died as ``unrecognized arguments`` (``--`` never matched
the ``-m`` machine-flag prefix lane), ``-unit`` died the same way,
several distinct sources died as ``only one source file``, a bare
module top died as ``need one existing .hs file``, and the default
line's ``-no-user-package-db`` (forwarded by the adapter on every
compile) died as ``unrecognized arguments`` too.

After the fix the adapter forwards ``@``-relative-path ``-unit``
values (same component grammar as ``-working-dir``, never absolute,
traversal, blank, or dash-led input), and the wrapper runs a ``--make``
lane: ``-unit @<file>`` response files expand (GHC word splitting,
relative to the invocation directory) into one frontend session per
home unit; several distinct ``.hs`` roots ride as one union; bare
module words resolve through the invocation ``-i`` path while keeping
the caller spelling for diagnostics; a ``--make`` run without ``-o``
takes the compile-only lane (stock links only around a Main module,
and this lane never replays a native link step); and the driver's own
``-outputdir .`` is kept only when the caller carried an
``-outputdir`` shape, so subdirectory layouts render stock-identical
beside-sources object paths. Mode exclusivity is preserved:
``-c``/``-fno-link`` combined with ``--make``, and ``-unit`` without
``--make``, stay refused exactly as before -- no upstream shape
combines them.

Legs: (regression) the exact failing-first shapes fail on the
pre-change sources (pinned commit below, loaded via ``git show``)
and proceed past path resolution after the fix; (positive) the fixed
shapes resolve, expand, and render exactly as stock dictates;
(negative) malformed ``-unit`` values, missing/unreadable unit files,
unresolvable roots, and the preserved single-source/``-c`` refusals
all fail closed with exit 2.
"""

import argparse
import contextlib
import importlib.util
import io
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from scripts import ghc_jvm
from scripts import ghc_testsuite_compiler_adapter as adapter

# Pre-change sources: the commit this slice was cut from. The
# regression legs load the adapter/wrapper from this revision (via
# ``git show``, no checkout) and assert the exact failing-first
# refusals; the current tree must proceed past them.
_PRE_CHANGE_COMMIT = "1449f896a8650c7d565b8577223cf5229ec6f697"

_UPSTREAM_DEFAULTS = [
    "-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways",
    "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations",
    "-fshow-warning-groups", "-fdiagnostics-color=never",
    "-fno-diagnostics-show-caret", "-fprint-error-index-links=never",
    "-Werror=compat", "-dno-debug-output",
]


def _load_source_at_commit(rel_path, commit):
    """Load a pristine module copy from ``commit`` without checking out."""
    proc = subprocess.run(
        ["git", "show", f"{commit}:{rel_path}"],
        capture_output=True, check=True, cwd=Path(__file__).resolve().parents[2])
    module_name = "w147_pre_" + Path(rel_path).stem
    spec = importlib.util.spec_from_loader(module_name, loader=None)
    module = importlib.util.module_from_spec(spec)
    sys.modules[module_name] = module
    module.__dict__["__file__"] = rel_path
    module.__dict__["__name__"] = module_name
    exec(compile(proc.stdout.decode("utf-8"), rel_path, "exec"),
         module.__dict__)
    return module


class _FixtureLayout:
    """Minimal upstream-shaped trees (multi-unit, multi-root, multi-srcdir)."""

    def __init__(self, root):
        self.root = Path(root)

    def build(self):
        # Resolve once: macOS temp dirs live under a ``/var`` symlink
        # (``/private/var``), while path resolution canonicalizes --
        # compare resolved against resolved below.
        self.root = self.root.resolve()
        unit_dir = self.root / "mu"
        (unit_dir / "b").mkdir(parents=True)
        (unit_dir / "b" / "B.hs").write_text(
            "module B where\nb :: Int\nb = 1\n", encoding="utf-8")
        (unit_dir / "unitB").write_text(
            "-i -i./b B -this-unit-id b -this-package-name b\n",
            encoding="utf-8")
        many_dir = self.root / "many"
        many_dir.mkdir(parents=True)
        for mod in ("ManyFirst", "ManySecond", "ManyThird"):
            (many_dir / (mod + ".hs")).write_text(
                f"module {mod} where\nx = 'c'\n", encoding="utf-8")
        src_dir = self.root / "t"
        (src_dir / "src-exe").mkdir(parents=True)
        (src_dir / "src-lib").mkdir(parents=True)
        (src_dir / "src-exe" / "Main.hs").write_text(
            "module Main(main) where\nimport M1 ()\n"
            "main :: IO ()\nmain = return ()\n",
            encoding="utf-8")
        (src_dir / "src-lib" / "M1.hs").write_text(
            "module M1 where\n", encoding="utf-8")
        return self

    @property
    def mu(self):
        return self.root / "mu"

    @property
    def many(self):
        return self.root / "many"

    @property
    def t(self):
        return self.root / "t"


def _drive(argv, cwd):
    """Run the wrapper CLI in-process, capturing stdio (cwd-scoped).

    Always returns the integer exit code (``SystemExit`` from
    ``argparse`` usage errors is normalized the same way).
    """
    prev = os.getcwd()
    try:
        os.chdir(cwd)
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), \
                contextlib.redirect_stderr(err):
            try:
                rc = ghc_jvm.executable_command(list(argv), prog="X")
            except SystemExit as exc:
                rc = exc.code
        return rc, out.getvalue(), err.getvalue()
    finally:
        os.chdir(prev)


class W147RegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes fail pre-change.

    Every leg runs the pinned pre-change sources (``git show`` of the
    commit above) and asserts the recorded exit-2 refusal; the
    companion positive legs assert the current tree proceeds past
    path resolution (to install-tree discovery, rc 2 naming the
    missing tree -- no install exists in this checkout).
    """

    @classmethod
    def setUpClass(cls):
        cls.pre_adapter = _load_source_at_commit(
            "scripts/ghc_testsuite_compiler_adapter.py", _PRE_CHANGE_COMMIT)
        cls.pre_wrapper = _load_source_at_commit(
            "scripts/ghc_jvm.py", _PRE_CHANGE_COMMIT)

    def test_adapter_unit_subdir_path_refused_pre_change(self):
        with self.assertRaises(Exception) as ctx:
            self.pre_adapter.compile_arguments(
                ["--make", "-unit", "@t25139/u1", "-unit", "@t25139/u2",
                 "multipleHomeUnits_single2.hs", "-O0", "-v0"])
        self.assertIn("-unit", str(ctx.exception))

    def test_adapter_unit_subdir_path_rides_post_change(self):
        argv = adapter.compile_arguments(
            ["--make", "-unit", "@t25139/u1", "-unit", "@t25139/u2",
             "multipleHomeUnits_single2.hs", "-O0", "-v0"])
        got = [argv[i + 1] for i, tok in enumerate(argv)
               if tok == "-unit"]
        self.assertEqual(got, ["@t25139/u1", "@t25139/u2"])

    def test_wrapper_make_flag_refused_pre_change(self):
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            prev = os.getcwd()
            try:
                os.chdir(layout.many)
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    try:
                        self.pre_wrapper.executable_command(
                            ["--make", "ManyFirst", "ManySecond",
                             "ManyThird", "-O0", "-v0"], prog="X")
                    except SystemExit as exc:
                        self.assertEqual(exc.code, 2)
                self.assertIn("unrecognized arguments: --make",
                              err.getvalue())
            finally:
                os.chdir(prev)

    def test_wrapper_unit_pair_refused_pre_change(self):
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            prev = os.getcwd()
            try:
                os.chdir(layout.mu)
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    try:
                        self.pre_wrapper.executable_command(
                            ["--make", "-unit", "@unitB",
                             "multipleHomeUnits_single2.hs"],
                            prog="X")
                    except SystemExit as exc:
                        self.assertEqual(exc.code, 2)
                self.assertIn("unrecognized arguments", err.getvalue())
            finally:
                os.chdir(prev)

    def test_wrapper_bare_module_refused_pre_change(self):
        # Pre-change the bare module top dies too (behind the --make
        # refusal, which fires first): the point stands -- the shape
        # never reached the frontend.
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            prev = os.getcwd()
            try:
                os.chdir(layout.t)
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    try:
                        self.pre_wrapper.executable_command(
                            ["--make", "Main", "-isrc-exe", "-isrc-lib"],
                            prog="X")
                    except SystemExit as exc:
                        self.assertEqual(exc.code, 2)
                self.assertIn("unrecognized arguments", err.getvalue())
            finally:
                os.chdir(prev)

    def test_wrapper_default_line_package_db_refused_pre_change(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\nx = 1\n", encoding="utf-8")
            prev = os.getcwd()
            try:
                os.chdir(tmp)
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    try:
                        self.pre_wrapper.executable_command(
                            ["-no-user-package-db", str(src)], prog="X")
                    except SystemExit as exc:
                        self.assertEqual(exc.code, 2)
                self.assertIn("unrecognized arguments: -no-user-package-db",
                              err.getvalue())
            finally:
                os.chdir(prev)


class W147PositiveTest(unittest.TestCase):
    """Positive (+): the fixed shapes resolve and render like stock."""

    def test_adapter_unit_paths_ride(self):
        # Bare, dotted, and subdirectory response-file values ride as
        # verbatim pairs; the plain id lane is unchanged. (The adapter
        # emits its own canonical flag order, so pairs are asserted
        # adjacent, not positional.)
        for in_argv, values in (
                (["--make", "-unit", "@unitB",
                  "multipleHomeUnits_single2.hs"],
                 ["@unitB"]),
                (["--make", "-unit", "main", "-unit", "@u2",
                  "A.hs", "-O1"],
                 ["main", "@u2"]),
                (["--make", "-unit", "@t25139/u1", "-unit",
                  "@t25139/u2", "multipleHomeUnits_single2.hs",
                  "-O0", "-v0"],
                 ["@t25139/u1", "@t25139/u2"])):
            with self.subTest(in_argv=in_argv):
                argv = adapter.compile_arguments(in_argv)
                got = [argv[i + 1] for i, tok in enumerate(argv)
                       if tok == "-unit"]
                self.assertEqual(got, values)

    def test_make_flag_rides_to_frontend_extras(self):
        cleaned, extra, _verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["--make", "-unit", "@unitB", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["--make", "-unit", "@unitB"])

    def test_default_line_package_db_rides(self):
        _cleaned, extra, _verbose, err = \
            ghc_jvm.extract_frontend_passthrough(
                ["-no-user-package-db", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(extra, ["-no-user-package-db"])

    def test_unit_pair_split_and_expand(self):
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            units, rest, err = ghc_jvm._split_unit_pairs(
                ["--make", "-unit", "@unitB", "-fhide-source-paths"])
            self.assertIsNone(err)
            self.assertEqual(units, ["@unitB"])
            self.assertEqual(rest, ["--make", "-fhide-source-paths"])
            words, err = ghc_jvm._expand_unit_file("@unitB", layout.mu)
            self.assertIsNone(err)
            flags, targets = ghc_jvm._partition_unit_words(words)
            # Flag values never leak into targets.
            self.assertEqual(targets, ["B"])
            self.assertIn("-this-unit-id", flags)
            self.assertIn("b", flags)
            self.assertIn("-i./b", flags)

    def test_make_multi_root_resolution(self):
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            entry, path, extras, err = ghc_jvm._select_make_sources(
                ["ManyFirst", "ManySecond", "ManyThird"], layout.many,
                ["."], None)
            self.assertIsNone(err)
            self.assertEqual(entry, "ManyFirst")
            self.assertEqual(path, layout.many / "ManyFirst.hs")
            self.assertEqual(extras, ["ManySecond", "ManyThird"])

    def test_make_bare_module_resolves_via_include_dirs(self):
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            entry, path, extras, err = ghc_jvm._select_make_sources(
                ["Main", "M1"], layout.t, ["src-exe", "src-lib"], None)
            self.assertIsNone(err)
            self.assertEqual(entry, "Main")
            self.assertEqual(path, layout.t / "src-exe" / "Main.hs")
            self.assertEqual(extras, ["M1"])

    def test_make_shapes_reach_install_discovery(self):
        # End to end through ``executable_command`` on the three
        # failing-first shapes (with the upstream default line): every
        # leg must proceed past usage, source selection, and gating to
        # install-tree discovery (rc 2 naming the missing tree -- no
        # install exists in this checkout), never an exit-2 refusal.
        with tempfile.TemporaryDirectory() as tmp:
            layout = _FixtureLayout(tmp).build()
            cases = [
                (layout.mu,
                 ["--make", "-unit", "@unitB",
                  "multipleHomeUnits_single2.hs",
                  "-O0", *_UPSTREAM_DEFAULTS, "-fhide-source-paths"]),
                (layout.many,
                 ["--make", "ManyFirst", "ManySecond", "ManyThird",
                  "-O0", *_UPSTREAM_DEFAULTS, "-v0"]),
                (layout.t,
                 ["--make", "Main",
                  "-O0", *_UPSTREAM_DEFAULTS,
                  "-isrc-exe", "-isrc-lib", "-Wmissing-home-modules"]),
            ]
            for cwd, argv in cases:
                with self.subTest(cwd=cwd.name):
                    rc, _out, err = _drive(argv, cwd)
                    self.assertEqual(rc, 2)
                    self.assertIn("is missing", err)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertNotIn("only one source file", err)
                    self.assertNotIn("need one existing .hs file", err)

    def test_make_lane_decisions_match_stock(self):
        # The lane attributes ``executable_command`` derives for the
        # three shapes: multi-unit compiles each unit with its own
        # session (single-target sessions print stock's ``[1 of 1]``
        # via ``-v1`` unless the caller passed ``-v<n>``), multi-root
        # keeps the typed entry plus extras, bare modules keep the
        # caller spelling, and a ``--make`` run without ``-o`` takes
        # the compile-only lane (stock links only around Main, and
        # this lane never replays a native link step).
        seen = {}
        real_build = ghc_jvm.executable_build
        real_home = ghc_jvm.install_home
        real_discover = ghc_jvm.discover_executable_tools
        real_frontend_tools = ghc_jvm.read_frontend_tools
        real_java = ghc_jvm.resolve_java
        real_java25 = ghc_jvm.check_java25
        real_boot = ghc_jvm.load_bootlib_docs
        real_validator = ghc_jvm.validator_env
        real_procgroup = ghc_jvm.procgroup
        try:
            ghc_jvm.install_home = lambda h: Path("/nonexistent-home")
            ghc_jvm.discover_executable_tools = lambda home: (
                {"frontend": Path("/bin/fe"),
                 "frontend_tools": Path("/bin/ft"),
                 "bootlib_index": Path("/bin/bi")}, None)
            ghc_jvm.read_frontend_tools = lambda d: (None, None)
            ghc_jvm.resolve_java = lambda home: "/bin/java"
            ghc_jvm.check_java25 = lambda exe: None
            ghc_jvm.load_bootlib_docs = lambda idx: ([], None)
            ghc_jvm.validator_env = lambda tools: {}

            class _Probe:
                returncode = 0

            ghc_jvm.procgroup = type(
                "P", (), {"run": staticmethod(lambda *a, **k: _Probe())})

            def fake_build(args, tools, boot_docs, exe):
                seen["args"] = args
                raise StopIteration("build")

            ghc_jvm.executable_build = fake_build
            with tempfile.TemporaryDirectory() as tmp:
                layout = _FixtureLayout(tmp).build()
                cases = {
                    "mu": (layout.mu,
                           ["--make", "-unit", "@unitB",
                            "multipleHomeUnits_single2.hs",
                            "-O0", *_UPSTREAM_DEFAULTS,
                            "-fhide-source-paths"]),
                    "many": (layout.many,
                             ["--make", "ManyFirst", "ManySecond",
                              "ManyThird",
                              "-O0", *_UPSTREAM_DEFAULTS, "-v0"]),
                    "t13727a": (layout.t,
                                ["--make", "Main",
                                 "-O0", *_UPSTREAM_DEFAULTS,
                                 "-isrc-exe", "-isrc-lib",
                                 "-Wmissing-home-modules"]),
                }
                for name, (cwd, argv) in cases.items():
                    seen.clear()
                    with self.subTest(shape=name):
                        with self.assertRaises(StopIteration):
                            _drive(argv, cwd)
                        args = seen["args"]
                        self.assertTrue(args.compile_only)
                        self.assertFalse(args.explicit_output)
                # Multi-unit: one session, stock spelling and parents.
                seen.clear()
                with self.assertRaises(StopIteration):
                    _drive(["--make", "-unit", "@unitB",
                            "multipleHomeUnits_single2.hs"],
                           layout.mu)
                args = seen["args"]
                self.assertIsNone(args.source)
                self.assertEqual(len(args.frontend_sessions), 1)
                session = args.frontend_sessions[0]
                self.assertEqual(session["targets"], ["B"])
                self.assertIn("-this-unit-id", session["flags"])
                self.assertEqual(session["parents"],
                                 [str(layout.mu / "b")])
                self.assertTrue(session["v1"])
                self.assertIsNone(args.frontend_outputdir)
                # Multi-root: typed entry plus extras.
                seen.clear()
                with self.assertRaises(StopIteration):
                    _drive(["--make", "ManyFirst", "ManySecond",
                            "ManyThird", "-v0"], layout.many)
                args = seen["args"]
                self.assertEqual(args.source, "ManyFirst")
                self.assertEqual(args.extra_source_spellings,
                                 ["ManySecond", "ManyThird"])
                # Bare module: caller spelling kept, resolved locally.
                seen.clear()
                with self.assertRaises(StopIteration):
                    _drive(["--make", "Main",
                            "-isrc-exe", "-isrc-lib"], layout.t)
                args = seen["args"]
                self.assertEqual(args.source, "Main")
                self.assertEqual(args.extra_source_spellings, [])
        finally:
            ghc_jvm.executable_build = real_build
            ghc_jvm.install_home = real_home
            ghc_jvm.discover_executable_tools = real_discover
            ghc_jvm.read_frontend_tools = real_frontend_tools
            ghc_jvm.resolve_java = real_java
            ghc_jvm.check_java25 = real_java25
            ghc_jvm.load_bootlib_docs = real_boot
            ghc_jvm.validator_env = real_validator
            ghc_jvm.procgroup = real_procgroup

    def test_frontend_argv_renders_stock_identical(self):
        # The frontend argv for each lane: legacy invocations stay
        # byte-identical; make lanes omit ``-outputdir`` unless the
        # caller carried one (then it is forced after every caller
        # shape, so outputs stay confined); caller spellings travel
        # verbatim while ``-i`` parents are absolute.
        tools = {"frontend": Path("/bin/fe")}
        stage = Path("/tmp/stage")
        legacy = argparse.Namespace(
            opt="-O1", extra_frontend_args=["-w"], source="Foo.hs",
            extra_source_spellings=[])
        self.assertEqual(
            ghc_jvm.executable_frontend_argv(
                legacy, tools, Path("/x/Foo.hs"), stage),
            ["/bin/fe", "--jstg-out", "/tmp/stage/jstg", "-O1", "-w",
             "-no-link", "-outputdir", ".", "-i/x", "Foo.hs"])
        make = argparse.Namespace(
            opt="-O0",
            extra_frontend_args=["-isrc-exe", "-isrc-lib"],
            source="Main", extra_source_spellings=[],
            frontend_outputdir=None, frontend_verbosity_prefix=[],
            make_extra_include_dirs=[Path("/t/src-lib")])
        self.assertEqual(
            ghc_jvm.executable_frontend_argv(
                make, tools, Path("/t/src-exe/Main.hs"), stage),
            ["/bin/fe", "--jstg-out", "/tmp/stage/jstg", "-O0",
             "-isrc-exe", "-isrc-lib",
             "-no-link",
             "-i/t/src-exe", "-i/t/src-lib", "Main"])
        confined = argparse.Namespace(
            opt="-O0",
            extra_frontend_args=["-outputdir", "od"],
            source="M", extra_source_spellings=[],
            frontend_outputdir=".", frontend_verbosity_prefix=[],
            make_extra_include_dirs=[])
        argv = ghc_jvm.executable_frontend_argv(
            confined, tools, Path("/x/M.hs"), stage)
        owned = argv.index("-outputdir", argv.index("-no-link"))
        self.assertEqual(argv[owned + 1], ".")
        unit_argv = ghc_jvm._frontend_argv_for_session(
            tools, "-O0", ["-fhide-source-paths"],
            ["-i", "-i./b", "-this-unit-id", "b",
             "-this-package-name", "b"],
            ["B"], [Path("/mu/b")], None, ["-v1"], stage)
        self.assertEqual(
            unit_argv,
            ["/bin/fe", "--jstg-out", "/tmp/stage/jstg", "-O0",
             "-v1", "-fhide-source-paths",
             "-i", "-i./b", "-this-unit-id", "b",
             "-this-package-name", "b",
             "-no-link", "-i/mu/b", "B"])


class W147NegativeTest(unittest.TestCase):
    """Negative (-): malformed lanes fail closed with exit 2."""

    def test_adapter_unit_values_refuse(self):
        for value in ("@/abs", "@../esc", "@", "@a//b",
                      "-unit", "a b", "@a b"):
            with self.subTest(value=value):
                with self.assertRaises(Exception) as ctx:
                    adapter.compile_arguments(
                        ["--make", "-unit", value, "M.hs"])
                self.assertIn("-unit", str(ctx.exception))

    def test_wrapper_unit_without_make_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\n", encoding="utf-8")
            rc, _out, err = _drive(["-unit", "@u", str(src)], tmp)
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments: -unit", err)

    def test_wrapper_c_make_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\n", encoding="utf-8")
            rc, _out, err = _drive(["-c", "--make", str(src)], tmp)
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments: --make", err)

    def test_wrapper_unit_value_shapes_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\n", encoding="utf-8")
            # A trailing ``-unit`` rides lone and refuses with the
            # missing wording: no source may be glued on after it.
            rc, _out, err = _drive(["--make", "-unit"], tmp)
            self.assertEqual(rc, 2)
            self.assertIn("-unit needs one nonempty value", err)
            for argv, needle in (
                    (["--make", "-unit", "main"],
                     "needs a @file response-file value"),
                    (["--make", "-unit=@u"], "unrecognized arguments"),
                    (["--make", "-unit", "@/abs"], "needs a @file"),
                    (["--make", "-unit", "@../esc"], "needs a @file")):
                with self.subTest(argv=argv):
                    rc, _out, err = _drive([*argv, str(src)], tmp)
                    self.assertEqual(rc, 2)
                    self.assertIn(needle, err)

    def test_wrapper_missing_unit_file_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text("module M where\n", encoding="utf-8")
            rc, _out, err = _drive(
                ["--make", "-unit", "@nope", str(src)], tmp)
            self.assertEqual(rc, 2)
            self.assertIn("-unit response file is missing: nope", err)

    def test_wrapper_unresolvable_make_root_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            for spelling in ("Nope.hs", "Nope"):
                with self.subTest(spelling=spelling):
                    rc, _out, err = _drive(["--make", spelling], tmp)
                    self.assertEqual(rc, 2)
                    self.assertIn(
                        f"need one existing .hs file, got: {spelling}", err)

    def test_wrapper_plain_lane_single_source_preserved(self):
        # The historical contracts without ``--make`` are untouched:
        # two distinct files refuse, ``-c`` with two files refuses.
        with tempfile.TemporaryDirectory() as tmp:
            for name in ("A.hs", "B.hs"):
                (Path(tmp) / name).write_text(
                    "module A where\n" if name == "A.hs"
                    else "module B where\n", encoding="utf-8")
            for argv in (["A.hs", "B.hs"], ["-c", "A.hs", "B.hs"]):
                with self.subTest(argv=argv):
                    rc, _out, err = _drive(argv, tmp)
                    self.assertEqual(rc, 2)
                    self.assertIn(
                        "only one source file is supported, got: B.hs", err)


if __name__ == "__main__":
    unittest.main()
