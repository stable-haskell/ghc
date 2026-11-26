# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-9-4A.

Defect: the matrix runner's JVM branch leaked ``hc``-named
non-Haskell compilation units (testlib ``c_src``: ``.c``/``.s``/
``.S``/``.cmm``/``.o``/``.a``) into the single-source wrapper argv
as extra positionals, contradicting its own documented ``never C
inputs`` contract. The drivers (``scripts/ghc_jvm.py``
``executable_command``, ``SourceDriver.run``) then failed closed
with exit 2 (``only one source file is supported`` / ``unrecognized
arguments``) where GHC compiles the same inputs with gcc (exit 0).

Triage over ``docs/reports/testsuite-pixel-normal.json`` (``optasm``
and ``normal``: ``stock-ghc-oracle`` PASS against ``jvm-temurin``
FAIL/FAIL:COMPILE, replayed through the current
``extract_frontend_passthrough`` + ``extract_opt_level`` +
unknown-token classification so the ``3149ffada`` / ``539297c22`` /
``a744e275c`` shapes stay excluded): every row parses cleanly
except ``ffi/should_compile:T11983`` (``hc`` names ``T11983.c``).
Ground truth was reproduced locally: the pinned oracle compiles a
``Main.hs`` + ``helper.c`` pair with exit 0, while the real
``SourceDriver.run`` exits 2 on the exact matrix-built argv
``[-O0, <baseline...>, T11983.c, T11983.hs, -c]`` and proceeds past
argument parsing (to resource discovery) once the ``.c`` is gone.

The fix strips non-Haskell compilation units in
``run_full_testsuite_matrix.jvm_entry_unique`` (by staged
``c_inputs`` name and by suffix); the single-source drivers stay
the loud judges of everything else. No oracle, normalizer, or
golden is touched.

Regression leg: the exact failing-first T11983 repro -- the
``.c`` token is stripped so the driver argv carries one source,
and corpus-wide the bucket's changed set is exactly {T11983}.

Positive (+) leg: valid boundary and real-corpus inputs behave
exactly -- every non-Haskell suffix drops, staged-name matches
drop even without a suffix, entry file/stem still drop, and real
flags (``-O2``, ``-no-hs-main``, ``-package`` values) ride along.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown options, ``--make``,
``--target``/``--way``, a second Haskell source, and
lookalike-but-Haskell spellings are NOT stripped, so the drivers
still refuse them loudly with exit 2 instead of silently
miscompiling.
"""

import importlib.util
import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")


def _entry_unique(hc, entry_name, staged=()):
    entry = Path(entry_name)
    staged_paths = [Path(p) for p in staged]
    return matrix.jvm_entry_unique(hc.split(), entry, staged_paths)


class CInputLeakRegressionTest(unittest.TestCase):
    """Regression leg: the exact failing-first T11983 repro."""

    def test_t11983_c_stripped_from_jvm_argv(self):
        # Failing-first shape: hc names the C unit beside the entry.
        # Pre-fix this leaked as a second positional (driver exit 2);
        # post-fix the entry argv carries the single Haskell source.
        self.assertEqual(_entry_unique("T11983.c", "T11983.hs"), [])

    def test_fixed_argv_parses_with_one_positional(self):
        # The real extractor pipeline accepts the fixed argv: no
        # passthrough/opt error and exactly one positional source.
        argv = (list(matrix.JVM_WRAPPER_OPT_FLAGS["normal"])
                + list(matrix.JVM_BASELINE_FLAGS)
                + _entry_unique("T11983.c", "T11983.hs")
                + ["T11983.hs", "-c"])
        rest, _extra, _verbose, pass_err = ghc_jvm.extract_frontend_passthrough(argv)
        self.assertIsNone(pass_err)
        rest, _opt, opt_err = ghc_jvm.extract_opt_level(rest)
        self.assertIsNone(opt_err)
        w = matrix.JVM_WRAPPER_OPT_FLAGS
        _ = w  # the opt/baseline tables above are the runner's own
        positionals = [t for t in rest
                       if not t.startswith("-")
                       and t not in ("-o", "--output", "--timeout", "--home")]
        self.assertEqual(positionals, ["T11983.hs"])

    def test_prefixed_argv_keeps_only_one_source(self):
        # Pre-fix argv shape leaves two positionals (the bug); the
        # fixed shape leaves one. Both directions use the real tables.
        leaked = (list(matrix.JVM_WRAPPER_OPT_FLAGS["normal"])
                  + list(matrix.JVM_BASELINE_FLAGS)
                  + ["T11983.c", "T11983.hs", "-c"])
        rest, _, _, pass_err = ghc_jvm.extract_frontend_passthrough(leaked)
        self.assertIsNone(pass_err)
        rest, _, opt_err = ghc_jvm.extract_opt_level(rest)
        self.assertIsNone(opt_err)
        positionals = [t for t in rest if not t.startswith("-")]
        self.assertEqual(positionals, ["T11983.c", "T11983.hs"])

    def test_bucket_changed_set_is_exactly_t11983(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-FAIL(-COMPILE) row in both ways, the fixed filter
        # changes exactly the T11983 entry argv -- the excluded prior
        # slices stay excluded and nothing else moves.
        byid = {t["id"]: t for t in json.loads(
            (REPO / "docs/testing/testsuite-catalog.json").read_text(
                encoding="utf-8"))["tests"]}
        runs = {r["target"] + ":" + r["way"]: r["outcomes"] for r in json.loads(
            (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
                encoding="utf-8"))["runs"]}
        stock = runs["stock-ghc-oracle:normal"]
        changed = set()
        for way in ("normal", "optasm"):
            jvm = runs["jvm-temurin:" + way]
            for key, verdict in stock.items():
                if verdict != "PASS" or jvm.get(key) not in ("FAIL", "FAIL:COMPILE"):
                    continue
                test = byid.get(key, {})
                hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
                name = test.get("n") or key.split(":")[-1]
                entry = name if name.endswith(".hs") else name + ".hs"
                old = [t for t in hc.split()
                       if t not in (entry, Path(entry).stem)]
                new = _entry_unique(hc, entry)
                if old != new:
                    changed.add(key)
        self.assertEqual(changed, {"ffi/should_compile:T11983"})


class CInputFilterPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs."""

    def test_every_non_haskell_suffix_drops(self):
        # Boundary (+): each compilation-unit suffix the runner
        # stages as c_src is stripped beside a kept entry.
        for token in ("a.c", "b.s", "c.S", "d.cmm", "e.o", "f.a"):
            with self.subTest(token=token):
                self.assertEqual(_entry_unique(token, "Main.hs"), [])

    def test_staged_name_drops_without_suffix(self):
        # Boundary (+): an exact staged c_inputs name drops even
        # when it carries no compilation-unit suffix.
        self.assertEqual(
            _entry_unique("weird_FFI", "Main.hs", staged=["/x/weird_FFI"]),
            [])

    def test_entry_file_and_stem_still_drop(self):
        # Boundary (+): the native no-double-source rule is intact.
        self.assertEqual(_entry_unique("Main.hs", "Main.hs"), [])
        self.assertEqual(_entry_unique("Main", "Main.hs"), [])

    def test_real_corpus_flags_ride_along(self):
        # Corpus (+): real testsuite flag shapes survive filtering.
        self.assertEqual(
            _entry_unique("-O2 T23034_c.c", "T23034.hs"), ["-O2"])
        self.assertEqual(
            _entry_unique("T6006_c.c -no-hs-main", "T6006.hs"),
            ["-no-hs-main"])
        self.assertEqual(
            _entry_unique("T18527FFI.c", "T18527.hs"), [])
        self.assertEqual(
            _entry_unique("T11076_prim.cmm", "T11076.hs"), [])
        self.assertEqual(
            _entry_unique("-package base containers", "Main.hs"),
            ["-package", "base", "containers"])


class CInputFilterNegativeTest(unittest.TestCase):
    """Negative (-) leg: adversarial inputs still fail closed loudly."""

    def test_unknown_options_are_not_stripped(self):
        # Adversarial (-): the filter never whitelists; unknown
        # options ride to the drivers, which refuse them with exit 2.
        for token in ("--frobnicate", "--make", "--target", "-zebra",
                      "T11983.hs", "Helper.hs"):
            with self.subTest(token=token):
                kept = _entry_unique(token, "Main.hs")
                self.assertIn(token, kept)

    def test_lookalike_haskell_spellings_survive(self):
        # Adversarial (-): Haskell-suffixed lookalikes (double
        # extensions, .c inside the stem) stay for the driver to
        # judge -- the filter must not silently eat sources.
        for token in ("Main.c.hs", "foo.o.hs", "Main.lhs"):
            with self.subTest(token=token):
                self.assertIn(token, _entry_unique(token, "Main.hs"))

    def test_exe_suffixed_object_is_not_a_unit(self):
        # Adversarial (-): ``foo.o.exe`` is not a ``.o`` unit (the
        # suffix is ``.exe``); it rides through and the driver
        # refuses the second positional loudly.
        self.assertIn("foo.o.exe", _entry_unique("foo.o.exe", "Main.hs"))

    def test_second_haskell_source_reaches_driver(self):
        # Refusal (-) preserved: a second Haskell file is not a C
        # unit, so it still reaches the single-source driver, which
        # exits 2 (``only one source file is supported``) instead of
        # silently compiling half the program.
        self.assertEqual(
            _entry_unique("src-lib/M1.hs -Wmissing-home-modules", "T.hs"),
            ["src-lib/M1.hs", "-Wmissing-home-modules"])


if __name__ == "__main__":
    unittest.main()
