# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane 41 (``pureth-default-on``).

Switches PureTH splicing to default-on in the
``jvm-unknown-java25-ghc`` driver (``scripts/ghc_jvm.py``): pure
splice/quote sources flow to real frontend expansion with no opt-in
flag, marker-free (non-TH) modules compile exactly as before, and
impure splices fail closed with exit 3 and no artifact -- with an
explicit escape hatch (``-fno-pureth`` / ``GHC_JVM_PURETH=0``) for
differential fallback.

Positive (+): a real TH splice module passes the default-on gate with
no opt-in PureTH flag and produces the exact expected output under the
pinned oracle; non-TH modules (including IO-heavy ones) still pass
the gate untouched; a full driver compile runs whenever an install
tree is present (skipped otherwise).

Negative (-): malformed/impure/disallowed splices (``runIO``,
``unsafePerformIO``, ``qRunIO``, ``iserv``, ``foreign import``,
clock/process probes, ``Storable`` layout probes, endianness probes,
unknown quoters, empty splices, unclosed quasi-quotes, escaping
``qAddDependentFile`` paths, garbage ``GHC_JVM_PURETH`` values) fail
closed deterministically with a clear diagnostic, zero crash/hang,
zero subprocess spawning, and no published artifact.

Regression: the explicit opt-out (``-fno-pureth`` /
``GHC_JVM_PURETH=0``) is respected deterministically (CLI wins over
env, last flag wins), the opt-out flags never reach the frontend, and
the driver's banned-token/marker/quoter tables stay in lockstep with
the committed ``PureThSplice.hs`` reference.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HS_SPLICE = ROOT / "frontend/src/GhcJvm/Frontend/PureThSplice.hs"

sys.dont_write_bytecode = True


def _load_ghc_jvm():
    spec = importlib.util.spec_from_file_location("ghc_jvm", SCRIPTS / "ghc_jvm.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules["ghc_jvm"] = mod
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load_ghc_jvm()

MISSING_HOME = "/nonexistent-pureth-default-on-home"

# A real TH splice module: a pure integer splice with an exact output.
TH_SPLICE_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThAnswer (answer) where
import Language.Haskell.TH
answer :: Int
answer = $(litE (integerL 41))
"""

TH_MAIN_HS = """module Main where
import ThAnswer (answer)
main :: IO ()
main = print answer
"""

TH_ORACLE_EXPECTED = "41\n"

NONTH_SOURCES = {
    "plain": "module Plain where\nx = 1\n",
    "io-heavy": ("module PlainIO where\nimport System.IO\n"
                 "main = readFile \"i\" >>= writeFile \"o\"\n"),
    "empty": "",
}

# (label, source, category, symbol): every row must refuse fail-closed.
REFUSE_ITEMS: list[tuple[str, str, str, str]] = [
    ("bad-runio", "module Bad where\nx = $(runIO getLine)\n",
     "CatRunIO", "runIO"),
    ("bad-qrunio", "module Bad where\nx = $(qRunIO getLine)\n",
     "CatRunIO", "qRunIO"),
    ("bad-unsafe", "module Bad where\nx = $(unsafePerformIO y)\n",
     "CatUnsafePerform", "unsafePerformIO"),
    ("bad-iserv", "module Bad where\nx :: Int\nx = $$(iserv code)\n",
     "CatIservRpc", "iserv"),
    ("bad-foreign", "module Bad where\nforeign import ccall \"f\" c_f :: IO ()\ng = $(c_f)\n",
     "CatForeignImport", "foreign import"),
    ("bad-clock", "module Bad where\nx = $(getCurrentTime)\n",
     "CatClockIO", "getCurrentTime"),
    ("bad-process", "module Bad where\nx = $(readProcess p args)\n",
     "CatProcessIO", "readProcess"),
    ("bad-peek", "module Bad where\nx = $(peekByteOff p 0)\n",
     "CatStorable", "peekByteOff"),
    ("bad-endian", "module Bad where\nx = $(getSystemEndianness)\n",
     "CatEndiannessProbe", "getSystemEndianness"),
    ("bad-dlsym", "module Bad where\nx = $(dlsym h s)\n",
     "CatIservRpc", "dlsym"),
    ("bad-qq", "module Bad where\n[evil|payload|]\n",
     "CatRunIO", "quasiquoter evil"),
    ("bad-escape-dep", "module Bad where\nx = $(qAddDependentFile \"/etc/passwd\")\n",
     "CatFileIO", "qAddDependentFile"),
    ("bad-empty-splice", "module Bad where\nx = $( )\n",
     "CatRunIO", "empty splice"),
    ("bad-unclosed-qq", "module Bad where\nq = [sql|select 1\n",
     "CatRunIO", "unclosed quasiquoter"),
]

# Pure shapes that must pass the default-on gate with no opt-in flag.
PASS_ITEMS: list[tuple[str, str]] = [
    ("pure-splice", "module Use where\nx = $(mkTwo 41)\n"),
    ("pure-typed", "module T where\nx :: Int\nx = $$(stagedPower 2)\n"),
    ("pure-quote", "module Q where\nx = [| 1 + 2 |]\n"),
    ("pure-blessed-qq", "module B where\nq = [sql|select 1|]\n"),
    ("pure-sandboxed-dep",
     "module D where\nx = $(do { qAddDependentFile \"data/in.txt\"; foo 1 })\n"),
    ("pure-boundary-spoke", "module S where\nx = $(spoke 1)\n"),
]


def _pinned_ghc() -> Path | None:
    try:
        manifest = json.loads((ROOT / "artifacts/native-ghc/manifest.json").read_text())
        candidate = Path(str(manifest["binary_path"]))
        if candidate.is_file():
            return candidate
    except (OSError, ValueError, KeyError, TypeError):
        pass
    found = shutil.which("ghc")
    return Path(found) if found else None


def _write(tmp: Path, name: str, text: str) -> Path:
    path = tmp / name
    path.write_text(text, encoding="utf-8")
    return path


def _call(argv: list[str], extra: dict[str, str] | None = None) -> tuple[int, str, str]:
    """Run the real ``executable_command`` with a controlled env.

    The environment is exactly ``PATH``/``TMPDIR`` plus
    ``GHC_JVM_HOME`` (missing on purpose) and caller *extra* entries,
    so ambient ``GHC_JVM_PURETH`` values can never leak in; every
    subprocess spawn raises, proving the gate legs perform zero
    ``iserv``/toolchain round-trips of their own.
    """
    env = {"GHC_JVM_HOME": MISSING_HOME}
    for key in ("PATH", "TMPDIR", "TMP", "TEMP", "LANG", "LC_ALL"):
        if key in os.environ:
            env[key] = os.environ[key]
    env.update(extra or {})
    with mock.patch.dict(os.environ, env, clear=True):
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), \
                contextlib.redirect_stderr(err), \
                mock.patch.object(ghc_jvm.subprocess, "run",
                                  side_effect=AssertionError("must not spawn")):
            try:
                rc = ghc_jvm.executable_command(argv)
            except SystemExit as e:
                rc = e.code if isinstance(e.code, int) else 2
    return rc, out.getvalue(), err.getvalue()


class DefaultOnPositive(unittest.TestCase):
    def test_pure_splice_passes_gate_with_no_opt_in_flag(self) -> None:
        """The default-on driver lets a pure splice through: with a
        missing install tree the call reaches tool discovery (exit 2,
        never a refusal) instead of failing closed."""
        for label, src in PASS_ITEMS:
            with self.subTest(shape=label):
                with tempfile.TemporaryDirectory() as tmp:
                    path = _write(Path(tmp), "Use.hs", src)
                    rc, _out, err = _call([str(path)])
                    self.assertEqual(rc, 2, "pure splice blocked: " + err[-2000:])
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertNotIn("pureth:", err)
                    self.assertIn("is missing", err)

    def test_real_th_splice_exact_output_oracle(self) -> None:
        """A real TH splice module compiles and runs under the pinned
        oracle, producing the exact expected output."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            _write(tmpdir, "ThAnswer.hs", TH_SPLICE_HS)
            _write(tmpdir, "Main.hs", TH_MAIN_HS)
            binary = tmpdir / "th-oracle"
            build = subprocess.run(
                [str(ghc), "-outputdir", str(tmpdir / "obj"),
                 str(tmpdir / "Main.hs"), "-o", str(binary)],
                capture_output=True, text=True, timeout=300, cwd=str(tmpdir))
            self.assertEqual(build.returncode, 0,
                             "oracle TH build failed:\n" + build.stderr[-4000:])
            run = subprocess.run([str(binary)], capture_output=True,
                                 text=True, timeout=120)
            self.assertEqual(run.returncode, 0)
            self.assertEqual(run.stdout, TH_ORACLE_EXPECTED)

    def test_nonth_modules_compile_cleanly(self) -> None:
        """Marker-free modules (including IO-heavy ones) pass the
        default-on gate untouched, exactly as before the cutover."""
        for label, src in NONTH_SOURCES.items():
            with self.subTest(shape=label):
                self.assertIsNone(ghc_jvm.pureth_gate_source("M", src))
                with tempfile.TemporaryDirectory() as tmp:
                    path = _write(Path(tmp), "M.hs", src)
                    rc, _out, err = _call([str(path)])
                    self.assertEqual(rc, 2)
                    self.assertNotIn("pureth:", err)

    def test_full_driver_compile_when_install_tree_present(self) -> None:
        """End-to-end driver compile of the real TH module with no
        opt-in flag; skips loudly when no install tree is available."""
        home = os.environ.get("GHC_JVM_HOME", "")
        if not home:
            self.skipTest("no GHC_JVM_HOME install tree: driver run deferred")
        tools, err = ghc_jvm.discover_executable_tools(Path(home))
        if err is not None:
            self.skipTest("install tree unusable: " + err)
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            _write(tmpdir, "ThAnswer.hs", TH_SPLICE_HS)
            src = _write(tmpdir, "Main.hs", TH_MAIN_HS)
            out = tmpdir / "Main.jar"
            with mock.patch.dict(os.environ, {"GHC_JVM_PURETH": ""}):
                out_s, err_s = io.StringIO(), io.StringIO()
                with contextlib.redirect_stdout(out_s), \
                        contextlib.redirect_stderr(err_s):
                    try:
                        rc = ghc_jvm.executable_command(
                            ["-o", str(out), str(src)])
                    except SystemExit as e:
                        rc = e.code if isinstance(e.code, int) else 2
            self.assertEqual(rc, 0, "driver compile failed:\n" + err_s.getvalue()[-4000:])
            self.assertTrue(out.is_file(), "no artifact published")


class DefaultOnNegative(unittest.TestCase):
    def test_impure_splices_fail_closed(self) -> None:
        """Every impure/disallowed shape fails closed deterministically:
        exit 3, an attributed diagnostic naming the category, symbol,
        and hermetic boundary, no artifact, and no spawn."""
        for label, src, category, symbol in REFUSE_ITEMS:
            with self.subTest(shape=label):
                with tempfile.TemporaryDirectory() as tmp:
                    path = _write(Path(tmp), "Bad.hs", src)
                    first = _call([str(path)])
                    second = _call([str(path)])
                    self.assertEqual(first, second, "gate not deterministic")
                    rc, _out, err = first
                    self.assertEqual(rc, 3, "impure splice not refused")
                    for token in ("pureth:", category, symbol, "(no iserv)"):
                        self.assertIn(token, err, "diagnostic missing " + token)
                    leftovers = list(Path(tmp).glob("*.jar")) + \
                        list(Path(tmp).glob("*.staging-*"))
                    self.assertEqual(leftovers, [], "artifact leaked on refusal")

    def test_malformed_splices_fail_closed(self) -> None:
        """Malformed shapes (empty splice, unclosed quasi-quote, empty
        typed splice) refuse deterministically with a clear diagnostic."""
        malformed = [
            ("empty", "module M where\nx = $( )\n", "empty splice"),
            ("empty-typed", "module M where\nx = $$(  )\n", "empty splice"),
            ("unclosed", "module M where\nq = [sql|select 1\n", "unclosed quasiquoter"),
        ]
        for label, src, symptom in malformed:
            with self.subTest(shape=label):
                with tempfile.TemporaryDirectory() as tmp:
                    path = _write(Path(tmp), "M.hs", src)
                    rc, _out, err = _call([str(path)])
                    self.assertEqual(rc, 3)
                    self.assertIn("pureth:", err)
                    self.assertIn(symptom, err)

    def test_garbage_env_value_is_a_usage_error(self) -> None:
        """A garbage ``GHC_JVM_PURETH`` value fails closed as a usage
        error (exit 2), never a silent default."""
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp), "M.hs", NONTH_SOURCES["plain"])
            rc, _out, err = _call([str(path)], {"GHC_JVM_PURETH": "maybe"})
            self.assertEqual(rc, 2)
            self.assertIn("GHC_JVM_PURETH", err)


class DefaultOnRegression(unittest.TestCase):
    def test_explicit_opt_out_is_respected(self) -> None:
        """``-fno-pureth`` / ``GHC_JVM_PURETH=0`` restore the
        pre-cutover path: the impure module is no longer refused (it
        reaches tool discovery instead, exit 2)."""
        _label, src, _cat, _sym = REFUSE_ITEMS[0]
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp), "Bad.hs", src)
            rc, _out, err = _call([str(path), "-fno-pureth"])
            self.assertEqual(rc, 2, "opt-out flag not respected: " + err[-2000:])
            self.assertNotIn("pureth:", err)
            rc, _out, err = _call([str(path)], {"GHC_JVM_PURETH": "0"})
            self.assertEqual(rc, 2, "env opt-out not respected: " + err[-2000:])
            self.assertNotIn("pureth:", err)

    def test_cli_wins_over_env_and_last_flag_wins(self) -> None:
        """Explicit CLI beats the environment; among CLI flags the last
        one wins, like GHC ``-f`` flags."""
        _label, src, _cat, _sym = REFUSE_ITEMS[0]
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp), "Bad.hs", src)
            # -fpureth overrides env-off: refused again.
            rc, _out, err = _call([str(path), "-fpureth"], {"GHC_JVM_PURETH": "0"})
            self.assertEqual(rc, 3)
            self.assertIn("pureth:", err)
            # -fno-pureth overrides env-on: discovery, not refusal.
            rc, _out, err = _call([str(path), "-fno-pureth"], {"GHC_JVM_PURETH": "1"})
            self.assertEqual(rc, 2)
            self.assertNotIn("pureth:", err)
            # Last CLI flag wins, both orders.
            rc, _, _ = _call([str(path), "-fpureth", "-fno-pureth"])
            self.assertEqual(rc, 2)
            rc, _, err = _call([str(path), "-fno-pureth", "-fpureth"])
            self.assertEqual(rc, 3)
            self.assertIn("pureth:", err)

    def test_opt_out_flags_never_reach_frontend(self) -> None:
        """``-fpureth``/``-fno-pureth`` are consumed by the driver: they
        parse without ``unrecognized arguments`` and never ride along
        to the frontend extras."""
        cleaned, decision = ghc_jvm.split_pureth_flags(
            ["-O1", "-fpureth", "-XTemplateHaskell", "-fno-pureth"])
        self.assertEqual(cleaned, ["-O1", "-XTemplateHaskell"])
        self.assertEqual(decision, "off")
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp), "M.hs", NONTH_SOURCES["plain"])
            for argv in (["-fno-pureth", str(path)],
                         ["-fpureth", str(path)],
                         ["-fno-pureth", "-fpureth", str(path)]):
                rc, _out, err = _call(argv)
                self.assertEqual(rc, 2)
                self.assertNotIn("unrecognized arguments", err)

    def test_gate_table_parity_with_haskell_reference(self) -> None:
        """The driver's banned-token table is the Haskell reference
        table in order: any drift fails here, not in production."""
        text = HS_SPLICE.read_text(encoding="utf-8")
        pairs = re.findall(
            r'\(\s*"(Cat[A-Za-z]+)",\s*"((?:[^"\\]|\\.)*)",', text)
        self.assertGreater(len(pairs), 60, "reference table not found")
        self.assertEqual(list(ghc_jvm.PURETH_BANNED_TOKENS),
                         [(cat, tok) for cat, tok in pairs])

    def test_marker_and_quoter_sets_parity(self) -> None:
        """Splice markers, blessed quoters, and quote kinds match the
        committed Haskell sets exactly."""
        text = HS_SPLICE.read_text(encoding="utf-8")

        def block(name: str) -> str:
            match = re.search(re.escape(name) + r"\s*=\s*\[(.*?)\]",
                              text, re.DOTALL)
            self.assertIsNotNone(match, "missing block: " + name)
            assert match is not None
            return match.group(1)

        self.assertEqual(tuple(re.findall(r'"([^"]*)"', block("spliceTokens"))),
                         ghc_jvm.PURETH_SPLICE_TOKENS)
        self.assertEqual(frozenset(re.findall(r'"([^"]*)"', block("blessedQuoters"))),
                         ghc_jvm.PURETH_BLESSED_QUOTERS)
        self.assertEqual(frozenset(re.findall(r'"([^"]*)"', block("quoteKinds"))),
                         ghc_jvm.PURETH_QUOTE_KINDS)


if __name__ == "__main__":
    unittest.main()
