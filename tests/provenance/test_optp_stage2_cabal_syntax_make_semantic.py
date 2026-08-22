#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE semantic tests (710000Z proposal).

700000Z v2 capture: modes=--make leftover=140 rsp=1 n=215 err=other;
OptPCaptureExc msg=source dir is not writable. Live (de900dd4) library-make
cwd-only shadow fails when process cwd is read-only; proposed (9fab9f39) uses
writable `-outputdir`/`-odir` fallback with cwd-relative -optP rewrite.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import stat
import tempfile
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T710000Z-0020-p-det-optp-stage2-cabal-syntax-make-semantic"
)
V2_WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T700000Z-0020-p-det-optp-stage2-cabal-syntax-capture-v2-wire"
)
FORENSIC = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic"
)
BASE_SEM = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T510000Z-0020-p-det-optp-stage2-base-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
MODULES = FORENSIC / "verified/module-list-140.txt"
CAPTURE_V2 = V2_WIRE / "captured/cabal-syntax-optp-capture-v2.txt"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PROPOSED_SHA = (
    "9fab9f39a144e368af5ef27b2865007abf6a1c709a73fca2139020ae1341823a"
)
EXC_LINE_SHA = (
    "6d9da8dca7a52fc391072c1d1025e6265909a2bf09ce2154e38374f25fa70ce9"
)
V2_LINE_SHA = (
    "1eef93907970c42723a3df3feb1d3a4eed74a0aa07d28fcad3c642f61d8a90e4"
)
SHADOW = ".p-det-optp-out-stable"
CABAL_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_cabal_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _tree():
    td = tempfile.TemporaryDirectory(prefix="optp-cabal-syntax-make-")
    root = Path(td.name)
    out = root / "out"
    pkg = root / "pkg"
    build = pkg / "build"
    out.mkdir()
    pkg.mkdir()
    build.mkdir()
    macros = out / CABAL_SUFFIX
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_CABAL_SYNTAX 1\n")
    (out / "pkgdb").mkdir()
    return td, out, pkg, build, macros


def _cabal_syntax_capture_argv(
    macros: Path,
    out: Path,
    build: Path,
    pkgdb: Path,
    modules: list[str],
    *,
    glued_outputdir: bool = True,
) -> list[str]:
    """Argv class from 700000Z v2 rsp expansion (215 tok, 140 modules)."""
    od = str(build)
    if glued_outputdir:
        head = [
            "-package-env" + str(out / "package-env"),
            "--make",
            "-fbuilding-cabal-package",
            "-O",
            "-outputdir" + od,
            "-odir" + od,
            "-hidir" + od,
            "-hiedir" + od,
            "-stubdir" + od,
            "-optP-include",
            "-optP" + str(macros),
            "-this-unit-id",
            "Cabal-syntax-3.17.0.0-inplace",
            "-hide-all-packages",
            "-Wmissing-home-modules",
            "-no-user-package-db",
            "-package-db" + str(pkgdb),
            "-XHaskell2010",
            "-XNoImplicitPrelude",
        ]
    else:
        head = [
            "-package-env" + str(out / "package-env"),
            "--make",
            "-fbuilding-cabal-package",
            "-O",
            "-outputdir",
            od,
            "-odir",
            od,
            "-hidir",
            od,
            "-hiedir",
            od,
            "-stubdir",
            od,
            "-optP-include",
            "-optP" + str(macros),
            "-this-unit-id",
            "Cabal-syntax-3.17.0.0-inplace",
            "-hide-all-packages",
            "-Wmissing-home-modules",
            "-no-user-package-db",
            "-package-db",
            str(pkgdb),
            "-XHaskell2010",
            "-XNoImplicitPrelude",
        ]
    return head + modules


def _optp_path_token(argv: list[str]) -> str:
    tokens = [
        a
        for a in argv
        if a.startswith("-optP") and a != "-optP-include" and len(a) > len("-optP")
    ]
    if len(tokens) != 1:
        raise AssertionError(tokens)
    return tokens[0]


class CabalSyntaxMakePinTests(unittest.TestCase):
    def test_hashes_and_live_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertNotEqual(_sha256(LIVE), _sha256(PROPOSED))
        self.assertNotIn("library_make_shadow_root", LIVE.read_text(encoding="utf-8"))
        self.assertIn("library_make_shadow_root", PROPOSED.read_text(encoding="utf-8"))

    def test_v2_capture_evidence_pinned(self) -> None:
        text = CAPTURE_V2.read_text(encoding="utf-8")
        exc = [ln for ln in text.splitlines() if ln.startswith("OptPCaptureExc")][0]
        v2 = [ln for ln in text.splitlines() if ln.startswith("OptPArgvCapture v2")][0]
        self.assertEqual(hashlib.sha256(exc.encode()).hexdigest(), EXC_LINE_SHA)
        self.assertEqual(hashlib.sha256(v2.encode()).hexdigest(), V2_LINE_SHA)
        self.assertIn("leftover=140 rsp=1 n=215 err=other", v2)
        self.assertIn("msg=source dir is not writable", exc)

    def test_module_list_count(self) -> None:
        self.assertEqual(len(_module_names()), 140)


class CabalSyntaxMakeFailFirstTests(unittest.TestCase):
    def test_live_readonly_cwd_not_writable(self) -> None:
        live = _load(LIVE)
        mods = _module_names()
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", mods
            )
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            self.assertFalse(os.access(str(pkg), os.W_OK))
            self.assertTrue(os.access(str(build), os.W_OK))
            with self.assertRaises(live.OptPOutStableError) as ctx:
                live.transform(argv, str(out), str(pkg))
            self.assertEqual(live.error_code(ctx.exception), "other")
            self.assertEqual(str(ctx.exception), "source dir is not writable")
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_live_without_xnip_missing_source(self) -> None:
        live = _load(LIVE)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", _module_names()[:5]
            )
            argv = [a for a in argv if a != "-XNoImplicitPrelude"]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            with self.assertRaises(live.OptPOutStableError) as ctx:
                live.transform(argv, str(out), str(pkg))
            self.assertEqual(live.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()


class CabalSyntaxMakeProposedTests(unittest.TestCase):
    def test_proposed_readonly_cwd_outputdir_shadow(self) -> None:
        prop = _load(PROPOSED)
        mods = _module_names()
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", mods
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            result = prop.transform(argv, str(out), str(pkg))
            optp = _optp_path_token(result.argv)
            rel = optp[len("-optP") :]
            self.assertTrue(rel.startswith("build/" + SHADOW + "/"))
            shadow_copy = pkg / rel
            self.assertTrue(shadow_copy.is_file())
            self.assertEqual(result.source_dirs, [os.path.realpath(str(build))])
            self.assertNotIn("-I.", result.argv)
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_proposed_writable_cwd_unchanged(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", _module_names()[:8]
            )
            result = prop.transform(argv, str(out), str(pkg))
            optp = _optp_path_token(result.argv)
            rel = optp[len("-optP") :]
            self.assertTrue(rel.startswith(SHADOW + "/"))
            self.assertEqual(result.source_dirs, [os.path.realpath(str(pkg))])
            self.assertTrue((pkg / rel).is_file())
        finally:
            td.cleanup()

    def test_proposed_rsp_expansion(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            head = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", [], glued_outputdir=False
            )
            tail = _module_names()
            rsp = pkg / "modules.rsp"
            rsp.write_text(prop.escape_args(tail), encoding="utf-8")
            argv = head + ["@" + str(rsp)]
            expanded = prop.expand_response(argv)
            self.assertEqual(
                len([t for t in expanded if prop.looks_like_module_name(t)]), 140
            )
            result = prop.transform(argv, str(out), str(pkg))
            self.assertFalse(result.passthrough)
            self.assertTrue(_optp_path_token(result.argv).startswith("-optP" + SHADOW))
        finally:
            td.cleanup()

    def test_proposed_base_capture_regression(self) -> None:
        prop = _load(PROPOSED)
        base_prop = BASE_SEM / "proposed_optp_out_stable.py"
        self.assertTrue(base_prop.is_file())
        td, out, cwd, build, macros = _tree()
        try:
            suffix = (
                "stage2/build/host/aarch64-apple-darwin/"
                "base-4.22.0.0/build/autogen/cabal_macros.h"
            )
            base_macros = out / suffix
            base_macros.parent.mkdir(parents=True, exist_ok=True)
            base_macros.write_bytes(b"#define BASE 1\n")
            argv = [
                "--make",
                "-fbuilding-cabal-package",
                "-O",
                "-outputdir" + str(cwd / "tmp"),
                "-optP-include",
                "-optP" + str(base_macros),
                "-XNoImplicitPrelude",
                "GHC.Base",
                "Prelude",
            ]
            result = prop.transform(argv, str(out), str(cwd))
            optp = _optp_path_token(result.argv)
            self.assertEqual(optp, "-optP" + SHADOW + "/" + suffix)
        finally:
            td.cleanup()


class CabalSyntaxMakeNegativeTests(unittest.TestCase):
    def test_probe_false_without_fbuilding(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = [
                a
                for a in _cabal_syntax_capture_argv(
                    macros, out, build, out / "pkgdb", ["Prelude"]
                )
                if a != "-fbuilding-cabal-package"
            ]
            self.assertFalse(
                prop.is_cabal_library_make_optp_probe(
                    prop.expand_response(argv), str(out)
                )
            )
        finally:
            td.cleanup()

    def test_probe_false_with_no_hs_main(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", ["Prelude"]
            ) + ["-no-hs-main"]
            expanded = prop.expand_response(argv)
            self.assertFalse(prop.is_cabal_library_make_optp_probe(expanded, str(out)))
            self.assertTrue(prop.is_cabal_make_optp_probe(expanded, str(out)))
        finally:
            td.cleanup()

    def test_install_abi_hash_probe_unchanged(self) -> None:
        prop = _load(PROPOSED)
        live = _load(LIVE)
        td, out, pkg, build, macros = _tree()
        try:
            argv = [
                "--abi-hash",
                "-fbuilding-cabal-package",
                "-XNoImplicitPrelude",
                "-optP-include",
                "-optP" + str(macros),
                "Prelude",
            ]
            exp = prop.expand_response(argv)
            self.assertEqual(
                prop.is_cabal_library_abi_hash_install_optp_probe(exp, str(out)),
                live.is_cabal_library_abi_hash_install_optp_probe(exp, str(out)),
            )
        finally:
            td.cleanup()

    def test_no_writable_candidate_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", ["Prelude"]
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            os.chmod(build, stat.S_IRUSR | stat.S_IXUSR)
            with self.assertRaises(prop.OptPOutStableError) as ctx:
                prop.transform(argv, str(out), str(pkg))
            self.assertEqual(str(ctx.exception), "source dir is not writable")
        finally:
            os.chmod(build, 0o755)
            os.chmod(pkg, 0o755)
            td.cleanup()


class CabalSyntaxMakeCleanupConcurrencyTests(unittest.TestCase):
    def test_cleanup_created_preserves_shared_shadow_header(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", _module_names()[:3]
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            created: list[str] = []
            prop.transform_user_argv(argv, str(out), str(pkg), created)
            header = [
                p
                for p in created
                if p.endswith("cabal_macros.h") and SHADOW in p.replace("\\", "/")
            ]
            self.assertEqual(len(header), 1)
            rsp = build / SHADOW / "ghc.concurrent.rsp"
            rsp.parent.mkdir(parents=True, exist_ok=True)
            rsp.write_text("Prelude\n", encoding="utf-8")
            created.append(str(rsp))
            prop.cleanup_created(created, str(pkg), str(out))
            self.assertTrue(Path(header[0]).is_file())
            self.assertFalse(rsp.exists())
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_concurrent_readonly_cwd_shadow_idempotent(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _cabal_syntax_capture_argv(
                macros, out, build, out / "pkgdb", _module_names()[:4]
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            errors: list[str] = []

            def worker() -> None:
                try:
                    prop.transform(argv, str(out), str(pkg))
                except prop.OptPOutStableError as exc:
                    errors.append(str(exc))

            threads = [threading.Thread(target=worker) for _ in range(4)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(errors, [])
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()


class CabalSyntaxMakeHypothesisTests(unittest.TestCase):
    def test_hypothesis_json_pinned(self) -> None:
        hyp = json.loads((EV / "hypothesis.json").read_text(encoding="utf-8"))
        self.assertIn("library_make_shadow_root", hyp["statement"])
        self.assertIn("source dir is not writable", hyp["falsifier"])


if __name__ == "__main__":
    unittest.main()
