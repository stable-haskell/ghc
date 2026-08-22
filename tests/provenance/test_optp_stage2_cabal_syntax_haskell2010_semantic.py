#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX-HASKELL2010 semantic tests (810000Z).

790000Z path trace: -XHaskell2010-only Cabal library --make rsp class fails
identify_source_dirs materialize on read-only source dir. Proposed adds
is_cabal_library_make_haskell2010_optp_probe → library_make_shadow_root.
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
    "2026-08-23T810000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic"
)
TRACE_WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T790000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-wire"
)
BASE_SEM = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T510000Z-0020-p-det-optp-stage2-base-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
MODULES = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)
CAPTURE = TRACE_WIRE / "captured/cabal-syntax-optp-path-trace-capture.txt"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PROPOSED_SHA = (
    "a95fd399e69322fd4f0e85d2f937343697c645e515b6c27ffdb7b01e48209ee6"
)
V2_LINE_SHA = (
    "46e574671bb4591d1ab082c9e1a086bf4a3481d2c2330e6a75d6feeb0ee75e91"
)
SHADOW = ".p-det-optp-out-stable"
CABAL_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h"
)
EXPANDED_SHAPE = EV / "verified/expanded-shape.json"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_h2010_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _tree():
    td = tempfile.TemporaryDirectory(prefix="optp-h2010-")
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


def _package_ids(n: int) -> list[str]:
    return [f"dep{i}-1.0-inplace" for i in range(n)]


def _haskell2010_head(
    macros: Path,
    out: Path,
    build: Path,
    pkgdb: Path,
    *,
    n_pkg_ids: int = 16,
    extra_i: int = 1,
) -> list[str]:
    od = str(build)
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
        "-i/s1",
        "-i/s2",
        "-i/s3",
        "-i/s4",
        "-i/s5",
        "-I/i1",
        "-I/i2",
        "-I/i3",
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "Cabal-syntax-3.17.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        str(pkgdb),
        "-package-db",
        str(out / "pkgdb2"),
    ]
    for extra in range(extra_i):
        head.append("-i/extra" + str(extra))
    for pid in _package_ids(n_pkg_ids):
        head.extend(["-package-id", pid])
    head.extend(
        [
            "-XHaskell2010",
            "-Wall",
            "-fno-ignore-asserts",
            "-Wtabs",
            "-Wincomplete-uni-patterns",
            "-Wincomplete-record-updates",
            "-Wno-unticked-promoted-constructors",
            "-Wcompat",
            "-Wnoncanonical-monad-instances",
            "-fhide-source-paths",
            "-j",
            "-optc/cflags",
            "-ghcversion-file/version",
            "-O0",
        ]
    )
    return head


def _haskell2010_argv_rsp(
    macros: Path,
    out: Path,
    build: Path,
    pkgdb: Path,
    modules: list[str],
    pkg: Path,
) -> list[str]:
    head = _haskell2010_head(macros, out, build, pkgdb, n_pkg_ids=16, extra_i=1)
    rsp = pkg / "modules.rsp"
    prop = _load(PROPOSED)
    rsp.write_text(prop.escape_args(modules), encoding="utf-8")
    return head + ["@" + str(rsp)]


def _optp_path_token(argv: list[str]) -> str:
    tokens = [
        a
        for a in argv
        if a.startswith("-optP") and a != "-optP-include" and len(a) > len("-optP")
    ]
    if len(tokens) != 1:
        raise AssertionError(tokens)
    return tokens[0]


class Haskell2010PinTests(unittest.TestCase):
    def test_live_unchanged_no_haskell2010_probe(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("is_cabal_library_make_haskell2010_optp_probe", src)
        self.assertNotIn("library_make_shadow_root", src)

    def test_proposed_pins(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("is_cabal_library_make_haskell2010_optp_probe", src)
        self.assertIn("library_make_shadow_root", src)

    def test_790000Z_v2_capture_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        v2 = [ln for ln in text.splitlines() if ln.startswith("OptPArgvCapture v2")][0]
        self.assertEqual(hashlib.sha256(v2.encode()).hexdigest(), V2_LINE_SHA)
        self.assertIn("leftover=140 rsp=1 n=215 err=other", v2)
        self.assertIn("-XHaskell2010", v2)
        self.assertNotIn("-XNoImplicitPrelude", v2)


class Haskell2010FailFirstTests(unittest.TestCase):
    def test_live_readonly_cwd_fails_without_probe(self) -> None:
        live = _load(LIVE)
        prop = _load(PROPOSED)
        mods = _module_names()
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(macros, out, build, out / "pkgdb", mods, pkg)
            expanded = live.expand_response(argv)
            self.assertFalse(hasattr(live, "is_cabal_library_make_haskell2010_optp_probe"))
            self.assertTrue(prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out)))
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            with self.assertRaises(live.OptPOutStableError) as ctx:
                live.transform(argv, str(out), str(pkg))
            self.assertEqual(live.error_code(ctx.exception), "missing-source")
            result = prop.transform(argv, str(out), str(pkg))
            self.assertFalse(result.passthrough)
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_exact_215_token_rsp_shape(self) -> None:
        prop = _load(PROPOSED)
        shape = json.loads(EXPANDED_SHAPE.read_text(encoding="utf-8"))
        mods = _module_names()
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(macros, out, build, out / "pkgdb", mods, pkg)
            expanded = prop.expand_response(argv)
            toks, _, leftover = prop.redact_expanded_argv(expanded)
            self.assertEqual(len(toks), shape["expanded_token_count"])
            self.assertEqual(leftover, shape["leftover_module_count"])
            self.assertEqual(shape["rsp"], 1)
        finally:
            td.cleanup()


class Haskell2010ProposedPositiveTests(unittest.TestCase):
    def test_readonly_cwd_outputdir_shadow(self) -> None:
        prop = _load(PROPOSED)
        mods = _module_names()
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(macros, out, build, out / "pkgdb", mods, pkg)
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            expanded = prop.expand_response(argv)
            self.assertTrue(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
            self.assertFalse(prop.is_cabal_library_make_optp_probe(expanded, str(out)))
            result = prop.transform(argv, str(out), str(pkg))
            optp = _optp_path_token(result.argv)
            rel = optp[len("-optP") :]
            self.assertTrue(rel.startswith("build/" + SHADOW + "/"))
            self.assertEqual(result.source_dirs, [os.path.realpath(str(build))])
            self.assertTrue((pkg / rel).is_file())
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_deterministic_shadow_bytes(self) -> None:
        prop = _load(PROPOSED)
        mods = _module_names()[:12]
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(macros, out, build, out / "pkgdb", mods, pkg)
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            r1 = prop.transform(argv, str(out), str(pkg))
            r2 = prop.transform(argv, str(out), str(pkg))
            self.assertEqual(r1.argv, r2.argv)
            p1 = _optp_path_token(r1.argv)[len("-optP") :]
            p2 = _optp_path_token(r2.argv)[len("-optP") :]
            self.assertEqual(
                (pkg / p1).read_bytes(),
                (pkg / p2).read_bytes(),
            )
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()


class Haskell2010SeparationTests(unittest.TestCase):
    def test_no_implicit_prelude_probe_unchanged(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", ["Prelude"], pkg
            ) + ["-XNoImplicitPrelude"]
            expanded = prop.expand_response(argv)
            self.assertTrue(prop.is_cabal_library_make_optp_probe(expanded, str(out)))
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()

    def test_haskell2010_without_cabal_flags_no_match(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = ["--make", "-XHaskell2010", "-optP-include", "-optP" + str(macros), "Main"]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()

    def test_exe_no_hs_main_not_haskell2010_probe(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_head(macros, out, build, out / "pkgdb") + [
                "-no-hs-main",
                "-XHaskell2010",
                "Main",
            ]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
            self.assertTrue(prop.is_cabal_make_optp_probe(expanded, str(out)))
        finally:
            td.cleanup()

    def test_query_passthrough_unchanged(self) -> None:
        prop = _load(PROPOSED)
        live = _load(LIVE)
        argv = ["--numeric-version"]
        self.assertEqual(
            prop.transform(argv, "/out", "/cwd").passthrough,
            live.transform(argv, "/out", "/cwd").passthrough,
        )


class Haskell2010NegativeBoundaryTests(unittest.TestCase):
    def test_no_modules_no_match(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_head(macros, out, build, out / "pkgdb")
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()

    def test_no_outputdir_no_match(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = [
                a
                for a in _haskell2010_head(macros, out, build, out / "pkgdb")
                if not a.startswith("-outputdir") and not a.startswith("-odir")
                and not a.startswith("-hidir")
                and not a.startswith("-hiedir")
                and not a.startswith("-stubdir")
            ] + ["Prelude"]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()

    def test_malformed_rsp_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            bad = pkg / "bad.rsp"
            bad.write_bytes(b"\x00evil\n")
            argv = _haskell2010_head(macros, out, build, out / "pkgdb") + ["@" + str(bad)]
            with self.assertRaises(prop.OptPOutStableError):
                prop.expand_response(argv)
        finally:
            td.cleanup()

    def test_symlink_rsp_rejected(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            real = pkg / "real.rsp"
            real.write_text("Prelude\n", encoding="utf-8")
            link = pkg / "link.rsp"
            os.symlink(real, link)
            argv = _haskell2010_head(macros, out, build, out / "pkgdb") + ["@" + str(link)]
            with self.assertRaises(prop.OptPOutStableError):
                prop.expand_response(argv)
        finally:
            td.cleanup()

    def test_no_writable_shadow_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", ["Prelude"], pkg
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


class Haskell2010CleanupConcurrencyTests(unittest.TestCase):
    def test_cleanup_preserves_shared_shadow_header(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names()[:4], pkg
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

    def test_concurrent_readonly_cwd_idempotent(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names()[:6], pkg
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

    def test_base_nip_probe_regression(self) -> None:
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
                "-hide-all-packages",
                "GHC.Base",
            ]
            result = prop.transform(argv, str(out), str(cwd))
            optp = _optp_path_token(result.argv)
            self.assertEqual(optp, "-optP" + SHADOW + "/" + suffix)
        finally:
            td.cleanup()


class Haskell2010HypothesisTests(unittest.TestCase):
    def test_hypothesis_json_pinned(self) -> None:
        hyp = json.loads((EV / "hypothesis.json").read_text(encoding="utf-8"))
        self.assertIn("is_cabal_library_make_haskell2010_optp_probe", hyp["statement"])
        self.assertIn("OptPOutStableError", hyp["falsifier"])
        self.assertIn("compiled modules", hyp["falsifier"])

    def test_review_may_semantic_only(self) -> None:
        review = ROOT / (
            "oracle/0001/evidence/"
            "2026-08-23T820000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic-review"
        )
        report = json.loads((review / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertIn("HASKELL2010", report["verdict"]["may_wire_scope"].upper())
        self.assertFalse(report["verdict"]["capture_wire_may_proceed"])


if __name__ == "__main__":
    unittest.main()
