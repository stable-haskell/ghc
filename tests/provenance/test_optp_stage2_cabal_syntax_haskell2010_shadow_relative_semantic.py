#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-HASKELL2010-SHADOW-RELATIVE semantic tests (870000Z).

860000Z FACT: h2010_probe=1, shadow writable, failure shadow relative path
escapes cwd when cwd (src/) and shadow_root (build/) are siblings.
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
    "2026-08-23T870000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-relative-semantic"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T880000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-relative-security-review"
)
BASE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T860000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-wire/"
    "wired_optp_out_stable.py"
)
H2010_SEM = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T810000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
MODULES = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)
EXPANDED_SHAPE = H2010_SEM / "verified/expanded-shape.json"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
BASE_SHA = (
    "5a7469c96fcd777d31da3b5767a442bc615c7c14f844670866303343fb2cea88"
)
PROPOSED_SHA = (
    "47d1474043b33617e7b4ea03dd82594799db632d7950790fcad89b7a5c2b0aa5"
)
SHADOW = ".p-det-optp-out-stable"
CABAL_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_sr_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _child_build_tree():
    td = tempfile.TemporaryDirectory(prefix="optp-sr-child-")
    root = Path(td.name)
    out = root / "out"
    pkg = root / "pkg"
    build = pkg / "build"
    out.mkdir()
    pkg.mkdir()
    build.mkdir()
    macros = out / CABAL_SUFFIX
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET 1\n")
    (out / "pkgdb").mkdir()
    return td, out, pkg, build, macros


def _sibling_src_build_tree():
    """860000Z topology under $out: read-only cwd in stage2/src/, shadow in stage2/build/."""
    td = tempfile.TemporaryDirectory(prefix="optp-sr-sibling-")
    root = Path(td.name)
    out = root / "out"
    host = "aarch64-apple-darwin"
    build = (
        out / "stage2/build/host" / host / "Cabal-syntax-3.17.0.0/build"
    )
    src = (
        out
        / "stage2/src/host"
        / host
        / "Cabal-syntax-3.17.0.0/src/Distribution"
    )
    src.mkdir(parents=True)
    build.mkdir(parents=True)
    macros = build / "autogen/cabal_macros.h"
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET 1\n")
    (out / "pkgdb").mkdir(parents=True, exist_ok=True)
    rsp_dir = src.parent
    return td, out, src, build, macros, rsp_dir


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
    for i in range(n_pkg_ids):
        head.extend(["-package-id", f"dep{i}-1.0-inplace"])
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
    macros: Path, out: Path, build: Path, pkgdb: Path, modules: list[str], pkg: Path, mod
) -> list[str]:
    head = _haskell2010_head(macros, out, build, pkgdb)
    rsp = pkg / "modules.rsp"
    rsp.write_text(mod.escape_args(modules), encoding="utf-8")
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


class ShadowRelativePinTests(unittest.TestCase):
    def test_live_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("approved_shadow_relative_optp", src)

    def test_proposed_extends_capture_base(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertEqual(_sha256(BASE), BASE_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("approved_shadow_relative_optp", src)
        self.assertIn("dest_under_approved_shadow", src)


class ShadowRelativeFailFirstTests(unittest.TestCase):
    def test_base_rejects_sibling_topology(self) -> None:
        base = _load(BASE)
        prop = _load(PROPOSED)
        mods = _module_names()[:8]
        td, out, src, build, macros, pkg = _sibling_src_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", mods, pkg, prop
            )
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            os.chmod(src.parent, stat.S_IRUSR | stat.S_IXUSR)
            with self.assertRaises(base.OptPOutStableError) as ctx:
                base.transform(argv, str(out), str(src))
            self.assertEqual(str(ctx.exception), "shadow relative path escapes cwd")
            result = prop.transform(argv, str(out), str(src))
            rel = _optp_path_token(result.argv)[len("-optP") :]
            self.assertIn("..", rel)
            self.assertTrue(rel.endswith("cabal_macros.h"))
            joined = os.path.normpath(os.path.join(str(src), rel))
            self.assertTrue(os.path.isfile(joined))
        finally:
            os.chmod(src, 0o755)
            os.chmod(src.parent, 0o755)
            td.cleanup()

    def test_exact_215_token_h2010_positive_sibling(self) -> None:
        prop = _load(PROPOSED)
        shape = json.loads(EXPANDED_SHAPE.read_text(encoding="utf-8"))
        mods = _module_names()
        td, out, src, build, macros, pkg = _sibling_src_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", mods, pkg, prop
            )
            expanded = prop.expand_response(argv)
            self.assertEqual(len(expanded), shape["expanded_token_count"])
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            result = prop.transform(argv, str(out), str(src))
            self.assertFalse(result.passthrough)
            rel = _optp_path_token(result.argv)[len("-optP") :]
            self.assertIn(SHADOW, rel)
            self.assertNotIn("/nix/store/", rel)
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRelativePositiveTests(unittest.TestCase):
    def test_child_build_no_dotdot_still_works(self) -> None:
        prop = _load(PROPOSED)
        mods = _module_names()[:6]
        td, out, pkg, build, macros = _child_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", mods, pkg, prop
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            result = prop.transform(argv, str(out), str(pkg))
            rel = _optp_path_token(result.argv)[len("-optP") :]
            self.assertTrue(rel.startswith("build/" + SHADOW + "/"))
            self.assertNotIn("..", rel)
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_deterministic_rel_and_bytes(self) -> None:
        prop = _load(PROPOSED)
        td, out, src, build, macros, pkg = _sibling_src_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names()[:10], pkg, prop
            )
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            r1 = prop.transform(argv, str(out), str(src))
            r2 = prop.transform(argv, str(out), str(src))
            self.assertEqual(r1.argv, r2.argv)
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRelativeAdversarialTests(unittest.TestCase):
    def test_arbitrary_traversal_rejected(self) -> None:
        prop = _load(PROPOSED)
        td = tempfile.TemporaryDirectory()
        try:
            cwd = os.path.join(td.name, "cwd")
            sd = os.path.join(td.name, "sd")
            os.mkdir(cwd)
            os.mkdir(sd)
            shadow = os.path.join(sd, SHADOW)
            os.mkdir(shadow)
            dest = os.path.join(shadow, "ok.h")
            Path(dest).write_text("x", encoding="utf-8")
            roots = [td.name]
            with self.assertRaises(prop.OptPOutStableError):
                prop.approved_shadow_relative_optp(
                    dest, cwd, ["/tmp/outside"], roots
                )
        finally:
            td.cleanup()

    def test_escape_outside_roots_rejected(self) -> None:
        prop = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            cwd = os.path.join(td, "cwd")
            sd = os.path.join(td, "sd")
            outside = os.path.join(td, "outside")
            os.mkdir(cwd)
            os.mkdir(sd)
            os.mkdir(outside)
            shadow = os.path.join(sd, SHADOW)
            os.mkdir(shadow)
            dest = os.path.join(shadow, "m.h")
            Path(dest).write_text("x", encoding="utf-8")
            evil = os.path.join(outside, "evil.h")
            Path(evil).write_text("y", encoding="utf-8")
            with self.assertRaises(prop.OptPOutStableError):
                prop.approved_shadow_relative_optp(evil, cwd, [sd], [sd])

    def test_symlink_optp_input_rejected_at_collect(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _child_build_tree()
        try:
            link = out / "macro-link.h"
            link.symlink_to(macros)
            with self.assertRaises(prop.OptPOutStableError) as ctx:
                prop.collect_out_optp_files(["-optP" + str(link)], str(out))
            self.assertEqual(str(ctx.exception), "optP path is a symlink")
        finally:
            td.cleanup()

    def test_store_hash_component_rejected(self) -> None:
        prop = _load(PROPOSED)
        self.assertTrue(
            prop.rel_has_store_hash_component(
                "../abc123def45678901234567890123456-evil/file"
            )
        )
        self.assertFalse(prop.rel_has_store_hash_component("../../build/" + SHADOW))

    def test_query_passthrough_unchanged(self) -> None:
        prop = _load(PROPOSED)
        base = _load(BASE)
        argv = ["--numeric-version"]
        self.assertEqual(
            prop.transform(argv, "/out", "/tmp").argv,
            base.transform(argv, "/out", "/tmp").argv,
        )

    def test_nip_probe_still_separate(self) -> None:
        prop = _load(PROPOSED)
        td, out, pkg, build, macros = _child_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", ["Prelude"], pkg, prop
            ) + ["-XNoImplicitPrelude"]
            expanded = prop.expand_response(argv)
            self.assertTrue(prop.is_cabal_library_make_optp_probe(expanded, str(out)))
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()


class ShadowRelativeConcurrencyTests(unittest.TestCase):
    def test_concurrent_sibling_transform_idempotent(self) -> None:
        prop = _load(PROPOSED)
        td, out, src, build, macros, pkg = _sibling_src_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", _module_names()[:5], pkg, prop
            )
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            errors: list[str] = []

            def worker() -> None:
                try:
                    prop.transform(argv, str(out), str(src))
                except Exception as exc:
                    errors.append(str(exc))

            threads = [threading.Thread(target=worker) for _ in range(4)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(errors, [])
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_cleanup_preserves_shadow_header(self) -> None:
        prop = _load(PROPOSED)
        td, out, src, build, macros, pkg = _sibling_src_build_tree()
        try:
            argv = _haskell2010_argv_rsp(
                macros, out, build, out / "pkgdb", ["Prelude"], pkg, prop
            )
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            created: list[str] = []
            prop.transform_user_argv(argv, str(out), str(src), created)
            header = [p for p in created if p.endswith("cabal_macros.h")]
            self.assertEqual(len(header), 1)
            prop.cleanup_created(created, str(src), str(out))
            self.assertTrue(Path(header[0]).is_file())
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRelativeProposalMetaTests(unittest.TestCase):
    def test_measurements_and_topology(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["wired"])
        self.assertEqual(m["proposed_helper_sha256"], PROPOSED_SHA)
        self.assertEqual(m["capture_parent_helper_sha256"], BASE_SHA)
        self.assertEqual(m["860000Z_failure"], "shadow relative path escapes cwd")
        self.assertEqual(m["860000Z_shadow_topo_h"], "8be8800b85359909")

    def test_review_may_semantic_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertTrue(report["verdict"]["security_sensitive"])
        self.assertIn("47d14740", report["verdict"]["may_wire_scope"])
        self.assertFalse(report["verdict"]["capture_wire_may_proceed"])


if __name__ == "__main__":
    unittest.main()
