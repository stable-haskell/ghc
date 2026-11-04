#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic builder for `.build/testsuite-closure/*.jstg.json` (Goal 0035).

Ensures the 70 extra boot/base/deepseq/array/ghc-experimental JSTG closure
modules used by `UpstreamTestsuiteBatchDriver` during the stock GHC 9.14
testsuite campaign exist under `<build>/testsuite-closure/`. When all 70
documents are already present on disk, `ensure_testsuite_closure` is a
zero-cost no-op. When any are missing (e.g., on a clean `.build/` tree),
they are compiled deterministically from the pinned GHC 9.14 source tree
using the pinned `ghc-jvm-frontend`.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PINNED_SOURCE = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
PINNED_GHC = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")

# Out-of-tree package sources: `array` and `deepseq` ship outside the
# pinned GHC source tree (`PINNED_SOURCE/libraries` has no `array/` or
# `deepseq/`). These fixed-output nix sources provide their `.hs` files;
# every module is still compiled at `-O1` by `ghc-jvm-frontend` against
# the installed `-O1` `.hi` interfaces, exactly like in-tree specs.
OOT_SOURCES: dict[str, list[Path]] = {
    "array-0.5.8.0": [
        Path("/nix/store/6kp6wnibg19m5z1wmqyapcf9zsrj8ws9-array-0.5.8.0-src"),
    ],
    "deepseq-1.5.1.0": [
        Path("/nix/store/an4hgjryclnab4d8w6a0v8las7h7dydi-deepseq-1.5.1.0-src"),
    ],
}


def _oot_src_root(
    unit_id: str, src_rel: str, mod_name: str
) -> Path | None:
    """Resolve the source root holding `mod_name` for an out-of-tree spec.

    Prefers `PINNED_SOURCE/<src_rel>` (future-proof if the pinned tree
    ever vendors the package), then the `OOT_SOURCES` roots. Returns
    `None` when no root holds the module source.
    """
    rel = mod_name.replace(".", "/") + ".hs"
    pinned = PINNED_SOURCE / src_rel
    if (pinned / rel).is_file():
        return pinned
    for root in OOT_SOURCES.get(unit_id, []):
        if (root / rel).is_file():
            return root
    return None


def _ghc_internal_recipe() -> dict[str, str] | None:
    """Locate the fd1 oracle dirs for building `ghc-internal` sources.

    Mirrors the retained `RUN-closure-fd1.sh` recipe in
    `scripts/jarhello_case_export.py`: generated-first `-i` dirs, pinned
    language/warning flags, `BIGNUM_NATIVE`, pinned `-I` headers and forced
    `cabal_macros.h`. Returns `None` when the pinned oracle is absent, in
    which case callers fall back to the plain invocation.
    """
    oracle = PINNED_GHC.parent.parent
    gen_build = (
        oracle / "stage2" / "build" / "host" / "aarch64-apple-darwin"
        / "ghc-internal-9.1400.0" / "build"
    )
    src_dir = PINNED_SOURCE / "libraries" / "ghc-internal" / "src"
    gen_include = gen_build / "include"
    cabal_macros = gen_build / "autogen" / "cabal_macros.h"
    src_include = src_dir.parent / "include"
    rts_include = oracle / "lib" / "aarch64-apple-darwin" / "rts-1.0.3" / "include"
    ghc_libdir = oracle / "lib"
    if not (
        gen_build.is_dir()
        and (gen_build / "GHC" / "Internal" / "Prim.hs").is_file()
        and gen_include.is_dir()
        and cabal_macros.is_file()
        and src_include.is_dir()
        and rts_include.is_dir()
        and ghc_libdir.is_dir()
    ):
        return None
    return {
        "gen_build": os.path.abspath(gen_build),
        "src_dir": os.path.abspath(src_dir),
        "gen_include": os.path.abspath(gen_include),
        "cabal_macros": os.path.abspath(cabal_macros),
        "src_include": os.path.abspath(src_include),
        "rts_include": os.path.abspath(rts_include),
        "ghc_libdir": os.path.abspath(ghc_libdir),
    }

# (filename, unit_id, src_root_rel, module_name)
CLOSURE_SPECS: list[tuple[str, str, str, str]] = [
    # ghc-internal
    ("GHC.Internal.Conc.Bound.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Conc.Bound"),
    ("GHC.Internal.Control.Arrow.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Arrow"),
    ("GHC.Internal.Control.Category.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Category"),
    ("GHC.Internal.Control.Monad.ST.Lazy.Imp.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.ST.Lazy.Imp"),
    ("GHC.Internal.Control.Monad.ST.Lazy.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.ST.Lazy"),
    ("GHC.Internal.Control.Monad.Zip.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.Zip"),
    ("GHC.Internal.Data.List.NonEmpty.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.List.NonEmpty"),
    ("GHC.Internal.Data.STRef.Strict.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.STRef.Strict"),
    ("GHC.Internal.Data.Unique.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.Unique"),
    ("GHC.Internal.Desugar.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Desugar"),
    ("GHC.Internal.Foreign.Concurrent.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Foreign.Concurrent"),
    ("GHC.Internal.OverloadedLabels.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.OverloadedLabels"),
    ("GHC.Internal.Records.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Records"),
    ("GHC.Internal.StaticPtr.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.StaticPtr"),
    # base-4.22.0.0 (prefixed filenames)
    ("base-4.22.0.0_Control.Applicative.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Applicative"),
    ("base-4.22.0.0_Data.Array.Byte.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Array.Byte"),
    ("base-4.22.0.0_Data.Bifoldable.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bifoldable"),
    ("base-4.22.0.0_Data.Bifunctor.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bifunctor"),
    ("base-4.22.0.0_Data.Bitraversable.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bitraversable"),
    ("base-4.22.0.0_Data.Char.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Char"),
    ("base-4.22.0.0_Data.List.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.List"),
    ("base-4.22.0.0_Data.Ratio.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Ratio"),
    ("base-4.22.0.0_Data.Semigroup.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Semigroup"),
    ("base-4.22.0.0_System.IO.Unsafe.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.IO.Unsafe"),
    ("base-4.22.0.0_System.Mem.Weak.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Mem.Weak"),
    # base-4.22.0.0 (unprefixed filenames)
    ("Control.Arrow.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Arrow"),
    ("Control.Category.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Category"),
    ("Control.Concurrent.Chan.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.Chan"),
    ("Control.Concurrent.QSem.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.QSem"),
    ("Control.Concurrent.QSemN.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.QSemN"),
    ("Control.Concurrent.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent"),
    ("Control.Monad.ST.Lazy.Safe.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Lazy.Safe"),
    ("Control.Monad.ST.Lazy.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Lazy"),
    ("Control.Monad.ST.Safe.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Safe"),
    ("Control.Monad.ST.Strict.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Strict"),
    ("Control.Monad.ST.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST"),
    ("Data.Bifoldable1.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bifoldable1"),
    ("Data.Complex.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Complex"),
    ("Data.Fixed.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Fixed"),
    ("Data.Foldable1.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Foldable1"),
    ("Data.Functor.Classes.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Classes"),
    ("Data.Functor.Compose.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Compose"),
    ("Data.Functor.Contravariant.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Contravariant"),
    ("Data.Functor.Product.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Product"),
    ("Data.Functor.Sum.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Sum"),
    ("Data.List.NonEmpty.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.List.NonEmpty"),
    ("Data.STRef.Lazy.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.STRef.Lazy"),
    ("Data.STRef.Strict.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.STRef.Strict"),
    ("Foreign.Concurrent.jstg.json", "base-4.22.0.0", "libraries/base/src", "Foreign.Concurrent"),
    ("GHC.OverloadedLabels.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.OverloadedLabels"),
    ("GHC.Records.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.Records"),
    ("GHC.StaticPtr.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.StaticPtr"),
    ("System.Console.GetOpt.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Console.GetOpt"),
    ("System.Timeout.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Timeout"),
    ("Text.Printf.jstg.json", "base-4.22.0.0", "libraries/base/src", "Text.Printf"),
    # deepseq-1.5.1.0
    ("Control.DeepSeq.jstg.json", "deepseq-1.5.1.0", "libraries/deepseq", "Control.DeepSeq"),
    # array-0.5.8.0
    ("Data.Array.Base.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Base"),
    ("Data.Array.IArray.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IArray"),
    ("Data.Array.IO.Internals.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IO.Internals"),
    ("Data.Array.IO.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IO.Safe"),
    ("Data.Array.IO.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IO"),
    ("Data.Array.MArray.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.MArray.Safe"),
    ("Data.Array.MArray.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.MArray"),
    ("Data.Array.ST.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.ST.Safe"),
    ("Data.Array.ST.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.ST"),
    ("Data.Array.Unboxed.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Unboxed"),
    ("Data.Array.Unsafe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Unsafe"),
    ("Data.Array.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array"),
    # ghc-experimental-9.1400.0
    ("GHC.TypeLits.Experimental.jstg.json", "ghc-experimental-9.1400.0", "libraries/ghc-experimental/src", "GHC.TypeLits.Experimental"),
    ("GHC.TypeNats.Experimental.jstg.json", "ghc-experimental-9.1400.0", "libraries/ghc-experimental/src", "GHC.TypeNats.Experimental"),
]


def _doc_module_name(doc: object) -> str | None:
    """Extract the module name from a `.jstg.json` document.

    Frontend-emitted documents nest it as ``{"module": {"name": M, ...}}``.
    """
    if not isinstance(doc, dict):
        return None
    mod = doc.get("module")
    if isinstance(mod, dict):
        name = mod.get("name")
        return name if isinstance(name, str) else None
    return mod if isinstance(mod, str) else None


def check_closure_agrees(build: Path | None = None) -> list[str]:
    """Mirror `Main.agree` over boot + testsuite-closure documents.

    Indexes `interface.hash` by module name across
    `<build>/boot-archive/docs` and `<build>/testsuite-closure`, then
    reports every same-unit `interface.imports` entry whose recorded hash
    disagrees with the referenced module's document (the compiler's
    deliberate "compiled against another version" refusal). Read-only:
    documents are never rewritten — a stale closure document is rebuilt
    from source, never hash-edited. Returns the mismatch descriptions
    (empty when the program agrees).
    """
    build_dir = (build if build is not None else (ROOT / ".build")).resolve()
    boot_docs = build_dir / "boot-archive" / "docs"
    closure = build_dir / "testsuite-closure"
    hashes: dict[str, tuple[str | None, str]] = {}
    for directory in (boot_docs, closure):
        if not directory.is_dir():
            continue
        for path in sorted(directory.glob("*.jstg.json")):
            try:
                doc = json.loads(path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                continue
            if not isinstance(doc, dict):
                continue
            name = _doc_module_name(doc)
            mod = doc.get("module")
            unit = None
            if isinstance(mod, dict):
                mod_unit = mod.get("unit")
                unit = mod_unit if isinstance(mod_unit, str) else None
            if unit is None and isinstance(doc.get("unit"), str):
                unit = doc["unit"]
            iface = doc.get("interface")
            digest = iface.get("hash") if isinstance(iface, dict) else None
            if isinstance(name, str) and isinstance(digest, str):
                hashes[name] = (unit, digest)
    mismatches: list[str] = []
    for directory in (boot_docs, closure):
        if not directory.is_dir():
            continue
        for path in sorted(directory.glob("*.jstg.json")):
            try:
                doc = json.loads(path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                continue
            if not isinstance(doc, dict):
                continue
            name = _doc_module_name(doc)
            mod = doc.get("module")
            unit = None
            if isinstance(mod, dict):
                mod_unit = mod.get("unit")
                unit = mod_unit if isinstance(mod_unit, str) else None
            if unit is None and isinstance(doc.get("unit"), str):
                unit = doc["unit"]
            iface = doc.get("interface")
            imports = iface.get("imports") if isinstance(iface, dict) else None
            if not isinstance(imports, list):
                continue
            for imp in imports:
                if not isinstance(imp, dict):
                    continue
                dep = imp.get("module")
                recorded = imp.get("hash")
                if not isinstance(dep, str) or not isinstance(recorded, str):
                    continue
                target = hashes.get(dep)
                if target is None:
                    continue
                dep_unit, dep_hash = target
                if dep_unit == unit and dep_hash != recorded:
                    mismatches.append(
                        f"{name}: compiled against another version of module"
                        f" {dep} (records {recorded}, document has {dep_hash})"
                    )
    return mismatches


def ensure_testsuite_closure(build: Path | None = None) -> Path:
    """Ensure all 70 closure `.jstg.json` files exist in `<build>/testsuite-closure`."""
    build_dir = (build if build is not None else (ROOT / ".build")).resolve()
    closure_dir = build_dir / "testsuite-closure"
    closure_dir.mkdir(parents=True, exist_ok=True)
    missing = [
        spec for spec in CLOSURE_SPECS
        if not (closure_dir / spec[0]).is_file()
    ]
    if not missing:
        return closure_dir

    frontend = build_dir / "boot-archive/frontend/bin/ghc-jvm-frontend"
    if not frontend.is_file():
        frontend = build_dir / "frontend/bin/ghc-jvm-frontend"
    if not frontend.is_file() or not PINNED_SOURCE.is_dir():
        return closure_dir

    with tempfile.TemporaryDirectory(prefix="ghc-jvm-closure-") as tmp:
        tmp_path = Path(tmp)
        stage_out = tmp_path / "out"
        stage_out.mkdir(parents=True, exist_ok=True)
        obj_dir = tmp_path / "obj"
        obj_dir.mkdir(parents=True, exist_ok=True)

        # Per-package default flags from the pinned `.cabal` files: every
        # package defaults to Haskell2010, and base additionally defaults
        # to NoImplicitPrelude (without it, compiling base sources from
        # scratch fails with ambiguous Prelude occurrences, e.g. GHC.List).
        def _plain_flags(unit_id: str) -> list[str]:
            flags = ["-XHaskell2010"]
            if unit_id == "base-4.22.0.0":
                flags.append("-XNoImplicitPrelude")
            return flags

        def _build_plain(out_name: str, unit_id: str, src_root: Path, hs_path: Path, mod_name: str) -> None:
            # -O1 matches the .build/boot-archive/docs profile (and the
            # upstream .hi files test Mains are compiled against): -O0
            # documents lack the specializations (-O1 workers such as
            # GHC.TypeNats.Experimental.$s^_$spowImpl) that test programs
            # reference, failing admission with "program binding not found".
            argv = [
                str(frontend),
                "--jstg-out", str(stage_out),
                "-O1",
                "-no-link",
                "-this-unit-id", unit_id,
                *_plain_flags(unit_id),
                f"-i{src_root}",
                f"-I{src_root}/include",
                "-outputdir", str(obj_dir),
                str(hs_path),
            ]
            subprocess.run(argv, check=True, capture_output=True, text=True, timeout=300)
            emitted = stage_out / f"{mod_name}.jstg.json"
            if emitted.is_file():
                shutil.move(str(emitted), str(closure_dir / out_name))

        def _build_oot_batch(
            unit_id: str, batch: list[tuple[str, str, Path, str]]
        ) -> None:
            # One frontend invocation for a whole out-of-tree unit: GHC
            # orders the batch's same-unit dependencies internally, so the
            # recorded same-unit interface hashes are the freshly built
            # documents' own hashes by construction. Cross-unit imports
            # resolve to the installed -O1 `.hi` files, as for in-tree
            # specs. -O1 matches the boot profile throughout.
            targets = [
                str(src_root / (mod_name.replace(".", "/") + ".hs"))
                for _out_name, _unit, src_root, mod_name in batch
            ]
            argv = [
                str(frontend),
                "--jstg-out", str(stage_out),
                "-O1",
                "-no-link",
                "-this-unit-id", unit_id,
                *_plain_flags(unit_id),
                f"-i{batch[0][2]}",
                f"-I{batch[0][2]}/include",
                "-outputdir", str(obj_dir),
                *targets,
            ]
            subprocess.run(argv, check=True, capture_output=True, text=True, timeout=600)
            for out_name, _unit, _src_root, mod_name in batch:
                emitted = stage_out / f"{mod_name}.jstg.json"
                if emitted.is_file():
                    shutil.move(str(emitted), str(closure_dir / out_name))

        internal = [s for s in missing if s[1] == "ghc-internal"]
        others = [s for s in missing if s[1] != "ghc-internal"]
        oot_batches: dict[str, list[tuple[str, str, Path, str]]] = {}
        for out_name, unit_id, src_rel, mod_name in others:
            src_root = PINNED_SOURCE / src_rel
            hs_path = src_root / (mod_name.replace(".", "/") + ".hs")
            if hs_path.is_file():
                _build_plain(out_name, unit_id, src_root, hs_path, mod_name)
                continue
            # Out-of-tree package (array/deepseq): batch per unit below.
            oot_root = _oot_src_root(unit_id, src_rel, mod_name)
            if oot_root is None:
                continue
            oot_batches.setdefault(unit_id, []).append(
                (out_name, unit_id, oot_root, mod_name)
            )
        for unit_id, batch in oot_batches.items():
            _build_oot_batch(unit_id, batch)

        internal_targets: list[tuple[str, str, Path, Path]] = []
        for out_name, unit_id, src_rel, mod_name in internal:
            src_root = PINNED_SOURCE / src_rel
            hs_path = src_root / (mod_name.replace(".", "/") + ".hs")
            if hs_path.is_file():
                internal_targets.append((out_name, mod_name, src_root, hs_path))
        if internal_targets:
            recipe = _ghc_internal_recipe()
            if recipe is None:
                for out_name, mod_name, src_root, hs_path in internal_targets:
                    _build_plain(out_name, "ghc-internal", src_root, hs_path, mod_name)
            else:
                # Generated-first sources (a .hsc module would only exist
                # preprocessed under the generated build dir).
                targets: list[str] = []
                for _out_name, mod_name, _src_root, hs_path in internal_targets:
                    rel = mod_name.replace(".", "/") + ".hs"
                    gen_hs = Path(recipe["gen_build"]) / rel
                    targets.append(str(gen_hs if gen_hs.is_file() else hs_path))
                argv = [
                    str(frontend),
                    "--ghc-libdir", recipe["ghc_libdir"],
                    "--jstg-out", str(stage_out),
                    # -O1 matches the .build/boot-archive/docs profile so
                    # interface hashes agree with the boot documents.
                    "-O1",
                    "-no-link",
                    "-this-unit-id", "ghc-internal",
                    "-i" + recipe["gen_build"],
                    "-i" + recipe["src_dir"],
                    "-i" + recipe["gen_build"] + "/autogen",
                    "-XHaskell2010", "-XNoImplicitPrelude",
                    "-Wcompat", "-Wnoncanonical-monad-instances",
                    "-DBIGNUM_NATIVE",
                    "-I" + recipe["src_include"],
                    "-I" + recipe["gen_include"],
                    "-I" + recipe["rts_include"],
                    "-optP-include", "-optP" + recipe["cabal_macros"],
                    "-outputdir", str(obj_dir),
                    *targets,
                ]
                subprocess.run(argv, check=True, capture_output=True, text=True, timeout=600)
                for out_name, mod_name, _src_root, _hs_path in internal_targets:
                    emitted = stage_out / f"{mod_name}.jstg.json"
                    if emitted.is_file():
                        shutil.move(str(emitted), str(closure_dir / out_name))
    # Newly compiled documents stand as emitted: every module is compiled
    # at -O1 against the installed -O1 `.hi` interfaces, so the recorded
    # dependency hashes already agree with the boot documents (Main.agree).
    # Stale documents are rebuilt from source, never hash-edited.
    return closure_dir


if __name__ == "__main__":
    out = ensure_testsuite_closure()
    mismatches = check_closure_agrees()
    print(f"testsuite-closure ready: {len(list(out.glob('*.jstg.json')))} modules in {out} ({len(mismatches)} interface mismatches)")
    for mismatch in mismatches:
        print(f"mismatch: {mismatch}")
    raise SystemExit(1 if mismatches else 0)
