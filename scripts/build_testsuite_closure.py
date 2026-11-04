#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic builder for `.build/testsuite-closure/*.jstg.json` (Goal 0035).

Ensures the 50 extra boot/base/deepseq/array JSTG closure modules used by
`UpstreamTestsuiteBatchDriver` during the stock GHC 9.14 testsuite campaign
exist under `<build>/testsuite-closure/`. When all 50 documents are already
present on disk, `ensure_testsuite_closure` is a zero-cost no-op. When any
are missing (e.g., on a clean `.build/` tree), they are compiled
deterministically from the pinned GHC 9.14 source tree using the pinned
`ghc-jvm-frontend`.
"""
from __future__ import annotations

import shutil
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PINNED_SOURCE = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")

# (filename, unit_id, src_root_rel, module_name)
CLOSURE_SPECS: list[tuple[str, str, str, str]] = [
    # ghc-internal
    ("GHC.Internal.Conc.Bound.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Conc.Bound"),
    ("GHC.Internal.Control.Monad.ST.Lazy.Imp.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.ST.Lazy.Imp"),
    ("GHC.Internal.Control.Monad.ST.Lazy.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.ST.Lazy"),
    ("GHC.Internal.Control.Monad.Zip.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.Zip"),
    ("GHC.Internal.Data.List.NonEmpty.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.List.NonEmpty"),
    ("GHC.Internal.Data.STRef.Strict.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.STRef.Strict"),
    ("GHC.Internal.Data.Unique.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.Unique"),
    ("GHC.Internal.Foreign.Concurrent.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Foreign.Concurrent"),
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
    ("Control.Concurrent.Chan.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.Chan"),
    ("Control.Concurrent.QSem.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.QSem"),
    ("Control.Concurrent.QSemN.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.QSemN"),
    ("Control.Concurrent.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent"),
    ("Control.Monad.ST.Lazy.Safe.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Lazy.Safe"),
    ("Control.Monad.ST.Lazy.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Lazy"),
    ("Control.Monad.ST.Safe.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Safe"),
    ("Control.Monad.ST.Strict.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Strict"),
    ("Control.Monad.ST.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST"),
    ("Data.Complex.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Complex"),
    ("Data.Fixed.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Fixed"),
    ("Data.List.NonEmpty.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.List.NonEmpty"),
    ("Data.STRef.Lazy.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.STRef.Lazy"),
    ("Data.STRef.Strict.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.STRef.Strict"),
    ("Foreign.Concurrent.jstg.json", "base-4.22.0.0", "libraries/base/src", "Foreign.Concurrent"),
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
]


def ensure_testsuite_closure(build: Path | None = None) -> Path:
    """Ensure all 50 closure `.jstg.json` files exist in `<build>/testsuite-closure`."""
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
        for out_name, unit_id, src_rel, mod_name in missing:
            src_root = PINNED_SOURCE / src_rel
            hs_path = src_root / (mod_name.replace(".", "/") + ".hs")
            if not hs_path.is_file():
                continue
            stage_out = tmp_path / "out"
            stage_out.mkdir(parents=True, exist_ok=True)
            argv = [
                str(frontend),
                "--jstg-out", str(stage_out),
                "-O0",
                "-c",
                "-this-unit-id", unit_id,
                f"-i{src_root}",
                f"-I{src_root}/include",
                "-outputdir", str(tmp_path / "obj"),
                str(hs_path),
            ]
            subprocess.run(argv, check=True, capture_output=True, text=True, timeout=120)
            emitted = stage_out / f"{mod_name}.jstg.json"
            if emitted.is_file():
                shutil.move(str(emitted), str(closure_dir / out_name))
    return closure_dir


if __name__ == "__main__":
    out = ensure_testsuite_closure()
    print(f"testsuite-closure ready: {len(list(out.glob('*.jstg.json')))} modules in {out}")
