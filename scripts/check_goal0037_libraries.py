#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Build and run the standalone Goal 0037 library and production RTS checks."""
from __future__ import annotations

import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SOURCES = ("ghcd", "codegen", "plan", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc", "driver")
PATTERNS = ("mstg/JvmProduction*Check.hs", "mstg/G37Lib*Check.hs",
            "plan/ModuleBindingKindBottomPlan52Check.hs",
            "mstg/StgMultiTargetWasm*Check.hs", "llvm/G37Lib*Check.hs",
            "wasmgc/WasmGcWholeModuleLibCheck.hs")


def linux_verifiers(check: str) -> list[str]:
    """The systemd user manager has its own PATH outside the Nix shell."""
    if check != "G37LibLlvmNumIntCheck":
        return []
    bins = []
    for tool in ("opt", "llvm-bcanalyzer"):
        found = shutil.which(tool)
        if not found:
            raise SystemExit(f"{check} requires {tool} in the pinned LLVM shell")
        binary = Path(found).resolve(strict=True)
        if not binary.is_relative_to("/nix/store") or binary.name != tool:
            raise SystemExit(f"Expected a Nix LLVM executable for {tool}, found {binary}")
        bins.append(binary.parent)
    if bins[0] != bins[1]:
        raise SystemExit("LLVM verifiers must come from the same Nix bin directory")
    return [f"--setenv=PATH={bins[0]}"]


def run_check(exe: Path) -> None:
    if sys.platform == "darwin":
        import jvm_sandbox
        result = jvm_sandbox.launch([str(exe)], readable=[], timeout=75, cpu_seconds=60, jdk=None)
        if result.status or result.ended:
            sys.stderr.buffer.write(result.stdout + result.stderr)
            raise SystemExit(f"{exe.name}: {result.ended or result.status}")
    elif sys.platform == "linux":
        # Expose just this executable from the project. A host without
        # delegated user namespaces must refuse rather than run unconfined.
        subprocess.run([
            "systemd-run", "--user", "--quiet", "--pipe", "--wait", "--collect",
            *linux_verifiers(exe.name),
            "-p", "PrivateNetwork=yes", "-p", "PrivateTmp=yes", "-p", "ProtectHome=yes",
            "-p", "ProtectSystem=strict", "-p", "NoNewPrivileges=yes",
            "-p", "RestrictAddressFamilies=AF_UNIX", "-p", "MemoryMax=768M",
            "-p", "TasksMax=32", "-p", "RuntimeMaxSec=75", "-p", "LimitCPU=60",
            "-p", f"TemporaryFileSystem={ROOT}:ro", "-p", f"BindReadOnlyPaths={exe}",
            "--", str(exe),
        ], check=True, timeout=90, stdin=subprocess.DEVNULL)
    else:
        raise SystemExit("No test sandbox configured on this platform")


def main() -> None:
    ghc = os.environ.get("PINNED_GHC", "ghc")
    version = subprocess.check_output([ghc, "--numeric-version"], text=True, timeout=15).strip()
    if version.split(".")[:2] != ["9", "14"]:
        raise SystemExit(f"Expected GHC 9.14, found {version}")
    sources = []
    for pattern in PATTERNS:
        matches = sorted((ROOT / "native-hs").glob(pattern))
        if not matches:
            raise SystemExit(f"Missing checks for {pattern}")
        sources.extend(matches)
    requested = set(sys.argv[1:])
    missing = requested.difference(src.stem for src in sources)
    if missing:
        raise SystemExit(f"Unknown checks: {sorted(missing)}")
    if sys.platform == "linux":
        for source in sources:
            if not requested or source.stem in requested:
                linux_verifiers(source.stem)
    includes = os.pathsep.join("native-hs/" + name for name in SOURCES)
    build = ROOT / ".build" / "goal0037"
    build.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=build, prefix="library-checks-") as tmp:
        obj = Path(tmp)
        flags = [ghc, "--make", "-v0", "-O0", "-j2", "-threaded", "-outputdir", tmp,
                 "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                 "-Wincomplete-record-updates", "-Wredundant-constraints",
                 "-Wmissing-export-lists", "-Wno-name-shadowing", "-Wno-identities",
                 "-XTupleSections", "-XScopedTypeVariables", "-i" + includes]
        if sys.platform == "linux":
            if os.environ.get("OPENSSL_LIB_DIR"):
                flags.append("-L" + os.environ["OPENSSL_LIB_DIR"])
            flags.append("-lcrypto")
        for source in sources:
            if requested and source.stem not in requested:
                continue
            # All checks are standalone Main modules. Reuse the compiler
            # library within this run, but never another check's entry point.
            for name in ("Main.hi", "Main.o"):
                (obj / name).unlink(missing_ok=True)
            exe = obj / source.stem
            print(f"Checking {source.stem}", flush=True)
            subprocess.run([*flags, str(source.relative_to(ROOT)), "-o", str(exe)],
                           cwd=ROOT, timeout=600, check=True, stdin=subprocess.DEVNULL)
            run_check(exe)
            exe.unlink()


if __name__ == "__main__":
    main()
