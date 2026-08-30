#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E1-E5 plus P-DET-OPTP-OUT-STABLE host wrap (review e318414 MAY).

P-DET-STOREDIR E1: --store-dir -> $out/cabal-store/stageN.
P-DET-BUILDDIR E2: --builddir -> $out/stageN.
P-DET-C-FILEMAP E3: on cabal build, --ghc-options
-optc-ffile-prefix-map=${NIX_BUILD_TOP}=/build.
P-DET-HOST-GHC-FARM E4 (review 282137c): dedicated $out/e4-host-ghc/bin
wrap dir with sibling tool farm. Do NOT pass --with-hc-pkg or
--with-build-hc-pkg. realpath every stage1 tool onto
$out/cabal-store/stage1 before writing the ghc script or any symlink.
P-DET-OPTP-OUT-STABLE: host wrap execs nix/optp_out_stable.py
(--real-ghc --out) which prepends -fobject-determinism and rewrites
$out -optP files to a stable relative shadow. DX1 fwrite is removed.
Never CLI --ghc-options fwrite. Never add -I. / -iquote .
Rev48: bootstrap GHC 9.8.4 is wrapped at $out/e4-bootstrap-ghc/bin for
the same optp out-rooted cpp stabilize path with --no-object-determinism
(9.8.4 rejects -fobject-determinism). Rev49 host routing: the same farm
also rewrites bootstrap --with-compiler (stage1 host Cabal), not only
--with-build-compiler. No recursive wrap. Do not add E6-E7 knobs.
"""
from __future__ import annotations

import os
import shutil
import sys

WRAP_BIN_REL = os.path.join("e4-host-ghc", "bin")
WRAP_BOOTSTRAP_BIN_REL = os.path.join("e4-bootstrap-ghc", "bin")
OBJDET = "-fobject-determinism"
FWRITE = "-fwrite-if-self-recomp-flags"
NONCE_NEEDLE = "/nix/var/nix/builds/"
STAGE1_STORE_PREFIX = os.path.join("cabal-store", "stage1")

# Cabal 3.17 compilerProgramDb guessToolFromGhcPath names.
CABAL_GUESSED_FROM_GHC = ("ghc-pkg", "hsc2hs", "haddock", "hpc", "runghc")
CABAL_REQUIRED_FROM_GHC = ("ghc-pkg",)

# Realized E3 stage1 bindir (xikqjf9z cabal-store/stage1/.../bin),
# excluding ghc which becomes the wrap script.
STAGE1_BIN_SIBLINGS = (
    "deriveConstants",
    "genapply",
    "genprimopcode",
    "ghc-pkg",
    "ghc-toolchain-bin",
    "hsc2hs",
    "unlit",
)


def map_store_dir(val: str, out: str) -> str:
    posix = val.replace("\\", "/").rstrip("/")
    if posix.endswith("/stage1/store"):
        return os.path.join(out, "cabal-store", "stage1")
    if posix.endswith("/stage2/store"):
        return os.path.join(out, "cabal-store", "stage2")
    if posix.endswith("/stage3/store"):
        return os.path.join(out, "cabal-store", "stage3")
    return os.path.join(out, "cabal-store")


def map_builddir(val: str, out: str) -> str:
    posix = val.replace("\\", "/").rstrip("/")
    if posix.endswith("/stage1"):
        return os.path.join(out, "stage1")
    if posix.endswith("/stage2"):
        return os.path.join(out, "stage2")
    if posix.endswith("/stage3"):
        return os.path.join(out, "stage3")
    return os.path.join(out, "stage")


def rewrite_argv(argv: list[str], out: str) -> list[str]:
    new: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--store-dir" and i + 1 < len(argv):
            dest = map_store_dir(argv[i + 1], out)
            new.extend(["--store-dir", dest])
            i += 2
            continue
        if arg.startswith("--store-dir="):
            dest = map_store_dir(arg.split("=", 1)[1], out)
            new.append("--store-dir=" + dest)
            i += 1
            continue
        if arg == "--builddir" and i + 1 < len(argv):
            dest = map_builddir(argv[i + 1], out)
            new.extend(["--builddir", dest])
            i += 2
            continue
        if arg.startswith("--builddir="):
            dest = map_builddir(arg.split("=", 1)[1], out)
            new.append("--builddir=" + dest)
            i += 1
            continue
        new.append(arg)
        i += 1
    return new


def c_filemap_flag(nix_build_top: str) -> str:
    top = nix_build_top.replace("\\", "/").rstrip("/")
    return f"-optc-ffile-prefix-map={top}=/build"


def is_build_invocation(argv: list[str]) -> bool:
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg in (
            "--store-dir",
            "--builddir",
            "--logs-dir",
            "--ghc-options",
            "--project-file",
            "--with-compiler",
            "--with-build-compiler",
            "--with-hc-pkg",
            "--with-build-hc-pkg",
            "--remote-repo-cache",
        ) and i + 1 < len(argv):
            i += 2
            continue
        if arg.startswith("--"):
            i += 1
            continue
        if arg == "build":
            return True
        i += 1
    return False


def inject_c_filemap(argv: list[str], nix_build_top: str) -> list[str]:
    if not is_build_invocation(argv):
        return list(argv)
    flag = c_filemap_flag(nix_build_top)
    if flag in argv:
        return list(argv)
    return [*argv, "--ghc-options", flag]


def object_determinism_flag() -> str:
    return OBJDET


def contains_sandbox_nonce(path: str) -> bool:
    return NONCE_NEEDLE in path.replace("\\", "/")


def _flag_value(argv: list[str], name: str) -> str | None:
    i = 0
    prefix = name + "="
    while i < len(argv):
        arg = argv[i]
        if arg == name:
            if i + 1 >= len(argv):
                return None
            val = argv[i + 1]
            if val == "" or val.startswith("-"):
                return None
            return val
        if arg.startswith(prefix):
            val = arg.split("=", 1)[1]
            return None if val == "" else val
        i += 1
    return None


def with_compiler_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-compiler")


def with_build_compiler_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-build-compiler")


def with_hc_pkg_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-hc-pkg")


def with_build_hc_pkg_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-build-hc-pkg")


def wrap_bin_dir(out: str) -> str:
    return os.path.join(out, WRAP_BIN_REL)


def wrap_ghc_path(out: str) -> str:
    return os.path.join(wrap_bin_dir(out), "ghc")


def bootstrap_wrap_bin_dir(out: str) -> str:
    return os.path.join(out, WRAP_BOOTSTRAP_BIN_REL)


def bootstrap_wrap_ghc_path(out: str) -> str:
    return os.path.join(bootstrap_wrap_bin_dir(out), "ghc")


def is_wrap_ghc_path(path: str | None, out: str) -> bool:
    if path is None:
        return False
    return os.path.normpath(path) == os.path.normpath(wrap_ghc_path(out))


def is_bootstrap_wrap_ghc_path(path: str | None, out: str) -> bool:
    if path is None:
        return False
    return os.path.normpath(path) == os.path.normpath(bootstrap_wrap_ghc_path(out))


def is_bootstrap_ghc984(path: str | None) -> bool:
    """True for nixpkgs/bootstrap GHC 9.8.4 ghc binary paths."""
    if path is None:
        return False
    posix = path.replace("\\", "/").strip().rstrip("/")
    if not posix.endswith("/bin/ghc"):
        return False
    if "/e4-host-ghc/" in posix or "/e4-bootstrap-ghc/" in posix:
        return False
    return "ghc-9.8.4" in posix


def is_stage1_ghc14_given(path: str | None) -> bool:
    """True for Makefile GHC1 / E1-E2 store paths. False for wrap dir and 9.8.4."""
    if path is None:
        return False
    posix = path.replace("\\", "/").strip().rstrip("/")
    if not posix.endswith("/bin/ghc"):
        return False
    if "ghc-9.8.4" in posix:
        return False
    if "/e4-host-ghc/" in posix or "/e4-bootstrap-ghc/" in posix:
        return False
    if "/stage1/store/" in posix:
        return True
    if "/cabal-store/stage1/" in posix:
        return True
    return False


def cabal_store_stage1_prefix(out: str) -> str:
    return os.path.realpath(os.path.join(out, STAGE1_STORE_PREFIX))


def resolve_stage1_realpath(given: str | None, out: str) -> str | None:
    """realpath onto $out/cabal-store/stage1. None if nonce remains or prefix misses."""
    if given is None:
        return None
    try:
        real = os.path.realpath(given)
    except OSError:
        return None
    if contains_sandbox_nonce(real):
        return None
    prefix = cabal_store_stage1_prefix(out)
    posix_real = real.replace("\\", "/")
    posix_prefix = prefix.replace("\\", "/").rstrip("/")
    if posix_real == posix_prefix or posix_real.startswith(posix_prefix + "/"):
        return real
    return None


def _replace_flag(argv: list[str], name: str, new_val: str) -> list[str]:
    new: list[str] = []
    i = 0
    prefix = name + "="
    replaced = False
    while i < len(argv):
        arg = argv[i]
        if arg == name and i + 1 < len(argv):
            new.extend([name, new_val])
            i += 2
            replaced = True
            continue
        if arg.startswith(prefix):
            new.append(prefix + new_val)
            i += 1
            replaced = True
            continue
        new.append(arg)
        i += 1
    if not replaced:
        new.extend([name, new_val])
    return new


def strip_object_determinism_ghc_options(argv: list[str]) -> list[str]:
    new: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--ghc-options" and i + 1 < len(argv) and argv[i + 1] == OBJDET:
            i += 2
            continue
        if arg == "--ghc-options=" + OBJDET:
            i += 1
            continue
        new.append(arg)
        i += 1
    return new


def plan_host_farm(argv: list[str], out: str) -> list[str]:
    """Pure argv transform. Never adds --with-hc-pkg. No IO."""
    if not is_build_invocation(argv):
        return list(argv)
    compiler = with_compiler_value(argv)
    if is_wrap_ghc_path(compiler, out):
        return strip_object_determinism_ghc_options(list(argv))
    if not is_stage1_ghc14_given(compiler):
        return list(argv)
    new = strip_object_determinism_ghc_options(list(argv))
    new = _replace_flag(new, "--with-compiler", wrap_ghc_path(out))
    return new


def optp_helper_src() -> str:
    env = os.environ.get("GHC_JVM_OPTP_HELPER", "")
    if env:
        if not os.path.isfile(env):
            raise ValueError("GHC_JVM_OPTP_HELPER is not a file")
        if contains_sandbox_nonce(env):
            raise ValueError("GHC_JVM_OPTP_HELPER has sandbox nonce")
        return os.path.realpath(env)
    sibling = os.path.join(
        os.path.dirname(os.path.abspath(__file__)), "optp_out_stable.py"
    )
    if os.path.isfile(sibling):
        real = os.path.realpath(sibling)
        if contains_sandbox_nonce(real):
            raise ValueError("optP helper sibling has sandbox nonce")
        return real
    raise ValueError("optP helper path missing")


def paths_placeholder_src() -> str:
    """051000Z: Option A module must sit beside optp in e4-*-ghc/bin."""
    env = os.environ.get("GHC_JVM_PATHS_OUT_PLACEHOLDER", "")
    if env:
        if not os.path.isfile(env):
            raise ValueError("GHC_JVM_PATHS_OUT_PLACEHOLDER is not a file")
        if contains_sandbox_nonce(env):
            raise ValueError("GHC_JVM_PATHS_OUT_PLACEHOLDER has sandbox nonce")
        return os.path.realpath(env)
    sibling = os.path.join(
        os.path.dirname(os.path.abspath(__file__)), "paths_out_placeholder.py"
    )
    if os.path.isfile(sibling):
        real = os.path.realpath(sibling)
        if contains_sandbox_nonce(real):
            raise ValueError("paths placeholder sibling has sandbox nonce")
        return real
    raise ValueError("paths placeholder path missing")


def tool_paths_normalize_src() -> str:
    """162500Z T1: tool Paths normalize module beside optp in e4-*-ghc/bin."""
    env = os.environ.get("GHC_JVM_TOOL_PATHS_NORMALIZE", "")
    if env:
        if not os.path.isfile(env):
            raise ValueError("GHC_JVM_TOOL_PATHS_NORMALIZE is not a file")
        if contains_sandbox_nonce(env):
            raise ValueError("GHC_JVM_TOOL_PATHS_NORMALIZE has sandbox nonce")
        return os.path.realpath(env)
    sibling = os.path.join(
        os.path.dirname(os.path.abspath(__file__)), "tool_paths_out_normalize.py"
    )
    if os.path.isfile(sibling):
        real = os.path.realpath(sibling)
        if contains_sandbox_nonce(real):
            raise ValueError("tool paths normalize sibling has sandbox nonce")
        return real
    raise ValueError("tool paths normalize path missing")


def _copy_byte_identical(src: str, dest: str, label: str) -> None:
    shutil.copyfile(src, dest)
    with open(src, "rb") as fh:
        src_bytes = fh.read()
    with open(dest, "rb") as fh:
        dest_bytes = fh.read()
    if dest_bytes != src_bytes:
        raise ValueError(f"{label}: copy is not byte-identical")


def wrapper_script(
    real_ghc: str,
    helper: str,
    out: str,
    python: str,
    *,
    no_object_determinism: bool = False,
) -> str:
    if contains_sandbox_nonce(real_ghc):
        raise ValueError("wrapper_script: real_ghc still contains sandbox nonce")
    for part in (real_ghc, helper, out, python):
        if FWRITE in part:
            raise ValueError("wrapper_script: fwrite leaked into wrapper identity")
        if "\x00" in part or "\n" in part:
            raise ValueError("wrapper_script: unsafe character in wrapper path")
        if not part.startswith("/"):
            raise ValueError("wrapper_script: paths must be absolute")
    extra = ' --no-object-determinism' if no_object_determinism else ""
    return (
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{python}" "{helper}" --real-ghc "{real_ghc}" --out "{out}"'
        f'{extra} -- "$@"\n'
    )


def sibling_names(real_ghc: str) -> list[str]:
    directory = os.path.dirname(real_ghc)
    names: list[str] = []
    try:
        entries = os.listdir(directory)
    except OSError:
        return names
    for name in sorted(entries):
        if name in {"ghc", "ghc.py"}:
            continue
        names.append(name)
    return names


def materialize_host_farm(given_ghc: str, wrap_bin: str, out: str) -> dict:
    """Write wrap dir from realpath($out/cabal-store/stage1) tools only."""
    real_ghc = resolve_stage1_realpath(given_ghc, out)
    if real_ghc is None:
        raise ValueError("materialize_host_farm: compiler is not a nonce-free stage1 ghc")
    os.makedirs(wrap_bin, exist_ok=True)
    helper_src = optp_helper_src()
    dest_helper = os.path.join(wrap_bin, "optp_out_stable.py")
    _copy_byte_identical(helper_src, dest_helper, "materialize_host_farm helper")
    ph_src = paths_placeholder_src()
    dest_ph = os.path.join(wrap_bin, "paths_out_placeholder.py")
    _copy_byte_identical(ph_src, dest_ph, "materialize_host_farm paths placeholder")
    tn_src = tool_paths_normalize_src()
    dest_tn = os.path.join(wrap_bin, "tool_paths_out_normalize.py")
    _copy_byte_identical(tn_src, dest_tn, "materialize_host_farm tool paths normalize")
    python = os.path.realpath(sys.executable)
    ghc = os.path.join(wrap_bin, "ghc")
    with open(ghc, "w", encoding="utf-8") as fh:
        fh.write(
            wrapper_script(real_ghc, dest_helper, out, python)
        )
    os.chmod(ghc, 0o755)
    src_dir = os.path.dirname(real_ghc)
    linked: list[str] = []
    for name in sibling_names(real_ghc):
        src = os.path.join(src_dir, name)
        dest = os.path.join(wrap_bin, name)
        real_src = os.path.realpath(src)
        if contains_sandbox_nonce(real_src):
            raise ValueError(f"materialize_host_farm: sibling {name} realpath has nonce")
        if os.path.lexists(dest):
            os.remove(dest)
        os.symlink(real_src, dest)
        linked.append(name)
    return {"real_ghc": real_ghc, "siblings": linked}


def materialize_bootstrap_farm(given_ghc: str, wrap_bin: str, out: str) -> dict:
    """Wrap bootstrap GHC 9.8.4 with optp --no-object-determinism."""
    if not is_bootstrap_ghc984(given_ghc):
        raise ValueError("materialize_bootstrap_farm: compiler is not bootstrap ghc-9.8.4")
    try:
        real_ghc = os.path.realpath(given_ghc)
    except OSError as exc:
        raise ValueError("materialize_bootstrap_farm: realpath failed") from exc
    if contains_sandbox_nonce(real_ghc):
        raise ValueError("materialize_bootstrap_farm: real_ghc has sandbox nonce")
    # GHC often ships `bin/ghc` → symlink to `bin/ghc-9.8.4`.
    if "ghc-9.8.4" not in real_ghc.replace("\\", "/"):
        raise ValueError("materialize_bootstrap_farm: real_ghc is not ghc-9.8.4")
    if not os.path.isfile(real_ghc) or not os.access(real_ghc, os.X_OK):
        raise ValueError("materialize_bootstrap_farm: real_ghc is not executable")
    os.makedirs(wrap_bin, exist_ok=True)
    helper_src = optp_helper_src()
    dest_helper = os.path.join(wrap_bin, "optp_out_stable.py")
    _copy_byte_identical(helper_src, dest_helper, "materialize_bootstrap_farm helper")
    ph_src = paths_placeholder_src()
    dest_ph = os.path.join(wrap_bin, "paths_out_placeholder.py")
    _copy_byte_identical(ph_src, dest_ph, "materialize_bootstrap_farm paths placeholder")
    tn_src = tool_paths_normalize_src()
    dest_tn = os.path.join(wrap_bin, "tool_paths_out_normalize.py")
    _copy_byte_identical(
        tn_src, dest_tn, "materialize_bootstrap_farm tool paths normalize"
    )
    python = os.path.realpath(sys.executable)
    ghc = os.path.join(wrap_bin, "ghc")
    with open(ghc, "w", encoding="utf-8") as fh:
        fh.write(
            wrapper_script(
                real_ghc,
                dest_helper,
                out,
                python,
                no_object_determinism=True,
            )
        )
    os.chmod(ghc, 0o755)
    linked: list[str] = []
    for name in sibling_names(real_ghc):
        src = os.path.join(os.path.dirname(real_ghc), name)
        dest = os.path.join(wrap_bin, name)
        real_src = os.path.realpath(src)
        if contains_sandbox_nonce(real_src):
            raise ValueError(
                f"materialize_bootstrap_farm: sibling {name} realpath has nonce"
            )
        if os.path.lexists(dest):
            os.remove(dest)
        os.symlink(real_src, dest)
        linked.append(name)
    return {"real_ghc": real_ghc, "siblings": linked}


def _bootstrap_raw_ghc_for_materialize(argv: list[str], out: str) -> str | None:
    """First bootstrap 9.8.4 ghc path among build/host compiler flags, else None.

    Each flag is considered independently. Already-wrapped e4-bootstrap paths
    are skipped. Stage1 9.14 / e4-host paths are not bootstrap.
    """
    for value in (with_build_compiler_value(argv), with_compiler_value(argv)):
        if is_bootstrap_wrap_ghc_path(value, out):
            continue
        if is_bootstrap_ghc984(value):
            return value
    return None


def plan_bootstrap_farm(argv: list[str], out: str) -> list[str]:
    """Pure argv transform for bootstrap 9.8.4 --with-build-compiler and
    --with-compiler → $out/e4-bootstrap-ghc/bin/ghc.

    Flags are rewritten independently. Stage1 9.14 / e4-host --with-compiler
    is left to plan_host_farm. No -fobject-determinism injection here.
    """
    if not is_build_invocation(argv):
        return list(argv)
    new = list(argv)
    wrap = bootstrap_wrap_ghc_path(out)
    build_compiler = with_build_compiler_value(new)
    if (
        build_compiler is not None
        and not is_bootstrap_wrap_ghc_path(build_compiler, out)
        and is_bootstrap_ghc984(build_compiler)
    ):
        new = _replace_flag(new, "--with-build-compiler", wrap)
    compiler = with_compiler_value(new)
    if (
        compiler is not None
        and not is_bootstrap_wrap_ghc_path(compiler, out)
        and is_bootstrap_ghc984(compiler)
    ):
        new = _replace_flag(new, "--with-compiler", wrap)
    return new


def apply_bootstrap_farm(argv: list[str], out: str) -> list[str]:
    """Materialize bootstrap wrap fail-closed when either flag needs it, then plan."""
    if not is_build_invocation(argv):
        return list(argv)
    real = _bootstrap_raw_ghc_for_materialize(argv, out)
    if real is not None:
        materialize_bootstrap_farm(real, bootstrap_wrap_bin_dir(out), out)
    return plan_bootstrap_farm(argv, out)


def scan_nonce(root: str, extra_needles: tuple[str, ...] = ()) -> list[dict]:
    needles = (NONCE_NEEDLE, *extra_needles)
    hits: list[dict] = []

    def hit(kind: str, path: str, text: str) -> None:
        for needle in needles:
            if needle and needle in text:
                hits.append({"kind": kind, "path": path, "needle": needle})

    for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
        hit("dir", dirpath, dirpath)
        for name in dirnames + filenames:
            p = os.path.join(dirpath, name)
            hit("path", p, p)
            if os.path.islink(p):
                target = os.readlink(p)
                hit("symlink-target", p, target)
                try:
                    hit("symlink-realpath", p, os.path.realpath(p))
                except OSError:
                    pass
            elif os.path.isfile(p):
                try:
                    with open(p, encoding="utf-8", errors="replace") as fh:
                        data = fh.read()
                except OSError:
                    continue
                hit("content", p, data)
    return hits


def apply_host_farm(argv: list[str], out: str) -> list[str]:
    """Materialize fail-closed, then plan. Never inject --ghc-options OBJDET."""
    if not is_build_invocation(argv):
        return list(argv)
    compiler = with_compiler_value(argv)
    if is_wrap_ghc_path(compiler, out):
        return plan_host_farm(argv, out)
    if not is_stage1_ghc14_given(compiler):
        return list(argv)
    materialize_host_farm(compiler, wrap_bin_dir(out), out)
    return plan_host_farm(argv, out)


def main() -> None:
    cabal = os.environ["GHC_JVM_CABAL"]
    out = os.environ["out"]
    top = os.environ.get("NIX_BUILD_TOP")
    if not top:
        print("E3 P-DET-C-FILEMAP: NIX_BUILD_TOP is unset", file=sys.stderr)
        sys.exit(2)
    new = inject_c_filemap(rewrite_argv(sys.argv[1:], out), top)
    try:
        new = apply_host_farm(new, out)
    except ValueError as exc:
        print(f"E4 P-DET-HOST-GHC-FARM: {exc}", file=sys.stderr)
        sys.exit(2)
    try:
        new = apply_bootstrap_farm(new, out)
    except ValueError as exc:
        print(f"E4 P-DET-BOOTSTRAP-GHC-FARM: {exc}", file=sys.stderr)
        sys.exit(2)
    i = 0
    while i < len(new):
        if new[i] == "--store-dir" and i + 1 < len(new):
            os.makedirs(new[i + 1], exist_ok=True)
        elif new[i].startswith("--store-dir="):
            os.makedirs(new[i].split("=", 1)[1], exist_ok=True)
        elif new[i] == "--builddir" and i + 1 < len(new):
            os.makedirs(new[i + 1], exist_ok=True)
        elif new[i].startswith("--builddir="):
            os.makedirs(new[i].split("=", 1)[1], exist_ok=True)
        i += 1
    os.execv(cabal, [cabal, "--offline", *new])


if __name__ == "__main__":
    main()
