# SPDX-License-Identifier: Apache-2.0
"""Compiler matrix adapters and artifact footprint accounting (Sections 10-11).

Five invocation categories: native-ghc, jvm-stage1-cli (explicitly
--no-daemon), jvm-ghcd (product daemon), jvm-stage2 (backend-only JSTG input
vs source_composite native-frontend-plus-Stage-2 pipeline), and
jvm-java-batch (separate Java batch backend variant).
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import zipfile
from collections.abc import Sequence
from dataclasses import dataclass, field
from pathlib import Path

COMPILERS = (
    "native-ghc",
    "jvm-stage1-cli",
    "jvm-ghcd",
    "jvm-stage2",
    "jvm-java-batch",
    "jvm-full-backend",
    "jvm-exe-ghc",
)

#: Unified ``exe:ghc`` (Goal 0037 MstgToJvmClass) switch: ``=1`` enables,
#: ``=0`` disables; an explicit argument or ``--use-exe-ghc`` wins.
EXE_GHC_ENV = "GHC_JVM_USE_EXE_GHC"
EXE_GHC_PATH_ENV = "GHC_JVM_EXE_GHC"
EXE_GHC_REL = Path(".build/goal0037/stage1/ghc")


def exe_ghc_enabled(explicit: bool | None = None) -> bool:
    """Whether benchmarks compile through unified ``exe:ghc`` in-process."""
    if explicit is not None:
        return bool(explicit)
    return os.environ.get(EXE_GHC_ENV) == "1"


def resolve_exe_ghc(
    explicit: str | Path | None = None,
    *,
    build_root: Path | None = None,
) -> Path:
    """Resolve ``.build/goal0037/stage1/ghc`` or refuse fail-closed.

    Order: explicit path, ``GHC_JVM_EXE_GHC``, ``<build_root>/goal0037/
    stage1/ghc`` (``BUILD_ROOT`` by default, which already resolves a
    sparse worktree to the main checkout's ``.build``), then the source
    repo's own ``.build``. Never falls back to the retired Java batch
    compiler: a missing unified binary is a missing prerequisite.
    """
    # An explicit (or env-pinned) path is authoritative: a stale pin
    # refuses instead of silently substituting a different binary.
    pinned = explicit or os.environ.get(EXE_GHC_PATH_ENV)
    if pinned:
        pin = Path(pinned)
        if pin.is_file() and os.access(pin, os.X_OK):
            return pin
        raise CompileRefused(
            f"missing prerequisite for jvm-exe-ghc: pinned path not "
            f"executable: {pin}"
        )
    candidates: list[Path] = []
    root = Path(build_root) if build_root is not None else BUILD_ROOT
    candidates.append(root / "goal0037" / "stage1" / "ghc")
    candidates.append(SOURCE_REPO / EXE_GHC_REL)
    # Sparse fleet worktrees: BUILD_ROOT can resolve to the worktree's
    # own (stage1-less) .build once caches land there; the unified
    # binary lives in the main checkout recorded by the .git file.
    git_file = REPO_ROOT / ".git"
    if git_file.is_file():
        try:
            text = git_file.read_text(encoding="utf-8")
        except OSError:
            text = ""
        if text.startswith("gitdir:"):
            main = Path(text.split("gitdir:", 1)[1].strip()).parent.parent.parent
            candidates.append(main / EXE_GHC_REL)
    for cand in candidates:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    raise CompileRefused(
        "missing prerequisite for jvm-exe-ghc: unified exe:ghc not found "
        f"(tried {[str(c) for c in candidates]}); build it with "
        "`make -f mk/goal0037-stage12.mk stage1` before benchmarking"
    )


def _exe_source_kind(p: Path) -> str | None:
    """``"jstg"``/``"hs"``/None for one exe:ghc input.

    ``Path.suffix`` of ``Foo.jstg.json`` is ``.json``, never
    ``.jstg.json``; classify on the full compound suffix instead.
    """
    if p.name.endswith(".jstg.json"):
        return "jstg"
    if p.suffix == ".hs":
        return "hs"
    return None


PRODUCTION_RTS_ABI = "production"
PRODUCTION_BOOT_JAR_ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"

#: Long flags the production door owns; refused when they arrive via
#: ``extra_flags`` so callers cannot override the mode the adapter built.
_PRODUCTION_OWNED_BARE = (
    "--rts-abi", "--boot-jar", "--boot-archive", "--target", "--backend",
    "--to-target", "--entry", "--make", "--out-dir", "--opt-mstg",
)


def _absolute_boot_jar(path: str | Path) -> Path:
    """Absolute path of an existing boot jar, else ``CompileRefused``.

    Absolutized (never resolved through symlinks) against the current
    cwd *now*, before any subprocess ``cwd=`` change can re-root it.
    """
    boot = Path(path).absolute()
    if not boot.is_file():
        raise CompileRefused(
            "missing prerequisite for jvm-exe-ghc production boot jar: "
            f"not an existing file: {boot}"
        )
    return boot


def required_production_boot_jar(environ=None) -> Path:
    """Resolve ``GHC_JVM_PRODUCTION_BOOT_JAR`` fail-closed (no fallback)."""
    env = os.environ if environ is None else environ
    raw = env.get(PRODUCTION_BOOT_JAR_ENV, "")
    if raw is None or not str(raw).strip():
        raise CompileRefused(
            f"missing prerequisite for jvm-exe-ghc: "
            f"{PRODUCTION_BOOT_JAR_ENV} is unset or empty; refusing "
            f"(export {PRODUCTION_BOOT_JAR_ENV}=<production boot jar>)"
        )
    return _absolute_boot_jar(str(raw).strip())


def _sha256_file(path: Path) -> str | None:
    try:
        import hashlib

        return hashlib.sha256(path.read_bytes()).hexdigest()
    except OSError:
        return None


def _refuse_production_conflicts(extra_flags: Sequence[str]) -> None:
    for flag in extra_flags:
        bare = flag.split("=", 1)[0]
        owned = (
            bare in _PRODUCTION_OWNED_BARE
            or flag in ("-c", "--no-link", "-o", "-O")
            or flag.startswith("-odir")
            or (flag.startswith("-o") and not flag.startswith("-op"))
            or (flag.startswith("-O") and flag[2:].isdigit())
        )
        if owned:
            raise CompileRefused(
                f"jvm-exe-ghc production boot jar mode owns mode flag "
                f"{flag!r}; pass it via the production_boot_jar/entry "
                "parameters only, never extra_flags"
            )


def _production_jar_refusal(path: Path) -> str | None:
    """``None`` for a valid production jar, else a short refusal reason.

    Valid: a readable zip holding the ``JarMain`` launcher class and
    ``entry.json`` (parseable JSON) plus a manifest whose sole
    ``Main-Class`` is ``ghcjvm.rts.JarMain`` (never a bridge verifier).
    """
    if not path.is_file() or not zipfile.is_zipfile(path):
        return "missing or not a zip/jar"
    try:
        with zipfile.ZipFile(path) as jar:
            names = jar.namelist()
            required = {"ghcjvm/rts/JarMain.class", "META-INF/ghcjvm/entry.json", "META-INF/MANIFEST.MF"}
            if not required.issubset(names) or len(names) != len(set(names)):
                return "missing or duplicate JarMain/entry/manifest entries"
            manifest = jar.read("META-INF/MANIFEST.MF").decode("utf-8", "replace").replace("\r\n", "\n").replace("\n ", "")
            main_class = [ln.split(":", 1)[1].strip() for ln in manifest.splitlines() if ln.startswith("Main-Class:")]
            if main_class != ["ghcjvm.rts.JarMain"]:
                return "manifest Main-Class is not ghcjvm.rts.JarMain"
            if any(n.startswith(("bridge/", "ghcjvm/compiler/")) for n in names):
                return "unexpected bridge or compiler class"
            root = json.loads(jar.read("META-INF/ghcjvm/entry.json"))
            if root != {
                "schema": 1, "declaring_module": "Main", "io": True,
                "entry": {"entity": "binding", "module": ":Main", "name": "main",
                          "ns": "v", "unit": "main"},
            }:
                return "unexpected production IO root"
    except (OSError, ValueError, zipfile.BadZipFile) as exc:
        return f"unreadable or malformed jar: {exc}"
    return None


def exe_ghc_argv(
    tool: str | Path,
    sources: Sequence[Path],
    output: Path,
    *,
    opt: str = "O1",
    entry: str | None = None,
    include_dirs: Sequence[Path] = (),
    profile: str = "native",
    extra_flags: Sequence[str] = (),
    production_boot_jar: str | Path | None = None,
) -> list[str]:
    """Argv for one in-process ``exe:ghc --target=jvm`` compile.

    ``.hs`` sources compile directly (``MstgToJvmClass`` in-process,
    ``--make`` when include dirs are present so ``-iDIR`` is accepted);
    frozen ``.jstg.json`` documents ride ``--boot-archive``. Mixed
    ``.hs``/``.jstg.json`` inputs, any other suffix, an unknown opt
    level, an unknown or non-``native`` profile (``exe:ghc`` has no
    compile-time profile flag; ``pure`` is a launch-time
    :func:`jvm_profile_defines` surface), and empty extra flags are
    refused. Preserve the order and spelling of caller-supplied flags
    so paired arguments and search-path resets reach the frontend intact.

    With ``production_boot_jar`` the compile is the production
    executable door only: a real ``.hs`` input (never ``.jstg.json``),
    ``--make`` (when include dirs are present; it precedes ``--target``
    because ``GhcdMain`` selects the make door first) then
    ``--target=jvm --rts-abi=production --boot-jar PATH`` and
    ``--entry main`` (the compiler packages a full executable with
    ``JarMain`` and accepts only ``main``; there is no bridge
    fallback), then ``-i...``/``-o OUT``. A missing or non-file boot
    jar, any entry other than ``main``, and mode/output/opt flags
    that would override this door via ``extra_flags`` are refused
    fail-closed. Without it the argv is exactly as before.
    """
    if opt not in ("O0", "O1", "O2"):
        raise CompileRefused(f"unsupported opt level: {opt}")
    if profile not in PROFILES:
        raise CompileRefused(f"unknown profile: {profile}")
    if profile != "native":
        raise CompileRefused(
            f"jvm-exe-ghc has no compile-time profile flag (got {profile!r}); "
            "apply jvm_profile_defines at launch instead"
        )
    srcs = [Path(s) for s in sources]
    if not srcs:
        raise CompileRefused("jvm-exe-ghc requires at least one source")
    kinds = []
    for s in srcs:
        kind = _exe_source_kind(s)
        if kind is None:
            raise CompileRefused(
                f"jvm-exe-ghc accepts .hs or .jstg.json only, not {s.name}"
            )
        kinds.append(kind)
    if len(set(kinds)) > 1:
        raise CompileRefused(
            "jvm-exe-ghc refuses mixed .hs and .jstg.json sources; "
            "compile one kind per invocation"
        )
    is_jstg = kinds[0] == "jstg"
    if any(not isinstance(f, str) or not f for f in extra_flags):
        raise CompileRefused("jvm-exe-ghc extra flag must be a non-empty string")
    if extra_flags and extra_flags[-1] == "-i":
        raise CompileRefused("jvm-exe-ghc flag -i requires a directory")
    has_includes = bool(include_dirs) or any(f.startswith("-i") for f in extra_flags)
    if is_jstg and has_includes:
        raise CompileRefused(
            "jvm-exe-ghc include dirs apply to .hs inputs only, "
            "not frozen .jstg.json documents"
        )
    if production_boot_jar is not None:
        boot = _absolute_boot_jar(production_boot_jar)
        if is_jstg:
            raise CompileRefused(
                "jvm-exe-ghc production boot jar applies to real .hs "
                "executable inputs only, not frozen .jstg.json documents"
            )
        if entry is not None and entry != "main":
            raise CompileRefused(
                "jvm-exe-ghc production executable mode accepts only "
                f"--entry main, not {entry!r}"
            )
        _refuse_production_conflicts(extra_flags)
        argv = [str(tool)]
        if has_includes:
            argv.append("--make")
        argv += [
            "--target=jvm",
            f"--rts-abi={PRODUCTION_RTS_ABI}",
            "--boot-jar",
            str(boot),
            f"-{opt}",
            "--entry", "main",
        ]
        for inc in include_dirs:
            argv.append(f"-i{inc}")
        argv += list(extra_flags)
        argv += ["-o", str(output)]
        argv += [str(s) for s in srcs]
        return argv
    argv = [str(tool), "--target=jvm"]
    if not is_jstg and has_includes:
        argv.append("--make")
    if is_jstg:
        argv.append("--boot-archive")
    argv.append(f"-{opt}")
    if entry:
        argv += ["--entry", entry]
    for inc in include_dirs:
        argv.append(f"-i{inc}")
    argv += list(extra_flags)
    argv += ["-o", str(output)]
    argv += [str(s) for s in srcs]
    return argv


def exe_ghc_provenance(
    exe_ghc: str | Path | None = None,
    *,
    production_boot_jar: str | Path | None = None,
) -> dict:
    """Provenance for the unified-compiler path (never raises).

    Additive only: canonical ``input_manifest_sha256``/``runtime``
    fields owned by the campaign records are untouched (INV-TEST-004).
    With ``production_boot_jar`` the production boot jar path, its
    SHA-256, and the ``production`` RTS ABI are recorded alongside;
    without it the returned shape is exactly the legacy one.
    """
    path: Path | None = None
    try:
        path = Path(exe_ghc) if exe_ghc else resolve_exe_ghc()
    except CompileRefused:
        path = None
    sha: str | None = None
    if path is not None and path.is_file():
        sha = _sha256_file(path)
    provenance = {
        "compiler": "jvm-exe-ghc",
        "runtime": "jvm-exe-ghc",
        "target": "jvm",
        "exe_ghc": str(path) if path is not None else None,
        "exe_ghc_sha256": sha,
    }
    if production_boot_jar is not None:
        boot = Path(production_boot_jar).absolute()
        provenance.update(
            {
                "production_boot_jar": str(boot),
                "production_boot_sha256": (
                    _sha256_file(boot) if boot.is_file() else None
                ),
                "rts_abi": PRODUCTION_RTS_ABI,
                "production_rts_abi": PRODUCTION_RTS_ABI,
            }
        )
    return provenance

# Disjoint JAR entry categories for footprint dissection (Section 11).
FOOTPRINT_CATEGORIES = (
    "application classes",
    "boot/library classes",
    "link metadata",
    "JVM RTS",
    "third-party dependencies",
    "native libraries",
    "licenses and manifests",
    "ZIP overhead",
)


class CompileRefused(Exception):
    """A compiler binding refused the workload; timing is not accepted.

    Reserved for genuinely missing prerequisites (a required binary, jar,
    or source file that does not exist). Anything that actually ran and
    failed is a CompileFailed, never a CompileRefused.
    """


class CompileFailed(Exception):
    """A compiler subprocess ran and failed (nonzero exit/refusal status).

    Recorded as ``status = "compile-failed"`` (with the stderr tail in the
    note), never as ``missing-prerequisite``. A ``subprocess.TimeoutExpired``
    that propagates out of a compile step is recorded as
    ``status = "compile-timeout"``.
    """


PROFILES = ("native", "pure")


# W25 selective GHC frontend co-tuning passes: dictionary-strictness,
# constructor specialization, late demand analysis, and small-strict-field
# unboxing. They ride the real frontend invocation (composite step 1 /
# SourceDriver), never the native control compiler. W18-1 carried the
# first three with an opt-in default; W25 adds ``-funbox-small-strict-fields``
# and enables the set by default at ``-O1``/``-O2`` (never at ``-O0``),
# mirroring ``SourceDriver.resolveFrontendCotune``.
FRONTEND_COTUNE_FLAGS = (
    "-fdicts-strict",
    "-fspec-constr",
    "-flate-dmd-anal",
    "-funbox-small-strict-fields",
)

#: Env override mirror of the CLI-level ``--frontend-cotune`` /
#: ``--no-frontend-cotune`` switches: ``=1`` enables, ``=0`` disables.
FRONTEND_COTUNE_ENV = "GHC_JVM_FRONTEND_COTUNE"


def frontend_cotune_enabled(explicit: bool | None = None, opt: str = "O1") -> bool:
    """Whether selective frontend co-tuning applies.

    An explicit argument wins; otherwise ``GHC_JVM_FRONTEND_COTUNE=1``
    enables and ``GHC_JVM_FRONTEND_COTUNE=0`` disables. Default
    (neither) is level-gated: on at ``-O1``/``-O2``, never at ``-O0``.
    ``opt`` is normally dashless (``build_command`` spells ``-O1`` as
    ``f"-{opt}"``); a leading dash is tolerated so dashed callers get
    the same gate.
    """
    if explicit is not None:
        return bool(explicit)
    env = os.environ.get(FRONTEND_COTUNE_ENV)
    if env == "1":
        return True
    if env == "0":
        return False
    return opt.lstrip("-") in ("O1", "O2")


def jvm_profile_defines(profile: str) -> list[str]:
    """JVM system properties pinning the RTS profile for a launch.

    ``pure`` disables user FFI (``allowUserFfi=false``); ``native`` permits
    it. Raises CompileRefused for an unknown profile.
    """
    if profile not in PROFILES:
        raise CompileRefused(f"unknown profile: {profile}")
    allow_ffi = "false" if profile == "pure" else "true"
    return [f"-Dghcjvm.profile={profile}", f"-Dghcjvm.allowUserFfi={allow_ffi}"]


def build_command(
    compiler: str,
    *,
    tool: str,
    source: Path,
    output: Path,
    opt: str = "O1",
    repo_root: Path | None = None,
    socket: Path | None = None,
    stage2_jar: Path | None = None,
    java: str = "java",
    scope: str = "backend",
    prune: str = "host-assisted",
    include_dirs: tuple[Path, ...] | list[Path] = (),
    profile: str = "native",
    frontend_cotune: bool | None = None,
    entry: str | None = None,
    extra_flags: Sequence[str] = (),
) -> list[str]:
    """Build the timed invocation argv for one compiler category.

    Raises CompileRefused for unsupported combinations (Stage 2 backend-only
    never accepts .hs input; a missing daemon socket is not silently served
    by a CLI fallback; source_composite is a two-step pipeline built by
    build_composite_steps, never a single pseudo-executable). ``entry`` and
    ``extra_flags`` are exe:ghc-only options: passing them for any other
    category is refused, never silently ignored.
    """
    if compiler not in COMPILERS:
        raise CompileRefused(f"unknown compiler category: {compiler}")
    if compiler != "jvm-exe-ghc" and (entry is not None or extra_flags):
        raise CompileRefused(
            f"entry/extra_flags are jvm-exe-ghc only, not {compiler}"
        )
    if opt not in ("O0", "O1", "O2"):
        raise CompileRefused(f"unsupported opt level: {opt}")
    if profile not in PROFILES:
        raise CompileRefused(f"unknown profile: {profile}")

    if compiler == "native-ghc":
        argv = [
            tool,
            f"-{opt}",
            "-rtsopts",
        ]
        for inc in include_dirs:
            argv.append(f"-i{inc}")
        argv += [
            "-outputdir",
            str(output.parent / "native-objects"),
            "-o",
            str(output),
            str(source),
        ]
        return argv
    if compiler == "jvm-stage1-cli":
        # Cold Stage 1 must be explicitly --no-daemon; a daemon-served build
        # under this label would misattribute server work to CLI latency.
        argv = [tool, "--no-daemon", f"-{opt}", "--prune",
                "--profile", profile]
        if frontend_cotune_enabled(frontend_cotune, opt):
            # CLI-level contract (SourceDriver --frontend-cotune): the raw
            # -f flags ride the real frontend invocation inside the tool.
            argv += ["--frontend-cotune"]
        else:
            argv += ["--no-frontend-cotune"]
        if repo_root is not None:
            argv += ["--repo-root", str(repo_root)]
        for inc in include_dirs:
            argv += [f"-i{inc}"]
        return argv + ["-o", str(output), str(source)]
    if compiler == "jvm-ghcd":
        if socket is None:
            raise CompileRefused("jvm-ghcd requires an explicit daemon socket")
        argv = [tool, "--daemon", "--socket", str(socket), f"-{opt}",
                "--prune", "--profile", profile]
        if frontend_cotune_enabled(frontend_cotune, opt):
            argv += ["--frontend-cotune"]
        else:
            argv += ["--no-frontend-cotune"]
        if repo_root is not None:
            argv += ["--repo-root", str(repo_root)]
        for inc in include_dirs:
            argv += [f"-i{inc}"]
        return argv + ["-o", str(output), str(source)]
    if compiler == "jvm-stage2":
        if stage2_jar is None:
            raise CompileRefused("jvm-stage2 requires the Stage 2 jar path")
        if scope == "backend":
            if source.suffix != ".json":
                raise CompileRefused(
                    "stage2.backend accepts frozen JSTG JSON only, "
                    f"not {source.suffix}"
                )
            argv = [java, *jvm_profile_defines(profile),
                    "-jar", str(stage2_jar)]
            if repo_root is not None:
                argv += ["--repo-root", str(repo_root)]
            argv += ["--prune" if prune == "host-assisted" else "--pure-haskell-prune"]
            argv += ["--profile", profile]
            return argv + ["-o", str(output), str(source)]
        if scope == "source_composite":
            raise CompileRefused(
                "source_composite is a two-step pipeline "
                "(native frontend .hs -> JSTG, then Stage 2 JSTG -> JAR); "
                "use build_composite_steps, never a COMPOSITE executable"
            )
        raise CompileRefused(f"unknown stage2 scope: {scope}")
    if compiler == "jvm-java-batch":
        # Separate optional Java backend variant.
        argv = [tool, "--admission-trace", f"-{opt}",
                "--profile", profile]
        if frontend_cotune_enabled(frontend_cotune, opt):
            argv += ["--frontend-cotune"]
        else:
            argv += ["--no-frontend-cotune"]
        if repo_root is not None:
            argv += ["--repo-root", str(repo_root)]
        return argv + ["-o", str(output), str(source)]
    if compiler == "jvm-exe-ghc":
        return exe_ghc_argv(
            tool, [source], output, opt=opt, entry=entry,
            include_dirs=include_dirs, profile=profile, extra_flags=extra_flags,
        )
    if compiler == "jvm-full-backend":
        raise CompileRefused(
            "jvm-full-backend is a multi-step pipeline "
            "(frontend + warm batch driver + self-contained packaging); "
            "use build_full_backend_program, never a single argv"
        )
    raise CompileRefused(f"unknown compiler category: {compiler}")


def build_composite_steps(
    *,
    stage1_tool: str,
    stage2_jar: Path,
    source: Path,
    output: Path,
    opt: str = "O1",
    repo_root: Path | None = None,
    java: str = "java",
    prune: str = "host-assisted",
    profile: str = "native",
    frontend_cotune: bool | None = None,
) -> tuple[list[str], Path, list[str]]:
    """Two real sequential steps for the source_composite measurement.

    Step 1 runs the pinned native frontend (``ghc-jvm-frontend --jstg-out``)
    on the .hs source to emit ``<Module>.jstg.json``. Step 2 runs
    ``java -jar <stage2>`` on that JSTG document to produce the program JAR.
    Returns (step1_argv, jstg_path, step2_argv). Labelled composite; the
    frontend step is never called a JVM-hosted Haskell frontend.
    """
    if profile not in PROFILES:
        raise CompileRefused(f"unknown profile: {profile}")
    if source.suffix != ".hs":
        raise CompileRefused(
            "source_composite step 1 requires .hs input, "
            f"not {source.suffix}"
        )
    jstg_dir = output.parent / "stage1-jstg"
    jstg_path = jstg_dir / (source.stem + ".jstg.json")
    step1 = [stage1_tool, "--jstg-out", str(jstg_dir), f"-{opt}", str(source)]
    if frontend_cotune_enabled(frontend_cotune, opt):
        # Raw GHC passes on the real frontend invocation (verified against
        # the pinned ghc-jvm-frontend); position mirrors SourceDriver.
        step1[4:4] = list(FRONTEND_COTUNE_FLAGS)
    step2 = [java, *jvm_profile_defines(profile), "-jar", str(stage2_jar)]
    if repo_root is not None:
        step2 += ["--repo-root", str(repo_root)]
    step2 += ["--prune" if prune == "host-assisted" else "--pure-haskell-prune"]
    step2 += ["--profile", profile]
    step2 += ["-o", str(output), str(jstg_path)]
    return (step1, jstg_path, step2)


def classify_jar_entry(name: str) -> str:
    """Map a JAR entry path to one disjoint footprint category.

    Production (``exe:ghc``) jars lay out their Haskell classes as
    ``hs/main/*.class`` (the application unit) and ``hs/<unit>/*.class``
    for every other (boot) unit, each class paired with a sibling
    ``.link.json``; those pairings are accounted before the legacy
    rules below, which are otherwise preserved unchanged.
    """
    lower = name.lower()
    if name.startswith("META-INF/ghcjvm/"):
        return "link metadata"
    if name.endswith(".link.json"):
        return "link metadata"
    if name.startswith("hs/main/") and name.endswith(".class"):
        return "application classes"
    if name.startswith("hs/") and name.endswith(".class"):
        unit, sep, _tail = name[3:].partition("/")
        if unit and sep:
            return "boot/library classes"
    if name.startswith("ghcjvm/rts/") or name.startswith("ghcjvm/runtime/"):
        return "JVM RTS"
    if name.startswith("ghcjvm/boot/") or name.startswith("ghcjvm/library/"):
        return "boot/library classes"
    if name.endswith(".class") and (
        name.startswith("ghcjvm/app/") or name.startswith("app/")
    ):
        return "application classes"
    if name.endswith(".class"):
        return "third-party dependencies"
    if lower.endswith((".so", ".dylib", ".dll", ".jnilib")):
        return "native libraries"
    if name.startswith("META-INF/") or lower.endswith(
        (".license", ".licence", ".notice", "license", "notice")
    ):
        return "licenses and manifests"
    return "ZIP overhead"


@dataclass
class Footprint:
    categories_compressed: dict[str, int] = field(default_factory=dict)
    categories_expanded: dict[str, int] = field(default_factory=dict)
    entry_count: int = 0
    generated_class_count: int = 0
    total_compressed: int = 0
    total_expanded: int = 0


def artifact_footprint(jar_path: Path) -> Footprint:
    """Dissect a standalone JAR into disjoint accounting categories.

    Reports compressed and expanded bytes per category plus entry counts.
    Raises FileNotFoundError for a missing artifact (never silently zero).
    """
    fp = Footprint(
        categories_compressed={c: 0 for c in FOOTPRINT_CATEGORIES},
        categories_expanded={c: 0 for c in FOOTPRINT_CATEGORIES},
    )
    with zipfile.ZipFile(jar_path) as jar:
        for info in jar.infolist():
            category = (
                "ZIP overhead"
                if info.is_dir()
                else classify_jar_entry(info.filename)
            )
            fp.categories_compressed[category] += info.compress_size
            fp.categories_expanded[category] += info.file_size
            fp.entry_count += 1
            if info.filename.endswith(".class") and (
                "generated" in info.filename or category == "application classes"
            ):
                fp.generated_class_count += 1
    fp.total_compressed = sum(fp.categories_compressed.values())
    fp.total_expanded = sum(fp.categories_expanded.values())
    return fp


def resolve_toolchain(tool: str | None, *, name: str) -> str:
    """Resolve a required toolchain path or report a missing prerequisite.

    Missing prerequisites produce a concrete preparation command, never a
    silent rebuild or a timed bootstrap inside the campaign.
    """
    if tool and Path(tool).exists():
        return tool
    found = shutil.which(tool) if tool else None
    if found:
        return found
    raise CompileRefused(
        f"missing prerequisite for {name}: {tool!r} not found; "
        f"prepare it before launching a timed campaign"
    )


# ---------------------------------------------------------------------------
# Full Java backend (warm UpstreamTestsuiteBatchDriver + self-contained jar)
# ---------------------------------------------------------------------------
#
# The pure-Haskell ModuleEnvelope producer subset (jvm-stage2 backend-only
# and jvm-stage1-cli) declines the general ``base`` imports used by
# benchmarks/harness/BenchmarkHarness.hs for every multi-module benchmark.
# The full Java backend compiles all 18 multi-module benchmarks in ~1s each:
# pinned ghc-jvm-frontend emits JSTG, the warm UpstreamTestsuiteBatchDriver
# compiles JSTG to a raw program jar, and this module merges the raw jar
# with the RTS + Bouncy Castle + native assets into a self-contained
# ``java -jar`` executable (Main-Class ghcjvm.rts.JarMain).

REPO_ROOT = Path(__file__).resolve().parents[2]


def _resolve_source_repo() -> Path:
    """Locate the source checkout carrying the prebuilt backend.

    ``GHCJVM_SOURCE_REPO`` wins when set. Otherwise a checkout whose own
    ``.build`` exists is self-sufficient; a git worktree without one falls
    back to the main checkout recorded in its ``.git`` file when that main
    checkout has a ``.build`` directory. Last resort is this file's repo.
    """
    env = os.environ.get("GHCJVM_SOURCE_REPO")
    if env:
        return Path(env)
    if (REPO_ROOT / ".build").exists():
        return REPO_ROOT
    git_file = REPO_ROOT / ".git"
    if git_file.is_file():
        try:
            text = git_file.read_text(encoding="utf-8")
        except OSError:
            text = ""
        if text.startswith("gitdir:"):
            # "<main>/.git/worktrees/<name>" -> "<main>".
            main = Path(text.split("gitdir:", 1)[1].strip())
            candidate = main.parent.parent.parent
            try:
                if (candidate / ".build").exists():
                    return candidate
            except OSError:
                pass
    return REPO_ROOT


SOURCE_REPO = _resolve_source_repo()
BUILD_ROOT = SOURCE_REPO / ".build"


def full_backend_provenance(*, include_boot_archive: bool = False) -> dict:
    """Provenance roots for the full-backend pipeline (always recorded).

    With ``include_boot_archive=True`` the boot-archive compiler+RTS
    stamp fields from :func:`boot_archive_provenance` are merged in.
    The default stays exactly the three root keys so long-lived A/B
    consumers comparing provenance shapes never break.
    """
    provenance = {
        "repo_root": str(REPO_ROOT),
        "source_repo": str(SOURCE_REPO),
        "build_root": str(BUILD_ROOT),
    }
    if include_boot_archive:
        provenance.update(boot_archive_provenance())
    return provenance


_STAMP_HELPER = None


def _load_stamp_helper():
    """Import ``scripts/boot_archive_stamp.py`` by path (``None`` if absent)."""
    global _STAMP_HELPER
    if _STAMP_HELPER is not None:
        return _STAMP_HELPER
    try:
        import importlib.util as _importlib_util

        helper_path = REPO_ROOT / "scripts" / "boot_archive_stamp.py"
        spec = _importlib_util.spec_from_file_location(
            "boot_archive_stamp", helper_path
        )
        if spec is None or spec.loader is None:
            return None
        module = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(module)
        _STAMP_HELPER = module
    except Exception:  # noqa: BLE001 - stamping must never break a campaign
        return None
    return _STAMP_HELPER


def boot_archive_provenance(
    *,
    build_root: Path | None = None,
    source_repo: Path | None = None,
) -> dict:
    """Boot-archive compiler+RTS stamp provenance (never raises).

    Returns ``boot_archive_compiler_rts_sha256`` (the recorded bytecode
    digest, or ``None`` when the archive predates stamping) and
    ``boot_archive_fresh`` (``True`` only when the recorded stamps
    match the current compiler+RTS digests). An older unstamped
    archive encountered during A/B comparisons therefore surfaces as
    ``{"boot_archive_compiler_rts_sha256": None,
    "boot_archive_fresh": False}`` instead of failing.
    """
    missing: dict = {
        "boot_archive_compiler_rts_sha256": None,
        "boot_archive_fresh": False,
    }
    try:
        root = Path(build_root) if build_root is not None else BUILD_ROOT
        evidence = root / "boot-archive" / "producer-evidence.txt"
        try:
            text = evidence.read_text(encoding="utf-8")
        except OSError:
            return missing
        helper = _load_stamp_helper()
        if helper is None:
            return missing
        recorded = helper.parse_recorded_stamps(text)
        sha = recorded.get(helper.BYTECODE_SHA_KEY)
        if sha is None:
            return missing
        repo = Path(source_repo) if source_repo is not None else SOURCE_REPO
        try:
            current = helper.compute_digests(repo)
        except Exception:  # noqa: BLE001 - unverifiable means not fresh
            return {
                "boot_archive_compiler_rts_sha256": sha,
                "boot_archive_fresh": False,
            }
        fresh = all(
            recorded.get(key) == current.get(key)
            for key in helper.STAMP_KEYS
        )
        return {
            "boot_archive_compiler_rts_sha256": sha,
            "boot_archive_fresh": bool(fresh),
        }
    except Exception:  # noqa: BLE001 - provenance must never break a campaign
        return missing


def ensure_fresh_boot_archive(
    *,
    build_root: Path | None = None,
    source_repo: Path | None = None,
    auto_refresh: bool = True,
    refresh_script: Path | None = None,
    timeout_s: int = 600,
) -> dict:
    """Guarantee ``.build/boot-archive`` matches the current compiler+RTS jars.

    - Fast path (<50 ms): when ``boot_archive_provenance()`` reports
      ``boot_archive_fresh == True`` and ``boot-archive.jar`` exists on disk,
      returns immediately with ``{"status": "fresh", ...}``.
    - Stale/missing path: when ``auto_refresh=True``, invokes
      ``scripts/refresh_boot_archive.py`` and re-verifies cryptographic stamp
      parity afterward; raises ``RuntimeError`` fail-closed if refresh fails or
      the resulting archive is still stale. When ``auto_refresh=False``, raises
      ``RuntimeError`` immediately without mutating disk.
    """
    root = Path(build_root) if build_root is not None else BUILD_ROOT
    repo = Path(source_repo) if source_repo is not None else SOURCE_REPO
    boot_jar = root / "boot-archive" / "boot-archive.jar"
    prov = boot_archive_provenance(build_root=root, source_repo=repo)
    if prov.get("boot_archive_fresh") and boot_jar.is_file():
        return {"status": "fresh", **prov}
    reason = (
        "missing boot-archive.jar"
        if not boot_jar.is_file()
        else "boot-archive compiler/RTS SHA-256 stamp mismatch"
    )
    if not auto_refresh:
        raise RuntimeError(
            f"boot-archive is stale ({reason}); run "
            f"`python3 scripts/refresh_boot_archive.py` before benchmarking."
        )
    script = (
        Path(refresh_script)
        if refresh_script is not None
        else repo / "scripts" / "refresh_boot_archive.py"
    )
    if not script.is_file():
        raise RuntimeError(
            f"boot-archive is stale ({reason}) and refresh script is missing: "
            f"{script}"
        )
    env = dict(os.environ)
    if build_root is not None:
        env["GHC_JVM_BUILD_ROOT"] = str(root)
    proc = subprocess.run(
        [sys.executable, str(script)],
        cwd=str(repo),
        env=env,
        capture_output=True,
        text=True,
        timeout=timeout_s,
    )
    if proc.returncode != 0:
        tail = (proc.stdout + "\n" + proc.stderr).strip().splitlines()[-10:]
        raise RuntimeError(
            f"auto-refresh of stale boot-archive failed (rc={proc.returncode}): "
            + " | ".join(tail)
        )
    prov_after = boot_archive_provenance(build_root=root, source_repo=repo)
    if not (prov_after.get("boot_archive_fresh") and boot_jar.is_file()):
        raise RuntimeError(
            "boot-archive is still stale after running refresh_boot_archive.py; "
            "refusing to benchmark against mismatched compiler/RTS/boot-archive."
        )
    return {"status": "refreshed", **prov_after}


FULL_BACKEND_FRONTEND = BUILD_ROOT / "frontend" / "bin" / "ghc-jvm-frontend"
FULL_BACKEND_RTS_JAR = BUILD_ROOT / "jvm" / "ghc-jvm-rts.jar"
FULL_BACKEND_BC_JAR = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"
FULL_BACKEND_NATIVE_JSON = (
    BUILD_ROOT / "boot-archive" / "native" / "native.json"
)
FULL_BACKEND_POSI_DYLIB = (
    BUILD_ROOT / "boot-archive" / "native" / "native" / "darwin64"
    / "libposixsignal.dylib"
)
FULL_BACKEND_REPO_INCLUDE = SOURCE_REPO / "include"
FULL_BACKEND_TOOLS_PATH_FILE = (
    BUILD_ROOT / "boot-archive" / "frontend-tools-path.txt"
)

FULL_BACKEND_MANIFEST = (
    b"Manifest-Version: 1.0\r\n"
    b"Main-Class: ghcjvm.rts.JarMain\r\n"
    b"Enable-Native-Access: ALL-UNNAMED\r\n"
    b"Multi-Release: true\r\n"
    b"\r\n"
)
FULL_BACKEND_ENTRY_JSON = (
    b'{"declaring_module":"Main","entry":{"entity":"binding",'
    b'"module":":Main","name":"main","ns":"v","unit":"main"},'
    b'"io":true,"schema":1}\n'
)

_JAR_CACHE: dict[str, dict[str, bytes]] = {}


def _read_jar_cached(path: Path) -> dict[str, bytes]:
    """Read a dependency jar once per process; merge then takes <20ms."""
    key = str(path)
    cached = _JAR_CACHE.get(key)
    if cached is not None:
        return cached
    entries: dict[str, bytes] = {}
    with zipfile.ZipFile(path) as jar:
        for info in jar.infolist():
            if info.is_dir():
                continue
            entries[info.filename] = jar.read(info.filename)
    _JAR_CACHE[key] = entries
    return entries


def _filtered_dep_entries(path: Path) -> dict[str, bytes]:
    """Dependency jar entries minus manifest, signatures, module-info."""
    out: dict[str, bytes] = {}
    for name, data in _read_jar_cached(path).items():
        if name == "META-INF/MANIFEST.MF":
            continue
        lower = name.lower()
        if name.startswith("META-INF/") and (
            name.endswith(".SF") or lower.endswith((".dsa", ".rsa", ".ec"))
        ):
            continue
        if name == "module-info.class" or name.endswith("/module-info.class"):
            continue
        out[name] = data
    return out


@dataclass
class ExportProto:
    """A ``foreign export ccall`` prototype scraped from a ``_stub.h``."""

    ret: str
    name: str
    params: list[tuple[str, str]]


def valid_c_ident(name: str) -> bool:
    if not name:
        return False
    first = name[0]
    if first != "_" and not first.isalpha():
        return False
    return all(c == "_" or c.isalnum() for c in name[1:])


def parse_stub_prototypes(text: str) -> list[ExportProto]:
    """Parse ``extern <ret> <name>(<params>);`` lines from a ``_stub.h``.

    Ports StockTestsuiteHc.parseStubPrototypes: drops varargs (``...``)
    and non-identifier names.
    """
    protos: list[ExportProto] = []
    for raw_line in text.splitlines():
        line = raw_line.strip()
        if not (line.startswith("extern ") and line.endswith(";")):
            continue
        decl, sep, rest = (line[7:]).partition("(")
        if not sep:
            continue
        params = rest.split(")", 1)[0]
        words = decl.split()
        if not words:
            continue
        name = words[-1]
        ret = " ".join(words[:-1])
        if not valid_c_ident(name):
            continue
        param_words = [w for w in params.replace(",", " ").split()]
        if "..." in param_words:
            continue
        protos.append(
            ExportProto(ret=ret, name=name, params=_parse_stub_params(params))
        )
    return protos


def _split_comma(text: str) -> list[str]:
    parts: list[str] = []
    current: list[str] = []
    for char in text:
        if char == ",":
            parts.append("".join(current))
            current = []
        else:
            current.append(char)
    parts.append("".join(current))
    return parts


def _parse_stub_params(params: str) -> list[tuple[str, str]]:
    if params.strip() == "void" or not params.strip():
        return []
    out: list[tuple[str, str]] = []
    for index, part in enumerate(_split_comma(params), start=1):
        out.append(_named_stub_param(index, part))
    return out


def _named_stub_param(index: int, part: str) -> tuple[str, str]:
    words = [w for w in part.split() if w != "STG_UNUSED"]
    if not words:
        return ("int", f"p{index}")
    raw_name = words[-1]
    stars = raw_name[: len(raw_name) - len(raw_name.lstrip("*"))]
    name = raw_name.lstrip("*")
    type_words = words[:-1]
    if valid_c_ident(name) and type_words:
        type_text = " ".join(type_words)
        if stars:
            type_text += " " + stars
        return (type_text, name)
    return (" ".join(words), f"p{index}")


def _c_type_code(raw: str) -> str | None:
    words = [
        w for w in raw.split()
        if w not in ("const", "volatile", "signed", "struct", "union", "enum")
    ]
    text = " ".join(words)
    if "*" in text:
        return "p"
    if text in ("void",):
        return "v"
    if text in (
        "HsInt", "HsWord", "HsLong", "long", "unsigned long", "long long",
        "unsigned long long", "HsInt64", "HsWord64", "int64_t", "uint64_t",
        "size_t", "ssize_t", "HsBool", "intptr_t", "uintptr_t",
    ):
        return "l"
    if text in ("int", "HsInt32", "short", "HsInt16"):
        return "W"
    if text in (
        "unsigned int", "unsigned short", "HsWord32", "HsWord16", "HsChar",
        "unsigned", "unsigned long int",
    ):
        return "w"
    if text in ("char", "HsInt8", "int8_t", "signed char"):
        return "B"
    if text in ("unsigned char", "HsWord8", "uint8_t"):
        return "b"
    if text in ("float", "HsFloat"):
        return "f"
    if text in ("double", "HsDouble"):
        return "d"
    if text in ("HsPtr", "HsStablePtr", "HsFunPtr", "HsAddr"):
        return "p"
    return None


def _export_sig(proto: ExportProto) -> str | None:
    ret = _c_type_code(proto.ret)
    if ret is None:
        return None
    codes = []
    for type_text, _ in proto.params:
        code = _c_type_code(type_text)
        if code is None:
            return None
        codes.append(code)
    return ret + "".join(codes)


def render_exports_stub(protos: list[ExportProto]) -> str:
    """Render ghc_jvm_exports_stub.c forwarders plus RTS shims."""
    seen: set[str] = set()
    live: list[tuple[ExportProto, str]] = []
    for proto in protos:
        if proto.name in seen:
            continue
        seen.add(proto.name)
        sig = _export_sig(proto)
        if sig is not None:
            live.append((proto, sig))
    lines = [
        "/* Generated by ghc-jvm-hc: foreign-export forwarders + RTS shims. */",
        "#include <stddef.h>",
        '#include "HsFFI.h"',
        "",
    ]
    for proto, sig in live:
        type_name = f"__ghc_jvm_ty_{proto.name}"
        func_name = f"__ghc_jvm_export_{proto.name}"
        sig_name = f"__ghc_jvm_export_sig_{proto.name}"
        if proto.params:
            param_types = ", ".join(t for t, _ in proto.params)
            param_decls = ", ".join(f"{t} {n}" for t, n in proto.params)
            param_args = ", ".join(n for _, n in proto.params)
        else:
            param_types = "void"
            param_decls = "void"
            param_args = ""
        call = f"(({type_name}){func_name})({param_args})"
        lines.append(f"void* {func_name} = 0;")
        lines.append(f'const char {sig_name}[] = "{sig}";')
        lines.append(
            f"typedef {proto.ret} (*{type_name})({param_types});"
        )
        lines.append(f"{proto.ret} {proto.name}({param_decls})")
        lines.append("{")
        if proto.ret == "void":
            lines.append(f"  if (!{func_name}) {{ return; }}")
            lines.append(f"  {call};")
        else:
            lines.append(f"  if (!{func_name}) {{ return 0; }}")
            lines.append(f"  return {call};")
        lines.append("}")
        lines.append("")
    lines.extend(
        [
            "void* __ghc_jvm_hs_try_putmvar_fp = 0;",
            "void hs_try_putmvar(int cap, void* sp)",
            "{",
            "  if (__ghc_jvm_hs_try_putmvar_fp)",
            "  {",
            "    typedef void (*__ghc_jvm_try_t)(int, void*);",
            "    ((__ghc_jvm_try_t)__ghc_jvm_hs_try_putmvar_fp)(cap, sp);",
            "  }",
            "}",
            "void hs_init(int* argc, char*** argv) { (void)argc; (void)argv; }",
            "void hs_exit(void) {}",
        ]
    )
    return "\n".join(lines) + "\n"


def generate_exports_stub_text(stub_headers: list[str]) -> str:
    """Combine every ``_stub.h`` into one forwarder translation unit."""
    protos: list[ExportProto] = []
    for header in stub_headers:
        protos.extend(parse_stub_prototypes(header))
    return render_exports_stub(protos)


def _deterministic_info(name: str, compress_type: int) -> zipfile.ZipInfo:
    """Fixed-metadata ZIP entry so identical inputs pack byte-identically."""
    info = zipfile.ZipInfo(filename=name, date_time=(1980, 1, 1, 0, 0, 0))
    info.compress_type = compress_type
    info.external_attr = 0o644 << 16
    return info


def _emit_wired_image(
    entries: dict[str, bytes],
    *,
    java: str,
    rts_jar: Path,
    timeout_s: float = 600.0,
) -> bytes:
    """Pre-link the staged program and return ``wired-image.bin`` bytes.

    Stages ``entries`` to a temp jar and runs the RTS pre-link emitter
    (``ghcjvm.rts.WiredImage``) over its recorded
    ``META-INF/ghcjvm/entry.json`` root with the FFI-superset polarity,
    so the emitted table covers every module a native-profile runtime
    can reach. Fail-closed: any emitter failure raises CompileFailed
    rather than shipping an imageless (slow-cold) jar.
    """
    import subprocess
    import tempfile

    tmpdir = Path(tempfile.mkdtemp(prefix="ghc-jvm-wired-"))
    try:
        staged = tmpdir / "staged.jar"
        out = tmpdir / "wired-image.bin"
        with zipfile.ZipFile(staged, "w") as jar:
            jar.writestr(
                _deterministic_info(
                    "META-INF/MANIFEST.MF", zipfile.ZIP_STORED
                ),
                FULL_BACKEND_MANIFEST,
            )
            for name in sorted(entries):
                if name == "META-INF/MANIFEST.MF":
                    continue
                jar.writestr(
                    _deterministic_info(name, zipfile.ZIP_DEFLATED),
                    entries[name],
                )
        argv = [
            java, "-cp", str(rts_jar),
            "ghcjvm.rts.WiredImage", str(staged), str(out),
        ]
        try:
            proc = subprocess.run(
                argv, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=timeout_s,
            )
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise CompileFailed(
                f"wired-image emission failed: {exc}"
            ) from exc
        if proc.returncode != 0 or not out.is_file():
            tail = (proc.stderr or b"").decode("utf-8", "replace")[-2000:]
            raise CompileFailed(
                f"wired-image emitter exit={proc.returncode}: {tail}"
            )
        return out.read_bytes()
    finally:
        shutil.rmtree(tmpdir, ignore_errors=True)


def package_self_contained_jar(
    raw_jar: Path,
    out_jar: Path,
    *,
    user_dylib: Path | None = None,
    rts_jar: Path = FULL_BACKEND_RTS_JAR,
    bc_jar: Path = FULL_BACKEND_BC_JAR,
    native_json: Path = FULL_BACKEND_NATIVE_JSON,
    posi_dylib: Path = FULL_BACKEND_POSI_DYLIB,
    java: str = "java",
    emit_wired_image: bool = True,
) -> None:
    """Merge a driver raw jar into a self-contained ``java -jar`` program.

    Layout mirrors JarAsm: generated entries first, then RTS classes, then
    dependency classes (signing/module metadata stripped), then
    META-INF/ghcjvm/entry.json, META-INF/ghcjvm/native.json, native assets
    under NATIVE/, an optional user FFI dylib under
    META-INF/native/libffi_helper.dylib, the build-time pre-linked
    META-INF/ghcjvm/wired-image.bin (STORED, deterministic), and the fixed
    JarMain manifest.
    """
    entries: dict[str, bytes] = {}
    with zipfile.ZipFile(raw_jar) as jar:
        for info in jar.infolist():
            if info.is_dir():
                continue
            entries[info.filename] = jar.read(info.filename)
    for name, data in _filtered_dep_entries(rts_jar).items():
        entries.setdefault(name, data)
    for name, data in _filtered_dep_entries(bc_jar).items():
        entries.setdefault(name, data)
    entries["META-INF/ghcjvm/entry.json"] = FULL_BACKEND_ENTRY_JSON
    entries["META-INF/ghcjvm/native.json"] = Path(native_json).read_bytes()
    entries["NATIVE/native/darwin64/libposixsignal.dylib"] = Path(
        posi_dylib
    ).read_bytes()
    if user_dylib is not None:
        entries["META-INF/native/libffi_helper.dylib"] = Path(
            user_dylib
        ).read_bytes()
    entries["META-INF/MANIFEST.MF"] = FULL_BACKEND_MANIFEST
    if emit_wired_image:
        entries["META-INF/ghcjvm/wired-image.bin"] = _emit_wired_image(
            entries, java=java, rts_jar=rts_jar,
        )
    out_jar.parent.mkdir(parents=True, exist_ok=True)
    tmp_jar = out_jar.with_name(out_jar.name + ".tmp")
    with zipfile.ZipFile(
        tmp_jar, "w", compression=zipfile.ZIP_DEFLATED, compresslevel=6
    ) as jar:
        jar.writestr(
            _deterministic_info(
                "META-INF/MANIFEST.MF", zipfile.ZIP_STORED
            ),
            entries.pop("META-INF/MANIFEST.MF"),
        )
        for name in sorted(entries):
            jar.writestr(
                _deterministic_info(
                    name,
                    zipfile.ZIP_STORED
                    if name == "META-INF/ghcjvm/wired-image.bin"
                    else zipfile.ZIP_DEFLATED,
                ),
                entries[name],
            )
    tmp_jar.replace(out_jar)


#: JVM flags the warm batch compiler driver accepts. Explicit
#: ``compiler_java_opts`` plus the ``GHC_JVM_COMPILER_JAVA_OPTS``
#: environment string are merged (deduplicated in order) against this
#: prefix allowlist; anything else is refused fail-closed so a typo or a
#: runtime-only property can never silently compile baseline bytecode.
COMPILER_JAVA_OPTS_PREFIXES = (
    "-Dghcjvm.codegen.", "-Dghcjvm.loader.", "-Dghcjvm.opt.", "-X",
)


def validate_compiler_java_opts(flags: Sequence[str]) -> list[str]:
    """Fail-closed validation for warm batch compiler JVM flags.

    Every token must start with one of
    :data:`COMPILER_JAVA_OPTS_PREFIXES`; anything else raises
    :class:`CompileRefused`. Returns a deduplicated (order-preserving)
    copy of the flags.
    """
    clean: list[str] = []
    for tok in flags:
        if not isinstance(tok, str) or not tok.startswith(
            COMPILER_JAVA_OPTS_PREFIXES
        ):
            raise CompileRefused(
                f"batch compiler refuses unsafe flag: {tok!r}"
            )
        if tok not in clean:
            clean.append(tok)
    return clean


class ExeGhcDriver:
    """Unified ``exe:ghc`` driver: ``.hs -> .jar`` in-process, zero Java batch.

    Each compile invokes the resolved ``stage1/ghc --target=jvm`` binary
    directly (``MstgToJvmClass`` in-process); no ``jvm/compiler`` classes
    and no warm batch JVM ever participate. A
    missing binary is a :class:`CompileRefused` at :meth:`start`; a
    nonzero exit or a jar-less success is a :class:`CompileFailed` and
    never leaves a partial jar behind.

    With ``production_boot_jar`` every compile uses the production
    executable door (see :func:`exe_ghc_argv`); a missing/non-file or
    unreadable boot jar refuses before invocation, boot SHA-256/ABI
    ride provenance, and the compiler writes a fresh temporary jar
    beside the output which is validated (``JarMain`` + entry, no
    bridge) and atomically ``os.replace``d onto the output only on
    success, so a missing/stale/malformed result never overwrites a
    pre-existing output file.
    """

    def __init__(
        self,
        *,
        exe_ghc: str | Path | None = None,
        build_root: Path | None = None,
        entry: str | None = None,
        production_boot_jar: str | Path | None = None,
    ) -> None:
        self._explicit = exe_ghc
        self.build_root = build_root
        self.entry = entry
        # Absolutize now, before any compile-time cwd change re-roots it.
        self.production_boot_jar: Path | None = (
            Path(production_boot_jar).absolute()
            if production_boot_jar is not None
            else None
        )
        self.exe_ghc: Path | None = None
        self.info: dict = {}

    def start(self) -> dict:
        """Resolve the unified binary fail-closed; return driver info."""
        if self.production_boot_jar is not None:
            self.production_boot_jar = _absolute_boot_jar(
                self.production_boot_jar
            )
            if _sha256_file(self.production_boot_jar) is None:
                raise CompileRefused(
                    "missing prerequisite for jvm-exe-ghc production "
                    f"boot jar unreadable: {self.production_boot_jar}"
                )
        self.exe_ghc = resolve_exe_ghc(
            self._explicit, build_root=self.build_root
        )
        self.info = exe_ghc_provenance(
            self.exe_ghc, production_boot_jar=self.production_boot_jar
        )
        return self.info

    def provenance(self) -> dict:
        return exe_ghc_provenance(
            self.exe_ghc, production_boot_jar=self.production_boot_jar
        )

    def compile(
        self,
        sources: Sequence[Path],
        output: Path,
        *,
        opt: str = "O1",
        entry: str | None = None,
        include_dirs: Sequence[Path] = (),
        profile: str = "native",
        timeout_s: float = 600.0,
        cwd: Path | None = None,
        extra_flags: Sequence[str] = (),
    ) -> dict:
        """Compile ``sources`` to ``output`` jar; return status+provenance."""
        if self.exe_ghc is None:
            self.start()
        if self.exe_ghc is None:  # start() refused above; unreachable
            raise CompileRefused("jvm-exe-ghc driver not started")
        output = Path(output)
        if self.production_boot_jar is not None:
            # Fresh mkstemp jar beside the (absolute) output: a compiler
            # that writes nothing leaves our empty placeholder, which
            # fails validation, so stale output never masquerades as
            # fresh and a refusal never touches a pre-existing output.
            final = output.absolute()
            final.parent.mkdir(parents=True, exist_ok=True)
            fd, temp_name = tempfile.mkstemp(prefix=f".{final.name}.", suffix=".jar", dir=final.parent)
            os.close(fd)
            temp = Path(temp_name)
            try:
                argv = exe_ghc_argv(
                    self.exe_ghc, sources, temp, opt=opt,
                    entry=entry if entry is not None else self.entry,
                    include_dirs=include_dirs, profile=profile, extra_flags=extra_flags,
                    production_boot_jar=self.production_boot_jar,
                )
                try:
                    proc = subprocess.run(argv, cwd=str(cwd) if cwd else None,
                                          capture_output=True, timeout=timeout_s)
                except FileNotFoundError as exc:
                    raise CompileRefused(f"jvm-exe-ghc not found: {exc}") from exc
                tail = (proc.stderr or b"").decode("utf-8", "replace")[-2000:]
                if proc.returncode != 0:
                    raise CompileFailed(f"jvm-exe-ghc failed (exit={proc.returncode}): {tail}")
                if not temp.is_file() or not temp.stat().st_size:
                    raise CompileFailed(
                        "production compile left no fresh output (stale output refused)"
                    )
                refusal = _production_jar_refusal(temp)
                if refusal:
                    raise CompileFailed(f"invalid production jar (exit=0): {refusal}: {tail}")
                os.replace(temp, final)
            finally:
                temp.unlink(missing_ok=True)
            return {
                "status": "ok", "compiler": "jvm-exe-ghc", "output": str(final),
                "argv": argv,
                "provenance": self.provenance(),
            }
        argv = exe_ghc_argv(
            self.exe_ghc, sources, output, opt=opt,
            entry=entry if entry is not None else self.entry,
            include_dirs=include_dirs, profile=profile, extra_flags=extra_flags,
        )
        output.parent.mkdir(parents=True, exist_ok=True)
        try:
            proc = subprocess.run(
                argv, cwd=str(cwd) if cwd else None,
                capture_output=True, timeout=timeout_s,
            )
        except FileNotFoundError as exc:
            raise CompileRefused(f"jvm-exe-ghc not found: {exc}") from exc
        if proc.returncode != 0 or not output.is_file():
            if output.is_file():
                output.unlink()
            tail = (proc.stderr or b"").decode("utf-8", "replace")[-2000:]
            raise CompileFailed(
                f"jvm-exe-ghc failed (exit={proc.returncode}): {tail}"
            )
        return {
            "status": "ok",
            "compiler": "jvm-exe-ghc",
            "argv": argv,
            "provenance": self.provenance(),
        }


class FullBackendDriver:
    """Persistent warm-JVM batch compiler; one process per campaign."""

    def __init__(
        self,
        *,
        java: str = "java",
        source_repo: Path = SOURCE_REPO,
        build_root: Path = BUILD_ROOT,
        compiler_java_opts: Sequence[str] = (),
    ) -> None:
        self.java = java
        self.source_repo = source_repo
        self.build_root = build_root
        self.compiler_java_opts: list[str] = validate_compiler_java_opts(
            list(compiler_java_opts)
        )
        self._proc = None
        self.info: dict = {}
        try:
            import threading as _threading

            self._lock = _threading.Lock()
        except Exception:  # pragma: no cover - no threads available
            self._lock = None

    @property
    def proc(self):  # read-only backward-compatible alias for self._proc
        return self._proc

    def start(self, timeout: float = 300.0) -> dict:
        import os
        import queue
        import subprocess
        import threading

        # Missing prerequisites are refused before any process launch.
        # Everything after a successful launch is a run failure, never a
        # refusal: timeouts surface as subprocess.TimeoutExpired and any
        # other startup malfunction as CompileFailed.
        if shutil.which(self.java) is None and not Path(self.java).is_file():
            raise CompileRefused(f"batch driver java not found: {self.java}")
        compiler_classes = self.build_root / "jvm" / "compiler"
        if not compiler_classes.is_dir():
            raise CompileRefused(
                "batch driver classes missing: "
                f"{compiler_classes} (no .build/jvm/compiler)"
            )
        classpath = (
            f"{self.build_root}/jvm/rts:{self.build_root}/jvm/compiler:"
            f"{self.build_root}/jvm/compiler-test"
        )
        env = dict(os.environ)
        env["GHC_JVM_HOME"] = str(self.build_root / "boot-archive")
        tmpdir = self.build_root / "tmp"
        try:
            tmpdir.mkdir(parents=True, exist_ok=True)
        except OSError:
            pass
        import shlex

        # Explicit constructor opts ride alongside the environment
        # string (environment first, deduplicated in order); both go
        # through the same prefix allowlist so a campaign
        # --jvm-extra-flags codegen/opt/loader toggle actually reaches
        # the batch compiler JVM instead of compiling baseline bytecode.
        try:
            env_opts = shlex.split(
                os.environ.get("GHC_JVM_COMPILER_JAVA_OPTS", "")
            )
        except ValueError as exc:
            raise CompileRefused(
                f"GHC_JVM_COMPILER_JAVA_OPTS does not shlex-split: {exc}"
            )
        try:
            compiler_opts = validate_compiler_java_opts(
                [*env_opts, *self.compiler_java_opts]
            )
        except CompileRefused as exc:
            raise CompileRefused(
                f"GHC_JVM_COMPILER_JAVA_OPTS refuses unsafe flag: {exc}"
            ) from exc
        self.compiler_java_opts = compiler_opts
        try:
            self._proc = subprocess.Popen(
                [
                    self.java, "-Xmx4g", "-XX:ActiveProcessorCount=4",
                    f"-Djava.io.tmpdir={tmpdir}",
                    *compiler_opts,
                    "-cp", classpath,
                    "ghcjvm.compiler.UpstreamTestsuiteBatchDriver",
                ],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL, text=True, bufsize=1,
                cwd=str(self.source_repo), env=env, start_new_session=True,
            )
        except OSError as exc:
            raise CompileRefused(f"batch driver launch failed: {exc}")
        try:
            assert self._proc.stdout is not None
            line = self._readline(timeout)
            import json

            try:
                ready = json.loads(line)
            except ValueError:
                raise CompileFailed(
                    f"batch driver startup produced no READY line: {line[:200]}"
                )
            if ready.get("event") != "ready":
                raise CompileFailed(f"batch driver fatal at startup: {ready}")
        except BaseException:
            # A failed or timed-out startup must never leak the 2 GiB JVM.
            try:
                self.stop()
            except Exception:  # noqa: BLE001
                pass
            raise
        self.info = {
            **ready,
            "provenance": full_backend_provenance(include_boot_archive=True),
            "compiler_java_opts": list(compiler_opts),
        }
        return ready

    def _readline(self, timeout: float) -> str:
        import queue
        import subprocess
        import threading

        assert self._proc is not None and self._proc.stdout is not None
        holder: queue.Queue[str] = queue.Queue()

        def _read() -> None:
            try:
                holder.put(self._proc.stdout.readline())
            except Exception as exc:  # noqa: BLE001
                holder.put(f"__ERROR__ {exc}")

        thread = threading.Thread(target=_read, daemon=True)
        thread.start()
        try:
            line = holder.get(timeout=timeout)
        except queue.Empty:
            # A live but silent driver: a real timeout, never a refusal.
            raise subprocess.TimeoutExpired(
                cmd="FullBackendDriver", timeout=timeout
            )
        if line.startswith("__ERROR__"):
            raise CompileFailed(f"batch driver read failed: {line}")
        if line == "":
            raise CompileFailed("batch driver exited (EOF on stdout)")
        return line

    def compile(
        self,
        test_id: str,
        jstg: list[Path],
        out_jar: Path,
        *,
        stats_json: Path | None = None,
    ) -> dict:
        import json
        import subprocess

        if self._proc is None or self._proc.stdin is None:
            raise CompileFailed("batch driver is not running")
        payload: dict[str, object] = {
            "id": test_id,
            "jstg": [str(p) for p in jstg],
            "out": str(out_jar),
        }
        if stats_json is not None:
            payload["stats_json"] = str(stats_json)
        request = json.dumps(payload)
        lock = self._lock
        if lock is not None:
            lock.acquire()
        try:
            try:
                self._proc.stdin.write(request + "\n")
                self._proc.stdin.flush()
            except BrokenPipeError as exc:
                raise CompileFailed(f"batch driver write failed: {exc}")
            try:
                line = self._readline(180.0)
            except subprocess.TimeoutExpired:
                # A timed-out request leaves a stale reader and a
                # desynchronized stream: restart the driver and retry the
                # same request once before failing the cell. A second
                # timeout propagates as compile-timeout.
                try:
                    self.stop()
                finally:
                    self.start()
                try:
                    assert self._proc is not None
                    assert self._proc.stdin is not None
                    self._proc.stdin.write(request + "\n")
                    self._proc.stdin.flush()
                except BrokenPipeError as exc:
                    raise CompileFailed(
                        f"batch driver write failed: {exc}"
                    )
                line = self._readline(180.0)
        finally:
            if lock is not None:
                lock.release()
        try:
            response = json.loads(line)
        except ValueError:
            raise CompileFailed(f"batch driver bad response: {line[:200]}")
        if response.get("id") != test_id:
            raise CompileFailed(
                "batch driver id mismatch: want "
                f"{test_id} got {response.get('id')}"
            )
        return response

    def stop(self) -> None:
        import os
        import signal

        proc, self._proc = self._proc, None
        if proc is None:
            return
        # 1. Politely ask a live child to quit. The pipes are never
        # touched here: a daemon reader thread may still be blocked
        # inside proc.stdout.readline(), holding the BufferedReader
        # lock, and closing stdout from this thread would deadlock
        # until the child exits.
        try:
            if proc.poll() is None and proc.stdin is not None:
                try:
                    proc.stdin.write('{"cmd":"quit"}\n')
                    proc.stdin.flush()
                except Exception:  # noqa: BLE001
                    pass
        except Exception:  # noqa: BLE001
            pass
        # 2. Terminate the child (and its process group) and reap it.
        # The exiting child closes the write end of stdout/stderr, which
        # unblocks any reader thread before any pipe is closed below.
        try:
            try:
                os.killpg(os.getpgid(proc.pid), signal.SIGTERM)
            except (ProcessLookupError, PermissionError, OSError):
                try:
                    proc.terminate()
                except Exception:  # noqa: BLE001
                    pass
            proc.wait(timeout=5)
        except Exception:  # noqa: BLE001
            try:
                try:
                    os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
                except (ProcessLookupError, PermissionError, OSError):
                    pass
                try:
                    proc.kill()
                except Exception:  # noqa: BLE001
                    pass
                proc.wait(timeout=5)
            except Exception:  # noqa: BLE001
                pass
        # 3. Only after the child has exited, close our pipe ends.
        for pipe in (
            getattr(proc, "stdin", None),
            getattr(proc, "stdout", None),
            getattr(proc, "stderr", None),
        ):
            try:
                if pipe is not None:
                    pipe.close()
            except Exception:  # noqa: BLE001
                pass


# ---------------------------------------------------------------------------
# Wave 19-5 shared Leyden -XX:AOTCache launcher wiring (default RTS +
# boot-archive cache in whole-process launcher builds).
# ---------------------------------------------------------------------------
#
# The shared cache is recorded ONCE per suite over a content-hashed shared
# JAR (RTS + boot-archive + bcprov) and mapped by every downstream program
# via the appended ``-cp`` prefix (``-cp <shared>:<program>
# -Dghcjvm.app.jar=<program> ghcjvm.rts.JarMain``). Mechanics live in
# ``scripts/leyden_aot_cache.py`` (loaded lazily by path so this harness
# module never hard-depends on the scripts directory); these wrappers add
# the campaign defaults (opt-outs, Leyden-support probe, provenance).

_LEYDEN_HELPER = None


def _load_leyden():
    """Import ``scripts/leyden_aot_cache.py`` by path (``None`` if absent)."""
    global _LEYDEN_HELPER
    if _LEYDEN_HELPER is not None:
        return _LEYDEN_HELPER
    try:
        import importlib.util as _importlib_util

        helper_path = REPO_ROOT / "scripts" / "leyden_aot_cache.py"
        spec = _importlib_util.spec_from_file_location(
            "leyden_aot_cache", helper_path
        )
        if spec is None or spec.loader is None:
            return None
        module = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(module)
        _LEYDEN_HELPER = module
    except Exception:  # noqa: BLE001 - AOT is an optimization, never a gate
        return None
    return _LEYDEN_HELPER


def suite_aot_state(
    *,
    java: str,
    variant: str = "temurin",
    cache_dir=None,
    extra_jvm_flags: list[str] | None = None,
    disabled: bool = False,
    training_profile: str = "cold",
):
    """Resolve the shared AOT cache for a campaign (None when not usable).

    Returns ``(helper, shared_jar, aot_path)`` with ``aot_path`` None when
    the suite must run uncached: explicit ``disabled`` (``--no-aot-cache``),
    the ``GHC_JVM_NO_AOT`` / ``-Dghcjvm.aot=false`` opt-outs, a runtime
    without Leyden support (pre-25 GraalVM per the helper probe,
    preserving INV-COMP-003), an unknown variant, explicit user
    ``-XX:AOT*`` flags (user owns the dimension), or missing RTS/boot/bcprov
    inputs. Assembles the shared JAR and records/creates the cache on first
    use (lockfile-serialized, atomic); reuses the content-hashed artifacts
    on later campaigns. Never raises for missing prerequisites: callers
    treat ``(helper, None, None)`` as "run uncached".
    """
    helper = _load_leyden()
    if helper is None or disabled:
        return helper, None, None
    if variant not in ("temurin", "graalvm"):
        return helper, None, None
    try:
        if helper.aot_dimension_disabled(extra_jvm_flags):
            return helper, None, None
        if not helper.leyden_aot_supported(java):
            return helper, None, None
        rts_jar = BUILD_ROOT / "jvm" / "ghc-jvm-rts.jar"
        rts_source = rts_jar if rts_jar.is_file() else BUILD_ROOT / "jvm" / "rts"
        boot_jar = BUILD_ROOT / "boot-archive" / "boot-archive.jar"
        bc_jar = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"
        for required in (boot_jar, bc_jar):
            if not required.is_file():
                return helper, None, None
        if not (rts_source.is_dir() or rts_source.is_file()):
            return helper, None, None
        out_dir = Path(cache_dir) if cache_dir is not None else helper.default_cache_dir()
        # Shared-JAR identity includes RTS+boot+bcprov bytes; hash a stable
        # probe of inputs first so unchanged suites skip reassembly fast.
        import hashlib as _hashlib

        include_boot = training_profile != "warm"
        digest = _hashlib.sha256()
        if not include_boot:
            digest.update(b"warm-rts-only\0")
        probes = (boot_jar, bc_jar) if include_boot else (bc_jar,)
        for probe in probes:
            with open(probe, "rb") as handle:
                while True:
                    chunk = handle.read(1 << 20)
                    if not chunk:
                        break
                    digest.update(chunk)
        if rts_source.is_dir():
            for path in sorted(rts_source.rglob("*.class")):
                digest.update(path.relative_to(rts_source).as_posix().encode())
                digest.update(path.read_bytes())
        else:
            digest.update(rts_source.read_bytes())
        inputs_key = digest.hexdigest()
        prefix = "ghc-jvm-shared-inputs-" if include_boot else "ghc-jvm-shared-warm-inputs-"
        shared_jar = out_dir / f"{prefix}{inputs_key}.jar"
        if not shared_jar.is_file():
            helper.assemble_shared_jar(
                rts_source, boot_jar, bc_jar, shared_jar, include_boot=include_boot
            )
        aot_path = helper.ensure_shared_cache(
            java, shared_jar, out_dir, extra_jvm_flags=extra_jvm_flags,
            training_profile=training_profile,
        )
        return helper, shared_jar, aot_path
    except Exception:  # noqa: BLE001 - AOT is an optimization, never a gate
        return helper, None, None


def aot_program_argv(
    helper,
    *,
    java: str,
    shared_jar,
    program_jar,
    aot_path,
    jvm_flags: list[str] | None = None,
    profile_flags: list[str] | None = None,
    program_args: list[str] | None = None,
    tmpdir=None,
) -> list[str] | None:
    """Cached launch argv for one program, or None when uncached.

    ``jvm_flags`` are the campaign ergonomics + validated extras (heap
    included); ``profile_flags`` pin the RTS profile. Returns None when any
    input is missing so callers fall back to their plain ``-jar`` argv.
    """
    if helper is None or shared_jar is None or aot_path is None:
        return None
    try:
        return helper.cached_program_argv(
            java,
            Path(shared_jar),
            Path(program_jar),
            Path(aot_path),
            jvm_flags=jvm_flags,
            profile_flags=profile_flags,
            program_args=program_args,
            tmpdir=str(tmpdir) if tmpdir is not None else None,
        )
    except Exception:  # noqa: BLE001 - fall back to uncached launch
        return None


def launcher_env_for_aot(helper, *, shared_jar, aot_path) -> dict[str, str]:
    """Thin-launcher environment for shared-cache mode (empty when uncached)."""
    if helper is None or shared_jar is None or aot_path is None:
        return {}
    try:
        return helper.launcher_env_for_aot(Path(aot_path), Path(shared_jar))
    except Exception:  # noqa: BLE001 - fall back to uncached launch
        return {}
