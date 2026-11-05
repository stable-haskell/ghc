# SPDX-License-Identifier: Apache-2.0
"""Compiler matrix adapters and artifact footprint accounting (Sections 10-11).

Five invocation categories: native-ghc, jvm-stage1-cli (explicitly
--no-daemon), jvm-ghcd (product daemon), jvm-stage2 (backend-only JSTG input
vs source_composite native-frontend-plus-Stage-2 pipeline), and
jvm-java-batch (separate Java batch backend variant).
"""
from __future__ import annotations

import shutil
import zipfile
from dataclasses import dataclass, field
from pathlib import Path

COMPILERS = (
    "native-ghc",
    "jvm-stage1-cli",
    "jvm-ghcd",
    "jvm-stage2",
    "jvm-java-batch",
)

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
    """A compiler binding refused the workload; timing is not accepted."""


PROFILES = ("native", "pure")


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
) -> list[str]:
    """Build the timed invocation argv for one compiler category.

    Raises CompileRefused for unsupported combinations (Stage 2 backend-only
    never accepts .hs input; a missing daemon socket is not silently served
    by a CLI fallback; source_composite is a two-step pipeline built by
    build_composite_steps, never a single pseudo-executable).
    """
    if compiler not in COMPILERS:
        raise CompileRefused(f"unknown compiler category: {compiler}")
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
        if repo_root is not None:
            argv += ["--repo-root", str(repo_root)]
        return argv + ["-o", str(output), str(source)]
    if compiler == "jvm-ghcd":
        if socket is None:
            raise CompileRefused("jvm-ghcd requires an explicit daemon socket")
        argv = [tool, "--daemon", "--socket", str(socket), f"-{opt}",
                "--prune", "--profile", profile]
        if repo_root is not None:
            argv += ["--repo-root", str(repo_root)]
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
        if repo_root is not None:
            argv += ["--repo-root", str(repo_root)]
        return argv + ["-o", str(output), str(source)]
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
    step2 = [java, *jvm_profile_defines(profile), "-jar", str(stage2_jar)]
    if repo_root is not None:
        step2 += ["--repo-root", str(repo_root)]
    step2 += ["--prune" if prune == "host-assisted" else "--pure-haskell-prune"]
    step2 += ["--profile", profile]
    step2 += ["-o", str(output), str(jstg_path)]
    return (step1, jstg_path, step2)


def classify_jar_entry(name: str) -> str:
    """Map a JAR entry path to one disjoint footprint category."""
    lower = name.lower()
    if name.startswith("META-INF/ghcjvm/"):
        return "link metadata"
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
