#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""In-place atomic refresh of `.build/boot-archive/boot-archive.jar` & stamps.

Recompiles the prepared `.build/boot-archive/docs/*.jstg.json` boot library
(`ghc-internal`, `base`, `ghc-bignum`) with the current `.build/jvm` compiler
and RTS jars, regenerates `boot-links-stored.jar` (deterministic ZIP_STORED
`(1980, 1, 1, 0, 0, 0)` `.link.json` index matching `ExecutableJarAssembler`),
refreshes `producer-evidence.txt` + compiler/RTS SHA-256 stamps (and optional
`.build/testsuite-closure` stamp), re-emits `boot-archive-manifest.json`, and
atomically replaces each file in `.build/boot-archive/` so concurrent readers
never observe partial writes.

Wave 22A: `--reexport-docs` re-exports the `.jstg.json` docs from pinned
GHC 9.14 source in dependency order before the jar rebuild, and
`--frontend-cotune` selects the W18-1 co-tuning passes (`-O1
-fdicts-strict -fspec-constr -flate-dmd-anal`), recording the effective
`frontend_flags` in `producer-evidence.txt`, the manifest `profile` map
(schema-2 safe: `profile` is a free-form string map), and the JSON
summary. Without either flag the refresh stays a fast bytecode-only
rebuild with byte-identical behavior.

Wave 30F: `--o2-unfoldings` selects the Hadrian-equivalent `-O2`
cross-module unfolding set for `--reexport-docs` and records the full
`-O2 ...` `frontend_flags` the same way.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

#: W25 selective frontend co-tuning passes recorded as boot-archive
#: producer metadata.
FRONTEND_FLAGS_DEFAULT = (
    "-fdicts-strict -fspec-constr -flate-dmd-anal -funbox-small-strict-fields"
)

#: Wave 22A: pinned frontend flag set for boot docs, mirroring
#: ``SourceDriver.FRONTEND_COTUNE_FLAGS`` (W18-1 selective co-tuning)
#: on top of the ``-O1`` opt: ``-O1 -fdicts-strict -fspec-constr
#: -flate-dmd-anal``. Recorded verbatim as ``frontend_flags`` in
#: ``producer-evidence.txt`` and the manifest ``profile`` map whenever
#: ``--frontend-cotune`` (or a cotuned ``--reexport-docs`` run)
#: declares the doc set carries these flags.
FRONTEND_OPT = "-O1"
FRONTEND_COTUNE_FLAGS = ("-fdicts-strict", "-fspec-constr", "-flate-dmd-anal")
FRONTEND_FLAGS = (FRONTEND_OPT, *FRONTEND_COTUNE_FLAGS)

#: Wave 30F: full ``-O2`` cross-module unfolding and specialization passes
#: recorded for ``--o2-unfoldings`` boot-doc re-exports, mirroring
#: ``SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS`` (plus the W25 small-strict
#: field unboxing the Python-side co-tuning tuple otherwise lacks).
#: ``frontend_flags(cotune, o2_unfoldings=True)`` returns the full
#: ``-O2`` set verbatim.
FRONTEND_O2_OPT = "-O2"
FRONTEND_O2_UNFOLDING_FLAGS = (
    "-funbox-small-strict-fields",
    "-fexpose-all-unfoldings",
    "-fspecialise-aggressively",
)

#: Pinned GHC 9.14 oracle for doc re-export (same default as the Makefile
#: ``PINNED_GHC``). Only consulted for ``--reexport-docs``.
PINNED_GHC_ENV = "PINNED_GHC"

#: Pinned GHC source root for doc re-export (``libraries/ghc-internal``,
#: ``libraries/ghc-bignum``, ``libraries/base``). Only consulted for
#: ``--reexport-docs``.
GHC_ROOT_ENV = "GHC_JVM_GHC_ROOT"

#: Candidate library dirs (in order) under the GHC source root when
#: resolving a boot doc stem to its defining ``.hs`` source.
GHC_LIB_DIRS = ("libraries/ghc-internal", "libraries/ghc-bignum", "libraries/base")


def frontend_flags(cotune: bool, *, o2_unfoldings: bool = False) -> list[str]:
    """Effective frontend flag list: ``-O1`` plus the co-tuning passes.

    Mirrors the ``SourceDriver --frontend-cotune`` contract (and the
    ``compile_adapters.FRONTEND_COTUNE_FLAGS`` mirror): plain ``-O1``
    unless opted in, ``-O1 -fdicts-strict -fspec-constr -flate-dmd-anal``
    with ``--frontend-cotune``.

    Wave 30F: with ``o2_unfoldings`` (``--o2-unfoldings``) the full
    Hadrian-equivalent ``-O2`` cross-module unfolding set is returned
    verbatim, regardless of ``cotune``. The default (``o2_unfoldings``
    unset) is byte-identical to the historical one-argument behavior.
    """
    if o2_unfoldings:
        return [FRONTEND_O2_OPT, *FRONTEND_COTUNE_FLAGS, *FRONTEND_O2_UNFOLDING_FLAGS]
    return [FRONTEND_OPT, *(FRONTEND_COTUNE_FLAGS if cotune else ())]


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def build_stored_links_jar(boot_jar: Path, out_stored_jar: Path) -> int:
    count = 0
    with zipfile.ZipFile(boot_jar, "r") as src, zipfile.ZipFile(
        out_stored_jar, "w"
    ) as dst:
        for info in src.infolist():
            if info.is_dir() or not info.filename.endswith(".link.json"):
                continue
            payload = src.read(info.filename)
            zi = zipfile.ZipInfo(
                filename=info.filename, date_time=(1980, 1, 1, 0, 0, 0)
            )
            zi.compress_type = zipfile.ZIP_STORED
            zi.external_attr = 0o644 << 16
            dst.writestr(zi, payload, compress_type=zipfile.ZIP_STORED)
            count += 1
    return count


def find_java() -> Path:
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    which_java = shutil.which("java")
    if which_java:
        return Path(which_java)
    raise SystemExit("refresh_boot_archive: JAVA_HOME/bin/java or java on PATH required")


def resolve_ghc_exe(explicit: str | None) -> Path:
    """Pinned GHC 9.14 oracle for ``--reexport-docs`` (explicit ``--ghc`` or ``$PINNED_GHC``)."""
    raw = explicit or os.environ.get(PINNED_GHC_ENV, "")
    if not raw:
        raise SystemExit(
            "refresh_boot_archive: --reexport-docs needs the pinned GHC 9.14 "
            f"oracle: pass --ghc or set ${PINNED_GHC_ENV}"
        )
    exe = Path(raw)
    if not exe.is_file() or not os.access(exe, os.X_OK):
        raise SystemExit(f"refresh_boot_archive: pinned GHC oracle not executable: {exe}")
    return exe


def resolve_ghc_root(explicit: str | None) -> Path:
    """Pinned GHC source root for ``--reexport-docs`` (explicit ``--ghc-root`` or ``$GHC_JVM_GHC_ROOT``)."""
    raw = explicit or os.environ.get(GHC_ROOT_ENV, "")
    if not raw:
        raise SystemExit(
            "refresh_boot_archive: --reexport-docs needs the pinned GHC source root "
            f"(`libraries/...`): pass --ghc-root or set ${GHC_ROOT_ENV}"
        )
    root = Path(raw)
    for lib in GHC_LIB_DIRS:
        if (root / lib).is_dir():
            return root
    raise SystemExit(
        f"refresh_boot_archive: GHC source root has none of {list(GHC_LIB_DIRS)}: {root}"
    )


def resolve_doc_source(ghc_root: Path, doc: Path) -> tuple[Path, Path]:
    """Map a boot doc to its defining ``.hs`` source: ``<Stem>.jstg.json`` in
    dependency (index) order resolves ``A.B.C`` to ``A/B/C.hs`` under the
    first candidate library dir that holds it. Returns ``(source, srcdir)``
    with ``srcdir`` the ``-i`` root. Refuses loudly on no match."""
    stem = doc.name
    if stem.endswith(".jstg.json"):
        stem = stem[: -len(".jstg.json")]
    rel = Path(stem.replace(".", "/") + ".hs")
    for lib in GHC_LIB_DIRS:
        cand = ghc_root / lib / rel
        if cand.is_file():
            return cand, ghc_root / lib
    raise SystemExit(
        f"refresh_boot_archive: no .hs source for boot doc {doc.name} "
        f"under {ghc_root} ({list(GHC_LIB_DIRS)})"
    )


def reexport_docs(
    docs: list[Path],
    *,
    ghc_exe: Path,
    ghc_root: Path,
    cotune: bool,
    log_dir: Path,
    o2_unfoldings: bool = False,
) -> dict[str, str]:
    """Re-export every boot doc from pinned GHC 9.14 source in dependency
    (index) order with ``-O1`` plus the co-tuning passes when ``cotune``,
    or the full ``-O2`` unfolding set when ``o2_unfoldings``."""
    flags = frontend_flags(cotune, o2_unfoldings=o2_unfoldings)
    replaced: dict[str, str] = {}
    for doc in docs:
        source, srcdir = resolve_doc_source(ghc_root, doc)
        with tempfile.TemporaryDirectory(prefix=f".reexport-{doc.stem}-") as tmp_s:
            tmp = Path(tmp_s)
            cmd = [
                str(ghc_exe),
                "--jstg-out",
                str(tmp),
                *flags,
                "-no-link",
                "-outputdir",
                str(tmp),
                f"-i{srcdir}",
                str(source),
            ]
            log_path = log_dir / f"reexport-{doc.stem}.log"
            with log_path.open("wb") as log_f:
                proc = subprocess.run(cmd, stdout=log_f, stderr=subprocess.STDOUT)
            if proc.returncode != 0:
                tail = log_path.read_text(encoding="utf-8", errors="replace")[-2000:]
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} failed "
                    f"(rc={proc.returncode}, {source}):\n{tail}"
                )
            exported = sorted(tmp.rglob("*.jstg.json"))
            if len(exported) != 1:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} produced "
                    f"{len(exported)} .jstg.json files (want exactly 1)"
                )
            payload = exported[0].read_bytes()
            try:
                obj = json.loads(payload.decode("utf-8"))
            except (ValueError, UnicodeDecodeError) as exc:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} is not JSON: {exc}"
                )
            if not isinstance(obj, dict) or obj.get("module") is None:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} has no module field"
                )
            doc.write_bytes(payload)
            replaced[doc.name] = sha256_file(doc)
    return replaced


def profile_entries(
    profile: dict[str, str], recorded: list[str] | None
) -> list[tuple[str, str]]:
    """Manifest ``profile`` entries: the old profile plus ``frontend_flags``
    (space-joined) when ``recorded`` declares the doc set carries those
    flags, overriding any stale ``frontend_flags`` the old profile holds.
    Schema-2 safe: ``profile`` stays a free-form string map."""
    rows = [(k, v) for k, v in profile.items() if k != "frontend_flags"]
    if recorded is not None:
        rows.append(("frontend_flags", " ".join(recorded)))
    return rows


def refresh(
    repo_root: Path,
    *,
    frontend_flags_str: str = FRONTEND_FLAGS_DEFAULT,
    reexport_docs_flag: bool = False,
    frontend_cotune: bool = False,
    ghc: str | None = None,
    ghc_root: str | None = None,
    o2_unfoldings: bool = False,
) -> dict[str, object]:
    build_root = repo_root / ".build"
    boot_dir = build_root / "boot-archive"
    index_path = boot_dir / "bootlib.index.json"
    old_manifest_path = boot_dir / "boot-archive-manifest.json"
    compiler_jar = build_root / "jvm" / "ghc-jvm-compiler.jar"
    rts_jar = build_root / "jvm" / "ghc-jvm-rts.jar"
    bcprov_jar = build_root / "deps" / "bcprov-jdk18on-1.83.jar"
    licenses_dir = boot_dir / "licenses"
    closure_dir = build_root / "testsuite-closure"

    for req in (index_path, old_manifest_path, compiler_jar, rts_jar, bcprov_jar):
        if not req.is_file():
            raise SystemExit(f"refresh_boot_archive: missing required input: {req}")
    if not licenses_dir.is_dir():
        raise SystemExit(f"refresh_boot_archive: missing licenses dir: {licenses_dir}")

    index_obj = json.loads(index_path.read_text(encoding="utf-8"))
    old_manifest = json.loads(old_manifest_path.read_text(encoding="utf-8"))

    docs: list[Path] = []
    for entry in index_obj["docs"]:
        rel = entry["path"]
        p = Path(rel) if os.path.isabs(rel) else (boot_dir / rel)
        if not p.is_file():
            raise SystemExit(f"refresh_boot_archive: missing boot doc: {p}")
        docs.append(p)
    if not docs:
        raise SystemExit("refresh_boot_archive: bootlib.index.json lists 0 docs")

    # Wave 22A: optional JSTG re-export from pinned GHC 9.14 source in
    # dependency (index) order. Without it the refresh stays a fast
    # bytecode-only rebuild, which is clean exactly when the prepared
    # docs already carry the recorded frontend flags.
    if reexport_docs_flag:
        ghc_exe = resolve_ghc_exe(ghc)
        root = resolve_ghc_root(ghc_root)
        log_dir = boot_dir / "reexport-logs"
        log_dir.mkdir(parents=True, exist_ok=True)
        new_hashes = reexport_docs(
            docs,
            ghc_exe=ghc_exe,
            ghc_root=root,
            cotune=frontend_cotune,
            log_dir=log_dir,
            o2_unfoldings=o2_unfoldings,
        )
        by_name = {Path(e["path"]).name: e for e in index_obj["docs"]}
        for name, sha in new_hashes.items():
            by_name[name]["sha256"] = sha
        index_path.write_text(
            json.dumps(index_obj, indent=2, sort_keys=False) + "\n", encoding="utf-8"
        )

    # The recorded frontend flag set: the re-exported (or already
    # cotuned) doc set carries these flags. Recorded in evidence and the
    # manifest profile only when declared; the legacy path records
    # nothing and stays byte-identical.
    recorded_flags: list[str] | None = (
        frontend_flags(frontend_cotune, o2_unfoldings=o2_unfoldings)
        if (reexport_docs_flag or frontend_cotune or o2_unfoldings)
        else None
    )

    java_bin = find_java()
    cp = f"{compiler_jar}:{rts_jar}:{bcprov_jar}"

    with tempfile.TemporaryDirectory(dir=str(boot_dir), prefix=".refresh-") as tmp_s:
        tmp = Path(tmp_s)
        tmp_jar = tmp / "boot-archive.jar"
        tmp_stored = tmp / "boot-links-stored.jar"
        tmp_log = tmp / "setup-build.log"
        tmp_evidence = tmp / "producer-evidence.txt"
        tmp_manifest = tmp / "boot-archive-manifest.json"

        import shlex

        compiler_opts = [
            tok
            for tok in shlex.split(os.environ.get("GHC_JVM_COMPILER_JAVA_OPTS", ""))
            if tok.startswith(("-Dghcjvm.codegen.", "-Dghcjvm.loader.", "-X"))
        ]
        cmd = [
            str(java_bin),
            "-Xmx1g",
            *compiler_opts,
            "-cp",
            cp,
            "ghcjvm.compiler.Main",
            "--jar",
            str(tmp_jar),
            *[str(d) for d in docs],
        ]
        with tmp_log.open("wb") as log_f:
            proc = subprocess.run(cmd, stdout=log_f, stderr=subprocess.STDOUT)
        if proc.returncode != 0:
            tail = tmp_log.read_text(encoding="utf-8", errors="replace")[-2000:]
            raise SystemExit(
                f"refresh_boot_archive: Main --jar failed (rc={proc.returncode}):\n{tail}"
            )

        stored_count = build_stored_links_jar(tmp_jar, tmp_stored)
        if stored_count == 0:
            raise SystemExit("refresh_boot_archive: 0 .link.json entries in rebuilt boot-archive.jar")

        arch_sha = sha256_file(tmp_jar)
        index_sha = sha256_file(index_path)
        compiler_sha = sha256_file(compiler_jar)
        rts_sha = sha256_file(rts_jar)
        bcprov_sha = sha256_file(bcprov_jar)
        front_sha = old_manifest["frontend_sha256"]
        feature_sha = old_manifest["feature_manifest_sha256"]
        ghc_ver = old_manifest.get("toolchain", {}).get("ghc_version") or old_manifest["profile"]["ghc_version"]
        profile = old_manifest["profile"]

        ver_proc = subprocess.run(
            [str(java_bin), "-version"],
            capture_output=True,
            text=True,
            check=True,
        )
        java_ver_lines = (ver_proc.stderr or ver_proc.stdout).splitlines()[:3]
        java_version = ";".join(java_ver_lines) + ";"

        argv_str = " ".join(
            [
                str(java_bin),
                "-Xmx1g",
                "-cp",
                cp,
                "ghcjvm.compiler.Main",
                "--jar",
                str(boot_dir / "boot-archive.jar"),
                *[str(d) for d in docs],
            ]
        )
        eff_flags = " ".join(recorded_flags) if recorded_flags is not None else frontend_flags_str
        evidence_lines = [
            "producer reference-java-bootstrap",
            f"argv: {argv_str}",
            f"frontend_flags: {eff_flags}",
            f"archive_sha256: {arch_sha}",
            f"output_bytes: {tmp_jar.stat().st_size}",
            f"compiler_jar_sha256: {compiler_sha}",
            f"rts_jar_sha256: {rts_sha}",
            f"bcprov_jar_sha256: {bcprov_sha}",
            f"java_version: {java_version}",
        ]
        tmp_evidence.write_text("\n".join(evidence_lines) + "\n", encoding="utf-8")

        stamp_script = repo_root / "scripts" / "boot_archive_stamp.py"
        stamp_cmd = [
            sys.executable,
            str(stamp_script),
            "stamp",
            "--root",
            str(repo_root),
            "--evidence",
            str(tmp_evidence),
        ]
        if closure_dir.is_dir():
            stamp_cmd.extend(["--closure-dir", str(closure_dir)])
        subprocess.run(stamp_cmd, check=True, capture_output=True, text=True)

        receipt_sha = sha256_file(tmp_evidence)

        lic_args: list[str] = []
        for lic_file in sorted(p for p in licenses_dir.rglob("*") if p.is_file()):
            rel = lic_file.relative_to(licenses_dir).as_posix()
            lic_args.extend(["--license", f"{rel}={sha256_file(lic_file)}"])

        profile_args: list[str] = []
        for k, v in profile_entries(profile, recorded_flags):
            profile_args.extend(["--profile-key", f"{k}={v}"])

        shutil.copy2(index_path, tmp / "bootlib.index.json")
        emit_script = repo_root / "scripts" / "emit_boot_archive_manifest.py"
        emit_cmd = [
            sys.executable,
            str(emit_script),
            "--index-index-json",
            "bootlib.index.json",
            "--archive",
            "boot-archive.jar",
            "--archive-sha256",
            arch_sha,
            "--index-sha256",
            index_sha,
            "--frontend-sha256",
            front_sha,
            "--ghc-version",
            str(ghc_ver),
            "--jdk-profile",
            profile["jdk_profile"],
            "--writer-version",
            old_manifest["writer_version"],
            "--producer",
            old_manifest["producer"]["kind"],
            "--producer-receipt-sha256",
            receipt_sha,
            "--producer-input",
            f"compiler.jar={compiler_sha}",
            "--producer-input",
            f"rts.jar={rts_sha}",
            "--producer-input",
            f"bcprov.jar={bcprov_sha}",
            "--feature-sha256",
            feature_sha,
            *lic_args,
            *profile_args,
            "--out",
            str(tmp_manifest),
        ]
        subprocess.run(emit_cmd, cwd=str(tmp), check=True)

        tmp_arch_sha = tmp / "boot-archive.jar.sha256"
        tmp_arch_sha.write_text(f"{arch_sha}\n", encoding="utf-8")
        tmp_rcpt_sha = tmp / "boot-archive-producer-receipt.sha256"
        tmp_rcpt_sha.write_text(f"{receipt_sha}\n", encoding="utf-8")

        for src_f, dst_name in (
            (tmp_jar, "boot-archive.jar"),
            (tmp_stored, "boot-links-stored.jar"),
            (tmp_log, "setup-build.log"),
            (tmp_evidence, "producer-evidence.txt"),
            (tmp_manifest, "boot-archive-manifest.json"),
            (tmp_arch_sha, "boot-archive.jar.sha256"),
            (tmp_rcpt_sha, "boot-archive-producer-receipt.sha256"),
        ):
            os.chmod(src_f, 0o644)
            os.replace(src_f, boot_dir / dst_name)

        summary: dict[str, object] = {
            "status": "refreshed",
            "docs_compiled": len(docs),
            "stored_links": stored_count,
            "archive_sha256": arch_sha,
            "output_bytes": (boot_dir / "boot-archive.jar").stat().st_size,
            "compiler_jar_sha256": compiler_sha,
            "rts_jar_sha256": rts_sha,
            "producer_receipt_sha256": receipt_sha,
        }
        if recorded_flags is not None:
            summary["frontend_flags"] = recorded_flags
        if reexport_docs_flag:
            summary["docs_reexported"] = len(docs)
        return summary


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument(
        "--frontend-flags",
        default=FRONTEND_FLAGS_DEFAULT,
        help="space-separated frontend flag set recorded as "
        "producer metadata (default: pinned W25 co-tune set)",
    )
    parser.add_argument(
        "--reexport-docs",
        action="store_true",
        help=(
            "Re-export every .jstg.json boot doc from pinned GHC 9.14 source "
            "in dependency (index) order before rebuilding the jars "
            "(needs --ghc/--ghc-root or $PINNED_GHC/$GHC_JVM_GHC_ROOT)."
        ),
    )
    parser.add_argument(
        "--frontend-cotune",
        action="store_true",
        help=(
            "Re-export/declare boot docs with the W18-1 co-tuning passes "
            "(-O1 -fdicts-strict -fspec-constr -flate-dmd-anal) and record "
            "frontend_flags in producer-evidence.txt, the manifest profile, "
            "and the summary."
        ),
    )
    parser.add_argument(
        "--o2-unfoldings",
        action="store_true",
        help=(
            "Re-export/declare boot docs with the Hadrian-equivalent -O2 "
            "cross-module unfolding set (-O2 plus the co-tuning passes, "
            "-funbox-small-strict-fields, -fexpose-all-unfoldings and "
            "-fspecialise-aggressively) and record frontend_flags in "
            "producer-evidence.txt, the manifest profile, and the summary."
        ),
    )
    parser.add_argument(
        "--ghc",
        default=None,
        help="Pinned GHC 9.14 oracle for --reexport-docs (default $PINNED_GHC).",
    )
    parser.add_argument(
        "--ghc-root",
        default=None,
        help="Pinned GHC source root for --reexport-docs (default $GHC_JVM_GHC_ROOT).",
    )
    args = parser.parse_args(argv)
    summary = refresh(
        args.root.resolve(),
        frontend_flags_str=args.frontend_flags,
        reexport_docs_flag=args.reexport_docs,
        frontend_cotune=args.frontend_cotune,
        ghc=args.ghc,
        ghc_root=args.ghc_root,
        o2_unfoldings=args.o2_unfoldings,
    )
    print(json.dumps(summary, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
