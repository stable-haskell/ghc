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
#: producer metadata. The boot libraries compile at a fixed plain
#: configuration; recording the pinned flag set documents which
#: frontend flags the archive is (and is not) built with, so a
#: default-on co-tuning toolchain never silently invalidates the
#: archive's ``.hi`` compatibility.
FRONTEND_FLAGS_DEFAULT = (
    "-fdicts-strict -fspec-constr -flate-dmd-anal -funbox-small-strict-fields"
)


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


def refresh(repo_root: Path, frontend_flags: str = FRONTEND_FLAGS_DEFAULT) -> dict[str, object]:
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
        evidence_lines = [
            "producer reference-java-bootstrap",
            f"argv: {argv_str}",
            f"frontend_flags: {frontend_flags}",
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
        for k, v in profile.items():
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

        return {
            "status": "refreshed",
            "docs_compiled": len(docs),
            "stored_links": stored_count,
            "archive_sha256": arch_sha,
            "output_bytes": (boot_dir / "boot-archive.jar").stat().st_size,
            "compiler_jar_sha256": compiler_sha,
            "rts_jar_sha256": rts_sha,
            "producer_receipt_sha256": receipt_sha,
        }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument(
        "--frontend-flags",
        default=FRONTEND_FLAGS_DEFAULT,
        help="space-separated frontend flag set recorded as "
        "producer metadata (default: pinned W25 co-tune set)",
    )
    args = parser.parse_args(argv)
    summary = refresh(args.root.resolve(), frontend_flags=args.frontend_flags)
    print(json.dumps(summary, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
