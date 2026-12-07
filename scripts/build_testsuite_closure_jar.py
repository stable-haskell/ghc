#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Build (once per compiler+RTS digest) `.build/testsuite-closure/closure-archive.jar`.

The testsuite closure (`.build/testsuite-closure/*.jstg.json`, ensured by
`scripts/build_testsuite_closure.py`) holds library documents the
`jvm-unknown-java25-ghc` link lane must resolve (Control.Arrow,
Text.PrettyPrint.*, Data.ByteString.*, Data.Set.*, Data.Array.*,
GHC.Internal.System.Mem, ...). The standalone driver consumes them
opt-in through `GHC_JVM_EXTRA_CLOSURE_DOCS_DIR` (documents, riding as
`--ref-doc`) and `GHC_JVM_EXTRA_CLOSURE_JAR` (this archive, merged as a
further `--program` at assembly).

This helper compiles exactly the closure documents into one library JAR
with the installed compiler -- `ghcjvm.compiler.Main --ref-doc
<boot-docs> --jar closure-archive.jar <closure-docs>` (never
`--require-entry`: a library set, exactly like the driver's library
link lane) -- and records a digest binding the compiler+RTS jars, the
boot index bytes, and every closure document. A matching digest with a
present archive is a zero-cost no-op; any drift rebuilds once.

No network, no downloads, no silent skips: absent inputs (no closure
documents, no installed toolchain jars, no boot index) no-op with a
stderr note and exit 0 so clean checkouts keep the driver's legacy
behaviour; present-but-broken inputs rebuild-fail loudly (exit 1).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from build_testsuite_closure import ensure_testsuite_closure

COMPILER_NAME = "jvm-unknown-java25-ghc"
CLOSURE_JAR_NAME = "closure-archive.jar"
CLOSURE_DIGEST_NAME = "closure-archive.digest"
BUILD_TIMEOUT_SECS = 1800


def _sha_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _resolve_prefix(explicit: str | None, compiler_env: str) -> Path | None:
    if explicit:
        return Path(explicit)
    raw = os.environ.get(compiler_env, "") or os.environ.get("GHC_JVM_TEST_COMPILER", "")
    if not raw:
        return None
    compiler = Path(raw)
    if compiler.name != COMPILER_NAME or compiler.parent.name != "bin":
        return None
    try:
        return compiler.parent.parent.resolve(strict=True)
    except OSError:
        return None


def _resolve_java(explicit: str | None, prefix: Path | None) -> Path | None:
    if explicit:
        candidate = Path(explicit)
        return candidate if candidate.is_file() else None
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        candidate = Path(java_home) / "bin/java"
        if candidate.is_file():
            return candidate
    if prefix is not None:
        try:
            record = (prefix / "libexec/ghc-jvm/jdk-home.txt").read_text(encoding="utf-8").strip()
        except OSError:
            record = ""
        if record:
            candidate = Path(record) / "bin/java"
            if candidate.is_file():
                return candidate
    return None


def _boot_doc_paths(prefix: Path) -> list[Path] | None:
    """Boot document paths from the installed index, or None when absent."""
    index = prefix / "share/ghc-jvm/bootlib.index.json"
    try:
        raw = index.read_bytes()
    except OSError:
        return None
    try:
        value = json.loads(raw.decode("utf-8"))
    except (ValueError, UnicodeDecodeError):
        print(f"closure-archive: installed boot index is malformed: {index}", file=sys.stderr)
        raise SystemExit(1)
    rows = value.get("docs")
    if not isinstance(rows, list) or not rows:
        print(f"closure-archive: installed boot index has no documents: {index}", file=sys.stderr)
        raise SystemExit(1)
    docs: list[Path] = []
    for row in rows:
        if not isinstance(row, dict):
            print(f"closure-archive: invalid boot document row in {index}", file=sys.stderr)
            raise SystemExit(1)
        rel, digest = row.get("path"), row.get("sha256")
        if not isinstance(rel, str) or not rel or "\0" in rel \
                or not isinstance(digest, str) or len(digest) != 64 \
                or any(c not in "0123456789abcdef" for c in digest):
            print(f"closure-archive: invalid boot document path/hash in {index}", file=sys.stderr)
            raise SystemExit(1)
        docs.append(index.parent / rel)
    return docs


def _fingerprint(compiler_jar: Path, rts_jar: Path, bcprov_jar: Path,
                 index: Path, boot_docs: list[Path], closure_docs: list[Path]) -> str:
    digest = hashlib.sha256()
    for path in [compiler_jar, rts_jar, bcprov_jar, index, *sorted(boot_docs), *sorted(closure_docs)]:
        digest.update(_sha_file(path).encode("ascii"))
        digest.update(b"\0")
        digest.update(str(path.name).encode("utf-8"))
        digest.update(b"\0")
    return digest.hexdigest()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-dir", default=None,
                        help="build root holding testsuite-closure/ (default: <repo>/.build)")
    parser.add_argument("--prefix", default=None,
                        help="installed prefix (default: from GHC_JVM_TEST_COMPILER)")
    parser.add_argument("--java", default=None, help="java executable (default: $JAVA_HOME/bin/java)")
    parser.add_argument("--compiler-env", default="TEST_HC",
                        help="env var naming the compiler under test (default: TEST_HC)")
    args = parser.parse_args()

    build_dir = Path(args.build_dir) if args.build_dir else (ROOT / ".build")
    closure_dir = ensure_testsuite_closure(build_dir)
    closure_docs = sorted(closure_dir.glob("*.jstg.json"))
    jar_path = closure_dir / CLOSURE_JAR_NAME
    digest_path = closure_dir / CLOSURE_DIGEST_NAME
    if not closure_docs:
        print("closure-archive: no closure documents; nothing to package", file=sys.stderr)
        return 0

    prefix = _resolve_prefix(args.prefix, args.compiler_env)
    if prefix is None:
        print("closure-archive: no installed prefix; leaving the closure unpackaged", file=sys.stderr)
        return 0
    compiler_jar = prefix / "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
    rts_jar = prefix / "libexec/ghc-jvm/jvm/ghc-jvm-rts.jar"
    bcprov_jar = prefix / "libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar"
    missing = [str(p) for p in (compiler_jar, rts_jar, bcprov_jar) if not p.is_file()]
    if missing:
        print(f"closure-archive: toolchain jars absent ({', '.join(missing)}); "
              "leaving the closure unpackaged", file=sys.stderr)
        return 0
    java = _resolve_java(args.java, prefix)
    if java is None:
        print("closure-archive: no java executable; leaving the closure unpackaged", file=sys.stderr)
        return 0
    boot_docs = _boot_doc_paths(prefix)
    if boot_docs is None:
        print("closure-archive: no installed boot index; leaving the closure unpackaged", file=sys.stderr)
        return 0
    boot_names = {p.name for p in boot_docs}
    closure_docs = [p for p in closure_docs if p.name not in boot_names]
    if not closure_docs:
        print("closure-archive: no extra closure documents; nothing to package", file=sys.stderr)
        return 0
    absent = [str(p) for p in (*boot_docs, *closure_docs) if not p.is_file()]
    if absent:
        print(f"closure-archive: documents absent ({', '.join(absent[:4])}"
              f"{'...' if len(absent) > 4 else ''}); refusing", file=sys.stderr)
        return 1

    index = prefix / "share/ghc-jvm/bootlib.index.json"
    fingerprint = _fingerprint(compiler_jar, rts_jar, bcprov_jar, index, boot_docs, closure_docs)
    try:
        stamped = digest_path.read_text(encoding="utf-8").strip()
    except OSError:
        stamped = ""
    if stamped == fingerprint and jar_path.is_file():
        print(f"closure-archive: ready: {len(closure_docs)} modules in {jar_path} (digest match)")
        return 0

    tmp_jar = jar_path.with_name(CLOSURE_JAR_NAME + ".tmp")
    try:
        tmp_jar.unlink()
    except OSError:
        pass
    argv = [str(java), "-Xmx4g", "-XX:ActiveProcessorCount=4",
            "-cp", os.pathsep.join(str(p) for p in (compiler_jar, rts_jar, bcprov_jar)),
            "ghcjvm.compiler.Main",
            *[arg for doc in sorted(boot_docs) for arg in ("--ref-doc", str(doc))],
            "--jar", str(tmp_jar),
            *[str(doc) for doc in closure_docs]]
    try:
        proc = subprocess.run(argv, capture_output=True, text=True, timeout=BUILD_TIMEOUT_SECS)
    except (OSError, subprocess.TimeoutExpired) as exc:
        print(f"closure-archive: compiler spawn failed: {exc}", file=sys.stderr)
        return 1
    if proc.returncode != 0 or not tmp_jar.is_file():
        tail = ((proc.stderr or "") + "\n" + (proc.stdout or "")).strip().splitlines()
        detail = "; ".join(line.strip() for line in tail[-4:] if line.strip())[:400]
        print(f"closure-archive: compiler failed (rc={proc.returncode}): {detail}", file=sys.stderr)
        try:
            tmp_jar.unlink()
        except OSError:
            pass
        return 1
    os.replace(tmp_jar, jar_path)
    digest_path.write_text(fingerprint + "\n", encoding="utf-8")
    print(f"closure-archive: ready: {len(closure_docs)} modules in {jar_path} (rebuilt)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
