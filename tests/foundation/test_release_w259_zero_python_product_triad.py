# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the zero-Python product gate (INV-COMP-006).

``scripts/verify_zero_python_product.py`` mechanically enforces zero
runtime Python across shipped product artifacts (``unified-ghc``,
``jvm-unknown-java25-ghc``, ``ghc-on-jvm.jar``, release tarballs): it
scans installed ``bin/`` launchers/binaries, jars, and config files for
``#!/.*python`` shebangs, ``python``/``python3`` invocations, and
``PYTHONPATH`` lookups (including hardcoded ``/usr/bin/python3`` and
``/nix/store/*python*`` paths), then runs representative installed
version/help commands under a ``PATH`` whose first entry holds failing
``python``/``python3`` shims (``exit 97`` + ``ZERO_PYTHON_SENTINEL`` on
stderr) and proves the shims remain completely uncalled.

Regression: a synthetic clean install tree passes ``--check`` with a
deterministic receipt recording zero shim hits, and the same tree
passes as a ``--bundle`` tarball and as a ``--binary`` launcher.

Positive (+): a comment-only ``python`` mention passes the static scan;
a clean jar with ordinary member names passes; the fixture launcher
forwards a ``-c`` compile flag under poisoned shims with zero hits
(the version/help legs the verifier runs share the same exec site).

Negative (-): a python shebang launcher, a bare ``exec python3``
wrapper line, a ``PYTHONPATH`` lookup, a hardcoded
``/usr/bin/python3`` config entry, a ``/nix/store/*python*`` wrapper
line, a shipped ``.py`` file, and a jar embedding a python reference
are each refused deterministically (nonzero exit, loud stderr, no
receipt written); a launcher that invokes the interpreter through
shell-variable indirection (invisible to the static scan) is still
caught by the live shim leg.
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tarfile
import tempfile
import unittest
import zipfile
from pathlib import Path

# No bytecode writes: keeps the timed path to pure test work.
sys.dont_write_bytecode = True

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "verify_zero_python_product.py"

CLEAN_LAUNCHER = """\
#!/bin/sh
# ghc-jvm test launcher (no Python on this path).
set -eu
HERE="$(dirname -- "$0")"
echo "GHC_JVM_HOME=$HERE/.."
for arg in "$@"; do echo "ARG:$arg"; done
exit 0
"""

CLEAN_CONF = """\
runtime=relocatable
backend=jvm
"""

CLEAN_SETTINGS = """\
# product settings
target=linux-x86_64
version=0.1.0
"""

FORBIDDEN_MARKERS = (
    "/usr/bin/python",
    "/usr/local/bin/python",
    "/opt/python",
    "/opt/homebrew",
    "/library/frameworks/python",
    "/library/python",
)

SHIM_TOKEN = "ZERO_PYTHON_SENTINEL"


def _run_verifier(*args: str, cwd: Path) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        capture_output=True, text=True, timeout=120, cwd=str(cwd),
    )


def _write(path: Path, text: str, executable: bool = False) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    if executable:
        path.chmod(0o755)


def _write_clean_jar(path: Path) -> None:
    import shutil
    path.parent.mkdir(parents=True, exist_ok=True)
    main_cls: bytes | None = None
    if shutil.which("javac") or os.environ.get("JAVA_HOME"):
        from tests.foundation._jvm_test_cache import cached_javac
        src_dir = path.parent / "_jar_src"
        src_dir.mkdir(parents=True, exist_ok=True)
        main_java = src_dir / "Main.java"
        main_java.write_text(
            'public class Main { public static void main(String[] a) { System.out.println("ok"); } }\n',
            encoding="utf-8",
        )
        cls_dir = cached_javac([main_java], extra_flags=())
        main_cls = (cls_dir / "Main.class").read_bytes()
    with zipfile.ZipFile(path, "w",
                         compression=zipfile.ZIP_DEFLATED) as jar:
        jar.writestr("META-INF/MANIFEST.MF",
                     "Manifest-Version: 1.0\nMain-Class: Main\n")
        if main_cls is not None:
            jar.writestr("Main.class", main_cls)
        else:
            jar.writestr("Main.class",
                         b"\xca\xfe\xba\xbe\x00\x00\x00\x3dFakeMain")


def _clean_prefix(work: Path) -> Path:
    top = work / "product"
    _write(top / "bin" / "jvm-unknown-java25-ghc", CLEAN_LAUNCHER,
           executable=True)
    _write(top / "bin" / "unified-ghc", CLEAN_LAUNCHER, executable=True)
    _write_clean_jar(top / "lib" / "ghc-on-jvm.jar")
    _write(top / "libexec" / "ghc-jvm" / "runtime.conf", CLEAN_CONF)
    _write(top / "share" / "ghc-jvm" / "settings", CLEAN_SETTINGS)
    return top


def _pack_bundle(work: Path, top: Path, name: str = "bundle.tar.gz") -> Path:
    archive = work / name
    with tarfile.open(archive, "w:gz") as tar:
        tar.add(top, arcname=top.name)
    return archive


def _read_receipt(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


class ZeroPythonProductRegression(unittest.TestCase):
    def test_clean_prefix_check_passes_with_zero_shim_hits(self) -> None:
        """Regression: clean tree passes --check with a clean receipt."""
        with tempfile.TemporaryDirectory(prefix="w259-reg-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            receipt = work / "receipt.json"
            proc = _run_verifier("--install-prefix", str(top),
                                 "--check", "--receipt", str(receipt),
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "clean tree refused: " + proc.stderr[-2000:])
            self.assertIn("zero-python: ok", proc.stdout)
            self.assertTrue(receipt.is_file(), "receipt missing")
            doc = _read_receipt(receipt)
            self.assertEqual(doc["format"],
                             "zero-python-product-receipt-v1")
            self.assertEqual(doc["mode"], "check")
            self.assertTrue(doc["ok"])
            self.assertEqual(doc["scan"]["violations"], [])
            self.assertGreater(doc["scan"]["files_scanned"], 0)
            self.assertTrue(doc["exec"]["ran"])
            self.assertEqual(doc["exec"]["shim_hits_total"], 0)
            for leg in doc["exec"]["commands"]:
                self.assertFalse(leg["sentinel"])
            self.assertEqual(
                tuple(sorted(doc.keys())),
                tuple(sorted(["format", "mode", "target", "files",
                              "scan", "exec", "ok"])),
            )

    def test_clean_bundle_and_binary_targets_pass(self) -> None:
        """Regression: --bundle and --binary accept the same clean tree."""
        with tempfile.TemporaryDirectory(prefix="w259-reg-t-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            archive = _pack_bundle(work, top)
            proc = _run_verifier("--bundle", str(archive), "--check",
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "clean bundle refused: " + proc.stderr[-2000:])
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            proc = _run_verifier("--binary", str(launcher), "--check",
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "clean binary refused: " + proc.stderr[-2000:])
            jar = top / "lib" / "ghc-on-jvm.jar"
            proc = _run_verifier("--binary", str(jar), "--check",
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "clean jar refused: " + proc.stderr[-2000:])

    def test_dry_run_skips_exec_legs(self) -> None:
        """Regression: --dry-run passes statically without exec legs."""
        with tempfile.TemporaryDirectory(prefix="w259-reg-dry-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            receipt = work / "dry-receipt.json"
            proc = _run_verifier("--install-prefix", str(top),
                                 "--dry-run", "--receipt", str(receipt),
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "clean tree refused: " + proc.stderr[-2000:])
            doc = _read_receipt(receipt)
            self.assertEqual(doc["mode"], "dry-run")
            self.assertFalse(doc["exec"]["ran"])
            self.assertEqual(doc["exec"]["reason"], "dry-run")


class ZeroPythonProductPositive(unittest.TestCase):
    def test_comment_only_python_mention_passes(self) -> None:
        """Positive (+): policy comments naming Python are not a runtime."""
        with tempfile.TemporaryDirectory(prefix="w259-pos-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            _write(launcher,
                   "#!/bin/sh\n"
                   "# Note: this launcher uses no Python interpreter.\n"
                   "# Without Python on PATH it still runs (zero Python).\n"
                   + "\n".join(CLEAN_LAUNCHER.splitlines()[1:]) + "\n",
                   executable=True)
            proc = _run_verifier("--install-prefix", str(top), "--check",
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "comment-only mention refused: "
                             + proc.stderr[-2000:])

    def test_clean_jar_member_names_pass(self) -> None:
        """Positive (+): ordinary jar members carry no interpreter."""
        with tempfile.TemporaryDirectory(prefix="w259-pos-jar-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            jar = top / "lib" / "ghc-on-jvm.jar"
            with zipfile.ZipFile(jar) as handle:
                names = handle.namelist()
            self.assertTrue(names, "fixture jar is empty")
            self.assertTrue(all("python" not in n.lower() for n in names))
            proc = _run_verifier("--binary", str(jar), "--dry-run",
                                 cwd=work)
            self.assertEqual(proc.returncode, 0,
                             "clean jar refused: " + proc.stderr[-2000:])

    def test_fixture_launcher_forwards_compile_flag_without_python(
            self) -> None:
        """Positive (+): -c reaches the runtime with zero shim hits."""
        with tempfile.TemporaryDirectory(prefix="w259-pos-cc-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            shimdir = work / "probe-shims"
            hits = work / "probe-hits.log"
            shimdir.mkdir()
            for name in ("python", "python3"):
                shim = shimdir / name
                shim.write_text(
                    "#!/bin/sh\n"
                    'echo "$0 $@" >> "%s"\n'
                    'echo "ZERO_PYTHON_SENTINEL: $0" >&2\n'
                    "exit 97\n" % hits,
                    encoding="utf-8",
                )
                shim.chmod(0o755)
            hits.write_text("", encoding="utf-8")
            env = dict(os.environ)
            env["PATH"] = str(shimdir) + os.pathsep + env.get("PATH", "")
            src = work / "Hello.hs"
            src.write_text("main = putStrLn \"hi\"\n", encoding="utf-8")
            proc = subprocess.run(
                [str(launcher), "-c", str(src)], capture_output=True,
                text=True, timeout=60, env=env, cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "compile forward failed: " + proc.stderr[-500:])
            self.assertIn("ARG:-c", proc.stdout)
            self.assertEqual(
                0, len([l for l in hits.read_text(encoding="utf-8")
                        .splitlines() if l.strip()]),
                "poisoned shims were invoked by the compile path",
            )


class ZeroPythonProductNegative(unittest.TestCase):
    def _assert_refused(self, proc: subprocess.CompletedProcess,
                        hint: str, work: Path) -> None:
        self.assertNotEqual(proc.returncode, 0,
                            "verifier accepted " + hint)
        lowered = proc.stderr.lower()
        self.assertTrue("python" in lowered or "zero-python" in lowered,
                        "refusal is not loud for " + hint + ": "
                        + proc.stderr[-500:])
        leftovers = [p for p in work.iterdir()
                     if p.suffix == ".json" and "receipt" in p.name]
        self.assertEqual(leftovers, [],
                         "refusal left receipt bytes for " + hint)

    def test_python_shebang_launcher_refused(self) -> None:
        """Negative (-): a python-shebang launcher fails closed."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-shebang-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            _write(top / "bin" / "jvm-unknown-java25-ghc",
                   "#!/usr/bin/env python3\nimport sys\nprint('fake')\n",
                   executable=True)
            proc = _run_verifier("--install-prefix", str(top), "--check",
                                 "--receipt", str(work / "receipt.json"),
                                 cwd=work)
            self._assert_refused(proc, "a Python shebang launcher", work)

    def test_bare_python3_exec_in_wrapper_refused(self) -> None:
        """Negative (-): a bare ``exec python3`` wrapper line is refused."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-exec-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            _write(top / "bin" / "jvm-unknown-java25-ghc",
                   CLEAN_LAUNCHER.replace('for arg in "$@"',
                                          'exec python3 --version\n'
                                          'for arg in "$@"'),
                   executable=True)
            proc = _run_verifier("--install-prefix", str(top), "--dry-run",
                                 cwd=work)
            self._assert_refused(proc, "exec python3 in a wrapper", work)

    def test_pythonpath_lookup_refused(self) -> None:
        """Negative (-): a PYTHONPATH lookup in a wrapper is refused."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-pp-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            _write(top / "bin" / "unified-ghc",
                   CLEAN_LAUNCHER.replace("set -eu",
                                          "set -eu\n"
                                          'PYTHONPATH=/opt/extra/lib'
                                          ' exec "$0" "$@"'),
                   executable=True)
            proc = _run_verifier("--install-prefix", str(top), "--dry-run",
                                 cwd=work)
            self._assert_refused(proc, "a PYTHONPATH lookup", work)

    def test_hardcoded_usr_bin_python3_in_config_refused(self) -> None:
        """Negative (-): /usr/bin/python3 in runtime.conf fails loudly."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-usr-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            conf = top / "libexec" / "ghc-jvm" / "runtime.conf"
            _write(conf, CLEAN_CONF + "interpreter=/usr/bin/python3\n")
            proc = _run_verifier("--install-prefix", str(top), "--dry-run",
                                 cwd=work)
            self.assertNotEqual(proc.returncode, 0,
                                "verifier accepted /usr/bin/python3")
            self.assertIn("/usr/bin/python", proc.stderr)
            self._assert_refused(proc, "a /usr/bin/python3 config entry",
                                 work)

    def test_nix_store_python_path_refused(self) -> None:
        """Negative (-): a /nix/store python path in a wrapper is refused."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-nix-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            _write(top / "bin" / "unified-ghc",
                   CLEAN_LAUNCHER.replace(
                       'for arg in "$@"',
                       'TOOL=/nix/store/abc123-python3-3.9/bin/python3\n'
                       'for arg in "$@"'),
                   executable=True)
            proc = _run_verifier("--install-prefix", str(top), "--dry-run",
                                 cwd=work)
            self._assert_refused(proc, "a /nix/store python path", work)

    def test_shipped_dot_py_file_refused(self) -> None:
        """Negative (-): a shipped .py helper fails closed."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-py-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            _write(top / "bin" / "helper.py",
                   "# helper\nprint('hi')\n", executable=True)
            proc = _run_verifier("--install-prefix", str(top), "--dry-run",
                                 cwd=work)
            self._assert_refused(proc, "a shipped .py file", work)

    def test_jar_embedding_python_refused(self) -> None:
        """Negative (-): a jar naming/embedding Python fails closed."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-jar-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            jar = top / "lib" / "ghc-on-jvm.jar"
            with zipfile.ZipFile(jar, "w",
                                 compression=zipfile.ZIP_DEFLATED) as handle:
                handle.writestr("com/example/python_helper.class",
                                b"\xca\xfe\xba\xbeclean")
            proc = _run_verifier("--binary", str(jar), "--dry-run",
                                 cwd=work)
            self._assert_refused(proc, "a jar embedding Python", work)

    def test_indirect_live_python_call_caught_by_shims(self) -> None:
        """Negative (-): shim leg catches calls invisible to the scan."""
        with tempfile.TemporaryDirectory(prefix="w259-neg-live-") as tmp:
            work = Path(tmp)
            top = _clean_prefix(work)
            _write(top / "bin" / "jvm-unknown-java25-ghc",
                   "#!/bin/sh\n"
                   "set -eu\n"
                   'if [ "$1" = "--version" ]; then\n'
                   "  py=pyth\n"
                   '  "${py}on3" --version || true\n'
                   '  echo "fake-ghc 0.1.0"\n'
                   "  exit 0\n"
                   "fi\n"
                   'echo "GHC_JVM_HOME=here"\n'
                   "exit 0\n",
                   executable=True)
            dry = _run_verifier("--install-prefix", str(top), "--dry-run",
                                cwd=work)
            self.assertEqual(dry.returncode, 0,
                             "fixture trips the static scan: "
                             + dry.stderr[-500:])
            proc = _run_verifier("--install-prefix", str(top), "--check",
                                 "--receipt", str(work / "receipt.json"),
                                 cwd=work)
            self.assertNotEqual(proc.returncode, 0,
                                "live python call escaped the shim leg")
            self.assertIn(SHIM_TOKEN, proc.stderr)
            self.assertFalse((work / "receipt.json").exists(),
                             "refusal left receipt bytes")


if __name__ == "__main__":
    unittest.main()
