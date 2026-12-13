#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 remstage95 triad: bootstrap production staging (jar lanes).
Behavioural only via the real bootstrap script with stub make/timeout/
pixel executables emulating prepare-boot-archive-data + install-demo.
Regression: retired stage_receipt ran legacy targets. (+): fresh
stage1 exe + matched libdir, production boot jar, unified install,
exact fresh PRODUCTION_BOOT_CAPTURE docs/Panic handoff (stale env overridden).
(-): missing/stale exe, mismatched libdirs, missing capture docs and failing capture make refuse before install-demo.
"""
from __future__ import annotations
import os, shutil, stat, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BOOTSTRAP = ROOT / "scripts" / "pixel_remote_bootstrap.sh"
LEGACY = {"rts-build-fast", "validator-build-fast", "compiler-build-fast",
          "prepare-demo-stage", "prepare-boot-archive", "install-native-envelope",
          "install-native-cli", "native-jar-build", "supervisor-build",
          "install-native-command-mint-receipt"}
MAKE_STUB = r"""#!/bin/sh
echo "$@" >> "$MAKE_LOG"
BR=""; PF=""; EXE=""; BJ=""; LIB=""; CAP=""
for a in "$@"; do case "$a" in
  BUILD_ROOT=*) BR="${a#BUILD_ROOT=}";; PREFIX=*) PF="${a#PREFIX=}" ;;
  EXE_GHC=*) EXE="${a#EXE_GHC=}";; GHC_JVM_PRODUCTION_BOOT_JAR=*) BJ="${a#GHC_JVM_PRODUCTION_BOOT_JAR=}" ;;
  GHC_LIBDIR=*) LIB="${a#GHC_LIBDIR=}" ;; PRODUCTION_BOOT_CAPTURE=*) CAP="${a#PRODUCTION_BOOT_CAPTURE=}" ;;
esac; done
for a in "$@"; do case "$a" in
  prepare-boot-archive-data) mkdir -p "$BR/boot-archive"
    printf 'jar\n' > "$BR/boot-archive/boot-archive.jar"
    printf 'producer=production-boot-jar\n' > "$BR/boot-archive/producer-evidence.txt"
    printf 'r\n' > "$BR/boot-archive/production-boot-producer-receipt.sha256"
    if [ "${MOCK_CAPTURE_MODE:-}" = "fail" ]; then printf 'boom\n' >&2; exit 3; fi
    if [ "${MOCK_CAPTURE_MODE:-}" != "missing" ] && [ -n "$CAP" ]; then mkdir -p "$CAP/docs"; printf 'j\n' > "$CAP/docs/GHC.Base.jstg.json"; printf 'p\n' > "$CAP/GHC.Internal.Prim.Panic.jstg.json"; fi ;;
  install-demo) L="$PF/libexec/ghc-jvm"
    mkdir -p "$PF/bin" "$L/deps" "$L/rts-classes/ghcjvm/rts" "$L/nativedir" "$L/licenses"
    cp "$EXE" "$PF/bin/ghc"; chmod 755 "$PF/bin/ghc"; ln -s ghc "$PF/bin/jvm-unknown-java25-ghc"
    ln -s "$LIB" "$L/lib"; cp "$BJ" "$L/boot.jar"; printf 'c\n' > "$L/rts-classes/ghcjvm/rts/JarMain.class"
    printf 'b\n' > "$L/deps/bcprov-jdk18on-1.83.jar"; printf '{"sha256":"x"}\n' > "$L/nativedir/native.json"
    printf 'Apache-2.0\n' > "$L/licenses/LICENSE" ;;
esac; done
exit 0
"""


def write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8"); path.chmod(path.stat().st_mode | stat.S_IXUSR)


def valid_libdir(path: Path) -> Path:
    (path / "package.conf.d").mkdir(parents=True); (path / "settings").write_text("x\n", encoding="utf-8")
    (path / "package.conf.d" / "base.conf").write_text("id: base\n", encoding="utf-8"); return path


class RemStage95Test(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="remstage95-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.repo = self.tmp / "repo"; (self.repo / "native-hs").mkdir(parents=True)
        (self.repo / "native-hs" / "Stub.hs").write_text("module Stub where\n", encoding="utf-8")
        for name in ("Driver", "Json", "Export", "GhcCompatAdapter"):
            src = self.repo / "frontend" / ("app" if name == "Driver" else "src") / "GhcJvm/Frontend"; src.mkdir(parents=True, exist_ok=True)
            (src / f"{name}.hs").write_text(f"module {name} where\n")
        genv = {**os.environ, "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_SYSTEM": os.devnull}
        for cmd in (["git", "init", "-q", "-b", "master", str(self.repo)], ["git", "-C", str(self.repo), "add", "-A"], ["git", "-C", str(self.repo), "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "init"]):
            subprocess.run(cmd, check=True, capture_output=True, env=genv, timeout=60)
        self.lib = valid_libdir(self.tmp / "lib-a"); self.exe = self._stage1_exe("ghc")
        self.prefix, self.inst = self.tmp / "build", self.tmp / "install"
        self.make_log = self.tmp / "make.log"
        stubbin = self.tmp / "stubbin"; stubbin.mkdir()
        write_exe(stubbin / "make", MAKE_STUB); write_exe(stubbin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        bindir = self.tmp / "fakebin"; bindir.mkdir()
        write_exe(bindir / "ghc-pkg", "#!/bin/sh\necho 'GHC version 9.14.1'\n")
        src = self.tmp / "ghc-src"; src.mkdir(); (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        write_exe(self.tmp / "stub-pixel.sh", "#!/bin/sh\necho \"PIXEL_EXE=${GHC_JVM_EXE-unset}\"\n"
                  "echo \"PIXEL_BOOT=${GHC_JVM_PRODUCTION_BOOT_JAR-unset}\"\necho \"PIXEL_DOCS=${GHC_JVM_BOOT_DOCS_DIR-unset}\"\necho \"PIXEL_PANIC=${GHC_JVM_PANIC_DOC-unset}\"\nexit 0\n")
        self.stubbin, self.bindir, self.src = stubbin, bindir, src

    def _stage1_exe(self, name: str) -> Path:
        exe = self.tmp / name; write_exe(exe, "#!/bin/sh\ncase \"${1:-}\" in\n"
                  f"  --print-libdir) echo '{self.lib}' ;;\n  --version) echo 'GHC version 9.14.1' ;;\nesac\n"); return exe

    def env(self, **over: str) -> dict:
        env = dict(os.environ)
        for k in ("EXE_GHC", "GHC_JVM_EXE_GHC", "GHC_JVM_EXE", "GHC_LIBDIR", "GHC_JVM_GHC_LIBDIR", "GHC_JVM_BOOT_DOCS_DIR", "GHC_JVM_PANIC_DOC", "PRODUCTION_BOOT_CAPTURE", "MOCK_CAPTURE_MODE",
                  "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
                  "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR", "TEST_HC", "GHC_JVM_DEMO_CMD", "REPO_SYNC_BUNDLE"):
            env.pop(k, None)
        env.update({"PATH": os.pathsep.join([str(self.stubbin), str(self.bindir), env["PATH"]]), "GHC_SRC": str(self.src), "IN_NIX_SHELL": "1", "PIXEL_SH": str(self.tmp / "stub-pixel.sh"),
                    "MAKE_BIN": str(self.stubbin / "make"), "TIMEOUT_BIN": str(self.stubbin / "timeout"), "PIXEL_PYTHON": shutil.which("python3") or "/usr/bin/python3", "MAKE_LOG": str(self.make_log),
                    "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_SYSTEM": os.devnull, "EXE_GHC": str(self.exe), "GHC_LIBDIR": str(self.lib)})
        env.update(over); return env

    def run_bootstrap(self, env: dict, *extra: str) -> subprocess.CompletedProcess:
        return subprocess.run(["bash", str(BOOTSTRAP), "--variant", "temurin-jar", "--way", "normal", "--prefix", str(self.prefix),
                               "--install-prefix", str(self.inst), "--out-dir", "pixel-out/t", *extra],
                              cwd=str(self.repo), env=env, capture_output=True, text=True, timeout=120)

    def assert_refuses(self, needle: str, **over: str) -> None:
        proc = self.run_bootstrap(self.env(**over))
        self.assertNotEqual(proc.returncode, 0); self.assertIn(needle, proc.stderr)
        self.assertFalse(self.make_log.exists())

    def test_positive_production_staging_and_installed_handoff(self) -> None:
        stale = {"GHC_JVM_BOOT_DOCS_DIR": "/stale/docs", "GHC_JVM_PANIC_DOC": "/stale/GHC.Internal.Prim.Panic.jstg.json"}
        proc = self.run_bootstrap(self.env(**stale)); self.assertEqual(proc.returncode, 0, proc.stderr)
        log = self.make_log.read_text(encoding="utf-8")
        for needle in ("prepare-boot-archive-data", "install-demo", f"EXE_GHC={self.exe}", f"GHC_JVM_GHC_LIBDIR={self.lib}", f"GHC_JVM_PRODUCTION_BOOT_JAR={self.prefix}/boot-archive/boot-archive.jar"):
            self.assertIn(needle, log)
        self.assertTrue((self.inst / "bin" / "ghc").is_file()); self.assertIn(f"PIXEL_EXE={self.inst}/bin/ghc", proc.stdout); self.assertIn(f"PIXEL_BOOT={self.inst}/libexec/ghc-jvm/boot.jar", proc.stdout)
        cap = next(t.split("=", 1)[1] for t in log.split() if t.startswith("PRODUCTION_BOOT_CAPTURE="))
        self.assertTrue(cap.startswith(str(self.prefix) + "/.prod-boot-capture.") and cap.endswith("/inputs"))
        self.assertIn(f"PIXEL_DOCS={cap}/docs", proc.stdout); self.assertIn(f"PIXEL_PANIC={cap}/GHC.Internal.Prim.Panic.jstg.json", proc.stdout)
        self.assertNotIn("/stale/", proc.stdout); self.assertTrue((Path(cap) / "docs" / "GHC.Base.jstg.json").is_file())

    def test_regression_no_legacy_stage_targets(self) -> None:
        proc = self.run_bootstrap(self.env()); self.assertEqual(proc.returncode, 0, proc.stderr)
        tokens = {t.split("=", 1)[0] for t in self.make_log.read_text(encoding="utf-8").split()}; self.assertFalse(tokens & LEGACY, f"legacy targets ran: {tokens & LEGACY}")

    def test_negative_missing_default_exe_refuses_before_staging(self) -> None:
        self.assert_refuses("no fresh Goal 0037 stage1 exe", EXE_GHC="", GHC_LIBDIR="")

    def test_negative_explicit_missing_exe_refuses(self) -> None:
        self.assert_refuses("explicit stage1 exe", EXE_GHC=str(self.tmp / "nope"))

    def test_negative_mismatched_libdirs_refuse(self) -> None:
        self.assert_refuses("disagree", GHC_JVM_GHC_LIBDIR=str(valid_libdir(self.tmp / "lib-b")))

    def test_negative_capture_missing_docs_refuses_before_install(self) -> None:
        proc = self.run_bootstrap(self.env(MOCK_CAPTURE_MODE="missing")); self.assertNotEqual(proc.returncode, 0); self.assertIn("production boot capture docs", proc.stderr)
        self.assertNotIn("install-demo", self.make_log.read_text(encoding="utf-8")); self.assertNotIn("PIXEL_DOCS=", proc.stdout)

    def test_negative_capture_make_failure_refuses_before_install(self) -> None:
        proc = self.run_bootstrap(self.env(MOCK_CAPTURE_MODE="fail")); self.assertNotEqual(proc.returncode, 0)
        self.assertNotIn("install-demo", self.make_log.read_text(encoding="utf-8")); self.assertNotIn("PIXEL_DOCS=", proc.stdout)

    def test_existing_install_is_not_overwritten(self):
        old = self.inst / "bin/ghc"; old.parent.mkdir(parents=True, exist_ok=True); old.write_text("old")
        self.assert_refuses("fresh --install-prefix"); self.assertEqual(old.read_text(), "old")

    def test_negative_stale_exe_refuses(self) -> None:
        stale = self._stage1_exe("ghc-stale"); os.utime(stale, (1_000_000_000, 1_000_000_000))
        self.assert_refuses("stale stage1 exe", EXE_GHC=str(stale))


if __name__ == "__main__":
    unittest.main()
