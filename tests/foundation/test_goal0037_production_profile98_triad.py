#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 profile98 triad: generated seatbelt defaults.
Behavioural via the real bootstrap with stub make/pixel (remstage95
pattern); writes stay in temp dirs. Regression: generated profiles
were "(allow default)" chmodded in place, and the legacy worker
classpath was autodiscovered though unified exe needs none.
(+): deny-default/network-denied/write-constrained profiles, caller
profiles preserved, reruns idempotent, exact fresh capture docs/Panic
handoff (stale env overridden). (-): symlink and wrong-mode generated
profiles, missing capture docs and failing capture make fail closed."""
from __future__ import annotations
import os, shutil, stat, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
BOOTSTRAP = ROOT / "scripts" / "pixel_remote_bootstrap.sh"
MAKE_STUB = r"""#!/bin/sh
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
    printf 'Apache-2.0\n' > "$L/licenses/LICENSE"
    if [ "${SB_TEST_SYMLINK:-}" = "1" ]; then mkdir -p "$PF/seatbelt"; ln -s "$SB_SENTINEL" "$PF/seatbelt/compiler.sb"; fi
    if [ "${SB_TEST_BADMODE:-}" = "1" ]; then mkdir -p "$PF/seatbelt"; printf 'planted\n' > "$PF/seatbelt/compiler.sb"; chmod 644 "$PF/seatbelt/compiler.sb"; fi ;;
esac; done
exit 0
"""
PIXEL_STUB = ("#!/bin/sh\nprintf 'PIXEL_C=%s\\nPIXEL_R=%s\\nPIXEL_W=%s\\nPIXEL_D=%s\\nPIXEL_P=%s\\n' "
              "\"${GHC_JVM_TEST_COMPILER_PROFILE-unset}\" \"${GHC_JVM_TEST_RUNTIME_PROFILE-unset}\" \"${GHC_JVM_WORKER_CLASSPATH-unset}\" \"${GHC_JVM_BOOT_DOCS_DIR-unset}\" \"${GHC_JVM_PANIC_DOC-unset}\"\n")
def write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8"); path.chmod(path.stat().st_mode | stat.S_IXUSR)
class Profile98Test(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="profile98-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.repo = self.tmp / "repo"; (self.repo / "native-hs").mkdir(parents=True)
        (self.repo / "native-hs" / "Stub.hs").write_text("module Stub where\n", encoding="utf-8")
        for name in ("Driver", "Json", "Export", "GhcCompatAdapter"):
            src = self.repo / "frontend" / ("app" if name == "Driver" else "src") / "GhcJvm/Frontend"; src.mkdir(parents=True, exist_ok=True)
            (src / f"{name}.hs").write_text(f"module {name} where\n")
        genv = {**os.environ, "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_SYSTEM": os.devnull}
        for cmd in (["git", "init", "-q", "-b", "master", str(self.repo)], ["git", "-C", str(self.repo), "add", "-A"], ["git", "-C", str(self.repo), "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "init"]):
            subprocess.run(cmd, check=True, capture_output=True, env=genv, timeout=60)
        self.lib = self.tmp / "lib-a"; (self.lib / "package.conf.d").mkdir(parents=True); (self.lib / "settings").write_text("x\n", encoding="utf-8")
        (self.lib / "package.conf.d" / "base.conf").write_text("id: base\n", encoding="utf-8"); self.exe = self.tmp / "ghc"
        write_exe(self.exe, "#!/bin/sh\ncase \"${1:-}\" in\n" f"  --print-libdir) echo '{self.lib}' ;;\n  --version) echo 'GHC version 9.14.1' ;;\nesac\n")
        self.prefix, self.inst = self.tmp / "build", self.tmp / "install"
        self.jdk = self.tmp / "jdk"; (self.jdk / "bin").mkdir(parents=True); (self.jdk / "bin" / "java").write_text("", encoding="utf-8")
        self.scratch = self.tmp / "scratchtmp"; self.scratch.mkdir()
        stubbin = self.tmp / "stubbin"; stubbin.mkdir()
        write_exe(stubbin / "make", MAKE_STUB); write_exe(stubbin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        bindir = self.tmp / "fakebin"; bindir.mkdir()
        write_exe(bindir / "ghc-pkg", "#!/bin/sh\necho 'GHC version 9.14.1'\n")
        src = self.tmp / "ghc-src"; src.mkdir(); (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        write_exe(self.tmp / "stub-pixel.sh", PIXEL_STUB)
        self.stubbin, self.bindir, self.src = stubbin, bindir, src
    def env(self, **over: str) -> dict:
        env = dict(os.environ)
        for k in ("EXE_GHC", "GHC_JVM_EXE_GHC", "GHC_JVM_EXE", "GHC_LIBDIR", "GHC_JVM_GHC_LIBDIR", "GHC_JVM_BOOT_DOCS_DIR", "GHC_JVM_PANIC_DOC", "PRODUCTION_BOOT_CAPTURE", "MOCK_CAPTURE_MODE",
                  "GHC_JVM_TEST_COMPILER_PROFILE", "GHC_JVM_TEST_RUNTIME_PROFILE", "GHC_JVM_WORKER_CLASSPATH", "SB_TEST_SYMLINK", "SB_TEST_BADMODE", "REPO_SYNC_BUNDLE"): env.pop(k, None)
        env.update({"PATH": os.pathsep.join([str(self.stubbin), str(self.bindir), env["PATH"]]), "GHC_SRC": str(self.src), "IN_NIX_SHELL": "1", "PIXEL_SH": str(self.tmp / "stub-pixel.sh"),
                    "MAKE_BIN": str(self.stubbin / "make"), "TIMEOUT_BIN": str(self.stubbin / "timeout"), "JAVA_HOME": str(self.jdk), "TMPDIR": str(self.scratch),
                    "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_SYSTEM": os.devnull, "EXE_GHC": str(self.exe), "GHC_LIBDIR": str(self.lib)})
        env.update(over); return env
    def run_bootstrap(self, env: dict) -> subprocess.CompletedProcess:
        return subprocess.run(["bash", str(BOOTSTRAP), "--variant", "temurin-jar", "--way", "normal",
                               "--prefix", str(self.prefix), "--install-prefix", str(self.inst), "--out-dir", "pixel-out/t"],
                              cwd=str(self.repo), env=env, capture_output=True, text=True, timeout=120)
    @staticmethod
    def handoff(proc: subprocess.CompletedProcess) -> dict:
        return {l[6:].split("=", 1)[0]: l[6:].split("=", 1)[1]
                for l in proc.stdout.splitlines() if l.startswith("PIXEL_")}
    def test_regression_generated_default_is_denying_write_constrained(self) -> None:
        stale = {"GHC_JVM_BOOT_DOCS_DIR": "/stale/docs", "GHC_JVM_PANIC_DOC": "/stale/GHC.Internal.Prim.Panic.jstg.json"}
        proc = self.run_bootstrap(self.env(**stale)); self.assertEqual(proc.returncode, 0, proc.stderr)
        hand = self.handoff(proc); self.assertEqual(hand["W"], "unset")  # no legacy classpath autodiscovery
        docs = Path(hand["D"]); self.assertEqual(docs.name, "docs"); self.assertEqual(docs.parent.name, "inputs")
        self.assertEqual(hand["P"], str(docs.parent / "GHC.Internal.Prim.Panic.jstg.json")); self.assertNotIn("/stale/", hand["D"] + hand["P"])
        self.assertTrue(docs.parent.parent.parent == self.prefix and docs.parent.parent.name.startswith(".prod-boot-capture."))
        out_real = str((self.repo / "pixel-out" / "t").resolve())
        want_writes = {f'(allow file-write* (subpath "{out_real}"))',
                       '(allow file-write* (literal "/dev/null"))'}
        for key, fname in (("C", "compiler.sb"), ("R", "runtime.sb")):
            p = Path(hand[key]); self.assertEqual(p.name, fname)
            self.assertEqual(str(p), str(p.resolve())); self.assertEqual(stat.S_IMODE(p.stat().st_mode), 0o600)
            lines = p.read_text(encoding="utf-8").splitlines()
            self.assertEqual(lines[0], "(version 1)"); self.assertIn("(deny default)", lines)
            self.assertNotIn("(allow default)", lines); self.assertIn("(deny network*)", lines)
            self.assertEqual({l for l in lines if l.startswith("(allow file-write")}, want_writes)
            for needle in (f'(subpath "{self.inst.resolve()}")', f'(subpath "{self.lib.resolve()}")',
                           f'(subpath "{self.jdk.resolve()}")', f'(literal "{self.jdk.resolve()}/bin/java")'):
                self.assertIn(f"(allow {'process-exec' if needle.startswith('(literal') else 'file-read*'} {needle})", lines)
    def test_positive_caller_profiles_preserved_untouched(self) -> None:
        custom = []
        for name in ("custom-c.sb", "custom-r.sb"):
            p = self.tmp / name; p.write_text("(version 1)\n(allow default)\n; custom\n", encoding="utf-8")
            p.chmod(0o600); custom.append(p)
        proc = self.run_bootstrap(self.env(GHC_JVM_TEST_COMPILER_PROFILE=str(custom[0]),
                                           GHC_JVM_TEST_RUNTIME_PROFILE=str(custom[1])))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        hand = self.handoff(proc); self.assertEqual((hand["C"], hand["R"]), (str(custom[0]), str(custom[1])))
        for p in custom:
            self.assertEqual(p.read_text(encoding="utf-8"), "(version 1)\n(allow default)\n; custom\n")
    def test_positive_repeat_runs_with_fresh_installs(self) -> None:
        for attempt in range(2):
            self.inst = self.tmp / f"fresh-{attempt}"
            proc = self.run_bootstrap(self.env()); self.assertEqual(proc.returncode, 0, proc.stderr)
        p = Path(self.handoff(proc)["C"])
        self.assertEqual(stat.S_IMODE(p.stat().st_mode), 0o600)
        self.assertIn("(deny network*)", p.read_text(encoding="utf-8").splitlines())
    def test_negative_capture_missing_docs_refused_no_handoff(self) -> None:
        proc = self.run_bootstrap(self.env(MOCK_CAPTURE_MODE="missing")); self.assertNotEqual(proc.returncode, 0); self.assertIn("production boot capture docs", proc.stderr); self.assertNotIn("PIXEL_D=", proc.stdout)

    def test_negative_capture_make_failure_refused_no_handoff(self) -> None:
        proc = self.run_bootstrap(self.env(MOCK_CAPTURE_MODE="fail")); self.assertNotEqual(proc.returncode, 0); self.assertNotIn("PIXEL_D=", proc.stdout)

    def test_negative_symlink_profile_refused_untouched(self) -> None:
        sentinel = self.tmp / "sentinel.txt"; sentinel.write_text("sentinel\n", encoding="utf-8"); sentinel.chmod(0o600)
        proc = self.run_bootstrap(self.env(SB_TEST_SYMLINK="1", SB_SENTINEL=str(sentinel)))
        self.assertNotEqual(proc.returncode, 0); self.assertIn("symlink", proc.stderr)
        self.assertNotIn("PIXEL_C=", proc.stdout)
        self.assertEqual(sentinel.read_text(encoding="utf-8"), "sentinel\n")
        self.assertEqual(stat.S_IMODE(sentinel.stat().st_mode), 0o600)
    def test_negative_badmode_profile_refused_never_chmodded(self) -> None:
        proc = self.run_bootstrap(self.env(SB_TEST_BADMODE="1"))
        self.assertNotEqual(proc.returncode, 0); self.assertIn("never chmods", proc.stderr)
        self.assertNotIn("PIXEL_C=", proc.stdout)
        planted = self.inst / "seatbelt" / "compiler.sb"
        self.assertEqual(stat.S_IMODE(planted.stat().st_mode), 0o644)
        self.assertEqual(planted.read_text(encoding="utf-8"), "planted\n")
if __name__ == "__main__":
    unittest.main()
