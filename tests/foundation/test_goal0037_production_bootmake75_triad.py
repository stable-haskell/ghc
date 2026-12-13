#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 bootmake75: production-boot-jar make target triad.

Behavioural only via public `make -f mk/goal0037-boot.mk
production-boot-jar` with mock docs/jar scripts in a tempdir. (+)
Fresh docs in a tempdir passed with docs dir + sibling Panic explicit;
only the final jar exposed (PRODUCTION_BOOT_OUT or default under
BUILD_ROOT); ephemeral docs cleaned; user paths with spaces and
literal shell metacharacters passed via target-specific exports and
quoted shell variables, never executed and never deleted. Regression/
negative: stale output, missing/unbuilt exe, script failures and dry
runs fail closed or write nothing, the tempdir is always cleaned, and
no GHC_JVM*/GHC_PINNED_SRC default leaks into other targets.
"""
from __future__ import annotations

import os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MK = ROOT / "mk" / "goal0037-boot.mk"
DEF_LIBDIR = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"
DEF_SRC = "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
KEYS = ("GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_PINNED_SRC", "GHC_JVM_SANDBOX_PROFILE", "BUILD_ROOT")

DOCS_MOCK = """#!/bin/sh
set -eu
d=$(dirname "$0")
{ printf 'exe=%s\\n' "${GHC_JVM_EXE_GHC-}"; printf 'libdir=%s\\n' "${GHC_JVM_GHC_LIBDIR-}"; printf 'src=%s\\n' "${GHC_PINNED_SRC-}"; printf 'sandbox=%s\\n' "${GHC_JVM_SANDBOX_PROFILE-}"; printf 'args=%s\\n' "$*"; } > "$d/docs-env.txt"
out=
while [ $# -gt 0 ]; do case "$1" in --out) out=$2; shift 2 ;; --out=*) out=${1#--out=}; shift ;; *) exit 9 ;; esac; done
[ -n "$out" ] || exit 9
printf 'out=%s\\n' "$out" >> "$d/docs-env.txt"
[ ! -e "$d/docs-fail" ] || exit 3
mkdir -p "$out/docs"
printf '{}\\n' > "$out/GHC.Internal.Prim.Panic.jstg.json"
printf '{}\\n' > "$out/docs/GHC.Base.jstg.json"
"""

JAR_MOCK = """#!/bin/sh
set -eu
d=$(dirname "$0")
{ printf 'docs=%s\\n' "${GHC_JVM_BOOT_DOCS_DIR-}"; printf 'panic=%s\\n' "${GHC_JVM_PANIC_DOC-}"; printf 'exe=%s\\n' "${GHC_JVM_EXE_GHC-}"; printf 'libdir=%s\\n' "${GHC_JVM_GHC_LIBDIR-}"; printf 'src=%s\\n' "${GHC_PINNED_SRC-}"; printf 'sandbox=%s\\n' "${GHC_JVM_SANDBOX_PROFILE-}"; printf 'args=%s\\n' "$*"; if [ -f "${GHC_JVM_PANIC_DOC-}" ] && [ -d "${GHC_JVM_BOOT_DOCS_DIR-}" ]; then echo panic_seen=yes; else echo panic_seen=no; fi; } > "$d/jar-env.txt"
out=
while [ $# -gt 0 ]; do case "$1" in --out) out=$2; shift 2 ;; --out=*) out=${1#--out=}; shift ;; *) exit 9 ;; esac; done
[ -n "$out" ] || exit 9
[ ! -e "$out" ] || exit 9
[ ! -e "$d/jar-fail" ] || exit 5
printf 'jar-bytes\\n' > "$out"
"""


class ProductionBootMake75TriadTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="bootmake75-"); self.addCleanup(self._tmp.cleanup)
        self.dir = Path(self._tmp.name); self.exe = self.dir / "stage1-ghc"
        self.exe.write_text("#!/bin/sh\nexit 0\n"); self.exe.chmod(0o755)
        self.libdir, self.src = self.dir / "libdir", self.dir / "src"; self.libdir.mkdir(); self.src.mkdir()
        self.docs_sh, self.jar_sh = self.dir / "docs.sh", self.dir / "jar.sh"
        for path, text in ((self.docs_sh, DOCS_MOCK), (self.jar_sh, JAR_MOCK)):
            path.write_text(text); path.chmod(0o755)
        self.out = self.dir / "dest" / "boot.jar"; self.docs_rec, self.jar_rec = self.dir / "docs-env.txt", self.dir / "jar-env.txt"
    def rec(self, path):
        return dict(l.split("=", 1) for l in path.read_text().splitlines() if "=" in l)
    def invoke(self, *extra, unset=(), use_out=True, defaults=True, dry=False, exe=None, out=None, scripts=None, tmpdir=None, sandbox=None, via_cmdline=False):
        env = {k: v for k, v in os.environ.items() if k not in KEYS}; cmdvars = []
        exe = self.exe if exe is None else exe; docs_sh, jar_sh = scripts or (self.docs_sh, self.jar_sh)
        sandbox = self.dir / "prof.sb" if sandbox is None else sandbox
        if via_cmdline:
            cmdvars = [f"GHC_JVM_EXE_GHC={exe}", f"GHC_JVM_GHC_LIBDIR={self.libdir}", f"GHC_PINNED_SRC={self.src}", f"GHC_JVM_SANDBOX_PROFILE={sandbox}"]
        else:
            env["GHC_JVM_EXE_GHC"] = str(exe)
            if defaults: env["GHC_JVM_GHC_LIBDIR"], env["GHC_PINNED_SRC"] = str(self.libdir), str(self.src)
            env["GHC_JVM_SANDBOX_PROFILE"] = str(sandbox)
        for k in unset: env.pop(k, None)
        if tmpdir is not None: env["TMPDIR"] = str(tmpdir)
        cmd = ["make", "-f", str(MK)] + (["-n"] if dry else [])
        cmd += ["production-boot-jar", f"PRODUCTION_BOOT_DOCS_SH={docs_sh}", f"PRODUCTION_BOOT_JAR_SH={jar_sh}"] + cmdvars
        if use_out: cmd.append(f"PRODUCTION_BOOT_OUT={out or self.out}")
        return subprocess.run(cmd + list(extra), cwd=ROOT, env=env, capture_output=True, text=True, timeout=60)
    def test_positive_fresh_docs_explicit_panic_only_jar_cleaned(self):
        res = self.invoke(); self.assertEqual(res.returncode, 0, res.stderr); self.assertEqual(self.out.read_bytes(), b"jar-bytes\n")
        docs, jar = self.rec(self.docs_rec), self.rec(self.jar_rec)
        self.assertEqual(docs["args"], "--out " + docs["out"]); self.assertEqual(jar["args"], "--out " + str(self.out))
        self.assertEqual(Path(jar["docs"]), Path(docs["out"]) / "docs"); self.assertEqual(Path(jar["panic"]), Path(docs["out"]) / "GHC.Internal.Prim.Panic.jstg.json")
        self.assertEqual(jar["panic_seen"], "yes"); self.assertEqual((jar["exe"], jar["libdir"], jar["src"]), (str(self.exe), str(self.libdir), str(self.src)))
        self.assertEqual(jar["sandbox"], str(self.dir / "prof.sb")); self.assertFalse(Path(docs["out"]).parent.exists())
        self.assertEqual([p.name for p in self.out.parent.iterdir()], ["boot.jar"])
    def test_positive_default_out_and_default_libdir_src(self):
        res = self.invoke(f"BUILD_ROOT={self.dir / 'br'}", use_out=False, defaults=False, unset=("GHC_JVM_SANDBOX_PROFILE",))
        self.assertEqual(res.returncode, 0, res.stderr); self.assertEqual((self.dir / "br/production-boot/boot.jar").read_bytes(), b"jar-bytes\n")
        jar = self.rec(self.jar_rec); self.assertEqual((jar["libdir"], jar["src"], jar["sandbox"]), (DEF_LIBDIR, DEF_SRC, ""))
    def test_positive_spaces_metachars_cmdline_sentinels_untouched(self):
        m = self.dir / "w sp $(touch pwned) `touch pwn2` \"q\" 'a' ;*?[]"; m.mkdir()
        exe = m / "stage1 ghc"; exe.write_text("#!/bin/sh\nexit 0\n"); exe.chmod(0o755)
        (m / "libdir").mkdir(); (m / "src").mkdir(); mdocs, mjar = m / "docs.sh", m / "jar.sh"
        for path, text in ((mdocs, DOCS_MOCK), (mjar, JAR_MOCK)):
            path.write_text(text); path.chmod(0o755)
        tmpparent = self.dir / "tmp parent"; keep = tmpparent / "goal0037-boot.userkeep"; keep.mkdir(parents=True)
        (keep / "keep.txt").write_text("keep\n"); mout = m / "dest dir" / "boot $.jar"; msandbox = m / "prof.sb"
        saved = (self.libdir, self.src); self.libdir, self.src = m / "libdir", m / "src"
        try:
            res = self.invoke(exe=exe, out=mout, scripts=(mdocs, mjar), tmpdir=tmpparent, sandbox=msandbox, via_cmdline=True)
            res2 = self.invoke(f"BUILD_ROOT={m / 'br'}", exe=exe, use_out=False, scripts=(mdocs, mjar), tmpdir=tmpparent, sandbox=msandbox, via_cmdline=True)
        finally:
            self.libdir, self.src = saved
        self.assertEqual(res.returncode, 0, res.stderr); self.assertEqual(mout.read_bytes(), b"jar-bytes\n")
        self.assertEqual(res2.returncode, 0, res2.stderr); self.assertEqual((m / "br/production-boot/boot.jar").read_bytes(), b"jar-bytes\n")
        docs, jar = self.rec(m / "docs-env.txt"), self.rec(m / "jar-env.txt")
        self.assertEqual((jar["exe"], jar["libdir"], jar["src"], jar["sandbox"]), (str(exe), str(m / "libdir"), str(m / "src"), str(msandbox)))
        self.assertEqual(jar["args"], "--out " + str(m / "br/production-boot/boot.jar")); self.assertEqual(jar["panic_seen"], "yes"); self.assertFalse(Path(docs["out"]).parent.exists())
        self.assertEqual((keep / "keep.txt").read_text(), "keep\n")
        for sentinel in (ROOT / "pwned", ROOT / "pwn2", m / "pwned", m / "pwn2", self.dir / "pwned", self.dir / "pwn2"):
            self.assertFalse(sentinel.exists(), str(sentinel))
    def test_regression_stale_output_refused_untouched(self):
        self.out.parent.mkdir(parents=True); self.out.write_bytes(b"stale"); res = self.invoke()
        self.assertNotEqual(res.returncode, 0); self.assertEqual(self.out.read_bytes(), b"stale")
        self.assertFalse(self.docs_rec.exists()); self.assertFalse(self.jar_rec.exists())
    def test_negative_missing_or_unbuilt_exe_fail_closed(self):
        res = self.invoke(unset=("GHC_JVM_EXE_GHC",)); self.assertNotEqual(res.returncode, 0); self.assertIn("GHC_JVM_EXE_GHC", res.stderr)
        res2 = self.invoke(f"GHC_JVM_EXE_GHC={self.dir / 'nope'}"); self.assertNotEqual(res2.returncode, 0); self.assertFalse(self.out.exists())
        self.assertFalse(self.docs_rec.exists()); self.assertFalse(self.jar_rec.exists())
    def test_negative_docs_failure_cleans_temp_no_jar(self):
        (self.dir / "docs-fail").write_text("x"); res = self.invoke(); self.assertNotEqual(res.returncode, 0)
        self.assertFalse(self.out.exists()); self.assertFalse(self.jar_rec.exists()); self.assertFalse(Path(self.rec(self.docs_rec)["out"]).parent.exists())
    def test_negative_jar_failure_cleans_temp_no_output(self):
        (self.dir / "jar-fail").write_text("x"); res = self.invoke(); self.assertNotEqual(res.returncode, 0); self.assertFalse(self.out.exists())
        self.assertFalse(Path(self.rec(self.docs_rec)["out"]).parent.exists())
    def test_negative_dry_run_writes_nothing(self):
        res = self.invoke(dry=True); self.assertEqual(res.returncode, 0, res.stderr)
        self.assertFalse(self.out.exists()); self.assertFalse(self.out.parent.exists()); self.assertFalse(self.docs_rec.exists()); self.assertFalse(self.jar_rec.exists())
    def test_negative_no_global_ghc_defaults_leak_to_other_targets(self):
        wrap = self.dir / "wrap.mk"
        wrap.write_text("include " + str(MK) + "\nprobe:\n\t@printf 'libdir=<%s> src=<%s> exe=<%s> sandbox=<%s>\\n' \"$${GHC_JVM_GHC_LIBDIR-}\" \"$${GHC_PINNED_SRC-}\" \"$${GHC_JVM_EXE_GHC-}\" \"$${GHC_JVM_SANDBOX_PROFILE-}\"\n")
        env = {k: v for k, v in os.environ.items() if k not in KEYS}
        res = subprocess.run(["make", "-f", str(wrap), "probe"], cwd=ROOT, env=env, capture_output=True, text=True, timeout=60)
        self.assertEqual(res.returncode, 0, res.stderr); self.assertEqual(res.stdout.strip(), "libdir=<> src=<> exe=<> sandbox=<>")


if __name__ == "__main__":
    unittest.main()
