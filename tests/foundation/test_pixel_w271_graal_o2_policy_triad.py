#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Graal -O2 CompilerPolicy stage inputs (job-1726).

Regression: lexical /tmp vs /private/tmp mismatch refused valid Graal
stage inputs (TMPDIR/writable root spelled differently, macOS firmlink),
and duplicate-compared PATH entries from bootstrap prepends refused.
Positive: canonical-spelling withinRoot, TMPDIR inside a /tmp-spelled
writable root, and PATH dedup keeping first spelling compile clean.
Negative: canonical duplicates in a path list, TMPDIR outside writable
roots, and relative/root PATH entries all refuse closed.
"""
import subprocess, sys, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
POLICY = REPO / "jvm/compiler/src/ghcjvm/compiler/driver/CompilerPolicy.java"
BOOT = REPO / "scripts/pixel_remote_bootstrap.sh"
PROBE = r"""
import ghcjvm.compiler.driver.CompilerPolicy;
import java.util.*;
public final class W271GraalProbe {
  static void ck(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static CompilerPolicy.StageInputs stage(List<String> r, List<String> w, Map<String,String> e) {
    return new CompilerPolicy.StageInputs(r, w,
      List.of("/usr/bin/env", "/usr/bin/sandbox-exec"), e);
  }
  public static void main(String[] a) {
    ck(CompilerPolicy.withinRoot("/private/tmp/a/b", "/tmp/a"), "priv-in-tmp-root");
    ck(CompilerPolicy.withinRoot("/tmp/a", "/private/tmp/a"), "tmp-eq-priv-root");
    ck(!CompilerPolicy.withinRoot("/tmpab", "/tmp/a"), "prefix-not-component");
    ck(!CompilerPolicy.withinRoot("/tmp/a2", "/tmp/a"), "sibling-not-contained");
    Map<String,String> env = new LinkedHashMap<>();
    env.put("PATH", "/tmp/w271/bin:/private/tmp/w271/bin:/usr/bin");
    env.put("TMPDIR", "/private/tmp/w271-out/tmp");
    env.put("HOME", "/tmp/w271-out/home");
    env.put("LANG", "C.UTF-8");
    var ok = stage(List.of("/usr", "/private/tmp/w271-in"),
                   List.of("/tmp/w271-out"), env);
    ck(CompilerPolicy.validStageInputs(ok), "graal-stage-valid");
    var norm = CompilerPolicy.normalizedPathEntries(env.get("PATH"));
    ck(norm.equals(List.of("/tmp/w271/bin", "/usr/bin")), "path-dedup:" + norm);
    var dup = stage(List.of("/tmp/x", "/private/tmp/x"), List.of("/tmp/o"), env);
    ck(!CompilerPolicy.validStageInputs(dup), "canonical-dup-refused");
    var badTmp = new LinkedHashMap<>(env); badTmp.put("TMPDIR", "/tmp/elsewhere/tmp");
    ck(!CompilerPolicy.validStageInputs(stage(List.of("/usr"), List.of("/tmp/w271-out"), badTmp)),
       "tmpdir-outside-refused");
    var relPath = new LinkedHashMap<>(env); relPath.put("PATH", "bin:/usr/bin");
    ck(!CompilerPolicy.validStageInputs(stage(List.of("/usr"), List.of("/tmp/w271-out"), relPath)),
       "relative-path-refused");
    var rootPath = new LinkedHashMap<>(env); rootPath.put("PATH", "/:/usr/bin");
    ck(!CompilerPolicy.validStageInputs(stage(List.of("/usr"), List.of("/tmp/w271-out"), rootPath)),
       "root-path-refused");
    System.out.println("W271_GRAAL_POLICY_OK");
  }
}
"""
class GraalO2PolicyTriadTests(unittest.TestCase):
    def test_graal_o2_stage_policy_and_bootstrap(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertTrue(POLICY.is_file(), "CompilerPolicy.java missing")
        boot = BOOT.read_text(encoding="utf-8")
        self.assertIn('INSTALL_PREFIX="/private/tmp/ghc-jvm-install-${VARIANT}-${WAY}"', boot)
        self.assertIn("dedupe_path_env", boot)
        self.assertIn('*":/nix/var/nix/profiles/default/bin:"*) ;;', boot)
        self.assertNotIn('\n    export PATH="${PATH}:/nix/var/nix/profiles/default/bin"\n', boot)
        r = subprocess.run(["bash", "-n", str(BOOT)], capture_output=True, text=True, timeout=30)
        self.assertEqual(r.returncode, 0, r.stderr)
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            probe = Path(td) / "W271GraalProbe.java"
            probe.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([POLICY, probe])
            r = subprocess.run(["java", "-cp", str(cls), "W271GraalProbe"],
                               capture_output=True, text=True, timeout=120)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W271_GRAAL_POLICY_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
