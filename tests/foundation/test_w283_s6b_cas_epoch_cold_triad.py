#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w283-s6b INV-QUAL-007 triad: CasStore epoch + cold trim (<=140 LOC).

Regression: pre-epoch entries (no "epoch" in manifest/deps) and any entry
whose SHA256 epoch/schema drifted from the reader's were served as hits.
Positive (+): same-schema put/read/deps/class round-trips on a fresh
disk store; contains() is exact on present/absent hashes.
Negative (-): drifted-schema reopen, zeroed epoch, stripped epoch, and
drifted deps manifest all refuse with CorruptedException (fail closed).
Cold/CP source legs: single-stat reads (no isRegularFile pre-stat in the
read paths), readClassArtifact rides the paired read cache, the hot
worker opens a bounded read cache, and weave() shares one condy/indy
name per kind instead of a fresh per-slot name (constant-pool Utf8s).
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
CAS = ROOT / "jvm/compiler/src/ghcjvm/compiler/cas"
SRC = [CAS / n for n in ("CasStore.java", "Hash256.java", "SymbolSidecar.java", "SccAddress.java")]
SRC += [ROOT / "jvm/rts/src/ghcjvm/rts/Json.java"]
PROBE = r'''
import ghcjvm.compiler.cas.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*; import java.util.*;
public class Probe {
  static void ok(String n, boolean b) { if (!b) throw new AssertionError(n); System.out.println("OK " + n); }
  static Path manifest(Path root, Hash256 h) { String x = h.toHex();
    return root.resolve("v1/mstg/" + x.substring(0, 2) + "/" + x + ".manifest.json"); }
  static Path deps(Path root, Hash256 h) { String x = h.toHex();
    return root.resolve("v1/mstg/" + x.substring(0, 2) + "/" + x + ".deps.json"); }
  static boolean refuses(CasStore s, Hash256 h) { try { s.readScc(h); return false; }
    catch (CasStore.CorruptedException e) { return true; } catch (Exception e) { throw new AssertionError(e); } }
  public static void main(String[] a) throws Exception {
    Path root = Path.of(a[0]);
    byte[] payload = "scc-bytes".getBytes(StandardCharsets.UTF_8);
    Hash256 h = Hash256.hashRaw(payload);
    CasStore w = CasStore.at(root, "schema-A");
    w.putScc(h, payload, Map.of("scc", new byte[]{1, 2, 3}));
    w.putSccDeps(h, List.of(new CasStore.DepSlot(Hash256.hashRaw(new byte[]{9}), 2)));
    CasStore r = CasStore.at(root, "schema-A");
    ok("same-schema-roundtrip", Arrays.equals(r.readScc(h).canonicalBytes(), payload));
    ok("same-schema-class", Arrays.equals(r.readClassArtifact(h, "scc"), new byte[]{1, 2, 3}));
    ok("same-schema-deps", r.getSccDeps(h).size() == 1 && r.getSccDeps(h).get(0).projIdx() == 2);
    ok("contains-present", r.contains(h));
    ok("contains-absent", !r.contains(Hash256.hashRaw(new byte[]{7})));
    ok("drifted-schema-refuses", refuses(CasStore.at(root, "schema-B"), h));
    ok("default-schema-refuses", refuses(CasStore.at(root), h));
    String man = Files.readString(manifest(root, h));
    String good = man;
    Files.writeString(manifest(root, h),
        man.replaceAll("\"epoch\":\"[0-9a-f]{64}\"", "\"epoch\":\"" + "0".repeat(64) + "\""));
    ok("zeroed-epoch-refuses", refuses(CasStore.at(root, "schema-A"), h));
    Files.writeString(manifest(root, h), man.replaceAll(",\"epoch\":\"[0-9a-f]{64}\"", ""));
    ok("stripped-epoch-refuses", refuses(CasStore.at(root, "schema-A"), h));
    Files.writeString(manifest(root, h), good);
    String dep = Files.readString(deps(root, h));
    Files.writeString(deps(root, h), dep.replaceAll("\"epoch\":\"[0-9a-f]{64}\"", "\"epoch\":\"" + "0".repeat(64) + "\""));
    boolean depRefused; try { CasStore.at(root, "schema-A").getSccDeps(h); depRefused = false; }
    catch (CasStore.CorruptedException e) { depRefused = true; }
    ok("drifted-deps-refuses", depRefused);
    ok("restored-hit", !refuses(CasStore.at(root, "schema-A"), h));
  }
}
'''
def _run_java() -> subprocess.CompletedProcess:
    try: javac = resolve_javac()
    except FileNotFoundError: return None
    with tempfile.TemporaryDirectory(prefix="w283s6b-") as td:
        src = Path(td) / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        out = cached_javac([src, *SRC], javac_bin=javac)
        java = str(Path(javac).parent / "java")
        return subprocess.run([java, "-cp", str(out), "Probe", str(Path(td) / "cas")],
                              capture_output=True, text=True, timeout=300)
class CasEpochColdTriad(unittest.TestCase):
    def test_positive_same_schema_roundtrip(self) -> None:
        r = _run_java()
        if r is None: self.skipTest("javac unavailable")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        for m in ("same-schema-roundtrip", "same-schema-class", "same-schema-deps",
                  "contains-present", "contains-absent"): self.assertIn("OK " + m, r.stdout)
    def test_negative_epoch_drift_refuses(self) -> None:
        r = _run_java()
        if r is None: self.skipTest("javac unavailable")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        for m in ("drifted-schema-refuses", "default-schema-refuses", "zeroed-epoch-refuses",
                  "stripped-epoch-refuses", "drifted-deps-refuses", "restored-hit"): self.assertIn("OK " + m, r.stdout)
    def test_regression_cold_and_cp_source_legs(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        store = (CAS / "CasStore.java").read_text(encoding="utf-8")
        self.assertIn('"epoch"', store); self.assertIn("NoSuchFileException", store)
        read_paths = store.split("private byte[] readFileIfPresent")[1].split("private byte[] readDisk")[0]
        self.assertNotIn("isRegularFile", read_paths)
        self.assertNotIn("isRegularFile", store.split("private byte[] readDisk")[1])
        emitter = (CAS / "CasCondyEmitter.java").read_text(encoding="utf-8")
        self.assertNotIn('"casdep" + s', emitter); self.assertNotIn('"casval" + s', emitter)
        self.assertNotIn('"casrun" + s', emitter)
        worker = (CAS / "CasHotEvalWorker.java").read_text(encoding="utf-8")
        self.assertIn("withReadCache", worker)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
