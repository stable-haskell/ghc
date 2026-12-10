# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Codegen small-int bytecode & sharded runDirect dispatch.

Regression: large modules (Data.Sequence.Internal) exhausted the 65,535-entry
constant pool via CONSTANT_Integer on small literals and overflowed 65 KiB Code in
runDirectR1 via unsharded sparse tableswitch dispatch.
"""

import json, struct, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

BUILD = REPO / ".build" / "jvm"

PROBE_SRC = r"""
import ghcjvm.compiler.*;
import ghcjvm.rts.*;
import java.nio.file.*;
import java.util.*;

public final class CodegenCpShardProbe {
  public static void main(String[] args) throws Exception {
    Loader l = new Loader(Map.of("hs/main/Small", entry(args[0], "hs/main/Small.class"),
                                 "hs/main/Big", entry(args[1], "hs/main/Big.class")));
    Code small = mk(l.load("hs/main/Small", "hs/main/Small")), big = mk(l.load("hs/main/Big", "hs/main/Big"));
    Fiber f = new Fiber(1000L, 64, false);
    Object tag = new Object();
    small.runDirectR1(0, f, tag);
    if (f.w[0] != -1L || f.r[0] != null) throw new AssertionError("small mismatch");
    big.runDirectR1(1585, f, tag);
    if (f.w[0] != -32768L || f.r[0] != null) throw new AssertionError("big shard-1 mismatch");
    big.runDirectR1(999999, f, tag);
    if (f.r[0] != tag) throw new AssertionError("expected out-of-range fallback via super");
    try {
      ClassLimits.requirePool("M/Bad", ClassLimits.POOL_MAX + 1);
      throw new AssertionError("expected ClassLimits.requirePool to fail closed");
    } catch (Exception expected) {
      if (!expected.getClass().getName().equals("ghcjvm.compiler.Codegen$Failure")) throw expected;
    }
    System.out.println("CODEGEN_CP_SHARD_OK");
  }
  static byte[] entry(String jar, String p) throws Exception {
    try (var jf = new java.util.jar.JarFile(jar); var in = jf.getInputStream(jf.getEntry(p))) {
      return in.readAllBytes();
    }
  }
  static Code mk(Class<?> c) throws Exception {
    return (Code) c.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
  }
}
"""


def _parse_class(b):
    off = 8
    cnt = struct.unpack_from(">H", b, off)[0]; off += 2
    cp, ints, i = [None] * cnt, [], 1
    while i < cnt:
        t = b[off]; off += 1
        if t == 1:
            n = struct.unpack_from(">H", b, off)[0]; off += 2
            cp[i] = b[off:off + n].decode("utf-8", "replace"); off += n
        elif t in (3, 4):
            if t == 3: ints.append(struct.unpack_from(">i", b, off)[0])
            off += 4
        elif t in (5, 6): off += 8; i += 1
        elif t in (7, 8, 16, 19, 20): off += 2
        elif t in (9, 10, 11, 12, 17, 18): off += 4
        elif t == 15: off += 3
        else: raise ValueError(t)
        i += 1
    off += 8 + 2 * struct.unpack_from(">H", b, off + 6)[0]
    methods = {}
    for step in range(2):
        mcnt = struct.unpack_from(">H", b, off)[0]; off += 2
        for _ in range(mcnt):
            _, nidx, _, acnt = struct.unpack_from(">HHHH", b, off); off += 8
            code = b""
            for _ in range(acnt):
                anidx, alen = struct.unpack_from(">HI", b, off); off += 6
                if step == 1 and cp[anidx] == "Code":
                    code = b[off + 8:off + 8 + struct.unpack_from(">I", b, off + 4)[0]]
                off += alen
            if step == 1: methods[cp[nidx]] = code
    return ints, methods


def _doc(mod, pairs, literals):
    binds = []
    for k, (arity, v) in enumerate(pairs):
        args = [{"id": {"entity": "binding", "name": f"x{j}", "ns": "v", "ord": k * 2 + j}, "reps": ["lifted"]}
                for j in range(arity)]
        val = literals[k % len(literals)] if v is None else v
        binds.append({"kind": "bind", "rec": False, "binds": [{
            "binder": {"exported": True, "id": {"entity": "binding", "module": mod, "name": f"f{k}", "ns": "v", "unit": "main"}, "reps": ["lifted"]},
            "rhs": {"args": args, "body": {"e": "lit", "lit": {"l": "number", "type": "int32", "value": str(val)}},
                    "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"},
        }]})
    return {
        "format": "jstg", "version": "2.2-draft", "opt": "-O0", "opt_flags": [], "constructors": [],
        "tycons": [], "requires": [], "externals": [], "module": {"name": mod, "unit": "main"},
        "interface": {"hash": "0" * 32, "imports": []}, "producer": {"frontend": "w269", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "bindings": binds,
    }


class CodegenCpAndRunDirectShardTriadTests(unittest.TestCase):
    def test_regression_positive_and_negative_cp_and_rundirect_sharding(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            s_p, b_p, s_j, b_j = td / "s.jstg.json", td / "b.jstg.json", td / "s.jar", td / "b.jar"
            s_p.write_text(json.dumps(_doc("Small", [(1, v) for v in (-1, 5, 127, 32767)], [0]),
                                      sort_keys=True, separators=(",", ":")))
            big_pairs = [(1 if i % 6 == 1 else 2, -32768 if i == 1585 else None) for i in range(1590)]
            b_p.write_text(json.dumps(_doc("Big", big_pairs, [-128, -32768, 128, 32767]),
                                      sort_keys=True, separators=(",", ":")))
            cp_arg = f"{BUILD / 'compiler'}:{BUILD / 'rts'}"
            for doc, jar in ((s_p, s_j), (b_p, b_j)):
                c = subprocess.run(["java", "-cp", cp_arg, "ghcjvm.compiler.Main", "--jar", str(jar), str(doc)],
                                   capture_output=True, text=True, timeout=60)
                self.assertEqual(c.returncode, 0, c.stderr)
            with zipfile.ZipFile(s_j) as zs, zipfile.ZipFile(b_j) as zb:
                s_ints, s_m = _parse_class(zs.read("hs/main/Small.class"))
                b_ints, b_m = _parse_class(zb.read("hs/main/Big.class"))
            self.assertEqual(s_ints, [])
            self.assertEqual(b_ints, [])
            self.assertEqual([m for m in s_m if m.startswith("runDirectR1")], ["runDirectR1"])
            self.assertIn(0xAA, s_m["runDirectR1"])
            self.assertGreater(len([m for m in b_m if m.startswith("runDirectR1")]), 1)
            self.assertIn(0xAB, b_m["runDirectR1$1"])
            probe = td / "CodegenCpShardProbe.java"
            probe.write_text(PROBE_SRC, encoding="utf-8")
            cls_dir = cached_javac([probe], [BUILD / "compiler", BUILD / "rts"])
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls_dir}:{cp_arg}",
                                "CodegenCpShardProbe", str(s_j), str(b_j)],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertEqual(r.stdout.strip(), "CODEGEN_CP_SHARD_OK")


if __name__ == "__main__":
    unittest.main()
