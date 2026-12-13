#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 cjvm217: checked C companion canonical void->void triad.
Uses only the pinned provisioned real library named by GHC_JVM_TEST_C_INDEX
(no fakes), following crts132. Regression: the exact canonical nullary call
(sha256-selected "test", void->void, zero args) prints the pinned T22012
output through Json.parse(bytes,16) selection; pre-fix the sole "void"
parameter token refused in both request and manifest signatures. Positive
(+): canonical producer bytes, checkmanifest selection of the nullary
library by exact path hash/symbol/signature, and the pre-existing 1..8
parameter grammar still selecting. Negative (-): "->void" always, "void"
mixed with any parameter, non-void results, malformed/uppercase/spaced
spellings, nullary arity mismatch, signature mismatch against the
manifest, wrong/uppercase digest, unlisted symbol, tampered manifest
signatures and non-canonical bytes, and missing/unpinned index paths all
refuse (exit 3, REFUSED, no OK) before any library load; class-load alone
(noload) loads nothing even with a bogus index. The one real nullary
downcall follows crts132 and is driven by the coordinator under the
sandboxed pixel harness; no other case loads a library."""
from __future__ import annotations
import copy, json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = ROOT / "tests/foundation/Goal0037CheckedCompanion.java"
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", str(ROOT / ".build/jvm/ghc-jvm-rts.jar")))
INDEX = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
VOID_SIG = "void->void"
def find_jdk():
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file():
        return Path(home) / "bin"
    java = shutil.which("java")
    return Path(java).parent if java else None
class CheckedCompanionVoidTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.jdk = find_jdk()
        if cls.jdk is None or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        if not PROBE.is_file() or not RTS.is_file(): raise unittest.SkipTest(f"missing probe or RTS jar: {RTS}")
        if not INDEX or not Path(INDEX).is_file(): raise unittest.SkipTest("missing GHC_JVM_TEST_C_INDEX manifest")
        cls.raw = Path(INDEX).read_bytes()
        cls.doc = json.loads(cls.raw)
        lib = next((x for x in cls.doc["libraries"] if x["symbols"] == {"test": VOID_SIG}), None)
        if lib is None: raise unittest.SkipTest("provisioned manifest has no canonical void->void 'test' library")
        cls.sha = lib["sha256"]; cls.symbol, cls.sig = next(iter(lib["symbols"].items()))
        other = next((x for x in cls.doc["libraries"] if x is not lib and len(x["symbols"]) == 1), None)
        cls.other = next(iter(other["symbols"].items())) if other else None
        cls.other_sha = other["sha256"] if other else None
        tmp = tempfile.TemporaryDirectory(prefix="g37-cjvm217-")
        cls.addClassCleanup(tmp.cleanup)
        cls.dir = Path(tmp.name).resolve()
        cls.classes = cls.dir / "classes"
        cls.classes.mkdir(); shutil.copyfile(PROBE, cls.dir / PROBE.name)
        subprocess.run([str(cls.jdk / "javac"), "-cp", str(RTS), "-d", str(cls.classes), str(cls.dir / PROBE.name)], check=True, capture_output=True, text=True, timeout=120)
    def run_probe(self, argv, index=None):
        env = dict(os.environ)
        if index is None: env.pop("GHC_JVM_TEST_C_INDEX", None)
        else: env["GHC_JVM_TEST_C_INDEX"] = index
        return subprocess.run(
            [str(self.jdk / "java"), "--enable-native-access=ALL-UNNAMED", "-cp",
             f"{self.classes}:{RTS}", "ghcjvm.rts.Goal0037CheckedCompanion", *[str(a) for a in argv]],
            cwd=self.dir, env=env, capture_output=True, text=True, timeout=120)
    def call(self, sha=None, symbol=None, sig=None, args=(), index=None):
        return self.run_probe([self.sha if sha is None else sha, self.symbol if symbol is None else symbol,
                self.sig if sig is None else sig, *args], index=INDEX if index is None else index)
    def check(self, data, sha=None, symbol=None, sig=None):
        p = self.dir / "check.json"; p.write_bytes(data)
        return self.run_probe(["checkmanifest", str(p), self.sha if sha is None else sha,
                               self.symbol if symbol is None else symbol, self.sig if sig is None else sig], index=INDEX)
    def assert_refused(self, res, label):
        self.assertEqual(res.returncode, 3, f"{label}: {res.stdout}{res.stderr}")
        self.assertIn("REFUSED", res.stdout, label)
        self.assertNotIn("OK", res.stdout.splitlines()[0] if res.stdout else "", label)
    def test_regression_nullary_exact_call_prints(self):
        res = self.check(self.raw)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assertIn("OK", res.stdout)
        res = self.call()
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        for line in ("# CAS", "success=1", "old=42", "x=43", "# Swap", "x=2", "y=43", "# Fetch-Add", "x=4", "y=2"):
            self.assertIn(line, res.stdout)
        self.assertIn("OK", res.stdout)
    def test_positive_canonical_bytes_and_existing_arity(self):
        canon = json.dumps(self.doc, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode()
        self.assertEqual(self.raw, canon, "producer bytes are not canonical compact sorted JSON")
        self.assertFalse(self.raw.endswith(b"\n"), "canonical manifest has a final newline")
        res = self.run_probe(["checkmanifest", INDEX, self.sha, self.symbol, self.sig], index=INDEX)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assertIn("OK", res.stdout)
        if self.other is not None:
            res = self.run_probe(["checkmanifest", INDEX, self.other_sha, self.other[0], self.other[1]], index=INDEX)
            self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assertIn("OK", res.stdout)
    def test_negative_malformed_mixed_and_nonvoid_signatures(self):
        bad = ["->void", "void,int32->void", "int32,void->void", "void,void->void",
               "void->int32", "void->int64", "void->", "VOID->VOID", "void->VOID",
               "void ->void", "void->void ", "void->voidx", "voidvoid->void",
               "float->void", ",".join(["int64"] * 9) + "->void", ""]
        for sig in bad:
            with self.subTest(sig=sig):
                self.assert_refused(self.call(sig=sig), "malformed-call-signature")
                self.assert_refused(self.check(self.raw, sig=sig), "malformed-check-signature")
    def test_negative_arity_and_manifest_signature_mismatch(self):
        cases = {"one-arg": dict(args=[0]), "minus-arg": dict(args=[-1]),
                 "int32-request": dict(sig="int32->void", args=[0]),
                 "two-arg-request": dict(sig="int64,int64->void", args=[0, 0])}
        if self.other is not None:
            cases["nullary-vs-other"] = dict(sha=self.other_sha, symbol=self.other[0])
        for label, kw in cases.items():
            with self.subTest(label=label):
                self.assert_refused(self.call(**kw), label)
        self.assert_refused(self.check(self.raw, sig="int32->void"), "check-int32-request")
    def test_negative_tamper_digest_symbol_and_manifest(self):
        flipped = ("0" if self.sha[0] != "0" else "1") + self.sha[1:]
        upper = self.sha.upper() if self.sha.upper() != self.sha else "A" + self.sha[1:]
        cases = {"wrong-sha": dict(sha=flipped), "uppercase-sha": dict(sha=upper),
                 "short-sha": dict(sha=self.sha[:63]), "unlisted-symbol": dict(symbol="testx"),
                 "other-symbol": dict(symbol="t_printf")}
        for label, kw in cases.items():
            with self.subTest(label=label):
                self.assert_refused(self.call(**kw), label)
        dump = lambda o, **kw: json.dumps(o, separators=(",", ":"), ensure_ascii=False, **kw).encode()
        for label, sig in {"arrow-void": "->void", "mixed-first": "void,int32->void",
                           "mixed-last": "int32,void->void", "nonvoid-result": "void->int32",
                           "valid-but-mismatched": "int32->void"}.items():
            doc = copy.deepcopy(self.doc)
            lib = next(x for x in doc["libraries"] if x["sha256"] == self.sha)
            lib["symbols"] = {"test": sig}
            with self.subTest(label=label):
                self.assert_refused(self.check(dump(doc, sort_keys=True)), label)
        for label, data in {"trailing-newline": self.raw + b"\n",
                            "unsorted-top-keys": dump({"version": 1, "libraries": self.doc["libraries"]})}.items():
            with self.subTest(label=label):
                self.assert_refused(self.check(data), label)
    def test_negative_index_paths_and_noload(self):
        self.assert_refused(self.call(index=""), "empty-index")
        self.assert_refused(self.run_probe([self.sha, self.symbol, self.sig], index=None), "missing-index")
        temp_index = self.dir / "manifest.json"; temp_index.write_bytes(self.raw)
        self.assert_refused(self.call(index=str(temp_index)), "temp-index")
        ghost = "/nix/store/" + "0" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json"
        self.assert_refused(self.call(index=ghost), "ghost-pinned-index")
        for bogus in (None, str(temp_index), ghost):
            res = self.run_probe(["noload"], index=bogus)
            self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assertIn("OK noload", res.stdout)
if __name__ == "__main__": unittest.main()
