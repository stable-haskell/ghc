#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 crts132: checked C companion (MallocOps.invokeCheckedC) triad.
Uses only the pinned provisioned real library named by GHC_JVM_TEST_C_INDEX
(no fakes). Regression: the exact canonical pinned call (-1 -2 -3 -4) prints
through Json.parse(bytes,16); the pre-fix bespoke parser also accepted the
non-canonical variants below, which now refuse. Positive (+): canonical
producer bytes (sorted nested keys, compact, no final newline) and zero /
per-width minimum boundary arguments. Negative (-): wrong/uppercase digest,
unlisted symbol, mismatched/malformed signatures, wrong arity, out-of-range
args, missing/unpinned/unowned index paths, and non-canonical, duplicate-key,
truncated or corrupt manifest bytes refuse (exit 3, REFUSED, no OK);
class-load alone (noload) loads nothing even with a bogus index."""
from __future__ import annotations
import hashlib, json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = ROOT / "tests/foundation/Goal0037CheckedCompanion.java"
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", str(ROOT / ".build/jvm/ghc-jvm-rts.jar")))
INDEX = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
MIN = {"int8": -128, "int16": -32768, "int32": -2147483648, "int64": -9223372036854775808}
TOOBIG = {"int8": 128, "int16": 32768, "int32": 2147483648}
def find_jdk():
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file():
        return Path(home) / "bin"
    java = shutil.which("java")
    return Path(java).parent if java else None
class CheckedCompanionTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.jdk = find_jdk()
        if cls.jdk is None or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        if not PROBE.is_file() or not RTS.is_file(): raise unittest.SkipTest(f"missing probe or RTS jar: {RTS}")
        if not INDEX or not Path(INDEX).is_file(): raise unittest.SkipTest("missing GHC_JVM_TEST_C_INDEX manifest")
        cls.raw = Path(INDEX).read_bytes()
        cls.doc = json.loads(cls.raw)
        lib = next((x for x in cls.doc["libraries"] if len(x["symbols"]) == 1), None)
        if lib is None: raise unittest.SkipTest("provisioned manifest has no single-symbol library")
        cls.sha = lib["sha256"]
        cls.symbol, cls.sig = next(iter(lib["symbols"].items()))
        cls.reps = cls.sig.split("->")[0].split(",")
        cls.base = [-1, -2, -3, -4][: len(cls.reps)] + [-1] * max(0, len(cls.reps) - 4)
        tmp = tempfile.TemporaryDirectory(prefix="g37-crts132-")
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
    def call(self, sha=None, symbol=None, sig=None, args=None, index=None):
        argv = [self.sha if sha is None else sha, self.symbol if symbol is None else symbol,
                self.sig if sig is None else sig, *(self.base if args is None else args)]
        return self.run_probe(argv, index=INDEX if index is None else index)
    def check(self, data):
        p = self.dir / "check.json"; p.write_bytes(data)
        return self.run_probe(["checkmanifest", str(p), self.sha, self.symbol, self.sig], index=INDEX)
    def assert_refused(self, res, label):
        self.assertEqual(res.returncode, 3, f"{label}: {res.stdout}{res.stderr}")
        self.assertIn("REFUSED", res.stdout, label)
        self.assertNotIn("OK", res.stdout.splitlines()[0] if res.stdout else "", label)
    def test_regression_exact_call_prints(self):
        res = self.call(index=INDEX)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("-1 -2 -3 -4", res.stdout)
        self.assertIn("OK", res.stdout)
    def test_positive_canonical_bytes_and_zero_boundary_minima(self):
        canon = json.dumps(self.doc, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode()
        self.assertEqual(self.raw, canon, "producer bytes are not canonical compact sorted JSON")
        self.assertFalse(self.raw.endswith(b"\n"), "canonical manifest has a final newline")
        res = self.run_probe(["checkmanifest", INDEX, self.sha, self.symbol, self.sig], index=INDEX)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assertIn("OK", res.stdout)
        for args in ([0] * len(self.reps), [MIN[r] for r in self.reps]):
            res = self.call(args=args)
            self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
            self.assertIn(" ".join(str(a) for a in args), res.stdout)
    def test_negative_tamper_and_unlisted(self):
        flipped = ("0" if self.sha[0] != "0" else "1") + self.sha[1:]
        upper = self.sha.upper() if self.sha.upper() != self.sha else "A" + self.sha[1:]
        alt = "int32" if self.reps[0] != "int32" else "int64"
        wrong_sig = ",".join([alt] + self.reps[1:]) + "->void"
        cases = {"wrong-sha": dict(sha=flipped), "uppercase-sha": dict(sha=upper),
                 "short-sha": dict(sha=self.sha[:63]), "unlisted-symbol": dict(symbol=self.symbol + "x"),
                 "mismatched-signature": dict(sig=wrong_sig), "fewer-args": dict(args=self.base[:-1]),
                 "more-args": dict(args=self.base + [0])}
        for label, kw in cases.items():
            with self.subTest(label=label):
                self.assert_refused(self.call(**kw), label)
    def test_negative_malformed_signatures(self):
        bad = ["->void", self.sig + " ", self.sig.replace("->void", "->int64"),
               ",".join(["int64"] * 9) + "->void", "float->void", self.sig.upper(),
               self.sig.replace(",", ", ", 1), ""]
        for sig in bad:
            with self.subTest(sig=sig):
                self.assert_refused(self.call(sig=sig), "malformed-signature")
    def test_negative_out_of_range_arguments(self):
        for rep, big in TOOBIG.items():
            if rep not in self.reps:
                continue
            args = list(self.base)
            args[self.reps.index(rep)] = big
            with self.subTest(rep=rep):
                self.assert_refused(self.call(args=args), f"out-of-range-{rep}")
    def test_negative_noncanonical_corrupt_and_schema_manifests(self):
        dump = lambda o, **kw: json.dumps(o, separators=(",", ":"), ensure_ascii=False, **kw).encode()
        libs = dump(self.doc["libraries"], sort_keys=True)
        cases = {
            "trailing-newline": self.raw + b"\n",
            "pretty-whitespace": json.dumps(self.doc, indent=1, sort_keys=True).encode(),
            "unsorted-top-keys": dump({"version": 1, "libraries": self.doc["libraries"]}),
            "duplicate-key": b'{"libraries":' + libs + b',"version":1,"version":1}',
            "truncated": self.raw[:-1],
            "corrupt-close": self.raw[:-1] + b"X",
            "fraction-version": self.raw.replace(b'"version":1', b'"version":1.0', 1),
            "negative-version": self.raw.replace(b'"version":1', b'"version":-1', 1),
            "string-version": dump({**self.doc, "version": "1"}, sort_keys=True),
            "missing-version": dump({"libraries": self.doc["libraries"]}, sort_keys=True),
            "extra-top-key": dump({**self.doc, "zz": 1}, sort_keys=True),
        }
        for label, data in cases.items():
            with self.subTest(label=label):
                self.assert_refused(self.check(data), label)
    def test_negative_index_paths_spoof_and_noload(self):
        self.assert_refused(self.call(index=""), "empty-index")
        self.assert_refused(self.run_probe([self.sha, self.symbol, self.sig, *self.base], index=None), "missing-index")
        temp_index = self.dir / "manifest.json"; temp_index.write_bytes(self.raw); self.assert_refused(self.call(index=str(temp_index)), "temp-index")
        ghost = "/nix/store/" + "0" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json"
        self.assert_refused(self.call(index=ghost), "ghost-pinned-index")
        self.assert_refused(self.call(index=ghost + hashlib.sha256(self.raw).hexdigest()), "suffixed-index")
        if os.geteuid() != 0:
            fake = Path("/nix/store") / ("0" * 32 + "-ghc-jvm-pixel-c-companions")
            try: fake.mkdir()
            except OSError: fake = None
            if fake is not None:
                fp = fake / "manifest.json"; fp.write_bytes(self.raw); os.chmod(fp, 0o444); os.chmod(fake, 0o555)
                try: self.assert_refused(self.call(index=str(fp)), "unowned-spoof")
                finally: os.chmod(fake, 0o755); os.chmod(fp, 0o644); fp.unlink(); fake.rmdir()
        for bogus in (None, str(temp_index), ghost):
            res = self.run_probe(["noload"], index=bogus)
            self.assertEqual(res.returncode, 0, res.stdout + res.stderr); self.assertIn("OK noload", res.stdout)
if __name__ == "__main__": unittest.main()
