# SPDX-License-Identifier: Apache-2.0
"""Goal 0026 XU-D4 preliminary (re-scoped, ER-2): the versioned RTS root file and its consumer gate.

``jvm/rts/rts-roots.json`` must validate against
``schemas/rts-roots.schema.json``, its ``rts_abi``/``profile_id`` must tie
to the INV-COMP-003 tuple in ``profiles/initial-profile.json``, and every
root must resolve to the RTS code that consumes it (XU2-7 rule). A root
without a consumer is a gate failure: ``test_orphan_root_fails_the_gate``
pins that rejection, and ``test_runtime_shape_matches_roots`` proves the
tie is real by reading the live ``RtsExceptions.tagToEnumOutOfRange``
closure (names, tags, field reps, message) off a freshly built RTS jar.
"""
from __future__ import annotations

import copy
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import jsonschema

ROOT = Path(__file__).resolve().parents[2]
ROOTS = ROOT / "jvm" / "rts" / "rts-roots.json"
SCHEMA = ROOT / "schemas" / "rts-roots.schema.json"
PROFILE = ROOT / "profiles" / "initial-profile.json"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"

# JSTG field_rep name -> Abi.REP_* code, mirroring Linker.repCode (only the
# reps the root file uses; the runtime-shape test refuses unknown reps).
REP_CODES = {
    "lifted": 0,
    "unlifted": 0,
    "boxed": 0,
    "addr": 0,
    "word": 2,
    "word64": 2,
}


class OrphanRoot(ValueError):
    """A root whose consumer does not resolve to RTS code (gate failure)."""


def resolve_consumer(root: dict) -> str:
    """XU2-7: resolve ``root["consumer"]`` to evidence in the RTS sources.

    Returns a human-readable evidence string. Raises ``OrphanRoot`` when
    the consumer class/method does not exist or the consumer source never
    builds the root's constructor (name + tag), field reps, or message.
    """
    consumer = root.get("consumer", "")
    parts = consumer.split(".")
    if len(parts) != 4 or parts[0] != "ghcjvm" or parts[1] != "rts":
        raise OrphanRoot(f"root {root.get('name')!r}: malformed consumer {consumer!r}")
    cls, meth = parts[2], parts[3]
    src = RTS_SRC / f"{cls}.java"
    if not src.is_file():
        raise OrphanRoot(f"root {root.get('name')!r}: no RTS source {src.name}")
    text = src.read_text(encoding="utf-8")
    if re.search(r"\b" + re.escape(meth) + r"\s*\(", text) is None:
        raise OrphanRoot(f"root {root.get('name')!r}: {cls}.java defines no {meth}")
    ctor = root["constructor"]
    want_name = f"{ctor['module']}.{ctor['con']}"
    if re.search(re.escape(f'"{want_name}"') + r"\s*,\s*" + str(int(ctor["tag"])), text) is None:
        raise OrphanRoot(
            f"root {root.get('name')!r}: {cls}.java never builds {want_name} tag {ctor['tag']}"
        )
    for rep in ctor["field_reps"]:
        if rep not in REP_CODES:
            raise OrphanRoot(f"root {root.get('name')!r}: unknown field rep {rep!r}")
        if f"Abi.REP_{'REF' if REP_CODES[rep] == 0 else 'WORD'}" not in text:
            raise OrphanRoot(
                f"root {root.get('name')!r}: {cls}.java never uses the {rep} rep code"
            )
    if "message" in root and root["message"] not in text:
        raise OrphanRoot(f"root {root.get('name')!r}: message literal absent from {cls}.java")
    return f"{consumer} builds {want_name}#{ctor['tag']} in {src.name}"


PROBE = """\
import ghcjvm.rts.Con;
import ghcjvm.rts.Info;
import ghcjvm.rts.RtsExceptions;

public class RootsProbe {
  public static void main(String[] args) {
    Con payload = RtsExceptions.tagToEnumOutOfRange();
    StringBuilder sb = new StringBuilder();
    sb.append("payload-class=").append(payload.getClass().getName()).append('\\n');
    emit(sb, "payload", payload.info);
    Con.R1 err = (Con.R1) payload;
    StringBuilder text = new StringBuilder();
    Con spine = (Con) err.r0;
    boolean firstCons = true;
    while (true) {
      if (spine instanceof Con.C0 nil) {
        emit(sb, "nil", nil.info);
        break;
      }
      Con.R2 cell = (Con.R2) spine;
      if (firstCons) {
        emit(sb, "cons", cell.info);
        firstCons = false;
      }
      Con.W1 ch = (Con.W1) cell.r0;
      if (text.length() == 0) {
        emit(sb, "char", ch.info);
      }
      text.append((char) ch.w0);
      spine = (Con) cell.r1;
      if (text.length() > 1000) {
        throw new IllegalStateException("message spine too long");
      }
    }
    sb.append("message=").append(text).append('\\n');
    System.out.print(sb);
  }

  static void emit(StringBuilder sb, String prefix, Info info) {
    sb.append(prefix).append("-info=").append(info.name).append('\\n');
    sb.append(prefix).append("-tag=").append(info.tag).append('\\n');
    sb.append(prefix).append("-fieldreps=");
    for (int i = 0; i < info.fieldCount(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(info.fieldRep(i));
    }
    sb.append('\\n');
  }
}
"""


def _java_home_bin(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / name) if home else name


def _ensure_rts() -> None:
    if RTS_JAR.is_file():
        return
    r = subprocess.run(
        ["make", "--no-print-directory", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(f"make jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}")


def _probe_runtime() -> dict[str, str]:
    _ensure_rts()
    work = Path(tempfile.mkdtemp(prefix="rts-roots-probe-"))
    try:
        (work / "RootsProbe.java").write_text(PROBE, encoding="utf-8")
        cc = subprocess.run(
            [_java_home_bin("javac"), "-cp", str(RTS_JAR), "RootsProbe.java"],
            cwd=work,
            capture_output=True,
            text=True,
            timeout=120,
        )
        if cc.returncode != 0:
            raise AssertionError(f"probe compile failed:\n{cc.stderr[-2000:]}")
        run = subprocess.run(
            [_java_home_bin("java"), "-cp", os.pathsep.join([str(work), str(RTS_JAR)]), "RootsProbe"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        if run.returncode != 0:
            raise AssertionError(
                f"probe run failed (status {run.returncode}):\n{run.stderr[-2000:]}"
            )
        out: dict[str, str] = {}
        for line in run.stdout.splitlines():
            key, _, value = line.partition("=")
            if not key or not _:
                raise AssertionError(f"probe printed a malformed line: {line!r}")
            out[key] = value
        return out
    finally:
        shutil.rmtree(work, True)


class RtsRoots(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.roots = json.loads(ROOTS.read_text(encoding="utf-8"))
        cls.validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))
        cls.profile = json.loads(PROFILE.read_text(encoding="utf-8"))
        cls.by_name = {r["name"]: r for r in cls.roots["roots"]}

    def errors(self, instance: dict) -> list[str]:
        return [e.message for e in self.validator.iter_errors(instance)]

    def test_the_root_file_validates(self) -> None:
        self.assertEqual(self.errors(self.roots), [])

    def test_the_schema_refuses_bad_root_files(self) -> None:
        no_version = copy.deepcopy(self.roots)
        del no_version["version"]
        no_consumer = copy.deepcopy(self.roots)
        del no_consumer["roots"][0]["consumer"]
        extra_key = copy.deepcopy(self.roots)
        extra_key["roots"][0]["stale"] = True
        zero_tag = copy.deepcopy(self.roots)
        zero_tag["roots"][0]["constructor"]["tag"] = 0
        bad_consumer = copy.deepcopy(self.roots)
        bad_consumer["roots"][0]["consumer"] = "RtsExceptions.oops"
        cases = (
            ("missing version", no_version),
            ("missing consumer", no_consumer),
            ("extra key", extra_key),
            ("zero tag", zero_tag),
            ("malformed consumer", bad_consumer),
        )
        for label, instance in cases:
            with self.subTest(label=label):
                self.assertNotEqual(self.errors(instance), [])

    def test_the_tuple_tie_matches_the_profile(self) -> None:
        self.assertEqual(self.roots["rts_abi"], self.profile["rts_abi"])
        self.assertEqual(self.roots["profile_id"], self.profile["profile_id"])
        oor = self.profile["target_defined"]["tagtoenum_out_of_range"]
        self.assertEqual(oor["exception"], "ErrorCall")
        self.assertEqual(self.by_name["tagtoenum-errorcall"]["message"], oor["message"])

    def test_every_root_has_a_consumer(self) -> None:
        for root in self.roots["roots"]:
            with self.subTest(root=root["name"]):
                evidence = resolve_consumer(root)
                self.assertIn(root["consumer"], evidence)

    def test_orphan_root_fails_the_gate(self) -> None:
        base = self.by_name["tagtoenum-errorcall"]
        no_class = copy.deepcopy(base)
        no_class["consumer"] = "ghcjvm.rts.NoSuchClass.tagToEnumOutOfRange"
        no_method = copy.deepcopy(base)
        no_method["consumer"] = "ghcjvm.rts.RtsExceptions.noSuchMethod"
        wrong_name = copy.deepcopy(base)
        wrong_name["constructor"]["con"] = "NoSuchCon"
        wrong_tag = copy.deepcopy(base)
        wrong_tag["constructor"]["tag"] = 7
        wrong_message = copy.deepcopy(base)
        wrong_message["message"] = "no such message anywhere"
        malformed = copy.deepcopy(base)
        malformed["consumer"] = "not-a-consumer"
        cases = (
            ("missing class", no_class),
            ("missing method", no_method),
            ("unbuilt constructor", wrong_name),
            ("wrong tag", wrong_tag),
            ("absent message", wrong_message),
            ("malformed consumer", malformed),
        )
        for label, root in cases:
            with self.subTest(label=label):
                with self.assertRaises(OrphanRoot):
                    resolve_consumer(root)

    def test_runtime_shape_matches_roots(self) -> None:
        live = _probe_runtime()
        self.assertEqual(live["payload-class"], "ghcjvm.rts.Con$R1")
        pairs = (
            ("payload", "tagtoenum-errorcall"),
            ("cons", "tagtoenum-errorcall-cons"),
            ("nil", "tagtoenum-errorcall-nil"),
            ("char", "tagtoenum-errorcall-char"),
        )
        for prefix, name in pairs:
            root = self.by_name[name]
            ctor = root["constructor"]
            with self.subTest(root=name):
                # Info.name renders Module.Name, mirroring Linker.pretty for a
                # module-qualified constructor identity.
                self.assertEqual(live[f"{prefix}-info"], f"{ctor['module']}.{ctor['con']}")
                self.assertEqual(live[f"{prefix}-tag"], str(ctor["tag"]))
                want_reps = ",".join(str(REP_CODES[r]) for r in ctor["field_reps"])
                self.assertEqual(live[f"{prefix}-fieldreps"], want_reps)
        self.assertEqual(live["message"], self.by_name["tagtoenum-errorcall"]["message"])


if __name__ == "__main__":
    unittest.main()
