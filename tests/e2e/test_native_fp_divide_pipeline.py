# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Two independent original-source FP division acceptance cases (UNRUN).

From tests/e2e under an admitted controller, use pinned Python -B with
  -m unittest test_native_fp_divide_pipeline.NativeFpDividePipeline.test_Float
or .test_Double separately. Each selects 1/2 original programs, 34 fresh native
observations and two copied-only standalone JAR launches.

Required: absolute installed GHC_JVM_DEMO_CMD, GHC_JVM_NATIVE_PLAN_LEASED=1,
and absolute caller-byte-bound GHC_JVM_TEST_COMPILER_PROFILE. These are NOT
admission. The outer controller binds source/tools/profiles/owned paths,
denies network and supervises the complete process tree: CPU60/RSS4GiB,
process24/log32MiB/no-output120/600total including90cleanup. All physical
raw .stdout.bin/.stderr.bin plus controller copies count cumulatively.
Native/compiler heaps384MiB; Java1GiB/four active processors. No cap increase.

Pinned GHC -O1 compiles the untouched original rawDiv fixture FIRST.
Only after fresh native status/stdout/stderr checks does installed native
automatic compilation run. Actual canonical DOC, exactly one eligible
original full-ID worker and ordered distinct formals, matching reps, exact
30/25-op v1.8 plan, source/DOC/method/receipt/class/link, recorded IO entry,
runMainIO and selected-worker reachability are mandatory. No forced worker,
cached program/document, substitute fixture or fallback attribution. Both
copied-only JARs must match every native byte/status, with empty stderr and
owned process/assets/TMP/HOME cleanup. Generic native logging retains actual
callback-observed cwd/effective argv; compiler cwd is labeled separately.

The 34 edge pairs per type are runtime inputs to the closed worker program
(no CLI argv): invalid zero-divided-by-zero in all four sign combinations,
unit and sign-reversed finite quotients, signed-zero quotients (zero over
finite, finite over infinity), signed-infinity quotients (finite over zero,
infinity over finite), subnormal underflow (min subnormal over one, min
subnormal over two, min normal over two), normal-lane quotients, finite
overflow to infinity via division by one half, infinity quotients, the
invalid infinity-divided-by-infinity cases in all orders,
finite-divided-by-infinity, quiet-NaN first and second, signaling-NaN first
and second, and subnormal divided by negative-subnormal. NaNs (including the
invalid zero-over-zero and infinity-over-infinity quotients) are observed as
NaN class only. An independent exact-quotient plus single
round-to-nearest-even model checks the original 34 input pairs,
cross-checked against scalar IEEE decoding; it never changes observed
stdout. No NaN sign/payload/signaling or FP-status composition equivalence
is claimed. Old Add/Subtract/Multiply/raw-bitcast expectations remain
unchanged: the multiply family (fmul/dmul) stays valid under v1.8, and this
file widens no producer or gate to prove it. Receipt/plan discipline is the
additive v1.8 division API from the start (gate native-plan-v1.8) with an
explicit old-v1.7-gate refusal control. Generic sandbox/logging/native
helpers are reused directly from corrected FP-negate acceptance by import,
without rebinding its CASES/oracles/parsers and without copying its
pipeline. Missing fixtures fail; missing setup loudly skips NOT ACCEPTANCE.
Pure partial DOC/fake-class tests are evidence controls, never
capture/class proof. Actual source shape, uniqueness, GHC/CLI/native/JVM
qualification remains BET/UNRUN until shared routing/installation and fresh
host admission.
"""
from __future__ import annotations

import ast
import copy
import importlib.util
import io
import json
import os
import re
import shutil
import sys
import unittest
import uuid
import zipfile
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("generic_fp_acceptance_for_divide",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
common = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = common
SPEC.loader.exec_module(common)
tree_helpers, canonical, shared = common.tree_helpers, common.canonical, common.shared
demo, plan_mvp, jvm_sandbox = common.demo, common.plan_mvp, common.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = common.PINNED_GHC, common.PINNED_GHC_SHA256
_limited, _same = common._limited, common._same
_file_binding, _assert_file_bindings = common._file_binding, common._assert_file_bindings
_identity, _local, _ordinal = common._identity, common._local, common._ordinal
_json, _top_entries, _sha = common._json, common._top_entries, common._sha
_compiler_profile, _run_compiler = common._compiler_profile, common._run_compiler
_run_native_oracle, _require_reachable = common._run_native_oracle, common._require_reachable
PLAN_PATH, RECEIPT_PATH, DOC_PATH = common.PLAN_PATH, common.RECEIPT_PATH, common.DOC_PATH
COMPILE_TIMEOUT, PROBE_COUNT, CORPUS_COUNT = 300, 34, 2

# Original frozen source inputs, not a stored native stdout oracle.
PAIRS = {
    32: (
        (0x0, 0x0),
        (0x0, 0x80000000),
        (0x80000000, 0x0),
        (0x80000000, 0x80000000),
        (0x3f800000, 0x40000000),
        (0x40000000, 0x3f800000),
        (0xbf800000, 0x40000000),
        (0x40000000, 0xbf800000),
        (0x3f800000, 0x3f800000),
        (0xbf800000, 0xbf800000),
        (0x0, 0x3f800000),
        (0x80000000, 0x3f800000),
        (0x3f800000, 0x0),
        (0x3f800000, 0x80000000),
        (0x1, 0x3f800000),
        (0x1, 0x40000000),
        (0x800000, 0x3f800000),
        (0x800000, 0x40000000),
        (0x3f800000, 0x7f800000),
        (0xbf800000, 0x7f800000),
        (0x7f800000, 0x3f800000),
        (0x7f800000, 0xbf800000),
        (0x7f800000, 0x7f800000),
        (0x7f800000, 0xff800000),
        (0xff800000, 0x7f800000),
        (0x7f800000, 0x0),
        (0x0, 0xff800000),
        (0x7f7fffff, 0x3f000000),
        (0xff7fffff, 0x3f000000),
        (0x7fc12345, 0x3f800000),
        (0x3f800000, 0xffc12345),
        (0x7f800001, 0x3f800000),
        (0x3f800000, 0xff800001),
        (0x1, 0x80000001),
    ),
    64: (
        (0x0, 0x0),
        (0x0, 0x8000000000000000),
        (0x8000000000000000, 0x0),
        (0x8000000000000000, 0x8000000000000000),
        (0x3ff0000000000000, 0x4000000000000000),
        (0x4000000000000000, 0x3ff0000000000000),
        (0xbff0000000000000, 0x4000000000000000),
        (0x4000000000000000, 0xbff0000000000000),
        (0x3ff0000000000000, 0x3ff0000000000000),
        (0xbff0000000000000, 0xbff0000000000000),
        (0x0, 0x3ff0000000000000),
        (0x8000000000000000, 0x3ff0000000000000),
        (0x3ff0000000000000, 0x0),
        (0x3ff0000000000000, 0x8000000000000000),
        (0x1, 0x3ff0000000000000),
        (0x1, 0x4000000000000000),
        (0x0010000000000000, 0x3ff0000000000000),
        (0x0010000000000000, 0x4000000000000000),
        (0x3ff0000000000000, 0x7ff0000000000000),
        (0xbff0000000000000, 0x7ff0000000000000),
        (0x7ff0000000000000, 0x3ff0000000000000),
        (0x7ff0000000000000, 0xbff0000000000000),
        (0x7ff0000000000000, 0x7ff0000000000000),
        (0x7ff0000000000000, 0xfff0000000000000),
        (0xfff0000000000000, 0x7ff0000000000000),
        (0x7ff0000000000000, 0x0),
        (0x0, 0xfff0000000000000),
        (0x7fefffffffffffff, 0x3fe0000000000000),
        (0xffefffffffffffff, 0x3fe0000000000000),
        (0x7ff8123456789abc, 0x3ff0000000000000),
        (0x3ff0000000000000, 0xfff8123456789abc),
        (0x7ff0000000000001, 0x3ff0000000000000),
        (0x3ff0000000000000, 0xfff0000000000001),
        (0x1, 0x8000000000000001),
    ),
}


@dataclass(frozen=True)
class DivideCase:
    label: str
    width: int
    primitive: str
    rep: str
    fixture: str
    source_sha256: str

    @property
    def probes(self):
        return PAIRS[self.width]


CASES = (
    DivideCase("Float", 32, "divideFloat#", "float",
        "native-hs/plan/fixtures/plan-fp-divide/float/Main.hs", "2356b599f411ed4fc7c301237c4d9b290eadb77aa9ff5de2744e8e6ddf9ee7a1"),
    DivideCase("Double", 64, "/##", "double",
        "native-hs/plan/fixtures/plan-fp-divide/double/Main.hs", "f29666f93e58be0e79c2f58aeb5da71803c0b6f81a406e8e09c5db7d4222891a"),
)


def _divide_bits(case, left, right):
    """Independent exact quotient followed by one IEEE round-to-nearest-even.

    None denotes NaN class, never a payload normalization of observed data.
    Divide directly: this oracle transcribes no add/subtract/multiply plan.
    """
    fraction, exponent = (23, 8) if case.width == 32 else (52, 11)
    sign = 1 << (case.width - 1)
    exp_mask, bias = (1 << exponent) - 1, (1 << (exponent - 1)) - 1
    frac_mask = (1 << fraction) - 1
    le, re = (left >> fraction) & exp_mask, (right >> fraction) & exp_mask
    lf, rf = left & frac_mask, right & frac_mask
    if le == exp_mask and lf or re == exp_mask and rf:
        return None
    if le == exp_mask and re == exp_mask:
        # Infinity divided by infinity is invalid.
        return None
    if le == exp_mask:
        # Infinity divided by finite nonzero or zero: signed infinity.
        return ((left ^ right) & sign) | (exp_mask << fraction)
    if re == exp_mask:
        # Finite divided by infinity: signed zero by the sign rule.
        return (left ^ right) & sign
    if (left & (sign - 1)) == 0 and (right & (sign - 1)) == 0:
        # Zero divided by zero is invalid.
        return None
    if (left & (sign - 1)) == 0:
        # Zero divided by finite nonzero: signed zero by the sign rule.
        return (left ^ right) & sign
    if (right & (sign - 1)) == 0:
        # Finite nonzero divided by zero: correctly signed infinity.
        return ((left ^ right) & sign) | (exp_mask << fraction)
    def finite(bits, exp, frac):
        magnitude = frac | ((1 << fraction) if exp else 0)
        return magnitude, (exp or 1) - bias - fraction
    lm, lp = finite(left, le, lf)
    rm, rp = finite(right, re, rf)
    sign_bit = (left ^ right) & sign
    if lp >= rp:
        quotient = Fraction(lm << (lp - rp), rm)
    else:
        quotient = Fraction(lm, rm << (rp - lp))
    def round_half_even(numerator, denominator):
        whole, remainder = divmod(numerator, denominator)
        return whole + (remainder * 2 > denominator
                        or remainder * 2 == denominator and whole & 1)
    emax, emin = bias, 1 - bias
    if quotient >= ((1 << (fraction + 2)) - 1) * (1 << (emax - fraction - 1)):
        # At or above halfway between max finite and infinity: signed infinity.
        return sign_bit | (exp_mask << fraction)
    exp = quotient.numerator.bit_length() - quotient.denominator.bit_length()
    if quotient < (Fraction(1 << exp) if exp >= 0 else Fraction(1, 1 << -exp)):
        exp -= 1
    if exp >= emin:
        if fraction >= exp:
            scaled = Fraction(quotient.numerator << (fraction - exp), quotient.denominator)
        else:
            scaled = Fraction(quotient.numerator, quotient.denominator << (exp - fraction))
        rounded = round_half_even(scaled.numerator, scaled.denominator)
        if rounded >= 1 << (fraction + 1):
            rounded >>= 1
            exp += 1
        result_exp = exp + bias
        if result_exp >= exp_mask:
            return sign_bit | (exp_mask << fraction)
        return sign_bit | (result_exp << fraction) | (rounded - (1 << fraction))
    scaled = Fraction(quotient.numerator << (fraction - emin), quotient.denominator)
    rounded = round_half_even(scaled.numerator, scaled.denominator)
    if rounded <= 0:
        return sign_bit
    if rounded >= 1 << fraction:
        return sign_bit | (1 << fraction)
    return sign_bit | rounded


def _check_exact(test, case, data):
    test.assertEqual(len(case.probes), PROBE_COUNT)
    rows = data.split(b"\n")
    if len(rows) != PROBE_COUNT + 1 or rows[-1] != b"":
        raise ValueError("expected thirty-four raw observations and one final LF")
    for index, (row, (left, right)) in enumerate(zip(rows[:-1], case.probes)):
        expected = _divide_bits(case, left, right)
        if expected is None:
            test.assertEqual(row, b"NaN", f"{case.label} NaN classification {index}")
        else:
            if len(row) > 20 or re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
                raise ValueError("not canonical unsigned division bits")
            test.assertEqual(int(row), expected, f"{case.label} exact division bits {index}")
    return rows[:-1]


def _fixture_source(test, case):
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing original fixture {path}; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "committed original source changed")
    return source


def _expected_code(case):
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    def read(bank, slot):
        return [op("aload", slot=1), shared._getfield(), op("ldc_int", value=bank), op("laload"), op("lstore", slot=slot)]
    code = [op("label", name="entry", initialized=[0, 1])] + read(0, 2) + read(1, 4)
    if case.width == 32:
        for slot in (2, 4):
            code += [op("lload", slot=slot), op("l2i"), op("int_bits_to_float")]
        code += [op("fdiv"), op("float_to_raw_int_bits"), op("i2l"), op("ldc_long", value="4294967295"), op("land"), op("lstore", slot=6)]
    else:
        for slot in (2, 4):
            code += [op("lload", slot=slot), op("long_bits_to_double")]
        code += [op("ddiv"), op("double_to_raw_long_bits"), op("lstore", slot=6)]
    return code + [op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=6), op("lastore"),
                   op("ldc_int", value=2), op("ireturn")]


def _candidates(document):
    found, keys = [], set()
    entries = _top_entries(document)
    for group in document["bindings"]:
        if group.get("kind") == "bind" and (type(group.get("rec")) is not bool
                or not group["rec"] and len(group["binds"]) != 1):
            raise ValueError("malformed top binding group")
    for item in entries:
        binder, rhs = item["binder"], item.get("rhs")
        identity = binder["id"]
        key = canonical.render(identity)
        if key in keys:
            raise ValueError("duplicate complete top identity")
        keys.add(key)
        if (set(binder) != {"id", "reps", "exported"} or not _identity(identity)
                or binder.get("reps") != ["lifted"] or type(binder.get("exported")) is not bool):
            continue
        if (not isinstance(rhs, dict)
                or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
                or rhs.get("ccs") not in ("current", "dont-care") or rhs.get("free") != []):
            continue
        args, body = rhs.get("args"), rhs.get("body")
        if (not isinstance(args, list) or len(args) != 2 or not isinstance(body, dict)
                or set(body) != {"e", "op", "args", "result_reps"} or body.get("e") != "op"):
            continue
        if any(not isinstance(formal, dict) or set(formal) != {"id", "reps"}
               or not _local(formal.get("id")) for formal in args):
            continue
        if _same(args[0]["id"], args[1]["id"]):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 2
                or any(not isinstance(value, dict) or set(value) != {"var"}
                       or not _same(value["var"], formal["id"])
                       for value, formal in zip(operands, args))):
            continue
        for case in CASES:
            if (all(_same(formal["reps"], [case.rep]) for formal in args)
                    and _same(rhs.get("type_reps"), [case.rep])
                    and _same(body.get("result_reps"), [case.rep])
                    and _same(body.get("op"), {"k": "primop", "name": case.primitive})):
                found.append((identity, case.label))
    return found


def _check_receipt(test, case, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; ordinary fallback is not divide-plan acceptance")
        receipt, plan_bytes = _json(archive.read(RECEIPT_PATH)), archive.read(PLAN_PATH)
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = _json(plan_bytes)
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual(worker.get("ns"), "v")
        test.assertEqual((worker["unit"], worker["module"]), ("main", "Main"),
                         "selected worker must belong to the original document module")
        test.assertTrue(_same(receipt.get("worker"), worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        for name, expected in (
            ("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
            ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
            ("slots", [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)]),
            ("regions", []), ("source_meta", {}), ("code", _expected_code(case)),
        ):
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1.8 {name} differs")
        document_bytes = archive.read(DOC_PATH)
        document = canonical.parse(document_bytes)
        test.assertIsInstance(document, dict)
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        for site in (plan, plan.get("admission")):
            test.assertIsInstance(site, dict)
            test.assertEqual(site.get("doc_sha256"), _sha(document_bytes))
            test.assertEqual(site.get("source_sha256"), _sha(source))
        admission = plan["admission"]
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.8")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 1, "expected exactly one original direct divide candidate")
        identity, label = candidates[0]
        test.assertEqual(label, case.label)
        test.assertTrue(all(_same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS))
        matching = [e for e in _top_entries(document)
                    if all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(matching), 1, "ambiguous/ghost four-field worker projection")
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        owner, name = method.get("owner"), method.get("name")
        test.assertIsInstance(owner, str)
        test.assertTrue(owner.startswith("hs/") and "." not in owner and "\\" not in owner
                        and all(part not in ("", ".", "..") for part in owner.split("/")))
        test.assertIsInstance(name, str)
        test.assertRegex(name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(name), 11)
        test.assertLessEqual(int(name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        test.assertEqual(receipt.get("class_sha256"), _sha(archive.read(emitted)))
        test.assertTrue(archive.read(emitted).startswith(b"\xca\xfe\xba\xbe"), "class magic differs")
        link = _json(archive.read(link_path))
        test.assertIsInstance(link, dict)
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        bindings = link.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [b for b in bindings if isinstance(b, dict) and isinstance(b.get("id"), dict)
                  and all(_same(b["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely bind selected worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity), "link lost full ord/identity presence")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertIs(type(binding.get("arity")), int)
        test.assertEqual(binding["arity"], 2)
        test.assertTrue(_same(binding.get("arg_reps"), [case.rep, case.rep]))
        test.assertTrue(_same(binding.get("result_reps"), [case.rep]))
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), name)
        entry = tree_helpers._check_entry(test, archive, names, document)
        _require_reachable(test, document, identity)
        return {"identity": identity, "method": method, "linked_binding": binding,
                "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "class_sha256": receipt["class_sha256"],
                "receipt_sha256": _sha(archive.read(RECEIPT_PATH)), "link_sha256": _sha(archive.read(link_path)),
                "case": case.label, **entry}


def _run_case(test, case):
    fixture = ROOT / case.fixture
    source = _fixture_source(test, case)  # Missing source fails before the lease.
    label = case.label
    command = plan_mvp.need_leased(test)
    compiler_profile = _compiler_profile(test)
    test.assertTrue(Path(command).is_absolute(), "installed native CLI path must be absolute")
    cli = Path(command).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command must be a native executable")
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file(), "installed JDK resource record is missing")
    recorded_jdk = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(recorded_jdk.is_absolute(), "installed JDK record must be absolute")
    java = (recorded_jdk / "bin/java").resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"fp-divide-{label}-{name}-")
            for name in ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    for env in (native_env, installed_env):
        env.pop("GHCRTS", None)
        test.assertNotIn("GHCRTS", env)
    jdk = demo.cached_jdk_home(str(java), log, installed_env)
    test.assertIsNotNone(jdk)
    assert jdk is not None
    release = jdk / "release"
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": fixture, "compiler_profile": compiler_profile,
        "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "native_ghc": PINNED_GHC,
        "native_cli": cli, "java": java, "jdk_record": jdk_record, "jdk_release": release, "test": Path(__file__),
        "generic_helper": Path(common.__file__), "tree_helper": Path(tree_helpers.__file__), "canonical_helper": Path(canonical.__file__), "signed_helper": Path(shared.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__), "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py", "cpu_shell": Path("/bin/sh"),
        "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC), "probe_sleep": Path("/bin/sleep"),
    }.items()}
    native_bin, jar = work["native"] / "native", work["installed"] / "program.jar"
    copied = work["copy"] / f"{label}-{uuid.uuid4().hex}.jar"
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "corpus_count": CORPUS_COUNT, "selected_count": 1, "case": case.label, "observations": PROBE_COUNT, "GHCRTS": "absent",
        "native_compile_cwd": str(work["native"]), "native_run_context": "observed in native-run.command.txt",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
                              work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    print("[fp-divide] native oracle: starting", flush=True)
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)
    print("[fp-divide] native oracle: returned with thirty-four observations", flush=True)
    installed = _run_compiler(test, log, "installed-compile", commands["installed_compile"],
                               work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_receipt(test, case, jar, source)
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs = []
    for number in (1, 2):
        print(f"[fp-divide] copied JAR {number}: starting", flush=True)
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(sandboxed),
                                  work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_exact(test, case, launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        probe_ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok, f"owned marker probe failed: {pids}")
        test.assertEqual(pids, [])
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
        print(f"[fp-divide] copied JAR {number}: returned and cleanup checked", flush=True)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "selected_count": 1, "corpus_count": CORPUS_COUNT,
        "native_observations": PROBE_COUNT, "copied_launches": len(outputs), "gate": "native-plan-v1.8", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativeFpDividePipeline(unittest.TestCase):
    """Each selector qualifies one original program, never both by proxy."""
    def test_Float(self):
        _run_case(self, CASES[0])

    def test_Double(self):
        _run_case(self, CASES[1])


def _sample_document(case):
    # Partial evidence controls, never submitted to a frontend/compiler.
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    rhs = raw["rhs"]
    for formal in rhs["args"]:
        formal["reps"] = [case.rep]
    rhs["type_reps"] = [case.rep]
    rhs["ccs"] = "current"
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
                   "args": [{"var": copy.deepcopy(formal["id"])} for formal in rhs["args"]], "result_reps": [case.rep]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(raw["binder"]["id"])}]
    return document


class FpDivideEvidenceChecks(unittest.TestCase):
    """In-memory evidence refusals only, not compiled/captured qualification."""
    source = b"synthetic evidence source; never a native oracle\n"
    maxDiff = None

    def archive(self, case, *, document=None, plan_change=None, receipt_change=None,
                link_change=None, entry_change=None, raw_document=None, manifest=None,
                class_bytes=b"\xca\xfe\xba\xbefake evidence; never loaded", missing=(), extra=()):
        document = copy.deepcopy(_sample_document(case) if document is None else document)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        doc_bytes = canonical.render(document) if raw_document is None else raw_document
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": {"owner": "hs/main/Main", "name": "b23"},
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)],
                "regions": [], "source_meta": {}, "code": _expected_code(case),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.8",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        plan_bytes = canonical.render(plan)
        emitted = "hs/main/Main.class"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": "hs/main/Main",
                "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 23,
                              "arity": 2, "arg_reps": [case.rep, case.rep], "result_reps": [case.rep]}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        for change, value in ((receipt_change, receipt), (link_change, link), (entry_change, entry)):
            if change:
                change(value)
        values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
                  # Link JSON is not the canonical JSTG dialect: permit a
                  # deliberate float mutant to reach the typed label check.
                  emitted: class_bytes, "hs/main/Main.link.json": json.dumps(link, allow_nan=False).encode(),
                  tree_helpers.ENTRY_PATH: canonical.render(entry), "ghcjvm/rts/JarMain.class": b"fake launcher",
                  "META-INF/MANIFEST.MF": manifest if manifest is not None else b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
        stream = io.BytesIO()
        with zipfile.ZipFile(stream, "w") as archive:
            for name, data in values.items():
                if name not in missing:
                    archive.writestr(name, data)
            for name, data in extra:
                archive.writestr(name, data)
        stream.seek(0)
        return stream

    def test_both_exact_division_evidence_baselines(self):
        for case in CASES:
            result = _check_receipt(self, case, self.archive(case), self.source)
            self.assertEqual(result["case"], case.label)
            self.assertTrue(result["entry_reachable_runMainIO"])
            self.assertEqual(len(_expected_code(case)), 30 if case.width == 32 else 25)
            if case.width == 32:
                self.assertEqual(_expected_code(case)[20]["value"], "4294967295")
                self.assertEqual(_expected_code(case)[17]["op"], "fdiv")
            else:
                self.assertEqual(_expected_code(case)[15]["op"], "ddiv")

    def test_generic_boundary_helpers_reused_without_oracle_rebinding(self):
        self.assertIs(_run_native_oracle, common._run_native_oracle)
        self.assertIs(_run_compiler, common._run_compiler)
        self.assertIs(_compiler_profile, common._compiler_profile)
        module = ast.parse(Path(__file__).read_text())
        def private_helper_key(parsed):
            keys = [n.args[0].value for n in ast.walk(parsed)
                    if isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute)
                    and n.func.attr == "spec_from_file_location"
                    and isinstance(n.args[0], ast.Constant)]
            self.assertEqual(len(keys), 1)
            return keys[0]
        key = private_helper_key(module)
        sibling_source = (ROOT / "tests/e2e/test_native_fp_multiply_pipeline.py").read_text()
        sibling_spec = next(line for line in sibling_source.splitlines()
                            if line.startswith("SPEC = importlib.util.spec_from_file_location("))
        self.assertTrue(sibling_spec.endswith(","))
        sibling = ast.parse(sibling_spec + " None)")
        self.assertNotEqual(key, private_helper_key(sibling), "batch imports must not overwrite a sibling's private helper")
        self.assertEqual(key, SPEC.name)
        self.assertIs(sys.modules[key], common)
        function = next(n for n in module.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        calls = [n for n in ast.walk(function) if isinstance(n, ast.Call) and isinstance(n.func, ast.Name)]
        compilers = [n for n in calls if n.func.id == "_run_compiler"]
        self.assertEqual(len(compilers), 2)
        self.assertEqual({n.args[2].value for n in compilers}, {"native-compile", "installed-compile"})
        self.assertTrue(all(isinstance(n.args[-1], ast.Name) and n.args[-1].id == "compiler_profile" for n in compilers))
        self.assertEqual(len([n for n in calls if n.func.id == "_run_native_oracle"]), 1)
        self.assertNotIn("_run_native_oracle", {n.name for n in module.body if isinstance(n, ast.FunctionDef)})
        # No generic helper's globals/CASES/oracles are patched to change family.
        self.assertFalse(any(isinstance(n, ast.Attribute) and isinstance(n.value, ast.Name)
                             and n.value.id == "common" and n.attr in ("CASES", "_check_exact", "_run_case", "_check_receipt")
                             for n in ast.walk(function)))
        self.assertIn('"generic_helper": Path(common.__file__)', ast.get_source_segment(Path(__file__).read_text(), function))

    def test_rehashed_source_shape_mutants_refuse(self):
        for case in CASES:
            changes = [
                lambda r: r.update(free=[r["args"][0]["id"]]),
                lambda r: r.update(update="updatable"), lambda r: r.update(ccs="caf"),
                lambda r: r.update(dead_end=False), lambda r: r.update(type_reps=["int"]),
                lambda r: r["args"].append(copy.deepcopy(r["args"][0])),
                lambda r: r["args"][0].update(reps=["int"]),
                lambda r: r["args"][1].update(reps=["int"]),
                lambda r: r["args"][0].update(exported=False),
                lambda r: r["body"].update(result_reps=["int"]),
                lambda r: r["body"].update(context="foreign"),
                lambda r: r["body"]["op"].update(k="foreign"),
                lambda r: r["body"]["op"].update(name="timesFloat#"),
                lambda r: r["body"]["op"].update(name="plusFloat#"),
                lambda r: r["body"].update(args=[]),
                lambda r: r["body"]["args"].reverse(),
                lambda r: r["body"]["args"].__setitem__(1, copy.deepcopy(r["body"]["args"][0])),
                lambda r: r["body"]["args"][0]["var"].update(ord=9),
                lambda r: r["body"]["args"][0]["var"].update(parent=""),
                lambda r: r["body"]["args"][0]["var"].update(entity="tycon"),
            ]
            for index, change in enumerate(changes):
                document = _sample_document(case)
                change(document["bindings"][0]["binds"][0]["rhs"])
                with self.subTest(case=case.label, change=index), self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, self.archive(case, document=document), self.source)

    def test_full_identity_boundaries_and_consistent_rename(self):
        case = CASES[0]
        for ordinal in (None, 0, 2147483647):
            document = _sample_document(case)
            identity = document["bindings"][0]["binds"][0]["binder"]["id"]
            identity.pop("ord", None)
            if ordinal is not None:
                identity["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
            result = _check_receipt(self, case, self.archive(case, document=document), self.source)
            self.assertEqual(result["identity"], identity)
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, document=document,
                    link_change=lambda link: link["bindings"][0]["id"].update(ord=1)), self.source)
        document = _sample_document(case)
        rhs = document["bindings"][0]["binds"][0]["rhs"]
        for identity in (rhs["args"][0]["id"], rhs["body"]["args"][0]["var"]):
            identity["name"] = "freshConsistentName"
        _check_receipt(self, case, self.archive(case, document=document), self.source)
        for ordinal in (True, -1, 2147483648):
            document = _sample_document(case)
            rhs = document["bindings"][0]["binds"][0]["rhs"]
            for identity in (rhs["args"][0]["id"], rhs["body"]["args"][0]["var"]):
                identity["ord"] = ordinal
            with self.subTest(ordinal=ordinal), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, case, self.archive(case, document=document), self.source)

    def test_duplicate_ghost_worker_and_entry_reachability_refuse(self):
        for kind in ("duplicate", "ordinal ghost", "unreachable", "wrong runMainIO", "group"):
            document = _sample_document(CASES[0])
            if kind in ("duplicate", "ordinal ghost"):
                extra = copy.deepcopy(document["bindings"][0])
                if kind == "ordinal ghost":
                    extra["binds"][0]["binder"]["id"]["ord"] = 0
                document["bindings"].append(extra)
            elif kind == "unreachable":
                document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
            elif kind == "group":
                document["bindings"][0]["binds"].append(document["bindings"].pop()["binds"][0])
            else:
                document["bindings"][2]["binds"][0]["rhs"]["body"]["fun"]["name"] = "notRunMainIO"
            with self.subTest(kind=kind), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)

    def test_rehashed_gate_layout_mask_and_return_mutants_refuse(self):
        for case in CASES:
            changes = [lambda p: p["admission"].update(gate="native-plan-v1.7"),
                       lambda p: p["admission"].update(gate="native-plan-v1.4"),
                       lambda p: p.update(plan_schema=True), lambda p: p.update(regions=[{}]),
                       lambda p: p.update(source_meta={"extra": 0}),
                       lambda p: p["limits"].update(max_slots=17),
                       lambda p: p["slots"][1].update(start=6),
                       lambda p: p["code"][0].update(initialized=[0, 1, 2]),
                       lambda p: p["code"][3].update(value=1),
                       lambda p: p["code"][3].update(value=False),
                       lambda p: p["code"][11].update(slot=4),
                       lambda p: p["code"][-2].update(value=0),
                       lambda p: p["method"].update(name="b023"),
                       lambda p: p["worker"].update(unit="ghost")]
            if case.width == 32:
                changes += [lambda p: p["code"][20].update(value="4294967294"),
                            lambda p: p["code"].pop(21),
                            lambda p: p["code"][13].update(op="long_bits_to_double"),
                            lambda p: p["code"][15].update(op="int_bits_to_float"),
                            lambda p: p["code"][17].update(op="fadd"),
                            lambda p: p["code"][17].update(op="fmul")]
            else:
                changes += [lambda p: p["code"][15].update(op="dadd"),
                            lambda p: p["code"][15].update(op="dmul"),
                            lambda p: p["code"][12].update(op="int_bits_to_float")]
            for index, change in enumerate(changes):
                with self.subTest(case=case.label, mutation=index), self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, self.archive(case, plan_change=change), self.source)

    def test_old_v17_gate_refuses_and_multiply_family_stays_valid(self):
        # The v1.8 division API is additive: the old v1.7 gate is refused
        # here, while the multiply family keeps its own valid vocabulary.
        for case in CASES:
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case,
                    plan_change=lambda p: p["admission"].update(gate="native-plan-v1.7")), self.source)
        multiply_source = (ROOT / "tests/e2e/test_native_fp_multiply_pipeline.py").read_text()
        self.assertIn('"fmul"', multiply_source)
        self.assertIn('"dmul"', multiply_source)
        for case in CASES:
            code = _expected_code(case)
            arithmetic = code[17]["op"] if case.width == 32 else code[15]["op"]
            self.assertEqual(arithmetic, "fdiv" if case.width == 32 else "ddiv")
            self.assertNotIn(arithmetic, ("fmul", "dmul"))

    def test_receipt_link_class_and_recorded_entry_mutants_refuse(self):
        case = CASES[0]
        for change in (lambda r: r.update(source_sha256="0" * 64), lambda r: r.update(plan_sha256="0" * 64),
                       lambda r: r.update(class_sha256="0" * 64), lambda r: r.update(plan_receipt_schema=True),
                       lambda r: r.update(emitted_class="hs/main/Ghost.class")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, receipt_change=change), self.source)
        for change in (lambda l: l.update(module="Other"), lambda l: l.update(rts_abi="old"),
                       lambda l: l["bindings"][0].update(label=True), lambda l: l["bindings"][0].update(label=23.0),
                       lambda l: l["bindings"][0].update(label=24), lambda l: l["bindings"][0].update(arity=1),
                       lambda l: l["bindings"][0].update(arg_reps=["int"]),
                       lambda l: l["bindings"][0].update(result_reps=["int"]),
                       lambda l: l["bindings"][0]["id"].update(parent="")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, link_change=change), self.source)
        for change in (lambda e: e.update(io=False), lambda e: e["entry"].update(name="other")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, entry_change=change), self.source)
        for missing in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, "hs/main/Main.class", "hs/main/Main.link.json", tree_helpers.ENTRY_PATH):
            with self.subTest(missing=missing), self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, missing=(missing,)), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self.archive(case, class_bytes=b"not class bytes, rehashed"), self.source)

    def test_canonical_actual_doc_and_duplicate_archive_paths_refuse(self):
        case = CASES[0]
        data = canonical.render(_sample_document(case))
        for raw in (b" " + data, data + b"\n", data[:-1] + b',"version":"2.2-draft"}'):
            with self.assertRaises(ValueError):
                _check_receipt(self, case, self.archive(case, raw_document=raw), self.source)
        import warnings
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, "hs/main/Main.class", tree_helpers.ENTRY_PATH):
                with self.subTest(path=path), self.assertRaises(AssertionError):
                    _check_receipt(self, case, self.archive(case, extra=((path, b"{}"),)), self.source)


class FpDivideFixtureChecks(unittest.TestCase):
    """Original pair bindings and independent exact-quotient model only."""
    def test_two_original_programs_and_input_pairs(self):
        self.assertEqual(len(CASES), CORPUS_COUNT)
        for case in CASES:
            source = _fixture_source(self, case).decode()
            raw = "Float#" if case.width == 32 else "Double#"
            self.assertEqual(source.count("{-# NOINLINE rawDiv #-}"), 1)
            self.assertIn(f"rawDiv :: {raw} -> {raw} -> {raw}", source)
            self.assertIn("rawDiv x y = divideFloat# x y" if case.width == 32 else "rawDiv x y = x /## y", source)
            self.assertIn("main = mapM_ (putStrLn . observe)", source)
            self.assertIn('then "NaN"', source)
            cells = re.search(r"\[([^\]]+)\]\s*$", source)
            self.assertIsNotNone(cells)
            self.assertEqual(tuple(ast.literal_eval("[" + cells[1] + "]")), case.probes)
            self.assertEqual(len(case.probes), PROBE_COUNT)

    def test_independent_scalar_division_matches_physical_boundary_results(self):
        import math
        import struct
        for case in CASES:
            fmt, size = (">f" if case.width == 32 else ">d"), case.width // 8
            sign = 1 << (case.width - 1)
            infinity = 0x7f800000 if case.width == 32 else 0x7ff0000000000000
            def decode(bits):
                return struct.unpack(fmt, bits.to_bytes(size, "big"))[0]
            def encode(value):
                if math.isnan(value):
                    return None
                try:
                    return int.from_bytes(struct.pack(fmt, value), "big")
                except OverflowError:
                    return infinity | (sign if value < 0 else 0)
            def scalar(left, right):
                a, b = decode(left), decode(right)
                if math.isnan(a) or math.isnan(b):
                    return None
                if math.isinf(a) and math.isinf(b):
                    return None
                if math.isinf(a):
                    return ((left ^ right) & sign) | infinity
                if math.isinf(b):
                    return (left ^ right) & sign
                if a == 0.0 and b == 0.0:
                    return None
                if a == 0.0:
                    return (left ^ right) & sign
                if b == 0.0:
                    return ((left ^ right) & sign) | infinity
                return encode(a / b)
            def quotient(x, y):
                try:
                    return encode(x / y)
                except ZeroDivisionError:
                    return None
            discriminators = {"missing": 0, "left": 0, "wrong": 0, "negated": 0}
            for left, right in case.probes:
                a, b = decode(left), decode(right)
                expected = _divide_bits(case, left, right)
                self.assertEqual(scalar(left, right), expected)
                self.assertEqual(scalar(right, left), _divide_bits(case, right, left))
                mutants = {"missing": encode(a + b), "left": quotient(decode(left ^ sign), b),
                           "wrong": quotient(a, decode(right ^ 1)), "negated": quotient(-a, b)}
                for name, value in mutants.items():
                    discriminators[name] += value != expected
            self.assertTrue(all(n > 0 for n in discriminators.values()), discriminators)
            self.assertEqual(case.probes[:4], ((0, 0), (0, sign), (sign, 0), (sign, sign)))
            self.assertEqual([_divide_bits(case, a, b) for a, b in case.probes[:4]], [None, None, None, None])

    def test_exact_quotient_oracle_rounding_and_special_result_boundaries(self):
        # Independent IEEE facts pin the oracle itself, not emitted operations.
        for case in CASES:
            one, two = (0x3f800000, 0x40000000) if case.width == 32 else (0x3ff0000000000000, 0x4000000000000000)
            half = 0x3f000000 if case.width == 32 else 0x3fe0000000000000
            sign = 1 << (case.width - 1)
            infinity = 0x7f800000 if case.width == 32 else 0x7ff0000000000000
            maximum = infinity - 1
            qnan, snan = (0x7fc12345, 0x7f800001) if case.width == 32 else (0x7ff8123456789abc, 0x7ff0000000000001)
            submin, normmin = (0x1, 0x800000) if case.width == 32 else (0x1, 0x0010000000000000)
            for left, right, expected in (
                (one, two, half), (two, one, two),
                (one | sign, two, half | sign), (one | sign, one | sign, one),
                (0, 0, None), (0, sign, None), (sign, 0, None), (sign, sign, None),
                (0, one, 0), (sign, one, sign),
                (one, 0, infinity), (one, sign, infinity | sign),
                (one, infinity, 0), (one | sign, infinity, sign),
                (submin, one, submin), (submin, two, 0),
                (normmin, two, normmin >> 1),
                (maximum, half, infinity), (maximum | sign, half, infinity | sign),
                (infinity, infinity, None), (infinity, infinity | sign, None),
                (infinity | sign, infinity, None),
                (infinity, 0, infinity), (0, infinity | sign, sign),
                (infinity, one, infinity), (infinity, one | sign, infinity | sign),
                (qnan, one, None), (one, qnan | sign, None),
                (snan, one, None), (one, snan | sign, None),
                (qnan, snan, None), (submin, sign | submin, one | sign),
            ):
                self.assertEqual(_divide_bits(case, left, right), expected)
            self.assertEqual(sum(_divide_bits(case, a, b) is None for a, b in case.probes), 11)

    def test_raw_observations_and_nan_scope_are_not_normalized(self):
        for case in CASES:
            expected = [_divide_bits(case, a, b) for a, b in case.probes]
            rows = [b"NaN" if bits is None else str(bits).encode() for bits in expected]
            data = b"\n".join(rows) + b"\n"
            self.assertEqual(_check_exact(self, case, data), rows)
            mutants = [data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                       data.replace(b"\n", " ".encode()), data.replace(b"NaN", b"nan", 1),
                       data.replace(b"NaN", b"0", 1), b"00\n" + data.split(b"\n", 1)[1]]
            for index, value in enumerate(expected):
                if value is not None:
                    changed = list(rows)
                    changed[index] = str(value ^ (1 << (case.width - 1))).encode()
                    mutants.append(b"\n".join(changed) + b"\n")
            for changed in mutants:
                with self.assertRaises((AssertionError, ValueError)):
                    _check_exact(self, case, changed)

    def test_two_selectors_and_missing_setup_refuse_before_children(self):
        for case in CASES:
            method = getattr(NativeFpDividePipeline, "test_" + case.label)
            self.assertFalse(getattr(method, "__unittest_skip__", False))
            test = NativeFpDividePipeline("test_" + case.label)
            with mock.patch(__name__ + "._run_case") as run:
                method(test)
                run.assert_called_once_with(test, case)
        with mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("not admitted")), \
                mock.patch.object(demo, "fresh_work") as fresh, mock.patch.object(demo, "run_child") as child:
            with self.assertRaises(unittest.SkipTest):
                _run_case(self, CASES[0])
            fresh.assert_not_called()
            child.assert_not_called()
        with mock.patch.object(Path, "is_file", return_value=False), mock.patch.object(plan_mvp, "need_leased") as leased:
            with self.assertRaises(AssertionError):
                _run_case(self, CASES[0])
            leased.assert_not_called()


if __name__ == "__main__":
    unittest.main()
