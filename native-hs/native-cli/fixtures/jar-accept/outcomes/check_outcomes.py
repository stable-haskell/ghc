#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""TEST ONLY: compare raw native/JAR outcome captures; never execute a child."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import sys


def compare(case, native, jvm, normalize):
    nrc, nout, nerr = native
    jrc, jout, jerr = jvm
    assert nrc == jrc == case["exit"], (nrc, jrc, case["exit"])
    assert nout == jout == bytes.fromhex(case["stdout_hex"]), (nout, jout)
    if "stderr_hex" in case:
        assert nerr == jerr == bytes.fromhex(case["stderr_hex"]), (nerr, jerr)
    else:
        # Same accepted TopHandler grammar as test_jar_packaged_hello, plus
        # exact native/JVM equality after the existing RX-3 prefix rule.
        match = re.fullmatch(
            rb"[^\x00:\n]+: Uncaught exception [^\n]+:\n"
            rb"\n(?P<message>.+?)\n\nHasCallStack backtrace:\n"
            rb"(?P<frames>(?:  [^\n]*\n)+)\n", nerr, re.DOTALL)
        assert match and match["message"] == b"jar-uncaught-boom", nerr
        assert re.search(rb"error, called at [^\n]+:15:8 in main:Main\n", match["frames"]), nerr
        assert normalize(nerr) == normalize(jerr), (nerr, jerr)
        assert b"Exception in thread" not in jerr and b"Caused by:" not in jerr


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repository", type=Path, required=True)
    parser.add_argument("--case", required=True)
    for side in ["native", "jvm"]:
        parser.add_argument("--" + side + "-stdout", type=Path, required=True)
        parser.add_argument("--" + side + "-stderr", type=Path, required=True)
        parser.add_argument("--" + side + "-exit", type=int, required=True)
    args = parser.parse_args()
    spec = json.loads(Path(__file__).with_name("cases.json").read_text())
    for binding in [*spec["programs"].values(), spec["normalizer"]]:
        assert hashlib.sha256((args.repository / binding["source"]).read_bytes()).hexdigest() == binding["source_sha256"]
    sys.path.insert(0, str(args.repository / "scripts"))
    from conformance_lib import normalize_uncaught_stderr
    compare(spec["cases"][args.case],
            (args.native_exit, args.native_stdout.read_bytes(), args.native_stderr.read_bytes()),
            (args.jvm_exit, args.jvm_stdout.read_bytes(), args.jvm_stderr.read_bytes()),
            normalize_uncaught_stderr)
    print("PASS", args.case, "exact native/JAR stdout, stderr and exit; RX3 prefix-only for uncaught")


if __name__ == "__main__":
    main()
