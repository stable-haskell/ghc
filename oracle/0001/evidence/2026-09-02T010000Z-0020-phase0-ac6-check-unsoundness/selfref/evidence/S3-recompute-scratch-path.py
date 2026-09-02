#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""S3 errata: independently recompute Nix's --check scratch-path digest
and verify it against probe B's stale path.sha256.

Reproduces derivation-builder.cc:1722-1732's
    makeStorePath("rewrite:<drv basename>:<out basename>", <zero sha256>, <name>)
using this repo's own working nix32/store-path-digest implementation
(nix/tool_paths_out_normalize.py: _nix32_encode, _compress_hash,
make_fallback_scratch), imported unmodified -- not re-derived by hand.

Inputs are the selfref-hash-probe A1/B1 log values:
  drv_path     = /nix/store/7zbwq52nnph6k6i72gx8yr6ilqnc3izg-selfref-hash-probe.drv
  declared_out = /nix/store/68lbxarcpxlkd481x5fjap54pacdman8-selfref-hash-probe

Claim under test (reviewer, ACCEPT-WITH-ERRATA S3):
  scratch_path == /nix/store/9kj72lmy9dx9r648pmhi69g0rwn7jxhd-selfref-hash-probe
  sha256(scratch_path + "\n") == 17328a67d536bc0a6255d7a860a48a73c785023eb1e413c72524abd9873f33aa
  (the stale probe_B_check_manufactures_mismatch.check_path_sha256_content value)
"""
import hashlib
import sys
import os

sys.path.insert(0, "/Users/angerman/Projects/zw3rk/jvm-ghc/nix")
from tool_paths_out_normalize import make_fallback_scratch  # noqa: E402

DRV_PATH = "/nix/store/7zbwq52nnph6k6i72gx8yr6ilqnc3izg-selfref-hash-probe.drv"
DECLARED_OUT = "/nix/store/68lbxarcpxlkd481x5fjap54pacdman8-selfref-hash-probe"

EXPECTED_SCRATCH_PATH = "/nix/store/9kj72lmy9dx9r648pmhi69g0rwn7jxhd-selfref-hash-probe"
EXPECTED_SHA256 = "17328a67d536bc0a6255d7a860a48a73c785023eb1e413c72524abd9873f33aa"

scratch_path = make_fallback_scratch(DRV_PATH, DECLARED_OUT)
digest = hashlib.sha256((scratch_path + "\n").encode("utf-8")).hexdigest()

print(f"drv_path            = {DRV_PATH}")
print(f"declared_out        = {DECLARED_OUT}")
print(f"computed_scratch    = {scratch_path}")
print(f"expected_scratch    = {EXPECTED_SCRATCH_PATH}")
print(f"scratch_path_match  = {scratch_path == EXPECTED_SCRATCH_PATH}")
print(f"computed_sha256     = {digest}")
print(f"expected_sha256     = {EXPECTED_SHA256}")
print(f"sha256_match        = {digest == EXPECTED_SHA256}")
