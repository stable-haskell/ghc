#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Linux -optl-lcrypto / CAS_CRYPTO_LD linking & no-in-tree binary guard.

Regression: Makefile targets linking MstgCasHasher/PkgCasHash (42 targets such as
check-wasmgc-phase2) and 16 foundation triad Haskell probes previously omitted
$(CAS_CRYPTO_LD) / -optl-lcrypto (failing on x86_64-linux-9 with 'undefined reference
to SHA256'), and test_hs_jstg_audit_triad omitted '-o', writing executables in-tree.
"""

from __future__ import annotations

import pathlib
import re
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]


def _transitive_cas_files() -> list[str]:
    cas_mods = {"MstgCasHasher", "PkgCasHash"}
    mods: dict[str, tuple[str, list[str]]] = {}
    for p in (ROOT / "native-hs").rglob("*.hs"):
        txt = p.read_text(errors="ignore")
        m = re.search(r"^\s*module\s+([A-Za-z0-9_.]+)", txt, re.M)
        mod = m.group(1) if m else str(p.relative_to(ROOT))
        imps = re.findall(r"^\s*import\s+(?:qualified\s+)?([A-Za-z0-9_.]+)", txt, re.M)
        mods[str(p.relative_to(ROOT))] = (mod, imps)
    changed = True
    while changed:
        changed = False
        for _, (mod, imps) in mods.items():
            if mod != "Main" and mod not in cas_mods and any(i in cas_mods for i in imps):
                cas_mods.add(mod)
                changed = True
    return sorted(
        fp
        for fp, (mod, imps) in mods.items()
        if (mod != "Main" and mod in cas_mods) or any(i in cas_mods for i in imps)
    )


def find_makefile_missing_cas_crypto_ld(makefile_text: str, cas_files: list[str]) -> list[str]:
    """Return Makefile targets invoking PINNED_GHC --make on CAS files without $(CAS_CRYPTO_LD)."""
    cur: str | None = None
    block: list[str] = []
    missing: list[str] = []

    def _flush() -> None:
        if cur and block:
            btxt = "\n".join(block)
            if "PINNED_GHC" in btxt and "--make" in btxt and "CAS_CRYPTO_LD" not in btxt:
                if any(f in btxt for f in cas_files):
                    missing.append(cur)

    for line in makefile_text.splitlines():
        tm = re.match(r"^([A-Za-z0-9_.-]+):(?:\s|$)", line)
        if tm and not line.startswith("\t"):
            _flush()
            cur = tm.group(1)
            block = [line]
        elif cur:
            block.append(line)
    _flush()
    return missing


class LinuxLcryptoMakefileTriad(unittest.TestCase):
    def test_regression_makefile_all_cas_targets_pass_cas_crypto_ld(self) -> None:
        cas_files = _transitive_cas_files()
        self.assertIn("native-hs/jstg/MstgCasHasher.hs", cas_files)
        missing = find_makefile_missing_cas_crypto_ld(
            (ROOT / "Makefile").read_text(encoding="utf-8"), cas_files
        )
        self.assertEqual(missing, [], f"Makefile targets missing CAS_CRYPTO_LD: {missing}")

    def test_positive_foundation_cas_triads_include_lcrypto_on_linux(self) -> None:
        triads = [
            "tests/foundation/test_hs_declscc_pkgcas_audit_triad.py",
            "tests/foundation/test_hs_jstg_audit_triad.py",
            "tests/foundation/test_image_writer_codesign_triad.py",
            "tests/foundation/test_image_writer_unwind_buildid_triad.py",
            "tests/foundation/test_image_writer_pe_chained_triad.py",
            "tests/foundation/test_image_writer_elf_relr_triad.py",
            "tests/foundation/test_image_writer_universal_triad.py",
            "tests/foundation/test_image_writer_dwarf_debug_triad.py",
            "tests/foundation/test_image_writers_audit_triad.py",
            "tests/foundation/test_pkg_cas_phase_hook_triad.py",
            "tests/foundation/test_pkgcas_declscc_deep_audit_triad.py",
            "tests/foundation/test_pkgcas_invcomp008_fingerprint_triad.py",
            "tests/foundation/test_unified_w175_jstg_triad.py",
            "tests/foundation/test_unified_w179_jstg_linear_triad.py",
            "tests/foundation/test_unified_w179_jstg_strict_triad.py",
            "tests/foundation/test_x86_64_ncg_triad.py",
        ]
        for rel in triads:
            txt = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn("-optl-lcrypto", txt, f"{rel} missing -optl-lcrypto")
            self.assertIn("sys.platform.startswith", txt, f"{rel} missing Linux platform guard")
        jstg_audit = (ROOT / "tests/foundation/test_hs_jstg_audit_triad.py").read_text(encoding="utf-8")
        self.assertIn('"-o", str(Path(objdir) / target.stem)', jstg_audit)

    def test_negative_missing_cas_crypto_ld_and_nested_nix_are_detected(self) -> None:
        cas_files = ["native-hs/wasmgc/WasmGcBenchMain.hs"]
        bad_mk = (
            "check-broken-cas:\n"
            "\t\"$(PINNED_GHC)\" --make -O1 \\\n"
            "\t  native-hs/wasmgc/WasmGcBenchMain.hs \\\n"
            "\t  -o bin/broken\n"
        )
        self.assertEqual(find_makefile_missing_cas_crypto_ld(bad_mk, cas_files), ["check-broken-cas"])
        lint_txt = (ROOT / "tests/foundation/test_mb_w194_mstg_opt_lint_triad.py").read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc")', lint_txt)


if __name__ == "__main__":
    unittest.main()
