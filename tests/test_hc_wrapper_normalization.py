#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Focused checks for stock-testsuite HC wrapper adapter normalizations.

No Nix store, frontend, batch driver, network, or ``.build`` tree is
touched: the exercised helpers are pure argument/stderr filters.
"""

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent / "scripts"))

from ghc_testsuite_hc_wrapper import (  # noqa: E402
    clean_frontend_stderr,
    parse_invocation,
)


class WrapperNormalization(unittest.TestCase):
    def test_fhpc_is_forwarded_never_silently_stripped(self):
        # ADR 0010 s1 + T19667: `-fhpc` must reach `ghc-jvm-frontend`,
        # which refuses it loudly. Silently compiling without the
        # requested instrumentation is forbidden.
        inv = parse_invocation(["-O0", "-fhpc", "Main.hs", "-o", "prog"])
        self.assertIn("-fhpc", inv.forward)
        self.assertIn("Main.hs", inv.sources)

    def test_other_flags_still_forwarded(self):
        inv = parse_invocation(["-O2", "-fno-warn-orphans", "Main.hs"])
        self.assertIn("-O2", inv.forward)
        self.assertIn("-fno-warn-orphans", inv.forward)

    def test_hook_line_stripped_diagnostics_untouched(self):
        hook = "ghc-jvm-frontend: wrote 2 documents: Main Util\n"
        warn = (
            "T3731.hs:4:15: warning: [GHC-53692]\n"
            "    -XOverlappingInstances is deprecated"
        )
        self.assertEqual(clean_frontend_stderr(hook + warn), warn)

    def test_repeated_legitimate_errors_preserved_byte_for_byte(self):
        # polykinds/T22743.stderr carries two identical GHC-52083 error
        # blocks; the wrapper must never merge them (INV-TEST-003). The
        # T3731 duplicate was fixed at its source (probe depanal
        # silenced in ghc-jvm-frontend), not here.
        block = (
            "T22743.hs:10:1: error: [GHC-52083]\n"
            "    The binder 'x'\n"
            "    cannot be assigned a fixed runtime representation.\n"
        )
        doubled = "\n" + block + "\n" + block
        self.assertEqual(clean_frontend_stderr(doubled), doubled)


if __name__ == "__main__":
    unittest.main()
