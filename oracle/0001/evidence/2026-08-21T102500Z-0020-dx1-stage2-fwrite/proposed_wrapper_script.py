#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Proposed DX1 wrapper_script only. Not the live recipe.

Keep E4 farm. Prepend fwrite after object-determinism on host GHC 9.14.
Never used by nix/native-ghc.nix until isolated review authorizes wiring.
Never inject CLI --ghc-options fwrite. Never strip_fwrite (leak must
fail closed on GHC 9.8.4).
"""
from __future__ import annotations

OBJDET = "-fobject-determinism"
FWRITE = "-fwrite-if-self-recomp-flags"
NONCE_NEEDLE = "/nix/var/nix/builds/"


def contains_sandbox_nonce(text: str) -> bool:
    return NONCE_NEEDLE in text


def wrapper_script(real_ghc: str) -> str:
    if contains_sandbox_nonce(real_ghc):
        raise ValueError("wrapper_script: real_ghc still contains sandbox nonce")
    return (
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{real_ghc}" {OBJDET} {FWRITE} "$@"\n'
    )
