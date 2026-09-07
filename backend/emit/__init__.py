# SPDX-License-Identifier: Apache-2.0
"""Goal 0004 step 4: Block → classfile via the JDK 25 Class-File API."""
from __future__ import annotations

from emit.emit import classfile_dir, compile_skeleton, emit_block, inspect_clinit

__all__ = (
    "classfile_dir",
    "compile_skeleton",
    "emit_block",
    "inspect_clinit",
)
