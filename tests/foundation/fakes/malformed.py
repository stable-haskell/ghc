#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
import os
from pathlib import Path

Path(os.environ["GHC_JVM_AGENT_REPORT"]).write_text("{not json", encoding="utf-8")
