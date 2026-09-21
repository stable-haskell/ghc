<!-- SPDX-License-Identifier: Apache-2.0 -->
# X10R-2 control mutation (operands → 5 → RED)

Proven on tip after X10R-1 (saturation rule + regenerated table).

```bash
# From worktree root; restores table afterwards when using the scripted form.
python3 <<'PY'
import json, shutil, subprocess, sys
from pathlib import Path
table = Path("primops/generated/table.jsonl")
backup = Path("/tmp/w1.10-r3-table.jsonl.bak")
shutil.copy2(table, backup)
out, mutated = [], False
for line in table.read_text().splitlines():
    r = json.loads(line)
    if r["name"] == "maskAsyncExceptions#" and not mutated:
        r["operand_reps"] = ["X"] * 5
        mutated = True
    out.append(json.dumps(r, separators=(",", ":")))
table.write_text("\n".join(out) + "\n")
rc = subprocess.run([sys.executable, "scripts/check_primops.py", "--mapping-only"]).returncode
print("mutation rc", rc)  # expect 1
shutil.copy2(backup, table)
PY
```

Observed: `rc 1` with
`maskAsyncExceptions#: table+rule=(6, 2) (type=(5, 1)) Primops.java=(2, 2)`.
After restore: `rc 0`.
