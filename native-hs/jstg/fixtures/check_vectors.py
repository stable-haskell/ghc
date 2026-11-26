# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Independent strict UTF-8 oracle for the fixed literal corpus; TEST ONLY."""
import ast
import csv
from pathlib import Path
import re


directory = Path(__file__).resolve().parent
rows = list(csv.DictReader((directory / "vectors.tsv").open(), delimiter="\t"))
source = (directory.parent / "BoundedInputCheck.hs").read_text()
literal_rows = []
for match in re.finditer(r'Vector "([^"]+)" (\d+) (\[[^]]*\]) (.+)$', source, re.M):
    label, cap, octets, expected = match.groups()
    data = bytes(ast.literal_eval(octets))
    if expected.startswith("(Accept "):
        kind = "Accept"
        points = ast.literal_eval(expected[len("(Accept "):-1])
    elif expected.startswith("(TooLarge "):
        kind = "TooLarge"
        assert int(expected[len("(TooLarge "):-1]) == int(cap) + 1
        points = []
    else:
        assert expected == "BadUtf8"
        kind, points = "BadUtf8", []
    literal_rows.append(dict(label=label, cap=cap, hex=data.hex(), expected=kind,
                             codepoints=",".join(map(str, points))))
assert rows == literal_rows, "TSV and compiled literal expectations diverged"
counts = {}
for row in rows:
    data = bytes.fromhex(row["hex"])
    cap = int(row["cap"])
    if len(data) > cap:
        verdict = "TooLarge"
    else:
        try:
            text = data.decode("utf-8", errors="strict")
        except UnicodeDecodeError:
            verdict = "BadUtf8"
        else:
            verdict = "Accept"
            assert ",".join(str(ord(c)) for c in text) == row["codepoints"], row["label"]
    assert verdict == row["expected"], row["label"]
    counts[verdict] = counts.get(verdict, 0) + 1
print("PASS independent Python strict UTF-8", len(rows), counts)
