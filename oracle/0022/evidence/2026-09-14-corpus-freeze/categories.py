#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Does each positive corpus program exercise its category at each level?"""
import json
import os
import sys


def walk(x, out):
    if isinstance(x, dict):
        e = x.get("e")
        if e == "let-no-escape":
            out["join"] += 1
        if e == "case" and x.get("alt_type", {}).get("t") == "multi":
            out["multi_case"] += 1
        if e == "con":
            out["con_app"] += 1
        if e == "app":
            out["apps"].append(x["fun"])
        for v in x.values():
            walk(v, out)
    elif isinstance(x, list):
        for v in x:
            walk(v, out)


def summary(docs):
    rows = []
    for name, d in sorted(docs.items()):
        for item in d["bindings"]:
            if item["kind"] != "bind":
                continue
            for b in item["binds"]:
                bid = b["binder"]["id"]
                out = {"join": 0, "multi_case": 0, "con_app": 0, "apps": []}
                walk(b["rhs"], out)
                calls = [a for a in out["apps"] if "module" in a]
                self_calls = sum(1 for a in calls if a == bid)
                other = sorted({(a["module"], a["name"]) for a in calls if a != bid})
                unboxed_con = False
                rows.append(
                    f"  {name}.{bid['name']}{'#'+str(bid['ord']) if 'ord' in bid else ''}"
                    f" rec={item['rec']} joins={out['join']} multi_cases={out['multi_case']}"
                    f" con_apps={out['con_app']} self_calls={self_calls} calls={other}")
    return rows


root = sys.argv[1]
for pid in sorted(os.listdir(root)):
    if not pid.startswith("S"):
        continue
    for opt in ("-O0", "-O1"):
        d = os.path.join(root, pid, opt, "jstg")
        docs = {json.load(open(os.path.join(d, f)))["module"]["name"]: json.load(open(os.path.join(d, f)))
                for f in sorted(os.listdir(d))}
        print(f"{pid} {opt}")
        for r in summary(docs):
            if "$tr" in r or "$tc" in r or "$krep" in r:
                continue
            print(r)
