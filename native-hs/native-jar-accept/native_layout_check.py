#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""TEST ONLY: independent frozen NativeAssets/JarAsm packaging checks.

NativeAssets indexes native/<platform>/<file>; JarAsm stores those bytes at
NATIVE/<index-path>. The older jarhello fixture proposal uses a different
index spelling. Its protected manifest/entry/license checks remain reusable.
References: NativeAssets.ASSET_PREFIX/JAR_ASSET_PREFIX/ROLE_PROPERTY,
NativeAssetsCheck.fixtureJar and JarAsm.mapNativeTree (read-only).
"""
import hashlib
import io
import json
import re
import zipfile


def validate_native_archive(archive):
    def unique_object(pairs):
        result = {}
        for key, value in pairs:
            assert key not in result, ("duplicate native-index key", key)
            result[key] = value
        return result

    names = archive.namelist()
    assert len(names) == len(set(names)), "duplicate ZIP entry"
    doc = json.loads(archive.read("META-INF/ghcjvm/native.json").decode("utf-8"),
                     object_pairs_hook=unique_object)
    assert isinstance(doc, dict) and set(doc) == {"schema", "assets"}
    assert type(doc["schema"]) is int and doc["schema"] == 1
    assert isinstance(doc["assets"], list) and doc["assets"]
    roles = set()
    for asset in doc["assets"]:
        assert isinstance(asset, dict) and set(asset) == {"path", "sha256", "role"}
        path, digest, role = (asset[key] for key in ("path", "sha256", "role"))
        assert all(isinstance(value, str) for value in (path, digest, role))
        match = re.fullmatch(r"native/(darwin64|linux-x86_64|linux-aarch64)/([A-Za-z0-9._-]+)", path)
        assert match and ".." not in match[2] and match[2] != ".", ("unsafe native path", path)
        assert role == "signal", ("unbound native role", role)
        key = (match[1], role)
        assert key not in roles, ("duplicate native role", key)
        roles.add(key)
        assert re.fullmatch(r"[0-9a-f]{64}", digest)
        payload = archive.read("NATIVE/" + path)
        assert payload and hashlib.sha256(payload).hexdigest() == digest, path
    assert ("darwin64", "signal") in roles, "no asset for this qualified Darwin profile"


def check_native_contract():
    """Closed positive/refusal fixtures; no child or product mutation."""
    path = "native/darwin64/libfixture.dylib"
    payload = b"closed independent native asset fixture\x00\xff"
    row = dict(path=path, sha256=hashlib.sha256(payload).hexdigest(), role="signal")

    def run(rows, entries):
        memory = io.BytesIO()
        with zipfile.ZipFile(memory, "w") as archive:
            archive.writestr("META-INF/ghcjvm/native.json", json.dumps(dict(schema=1, assets=rows)))
            for name, value in entries:
                archive.writestr(name, value)
        with zipfile.ZipFile(memory) as archive:
            validate_native_archive(archive)

    entries = [("NATIVE/" + path, payload)]
    run([row], entries)
    negative = [
        ("wrong-prefix", [dict(row, path="NATIVE/" + path)], entries),
        ("missing-asset", [row], []),
        ("wrong-hash", [row], [("NATIVE/" + path, payload + b"corrupt")]),
        ("traversal", [dict(row, path="native/darwin64/../escape")], entries),
        ("duplicate-role", [row, dict(row, path="native/darwin64/other.dylib")],
         entries + [("NATIVE/native/darwin64/other.dylib", payload)]),
        ("unknown-role", [dict(row, role="unbound")], entries),
    ]
    for name, rows, assets in negative:
        try:
            run(rows, assets)
        except (AssertionError, KeyError):
            continue
        raise AssertionError("native contract fixture unexpectedly accepted: " + name)
    return 1 + len(negative)


if __name__ == "__main__":
    print("PASS native packaging contract", check_native_contract(), "closed fixtures")
