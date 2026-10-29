# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed Python-assets independence, not global Python exec/read exclusion.

Under an admitted controller, select NativeWithoutPythonAssets.test_fresh_source.
The owned installation copy has no recorded Python driver/package/helpers. A
fresh source must compile with that copy's native CLI/resources and its copied
JAR must run twice. Global Python installations remain available; this is NOT
the stronger test_native_no_python_pipeline exclusion claim. No Goal29 closure.
Prune and boot-validator paths are staged in their own lanes
(prune-transport, boot-java hello, boot-validator read-only), not here.
The existing native helper supplies all child supervision and JAR sandboxes.
The caller must budget the declared prefix snapshot as input, not raw output.

Selectors (distinct, exactly one per leased run):

* legacy ``GHC_JVM_PYTHON_ASSETS_FIXTURE``: the recorded original prefix must
  still carry the legacy Python driver/package/config assets; preparation
  copies the prefix and removes a nonempty set (provenance mode retained).
* native-only ``GHC_JVM_NATIVE_ONLY_FIXTURE``: the recorded original prefix
  must already omit every legacy Python asset (absent mode); preparation
  copies the prefix and removes nothing.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shutil
import stat
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]
SOURCE = '-- SPDX-License-Identifier: Apache-2.0\nmodule Main where\nmain :: IO ()\nmain = putStrLn "No Python in compiler child"\n'
EXPECTED = b"No Python in compiler child\n"
# RESOURCE-BUDGETS reproduction-bundle soft bound; no disk/capture cap increase.
COPY_MAX_BYTES = 1024 ** 3
COPY_MAX_NODES = 65536


def _sha(path: Path) -> str:
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def _real(path: Path) -> None:
    if not path.is_absolute() or path.resolve(strict=True) != path:
        raise ValueError(f"unsafe alias: {path}")


def _native(path: Path) -> None:
    with path.open("rb") as stream:
        if stream.read(4) not in (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"):
            raise ValueError("installed command is not native")
    if not os.access(path, os.X_OK):
        raise ValueError("installed native command is not executable")


def _contains(path: Path, needle: bytes) -> bool:
    with path.open("rb") as stream:
        tail = b""
        while chunk := stream.read(65536):
            if needle in tail + chunk:
                return True
            tail = (tail + chunk)[-len(needle):]
    return False


def _inventory(root: Path, max_bytes: int) -> dict[str, tuple[int, str]]:
    """No symlink traversal, hardlink creation, special files or unbounded copy."""
    _real(root)
    todo, files, nodes, total = [root], {}, 0, 0
    while todo:
        directory = todo.pop()
        _real(directory)
        for path in sorted(directory.iterdir()):
            nodes += 1
            info = path.lstat()
            if nodes > COPY_MAX_NODES or stat.S_ISLNK(info.st_mode):
                raise ValueError(f"unsafe alias or excessive prefix nodes: {path}")
            _real(path)
            if stat.S_ISDIR(info.st_mode):
                todo.append(path)
            elif stat.S_ISREG(info.st_mode):
                total += info.st_size
                if total > max_bytes:
                    raise ValueError("prefix exceeds declared copy byte bound")
                before = (info.st_dev, info.st_ino, info.st_size, info.st_mtime_ns)
                digest = _sha(path)
                after = path.lstat()
                if before != (after.st_dev, after.st_ino, after.st_size, after.st_mtime_ns):
                    raise ValueError(f"prefix changed during inventory: {path}")
                files[str(path.relative_to(root))] = (info.st_size, digest)
            else:
                raise ValueError(f"nonregular prefix input: {path}")
    return files


def copy_without_python_assets(source: Path, dest: Path, cli_relative: Path,
                               *, max_bytes: int = COPY_MAX_BYTES) -> dict:
    """Copy regular bytes into an owned absent root; mutate only that copy.

    Keep receipts/index intact. Relocate the copied supervisor record, the one
    installed tool record that can name this prefix. Refuse other old-prefix
    route references rather than quietly running an original helper/resource.
    """
    if type(max_bytes) is not int or max_bytes < 1:
        raise ValueError("invalid copy bound")
    source, dest = Path(source), Path(dest)
    _real(source)
    _real(dest.parent)
    parent = dest.parent.stat()
    if parent.st_uid != os.getuid() or stat.S_IMODE(parent.st_mode) != 0o700:
        raise ValueError("destination parent must be owned mode 0700")
    if dest.exists() or dest.is_symlink() or dest == source or source in dest.parents:
        raise ValueError("destination must be absent and outside original prefix")
    if cli_relative.is_absolute() or ".." in cli_relative.parts:
        raise ValueError("invalid installed command relative path")
    before = _inventory(source, max_bytes)
    lib = Path("libexec/ghc-jvm")
    required = {str(lib / "ghc_jvm.py"), str(lib / "validator-pythonpath.txt")}
    package = str(lib / "jstg2") + "/"
    if not required <= before.keys() or not any(p.startswith(package) and p.endswith(".py") for p in before):
        raise ValueError("recorded Python driver/package/config assets are missing")
    receipt = Path("share/ghc-jvm/validation-receipt.json")
    index = Path("share/ghc-jvm/bootlib.index.json")
    parsed = json.loads((source / receipt).read_text(encoding="utf-8"))
    if type(parsed.get("schema")) is not int or parsed["schema"] != 1 or parsed.get("index_sha256") != before[str(index)][1]:
        raise ValueError("validation receipt does not bind the original index")
    docs = json.loads((source / index).read_text(encoding="utf-8"))["docs"]
    if not docs:
        raise ValueError("empty boot document index")
    for row in docs:
        path = Path(row["path"])
        if path.is_absolute() or ".." in path.parts:
            raise ValueError("boot index must select copied relative resources")
        relative = str(index.parent / path)
        if relative not in before or before[relative][1] != row["sha256"]:
            raise ValueError("boot document does not match copied-resource binding")
    cli_key = str(cli_relative)
    _native(source / cli_relative)
    original_supervisor = source / lib / "supervisor-path.txt"
    old_tool = Path(original_supervisor.read_text(encoding="utf-8").strip())
    if not old_tool.is_relative_to(source) or str(old_tool.relative_to(source)) not in before:
        raise ValueError("supervisor must name a copied installed native tool")
    _native(old_tool)
    shutil.copytree(source, dest, symlinks=True)
    dest.chmod(0o700)
    copied = _inventory(dest, max_bytes)
    if copied != before:
        raise ValueError("copied installation bytes differ")
    for relative in before:
        a, b = (source / relative).stat(), (dest / relative).stat()
        if (a.st_dev, a.st_ino) == (b.st_dev, b.st_ino) or b.st_nlink != 1:
            raise ValueError("copy shares a mutable file inode")
    supervisor = dest / lib / "supervisor-path.txt"
    relocations = {}
    if old_tool.is_relative_to(source):
        relative = old_tool.relative_to(source)
        if str(relative) not in before:
            raise ValueError("supervisor record does not name a copied file")
        mode = stat.S_IMODE(supervisor.stat().st_mode)
        supervisor.chmod(mode | 0o200)
        supervisor.write_text(str(dest / relative) + "\n", encoding="utf-8")
        supervisor.chmod(mode)
        relocations[str(lib / "supervisor-path.txt")] = {"from": str(old_tool), "to": str(dest / relative)}
    removed = {p: value for p, value in before.items()
               if p.startswith(package) or (Path(p).parent == lib and p.endswith(".py"))
               or p == str(lib / "validator-pythonpath.txt")}
    if not removed:
        raise ValueError("legacy mode requires a nonempty Python-asset removal set")
    # Every candidate was a regular file with real owned-copy parents. Never
    # recurse through/delete a symlink or the original installation.
    for relative in removed:
        path = dest / relative
        _real(path)
        path.unlink()
    package_root = dest / lib / "jstg2"
    for directory, dirs, files in os.walk(package_root, topdown=False, followlinks=False):
        if files:
            raise ValueError("unexpected package payload survived removal")
        Path(directory).rmdir()
    after = _inventory(dest, max_bytes)
    for relative in after:
        path = dest / relative
        if path.suffix in (".txt", ".conf", ".json") or path.name == "settings":
            if _contains(path, str(source).encode()):
                raise ValueError(f"copied configuration still names original prefix: {relative}")
    if before != _inventory(source, max_bytes):
        raise ValueError("original prefix changed")
    if after[cli_key] != before[cli_key] or after[str(receipt)] != before[str(receipt)] or after[str(index)] != before[str(index)]:
        raise ValueError("native command, receipt or index changed")
    return {"original": str(source), "copy": str(dest), "before": before,
            "after": after, "removed": removed, "relocations": relocations,
            "copy_bytes": sum(v[0] for v in before.values())}


def _helpers():
    spec = importlib.util.spec_from_file_location("basics_without_python_assets", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def prepare_fixture(source: Path, dest: Path, cli_relative: Path, record: Path) -> None:
    """Controller preparation only: bind copied CLI/record before admission.

    No running lease/environment is changed by the helper or the E2E.
    """
    _real(record.parent)
    if record.exists() or record.is_symlink() or source in record.parents or dest in record.parents:
        raise ValueError("fixture record must be absent and outside both prefixes")
    if record.parent.stat().st_uid != os.getuid() or stat.S_IMODE(record.parent.stat().st_mode) != 0o700:
        raise ValueError("fixture record parent must be owned mode 0700")
    snapshot = copy_without_python_assets(source, dest, cli_relative)
    snapshot["cli_relative"] = str(cli_relative)
    data = (json.dumps(snapshot, sort_keys=True) + "\n").encode("utf-8")
    if len(data) > 1048576:
        raise ValueError("fixture record exceeds 1 MiB")
    fd = os.open(record, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o400)
    with os.fdopen(fd, "wb") as stream:
        stream.write(data)


def verify_fixture(record: Path, cli: Path) -> dict:
    _real(record)
    if not record.is_file() or record.stat().st_size > 1048576:
        raise ValueError("fixture record must be a bounded regular file")
    snapshot = json.loads(record.read_text(encoding="utf-8"))
    if set(snapshot) != {"original", "copy", "before", "after", "removed", "relocations", "copy_bytes", "cli_relative"}:
        raise ValueError("unexpected fixture record fields")
    source, dest = Path(snapshot["original"]), Path(snapshot["copy"])
    _real(source)
    _real(dest)
    relative = Path(snapshot["cli_relative"])
    if relative.is_absolute() or ".." in relative.parts or cli != dest / relative or cli == source / relative:
        raise ValueError("leased CLI must name this prepared copy")
    before, after = _inventory(source, COPY_MAX_BYTES), _inventory(dest, COPY_MAX_BYTES)
    if before != {k: tuple(v) for k, v in snapshot["before"].items()} or after != {k: tuple(v) for k, v in snapshot["after"].items()}:
        raise ValueError("prepared fixture bytes changed")
    lib = Path("libexec/ghc-jvm")
    package = str(lib / "jstg2") + "/"
    required = {str(lib / "ghc_jvm.py"), str(lib / "validator-pythonpath.txt")}
    if not required <= before.keys() or not any(p.startswith(package) and p.endswith(".py") for p in before):
        raise ValueError("original recorded Python assets are missing")
    expected_removed = {p: value for p, value in before.items()
                        if p.startswith(package) or (Path(p).parent == lib and p.endswith(".py"))
                        or p == str(lib / "validator-pythonpath.txt")}
    if {k: tuple(v) for k, v in snapshot["removed"].items()} != expected_removed or set(after) != set(before) - set(expected_removed):
        raise ValueError("recorded Python removal set or remaining files differ")
    supervisor_key = str(lib / "supervisor-path.txt")
    old_tool = Path((source / supervisor_key).read_text(encoding="utf-8").strip())
    if not old_tool.is_relative_to(source) or str(old_tool.relative_to(source)) not in before:
        raise ValueError("supervisor must name a copied installed native tool")
    new_tool = dest / old_tool.relative_to(source)
    expected_relocations = {supervisor_key: {"from": str(old_tool), "to": str(new_tool)}}
    if snapshot["relocations"] != expected_relocations or (dest / supervisor_key).read_bytes() != (str(new_tool) + "\n").encode():
        raise ValueError("unexpected supervisor relocation")
    if any(value != before[p] for p, value in after.items() if p != supervisor_key):
        raise ValueError("non-supervisor copied bytes changed")
    if type(snapshot["copy_bytes"]) is not int or snapshot["copy_bytes"] != sum(v[0] for v in before.values()):
        raise ValueError("incorrect declared copy size")
    receipt = json.loads((source / "share/ghc-jvm/validation-receipt.json").read_text(encoding="utf-8"))
    index_key = "share/ghc-jvm/bootlib.index.json"
    if type(receipt.get("schema")) is not int or receipt["schema"] != 1 or receipt.get("index_sha256") != before[index_key][1]:
        raise ValueError("original validation receipt/index binding differs")
    docs = json.loads((source / index_key).read_text(encoding="utf-8"))["docs"]
    if not docs:
        raise ValueError("empty boot document index")
    for row in docs:
        path = Path(row["path"])
        if path.is_absolute() or ".." in path.parts:
            raise ValueError("boot index must select copied relative resources")
        key = str(Path(index_key).parent / path)
        if key not in after or after[key][1] != row["sha256"]:
            raise ValueError("boot document does not match copied-resource binding")
    _native(cli)
    _native(new_tool)
    for p in after:
        path = dest / p
        if (path.suffix in (".txt", ".conf", ".json") or path.name == "settings") and _contains(path, str(source).encode()):
            raise ValueError("copied configuration names original prefix")
    if before[str(relative)] != after[str(relative)]:
        raise ValueError("copied native CLI bytes differ")
    return snapshot


NATIVE_ONLY_FIXTURE_ENV = "GHC_JVM_NATIVE_ONLY_FIXTURE"
LEGACY_FIXTURE_ENV = "GHC_JVM_PYTHON_ASSETS_FIXTURE"


def _legacy_python_asset_keys(keys) -> set:
    """Relative keys that count as legacy Python assets (absent-mode selector)."""
    lib = Path("libexec/ghc-jvm")
    package = str(lib / "jstg2") + "/"
    return {p for p in keys
            if p.startswith(package) or (Path(p).parent == lib and p.endswith(".py"))
            or p == str(lib / "validator-pythonpath.txt")}


def require_native_only_prefix(before: dict) -> None:
    """Distinct native-only installation selector: legacy assets must be ABSENT."""
    present = _legacy_python_asset_keys(before.keys())
    if present:
        raise ValueError(f"legacy Python assets present: {sorted(present)}")


def _native_only_supervisor(source: Path, declared: Path,
                            inventory: dict[str, tuple[int, str]]) -> tuple[Path, Path]:
    """Resolve the recorded owned supervisor and bind its canonical copy key.

    On macOS, an install below /private/tmp can record the equivalent /tmp
    spelling. Resolve that owned path before the containment and inventory
    checks; external Nix tools remain external and are not rewritten.
    """
    if not declared.is_absolute():
        raise ValueError("supervisor must name a copied installed native tool")
    try:
        target = declared.resolve(strict=True)
        relative = target.relative_to(source)
    except (OSError, RuntimeError, ValueError) as exc:
        raise ValueError("supervisor must name a copied installed native tool") from exc
    key = str(relative)
    if key not in inventory or not stat.S_ISREG(target.lstat().st_mode):
        raise ValueError("supervisor must name a copied installed native tool")
    return target, relative


def copy_native_only(source: Path, dest: Path, cli_relative: Path,
                     *, max_bytes: int = COPY_MAX_BYTES) -> dict:
    """Copy a native-only prefix that already omits legacy Python assets.

    Same provenance/copy/config/supervisor guarantees as the legacy
    copy_without_python_assets mode, except the legacy asset set must be
    absent up front and nothing is removed (removed == {}).
    """
    if type(max_bytes) is not int or max_bytes < 1:
        raise ValueError("invalid copy bound")
    source, dest = Path(source), Path(dest)
    _real(source)
    _real(dest.parent)
    parent = dest.parent.stat()
    if parent.st_uid != os.getuid() or stat.S_IMODE(parent.st_mode) != 0o700:
        raise ValueError("destination parent must be owned mode 0700")
    if dest.exists() or dest.is_symlink() or dest == source or source in dest.parents:
        raise ValueError("destination must be absent and outside original prefix")
    if cli_relative.is_absolute() or ".." in cli_relative.parts:
        raise ValueError("invalid installed command relative path")
    before = _inventory(source, max_bytes)
    require_native_only_prefix(before)
    lib = Path("libexec/ghc-jvm")
    receipt = Path("share/ghc-jvm/validation-receipt.json")
    index = Path("share/ghc-jvm/bootlib.index.json")
    parsed = json.loads((source / receipt).read_text(encoding="utf-8"))
    if type(parsed.get("schema")) is not int or parsed["schema"] != 1 or parsed.get("index_sha256") != before[str(index)][1]:
        raise ValueError("validation receipt does not bind the original index")
    docs = json.loads((source / index).read_text(encoding="utf-8"))["docs"]
    if not docs:
        raise ValueError("empty boot document index")
    for row in docs:
        path = Path(row["path"])
        if path.is_absolute() or ".." in path.parts:
            raise ValueError("boot index must select copied relative resources")
        relative = str(index.parent / path)
        if relative not in before or before[relative][1] != row["sha256"]:
            raise ValueError("boot document does not match copied-resource binding")
    cli_key = str(cli_relative)
    _native(source / cli_relative)
    original_supervisor = source / lib / "supervisor-path.txt"
    declared_supervisor = Path(original_supervisor.read_text(encoding="utf-8").strip())
    old_tool, supervisor_relative = _native_only_supervisor(source, declared_supervisor, before)
    _native(old_tool)
    shutil.copytree(source, dest, symlinks=True)
    dest.chmod(0o700)
    copied = _inventory(dest, max_bytes)
    if copied != before:
        raise ValueError("copied installation bytes differ")
    for file_relative in before:
        a, b = (source / file_relative).stat(), (dest / file_relative).stat()
        if (a.st_dev, a.st_ino) == (b.st_dev, b.st_ino) or b.st_nlink != 1:
            raise ValueError("copy shares a mutable file inode")
    supervisor = dest / lib / "supervisor-path.txt"
    relocations = {}
    mode = stat.S_IMODE(supervisor.stat().st_mode)
    supervisor.chmod(mode | 0o200)
    supervisor.write_text(str(dest / supervisor_relative) + "\n", encoding="utf-8")
    supervisor.chmod(mode)
    relocations[str(lib / "supervisor-path.txt")] = {
        "from": str(old_tool), "to": str(dest / supervisor_relative)}
    after = _inventory(dest, max_bytes)
    for relative in after:
        path = dest / relative
        if path.suffix in (".txt", ".conf", ".json") or path.name == "settings":
            if _contains(path, str(source).encode()):
                raise ValueError(f"copied configuration still names original prefix: {relative}")
    if before != _inventory(source, max_bytes):
        raise ValueError("original prefix changed")
    if after[cli_key] != before[cli_key] or after[str(receipt)] != before[str(receipt)] or after[str(index)] != before[str(index)]:
        raise ValueError("native command, receipt or index changed")
    return {"original": str(source), "copy": str(dest), "before": before,
            "after": after, "removed": {}, "relocations": relocations,
            "copy_bytes": sum(v[0] for v in before.values()), "mode": "native-only"}


def prepare_native_only_fixture(source: Path, dest: Path, cli_relative: Path, record: Path) -> None:
    """Controller preparation for the native-only (assets-absent) selector."""
    _real(record.parent)
    if record.exists() or record.is_symlink() or source in record.parents or dest in record.parents:
        raise ValueError("fixture record must be absent and outside both prefixes")
    if record.parent.stat().st_uid != os.getuid() or stat.S_IMODE(record.parent.stat().st_mode) != 0o700:
        raise ValueError("fixture record parent must be owned mode 0700")
    snapshot = copy_native_only(source, dest, cli_relative)
    snapshot["cli_relative"] = str(cli_relative)
    data = (json.dumps(snapshot, sort_keys=True) + "\n").encode("utf-8")
    if len(data) > 1048576:
        raise ValueError("fixture record exceeds 1 MiB")
    fd = os.open(record, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o400)
    with os.fdopen(fd, "wb") as stream:
        stream.write(data)


def verify_native_only_fixture(record: Path, cli: Path) -> dict:
    """Admission check for the native-only selector: assets stay absent."""
    _real(record)
    if not record.is_file() or record.stat().st_size > 1048576:
        raise ValueError("fixture record must be a bounded regular file")
    snapshot = json.loads(record.read_text(encoding="utf-8"))
    if set(snapshot) != {"original", "copy", "before", "after", "removed", "relocations", "copy_bytes", "cli_relative", "mode"}:
        raise ValueError("unexpected fixture record fields")
    if snapshot["mode"] != "native-only":
        raise ValueError("fixture record is not a native-only snapshot")
    if snapshot["removed"] != {}:
        raise ValueError("native-only snapshot must record an empty removal set")
    source, dest = Path(snapshot["original"]), Path(snapshot["copy"])
    _real(source)
    _real(dest)
    relative = Path(snapshot["cli_relative"])
    if relative.is_absolute() or ".." in relative.parts or cli != dest / relative or cli == source / relative:
        raise ValueError("leased CLI must name this prepared copy")
    before, after = _inventory(source, COPY_MAX_BYTES), _inventory(dest, COPY_MAX_BYTES)
    if before != {k: tuple(v) for k, v in snapshot["before"].items()} or after != {k: tuple(v) for k, v in snapshot["after"].items()}:
        raise ValueError("prepared fixture bytes changed")
    require_native_only_prefix(before)
    require_native_only_prefix(after)
    if set(after) != set(before):
        raise ValueError("native-only copy must retain every original file")
    lib = Path("libexec/ghc-jvm")
    supervisor_key = str(lib / "supervisor-path.txt")
    declared_supervisor = Path((source / supervisor_key).read_text(encoding="utf-8").strip())
    old_tool, relative = _native_only_supervisor(source, declared_supervisor, before)
    new_tool = dest / relative
    expected_relocations = {supervisor_key: {"from": str(old_tool), "to": str(new_tool)}}
    if snapshot["relocations"] != expected_relocations or (dest / supervisor_key).read_bytes() != (str(new_tool) + "\n").encode():
        raise ValueError("unexpected supervisor relocation")
    if any(value != before[p] for p, value in after.items() if p != supervisor_key):
        raise ValueError("non-supervisor copied bytes changed")
    if type(snapshot["copy_bytes"]) is not int or snapshot["copy_bytes"] != sum(v[0] for v in before.values()):
        raise ValueError("incorrect declared copy size")
    receipt = json.loads((source / "share/ghc-jvm/validation-receipt.json").read_text(encoding="utf-8"))
    index_key = "share/ghc-jvm/bootlib.index.json"
    if type(receipt.get("schema")) is not int or receipt["schema"] != 1 or receipt.get("index_sha256") != before[index_key][1]:
        raise ValueError("original validation receipt/index binding differs")
    docs = json.loads((source / index_key).read_text(encoding="utf-8"))["docs"]
    if not docs:
        raise ValueError("empty boot document index")
    for row in docs:
        path = Path(row["path"])
        if path.is_absolute() or ".." in path.parts:
            raise ValueError("boot index must select copied relative resources")
        key = str(Path(index_key).parent / path)
        if key not in after or after[key][1] != row["sha256"]:
            raise ValueError("boot document does not match copied-resource binding")
    _native(cli)
    _native(new_tool)
    for p in after:
        path = dest / p
        if (path.suffix in (".txt", ".conf", ".json") or path.name == "settings") and _contains(path, str(source).encode()):
            raise ValueError("copied configuration names original prefix")
    if before[str(relative)] != after[str(relative)]:
        raise ValueError("copied native CLI bytes differ")
    return snapshot


class NativeWithoutPythonAssets(unittest.TestCase):
    def test_fresh_source(self):
        if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
            self.skipTest("NOT ACCEPTANCE: admitted native controller required")
        raw_legacy = os.environ.get(LEGACY_FIXTURE_ENV, "")
        raw_native_only = os.environ.get(NATIVE_ONLY_FIXTURE_ENV, "")
        self.assertTrue(bool(raw_legacy) != bool(raw_native_only),
                        f"leased run requires exactly one of Root-bound {LEGACY_FIXTURE_ENV} or {NATIVE_ONLY_FIXTURE_ENV}")
        raw_record = raw_native_only or raw_legacy
        self.assertTrue(raw_record and Path(raw_record).is_absolute(), "leased run requires Root-bound fixture record")
        configured = os.environ.get("GHC_JVM_DEMO_CMD", "")
        self.assertTrue(configured and Path(configured).is_absolute(), "Root must bind the prepared copied native CLI before admission")
        record, cli = Path(raw_record), Path(configured)
        _real(record)
        _real(cli)
        use_native_only = bool(raw_native_only)
        snapshot = verify_native_only_fixture(record, cli) if use_native_only else verify_fixture(record, cli)
        basics = _helpers()
        pro = basics._prologue(self, "without-python-assets")
        self.assertEqual(pro.cli, cli)
        for key in ("GHC_JVM_HOME", "PYTHONPATH"):
            self.assertNotIn(key, pro.env)
        demo = basics.demo
        work = demo.fresh_work(self, "native-without-python-assets-source-")
        source = work / "Main.hs"
        source.write_text(SOURCE, encoding="utf-8")
        elsewhere = demo.fresh_work(self, "native-without-python-assets-run-")
        copied = elsewhere / "Main.jar"
        commands = {"compile": [str(pro.cli), "Main.hs"],
                    "run-1": [str(pro.java), "-jar", str(copied)], "run-2": [str(pro.java), "-jar", str(copied)]}
        files = basics._stable_files(pro)
        files.update({"test_without_python_assets": Path(__file__).resolve(), "prepared_fixture": record,
                      "original_native_cli": Path(snapshot["original"]) / snapshot["cli_relative"], "fresh_source": source})
        bindings = basics._record_inputs(self, pro.logdir, files=files, commands=commands)
        tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
        result = basics._compile(self, pro, "compile-without-python-assets", commands["compile"], work)
        demo.retain_build(pro.logdir, "compile-without-python-assets", source, work / "Main.jar")
        self.assertEqual(result.returncode, 0, f"fresh copied-prefix compile failed: {result.stderr!r}; {pro.logdir}")
        self.assertTrue((work / "Main.jar").is_file())
        self.assertEqual(sorted(p.name for p in work.iterdir()), ["Main.hs", "Main.jar"])
        self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
        self.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        for label in ("run-1", "run-2"):
            tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            run = basics._run_jar(self, pro, label, commands[label], elsewhere)
            self.assertEqual((run.returncode, run.stdout, run.stderr), (0, EXPECTED, b""))
            self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
            self.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
            self.assertEqual(list(elsewhere.iterdir()), [copied])
            self.assertFalse(any(Path(p).name.startswith(demo.NATIVE_DIR_STEM) for p in demo.snapshot_tree(pro.tmp)))
        recheck = verify_native_only_fixture(record, cli) if use_native_only else verify_fixture(record, cli)
        self.assertEqual(recheck, snapshot)
        basics._assert_file_bindings(self, bindings)


if __name__ == "__main__":
    unittest.main()
