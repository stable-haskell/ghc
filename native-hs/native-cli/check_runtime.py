#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""TEST ONLY: run copied native-SourceToJar products against native GHC.

Requires already built products/oracles. It NEVER builds a JAR or substitutes
JSTG. Uses the existing supervisor, sandbox profile and independent packaged
JAR layout checker, read-only. No network, ambient environment or JVM flags.
"""
from __future__ import annotations

import argparse
import dataclasses
import hashlib
import json
import re
import shutil
import subprocess
import sys
import time
import zipfile
from pathlib import Path

from native_layout_check import check_native_contract, validate_native_archive


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("repository", "java", "jdk", "hello", "changed", "preserved",
                 "native-hello", "native-changed", "jdk-bindings", "owned"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    repository = args.repository.resolve()
    sys.path.insert(0, str(repository / "scripts"))
    sys.path.insert(0, str(repository / "tests/e2e/fixtures/jarhello"))
    from agent_supervisor import ProcessCapSample, run_supervised
    from jvm_sandbox import native_inputs, profile
    from jar_builder import validate_entry_json, validate_manifest

    assert check_native_contract() == 7

    owned = args.owned.resolve()
    owned.mkdir()  # Never reuse an unowned pre-existing directory.
    # Reuse the already qualified relocated JDK unchanged; never copy a new
    # JDK or substitute a newly generated binding table for that qualification.
    bindings_raw = args.jdk_bindings.read_bytes()
    assert hashlib.sha256(bindings_raw).hexdigest() == "2c60f062c570036793e9e711ce87461f1bdf07d55615930e689de519646ddbae"
    jdk_bindings = json.loads(bindings_raw)
    # The established manifest binds 400 regular files and two header symlinks.
    # Preserve all 402 records; the qualified jdk_files count excludes symlinks.
    jdk_files = {name: value for name, value in jdk_bindings.items()
                 if set(value) == {"bytes", "mode", "sha256"}}
    jdk_links = {name: value for name, value in jdk_bindings.items()
                 if set(value) == {"symlink"}}
    assert len(jdk_files) == 400 and len(jdk_links) == 2
    assert set(jdk_bindings) == set(jdk_files) | set(jdk_links)

    def verify_jdk():
        jdk = args.jdk.resolve()
        assert {p.relative_to(jdk).as_posix() for p in jdk.rglob("*")
                if p.is_file() or p.is_symlink()} == set(jdk_bindings)
        for relative, binding in jdk_links.items():
            path = jdk / relative
            assert path.is_symlink()
            assert path.readlink().as_posix() == binding["symlink"]
        for relative, binding in jdk_files.items():
            path = jdk / relative
            assert path.is_file() and not path.is_symlink()
            assert path.stat().st_size == binding["bytes"]
            assert path.stat().st_mode & 0o777 == binding["mode"]
            assert hashlib.sha256(path.read_bytes()).hexdigest() == binding["sha256"]

    verify_jdk()
    inputs = owned / "copied jars only"
    inputs.mkdir()
    products = {}
    originals = {}
    for name in ("hello", "changed", "preserved"):
        source = getattr(args, name).resolve()
        originals[str(source)] = hashlib.sha256(source.read_bytes()).hexdigest()
        copied = inputs / (name + " standalone.jar")
        shutil.copyfile(source, copied)
        copied.chmod(0o444)
        assert hashlib.sha256(copied.read_bytes()).hexdigest() == originals[str(source)]
        with zipfile.ZipFile(copied) as archive:
            assert validate_manifest(archive.read("META-INF/MANIFEST.MF")) == [], name
            assert validate_entry_json(archive.read("META-INF/ghcjvm/entry.json")) == [], name
            assert any(path.startswith("META-INF/ghcjvm/licenses/")
                       for path in archive.namelist()), name
            validate_native_archive(archive)
        products[name] = copied
    assert originals[str(args.changed.resolve())] == originals[str(args.preserved.resolve())]
    assert originals[str(args.hello.resolve())] != originals[str(args.changed.resolve())]
    (owned / "product-bindings.json").write_text(json.dumps(originals, indent=2) + "\n")

    state = {"known": {}, "samples": 0, "peak_tree_rss_bytes": 0,
             "per_pid_peak": {}, "host": [], "last_host": 0.0,
             "swapping_samples": 0, "groups": []}
    samples = (owned / "rss-samples.jsonl").open("w")

    def rows():
        raw = subprocess.check_output(
            ["/bin/ps", "-ww", "-eo", "pid=,ppid=,pgid=,rss=,lstart=,command="],
            text=True, timeout=3)
        result = {}
        for line in raw.splitlines():
            fields = line.split(None, 9)
            if len(fields) == 10:
                pid, ppid, pgid, rss = map(int, fields[:4])
                result[pid] = dict(pid=pid, ppid=ppid, pgid=pgid,
                                   rss_bytes=rss * 1024,
                                   start=" ".join(fields[4:9]), command=fields[9])
        return result

    def identity(row):
        return str(row["pid"]) + "@" + row["start"]

    def select(table, client=None):
        ids = {pid for pid, row in table.items()
               if identity(row) in state["known"] or str(inputs) in row["command"]}
        if client in table:
            ids.add(client)
        while True:
            extra = {pid for pid, row in table.items() if row["ppid"] in ids}
            if extra <= ids:
                break
            ids |= extra
        values = [table[pid] for pid in ids]
        for row in values:
            state["known"][identity(row)] = row
        return values

    def host():
        now = time.monotonic()
        raw = subprocess.check_output(["/usr/bin/memory_pressure", "-Q"],
                                      text=True, timeout=3)
        match = re.search(r"System-wide memory free percentage:\s*(\d+)%", raw)
        assert match, raw
        vm = subprocess.check_output(["/usr/bin/vm_stat"], text=True, timeout=3)
        counters = {k: int(v) for k, v in re.findall(
            r"^(Swapins|Swapouts):\s*(\d+)\.", vm, re.M)}
        item = dict(monotonic=now, free_percent=int(match.group(1)), **counters)
        if state["host"]:
            previous = state["host"][-1]
            for key in counters:
                item[key + "_per_second"] = ((counters[key] - previous[key]) /
                                              (now - previous["monotonic"]))
            swapping = (item.get("Swapins_per_second", 0) > 0 and
                        item.get("Swapouts_per_second", 0) > 0)
            state["swapping_samples"] = state["swapping_samples"] + 1 if swapping else 0
        state["host"].append(item)
        state["last_host"] = now
        return item["free_percent"]

    results = []

    def run(name, command, expected, *, jdk=None, readable=()):
        assert host() > 20, "stop new work: host free <=20%"
        assert select(rows()) == [], "previous owned process remains"
        case = owned / name
        case.mkdir()
        work, cwd = case / "tmp", case / "unrelated cwd"
        work.mkdir()
        cwd.mkdir()
        home = work / "home"
        home.mkdir()
        executable = Path(command[0]).resolve()
        sb = case / "runtime.sb"
        # Exact deny-Nix rule from the qualified relocated-JDK profile.
        # Native GHC controls retain their declared Nix libiconv dependency.
        extra = ['(allow file-read* (literal "/dev/null"))']
        if jdk is not None:
            extra.append('(deny file-read* (subpath "/nix/store"))')
        sb.write_text(profile(work, executable, list(readable), jdk,
                              literals=(cwd,), extra=tuple(extra)))
        env = {"PATH": "/usr/bin:/bin", "LC_ALL": "C",
               "HOME": str(home), "TMPDIR": str(work)}
        argv = ["/bin/sh", "-c", 'ulimit -t 60; exec "$@" </dev/null', "sh",
                "/usr/bin/sandbox-exec", "-f", str(sb), *command]
        stdout, stderr = case / "stdout.bin", case / "stderr.bin"
        positions = {stdout: 0, stderr: 0}

        def tee():
            for path, stream in ((stdout, sys.stdout), (stderr, sys.stderr)):
                if path.exists():
                    with path.open("rb") as handle:
                        handle.seek(positions[path])
                        chunk = handle.read()
                        positions[path] = handle.tell()
                    if chunk:
                        stream.write(chunk.decode("utf-8", "backslashreplace"))
                        stream.flush()

        def observe(pid):
            try:
                tee()
                values = select(rows(), pid)
                rss = sum(row["rss_bytes"] for row in values)
                state["samples"] += 1
                state["peak_tree_rss_bytes"] = max(state["peak_tree_rss_bytes"], rss)
                for row in values:
                    key = str(row["pid"])
                    state["per_pid_peak"][key] = max(state["per_pid_peak"].get(key, 0), row["rss_bytes"])
                samples.write(json.dumps(dict(monotonic=time.monotonic(),
                    rss_bytes=rss, processes=values)) + "\n")
                samples.flush()
                stop = "rss-cap" if rss >= 4 * 1024**3 else None
                if time.monotonic() - state["last_host"] >= 1:
                    if host() <= 12:
                        stop = "host-memory-hard"
                    if state["swapping_samples"] >= 5:
                        stop = "sustained-bidirectional-swap"
                return ProcessCapSample(max(1, len(values)), stop)
            except Exception as error:
                state["sampling_error"] = repr(error)
                return ProcessCapSample(1, "rss-sampling-unknown")

        def started(pid):
            state["groups"].append(pid)
            print("START", name, "group", pid, flush=True)

        (case / "request.json").write_text(json.dumps(dict(
            argv=argv, cwd=str(cwd), env=env, expected_stdout_hex=expected.hex()), indent=2) + "\n")
        result = run_supervised(argv, cwd=cwd, env=env, stdout_path=stdout,
            stderr_path=stderr, wall_seconds=120, no_output_seconds=120,
            max_processes=24, max_log_bytes=33554432, poll_seconds=.1,
            cleanup_policy="client_pgid_only", process_cap_metric="complete_tree",
            process_cap_observer=observe, on_child_started=started)
        tee()
        data = dataclasses.asdict(result)
        (case / "result.json").write_text(json.dumps(data, indent=2, default=str) + "\n")
        results.append(dict(name=name, **data))
        # Save census/observer even when the result is RED; never discard the
        # evidence needed to diagnose a failed child or incomplete cleanup.
        (owned / "observer.json").write_text(json.dumps(state, indent=2) + "\n")
        remaining = select(rows())
        (case / "remaining.json").write_text(json.dumps(remaining, indent=2) + "\n")
        assert result.exit_code == 0 and result.stop_reason is None and result.group_cleanup_proven is True, (name, data)
        assert stdout.read_bytes() == expected and stderr.read_bytes() == b"", name
        assert not state.get("sampling_error"), state.get("sampling_error")
        assert remaining == [], (name, remaining)
        # Same narrow administrative exception as existing source-to-JAR tests.
        # All extracted ghcjvm-native-* assets and other unexpected data fail.
        residue = [p.relative_to(work).as_posix() for p in work.rglob("*")
                   if p != home and not p.relative_to(work).parts[0].startswith("hsperfdata_")]
        (case / "residue.json").write_text(json.dumps(dict(
            all_entries=sorted(p.relative_to(work).as_posix() for p in work.rglob("*")),
            unexpected=residue), indent=2) + "\n")
        assert residue == [], (name, residue)
        print("PASS", name, "bytes", len(expected), "seconds", result.wall_seconds, flush=True)
        return stdout.read_bytes()

    hello = run("native-hello", [str(args.native_hello.resolve()), "+RTS", "-M64m", "-RTS"],
                b"Hello JVM!\n", readable=native_inputs(args.native_hello))
    changed = run("native-changed", [str(args.native_changed.resolve()), "+RTS", "-M64m", "-RTS"],
                  b"Hello Again!\n", readable=native_inputs(args.native_changed))
    java, jdk = args.java.resolve(), args.jdk.resolve()
    assert java == (jdk / "bin/java").resolve(), "Java executable must bind the supplied pinned JDK"
    for name, key, expected in [("hello-first", "hello", hello),
                                ("hello-second", "hello", hello),
                                ("changed", "changed", changed),
                                ("preserved-after-failure", "preserved", changed)]:
        # Plain product argv: no classpath, properties, heap flags or aliases.
        run(name, [str(java), "-jar", str(products[key])], expected,
            jdk=jdk, readable=[products[key]])
    for source, digest in originals.items():
        assert hashlib.sha256(Path(source).read_bytes()).hexdigest() == digest
    for name, copied in products.items():
        assert hashlib.sha256(copied.read_bytes()).hexdigest() == originals[str(getattr(args, name).resolve())]
    verify_jdk()
    samples.close()
    (owned / "results.json").write_text(json.dumps(results, indent=2, default=str) + "\n")
    (owned / "observer.json").write_text(json.dumps(state, indent=2) + "\n")
    print("PASS native oracles + 4 copied standalone-JAR runs; exact outputs, strict isolation, cleanup", flush=True)


if __name__ == "__main__":
    main()
