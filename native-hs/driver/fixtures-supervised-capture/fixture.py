# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Closed, bounded TEST ONLY tool for SupervisedCaptureLiveCheck.

Invoke with the provisioned Python 3.12 interpreter, not through a shell.
No production compiler dependency is introduced. Every process self-expires;
the holder deliberately stops its *direct parent*, the owned C supervisor.
"""
import os
import resource
import signal
import sys
import threading
import time


def write_all(fd, data):
    while data:
        try:
            n = os.write(fd, data)
        except BrokenPipeError:
            return
        data = data[n:]


def save(path, value):
    with open(path, "x", encoding="ascii") as handle:
        handle.write(value)


def prefix():
    write_all(1, b"OUT\x00\xff\x80\n")
    write_all(2, b"ERR\xff\x00\x81\n")


def main():
    mode, directory = sys.argv[1:]
    cpu_before = resource.getrlimit(resource.RLIMIT_CPU)
    data_before = resource.getrlimit(resource.RLIMIT_DATA)
    save(directory + "/limits-before", str((cpu_before, data_before)))

    def lower_to(value, cap):
        return cap if value == resource.RLIM_INFINITY else min(value, cap)

    cpu_after = tuple(lower_to(value, 4) for value in cpu_before)
    if cpu_after != cpu_before:
        resource.setrlimit(resource.RLIMIT_CPU, cpu_after)
    # Finite DATA and AS setters are unsupported on the qualified host, even
    # outside the sandbox (retained independent setup controls). Memory is
    # observed by the existing outer ps/RSS sampler, never falsely presented
    # as a kernel-enforced 128 MiB fixture limit. Allocations below are closed.
    save(directory + "/memory-policy",
         "closed allocations; outer observed-tree RSS cap 4 GiB; no DATA/AS cap\n")
    signal.alarm(16 if mode == "holder" else 10)
    save(directory + "/tool.pid", str(os.getpid()))
    save(directory + "/tool.pgid", str(os.getpgrp()))
    save(directory + "/supervisor.pid", str(os.getppid()))
    if mode == "stdin":
        if os.read(0, 1) != b"":
            raise RuntimeError("tool stdin must be DEVNULL")
        prefix()
    elif mode == "burst":
        barrier = threading.Barrier(2)

        def emit(fd, block):
            barrier.wait(timeout=2)
            write_all(fd, block * 1024)

        writers = [threading.Thread(target=emit, args=(1, bytes(range(256)))),
                   threading.Thread(target=emit, args=(2, bytes(reversed(range(256)))))]
        for writer in writers:
            writer.start()
        for writer in writers:
            writer.join(timeout=4)
            if writer.is_alive():
                raise RuntimeError("bounded writer did not finish")
    elif mode == "slow":
        prefix()
        time.sleep(6)
        write_all(1, b"lateOUT\x00\xff")
        write_all(2, b"lateERR\xff\x00")
    elif mode in ("deadline", "abandon"):
        prefix()
        save(directory + "/ready", "nonempty stdout and stderr emitted\n")
        time.sleep(8)
    elif mode == "holder":
        # No setsid/escape: both tool and holder remain in the proven tool
        # group. Stop only the direct owned parent, forcing the adapter's
        # documented uncontained escalation. Self-expiry is an independent
        # fixture safety net, never evidence of product containment.
        child = os.fork()
        if child == 0:
            signal.alarm(15)
            time.sleep(14)
            os._exit(0)
        save(directory + "/holder.pid", str(child))
        prefix()
        save(directory + "/ready", "nonempty stdout and stderr emitted\n")
        os.kill(os.getppid(), signal.SIGSTOP)
        time.sleep(14)
        os.waitpid(child, 0)
    else:
        raise ValueError("unknown closed fixture mode")


if __name__ == "__main__":
    main()
