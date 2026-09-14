# SPDX-License-Identifier: Apache-2.0
"""Validate JSTG v2 documents: python3 -m jstg2 DOC...

Prints one line per finding, FILE: RULE: PATH: MESSAGE, on standard output.

Exit status:
  0  every document is valid;
  3  at least one document is refused;
  2  usage error, or a document could not be read, or it nests too deeply
     to validate (this wins over 3).
"""

import sys

from .validate import validate

USAGE = "usage: python3 -m jstg2 DOC..."


def main(argv=None):
    args = sys.argv[1:] if argv is None else list(argv)
    if args in (["-h"], ["--help"]):
        print(USAGE)
        print(__doc__.split("\n\n", 1)[1].rstrip())
        return 0
    if args and args[0] == "--":
        args = args[1:]
    elif any(arg.startswith("-") for arg in args):
        print(USAGE, file=sys.stderr)
        return 2
    if not args:
        print(USAGE, file=sys.stderr)
        return 2
    status = 0
    for name in args:
        try:
            with open(name, "rb") as handle:
                data = handle.read()
        except OSError as exc:
            print(f"{name}: cannot read: {exc.strerror or exc}", file=sys.stderr)
            status = 2
            continue
        try:
            findings = validate(data)
        except RecursionError:
            print(f"{name}: cannot validate: the document nests too deeply", file=sys.stderr)
            status = 2
            continue
        for finding in findings:
            print(f"{name}: {finding.rule}: {finding.path}: {finding.message}")
        if findings and status == 0:
            status = 3
    return status


if __name__ == "__main__":
    sys.exit(main())
