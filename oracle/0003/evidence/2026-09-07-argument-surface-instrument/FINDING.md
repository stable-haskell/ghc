<!-- SPDX-License-Identifier: Apache-2.0 -->
# A′ instrument 3: the argument surface, read from the parser

Third and last of the instruments the Fable review of §11 recommended landing
before any criteria revision.

## What it closes

Instruments 1 and 2 observe the tool under **default options**. Their stated
bound is exactly this residual: an encoding reachable only through an argument
they never supply — `jstg hash --wire`, the shape a reviewer demonstrated
surviving both the syntactic and the surface guard.

## Read the parser, not the help text

`test_cli_surface` scrapes `jstg --help`. A reviewer showed that a `metavar=`
on `add_subparsers` hides a subcommand from that scrape while leaving it fully
callable. This reads `sub.choices` and each sub-parser's `_actions`: the parser
is what decides what runs; help output is a rendering of it.

## Demonstrated

Isolated mirror, both controls.

**Control A — a `--wire` flag on `hash`:**

```
test_cli_surface           OK       blind
test_cli_golden            OK       blind, and correctly so: default options
                                    are its stated bound
test_cli_argument_surface  FAILED   caught
```

**Control B — `metavar=` hiding a `wire` subcommand:**

```
jstg --help shows          {validate,pretty,diff,canonicalize,hash,
                            feature-inventory,fuzz}     <- 'wire' absent
test_cli_surface           OK       blind, it scrapes that string
test_cli_argument_surface  FAILED   caught, on BOTH assertions
```

## The gap between instruments, closed rather than described

Instrument 3 pins which options exist; instrument 1 pins bytes under the
options it runs. A codec behind `fuzz --seed` would have sat between them:
allowed by the pin, unexercised by the golden.

`CLI-GOLDEN.json` now covers `fuzz --seed`, `fuzz --cases` and both together,
and `test_every_PINNED_option_is_byte_covered` asserts the two sets agree.
Negative control, with the golden's keys kept in sync so the vacuity check does
not mask it:

```
--seed pinned but unexercised  ->  AssertionError: [('fuzz', '--seed')] != []
restored                       ->  OK
```

## Where the A′ set now stands

| | instrument | what it pins | bound |
|---|---|---|---|
| 1 | `test_cli_golden` | exact bytes, stdout **and** stderr, every pinned option | these inputs |
| 2 | `test_import_audit` | every repo module loaded | code paths reached |
| 3 | `test_cli_argument_surface` | subcommands and arguments, from the parser | surface, not behaviour |

Together: no undeclared module loads, no unpinned argument exists, and every
pinned argument's bytes are fixed on the frozen bundle. **The remaining bound
is inputs other than the frozen corpus bundle** — stated, finite, and not
extensible by reading the tests.

None of this decides R1.6, and none of it is offered as doing so.
