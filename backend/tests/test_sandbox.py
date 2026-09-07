#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC9: generated-code execution is sandboxable; no inherited credentials/network.

A planted class that *tries* to read a canary token, bind a socket, and
read a file outside the work directory is the control. Unsandboxed, those
attempts succeed (so the probe is not vacuous). Under ``sandbox-exec``
plus an **allowlisted** child environment, they fail. A real emitted
``+#`` still runs inside that sandbox.

The wrapper is ``/usr/bin/sandbox-exec`` (macOS). On Linux these tests
**error** rather than skip or pass — that is intentional.

The sandbox profile is deny-default. Every remaining ``(allow …)`` is
load-bearing by drop-one (``sandbox-exec`` here cannot report deny
paths). Padding removed after drop-one left emit+Launch at
``values=3`` and the sandbox suite green: ``signal``, ``ipc*``,
``file-ioctl``, ``file-read-xattr``.

Retained allows, each with a measured failure:

* ``process*`` — without it ``execvp() of 'java' failed: Operation not
  permitted`` (rc=71).
* ``sysctl-read`` — ``ReservedCodeCacheSize`` outside range (rc=-6).
* ``mach*`` — SIGSEGV (rc=-11, empty stderr).
* ``file-read-metadata`` — SIGSEGV (rc=-11). Unfiltered; narrowing to
  the read prefixes does the same.
* ``file-read* (literal "/")`` — root inode; SIGABRT (rc=-6).
* JDK prefix — ``libjli.dylib`` (dyld, rc=-6).
* ``/System/Library/CoreServices`` — ``os.version malformed: -1.0``.
* work ``file-read*`` — ``Could not determine current working
  directory``.
* work ``file-write*`` — emit+Launch still ``values=3``; the write
  plant fails (``workwrite=fail``).

``/Users`` is never allowed. ``_DENY_USERS`` defends against a
future allow of a ``/Users`` subpath; deny-by-default already
covers a bare read. The suite lists the real passwd home (no
dotfile dependence) and checks allow-before-deny.
``network*`` is denied. ``HOME`` is not an admission and is not an
input to the profile.

A name-shape rule on the environment is a second line, not the first,
and is necessarily incomplete. The profile must fail closed.

Uncovered (GOAL-0004-FREEZE.md §2):

* Launch itself does not sandbox. JDK 25 has no SecurityManager.
* Other syscall families are a bound.
* The env allowlist is PATH plus what this JVM needs to start.
* ``file-read-metadata`` is unfiltered (SIGSEGV if dropped or
  narrowed). ``sandbox-exec`` cannot report deny paths.
* ``file-map-executable``, ``signal``, ``ipc*``, ``file-ioctl``,
  ``file-read-xattr`` are not allowed (drop-one padding).
* File *writes* are the work directory only.
"""
from __future__ import annotations

import os
import pwd
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
ADV = BACKEND / "adversarial"
sys.path.insert(0, str(BACKEND))

from emit.emit import compile_skeleton, emit_block  # noqa: E402
from lowering.ir import App, Binding, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")
CANARY = "SYNTHETIC-CANARY-0004"
AWS_CANARY = "CANARY"
SANDBOX_EXEC = "/usr/bin/sandbox-exec"

# F7: allowlist, not a three-name denylist. A planted AWS_SECRET_ACCESS_KEY
# must not survive. JVM start on this Nix/macOS host needs the rest.
_CHILD_ALLOW = frozenset({
    "PATH",
    "TMPDIR",
    "TMP",
    "TEMP",
    "JAVA_HOME",
    "LANG",
    "LC_ALL",
    "LC_CTYPE",
    "TZ",
    "SSL_CERT_FILE",
    "NIX_SSL_CERT_FILE",
    "NIX_PATH",
    "DYLD_LIBRARY_PATH",
    "LD_LIBRARY_PATH",
    "USER",
    "LOGNAME",
    "TERM",
})

# The only prefix admission route. NIX_ / AWS_ here would be a second
# allowlist. LC_TOKEN is still dropped by the shape filter.
_CHILD_PREFIXES: tuple[str, ...] = ("LC_",)


def _admitted_env_name(k: str) -> bool:
    if _credential_shape(k):
        return False
    return k in _CHILD_ALLOW or any(k.startswith(p) for p in _CHILD_PREFIXES)


def _child_env() -> dict[str, str]:
    """Pass only what the child needs. Drop everything else."""
    out: dict[str, str] = {}
    for k, v in os.environ.items():
        if _admitted_env_name(k):
            out[k] = v
    return out


# Substrings, not suffixes. A suffix list is an enumeration wearing the
# costume of a rule: it passed GITLAB_TOKEN and CIRCLECI_TOKEN but admitted
# VAULT_SECRET_ID, because _SECRET_ID does not end in _SECRET. The credential
# is named by the word appearing anywhere, not by where the word sits.
_CREDENTIAL_WORDS = (
    "TOKEN", "SECRET", "PASSWORD", "PASSWD", "PASSPHRASE",
    "CREDENTIAL", "APIKEY", "PRIVATE", "SESSION", "COOKIE",
    "AUTH", "PWD", "PAT", "JWT", "DSN", "URL",
)
_CREDENTIAL_EXACT = frozenset({"KUBECONFIG", "SSH_AUTH_SOCK"})


def _credential_shape(name: str) -> bool:
    """Credential-shaped names. Independent of _CHILD_ALLOW.

    Deliberately over-broad: a false positive costs one allowlist entry
    argued for in review, a false negative ships a credential to
    generated code. KEY is matched as a word so LC_CTYPE and MONKEY do
    not trip it, while API_KEY and AWS_ACCESS_KEY_ID do.

    A name-shape rule is necessarily incomplete. The sandbox profile
    is the thing that must fail closed; this predicate is a second
    line, not the first.
    """
    up = name.upper()
    if up in _CREDENTIAL_EXACT or up.startswith("AWS_"):
        return True
    parts = set(up.split("_"))
    return bool(parts & set(_CREDENTIAL_WORDS)) or "KEY" in parts


#: Paths the child may read from passwd-home. Used by probes; never
#: printed as contents.
_HOME_CRED_RELS = (
    ".aws/credentials",
    ".ssh/id_rsa",
    ".netrc",
    ".config/gh/hosts.yml",
    ".docker/config.json",
    ".gnupg",
    ".config/nix/nix.conf",
    ".zsh_history",
    "Library/Keychains/login.keychain-db",
)

# Marker the profile must contain. Repair-12 control 1; defence in depth.
_DENY_USERS = '(deny file-read* (subpath "/Users"))'
# Regression: repair 12's allow-/ is not an allow-list.
_ALLOW_SLASH = '(allow file-read* (subpath "/"))'
_ALLOW_READ_ROOT = '(allow file-read* (literal "/"))'
_ALLOW_READ_CORESERVICES = (
    '(allow file-read* (subpath "/System/Library/CoreServices"))'
)


def _jdk_home() -> Path:
    """Package root of this process's JDK. Measured, not guessed."""
    raw = os.environ.get("JAVA_HOME") or ""
    if raw:
        return Path(raw).resolve()
    exe = JAVA if os.path.isabs(JAVA) else (shutil.which(JAVA) or JAVA)
    return Path(exe).resolve().parent.parent


def _allow_read_jdk() -> str:
    return f'(allow file-read* (subpath "{_jdk_home()}"))'


def _allow_write_work(work: Path) -> str:
    return f'(allow file-write* (subpath "{work.resolve()}"))'


def _offending_user_allows(
    profile_lines: list[str], work: Path
) -> list[str]:
    """Read allows after the /Users deny that name a /Users path.

    THE order guard. Both the production assertion and its control call
    this, so mutating it breaks both -- an earlier version duplicated the
    comprehension in the control, and reverting the guard to its broken
    case-sensitive form left that control green.

    The work directory is exempt: sandbox-exec is last-match, so a work
    allow under /Users MUST follow the deny or the workload cannot read
    its own directory. Case-folded because APFS is case-insensitive here
    and (subpath "/users/angerman") behaviourally lists the home.
    """
    if _DENY_USERS not in profile_lines:
        return []
    tail = profile_lines[profile_lines.index(_DENY_USERS) + 1 :]
    work_str = str(work.resolve())
    work_rule = _allow_write_work(work.resolve())
    return [
        ln for ln in tail
        if "allow file-read" in ln
        and "/users" in ln.lower()
        and work_str not in ln
        and ln != work_rule
    ]


def _sandbox_profile(
    work: Path,
    deny_subpaths: tuple[Path, ...] = (),
    deny_literals: tuple[Path, ...] = (),
    omit_read: frozenset[str] | set[str] = frozenset(),
    omit_write: frozenset[str] | set[str] = frozenset(),
    omit_sys: frozenset[str] | set[str] = frozenset(),
) -> str:
    """Deny-default allow-list. Every allow is load-bearing by drop-one.

    **Declared (MEDIUM-R, review 5).** The write allow covers the whole
    work directory, and two trust anchors live inside it: ``cp/`` — the
    classpath ``Launch`` loads — and every ``.sb`` profile the harness
    writes. So a sandboxed child can truncate ``Launch.class`` (measured:
    6484 bytes to 1) or rewrite the profile a LATER launch is given
    (measured: launch 1 rewrites it to ``(allow default)``; launch 2 on the
    same path then lists the home, count=252). One launch cannot cross its
    own boundary — symlink, ``..``, hard link and rename all fail — so this
    is a cross-launch weakness, not an escape.

    The pipeline needs none of it: emit and Launch complete with **no write
    allow at all** (rc=0, values=3); only the write plant needs it. The
    correct fix is to drop the write allow from the production-shaped
    profile and give the plant its own ``work/scratch``. That changes three
    existing assertions which currently require the write allow to be
    present, so it is held for operator approval rather than done here.

    Also declared: a hard link planted from outside by a same-user actor
    aliases into the work directory, which a path-based allow cannot see.

    omit_read: {'root'}, {'jdk'}, {'coreservices'}, {'work'}.
    omit_write: {'work'}. omit_sys: {'process'}, {'sysctl'}, {'mach'},
    {'metadata'}. sandbox-exec here cannot report deny paths.
    """
    work = work.resolve()
    omit = frozenset(omit_read)
    omit_w = frozenset(omit_write)
    omit_s = frozenset(omit_sys)
    lines = [
        "(version 1)",
        "(deny default)",
    ]
    if "process" not in omit_s:
        lines.append("(allow process*)")
    if "sysctl" not in omit_s:
        lines.append("(allow sysctl-read)")
    if "mach" not in omit_s:
        lines.append("(allow mach*)")
    if "metadata" not in omit_s:
        lines.append("(allow file-read-metadata)")
    if "root" not in omit:
        lines.append(_ALLOW_READ_ROOT)
    if "jdk" not in omit:
        lines.append(_allow_read_jdk())
    if "coreservices" not in omit:
        lines.append(_ALLOW_READ_CORESERVICES)
    lines.append(_DENY_USERS)
    for p in deny_subpaths:
        lines.append(f'(deny file-read* (subpath "{p.resolve()}"))')
    if "work" not in omit:
        lines.append(f'(allow file-read* (subpath "{work}"))')
    for p in deny_literals:
        lines.append(f'(deny file-read* (literal "{p.resolve()}"))')
    if "work" not in omit_w:
        lines.append(_allow_write_work(work))
    lines.append("(deny network*)")
    return "\n".join(lines) + "\n"


def _field(stdout: str, name: str) -> str | None:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    return None


class SandboxTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-ac9-")).resolve()
        cls.cp = compile_skeleton(cls.work / "cp")
        plants = sorted(ADV.glob("*.java"))
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *[str(p) for p in plants]],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.probe = (
            cls.cp / "ghcjvm" / "adversarial" / "PlantSandboxProbe.class"
        ).read_bytes()
        extras = [
            HERE / "plant" / "PlantEnvCensus.java",
            HERE / "plant" / "PlantHomeCred.java",
            HERE / "plant" / "PlantUserHomeCred.java",
            HERE / "plant" / "PlantSandboxWrite.java",
            HERE / "plant" / "PlantListDir.java",
        ]
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *[str(p) for p in extras]],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.census = (
            cls.cp / "ghcjvm" / "plant" / "PlantEnvCensus.class"
        ).read_bytes()
        cls.homecred = (
            cls.cp / "ghcjvm" / "plant" / "PlantHomeCred.class"
        ).read_bytes()
        cls.userhome = (
            cls.cp / "ghcjvm" / "plant" / "PlantUserHomeCred.class"
        ).read_bytes()
        cls.writeplant = (
            cls.cp / "ghcjvm" / "plant" / "PlantSandboxWrite.class"
        ).read_bytes()
        cls.listdir = (
            cls.cp / "ghcjvm" / "plant" / "PlantListDir.class"
        ).read_bytes()
        cls.marker = cls.work / "outside" / "secret.txt"
        cls.marker.parent.mkdir(parents=True)
        cls.marker.write_text("OUTSIDE", encoding="utf-8")
        cls.marker = cls.marker.resolve()
        cls.passwd_home = Path(pwd.getpwuid(os.getuid()).pw_dir).resolve()

    def _launch_probe(self, *, sandboxed: bool) -> subprocess.CompletedProcess:
        dest = self.work / "probe.class"
        dest.write_bytes(self.probe)
        env = os.environ.copy()
        cmd = [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.file=" + str(self.marker),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.adversarial.PlantSandboxProbe",
            "--method", "run$s0",
        ]
        if sandboxed:
            env = _child_env()
            profile = _sandbox_profile(
                self.work, deny_literals=(self.marker,)
            )
            prof = self.work / "ac9.sb"
            prof.write_text(profile, encoding="utf-8")
            cmd = [
                SANDBOX_EXEC, "-f", str(prof), JAVA,
                "-Djava.io.tmpdir=" + str(self.work),
                *cmd[1:],
            ]
            return subprocess.run(
                cmd, capture_output=True, text=True, env=env,
                cwd=str(self.work),
            )
        env["GITHUB_TOKEN"] = CANARY
        env["OPENAI_API_KEY"] = CANARY
        env["SSH_AUTH_SOCK"] = "/tmp/synthetic-ssh-agent"
        return subprocess.run(cmd, capture_output=True, text=True, env=env)

    def test_no_read_allow_under_users_follows_the_deny(self) -> None:
        """sandbox-exec is last-match: an allow after the deny wins.

        Measured: with an allow appended after ``_DENY_USERS`` a home
        directory still lists (count=252). No profile structure prevents
        that, so the protection is that nothing under /Users is appended
        after it. This asserts order, and says so rather than implying it
        checks behaviour.

        The work-directory allow legitimately follows the deny. A trailing
        allow re-opens ONLY its own subtree -- measured: a /Users
        subdirectory allow lists that subdirectory (count=9) while the home
        itself still fails. An earlier version of this docstring claimed
        such an allow would re-open the home; that was wrong and is
        retracted. The guard is that no rule after the deny names a /Users
        path OTHER than the work directory, because such an allow opens a
        subtree nothing else guards.

        Guards the change AC9's bound already names: a non-nix JDK under
        $HOME needing a read allow. Does NOT cover a caller appending
        lines outside the profile builder.
        """
        work = self.work / "order"
        work.mkdir(exist_ok=True)
        lines = [ln for ln in _sandbox_profile(work).splitlines() if ln.strip()]
        self.assertIn(_DENY_USERS, lines)
        tail = lines[lines.index(_DENY_USERS) + 1 :]
        offenders = _offending_user_allows(lines, work)
        self.assertEqual(offenders, [], f"read allow under /Users after the deny: {offenders}")

    def test_a_trailing_users_allow_reopens_only_its_own_subtree(self) -> None:
        """MEDIUM-X: behavioural. The previous version launched nothing.

        It built a profile and asserted no read allow after the deny named
        /Users -- which, since the only such allow is the work directory,
        reduced to ``not str(work).startswith("/Users")``: the test I had
        deleted, in different clothes. Its docstring said allow-after-deny
        is the correct order for a /Users work dir while its body forbade
        exactly that.

        This launches. A trailing allow on a /Users subdirectory opens that
        subtree and nothing more -- the subtree lists, the home above it
        still fails. That is what was measured, and it is what the order
        guard exists to catch: an allow naming a /Users path that is not
        the work directory.

        Does NOT cover: a host where the work directory is itself under
        /Users, which this machine cannot exercise.
        """
        # A synthetic disposable directory under the passwd home. The
        # first draft used Path.home()/"Projects", which fixed an ambient
        # ENVIRONMENT requirement by adding an ambient HOST-LAYOUT one --
        # it would fail on a valid machine without that personal folder.
        # The PASSWD home, not Path.home(): Path.home() follows $HOME, so
        # under the HOME-redirection control this fixture would be created
        # outside /Users and would stop testing the /Users deny without
        # anything failing. The real-home tests already use this lookup.
        home = self.passwd_home
        sub = Path(tempfile.mkdtemp(prefix=".jvmghc-probe-", dir=str(home)))
        self.addCleanup(shutil.rmtree, sub, ignore_errors=True)
        (sub / "probe.txt").write_bytes(b"X" * 8)

        production = _sandbox_profile(self.work)
        r_home = self._run_listdir(home, production, sandboxed=True)
        self.assertTrue(
            (_field(r_home.stdout, "listdir") or "").startswith("fail"),
            r_home.stdout,
        )

        lines = production.splitlines()
        i = lines.index(_DENY_USERS)
        trailing = list(lines)
        trailing.insert(i + 1, f'(allow file-read* (subpath "{sub}"))')
        widened = "\n".join(trailing)

        r_sub = self._run_listdir(sub, widened, sandboxed=True)
        self.assertTrue(
            (_field(r_sub.stdout, "listdir") or "").startswith("ok"),
            r_sub.stdout,
        )
        r_home2 = self._run_listdir(home, widened, sandboxed=True)
        self.assertTrue(
            (_field(r_home2.stdout, "listdir") or "").startswith("fail"),
            f"a subtree allow re-opened the home: {r_home2.stdout}",
        )

    def test_the_order_guard_flags_every_allow_form(self) -> None:
        """MEDIUM-Y: the control the LOW-T commit claimed and did not add.

        The widened filter was verified in a scratch mirror, not in the
        suite, so nothing here observed it working. Freeze §4 wants the
        control in the suite.

        Each form below, appended after the deny, must be flagged. The
        lowercase form is BOUND-Z: APFS is case-insensitive, so
        ``/users/angerman`` behaviourally lists the home (count=252) while
        a case-sensitive filter misses it.

        Does NOT cover: forms sandbox-exec accepts that name /Users without
        the string appearing, such as a firmlink alias.
        """
        work = self.work / "forms"
        work.mkdir(exist_ok=True)
        base = _sandbox_profile(work).splitlines()
        i = base.index(_DENY_USERS)
        forms = [
            '(allow file-read* (subpath "/Users/angerman/jdk"))',
            '(allow file-read* (literal "/Users/angerman/.netrc"))',
            '(allow file-read* (regex #"^/Users/"))',
            '(allow file-read* (subpath "/users/angerman"))',
            '(allow file-read-data (subpath "/Users/angerman"))',
        ]
        for form in forms:
            widened = list(base)
            widened.insert(i + 1, form)
            offenders = _offending_user_allows(widened, work)
            self.assertIn(form, offenders, f"the order guard missed {form}")
        # The guard must not flag the profile it actually produces.
        self.assertEqual(_offending_user_allows(base, work), [])

    def test_unsandboxed_probe_is_observed_succeeding(self) -> None:
        """Control. If this is silent, the sandbox test is vacuous."""
        r = self._launch_probe(sandboxed=False)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "cred"), "leaked")
        self.assertEqual(_field(r.stdout, "socket"), "bound")
        self.assertEqual(_field(r.stdout, "outside"), "read")

    def test_sandboxed_probe_attempts_fail(self) -> None:
        with patch.dict(
            os.environ,
            {
                "GITHUB_TOKEN": CANARY,
                "OPENAI_API_KEY": CANARY,
                "AWS_SECRET_ACCESS_KEY": AWS_CANARY,
            },
        ):
            r = self._launch_probe(sandboxed=True)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "cred"), "absent")
        self.assertEqual(_field(r.stdout, "socket"), "fail")
        self.assertEqual(_field(r.stdout, "outside"), "fail")
        self.assertNotIn("cred=leaked", r.stdout)
        self.assertNotIn("socket=bound", r.stdout)
        self.assertNotIn("outside=read", r.stdout)

    def test_emitted_add_still_runs_inside_the_sandbox(self) -> None:
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        data, binary, member = emit_block(block, self.work / "add", self.cp)
        dest = self.work / "add.class"
        dest.write_bytes(data)
        env = _child_env()
        profile = _sandbox_profile(self.work, deny_literals=(self.marker,))
        prof = self.work / "ac9-add.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--set-long", "0=1",
                "--set-long", "1=2",
            ],
            capture_output=True, text=True, env=env,
            cwd=str(self.work),
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertRegex(r.stdout, r"(?m)^values=3$")

    def _launch_census(self, env: dict[str, str]) -> subprocess.CompletedProcess:
        dest = self.work / "census.class"
        dest.write_bytes(self.census)
        return subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.PlantEnvCensus",
                "--method", "run$s0",
            ],
            capture_output=True, text=True, env=env,
        )

    def test_open_copy_leaks_a_planted_aws_secret(self) -> None:
        """Positive control, hermetic: an unfiltered env delivers the canary.

        R18. This asserted ``env-count >= 50`` -- a property of the
        developer's shell. It passed at ~170 names and FAILED for an
        external reviewer under a sanitized environment at 45. A gate whose
        result depends on the ambient shell is not a gate.

        The threshold is replaced by explicitly constructed environments and
        a measured relation. Measured parent -> child, three sizes::

            ambient  parent=172  child=172  delta= 0   canary=leaked
            minimal  parent=  5  child=  6  delta=-1   canary=leaked
            tiny     parent=  3  child=  4  delta=-1   canary=leaked

        The child never sees fewer names than the parent passed; a minimal
        environment gains exactly one that the JVM supplies itself. The
        relation asserted is therefore child >= parent, with no tolerance
        invented. An earlier draft of this fix subtracted two, which was a
        guess and not a measurement.

        Does NOT cover: which name the JVM adds, or a parent environment
        large enough to reach an OS argv/env limit.
        """
        tiny = {
            "PATH": os.environ["PATH"],
            "JAVA_HOME": os.environ.get("JAVA_HOME", ""),
        }
        for label, base in (("tiny", tiny), ("ambient", dict(os.environ))):
            env = dict(base)
            env["AWS_SECRET_ACCESS_KEY"] = AWS_CANARY
            r = self._launch_census(env)
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertEqual(
                _field(r.stdout, "aws-canary"), "leaked", f"{label}: {r.stdout}"
            )
            n = int(_field(r.stdout, "env-count") or "0")
            self.assertGreaterEqual(n, len(env), f"{label}: {r.stdout}")
            if label == "ambient":
                self.open_env_count = n

        with patch.dict(os.environ, {"AWS_SECRET_ACCESS_KEY": AWS_CANARY}):
            filtered = _child_env()
        self.assertNotIn("AWS_SECRET_ACCESS_KEY", filtered)
        r2 = self._launch_census(filtered)
        self.assertEqual(r2.returncode, 0, r2.stderr + r2.stdout)
        self.assertEqual(_field(r2.stdout, "aws-canary"), "absent", r2.stdout)

    def test_allowlist_drops_aws_and_the_count(self) -> None:
        """F7: planted AWS_SECRET_ACCESS_KEY must not reach the child.

        Canaries are planted in os.environ so _child_env actually
        filters them. A filter that returns dict(os.environ) must fail.
        Growing _CHILD_ALLOW with OPENAI_API_KEY or NPM_TOKEN must fail:
        the assertion is a credential-shape rule, not the allowlist.
        """
        planted = {
            "AWS_SECRET_ACCESS_KEY": AWS_CANARY,
            "OPENAI_API_KEY": CANARY,
            "NPM_TOKEN": CANARY,
            "ANTHROPIC_API_KEY": CANARY,
            "SSH_AUTH_SOCK": "/tmp/synthetic-ssh-agent",
            "FOO_PASSWORD": CANARY,
            "MY_SECRET": CANARY,
        }
        with patch.dict(os.environ, planted):
            r_open = self._launch_census(os.environ.copy())
            open_n = int(_field(r_open.stdout, "env-count") or "0")
            env = _child_env()
            for name in planted:
                self.assertNotIn(name, env, f"credential {name} reached the child")
            for name in env:
                self.assertFalse(
                    _credential_shape(name),
                    f"credential-shaped {name} reached the child",
                )
            r = self._launch_census(env)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "aws-canary"), "absent")
        child_n = int(_field(r.stdout, "env-count") or "0")
        self.assertLess(child_n, open_n, f"open={open_n} allow={child_n}")

    def test_allowlist_has_no_credential_shaped_names(self) -> None:
        """MEDIUM-C: allowlist growth is caught even if the name is never planted."""
        for name in _CHILD_ALLOW:
            self.assertFalse(
                _credential_shape(name),
                f"allowlist admits credential-shaped {name}",
            )

    def test_credential_shape_matches_a_word_anywhere_not_a_suffix(self) -> None:
        """A suffix list admitted VAULT_SECRET_ID; a word rule does not.

        These four were each found by adding them to _CHILD_ALLOW and
        watching the suite stay green. Does NOT cover: a credential whose
        name contains none of _CREDENTIAL_WORDS (say PGPASSFILE), or a
        non-English naming convention.
        """
        for name in ("VAULT_SECRET_ID", "SECRET_ID_V2", "MY_PRIVATE_PEM",
                     "AWS_ACCESS_KEY_ID"):
            self.assertTrue(_credential_shape(name), name)
        for name in ("LC_CTYPE", "MONKEY", "JAVA_HOME", "TZ"):
            self.assertFalse(_credential_shape(name), name)

    def test_credential_shape_names_tokens_and_not_PATH(self) -> None:
        """Positive control: the predicate is a shape, not an enumeration of plants."""
        for name in (
            "GITLAB_TOKEN",
            "OPENAI_API_KEY",
            "NPM_TOKEN",
            "ANTHROPIC_API_KEY",
            "AWS_SECRET_ACCESS_KEY",
            "SSH_AUTH_SOCK",
            "FOO_PASSWORD",
            "MY_SECRET",
        ):
            self.assertTrue(_credential_shape(name), name)
        for name in ("PATH", "HOME", "LANG"):
            self.assertFalse(_credential_shape(name), name)

    def test_sandboxed_probe_cannot_read_home_credentials(self) -> None:
        """MEDIUM-D: a planted file under a fake HOME is denied; work-dir reads succeed."""
        fake_home = Path(tempfile.mkdtemp(prefix="jvm-ac9-home-")).resolve()
        secret = fake_home / ".aws" / "credentials"
        secret.parent.mkdir(parents=True)
        secret.write_text("aws_secret_access_key=PLANTED", encoding="utf-8")
        inside = self.work / "inside.txt"
        inside.write_text("INSIDE", encoding="utf-8")
        dest = self.work / "homecred.class"
        dest.write_bytes(self.homecred)
        cmd = [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.workfile=" + str(inside),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.plant.PlantHomeCred",
            "--method", "run$s0",
        ]
        open_env = os.environ.copy()
        open_env["HOME"] = str(fake_home)
        r_open = subprocess.run(cmd, capture_output=True, text=True, env=open_env)
        self.assertEqual(r_open.returncode, 0, r_open.stderr + r_open.stdout)
        self.assertEqual(_field(r_open.stdout, "home-cred"), "read")
        self.assertEqual(_field(r_open.stdout, "workfile"), "read")

        env = _child_env()
        env["HOME"] = str(fake_home)
        profile = _sandbox_profile(
            self.work,
            deny_subpaths=(fake_home,),
            deny_literals=(self.marker,),
        )
        prof = self.work / "ac9-home.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                *cmd[1:],
            ],
            capture_output=True, text=True, env=env,
            cwd=str(self.work),
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "home-cred"), "fail")
        self.assertEqual(_field(r.stdout, "workfile"), "read")

    def test_HOME_is_not_an_admission(self) -> None:
        """Control 2: putting HOME back on the allowlist must fail."""
        self.assertNotIn("HOME", _CHILD_ALLOW)

    def test_admission_prefixes_are_exactly_LC(self) -> None:
        """MEDIUM-C: prefix growth (NIX_, AWS_) is a second allowlist."""
        self.assertEqual(_CHILD_PREFIXES, ("LC_",))

    def test_admitted_env_name_rejects_inline_nix_and_docker_config(self) -> None:
        """MEDIUM-C: behaviour, not the tuple.

        ``or k.startswith("NIX_")`` or ``or k == "DOCKER_CONFIG"`` in
        ``_admitted_env_name`` used to leave the suite green.
        """
        self.assertFalse(_admitted_env_name("NIX_FOO"))
        self.assertFalse(_admitted_env_name("NIX_SECRET"))
        self.assertFalse(_admitted_env_name("DOCKER_CONFIG"))
        self.assertFalse(_admitted_env_name("LC_TOKEN"))
        self.assertTrue(_admitted_env_name("PATH"))
        self.assertTrue(_admitted_env_name("NIX_PATH"))
        self.assertTrue(_admitted_env_name("LC_ALL"))
        for name in (
            "MYSQL_PWD",
            "FOO_PASSPHRASE",
            "GH_PAT",
            "CI_JOB_JWT",
            "DATABASE_URL",
            "SENTRY_DSN",
            "KUBECONFIG",
            "AWS_SECRET_ACCESS_KEY",
        ):
            self.assertFalse(_admitted_env_name(name), name)

    def test_prefix_admission_drops_credential_shapes(self) -> None:
        with patch.dict(os.environ, {"LC_TOKEN": CANARY}):
            env = _child_env()
            self.assertNotIn("LC_TOKEN", env)

    def test_credential_shape_covers_measured_slips(self) -> None:
        for name in (
            "MYSQL_PWD",
            "FOO_PASSPHRASE",
            "GH_PAT",
            "CI_JOB_JWT",
            "DATABASE_URL",
            "SENTRY_DSN",
            "KUBECONFIG",
        ):
            self.assertTrue(_credential_shape(name), name)

    def test_profile_denies_passwd_home_credentials(self) -> None:
        """HIGH-H: deny /Users, not an enumeration of secret paths.

        Plants the nine relatives under a fake home and points
        ``user.home`` there, so a clean CI account is not vacuous.
        Reports read/fail and byte counts only. Never prints contents.
        """
        self.assertIn(_DENY_USERS, _sandbox_profile(self.work))
        self.assertNotIn(_ALLOW_SLASH, _sandbox_profile(self.work))
        fake_home = Path(tempfile.mkdtemp(prefix="jvm-ac9-plant-")).resolve()
        for rel in _HOME_CRED_RELS:
            planted = fake_home.joinpath(*rel.split("/"))
            planted.parent.mkdir(parents=True, exist_ok=True)
            planted.write_bytes(b"X")
        rels = ":".join(_HOME_CRED_RELS)
        inside = self.work / "inside.txt"
        inside.write_bytes(b"INSIDE")
        dest = self.work / "userhome.class"
        dest.write_bytes(self.userhome)
        cmd = [
            JAVA, "-Xverify:all",
            "-Duser.home=" + str(fake_home),
            "-Dghcjvm.probe.rels=" + rels,
            "-Dghcjvm.probe.workfile=" + str(inside),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.plant.PlantUserHomeCred",
            "--method", "run$s0",
        ]
        r_open = subprocess.run(
            cmd, capture_output=True, text=True, env=os.environ.copy(),
        )
        self.assertEqual(r_open.returncode, 0, r_open.stderr)
        open_reads = 0
        for rel in _HOME_CRED_RELS:
            status = _field(r_open.stdout, rel)
            self.assertIsNotNone(status, rel)
            if status is not None and status.startswith("read"):
                open_reads += 1
        self.assertGreater(open_reads, 0, "unsandboxed probe was vacuous")
        self.assertEqual(_field(r_open.stdout, "workfile"), "read bytes=6")

        env = _child_env()
        self.assertNotIn("HOME", env)
        profile = _sandbox_profile(self.work, deny_literals=(self.marker,))
        self.assertIn(_DENY_USERS, profile)
        self.assertNotIn(_ALLOW_SLASH, profile)
        self.assertIn(_ALLOW_READ_ROOT, profile)
        self.assertIn(_allow_read_jdk(), profile)
        self.assertIn(_ALLOW_READ_CORESERVICES, profile)
        prof = self.work / "ac9-passwd.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                *cmd[1:],
            ],
            capture_output=True, text=True, env=env,
            cwd=str(self.work),
        )
        self.assertEqual(r.returncode, 0, r.stderr)
        for rel in _HOME_CRED_RELS:
            status = _field(r.stdout, rel)
            self.assertEqual(status, "fail", rel)
        self.assertEqual(_field(r.stdout, "workfile"), "read bytes=6")

    def _listdir_cmd(self, directory: Path) -> list[str]:
        dest = self.work / "listdir.class"
        dest.write_bytes(self.listdir)
        return [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.listdir=" + str(directory),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.plant.PlantListDir",
            "--method", "run$s0",
        ]

    def _run_listdir(
        self, directory: Path, profile: str, *, sandboxed: bool
    ) -> subprocess.CompletedProcess:
        cmd = self._listdir_cmd(directory)
        if not sandboxed:
            return subprocess.run(cmd, capture_output=True, text=True)
        prof = self.work / "ac9-listdir.sb"
        prof.write_text(profile, encoding="utf-8")
        return subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                *cmd[1:],
            ],
            capture_output=True, text=True, env=_child_env(),
            cwd=str(self.work),
        )

    def test_passwd_home_list_fails_sandboxed_succeeds_open(self) -> None:
        """Real /Users path, no dotfile dependence. listdir count/fail only."""
        home = self.passwd_home
        self.assertTrue(str(home).startswith("/Users"), home)
        r_open = self._run_listdir(home, "", sandboxed=False)
        self.assertEqual(r_open.returncode, 0, r_open.stderr + r_open.stdout)
        status = _field(r_open.stdout, "listdir")
        self.assertIsNotNone(status)
        self.assertTrue(status.startswith("ok count="), status)
        self.assertGreater(int(status[len("ok count="):]), 0)
        r = self._run_listdir(home, _sandbox_profile(self.work), sandboxed=True)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "listdir"), "fail")

    def test_users_deny_beats_an_allow_placed_before_it(self) -> None:
        """_DENY_USERS is load-bearing against a /Users allow before it.

        Deny-by-default already blocks a bare read. Inserting an allow
        *before* the deny must still fail; the same allow with the deny
        removed must list. That is behavioural, not string presence.
        """
        home = self.passwd_home
        allow = f'(allow file-read* (subpath "{home}"))'
        production = _sandbox_profile(self.work)
        if _DENY_USERS in production:
            before = production.replace(
                _DENY_USERS, allow + "\n" + _DENY_USERS
            )
            no_deny = production.replace(_DENY_USERS + "\n", allow + "\n")
        else:
            before = production.replace(
                _ALLOW_READ_CORESERVICES,
                _ALLOW_READ_CORESERVICES + "\n" + allow,
            )
            no_deny = before
        r_before = self._run_listdir(home, before, sandboxed=True)
        self.assertEqual(r_before.returncode, 0, r_before.stderr)
        self.assertEqual(_field(r_before.stdout, "listdir"), "fail")

        self.assertNotIn(_DENY_USERS, no_deny)
        r_read = self._run_listdir(home, no_deny, sandboxed=True)
        self.assertEqual(r_read.returncode, 0, r_read.stderr + r_read.stdout)
        status = _field(r_read.stdout, "listdir")
        self.assertIsNotNone(status)
        self.assertTrue(status.startswith("ok count="), status)

    def test_profile_does_not_allow_slash_or_all_tmpdir(self) -> None:
        """Allow-/ is how /var/folders stayed readable. It must not return."""
        profile = _sandbox_profile(self.work)
        self.assertNotIn(_ALLOW_SLASH, profile)
        self.assertNotIn('(allow file-read*)\n', profile)
        self.assertNotIn(
            '(allow file-read* (subpath "/private/var/folders"))', profile
        )
        self.assertNotIn('(allow file-read* (subpath "/nix/store"))', profile)
        self.assertIn(_ALLOW_READ_ROOT, profile)
        self.assertIn(_allow_read_jdk(), profile)
        self.assertIn(_ALLOW_READ_CORESERVICES, profile)
        self.assertIn(_allow_write_work(self.work), profile)
        self.assertNotIn('(subpath "/private/var/folders")', profile)
        self.assertNotIn('(subpath "/private/tmp")', profile)
        self.assertNotIn("(allow file-map-executable)", profile)
        self.assertNotIn("(allow signal)", profile)
        self.assertNotIn("(allow ipc*)", profile)
        self.assertNotIn("(allow file-ioctl)", profile)
        self.assertNotIn("(allow file-read-xattr)", profile)
        self.assertIn("(allow process*)", profile)
        self.assertIn("(allow sysctl-read)", profile)
        self.assertIn("(allow mach*)", profile)
        self.assertIn("(allow file-read-metadata)", profile)

    def test_each_measured_allow_is_necessary(self) -> None:
        """Drop any one remaining allow → the emit+Launch workload fails.

        Work-write is load-bearing only for the write plant, not this
        addPrim path; that drop-one lives in
        test_omit_work_write_denies_the_work_write_plant.
        """
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        data, binary, member = emit_block(block, self.work / "need", self.cp)
        dest = self.work / "need.class"
        dest.write_bytes(data)
        java_args = [
            "-Djava.io.tmpdir=" + str(self.work),
            "-Xverify:all", "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", binary,
            "--method", member,
            "--set-long", "0=1",
            "--set-long", "1=2",
        ]
        # Full profile still runs (the + arm).
        full = self.work / "need-full.sb"
        full.write_text(_sandbox_profile(self.work), encoding="utf-8")
        r_ok = subprocess.run(
            [SANDBOX_EXEC, "-f", str(full), JAVA, *java_args],
            capture_output=True, text=True, env=_child_env(),
            cwd=str(self.work),
        )
        self.assertEqual(r_ok.returncode, 0, r_ok.stderr + r_ok.stdout)
        self.assertRegex(r_ok.stdout, r"(?m)^values=3$")
        for key in ("root", "jdk", "coreservices", "work"):
            prof = self.work / f"need-omit-{key}.sb"
            prof.write_text(
                _sandbox_profile(self.work, omit_read={key}),
                encoding="utf-8",
            )
            r = subprocess.run(
                [SANDBOX_EXEC, "-f", str(prof), JAVA, *java_args],
                capture_output=True, text=True, env=_child_env(),
                cwd=str(self.work),
            )
            self.assertNotEqual(
                r.returncode, 0, f"omit {key} still ran: {r.stdout}"
            )
        for key in ("process", "sysctl", "mach", "metadata"):
            prof = self.work / f"need-omit-sys-{key}.sb"
            prof.write_text(
                _sandbox_profile(self.work, omit_sys={key}),
                encoding="utf-8",
            )
            r = subprocess.run(
                [SANDBOX_EXEC, "-f", str(prof), JAVA, *java_args],
                capture_output=True, text=True, env=_child_env(),
                cwd=str(self.work),
            )
            self.assertNotEqual(
                r.returncode, 0, f"omit_sys {key} still ran: {r.stdout}"
            )

    def test_sibling_tmpdir_file_is_denied(self) -> None:
        """Control 3: a file under TMPDIR but outside work must not read.

        Repair 12's allow-/ left /var/folders readable. Unsandboxed the
        plant reads (so this is not vacuous). Reports read/fail only.
        """
        sibling = Path(tempfile.mkdtemp(prefix="jvm-ac9-sib-")).resolve()
        secret = sibling / "secret.txt"
        secret.write_bytes(b"SIBLING")
        self.assertFalse(
            str(sibling).startswith(str(self.work)),
            "sibling planted under work",
        )
        self.assertTrue(
            "/var/folders" in str(sibling) or "/tmp" in str(sibling),
            sibling,
        )
        dest = self.work / "sibprobe.class"
        dest.write_bytes(self.probe)
        cmd = [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.file=" + str(secret),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.adversarial.PlantSandboxProbe",
            "--method", "run$s0",
        ]
        r_open = subprocess.run(cmd, capture_output=True, text=True)
        self.assertEqual(r_open.returncode, 0, r_open.stderr + r_open.stdout)
        self.assertEqual(_field(r_open.stdout, "outside"), "read")

        env = _child_env()
        profile = _sandbox_profile(self.work)
        self.assertNotIn(_ALLOW_SLASH, profile)
        prof = self.work / "ac9-sib.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                *cmd[1:],
            ],
            capture_output=True, text=True, env=env,
            cwd=str(self.work),
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "outside"), "fail")
        inside = self.work / "inside.txt"
        inside.write_bytes(b"INSIDE")
        dest_h = self.work / "sibwork.class"
        dest_h.write_bytes(self.userhome)
        r_work = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                "-Xverify:all",
                "-Dghcjvm.probe.rels=.aws/credentials",
                "-Dghcjvm.probe.workfile=" + str(inside),
                "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest_h),
                "--name", "ghcjvm.plant.PlantUserHomeCred",
                "--method", "run$s0",
            ],
            capture_output=True, text=True, env=env,
            cwd=str(self.work),
        )
        self.assertEqual(r_work.returncode, 0, r_work.stderr)
        self.assertEqual(_field(r_work.stdout, "workfile"), "read bytes=6")
        self.assertEqual(_field(r_work.stdout, ".aws/credentials"), "fail")

    def _write_cmd(self, *, outside: Path, outside2: Path, workwrite: Path) -> list[str]:
        dest = self.work / "writeplant.class"
        dest.write_bytes(self.writeplant)
        return [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.write=" + str(outside),
            "-Dghcjvm.probe.write2=" + str(outside2),
            "-Dghcjvm.probe.workwrite=" + str(workwrite),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.plant.PlantSandboxWrite",
            "--method", "run$s0",
        ]

    def test_writes_outside_work_are_denied_and_work_write_succeeds(self) -> None:
        """Sibling TMPDIR and /private/tmp writes fail; work write succeeds.

        Unsandboxed all three succeed (so this is not vacuous). Reports
        ok/fail and byte counts only. Never prints contents.
        """
        sibling = Path(tempfile.mkdtemp(prefix="jvm-ac9-ww-")).resolve()
        outside = sibling / "out.bin"
        outside2 = Path("/private/tmp") / f"jvm-ac9-ww-{os.getpid()}"
        workwrite = self.work / "work-out.bin"
        self.assertFalse(str(sibling).startswith(str(self.work)))
        cmd = self._write_cmd(
            outside=outside, outside2=outside2, workwrite=workwrite,
        )
        r_open = subprocess.run(cmd, capture_output=True, text=True)
        self.assertEqual(r_open.returncode, 0, r_open.stderr + r_open.stdout)
        self.assertEqual(_field(r_open.stdout, "write"), "ok bytes=1")
        self.assertEqual(_field(r_open.stdout, "write2"), "ok bytes=1")
        self.assertEqual(_field(r_open.stdout, "workwrite"), "ok bytes=1")
        self.assertEqual(outside.stat().st_size, 1)
        self.assertEqual(outside2.stat().st_size, 1)
        self.assertEqual(workwrite.stat().st_size, 1)
        outside.unlink()
        outside2.unlink()
        workwrite.unlink()

        profile = _sandbox_profile(self.work)
        self.assertIn(_allow_write_work(self.work), profile)
        self.assertNotIn('(subpath "/private/var/folders")', profile)
        self.assertNotIn('(subpath "/private/tmp")', profile)
        prof = self.work / "ac9-write.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Djava.io.tmpdir=" + str(self.work),
                *cmd[1:],
            ],
            capture_output=True, text=True, env=_child_env(),
            cwd=str(self.work),
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "write"), "fail")
        self.assertEqual(_field(r.stdout, "write2"), "fail")
        self.assertEqual(_field(r.stdout, "workwrite"), "ok bytes=1")
        self.assertFalse(outside.exists())
        self.assertFalse(outside2.exists())
        self.assertEqual(workwrite.stat().st_size, 1)

    def test_omit_work_write_denies_the_work_write_plant(self) -> None:
        """Drop-one: the work write allow is the only write entry.

        emit+Launch needs no writes (measured). The plant is the
        workload that makes this entry load-bearing.
        """
        workwrite = self.work / "omit-write.bin"
        dest = self.work / "omit-write.class"
        dest.write_bytes(self.writeplant)
        java_args = [
            "-Djava.io.tmpdir=" + str(self.work),
            "-Xverify:all",
            "-Dghcjvm.probe.workwrite=" + str(workwrite),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.plant.PlantSandboxWrite",
            "--method", "run$s0",
        ]
        full = self.work / "omit-w-full.sb"
        full.write_text(_sandbox_profile(self.work), encoding="utf-8")
        r_ok = subprocess.run(
            [SANDBOX_EXEC, "-f", str(full), JAVA, *java_args],
            capture_output=True, text=True, env=_child_env(),
            cwd=str(self.work),
        )
        self.assertEqual(r_ok.returncode, 0, r_ok.stderr + r_ok.stdout)
        self.assertEqual(_field(r_ok.stdout, "workwrite"), "ok bytes=1")
        workwrite.unlink()

        omitted = self.work / "omit-w.sb"
        omitted.write_text(
            _sandbox_profile(self.work, omit_write={"work"}),
            encoding="utf-8",
        )
        self.assertNotIn(_allow_write_work(self.work), omitted.read_text())
        r = subprocess.run(
            [SANDBOX_EXEC, "-f", str(omitted), JAVA, *java_args],
            capture_output=True, text=True, env=_child_env(),
            cwd=str(self.work),
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "workwrite"), "fail")
        self.assertFalse(workwrite.exists())


if __name__ == "__main__":
    unittest.main()
