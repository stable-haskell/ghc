/* SPDX-License-Identifier: Apache-2.0 */
/*
 * In-process process census for the supervisor tests (Goal 0028).
 *
 * Rationale: exec-based listing (ps/pgrep) is unavailable in
 * locked-down execution environments (sandboxed runs deny those
 * execs: "/bin/ps: Operation not permitted"), while in-process
 * sysctl(CTL_KERN, KERN_PROC, ...) works. This header gives the tests
 * one portable census API: Darwin uses sysctl in-process, other
 * hosts keep the popen("ps ...") census.
 *
 * Marker matching notes: a tool argv on Darwin is a NUL-separated
 * args block, so a two-word marker like "sleep 61" is matched as
 * comm == "sleep" plus the duration word present in the args block.
 * Only same-uid readable processes are considered: a process whose
 * args cannot be fetched (other uid, zombie) cannot be our residue --
 * survivors of our tools run as us -- except zombies, which the
 * residue census counts by comm+state (a zombie is dead; the
 * kill()-ESRCH probes and the reap test own the reaping proof).
 */
#ifndef GHCJVM_PROC_CENSUS_H
#define GHCJVM_PROC_CENSUS_H

#include <string.h>

#if defined(__APPLE__)
#include <stdlib.h>
#include <sys/sysctl.h>
#endif
#include <stdio.h>
#include <sys/types.h>
#include <sys/wait.h>

/* Each test uses only half of this API (marker xor residue), so
 * every helper tolerates being unused in a given TU. */
#if defined(__GNUC__) || defined(__clang__)
#define CENSUS_MAYBE_UNUSED __attribute__((unused))
#else
#define CENSUS_MAYBE_UNUSED
#endif

#if defined(__APPLE__)

/*
 * Fetch the argv block of pid into *out (malloc'd) + *len. 0 ok.
 * Layout (KERN_PROCARGS): int argc, NUL-terminated exec path, then
 * argv[0..argc-1] NUL-separated, then env. Zombies and foreign-uid
 * processes fail here: callers skip them (documented above).
 */
static CENSUS_MAYBE_UNUSED int census_args_of(int pid, char **out, size_t *len)
{
    int mib[3] = { CTL_KERN, KERN_PROCARGS, pid };
    size_t n = 0;
    char *buf;

    if (sysctl(mib, 3, NULL, &n, NULL, 0) != 0 || n == 0
        || n > 1048576) {
        return -1;
    }
    buf = malloc(n);
    if (buf == NULL) {
        return -1;
    }
    if (sysctl(mib, 3, buf, &n, NULL, 0) != 0) {
        free(buf);
        return -1;
    }
    *out = buf;
    *len = n;
    return 0;
}

static CENSUS_MAYBE_UNUSED size_t census_strnlen(const char *s, size_t cap)
{
    size_t i = 0;
    while (i < cap && s[i] != '\0') {
        i++;
    }
    return i;
}

/* Exact argv-word match (env never consulted: only argv[0..argc-1]
 * are walked, so env bleed-through cannot false-positive). */
static CENSUS_MAYBE_UNUSED int census_argv_has_word(const char *buf, size_t len,
    const char *word)
{
    int argc = 0;
    size_t off;
    size_t pathlen;
    int i;

    if (buf == NULL || word == NULL || len < sizeof(int)) {
        return 0;
    }
    memcpy(&argc, buf, sizeof(int));
    if (argc < 0 || argc > 4096) {
        return 0;
    }
    pathlen = census_strnlen(buf + sizeof(int), len - sizeof(int));
    off = sizeof(int) + pathlen + 1;
    for (i = 0; i < argc; i++) {
        size_t elen;
        if (off >= len) {
            break;
        }
        elen = census_strnlen(buf + off, len - off);
        if (off + elen >= len) {
            /* Unterminated tail: malformed block, stop. */
            break;
        }
        if (strcmp(buf + off, word) == 0) {
            return 1;
        }
        off += elen + 1;
    }
    return 0;
}

/*
 * Returns 1 when any process with comm == comm_name has arg_word in
 * its argv block, 0 when absent, -1 when the census cannot be taken.
 * (comm,arg split because argv is NUL-separated: "sleep 61" never
 * appears with a space on Darwin.)
 */
static CENSUS_MAYBE_UNUSED int census_comm_arg_present(const char *comm_name,
    const char *arg_word)
{
    int mib[4] = { CTL_KERN, KERN_PROC, KERN_PROC_ALL, 0 };
    size_t n = 0;
    char *raw = NULL;
    size_t count;
    size_t i;
    int found = 0;

    if (comm_name == NULL || arg_word == NULL) {
        return -1;
    }
    if (sysctl(mib, 4, NULL, &n, NULL, 0) != 0 || n == 0) {
        return -1;
    }
    raw = malloc(n);
    if (raw == NULL) {
        return -1;
    }
    if (sysctl(mib, 4, raw, &n, NULL, 0) != 0) {
        free(raw);
        return -1;
    }
    count = n / sizeof(struct kinfo_proc);
    for (i = 0; i < count; i++) {
        struct kinfo_proc *kp =
            (struct kinfo_proc *)(raw + i * sizeof(*kp));
        char *args = NULL;
        size_t alen = 0;

        if (kp->kp_proc.p_stat == SZOMB) {
            continue;
        }
        if (strcmp(kp->kp_proc.p_comm, comm_name) != 0) {
            continue;
        }
        if (census_args_of(kp->kp_proc.p_pid, &args, &alen) != 0) {
            continue;
        }
        if (census_argv_has_word(args, alen, arg_word)) {
            found = 1;
        }
        free(args);
        if (found) {
            break;
        }
    }
    free(raw);
    return found;
}

/*
 * Returns 1 when any live process command line contains marker
 * (marker is "sleep N": matched as comm sleep + duration word),
 * 0 when absent, -1 when unavailable.
 */
static CENSUS_MAYBE_UNUSED int census_marker_present(const char *marker)
{
    const char *word;

    if (marker == NULL) {
        return -1;
    }
    if (strncmp(marker, "sleep ", 6) != 0 || marker[6] == '\0') {
        return -1;
    }
    word = marker + 6;
    return census_comm_arg_present("sleep", word);
}

/*
 * Supervisor residue: *supers counts live comm-"supervisor"
 * processes with an exact "--timeout-ms" argv word; *zombies counts
 * zombie-state processes with comm "supervisor". 0 on a completed
 * census, -1 when the census cannot be taken.
 */
static CENSUS_MAYBE_UNUSED int census_supervisor_residue(int *supers, int *zombies)
{
    int mib[4] = { CTL_KERN, KERN_PROC, KERN_PROC_ALL, 0 };
    size_t n = 0;
    char *raw = NULL;
    size_t count;
    size_t i;

    if (supers == NULL || zombies == NULL) {
        return -1;
    }
    *supers = 0;
    *zombies = 0;
    if (sysctl(mib, 4, NULL, &n, NULL, 0) != 0 || n == 0) {
        return -1;
    }
    raw = malloc(n);
    if (raw == NULL) {
        return -1;
    }
    if (sysctl(mib, 4, raw, &n, NULL, 0) != 0) {
        free(raw);
        return -1;
    }
    count = n / sizeof(struct kinfo_proc);
    for (i = 0; i < count; i++) {
        struct kinfo_proc *kp =
            (struct kinfo_proc *)(raw + i * sizeof(*kp));
        if (strcmp(kp->kp_proc.p_comm, "supervisor") != 0) {
            continue;
        }
        if (kp->kp_proc.p_stat == SZOMB) {
            (*zombies)++;
            continue;
        }
        {
            char *args = NULL;
            size_t alen = 0;
            if (census_args_of(kp->kp_proc.p_pid, &args, &alen)
                != 0) {
                continue;
            }
            if (census_argv_has_word(args, alen,
                "--timeout-ms")) {
                (*supers)++;
            }
            free(args);
        }
    }
    free(raw);
    return 0;
}

#else /* non-Apple: popen("ps ...") census as before */

/* Returns 1 when marker appears in `ps -eo command`, 0 when absent,
 * -1 when the census cannot be taken. */
static CENSUS_MAYBE_UNUSED int census_marker_present(const char *marker)
{
    char line[1024];
    FILE *ps;
    int found = 0;
    int rc;

    if (marker == NULL) {
        return -1;
    }
    ps = popen("ps -eo command", "r");
    if (ps == NULL) {
        return -1;
    }
    while (fgets(line, sizeof(line), ps) != NULL) {
        if (strstr(line, marker) != NULL) {
            found = 1;
            break;
        }
    }
    rc = pclose(ps);
    if (rc == -1 || !WIFEXITED(rc) || WEXITSTATUS(rc) != 0) {
        return -1;
    }
    return found;
}

static CENSUS_MAYBE_UNUSED int census_supervisor_residue(int *supers, int *zombies)
{
    char line[1024];
    FILE *ps;
    int rc;

    if (supers == NULL || zombies == NULL) {
        return -1;
    }
    *supers = 0;
    *zombies = 0;
    ps = popen("ps -eo state,command", "r");
    if (ps == NULL) {
        return -1;
    }
    while (fgets(line, sizeof(line), ps) != NULL) {
        if (strstr(line, "supervisor --timeout-ms") != NULL) {
            (*supers)++;
        }
        if (line[0] == 'Z' && strstr(line, "supervisor") != NULL) {
            (*zombies)++;
        }
    }
    rc = pclose(ps);
    if (rc == -1 || !WIFEXITED(rc) || WEXITSTATUS(rc) != 0) {
        return -1;
    }
    return 0;
}

#endif /* defined(__APPLE__) */

#endif /* GHCJVM_PROC_CENSUS_H */
