/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Exec-failure protocol test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-exec-failure \
 *     jvm/compiler/native/test/exec_failure.c
 *
 * Run (NOT run by the author: source-only slice):
 *   SUPERVISOR_BIN=/path/to/supervisor /tmp/sup-exec-failure
 *   or pass the binary as argv[1].
 *
 * Contract: the supervisor distinguishes launch failure from tool
 * outcome on the status pipe ([0x52] vs [0x52, 0x45]):
 * (a) tool `/nonexistent-absolute-path-xyz` (absolute, so argv shape
 *     is valid, but execv must fail): supervisor exits
 *     SUPERVISOR_EXIT_ERROR (126) with a "tool exec failed"
 *     diagnostic on stderr. Never a bare 127.
 * (b) tool `/bin/sh -c 'exit 127'` (runs, exits 127 itself):
 *     supervisor exits 127, proving numeric 127 unambiguously means
 *     the tool ran and exited 127.
 * Supervisor stderr is captured to an owned temp file per case and
 * the case-(a) diagnostic assertion is exact (substring match on the
 * file bytes). No network, owned temp dir only, alarm(30) watchdog.
 */
#include "../supervisor.h"

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

static int join_checked(char *out, size_t cap, const char *a,
    const char *b)
{
    int n = snprintf(out, cap, "%s%s", a, b);

    if (n < 0 || (size_t)n >= cap) {
        return -1;
    }
    return 0;
}

/* Run one supervisor case with stderr captured to errpath. Returns the
 * supervisor exit code, or -1 on harness failure. */
static int run_case(const char *sup, const char *errpath, int ctl,
    char *const args[])
{
    pid_t p = fork();
    int status;

    if (p < 0) {
        perror("fork");
        return -1;
    }
    if (p == 0) {
        int fd = open(errpath, O_WRONLY | O_CREAT | O_TRUNC, 0600);
        if (fd < 0) {
            perror("open errpath");
            _exit(127);
        }
        if (dup2(fd, STDERR_FILENO) < 0) {
            perror("dup2 err");
            _exit(127);
        }
        (void)close(fd);
        (void)ctl;
        execv(sup, args);
        perror("execv supervisor");
        _exit(127);
    }
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            perror("waitpid");
            return -1;
        }
    }
    if (!WIFEXITED(status)) {
        fprintf(stderr, "exec_failure: supervisor did not exit\n");
        return -1;
    }
    return WEXITSTATUS(status);
}

static int file_contains(const char *path, const char *needle)
{
    FILE *f = fopen(path, "r");
    char *buf;
    long size;
    size_t n;
    size_t nlen;
    size_t i;
    int found = 0;

    if (f == NULL) {
        return -1;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        (void)fclose(f);
        return -1;
    }
    size = ftell(f);
    if (size < 0 || size > 65536) {
        (void)fclose(f);
        return -1;
    }
    if (fseek(f, 0, SEEK_SET) != 0) {
        (void)fclose(f);
        return -1;
    }
    buf = malloc((size_t)size + 1);
    if (buf == NULL) {
        (void)fclose(f);
        return -1;
    }
    n = fread(buf, 1, (size_t)size, f);
    (void)fclose(f);
    nlen = strlen(needle);
    for (i = 0; i + nlen <= n; i++) {
        if (memcmp(buf + i, needle, nlen) == 0) {
            found = 1;
            break;
        }
    }
    free(buf);
    return found;
}

/* Read a whole small file; *out malloc'd, *len set. 0 on success. */
static int read_all_bytes(const char *path, char **out, size_t *len)
{
    FILE *f = fopen(path, "rb");
    long size;
    char *buf;
    size_t n;

    if (f == NULL) {
        return -1;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        (void)fclose(f);
        return -1;
    }
    size = ftell(f);
    if (size < 0 || size > 65536) {
        (void)fclose(f);
        return -1;
    }
    if (fseek(f, 0, SEEK_SET) != 0) {
        (void)fclose(f);
        return -1;
    }
    buf = malloc((size_t)size + 1);
    if (buf == NULL) {
        (void)fclose(f);
        return -1;
    }
    n = fread(buf, 1, (size_t)size, f);
    (void)fclose(f);
    buf[n] = '\0';
    *out = buf;
    *len = n;
    return 0;
}

int main(int argc, char *argv[])
{
    const char *sup = getenv("SUPERVISOR_BIN");
    char dir[1024] = "/tmp/sup-ef-XXXXXX";
    char errpath[1088];
    int ctl[2];
    int rc;

    if (argc > 1 && argv[1] != NULL && argv[1][0] != '\0') {
        sup = argv[1];
    }
    if (sup == NULL) {
        fprintf(stderr, "exec_failure: set SUPERVISOR_BIN or pass argv[1]\n");
        return 2;
    }
    {
        const char *t = getenv("TMPDIR");
        if (t != NULL && t[0] != '\0') {
            if (join_checked(dir, sizeof(dir), t, "/sup-ef-XXXXXX")
                != 0) {
                fprintf(stderr, "exec_failure: TMPDIR too long;"
                    " using /tmp\n");
                memcpy(dir, "/tmp/sup-ef-XXXXXX",
                    sizeof("/tmp/sup-ef-XXXXXX"));
            }
        }
    }
    if (mkdtemp(dir) == NULL) {
        perror("mkdtemp");
        return 2;
    }
    alarm(30);
    if (join_checked(errpath, sizeof(errpath), dir, "/stderr.txt")
        != 0) {
        fprintf(stderr, "exec_failure: err path too long\n");
        return 2;
    }
    if (pipe(ctl) != 0) {
        perror("pipe");
        return 2;
    }
    if (dup2(ctl[0], STDIN_FILENO) < 0) {
        perror("dup2");
        return 2;
    }
    (void)close(ctl[0]);
    /* ctl[1] stays open for the whole test: control stdin never EOFs. */

    /* Case (a): absolute but nonexistent tool -> 126 + honest diag. */
    {
        char *const args[] = {
            (char *)sup,
            (char *)"--timeout-ms", (char *)"10000",
            (char *)"--cpu-seconds", (char *)"0",
            (char *)"--",
            (char *)"/nonexistent-absolute-path-xyz",
            NULL
        };
        rc = run_case(sup, errpath, ctl[1], args);
        if (rc != SUPERVISOR_EXIT_ERROR) {
            fprintf(stderr, "exec_failure: FAIL case-a exit=%d (want %d)\n",
                rc, SUPERVISOR_EXIT_ERROR);
            (void)close(ctl[1]);
            return 1;
        }
        rc = file_contains(errpath, "tool exec failed");
        if (rc != 1) {
            fprintf(stderr, "exec_failure: FAIL case-a missing"
                " 'tool exec failed' diagnostic\n");
            (void)close(ctl[1]);
            return 1;
        }
        /* Full-stderr discriminator: EXACTLY the one honest line, no
         * more. A stub faking 126 with chatter (or silence plus a
         * lucky substring) fails here. */
        {
            char *all = NULL;
            size_t alen = 0;
            static const char want[] = "supervisor: tool exec failed;"
                " nothing ran (not tool exit 127)\n";
            if (read_all_bytes(errpath, &all, &alen) != 0) {
                fprintf(stderr, "exec_failure: FAIL cannot read"
                    " case-a stderr\n");
                (void)close(ctl[1]);
                return 2;
            }
            if (alen != sizeof(want) - 1 || memcmp(all, want, alen)
                != 0) {
                fprintf(stderr, "exec_failure: FAIL case-a stderr not"
                    " exact (got %lu bytes: %s)\n",
                    (unsigned long)alen, all);
                free(all);
                (void)close(ctl[1]);
                return 1;
            }
            free(all);
        }
    }

    /* Case (b): tool runs and exits 127 itself -> numeric 127. */
    {
        char *const args[] = {
            (char *)sup,
            (char *)"--timeout-ms", (char *)"10000",
            (char *)"--cpu-seconds", (char *)"0",
            (char *)"--",
            (char *)"/bin/sh", (char *)"-c", (char *)"exit 127",
            NULL
        };
        rc = run_case(sup, errpath, ctl[1], args);
        if (rc != 127) {
            fprintf(stderr, "exec_failure: FAIL case-b exit=%d"
                " (want 127)\n", rc);
            (void)close(ctl[1]);
            return 1;
        }
        /* Full-stderr discriminator: the raw terminal status must be
         * preserved exactly (CLD_EXITED=1, status 127). */
        {
            char *all = NULL;
            size_t alen = 0;
            static const char want[] = "supervisor: tool-terminal"
                " si_code si_status 1 127\n";
            if (read_all_bytes(errpath, &all, &alen) != 0) {
                fprintf(stderr, "exec_failure: FAIL cannot read"
                    " case-b stderr\n");
                (void)close(ctl[1]);
                return 2;
            }
            if (alen != sizeof(want) - 1 || memcmp(all, want, alen)
                != 0) {
                fprintf(stderr, "exec_failure: FAIL case-b stderr not"
                    " exact (got %lu bytes: %s)\n",
                    (unsigned long)alen, all);
                free(all);
                (void)close(ctl[1]);
                return 1;
            }
            free(all);
        }
    }

    (void)close(ctl[1]);
    printf("exec_failure: PASS nonexec->126+diag, tool127->127\n");
    return 0;
}
