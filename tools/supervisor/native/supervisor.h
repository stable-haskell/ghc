/* SPDX-License-Identifier: Apache-2.0 */
/*
 * ghcjvm compiler supervisor: protocol constants (Goal 0028, adopted
 * compiler-owned seam).
 *
 * The supervisor is the process the integrator launches (via
 * ProcessBuilder-equivalent wiring, integrator-owned) as:
 *
 *   supervisor --timeout-ms N --cpu-seconds M -- ABSOLUTE_TOOL ARGS...
 *
 * It forks the tool into its own session (setsid) and owns the whole
 * lifetime: READY handshake on a CLOEXEC status pipe, terminal waitid
 * observation WITHOUT reaping, group kill of the PROVEN pgid only while
 * the child pid is still unreaped/reserved, then the reap. Sole reaper:
 * SIGCHLD is never auto-reaped (no SA_NOCLDWAIT anywhere).
 *
 * Exit vocabulary (this header is the single definition; the C tests
 * under test/ include it so expectations cannot drift):
 */
#ifndef GHCJVM_SUPERVISOR_H
#define GHCJVM_SUPERVISOR_H

/* Single READY byte the forked child writes pre-exec (ASCII 'R'). */
#define SUPERVISOR_READY_BYTE 0x52

/*
 * Exec-failure byte (ASCII 'E'). The child keeps the status-pipe write
 * end open across exec (CLOEXEC closes it on success) and, only when
 * execv returns (failure: bad path, ENOENT, EACCES, ...), appends this
 * byte before exiting. The parent therefore observes:
 *   [0x52]        -> the tool started; numeric status is the tool's own
 *   [0x52, 0x45]  -> exec failed; nothing ran (supervisor reports 126
 *                    with an explicit diagnostic, never bare 127)
 *   anything else -> pre-READY death or protocol violation (126)
 * A numeric supervisor exit of 127 hence always means the tool itself
 * ran and exited 127; exec failure is never reported as 127.
 */
#define SUPERVISOR_EXEC_FAILED_BYTE 0x45

/* Wall-clock deadline exceeded (tool group SIGKILLed, reaped). */
#define SUPERVISOR_EXIT_TIMEOUT 124

/* Control-stdin EOF, or SIGTERM/SIGINT delivered to the supervisor
 * itself (tool group SIGKILLed, reaped). */
#define SUPERVISOR_EXIT_CANCELLED 125

/* Supervisor-side failure: usage, launch, status-pipe protocol
 * violation, drain refusal, or reap failure. */
#define SUPERVISOR_EXIT_ERROR 126

/*
 * The forked child's internal exit status when execv returns without
 * running anything. This numeric value is NOT what the supervisor
 * reports for exec failure: the parent sees the [0x52, 0x45] pipe
 * sequence first and reports SUPERVISOR_EXIT_ERROR (126) with an
 * explicit "tool exec failed" diagnostic. Kept so the pre-exec child
 * exit path has a named constant; never emitted by the supervisor.
 */
#define SUPERVISOR_CHILD_EXEC_FAILED 127

/* Tool outcome mapping (raw wait status is always preserved on
 * stderr first): tool exit N -> N; tool death by signal S -> 128+S. */

#endif /* GHCJVM_SUPERVISOR_H */
