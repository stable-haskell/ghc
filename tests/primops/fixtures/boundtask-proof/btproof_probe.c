/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Bound-task pthread/TLS acceptance probe implementation.
 *
 * See btproof_probe.h for the contract. Synchronization: one mutex for
 * the thread registry; one mutex+cond per gate; lock-free _Atomic
 * counters (sequential consistency) for waiter/overlap snapshots.
 */
#define _POSIX_C_SOURCE 200809L

#include "btproof_probe.h"

#include <errno.h>
#include <limits.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stddef.h>
#include <string.h>
#include <time.h>

/* --- thread registry ------------------------------------------------ */

static pthread_mutex_t g_reg_mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_t g_reg[BTPROOF_MAX_THREADS];
static int g_reg_count = 0; /* guarded by g_reg_mutex */

int btproof_abi_version(void)
{
    return BTPROOF_ABI_VERSION;
}

int btproof_self_id(void)
{
    pthread_t self = pthread_self();
    int id = -1;

    if (pthread_mutex_lock(&g_reg_mutex) != 0) {
        errno = EAGAIN;
        return -1;
    }
    for (int i = 0; i < g_reg_count; i++) {
        if (pthread_equal(self, g_reg[i])) {
            id = i;
            break;
        }
    }
    if (id < 0) {
        if (g_reg_count >= BTPROOF_MAX_THREADS) {
            (void)pthread_mutex_unlock(&g_reg_mutex);
            errno = EAGAIN;
            return -1;
        }
        id = g_reg_count;
        g_reg[g_reg_count] = self;
        g_reg_count++;
    }
    (void)pthread_mutex_unlock(&g_reg_mutex);
    return id;
}

/* --- thread-local cell ----------------------------------------------- */

static _Thread_local unsigned long long t_tls;

void btproof_tls_set(unsigned long long value)
{
    t_tls = value;
}

unsigned long long btproof_tls_get(void)
{
    return t_tls;
}

/* --- sleep ------------------------------------------------------------ */

int btproof_sleep_ms(unsigned ms)
{
    struct timespec req;
    req.tv_sec = (time_t)(ms / 1000u);
    req.tv_nsec = (long)((ms % 1000u) * 1000000u);
    while (nanosleep(&req, &req) != 0) {
        if (errno != EINTR) {
            return -1;
        }
    }
    return 0;
}

/* --- errno injection --------------------------------------------------- */

int btproof_fail_errno(int err)
{
    errno = err < 0 ? EINVAL : err;
    return -1;
}

/* --- gates -------------------------------------------------------------- */

struct bt_gate {
    pthread_mutex_t mutex;
    pthread_cond_t cond;
    int opened;
    atomic_int entered;
};

static struct bt_gate g_gates[BTPROOF_GATES] = {
    { PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, ATOMIC_VAR_INIT(0) },
    { PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, ATOMIC_VAR_INIT(0) },
    { PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, ATOMIC_VAR_INIT(0) },
    { PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, ATOMIC_VAR_INIT(0) },
};

static int bt_gate_valid(int g)
{
    return g >= 0 && g < BTPROOF_GATES;
}

int btproof_gate_wait(int g, int timeout_ms)
{
    struct timespec deadline;
    struct bt_gate *gate;
    int rc;

    if (!bt_gate_valid(g) || timeout_ms < 0) {
        errno = EINVAL;
        return -1;
    }
    gate = &g_gates[g];
    if (clock_gettime(CLOCK_REALTIME, &deadline) != 0) {
        return -1;
    }
    deadline.tv_sec += (time_t)(timeout_ms / 1000);
    deadline.tv_nsec += (long)((timeout_ms % 1000) * 1000000);
    if (deadline.tv_nsec >= 1000000000L) {
        deadline.tv_sec += 1;
        deadline.tv_nsec -= 1000000000L;
    }
    rc = pthread_mutex_lock(&gate->mutex);
    if (rc != 0) {
        errno = rc;
        return -1;
    }
    atomic_fetch_add_explicit(&gate->entered, 1, memory_order_seq_cst);
    while (!gate->opened) {
        rc = pthread_cond_timedwait(&gate->cond, &gate->mutex, &deadline);
        if (rc == ETIMEDOUT) {
            atomic_fetch_sub_explicit(&gate->entered, 1, memory_order_seq_cst);
            (void)pthread_mutex_unlock(&gate->mutex);
            return 1;
        }
        if (rc != 0) {
            atomic_fetch_sub_explicit(&gate->entered, 1, memory_order_seq_cst);
            (void)pthread_mutex_unlock(&gate->mutex);
            errno = rc;
            return -1;
        }
    }
    atomic_fetch_sub_explicit(&gate->entered, 1, memory_order_seq_cst);
    (void)pthread_mutex_unlock(&gate->mutex);
    return 0;
}

int btproof_gate_open(int g)
{
    struct bt_gate *gate;
    int rc;

    if (!bt_gate_valid(g)) {
        errno = EINVAL;
        return -1;
    }
    gate = &g_gates[g];
    rc = pthread_mutex_lock(&gate->mutex);
    if (rc != 0) {
        errno = rc;
        return -1;
    }
    gate->opened = 1;
    rc = pthread_cond_broadcast(&gate->cond);
    (void)pthread_mutex_unlock(&gate->mutex);
    if (rc != 0) {
        errno = rc;
        return -1;
    }
    return 0;
}

int btproof_gate_entered(int g)
{
    if (!bt_gate_valid(g)) {
        errno = EINVAL;
        return -1;
    }
    return atomic_load_explicit(&g_gates[g].entered, memory_order_seq_cst);
}

int btproof_gate_reset(int g)
{
    struct bt_gate *gate;
    int rc;

    if (!bt_gate_valid(g)) {
        errno = EINVAL;
        return -1;
    }
    gate = &g_gates[g];
    rc = pthread_mutex_lock(&gate->mutex);
    if (rc != 0) {
        errno = rc;
        return -1;
    }
    gate->opened = 0;
    (void)pthread_mutex_unlock(&gate->mutex);
    return 0;
}

/* --- overlap accounting ------------------------------------------------- */

static atomic_int g_ov_depth = ATOMIC_VAR_INIT(0);
static atomic_int g_ov_max = ATOMIC_VAR_INIT(0);

int btproof_overlap_enter(void)
{
    int depth = atomic_fetch_add_explicit(&g_ov_depth, 1, memory_order_seq_cst) + 1;
    int seen = atomic_load_explicit(&g_ov_max, memory_order_seq_cst);
    while (depth > seen) {
        if (atomic_compare_exchange_weak_explicit(
                &g_ov_max, &seen, depth,
                memory_order_seq_cst, memory_order_seq_cst)) {
            break;
        }
    }
    return depth;
}

int btproof_overlap_leave(void)
{
    (void)atomic_fetch_sub_explicit(&g_ov_depth, 1, memory_order_seq_cst);
    return atomic_load_explicit(&g_ov_max, memory_order_seq_cst);
}

int btproof_overlap_max(void)
{
    return atomic_load_explicit(&g_ov_max, memory_order_seq_cst);
}

void btproof_overlap_reset(void)
{
    atomic_store_explicit(&g_ov_depth, 0, memory_order_seq_cst);
    atomic_store_explicit(&g_ov_max, 0, memory_order_seq_cst);
}

/* --- caller-owned span fill ---------------------------------------------- */

int btproof_fill(unsigned char *out, unsigned cap, unsigned char byte)
{
    if (out == NULL || cap == 0u || cap - 1u > (unsigned)INT_MAX) {
        errno = EINVAL;
        return -1;
    }
    if (cap > 1u) {
        (void)memset(out, (int)byte, (size_t)(cap - 1u));
    }
    out[cap - 1u] = 0;
    return (int)(cap - 1u);
}
