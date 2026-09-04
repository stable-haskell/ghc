/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Goal 0001 FFM falsification spike -- controlled native library.
 *
 * Deliberately small and boring: every function is a fixed pure computation, a
 * bounded blocking loop with a caller-visible exit condition, or an explicit
 * callback driver. Nothing here reads process state that the harness cannot
 * observe, so a disagreement between this library and the Java side is always
 * an FFM/ABI fact rather than an environment fact.
 */
#include <errno.h>
#include <pthread.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

/* ---------------------------------------------------------------- layouts */

/* a has 4 bytes of tail padding before b; c has 6 bytes of tail padding. */
typedef struct { int32_t a; double b; int16_t c; } SpikeS;
/* 16 bytes: AAPCS64 returns this in x0/x1. */
typedef struct { int64_t hi; int64_t lo; } SpikePair;
/* homogeneous float aggregate: AAPCS64 returns this in v0..v3. */
typedef struct { double v[4]; } SpikeQuad;
/* 24 bytes, not an HFA: AAPCS64 returns this indirectly through x8. */
typedef struct { int64_t a; int64_t b; int64_t c; } SpikeBig;

typedef int32_t (*spike_cb)(int32_t);
typedef int32_t (*spike_tcb)(int64_t, int32_t);

/* ---------------------------------------------------------------- scalars */

int32_t spike_add_i32(int32_t a, int32_t b) { return a + b; }

int64_t spike_mix_i64(int8_t a, int16_t b, int32_t c, int64_t d) {
  return (int64_t)a * 1000000 + (int64_t)b * 1000 + (int64_t)c + d;
}

double spike_mix_fp(float a, double b) { return (double)a * 2.0 + b; }

uint64_t spike_hash_bytes(const char *p, int32_t n) {
  uint64_t h = 1469598103934665603ULL;
  int32_t i;
  for (i = 0; i < n; i++) {
    h ^= (uint64_t)(unsigned char)p[i];
    h *= 1099511628211ULL;
  }
  return h;
}

/* nine integer arguments: the ninth is passed on the stack under AAPCS64. */
int64_t spike_nine(int64_t a1, int64_t a2, int64_t a3, int64_t a4, int64_t a5,
                   int64_t a6, int64_t a7, int64_t a8, int64_t a9) {
  return a1 + 2 * a2 + 3 * a3 + 4 * a4 + 5 * a5 + 6 * a6 + 7 * a7 + 8 * a8 +
         9 * a9;
}

/* ------------------------------------------------------------- aggregates */

SpikeS spike_make_s(int32_t a, double b, int16_t c) {
  SpikeS s;
  s.a = a;
  s.b = b;
  s.c = c;
  return s;
}

double spike_sum_s(SpikeS s) { return (double)s.a + s.b + (double)s.c; }

SpikePair spike_pair(int64_t x) {
  SpikePair p;
  p.hi = x * 3;
  p.lo = x ^ 0x5555555555555555LL;
  return p;
}

int64_t spike_pair_sum(SpikePair p) { return p.hi + p.lo; }

SpikeQuad spike_quad(double s) {
  SpikeQuad q;
  q.v[0] = s;
  q.v[1] = s * 2.0;
  q.v[2] = s * 3.0;
  q.v[3] = s * 4.0;
  return q;
}

double spike_quad_sum(SpikeQuad q) {
  return q.v[0] + q.v[1] + q.v[2] + q.v[3];
}

SpikeBig spike_big(int64_t x) {
  SpikeBig b;
  b.a = x;
  b.b = x * x;
  b.c = -x;
  return b;
}

int64_t spike_big_sum(SpikeBig b) { return b.a + b.b + b.c; }

/* Reports this compiler's own view of the layouts so the Java MemoryLayout
 * can be compared against the C ABI rather than against a Java assumption. */
void spike_layout(int64_t *out) {
  out[0] = (int64_t)sizeof(SpikeS);
  out[1] = (int64_t)offsetof(SpikeS, a);
  out[2] = (int64_t)offsetof(SpikeS, b);
  out[3] = (int64_t)offsetof(SpikeS, c);
  out[4] = (int64_t)sizeof(SpikePair);
  out[5] = (int64_t)sizeof(SpikeQuad);
  out[6] = (int64_t)sizeof(SpikeBig);
  out[7] = (int64_t)_Alignof(SpikeS);
  out[8] = (int64_t)sizeof(void *);
  out[9] = (int64_t)sizeof(long);
}

/* ------------------------------------------------------------------ errno */

int32_t spike_set_errno(int32_t e) {
  errno = (int)e;
  return -1;
}

/* -------------------------------------------------- observable side effect */

static int64_t g_touch_calls = 0;

int32_t spike_touch(int32_t *p, int32_t v) {
  g_touch_calls++;
  if (p != NULL) *p = v;
  return v;
}

int64_t spike_touch_calls(void) { return g_touch_calls; }

/* -------------------------------------------------------------- callbacks */

int32_t spike_apply(spike_cb f, int32_t x) { return f(x); }

int32_t spike_apply_sum(spike_cb f, int32_t x) { return f(x) + f(x + 1); }

struct thread_arg {
  spike_cb f;
  int32_t x;
  int32_t r;
};

static void *thread_entry(void *p) {
  struct thread_arg *a = (struct thread_arg *)p;
  a->r = a->f(a->x);
  return NULL;
}

/* Calls f on a pthread this library created. The JVM has never seen this
 * thread; it is the FFI-003 "unrelated native thread". */
int32_t spike_call_on_thread(spike_cb f, int32_t x) {
  pthread_t t;
  struct thread_arg a;
  a.f = f;
  a.x = x;
  a.r = -1;
  if (pthread_create(&t, NULL, thread_entry, &a) != 0) return -2;
  pthread_join(t, NULL);
  return a.r;
}

/* ------------------------------------------------------------- long calls */

/* Blocks until *flag == want, or until the budget expires. Returns the flag
 * value on success and -1 on timeout. The exit condition is caller-visible,
 * so "the other fiber ran" is a causal precondition of returning, not a race. */
int32_t spike_block_until(int32_t *flag, int32_t want, int64_t budget_us) {
  int64_t waited = 0;
  for (;;) {
    int32_t v = __atomic_load_n(flag, __ATOMIC_ACQUIRE);
    if (v == want) return v;
    if (waited >= budget_us) return -1;
    usleep(200);
    waited += 200;
  }
}

/* Cooperatively cancellable work: polls *cancel. Returns 1 if it observed a
 * cancel request, 0 if the budget was exhausted without one. */
int32_t spike_poll_cancel(int32_t *cancel, int64_t budget_us) {
  int64_t waited = 0;
  for (;;) {
    if (__atomic_load_n(cancel, __ATOMIC_ACQUIRE) != 0) return 1;
    if (waited >= budget_us) return 0;
    usleep(200);
    waited += 200;
  }
}

/* Non-cooperative work: nothing the caller can do shortens it. */
int32_t spike_sleep_us(int64_t us) {
  int64_t waited = 0;
  while (waited < us) {
    usleep(200);
    waited += 200;
  }
  return 1;
}

/* --------------------------------------------------- stored callbacks (009) */

static spike_cb g_cb = NULL;
static spike_tcb g_tcb = NULL;
static int64_t g_token = 0;

void spike_store_cb(spike_cb f) { g_cb = f; }
int32_t spike_call_stored(int32_t x) {
  if (g_cb == NULL) return -3;
  return g_cb(x);
}

void spike_store_tcb(spike_tcb f, int64_t token) {
  g_tcb = f;
  g_token = token;
}
int32_t spike_call_stored_t(int32_t x) {
  if (g_tcb == NULL) return -3;
  return g_tcb(g_token, x);
}

/* ------------------------------------------------------- thread identity */

static __thread int32_t g_tls = 0;

uint64_t spike_thread_id(void) { return (uint64_t)(uintptr_t)pthread_self(); }

int32_t spike_tls_set(int32_t v) {
  int32_t old = g_tls;
  g_tls = v;
  return old;
}

int32_t spike_tls_get(void) { return g_tls; }
