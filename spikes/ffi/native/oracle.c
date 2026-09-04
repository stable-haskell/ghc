/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Goal 0001 FFI-001 C oracle.
 *
 * Calls the same library entry points with the same inputs as the Java FFM
 * side and prints one canonical KEY=VALUE line per observation. Floating point
 * is printed as the raw IEEE-754 bit pattern so that agreement is exact bit
 * equality and never a printf formatting coincidence.
 */
#include <errno.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef struct { int32_t a; double b; int16_t c; } SpikeS;
typedef struct { int64_t hi; int64_t lo; } SpikePair;
typedef struct { double v[4]; } SpikeQuad;
typedef struct { int64_t a; int64_t b; int64_t c; } SpikeBig;

int32_t spike_add_i32(int32_t a, int32_t b);
int64_t spike_mix_i64(int8_t a, int16_t b, int32_t c, int64_t d);
double spike_mix_fp(float a, double b);
uint64_t spike_hash_bytes(const char *p, int32_t n);
int64_t spike_nine(int64_t, int64_t, int64_t, int64_t, int64_t, int64_t,
                   int64_t, int64_t, int64_t);
SpikeS spike_make_s(int32_t a, double b, int16_t c);
double spike_sum_s(SpikeS s);
SpikePair spike_pair(int64_t x);
int64_t spike_pair_sum(SpikePair p);
SpikeQuad spike_quad(double s);
double spike_quad_sum(SpikeQuad q);
SpikeBig spike_big(int64_t x);
int64_t spike_big_sum(SpikeBig b);
void spike_layout(int64_t *out);
int32_t spike_set_errno(int32_t e);

static uint64_t bits(double d) {
  uint64_t u;
  memcpy(&u, &d, sizeof u);
  return u;
}

int main(void) {
  int64_t lay[10];
  SpikeS s;
  SpikePair p;
  SpikeQuad q;
  SpikeBig b;
  const char *msg = "goal-0001-ffm";
  int i;

  printf("add_i32=%" PRId32 "\n", spike_add_i32(2100000000, 47000000));
  printf("add_i32_neg=%" PRId32 "\n", spike_add_i32(-2147483648, 7));
  printf("mix_i64=%" PRId64 "\n",
         spike_mix_i64((int8_t)-128, (int16_t)32767, -3, 1234567890123LL));
  printf("mix_fp=%016" PRIx64 "\n", bits(spike_mix_fp(0.1f, 0.2)));
  printf("hash=%" PRIu64 "\n", spike_hash_bytes(msg, (int32_t)strlen(msg)));
  printf("nine=%" PRId64 "\n", spike_nine(1, 2, 3, 4, 5, 6, 7, 8, 9));

  s = spike_make_s(-7, 2.5, (int16_t)-9);
  printf("make_s.a=%" PRId32 "\n", s.a);
  printf("make_s.b=%016" PRIx64 "\n", bits(s.b));
  printf("make_s.c=%" PRId32 "\n", (int32_t)s.c);
  printf("sum_s=%016" PRIx64 "\n", bits(spike_sum_s(s)));

  p = spike_pair(0x0123456789ABCDEFLL);
  printf("pair.hi=%" PRId64 "\n", p.hi);
  printf("pair.lo=%" PRId64 "\n", p.lo);
  printf("pair_sum=%" PRId64 "\n", spike_pair_sum(p));

  q = spike_quad(0.5);
  for (i = 0; i < 4; i++)
    printf("quad.v%d=%016" PRIx64 "\n", i, bits(q.v[i]));
  printf("quad_sum=%016" PRIx64 "\n", bits(spike_quad_sum(q)));

  b = spike_big(-3000000000LL);
  printf("big.a=%" PRId64 "\n", b.a);
  printf("big.b=%" PRId64 "\n", b.b);
  printf("big.c=%" PRId64 "\n", b.c);
  printf("big_sum=%" PRId64 "\n", spike_big_sum(b));

  spike_layout(lay);
  printf("layout.sizeof_S=%" PRId64 "\n", lay[0]);
  printf("layout.off_a=%" PRId64 "\n", lay[1]);
  printf("layout.off_b=%" PRId64 "\n", lay[2]);
  printf("layout.off_c=%" PRId64 "\n", lay[3]);
  printf("layout.sizeof_Pair=%" PRId64 "\n", lay[4]);
  printf("layout.sizeof_Quad=%" PRId64 "\n", lay[5]);
  printf("layout.sizeof_Big=%" PRId64 "\n", lay[6]);
  printf("layout.align_S=%" PRId64 "\n", lay[7]);
  printf("layout.sizeof_ptr=%" PRId64 "\n", lay[8]);
  printf("layout.sizeof_long=%" PRId64 "\n", lay[9]);

  {
    int32_t r = spike_set_errno(42);
    int saved = errno;
    printf("errno_ret=%" PRId32 "\n", r);
    printf("errno_val=%d\n", saved);
  }
  return 0;
}
