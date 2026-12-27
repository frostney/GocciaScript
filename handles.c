#include <stdint.h>
#include <stdio.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#define CC __cdecl
#else
#include <dlfcn.h>
#define CC
#endif
/* the C side names two 64-bit fields where Pascal has one and two halves: the interface would, too */
typedef struct { uint64_t a, b; } value;
typedef struct { uint64_t id; } one_number;
typedef int32_t(CC *by_value)(uint64_t, void *, value, value, size_t, value *);
typedef value(CC *returns)(uint64_t, value, int32_t);
typedef int32_t(CC *by_pointer)(uint64_t, void *, const value *, const value *, size_t, value *);
static int32_t(CC *v1)(value, uint64_t *);
static int32_t(CC *v2)(uint64_t, value, uint64_t *);
static int32_t(CC *v3)(uint64_t, value, value, value, const char *, size_t, uint64_t *);
static int32_t(CC *v4)(uint64_t, int32_t, value, double, value, int64_t, uint64_t *);
static int32_t(CC *v5)(uint64_t, int32_t, int32_t, int32_t, int32_t, value, int32_t, uint64_t *);
static value(CC *r1)(uint64_t, uint32_t, uint32_t);
static int32_t(CC *s1)(uint64_t, one_number, int32_t, uint64_t *);
static int32_t(CC *p3)(uint64_t, const value *, const value *, const value *, const char *, size_t, uint64_t *);
static int32_t(CC *c1)(by_value, void *);
static int32_t(CC *c2)(returns);
static int32_t(CC *c3)(by_pointer, void *);
static int bad;
static uint64_t mix(uint64_t h, uint64_t v) { return (h ^ v) * UINT64_C(1099511628211); }
static uint64_t mixh(uint64_t h, value v) { return mix(mix(mix(h, v.a), (uint32_t)v.b), v.b >> 32); }
static void is(const char *name, uint64_t got, uint64_t want) {
  if (got != want) { if (bad++ < 40) printf("  WRONG %s\n", name); }
}
static int32_t CC host_value(uint64_t e, void *d, value t, value a, size_t n, value *r) {
  is("callback by value", mix(mixh(mixh(mix(mix(9, e), (uintptr_t)d), t), a), n),
     mix(mixh(mixh(mix(mix(9, UINT64_C(0xA1A2A3A4A5A6A7A8)), (uintptr_t)&bad), (value){UINT64_C(0x1122334455667788), UINT64_C(0xFFFFFFFE00000007)}), (value){(uint64_t)-2, UINT64_C(0x300000009)}), 5));
  r->a = a.a; r->b = (a.b >> 32 << 32) | (uint32_t)t.b; return 0;
}
static value CC host_returns(uint64_t e, value t, int32_t x) { value r = {t.a + e, (t.b >> 32 << 32) | (uint32_t)x}; return r; }
static int32_t CC host_pointer(uint64_t e, void *d, const value *t, const value *a, size_t n, value *r) {
  is("callback by pointer", e ^ (uintptr_t)d ^ n, UINT64_C(0xA1A2A3A4A5A6A7A8) ^ (uintptr_t)&bad ^ 3);
  r->a = a[2].a; r->b = (t->b >> 32 << 32) | (uint32_t)a[2].b; return 0;
}
int main(int argc, char **argv) {
  /* `nothing-returned`: without the functions that return the struct; `returned`: only the library's own */
  int returns = argc < 3 || !strcmp(argv[2], "returned"), only = argc > 2 && returns;
#ifdef _WIN32
  HMODULE h = LoadLibraryA(argv[1]);
#define SYM(n) *(void **)&n = (void *)GetProcAddress(h, #n)
#else
  void *h = dlopen(argv[1], RTLD_NOW);
#define SYM(n) *(void **)&n = dlsym(h, #n)
#endif
  if (!h) { printf("cannot load %s\n", argv[1]); return 2; }
  SYM(v1); SYM(v2); SYM(v3); SYM(v4); SYM(v5); SYM(r1); SYM(s1); SYM(p3); SYM(c1); SYM(c2); SYM(c3);
  const uint64_t E = UINT64_C(0xF1F2F3F4F5F6F7F8);
  /* a million rounds: a caller and callee that disagree on who pops an argument use up the stack */
  for (int i = 0; i < 1000000; i++) {
    value a = {UINT64_C(0x8182838485868788) + i, UINT64_C(0x9192939495969798) - i}, b = {i, ~(uint64_t)i}, c = {~UINT64_C(5), UINT64_C(0xA000000B) + i};
    uint64_t r = 0; double d = 1.5 + i; uint64_t bits; memcpy(&bits, &d, 8);
    is("v1 status", v1(a, &r), (uint64_t)-7); is("v1", r, mixh(1, a));
    v2(E, a, &r); is("v2", r, mixh(mix(2, E), a));
    v3(E, a, b, c, "x", 77, &r); is("v3", r, mix(mix(mixh(mixh(mixh(mix(3, E), a), b), c), 'x'), 77));
    v4(E, -5, a, d, b, -6, &r); is("v4", r, mix(mixh(mix(mixh(mix(mix(4, E), (uint64_t)-5), a), bits), b), (uint64_t)-6));
    v5(E, 1, -2, 3, -4, c, -9, &r); is("v5", r, mix(mixh(mix(mix(mix(mix(mix(5, E), 1), (uint64_t)-2), 3), (uint64_t)-4), c), (uint64_t)-9));
    if (returns) { value got = r1(E, (uint32_t)i, 0xFFFFFFF0u); is("r1", mixh(0, got), mixh(0, (value){E, (UINT64_C(0xFFFFFFF0) << 32) | (uint32_t)i})); }
    if (only) continue;
    one_number s = {b.b}; s1(E, s, -3, &r); is("s1", r, mix(mix(mix(6, E), s.id), (uint64_t)-3));
    p3(E, &a, &b, &c, "x", 77, &r); is("p3", r, mix(mix(mixh(mixh(mixh(mix(3, E), a), b), c), 'x'), 77));
    is("c1", c1(host_value, &bad), 0); if (returns) is("c2", c2(host_returns), 0); is("c3", c3(host_pointer, &bad), 0);
  }
  printf("%s: %d-bit, %s, sizeof %d\n", bad ? "DISAGREE" : "agree", (int)sizeof(void *) * 8,
#ifdef _MSC_VER
         "MSVC",
#elif defined(__clang__)
         "clang " __clang_version__,
#else
         "gcc " __VERSION__,
#endif
         (int)sizeof(value));
  return bad ? 1 : 0;
}
