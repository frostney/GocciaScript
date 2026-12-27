/* Uses GocciaScript's shared library from C, as a program that embeds it does (docs/build-system.md, Shared Library).

   One source, built twice by library-test.sh: with LINKED the system loads the library as the program starts, without
   it the program loads it with dlopen or LoadLibrary, and then unloads it too. Each case in CASES runs in both
   builds, except the one that unloads the library. A failed check ends the program at once with status 1 and a message
   that names the case and says what was expected and what came instead.

   To add a case: write a `static void name(void)` that uses `lib` and the helpers below, and put it in CASES. */

#define _GNU_SOURCE
#include <pthread.h>
#include <stdarg.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#ifdef _WIN32
#include <windows.h>
#include <psapi.h>
#else
#include <dlfcn.h>
#endif
#ifdef __APPLE__
#include <mach/mach.h>
#endif

/* ---- the library's temporary exports (source/library/GocciaLibrary.dpr) ---- */

enum { COMPLETED = 0, THREW = 1, REFUSED = 2 };

#define EXPORTS(X)                                                             \
  X(void *, goccia_engine_create, (char *message, size_t size))                \
  X(int, goccia_engine_run, (void *engine, const char *source, size_t length)) \
  X(const char *, goccia_engine_text, (void *engine, size_t *length))                          \
  X(int, goccia_engine_jit, (void *engine))                                    \
  X(int, goccia_engine_free, (void *engine))

struct library {
#define FIELD(type, name, parameters) type(*name) parameters;
  EXPORTS(FIELD)
#undef FIELD
};

static struct library lib;

/* ---- checks ---- */

/* the main thread sets it while the watchdog may read it */
static _Atomic(const char *) current_case = "start";

__attribute__((noreturn)) static void fail(const char *format, ...) {
  char text[4096];
  va_list arguments;
  va_start(arguments, format);
  vsnprintf(text, sizeof text, format, arguments);
  va_end(arguments);
  fprintf(stderr, "library-test: FAILED in \"%s\": %s\n", atomic_load(&current_case), text);
  fflush(stderr);
  _exit(1);
}

/* ---- loading ---- */

#ifdef LINKED
#define DECLARE(type, name, parameters) extern type name parameters;
EXPORTS(DECLARE)
#undef DECLARE

static void load(const char *path) {
  (void)path;
#define TAKE(type, name, parameters) lib.name = name;
  EXPORTS(TAKE)
#undef TAKE
}
#else
static void *handle;

#ifdef _WIN32
static void *symbol(const char *name) { return (void *)GetProcAddress((HMODULE)handle, name); }
#else
static void *symbol(const char *name) { return dlsym(handle, name); }
#endif

static void load(const char *path) {
#ifdef _WIN32
  handle = (void *)LoadLibraryA(path);
  if (!handle) fail("LoadLibrary(%s): error %lu", path, GetLastError());
#else
  handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
  if (!handle) fail("dlopen: %s", dlerror());
#endif
#define FIND(type, name, parameters)                                      \
  *(void **)&lib.name = symbol(#name);                                    \
  if (!lib.name) fail("%s does not export %s", path, #name);
  EXPORTS(FIND)
#undef FIND
}

static void unload(void) {
#ifdef _WIN32
  if (!FreeLibrary((HMODULE)handle)) fail("FreeLibrary: error %lu", GetLastError());
#else
  if (dlclose(handle) != 0) fail("dlclose: %s", dlerror());
#endif
  handle = NULL;
  memset(&lib, 0, sizeof lib);
}
#endif

static const char *library_path;

/* ---- engines ---- */

static void *create(void) {
  char message[512] = "no reason given";
  void *engine = lib.goccia_engine_create(message, sizeof message);
  if (!engine) fail("no engine: %s", message);
  return engine;
}

static void destroy(void *engine) {
  int status = lib.goccia_engine_free(engine);
  if (status != COMPLETED) fail("freeing the engine gave %d", status);
}

/* a run's status and text, which can hold a NUL, against the expected ones; `where` says more about a failure */
static void check_run(const char *where, const char *source, int status, const char *text, size_t length, int got,
                      const char *got_text, size_t got_length) {
  if (!got_text) fail("%s%s\n  expected status %d and: %s\n  got status %d and no text", where, source, status, text, got);
  if (got != status || got_length != length || memcmp(got_text, text, length + 1) != 0)
    fail("%s%s\n  expected status %d and %lu bytes: %s\n  got status %d and %lu bytes: %s", where, source, status,
         (unsigned long)length, text, got, (unsigned long)got_length, got_text);
}

static void expect_bytes(void *engine, int status, const char *source, const char *text, size_t length) {
  size_t got_length = 0;
  int got = lib.goccia_engine_run(engine, source, strlen(source));
  const char *got_text = lib.goccia_engine_text(engine, &got_length);
  check_run("", source, status, text, length, got, got_text, got_length);
}

static void expect(void *engine, int status, const char *source, const char *text) {
  expect_bytes(engine, status, source, text, strlen(text));
}

/* ---- threads ---- */

/* every pthread call goes through here: a lock or a wait that failed would let the case pass without testing anything */
#define THREADS(call) check_threads(#call, call)
static void check_threads(const char *call, int error) {
  if (error) fail("%s: %s", call, strerror(error));
}

enum { TOGETHER = 4 };

struct barrier {
  pthread_mutex_t lock;
  pthread_cond_t open;
  int waiting, round;
};

static struct barrier meeting = {PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, 0};

/* returns once all TOGETHER threads are here */
static void meet(void) {
  int round;
  THREADS(pthread_mutex_lock(&meeting.lock));
  round = meeting.round;
  if (++meeting.waiting == TOGETHER) {
    meeting.waiting = 0;
    meeting.round++;
    THREADS(pthread_cond_broadcast(&meeting.open));
  }
  while (round == meeting.round) THREADS(pthread_cond_wait(&meeting.open, &meeting.lock));
  THREADS(pthread_mutex_unlock(&meeting.lock));
}

static void start(pthread_t *thread, void *(*body)(void *), void *argument) {
  THREADS(pthread_create(thread, NULL, body, argument));
}

/* runs body on `count` threads at a time, with its number in the group as argument, and waits for them */
static void run_threads(int count, void *(*body)(void *)) {
  pthread_t threads[TOGETHER];
  int i;
  for (i = 0; i < count; i++) start(&threads[i], body, (void *)(intptr_t)i);
  for (i = 0; i < count; i++) THREADS(pthread_join(threads[i], NULL));
}

/* the memory the process holds, in KiB: what grows when a thread or a load leaves something behind */
static long memory(void) {
#if defined(_WIN32)
  PROCESS_MEMORY_COUNTERS counters;
  if (!GetProcessMemoryInfo(GetCurrentProcess(), &counters, sizeof counters))
    fail("GetProcessMemoryInfo: error %lu", GetLastError());
  return (long)(counters.PagefileUsage / 1024);
#elif defined(__APPLE__)
  task_vm_info_data_t info;
  mach_msg_type_number_t count = TASK_VM_INFO_COUNT;
  if (task_info(mach_task_self(), TASK_VM_INFO, (task_info_t)&info, &count) != KERN_SUCCESS) fail("task_info");
  return (long)(info.phys_footprint / 1024);
#else
  long size, resident;
  FILE *file = fopen("/proc/self/statm", "r");
  if (!file || fscanf(file, "%ld %ld", &size, &resident) != 2) fail("cannot read /proc/self/statm");
  fclose(file);
  return resident * (sysconf(_SC_PAGESIZE) / 1024);
#endif
}

/* runs `round` often enough that memory it keeps shows, and fails when the process grew by more than `allowed` KiB
   after the first rounds, which fill what is made once */
static void expect_steady(const char *what, void (*round)(void), int first, int rounds, long allowed) {
  long before, after;
  int i;
  for (i = 0; i < first; i++) round();
  before = memory();
  if (before <= 0) fail("%s: the system gave %ld KiB as the process's memory", what, before);
  for (i = 0; i < rounds; i++) round();
  after = memory();
  printf("  %s: %ld KiB, and %ld KiB after %d more\n", what, before, after, rounds);
  if (after - before > allowed)
    fail("%s left %ld KiB behind in %d rounds, more than %ld", what, after - before, rounds, allowed);
}

/* ---- the host's floating-point settings ---- */

struct settings {
  unsigned long long vector; /* MXCSR or FPCR */
  unsigned x87;
};

static struct settings read_settings(void) {
  struct settings s = {0, 0};
#if defined(__x86_64__) || defined(__i386__)
  unsigned short word;
  unsigned vector;
  __asm__ volatile("fnstcw %0" : "=m"(word));
  __asm__ volatile("stmxcsr %0" : "=m"(vector));
  s.x87 = word;
  s.vector = vector & ~0x3fu; /* without the flags that arithmetic sets */
#elif defined(__aarch64__)
  __asm__ volatile("mrs %0, fpcr" : "=r"(s.vector));
#else
#error "read_settings needs this processor's floating-point control register"
#endif
  return s;
}

static void write_settings(struct settings s) {
#if defined(__x86_64__) || defined(__i386__)
  unsigned short word = (unsigned short)s.x87;
  unsigned vector = (unsigned)s.vector;
  __asm__ volatile("fnclex\n\tfldcw %0" : : "m"(word));
  __asm__ volatile("ldmxcsr %0" : : "m"(vector));
#elif defined(__aarch64__)
  __asm__ volatile("msr fpcr, %0" : : "r"(s.vector));
#endif
}

/* rounds upwards, makes small numbers zero and, on x86, traps a division by zero and an invalid operation: nothing the
   engine can compute with */
static struct settings unusual_settings(struct settings s) {
#if defined(__x86_64__) || defined(__i386__)
  s.x87 = (s.x87 & ~0x0c00u & ~0x0005u) | 0x0800u;
  s.vector = (s.vector & ~0x6000ull & ~0x0280ull & ~0x003full) | 0x4000u | 0x8040u;
#elif defined(__aarch64__)
  s.vector = (s.vector & ~(3ull << 22)) | (1ull << 22) | (1ull << 24);
#endif
  return s;
}

static void expect_settings(const char *after, struct settings wanted) {
  struct settings got = read_settings();
  if (got.vector != wanted.vector || got.x87 != wanted.x87)
    fail("%s changed the host's floating-point settings from %llx/%x to %llx/%x", after, wanted.vector, wanted.x87,
         got.vector, got.x87);
}

/* results that ECMAScript fixes to the last bit, and that another rounding, flushed small numbers or a trap change.
   library-test.sh runs the same script in the engine's own program where it has one, and expects the same text */
#define ARITHMETIC_SETUP                                                            \
  "{ const zero = Number('0'), one = Number('1'), small = Number('1e-160');\n"
#define ARITHMETIC_VALUES                                                           \
  "[one / zero, -one / zero, zero / zero, Math.sqrt(-one), one / 3, -one / 3,\n"    \
  " Number('0.1') + 0.2, Number('1e308') * 10, small * small, Number('5e-324') / 2,\n" \
  " Number('2.2250738585072014e-308') / 2, small * Number('1e-155'), Math.sqrt(one + one),\n" \
  " Number('0.1') * 3, Number('4.35') * 100, Number('1.005') * 1000,\n"            \
  " Number('2.2250738585072011e-308'), Number('1.45').toFixed(1),\n"                \
  " Number('0.000001234').toExponential(2), Number('9007199254740993'),\n"          \
  " Number('123456789') * 987654321, Math.fround(Number('0.1')), Number('7') % -3.3].join(' ')"
static const char ARITHMETIC[] = ARITHMETIC_SETUP ARITHMETIC_VALUES " }";
static const char ARITHMETIC_RESULT[] =
    "Infinity -Infinity NaN NaN 0.3333333333333333 -0.3333333333333333 0.30000000000000004 Infinity 1e-320 0 1.1125369292536007e-308"
    " 1e-315 1.4142135623730951 0.30000000000000004 434.99999999999994 1004.9999999999999"
    " 2.225073858507201e-308 1.4 1.23e-6 9007199254740992 121932631112635260 0.10000000149011612 0.40000000000000036";

/* ---- cases ---- */

/* the source is shorter than its length says, which a refusal never finds out */
static void refuse_length(void *engine, size_t length) {
  int status = lib.goccia_engine_run(engine, "1", length);
  if (status != REFUSED) fail("a source of %llu bytes gave status %d", (unsigned long long)length, status);
}

static void results_and_errors(void) {
  void *engine = create();
  expect(engine, COMPLETED, "6 * 7", "42");
  expect(engine, COMPLETED, "var kept = 'state'; kept", "state");
  expect(engine, COMPLETED, "kept + ' stays'", "state stays");
  expect(engine, THREW, "null.missing", "TypeError: Cannot read properties of null (reading 'missing')");
  expect(engine, THREW, "throw new RangeError('too far')", "RangeError: too far");
  expect(engine, THREW, "1 +", "Expected expression");
  expect(engine, COMPLETED, "try { null.missing } catch (error) { error.name }", "TypeError");
  expect(engine, COMPLETED, "kept + ' after errors'", "state after errors");
  expect_bytes(engine, COMPLETED, "'a\\u0000b'", "a\0b", 3);
  expect_bytes(engine, THREW, "throw new Error('a\\u0000b')", "Error: a\0b", 10);
  /* past the longest text the engine has, near the end of a 32-bit index, and no length at all */
  refuse_length(engine, 536870888u + 1);
  refuse_length(engine, 2147483641u);
  refuse_length(engine, SIZE_MAX);
  expect(engine, COMPLETED, "kept + ' after a refusal'", "state after a refusal");
  destroy(engine);
}

static void language_and_data(void) {
  void *engine = create();
  expect(engine, COMPLETED, "let sum = 0; for (let i = 0; i < 300000; i++) sum += i % 7; sum", "899997");
  expect(engine, COMPLETED,
         "let order = []; setTimeout(() => order.push('timer'), 1); Promise.resolve().then(() => order.push('job')); order",
         "job,timer"); /* the result's text is made after the jobs and timers have run */
  expect(engine, COMPLETED, "'\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80'.length + '\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80'",
         "4\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80");
  expect(engine, THREW, "throw new Error('\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80')", "Error: \xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80");
  /* U+FFFE and U+FFFF are characters like any other, written as themselves */
  expect(engine, COMPLETED, "['\xef\xbf\xbe', '\xef\xbf\xbf'].map((c) => c.charCodeAt(0)).join()", "65534,65535");
  expect(engine, COMPLETED, "String.fromCharCode(65534, 65535)", "\xef\xbf\xbe\xef\xbf\xbf");
  /* the Unicode, time zone and locale data are resources of the library's file */
  expect(engine, COMPLETED, "/^\\p{Script=Greek}+$/u.test('\xce\xb1\xce\xb2')", "true");
  expect(engine, COMPLETED,
         "Temporal.Instant.from('2026-07-01T12:00Z').toZonedDateTimeISO('Europe/Berlin').hour", "14");
  expect(engine, COMPLETED, "Intl.getCanonicalLocales('EN-us')[0]", "en-US");
  destroy(engine);
}

static void deep_recursion(void) {
  void *engine = create();
  expect(engine, COMPLETED,
         "function down() { return down() + 1; } try { down(); } catch (error) { error.name }", "RangeError");
  destroy(engine);
}

/* four engines on this thread, used in turn and freed in an order that `round` picks: what one's script did is not in
   the others, and each keeps its own until it is freed */
static void engines_in_turn(void) {
  static int round;
  void *engines[4];
  char source[256], text[32];
  int i, turn, first = round++ % 4;
  for (i = 0; i < 4; i++) {
    engines[i] = create();
    snprintf(source, sizeof source,
             "var own = %d, calls = 0; Array.prototype.own = own; "
             "var all = Array.from({ length: 2000 }, (_, i) => ({ i })); String([].own)",
             i);
    snprintf(text, sizeof text, "%d", i);
    expect(engines[i], COMPLETED, source, text);
  }
  for (turn = 1; turn <= 3; turn++)
    for (i = 3; i >= 0; i--) {
      snprintf(text, sizeof text, "%d,%d,1999000", i, turn);
      expect(engines[i], COMPLETED, "[[].own, ++calls, all.reduce((n, o) => n + o.i, 0)].join()", text);
    }
  expect(engines[1], THREW, "null.missing", "TypeError: Cannot read properties of null (reading 'missing')");
  for (i = 0; i < 4; i++) {
    int freed = (first + i * 3) % 4;
    destroy(engines[freed]);
    for (turn = i + 1; turn < 4; turn++) {
      int left = (first + turn * 3) % 4;
      snprintf(text, sizeof text, "%d,%d", left, 4 + i);
      expect(engines[left], COMPLETED, "[own, ++calls].join()", text);
    }
  }
}

static void several_engines_on_a_thread(void) {
  int i;
  for (i = 0; i < 4; i++) engines_in_turn();
  expect_steady("four engines at a time on a thread", engines_in_turn, 2, 8, 4096);
}

static void *use_foreign_engine(void *engine) {
  if (lib.goccia_engine_run(engine, "1", 1) != REFUSED) fail("an engine ran on another thread than its own");
  if (lib.goccia_engine_free(engine) != REFUSED) fail("an engine was freed on another thread than its own");
  return NULL;
}

static void engine_stays_on_its_thread(void) {
  pthread_t thread;
  void *engine = create();
  const char *text, *text_after;
  size_t length = 0;
  expect(engine, COMPLETED, "'the owner\\'s result'", "the owner's result");
  text = lib.goccia_engine_text(engine, &length);
  start(&thread, use_foreign_engine, engine);
  THREADS(pthread_join(thread, NULL));
  text_after = lib.goccia_engine_text(engine, &length);
  check_run("after calls from another thread: ", "the owner's text", COMPLETED, "the owner's result",
            strlen("the owner's result"), COMPLETED, text_after, length);
  if (text_after != text) fail("calls from another thread moved the owner's text");
  expect(engine, COMPLETED, "2 + 2", "4");
  destroy(engine);
}

static void *work(void *number) {
  char source[256], text[32];
  int i, id = (int)(intptr_t)number + 1;
  for (i = 0; i < 3; i++) {
    void *engine = create();
    meet(); /* every thread has an engine now */
    snprintf(source, sizeof source,
             "var own = %d; let all = []; for (let i = 0; i < 20000; i++) all.push({ value: own }); "
             "all.reduce((sum, item) => sum + item.value, 0)",
             id);
    snprintf(text, sizeof text, "%d", id * 20000);
    expect(engine, COMPLETED, source, text);
    meet();
    snprintf(text, sizeof text, "%d", id);
    expect(engine, COMPLETED, "own", text); /* no other engine's value */
    expect(engine, THREW, "throw new Error('thread')", "Error: thread");
    meet();
    destroy(engine);
  }
  return NULL;
}

static void threads_at_the_same_time(void) { run_threads(TOGETHER, work); }

/* one run while the thread has the settings `host`, checked under the C program's own, which printing needs */
static void run_under(struct settings host, struct settings original, void *engine, int status, const char *source,
                      const char *text) {
  char where[80];
  const char *got_text;
  size_t length = 0;
  int got;
  snprintf(where, sizeof where, "under the host's settings %llx/%x: ", host.vector, host.x87);
  write_settings(host);
  got = lib.goccia_engine_run(engine, source, strlen(source));
  expect_settings("a run", host);
  got_text = lib.goccia_engine_text(engine, &length);
  expect_settings("reading the result", host);
  write_settings(original);
  check_run(where, source, status, text, strlen(text), got, got_text, length);
}

static void *arithmetic_on_a_thread(void *unusual) {
  struct settings original = read_settings(), host = unusual ? unusual_settings(original) : original;
  char message[512] = "no reason given";
  void *engine;
  int status;
  write_settings(host);
  engine = lib.goccia_engine_create(message, sizeof message);
  expect_settings("creating an engine", host);
  write_settings(original);
  if (!engine) fail("no engine under the host's settings %llx/%x: %s", host.vector, host.x87, message);
  run_under(host, original, engine, COMPLETED, ARITHMETIC, ARITHMETIC_RESULT);
  run_under(host, original, engine, THREW, "throw new Error(1 / 3)", "Error: 0.3333333333333333");
  run_under(original, original, engine, COMPLETED, ARITHMETIC, ARITHMETIC_RESULT);
  run_under(host, original, engine, COMPLETED, ARITHMETIC, ARITHMETIC_RESULT);
  write_settings(host);
  lib.goccia_engine_jit(engine);
  expect_settings("asking for the JIT", host);
  status = lib.goccia_engine_free(engine);
  expect_settings("freeing the engine", host);
  write_settings(original);
  if (status != COMPLETED) fail("freeing the engine gave %d", status);
  return NULL;
}

static void floating_point_settings(void) {
  pthread_t thread;
  arithmetic_on_a_thread(NULL);
  arithmetic_on_a_thread(&thread);
  start(&thread, arithmetic_on_a_thread, NULL);
  THREADS(pthread_join(thread, NULL));
  start(&thread, arithmetic_on_a_thread, &thread);
  THREADS(pthread_join(thread, NULL));
}

static void *use_engine_once(void *unused) {
  void *engine = create();
  (void)unused;
  expect(engine, COMPLETED, "[1, 2, 3].map((n) => n * 2).join()", "2,4,6");
  destroy(engine);
  return NULL;
}

static void engine_on_this_thread(void) { use_engine_once(NULL); }

static void engines_on_new_threads(void) { run_threads(TOGETHER, use_engine_once); }

/* threads that freed their engine and live on, as a pool's do */
static struct {
  pthread_mutex_t lock;
  pthread_cond_t changed;
  int idle, over;
} pool = {PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, 0};

static void *use_engine_and_stay(void *unused) {
  use_engine_once(unused);
  THREADS(pthread_mutex_lock(&pool.lock));
  pool.idle++;
  THREADS(pthread_cond_broadcast(&pool.changed));
  while (!pool.over) THREADS(pthread_cond_wait(&pool.changed, &pool.lock));
  THREADS(pthread_mutex_unlock(&pool.lock));
  return NULL;
}

enum { POOL = 28 };
static pthread_t pool_threads[POOL];
static int pool_size;

static void engine_on_a_pool_thread(void) {
  start(&pool_threads[pool_size++], use_engine_and_stay, NULL);
  THREADS(pthread_mutex_lock(&pool.lock));
  while (pool.idle < pool_size) THREADS(pthread_cond_wait(&pool.changed, &pool.lock));
  THREADS(pthread_mutex_unlock(&pool.lock));
}

static void end_pool(void) {
  THREADS(pthread_mutex_lock(&pool.lock));
  pool.over = 1;
  THREADS(pthread_cond_broadcast(&pool.changed));
  THREADS(pthread_mutex_unlock(&pool.lock));
  while (pool_size > 0) THREADS(pthread_join(pool_threads[--pool_size], NULL));
  pool.over = pool.idle = 0;
}

static void nothing_stays_behind(void) {
  expect_steady("engines one after another on a thread", engine_on_this_thread, 4, 16, 4096);
  expect_steady("engines on threads that end, 4 at a time", engines_on_new_threads, 2, 6, 8192);
  /* such a thread keeps the part of its stack that it used and the place of the library's thread variables, 56 and
     82 KiB on Linux x64, which the limit allows for */
  expect_steady("engines on threads that live on", engine_on_a_pool_thread, 4, POOL - 4, 8192);
  end_pool();
}

#ifndef LINKED
static void load_and_use(void) {
  load(library_path);
  use_engine_once(NULL);
  unload();
}

static void unload_and_load_again(void) {
  struct settings host = read_settings();
  unload();
  expect_settings("unloading the library", host);
  expect_steady("loading, using and unloading the library", load_and_use, 2, 8, 8192);
  /* a thread that used the library and freed its engine may live on when the library goes */
  load(library_path);
  expect_settings("loading the library", host);
  engine_on_a_pool_thread();
  unload();
  load(library_path);
  engines_on_new_threads();
  use_engine_once(NULL);
  end_pool();
}
#endif

/* ---- the program ---- */

static const struct {
  const char *name;
  void (*run)(void);
} CASES[] = {
    {"results and errors", results_and_errors},
    {"language features and embedded data", language_and_data},
    {"deep recursion", deep_recursion},
    {"several engines on a thread", several_engines_on_a_thread},
    {"an engine stays on its thread", engine_stays_on_its_thread},
    {"several threads at the same time", threads_at_the_same_time},
    {"floating-point results and settings", floating_point_settings},
    {"nothing stays behind", nothing_stays_behind},
#ifndef LINKED
    {"unload and load again", unload_and_load_again},
#endif
};

static void *watch(void *seconds) {
  sleep((unsigned)(intptr_t)seconds);
  fail("still running after %d seconds", (int)(intptr_t)seconds);
}

static void report_jit(void) {
  void *engine = create();
  printf("JIT: %s\n", lib.goccia_engine_jit(engine) ? "on" : "off");
  destroy(engine);
}

int main(int argc, char **argv) {
  struct settings host = read_settings();
  pthread_t watcher;
  size_t i;
  setvbuf(stdout, NULL, _IONBF, 0);
  if (argc > 1 && strcmp(argv[1], "--print-script") == 0) {
    puts(ARITHMETIC_SETUP "console.log(" ARITHMETIC_VALUES "); }");
    return 0;
  }
  if (argc > 1 && strcmp(argv[1], "--print-result") == 0) {
    puts(ARITHMETIC_RESULT);
    return 0;
  }
  library_path = argc > 1 ? argv[1] : NULL;
  start(&watcher, watch, (void *)(intptr_t)600);
  load(library_path);
  expect_settings("loading the library", host);
#ifdef LINKED
  printf("loaded at program start; ");
#else
  printf("loaded with %s; ",
#ifdef _WIN32
         "LoadLibrary"
#else
         "dlopen"
#endif
  );
#endif
  report_jit();
  for (i = 0; i < sizeof CASES / sizeof CASES[0]; i++) {
    atomic_store(&current_case, CASES[i].name);
    printf("%s\n", CASES[i].name);
    CASES[i].run();
    expect_settings("the case", host);
  }
  printf("all %d cases passed\n", (int)(sizeof CASES / sizeof CASES[0]));
  return 0;
}
