/* Uses GocciaScript's shared library from C, as a program that embeds it does (docs/build-system.md, Shared Library), through goccia.h.

   One source, built twice by library-test.sh: with LINKED the system loads the library as the program starts, without
   it the program loads it with dlopen or LoadLibrary, and then unloads it too. Each case in CASES runs in both
   builds, except the one that unloads the library and, on Linux, the one that loads it in a thread that ends. A failed check ends the program at once with status 1 and a message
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
#include <time.h>
#include <unistd.h>
#ifdef _WIN32
#include <windows.h>
#include <psapi.h>
#else
#include <dlfcn.h>
#endif
#if defined(__APPLE__)
#include <mach/mach.h>
#include <malloc/malloc.h>
#elif defined(__linux__)
#include <fcntl.h>
#include <malloc.h>
#include <sys/mman.h>
#endif
#if defined(__linux__) && defined(__x86_64__)
#define HAS_JIT 1 /* where the engine compiles (docs/build-system.md, Shared Library) */
#include <asm/prctl.h>
#include <signal.h>
#include <sys/mman.h>
#include <sys/prctl.h>
#include <sys/resource.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#endif

#include "../../source/library/goccia.h"

struct library {
#define FIELD(name) __typeof__(name) *name;
  GOCCIA_FUNCTIONS(FIELD)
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
static void load(const char *path) {
  (void)path;
#define TAKE(name) lib.name = name;
  GOCCIA_FUNCTIONS(TAKE)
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
#define FIND(name)                     \
  *(void **)&lib.name = symbol(#name); \
  if (!lib.name) fail("%s does not export %s", path, #name);
  GOCCIA_FUNCTIONS(FIND)
#undef FIND
}

static void unload(void) {
  goccia_status status = lib.goccia_shutdown();
  if (status != GOCCIA_OK) fail("goccia_shutdown returned %d", status);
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

/* a call that has to work, and one that has to return `wanted` with an error that says so */
#define WORKS(function, ...)                                                 \
  do {                                                                       \
    goccia_error *error_ = NULL;                                             \
    goccia_status status_ = lib.function(__VA_ARGS__, &error_);              \
    if (status_ != GOCCIA_OK || error_) fail_call(#function, 0, status_, error_); \
  } while (0)
#define FAILS(wanted, function, ...)                                         \
  do {                                                                       \
    goccia_error *error_ = NULL;                                             \
    goccia_status status_ = lib.function(__VA_ARGS__, &error_);              \
    if (status_ != (wanted) || lib.goccia_error_status(error_) != (wanted) || \
        !*lib.goccia_error_message(error_, NULL))                            \
      fail_call(#function, wanted, status_, error_);                         \
    lib.goccia_error_free(error_);                                           \
    status_ = lib.function(__VA_ARGS__, NULL);                               \
    if (status_ != (wanted)) fail_call(#function " without an error", wanted, status_, NULL); \
  } while (0)

/* the same for a call that fails once */
#define FAILS_ONCE(wanted, function, ...)                                    \
  do {                                                                       \
    goccia_status status_ = lib.function(__VA_ARGS__, NULL);                 \
    if (status_ != (wanted)) fail_call(#function, wanted, status_, NULL);    \
  } while (0)

__attribute__((noreturn)) static void fail_call(const char *function, goccia_status wanted, goccia_status got,
                                                goccia_error *error) {
  fail("%s returned %d (%s) and not %d: %s: %s", function, got, lib.goccia_status_text(got), wanted,
       lib.goccia_error_name(error, NULL), lib.goccia_error_message(error, NULL));
}

/* an engine that takes every script below: `config` with the switches for older syntax */
static goccia_engine create_with(goccia_config *config) {
  static const char *const SWITCHES[] = {"compat-asi", "compat-var", "compat-function", "compat-traditional-for-loop",
                                         "compat-while-loops", "compat-loose-equality", "compat-label",
                                         "compat-for-in-loop"};
  goccia_engine engine = 0;
  size_t i;
  for (i = 0; i < sizeof SWITCHES / sizeof SWITCHES[0]; i++)
    WORKS(goccia_config_set_language, config, SWITCHES[i], GOCCIA_NUL_TERMINATED, 1);
  WORKS(goccia_engine_new, config, &engine);
  lib.goccia_config_free(config);
  if (!engine) fail("goccia_engine_new gave no engine");
  return engine;
}

static goccia_engine create(void) {
  goccia_config *config = NULL;
  WORKS(goccia_config_new, &config);
  return create_with(config);
}

static void destroy(goccia_engine engine) { WORKS(goccia_engine_free, engine); }

/* what a script came to: its status, and its result or its error as text of `length` bytes and a NUL */
struct outcome {
  goccia_status status;
  char *text;
  size_t length;
};

static struct outcome failed(goccia_status status, goccia_error *error) {
  struct outcome o = {status, NULL, 0};
  size_t name_length, message_length;
  if (error && lib.goccia_error_status(error) != status)
    fail("a call returned %d and its error says %d", status, lib.goccia_error_status(error));
  const char *name = lib.goccia_error_name(error, &name_length);
  const char *message = lib.goccia_error_message(error, &message_length);
  o.text = malloc(name_length + message_length + 3);
  if (!o.text) fail("no memory");
  if (name_length) {
    memcpy(o.text, name, name_length);
    memcpy(o.text + name_length, ": ", 2);
    o.length = name_length + 2;
  }
  memcpy(o.text + o.length, message, message_length + 1);
  o.length += message_length;
  lib.goccia_error_free(error);
  return o;
}

/* takes what goccia_run gave, and runs everything that the source left to do */
static struct outcome finish(goccia_engine engine, goccia_status status, goccia_value value, goccia_error *error) {
  struct outcome o = {status, NULL, 0};
  goccia_pending left = GOCCIA_PENDING_NONE;
  char *text;
  while (!o.status) {
    o.status = lib.goccia_pending_state(engine, &left, NULL, &error);
    if (o.status || left != GOCCIA_PENDING_WORK) break;
    o.status = lib.goccia_run_pending(engine, -1, &error);
  }
  if (!o.status) o.status = lib.goccia_to_text(engine, value, &text, &o.length, &error);
  lib.goccia_unref(value);
  if (o.status) return failed(o.status, error);
  o.text = malloc(o.length + 1);
  if (!o.text) fail("no memory");
  memcpy(o.text, text, o.length + 1);
  lib.goccia_free(text);
  return o;
}

/* runs the source and everything it leaves to do */
static struct outcome run(goccia_engine engine, const char *source, size_t length) {
  goccia_error *error = NULL;
  goccia_value value;
  goccia_status status =
      lib.goccia_run(engine, "library-test.js", 15, source, length, GOCCIA_SOURCE_AUTOMATIC, &value, &error);
  return finish(engine, status, value, error);
}

/* an outcome, whose text can hold a NUL, against the expected one; `where` says more about a failure */
static void check_outcome(const char *where, const char *source, goccia_status status, const char *text, size_t length,
                          struct outcome got) {
  if (got.status != status || got.length != length || memcmp(got.text, text, length + 1) != 0)
    fail("%s%s\n  expected status %d and %lu bytes: %s\n  got status %d and %lu bytes: %s", where, source, status,
         (unsigned long)length, text, got.status, (unsigned long)got.length, got.text);
  free(got.text);
}

static void expect_bytes(goccia_engine engine, goccia_status status, const char *source, const char *text,
                         size_t length) {
  check_outcome("", source, status, text, length, run(engine, source, strlen(source)));
}

static void expect(goccia_engine engine, goccia_status status, const char *source, const char *text) {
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

/* the bytes that are taken from the system's heap and, but for Windows, those that the process has mapped. Exact, and
   takes nothing itself, while no other thread runs */
static long long taken(void) {
#if defined(_WIN32)
  PROCESS_HEAP_ENTRY entry;
  long long bytes = 0;
  entry.lpData = NULL;
  while (HeapWalk(GetProcessHeap(), &entry))
    if (entry.wFlags & PROCESS_HEAP_ENTRY_BUSY) bytes += entry.cbData;
  return bytes;
#elif defined(__APPLE__)
  task_vm_info_data_t info;
  mach_msg_type_number_t count = TASK_VM_INFO_COUNT;
  malloc_statistics_t heap;
  if (task_info(mach_task_self(), TASK_VM_INFO, (task_info_t)&info, &count) != KERN_SUCCESS) fail("task_info");
  malloc_zone_statistics(NULL, &heap);
  return (long long)(info.virtual_size + heap.size_in_use);
#else
  struct mallinfo2 heap = mallinfo2();
  char text[32] = "";
  int file = open("/proc/self/statm", O_RDONLY);
  if (file < 0 || read(file, text, sizeof text - 1) < 1) fail("cannot read /proc/self/statm");
  close(file);
  return (long long)(heap.uordblks + heap.hblkhd) + atoll(text) * sysconf(_SC_PAGESIZE);
#endif
}

/* runs `round` often enough that memory it keeps shows, and fails when the process grew by more than `allowed` KiB
   after the first rounds, which fill what is made once. `end`, unless NULL, ends what the rounds started. What stays
   behind makes the process grow every time, and the memory that the system's heap keeps for later, up to 15 MB on
   Windows, does not: so only a third growth in a row fails */
static void expect_steady(const char *what, void (*round)(void), void (*end)(void), int first, int rounds,
                          long allowed) {
  long before, after;
  int i, attempt;
  for (attempt = 1;; attempt++) {
    for (i = 0; i < first; i++) round();
    before = memory();
    if (before <= 0) fail("%s: the system gave %ld KiB as the process's memory", what, before);
    for (i = 0; i < rounds; i++) round();
    after = memory();
    if (end) end();
    printf("  %s: %ld KiB, and %ld KiB after %d more\n", what, before, after, rounds);
    if (after - before <= allowed) return;
    if (attempt == 3)
      fail("%s left %ld KiB behind in %d rounds, more than %ld", what, after - before, rounds, allowed);
  }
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
static void refuse_length(goccia_engine engine, size_t length) {
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_run, engine, "x", 1, "1", length, GOCCIA_SOURCE_AUTOMATIC, NULL);
}

static void results_and_errors(void) {
  goccia_engine engine = create();
  expect(engine, GOCCIA_OK, "6 * 7", "42");
  expect(engine, GOCCIA_OK, "var kept = 'state'; kept", "state");
  expect(engine, GOCCIA_OK, "kept + ' stays'", "state stays");
  expect(engine, GOCCIA_THROWN, "null.missing", "TypeError: Cannot read properties of null (reading 'missing')");
  expect(engine, GOCCIA_THROWN, "throw new RangeError('too far')", "RangeError: too far");
  expect(engine, GOCCIA_THROWN, "throw { message: 'no name' }", "no name");
  expect(engine, GOCCIA_THROWN, "throw 'no error'", "no error");
  expect(engine, GOCCIA_NOT_COMPILED, "1 +", "SyntaxError: Expected expression");
  expect(engine, GOCCIA_OK, "try { null.missing } catch (error) { error.name }", "TypeError");
  expect(engine, GOCCIA_OK, "kept + ' after errors'", "state after errors");
  expect_bytes(engine, GOCCIA_OK, "'a\\u0000b'", "a\0b", 3);
  expect_bytes(engine, GOCCIA_THROWN, "throw new Error('a\\u0000b')", "Error: a\0b", 10);
  /* past the longest text the engine has, near the end of a 32-bit index, and near the end of the address space */
  refuse_length(engine, 536870888u * 3u + 1);
  refuse_length(engine, 2147483641u);
  refuse_length(engine, SIZE_MAX - 1);
  expect(engine, GOCCIA_OK, "kept + ' after a refusal'", "state after a refusal");
  destroy(engine);
}

static void language_and_data(void) {
  goccia_engine engine = create();
  expect(engine, GOCCIA_OK, "let sum = 0; for (let i = 0; i < 300000; i++) sum += i % 7; sum", "899997");
  expect(engine, GOCCIA_OK,
         "let order = []; setTimeout(() => order.push('timer'), 1); Promise.resolve().then(() => order.push('job')); order",
         "job,timer"); /* the result's text is made after the jobs and timers have run */
  expect(engine, GOCCIA_OK, "'\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80'.length + '\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80'",
         "4\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80");
  expect(engine, GOCCIA_THROWN, "throw new Error('\xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80')", "Error: \xc3\xa4\xe2\x82\xac\xf0\x9f\x98\x80");
  /* U+FFFE and U+FFFF are characters like any other, written as themselves */
  expect(engine, GOCCIA_OK, "['\xef\xbf\xbe', '\xef\xbf\xbf'].map((c) => c.charCodeAt(0)).join()", "65534,65535");
  expect(engine, GOCCIA_OK, "String.fromCharCode(65534, 65535)", "\xef\xbf\xbe\xef\xbf\xbf");
  /* the Unicode, time zone and locale data are resources of the library's file */
  expect(engine, GOCCIA_OK, "/^\\p{Script=Greek}+$/u.test('\xce\xb1\xce\xb2')", "true");
  expect(engine, GOCCIA_OK,
         "Temporal.Instant.from('2026-07-01T12:00Z').toZonedDateTimeISO('Europe/Berlin').hour", "14");
  expect(engine, GOCCIA_OK, "Intl.getCanonicalLocales('EN-us')[0]", "en-US");
  destroy(engine);
}

/* each switch by itself changes what one script comes to */
static void language_switches(void) {
  static const struct {
    const char *name, *source, *result;
  } SWITCHES[] = {
      {"compat-asi", "let a = 1\nlet b = 2\na + b", "3"},
      {"compat-var", "var v = 1; v;", "1"},
      {"compat-function", "function f() { return 1; } f();", "1"},
      {"compat-traditional-for-loop", "let n = 0; for (let i = 0; i < 3; i++) { n += i; } n;", "3"},
      {"compat-while-loops", "let n = 0; while (n < 3) { n++; } n;", "3"},
      {"compat-loose-equality", "const one = '1'; 1 == one;", "true"},
      {"compat-non-strict-mode", "undeclared = 5; undeclared;", "5"},
      {"compat-arguments-object", "({ f() { return arguments.length; } }).f(1, 2);", "2"},
      {"compat-label", "outer: for (const x of [1]) { break outer; } 1;", "1"},
      {"compat-for-in-loop", "let k = ''; for (const n in { a: 1 }) { k += n; } k;", "a"},
      {"compat-annex-b", "typeof escape;", "function"},
      {"strict-types", "let x: number = 1, y = 0; try { x = 'a'; } catch { y = 1; } y;", "1"},
      {"unsafe-function-constructor", "new Function('return 7')();", "7"},
      {"unsafe-shadowrealm", "typeof ShadowRealm;", "function"},
  };
  size_t i;
  for (i = 0; i < sizeof SWITCHES / sizeof SWITCHES[0]; i++) {
    const char *name = SWITCHES[i].name, *source = SWITCHES[i].source;
    int on;
    for (on = 0; on <= 1; on++) {
      goccia_config *config;
      goccia_engine engine;
      struct outcome got;
      int same;
      WORKS(goccia_config_new, &config);
      WORKS(goccia_config_set_language, config, name, GOCCIA_NUL_TERMINATED, on);
      WORKS(goccia_engine_new, config, &engine);
      lib.goccia_config_free(config);
      got = run(engine, source, strlen(source));
      same = got.status == GOCCIA_OK && strcmp(got.text, SWITCHES[i].result) == 0;
      if (same != on) fail("%s %s: %s\n  got status %d: %s", name, on ? "on" : "off", source, got.status, got.text);
      free(got.text);
      destroy(engine);
    }
  }
}

static void deep_recursion(void) {
  goccia_engine engine = create();
  expect(engine, GOCCIA_OK,
         "function down() { return down() + 1; } try { down(); } catch (error) { error.name }", "RangeError");
  destroy(engine);
}

/* ---- cases: the interface ---- */

#define SIZED(literal) literal, sizeof literal - 1

static goccia_value evaluate(goccia_engine engine, const char *source) {
  goccia_value value;
  WORKS(goccia_run, engine, "library-test.js", GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED,
        GOCCIA_SOURCE_AUTOMATIC, &value);
  return value;
}

static void expect_text(goccia_engine engine, goccia_value value, const char *wanted, size_t wanted_length) {
  char *text;
  size_t length;
  WORKS(goccia_to_text, engine, value, &text, &length);
  if (length != wanted_length || memcmp(text, wanted, length + 1) != 0)
    fail("expected %lu bytes: %s\n  got %lu bytes: %s", (unsigned long)wanted_length, wanted, (unsigned long)length, text);
  lib.goccia_free(text);
}

static void expect_held(goccia_engine engine, int64_t wanted) {
  int64_t held;
  WORKS(goccia_held_count, engine, &held);
  if (held != wanted) fail("%lld values are held and not %lld", (long long)held, (long long)wanted);
}

static void version_and_statuses(void) {
  static const goccia_status STATUSES[] = {GOCCIA_OK, GOCCIA_WRONG_THREAD, GOCCIA_NO_VALUE, GOCCIA_THROWN,
                                           GOCCIA_CALLBACK_FAILED};
  const char *unknown = lib.goccia_status_text(12345);
  size_t i;
  if (lib.goccia_interface_version() != GOCCIA_INTERFACE_VERSION || lib.goccia_interface_level() != GOCCIA_INTERFACE_LEVEL)
    fail("the library has interface %u.%u and the header %d.%d", lib.goccia_interface_version(),
         lib.goccia_interface_level(), GOCCIA_INTERFACE_VERSION, GOCCIA_INTERFACE_LEVEL);
  if (!strchr(lib.goccia_version(), '.')) fail("the version is \"%s\"", lib.goccia_version());
  for (i = 0; i < sizeof STATUSES / sizeof STATUSES[0]; i++)
    if (!*lib.goccia_status_text(STATUSES[i]) || strcmp(lib.goccia_status_text(STATUSES[i]), unknown) == 0)
      fail("status %d has no text", STATUSES[i]);
  if (!*unknown) fail("an unknown status has no text");
}

static void text_in_and_out(void) {
  static const uint16_t UNITS[] = {'a', 0xd800, 0, 0xdc00, 0xd83d, 0xde00};
  goccia_engine engine = create();
  goccia_value value;
  uint16_t *units;
  size_t length;
  WORKS(goccia_new_string, engine, SIZED("a\0\xc3\xa4\xf0\x9f\x98\x80"), &value);
  expect_text(engine, value, SIZED("a\0\xc3\xa4\xf0\x9f\x98\x80"));
  WORKS(goccia_to_utf16, engine, value, &units, &length);
  if (length != 5 || units[1] != 0 || units[2] != 0xe4 || units[3] != 0xd83d || units[4] != 0xde00 || units[5] != 0)
    fail("goccia_to_utf16 gave %lu units", (unsigned long)length);
  lib.goccia_free(units);
  lib.goccia_unref(value);
  WORKS(goccia_new_string, engine, "to the NUL", GOCCIA_NUL_TERMINATED, &value);
  expect_text(engine, value, SIZED("to the NUL"));
  lib.goccia_unref(value);
  WORKS(goccia_new_string, engine, NULL, 0, &value);
  expect_text(engine, value, SIZED(""));
  lib.goccia_unref(value);
  /* an unpaired surrogate is exact in UTF-16 and U+FFFD in UTF-8 */
  WORKS(goccia_new_string_utf16, engine, UNITS, 6, &value);
  WORKS(goccia_to_utf16, engine, value, &units, &length);
  if (length != 6 || memcmp(units, UNITS, sizeof UNITS) != 0) fail("unpaired surrogates did not come back");
  lib.goccia_free(units);
  expect_text(engine, value, SIZED("a\xef\xbf\xbd\0\xef\xbf\xbd\xf0\x9f\x98\x80"));
  lib.goccia_unref(value);
  /* a lone byte, an overlong form, a surrogate and a character cut short */
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_string, engine, SIZED("a\xff"), &value);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_string, engine, SIZED("\xc0\x80"), &value);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_string, engine, SIZED("\xed\xa0\x80"), &value);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_string, engine, SIZED("\xe2\x82"), &value);
  expect_held(engine, 0);
  destroy(engine);
}

static void values_and_scopes(void) {
  static const uint64_t NANS[] = {0x7ff8000000000000, 0x7ff0000000000001, 0xfff8000000000000,
                                  0xfffb000000001000, 0xfffc000000000001, 0xffffffffffffffff};
  goccia_engine engine = create();
  goccia_value none = {0}, object, kept, value, global;
  goccia_scope outer, inner;
  goccia_type type;
  double number;
  size_t i;
  /* every NaN is the script's one NaN: the bits of the engine's own values are NaNs too */
  for (i = 0; i < sizeof NANS / sizeof NANS[0]; i++) {
    memcpy(&number, &NANS[i], sizeof number);
    WORKS(goccia_new_number, engine, number, &value);
    WORKS(goccia_type_of, engine, value, &type);
    WORKS(goccia_to_number, engine, value, &number);
    if (type != GOCCIA_TYPE_NUMBER || number == number) fail("NaN %lu is type %d and %g", (unsigned long)i, type, number);
    lib.goccia_unref(value);
  }
  object = evaluate(engine, "globalThis.point = { x: 4, name: 'here' }");
  WORKS(goccia_type_of, engine, object, &type);
  if (type != GOCCIA_TYPE_OBJECT) fail("an object's type is %d", type);
  WORKS(goccia_scope_open, engine, &outer);
  WORKS(goccia_get, engine, object, SIZED("name"), &value);
  WORKS(goccia_scope_open, engine, &inner);
  WORKS(goccia_new_number, engine, 0.5, &value);
  WORKS(goccia_get, engine, object, SIZED("x"), &kept);
  expect_held(engine, 4);
  WORKS(goccia_scope_close, engine, inner, kept);
  expect_held(engine, 3);
  FAILS(GOCCIA_RELEASED, goccia_to_number, engine, value, &number);
  WORKS(goccia_to_number, engine, kept, &number);
  if (number != 4) fail("x is %g", number);
  WORKS(goccia_ref, kept);
  WORKS(goccia_scope_close, engine, outer, none);
  expect_held(engine, 2);
  FAILS(GOCCIA_RELEASED, goccia_scope_close, engine, outer, none);
  WORKS(goccia_to_number, engine, kept, &number);
  /* let go of twice, which a count that is only lowered would not notice */
  if (lib.goccia_unref(kept) != GOCCIA_OK) fail("goccia_unref did not take the last hold");
  if (lib.goccia_unref(kept) != GOCCIA_RELEASED) fail("goccia_unref took a hold that is not there");
  FAILS(GOCCIA_RELEASED, goccia_ref, kept);
  if (lib.goccia_unref(none) != GOCCIA_OK) fail("letting go of no value failed");
  FAILS(GOCCIA_NO_VALUE, goccia_ref, none);
  FAILS(GOCCIA_NO_VALUE, goccia_get, engine, none, SIZED("x"), &value);
  WORKS(goccia_global, engine, &global);
  /* of a script's declarations, var and function are properties of the global object */
  lib.goccia_unref(evaluate(engine, "var a = 1; function b() {} let c = 1; const d = 1; class e {}"));
  for (i = 0; i < 5; i++) {
    char declared[2] = {(char)('a' + i), 0};
    WORKS(goccia_get, engine, global, declared, 1, &value);
    WORKS(goccia_type_of, engine, value, &type);
    if ((type != GOCCIA_TYPE_UNDEFINED) != (i < 2)) fail("the global object's %s is of type %d", declared, type);
    lib.goccia_unref(value);
  }
  WORKS(goccia_get, engine, global, SIZED("point"), &value);
  WORKS(goccia_get, engine, value, SIZED("name"), &kept);
  expect_text(engine, kept, SIZED("here"));
  lib.goccia_unref(kept);
  lib.goccia_unref(value);
  lib.goccia_unref(global);
  lib.goccia_unref(object);
  expect_held(engine, 0);
  destroy(engine);
}

static goccia_status never_called(goccia_engine engine, void *data, const goccia_value *self,
                                  const goccia_value *arguments, size_t count, goccia_value *result,
                                  goccia_error **error) {
  (void)engine, (void)data, (void)self, (void)arguments, (void)count, (void)result, (void)error;
  fail("a function that was never made was called");
}

static void spoil(void *data) { *(int *)data = 0; }

static void mistakes(void) {
  int kept_data = 1;
  goccia_config *config;
  goccia_engine engine = create(), ended;
  goccia_value value = {1, 1}, old, result;
  size_t length;
  double number = 7;
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_number, engine, 1, NULL);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_string, engine, NULL, 3, &value);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_string, engine, NULL, GOCCIA_NUL_TERMINATED, &value);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_run, engine, SIZED("x"), SIZED("1"), 3, NULL);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_function, engine, SIZED("f"), 0, NULL, NULL, NULL, &value);
  /* the data stays the program's */
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_new_function, engine, SIZED("\xff"), 0, never_called, &kept_data, spoil, &value);
  old = evaluate(engine, "({})");
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_to_text, engine, old, NULL, &length);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_call, engine, old, old, NULL, 1, &result);
  /* the script's own mistake is no refusal */
  FAILS(GOCCIA_THROWN, goccia_call, engine, old, old, NULL, 0, &result);
  FAILS(GOCCIA_THROWN, goccia_run, engine, SIZED("x"), SIZED("null.x"), GOCCIA_SOURCE_SCRIPT, NULL);
  destroy(engine);
  FAILS(GOCCIA_ENGINE_ENDED, goccia_to_number, engine, old, &number);
  if (number != 0) fail("a failed call left %g as its result", number);
  FAILS(GOCCIA_ENGINE_ENDED, goccia_ref, old);
  FAILS(GOCCIA_ENGINE_ENDED, goccia_engine_free, engine);
  if (!kept_data) fail("the data of a function that could not be made was cleaned up");
  FAILS(GOCCIA_ENGINE_ENDED, goccia_new_number, 0, 1, &value);
  if (lib.goccia_unref(old) != GOCCIA_OK) fail("a value cannot be let go of once its engine was freed");
  if (lib.goccia_wake(engine) != GOCCIA_ENGINE_ENDED || lib.goccia_stop(engine, 1) != GOCCIA_ENGINE_ENDED)
    fail("a freed engine can be woken or stopped");
  ended = engine;
  engine = create();
  if (engine == ended) fail("an engine got a freed one's number");
  FAILS(GOCCIA_OTHER_ENGINE, goccia_to_number, engine, old, &number);
  destroy(engine);
  WORKS(goccia_config_new, &config);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_language, config, SIZED("compat-everything"), 1);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_time_limit, config, -1);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_time_limit, NULL, 1);
  lib.goccia_config_free(config);
  lib.goccia_config_free(NULL);
  lib.goccia_error_free(NULL);
  lib.goccia_free(NULL);
}

static void *free_error(void *error) {
  lib.goccia_error_free(error);
  return NULL;
}

static void errors_in_detail(void) {
  goccia_engine engine = create();
  goccia_error *error = NULL, *later = NULL;
  goccia_value value, message;
  pthread_t thread;
  goccia_status status = lib.goccia_run(engine, SIZED("made.js"), SIZED("const make = () => {\n  throw new RangeError('too far');\n};\nmake();"),
                                        GOCCIA_SOURCE_SCRIPT, NULL, &error);
  if (status != GOCCIA_THROWN || lib.goccia_error_status(error) != status) fail("the run returned %d", status);
  if (strcmp(lib.goccia_error_name(error, NULL), "RangeError") || strcmp(lib.goccia_error_message(error, NULL), "too far"))
    fail("the error is %s: %s", lib.goccia_error_name(error, NULL), lib.goccia_error_message(error, NULL));
  if (!strstr(lib.goccia_error_stack(error, NULL), "make")) fail("the stack is: %s", lib.goccia_error_stack(error, NULL));
  if (!strstr(lib.goccia_error_file(error, NULL), "made.js") || lib.goccia_error_line(error) != 2 ||
      lib.goccia_error_column(error) < 1)
    fail("the error was made in %s:%d:%d", lib.goccia_error_file(error, NULL), lib.goccia_error_line(error),
         lib.goccia_error_column(error));
  /* later calls change nothing about it, and its value is held by it alone */
  FAILS(GOCCIA_NOT_COMPILED, goccia_run, engine, SIZED("x"), SIZED("let = ;"), GOCCIA_SOURCE_SCRIPT, NULL);
  expect_held(engine, 1);
  lib.goccia_error_value(error, &value);
  WORKS(goccia_get, engine, value, SIZED("message"), &message);
  expect_text(engine, message, SIZED("too far"));
  lib.goccia_unref(message);
  start(&thread, free_error, error);
  THREADS(pthread_join(thread, NULL));
  expect_held(engine, 0);
  /* something else than an error is thrown, and the error lives longer than its engine */
  status = lib.goccia_run(engine, SIZED("x"), SIZED("throw 42"), GOCCIA_SOURCE_SCRIPT, NULL, &later);
  destroy(engine);
  if (status != GOCCIA_THROWN || *lib.goccia_error_name(later, NULL) || strcmp(lib.goccia_error_message(later, NULL), "42"))
    fail("throw 42 gave %d and %s", status, lib.goccia_error_message(later, NULL));
  lib.goccia_error_free(later);
}

/* ---- cases: callbacks ---- */

struct counter {
  int calls, cleaned;
  goccia_value kept;
};

static void clean(void *data) {
  struct counter *counter = data;
  counter->cleaned++;
  lib.goccia_unref(counter->kept);
}

/* adds up its arguments */
static goccia_status add(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                         size_t count, goccia_value *result, goccia_error **error) {
  double sum = 0, number;
  size_t i;
  (void)self;
  ((struct counter *)data)->calls++;
  for (i = 0; i < count; i++) {
    goccia_status status = lib.goccia_to_number(engine, arguments[i], &number, error);
    if (status) return status;
    sum += number;
  }
  return lib.goccia_new_number(engine, sum, result, error);
}

/* calls its first argument with the others */
static goccia_status call_first(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                                size_t count, goccia_value *result, goccia_error **error) {
  (void)data;
  return lib.goccia_call(engine, arguments[0], *self, arguments + 1, count - 1, result, error);
}

static goccia_status refuse(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                            size_t count, goccia_value *result, goccia_error **error) {
  (void)self, (void)arguments, (void)data, (void)result;
  if (count == 0) return lib.goccia_fail(SIZED("the disk is full"), error);
  if (count == 1) return 1000; /* a status of the program's own, and no error */
  if (count == 2) return lib.goccia_throw(engine, arguments[1], error);
  if (count == 3) return lib.goccia_throw_error(engine, SIZED("RangeError"), SIZED("not that far"), error);
  if (count == 5) {
    lib.goccia_fail(SIZED("a reason of mine"), error);
    return 1001; /* not the error's */
  }
  return GOCCIA_THROWN; /* without having thrown */
}

static goccia_status meddle(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                            size_t count, goccia_value *result, goccia_error **error) {
  struct counter *counter = data;
  (void)self, (void)count, (void)result, (void)error;
  counter->kept = arguments[0];
  WORKS(goccia_ref, counter->kept);
  FAILS(GOCCIA_REFUSED, goccia_engine_free, engine);
  FAILS(GOCCIA_REFUSED, goccia_run, engine, SIZED("x"), SIZED("1"), GOCCIA_SOURCE_SCRIPT, NULL);
  FAILS(GOCCIA_REFUSED, goccia_run_pending, engine, 0);
  return GOCCIA_OK;
}

static void define(goccia_engine engine, const char *name, goccia_function function, struct counter *data) {
  goccia_value set = evaluate(engine, "(name, value) => { globalThis[name] = value; }"), none = {0}, arguments[2];
  WORKS(goccia_new_string, engine, name, GOCCIA_NUL_TERMINATED, &arguments[0]);
  WORKS(goccia_new_function, engine, name, GOCCIA_NUL_TERMINATED, 2, function, data, data ? clean : NULL, &arguments[1]);
  WORKS(goccia_call, engine, set, none, arguments, 2, NULL);
  lib.goccia_unref(arguments[0]);
  lib.goccia_unref(arguments[1]);
  lib.goccia_unref(set);
}

static goccia_error *elsewhere;

/* fails with another engine's error */
static goccia_status pass_on(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                             size_t count, goccia_value *result, goccia_error **error) {
  (void)engine, (void)data, (void)self, (void)arguments, (void)count, (void)result;
  *error = elsewhere;
  return lib.goccia_error_status(elsewhere);
}

static void callbacks(void) {
  goccia_engine engine = create();
  struct counter counter = {0}, meddler = {0};
  /* another engine's error is thrown on with its message */
  if (lib.goccia_run(engine, SIZED("x"), SIZED("throw new TypeError('from elsewhere \u2713')"), GOCCIA_SOURCE_SCRIPT, NULL,
                     &elsewhere) != GOCCIA_THROWN)
    fail("a throw did not throw");
  destroy(engine);
  engine = create();
  define(engine, "passOn", pass_on, NULL);
  expect(engine, GOCCIA_OK, "try { passOn() } catch (e) { `${e instanceof Error} ${e.name} ${e.message}` }",
         "true Error from elsewhere \xe2\x9c\x93");
  define(engine, "add", add, &counter);
  define(engine, "callFirst", call_first, NULL);
  define(engine, "refuse", refuse, NULL);
  define(engine, "meddle", meddle, &meddler);
  expect_held(engine, 0);
  expect(engine, GOCCIA_OK, "add.name + add.length + add(1, 2.5, 3, 4, 5, 6, 7, 8, 9, 10)", "add255.5");
  expect(engine, GOCCIA_OK, "let total = 0; for (let i = 0; i < 100000; i++) total = add(total, 1); total", "100000");
  if (counter.calls != 100001) fail("the function was called %d times", counter.calls);
  /* what fails in a call of the function's own goes on as it was */
  expect(engine, GOCCIA_OK, "const mark = {}; try { callFirst(() => { throw mark; }) } catch (e) { e === mark }", "true");
  expect(engine, GOCCIA_OK, "try { add(1, Symbol()) } catch (e) { e.name }", "TypeError");
  expect(engine, GOCCIA_OK, "callFirst.call('me', function (...rest) { return this + rest.length; }, 1, 2)", "me2");
  /* its own errors */
  expect(engine, GOCCIA_OK, "try { refuse(1, mark) } catch (e) { e === mark }", "true");
  expect(engine, GOCCIA_THROWN, "refuse(1, 2, 3)", "RangeError: not that far");
  expect(engine, GOCCIA_OK, "try { refuse(1, 2, 3, 4) } catch (e) { e.name }", "Error");
  /* anything but a throw ends the script past every catch, and the error comes back whole */
  expect(engine, GOCCIA_OK, "var seen = ''; seen", "");
  expect(engine, GOCCIA_CALLBACK_FAILED, "try { callFirst(() => refuse()) } catch { seen += 'catch' } finally { seen += 'finally' }",
         "the disk is full");
  expect(engine, 1000, "try { refuse(1) } catch { seen += 'catch' }", "");
  expect(engine, 1001, "try { refuse(1, 2, 3, 4, 5) } catch { seen += 'catch' }", "a reason of mine");
  expect(engine, GOCCIA_OK, "seen + 'still here'", "still here");
  expect(engine, GOCCIA_OK, "meddle({}); 1", "1");
  if (meddler.cleaned) fail("a function in use was cleaned up");
  /* a function that nothing can call any more goes, and its data after it */
  expect(engine, GOCCIA_OK, "add = undefined; for (let i = 0; i < 40; i++) new ArrayBuffer(8 << 20); 1", "1");
  expect(engine, GOCCIA_OK, "1", "1");
  if (counter.cleaned != 1) fail("the data of a function that is gone was cleaned up %d times", counter.cleaned);
  destroy(engine);
  if (counter.cleaned != 1 || meddler.cleaned != 1)
    fail("the functions were cleaned up %d and %d times", counter.cleaned, meddler.cleaned);
}

/* ---- cases: time and other threads ---- */

static long long now_ms(void) {
  struct timespec t;
  if (clock_gettime(CLOCK_MONOTONIC, &t)) fail("clock_gettime");
  return (long long)t.tv_sec * 1000 + t.tv_nsec / 1000000;
}

static void pending_work(void) {
  goccia_engine engine = create();
  goccia_pending left;
  int64_t due;
  long long begun = now_ms();
  WORKS(goccia_pending_state, engine, &left, &due);
  if (left != GOCCIA_PENDING_NONE || due != -1) fail("a new engine has something to do");
  lib.goccia_unref(evaluate(engine, "var log = []; setTimeout(() => log.push('timer'), 1500);"
                                    "setTimeout(() => { throw new Error('late') }, 1); Promise.resolve().then(() => log.push('job'))"));
  lib.goccia_unref(evaluate(engine, "if (log.join() !== 'job') throw log"));
  WORKS(goccia_pending_state, engine, &left, &due);
  if (left != GOCCIA_PENDING_WORK || due < 0 || due > 1500) fail("the timers are state %d and due in %lld ms", left, (long long)due);
  FAILS_ONCE(GOCCIA_THROWN, goccia_run_pending, engine, 10000);
  WORKS(goccia_run_pending, engine, 0);
  if (now_ms() - begun < 1500) lib.goccia_unref(evaluate(engine, "if (log.join() !== 'job') throw log"));
  WORKS(goccia_run_pending, engine, -1);
  expect(engine, GOCCIA_OK, "log.join()", "job,timer");
  if (now_ms() - begun < 1495) fail("a timer of 1500 ms fired after %lld ms", now_ms() - begun);
  WORKS(goccia_run_pending, engine, -1);
  lib.goccia_unref(evaluate(engine, "export {}; await new Promise(() => {});"));
  WORKS(goccia_pending_state, engine, &left, NULL);
  if (left != GOCCIA_PENDING_WAITING) fail("a module that waits for nothing is state %d", left);
  destroy(engine);
}

static struct {
  goccia_engine engine;
  goccia_value value;
  uint64_t ticket;
} shared;

static void nap(unsigned milliseconds) { usleep(milliseconds * 1000); }

static void *wake_soon(void *unused) {
  (void)unused;
  nap(50);
  if (lib.goccia_wake(shared.engine) != GOCCIA_OK) fail("goccia_wake failed");
  return NULL;
}

static void *stop_soon(void *unused) {
  (void)unused;
  nap(50);
  if (lib.goccia_stop(shared.engine, shared.ticket) != GOCCIA_OK) fail("goccia_stop failed");
  return NULL;
}

/* runs a call that never ends until it is stopped, and is stopped with its ticket once more after it */
static void stop_a_call(goccia_engine engine) {
  goccia_value function, self = {0}, result, holder;
  goccia_error *error;
  goccia_status status;
  pthread_t thread;
  uint64_t late;
  function = evaluate(engine, "globalThis.spin = () => { try { for (;;) {} } catch {} }; (() => 7)");
  /* a call that is refused before it runs anything uses its ticket up too */
  WORKS(goccia_make_stoppable, engine, &late);
  FAILS_ONCE(GOCCIA_INVALID_ARGUMENT, goccia_call, engine, function, self, NULL, 1, &result);
  if (lib.goccia_stop(engine, late) != GOCCIA_OK) fail("a late goccia_stop failed");
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  WORKS(goccia_make_stoppable, engine, &late);
  FAILS_ONCE(GOCCIA_INVALID_ARGUMENT, goccia_run, engine, SIZED("x"), SIZED("\xff"), GOCCIA_SOURCE_SCRIPT, NULL);
  if (lib.goccia_stop(engine, late) != GOCCIA_OK) fail("a late goccia_stop failed");
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  holder = evaluate(engine, "({ get slow() { return 1 }, get never() { for (;;) {} } })");
  /* what is read for the call before it leaves it its ticket */
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  WORKS(goccia_get, engine, holder, SIZED("slow"), &result);
  lib.goccia_unref(result);
  WORKS(goccia_call, engine, function, self, NULL, 0, &result);
  lib.goccia_unref(result);
  late = shared.ticket;
  /* that call used it up */
  if (lib.goccia_stop(engine, late) != GOCCIA_OK) fail("a late goccia_stop failed");
  WORKS(goccia_call, engine, function, self, NULL, 0, &result);
  lib.goccia_unref(result);
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  lib.goccia_unref(function);
  /* a call and a getter that do not end */
  function = evaluate(engine, "spin");
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  start(&thread, stop_soon, NULL);
  status = lib.goccia_call(engine, function, self, NULL, 0, &result, &error);
  THREADS(pthread_join(thread, NULL));
  if (status != GOCCIA_STOPPED) fail("a stopped goccia_call gave %d", status);
  lib.goccia_error_free(error);
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  start(&thread, stop_soon, NULL);
  status = lib.goccia_get(engine, holder, SIZED("never"), &result, NULL);
  THREADS(pthread_join(thread, NULL));
  if (status != GOCCIA_STOPPED) fail("a stopped getter gave %d", status);
  /* the call that it was read for is stopped before it begins, and the one after that runs */
  if (lib.goccia_call(engine, function, self, NULL, 0, &result, NULL) != GOCCIA_STOPPED) fail("the call went on");
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  lib.goccia_unref(function);
  lib.goccia_unref(holder);
}

/* fails with a status of its own, after the time limit of the call that it is in */
static goccia_status fail_late(goccia_engine engine, void *data, const goccia_value *self,
                               const goccia_value *arguments, size_t count, goccia_value *result, goccia_error **error) {
  (void)engine, (void)data, (void)self, (void)arguments, (void)count, (void)result, (void)error;
  nap(500);
  return 1000;
}

static void expect_pending(goccia_engine engine, const char *after, goccia_pending expected) {
  goccia_pending left;
  WORKS(goccia_pending_state, engine, &left, NULL);
  if (left != expected) fail("%s left state %d and not %d", after, left, expected);
}

/* a stop before a call began leaves the work, and one while it waits drops it */
static void stop_with_work_left(goccia_engine engine) {
  goccia_status status;
  pthread_t thread;
  lib.goccia_unref(evaluate(engine, "setTimeout(() => {}, 100000)"));
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  if (lib.goccia_stop(engine, shared.ticket) != GOCCIA_OK) fail("an early goccia_stop failed");
  status = lib.goccia_run_pending(engine, -1, NULL);
  if (status != GOCCIA_STOPPED) fail("a goccia_run_pending stopped before it began gave %d", status);
  expect_pending(engine, "a stop before the call", GOCCIA_PENDING_WORK);
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  start(&thread, stop_soon, NULL);
  status = lib.goccia_run_pending(engine, -1, NULL);
  THREADS(pthread_join(thread, NULL));
  if (status != GOCCIA_STOPPED) fail("a goccia_run_pending stopped in its wait gave %d", status);
  expect_pending(engine, "a stop during the wait", GOCCIA_PENDING_NONE);
}

static void wake_and_stop(void) {
  goccia_config *config;
  pthread_t thread;
  long long begun = now_ms();
  shared.engine = create();
  lib.goccia_unref(evaluate(shared.engine, "setTimeout(() => {}, 100000)"));
  start(&thread, wake_soon, NULL);
  WORKS(goccia_run_pending, shared.engine, -1);
  THREADS(pthread_join(thread, NULL));
  if (now_ms() - begun > 20000) fail("goccia_wake did not end the wait");
  WORKS(goccia_make_stoppable, shared.engine, &shared.ticket);
  start(&thread, stop_soon, NULL);
  expect(shared.engine, GOCCIA_STOPPED, "try { for (;;) {} } catch { } finally { globalThis.after = 1 }",
         "Execution was cancelled by the host");
  THREADS(pthread_join(thread, NULL));
  /* a ticket is for one call: this one is over */
  if (lib.goccia_stop(shared.engine, shared.ticket) != GOCCIA_OK) fail("a late goccia_stop failed");
  expect(shared.engine, GOCCIA_OK, "typeof after", "undefined");
  stop_a_call(shared.engine);
  stop_with_work_left(shared.engine);
  destroy(shared.engine);
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_time_limit, config, 300);
  shared.engine = create_with(config);
  expect(shared.engine, GOCCIA_TIMEOUT, "for (;;) {}", "Execution timed out after 300ms");
  expect(shared.engine, GOCCIA_OK, "1 + 1", "2");
  /* a callback's failure leaves the work, and drops it once the time limit has passed */
  define(shared.engine, "refuse", refuse, NULL);
  define(shared.engine, "failLate", fail_late, NULL);
  if (lib.goccia_run(shared.engine, SIZED("x"), SIZED("setTimeout(() => {}, 100000); refuse(1)"),
                     GOCCIA_SOURCE_SCRIPT, NULL, NULL) != 1000)
    fail("a callback's status was not returned");
  expect_pending(shared.engine, "a callback's failure", GOCCIA_PENDING_WORK);
  if (lib.goccia_run(shared.engine, SIZED("x"), SIZED("failLate()"), GOCCIA_SOURCE_SCRIPT, NULL, NULL) != 1000)
    fail("a late callback's status was not returned");
  expect_pending(shared.engine, "a callback's failure after the time limit", GOCCIA_PENDING_NONE);
  destroy(shared.engine);
}

/* ---- cases: several engines on a thread ---- */

/* four engines on this thread, used in turn and freed in an order that `round` picks: what one's script did is not in
   the others, and each keeps its own until it is freed */
static void engines_in_turn(void) {
  static int round;
  goccia_engine engines[4];
  goccia_value values[4];
  char source[256], text[32];
  int i, turn, first = round++ % 4;
  for (i = 0; i < 4; i++) {
    engines[i] = create();
    snprintf(source, sizeof source,
             "var own = %d, calls = 0; Array.prototype.own = own; "
             "var all = Array.from({ length: 2000 }, (_, i) => ({ i })); String([].own)",
             i);
    snprintf(text, sizeof text, "%d", i);
    expect(engines[i], GOCCIA_OK, source, text);
    values[i] = evaluate(engines[i], "[own, 'kept'].join()");
  }
  for (turn = 1; turn <= 3; turn++)
    for (i = 3; i >= 0; i--) {
      snprintf(text, sizeof text, "%d,%d,1999000", i, turn);
      expect(engines[i], GOCCIA_OK, "[[].own, ++calls, all.reduce((n, o) => n + o.i, 0)].join()", text);
    }
  expect(engines[1], GOCCIA_THROWN, "null.missing", "TypeError: Cannot read properties of null (reading 'missing')");
  for (i = 0; i < 4; i++) {
    int freed = (first + i * 3) % 4;
    destroy(engines[freed]);
    if (lib.goccia_unref(values[freed]) != GOCCIA_OK) fail("a freed engine's value could not be let go of");
    for (turn = i + 1; turn < 4; turn++) {
      int left = (first + turn * 3) % 4;
      snprintf(text, sizeof text, "%d,%d", left, 4 + i);
      expect(engines[left], GOCCIA_OK, "[own, ++calls].join()", text);
      snprintf(text, sizeof text, "%d,kept", left);
      expect_text(engines[left], values[left], text, strlen(text));
      expect_held(engines[left], 1);
    }
  }
}

/* two engines, the first freed first or last; what one has left to do is its own */
static void two_engines(int first_goes_first) {
  goccia_engine first = create(), second = create(), left = first_goes_first ? second : first;
  goccia_value value, none = {0}, result = {1, 1};
  goccia_pending pending;
  goccia_type type;
  if (first == second) fail("two engines have one number");
  lib.goccia_unref(evaluate(first, "var log = []; setTimeout(() => log.push('first'), 1)"));
  WORKS(goccia_pending_state, second, &pending, NULL);
  if (pending != GOCCIA_PENDING_NONE) fail("a timer of one engine is state %d of the other", pending);
  WORKS(goccia_run_pending, second, -1);
  WORKS(goccia_pending_state, first, &pending, NULL);
  if (pending != GOCCIA_PENDING_WORK) fail("the engine with the timer is in state %d", pending);
  WORKS(goccia_run_pending, first, -1);
  expect(first, GOCCIA_OK, "log.join()", "first");
  /* one engine's value is nothing to the other */
  value = evaluate(first, "() => 1");
  FAILS(GOCCIA_OTHER_ENGINE, goccia_type_of, second, value, &type);
  FAILS(GOCCIA_OTHER_ENGINE, goccia_get, second, value, SIZED("name"), &result);
  FAILS(GOCCIA_OTHER_ENGINE, goccia_call, second, value, none, NULL, 0, &result);
  if (memcmp(&result, &none, sizeof none)) fail("a refused call left a result");
  WORKS(goccia_call, first, value, none, NULL, 0, &result);
  if (lib.goccia_unref(value) != GOCCIA_OK || lib.goccia_unref(result) != GOCCIA_OK) fail("goccia_unref failed");
  destroy(first_goes_first ? first : second);
  FAILS(GOCCIA_ENGINE_ENDED, goccia_run, first_goes_first ? first : second, SIZED("x"), SIZED("1"), GOCCIA_SOURCE_SCRIPT,
        NULL);
  expect(left, GOCCIA_OK, "[1, 2].map((n) => n * 2).join()", "2,4");
  expect_held(left, 0);
  if (lib.goccia_shutdown() != GOCCIA_REFUSED) fail("goccia_shutdown took the other engine away");
  destroy(left);
}

static void several_engines_on_a_thread(void) {
  int i;
  two_engines(1);
  two_engines(0);
  for (i = 0; i < 4; i++) engines_in_turn();
  expect_steady("four engines at a time on a thread", engines_in_turn, NULL, 2, 8, 4096);
}

/* runs the text of its first argument in the engine that `data` names, and gives its result as text */
static goccia_status ask(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                         size_t count, goccia_value *result, goccia_error **error) {
  goccia_engine asked = *(goccia_engine *)data;
  goccia_value value;
  char *text;
  size_t length;
  goccia_status status = lib.goccia_to_text(engine, arguments[0], &text, &length, error);
  (void)self, (void)count;
  if (status) return status;
  status = lib.goccia_run(asked, SIZED("asked.js"), text, length, GOCCIA_SOURCE_SCRIPT, &value, error);
  lib.goccia_free(text);
  if (status) return status;
  status = lib.goccia_to_text(asked, value, &text, &length, error);
  lib.goccia_unref(value);
  if (status) return status;
  status = lib.goccia_new_string(engine, text, length, result, error);
  lib.goccia_free(text);
  return status;
}

/* what a callback of one engine may do with one that is inside a call further up, whose function it calls. `data` is
   that engine */
static goccia_status use_the_outer(goccia_engine engine, void *data, const goccia_value *self,
                                   const goccia_value *arguments, size_t count, goccia_value *result,
                                   goccia_error **error) {
  goccia_engine outer = *(goccia_engine *)data;
  goccia_value global, function, value, none = {0};
  goccia_pending left;
  int32_t jit, own_jit;
  double number;
  (void)self, (void)arguments, (void)count;
  FAILS(GOCCIA_REFUSED, goccia_engine_free, outer);
  FAILS(GOCCIA_REFUSED, goccia_run, outer, SIZED("x"), SIZED("1"), GOCCIA_SOURCE_SCRIPT, NULL);
  FAILS(GOCCIA_REFUSED, goccia_run_pending, outer, 0);
  FAILS(GOCCIA_REFUSED, goccia_pending_state, outer, &left, NULL);
  FAILS(GOCCIA_REFUSED, goccia_engine_free, engine);
  WORKS(goccia_uses_jit, outer, &jit);
  WORKS(goccia_uses_jit, engine, &own_jit);
  if (jit != own_jit) fail("one engine of the thread has the JIT and the other not");
  WORKS(goccia_global, outer, &global);
  WORKS(goccia_get, outer, global, SIZED("twice"), &function);
  WORKS(goccia_new_number, outer, 21, &value);
  /* the result may take the place of an argument */
  WORKS(goccia_call, outer, function, none, &value, 1, &value);
  WORKS(goccia_to_number, outer, value, &number);
  return lib.goccia_new_number(engine, number, result, error);
}

/* makes an engine, uses it and frees it */
static goccia_status make_another(goccia_engine engine, void *data, const goccia_value *self,
                                  const goccia_value *arguments, size_t count, goccia_value *result,
                                  goccia_error **error) {
  goccia_engine another = create();
  (void)data, (void)self, (void)arguments, (void)count;
  expect(another, GOCCIA_OK, "typeof ask + [1, 2, 3].length", "undefined3");
  destroy(another);
  return lib.goccia_new_string(engine, SIZED("made"), result, error);
}

/* frees the engine that `data` names */
static goccia_status free_the_other(goccia_engine engine, void *data, const goccia_value *self,
                                    const goccia_value *arguments, size_t count, goccia_value *result,
                                    goccia_error **error) {
  (void)engine, (void)self, (void)arguments, (void)count, (void)result;
  return lib.goccia_engine_free(*(goccia_engine *)data, error);
}

static void define_for(goccia_engine engine, const char *name, goccia_function function, goccia_engine *data) {
  goccia_value global = {0}, made;
  goccia_value set = evaluate(engine, "(value) => { globalThis[value.name] = value; }");
  WORKS(goccia_new_function, engine, name, GOCCIA_NUL_TERMINATED, 0, function, data, NULL, &made);
  WORKS(goccia_call, engine, set, global, &made, 1, NULL);
  lib.goccia_unref(made);
  lib.goccia_unref(set);
}

static void engine_in_a_callback(void) {
  static goccia_engine outer, inner;
  outer = create();
  inner = create();
  define_for(outer, "ask", ask, &inner);
  define_for(outer, "makeAnother", make_another, NULL);
  define_for(outer, "freeInner", free_the_other, &inner);
  define_for(inner, "useTheOuter", use_the_outer, &outer);
  expect(outer, GOCCIA_OK, "var where = 'outer', twice = (n) => n * 2; where", "outer");
  expect(inner, GOCCIA_OK, "var where = 'inner'; where", "inner");
  expect(outer, GOCCIA_OK, "[where, ask('where'), where, ask('typeof ask'), typeof useTheOuter].join()",
         "outer,inner,outer,undefined,undefined");
  /* many changes of engine inside one loop, with garbage in both */
  expect(outer, GOCCIA_OK,
         "let sum = 0; for (let i = 0; i < 2000; i++) sum += Number(ask(`[${i}, 1].map((n) => ({ n })).length`)); sum",
         "4000");
  /* back into the engine that is inside a call: its functions can be called, and it cannot be run or freed */
  expect(outer, GOCCIA_OK, "ask('useTheOuter()')", "42");
  expect(outer, GOCCIA_OK, "makeAnother() + where", "madeouter");
  /* what the inner engine's script throws is an Error here, and both go on */
  expect(outer, GOCCIA_OK,
         "try { ask('null.missing') } catch (e) { `${e instanceof Error} ${e.name} ${e.message}` }",
         "true Error Cannot read properties of null (reading 'missing')");
  expect(outer, GOCCIA_THROWN, "ask('throw new RangeError(`too far`)')", "Error: too far");
  expect(outer, GOCCIA_OK, "try { ask('throw new Error()') } catch (e) { e.message }", "");
  expect(outer, GOCCIA_OK, "ask('where') + where", "innerouter");
  /* the inner engine is in no call, so it can be freed from inside the outer one's */
  expect(outer, GOCCIA_OK, "freeInner(); where", "outer");
  FAILS(GOCCIA_ENGINE_ENDED, goccia_run, inner, SIZED("x"), SIZED("1"), GOCCIA_SOURCE_SCRIPT, NULL);
  expect(outer, GOCCIA_ENGINE_ENDED, "try { ask('1') } catch { }", "The engine was freed, or never made");
  expect(outer, GOCCIA_OK, "where + ' goes on'", "outer goes on");
  expect_held(outer, 0);
  destroy(outer);
}

/* asks the other engine to run without end, and gives the status of that */
static goccia_status ask_for_a_loop(goccia_engine engine, void *data, const goccia_value *self,
                                    const goccia_value *arguments, size_t count, goccia_value *result,
                                    goccia_error **error) {
  goccia_status status = lib.goccia_run(*(goccia_engine *)data, SIZED("asked.js"), SIZED("for (;;) {}"),
                                        GOCCIA_SOURCE_SCRIPT, NULL, NULL);
  (void)self, (void)arguments, (void)count;
  return lib.goccia_new_number(engine, status, result, error);
}

static pthread_t stopping;

static goccia_status stop_the_outer_soon(goccia_engine engine, void *data, const goccia_value *self,
                                         const goccia_value *arguments, size_t count, goccia_value *result,
                                         goccia_error **error) {
  (void)engine, (void)data, (void)self, (void)arguments, (void)count, (void)result, (void)error;
  start(&stopping, stop_soon, NULL);
  return GOCCIA_OK;
}

static void limits_of_two_engines(void) {
  static goccia_engine outer, inner;
  goccia_config *config;
  goccia_error *error;
  goccia_status status;
  pthread_t thread;
  outer = create();
  inner = create();
  define_for(outer, "askForALoop", ask_for_a_loop, &inner);
  /* the inner engine's ticket ends its call, and the outer one's script goes on */
  shared.engine = inner;
  WORKS(goccia_make_stoppable, inner, &shared.ticket);
  start(&thread, stop_soon, NULL);
  expect(outer, GOCCIA_OK, "askForALoop()", "20");
  THREADS(pthread_join(thread, NULL));
  /* so does a stop between the two: the ticket is for one engine's next call, whatever the other does meanwhile */
  WORKS(goccia_make_stoppable, inner, &shared.ticket);
  if (lib.goccia_stop(inner, shared.ticket) != GOCCIA_OK) fail("goccia_stop failed");
  if (lib.goccia_stop(outer, shared.ticket) != GOCCIA_OK) fail("goccia_stop with another engine's ticket failed");
  expect(outer, GOCCIA_OK, "1 + 1", "2");
  expect(inner, GOCCIA_STOPPED, "1 + 1", "Execution was cancelled by the host");
  expect(inner, GOCCIA_OK, "1 + 1", "2");
  destroy(inner);
  /* a time limit of the inner engine's */
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_time_limit, config, 100);
  inner = create_with(config);
  expect(outer, GOCCIA_OK, "askForALoop() + ' and on'", "17 and on");
  destroy(inner);
  /* and a stop of the outer one's while the inner one runs: it ends once the callback is back */
  inner = create();
  shared.engine = outer;
  define_for(outer, "ask", ask, &inner);
  define(outer, "stopSoon", stop_the_outer_soon, NULL);
  WORKS(goccia_make_stoppable, outer, &shared.ticket);
  status = lib.goccia_run(outer, SIZED("x"),
                          SIZED("stopSoon(); ask('const end = Date.now() + 300; while (Date.now() < end) {} "
                                "globalThis.done = 1'); for (;;) {}"),
                          GOCCIA_SOURCE_SCRIPT, NULL, &error);
  THREADS(pthread_join(stopping, NULL));
  if (status != GOCCIA_STOPPED) fail("a stop of the outer engine's gave %d", status);
  lib.goccia_error_free(error);
  expect(inner, GOCCIA_OK, "done", "1");
  expect(outer, GOCCIA_OK, "typeof ask", "function");
  destroy(outer);
  destroy(inner);
}

/* everything but the three functions for any thread is refused, and changes nothing */
static void *use_foreign_engine(void *unused) {
  goccia_engine engine = shared.engine;
  goccia_value value = shared.value, result = {1, 1}, none = {0};
  goccia_scope scope;
  goccia_type type;
  goccia_pending left;
  uint64_t ticket;
  int64_t count;
  int32_t jit;
  double number;
  char *text;
  uint16_t *units;
  size_t length;
  (void)unused;
  FAILS(GOCCIA_WRONG_THREAD, goccia_run, engine, SIZED("x"), SIZED("1"), GOCCIA_SOURCE_SCRIPT, &result);
  if (memcmp(&result, &none, sizeof none)) fail("a refused run left a result");
  FAILS(GOCCIA_WRONG_THREAD, goccia_run_pending, engine, 0);
  FAILS(GOCCIA_WRONG_THREAD, goccia_pending_state, engine, &left, NULL);
  FAILS(GOCCIA_WRONG_THREAD, goccia_make_stoppable, engine, &ticket);
  FAILS(GOCCIA_WRONG_THREAD, goccia_uses_jit, engine, &jit);
  FAILS(GOCCIA_WRONG_THREAD, goccia_ref, value);
  FAILS(GOCCIA_WRONG_THREAD, goccia_scope_open, engine, &scope);
  FAILS(GOCCIA_WRONG_THREAD, goccia_scope_close, engine, 1, none);
  FAILS(GOCCIA_WRONG_THREAD, goccia_held_count, engine, &count);
  FAILS(GOCCIA_WRONG_THREAD, goccia_new_string_utf16, engine, NULL, 0, &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_to_utf16, engine, value, &units, &length);
  FAILS(GOCCIA_WRONG_THREAD, goccia_global, engine, &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_new_function, engine, SIZED("f"), 0, never_called, NULL, NULL, &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_throw, engine, value);
  FAILS(GOCCIA_WRONG_THREAD, goccia_throw_error, engine, SIZED("Error"), SIZED("a"));
  FAILS(GOCCIA_WRONG_THREAD, goccia_new_number, engine, 1, &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_new_string, engine, SIZED("a"), &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_type_of, engine, value, &type);
  FAILS(GOCCIA_WRONG_THREAD, goccia_to_number, engine, value, &number);
  FAILS(GOCCIA_WRONG_THREAD, goccia_to_text, engine, value, &text, &length);
  FAILS(GOCCIA_WRONG_THREAD, goccia_get, engine, value, SIZED("a"), &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_call, engine, value, none, NULL, 0, &result);
  FAILS(GOCCIA_WRONG_THREAD, goccia_engine_free, engine);
  return NULL;
}

static void engine_stays_on_its_thread(void) {
  pthread_t thread;
  shared.engine = create();
  shared.value = evaluate(shared.engine, "'the owner\\'s'");
  start(&thread, use_foreign_engine, NULL);
  THREADS(pthread_join(thread, NULL));
  expect_text(shared.engine, shared.value, SIZED("the owner's"));
  expect_held(shared.engine, 1);
  expect(shared.engine, GOCCIA_OK, "2 + 2", "4");
  destroy(shared.engine);
}

enum { MANY = 20000 };
static goccia_value many[MANY];

/* lets go of its part of the values while the engine's thread makes others, and once more */
static void *let_go(void *part) {
  int i;
  for (i = (int)(intptr_t)part; i < MANY; i += TOGETHER)
    if (lib.goccia_unref(many[i]) != GOCCIA_OK) fail("goccia_unref on another thread failed");
  for (i = (int)(intptr_t)part; i < MANY; i += TOGETHER)
    if (lib.goccia_unref(many[i]) != GOCCIA_RELEASED) fail("a second goccia_unref on another thread did not fail");
  return NULL;
}

/* a thread that only lets go, wakes and stops takes no memory for the library: not the place of its thread variables,
   84 KiB on Linux x64, which most systems make when a thread uses the first one, and no heap of its own */
static void *let_go_once(void *unused) {
  long long before = taken(), after;
  (void)unused;
  if (lib.goccia_unref(shared.value) || lib.goccia_wake(shared.engine) ||
      lib.goccia_stop(shared.engine, shared.ticket))
    fail("a function for any thread failed");
  after = taken();
  /* less than before is right: on macOS the thread of the round before can give its stack back after its
     pthread_join returned */
  if (after > before) fail("letting go, waking and stopping took %lld bytes", after - before);
  return NULL;
}

static void threads_that_let_go(void) {
  WORKS(goccia_new_number, shared.engine, 1, &shared.value);
  WORKS(goccia_make_stoppable, shared.engine, &shared.ticket);
  run_threads(1, let_go_once);
}

static void release_from_other_threads(void) {
  pthread_t threads[TOGETHER];
  goccia_value value;
  int i;
  shared.engine = create();
  for (i = 0; i < MANY; i++) WORKS(goccia_new_number, shared.engine, i, &many[i]);
  expect_held(shared.engine, MANY);
  for (i = 0; i < TOGETHER; i++) start(&threads[i], let_go, (void *)(intptr_t)i);
  for (i = 0; i < MANY; i++) {
    WORKS(goccia_new_string, shared.engine, SIZED("meanwhile"), &value);
    if (lib.goccia_unref(value) != GOCCIA_OK) fail("goccia_unref failed");
  }
  for (i = 0; i < TOGETHER; i++) THREADS(pthread_join(threads[i], NULL));
  expect_held(shared.engine, 0);
  expect_steady("threads that only let go of a value", threads_that_let_go, NULL, 40, 400, 4096);
  destroy(shared.engine);
}

static void *work(void *number) {
  char source[256], text[32];
  int i, id = (int)(intptr_t)number + 1;
  for (i = 0; i < 3; i++) {
    goccia_engine engine = create();
    meet(); /* every thread has an engine now */
    snprintf(source, sizeof source,
             "var own = %d; let all = []; for (let i = 0; i < 20000; i++) all.push({ value: own }); "
             "all.reduce((sum, item) => sum + item.value, 0)",
             id);
    snprintf(text, sizeof text, "%d", id * 20000);
    expect(engine, GOCCIA_OK, source, text);
    meet();
    snprintf(text, sizeof text, "%d", id);
    expect(engine, GOCCIA_OK, "own", text); /* no other engine's value */
    expect(engine, GOCCIA_THROWN, "throw new Error('thread')", "Error: thread");
    meet();
    destroy(engine);
  }
  return NULL;
}

static void threads_at_the_same_time(void) { run_threads(TOGETHER, work); }

/* one run while the thread has the settings `host`, checked under the C program's own, which printing needs */
static void run_under(struct settings host, struct settings original, goccia_engine engine, goccia_status status,
                      const char *source, const char *text) {
  char where[80];
  struct outcome got;
  snprintf(where, sizeof where, "under the host's settings %llx/%x: ", host.vector, host.x87);
  write_settings(host);
  got = run(engine, source, strlen(source));
  expect_settings("a run", host);
  write_settings(original);
  check_outcome(where, source, status, text, strlen(text), got);
}

static struct settings callback_settings;

static goccia_status check_settings(goccia_engine engine, void *data, const goccia_value *self,
                                    const goccia_value *arguments, size_t count, goccia_value *result,
                                    goccia_error **error) {
  goccia_status status;
  (void)data;
  expect_settings("calling a host's function", callback_settings);
  if (count == 0) return GOCCIA_OK;
  status = lib.goccia_call(engine, arguments[0], *self, NULL, 0, result, error);
  expect_settings("a call from a host's function", callback_settings);
  return status;
}

static void *arithmetic_on_a_thread(void *unusual) {
  struct settings original = read_settings(), host = unusual ? unusual_settings(original) : original;
  goccia_engine engine;
  write_settings(host);
  engine = create();
  expect_settings("creating an engine", host);
  define(engine, "checkSettings", check_settings, NULL);
  expect_settings("making a function", host);
  write_settings(original);
  run_under(host, original, engine, GOCCIA_OK, ARITHMETIC, ARITHMETIC_RESULT);
  run_under(host, original, engine, GOCCIA_THROWN, "throw new Error(1 / 3)", "Error: 0.3333333333333333");
  run_under(original, original, engine, GOCCIA_OK, ARITHMETIC, ARITHMETIC_RESULT);
  run_under(host, original, engine, GOCCIA_OK, ARITHMETIC, ARITHMETIC_RESULT);
  callback_settings = host;
  run_under(host, original, engine, GOCCIA_OK,
            "const third = () => 1 / Number('3'); [checkSettings(third), checkSettings(), third()].join()",
            "0.3333333333333333,,0.3333333333333333");
  write_settings(host);
  destroy(engine);
  expect_settings("freeing the engine", host);
  write_settings(original);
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

/* what both tiers compile, with a result that S decides: a class with a getter, a generator, a closure called in a hot
   loop and a typed array */
#define HOT_SCRIPT                                                                                        \
  "{ const S = %d; class Point { constructor(x) { this.x = x; } get far() { return this.x + S; } }\n"     \
  "const { count } = { *count(n) { for (let i = 0; i < n; i++) yield i * S; } };\n"                           \
  "const add = (a, b) => a + b; const floats = new Float64Array(32);\n"                                   \
  "const loop = (n) => { let s = 0; for (let i = 0; i < n; i++) s = add(s, i %% 7); return s; };\n"       \
  "let far = 0, steps = 0, sums = 0;\n"                                                                   \
  "for (let i = 0; i < 300; i++) far += new Point(i).far;\n"                                              \
  "for (let k = 0; k < 40; k++) for (const v of count(10)) steps += v;\n"                                 \
  "for (let k = 0; k < %d; k++) sums += loop(700);\n"                                                     \
  "for (let k = 0; k < 40; k++) for (let i = 0; i < 32; i++) floats[i] += i * 0.5 + S;\n"                 \
  "[S, far, steps, sums, floats[31]].join() }"

static void run_hot(goccia_engine engine, int s, int rounds) {
  char source[1024], text[128];
  snprintf(source, sizeof source, HOT_SCRIPT, s, rounds);
  snprintf(text, sizeof text, "%d,%d,%d,%d,%d", s, 300 * 299 / 2 + 300 * s, 45 * 40 * s, rounds * 2100, 620 + 40 * s);
  expect(engine, GOCCIA_OK, source, text);
}

/* engines come and go on every thread while the others run compiled code: none of them takes away another's */
static void *work_compiled(void *number) {
  int i, id = (int)(intptr_t)number + 1;
  for (i = 0; i < 8; i++) {
    goccia_engine engine = create(), second;
    if (i == 0) meet(); /* the first compilations are at the same time */
    run_hot(engine, id * 100 + i, 20 * id);
    second = create();
    run_hot(second, id * 1000 + i, 20);
    destroy(engine);
    run_hot(second, id * 1000 - i, 40);
    destroy(second);
  }
  return NULL;
}

#ifdef HAS_JIT
/* a mapping of compiled code, as /proc/self/maps shows it, or NULL: whatever else is executable belongs to a file */
static const char *compiled_code(void) {
  static __thread char line[512];
  char rights[8], path[256];
  const char *found = NULL;
  FILE *file = fopen("/proc/self/maps", "r");
  if (!file) fail("cannot read /proc/self/maps");
  while (!found && fgets(line, sizeof line, file)) {
    path[0] = 0;
    if (sscanf(line, "%*s %7s %*s %*s %*s %255s", rights, path) >= 1 && rights[2] == 'x' && path[0] == 0) found = line;
  }
  fclose(file);
  return found;
}
#endif

/* once every thread has freed its engines, none of their code is left */
static void no_code_left(const char *after) {
#ifdef HAS_JIT
  const char *left = compiled_code();
  if (left) fail("%s left code: %s", after, left);
#else
  (void)after;
#endif
}

static void compiled_code_on_several_threads(void) {
  run_threads(TOGETHER, work_compiled);
  no_code_left("engines on several threads");
}

#ifdef HAS_JIT
static int jit_wanted(void) {
  const char *off = getenv("GOCCIA_JIT");
  return !off || strcmp(off, "0") != 0;
}

static int uses_jit(goccia_engine engine) {
  int32_t on;
  WORKS(goccia_uses_jit, engine, &on);
  return on;
}

static void *jit_on_a_thread(void *unused) {
  goccia_engine engine = create();
  int on = uses_jit(engine);
  (void)unused;
  if (on != jit_wanted()) fail("goccia_uses_jit gave %d, not %d", on, jit_wanted());
  destroy(engine);
  return NULL;
}

static void jit_is_on(void) {
  jit_on_a_thread(NULL);
  run_threads(TOGETHER, jit_on_a_thread);
}

/* reserves the free address space within 4 GB of everything the process has mapped, or gives it back. Compiled code
   has to lie within 2 GB of the thread's variables, wherever those are */
enum { MOST_BLOCKS = 4096 };
static struct { void *start; size_t size; } blocks[MOST_BLOCKS];
static int block_count;

static void block(uintptr_t start, uintptr_t end) {
  void *place;
  if (start >= end) return;
  if (block_count == MOST_BLOCKS) fail("more than %d gaps", MOST_BLOCKS);
  place = mmap((void *)start, end - start, PROT_NONE,
               MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE | MAP_FIXED_NOREPLACE, -1, 0);
  if (place != (void *)start) fail("cannot reserve %#lx to %#lx", (unsigned long)start, (unsigned long)end);
  blocks[block_count].start = place;
  blocks[block_count++].size = end - start;
}

static void block_places(void) {
  static uintptr_t used[2 * MOST_BLOCKS + 2];
  const uintptr_t REACH = (uintptr_t)4 << 30, LOWEST = 1 << 16, HIGHEST = ((uintptr_t)1 << 47) - 4096;
  char line[512];
  int count = 0, i;
  FILE *file = fopen("/proc/self/maps", "r");
  if (!file) fail("cannot read /proc/self/maps");
  used[count++] = LOWEST;
  while (fgets(line, sizeof line, file)) {
    unsigned long start, end;
    if (sscanf(line, "%lx-%lx", &start, &end) != 2 || start >= HIGHEST) continue;
    if (count + 3 > 2 * MOST_BLOCKS) fail("too many mappings");
    used[count++] = start;
    used[count++] = end;
  }
  fclose(file);
  used[count++] = HIGHEST;
  for (i = 0; i < count; i += 2) {
    uintptr_t start = used[i], end = used[i + 1];
    if (end <= start) continue;
    if (end - start > 2 * REACH) {
      block(start, start + REACH);
      start = end - REACH;
    }
    block(start, end);
  }
}

static void unblock_places(void) {
  while (block_count > 0) {
    block_count--;
    if (munmap(blocks[block_count].start, blocks[block_count].size) != 0) fail("munmap");
  }
}

static void expect_jit(goccia_engine engine, int wanted, const char *when) {
  int on = uses_jit(engine);
  if (on != wanted) fail("%s, goccia_uses_jit gave %d, not %d", when, on, wanted);
}

/* without a place for compiled code, the engine interprets and says so; the thread's next engine finds one again */
static void *run_without_a_place(void *unused) {
  struct rlimit old, none;
  goccia_engine asked = create(), silent = create(), limited = create(), next;
  (void)unused;
  block_places();
  expect_jit(asked, 0, "with no free place in reach");
  run_hot(asked, 3, 40);
  expect_jit(asked, 0, "after a run with no free place in reach");
  run_hot(silent, 4, 40);
  unblock_places();
  if (getrlimit(RLIMIT_AS, &old) != 0) fail("getrlimit");
  none = old;
  none.rlim_cur = 4096;
  if (setrlimit(RLIMIT_AS, &none) != 0) fail("setrlimit");
  expect_jit(limited, 0, "at the limit of the address space");
  if (setrlimit(RLIMIT_AS, &old) != 0) fail("setrlimit");
  run_hot(limited, 5, 40);
  expect_jit(limited, 0, "after a run that began at the limit of the address space");
  run_hot(asked, 6, 40);
  next = create();
  expect_jit(next, jit_wanted(), "with places in reach again");
  run_hot(next, 7, 40);
  destroy(asked);
  destroy(silent);
  destroy(limited);
  destroy(next);
  return NULL;
}

/* a thread that has one engine at a time, as a pool's do: what one engine missed, the next one has */
static void *run_one_after_another(void *unused) {
  int round;
  (void)unused;
  for (round = 0; round < 6; round++) {
    int wanted = round % 2 == 0 && jit_wanted();
    goccia_engine engine = create();
    if (round % 2) block_places();
    if (round < 4) expect_jit(engine, wanted, "in an engine that has the thread to itself");
    run_hot(engine, 8 + round, 40);
    if ((compiled_code() != NULL) != wanted) fail("round %d: compiled code where %d was expected", round, wanted);
    destroy(engine);
    if (round % 2) unblock_places();
  }
  return NULL;
}

/* a system that lets no page become executable after it was written: a process of its own, since that is for good */
static void no_right_to_execute(void) {
  int status;
  pid_t child = fork();
  if (child < 0) fail("fork");
  if (child == 0) {
    goccia_engine engine;
    if (prctl(65 /* PR_SET_MDWE */, 1 /* PR_MDWE_REFUSE_EXEC_GAIN */, 0, 0, 0) != 0) {
      printf("  this kernel cannot refuse executable pages: not tested\n");
      _exit(0);
    }
    engine = create();
    expect_jit(engine, 0, "where no page may become executable");
    run_hot(engine, 9, 40);
    expect_jit(engine, 0, "after a run where no page may become executable");
    destroy(engine);
    engine = create();
    run_hot(engine, 10, 40); /* nobody asked before this run */
    expect_jit(engine, 0, "after the first run where no page may become executable");
    destroy(engine);
    _exit(0);
  }
  if (waitpid(child, &status, 0) != child || !WIFEXITED(status) || WEXITSTATUS(status) != 0)
    fail("the process without executable pages ended with status %#x", status);
}

static void no_place_for_compiled_code(void) {
  run_threads(1, run_without_a_place);
  run_threads(1, run_one_after_another);
  no_code_left("engines without a place for some of their code");
  no_right_to_execute();
}

/* calls a function of the library that has eight arguments with the registers that it has to give back full of known
   values, and writes what they hold afterwards to `after` */
int call_with_registers(void *function, const uint64_t arguments[8], uint64_t after[6]);
__asm__(
    ".text\n.globl call_with_registers\n.type call_with_registers, @function\ncall_with_registers:\n"
    "pushq %rbx\npushq %rbp\npushq %r12\npushq %r13\npushq %r14\npushq %r15\npushq %rdx\n"
    "movq %rdi, %rax\nmovq %rsi, %r10\npushq 56(%r10)\npushq 48(%r10)\n"
    "movq (%r10), %rdi\nmovq 8(%r10), %rsi\nmovq 16(%r10), %rdx\nmovq 24(%r10), %rcx\n"
    "movq 32(%r10), %r8\nmovq 40(%r10), %r9\n"
    "movabsq $0x1111111111111111, %rbx\nmovabsq $0x2222222222222222, %rbp\nmovabsq $0x3333333333333333, %r12\n"
    "movabsq $0x4444444444444444, %r13\nmovabsq $0x5555555555555555, %r14\nmovabsq $0x6666666666666666, %r15\n"
    "call *%rax\n"
    "addq $16, %rsp\npopq %r8\n"
    "movq %rbx, (%r8)\nmovq %rbp, 8(%r8)\nmovq %r12, 16(%r8)\nmovq %r13, 24(%r8)\nmovq %r14, 32(%r8)\n"
    "movq %r15, 40(%r8)\n"
    "popq %r15\npopq %r14\npopq %r13\npopq %r12\npopq %rbp\npopq %rbx\nret\n"
    ".size call_with_registers, .-call_with_registers\n");

static uint64_t gs(void) {
  uint64_t base = 0;
  if (syscall(SYS_arch_prctl, ARCH_GET_GS, &base) != 0) fail("arch_prctl(ARCH_GET_GS)");
  return base;
}

/* what the thread's own gs holds, which its signal handler checks */
static __thread uint64_t host_gs;
static __thread volatile sig_atomic_t signals, wrong_signals;

static void on_signal(int number) {
  (void)number;
  signals++;
  if (gs() != host_gs) wrong_signals++;
}

/* a host that uses gs itself, on a thread that a timer interrupts again and again while compiled code runs */
static void *use_registers(void *number) {
  static const uint64_t HELD[6] = {0x1111111111111111u, 0x2222222222222222u, 0x3333333333333333u,
                                   0x4444444444444444u, 0x5555555555555555u, 0x6666666666666666u};
  uint64_t own[4], before = gs(), after[6];
  struct sigevent event;
  struct itimerspec times = {{0, 200000}, {0, 200000}}, never = {{0, 0}, {0, 0}};
  timer_t timer;
  char source[1024], text[128];
  int i, k, s = 7 + (int)(intptr_t)number;
  goccia_engine engine;
  if (syscall(SYS_arch_prctl, ARCH_SET_GS, own) != 0) fail("arch_prctl(ARCH_SET_GS)");
  host_gs = (uint64_t)own;
  signals = wrong_signals = 0;
  memset(&event, 0, sizeof event);
  event.sigev_notify = SIGEV_THREAD_ID;
  event.sigev_signo = SIGUSR1;
#ifndef sigev_notify_thread_id
#define sigev_notify_thread_id _sigev_un._tid
#endif
  event.sigev_notify_thread_id = (pid_t)syscall(SYS_gettid);
  if (timer_create(CLOCK_MONOTONIC, &event, &timer) != 0 || timer_settime(timer, 0, &times, NULL) != 0)
    fail("no timer");
  engine = create();
  if (gs() != host_gs) fail("creating an engine changed the host's gs");
  snprintf(source, sizeof source, HOT_SCRIPT, s, 600);
  snprintf(text, sizeof text, "%d,%d,%d,%d,%d", s, 300 * 299 / 2 + 300 * s, 45 * 40 * s, 600 * 2100, 620 + 40 * s);
  signals = 0; /* those that came while the engine was made; what they saw still counts */
  for (i = 0; i <= 20; i++) {
    /* the last run ends with an error */
    const char *script = i < 20 ? source : "null.missing";
    const char *wanted = i < 20 ? text : "TypeError: Cannot read properties of null (reading 'missing')";
    goccia_error *error = NULL;
    goccia_value value;
    const uint64_t arguments[8] = {engine, (uint64_t)"library-test.js", 15, (uint64_t)script, strlen(script),
                                   GOCCIA_SOURCE_AUTOMATIC, (uint64_t)&value, (uint64_t)&error};
    goccia_status status = call_with_registers((void *)lib.goccia_run, arguments, after);
    for (k = 0; k < 6; k++)
      if (after[k] != HELD[k]) fail("a run gave register %d back as %llx", k, (unsigned long long)after[k]);
    if (gs() != host_gs) fail("a run changed the host's gs");
    check_outcome("", script, i < 20 ? GOCCIA_OK : GOCCIA_THROWN, wanted, strlen(wanted),
                  finish(engine, status, value, error));
  }
  if ((compiled_code() != NULL) != jit_wanted()) fail("the runs %s", jit_wanted() ? "compiled nothing" : "compiled");
  destroy(engine);
  if (gs() != host_gs) fail("freeing the engine changed the host's gs");
  timer_settime(timer, 0, &never, NULL);
  timer_delete(timer);
  if (signals < 20) fail("only %d signals came while scripts ran", (int)signals);
  if (wrong_signals) fail("%d of %d signal handlers saw another gs than the host's", (int)wrong_signals, (int)signals);
  if (number == NULL) printf("  %d signals while the scripts ran\n", (int)signals);
  if (syscall(SYS_arch_prctl, ARCH_SET_GS, before) != 0) fail("arch_prctl(ARCH_SET_GS)");
  return NULL;
}

static void registers_and_signals(void) {
  struct sigaction action, old;
  memset(&action, 0, sizeof action);
  action.sa_handler = on_signal;
  action.sa_flags = SA_RESTART;
  if (sigaction(SIGUSR1, &action, &old) != 0) fail("sigaction");
  use_registers(NULL);
  run_threads(TOGETHER, use_registers);
  if (sigaction(SIGUSR1, &old, NULL) != 0) fail("sigaction");
}
#endif

/* ---- the registers a call has to keep on 64-bit Windows ---- */

#if defined(_WIN32) && defined(__x86_64__)
/* the two halves of xmm6 to xmm15, as call_with_vectors sets them before the call and finds them after it */
uint64_t vectors_before[20], vectors_after[20];

/* step(data), from a caller that keeps values in all of xmm6 to xmm15 */
void call_with_vectors(void (*step)(void *), void *data);

#define EACH_VECTOR(X) X(6) X(7) X(8) X(9) X(10) X(11) X(12) X(13) X(14) X(15)
#define KEEP(n) "movups %xmm" #n ", 32+16*(" #n "-6)(%rsp)\n"
#define SET(n) "movups 16*(" #n "-6)(%rax), %xmm" #n "\n"
#define GET(n) "movups %xmm" #n ", 16*(" #n "-6)(%r11)\n"
#define GIVE_BACK(n) "movups 32+16*(" #n "-6)(%rsp), %xmm" #n "\n"
__asm__(".text\n.globl call_with_vectors\n.seh_proc call_with_vectors\ncall_with_vectors:\n"
        "subq $200, %rsp\n.seh_stackalloc 200\n.seh_endprologue\n" EACH_VECTOR(KEEP)
        "leaq vectors_before(%rip), %rax\n" EACH_VECTOR(SET)
        "movq %rcx, %rax\nmovq %rdx, %rcx\ncall *%rax\n"
        "leaq vectors_after(%rip), %r11\n" EACH_VECTOR(GET) EACH_VECTOR(GIVE_BACK)
        "addq $200, %rsp\nret\n.seh_endproc\n");

static void keeping(const char *what, void (*step)(void *), void *data) {
  int i;
  for (i = 0; i < 20; i++) vectors_before[i] = 0x1111111111111111u * (uint64_t)(i % 15 + 1);
  call_with_vectors(step, data);
  for (i = 0; i < 20; i++)
    if (vectors_after[i] != vectors_before[i])
      fail("%s changed the %s half of xmm%d to %016llx", what, i % 2 ? "upper" : "lower", 6 + i / 2,
           (unsigned long long)vectors_after[i]);
}

struct script {
  goccia_engine engine;
  goccia_status status;
  const char *source, *text;
};

static void create_step(void *engine) { *(goccia_engine *)engine = create(); }

static void run_step(void *data) {
  struct script *script = data;
  expect(script->engine, script->status, script->source, script->text);
}

static void destroy_step(void *engine) { destroy(*(goccia_engine *)engine); }

static void callbacks_step(void *unused) {
  (void)unused;
  callbacks();
}

static void vector_registers(void) {
  struct script scripts[] = {
      {0, GOCCIA_OK, "1 + 1", "2"},
      {0, GOCCIA_OK, ARITHMETIC, ARITHMETIC_RESULT},
      {0, GOCCIA_OK, "let sum = 0.5; for (let i = 0; i < 20000; i++) sum += Math.sqrt(i) / 3; Math.floor(sum)", "628516"},
      {0, GOCCIA_OK, "[Math.sin(1e22), Math.cos(1e22)].map((n) => n.toFixed(4)).join()", "-0.8522,0.5232"},
      {0, GOCCIA_OK, "'a-b-c'.replace(/-(.)/g, (m, c) => c.toUpperCase()) + parseFloat('1e-7')", "aBC1e-7"},
      {0, GOCCIA_OK, "new Date(86400000).toISOString()", "1970-01-02T00:00:00.000Z"},
      {0, GOCCIA_THROWN, "throw new TypeError('no')", "TypeError: no"},
  };
  goccia_engine engine = 0;
  size_t i;
  keeping("creating an engine", create_step, &engine);
  for (i = 0; i < sizeof scripts / sizeof scripts[0]; i++) {
    scripts[i].engine = engine;
    keeping(scripts[i].source, run_step, &scripts[i]);
  }
  keeping("callbacks", callbacks_step, NULL);
  keeping("freeing the engine", destroy_step, &engine);
}
#endif

static void *use_engine_once(void *unused) {
  goccia_engine engine = create();
  (void)unused;
  expect(engine, GOCCIA_OK, "[1, 2, 3].map((n) => n * 2).join()", "2,4,6");
  destroy(engine);
  return NULL;
}

static void use_time_limit(void) {
  goccia_config *config;
  goccia_engine engine;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_time_limit, config, 60000);
  engine = create_with(config);
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  if (lib.goccia_shutdown() != GOCCIA_REFUSED) fail("goccia_shutdown took an engine away");
  expect(engine, GOCCIA_OK, "2 + 2", "4");
  destroy(engine);
}

static void shut_down_and_use_again(void) {
  int i;
  for (i = 0; i < 3; i++) {
    use_time_limit();
    if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  }
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("a second goccia_shutdown failed");
}

static void engine_on_this_thread(void) { use_engine_once(NULL); }

static void engines_on_new_threads(void) { run_threads(TOGETHER, use_engine_once); }

/* threads that are done with the library and live on, as a pool's do */
static struct {
  pthread_mutex_t lock;
  pthread_cond_t changed;
  int idle, over;
} pool = {PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, 0};

static void *use_and_stay(void *unused) {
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
  start(&pool_threads[pool_size++], use_and_stay, NULL);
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
  expect_steady("engines one after another on a thread", engine_on_this_thread, NULL, 4, 16, 4096);
  expect_steady("engines on threads that end, 4 at a time", engines_on_new_threads, NULL, 2, 6, 8192);
  /* such a thread keeps the part of its stack that it used and the place of the library's thread variables, 56 and
     84 KiB on Linux x64, which the limit allows for */
  expect_steady("engines on threads that live on", engine_on_a_pool_thread, end_pool, 4, POOL - 4, 8192);
  engine_on_a_pool_thread();
  no_code_left("freeing every engine, with a thread that lives on,");
  end_pool();
}

#ifndef LINKED
static void load_and_use(void) {
  load(library_path);
  use_engine_once(NULL);
  /* a time limit leaves a thread to the next engine */
  use_time_limit();
  unload();
}

static void unload_and_load_again(void) {
  struct settings host = read_settings();
  unload();
  expect_settings("unloading the library", host);
  expect_steady("loading, using and unloading the library", load_and_use, NULL, 2, 8, 8192);
  /* a thread that used the library and freed its engine may live on when the library goes */
  load(library_path);
  expect_settings("loading the library", host);
  engine_on_a_pool_thread();
  unload();
  no_code_left("unloading the library");
  load(library_path);
  engines_on_new_threads();
  use_engine_once(NULL);
  end_pool();
}

#ifdef __linux__
static void *load_and_compute(void *unused) {
  goccia_engine engine;
  if (!handle) load(library_path);
  engine = create();
  expect(engine, GOCCIA_OK,
         "const point = { x: 1 }; const step = (p, i) => (p.x = (p.x * 31 + i) % 65521); let sum = 0; "
         "for (let i = 0; i < 100000; i++) sum += step(point, i); sum",
         "3252988475");
  destroy(engine);
  return unused;
}

/* a thread often gets the id of one that ended, but not the place of its variables */
static void loaded_by_a_thread_that_ended(void) {
  int round, taken;
  unload();
  for (round = 0; round < 6; round++) {
    run_threads(1, load_and_compute);
    for (taken = 0; taken < 4; taken++)
      if (mmap(NULL, (size_t)(16 + round + 4 * taken) << 12, PROT_READ, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0) == MAP_FAILED)
        fail("mmap");
  }
}
#endif
#endif

/* ---- the program ---- */

static const struct {
  const char *name;
  void (*run)(void);
} CASES[] = {
    {"results and errors", results_and_errors},
    {"language features and embedded data", language_and_data},
    {"language switches", language_switches},
    {"deep recursion", deep_recursion},
    {"version and statuses", version_and_statuses},
    {"text in and out", text_in_and_out},
    {"values and scopes", values_and_scopes},
    {"mistakes in the use of the library", mistakes},
    {"errors in detail", errors_in_detail},
    {"callbacks", callbacks},
    {"pending work", pending_work},
    {"waking and stopping", wake_and_stop},
    {"several engines on a thread", several_engines_on_a_thread},
    {"an engine used in another one's callback", engine_in_a_callback},
    {"a stop and a time limit end their own engine's call", limits_of_two_engines},
    {"an engine stays on its thread", engine_stays_on_its_thread},
    {"values let go of on other threads", release_from_other_threads},
    {"several threads at the same time", threads_at_the_same_time},
    {"floating-point results and settings", floating_point_settings},
#if defined(_WIN32) && defined(__x86_64__)
    {"the registers a call has to keep", vector_registers},
#endif
    {"shutting down", shut_down_and_use_again},
    {"compiled code on several threads", compiled_code_on_several_threads},
#ifdef HAS_JIT
    {"the JIT is on", jit_is_on},
    {"no place for compiled code", no_place_for_compiled_code},
    {"the host's registers and signals", registers_and_signals},
#endif
    {"nothing stays behind", nothing_stays_behind},
#ifndef LINKED
#ifdef __linux__
    {"loaded by a thread that ended", loaded_by_a_thread_that_ended},
#endif
    {"unload and load again", unload_and_load_again},
#endif
};

static void *watch(void *seconds) {
  sleep((unsigned)(intptr_t)seconds);
  fail("still running after %d seconds", (int)(intptr_t)seconds);
}

static void *let_go_for_ever(void *unused) {
  for (;;) {
    lib.goccia_unref(shared.value);
    lib.goccia_wake(shared.engine);
    lib.goccia_stop(shared.engine, 1);
  }
  return unused;
}

static void report_jit(void) {
  goccia_engine engine = create();
  int32_t jit;
  WORKS(goccia_uses_jit, engine, &jit);
  printf("GocciaScript %s; JIT: %s\n", lib.goccia_version(), jit ? "on" : "off");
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
  /* a finalizer's thread goes on while the program ends, and the library's own end with it */
  shared.engine = create();
  shared.value = evaluate(shared.engine, "'late'");
  destroy(shared.engine);
  start(&watcher, let_go_for_ever, NULL);
  nap(20);
  return 0;
}
