/* Uses GocciaScript's shared library from C, as a program that embeds it does (docs/build-system.md, Shared Library), through goccia.h.

   One source, built twice by library-test.sh: with LINKED the system loads the library as the program starts, without
   it the program loads it with dlopen or LoadLibrary, and then unloads it too. Each case in CASES runs in both
   builds, except those under `#ifndef LINKED`, which load or unload the library themselves. A failed check ends the
   program at once with status 1 and a message that names the case and says what was expected and what came instead.

   To add a case: write a `static void name(void)` that uses `lib` and the helpers below, and put it in CASES. `library-test-loaded
   <library> --case <n>` runs the one at place n of it, from 0 on, and ends with status 2 when there is none. */

#define _GNU_SOURCE
#ifdef __APPLE__
#define _XOPEN_SOURCE 600 /* ucontext.h asks for it, */
#define _DARWIN_C_SOURCE  /* and without this it hides the rest */
#endif
#define _WIN32_WINNT 0x0A00 /* a MinGW for an older Windows hides HeapOptimizeResources */
#include <errno.h>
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
#include <winsock2.h>
#include <windows.h>
#include <psapi.h>
#else
#include <arpa/inet.h>
#include <dlfcn.h>
#include <signal.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <ucontext.h>
#endif
#if defined(__APPLE__)
#include <mach/mach.h>
#include <malloc/malloc.h>
#elif defined(__linux__)
#include <fcntl.h>
#include <linux/filter.h>
#include <linux/seccomp.h>
#include <malloc.h>
#include <netdb.h>
#include <sys/prctl.h>
#include <sys/syscall.h>
#include <sys/utsname.h>
#endif
#if defined(__linux__) && defined(__x86_64__)
#define HAS_JIT 1 /* where the engine compiles (docs/build-system.md, Shared Library) */
#include <asm/prctl.h>
#include <signal.h>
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

static void drop_library(void) {
#ifdef _WIN32
  if (!FreeLibrary((HMODULE)handle)) fail("FreeLibrary: error %lu", GetLastError());
#else
  if (dlclose(handle) != 0) fail("dlclose: %s", dlerror());
#endif
  handle = NULL;
  memset(&lib, 0, sizeof lib);
}

static void unload(void) {
  goccia_status status = lib.goccia_shutdown();
  if (status != GOCCIA_OK) fail("goccia_shutdown returned %d", status);
  drop_library();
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
        !*lib.goccia_error_message(error_, NULL) || *lib.goccia_error_feature(error_, NULL)) \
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

/* A name of its own for each source, because a name stands for one module. From any thread. */
struct source_name {
  char text[32];
};
static struct source_name new_name(void) {
  static unsigned names;
  struct source_name name;
  sprintf(name.text, "library-test-%u.js", __sync_add_and_fetch(&names, 1));
  return name;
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
  struct source_name name = new_name();
  goccia_status status = lib.goccia_run(engine, name.text, GOCCIA_NUL_TERMINATED, source, length,
                                        GOCCIA_SOURCE_AUTOMATIC, &value, &error);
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

/* what the case shares with a thread of its own */
static struct {
  goccia_engine engine;
  goccia_value value;
  uint64_t ticket;
} shared;

static void nap(unsigned milliseconds) { usleep(milliseconds * 1000); }

static void *stop_soon(void *unused) {
  (void)unused;
  nap(50);
  if (lib.goccia_stop(shared.engine, shared.ticket) != GOCCIA_OK) fail("goccia_stop failed");
  return NULL;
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

/* ---- stacks of the program's own ---- */

enum { KIB = 1024, SMALLEST_STACK = 128 * KIB };

/* where a coroutine's stack lies from the thread's, and what is directly below it. Windows places a fiber's stack itself,
   and guards it */
enum place { BELOW_THE_THREAD, ABOVE_THE_THREAD };
enum guard { GUARD_PAGE, NO_GUARD, LIKE_MALLOC, ANOTHER_STACK };

struct coroutine {
  void (*body)(void *);
  void *data;
  int ended;
#ifdef _WIN32
  void *fiber, *resumed_by;
#else
  ucontext_t itself, resumed_by;
  char *memory, *low;
  size_t mapped, size;
#endif
};

#ifdef _WIN32
static void CALLBACK coroutine_start(void *argument) {
  struct coroutine *c = argument;
  c->body(c->data);
  c->ended = 1;
  SwitchToFiber(c->resumed_by);
}

static struct coroutine *coroutine_with(size_t size, enum place place, enum guard guard, void (*body)(void *), void *data) {
  struct coroutine *c = calloc(1, sizeof *c);
  (void)place;
  if (guard != GUARD_PAGE) fail("Windows has only fibers");
  if (!c) fail("no memory");
  c->body = body;
  c->data = data;
  c->fiber = CreateFiberEx(0, size, FIBER_FLAG_FLOAT_SWITCH, coroutine_start, c);
  if (!c->fiber) fail("CreateFiberEx: error %lu", GetLastError());
  return c;
}

/* runs c until it ends or is suspended */
static void resume(struct coroutine *c) {
  void *here = IsThreadAFiber() ? GetCurrentFiber() : ConvertThreadToFiberEx(NULL, FIBER_FLAG_FLOAT_SWITCH);
  if (!here) fail("ConvertThreadToFiberEx: error %lu", GetLastError());
  c->resumed_by = here;
  SwitchToFiber(c->fiber);
}

static void suspend(struct coroutine *c) { SwitchToFiber(c->resumed_by); }

static void end_coroutine(struct coroutine *c) {
  if (!c->ended) fail("a coroutine was not over");
  DeleteFiber(c->fiber);
  free(c);
}
#else
#ifdef __APPLE__
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
/* makecontext passes ints only */
static __thread struct coroutine *starting;

static void coroutine_start(void) {
  struct coroutine *c = starting;
  c->body(c->data);
  c->ended = 1;
  swapcontext(&c->itself, &c->resumed_by);
}

/* maps `size` bytes that nobody may access at `hint`, or anywhere */
static char *reserve(size_t size, char *hint) {
  char *memory = mmap(hint, size, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
  if (memory == MAP_FAILED) fail("mmap: %s", strerror(errno));
  return memory;
}

/* above the frame of the caller, or below it */
static char *reserve_at(size_t size, enum place place) {
  char here;
  int shift;
  /* what the system has free differs. The nearest first, so that there is room beyond it for the next: macOS has only a
     few GiB below a thread's stack */
  for (shift = 25; shift <= 36; shift++) {
    uintptr_t from = (uintptr_t)&here, distance = (uintptr_t)1 << shift;
    char *hint, *memory;
    if (place == BELOW_THE_THREAD && distance >= from) break;
    hint = (char *)((place == ABOVE_THE_THREAD ? from + distance : from - distance) & ~(uintptr_t)0xffff);
    memory = reserve(size, hint);
    if ((memory > &here) == (place == ABOVE_THE_THREAD)) return memory;
    munmap(memory, size);
  }
  /* Linux puts the main thread's stack at random up to 16 GiB below the end of the memory, now and then with little room
     above it. The cases also run on a thread that has room */
  if (place == BELOW_THE_THREAD) fail("no memory below the thread's stack");
  printf("  no %lu KiB above the thread's stack: below it instead\n", (unsigned long)(size / KIB));
  return reserve_at(size, BELOW_THE_THREAD);
}

static struct coroutine *coroutine_with(size_t size, enum place place, enum guard guard, void (*body)(void *), void *data) {
  const size_t GUARD = 64 * KIB, HEAP = 64 * 1024 * KIB;
  struct coroutine *c = calloc(1, sizeof *c);
  if (!c) fail("no memory");
  c->size = size;
  c->body = body;
  c->data = data;
  if (guard == LIKE_MALLOC) {
    /* two heaps of glibc's malloc: each begins at a multiple of 64 MiB, and nobody may access the rest of the lower one */
    c->mapped = 3 * HEAP;
    c->memory = reserve(c->mapped, NULL);
    c->low = (char *)(((uintptr_t)c->memory + 2 * HEAP - 1) & ~(uintptr_t)(HEAP - 1));
    if (mprotect(c->low - HEAP, GUARD, PROT_READ | PROT_WRITE)) fail("mprotect: %s", strerror(errno));
  } else if (guard == ANOTHER_STACK) {
    /* a thread's stack directly below, mapped as the system does it, and its guard. A Linux before 6.7 makes one mapping
       of both */
#ifdef __APPLE__
    const int MAP = MAP_PRIVATE | MAP_ANON | MAP_FIXED, TAG = VM_MAKE_TAG(VM_MEMORY_STACK);
#else
    const int MAP = MAP_PRIVATE | MAP_ANON | MAP_FIXED | MAP_STACK, TAG = -1;
#endif
    c->mapped = GUARD + GUARD + size;
    c->memory = reserve_at(c->mapped, place);
    c->low = c->memory + GUARD + GUARD;
    if (mmap(c->memory + GUARD, GUARD, PROT_READ | PROT_WRITE, MAP, TAG, 0) == MAP_FAILED) fail("mmap: %s", strerror(errno));
  } else {
    /* another stack's memory can directly follow it */
    c->mapped = GUARD + size + GUARD;
    c->memory = reserve_at(c->mapped, place);
    c->low = c->memory + GUARD;
    if (mprotect(c->low + size, GUARD, PROT_READ | PROT_WRITE)) fail("mprotect: %s", strerror(errno));
    if (guard == NO_GUARD && mprotect(c->memory, GUARD, PROT_READ | PROT_WRITE)) fail("mprotect: %s", strerror(errno));
  }
  if (mprotect(c->low, size, PROT_READ | PROT_WRITE)) fail("mprotect: %s", strerror(errno));
  if (getcontext(&c->itself)) fail("getcontext: %s", strerror(errno));
  c->itself.uc_stack.ss_sp = c->low;
  c->itself.uc_stack.ss_size = size;
  c->itself.uc_link = NULL;
  makecontext(&c->itself, coroutine_start, 0);
  return c;
}

/* runs c until it ends or is suspended */
static void resume(struct coroutine *c) {
  starting = c;
  if (swapcontext(&c->resumed_by, &c->itself)) fail("swapcontext: %s", strerror(errno));
}

static void suspend(struct coroutine *c) {
  if (swapcontext(&c->itself, &c->resumed_by)) fail("swapcontext: %s", strerror(errno));
}

static void end_coroutine(struct coroutine *c) {
  if (!c->ended) fail("a coroutine was not over");
  munmap(c->memory, c->mapped);
  free(c);
}
#ifdef __APPLE__
#pragma clang diagnostic pop
#endif
#endif

/* runs body on a stack of its own, from beginning to end */
static void run_on(size_t size, enum place place, void (*body)(void *), void *data) {
  struct coroutine *c = coroutine_with(size, place, GUARD_PAGE, body, data);
  resume(c);
  end_coroutine(c);
}

/* the memory the process holds, in KiB: what grows when a thread or a load leaves something behind */
static long memory(void) {
#if defined(_WIN32)
  HEAP_OPTIMIZE_RESOURCES_INFORMATION heaps = {HEAP_OPTIMIZE_RESOURCES_CURRENT_VERSION, 0};
  PROCESS_MEMORY_COUNTERS counters;
  /* the system's heaps keep freed memory for later, tens of MB after some hundred engines, and return what they can of it
     when asked */
  if (!HeapSetInformation(NULL, HeapOptimizeResources, &heaps, sizeof heaps))
    fail("HeapSetInformation: error %lu", GetLastError());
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
   after the first rounds, which fill what is made once. `end`, unless NULL, ends what the rounds started */
static void expect_steady(const char *what, void (*round)(void), void (*end)(void), int first, int rounds,
                          long allowed) {
  long before, after;
  int i;
  for (i = 0; i < first; i++) round();
  before = memory();
  if (before <= 0) fail("%s: the system gave %ld KiB as the process's memory", what, before);
  for (i = 0; i < rounds; i++) round();
  after = memory();
  if (end) end();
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

/* What the program does with each signal, as it was when `now_known` was last set. Pascal's own start sets handlers while
   the library is loaded, and has to put back the program's. On Windows, where a fault is no signal, library-test.sh
   --faults shows that the program's own handlers get it. Once a defect of the engine's ends the process, the library
   has the two signals that could keep it from ending */
static int ending;

static void expect_signals(const char *after, int now_known) {
#ifndef _WIN32
  static struct sigaction host[32];
  int i, k;
  for (i = 1; i < 32; i++) {
    struct sigaction now;
    if (i == SIGKILL || i == SIGSTOP) continue; /* nothing can change them, and macOS does not tell */
    if (ending && (i == SIGPIPE || i == SIGALRM)) continue;
    if (sigaction(i, NULL, &now)) fail("sigaction of signal %d", i);
#ifdef __linux__
    now.sa_flags &= ~0x04000000; /* SA_RESTORER, which says nothing of a signal that has no handler */
#endif
    if (now_known) {
      host[i] = now;
      continue;
    }
    for (k = 1; k < 32; k++)
      if (sigismember(&now.sa_mask, k) != sigismember(&host[i].sa_mask, k)) break;
    if (now.sa_handler != host[i].sa_handler || now.sa_flags != host[i].sa_flags || k < 32)
      fail("%s changed what the program does with signal %d", after, i);
  }
#else
  (void)after, (void)now_known;
#endif
}

static void expect_settings(const char *after, struct settings wanted) {
  struct settings got = read_settings();
  expect_signals(after, 0);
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

/* the depth is more than one step of the engine's stacks */
static const char TO_THE_DEEPEST_CALL[] =
    "globalThis.deep = 0; function down() { deep++; return down() + 1; }"
    "try { down(); } catch (error) { error.name + (deep > 150000 ? ' far down' : ' at ' + deep) }";

static void deep_recursion(void) {
  goccia_engine engine = create();
  expect(engine, GOCCIA_OK, TO_THE_DEEPEST_CALL, "RangeError far down");
  destroy(engine);
}

/* an engine reserves the addresses of stacks for the deepest script, and takes memory for the part that is used: an
   engine that did little holds no more than this, on Windows too, where memory counts once it is committed */
static void memory_of_live_engines(void) {
  enum { ENGINES = 8, MOST = 24 << 10 }; /* KiB */
  goccia_engine engines[ENGINES];
  long before, each;
  int i;
  destroy(create());
  before = memory();
  for (i = 0; i < ENGINES; i++) {
    engines[i] = create();
    expect(engines[i], GOCCIA_OK, "[1, 2, 3].map((n) => n * 2).join()", "2,4,6");
  }
  each = (memory() - before) / ENGINES;
  printf("  %ld KiB for each engine that lives\n", each);
  if (each > MOST) fail("%ld KiB for each engine that lives, more than %d", each, MOST);
  for (i = 0; i < ENGINES; i++) destroy(engines[i]);
}

#ifdef _WIN32
/* lets the process commit `more` bytes and no others, or with 0 what the system has. It stays in the job it was put in */
static void allow_more_memory(size_t more) {
  static HANDLE job;
  JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits;
  PROCESS_MEMORY_COUNTERS counters;
  if (!job && (!(job = CreateJobObjectA(NULL, NULL)) || !AssignProcessToJobObject(job, GetCurrentProcess())))
    fail("a job for the process: error %lu", GetLastError());
  if (!GetProcessMemoryInfo(GetCurrentProcess(), &counters, sizeof counters))
    fail("GetProcessMemoryInfo: error %lu", GetLastError());
  memset(&limits, 0, sizeof limits);
  if (more) {
    limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_PROCESS_MEMORY;
    limits.ProcessMemoryLimit = counters.PagefileUsage + more;
  }
  if (!SetInformationJobObject(job, JobObjectExtendedLimitInformation, &limits, sizeof limits))
    fail("SetInformationJobObject: error %lu", GetLastError());
}

#endif

/* ---- cases: the interface ---- */

#define SIZED(literal) literal, sizeof literal - 1

static goccia_value evaluate(goccia_engine engine, const char *source) {
  goccia_value value;
  struct source_name name = new_name();
  WORKS(goccia_run, engine, name.text, GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED,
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
  uint16_t *units;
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
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_to_utf16, engine, old, &units, NULL);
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
  if (*lib.goccia_error_feature(error, NULL)) fail("the error names %s", lib.goccia_error_feature(error, NULL));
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

/* an error for a feature that is off names its switch: each source runs once the switches named one after the other
   are on, and an error that no switch settles names none */
static void switches_named_by_errors(void) {
  static const struct {
    const char *source;
    goccia_source kind;
    const char *named, *result;
  } CASES[] = {
      {"let a = 1\nlet b = 2\na + b;", GOCCIA_SOURCE_SCRIPT, "compat-asi ", "3"},
      {"var v = 1; v;", GOCCIA_SOURCE_SCRIPT, "compat-var ", "1"},
      {"function f() { return 1; } f();", GOCCIA_SOURCE_SCRIPT, "compat-function ", "1"},
      {"let n = 0; for (let i = 0; i < 3; i++) n += i; n;", GOCCIA_SOURCE_SCRIPT, "compat-traditional-for-loop ", "3"},
      {"for (var i = 0; i < 3; i++) {} i;", GOCCIA_SOURCE_SCRIPT, "compat-var compat-traditional-for-loop ", "3"},
      {"for (var k in { a: 1 }) {} k;", GOCCIA_SOURCE_SCRIPT, "compat-var compat-for-in-loop ", "a"},
      {"for (var x of [1, 2]) {} x;", GOCCIA_SOURCE_SCRIPT, "compat-var ", "2"},
      {"let n = 0; while (n < 3) { n++; } n;", GOCCIA_SOURCE_SCRIPT, "compat-while-loops ", "3"},
      {"const one = '1'; 1 == one;", GOCCIA_SOURCE_SCRIPT, "compat-loose-equality ", "true"},
      {"outer: for (const x of [1]) { break outer; } 1;", GOCCIA_SOURCE_SCRIPT, "compat-label ", "1"},
      {"with ({ w: 6 }) { w; }", GOCCIA_SOURCE_SCRIPT, "compat-non-strict-mode ", "6"},
      {"({ m() { return arguments.length; } }).m(1, 2);", GOCCIA_SOURCE_SCRIPT, "compat-arguments-object ", "2"},
      {"({ m() { return () => arguments.length; } }).m(1, 2)();", GOCCIA_SOURCE_SCRIPT, "compat-arguments-object ", "2"},
      {"var o = { m() { return arguments[0]; } }\no.m(4) == '4';", GOCCIA_SOURCE_SCRIPT,
       "compat-var compat-asi compat-loose-equality compat-arguments-object ", "true"},
      {"const a = 1 2;", GOCCIA_SOURCE_SCRIPT, "", NULL},
      {"1 +", GOCCIA_SOURCE_SCRIPT, "", NULL},
      {"arguments;", GOCCIA_SOURCE_SCRIPT, "", NULL},
      {"(() => arguments)();", GOCCIA_SOURCE_SCRIPT, "", NULL},
      {"({ m() { return missing; } }).m();", GOCCIA_SOURCE_SCRIPT, "", NULL},
      {"with ({ w: 6 }) { w; }", GOCCIA_SOURCE_MODULE, "", NULL},
  };
  size_t i;
  for (i = 0; i < sizeof CASES / sizeof CASES[0]; i++) {
    char named[256] = "";
    goccia_config *config = NULL;
    WORKS(goccia_config_new, &config);
    for (;;) {
      goccia_engine engine;
      goccia_value value;
      goccia_error *error = NULL;
      goccia_status status;
      const char *feature;
      size_t length;
      WORKS(goccia_engine_new, config, &engine);
      status = lib.goccia_run(engine, SIZED("case.js"), CASES[i].source, GOCCIA_NUL_TERMINATED, CASES[i].kind, &value,
                              &error);
      feature = lib.goccia_error_feature(error, &length);
      if (strlen(feature) != length) fail("the switch is %u bytes long: %s", (unsigned)length, feature);
      if (status == GOCCIA_OK && *feature) fail("no error names %s", feature);
      if (status == GOCCIA_OK && CASES[i].result) {
        expect_text(engine, value, CASES[i].result, strlen(CASES[i].result));
      }
      if (!*feature) {
        if ((status == GOCCIA_OK) != (CASES[i].result != NULL) || strcmp(named, CASES[i].named))
          fail("%s\n  named %s and not %s, and ended with status %d: %s", CASES[i].source, named, CASES[i].named, status,
               lib.goccia_error_message(error, NULL));
        lib.goccia_error_free(error);
        destroy(engine);
        break;
      }
      if (strstr(named, feature) || strlen(named) + length + 2 > sizeof named)
        fail("%s\n  names %s again after %s", CASES[i].source, feature, named);
      WORKS(goccia_config_set_language, config, feature, length, 1);
      strcat(strcat(named, feature), " ");
      lib.goccia_error_free(error);
      destroy(engine);
    }
    lib.goccia_config_free(config);
  }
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

static void define_with(goccia_engine engine, const char *name, goccia_function function, void *data, goccia_clean_up clean_up) {
  goccia_value set = evaluate(engine, "(name, value) => { globalThis[name] = value; }"), none = {0}, arguments[2];
  WORKS(goccia_new_string, engine, name, GOCCIA_NUL_TERMINATED, &arguments[0]);
  WORKS(goccia_new_function, engine, name, GOCCIA_NUL_TERMINATED, 2, function, data, clean_up, &arguments[1]);
  WORKS(goccia_call, engine, set, none, arguments, 2, NULL);
  lib.goccia_unref(arguments[0]);
  lib.goccia_unref(arguments[1]);
  lib.goccia_unref(set);
}

static void define(goccia_engine engine, const char *name, goccia_function function, struct counter *data) {
  define_with(engine, name, function, data, data ? clean : NULL);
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

/* ---- cases: the values of a script ---- */

/* a property of the value as text, which has to be `wanted` */
static void expect_property(goccia_engine engine, goccia_value object, const char *name, const char *wanted) {
  goccia_value value;
  WORKS(goccia_get, engine, object, name, GOCCIA_NUL_TERMINATED, &value);
  expect_text(engine, value, wanted, strlen(wanted));
  lib.goccia_unref(value);
}

static void expect_json(goccia_engine engine, goccia_value value, const char *wanted) {
  char *json;
  size_t length;
  int asked;
  for (asked = 0; asked < 2; asked++) {
    WORKS(goccia_to_json, engine, value, &json, asked ? &length : NULL);
    if (!wanted ? json != NULL : !json || strcmp(json, wanted))
      fail("expected JSON %s and got %s", wanted ? wanted : "NULL", json ? json : "NULL");
    if (asked && length != (wanted ? strlen(wanted) : 0)) fail("%lu bytes of JSON %s", (unsigned long)length, wanted);
    lib.goccia_free(json);
  }
}

static goccia_value text_value(goccia_engine engine, const char *text) {
  goccia_value value;
  WORKS(goccia_new_string, engine, text, GOCCIA_NUL_TERMINATED, &value);
  return value;
}

/* a call that gives an int32_t, which has to be `wanted` */
#define ANSWERS(wanted, function, ...)                                            \
  do {                                                                            \
    int32_t answer_ = 2;                                                          \
    WORKS(function, __VA_ARGS__, &answer_);                                       \
    if (answer_ != (wanted)) fail(#function "(" #__VA_ARGS__ ") gave %d", answer_); \
  } while (0)

/* the engine keeps a call's values in a stack of its own meanwhile, which grows */
static void many_arguments(void) {
  enum { MANY = 200000 };
  goccia_engine engine = create();
  goccia_value *arguments = malloc(MANY * sizeof *arguments), function, result, none = {0};
  size_t i;
  if (!arguments) fail("no memory");
  arguments[0] = evaluate(engine, "'argument'");
  for (i = 1; i < MANY; i++) arguments[i] = arguments[0];
  function = evaluate(engine, "(...all) => all.length + all[0] + all.at(-1)");
  for (i = 0; i < 2; i++) {
    WORKS(goccia_call, engine, function, none, arguments, MANY, &result);
    expect_text(engine, result, SIZED("200000argumentargument"));
    lib.goccia_unref(result);
  }
  free(arguments);
  destroy(engine);
}

/* where an engine has to make more of its call frames usable (on Windows it takes 4096 at a time), that call works as the
   others do: here a constructor's, whose object gets its fields. One engine has only one such call at each end, so each
   depth has an engine of its own */
static void constructing_where_a_stack_grows(void) {
  int depth;
  for (depth = 4080; depth <= 4100; depth++) {
    goccia_engine engine = create();
    goccia_value value;
    char source[300];
    sprintf(source,
            "class Fields { #own = 1; open = 2; get sum() { return this.#own + this.open } }"
            "const at = (n) => n ? '' + at(n - 1) : String(new Fields().sum);"
            "for (const _ of Array(20)) at(1);"
            "at(%d)",
            depth);
    value = evaluate(engine, source);
    expect_text(engine, value, SIZED("3"));
    lib.goccia_unref(value);
    destroy(engine);
  }
}

#ifdef _WIN32
/* The system refuses more of one of the engine's stacks in a call of `function`: the program is told so, nothing of the
   script catches it, and the engine is whole. The call may take 64 KiB, less than any step of a stack. */
static void refused(goccia_engine engine, goccia_value function, const goccia_value *arguments, size_t count,
                    const char *afterwards) {
  goccia_value none = {0}, result = {0};
  goccia_error *error = NULL;
  goccia_status status;
  allow_more_memory(64 << 10);
  status = lib.goccia_call(engine, function, none, arguments, count, &result, &error);
  allow_more_memory(0);
  if (status != GOCCIA_OUT_OF_MEMORY || !strstr(lib.goccia_error_message(error, NULL), "more of an engine stack"))
    fail("a stack that cannot grow: status %d, %s", status, lib.goccia_error_message(error, NULL));
  lib.goccia_error_free(error);
  WORKS(goccia_call, engine, function, none, arguments, count, &result);
  expect_text(engine, result, afterwards, strlen(afterwards));
  lib.goccia_unref(result);
  expect(engine, GOCCIA_OK, TO_THE_DEEPEST_CALL, "RangeError far down");
}

static void no_memory_for_a_stack(void) {
  enum { MANY = 40000 }; /* more temp roots than the first ones, and no more registers */
  goccia_engine engine = create();
  goccia_config *config;
  goccia_value function, argument, *arguments = malloc(MANY * sizeof *arguments);
  char source[1024];
  size_t i;
  if (!arguments) fail("no memory");

  /* a call deeper than any before it (none of these is a tail call, which takes no frame) */
  function = evaluate(engine, "globalThis.go = (n) => n ? '' + go(n - 1) : 'back'; (n) => { try { return go(n) } catch { return 'caught' } }");
  argument = evaluate(engine, "10000");
  refused(engine, function, &argument, 1, "back");
  lib.goccia_unref(function);
  lib.goccia_unref(argument);
  destroy(engine);

  /* the set-up of a built-in at its first use, which then works */
  engine = create();
  function = evaluate(engine, "globalThis.go = (n) => n ? '' + go(n - 1) : new Intl.NumberFormat('en').format(1);"
                              "(n) => { try { return go(n) } catch { return 'caught' } }");
  argument = evaluate(engine, "3500");
  refused(engine, function, &argument, 1, "1");
  lib.goccia_unref(function);
  lib.goccia_unref(argument);
  destroy(engine);

  /* a call with many arguments */
  engine = create();
  function = evaluate(engine, "(...all) => { try { return all.length } catch { return 'caught' } }");
  arguments[0] = evaluate(engine, "'argument'");
  for (i = 1; i < MANY; i++) arguments[i] = arguments[0];
  refused(engine, function, arguments, MANY, "40000");
  lib.goccia_unref(function);
  lib.goccia_unref(arguments[0]);
  free(arguments);
  destroy(engine);

  /* a script's function that native code calls: the refusal passes the native frame as no exception, and the generator
     that it cut short has ended */
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow_all, config, GOCCIA_CAPABILITY_FFI);
  engine = create_with(config);
  sprintf(source,
          "globalThis.go = (n) => n ? 0 + go(n - 1) : 0;"
          "const compare = FFI.callback({ args: ['pointer', 'pointer'], returns: 'i32' });"
          "const sort = FFI.open('msvcrt.dll').bind('qsort', { args: ['pointer', '%s', '%s', compare], returns: 'void' });"
          "let depth; const held = (function* () { for (;;) yield go(depth) })();"
          "const two = (n) => { depth = n; sort(new Int32Array(2), 2, 4, () => { held.next(); return 0 }) }; two(1);"
          "(n) => { try { two(n); return 'sorted' } catch { return 'caught' } }",
          sizeof(void *) == 8 ? "u64" : "u32", sizeof(void *) == 8 ? "u64" : "u32");
  function = evaluate(engine, source);
  argument = evaluate(engine, "10000");
  refused(engine, function, &argument, 1, "sorted");
  lib.goccia_unref(function);
  lib.goccia_unref(argument);
  destroy(engine);
}
#endif

static void values_made_and_read(void) {
  static const uint8_t BYTES[] = {0, 255, 7};
  goccia_engine engine = create();
  goccia_value none = {0}, items[4], array, value, object;
  goccia_scope scope;
  goccia_type type;
  int64_t number;
  char *digits;
  uint8_t *bytes;
  size_t length;
  WORKS(goccia_scope_open, engine, &scope);
  WORKS(goccia_new_undefined, engine, &items[0]);
  WORKS(goccia_new_null, engine, &items[1]);
  WORKS(goccia_new_boolean, engine, 5, &items[2]);
  items[3] = text_value(engine, "x");
  WORKS(goccia_type_of, engine, items[0], &type);
  if (type != GOCCIA_TYPE_UNDEFINED) fail("undefined is of type %d", type);
  WORKS(goccia_new_array, engine, items, 4, &array);
  expect_json(engine, array, "[null,null,true,\"x\"]");
  expect_json(engine, items[0], NULL);
  WORKS(goccia_new_array, engine, NULL, 0, &value);
  expect_json(engine, value, "[]");
  WORKS(goccia_length, engine, array, &number);
  if (number != 4) fail("the array's length is %lld", (long long)number);
  WORKS(goccia_new_bigint, engine, INT64_MIN, &value);
  WORKS(goccia_to_int64, engine, value, &number);
  if (number != INT64_MIN) fail("a BigInt came back as %lld", (long long)number);
  WORKS(goccia_new_bigint_text, engine, SIZED("0x123456789abcdef0123456789"), &value);
  WORKS(goccia_to_bigint_text, engine, value, &digits, &length);
  if (strcmp(digits, "90144042682896311822508713865") || length != strlen(digits)) fail("a BigInt's digits are %s", digits);
  lib.goccia_free(digits);
  WORKS(goccia_to_bigint_text, engine, value, &digits, NULL);
  if (strcmp(digits, "90144042682896311822508713865")) fail("without a length a BigInt's digits are %s", digits);
  lib.goccia_free(digits);
  WORKS(goccia_to_int64, engine, value, &number);
  if ((uint64_t)number != 0xabcdef0123456789ull)
    fail("a BigInt's low 64 bits are %llx", (unsigned long long)number);
  FAILS(GOCCIA_THROWN, goccia_new_bigint_text, engine, SIZED("12x"), &value);
  WORKS(goccia_new_bytes, engine, BYTES, sizeof BYTES, &value);
  ANSWERS(1, goccia_is, engine, value, GOCCIA_KIND_BYTES);
  ANSWERS(0, goccia_is, engine, value, GOCCIA_KIND_ARRAY);
  WORKS(goccia_to_bytes, engine, value, &bytes, &length);
  if (length != sizeof BYTES || memcmp(bytes, BYTES, length)) fail("%lu bytes came back", (unsigned long)length);
  lib.goccia_free(bytes);
  WORKS(goccia_new_bytes, engine, NULL, 0, &value);
  WORKS(goccia_to_bytes, engine, value, &bytes, &length);
  if (!bytes || length) fail("no bytes came back as %lu", (unsigned long)length);
  lib.goccia_free(bytes);
  FAILS(GOCCIA_THROWN, goccia_to_bytes, engine, array, &bytes, &length);
  WORKS(goccia_new_error, engine, SIZED("RangeError"), SIZED("too far"), &value);
  ANSWERS(1, goccia_is, engine, value, GOCCIA_KIND_ERROR);
  ANSWERS(1, goccia_is_instance, engine, value, evaluate(engine, "RangeError"));
  ANSWERS(0, goccia_is_instance, engine, array, evaluate(engine, "RangeError"));
  expect_text(engine, value, SIZED("RangeError: too far"));
  ANSWERS(1, goccia_is, engine, evaluate(engine, "Promise.resolve()"), GOCCIA_KIND_PROMISE);
  ANSWERS(0, goccia_is, engine, evaluate(engine, "({ then() {} })"), GOCCIA_KIND_PROMISE);
  ANSWERS(1, goccia_is, engine, array, GOCCIA_KIND_ARRAY);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_is, engine, array, 9, &type);
  ANSWERS(1, goccia_equals, engine, text_value(engine, "same"), text_value(engine, "same"));
  ANSWERS(0, goccia_equals, engine, items[0], items[1]);
  ANSWERS(1, goccia_to_boolean, engine, array);
  ANSWERS(0, goccia_to_boolean, engine, text_value(engine, ""));
  /* properties */
  WORKS(goccia_parse_json, engine, SIZED("{\"a\":[1,2],\"b\":{\"c\":null}}"), &object);
  FAILS(GOCCIA_THROWN, goccia_parse_json, engine, SIZED("{"), &value);
  WORKS(goccia_set, engine, object, SIZED("d"), items[3]);
  WORKS(goccia_set_key, engine, object, evaluate(engine, "globalThis.mark = Symbol('mark')"), items[2]);
  WORKS(goccia_get, engine, object, SIZED("a"), &array);
  WORKS(goccia_set_index, engine, array, 3, items[3]);
  WORKS(goccia_get_index, engine, array, 1, &value);
  expect_text(engine, value, SIZED("2"));
  expect_json(engine, object, "{\"a\":[1,2,null,\"x\"],\"b\":{\"c\":null},\"d\":\"x\"}");
  WORKS(goccia_get_key, engine, object, evaluate(engine, "mark"), &value);
  expect_text(engine, value, SIZED("true"));
  ANSWERS(1, goccia_has, engine, object, SIZED("toString"));
  ANSWERS(1, goccia_has_key, engine, object, evaluate(engine, "mark"));
  ANSWERS(1, goccia_delete_key, engine, object, evaluate(engine, "mark"));
  ANSWERS(0, goccia_has_key, engine, object, evaluate(engine, "mark"));
  ANSWERS(1, goccia_delete, engine, object, SIZED("b"));
  ANSWERS(0, goccia_has, engine, object, SIZED("b"));
  WORKS(goccia_keys, engine, object, &value);
  expect_json(engine, value, "[\"a\",\"d\"]");
  object = evaluate(engine, "Object.freeze({ fixed: 1 })");
  ANSWERS(0, goccia_delete, engine, object, SIZED("fixed"));
  FAILS(GOCCIA_THROWN, goccia_set, engine, object, SIZED("fixed"), items[3]);
  /* a constant for what is compiled from here on */
  WORKS(goccia_new_object, engine, &object);
  WORKS(goccia_set, engine, object, SIZED("name"), items[3]);
  WORKS(goccia_define_global, engine, SIZED("host"), object);
  expect(engine, GOCCIA_OK, "host.name", "x");
  expect(engine, GOCCIA_THROWN, "host = 1", "TypeError: Assignment to constant variable 'host'");
  /* new */
  WORKS(goccia_construct, engine, evaluate(engine, "(class { constructor(...a) { this.sum = a.join('+') } })"), items, 4, &value);
  expect_property(engine, value, "sum", "++true+x");
  FAILS(GOCCIA_THROWN, goccia_construct, engine, evaluate(engine, "(() => {})"), NULL, 0, &value);
  WORKS(goccia_scope_close, engine, scope, none);
  expect_held(engine, 0);
  destroy(engine);
}

static void count_clean(void *data) { ++*(int *)data; }

static void attached_pointers(void) {
  static const char FILE_TAG, SOCKET_TAG;
  int first = 0, second = 0, socket = 0, late = 0;
  goccia_engine engine = create();
  goccia_value object = evaluate(engine, "globalThis.kept = {}"), other = evaluate(engine, "({})"), number;
  void *pointer;
  WORKS(goccia_new_number, engine, 1, &number);
  WORKS(goccia_attach, engine, object, &FILE_TAG, &first, count_clean);
  WORKS(goccia_attach, engine, object, &SOCKET_TAG, &socket, count_clean);
  WORKS(goccia_attached, engine, object, &FILE_TAG, &pointer);
  if (pointer != &first) fail("the object has %p and not %p", pointer, (void *)&first);
  WORKS(goccia_attached, engine, other, &FILE_TAG, &pointer);
  if (pointer) fail("another object has the pointer");
  WORKS(goccia_attached, engine, number, &FILE_TAG, &pointer);
  if (pointer) fail("a number has a pointer");
  FAILS(GOCCIA_REFUSED, goccia_attach, engine, number, &FILE_TAG, &late, count_clean);
  WORKS(goccia_attach, engine, object, &FILE_TAG, &second, count_clean);
  if (first != 1) fail("a replaced pointer was cleaned up %d times", first);
  WORKS(goccia_attach, engine, object, &SOCKET_TAG, NULL, NULL);
  if (socket != 1) fail("a removed pointer was cleaned up %d times", socket);
  WORKS(goccia_attach, engine, other, &FILE_TAG, &socket, NULL);
  /* an object that nothing refers to any more takes its pointer along, wherever collections moved it before */
  WORKS(goccia_attach, engine, other, &SOCKET_TAG, &late, count_clean);
  lib.goccia_unref(other);
  lib.goccia_unref(object);
  expect(engine, GOCCIA_OK, "for (let i = 0; i < 40; i++) new ArrayBuffer(8 << 20); 1", "1");
  expect(engine, GOCCIA_OK, "1", "1");
  if (late != 1 || second) fail("the pointers were cleaned up %d and %d times", late, second);
  object = evaluate(engine, "kept");
  WORKS(goccia_attached, engine, object, &FILE_TAG, &pointer);
  if (pointer != &second) fail("the object lost its pointer");
  lib.goccia_unref(object);
  destroy(engine);
  if (first != 1 || second != 1 || late != 1) fail("%d, %d and %d clean-ups", first, second, late);
}

/* ---- cases: promises ---- */

static void expect_promise(goccia_engine engine, goccia_value promise, goccia_promise_state wanted, const char *text) {
  goccia_promise_state state;
  goccia_value result;
  WORKS(goccia_promise_result, engine, promise, &state, &result);
  if (state != wanted) fail("the promise is in state %d and not %d", state, wanted);
  if (text) expect_text(engine, result, text, strlen(text));
  lib.goccia_unref(result);
}

static struct {
  goccia_engine engine;
  goccia_value settler;
} answer;

/* gives the script a promise that is settled after it returned */
static goccia_status promise_later(goccia_engine engine, void *data, const goccia_value *self,
                                   const goccia_value *arguments, size_t count, goccia_value *result, goccia_error **error) {
  goccia_status status;
  (void)data, (void)self, (void)arguments, (void)count;
  answer.engine = engine;
  status = lib.goccia_promise_new(engine, result, &answer.settler, error);
  return status ? status : lib.goccia_ref(answer.settler, error);
}

static void *answer_soon(void *unused) {
  (void)unused;
  nap(50);
  if (lib.goccia_wake(answer.engine) != GOCCIA_OK) fail("goccia_wake failed");
  return NULL;
}

static void expect_state(goccia_engine engine, goccia_pending wanted) {
  goccia_pending left;
  int64_t due;
  WORKS(goccia_pending_state, engine, &left, &due);
  if (left != wanted || (wanted == GOCCIA_PENDING_WORK && due != -1))
    fail("the engine is in state %d, due in %lld ms, and not in %d", left, (long long)due, wanted);
}

static void promises(void) {
  goccia_engine engine = create();
  goccia_value promise, settler, text = text_value(engine, "done");
  pthread_t thread;
  int i;
  WORKS(goccia_promise_new, engine, &promise, &settler);
  expect_promise(engine, promise, GOCCIA_PROMISE_PENDING, NULL);
  expect_state(engine, GOCCIA_PENDING_WORK);
  WORKS(goccia_promise_resolve, engine, settler, text);
  WORKS(goccia_promise_reject, engine, settler, text);
  expect_promise(engine, promise, GOCCIA_PROMISE_FULFILLED, "done");
  expect_state(engine, GOCCIA_PENDING_NONE);
  FAILS(GOCCIA_REFUSED, goccia_promise_resolve, engine, text, text);
  FAILS(GOCCIA_REFUSED, goccia_promise_result, engine, text, &i, &promise);
  lib.goccia_unref(settler);
  /* one that nobody can settle any more is no work */
  WORKS(goccia_promise_new, engine, &promise, &settler);
  lib.goccia_unref(promise);
  lib.goccia_unref(settler);
  expect_state(engine, GOCCIA_PENDING_NONE);
  /* an answer that another thread has, twice: a value, and an error that the script catches */
  define(engine, "ask", promise_later, NULL);
  for (i = 0; i < 2; i++) {
    lib.goccia_unref(evaluate(engine, "globalThis.log = ''; (async () => { try { log += await ask() } catch (e) { log += 'no ' + e } })()"));
    expect_state(engine, GOCCIA_PENDING_WORK);
    start(&thread, answer_soon, NULL);
    WORKS(goccia_run_pending, engine, -1);
    THREADS(pthread_join(thread, NULL));
    /* the callbacks that are ready run in the call that settles it */
    if (i) WORKS(goccia_promise_reject, engine, answer.settler, text);
    else WORKS(goccia_promise_resolve, engine, answer.settler, text);
    lib.goccia_unref(answer.settler);
    expect(engine, GOCCIA_OK, "log", i ? "no done" : "done");
  }
  /* a limit drops the promise with the other work */
  WORKS(goccia_promise_new, engine, &promise, &settler);
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  shared.engine = engine;
  start(&thread, stop_soon, NULL);
  FAILS_ONCE(GOCCIA_STOPPED, goccia_run_pending, engine, -1);
  THREADS(pthread_join(thread, NULL));
  expect_state(engine, GOCCIA_PENDING_NONE);
  WORKS(goccia_promise_resolve, engine, settler, text);
  expect_promise(engine, promise, GOCCIA_PROMISE_PENDING, NULL);
  lib.goccia_unref(promise);
  lib.goccia_unref(settler);
  /* asking about a rejected one handles it */
  promise = evaluate(engine, "Promise.reject(new TypeError('no'))");
  expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "TypeError: no");
  lib.goccia_unref(promise);
  lib.goccia_unref(text);
  destroy(engine);
}

/* ---- cases: settings and what a program is told ---- */

struct log {
  char text[1024];
  goccia_status answer;
  int cleaned;
};

static void add_line(struct log *log, const char *kind, const char *text, size_t length) {
  size_t used = strlen(log->text);
  if (text[length]) fail("a text has no NUL after it");
  snprintf(log->text + used, sizeof log->text - used, "%s:%s;", kind, text);
}

static void clean_log(void *data) { ((struct log *)data)->cleaned++; }

static goccia_status log_console(goccia_engine engine, void *data, const char *method, size_t method_length,
                                 const char *line, size_t line_length, goccia_error **error) {
  struct log *log = data;
  goccia_value value;
  (void)method_length;
  add_line(log, method, line, line_length);
  /* it can use the engine, and what it takes from it goes when it returns */
  WORKS(goccia_new_number, engine, 1, &value);
  return log->answer ? (lib.goccia_fail(SIZED("the log is full"), error), log->answer) : GOCCIA_OK;
}

static goccia_status log_audit(goccia_engine engine, void *data, const char *event, size_t length, goccia_error **error) {
  (void)engine, (void)error;
  add_line(data, "audit", event, length);
  return ((struct log *)data)->answer;
}

static goccia_status log_rejection(goccia_engine engine, void *data, const goccia_value *reason, goccia_error **error) {
  char *text;
  size_t length;
  goccia_status status = lib.goccia_to_text(engine, *reason, &text, &length, error);
  if (status) return status;
  add_line(data, "rejection", text, length);
  lib.goccia_free(text);
  return ((struct log *)data)->answer;
}

static void log_fault(void *data, const char *message, size_t length) { add_line(data, "fault", message, length); }

static void expect_log(struct log *log, const char *wanted) {
  if (strcmp(log->text, wanted)) fail("expected the log %s\n  and got %s", wanted, log->text);
  log->text[0] = 0;
}

/* takes itself away while it runs */
static goccia_status log_once(goccia_engine engine, void *data, const char *method, size_t method_length,
                              const char *line, size_t line_length, goccia_error **error) {
  (void)error, (void)method_length;
  WORKS(goccia_on_console, engine, NULL, NULL, NULL);
  if (((struct log *)data)->cleaned) fail("a callback was cleaned up while it ran");
  add_line(data, method, line, line_length);
  return GOCCIA_OK;
}

static goccia_status reject_once(goccia_engine engine, void *data, const goccia_value *reason, goccia_error **error) {
  (void)reason, (void)error;
  WORKS(goccia_on_unhandled_rejection, engine, NULL, NULL, NULL);
  ++*(int *)data;
  return GOCCIA_OK;
}

static void what_a_program_is_told(void) {
  struct log console = {0}, once = {0}, audit = {0}, rejection = {0}, fault = {0};
  int told = 0;
  goccia_engine engine = create();
  WORKS(goccia_on_audit, engine, log_audit, &audit, clean_log);
  /* nothing is written without a callback, and no callback has to have a clean-up */
  expect(engine, GOCCIA_OK, "console.log('lost'); 1", "1");
  WORKS(goccia_on_console, engine, log_console, &console, clean_log);
  expect(engine, GOCCIA_OK, "console.log('one', 2, '\\ud800'); console.error('three'); 1", "1");
  expect_log(&console, "log:one 2 \xef\xbf\xbd;error:Error: three;");
  expect_held(engine, 0);
  console.answer = 1000;
  expect(engine, 1000, "try { console.warn('four') } catch { globalThis.caught = 1 }", "the log is full");
  expect_log(&console, "warn:Warning: four;");
  expect(engine, GOCCIA_OK, "typeof caught", "undefined");
  WORKS(goccia_on_console, engine, log_once, &once, clean_log);
  if (console.cleaned != 1) fail("a replaced callback was cleaned up %d times", console.cleaned);
  expect(engine, GOCCIA_OK, "console.log('five'); console.log('six'); 1", "1");
  expect_log(&once, "log:five;");
  if (once.cleaned != 1) fail("a callback that took itself away was cleaned up %d times", once.cleaned);
  /* a listener of the script's that cancels the event has handled the rejection */
  WORKS(goccia_on_unhandled_rejection, engine, log_rejection, &rejection, NULL);
  expect(engine, GOCCIA_OK, "globalThis.own = (e) => e.preventDefault(); addEventListener('unhandledrejection', own);"
                            "Promise.reject(new Error('hidden')); 1", "1");
  expect_log(&rejection, "");
  expect(engine, GOCCIA_OK, "removeEventListener('unhandledrejection', own); 1", "1");
  /* a rejection is told once the ready callbacks have run and left it alone */
  WORKS(goccia_on_unhandled_rejection, engine, log_rejection, &rejection, clean_log);
  expect(engine, GOCCIA_OK, "const saved = Promise.reject(new Error('saved')); Promise.resolve().then(() => saved.catch(() => {}));"
                            "Promise.reject(new Error('lost')); 1", "1");
  expect_log(&rejection, "rejection:Error: lost;");
  rejection.answer = 1001;
  expect(engine, 1001, "Promise.reject('again'); 1", "");
  expect_log(&rejection, "rejection:again;");
  rejection.answer = GOCCIA_THROWN;
  expect(engine, GOCCIA_THROWN, "Promise.reject('thrice'); 1", "");
  expect_log(&rejection, "rejection:thrice;");
  WORKS(goccia_on_unhandled_rejection, engine, NULL, NULL, NULL);
  if (rejection.cleaned != 1) fail("the callback that was taken away was cleaned up %d times", rejection.cleaned);
  WORKS(goccia_on_unhandled_rejection, engine, reject_once, &told, NULL);
  expect(engine, GOCCIA_OK, "Promise.reject(1); Promise.reject(2); 1", "1");
  if (told != 1) fail("a callback that took itself away was told %d times", told);
  /* what the script may not reach is audited, and an audit that fails ends the script */
  audit.text[0] = 0;
  expect(engine, GOCCIA_OK, "globalThis.name = ''; fetch('https://example.com/a').catch((e) => { name = e.name }); 1", "1");
  if (audit.text[0] != 'a' || !strstr(audit.text, "{") || !strstr(audit.text, "example.com"))
    fail("the audit of a fetch is: %s", audit.text);
  expect(engine, GOCCIA_OK, "name.length > 0", "true");
  audit.answer = 1002;
  expect(engine, 1002, "fetch('https://example.com/b').catch(() => { name = 'caught' }); 1", "");
  expect(engine, GOCCIA_OK, "name === 'caught'", "false");
  /* an audit does not throw to the script */
  audit.answer = GOCCIA_THROWN;
  expect(engine, GOCCIA_THROWN, "fetch('https://example.com/c').catch(() => { name = 'caught' }); 1", "");
  expect(engine, GOCCIA_OK, "name === 'caught'", "false");
  WORKS(goccia_on_fault, engine, log_fault, &fault, clean_log);
  destroy(engine);
  if (audit.cleaned != 1 || console.cleaned != 1 || once.cleaned != 1 || rejection.cleaned != 1 || fault.cleaned != 1)
    fail("%d, %d, %d, %d and %d clean-ups", audit.cleaned, console.cleaned, once.cleaned, rejection.cleaned, fault.cleaned);
  expect_log(&fault, "");
}

/* runs the script and gives up its result, NULL for `result` or not */
static void run_only(goccia_engine engine, const char *source) {
  struct source_name name = new_name();
  WORKS(goccia_run, engine, name.text, GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED, GOCCIA_SOURCE_AUTOMATIC, NULL);
}

/* what goccia_run_pending has to do, until nothing is left */
static void run_all_pending(goccia_engine engine) {
  goccia_pending left;
  for (;;) {
    WORKS(goccia_pending_state, engine, &left, NULL);
    if (left != GOCCIA_PENDING_WORK) return;
    WORKS(goccia_run_pending, engine, 1000);
  }
}

static goccia_value call_named(goccia_engine engine, const char *name) {
  goccia_value function = evaluate(engine, name), none = {0, 0}, result;
  WORKS(goccia_call, engine, function, none, NULL, 0, &result);
  lib.goccia_unref(function);
  return result;
}

/* the promises of these are rejected at once, in a promise callback, after a timer, and as a module's result */
static const char *const REJECTED[] = {
    "Promise.reject(new Error('held'))",
    "(async () => { throw new Error('held') })()",
    "(async () => { await 1; throw new Error('held') })()",
    "(async () => { await new Promise((done) => setTimeout(done, 1)); throw new Error('held') })()",
    "await 1; export {}; (async () => { await 1; throw new Error('held') })()",
};
enum { REJECTED_COUNT = sizeof REJECTED / sizeof *REJECTED };
static const char HELD[] = "rejection:Error: held;", NOW[] = "rejection:Error: now;";

static goccia_engine create_with_rejections(struct log *rejection) {
  goccia_engine engine = create();
  WORKS(goccia_on_unhandled_rejection, engine, log_rejection, rejection, clean_log);
  run_only(engine, "globalThis.now = async () => { throw new Error('now') };"
                   "globalThis.later = async () => { await new Promise((done) => setTimeout(done, 1)); throw new Error('later') }");
  return engine;
}

static goccia_status see(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                         size_t count, goccia_value *result, goccia_error **error) {
  (void)engine, (void)data, (void)self, (void)arguments, (void)count, (void)result, (void)error;
  return GOCCIA_OK;
}

/* keeps its argument beyond the call */
static goccia_status hold(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                          size_t count, goccia_value *result, goccia_error **error) {
  (void)engine, (void)self, (void)count, (void)result;
  ((struct counter *)data)->kept = arguments[0];
  return lib.goccia_ref(arguments[0], error);
}

/* tries a run, which is refused in a callback, with a place for the result or without */
static goccia_status try_a_run(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                               size_t count, goccia_value *result, goccia_error **error) {
  goccia_value value;
  (void)data, (void)self, (void)arguments, (void)result, (void)error;
  FAILS_ONCE(GOCCIA_REFUSED, goccia_run, engine, SIZED("/nested.js"), SIZED("1"), GOCCIA_SOURCE_AUTOMATIC, count ? &value : NULL);
  FAILS_ONCE(GOCCIA_REFUSED, goccia_run_bytecode, engine, SIZED("/nested.js"), (const uint8_t *)"1", 1, count ? &value : NULL);
  return GOCCIA_OK;
}

/* lets go of a promise while it is told of another */
struct letting_go {
  struct log log;
  goccia_value held;
};

static goccia_status let_go_when_told(goccia_engine engine, void *data, const goccia_value *reason, goccia_error **error) {
  struct letting_go *letting_go = data;
  lib.goccia_unref(letting_go->held);
  letting_go->held = (goccia_value){0, 0};
  return log_rejection(engine, &letting_go->log, reason, error);
}

/* the error of a script that throws a rejected promise holds it: told once the error is freed, if nobody asked */
static void thrown_promise(goccia_engine engine, struct log *rejection, const char *source, int asks) {
  struct source_name name = new_name();
  goccia_value thrown;
  goccia_error *error;
  if (lib.goccia_run(engine, name.text, GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED, GOCCIA_SOURCE_AUTOMATIC, NULL,
                     &error) != GOCCIA_THROWN)
    fail("%s did not throw", source);
  run_all_pending(engine);
  expect_log(rejection, "");
  lib.goccia_error_value(error, &thrown);
  if (asks) expect_promise(engine, thrown, GOCCIA_PROMISE_REJECTED, "thrown");
  lib.goccia_error_free(error);
  run_all_pending(engine);
  expect_log(rejection, asks ? "" : "rejection:thrown;");
}

/* the program is not told of a promise that it holds, and asking handles the rejection */
static void asked_promises(void) {
  struct log rejection = {0};
  goccia_engine engine = create_with_rejections(&rejection);
  goccia_value promise, other, settler;
  struct counter held = {0};
  size_t i;
  /* this answer fails every call in which the program is told */
  rejection.answer = 1001;
  for (i = 0; i < REJECTED_COUNT; i++) {
    promise = evaluate(engine, REJECTED[i]);
    run_all_pending(engine);
    expect(engine, GOCCIA_OK, "for (let i = 0; i < 1000; i++) new Array(100); Goccia.gc(); 1", "1");
    expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "Error: held");
    lib.goccia_unref(promise);
    run_all_pending(engine);
    expect(engine, GOCCIA_OK, "1", "1");
    expect_log(&rejection, "");
  }
  /* what a call gives */
  promise = call_named(engine, "now");
  other = call_named(engine, "later");
  run_all_pending(engine);
  expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "Error: now");
  expect_promise(engine, other, GOCCIA_PROMISE_REJECTED, "Error: later");
  lib.goccia_unref(promise);
  lib.goccia_unref(other);
  /* what the program got from an object, and an argument of its function that it keeps */
  other = evaluate(engine, "({ kept: later() })");
  WORKS(goccia_get, engine, other, SIZED("kept"), &promise);
  lib.goccia_unref(other);
  run_all_pending(engine);
  expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "Error: later");
  lib.goccia_unref(promise);
  define(engine, "hold", hold, &held);
  for (i = 0; i < 2; i++) {
    run_only(engine, i ? "hold(later()); 1" : "hold(now()); 1");
    run_all_pending(engine);
    expect_promise(engine, held.kept, GOCCIA_PROMISE_REJECTED, i ? "Error: later" : "Error: now");
    lib.goccia_unref(held.kept);
  }
  /* what a script threw */
  thrown_promise(engine, &rejection, "throw Promise.reject('thrown')", 1);
  thrown_promise(engine, &rejection, "export {}; await 1; throw Promise.reject('thrown')", 1);
  /* what goccia_run_pending returns, thrown by a promise callback, a timer's, a module that waited and one that a script
     waited for */
  other = evaluate(engine, "() => new Promise((done) => setTimeout(() => done(\"throw Promise.reject('thrown')\"), 1))");
  WORKS(goccia_set_module_loader, engine, other);
  lib.goccia_unref(other);
  for (i = 0; i < 4; i++) {
    static const char *const LATE[] = {
        "queueMicrotask(() => { throw Promise.reject('thrown') }); 1",
        "setTimeout(() => { throw Promise.reject('thrown') }, 1); 1",
        "export {}; await new Promise((done) => setTimeout(done, 1)); throw Promise.reject('thrown')",
        "import 'app:/late.js'; 1",
    };
    struct source_name name = new_name();
    goccia_error *error = NULL;
    goccia_status status = GOCCIA_OK;
    int calls;
    WORKS(goccia_run, engine, name.text, GOCCIA_NUL_TERMINATED, LATE[i], GOCCIA_NUL_TERMINATED,
          i == 3 ? GOCCIA_SOURCE_SCRIPT : GOCCIA_SOURCE_AUTOMATIC, NULL);
    run_only(engine, "1");
    for (calls = 0; status == GOCCIA_OK && calls < 100; calls++) status = lib.goccia_run_pending(engine, 1000, &error);
    if (status != GOCCIA_THROWN) fail("%s gave %d", LATE[i], status);
    lib.goccia_error_value(error, &promise);
    expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "thrown");
    lib.goccia_error_free(error);
    run_all_pending(engine);
  }
  /* a run that is refused inside the script's changes nothing about its result */
  define(engine, "tryRun", try_a_run, NULL);
  promise = evaluate(engine, "tryRun(); now()");
  expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "Error: now");
  lib.goccia_unref(promise);
  /* a promise that the script keeps too, and one of the program's own */
  run_only(engine, "globalThis.kept = later(); 1");
  promise = evaluate(engine, "kept");
  WORKS(goccia_promise_new, engine, &other, &settler);
  WORKS(goccia_promise_reject, engine, settler, settler);
  lib.goccia_unref(settler);
  run_all_pending(engine);
  expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "Error: later");
  expect_promise(engine, other, GOCCIA_PROMISE_REJECTED, NULL);
  lib.goccia_unref(promise);
  lib.goccia_unref(other);
  run_all_pending(engine);
  expect_log(&rejection, "");
  destroy(engine);
}

static void *let_go_of_it(void *value) {
  if (lib.goccia_unref(*(goccia_value *)value) != GOCCIA_OK) fail("goccia_unref failed");
  return NULL;
}

/* one that the program lets go of without asking is told in the engine's next call, once */
static void promises_let_go_of(void) {
  struct log rejection = {0};
  goccia_engine engine = create_with_rejections(&rejection);
  goccia_value promise, function, other, none = {0, 0};
  goccia_scope scope;
  goccia_pending left;
  int64_t due;
  pthread_t thread;
  size_t i;
  for (i = 0; i < REJECTED_COUNT; i++) {
    promise = evaluate(engine, REJECTED[i]);
    run_all_pending(engine);
    lib.goccia_unref(promise);
    expect_log(&rejection, "");
    WORKS(goccia_pending_state, engine, &left, &due);
    if (left != GOCCIA_PENDING_WORK || due != 0) fail("a rejection to tell of: state %d, due in %lld ms", left, (long long)due);
    WORKS(goccia_run_pending, engine, -1);
    expect_log(&rejection, HELD);
    expect_state(engine, GOCCIA_PENDING_NONE);
    expect(engine, GOCCIA_OK, "1", "1");
    expect_log(&rejection, "");
  }
  /* a call and a run tell of it as goccia_run_pending does */
  lib.goccia_unref(call_named(engine, "now"));
  lib.goccia_unref(call_named(engine, "() => 1"));
  expect_log(&rejection, NOW);
  lib.goccia_unref(call_named(engine, "now"));
  expect(engine, GOCCIA_OK, "1", "1");
  expect_log(&rejection, NOW);
  /* goccia_run_pending does not wait for a timer first */
  promise = call_named(engine, "now");
  run_only(engine, "globalThis.timer = setTimeout(() => {}, 1e8)");
  expect_log(&rejection, "");
  lib.goccia_unref(promise);
  WORKS(goccia_run_pending, engine, -1);
  expect_log(&rejection, NOW);
  run_only(engine, "clearTimeout(timer)");
  /* the last hold counts, whichever it is: a second one, a scope's, and one that another thread lets go of */
  promise = call_named(engine, "now");
  WORKS(goccia_ref, promise);
  lib.goccia_unref(promise);
  run_all_pending(engine);
  expect_log(&rejection, "");
  /* the second one, once the first was seen and let go of */
  function = evaluate(engine, "globalThis.kept = later()");
  other = evaluate(engine, "kept");
  run_all_pending(engine);
  lib.goccia_unref(function);
  run_all_pending(engine);
  expect_log(&rejection, "");
  lib.goccia_unref(other);
  run_all_pending(engine);
  expect_log(&rejection, "rejection:Error: later;");
  WORKS(goccia_scope_open, engine, &scope);
  call_named(engine, "now");
  run_all_pending(engine);
  expect_log(&rejection, "");
  WORKS(goccia_scope_close, engine, scope, none);
  run_all_pending(engine);
  expect_log(&rejection, NOW);
  start(&thread, let_go_of_it, &promise);
  THREADS(pthread_join(thread, NULL));
  expect_log(&rejection, "");
  run_all_pending(engine);
  expect_log(&rejection, NOW);
  /* a script that handles it in the meantime is as good as asking */
  promise = evaluate(engine, "globalThis.kept = now()");
  run_only(engine, "kept.catch(() => {})");
  lib.goccia_unref(promise);
  run_all_pending(engine);
  expect_log(&rejection, "");
  thrown_promise(engine, &rejection, "throw Promise.reject('thrown')", 0);
  thrown_promise(engine, &rejection, "throw Promise.reject('thrown'); export {}", 0);
  /* a stop drops the rejections of what it ends, and not that of a promise which the program holds, or let go of before */
  promise = call_named(engine, "now");
  lib.goccia_unref(evaluate(engine, "Promise.reject('gone')"));
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  shared.engine = engine;
  start(&thread, stop_soon, NULL);
  FAILS_ONCE(GOCCIA_STOPPED, goccia_run, engine, SIZED("/stopped.js"), SIZED("Promise.reject('stopped'); for (;;) {}"),
             GOCCIA_SOURCE_AUTOMATIC, NULL);
  THREADS(pthread_join(thread, NULL));
  lib.goccia_unref(promise);
  run_all_pending(engine);
  expect_log(&rejection, "rejection:Error: now;rejection:gone;");
  /* the program never gets what a stopped call returned or threw */
  for (i = 0; i < 2; i++) {
    promise = evaluate(engine, i ? "() => { Promise.resolve().then(() => { for (;;) {} }); throw Promise.reject('dropped') }"
                                 : "() => { Promise.resolve().then(() => { for (;;) {} }); return Promise.reject('dropped') }");
    /* nor what a callback threw before, which goccia_run_pending did not return yet */
    run_only(engine, "queueMicrotask(() => { throw Promise.reject('dropped too') }); 1");
    expect_log(&rejection, "");
    WORKS(goccia_make_stoppable, engine, &shared.ticket);
    start(&thread, stop_soon, NULL);
    FAILS_ONCE(GOCCIA_STOPPED, goccia_call, engine, promise, none, NULL, 0, &function);
    THREADS(pthread_join(thread, NULL));
    lib.goccia_unref(promise);
    run_all_pending(engine);
    expect_log(&rejection, "");
  }
  /* nor is it told of one that a limit ends, though a function of its own has had it as an argument */
  define(engine, "see", see, NULL);
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  start(&thread, stop_soon, NULL);
  FAILS_ONCE(GOCCIA_STOPPED, goccia_run, engine, SIZED("/seen.js"), SIZED("see(Promise.reject('seen')); for (;;) {}"),
             GOCCIA_SOURCE_AUTOMATIC, NULL);
  THREADS(pthread_join(thread, NULL));
  run_all_pending(engine);
  expect_log(&rejection, "");
  /* one that it lets go of while it is told of another is told in the same call */
  {
    struct letting_go letting_go = {0};
    goccia_engine second = create();
    WORKS(goccia_on_unhandled_rejection, second, let_go_when_told, &letting_go, NULL);
    letting_go.held = evaluate(second, "Promise.reject('first')");
    run_only(second, "Promise.reject('second')");
    expect_log(&letting_go.log, "rejection:second;rejection:first;");
    destroy(second);
  }
  /* a program that ends hears of what it let go of when it runs what is left first, without waiting. Freeing the engine
     tells of nothing, held or let go of */
  lib.goccia_unref(call_named(engine, "now"));
  WORKS(goccia_run_pending, engine, 0);
  expect_log(&rejection, NOW);
  promise = call_named(engine, "now");
  lib.goccia_unref(call_named(engine, "now"));
  destroy(engine);
  expect_log(&rejection, "");
  if (rejection.cleaned != 1) fail("the callback was cleaned up %d times", rejection.cleaned);
}

/* one that nothing of the program's holds is told in the call, and the script's own events are as ever */
static void rejections_that_nothing_holds(void) {
  struct log rejection = {0};
  goccia_engine engine = create_with_rejections(&rejection);
  goccia_value promise, function, none = {0, 0};
  size_t i;
  for (i = 0; i < REJECTED_COUNT; i++) {
    run_only(engine, REJECTED[i]);
    run_all_pending(engine);
    expect_log(&rejection, HELD);
  }
  /* inside the call that has no place for the result, which an answer therefore fails */
  rejection.answer = 1001;
  function = evaluate(engine, "now");
  FAILS_ONCE(1001, goccia_call, engine, function, none, NULL, 0, NULL);
  expect_log(&rejection, NOW);
  FAILS_ONCE(1001, goccia_run, engine, SIZED("/null.js"), SIZED("now()"), GOCCIA_SOURCE_AUTOMATIC, NULL);
  expect_log(&rejection, NOW);
  lib.goccia_unref(function);
  define(engine, "tryRun", try_a_run, NULL);
  FAILS_ONCE(1001, goccia_run, engine, SIZED("/nested-null.js"), SIZED("tryRun(1); now()"), GOCCIA_SOURCE_AUTOMATIC, NULL);
  expect_log(&rejection, NOW);
  /* a callback that fails keeps the program from the next one until the next call */
  expect(engine, 1001, "Promise.reject('first'); Promise.reject('second'); 1", "");
  expect_log(&rejection, "rejection:first;");
  rejection.answer = GOCCIA_OK;
  run_all_pending(engine);
  expect_log(&rejection, "rejection:second;");
  /* a promise that the script makes from a held one is another promise */
  promise = evaluate(engine, "globalThis.kept = later(); kept.then(() => {}); kept");
  run_all_pending(engine);
  expect_log(&rejection, "rejection:Error: later;");
  lib.goccia_unref(promise);
  /* a module that waits gives no result */
  lib.goccia_unref(evaluate(engine, "export {}; Promise.reject('waits'); await new Promise((done) => { globalThis.goOn = done })"));
  expect_log(&rejection, "rejection:waits;");
  run_only(engine, "goOn()");
  run_all_pending(engine);
  /* the script's events have their time and their rules, whoever holds the promise */
  run_only(engine, "globalThis.told = []; const tell = (e) => told.push(e.type); globalThis.cancels = (e) => e.preventDefault();"
                   "addEventListener('unhandledrejection', tell); addEventListener('rejectionhandled', tell)");
  promise = call_named(engine, "now");
  expect(engine, GOCCIA_OK, "told.join()", "unhandledrejection");
  expect_promise(engine, promise, GOCCIA_PROMISE_REJECTED, "Error: now");
  lib.goccia_unref(promise);
  run_all_pending(engine);
  expect(engine, GOCCIA_OK, "told.join()", "unhandledrejection,rejectionhandled");
  run_only(engine, "addEventListener('unhandledrejection', cancels)");
  lib.goccia_unref(call_named(engine, "now"));
  run_all_pending(engine);
  expect_log(&rejection, "");
  destroy(engine);
}

static void settings_of_an_engine(void) {
  goccia_config *config;
  goccia_engine engine;
  goccia_pending left;
  int64_t due;
  WORKS(goccia_config_new, &config);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_instruction_limit, config, -1);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_memory_limit, config, -1);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED(""));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_deny, config, GOCCIA_CAPABILITY_NET, SIZED(""));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_allow, config, GOCCIA_CAPABILITY_READ, SIZED(" "));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("\t\n"));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_deny, config, GOCCIA_CAPABILITY_FFI, SIZED("\n"));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_allow, config, GOCCIA_CAPABILITY_READ, SIZED("not/absolute"));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_allow, config, 0, SIZED("example.com"));
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_allow_all, config, 4);
  WORKS(goccia_config_set_instruction_limit, config, 1000000);
  WORKS(goccia_config_set_memory_limit, config, 64 << 20);
  WORKS(goccia_config_set_console, config, 0);
  engine = create_with(config);
  expect(engine, GOCCIA_INSTRUCTION_LIMIT, "try { for (;;) {} } catch {}", "Execution exceeded instruction limit of 1000000");
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  if (run(engine, SIZED("globalThis.full = []; for (;;) full.push(new ArrayBuffer(4 << 20))")).status != GOCCIA_THROWN)
    fail("the memory limit did not throw");
  if (run(engine, SIZED("for (;;) try { full.push(new ArrayBuffer(4 << 20)) } catch {}")).status != GOCCIA_MEMORY_LIMIT)
    fail("the memory limit did not end the script");
  expect(engine, GOCCIA_OK, "full = null; 1 + 1", "2");
  destroy(engine);
  /* every run the same, with timers that only goccia_run_pending moves on, and no wait for them */
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_deterministic, config, 1);
  engine = create_with(config);
  expect(engine, GOCCIA_OK, "Date.now() + ' ' + new Date(0).getTimezoneOffset()", "0 0");
  lib.goccia_unref(evaluate(engine, "globalThis.first = Math.random(); globalThis.at = -1; setTimeout(() => { at = Date.now() }, 86400000)"));
  WORKS(goccia_run_pending, engine, 86400000 - 1);
  WORKS(goccia_pending_state, engine, &left, &due);
  if (left != GOCCIA_PENDING_WORK || due != 1) fail("the timer is state %d and due in %lld ms", left, (long long)due);
  WORKS(goccia_run_pending, engine, -1);
  expect(engine, GOCCIA_OK, "at", "0");
  expect(engine, GOCCIA_OK, "first", "0.8833108082136426");
  destroy(engine);
  /* a seed gives numbers of its own, which are the same on every machine */
  WORKS(goccia_config_new, &config);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_deterministic_seed, config, -1);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_deterministic_seed, config, INT64_C(9007199254740992));
  WORKS(goccia_config_set_deterministic, config, 1);
  WORKS(goccia_config_set_deterministic_seed, config, INT64_C(9007199254740991));
  engine = create_with(config);
  expect(engine, GOCCIA_OK, "Math.random() + ' ' + Math.random()", "0.1434526250083874 0.1904899463327181");
  destroy(engine);
}

/* ---- cases: fetch and modules ---- */

static void set_function(goccia_engine engine, const char *source,
                         goccia_status (*set)(goccia_engine, goccia_value, goccia_error **)) {
  goccia_error *error = NULL;
  goccia_value function = evaluate(engine, source);
  goccia_status status = set(engine, function, &error);
  if (status) fail_call("setting a function", 0, status, error);
  lib.goccia_unref(function);
}

/* the same for an error that a function throws when the program calls it, or a getter when the program reads it */
static void switches_named_by_calls(void) {
  static const char SWITCH[] = "compat-arguments-object";
  goccia_config *config = NULL;
  goccia_engine engine;
  goccia_value object, call, value;
  goccia_error *error = NULL;
  goccia_status status;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_engine_new, config, &engine);
  lib.goccia_config_free(config);
  object = evaluate(engine, "({ m() { return arguments.length; }, get g() { return arguments.length; },"
                            " n() { return missing; } });");
  WORKS(goccia_get, engine, object, SIZED("m"), &call);
  status = lib.goccia_call(engine, call, object, NULL, 0, &value, &error);
  if (status != GOCCIA_THROWN || strcmp(lib.goccia_error_feature(error, NULL), SWITCH))
    fail("the call ended with %d and names %s", status, lib.goccia_error_feature(error, NULL));
  lib.goccia_error_free(error);
  lib.goccia_unref(call);
  status = lib.goccia_get(engine, object, SIZED("g"), &value, &error);
  if (status != GOCCIA_THROWN || strcmp(lib.goccia_error_feature(error, NULL), SWITCH))
    fail("the getter ended with %d and names %s", status, lib.goccia_error_feature(error, NULL));
  lib.goccia_error_free(error);
  /* the error of a module that did not parse is kept, and thrown again by a function */
  set_function(engine, "((name) => name === 'app:/off.js' ? '\\nexport var x = 1;' : undefined)", lib.goccia_set_module_loader);
  expect(engine, GOCCIA_OK, "import('app:/off.js').catch((e) => { globalThis.kept = e; }); 1", "1");
  call = evaluate(engine, "() => { throw kept; };");
  status = lib.goccia_call(engine, call, object, NULL, 0, &value, &error);
  if (status != GOCCIA_THROWN || strcmp(lib.goccia_error_feature(error, NULL), "compat-var") || lib.goccia_error_line(error) != 2 ||
      !strstr(lib.goccia_error_file(error, NULL), "off.js"))
    fail("the call ended with %d, names %s and is at %s:%d", status, lib.goccia_error_feature(error, NULL),
         lib.goccia_error_file(error, NULL), lib.goccia_error_line(error));
  lib.goccia_error_free(error);
  lib.goccia_unref(call);
  WORKS(goccia_get, engine, object, SIZED("n"), &call);
  FAILS(GOCCIA_THROWN, goccia_call, engine, call, object, NULL, 0, &value);
  lib.goccia_unref(call);
  lib.goccia_unref(object);
  destroy(engine);
}

static int net_allows(goccia_engine engine, const char *url, const char *method, const char *address) {
  int32_t allowed = -1;
  WORKS(goccia_net_allows, engine, url, GOCCIA_NUL_TERMINATED, method, GOCCIA_NUL_TERMINATED, address,
        GOCCIA_NUL_TERMINATED, &allowed);
  return allowed;
}

static void set_text(goccia_engine engine, goccia_value object, const char *name, const char *text) {
  goccia_value value = text_value(engine, text);
  WORKS(goccia_set, engine, object, name, GOCCIA_NUL_TERMINATED, value);
  lib.goccia_unref(value);
}

/* a program's own client: the url it is given redirects to another one, which it asks about before it connects and
   before it makes a value of what came */
static goccia_status follow(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                            size_t count, goccia_value *result, goccia_error **error) {
  const char *place = "https://elsewhere.example/there";
  char *url;
  size_t length;
  (void)data, (void)self, (void)count;
  WORKS(goccia_to_text, engine, arguments[0], &url, &length);
  if (strstr(url, "/follow/on")) place = "https://api.example.org/there";
  lib.goccia_free(url);
  if (!net_allows(engine, place, "GET", "") || !net_allows(engine, place, "GET", "8.8.8.8"))
    return lib.goccia_throw_error(engine, SIZED("Error"), SIZED("a redirect to a place that is not allowed"), error);
  WORKS(goccia_new_object, engine, result);
  set_text(engine, *result, "url", place);
  set_text(engine, *result, "body", "from there");
  return GOCCIA_OK;
}

/* what a program that opens connections itself asks */
static void connections_of_the_program(void) {
  static const struct {
    int allowed;
    const char *url, *method, *address;
  } QUESTIONS[] = {
      {1, "https://api.example.com/x", "GET", ""},
      {1, "https://api.example.com/x", "GET", "8.8.8.8"},
      {1, "https://API.example.com:8443/", "DELETE", "2001:4860:4860::8888"},
      {0, "https://elsewhere.example/", "GET", ""},
      {0, "https://elsewhere.example/", "GET", "8.8.8.8"},
      {0, "https://secret.example.com/", "GET", ""},
      {1, "https://hooks.example.org/", "POST", ""},
      {0, "https://hooks.example.org/", "GET", ""},
      {0, "https://hooks.example.org/", "GET", "8.8.8.8"},
      {1, "https://api.example.com/", "GET", "10.1.2.3"},
      {0, "https://api.example.com/", "GET", "10.2.0.1"},
      {0, "https://api.example.com/", "GET", "127.0.0.1"},
      {0, "https://api.example.com/", "GET", "::1"},
      {0, "https://api.example.com/", "GET", "::ffff:127.0.0.1"},
      {0, "https://api.example.com/", "GET", "8.8.4.4"},
      {0, "https://api.example.com/", "GET", "api.example.com"},
      {1, "http://10.1.2.3/", "GET", ""},
      {1, "http://10.1.2.3/", "GET", "10.1.2.3"},
      {0, "http://10.1.2.3/", "GET", "8.8.8.8"},
      {0, "http://127.0.0.1/", "GET", ""},
      {0, "https://api.example.com:$1F90/", "GET", ""},
      {0, "https://a|b.example.com/", "GET", ""},
      {0, "https://elsewhere.example\\@api.example.com/", "GET", ""},
      {0, "ftp://api.example.com/", "GET", ""},
      {0, "//api.example.com/", "GET", ""},
      {0, "", "GET", ""},
  };
  goccia_config *config;
  goccia_engine engine;
  int32_t allowed;
  size_t i;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("*.example.com"));
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("POST hooks.example.org"));
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("10.1.0.0/16"));
  WORKS(goccia_config_deny, config, GOCCIA_CAPABILITY_NET, SIZED("secret.example.com"));
  WORKS(goccia_config_deny, config, GOCCIA_CAPABILITY_NET, SIZED("8.8.4.0/24"));
  engine = create_with(config);
  for (i = 0; i < sizeof QUESTIONS / sizeof *QUESTIONS; i++)
    if (net_allows(engine, QUESTIONS[i].url, QUESTIONS[i].method, QUESTIONS[i].address) != QUESTIONS[i].allowed)
      fail("%s %s at \"%s\" is %sallowed", QUESTIONS[i].method, QUESTIONS[i].url, QUESTIONS[i].address,
           QUESTIONS[i].allowed ? "not " : "");
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_net_allows, engine, SIZED("https://api.example.com/"), SIZED(""), SIZED(""), &allowed);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_net_allows, engine, SIZED("https://api.example.com/"), SIZED("TRACE"), SIZED(""), &allowed);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_net_allows, engine, SIZED("https://api.example.com/"), SIZED("patch"), SIZED(""), &allowed);
  destroy(engine);
  engine = create();
  if (net_allows(engine, "https://api.example.com/", "GET", "")) fail("an engine that may reach nothing reaches a host");
  destroy(engine);
}

static void fetch_from_the_program(void) {
  goccia_config *config;
  goccia_engine engine;
  goccia_value none = {0}, number;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("api.example.com"));
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("*.example.org"));
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("private"));
  WORKS(goccia_config_deny, config, GOCCIA_CAPABILITY_NET, SIZED("secret.example.org"));
  engine = create_with(config);
  WORKS(goccia_new_number, engine, 1, &number);
  FAILS(GOCCIA_REFUSED, goccia_set_fetch, engine, number);
  lib.goccia_unref(number);
  define(engine, "ask", promise_later, NULL);
  define(engine, "follow", follow, NULL);
  set_function(engine,
               "globalThis.asked = []; globalThis.show = async (...a) => { try { const r = await fetch(...a);"
               "  return [r.status, r.statusText, r.redirected, r.url, [...r.headers].join('|'), await r.text()].join() }"
               "  catch (e) { return `${e.name}: ${e.message}` } };"
               "globalThis.result = ''; globalThis.tell = (...a) => { result = ''; show(...a).then((t) => { result = t }) };"
               "((request) => { asked.push(request); const { pathname } = new URL(request.url);"
               "  if (pathname === '/plain') return {};"
               "  if (pathname === '/moved') return { url: 'https://api.example.org/there', body: new Uint8Array([111, 107]) };"
               "  if (pathname === '/outside') return { url: 'https://elsewhere.example/' };"
               "  if (pathname === '/denied') return { url: 'https://secret.example.org/' };"
               "  if (pathname === '/throws') throw new RangeError('no luck');"
               "  if (pathname === '/later') return ask(); if (pathname === '/secret') return { url: 'https://elsewhere.example/', secret: 1 };"
               "  if (pathname === '/ready') return ready; if (pathname.startsWith('/follow/')) return follow(request.url);"
               "  return { status: 201, statusText: 'Made', headers: [['x-a', request.headers.find(([n]) => n === 'x-b')?.[1] ?? 'none']],"
               "    body: request.method + ' ' + (request.body ? new TextDecoder().decode(request.body) : request.body) } })",
               lib.goccia_set_fetch);
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/x', { method: 'POST', body: 'hi', headers: { 'x-b': 'b' } }); 1", "1");
  expect(engine, GOCCIA_OK, "result", "201,Made,false,https://api.example.com/x,x-a,b,POST hi");
  expect(engine, GOCCIA_OK,
         "[asked.length, asked[0].redirect, asked[0].timeoutMs, asked[0].maxResponseBytes > 0, asked[0].signal instanceof AbortSignal,"
         " asked[0].signal.aborted].join()",
         "1,follow,0,true,true,false");
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/plain'); 1", "1");
  expect(engine, GOCCIA_OK, "result", "200,,false,https://api.example.com/plain,,");
  /* where the answer came from is judged as the request's own address is */
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/moved'); 1", "1");
  expect(engine, GOCCIA_OK, "result", "200,,true,https://api.example.org/there,,ok");
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/outside'); 1", "1");
  expect(engine, GOCCIA_OK, "result.slice(0, 16)", "PermissionDenied");
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/denied'); 1", "1");
  expect(engine, GOCCIA_OK, "result.slice(0, 16)", "PermissionDenied");
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/throws'); 1", "1");
  expect(engine, GOCCIA_OK, "result", "TypeError: fetch failed: RangeError: no luck");
  /* nothing asks the program for what the config does not allow, nor for a name that only "private" would */
  expect(engine, GOCCIA_OK, "asked = []; tell('https://elsewhere.example/'); tell('http://intranet/'); 1", "1");
  expect(engine, GOCCIA_OK, "asked.length + result.slice(0, 16)", "0PermissionDenied");
  /* a program that answers later, and a script that stops waiting */
  lib.goccia_unref(evaluate(engine, "asked = []; tell('https://api.example.com/later')"));
  WORKS(goccia_run_pending, engine, -1);
  WORKS(goccia_run_pending, engine, 0);
  expect_state(engine, GOCCIA_PENDING_WORK);
  number = evaluate(engine, "({ body: 'late' })");
  WORKS(goccia_promise_resolve, engine, answer.settler, number);
  lib.goccia_unref(number);
  lib.goccia_unref(answer.settler);
  expect(engine, GOCCIA_OK, "1", "1");
  expect(engine, GOCCIA_OK, "result", "200,,false,https://api.example.com/later,,late");
  lib.goccia_unref(evaluate(engine, "asked = []; globalThis.stop = new AbortController(); tell('https://api.example.com/later', { signal: stop.signal })"));
  WORKS(goccia_run_pending, engine, -1);
  lib.goccia_unref(evaluate(engine, "stop.abort(new Error('enough'))"));
  lib.goccia_unref(answer.settler);
  expect(engine, GOCCIA_OK, "asked[0].signal.aborted + ' ' + asked[0].signal.reason.message + ' ' + result", "true enough Error: enough");
  /* what the engine refuses, it reads without the script's help */
  expect(engine, GOCCIA_OK,
         "globalThis.seen = ''; globalThis.ready = Promise.resolve({ url: 'https://elsewhere.example/', secret: 1 });"
         "Object.defineProperty(Object.prototype, 'then', { configurable: true, get() { if (this.secret) seen += 'then '; } });"
         "const { constructor, then } = Promise.prototype;"
         "Object.defineProperty(Promise.prototype, 'constructor', { configurable: true, get() { if (this === ready) seen += 'constructor '; return constructor } });"
         "Promise.prototype.then = function (...a) { if (this === ready) seen += 'Promise '; return then.apply(this, a) };"
         "tell('https://api.example.com/secret'); 1",
         "1");
  expect(engine, GOCCIA_OK, "seen + result.slice(0, 16)", "PermissionDenied");
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/ready'); 1", "1");
  expect(engine, GOCCIA_OK, "seen + result.slice(0, 16)", "PermissionDenied");
  /* what the program refuses before it makes a value of it, a script never sees */
  expect(engine, GOCCIA_OK,
         "globalThis.bodies = []; Object.defineProperty(Object.prototype, 'body', { configurable: true, set(value) {"
         "  bodies.push(value); Object.defineProperty(this, 'body', { value }) } });"
         "tell('https://api.example.com/follow/out'); 1",
         "1");
  expect(engine, GOCCIA_OK, "bodies.length + ' ' + result",
         "0 TypeError: fetch failed: Error: a redirect to a place that is not allowed");
  expect(engine, GOCCIA_OK, "tell('https://api.example.com/follow/on'); 1", "1");
  expect(engine, GOCCIA_OK, "bodies.join() + ' ' + result",
         "from there 200,,true,https://api.example.org/there,,from there");
  /* a name that only "private" allows is refused, whatever address it has */
  if (net_allows(engine, "http://intranet/", "GET", "") || net_allows(engine, "http://intranet/", "GET", "10.0.0.1"))
    fail("a name that only \"private\" allows");
  WORKS(goccia_set_fetch, engine, none);
  destroy(engine);
}

/* `import("./<file>")` in a module of the directory */
static void expect_import(goccia_engine engine, const char *directory, const char *file, const char *wanted) {
  char name[4200], source[256];
  sprintf(name, "%s/main.mjs", directory);
  sprintf(source, "globalThis.got = ''; import('./%s').then((m) => { got = m.default }, (e) => { got = e.name })", file);
  WORKS(goccia_run, engine, name, GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED, GOCCIA_SOURCE_SCRIPT, NULL);
  expect(engine, GOCCIA_OK, "got", wanted);
}

/* each permission lets the script reach what it names, and no other */
static void what_a_script_may_reach(void) {
  static const char FILE_NAME[] = "library-test-import.js";
  goccia_config *config;
  goccia_engine engine;
  char directory[4096], path[4200];
  FILE *file;
  size_t i;
  if (!getcwd(directory, sizeof directory - 32)) fail("no working directory");
  for (i = 0; directory[i]; i++)
    if (directory[i] == '\\') directory[i] = '/';
  strcat(directory, "/build/library");
  sprintf(path, "%s/%s", directory, FILE_NAME);
  file = fopen(path, "wb");
  if (!file) fail("cannot write %s", path);
  fputs("export default 'read';", file);
  fclose(file);

  engine = create();
  expect_import(engine, directory, FILE_NAME, "PermissionDenied");
  expect(engine, GOCCIA_OK, "typeof FFI", "undefined");
  destroy(engine);

  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_READ, directory, GOCCIA_NUL_TERMINATED);
  engine = create_with(config);
  expect_import(engine, directory, FILE_NAME, "read");
  expect_import(engine, directory, "../library-test-import.js", "PermissionDenied");
  expect(engine, GOCCIA_OK, "typeof FFI", "undefined");
  expect(engine, GOCCIA_OK, "globalThis.got = ''; fetch('https://example.com/').catch((e) => { got = e.name }); 1", "1");
  expect(engine, GOCCIA_OK, "got", "PermissionDenied");
  destroy(engine);

  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow_all, config, GOCCIA_CAPABILITY_READ);
  WORKS(goccia_config_deny, config, GOCCIA_CAPABILITY_READ, path, GOCCIA_NUL_TERMINATED);
  engine = create_with(config);
  expect_import(engine, directory, FILE_NAME, "PermissionDenied");
  destroy(engine);

  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow_all, config, GOCCIA_CAPABILITY_READ);
  engine = create_with(config);
  expect_import(engine, directory, FILE_NAME, "read");
  destroy(engine);
  remove(path);

  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_FFI, directory, GOCCIA_NUL_TERMINATED);
  engine = create_with(config);
  expect(engine, GOCCIA_OK, "typeof FFI", "object");
  expect_import(engine, directory, FILE_NAME, "PermissionDenied");
  destroy(engine);
  /* what the FFI keeps for an engine counts against its memory limit, and no longer once the engine is freed: the
     types of the four together do not fit into one limit */
  for (i = 0; i < 4; i++) {
    WORKS(goccia_config_new, &config);
    WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_FFI, directory, GOCCIA_NUL_TERMINATED);
    WORKS(goccia_config_set_memory_limit, config, 32 << 20);
    engine = create_with(config);
    expect(engine, GOCCIA_OK, "for (let n = 0; n < 15000; n++) FFI.struct({ a: 'i32', b: 'i32' }); 1", "1");
    if (i == 3)
      expect(engine, GOCCIA_OK,
             "globalThis.room = [new ArrayBuffer(1 << 20)]; globalThis.got = '';"
             "try { for (let n = 0; n < 45000; n++) FFI.struct({ a: 'i32', b: 'i32' }) } catch (e) { room.length = 0; got = e.name } got",
             "RangeError");
    destroy(engine);
  }

  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow_all, config, GOCCIA_CAPABILITY_NET);
  engine = create_with(config);
  set_function(engine, "(() => ({ body: 'answered' }))", lib.goccia_set_fetch);
  expect(engine, GOCCIA_OK,
         "globalThis.got = []; for (const url of ['https://example.com/', 'http://127.0.0.1/'])"
         "  fetch(url).then((r) => r.text()).then((t) => { got.push(t) }, (e) => { got.push(e.name) }); 1",
         "1");
  expect(engine, GOCCIA_OK, "got.sort().join()", "PermissionDenied,answered");
  destroy(engine);
}

static const char *bytecode_path;

static void modules(void) {
  goccia_engine engine = create();
  struct log rejection = {0};
  goccia_value none = {0}, exports, value;
  uint8_t code[65536];
  size_t length = 0;
  exports = evaluate(engine, "({ add: (a, b) => a + b, version: 3, get late() { return globalThis.now } })");
  WORKS(goccia_define_module, engine, SIZED("app:tools"), exports);
  FAILS(GOCCIA_REFUSED, goccia_define_module, engine, SIZED("app:tools"), exports);
  FAILS(GOCCIA_REFUSED, goccia_define_module, engine, SIZED("./tools.js"), exports);
  FAILS(GOCCIA_REFUSED, goccia_define_module, engine, SIZED("goccia:tools"), exports);
  FAILS(GOCCIA_REFUSED, goccia_set_module_loader, engine, exports);
  WORKS(goccia_new_number, engine, 1, &value);
  FAILS(GOCCIA_REFUSED, goccia_define_module, engine, SIZED("app:number"), value);
  lib.goccia_unref(value);
  lib.goccia_unref(exports);
  /* the exports are what the object has when the module is first imported */
  lib.goccia_unref(evaluate(engine, "globalThis.now = 'then'"));
  expect(engine, GOCCIA_OK, "import { add, version, late } from 'app:tools'; globalThis.seen = [add(1, 2), version, late].join(); 1", "1");
  expect(engine, GOCCIA_OK, "seen", "3,3,then");
  /* a program that is in no file */
  define(engine, "ask", promise_later, NULL);
  set_function(engine,
               "globalThis.names = []; const files = { __proto__: null,"
               " 'app:/main.js': `import { b } from './lib/b.js'; globalThis.seen = b + 1;`,"
               " 'app:/lib/b.js': `export { c as b } from '../c.js';`, 'app:/c.js': 'export const c = 41;' };"
               "((name, importer) => { names.push(name + '<' + importer); if (name.startsWith('app:/later.js')) return ask();"
               "  if (name === 'app:/broken.js') throw new RangeError('no disk'); if (name === 'app:/odd.js') return 7;"
               "  if (name === 'app:/now.js') return Promise.resolve('export default 5'); return files[name]; })",
               lib.goccia_set_module_loader);
  expect(engine, GOCCIA_OK, "import 'app:/main.js'; 1", "1");
  expect(engine, GOCCIA_OK, "seen + ' ' + names.map((n) => n.split('<')[0]).join()", "42 app:/main.js,app:/lib/b.js,app:/c.js");
  expect(engine, GOCCIA_OK, "names[1].endsWith('<app:/main.js')", "true");
  expect(engine, GOCCIA_OK, "globalThis.fails = (n) => { seen = ''; import(n).then(() => { seen = 'loaded' }, (e) => { seen = e.name + ': ' + e.message }) };"
                            "fails('app:/broken.js'); 1", "1");
  expect(engine, GOCCIA_OK, "seen", "RangeError: no disk");
  expect(engine, GOCCIA_OK, "fails('app:/odd.js'); 1", "1");
  expect(engine, GOCCIA_OK, "seen.split(':')[0]", "TypeError");
  expect(engine, GOCCIA_OK, "fails('app:/nowhere.js'); 1", "1");
  expect(engine, GOCCIA_OK, "seen !== 'loaded' && seen !== ''", "true");
  expect(engine, GOCCIA_OK, "import('app:/now.js').then((m) => { seen = m.default }); 1", "1");
  expect(engine, GOCCIA_OK, "seen", "5");
  /* a module that comes later: goccia_run returns, and the import waits */
  lib.goccia_unref(evaluate(engine, "import { d } from 'app:/later.js'; globalThis.seen = d;"));
  value = evaluate(engine, "seen"); /* expect would wait for the module */
  expect_text(engine, value, SIZED("5"));
  lib.goccia_unref(value);
  value = text_value(engine, "export const d = 'came';");
  WORKS(goccia_promise_resolve, engine, answer.settler, value);
  lib.goccia_unref(value);
  lib.goccia_unref(answer.settler);
  while (length < 100) {
    goccia_pending left;
    WORKS(goccia_pending_state, engine, &left, NULL);
    if (left != GOCCIA_PENDING_WORK) break;
    WORKS(goccia_run_pending, engine, 1000);
    length++;
  }
  expect(engine, GOCCIA_OK, "seen", "came");
  /* one that fails later is the error that it fails with at once */
  expect(engine, GOCCIA_OK, "globalThis.late = () => { names.length = 0; seen = ''; import('app:/later.js?2').catch((e) => { seen = `${e.name}: ${e.message} ${e instanceof TypeError}` }) }; 1", "1");
  lib.goccia_unref(evaluate(engine, "late()"));
  value = evaluate(engine, "new TypeError('no disk')");
  WORKS(goccia_promise_reject, engine, answer.settler, value);
  lib.goccia_unref(value);
  lib.goccia_unref(answer.settler);
  expect(engine, GOCCIA_OK, "1", "1");
  expect(engine, GOCCIA_OK, "seen", "TypeError: no disk true");
  WORKS(goccia_set_module_loader, engine, none);
  expect(engine, GOCCIA_OK, "fails('app:/other.js'); names.length = 0; 1", "1");
  expect(engine, GOCCIA_OK, "names.length", "0");
  /* bytecode: none, and library-test.sh's file */
  if (lib.goccia_run_bytecode(engine, SIZED("x.gbc"), (const uint8_t *)"no bytecode", 11, NULL, NULL) == GOCCIA_OK)
    fail("text ran as bytecode");
  destroy(engine);
  /* made for the default language, which this engine has */
  WORKS(goccia_engine_new, NULL, &engine);
  if (bytecode_path) {
    FILE *file = fopen(bytecode_path, "rb");
    if (!file) fail("cannot read %s", bytecode_path);
    length = fread(code, 1, sizeof code, file);
    fclose(file);
    WORKS(goccia_run_bytecode, engine, SIZED("x.gbc"), code, length, NULL);
    expect(engine, GOCCIA_OK, "globalThis.fromBytecode", "42");
    /* its result is a rejected promise */
    WORKS(goccia_on_unhandled_rejection, engine, log_rejection, &rejection, NULL);
    WORKS(goccia_run_bytecode, engine, SIZED("x.gbc"), code, length, &value);
    expect_log(&rejection, "");
    expect_promise(engine, value, GOCCIA_PROMISE_REJECTED, "bytecode");
    lib.goccia_unref(value);
    run_all_pending(engine);
    expect_log(&rejection, "");
    WORKS(goccia_run_bytecode, engine, SIZED("x.gbc"), code, length, NULL);
    expect_log(&rejection, "rejection:bytecode;");
  }
  destroy(engine);
}

/* ---- cases: files in memory ---- */

/* the config is for the caller to finish: create_with() */
static goccia_config *config_with_files(int64_t max_bytes, int32_t max_entries) {
  goccia_config *config;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_memory_files, config, max_bytes, max_entries);
  return config;
}

static goccia_engine engine_with_memory(int64_t bytes) {
  goccia_config *config = config_with_files(0, 0);
  WORKS(goccia_config_set_memory_limit, config, bytes);
  return create_with(config);
}

static void write_file(goccia_engine engine, const char *path, const char *text) {
  WORKS(goccia_file_write, engine, path, GOCCIA_NUL_TERMINATED, (const uint8_t *)text, strlen(text));
}

static void expect_file(goccia_engine engine, const char *path, const char *wanted, size_t wanted_length) {
  uint8_t *content;
  size_t length;
  WORKS(goccia_file_read, engine, path, GOCCIA_NUL_TERMINATED, &content, &length);
  if (length != wanted_length || memcmp(content, wanted, length))
    fail("%s has %lu bytes and not %s", path, (unsigned long)length, wanted);
  lib.goccia_free(content);
}

static void expect_files(goccia_engine engine, const char *wanted) {
  goccia_value list;
  WORKS(goccia_file_list, engine, &list);
  expect_json(engine, list, wanted);
  lib.goccia_unref(list);
}

/* a function of the program's that uses the files while a script of the engine's runs */
static goccia_status shout(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                           size_t count, goccia_value *result, goccia_error **error) {
  char *path;
  uint8_t *content;
  size_t length, content_length, i;
  goccia_status status = lib.goccia_to_text(engine, arguments[0], &path, &length, error);
  (void)data, (void)self, (void)count;
  if (status) return status;
  status = lib.goccia_file_read(engine, path, length, &content, &content_length, error);
  if (!status) {
    for (i = 0; i < content_length; i++)
      if (content[i] >= 'a' && content[i] <= 'z') content[i] -= 'a' - 'A';
    status = lib.goccia_file_write(engine, path, length, content, content_length, error);
    lib.goccia_free(content);
  }
  lib.goccia_free(path);
  return status ? status : lib.goccia_file_list(engine, result, error);
}

/* a clean_up must not do this. While the engine ends the call harms nothing: a value's clean_up still has the files, and
   a callback's comes once the engine is gone */
struct last_write {
  goccia_engine engine;
  goccia_status status;
};

static void write_at_the_end(void *data) {
  struct last_write *last = data;
  last->status = lib.goccia_file_write(last->engine, SIZED("/end"), (const uint8_t *)"x", 1, NULL);
}

static void files_in_memory(void) {
  static goccia_engine engine;
  struct log audit = {0};
  struct last_write of_console, of_value;
  goccia_config *config;
  goccia_value value, exports;
  uint8_t *content = NULL;
  size_t length;
  char name[5 + 256];
  engine = create();
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/a"), (const uint8_t *)"x", 1);
  FAILS(GOCCIA_REFUSED, goccia_file_read, engine, SIZED("/a"), &content, &length);
  FAILS(GOCCIA_REFUSED, goccia_file_remove, engine, SIZED("/a"));
  FAILS(GOCCIA_REFUSED, goccia_file_list, engine, &value);
  destroy(engine);
  WORKS(goccia_config_new, &config);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_memory_files, config, -1, 0);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_config_set_memory_files, config, 0, -1);
  lib.goccia_config_free(config);

  engine = create_with(config_with_files(100, 5));
  WORKS(goccia_on_audit, engine, log_audit, &audit, NULL);
  expect_files(engine, "[]");
  write_file(engine, "/data/a.txt", "one");
  write_file(engine, "b.txt", "");
  WORKS(goccia_file_write, engine, SIZED("/data/sub/../c"), (const uint8_t *)"\0\xff", 2);
  expect_files(engine, "[\"/b.txt\",\"/data/a.txt\",\"/data/c\"]");
  expect_file(engine, "data/a.txt", "one", 3);
  expect_file(engine, "/b.txt", "", 0);
  expect_file(engine, "/../data/./c", "\0\xff", 2);
  FAILS(GOCCIA_REFUSED, goccia_file_read, engine, SIZED("/nowhere"), &content, &length);
  FAILS(GOCCIA_REFUSED, goccia_file_read, engine, SIZED("/data"), &content, &length);
  if (content || length) fail("a failed goccia_file_read gave %lu bytes", (unsigned long)length);
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/data"), (const uint8_t *)"x", 1);
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/b.txt/c"), (const uint8_t *)"x", 1);
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/a\0b"), (const uint8_t *)"x", 1);
  FAILS(GOCCIA_REFUSED, goccia_file_remove, engine, SIZED("/nowhere"));
  FAILS(GOCCIA_REFUSED, goccia_file_remove, engine, SIZED("/"));
  /* the limits: b.txt, data and its two files are 4 entries. What is refused leaves the old file, and no directory */
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/data/a.txt"), (const uint8_t *)ARITHMETIC, 101);
  expect_file(engine, "/data/a.txt", "one", 3);
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/new/file"), (const uint8_t *)"x", 1);
  expect(engine, GOCCIA_OK, "import fs from 'fs'; String(fs.existsSync('/new'))", "false");
  write_file(engine, "/fifth", "");
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, SIZED("/sixth"), (const uint8_t *)"x", 1);
  expect(engine, GOCCIA_OK,
         "import fs from 'fs'; globalThis.codes = ''; for (const [name, text] of [['/sixth', ''], ['/fifth', 'x'.repeat(101)]])"
         " try { fs.writeFileSync(name, text) } catch (e) { codes += e.code + ';' } 1", "1");
  expect(engine, GOCCIA_OK, "codes", "ENOSPC;ENOSPC;");
  WORKS(goccia_file_remove, engine, SIZED("/data"));
  expect_files(engine, "[\"/b.txt\",\"/fifth\"]");
  /* a name has 255 UTF-16 code units at most, and a refused one leaves no directory */
  memcpy(name, "/new/", 5);
  memset(name + 5, 'n', 256);
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, name, 5 + 256, (const uint8_t *)"x", 1);
  expect(engine, GOCCIA_OK, "import fs from 'fs'; String(fs.existsSync('/new'))", "false");
  WORKS(goccia_file_write, engine, name, 5 + 255, (const uint8_t *)"x", 1);
  WORKS(goccia_file_remove, engine, SIZED("/new"));
  WORKS(goccia_file_write, engine, SIZED("/b.txt"), (const uint8_t *)ARITHMETIC, 100);
  WORKS(goccia_file_remove, engine, SIZED("/b.txt"));
  /* a path that leaves the root is a decision about the script, and none when it is the program's */
  expect_log(&audit, "");
  expect(engine, GOCCIA_OK, "import fs from 'fs'; fs.existsSync('../fifth') ? 1 : 0", "1");
  if (!strstr(audit.text, "../fifth")) fail("the audit of a path outside the root is: %s", audit.text);
  destroy(engine);

  /* what the script and the program each write, the other one reads, and imports come from the files */
  audit.text[0] = 0;
  engine = create_with(config_with_files(0, 0));
  WORKS(goccia_on_audit, engine, log_audit, &audit, NULL);
  define(engine, "shout", shout, NULL);
  write_file(engine, "/lib/words.js", "import { end } from './end.js'; export const hello = 'hello' + end;");
  write_file(engine, "/lib/end.js", "export const end = '!';");
  write_file(engine, "/data.json", "{\"n\": 41}");
  exports = evaluate(engine, "({ one: 1 })");
  WORKS(goccia_define_module, engine, SIZED("app:tools"), exports);
  lib.goccia_unref(exports);
  set_function(engine, "((name) => name === 'app:/later.js' ? 'export const later = 3' : undefined)",
               lib.goccia_set_module_loader);
  expect(engine, GOCCIA_OK,
         "import { hello } from './lib/words.js'; import data from '/data.json' with { type: 'json' }; import { one } from 'app:tools';"
         "import { later } from 'app:/later.js'; import { writeFileSync } from 'fs';"
         "writeFileSync('said', [hello, data.n, one, later].join(' ')); globalThis.listed = shout('/said').join(); 1",
         "1");
  expect_file(engine, "/said", "HELLO! 41 1 3", 13);
  expect(engine, GOCCIA_OK, "listed", "/data.json,/lib/end.js,/lib/words.js,/said");
  /* the program's paths are no decisions about the script while that runs either */
  expect(engine, GOCCIA_OK, "shout('/../said').length", "4");
  if (strstr(audit.text, "said")) fail("the audit of the program's own path is: %s", audit.text);
  expect(engine, GOCCIA_OK, "import { $ } from 'goccia'; $`cat /said | wc -c`.text().then((t) => { globalThis.count = t.trim() }); 1", "1");
  expect(engine, GOCCIA_OK, "count", "13");
  WORKS(goccia_run, engine, SIZED("/lib/main.js"), SIZED("import { end } from './end.js'; globalThis.near = end;"),
        GOCCIA_SOURCE_AUTOMATIC, NULL);
  expect(engine, GOCCIA_OK, "near", "!");
  /* a module runs again under its name. A later import gets the new one, and an earlier importer keeps the old one */
  write_file(engine, "/again.mjs", "");
  write_file(engine, "/counted.mjs", "globalThis.counted = (globalThis.counted ?? 0) + 1");
  WORKS(goccia_run, engine, SIZED("/again.mjs"), SIZED("import './counted.mjs'; export const text = 'one'"),
        GOCCIA_SOURCE_AUTOMATIC, NULL);
  WORKS(goccia_run, engine, SIZED("/first.mjs"), SIZED("import { text } from './again.mjs'; globalThis.first = () => text"),
        GOCCIA_SOURCE_AUTOMATIC, NULL);
  WORKS(goccia_run, engine, SIZED("/again.mjs"), SIZED("import './counted.mjs'; export const text = 'two'"),
        GOCCIA_SOURCE_AUTOMATIC, NULL);
  expect(engine, GOCCIA_OK, "import { text } from '/again.mjs'; [text, first(), counted].join()", "two,one,1");
  WORKS(goccia_file_remove, engine, SIZED("/again.mjs"));
  WORKS(goccia_file_remove, engine, SIZED("/counted.mjs"));
  expect_held(engine, 0);
  of_console.engine = of_value.engine = engine;
  of_console.status = of_value.status = GOCCIA_TIMEOUT;
  WORKS(goccia_on_console, engine, log_console, &of_console, write_at_the_end);
  value = evaluate(engine, "globalThis.tied = {}; tied");
  WORKS(goccia_attach, engine, value, &engine, &of_value, write_at_the_end);
  lib.goccia_unref(value);
  destroy(engine);
  if (of_value.status != GOCCIA_OK || of_console.status != GOCCIA_ENGINE_ENDED)
    fail("goccia_file_write in the clean_up of a value and of a callback: %d and %d", of_value.status, of_console.status);

  /* what the files hold is beside the memory limit */
  engine = engine_with_memory(16 << 20);
  content = calloc(1, 32 << 20);
  if (!content) fail("no memory");
  WORKS(goccia_file_write, engine, SIZED("/large"), content, 32 << 20);
  free(content);
  expect(engine, GOCCIA_OK, "import fs from 'fs'; globalThis.size = fs.statSync('/large').size; 1", "1");
  expect(engine, GOCCIA_OK, "size", "33554432");
  /* a path has 8192 UTF-16 code units at most, and a refused one leaves no directory */
  content = malloc(8196);
  if (!content) fail("no memory");
  for (length = 0; length < 8196; length++) content[length] = length % 4 ? 'd' : '/';
  FAILS(GOCCIA_REFUSED, goccia_file_write, engine, (const char *)content, 8193 + 1, (const uint8_t *)"x", 1);
  expect(engine, GOCCIA_OK, "import fs from 'fs'; String(fs.existsSync('/ddd'))", "false");
  WORKS(goccia_file_write, engine, (const char *)content, 8192, (const uint8_t *)"x", 1);
  free(content);
  destroy(engine);

  config = config_with_files(0, 0);
  WORKS(goccia_config_set_deterministic, config, 1);
  engine = create_with(config);
  write_file(engine, "/a", "x");
  expect(engine, GOCCIA_OK, "import fs from 'fs'; fs.writeFileSync('/b', ''); globalThis.times = ['/a', '/b', '/'].map((p) => fs.statSync(p).mtimeMs).join(); 1", "1");
  expect(engine, GOCCIA_OK, "times", "0,0,0");
  destroy(engine);
}

static goccia_status hear_once(goccia_engine engine, void *data, const char *event, size_t length, goccia_error **error) {
  (void)event, (void)length;
  ++*(int *)data;
  return lib.goccia_on_audit(engine, NULL, NULL, NULL, error);
}

/* what a script starts with runScript: an engine of its own inside the script's */
static void expect_nested(goccia_engine engine, const char *child, const char *field, const char *wanted) {
  char source[256];
  write_file(engine, "/child.js", child);
  sprintf(source, "import { runScript } from 'goccia'; globalThis.got = String(runScript('/child.js').%s).trim(); 1", field);
  expect(engine, GOCCIA_OK, source, "1");
  expect(engine, GOCCIA_OK, "got", wanted);
}

/* asks the engine whose script waits for a nested run for one more */
static goccia_status run_from_audit(goccia_engine engine, void *data, const char *event, size_t length,
                                    goccia_error **error) {
  goccia_value none = {0};
  (void)event, (void)length, (void)error;
  *(goccia_status *)data = lib.goccia_call(engine, shared.value, none, NULL, 0, NULL, NULL);
  return GOCCIA_OK;
}

/* the limits of runScript and the shell: which of them the program's call returns, and which a script or its caller
   is told */
static void limits_of_nested_runs(void) {
  static const char DEEPER[] =
      "import { runScript } from 'goccia'; import fs from 'fs'; fs.appendFileSync('/depth', '.');"
      "if (fs.readFileSync('/depth', 'utf8').length === 32) await fetch('https://elsewhere.example/').catch(() => {});"
      "let r; try { r = runScript('/child.js') } catch (e) { r = { failureKind: e.name, stderr: '' } }"
      "if (!r.ok) fs.writeFileSync('/end', r.failureKind + ' ' + r.stderr.trim());";
  goccia_engine engine;
  goccia_status status = GOCCIA_OK;
  uint8_t *depth, *end;
  size_t length, end_length;
  /* no room for files of its own ends a nested run alone, and the shell's limits do too */
  engine = create_with(config_with_files(0, 2));
  write_file(engine, "/other.js", "1");
  expect_nested(engine, "import { runScript } from 'goccia'; try { runScript('/other.js', { sandbox: true }) } catch {}",
                "failureKind", "resource-limit");
  expect_nested(engine, "import { $ } from 'goccia'; try { await $(`echo ${'x'.repeat(1 << 18)}`) } catch {}", "failureKind",
                "resource-limit");
  expect(engine, GOCCIA_SANDBOX_LIMIT, "import { $ } from 'goccia'; try { await $(`echo ${'x'.repeat(1 << 18)}`) } catch {}",
         "shell command line limit exceeded");
  destroy(engine);
  /* the run inside 32 others that asks for one more ends alone. Outside Linux x64 the thread's stack or the address
     space can end first, which its caller is told too */
  engine = create_with(config_with_files(0, 0));
  expect_nested(engine, DEEPER, "ok", "true");
  WORKS(goccia_file_read, engine, SIZED("/depth"), &depth, &length);
  WORKS(goccia_file_read, engine, SIZED("/end"), &end, &end_length);
  if (length == 32) expect_file(engine, "/end", "resource-limit sandbox runScript nesting limit exceeded", 55);
  else if (length < 8 || length > 32) fail("runScript went %lu deep: %.*s", (unsigned long)length, (int)end_length, (char *)end);
#if defined(__linux__) && defined(__x86_64__)
  if (length != 32) fail("runScript went %lu deep, not 32: %.*s", (unsigned long)length, (int)end_length, (char *)end);
#endif
  printf("  runScript went %lu deep\n", (unsigned long)length);
  lib.goccia_free(depth);
  lib.goccia_free(end);
  if (length < 32) {
    destroy(engine);
    return;
  }
  /* a callback in the 32nd that has the outermost script's engine ask is where the program sees it. The call is one
     engine's inside another's */
  WORKS(goccia_file_remove, engine, SIZED("/depth"));
  shared.value = evaluate(engine, "import { runScript } from 'goccia'; (() => { try { runScript('/child.js') } catch {} })");
  WORKS(goccia_on_audit, engine, run_from_audit, &status, NULL);
  expect(engine, GOCCIA_SANDBOX_LIMIT, "import { runScript } from 'goccia'; try { runScript('/child.js') } catch {} globalThis.after = 1",
         "sandbox runScript nesting limit exceeded");
  if (status != GOCCIA_SANDBOX_LIMIT) fail("the callback's call gave %d", status);
  expect(engine, GOCCIA_OK, "typeof after", "undefined");
  lib.goccia_unref(shared.value);
  destroy(engine);
}

static void runs_inside_a_script(void) {
  struct log console = {0}, audit = {0};
  goccia_config *config;
  goccia_engine engine;
  goccia_value value, none = {0};
  goccia_status status;
  goccia_error *error;
  pthread_t thread;
  uint64_t ticket;
  int heard = 0, stalls = 0;
  config = config_with_files(0, 0);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("api.example.com"));
  WORKS(goccia_config_set_instruction_limit, config, 3000000);
  engine = create_with(config);
  define(engine, "add", add, NULL);
  WORKS(goccia_on_console, engine, log_console, &console, NULL);
  WORKS(goccia_on_audit, engine, log_audit, &audit, NULL);
  /* its lines are its caller's, and it has what the config says and none of what the engine was given */
  expect_nested(engine, "console.log('from the child')", "stdout", "from the child");
  expect_log(&console, "");
  expect_nested(engine, "var old = typeof add; old + 1", "result", "undefined1");
  expect_nested(engine, "import { runScript } from 'goccia'; import fs from 'fs'; fs.writeFileSync('/inner.js', '6 * 7'); globalThis.r = runScript('/inner.js').result; console.log(r)",
                "stdout", "42");
  /* a limit ends it alone */
  expect_nested(engine, "try { for (;;) {} } catch {}", "failureKind", "resource-limit");
  /* its requests: the function of the program's belongs to its caller. The net capability is its caller's too */
  audit.text[0] = 0;
  expect_nested(engine, "fetch('https://elsewhere.example/').catch((e) => console.log(e.name))", "stdout", "PermissionDenied");
  if (!strstr(audit.text, "elsewhere.example")) fail("the audit of a nested run's fetch is: %s", audit.text);
  set_function(engine, "globalThis.asked = 0; (() => { asked++; return {} })", lib.goccia_set_fetch);
  expect_nested(engine, "fetch('https://api.example.com/').catch((e) => console.log(e.name + (e.message.includes('the program answers fetch') ? '!' : e.message)))",
                "stdout", "TypeError!");
  expect(engine, GOCCIA_OK, "fetch('https://api.example.com/').then((r) => { asked += r.status }); 1", "1");
  expect(engine, GOCCIA_OK, "asked", "201");
  /* the same with files of its own, and from the shell */
  write_file(engine, "/child.js", "fetch('https://api.example.com/').catch((e) => console.log(e.name))");
  expect(engine, GOCCIA_OK,
         "import { runScript } from 'goccia'; const r = runScript('/child.js', { sandbox: true, copy: ['/child.js'] });"
         "globalThis.got = r.ok + r.stdout.trim(); 1",
         "1");
  expect(engine, GOCCIA_OK, "got", "trueTypeError");
  expect(engine, GOCCIA_OK, "import { $ } from 'goccia'; $`goccia /child.js`.text().then((t) => { globalThis.got = t.trim() }); 1", "1");
  expect(engine, GOCCIA_OK, "got", "TypeError");
  expect(engine, GOCCIA_OK, "asked", "201");
  /* a callback that fails in it ends its caller too, with the callback's status */
  audit.answer = 1003;
  write_file(engine, "/child.js", "try { await fetch('https://elsewhere.example/') } catch {}");
  expect(engine, 1003, "import { runScript } from 'goccia'; try { runScript('/child.js') } catch {} globalThis.after = 1; 1", "");
  audit.answer = 0;
  expect(engine, GOCCIA_OK, "typeof after", "undefined");
  /* one that takes itself away in it is told no more */
  WORKS(goccia_on_audit, engine, hear_once, &heard, NULL);
  expect_nested(engine, "const names = []; for (const n of [1, 2]) try { await fetch('https://elsewhere.example/') }"
                        " catch (e) { names.push(e.name) } console.log(names.join())",
                "stdout", "PermissionDenied,PermissionDenied");
  if (heard != 1) fail("an audit callback that took itself away was told %d times", heard);
  destroy(engine);
  /* no room for files of its own ends its caller, whichever call that is in */
  engine = create_with(config_with_files(0, 2));
  write_file(engine, "/child.js", "1");
  write_file(engine, "/other.js", "1");
  value = evaluate(engine, "import { runScript } from 'goccia'; globalThis.isolate = () => { try { runScript('/child.js', { sandbox: true }) } catch {} globalThis.after = 1; }; isolate");
  expect(engine, GOCCIA_SANDBOX_LIMIT, "isolate()", "sandbox node quota exhausted");
  FAILS(GOCCIA_SANDBOX_LIMIT, goccia_call, engine, value, none, NULL, 0, NULL);
  expect(engine, GOCCIA_OK, "typeof after", "undefined");
  /* and a stop after it is a stop */
  WORKS(goccia_make_stoppable, engine, &ticket);
  if (lib.goccia_stop(engine, ticket) != GOCCIA_OK) fail("goccia_stop failed");
  FAILS_ONCE(GOCCIA_STOPPED, goccia_call, engine, value, none, NULL, 0, NULL);
  lib.goccia_unref(value);
  destroy(engine);
  /* a stop ends both */
  engine = create_with(config_with_files(0, 0));
  write_file(engine, "/child.js", "try { for (;;) {} } catch {}");
  shared.engine = engine;
  WORKS(goccia_make_stoppable, engine, &shared.ticket);
  start(&thread, stop_soon, NULL);
  status = lib.goccia_run(engine, SIZED("/main.js"),
                          SIZED("import { runScript } from 'goccia'; try { runScript('/child.js') } catch {} for (;;) {}"),
                          GOCCIA_SOURCE_AUTOMATIC, NULL, &error);
  THREADS(pthread_join(thread, NULL));
  if (status != GOCCIA_STOPPED) fail("a stop inside a nested run gave %d", status);
  lib.goccia_error_free(error);
  expect_nested(engine, "1 + 1", "result", "2");
  destroy(engine);
  /* it has the time that its caller has left, but for a part of it. On a machine that stalls the caller can use that up
     too */
  do {
    config = config_with_files(0, 0);
    WORKS(goccia_config_set_time_limit, config, 1000);
    engine = create_with(config);
    write_file(engine, "/child.js", "for (;;) {}");
    error = NULL;
    status = lib.goccia_run(engine, SIZED("/main.js"),
                            SIZED("import { runScript } from 'goccia'; globalThis.got = runScript('/child.js').failureKind"),
                            GOCCIA_SOURCE_AUTOMATIC, NULL, &error);
    if (status == GOCCIA_OK) expect(engine, GOCCIA_OK, "got", "timeout");
    else if (status != GOCCIA_TIMEOUT) fail("a nested run without an end gave %d", status);
    else if (++stalls == 5) fail("the caller of a nested run never had time of its own left");
    lib.goccia_error_free(error);
    destroy(engine);
  } while (status != GOCCIA_OK);
}

static long long now_ms(void) {
  struct timespec t;
  if (clock_gettime(CLOCK_MONOTONIC, &t)) fail("clock_gettime");
  return (long long)t.tv_sec * 1000 + t.tv_nsec / 1000000;
}

/* the status of a script that starts /child.js without end, and how often that began */
static unsigned long without_end(goccia_config *config, const char *child, goccia_status wanted) {
  static const char LOOP[] = "import { runScript } from 'goccia'; for (;;) try { runScript('/child.js') } catch {}";
  goccia_engine engine = create_with(config);
  goccia_status status;
  goccia_error *error;
  uint8_t *began;
  size_t times;
  write_file(engine, "/child.js", child);
  status = lib.goccia_run(engine, SIZED("/main.js"), SIZED(LOOP), GOCCIA_SOURCE_AUTOMATIC, NULL, &error);
  if (status != wanted) fail("nested runs without end gave %d, not %d", status, wanted);
  lib.goccia_error_free(error);
  WORKS(goccia_file_read, engine, SIZED("/began"), &began, &times);
  lib.goccia_free(began);
  /* the engine goes on, with new limits for the next call */
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  destroy(engine);
  return (unsigned long)times;
}

/* a callback that a nested run brings about makes a value of the script's own engine */
struct room {
  size_t bytes;
  goccia_status status;
};

static goccia_status make_values(goccia_engine engine, void *data, const char *event, size_t length, goccia_error **error) {
  struct room *room = data;
  goccia_value value = {0};
  char *text = malloc(room->bytes);
  (void)event, (void)length, (void)error;
  if (!text) fail("no memory");
  memset(text, 'x', room->bytes);
  room->status = lib.goccia_new_string(engine, text, room->bytes, &value, NULL);
  free(text);
  lib.goccia_unref(value);
  return GOCCIA_OK;
}

/* the config's limits hold for a script and all that it starts together */
static void limits_of_the_whole(void) {
  static const char BEGAN[] = "import fs from 'fs'; fs.appendFileSync('/began', '.');";
  static const char HOLDS[] =
      "import { runScript } from 'goccia'; import fs from 'fs'; fs.appendFileSync('/began', '.');"
      "const held = new Array(100000).fill(1); let r; try { r = runScript('/child.js') } catch (e) { r = { failureKind: e.name } }"
      "if (!r.ok) fs.writeFileSync('/end', r.failureKind); held.length";
  goccia_config *config;
  goccia_engine engine;
  struct room room = {4 << 20, GOCCIA_STOPPED};
  char child[512];
  long long before;
  unsigned long times;
  uint8_t *content;
  size_t length;
  int i, tries;
  for (i = 0; i < 2; i++) {
    /* many short runs, and runs that never end */
    sprintf(child, "%s for (let n = 0; %s; n++);", BEGAN, i ? "true" : "n < 10000");
    /* the second run that never ends gets about 160 ms, and a machine can pause for longer than that: measure again */
    for (tries = times = 0; times < 2; tries++) {
      if (tries == (i ? 5 : 1)) fail("%lu nested runs began in 1000 ms, at try %d", times, tries);
      config = config_with_files(0, 0);
      WORKS(goccia_config_set_time_limit, config, 1000);
      before = now_ms();
      times = without_end(config, child, GOCCIA_TIMEOUT);
      before = now_ms() - before;
      if (before < 900 || before > 3000) fail("a call with a limit of 1000 ms took %lld ms", before);
    }
    config = config_with_files(0, 0);
    WORKS(goccia_config_set_instruction_limit, config, 2000000);
    times = without_end(config, child, GOCCIA_INSTRUCTION_LIMIT);
    /* each short one takes 10000 at least */
    if (times < 2 || times > 200) fail("%lu nested runs began within 2000000 instructions", times);
    printf("  %lu runs within 2000000 instructions\n", times);
  }
  /* runs inside each other that each hold about 1 MB and wait for the next: the last one finds nothing left. What they
     held is free again after them */
  engine = engine_with_memory(16 << 20);
  for (i = 0; i < 2; i++) {
    expect_nested(engine, HOLDS, "ok", "true");
    WORKS(goccia_file_read, engine, SIZED("/began"), &content, &length);
    lib.goccia_free(content);
    if (length < 3 || length > 15) fail("%lu runs that each hold 1 MB fit into 16 MB", (unsigned long)length);
    printf("  %lu runs inside each other within 16 MB\n", (unsigned long)length);
    expect_file(engine, "/end", "resource-limit", 14);
    WORKS(goccia_file_remove, engine, SIZED("/began"));
    WORKS(goccia_file_remove, engine, SIZED("/end"));
  }
  /* a callback in a nested run can use, in the script's own engine, what is free then */
  WORKS(goccia_on_audit, engine, make_values, &room, NULL);
  expect_nested(engine, "const held = new Array(400000).fill(1); await fetch('https://elsewhere.example/').catch(() => {}); held.length",
                "ok", "true");
  if (room.status != GOCCIA_OK) fail("a text of 4 MB beside a nested run gave %d", room.status);
  room.bytes = 14 << 20;
  expect_nested(engine, "const held = new Array(400000).fill(1); await fetch('https://elsewhere.example/').catch(() => {}); held.length",
                "ok", "true");
  if (room.status != GOCCIA_THROWN) fail("a text of 14 MB beside a nested run within 16 MB gave %d", room.status);
  destroy(engine);
}

/* ---- cases: the program's own memory ---- */

/* a line that the program keeps, charged with what malloc adds */
struct kept_line {
  struct kept_line *next;
  char text[];
};

struct kept {
  struct kept_line *last;
  size_t bytes, lines;
  /* what fitted right after a refused charge: values, and smaller charges */
  size_t notes, smaller;
  /* values that were refused after a charge that the program dropped */
  size_t values;
  /* what the last charge that was refused returned */
  goccia_status refused;
  /* a refusal is not told to the script; with 2, a value as large as the line is asked for after it */
  int swallow;
};

static goccia_status keep(goccia_engine engine, struct kept *kept, const char *text, size_t length, goccia_error **error) {
  size_t bytes = sizeof(struct kept_line) + length + 1 + 16;
  struct kept_line *line;
  goccia_status status = lib.goccia_charge_host_memory(engine, (int64_t)bytes, error);
  if (status) {
    goccia_value note, thrown;
    kept->refused = status;
    if (kept->swallow) {
      lib.goccia_error_free(*error);
      *error = NULL;
      if (kept->swallow == 2) {
        status = lib.goccia_new_bytes(engine, (const uint8_t *)text, length, &note, NULL);
        kept->values++;
        if (status != GOCCIA_THROWN && status != GOCCIA_MEMORY_LIMIT)
          fail("value %lu, as large as the refused line, gave %d", (unsigned long)kept->values, status);
      }
      return GOCCIA_OK;
    }
    /* what fits after it is no answer to the refusal: a value in its error, one that the script never sees, and a
       smaller charge (keep_until_the_limit leaves room for them, since a refused value counts as a refusal) */
    lib.goccia_error_value(*error, &thrown);
    if (lib.goccia_new_bytes(engine, (const uint8_t *)text, 100, &note, NULL) == GOCCIA_OK) {
      if (lib.goccia_set(engine, thrown, SIZED("note"), note, NULL) == GOCCIA_OK) kept->notes++;
      lib.goccia_unref(note);
    }
    if (lib.goccia_new_bytes(engine, (const uint8_t *)text, 5000, &note, NULL) == GOCCIA_OK) lib.goccia_unref(note);
    if (lib.goccia_charge_host_memory(engine, 10, NULL) == GOCCIA_OK) kept->smaller++;
    return status;
  }
  if (kept->bytes > 64 << 20) fail("no charge was refused");
  if (!(line = malloc(bytes - 16))) fail("no memory");
  memcpy(line->text, text, length + 1);
  line->next = kept->last;
  kept->last = line;
  kept->bytes += bytes;
  kept->lines++;
  return GOCCIA_OK;
}

static void drop_lines(struct kept *kept) {
  struct kept_line *next;
  for (; kept->last; kept->last = next) {
    next = kept->last->next;
    free(kept->last);
  }
  memset(kept, 0, sizeof *kept);
}

static goccia_status keep_console(goccia_engine engine, void *data, const char *method, size_t method_length,
                                  const char *line, size_t length, goccia_error **error) {
  (void)method, (void)method_length;
  return keep(engine, data, line, length, error);
}

/* keepText(text) */
static goccia_status keep_text(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                               size_t count, goccia_value *result, goccia_error **error) {
  char *text;
  size_t length;
  goccia_status status;
  (void)self, (void)count, (void)result;
  status = lib.goccia_to_text(engine, arguments[0], &text, &length, error);
  if (status) return status;
  status = keep(engine, data, text, length, error);
  lib.goccia_free(text);
  return status;
}

struct answers {
  goccia_engine other;
  /* of a run that has ended */
  goccia_error *kept;
  /* makes garbage and has it collected */
  goccia_value litter;
};

/* what a callback of the console or a function returns for each word */
static goccia_status answer_word(goccia_engine engine, struct answers *answers, const char *word, goccia_error **error) {
  goccia_value value = {0};
  goccia_status status = GOCCIA_OK;
  if (!strcmp(word, "error")) status = lib.goccia_throw_error(engine, SIZED("TypeError"), SIZED("no such stream"), error);
  if (!strcmp(word, "value")) {
    WORKS(goccia_new_number, engine, 7, &value);
    status = lib.goccia_throw(engine, value, error);
  }
  if (!strcmp(word, "nothing")) return GOCCIA_THROWN;
  if (!strcmp(word, "reason")) {
    lib.goccia_fail(SIZED("not thrown"), error);
    return GOCCIA_THROWN;
  }
  if (!strcmp(word, "stop")) return lib.goccia_fail(SIZED("the stream is closed"), error);
  if (!strcmp(word, "other"))
    return lib.goccia_run(answers->other, SIZED("other.js"), SIZED("throw new RangeError('from there')"),
                          GOCCIA_SOURCE_AUTOMATIC, NULL, error);
  if (!strcmp(word, "kept")) {
    *error = answers->kept;
    answers->kept = NULL;
    return GOCCIA_THROWN;
  }
  if (!strcmp(word, "charge")) return lib.goccia_charge_host_memory(engine, INT64_MAX, error);
  /* the error lives over collections and other values */
  WORKS(goccia_call, engine, answers->litter, value, NULL, 0, NULL);
  return status;
}

static goccia_status answer_console(goccia_engine engine, void *data, const char *method, size_t method_length,
                                    const char *line, size_t length, goccia_error **error) {
  (void)method, (void)method_length, (void)length;
  return answer_word(engine, data, line, error);
}

static goccia_status answer_call(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                                 size_t count, goccia_value *result, goccia_error **error) {
  char *word;
  size_t length;
  goccia_status status;
  (void)self, (void)count, (void)result;
  WORKS(goccia_to_text, engine, arguments[0], &word, &length);
  status = answer_word(engine, data, word, error);
  lib.goccia_free(word);
  return status;
}

/* charges 12 MB while another run holds memory of the same limit */
static goccia_status charge_in_audit(goccia_engine engine, void *data, const char *event, size_t length, goccia_error **error) {
  (void)event, (void)length, (void)error;
  *(goccia_status *)data = lib.goccia_charge_host_memory(engine, 12 << 20, NULL);
  return GOCCIA_OK;
}

#define KEEPS_ON(call)                                                                                      \
  "globalThis.line = 'x'.repeat(100000); globalThis.shorter = 'x'.repeat(50000); globalThis.count = 0; globalThis.caught = '';"                    \
  "try { for (;;) { " call "; count++ } } catch (e) { caught = e.name + ' ' + (e instanceof RangeError) + ' ' + (e.note?.length ?? 100) }" \
  "caught"

/* what a script does with each refusal, over and over, `call` being console.log or a function of the program's: it lets go
   of nothing */
static const char *const AGAIN[] = {
    "for (let i = 0; i < 1000; i++) try { %s(line) } catch {}",
    "for (let i = 0; i < 1000; i++) { try { %s(line) } catch {} Goccia.gc() }",
    "for (let i = 0; i < 1000; i++) try { %s(i % 2 ? line : shorter) } catch {}",
    "for (let i = 0; i < 1000; i++) try { %s(line) } catch { try { 'x'.repeat(8000000) } catch {} }",
};

/* the source with `call` in the place of its %s */
static void write_call(char *source, const char *pattern, const char *call) {
  const char *place = strstr(pattern, "%s");
  sprintf(source, "%.*s%s%s", (int)(place - pattern), pattern, call, place + 2);
}

/* what `call` keeps stops at the limit, and the script can go on */
static void keep_until_the_limit(const char *source, const char *call, void (*set)(goccia_engine, struct kept *)) {
  struct kept kept = {0};
  goccia_engine engine = engine_with_memory(16 << 20);
  struct outcome outcome;
  char once[64], again[200];
  size_t i;
  int64_t held;
  sprintf(once, "%s(line)", call);
  set(engine, &kept);
  WORKS(goccia_held_count, engine, &held);
  expect(engine, GOCCIA_OK, "globalThis.room = 'x'.repeat(20000); 1", "1");
  expect(engine, GOCCIA_OK, source, "RangeError true 100");
  if (kept.refused != GOCCIA_THROWN) fail("the refused charge returned %d", kept.refused);
  if (kept.bytes < 8 << 20 || kept.bytes > 16 << 20)
    fail("the program keeps %lu bytes under a limit of 16 MB", (unsigned long)kept.bytes);
  expect_held(engine, held);
  expect(engine, GOCCIA_OK, "count > 80 && count < 170", "true");
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  outcome = run(engine, once, strlen(once));
  if (outcome.status != GOCCIA_THROWN) fail("the refusal that nothing caught gave %d", outcome.status);
  free(outcome.text);
  /* the lines leave from no room to a whole line's, which depends on what else the heap holds. Small charges take it,
     and the script gives 20 KB back: too little for a line, enough for the values that `keep` makes at each refusal */
  for (i = 0; lib.goccia_charge_host_memory(engine, 1000, NULL) == GOCCIA_OK; i++)
    if (i == 200) fail("small charges fit after a line's was refused");
  expect(engine, GOCCIA_OK, "room = undefined; 1", "1");
  /* each counts once: the eighth in a row ends the script */
  sprintf(again, "count = 0; while (count < 7) try { %s } catch { count++ } count", once);
  expect(engine, GOCCIA_OK, again, "7");
  sprintf(again, "count = 0; while (count < 8) try { %s } catch { count++ } count", once);
  outcome = run(engine, again, strlen(again));
  if (outcome.status != GOCCIA_MEMORY_LIMIT) fail("the eighth refusal in a row gave %d: %s", outcome.status, outcome.text);
  free(outcome.text);
  for (i = 0; i < sizeof AGAIN / sizeof AGAIN[0]; i++) {
    write_call(again, AGAIN[i], call);
    outcome = run(engine, again, strlen(again));
    if (outcome.status != GOCCIA_MEMORY_LIMIT) fail("a script that asks again and again gave %d: %s", outcome.status, again);
    free(outcome.text);
    expect(engine, GOCCIA_OK, "1 + 1", "2");
  }
  if (!kept.notes || !kept.smaller)
    fail("%lu values and %lu smaller charges fitted after a refused one", (unsigned long)kept.notes, (unsigned long)kept.smaller);
  /* a program that does not pass the refusal on goes on without the lines, and so does the script */
  kept.swallow = 1;
  kept.refused = GOCCIA_OK;
  write_call(again, AGAIN[0], call);
  outcome = run(engine, again, strlen(again));
  if (outcome.status != GOCCIA_OK) fail("lines that the program drops ended the script: %d: %s", outcome.status, outcome.text);
  free(outcome.text);
  if (kept.refused != GOCCIA_THROWN) fail("the charge that the program ignores returned %d", kept.refused);
  /* a value is the engine's to refuse, and counts although the program drops that error too */
  kept.swallow = 2;
  outcome = run(engine, again, strlen(again));
  if (outcome.status != GOCCIA_MEMORY_LIMIT) fail("values that are refused while lines are dropped gave %d: %s", outcome.status, outcome.text);
  /* a refusal that the script never saw counts when the next one comes (ADR 0423), so later than the eighth */
  if (kept.values < 8 || kept.values > 10) fail("the script ended after %lu refused values", (unsigned long)kept.values);
  free(outcome.text);
  kept.swallow = 1;
  /* nor do they count when the script gets another error of the limit's, which counts as little */
  sprintf(again, "let n = 0; for (let i = 0; i < 100; i++) { %s; try { new Uint8Array(1e8) } catch { n++ } } n", once);
  expect(engine, GOCCIA_OK, again, "100");
  destroy(engine);
  drop_lines(&kept);
}

static void keep_the_console(goccia_engine engine, struct kept *kept) {
  WORKS(goccia_on_console, engine, keep_console, kept, NULL);
}

static void keep_by_a_function(goccia_engine engine, struct kept *kept) {
  goccia_value function;
  WORKS(goccia_new_function, engine, SIZED("keepText"), 1, keep_text, kept, NULL, &function);
  WORKS(goccia_define_global, engine, SIZED("keepText"), function);
  lib.goccia_unref(function);
}

/* the console's callback and a function return the same, and the script gets the same */
static void what_callbacks_throw(void) {
  static const char *const WANTED[][2] = {
      {"error", "TypeError: no such stream"},
      {"value", "7"},
      {"nothing", "Error: A function of the host's failed without saying why"},
      {"reason", "Error: not thrown"},
      {"other", "Error: from there"},
      {"kept", "RangeError: from before"},
      {"charge", "RangeError: "},
      {"fine", "went"},
  };
  struct answers answers = {0};
  goccia_engine engine = create();
  goccia_value function;
  int64_t before;
  size_t i, way;
  char source[128];
  struct outcome outcome;
  answers.other = create();
  answers.litter = evaluate(engine, "() => { for (let i = 0; i < 20000; i++) globalThis.last = { a: [i], b: 'x' + i }; last = null }");
  WORKS(goccia_on_console, engine, answer_console, &answers, NULL);
  WORKS(goccia_new_function, engine, SIZED("answer"), 1, answer_call, &answers, NULL, &function);
  WORKS(goccia_define_global, engine, SIZED("answer"), function);
  lib.goccia_unref(function);
  lib.goccia_unref(evaluate(engine, "globalThis.after = (call, word) => { try { call(word); return 'went' } catch (e) { return String(e) } }"));
  WORKS(goccia_held_count, engine, &before);
  for (i = 0; i < sizeof WANTED / sizeof WANTED[0]; i++)
    for (way = 0; way < 2; way++) {
      if (!strcmp(WANTED[i][0], "kept") &&
          lib.goccia_run(engine, SIZED("before.js"), SIZED("throw new RangeError('from before')"), GOCCIA_SOURCE_AUTOMATIC, NULL,
                         &answers.kept) != GOCCIA_THROWN)
        fail("the run before did not throw");
      sprintf(source, "after(%s, '%s')", way ? "answer" : "console.log", WANTED[i][0]);
      outcome = run(engine, source, strlen(source));
      if (outcome.status != GOCCIA_OK || strncmp(outcome.text, WANTED[i][1], strlen(WANTED[i][1])))
        fail("%s gave %d: %s", source, outcome.status, outcome.text);
      free(outcome.text);
      expect_held(engine, before);
    }
  expect(engine, GOCCIA_THROWN, "console.log('error')", "TypeError: no such stream");
  expect(engine, GOCCIA_CALLBACK_FAILED, "after(console.log, 'stop')", "the stream is closed");
  expect(engine, GOCCIA_CALLBACK_FAILED, "after(answer, 'stop')", "the stream is closed");
  /* more than the whole limit is refused each time */
  expect(engine, GOCCIA_OK, "let refused = 0; for (let i = 0; i < 100; i++) try { answer('charge') } catch { refused++ } refused", "100");
  expect(engine, GOCCIA_OK, "console.log('fine'); 1 + 1", "2");
  lib.goccia_unref(answers.litter);
  destroy(engine);
  destroy(answers.other);
}

static void memory_of_the_program(void) {
  goccia_engine engine;
  goccia_status during = GOCCIA_OK;
  goccia_error *error = NULL;
  goccia_value thrown, kind;
  keep_until_the_limit(KEEPS_ON("console.log(line)"), "console.log", keep_the_console);
  keep_until_the_limit(KEEPS_ON("keepText(line)"), "keepText", keep_by_a_function);
  /* outside a callback, with the default limit */
  engine = create();
  WORKS(goccia_charge_host_memory, engine, 0);
  WORKS(goccia_charge_host_memory, engine, 1 << 20);
  FAILS(GOCCIA_INVALID_ARGUMENT, goccia_charge_host_memory, engine, -1);
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, INT64_MAX);
  if (lib.goccia_charge_host_memory(engine, INT64_MAX, &error) != GOCCIA_THROWN) fail("INT64_MAX bytes fit");
  if (strcmp(lib.goccia_error_name(error, NULL), "RangeError")) fail("it is a %s", lib.goccia_error_name(error, NULL));
  lib.goccia_error_value(error, &thrown);
  kind = evaluate(engine, "RangeError");
  ANSWERS(1, goccia_is_instance, engine, thrown, kind);
  lib.goccia_unref(kind);
  lib.goccia_error_free(error);
  expect(engine, GOCCIA_OK, "'x'.repeat(1000000).length", "1000000");
  destroy(engine);
  /* a limit past every sum: the bytes counted never go over it, nor below 0 */
  engine = engine_with_memory(INT64_MAX);
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, INT64_MAX);
  WORKS(goccia_charge_host_memory, engine, INT64_MAX / 2 + 1);
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, INT64_MAX / 2 + 1);
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, INT64_MAX);
  expect(engine, GOCCIA_OK, "'x'.repeat(1000000).length", "1000000");
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, INT64_MAX / 2 + 1);
  destroy(engine);
  /* the limit holds for the first call of all */
  engine = engine_with_memory(16 << 20);
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, 17 << 20);
  WORKS(goccia_charge_host_memory, engine, 8 << 20);
  FAILS(GOCCIA_THROWN, goccia_charge_host_memory, engine, 9 << 20);
  destroy(engine);
  what_callbacks_throw();
  /* the limit is one for the script and what it starts: what the program keeps leaves less to a nested run, and what
     that holds leaves less to the program */
  engine = engine_with_memory(16 << 20);
  WORKS(goccia_on_audit, engine, charge_in_audit, &during, NULL);
  expect_nested(engine, "await fetch('https://elsewhere.example/').catch(() => {}); 1", "ok", "true");
  if (during != GOCCIA_OK) fail("12 MB beside a nested run that holds nothing gave %d", during);
  destroy(engine);
  engine = engine_with_memory(16 << 20);
  WORKS(goccia_on_audit, engine, charge_in_audit, &during, NULL);
  expect_nested(engine, "const held = new Array(600000).fill(1); await fetch('https://elsewhere.example/').catch(() => {}); held.length",
                "ok", "true");
  if (during != GOCCIA_THROWN) fail("12 MB beside a nested run of 5 MB gave %d", during);
  WORKS(goccia_on_audit, engine, NULL, NULL, NULL);
  expect_nested(engine, "new Array(1000000).fill(1).length", "ok", "true");
  WORKS(goccia_charge_host_memory, engine, 9 << 20);
  expect_nested(engine, "new Array(1000000).fill(1).length", "failureKind", "resource-limit");
  expect_nested(engine, "new Array(1000).fill(1).length", "ok", "true");
  destroy(engine);
}

/* ---- cases: time and other threads ---- */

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


static void *wake_soon(void *unused) {
  (void)unused;
  nap(50);
  if (lib.goccia_wake(shared.engine) != GOCCIA_OK) fail("goccia_wake failed");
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

/* The config's limits hold for a call, a construction and a timer's callback as they do for a run: `source` gives a
   function that never ends. The engine goes on after each, with new limits */
static void end_direct_calls(goccia_config *config, goccia_status wanted, const char *source) {
  goccia_engine engine = create_with(config);
  goccia_value self = {0}, result, function = evaluate(engine, source);
  WORKS(goccia_global, engine, &result);
  WORKS(goccia_set, engine, result, SIZED("endless"), function);
  lib.goccia_unref(result);
  FAILS(wanted, goccia_call, engine, function, self, NULL, 0, &result);
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  FAILS(wanted, goccia_construct, engine, function, NULL, 0, &result);
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  lib.goccia_unref(evaluate(engine, "setTimeout(endless, 1); setTimeout(() => {}, 100000)"));
  FAILS_ONCE(wanted, goccia_run_pending, engine, -1);
  expect_pending(engine, "a limit in a timer's callback", GOCCIA_PENDING_NONE);
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  lib.goccia_unref(function);
  destroy(engine);
}

static void limits_on_direct_calls(void) {
  static const char SPINS[] = "(function () { try { for (;;) {} } catch {} })";
  goccia_config *config;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_time_limit, config, 200);
  end_direct_calls(config, GOCCIA_TIMEOUT, SPINS);
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_instruction_limit, config, 1000000);
  end_direct_calls(config, GOCCIA_INSTRUCTION_LIMIT, SPINS);
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_memory_limit, config, 16 << 20);
  /* the script can catch a refused allocation, but not go on for ever */
  end_direct_calls(config, GOCCIA_MEMORY_LIMIT,
                   "(function () { const held = []; for (;;) try { held.push(new Array(1000).fill(1)) } catch {} })");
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

/* ---- cases: calls on other stacks than the thread's ---- */

/* what ends a recursion: the calls of a script, a built-in's, deeply nested source, and a deeply nested pattern. Each has
   to end with an error, however small the stack is */
static void use_up_the_stack(goccia_engine engine) {
  enum { DEEP = 200000 };
  static const struct {
    const char *before, *open, *after;
  } NESTED[] = {{"", "[", ""}, {"", "(", ""}, {"", "{", ""}, {"", "x => ", "1"}, {"new RegExp('", "(", "')"}};
  size_t i, k;
  char *source;
  expect(engine, GOCCIA_OK, "1 + 1", "2");
  expect(engine, GOCCIA_OK, "{ const down = () => down() + 1; try { down(); } catch (error) { error.name } }", "RangeError");
  expect(engine, GOCCIA_OK, "{ const down = () => [1].map(down); try { down(); } catch (error) { error.name } }", "RangeError");
  expect(engine, GOCCIA_OK, "{ const down = (v) => JSON.stringify({ toJSON: down }); try { down(); } catch (error) { error.name } }",
         "RangeError");
  expect(engine, GOCCIA_OK, "{ let list = []; for (let i = 0; i < 100000; i++) { list = [list]; } try { JSON.stringify(list); } "
         "catch (error) { error.name } }", "RangeError");
  source = malloc(DEEP * 5 + 100);
  if (!source) fail("no memory");
  for (i = 0; i < sizeof NESTED / sizeof NESTED[0]; i++) {
    struct outcome got;
    size_t length = strlen(NESTED[i].open);
    char *end = source + sprintf(source, "%s", NESTED[i].before);
    for (k = 0; k < DEEP; k++) end = (char *)memcpy(end, NESTED[i].open, length) + length;
    strcpy(end, NESTED[i].after);
    got = run(engine, source, strlen(source));
    if (got.status != (NESTED[i].before[0] ? GOCCIA_THROWN : GOCCIA_NOT_COMPILED) || !strstr(got.text, "Error: "))
      fail("source with %d times \"%s\" returned %d: %.200s", DEEP, NESTED[i].open, got.status, got.text);
    free(got.text);
  }
  free(source);
  expect(engine, GOCCIA_OK, "1 + 1", "2");
}

/* how deep a recursion through a built-in gets */
static double depth(goccia_engine engine) {
  double deepest;
  goccia_value value = evaluate(engine, "{ let deepest = 0; const down = (v, i, l, d = 1) => { deepest = d; [1].map(() => "
                                        "down(0, 0, 0, d + 1)); }; try { down(); } catch {} deepest }");
  WORKS(goccia_to_number, engine, value, &deepest);
  lib.goccia_unref(value);
  return deepest;
}

struct made {
  goccia_engine engine;
  double depth;
};

static void make_it(void *data) { ((struct made *)data)->engine = create(); }
static void use_it(void *data) { use_up_the_stack(((struct made *)data)->engine); }
static void measure_it(void *data) {
  struct made *made = data;
  made->depth = depth(made->engine);
}
static void free_it(void *data) { destroy(((struct made *)data)->engine); }

/* the script gets as deep as `before` on the same stack */
static void expect_depth(goccia_engine engine, double before, const char *after) {
  double now = depth(engine);
  if (now < before * 0.9 || now > before * 1.1) fail("a recursion was %g calls deep, and is %g after %s", before, now, after);
}

/* an engine made on one stack, used on another and freed on a third, and the limits of the thread's own stack
   afterwards */
static void *use_other_stacks(void *unused) {
  static const size_t SIZES[] = {SMALLEST_STACK, 1024 * KIB, 8192 * KIB};
  size_t i;
  int place;
  (void)unused;
  for (place = BELOW_THE_THREAD; place <= ABOVE_THE_THREAD; place++)
    for (i = 0; i < sizeof SIZES / sizeof SIZES[0]; i++) {
      size_t size = SIZES[i];
      struct made here, there;
      double before, small;
      make_it(&here);
      before = depth(here.engine);
      run_on(size, place, use_it, &here);
      expect_depth(here.engine, before, "a call on another stack");
      run_on(size, place, measure_it, &here);
      small = here.depth;
      if (small < 5) fail("a recursion on a stack of %lu KiB was only %g calls deep", (unsigned long)(size / KIB), small);
      /* a larger one, which can take the place of the last */
      run_on(16 * size, place, measure_it, &here);
      if (here.depth < 4 * small) fail("%g calls deep on a stack 16 times as large as one with %g", here.depth, small);
      run_on(size, place, make_it, &there);
      use_it(&there);
      expect_depth(there.engine, before, "being made on another stack");
      run_on(size, place, use_it, &there);
      run_on(size, place, free_it, &there);
      expect_depth(here.engine, before, "another engine's end on another stack");
      run_on(size, place, free_it, &here);
    }
  return NULL;
}

#if defined(__linux__)
/* the same as on a Linux before 6.11, which does not answer for one address of the memory map */
static void *use_other_stacks_of_old(void *unused) {
  struct sock_filter filter[] = {
      BPF_STMT(BPF_LD | BPF_W | BPF_ABS, offsetof(struct seccomp_data, nr)),
      BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, SYS_ioctl, 0, 3),
      BPF_STMT(BPF_LD | BPF_W | BPF_ABS, offsetof(struct seccomp_data, args[1])),
      BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, 0xC0686611, 0, 1), /* PROCMAP_QUERY */
      BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | ENOTTY),
      BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW)};
  struct sock_fprog program = {sizeof filter / sizeof filter[0], filter};
  if (prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) || prctl(PR_SET_SECCOMP, SECCOMP_MODE_FILTER, &program)) fail("prctl: %s", strerror(errno));
  return use_other_stacks(unused);
}
#endif

static void other_stacks(void) {
  pthread_t thread;
  use_other_stacks(NULL);
  start(&thread, use_other_stacks, NULL);
  THREADS(pthread_join(thread, NULL));
#if defined(__linux__)
  start(&thread, use_other_stacks_of_old, NULL);
  THREADS(pthread_join(thread, NULL));
#endif
}

/* a thread with as little stack as the engine supports. glibc takes a thread's variables from it, 84 KiB in a program
   linked with the library */
static void *use_small_thread(void *unused) {
  goccia_engine engine = create();
  (void)unused;
  use_up_the_stack(engine);
  destroy(engine);
  return NULL;
}

static void smallest_stack(void) {
#ifdef _WIN32
  HANDLE thread = CreateThread(NULL, SMALLEST_STACK, (LPTHREAD_START_ROUTINE)(void *)use_small_thread, NULL,
                               STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
  if (!thread) fail("CreateThread: error %lu", GetLastError());
  if (WaitForSingleObject(thread, INFINITE) != WAIT_OBJECT_0) fail("WaitForSingleObject: error %lu", GetLastError());
  CloseHandle(thread);
#else
  pthread_attr_t attributes;
  pthread_t thread;
  size_t size = SMALLEST_STACK;
#ifdef __linux__
  size += 128 * KIB;
#endif
  THREADS(pthread_attr_init(&attributes));
  THREADS(pthread_attr_setstacksize(&attributes, size));
  THREADS(pthread_create(&thread, &attributes, use_small_thread, NULL));
  THREADS(pthread_attr_destroy(&attributes));
  THREADS(pthread_join(thread, NULL));
#endif
}

/* a function of the program's that uses the library on a stack of its own, and one that another coroutine runs meanwhile */
static const goccia_value NONE;

struct elsewhere {
  goccia_engine calling, other;
  goccia_value function, object;
  double depth;
};

static void call_again(void *data) {
  struct elsewhere *e = data;
  goccia_value value;
  double number;
  /* the engine whose script waits for this function, and another one */
  WORKS(goccia_call, e->calling, e->function, NONE, NULL, 0, &value);
  WORKS(goccia_to_number, e->calling, value, &number);
  lib.goccia_unref(value);
  if (number < 5) fail("a recursion in a callback was only %g calls deep", number);
  e->depth = number;
  use_up_the_stack(e->other);
}

static goccia_status call_elsewhere(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                                    size_t count, goccia_value *result, goccia_error **error) {
  struct elsewhere *e = data;
  (void)self, (void)error;
  if (count != 1) fail("the function got %lu arguments", (unsigned long)count);
  e->function = arguments[0];
  run_on(1024 * KIB, ABOVE_THE_THREAD, call_again, e);
  run_on(1024 * KIB, BELOW_THE_THREAD, call_again, e);
  /* and on this one, after them */
  WORKS(goccia_call, engine, e->function, NONE, NULL, 0, result);
  return GOCCIA_OK;
}

#define DOWN "const down = () => { let deepest = 0; const next = (d) => { deepest = d; [1].map(() => next(d + 1)); }; " \
             "try { next(1); } catch {} return deepest; }; "

static void run_with_callback(void *data) {
  struct elsewhere *e = data;
  /* the thread's depth inside the callback and after it are those from before */
  expect(e->calling, GOCCIA_OK, "{ " DOWN "const before = down(), inside = callElsewhere(down), after = down(); "
         "inside > before * 0.8 && after > before * 0.9 && after < before * 1.1 ? 'as before' : [before, inside, after].join() }",
         "as before");
}

static void callback_on_another_stack(void) {
  struct elsewhere e;
  e.calling = create();
  e.other = create();
  define_with(e.calling, "callElsewhere", call_elsewhere, &e, NULL);
  run_with_callback(&e);
  run_on(8192 * KIB, BELOW_THE_THREAD, run_with_callback, &e);
  run_on(8192 * KIB, ABOVE_THE_THREAD, run_with_callback, &e);
  destroy(e.calling);
  destroy(e.other);
}

/* two coroutines in turn: the first waits in a callback while the second uses the same engine and one of its own */
struct turn {
  struct coroutine *first;
  goccia_engine engine, own;
  goccia_value function;
  int waits;
};

static goccia_status wait_in_callback(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                                      size_t count, goccia_value *result, goccia_error **error) {
  struct turn *turn = data;
  (void)engine, (void)self, (void)result, (void)error;
  if (count) turn->function = arguments[0];
  turn->waits = 1;
  suspend(turn->first);
  turn->waits = 0;
  return GOCCIA_OK;
}

static void first_in_turn(void *data) {
  struct turn *turn = data;
  expect(turn->engine, GOCCIA_OK, "{ " DOWN "const before = down(); waitInCallback(down); waitInCallback(down); const after = down(); "
         "after > before * 0.9 && after < before * 1.1 ? 'as before' : [before, after].join() }", "as before");
}

static void second_in_turn(void *data) {
  struct turn *turn = data;
  goccia_value value;
  double number;
  if (!turn->waits) fail("the first coroutine does not wait");
  WORKS(goccia_call, turn->engine, turn->function, NONE, NULL, 0, &value);
  WORKS(goccia_to_number, turn->engine, value, &number);
  lib.goccia_unref(value);
  if (number < 5) fail("a recursion on the second coroutine was only %g calls deep", number);
  use_up_the_stack(turn->own);
}

static void coroutines_in_turn(void) {
  struct turn turn;
  int place;
  turn.engine = create();
  turn.own = create();
  turn.waits = 0;
  define_with(turn.engine, "waitInCallback", wait_in_callback, &turn, NULL);
  for (place = BELOW_THE_THREAD; place <= ABOVE_THE_THREAD; place++) {
    turn.first = coroutine_with(1024 * KIB, place, GUARD_PAGE, first_in_turn, &turn);
    resume(turn.first);
    run_on(1024 * KIB, ABOVE_THE_THREAD, second_in_turn, &turn);
    resume(turn.first);
    run_on(256 * KIB, BELOW_THE_THREAD, second_in_turn, &turn);
    second_in_turn(&turn);
    resume(turn.first);
    end_coroutine(turn.first);
  }
  destroy(turn.engine);
  destroy(turn.own);
}

/* work that a script left, on another stack */
static void run_pending_there(void *data) {
  goccia_engine engine = *(goccia_engine *)data;
  goccia_pending left = GOCCIA_PENDING_WORK;
  while (left == GOCCIA_PENDING_WORK) {
    WORKS(goccia_run_pending, engine, -1);
    WORKS(goccia_pending_state, engine, &left, NULL);
  }
}

static void pending_work_on_another_stack(void) {
  goccia_engine engine = create();
  int place;
  for (place = BELOW_THE_THREAD; place <= ABOVE_THE_THREAD; place++) {
    lib.goccia_unref(evaluate(engine, "globalThis.ended = ''; { const down = () => [1].map(down); setTimeout(() => { try { down(); } "
                                      "catch (error) { globalThis.ended = error.name; } }, 1); } 1"));
    run_on(1024 * KIB, place, run_pending_there, &engine);
    expect(engine, GOCCIA_OK, "globalThis.ended", "RangeError");
  }
  destroy(engine);
}

#ifndef _WIN32
/* a stack of which nothing tells where it ends */
static void expect_refusal(goccia_status status, goccia_error **given) {
  goccia_error *error = *given;
  const char *message;
  if (status != GOCCIA_REFUSED || !error) fail("a call on a stack without a guard returned %d", status);
  message = lib.goccia_error_message(error, NULL);
  if (!strstr(message, "PROT_NONE")) fail("the refusal says: %s", message);
  lib.goccia_error_free(error);
  *given = NULL;
}

static void refused_there(void *data) {
  struct elsewhere *e = data;
  goccia_engine none = 0;
  goccia_error *error = NULL;
  goccia_value value;
  expect_refusal(lib.goccia_engine_new(NULL, &none, &error), &error);
  if (none) fail("a refused goccia_engine_new gave an engine");
  expect_refusal(lib.goccia_call(e->calling, e->function, NONE, NULL, 0, &value, &error), &error);
  {
    /* what is replaced is cleaned up there too, and what is refused leaves its data with the program */
    static const char TAG;
    struct log console = {0}, rejection = {0};
    int attached = 0;
    WORKS(goccia_on_console, e->calling, log_console, &console, clean_log);
    WORKS(goccia_on_console, e->calling, NULL, NULL, NULL);
    WORKS(goccia_attach, e->calling, e->object, &TAG, &attached, count_clean);
    WORKS(goccia_attach, e->calling, e->object, &TAG, NULL, NULL);
    if (console.cleaned != 1 || attached != 1) fail("cleaned up %d and %d times", console.cleaned, attached);
    expect_refusal(lib.goccia_on_unhandled_rejection(e->calling, log_rejection, &rejection, clean_log, &error), &error);
    if (rejection.cleaned) fail("the data of a refused callback was cleaned up");
  }
}

static void free_there(void *data) { destroy(*(goccia_engine *)data); }

static goccia_status refused_in_callback(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                                         size_t count, goccia_value *result, goccia_error **error) {
  struct coroutine *c = coroutine_with(1024 * KIB, BELOW_THE_THREAD, NO_GUARD, refused_there, data);
  (void)engine, (void)self, (void)arguments, (void)count, (void)result, (void)error;
  resume(c);
  end_coroutine(c);
  return GOCCIA_OK;
}

static void stack_without_a_guard(void) {
  goccia_engine engine = create();
  double before = depth(engine);
  struct elsewhere e = {.calling = engine, .function = evaluate(engine, "() => { globalThis.ran = 1; }"),
                        .object = evaluate(engine, "({})")};
  int guard;
  for (guard = NO_GUARD; guard <= ANOTHER_STACK; guard++) {
    struct coroutine *c;
#ifdef __linux__
    int major = 0, minor = 0;
    struct utsname system;
    if (uname(&system) || sscanf(system.release, "%d.%d", &major, &minor) != 2) fail("uname: %s", strerror(errno));
    if (guard == ANOTHER_STACK && major * 100 + minor < 607) continue;
#else
    if (guard == LIKE_MALLOC) continue;
#endif
    c = coroutine_with(1024 * KIB, BELOW_THE_THREAD, guard, refused_there, &e);
    resume(c);
    end_coroutine(c);
    expect(engine, GOCCIA_OK, "typeof ran", "undefined");
    expect_depth(engine, before, "a refusal");
  }
  define_with(engine, "refusedInCallback", refused_in_callback, &e, NULL);
  expect(engine, GOCCIA_OK, "refusedInCallback(); typeof ran", "undefined");
  expect_depth(engine, before, "a refusal in a callback");
  lib.goccia_unref(e.function);
  lib.goccia_unref(e.object);
  {
    struct coroutine *c = coroutine_with(1024 * KIB, BELOW_THE_THREAD, NO_GUARD, free_there, &engine);
    resume(c);
    end_coroutine(c);
  }
}
#endif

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
    struct source_name name = new_name();
    const uint64_t arguments[8] = {engine, (uint64_t)name.text, GOCCIA_NUL_TERMINATED, (uint64_t)script, strlen(script),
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

/* a server of this machine's that takes connections and never answers */
#ifdef _WIN32
typedef SOCKET server;
#define NO_SERVER INVALID_SOCKET
#else
typedef int server;
#define NO_SERVER (-1)
#define closesocket close
#endif

static server listen_silently(unsigned *port) {
  struct sockaddr_in address;
#ifdef _WIN32
  int length = sizeof address;
  static int started;
  WSADATA data;
  if (!started++ && WSAStartup(MAKEWORD(2, 2), &data) != 0) fail("WSAStartup");
#else
  socklen_t length = sizeof address;
#endif
  server s = socket(AF_INET, SOCK_STREAM, 0);
  memset(&address, 0, sizeof address);
  address.sin_family = AF_INET;
  address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  if (s == NO_SERVER || bind(s, (struct sockaddr *)&address, sizeof address) != 0 || listen(s, 16) != 0 ||
      getsockname(s, (struct sockaddr *)&address, &length) != 0)
    fail("cannot listen on this machine");
  *port = ntohs(address.sin_port);
  return s;
}

enum { REQUESTS = 4 };

/* the server's side of the requests that an engine left: open, so that no request ends by itself */
struct left_work {
  server silent, connections[REQUESTS];
};

/* an engine that is freed with timers set, a time limit that ran and requests on the network */
static struct left_work leave_work_behind(void) {
  char text[400];
  unsigned port;
  struct left_work left = {listen_silently(&port), {0}};
  goccia_config *config;
  goccia_engine engine;
  int i;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_time_limit, config, 60000);
  snprintf(text, sizeof text, "127.0.0.1:%u", port);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, text, GOCCIA_NUL_TERMINATED);
  engine = create_with(config);
  snprintf(text, sizeof text,
           "globalThis.ended = 0; setTimeout(() => ended++, 1e8); setInterval(() => ended++, 1e7);"
           "for (let i = 0; i < %d; i++) fetch('http://127.0.0.1:%u/').finally(() => ended++).catch(() => {});",
           REQUESTS, port);
  lib.goccia_unref(evaluate(engine, text));
  WORKS(goccia_run_pending, engine, 1);
  /* each request has its connection, and waits for the answer */
  for (i = 0; i < REQUESTS; i++)
    if ((left.connections[i] = accept(left.silent, NULL, NULL)) == NO_SERVER) fail("no request came");
  lib.goccia_unref(evaluate(engine, "if (ended) throw ended"));
  destroy(engine);
  return left;
}

static void close_server(struct left_work left) {
  int i;
  for (i = 0; i < REQUESTS; i++) closesocket(left.connections[i]);
  closesocket(left.silent);
}

/* the process's threads, 0 where the system adds some of its own */
static int count_threads(void) {
#if defined(__APPLE__)
  thread_act_array_t list;
  mach_msg_type_number_t count, i;
  if (task_threads(mach_task_self(), &list, &count) != KERN_SUCCESS) fail("task_threads");
  for (i = 0; i < count; i++) mach_port_deallocate(mach_task_self(), list[i]);
  vm_deallocate(mach_task_self(), (vm_address_t)list, count * sizeof *list);
  return (int)count;
#elif defined(__linux__)
  char line[200];
  int count = 0;
  FILE *file = fopen("/proc/self/status", "r");
  while (file && fgets(line, sizeof line, file))
    if (sscanf(line, "Threads: %d", &count) == 1) break;
  if (!count) fail("cannot read /proc/self/status");
  fclose(file);
  return count;
#else
  return 0;
#endif
}

/* a thread that was joined can be in the system's count for a moment */
static void expect_threads(int before) {
  int after, i;
  for (i = 0; (after = count_threads()) > before && i < 200; i++) nap(10);
  if (after > before) fail("goccia_shutdown left %d threads of %d", after - before, after);
}

static void shut_down_with_work_left(void) {
  struct left_work left;
  int before;
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  before = count_threads();
  left = leave_work_behind();
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed after requests");
  expect_threads(before);
  close_server(left);
}

#ifdef __linux__
/* a name server that does not answer: the library's lookups come here, because the system takes a function that the
   program exports before the C library's own. One of silent.example waits until the program lets it go */
static struct {
  pthread_mutex_t lock;
  pthread_cond_t changed;
  int waiting, over;
} lookup = {PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER, 0, 0};

int getaddrinfo(const char *restrict name, const char *restrict service, const struct addrinfo *restrict hints,
                struct addrinfo **restrict result) {
  int (*next)(const char *, const char *, const struct addrinfo *, struct addrinfo **);
  if (!name || strcmp(name, "silent.example") != 0) {
    *(void **)&next = dlsym(RTLD_NEXT, "getaddrinfo");
    return next(name, service, hints, result);
  }
  THREADS(pthread_mutex_lock(&lookup.lock));
  lookup.waiting++;
  THREADS(pthread_cond_broadcast(&lookup.changed));
  while (!lookup.over) THREADS(pthread_cond_wait(&lookup.changed, &lookup.lock));
  THREADS(pthread_mutex_unlock(&lookup.lock));
  return EAI_AGAIN;
}

static void *end_lookups_later(void *unused) {
  (void)unused;
  nap(500);
  THREADS(pthread_mutex_lock(&lookup.lock));
  lookup.over = 1;
  THREADS(pthread_cond_broadcast(&lookup.changed));
  THREADS(pthread_mutex_unlock(&lookup.lock));
  return NULL;
}

/* goccia_shutdown waits as long as the system takes for a lookup: its thread runs the library's code afterwards */
static void shut_down_during_a_lookup(void) {
  goccia_config *config;
  goccia_engine engine;
  pthread_t thread;
  int before, over;
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  before = count_threads();
  lookup.waiting = lookup.over = 0;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, "silent.example", GOCCIA_NUL_TERMINATED);
  engine = create_with(config);
  lib.goccia_unref(evaluate(engine, "fetch('http://silent.example/').catch(() => {})"));
  THREADS(pthread_mutex_lock(&lookup.lock));
  while (!lookup.waiting) THREADS(pthread_cond_wait(&lookup.changed, &lookup.lock));
  THREADS(pthread_mutex_unlock(&lookup.lock));
  destroy(engine);
  start(&thread, end_lookups_later, NULL);
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  THREADS(pthread_mutex_lock(&lookup.lock));
  over = lookup.over;
  THREADS(pthread_mutex_unlock(&lookup.lock));
  if (!over) fail("goccia_shutdown did not wait for a name lookup");
  THREADS(pthread_join(thread, NULL));
  expect_threads(before);
}
#endif

static void shut_down_and_use_again(void) {
  int i;
  for (i = 0; i < 3; i++) {
    use_time_limit();
    if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  }
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("a second goccia_shutdown failed");
  for (i = 0; i < 3; i++) shut_down_with_work_left();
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

static void engine_with_files(void) {
  goccia_engine engine = create_with(config_with_files(0, 0));
  static uint8_t content[512 << 10];
  memset(content, 1, sizeof content);
  WORKS(goccia_file_write, engine, SIZED("/large"), content, sizeof content);
  expect_nested(engine, "1 + 1", "result", "2");
  destroy(engine);
}

static void nothing_stays_behind(void) {
  expect_steady("engines one after another on a thread", engine_on_this_thread, NULL, 4, 16, 4096);
  expect_steady("engines with files, and a run inside each one's", engine_with_files, NULL, 4, 16, 4096);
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

static void load_and_leave_work(void) {
  struct left_work left;
  load(library_path);
  left = leave_work_behind();
  unload();
  close_server(left);
}

#ifndef _WIN32
static volatile sig_atomic_t signals_seen;

static void count_signal(int number, siginfo_t *info, void *context) {
  (void)number, (void)info, (void)context;
  signals_seen++;
}

/* a program that has handlers of its own before it loads the library */
static void handlers_of_the_program(void) {
  static const int SIGNALS[] = {SIGFPE, SIGSEGV, SIGBUS, SIGILL, SIGPIPE, SIGALRM, SIGUSR1};
  enum { COUNT = sizeof SIGNALS / sizeof SIGNALS[0] };
  struct sigaction before[COUNT], own;
  int i;
  unload();
  memset(&own, 0, sizeof own);
  own.sa_sigaction = count_signal;
  own.sa_flags = SA_SIGINFO | SA_ONSTACK | SA_RESTART;
  sigemptyset(&own.sa_mask);
  sigaddset(&own.sa_mask, SIGUSR2);
  for (i = 0; i < COUNT; i++) if (sigaction(SIGNALS[i], &own, &before[i])) fail("sigaction");
  expect_signals("setting them", 1);
  load(library_path);
  expect_signals("loading the library", 0);
  use_engine_once(NULL);
  expect_signals("using the library", 0);
  for (i = 0; i < COUNT; i++) raise(SIGNALS[i]);
  if (signals_seen != COUNT) fail("the program's handlers got %d of %d signals", (int)signals_seen, (int)COUNT);
  unload();
  expect_signals("unloading the library", 0);
  for (i = 0; i < COUNT; i++) raise(SIGNALS[i]);
  if (signals_seen != 2 * COUNT) fail("after unloading, the handlers got %d of %d signals", (int)signals_seen - COUNT, (int)COUNT);
  for (i = 0; i < COUNT; i++) if (sigaction(SIGNALS[i], &before[i], NULL)) fail("sigaction");
  expect_signals("taking them back", 1);
  load(library_path);
}
#endif

static void unload_with_work_left(void) {
  unload();
  expect_steady("unloading the library with timers and requests left", load_and_leave_work, NULL, 2, 8, 8192);
  load(library_path);
}

static int is_loaded(const char *path) {
#ifdef _WIN32
  return GetModuleHandleA(path) != NULL;
#else
  void *found = dlopen(path, RTLD_NOW | RTLD_NOLOAD);
  if (found) dlclose(found);
  return found != NULL;
#endif
}

/* a program that forgets goccia_shutdown: the library stays for its threads */
static void unload_without_shutting_down(void) {
  struct left_work left = leave_work_behind();
  drop_library();
  if (!is_loaded(library_path)) fail("the library left its threads without their code");
  nap(200);
  load(library_path);
  use_engine_once(NULL);
  unload();
#ifndef __APPLE__
  /* macOS keeps every library that has thread variables */
  if (is_loaded(library_path)) fail("the library is still there after goccia_shutdown");
#endif
  load(library_path);
  close_server(left);
}

#ifndef _WIN32
/* the program loads the library by a path from its directory, and is in another one when the first engine comes */
static void loaded_by_a_relative_path(void) {
  char directory[4096], before[4096], *name;
  if (!realpath(library_path, directory) || !(name = strrchr(directory, '/')) || !getcwd(before, sizeof before))
    fail("no path of the library: %s", strerror(errno));
  *name++ = 0;
  unload();
  memmove(name + 2, name, strlen(name) + 1);
  memcpy(name, "./", 2);
  if (chdir(directory) != 0) fail("chdir: %s", strerror(errno));
  load(name);
  if (chdir("/") != 0) fail("chdir: %s", strerror(errno));
  use_engine_once(NULL);
  drop_library();
  if (chdir(before) != 0) fail("chdir: %s", strerror(errno));
  if (!is_loaded(library_path)) fail("the library left its threads without their code");
  load(library_path);
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
}
#endif

#ifdef _WIN32
/* the library's own ICU is the one beside it. This program is in another directory, where the system looks first.
   scripts/fetch-windows-icu.sh puts it there, and without it there is nothing to check */
static void icu_beside_the_library(void) {
  char pattern[MAX_PATH], path[MAX_PATH];
  WIN32_FIND_DATAA found;
  HANDLE search;
  HMODULE loaded;
  size_t directory = strlen(library_path);
  goccia_engine engine;
  while (directory && !strchr("/\\", library_path[directory - 1])) directory--;
  snprintf(pattern, sizeof pattern, "%.*sicuin*.dll", (int)directory, library_path);
  search = FindFirstFileA(pattern, &found);
  if (search == INVALID_HANDLE_VALUE) {
    printf("  no ICU beside the library\n");
    return;
  }
  FindClose(search);
  engine = create();
  expect(engine, GOCCIA_OK, "new Intl.NumberFormat('de').format(1234.5)", "1.234,5");
  if (!(loaded = GetModuleHandleA(found.cFileName))) fail("%s was not loaded", found.cFileName);
  if (!GetModuleFileNameA(loaded, path, sizeof path)) fail("GetModuleFileName: error %lu", GetLastError());
  destroy(engine);
  if (GetFullPathNameA(library_path, sizeof pattern, pattern, NULL) == 0) fail("GetFullPathName: error %lu", GetLastError());
  directory = strlen(pattern);
  while (directory && pattern[directory - 1] != '\\') directory--;
  if (_strnicmp(path, pattern, directory) != 0 || strchr(path + directory, '\\')) fail("ICU came from %s", path);
  printf("  ICU is %s\n", found.cFileName);
}
#endif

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

/* takes memory from where the library gets the place of a thread's variables: pages, or on Windows the process's heap */
static void take_memory(size_t size) {
#ifdef _WIN32
  if (!HeapAlloc(GetProcessHeap(), 0, size)) fail("HeapAlloc");
#else
  if (mmap(NULL, size, PROT_READ, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0) == MAP_FAILED) fail("mmap");
#endif
}

/* a thread often gets the id of one that ended, but not the place of its variables */
static void loaded_by_a_thread_that_ended(void) {
  int round, taken;
  unload();
  for (round = 0; round < 6; round++) {
    run_threads(1, load_and_compute);
    for (taken = 0; taken < 4; taken++) take_memory((size_t)(16 + round + 4 * taken) << 12);
  }
}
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
    {"memory of live engines", memory_of_live_engines},
    {"version and statuses", version_and_statuses},
    {"text in and out", text_in_and_out},
    {"values and scopes", values_and_scopes},
    {"mistakes in the use of the library", mistakes},
    {"errors in detail", errors_in_detail},
    {"switches named by errors", switches_named_by_errors},
    {"the switches that errors of calls name", switches_named_by_calls},
    {"callbacks", callbacks},
    {"values made and read", values_made_and_read},
    {"a call with many arguments", many_arguments},
    {"constructing where a stack grows", constructing_where_a_stack_grows},
#ifdef _WIN32
    {"no memory for a stack", no_memory_for_a_stack},
#endif
    {"pointers attached to objects", attached_pointers},
    {"promises", promises},
    {"console, audit and rejections", what_a_program_is_told},
    {"promises that the program asks about", asked_promises},
    {"promises that the program lets go of", promises_let_go_of},
    {"rejections of promises that nothing holds", rejections_that_nothing_holds},
    {"an engine's settings", settings_of_an_engine},
    {"fetch answered by the program", fetch_from_the_program},
    {"connections of the program's own", connections_of_the_program},
    {"what a script may reach", what_a_script_may_reach},
    {"modules", modules},
    {"files in memory", files_in_memory},
    {"what a script runs inside itself", runs_inside_a_script},
    {"limits of what a script runs inside itself", limits_of_nested_runs},
    {"limits of a script and all that it starts", limits_of_the_whole},
    {"memory that the program keeps for the script", memory_of_the_program},
    {"pending work", pending_work},
    {"waking and stopping", wake_and_stop},
    {"limits on direct calls", limits_on_direct_calls},
    {"several engines on a thread", several_engines_on_a_thread},
    {"an engine used in another one's callback", engine_in_a_callback},
    {"a stop and a time limit end their own engine's call", limits_of_two_engines},
    {"calls on another stack than the thread's", other_stacks},
    {"the smallest stack", smallest_stack},
    {"a callback that calls from another stack", callback_on_another_stack},
    {"two coroutines in turn", coroutines_in_turn},
    {"pending work on another stack", pending_work_on_another_stack},
#ifndef _WIN32
    {"a stack without a guard page", stack_without_a_guard},
#endif
    {"an engine stays on its thread", engine_stays_on_its_thread},
    {"values let go of on other threads", release_from_other_threads},
    {"several threads at the same time", threads_at_the_same_time},
    {"floating-point results and settings", floating_point_settings},
#if defined(_WIN32) && defined(__x86_64__)
    {"the registers a call has to keep", vector_registers},
#endif
#ifdef __linux__
    {"shutting down during a name lookup that does not end", shut_down_during_a_lookup},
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
    {"loaded by a thread that ended", loaded_by_a_thread_that_ended},
    {"unload and load again", unload_and_load_again},
    {"unload with work left", unload_with_work_left},
    {"unload without goccia_shutdown", unload_without_shutting_down},
#ifndef _WIN32
    {"loaded by a relative path", loaded_by_a_relative_path},
    {"a program's own signal handlers", handlers_of_the_program},
#endif
#ifdef _WIN32
    {"ICU beside the library", icu_beside_the_library},
#endif
#endif
};

/* what the library writes on the program's own streams (library-test.sh compares it) */
static void write_console(void) {
  goccia_config *config = NULL;
  goccia_engine engine;
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_set_console, config, 1);
  engine = create_with(config);
  expect(engine, GOCCIA_OK, "console.log('a line'); console.error('an error'); console.info('and another'); 1", "1");
  destroy(engine);
  /* the prelude that files in memory need */
  engine = create_with(config_with_files(0, 0));
  expect(engine, GOCCIA_OK, "import { $, runScript } from 'goccia'; import { grep } from 'goccia:search'; globalThis.made = [$, runScript, grep].length; 1", "1");
  expect(engine, GOCCIA_OK, "made", "3");
  destroy(engine);
}

/* what the callbacks for a fault have to find */
static struct settings fault_settings;

static void tell_fault(void *data, const char *message, size_t length) {
  ending = 1;
  expect_settings("telling of a fault", fault_settings);
  if (length != strlen(message)) fail("the fault's message has %lu bytes", (unsigned long)length);
  if (strstr(message, "check")) nap(4000);
  printf("%s: %s\n", (const char *)data, message);
}

static goccia_status write_nowhere(goccia_engine engine, void *data, const goccia_value *self, const goccia_value *arguments,
                                   size_t count, goccia_value *result, goccia_error **error) {
  static int *volatile nowhere;
  (void)engine, (void)data, (void)self, (void)arguments, (void)count, (void)result, (void)error;
  *nowhere = 1;
  return GOCCIA_OK;
}

#ifdef _WIN32
#include <excpt.h>

/* the crash reporter that a program can have: Windows calls it for an exception that no frame handles */
static LONG WINAPI last_handler(EXCEPTION_POINTERS *fault) {
  printf("the program's last handler gets %lx at %d\n", (unsigned long)fault->ExceptionRecord->ExceptionCode,
         fault->ExceptionRecord->ExceptionAddress != NULL);
  return EXCEPTION_CONTINUE_SEARCH;
}

/* what `__try` around a call has: gcc has no such word. On x64 only the assembly of __try1 names the function; on x86 the
   frame links a record of its own, as __try1 pushes one where the compiler writes the arguments of the call */
#ifdef _WIN64
__attribute__((used)) static long CALLBACK handler_of_the_frame(EXCEPTION_POINTERS *fault, void *frame) {
  (void)frame;
  printf("the program's handler around the call gets %lx\n", (unsigned long)fault->ExceptionRecord->ExceptionCode);
  return EXCEPTION_EXECUTE_HANDLER;
}
#else
static EXCEPTION_DISPOSITION handler_of_the_frame(struct _EXCEPTION_RECORD *fault, void *frame, struct _CONTEXT *context,
                                                  void *dispatcher) {
  (void)frame, (void)context, (void)dispatcher;
  printf("the program's handler around the call gets %lx\n", (unsigned long)fault->ExceptionCode);
  _exit(0);
}
#endif

__attribute__((noinline)) static void evaluate_guarded(goccia_engine engine, const char *source) {
#ifdef _WIN64
  __try1(handler_of_the_frame);
  evaluate(engine, source);
  __except1;
#else
  volatile struct {
    unsigned long previous;
    void *handler;
  } record = {__readfsdword(0), (void *)handler_of_the_frame};
  __writefsdword(0, (unsigned long)&record);
  evaluate(engine, source);
  __writefsdword(0, record.previous);
#endif
}
#endif

/* every call of a thread without an engine ends with the library's clean-ups for that thread */
static void *fail_in_a_clean_up(void *unused) {
  goccia_config *config;
  (void)unused;
  fault_settings = unusual_settings(read_settings());
  write_settings(fault_settings);
  WORKS(goccia_config_new, &config);
  return NULL;
}

static void wait_there(void *data) {
  struct turn *turn = data;
  fault_settings = read_settings(); /* a fiber begins with Windows's own, which gcc's start had changed for the thread */
  lib.goccia_unref(evaluate(turn->engine, "waitInCallback()"));
}

/* never returns: the process ends, or the program's own handler gets what `kind` is (library-test.sh has what is to come) */
static void cause_fault(const char *kind, int guarded) {
  static char first[] = "first engine", second[] = "second engine";
  char source[100];
  goccia_config *config;
  goccia_engine engine, other;
  pthread_t thread;
  fault_settings = read_settings();
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("127.0.0.1"));
  engine = create_with(config);
  other = create();
  WORKS(goccia_on_fault, engine, tell_fault, first, NULL);
  WORKS(goccia_on_fault, other, tell_fault, second, NULL);
  if (!strcmp(kind, "of-the-order")) {
    struct turn one = {.engine = engine}, another = {.engine = other};
    define_with(engine, "waitInCallback", wait_in_callback, &one, NULL);
    define_with(other, "waitInCallback", wait_in_callback, &another, NULL);
    one.first = coroutine_with(1024 * KIB, ABOVE_THE_THREAD, GUARD_PAGE, wait_there, &one);
    another.first = coroutine_with(1024 * KIB, BELOW_THE_THREAD, GUARD_PAGE, wait_there, &another);
    resume(one.first);
    resume(another.first);
    resume(one.first); /* its callback returns, and the other's call is not over */
    fail("the engine went on after calls that ended out of order");
  }
  if (!strcmp(kind, "of-the-program")) {
    define(engine, "write_nowhere", write_nowhere, NULL);
    snprintf(source, sizeof source, "try { write_nowhere() } catch {}");
  } else if (!strcmp(kind, "of-a-thread")) {
    /* GOCCIA_FAULT_INJECTION has the thread that makes the request cause it */
    snprintf(source, sizeof source, "fetch('http://127.0.0.1:9/').catch(() => {})");
  } else if (!strcmp(kind, "of-a-clean-up")) {
    snprintf(source, sizeof source, "__gocciaInjectFault('invalid-pointer@thread-cleanup')");
  } else {
    snprintf(source, sizeof source, "try { __gocciaInjectFault('%s') } catch {}", kind);
  }
#ifdef _WIN32
  SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);
  SetUnhandledExceptionFilter(last_handler);
  if (guarded) {
    evaluate_guarded(engine, source);
    printf("the program goes on\n");
    _exit(0);
  }
#else
  (void)guarded;
#endif
  lib.goccia_unref(evaluate(engine, source));
  if (!strcmp(kind, "of-a-thread")) nap(5000);
  if (!strcmp(kind, "of-a-clean-up")) {
    start(&thread, fail_in_a_clean_up, NULL);
    THREADS(pthread_join(thread, NULL));
  }
  fail("the engine went on after the fault %s", kind);
}

/* goccia_shutdown waits for a thread of an engine that is gone. library-test.sh has each end half a second late */
static void shut_down_before_a_late_thread(void) {
  struct left_work left;
  long long began;
  left = leave_work_behind();
  began = now_ms();
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  /* the thread began its half second before the engine was gone from here */
  if (now_ms() - began < 400) fail("goccia_shutdown did not wait for a request's thread: %lld ms", now_ms() - began);
  close_server(left);
  puts("goccia_shutdown waits for a request's thread that ends late");
}

/* the system has no memory for a text that a callback is to get, or for the callback: the call says so, no callback is
   told, and the engine is whole */
static void run_out_of_memory(void) {
  static const char MESSAGE[] = "EOutOfMemory: injected";
  struct log console = {0}, audit = {0}, late = {0};
  goccia_config *config;
  goccia_engine engine = create(), other = create(), nested;
  goccia_error *error = NULL;
  goccia_value list = {0};
  int i;
  WORKS(goccia_on_console, engine, log_console, &console, clean_log);
  WORKS(goccia_on_audit, engine, log_audit, &audit, clean_log);
  expect(engine, GOCCIA_OUT_OF_MEMORY,
         "__gocciaInjectFault('out-of-memory@console-text'); try { console.log('lost') } catch { globalThis.caught = 1 }", MESSAGE);
  expect_log(&console, "");
  expect_held(engine, 0);
  expect(engine, GOCCIA_OK, "console.log('next'); typeof caught", "undefined");
  expect_log(&console, "log:next;");
  expect(engine, GOCCIA_OUT_OF_MEMORY,
         "__gocciaInjectFault('out-of-memory@audit-text'); try { fetch('https://example.com/').catch(() => { caught = 1 }) }"
         " catch { globalThis.caught = 1 }", MESSAGE);
  expect_log(&audit, "");
  expect_held(engine, 0);
  expect(engine, GOCCIA_OK, "fetch('https://example.com/').catch(() => {}); console.log('last'); typeof caught", "undefined");
  if (!strstr(audit.text, "example.com")) fail("the audit of a fetch is: %s", audit.text);
  expect_log(&console, "log:last;");
  /* a nested run that there is no memory for ends alone, wherever the memory ran out. A shell command ends its script,
     with a message that tells it from the shell's other limits */
  nested = create_with(config_with_files(0, 0));
  write_file(nested, "/child.js", "1");
  expect(nested, GOCCIA_OK,
         "import { runScript } from 'goccia'; globalThis.ends = [['nested-engine', false], ['nested-files', false],"
         " ['nested-engine', true], ['nested-files', true]].map(([site, sandbox]) => {"
         " __gocciaInjectFault('out-of-memory@' + site);"
         " const r = runScript('/child.js', sandbox ? { sandbox, copy: ['/child.js'] } : {});"
         " return r.ok + ' ' + r.failureKind + ' ' + r.stderr.trim() }); globalThis.again = runScript('/child.js').ok; 1", "1");
  expect(nested, GOCCIA_OK, "String(new Set(ends).size) + again + ends[0]",
         "1truefalse resource-limit the machine has no memory for a run of runScript or a shell command");
  expect(nested, GOCCIA_SANDBOX_LIMIT,
         "import { $ } from 'goccia'; __gocciaInjectFault('out-of-memory@shell'); try { await $`echo 1` }"
         " catch { globalThis.caught = 1 }", "the machine has no memory for a run of runScript or a shell command");
  expect(nested, GOCCIA_OK, "typeof caught", "undefined");
  /* also while what the script gave is copied. The work that waited is dropped with the script */
  expect(nested, GOCCIA_SANDBOX_LIMIT,
         "import { $ } from 'goccia'; setTimeout(() => { globalThis.late = 1 }, 0); __gocciaInjectFault('out-of-memory@sandbox-strings');"
         " try { await $`echo 1`.env({ A: '1' }) } catch { globalThis.caught = 1 }",
         "the machine has no memory for a run of runScript or a shell command");
  expect(nested, GOCCIA_SANDBOX_LIMIT,
         "import { runScript } from 'goccia'; setTimeout(() => { globalThis.late = 1 }, 0); __gocciaInjectFault('out-of-memory@sandbox-strings');"
         " try { runScript('/child.js', { sandbox: true, copy: ['/child.js'] }) } catch { globalThis.caught = 1 }",
         "the machine has no memory for a run of runScript or a shell command");
  expect(nested, GOCCIA_OK, "typeof caught + typeof late", "undefinedundefined");
  destroy(nested);
  /* a list that cannot be finished lets go of what it has */
  nested = create_with(config_with_files(0, 0));
  for (i = 0; i < 100; i++) {
    char path[16];
    sprintf(path, "/%d", i);
    write_file(nested, path, "");
  }
  expect(nested, GOCCIA_OK, "1", "1"); /* the table's first row, which the next result needs too */
  expect(nested, GOCCIA_OK, "__gocciaInjectFault('out-of-memory@young-handles'); 1", "1");
  FAILS_ONCE(GOCCIA_OUT_OF_MEMORY, goccia_file_list, nested, &list);
  expect_held(nested, 0);
  expect(nested, GOCCIA_OK, "__gocciaInjectFault('out-of-memory@scoped-handles'); 1", "1");
  FAILS_ONCE(GOCCIA_OUT_OF_MEMORY, goccia_file_list, nested, &list);
  expect_held(nested, 0);
  /* its error has every text, though only the message says anything */
  expect(nested, GOCCIA_OK, "__gocciaInjectFault('out-of-memory@scoped-handles'); 1", "1");
  if (lib.goccia_file_list(nested, &list, &error) != GOCCIA_OUT_OF_MEMORY || strcmp(lib.goccia_error_message(error, NULL), MESSAGE) ||
      *lib.goccia_error_name(error, NULL) || *lib.goccia_error_stack(error, NULL) || *lib.goccia_error_file(error, NULL) ||
      *lib.goccia_error_feature(error, NULL))
    fail("the error is %s: %s", lib.goccia_error_name(error, NULL), lib.goccia_error_message(error, NULL));
  lib.goccia_error_free(error);
  WORKS(goccia_file_list, nested, &list);
  expect_held(nested, 1);
  lib.goccia_unref(list);
  destroy(nested);
  /* a callback that could not be set is not there, and its data stays the program's */
  expect(other, GOCCIA_OK, "__gocciaInjectFault('out-of-memory@new-callback'); 1", "1");
  FAILS_ONCE(GOCCIA_OUT_OF_MEMORY, goccia_on_audit, other, log_audit, &late, clean_log);
  expect(other, GOCCIA_OK, "__gocciaInjectFault('out-of-memory@new-callback'); fetch('https://example.com/').catch(() => {}); 1", "1");
  FAILS_ONCE(GOCCIA_OUT_OF_MEMORY, goccia_on_unhandled_rejection, other, log_rejection, &late, clean_log);
  expect(other, GOCCIA_OK, "Promise.reject(1); 1", "1");
  expect_log(&late, "");
  if (late.cleaned) fail("the data of a callback that was not set was cleaned up");
  WORKS(goccia_on_unhandled_rejection, other, log_rejection, &late, clean_log);
  expect(other, GOCCIA_OK, "Promise.reject(2); 1", "1");
  expect_log(&late, "rejection:2;");
  destroy(engine);
  destroy(other);
  /* the thread of a request goes on too, or the fetch would never settle and goccia_shutdown would not return */
  WORKS(goccia_config_new, &config);
  WORKS(goccia_config_allow, config, GOCCIA_CAPABILITY_NET, SIZED("127.0.0.1"));
  engine = create_with(config);
  lib.goccia_unref(evaluate(engine, "__gocciaInjectFault('out-of-memory@fetch-worker'); globalThis.answer = 'none';"
                                    "fetch('http://127.0.0.1:9/').catch((e) => { answer = e.message })"));
  WORKS(goccia_run_pending, engine, 10000);
  expect(engine, GOCCIA_OK, "answer", "fetch failed: the request ended without an answer");
  destroy(engine);
  if (lib.goccia_shutdown() != GOCCIA_OK) fail("goccia_shutdown failed");
  if (console.cleaned != 1 || audit.cleaned != 1 || late.cleaned != 1)
    fail("%d, %d and %d clean-ups", console.cleaned, audit.cleaned, late.cleaned);
  puts("without memory for a callback's text or a request, the program is told and the engine goes on");
}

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

#ifdef LINKED
/* the system loaded the library before main, and this program has set no handler */
static void no_handlers(void) {
#ifndef _WIN32
  int i;
  for (i = 1; i < 32; i++) {
    struct sigaction now;
    if (i == SIGKILL || i == SIGSTOP) continue;
    if (sigaction(i, NULL, &now)) fail("sigaction of signal %d", i);
    if (now.sa_handler != SIG_DFL && now.sa_handler != SIG_IGN) fail("signal %d has a handler at the start", i);
  }
#endif
}
#endif

int main(int argc, char **argv) {
  struct settings host = read_settings();
  pthread_t watcher;
  size_t i;
#ifdef LINKED
  no_handlers();
#endif
  expect_signals("the start", 1);
  setvbuf(stdout, NULL, _IONBF, 0);
  if (argc > 1 && strcmp(argv[1], "--print-script") == 0) {
    puts(ARITHMETIC_SETUP "console.log(" ARITHMETIC_VALUES "); }");
    return 0;
  }
  if (argc > 1 && strcmp(argv[1], "--print-result") == 0) {
    puts(ARITHMETIC_RESULT);
    return 0;
  }
  library_path = argc > 1 && *argv[1] ? argv[1] : NULL;
  bytecode_path = argc > 2 ? argv[2] : NULL;
  start(&watcher, watch, (void *)(intptr_t)600);
  load(library_path);
  expect_settings("loading the library", host);
  if (bytecode_path && strcmp(bytecode_path, "--console") == 0) {
    write_console();
    return 0;
  }
  if (bytecode_path && strcmp(bytecode_path, "--fault") == 0) cause_fault(argc > 3 ? argv[3] : "", argc > 4);
  if (bytecode_path && strcmp(bytecode_path, "--out-of-memory") == 0) {
    run_out_of_memory();
    return 0;
  }
  if (bytecode_path && strcmp(bytecode_path, "--late-thread") == 0) {
    shut_down_before_a_late_thread();
    return 0;
  }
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
  if (bytecode_path && strcmp(bytecode_path, "--case") == 0) {
    i = argc > 3 ? strtoul(argv[3], NULL, 10) : 0;
    if (i >= sizeof CASES / sizeof CASES[0]) return 2;
    atomic_store(&current_case, CASES[i].name);
    bytecode_path = NULL;
    CASES[i].run();
    expect_settings("the case", host);
    printf("case %d, %s, passed\n", (int)i, CASES[i].name);
    return 0;
  }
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
