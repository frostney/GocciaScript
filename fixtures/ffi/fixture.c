// Tiny fixture shared library for FFI integration tests.
// Build: bash fixtures/ffi/build.sh

#if defined(__APPLE__)
#define _XOPEN_SOURCE 600  // ucontext.h asks for it,
#define _DARWIN_C_SOURCE   // and without this it hides the rest.
#elif defined(__linux__)
#define _GNU_SOURCE
#endif

#include <string.h>
#include <stdio.h>
#include <stdlib.h>
#include <stddef.h>
#include <stdint.h>
#include <stdarg.h>
#include <stdbool.h>

#if defined(_WIN32)
#include <windows.h>
#include <io.h>
#define write _write
#else
#include <unistd.h>
#include <pthread.h>
#include <sys/mman.h>
#include <ucontext.h>
#endif

// The release and nightly archives ship this library beside the tests that
// open it (#2874), so it has to load wherever the archive's binaries start.
// Since glibc 2.34 the default pthread_create and the other pthread_* functions
// below are GLIBC_2.34, above aarch64's limit of 2.17 in check-glibc-floor.sh, so bind
// them to the versions every glibc has (x86_64 too, whose binaries need 2.29).
// Before 2.34 those versions live in libpthread.so.0, which the GocciaScript
// binaries that load this library already list as needed. ci.yml's test job
// runs check-glibc-floor.sh on the library before it is uploaded.
#if defined(__linux__) && defined(__GLIBC__)
#  if defined(__x86_64__)
__asm__(".symver pthread_create,pthread_create@GLIBC_2.2.5");
__asm__(".symver pthread_join,pthread_join@GLIBC_2.2.5");
__asm__(".symver pthread_key_create,pthread_key_create@GLIBC_2.2.5");
__asm__(".symver pthread_setspecific,pthread_setspecific@GLIBC_2.2.5");
#  elif defined(__aarch64__)
__asm__(".symver pthread_create,pthread_create@GLIBC_2.17");
__asm__(".symver pthread_join,pthread_join@GLIBC_2.17");
__asm__(".symver pthread_key_create,pthread_key_create@GLIBC_2.17");
__asm__(".symver pthread_setspecific,pthread_setspecific@GLIBC_2.17");
#  endif
#endif

// -- Integer arithmetic -----------------------------------------------------

int add_i32(int a, int b) {
  return a + b;
}

int mul_i32(int a, int b) {
  return a * b;
}

int negate_i32(int a) {
  return -a;
}

int identity_i32(int a) {
  return a;
}

// -- Functions that remove their own arguments -------------------------------

// On 32-bit x86 Windows, the functions of the Windows API are stdcall: the
// called function removes its arguments from the stack, not the caller. The
// label keeps the exported name free of the "@12" that stdcall adds to it.
// Every other target has one convention, and there these are plain functions.
#if defined(_WIN32) && defined(__i386__)
#  define FFI_STDCALL __attribute__((stdcall))
#  define FFI_PLAIN_NAME(name) __asm__("_" #name)
#else
#  define FFI_STDCALL
#  define FFI_PLAIN_NAME(name)
#endif

int32_t FFI_STDCALL ffi_stdcall_digits(int32_t a, int32_t b, int32_t c)
  FFI_PLAIN_NAME(ffi_stdcall_digits);
int32_t FFI_STDCALL ffi_stdcall_digits(int32_t a, int32_t b, int32_t c) {
  return a * 100 + b * 10 + c;
}

double FFI_STDCALL ffi_stdcall_scale(double value, int32_t factor)
  FFI_PLAIN_NAME(ffi_stdcall_scale);
double FFI_STDCALL ffi_stdcall_scale(double value, int32_t factor) {
  return value * factor;
}

// -- Booleans ---------------------------------------------------------------

int32_t ffi_v2_select_by_flag(bool flag, int32_t value) {
  return flag ? value : -value;
}

int32_t ffi_v2_select_by_flag_and_label(const char* label, bool flag, int32_t value) {
  int32_t total = value + (int32_t)strlen(label);
  return flag ? total : -total;
}

int32_t ffi_v2_signed_i8_to_i32(int8_t value) {
  return value;
}

int32_t ffi_v2_signed_i16_to_i32(int16_t value) {
  return value;
}

// -- Void / no-arg ----------------------------------------------------------

static int call_count = 0;

void increment_counter(void) {
  call_count++;
}

int get_counter(void) {
  return call_count;
}

int get_answer(void) {
  return 42;
}

// -- Floating point ---------------------------------------------------------

double add_f64(double a, double b) {
  return a + b;
}

double mul_f64(double a, double b) {
  return a * b;
}

double pi(void) {
  return 3.14159265358979323846;
}

float add_f32(float a, float b) {
  return a + b;
}

float mixed_f32_i32(float value, int32_t scale, float offset) {
  return value * scale + offset;
}

float mixed_f32_pointer(float value, const int32_t* scale, float offset) {
  if (!scale) return offset;
  return value * *scale + offset;
}

// -- Strings ----------------------------------------------------------------

int string_length(const char* s) {
  if (!s) return -1;
  return (int)strlen(s);
}

// Returns a static string (caller must NOT free)
const char* greeting(void) {
  return "hello from C";
}

// UTF-8 bytes for "h\u00e9llo \U0001f600". Hex escapes avoid depending on the
// fixture source file's execution character set.
const char* greeting_unicode(void) {
  return "h\xC3\xA9llo \xF0\x9F\x98\x80";
}

// A UTF-8 encoding of a lone UTF-16 high surrogate, which is never valid
// Unicode scalar value data.
const char* invalid_utf8(void) {
  static const char value[] = { (char)0xED, (char)0xA0, (char)0x80, '\0' };
  return value;
}

// -- Pointers ---------------------------------------------------------------

int is_null(void* p) {
  return p == NULL ? 1 : 0;
}

void write_i32(int* dst, int value) {
  if (dst) *dst = value;
}

int read_i32(const int* src) {
  if (!src) return 0;
  return *src;
}

// -- Multi-arg --------------------------------------------------------------

int sum6(int a, int b, int c, int d, int e, int f) {
  return a + b + c + d + e + f;
}

int sum9(
  int a,
  int b,
  int c,
  int d,
  int e,
  int f,
  int g,
  int h,
  int i
) {
  return a + b + c + d + e + f + g + h + i;
}

double sum4_f64(double a, double b, double c, double d) {
  return a + b + c + d;
}

// -- Mixed integer/float args -----------------------------------------------

double scale_f64(int factor, double value) {
  return factor * value;
}

double weighted_sum(double a, int weight_a, double b, int weight_b) {
  return a * weight_a + b * weight_b;
}

int round_f64(double value) {
  return (int)(value + 0.5);
}

double index_scale(int index, double scale, int offset) {
  return (index + offset) * scale;
}

double mixed5(int a, double b, int c, double d, int e) {
  return a + b + c + d + e;
}

double mixed6(int a, double b, int c, double d, int e, double f) {
  return a + b + c + d + e + f;
}

double mixed8(int a, double b, int c, double d, int e, double f, int g, double h) {
  return a + b + c + d + e + f + g + h;
}

// -- Variadic calls ---------------------------------------------------------

int32_t ffi_variadic_sum_i32(int32_t count, ...) {
  int32_t result = 0;
  int32_t index;
  va_list args;

  va_start(args, count);
  for (index = 0; index < count; index++) {
    result += va_arg(args, int);
  }
  va_end(args);
  return result;
}

double ffi_variadic_promotions(const char* label, ...) {
  int bool_value;
  int narrow_value;
  double float_value;
  const char* text_value;
  double result;
  va_list args;

  va_start(args, label);
  bool_value = va_arg(args, int);
  narrow_value = va_arg(args, int);
  float_value = va_arg(args, double);
  text_value = va_arg(args, const char*);
  va_end(args);

  result = (double)strlen(label);
  result += bool_value;
  result += narrow_value;
  result += float_value;
  result += (double)strlen(text_value);
  return result;
}

double ffi_variadic_scaled_sum_f64(double scale, int32_t count, ...) {
  double result = 0.0;
  int32_t index;
  va_list args;

  va_start(args, count);
  for (index = 0; index < count; index++) {
    result += va_arg(args, double);
  }
  va_end(args);
  return result * scale;
}

// -- FFI v2 callbacks ------------------------------------------------------

typedef int32_t (*ffi_v2_i32_callback)(int32_t value);
typedef int8_t (*ffi_v2_i8_callback)(void);
typedef int16_t (*ffi_v2_i16_callback)(void);
typedef void (*ffi_v2_void_callback)(void);
typedef int (*ffi_v2_compare_i32_callback)(const void* left, const void* right);
typedef int32_t (*ffi_v2_sum9_callback)(
  int32_t a,
  int32_t b,
  int32_t c,
  int32_t d,
  int32_t e,
  int32_t f,
  int32_t g,
  int32_t h,
  int32_t i
);

static ffi_v2_i32_callback ffi_v2_stored_i32_callback = NULL;
static int32_t ffi_v2_callback_progress = 0;

int32_t ffi_v2_call_i32_callback(ffi_v2_i32_callback callback, int32_t value) {
  return callback(value);
}

int32_t ffi_v2_call_i8_callback(ffi_v2_i8_callback callback) {
  return callback();
}

int32_t ffi_v2_call_i16_callback(ffi_v2_i16_callback callback) {
  return callback();
}

void* ffi_v2_callback_then_pointer(ffi_v2_void_callback callback) {
  callback();
  return (void*)get_answer;
}

void ffi_v2_sort_i32(
  int32_t* values,
  int32_t length,
  ffi_v2_compare_i32_callback compare
) {
  qsort(values, (size_t)length, sizeof(int32_t), compare);
}

void ffi_v2_store_i32_callback(ffi_v2_i32_callback callback) {
  ffi_v2_stored_i32_callback = callback;
}

int32_t ffi_v2_invoke_stored_i32_callback(int32_t value) {
  if (!ffi_v2_stored_i32_callback) return -1;
  return ffi_v2_stored_i32_callback(value);
}

void ffi_v2_clear_stored_i32_callback(void) {
  ffi_v2_stored_i32_callback = NULL;
}

int32_t ffi_v2_call_i32_callback_twice(
  ffi_v2_i32_callback callback,
  int32_t value
) {
  int32_t first;
  int32_t second;

  ffi_v2_callback_progress = 0;
  first = callback(value);
  ffi_v2_callback_progress = 1;
  second = callback(value + 1);
  ffi_v2_callback_progress = 2;
  return first + second;
}

int32_t ffi_v2_get_callback_progress(void) {
  return ffi_v2_callback_progress;
}

int32_t ffi_v2_call_sum9_callback(ffi_v2_sum9_callback callback) {
  return callback(1, 2, 3, 4, 5, 6, 7, 8, 9);
}

// -- FFI v2 aggregate types ------------------------------------------------

typedef struct {
  double x;
  double y;
} ffi_v2_point;

typedef struct {
  double first;
  double second;
  double third;
} ffi_v2_large_vector;

typedef struct {
  uint8_t tag;
  double value;
  uint16_t code;
} ffi_v2_aligned_record;

typedef struct {
  double value;
  int32_t tag;
} ffi_v2_mixed_record;

typedef struct {
  uint8_t values[4];
} ffi_v2_bytes4;

typedef union {
  uint32_t as_u32;
  uint8_t as_bytes[4];
} ffi_v2_word;

typedef union {
  double as_double;
  double alternate;
} ffi_v2_double_union;

typedef struct {
  float first;
  float second;
  float third;
} ffi_v2_float3;

typedef struct {
  float value;
} ffi_v2_float1;

typedef struct {
  ffi_v2_bytes4 header;
  ffi_v2_word payload;
  ffi_v2_point point;
} ffi_v2_composite;

typedef struct {
  void* pointer;
} ffi_v2_pointer_holder;

typedef struct {
  uint8_t bytes[8192];
} ffi_v2_large_byte_array;

typedef struct {
  int32_t buffer;
  int32_t byteOffset;
} ffi_metadata_collision;

typedef struct {
  float x;
  float y;
} ffi_billboard_vector2;

typedef struct {
  float x;
  float y;
  float z;
} ffi_billboard_vector3;

typedef struct {
  float x;
  float y;
  float width;
  float height;
} ffi_billboard_rectangle;

typedef struct {
  ffi_billboard_vector3 position;
  ffi_billboard_vector3 target;
  ffi_billboard_vector3 up;
  float fovy;
  int32_t projection;
} ffi_billboard_camera3d;

typedef struct {
  uint32_t id;
  int32_t width;
  int32_t height;
  int32_t mipmaps;
  int32_t format;
} ffi_billboard_texture2d;

typedef struct {
  uint8_t r;
  uint8_t g;
  uint8_t b;
  uint8_t a;
} ffi_billboard_color;

ffi_v2_point ffi_v2_add_points(ffi_v2_point left, ffi_v2_point right) {
  ffi_v2_point result;
  result.x = left.x + right.x;
  result.y = left.y + right.y;
  return result;
}

double ffi_v2_point_distance_squared(ffi_v2_point left, ffi_v2_point right) {
  double dx = right.x - left.x;
  double dy = right.y - left.y;
  return dx * dx + dy * dy;
}

float ffi_v2_mixed_point_f32(
  float scale,
  ffi_v2_point point,
  float offset
) {
  return scale * (float)(point.x + point.y) + offset;
}

double ffi_variadic_point_checksum(int32_t count, ...) {
  double result = 0.0;
  int32_t index;
  va_list args;

  va_start(args, count);
  for (index = 0; index < count; index++) {
    ffi_v2_point point = va_arg(args, ffi_v2_point);
    result += point.x + point.y;
  }
  va_end(args);
  return result;
}

int32_t ffi_metadata_collision_checksum(ffi_metadata_collision value) {
  return value.buffer + value.byteOffset;
}

double ffi_draw_billboard_pro_checksum(
  ffi_billboard_camera3d camera,
  ffi_billboard_texture2d texture,
  ffi_billboard_rectangle source,
  ffi_billboard_vector3 position,
  ffi_billboard_vector3 up,
  ffi_billboard_vector2 size,
  ffi_billboard_vector2 origin,
  float rotation,
  ffi_billboard_color tint
) {
  return camera.position.x + camera.target.y + camera.up.z + camera.fovy +
    camera.projection + texture.id + texture.width + texture.height +
    texture.mipmaps + texture.format + source.x + source.y + source.width +
    source.height + position.x + position.y + position.z + up.x + up.y + up.z +
    size.x + size.y + origin.x + origin.y + rotation + tint.r + tint.g +
    tint.b + tint.a;
}

void ffi_v2_translate_point(
  ffi_v2_point* point,
  double delta_x,
  double delta_y
) {
  point->x += delta_x;
  point->y += delta_y;
}

ffi_v2_large_vector ffi_v2_make_large_vector(double seed) {
  ffi_v2_large_vector result;
  result.first = seed;
  result.second = seed + 1.0;
  result.third = seed + 2.0;
  return result;
}

double ffi_v2_sum_large_vector(ffi_v2_large_vector value) {
  return value.first + value.second + value.third;
}

double ffi_v2_aligned_record_checksum(ffi_v2_aligned_record value) {
  return (double)value.tag + value.value + (double)value.code;
}

ffi_v2_mixed_record ffi_v2_make_mixed_record(double value, int32_t tag) {
  ffi_v2_mixed_record result;
  result.value = value;
  result.tag = tag;
  return result;
}

double ffi_v2_mixed_record_under_register_pressure(
  int32_t first,
  int32_t second,
  int32_t third,
  int32_t fourth,
  int32_t fifth,
  int32_t sixth,
  int32_t seventh,
  ffi_v2_mixed_record value
) {
  return first + second + third + fourth + fifth + sixth + seventh +
    value.value + value.tag;
}

int32_t ffi_v2_aligned_record_size(void) {
  return (int32_t)sizeof(ffi_v2_aligned_record);
}

int32_t ffi_v2_aligned_record_alignment(void) {
  struct ffi_v2_alignment_probe {
    char prefix;
    ffi_v2_aligned_record value;
  };
  return (int32_t)offsetof(struct ffi_v2_alignment_probe, value);
}

int32_t ffi_v2_aligned_record_value_offset(void) {
  return (int32_t)offsetof(ffi_v2_aligned_record, value);
}

int32_t ffi_v2_aligned_record_code_offset(void) {
  return (int32_t)offsetof(ffi_v2_aligned_record, code);
}

ffi_v2_bytes4 ffi_v2_reverse_bytes4(ffi_v2_bytes4 value) {
  ffi_v2_bytes4 result;
  result.values[0] = value.values[3];
  result.values[1] = value.values[2];
  result.values[2] = value.values[1];
  result.values[3] = value.values[0];
  return result;
}

ffi_v2_word ffi_v2_add_to_word(ffi_v2_word value, uint32_t amount) {
  value.as_u32 += amount;
  return value;
}

uint8_t ffi_v2_word_first_byte(ffi_v2_word value) {
  return value.as_bytes[0];
}

ffi_v2_double_union ffi_v2_add_to_double_union(
  ffi_v2_double_union value,
  double amount
) {
  value.as_double += amount;
  return value;
}

double ffi_v2_point_after_seven_doubles(
  double first,
  double second,
  double third,
  double fourth,
  double fifth,
  double sixth,
  double seventh,
  ffi_v2_point value
) {
  return first + second + third + fourth + fifth + sixth + seventh +
    value.x + value.y;
}

double ffi_v2_compact_spilled_hfas(
  ffi_v2_double_union first,
  ffi_v2_double_union second,
  ffi_v2_double_union third,
  ffi_v2_double_union fourth,
  ffi_v2_double_union fifth,
  ffi_v2_double_union sixth,
  ffi_v2_float3 value,
  ffi_v2_float1 tail
) {
  return first.as_double + second.as_double + third.as_double +
    fourth.as_double + fifth.as_double + sixth.as_double + value.first +
    value.second + value.third + tail.value;
}

ffi_v2_composite ffi_v2_transform_composite(ffi_v2_composite value) {
  value.header.values[0] += 10;
  value.payload.as_u32 += 20;
  value.point.x += 30.0;
  value.point.y += 40.0;
  return value;
}

ffi_v2_pointer_holder ffi_v2_get_answer_pointer_holder(void) {
  ffi_v2_pointer_holder result;
  result.pointer = (void*)get_answer;
  return result;
}

int32_t ffi_v2_sum_large_byte_array(ffi_v2_large_byte_array value) {
  return value.bytes[0] + value.bytes[4096] + value.bytes[8191];
}

ffi_v2_large_byte_array ffi_v2_make_large_byte_array(uint8_t seed) {
  ffi_v2_large_byte_array result;
  memset(result.bytes, 0, sizeof(result.bytes));
  result.bytes[0] = seed;
  result.bytes[4096] = (uint8_t)(seed + 1);
  result.bytes[8191] = (uint8_t)(seed + 2);
  return result;
}

int32_t ffi_v2_composite_header_offset(void) {
  return (int32_t)offsetof(ffi_v2_composite, header);
}

int32_t ffi_v2_composite_payload_offset(void) {
  return (int32_t)offsetof(ffi_v2_composite, payload);
}

int32_t ffi_v2_composite_point_offset(void) {
  return (int32_t)offsetof(ffi_v2_composite, point);
}

// -- FFI v2 callback ABI coverage -----------------------------------------

typedef ffi_v2_point (*ffi_v2_point_callback)(ffi_v2_point value);
typedef ffi_v2_mixed_record (*ffi_v2_mixed_record_callback)(
  ffi_v2_mixed_record value
);
typedef ffi_v2_large_vector (*ffi_v2_large_vector_callback)(
  ffi_v2_large_vector value
);
typedef ffi_v2_double_union (*ffi_v2_double_union_callback)(
  ffi_v2_double_union value
);
typedef double (*ffi_v2_exhausted_hfa_callback)(
  double first,
  double second,
  double third,
  double fourth,
  double fifth,
  double sixth,
  double seventh,
  ffi_v2_point value
);
typedef double (*ffi_v2_compact_spilled_hfa_callback)(
  ffi_v2_double_union first,
  ffi_v2_double_union second,
  ffi_v2_double_union third,
  ffi_v2_double_union fourth,
  ffi_v2_double_union fifth,
  ffi_v2_double_union sixth,
  ffi_v2_float3 value,
  ffi_v2_float1 tail
);

static double ffi_v2_last_large_callback_sum = 0.0;
static double ffi_v2_last_large_callback_input_sum = 0.0;

ffi_v2_point ffi_v2_call_point_callback(
  ffi_v2_point_callback callback,
  ffi_v2_point value
) {
  return callback(value);
}

ffi_v2_mixed_record ffi_v2_call_mixed_record_callback(
  ffi_v2_mixed_record_callback callback,
  ffi_v2_mixed_record value
) {
  return callback(value);
}

ffi_v2_double_union ffi_v2_call_double_union_callback(
  ffi_v2_double_union_callback callback,
  ffi_v2_double_union value
) {
  return callback(value);
}

double ffi_v2_call_exhausted_hfa_callback(
  ffi_v2_exhausted_hfa_callback callback
) {
  ffi_v2_point value = { 8.0, 9.0 };
  return callback(1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, value);
}

double ffi_v2_call_compact_spilled_hfa_callback(
  ffi_v2_compact_spilled_hfa_callback callback
) {
  ffi_v2_double_union first;
  ffi_v2_double_union second;
  ffi_v2_double_union third;
  ffi_v2_double_union fourth;
  ffi_v2_double_union fifth;
  ffi_v2_double_union sixth;
  ffi_v2_float3 value = { 7.0f, 8.0f, 9.0f };
  ffi_v2_float1 tail = { 10.0f };
  first.as_double = 1.0;
  second.as_double = 2.0;
  third.as_double = 3.0;
  fourth.as_double = 4.0;
  fifth.as_double = 5.0;
  sixth.as_double = 6.0;
  return callback(first, second, third, fourth, fifth, sixth, value, tail);
}

ffi_v2_large_vector ffi_v2_call_large_vector_callback(
  ffi_v2_large_vector_callback callback,
  ffi_v2_large_vector value
) {
  return callback(value);
}

void ffi_v2_capture_large_callback_result(
  ffi_v2_large_vector_callback callback,
  ffi_v2_large_vector value
) {
  ffi_v2_large_vector result = callback(value);
  ffi_v2_last_large_callback_input_sum =
    value.first + value.second + value.third;
  ffi_v2_last_large_callback_sum =
    result.first + result.second + result.third;
}

double ffi_v2_get_last_large_callback_sum(void) {
  return ffi_v2_last_large_callback_sum;
}

double ffi_v2_get_last_large_callback_input_sum(void) {
  return ffi_v2_last_large_callback_input_sum;
}

typedef struct {
  ffi_v2_i32_callback callback;
  int32_t value;
  int32_t result;
} ffi_v2_foreign_callback_call;

typedef struct {
  ffi_v2_i32_callback callback;
  int32_t value;
} ffi_v2_callback_holder;

typedef struct {
  ffi_v2_large_vector_callback callback;
  ffi_v2_large_vector value;
  ffi_v2_large_vector result;
} ffi_v2_foreign_large_callback_call;

// A thread's function is `FFI_THREAD name(void* context)` and returns 0.
#if defined(_WIN32)
#  define FFI_THREAD static DWORD WINAPI
typedef DWORD (WINAPI *ffi_thread_function)(void* context);
#else
#  define FFI_THREAD static void*
typedef void* (*ffi_thread_function)(void* context);
#endif

// Runs a function on a thread of its own and waits for its end. False when
// there is no thread to be had.
static bool ffi_run_on_new_thread(ffi_thread_function function, void* context) {
#if defined(_WIN32)
  HANDLE thread = CreateThread(NULL, 0, function, context, 0, NULL);
  if (thread == NULL) return false;
  WaitForSingleObject(thread, INFINITE);
  CloseHandle(thread);
#else
  pthread_t thread;
  if (pthread_create(&thread, NULL, function, context) != 0) return false;
  pthread_join(thread, NULL);
#endif
  return true;
}

FFI_THREAD ffi_v2_foreign_callback_thread(void* context) {
  ffi_v2_foreign_callback_call* call = (ffi_v2_foreign_callback_call*)context;
  call->result = call->callback(call->value);
  return 0;
}

FFI_THREAD ffi_v2_foreign_large_callback_thread(void* context) {
  ffi_v2_foreign_large_callback_call* call =
    (ffi_v2_foreign_large_callback_call*)context;
  call->result = call->callback(call->value);
  return 0;
}

int32_t ffi_v2_call_i32_callback_on_foreign_thread(
  ffi_v2_i32_callback callback,
  int32_t value
) {
  ffi_v2_foreign_callback_call call = { callback, value, -1 };
  if (!ffi_run_on_new_thread(ffi_v2_foreign_callback_thread, &call)) return -2;
  return call.result;
}

int32_t ffi_v2_call_callback_then_foreign_thread(
  ffi_v2_i32_callback callback,
  int32_t value
) {
  callback(value);
  return ffi_v2_call_i32_callback_on_foreign_thread(callback, value + 1);
}

int32_t ffi_v2_call_callback_holder_on_foreign_thread(
  ffi_v2_callback_holder holder
) {
  ffi_v2_foreign_callback_call call = { holder.callback, holder.value, -1 };
  if (!ffi_run_on_new_thread(ffi_v2_foreign_callback_thread, &call)) return -2;
  return call.result;
}

void ffi_v2_capture_large_callback_result_on_foreign_thread(
  ffi_v2_large_vector_callback callback,
  ffi_v2_large_vector value
) {
  ffi_v2_foreign_large_callback_call call;
  call.callback = callback;
  call.value = value;
  memset(&call.result, 0xff, sizeof(call.result));

  if (!ffi_run_on_new_thread(ffi_v2_foreign_large_callback_thread, &call)) {
    ffi_v2_last_large_callback_sum = -2.0;
    return;
  }

  ffi_v2_last_large_callback_sum =
    call.result.first + call.result.second + call.result.third;
}

// -- FFI v2 callbacks and the registers they must keep ---------------------

typedef double (*ffi_v2_f64_callback)(double value);

// Calls back with a value of its own in both halves of xmm6 to xmm15, which a
// Windows x64 callee has to keep. Returns a bit for each half that changed, the
// lower half of xmm6 first. No other ABI has the callee keep whole vector
// registers, so it only calls back elsewhere.
int32_t ffi_v2_xmm_halves_changed_by_callback(ffi_v2_f64_callback callback,
                                              double value) {
#if defined(_WIN64) && defined(__x86_64__)
  static const int count = 160;
  unsigned char before[160], after[160];
  // The callee may change rax and rcx, so both are read and written.
  ffi_v2_f64_callback target = callback;
  const double *argument = &value;
  int32_t changed = 0;
  for (int i = 0; i < count; i++) before[i] = (unsigned char)(i * 7 + 1);
  __asm__ volatile(
      "movups (%[in]), %%xmm6\n\t"
      "movups 16(%[in]), %%xmm7\n\t"
      "movups 32(%[in]), %%xmm8\n\t"
      "movups 48(%[in]), %%xmm9\n\t"
      "movups 64(%[in]), %%xmm10\n\t"
      "movups 80(%[in]), %%xmm11\n\t"
      "movups 96(%[in]), %%xmm12\n\t"
      "movups 112(%[in]), %%xmm13\n\t"
      "movups 128(%[in]), %%xmm14\n\t"
      "movups 144(%[in]), %%xmm15\n\t"
      "movsd (%[argument]), %%xmm0\n\t"
      "movq %%rsp, %%rbx\n\t"
      "andq $-16, %%rsp\n\t"
      "subq $32, %%rsp\n\t"
      "call *%[target]\n\t"
      "movq %%rbx, %%rsp\n\t"
      "movups %%xmm6, (%[out])\n\t"
      "movups %%xmm7, 16(%[out])\n\t"
      "movups %%xmm8, 32(%[out])\n\t"
      "movups %%xmm9, 48(%[out])\n\t"
      "movups %%xmm10, 64(%[out])\n\t"
      "movups %%xmm11, 80(%[out])\n\t"
      "movups %%xmm12, 96(%[out])\n\t"
      "movups %%xmm13, 112(%[out])\n\t"
      "movups %%xmm14, 128(%[out])\n\t"
      "movups %%xmm15, 144(%[out])\n\t"
      : [target] "+a"(target), [argument] "+c"(argument)
      : [in] "S"(before), [out] "D"(after)
      : "rbx", "rdx", "r8", "r9", "r10", "r11", "cc", "memory", "xmm0", "xmm1",
        "xmm2", "xmm3", "xmm4", "xmm5", "xmm6", "xmm7", "xmm8", "xmm9", "xmm10",
        "xmm11", "xmm12", "xmm13", "xmm14", "xmm15");
  for (int i = 0; i < count; i++)
    if (before[i] != after[i]) changed |= 1 << (i / 8);
  return changed;
#else
  callback(value);
  return 0;
#endif
}

// -- Small aggregates on the stack ----------------------------------------
//
// On ARM64 the first eight integers fill the registers, so `before`, the
// aggregate and `after` are on the stack. A call gives before * 1e8 + parts *
// 100 + after, which has the digits of each value in a place of its own.

typedef struct { uint8_t first, second, third; } ffi_v2_bytes3;
typedef struct { int32_t first; } ffi_v2_int1;
typedef struct { int32_t first, second, third; } ffi_v2_int3;
typedef union { ffi_v2_int3 as_ints; uint8_t as_bytes[12]; } ffi_v2_int3_union;
typedef struct { float first, second; } ffi_v2_float2;
typedef struct { int32_t values[5]; } ffi_v2_int5;

#define FFI_V2_SPILLED(name, type, parts, ...) \
  typedef double (*ffi_v2_spilled_##name##_callback)( \
    int32_t, int32_t, int32_t, int32_t, int32_t, int32_t, int32_t, int32_t, \
    uint8_t, type, uint8_t \
  ); \
  double ffi_v2_spilled_##name( \
    int32_t a, int32_t b, int32_t c, int32_t d, int32_t e, int32_t f, \
    int32_t g, int32_t h, uint8_t before, type value, uint8_t after \
  ) { \
    if (a + b + c + d + e + f + g + h != 36) return -1.0; \
    return before * 1e8 + (parts) * 100.0 + after; \
  } \
  double ffi_v2_call_spilled_##name##_callback( \
    ffi_v2_spilled_##name##_callback callback \
  ) { \
    type value = __VA_ARGS__; \
    return callback(1, 2, 3, 4, 5, 6, 7, 8, 9, value, 14); \
  }

FFI_V2_SPILLED(bytes3, ffi_v2_bytes3,
  value.first * 1e4 + value.second * 1e2 + value.third, { 11, 12, 13 })
FFI_V2_SPILLED(int1, ffi_v2_int1, value.first, { 111213 })
FFI_V2_SPILLED(int3, ffi_v2_int3,
  value.first * 1e4 + value.second * 1e2 + value.third, { 11, 12, 13 })
FFI_V2_SPILLED(int3_union, ffi_v2_int3_union,
  value.as_ints.first * 1e4 + value.as_ints.second * 1e2 + value.as_ints.third,
  { { 11, 12, 13 } })

// The same with the aggregate and `after` in the variadic tail. `kind` is the
// ninth fixed integer, on the stack on ARM64, and says what the tail starts
// with: an integer, three bytes, three integers, two floats, three doubles or
// five integers.
double ffi_variadic_spilled(
  int32_t a, int32_t b, int32_t c, int32_t d, int32_t e, int32_t f, int32_t g,
  int32_t h, int32_t kind, ...
) {
  double parts = 0.0;
  va_list args;
  if (a + b + c + d + e + f + g + h != 36) return -1.0;
  va_start(args, kind);
  if (kind == 0) {
    parts = va_arg(args, int);
  } else if (kind == 1) {
    ffi_v2_bytes3 value = va_arg(args, ffi_v2_bytes3);
    parts = value.first * 1e4 + value.second * 1e2 + value.third;
  } else if (kind == 2) {
    ffi_v2_int3 value = va_arg(args, ffi_v2_int3);
    parts = value.first * 1e4 + value.second * 1e2 + value.third;
  } else if (kind == 3) {
    ffi_v2_float2 value = va_arg(args, ffi_v2_float2);
    parts = value.first * 1e4 + value.second;
  } else if (kind == 4) {
    ffi_v2_large_vector value = va_arg(args, ffi_v2_large_vector);
    parts = value.first * 1e4 + value.second * 1e2 + value.third;
  } else if (kind == 5) {
    ffi_v2_int5 value = va_arg(args, ffi_v2_int5);
    parts = value.values[0] * 1e4 + value.values[2] * 1e2 + value.values[4];
  }
  parts = parts * 100.0 + va_arg(args, int);
  va_end(args);
  return parts;
}

// -- 64-bit integers --------------------------------------------------------

int64_t ffi_identity_i64(int64_t value) {
  return value;
}

uint64_t ffi_identity_u64(uint64_t value) {
  return value;
}

typedef int64_t (*ffi_i64_callback)(int64_t value, uint64_t limit);

int64_t ffi_call_i64_callback(
  ffi_i64_callback callback,
  int64_t value,
  uint64_t limit
) {
  return callback(value, limit);
}

uint64_t ffi_variadic_last_u64(int32_t count, ...) {
  va_list args;
  uint64_t last = 0;
  va_start(args, count);
  for (int32_t i = 0; i < count; i++) last = va_arg(args, uint64_t);
  va_end(args);
  return last;
}

// -- Native memory and function pointers --------------------------------------
//
// The test runner runs files at once in one process, which share this
// library's variables. What a test writes is therefore memory it allocated
// here, and the variables below are never written.

typedef int32_t (*ffi_binary_operation)(int32_t left, int32_t right);

typedef struct ffi_node {
  int32_t id;
  uint8_t tag[4];
  ffi_v2_point point;
  const char* name;
  struct ffi_node* next;
  ffi_binary_operation combine;
} ffi_node;

static const char* const ffi_node_names[] = { "first", "zw\xc3\xb6lf", "third", NULL };

static int32_t ffi_operation_add(int32_t left, int32_t right) {
  return left + right;
}

static int32_t ffi_operation_multiply(int32_t left, int32_t right) {
  return left * right;
}

// A linked list of count nodes in one block, for the caller to free.
ffi_node* ffi_make_nodes(int32_t count) {
  ffi_node* nodes = (ffi_node*)calloc((size_t)count, sizeof(ffi_node));
  for (int32_t i = 0; i < count; i++) {
    nodes[i].id = i + 1;
    nodes[i].tag[0] = (uint8_t)(0xA0 + i);
    nodes[i].point.x = i + 0.5;
    nodes[i].point.y = -i;
    nodes[i].name = ffi_node_names[i % 3];
    nodes[i].next = i + 1 < count ? &nodes[i + 1] : NULL;
    nodes[i].combine = i % 3 == 0 ? ffi_operation_add
      : i % 3 == 1 ? ffi_operation_multiply : NULL;
  }
  return nodes;
}

int32_t ffi_node_size(void) {
  return (int32_t)sizeof(ffi_node);
}

int32_t ffi_sum_node_ids(const ffi_node* node) {
  int32_t sum = 0;
  for (; node; node = node->next) sum += node->id;
  return sum;
}

int32_t ffi_combine_node(const ffi_node* node, int32_t left, int32_t right) {
  return node->combine ? node->combine(left, right) : -1;
}

// Out-parameter: 0 and *found set, or 1 and *found left alone.
int32_t ffi_find_node(ffi_node* node, int32_t id, ffi_node** found) {
  for (; node; node = node->next)
    if (node->id == id) {
      *found = node;
      return 0;
    }
  return 1;
}

void* ffi_allocate_bytes(uint32_t size) {
  uint8_t* bytes = (uint8_t*)malloc(size);
  for (uint32_t i = 0; i < size; i++) bytes[i] = (uint8_t)i;
  return bytes;
}

void ffi_free(void* memory) {
  free(memory);
}

const char* const* ffi_get_names(void) {
  return ffi_node_names;
}

void* ffi_identity_pointer(void* pointer) {
  return pointer;
}

// (void*)-1, what mmap and dlsym's RTLD_NEXT use: no Number holds it exactly.
void* ffi_get_highest_pointer(void) {
  return (void*)(intptr_t)-1;
}

int32_t ffi_is_highest_pointer(void* pointer) {
  return pointer == (void*)(intptr_t)-1;
}

typedef struct {
  int32_t version;
  ffi_binary_operation add;
  ffi_binary_operation multiply;
  const char* (*describe)(void);
  ffi_v2_point (*add_points)(ffi_v2_point left, ffi_v2_point right);
  ffi_binary_operation missing;
} ffi_operations;

static const char* ffi_describe_operations(void) {
  return "integer operations";
}

static const ffi_operations ffi_operation_table = {
  3,
  ffi_operation_add,
  ffi_operation_multiply,
  ffi_describe_operations,
  ffi_v2_add_points,
  NULL
};

const ffi_operations* ffi_get_operations(void) {
  return &ffi_operation_table;
}

ffi_operations ffi_copy_operations(void) {
  return ffi_operation_table;
}

ffi_binary_operation ffi_get_operation(const char* name) {
  if (strcmp(name, "add") == 0) return ffi_operation_add;
  if (strcmp(name, "multiply") == 0) return ffi_operation_multiply;
  return NULL;
}

int32_t ffi_apply_operation(
  ffi_binary_operation operation,
  int32_t left,
  int32_t right
) {
  return operation(left, right);
}

// C hands script a function of its own and a structure it owns.
typedef int32_t (*ffi_visit_callback)(
  ffi_binary_operation operation,
  ffi_node* node
);

int32_t ffi_visit(ffi_visit_callback callback, ffi_node* node) {
  return callback(node->combine, node);
}

// A plugin interface: script fills the table in, C calls through it.
int32_t ffi_run_operations(const ffi_operations* table, int32_t value) {
  return table->multiply(table->add(value, 1), 2);
}

// -- The end of a thread and of the library ---------------------------------

// Lines written straight to standard output: what runs here runs after the
// script, and with FFI_FIXTURE_ANNOUNCE_UNLOAD set, when the library goes.
static void ffi_announce(const char* line) {
  if (write(1, line, (unsigned)strlen(line)) < 0) abort();
}

#if defined(_WIN32)
static void WINAPI ffi_clean_thread_value(void* value) {
#else
static void ffi_clean_thread_value(void* value) {
#endif
  if (value != NULL) ffi_announce("fixture: thread value cleaned up\n");
}

// Keeps a value for the calling thread, cleaned up when that thread ends.
bool ffi_keep_thread_value(void) {
  static int value;
#if defined(_WIN32)
  DWORD slot = FlsAlloc(ffi_clean_thread_value);
  return slot != FLS_OUT_OF_INDEXES && FlsSetValue(slot, &value);
#else
  pthread_key_t key;
  return pthread_key_create(&key, ffi_clean_thread_value) == 0 &&
    pthread_setspecific(key, &value) == 0;
#endif
}

__attribute__((destructor)) static void ffi_library_unloading(void) {
  if (getenv("FFI_FIXTURE_ANNOUNCE_UNLOAD") != NULL)
    ffi_announce("fixture: unloaded\n");
}

// Prints a line the way most C code does: C keeps it in a buffer, and writes it
// to a file or a pipe when the buffer is full or the process ends.
bool ffi_print_line(const char* line) { return puts(line) >= 0; }

// -- Callbacks that remove their own arguments ------------------------------

// The callbacks that the Windows API takes are stdcall too. Here C calls such
// callbacks and looks at its stack pointer before and after each call: one that
// leaves its arguments on the stack, or takes too many off it, moves it.
#if defined(_WIN32) && defined(__i386__)
#  define FFI_READ_STACK_POINTER(value) \
  __asm__ __volatile__("movl %%esp, %0" : "=r"(value))
#else
#  define FFI_READ_STACK_POINTER(value) ((value) = 0)
#endif

typedef int32_t (FFI_STDCALL *ffi_stdcall_digits_callback)(
  int32_t a,
  int32_t b,
  int32_t c
);
typedef int32_t (*ffi_cdecl_digits_callback)(int32_t a, int32_t b, int32_t c);
typedef double (FFI_STDCALL *ffi_stdcall_scale_callback)(
  double value,
  int32_t factor
);
typedef ffi_v2_large_vector (FFI_STDCALL *ffi_stdcall_vector_callback)(
  ffi_v2_large_vector value,
  int32_t factor
);
typedef void (FFI_STDCALL *ffi_stdcall_empty_callback)(void);

static ffi_stdcall_digits_callback ffi_stdcall_kept_digits = NULL;
static ffi_stdcall_scale_callback ffi_stdcall_kept_scale = NULL;

// What the last call of the two functions below returned, for the tests where
// the engine throws instead of handing the result on.
static int32_t ffi_repeat_digits_result = 0;

int32_t ffi_get_repeat_digits_result(void) {
  return ffi_repeat_digits_result;
}

// The sum of the results of `count` calls, or -1 once the stack has moved.
int32_t ffi_stdcall_repeat_digits(ffi_stdcall_digits_callback callback, int32_t count) {
  uintptr_t before;
  uintptr_t after;
  int32_t sum = 0;
  int32_t index;

  ffi_repeat_digits_result = -1;
  for (index = 0; index < count; index++) {
    FFI_READ_STACK_POINTER(before);
    sum += callback(index, 2, 3);
    FFI_READ_STACK_POINTER(after);
    if (before != after) return -1;
  }
  ffi_repeat_digits_result = sum;
  return sum;
}

// The same with a callback that leaves its arguments to the caller.
int32_t ffi_cdecl_repeat_digits(ffi_cdecl_digits_callback callback, int32_t count) {
  uintptr_t before;
  uintptr_t after;
  int32_t sum = 0;
  int32_t index;

  ffi_repeat_digits_result = -1;
  for (index = 0; index < count; index++) {
    FFI_READ_STACK_POINTER(before);
    sum += callback(index, 2, 3);
    FFI_READ_STACK_POINTER(after);
    if (before != after) return -1;
  }
  ffi_repeat_digits_result = sum;
  return sum;
}

double ffi_stdcall_repeat_scale(
  ffi_stdcall_scale_callback callback,
  int32_t count
) {
  uintptr_t before;
  uintptr_t after;
  double sum = 0.0;
  int32_t index;

  for (index = 0; index < count; index++) {
    FFI_READ_STACK_POINTER(before);
    sum += callback(0.5, index);
    FFI_READ_STACK_POINTER(after);
    if (before != after) return -1.0;
  }
  return sum;
}

// The result comes back through a pointer that is an argument of its own.
double ffi_stdcall_repeat_vector(
  ffi_stdcall_vector_callback callback,
  int32_t count
) {
  uintptr_t before;
  uintptr_t after;
  ffi_v2_large_vector value = { 1.0, 1.0, 1.0 };
  int32_t index;

  for (index = 0; index < count; index++) {
    FFI_READ_STACK_POINTER(before);
    value = callback(value, 1);
    FFI_READ_STACK_POINTER(after);
    if (before != after) return -1.0;
  }
  return value.first * 10000.0 + value.second * 100.0 + value.third;
}

int32_t ffi_stdcall_repeat_empty(
  ffi_stdcall_empty_callback callback,
  int32_t count
) {
  uintptr_t before;
  uintptr_t after;
  int32_t index;

  for (index = 0; index < count; index++) {
    FFI_READ_STACK_POINTER(before);
    callback();
    FFI_READ_STACK_POINTER(after);
    if (before != after) return -1;
  }
  return count;
}

void ffi_stdcall_keep_digits(ffi_stdcall_digits_callback callback) {
  ffi_stdcall_kept_digits = callback;
}

int32_t ffi_stdcall_repeat_kept_digits(int32_t count) {
  return ffi_stdcall_repeat_digits(ffi_stdcall_kept_digits, count);
}

void ffi_stdcall_keep_scale(ffi_stdcall_scale_callback callback) {
  ffi_stdcall_kept_scale = callback;
}

double ffi_stdcall_repeat_kept_scale(int32_t count) {
  return ffi_stdcall_repeat_scale(ffi_stdcall_kept_scale, count);
}

typedef struct {
  ffi_stdcall_digits_callback callback;
  int32_t count;
} ffi_stdcall_foreign_call;

FFI_THREAD ffi_stdcall_foreign_thread(void* context) {
  ffi_stdcall_foreign_call* call = (ffi_stdcall_foreign_call*)context;
  ffi_stdcall_repeat_digits(call->callback, call->count);
  return 0;
}

void ffi_stdcall_repeat_digits_on_foreign_thread(
  ffi_stdcall_digits_callback callback,
  int32_t count
) {
  ffi_stdcall_foreign_call call = { callback, count };
  ffi_repeat_digits_result = -2;
  ffi_run_on_new_thread(ffi_stdcall_foreign_thread, &call);
}

#if defined(_WIN32)
// Windows itself is the caller here. 0 once the stack has moved.
int32_t ffi_stdcall_enumerate_windows(WNDENUMPROC callback, int32_t value) {
  uintptr_t before;
  uintptr_t after;
  BOOL completed;

  FFI_READ_STACK_POINTER(before);
  completed = EnumWindows(callback, value);
  FFI_READ_STACK_POINTER(after);
  return completed && before == after;
}
#endif

// -- A callback on a stack of the library's own, such as a coroutine's -------

// `callback` is called once, or else `stdcall_callback`, `value` times.
typedef struct ffi_stack_call {
  ffi_v2_i32_callback callback;
  ffi_stdcall_digits_callback stdcall_callback;
  int32_t value;
#if defined(_WIN32)
  void* back;
#else
  ucontext_t here, back;
#endif
} ffi_stack_call;

static void ffi_make_stack_call(ffi_stack_call* call) {
  call->value = call->callback ? call->callback(call->value)
                               : ffi_stdcall_repeat_digits(call->stdcall_callback, call->value);
}

#if defined(_WIN32)
static void CALLBACK ffi_run_stack_call(void* data) {
  ffi_stack_call* call = data;
  ffi_make_stack_call(call);
  SwitchToFiber(call->back);
}

static bool ffi_run_on_another_stack(ffi_stack_call* call, int32_t size, bool guarded) {
  bool converted = !IsThreadAFiber();
  void* fiber;
  (void)guarded;
  call->back = converted ? ConvertThreadToFiberEx(NULL, FIBER_FLAG_FLOAT_SWITCH) : GetCurrentFiber();
  fiber = CreateFiberEx(0, (size_t)size, FIBER_FLAG_FLOAT_SWITCH, ffi_run_stack_call, call);
  if (!fiber) return false;
  SwitchToFiber(fiber);
  DeleteFiber(fiber);
  if (converted) ConvertFiberToThread();
  return true;
}
#else
#if defined(__APPLE__)
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
// makecontext passes ints only, so the call's address comes in two halves. A
// thread-local variable would do too, but macOS never unloads a library that
// has one, and scripts/test-cli-ffi-library-unload.ts checks that this one goes.
static void ffi_run_stack_call(uint32_t high, uint32_t low) {
  ffi_stack_call* call = (ffi_stack_call*)(uintptr_t)((uint64_t)high << 32 | low);
  ffi_make_stack_call(call);
  swapcontext(&call->here, &call->back);
}

// Without `guarded`, other memory of the program's lies directly below the
// stack, so that nothing tells where the stack ends.
//
// AWAY bytes of unused addresses lie on each side of that, for the memory-safety
// job: Valgrind takes a move of the stack pointer by up to 2,000,000 bytes
// (--max-stackframe) for a large frame instead of a switch to another stack, and
// then reports errors where there are none.
static bool ffi_run_on_another_stack(ffi_stack_call* call, int32_t size, bool guarded) {
  enum { BELOW = 65536, AWAY = 4 << 20 };
  size_t mapped = BELOW + (size_t)size;
  size_t reserved = AWAY + BELOW + mapped + AWAY;
  char* all = mmap(NULL, reserved, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
  char* memory;
  if (all == MAP_FAILED) return false;
  memory = all + AWAY;
  if (!guarded && mprotect(memory, BELOW, PROT_READ)) return false;
  if (mprotect(memory + BELOW, mapped, PROT_READ | PROT_WRITE)) return false;
  if (guarded && mprotect(memory + BELOW, BELOW, PROT_NONE)) return false;
  getcontext(&call->here);
  call->here.uc_stack.ss_sp = memory + 2 * BELOW;
  call->here.uc_stack.ss_size = (size_t)size;
  call->here.uc_link = NULL;
  makecontext(&call->here, (void (*)(void))ffi_run_stack_call, 2,
    (uint32_t)((uint64_t)(uintptr_t)call >> 32), (uint32_t)(uintptr_t)call);
  swapcontext(&call->back, &call->here);
  munmap(all, reserved);
  return true;
}
#endif

int32_t ffi_call_on_another_stack(
  ffi_v2_i32_callback callback,
  int32_t value,
  int32_t size,
  bool guarded
) {
  ffi_stack_call call = { .callback = callback, .value = value };
  return ffi_run_on_another_stack(&call, size, guarded) ? call.value : -1;
}

// ffi_stdcall_repeat_digits on another stack.
int32_t ffi_stdcall_repeat_digits_on_another_stack(
  ffi_stdcall_digits_callback callback,
  int32_t count,
  int32_t size,
  bool guarded
) {
  ffi_stack_call call = { .stdcall_callback = callback, .value = count };
  return ffi_run_on_another_stack(&call, size, guarded) ? call.value : -2;
}
