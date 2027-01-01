/* A small till in C whose rules are a script: it gives the script a function, calls the script's functions, reads what
   they return and throw, and waits for a timer and a promise.

   With the package of libgoccia unpacked in $GOCCIA_DIR:

     cc -I"$GOCCIA_DIR/include" checkout.c -L"$GOCCIA_DIR/lib" -lgoccia -Wl,-rpath,"$GOCCIA_DIR/lib" -o checkout

   Who owns what:
   - The program owns the engine and frees it, on the thread that made it.
   - A value from a call is the program's until goccia_unref. Here a scope holds them all and lets go of them at its end.
   - Text from the library is the program's until goccia_free, and an error until goccia_error_free.
   - What a callback is given belongs to the library, and is good until the callback returns.
   - The library keeps a callback's `data` pointer until it calls the clean-up. The list of prices below lives as long as
     the program, so it needs none. */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "goccia.h"

static const char SCRIPT[] =
    "globalThis.total = (names) => names.reduce((sum, name) => sum + price(name), 0);\n"
    "globalThis.checkout = async (names) => {\n"
    "  await new Promise((done) => setTimeout(done, 10));\n"
    "  return `${names.length} items, ${total(names).toFixed(2)} euros`;\n"
    "};\n"
    "6 * 7;\n";

struct product {
  const char *name;
  double price;
};
static const struct product PRODUCTS[] = {{"tea", 3.25}, {"cup", 5.5}, {NULL, 0}};

/* ends the program when a call failed that has no reason to */
static void check(goccia_status status, goccia_error **error) {
  if (status == GOCCIA_OK) return;
  fprintf(stderr, "libgoccia: %s: %s\n", goccia_status_text(status), goccia_error_message(*error, NULL));
  exit(1);
}

/* price(name) in the script. When a call in here fails, its status and error go back, and the script gets the error */
static goccia_status GOCCIA_CALL price(goccia_engine engine, void *data, const goccia_value *self,
                                       const goccia_value *arguments, size_t count, goccia_value *result,
                                       goccia_error **error) {
  static const char UNKNOWN[] = "no price for ";
  const struct product *product = data;
  char *name, *message;
  size_t length;
  goccia_status status;
  (void)self;
  if (count == 0)
    return goccia_throw_error(engine, "TypeError", GOCCIA_NUL_TERMINATED, "price needs a name", GOCCIA_NUL_TERMINATED,
                              error);
  status = goccia_to_text(engine, arguments[0], &name, &length, error);
  if (status != GOCCIA_OK) return status;
  /* the script's text can contain a NUL, so its length counts */
  while (product->name && (strlen(product->name) != length || memcmp(product->name, name, length) != 0)) product++;
  if (product->name) {
    goccia_free(name);
    return goccia_new_number(engine, product->price, result, error);
  }
  message = malloc(sizeof UNKNOWN + length);
  if (message) {
    memcpy(message, UNKNOWN, sizeof UNKNOWN - 1);
    memcpy(message + sizeof UNKNOWN - 1, name, length);
    status = goccia_throw_error(engine, "TypeError", GOCCIA_NUL_TERMINATED, message, sizeof UNKNOWN - 1 + length, error);
  } else {
    status = GOCCIA_OUT_OF_MEMORY;
  }
  free(message);
  goccia_free(name);
  return status;
}

/* a promise was rejected, and nothing in the script handles it. Without this callback nobody would know */
static goccia_status GOCCIA_CALL rejected(goccia_engine engine, void *data, const goccia_value *reason,
                                          goccia_error **error) {
  char *text;
  goccia_status status = goccia_to_text(engine, *reason, &text, NULL, error);
  (void)data;
  if (status != GOCCIA_OK) return status;
  printf("nobody handled %s\n", text);
  goccia_free(text);
  return GOCCIA_OK;
}

/* waits for the next timer or promise, and runs its callbacks. It gives 0 when there is none to wait for */
static int run_next(goccia_engine engine) {
  goccia_error *error;
  goccia_pending left;
  check(goccia_pending_state(engine, &left, NULL, &error), &error);
  if (left != GOCCIA_PENDING_WORK) return 0;
  check(goccia_run_pending(engine, -1, &error), &error);
  return 1;
}

int main(void) {
  goccia_engine engine;
  goccia_error *error;
  goccia_scope scope;
  goccia_status status;
  goccia_value none = {0, 0}, value, global, total, checkout, basket, unknown, promise;
  goccia_promise_state state;
  double number;
  char *text;

  /* a library with another number can have other functions, or the same ones with other parameters */
  if (goccia_interface_version() != GOCCIA_INTERFACE_VERSION) {
    fprintf(stderr, "this program is made for version %d of libgoccia's interface, and the library has version %u\n",
            GOCCIA_INTERFACE_VERSION, (unsigned)goccia_interface_version());
    return 1;
  }
  check(goccia_engine_new(NULL, &engine, &error), &error);
  check(goccia_on_unhandled_rejection(engine, rejected, NULL, NULL, &error), &error);
  check(goccia_scope_open(engine, &scope, &error), &error);

  /* give the script a function */
  check(goccia_new_function(engine, "price", GOCCIA_NUL_TERMINATED, 1, price, (void *)PRODUCTS, NULL, &value, &error),
        &error);
  check(goccia_global(engine, &global, &error), &error);
  check(goccia_set(engine, global, "price", GOCCIA_NUL_TERMINATED, value, &error), &error);

  /* run it, and read the value of its last line */
  check(goccia_run(engine, "checkout.js", GOCCIA_NUL_TERMINATED, SCRIPT, GOCCIA_NUL_TERMINATED, GOCCIA_SOURCE_AUTOMATIC,
                   &value, &error),
        &error);
  check(goccia_to_number(engine, value, &number, &error), &error);
  printf("the script ends with %g\n", number);

  /* call its functions */
  check(goccia_get(engine, global, "total", GOCCIA_NUL_TERMINATED, &total, &error), &error);
  check(goccia_get(engine, global, "checkout", GOCCIA_NUL_TERMINATED, &checkout, &error), &error);
  check(goccia_parse_json(engine, "[\"tea\", \"cup\"]", GOCCIA_NUL_TERMINATED, &basket, &error), &error);
  check(goccia_parse_json(engine, "[\"milk\"]", GOCCIA_NUL_TERMINATED, &unknown, &error), &error);
  check(goccia_call(engine, total, none, &basket, 1, &value, &error), &error);
  check(goccia_to_number(engine, value, &number, &error), &error);
  printf("tea and a cup cost %g\n", number);

  /* what it throws comes back as an error */
  status = goccia_call(engine, total, none, &unknown, 1, NULL, &error);
  if (status != GOCCIA_THROWN) return 1;
  printf("%s, line %d: %s: %s\n", goccia_error_file(error, NULL), (int)goccia_error_line(error),
         goccia_error_name(error, NULL), goccia_error_message(error, NULL));
  goccia_error_free(error);

  /* an async function returns a promise: run what is left to do until it is settled */
  check(goccia_call(engine, checkout, none, &basket, 1, &promise, &error), &error);
  do {
    check(goccia_promise_result(engine, promise, &state, &value, &error), &error);
  } while (state == GOCCIA_PROMISE_PENDING && run_next(engine));
  if (state != GOCCIA_PROMISE_FULFILLED) return 1;
  check(goccia_to_text(engine, value, &text, NULL, &error), &error);
  printf("%s\n", text);
  goccia_free(text);

  /* nobody waits for this one, so its error goes to `rejected` */
  check(goccia_call(engine, checkout, none, &unknown, 1, NULL, &error), &error);
  while (run_next(engine)) {
  }

  check(goccia_scope_close(engine, scope, none, &error), &error);
  /* tells `rejected` of a promise that this program let go of, which goccia_engine_free doesn't */
  check(goccia_run_pending(engine, 0, &error), &error);
  check(goccia_engine_free(engine, &error), &error);
  /* ends the threads that the library made. A program calls it once, when it has no engine left */
  return goccia_shutdown() == GOCCIA_OK ? 0 : 1;
}
