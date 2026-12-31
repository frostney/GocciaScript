/* hello.c with a function that the script can call */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "goccia.h"

/* ends the program with the reason when a call failed */
static void check(goccia_status status, goccia_error **error) {
  const char *name;
  if (status == GOCCIA_OK) return;
  name = goccia_error_name(*error, NULL);
  fprintf(stderr, "%s: %s\n", name[0] ? name : goccia_status_text(status), goccia_error_message(*error, NULL));
  if (goccia_error_line(*error) > 0)
    fprintf(stderr, "    at %s, line %d\n", goccia_error_file(*error, NULL), (int)goccia_error_line(*error));
  exit(1);
}

/* called when a promise fails and the script doesn't handle it */
static goccia_status GOCCIA_CALL rejected(goccia_engine engine, void *data, const goccia_value *reason,
                                          goccia_error **error) {
  char *text;
  goccia_status status = goccia_to_text(engine, *reason, &text, NULL, error);
  (void)data;
  if (status != GOCCIA_OK) return status;
  fprintf(stderr, "a promise failed: %s\n", text);
  goccia_free(text);
  return GOCCIA_OK;
}

/* price(name) in the script */
static goccia_status GOCCIA_CALL price(goccia_engine engine, void *data, const goccia_value *self,
                                       const goccia_value *arguments, size_t count, goccia_value *result,
                                       goccia_error **error) {
  goccia_status status;
  double euros = 0;
  char *name;
  (void)data;
  (void)self;

  if (count == 0)
    return goccia_throw_error(engine, "TypeError", GOCCIA_NUL_TERMINATED, "price needs a name", GOCCIA_NUL_TERMINATED,
                              error);
  status = goccia_to_text(engine, arguments[0], &name, NULL, error);
  if (status != GOCCIA_OK) return status;
  if (strcmp(name, "tea") == 0) euros = 3.25;
  if (strcmp(name, "cup") == 0) euros = 5.5;
  goccia_free(name);
  if (euros == 0)
    return goccia_throw_error(engine, "RangeError", GOCCIA_NUL_TERMINATED, "the shop doesn't have that",
                              GOCCIA_NUL_TERMINATED, error);
  return goccia_new_number(engine, euros, result, error);
}

int main(int count, char **arguments) {
  goccia_engine engine;
  goccia_error *error;
  goccia_value function, result;
  char *text;

  if (count != 2) {
    fprintf(stderr, "usage: shop <JavaScript>\n");
    return 2;
  }
  check(goccia_engine_new(NULL, &engine, &error), &error);
  check(goccia_on_unhandled_rejection(engine, rejected, NULL, NULL, &error), &error);

  check(goccia_new_function(engine, "price", GOCCIA_NUL_TERMINATED, 1, price, NULL, NULL, &function, &error), &error);
  check(goccia_define_global(engine, "price", GOCCIA_NUL_TERMINATED, function, &error), &error);
  goccia_unref(function);

  check(goccia_run(engine, "shop.js", GOCCIA_NUL_TERMINATED, arguments[1], GOCCIA_NUL_TERMINATED,
                   GOCCIA_SOURCE_AUTOMATIC, &result, &error),
        &error);
  check(goccia_to_text(engine, result, &text, NULL, &error), &error);
  printf("%s\n", text);
  goccia_free(text);
  goccia_unref(result);

  /* tells `rejected` of a promise that this program let go of, which goccia_engine_free doesn't */
  check(goccia_run_pending(engine, 0, &error), &error);
  check(goccia_engine_free(engine, &error), &error);
  return goccia_shutdown() == GOCCIA_OK ? 0 : 1;
}
