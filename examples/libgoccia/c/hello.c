/* Runs the JavaScript that it is given and prints the result */

#include <stdio.h>
#include <stdlib.h>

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

int main(int count, char **arguments) {
  goccia_engine engine;
  goccia_error *error;
  goccia_value result;
  char *text;

  if (count != 2) {
    fprintf(stderr, "usage: hello <JavaScript>\n");
    return 2;
  }
  check(goccia_engine_new(NULL, &engine, &error), &error);
  check(goccia_on_unhandled_rejection(engine, rejected, NULL, NULL, &error), &error);

  check(goccia_run(engine, "hello.js", GOCCIA_NUL_TERMINATED, arguments[1], GOCCIA_NUL_TERMINATED,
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
