/* Three steps in C: run a line of JavaScript, give the script a function, and call one of the script's. The first page
   of gocciascript.dev shows what follows each `step` comment.

   With the package of libgoccia unpacked in $GOCCIA_DIR:

     cc -I"$GOCCIA_DIR/include" steps.c -L"$GOCCIA_DIR/lib" -lgoccia -Wl,-rpath,"$GOCCIA_DIR/lib" -o steps

   checkout.c says who owns what, and handles what a script throws. */

#include <stdio.h>
#include <stdlib.h>

#include "goccia.h"

/* a text and its length, which most functions take one after the other */
#define STR(text) text, GOCCIA_NUL_TERMINATED

static goccia_error *error;

/* ends the program when a call failed */
static void check(goccia_status status) {
  if (status == GOCCIA_OK) return;
  fprintf(stderr, "libgoccia: %s: %s\n", goccia_status_text(status), goccia_error_message(error, NULL));
  exit(1);
}

/* step: say */
static goccia_status GOCCIA_CALL say(
    goccia_engine engine, void *data,
    const goccia_value *self,
    const goccia_value *arguments, size_t count,
    goccia_value *result, goccia_error **error) {
  char *text;
  goccia_status status;
  if (count == 0)
    return goccia_throw_error(
        engine, STR("TypeError"),
        STR("say expects a text"), error);
  status = goccia_to_text(engine, arguments[0],
                          &text, NULL, error);
  if (status != GOCCIA_OK) return status;
  printf("The script says: %s\n", text);
  goccia_free(text);
  return GOCCIA_OK;
}

/* step: */
int main(void) {
  goccia_engine engine;
  goccia_value answer, function, shout, coffee, loud, none = {0, 0};
  char *text;

  /* step: run */
  check(goccia_engine_new(NULL, &engine, &error));

  check(goccia_run(engine, STR("answer.js"), STR("6 * 7"),
                   GOCCIA_SOURCE_AUTOMATIC, &answer, &error));
  check(goccia_to_text(engine, answer, &text, NULL, &error));
  printf("%s\n", text);
  goccia_free(text);

  /* step: say */
  check(goccia_new_function(engine, STR("say"), 1, say,
                            NULL, NULL, &function, &error));
  check(goccia_define_global(engine, STR("say"), function,
                             &error));

  check(goccia_run(engine, STR("say.js"),
                   STR("say(\"good morning\")"),
                   GOCCIA_SOURCE_AUTOMATIC, NULL, &error));

  /* step: shout */
  check(goccia_run(engine, STR("shout.js"),
                   STR("(text) => text.toUpperCase()"),
                   GOCCIA_SOURCE_AUTOMATIC, &shout, &error));
  check(goccia_new_string(engine, STR("coffee"), &coffee,
                          &error));
  check(goccia_call(engine, shout, none, &coffee, 1, &loud,
                    &error));

  check(goccia_to_text(engine, loud, &text, NULL, &error));
  printf("%s\n", text);
  goccia_free(text);

  /* step: */
  /* the engine takes the values above along */
  check(goccia_engine_free(engine, &error));
  return 0;
}
