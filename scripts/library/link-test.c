/* A small program in standard C that is linked with libgoccia: it shows that a compiler finds everything in goccia.h and
   in the library's file or, on Windows, its import library. library-test.c tests what the functions do, and needs GCC or
   Clang. */

#include <stdio.h>
#include <string.h>

#include "goccia.h"

int main(void) {
  goccia_engine engine;
  goccia_value value;
  goccia_error *error;
  char *text;
  size_t length;

  if (goccia_interface_version() != GOCCIA_INTERFACE_VERSION) {
    fprintf(stderr, "link-test: the library has version %u of the interface\n", (unsigned)goccia_interface_version());
    return 1;
  }
  if (goccia_engine_new(NULL, &engine, &error) != GOCCIA_OK) return 2;
  if (goccia_run(engine, "main.js", GOCCIA_NUL_TERMINATED, "[1, 2, 3].map((n) => n * 2).join()", GOCCIA_NUL_TERMINATED,
                 GOCCIA_SOURCE_AUTOMATIC, &value, &error) != GOCCIA_OK)
    return 3;
  if (goccia_to_text(engine, value, &text, &length, &error) != GOCCIA_OK) return 4;
  printf("GocciaScript %s says %s\n", goccia_version(), text);
  if (length != 5 || strcmp(text, "2,4,6") != 0) return 5;
  goccia_free(text);
  goccia_unref(value);
  if (goccia_engine_free(engine, &error) != GOCCIA_OK) return 6;
  return goccia_shutdown() == GOCCIA_OK ? 0 : 7;
}
