/* Loads a program that program-as-library.sh built as a shared library, as a host loads a plugin, and runs it:
   PROGRAM_LIBRARY=<library> launch <the program's arguments>. The arguments are the process's, as the program expects
   them, so the library's name is not one of them. */
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>

int main(void) {
  const char *path = getenv("PROGRAM_LIBRARY");
  void *library = path ? dlopen(path, RTLD_NOW | RTLD_LOCAL) : NULL;
  int (*run)(void);
  if (!library) {
    fprintf(stderr, "launch: %s\n", path ? dlerror() : "PROGRAM_LIBRARY names no library");
    return 125;
  }
  *(void **)&run = dlsym(library, "run_program");
  if (!run) {
    fprintf(stderr, "launch: %s\n", dlerror());
    return 125;
  }
  return run();
}
