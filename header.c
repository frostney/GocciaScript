#include <windows.h>
#include "goccia.h"
#define USE(name) (void *)name,
void *used[] = {GOCCIA_FUNCTIONS(USE) 0};
