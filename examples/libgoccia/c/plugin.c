/* Runs scripts that this program does not trust. They get limits, a module of this program's, files in memory in place of
   the machine's, and requests to one host. Their console lines are kept here.

   With the package of libgoccia unpacked in $GOCCIA_DIR:

     cc -I"$GOCCIA_DIR/include" plugin.c -L"$GOCCIA_DIR/lib" -lgoccia -Wl,-rpath,"$GOCCIA_DIR/lib" -o plugin */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "goccia.h"

static const char REPORT[] =
    "import { readFileSync, writeFileSync } from 'fs';\n"
    "import { currency } from 'app:shop';\n"
    "const orders = JSON.parse(readFileSync('/orders.json', 'utf8'));\n"
    "const total = orders.reduce((sum, order) => sum + order.price, 0);\n"
    "writeFileSync('/report.txt', `${orders.length} orders, ${total} ${currency}`);\n"
    "console.log('the report is ready');\n";
static const char ORDERS[] = "[{ \"price\": 3.25 }, { \"price\": 5.5 }]";

/* what the script prints */
struct log {
  char *text;
  size_t length, room;
};

static void check(goccia_status status, goccia_error **error) {
  if (status == GOCCIA_OK) return;
  fprintf(stderr, "libgoccia: %s: %s\n", goccia_status_text(status), goccia_error_message(*error, NULL));
  exit(1);
}

/* keeps a line. The memory for it counts against the engine's limit, so a script cannot fill this program's memory */
static goccia_status GOCCIA_CALL keep_line(goccia_engine engine, void *data, const char *method, size_t method_length,
                                           const char *line, size_t length, goccia_error **error) {
  struct log *log = data;
  (void)method;
  (void)method_length;
  if (log->length + length + 1 > log->room) {
    size_t room = 2 * (log->length + length + 1);
    char *text;
    goccia_status status = goccia_charge_host_memory(engine, (int64_t)(room - log->room), error);
    if (status != GOCCIA_OK) return status;
    text = realloc(log->text, room);
    if (!text) return goccia_fail("no memory for the log", GOCCIA_NUL_TERMINATED, error);
    log->text = text;
    log->room = room;
  }
  memcpy(log->text + log->length, line, length);
  log->length += length;
  log->text[log->length++] = '\n';
  return GOCCIA_OK;
}

/* a promise failed, and the script does not handle it. Its reason ends the call that ran the script */
static goccia_status GOCCIA_CALL rejected(goccia_engine engine, void *data, const goccia_value *reason,
                                          goccia_error **error) {
  (void)data;
  return goccia_throw(engine, *reason, error);
}

/* prints what a script wanted to reach and may not. Each decision comes as JSON */
static goccia_status GOCCIA_CALL decided(goccia_engine engine, void *data, const char *event, size_t length,
                                         goccia_error **error) {
  (void)engine;
  (void)data;
  (void)length;
  (void)error;
  if (strstr(event, "\"decision\":\"deny\"")) printf("%s\n", event);
  return GOCCIA_OK;
}

/* an engine for one script */
static goccia_engine new_engine(struct log *log) {
  goccia_config *config;
  goccia_engine engine;
  goccia_error *error;
  goccia_value shop;

  check(goccia_config_new(&config, &error), &error);
  check(goccia_config_set_time_limit(config, 1000, &error), &error);
  check(goccia_config_set_memory_limit(config, 32 * 1024 * 1024, &error), &error);
  check(goccia_config_set_memory_files(config, 16 * 1024 * 1024, 4096, &error), &error);
  check(goccia_config_allow(config, GOCCIA_CAPABILITY_NET, "GET api.example.com", GOCCIA_NUL_TERMINATED, &error), &error);
  check(goccia_config_set_language(config, "compat-while-loops", GOCCIA_NUL_TERMINATED, 1, &error), &error);
  check(goccia_engine_new(config, &engine, &error), &error);
  goccia_config_free(config);

  check(goccia_on_unhandled_rejection(engine, rejected, NULL, NULL, &error), &error);
  check(goccia_on_console(engine, keep_line, log, NULL, &error), &error);
  check(goccia_on_audit(engine, decided, NULL, NULL, &error), &error);

  check(goccia_parse_json(engine, "{ \"currency\": \"euros\" }", GOCCIA_NUL_TERMINATED, &shop, &error), &error);
  check(goccia_define_module(engine, "app:shop", GOCCIA_NUL_TERMINATED, shop, &error), &error);
  goccia_unref(shop);
  return engine;
}

/* runs a script and everything it leaves to do, such as timers, for about two seconds in all. The config's time limit is
   for one call, so it never ends a script that sets one timer after the other */
static goccia_status run(goccia_engine engine, const char *name, const char *source, goccia_error **error) {
  const time_t end = time(NULL) + 2;
  goccia_pending left;
  goccia_status status = goccia_run(engine, name, GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED,
                                    GOCCIA_SOURCE_AUTOMATIC, NULL, error);
  while (status == GOCCIA_OK) {
    int seconds = (int)(end - time(NULL));
    status = goccia_pending_state(engine, &left, NULL, error);
    if (status != GOCCIA_OK || left != GOCCIA_PENDING_WORK) return status;
    if (seconds <= 0) return goccia_fail("the script took too long", GOCCIA_NUL_TERMINATED, error);
    status = goccia_run_pending(engine, 1000 * seconds, error);
  }
  return status;
}

int main(void) {
  struct log log = {NULL, 0, 0};
  goccia_engine engine;
  goccia_error *error;
  goccia_status status;
  uint8_t *report;
  size_t length;

  engine = new_engine(&log);
  check(goccia_file_write(engine, "/orders.json", GOCCIA_NUL_TERMINATED, (const uint8_t *)ORDERS, strlen(ORDERS),
                          &error),
        &error);
  check(run(engine, "/report.mjs", REPORT, &error), &error);
  check(goccia_file_read(engine, "/report.txt", GOCCIA_NUL_TERMINATED, &report, &length, &error), &error);
  printf("%.*s\n", (int)length, (const char *)report);
  goccia_free(report);
  printf("it said: %.*s", (int)log.length, log.text);
  check(goccia_engine_free(engine, &error), &error);

  /* the next script never ends by itself. It gets an engine of its own, so it finds nothing of the first */
  log.length = 0;
  engine = new_engine(&log);
  status = run(engine, "/endless.js", "while (true) {}", &error);
  printf("the endless one: %s\n", goccia_status_text(status));
  goccia_error_free(error);

  /* the engine can go on after a limit. This script asks for another host */
  status = run(engine, "/curious.mjs", "await fetch('https://example.com/');", &error);
  printf("the curious one: %s: %s\n", goccia_error_name(error, NULL), goccia_error_message(error, NULL));
  goccia_error_free(error);

  /* no call takes long here, so `run` ends this one. Its timer goes with the engine */
  status = run(engine, "/patient.js", "setInterval(() => {}, 100);", &error);
  printf("the patient one: %s\n", goccia_error_message(error, NULL));
  goccia_error_free(error);
  check(goccia_engine_free(engine, &error), &error);

  free(log.text);
  return goccia_shutdown() == GOCCIA_OK ? 0 : 1;
}
