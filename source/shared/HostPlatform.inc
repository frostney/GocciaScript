{ What the host the build targets lacks, for the shared units (Shared.inc) and
  the engine (Goccia.Checks.inc) alike. }

{ Hosts without a socket API: Lakon's WASM lane, and FPC's WASI targets
  (WASI preview 1 has no sockets). Network requests there fail before any
  connection is tried; the URL and host checks still run. }
{$IF DEFINED(LAKON) OR DEFINED(WASI)}
  {$DEFINE GOCCIA_NO_SOCKETS}
{$IFEND}

{ Hosts that load no shared libraries: Lakon's WASM lane and FPC's WASI
  targets. LoadLibrary finds nothing there, so ICU and FFI report themselves
  unavailable. }
{$IF DEFINED(LAKON) OR DEFINED(WASI)}
  {$DEFINE GOCCIA_NO_DYNAMIC_LIBRARIES}
{$IFEND}

{ ICU linked into a wasm32-wasip1 module, which then reads ICU's data from a file its host offers (ICU.pas,
  docs/webassembly.md#icu). build.pas defines it when GOCCIA_WASM_ICU names the build of ICU to link. }
{$IF DEFINED(GOCCIA_STATIC_ICU) AND NOT DEFINED(WASI)}
  {$FATAL GOCCIA_STATIC_ICU links ICU into a WASI module only}
{$IFEND}

{ Hosts without a C math library: Lakon's WASM lane and FPC's WASI targets.
  FPC links no C library there, so a libm function becomes an import from a
  module "m" that neither a WASI runtime nor a browser provides. The engine's
  Math functions there use FdLibm, a Pascal port of fdlibm, % uses
  Goccia.NumberRemainder and ** Goccia.NumberExponentiation, as on macOS
  (Goccia.CMath and Goccia.Core make the choice). }
{$IF DEFINED(LAKON) OR DEFINED(WASI)}
  {$DEFINE GOCCIA_NO_LIBM}
{$IFEND}

{ Hosts without threads: Lakon's WASM lane and FPC's wasm32-wasip1 (only its
  wasip1threads target has them). A thread there runs on the caller's thread
  when it starts (ThreadLaunch), and work that needs one running beside the
  script, such as a timer, uses another way. }
{$IF DEFINED(LAKON) OR (DEFINED(WASI) AND NOT DEFINED(FPC_WASM_THREADS))}
  {$DEFINE GOCCIA_NO_THREADS}
{$IFEND}

{ Hosts whose call stack the program cannot see: WebAssembly keeps calls on the
  host engine's own stack, outside linear memory, where the address of a local
  says nothing about how deep the calls go. The engine counts how deeply its
  calls nest instead (Goccia.Core NativeDepth). }
{$IF DEFINED(CPUWASM) OR DEFINED(LAKON)}
  {$DEFINE GOCCIA_HIDDEN_CALL_STACK}
{$IFEND}
