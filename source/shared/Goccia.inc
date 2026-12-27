{$IFDEF FPC}
  {$mode delphiunicode} {$H+}
  { Without this, FPC reads a source file in the encoding of the system it runs on, which is not UTF-8 on Windows.
    It has to follow the mode, which discards an earlier one and the -Fc flag. }
  {$codepage utf8}
{$ENDIF}

{ FPC 3.2.4 changed three RTL interfaces this code uses. Generics.Defaults
  comparers and the Notify method of the Generics.Collections lists take
  their value as const instead of constref (Delphi has always used const),
  and the openssl unit renamed DLLSSLName and DLLUtilName to BaseSSLName and
  BaseCryptoName. These symbols keep FPC 3.2.2 building. }
{$IFDEF FPC}
  {$IF FPC_FULLVERSION < 30204}
    {$DEFINE GOCCIA_FPC_CONSTREF_COMPARERS}
    {$DEFINE GOCCIA_FPC_CONSTREF_COLLECTION_NOTIFY}
    {$DEFINE GOCCIA_FPC_OPENSSL_DLL_NAMES}
  {$ENDIF}
{$ENDIF}

{ Normalize compiler-specific CPU symbols once. Shared code branches on these
  project symbols instead of repeating FPC/Delphi aliases at every ABI site. }
{$IF DEFINED(CPU64) OR DEFINED(CPU64BITS)}
  {$DEFINE GOCCIA_CPU_64}
{$ENDIF}
{$IF DEFINED(CPUX86_64) OR DEFINED(CPUX64)}
  {$DEFINE GOCCIA_CPU_X86_64}
{$ENDIF}
{$IF DEFINED(CPUAARCH64) OR DEFINED(CPUARM64)}
  {$DEFINE GOCCIA_CPU_AARCH64}
{$ENDIF}
{$IF DEFINED(CPUI386) OR DEFINED(CPUX86)}
  {$DEFINE GOCCIA_CPU_X86}
{$ENDIF}
{$IF DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_AARCH64) OR DEFINED(GOCCIA_CPU_X86)}
  {$DEFINE GOCCIA_CPU_FFI_SUPPORTED}
{$ENDIF}

{$I HostPlatform.inc}

{ FPC defaults to AT&T syntax on x86. Delphi and GocciaScript assembly use
  Intel syntax, so establish the mode once for every included unit. }
{$IF DEFINED(FPC) AND (DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86))}
  {$ASMMODE INTEL}
{$ENDIF}

{ FPC's i386 builds do Single and Double arithmetic in SSE2, as the 64-bit
  targets do. The x87 unit rounds a Double result with its wider exponent
  range and then again when it is stored, so a result in Double's subnormal
  range could round twice: 1.2349373183628205e-308 / 3.3 came out one bit
  low. Extended stays on x87 with its 64-bit significand, and functions still
  return floating-point results in ST(0), so the calling convention does not
  change. SSE2 needs a Pentium 4 or Athlon 64 or later. Delphi's Win32
  compiler generates only x87 code, so its builds keep the double rounding. }
{$IF DEFINED(FPC) AND DEFINED(GOCCIA_CPU_X86)}
  {$FPUTYPE SSE2}
{$ENDIF}
{ FPC builds whose Double arithmetic follows a control register with a
  flush-to-zero mode: MXCSR on x86, FPCR on AArch64. }
{$IF DEFINED(FPC) AND (DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86) OR DEFINED(GOCCIA_CPU_AARCH64))}
  {$DEFINE GOCCIA_FLUSH_TO_ZERO_CONTROL}
{$ENDIF}
{$M+}
{$IFDEF PRODUCTION}
  {$IFDEF FPC}
    {$optimization autoInline}
  {$ENDIF}
  { Never enable FASTMATH. It reassociates and contracts floating-point
    operations and assumes no NaN/Inf, violating the strict IEEE-754 double
    semantics JavaScript requires. -O4 (used for production builds) would
    otherwise turn it on and miscompile float-sensitive paths — e.g. the
    edge-case Temporal ZonedDateTime.hoursInDay DST math (PR #797). This
    source-level guard keeps it off regardless of the optimization level. }
  {$IFDEF FPC}
    {$OPTIMIZATION NOFASTMATH}
  {$ENDIF}
  {$overflowchecks off}
  {$rangechecks off}
  {$S-}
  {$IFDEF FPC}
    {$OBJECTCHECKS OFF}
  {$ENDIF}
  {$C-}
{$ELSE}
  {$overflowchecks on}
  {$rangechecks on}
  {$S+}
  {$IFDEF FPC}
    {$OBJECTCHECKS ON}
  {$ENDIF}
  {$C+}
{$ENDIF}
{$IFDEF FPC}
  {$modeswitch advancedrecords}
{$ENDIF}

{ Temporal embeds generated IANA TZif data by default so Windows and other
  zoneinfo-less platforms can resolve named time zones without external files. }
{$IFNDEF GOCCIA_TEMPORAL_NO_EMBEDDED_TZDATA}
{$DEFINE GOCCIA_TEMPORAL_EMBEDDED_TZDATA}
{$ENDIF}

{ Intl embeds a minimal CLDR subset so locale canonicalization and
  formatting work even when system ICU is unavailable. Under LAKON
  the embedded-resource loader (TResourceStream)
  has no platform yet, so the define stays off and CLDRData's
  not-available branch compiles instead (every TryGet* answers
  False) — the same defer-with-gate shape as the rung-1 ICU guards.
  Embedding the 1.19 MB blob as a generated Pascal constant (the
  UnicodeData pattern) waits for an Intl consumer and a data-region
  bump on the Lakon side. }
{$IFNDEF GOCCIA_INTL_NO_EMBEDDED_CLDR}
{$IFNDEF LAKON}
{$DEFINE GOCCIA_INTL_EMBEDDED_CLDR}
{$ENDIF}
{$ENDIF}

{ RegExp embeds Unicode Character Database property tables so
  \p Unicode property escapes resolve when system ICU is unavailable. }
{$IFNDEF GOCCIA_REGEXP_NO_EMBEDDED_UCD}
{$DEFINE GOCCIA_REGEXP_EMBEDDED_UCD}
{$ENDIF}

{ Uncomment to enable bridge-crossing metrics on the GocciaScript runtime.
  When enabled, TGocciaRuntimeOperations tracks per-operation counts and
  prints a summary to stderr on destruction. }
{.$DEFINE BRIDGE_METRICS}

{ Uncomment to enable GC timing instrumentation. When enabled,
  TGarbageCollector measures mark and sweep phase durations per
  collection and prints a summary on destruction. }
{.$DEFINE GC_TIMING}

{ The constructors every value or property allocation runs are compiled
  without an implicit exception frame in production builds (see
  docs/core-patterns.md, "Managed Locals on Hot Paths"). Only there: a
  development build checks the stack in each routine's prologue (-Ct), and an
  overflow raised in a prologue after the instance was allocated would leak it
  without the frame. }
{$IF DEFINED(FPC) AND DEFINED(PRODUCTION)}
{$DEFINE GOCCIA_FRAMELESS_CONSTRUCTORS}
{$ENDIF}
