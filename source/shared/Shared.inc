{$IFDEF FPC}
  {$mode delphiunicode} {$H+}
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
