{ The engine's code indexes variable-length records past their declared bounds (array[0..0] of TValue), relies on
  wrapping integer arithmetic and has its own native stack guard: the range, overflow, assertion and stack
  checks of a development build stay off for it, so it compiles and runs the same inside the apps' builds }
{$R-}{$Q-}{$C-}{$S-}
{$I HostPlatform.inc}
{ the JIT emits x86-64 code for the System V calling convention and maps it near the thread's variables: Linux only }
{$IF defined(CPUX86_64) and defined(LINUX)}{$DEFINE GOCCIA_JIT}{$IFEND}
{ the engine's stacks (temp roots, registers, call frames) are made usable in steps, as they fill: a page Windows has
  committed counts as used memory before anything touches it, so there the engine reserves the addresses and commits
  the next step where it checks a stack's bound; Linux and macOS count a page from its first touch }
{$IFDEF MSWINDOWS}{$DEFINE GOCCIA_COMMIT_STEPS}{$ENDIF}
{ i386: Single and Double arithmetic in SSE2, as on the 64-bit targets (ADR 0191). The x87 unit rounds a Double
  result with its wider exponent range and again when it is stored, so a subnormal product or quotient could round
  twice. Extended stays on x87 and float results still return in ST(0), so the calling convention and the RTL
  are unchanged. }
{$IFDEF CPUI386}{$FPUTYPE SSE2}{$ENDIF}
