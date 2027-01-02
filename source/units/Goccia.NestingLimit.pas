unit Goccia.NestingLimit;

{$I Goccia.inc}

interface

const
  // How deeply source code and regular expression patterns may nest. The
  // parser, the engine's pre-parser (Goccia.PreParse, which reads a file
  // first where the engine compiles lazily) and the RegExp pattern compiler
  // are recursive descent: each level of nesting costs native stack frames,
  // and the production build has no stack check of its own, so a deep enough
  // program or pattern would run into the guard page and kill the process.
  // All three count their nesting and refuse the source once the count
  // passes this limit. The pre-parser counts no fewer levels than the
  // parser, so it accepts no file the parser refuses. In some places it
  // counts one more (a for-in or for-of head that is an expression, most
  // parameter defaults of an arrow function); a file it refuses is read by
  // the parser, whose result stands.
  //
  // The parser counts one level for each nested statement, each
  // AssignmentExpression (an array element, a property value, a call
  // argument, a template substitution, a parenthesized expression, an arrow
  // body, an assignment's right-hand side, a branch of a conditional), each
  // prefix operator (`!`, `typeof`, `await`, ...), each `new` and `**`
  // operand, and each `extends` clause, binding pattern and match pattern.
  // The expressions in an erased type (a computed key, a default) that the scan
  // over the type enters, each in the type of one around it, are counted apart
  // from those, against the same limit.
  // The RegExp compiler counts each group, lookaround and nested class.
  // Operator, member, call and type assertion chains (`a + b + c`,
  // `a.b().c`, `x!`, `x as T`) are parsed in a loop and do not count here;
  // MAX_TREE_HEIGHT bounds them.
  //
  // Real code stays far below the limit: the deepest nesting in the bundles
  // the benchmarks run (Web Tooling, JetStream, are-we-fast-yet) and in 542
  // distinct npm files (bundled webpack, Babel, TypeScript, Next.js) is 172
  // levels, in webpack's bundle5.js, and test262 stays below 130. The costliest constructs (computed member
  // keys, binding patterns, spreads) take about 3.5 KiB of stack per level
  // to parse in a production build and 4 KiB in a development build, so the
  // deepest accepted source parses in about half of an 8 MiB stack, the size
  // of the main thread and of the test runner's workers.
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  // A host whose call stack the program cannot see (HostPlatform.inc) has
  // only the host's: with V8's default 984 KB for WebAssembly, arrays nested
  // 500 deep overflowed it while parsing and 450 did not. 256 keeps the 172
  // levels of the deepest real code above.
  MAX_NESTING_DEPTH = 256;
  {$ELSE}
  MAX_NESTING_DEPTH = 1024;
  {$ENDIF}

  // How tall the syntax tree of a statement or expression may be, counting
  // each level of nesting and each link of an operator, member, call or type
  // assertion chain.
  // The parser builds a chain in a loop, but every pass after it (the
  // bytecode compiler and its analyses, freeing the tree) recurses once per link, so a chain long enough would overflow the
  // stack there. The parser bounds the height bottom up (see
  // TGocciaParser.LeaveNesting) and reports a SyntaxError past this limit.
  //
  // The tallest tree in the corpus above is 1,339, from the Unicode tables of
  // regenerate in Babel's bundle: a chain of 658 `.addRange(a, b)` calls,
  // each a member access and a call. A level of a tree this tall costs at
  // most about 0.9 KiB of stack in the later passes of a development build,
  // so the tallest accepted tree, on top of the deepest accepted nesting,
  // still fits an 8 MiB stack.
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  // On a host whose call stack the program cannot see, a member chain of
  // 2,800 links overflowed V8's default 984 KB and 2,500 did not; 1,536 keeps
  // the tallest tree above.
  MAX_TREE_HEIGHT = 1536;
  {$ELSE}
  MAX_TREE_HEIGHT = 4096;
  {$ENDIF}

  // The native stack a level of a tall tree takes, at most, in the passes that
  // walk it after the parse: 695 bytes measured on arm64 and 451 on x86-64 in
  // a production build, about 900 in a development build. The tallest tree of
  // real code above fits a stack of 1 MiB; one of MAX_TREE_HEIGHT takes up to
  // 2.75 MiB in a production build.
  {$IF NOT DEFINED(PRODUCTION)}
  TREE_LEVEL_STACK = 1024;
  {$ELSEIF DEFINED(CPUX86_64) AND NOT DEFINED(MSWINDOWS)}
  TREE_LEVEL_STACK = 512;
  {$ELSE}
  TREE_LEVEL_STACK = 704;
  {$IFEND}

  // Nesting no deeper than this is not checked against the native stack: it
  // uses about 32 KiB at most, less than the reserve the VM keeps free below
  // the deepest native re-entry, also on a stack of 128 KiB. So code that does
  // not nest deeply never looks up the bounds of the thread's stack.
  NESTING_UNCHECKED_DEPTH = 8;
  // The same on a stack that is not small (Goccia.NativeStackBounds): this much uses
  // a few hundred kilobytes at most, less than what such a stack keeps free.
  NESTING_ACCEPTED_DEPTH = 32;

// True when ADepth levels of nesting are more than the engine accepts: more
// than MAX_NESTING_DEPTH, or so many that the calling thread's native stack is
// nearly exhausted (NestingStackExhausted). The second case covers source parsed or a pattern compiled while the native
// stack is already deep, such as `new RegExp` in a getter that recursion has
// re-entered many times.
function NestingDepthExceeded(const ADepth: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
// True when, past NESTING_UNCHECKED_DEPTH levels on a small stack and
// NESTING_ACCEPTED_DEPTH on any other, the calling thread's native stack is
// used down to its NativeStackLimit.
function NestingStackExhausted(const ADepth: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
// True when the calling thread's native stack is used down to its
// NativeStackLimit, with ADepth levels open. False where the bounds of the stack cannot
// be found, and for the levels the reserve itself holds
// (NESTING_ACCEPTED_DEPTH).
function NativeStackNearlyExhausted(const ADepth: Integer): Boolean;
// True when NativeStackNearlyExhausted is, or when the native stack left does
// not hold a walk over a tree AHeight levels tall. The passes after the parse
// recurse once per level, the compiler's closure scan and the freeing of the
// tree without a check of their own, so the parser refuses such a tree.
function TreeTooTallForNativeStack(const AHeight: Integer): Boolean;

implementation

uses
  Goccia.NativeStackBounds;

function NestingDepthExceeded(const ADepth: Integer): Boolean;
begin
  Result := (ADepth > NESTING_UNCHECKED_DEPTH) and
    ((ADepth > MAX_NESTING_DEPTH) or NativeStackNearlyExhausted(ADepth));
end;

function NestingStackExhausted(const ADepth: Integer): Boolean;
begin
  Result := (ADepth > NESTING_UNCHECKED_DEPTH) and NativeStackNearlyExhausted(ADepth);
end;

function NativeStackNearlyExhausted(const ADepth: Integer): Boolean;
var
  Limit: NativeUInt;
begin
  if (ADepth <= NESTING_ACCEPTED_DEPTH) and not NativeStackIsSmall then
    Exit(False);
  Limit := NativeStackLimit;
  // Stacks grow down on every target the engine builds for.
  Result := (Limit <> 0) and (NativeStackPosition < Limit);
end;

function TreeTooTallForNativeStack(const AHeight: Integer): Boolean;
var
  Limit: NativeUInt;
begin
  if NativeStackNearlyExhausted(AHeight) then
    Exit(True);
  Limit := NativeStackWalkLimit;
  Result := (Limit <> 0) and
    (NativeStackPosition < Limit + NativeUInt(AHeight) * TREE_LEVEL_STACK);
end;

end.
