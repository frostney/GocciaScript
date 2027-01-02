unit Goccia.Artifact;
{ Bytecode files (.gbc): a compiled Script or Module written to bytes and read back.

  Unlike the prelude snapshot (Goccia.Snapshot), a bytecode file comes from disk and is untrusted input
  (docs/bytecode-vm.md, Binary loading is a validation boundary): the reader checks every length against what
  is left, every count against a limit and every tag against its known values, and rejects trailing bytes; the
  verifier (VerifyTemplate) then checks the code before anything of it runs.

  Layout, little-endian:
    header   magic 'GBC'#0, u16 format version (GOCCIA_GBC_VERSION), the runtime tag
             'goccia-engine', u64 engine fingerprint (the instruction set: a build whose opcodes differ rejects
             the file), source path (its extension gives the module's logical address), the compile profile
             (Goccia.Bytecode.Profile's wire fields, then the engine's unrestricted flag), u8 kind (0 Script,
             1 Module)
    sources  the source texts the templates' Function.prototype.toString ranges point into (usually one)
    module   a Module's record (TModuleInfo); a Script's import text (ScriptImportSource, an explicit Script's
             imports run as a module first)
    template the top-level template and, nested, every function in it (each upvalue: its descriptor, then the
             name of the binding it captures; then its source text, and the length of the rest of it, its body: the
             code, the tables and the functions in it, which a host's load can leave for the first call)
  Strings are UTF-16 code units, a u32 length first (-1: none). Constants carry an explicit kind (a double,
  an int32, undefined, null, a boolean, a string or a BigInt's decimal text): never raw value bits, which
  could forge a pointer or a hole. A tagged template's site number is stored relative to the file's first
  and given a fresh number at load. Inline caches are stored as their keys only. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Goccia.Core, Goccia.Instructions, Goccia.Compiler, Goccia.Bytecode.Profile;

const
  GOCCIA_GBC_VERSION = 213;
  GOCCIA_GBC_RUNTIME_TAG = 'goccia-engine';
  { the bounds every reader applies; SaveArtifact keeps a file to the first, so that it writes none a reader refuses }
  GOCCIA_GBC_MAX_FILE_BYTES = 64 * 1024 * 1024;
  GOCCIA_GBC_MAX_DEPTH = 256;

type
  EGocciaArtifact = class(Exception);

  TGocciaArtifact = record
    SourcePath: UnicodeString;
    Profile: TGocciaCompileProfile;
    { compiled by an unrestricted engine (every language form on: the conformance host) }
    Unrestricted: Boolean;
    Top: PFuncTemplate;
    { a Module's record (nil for a Script); the caller owns it }
    Info: TModuleInfo;
    { a Script's imports, run as a module before it (Goccia.Eval ScriptImportSource) }
    ScriptImports: UnicodeString;
  end;

{ the bytes of a compiled Script (A.Info nil) or Module; raises EGocciaArtifact for a template the format cannot
  hold (a lazy function not compiled yet, a constant of another kind, a filled inline cache) and for a file larger
  than GOCCIA_GBC_MAX_FILE_BYTES, which every reader refuses }
function SaveArtifact(const A: TGocciaArtifact): TBytes;
type
  TGocciaArtifactLoadOption = (
    { the bytes are this engine's own (Goccia.Modules' compiled module cache, which only passes bytes it knows this
      process wrote): a suspension's live register count is taken from them. It is the compiler's proof, which a file
      cannot be trusted to carry, so without this the verifier sets it to every register. }
    aloKeepSuspensionLiveness,
    { Data stays where it is, unchanged, until this thread's engine is done with (a host's own bytecode, linked into
      its program): a function in it is read and verified on its first call, a class constructor and a field initializer
      with what holds it. A body the reader or the verifier refuses is that call's SyntaxError. The run's limits stop
      the reading of a body as they stop the compile of one. }
    aloLazyBodies,
    { the functions' source texts are left out: they count as built-ins wherever a function's text tells the two
      apart (Function.prototype.toString, a pattern's constructor, a class in the console) }
    aloWithoutSource);
  TGocciaArtifactLoadOptions = set of TGocciaArtifactLoadOption;

{ reads and verifies Size bytes at Data (borrowed for the call only, but for aloLazyBodies): False with Err set when they
  are not a valid bytecode file for this engine. The templates are registered with this thread's engine (they live as
  long as it), and given back when the file fails after some of them were read; their ModuleId is ModuleId and their
  SourceName RuntimeName (the module's logical address). }
function LoadArtifact(Data: PByte; Size: Int64; const RuntimeName: UnicodeString; ModuleId: Integer;
  out A: TGocciaArtifact; var Err: UnicodeString; Options: TGocciaArtifactLoadOptions = []): Boolean;
{ reads and verifies the body of T, a function an aloLazyBodies load left for its first call (T^.Lazy a PLazyStub with
  Bodies set): False with an exception pending when the file's bytes are refused }
function ReadArtifactBody(T: PFuncTemplate): Boolean;
{ whether the bytes start as a bytecode file of any engine (the magic) }
function LooksLikeArtifact(Data: PByte; Size: Int64): Boolean;
{ the source path a bytecode file of this engine records (its header only, checked as LoadArtifact checks it):
  False with Err set when the bytes are not such a file }
function ArtifactSourcePath(Data: PByte; Size: Int64; out Path: UnicodeString; var Err: UnicodeString): Boolean;
{ the source path and compile profile a bytecode file of this engine records (its header only, checked as
  LoadArtifact checks it): False with Err set when the bytes are not such a file }
function ArtifactHeader(Data: PByte; Size: Int64; out Path: UnicodeString; out Profile: TGocciaCompileProfile;
  out Unrestricted: Boolean; var Err: UnicodeString): Boolean;
{ the engine fingerprint stored in the header }
function EngineFingerprint: QWord;
{ the profile code compiled now has (ModuleSource: the experimental JS module source flag), as a bytecode file
  records it }
function CurrentArtifactProfile(Module, ModuleSource: Boolean; out Unrestricted: Boolean): TGocciaCompileProfile;

implementation

uses
  TypInfo, Goccia.BigInteger, Goccia.BigIntV, Goccia.VM, Goccia.SourceSpan, Goccia.EngineFault,
  Goccia.Lazy, Goccia.NativeLimits, Goccia.ThreadState, Goccia.TextSemantics, Goccia.StringHash;

const
  MAGIC: array[0..3] of Byte = (Ord('G'), Ord('B'), Ord('C'), 0);
  { constant kinds }
  CK_DOUBLE = 0;
  CK_INT = 1;
  CK_SPECIAL = 2;   { undefined, null, false, true }
  CK_STRING = 3;
  CK_BIGINT = 4;
  { template flags }
  TF_ARROW = 1 shl 0;
  TF_CLASS_CTOR = 1 shl 1;
  TF_DERIVED = 1 shl 2;
  TF_METHOD = 1 shl 3;
  TF_GENERATOR = 1 shl 4;
  TF_ASYNC = 1 shl 5;
  TF_STRICT = 1 shl 6;
  TF_SIMPLE_PARAMS = 1 shl 7;
  TF_MAPPED_ARGS = 1 shl 8;
  TF_TOP_LEVEL = 1 shl 9;
  TF_KNOWN = (1 shl 10) - 1;

var
  Fingerprint: QWord = 0;

function EngineFingerprint: QWord;
var Op: TOp; S: string; I: Integer; H: QWord;
begin
  if Fingerprint <> 0 then Exit(Fingerprint);
  {$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
  H := 1469598103934665603 xor GOCCIA_GBC_VERSION;
  for Op := Low(TOp) to High(TOp) do
  begin
    S := GetEnumName(TypeInfo(TOp), Ord(Op)) + ';';
    for I := 1 to Length(S) do H := (H xor Ord(S[I])) * 1099511628211;
  end;
  H := (H xor QWord(INTRINSIC_COUNT)) * 1099511628211;
  {$POP}
  if H = 0 then H := 1;
  Fingerprint := H;
  Result := H;
end;

function LooksLikeArtifact(Data: PByte; Size: Int64): Boolean;
begin
  Result := (Size >= 4) and (Data[0] = MAGIC[0]) and (Data[1] = MAGIC[1]) and (Data[2] = MAGIC[2]) and
    (Data[3] = MAGIC[3]);
end;

{ ---------------- writing ---------------- }

type
  TWriter = class
  private
    S: TMemoryStream;
    Sources: array of UnicodeString;
    SiteBase: Integer;
    procedure Template(T, Parent: PFuncTemplate; Depth: Integer);
    function SourceIndex(const Src: UnicodeString): Integer;
    procedure CollectSources(T: PFuncTemplate; Depth: Integer);
    procedure SiteRange(T: PFuncTemplate; var Lo, Hi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure U8(V: Byte);
    procedure U16(V: Word);
    procedure I32(V: Integer);
    procedure U64(V: QWord);
    procedure Text(const U: UnicodeString);
    procedure Str(P: PStr);
  end;

constructor TWriter.Create;
begin
  S := TMemoryStream.Create;
end;

destructor TWriter.Destroy;
begin
  S.Free;
  inherited;
end;

procedure TWriter.U8(V: Byte); begin S.WriteBuffer(V, 1); end;
procedure TWriter.U16(V: Word); begin S.WriteBuffer(V, 2); end;
procedure TWriter.I32(V: Integer); begin S.WriteBuffer(V, 4); end;
procedure TWriter.U64(V: QWord); begin S.WriteBuffer(V, 8); end;

procedure TWriter.Text(const U: UnicodeString);
begin
  I32(Length(U));
  if Length(U) > 0 then S.WriteBuffer(U[1], Length(U) * 2);
end;

{ an atom; nil as -1, and the engine's internal keys the compiler names (UsingKey 0..2) as -2 - their index }
procedure TWriter.Str(P: PStr);
var K: Integer;
begin
  if P = nil then begin I32(-1); Exit; end;
  if P^.Hdr.Extra <> 0 then
  begin
    for K := 0 to 2 do
      if P = UsingKey(K) then begin I32(-2 - K); Exit; end;
    raise EGocciaArtifact.Create('a key no bytecode file can name (a symbol or private name)');
  end;
  Text(StrToUnicode(P));
end;

function TWriter.SourceIndex(const Src: UnicodeString): Integer;
var I: Integer;
begin
  { the same string, shared by the templates of one compilation: compare the pointer first }
  for I := 0 to High(Sources) do
    if (Pointer(Sources[I]) = Pointer(Src)) or (Sources[I] = Src) then Exit(I);
  Result := Length(Sources);
  SetLength(Sources, Result + 1);
  Sources[Result] := Src;
end;

procedure TWriter.CollectSources(T: PFuncTemplate; Depth: Integer);
var I, Start, Len: Integer; Src: string;
begin
  if Depth > GOCCIA_GBC_MAX_DEPTH then raise EGocciaArtifact.CreateFmt('functions nested more than %d deep', [GOCCIA_GBC_MAX_DEPTH]);
  if T^.SourceRange.GetRange(Src, Start, Len) then SourceIndex(Src);
  for I := 0 to High(T^.Children) do CollectSources(T^.Children[I], Depth + 1);
end;

procedure TWriter.SiteRange(T: PFuncTemplate; var Lo, Hi: Integer);
var I, C: Integer;
begin
  for I := 0 to T^.CodeLen - 1 do
    if InsOp(T^.Code[I]) = opTemplateObj then
    begin
      C := InsCU(T^.Code[I]);
      if C < Lo then Lo := C;
      if C > Hi then Hi := C;
    end;
  for I := 0 to High(T^.Children) do SiteRange(T^.Children[I], Lo, Hi);
end;

procedure TWriter.Template(T, Parent: PFuncTemplate; Depth: Integer);
var I, K, Flags, Start, Len: Integer; BodyAt: Int64; BodyLen: Integer; V: TValue; Ins_: QWord; Src: string; IC: PPropIC;
begin
  if T^.Lazy <> nil then raise EGocciaArtifact.Create('a function not compiled yet (lazy)');
  Str(T^.Name);
  I32(T^.NumParams); I32(T^.MaxRegs);
  I32(T^.RestReg); I32(T^.ArgsReg); I32(T^.HomeReg); I32(T^.NewTargetReg); I32(T^.AsyncReg);
  I32(T^.Length);
  Flags := Ord(T^.IsArrow) * TF_ARROW or Ord(T^.IsClassCtor) * TF_CLASS_CTOR or Ord(T^.IsDerived) * TF_DERIVED or
    Ord(T^.IsMethod) * TF_METHOD or Ord(T^.IsGenerator) * TF_GENERATOR or Ord(T^.IsAsync) * TF_ASYNC or
    Ord(T^.IsStrict) * TF_STRICT or Ord(T^.SimpleParams) * TF_SIMPLE_PARAMS or Ord(T^.MappedArgs) * TF_MAPPED_ARGS or
    Ord(T^.TopLevel) * TF_TOP_LEVEL;
  I32(Flags);
  I32(T^.DeclLine); I32(T^.DeclCol);
  I32(Length(T^.Upvals));
  for I := 0 to High(T^.Upvals) do
  begin
    U8(Ord(T^.Upvals[I].FromParentLocal));
    I32(T^.Upvals[I].Index);
    { the captured binding's name (ClosureCaptureName): every upvalue has one (the compiler pairs them) }
    if (I > High(T^.UpvalNames)) or (T^.UpvalNames[I] = nil) or (T^.UpvalNames[I]^.Len = 0) then
      raise EGocciaArtifact.Create('an upvalue without the name of the binding it captures');
    Str(T^.UpvalNames[I]);
  end;
  { Function.prototype.toString: a range of one of the sources, or text of its own }
  if T^.SourceRange.GetRange(Src, Start, Len) then
  begin
    U8(1);
    I32(SourceIndex(Src));
    I32(Start);
    I32(Len);
  end
  else
  begin
    U8(0);
    Text(T^.SourceRange.Get);
  end;
  { a class's field initializer is a function of the constructor's parent too (Goccia.Compiler makes its closure
    there): its index among the parent's children, -1 for none }
  K := -1;
  if T^.FieldInit <> nil then
  begin
    if Parent <> nil then
      for I := 0 to High(Parent^.Children) do
        if Parent^.Children[I] = T^.FieldInit then begin K := I; Break; end;
    if K < 0 then raise EGocciaArtifact.Create('a field initializer that is not a function of its class''s scope');
  end;
  I32(K);
  { the body's length, set once it is written }
  I32(0);
  BodyAt := S.Size;
  { code: a tagged template's site relative to the file's first }
  I32(T^.CodeLen); I32(T^.EntryPC);
  for I := 0 to T^.CodeLen - 1 do
  begin
    Ins_ := T^.Code[I];
    if InsOp(Ins_) = opTemplateObj then
      Ins_ := Ins(opTemplateObj, InsA(Ins_), InsB(Ins_), InsCU(Ins_) - SiteBase);
    U64(Ins_);
  end;
  { a line and a column for each instruction (0 unknown); the arrays may be longer (spare capacity) }
  for I := 0 to T^.CodeLen - 1 do
    if I <= High(T^.Lines) then I32(T^.Lines[I]) else I32(0);
  for I := 0 to T^.CodeLen - 1 do
    if I <= High(T^.Cols) then I32(T^.Cols[I]) else I32(0);
  I32(Length(T^.CallSites));
  for I := 0 to High(T^.CallSites) do
  begin
    I32(T^.CallSites[I].PC);
    Str(T^.CallSites[I].Text);
  end;
  I32(Length(T^.Consts));
  for I := 0 to High(T^.Consts) do
  begin
    V := T^.Consts[I];
    if IsDouble(V) then begin U8(CK_DOUBLE); U64(V); end
    else if IsInt(V) then begin U8(CK_INT); I32(Int32(UInt32(V))); end
    else if (V = VUndefined) or (V = VNull) or (V = VFalse) or (V = VTrue) then
    begin
      U8(CK_SPECIAL);
      U8(Byte(V and $FF));
    end
    else if IsString(V) then begin U8(CK_STRING); Str(PStr(PtrOf(V))); end
    else if IsBigInt(V) then begin U8(CK_BIGINT); Text(BigToString(V)); end
    else raise EGocciaArtifact.Create('a constant of a kind a bytecode file cannot hold');
  end;
  I32(Length(T^.ICs));
  for I := 0 to High(T^.ICs) do
  begin
    IC := @T^.ICs[I];
    { a fresh inline cache holds its key only }
    if (IC^.Shape <> nil) or (IC^.NewShape <> nil) or (IC^.PolyCount <> 0) or (IC^.Depth <> 0) or (IC^.Slot <> -1) then
      raise EGocciaArtifact.Create('an inline cache filled before the file was written');
    Str(IC^.Key);
  end;
  { global declarations (a Script's top level) }
  U8(T^.GdiKind);
  I32(Length(T^.GdiLex));
  for I := 0 to High(T^.GdiLex) do Str(T^.GdiLex[I]);
  I32(Length(T^.GdiLexConst));
  for I := 0 to High(T^.GdiLexConst) do U8(Ord(T^.GdiLexConst[I]));
  I32(Length(T^.GdiLexTypes));
  for I := 0 to High(T^.GdiLexTypes) do U8(T^.GdiLexTypes[I]);
  I32(Length(T^.GdiVars));
  for I := 0 to High(T^.GdiVars) do Str(T^.GdiVars[I]);
  I32(Length(T^.GdiTypedVars));
  for I := 0 to High(T^.GdiTypedVars) do
  begin
    Str(T^.GdiTypedVars[I]);
    U8(T^.GdiTypedVarCodes[I]);
  end;
  I32(Length(T^.GdiFuncs));
  for I := 0 to High(T^.GdiFuncs) do Str(T^.GdiFuncs[I]);
  I32(Length(T^.Children));
  for I := 0 to High(T^.Children) do Template(T^.Children[I], T, Depth + 1);
  BodyLen := S.Size - BodyAt;
  S.Position := BodyAt - SizeOf(BodyLen);
  I32(BodyLen);
  S.Position := S.Size;
end;

const
  { An entry's import name as a bytecode file holds it: the kinds of import that are not of a name (ModNamespace,
    ModDeferNamespace, ModSource) as these texts, and a name of one of these texts with ESCAPED_NAME_MARK before it.
    The mark is a lone surrogate, which no name holds (VerifyModuleInfo refuses one), so neither form is read as the
    other, and a file that holds a kind reads as it did before names were told apart from kinds (#3660). }
  FILE_NAMESPACE = '*namespace*';
  FILE_DEFER_NAMESPACE = '*defernamespace*';
  FILE_SOURCE = '*source*';
  ESCAPED_NAME_MARK = #$DC00;

function IsFileKindText(const N: UnicodeString): Boolean;
begin
  Result := (Length(N) > 0) and (N[1] = '*') and ((N = FILE_NAMESPACE) or (N = FILE_DEFER_NAMESPACE) or
    (N = FILE_SOURCE));
end;

function FileImportName(const N: UnicodeString): UnicodeString;
begin
  if N = ModNamespace then Result := FILE_NAMESPACE
  else if N = ModDeferNamespace then Result := FILE_DEFER_NAMESPACE
  else if N = ModSource then Result := FILE_SOURCE
  else if IsFileKindText(N) then Result := ESCAPED_NAME_MARK + N
  else Result := N;
end;

{ FileImportName undone; any other text with the mark stays as it is, for VerifyModuleInfo to refuse }
function MemoryImportName(const N: UnicodeString): UnicodeString;
begin
  if Length(N) = 0 then Result := N
  else if N[1] = '*' then
  begin
    if N = FILE_NAMESPACE then Result := ModNamespace
    else if N = FILE_DEFER_NAMESPACE then Result := ModDeferNamespace
    else if N = FILE_SOURCE then Result := ModSource
    else Result := N;
  end
  else if (N[1] = ESCAPED_NAME_MARK) and IsFileKindText(Copy(N, 2, MaxInt)) then Result := Copy(N, 2, MaxInt)
  else Result := N;
end;

function IsImportKind(const N: UnicodeString): Boolean;
begin
  Result := (N = ModNamespace) or (N = ModDeferNamespace) or (N = ModSource);
end;

procedure WriteModuleInfo(W: TWriter; Info: TModuleInfo);
  procedure Entries(const E: array of TModEntry);
  var I: Integer;
  begin
    W.I32(Length(E));
    for I := 0 to High(E) do
    begin
      W.Text(E[I].ExportName);
      W.Text(E[I].LocalName);
      W.Text(E[I].Request);
      W.Text(FileImportName(E[I].ImportName));
      W.I32(E[I].Slot);
      W.I32(E[I].SourceLine);
      W.I32(E[I].SourceColumn);
    end;
  end;
var I: Integer;
begin
  W.I32(Length(Info.Requests));
  for I := 0 to High(Info.Requests) do
  begin
    W.Text(Info.Requests[I]);
    if I <= High(Info.RequestLines) then W.I32(Info.RequestLines[I]) else W.I32(0);
    if I <= High(Info.RequestColumns) then W.I32(Info.RequestColumns[I]) else W.I32(0);
  end;
  Entries(Info.Imports);
  Entries(Info.LocalExports);
  Entries(Info.IndirectExports);
  W.I32(Length(Info.StarExports));
  for I := 0 to High(Info.StarExports) do W.Text(Info.StarExports[I]);
  W.I32(Length(Info.EvalOrder));
  for I := 0 to High(Info.EvalOrder) do
  begin
    W.Text(Info.EvalOrder[I].Req);
    W.U8(Ord(Info.EvalOrder[I].Eager));
  end;
  W.U8(Ord(Info.HasTLA));
  W.I32(Info.SlotCount);
end;

function SaveArtifact(const A: TGocciaArtifact): TBytes;
var W: TWriter; I, Lo, Hi: Integer; Body: TWriter; Total: Int64;
begin
  W := TWriter.Create;
  Body := TWriter.Create;
  try
    Body.CollectSources(A.Top, 1);
    Lo := MaxInt; Hi := -1;
    Body.SiteRange(A.Top, Lo, Hi);
    if Hi < 0 then Lo := 0;
    Body.SiteBase := Lo;
    Body.Template(A.Top, nil, 1);
    W.S.WriteBuffer(MAGIC, 4);
    W.U16(GOCCIA_GBC_VERSION);
    W.Text(GOCCIA_GBC_RUNTIME_TAG);
    W.U64(EngineFingerprint);
    W.Text(A.SourcePath);
    W.I32(Integer(A.Profile.CompatibilityMask));
    W.I32(Integer(A.Profile.PreprocessorMask));
    W.U8(Ord(A.Profile.StrictTypes));
    W.U8(Ord(A.Profile.WarningUnsupportedFeatures));
    W.U8(Ord(A.Profile.SourceType));
    W.U8(Ord(A.Unrestricted));
    W.I32(Length(Body.Sources));
    for I := 0 to High(Body.Sources) do W.Text(Body.Sources[I]);
    { the number of tagged template sites (fresh numbers at load) }
    if Hi < 0 then W.I32(0) else W.I32(Hi - Lo + 1);
    if A.Info <> nil then
    begin
      W.U8(1);
      WriteModuleInfo(W, A.Info);
    end
    else
    begin
      W.U8(0);
      W.Text(A.ScriptImports);
    end;
    { the readers' bound, before the bytes are joined: a file none of them takes is not handed out }
    Total := W.S.Size + Body.S.Size;
    if Total > GOCCIA_GBC_MAX_FILE_BYTES then
      raise EGocciaArtifact.CreateFmt('the bytecode file would be %d bytes, which exceeds the %d byte limit',
        [Total, GOCCIA_GBC_MAX_FILE_BYTES]);
    W.S.CopyFrom(Body.S, 0);
    SetLength(Result, W.S.Size);
    if W.S.Size > 0 then Move(W.S.Memory^, Result[0], W.S.Size);
  finally
    Body.Free;
    W.Free;
  end;
end;

{ ---------------- reading ---------------- }

type
  TReader = record
    P, Limit: PByte;
    { the body of a function that is called: its caller's run may be stopped while it is read (Goccia.NativeLimits
      CheckCompileLimits), Steps reads from now }
    IsBodyOfCall: Boolean;
    Steps: Integer;
    procedure Need(N: Int64);
    function U8: Byte;
    function U16: Word;
    function I32: Integer;
    function U64: QWord;
    { a count of items at least MinBytes each, checked against what is left }
    function Count(MinBytes: Integer): Integer;
    { the length of a text in UTF-16 units, 0 for none; all of it is there }
    function TextLen: Integer;
    function Text: UnicodeString;
    { past a text, unread }
    procedure SkipText;
    function Str: PStr;
  end;

procedure Fail(const Msg: string);
begin
  raise EGocciaArtifact.Create(Msg);
end;

procedure TReader.Need(N: Int64);
begin
  if (N < 0) or (N > Limit - P) then Fail('truncated bytecode file');
  if not IsBodyOfCall then Exit;
  { (a long text counts by its length) }
  Dec(Steps, 1 + N shr 6);
  if Steps <= 0 then CheckCompileLimits(Steps);
end;

function TReader.U8: Byte; begin Need(1); Result := P^; Inc(P); end;
function TReader.U16: Word; begin Need(2); Move(P^, Result, 2); Inc(P, 2); end;
function TReader.I32: Integer; begin Need(4); Move(P^, Result, 4); Inc(P, 4); end;
function TReader.U64: QWord; begin Need(8); Move(P^, Result, 8); Inc(P, 8); end;

function TReader.Count(MinBytes: Integer): Integer;
begin
  Result := I32;
  if Result < 0 then Fail('negative count in bytecode file');
  Need(Int64(Result) * MinBytes);
end;

function TReader.TextLen: Integer;
begin
  Result := I32;
  if Result < -1 then Fail('invalid string length in bytecode file');
  if Result < 0 then Exit(0);
  Need(Int64(Result) * 2);
end;

procedure TReader.SkipText;
begin
  Inc(P, TextLen * 2);
end;

function TReader.Text: UnicodeString;
var N: Integer;
begin
  N := TextLen;
  if N = 0 then Exit('');
  SetLength(Result, N);
  Move(P^, Result[1], N * 2);
  Inc(P, N * 2);
end;

function TReader.Str: PStr;
var N: Integer;
begin
  N := I32;
  if N = -1 then Exit(nil);
  if (N <= -2) and (N >= -4) then Exit(UsingKey(-2 - N));
  if N < 0 then Fail('invalid string length in bytecode file');
  Need(Int64(N) * 2);
  Result := AtomOfChars(PWideChar(P), N);
  Inc(P, N * 2);
end;

type
  { what reading a function of a file needs beside its bytes: one for a load, kept by the stubs of the functions it left
    for their first call }
  TLoadState = class(TInterfacedObject)
  public
    Sources: array of UnicodeString;
    SiteBase, SiteCount: Integer;
    RuntimeName: UnicodeString;
    ModuleId: Integer;
    Options: TGocciaArtifactLoadOptions;
  end;

const
  WRONG_LENGTH = 'a function of another length than its bytecode file says';

function ValidBigIntText(const S: UnicodeString): Boolean;
var I, First: Integer;
begin
  First := 1;
  if (Length(S) > 0) and (S[1] = '-') then First := 2;
  Result := (Length(S) >= First) and (Length(S) <= 1 shl 20);
  if not Result then Exit;
  for I := First to Length(S) do
    if (S[I] < '0') or (S[I] > '9') then Exit(False);
end;

procedure ReadBody(var R: TReader; St: TLoadState; T: PFuncTemplate; Depth: Integer); forward;
procedure ReadStubBody(T: PFuncTemplate; IsBodyOfCall: Boolean); forward;
procedure DropStub(T: PFuncTemplate); forward;

{ FieldInitIdx: the template's field initializer as an index among its parent's children (-1 none), which the
  parent resolves }
function ReadTemplate(var R: TReader; St: TLoadState; Depth: Integer; out FieldInitIdx: Integer): PFuncTemplate;
var T: PFuncTemplate; I, Flags, SrcIdx, Start, Len: Integer; B: Byte; Rest: PByte; Stub: PLazyStub;
begin
  if Depth > GOCCIA_GBC_MAX_DEPTH then Fail(Format('functions nested more than %d deep', [GOCCIA_GBC_MAX_DEPTH]));
  New(T);
  { every field starts zeroed: the runtime caches (new's, the JIT's, the profiler's) start empty }
  FillChar(T^, SizeOf(TFuncTemplate), 0);
  RegisterTemplate(T);
  Result := T;
  T^.Name := R.Str;
  T^.NumParams := R.I32; T^.MaxRegs := R.I32;
  T^.RestReg := R.I32; T^.ArgsReg := R.I32; T^.HomeReg := R.I32; T^.NewTargetReg := R.I32; T^.AsyncReg := R.I32;
  { ExpectedProps is a run-time sizing cache (opRet raises it): it starts at 0 }
  T^.Length := R.I32;
  Flags := R.I32;
  if Flags and not TF_KNOWN <> 0 then Fail('unknown function flags in bytecode file');
  T^.IsArrow := Flags and TF_ARROW <> 0;
  T^.IsClassCtor := Flags and TF_CLASS_CTOR <> 0;
  T^.IsDerived := Flags and TF_DERIVED <> 0;
  T^.IsMethod := Flags and TF_METHOD <> 0;
  T^.IsGenerator := Flags and TF_GENERATOR <> 0;
  T^.IsAsync := Flags and TF_ASYNC <> 0;
  T^.IsStrict := Flags and TF_STRICT <> 0;
  T^.SimpleParams := Flags and TF_SIMPLE_PARAMS <> 0;
  T^.MappedArgs := Flags and TF_MAPPED_ARGS <> 0;
  T^.TopLevel := Flags and TF_TOP_LEVEL <> 0;
  T^.DeclLine := R.I32; T^.DeclCol := R.I32;
  SetLength(T^.Upvals, R.Count(9));
  SetLength(T^.UpvalNames, Length(T^.Upvals));
  for I := 0 to High(T^.Upvals) do
  begin
    B := R.U8;
    if B > 1 then Fail('invalid upvalue descriptor in bytecode file');
    T^.Upvals[I].FromParentLocal := B = 1;
    T^.Upvals[I].Index := R.I32;
    T^.UpvalNames[I] := R.Str;
    if (T^.UpvalNames[I] = nil) or (T^.UpvalNames[I]^.Len = 0) then Fail('invalid upvalue name in bytecode file');
  end;
  case R.U8 of
    0: if aloWithoutSource in St.Options then R.SkipText else T^.SourceRange.SetText(R.Text);
    1:
      begin
        SrcIdx := R.I32; Start := R.I32; Len := R.I32;
        if (SrcIdx < 0) or (SrcIdx > High(St.Sources)) or (Start < 0) or (Len < 0) or
           (not (aloWithoutSource in St.Options) and (Int64(Start) + Len > Length(St.Sources[SrcIdx]))) then
          Fail('invalid source range in bytecode file');
        if (Len > 0) and not (aloWithoutSource in St.Options) then T^.SourceRange.SetRange(St.Sources[SrcIdx], Start, Len);
      end;
  else
    Fail('invalid source text tag in bytecode file');
  end;
  T^.SourceName := St.RuntimeName;
  T^.ModuleId := St.ModuleId;
  FieldInitIdx := R.I32;
  if FieldInitIdx < -1 then Fail('invalid field initializer in bytecode file');
  if (FieldInitIdx >= 0) and (Depth = 1) then Fail('field initializer on a top level in bytecode file');
  Len := R.Count(1);
  Rest := R.P + Len;
  if (aloLazyBodies in St.Options) and (Depth > 1) and not T^.IsClassCtor then
  begin
    New(Stub);
    Stub^ := Default(TLazyStub);
    Stub^.SnapPos := R.P;
    Stub^.BodyEnd := Rest;
    Stub^.Depth := Depth;
    Stub^.Bodies := St;
    T^.Lazy := Stub;
    T^.FastCall := False;
    R.P := Rest;
    Exit;
  end;
  ReadBody(R, St, T, Depth);
  if R.P <> Rest then Fail(WRONG_LENGTH);
end;

{ what a function's head leaves: its code, tables and functions. T cannot be called before VerifyTree finishes it }
procedure ReadBody(var R: TReader; St: TLoadState; T: PFuncTemplate; Depth: Integer);
var I, N, Site: Integer; Ins_, Bits: QWord; Kind, B: Byte; BigText: UnicodeString; P: PStr; FI: array of Integer;
  Init: PFuncTemplate; Step: TBigIntegerStep;
begin
  T^.CodeLen := R.Count(8);
  T^.EntryPC := R.I32;
  SetLength(T^.Code, T^.CodeLen);
  for I := 0 to T^.CodeLen - 1 do
  begin
    Ins_ := R.U64;
    if (Ins_ and $FF) > Ord(High(TOp)) then Fail(Format('unknown opcode %d in bytecode file', [Ins_ and $FF]));
    if InsOp(Ins_) = opTemplateObj then
    begin
      Site := InsCU(Ins_);
      if Site >= St.SiteCount then Fail('tagged template site out of range in bytecode file');
      Ins_ := Ins(opTemplateObj, InsA(Ins_), InsB(Ins_), St.SiteBase + Site);
    end;
    T^.Code[I] := Ins_;
  end;
  R.Need(Int64(T^.CodeLen) * 8);
  SetLength(T^.Lines, T^.CodeLen);
  for I := 0 to T^.CodeLen - 1 do T^.Lines[I] := R.I32;
  SetLength(T^.Cols, T^.CodeLen);
  for I := 0 to T^.CodeLen - 1 do T^.Cols[I] := R.I32;
  SetLength(T^.CallSites, R.Count(8));
  for I := 0 to High(T^.CallSites) do
  begin
    T^.CallSites[I].PC := R.I32;
    T^.CallSites[I].Text := R.Str;
  end;
  SetLength(T^.Consts, R.Count(2));
  for I := 0 to High(T^.Consts) do
  begin
    Kind := R.U8;
    case Kind of
      CK_DOUBLE:
        begin
          Bits := R.U64;
          if not IsDouble(Bits) then Fail('invalid number constant in bytecode file');
          T^.Consts[I] := Bits;
        end;
      CK_INT: T^.Consts[I] := MkInt(R.I32);
      CK_SPECIAL:
        begin
          B := R.U8;
          if B > 3 then Fail('invalid constant in bytecode file');
          T^.Consts[I] := TAG_SPECIAL or B;
        end;
      CK_STRING:
        begin
          T^.Consts[I] := VUndefined;
          P := R.Str;
          if P = nil then Fail('invalid string constant in bytecode file');
          T^.Consts[I] := MkPtr(P);
        end;
      CK_BIGINT:
        begin
          BigText := R.Text;
          if not ValidBigIntText(BigText) then Fail('invalid BigInt constant in bytecode file');
          { (one of a few thousand digits takes as long as a thousand instructions, a long one much longer) }
          if R.IsBodyOfCall then CheckCompileLimitsNow;
          if R.IsBodyOfCall then Step := @CheckCompileLimitsNow else Step := nil;
          T^.Consts[I] := BigToValue(TBigInteger.FromDecimalString(string(BigText), Step), True);
        end;
    else
      Fail('unknown constant kind in bytecode file');
    end;
  end;
  N := R.Count(4);
  SetLength(T^.ICs, N);
  for I := 0 to N - 1 do
  begin
    FillChar(T^.ICs[I], SizeOf(TPropIC), 0);
    T^.ICs[I].Key := R.Str;
    T^.ICs[I].Slot := -1;
  end;
  T^.GdiKind := R.U8;
  if T^.GdiKind > 2 then Fail('invalid global declaration kind in bytecode file');
  SetLength(T^.GdiLex, R.Count(4));
  for I := 0 to High(T^.GdiLex) do T^.GdiLex[I] := R.Str;
  SetLength(T^.GdiLexConst, R.Count(1));
  for I := 0 to High(T^.GdiLexConst) do T^.GdiLexConst[I] := R.U8 <> 0;
  SetLength(T^.GdiLexTypes, R.Count(1));
  for I := 0 to High(T^.GdiLexTypes) do T^.GdiLexTypes[I] := R.U8;
  SetLength(T^.GdiVars, R.Count(4));
  for I := 0 to High(T^.GdiVars) do T^.GdiVars[I] := R.Str;
  SetLength(T^.GdiTypedVars, R.Count(5));
  SetLength(T^.GdiTypedVarCodes, Length(T^.GdiTypedVars));
  for I := 0 to High(T^.GdiTypedVars) do
  begin
    T^.GdiTypedVars[I] := R.Str;
    T^.GdiTypedVarCodes[I] := R.U8;
  end;
  SetLength(T^.GdiFuncs, R.Count(4));
  for I := 0 to High(T^.GdiFuncs) do T^.GdiFuncs[I] := R.Str;
  SetLength(T^.Children, R.Count(4));
  SetLength(FI, Length(T^.Children));
  for I := 0 to High(T^.Children) do T^.Children[I] := nil;
  for I := 0 to High(T^.Children) do T^.Children[I] := ReadTemplate(R, St, Depth + 1, FI[I]);
  { the children's field initializers: functions of this template too }
  for I := 0 to High(T^.Children) do
    if FI[I] >= 0 then
    begin
      if (FI[I] > High(T^.Children)) or (FI[I] = I) then Fail('invalid field initializer in bytecode file');
      Init := T^.Children[FI[I]];
      { a construction reads more of it than a call's frame does. It is verified with the function read here }
      if Init^.Lazy <> nil then
      begin
        ReadStubBody(Init, R.IsBodyOfCall);
        DropStub(Init);
      end;
      T^.Children[I]^.FieldInit := Init;
    end;
end;

function ReadModuleInfo(var R: TReader): TModuleInfo;
  procedure Entries(var E: array of TModEntry);
  var I: Integer; S: UnicodeString;
  begin
    for I := 0 to High(E) do
    begin
      E[I].ExportName := R.Text;
      E[I].LocalName := R.Text;
      E[I].Request := R.Text;
      S := R.Text;
      { a file holds a kind as its text (FileImportName), never in the form a record holds it, which is no name }
      if IsImportKind(S) then Fail('module name that is not well-formed UTF-16 in bytecode file');
      E[I].ImportName := MemoryImportName(S);
      E[I].Slot := R.I32;
      E[I].SourceLine := R.I32;
      E[I].SourceColumn := R.I32;
    end;
  end;
var I, N: Integer; B: Byte;
begin
  Result := TModuleInfo.Create;
  try
    N := R.Count(12);
    SetLength(Result.Requests, N);
    SetLength(Result.RequestLines, N);
    SetLength(Result.RequestColumns, N);
    for I := 0 to N - 1 do
    begin
      Result.Requests[I] := R.Text;
      Result.RequestLines[I] := R.I32;
      Result.RequestColumns[I] := R.I32;
    end;
    SetLength(Result.Imports, R.Count(28));
    Entries(Result.Imports);
    SetLength(Result.LocalExports, R.Count(28));
    Entries(Result.LocalExports);
    SetLength(Result.IndirectExports, R.Count(28));
    Entries(Result.IndirectExports);
    SetLength(Result.StarExports, R.Count(4));
    for I := 0 to High(Result.StarExports) do Result.StarExports[I] := R.Text;
    SetLength(Result.EvalOrder, R.Count(5));
    for I := 0 to High(Result.EvalOrder) do
    begin
      Result.EvalOrder[I].Req := R.Text;
      B := R.U8;
      if B > 1 then Fail('invalid module request phase in bytecode file');
      Result.EvalOrder[I].Eager := B = 1;
    end;
    B := R.U8;
    if B > 1 then Fail('invalid module flag in bytecode file');
    Result.HasTLA := B = 1;
    Result.SlotCount := R.I32;
  except
    Result.Free;
    raise;
  end;
end;

{ ---------------- verifying ---------------- }

const
  { registers an instruction can name (A and B are 16-bit) }
  MAX_REGS = $FFFF;

{ reads the body of T that the load left in its stub, which stays }
procedure ReadStubBody(T: PFuncTemplate; IsBodyOfCall: Boolean);
var R: TReader; St: TLoadState; Stub: PLazyStub;
begin
  Stub := PLazyStub(T^.Lazy);
  St := Stub^.Bodies as TLoadState;
  R := Default(TReader);
  R.P := Stub^.SnapPos;
  R.Limit := Stub^.BodyEnd;
  R.IsBodyOfCall := IsBodyOfCall;
  { the functions in it are the same Script's or module's, also when the host named that after the load
    (Goccia.Modules MarkScriptTemplates) }
  St.ModuleId := T^.ModuleId;
  ReadBody(R, St, T, Stub^.Depth);
  if R.P <> R.Limit then Fail(WRONG_LENGTH);
end;

procedure DropStub(T: PFuncTemplate);
begin
  Dispose(PLazyStub(T^.Lazy));
  T^.Lazy := nil;
end;

procedure Reject(T: PFuncTemplate; PC: Integer; const Msg: string);
var N: UnicodeString;
begin
  if (T <> nil) and (T^.Name <> nil) then N := StrToUnicode(T^.Name) else N := '<anonymous>';
  if PC >= 0 then
    raise EGocciaArtifact.CreateFmt('invalid bytecode in %s at instruction %d: %s', [string(N), PC, Msg])
  else
    raise EGocciaArtifact.CreateFmt('invalid bytecode in %s: %s', [string(N), Msg]);
end;

{ the invariants of a function's head, which is all a closure is made from: its name, kind and register layout, and its
  upvalues against the parent, which makes the closure }
procedure VerifyHead(T, Parent: PFuncTemplate; IsTop: Boolean);
  procedure OptReg(R: Integer; const What: string);
  begin
    if (R < -1) or (R >= T^.MaxRegs) then Reject(T, -1, Format('%s register %d outside 0..%d', [What, R, T^.MaxRegs - 1]));
  end;
var I: Integer;
begin
  if (T^.MaxRegs < 0) or (T^.MaxRegs > MAX_REGS) then Reject(T, -1, Format('register count %d', [T^.MaxRegs]));
  if (T^.NumParams < 0) or (T^.NumParams > T^.MaxRegs) then Reject(T, -1, Format('parameter count %d', [T^.NumParams]));
  { the compiler refuses a function that captures more (Goccia.Instructions MAX_UPVALS) }
  if Length(T^.Upvals) > MAX_UPVALS then Reject(T, -1, Format('upvalue count %d', [Length(T^.Upvals)]));
  OptReg(T^.RestReg, 'rest');
  OptReg(T^.ArgsReg, 'arguments');
  OptReg(T^.HomeReg, 'home object');
  OptReg(T^.NewTargetReg, 'new.target');
  OptReg(T^.AsyncReg, 'promise');
  if T^.Length < 0 then Reject(T, -1, 'negative length');
  { the baseline JIT's callee fill needs two registers past the parameters (the compiler leaves six) }
  if T^.NumParams + 2 > T^.MaxRegs then Reject(T, -1, Format('%d parameters in %d registers', [T^.NumParams, T^.MaxRegs]));
  if T^.Name = nil then Reject(T, -1, 'no name');
  if T^.IsDerived and not T^.IsClassCtor then Reject(T, -1, 'derived but not a class constructor');
  if T^.IsClassCtor and (T^.IsArrow or T^.IsGenerator or T^.IsAsync) then
    Reject(T, -1, 'class constructor that is an arrow, a generator or async');
  if T^.IsAsync and not T^.IsGenerator and (T^.AsyncReg < 0) then
    Reject(T, -1, 'async function without its promise register');
  if IsTop then
  begin
    if not T^.TopLevel then Reject(T, -1, 'top level not marked so');
    if Length(T^.Upvals) <> 0 then Reject(T, -1, 'top level with upvalues');
  end
  else
  begin
    if T^.TopLevel then Reject(T, -1, 'nested function marked as a top level');
    for I := 0 to High(T^.Upvals) do
      if T^.Upvals[I].FromParentLocal then
      begin
        if (T^.Upvals[I].Index < 0) or (T^.Upvals[I].Index >= Parent^.MaxRegs) then
          Reject(T, -1, Format('upvalue %d names register %d of its parent', [I, T^.Upvals[I].Index]));
      end
      else if (T^.Upvals[I].Index < 0) or (T^.Upvals[I].Index > High(Parent^.Upvals)) then
        Reject(T, -1, Format('upvalue %d names upvalue %d of its parent', [I, T^.Upvals[I].Index]));
  end;
end;

{ the invariants of its body's tables }
procedure VerifyTables(T: PFuncTemplate; IsTop: Boolean);
var I: Integer;
begin
  if T^.CodeLen < 1 then Reject(T, -1, 'no code');
  if (T^.EntryPC < 0) or (T^.EntryPC >= T^.CodeLen) then Reject(T, -1, Format('entry %d outside the code', [T^.EntryPC]));
  for I := 0 to High(T^.CallSites) do
    if (T^.CallSites[I].PC < 0) or (T^.CallSites[I].PC >= T^.CodeLen) or
       ((I > 0) and (T^.CallSites[I].PC <= T^.CallSites[I - 1].PC)) then
      Reject(T, -1, 'call site table out of order or outside the code');
  if Length(T^.GdiLexConst) <> Length(T^.GdiLex) then Reject(T, -1, 'global lexical table lengths differ');
  if (Length(T^.GdiLexTypes) <> 0) and (Length(T^.GdiLexTypes) <> Length(T^.GdiLex)) then
    Reject(T, -1, 'global lexical type table length differs');
  for I := 0 to High(T^.GdiLexTypes) do
    if T^.GdiLexTypes[I] > TYPE_OBJECT then Reject(T, -1, Format('global lexical type %d invalid', [T^.GdiLexTypes[I]]));
  for I := 0 to High(T^.GdiTypedVarCodes) do
    if (T^.GdiTypedVarCodes[I] < TYPE_NUMBER) or (T^.GdiTypedVarCodes[I] > TYPE_OBJECT) then
      Reject(T, -1, Format('global var type %d invalid', [T^.GdiTypedVarCodes[I]]));
  { every global declaration names its binding (declaring one with no name would look up a nil key) }
  for I := 0 to High(T^.GdiLex) do
    if T^.GdiLex[I] = nil then Reject(T, -1, 'global lexical binding without a name');
  for I := 0 to High(T^.GdiVars) do
    if T^.GdiVars[I] = nil then Reject(T, -1, 'global var without a name');
  for I := 0 to High(T^.GdiFuncs) do
    if T^.GdiFuncs[I] = nil then Reject(T, -1, 'global function without a name');
  for I := 0 to High(T^.GdiTypedVars) do
    if T^.GdiTypedVars[I] = nil then Reject(T, -1, 'typed global var without a name');
  if ((Length(T^.GdiLexTypes) <> 0) or (Length(T^.GdiTypedVars) <> 0)) and (T^.GdiKind = 0) then
    Reject(T, -1, 'global declaration types without global declarations');
  if (T^.GdiKind <> 0) and not IsTop then Reject(T, -1, 'global declarations outside a top level');
end;

procedure VerifyCode(T: PFuncTemplate; IsBodyOfCall: Boolean); forward;

{ verifies a function whose body was read, and those read in it. Only one that passed is finished: until then no engine
  tier runs its code (FastCall is False, and its code, caches and constants have no base). IsBodyOfCall: the run's limits
  stop it, as they do the read }
procedure VerifyTree(T: PFuncTemplate; IsTop, IsBodyOfCall: Boolean);
var I: Integer; FieldInit: PFuncTemplate;
begin
  VerifyTables(T, IsTop);
  VerifyCode(T, IsBodyOfCall);
  { a field initializer is one of the parent's children (the reader made it so): verified as that }
  for I := 0 to High(T^.Children) do
  begin
    VerifyHead(T^.Children[I], T, False);
    { one left for its first call is verified then }
    if T^.Children[I]^.Lazy = nil then VerifyTree(T^.Children[I], False, IsBodyOfCall);
  end;
  { the cached parts: constant and IC bases, the call and capture flags. A constructor is finished without its field
    initializer, as the compiler finishes it before the class around it adds one: it does not make the constructor
    itself one that captures, which the inliner leaves alone }
  FieldInit := T^.FieldInit;
  T^.FieldInit := nil;
  FinishTemplate(T);
  T^.FieldInit := FieldInit;
end;

{ The module record check's tables: names found by hash in a table sized once for the count it will hold, so that
  each lookup and addition is a probe or two, with no allocation, growth or storage charge (#3605). The names come
  from the file, so the hash is Goccia.StringHash's, seeded when the process starts: a file cannot choose names that
  all fall into one run of slots. A table holds each name's text without a reference of its own: every name it is
  given is a string of the record, which outlives the check. }
type
  TNameTable = record
    Names: array of Pointer; { the text of a name of the record, not counted as a reference }
    Values: array of Integer;
    Slots: array of Integer; { 1 + an index into Names; 0 for an empty slot }
    Count, Mask: Integer;
  end;

procedure NameTableInit(var T: TNameTable; Capacity: Integer);
var Size: Integer;
begin
  Size := 8;
  while Size < 2 * Capacity do Size := Size * 2;
  SetLength(T.Slots, Size);
  FillChar(T.Slots[0], Size * SizeOf(Integer), 0);
  SetLength(T.Names, Capacity);
  SetLength(T.Values, Capacity);
  T.Count := 0;
  T.Mask := Size - 1;
end;

{ the slot Name is in, or the empty slot it would take; Index its index in Names, or -1 }
function NameTableProbe(const T: TNameTable; const Name: UnicodeString; out Index: Integer): Integer;
begin
  Result := Integer(HashUnicodeString(Name) and Cardinal(T.Mask));
  while T.Slots[Result] <> 0 do
  begin
    Index := T.Slots[Result] - 1;
    if UnicodeString(T.Names[Index]) = Name then Exit;
    Result := (Result + 1) and T.Mask;
  end;
  Index := -1;
end;

function NameTableFind(const T: TNameTable; const Name: UnicodeString; out Value: Integer): Boolean;
var Index: Integer;
begin
  NameTableProbe(T, Name, Index);
  Result := Index >= 0;
  if Result then Value := T.Values[Index] else Value := -1;
end;

{ adds Name with Value; False, adding nothing, when it is there already }
function NameTableAdd(var T: TNameTable; const Name: UnicodeString; Value: Integer): Boolean;
var Slot, Index: Integer;
begin
  Slot := NameTableProbe(T, Name, Index);
  Result := Index < 0;
  if not Result then Exit;
  T.Names[T.Count] := Pointer(Name);
  T.Values[T.Count] := Value;
  Inc(T.Count);
  T.Slots[Slot] := T.Count;
end;

{ A module's record as CollectModule writes it, its parts checked against one another, since the linker, the evaluator
  and the namespace builder look one part up by another and trust what they find (#3605):
  - Requests: each in ModuleRequestKey's form, none twice, each at the place of a declaration (a place: a line and a
    column, both positive);
  - EvalOrder: each entry a request of Requests, no request twice in one phase;
  - Imports: entry I in cell I, under a local name no other import has, from a request of Requests, at the place of
    its declaration; a namespace or named import needs its request evaluated eagerly, a deferred namespace's
    deferred, a source phase import's neither. An import name is a kind (ModNamespace, ModDeferNamespace, ModSource)
    or a name, which no kind can spell (#3660);
  - LocalExports: a local name no import has and no request; the cells after the imports, one for each local name in
    the order the names first come, so two exports of one binding share its cell; no place;
  - IndirectExports: no local name and no cell, a request of Requests in the phase its import name needs, as an
    import's, at the place of its declaration;
  - no export name twice among the local and indirect exports, and every name of the record well-formed UTF-16, as
    the compiler refuses a string export name that is not; each star export a request evaluated eagerly;
  - every request used: named by an entry or by EvalOrder. A deferred phase only for a request a
    deferred namespace import names. EvalOrder's order among its entries is not checked: any order links;
  - the cell count the imports and the local names make, and the module's function a generator, async exactly when
    the record says the module has top-level await.
  One pass over each part, each request and name found through a seeded table (TNameTable): expected time in
  proportion to the entries. }
procedure VerifyModuleInfo(const A: TGocciaArtifact);
const
  { what a request's entries are, as bits }
  U_EAGER = 1;          { an eager entry in EvalOrder }
  U_DEFERRED = 2;       { a deferred entry in EvalOrder }
  U_SOURCE = 4;         { a source phase import }
  U_NEED_EAGER = 8;     { a namespace or named import, an indirect export or a star export of it }
  U_NEED_DEFERRED = 16; { a deferred namespace import of it }
var
  Info: TModuleInfo;
  Requests, ImportNames, LocalCells, ExportNames: TNameTable;
  Uses_: array of Integer;
  I, N, NextCell: Integer;

  procedure Bad(const Msg: string);
  begin
    Reject(A.Top, -1, Msg);
  end;

  { a declaration's line and column, both 0 for none: only shown in messages, so any positive pair the compiler can
    write, a declaration past the 64 MiB a file may hold included }
  procedure Location(Line, Column: Integer; Required: Boolean);
  begin
    if (Line < 0) or (Column < 0) or ((Line = 0) <> (Column = 0)) or (Required <> (Line > 0)) then
      Bad('invalid module declaration location');
  end;

  { an entry's request: one of the record's requests; a key in no form the compiler writes is reported as such }
  function RequestOf(const Key: UnicodeString): Integer;
  var
    KeySpec, KeyType: UnicodeString;
  begin
    if NameTableFind(Requests, Key, Result) then Exit;
    if not ModuleRequestParts(Key, KeySpec, KeyType) then Bad('invalid module request');
    Bad('module entry names a request the module does not have');
  end;

  { what an import or an indirect export of ImportName from request R needs of R }
  procedure Needs(R: Integer; const ImportName: UnicodeString);
  begin
    if ImportName = ModSource then Uses_[R] := Uses_[R] or U_SOURCE
    else if ImportName = ModDeferNamespace then Uses_[R] := Uses_[R] or U_NEED_DEFERRED
    else Uses_[R] := Uses_[R] or U_NEED_EAGER;
  end;

  { a name of the record as a source can spell it: the compiler refuses a string export name that is not well-formed
    UTF-16, and a binding's name holds no lone surrogate either }
  procedure Name(const AName: UnicodeString);
  begin
    if not IsWellFormedUTF16(AName) then Bad('module name that is not well-formed UTF-16');
  end;

  { an import's or an indirect export's import name: a kind, or a name }
  procedure ImportName_(const AName: UnicodeString);
  begin
    if not IsImportKind(AName) then Name(AName);
  end;

  procedure AddExportName(const Name_: UnicodeString);
  begin
    Name(Name_);
    if not NameTableAdd(ExportNames, Name_, 0) then Bad('module export name declared twice');
  end;

var Spec, AType: UnicodeString; Cell, Bit: Integer;
begin
  if A.Info = nil then Exit;
  Info := A.Info;
  { the compiler gives a module at most MODCELL_CONST cells (cell indices below it) }
  if (Info.SlotCount < 0) or (Info.SlotCount > MODCELL_CONST) then Bad('module cell count');
  NameTableInit(Requests, Length(Info.Requests));
  NameTableInit(ImportNames, Length(Info.Imports));
  NameTableInit(LocalCells, Length(Info.LocalExports));
  NameTableInit(ExportNames, Length(Info.LocalExports) + Length(Info.IndirectExports));
  SetLength(Uses_, Length(Info.Requests));
  for I := 0 to High(Info.Requests) do
  begin
    if not ModuleRequestParts(Info.Requests[I], Spec, AType) then Bad('invalid module request');
    if not NameTableAdd(Requests, Info.Requests[I], I) then Bad('module request named twice');
    Location(Info.RequestLines[I], Info.RequestColumns[I], True);
    Uses_[I] := 0;
  end;
  for I := 0 to High(Info.EvalOrder) do
  begin
    N := RequestOf(Info.EvalOrder[I].Req);
    if Info.EvalOrder[I].Eager then Bit := U_EAGER else Bit := U_DEFERRED;
    if Uses_[N] and Bit <> 0 then Bad('module evaluation order names a request twice in one phase');
    Uses_[N] := Uses_[N] or Bit;
  end;
  for I := 0 to High(Info.Imports) do
    with Info.Imports[I] do
    begin
      if Slot <> I then Bad(Format('module import %d in cell %d', [I, Slot]));
      if (ExportName <> '') or (LocalName = '') then Bad('invalid module import');
      Name(LocalName);
      ImportName_(ImportName);
      if not NameTableAdd(ImportNames, LocalName, I) then Bad('module binding imported twice');
      Needs(RequestOf(Request), ImportName);
      Location(SourceLine, SourceColumn, True);
    end;
  NextCell := Length(Info.Imports);
  for I := 0 to High(Info.LocalExports) do
    with Info.LocalExports[I] do
    begin
      if (Request <> '') or (ImportName <> '') or (LocalName = '') or NameTableFind(ImportNames, LocalName, Cell) then
        Bad('invalid local module export');
      Name(LocalName);
      AddExportName(Info.LocalExports[I].ExportName);
      if not NameTableFind(LocalCells, LocalName, Cell) then
      begin
        Cell := NextCell;
        NameTableAdd(LocalCells, LocalName, Cell);
        Inc(NextCell);
      end;
      if Slot <> Cell then Bad(Format('local module export in cell %d, expected %d', [Slot, Cell]));
      Location(SourceLine, SourceColumn, False);
    end;
  for I := 0 to High(Info.IndirectExports) do
    with Info.IndirectExports[I] do
    begin
      if (LocalName <> '') or (Slot <> -1) then Bad('invalid indirect module export');
      ImportName_(ImportName);
      AddExportName(Info.IndirectExports[I].ExportName);
      Needs(RequestOf(Request), ImportName);
      Location(SourceLine, SourceColumn, True);
    end;
  for I := 0 to High(Info.StarExports) do
  begin
    N := RequestOf(Info.StarExports[I]);
    Uses_[N] := Uses_[N] or U_NEED_EAGER;
  end;
  if Info.SlotCount <> NextCell then Bad(Format('module cell count %d, expected %d', [Info.SlotCount, NextCell]));
  for I := 0 to High(Uses_) do
  begin
    if Uses_[I] = 0 then Bad('module request no entry uses');
    if (Uses_[I] and U_NEED_EAGER <> 0) and (Uses_[I] and U_EAGER = 0) then
      Bad('module request missing from the eager evaluation order');
    if (Uses_[I] and U_DEFERRED <> 0) and (Uses_[I] and U_NEED_DEFERRED = 0) then
      Bad('module request deferred without a deferred namespace import');
    if (Uses_[I] and U_NEED_DEFERRED <> 0) and (Uses_[I] and U_DEFERRED = 0) then
      Bad('module request missing from the deferred evaluation order');
  end;
  if not A.Top^.IsGenerator or (A.Top^.IsAsync <> Info.HasTLA) then
    Bad('module function does not match the module''s top-level await');
end;

var
  ScrambleSeed: Int64 = -1;   { GOCCIA_ARTIFACT_SCRAMBLE: -1 not read yet, 0 off }

{ GOCCIA_ARTIFACT_SCRAMBLE=<seed> (a test of the checks, never for real files): before verifying, about one
  instruction in eight of every template gets its A, B or C replaced by another register of the template, so the
  code passes the verifier while registers hold kinds the instructions do not expect }
procedure Scramble(T: PFuncTemplate);
var I, Field, V: Integer; Ins_: QWord; Op: TOp;
  function Rnd(N: Integer): Integer;
  begin
    {$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
    ScrambleSeed := ScrambleSeed * 6364136223846793005 + 1442695040888963407;
    {$POP}
    Result := Integer((QWord(ScrambleSeed) shr 33) mod QWord(N));
  end;
begin
  if T^.MaxRegs > 0 then
    for I := 0 to T^.CodeLen - 1 do
      if Rnd(8) = 0 then
      begin
        Ins_ := T^.Code[I];
        Op := InsOp(Ins_);
        if Op in [opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
          opJNSEq, opJSEq, opJNotArrIdx, opIterNext, opIterUnpack, opAsyncIterReturn, opTry, opTemplateObj] then Continue;
        V := Rnd(T^.MaxRegs);
        Field := Rnd(3);
        case Field of
          0: T^.Code[I] := Ins(Op, V, InsB(Ins_), InsCU(Ins_));
          1: T^.Code[I] := Ins(Op, InsA(Ins_), V, InsCU(Ins_));
        else T^.Code[I] := Ins(Op, InsA(Ins_), InsB(Ins_), V);
        end;
      end;
  for I := 0 to High(T^.Children) do Scramble(T^.Children[I]);
end;

threadvar
  { LoadArtifact's aloKeepSuspensionLiveness, for the verifier }
  KeepLiveness: Boolean;

procedure VerifyArtifact(const A: TGocciaArtifact);
begin
  if ScrambleSeed < 0 then ScrambleSeed := StrToInt64Def(GetEnvironmentVariable('GOCCIA_ARTIFACT_SCRAMBLE'), 0);
  if ScrambleSeed > 0 then
  begin
    { scrambled code is no longer what the compiler proved its liveness for }
    KeepLiveness := False;
    Scramble(A.Top);
  end;
  VerifyModuleInfo(A);
  VerifyHead(A.Top, nil, True);
  VerifyTree(A.Top, True, False);
end;

{$I Goccia.ArtifactVerify.inc}

function CurrentArtifactProfile(Module, ModuleSource: Boolean; out Unrestricted: Boolean): TGocciaCompileProfile;
var Pr: TLangProfile; M: UInt32;
begin
  Pr := ActiveProfile;
  Unrestricted := not Pr.Restricted;
  M := 0;
  if Pr.Restricted then
  begin
    if Pr.Asi then M := M or BYTECODE_COMPAT_ASI;
    if Pr.VarDecl then M := M or BYTECODE_COMPAT_VAR;
    if Pr.FuncDecl then M := M or BYTECODE_COMPAT_FUNCTION;
    if Pr.ForLoop then M := M or BYTECODE_COMPAT_TRADITIONAL_FOR;
    if Pr.WhileLoop then M := M or BYTECODE_COMPAT_WHILE;
    if Pr.LooseEq then M := M or BYTECODE_COMPAT_LOOSE_EQUALITY;
    if Pr.NonStrict then M := M or BYTECODE_COMPAT_NON_STRICT;
    if Pr.ArgumentsObject then M := M or BYTECODE_COMPAT_ARGUMENTS;
    if Pr.Labels then M := M or BYTECODE_COMPAT_LABEL;
    if Pr.ForIn then M := M or BYTECODE_COMPAT_FOR_IN;
    if ModuleSource then M := M or BYTECODE_COMPAT_MODULE_SOURCE;
    Result.PreprocessorMask := BYTECODE_PREPROCESSOR_JSX;
    Result.WarningUnsupportedFeatures := Pr.WarningUnsupported;
    Result.StrictTypes := Pr.StrictTypes;
  end
  else
  begin
    Result.PreprocessorMask := 0;
    Result.WarningUnsupportedFeatures := False;
    Result.StrictTypes := False;
  end;
  Result.CompatibilityMask := M;
  if Module then Result.SourceType := bstModule else Result.SourceType := bstScript;
end;

{ the header through the source path }
procedure ReadHead(var R: TReader; Data: PByte; Size: Int64; out SourcePath: UnicodeString);
var Version: Word; Tag: UnicodeString;
begin
  if (Size < 0) or (Size > GOCCIA_GBC_MAX_FILE_BYTES) then
    Fail(Format('bytecode file exceeds the %d byte limit', [GOCCIA_GBC_MAX_FILE_BYTES]));
  if not LooksLikeArtifact(Data, Size) then Fail('not a GocciaScript bytecode file');
  R := Default(TReader);
  R.P := Data + 4;
  R.Limit := Data + Size;
  Version := R.U16;
  if Version <> GOCCIA_GBC_VERSION then
    Fail(Format('bytecode format version %d is not supported (this engine reads version %d); recompile the ' +
      'source with this GocciaScript', [Version, GOCCIA_GBC_VERSION]));
  Tag := R.Text;
  if Tag <> GOCCIA_GBC_RUNTIME_TAG then Fail('bytecode file for another runtime: ' + string(Tag));
  if R.U64 <> EngineFingerprint then
    Fail('bytecode file compiled by a different build of GocciaScript; recompile the source');
  SourcePath := R.Text;
end;

{ the compile profile after the header }
procedure ReadProfile(var R: TReader; out Profile: TGocciaCompileProfile; out Unrestricted: Boolean);
var B: Byte;
begin
  Profile := Default(TGocciaCompileProfile);
  Profile.CompatibilityMask := UInt32(R.I32);
  Profile.PreprocessorMask := UInt32(R.I32);
  B := R.U8; if B > 1 then Fail('invalid profile flag in bytecode file');
  Profile.StrictTypes := B = 1;
  B := R.U8; if B > 1 then Fail('invalid profile flag in bytecode file');
  Profile.WarningUnsupportedFeatures := B = 1;
  B := R.U8; if B > Ord(High(TGocciaBytecodeSourceType)) then Fail('invalid source type in bytecode file');
  Profile.SourceType := TGocciaBytecodeSourceType(B);
  B := R.U8; if B > 1 then Fail('invalid profile flag in bytecode file');
  Unrestricted := B = 1;
  Profile.Validate;
end;

function ArtifactHeader(Data: PByte; Size: Int64; out Path: UnicodeString; out Profile: TGocciaCompileProfile;
  out Unrestricted: Boolean; var Err: UnicodeString): Boolean;
var R: TReader;
begin
  Path := '';
  Profile := Default(TGocciaCompileProfile);
  Unrestricted := False;
  try
    ReadHead(R, Data, Size, Path);
    ReadProfile(R, Profile, Unrestricted);
    Result := True;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Err := UnicodeString(E.Message);
      Result := False;
    end;
  end;
end;

function ArtifactSourcePath(Data: PByte; Size: Int64; out Path: UnicodeString; var Err: UnicodeString): Boolean;
var R: TReader;
begin
  Path := '';
  try
    ReadHead(R, Data, Size, Path);
    Result := True;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Err := UnicodeString(E.Message);
      Result := False;
    end;
  end;
end;

function LoadArtifact(Data: PByte; Size: Int64; const RuntimeName: UnicodeString; ModuleId: Integer;
  out A: TGocciaArtifact; var Err: UnicodeString; Options: TGocciaArtifactLoadOptions): Boolean;
var R: TReader; St: TLoadState; Held: IInterface; I, Mark: Integer;
begin
  Result := False;
  A := Default(TGocciaArtifact);
  KeepLiveness := aloKeepSuspensionLiveness in Options;
  St := TLoadState.Create;
  Held := St;
  St.Options := Options;
  Mark := TemplateMark;
  try
    ReadHead(R, Data, Size, A.SourcePath);
    ReadProfile(R, A.Profile, A.Unrestricted);
    SetLength(St.Sources, R.Count(4));
    for I := 0 to High(St.Sources) do
      if aloWithoutSource in Options then R.SkipText else St.Sources[I] := R.Text;
    St.SiteCount := R.I32;
    if (St.SiteCount < 0) or (St.SiteCount > $7FFFFF) then Fail('invalid tagged template count in bytecode file');
    { each site is an instruction of the code that follows }
    R.Need(Int64(St.SiteCount) * 8);
    St.SiteBase := ReserveTemplateSites(St.SiteCount);
    if St.SiteBase < 0 then Fail('too many tagged templates');
    St.RuntimeName := RuntimeName;
    St.ModuleId := ModuleId;
    case R.U8 of
      0: A.ScriptImports := R.Text;
      1: A.Info := ReadModuleInfo(R);
    else
      Fail('invalid bytecode file kind');
    end;
    if (A.Info <> nil) <> (A.Profile.SourceType = bstModule) then Fail('bytecode file kind does not match its goal');
    A.Top := ReadTemplate(R, St, 1, I);
    if R.P <> R.Limit then Fail('trailing data in bytecode file');
    VerifyArtifact(A);
    Result := True;
  except
    on E: Exception do
    begin
      KeepLiveness := False;
      if IsEngineFault(E) then raise;
      Err := '';
      FreeAndNil(A.Info);
      A.Top := nil;
      { the templates read before the file failed: nothing refers to them (#3005) }
      FreeTemplatesFrom(Mark);
      { the system had no memory for it, which is no fault of the file: the run ends }
      if E is EOutOfMemory then raise;
      Err := UnicodeString(E.Message);
    end;
  end;
  KeepLiveness := False;
end;

function ReadArtifactBody(T: PFuncTemplate): Boolean;
var Stub: PLazyStub; Head: TFuncTemplate; Mark: Integer;
begin
  Stub := PLazyStub(T^.Lazy);
  if Stub^.Refusal <> '' then Exit(ThrowError('SyntaxError', Stub^.Refusal));
  Result := True;
  Head := T^;
  Mark := TemplateMark;
  KeepLiveness := aloKeepSuspensionLiveness in (Stub^.Bodies as TLoadState).Options;
  try
    try
      ReadStubBody(T, True);
      { it waits for nothing now, which VerifyTree finishes it as; a refusal puts the stub back }
      T^.Lazy := nil;
      VerifyTree(T, False, True);
      Dispose(Stub);
    except
      on E: Exception do
      begin
        { nothing of what was read stays: the function is again the head that waits }
        T^ := Head;
        FreeTemplatesFrom(Mark);
        if IsEngineFault(E) then raise;
        { no memory for it now ends the run, as it does everywhere: a later call may find some }
        if E is EOutOfMemory then raise;
        { the run's limits stopped the reading, or it failed after they were spent: the error is the abort's, as for a
          first call's compile (Goccia.Eval LazyCompileIn) }
        if (E is ECompileStopped) or CompileStopDue(True) then
          Result := ThrowError(AbortErrorName, AbortErrorMessage)
        else if E is EGocciaArtifact then
        begin
          { the bytes do not change: each later call is refused with the same message }
          Stub^.Refusal := UnicodeString(E.Message);
          Result := ThrowError('SyntaxError', Stub^.Refusal);
        end
        else Result := ThrowError('RangeError', UnicodeString(E.Message));
      end;
    end;
  finally
    KeepLiveness := False;
  end;
end;

initialization
  {$I Goccia.Artifact.ThreadState.inc}

end.
