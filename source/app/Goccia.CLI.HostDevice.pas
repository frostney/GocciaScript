unit Goccia.CLI.HostDevice;

{ What a program that runs GocciaRunner.wasm gives the script of a sandbox
  run: functions of its own, as globals and as modules, and in return the
  script's completion value. The host offers the device file
  HOST_DEVICE_PATH (docs/webassembly.md#functions-of-the-host).

  The device answers one request after another: what is written is the
  request, the first read after it performs it, and the answer ends where a
  read gives nothing. Both are UTF-16 text, low byte first. <value> is a form
  of Goccia.ValueCopy, <string> its form of a string.

    h                       what the script gets: "v" when the host wants the
                            completion value, then <string><string> for each
                            function, its module ('' for a global) and its
                            name. A function's number is its place in the list
    c<n>:<ms>:<most>:<value>  calls function n with the array <value>. ms is
                            the time the run has left (0: no limit), most the
                            largest copy the answer may be. The answer is
                            "r<value>" what it returned, "x<value>" what it
                            threw, "p<id>:" a promise, or "l" when the host
                            did not answer in time
    w<ms>:                  waits at most ms for a promise to settle:
                            "r<id>:<value>" or "x<id>:<value>" for one that
                            did
    v<value>                the completion value; no answer
    !<string>               a function the script cannot get, and why; no
                            answer }

{$I Goccia.inc}

interface

uses
  Goccia.Core,
  Goccia.Embed,
  Goccia.Handles,
  Goccia.ValueCopy;

const
  { The device a host offers: a file in a directory it preopens. }
  HOST_DEVICE_PATH = '/.goccia/host';

type
  { A promise that is not settled: the id the host knows it by, and the size
    of what its call may keep there. }
  TPendingCall = record
    Id: Integer;
    Held: Int64;
  end;

  { The promises the host's functions returned are the engine's work: a run
    goes on until they are settled. }
  TGocciaHostDevice = class(TGocciaEmbedderWork)
  private
    FHandle: THandle;
    FEngine: TGocciaEngine;
    FAnswer: UnicodeString;
    FValueWanted: Boolean;
    { The pending promises, an engine array, and their calls in the same
      places. }
    FPromises: TValue;
    FCalls: array of TPendingCall;
    FCount: Integer;
    { What the pending calls hold together. }
    FHeld: Int64;
    { The copy of the arguments that a call is making, whose getters can call
      again, and the size of the ones around it. }
    FCopying: PValueWriter;
    FCopied: Int64;
    function Exchange(const ARequest: UnicodeString;
      out AAnswer: UnicodeString): Boolean;
    procedure Refuse(const AReason: string);
    function NewFunction(const AName: UnicodeString;
      const ANumber: Integer): TGocciaHandle;
    { Whether a call whose copy has ASize may be made: a RangeError is pending
      where it may not. }
    function Fits(const ASize: Int64): Boolean;
    { The arguments, after AArgs[0], as ARequest's array. }
    function CopyArguments(var ARequest: TValueWriter; const AArgs: PValue;
      const AArgCount: Integer): Boolean;
    { Room for one more pending promise. }
    function ReservePromise: Boolean;
    procedure DefineGlobal(const AName: UnicodeString;
      const ANumber: Integer);
    procedure DefineModule(const ASpecifier: UnicodeString;
      const AExports: TGocciaHandle);
    procedure AddPromise(const AId: Integer; const AHeld: Int64;
      out AResult: TValue);
    procedure Settle(const AId: Integer; const AValue: TValue;
      const ARejected: Boolean);
    function Call(const ANumber: Integer; const AArgs: PValue;
      const AArgCount: Integer; out AResult: TValue): Boolean;
  public
    constructor Create(const AHandle: THandle);
    destructor Destroy; override;
    { Gives AEngine, the thread's current one, the host's functions. Raises
      an exception, which the host is told too, for a name it cannot get. }
    procedure Install(const AEngine: TGocciaEngine);
    { The completion value, in Goccia.ValueCopy's form. }
    procedure SendValue(const AText: UnicodeString);
    function HasPending: Boolean; override;
    function Pump(ATimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
    { Known once the engine has the functions. }
    property ValueWanted: Boolean read FValueWanted;
  end;

{ The device at HOST_DEVICE_PATH, or nil when the host offers none. }
function OpenHostDevice: TGocciaHostDevice;

implementation

uses
  Math,
  SysUtils,

  Goccia.Promise,
  Goccia.ThreadState,
  Goccia.VM;

const
  READ_CHUNK = 64 * 1024;
  FIRST_PROMISES = 4;
  NOT_PASSED = 'cannot be passed to a function of the host';
  DEVICE_FAILED = 'the host device failed';
  NOT_ANSWERED = 'the host did not answer';
  TOO_MANY_PENDING =
    'the calls whose promises are pending hold the script''s memory limit';
  { What a pending call costs a host beside its arguments. }
  CALL_COST = 1024;

threadvar
  { thread-owned: only the root run's engine has the device's functions }
  Device: TGocciaHostDevice;

function OpenHostDevice: TGocciaHostDevice;
var
  Handle: THandle;
begin
  Result := nil;
  if not FileExists(HOST_DEVICE_PATH) then
    Exit;
  Handle := FileOpen(HOST_DEVICE_PATH, fmOpenReadWrite);
  if Handle <> THandle(-1) then
    Result := TGocciaHostDevice.Create(Handle);
end;

function HostFunction(AArgs: PValue; AArgc: Integer;
  var ARes: TValue): Boolean;
var
  Number: Integer;
begin
  { read before anything can call another native }
  Number := Integer(NativeData);
  Result := Device.Call(Number, AArgs, AArgc, ARes);
end;

{ TGocciaHostDevice }

constructor TGocciaHostDevice.Create(const AHandle: THandle);
begin
  inherited Create;
  FHandle := AHandle;
  FPromises := VUndefined;
end;

destructor TGocciaHostDevice.Destroy;
begin
  if Device = Self then
    Device := nil;
  FileClose(FHandle);
  inherited Destroy;
end;

{ False when the device failed. It raises nothing: a function of the script's
  is on the stack. }
function TGocciaHostDevice.Exchange(const ARequest: UnicodeString;
  out AAnswer: UnicodeString): Boolean;
var
  Left, Moved, Total: Integer;
  Next: PByte;
begin
  AAnswer := '';
  Next := PByte(PWideChar(ARequest));
  Left := Length(ARequest) * SizeOf(WideChar);
  while Left > 0 do
  begin
    Moved := FileWrite(FHandle, Next^, Left);
    if Moved <= 0 then
      Exit(False);
    Inc(Next, Moved);
    Dec(Left, Moved);
  end;
  Total := 0;
  repeat
    if Length(FAnswer) * SizeOf(WideChar) < Total + READ_CHUNK then
      SetLength(FAnswer, Length(FAnswer) + (Total + READ_CHUNK) div 2);
    Moved := FileRead(FHandle, PByte(PWideChar(FAnswer))[Total], READ_CHUNK);
    if Moved < 0 then
      Exit(False);
    Inc(Total, Moved);
  until Moved = 0;
  AAnswer := Copy(FAnswer, 1, Total div SizeOf(WideChar));
  { not kept for the rest of the run once a long answer was read }
  if Length(FAnswer) > READ_CHUNK then
    FAnswer := '';
  Result := True;
end;

procedure TGocciaHostDevice.Refuse(const AReason: string);
var
  Request: TValueWriter;
  Answer: UnicodeString;
begin
  Request.Start(0);
  Request.PutText('!');
  Request.PutStringText(AReason);
  Exchange(Request.Text, Answer);
  raise Exception.Create(AReason);
end;

function TGocciaHostDevice.NewFunction(const AName: UnicodeString;
  const ANumber: Integer): TGocciaHandle;
begin
  Result := FEngine.Values.FromRaw(NewNativeFunctionData(HostFunction, AName,
    0, UInt32(ANumber)));
end;

procedure TGocciaHostDevice.DefineGlobal(const AName: UnicodeString;
  const ANumber: Integer);
var
  Handle: TGocciaHandle;
begin
  Handle := NewFunction(AName, ANumber);
  try
    FEngine.Values.DefineGlobal(AName, Handle);
  except
    on E: EGocciaValueError do
    begin
      if E.Status <> gvsThrown then
        raise;
      Refuse(Format('functions: the language or the engine has a global "%s". ' +
        'Give the function another name, or offer it in a module', [AName]));
    end;
  end;
  FEngine.Values.Release(Handle);
end;

procedure TGocciaHostDevice.DefineModule(const ASpecifier: UnicodeString;
  const AExports: TGocciaHandle);
begin
  try
    FEngine.DefineModule(ASpecifier, AExports);
  except
    on E: EGocciaValueError do
      Refuse(Format('modules: "%s" cannot name a module: %s',
        [ASpecifier, E.ErrorText]));
  end;
  FEngine.Values.Release(AExports);
end;

procedure TGocciaHostDevice.Install(const AEngine: TGocciaEngine);
var
  Answer, Specifier, Name, OfModule: UnicodeString;
  Reader: TValueReader;
  Exported, Handle: TGocciaHandle;
  Number: Integer;
begin
  Answer := '';
  if not AEngine.PrepareHost(Answer) then
    raise Exception.Create(Answer);
  if not Exchange('h', Answer) then
    raise Exception.Create(DEVICE_FAILED);
  FValueWanted := (Answer <> '') and (Answer[1] = 'v');
  Reader.Start(Answer);
  if FValueWanted then
    Reader.Next;
  if Reader.AtEnd then
    Exit;
  FEngine := AEngine;
  Device := Self;
  AddRoot(@FPromises);
  AEngine.SetHostWork(Self);
  Specifier := '';
  Exported := Default(TGocciaHandle);
  Number := 0;
  while not Reader.AtEnd do
  begin
    OfModule := Reader.GetText;
    Name := Reader.GetText;
    if (Specifier <> '') and (OfModule <> Specifier) then
      DefineModule(Specifier, Exported);
    if OfModule = '' then
      DefineGlobal(Name, Number)
    else
    begin
      if OfModule <> Specifier then
        Exported := AEngine.Values.NewObject;
      Handle := NewFunction(Name, Number);
      AEngine.Values.SetProperty(Exported, Name, Handle);
      AEngine.Values.Release(Handle);
    end;
    Specifier := OfModule;
    Inc(Number);
  end;
  if Specifier <> '' then
    DefineModule(Specifier, Exported);
end;

procedure TGocciaHostDevice.SendValue(const AText: UnicodeString);
var
  Answer: UnicodeString;
begin
  Exchange('v' + AText, Answer);
end;

function TGocciaHostDevice.ReservePromise: Boolean;
begin
  if not IsObject(FPromises) then
    FPromises := MkPtr(NewArray(0, FIRST_PROMISES));
  Result := EnsureElementsCapChecked(ObjOf(FPromises), FCount + 1);
end;

procedure TGocciaHostDevice.AddPromise(const AId: Integer; const AHeld: Int64;
  out AResult: TValue);
begin
  AResult := NewPendingPromise;
  ArrayPush(ObjOf(FPromises), AResult);
  if FCount = Length(FCalls) then
    SetLength(FCalls, FCount * 2 + FIRST_PROMISES);
  FCalls[FCount].Id := AId;
  FCalls[FCount].Held := AHeld;
  Inc(FHeld, AHeld);
  Inc(FCount);
end;

{ The last promise takes the place of the one that is settled. }
procedure TGocciaHostDevice.Settle(const AId: Integer; const AValue: TValue;
  const ARejected: Boolean);
var
  Place: Integer;
  Promise: TValue;
begin
  Place := 0;
  while (Place < FCount) and (FCalls[Place].Id <> AId) do
    Inc(Place);
  if Place = FCount then
    Exit;
  Promise := ObjOf(FPromises)^.Elements^.Data[Place];
  Dec(FHeld, FCalls[Place].Held);
  Dec(FCount);
  FCalls[Place] := FCalls[FCount];
  ValueArrayStore(ObjOf(FPromises)^.Elements, Place,
    ObjOf(FPromises)^.Elements^.Data[FCount]);
  ArraySetLength(ObjOf(FPromises), FCount);
  if ARejected then
    RejectPendingPromise(Promise, AValue)
  else
    ResolvePendingPromise(Promise, AValue);
end;

{ A copy is no larger than the script's memory limit, and neither are the
  arguments of all calls together that are pending or being copied. }
function TGocciaHostDevice.Fits(const ASize: Int64): Boolean;
begin
  Result := (FEngine.MaxMemory <= 0) or
    (FHeld + FCopied + ASize <= FEngine.MaxMemory) or
    ThrowError('RangeError', TOO_MANY_PENDING);
end;

function TGocciaHostDevice.CopyArguments(var ARequest: TValueWriter;
  const AArgs: PValue; const AArgCount: Integer): Boolean;
var
  Around: PValueWriter;
  AroundSize: Int64;
  Base, Index: Integer;
begin
  Around := FCopying;
  AroundSize := 0;
  if Around <> nil then
    AroundSize := Around^.Size;
  Base := TempTop;
  { a getter runs script, which can move what AArgs holds }
  for Index := 1 to AArgCount do
    PushRoot(AArgs[Index]);
  Inc(FCopied, AroundSize);
  FCopying := @ARequest;
  try
    Result := Fits(1);
    if not Result then
      Exit;
    ARequest.Limit(FEngine.MaxMemory - FHeld - FCopied);
    Result := ARequest.PutArrayHead(AArgCount);
    Index := 0;
    while Result and (Index < AArgCount) do
    begin
      Result := ARequest.Put(RootAt(Base + Index));
      Inc(Index);
    end;
    { what a getter called can be pending now }
    Result := Result and Fits(ARequest.Size);
  finally
    FCopying := Around;
    Dec(FCopied, AroundSize);
    PopRoots(TempTop - Base);
  end;
end;

{ ANumber's function with the script's arguments; AArgs[0] is this, which the
  host does not get. }
function TGocciaHostDevice.Call(const ANumber: Integer; const AArgs: PValue;
  const AArgCount: Integer; out AResult: TValue): Boolean;
var
  Request: TValueWriter;
  Reader: TValueReader;
  Answer: UnicodeString;
begin
  AResult := VUndefined;
  Request.Start(0, NOT_PASSED);
  Request.PutText('c' + UnicodeString(IntToStr(ANumber)) + ':' +
    UnicodeString(IntToStr(LimitRemainingMs)) + ':' +
    UnicodeString(IntToStr(FEngine.MaxMemory)) + ':');
  { the host is asked only for what the script can get an answer to }
  if not (PollDeadlineLimits and CopyArguments(Request, AArgs, AArgCount) and
    ReservePromise and PollDeadlineLimits) then
    Exit(False);
  if not Exchange(Request.Text, Answer) then
    Exit(ThrowError('Error', DEVICE_FAILED));
  { the call can have taken the time the run had left }
  if not PollDeadlineLimits then
    Exit(False);
  Reader.Start(Answer);
  case Reader.Next of
    'r':
      Result := Reader.Get(AResult);
    'x':
      begin
        if Reader.Get(AResult) then
          Pending := AResult;
        Result := False;
      end;
    'p':
      begin
        AddPromise(Reader.Count, Request.Size + CALL_COST, AResult);
        Result := True;
      end;
  else
    Result := ThrowError('Error', NOT_ANSWERED);
  end;
end;

function TGocciaHostDevice.HasPending: Boolean;
begin
  Result := FCount > 0;
end;

function TGocciaHostDevice.Pump(ATimeoutMs: Cardinal): Boolean;
var
  Answer: UnicodeString;
  Reader: TValueReader;
  Value: TValue;
  Rejected: Boolean;
  Id: Integer;
begin
  Result := True;
  if not Exchange('w' + UnicodeString(IntToStr(ATimeoutMs)) + ':', Answer) then
    Exit(ThrowError('Error', DEVICE_FAILED));
  if Answer = '' then
    Exit;
  Reader.Start(Answer);
  Rejected := Reader.Next = 'x';
  Id := Reader.Count;
  if not Reader.Get(Value) then
  begin
    { a value the script has no memory for rejects its promise, as it fails a
      call that waits }
    if LimitAbortKind <> 0 then
      Exit(False);
    Value := Pending;
    Pending := VUndefined;
    Rejected := True;
  end;
  Settle(Id, Value, Rejected);
end;

procedure TGocciaHostDevice.Discard;
begin
  FCount := 0;
  FHeld := 0;
  FPromises := VUndefined;
end;

{ Only the test runner takes some of the work back, and it has no device. }
function TGocciaHostDevice.Mark: QWord;
begin
  Result := 0;
end;

procedure TGocciaHostDevice.DiscardFrom(AMark: QWord);
begin
  Discard;
end;

initialization
  {$I Goccia.CLI.HostDevice.ThreadState.inc}

end.
