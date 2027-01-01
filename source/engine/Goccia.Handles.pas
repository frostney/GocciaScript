unit Goccia.Handles;
{ A host's handles on an engine's values (#2053): a TValue is a word the collector may make wrong at any allocation, a
  handle names a place the collector keeps right for as long as the host holds it.

  A handle is a record of three numbers: the engine that gave it, a slot of that engine's table and the turn of the slot
  it was given for. A slot counts its holders and starts a new turn when the last one lets go, so a handle that was
  released is told from the one that has the slot now without reading anything freed; a slot whose turns are used up is
  not given again. The table is in blocks that never move and live as long as the host's reference to the engine's
  IGocciaValues, the engine's end included, so another thread can release a handle: it lowers the count with a
  compare-and-swap, as the engine's thread does, and leaves a slot it emptied on a list that thread takes over.

  A minor collection visits only the slots given a young value since the last one (it moves nothing else), a major one
  every slot. A thread whose engine has no handles pays one look at a threadvar in each collection.

  What a host does with a handle outside an entry (Goccia.Embed's Run and the rest) can run script code all the same, a
  getter say, so it runs in an entry of its own that the engine opens (TValuesOpen), under the engine's limits. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  SysUtils, Goccia.Core, Goccia.EngineSwitch, Goccia.VM;

const
  { the slots of a table's first block (a power of two); each block after it has as many as all before it }
  HANDLE_FIRST_BLOCK_BITS = 8;
  HANDLE_BLOCKS = 31 - HANDLE_FIRST_BLOCK_BITS;

type
  { a counted hold on one value of one engine. Copying the record is not a second hold (IGocciaValues.Retain is).
    Default(TGocciaHandle) is no handle: releasing it does nothing, and every other use of it is refused }
  TGocciaHandle = record
  private
    FEngine: Int64;
    FSlot, FTurn: UInt32;
  public
    { whether it was ever given; not whether it is still held }
    function IsSet: Boolean;
    { the engine that gave it (TGocciaValues.Number), 0 when it is not set }
    property EngineNumber: Int64 read FEngine;
  end;

  { a scope (IGocciaValues.OpenScope) }
  TGocciaHandleScope = record
  private
    FEngine, FSerial: Int64;
    FIndex: Integer;
  end;

  { why a use of a handle failed (EGocciaValueError.Status). The numbers are fixed: new ones go to the end of their
    group, and a caller treats one it does not know as a failure }
  TGocciaValueStatus = (
    { what the host asked is refused. Script may have run before it was found out: a call that made one handle too many
      had its effects }
    gvsWrongThread = 1,          { not the engine's thread }
    gvsEngineEnded = 2,          { the engine was freed }
    gvsReleased = 3,             { the handle's last hold was released, or the scope was closed }
    gvsOtherEngine = 4,          { the handle or scope is another engine's }
    gvsUnset = 5,                { no handle: Default(TGocciaHandle) }
    gvsRefused = 6,              { the engine cannot do it, or not now (the message says why) }
    gvsTooMany = 7,              { no room for another handle or function }
    { what ended the script. A host's function that lets the exception pass throws it on }
    gvsThrown = 16,              { an exception of the script: Thrown has the value }
    gvsTimeout = 17, gvsInstructionLimit = 18, gvsMemoryLimit = 19,   { a spent limit }
    gvsStopped = 20);            { the host's stop request, an audit that failed, or a sandbox's limit (SandboxLimit) }

  { the language's types, a function apart from the other objects as typeof has it }
  TGocciaValueType = (gvtUndefined, gvtNull, gvtBoolean, gvtNumber, gvtString, gvtSymbol, gvtBigInt, gvtObject,
    gvtFunction);

  IGocciaValues = interface;

  EGocciaValueError = class(Exception)
  private
    FStatus: TGocciaValueStatus;
    FValues: IGocciaValues;
    FThrown: TGocciaHandle;
    FErrorName, FErrorText, FStack, FFileName, FErrorFeature: UnicodeString;
    FLine, FColumn: Integer;
    FSandboxLimit: Boolean;
    { AOther's failure in place of its own }
    procedure Become(AOther: EGocciaValueError);
  public
    destructor Destroy; override;
    { Thrown's hold, which is the caller's from here on }
    function TakeThrown: TGocciaHandle;
    property Status: TGocciaValueStatus read FStatus;
    { gvsStopped at a limit of the sandbox's, as TGocciaRunResult.SandboxLimit says }
    property SandboxLimit: Boolean read FSandboxLimit;
    { gvsThrown: the value. The exception holds it: Retain it to keep it longer }
    property Thrown: TGocciaHandle read FThrown;
    { the thrown error's name and message (Message is both, in the system's code page), its stack and where it was made,
      read without running script code. For another value and a mistake of the host's, ErrorText alone }
    property ErrorName: UnicodeString read FErrorName;
    property ErrorText: UnicodeString read FErrorText;
    property Stack: UnicodeString read FStack;
    property FileName: UnicodeString read FFileName;
    property Line: Integer read FLine;
    property Column: Integer read FColumn;
    { as TGocciaRunResult.ErrorFeature }
    property ErrorFeature: UnicodeString read FErrorFeature;
  end;

  { a host's function (NewFunction). This and Args belong to a scope that closes when it returns, as every handle it
    takes and does not Retain; Res starts unset, which is undefined. It throws with AValues.Throw or ThrowError, and an
    EGocciaValueError of the script's that it does not catch throws on. Any other exception ends the script as a stop
    does, and is raised from the host's own call that ran it }
  TGocciaHostFunction = procedure(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
    const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
  { told once that no call will use AData again. It frees what is the host's: of the engine it may only release
    handles (anything else is gvsRefused), and it must not raise }
  TGocciaCleanUp = procedure(AData: Pointer);

  { what became of a promise }
  TGocciaPromiseState = (gpsPending, gpsFulfilled, gpsRejected);

  { an engine's values as handles (TGocciaEngine.Values). Every routine but Release is for the engine's thread and
    raises EGocciaValueError. One that gives a handle gives it with one hold, which belongs to the innermost open scope
    and without one to the caller. The interface may be kept after the engine is freed; its handles are gone then }
  IGocciaValues = interface
    ['{6E0B4B0C-7C6B-4C55-9D3B-5B1B2F3A8E61}']
    { ---- holding ---- }
    { one more hold, released as the first is }
    procedure Retain(const AHandle: TGocciaHandle);
    { one hold less; the last one lets the value go. From any thread: the engine's thread then frees the slot. Nothing
      happens for an unset handle or once the engine is freed; a handle with no hold left is gvsReleased, on whichever
      thread }
    procedure Release(const AHandle: TGocciaHandle);
    function OpenScope: TGocciaHandleScope;
    { releases what was taken since the scope opened, and closes the scopes opened in it that are still open }
    procedure CloseScope(const AScope: TGocciaHandleScope); overload;
    { the same, but AKeep stays: the hold goes to the scope around this one, and without one to the caller }
    procedure CloseScope(const AScope: TGocciaHandleScope; const AKeep: TGocciaHandle); overload;
    { how many handles are held now }
    function HeldCount: Int64;
    { ---- making ---- }
    function Undefined: TGocciaHandle;
    function Null: TGocciaHandle;
    function GlobalObject: TGocciaHandle;
    function NewBoolean(AValue: Boolean): TGocciaHandle;
    function NewNumber(const AValue: Double): TGocciaHandle;
    function NewString(const AText: UnicodeString): TGocciaHandle;
    function NewBigInt(AValue: Int64): TGocciaHandle; overload;
    { StringToBigInt of AText (decimal, or 0x, 0o and 0b); a SyntaxError when it is none }
    function NewBigInt(const AText: UnicodeString): TGocciaHandle; overload;
    function NewObject: TGocciaHandle;
    function NewArray(const AItems: array of TGocciaHandle): TGocciaHandle;
    { a Uint8Array with a copy of ABytes }
    function NewBytes(const ABytes: TBytes): TGocciaHandle;
    { an error object: AName is Error, TypeError, RangeError, SyntaxError, ReferenceError, URIError or EvalError }
    function NewError(const AName, AMessage: UnicodeString): TGocciaHandle;
    { JSON.parse of AText }
    function ParseJSON(const AText: UnicodeString): TGocciaHandle;
    { a pending promise, and the settler that the host settles it with later (SettlePromise). While a handle holds the
      settler and the promise is not settled, the engine has work left (TGocciaRunResult.HasPending) }
    function NewPromise(out ASettler: TGocciaHandle): TGocciaHandle;
    { a function that calls AFunction with AData. ACleanUp (nil: none) is called once with AData, on the engine's thread
      and never inside a collection: some time after the script and the host have let the function go, and at the latest
      when the engine is freed. When NewFunction itself fails, AData stays the caller's }
    function NewFunction(const AName: UnicodeString; ALength: Integer; AFunction: TGocciaHostFunction;
      AData: Pointer = nil; ACleanUp: TGocciaCleanUp = nil): TGocciaHandle;
    { ---- type tests ---- }
    function TypeOf(const AHandle: TGocciaHandle): TGocciaValueType;
    { Array.isArray }
    function IsArray(const AHandle: TGocciaHandle): Boolean;
    { an object the Error constructors, a class derived from one, or the engine made }
    function IsError(const AHandle: TGocciaHandle): Boolean;
    { an ArrayBuffer, a SharedArrayBuffer, a typed array or a DataView: what ToBytes reads }
    function IsBytes(const AHandle: TGocciaHandle): Boolean;
    function IsPromise(const AHandle: TGocciaHandle): Boolean;
    { AHandle instanceof AConstructor }
    function IsInstanceOf(const AHandle, AConstructor: TGocciaHandle): Boolean;
    { === }
    function StrictEquals(const ALeft, ARight: TGocciaHandle): Boolean;
    { ---- converting, by the language's rules: an object's Symbol.toPrimitive, valueOf and toString run ---- }
    function ToBoolean(const AHandle: TGocciaHandle): Boolean;
    function ToNumber(const AHandle: TGocciaHandle): Double;
    { ToString; a Symbol is a TypeError }
    function ToText(const AHandle: TGocciaHandle): UnicodeString;
    { ToBigInt in decimal, and its low 64 bits as BigInt.asIntN(64) has them }
    function ToBigIntText(const AHandle: TGocciaHandle): UnicodeString;
    function ToBigInt64(const AHandle: TGocciaHandle): Int64;
    { a copy of the bytes of what IsBytes names; a TypeError for anything else, or a view its buffer no longer covers }
    function ToBytes(const AHandle: TGocciaHandle): TBytes;
    { JSON.stringify; '' for what JSON leaves out (undefined, a function, a Symbol) }
    function ToJSON(const AHandle: TGocciaHandle): UnicodeString;
    { ---- properties ---- }
    function GetProperty(const AObject: TGocciaHandle; const AName: UnicodeString): TGocciaHandle; overload;
    function GetProperty(const AObject, AKey: TGocciaHandle): TGocciaHandle; overload;
    function GetElement(const AObject: TGocciaHandle; AIndex: UInt32): TGocciaHandle;
    { an assignment in strict code: a TypeError when the object refuses it }
    procedure SetProperty(const AObject: TGocciaHandle; const AName: UnicodeString; const AValue: TGocciaHandle); overload;
    procedure SetProperty(const AObject, AKey, AValue: TGocciaHandle); overload;
    procedure SetElement(const AObject: TGocciaHandle; AIndex: UInt32; const AValue: TGocciaHandle);
    { AName in AObject }
    function HasProperty(const AObject: TGocciaHandle; const AName: UnicodeString): Boolean; overload;
    function HasProperty(const AObject, AKey: TGocciaHandle): Boolean; overload;
    { Reflect.deleteProperty: False when the property stays }
    function DeleteProperty(const AObject: TGocciaHandle; const AName: UnicodeString): Boolean; overload;
    function DeleteProperty(const AObject, AKey: TGocciaHandle): Boolean; overload;
    { Object.keys, as an array }
    function Keys(const AObject: TGocciaHandle): TGocciaHandle;
    { an array's length, or any object's as Array.prototype's methods read it }
    function LengthOf(const AObject: TGocciaHandle): Int64;
    { ---- calling ---- }
    function Call(const AFunction, AThis: TGocciaHandle; const AArgs: array of TGocciaHandle): TGocciaHandle;
    { new AConstructor(...AArgs) }
    function Construct(const AConstructor: TGocciaHandle; const AArgs: array of TGocciaHandle): TGocciaHandle;
    { throws from a host's function or OnConsole: raises gvsThrown with AValue, or with a new error (NewError) }
    procedure Throw(const AValue: TGocciaHandle);
    procedure ThrowError(const AName, AMessage: UnicodeString);
    { ---- promises ---- }
    { resolves the promise of ASettler with AValue, or rejects it. Nothing for one that is settled, or that a limit or a
      stop request dropped with the rest of the engine's work }
    procedure SettlePromise(const ASettler, AValue: TGocciaHandle; AReject: Boolean);
    { what became of APromise, and what it was fulfilled or rejected with (unset while it is pending). The host has a
      rejection then: it is no longer one that nobody handled }
    function PromiseResult(const APromise: TGocciaHandle; out AState: TGocciaPromiseState): TGocciaHandle;
    { ---- pointers of the host's ---- }
    { ties APointer to the object AObject, which has one pointer for each ATag (an address of the host's, never read):
      another one takes its place, and nil takes it away. ACleanUp (nil: none) is called once with APointer: here, when
      it is replaced, and otherwise as a function's is, once the object is gone. When Attach fails, APointer stays the
      caller's }
    procedure Attach(const AObject: TGocciaHandle; ATag, APointer: Pointer; ACleanUp: TGocciaCleanUp = nil);
    { the pointer of AObject for ATag, nil without one }
    function Attached(const AObject: TGocciaHandle; ATag: Pointer): Pointer;
    { AValue as a global constant of every script and module compiled from now on; a TypeError for a name that a
      built-in or a script has }
    procedure DefineGlobal(const AName: UnicodeString; const AValue: TGocciaHandle);
    { ---- raw values, for code that also uses the engine's own routines: refused while another engine is current ---- }
    function FromRaw(AValue: TValue): TGocciaHandle;
    { right until the next allocation: root it as any TValue }
    function ToRaw(const AHandle: TGocciaHandle): TValue;
  end;

  { the engine's part (Goccia.Embed). Open: an entry for work with handles that comes from outside one, True when it
    opened one, False inside an entry; ARunsScript False for work that only allocates. It raises EGocciaValueError
    (ValueError) when the engine cannot take it. Close ends an entry Open opened: AReturned False when an exception of
    the host's is leaving it. Its result is the limit or stop request that it met itself (ScriptError), nil without
    one }
  TValuesOpen = function(ARunsScript: Boolean): Boolean of object;
  TValuesClose = function(ARunsScript, AReturned: Boolean): EGocciaValueError of object;

  TGocciaValues = class;

  { one use of the table from the host: what it opened and has to undo }
  TValuesUse = record
    { Switched: the use made its engine current }
    Switched: Boolean;
    Engine: TEngineUse;
    Base: Integer;
    { Nested: script run inside an entry. Kept is what ran before it, for an exception of the host's that a caller
      further out catches: the entry goes on without the calls it left }
    Opened, Nested, RunsScript, Returned: Boolean;
    Kept: TActivation;
    { a handle given that the caller has not got yet }
    Given: TGocciaHandle;
    { the exception on its way to the caller }
    Error: EGocciaValueError;
  end;

  THandleList = array[0..MaxInt div SizeOf(TGocciaHandle) - 1] of TGocciaHandle;
  PHandleList = ^THandleList;

  PHandleSlot = ^THandleSlot;
  THandleSlot = record
    { the holds and the turn, changed together (State) }
    case Integer of
      0: (Count, Turn: UInt32; Value: TValue; { the free list's or the released list's next slot, its index + 1 }
          Next: UInt32; { on the list of slots a minor collection visits } Young: LongBool);
      1: (State: Int64);
  end;

  { a pointer of the host's that goes with an object: a function's data, or one that Attach tied }
  THostFunctionRow = record
    Code: TGocciaHostFunction;
    Data, Tag: Pointer;
    CleanUp: TGocciaCleanUp;
    { the object, not a root: nil while it is made and once a collection found it dead }
    Cell: Pointer;
    { hfFree: Next is the free list's next row, its index + 1; hfDue: the list of rows to clean up; hfTied: the rows of
      its place in FTied }
    State: (hfFree, hfMaking, hfLive, hfTied, hfDue);
    Next: Integer;
  end;

  { a stretch of the host's code that the engine calls: the handles it takes are held until it returns }
  THostCode = record
  private
    FScope, FFloor: Integer;
  end;

  TGocciaValues = class(TInterfacedObject, IGocciaValues)
  private
    FNumber: Int64;
    FThread: TThreadID;
    FEnded: LongInt;
    { the engine's, gone with it: not looked at once FEnded }
    FState: TEngineState;
    FOpen: TValuesOpen;
    FClose: TValuesClose;
    FBlocks: array[0..HANDLE_BLOCKS - 1] of PHandleSlot;
    { the slots made; a slot below it has its block }
    FSlotCount: LongInt;
    { the slot that Holds found last }
    FFoundAt: Integer;
    FFree: UInt32;
    { the slots other threads emptied (index + 1), and those of them this thread has taken over to use again, one as
      each is needed: however many there are, taking a handle touches one }
    FReleased: LongInt;
    FTaken: UInt32;
    FHeld: Int64;
    FYoung: array of UInt32;
    FYoungCount: Integer;
    { what the open scopes hold, and where each starts }
    FScoped: array of record Slot, Turn: UInt32; end;
    FScopedCount: Integer;
    FScopes: array of record Start: Integer; Serial: Int64; end;
    FScopeCount: Integer;
    FScopeSerial: Int64;
    { the scopes below it belong to what is around the host's function that runs, its own scope included }
    FScopeFloor: Integer;
    FFunctions: array of THostFunctionRow;
    FFunctionCount: Integer;
    FFreeFunction, FDueFunction: Integer;
    FYoungFunctions: array of Integer;
    FYoungFunctionCount: Integer;
    { the hfTied rows by object and tag: the first row of each place, its index + 1 (the length is a power of two) }
    FTied: array of Integer;
    FTiedCount: Integer;
    { the handles given of settlers, for as long as the settler's promise may be open: those that no longer count go when
      they are looked at }
    FSettlers: array of record Slot, Turn: UInt32; end;
    FSettlerCount: Integer;
    { whether NewPromise made one }
    FHasSettlers: Boolean;
    FCleaning: Boolean;
    function SlotAt(AIndex: UInt32): PHandleSlot; inline;
    function NewSlot: UInt32;
    procedure FreeSlot(AIndex: UInt32; ASlot: PHandleSlot);
    procedure TakeOver;
    procedure FreeReleased;
    function TryLower(ASlot: PHandleSlot; ATurn: UInt32; out ALast: Boolean): Boolean;
    procedure CheckUsable; inline;
    procedure RefuseUse;
    procedure NeedCurrent;
    procedure RefuseHandle(const AHandle: TGocciaHandle);
    function HeldSlot(const AHandle: TGocciaHandle): PHandleSlot;
    function ValueOf(const AHandle: TGocciaHandle): TValue; inline;
    function Take(AValue: TValue): TGocciaHandle;
    procedure GrowScoped;
    procedure AddToScope(const AHandle: TGocciaHandle);
    function ScopeIndex(const AScope: TGocciaHandleScope): Integer;
    procedure CloseTo(AIndex: Integer);
    procedure BeginUse(out AUse: TValuesUse; ARunsScript: Boolean);
    procedure EndUse(var AUse: TValuesUse);
    procedure BeginOther(out AUse: TValuesUse; ARunsScript: Boolean);
    procedure StartUse(out AUse: TValuesUse; ARunsScript: Boolean);
    procedure FinishUse(var AUse: TValuesUse);
    function Give(var AUse: TValuesUse; AOk: Boolean; AValue: TValue): TGocciaHandle;
    procedure Need(var AUse: TValuesUse; AOk: Boolean);
    function PushKey(const AName: UnicodeString): Boolean;
    procedure NeedRoom(var AUse: TValuesUse; const AText: UnicodeString; ACopies: Integer);
    procedure RunHostFunction(ARow: Integer; AArgs: PValue; AArgc: Integer; var ARes: TValue);
    procedure PushArgs(const AArgs: array of TGocciaHandle);
    function GetKeyed(const AObject: TGocciaHandle; AByName: Boolean; const AName: UnicodeString;
      const AKey: TGocciaHandle): TGocciaHandle;
    procedure SetKeyed(const AObject: TGocciaHandle; AByName: Boolean; const AName: UnicodeString;
      const AKey, AValue: TGocciaHandle);
    function AskKeyed(ADelete: Boolean; const AObject: TGocciaHandle; AByName: Boolean; const AName: UnicodeString;
      const AKey: TGocciaHandle): Boolean;
    procedure NeedSettlerRow;
    procedure ForgetSettlers;
    function TiedPlace(ACell, ATag: Pointer): Integer;
    function FindTied(ACell, ATag: Pointer): Integer;
    procedure Tie(ARow: Integer);
    procedure Untie(ARow: Integer; ACell: Pointer);
    procedure GrowTied;
    procedure MakeDue(ARow: Integer);
    procedure NeedYoungRow;
    function AddFunctionRow: Integer;
    procedure FreeFunctionRow(ARow: Integer);
    procedure SweepFunctions;
    procedure RunCleanUps;
    function CallFunction(ARow: Integer; AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
    procedure Visit;
  public
    constructor Create(AState: TEngineState; AOpen: TValuesOpen; AClose: TValuesClose);
    destructor Destroy; override;
    { the engine ends: every handle and scope is gone, and each function's clean-up that has not run runs now. On the
      engine's thread, before its heap goes }
    procedure EndEngine;
    { runs the clean-ups that collections since the last use made due (the engine calls it as an entry ends) }
    procedure RunDueCleanUps;
    { the host's code runs between the two (a sink, an event of the engine's) }
    procedure BeginHostCode(out ACode: THostCode);
    procedure EndHostCode(const ACode: THostCode);
    { calls ACleanUp with AData as the engine calls a function's: it may only release handles meanwhile }
    procedure CleanUpNow(AData: Pointer; ACleanUp: TGocciaCleanUp);
    { whether a promise of NewPromise is open and the host can still settle it }
    function PromisesOpen: Boolean;
    { those promises stay pending for good: the run they belong to was dropped }
    procedure DropPromises;
    { Call for the shared library. AWanted False: the host drops the result, so it gets no handle, and is told inside the
      call of a promise that is rejected (Holds) }
    function CallFor(AWanted: Boolean; const AFunction, AThis: TGocciaHandle;
      const AArgs: array of TGocciaHandle): TGocciaHandle;
    { a clean-up is running: the engine takes no entry }
    property Cleaning: Boolean read FCleaning;
    { the engine's number in every handle and scope it gives: no other engine of the process has or gets it }
    property Number: Int64 read FNumber;
    { Goccia.Promise THostHolds: whether a handle holds the promise AValue; APlace is the handle's slot }
    function Holds(AValue: TValue; var APlace: Int32): Boolean;
    { lets go of a result that the host never got, because a limit or a stop request ended the entry that gave it. A
      rejection goes with the entry's other work then, unless the host holds the promise by another handle }
    procedure DropGiven(const AHandle: TGocciaHandle);
    { Release for the shared library, whose callers' threads are not all Free Pascal's: False when AHandle, which is this
      engine's, has no hold left. It raises nothing and touches no thread variable, so that a thread that only lets go
      of values keeps nothing of the library's. AHere: the calling thread is the engine's }
    function TryRelease(const AHandle: TGocciaHandle; AHere: Boolean): Boolean;
    { a scope as one number, and the open scope of a number; one that is closed or another engine's is gvsReleased }
    function ScopeNumber(const AScope: TGocciaHandleScope): UInt64;
    function ScopeOf(ANumber: UInt64): TGocciaHandleScope;
    { a hold on AValue that no scope has (a run's result) }
    function TakeUnscoped(AValue: TValue): TGocciaHandle;
    { the exception for Pending, which it takes: what a script threw, or the limit that ended it }
    function ScriptError: EGocciaValueError;
    { TGocciaEngine.ChargeHostMemory for the shared library: past the limit it raises the RangeError that a script gets.
      The script need not get it, so the refusal does not count toward the run's end yet (ADR 0210): ARefusal is for
      Goccia.VM's CountHostRefusal when it does }
    procedure ChargeHostMemory(ABytes: Int64; out ARefusal: THeapRefusal);

    procedure Retain(const AHandle: TGocciaHandle);
    procedure Release(const AHandle: TGocciaHandle);
    function OpenScope: TGocciaHandleScope;
    procedure CloseScope(const AScope: TGocciaHandleScope); overload;
    procedure CloseScope(const AScope: TGocciaHandleScope; const AKeep: TGocciaHandle); overload;
    function HeldCount: Int64;
    function Undefined: TGocciaHandle;
    function Null: TGocciaHandle;
    function GlobalObject: TGocciaHandle;
    function NewBoolean(AValue: Boolean): TGocciaHandle;
    function NewNumber(const AValue: Double): TGocciaHandle;
    function NewString(const AText: UnicodeString): TGocciaHandle;
    function NewBigInt(AValue: Int64): TGocciaHandle; overload;
    function NewBigInt(const AText: UnicodeString): TGocciaHandle; overload;
    function NewObject: TGocciaHandle;
    function NewArray(const AItems: array of TGocciaHandle): TGocciaHandle;
    function NewBytes(const ABytes: TBytes): TGocciaHandle;
    function NewError(const AName, AMessage: UnicodeString): TGocciaHandle;
    function ParseJSON(const AText: UnicodeString): TGocciaHandle;
    function NewPromise(out ASettler: TGocciaHandle): TGocciaHandle;
    function NewFunction(const AName: UnicodeString; ALength: Integer; AFunction: TGocciaHostFunction;
      AData: Pointer = nil; ACleanUp: TGocciaCleanUp = nil): TGocciaHandle;
    function TypeOf(const AHandle: TGocciaHandle): TGocciaValueType;
    function IsArray(const AHandle: TGocciaHandle): Boolean;
    function IsError(const AHandle: TGocciaHandle): Boolean;
    function IsBytes(const AHandle: TGocciaHandle): Boolean;
    function IsPromise(const AHandle: TGocciaHandle): Boolean;
    function IsInstanceOf(const AHandle, AConstructor: TGocciaHandle): Boolean;
    function StrictEquals(const ALeft, ARight: TGocciaHandle): Boolean;
    function ToBoolean(const AHandle: TGocciaHandle): Boolean;
    function ToNumber(const AHandle: TGocciaHandle): Double;
    function ToText(const AHandle: TGocciaHandle): UnicodeString;
    function ToBigIntText(const AHandle: TGocciaHandle): UnicodeString;
    function ToBigInt64(const AHandle: TGocciaHandle): Int64;
    function ToBytes(const AHandle: TGocciaHandle): TBytes;
    function ToJSON(const AHandle: TGocciaHandle): UnicodeString;
    function GetProperty(const AObject: TGocciaHandle; const AName: UnicodeString): TGocciaHandle; overload;
    function GetProperty(const AObject, AKey: TGocciaHandle): TGocciaHandle; overload;
    function GetElement(const AObject: TGocciaHandle; AIndex: UInt32): TGocciaHandle;
    procedure SetProperty(const AObject: TGocciaHandle; const AName: UnicodeString; const AValue: TGocciaHandle); overload;
    procedure SetProperty(const AObject, AKey, AValue: TGocciaHandle); overload;
    procedure SetElement(const AObject: TGocciaHandle; AIndex: UInt32; const AValue: TGocciaHandle);
    function HasProperty(const AObject: TGocciaHandle; const AName: UnicodeString): Boolean; overload;
    function HasProperty(const AObject, AKey: TGocciaHandle): Boolean; overload;
    function DeleteProperty(const AObject: TGocciaHandle; const AName: UnicodeString): Boolean; overload;
    function DeleteProperty(const AObject, AKey: TGocciaHandle): Boolean; overload;
    function Keys(const AObject: TGocciaHandle): TGocciaHandle;
    function LengthOf(const AObject: TGocciaHandle): Int64;
    function Call(const AFunction, AThis: TGocciaHandle; const AArgs: array of TGocciaHandle): TGocciaHandle;
    function Construct(const AConstructor: TGocciaHandle; const AArgs: array of TGocciaHandle): TGocciaHandle;
    procedure Throw(const AValue: TGocciaHandle);
    procedure ThrowError(const AName, AMessage: UnicodeString);
    procedure SettlePromise(const ASettler, AValue: TGocciaHandle; AReject: Boolean);
    function PromiseResult(const APromise: TGocciaHandle; out AState: TGocciaPromiseState): TGocciaHandle;
    procedure Attach(const AObject: TGocciaHandle; ATag, APointer: Pointer; ACleanUp: TGocciaCleanUp = nil);
    function Attached(const AObject: TGocciaHandle; ATag: Pointer): Pointer;
    procedure DefineGlobal(const AName: UnicodeString; const AValue: TGocciaHandle);
    function FromRaw(AValue: TValue): TGocciaHandle;
    function ToRaw(const AHandle: TGocciaHandle): TValue;
  end;

{ an EGocciaValueError of the engine's, with a message and no thrown value }
function ValueError(AStatus: TGocciaValueStatus; const AMessage: UnicodeString): EGocciaValueError;
{ the one for a spent limit or a stop request, with its error's name and text }
function LimitError(AStatus: TGocciaValueStatus; const AName, AText: UnicodeString; ASandboxLimit: Boolean): EGocciaValueError;
{ what a use of a handle raised and the host's code let out, to the script of this thread's engine. False }
function ThrowValueError(AError: EGocciaValueError): Boolean;
{ TGocciaValues.PromisesOpen of this thread's engine, False when it has no handles }
function HostPromisesOpen: Boolean;

implementation

uses
  Math, Goccia.BigIntV, Goccia.JSON, Goccia.Modules, Goccia.ObjModel, Goccia.Promise, Goccia.Thrown, Goccia.Typed,
  Goccia.TypedArrays, Goccia.EngineFault, {$IFDEF GOCCIA_FAULT_INJECTION}Goccia.FaultInjection, {$ENDIF}Goccia.ThreadState;

const
  { by AbortKind }
  ABORT_STATUS: array[1..4] of TGocciaValueStatus = (gvsTimeout, gvsInstructionLimit, gvsMemoryLimit, gvsStopped);
  ERROR_NAMES: array[0..6] of UnicodeString = ('Error', 'TypeError', 'RangeError', 'SyntaxError', 'ReferenceError',
    'URIError', 'EvalError');
  FIRST_BLOCK = 1 shl HANDLE_FIRST_BLOCK_BITS;
  { a call's arguments held without a list of their own }
  FEW_ARGS = 8;
  { the most values a call or an array is given at once, so that the root stack keeps room for the engine }
  MAX_VALUES = TEMP_ROOTS_MAX div 2;

threadvar
  { the table of this thread's engine, for the collector and a native function: nil without one }
  EngineValues: TGocciaValues;

var
  { the engines given a table so far }
  EngineNumbers: Int64 = 0;

function IsSettler(V: TValue): Boolean; forward;

function ValuesNow: TGocciaValues; noinline;
begin
  Result := EngineValues;
end;

function ValueError(AStatus: TGocciaValueStatus; const AMessage: UnicodeString): EGocciaValueError;
begin
  Result := EGocciaValueError.Create(string(AMessage));
  Result.FStatus := AStatus;
  Result.FErrorText := AMessage;
end;

function LimitError(AStatus: TGocciaValueStatus; const AName, AText: UnicodeString; ASandboxLimit: Boolean): EGocciaValueError;
begin
  Result := ValueError(AStatus, AName + ': ' + AText);
  Result.FSandboxLimit := ASandboxLimit;
  Result.FErrorName := AName;
  Result.FErrorText := AText;
end;

procedure EGocciaValueError.Become(AOther: EGocciaValueError);
var Mine: TGocciaHandle; Values: IGocciaValues;
begin
  Message := AOther.Message;
  FStatus := AOther.FStatus;
  FErrorName := AOther.FErrorName;
  FErrorText := AOther.FErrorText;
  FStack := AOther.FStack;
  FFileName := AOther.FFileName;
  FErrorFeature := AOther.FErrorFeature;
  FLine := AOther.FLine;
  FColumn := AOther.FColumn;
  FSandboxLimit := AOther.FSandboxLimit;
  Mine := FThrown;
  FThrown := AOther.FThrown;
  AOther.FThrown := Mine;
  Values := FValues;
  FValues := AOther.FValues;
  AOther.FValues := Values;
end;

destructor EGocciaValueError.Destroy;
begin
  if FValues <> nil then FValues.Release(FThrown);
  inherited Destroy;
end;

function EGocciaValueError.TakeThrown: TGocciaHandle;
begin
  Result := FThrown;
  FThrown := Default(TGocciaHandle);
end;

function TGocciaHandle.IsSet: Boolean;
begin
  Result := FEngine <> 0;
end;

{ ---- the table ---- }

constructor TGocciaValues.Create(AState: TEngineState; AOpen: TValuesOpen; AClose: TValuesClose);
begin
  inherited Create;
  FNumber := InterLockedExchangeAdd64(EngineNumbers, 1) + 1;
  FThread := GetCurrentThreadId;
  FState := AState;
  FOpen := AOpen;
  FClose := AClose;
  EngineValues := Self;
end;

destructor TGocciaValues.Destroy;
var I: Integer;
begin
  for I := 0 to High(FBlocks) do
    if FBlocks[I] <> nil then FreeMem(FBlocks[I]);
  inherited Destroy;
end;

{ block B starts at slot FIRST_BLOCK shl B - FIRST_BLOCK and has FIRST_BLOCK shl B }
function TGocciaValues.SlotAt(AIndex: UInt32): PHandleSlot; inline;
var N: UInt32; B: Integer;
begin
  N := AIndex + FIRST_BLOCK;
  B := Integer(BsrDWord(N)) - HANDLE_FIRST_BLOCK_BITS;
  Result := FBlocks[B] + (N - (UInt32(FIRST_BLOCK) shl B));
end;

function TGocciaValues.NewSlot: UInt32;
var N: UInt32; B: Integer; Bytes: PtrUInt;
begin
  Result := FSlotCount;
  N := Result + FIRST_BLOCK;
  B := Integer(BsrDWord(N)) - HANDLE_FIRST_BLOCK_BITS;
  if B >= HANDLE_BLOCKS then raise ValueError(gvsTooMany, 'No room for another handle: ' + IntToStr(FHeld) + ' are held');
  if FBlocks[B] = nil then
  begin
    Bytes := (PtrUInt(FIRST_BLOCK) shl B) * SizeOf(THandleSlot);
    FBlocks[B] := AllocMem(Bytes);
  end;
  { another thread looks at a slot below the count only }
  InterLockedIncrement(FSlotCount);
end;

{ one hold less on the turn ATurn: False when it has none left. ALast: it was the last, and the slot's next turn began }
function TGocciaValues.TryLower(ASlot: PHandleSlot; ATurn: UInt32; out ALast: Boolean): Boolean;
var Was, Next: Int64;
begin
  ALast := False;
  Was := InterlockedCompareExchange64(ASlot^.State, 0, 0);
  while True do
  begin
    if (UInt32(QWord(Was) shr 32) <> ATurn) or (UInt32(Was) = 0) then Exit(False);
    ALast := UInt32(Was) = 1;
    if ALast then Next := Int64(QWord(UInt32(ATurn + 1)) shl 32) else Next := Was - 1;
    Next := InterlockedCompareExchange64(ASlot^.State, Next, Was);
    if Next = Was then Exit(True);
    Was := Next;
  end;
end;

procedure TGocciaValues.FreeSlot(AIndex: UInt32; ASlot: PHandleSlot);
begin
  ASlot^.Value := VUndefined;
  Dec(FHeld);
  { every turn was given: a handle of the first one is still told from it when the slot is not given again }
  if ASlot^.Turn = 0 then Exit;
  ASlot^.Next := FFree;
  FFree := AIndex + 1;
end;

{ the list of the slots other threads emptied, when the last one is used up. The barrier is Release's other half: an
  interlocked exchange orders nothing around it on arm64 }
procedure TGocciaValues.TakeOver;
begin
  if (FTaken <> 0) or (FReleased = 0) then Exit;
  FTaken := UInt32(InterlockedExchange(FReleased, 0));
  ReadWriteBarrier;
end;

{ every slot other threads emptied: a collection must not keep their values }
procedure TGocciaValues.FreeReleased;
var I: UInt32; S: PHandleSlot;
begin
  TakeOver;
  while FTaken <> 0 do
  begin
    I := FTaken - 1;
    S := SlotAt(I);
    FTaken := S^.Next;
    FreeSlot(I, S);
    TakeOver;
  end;
end;

function TGocciaValues.TakeUnscoped(AValue: TValue): TGocciaHandle;
var I: UInt32; S: PHandleSlot;
begin
  { before the slot is taken: a handle that nobody was given could never be let go of }
  if FYoungCount >= Length(FYoung) then
  begin
    {$IFDEF GOCCIA_FAULT_INJECTION}
    InjectFaultAt('young-handles');
    {$ENDIF}
    SetLength(FYoung, FYoungCount * 2 + 64);
  end;
  if FFree = 0 then
  begin
    TakeOver;
    if FTaken <> 0 then
    begin
      I := FTaken - 1;
      S := SlotAt(I);
      FTaken := S^.Next;
      FreeSlot(I, S);
    end;
  end;
  if FFree <> 0 then
  begin
    I := FFree - 1;
    S := SlotAt(I);
    FFree := S^.Next;
  end
  else
  begin
    I := NewSlot;
    S := SlotAt(I);
    { turn 0 is what a slot whose turns are used up has }
    S^.Turn := 1;
  end;
  S^.Value := AValue;
  S^.Count := 1;
  NoteHandle(AValue);
  if IsPtr(AValue) and not S^.Young and GCIsYoung(PtrOf(AValue)) then
  begin
    FYoung[FYoungCount] := I;
    Inc(FYoungCount);
    S^.Young := True;
  end;
  Inc(FHeld);
  Result.FEngine := FNumber;
  Result.FSlot := I;
  Result.FTurn := S^.Turn;
end;

function TGocciaValues.Take(AValue: TValue): TGocciaHandle;
var Settles: Boolean;
begin
  { as in TakeUnscoped, the lists grow first }
  Settles := FHasSettlers and IsSettler(AValue);
  if Settles then NeedSettlerRow;
  if FScopedCount >= Length(FScoped) then GrowScoped;
  Result := TakeUnscoped(AValue);
  if Settles then
  begin
    FSettlers[FSettlerCount].Slot := Result.FSlot;
    FSettlers[FSettlerCount].Turn := Result.FTurn;
    Inc(FSettlerCount);
  end;
  if FScopeCount > 0 then AddToScope(Result);
end;

{ enough for what touches the table alone, which is right while another engine is current }
procedure TGocciaValues.CheckUsable; inline;
begin
  if (ValuesNow <> Self) or FCleaning then RefuseUse;
end;

{ why the engine cannot be used here; nothing when it only is not the current one }
procedure TGocciaValues.RefuseUse;
begin
  if FEnded <> 0 then raise ValueError(gvsEngineEnded, 'The engine of these values was freed');
  if FThread <> GetCurrentThreadId then
    raise ValueError(gvsWrongThread, 'These values belong to an engine on another thread, which may only release them');
  if FCleaning then raise ValueError(gvsRefused, 'A clean-up of the host''s may only release handles');
end;

procedure TGocciaValues.NeedCurrent;
begin
  CheckUsable;
  if ValuesNow <> Self then
    raise ValueError(gvsRefused, 'Another engine is current on this thread: raw values need TGocciaEngine.MakeCurrent');
end;

procedure TGocciaValues.RefuseHandle(const AHandle: TGocciaHandle);
begin
  if AHandle.FEngine = 0 then raise ValueError(gvsUnset, 'No handle: it was never given a value');
  if AHandle.FEngine <> FNumber then raise ValueError(gvsOtherEngine, 'The handle belongs to another engine');
  raise ValueError(gvsReleased, 'The handle was released');
end;

{ AHandle's slot: raises when it is not held here }
function TGocciaValues.HeldSlot(const AHandle: TGocciaHandle): PHandleSlot;
begin
  if (AHandle.FEngine <> FNumber) or (AHandle.FSlot >= UInt32(FSlotCount)) then RefuseHandle(AHandle);
  Result := SlotAt(AHandle.FSlot);
  { a slot nobody holds has begun its next turn }
  if Result^.Turn <> AHandle.FTurn then RefuseHandle(AHandle);
end;

function TGocciaValues.ValueOf(const AHandle: TGocciaHandle): TValue; inline;
begin
  Result := HeldSlot(AHandle)^.Value;
end;

{ the collector's: every handle's value is a root }
procedure TGocciaValues.Visit;
var I, Kept: Integer; S: PHandleSlot;
begin
  FreeReleased;
  if GCInMinor then
    for I := 0 to FYoungCount - 1 do
    begin
      S := SlotAt(FYoung[I]);
      if GCVerify then CheckRoot(S^.Value, 'handle', FYoung[I]);
      GCVisitValue(S^.Value);
    end
  else
    for I := 0 to FSlotCount - 1 do
    begin
      S := SlotAt(I);
      if GCVerify then CheckRoot(S^.Value, 'handle', I);
      GCVisitValue(S^.Value);
    end;
  { what lives on has left the nursery, unless the system had no memory to move it }
  Kept := 0;
  for I := 0 to FYoungCount - 1 do
  begin
    S := SlotAt(FYoung[I]);
    S^.Young := IsPtr(S^.Value) and GCIsYoung(PtrOf(S^.Value));
    if not S^.Young then Continue;
    FYoung[Kept] := FYoung[I];
    Inc(Kept);
  end;
  FYoungCount := Kept;
end;

procedure VisitHandles;
var T: TGocciaValues;
begin
  T := EngineValues;
  if T <> nil then T.Visit;
end;

{ ---- holding ---- }

procedure TGocciaValues.Retain(const AHandle: TGocciaHandle);
var S: PHandleSlot; Was, Now: Int64;
begin
  CheckUsable;
  S := HeldSlot(AHandle);
  Now := InterlockedCompareExchange64(S^.State, 0, 0);
  repeat
    Was := Now;
    { another thread can let it go meanwhile }
    if UInt32(QWord(Was) shr 32) <> AHandle.FTurn then RefuseHandle(AHandle);
    if UInt32(Was) = High(UInt32) then raise ValueError(gvsTooMany, 'The handle is held too often');
    Now := InterlockedCompareExchange64(S^.State, Was + 1, Was);
  until Now = Was;
end;

procedure TGocciaValues.Release(const AHandle: TGocciaHandle);
begin
  if AHandle.FEngine = 0 then Exit;
  if (AHandle.FEngine <> FNumber) or not TryRelease(AHandle, ValuesNow = Self) then RefuseHandle(AHandle);
end;

function TGocciaValues.TryRelease(const AHandle: TGocciaHandle; AHere: Boolean): Boolean;
var S: PHandleSlot; Last: Boolean; Head, Was: LongInt;
begin
  if FEnded <> 0 then Exit(True);
  if AHandle.FSlot >= UInt32(FSlotCount) then Exit(False);
  S := SlotAt(AHandle.FSlot);
  Result := TryLower(S, AHandle.FTurn, Last);
  if not Result or not Last then Exit;
  if AHere then
  begin
    FreeSlot(AHandle.FSlot, S);
    Exit;
  end;
  { the slot is the engine's thread's as soon as it is on the list }
  Head := FReleased;
  repeat
    Was := Head;
    S^.Next := UInt32(Was);
    ReadWriteBarrier;
    Head := InterlockedCompareExchange(FReleased, LongInt(AHandle.FSlot + 1), Was);
  until Head = Was;
end;

function TGocciaValues.Holds(AValue: TValue; var APlace: Int32): Boolean;
var I, N: Integer; S: PHandleSlot;
begin
  if not HostHadHandle(AValue) then Exit(False);
  { another thread may let go of a slot at any time: one whose count it lowered no longer holds, whatever is in it }
  if (APlace >= 0) and (APlace < FSlotCount) then
  begin
    S := SlotAt(APlace);
    if (S^.Value = AValue) and (S^.Count > 0) then Exit(True);
    { it never had another }
    if not HostHadHandles(AValue) then Exit(False);
  end;
  { promises that reject one after the other often have handles next to each other }
  I := FFoundAt;
  for N := 1 to FSlotCount do
  begin
    Inc(I);
    if I >= FSlotCount then I := 0;
    S := SlotAt(I);
    if (S^.Value = AValue) and (S^.Count > 0) then
    begin
      APlace := I;
      FFoundAt := I;
      Exit(True);
    end;
  end;
  Result := False;
end;

procedure TGocciaValues.DropGiven(const AHandle: TGocciaHandle);
var V: TValue; Place: Int32;
begin
  if not AHandle.IsSet then Exit;
  V := ValueOf(AHandle);
  Release(AHandle);
  Place := -1;
  if IsPromiseValue(V) and not Holds(V, Place) then ForgetRejection(V);
end;

procedure TGocciaValues.GrowScoped;
begin
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('scoped-handles');
  {$ENDIF}
  SetLength(FScoped, FScopedCount * 2 + 32);
end;

{ the list has room: GrowScoped came before the hold that this notes }
procedure TGocciaValues.AddToScope(const AHandle: TGocciaHandle);
begin
  FScoped[FScopedCount].Slot := AHandle.FSlot;
  FScoped[FScopedCount].Turn := AHandle.FTurn;
  Inc(FScopedCount);
end;

function TGocciaValues.OpenScope: TGocciaHandleScope;
begin
  CheckUsable;
  if FScopeCount >= Length(FScopes) then SetLength(FScopes, FScopeCount * 2 + 8);
  Inc(FScopeSerial);
  FScopes[FScopeCount].Start := FScopedCount;
  FScopes[FScopeCount].Serial := FScopeSerial;
  Result.FEngine := FNumber;
  Result.FSerial := FScopeSerial;
  Result.FIndex := FScopeCount;
  Inc(FScopeCount);
end;

function TGocciaValues.ScopeIndex(const AScope: TGocciaHandleScope): Integer;
begin
  CheckUsable;
  if AScope.FEngine = 0 then raise ValueError(gvsUnset, 'No scope: it was never opened');
  if AScope.FEngine <> FNumber then raise ValueError(gvsOtherEngine, 'The scope belongs to another engine');
  Result := AScope.FIndex;
  if (Result >= FScopeCount) or (FScopes[Result].Serial <> AScope.FSerial) then
    raise ValueError(gvsReleased, 'The scope is closed');
  if Result < FScopeFloor then
    raise ValueError(gvsRefused, 'The scope was opened outside the host''s function that runs, which cannot close it');
end;

{ the serial with the engine's number mixed in: an open scope of another engine is no scope here }
function TGocciaValues.ScopeNumber(const AScope: TGocciaHandleScope): UInt64;
begin
  Result := UInt64(AScope.FSerial) xor (UInt64(FNumber) shl 40);
end;

function TGocciaValues.ScopeOf(ANumber: UInt64): TGocciaHandleScope;
begin
  CheckUsable;
  Result.FEngine := FNumber;
  Result.FSerial := Int64(ANumber xor (UInt64(FNumber) shl 40));
  Result.FIndex := FScopeCount - 1;
  while (Result.FIndex > 0) and (FScopes[Result.FIndex].Serial > Result.FSerial) do Dec(Result.FIndex);
  if Result.FIndex < 0 then Result.FIndex := FScopeCount;
end;

{ closes scope AIndex and those in it }
procedure TGocciaValues.CloseTo(AIndex: Integer);
var I: Integer; Start: Integer; S: PHandleSlot; Last: Boolean;
begin
  Start := FScopes[AIndex].Start;
  FScopeCount := AIndex;
  for I := FScopedCount - 1 downto Start do
  begin
    S := SlotAt(FScoped[I].Slot);
    { False: the host released the scope's hold itself }
    if TryLower(S, FScoped[I].Turn, Last) and Last then FreeSlot(FScoped[I].Slot, S);
  end;
  FScopedCount := Start;
end;

procedure TGocciaValues.CloseScope(const AScope: TGocciaHandleScope);
begin
  CloseTo(ScopeIndex(AScope));
end;

procedure TGocciaValues.CloseScope(const AScope: TGocciaHandleScope; const AKeep: TGocciaHandle);
var I: Integer;
begin
  I := ScopeIndex(AScope);
  if FScopedCount >= Length(FScoped) then GrowScoped;
  Retain(AKeep);
  CloseTo(I);
  if FScopeCount > 0 then AddToScope(AKeep);
end;

function TGocciaValues.HeldCount: Int64;
begin
  CheckUsable;
  FreeReleased;
  Result := FHeld;
end;

{ ---- a use ---- }

procedure TGocciaValues.BeginUse(out AUse: TValuesUse; ARunsScript: Boolean);
begin
  if (ValuesNow <> Self) or FCleaning or FState.RunsOffItsStack then BeginOther(AUse, ARunsScript)
  else StartUse(AUse, ARunsScript);
end;

{ a use that makes its engine current, or runs on another stack than the engine's limits are for }
procedure TGocciaValues.BeginOther(out AUse: TValuesUse; ARunsScript: Boolean);
var Use: TEngineUse;
begin
  RefuseUse;
  FState.BeginUse(Use);
  try
    StartUse(AUse, ARunsScript);
  except
    FState.EndUse(Use);
    raise;
  end;
  AUse.Engine := Use;
  AUse.Switched := True;
end;

procedure TGocciaValues.StartUse(out AUse: TValuesUse; ARunsScript: Boolean);
begin
  AUse := Default(TValuesUse);
  RunDueCleanUps;
  AUse.RunsScript := ARunsScript;
  AUse.Opened := FOpen(ARunsScript);
  AUse.Nested := ARunsScript and not AUse.Opened;
  if AUse.Nested then
  begin
    AUse.Kept := ActivationNow;
    PushRoot(GetAsyncContext);
  end;
  AUse.Base := TempTop;
end;

procedure TGocciaValues.EndUse(var AUse: TValuesUse);
begin
  if not AUse.Switched then
  begin
    FinishUse(AUse);
    Exit;
  end;
  try
    FinishUse(AUse);
  finally
    FState.EndUse(AUse.Engine);
  end;
end;

procedure TGocciaValues.FinishUse(var AUse: TValuesUse);
var E: EGocciaValueError;
begin
  if TempTop > AUse.Base then PopRoots(TempTop - AUse.Base);
  if AUse.Nested then
  begin
    if AUse.Returned then PopRoots(1)
    else
    begin
      SetAsyncContext(RootAt(TempTop - 1));
      UnwindActivation(AUse.Kept);
    end;
    Exit;
  end;
  if not AUse.Opened then Exit;
  try
    E := FClose(AUse.RunsScript, AUse.Returned);
  except
    Release(AUse.Given);
    raise;
  end;
  if E = nil then Exit;
  { its entry ended with a limit: the caller never gets the handle of the result, or of what the script threw }
  DropGiven(AUse.Given);
  if AUse.Error = nil then raise E;
  DropGiven(AUse.Error.FThrown);
  AUse.Error.FThrown := Default(TGocciaHandle);
  AUse.Error.Become(E);
  E.Free;
end;

{ AOk False: raises what is pending }
procedure TGocciaValues.Need(var AUse: TValuesUse; AOk: Boolean);
var E: TObject; Addr: CodePointer;
begin
  { what ended the script ends the use, though something on the way took its error (an async function's promise, a
    host's function that caught it) }
  if AUse.RunsScript and (AbortKind <> 0) then
  begin
    { not RaiseHostException: this is not the end of an entry, and the host's function may handle it }
    E := TakeHostException(Addr);
    if E <> nil then raise E at Addr;
    AOk := False;
  end;
  AUse.Returned := True;
  if AOk then Exit;
  AUse.Error := ScriptError;
  raise AUse.Error;
end;

{ the memory limit's say on a text of the host's that the engine is about to copy ACopies times }
procedure TGocciaValues.NeedRoom(var AUse: TValuesUse; const AText: UnicodeString; ACopies: Integer);
begin
  if Length(AText) > MAX_STRING_LENGTH then Need(AUse, Goccia.VM.ThrowError('RangeError', 'Invalid string length'))
  else Need(AUse, ReserveHeap(StringBytes(Length(AText)) * ACopies));
  AUse.Returned := False;
end;

function TGocciaValues.Give(var AUse: TValuesUse; AOk: Boolean; AValue: TValue): TGocciaHandle;
begin
  Need(AUse, AOk);
  Result := Take(AValue);
  AUse.Given := Result;
end;

function TGocciaValues.ScriptError: EGocciaValueError;
var D: TThrownError; LoadFailed: TModuleLoadFailure; Text: UnicodeString;
begin
  { a spent limit refuses every call: its error is the limit's own, whatever is pending }
  if AbortKind <> 0 then
  begin
    Pending := VUndefined;
    Exit(LimitError(ABORT_STATUS[AbortKind], AbortErrorName, AbortErrorMessage, AbortedAtCeiling));
  end;
  PushRoot(Pending);
  Pending := VUndefined;
  Text := ThrownText(RootAt(TempTop - 1));
  if Text = '' then Text := 'uncaught exception';
  D := Default(TThrownError);
  { a module that did not parse, as a run's result describes it }
  if not DescribeThrown(RootAt(TempTop - 1), D) and DescribeLoadFailure(RootAt(TempTop - 1), LoadFailed) and
    LoadFailed.Parse then
  begin
    D.Name := LoadFailed.Name;
    D.FileName := LoadFailed.Path;
    D.Line := LoadFailed.Line;
    D.Column := LoadFailed.Column;
    D.Feature := LoadFailed.Feature;
  end;
  Result := ValueError(gvsThrown, Text);
  Result.FValues := Self;
  Result.FThrown := TakeUnscoped(RootAt(TempTop - 1));
  Result.FErrorName := D.Name;
  if D.IsError then Result.FErrorText := D.Text else Result.FErrorText := Text;
  Result.FStack := D.Stack;
  Result.FFileName := D.FileName;
  Result.FErrorFeature := D.Feature;
  Result.FLine := D.Line;
  Result.FColumn := D.Column;
  PopRoots(1);
end;

{ ---- making ---- }

function TGocciaValues.Undefined: TGocciaHandle;
begin
  CheckUsable;
  Result := Take(VUndefined);
end;

function TGocciaValues.Null: TGocciaHandle;
begin
  CheckUsable;
  Result := Take(VNull);
end;

function TGocciaValues.GlobalObject: TGocciaHandle;
var U: TEngineUse;
begin
  CheckUsable;
  if ValuesNow = Self then Exit(Take(GlobalObj));
  FState.BeginUse(U);
  try
    Result := Take(GlobalObj);
  finally
    FState.EndUse(U);
  end;
end;

function TGocciaValues.NewBoolean(AValue: Boolean): TGocciaHandle;
begin
  CheckUsable;
  Result := Take(MkBool(AValue));
end;

function TGocciaValues.NewNumber(const AValue: Double): TGocciaHandle;
begin
  CheckUsable;
  Result := Take(MkNumber(AValue));
end;

procedure TGocciaValues.ChargeHostMemory(ABytes: Int64; out ARefusal: THeapRefusal);
var U: TValuesUse;
begin
  ARefusal := Default(THeapRefusal);
  if ABytes <= 0 then Exit;
  BeginUse(U, False);
  try
    if not HeapKeepForHost(ABytes) then
    begin
      ARefusal := HeapTakeRefusal;
      Need(U, ThrowMemoryLimit);
    end;
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.NewString(const AText: UnicodeString): TGocciaHandle;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    Ok := StrFromUnicodeChecked(AText, V);
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.NewBigInt(AValue: Int64): TGocciaHandle;
var U: TValuesUse;
begin
  BeginUse(U, False);
  try
    Result := Give(U, True, BigFromInt64(AValue));
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.NewBigInt(const AText: UnicodeString): TGocciaHandle;
var U: TValuesUse; V, B: TValue; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    Ok := StrFromUnicodeChecked(AText, V) and ToBigIntV(V, B);
    Result := Give(U, Ok, B);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.NewObject: TGocciaHandle;
var U: TValuesUse;
begin
  BeginUse(U, False);
  try
    Result := Give(U, True, MkPtr(NewPlainObject(ObjectProto, PLAIN_MIN_CAP)));
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.NewArray(const AItems: array of TGocciaHandle): TGocciaHandle;
var U: TValuesUse; I: Integer;
begin
  BeginUse(U, False);
  try
    { every item is held before anything is made }
    for I := 0 to High(AItems) do HeldSlot(AItems[I]);
    Need(U, ReserveHeap(ValueArrayBytes(Length(AItems)) + ObjectCellBytes));
    PushRoot(MkPtr(Goccia.Core.NewArray(0, Length(AItems))));
    for I := 0 to High(AItems) do ArrayPush(ObjOf(RootAt(U.Base)), ValueOf(AItems[I]));
    Result := Give(U, True, RootAt(U.Base));
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.NewBytes(const ABytes: TBytes): TGocciaHandle;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    Ok := NewUint8Array(ABytes, V);
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

function IsErrorName(const AName: UnicodeString): Boolean;
var I: Integer;
begin
  for I := 0 to High(ERROR_NAMES) do if AName = ERROR_NAMES[I] then Exit(True);
  Result := False;
end;

function TGocciaValues.NewError(const AName, AMessage: UnicodeString): TGocciaHandle;
var U: TValuesUse; V: TValue;
begin
  CheckUsable;
  if not IsErrorName(AName) then raise ValueError(gvsRefused, 'NewError makes no ' + AName);
  BeginUse(U, False);
  try
    { its message, and its stack, which begins with the message, as the script and as the host see it }
    NeedRoom(U, AMessage, 3);
    Goccia.VM.ThrowError(AName, AMessage);
    V := Pending;
    Pending := VUndefined;
    Result := Give(U, True, V);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.ParseJSON(const AText: UnicodeString): TGocciaHandle;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    Ok := JSONTextHook(AText, V);
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

{ ---- promises ---- }

function SettlerNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  Result := ThrowTypeError('This promise is settled by the host alone');
end;

{ whether V is a settler: its data is the promise, undefined once it is settled }
function IsSettler(V: TValue): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okNative) and (ObjOf(V)^.Native = Pointer(@SettlerNative));
end;

{ the handles that no longer hold a settler, and those of settled promises, out of the list }
procedure TGocciaValues.ForgetSettlers;
var I, N: Integer; S: PHandleSlot;
begin
  N := 0;
  for I := 0 to FSettlerCount - 1 do
  begin
    S := SlotAt(FSettlers[I].Slot);
    if (S^.Turn <> FSettlers[I].Turn) or (ObjOf(S^.Value)^.Aux1 = VUndefined) then Continue;
    FSettlers[N] := FSettlers[I];
    Inc(N);
  end;
  FSettlerCount := N;
end;

{ room for one more in the list }
procedure TGocciaValues.NeedSettlerRow;
begin
  if FSettlerCount < Length(FSettlers) then Exit;
  ForgetSettlers;
  if FSettlerCount * 2 >= Length(FSettlers) then SetLength(FSettlers, FSettlerCount * 2 + 16);
end;

function TGocciaValues.PromisesOpen: Boolean;
begin
  ForgetSettlers;
  Result := FSettlerCount > 0;
end;

procedure TGocciaValues.DropPromises;
var I: Integer;
begin
  ForgetSettlers;
  for I := 0 to FSettlerCount - 1 do ObjOf(SlotAt(FSettlers[I].Slot)^.Value)^.Aux1 := VUndefined;
  FSettlerCount := 0;
end;

function HostPromisesOpen: Boolean;
var T: TGocciaValues;
begin
  T := EngineValues;
  Result := (T <> nil) and T.FHasSettlers and T.PromisesOpen;
end;

function TGocciaValues.NewPromise(out ASettler: TGocciaHandle): TGocciaHandle;
var U: TValuesUse;
begin
  Result := Default(TGocciaHandle);
  ASettler := Default(TGocciaHandle);
  try
    BeginUse(U, False);
    try
      PushRoot(NewPendingPromise);
      PushRoot(NewDataNative(SettlerNative, 0, RootAt(U.Base)));
      FHasSettlers := True;
      Need(U, True);
      ASettler := Take(RootAt(U.Base + 1));
      Result := Take(RootAt(U.Base));
    finally
      EndUse(U);
    end;
  except
    { the use can end with a limit after both were given: a settler that nobody has would keep the engine waiting }
    Release(ASettler);
    Release(Result);
    ASettler := Default(TGocciaHandle);
    raise;
  end;
end;

procedure TGocciaValues.SettlePromise(const ASettler, AValue: TGocciaHandle; AReject: Boolean);
var U: TValuesUse; V, P: TValue;
begin
  CheckUsable;
  if not IsSettler(ValueOf(ASettler)) then raise ValueError(gvsRefused, 'This value settles no promise');
  HeldSlot(AValue);
  BeginUse(U, True);
  try
    V := ValueOf(ASettler);
    P := ObjOf(V)^.Aux1;
    if P <> VUndefined then
    begin
      ObjOf(V)^.Aux1 := VUndefined;
      if AReject then RejectPendingPromise(P, ValueOf(AValue)) else ResolvePendingPromise(P, ValueOf(AValue));
    end;
    Need(U, True);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.PromiseResult(const APromise: TGocciaHandle; out AState: TGocciaPromiseState): TGocciaHandle;
var U: TValuesUse; V: TValue; State: Integer;
begin
  AState := gpsPending;
  Result := Default(TGocciaHandle);
  if not IsPromise(APromise) then raise ValueError(gvsRefused, 'This value is no promise');
  BeginUse(U, False);
  try
    State := PromiseStatus(ValueOf(APromise), V);
    if State <> 0 then
    begin
      PushRoot(V);
      if State = 2 then MarkRejectionHandled(ValueOf(APromise));
      Result := Give(U, True, RootAt(U.Base));
      AState := TGocciaPromiseState(State);
    end
    else Need(U, True);
  finally
    EndUse(U);
  end;
end;

{ ---- type tests ---- }

function TGocciaValues.IsPromise(const AHandle: TGocciaHandle): Boolean;
begin
  CheckUsable;
  Result := IsPromiseValue(ValueOf(AHandle));
end;

function TGocciaValues.TypeOf(const AHandle: TGocciaHandle): TGocciaValueType;
var V: TValue;
begin
  CheckUsable;
  V := ValueOf(AHandle);
  if IsNumber(V) then Exit(gvtNumber);
  if IsString(V) then Exit(gvtString);
  if IsObject(V) then
  begin
    if IsCallable(V) then Exit(gvtFunction);
    Exit(gvtObject);
  end;
  if V = VNull then Exit(gvtNull);
  if (V = VTrue) or (V = VFalse) then Exit(gvtBoolean);
  if IsBigInt(V) then Exit(gvtBigInt);
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then Exit(gvtSymbol);
  Result := gvtUndefined;
end;

function TGocciaValues.IsArray(const AHandle: TGocciaHandle): Boolean;
var U: TValuesUse; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    Ok := IsArrayV(ValueOf(AHandle), Result);
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.IsError(const AHandle: TGocciaHandle): Boolean;
var V: TValue;
begin
  CheckUsable;
  V := ValueOf(AHandle);
  Result := IsObject(V) and (ObjOf(V)^.OKind = okError);
end;

function TGocciaValues.IsBytes(const AHandle: TGocciaHandle): Boolean;
var V: TValue;
begin
  CheckUsable;
  V := ValueOf(AHandle);
  Result := IsObject(V) and (ObjOf(V)^.OKind in [okArrayBuffer, okTypedArray, okDataView]);
end;

function TGocciaValues.IsInstanceOf(const AHandle, AConstructor: TGocciaHandle): Boolean;
var U: TValuesUse; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := InstanceOf(ValueOf(AHandle), ValueOf(AConstructor), Result);
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.StrictEquals(const ALeft, ARight: TGocciaHandle): Boolean;
var U: TValuesUse; R: Integer;
begin
  BeginUse(U, False);
  try
    R := StrictEqualsStatus(ValueOf(ALeft), ValueOf(ARight));
    Need(U, R >= 0);
    Result := R = 1;
  finally
    EndUse(U);
  end;
end;

{ ---- converting ---- }

function TGocciaValues.ToBoolean(const AHandle: TGocciaHandle): Boolean;
begin
  CheckUsable;
  Result := ToBool(ValueOf(AHandle));
end;

function TGocciaValues.ToNumber(const AHandle: TGocciaHandle): Double;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  CheckUsable;
  V := ValueOf(AHandle);
  if IsNumber(V) then Exit(NumOf(V));
  BeginUse(U, True);
  try
    Ok := ToNumberV(ValueOf(AHandle), Result);
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.ToText(const AHandle: TGocciaHandle): UnicodeString;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  CheckUsable;
  V := ValueOf(AHandle);
  if IsString(V) then Exit(StrToUnicode(StrOf(V)));
  BeginUse(U, True);
  try
    Ok := ToStringV(ValueOf(AHandle), V);
    Need(U, Ok);
    Result := StrToUnicode(StrOf(V));
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.ToBigIntText(const AHandle: TGocciaHandle): UnicodeString;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := ToBigIntV(ValueOf(AHandle), V) and ToStringV(V, V);
    Need(U, Ok);
    Result := StrToUnicode(StrOf(V));
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.ToBigInt64(const AHandle: TGocciaHandle): Int64;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := ToBigIntV(ValueOf(AHandle), V);
    Need(U, Ok);
    Result := Int64(BigToU64(V));
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.ToBytes(const AHandle: TGocciaHandle): TBytes;
var U: TValuesUse; P: PByte; N: Int64; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    Ok := False;
    case ReadBytesOf(ValueOf(AHandle), P, N) of
      brRead: Ok := True;
      brNoBytes: ThrowTypeError('ToBytes expects an ArrayBuffer, a typed array or a DataView');
      brOutOfBounds: ThrowTypeError('The ArrayBuffer is detached, or no longer covers the view');
    end;
    Need(U, Ok);
    Result := nil;
    SetLength(Result, N);
    if N > 0 then Move(P^, Result[0], N);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.ToJSON(const AHandle: TGocciaHandle): UnicodeString;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := JSONStringify(ValueOf(AHandle), V);
    Need(U, Ok);
    if IsString(V) then Result := StrToUnicode(StrOf(V)) else Result := '';
  finally
    EndUse(U);
  end;
end;

{ ---- properties ---- }

{ the text as a string on the root stack }
function TGocciaValues.PushKey(const AName: UnicodeString): Boolean;
var V: TValue;
begin
  Result := StrFromUnicodeChecked(AName, V);
  if Result then PushRoot(V);
end;

function TGocciaValues.GetKeyed(const AObject: TGocciaHandle; AByName: Boolean; const AName: UnicodeString;
  const AKey: TGocciaHandle): TGocciaHandle;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    if AByName then Need(U, PushKey(AName)) else PushRoot(ValueOf(AKey));
    U.Returned := False;
    Ok := GetElemV(ValueOf(AObject), RootAt(U.Base), V);
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

procedure TGocciaValues.SetKeyed(const AObject: TGocciaHandle; AByName: Boolean; const AName: UnicodeString;
  const AKey, AValue: TGocciaHandle);
var U: TValuesUse; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    if AByName then Need(U, PushKey(AName)) else PushRoot(ValueOf(AKey));
    U.Returned := False;
    Ok := SetElemVT(ValueOf(AObject), RootAt(U.Base), ValueOf(AValue));
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

{ HasProperty, or DeleteProperty }
function TGocciaValues.AskKeyed(ADelete: Boolean; const AObject: TGocciaHandle; AByName: Boolean;
  const AName: UnicodeString; const AKey: TGocciaHandle): Boolean;
var U: TValuesUse; K: PStr; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    if AByName then Need(U, PushKey(AName)) else PushRoot(ValueOf(AKey));
    if not IsObject(ValueOf(AObject)) then
      Need(U, ThrowTypeError('Cannot look for a property in ' + ValueDisplayText(ValueOf(AObject))));
    U.Returned := False;
    Ok := ToReadKey(ValueOf(AObject), RootAt(U.Base), ADelete, K);
    { a key held nowhere: not there, and a delete of it succeeds }
    if Ok and (K = nil) then Result := ADelete
    else if Ok then
      if ADelete then Ok := DeletePropertyV(ValueOf(AObject), K, Result)
      else Ok := HasPropertyV(ValueOf(AObject), K, Result);
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.GetProperty(const AObject: TGocciaHandle; const AName: UnicodeString): TGocciaHandle;
begin
  Result := GetKeyed(AObject, True, AName, Default(TGocciaHandle));
end;

function TGocciaValues.GetProperty(const AObject, AKey: TGocciaHandle): TGocciaHandle;
begin
  Result := GetKeyed(AObject, False, '', AKey);
end;

procedure TGocciaValues.SetProperty(const AObject: TGocciaHandle; const AName: UnicodeString;
  const AValue: TGocciaHandle);
begin
  SetKeyed(AObject, True, AName, Default(TGocciaHandle), AValue);
end;

procedure TGocciaValues.SetProperty(const AObject, AKey, AValue: TGocciaHandle);
begin
  SetKeyed(AObject, False, '', AKey, AValue);
end;

function TGocciaValues.GetElement(const AObject: TGocciaHandle; AIndex: UInt32): TGocciaHandle;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := GetElemV(ValueOf(AObject), MkNumber(AIndex), V);
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

procedure TGocciaValues.SetElement(const AObject: TGocciaHandle; AIndex: UInt32; const AValue: TGocciaHandle);
var U: TValuesUse; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := SetElemVT(ValueOf(AObject), MkNumber(AIndex), ValueOf(AValue));
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.HasProperty(const AObject: TGocciaHandle; const AName: UnicodeString): Boolean;
begin
  Result := AskKeyed(False, AObject, True, AName, Default(TGocciaHandle));
end;

function TGocciaValues.HasProperty(const AObject, AKey: TGocciaHandle): Boolean;
begin
  Result := AskKeyed(False, AObject, False, '', AKey);
end;

function TGocciaValues.DeleteProperty(const AObject: TGocciaHandle; const AName: UnicodeString): Boolean;
begin
  Result := AskKeyed(True, AObject, True, AName, Default(TGocciaHandle));
end;

function TGocciaValues.DeleteProperty(const AObject, AKey: TGocciaHandle): Boolean;
begin
  Result := AskKeyed(True, AObject, False, '', AKey);
end;

{ 20.1.2.19 Object.keys }
function TGocciaValues.Keys(const AObject: TGocciaHandle): TGocciaHandle;
var U: TValuesUse; O, V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := ToObjectV(ValueOf(AObject), O) and EnumerableOwn(O, ENUMERATE_KEYS, V);
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.LengthOf(const AObject: TGocciaHandle): Int64;
var U: TValuesUse; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    Ok := LengthOfArrayLike(ValueOf(AObject), Result);
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

{ ---- calling ---- }

procedure TGocciaValues.PushArgs(const AArgs: array of TGocciaHandle);
var I: Integer;
begin
  if TempTop + Length(AArgs) > MAX_VALUES then
    raise ValueError(gvsTooMany, 'A call cannot take ' + IntToStr(Length(AArgs)) + ' arguments');
  for I := 0 to High(AArgs) do PushRoot(ValueOf(AArgs[I]));
end;

function TGocciaValues.Call(const AFunction, AThis: TGocciaHandle; const AArgs: array of TGocciaHandle): TGocciaHandle;
begin
  Result := CallFor(True, AFunction, AThis, AArgs);
end;

function TGocciaValues.CallFor(AWanted: Boolean; const AFunction, AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle): TGocciaHandle;
var U: TValuesUse; V: TValue; Ok: Boolean;
begin
  Result := Default(TGocciaHandle);
  BeginUse(U, True);
  try
    PushArgs(AArgs);
    Ok := CallValue(ValueOf(AFunction), ValueOf(AThis), @TempRoots[U.Base], Length(AArgs), V);
    if AWanted then Result := Give(U, Ok, V) else Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

function TGocciaValues.Construct(const AConstructor: TGocciaHandle; const AArgs: array of TGocciaHandle): TGocciaHandle;
var U: TValuesUse; C, V: TValue; Ok: Boolean;
begin
  BeginUse(U, True);
  try
    PushArgs(AArgs);
    C := ValueOf(AConstructor);
    if IsConstructorV(C) then Ok := Goccia.VM.Construct(C, @TempRoots[U.Base], Length(AArgs), C, V)
    else Ok := ThrowTypeError(ValueDisplayText(C) + ' is not a constructor');
    Result := Give(U, Ok, V);
  finally
    EndUse(U);
  end;
end;

procedure TGocciaValues.Throw(const AValue: TGocciaHandle);
var U: TEngineUse; Error: EGocciaValueError;
begin
  CheckUsable;
  FState.BeginUse(U);
  try
    Pending := ValueOf(AValue);
    Error := ScriptError;
  finally
    FState.EndUse(U);
  end;
  raise Error;
end;

procedure TGocciaValues.ThrowError(const AName, AMessage: UnicodeString);
var H: TGocciaHandle;
begin
  H := NewError(AName, AMessage);
  try
    Throw(H);
  finally
    { in a scope the scope's close would do }
    Release(H);
  end;
end;

procedure TGocciaValues.DefineGlobal(const AName: UnicodeString; const AValue: TGocciaHandle);
var U: TValuesUse; Ok: Boolean;
begin
  BeginUse(U, False);
  try
    NeedRoom(U, AName, 1);
    Ok := InjectGlobalBinding(AName, ValueOf(AValue));
    Need(U, Ok);
  finally
    EndUse(U);
  end;
end;

{ ---- raw values ---- }

function TGocciaValues.FromRaw(AValue: TValue): TGocciaHandle;
begin
  NeedCurrent;
  Result := Take(AValue);
end;

function TGocciaValues.ToRaw(const AHandle: TGocciaHandle): TValue;
begin
  NeedCurrent;
  Result := ValueOf(AHandle);
end;

{ ---- the host's functions ---- }

function HostFunctionNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var Row: Integer;
begin
  { read before anything can call another native }
  Row := Integer(NativeData);
  Result := ValuesNow.CallFunction(Row, AArgs, AArgc, ARes);
end;

procedure TGocciaValues.BeginHostCode(out ACode: THostCode);
begin
  ACode.FFloor := FScopeFloor;
  ACode.FScope := OpenScope.FIndex;
  FScopeFloor := FScopeCount;
end;

procedure TGocciaValues.EndHostCode(const ACode: THostCode);
begin
  FScopeFloor := ACode.FFloor;
  CloseTo(ACode.FScope);
end;

{ the function with its arguments as handles, in a scope that the caller closes }
procedure TGocciaValues.RunHostFunction(ARow: Integer; AArgs: PValue; AArgc: Integer; var ARes: TValue);
var Few: array[0..FEW_ARGS - 1] of TGocciaHandle; Many: array of TGocciaHandle; List: PHandleList;
  Held: IGocciaValues; This, Res: TGocciaHandle; I: Integer; Code: TGocciaHostFunction; Data: Pointer;
begin
  Code := FFunctions[ARow].Code;
  Data := FFunctions[ARow].Data;
  Held := Self;
  RunDueCleanUps;
  This := Take(AArgs[0]);
  if AArgc <= FEW_ARGS then List := @Few[0]
  else
  begin
    SetLength(Many, AArgc);
    List := @Many[0];
  end;
  for I := 0 to AArgc - 1 do List^[I] := Take(AArgs[I + 1]);
  Res := Default(TGocciaHandle);
  HeapRestsAt := TempTop + 1;
  Code(Held, Data, This, Slice(List^, AArgc), Res);
  if Res.IsSet then ARes := ValueOf(Res) else ARes := VUndefined;
end;

function ThrowValueError(AError: EGocciaValueError): Boolean;
var Own: TGocciaValues;
begin
  Result := False;
  Own := ValuesNow;
  if (Own <> nil) and (AError.Status = gvsThrown) and (AError.Thrown.FEngine = Own.FNumber) then
    Pending := Own.ValueOf(AError.Thrown)
  { one that was kept from an earlier entry, or comes from another engine, is an error like others }
  else if AbortKind = 0 then Goccia.VM.ThrowError('Error', UnicodeString(AError.Message))
  else AbortInterrupted;
end;

function TGocciaValues.CallFunction(ARow: Integer; AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var Scope: TGocciaHandleScope; Base, Floor, Rested: Integer;
begin
  { the function stays alive while it runs, so its data does }
  Base := TempTop;
  Rested := HeapRestsAt;
  PushRoot(NativeSelf);
  Floor := FScopeFloor;
  Scope := OpenScope;
  FScopeFloor := FScopeCount;
  try
    { no exception but the engine's own leaves through the script's built-ins }
    try
      try
        RunHostFunction(ARow, AArgs, AArgc, ARes);
        Result := True;
      except
        on E: EGocciaValueError do
          { a mistake with a handle is the host's own }
          if E.Status < gvsThrown then raise else Result := ThrowValueError(E);
        on E: EHeapExternalMemoryLimit do Result := ThrowHostRefusal(E);
      end;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        CarryHostException;
        Result := False;
      end;
    end;
  finally
    HeapRestsAt := Rested;
    FScopeFloor := Floor;
    CloseTo(Scope.FIndex);
    PopRoots(TempTop - Base);
  end;
end;

function TGocciaValues.AddFunctionRow: Integer;
begin
  if FFreeFunction <> 0 then
  begin
    Result := FFreeFunction - 1;
    FFreeFunction := FFunctions[Result].Next;
  end
  else
  begin
    if FFunctionCount > MAX_NATIVE_DATA then
      raise ValueError(gvsTooMany, 'No room for another function: ' + IntToStr(FFunctionCount) + ' are in use');
    if FFunctionCount >= Length(FFunctions) then SetLength(FFunctions, FFunctionCount * 2 + 16);
    Result := FFunctionCount;
    Inc(FFunctionCount);
  end;
  FFunctions[Result] := Default(THostFunctionRow);
  FFunctions[Result].State := hfMaking;
end;

{ room for one more row that the next minor collection looks at }
procedure TGocciaValues.NeedYoungRow;
begin
  if FYoungFunctionCount >= Length(FYoungFunctions) then SetLength(FYoungFunctions, FYoungFunctionCount * 2 + 16);
end;

procedure TGocciaValues.FreeFunctionRow(ARow: Integer);
begin
  FFunctions[ARow] := Default(THostFunctionRow);
  FFunctions[ARow].Next := FFreeFunction;
  FFreeFunction := ARow + 1;
end;

function TGocciaValues.NewFunction(const AName: UnicodeString; ALength: Integer; AFunction: TGocciaHostFunction;
  AData: Pointer; ACleanUp: TGocciaCleanUp): TGocciaHandle;
var U: TValuesUse; Row: Integer; V: TValue;
begin
  CheckUsable;
  if not Assigned(AFunction) then raise ValueError(gvsRefused, 'NewFunction got no function');
  BeginUse(U, False);
  Row := -1;
  try
    try
      NeedRoom(U, AName, 1);
      NeedYoungRow;
      Row := AddFunctionRow;
      V := NewNativeFunctionData(HostFunctionNative, AName, ALength, UInt32(Row));
      Result := Give(U, True, V);
      FFunctions[Row].Code := AFunction;
      FFunctions[Row].Data := AData;
      FFunctions[Row].CleanUp := ACleanUp;
      FFunctions[Row].Cell := PtrOf(V);
      FFunctions[Row].State := hfLive;
      FYoungFunctions[FYoungFunctionCount] := Row;
      Inc(FYoungFunctionCount);
    finally
      EndUse(U);
    end;
  except
    { the data stays the caller's }
    if Row >= 0 then
      if FFunctions[Row].State = hfLive then FFunctions[Row].CleanUp := nil else FreeFunctionRow(Row);
    raise;
  end;
end;

{ ---- pointers tied to objects ---- }

{ ACell's and ATag's place in FTied, by where they are: neither is read }
function TGocciaValues.TiedPlace(ACell, ATag: Pointer): Integer;
var H: UInt64;
begin
  H := (UInt64(PtrUInt(ACell)) shr 3) and $FFFFFFFF * $9E3779B1;
  H := H xor (UInt64(PtrUInt(ATag)) and $FFFFFFFF * $85EBCA77);
  Result := Integer((H xor (H shr 29)) and UInt64(High(FTied)));
end;

{ the row of ACell and ATag, -1 without one }
function TGocciaValues.FindTied(ACell, ATag: Pointer): Integer;
begin
  if FTiedCount = 0 then Exit(-1);
  Result := FTied[TiedPlace(ACell, ATag)] - 1;
  while (Result >= 0) and ((FFunctions[Result].Cell <> ACell) or (FFunctions[Result].Tag <> ATag)) do
    Result := FFunctions[Result].Next - 1;
end;

{ ARow into its place }
procedure TGocciaValues.Tie(ARow: Integer);
var Place: Integer;
begin
  Place := TiedPlace(FFunctions[ARow].Cell, FFunctions[ARow].Tag);
  FFunctions[ARow].Next := FTied[Place];
  FTied[Place] := ARow + 1;
  Inc(FTiedCount);
end;

{ ARow out of the place it has with ACell, the object where it was when it was put there }
procedure TGocciaValues.Untie(ARow: Integer; ACell: Pointer);
var Link: ^Integer;
begin
  Link := @FTied[TiedPlace(ACell, FFunctions[ARow].Tag)];
  while Link^ <> ARow + 1 do Link := @FFunctions[Link^ - 1].Next;
  Link^ := FFunctions[ARow].Next;
  Dec(FTiedCount);
end;

{ room for one more: no more rows than places }
procedure TGocciaValues.GrowTied;
const FIRST_PLACES = 64;
var I: Integer; Places: array of Integer;
begin
  if FTiedCount < Length(FTied) then Exit;
  if FTied = nil then I := FIRST_PLACES else I := Length(FTied) * 2;
  { nothing changes when there is no memory for it }
  Places := nil;
  SetLength(Places, I);
  FTied := Places;
  FTiedCount := 0;
  for I := 0 to FFunctionCount - 1 do if FFunctions[I].State = hfTied then Tie(I);
end;

procedure TGocciaValues.MakeDue(ARow: Integer);
begin
  FFunctions[ARow].Cell := nil;
  FFunctions[ARow].State := hfDue;
  FFunctions[ARow].Next := FDueFunction;
  FDueFunction := ARow + 1;
end;

procedure TGocciaValues.Attach(const AObject: TGocciaHandle; ATag, APointer: Pointer; ACleanUp: TGocciaCleanUp);
var V: TValue; Cell: Pointer; Row, Old: Integer;
begin
  CheckUsable;
  V := ValueOf(AObject);
  if not IsObject(V) then raise ValueError(gvsRefused, 'Only an object can have a pointer');
  Cell := PtrOf(V);
  Row := -1;
  if APointer <> nil then
  begin
    { all that can fail comes first }
    GrowTied;
    NeedYoungRow;
    Row := AddFunctionRow;
  end;
  Old := FindTied(Cell, ATag);
  if Old >= 0 then
  begin
    Untie(Old, Cell);
    MakeDue(Old);
  end;
  if Row >= 0 then
  begin
    FFunctions[Row].Data := APointer;
    FFunctions[Row].Tag := ATag;
    FFunctions[Row].CleanUp := ACleanUp;
    FFunctions[Row].Cell := Cell;
    FFunctions[Row].State := hfTied;
    Tie(Row);
    { the object may be in the nursery }
    FYoungFunctions[FYoungFunctionCount] := Row;
    Inc(FYoungFunctionCount);
  end;
  RunDueCleanUps;
end;

function TGocciaValues.Attached(const AObject: TGocciaHandle; ATag: Pointer): Pointer;
var V: TValue; Row: Integer;
begin
  CheckUsable;
  Result := nil;
  V := ValueOf(AObject);
  if not IsObject(V) then Exit;
  Row := FindTied(PtrOf(V), ATag);
  if Row >= 0 then Result := FFunctions[Row].Data;
end;

{ after a collection: the functions that died are due for their clean-up, which runs once no collection does, and so are
  the pointers of the objects that did }
procedure TGocciaValues.SweepFunctions;
  procedure Look(ARow: Integer);
  var Was: Pointer; Lives: Boolean;
  begin
    if not (FFunctions[ARow].State in [hfLive, hfTied]) then Exit;
    Was := FFunctions[ARow].Cell;
    Lives := GCSurvives(FFunctions[ARow].Cell);
    if Lives and (FFunctions[ARow].Cell = Was) then Exit;
    if FFunctions[ARow].State = hfTied then
    begin
      Untie(ARow, Was);
      if Lives then Tie(ARow);
    end;
    if not Lives then MakeDue(ARow);
  end;
var I: Integer;
begin
  if GCInMinor then
    for I := 0 to FYoungFunctionCount - 1 do Look(FYoungFunctions[I])
  else
    for I := 0 to FFunctionCount - 1 do Look(I);
  { an object that stayed in the nursery is looked at again }
  if not GCYoungKept then FYoungFunctionCount := 0;
end;

procedure SweepHostFunctions;
var T: TGocciaValues;
begin
  T := EngineValues;
  if (T <> nil) and (T.FFunctionCount > 0) then T.SweepFunctions;
end;

procedure TGocciaValues.RunCleanUps;
var Row: Integer; CleanUp: TGocciaCleanUp; Data: Pointer; U: TEngineUse;
begin
  if FCleaning then Exit;
  { a clean-up may use another engine. What it is for has happened, so it runs on any stack }
  FState.BeginUseAnywhere(U);
  FCleaning := True;
  try
    while FDueFunction <> 0 do
    begin
      Row := FDueFunction - 1;
      FDueFunction := FFunctions[Row].Next;
      CleanUp := FFunctions[Row].CleanUp;
      Data := FFunctions[Row].Data;
      { the row first: whatever the clean-up does, it is not called again }
      FreeFunctionRow(Row);
      if Assigned(CleanUp) then CleanUp(Data);
    end;
  finally
    FState.EndUse(U);
    FCleaning := False;
  end;
end;

procedure TGocciaValues.CleanUpNow(AData: Pointer; ACleanUp: TGocciaCleanUp);
var U: TEngineUse; Was: Boolean;
begin
  if FEnded <> 0 then
  begin
    ACleanUp(AData);
    Exit;
  end;
  FState.BeginUseAnywhere(U);
  Was := FCleaning;
  FCleaning := True;
  try
    ACleanUp(AData);
  finally
    FState.EndUse(U);
    FCleaning := Was;
  end;
end;

procedure TGocciaValues.RunDueCleanUps;
begin
  if FDueFunction <> 0 then RunCleanUps;
end;

procedure TGocciaValues.EndEngine;
var I: Integer; First: TObject;
begin
  if FEnded <> 0 then Exit;
  InterLockedIncrement(FEnded);
  if EngineValues = Self then EngineValues := nil;
  FScopeCount := 0;
  FScopedCount := 0;
  for I := 0 to FFunctionCount - 1 do
    if FFunctions[I].State in [hfLive, hfTied] then MakeDue(I);
  FTied := nil;
  FTiedCount := 0;
  FSettlerCount := 0;
  FCleaning := False;
  { one that raises, though it must not, keeps no other from running; after an engine fault none can be trusted to }
  First := nil;
  while FDueFunction <> 0 do
    try
      RunCleanUps;
    except
      if (ExceptObject is Exception) and IsEngineFault(Exception(ExceptObject)) then
      begin
        First.Free;
        raise;
      end;
      if First = nil then First := TObject(AcquireExceptionObject);
    end;
  if First <> nil then raise First;
end;

initialization
  {$I Goccia.Handles.ThreadState.inc}
  HostRootScanner := @VisitHandles;
  AddGCFinalizeHook(@SweepHostFunctions);

end.
