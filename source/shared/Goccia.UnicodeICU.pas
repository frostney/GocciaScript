unit Goccia.UnicodeICU;

{$I Goccia.inc}

interface

type
  TUnicodePropertyRange = record
    Lo: Cardinal;
    Hi: Cardinal;
  end;
  TUnicodePropertyRangeArray = array of TUnicodePropertyRange;

function TryICUGetUnicodePropertyRanges(const AProperty, AValue: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;

implementation

{$IFDEF LAKON}

{ Lakon's WASM lane has no dynamic libraries, so the ICU uset fast
  path can never load there; the embedded UCD tables
  (Goccia.RegExp.UnicodeData) carry Unicode property classification
  alone. Keeping the unit (rather than IFDEF-ing the import out of
  every consumer) preserves TUnicodePropertyRangeArray, the shared
  range type. }
function TryICUGetUnicodePropertyRanges(const AProperty, AValue: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
begin
  Result := False;
  SetLength(ARanges, 0);
end;

{$ELSE}

uses
  Goccia.CriticalSections,
  Goccia.ICU;

const
  ICU_SUCCESS = 0;

type
  TICUErrorCode = LongInt;
  TUChar32 = LongInt;
  PUChar32 = ^TUChar32;

  TUsetOpenEmpty = function: Pointer; cdecl;
  TUsetApplyPropertyAlias = procedure(ASet: Pointer; const AProp: PWideChar;
    APropLength: LongInt; const AValue: PWideChar; AValueLength: LongInt;
    var AStatus: TICUErrorCode); cdecl;
  TUsetGetItemCount = function(ASet: Pointer): LongInt; cdecl;
  TUsetGetItem = function(ASet: Pointer; AItemIndex: LongInt;
    AStart, AEnd: PUChar32; AStr: PWideChar; AStrCapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUsetClose = procedure(ASet: Pointer); cdecl;

var
  FnOpenEmpty: TUsetOpenEmpty;
  FnApplyPropertyAlias: TUsetApplyPropertyAlias;
  FnGetItemCount: TUsetGetItemCount;
  FnGetItem: TUsetGetItem;
  FnClose: TUsetClose;
  LoadAttempted: Boolean;
  LoadSucceeded: Boolean;
  InitLock: TGocciaCriticalSection;

function LoadSymbol(const AName: string; out APtr: Pointer): Boolean;
begin
  APtr := ICUGetProcAddress(AName);
  Result := Assigned(APtr);
end;

function LoadFunctions: Boolean;
var
  S: Pointer;
begin
  Result := False;

  if not ICULibraryAvailable then
    Exit;

  if not LoadSymbol('uset_openEmpty', S) then Exit;
  FnOpenEmpty := TUsetOpenEmpty(S);

  if not LoadSymbol('uset_applyPropertyAlias', S) then Exit;
  FnApplyPropertyAlias := TUsetApplyPropertyAlias(S);

  if not LoadSymbol('uset_getItemCount', S) then Exit;
  FnGetItemCount := TUsetGetItemCount(S);

  if not LoadSymbol('uset_getItem', S) then Exit;
  FnGetItem := TUsetGetItem(S);

  if not LoadSymbol('uset_close', S) then Exit;
  FnClose := TUsetClose(S);

  Result := True;
end;

function TryLoadFunctions: Boolean;
begin
  CriticalSectionEnter(InitLock);
  try
    if not LoadAttempted then
    begin
      LoadSucceeded := LoadFunctions;
      // last: a load that memory ran out in is no answer, and the next use tries again
      LoadAttempted := True;
    end;
    Result := LoadSucceeded;
  finally
    CriticalSectionLeave(InitLock);
  end;
end;

function TryICUGetUnicodePropertyRanges(const AProperty, AValue: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
var
  USet: Pointer;
  Status: TICUErrorCode;
  PropW, ValueW: string;
  ItemCount, I, StringLen, RangeCount: LongInt;
  RangeStart, RangeEnd: TUChar32;
begin
  Result := False;
  SetLength(ARanges, 0);

  if not TryLoadFunctions then
    Exit;

  USet := FnOpenEmpty;
  if not Assigned(USet) then
    Exit;

  try
    Status := 0;
    PropW := string(AProperty);
    ValueW := string(AValue);

    if AValue = '' then
      FnApplyPropertyAlias(USet, PWideChar(PropW), Length(PropW), nil, 0, Status)
    else
      FnApplyPropertyAlias(USet, PWideChar(PropW), Length(PropW),
        PWideChar(ValueW), Length(ValueW), Status);

    if Status > ICU_SUCCESS then
      Exit;

    ItemCount := FnGetItemCount(USet);
    if ItemCount <= 0 then
      Exit;

    SetLength(ARanges, ItemCount);
    RangeCount := 0;

    for I := 0 to ItemCount - 1 do
    begin
      Status := 0;
      RangeStart := 0;
      RangeEnd := 0;
      StringLen := FnGetItem(USet, I, @RangeStart, @RangeEnd, nil, 0, Status);

      if StringLen > 0 then
        Continue;

      ARanges[RangeCount].Lo := Cardinal(RangeStart);
      ARanges[RangeCount].Hi := Cardinal(RangeEnd);
      Inc(RangeCount);
    end;

    SetLength(ARanges, RangeCount);
    Result := RangeCount > 0;
  finally
    FnClose(USet);
  end;
end;

initialization
  CriticalSectionInit(InitLock);
  LoadAttempted := False;
  LoadSucceeded := False;

finalization
  CriticalSectionDone(InitLock);

{$ENDIF}

end.
