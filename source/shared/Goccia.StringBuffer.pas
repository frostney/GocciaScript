unit Goccia.StringBuffer;

{$I Goccia.inc}

interface

const
  DEFAULT_CAPACITY = 64;

type
  TStringBuffer = record
  private
    FData: UnicodeString;
    FLen: Integer;
    FCap: Integer;
    function GetLength: Integer; {$IFDEF FPC}inline;{$ENDIF}
    { for ALength characters more, 0 when a string cannot be that long }
    function CapacityFor(const ALength: Integer): Integer;
    procedure GrowFor(const ALength: Integer);
  public
    class function Create(const ACapacity: Integer = DEFAULT_CAPACITY): TStringBuffer; static; {$IFDEF FPC}inline;{$ENDIF}
    procedure Append(const S: UnicodeString); {$IFDEF FPC}inline;{$ENDIF}
    { the bytes that the buffer takes more once ALength characters are appended; more than any memory has when a string
      cannot be that long, which Append raises EOutOfMemory for }
    function GrowthFor(const ALength: Integer): Int64;
    procedure AppendChar(const C: WideChar); {$IFDEF FPC}inline;{$ENDIF}
    // Replaces the character at AIndex, which counts from 1.
    procedure ReplaceChar(const AIndex: Integer; const C: WideChar);
    { S and the platform's line break (sLineBreak) }
    procedure AppendLine(const S: UnicodeString);
    procedure Clear; {$IFDEF FPC}inline;{$ENDIF}
    function ToString: UnicodeString; {$IFDEF FPC}inline;{$ENDIF}
    property Length: Integer read GetLength;
  end;

implementation

uses
  SysUtils;

class function TStringBuffer.Create(const ACapacity: Integer): TStringBuffer;
begin
  Result.FLen := 0;
  if ACapacity > 0 then
    Result.FCap := ACapacity
  else
    Result.FCap := DEFAULT_CAPACITY;
  SetLength(Result.FData, Result.FCap);
end;

procedure TStringBuffer.AppendChar(const C: WideChar);
begin
  if FLen >= FCap then
    GrowFor(1);
  Inc(FLen);
  FData[FLen] := C;
end;

procedure TStringBuffer.ReplaceChar(const AIndex: Integer;
  const C: WideChar);
begin
  FData[AIndex] := C;
end;

function TStringBuffer.CapacityFor(const ALength: Integer): Integer;
var
  Capacity, Needed: Int64;
begin
  Needed := Int64(FLen) + ALength;
  if Needed > High(Integer) then
    Exit(0);
  Capacity := FCap;
  while Capacity < Needed do
    Capacity := Capacity * 2;
  if Capacity > High(Integer) then
    Capacity := High(Integer);
  Result := Capacity;
end;

procedure TStringBuffer.GrowFor(const ALength: Integer);
var
  Capacity: Integer;
begin
  Capacity := CapacityFor(ALength);
  if Capacity = 0 then
    raise EOutOfMemory.Create('A string cannot be this long');
  SetLength(FData, Capacity);
  FCap := Capacity;
end;

function TStringBuffer.GrowthFor(const ALength: Integer): Int64;
var
  Capacity: Integer;
begin
  Capacity := CapacityFor(ALength);
  if Capacity = 0 then
    Exit(High(Int64) div 4);
  Result := Int64(Capacity - FCap) * SizeOf(WideChar);
end;

procedure TStringBuffer.Append(const S: UnicodeString);
var
  SLen: Integer;
begin
  SLen := System.Length(S);
  if SLen = 0 then Exit;
  if SLen > FCap - FLen then
    GrowFor(SLen);
  Move(S[1], FData[FLen + 1], SLen * SizeOf(WideChar));
  Inc(FLen, SLen);
end;

procedure TStringBuffer.AppendLine(const S: UnicodeString);
begin
  Append(S);
  Append(sLineBreak);
end;

procedure TStringBuffer.Clear;
begin
  FLen := 0;
end;

function TStringBuffer.ToString: UnicodeString;
begin
  Result := Copy(FData, 1, FLen);
end;

function TStringBuffer.GetLength: Integer;
begin
  Result := FLen;
end;

end.
