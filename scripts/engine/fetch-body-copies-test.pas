program FetchBodyCopiesTest;

{ How many times a fetch() POST holds its body while the request starts. The engine's held bytes (its heap, nursery
  included, and the native storage charged to it) are read just before the fetch() call and again inside the
  transport's Fetch, which fetchStart calls with the request: the growth is what starting the request added. It is
  the request's own copy of the body and nothing else of the body's size, for each kind of body: an ArrayBuffer, a
  view of part of one (a typed array and a DataView), a Blob, a string (sent as UTF-8) and URLSearchParams (whose
  text is made first, as a string). fetch() used to copy the body in script and fetchStart copied that again, so a
  start held it twice, or three times for text (the string, its UTF-8 and the request's copy). No collection may
  fall between the two readings: one would free garbage and hide a copy. Also checks the bytes sent (a view's own
  part of its buffer, and UTF-8 with surrogate pairs and unpaired surrogates of each kind, one at the end) and that
  the copy is the request's own: the case changes the caller's buffer after the call, and the transport's bytes
  are compared after the run. Builds against the engine target; prints "Fetch body copies: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils, HTTPClient.Types,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM,
  Goccia.FetchTransport;

type
  TTransport = class(TInterfacedObject, IGocciaFetchTransport)
  public
    Calls: Integer;
    Body: TBytes;
    { the held bytes inside Fetch, less those read just before the fetch() call }
    Growth: Int64;
    { whether a collection ran between the two readings }
    Collected: Boolean;
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

const
  { the body's size: large beside everything else a fetch() call allocates }
  N = 4 * 1024 * 1024;

var
  Before: Int64;
  MinorsBefore, MajorsBefore: Integer;
  Failed: Boolean;

function HeldBytes: Int64;
begin
  Result := HeapUsedBytes + HeapChargedExternalBytes;
end;

{ mark(): the held bytes before the fetch() call }
function MarkNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  Before := HeldBytes;
  MinorsBefore := GCMinorCount;
  MajorsBefore := GCMajorCount;
  AValue := VUndefined;
  Result := True;
end;

procedure TTransport.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
begin
  Growth := HeldBytes - Before;
  Collected := (GCMinorCount <> MinorsBefore) or (GCMajorCount <> MajorsBefore);
  Inc(Calls);
  Body := ARequest.Body;
  AResponder.Fail('the test answers no request');
end;

{ whether Bytes are Prefix, then Expected repeated Repeats times, then Suffix }
function BytesAre(const Bytes: TBytes; const Prefix: RawByteString; const Expected: array of Byte;
  Repeats: Integer; const Suffix: RawByteString): Boolean;
var I, K, P, E: Integer;
begin
  P := Length(Prefix);
  E := P + Length(Expected) * Repeats;
  if Length(Bytes) <> E + Length(Suffix) then Exit(False);
  for I := 0 to P - 1 do
    if Bytes[I] <> Ord(Prefix[I + 1]) then Exit(False);
  for I := 0 to Length(Suffix) - 1 do
    if Bytes[E + I] <> Ord(Suffix[I + 1]) then Exit(False);
  for I := 0 to Repeats - 1 do
    for K := 0 to High(Expected) do
      if Bytes[P + I * Length(Expected) + K] <> Expected[K] then Exit(False);
  Result := True;
end;

{ runs Setup (which defines body, and buf when the case changes it after the call), fetch()es body, and checks the
  request: its bytes are Prefix, then Expected repeated Repeats times, then Suffix, and the start grew the held
  bytes by at least the body and by less than the body plus Extra (what the case holds besides the request's copy)
  and a quarter of it for the call's own small allocations }
procedure Check(const Name, Setup: UnicodeString; const Prefix: RawByteString; const Expected: array of Byte;
  Repeats: Integer; Extra: Int64; const Suffix: RawByteString = '');
var Engine: TGocciaEngine; Transport: TTransport; Keep: IGocciaFetchTransport; R: TGocciaRunResult;
  Err: UnicodeString; Size: Int64;
begin
  Transport := TTransport.Create;
  Keep := Transport;
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test');
    Engine.FetchTransport := Keep;
    if not Engine.PrepareHost(Err) then
    begin
      WriteLn(ErrOutput, 'FAIL ', Name, ': host set-up: ', Err);
      Failed := True;
      Exit;
    end;
    DefineNative(GlobalObj, 'mark', @MarkNative, 0);
    R := Engine.Run('/fetch-body.js', 'const N = ' + IntToStr(N) + ';' + #10 + Setup + #10 +
      'mark();' + #10 +
      'fetch("http://example.test/", { method: "POST", body }).catch(() => {});' + #10 +
      'if (typeof buf !== "undefined") buf.fill(9);');
    Size := Length(Transport.Body);
    if not R.Ok then
      WriteLn(ErrOutput, 'FAIL ', Name, ': ', R.ErrorMessage)
    else if Transport.Collected then
      WriteLn(ErrOutput, 'FAIL ', Name, ': a collection ran between the readings, so the growth hides what it freed')
    else if Transport.Calls <> 1 then
      WriteLn(ErrOutput, 'FAIL ', Name, ': the transport received ', Transport.Calls, ' requests')
    else if not BytesAre(Transport.Body, Prefix, Expected, Repeats, Suffix) then
      WriteLn(ErrOutput, 'FAIL ', Name, ': the request''s ', Size, ' bytes are not the body''s')
    else if (Transport.Growth < Size) or (Transport.Growth >= Size + Extra + Size div 4) then
      WriteLn(ErrOutput, 'FAIL ', Name, ': starting the request grew the held bytes by ', Transport.Growth,
        ' for a body of ', Size, ' (at most ', Size + Extra + Size div 4 - 1, ')')
    else
    begin
      WriteLn('ok   ', Name, ': ', Size, ' bytes sent; starting the request held ', Transport.Growth, ' more');
      Exit;
    end;
    Failed := True;
  finally
    Engine.Free;
  end;
end;

begin
  Failed := False;
  Check('an ArrayBuffer', 'const buf = new Uint8Array(N).fill(7); const body = buf.buffer;', '', [7], N, 0);
  { the bytes around the view differ from its own, so a view read from the wrong place sends other bytes }
  Check('a typed array over part of a buffer',
    'const buf = new Uint8Array(N + 16).fill(1).fill(7, 8, 8 + N); const body = new Uint8Array(buf.buffer, 8, N);',
    '', [7], N, 0);
  Check('a DataView over part of a buffer',
    'const buf = new Uint8Array(N + 16).fill(1).fill(7, 8, 8 + N); const body = new DataView(buf.buffer, 8, N);',
    '', [7], N, 0);
  Check('a Blob', 'const body = new Blob([new Uint8Array(N).fill(7)]);', '', [7], N, 0);
  { the string is the caller's: N / 2 two-byte characters, N bytes of UTF-16 and N of UTF-8 }
  Check('a string', 'const body = "é".repeat(N / 2);', '', [$C3, $A9], N div 2, 0);
  { the form's text is made at the call: URLSearchParams' serializer (prelude/url.js) makes the pair's string and
    joins the pairs into another, each of 2 (N + 2) bytes, beside the request's N + 2. Were the serializer to make
    one string, a UTF-8 copy of the text would fit this allowance again: change it with the serializer }
  Check('URLSearchParams', 'const body = new URLSearchParams({ a: "x".repeat(N) });', 'a=', [$78], N, 4 * (N + 2));
  Check('a string with a surrogate pair and an unpaired surrogate',
    'const body = "a😀b\ud800c".repeat(N / 16);', '',
    [$61, $F0, $9F, $98, $80, $62, $EF, $BF, $BD, $63], N div 16, 0);
  { a lone low surrogate, a low surrogate before a high one, a high one before a high one, a pair, a three-byte
    character, and a lone high surrogate as the string's last code unit (the bound of the writer's pair test) }
  Check('a string ending on an unpaired high surrogate',
    'const body = "\udc00x\udc00\ud800\ud800\udc00\u20ac".repeat(N / 32) + "\ud800";', '',
    [$EF, $BF, $BD, $78, $EF, $BF, $BD, $EF, $BF, $BD, $F0, $90, $80, $80, $E2, $82, $AC], N div 32, 0,
    #$EF#$BF#$BD);
  if Failed then Halt(1);
  WriteLn('Fetch body copies: passed');
end.
