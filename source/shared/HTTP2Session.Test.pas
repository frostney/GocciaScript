program HTTP2Session.Test;

{ The client's side of an HTTP/2 connection against frames written by hand: what
  it sends, what it makes of a response, and what it does with frames a server
  must not send. }

{$I Goccia.inc}

uses
  Math,
  SysUtils,

  TestingPascalLibrary,

  HPACK,
  HTTP2Session,
  HTTPTypes;

const
  HEADER_MAXIMUM = 4096;
  BODY_MAXIMUM = 4 * 1024 * 1024;
  FRAME_HEADER_BYTES = 9;
  PREFACE_BYTES = 24;

  FRAME_DATA = 0;
  FRAME_HEADERS = 1;
  FRAME_PRIORITY = 2;
  FRAME_RESET = 3;
  FRAME_SETTINGS = 4;
  FRAME_PUSH = 5;
  FRAME_PING = 6;
  FRAME_GOAWAY = 7;
  FRAME_WINDOW = 8;
  FRAME_CONTINUATION = 9;
  FRAME_UNKNOWN = $FA;

  END_STREAM = $01;
  ACKNOWLEDGED = $01;
  END_HEADERS = $04;
  PADDED = $08;
  WITH_PRIORITY = $20;

  { a field block of one ':status: 200' }
  STATUS_200 = '88';
  { the text ok }
  OK_HEX = '6f6b';

type
  TSessionTests = class(TTestSuite)
  private
    FSession: THTTP2Session;
    { Sends the session AFrames, and returns what it answers as text. }
    function Exchange(const AFrames: string): string;
    { A session past the settings, with nothing left to send. }
    procedure StartSession;
    { StartSession and one request, whose frames are taken. }
    function StartRequest(const AMethod: string = 'GET'): THTTP2Stream;
    { How a request ends that the server answers with AFrames. }
    function OutcomeOf(const AFrames: string;
      const AMethod: string = 'GET'): string;
    { The error code of the GOAWAY frame AFrames make the session send, or
      'open'. }
    function RefusalOf(const AFrames: string): string;
    procedure TestConnectionStart;
    procedure TestRequest;
    procedure TestResponse;
    procedure TestResponseInPieces;
    procedure TestInterimResponsesAndTrailers;
    procedure TestResponsesWithoutABody;
    procedure TestHeaderBlockInParts;
    procedure TestStreamsTakeTurns;
    procedure TestRequestBodyKeepsToTheWindows;
    procedure TestServerChangesTheWindow;
    procedure TestResponseWindowsGrow;
    procedure TestWrongResponses;
    procedure TestLimits;
    procedure TestResets;
    procedure TestGoAway;
    procedure TestStreamLimit;
    procedure TestClosedStream;
    procedure TestAnswersToTheConnection;
    procedure TestWrongFrames;
    procedure TestEmptyFrames;
    procedure TestEndConnection;
    procedure TestAnswerBeforeTheRequestIsSent;
    procedure TestDamage;
  protected
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

function FromHex(const AHex: string): TBytes;
var
  Index: Integer;
begin
  Result := nil;
  SetLength(Result, Length(AHex) div 2);
  for Index := 0 to High(Result) do
    Result[Index] := StrToInt('$' + Copy(AHex, Index * 2 + 1, 2));
end;

function ToHex(const ABytes: TBytes): string;
var
  Value: Byte;
begin
  Result := '';
  for Value in ABytes do
    Result := Result + LowerCase(IntToHex(Value, 2));
end;

function AsText(const ABytes: TBytes): string;
var
  Value: Byte;
begin
  Result := '';
  for Value in ABytes do
    Result := Result + Char(Value);
end;

{ A frame in hexadecimal. }
function Frame(const AKind, AFlags, AIdentifier: Integer;
  const APayload: string = ''): string;
begin
  Result := LowerCase(IntToHex(Length(APayload) div 2, 6) +
    IntToHex(AKind, 2) + IntToHex(AFlags, 2) + IntToHex(AIdentifier, 8)) +
    APayload;
end;

function Number(const AValue: Int64): string;
begin
  Result := LowerCase(IntToHex(AValue, 8));
end;

function Setting(const ASetting: Integer; const AValue: Int64): string;
begin
  Result := IntToHex(ASetting, 4) + Number(AValue);
end;

function Zeros(const ACount: Integer): string;
begin
  Result := StringOfChar('0', ACount * 2);
end;

{ A header block of AFields, written as 'name: value|name: value'. }
function Block(const AFields: string): string;
var
  ColonAt: Integer;
  Field: string;
  Headers: THTTPHeaders;
begin
  Headers := nil;
  for Field in AFields.Split(['|']) do
  begin
    ColonAt := Pos(':', Field, 2);
    SetLength(Headers, Length(Headers) + 1);
    Headers[High(Headers)].Name := Copy(Field, 1, ColonAt - 1);
    Headers[High(Headers)].Value := Copy(Field, ColonAt + 2, Length(Field));
  end;
  Result := ToHex(EncodeHPACK(Headers));
end;

{ Frames as 'kind stream flags payload;', with a long payload's size in place of
  it. }
function DescribeFrames(const ABytes: TBytes): string;
const
  NAMES: array[0..9] of string = ('DATA', 'HEADERS', 'PRIORITY', 'RESET',
    'SETTINGS', 'PUSH', 'PING', 'GOAWAY', 'WINDOW', 'CONTINUATION');
  SHOWN_BYTES = 8;
var
  Offset, Size: Integer;
begin
  Result := '';
  Offset := 0;
  while Offset < Length(ABytes) do
  begin
    Size := ABytes[Offset] shl 16 or ABytes[Offset + 1] shl 8 or
      ABytes[Offset + 2];
    Result := Result + Format('%s %d %d ', [NAMES[ABytes[Offset + 3]],
      ABytes[Offset + 7] shl 8 or ABytes[Offset + 8], ABytes[Offset + 4]]);
    if Size <= SHOWN_BYTES then
      Result := Result + ToHex(Copy(ABytes, Offset + FRAME_HEADER_BYTES, Size))
    else
      Result := Result + Format('(%d)', [Size]);
    Result := Result + ';';
    Inc(Offset, FRAME_HEADER_BYTES + Size);
  end;
end;

function Fields(const AHeaders: THTTPHeaders): string;
var
  Header: THTTPHeader;
begin
  Result := '';
  for Header in AHeaders do
    Result := Result + Header.Name + ': ' + Header.Value + '|';
end;

{ A finished stream's response or error. }
function Outcome(const AStream: THTTP2Stream): string;
begin
  if not AStream.IsFinished then
    Exit('waiting');
  if AStream.Error <> '' then
    Result := AStream.Error
  else
    Result := Format('%d %s%s', [AStream.StatusCode,
      Fields(AStream.ResponseHeaders), AsText(AStream.ResponseBody)]);
  if AStream.IsRefused then
    Result := Result + ' (refused)';
end;

function Request(const AMethod: string = 'GET';
  const ABody: TBytes = nil): THTTP2Request;
begin
  Result := Default(THTTP2Request);
  Result.Method := AMethod;
  Result.Scheme := 'https';
  Result.Authority := 'example.com';
  Result.Path := '/';
  Result.Body := ABody;
  Result.MaximumResponseBytes := BODY_MAXIMUM;
end;

{ TSessionTests }

procedure TSessionTests.AfterEach;
begin
  FreeAndNil(FSession);
end;

function TSessionTests.Exchange(const AFrames: string): string;
var
  Bytes: TBytes;
begin
  Bytes := FromHex(AFrames);
  FSession.Receive(Bytes, Length(Bytes));
  Result := '';
  repeat
    Bytes := FSession.TakeOutput;
    Result := Result + DescribeFrames(Bytes);
  until Length(Bytes) = 0;
end;

procedure TSessionTests.StartSession;
begin
  FSession.Free;
  FSession := THTTP2Session.Create(HEADER_MAXIMUM);
  FSession.TakeOutput;
  Exchange(Frame(FRAME_SETTINGS, 0, 0));
end;

function TSessionTests.StartRequest(const AMethod: string): THTTP2Stream;
begin
  StartSession;
  Result := FSession.OpenStream(Request(AMethod));
  Exchange('');
end;

function TSessionTests.OutcomeOf(const AFrames, AMethod: string): string;
var
  Stream: THTTP2Stream;
begin
  Stream := StartRequest(AMethod);
  Exchange(AFrames);
  Result := Outcome(Stream);
end;

function TSessionTests.RefusalOf(const AFrames: string): string;
const
  GOAWAY_START = 'GOAWAY 0 0 00000000';
var
  Answer: string;
  FoundAt: Integer;
begin
  StartRequest;
  Answer := Exchange(AFrames);
  FoundAt := Pos(GOAWAY_START, Answer);
  if FoundAt = 0 then
    Exit('open');
  Result := IntToStr(StrToInt('$' +
    Copy(Answer, FoundAt + Length(GOAWAY_START), 8)));
  { nothing is read or sent after it }
  if (FSession.Error = '') or not FSession.IsEnding or
     (Exchange(Frame(FRAME_PING, 0, 0, Zeros(8))) <> '') then
    Result := Result + ' but not ended';
end;

procedure TSessionTests.TestConnectionStart;
var
  Bytes: TBytes;
begin
  FSession := THTTP2Session.Create(HEADER_MAXIMUM);
  Bytes := FSession.TakeOutput;
  Expect<string>(AsText(Copy(Bytes, 0, PREFACE_BYTES)))
    .ToBe('PRI * HTTP/2.0'#13#10#13#10'SM'#13#10#13#10);
  { no pushed responses, windows of 1 MiB for a stream and 16 MiB in all, and
    the limit of a header block }
  Expect<string>(ToHex(Copy(Bytes, PREFACE_BYTES, Length(Bytes)))).ToBe(
    LowerCase(Frame(FRAME_SETTINGS, 0, 0, Setting(2, 0) +
      Setting(4, 1024 * 1024) + Setting(6, HEADER_MAXIMUM)) +
    Frame(FRAME_WINDOW, 0, 0, Number(16 * 1024 * 1024 - 65535))));
  Expect<Integer>(Length(FSession.TakeOutput)).ToBe(0);
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, 0, 0))).ToBe('SETTINGS 0 1 ;');
  Expect<Boolean>(FSession.CanOpenStream).ToBe(True);
end;

procedure TSessionTests.TestRequest;
var
  Asked: THTTP2Request;
  Bytes: TBytes;
  Decoder: THPACKDecoder;
  Decoded: THTTPHeaders;
  Stream: THTTP2Stream;

  procedure AddHeader(const AName, AValue: string);
  begin
    SetLength(Asked.Headers, Length(Asked.Headers) + 1);
    Asked.Headers[High(Asked.Headers)].Name := AName;
    Asked.Headers[High(Asked.Headers)].Value := AValue;
  end;

begin
  StartSession;
  Asked := Request('POST', TBytes.Create(1, 2, 3));
  AddHeader('Accept', '*/*');
  AddHeader('Host', 'other.example');
  AddHeader('Connection', 'close');
  AddHeader('Transfer-Encoding', 'chunked');
  AddHeader('TE', 'gzip');
  AddHeader('te', 'trailers');
  AddHeader('X-Name', ' value ');
  Stream := FSession.OpenStream(Asked);
  Expect<Int64>(Stream.SentNanoseconds).ToBe(0);
  Bytes := FSession.TakeOutput;
  Expect<Boolean>(Stream.SentNanoseconds > 0).ToBe(True);
  Expect<string>(Fields(Stream.RequestHeaders)).ToBe(':method: POST|' +
    ':scheme: https|:authority: example.com|:path: /|accept: */*|' +
    'te: trailers|x-name: value|');

  Expect<string>(DescribeFrames(Bytes)).ToBe(Format(
    'HEADERS 1 4 (%d);DATA 1 1 010203;', [Stream.RequestHeaderBytes]));
  Bytes := Copy(Bytes, FRAME_HEADER_BYTES, Stream.RequestHeaderBytes);
  Decoder := THPACKDecoder.Create;
  try
    Expect<Boolean>(Decoder.Decode(Bytes, HEADER_MAXIMUM, Decoded))
      .ToBe(True);
    Expect<string>(Fields(Decoded)).ToBe(Fields(Stream.RequestHeaders));
  finally
    Decoder.Free;
  end;
  { the first block gives up the server's table }
  Expect<Integer>(Bytes[0]).ToBe($20);

  { a request without a body ends with its header block }
  Stream := FSession.OpenStream(Request);
  Expect<string>(Exchange('')).ToBe(Format('HEADERS 3 5 (%d);',
    [Stream.RequestHeaderBytes]));

  { a header block larger than a frame }
  Asked := Request;
  AddHeader('x-long', StringOfChar('v', 20000));
  Stream := FSession.OpenStream(Asked);
  Expect<string>(Exchange('')).ToBe(Format(
    'HEADERS 5 1 (16384);CONTINUATION 5 4 (%d);',
    [Stream.RequestHeaderBytes - 16384]));
end;

procedure TSessionTests.TestResponse;
var
  Stream: THTTP2Stream;
begin
  Stream := StartRequest;
  Exchange(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 200|content-type: text/plain|x-spaced:  a b ')));
  Expect<Boolean>(Stream.IsFinished).ToBe(False);
  Expect<Integer>(Stream.StatusCode).ToBe(200);
  Expect<Boolean>(Stream.AnsweredNanoseconds > 0).ToBe(True);
  Expect<Boolean>(Stream.ResponseHeaderBytes > 20).ToBe(True);
  Exchange(Frame(FRAME_DATA, 0, 1, OK_HEX));
  Exchange(Frame(FRAME_DATA, PADDED, 1, '03' + OK_HEX + Zeros(3)));
  Expect<string>(Outcome(Stream)).ToBe('waiting');
  Expect<string>(Exchange(Frame(FRAME_DATA, END_STREAM, 1))).ToBe('');
  Expect<string>(Outcome(Stream)).ToBe(
    '200 content-type: text/plain|x-spaced: a b|okok');
  Expect<Boolean>(Stream.FinishedNanoseconds >= Stream.AnsweredNanoseconds)
    .ToBe(True);
  FSession.CloseStream(Stream);
  Expect<string>(Exchange('')).ToBe('');
end;

procedure TSessionTests.TestResponseInPieces;
var
  Bytes: TBytes;
  Index, Size: Integer;
  Stream: THTTP2Stream;
  Wrong: string;
begin
  Wrong := '';
  Bytes := FromHex(Frame(FRAME_PING, 0, 0, Zeros(8)) +
    Frame(FRAME_HEADERS, 0, 1, STATUS_200) +
    Frame(FRAME_CONTINUATION, END_HEADERS, 1, Block('x-a: b')) +
    Frame(FRAME_DATA, 0, 1, OK_HEX) + Frame(FRAME_DATA, END_STREAM, 1, '21'));
  for Size := 1 to Length(Bytes) do
  begin
    Stream := StartRequest;
    Index := 0;
    while Index < Length(Bytes) do
    begin
      FSession.Receive(Copy(Bytes, Index, Size),
        Min(Size, Length(Bytes) - Index));
      Inc(Index, Size);
    end;
    if Outcome(Stream) <> '200 x-a: b|ok!' then
      Wrong := Format('in pieces of %d bytes: %s', [Size, Outcome(Stream)]);
  end;
  Expect<string>(Wrong).ToBe('');
end;

procedure TSessionTests.TestInterimResponsesAndTrailers;
begin
  Expect<string>(OutcomeOf(
    Frame(FRAME_HEADERS, END_HEADERS, 1, Block(':status: 103|link: </a>')) +
    Frame(FRAME_HEADERS, END_HEADERS, 1, Block(':status: 100')) +
    Frame(FRAME_HEADERS, END_HEADERS, 1, Block(':status: 200|x-a: b')) +
    Frame(FRAME_DATA, 0, 1, OK_HEX) +
    Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1, Block('x-sum: 1'))))
    .ToBe('200 x-a: b|ok');
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    Block(':status: 103')))).ToBe('Invalid HTTP response: no final status');
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200) +
    Frame(FRAME_HEADERS, END_HEADERS, 1, Block('x-sum: 1'))))
    .ToBe('Invalid HTTP response: a second header block');
end;

procedure TSessionTests.TestResponsesWithoutABody;
begin
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    STATUS_200))).ToBe('200 ');
  { the length is the one a GET would have }
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    Block(':status: 200|content-length: 5')), 'HEAD'))
    .ToBe('200 content-length: 5|');
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    Block(':status: 304|content-length: 5')))).ToBe('304 content-length: 5|');
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 204')) + Frame(FRAME_DATA, END_STREAM, 1))).ToBe('204 ');
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 204')) + Frame(FRAME_DATA, END_STREAM, 1, OK_HEX)))
    .ToBe('Invalid HTTP response: data without a place in it');
end;

procedure TSessionTests.TestHeaderBlockInParts;
var
  Fields: string;
begin
  Fields := Block(':status: 200|x-a: b');
  Expect<string>(OutcomeOf(
    Frame(FRAME_HEADERS, END_STREAM or PADDED or WITH_PRIORITY, 1,
      '02' + Zeros(5) + Copy(Fields, 1, 4) + Zeros(2)) +
    Frame(FRAME_CONTINUATION, 0, 1) +
    Frame(FRAME_CONTINUATION, 0, 1, Copy(Fields, 5, 2)) +
    Frame(FRAME_CONTINUATION, END_HEADERS, 1,
      Copy(Fields, 7, Length(Fields))))).ToBe('200 x-a: b|');
end;

procedure TSessionTests.TestStreamsTakeTurns;
var
  First, Second: THTTP2Stream;
begin
  First := StartRequest;
  Second := FSession.OpenStream(Request);
  Exchange(Frame(FRAME_HEADERS, END_HEADERS, 3, STATUS_200) +
    Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200) +
    Frame(FRAME_DATA, 0, 1, '61') + Frame(FRAME_DATA, 0, 3, '62') +
    Frame(FRAME_DATA, END_STREAM, 1, '63') +
    Frame(FRAME_DATA, END_STREAM, 3, '64'));
  Expect<string>(Outcome(First)).ToBe('200 ac');
  Expect<string>(Outcome(Second)).ToBe('200 bd');
end;

procedure TSessionTests.TestRequestBodyKeepsToTheWindows;
var
  Body: TBytes;
  First, Second: THTTP2Stream;
begin
  StartSession;
  Body := nil;
  SetLength(Body, 70000);
  First := FSession.OpenStream(Request('PUT', Body));
  Expect<string>(Exchange('')).ToBe(Format('HEADERS 1 4 (%d);' +
    'DATA 1 0 (16384);DATA 1 0 (16384);DATA 1 0 (16384);DATA 1 0 (16383);',
    [First.RequestHeaderBytes]));
  Expect<Int64>(First.SentNanoseconds).ToBe(0);
  { the stream's window alone is not enough }
  Expect<string>(Exchange(Frame(FRAME_WINDOW, 0, 1, Number(100000)))).ToBe('');
  Expect<string>(Exchange(Frame(FRAME_WINDOW, 0, 0, Number(3))))
    .ToBe('DATA 1 0 000000;');
  Expect<string>(Exchange(Frame(FRAME_WINDOW, 0, 0, Number(10000))))
    .ToBe('DATA 1 1 (4462);');
  Expect<Boolean>(First.SentNanoseconds > 0).ToBe(True);
  { two bodies share the connection's window, a frame each in turn }
  Exchange(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1, STATUS_200) +
    Frame(FRAME_SETTINGS, 0, 0, Setting(4, 0)) +
    Frame(FRAME_WINDOW, 0, 0, Number(100000)));
  SetLength(Body, 20000);
  First := FSession.OpenStream(Request('PUT', Body));
  Second := FSession.OpenStream(Request('PUT', Body));
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting(4, 65535))))
    .ToBe(Format('HEADERS 3 4 (%d);HEADERS 5 4 (%d);SETTINGS 0 1 ;' +
    'DATA 3 0 (16384);DATA 5 0 (16384);DATA 3 1 (3616);DATA 5 1 (3616);',
    [First.RequestHeaderBytes, Second.RequestHeaderBytes]));
  Expect<Boolean>(Second.SentNanoseconds > 0).ToBe(True);
end;

procedure TSessionTests.TestServerChangesTheWindow;
var
  Body: TBytes;
  Stream: THTTP2Stream;
begin
  StartSession;
  Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting(4, 10)));
  Body := nil;
  SetLength(Body, 12);
  Stream := FSession.OpenStream(Request('PUT', Body));
  Expect<string>(Exchange('')).ToBe(Format('HEADERS 1 4 (%d);DATA 1 0 (10);',
    [Stream.RequestHeaderBytes]));
  { the window is 6 below zero, then 1 above }
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting(4, 4))))
    .ToBe('SETTINGS 0 1 ;');
  Expect<string>(Exchange(Frame(FRAME_WINDOW, 0, 1, Number(6)))).ToBe('');
  Expect<string>(Exchange(Frame(FRAME_WINDOW, 0, 1, Number(1))))
    .ToBe('DATA 1 0 00;');
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting(4, 5))))
    .ToBe('SETTINGS 0 1 ;DATA 1 1 00;');

  { a finished stream has no window that could grow too large }
  Stream := StartRequest;
  Exchange(Frame(FRAME_WINDOW, 0, 1, Number(1)) +
    Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1, STATUS_200));
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, 0, 0,
    Setting(4, $7FFFFFFF)))).ToBe('SETTINGS 0 1 ;');
  Expect<string>(Outcome(Stream)).ToBe('200 ');
end;

procedure TSessionTests.TestResponseWindowsGrow;
const
  CHUNK = 16384;
  CHUNKS = 160;
var
  Answers: string;
  Index: Integer;
  Stream: THTTP2Stream;
begin
  Stream := StartRequest;
  Exchange(Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200));
  Answers := '';
  for Index := 1 to CHUNKS do
    Answers := Answers + Exchange(Frame(FRAME_DATA, 0, 1, Zeros(CHUNK)));
  { half of the stream's 1 MiB each time, and half of the connection's 16 MiB
    not yet }
  Expect<string>(Answers).ToBe('WINDOW 1 0 00080000;WINDOW 1 0 00080000;' +
    'WINDOW 1 0 00080000;WINDOW 1 0 00080000;WINDOW 1 0 00080000;');
  Exchange(Frame(FRAME_DATA, END_STREAM, 1));
  Expect<Integer>(Length(Stream.ResponseBody)).ToBe(CHUNK * CHUNKS);

  { the connection's window counts what is sent to a closed stream }
  FSession.CloseStream(Stream);
  Answers := '';
  for Index := CHUNKS + 1 to 512 do
    Answers := Answers + Exchange(Frame(FRAME_DATA, 0, 1, Zeros(CHUNK)));
  Expect<string>(Answers).ToBe('WINDOW 0 0 00800000;');
end;

procedure TSessionTests.TestWrongResponses;
const
  FIELD_ERROR = 'Invalid HTTP response: a header field HTTP/2 does not allow';
  LENGTH_ERROR = 'Invalid HTTP response: malformed Content-Length';
  SHORT_ERROR = 'HTTP response body ended before its declared length';
  LONG_ERROR = 'HTTP response body is longer than its declared length';

  function Head(const AFields: string): string;
  begin
    Result := OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
      Block(AFields)));
  end;

begin
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1)))
    .ToBe('Invalid HTTP response: no status');
  Expect<string>(Head('x-a: b|:status: 200'))
    .ToBe('Invalid HTTP response: no status');
  Expect<string>(Head(':status: 200|:status: 200')).ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 2000'))
    .ToBe('Invalid HTTP response: a status that is none');
  Expect<string>(Head(':status: +20'))
    .ToBe('Invalid HTTP response: a status that is none');
  Expect<string>(Head(':status: 099'))
    .ToBe('Invalid HTTP response: a status that is none');
  Expect<string>(Head(':status: 101'))
    .ToBe('Invalid HTTP response: a status that is none');
  Expect<string>(Head(':status: 200|X-A: b')).ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 200|x a: b')).ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 200|x-a: b'#10'c')).ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 200|x-a: b'#0'c')).ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 200|connection: close')).ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 200|transfer-encoding: chunked'))
    .ToBe(FIELD_ERROR);
  Expect<string>(Head(':status: 200|content-length: -1')).ToBe(LENGTH_ERROR);
  Expect<string>(Head(':status: 200|content-length: ')).ToBe(LENGTH_ERROR);
  Expect<string>(Head(':status: 200|content-length: 9999999999999999999'))
    .ToBe(Format('HTTP response body exceeds %d byte limit',
      [BODY_MAXIMUM]));
  Expect<string>(Head(':status: 200|content-length: 0|content-length: 1'))
    .ToBe(LENGTH_ERROR);
  Expect<string>(Head(':status: 200|content-length: 0|content-length: 0'))
    .ToBe('200 content-length: 0|content-length: 0|');
  Expect<string>(Head(':status: 200|content-length: 1')).ToBe(SHORT_ERROR);
  { it ends as soon as it is too long }
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 200|content-length: 3')) +
    Frame(FRAME_DATA, 0, 1, OK_HEX) + Frame(FRAME_DATA, 0, 1, OK_HEX)))
    .ToBe(LONG_ERROR);
  Expect<string>(OutcomeOf(Frame(FRAME_DATA, END_STREAM, 1, OK_HEX)))
    .ToBe('Invalid HTTP response: data without a place in it');
  { the server hears about it, and the connection goes on }
  StartRequest;
  Expect<string>(Exchange(Frame(FRAME_DATA, END_STREAM, 1, OK_HEX)))
    .ToBe('RESET 1 0 00000001;');
  Expect<Boolean>(FSession.CanOpenStream).ToBe(True);
end;

procedure TSessionTests.TestLimits;
const
  ADDED_FIELD = '4003782d610162';
var
  Limited: THTTP2Request;
  Stream: THTTP2Stream;

  function LimitedOutcome(const AFrames: string): string;
  var
    Stream: THTTP2Stream;
  begin
    StartSession;
    Stream := FSession.OpenStream(Limited);
    Exchange('');
    Exchange(AFrames);
    Result := Outcome(Stream);
  end;

begin
  Limited := Request;
  Limited.MaximumResponseBytes := 3;
  Expect<string>(LimitedOutcome(Frame(FRAME_HEADERS, END_HEADERS, 1,
    STATUS_200) + Frame(FRAME_DATA, END_STREAM, 1, '616263'))).ToBe('200 abc');
  Expect<string>(LimitedOutcome(Frame(FRAME_HEADERS, END_HEADERS, 1,
    STATUS_200) + Frame(FRAME_DATA, 0, 1, OK_HEX) +
    Frame(FRAME_DATA, 0, 1, OK_HEX)))
    .ToBe('HTTP response body exceeds 3 byte limit');
  { before a byte of it arrived }
  Expect<string>(LimitedOutcome(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 200|content-length: 4'))))
    .ToBe('HTTP response body exceeds 3 byte limit');

  { a header block, whose size as it arrives also ends the connection }
  Expect<string>(RefusalOf(Frame(FRAME_HEADERS, 0, 1, Zeros(4000)) +
    Frame(FRAME_CONTINUATION, 0, 1, Zeros(97)))).ToBe('11');
  Stream := StartRequest;
  Expect<string>(Exchange(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 200|x-long: ' + StringOfChar('v', 4000)) + ADDED_FIELD)))
    .ToBe('RESET 1 0 00000008;');
  Expect<string>(Outcome(Stream)).ToBe(
    Format('HTTP response exceeds %d byte limit', [HEADER_MAXIMUM]));
  { the next response names a field it added }
  Stream := FSession.OpenStream(Request);
  Exchange(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 3,
    STATUS_200 + 'be'));
  Expect<string>(Outcome(Stream)).ToBe('200 x-a: b|');
end;

procedure TSessionTests.TestResets;
begin
  Expect<string>(OutcomeOf(Frame(FRAME_RESET, 0, 1, Number(2))))
    .ToBe('HTTP/2 stream reset by the server: INTERNAL_ERROR');
  Expect<string>(OutcomeOf(Frame(FRAME_RESET, 0, 1, Number(7))))
    .ToBe('HTTP/2 stream reset by the server: REFUSED_STREAM (refused)');
  Expect<string>(OutcomeOf(Frame(FRAME_RESET, 0, 1, Number($FFFFFFFF))))
    .ToBe('HTTP/2 stream reset by the server: error 4294967295');
  { a whole response stays one }
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    STATUS_200) + Frame(FRAME_RESET, 0, 1, Number(0)))).ToBe('200 ');
  { a server that began to answer did something with the request }
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200) +
    Frame(FRAME_RESET, 0, 1, Number(7))))
    .ToBe('HTTP/2 stream reset by the server: REFUSED_STREAM');
  Expect<string>(OutcomeOf(Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 103')) + Frame(FRAME_GOAWAY, 0, 0, Zeros(8))))
    .ToBe('HTTP/2 connection closed by the server: NO_ERROR');
end;

procedure TSessionTests.TestGoAway;
var
  First, Second: THTTP2Stream;
begin
  First := StartRequest;
  Second := FSession.OpenStream(Request);
  Exchange(Frame(FRAME_GOAWAY, 0, 0, Number($7FFFFFFF) + Number(0)));
  Expect<Boolean>(FSession.IsEnding).ToBe(True);
  Expect<Boolean>(FSession.CanOpenStream).ToBe(False);
  Expect<string>(FSession.Error).ToBe('');
  Expect<string>(Outcome(Second)).ToBe('waiting');
  Exchange(Frame(FRAME_GOAWAY, 0, 0, Number(1) + Number(11) + '6d6f7265'));
  Expect<string>(Outcome(Second)).ToBe(
    'HTTP/2 connection closed by the server: ENHANCE_YOUR_CALM (refused)');
  Exchange(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1, STATUS_200));
  Expect<string>(Outcome(First)).ToBe('200 ');
end;

procedure TSessionTests.TestStreamLimit;
var
  Stream: THTTP2Stream;
begin
  StartSession;
  Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting(3, 1)));
  Stream := FSession.OpenStream(Request);
  Expect<Boolean>(FSession.CanOpenStream).ToBe(False);
  Expect<Boolean>(FSession.IsEnding).ToBe(False);
  Exchange(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1, STATUS_200));
  Expect<Boolean>(FSession.CanOpenStream).ToBe(True);
  FSession.CloseStream(Stream);
  Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting(3, 0)));
  Expect<Boolean>(FSession.CanOpenStream).ToBe(False);

  { what an earlier connection said holds until the settings arrive }
  FreeAndNil(FSession);
  FSession := THTTP2Session.Create(HEADER_MAXIMUM);
  FSession.ExpectStreamsMaximum(0);
  Expect<Boolean>(FSession.CanOpenStream).ToBe(True);
  FSession.OpenStream(Request);
  Expect<Boolean>(FSession.CanOpenStream).ToBe(False);
  FSession.TakeOutput;
  Exchange(Frame(FRAME_SETTINGS, 0, 0));
  Expect<Boolean>(FSession.CanOpenStream).ToBe(True);
  FSession.ExpectStreamsMaximum(1);
  Expect<Boolean>(FSession.CanOpenStream).ToBe(True);
end;

procedure TSessionTests.TestClosedStream;
var
  Stream: THTTP2Stream;
begin
  Stream := StartRequest;
  FSession.CloseStream(Stream);
  Expect<string>(Exchange('')).ToBe('RESET 1 0 00000008;');
  { what the server had sent before it read that: its header block still adds
    to the table, which the next response names }
  Stream := FSession.OpenStream(Request);
  Exchange('');
  Expect<string>(Exchange(
    Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200 + '4003782d610162') +
    Frame(FRAME_DATA, 0, 1, OK_HEX) + Frame(FRAME_WINDOW, 0, 1, Number(1)) +
    Frame(FRAME_RESET, 0, 1, Number(0)) +
    Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 3, STATUS_200 + 'be')))
    .ToBe('');
  Expect<string>(Outcome(Stream)).ToBe('200 x-a: b|');
end;

procedure TSessionTests.TestAnswersToTheConnection;
begin
  StartRequest;
  Expect<string>(Exchange(Frame(FRAME_PING, 0, 0, '0102030405060708')))
    .ToBe('PING 0 1 0102030405060708;');
  Expect<string>(Exchange(Frame(FRAME_PING, ACKNOWLEDGED, 0, Zeros(8))))
    .ToBe('');
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, ACKNOWLEDGED, 0))).ToBe('');
  { a setting and a frame nobody knows, and a priority }
  Expect<string>(Exchange(Frame(FRAME_SETTINGS, 0, 0, Setting($FAFA, 1) +
    Setting(5, 16777215)))).ToBe('SETTINGS 0 1 ;');
  Expect<string>(Exchange(Frame(FRAME_UNKNOWN, $FF, 77, OK_HEX) +
    Frame(FRAME_PRIORITY, 0, 1, Zeros(5)))).ToBe('');
end;

procedure TSessionTests.TestWrongFrames;
const
  PROTOCOL_ERROR = '1';
  FLOW_CONTROL_ERROR = '3';
  FRAME_SIZE_ERROR = '6';
  COMPRESSION_ERROR = '9';

  procedure ExpectRefusal(const ACode, AFrames: string);
  begin
    Expect<string>(RefusalOf(AFrames)).ToBe(ACode);
  end;

begin
  ExpectRefusal('open', '');
  { a stream that was never opened, that only a server may open, or none }
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_DATA, 0, 3, OK_HEX));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_DATA, 0, 2, OK_HEX));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_DATA, 0, 0, OK_HEX));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_HEADERS, END_HEADERS, 3,
    STATUS_200));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_RESET, 0, 3, Number(0)));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_WINDOW, 0, 3, Number(1)));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_PRIORITY, 0, 0, Zeros(5)));
  { frames about the connection with a stream }
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_SETTINGS, 0, 1));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_PING, 0, 1, Zeros(8)));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_GOAWAY, 0, 1, Zeros(8)));
  { a header block that is interrupted, or never began }
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_HEADERS, 0, 1, STATUS_200) +
    Frame(FRAME_PING, 0, 0, Zeros(8)));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_HEADERS, 0, 1, STATUS_200) +
    Frame(FRAME_CONTINUATION, END_HEADERS, 3));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_CONTINUATION, END_HEADERS, 1,
    STATUS_200));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_PUSH, END_HEADERS, 1, Number(2)));
  { padding as long as the frame }
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_DATA, PADDED, 1, '02' + OK_HEX) +
    Frame(FRAME_DATA, PADDED, 1, '03' + OK_HEX));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_DATA, PADDED, 1));
  { sizes }
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_DATA, 0, 1, Zeros(16385)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_HEADERS,
    END_HEADERS or WITH_PRIORITY, 1, Zeros(4)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_PRIORITY, 0, 1, Zeros(4)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_RESET, 0, 1, Zeros(5)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_SETTINGS, 0, 0, Zeros(5)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_SETTINGS, ACKNOWLEDGED, 0,
    Zeros(6)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_PING, 0, 0, Zeros(7)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_GOAWAY, 0, 0, Zeros(7)));
  ExpectRefusal(FRAME_SIZE_ERROR, Frame(FRAME_WINDOW, 0, 0, Zeros(3)));
  { settings }
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_SETTINGS, 0, 0, Setting(2, 1)));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_SETTINGS, 0, 0,
    Setting(5, 16383)));
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_SETTINGS, 0, 0,
    Setting(5, 16777216)));
  ExpectRefusal(FLOW_CONTROL_ERROR, Frame(FRAME_SETTINGS, 0, 0,
    Setting(4, $80000000)));
  ExpectRefusal(FLOW_CONTROL_ERROR, Frame(FRAME_WINDOW, 0, 1, Number(1)) +
    Frame(FRAME_SETTINGS, 0, 0, Setting(4, $7FFFFFFF)));
  { windows }
  ExpectRefusal(PROTOCOL_ERROR, Frame(FRAME_WINDOW, 0, 0, Number(0)));
  ExpectRefusal(FLOW_CONTROL_ERROR, Frame(FRAME_WINDOW, 0, 0,
    Number($7FFFFFFF)));
  Expect<string>(OutcomeOf(Frame(FRAME_WINDOW, 0, 1, Number(0))))
    .ToBe('Invalid HTTP response: a window that does not grow');
  Expect<string>(OutcomeOf(Frame(FRAME_WINDOW, 0, 1, Number($7FFFFFFF))))
    .ToBe('Invalid HTTP response: a window that is too large');
  ExpectRefusal(COMPRESSION_ERROR, Frame(FRAME_HEADERS, END_HEADERS, 1, 'ff'));

  { the settings come first }
  FreeAndNil(FSession);
  FSession := THTTP2Session.Create(HEADER_MAXIMUM);
  FSession.TakeOutput;
  Expect<string>(Exchange(Frame(FRAME_PING, 0, 0, Zeros(8))))
    .ToBe('GOAWAY 0 0 0000000000000001;');
  FreeAndNil(FSession);
  FSession := THTTP2Session.Create(HEADER_MAXIMUM);
  FSession.TakeOutput;
  Expect<string>(Exchange(ToHex(TEncoding.ASCII.GetBytes(
    'HTTP/1.1 400 Bad Request'#13#10#13#10))))
    .ToBe('GOAWAY 0 0 0000000000000006;');
end;

{ Frames that bring neither a request nor a response any further. }
procedure TSessionTests.TestEmptyFrames;
const
  ENHANCE_YOUR_CALM = '11';
  { below what the session takes in a row, and above it }
  SOME = 6000;
  TOO_MANY = 10001;

  function Many(const ACount: Integer; const AFrame: string): string;
  var
    Index: Integer;
  begin
    Result := '';
    for Index := 1 to ACount do
      Result := Result + AFrame;
  end;

begin
  Expect<string>(RefusalOf(Frame(FRAME_HEADERS, 0, 1, STATUS_200) +
    Many(TOO_MANY, Frame(FRAME_CONTINUATION, 0, 1)))).ToBe(ENHANCE_YOUR_CALM);
  Expect<string>(RefusalOf(Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200) +
    Many(TOO_MANY, Frame(FRAME_DATA, 0, 1)))).ToBe(ENHANCE_YOUR_CALM);
  Expect<string>(RefusalOf(Many(TOO_MANY, Frame(FRAME_PING, 0, 0, Zeros(8)))))
    .ToBe(ENHANCE_YOUR_CALM);
  Expect<string>(RefusalOf(Many(TOO_MANY, Frame(FRAME_SETTINGS, 0, 0))))
    .ToBe(ENHANCE_YOUR_CALM);
  { interim responses the final one never follows }
  Expect<string>(RefusalOf(Many(TOO_MANY, Frame(FRAME_HEADERS, END_HEADERS, 1,
    Block(':status: 103'))))).ToBe(ENHANCE_YOUR_CALM);
  { data for a request that has its response brings nothing any further }
  Expect<string>(RefusalOf(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    STATUS_200) + Many(TOO_MANY div 2 + 1, Frame(FRAME_DATA, 0, 1, OK_HEX) +
    Frame(FRAME_PING, 0, 0, Zeros(8))))).ToBe(ENHANCE_YOUR_CALM);
  { a response goes on in between }
  Expect<string>(RefusalOf(Many(SOME, Frame(FRAME_PING, 0, 0, Zeros(8))) +
    Frame(FRAME_HEADERS, END_HEADERS, 1, STATUS_200) +
    Many(SOME, Frame(FRAME_DATA, 0, 1)) + Frame(FRAME_DATA, 0, 1, OK_HEX) +
    Many(SOME, Frame(FRAME_DATA, 0, 1)))).ToBe('open');
end;

procedure TSessionTests.TestEndConnection;
var
  First, Second: THTTP2Stream;
begin
  First := StartRequest;
  Second := FSession.OpenStream(Request);
  Exchange(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1, STATUS_200));
  FSession.EndConnection('the connection ended');
  Expect<string>(Outcome(First)).ToBe('200 ');
  Expect<string>(Outcome(Second)).ToBe('the connection ended');
  Expect<Boolean>(FSession.IsEnding).ToBe(True);
  Expect<string>(FSession.Error).ToBe('the connection ended');
end;

procedure TSessionTests.TestAnswerBeforeTheRequestIsSent;
var
  Body: TBytes;
  Stream: THTTP2Stream;
begin
  StartSession;
  Body := nil;
  SetLength(Body, 70000);
  Stream := FSession.OpenStream(Request('PUT', Body));
  Exchange('');
  Expect<string>(Exchange(Frame(FRAME_HEADERS, END_HEADERS or END_STREAM, 1,
    Block(':status: 413')))).ToBe('RESET 1 0 00000000;');
  Expect<string>(Outcome(Stream)).ToBe('413 ');
  { and no more of it is sent }
  Expect<string>(Exchange(Frame(FRAME_WINDOW, 0, 0, Number(100000)))).ToBe('');
end;

{ Whatever arrives ends in a response or an error: no other exception, and no
  answer larger than what asked for it. }
procedure TSessionTests.TestDamage;
const
  MUTANTS = 20000;
var
  Bytes, Whole: TBytes;
  AnswerBytes, Changes, Count, Position: Integer;
  Wrong: string;
begin
  Wrong := '';
  Whole := FromHex(Frame(FRAME_SETTINGS, 0, 0, Setting(3, 100) +
      Setting(4, 65535)) +
    Frame(FRAME_WINDOW, 0, 0, Number(1000)) +
    Frame(FRAME_HEADERS, PADDED, 1, '02' + STATUS_200 + Zeros(2)) +
    Frame(FRAME_CONTINUATION, END_HEADERS, 1,
      '4003782d610162' + Block('content-type: text/html|x-b: c')) +
    Frame(FRAME_PING, 0, 0, Zeros(8)) +
    Frame(FRAME_DATA, PADDED, 1, '01' + OK_HEX + '00') +
    Frame(FRAME_HEADERS, END_HEADERS or END_STREAM or WITH_PRIORITY, 3,
      Zeros(5) + STATUS_200 + 'be') +
    Frame(FRAME_DATA, END_STREAM, 1, OK_HEX) +
    Frame(FRAME_RESET, 0, 3, Number(0)) +
    Frame(FRAME_GOAWAY, 0, 0, Number(3) + Number(0)));
  RandSeed := 9113;
  for Count := 1 to MUTANTS do
  begin
    Bytes := Copy(Whole, 0, Length(Whole));
    for Changes := 0 to Random(4) do
    begin
      Position := Random(Length(Bytes));
      case Random(4) of
        0: Bytes[Position] := Bytes[Position] xor (1 shl Random(8));
        1: Bytes[Position] := Random(256);
        2: Delete(Bytes, Position, 1 + Random(4));
        3: Insert(TBytes.Create(Random(256)), Bytes, Position);
      end;
    end;
    FreeAndNil(FSession);
    FSession := THTTP2Session.Create(HEADER_MAXIMUM);
    FSession.TakeOutput;
    FSession.OpenStream(Request('PUT', TBytes.Create(1, 2, 3)));
    FSession.OpenStream(Request);
    FSession.TakeOutput;
    try
      FSession.Receive(Bytes, Length(Bytes));
      AnswerBytes := Length(FSession.TakeOutput);
      if AnswerBytes > Length(Bytes) + FRAME_HEADER_BYTES * 2 then
        Wrong := Format('mutant %d: %d bytes of answers',
          [Count, AnswerBytes]);
    except
      on E: Exception do
        Wrong := Format('mutant %d: %s: %s', [Count, E.ClassName, E.Message]);
    end;
  end;
  Expect<string>(Wrong).ToBe('');
end;

procedure TSessionTests.SetupTests;
begin
  Test('The connection starts with the preface and the settings',
    TestConnectionStart);
  Test('A request is a header block and its body', TestRequest);
  Test('A response is a header block and its data', TestResponse);
  Test('A response arrives in pieces of any size', TestResponseInPieces);
  Test('Interim responses and trailers are read and left out',
    TestInterimResponsesAndTrailers);
  Test('Responses without a body', TestResponsesWithoutABody);
  Test('A header block comes in parts, padded', TestHeaderBlockInParts);
  Test('The frames of two responses come in turns', TestStreamsTakeTurns);
  Test('A request body keeps to the windows',
    TestRequestBodyKeepsToTheWindows);
  Test('A server changes the window of open streams',
    TestServerChangesTheWindow);
  Test('The windows for a response grow as it is read',
    TestResponseWindowsGrow);
  Test('A wrong response fails its request alone', TestWrongResponses);
  Test('A body and a header block have limits', TestLimits);
  Test('A server resets a request', TestResets);
  Test('A server that goes away finishes the requests it names', TestGoAway);
  Test('A server limits the requests at once', TestStreamLimit);
  Test('A closed request''s frames are read and dropped', TestClosedStream);
  Test('Pings and settings are answered, unknown frames passed over',
    TestAnswersToTheConnection);
  Test('A frame a server must not send ends the connection', TestWrongFrames);
  Test('Frames without an end or a use end the connection', TestEmptyFrames);
  Test('An ended connection fails the open requests', TestEndConnection);
  Test('An answer to half a request ends it',
    TestAnswerBeforeTheRequestIsSent);
  Test('Damaged frames end in a response or an error', TestDamage);
end;

begin
  TestRunnerProgram.AddSuite(TSessionTests.Create('HTTP/2 session'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
