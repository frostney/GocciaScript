unit HTTPClient.HTTP2Session;

{ The client's side of one HTTP/2 connection (RFC 9113) without its socket:
  Receive takes the bytes that arrived, TakeOutput returns the bytes to send,
  and each request is a THTTP2Stream. Not thread-safe: the owner of the
  connection holds one lock around every call and every read of a stream.

  The bytes come from a server. What a frame can make the session keep is
  bounded: the header block being read, HPACK's table, each stream's body, and
  the answers to the frames of one Receive. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.HPACK,
  HTTPClient.Types;

const
  { The name the protocol has in a TLS handshake (ALPN). }
  HTTP2_PROTOCOL_IDENTIFIER = 'h2';

type
  THTTP2Session = class;

  THTTP2Request = record
    Method: string;
    Scheme: string;
    { The host, and the port unless it is the scheme's own. }
    Authority: string;
    { The path and the query. }
    Path: string;
    { The other header fields. The session leaves out the ones that are about
      an HTTP/1.1 connection. }
    Headers: THTTPHeaders;
    Body: TBytes;
    { The response's body may not be larger. }
    MaximumResponseBytes: Integer;
  end;

  { One request and its response. The session makes it, and the caller hands it
    back to THTTP2Session.CloseStream. }
  THTTP2Stream = class
  private
    FIdentifier: Integer;
    FRequestHeaders: THTTPHeaders;
    FRequestHeaderBytes: Integer;
    FRequestBody: TBytes;
    FRequestBodySent: Integer;
    FSendWindow, FReceiveWindow: Int64;
    FMaximumBodyBytes: Integer;
    FHasNoResponseBody: Boolean;
    FStatusCode: Integer;
    FHeaders: THTTPHeaders;
    FHeaderBytes: Integer;
    { What Content-Length declares, or -1. }
    FDeclaredLength: Int64;
    FBody: TBytes;
    FBodyLength: Integer;
    FIsFinished, FIsRefused, FIsTooLarge: Boolean;
    FError: string;
    FSentNanoseconds, FAnsweredNanoseconds, FFinishedNanoseconds: Int64;
    function IsRequestSent: Boolean;
  public
    { The response's body, once IsFinished. }
    function ResponseBody: TBytes;

    { Every field sent, the pseudo-header fields first, and the size of the
      header block that holds them. }
    property RequestHeaders: THTTPHeaders read FRequestHeaders;
    property RequestHeaderBytes: Integer read FRequestHeaderBytes;
    { The final response's status and fields, once they arrived (0 before). }
    property StatusCode: Integer read FStatusCode;
    property ResponseHeaders: THTTPHeaders read FHeaders;
    property ResponseHeaderBytes: Integer read FHeaderBytes;
    { The response arrived whole, or Error says why it did not. }
    property IsFinished: Boolean read FIsFinished;
    property Error: string read FError;
    { The error is a body larger than MaximumResponseBytes. }
    property IsTooLarge: Boolean read FIsTooLarge;
    { The server did nothing with the request, so any request may be sent
      again on another connection (RFC 9113 section 8.7). }
    property IsRefused: Boolean read FIsRefused;
    { When the request's last frame was taken, the response's first field
      arrived and the response ended (MonotonicNanoseconds), or 0. }
    property SentNanoseconds: Int64 read FSentNanoseconds;
    property AnsweredNanoseconds: Int64 read FAnsweredNanoseconds;
    property FinishedNanoseconds: Int64 read FFinishedNanoseconds;
  end;

  THTTP2Session = class
  private
    FStreams: array of THTTP2Stream;
    FNextIdentifier: Integer;
    FMaximumHeaderBytes: Integer;
    FDecoder: THPACKDecoder;
    FHasSentFields: Boolean;
    { The frame being read. }
    FFrame: TBytes;
    FFrameLength: Integer;
    { The header block being read, which only CONTINUATION frames of the same
      stream may go on with (0: none). }
    FBlock: TBytes;
    FBlockIdentifier: Integer;
    FBlockEndsStream: Boolean;
    FOutput: TBytes;
    FOutputLength: Integer;
    FSendWindow, FReceiveWindow: Int64;
    FPeerStreamWindow: Int64;
    FPeerStreamsMaximum: Int64;
    FHasPeerSettings: Boolean;
    FIsGoingAway: Boolean;
    { The frames since one that carried a body, the client's or the server's,
      or began a response. }
    FEmptyFrameCount: Integer;
    FError: string;
    procedure AppendOutput(const ASource: Pointer; const ALength: Integer);
    procedure AppendFrame(const AKind, AFlags: Byte;
      const AIdentifier: Integer; const APayload: TBytes);
    procedure AppendNumberFrame(const AKind: Byte;
      const AIdentifier: Integer; const AValue: Cardinal);
    procedure AppendHeaderBlock(const AIdentifier: Integer;
      const ABlock: TBytes; const AEndsStream: Boolean);
    procedure AppendBodies;
    function FindOpenStream(const AIdentifier: Integer): THTTP2Stream;
    function OpenStreamCount: Integer;
    procedure CheckUsed(const AIdentifier: Integer);
    procedure EndStream(const AStream: THTTP2Stream; const AError: string);
    procedure RefuseStream(const AStream: THTTP2Stream; const AError: string);
    procedure ResetStream(const AStream: THTTP2Stream; const ACode: Cardinal;
      const AError: string);
    procedure RefuseLargeBody(const AStream: THTTP2Stream);
    procedure FailConnection(const ACode: Cardinal; const AError: string);
    procedure ReadFrame;
    procedure ReadData(const AIdentifier: Integer; const AFlags: Byte;
      const APayload: TBytes);
    procedure ReadHeaders(const AIdentifier: Integer; const AFlags: Byte;
      const APayload: TBytes);
    procedure ReadBlockFragment(const AFlags: Byte; const AFragment: TBytes);
    procedure ReadFields(const AStream: THTTP2Stream;
      const AHeaders: THTTPHeaders; const ABlockBytes: Integer;
      const AEndsStream: Boolean);
    procedure ReadReset(const AIdentifier: Integer; const APayload: TBytes);
    procedure ReadSettings(const AFlags: Byte; const APayload: TBytes);
    procedure ReadGoAway(const APayload: TBytes);
    procedure ReadWindowUpdate(const AIdentifier: Integer;
      const APayload: TBytes);
    procedure CompleteResponse(const AStream: THTTP2Stream);
  public
    { AMaximumHeaderBytes bounds a response's header block, which ends the
      connection when it is larger, and what it decodes to, as HPACK counts
      it, which ends only the response. }
    constructor Create(const AMaximumHeaderBytes: Integer);
    destructor Destroy; override;

    { Sends ARequest on a stream of its own. Only while CanOpenStream. }
    function OpenStream(const ARequest: THTTP2Request): THTTP2Stream;
    { Frees AStream, and tells the server to stop if it is not finished. }
    procedure CloseStream(const AStream: THTTP2Stream);

    { Reads bytes the server sent. A broken connection is in Error, and in
      every open stream's. }
    procedure Receive(const ABytes: TBytes; const ALength: Integer);
    { The connection ended: every open stream fails with AError. }
    procedure EndConnection(const AError: string);
    { The bytes to send next, nil for none for now. Call it until then after
      OpenStream, CloseStream and Receive, and send what it returns even when
      the connection has broken: that tells the server why. }
    function TakeOutput: TBytes;

    { Whether another stream may be opened now. It may again, once one is
      closed, while the session is not IsEnding. }
    function CanOpenStream: Boolean;
    { No new stream will ever be opened: the server said so, the connection
      broke, or its stream numbers are used up. }
    function IsEnding: Boolean;
    { ACount is what the server allowed on an earlier connection: until its
      settings arrive, no more streams than that are opened, and one at
      least. }
    procedure ExpectStreamsMaximum(const ACount: Int64);
    { The streams the server lets the client have open at once. }
    property StreamsMaximum: Int64 read FPeerStreamsMaximum;
    { The server has said how many. }
    property HasPeerSettings: Boolean read FHasPeerSettings;
    { How much TakeOutput has to return, request bodies aside. }
    property OutputLength: Integer read FOutputLength;
    property Error: string read FError;
  end;

implementation

uses
  Math,

  HTTPClient.Clock,
  HTTPClient.Framing;

const
  CONNECTION_PREFACE = 'PRI * HTTP/2.0'#13#10#13#10'SM'#13#10#13#10;

  FRAME_HEADER_BYTES = 9;
  { Where a frame's header has its kind, flags and stream. }
  FRAME_KIND_OFFSET = 3;
  FRAME_FLAGS_OFFSET = 4;
  FRAME_IDENTIFIER_OFFSET = 5;
  { SETTINGS_MAX_FRAME_SIZE's initial value, which the client keeps for what it
    receives and stays within for what it sends. }
  FRAME_PAYLOAD_MAXIMUM = 16384;
  WINDOW_MAXIMUM = $7FFFFFFF;
  IDENTIFIER_MASK = $7FFFFFFF;
  IDENTIFIER_MAXIMUM = $7FFFFFFF;

  // RFC 9113 section 6
  FRAME_DATA = 0;
  FRAME_HEADERS = 1;
  FRAME_PRIORITY = 2;
  FRAME_RST_STREAM = 3;
  FRAME_SETTINGS = 4;
  FRAME_PUSH_PROMISE = 5;
  FRAME_PING = 6;
  FRAME_GOAWAY = 7;
  FRAME_WINDOW_UPDATE = 8;
  FRAME_CONTINUATION = 9;

  FLAG_END_STREAM = $01;
  FLAG_ACKNOWLEDGED = $01;
  FLAG_END_HEADERS = $04;
  FLAG_PADDED = $08;
  FLAG_PRIORITY = $20;

  PRIORITY_BYTES = 5;
  PING_BYTES = 8;
  GOAWAY_BYTES = 8;
  NUMBER_BYTES = 4;

  // RFC 9113 section 6.5.2
  SETTING_ENABLE_PUSH = 2;
  SETTING_MAX_CONCURRENT_STREAMS = 3;
  SETTING_INITIAL_WINDOW_SIZE = 4;
  SETTING_MAX_FRAME_SIZE = 5;
  SETTING_MAX_HEADER_LIST_SIZE = 6;
  SETTING_BYTES = 6;
  FRAME_SIZE_SETTING_MAXIMUM = $FFFFFF;

  // RFC 9113 section 7
  CODE_NO_ERROR = 0;
  CODE_PROTOCOL_ERROR = 1;
  CODE_FLOW_CONTROL_ERROR = 3;
  CODE_FRAME_SIZE_ERROR = 6;
  CODE_REFUSED_STREAM = 7;
  CODE_CANCEL = 8;
  CODE_COMPRESSION_ERROR = 9;
  CODE_ENHANCE_YOUR_CALM = 11;
  CODE_NAMES: array[0..13] of string = ('NO_ERROR', 'PROTOCOL_ERROR',
    'INTERNAL_ERROR', 'FLOW_CONTROL_ERROR', 'SETTINGS_TIMEOUT',
    'STREAM_CLOSED', 'FRAME_SIZE_ERROR', 'REFUSED_STREAM', 'CANCEL',
    'COMPRESSION_ERROR', 'CONNECT_ERROR', 'ENHANCE_YOUR_CALM',
    'INADEQUATE_SECURITY', 'HTTP_1_1_REQUIRED');

  { The windows both sides start with, and the ones the client gives. A
    response's own limit bounds what is kept, so the windows are only large
    enough not to slow a distant server down. }
  INITIAL_WINDOW = 65535;
  STREAM_WINDOW = 1024 * 1024;
  CONNECTION_WINDOW = 16 * 1024 * 1024;
  { The streams to open at most until the server's settings say. }
  STREAMS_BEFORE_SETTINGS = 100;
  { So many frames may follow each other that bring no request and no response
    any further. A server that waits for long, or that reads a request in small
    pieces, sends far fewer. }
  EMPTY_FRAMES_MAXIMUM = 10000;
  { TakeOutput stops adding request bodies here. }
  OUTPUT_TARGET = 64 * 1024;

  { HPACK's change of the encoder's table to no bytes: the client adds nothing
    to the server's table, so no size the server asks for needs an answer. }
  EMPTY_HPACK_TABLE = $20;

  MALFORMED_RESPONSE_ERROR = 'Invalid HTTP response: %s';
  LONG_BODY_ERROR =
    'Invalid HTTP response: body longer than its declared length';
  SHORT_BODY_ERROR = 'Invalid HTTP response: truncated fixed-length body';
  HEADER_LIMIT_ERROR =
    'HTTP response headers exceed configured limit of %d bytes';
  WRONG_SIZE_ERROR = 'a frame has the wrong size';
  WRONG_SETTINGS_ERROR = 'the server''s settings are not allowed';
  LARGE_WINDOW_ERROR = 'the server''s window is too large';

type
  { The connection breaks the protocol. }
  EHTTP2ConnectionError = class(Exception)
  private
    FCode: Cardinal;
  public
    constructor CreateCode(const ACode: Cardinal; const AMessage: string);
    property Code: Cardinal read FCode;
  end;

constructor EHTTP2ConnectionError.CreateCode(const ACode: Cardinal;
  const AMessage: string);
begin
  inherited Create(AMessage);
  FCode := ACode;
end;

function CodeName(const ACode: Cardinal): string;
begin
  if ACode <= High(CODE_NAMES) then
    Result := CODE_NAMES[ACode]
  else
    Result := 'error ' + IntToStr(ACode);
end;

function ReadNumber(const ABytes: TBytes; const AOffset: Integer): Cardinal;
begin
  Result := Cardinal(ABytes[AOffset]) shl 24 or
    Cardinal(ABytes[AOffset + 1]) shl 16 or
    Cardinal(ABytes[AOffset + 2]) shl 8 or ABytes[AOffset + 3];
end;

procedure WriteNumber(var ABytes: TBytes; const AOffset: Integer;
  const AValue: Cardinal);
begin
  ABytes[AOffset] := AValue shr 24;
  ABytes[AOffset + 1] := AValue shr 16 and $FF;
  ABytes[AOffset + 2] := AValue shr 8 and $FF;
  ABytes[AOffset + 3] := AValue and $FF;
end;

procedure WriteSetting(var ABytes: TBytes; const AIndex: Integer;
  const ASetting: Word; const AValue: Cardinal);
begin
  ABytes[AIndex * SETTING_BYTES] := ASetting shr 8;
  ABytes[AIndex * SETTING_BYTES + 1] := ASetting and $FF;
  WriteNumber(ABytes, AIndex * SETTING_BYTES + 2, AValue);
end;

procedure AppendHeader(var AHeaders: THTTPHeaders; const AName,
  AValue: string);
begin
  SetLength(AHeaders, Length(AHeaders) + 1);
  AHeaders[High(AHeaders)].Name := AName;
  AHeaders[High(AHeaders)].Value := AValue;
end;

// RFC 9113 section 8.2.2
function IsConnectionHeader(const AName: string): Boolean;
begin
  Result := (AName = 'connection') or (AName = 'keep-alive') or
    (AName = 'proxy-connection') or (AName = 'transfer-encoding') or
    (AName = 'upgrade');
end;

{ RFC 9113 section 8.2.1's least check of a field, except for white space around
  the value: ReadFields removes it, as HTTP/1.1 does, because servers send it. }
function IsValidField(const AHeader: THTTPHeader): Boolean;
const
  FIRST_NAME_CHARACTER = '!';
  LAST_NAME_CHARACTER = '~';
var
  Character: Char;
begin
  if AHeader.Name = '' then
    Exit(False);
  for Character in AHeader.Name do
    if (Character < FIRST_NAME_CHARACTER) or
       (Character > LAST_NAME_CHARACTER) or (Character = ':') or
       CharInSet(Character, ['A'..'Z']) then
      Exit(False);
  for Character in AHeader.Value do
    if CharInSet(Character, [#0, #10, #13]) then
      Exit(False);
  Result := True;
end;

{ 0 when AText is not three digits. }
function ParseStatus(const AText: string): Integer;
const
  STATUS_DIGITS = 3;
var
  Status: Int64;
begin
  if (Length(AText) = STATUS_DIGITS) and
     TryParseHTTPLength(AText, 10, Status) then
    Result := Integer(Status)
  else
    Result := 0;
end;

{ THTTP2Stream }

function THTTP2Stream.IsRequestSent: Boolean;
begin
  Result := FSentNanoseconds <> 0;
end;

function THTTP2Stream.ResponseBody: TBytes;
begin
  Result := Copy(FBody, 0, FBodyLength);
end;

{ THTTP2Session }

constructor THTTP2Session.Create(const AMaximumHeaderBytes: Integer);
const
  SETTING_COUNT = 3;
var
  Index: Integer;
  Preface, Settings: TBytes;
begin
  inherited Create;
  FNextIdentifier := 1;
  FMaximumHeaderBytes := AMaximumHeaderBytes;
  FDecoder := THPACKDecoder.Create;
  SetLength(FFrame, FRAME_HEADER_BYTES + FRAME_PAYLOAD_MAXIMUM);
  FSendWindow := INITIAL_WINDOW;
  FReceiveWindow := CONNECTION_WINDOW;
  FPeerStreamWindow := INITIAL_WINDOW;
  FPeerStreamsMaximum := STREAMS_BEFORE_SETTINGS;

  SetLength(Preface, Length(CONNECTION_PREFACE));
  for Index := 0 to High(Preface) do
    Preface[Index] := Ord(CONNECTION_PREFACE[Index + 1]);
  AppendOutput(@Preface[0], Length(Preface));
  SetLength(Settings, SETTING_COUNT * SETTING_BYTES);
  WriteSetting(Settings, 0, SETTING_ENABLE_PUSH, 0);
  WriteSetting(Settings, 1, SETTING_INITIAL_WINDOW_SIZE, STREAM_WINDOW);
  WriteSetting(Settings, 2, SETTING_MAX_HEADER_LIST_SIZE, AMaximumHeaderBytes);
  AppendFrame(FRAME_SETTINGS, 0, 0, Settings);
  AppendNumberFrame(FRAME_WINDOW_UPDATE, 0,
    CONNECTION_WINDOW - INITIAL_WINDOW);
end;

destructor THTTP2Session.Destroy;
var
  Stream: THTTP2Stream;
begin
  for Stream in FStreams do
    Stream.Free;
  FDecoder.Free;
  inherited;
end;

procedure THTTP2Session.AppendOutput(const ASource: Pointer;
  const ALength: Integer);
begin
  if FOutputLength + ALength > Length(FOutput) then
    SetLength(FOutput, (FOutputLength + ALength) * 2);
  Move(ASource^, FOutput[FOutputLength], ALength);
  Inc(FOutputLength, ALength);
end;

procedure THTTP2Session.AppendFrame(const AKind, AFlags: Byte;
  const AIdentifier: Integer; const APayload: TBytes);
var
  Header: TBytes;
begin
  SetLength(Header, FRAME_HEADER_BYTES);
  { a length of 24 bits, then the kind in the number's last byte }
  WriteNumber(Header, 0, Cardinal(Length(APayload)) shl 8 or AKind);
  Header[FRAME_FLAGS_OFFSET] := AFlags;
  WriteNumber(Header, FRAME_IDENTIFIER_OFFSET, AIdentifier);
  AppendOutput(@Header[0], FRAME_HEADER_BYTES);
  if Length(APayload) > 0 then
    AppendOutput(@APayload[0], Length(APayload));
end;

procedure THTTP2Session.AppendNumberFrame(const AKind: Byte;
  const AIdentifier: Integer; const AValue: Cardinal);
var
  Payload: TBytes;
begin
  SetLength(Payload, NUMBER_BYTES);
  WriteNumber(Payload, 0, AValue);
  AppendFrame(AKind, 0, AIdentifier, Payload);
end;

procedure THTTP2Session.AppendHeaderBlock(const AIdentifier: Integer;
  const ABlock: TBytes; const AEndsStream: Boolean);
var
  Flags, Kind: Byte;
  Fragment: TBytes;
  Offset: Integer;
begin
  Offset := 0;
  Kind := FRAME_HEADERS;
  repeat
    Flags := 0;
    if AEndsStream and (Offset = 0) then
      Flags := FLAG_END_STREAM;
    Fragment := Copy(ABlock, Offset, FRAME_PAYLOAD_MAXIMUM);
    Inc(Offset, Length(Fragment));
    if Offset = Length(ABlock) then
      Flags := Flags or FLAG_END_HEADERS;
    AppendFrame(Kind, Flags, AIdentifier, Fragment);
    Kind := FRAME_CONTINUATION;
  until Offset = Length(ABlock);
end;

{ Adds what the windows let through of the open requests' bodies, a frame of
  each in turn, up to OUTPUT_TARGET. }
procedure THTTP2Session.AppendBodies;
var
  Flags: Byte;
  HasAdded: Boolean;
  Size, Unsent: Int64;
  Stream: THTTP2Stream;
begin
  repeat
    HasAdded := False;
    for Stream in FStreams do
    begin
      if FOutputLength >= OUTPUT_TARGET then
        Exit;
      if Stream.FIsFinished or Stream.IsRequestSent then
        Continue;
      Unsent := Length(Stream.FRequestBody) - Stream.FRequestBodySent;
      Size := Min(Min(Unsent, FRAME_PAYLOAD_MAXIMUM),
        Min(Stream.FSendWindow, FSendWindow));
      if Size <= 0 then
        Continue;
      Flags := 0;
      if Size = Unsent then
        Flags := FLAG_END_STREAM;
      AppendFrame(FRAME_DATA, Flags, Stream.FIdentifier,
        Copy(Stream.FRequestBody, Stream.FRequestBodySent, Integer(Size)));
      Inc(Stream.FRequestBodySent, Integer(Size));
      Dec(Stream.FSendWindow, Size);
      Dec(FSendWindow, Size);
      FEmptyFrameCount := 0;
      if Size = Unsent then
        Stream.FSentNanoseconds := MonotonicNanoseconds;
      HasAdded := True;
    end;
  until not HasAdded;
end;

function THTTP2Session.TakeOutput: TBytes;
begin
  if FError = '' then
    AppendBodies;
  { The buffer goes too: it may have grown far beyond what comes next. }
  SetLength(FOutput, FOutputLength);
  Result := FOutput;
  FOutput := nil;
  FOutputLength := 0;
end;

function THTTP2Session.FindOpenStream(
  const AIdentifier: Integer): THTTP2Stream;
var
  Stream: THTTP2Stream;
begin
  for Stream in FStreams do
    if (Stream.FIdentifier = AIdentifier) and not Stream.FIsFinished then
      Exit(Stream);
  Result := nil;
end;

function THTTP2Session.OpenStreamCount: Integer;
var
  Stream: THTTP2Stream;
begin
  Result := 0;
  for Stream in FStreams do
    if not Stream.FIsFinished then
      Inc(Result);
end;

function THTTP2Session.IsEnding: Boolean;
begin
  Result := FIsGoingAway or (FError <> '') or
    (FNextIdentifier > IDENTIFIER_MAXIMUM - 2);
end;

function THTTP2Session.CanOpenStream: Boolean;
begin
  Result := not IsEnding and (OpenStreamCount < FPeerStreamsMaximum);
end;

procedure THTTP2Session.ExpectStreamsMaximum(const ACount: Int64);
begin
  if not FHasPeerSettings then
    FPeerStreamsMaximum := EnsureRange(ACount, 1, STREAMS_BEFORE_SETTINGS);
end;

function THTTP2Session.OpenStream(
  const ARequest: THTTP2Request): THTTP2Stream;
var
  Block: TBytes;
  Header: THTTPHeader;
  Name: string;
begin
  Result := THTTP2Stream.Create;
  SetLength(FStreams, Length(FStreams) + 1);
  FStreams[High(FStreams)] := Result;
  Result.FIdentifier := FNextIdentifier;
  Inc(FNextIdentifier, 2);
  Result.FSendWindow := FPeerStreamWindow;
  Result.FReceiveWindow := STREAM_WINDOW;
  Result.FRequestBody := ARequest.Body;
  Result.FMaximumBodyBytes := ARequest.MaximumResponseBytes;
  Result.FHasNoResponseBody := ARequest.Method = 'HEAD';
  Result.FDeclaredLength := -1;

  AppendHeader(Result.FRequestHeaders, ':method', ARequest.Method);
  AppendHeader(Result.FRequestHeaders, ':scheme', ARequest.Scheme);
  AppendHeader(Result.FRequestHeaders, ':authority', ARequest.Authority);
  AppendHeader(Result.FRequestHeaders, ':path', ARequest.Path);
  for Header in ARequest.Headers do
  begin
    Name := LowerCase(Header.Name);
    { TE may only say that trailers are welcome (section 8.2.2). }
    if (Name = 'host') or IsConnectionHeader(Name) or
       ((Name = 'te') and not SameText(Header.Value, 'trailers')) then
      Continue;
    AppendHeader(Result.FRequestHeaders, Name, Trim(Header.Value));
  end;

  Block := EncodeHPACK(Result.FRequestHeaders);
  if not FHasSentFields then
    Insert(TBytes.Create(EMPTY_HPACK_TABLE), Block, 0);
  FHasSentFields := True;
  Result.FRequestHeaderBytes := Length(Block);
  AppendHeaderBlock(Result.FIdentifier, Block, Length(ARequest.Body) = 0);
  if Length(ARequest.Body) = 0 then
    Result.FSentNanoseconds := MonotonicNanoseconds;
end;

procedure THTTP2Session.CloseStream(const AStream: THTTP2Stream);
var
  Index, Kept: Integer;
begin
  if not AStream.FIsFinished then
    AppendNumberFrame(FRAME_RST_STREAM, AStream.FIdentifier, CODE_CANCEL);
  Kept := 0;
  for Index := 0 to High(FStreams) do
    if FStreams[Index] <> AStream then
    begin
      FStreams[Kept] := FStreams[Index];
      Inc(Kept);
    end;
  SetLength(FStreams, Kept);
  AStream.Free;
end;

{ AError is empty for a response that arrived whole. }
procedure THTTP2Session.EndStream(const AStream: THTTP2Stream;
  const AError: string);
begin
  AStream.FIsFinished := True;
  AStream.FError := AError;
  AStream.FFinishedNanoseconds := MonotonicNanoseconds;
end;

{ The server says it did nothing with AStream's request. One it has begun to
  answer fails instead: it may have acted on it. }
procedure THTTP2Session.RefuseStream(const AStream: THTTP2Stream;
  const AError: string);
begin
  AStream.FIsRefused := AStream.FAnsweredNanoseconds = 0;
  EndStream(AStream, AError);
end;

procedure THTTP2Session.ResetStream(const AStream: THTTP2Stream;
  const ACode: Cardinal; const AError: string);
begin
  AppendNumberFrame(FRAME_RST_STREAM, AStream.FIdentifier, ACode);
  EndStream(AStream, AError);
end;

procedure THTTP2Session.RefuseLargeBody(const AStream: THTTP2Stream);
begin
  AStream.FIsTooLarge := True;
  ResetStream(AStream, CODE_CANCEL, 'the response body is too large');
end;

procedure THTTP2Session.EndConnection(const AError: string);
var
  Stream: THTTP2Stream;
begin
  if FError = '' then
    FError := AError;
  for Stream in FStreams do
    if not Stream.FIsFinished then
      EndStream(Stream, FError);
end;

procedure THTTP2Session.FailConnection(const ACode: Cardinal;
  const AError: string);
var
  Payload: TBytes;
begin
  { No stream of the server's was ever acted on. }
  SetLength(Payload, GOAWAY_BYTES);
  WriteNumber(Payload, 0, 0);
  WriteNumber(Payload, NUMBER_BYTES, ACode);
  AppendFrame(FRAME_GOAWAY, 0, 0, Payload);
  EndConnection('HTTP/2 connection failed: ' + AError);
end;

procedure THTTP2Session.Receive(const ABytes: TBytes;
  const ALength: Integer);
var
  Needed, Offset, Size: Integer;
begin
  Offset := 0;
  try
    while (Offset < ALength) and (FError = '') do
    begin
      Needed := FRAME_HEADER_BYTES;
      if FFrameLength >= FRAME_HEADER_BYTES then
        Inc(Needed, Integer(ReadNumber(FFrame, 0) shr 8));
      Size := Needed - FFrameLength;
      if Size > ALength - Offset then
        Size := ALength - Offset;
      Move(ABytes[Offset], FFrame[FFrameLength], Size);
      Inc(Offset, Size);
      Inc(FFrameLength, Size);
      if FFrameLength < Needed then
        Continue;
      Size := Integer(ReadNumber(FFrame, 0) shr 8);
      if Size > FRAME_PAYLOAD_MAXIMUM then
        raise EHTTP2ConnectionError.CreateCode(CODE_FRAME_SIZE_ERROR,
          'a frame is too large');
      if FFrameLength = FRAME_HEADER_BYTES + Size then
      begin
        ReadFrame;
        FFrameLength := 0;
      end;
    end;
  except
    on E: EHTTP2ConnectionError do
      FailConnection(E.Code, E.Message);
    on E: EHPACKError do
      FailConnection(CODE_COMPRESSION_ERROR, E.Message);
  end;
end;

procedure Fail(const ACode: Cardinal; const AMessage: string);
begin
  raise EHTTP2ConnectionError.CreateCode(ACode, AMessage);
end;

{ A frame names a stream the client has opened. }
procedure THTTP2Session.CheckUsed(const AIdentifier: Integer);
begin
  if (AIdentifier = 0) or not Odd(AIdentifier) or
     (AIdentifier >= FNextIdentifier) then
    Fail(CODE_PROTOCOL_ERROR, 'a frame names a stream that was never opened');
end;

procedure CheckLength(const APayload: TBytes; const ALength: Integer);
begin
  if Length(APayload) <> ALength then
    Fail(CODE_FRAME_SIZE_ERROR, WRONG_SIZE_ERROR);
end;

procedure CheckConnectionFrame(const AIdentifier: Integer);
begin
  if AIdentifier <> 0 then
    Fail(CODE_PROTOCOL_ERROR,
      'a frame about the connection names a stream');
end;

{ APayload without its padding (RFC 9113 section 6.1). }
function WithoutPadding(const APayload: TBytes; const AFlags: Byte): TBytes;
begin
  if AFlags and FLAG_PADDED = 0 then
    Exit(APayload);
  if Length(APayload) = 0 then
    Fail(CODE_FRAME_SIZE_ERROR, WRONG_SIZE_ERROR);
  if APayload[0] >= Length(APayload) then
    Fail(CODE_PROTOCOL_ERROR, 'a frame''s padding is longer than the frame');
  Result := Copy(APayload, 1, Length(APayload) - 1 - APayload[0]);
end;

procedure THTTP2Session.ReadFrame;
var
  Flags, Kind: Byte;
  Identifier: Integer;
  Payload: TBytes;
begin
  Kind := FFrame[FRAME_KIND_OFFSET];
  Flags := FFrame[FRAME_FLAGS_OFFSET];
  Identifier := Integer(ReadNumber(FFrame, FRAME_IDENTIFIER_OFFSET) and
    IDENTIFIER_MASK);
  Payload := Copy(FFrame, FRAME_HEADER_BYTES,
    FFrameLength - FRAME_HEADER_BYTES);

  if (FBlockIdentifier <> 0) and ((Kind <> FRAME_CONTINUATION) or
     (Identifier <> FBlockIdentifier)) then
    Fail(CODE_PROTOCOL_ERROR, 'a frame interrupts a header block');
  if not FHasPeerSettings and ((Kind <> FRAME_SETTINGS) or
     (Flags and FLAG_ACKNOWLEDGED <> 0)) then
    Fail(CODE_PROTOCOL_ERROR, 'the server did not start with its settings');

  Inc(FEmptyFrameCount);
  if FEmptyFrameCount > EMPTY_FRAMES_MAXIMUM then
    Fail(CODE_ENHANCE_YOUR_CALM, 'the server sends too many empty frames');

  case Kind of
    FRAME_DATA:
      ReadData(Identifier, Flags, Payload);
    FRAME_HEADERS:
      ReadHeaders(Identifier, Flags, Payload);
    { What it says is not needed, and it may name a stream not yet open. }
    FRAME_PRIORITY:
      begin
        if Identifier = 0 then
          Fail(CODE_PROTOCOL_ERROR, 'a priority names no stream');
        CheckLength(Payload, PRIORITY_BYTES);
      end;
    FRAME_RST_STREAM:
      ReadReset(Identifier, Payload);
    FRAME_SETTINGS:
      begin
        CheckConnectionFrame(Identifier);
        ReadSettings(Flags, Payload);
      end;
    FRAME_PUSH_PROMISE:
      Fail(CODE_PROTOCOL_ERROR, 'the server pushed a response');
    FRAME_PING:
      begin
        CheckConnectionFrame(Identifier);
        CheckLength(Payload, PING_BYTES);
        if Flags and FLAG_ACKNOWLEDGED = 0 then
          AppendFrame(FRAME_PING, FLAG_ACKNOWLEDGED, 0, Payload);
      end;
    FRAME_GOAWAY:
      begin
        CheckConnectionFrame(Identifier);
        ReadGoAway(Payload);
      end;
    FRAME_WINDOW_UPDATE:
      ReadWindowUpdate(Identifier, Payload);
    FRAME_CONTINUATION:
      begin
        if FBlockIdentifier = 0 then
          Fail(CODE_PROTOCOL_ERROR, 'a frame goes on with no header block');
        ReadBlockFragment(Flags, Payload);
      end;
  end;
end;

procedure THTTP2Session.ReadData(const AIdentifier: Integer;
  const AFlags: Byte; const APayload: TBytes);
var
  Data: TBytes;
  Stream: THTTP2Stream;
begin
  CheckUsed(AIdentifier);
  { The windows count the padding too (section 6.9.1). A frame never exceeds
    one: half of it is left when it is given anew, which is far more than a
    frame holds. }
  Dec(FReceiveWindow, Length(APayload));
  if FReceiveWindow <= CONNECTION_WINDOW div 2 then
  begin
    AppendNumberFrame(FRAME_WINDOW_UPDATE, 0,
      Cardinal(CONNECTION_WINDOW - FReceiveWindow));
    FReceiveWindow := CONNECTION_WINDOW;
  end;
  Data := WithoutPadding(APayload, AFlags);

  { A stream the client has closed: the server had not read that yet. }
  Stream := FindOpenStream(AIdentifier);
  if not Assigned(Stream) then
    Exit;
  if (Stream.FStatusCode = 0) or
     (Stream.FHasNoResponseBody and (Length(Data) > 0)) then
  begin
    ResetStream(Stream, CODE_PROTOCOL_ERROR,
      Format(MALFORMED_RESPONSE_ERROR, ['data without a place in it']));
    Exit;
  end;
  if Length(Data) > Stream.FMaximumBodyBytes - Stream.FBodyLength then
  begin
    RefuseLargeBody(Stream);
    Exit;
  end;
  if (Stream.FDeclaredLength >= 0) and
     (Length(Data) > Stream.FDeclaredLength - Stream.FBodyLength) then
  begin
    ResetStream(Stream, CODE_PROTOCOL_ERROR, LONG_BODY_ERROR);
    Exit;
  end;
  if Length(Data) > 0 then
  begin
    if Stream.FBodyLength + Length(Data) > Length(Stream.FBody) then
      SetLength(Stream.FBody, Min(Stream.FMaximumBodyBytes,
        (Int64(Stream.FBodyLength) + Length(Data)) * 2));
    Move(Data[0], Stream.FBody[Stream.FBodyLength], Length(Data));
    Inc(Stream.FBodyLength, Length(Data));
    FEmptyFrameCount := 0;
  end;
  Dec(Stream.FReceiveWindow, Length(APayload));
  if AFlags and FLAG_END_STREAM <> 0 then
    CompleteResponse(Stream)
  else if Stream.FReceiveWindow <= STREAM_WINDOW div 2 then
  begin
    AppendNumberFrame(FRAME_WINDOW_UPDATE, AIdentifier,
      Cardinal(STREAM_WINDOW - Stream.FReceiveWindow));
    Stream.FReceiveWindow := STREAM_WINDOW;
  end;
end;

procedure THTTP2Session.ReadHeaders(const AIdentifier: Integer;
  const AFlags: Byte; const APayload: TBytes);
var
  Fragment: TBytes;
begin
  CheckUsed(AIdentifier);
  Fragment := WithoutPadding(APayload, AFlags);
  if AFlags and FLAG_PRIORITY <> 0 then
  begin
    if Length(Fragment) < PRIORITY_BYTES then
      Fail(CODE_FRAME_SIZE_ERROR, WRONG_SIZE_ERROR);
    Fragment := Copy(Fragment, PRIORITY_BYTES, Length(Fragment));
  end;
  FBlock := nil;
  FBlockIdentifier := AIdentifier;
  FBlockEndsStream := AFlags and FLAG_END_STREAM <> 0;
  ReadBlockFragment(AFlags, Fragment);
end;

procedure THTTP2Session.ReadBlockFragment(const AFlags: Byte;
  const AFragment: TBytes);
var
  Headers: THTTPHeaders;
  IsWithinLimit: Boolean;
  Size: Integer;
  Stream: THTTP2Stream;
begin
  if Length(AFragment) > FMaximumHeaderBytes - Length(FBlock) then
    Fail(CODE_ENHANCE_YOUR_CALM, 'the response headers are too large');
  if Length(AFragment) > 0 then
  begin
    Size := Length(FBlock);
    SetLength(FBlock, Size + Length(AFragment));
    Move(AFragment[0], FBlock[Size], Length(AFragment));
  end;
  if AFlags and FLAG_END_HEADERS = 0 then
    Exit;

  { Every block changes the table, a closed stream's too. }
  IsWithinLimit := FDecoder.Decode(FBlock, FMaximumHeaderBytes, Headers);
  Size := Length(FBlock);
  FBlock := nil;
  Stream := FindOpenStream(FBlockIdentifier);
  FBlockIdentifier := 0;
  if not Assigned(Stream) then
    Exit;
  if IsWithinLimit then
    ReadFields(Stream, Headers, Size, FBlockEndsStream)
  else
    ResetStream(Stream, CODE_CANCEL,
      Format(HEADER_LIMIT_ERROR, [FMaximumHeaderBytes]));
end;

// RFC 9113 sections 8.1 to 8.3
procedure THTTP2Session.ReadFields(const AStream: THTTP2Stream;
  const AHeaders: THTTPHeaders; const ABlockBytes: Integer;
  const AEndsStream: Boolean);
const
  FIRST_STATUS = 100;
var
  Declared: Int64;
  Fields: THTTPHeaders;
  First, Index, Status: Integer;

  procedure Refuse(const AReason: string);
  begin
    ResetStream(AStream, CODE_PROTOCOL_ERROR,
      Format(MALFORMED_RESPONSE_ERROR, [AReason]));
  end;

begin
  if AStream.FAnsweredNanoseconds = 0 then
    AStream.FAnsweredNanoseconds := MonotonicNanoseconds;
  First := 0;
  Status := 0;
  { A second block is the trailer section, which has no status. }
  if AStream.FStatusCode = 0 then
  begin
    if (Length(AHeaders) = 0) or (AHeaders[0].Name <> ':status') then
    begin
      Refuse('no status');
      Exit;
    end;
    Status := ParseStatus(AHeaders[0].Value);
    if (Status < FIRST_STATUS) or
       (Status = HTTP_STATUS_SWITCHING_PROTOCOLS) then
    begin
      Refuse('a status that is none');
      Exit;
    end;
    First := 1;
  end;
  Fields := Copy(AHeaders, First, Length(AHeaders));
  for Index := 0 to High(Fields) do
  begin
    if not IsValidField(Fields[Index]) or
       IsConnectionHeader(Fields[Index].Name) then
    begin
      Refuse('a header field HTTP/2 does not allow');
      Exit;
    end;
    Fields[Index].Value := Trim(Fields[Index].Value);
  end;

  if AStream.FStatusCode <> 0 then
  begin
    if not AEndsStream then
      Refuse('a second header block')
    else
      CompleteResponse(AStream);
    Exit;
  end;
  { An interim response: the final one follows. }
  if IsHTTPInterimStatus(Status) then
  begin
    if AEndsStream then
      Refuse('no final status');
    Exit;
  end;

  try
    if not TryGetHTTPContentLength(Fields, Declared) then
      Declared := -1;
  except
    on E: EHTTPError do
    begin
      ResetStream(AStream, CODE_PROTOCOL_ERROR, E.Message);
      Exit;
    end;
  end;

  FEmptyFrameCount := 0;
  AStream.FStatusCode := Status;
  AStream.FHeaders := Fields;
  AStream.FHeaderBytes := ABlockBytes;
  AStream.FHasNoResponseBody := AStream.FHasNoResponseBody or
    HTTPStatusHasNoBody(Status);
  if not AStream.FHasNoResponseBody then
    AStream.FDeclaredLength := Declared;
  if AStream.FDeclaredLength > AStream.FMaximumBodyBytes then
    RefuseLargeBody(AStream)
  else if AEndsStream then
    CompleteResponse(AStream);
end;

procedure THTTP2Session.CompleteResponse(const AStream: THTTP2Stream);
begin
  if (AStream.FDeclaredLength >= 0) and
     (AStream.FDeclaredLength <> AStream.FBodyLength) then
  begin
    ResetStream(AStream, CODE_PROTOCOL_ERROR, SHORT_BODY_ERROR);
    Exit;
  end;
  { The server answered without the rest of the request (section 8.1). }
  if not AStream.IsRequestSent then
    ResetStream(AStream, CODE_NO_ERROR, '')
  else
    EndStream(AStream, '');
end;

procedure THTTP2Session.ReadReset(const AIdentifier: Integer;
  const APayload: TBytes);
var
  Code: Cardinal;
  Error: string;
  Stream: THTTP2Stream;
begin
  CheckUsed(AIdentifier);
  CheckLength(APayload, NUMBER_BYTES);
  Stream := FindOpenStream(AIdentifier);
  if not Assigned(Stream) then
    Exit;
  Code := ReadNumber(APayload, 0);
  Error := 'HTTP/2 stream reset by the server: ' + CodeName(Code);
  if Code = CODE_REFUSED_STREAM then
    RefuseStream(Stream, Error)
  else
    EndStream(Stream, Error);
end;

procedure THTTP2Session.ReadSettings(const AFlags: Byte;
  const APayload: TBytes);
var
  Offset: Integer;
  Setting: Word;
  Stream: THTTP2Stream;
  Value: Cardinal;
begin
  if AFlags and FLAG_ACKNOWLEDGED <> 0 then
  begin
    CheckLength(APayload, 0);
    Exit;
  end;
  if Length(APayload) mod SETTING_BYTES <> 0 then
    Fail(CODE_FRAME_SIZE_ERROR, WRONG_SIZE_ERROR);
  if not FHasPeerSettings then
    FPeerStreamsMaximum := High(Cardinal);
  FHasPeerSettings := True;
  Offset := 0;
  while Offset < Length(APayload) do
  begin
    Setting := APayload[Offset] shl 8 or APayload[Offset + 1];
    Value := ReadNumber(APayload, Offset + 2);
    Inc(Offset, SETTING_BYTES);
    case Setting of
      SETTING_ENABLE_PUSH:
        if Value <> 0 then
          Fail(CODE_PROTOCOL_ERROR, WRONG_SETTINGS_ERROR);
      SETTING_MAX_CONCURRENT_STREAMS:
        FPeerStreamsMaximum := Value;
      SETTING_INITIAL_WINDOW_SIZE:
        begin
          if Value > WINDOW_MAXIMUM then
            Fail(CODE_FLOW_CONTROL_ERROR, LARGE_WINDOW_ERROR);
          { The change counts for the open streams too, and may leave a window
            below zero (section 6.9.2). }
          for Stream in FStreams do
          begin
            if Stream.FIsFinished then
              Continue;
            Inc(Stream.FSendWindow, Int64(Value) - FPeerStreamWindow);
            if Stream.FSendWindow > WINDOW_MAXIMUM then
              Fail(CODE_FLOW_CONTROL_ERROR, LARGE_WINDOW_ERROR);
          end;
          FPeerStreamWindow := Value;
        end;
      SETTING_MAX_FRAME_SIZE:
        if (Value < FRAME_PAYLOAD_MAXIMUM) or
           (Value > FRAME_SIZE_SETTING_MAXIMUM) then
          Fail(CODE_PROTOCOL_ERROR, WRONG_SETTINGS_ERROR);
    end;
  end;
  AppendFrame(FRAME_SETTINGS, FLAG_ACKNOWLEDGED, 0, nil);
end;

procedure THTTP2Session.ReadGoAway(const APayload: TBytes);
var
  LastIdentifier: Integer;
  Stream: THTTP2Stream;
begin
  if Length(APayload) < GOAWAY_BYTES then
    Fail(CODE_FRAME_SIZE_ERROR, WRONG_SIZE_ERROR);
  FIsGoingAway := True;
  LastIdentifier := Integer(ReadNumber(APayload, 0) and IDENTIFIER_MASK);
  for Stream in FStreams do
    if not Stream.FIsFinished and (Stream.FIdentifier > LastIdentifier) then
      RefuseStream(Stream, 'HTTP/2 connection closed by the server: ' +
        CodeName(ReadNumber(APayload, NUMBER_BYTES)));
end;

procedure THTTP2Session.ReadWindowUpdate(const AIdentifier: Integer;
  const APayload: TBytes);
var
  Stream: THTTP2Stream;
  Value: Integer;
begin
  CheckLength(APayload, NUMBER_BYTES);
  Value := Integer(ReadNumber(APayload, 0) and WINDOW_MAXIMUM);
  if AIdentifier = 0 then
  begin
    if Value = 0 then
      Fail(CODE_PROTOCOL_ERROR, 'the server''s window does not grow');
    Inc(FSendWindow, Value);
    if FSendWindow > WINDOW_MAXIMUM then
      Fail(CODE_FLOW_CONTROL_ERROR, LARGE_WINDOW_ERROR);
    Exit;
  end;
  CheckUsed(AIdentifier);
  Stream := FindOpenStream(AIdentifier);
  if not Assigned(Stream) then
    Exit;
  Inc(Stream.FSendWindow, Value);
  if Value = 0 then
    ResetStream(Stream, CODE_PROTOCOL_ERROR,
      Format(MALFORMED_RESPONSE_ERROR, ['a window that does not grow']))
  else if Stream.FSendWindow > WINDOW_MAXIMUM then
    ResetStream(Stream, CODE_FLOW_CONTROL_ERROR,
      Format(MALFORMED_RESPONSE_ERROR, ['a window that is too large']));
end;

end.
