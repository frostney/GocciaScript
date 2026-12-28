unit HTTPClient.ResponseReader;

{ Reading one HTTP/1.1 response (RFC 9112) off a connection. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.Connection,
  HTTPClient.Limits,
  HTTPClient.Recorder,
  HTTPClient.Types;

const
  { How much one receive asks for: a whole TLS record. }
  HTTP_RECEIVE_BYTES = 16 * 1024;

type
  { A connection an earlier request used ended without an answer: the server
    closed it while it was idle. }
  EHTTPNoResponse = class(EHTTPError);

  THTTPResponseReader = class
  private
    FConnection: THTTPConnection;
    FLimits: THTTPRequestLimits;
    FRecorder: THTTPExchangeRecorder;
    FMaxHeaderBytes: Integer;
    FMaxBodyBytes: Integer;
    { What arrived and was not read yet, FPending[0..FPendingCount - 1].
      Bytes throughout, never text: a body can hold any of them. }
    FPending: TBytes;
    FPendingCount: Integer;
    FHasAnswered: Boolean;
    FResponse: THTTPResponse;
    { The body so far, FResponse.Body[0..FBodyCount - 1]. }
    FBodyCount: Integer;
    FIsReused: Boolean;
    { The server keeps the connection open, and it is certain where the
      response ends. }
    FIsPersistent: Boolean;
    FIsReusable: Boolean;

    function Fill: Boolean;
    procedure AwaitAnswer;
    function PendingLength(const AEnd: array of Byte; const ALimit: Integer;
      const AEndedError, ALimitError: string): Integer;
    function TakeText(const ALength, AEndLength: Integer): string;
    procedure RequireBodyRoom(const ALength: Int64);
    procedure TakeBody(const ALength: Integer);
    procedure ReadHead;
    procedure ReadBody;
    procedure ReadChunkedBody;
    procedure ReadChunk(const ALength: Int64);
    procedure ReadTrailer;
    procedure ReadBodyOfLength(const ALength: Integer);
    procedure ReadBodyToEnd;
  public
    { AOptions limits the head and the body. With AIsReused, a connection that
      turns out to be closed raises EHTTPNoResponse. }
    constructor Create(const AConnection: THTTPConnection;
      const AIsReused: Boolean; const AOptions: THTTPRequestOptions;
      const ALimits: THTTPRequestLimits;
      const ARecorder: THTTPExchangeRecorder);
    { The final response to a request with AMethod, after any interim ones.
      A redirect's body is left unread with ASkipRedirectBody. Leaves
      FinalURL and Redirected to the caller. }
    function Read(const AMethod: string;
      const ASkipRedirectBody: Boolean): THTTPResponse;
    { After Read: whether another request may follow on the connection. }
    property IsReusable: Boolean read FIsReusable;
  end;

implementation

uses
  Math,

  HTTPClient.Framing;

const
  CARRIAGE_RETURN = 13;
  LINE_FEED = 10;
  LINE_END: array[0..1] of Byte = (CARRIAGE_RETURN, LINE_FEED);
  HEAD_END: array[0..3] of Byte = (CARRIAGE_RETURN, LINE_FEED,
    CARRIAGE_RETURN, LINE_FEED);
  CRLF = #13#10;
  STATUS_LINE_PREFIX = 'HTTP/';
  NO_HEAD_ERROR = 'Invalid HTTP response: no header terminator';
  TRUNCATED_CHUNKED_ERROR = 'Invalid HTTP response: truncated chunked body';
  MALFORMED_CHUNKED_ERROR = 'Invalid HTTP response: malformed chunked body';

function ParseHeaderLine(const ALine: string): THTTPHeader;
var
  Colon: Integer;
begin
  Colon := Pos(':', ALine);
  if Colon = 0 then
    Colon := Length(ALine) + 1;
  Result.Name := LowerCase(Trim(Copy(ALine, 1, Colon - 1)));
  Result.Value := Trim(Copy(ALine, Colon + 1, Length(ALine)));
end;

{ The start of ALines up to CRLF, which it is removed with. }
function TakeLine(var ALines: string): string;
var
  LineEnd: Integer;
begin
  LineEnd := Pos(CRLF, ALines);
  if LineEnd = 0 then
    LineEnd := Length(ALines) + 1;
  Result := Copy(ALines, 1, LineEnd - 1);
  ALines := Copy(ALines, LineEnd + Length(CRLF), Length(ALines));
end;

{ A field line (RFC 9112 section 5): a token, a colon and a value without
  CR, LF or NUL. }
function IsFieldLine(const ALine: string): Boolean;
var
  Colon, I: Integer;
begin
  Colon := Pos(':', ALine);
  if not IsHTTPToken(Copy(ALine, 1, Colon - 1)) then
    Exit(False);
  for I := Colon + 1 to Length(ALine) do
    case ALine[I] of
      #0, #10, #13: Exit(False);
    end;
  Result := True;
end;

{ An HTTP/1.x version, a space, a status of three digits and, after another
  space, any text. }
function IsStatusLine(const ALine: string): Boolean;
const
  FORM = 'HTTP/1.0 000';
var
  I: Integer;
begin
  Result := (Length(ALine) = Length(FORM)) or
    (Length(ALine) > Length(FORM)) and (ALine[Length(FORM) + 1] = ' ');
  for I := 1 to Length(FORM) do
    if FORM[I] = '0' then
      Result := Result and (ALine[I] >= '0') and (ALine[I] <= '9')
    else
      Result := Result and (ALine[I] = FORM[I]);
end;

{ Whether AHeaders leave no doubt about where the message ends (RFC 9112
  section 6.3): bytes that follow it could otherwise be read as an answer to
  the next request. }
function HasCertainEnd(const AHeaders: THTTPHeaders): Boolean;
var
  Codings, Ignored: string;
  Header: THTTPHeader;
begin
  Codings := '';
  for Header in AHeaders do
    if Header.Name = 'transfer-encoding' then
      Codings := Codings + ',' + LowerCase(Header.Value);
  Result := (Codings = '') or (Codings = ',chunked') and
    not TryGetHTTPHeader(AHeaders, 'content-length', Ignored);
end;

{ RFC 9112 section 9.3. }
function AsksToClose(const AHeaders: THTTPHeaders): Boolean;
var
  Header: THTTPHeader;
begin
  for Header in AHeaders do
    if (Header.Name = 'connection') and
       (Pos('close', LowerCase(Header.Value)) > 0) then
      Exit(True);
  Result := False;
end;

constructor THTTPResponseReader.Create(const AConnection: THTTPConnection;
  const AIsReused: Boolean; const AOptions: THTTPRequestOptions;
  const ALimits: THTTPRequestLimits; const ARecorder: THTTPExchangeRecorder);
begin
  inherited Create;
  FConnection := AConnection;
  FIsReused := AIsReused;
  FMaxHeaderBytes := AOptions.MaxResponseHeaderBytes;
  FMaxBodyBytes := Integer(AOptions.MaxResponseBodyBytes);
  FLimits := ALimits;
  FRecorder := ARecorder;
end;

{ Waits for more bytes. False when the peer ended the connection. }
function THTTPResponseReader.Fill: Boolean;
var
  Buffer: array[0..HTTP_RECEIVE_BYTES - 1] of Byte;
  Count: Integer;
begin
  Count := FConnection.Receive(Buffer, FLimits);
  Result := Count > 0;
  if not Result then
    Exit;
  if not FHasAnswered then
    FRecorder.BeginStep(hesReceive);
  FHasAnswered := True;
  if Length(FPending) - FPendingCount < Count then
    SetLength(FPending, Max(FPendingCount + Count, 2 * Length(FPending)));
  Move(Buffer[0], FPending[FPendingCount], Count);
  Inc(FPendingCount, Count);
end;

{ Waits for the first bytes on a reused connection. }
procedure THTTPResponseReader.AwaitAnswer;
begin
  try
    if Fill then
      Exit;
  except
    on E: EHTTPError do
    begin
      if IsLimitError(E) then
        raise;
      raise EHTTPNoResponse.Create(E.Message);
    end;
  end;
  raise EHTTPNoResponse.Create(NO_HEAD_ERROR);
end;

{ How many bytes come before AEnd, reading on until it arrives. With AEnd they
  may be no more than ALimit. }
function THTTPResponseReader.PendingLength(const AEnd: array of Byte;
  const ALimit: Integer; const AEndedError, ALimitError: string): Integer;
begin
  Result := 0;
  repeat
    while Result <= FPendingCount - Length(AEnd) do
    begin
      if CompareMem(@FPending[Result], @AEnd[0], Length(AEnd)) then
      begin
        if Result > ALimit - Length(AEnd) then
          raise EHTTPError.Create(ALimitError);
        Exit;
      end;
      Inc(Result);
    end;
    if FPendingCount >= ALimit then
      raise EHTTPError.Create(ALimitError);
  until not Fill;
  raise EHTTPError.Create(AEndedError);
end;

{ Reads ALength pending bytes and the AEndLength that end them, one
  character for each byte. }
function THTTPResponseReader.TakeText(const ALength,
  AEndLength: Integer): string;
var
  I: Integer;
begin
  Result := '';
  SetLength(Result, ALength);
  for I := 0 to ALength - 1 do
    Result[I + 1] := Char(FPending[I]);
  Dec(FPendingCount, ALength + AEndLength);
  if FPendingCount > 0 then
    Move(FPending[ALength + AEndLength], FPending[0], FPendingCount);
end;

procedure THTTPResponseReader.RequireBodyRoom(const ALength: Int64);
begin
  if ALength > FMaxBodyBytes - FBodyCount then
    raise EHTTPResponseTooLarge.CreateForLimit(FMaxBodyBytes);
end;

{ Moves the first ALength pending bytes to the body. }
procedure THTTPResponseReader.TakeBody(const ALength: Integer);
begin
  if ALength = 0 then
    Exit;
  RequireBodyRoom(ALength);
  if Length(FResponse.Body) - FBodyCount < ALength then
    { Doubling, so a long body is not copied for every part of it. }
    SetLength(FResponse.Body, Max(FBodyCount + ALength,
      Integer(Min(2 * Int64(FBodyCount), FMaxBodyBytes))));
  Move(FPending[0], FResponse.Body[FBodyCount], ALength);
  Inc(FBodyCount, ALength);
  Dec(FPendingCount, ALength);
  if FPendingCount > 0 then
    Move(FPending[ALength], FPending[0], FPendingCount);
end;

{ Reads the final head. The limit holds for it and the interim ones before it
  together, so that a server cannot send those without end. }
procedure THTTPResponseReader.ReadHead;
var
  Head, Protocol, StatusLine: string;
  HeadBytes, HeadLength, Space: Integer;
begin
  if FIsReused then
    AwaitAnswer;
  HeadBytes := 0;
  repeat
    HeadLength := PendingLength(HEAD_END, FMaxHeaderBytes - HeadBytes,
      NO_HEAD_ERROR, Format('HTTP response headers exceed configured limit of %d bytes',
      [FMaxHeaderBytes]));
    Inc(HeadBytes, HeadLength + Length(HEAD_END));
    Head := TakeText(HeadLength, Length(HEAD_END));

    StatusLine := TakeLine(Head);
    { What an earlier response left behind is no status line. }
    if FIsReused and not IsStatusLine(StatusLine) then
      raise EHTTPNoResponse.Create(
        'Invalid HTTP response: malformed status line');
    FIsPersistent := IsStatusLine(StatusLine);
    Space := Pos(' ', StatusLine);
    if Space = 0 then
      Space := Length(StatusLine) + 1;
    Protocol := Copy(StatusLine, 1, Space - 1);
    StatusLine := Copy(StatusLine, Space + 1, Length(StatusLine));
    Space := Pos(' ', StatusLine);
    if Space = 0 then
      Space := Length(StatusLine) + 1;
    FResponse.StatusCode := StrToIntDef(Copy(StatusLine, 1, Space - 1), 0);
    FResponse.StatusText := Copy(StatusLine, Space + 1, Length(StatusLine));
    if FResponse.StatusCode = HTTP_STATUS_SWITCHING_PROTOCOLS then
      raise EHTTPError.Create(
        'Invalid HTTP response: an upgrade no request asked for');
    { A server says 408 as it closes an idle connection (RFC 9110 section
      15.5.9). One that sent an interim response has the request. }
    if FIsReused and (FResponse.StatusCode = HTTP_STATUS_REQUEST_TIMEOUT) then
      raise EHTTPNoResponse.Create('HTTP connection closed while it was idle');
    FIsReused := False;
  until not IsHTTPInterimStatus(FResponse.StatusCode);

  while Head <> '' do
  begin
    SetLength(FResponse.Headers, Length(FResponse.Headers) + 1);
    FResponse.Headers[High(FResponse.Headers)] :=
      ParseHeaderLine(TakeLine(Head));
  end;
  if Copy(Protocol, 1, Length(STATUS_LINE_PREFIX)) <> STATUS_LINE_PREFIX then
    Protocol := '';
  FRecorder.SetResponse(Protocol, FResponse,
    HeadLength + Length(HEAD_END));
  FIsPersistent := FIsPersistent and (Protocol = 'HTTP/1.1') and
    HasCertainEnd(FResponse.Headers) and not AsksToClose(FResponse.Headers);
end;

procedure THTTPResponseReader.ReadBody;
var
  DeclaredLength: Int64;
  TransferEncoding: string;
begin
  if TryGetHTTPHeader(FResponse.Headers, 'transfer-encoding',
     TransferEncoding) and
     (Pos('chunked', LowerCase(TransferEncoding)) > 0) then
    ReadChunkedBody
  else if TryGetHTTPContentLength(FResponse.Headers, DeclaredLength) then
  begin
    RequireBodyRoom(DeclaredLength);
    ReadBodyOfLength(Integer(DeclaredLength));
  end
  else
  begin
    FIsPersistent := False;
    ReadBodyToEnd;
  end;
end;

procedure THTTPResponseReader.ReadChunkedBody;
var
  ChunkLength: Int64;
  Line: string;
  Semicolon: Integer;
begin
  repeat
    Line := TakeText(PendingLength(LINE_END,
      FMaxHeaderBytes + Length(LINE_END), TRUNCATED_CHUNKED_ERROR,
      Format('HTTP chunk-size line exceeds configured limit of %d bytes',
      [FMaxHeaderBytes])), Length(LINE_END));
    Semicolon := Pos(';', Line);
    if Semicolon > 0 then
      SetLength(Line, Semicolon - 1);
    Line := Trim(Line);
    if not TryParseHTTPLength(Line, 16, ChunkLength) then
      raise EHTTPError.CreateFmt('Invalid HTTP chunk size: %s', [Line]);
    RequireBodyRoom(ChunkLength);
    if ChunkLength > 0 then
      ReadChunk(ChunkLength);
  until ChunkLength = 0;
  ReadTrailer;
end;

procedure THTTPResponseReader.ReadChunk(const ALength: Int64);
var
  Part, Remaining: Integer;
begin
  { The chunk with its CRLF must fit an Integer, even when the caller permits
    that body. }
  if ALength > High(Integer) - Length(LINE_END) then
    raise EHTTPError.CreateFmt(
      'HTTP chunk size exceeds supported frame limit of %d bytes',
      [High(Integer) - Length(LINE_END)]);
  Remaining := Integer(ALength);
  while Remaining > 0 do
  begin
    if (FPendingCount = 0) and not Fill then
      raise EHTTPError.Create(TRUNCATED_CHUNKED_ERROR);
    Part := Min(FPendingCount, Remaining);
    TakeBody(Part);
    Dec(Remaining, Part);
  end;
  while FPendingCount < Length(LINE_END) do
    if not Fill then
      raise EHTTPError.Create(TRUNCATED_CHUNKED_ERROR);
  if TakeText(Length(LINE_END), 0) <> CRLF then
    raise EHTTPError.Create(MALFORMED_CHUNKED_ERROR);
end;

{ The field lines after the last chunk, which are checked and dropped, and the
  empty line that ends the message (RFC 9112 section 7.1.2). }
procedure THTTPResponseReader.ReadTrailer;
var
  Line: string;
  TrailerBytes: Integer;
begin
  TrailerBytes := 0;
  repeat
    Line := TakeText(PendingLength(LINE_END,
      FMaxHeaderBytes - TrailerBytes, TRUNCATED_CHUNKED_ERROR,
      Format('HTTP response trailer exceeds configured limit of %d bytes',
      [FMaxHeaderBytes])), Length(LINE_END));
    Inc(TrailerBytes, Length(Line) + Length(LINE_END));
    if (Line <> '') and not IsFieldLine(Line) then
      raise EHTTPError.Create(MALFORMED_CHUNKED_ERROR);
  until Line = '';
end;

procedure THTTPResponseReader.ReadBodyOfLength(const ALength: Integer);
begin
  while FBodyCount < ALength do
  begin
    if (FPendingCount = 0) and not Fill then
      raise EHTTPError.Create(
        'Invalid HTTP response: truncated fixed-length body');
    TakeBody(Min(FPendingCount, ALength - FBodyCount));
  end;
end;

procedure THTTPResponseReader.ReadBodyToEnd;
begin
  repeat
    TakeBody(FPendingCount);
  until not Fill;
end;

function THTTPResponseReader.Read(const AMethod: string;
  const ASkipRedirectBody: Boolean): THTTPResponse;
begin
  FResponse := Default(THTTPResponse);
  FBodyCount := 0;
  FIsReusable := False;
  ReadHead;
  if (AMethod <> 'HEAD') and
     not HTTPStatusHasNoBody(FResponse.StatusCode) then
    if ASkipRedirectBody and IsHTTPRedirectStatus(FResponse.StatusCode) then
      FIsPersistent := False
    else
      ReadBody;
  { Bytes past the response belong to no request. }
  FIsReusable := FIsPersistent and (FPendingCount = 0);
  SetLength(FResponse.Body, FBodyCount);
  Result := FResponse;
end;

end.
