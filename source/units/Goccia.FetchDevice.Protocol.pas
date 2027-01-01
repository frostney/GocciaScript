unit Goccia.FetchDevice.Protocol;

{ The engine's side of the fetch device's contract: a request's JSON, an
  answer's line and body, and the checks the transport (Goccia.CLI.FetchDevice)
  makes on what a host reports. The contract, its fields and what each host
  checks are described once, in docs/webassembly.md#fetch-through-the-host
  (ADR 0237); scripts/lib/fetch-device-codec.mjs is the hosts' side. }

{$I Goccia.inc}

interface

uses
  SysUtils,

  HTTPClient.Types,

  Goccia.Capabilities;

const
  { The device a host offers: a file in a directory it preopens. }
  FETCH_DEVICE_PATH = '/.goccia/fetch';
  FETCH_DEVICE_VERSION = 1;
  { How long past the engine's deadline the host may still answer, so that
    the engine's deadline, which ends the run or aborts the signal, comes
    first, as a worker's socket timeout runs past it by
    FETCH_DEADLINE_SLACK_MS (Goccia.Fetch, 2000 ms). Shorter than that: the
    module waits in the device's read on its one thread and looks at its
    deadline as soon as the read returns, so a little past the deadline
    suffices, and it must stay at least 500 ms below the playground's kill
    grace (KILL_GRACE_MS, 1500 ms, in website/src/lib/engine-args.ts), so
    that a run stuck in a request reports its own --timeout before the page
    terminates its worker. The device's hosts take the same value from
    scripts/lib/fetch-device-codec.mjs, and
    website/src/__tests__/fetch-device.test.ts checks that they agree, that
    it is below FETCH_DEADLINE_SLACK_MS and that margin. }
  FETCH_DEVICE_DEADLINE_SLACK_MS = 500;
  { The longest answer line a reader takes before the body. }
  FETCH_DEVICE_MAX_HEAD_BYTES = 1024 * 1024;
  { The longest answer a reader takes at any response limit. An answer's
    places are Integers, and on a 32-bit target a dynamic array with its
    header has to stay below High(Integer) too. }
  FETCH_DEVICE_MAX_ANSWER_BYTES = High(Integer) - 65536;
  { The TypeError of an answer that breaks the contract, %s saying how. }
  FETCH_DEVICE_MALFORMED_ANSWER = 'fetch device answered malformed data: %s';

type
  EGocciaFetchDeviceAnswer = class(Exception);

  { A device's answer, decoded: a response, or a network error. }
  TGocciaFetchDeviceAnswer = record
    Ok: Boolean;
    Response: THTTPResponse;
    FinalMethod: string;
    ErrorMessage: string;
    DeniedScope: string;
  end;

{ The request as the device receives it: UTF-8 JSON, followed when ABody is
  non-empty by a line feed and exactly `bodyLength` bytes of body.
  ATimeoutMilliseconds is the engine's time left (0: no deadline); the device
  gets it with FETCH_DEVICE_DEADLINE_SLACK_MS more. ACapabilities' net rules
  go with it (NetRulesJSON), for a host that checks redirect hops and resolved
  addresses itself. }
function EncodeFetchDeviceRequest(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ARedirect: THTTPRedirectMode;
  const ATimeoutMilliseconds, AMaxResponseBytes: Integer;
  const ACapabilities: TGocciaCapabilities;
  const ABody: TBytes = nil): TBytes;
{ The device's answer. Raises EGocciaFetchDeviceAnswer for one that breaks
  the contract; the engine holds a response to the rules a network response
  meets (the ceiling among them). }
function DecodeFetchDeviceAnswer(const AAnswer: TBytes): TGocciaFetchDeviceAnswer;
{ The longest answer the transport takes when a response body may have
  AMaxResponseBytes: the longest answer line, its line feed and that body, but
  never more than FETCH_DEVICE_MAX_ANSWER_BYTES. }
function FetchDeviceAnswerLimit(const AMaxResponseBytes: Integer): Integer;
{ Whether the transport refuses a destination before or after the device
  sees it: one ACapabilities refuse by name, or a name only the private
  scope allows (AllowsNetHostUnresolved), since a host that cannot report
  the address it reached may have reached any. AScope is the refused
  destination (HTTPDestinationScope), AReason why, host-side text for the
  audit. False for a URL that does not parse, which the engine refuses
  itself. }
function FetchDeviceDestinationRefused(
  const ACapabilities: TGocciaCapabilities; const AURL: string;
  out AScope, AReason: string; const AMethod: string = ''): Boolean;
{ The same for the final URL of a host's answer. When AFinalMethod is
  supplied (for example by a host that follows redirects itself), no extra
  check is needed if the URL did not change and the method stayed the same,
  and otherwise the final destination is judged for AFinalMethod. When
  AFinalMethod is omitted for a method other than GET and HEAD (for example
  from browser XHR, which cannot distinguish a non-redirected POST from a
  same-URL 303 downgraded to GET), the final destination is judged
  conservatively against both that method and GET even when the URL did not
  change. }
function FetchDeviceFinalURLRefused(const ACapabilities: TGocciaCapabilities;
  const ARequestURL, AFinalURL: string; out AScope, AReason: string;
  const AMethod: string = ''; const ARedirected: Boolean = False;
  const AFinalMethod: string = ''): Boolean;
{ Whether ACapabilities let a host that opens connections itself send AMethod
  to AURL, as given in a request or a redirect: before it looks the name up,
  with AAddress empty, and for an address the name resolved to. The checks
  are the client's of the engine, and FetchDeviceDestinationRefused's of a
  name that only the private scope allows. False for an AURL that fetch()
  refuses, an AAddress that is no address or not the one AURL names, and a
  method fetch() does not have, the empty one included. Raises ENativeWorkStopped, as
  NormalizeHTTPRequestURL does. }
function FetchDeviceDestinationAllowed(
  const ACapabilities: TGocciaCapabilities;
  const AURL, AMethod, AAddress: string): Boolean;

implementation

uses
  Math,

  HTTPClient.NetworkAddress,

  Goccia.HTTP,
  Goccia.JSON.Utils,
  Goccia.JSONParser;

const
  LINE_FEED = 10;
  LINE_FEED_BYTES = 1;
  REDIRECT_MODE_NAMES: array[THTTPRedirectMode] of string = (
    'follow', 'error', 'manual');

type
  TAnswerField = (afNone, afOk, afStatus, afStatusText, afURL, afRedirected,
    afFinalMethod, afHeaders, afBodyLength, afError, afDeniedScope);

  { The answer line's fields, read as JSON events: unknown fields are
    skipped, so a host may add some. }
  TFetchDeviceAnswerReader = class(TAbstractJSONParser)
  private
    FLevel: Integer;
    FField: TAnswerField;
    FPair: array of string;
    FHeaders: THTTPHeaders;
    procedure Malformed(const AProblem: string);
    procedure ExpectScalar(const AKind: string);
  protected
    procedure OnNull; override;
    procedure OnBoolean(const AValue: Boolean); override;
    procedure OnString(const AValue: string); override;
    procedure OnInteger(const AValue: Int64); override;
    procedure OnFloat(const AValue: Double); override;
    procedure OnBeginObject; override;
    procedure OnObjectKey(const AKey: string); override;
    procedure OnEndObject; override;
    procedure OnBeginArray; override;
    procedure OnEndArray; override;
  public
    HasOk, Ok, HasStatus, HasBodyLength, Redirected: Boolean;
    Status: Integer;
    BodyLength: Int64;
    StatusText, URL, FinalMethod, ErrorMessage, DeniedScope: string;
    procedure Read(const AText: string);
    property Headers: THTTPHeaders read FHeaders;
  end;

procedure TFetchDeviceAnswerReader.Malformed(const AProblem: string);
begin
  raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
    [AProblem]));
end;

{ A scalar where one is expected: at the answer's top level, or as a header
  pair's element. A field the reader does not know takes any value. }
procedure TFetchDeviceAnswerReader.ExpectScalar(const AKind: string);
begin
  if FLevel = 0 then
    Malformed('the answer is not an object');
  if (FLevel = 1) and (FField = afHeaders) then
    Malformed('"headers" is not an array');
  if (FLevel = 2) and (FField = afHeaders) then
    Malformed('a header is not a [name, value] pair');
  if (FLevel = 3) and (FField = afHeaders) and (AKind <> 'string') then
    Malformed('a header name or value is not a string');
end;

procedure TFetchDeviceAnswerReader.OnNull;
begin
  ExpectScalar('null');
  if (FLevel = 1) and (FField <> afNone) then
    Malformed('a field is null');
end;

procedure TFetchDeviceAnswerReader.OnBoolean(const AValue: Boolean);
begin
  ExpectScalar('boolean');
  if FLevel <> 1 then
    Exit;
  case FField of
    afOk:
      begin
        HasOk := True;
        Ok := AValue;
      end;
    afRedirected:
      Redirected := AValue;
    afNone:
      ;
  else
    Malformed('a field has the wrong type');
  end;
end;

procedure TFetchDeviceAnswerReader.OnString(const AValue: string);
begin
  ExpectScalar('string');
  if FLevel = 3 then
  begin
    if FField = afHeaders then
    begin
      SetLength(FPair, Length(FPair) + 1);
      FPair[High(FPair)] := AValue;
    end;
    Exit;
  end;
  if FLevel <> 1 then
    Exit;
  case FField of
    afStatusText:
      StatusText := AValue;
    afURL:
      URL := AValue;
    afFinalMethod:
      begin
        if not IsReadOnlyHTTPMethod(AValue) and (AValue <> 'POST') and
           (AValue <> 'PUT') and (AValue <> 'PATCH') and
           (AValue <> 'DELETE') then
          Malformed('"finalMethod" must be GET, HEAD, POST, PUT, PATCH, ' +
            'or DELETE');
        FinalMethod := AValue;
      end;
    afError:
      ErrorMessage := AValue;
    afDeniedScope:
      DeniedScope := AValue;
    afNone:
      ;
  else
    Malformed('a field has the wrong type');
  end;
end;

procedure TFetchDeviceAnswerReader.OnInteger(const AValue: Int64);
begin
  ExpectScalar('integer');
  if FLevel <> 1 then
    Exit;
  case FField of
    afStatus:
      begin
        if (AValue < Low(Integer)) or (AValue > High(Integer)) then
          Malformed('"status" is out of range');
        HasStatus := True;
        Status := Integer(AValue);
      end;
    afBodyLength:
      begin
        HasBodyLength := True;
        BodyLength := AValue;
      end;
    afNone:
      ;
  else
    Malformed('a field has the wrong type');
  end;
end;

procedure TFetchDeviceAnswerReader.OnFloat(const AValue: Double);
begin
  ExpectScalar('number');
  if (FLevel = 1) and (FField <> afNone) then
    Malformed('a field has the wrong type');
end;

procedure TFetchDeviceAnswerReader.OnBeginObject;
begin
  if (FLevel = 1) and (FField <> afNone) then
    Malformed('a field has the wrong type');
  if (FLevel >= 2) and (FField = afHeaders) then
    Malformed('a header is not a [name, value] pair');
  Inc(FLevel);
  if FLevel = 1 then
    FField := afNone;
end;

procedure TFetchDeviceAnswerReader.OnObjectKey(const AKey: string);
begin
  if FLevel <> 1 then
    Exit;
  if AKey = 'ok' then
    FField := afOk
  else if AKey = 'status' then
    FField := afStatus
  else if AKey = 'statusText' then
    FField := afStatusText
  else if AKey = 'url' then
    FField := afURL
  else if AKey = 'redirected' then
    FField := afRedirected
  else if AKey = 'finalMethod' then
    FField := afFinalMethod
  else if AKey = 'headers' then
    FField := afHeaders
  else if AKey = 'bodyLength' then
    FField := afBodyLength
  else if AKey = 'error' then
    FField := afError
  else if AKey = 'deniedScope' then
    FField := afDeniedScope
  else
    FField := afNone;
end;

procedure TFetchDeviceAnswerReader.OnEndObject;
begin
  Dec(FLevel);
end;

procedure TFetchDeviceAnswerReader.OnBeginArray;
begin
  if FLevel = 0 then
    Malformed('the answer is not an object');
  if FField = afHeaders then
  begin
    if FLevel >= 3 then
      Malformed('a header name or value is not a string');
    if FLevel = 2 then
      FPair := nil;
  end
  else if FLevel = 1 then
  begin
    if FField <> afNone then
      Malformed('a field has the wrong type');
  end;
  Inc(FLevel);
end;

procedure TFetchDeviceAnswerReader.OnEndArray;
begin
  Dec(FLevel);
  if (FLevel = 2) and (FField = afHeaders) then
  begin
    if Length(FPair) <> 2 then
      Malformed('a header is not a [name, value] pair');
    SetLength(FHeaders, Length(FHeaders) + 1);
    FHeaders[High(FHeaders)].Name := FPair[0];
    FHeaders[High(FHeaders)].Value := FPair[1];
  end;
end;

procedure TFetchDeviceAnswerReader.Read(const AText: string);
begin
  FLevel := 0;
  FField := afNone;
  DoParse(AText);
end;

function EncodeFetchDeviceRequest(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ARedirect: THTTPRedirectMode;
  const ATimeoutMilliseconds, AMaxResponseBytes: Integer;
  const ACapabilities: TGocciaCapabilities;
  const ABody: TBytes): TBytes;
var
  Text: string;
  Encoded: UTF8String;
  I, HeadLen, BodyLen: Integer;
  Timeout: Int64;
begin
  Timeout := ATimeoutMilliseconds;
  if Timeout > 0 then
    Timeout := Min(Timeout + FETCH_DEVICE_DEADLINE_SLACK_MS, High(Integer));
  BodyLen := Length(ABody);
  Text := '{"version":' + IntToStr(FETCH_DEVICE_VERSION) +
    ',"method":' + QuoteJSONString(AMethod) +
    ',"url":' + QuoteJSONString(AURL) + ',"headers":[';
  for I := 0 to High(AHeaders) do
  begin
    if I > 0 then
      Text := Text + ',';
    Text := Text + '[' + QuoteJSONString(AHeaders[I].Name) + ',' +
      QuoteJSONString(AHeaders[I].Value) + ']';
  end;
  Text := Text + '],"redirect":' +
    QuoteJSONString(REDIRECT_MODE_NAMES[ARedirect]) +
    ',"timeoutMs":' + IntToStr(Timeout) +
    ',"maxResponseBytes":' + IntToStr(AMaxResponseBytes) +
    ',"net":' + ACapabilities.NetRulesJSON;
  if BodyLen > 0 then
    Text := Text + ',"bodyLength":' + IntToStr(BodyLen);
  Text := Text + '}';
  Encoded := UTF8Encode(Text);
  HeadLen := Length(Encoded);
  if BodyLen > 0 then
  begin
    SetLength(Result, HeadLen + 1 + BodyLen);
    if HeadLen > 0 then
      Move(Encoded[1], Result[0], HeadLen);
    Result[HeadLen] := LINE_FEED;
    Move(ABody[0], Result[HeadLen + 1], BodyLen);
  end
  else
  begin
    SetLength(Result, HeadLen);
    if HeadLen > 0 then
      Move(Encoded[1], Result[0], HeadLen);
  end;
end;

function DecodeFetchDeviceAnswer(const AAnswer: TBytes): TGocciaFetchDeviceAnswer;
var
  Reader: TFetchDeviceAnswerReader;
  HeadEnd, BodyStart: Integer;
  Head: UTF8String;
begin
  Result := Default(TGocciaFetchDeviceAnswer);
  HeadEnd := 0;
  while (HeadEnd < Length(AAnswer)) and (AAnswer[HeadEnd] <> LINE_FEED) do
    Inc(HeadEnd);
  if HeadEnd >= Length(AAnswer) then
    raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
      ['no line feed ends the answer line']));
  SetLength(Head, HeadEnd);
  if HeadEnd > 0 then
    Move(AAnswer[0], Head[1], HeadEnd);
  BodyStart := HeadEnd + 1;
  Reader := TFetchDeviceAnswerReader.Create;
  try
    try
      Reader.Read(UTF8Decode(Head));
    except
      on E: EJSONParseError do
        raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
          [E.Message]));
    end;
    if not Reader.HasOk then
      raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
        ['no "ok"']));
    Result.Ok := Reader.Ok;
    if not Reader.Ok then
    begin
      if Reader.ErrorMessage = '' then
        raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
          ['a network error without "error"']));
      if BodyStart <> Length(AAnswer) then
        raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
          ['bytes after a network error']));
      Result.ErrorMessage := Reader.ErrorMessage;
      Result.DeniedScope := Reader.DeniedScope;
      Exit;
    end;
    if not Reader.HasStatus then
      raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
        ['no "status"']));
    if not Reader.HasBodyLength or (Reader.BodyLength < 0) then
      raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
        ['no "bodyLength"']));
    if Reader.BodyLength <> Length(AAnswer) - BodyStart then
      raise EGocciaFetchDeviceAnswer.Create(Format(FETCH_DEVICE_MALFORMED_ANSWER,
        [Format('"bodyLength" is %d, but %d bytes follow',
        [Reader.BodyLength, Length(AAnswer) - BodyStart])]));
    Result.Response.StatusCode := Reader.Status;
    Result.Response.StatusText := Reader.StatusText;
    Result.Response.Headers := Reader.Headers;
    Result.Response.FinalURL := Reader.URL;
    Result.Response.Redirected := Reader.Redirected;
    Result.FinalMethod := Reader.FinalMethod;
    SetLength(Result.Response.Body, Reader.BodyLength);
    if Reader.BodyLength > 0 then
      Move(AAnswer[BodyStart], Result.Response.Body[0], Reader.BodyLength);
  finally
    Reader.Free;
  end;
end;

function FetchDeviceAnswerLimit(const AMaxResponseBytes: Integer): Integer;
begin
  { The variable comes first: FPC gives a sum of constants the smallest type
    that holds it, whatever they are cast to, so Int64(a constant) + 1 is a
    LongInt and a 32-bit processor adds the variable to it in 32 bits
    (frostney/fpc-toolchain#321). }
  Result := Integer(Min(Int64(Max(AMaxResponseBytes, 0)) +
    FETCH_DEVICE_MAX_HEAD_BYTES + LINE_FEED_BYTES,
    FETCH_DEVICE_MAX_ANSWER_BYTES));
end;

const
  PRIVATE_NAME_UNCHECKED = 'only the private scope allows this name, and ' +
    'nothing checks the address it resolves to';

function FetchDeviceDestinationRefused(
  const ACapabilities: TGocciaCapabilities; const AURL: string;
  out AScope, AReason: string; const AMethod: string): Boolean;
var
  Parsed: THTTPParsedURL;
begin
  Result := False;
  AScope := '';
  AReason := '';
  try
    Parsed := ParseHTTPRequestURL(AURL);
  except
    { the engine refuses an invalid URL itself }
    on EHTTPError do
      Exit;
  end;
  if ACapabilities.AllowsNetHostUnresolved(Parsed.Host, Parsed.Port, AMethod) then
    Exit;
  AScope := HTTPDestinationScope(Parsed);
  if (AMethod <> '') and ACapabilities.AllowsNetHostUnresolved(Parsed.Host, Parsed.Port, '') then
    AScope := UpperCase(AMethod) + ' ' + AScope;
  AReason := ACapabilities.ExplainNetHostDenial(Parsed.Host, Parsed.Port, AMethod);
  if AReason = '' then
    AReason := PRIVATE_NAME_UNCHECKED;
  Result := True;
end;

function FetchDeviceFinalURLRefused(const ACapabilities: TGocciaCapabilities;
  const ARequestURL, AFinalURL: string; out AScope, AReason: string;
  const AMethod: string; const ARedirected: Boolean;
  const AFinalMethod: string): Boolean;
var
  TargetURL, EffectiveMethod, FinalMethodUpper: string;
  SameURL: Boolean;
begin
  AScope := '';
  AReason := '';
  SameURL := (not ARedirected) and ((AFinalURL = '') or (AFinalURL = ARequestURL));
  TargetURL := AFinalURL;
  if TargetURL = '' then
    TargetURL := ARequestURL;
  EffectiveMethod := UpperCase(AMethod);
  FinalMethodUpper := UpperCase(AFinalMethod);
  if FinalMethodUpper <> '' then
  begin
    if SameURL and (FinalMethodUpper = EffectiveMethod) then
      Exit(False);
    Exit(FetchDeviceDestinationRefused(ACapabilities, TargetURL, AScope,
      AReason, FinalMethodUpper));
  end;
  if (EffectiveMethod <> '') and not IsReadOnlyHTTPMethod(EffectiveMethod) then
  begin
    if FetchDeviceDestinationRefused(ACapabilities, TargetURL, AScope,
       AReason, EffectiveMethod) then
      Exit(True);
    Exit(FetchDeviceDestinationRefused(ACapabilities, TargetURL, AScope,
      AReason, 'GET'));
  end;
  if SameURL then
    Exit(False);
  Result := FetchDeviceDestinationRefused(ACapabilities, TargetURL, AScope,
    AReason, EffectiveMethod);
end;

function FetchDeviceDestinationAllowed(
  const ACapabilities: TGocciaCapabilities;
  const AURL, AMethod, AAddress: string): Boolean;
var
  Parsed: THTTPParsedURL;
  HostAddress, Address: TNetworkAddress;
begin
  if not IsFetchMethod(AMethod) then
    Exit(False);
  try
    Parsed := ParseHTTPRequestURL(AURL);
  except
    on EHTTPError do
      Exit(False);
  end;
  Result := ACapabilities.AllowsNetHostUnresolved(Parsed.Host, Parsed.Port,
    AMethod);
  if not Result or (AAddress = '') then
    Exit;
  { a host that is an address has no other }
  if TryParseIPAddress(Parsed.Host, HostAddress) then
    Result := TryParseIPAddress(AAddress, Address) and
      AddressesEqual(HostAddress, Address)
  else
    Result := ACapabilities.AllowsNetAddress(Parsed.Host, Parsed.Port,
      AAddress, AMethod);
end;

end.
