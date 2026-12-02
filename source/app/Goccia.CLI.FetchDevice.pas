unit Goccia.CLI.FetchDevice;

{ The applications' fetch transport on a host without sockets: each request
  goes to the host through its fetch device (Goccia.FetchDevice.Protocol,
  ADR 0237), when the host offers one. }

{$I Goccia.inc}

interface

uses
  Goccia.FetchDevice.Protocol,
  Goccia.FetchTransport;

type
  { Performs each request through the device file at its path. }
  TGocciaFetchDeviceTransport = class(TInterfacedObject, IGocciaFetchTransport)
  private
    FPath: string;
  public
    constructor Create(const APath: string);
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest;
      const AResponder: IGocciaFetchResponder);
  end;

{ A transport for the device at APath, or nil when the host offers none. }
function CreateFetchDeviceTransport(
  const APath: string = FETCH_DEVICE_PATH): IGocciaFetchTransport;
{ The transport for the host's device, looked for once per process; nil
  when the host offers none. Not thread-safe: for the builds without sockets,
  which have no threads either. }
function HostFetchDeviceTransport: IGocciaFetchTransport;

implementation

uses
  Math,
  SysUtils,

  HTTPTypes;

const
  FETCH_DEVICE_READ_CHUNK = 64 * 1024;
  { the built-in client's wording, so the device's errors read as the
    network's do }
  DEVICE_UNAVAILABLE =
    'Failed to connect to host: %s (the host''s fetch device is unavailable)';
  DEVICE_WRITE_FAILED = 'fetch device refused the request';
  DEVICE_READ_FAILED = 'fetch device failed while answering';
  DEVICE_ANSWER_TOO_LONG =
    'fetch device answered malformed data: the answer is longer than the response ceiling allows';

var
  HostTransport: IGocciaFetchTransport;
  HostTransportProbed: Boolean;

constructor TGocciaFetchDeviceTransport.Create(const APath: string);
begin
  inherited Create;
  FPath := APath;
end;

procedure TGocciaFetchDeviceTransport.Fetch(
  const ARequest: TGocciaFetchTransportRequest;
  const AResponder: IGocciaFetchResponder);
var
  Handle: THandle;
  Request, Answer: TBytes;
  Written, Count, Total, Limit, Got: Integer;
  Decoded: TGocciaFetchDeviceAnswer;
  Refusal, Scope, Host: string;
begin
  try
    Host := HTTPURLHost(ARequest.URL);
  except
    on EHTTPError do
      Host := ARequest.URL;
  end;
  Handle := FileOpen(FPath, fmOpenReadWrite);
  if Handle = THandle(-1) then
  begin
    AResponder.Fail(Format(DEVICE_UNAVAILABLE, [Host]));
    Exit;
  end;
  try
    Request := EncodeFetchDeviceRequest(ARequest.Method, ARequest.URL,
      ARequest.Headers, ARequest.Redirect, ARequest.TimeoutMilliseconds,
      ARequest.MaxResponseBytes);
    Written := 0;
    while Written < Length(Request) do
    begin
      Count := FileWrite(Handle, Request[Written], Length(Request) - Written);
      if Count <= 0 then
      begin
        AResponder.Fail(DEVICE_WRITE_FAILED);
        Exit;
      end;
      Inc(Written, Count);
    end;
    { the answer line, the LF and a body at the ceiling, and one byte more to
      tell a longer answer apart }
    Limit := Integer(Min(Int64(FETCH_DEVICE_MAX_HEAD_BYTES) + 1 +
      Max(ARequest.MaxResponseBytes, 0) + 1, High(Integer)));
    Total := 0;
    SetLength(Answer, FETCH_DEVICE_READ_CHUNK);
    repeat
      if Total + FETCH_DEVICE_READ_CHUNK > Length(Answer) then
        SetLength(Answer, Max(Length(Answer) * 2,
          Total + FETCH_DEVICE_READ_CHUNK));
      Got := FileRead(Handle, Answer[Total], FETCH_DEVICE_READ_CHUNK);
      if Got < 0 then
      begin
        AResponder.Fail(DEVICE_READ_FAILED);
        Exit;
      end;
      Inc(Total, Got);
      if Total > Limit then
      begin
        AResponder.Fail(DEVICE_ANSWER_TOO_LONG);
        Exit;
      end;
    until Got = 0;
    SetLength(Answer, Total);
  finally
    FileClose(Handle);
  end;
  try
    Decoded := DecodeFetchDeviceAnswer(Answer);
  except
    on E: EGocciaFetchDeviceAnswer do
    begin
      AResponder.Fail(E.Message);
      Exit;
    end;
  end;
  if not Decoded.Ok then
  begin
    AResponder.Fail(Decoded.ErrorMessage, Decoded.DeniedScope);
    Exit;
  end;
  Refusal := FetchDeviceFinalURLRefusal(ARequest.Capabilities, ARequest.URL,
    Decoded.Response.FinalURL, Scope);
  if Refusal <> '' then
  begin
    AResponder.Fail(Refusal, Scope);
    Exit;
  end;
  AResponder.Respond(Decoded.Response);
end;

function CreateFetchDeviceTransport(
  const APath: string): IGocciaFetchTransport;
begin
  if FileExists(APath) then
    Result := TGocciaFetchDeviceTransport.Create(APath)
  else
    Result := nil;
end;

function HostFetchDeviceTransport: IGocciaFetchTransport;
begin
  if not HostTransportProbed then
  begin
    HostTransport := CreateFetchDeviceTransport;
    HostTransportProbed := True;
  end;
  Result := HostTransport;
end;

end.
