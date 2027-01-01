program Goccia.CLI.FetchDevice.Test;

{$I Goccia.inc}

uses
  SysUtils,

  HTTPClient.Types,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.Capabilities,
  Goccia.CLI.FetchDevice,
  Goccia.FetchDevice.Protocol,
  Goccia.FetchTransport;

const
  DEFAULT_LIMIT = 8 * 1024 * 1024;
  TOO_LONG = 'fetch device answered malformed data: ' +
    'the answer is longer than the response ceiling allows';

type
  { What the transport answered, and how often. }
  TTransportAnswer = record
    Count: Integer;
    Status: Integer;
    Body: TBytes;
    Error: string;
  end;

  TRecordingResponder = class(TInterfacedObject, IGocciaFetchResponder)
  private
    FAnswer: TTransportAnswer;
  public
    function Respond(const AResponse: THTTPResponse): Boolean;
    function Fail(const AMessage: string;
      const ADeniedScope: string = ''): Boolean;
    function IsCancelled: Boolean;
    property Answer: TTransportAnswer read FAnswer;
  end;

  TCLIFetchDeviceTests = class(TTestSuite)
  private
    function Fetch(const ADeviceAnswer: TBytes;
      const AMaxResponseBytes: Integer): TTransportAnswer;
    function DeviceAnswer(const ABodyLength: Integer;
      const ALineLength: Integer = 0): TBytes;
    procedure ExpectBody(const AAnswer: TTransportAnswer;
      const ABodyLength: Integer);
    procedure TestShortAnswerArrivesAtAnyLimit;
    procedure TestAnswerOfSeveralReadsArrivesWhole;
    procedure TestAnswerPastTheLimitIsRefused;
  public
    procedure SetupTests; override;
  end;

function TRecordingResponder.Respond(const AResponse: THTTPResponse): Boolean;
begin
  Inc(FAnswer.Count);
  FAnswer.Status := AResponse.StatusCode;
  FAnswer.Body := AResponse.Body;
  Result := True;
end;

function TRecordingResponder.Fail(const AMessage: string;
  const ADeniedScope: string): Boolean;
begin
  Inc(FAnswer.Count);
  FAnswer.Error := AMessage;
  Result := True;
end;

function TRecordingResponder.IsCancelled: Boolean;
begin
  Result := False;
end;

procedure TCLIFetchDeviceTests.SetupTests;
begin
  Test('A short answer arrives at any response limit, the largest included',
    TestShortAnswerArrivesAtAnyLimit);
  Test('An answer of several reads arrives whole',
    TestAnswerOfSeveralReadsArrivesWhole);
  Test('An answer past the response limit is refused',
    TestAnswerPastTheLimitIsRefused);
end;

{ An ordinary file stands in for the device. The transport writes its request
  at the file's start and reads on from there, so ADeviceAnswer lies behind as
  many bytes as the request has. }
function TCLIFetchDeviceTests.Fetch(const ADeviceAnswer: TBytes;
  const AMaxResponseBytes: Integer): TTransportAnswer;
var
  Request: TGocciaFetchTransportRequest;
  Recorder: TRecordingResponder;
  Responder: IGocciaFetchResponder;
  Content: TBytes;
  Handle: THandle;
  Path: string;
  RequestLength, Written: Integer;
begin
  Request := Default(TGocciaFetchTransportRequest);
  Request.Method := 'GET';
  Request.URL := 'https://jokes.example/';
  Request.MaxResponseBytes := AMaxResponseBytes;
  Request.Capabilities := TGocciaCapabilities.None.Allow(gcNet,
    'jokes.example');
  RequestLength := Length(EncodeFetchDeviceRequest(Request.Method, Request.URL,
    Request.Headers, Request.Redirect, Request.TimeoutMilliseconds,
    Request.MaxResponseBytes, Request.Capabilities, Request.Body));
  Content := nil;
  SetLength(Content, RequestLength + Length(ADeviceAnswer));
  Move(ADeviceAnswer[0], Content[RequestLength], Length(ADeviceAnswer));
  Path := UniqueTempFileName('goccia-cli-fetch-device-');
  Handle := FileCreate(Path);
  Written := FileWrite(Handle, Content[0], Length(Content));
  FileClose(Handle);
  try
    Expect<Integer>(Written).ToBe(Length(Content));
    Recorder := TRecordingResponder.Create;
    Responder := Recorder;
    CreateFetchDeviceTransport(Path).Fetch(Request, Responder);
    Result := Recorder.Answer;
  finally
    DeleteFile(Path);
  end;
  Expect<Integer>(Result.Count).ToBe(1);
end;

{ A response whose body has ABodyLength bytes, each from its place. A space is
  allowed between JSON's tokens, so the line can be made ALineLength long. }
function TCLIFetchDeviceTests.DeviceAnswer(const ABodyLength: Integer;
  const ALineLength: Integer): TBytes;
var
  Line: RawByteString;
  I: Integer;
begin
  Line := RawByteString(Format('{"ok":true,"status":200,"bodyLength":%d',
    [ABodyLength]));
  if Length(Line) + 1 < ALineLength then
    Line := Line + StringOfChar(AnsiChar(' '),
      ALineLength - Length(Line) - 1);
  Line := Line + '}' + #10;
  Result := nil;
  SetLength(Result, Length(Line) + ABodyLength);
  Move(Line[1], Result[0], Length(Line));
  for I := 0 to ABodyLength - 1 do
    Result[Length(Line) + I] := Byte(I mod 251);
end;

procedure TCLIFetchDeviceTests.ExpectBody(const AAnswer: TTransportAnswer;
  const ABodyLength: Integer);
var
  I, Wrong: Integer;
begin
  Expect<string>(AAnswer.Error).ToBe('');
  Expect<Integer>(AAnswer.Status).ToBe(200);
  Expect<Integer>(Length(AAnswer.Body)).ToBe(ABodyLength);
  Wrong := 0;
  for I := 0 to High(AAnswer.Body) do
    if AAnswer.Body[I] <> Byte(I mod 251) then
      Inc(Wrong);
  Expect<Integer>(Wrong).ToBe(0);
end;

procedure TCLIFetchDeviceTests.TestShortAnswerArrivesAtAnyLimit;
begin
  ExpectBody(Fetch(DeviceAnswer(12), 12), 12);
  ExpectBody(Fetch(DeviceAnswer(12), DEFAULT_LIMIT), 12);
  { from this limit on, the line, the body and one byte more do not fit an
    Integer }
  ExpectBody(Fetch(DeviceAnswer(12),
    High(Integer) - FETCH_DEVICE_MAX_HEAD_BYTES - 1), 12);
  ExpectBody(Fetch(DeviceAnswer(12), High(Integer)), 12);
end;

procedure TCLIFetchDeviceTests.TestAnswerOfSeveralReadsArrivesWhole;
begin
  ExpectBody(Fetch(DeviceAnswer(300000), DEFAULT_LIMIT), 300000);
  ExpectBody(Fetch(DeviceAnswer(300000), High(Integer)), 300000);
end;

procedure TCLIFetchDeviceTests.TestAnswerPastTheLimitIsRefused;
const
  LIMIT = 100000;
begin
  { the longest line and the largest body still arrive }
  ExpectBody(Fetch(DeviceAnswer(LIMIT, FETCH_DEVICE_MAX_HEAD_BYTES), LIMIT),
    LIMIT);
  Expect<string>(Fetch(DeviceAnswer(LIMIT + 1, FETCH_DEVICE_MAX_HEAD_BYTES),
    LIMIT).Error).ToBe(TOO_LONG);
  Expect<string>(Fetch(DeviceAnswer(3 * FETCH_DEVICE_MAX_HEAD_BYTES),
    LIMIT).Error).ToBe(TOO_LONG);
end;

begin
  TestRunnerProgram.AddSuite(TCLIFetchDeviceTests.Create('CLI fetch device'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
