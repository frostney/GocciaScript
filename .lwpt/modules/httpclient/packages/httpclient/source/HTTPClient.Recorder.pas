unit HTTPClient.Recorder;

{ Fills in the exchange of the hop a request is making, and reports it once
  what it led to is known. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.Types;

type
  { Without an event it does nothing. }
  THTTPExchangeRecorder = class
  private
    FOnExchange: THTTPExchangeEvent;
    FExchange: THTTPExchange;
    FStep: THTTPExchangeStep;
    FStepStarted: Int64;
    { A step has begun and not ended. }
    FInStep: Boolean;
    { A hop has begun and was not reported yet. }
    FInHop: Boolean;
  public
    constructor Create(const AOnExchange: THTTPExchangeEvent);

    procedure BeginHop(const AMethod, AURL: string);
    { The hop is made again on another connection. }
    procedure RestartHop;
    { Ends the step under way, if any, and begins AStep. }
    procedure BeginStep(const AStep: THTTPExchangeStep);
    { Ends the step under way, if any: what follows belongs to none. }
    procedure EndStep;
    procedure SetConnection(const AAddress: string; const AIsReused: Boolean);
    procedure SetRequest(const AHeaders: THTTPHeaders;
      const AHeaderBytes, ABodyBytes: Integer);
    { AResponse needs no body yet. }
    procedure SetResponse(const AProtocol: string;
      const AResponse: THTTPResponse; const AHeaderBytes: Integer);
    { The steps of a hop that shared its connection and began to be sent at
      AStarted: when the request was sent whole, the response began and it
      ended, 0 for what did not happen. }
    procedure SetSharedSteps(const AStarted, ASent, AAnswered,
      AFinished: Int64);
    { The hop's response has been read; ReportHop or FailHop follows. }
    procedure EndHop(const ABodyBytes: Integer);
    { Reports the hop under way, if any. }
    procedure ReportHop;
    { Reports it as the one the request failed at. }
    procedure FailHop(const AError: Exception);
  end;

implementation

uses
  HTTPClient.Clock;

constructor THTTPExchangeRecorder.Create(
  const AOnExchange: THTTPExchangeEvent);
begin
  inherited Create;
  FOnExchange := AOnExchange;
end;

procedure THTTPExchangeRecorder.BeginHop(const AMethod, AURL: string);
begin
  if not Assigned(FOnExchange) then
    Exit;
  FExchange := Default(THTTPExchange);
  FExchange.Method := AMethod;
  FExchange.URL := AURL;
  FExchange.StartedEpochNanoseconds := EpochNanoseconds;
  FExchange.StartedNanoseconds := MonotonicNanoseconds;
  FInHop := True;
  RestartHop;
end;

procedure THTTPExchangeRecorder.RestartHop;
var
  Step: THTTPExchangeStep;
begin
  EndStep;
  SetConnection('', False);
  SetRequest(nil, 0, 0);
  SetResponse('', Default(THTTPResponse), 0);
  for Step := Low(THTTPExchangeStep) to High(THTTPExchangeStep) do
    FExchange.StepNanoseconds[Step] := HTTP_STEP_NOT_MADE;
end;

procedure THTTPExchangeRecorder.BeginStep(const AStep: THTTPExchangeStep);
begin
  EndStep;
  if not FInHop then
    Exit;
  FStep := AStep;
  FStepStarted := MonotonicNanoseconds;
  FInStep := True;
end;

procedure THTTPExchangeRecorder.EndStep;
begin
  if FInStep then
    FExchange.StepNanoseconds[FStep] := MonotonicNanoseconds - FStepStarted;
  FInStep := False;
end;

procedure THTTPExchangeRecorder.SetConnection(const AAddress: string;
  const AIsReused: Boolean);
begin
  FExchange.RemoteAddress := AAddress;
  FExchange.ReusedConnection := AIsReused;
end;

procedure THTTPExchangeRecorder.SetRequest(const AHeaders: THTTPHeaders;
  const AHeaderBytes, ABodyBytes: Integer);
begin
  FExchange.RequestHeaders := AHeaders;
  FExchange.RequestHeaderBytes := AHeaderBytes;
  FExchange.RequestBodyBytes := ABodyBytes;
end;

procedure THTTPExchangeRecorder.SetResponse(const AProtocol: string;
  const AResponse: THTTPResponse; const AHeaderBytes: Integer);
begin
  if not FInHop then
    Exit;
  FExchange.ResponseProtocol := AProtocol;
  FExchange.StatusCode := AResponse.StatusCode;
  FExchange.StatusText := AResponse.StatusText;
  FExchange.ResponseHeaders := Copy(AResponse.Headers);
  FExchange.ResponseHeaderBytes := AHeaderBytes;
end;

procedure THTTPExchangeRecorder.SetSharedSteps(const AStarted, ASent,
  AAnswered, AFinished: Int64);
var
  Finished, Sent: Int64;
begin
  Finished := AFinished;
  if Finished = 0 then
    Finished := MonotonicNanoseconds;
  Sent := ASent;
  { A server may answer before it has read the whole request. }
  if (AAnswered <> 0) and ((Sent = 0) or (Sent > AAnswered)) then
    Sent := AAnswered;
  if Sent = 0 then
  begin
    FExchange.StepNanoseconds[hesSend] := Finished - AStarted;
    Exit;
  end;
  FExchange.StepNanoseconds[hesSend] := Sent - AStarted;
  if AAnswered = 0 then
    FExchange.StepNanoseconds[hesWait] := Finished - Sent
  else
  begin
    FExchange.StepNanoseconds[hesWait] := AAnswered - Sent;
    FExchange.StepNanoseconds[hesReceive] := Finished - AAnswered;
  end;
end;

procedure THTTPExchangeRecorder.EndHop(const ABodyBytes: Integer);
begin
  EndStep;
  if not FInHop then
    Exit;
  FExchange.ResponseBodyBytes := ABodyBytes;
  FExchange.FinishedNanoseconds := MonotonicNanoseconds;
end;

procedure THTTPExchangeRecorder.ReportHop;
begin
  if not FInHop then
    Exit;
  FInHop := False;
  FOnExchange(FExchange);
end;

procedure THTTPExchangeRecorder.FailHop(const AError: Exception);
begin
  EndStep;
  if FExchange.FinishedNanoseconds = 0 then
    FExchange.FinishedNanoseconds := MonotonicNanoseconds;
  FExchange.Error := string(AError.Message);
  if AError is EHTTPDestinationDenied then
    FExchange.DeniedScope := EHTTPDestinationDenied(AError).Scope;
  ReportHop;
end;

end.
