unit Goccia.Application;

{$I Goccia.inc}

interface

uses
  SysUtils;

type
  TGocciaApplicationClass = class of TGocciaApplication;

  TGocciaApplication = class
  private
    FName: string;
    { HandleError, and its line on standard error when it could not write;
      answers the exit code (ReportEndingError) }
    function ReportError(const AException: Exception): Integer;
    { AResult, or 1 when a standard stream could not be written and nothing
      else has failed (StandardStreamsExitCode) }
    class function ResultAfterStreams(const AResult: Integer): Integer;
  protected
    procedure Execute; virtual; abstract;
    procedure HandleError(const AException: Exception); virtual;
    { The process is about to free the application with AExitCode as its
      status (RunApplication, on every path out of Run). Default: nothing. }
    class procedure ProcessEnding(const AExitCode: LongInt); virtual;
    { The application is freed; the process ends after this. Default: nothing. }
    class procedure ProcessEnded; virtual;
    property Name: string read FName;
  public
    constructor Create(const AName: string); virtual;
    function Run: Integer;
    class function RunApplication(const AClass: TGocciaApplicationClass;
      const AName: string): Integer;
  end;

implementation

uses
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}

  CLI.Options,

  Goccia.ConsoleStreams,
  Goccia.EngineFault,
  Goccia.Error,
  {$IFDEF GOCCIA_FAULT_INJECTION}
  Goccia.FaultInjection,
  {$ENDIF}
  Goccia.Modules.Resolver,
  Goccia.Terminal.Colors;

constructor TGocciaApplication.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

procedure TGocciaApplication.HandleError(const AException: Exception);
var
  UseColor: Boolean;
begin
  UseColor := IsColorTerminal;
  if AException is TGocciaError then
    WriteLn(FormatHostErrorDiagnostic(TGocciaError(AException), UseColor))
  else
    WriteLn('Error: ', AException.Message);
end;

function TGocciaApplication.ReportError(const AException: Exception): Integer;
begin
  Result := 1;
  { a failed write of a standard stream ended the work: Run tells its own
    cause (StandardStreamsExitCode) }
  if IsStandardStreamFailure(AException) then
    Exit(ExitCode);
  try
    HandleError(AException);
    Flush(Output);
  except
    { the stream it went to takes no more output: Run ends with that failure
      too (StandardStreamsExitCode) }
    on EInOutError do
      Result := ReportEndingError(AException, Result);
  end;
end;

class function TGocciaApplication.ResultAfterStreams(const AResult: Integer): Integer;
begin
  Result := StandardStreamsExitCode(AResult);
  { the script's or the tests' own failure is in the program's ExitCode }
  if (AResult = 0) and (ExitCode <> 0) then
    Result := 0;
end;

class procedure TGocciaApplication.ProcessEnding(const AExitCode: LongInt);
begin
end;

class procedure TGocciaApplication.ProcessEnded;
begin
end;

function TGocciaApplication.Run: Integer;
begin
  Result := 0;
  try
    {$IFDEF GOCCIA_FAULT_INJECTION}
    InjectFaultAt('startup');
    {$ENDIF}
    Execute;
  except
    { An unusable invocation: the command did no work (CLI conventions). }
    on E: TCLIUsageError do
    begin
      Result := ReportEndingError(E, EXIT_CODE_USAGE);
    end;
    on E: Exception do
    begin
      { a fault the application's own handlers did not stop at: raised on the
        main thread, outside any file (ADR 0201) }
      if IsEngineFault(E) then
        AbortOnEngineFault(FName, E);
      Result := ReportError(E);
    end;
  end;
  Result := ResultAfterStreams(Result);
end;

class function TGocciaApplication.RunApplication(
  const AClass: TGocciaApplicationClass; const AName: string): Integer;
type
  TEndingStep = (esProcessEnding, esFree, esProcessEnded);
var
  App: TGocciaApplication;
  Step: TEndingStep;
begin
  Result := 1;
  {$IFDEF MSWINDOWS}
  { Windows reports a library that does not fit in a box, such as "Entry Point
    Not Found", and the program waits until somebody closes it. Windows leaves
    it to each program to turn that off for its whole process at its start. }
  SetErrorMode(SetErrorMode(SEM_FAILCRITICALERRORS) or SEM_FAILCRITICALERRORS);
  {$ENDIF}
  { Run stops on a fault inside Execute; this handler stops on one in the
    application's construction, its ending and its destruction (ADR 0201) }
  try
    App := AClass.Create(AName);
    try
      Result := App.Run;
    finally
      {$IFDEF GOCCIA_FAULT_INJECTION}
      InjectFaultAt('shutdown');
      {$ENDIF}
      { a step whose own output cannot be written does not keep the next from
        running }
      for Step := Low(TEndingStep) to High(TEndingStep) do
        try
          case Step of
            esProcessEnding:
              if Result <> 0 then
                AClass.ProcessEnding(Result)
              else
                AClass.ProcessEnding(ExitCode);
            esFree: App.Free;
            esProcessEnded: AClass.ProcessEnded;
          end;
        except
          on E: EInOutError do
            if not IsStandardStreamFailure(E) then
              raise;
        end;
    end;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(AName, E);
      raise;
    end;
  end;
  { what the ending itself wrote }
  Result := ResultAfterStreams(Result);
end;

end.
