unit Goccia.DetailedError;

{$I Goccia.inc}

{ An error whose message is safe to show anyone, with host-side context kept
  apart in Detail: a path, or the reason an operating system call gave. A
  reporter that shows only the host (a command line, a test's output) shows
  both; one that shows a script shows the message alone. }

interface

uses
  SysUtils;

type
  EDetailedError = class(Exception)
  private
    FDetail: string;
  public
    constructor CreateDetailed(const AMessage, ADetail: string);
    property Detail: string read FDetail;
  end;

{ AError's message followed by its detail, for a reporter that shows the host
  both: "<message>: <detail>", or the message alone when it has none. }
function MessageWithDetail(const AError: EDetailedError): string;

implementation

constructor EDetailedError.CreateDetailed(const AMessage, ADetail: string);
begin
  inherited Create(AMessage);
  FDetail := ADetail;
end;

function MessageWithDetail(const AError: EDetailedError): string;
begin
  Result := AError.Message;
  if AError.Detail <> '' then
    Result := Result + ': ' + AError.Detail;
end;

end.
