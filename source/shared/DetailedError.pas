unit DetailedError;

{$I Shared.inc}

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

implementation

constructor EDetailedError.CreateDetailed(const AMessage, ADetail: string);
begin
  inherited Create(AMessage);
  FDetail := ADetail;
end;

end.
