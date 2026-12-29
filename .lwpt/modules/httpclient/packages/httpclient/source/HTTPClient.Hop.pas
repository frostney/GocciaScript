unit HTTPClient.Hop;

{ The hop a request is making, as the connections it may go over see it: what
  is sent, and how to open and use a connection of its own. }

{$I Shared.inc}

interface

uses
  SysUtils,

  {$IFNDEF HTTPCLIENT_NO_SOCKETS}
  HTTPClient.Addresses,
  HTTPClient.Connection,
  {$ENDIF}
  HTTPClient.Limits,
  HTTPClient.Recorder,
  HTTPClient.Types;

type
  { A method and what is sent with it. }
  THTTPRequestContent = record
    Method: string;
    Body: TBytes;
    { The client sends ContentType, and no Content-Type of the caller's. }
    HasContentType: Boolean;
    ContentType: string;
    { A Content-Length is sent, for an empty body too. }
    StatesLength: Boolean;
  end;

  THTTPRequestHop = class
  protected
    FOptions: THTTPRequestOptions;
    FLimits: THTTPRequestLimits;
    FRecorder: THTTPExchangeRecorder;
    FDestination: THTTPParsedURL;
    FContent: THTTPRequestContent;
  public
    {$IFNDEF HTTPCLIENT_NO_SOCKETS}
    { Every header field of the hop, in the order they are sent. }
    function Headers: THTTPHeaders; virtual; abstract;
    { Whether the request's policy lets the hop connect to AAddress. }
    function PermitsAddress(const AAddress: THTTPAddress): Boolean;
      virtual; abstract;
    { Looks the host up, connects to an address the policy permits, and secures
      the connection for an https URL, offering AProtocols. The connection is
      the caller's. }
    function OpenConnection(
      const AProtocols: TStringArray): THTTPConnection; virtual; abstract;
    { Sends the hop over HTTP/1.1 and reads its response. With AIsReused it
      raises EHTTPNoResponse when the connection turns out to be closed. }
    function PerformOn(const AConnection: THTTPConnection;
      const AIsReused: Boolean; out AIsReusable: Boolean): THTTPResponse;
      virtual; abstract;
    { What the request line asks for, one character for each byte. }
    function Target: string;
    {$ENDIF}

    property Options: THTTPRequestOptions read FOptions;
    property Limits: THTTPRequestLimits read FLimits;
    property Recorder: THTTPExchangeRecorder read FRecorder;
    property Destination: THTTPParsedURL read FDestination;
    property Method: string read FContent.Method;
    property Body: TBytes read FContent.Body;
  end;

  {$IFNDEF HTTPCLIENT_NO_SOCKETS}
  { What HTTPClient asks of THTTPRequestOptions.Connections. }
  THTTPHopConnections = class(THTTPConnections)
  public
    { The hop's response, over whichever connection. }
    function Perform(const AHop: THTTPRequestHop): THTTPResponse;
      virtual; abstract;
  end;
  {$ENDIF}

implementation

{$IFNDEF HTTPCLIENT_NO_SOCKETS}
{$IFDEF HTTPCLIENT_UNICODE_STRINGS}
function THTTPRequestHop.Target: string;
var
  Bytes: UTF8String;
  I: Integer;
begin
  Bytes := UTF8Encode(FDestination.Path);
  SetLength(Result, Length(Bytes));
  for I := 1 to Length(Bytes) do
    Result[I] := Char(Ord(Bytes[I]));
end;
{$ELSE}
function THTTPRequestHop.Target: string;
begin
  Result := FDestination.Path;
end;
{$ENDIF}
{$ENDIF}

end.
