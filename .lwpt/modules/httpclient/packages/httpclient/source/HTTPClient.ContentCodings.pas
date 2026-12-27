unit HTTPClient.ContentCodings;

{ HTTP content codings (RFC 9110 section 8.4): what a response's
  Content-Encoding header says was done to its body, undone. Uses no
  sockets. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.CompressedData,
  HTTPClient.Types;

type
  { gzip (and x-gzip), deflate and br, for THTTPRequestOptions.ContentDecoder.
    As browsers do, it asks for br over https only: proxies on plain http have
    damaged codings they did not know. }
  THTTPContentCodings = class(THTTPContentDecoder)
  public
    class function Accepted(const AIsHTTPS: Boolean): string; override;
    class function Decode(const AContentEncoding: string;
      const ABody: TBytes; const AMaximumBytes: Integer;
      const ACheck: THTTPCheck): TBytes; override;
  end;

{ ABody with the codings of AContentEncoding undone, the last one named first,
  their names in any case. As WHATWG Fetch says, a list that names any other
  coding leaves the body as it came. An empty body has nothing to undo,
  whatever the header says. No step's result may be longer than
  AMaximumBytes. Raises ECompressedData for a body that does not decode, or a
  list longer than MAXIMUM_CONTENT_CODINGS. }
function DecodeContentCodings(const AContentEncoding: string;
  const ABody: TBytes; const AMaximumBytes: Integer;
  const ACheck: TCompressedDataCheck = nil): TBytes;

implementation

uses
  HTTPClient.BrotliDecoder,
  HTTPClient.Inflate;

const
  { Each coding can multiply a body's size again, so a short body could keep
    the client decoding up to its limit once for every name in the header. }
  MAXIMUM_CONTENT_CODINGS = 5;

type
  TContentCoding = (ccIdentity, ccGzip, ccDeflate, ccBrotli);
  TContentCodings = array of TContentCoding;

function TryParseContentCoding(const AName: string;
  out ACoding: TContentCoding): Boolean;
begin
  Result := True;
  if (AName = 'gzip') or (AName = 'x-gzip') then
    ACoding := ccGzip
  else if AName = 'deflate' then
    ACoding := ccDeflate
  else if AName = 'br' then
    ACoding := ccBrotli
  else if AName = 'identity' then
    ACoding := ccIdentity
  else
    Result := False;
end;

{ False when the list names a coding this unit does not have. }
function TryParseContentCodings(const AContentEncoding: string;
  out ACodings: TContentCodings): Boolean;
var
  Coding: TContentCoding;
  Finish, Start: Integer;
  Name: string;
begin
  ACodings := nil;
  Start := 1;
  while Start <= Length(AContentEncoding) do
  begin
    Finish := Start;
    while (Finish <= Length(AContentEncoding)) and
      (AContentEncoding[Finish] <> ',') do
      Inc(Finish);
    Name := LowerCase(Trim(Copy(AContentEncoding, Start, Finish - Start)));
    Start := Finish + 1;
    { RFC 9110 section 5.6.1.2: empty list elements are ignored }
    if Name = '' then
      Continue;
    if not TryParseContentCoding(Name, Coding) then
      Exit(False);
    SetLength(ACodings, Length(ACodings) + 1);
    ACodings[High(ACodings)] := Coding;
  end;
  Result := True;
end;

function DecodeContentCodings(const AContentEncoding: string;
  const ABody: TBytes; const AMaximumBytes: Integer;
  const ACheck: TCompressedDataCheck): TBytes;
var
  Codings: TContentCodings;
  Index: Integer;
begin
  Result := ABody;
  if (Length(ABody) = 0) or
    not TryParseContentCodings(AContentEncoding, Codings) then
    Exit;
  if Length(Codings) > MAXIMUM_CONTENT_CODINGS then
    raise ECompressedData.CreateFmt('it has more than %d content codings',
      [MAXIMUM_CONTENT_CODINGS]);
  for Index := High(Codings) downto 0 do
    case Codings[Index] of
      ccGzip:
        Result := DecodeGzip(Result, AMaximumBytes, ACheck);
      ccDeflate:
        Result := DecodeDeflate(Result, AMaximumBytes, ACheck);
      ccBrotli:
        Result := DecodeBrotli(Result, AMaximumBytes, ACheck);
      ccIdentity:
        ;
    end;
end;

class function THTTPContentCodings.Accepted(
  const AIsHTTPS: Boolean): string;
begin
  Result := 'gzip, deflate';
  if AIsHTTPS then
    Result := Result + ', br';
end;

class function THTTPContentCodings.Decode(const AContentEncoding: string;
  const ABody: TBytes; const AMaximumBytes: Integer;
  const ACheck: THTTPCheck): TBytes;
begin
  try
    Result := DecodeContentCodings(AContentEncoding, ABody, AMaximumBytes,
      TCompressedDataCheck(ACheck));
  except
    on E: ECompressedDataTooLarge do
      raise EHTTPResponseTooLarge.CreateForLimit(AMaximumBytes);
    on E: ECompressedData do
      raise EHTTPError.Create('HTTP response body could not be decoded: ' +
        E.Message);
  end;
end;

end.
