unit ContentCoding;

{ HTTP content codings (RFC 9110 section 8.4): what a response's
  Content-Encoding header says was done to its body, undone. Socket-free. }

{$I Goccia.inc}

interface

uses
  SysUtils,

  CompressedData;

const
  { What the client asks for. Browsers offer br over https only, because
    proxies on plain http have damaged codings they did not know. }
  ACCEPTED_CONTENT_CODINGS_HTTPS = 'gzip, deflate, br';
  ACCEPTED_CONTENT_CODINGS_HTTP = 'gzip, deflate';

{ ABody with the codings of AContentEncoding undone, the last one named first:
  gzip (and x-gzip), deflate and br, in any case. As WHATWG Fetch says, a list
  that names any other coding leaves the body as it came. An empty body has
  nothing to undo, whatever the header says. No step's result may be longer
  than AMaximumBytes. Raises ECompressedData for a body that does not decode,
  or a list longer than MAXIMUM_CONTENT_CODINGS. }
function DecodeContentCodings(const AContentEncoding: string;
  const ABody: TBytes; const AMaximumBytes: Integer;
  const ACheck: TCompressedDataCheck = nil): TBytes;

implementation

uses
  BrotliDecoder,
  Inflate;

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

end.
