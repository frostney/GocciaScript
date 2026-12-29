unit HTTPClient.Addresses;

{ The addresses of a host, and the hosts whose addresses are known without a
  lookup. Uses no sockets, so a build without them answers for those hosts as
  every other build does. }

{$I Shared.inc}

interface

uses
  HTTPClient.NetworkAddress;

const
  RESOLVE_ERROR = 'Failed to resolve host: %s';
  RESOLVE_REASON_ERROR = 'Failed to resolve host: %s (%s)';

type
  { An address to connect to. }
  THTTPAddress = record
    IP: TNetworkAddress;
    { The interface of a link-local IPv6 address, or 0. }
    ScopeID: Cardinal;
    function Text: string;
  end;

  THTTPAddresses = array of THTTPAddress;

{ Adds AIP unless AAddresses has it: an IPv4-mapped IPv6 address as the IPv4
  address it names. }
procedure AddAddress(var AAddresses: THTTPAddresses; const AIP: TNetworkAddress;
  const AScopeID: Cardinal);

{ False when only a lookup can tell. An address literal is its own address.
  localhost and the names under it are the loopback addresses (RFC 6761).
  Raises EHTTPError for a host no lookup finds: an empty one, a malformed IPv6
  address, and a name under `invalid` (RFC 6761). }
function TryResolveWithoutLookup(const AHost: string;
  out AAddresses: THTTPAddresses): Boolean;

implementation

uses
  SysUtils,

  HTTPClient.Types;

const
  LOCALHOST_DOMAIN = 'localhost';
  INVALID_DOMAIN = 'invalid';

function THTTPAddress.Text: string;
begin
  Result := FormatIPAddress(IP);
end;

{ ADomain, or any name under it, in any case and with one trailing dot. }
function IsNameInDomain(const AHost, ADomain: string): Boolean;
var
  Host: string;
begin
  Host := LowerCase(AHost);
  if (Length(Host) > 1) and (Host[Length(Host)] = '.') then
    SetLength(Host, Length(Host) - 1);
  Host := '.' + Host;
  Result := Copy(Host, Length(Host) - Length(ADomain), Length(Host)) =
    '.' + ADomain;
end;

procedure AddAddress(var AAddresses: THTTPAddresses; const AIP: TNetworkAddress;
  const AScopeID: Cardinal);
var
  Address: THTTPAddress;
  I: Integer;
begin
  Address.IP := NormalizeIPAddress(AIP);
  if Address.IP.Family = nafIPv6 then
    Address.ScopeID := AScopeID
  else
    Address.ScopeID := 0;
  for I := 0 to High(AAddresses) do
    if (Address.ScopeID = AAddresses[I].ScopeID) and
       AddressesEqual(Address.IP, AAddresses[I].IP) then
      Exit;
  SetLength(AAddresses, Length(AAddresses) + 1);
  AAddresses[High(AAddresses)] := Address;
end;

function TryResolveWithoutLookup(const AHost: string;
  out AAddresses: THTTPAddresses): Boolean;
var
  Address: TNetworkAddress;
begin
  AAddresses := nil;
  Result := True;
  if AHost = '' then
    raise EHTTPError.CreateFmt(RESOLVE_ERROR, ['(empty)']);
  if TryParseIPAddress(AHost, Address) then
    AddAddress(AAddresses, Address, 0)
  else if Pos(':', AHost) > 0 then
    raise EHTTPError.CreateFmt('Invalid IPv6 address: %s', [AHost])
  else if IsNameInDomain(AHost, LOCALHOST_DOMAIN) then
  begin
    { IPv4 first, which most local servers listen on. }
    TryParseIPAddress('127.0.0.1', Address);
    AddAddress(AAddresses, Address, 0);
    TryParseIPAddress('::1', Address);
    AddAddress(AAddresses, Address, 0);
  end
  else if IsNameInDomain(AHost, INVALID_DOMAIN) then
    raise EHTTPError.CreateFmt(RESOLVE_REASON_ERROR,
      [AHost, 'an .invalid name never resolves'])
  else
    Result := False;
end;

end.
