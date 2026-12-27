unit HTTPClient.NetworkAddress;

{ IP addresses as text and as bytes, the networks that hold them, and whether
  an address is globally reachable. Uses no sockets. }

{$I Shared.inc}

interface

const
  IPv4OctetCount = 4;
  IPv6GroupCount = 8;

type
  TIPv4Octets = array[0..3] of Byte;
  TIPv6Octets = array[0..15] of Byte;

  TNetworkAddressFamily = (nafIPv4, nafIPv6);

  TNetworkAddress = record
    Family: TNetworkAddressFamily;
    { IPv4 uses Bytes[0..3]; IPv6 uses all sixteen. }
    Bytes: TIPv6Octets;
  end;

{ Dotted-quad IPv4 text only: no shortened form ("127.1"), hexadecimal octet,
  octet with a leading zero ("010") or bare integer. }
function TryParseIPv4(const AValue: string;
  out AOctets: TIPv4Octets): Boolean;
{ Every textual IPv6 form, with or without brackets. A zone identifier is
  refused. }
function TryParseIPv6(const AValue: string;
  out AOctets: TIPv6Octets): Boolean;
{ Either family. An IPv4-mapped IPv6 address (::ffff:a.b.c.d) is returned as
  the IPv4 address it names, so one host has one spelling. }
function TryParseIPAddress(const AValue: string;
  out AAddress: TNetworkAddress): Boolean;
{ `<address>/<prefix length>`, for a host check with networks of its own. An IPv4-mapped network with a prefix length of
  at least 96 is returned as the IPv4 network it names. }
function TryParseCIDR(const AValue: string; out ANetwork: TNetworkAddress;
  out APrefixLength: Integer): Boolean;
{ Dotted-quad IPv4 or RFC 5952 IPv6 text. }
function FormatIPAddress(const AAddress: TNetworkAddress): string;

{ The IPv4 address an IPv4-mapped IPv6 address names; any other address as it
  is. }
function NormalizeIPAddress(const AAddress: TNetworkAddress): TNetworkAddress;
function AddressesEqual(const A, B: TNetworkAddress): Boolean;
{ For a host check with networks of its own. }
function IsAddressInNetwork(const AAddress, ANetwork: TNetworkAddress;
  const APrefixLength: Integer): Boolean;
{ The IPv4 host an IPv6 address is translated or relayed to: the well-known
  NAT64 prefix 64:ff9b::/96 (RFC 6052) carries it in the last four bytes,
  6to4 2002::/16 (RFC 3056) in bytes 2..5. False for any other address.
  The client does not need it; a host check that judges the IPv4 host does. }
function TryGetTranslatedIPv4(const AAddress: TNetworkAddress;
  out AIPv4: TNetworkAddress): Boolean;

{ '' for a globally reachable address, otherwise the name of the IANA
  special-purpose registry block that makes it none, such as 'loopback'. An
  IPv4-mapped, IPv4-compatible or NAT64 (64:ff9b::/96) address is judged as the
  IPv4 address in it. }
function NonGlobalReason(const AAddress: TNetworkAddress): string;
{ The same for text, and 'not an address literal' for any other text. }
function NonGlobalAddressReason(const AAddressText: string): string;
{ Whether NonGlobalReason has one, for a host check that needs only that. }
function IsPrivateIPAddress(const AAddress: TNetworkAddress): Boolean;
{ True for text that is no address literal, too. }
function IsPrivateNetworkAddress(const AAddressText: string): Boolean;

implementation

uses
  SysUtils;

{ Named blocks transcribed from the IANA IPv4 and IPv6 Special-Purpose Address
  Registries (entries whose "Globally Reachable" is False or N/A), plus the
  multicast and reserved spaces. }
type
  TIPv4Block = record
    Prefix: TIPv4Octets;
    PrefixBits: Byte;
    Name: string;
  end;

  TIPv6Block = record
    Prefix: TIPv6Octets;
    PrefixBits: Byte;
    Name: string;
  end;

const
  UnspecifiedBlockName = 'unspecified';
  LoopbackBlockName = 'loopback';

  IPv4NonGlobalBlocks: array[0..14] of TIPv4Block = (
    (Prefix: (0, 0, 0, 0); PrefixBits: 8; Name: 'this network'),
    (Prefix: (10, 0, 0, 0); PrefixBits: 8; Name: 'private-use'),
    (Prefix: (100, 64, 0, 0); PrefixBits: 10; Name: 'shared address space'),
    (Prefix: (127, 0, 0, 0); PrefixBits: 8; Name: LoopbackBlockName),
    (Prefix: (169, 254, 0, 0); PrefixBits: 16; Name: 'link-local'),
    (Prefix: (172, 16, 0, 0); PrefixBits: 12; Name: 'private-use'),
    (Prefix: (192, 0, 0, 0); PrefixBits: 24;
      Name: 'IETF protocol assignments'),
    (Prefix: (192, 0, 2, 0); PrefixBits: 24; Name: 'documentation'),
    (Prefix: (192, 88, 99, 0); PrefixBits: 24;
      Name: 'deprecated 6to4 relay anycast'),
    (Prefix: (192, 168, 0, 0); PrefixBits: 16; Name: 'private-use'),
    (Prefix: (198, 18, 0, 0); PrefixBits: 15; Name: 'benchmarking'),
    (Prefix: (198, 51, 100, 0); PrefixBits: 24; Name: 'documentation'),
    (Prefix: (203, 0, 113, 0); PrefixBits: 24; Name: 'documentation'),
    (Prefix: (224, 0, 0, 0); PrefixBits: 4; Name: 'multicast'),
    (Prefix: (240, 0, 0, 0); PrefixBits: 4;
      Name: 'reserved (including limited broadcast)')
  );

  { Globally reachable exceptions inside a non-global block. }
  IPv4GlobalExceptions: array[0..1] of TIPv4Block = (
    (Prefix: (192, 0, 0, 9); PrefixBits: 32;
      Name: 'port control protocol anycast'),
    (Prefix: (192, 0, 0, 10); PrefixBits: 32; Name: 'TURN anycast')
  );

  { Global unicast; every IPv6 address outside it is not globally reachable. }
  IPv6GlobalUnicast: TIPv6Block = (
    Prefix: ($20, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
    PrefixBits: 3; Name: 'global unicast');

  IPv6NonGlobalBlocks: array[0..14] of TIPv6Block = (
    (Prefix: (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 128; Name: UnspecifiedBlockName),
    (Prefix: (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1);
      PrefixBits: 128; Name: LoopbackBlockName),
    (Prefix: (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, $FF, $FF, 0, 0, 0, 0);
      PrefixBits: 96; Name: 'IPv4-mapped'),
    (Prefix: (0, $64, $FF, $9B, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 48; Name: 'local-use IPv4/IPv6 translation'),
    (Prefix: (1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 64; Name: 'discard-only'),
    (Prefix: (1, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 64; Name: 'dummy prefix'),
    (Prefix: ($20, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 23; Name: 'IETF protocol assignments'),
    (Prefix: ($20, 1, $0D, $B8, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 32; Name: 'documentation'),
    (Prefix: ($20, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 16; Name: '6to4'),
    (Prefix: ($3F, $FF, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 20; Name: 'documentation'),
    (Prefix: ($5F, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 16; Name: 'segment routing'),
    (Prefix: ($FC, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 7; Name: 'unique-local'),
    (Prefix: ($FE, $80, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 10; Name: 'link-local'),
    (Prefix: ($FE, $C0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 10; Name: 'deprecated site-local'),
    (Prefix: ($FF, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 8; Name: 'multicast')
  );

  IPv6GlobalExceptions: array[0..6] of TIPv6Block = (
    (Prefix: ($20, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1);
      PrefixBits: 128; Name: 'port control protocol anycast'),
    (Prefix: ($20, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2);
      PrefixBits: 128; Name: 'TURN anycast'),
    (Prefix: ($20, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 3);
      PrefixBits: 128; Name: 'DNS-SD service registration anycast'),
    (Prefix: ($20, 1, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 32; Name: 'AMT'),
    (Prefix: ($20, 1, 0, 4, 1, $12, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 48; Name: 'AS112-v6'),
    (Prefix: ($20, 1, 0, $20, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 28; Name: 'ORCHIDv2'),
    (Prefix: ($20, 1, 0, $30, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
      PrefixBits: 28; Name: 'drone remote ID')
  );

  { IPv6 prefixes whose low 32 bits carry the IPv4 address the destination is
    judged as. }
  IPv4MappedPrefix: TIPv6Octets =
    (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, $FF, $FF, 0, 0, 0, 0);
  IPv4CompatiblePrefix: TIPv6Octets =
    (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
  NAT64Prefix: TIPv6Octets =
    (0, $64, $FF, $9B, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
  SixToFourPrefix: TIPv6Octets =
    ($20, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
  EmbeddingPrefixBits = 96;
  EmbeddedIPv4Offset = 12;
  SixToFourPrefixBits = 16;
  SixToFourIPv4Offset = 2;

{ True when the first APrefixBits bits of AAddress equal APrefix. }
function PrefixMatches(const AAddress, APrefix: array of Byte;
  const APrefixBits: Integer): Boolean;
var
  ByteIndex, RemainingBits: Integer;
  Mask: Byte;
begin
  RemainingBits := APrefixBits;
  ByteIndex := 0;
  while RemainingBits >= 8 do
  begin
    if AAddress[ByteIndex] <> APrefix[ByteIndex] then
      Exit(False);
    Inc(ByteIndex);
    Dec(RemainingBits, 8);
  end;
  if RemainingBits > 0 then
  begin
    Mask := Byte($FF shl (8 - RemainingBits));
    if (AAddress[ByteIndex] and Mask) <> (APrefix[ByteIndex] and Mask) then
      Exit(False);
  end;
  Result := True;
end;

{ Dotted-quad IPv4 text only. Deliberately strict: shortened forms ("127.1"),
  hexadecimal octets, octets with a leading zero ("010"), and bare integers
  are not canonical literals. HTTP classifies the resolver's binary answer.
  TLS rejects these spellings before the handshake. }
function TryParseIPv4(const AValue: string;
  out AOctets: TIPv4Octets): Boolean;
var
  CharacterIndex, Part, Digits, Value: Integer;
  Current: Char;
begin
  Result := False;
  FillChar(AOctets, SizeOf(AOctets), 0);
  Part := 0;
  Value := 0;
  Digits := 0;
  for CharacterIndex := 1 to Length(AValue) do
  begin
    Current := AValue[CharacterIndex];
    if (Current >= '0') and (Current <= '9') then
    begin
      { A multi-digit octet may not start with 0: other parsers read it as
        octal, so it is not a canonical literal. }
      if (Digits = 1) and (Value = 0) then Exit;
      Inc(Digits);
      if Digits > 3 then Exit;
      Value := Value * 10 + (Ord(Current) - Ord('0'));
      if Value > 255 then Exit;
    end
    else if Current = '.' then
    begin
      if (Digits = 0) or (Part >= IPv4OctetCount - 1) then Exit;
      AOctets[Part] := Byte(Value);
      Inc(Part);
      Value := 0;
      Digits := 0;
    end
    else
      Exit;
  end;
  if (Digits = 0) or (Part <> IPv4OctetCount - 1) then Exit;
  AOctets[IPv4OctetCount - 1] := Byte(Value);
  Result := True;
end;

function TryParseIPv6Group(const AText: string; out AGroup: Word): Boolean;
const
  MaximumDigits = 4;
var
  Digit, I: Integer;
begin
  AGroup := 0;
  if (AText = '') or (Length(AText) > MaximumDigits) then
    Exit(False);
  for I := 1 to Length(AText) do
  begin
    case AText[I] of
      '0'..'9': Digit := Ord(AText[I]) - Ord('0');
      'a'..'f': Digit := Ord(AText[I]) - Ord('a') + 10;
      'A'..'F': Digit := Ord(AText[I]) - Ord('A') + 10;
    else
      Exit(False);
    end;
    AGroup := Word(AGroup * 16 + Digit);
  end;
  Result := True;
end;

{ Parses colon-separated hexadecimal groups; the last group may be a dotted
  IPv4 tail when AAllowIPv4Tail, counting as two groups. }
function TryParseIPv6Groups(const AText: string;
  const AAllowIPv4Tail: Boolean; var AGroups: array of Word;
  out ACount: Integer): Boolean;
var
  ColonAt: Integer;
  Part, Rest: string;
  Tail: TIPv4Octets;
begin
  ACount := 0;
  if AText = '' then Exit(True);
  Rest := AText;
  repeat
    ColonAt := Pos(':', Rest);
    if ColonAt = 0 then
      Part := Rest
    else
    begin
      Part := Copy(Rest, 1, ColonAt - 1);
      Delete(Rest, 1, ColonAt);
    end;
    if (ColonAt = 0) and AAllowIPv4Tail and (Pos('.', Part) > 0) then
    begin
      if (ACount + 2 > Length(AGroups)) or not TryParseIPv4(Part, Tail) then
        Exit(False);
      AGroups[ACount] := (Word(Tail[0]) shl 8) or Tail[1];
      AGroups[ACount + 1] := (Word(Tail[2]) shl 8) or Tail[3];
      Inc(ACount, 2);
    end
    else
    begin
      if (ACount >= Length(AGroups)) or
         not TryParseIPv6Group(Part, AGroups[ACount]) then
        Exit(False);
      Inc(ACount);
    end;
  until ColonAt = 0;
  Result := True;
end;

{ Parses every textual IPv6 form (compressed, uncompressed, mixed with a
  dotted IPv4 tail) into its 16 bytes. Zone identifiers are refused. }
function TryParseIPv6(const AValue: string;
  out AOctets: TIPv6Octets): Boolean;
var
  Head, Tail: array[0..IPv6GroupCount - 1] of Word;
  Groups: array[0..IPv6GroupCount - 1] of Word;
  HeadCount, TailCount, GroupIndex, CompressAt: Integer;
  Text: string;
begin
  Result := False;
  FillChar(AOctets, SizeOf(AOctets), 0);
  Text := AValue;
  if (Length(Text) >= 2) and (Text[1] = '[')
     and (Text[Length(Text)] = ']') then
    Text := Copy(Text, 2, Length(Text) - 2);
  if (Text = '') or (Pos('%', Text) > 0) then Exit;
  FillChar(Groups, SizeOf(Groups), 0);
  CompressAt := Pos('::', Text);
  if CompressAt > 0 then
  begin
    if Pos('::', Copy(Text, CompressAt + 2, MaxInt)) > 0 then Exit;
    if not TryParseIPv6Groups(Copy(Text, 1, CompressAt - 1), False, Head,
       HeadCount) then Exit;
    if not TryParseIPv6Groups(Copy(Text, CompressAt + 2, MaxInt), True,
       Tail, TailCount) then Exit;
    if HeadCount + TailCount > IPv6GroupCount - 1 then Exit;
    for GroupIndex := 0 to HeadCount - 1 do
      Groups[GroupIndex] := Head[GroupIndex];
    for GroupIndex := 0 to TailCount - 1 do
      Groups[IPv6GroupCount - TailCount + GroupIndex] := Tail[GroupIndex];
  end
  else
  begin
    if not TryParseIPv6Groups(Text, True, Groups, HeadCount) then Exit;
    if HeadCount <> IPv6GroupCount then Exit;
  end;
  for GroupIndex := 0 to IPv6GroupCount - 1 do
  begin
    AOctets[GroupIndex * 2] := Byte(Groups[GroupIndex] shr 8);
    AOctets[GroupIndex * 2 + 1] := Byte(Groups[GroupIndex] and $FF);
  end;
  Result := True;
end;

function IPv4Address(const AOctets: array of Byte;
  const AOffset: Integer): TNetworkAddress;
begin
  Result := Default(TNetworkAddress);
  Result.Family := nafIPv4;
  Move(AOctets[AOffset], Result.Bytes[0], IPv4OctetCount);
end;

function IsIPv4Mapped(const AAddress: TNetworkAddress): Boolean;
begin
  Result := (AAddress.Family = nafIPv6) and
    PrefixMatches(AAddress.Bytes, IPv4MappedPrefix, EmbeddingPrefixBits);
end;

function NormalizeIPAddress(const AAddress: TNetworkAddress): TNetworkAddress;
begin
  if IsIPv4Mapped(AAddress) then
    Result := IPv4Address(AAddress.Bytes, EmbeddedIPv4Offset)
  else
    Result := AAddress;
end;

{ Leaves an IPv4-mapped address as it was written. }
function TryParseWrittenAddress(const AValue: string;
  out AAddress: TNetworkAddress): Boolean;
var
  IPv4: TIPv4Octets;
begin
  AAddress := Default(TNetworkAddress);
  if TryParseIPv4(AValue, IPv4) then
  begin
    AAddress := IPv4Address(IPv4, 0);
    Exit(True);
  end;
  AAddress.Family := nafIPv6;
  Result := TryParseIPv6(AValue, AAddress.Bytes);
end;

function TryParseIPAddress(const AValue: string;
  out AAddress: TNetworkAddress): Boolean;
begin
  Result := TryParseWrittenAddress(AValue, AAddress);
  if Result then
    AAddress := NormalizeIPAddress(AAddress);
end;

function AddressBits(const AAddress: TNetworkAddress): Integer;
begin
  if AAddress.Family = nafIPv4 then
    Result := IPv4OctetCount * 8
  else
    Result := SizeOf(AAddress.Bytes) * 8;
end;

function TryParseCIDR(const AValue: string; out ANetwork: TNetworkAddress;
  out APrefixLength: Integer): Boolean;
var
  SlashAt: Integer;
begin
  APrefixLength := 0;
  ANetwork := Default(TNetworkAddress);
  SlashAt := Pos('/', AValue);
  Result := (SlashAt > 1) and
    TryParseWrittenAddress(Copy(AValue, 1, SlashAt - 1), ANetwork) and
    TryStrToInt(Copy(AValue, SlashAt + 1, MaxInt), APrefixLength) and
    (APrefixLength >= 0) and (APrefixLength <= AddressBits(ANetwork));
  if Result and IsIPv4Mapped(ANetwork) and
     (APrefixLength >= EmbeddingPrefixBits) then
  begin
    ANetwork := NormalizeIPAddress(ANetwork);
    Dec(APrefixLength, EmbeddingPrefixBits);
  end;
end;

function IsAddressInNetwork(const AAddress, ANetwork: TNetworkAddress;
  const APrefixLength: Integer): Boolean;
begin
  Result := (AAddress.Family = ANetwork.Family) and
    PrefixMatches(AAddress.Bytes, ANetwork.Bytes, APrefixLength);
end;

function AddressesEqual(const A, B: TNetworkAddress): Boolean;
begin
  Result := IsAddressInNetwork(A, B, AddressBits(B));
end;

function TryGetTranslatedIPv4(const AAddress: TNetworkAddress;
  out AIPv4: TNetworkAddress): Boolean;
begin
  AIPv4 := Default(TNetworkAddress);
  Result := AAddress.Family = nafIPv6;
  if not Result then
    Exit;
  if PrefixMatches(AAddress.Bytes, NAT64Prefix, EmbeddingPrefixBits) then
    AIPv4 := IPv4Address(AAddress.Bytes, EmbeddedIPv4Offset)
  else if PrefixMatches(AAddress.Bytes, SixToFourPrefix,
     SixToFourPrefixBits) then
    AIPv4 := IPv4Address(AAddress.Bytes, SixToFourIPv4Offset)
  else
    Result := False;
end;

{ RFC 5952: lower case, no leading zeros, and :: for the first longest run of
  two or more zero groups. }
function FormatIPv6(const AOctets: TIPv6Octets): string;
var
  Group, RunLength, RunStart, LongestLength, LongestStart: Integer;

  function GroupValue(const AIndex: Integer): Integer;
  begin
    Result := (AOctets[AIndex * 2] shl 8) or AOctets[AIndex * 2 + 1];
  end;

begin
  LongestStart := -1;
  LongestLength := 1;
  RunStart := 0;
  for Group := 0 to IPv6GroupCount - 1 do
    if GroupValue(Group) <> 0 then
      RunStart := Group + 1
    else
    begin
      RunLength := Group + 1 - RunStart;
      if RunLength > LongestLength then
      begin
        LongestStart := RunStart;
        LongestLength := RunLength;
      end;
    end;
  Result := '';
  Group := 0;
  while Group < IPv6GroupCount do
    if Group = LongestStart then
    begin
      Result := Result + '::';
      Inc(Group, LongestLength);
    end
    else
    begin
      if (Result <> '') and (Result[Length(Result)] <> ':') then
        Result := Result + ':';
      Result := Result + LowerCase(IntToHex(GroupValue(Group), 1));
      Inc(Group);
    end;
end;

function FormatIPAddress(const AAddress: TNetworkAddress): string;
begin
  if AAddress.Family = nafIPv4 then
    Result := Format('%d.%d.%d.%d', [AAddress.Bytes[0], AAddress.Bytes[1],
      AAddress.Bytes[2], AAddress.Bytes[3]])
  else
    Result := FormatIPv6(AAddress.Bytes);
end;

function NonGlobalIPv4Reason(const AOctets: array of Byte): string;
var
  Block: TIPv4Block;
begin
  for Block in IPv4GlobalExceptions do
    if PrefixMatches(AOctets, Block.Prefix, Block.PrefixBits) then
      Exit('');
  for Block in IPv4NonGlobalBlocks do
    if PrefixMatches(AOctets, Block.Prefix, Block.PrefixBits) then
      Exit(Block.Name);
  Result := '';
end;

function NonGlobalIPv6Reason(const AOctets: TIPv6Octets): string;
var
  Block: TIPv6Block;
begin
  for Block in IPv6GlobalExceptions do
    if PrefixMatches(AOctets, Block.Prefix, Block.PrefixBits) then
      Exit('');
  for Block in IPv6NonGlobalBlocks do
    if PrefixMatches(AOctets, Block.Prefix, Block.PrefixBits) then
      Exit(Block.Name);
  if PrefixMatches(AOctets, IPv6GlobalUnicast.Prefix,
     IPv6GlobalUnicast.PrefixBits) then
    Result := ''
  else
    Result := 'outside global unicast';
end;

function NonGlobalReason(const AAddress: TNetworkAddress): string;
var
  Embedded: TNetworkAddress;
begin
  if AAddress.Family = nafIPv4 then
    Exit(NonGlobalIPv4Reason(AAddress.Bytes));
  Embedded := IPv4Address(AAddress.Bytes, EmbeddedIPv4Offset);
  if PrefixMatches(AAddress.Bytes, IPv4MappedPrefix, EmbeddingPrefixBits) or
     PrefixMatches(AAddress.Bytes, NAT64Prefix, EmbeddingPrefixBits) then
    Exit(NonGlobalIPv4Reason(Embedded.Bytes));
  Result := NonGlobalIPv6Reason(AAddress.Bytes);
  { :: and ::1 are blocks of their own. }
  if (Result <> UnspecifiedBlockName) and (Result <> LoopbackBlockName) and
     PrefixMatches(AAddress.Bytes, IPv4CompatiblePrefix,
       EmbeddingPrefixBits) then
    Result := NonGlobalIPv4Reason(Embedded.Bytes);
end;

function NonGlobalAddressReason(const AAddressText: string): string;
var
  Address: TNetworkAddress;
begin
  if TryParseWrittenAddress(Trim(AAddressText), Address) then
    Result := NonGlobalReason(Address)
  else
    Result := 'not an address literal';
end;

function IsPrivateIPAddress(const AAddress: TNetworkAddress): Boolean;
begin
  Result := NonGlobalReason(AAddress) <> '';
end;

function IsPrivateNetworkAddress(const AAddressText: string): Boolean;
begin
  Result := NonGlobalAddressReason(AAddressText) <> '';
end;

end.
