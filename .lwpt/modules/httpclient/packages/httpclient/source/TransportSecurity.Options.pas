unit TransportSecurity.Options;

{ What a caller can choose about a client's TLS connection. Uses no sockets,
  so request options can carry it. TransportSecurity passes these names on. }

{$I Shared.inc}

interface

uses
  SysUtils;

type
  { How an outbound client combines configured trust anchors with the
    platform trust store. The zero value keeps today's system-store-only
    behaviour when no anchors are configured. See ADR-0050 for the
    per-backend semantics. }
  TTransportSecurityTrustMode = (
    { The platform trust store plus every configured anchor. }
    tstmSystemAndAnchors,
    { Only the configured anchors; the platform trust store is ignored. }
    tstmAnchorsOnly
  );

  { Outbound client TLS options. Every field's zero value means today's
    behaviour: system trust, full chain and host-name verification, and no
    client certificate. A zero-valued record takes exactly the same code path
    as the option-less StartTransportSecurity overloads. }
  TTransportSecurityClientOptions = record
    { Trust anchors as PEM text (one or more CERTIFICATE blocks) or a single
      DER-encoded certificate. Anchors are root CA certificates. }
    TrustAnchors: TBytes;
    TrustMode: TTransportSecurityTrustMode;
    { Client identity (mTLS) as PKCS#12 bytes, the format the server context
      accepts. Presented when the server requests a certificate. }
    ClientPkcs12: TBytes;
    ClientPkcs12Passphrase: UnicodeString;
    { Skip chain and host-name verification entirely. For development and
      test servers only; never the default, and it cannot be combined with
      trust anchors. The connection is still encrypted, but the peer is not
      authenticated. }
    InsecureSkipVerify: Boolean;
  end;

{ The zero-valued options record: system trust, full verification, no client
  certificate. }
function DefaultTransportSecurityClientOptions: TTransportSecurityClientOptions;

implementation

function DefaultTransportSecurityClientOptions: TTransportSecurityClientOptions;
begin
  Result.TrustAnchors := nil;
  Result.TrustMode := tstmSystemAndAnchors;
  Result.ClientPkcs12 := nil;
  Result.ClientPkcs12Passphrase := '';
  Result.InsecureSkipVerify := False;
end;

end.
