program Goccia.Capabilities.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  Classes,
  SysUtils,

  Goccia.FileUtils,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.Capabilities,
  Goccia.TestSetup;

type
  TCapabilitiesTests = class(TTestSuite)
  private
    function RootPath(const ARelative: string): string;
    procedure TestNetVectors;
    procedure TestNetRulesJSONIsCanonical;
    procedure TestNoneGrantsNothing;
    procedure TestZeroValueGrantsNothing;
    procedure TestUnrestrictedGrantsEverything;
    procedure TestDenyWinsAllowFirst;
    procedure TestDenyWinsDenyFirst;
    procedure TestDenyAllBeatsScopedAllow;
    procedure TestPathSubtreeCarveOut;
    procedure TestPathBoundary;
    procedure TestRelativeScopesRejected;
    procedure TestMalformedNetScopesRejected;
    procedure TestSymlinkCanonicalization;
    procedure TestWalkStopsAtAnUnknownRealPath;
    procedure TestWalkKeepsTheSpellingWithoutCanonicalization;
    procedure TestAPathOrScopeWithANulIsNeverJudgedBySpelling;
    procedure TestAnUnknownRealPathIsNeverAllowed;
    procedure TestALinkLoopIsNotJudgedByItsSpelling;
    procedure TestAScopeWithAnUnknownRealPathIsRefused;
    procedure TestNetHostAndPort;
    procedure TestNetWildcard;
    procedure TestNetNonASCIIHost;
    procedure TestNetCIDR;
    procedure TestNetIPv6;
    procedure TestPrivateMustBeNamed;
    procedure TestPrivateIsAStandaloneGrant;
    procedure TestExplicitAddressNamesPrivate;
    procedure TestDenyPrivateWins;
    procedure TestNarrowingNeverWidens;
    procedure TestNarrowToNoneDeniesAll;
    procedure TestImmutabilityAndCopyIsolation;
    procedure TestNodeModulesCeilings;
    procedure TestNodeModulesDeny;
    procedure TestProviderScopes;
    procedure TestProviderOwnerAndRepositoryScopes;
    procedure TestProviderDenyWins;
    procedure TestProviderScopeGrammar;
    procedure TestGrantsAndDeniesAll;
    procedure TestAllowsUnscoped;
    procedure TestNetTrailingDot;
    procedure TestNetMappedIPv6;
    procedure TestNetEmbeddedIPv4Ranges;
    procedure TestNetEmbeddedIPv4Scopes;
    procedure TestNetIPLiteralTrailingDot;
    procedure TestPortScopedAddressNamesOnlyItsPort;
    procedure TestNodeModulesCeilingThroughASymlink;
    procedure TestNetCIDRZero;
    procedure TestExplainNetHostDenial;
    procedure TestToJSON;
    procedure TestNetMethodScopedAllowAndCanonicalJSON;
    procedure TestNetMethodScopedDenyCarvesOutMethod;
    procedure TestNetMethodScopedNarrowing;
    procedure TestNetMethodScopesNameEveryMethod;
    procedure TestNetMethodScopedIDNAAndPrivate;
    procedure TestMalformedNetMethodPrefixesRejected;
  public
    procedure SetupTests; override;
  end;

procedure TCapabilitiesTests.SetupTests;
begin
  Test('The net verdicts the fetch device''s Node host shares',
    TestNetVectors);
  Test('NetRulesJSON gives ports and prefixes in decimal',
    TestNetRulesJSONIsCanonical);
  Test('None grants nothing', TestNoneGrantsNothing);
  Test('A zero-initialized set grants nothing', TestZeroValueGrantsNothing);
  Test('Unrestricted grants every capability', TestUnrestrictedGrantsEverything);
  Test('Deny wins when the allow came first', TestDenyWinsAllowFirst);
  Test('Deny wins when the deny came first', TestDenyWinsDenyFirst);
  Test('Deny-all beats a scoped allow', TestDenyAllBeatsScopedAllow);
  Test('A deny scope carves a subtree out of an allow',
    TestPathSubtreeCarveOut);
  Test('Path scopes stop at a separator boundary', TestPathBoundary);
  Test('Relative path scopes are rejected', TestRelativeScopesRejected);
  Test('Malformed net scopes are rejected', TestMalformedNetScopesRejected);
  Test('Path scopes and requests are symlink-canonicalized',
    TestSymlinkCanonicalization);
  Test('The canonical walk steps up only past a missing path and stops at ' +
    'one whose real path is unknown', TestWalkStopsAtAnUnknownRealPath);
  Test('The canonical walk keeps the spelling where the host has no ' +
    'canonicalization', TestWalkKeepsTheSpellingWithoutCanonicalization);
  Test('A path whose real path is unknown is denied and never allowed',
    TestAnUnknownRealPathIsNeverAllowed);
  Test('A path or scope with an embedded NUL is never judged by its spelling',
    TestAPathOrScopeWithANulIsNeverJudgedBySpelling);
  {$IFDEF UNIX}
  Test('A request through a link loop is refused, not judged by its spelling',
    TestALinkLoopIsNotJudgedByItsSpelling);
  Test('A read or ffi scope whose real path is unknown is refused',
    TestAScopeWithAnUnknownRealPathIsRefused);
  {$ELSE}
  Skip('A request through a link loop is refused, not judged by its spelling',
    TestALinkLoopIsNotJudgedByItsSpelling,
    'creating a symlink is not available on this platform');
  Skip('A read or ffi scope whose real path is unknown is refused',
    TestAScopeWithAnUnknownRealPathIsRefused,
    'creating a symlink is not available on this platform');
  {$ENDIF}
  Test('net host scopes match host and optional port', TestNetHostAndPort);
  Test('net wildcard scopes match subdomains only', TestNetWildcard);
  Test('A non-ASCII net host matches in its UTS #46 ToASCII form',
    TestNetNonASCIIHost);
  Test('net CIDR scopes match addresses in range', TestNetCIDR);
  Test('net IPv6 literals and ranges', TestNetIPv6);
  Test('Private ranges must be named', TestPrivateMustBeNamed);
  Test('private grants private destinations on its own',
    TestPrivateIsAStandaloneGrant);
  Test('An explicit IP or CIDR names a private address',
    TestExplicitAddressNamesPrivate);
  Test('Deny private wins over explicit addresses', TestDenyPrivateWins);
  Test('Narrowing never widens', TestNarrowingNeverWidens);
  Test('Narrowing to None denies everything', TestNarrowToNoneDeniesAll);
  Test('Builders never mutate their receiver',
    TestImmutabilityAndCopyIsolation);
  Test('node_modules ceilings bound the ancestor walk',
    TestNodeModulesCeilings);
  Test('node_modules denies win', TestNodeModulesDeny);
  Test('Provider import scopes', TestProviderScopes);
  Test('Provider owner and repository scopes',
    TestProviderOwnerAndRepositoryScopes);
  Test('A provider deny wins', TestProviderDenyWins);
  Test('Import scopes name only the github provider',
    TestProviderScopeGrammar);
  Test('Grants and DeniesAll', TestGrantsAndDeniesAll);
  Test('AllowsUnscoped needs an unscoped allow and no deny in every ' +
    'layer; HasDeny sees any deny',
    TestAllowsUnscoped);
  Test('A trailing dot names the same host', TestNetTrailingDot);
  Test('IPv4-mapped IPv6 literals are judged as IPv4', TestNetMappedIPv6);
  Test('NAT64 and IPv4-compatible addresses are judged as the IPv4 address, ' +
    '6to4 ones are never public', TestNetEmbeddedIPv4Ranges);
  Test('IP and CIDR denies match the IPv4 host a NAT64 or 6to4 address ' +
    'embeds; allows do not', TestNetEmbeddedIPv4Scopes);
  Test('A trailing dot on an IP-literal scope names the same address',
    TestNetIPLiteralTrailingDot);
  Test('A port-scoped IP names a private address for that port only',
    TestPortScopedAddressNamesOnlyItsPort);
  Test('A node_modules ceiling contains an importer spelled through a ' +
    'symlink', TestNodeModulesCeilingThroughASymlink);
  Test('A /0 range covers every address, private ones included',
    TestNetCIDRZero);
  Test('ExplainNetHostDenial names the reason a host is refused',
    TestExplainNetHostDenial);
  Test('ToJSON serializes every layer', TestToJSON);
  Test('Method-scoped net allow filters by HTTP method and serializes canonically',
    TestNetMethodScopedAllowAndCanonicalJSON);
  Test('Method-scoped net deny carves out one method from an unscoped host allow',
    TestNetMethodScopedDenyCarvesOutMethod);
  Test('Narrowing with a method-scoped child layer restricts allowed methods',
    TestNetMethodScopedNarrowing);
  Test('Net method scopes name PUT, PATCH and DELETE, and one without a list covers all six',
    TestNetMethodScopesNameEveryMethod);
  Test('Method-scoped IDNA host and private grants enforce per-method checks',
    TestNetMethodScopedIDNAAndPrivate);
  Test('Malformed net method prefixes are rejected',
    TestMalformedNetMethodPrefixesRejected);
end;

function TCapabilitiesTests.RootPath(const ARelative: string): string;
begin
  {$IFDEF MSWINDOWS}
  Result := 'C:\capability-test\' + StringReplace(ARelative, '/', '\',
    [rfReplaceAll]);
  {$ELSE}
  Result := '/capability-test/' + ARelative;
  {$ENDIF}
end;

procedure TCapabilitiesTests.TestNoneGrantsNothing;
var
  Capabilities: TGocciaCapabilities;
  Ceiling: string;
begin
  Capabilities := TGocciaCapabilities.None;
  Expect<Boolean>(Capabilities.Grants(gcRead)).ToBe(False);
  Expect<Boolean>(Capabilities.Grants(gcNet)).ToBe(False);
  Expect<Boolean>(Capabilities.Grants(gcFFI)).ToBe(False);
  Expect<Boolean>(Capabilities.Grants(gcImport)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead, RootPath('a'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(False);
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('a'),
    Ceiling)).ToBe(False);
  Expect<Boolean>(Capabilities.DeniesAll(gcRead)).ToBe(False);
end;

procedure TCapabilitiesTests.TestZeroValueGrantsNothing;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := Default(TGocciaCapabilities);
  Expect<Integer>(Capabilities.LayerCount).ToBe(0);
  Expect<Boolean>(Capabilities.Grants(gcRead)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead, RootPath('a'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 80)).ToBe(False);
  { Allow on a zero value creates the root layer. }
  Capabilities := Capabilities.Allow(gcNet, 'example.com');
  Expect<Integer>(Capabilities.LayerCount).ToBe(1);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 80)).ToBe(True);
end;

procedure TCapabilitiesTests.TestUnrestrictedGrantsEverything;
var
  Capabilities: TGocciaCapabilities;
  Ceiling: string;
begin
  Capabilities := TGocciaCapabilities.Unrestricted;
  Expect<Boolean>(Capabilities.AllowsPath(gcRead, RootPath('a'))).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsPath(gcFFI, RootPath('lib.so'))).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('intranet.test', 80,
    '10.0.0.1')).ToBe(True);
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('a'),
    Ceiling)).ToBe(True);
  Expect<string>(Ceiling).ToBe('');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    'GocciaScript-Raylib')).ToBe(True);
end;

procedure TCapabilitiesTests.TestDenyWinsAllowFirst;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcNet, 'example.com')
    .Deny(gcNet, 'example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(False);
  Capabilities := TGocciaCapabilities.None
    .Allow(gcRead, RootPath('data'))
    .Deny(gcRead, RootPath('data'));
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('data/x.txt'))).ToBe(False);
end;

procedure TCapabilitiesTests.TestDenyWinsDenyFirst;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None
    .Deny(gcNet, 'example.com')
    .Allow(gcNet, 'example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(False);
  Capabilities := TGocciaCapabilities.None
    .Deny(gcRead, RootPath('data'))
    .Allow(gcRead, RootPath('data'));
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('data/x.txt'))).ToBe(False);
end;

procedure TCapabilitiesTests.TestDenyAllBeatsScopedAllow;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcRead, RootPath('data'))
    .Deny(gcRead);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('data/x.txt'))).ToBe(False);
  Expect<Boolean>(Capabilities.DeniesAll(gcRead)).ToBe(True);
  Expect<Boolean>(Capabilities.Grants(gcRead)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Deny(gcNet)
    .Allow(gcNet, 'example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(False);
end;

procedure TCapabilitiesTests.TestPathSubtreeCarveOut;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcRead, RootPath('project'))
    .Deny(gcRead, RootPath('project/secrets'));
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('project/src/app.js'))).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('project/secrets'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('project/secrets/key.pem'))).ToBe(False);
  Expect<Boolean>(Capabilities.DeniesPath(gcRead,
    RootPath('project/secrets/key.pem'))).ToBe(True);
  Expect<Boolean>(Capabilities.DeniesPath(gcRead,
    RootPath('project/src/app.js'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('other/file'))).ToBe(False);
end;

procedure TCapabilitiesTests.TestPathBoundary;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcRead, RootPath('a/b'));
  Expect<Boolean>(Capabilities.AllowsPath(gcRead, RootPath('a/b'))).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/b/c.js'))).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/bc'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/bc/d.js'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead, RootPath('a'))).ToBe(False);
  { A trailing separator on the scope is the same scope. }
  Capabilities := TGocciaCapabilities.None.Allow(gcRead,
    RootPath('a/b') + PathDelim);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/bc'))).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/b/x'))).ToBe(True);
  { `..` in a request cannot climb out of the scope. }
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/b/../bc/x'))).ToBe(False);
  { The filesystem root covers everything on it. On Windows a bare `\` is
    the root of the *current* drive, which need not be the drive RootPath
    names, so the root is spelled with RootPath's own drive. }
  Capabilities := TGocciaCapabilities.None.Allow(gcRead,
    ExtractFileDrive(RootPath('z')) + PathDelim);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead, RootPath('z'))).ToBe(True);
end;

procedure TCapabilitiesTests.TestRelativeScopesRejected;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TGocciaCapabilities.None.Allow(gcRead, 'relative/dir');
  except
    on E: EGocciaCapabilityScopeError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);

  Raised := False;
  try
    TGocciaCapabilities.None.Deny(gcFFI, './lib.so');
  except
    on E: EGocciaCapabilityScopeError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);

  Raised := False;
  try
    TGocciaCapabilities.None.Allow(gcImport, 'node_modules=relative');
  except
    on E: EGocciaCapabilityScopeError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

procedure TCapabilitiesTests.TestMalformedNetScopesRejected;
const
  MALFORMED: array[0..6] of string = ('exa mple.com', 'example.com:0',
    'example.com:70000', '10.0.0.0/33', 'http://example.com', 'a..b',
    '[::1');
var
  I: Integer;
  Raised: Boolean;
begin
  for I := Low(MALFORMED) to High(MALFORMED) do
  begin
    Raised := False;
    try
      TGocciaCapabilities.None.Allow(gcNet, MALFORMED[I]);
    except
      on E: EGocciaCapabilityScopeError do
        Raised := True;
    end;
    if not Raised then
      Fail('Expected malformed net scope to be rejected: ' + MALFORMED[I]);
  end;
  Expect<Boolean>(True).ToBe(True);
end;

procedure TCapabilitiesTests.TestSymlinkCanonicalization;
{$IFDEF UNIX}
var
  Base, RealDirectory, LinkDirectory, Target: string;
  Capabilities: TGocciaCapabilities;
{$ENDIF}
begin
  {$IFDEF UNIX}
  Base := CreateUniqueTempDir('goccia-capabilities-');
  RealDirectory := Base + '/real';
  LinkDirectory := Base + '/link';
  ForceDirectories(RealDirectory + '/inner');
  try
    Target := RealDirectory;
    if fpSymlink(PAnsiChar(AnsiString(Target)),
       PAnsiChar(AnsiString(LinkDirectory))) <> 0 then
      Fail('could not create the test symlink');

    { A scope spelled through the link covers the real directory. }
    Capabilities := TGocciaCapabilities.None.Allow(gcRead, LinkDirectory);
    Expect<Boolean>(Capabilities.AllowsPath(gcRead,
      RealDirectory + '/inner')).ToBe(True);

    { A request spelled through the link is judged by where it resolves. }
    Capabilities := TGocciaCapabilities.None.Allow(gcRead, RealDirectory);
    Expect<Boolean>(Capabilities.AllowsPath(gcRead,
      LinkDirectory + '/inner')).ToBe(True);
    Expect<Boolean>(Capabilities.AllowsPath(gcRead,
      LinkDirectory + '/not-yet-created.js')).ToBe(True);

    { A deny on the real path cannot be dodged through the link. }
    Capabilities := TGocciaCapabilities.None.Allow(gcRead, Base)
      .Deny(gcRead, RealDirectory);
    Expect<Boolean>(Capabilities.AllowsPath(gcRead,
      LinkDirectory + '/inner')).ToBe(False);
  finally
    DeleteFile(LinkDirectory);
    RemoveDir(RealDirectory + '/inner');
    RemoveDir(RealDirectory);
    RemoveDir(Base);
  end;
  {$ELSE}
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

{ The host as the walk tests see it, below RootPath's directory: `data` is
  real/data, `data/key.txt` a file in it, `data/badlink` a link to a
  directory and `data/badfile.txt` a link to a file whose real paths are not
  UTF-8, `data/loop` a link the host cannot resolve; every other name is
  missing. }
function StandInPath(const ARelative: string): string;
begin
  {$IFDEF MSWINDOWS}
  Result := 'C:\capability-test\' + StringReplace(ARelative, '/', '\',
    [rfReplaceAll]);
  {$ELSE}
  Result := '/capability-test/' + ARelative;
  {$ENDIF}
end;

function StandInResolve(const APath: string;
  out ARealPath: string): THostRealPathKind;
begin
  ARealPath := '';
  Result := hrpMissing;
  if APath = StandInPath('data') then
  begin
    ARealPath := StandInPath('real/data');
    Result := hrpResolved;
  end
  else if APath = StandInPath('data/key.txt') then
  begin
    ARealPath := StandInPath('real/data/key.txt');
    Result := hrpResolved;
  end
  else if (APath = StandInPath('data/badlink')) or
     (APath = StandInPath('data/badlink/key.txt')) or
     (APath = StandInPath('data/badfile.txt')) then
    Result := hrpUnrepresentable
  else if APath = StandInPath('data/loop') then
    Result := hrpUnresolved
  else if APath = StandInPath('data/long') then
    Result := hrpTooLong;
end;

function StandInUnavailable(const APath: string;
  out ARealPath: string): THostRealPathKind;
begin
  ARealPath := '';
  Result := hrpUnavailable;
end;

procedure TCapabilitiesTests.TestWalkStopsAtAnUnknownRealPath;
begin
  Expect<string>(CanonicalCapabilityPathWith(StandInPath('data/key.txt'),
    @StandInResolve)).ToBe(StandInPath('real/data/key.txt'));
  Expect<string>(CanonicalCapabilityPathWith(StandInPath('data/badlink/key.txt'),
    @StandInResolve)).ToBe('');
  Expect<string>(CanonicalCapabilityPathWith(StandInPath('data/badfile.txt'),
    @StandInResolve)).ToBe('');
  { Missing below the link: the walk meets the link and stops there, rather
    than stepping over it to data. }
  Expect<string>(CanonicalCapabilityPathWith(StandInPath('data/badlink/new.txt'),
    @StandInResolve)).ToBe('');
  Expect<string>(CanonicalCapabilityPathWith(
    StandInPath('data/loop/new.txt'), @StandInResolve)).ToBe('');
  { A path too long for the host to resolve may exist all the same, and a
    read opens it by its spelling: the walk does not step over it either. }
  Expect<string>(CanonicalCapabilityPathWith(
    StandInPath('data/long/key.txt'), @StandInResolve)).ToBe('');
  { Missing below a missing directory: judged by the ancestor that exists. }
  Expect<string>(CanonicalCapabilityPathWith(StandInPath('data/nodir/new.txt'),
    @StandInResolve)).ToBe(StandInPath('real/data/nodir/new.txt'));
end;

procedure TCapabilitiesTests.TestWalkKeepsTheSpellingWithoutCanonicalization;
begin
  Expect<string>(CanonicalCapabilityPathWith(StandInPath('data/badlink/key.txt'),
    @StandInUnavailable)).ToBe(StandInPath('data/badlink/key.txt'));
end;

procedure TCapabilitiesTests.TestAPathOrScopeWithANulIsNeverJudgedBySpelling;
var
  Capability: TGocciaCapability;
  Capabilities: TGocciaCapabilities;
  Refusals: Integer;
begin
  { A host call reads the name only up to the NUL, so the file before it is
    what it would reach, and what the path is judged by on every build. }
  Expect<string>(CanonicalCapabilityPathWith(
    StandInPath('data/key.txt') + #0 + 'zzz', @StandInResolve)).ToBe(
    StandInPath('real/data/key.txt'));
  Expect<string>(CanonicalCapabilityPathWith(
    StandInPath('data/key.txt') + #0 + 'zzz', @StandInUnavailable)).ToBe(
    StandInPath('data/key.txt'));
  Expect<string>(CanonicalCapabilityPathWith(
    StandInPath('data/badlink/key.txt') + #0, @StandInResolve)).ToBe('');
  Expect<string>(CanonicalCapabilityPathWith(#0 + StandInPath('data/key.txt'),
    @StandInResolve)).ToBe('');
  { So a deny scope on that file covers the path, whatever follows the NUL. }
  Capabilities := TGocciaCapabilities.None.Allow(gcRead, RootPath('a'))
    .Deny(gcRead, RootPath('a/key.txt'));
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/key.txt') + #0 + 'zzz')).ToBe(False);
  Expect<Boolean>(Capabilities.DeniesPath(gcRead,
    RootPath('a/key.txt') + #0 + '.json')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsPath(gcRead,
    RootPath('a/other.txt') + #0 + 'zzz')).ToBe(True);
  { A scope with a NUL would cover nothing, or what the text before the NUL
    names: it is refused, allow and deny alike. }
  Refusals := 0;
  for Capability in [gcRead, gcFFI] do
  begin
    try
      TGocciaCapabilities.None.Allow(Capability, RootPath('a') + #0 + 'zzz');
    except
      on E: EGocciaCapabilityScopeUnresolved do
      begin
        Expect<string>(E.Message).ToBe(HOST_PATH_MALFORMED_REASON);
        Inc(Refusals);
      end;
    end;
    try
      TGocciaCapabilities.None.Deny(Capability, RootPath('a/key.txt') + #0);
    except
      on E: EGocciaCapabilityScopeUnresolved do
        Inc(Refusals);
    end;
    { A scope of a NUL alone is not an unscoped grant or deny. }
    try
      TGocciaCapabilities.None.Allow(Capability, #0);
    except
      on E: EGocciaCapabilityScopeUnresolved do
        Inc(Refusals);
    end;
    try
      TGocciaCapabilities.None.Deny(Capability, ' ' + #0);
    except
      on E: EGocciaCapabilityScopeUnresolved do
        Inc(Refusals);
    end;
  end;
  Expect<Integer>(Refusals).ToBe(8);
end;

procedure TCapabilitiesTests.TestAnUnknownRealPathIsNeverAllowed;
begin
  Expect<Boolean>(TGocciaCapabilities.Unrestricted.AllowsCanonicalPath(gcRead,
    '')).ToBe(False);
  Expect<Boolean>(TGocciaCapabilities.Unrestricted.AllowsCanonicalPath(gcFFI,
    '')).ToBe(False);
  Expect<Boolean>(TGocciaCapabilities.None.DeniesCanonicalPath(gcRead,
    '')).ToBe(True);
end;

procedure TCapabilitiesTests.TestALinkLoopIsNotJudgedByItsSpelling;
{$IFDEF UNIX}
var
  Base, Loop, Dangling: string;
  Capabilities: TGocciaCapabilities;
{$ENDIF}
begin
  {$IFDEF UNIX}
  Base := ExcludeTrailingPathDelimiter(CanonicalHostPath(
    CreateUniqueTempDir('goccia-capabilities-')));
  Loop := Base + '/loop';
  Dangling := Base + '/dangling';
  try
    if (fpSymlink(PAnsiChar(AnsiString(Loop)), PAnsiChar(AnsiString(Loop))) <> 0)
       or (fpSymlink(PAnsiChar(AnsiString(Base + '/absent')),
       PAnsiChar(AnsiString(Dangling))) <> 0) then
      Fail('could not create the test symlinks');
    Capabilities := TGocciaCapabilities.None.Allow(gcRead, Base);
    Expect<string>(CanonicalCapabilityPath(Loop + '/key.txt')).ToBe('');
    Expect<Boolean>(Capabilities.AllowsPath(gcRead, Loop + '/key.txt'))
      .ToBe(False);
    Expect<Boolean>(Capabilities.AllowsPath(gcRead, Loop)).ToBe(False);
    { A link whose target does not exist is missing, as before: judged by
      the directory it is in. }
    Expect<string>(CanonicalCapabilityPath(Dangling)).ToBe(Dangling);
    { A name that does not exist yet is judged by its existing ancestor. }
    Expect<Boolean>(Capabilities.AllowsPath(gcRead,
      Base + '/not-yet/created.js')).ToBe(True);
  finally
    DeleteFile(Loop);
    DeleteFile(Dangling);
    RemoveDir(Base);
  end;
  {$ELSE}
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TCapabilitiesTests.TestAScopeWithAnUnknownRealPathIsRefused;
{$IFDEF UNIX}
var
  Base, Loop: string;
  Capability: TGocciaCapability;
  Refusals: Integer;
{$ENDIF}
begin
  {$IFDEF UNIX}
  Base := ExcludeTrailingPathDelimiter(CanonicalHostPath(
    CreateUniqueTempDir('goccia-capabilities-')));
  Loop := Base + '/loop';
  Refusals := 0;
  try
    if fpSymlink(PAnsiChar(AnsiString(Loop)), PAnsiChar(AnsiString(Loop))) <> 0
       then
      Fail('could not create the test symlink');
    for Capability in [gcRead, gcFFI] do
    begin
      try
        TGocciaCapabilities.None.Allow(Capability, Loop + '/sub');
      except
        on E: EGocciaCapabilityScopeUnresolved do
          Inc(Refusals);
      end;
      try
        TGocciaCapabilities.None.Deny(Capability, Loop);
      except
        on E: EGocciaCapabilityScopeUnresolved do
          Inc(Refusals);
      end;
    end;
    Expect<Integer>(Refusals).ToBe(4);
  finally
    DeleteFile(Loop);
    RemoveDir(Base);
  end;
  {$ELSE}
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TCapabilitiesTests.TestNetHostAndPort;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcNet, 'api.example.com')
    .Allow(gcNet, 'files.example.com:8443');
  Expect<Boolean>(Capabilities.AllowsNetHost('api.example.com', 443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('API.Example.com', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('files.example.com',
    8443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('files.example.com',
    443)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('evil-api.example.com',
    443)).ToBe(False);
  Expect<Boolean>(Capabilities.Allows(gcNet, 'files.example.com:8443'))
    .ToBe(True);
  Expect<Boolean>(Capabilities.Allows(gcNet, 'files.example.com'))
    .ToBe(False);
  { An unscoped allow reaches any public host. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet);
  Expect<Boolean>(Capabilities.AllowsNetHost('anything.test', 80)).ToBe(True);
end;

procedure TCapabilitiesTests.TestNetWildcard;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('a.example.com', 443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('a.b.example.com',
    443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 443)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('badexample.com',
    443)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com.evil.test',
    443)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.example.com:8080');
  Expect<Boolean>(Capabilities.AllowsNetHost('a.example.com', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('a.example.com', 80)).ToBe(False);
  { A carve-out inside a wildcard. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.example.com')
    .Deny(gcNet, 'admin.example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('admin.example.com',
    443)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('www.example.com',
    443)).ToBe(True);
end;

procedure TCapabilitiesTests.TestNetNonASCIIHost;
const
  PRIVATE_SCOPE_TEXT = 'private';
var
  Capabilities: TGocciaCapabilities;
  Unicode, Hebrew, Scope: string;
  I: Integer;

  function Refuses(const AScope: string): Boolean;
  begin
    Result := False;
    try
      TGocciaCapabilities.None.Allow(gcNet, AScope);
    except
      on E: EGocciaCapabilityScopeError do
        Result := True;
    end;
  end;

begin
  Unicode := 'b' + WideChar($00FC) + 'cher.example';
  { A scope written in Unicode matches the ASCII form fetch() asks with, and
    is kept in that form, which a denial names. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, Unicode);
  Expect<Boolean>(Capabilities.AllowsNetHost('xn--bcher-kva.example',
    443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('bucher.example',
    443)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet,
    'B' + WideChar($00DC) + 'CHER.example:8443');
  Expect<Boolean>(Capabilities.AllowsNetHost('xn--bcher-kva.example',
    8443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('xn--bcher-kva.example',
    443)).ToBe(False);
  { The wildcard form: its "*." is read before the name is converted, so a
    right-to-left domain, whose every label UTS #46's Bidi rule checks, takes
    one too. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.' + Unicode);
  Expect<Boolean>(Capabilities.AllowsNetHost('a.xn--bcher-kva.example',
    443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('xn--bcher-kva.example',
    443)).ToBe(False);
  Hebrew := WideChar($05E9) + WideChar($05DC) + WideChar($05D5) +
    WideChar($05DD) + '.example';
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.' + Hebrew);
  Expect<Boolean>(Capabilities.AllowsNetHost('a.xn--9dbne9b.example',
    443)).ToBe(True);
  { A deny written in Unicode refuses the ASCII form, and names it. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.example')
    .Deny(gcNet, Unicode);
  Expect<Boolean>(Capabilities.AllowsNetHost('xn--bcher-kva.example',
    443)).ToBe(False);
  Expect<Boolean>(Capabilities.NetDenyScope('xn--bcher-kva.example', 443,
    Scope)).ToBe(True);
  Expect<string>(Scope).ToBe('xn--bcher-kva.example');
  Expect<Boolean>(Capabilities.AllowsNetHost('other.example', 443)).ToBe(True);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '*.example')
    .Deny(gcNet, '*.' + Unicode);
  Expect<Boolean>(Capabilities.AllowsNetHost('a.xn--bcher-kva.example',
    443)).ToBe(False);
  { An IP literal in full-width digits is that address, as new URL() reads
    it. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, WideChar($FF11) +
    WideChar($FF12) + WideChar($FF17) + '.0.0.1');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('localhost', 80)).ToBe(False);
  { Not scopes: a name ToASCII refuses (a label that starts with a combining
    mark), and syntax that only mapping makes: a full-width '*' or '/', and
    "private" in full-width letters, which is not the private grant. }
  Expect<Boolean>(Refuses(WideChar($0300) + 'x.example')).ToBe(True);
  Expect<Boolean>(Refuses(WideChar($FF0A) + '.example')).ToBe(True);
  Expect<Boolean>(Refuses('10.0.0.0' + WideChar($FF0F) + '8')).ToBe(True);
  Scope := '';
  { U+FF41 is the full-width 'a' }
  for I := 1 to Length(PRIVATE_SCOPE_TEXT) do
    Scope := Scope + WideChar($FF41 + Ord(PRIVATE_SCOPE_TEXT[I]) - Ord('a'));
  Expect<Boolean>(Refuses(Scope)).ToBe(True);
end;

procedure TCapabilitiesTests.TestNetCIDR;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '203.0.113.0/24');
  Expect<Boolean>(Capabilities.AllowsNetHost('203.0.113.7', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('203.0.114.7', 80)).ToBe(False);
  { An IP scope is not a hostname scope: names are not resolved to match. }
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 80)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, '198.51.100.0/24');
  Expect<Boolean>(Capabilities.AllowsNetHost('198.51.100.9', 80)).ToBe(False);
  { A CIDR deny also applies to where a hostname resolved. }
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '198.51.100.9')).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '93.184.216.34')).ToBe(True);
end;

procedure TCapabilitiesTests.TestNetIPv6;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '2001:db8::/32');
  Expect<Boolean>(Capabilities.AllowsNetHost('2001:db8::1', 443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('[2001:db8::1]', 443)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('2001:db9::1', 443)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '[2001:db8::5]:8080');
  Expect<Boolean>(Capabilities.AllowsNetHost('2001:db8:0::5', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('2001:db8::5', 80)).ToBe(False);
end;

procedure TCapabilitiesTests.TestPrivateMustBeNamed;
var
  Capabilities: TGocciaCapabilities;
begin
  { An unscoped allow does not imply private ranges. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('169.254.169.254', 80))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '10.1.2.3')).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '93.184.216.34')).ToBe(True);

  { A hostname allow whose resolution lands in a private range is refused. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'intranet.example');
  Expect<Boolean>(Capabilities.AllowsNetHost('intranet.example', 80))
    .ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('intranet.example', 80,
    '10.0.0.5')).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('intranet.example', 80,
    '::1')).ToBe(False);

  { Naming `private` lifts the refusal for otherwise allowed destinations. }
  Capabilities := Capabilities.Allow(gcNet, NET_PRIVATE_SCOPE);
  Expect<Boolean>(Capabilities.AllowsNetAddress('intranet.example', 80,
    '10.0.0.5')).ToBe(True);
end;

procedure TCapabilitiesTests.TestPrivateIsAStandaloneGrant;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, NET_PRIVATE_SCOPE);
  Expect<Boolean>(Capabilities.Grants(gcNet)).ToBe(True);
  { Private, loopback, and link-local literals are granted by `private`. }
  Expect<Boolean>(Capabilities.AllowsNetHost('10.0.0.5', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('[::1]', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('169.254.169.254', 80))
    .ToBe(True);
  { Public literals are not. }
  Expect<Boolean>(Capabilities.AllowsNetHost('93.184.216.34', 80))
    .ToBe(False);
  { A name passes provisionally; where it resolves decides. }
  Expect<Boolean>(Capabilities.AllowsNetHost('localhost', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('localhost', 8080,
    '127.0.0.1')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 443,
    '93.184.216.34')).ToBe(False);

  { With a host allow beside it, public destinations need the host. }
  Capabilities := Capabilities.Allow(gcNet, 'example.com');
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 443,
    '93.184.216.34')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('other.test', 443,
    '93.184.216.35')).ToBe(False);

  { Every layer must grant the private destination. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, NET_PRIVATE_SCOPE)
    .Narrow(TGocciaCapabilities.None.Allow(gcNet, 'localhost'));
  Expect<Boolean>(Capabilities.AllowsNetAddress('localhost', 80,
    '127.0.0.1')).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, NET_PRIVATE_SCOPE)
    .Narrow(TGocciaCapabilities.None.Allow(gcNet, NET_PRIVATE_SCOPE));
  Expect<Boolean>(Capabilities.AllowsNetAddress('localhost', 80,
    '127.0.0.1')).ToBe(True);
end;

procedure TCapabilitiesTests.TestExplicitAddressNamesPrivate;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 8080,
    '127.0.0.1')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 8080,
    '127.0.0.2')).ToBe(False);
  { An IP scope does not match a name: localhost needs a host allow. }
  Expect<Boolean>(Capabilities.AllowsNetHost('localhost', 8080)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '10.0.0.0/8');
  Expect<Boolean>(Capabilities.AllowsNetHost('10.20.30.40', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('192.168.0.1', 80)).ToBe(False);
  { A port-scoped address names the address for that port only. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1:8080');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 8081)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1')
    .Deny(gcNet, '127.0.0.1:9000');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 8080)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 9000)).ToBe(False);
end;

procedure TCapabilitiesTests.TestDenyPrivateWins;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1')
    .Allow(gcNet, NET_PRIVATE_SCOPE)
    .Deny(gcNet, NET_PRIVATE_SCOPE);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 80,
    '127.0.0.1')).ToBe(False);
  Capabilities := Capabilities.Allow(gcNet, 'example.com');
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '93.184.216.34')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '10.0.0.1')).ToBe(False);
end;

procedure TCapabilitiesTests.TestNarrowingNeverWidens;
const
  SCOPES: array[0..4] of string = ('', 'a', 'a/b', 'c', 'a/b/c');
  REQUESTS: array[0..4] of string = ('a/x', 'a/b/x', 'a/b/c/x', 'c/x', 'd/x');
var
  Parent, Child, Narrowed: TGocciaCapabilities;
  P, C, R, Mode: Integer;

  function Build(const AScopeIndex, AMode: Integer): TGocciaCapabilities;
  begin
    Result := TGocciaCapabilities.None;
    if SCOPES[AScopeIndex] = '' then
      Result := Result.Allow(gcRead)
    else
      Result := Result.Allow(gcRead, RootPath(SCOPES[AScopeIndex]));
    if (AMode = 1) and (SCOPES[AScopeIndex] <> '') then
      Result := Result.Deny(gcRead, RootPath(SCOPES[AScopeIndex] + '/c'));
  end;

begin
  for Mode := 0 to 1 do
    for P := Low(SCOPES) to High(SCOPES) do
      for C := Low(SCOPES) to High(SCOPES) do
      begin
        Parent := Build(P, Mode);
        Child := Build(C, 1 - Mode);
        Narrowed := Parent.Narrow(Child);
        for R := Low(REQUESTS) to High(REQUESTS) do
          if Narrowed.AllowsPath(gcRead, RootPath(REQUESTS[R])) and
             not (Parent.AllowsPath(gcRead, RootPath(REQUESTS[R])) and
               Child.AllowsPath(gcRead, RootPath(REQUESTS[R]))) then
            Fail(Format('narrowing widened %s (parent %s, child %s)',
              [REQUESTS[R], SCOPES[P], SCOPES[C]]));
      end;

  Parent := TGocciaCapabilities.None.Allow(gcNet, 'example.com');
  Narrowed := Parent.Narrow(TGocciaCapabilities.Unrestricted);
  Expect<Boolean>(Narrowed.AllowsNetHost('example.com', 443)).ToBe(True);
  Expect<Boolean>(Narrowed.AllowsNetHost('other.test', 443)).ToBe(False);
  Expect<Boolean>(Narrowed.AllowsNetAddress('example.com', 443,
    '127.0.0.1')).ToBe(False);
  Expect<Boolean>(Narrowed.Grants(gcFFI)).ToBe(False);
  Expect<Integer>(Narrowed.LayerCount).ToBe(2);
  { An allow added after narrowing lands in the child layer only. }
  Narrowed := Narrowed.Allow(gcNet, 'other.test');
  Expect<Boolean>(Narrowed.AllowsNetHost('other.test', 443)).ToBe(False);
end;

procedure TCapabilitiesTests.TestNarrowToNoneDeniesAll;
var
  Narrowed: TGocciaCapabilities;
begin
  Narrowed := TGocciaCapabilities.Unrestricted.Narrow(
    TGocciaCapabilities.None);
  Expect<Boolean>(Narrowed.AllowsPath(gcRead, RootPath('a'))).ToBe(False);
  Narrowed := TGocciaCapabilities.Unrestricted.Narrow(
    Default(TGocciaCapabilities));
  Expect<Boolean>(Narrowed.AllowsNetHost('example.com', 443)).ToBe(False);
end;

procedure TCapabilitiesTests.TestImmutabilityAndCopyIsolation;
var
  Base, Extended, Copied, Denied: TGocciaCapabilities;
begin
  Base := TGocciaCapabilities.None.Allow(gcRead, RootPath('a'));
  Extended := Base.Allow(gcRead, RootPath('b'));
  Expect<Boolean>(Base.AllowsPath(gcRead, RootPath('b/x'))).ToBe(False);
  Expect<Boolean>(Extended.AllowsPath(gcRead, RootPath('b/x'))).ToBe(True);

  Copied := Base;
  Denied := Copied.Deny(gcRead, RootPath('a'));
  Expect<Boolean>(Copied.AllowsPath(gcRead, RootPath('a/x'))).ToBe(True);
  Expect<Boolean>(Base.AllowsPath(gcRead, RootPath('a/x'))).ToBe(True);
  Expect<Boolean>(Denied.AllowsPath(gcRead, RootPath('a/x'))).ToBe(False);

  Denied := Extended.Narrow(Base).Deny(gcRead);
  Expect<Boolean>(Extended.AllowsPath(gcRead, RootPath('a/x'))).ToBe(True);
  Expect<Integer>(Extended.LayerCount).ToBe(1);
  Expect<Integer>(Denied.LayerCount).ToBe(2);
end;

procedure TCapabilitiesTests.TestNodeModulesCeilings;
var
  Capabilities: TGocciaCapabilities;
  Ceiling: string;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcImport,
    IMPORT_NODE_MODULES_SCOPE);
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app/src'),
    Ceiling)).ToBe(True);
  Expect<string>(Ceiling).ToBe('');

  Capabilities := TGocciaCapabilities.None.Allow(gcImport,
    IMPORT_NODE_MODULES_SCOPE + '=' + RootPath('app'));
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app/src'),
    Ceiling)).ToBe(True);
  Expect<string>(Ceiling).ToBe(RootPath('app'));
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('elsewhere'),
    Ceiling)).ToBe(False);
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('application'),
    Ceiling)).ToBe(False);

  { Narrowing to a deeper ceiling bounds the walk further. }
  Capabilities := TGocciaCapabilities.None
    .Allow(gcImport, IMPORT_NODE_MODULES_SCOPE)
    .Narrow(TGocciaCapabilities.None.Allow(gcImport,
      IMPORT_NODE_MODULES_SCOPE + '=' + RootPath('app/packages')));
  Expect<Boolean>(Capabilities.NodeModulesCeiling(
    RootPath('app/packages/one'), Ceiling)).ToBe(True);
  Expect<string>(Ceiling).ToBe(RootPath('app/packages'));
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app'),
    Ceiling)).ToBe(False);

  { Two grants in one layer are a union: the higher ceiling wins. }
  Capabilities := TGocciaCapabilities.None
    .Allow(gcImport, IMPORT_NODE_MODULES_SCOPE + '=' + RootPath('app/src'))
    .Allow(gcImport, IMPORT_NODE_MODULES_SCOPE + '=' + RootPath('app'));
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app/src/x'),
    Ceiling)).ToBe(True);
  Expect<string>(Ceiling).ToBe(RootPath('app'));
end;

procedure TCapabilitiesTests.TestNodeModulesDeny;
var
  Capabilities: TGocciaCapabilities;
  Ceiling: string;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcImport, IMPORT_NODE_MODULES_SCOPE)
    .Deny(gcImport, IMPORT_NODE_MODULES_SCOPE + '=' + RootPath('app/vendor'));
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app/src'),
    Ceiling)).ToBe(True);
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app/vendor/x'),
    Ceiling)).ToBe(False);
  Capabilities := Capabilities.Deny(gcImport, IMPORT_NODE_MODULES_SCOPE);
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app/src'),
    Ceiling)).ToBe(False);
end;

procedure TCapabilitiesTests.TestProviderScopes;
var
  Capabilities: TGocciaCapabilities;
  Ceiling: string;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcImport, 'github');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    'raylib')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('GitHub', 'Frostney',
    'Raylib')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('gitlab', 'frostney',
    'raylib')).ToBe(False);
  Expect<Boolean>(Capabilities.Allows(gcImport,
    'github:frostney/raylib')).ToBe(True);
  { A provider grant is not a node_modules grant. }
  Expect<Boolean>(Capabilities.NodeModulesCeiling(RootPath('app'),
    Ceiling)).ToBe(False);
  Capabilities := Capabilities.Deny(gcImport, 'github');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    'raylib')).ToBe(False);
end;

procedure TCapabilitiesTests.TestProviderOwnerAndRepositoryScopes;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcImport, 'github:frostney');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    'raylib')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'FROSTNEY',
    'other')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'someone',
    'raylib')).ToBe(False);
  { An owner scope is not a prefix of another owner's name. }
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostneyx',
    'raylib')).ToBe(False);

  Capabilities := TGocciaCapabilities.None.Allow(gcImport,
    'github:Frostney/GocciaScript-Raylib');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    'gocciascript-raylib')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    'GocciaScript')).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'frostney',
    '')).ToBe(False);
  { Scopes are stored lowercased. }
  Expect<Boolean>(Pos('github:frostney/gocciascript-raylib',
    Capabilities.ToJSON) > 0).ToBe(True);
end;

procedure TCapabilitiesTests.TestProviderDenyWins;
var
  Capabilities: TGocciaCapabilities;
  Scope: string;
begin
  { An owner deny carves every repository of that owner out of a provider
    grant, in either order. }
  Capabilities := TGocciaCapabilities.None
    .Deny(gcImport, 'github:evil')
    .Allow(gcImport, 'github');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'evil',
    'pkg')).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'good',
    'pkg')).ToBe(True);
  Expect<Boolean>(Capabilities.ProviderPackageDenyScope('github', 'Evil',
    'pkg', Scope)).ToBe(True);
  Expect<string>(Scope).ToBe('github:evil');
  Expect<Boolean>(Capabilities.ProviderPackageDenyScope('github', 'good',
    'pkg', Scope)).ToBe(False);

  Capabilities := TGocciaCapabilities.None
    .Allow(gcImport, 'github:good/pkg')
    .Deny(gcImport, 'github:good/pkg');
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'good',
    'pkg')).ToBe(False);

  { A narrowed layer must allow too. }
  Capabilities := TGocciaCapabilities.None.Allow(gcImport, 'github')
    .Narrow(TGocciaCapabilities.None.Allow(gcImport, 'github:good'));
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'good',
    'pkg')).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'other',
    'pkg')).ToBe(False);

  Capabilities := TGocciaCapabilities.Unrestricted.Deny(gcImport);
  Expect<Boolean>(Capabilities.AllowsProviderPackage('github', 'good',
    'pkg')).ToBe(False);
  Expect<Boolean>(Capabilities.ProviderPackageDenyScope('github', 'good',
    'pkg', Scope)).ToBe(True);
  Expect<string>(Scope).ToBe('');
end;

procedure TCapabilitiesTests.TestProviderScopeGrammar;

  function Rejects(const AScope: string): Boolean;
  begin
    try
      TGocciaCapabilities.None.Allow(gcImport, AScope);
      Result := False;
    except
      on EGocciaCapabilityScopeError do
        Result := True;
    end;
  end;

begin
  Expect<Boolean>(Rejects('github')).ToBe(False);
  Expect<Boolean>(Rejects('GitHub')).ToBe(False);
  Expect<Boolean>(Rejects('github:owner')).ToBe(False);
  Expect<Boolean>(Rejects('github:owner/repo.name_x')).ToBe(False);
  { Only the github provider exists. }
  Expect<Boolean>(Rejects('gitlab')).ToBe(True);
  Expect<Boolean>(Rejects('example.com')).ToBe(True);
  Expect<Boolean>(Rejects('github:')).ToBe(True);
  Expect<Boolean>(Rejects('github:owner/')).ToBe(True);
  Expect<Boolean>(Rejects('github:/repo')).ToBe(True);
  Expect<Boolean>(Rejects('github:owner/repo/extra')).ToBe(True);
  Expect<Boolean>(Rejects('github:owner/..')).ToBe(True);
  Expect<Boolean>(Rejects('github:-owner')).ToBe(True);
  Expect<Boolean>(Rejects('github:owner@v1')).ToBe(True);
  Expect<Boolean>(Rejects('github:owner/repo@v1')).ToBe(True);
  Expect<Boolean>(Rejects('github:ow_ner')).ToBe(True);
end;

procedure TCapabilitiesTests.TestGrantsAndDeniesAll;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcFFI, RootPath('lib'));
  Expect<Boolean>(Capabilities.Grants(gcFFI)).ToBe(True);
  Expect<Boolean>(Capabilities.Grants(gcRead)).ToBe(False);
  Expect<Boolean>(Capabilities.DeniesAll(gcFFI)).ToBe(False);
  Capabilities := Capabilities.Narrow(TGocciaCapabilities.None);
  Expect<Boolean>(Capabilities.Grants(gcFFI)).ToBe(False);
  Capabilities := TGocciaCapabilities.Unrestricted.Deny(gcRead);
  Expect<Boolean>(Capabilities.DeniesAll(gcRead)).ToBe(True);
  Expect<Boolean>(Capabilities.Grants(gcRead)).ToBe(False);
  Expect<Boolean>(Capabilities.Grants(gcNet)).ToBe(True);
end;

procedure TCapabilitiesTests.TestAllowsUnscoped;
begin
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI)
    .AllowsUnscoped(gcFFI)).ToBe(True);
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI, RootPath('lib'))
    .AllowsUnscoped(gcFFI)).ToBe(False);
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI)
    .Deny(gcFFI, RootPath('lib')).AllowsUnscoped(gcFFI)).ToBe(False);
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI)
    .Narrow(TGocciaCapabilities.None.Allow(gcFFI, RootPath('lib')))
    .AllowsUnscoped(gcFFI)).ToBe(False);
  Expect<Boolean>(Default(TGocciaCapabilities).AllowsUnscoped(gcFFI))
    .ToBe(False);
  { HasDeny: any deny, scoped or not, in any layer. }
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI).HasDeny(gcFFI))
    .ToBe(False);
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI)
    .Deny(gcFFI, RootPath('lib')).HasDeny(gcFFI)).ToBe(True);
  Expect<Boolean>(TGocciaCapabilities.None.Deny(gcFFI).HasDeny(gcFFI))
    .ToBe(True);
  Expect<Boolean>(TGocciaCapabilities.None.Allow(gcFFI)
    .Narrow(TGocciaCapabilities.None.Allow(gcFFI).Deny(gcFFI,
      RootPath('lib'))).HasDeny(gcFFI)).ToBe(True);
  Expect<Boolean>(TGocciaCapabilities.None.Deny(gcRead, RootPath('lib'))
    .HasDeny(gcFFI)).ToBe(False);
end;

procedure TCapabilitiesTests.TestNetTrailingDot;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, 'tracker.example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('tracker.example.com.', 443))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('TRACKER.example.com.', 443))
    .ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'api.example.com.');
  Expect<Boolean>(Capabilities.AllowsNetHost('api.example.com', 443))
    .ToBe(True);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, '*.example.com');
  Expect<Boolean>(Capabilities.AllowsNetHost('a.example.com.', 443))
    .ToBe(False);
end;

procedure TCapabilitiesTests.TestNetMappedIPv6;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Allow(gcNet, NET_PRIVATE_SCOPE).Deny(gcNet, '169.254.169.254');
  Expect<Boolean>(Capabilities.AllowsNetHost('::ffff:169.254.169.254', 80))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('[::ffff:a9fe:a9fe]', 80))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '::ffff:a9fe:a9fe'))
    .ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, '198.51.100.0/24');
  Expect<Boolean>(Capabilities.AllowsNetHost('::ffff:198.51.100.7', 80))
    .ToBe(False);
  { A mapped loopback is private, and naming the IPv4 address names it. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet);
  Expect<Boolean>(Capabilities.AllowsNetHost('::ffff:127.0.0.1', 80))
    .ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
  Expect<Boolean>(Capabilities.AllowsNetHost('::ffff:7f00:1', 80))
    .ToBe(True);
  { A mapped public address is as public as its IPv4 form. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '::ffff:8.8.8.8'))
    .ToBe(True);
end;

procedure TCapabilitiesTests.TestNetEmbeddedIPv4Ranges;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '::127.0.0.1')).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '64:ff9b::a9fe:a9fe'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '64:ff9b::808:808'))
    .ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '2002:7f00:1::1'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '2002:c0a8:101::'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '2002:808:808::1'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('example.com', 80,
    '2606:4700::1111'))
    .ToBe(True);
end;

{ A deny on an IPv4 address must cover every IPv6 spelling that reaches the
  same host, and an allow naming it names them too. }
procedure TCapabilitiesTests.TestNetEmbeddedIPv4Scopes;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Allow(gcNet, NET_PRIVATE_SCOPE).Deny(gcNet, '169.254.169.254');
  Expect<Boolean>(Capabilities.AllowsNetAddress('64:ff9b::a9fe:a9fe', 80,
    '64:ff9b::a9fe:a9fe'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('2002:a9fe:a9fe::1', 80,
    '2002:a9fe:a9fe::1'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('[64:ff9b::a9fe:a9fe]', 80))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('[2002:a9fe:a9fe::1]', 80))
    .ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, '198.51.100.0/24');
  Expect<Boolean>(Capabilities.AllowsNetAddress('64:ff9b::c633:6407', 80,
    '64:ff9b::c633:6407'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('2002:c633:6407::', 80,
    '2002:c633:6407::'))
    .ToBe(False);
  { The IPv6 spelling of an address outside the range stays allowed. }
  Expect<Boolean>(Capabilities.AllowsNetAddress('64:ff9b::808:808', 80,
    '64:ff9b::808:808'))
    .ToBe(True);
  { An IPv4 allow does not reach its translated spellings: 2002:a00:5::/48
    names a 6to4 relay site, not the host 10.0.0.5. NAT64 behaves the same. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '10.0.0.5');
  Expect<Boolean>(Capabilities.AllowsNetHost('10.0.0.5', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('[2002:a00:5::1]', 80))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('2002:a00:5::1', 80,
    '2002:a00:5::1'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('64:ff9b::a00:5', 80,
    '64:ff9b::a00:5'))
    .ToBe(False);
  { Nor does an IPv4 range name the private hosts they translate to. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Allow(gcNet, '10.0.0.0/8');
  Expect<Boolean>(Capabilities.AllowsNetAddress('64:ff9b::a00:1', 80,
    '64:ff9b::a00:1'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('[2002:a00:1::1]', 80))
    .ToBe(False);
end;

procedure TCapabilitiesTests.TestNetIPLiteralTrailingDot;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1.');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1.', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 80,
    '127.0.0.1')).ToBe(True);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1.:18765');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 18765)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 18766)).ToBe(False);
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, '198.51.100.7.');
  Expect<Boolean>(Capabilities.AllowsNetHost('198.51.100.7', 80)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('198.51.100.7', 80,
    '198.51.100.7')).ToBe(False);
end;

{ Naming a private address through `127.0.0.1:18765` lifts the private
  refusal for that port, not for every port of the host — neither for the
  literal nor for a host name that resolves to it. }
procedure TCapabilitiesTests.TestPortScopedAddressNamesOnlyItsPort;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Allow(gcNet, '127.0.0.1:18765');
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 18765)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 22)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 18765,
    '127.0.0.1'))
    .ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 22,
    '127.0.0.1')).ToBe(False);
  Expect<Boolean>(Pos('private',
    Capabilities.ExplainNetHostDenial('127.0.0.1', 22)) > 0).ToBe(True);
  { An unported scope names the address on every port. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Allow(gcNet, '127.0.0.1');
  Expect<Boolean>(Capabilities.AllowsNetAddress('127.0.0.1', 22,
    '127.0.0.1')).ToBe(True);
  { A port-scoped deny applies to its port; with no port known it applies. }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    .Deny(gcNet, '93.184.216.34:22');
  Expect<Boolean>(Capabilities.AllowsNetAddress('93.184.216.34', 80,
    '93.184.216.34'))
    .ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetAddress('93.184.216.34', 22,
    '93.184.216.34'))
    .ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetAddress('93.184.216.34', 0,
    '93.184.216.34')).ToBe(False);
end;

{ macOS hands out temporary directories under /var, a symlink to
  /private/var, and reports the working directory physically; a config's
  relative ceiling is resolved from the config's canonical directory while the
  importer may be spelled through a link. A ceiling spelled one way must still
  contain an importer spelled the other, and the walk must get a ceiling
  spelled like the importer: the importer's own ancestor that names it. }
procedure TCapabilitiesTests.TestNodeModulesCeilingThroughASymlink;
{$IFDEF UNIX}
var
  Base, RealDir, LinkDir, Ceiling: string;
{$ENDIF}
begin
  {$IFDEF UNIX}
  Base := CreateUniqueTempDir('goccia-ceiling-');
  RealDir := Base + '/private-var/project';
  LinkDir := Base + '/var';
  ForceDirectories(RealDir + '/src');
  if fpSymlink(PAnsiChar(AnsiString(Base + '/private-var')),
     PAnsiChar(AnsiString(LinkDir))) <> 0 then
    Fail('could not create the test symlink');
  try
    { The ceiling is spelled through the link; the importer physically. }
    Expect<Boolean>(TGocciaCapabilities.None.Allow(gcImport,
      'node_modules=' + LinkDir + '/project/src')
      .NodeModulesCeiling(RealDir + '/src', Ceiling)).ToBe(True);
    Expect<string>(Ceiling).ToBe(RealDir + '/src');
    { The ceiling is spelled physically; the importer through the link. }
    Expect<Boolean>(TGocciaCapabilities.None.Allow(gcImport,
      'node_modules=' + CanonicalCapabilityPath(RealDir))
      .NodeModulesCeiling(LinkDir + '/project/src', Ceiling)).ToBe(True);
    Expect<string>(Ceiling).ToBe(LinkDir + '/project');
    { Spelled alike, the ceiling is handed on as written. }
    Expect<Boolean>(TGocciaCapabilities.None.Allow(gcImport,
      'node_modules=' + LinkDir + '/project')
      .NodeModulesCeiling(LinkDir + '/project/src', Ceiling)).ToBe(True);
    Expect<string>(Ceiling).ToBe(LinkDir + '/project');
    { A deny scope spelled through the link covers the physical importer. }
    Expect<Boolean>(TGocciaCapabilities.None.Allow(gcImport)
      .Deny(gcImport, 'node_modules=' + LinkDir + '/project')
      .DeniesNodeModules(RealDir + '/src')).ToBe(True);
    { Outside the ceiling stays outside. }
    Expect<Boolean>(TGocciaCapabilities.None.Allow(gcImport,
      'node_modules=' + LinkDir + '/project/src')
      .NodeModulesCeiling(RealDir, Ceiling)).ToBe(False);
  finally
    DeleteFile(LinkDir);
    RemoveDir(RealDir + '/src');
    RemoveDir(RealDir);
    RemoveDir(Base + '/private-var');
    RemoveDir(Base);
  end;
  {$ELSE}
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TCapabilitiesTests.TestNetCIDRZero;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, '0.0.0.0/0');
  Expect<Boolean>(Capabilities.AllowsNetHost('8.8.8.8', 53)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(True);
  Expect<Boolean>(Capabilities.AllowsNetHost('169.254.169.254', 80))
    .ToBe(True);
  { Host names are never resolved to match an address scope. }
  Expect<Boolean>(Capabilities.AllowsNetHost('example.com', 80)).ToBe(False);
  { A private deny still wins over the range. }
  Capabilities := Capabilities.Deny(gcNet, NET_PRIVATE_SCOPE);
  Expect<Boolean>(Capabilities.AllowsNetHost('127.0.0.1', 80)).ToBe(False);
  Expect<Boolean>(Capabilities.AllowsNetHost('8.8.8.8', 53)).ToBe(True);
end;

procedure TCapabilitiesTests.TestExplainNetHostDenial;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'api.example.com:8443')
    .Deny(gcNet, 'blocked.example.com');
  Expect<string>(Capabilities.ExplainNetHostDenial('api.example.com', 8443))
    .ToBe('');
  Expect<string>(Capabilities.ExplainNetHostDenial('other.example.com', 80))
    .ToBe('the net capability does not allow this host');
  Expect<string>(Capabilities.ExplainNetHostDenial('api.example.com', 443))
    .ToBe('the net capability does not allow port 443 of this host');
  Expect<string>(Capabilities.ExplainNetHostDenial('blocked.example.com', 80))
    .ToBe('a net deny covers this host');
  Capabilities := TGocciaCapabilities.None.Allow(gcNet);
  Expect<string>(Capabilities.ExplainNetHostDenial('10.0.0.1', 80))
    .ToBe('the host is a private, loopback, or link-local address the net ' +
      'capability does not name');
end;

procedure TCapabilitiesTests.TestToJSON;
var
  Capabilities: TGocciaCapabilities;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'Example.com')
    .Deny(gcFFI);
  Expect<string>(Capabilities.ToJSON).ToBe(
    '{"layers":[{' +
    '"read":{"allowAll":false,"allow":[],"denyAll":false,"deny":[]},' +
    '"net":{"allowAll":false,"allow":["example.com"],"denyAll":false,"deny":[]},' +
    '"ffi":{"allowAll":false,"allow":[],"denyAll":true,"deny":[]},' +
    '"import":{"allowAll":false,"allow":[],"denyAll":false,"deny":[]}}]}');
end;


const
  NET_VECTORS_FILE = 'scripts/lib/net-capability-vectors.tsv';
  NET_VECTOR_COLUMNS = 8;
  { an unscoped allow (allowAll) in the allow column }
  NET_VECTOR_ALLOW_ALL = '(all)';

{ The vectors file, found from the working directory or from the test
  program's own directory (build/), upwards. }
function NetVectorsPath: string;
var
  Directory: string;
  Level: Integer;
begin
  for Directory in [GetCurrentDir, ExtractFileDir(ExpandFileName(ParamStr(0)))] do
  begin
    Result := IncludeTrailingPathDelimiter(Directory);
    for Level := 0 to 3 do
    begin
      if FileExists(Result + NET_VECTORS_FILE) then
        Exit(Result + NET_VECTORS_FILE);
      Result := Result + '..' + PathDelim;
    end;
  end;
  Result := '';
end;

function NetVectorList(const AText: string): TUnicodeStringArray;
begin
  if AText = '-' then
    Result := nil
  else
    Result := AText.Split([',']);
end;

procedure TCapabilitiesTests.TestNetVectors;
var
  Lines: TStringList;
  Fields, Scopes: TUnicodeStringArray;
  Capabilities, Narrowing: TGocciaCapabilities;
  Line, Method, Scope, Verdict: string;
  Port, Checked: Integer;
begin
  Expect<Boolean>(NetVectorsPath <> '').ToBe(True);
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(NetVectorsPath);
    Checked := 0;
    for Line in Lines do
    begin
      if (Line = '') or (Line[1] = '#') then
        Continue;
      Fields := Line.Split([#9]);
      Expect<Integer>(Length(Fields)).ToBe(NET_VECTOR_COLUMNS);
      Capabilities := TGocciaCapabilities.None;
      if Fields[0] = NET_VECTOR_ALLOW_ALL then
        Capabilities := Capabilities.Allow(gcNet)
      else
        for Scope in NetVectorList(Fields[0]) do
          Capabilities := Capabilities.Allow(gcNet, Scope);
      for Scope in NetVectorList(Fields[1]) do
        Capabilities := Capabilities.Deny(gcNet, Scope);
      Scopes := NetVectorList(Fields[2]);
      if Length(Scopes) > 0 then
      begin
        Narrowing := TGocciaCapabilities.None;
        for Scope in Scopes do
          Narrowing := Narrowing.Allow(gcNet, Scope);
        Capabilities := Capabilities.Narrow(Narrowing);
      end;
      Port := StrToInt(Fields[4]);
      Method := Fields[6];
      if Method = '-' then
        Method := '';
      if Fields[5] = '-' then
        case Capabilities.NetHostVerdict(Fields[3], Port, Method) of
          nhvAllowed:
            Verdict := 'allowed';
          nhvDenied:
            Verdict := 'denied';
          nhvPrivateNotNamed:
            Verdict := 'privateNotNamed';
        else
          Verdict := 'notAllowed';
        end
      else if Capabilities.AllowsNetAddress(Fields[3], Port, Fields[5],
        Method) then
        Verdict := 'allowed'
      else
        Verdict := 'refused';
      Expect<string>(Line + ' -> ' + Verdict).ToBe(Line + ' -> ' + Fields[7]);
      Inc(Checked);
    end;
    Expect<Boolean>(Checked > 0).ToBe(True);
  finally
    Lines.Free;
  end;
end;

procedure TCapabilitiesTests.TestNetRulesJSONIsCanonical;
begin
  Expect<string>(TGocciaCapabilities.None
    .Allow(gcNet, 'Localhost:0x50')
    .Allow(gcNet, '10.0.0.0/$8')
    .Allow(gcNet, '[::FFFF:7f00:1]:443')
    .Allow(gcNet, '*.Example.COM')
    .Deny(gcNet, 'localhost:0xaead')
    .Deny(gcNet, 'private').NetRulesJSON).ToBe(
    '[{"allowAll":false,"allow":["localhost:80","10.0.0.0/8",' +
    '"127.0.0.1:443","*.example.com"],"denyAll":false,' +
    '"deny":["localhost:44717","private"]}]');
end;

procedure TCapabilitiesTests.TestNetMethodScopedAllowAndCanonicalJSON;
var
  Caps: TGocciaCapabilities;
begin
  Caps := TGocciaCapabilities.None.Allow(gcNet, 'head+get Api.Example.Com:8443');
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 8443)).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 8443, 'GET')).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 8443, 'HEAD')).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 8443, 'POST')).ToBe(False);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'GET')).ToBe(False);
  Expect<string>(Caps.ExplainNetHostDenial('api.example.com', 8443, 'POST')).ToBe(
    'the net capability does not allow POST to this host');
  Expect<string>(Caps.NetRulesJSON).ToBe(
    '[{"allowAll":false,"allow":["GET+HEAD api.example.com:8443"],"denyAll":false,"deny":[]}]');
end;

procedure TCapabilitiesTests.TestNetMethodScopedDenyCarvesOutMethod;
var
  Caps: TGocciaCapabilities;
  DenyScope: string;
begin
  Caps := TGocciaCapabilities.None
    .Allow(gcNet, 'api.example.com')
    .Deny(gcNet, 'post api.example.com');
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443)).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'GET')).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'POST')).ToBe(False);
  Expect<Boolean>(Caps.NetDenyScope('api.example.com', 443, DenyScope, 'POST')).ToBe(True);
  Expect<string>(DenyScope).ToBe('POST api.example.com');
  Expect<string>(Caps.ExplainNetHostDenial('api.example.com', 443, 'POST')).ToBe(
    'a net deny covers POST to this host');
end;

procedure TCapabilitiesTests.TestNetMethodScopedNarrowing;
var
  Caps: TGocciaCapabilities;
begin
  Caps := TGocciaCapabilities.None
    .Allow(gcNet, 'api.example.com')
    .Narrow(TGocciaCapabilities.None.Allow(gcNet, 'GET+HEAD api.example.com'));
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'GET')).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'POST')).ToBe(False);
end;

procedure TCapabilitiesTests.TestNetMethodScopesNameEveryMethod;
const
  METHODS: array[0..5] of string =
    ('GET', 'HEAD', 'POST', 'PUT', 'PATCH', 'DELETE');
var
  Caps: TGocciaCapabilities;
  Granted, Method, DenyScope: string;
begin
  Caps := TGocciaCapabilities.None.Allow(gcNet, 'api.example.com');
  for Method in METHODS do
    Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, Method))
      .ToBe(True);
  Expect<Boolean>(Caps.Allows(gcNet,
    'GET+HEAD+POST+PUT+PATCH+DELETE api.example.com')).ToBe(True);

  for Granted in METHODS do
  begin
    Caps := TGocciaCapabilities.None.Allow(gcNet,
      LowerCase(Granted) + ' api.example.com');
    for Method in METHODS do
      Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, Method))
        .ToBe(Method = Granted);
  end;

  { the list is written back in one order, whatever order it came in }
  Caps := TGocciaCapabilities.None.Allow(gcNet,
    'delete+patch+put+post api.example.com');
  Expect<string>(Caps.NetRulesJSON).ToBe('[{"allowAll":false,' +
    '"allow":["POST+PUT+PATCH+DELETE api.example.com"],"denyAll":false,"deny":[]}]');
  Expect<Boolean>(Caps.Allows(gcNet, 'PUT+DELETE api.example.com')).ToBe(True);
  Expect<Boolean>(Caps.Allows(gcNet, 'GET+PUT api.example.com')).ToBe(False);

  { a deny that names every method refuses the host itself; one that leaves
    a method out does not }
  Caps := TGocciaCapabilities.None.Allow(gcNet, 'api.example.com')
    .Deny(gcNet, 'GET+HEAD+POST api.example.com');
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443)).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'POST'))
    .ToBe(False);
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443, 'PUT'))
    .ToBe(True);
  Caps := Caps.Deny(gcNet, 'GET+HEAD+POST+PUT+PATCH+DELETE api.example.com');
  Expect<Boolean>(Caps.AllowsNetHost('api.example.com', 443)).ToBe(False);
  Expect<Boolean>(Caps.NetDenyScope('api.example.com', 443, DenyScope,
    'DELETE')).ToBe(True);
end;

procedure TCapabilitiesTests.TestNetMethodScopedIDNAAndPrivate;
var
  Caps: TGocciaCapabilities;
begin
  Caps := TGocciaCapabilities.None
    .Allow(gcNet, 'POST b'#$C3#$BC'cher.example');
  Expect<Boolean>(Caps.AllowsNetHost('xn--bcher-kva.example', 443, 'POST')).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetHost('xn--bcher-kva.example', 443, 'GET')).ToBe(False);
  Caps := Caps.Allow(gcNet, 'GET private');
  Expect<Boolean>(Caps.AllowsNetAddress('xn--bcher-kva.example', 443, '93.184.216.34', 'GET')).ToBe(False);
  Expect<Boolean>(Caps.AllowsNetAddress('localhost', 80, '127.0.0.1', 'GET')).ToBe(True);
  Expect<Boolean>(Caps.AllowsNetAddress('localhost', 80, '127.0.0.1', 'POST')).ToBe(False);
  Expect<string>(Caps.NetRulesJSON).ToBe(
    '[{"allowAll":false,"allow":["POST xn--bcher-kva.example","GET private"],"denyAll":false,"deny":[]}]');
end;

procedure TCapabilitiesTests.TestMalformedNetMethodPrefixesRejected;
var
  Rejected: Boolean;
  BadScope: string;
begin
  for BadScope in ['OPTIONS api.example.com', 'GET+GET api.example.com',
      'PUT+PUT api.example.com', 'DELETE+delete api.example.com',
      'GET+ api.example.com', '+GET api.example.com', 'GET,HEAD api.example.com'] do
  begin
    Rejected := False;
    try
      TGocciaCapabilities.None.Allow(gcNet, BadScope);
    except
      on EGocciaCapabilityScopeError do
        Rejected := True;
    end;
    Expect<Boolean>(Rejected).ToBe(True);
  end;
end;

begin
  TestRunnerProgram.AddSuite(TCapabilitiesTests.Create('Capabilities'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
