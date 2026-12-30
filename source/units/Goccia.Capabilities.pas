unit Goccia.Capabilities;

{ The engine-owned capability set (ADR 0122).

  A capability set says which host resources an engine may reach beyond the
  process: host files (`read`), the network (`net`), native libraries (`ffi`),
  and non-local module sources (`import`). It is an immutable value: every
  builder returns a new set and deep-copies the rules it carries, so a set
  handed to an engine can never change underneath it, and no caller can reach
  the rule arrays inside it.

  A set is a stack of layers. The root layer is what a host granted; each
  nested context (a ShadowRealm, a sandbox runScript child, a narrowed embedder
  context) appends a layer through Narrow. A request is allowed only when every
  layer allows it and no layer denies it, so a narrowed set can never allow
  more than its parent. Within a layer, and across layers, a deny always wins
  over an allow regardless of the order they were added in.

  A zero-initialized value, and None, grant nothing. }

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.FileUtils;

type
  TGocciaCapability = (gcRead, gcNet, gcFFI, gcImport);

  EGocciaCapabilityScopeError = class(Exception);
  { A read or ffi scope whose real path is unknown: it exists and has no
    text form in this process, or the host could not resolve it; or one with
    an embedded NUL, which names no host file. Its message says so, without
    the scope. }
  EGocciaCapabilityScopeUnresolved = class(EGocciaCapabilityScopeError);

  { The host call CanonicalCapabilityPath asks for a path's real path
    (ResolveHostRealPath); CanonicalCapabilityPathWith takes a stand-in. }
  TGocciaHostRealPathResolver = function(const APath: string;
    out ARealPath: string): THostRealPathKind;

  TGocciaCapabilityScopes = array of string;

  { One capability's rules inside one layer. Implementation detail of
    TGocciaCapabilities; declared here only because the record field needs a
    type. Nothing outside this unit can reach an instance. }
  TGocciaCapabilityRule = record
    AllowAll: Boolean;
    DenyAll: Boolean;
    AllowScopes: TGocciaCapabilityScopes;
    DenyScopes: TGocciaCapabilityScopes;
  end;

  TGocciaCapabilityLayer = record
    Rules: array[TGocciaCapability] of TGocciaCapabilityRule;
  end;

  TGocciaCapabilityLayers = array of TGocciaCapabilityLayer;

  TGocciaNetHostVerdict = (nhvAllowed, nhvDenied, nhvNotAllowed,
    nhvPrivateNotNamed);

  TGocciaCapabilities = record
  private
    FLayers: TGocciaCapabilityLayers;
    function CopyWithScope(const ACapability: TGocciaCapability;
      const AScope: string; const AAllow: Boolean): TGocciaCapabilities;
  public
    { Grants nothing. The default for an engine created without a set. }
    class function None: TGocciaCapabilities; static;
    { Grants every capability, including private network ranges. Intended for
      tests and fully trusted hosts. }
    class function Unrestricted: TGocciaCapabilities; static;

    { Returns a copy with AScope allowed (or denied) for ACapability in the
      innermost layer. An empty scope means every scope of that capability.
      Raises EGocciaCapabilityScopeError for a malformed or relative scope,
      and EGocciaCapabilityScopeUnresolved for a read or ffi scope whose
      real path is unknown (CanonicalCapabilityPath gives '') or that has
      an embedded NUL. }
    function Allow(const ACapability: TGocciaCapability;
      const AScope: string = ''): TGocciaCapabilities;
    function Deny(const ACapability: TGocciaCapability;
      const AScope: string = ''): TGocciaCapabilities;

    { Returns a copy with AChild's layers appended. The result never allows a
      request this set denies. A child with no layers narrows to nothing. }
    function Narrow(const AChild: TGocciaCapabilities): TGocciaCapabilities;

    { True when some request of this capability could be allowed: every layer
      allows at least one scope and none denies the capability outright. }
    function Grants(const ACapability: TGocciaCapability): Boolean;

    { True when every layer allows the capability unscoped and no layer denies
      any scope of it. The only answer for a request that no scope can
      describe, such as a library name the platform loader searches for. }
    function AllowsUnscoped(const ACapability: TGocciaCapability): Boolean;

    { True when some layer denies the capability outright (an unscoped deny).
      For read this also removes the module-graph exemption. }
    function DeniesAll(const ACapability: TGocciaCapability): Boolean;

    { True when some layer denies the capability outright or has a deny
      scope for it: whether any deny could apply, for host-side advice. }
    function HasDeny(const ACapability: TGocciaCapability): Boolean;

    { read/ffi: true when some layer denies APath, outright or through a deny
      scope covering it. Deny wins over grants and exemptions alike. }
    function DeniesPath(const ACapability: TGocciaCapability;
      const APath: string): Boolean;
    { read/ffi: match a path the caller already canonicalized. }
    function DeniesCanonicalPath(const ACapability: TGocciaCapability;
      const APath: string): Boolean;

    { Generic request query. read/ffi take a path, net takes `host`,
      `host:port`, or `[v6]:port`, import takes `node_modules` or a provider
      package, `github:<owner>/<repo>`. }
    function Allows(const ACapability: TGocciaCapability;
      const ARequest: string): Boolean;

    { read/ffi: APath is canonicalized (symlinks resolved) before matching. }
    function AllowsPath(const ACapability: TGocciaCapability;
      const APath: string): Boolean;

    { read/ffi: APath is already canonical — for example the path the kernel
      reports for a file descriptor already opened — and is matched as
      written, without touching the filesystem again. }
    function AllowsCanonicalPath(const ACapability: TGocciaCapability;
      const APath: string): Boolean;

    { net, before name resolution. An IP-literal host is judged as the
      destination address it names. A host name allowed only through the
      `private` scope passes provisionally: `private` grants private
      destinations, and whether the name is one is known only once it
      resolves (see AllowsNetAddress). }
    function AllowsNetHost(const AHost: string; const APort: Integer;
      const AMethod: string = ''): Boolean;

    { net, after name resolution: the request's host and port with the address
      the host resolved to. Private, loopback, and link-local addresses are
      allowed only when every layer names them, through the `private` scope or
      an explicit IP/CIDR scope that covers the address; a host allow alone,
      even an unscoped one, does not. A public address needs a host allow. A
      deny of `private` or of a covering IP/CIDR refuses the address whatever
      allows it. }
    { The verdict AllowsNetHost is based on: allowed, denied by a deny rule,
      a private address nothing names, or not allowed by any rule. }
    function NetHostVerdict(const AHost: string;
      const APort: Integer;
      const AMethod: string = ''): TGocciaNetHostVerdict;

    { When a net deny refuses AHost:APort, True with the deny scope that
      matched it ('' for an unscoped deny), for host-side reports. }
    function NetDenyScope(const AHost: string; const APort: Integer;
      out AScope: string; const AMethod: string = ''): Boolean;

    { Why AllowsNetHost refuses AHost:APort, for audit reasons; empty when it
      allows it. Host-side text: never shown to the guest. }
    function ExplainNetHostDenial(const AHost: string;
      const APort: Integer; const AMethod: string = ''): string;

    function AllowsNetAddress(const AHost: string; const APort: Integer;
      const AAddress: string; const AMethod: string = ''): Boolean;

    { net, for a destination whose resolved address nothing will check (a
      host that performs the request itself and cannot report it): as
      AllowsNetHost, except that a host name only the `private` scope allows
      is refused, since nothing confirms it resolves to a private address. }
    function AllowsNetHostUnresolved(const AHost: string;
      const APort: Integer; const AMethod: string = ''): Boolean;

    { import: whether a bare specifier imported from AImportingDirectory may be
      resolved against node_modules, and the highest directory the ancestor
      walk may reach (empty = unbounded). }
    function NodeModulesCeiling(const AImportingDirectory: string;
      out ACeiling: string): Boolean;

    { import: true when node_modules resolution for AImportingDirectory is
      denied outright, as opposed to merely never granted. }
    function DeniesNodeModules(const AImportingDirectory: string): Boolean;

    { import: whether the provider package AOwner/ARepository of AProvider
      (`github`) may be imported. An import scope `github` covers every
      package of the provider, `github:<owner>` every repository of that
      owner, and `github:<owner>/<repo>` that repository. Names compare
      case-insensitively, as GitHub's do. }
    function AllowsProviderPackage(const AProvider, AOwner,
      ARepository: string): Boolean;

    { When an import deny refuses the provider package, True with the deny
      scope that matched it ('' for an unscoped deny), for host-side
      reports. }
    function ProviderPackageDenyScope(const AProvider, AOwner,
      ARepository: string; out AScope: string): Boolean;

    function LayerCount: Integer;
    function ToJSON: string;
    (* The net rules alone as JSON, an array of one object per layer with
      the fields allowAll, allow, denyAll and deny, each scope lower case,
      a host name in its ASCII form, and a port, a CIDR prefix and an
      address in their plain forms (a port and a prefix in decimal). *)
    function NetRulesJSON: string;
  end;

const
  NET_PRIVATE_SCOPE = 'private';
  IMPORT_NODE_MODULES_SCOPE = 'node_modules';
  { The one import provider (ADR 0122). Its scopes are `github`,
    `github:<owner>`, and `github:<owner>/<repo>`. }
  IMPORT_PROVIDER_GITHUB = 'github';

function CapabilityName(const ACapability: TGocciaCapability): string;
function NormalizeNetScopeText(const AScope: string): string;
{ Whether fetch() takes AMethod: one a net scope can name, in any case, but
  PATCH in upper case alone (WHATWG Fetch, normalize a method). }
function IsFetchMethod(const AMethod: string): Boolean;
function TryParseCapabilityName(const AName: string;
  out ACapability: TGocciaCapability): Boolean;

{ Absolute, symlink-resolved spelling of APath without a trailing separator.
  The deepest existing ancestor is canonicalized and the rest appended, so a
  path that does not exist yet still compares against canonical scopes.

  The walk steps up only past a path the host reports missing. It stops at
  the first one that exists, and when that one's real path is unknown
  (HostRealPathIsUnknown, of ResolveHostRealPath's answer) the result is '':
  the host would open what the link names, so neither the path's spelling
  nor any ancestor describes it. '' is also the answer for an empty APath.
  A path with an embedded NUL (HostPathHasNul) is judged by the text before
  the NUL, on every build: that is the file a host call reading the name
  would reach, so a scope covering that file covers the path, and every host
  call then refuses the path itself.
  Every capability check reads '' as a refusal (AllowsCanonicalPath,
  DeniesCanonicalPath), and a scope that gives it is refused
  (EGocciaCapabilityScopeUnresolved). On a build with no canonicalization
  (hrpUnavailable) the lexical spelling is the answer. }
function CanonicalCapabilityPath(const APath: string): string;
{ CanonicalCapabilityPath with AResolve asked in place of the host. }
function CanonicalCapabilityPathWith(const APath: string;
  const AResolve: TGocciaHostRealPathResolver): string;

{ True when APath equals AScope or lives beneath it. Both must already be
  canonical. /a/b does not contain /a/bc. }
function IsPathWithinScope(const APath, AScope: string): Boolean;

implementation

uses
  HTTPClient.NetworkAddress,

  Goccia.JSON.Utils,
  Goccia.Packages.Address,
  Goccia.URL.Parser;

const
  { Port argument that matches a scope whatever port it names. }
  NET_ANY_PORT = -1;

type
  { in the order a scope's method list is written back in }
  TGocciaNetMethod = (gnmGet, gnmHead, gnmPost, gnmPut, gnmPatch, gnmDelete);
  TGocciaNetMethods = set of TGocciaNetMethod;

  TGocciaNetScopeKind = (nskPrivate, nskHost, nskWildcard, nskAddress,
    nskCIDR);

  TGocciaNetScope = record
    Kind: TGocciaNetScopeKind;
    Methods: TGocciaNetMethods;
    Host: string;
    Address: TNetworkAddress;
    PrefixLength: Integer;
    Port: Integer;
  end;

  TGocciaImportScopeKind = (iskNodeModules, iskProvider);

  TGocciaImportScope = record
    Kind: TGocciaImportScopeKind;
    Ceiling: string;
    Provider: string;
    { Empty for a scope covering every owner, or every repository. }
    Owner: string;
    Repository: string;
  end;

const
  CAPABILITY_NAMES: array[TGocciaCapability] of string = (
    'read', 'net', 'ffi', 'import');
  NODE_MODULES_CEILING_SEPARATOR = '=';
  UNRESOLVED_SCOPE_REASON = 'its real path ' +
    HOST_REAL_PATH_UNKNOWN_CLAUSE + ', so no request can be compared with it';
  MAX_PORT = 65535;

function CapabilityName(const ACapability: TGocciaCapability): string;
begin
  Result := CAPABILITY_NAMES[ACapability];
end;

function TryParseCapabilityName(const AName: string;
  out ACapability: TGocciaCapability): Boolean;
var
  Capability: TGocciaCapability;
begin
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
    if SameText(AName, CAPABILITY_NAMES[Capability]) then
    begin
      ACapability := Capability;
      Exit(True);
    end;
  ACapability := gcRead;
  Result := False;
end;

{ ── paths ─────────────────────────────────────────────────────── }

function SamePathText(const A, B: string): Boolean;
begin
  {$IFDEF MSWINDOWS}
  Result := SameText(A, B);
  {$ELSE}
  Result := A = B;
  {$ENDIF}
end;

function IsRootPath(const APath: string): Boolean;
begin
  Result := (APath <> '') and (ExtractFileDir(APath) = APath);
end;

function StripTrailingDelimiter(const APath: string): string;
begin
  Result := APath;
  while (Length(Result) > 1) and (Result[Length(Result)] = PathDelim) and
    not IsRootPath(Result) do
    Delete(Result, Length(Result), 1);
end;

function CanonicalCapabilityPathWith(const APath: string;
  const AResolve: TGocciaHostRealPathResolver): string;
var
  Expanded, Parent, Canonical, Suffix: string;
  Kind: THostRealPathKind;
begin
  Result := '';
  if HostPathHasNul(APath) then
    Exit(CanonicalCapabilityPathWith(Copy(APath, 1, Pos(#0, APath) - 1),
      AResolve));
  if APath = '' then
    Exit;
  Expanded := StripTrailingDelimiter(ExpandHostFileName(APath));
  Suffix := '';
  Parent := Expanded;
  while Parent <> '' do
  begin
    Kind := AResolve(Parent, Canonical);
    { It exists, or may: the host would follow its links to a place this
      spelling does not name, and no ancestor names it either. }
    if HostRealPathIsUnknown(Kind) then
      Exit('');
    { The Lakon lane: no ancestor resolves either. }
    if Kind = hrpUnavailable then
      Exit(Expanded);
    if Kind = hrpResolved then
    begin
      Canonical := StripTrailingDelimiter(Canonical);
      if Suffix = '' then
        Exit(Canonical);
      if Canonical[Length(Canonical)] = PathDelim then
        Exit(Canonical + Suffix);
      Exit(Canonical + PathDelim + Suffix);
    end;
    { Missing: the next ancestor up is asked. }
    if IsRootPath(Parent) then
      Break;
    if Suffix = '' then
      Suffix := ExtractFileName(Parent)
    else
      Suffix := ExtractFileName(Parent) + PathDelim + Suffix;
    Canonical := ExtractFileDir(Parent);
    if (Canonical = '') or SamePathText(Canonical, Parent) then
      Break;
    Parent := Canonical;
  end;
  { Not even the root resolved: the lexical spelling is the best answer
    available. }
  Result := Expanded;
end;

function CanonicalCapabilityPath(const APath: string): string;
begin
  Result := CanonicalCapabilityPathWith(APath, @ResolveHostRealPath);
end;

function IsPathWithinScope(const APath, AScope: string): Boolean;
var
  Prefix: string;
begin
  if (APath = '') or (AScope = '') then
    Exit(False);
  if SamePathText(APath, AScope) then
    Exit(True);
  if AScope[Length(AScope)] = PathDelim then
    Prefix := AScope
  else
    Prefix := AScope + PathDelim;
  Result := (Length(APath) > Length(Prefix)) and
    SamePathText(Copy(APath, 1, Length(Prefix)), Prefix);
end;

function NormalizePathScope(const ACapability: TGocciaCapability;
  const AScope: string): string;
begin
  if not IsAbsoluteHostPath(AScope) then
    raise EGocciaCapabilityScopeError.CreateFmt(
      '%s scope must be an absolute path: %s',
      [CapabilityName(ACapability), AScope]);
  Result := CanonicalCapabilityPath(AScope);
  { A deny scope that matched nothing would be silently void, and an allow
    scope spelled where the host follows a link elsewhere would grant the
    link's target; neither is taken. }
  if Result = '' then
    raise EGocciaCapabilityScopeUnresolved.Create(UNRESOLVED_SCOPE_REASON);
end;

{ ── net scopes ────────────────────────────────────────────────── }

function IsValidHostName(const AHost: string): Boolean;
var
  I: Integer;
begin
  if (AHost = '') or (AHost[1] = '.') or (AHost[Length(AHost)] = '.') then
    Exit(False);
  for I := 1 to Length(AHost) do
    case AHost[I] of
      'a'..'z', '0'..'9', '-', '.', '_':
        ;
    else
      Exit(False);
    end;
  Result := Pos('..', AHost) = 0;
end;

{ Whether AHost is a name, not an IP address or text the URL Standard's host
  parser never takes for a name: one that ends in a number is an address or a
  mistake, such as 010.0.0.1, which parsers read as 8.0.0.1 or 10.0.0.1. As a
  name it would match no request, so a deny of it would deny nothing. }
function IsNetHostName(const AHost: string): Boolean;
begin
  Result := IsValidHostName(AHost) and not EndsInANumber(AHost);
end;

{ A net scope's host name with a non-ASCII code point is read in the ASCII
  form the URL Standard's host parser gives it (UTS #46 ToASCII), the form
  fetch() sends (ADR 0221), so bücher.example and xn--bcher-kva.example name
  the same host. False when the host parser refuses the name; an ASCII name
  comes back as it is. }
function TryHostNameToASCII(const AHost: string; out AResult: string): Boolean;
var
  I: Integer;
begin
  AResult := AHost;
  for I := 1 to Length(AHost) do
    if Ord(AHost[I]) > 127 then
      Exit(TryURLDomainToASCII(AHost, AResult));
  Result := True;
end;

function TryParsePort(const AText: string; out APort: Integer): Boolean;
begin
  Result := TryStrToInt(AText, APort) and (APort >= 1) and
    (APort <= MAX_PORT) and (Pos('+', AText) = 0) and (Pos('-', AText) = 0);
end;

{ A fully qualified name's trailing dot names the same host, so one is
  dropped before matching; otherwise `host.` would slip past a deny on
  `host`. }
function StripTrailingDot(const AHost: string): string;
begin
  Result := AHost;
  if (Length(Result) > 1) and (Result[Length(Result)] = '.') then
    Delete(Result, Length(Result), 1);
end;

const
  NET_METHOD_NAMES: array[TGocciaNetMethod] of string =
    ('GET', 'HEAD', 'POST', 'PUT', 'PATCH', 'DELETE');
  ALL_NET_METHODS = [Low(TGocciaNetMethod)..High(TGocciaNetMethod)];

function TryParseNetMethod(const AText: string;
  out AMethod: TGocciaNetMethod): Boolean;
var
  Upper: string;
  Method: TGocciaNetMethod;
begin
  Upper := UpperCase(AText);
  for Method := Low(TGocciaNetMethod) to High(TGocciaNetMethod) do
    if Upper = NET_METHOD_NAMES[Method] then
    begin
      AMethod := Method;
      Exit(True);
    end;
  Result := False;
end;

function IsFetchMethod(const AMethod: string): Boolean;
var
  Method: TGocciaNetMethod;
begin
  Result := TryParseNetMethod(AMethod, Method) and
    ((Method <> gnmPatch) or (AMethod = NET_METHOD_NAMES[gnmPatch]));
end;

function TryParseNetMethodList(const AText: string;
  out AMethods: TGocciaNetMethods): Boolean;
var
  StartPos, SepPos: Integer;
  Token: string;
  Method: TGocciaNetMethod;
begin
  Result := False;
  AMethods := [];
  if AText = '' then
    Exit;
  StartPos := 1;
  while StartPos <= Length(AText) do
  begin
    SepPos := Pos('+', Copy(AText, StartPos, MaxInt));
    if SepPos > 0 then
    begin
      Token := Copy(AText, StartPos, SepPos - 1);
      StartPos := StartPos + SepPos;
      if StartPos > Length(AText) then
        Exit;
    end
    else
    begin
      Token := Copy(AText, StartPos, MaxInt);
      StartPos := Length(AText) + 1;
    end;
    if (Token = '') or not TryParseNetMethod(Token, Method) or
       (Method in AMethods) then
      Exit;
    Include(AMethods, Method);
  end;
  Result := AMethods <> [];
end;

function FormatNetMethods(const AMethods: TGocciaNetMethods): string;
var
  Method: TGocciaNetMethod;
begin
  Result := '';
  for Method := Low(TGocciaNetMethod) to High(TGocciaNetMethod) do
    if Method in AMethods then
    begin
      if Result <> '' then
        Result := Result + '+';
      Result := Result + NET_METHOD_NAMES[Method];
    end;
end;

function NormalizeNetScopeText(const AScope: string): string;
var
  Trimmed: string;
  SpacePos: Integer;
  Methods: TGocciaNetMethods;
begin
  Trimmed := Trim(AScope);
  SpacePos := Pos(' ', Trimmed);
  if (SpacePos > 0) and
     TryParseNetMethodList(Copy(Trimmed, 1, SpacePos - 1), Methods) then
    Result := FormatNetMethods(Methods) + ' ' +
      LowerCase(TrimLeft(Copy(Trimmed, SpacePos + 1, MaxInt)))
  else
    Result := LowerCase(Trimmed);
end;

function NetScopeMatchesMethod(const ANetScope: TGocciaNetScope;
  const AMethod: string): Boolean;
var
  Method: TGocciaNetMethod;
begin
  if (ANetScope.Methods = []) or (AMethod = '') then
    Exit(True);
  Result := TryParseNetMethod(AMethod, Method) and (Method in ANetScope.Methods);
end;

function NetDenyMethodMatches(const ANetScope: TGocciaNetScope;
  const AMethod: string): Boolean;
var
  Method: TGocciaNetMethod;
begin
  if ANetScope.Methods = [] then
    Exit(True);
  if AMethod = '' then
    Exit(ANetScope.Methods = ALL_NET_METHODS);
  Result := TryParseNetMethod(AMethod, Method) and (Method in ANetScope.Methods);
end;

{ AASCIIText: the scope as written, lower case, with a host name in Unicode
  in its ASCII form (ADR 0221): what a stored scope keeps, so matching it
  never runs UTS #46 again. An optional leading method list (`GET+HEAD host`)
  stays uppercase in TGocciaNetMethod's order. }
function TryParseNetScope(const AScope: string;
  out ANetScope: TGocciaNetScope; out AASCIIText: string): Boolean; overload;
var
  RawText, MethodPrefix, Text, HostPart, PortPart, ASCIIHost: string;
  SpacePos, CloseBracket, ColonPos, ColonCount, I: Integer;
  Wildcard: Boolean;
begin
  Result := False;
  ANetScope := Default(TGocciaNetScope);
  MethodPrefix := '';
  RawText := Trim(AScope);
  AASCIIText := LowerCase(RawText);
  if RawText = '' then
    Exit;
  SpacePos := Pos(' ', RawText);
  if SpacePos > 0 then
  begin
    if not TryParseNetMethodList(Copy(RawText, 1, SpacePos - 1),
       ANetScope.Methods) then
      Exit;
    MethodPrefix := FormatNetMethods(ANetScope.Methods) + ' ';
    Text := LowerCase(TrimLeft(Copy(RawText, SpacePos + 1, MaxInt)));
    if Text = '' then
      Exit;
  end
  else
    Text := LowerCase(RawText);
  AASCIIText := MethodPrefix + Text;

  if Text = NET_PRIVATE_SCOPE then
  begin
    ANetScope.Kind := nskPrivate;
    Exit(True);
  end;

  if Pos('/', Text) > 0 then
  begin
    ANetScope.Kind := nskCIDR;
    Exit(TryParseCIDR(Text, ANetScope.Address, ANetScope.PrefixLength));
  end;

  HostPart := Text;
  PortPart := '';
  if Text[1] = '[' then
  begin
    CloseBracket := Pos(']', Text);
    if CloseBracket < 3 then
      Exit;
    HostPart := Copy(Text, 2, CloseBracket - 2);
    if CloseBracket < Length(Text) then
    begin
      if Text[CloseBracket + 1] <> ':' then
        Exit;
      PortPart := Copy(Text, CloseBracket + 2, MaxInt);
      if PortPart = '' then
        Exit;
    end;
  end
  else
  begin
    ColonCount := 0;
    for I := 1 to Length(Text) do
      if Text[I] = ':' then
        Inc(ColonCount);
    if ColonCount = 1 then
    begin
      ColonPos := Pos(':', Text);
      HostPart := Copy(Text, 1, ColonPos - 1);
      PortPart := Copy(Text, ColonPos + 1, MaxInt);
      if PortPart = '' then
        Exit;
    end;
  end;

  if PortPart <> '' then
  begin
    if not TryParsePort(PortPart, ANetScope.Port) then
      Exit;
  end;

  { The scope's syntax (private, a CIDR's '/', a port's ':' and a wildcard's
    leading "*.") is read on the text as written. Only then is a host name in
    Unicode, an IP literal in full-width digits included, read in its ToASCII
    form (ADR 0221); a '*', ':' or '/' that only mapping makes is refused
    below as a character no host name has. }
  Wildcard := Copy(HostPart, 1, 2) = '*.';
  if Wildcard then
    Delete(HostPart, 1, 2);
  if not TryHostNameToASCII(HostPart, ASCIIHost) then
    Exit;
  if ASCIIHost <> HostPart then
  begin
    { "private" spelled in full-width letters is not the private grant, and
      no host is named that }
    if StripTrailingDot(ASCIIHost) = NET_PRIVATE_SCOPE then
      Exit;
    AASCIIText := ASCIIHost;
    if Wildcard then
      AASCIIText := '*.' + AASCIIText;
    if PortPart <> '' then
      AASCIIText := AASCIIText + ':' + PortPart;
    AASCIIText := MethodPrefix + AASCIIText;
  end;
  HostPart := ASCIIHost;

  { One trailing dot is dropped for an IP literal as for a name, matching
    NormalizeRequestHost on the request side. }
  if not Wildcard and TryParseIPAddress(StripTrailingDot(HostPart),
     ANetScope.Address) then
  begin
    ANetScope.Kind := nskAddress;
    Exit(True);
  end;

  if Pos(':', HostPart) > 0 then
    Exit;

  HostPart := StripTrailingDot(HostPart);
  if Wildcard then
  begin
    ANetScope.Kind := nskWildcard;
    ANetScope.Host := HostPart;
    Exit(IsNetHostName(ANetScope.Host));
  end;

  ANetScope.Kind := nskHost;
  ANetScope.Host := HostPart;
  Result := IsNetHostName(HostPart);
end;

function TryParseNetScope(const AScope: string;
  out ANetScope: TGocciaNetScope): Boolean; overload;
var
  ASCIIText: string;
begin
  Result := TryParseNetScope(AScope, ANetScope, ASCIIText);
end;

{ The scope as it is stored: its host name in its ASCII form, so matching
  it, which can run on the engine's thread during a fetch() check, never runs
  UTS #46, whose work polls the run's limits (ADR 0221). }
function NormalizeNetScope(const AScope: string): string;
var
  NetScope: TGocciaNetScope;
begin
  if not TryParseNetScope(AScope, NetScope, Result) then
    raise EGocciaCapabilityScopeError.CreateFmt(
      'net scope is not a host, host:port, *.domain, IP, CIDR, or private: %s',
      [AScope]);
end;

{ A request's host is matched as given: fetch() gives a non-ASCII one its
  ASCII form before it asks (ADR 0221), and one ToASCII refuses keeps its
  spelling, which the client refuses before any lookup. }
function NormalizeRequestHost(const AHost: string): string;
begin
  Result := LowerCase(Trim(AHost));
  if (Length(Result) >= 2) and (Result[1] = '[') and
     (Result[Length(Result)] = ']') then
    Result := Copy(Result, 2, Length(Result) - 2);
  Result := StripTrailingDot(Result);
end;

function ScopeCoversExactAddress(const ANetScope: TGocciaNetScope;
  const AAddress: TNetworkAddress): Boolean;
begin
  case ANetScope.Kind of
    nskAddress:
      Result := AddressesEqual(AAddress, ANetScope.Address);
    nskCIDR:
      Result := IsAddressInNetwork(AAddress, ANetScope.Address,
        ANetScope.PrefixLength);
  else
    Result := False;
  end;
end;

{ The IPv4 address in the last four bytes of an IPv4-compatible address
  (::/96, deprecated by RFC 4291), which IsPrivateIPAddress judges it by. ::
  and ::1 are addresses of their own. }
function TryGetCompatibleIPv4(const AAddress: TNetworkAddress;
  out AIPv4: TNetworkAddress): Boolean;
var
  I: Integer;
begin
  AIPv4 := Default(TNetworkAddress);
  if AAddress.Family <> nafIPv6 then
    Exit(False);
  for I := 0 to 11 do
    if AAddress.Bytes[I] <> 0 then
      Exit(False);
  if (AAddress.Bytes[12] = 0) and (AAddress.Bytes[13] = 0) and
     (AAddress.Bytes[14] = 0) and (AAddress.Bytes[15] <= 1) then
    Exit(False);
  AIPv4.Family := nafIPv4;
  for I := 0 to 3 do
    AIPv4.Bytes[I] := AAddress.Bytes[12 + I];
  Result := True;
end;

{ An IP or CIDR scope covers an address. With AForDeny it also covers the
  IPv4 host a NAT64 (64:ff9b::/96), 6to4 (2002::/16) or IPv4-compatible (::/96)
  address stands for, so a deny covers those spellings too. An allow does not
  extend that way: a 6to4 prefix names a relay site, not the IPv4 host, and
  NAT64 follows the same rule so both translations behave alike. }
function NetScopeCoversAddress(const ANetScope: TGocciaNetScope;
  const AAddress: TNetworkAddress; const AForDeny: Boolean): Boolean;
var
  Translated: TNetworkAddress;
begin
  Result := ScopeCoversExactAddress(ANetScope, AAddress) or
    (AForDeny and (TryGetTranslatedIPv4(AAddress, Translated) or
     TryGetCompatibleIPv4(AAddress, Translated)) and
     ScopeCoversExactAddress(ANetScope, Translated));
end;

{ Whether a non-private scope names this destination. APort of zero means the
  request did not state one, which only an unported scope can match. }
function NetScopeMatchesHost(const ANetScope: TGocciaNetScope;
  const AHost: string; const AHostIsAddress: Boolean;
  const AHostAddress: TNetworkAddress; const APort: Integer;
  const AForDeny: Boolean): Boolean;
var
  Suffix: string;
begin
  if (ANetScope.Port <> 0) and (APort <> NET_ANY_PORT) and
     (ANetScope.Port <> APort) then
    Exit(False);
  case ANetScope.Kind of
    nskHost:
      Result := (not AHostIsAddress) and (AHost = ANetScope.Host);
    nskWildcard:
      begin
        Suffix := '.' + ANetScope.Host;
        Result := (not AHostIsAddress) and (Length(AHost) > Length(Suffix)) and
          (Copy(AHost, Length(AHost) - Length(Suffix) + 1, MaxInt) = Suffix);
      end;
    nskAddress, nskCIDR:
      Result := AHostIsAddress and
        NetScopeCoversAddress(ANetScope, AHostAddress, AForDeny);
  else
    Result := False;
  end;
end;

{ ── import scopes ─────────────────────────────────────────────── }

{ `github`, `github:<owner>`, or `github:<owner>/<repo>`, lowercased. Any
  other provider, and any malformed owner or repository, is refused: a scope
  naming a provider nothing implements could only ever be a mistake. }
function TryParseProviderScope(const AText: string;
  out AImportScope: TGocciaImportScope): Boolean;
var
  Rest: string;
  SlashIndex: Integer;
begin
  Result := False;
  AImportScope.Kind := iskProvider;
  AImportScope.Provider := IMPORT_PROVIDER_GITHUB;
  if AText = IMPORT_PROVIDER_GITHUB then
    Exit(True);
  if Copy(AText, 1, Length(GITHUB_PROVIDER_PREFIX)) <>
     GITHUB_PROVIDER_PREFIX then
    Exit;
  Rest := Copy(AText, Length(GITHUB_PROVIDER_PREFIX) + 1, MaxInt);
  SlashIndex := Pos('/', Rest);
  if SlashIndex = 0 then
  begin
    AImportScope.Owner := Rest;
    Exit(IsSafeGitHubOwner(Rest));
  end;
  AImportScope.Owner := Copy(Rest, 1, SlashIndex - 1);
  AImportScope.Repository := Copy(Rest, SlashIndex + 1, MaxInt);
  Result := IsSafeGitHubOwner(AImportScope.Owner) and
    IsSafeGitHubRepository(AImportScope.Repository);
end;

function TryParseImportScope(const AScope: string;
  out AImportScope: TGocciaImportScope): Boolean;
var
  Text, Prefix: string;
begin
  AImportScope := Default(TGocciaImportScope);
  Text := Trim(AScope);
  Result := False;
  if Text = '' then
    Exit;
  if SameText(Text, IMPORT_NODE_MODULES_SCOPE) then
  begin
    AImportScope.Kind := iskNodeModules;
    Exit(True);
  end;
  Prefix := IMPORT_NODE_MODULES_SCOPE + NODE_MODULES_CEILING_SEPARATOR;
  if SameText(Copy(Text, 1, Length(Prefix)), Prefix) then
  begin
    AImportScope.Kind := iskNodeModules;
    AImportScope.Ceiling := Copy(Text, Length(Prefix) + 1, MaxInt);
    Exit(AImportScope.Ceiling <> '');
  end;
  Result := TryParseProviderScope(LowerCase(Text), AImportScope);
end;

function ProviderScopeText(const AImportScope: TGocciaImportScope): string;
begin
  Result := AImportScope.Provider;
  if AImportScope.Owner = '' then
    Exit;
  Result := Result + ':' + AImportScope.Owner;
  if AImportScope.Repository <> '' then
    Result := Result + '/' + AImportScope.Repository;
end;

{ Whether a provider scope covers the package AOwner/ARepository of
  AProvider, all three already lowercased. }
function ProviderScopeCovers(const AImportScope: TGocciaImportScope;
  const AProvider, AOwner, ARepository: string): Boolean;
begin
  Result := (AImportScope.Kind = iskProvider) and
    (AImportScope.Provider = AProvider) and
    ((AImportScope.Owner = '') or ((AImportScope.Owner = AOwner) and
     ((AImportScope.Repository = '') or
      (AImportScope.Repository = ARepository))));
end;

{ node_modules ceilings stay *expanded* rather than canonical: the ancestor
  walk in Goccia.Modules.NodeResolution compares expanded spellings, and a
  ceiling reached through a symlink fails closed (ADR 0111). }
function NormalizeImportScope(const AScope: string): string;
var
  ImportScope: TGocciaImportScope;
begin
  if not TryParseImportScope(AScope, ImportScope) then
    raise EGocciaCapabilityScopeError.CreateFmt(
      'import scope is not node_modules, node_modules=<dir>, github, ' +
      'github:<owner>, or github:<owner>/<repo>: %s', [AScope]);
  case ImportScope.Kind of
    iskNodeModules:
      begin
        if ImportScope.Ceiling = '' then
          Exit(IMPORT_NODE_MODULES_SCOPE);
        if not IsAbsoluteHostPath(ImportScope.Ceiling) then
          raise EGocciaCapabilityScopeError.CreateFmt(
            'import node_modules ceiling must be an absolute path: %s',
            [ImportScope.Ceiling]);
        Result := IMPORT_NODE_MODULES_SCOPE + NODE_MODULES_CEILING_SEPARATOR +
          StripTrailingDelimiter(ExpandHostFileName(ImportScope.Ceiling));
      end;
  else
    Result := ProviderScopeText(ImportScope);
  end;
end;

{ ── rule copying ──────────────────────────────────────────────── }

function CopyScopes(const AScopes: TGocciaCapabilityScopes):
  TGocciaCapabilityScopes;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(AScopes));
  for I := 0 to High(AScopes) do
    Result[I] := AScopes[I];
end;

function CopyLayer(const ALayer: TGocciaCapabilityLayer):
  TGocciaCapabilityLayer;
var
  Capability: TGocciaCapability;
begin
  Result := Default(TGocciaCapabilityLayer);
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    Result.Rules[Capability].AllowAll := ALayer.Rules[Capability].AllowAll;
    Result.Rules[Capability].DenyAll := ALayer.Rules[Capability].DenyAll;
    Result.Rules[Capability].AllowScopes :=
      CopyScopes(ALayer.Rules[Capability].AllowScopes);
    Result.Rules[Capability].DenyScopes :=
      CopyScopes(ALayer.Rules[Capability].DenyScopes);
  end;
end;

function EmptyLayer: TGocciaCapabilityLayer;
var
  Capability: TGocciaCapability;
begin
  Result := Default(TGocciaCapabilityLayer);
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    Result.Rules[Capability].AllowAll := False;
    Result.Rules[Capability].DenyAll := False;
    SetLength(Result.Rules[Capability].AllowScopes, 0);
    SetLength(Result.Rules[Capability].DenyScopes, 0);
  end;
end;

function CopyLayers(const ALayers: TGocciaCapabilityLayers):
  TGocciaCapabilityLayers;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(ALayers));
  for I := 0 to High(ALayers) do
    Result[I] := CopyLayer(ALayers[I]);
end;

procedure AppendScope(var AScopes: TGocciaCapabilityScopes;
  const AScope: string);
var
  I: Integer;
begin
  for I := 0 to High(AScopes) do
    if AScopes[I] = AScope then
      Exit;
  SetLength(AScopes, Length(AScopes) + 1);
  AScopes[High(AScopes)] := AScope;
end;

{ ── TGocciaCapabilities ───────────────────────────────────────── }

class function TGocciaCapabilities.None: TGocciaCapabilities;
begin
  Result := Default(TGocciaCapabilities);
  SetLength(Result.FLayers, 1);
  Result.FLayers[0] := EmptyLayer;
end;

class function TGocciaCapabilities.Unrestricted: TGocciaCapabilities;
var
  Capability: TGocciaCapability;
begin
  Result := None;
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
    Result.FLayers[0].Rules[Capability].AllowAll := True;
  AppendScope(Result.FLayers[0].Rules[gcNet].AllowScopes, NET_PRIVATE_SCOPE);
end;

function TGocciaCapabilities.CopyWithScope(
  const ACapability: TGocciaCapability; const AScope: string;
  const AAllow: Boolean): TGocciaCapabilities;
var
  Normalized: string;
  LayerIndex: Integer;
begin
  Normalized := '';
  { No host name holds a NUL or an unpaired surrogate, so such a scope would
    cover nothing, or what the text before the NUL or without the surrogate
    names; it is never taken (ADR 0296, ADR 0372). An import scope's
    node_modules ceiling is a path too, and no provider name holds either.
    Checked before the emptiness test, which Trim would pass for a scope of
    NULs alone. }
  if (ACapability in [gcRead, gcFFI, gcImport]) and HostPathIsMalformed(AScope) then
    raise EGocciaCapabilityScopeUnresolved.Create(HOST_PATH_MALFORMED_REASON);
  if Trim(AScope) <> '' then
    case ACapability of
      gcRead, gcFFI:
        Normalized := NormalizePathScope(ACapability, AScope);
      gcNet:
        Normalized := NormalizeNetScope(AScope);
      gcImport:
        Normalized := NormalizeImportScope(AScope);
    end;

  Result.FLayers := CopyLayers(FLayers);
  if Length(Result.FLayers) = 0 then
  begin
    SetLength(Result.FLayers, 1);
    Result.FLayers[0] := EmptyLayer;
  end;
  LayerIndex := High(Result.FLayers);
  if Normalized = '' then
  begin
    if AAllow then
      Result.FLayers[LayerIndex].Rules[ACapability].AllowAll := True
    else
      Result.FLayers[LayerIndex].Rules[ACapability].DenyAll := True;
  end
  else if AAllow then
    AppendScope(Result.FLayers[LayerIndex].Rules[ACapability].AllowScopes,
      Normalized)
  else
    AppendScope(Result.FLayers[LayerIndex].Rules[ACapability].DenyScopes,
      Normalized);
end;

function TGocciaCapabilities.Allow(const ACapability: TGocciaCapability;
  const AScope: string): TGocciaCapabilities;
begin
  Result := CopyWithScope(ACapability, AScope, True);
end;

function TGocciaCapabilities.Deny(const ACapability: TGocciaCapability;
  const AScope: string): TGocciaCapabilities;
begin
  Result := CopyWithScope(ACapability, AScope, False);
end;

function TGocciaCapabilities.Narrow(
  const AChild: TGocciaCapabilities): TGocciaCapabilities;
var
  Base, I: Integer;
  ChildLayers: TGocciaCapabilityLayers;
begin
  if Length(AChild.FLayers) = 0 then
  begin
    SetLength(ChildLayers, 1);
    ChildLayers[0] := EmptyLayer;
  end
  else
    ChildLayers := CopyLayers(AChild.FLayers);

  Result.FLayers := CopyLayers(FLayers);
  if Length(Result.FLayers) = 0 then
  begin
    SetLength(Result.FLayers, 1);
    Result.FLayers[0] := EmptyLayer;
  end;
  Base := Length(Result.FLayers);
  SetLength(Result.FLayers, Base + Length(ChildLayers));
  for I := 0 to High(ChildLayers) do
    Result.FLayers[Base + I] := ChildLayers[I];
end;

function TGocciaCapabilities.LayerCount: Integer;
begin
  Result := Length(FLayers);
end;

function TGocciaCapabilities.Grants(
  const ACapability: TGocciaCapability): Boolean;
var
  I: Integer;
  Rule: TGocciaCapabilityRule;
begin
  if Length(FLayers) = 0 then
    Exit(False);
  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[ACapability];
    if Rule.DenyAll or ((not Rule.AllowAll) and
       (Length(Rule.AllowScopes) = 0)) then
      Exit(False);
  end;
  Result := True;
end;

function TGocciaCapabilities.AllowsUnscoped(
  const ACapability: TGocciaCapability): Boolean;
var
  I: Integer;
  Rule: TGocciaCapabilityRule;
begin
  if Length(FLayers) = 0 then
    Exit(False);
  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[ACapability];
    if (not Rule.AllowAll) or Rule.DenyAll or
       (Length(Rule.DenyScopes) > 0) then
      Exit(False);
  end;
  Result := True;
end;

function TGocciaCapabilities.HasDeny(
  const ACapability: TGocciaCapability): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(FLayers) do
    if FLayers[I].Rules[ACapability].DenyAll or
       (Length(FLayers[I].Rules[ACapability].DenyScopes) > 0) then
      Exit(True);
  Result := False;
end;

function TGocciaCapabilities.DeniesAll(
  const ACapability: TGocciaCapability): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(FLayers) do
    if FLayers[I].Rules[ACapability].DenyAll then
      Exit(True);
  Result := False;
end;

function CanonicalPathRequest(const ACapability: TGocciaCapability;
  const APath: string): string;
begin
  if not (ACapability in [gcRead, gcFFI]) then
    raise EGocciaCapabilityScopeError.CreateFmt(
      '%s is not a path capability', [CapabilityName(ACapability)]);
  Result := CanonicalCapabilityPath(APath);
end;

function LayersDenyCanonicalPath(const ALayers: TGocciaCapabilityLayers;
  const ACapability: TGocciaCapability; const APath: string): Boolean;
var
  I, J: Integer;
  Rule: TGocciaCapabilityRule;
begin
  for I := 0 to High(ALayers) do
  begin
    Rule := ALayers[I].Rules[ACapability];
    if Rule.DenyAll then
      Exit(True);
    for J := 0 to High(Rule.DenyScopes) do
      if IsPathWithinScope(APath, Rule.DenyScopes[J]) then
        Exit(True);
  end;
  Result := False;
end;

function TGocciaCapabilities.DeniesPath(
  const ACapability: TGocciaCapability; const APath: string): Boolean;
begin
  Result := DeniesCanonicalPath(ACapability, CanonicalPathRequest(ACapability, APath));
end;

function TGocciaCapabilities.DeniesCanonicalPath(
  const ACapability: TGocciaCapability; const APath: string): Boolean;
begin
  if not (ACapability in [gcRead, gcFFI]) then
    raise EGocciaCapabilityScopeError.CreateFmt(
      '%s is not a path capability', [CapabilityName(ACapability)]);
  Result := (APath = '') or LayersDenyCanonicalPath(FLayers, ACapability, APath);
end;

function TGocciaCapabilities.AllowsPath(
  const ACapability: TGocciaCapability; const APath: string): Boolean;
begin
  Result := AllowsCanonicalPath(ACapability,
    CanonicalPathRequest(ACapability, APath));
end;

function TGocciaCapabilities.AllowsCanonicalPath(
  const ACapability: TGocciaCapability; const APath: string): Boolean;
var
  I, J: Integer;
  Path: string;
  LayerAllows: Boolean;
  Rule: TGocciaCapabilityRule;
begin
  if not (ACapability in [gcRead, gcFFI]) then
    raise EGocciaCapabilityScopeError.CreateFmt(
      '%s is not a path capability', [CapabilityName(ACapability)]);
  Path := APath;
  if (Length(FLayers) = 0) or (Path = '') then
    Exit(False);
  if LayersDenyCanonicalPath(FLayers, ACapability, Path) then
    Exit(False);

  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[ACapability];
    LayerAllows := Rule.AllowAll;
    J := 0;
    while (not LayerAllows) and (J <= High(Rule.AllowScopes)) do
    begin
      LayerAllows := IsPathWithinScope(Path, Rule.AllowScopes[J]);
      Inc(J);
    end;
    if not LayerAllows then
      Exit(False);
  end;
  Result := True;
end;

type
  { One net request as the rules see it: the host the URL names and, once
    known, the address the connection would reach. An IP-literal host is its
    own address before any lookup. }
  TGocciaNetRequest = record
    Host: string;
    HostIsAddress: Boolean;
    HostAddress: TNetworkAddress;
    Port: Integer;
    Method: string;
    HasAddress: Boolean;
    Address: TNetworkAddress;
    AddressIsPrivate: Boolean;
  end;

function NetScopePortMatches(const ANetScope: TGocciaNetScope;
  const APort: Integer): Boolean;
begin
  Result := (ANetScope.Port = 0) or (APort = NET_ANY_PORT) or
    (ANetScope.Port = APort);
end;

{ A port-scoped deny covers its port, and any request whose port is not
  known (zero). }
function NetDenyPortMatches(const ANetScope: TGocciaNetScope;
  const APort: Integer): Boolean;
begin
  Result := (ANetScope.Port = 0) or (APort <= 0) or
    (APort = NET_ANY_PORT) or (ANetScope.Port = APort);
end;

function NetRuleDenies(const ARule: TGocciaCapabilityRule;
  const ARequest: TGocciaNetRequest): Boolean;
var
  I: Integer;
  NetScope: TGocciaNetScope;
begin
  if ARule.DenyAll then
    Exit(True);
  for I := 0 to High(ARule.DenyScopes) do
    if TryParseNetScope(ARule.DenyScopes[I], NetScope) and
       NetDenyMethodMatches(NetScope, ARequest.Method) then
    begin
      if NetScope.Kind = nskPrivate then
      begin
        if ARequest.HasAddress and ARequest.AddressIsPrivate then
          Exit(True);
      end
      else if NetScopeMatchesHost(NetScope, ARequest.Host,
        ARequest.HostIsAddress, ARequest.HostAddress, ARequest.Port,
        True) then
        Exit(True)
      else if ARequest.HasAddress and NetDenyPortMatches(NetScope,
        ARequest.Port) and NetScopeCoversAddress(NetScope,
        ARequest.Address, True) then
        Exit(True);
    end;
  Result := False;
end;

{ Whether one layer allows the request. A host allow (unscoped, host,
  wildcard, or an IP/CIDR matching an IP-literal host) reaches public
  destinations. `private` reaches private destinations on its own. A private
  destination reached through a host allow also needs `private` or an IP/CIDR
  scope covering the address to be named. Before resolution a host name that
  only `private` could allow passes provisionally. }
function NetRuleAllows(const ARule: TGocciaCapabilityRule;
  const ARequest: TGocciaNetRequest;
  const APrivateNeedsAddress: Boolean = False): Boolean;
var
  I: Integer;
  HostMatches, HasPrivate, NamesAddress: Boolean;
  NetScope: TGocciaNetScope;
begin
  HostMatches := ARule.AllowAll;
  HasPrivate := False;
  NamesAddress := False;
  for I := 0 to High(ARule.AllowScopes) do
    if TryParseNetScope(ARule.AllowScopes[I], NetScope) and
       NetScopeMatchesMethod(NetScope, ARequest.Method) then
    begin
      if NetScope.Kind = nskPrivate then
        HasPrivate := True
      else
      begin
        if (not HostMatches) and NetScopeMatchesHost(NetScope, ARequest.Host,
           ARequest.HostIsAddress, ARequest.HostAddress, ARequest.Port,
           False) then
          HostMatches := True;
        if ARequest.HasAddress and (not NamesAddress) and
           NetScopePortMatches(NetScope, ARequest.Port) and
           NetScopeCoversAddress(NetScope, ARequest.Address, False) then
          NamesAddress := True;
      end;
    end;

  if not ARequest.HasAddress then
    Result := HostMatches or (HasPrivate and not APrivateNeedsAddress)
  else if ARequest.AddressIsPrivate then
    Result := HasPrivate or (HostMatches and NamesAddress)
  else
    Result := HostMatches;
end;

function NetRequestVerdict(const ALayers: TGocciaCapabilityLayers;
  const ARequest: TGocciaNetRequest): TGocciaNetHostVerdict;
var
  I: Integer;
  PublicRequest: TGocciaNetRequest;
begin
  if Length(ALayers) = 0 then
    Exit(nhvNotAllowed);
  for I := 0 to High(ALayers) do
    if NetRuleDenies(ALayers[I].Rules[gcNet], ARequest) then
      Exit(nhvDenied);
  for I := 0 to High(ALayers) do
    if not NetRuleAllows(ALayers[I].Rules[gcNet], ARequest) then
    begin
      { A private destination the layer would allow were it public was
        refused only because nothing names the private address. }
      PublicRequest := ARequest;
      PublicRequest.AddressIsPrivate := False;
      if ARequest.HasAddress and ARequest.AddressIsPrivate and
         NetRuleAllows(ALayers[I].Rules[gcNet], PublicRequest) then
        Exit(nhvPrivateNotNamed);
      Exit(nhvNotAllowed);
    end;
  Result := nhvAllowed;
end;

function TryBuildNetRequest(const AHost: string; const APort: Integer;
  const AMethod: string; out ARequest: TGocciaNetRequest): Boolean;
begin
  ARequest := Default(TGocciaNetRequest);
  ARequest.Host := NormalizeRequestHost(AHost);
  ARequest.Port := APort;
  ARequest.Method := UpperCase(Trim(AMethod));
  if ARequest.Host = '' then
    Exit(False);
  ARequest.HostIsAddress := TryParseIPAddress(ARequest.Host,
    ARequest.HostAddress);
  if ARequest.HostIsAddress then
  begin
    ARequest.HasAddress := True;
    ARequest.Address := ARequest.HostAddress;
    ARequest.AddressIsPrivate := IsPrivateIPAddress(ARequest.Address);
  end;
  Result := ARequest.HostIsAddress or not EndsInANumber(ARequest.Host);
end;

function TGocciaCapabilities.NetHostVerdict(const AHost: string;
  const APort: Integer; const AMethod: string): TGocciaNetHostVerdict;
var
  Request: TGocciaNetRequest;
begin
  if not TryBuildNetRequest(AHost, APort, AMethod, Request) then
    Exit(nhvNotAllowed);
  Result := NetRequestVerdict(FLayers, Request);
end;

function TGocciaCapabilities.AllowsNetHost(const AHost: string;
  const APort: Integer; const AMethod: string): Boolean;
begin
  Result := NetHostVerdict(AHost, APort, AMethod) = nhvAllowed;
end;

function TGocciaCapabilities.AllowsNetHostUnresolved(const AHost: string;
  const APort: Integer; const AMethod: string): Boolean;
var
  Request: TGocciaNetRequest;
  I: Integer;
begin
  if not AllowsNetHost(AHost, APort, AMethod) then
    Exit(False);
  if not TryBuildNetRequest(AHost, APort, AMethod, Request) then
    Exit(False);
  for I := 0 to High(FLayers) do
    if not NetRuleAllows(FLayers[I].Rules[gcNet], Request, True) then
      Exit(False);
  Result := True;
end;

function TGocciaCapabilities.NetDenyScope(const AHost: string;
  const APort: Integer; out AScope: string;
  const AMethod: string): Boolean;
var
  Request: TGocciaNetRequest;
  Single: TGocciaCapabilityRule;
  I, J: Integer;
begin
  AScope := '';
  if not TryBuildNetRequest(AHost, APort, AMethod, Request) then
    Exit(False);
  for I := 0 to High(FLayers) do
  begin
    if FLayers[I].Rules[gcNet].DenyAll then
      Exit(True);
    for J := 0 to High(FLayers[I].Rules[gcNet].DenyScopes) do
    begin
      Single := Default(TGocciaCapabilityRule);
      SetLength(Single.DenyScopes, 1);
      Single.DenyScopes[0] := FLayers[I].Rules[gcNet].DenyScopes[J];
      if NetRuleDenies(Single, Request) then
      begin
        AScope := Single.DenyScopes[0];
        Exit(True);
      end;
    end;
  end;
  Result := False;
end;

function TGocciaCapabilities.ExplainNetHostDenial(const AHost: string;
  const APort: Integer; const AMethod: string): string;
begin
  case NetHostVerdict(AHost, APort, AMethod) of
    nhvAllowed:
      Result := '';
    nhvDenied:
      if (AMethod <> '') and (NetHostVerdict(AHost, APort, '') <> nhvDenied) then
        Result := Format('a net deny covers %s to this host',
          [UpperCase(AMethod)])
      else
        Result := 'a net deny covers this host';
    nhvPrivateNotNamed:
      Result := 'the host is a private, loopback, or link-local address ' +
        'the net capability does not name';
  else
    if (AMethod <> '') and (NetHostVerdict(AHost, APort, '') = nhvAllowed) then
      Result := Format('the net capability does not allow %s to this host',
        [UpperCase(AMethod)])
    else if NetHostVerdict(AHost, NET_ANY_PORT, AMethod) = nhvAllowed then
      Result := Format('the net capability does not allow port %d of this ' +
        'host', [APort])
    else
      Result := 'the net capability does not allow this host';
  end;
end;

function TGocciaCapabilities.AllowsNetAddress(const AHost: string;
  const APort: Integer; const AAddress: string;
  const AMethod: string): Boolean;
var
  Request: TGocciaNetRequest;
begin
  if not TryBuildNetRequest(AHost, APort, AMethod, Request) then
    Exit(False);
  { An unparseable resolution result is refused rather than classified. }
  if not TryParseIPAddress(NormalizeRequestHost(AAddress), Request.Address) then
    Exit(False);
  Request.HasAddress := True;
  Request.AddressIsPrivate := IsPrivateIPAddress(Request.Address);
  Result := NetRequestVerdict(FLayers, Request) = nhvAllowed;
end;

{ Whether ADirectory lies inside the node_modules ceiling ACeiling, and the
  ceiling spelled the way the ancestor walk will compare it. Both are
  expanded spellings, and the walk compares expanded spellings, so the
  expanded ceiling is used when the spellings agree. They can disagree while
  naming the same place — macOS's /var is /private/var, and the working
  directory comes back physical, and a config's relative ceiling is resolved
  from the config's canonical directory while the importer may be spelled
  through a link — so containment is also asked of the canonical paths. The
  ceiling is then handed on as the importer's own ancestor that names the
  same place, so the walk meets it whichever way either was spelled; failing
  that (an ancestor that cannot be canonicalized), canonically. }
function DirectoryWithinCeiling(const ADirectory, ACeiling: string;
  out AWalkCeiling: string): Boolean;
var
  Ancestor, CanonicalCeiling, Parent: string;
begin
  AWalkCeiling := ACeiling;
  if IsPathWithinScope(ADirectory, ACeiling) then
    Exit(True);
  CanonicalCeiling := CanonicalCapabilityPath(ACeiling);
  Result := (CanonicalCeiling <> '') and IsPathWithinScope(
    CanonicalCapabilityPath(ADirectory), CanonicalCeiling);
  if not Result then
    Exit;
  AWalkCeiling := CanonicalCeiling;
  Ancestor := ADirectory;
  while Ancestor <> '' do
  begin
    if SamePathText(CanonicalCapabilityPath(Ancestor), CanonicalCeiling) then
    begin
      AWalkCeiling := Ancestor;
      Exit;
    end;
    Parent := ExtractFileDir(Ancestor);
    if (Parent = '') or SamePathText(Parent, Ancestor) then
      Exit;
    Ancestor := Parent;
  end;
end;

function TGocciaCapabilities.NodeModulesCeiling(
  const AImportingDirectory: string; out ACeiling: string): Boolean;
var
  WalkCeiling: string;
  Directory, LayerCeiling: string;
  I, J: Integer;
  ImportScope: TGocciaImportScope;
  LayerAllows, LayerUnbounded: Boolean;
  Rule: TGocciaCapabilityRule;
begin
  ACeiling := '';
  if (Length(FLayers) = 0) or DeniesNodeModules(AImportingDirectory) then
    Exit(False);
  if AImportingDirectory <> '' then
    Directory := StripTrailingDelimiter(
      ExpandHostFileName(AImportingDirectory))
  else
    Directory := '';

  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[gcImport];
    LayerAllows := Rule.AllowAll;
    LayerUnbounded := Rule.AllowAll;
    LayerCeiling := '';
    for J := 0 to High(Rule.AllowScopes) do
      if TryParseImportScope(Rule.AllowScopes[J], ImportScope) and
         (ImportScope.Kind = iskNodeModules) then
      begin
        if ImportScope.Ceiling = '' then
        begin
          LayerAllows := True;
          LayerUnbounded := True;
        end
        else if DirectoryWithinCeiling(Directory, ImportScope.Ceiling,
          WalkCeiling) then
        begin
          LayerAllows := True;
          { Within one layer the grants are a union: the highest ceiling that
            still contains the importer is the most the layer allows. }
          if (LayerCeiling = '') or
             (Length(WalkCeiling) < Length(LayerCeiling)) then
            LayerCeiling := WalkCeiling;
        end;
      end;
    if not LayerAllows then
      Exit(False);
    { Every layer must allow the walk, so across layers the deepest ceiling
      wins. All candidate ceilings contain the importer, so they nest. }
    if (not LayerUnbounded) and (Length(LayerCeiling) > Length(ACeiling)) then
      ACeiling := LayerCeiling;
  end;
  Result := True;
end;

function TGocciaCapabilities.DeniesNodeModules(
  const AImportingDirectory: string): Boolean;
var
  Directory, WalkCeiling: string;
  I, J: Integer;
  ImportScope: TGocciaImportScope;
  Rule: TGocciaCapabilityRule;
begin
  if AImportingDirectory <> '' then
    Directory := StripTrailingDelimiter(
      ExpandHostFileName(AImportingDirectory))
  else
    Directory := '';
  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[gcImport];
    if Rule.DenyAll then
      Exit(True);
    for J := 0 to High(Rule.DenyScopes) do
      if TryParseImportScope(Rule.DenyScopes[J], ImportScope) and
         (ImportScope.Kind = iskNodeModules) and
         ((ImportScope.Ceiling = '') or
          DirectoryWithinCeiling(Directory, ImportScope.Ceiling,
            WalkCeiling)) then
        Exit(True);
  end;
  Result := False;
end;

function TGocciaCapabilities.ProviderPackageDenyScope(const AProvider,
  AOwner, ARepository: string; out AScope: string): Boolean;
var
  Provider, Owner, Repository: string;
  I, J: Integer;
  ImportScope: TGocciaImportScope;
  Rule: TGocciaCapabilityRule;
begin
  AScope := '';
  Provider := LowerCase(Trim(AProvider));
  Owner := LowerCase(Trim(AOwner));
  Repository := LowerCase(Trim(ARepository));
  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[gcImport];
    if Rule.DenyAll then
      Exit(True);
    for J := 0 to High(Rule.DenyScopes) do
      if TryParseImportScope(Rule.DenyScopes[J], ImportScope) and
         ProviderScopeCovers(ImportScope, Provider, Owner, Repository) then
      begin
        AScope := Rule.DenyScopes[J];
        Exit(True);
      end;
  end;
  Result := False;
end;

function TGocciaCapabilities.AllowsProviderPackage(const AProvider, AOwner,
  ARepository: string): Boolean;
var
  Provider, Owner, Repository, DenyScope: string;
  I, J: Integer;
  ImportScope: TGocciaImportScope;
  LayerAllows: Boolean;
  Rule: TGocciaCapabilityRule;
begin
  if Length(FLayers) = 0 then
    Exit(False);
  Provider := LowerCase(Trim(AProvider));
  Owner := LowerCase(Trim(AOwner));
  Repository := LowerCase(Trim(ARepository));
  if (Provider = '') or (Owner = '') or (Repository = '') then
    Exit(False);
  if ProviderPackageDenyScope(Provider, Owner, Repository, DenyScope) then
    Exit(False);
  for I := 0 to High(FLayers) do
  begin
    Rule := FLayers[I].Rules[gcImport];
    LayerAllows := Rule.AllowAll;
    J := 0;
    while (not LayerAllows) and (J <= High(Rule.AllowScopes)) do
    begin
      LayerAllows := TryParseImportScope(Rule.AllowScopes[J], ImportScope) and
        ProviderScopeCovers(ImportScope, Provider, Owner, Repository);
      Inc(J);
    end;
    if not LayerAllows then
      Exit(False);
  end;
  Result := True;
end;

function TGocciaCapabilities.Allows(const ACapability: TGocciaCapability;
  const ARequest: string): Boolean;
var
  ImportScope: TGocciaImportScope;
  NetScope: TGocciaNetScope;
  Method: TGocciaNetMethod;
  Host, Ceiling: string;
  CloseBracket: Integer;
begin
  case ACapability of
    gcRead, gcFFI:
      Result := AllowsPath(ACapability, ARequest);
    gcNet:
      begin
        if (not TryParseNetScope(ARequest, NetScope)) or
           not (NetScope.Kind in [nskHost, nskAddress]) then
          Exit(False);
        Host := Trim(ARequest);
        if NetScope.Methods <> [] then
          Host := TrimLeft(Copy(Host, Pos(' ', Host) + 1, MaxInt));
        Host := LowerCase(Host);
        if NetScope.Kind = nskHost then
          Host := NetScope.Host
        else if Host[1] = '[' then
        begin
          CloseBracket := Pos(']', Host);
          Host := Copy(Host, 2, CloseBracket - 2);
        end
        else if (NetScope.Port <> 0) and (Pos(':', Host) > 0) then
          Host := Copy(Host, 1, Pos(':', Host) - 1);
        if NetScope.Methods = [] then
          Result := AllowsNetHost(Host, NetScope.Port)
        else
        begin
          Result := True;
          for Method := Low(TGocciaNetMethod) to High(TGocciaNetMethod) do
            if (Method in NetScope.Methods) and not AllowsNetHost(Host,
               NetScope.Port, NET_METHOD_NAMES[Method]) then
              Exit(False);
        end;
      end;
    gcImport:
      if SameText(Trim(ARequest), IMPORT_NODE_MODULES_SCOPE) then
        Result := NodeModulesCeiling('', Ceiling)
      else
        Result := TryParseImportScope(ARequest, ImportScope) and
          (ImportScope.Kind = iskProvider) and
          AllowsProviderPackage(ImportScope.Provider, ImportScope.Owner,
            ImportScope.Repository);
  else
    Result := False;
  end;
end;

function ScopesToJSON(const AScopes: TGocciaCapabilityScopes): string;
var
  I: Integer;
begin
  Result := '[';
  for I := 0 to High(AScopes) do
  begin
    if I > 0 then
      Result := Result + ',';
    Result := Result + QuoteJSONString(AScopes[I]);
  end;
  Result := Result + ']';
end;

function BooleanToJSON(const AValue: Boolean): string;
begin
  if AValue then
    Result := 'true'
  else
    Result := 'false';
end;

function RuleToJSON(const ARule: TGocciaCapabilityRule): string;
begin
  Result := '{"allowAll":' + BooleanToJSON(ARule.AllowAll) +
    ',"allow":' + ScopesToJSON(ARule.AllowScopes) +
    ',"denyAll":' + BooleanToJSON(ARule.DenyAll) +
    ',"deny":' + ScopesToJSON(ARule.DenyScopes) + '}';
end;

{ An address as text: IPv4 dotted, IPv6 as eight hexadecimal groups. }
function NetworkAddressText(const AAddress: TNetworkAddress): string;
var
  I: Integer;
begin
  Result := '';
  if AAddress.Family = nafIPv4 then
  begin
    for I := 0 to 3 do
    begin
      if I > 0 then
        Result := Result + '.';
      Result := Result + IntToStr(AAddress.Bytes[I]);
    end;
    Exit;
  end;
  for I := 0 to 7 do
  begin
    if I > 0 then
      Result := Result + ':';
    Result := Result + LowerCase(IntToHex((AAddress.Bytes[I * 2] shl 8) or
      AAddress.Bytes[I * 2 + 1], 1));
  end;
end;

{ A stored net scope with its port and prefix in decimal: the store keeps a
  scope as written, and TryStrToInt reads `0x`, `$`, `&` and `%` forms a
  reader of NetRulesJSON need not know. A scope that does not parse is
  returned as it is. }
function CanonicalNetScope(const AScope: string): string;
var
  NetScope: TGocciaNetScope;
  Prefix: string;
begin
  if not TryParseNetScope(AScope, NetScope) then
    Exit(AScope);
  if NetScope.Methods <> [] then
    Prefix := FormatNetMethods(NetScope.Methods) + ' '
  else
    Prefix := '';
  case NetScope.Kind of
    nskPrivate:
      Exit(Prefix + NET_PRIVATE_SCOPE);
    nskCIDR:
      Exit(Prefix + NetworkAddressText(NetScope.Address) + '/' +
        IntToStr(NetScope.PrefixLength));
    nskAddress:
      if NetScope.Address.Family = nafIPv6 then
        Result := '[' + NetworkAddressText(NetScope.Address) + ']'
      else
        Result := NetworkAddressText(NetScope.Address);
    nskWildcard:
      Result := '*.' + NetScope.Host;
  else
    Result := NetScope.Host;
  end;
  if NetScope.Port <> 0 then
    Result := Result + ':' + IntToStr(NetScope.Port);
  Result := Prefix + Result;
end;

function CanonicalNetScopes(
  const AScopes: TGocciaCapabilityScopes): TGocciaCapabilityScopes;
var
  I: Integer;
begin
  SetLength(Result, Length(AScopes));
  for I := 0 to High(AScopes) do
    Result[I] := CanonicalNetScope(AScopes[I]);
end;

function TGocciaCapabilities.NetRulesJSON: string;
var
  I: Integer;
  Rule: TGocciaCapabilityRule;
begin
  Result := '[';
  for I := 0 to High(FLayers) do
  begin
    if I > 0 then
      Result := Result + ',';
    Rule := FLayers[I].Rules[gcNet];
    Rule.AllowScopes := CanonicalNetScopes(Rule.AllowScopes);
    Rule.DenyScopes := CanonicalNetScopes(Rule.DenyScopes);
    Result := Result + RuleToJSON(Rule);
  end;
  Result := Result + ']';
end;

function TGocciaCapabilities.ToJSON: string;
var
  I: Integer;
  Capability: TGocciaCapability;
begin
  Result := '{"layers":[';
  for I := 0 to High(FLayers) do
  begin
    if I > 0 then
      Result := Result + ',';
    Result := Result + '{';
    for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
    begin
      if Capability <> Low(TGocciaCapability) then
        Result := Result + ',';
      Result := Result + QuoteJSONString(CapabilityName(Capability)) + ':' +
        RuleToJSON(FLayers[I].Rules[Capability]);
    end;
    Result := Result + '}';
  end;
  Result := Result + ']}';
end;

end.
