unit Goccia.Modules.Virtual;

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  Goccia.Modules.ContentProvider,
  Goccia.OrderedStringMap;

const
  { Provenance stamp for the virtual modules the vitest compatibility shim
    injects for `vi.mock`. Shadowing a real file is the whole point of a module
    mock, so the loader's "virtual module shadows module" warning is noise for
    these and only for these — see TGocciaModuleLoader.ResolveModuleAddress.
    Declared here rather than in the shim so the loader can recognise the stamp
    without depending on the runtime extension. }
  VIRTUAL_MODULE_PROVENANCE_VITEST_MOCK = 'vitest:vi.mock';
  VIRTUAL_MODULE_PROVENANCE_BYTECODE = 'precompiled';

type
  TGocciaVirtualModuleContentType = (
    vmctJavaScript,
    vmctJSON,
    vmctText,
    vmctBytes,
    vmctBytecode
  );

  TGocciaVirtualModuleDefinition = class
  private
    FAddress: string;
    FBytes: TBytes;
    FContentType: TGocciaVirtualModuleContentType;
    FLoaded: Boolean;
    FProvenance: string;
    FText: string;
  public
    constructor Create(const AAddress: string;
      const AContentType: TGocciaVirtualModuleContentType;
      const AText: string; const ABytes: TBytes;
      const AProvenance: string);
    function Clone: TGocciaVirtualModuleDefinition;

    property Address: string read FAddress;
    property Bytes: TBytes read FBytes;
    property ContentType: TGocciaVirtualModuleContentType read FContentType;
    property Loaded: Boolean read FLoaded write FLoaded;
    property Provenance: string read FProvenance;
    property Text: string read FText;
  end;

  TGocciaPreparedModuleBytes = function(const AAddress: string): TBytes of object;

  TGocciaNormalizeModuleFileAddress = function(const APath: string): string of object;

  TGocciaVirtualModuleRegistry = class
  private
    FDefinitions: TOrderedStringMap<TGocciaVirtualModuleDefinition>;
    FNormalizeFileAddress: TGocciaNormalizeModuleFileAddress;
    function NormalizeFilePath(const APath: string): string;
    function CanonicalizeAddress(const AAddress,
      ABaseAddress: string): string;
    procedure FreeDefinitions;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Add(const AAddress, ABaseAddress: string;
      const AContentType: TGocciaVirtualModuleContentType;
      const AText: string; const ABytes: TBytes;
      const AProvenance: string);
    procedure AddText(const AAddress, ABaseAddress: string;
      const AContentType: TGocciaVirtualModuleContentType;
      const AContent: string; const AProvenance: string = '');
    function CanonicalAddress(const AAddress,
      ABaseAddress: string): string;
    procedure CopyFrom(const ASource: TGocciaVirtualModuleRegistry;
      const APreparedBytes: TGocciaPreparedModuleBytes = nil);
    function Contains(const AAddress: string): Boolean;
    function GetContentType(const AAddress: string;
      out AContentType: TGocciaVirtualModuleContentType): Boolean;
    function LoadContent(const AAddress: string): TGocciaModuleContent;
    function LoadContentBytes(const AAddress: string): TBytes;
    function Resolve(const AModulePath,
      AImportingAddress: string; out AResolvedAddress: string): Boolean;
    function TryGetDefinition(const AAddress: string;
      out ADefinition: TGocciaVirtualModuleDefinition): Boolean;

    property NormalizeFileAddress: TGocciaNormalizeModuleFileAddress
      read FNormalizeFileAddress write FNormalizeFileAddress;
  end;

function ParseVirtualModuleContentType(const AType: string;
  out AContentType: TGocciaVirtualModuleContentType): Boolean;
function IsRelativeSpecifier(const AValue: string): Boolean;
function IsVirtualModuleURI(const AValue: string): Boolean;
{ AModulePath, a relative specifier, against a virtual module's address:
  hierarchically, its query and fragment dropped (another engine's virtual
  modules resolve as these do). }
function ResolveRelativeVirtualAddress(const AModulePath,
  AImportingAddress: string): string;
function VirtualModuleContentTypeName(
  const AContentType: TGocciaVirtualModuleContentType): string;

implementation

uses
  Goccia.Base64,
  Goccia.FileUtils,
  Goccia.StringIndex;

function IsRelativeSpecifier(const AValue: string): Boolean;
begin
  Result := (Copy(AValue, 1, 2) = './') or
    (Copy(AValue, 1, 3) = '../');
end;

function IsVirtualModuleURI(const AValue: string): Boolean;
var
  ColonPosition, SlashPosition: NativeInt;
begin
  ColonPosition := Pos(':', AValue);
  SlashPosition := Pos('/', AValue);
  if (ColonPosition = 2) and (Length(AValue) >= 3) and
     (AValue[3] in ['/', '\']) then
    Exit(False);
  Result := (ColonPosition > 1) and
    ((SlashPosition = 0) or (ColonPosition < SlashPosition));
end;

function IsAbsolutePath(const AValue: string): Boolean;
begin
  Result := (AValue <> '') and ((AValue[1] = PathDelim) or
    ((Length(AValue) >= 2) and (AValue[2] = ':')));
end;

function FindAddressSuffixStart(const AValue: string): NativeInt;
var
  I: Integer;
begin
  for I := 1 to Length(AValue) do
    // CharInSet: `in` would convert a non-ASCII character to '?' first and take it for a query
    if CharInSet(AValue[I], ['?', '#']) then
      Exit(I);
  Result := 0;
end;

function NormalizeVirtualAddress(const AValue: string): string;
const
  // the segments the array grows by when it fills, past doubling its count
  SEGMENT_CAPACITY_STEP = 4;
var
  I, LeadingSlashCount, PartCount, ProtectedSegmentCount, SegmentStart: Integer;
  AfterMalformed, IsLastSegment: Boolean;
  { the segments as the string's own UTF-16 text: a TStringList keeps AnsiStrings, which turn a lone surrogate into
    U+FFFD, so two addresses that differ there would become one }
  ResultParts: array of string;
  PathPart, Prefix, Remainder, Segment, Suffix: string;
  SchemeEnd, SuffixStart: NativeInt;

  procedure AddPart(const APart: string);
  begin
    if PartCount = Length(ResultParts) then
      SetLength(ResultParts, PartCount * 2 + SEGMENT_CAPACITY_STEP);
    ResultParts[PartCount] := APart;
    Inc(PartCount);
  end;

begin
  Prefix := '';
  Remainder := AValue;
  SchemeEnd := Pos(':', AValue);
  if IsVirtualModuleURI(AValue) then
  begin
    Prefix := Copy(AValue, 1, SchemeEnd);
    Remainder := Copy(AValue, SchemeEnd + 1, MaxInt);
  end;

  SuffixStart := FindAddressSuffixStart(Remainder);
  if SuffixStart > 0 then
  begin
    Suffix := Copy(Remainder, SuffixStart, MaxInt);
    PathPart := Copy(Remainder, 1, SuffixStart - 1);
  end
  else
  begin
    Suffix := '';
    PathPart := Remainder;
  end;

  LeadingSlashCount := 0;
  while (LeadingSlashCount < Length(PathPart)) and
        (PathPart[LeadingSlashCount + 1] = '/') do
    Inc(LeadingSlashCount);
  Delete(PathPart, 1, LeadingSlashCount);
  if LeadingSlashCount >= 2 then
    ProtectedSegmentCount := 1
  else
    ProtectedSegmentCount := 0;

  PartCount := 0;
  SegmentStart := 1;
  AfterMalformed := False;
  for I := 1 to Length(PathPart) + 1 do
  begin
    if (I <= Length(PathPart)) and (PathPart[I] <> '/') then
      Continue;
    Segment := Copy(PathPart, SegmentStart, I - SegmentStart);
    SegmentStart := I + 1;
    IsLastSegment := I > Length(PathPart);
    if Segment = '.' then
    begin
      if IsLastSegment then
        AddPart('');
      Continue;
    end;
    { a segment with an embedded NUL or an unpaired surrogate names no
      module but its own address: a `..` after it is kept, so the address is
      not another module's (ADR 0372), as the prelude's joinPath registers
      a definition's address }
    if (Segment = '..') and not AfterMalformed then
    begin
      if PartCount > ProtectedSegmentCount then
        Dec(PartCount);
      if IsLastSegment then
        AddPart('');
      Continue;
    end;
    AddPart(Segment);
    if HostPathIsMalformed(Segment) then
      AfterMalformed := True;
  end;
  Result := Prefix + StringOfChar('/', LeadingSlashCount);
  for I := 0 to PartCount - 1 do
  begin
    if I > 0 then
      Result := Result + '/';
    Result := Result + ResultParts[I];
  end;
  Result := Result + Suffix;
end;

function ResolveRelativeVirtualAddress(const AModulePath,
  AImportingAddress: string): string;
var
  BaseAddress: string;
  DelimiterPosition, SuffixStart: NativeInt;
begin
  BaseAddress := AImportingAddress;
  if BaseAddress = '' then
    Exit(AModulePath);
  SuffixStart := FindAddressSuffixStart(BaseAddress);
  if SuffixStart > 0 then
    BaseAddress := Copy(BaseAddress, 1, SuffixStart - 1);
  DelimiterPosition := LastCharIndex('/', BaseAddress);
  if (DelimiterPosition = 0) and IsVirtualModuleURI(BaseAddress) then
    DelimiterPosition := Pos(':', BaseAddress);
  BaseAddress := Copy(BaseAddress, 1, DelimiterPosition);
  Result := NormalizeVirtualAddress(BaseAddress + AModulePath);
end;

function ParseVirtualModuleContentType(const AType: string;
  out AContentType: TGocciaVirtualModuleContentType): Boolean;
begin
  Result := True;
  if (Trim(AType) = '') or SameText(Trim(AType), 'javascript') or
     SameText(Trim(AType), 'typescript') then
    AContentType := vmctJavaScript
  else if SameText(Trim(AType), 'json') then
    AContentType := vmctJSON
  else if SameText(Trim(AType), 'text') then
    AContentType := vmctText
  else if SameText(Trim(AType), 'bytes') then
    AContentType := vmctBytes
  else
    Result := False;
end;

function VirtualModuleContentTypeName(
  const AContentType: TGocciaVirtualModuleContentType): string;
begin
  case AContentType of
    vmctJavaScript: Result := 'javascript';
    vmctJSON: Result := 'json';
    vmctText: Result := 'text';
    vmctBytes: Result := 'bytes';
    vmctBytecode: Result := 'bytecode';
  end;
end;

constructor TGocciaVirtualModuleDefinition.Create(const AAddress: string;
  const AContentType: TGocciaVirtualModuleContentType;
  const AText: string; const ABytes: TBytes;
  const AProvenance: string);
begin
  inherited Create;
  FAddress := AAddress;
  FContentType := AContentType;
  FText := AText;
  FBytes := Copy(ABytes, 0, Length(ABytes));
  FProvenance := AProvenance;
end;

function TGocciaVirtualModuleDefinition.Clone:
  TGocciaVirtualModuleDefinition;
begin
  Result := TGocciaVirtualModuleDefinition.Create(FAddress, FContentType,
    FText, FBytes, FProvenance);
end;

constructor TGocciaVirtualModuleRegistry.Create;
begin
  inherited Create;
  FDefinitions := TOrderedStringMap<TGocciaVirtualModuleDefinition>.Create;
end;

destructor TGocciaVirtualModuleRegistry.Destroy;
begin
  FreeDefinitions;
  FDefinitions.Free;
  inherited;
end;

procedure TGocciaVirtualModuleRegistry.FreeDefinitions;
var
  Pair: TOrderedStringMap<TGocciaVirtualModuleDefinition>.TKeyValuePair;
begin
  for Pair in FDefinitions do
    Pair.Value.Free;
  FDefinitions.Clear;
end;

function TGocciaVirtualModuleRegistry.NormalizeFilePath(const APath: string): string;
begin
  if Assigned(FNormalizeFileAddress) then
    Result := FNormalizeFileAddress(APath)
  else
    Result := ExpandFileName(APath);
end;

function TGocciaVirtualModuleRegistry.CanonicalizeAddress(
  const AAddress, ABaseAddress: string): string;
var
  BaseDirectory: string;
begin
  if IsRelativeSpecifier(AAddress) then
  begin
    if IsVirtualModuleURI(ABaseAddress) then
      Exit(ResolveRelativeVirtualAddress(AAddress, ABaseAddress));
    BaseDirectory := ABaseAddress;
    if (BaseDirectory = '') or not HostDirectoryExists(BaseDirectory) then
      BaseDirectory := ExtractFilePath(BaseDirectory);
    if BaseDirectory = '' then
      BaseDirectory := HostCurrentDirectory;
    Exit(NormalizeFilePath(IncludeTrailingPathDelimiter(BaseDirectory) +
      AAddress));
  end;
  if IsAbsolutePath(AAddress) or
     (Assigned(FNormalizeFileAddress) and (AAddress <> '') and
      (AAddress[1] = '/')) then
    Exit(NormalizeFilePath(AAddress));
  Result := NormalizeVirtualAddress(AAddress);
end;

function TGocciaVirtualModuleRegistry.CanonicalAddress(
  const AAddress, ABaseAddress: string): string;
begin
  Result := CanonicalizeAddress(AAddress, ABaseAddress);
end;

procedure TGocciaVirtualModuleRegistry.Add(const AAddress,
  ABaseAddress: string; const AContentType: TGocciaVirtualModuleContentType;
  const AText: string; const ABytes: TBytes;
  const AProvenance: string);
var
  CanonicalAddress: string;
  Existing, Definition: TGocciaVirtualModuleDefinition;
begin
  if Trim(AAddress) = '' then
    raise EArgumentException.Create('Virtual module address cannot be empty.');
  CanonicalAddress := CanonicalizeAddress(AAddress, ABaseAddress);
  if FDefinitions.TryGetValue(CanonicalAddress, Existing) then
  begin
    if Existing.Loaded then
      raise EInvalidOperation.CreateFmt(
        'Virtual module "%s" cannot be replaced after it has been loaded.',
        [CanonicalAddress]);
    Existing.Free;
    FDefinitions.Remove(CanonicalAddress);
  end;
  Definition := TGocciaVirtualModuleDefinition.Create(CanonicalAddress,
    AContentType, AText, ABytes, AProvenance);
  FDefinitions.Add(CanonicalAddress, Definition);
end;

procedure TGocciaVirtualModuleRegistry.AddText(const AAddress,
  ABaseAddress: string; const AContentType: TGocciaVirtualModuleContentType;
  const AContent: string; const AProvenance: string);
var
  Bytes: TBytes;
begin
  SetLength(Bytes, 0);
  if AContentType = vmctBytes then
  begin
    if not TryDecodeBase64Standard(AContent, Bytes) then
      raise EConvertError.CreateFmt(
        'Virtual module "%s" contains invalid base64.', [AAddress]);
  end;
  Add(AAddress, ABaseAddress, AContentType, AContent, Bytes, AProvenance);
end;

procedure TGocciaVirtualModuleRegistry.CopyFrom(
  const ASource: TGocciaVirtualModuleRegistry;
  const APreparedBytes: TGocciaPreparedModuleBytes);
var
  Pair: TOrderedStringMap<TGocciaVirtualModuleDefinition>.TKeyValuePair;
  Copied: TGocciaVirtualModuleRegistry;
  OldDefinitions: TOrderedStringMap<TGocciaVirtualModuleDefinition>;
  Bytes: TBytes;
begin
  if ASource = Self then
    Exit;
  Copied := TGocciaVirtualModuleRegistry.Create;
  try
    if Assigned(ASource) then
      for Pair in ASource.FDefinitions do
      begin
        if (Pair.Value.ContentType = vmctBytecode) and
           (Length(Pair.Value.Bytes) = 0) then
        begin
          if not Assigned(APreparedBytes) then
            raise EInvalidOperation.CreateFmt(
              'Prepared bytecode module "%s" has no available bytes.', [Pair.Key]);
          Bytes := APreparedBytes(Pair.Key);
          Copied.FDefinitions.Add(Pair.Key,
            TGocciaVirtualModuleDefinition.Create(Pair.Key, vmctBytecode,
              '', Bytes, Pair.Value.Provenance));
        end
        else
          Copied.FDefinitions.Add(Pair.Key, Pair.Value.Clone);
      end;
    { Publish only a complete copy. A missing prepared template must not
      leave the destination registry and its decoded cache out of sync. }
    OldDefinitions := FDefinitions;
    FDefinitions := Copied.FDefinitions;
    Copied.FDefinitions := OldDefinitions;
  finally
    Copied.Free;
  end;
end;

function TGocciaVirtualModuleRegistry.Contains(
  const AAddress: string): Boolean;
begin
  Result := FDefinitions.ContainsKey(AAddress);
end;

function TGocciaVirtualModuleRegistry.GetContentType(const AAddress: string;
  out AContentType: TGocciaVirtualModuleContentType): Boolean;
var
  Definition: TGocciaVirtualModuleDefinition;
begin
  Result := FDefinitions.TryGetValue(AAddress, Definition);
  if Result then
    AContentType := Definition.ContentType;
end;

function TGocciaVirtualModuleRegistry.LoadContent(
  const AAddress: string): TGocciaModuleContent;
var
  Definition: TGocciaVirtualModuleDefinition;
begin
  if not FDefinitions.TryGetValue(AAddress, Definition) then
    raise EStreamError.Create('Virtual module not found: ' + AAddress);
  Definition.Loaded := True;
  Result := TGocciaModuleContent.Create(Definition.Text, 0);
end;

function TGocciaVirtualModuleRegistry.LoadContentBytes(
  const AAddress: string): TBytes;
var
  Definition: TGocciaVirtualModuleDefinition;
begin
  if not FDefinitions.TryGetValue(AAddress, Definition) then
    raise EStreamError.Create('Virtual module not found: ' + AAddress);
  Definition.Loaded := True;
  if Definition.ContentType in [vmctBytes, vmctBytecode] then
    Result := Copy(Definition.Bytes, 0, Length(Definition.Bytes))
  else
    Result := BytesOf(Definition.Text);
end;

function TGocciaVirtualModuleRegistry.Resolve(const AModulePath,
  AImportingAddress: string; out AResolvedAddress: string): Boolean;
var
  Candidate: string;
begin
  Candidate := AModulePath;
  if IsRelativeSpecifier(Candidate) then
  begin
    { Registration does not turn a filesystem path into a URI. Drive and
      sandbox-rooted paths keep native separators and literal #/? characters. }
    if IsVirtualModuleURI(AImportingAddress) or
       (FDefinitions.ContainsKey(AImportingAddress) and
        not IsAbsolutePath(AImportingAddress) and
        ((AImportingAddress = '') or (AImportingAddress[1] <> '/'))) then
      Candidate := ResolveRelativeVirtualAddress(Candidate, AImportingAddress)
    else
      Candidate := NormalizeFilePath(ExtractFilePath(AImportingAddress) +
        Candidate);
  end
  else if IsAbsolutePath(Candidate) or
          (Assigned(FNormalizeFileAddress) and (Candidate <> '') and
           (Candidate[1] = '/')) then
    Candidate := NormalizeFilePath(Candidate)
  else
    Candidate := NormalizeVirtualAddress(Candidate);
  AResolvedAddress := Candidate;
  Result := FDefinitions.ContainsKey(Candidate);
end;

function TGocciaVirtualModuleRegistry.TryGetDefinition(
  const AAddress: string;
  out ADefinition: TGocciaVirtualModuleDefinition): Boolean;
begin
  Result := FDefinitions.TryGetValue(AAddress, ADefinition);
end;

end.
