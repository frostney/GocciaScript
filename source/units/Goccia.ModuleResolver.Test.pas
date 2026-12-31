program Goccia.ModuleResolver.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.FileUtils,
  Goccia.ModuleResolver,
  Goccia.Modules.ContentProvider,
  Goccia.TestSetup;

type
  TTestModuleResolver = class(TModuleResolver)
  public
    function ExposedApplyAliases(const AModulePath,
      AImportingFilePath: string): string;
  end;

  TModuleResolverTests = class(TTestSuite)
  private
    FProbeCalled: Boolean;
    FNulProbed: Boolean;
    function CreateResolver: TTestModuleResolver;
    procedure RecordProbe(const ACandidatePath: string);
    procedure RecordNulProbe(const ACandidatePath: string);
    function GrantNodeModules(const ASpecifier, AImportingDirectory: string;
      out ACeiling: string): Boolean;

    procedure TestHasAliasMatchesExactAlias;
    procedure TestHasAliasRejectsChildPathForExactAlias;
    procedure TestHasAliasMatchesPrefixAlias;
    procedure TestApplyAliasesLeavesUnmatchedSpecifierUnchanged;
    procedure TestApplyAliasesUsesLongestPrefixAlias;
    procedure TestApplyAliasesUsesTheDirectoryOfTheAlias;
    procedure TestApplyAliasesMatchesNormalizedRelativeSpecifier;
    procedure TestApplyAliasesMapsWhatIsBelowAFolderPath;
    procedure TestResolveFailureForRelativeSpecifierHidesHostPath;
    procedure TestResolveFailureForAliasHidesHostPath;
    procedure TestResolveRefusesSpecifierWithEmbeddedNulBeforeProbe;
    procedure TestResolveRefusesPackageTargetWithEmbeddedNul;
    procedure TestFileSystemContentRefusesPathWithEmbeddedNul;
    procedure TestResolveRefusesSpecifierWithUnpairedSurrogateBeforeProbe;
    procedure TestAliasTargetIsNamedWithoutProbing;
  public
    procedure SetupTests; override;
  end;

const
  MISSING_RELATIVE_SPECIFIER = './definitely-missing-probe.js';
  MISSING_ALIAS_PREFIX = '@missing/';
  MISSING_ALIAS_SPECIFIER = '@missing/definitely-missing-probe.js';
  MISSING_ALIAS_REPLACEMENT = 'vendor/missing/';

function TTestModuleResolver.ExposedApplyAliases(const AModulePath,
  AImportingFilePath: string): string;
begin
  Result := ApplyAliases(AModulePath, AImportingFilePath);
end;

procedure TModuleResolverTests.SetupTests;
begin
  Test('HasAlias matches exact alias', TestHasAliasMatchesExactAlias);
  Test('HasAlias rejects child path for exact alias', TestHasAliasRejectsChildPathForExactAlias);
  Test('HasAlias matches prefix alias', TestHasAliasMatchesPrefixAlias);
  Test('ApplyAliases leaves unmatched specifier unchanged', TestApplyAliasesLeavesUnmatchedSpecifierUnchanged);
  Test('ApplyAliases uses longest prefix alias', TestApplyAliasesUsesLongestPrefixAlias);
  Test('ApplyAliases resolves a relative target from the directory of its alias',
    TestApplyAliasesUsesTheDirectoryOfTheAlias);
  Test('ApplyAliases matches normalized relative specifier', TestApplyAliasesMatchesNormalizedRelativeSpecifier);
  Test('ApplyAliases maps what is below a folder''s host path', TestApplyAliasesMapsWhatIsBelowAFolderPath);
  Test('Resolve failure for relative specifier hides the host path', TestResolveFailureForRelativeSpecifierHidesHostPath);
  Test('Resolve failure for alias hides the host path', TestResolveFailureForAliasHidesHostPath);
  Test('Resolve refuses a specifier or alias target with an embedded NUL before probing',
    TestResolveRefusesSpecifierWithEmbeddedNulBeforeProbe);
  Test('Resolve refuses a package exports or main target with an embedded NUL without probing it',
    TestResolveRefusesPackageTargetWithEmbeddedNul);
  Test('File system module content refuses a path with an embedded NUL',
    TestFileSystemContentRefusesPathWithEmbeddedNul);
  Test('Resolve refuses a specifier or alias target with an unpaired surrogate before probing',
    TestResolveRefusesSpecifierWithUnpairedSurrogateBeforeProbe);
  Test('TryAliasTarget names the mapped path without probing it', TestAliasTargetIsNamedWithoutProbing);
end;

procedure TModuleResolverTests.RecordProbe(const ACandidatePath: string);
begin
  FProbeCalled := True;
end;

procedure TModuleResolverTests.RecordNulProbe(const ACandidatePath: string);
begin
  if Pos(#0, ACandidatePath) > 0 then
    FNulProbed := True;
end;

function TModuleResolverTests.GrantNodeModules(const ASpecifier,
  AImportingDirectory: string; out ACeiling: string): Boolean;
begin
  ACeiling := '';
  Result := True;
end;

function TModuleResolverTests.CreateResolver: TTestModuleResolver;
begin
  Result := TTestModuleResolver.Create(GetCurrentDir);
end;

procedure TModuleResolverTests.TestHasAliasMatchesExactAlias;
var
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    Resolver.AddAlias('lodash', 'vendor/lodash/index.js');

    Expect<Boolean>(Resolver.HasAlias('lodash')).ToBe(True);
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestHasAliasRejectsChildPathForExactAlias;
var
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    Resolver.AddAlias('lodash', 'vendor/lodash/index.js');

    Expect<Boolean>(Resolver.HasAlias('lodash/fp')).ToBe(False);
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestHasAliasMatchesPrefixAlias;
var
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    Resolver.AddAlias('@lib/', 'src/lib/');

    Expect<Boolean>(Resolver.HasAlias('@lib/utils')).ToBe(True);
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestApplyAliasesLeavesUnmatchedSpecifierUnchanged;
var
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    Resolver.AddAlias('lodash', 'vendor/lodash/index.js');

    Expect<string>(Resolver.ExposedApplyAliases('lodash/fp', '')).ToBe('lodash/fp');
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestApplyAliasesUsesLongestPrefixAlias;
var
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    Resolver.AddAlias('@/', 'src/');
    Resolver.AddAlias('@/components/', 'src/ui/components/');

    Expect<string>(Resolver.ExposedApplyAliases('@/components/Button', '')).ToBe(
      Resolver.BaseDirectory + 'src/ui/components/Button');
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestApplyAliasesUsesTheDirectoryOfTheAlias;
var
  Absolute, Directory: string;
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    Directory := Resolver.BaseDirectory + 'shared' + PathDelim;
    Absolute := Resolver.BaseDirectory + 'vendor' + PathDelim + 'x.js';
    Resolver.AddAlias('plain/', 'src/');
    Resolver.AddAlias('own/', 'src/', Resolver.BaseDirectory + 'shared');
    Resolver.AddAlias('absolute', Absolute, Directory);

    Expect<string>(Resolver.ExposedApplyAliases('plain/x.js', '')).ToBe(
      Resolver.BaseDirectory + 'src/x.js');
    Expect<string>(Resolver.ExposedApplyAliases('own/x.js', '')).ToBe(
      Directory + 'src/x.js');
    Expect<string>(Resolver.ExposedApplyAliases('absolute', '')).ToBe(Absolute);

    { a later alias of the key takes its place whole }
    Resolver.AddAlias('own/', 'src/');
    Expect<string>(Resolver.ExposedApplyAliases('own/x.js', '')).ToBe(
      Resolver.BaseDirectory + 'src/x.js');
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestApplyAliasesMatchesNormalizedRelativeSpecifier;
var
  ImportingFilePath, ProjectDirectory: string;
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    ProjectDirectory := IncludeTrailingPathDelimiter(GetCurrentDir);
    ImportingFilePath := ProjectDirectory + 'src' + PathDelim + 'app' +
      PathDelim + 'main.js';
    Resolver.AddAlias(
      ProjectDirectory + 'src' + PathDelim + 'shared' + PathDelim + 'math.js',
      ProjectDirectory + 'vendor' + PathDelim + 'math.js');

    Expect<string>(Resolver.ExposedApplyAliases('../shared/math.js',
      ImportingFilePath)).ToBe(ProjectDirectory + 'vendor' + PathDelim +
      'math.js');
  finally
    Resolver.Free;
  end;
end;

{ LoadImportMap stores the key "./shared/" so, with the host's delimiter at the
  end: on Windows a backslash (#3852). }
procedure TModuleResolverTests.TestApplyAliasesMapsWhatIsBelowAFolderPath;
var
  ImportingFilePath, ProjectDirectory: string;
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    ProjectDirectory := IncludeTrailingPathDelimiter(GetCurrentDir);
    ImportingFilePath := ProjectDirectory + 'main.js';
    Resolver.AddAlias(ProjectDirectory + 'shared' + PathDelim,
      ProjectDirectory + 'vendor' + PathDelim);

    Expect<string>(Resolver.ExposedApplyAliases('./shared/deep/math.js',
      ImportingFilePath)).ToBe(ProjectDirectory + 'vendor' + PathDelim +
      'deep' + PathDelim + 'math.js');
    Expect<string>(Resolver.ExposedApplyAliases('./shared.js',
      ImportingFilePath)).ToBe('./shared.js');
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestResolveFailureForRelativeSpecifierHidesHostPath;
var
  CandidatePath, FailureMessage: string;
  ImportingFilePath, ProjectDirectory: string;
  Raised: Boolean;
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    ProjectDirectory := IncludeTrailingPathDelimiter(GetCurrentDir);
    ImportingFilePath := ProjectDirectory + 'entry.js';
    Raised := False;
    CandidatePath := '';
    FailureMessage := '';

    try
      Resolver.Resolve(MISSING_RELATIVE_SPECIFIER, ImportingFilePath);
    except
      on E: EModuleNotFound do
      begin
        Raised := True;
        FailureMessage := E.Message;
        CandidatePath := E.ResolvedCandidatePath;
      end;
    end;

    Expect<Boolean>(Raised).ToBe(True);
    Expect<string>(FailureMessage).ToBe(
      Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, [MISSING_RELATIVE_SPECIFIER]));
    if Pos(ProjectDirectory, FailureMessage) > 0 then
      Fail('Resolution failure message leaked the expanded host directory.');
    Expect<string>(CandidatePath).ToBe(ExpandHostFileName(ProjectDirectory +
      MISSING_RELATIVE_SPECIFIER));
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestResolveFailureForAliasHidesHostPath;
var
  CandidatePath, FailureMessage, ProjectDirectory: string;
  Raised: Boolean;
  Resolver: TTestModuleResolver;
begin
  Resolver := CreateResolver;
  try
    ProjectDirectory := IncludeTrailingPathDelimiter(GetCurrentDir);
    Resolver.AddAlias(MISSING_ALIAS_PREFIX, MISSING_ALIAS_REPLACEMENT);
    Raised := False;
    CandidatePath := '';
    FailureMessage := '';

    try
      Resolver.Resolve(MISSING_ALIAS_SPECIFIER, ProjectDirectory + 'entry.js');
    except
      on E: EModuleNotFound do
      begin
        Raised := True;
        FailureMessage := E.Message;
        CandidatePath := E.ResolvedCandidatePath;
      end;
    end;

    Expect<Boolean>(Raised).ToBe(True);
    Expect<string>(FailureMessage).ToBe(
      Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, [MISSING_ALIAS_SPECIFIER]));
    if Pos(ProjectDirectory, FailureMessage) > 0 then
      Fail('Alias resolution failure message leaked the expanded host directory.');
    if Pos(MISSING_ALIAS_REPLACEMENT, FailureMessage) > 0 then
      Fail('Alias resolution failure message leaked the alias replacement.');
    { Build the expectation the way Resolve does — ExpandHostFileName over the
      alias replacement joined with '/' — so the assertion does not assume how
      the host rewrites separators. }
    Expect<string>(CandidatePath).ToBe(ExpandHostFileName(ProjectDirectory +
      MISSING_ALIAS_REPLACEMENT + 'definitely-missing-probe.js'));
  finally
    Resolver.Free;
  end;
end;

procedure TModuleResolverTests.TestResolveRefusesSpecifierWithEmbeddedNulBeforeProbe;
var
  EntryPath, FailureMessage, ResolvedCandidate, TempDir: string;
  MiddleSpecifier, EndSpecifier: string;
  Raised: Boolean;
  Resolver: TTestModuleResolver;
begin
  TempDir := CreateUniqueTempDir('goccia_resolver_nul_');
  try
    WriteUTF8FileText(TempDir + PathDelim + 'present.js', 'export const x = 1;');
    EntryPath := TempDir + PathDelim + 'entry.js';
    Resolver := TTestModuleResolver.Create(TempDir);
    try
      Resolver.ProbeGuard := RecordProbe;
      Resolver.AddAlias('bad-alias', './present.js' + #0 + 'zzz');

      MiddleSpecifier := './present.js' + #0 + 'zzz';
      FProbeCalled := False;
      Raised := False;
      FailureMessage := '';
      ResolvedCandidate := 'unset';
      try
        Resolver.Resolve(MiddleSpecifier, EntryPath);
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
          ResolvedCandidate := E.ResolvedCandidatePath;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<Boolean>(FProbeCalled).ToBe(False);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, [MiddleSpecifier]));
      Expect<string>(ResolvedCandidate).ToBe('');

      EndSpecifier := './present.js' + #0;
      FProbeCalled := False;
      Raised := False;
      FailureMessage := '';
      try
        Resolver.Resolve(EndSpecifier, EntryPath);
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<Boolean>(FProbeCalled).ToBe(False);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, [EndSpecifier]));

      FProbeCalled := False;
      Raised := False;
      FailureMessage := '';
      try
        Resolver.Resolve('bad-alias', EntryPath);
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<Boolean>(FProbeCalled).ToBe(False);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, ['bad-alias']));
    finally
      Resolver.Free;
    end;
  finally
    RemoveTempTree(TempDir);
  end;
end;

procedure TModuleResolverTests.TestResolveRefusesSpecifierWithUnpairedSurrogateBeforeProbe;
const
  REPLACEMENT = Char($FFFD);
  SPECIFIERS: array[0..3] of string = ('./present.js' + Char($D800),
    './pre' + Char($DC00) + 'sent.js', Char($DBFF) + './present.js',
    './present.js' + Char($DC00) + Char($D800));
var
  EntryPath, TempDir: string;
  Raised: Boolean;
  Resolver: TTestModuleResolver;
  I: Integer;

  procedure ExpectRefused(const ASpecifier: string);
  begin
    FProbeCalled := False;
    Raised := False;
    try
      Resolver.Resolve(ASpecifier, EntryPath);
    except
      on E: EModuleNotFound do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Boolean>(FProbeCalled).ToBe(False);
  end;

begin
  TempDir := CreateUniqueTempDir('goccia_resolver_surrogate_');
  try
    { the files a conversion that dropped the surrogate, or put U+FFFD in
      its place, would reach }
    WriteUTF8FileText(TempDir + PathDelim + 'present.js', 'export const x = 1;');
    WriteUTF8FileText(TempDir + PathDelim + 'present.js' + REPLACEMENT,
      'export const x = 2;');
    WriteUTF8FileText(TempDir + PathDelim + 'pre' + REPLACEMENT + 'sent.js',
      'export const x = 3;');
    EntryPath := TempDir + PathDelim + 'entry.js';
    Resolver := TTestModuleResolver.Create(TempDir);
    try
      Resolver.ProbeGuard := RecordProbe;
      Resolver.AddAlias('bad-alias', './present.js' + Char($D800));
      for I := 0 to High(SPECIFIERS) do
        ExpectRefused(SPECIFIERS[I]);
      ExpectRefused('bad-alias');
      { a surrogate pair is a character: the specifier is probed }
      FProbeCalled := False;
      try
        Resolver.Resolve('./present-' + Char($D83D) + Char($DE00) + '.js', EntryPath);
      except
        on E: EModuleNotFound do;
      end;
      Expect<Boolean>(FProbeCalled).ToBe(True);
    finally
      Resolver.Free;
    end;
  finally
    RemoveTempTree(TempDir);
  end;
end;

procedure TModuleResolverTests.TestResolveRefusesPackageTargetWithEmbeddedNul;
var
  EntryPath, FailureMessage, ModulesDirectory, TempDir: string;
  Raised: Boolean;
  Resolver: TTestModuleResolver;
begin
  TempDir := CreateUniqueTempDir('goccia_resolver_nul_package_');
  try
    ModulesDirectory := TempDir + PathDelim + 'node_modules' + PathDelim;
    ForceDirectories(ModulesDirectory + 'goodpkg');
    ForceDirectories(ModulesDirectory + 'badpkg');
    WriteUTF8FileText(ModulesDirectory + 'goodpkg' + PathDelim + 'package.json',
      '{"name":"goodpkg","type":"module","exports":{".":"./index.js"}}');
    WriteUTF8FileText(ModulesDirectory + 'goodpkg' + PathDelim + 'index.js',
      'export const g = 1;');
    { The JSON escape names U+0000, so the target the manifest gives is
      ./index.js, a NUL, then zzz. }
    WriteUTF8FileText(ModulesDirectory + 'badpkg' + PathDelim + 'package.json',
      '{"name":"badpkg","type":"module","exports":{".":"./index.js\u0000zzz"}}');
    WriteUTF8FileText(ModulesDirectory + 'badpkg' + PathDelim + 'index.js',
      'export const b = 1;');
    { A manifest with no exports names its entry in main, which no segment
      check sees before the target is probed. }
    ForceDirectories(ModulesDirectory + 'mainpkg');
    WriteUTF8FileText(ModulesDirectory + 'mainpkg' + PathDelim + 'package.json',
      '{"name":"mainpkg","main":"./index.js\u0000zzz"}');
    WriteUTF8FileText(ModulesDirectory + 'mainpkg' + PathDelim + 'index.js',
      'export const m = 1;');
    EntryPath := TempDir + PathDelim + 'entry.js';
    Resolver := TTestModuleResolver.Create(TempDir);
    try
      Resolver.NodeModulesGrant := GrantNodeModules;
      Resolver.ProbeGuard := RecordNulProbe;

      { The same setup resolves a package whose target has no NUL. }
      Expect<Boolean>(Pos('goodpkg' + PathDelim + 'index.js',
        Resolver.Resolve('goodpkg', EntryPath)) > 0).ToBe(True);

      FNulProbed := False;
      Raised := False;
      FailureMessage := '';
      try
        Resolver.Resolve('badpkg', EntryPath);
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<Boolean>(FNulProbed).ToBe(False);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, ['badpkg']));

      FNulProbed := False;
      Raised := False;
      FailureMessage := '';
      try
        Resolver.Resolve('mainpkg', EntryPath);
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<Boolean>(FNulProbed).ToBe(False);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, ['mainpkg']));
    finally
      Resolver.Free;
    end;
  finally
    RemoveTempTree(TempDir);
  end;
end;

procedure TModuleResolverTests.TestFileSystemContentRefusesPathWithEmbeddedNul;
var
  Content: TGocciaModuleContent;
  LastModified: TDateTime;
  NulPath, PresentPath, TempDir: string;
  Provider: TGocciaFileSystemModuleContentProvider;
  Raised: Boolean;
begin
  TempDir := CreateUniqueTempDir('goccia_content_nul_');
  Provider := TGocciaFileSystemModuleContentProvider.Create;
  try
    PresentPath := TempDir + PathDelim + 'present.js';
    WriteUTF8FileText(PresentPath, 'export const x = 1;');
    NulPath := PresentPath + #0 + 'zzz';

    Expect<Boolean>(Provider.Exists(PresentPath)).ToBe(True);
    Expect<Boolean>(Provider.Exists(NulPath)).ToBe(False);
    Expect<Boolean>(Provider.TryGetLastModified(NulPath, LastModified))
      .ToBe(False);

    Raised := False;
    Content := nil;
    try
      Content := Provider.LoadContent(NulPath);
    except
      on EFOpenError do
        Raised := True;
    end;
    Content.Free;
    Expect<Boolean>(Raised).ToBe(True);

    Raised := False;
    try
      Provider.LoadContentBytesBounded(NulPath, 1024);
    except
      on EFOpenError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Provider.Free;
    RemoveTempTree(TempDir);
  end;
end;

procedure TModuleResolverTests.TestAliasTargetIsNamedWithoutProbing;
var
  External: Boolean;
  Resolver: TTestModuleResolver;
  Target: string;
begin
  Resolver := CreateResolver;
  try
    Resolver.AddAlias(MISSING_ALIAS_PREFIX, MISSING_ALIAS_REPLACEMENT);
    FProbeCalled := False;
    Resolver.ProbeGuard := RecordProbe;

    Expect<Boolean>(Resolver.TryAliasTarget(MISSING_ALIAS_SPECIFIER, '',
      Target, External)).ToBe(True);
    Expect<string>(Target).ToBe(Resolver.BaseDirectory +
      MISSING_ALIAS_REPLACEMENT + 'definitely-missing-probe.js');
    Expect<Boolean>(External).ToBe(False);

    Expect<Boolean>(Resolver.TryAliasTarget(MISSING_RELATIVE_SPECIFIER, '',
      Target, External)).ToBe(False);
    Expect<string>(Target).ToBe('');
    Expect<Boolean>(FProbeCalled).ToBe(False);
  finally
    Resolver.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TModuleResolverTests.Create('ModuleResolver'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
