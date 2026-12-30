program Goccia.Sandbox.Modules.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.ModuleResolver,
  Goccia.Sandbox.Modules,
  Goccia.SandboxVirtualFileSystem,
  Goccia.TestSetup;

type
  TControlledClock = class(TSandboxFsClock)
  public
    TimeValue: TDateTime;
    function Now: TDateTime; override;
  end;

  TSandboxModuleTests = class(TTestSuite)
  private
    FClampReports: Integer;
    procedure CountRootClamp(const APath, ABase, ACanonicalPath: string);
    procedure TestBoundedReadRejectsBeforeAccess;
    procedure TestResolveRefusesSpecifierWithEmbeddedNul;
    procedure TestPathAliasMatchesASandboxPath;
  public
    procedure SetupTests; override;
  end;

function TControlledClock.Now: TDateTime;
begin
  Result := TimeValue;
end;

procedure TSandboxModuleTests.SetupTests;
begin
  Test('Oversized module reads fail before accessing or copying sandbox bytes',
    TestBoundedReadRejectsBeforeAccess);
  Test('Sandbox module resolver refuses a specifier or alias target with an embedded NUL',
    TestResolveRefusesSpecifierWithEmbeddedNul);
  Test('An alias for a path matches the sandbox''s own path, not the host''s',
    TestPathAliasMatchesASandboxPath);
end;

procedure TSandboxModuleTests.CountRootClamp(const APath, ABase,
  ACanonicalPath: string);
begin
  Inc(FClampReports);
end;

procedure TSandboxModuleTests.TestBoundedReadRejectsBeforeAccess;
var
  Clock: TControlledClock;
  Fs: TSandboxVirtualFileSystem;
  Provider: TGocciaSandboxModuleContentProvider;
  Bytes, Loaded: TBytes;
  Rejected: Boolean;
begin
  Clock := TControlledClock.Create;
  try
    Clock.TimeValue := 1;
    Fs := TSandboxVirtualFileSystem.Create(1024, Clock);
    try
      SetLength(Bytes, 3);
      Bytes[0] := 0;
      Bytes[1] := 255;
      Bytes[2] := 42;
      Fs.WriteAllBytes('/library.gbc', Bytes);
      Provider := TGocciaSandboxModuleContentProvider.Create(Fs);
      try
        Clock.TimeValue := 2;
        Rejected := False;
        try
          Loaded := Provider.LoadContentBytesBounded('/library.gbc', 2);
        except
          on E: EStreamError do
            Rejected := True;
        end;
        Expect<Boolean>(Rejected).ToBe(True);
        { ReadAllBytes updates access time before allocating its copy. }
        Expect<TDateTime>(Fs.Stat('/library.gbc').AccessedAt).ToBe(1);
        Loaded := Provider.LoadContentBytesBounded('/library.gbc', 3);
        Expect<Integer>(Length(Loaded)).ToBe(3);
        Expect<Integer>(Loaded[0]).ToBe(0);
        Expect<Integer>(Loaded[1]).ToBe(255);
        Expect<Integer>(Loaded[2]).ToBe(42);
        Expect<TDateTime>(Fs.Stat('/library.gbc').AccessedAt).ToBe(2);
      finally
        Provider.Free;
      end;
    finally
      Fs.Free;
    end;
  finally
    Clock.Free;
  end;
end;

procedure TSandboxModuleTests.TestResolveRefusesSpecifierWithEmbeddedNul;
var
  Fs: TSandboxVirtualFileSystem;
  Resolver: TGocciaSandboxModuleResolver;
  FailureMessage, Specifier: string;
  Raised: Boolean;
begin
  Fs := TSandboxVirtualFileSystem.Create(1024);
  try
    Fs.WriteAllText('/key.txt', 'ok');
    Resolver := TGocciaSandboxModuleResolver.Create(Fs, '/');
    try
      Resolver.AddAlias('bad-alias', '/key.txt' + #0 + 'zzz');

      Specifier := '/key.txt' + #0 + 'zzz';
      Raised := False;
      FailureMessage := '';
      try
        Resolver.Resolve(Specifier, '/main.js');
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, [Specifier]));

      Raised := False;
      FailureMessage := '';
      try
        Resolver.Resolve('bad-alias', '/main.js');
      except
        on E: EModuleNotFound do
        begin
          Raised := True;
          FailureMessage := E.Message;
        end;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<string>(FailureMessage).ToBe(
        Format(MODULE_NOT_FOUND_MESSAGE_FORMAT, ['bad-alias']));
    finally
      Resolver.Free;
    end;
  finally
    Fs.Free;
  end;
end;

{ An import map's path keys, as LoadImportMap stores them. On Windows the host
  gives the same specifiers a drive, and everywhere it reads one without an
  importing file from its current directory. }
procedure TSandboxModuleTests.TestPathAliasMatchesASandboxPath;
var
  Fs: TSandboxVirtualFileSystem;
  Resolver: TGocciaSandboxModuleResolver;
begin
  Fs := TSandboxVirtualFileSystem.Create(1024);
  try
    Fs.RootClampCallback := CountRootClamp;
    Fs.MakeDirectory('/lib');
    Fs.WriteAllText('/lib/x.js', 'export default 1;');
    Resolver := TGocciaSandboxModuleResolver.Create(Fs, '/');
    try
      Resolver.AddAlias('/x.js', '/lib/x.js');
      Resolver.AddAlias('/folder/', '/lib/');
      Expect<string>(Resolver.Resolve('./x.js', '/main.js')).ToBe('/lib/x.js');
      Expect<string>(Resolver.Resolve('../x.js', '/lib/y.js')).ToBe('/lib/x.js');
      Expect<string>(Resolver.Resolve('/x.js', '/main.js')).ToBe('/lib/x.js');
      Expect<string>(Resolver.Resolve('./x.js', '')).ToBe('/lib/x.js');
      Expect<string>(Resolver.Resolve('./folder/x.js', '/main.js'))
        .ToBe('/lib/x.js');
      { Compared, not opened: a '..' that stops at the root is no access. }
      Expect<string>(Resolver.Resolve('../../x.js', '/main.js'))
        .ToBe('/lib/x.js');
      Expect<Integer>(FClampReports).ToBe(0);
    finally
      Resolver.Free;
    end;
  finally
    Fs.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSandboxModuleTests.Create('SandboxModules'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
