program Goccia.ScriptLoader.SourceRegistry.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.ScriptLoader.SourceRegistry,
  Goccia.TestSetup,
  Goccia.TextSemantics;

type
  TSourceRegistryTests = class(TTestSuite)
  private
    procedure TestLoadOfRegisteredNameReturnsClone;
    procedure TestLoadAfterFreeStillReturnsClone;
    procedure TestLoadOfUnregisteredFileReadsFromDisk;
    procedure TestRegisteredNameWinsOverDiskFile;
    procedure TestIsRegisteredReflectsRegistration;
    procedure TestRegisterTakesOwnership;
    procedure TestLoadKeepsTheRegisteredText;
  public
    procedure SetupTests; override;
  end;

procedure TSourceRegistryTests.SetupTests;
begin
  Test('Load of a registered name returns a fresh clone',
    TestLoadOfRegisteredNameReturnsClone);
  Test('Cloned source can be freed without affecting subsequent loads',
    TestLoadAfterFreeStillReturnsClone);
  Test('Load of an unregistered name reads from disk',
    TestLoadOfUnregisteredFileReadsFromDisk);
  Test('Registered name takes precedence over disk file',
    TestRegisteredNameWinsOverDiskFile);
  Test('IsRegistered reflects registration state',
    TestIsRegisteredReflectsRegistration);
  Test('Register transfers ownership; destructor frees registered sources',
    TestRegisterTakesOwnership);
  Test('Load keeps the registered text whatever the code page',
    TestLoadKeepsTheRegisteredText);
end;

procedure TSourceRegistryTests.TestLoadOfRegisteredNameReturnsClone;
var
  Registry: TGocciaSourceRegistry;
  Original: TStringList;
  Loaded: TStringList;
begin
  Registry := TGocciaSourceRegistry.Create;
  try
    Original := TStringList.Create;
    Original.Add('const x = 1;');
    Original.Add('const y = 2;');
    Registry.Register('<stdin>', Original);

    Loaded := Registry.Load('<stdin>');
    try
      Expect<Boolean>(Loaded <> Original).ToBe(True);
      Expect<Integer>(Loaded.Count).ToBe(2);
      Expect<string>(Loaded[0]).ToBe('const x = 1;');
      Expect<string>(Loaded[1]).ToBe('const y = 2;');
    finally
      Loaded.Free;
    end;
  finally
    Registry.Free;
  end;
end;

procedure TSourceRegistryTests.TestLoadAfterFreeStillReturnsClone;
var
  Registry: TGocciaSourceRegistry;
  Original: TStringList;
  FirstClone, SecondClone: TStringList;
begin
  Registry := TGocciaSourceRegistry.Create;
  try
    Original := TStringList.Create;
    Original.Add('a');
    Registry.Register('<stdin>', Original);

    FirstClone := Registry.Load('<stdin>');
    FirstClone.Free;

    SecondClone := Registry.Load('<stdin>');
    try
      Expect<Integer>(SecondClone.Count).ToBe(1);
      Expect<string>(SecondClone[0]).ToBe('a');
    finally
      SecondClone.Free;
    end;
  finally
    Registry.Free;
  end;
end;

procedure TSourceRegistryTests.TestLoadOfUnregisteredFileReadsFromDisk;
var
  Registry: TGocciaSourceRegistry;
  TempPath: string;
  TempStream: TFileStream;
  Text: AnsiString;
  Loaded: TStringList;
begin
  TempPath := UniqueTempFileName('goccia-source-registry-');
  Text := 'const v = 42;' + sLineBreak + 'v;';
  TempStream := TFileStream.Create(TempPath, fmCreate);
  try
    TempStream.WriteBuffer(Pointer(Text)^, Length(Text));
  finally
    TempStream.Free;
  end;

  Registry := TGocciaSourceRegistry.Create;
  try
    Loaded := Registry.Load(TempPath);
    try
      Expect<Integer>(Loaded.Count).ToBe(2);
      Expect<string>(Loaded[0]).ToBe('const v = 42;');
      Expect<string>(Loaded[1]).ToBe('v;');
    finally
      Loaded.Free;
    end;
  finally
    Registry.Free;
    DeleteFile(TempPath);
  end;
end;

procedure TSourceRegistryTests.TestRegisteredNameWinsOverDiskFile;
var
  Registry: TGocciaSourceRegistry;
  TempPath: string;
  TempStream: TFileStream;
  DiskText: AnsiString;
  RegisteredSource: TStringList;
  Loaded: TStringList;
begin
  TempPath := UniqueTempFileName('goccia-source-registry-');
  DiskText := 'from-disk';
  TempStream := TFileStream.Create(TempPath, fmCreate);
  try
    TempStream.WriteBuffer(Pointer(DiskText)^, Length(DiskText));
  finally
    TempStream.Free;
  end;

  Registry := TGocciaSourceRegistry.Create;
  try
    RegisteredSource := TStringList.Create;
    RegisteredSource.Add('from-registry');
    Registry.Register(TempPath, RegisteredSource);

    Loaded := Registry.Load(TempPath);
    try
      Expect<Integer>(Loaded.Count).ToBe(1);
      Expect<string>(Loaded[0]).ToBe('from-registry');
    finally
      Loaded.Free;
    end;
  finally
    Registry.Free;
    DeleteFile(TempPath);
  end;
end;

procedure TSourceRegistryTests.TestIsRegisteredReflectsRegistration;
var
  Registry: TGocciaSourceRegistry;
  Source: TStringList;
begin
  Registry := TGocciaSourceRegistry.Create;
  try
    Expect<Boolean>(Registry.IsRegistered('<stdin>')).ToBe(False);

    Source := TStringList.Create;
    Source.Add('x');
    Registry.Register('<stdin>', Source);

    Expect<Boolean>(Registry.IsRegistered('<stdin>')).ToBe(True);
    Expect<Boolean>(Registry.IsRegistered('something-else')).ToBe(False);
  finally
    Registry.Free;
  end;
end;

procedure TSourceRegistryTests.TestRegisterTakesOwnership;
var
  Registry: TGocciaSourceRegistry;
  Source: TStringList;
begin
  Registry := TGocciaSourceRegistry.Create;

  Source := TStringList.Create;
  Source.Add('owned-by-registry');
  Registry.Register('<stdin>', Source);

  // No explicit Source.Free — the registry must free it on Destroy.
  // If ownership leaked, FPC's heap trace would flag this as a leak when
  // run with -gh.
  Registry.Free;

  Expect<Boolean>(True).ToBe(True);
end;

{ A registered stdin source reaches the engine as it was read, even under an
  ASCII system code page, which would turn each of its non-ASCII lines into
  '?'. No shipped program has that code page any more (ADR 0280); the test
  keeps the source independent of it. }
procedure TSourceRegistryTests.TestLoadKeepsTheRegisteredText;
const
  SOURCE_TEXT = 'const s = "'#$00E9#$00FC'";'#10'[s.length];'#10;
var
  Registry: TGocciaSourceRegistry;
  Loaded: TStringList;
  SavedCodePage: TSystemCodePage;
begin
  SavedCodePage := DefaultSystemCodePage;
  DefaultSystemCodePage := CP_ASCII;
  Registry := TGocciaSourceRegistry.Create;
  try
    Registry.Register('<stdin>', CreateFileTextLines(SOURCE_TEXT));
    Loaded := Registry.Load('<stdin>');
    try
      Expect<Integer>(Loaded.Count).ToBe(3);
      Expect<string>(StringListToEngineSourceText(Loaded)).ToBe(SOURCE_TEXT);
    finally
      Loaded.Free;
    end;
  finally
    Registry.Free;
    DefaultSystemCodePage := SavedCodePage;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSourceRegistryTests.Create('ScriptLoader SourceRegistry'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
