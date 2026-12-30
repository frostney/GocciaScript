program Goccia.ScriptLoader.Input.Test;

{$I Goccia.inc}

uses
  Classes,
  Generics.Collections,
  SysUtils,

  TestingPascalLibrary,

  Goccia.ScriptLoader.Input,
  Goccia.TestSetup,
  Goccia.TextSemantics;

type
  TScriptLoaderInputTests = class(TTestSuite)
  private
    procedure TestIsStdinPath;
    procedure TestIsMultifileSeparator;
    procedure TestSplitMultifileSourceSingleSection;
    procedure TestSplitMultifileSourceTwoSections;
    procedure TestSplitMultifileSourceThreeSections;
    procedure TestSplitMultifileSourceLeadingSeparatorDropped;
    procedure TestSplitMultifileSourceTrailingSeparatorDropped;
    procedure TestSplitMultifileSourceConsecutiveSeparatorsDropped;
    procedure TestSplitMultifileSourceKeepsExactText;
    procedure TestSplitMultifileSourceAtLineSeparators;
    procedure TestBuildMultifileSectionNameFile;
    procedure TestBuildMultifileSectionNameStdin;
    procedure TestBuildMultifileSectionNamePreservesExtractFileExt;
    procedure TestIsMultifileSectionName;
    procedure TestMultifileOriginalPath;
    procedure TestMultifileOriginalPathIdempotent;
  public
    procedure SetupTests; override;
  end;

{ A source as the runners read one: its lines joined by LF, as a list that
  keeps the text (CreateFileTextLines). }
function SourceOf(const ALines: array of string): TStringList;
var
  Text: string;
  I: Integer;
begin
  Text := '';
  for I := 0 to High(ALines) do
  begin
    if I > 0 then
      Text := Text + #10;
    Text := Text + ALines[I];
  end;
  Result := CreateFileTextLines(Text);
end;

procedure TScriptLoaderInputTests.SetupTests;
begin
  Test('Is stdin path', TestIsStdinPath);
  Test('IsMultifileSeparator matches only canonical separator',
    TestIsMultifileSeparator);
  Test('SplitMultifileSource returns single section when no separator',
    TestSplitMultifileSourceSingleSection);
  Test('SplitMultifileSource returns two sections separated by ---',
    TestSplitMultifileSourceTwoSections);
  Test('SplitMultifileSource returns three sections',
    TestSplitMultifileSourceThreeSections);
  Test('SplitMultifileSource drops empty leading section',
    TestSplitMultifileSourceLeadingSeparatorDropped);
  Test('SplitMultifileSource drops empty trailing section',
    TestSplitMultifileSourceTrailingSeparatorDropped);
  Test('SplitMultifileSource drops empty sections between consecutive separators',
    TestSplitMultifileSourceConsecutiveSeparatorsDropped);
  Test('SplitMultifileSource keeps each section''s exact text',
    TestSplitMultifileSourceKeepsExactText);
  Test('SplitMultifileSource splits at U+2028 and U+2029 and drops a section of only them',
    TestSplitMultifileSourceAtLineSeparators);
  Test('BuildMultifileSectionName inserts before extension for files',
    TestBuildMultifileSectionNameFile);
  Test('BuildMultifileSectionName appends suffix for extension-less names',
    TestBuildMultifileSectionNameStdin);
  Test('BuildMultifileSectionName preserves ExtractFileExt result',
    TestBuildMultifileSectionNamePreservesExtractFileExt);
  Test('IsMultifileSectionName recognises only the canonical form',
    TestIsMultifileSectionName);
  Test('MultifileOriginalPath strips section marker',
    TestMultifileOriginalPath);
  Test('MultifileOriginalPath is idempotent on non-section names',
    TestMultifileOriginalPathIdempotent);
end;

procedure TScriptLoaderInputTests.TestIsStdinPath;
begin
  Expect<Boolean>(IsStdinPath('-')).ToBe(True);
  Expect<Boolean>(IsStdinPath(' - ')).ToBe(True);
  Expect<Boolean>(IsStdinPath('script.js')).ToBe(False);
end;

procedure TScriptLoaderInputTests.TestIsMultifileSeparator;
begin
  Expect<Boolean>(IsMultifileSeparator('---')).ToBe(True);
  Expect<Boolean>(IsMultifileSeparator('  ---  ')).ToBe(True);
  Expect<Boolean>(IsMultifileSeparator('----')).ToBe(False);
  Expect<Boolean>(IsMultifileSeparator('--- comment')).ToBe(False);
  Expect<Boolean>(IsMultifileSeparator('---abc')).ToBe(False);
  Expect<Boolean>(IsMultifileSeparator('--')).ToBe(False);
  Expect<Boolean>(IsMultifileSeparator('')).ToBe(False);
end;

procedure TScriptLoaderInputTests.TestSplitMultifileSourceSingleSection;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := SourceOf(['const x = 1;', 'const y = 2;']);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(1);
      Expect<Integer>(Sections[0].Count).ToBe(2);
      Expect<string>(Sections[0][0]).ToBe('const x = 1;');
      Expect<string>(Sections[0][1]).ToBe('const y = 2;');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TScriptLoaderInputTests.TestSplitMultifileSourceTwoSections;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := SourceOf(['section A line 1', 'section A line 2', '---', 'section B line 1']);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(2);
      Expect<Integer>(Sections[0].Count).ToBe(2);
      Expect<string>(Sections[0][0]).ToBe('section A line 1');
      Expect<string>(Sections[0][1]).ToBe('section A line 2');
      Expect<Integer>(Sections[1].Count).ToBe(1);
      Expect<string>(Sections[1][0]).ToBe('section B line 1');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TScriptLoaderInputTests.TestSplitMultifileSourceThreeSections;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := SourceOf(['A', '---', 'B', '---', 'C']);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(3);
      Expect<string>(Sections[0][0]).ToBe('A');
      Expect<string>(Sections[1][0]).ToBe('B');
      Expect<string>(Sections[2][0]).ToBe('C');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TScriptLoaderInputTests.TestSplitMultifileSourceLeadingSeparatorDropped;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := SourceOf(['---', 'A', '---', 'B']);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(2);
      Expect<string>(Sections[0][0]).ToBe('A');
      Expect<string>(Sections[1][0]).ToBe('B');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TScriptLoaderInputTests.TestSplitMultifileSourceTrailingSeparatorDropped;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := SourceOf(['A', '---', 'B', '---']);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(2);
      Expect<string>(Sections[0][0]).ToBe('A');
      Expect<string>(Sections[1][0]).ToBe('B');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TScriptLoaderInputTests.TestSplitMultifileSourceConsecutiveSeparatorsDropped;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := SourceOf(['A', '---', '---', 'B']);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(2);
      Expect<string>(Sections[0][0]).ToBe('A');
      Expect<string>(Sections[1][0]).ToBe('B');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

{ Non-ASCII text and CR LF line breaks reach each section's engine text
  unchanged, whatever the system code page (a section's lines do not pass
  through TStringList's AnsiString items). }
procedure TScriptLoaderInputTests.TestSplitMultifileSourceKeepsExactText;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
  SavedCodePage: TSystemCodePage;
begin
  { an ASCII system code page, which would turn every non-ASCII line into '?'
    (no shipped program has one any more, ADR 0280) }
  SavedCodePage := DefaultSystemCodePage;
  DefaultSystemCodePage := CP_ASCII;
  Source := CreateFileTextLines('a = "'#$00E9'";'#13#10'b;'#13#10'---'#13#10 +
    'c = "'#$20AC#$D83D#$DE00'";'#13#10);
  try
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(2);
      Expect<string>(StringListToEngineSourceText(Sections[0]))
        .ToBe('a = "'#$00E9'";'#13#10'b;');
      Expect<string>(StringListToEngineSourceText(Sections[1]))
        .ToBe('c = "'#$20AC#$D83D#$DE00'";'#13#10);
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
    DefaultSystemCodePage := SavedCodePage;
  end;
end;

{ A separator is a line as a position counts lines, so U+2028 and U+2029 end
  it as LF does, and a section that holds only such breaks is empty, as the
  snapshot host counts sections (#2949). }
procedure TScriptLoaderInputTests.TestSplitMultifileSourceAtLineSeparators;
var
  Source: TStringList;
  Sections: TObjectList<TStringList>;
begin
  Source := CreateFileTextLines('A'#$2028'---'#$2029'B'#10'---'#10#$2028#10 +
    '---'#10'C');
  try
    Expect<Boolean>(ContainsMultifileSeparator(Source)).ToBe(True);
    Sections := SplitMultifileSource(Source);
    try
      Expect<Integer>(Sections.Count).ToBe(3);
      Expect<string>(StringListToEngineSourceText(Sections[0])).ToBe('A');
      Expect<string>(StringListToEngineSourceText(Sections[1])).ToBe('B');
      Expect<string>(StringListToEngineSourceText(Sections[2])).ToBe('C');
    finally
      Sections.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TScriptLoaderInputTests.TestBuildMultifileSectionNameFile;
begin
  Expect<string>(BuildMultifileSectionName('/abs/foo.jsx', 1))
    .ToBe('/abs/foo[part1].jsx');
  Expect<string>(BuildMultifileSectionName('/abs/foo.jsx', 2))
    .ToBe('/abs/foo[part2].jsx');
  Expect<string>(BuildMultifileSectionName('foo.js', 3))
    .ToBe('foo[part3].js');
end;

procedure TScriptLoaderInputTests.TestBuildMultifileSectionNameStdin;
begin
  Expect<string>(BuildMultifileSectionName('<stdin>', 1)).ToBe('<stdin>[part1]');
  Expect<string>(BuildMultifileSectionName('<stdin>', 2)).ToBe('<stdin>[part2]');
end;

procedure TScriptLoaderInputTests.TestBuildMultifileSectionNamePreservesExtractFileExt;
begin
  // Sanity check: ExtractFileExt must keep working unchanged on
  // multifile section names so all existing extension-dispatch sites
  // (JSX, .gbc bundler output, module loader) function without
  // per-site updates.
  Expect<string>(LowerCase(ExtractFileExt(BuildMultifileSectionName('foo.jsx', 1))))
    .ToBe('.jsx');
  Expect<string>(LowerCase(ExtractFileExt(BuildMultifileSectionName('foo.js', 5))))
    .ToBe('.js');
  Expect<string>(LowerCase(ExtractFileExt(BuildMultifileSectionName('foo.tsx', 9))))
    .ToBe('.tsx');
end;

procedure TScriptLoaderInputTests.TestIsMultifileSectionName;
begin
  Expect<Boolean>(IsMultifileSectionName('/abs/foo[part1].jsx')).ToBe(True);
  Expect<Boolean>(IsMultifileSectionName('foo[part42].js')).ToBe(True);
  Expect<Boolean>(IsMultifileSectionName('<stdin>[part1]')).ToBe(True);
  Expect<Boolean>(IsMultifileSectionName('/abs/foo.jsx')).ToBe(False);
  Expect<Boolean>(IsMultifileSectionName('foo[part].js')).ToBe(False);
  Expect<Boolean>(IsMultifileSectionName('foo[partABC].js')).ToBe(False);
  Expect<Boolean>(IsMultifileSectionName('<stdin>')).ToBe(False);
end;

procedure TScriptLoaderInputTests.TestMultifileOriginalPath;
begin
  Expect<string>(MultifileOriginalPath('/abs/foo[part2].jsx'))
    .ToBe('/abs/foo.jsx');
  Expect<string>(MultifileOriginalPath('foo[part1].js'))
    .ToBe('foo.js');
  Expect<string>(MultifileOriginalPath('<stdin>[part1]'))
    .ToBe('<stdin>');
end;

procedure TScriptLoaderInputTests.TestMultifileOriginalPathIdempotent;
begin
  Expect<string>(MultifileOriginalPath('/abs/foo.jsx'))
    .ToBe('/abs/foo.jsx');
  Expect<string>(MultifileOriginalPath('<stdin>'))
    .ToBe('<stdin>');
  Expect<string>(MultifileOriginalPath('foo.js'))
    .ToBe('foo.js');
end;

begin
  TestRunnerProgram.AddSuite(TScriptLoaderInputTests.Create('ScriptLoader Input'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
