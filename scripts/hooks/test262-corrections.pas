{ Writes source/generated/Goccia.Test262Corrections.inc, which is committed: the test262 corrections (scripts/test262-patches/*.patch, in
  name order) that GocciaTest262Runner applies to its suite, as Goccia.Test262.Corrections records. Each patch is
  base64-encoded, so its bytes reach git exactly as they are in the file, CR included.

    instantfpc scripts/hooks/test262-corrections.pas            writes it when it changed
    instantfpc scripts/hooks/test262-corrections.pas --check    fails when it is out of date }

{$mode delphi}
{$H+}

uses
  base64,
  Classes,
  SysUtils;

const
  PATCH_DIRECTORY = 'scripts/test262-patches';
  INCLUDE_PATH = 'source/generated/Goccia.Test262Corrections.inc';
  ENCODED_LINE_LENGTH = 96;

function FileBytes(const APath: string): RawByteString;
var
  Stream: TMemoryStream;
begin
  Result := '';
  Stream := TMemoryStream.Create;
  try
    Stream.LoadFromFile(APath);
    SetLength(Result, Stream.Size);
    if Length(Result) > 0 then
      Move(Stream.Memory^, Result[1], Length(Result));
  finally
    Stream.Free;
  end;
end;

var
  Names, Lines: TStringList;
  Search: TSearchRec;
  Encoded, Part: string;
  NameIndex, Offset: Integer;
  CheckOnly: Boolean;
begin
  CheckOnly := (ParamCount = 1) and (ParamStr(1) = '--check');
  if (ParamCount > 0) and not CheckOnly then
  begin
    WriteLn(ErrOutput, 'Usage: instantfpc scripts/hooks/test262-corrections.pas [--check]');
    Halt(2);
  end;
  Names := TStringList.Create;
  Lines := TStringList.Create;
  try
    Names.CaseSensitive := True;
    Names.Sorted := True;
    if FindFirst(PATCH_DIRECTORY + '/*.patch', faAnyFile and not faDirectory, Search) = 0 then
      try
        repeat
          Names.Add(Search.Name);
        until FindNext(Search) <> 0;
      finally
        FindClose(Search);
      end;
    Lines.Add('{ Written by scripts/hooks/test262-corrections.pas from ' + PATCH_DIRECTORY + ' }');
    Lines.Add('const');
    Lines.Add('  TEST262_CORRECTION_COUNT = ' + IntToStr(Names.Count) + ';');
    { a Pascal array cannot be empty, so with no patch it holds one empty record }
    if Names.Count = 0 then
      Lines.Add('  TEST262_CORRECTIONS: array[0..0] of TTest262Correction = ((Name: ''''; EncodedPatch: ''''));')
    else
      Lines.Add('  TEST262_CORRECTIONS: array[0..' + IntToStr(Names.Count - 1) + '] of TTest262Correction = (');
    for NameIndex := 0 to Names.Count - 1 do
    begin
      Encoded := EncodeStringBase64(FileBytes(PATCH_DIRECTORY + '/' + Names[NameIndex]));
      Lines.Add('    (Name: ' + QuotedStr(Names[NameIndex]) + '; EncodedPatch:');
      Offset := 1;
      repeat
        Part := '      ''' + Copy(Encoded, Offset, ENCODED_LINE_LENGTH) + '''';
        Inc(Offset, ENCODED_LINE_LENGTH);
        if Offset <= Length(Encoded) then
          Lines.Add(Part + ' +')
        else if NameIndex < Names.Count - 1 then
          Lines.Add(Part + '),')
        else
          Lines.Add(Part + '));');
      until Offset > Length(Encoded);
    end;
    { as the checkout has it on every platform (.gitattributes) }
    Lines.LineBreak := #10;
    if not FileExists(INCLUDE_PATH) or (FileBytes(INCLUDE_PATH) <> Lines.Text) then
    begin
      if CheckOnly then
      begin
        WriteLn(ErrOutput, INCLUDE_PATH, ': out of date (run instantfpc scripts/hooks/test262-corrections.pas)');
        Halt(1);
      end;
      Lines.SaveToFile(INCLUDE_PATH);
      WriteLn('Wrote ', INCLUDE_PATH);
    end;
  finally
    Lines.Free;
    Names.Free;
  end;
end.
