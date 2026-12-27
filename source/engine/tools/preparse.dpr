program preparse;

{ Checks Goccia.PreParse (a development tool, not part of the engine build).
    preparse --t262 DIR [PREFIX...]   every test262 test under DIR/test: rejected exactly when its front matter
                                      says negative phase parse; modes as scripts/engine/run262.py (a strict run
                                      puts "use strict"; and a newline in front)
    preparse [--module] FILE...       pre-parses each file and prints its error, if any
    preparse --bench [--module] FILE  times the pre-parser over the file (best of 5)
    preparse --list LISTFILE          per listed file "SM path": S / M the file pre-parses as a Script / Module,
                                      lowercase if not (as scripts' v8check.js prints for V8)
    preparse --dump LISTFILE          per listed file "G path" (G: S a Script, T a strict Script, M a Module) the
                                      pre-parser's whole result: its error with its offset, or every function record
                                      and the free names of each, to compare two builds of the pre-parser }

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, Math, Goccia.Core, Goccia.VM, Goccia.Engine, Goccia.Scan, Goccia.PreParse;

function ReadFileText(const FN: string): UnicodeString;
var FS: TFileStream; Raw: RawByteString;
begin
  FS := TFileStream.Create(FN, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Raw, FS.Size);
    if FS.Size > 0 then FS.ReadBuffer(Raw[1], FS.Size);
  finally
    FS.Free;
  end;
  if (Length(Raw) >= 3) and (Raw[1] = #$EF) and (Raw[2] = #$BB) and (Raw[3] = #$BF) then Delete(Raw, 1, 3);
  Result := UTF8Decode(Raw);
end;

var
  Files, Runs, FalseRejects, FalseAccepts: Integer;

procedure FindFiles(const Dir: string; L: TStringList);
var SR: TSearchRec;
begin
  if FindFirst(Dir + '/*', faAnyFile, SR) = 0 then
  begin
    repeat
      if (SR.Name = '.') or (SR.Name = '..') then Continue;
      if (SR.Attr and faDirectory) <> 0 then FindFiles(Dir + '/' + SR.Name, L)
      else if (ExtractFileExt(SR.Name) = '.js') and (Pos('_FIXTURE', SR.Name) = 0) then L.Add(Dir + '/' + SR.Name);
    until FindNext(SR) <> 0;
    FindClose(SR);
  end;
end;

procedure CheckOne(const Rel: string; const Src: UnicodeString; Module, Strict, ExpectReject: Boolean);
var Msg: string; Line, Col: Integer; Ok: Boolean; Text: UnicodeString; Mode: string;
begin
  Inc(Runs);
  if Strict and not Module then Text := '"use strict";'#10 + Src else Text := Src;
  if Module then Ok := PreParseSource(Text, pgModule, True, Msg, Line, Col)
  else Ok := PreParseSource(Text, pgScript, False, Msg, Line, Col);
  if Module then Mode := 'module' else if Strict then Mode := 'strict' else Mode := 'sloppy';
  if Ok and ExpectReject then
  begin
    Inc(FalseAccepts);
    WriteLn('ACCEPT ', Mode, ' ', Rel);
  end
  else if not Ok and not ExpectReject then
  begin
    Inc(FalseRejects);
    WriteLn('REJECT ', Mode, ' ', Rel, ' ', Line, ':', Col, ' ', Msg);
  end;
end;

procedure Test262(const Dir: string; Prefixes: TStringList);
var L: TStringList; I, J, A, B: Integer; Src: UnicodeString; Meta, Rel: string; Neg, Module, Raw, OnlyStrict,
  NoStrict, Keep: Boolean; Flags: string;
begin
  L := TStringList.Create;
  FindFiles(Dir + '/test', L);
  L.Sort;
  for I := 0 to L.Count - 1 do
  begin
    Rel := Copy(L[I], Length(Dir) + 7, MaxInt);
    if Prefixes.Count > 0 then
    begin
      Keep := False;
      for J := 0 to Prefixes.Count - 1 do
        if Copy(Rel, 1, Length(Prefixes[J])) = Prefixes[J] then Keep := True;
      if not Keep then Continue;
    end;
    Src := ReadFileText(L[I]);
    A := Pos('/*---', Src);
    B := Pos('---*/', Src);
    if (A > 0) and (B > A) then Meta := UTF8Encode(Copy(Src, A, B - A)) else Meta := '';
    Neg := (Pos('negative:', Meta) > 0) and (Pos('phase: parse', Meta) > 0);
    J := Pos('flags:', Meta);
    Flags := '';
    if J > 0 then
    begin
      Flags := Copy(Meta, J, MaxInt);
      if Pos('[', Copy(Flags, 1, Pos(#10, Flags))) > 0 then Flags := Copy(Flags, 1, Pos(#10, Flags))
      else
      begin
        { a YAML block list: the following lines that start with spaces and a dash }
        Flags := Copy(Flags, Pos(#10, Flags) + 1, MaxInt);
        A := 1;
        while (A < Length(Flags)) and ((Flags[A] = ' ') or (Flags[A] = '-')) do
        begin
          while (A <= Length(Flags)) and (Flags[A] <> #10) do Inc(A);
          Inc(A);
        end;
        Flags := Copy(Flags, 1, A);
      end;
    end;
    Module := Pos('module', Flags) > 0;
    Raw := Pos('raw', Flags) > 0;
    OnlyStrict := Pos('onlyStrict', Flags) > 0;
    NoStrict := Pos('noStrict', Flags) > 0;
    Inc(Files);
    if Module then CheckOne(Rel, Src, True, True, Neg)
    else if Raw or NoStrict then CheckOne(Rel, Src, False, False, Neg)
    else if OnlyStrict then CheckOne(Rel, Src, False, True, Neg)
    else
    begin
      CheckOne(Rel, Src, False, False, Neg);
      CheckOne(Rel, Src, False, True, Neg);
    end;
  end;
  L.Free;
  WriteLn(Format('files %d, runs %d, false rejects %d, false accepts %d', [Files, Runs, FalseRejects, FalseAccepts]));
end;

{ --lazystats FILE: why functions are not compiled lazily (counts and source size of the outermost such function
  per reason, the size counted once per reason) }
procedure LazyStats(const Src: UnicodeString);
const Names: array[0..9] of string = ('expression body', 'method/accessor/ctor', 'field/static block',
  'direct eval in it', 'eval inside', 'in eval scope', 'in with', 'private name', 'arrow super/new.target/arguments',
  'eligible');
var P: TPreParser; I, J, K: Integer; Cnt, Size: array[0..9] of Int64; F: TFuncFlags; CoverEnd: array[0..9] of Integer;
begin
  P := TPreParser.Create(PWideChar(Src), Length(Src), pgScript, False);
  P.ParseProgram;
  FillChar(Cnt, SizeOf(Cnt), 0);
  FillChar(Size, SizeOf(Size), 0);
  FillChar(CoverEnd, SizeOf(CoverEnd), 0);
  for I := 0 to P.FuncCount - 1 do
  begin
    F := P.Funcs[I].Flags;
    if P.Funcs[I].BodyStart < 0 then K := 0
    else if F * [ffMethod, ffGetter, ffSetter, ffClassCtor] <> [] then K := 1
    else if F * [ffFieldInit, ffStaticBlock] <> [] then K := 2
    else if ffDirectEval in F then K := 3
    else if ffInnerEval in F then K := 4
    else if ffEvalScope in F then K := 5
    else if ffInWith in F then K := 6
    else if ffPrivateRef in F then K := 7
    else if (ffArrow in F) and (F * [ffSuperProp, ffSuperCall, ffNewTarget, ffUsesArguments] <> []) then K := 8
    else K := 9;
    Inc(Cnt[K]);
    if P.Funcs[I].Start >= CoverEnd[K] then
    begin
      Inc(Size[K], P.Funcs[I].Stop - P.Funcs[I].Start);
      CoverEnd[K] := P.Funcs[I].Stop;
    end;
  end;
  for J := 0 to 9 do WriteLn(Format('%-34s %7d functions %9d chars', [Names[J], Cnt[J], Size[J]]));
  P.Free;
end;

procedure Dump(const FN: string; G: TParseGoal; Strict: Boolean);
var P: TPreParser; Src: UnicodeString; I, J: Integer; Fl: TFuncFlag; Line: string;
begin
  try
    Src := ReadFileText(FN);
  except
    WriteLn(FN, ' unreadable');
    Exit;
  end;
  P := TPreParser.Create(PWideChar(Src), Length(Src), G, Strict);
  try
    try
      P.ParseProgram;
      WriteLn(FN, ' ok ', P.FuncCount, ' functions ', P.FreeCount, ' free names');
      for I := 0 to P.FuncCount - 1 do
        with P.Funcs[I] do
        begin
          Line := Format('  %d: %d-%d body %d container %d-%d params %d flags', [I, Start, Stop, BodyStart, CStart,
            CStop, ParamCount]);
          for Fl := Low(TFuncFlag) to High(TFuncFlag) do
            if Fl in Flags then Line := Line + ' ' + IntToStr(Ord(Fl));
          if Name <> nil then Line := Line + ' name ' + UTF8Encode(StrToUnicode(Name));
          Line := Line + ' free';
          for J := FreeStart to FreeStart + FreeCount - 1 do Line := Line + ' ' + UTF8Encode(StrToUnicode(P.FreeNames[J]));
          WriteLn(Line);
        end;
    except
      on E: EScanError do WriteLn(FN, ' error ', E.Pos, ' ', E.Message);
    end;
  finally
    P.Free;
  end;
end;

procedure Bench(const FN: string; Module: Boolean);
var Src: UnicodeString; R: Integer; T0, Best: QWord; P: TPreParser; G: TParseGoal;
begin
  Src := ReadFileText(FN);
  if Module then G := pgModule else G := pgScript;
  Best := High(QWord);
  for R := 1 to 5 do
  begin
    T0 := GetTickCount64;
    P := TPreParser.Create(PWideChar(Src), Length(Src), G, False);
    try
      P.ParseProgram;
    finally
      if R = 5 then WriteLn(Format('%s: %d functions, %d free names', [ExtractFileName(FN), P.FuncCount, P.FreeCount]));
      P.Free;
    end;
    Best := Min(Best, GetTickCount64 - T0);
  end;
  WriteLn(Format('%s: %d chars, pre-parse %d ms (best of 5)', [ExtractFileName(FN), Length(Src), Best]));
end;

var I: Integer; Module, DoBench: Boolean; Msg, Msg2, Tag: string; Src: UnicodeString; Line, Col: Integer; Prefixes: TStringList; G: TParseGoal;
begin
  EngineInit;
  PreParseRegExpCheck := RegExpValidateHook;
  Module := False;
  DoBench := False;
  if (ParamCount >= 2) and (ParamStr(1) = '--lazystats') then
  begin
    Src := ReadFileText(ParamStr(2));
    LazyStats(Src);
    Exit;
  end;
  if (ParamCount >= 2) and (ParamStr(1) = '--list') then
  begin
    Prefixes := TStringList.Create;
    Prefixes.LoadFromFile(ParamStr(2));
    for I := 0 to Prefixes.Count - 1 do
    begin
      if Prefixes[I] = '' then Continue;
      try
        Src := ReadFileText(Prefixes[I]);
      except
        Continue;
      end;
      if PreParseSource(Src, pgScript, False, Msg, Line, Col) then Tag := 'S' else Tag := 's';
      if PreParseSource(Src, pgModule, True, Msg2, Line, Col) then Tag := Tag + 'M' else Tag := Tag + 'm';
      WriteLn(Tag, ' ', Prefixes[I], ' | ', Msg, ' | ', Msg2);
    end;
    Exit;
  end;
  if (ParamCount >= 2) and (ParamStr(1) = '--dump') then
  begin
    Prefixes := TStringList.Create;
    Prefixes.LoadFromFile(ParamStr(2));
    for I := 0 to Prefixes.Count - 1 do
      if Length(Prefixes[I]) > 2 then
        case Prefixes[I][1] of
          'S': Dump(Copy(Prefixes[I], 3, MaxInt), pgScript, False);
          'T': Dump(Copy(Prefixes[I], 3, MaxInt), pgScript, True);
          'M': Dump(Copy(Prefixes[I], 3, MaxInt), pgModule, True);
        end;
    Exit;
  end;
  if (ParamCount >= 2) and (ParamStr(1) = '--t262') then
  begin
    Prefixes := TStringList.Create;
    for I := 3 to ParamCount do Prefixes.Add(ParamStr(I));
    Test262(ParamStr(2), Prefixes);
    Exit;
  end;
  for I := 1 to ParamCount do
    if ParamStr(I) = '--module' then Module := True
    else if ParamStr(I) = '--bench' then DoBench := True
    else if DoBench then Bench(ParamStr(I), Module)
    else
    begin
      if Module then G := pgModule else G := pgScript;
      if PreParseSource(ReadFileText(ParamStr(I)), G, False, Msg, Line, Col) then WriteLn(ParamStr(I), ': ok')
      else WriteLn(ParamStr(I), ':', Line, ':', Col, ': ', Msg);
    end;
end.
