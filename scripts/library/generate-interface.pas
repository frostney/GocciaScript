#!/usr/bin/env -Sinstantfpc\_-B\_"--set-cache=./build/instantfpc\_cache"
{ Writes what follows from the definition of libgoccia's C interface, source/library/goccia.interface
  (docs/contributing/library-interface.md):

    source/library/goccia.h                      what a host includes
    source/generated/Goccia.LibraryInterface.inc the same constants and types for GocciaLibrary.dpr
    source/generated/Goccia.LibraryExports.inc   the exported functions. Those that return a status are written here
                                                 whole: each checks and converts its parameters, turns an exception into
                                                 a status, and calls the Do routine of GocciaLibrary.dpr that does its
                                                 work. The others are declared, for GocciaLibrary.dpr to write
    docs/libgoccia-reference.md                  the same as goccia.h for a reader, with links

    ./scripts/library/generate-interface.pas            writes the ones that changed
    ./scripts/library/generate-interface.pas --check    fails when one is out of date

  Run it from the repository root. lwpt also runs it before every build (lwpt.toml). }

{$mode delphi}
{$H+}

uses
  Classes,
  StrUtils,
  SysUtils;

const
  DEFINITION = 'source/library/goccia.interface';
  HEADER_FILE = 'source/library/goccia.h';
  PASCAL_FILE = 'source/generated/Goccia.LibraryInterface.inc';
  EXPORTS_FILE = 'source/generated/Goccia.LibraryExports.inc';
  REFERENCE_FILE = 'docs/libgoccia-reference.md';
  LINE_WIDTH = 110;

type
  EDefinition = class(Exception);

  { how a type of the definition is written as one parameter, or as two when it has a length }
  TTypeRow = record
    Name, C, Pascal: string;
    { the suffix of the parameter that says how long it is }
    Extent: string;
    { what the function's body gets, when that is not the parameter itself, and the routines of GocciaLibrary.dpr that
      make it from a parameter and give one back }
    Body, Take, Give: string;
  end;

  TParameter = record
    Name, TypeName: string;
    IsOut, MayBeNull: Boolean;
  end;

  TItemKind = (ikSection, ikConstant, ikEnum, ikHandle, ikStruct, ikOpaque, ikCallback, ikFunction);

  TMember = record
    Name, Value, Note: string;
  end;

  TItem = class
  public
    Kind: TItemKind;
    Name, Returns, Prefix, Value: string;
    AnyThread: Boolean;
    { a ticket of goccia_make_stoppable is for one such call }
    Stoppable: Boolean;
    Notes: TStringList;
    Parameters: array of TParameter;
    Members: array of TMember;
    constructor Create(const AKind: TItemKind; const AName: string);
    destructor Destroy; override;
  end;

const
  { `out T` is a pointer to what T is; a type with an extent gives the pointer and the length }
  TYPES: array[0..22] of TTypeRow = (
    (Name: 'bool'; C: 'int32_t '; Pascal: 'Int32'; Extent: ''; Body: 'Boolean'; Take: 'TakeBoolean'; Give: 'Ord'),
    (Name: 'int32'; C: 'int32_t '; Pascal: 'Int32'),
    (Name: 'uint32'; C: 'uint32_t '; Pascal: 'UInt32'),
    (Name: 'int64'; C: 'int64_t '; Pascal: 'Int64'),
    (Name: 'uint64'; C: 'uint64_t '; Pascal: 'UInt64'),
    (Name: 'double'; C: 'double '; Pascal: 'Double'),
    (Name: 'size'; C: 'size_t '; Pascal: 'PtrUInt'),
    (Name: 'pointer'; C: 'void *'; Pascal: 'Pointer'),
    (Name: 'const-pointer'; C: 'const void *'; Pascal: 'Pointer'),
    (Name: 'text'; C: 'const char *'; Pascal: 'PAnsiChar'; Extent: '_length'; Body: 'UnicodeString'; Take: 'TakeText';
      Give: 'GiveText'),
    { empty text gives NULL }
    (Name: 'text-or-null'; C: 'const char *'; Pascal: 'PAnsiChar'; Extent: '_length'; Body: 'UnicodeString'; Take: '';
      Give: 'GiveTextOrNull'),
    (Name: 'utf16'; C: 'const uint16_t *'; Pascal: 'PWord'; Extent: '_length'; Body: 'UnicodeString';
      Take: 'TakeCodeUnits'; Give: 'GiveCodeUnits'),
    (Name: 'bytes'; C: 'const uint8_t *'; Pascal: 'PByte'; Extent: '_length'; Body: 'TBytes'; Take: 'TakeBytes';
      Give: 'GiveBytes'),
    (Name: 'values'; C: 'const goccia_value *'; Pascal: 'PGocciaLibraryValue'; Extent: '_count';
      Body: 'array of TGocciaLibraryValue'; Take: 'TakeValues'),
    (Name: 'value-pointer'; C: 'const goccia_value *'; Pascal: 'PGocciaLibraryValue'),
    (Name: 'const-config'; C: 'const goccia_config *'; Pascal: 'TGocciaLibraryConfig'),
    (Name: 'config'; C: 'goccia_config *'; Pascal: 'TGocciaLibraryConfig'),
    (Name: 'const-error-object'; C: 'const goccia_error *'; Pascal: 'TGocciaLibraryError'),
    (Name: 'error-object'; C: 'goccia_error *'; Pascal: 'TGocciaLibraryError'),
    { what a function gives back itself }
    (Name: 'nothing'; C: 'void '; Pascal: ''),
    (Name: 'static-text'; C: 'const char *'; Pascal: 'PAnsiChar'),
    (Name: 'status'; C: 'goccia_status '; Pascal: 'TGocciaLibraryStatus'),
    (Name: 'value'; C: 'goccia_value '; Pascal: 'TGocciaLibraryValue'));

var
  Items: TList;
  About: TStringList;
  Version, Level: string;

constructor TItem.Create(const AKind: TItemKind; const AName: string);
begin
  inherited Create;
  Kind := AKind;
  Name := AName;
  Notes := TStringList.Create;
end;

destructor TItem.Destroy;
begin
  Notes.Free;
  inherited Destroy;
end;

function ItemAt(const AIndex: Integer): TItem;
begin
  Result := TItem(Items[AIndex]);
end;

{ goccia_promise_new as GocciaPromiseNew }
function PascalWord(const AName: string): string;
var
  Part: string;
begin
  Result := '';
  for Part in SplitString(AName, '_') do
    if Part <> '' then
      Result := Result + UpCase(Part[1]) + Copy(Part, 2, MaxInt);
end;

function PascalType(const AName: string): string;
begin
  Result := 'TGocciaLibrary' + PascalWord(AName);
end;

{ ---- reading ---- }

procedure Fail(const ALine: Integer; const AMessage: string);
begin
  raise EDefinition.CreateFmt('%s(%d) Error: %s', [DEFINITION, ALine, AMessage]);
end;

function FindItem(const AName: string; const AKinds: array of TItemKind): TItem;
var
  I: Integer;
  Kind: TItemKind;
begin
  for I := 0 to Items.Count - 1 do
    if ItemAt(I).Name = AName then
      for Kind in AKinds do
        if ItemAt(I).Kind = Kind then
          Exit(ItemAt(I));
  Result := nil;
end;

function TypeRow(const AName: string; out ARow: TTypeRow): Boolean;
var
  Item: TItem;
  Row: TTypeRow;
begin
  for Row in TYPES do
    if Row.Name = AName then
    begin
      ARow := Row;
      Exit(True);
    end;
  Item := FindItem(AName, [ikEnum, ikHandle]);
  if Item = nil then
    if StartsStr('callback ', AName) then
      Item := FindItem(Copy(AName, 10, MaxInt), [ikCallback]);
  Result := Item <> nil;
  if not Result then
    Exit;
  ARow := Default(TTypeRow);
  ARow.Name := AName;
  ARow.C := 'goccia_' + Item.Name + ' ';
  ARow.Pascal := PascalType(Item.Name);
end;

{ AText by value and ARest by var: a caller cuts pieces off one variable }
function SplitAt(AText: string; const ASeparator: string; var ARest: string): string;
var
  At: Integer;
begin
  At := Pos(ASeparator, AText);
  if At = 0 then
  begin
    ARest := '';
    Exit(Trim(AText));
  end;
  Result := Trim(Copy(AText, 1, At - 1));
  ARest := Trim(Copy(AText, At + Length(ASeparator), MaxInt));
end;

{ the words after an item's name: `returns T`, `any-thread`, `stoppable`, `prefix P` }
procedure ReadModifiers(const AItem: TItem; const AText: string; const ALine: Integer);
var
  Words: TStringArray;
  I: Integer;
begin
  Words := SplitString(AText, ' ');
  I := 0;
  while I < Length(Words) do
  begin
    if Words[I] = 'any-thread' then
      AItem.AnyThread := True
    else if Words[I] = 'stoppable' then
      AItem.Stoppable := True
    else if (Words[I] = 'returns') and (I < High(Words)) then
    begin
      Inc(I);
      AItem.Returns := Words[I];
    end
    else if (Words[I] = 'prefix') and (I < High(Words)) then
    begin
      Inc(I);
      AItem.Prefix := Words[I];
    end
    else if Words[I] <> '' then
      Fail(ALine, 'what is "' + Words[I] + '"?');
    Inc(I);
  end;
end;

procedure ReadParameter(const AItem: TItem; const AText: string; const ALine: Integer);
var
  Parameter: TParameter;
  Row: TTypeRow;
begin
  Parameter := Default(TParameter);
  Parameter.Name := SplitAt(AText, ':', Parameter.TypeName);
  if StartsStr('out ', Parameter.TypeName) then
  begin
    Parameter.IsOut := True;
    Parameter.TypeName := Trim(Copy(Parameter.TypeName, 5, MaxInt));
  end;
  if EndsStr('?', Parameter.TypeName) then
  begin
    Parameter.MayBeNull := True;
    SetLength(Parameter.TypeName, Length(Parameter.TypeName) - 1);
  end;
  if not TypeRow(Parameter.TypeName, Row) then
    Fail(ALine, 'no type "' + Parameter.TypeName + '"');
  SetLength(AItem.Parameters, Length(AItem.Parameters) + 1);
  AItem.Parameters[High(AItem.Parameters)] := Parameter;
end;

procedure ReadMember(const AItem: TItem; const AText: string; const ALine: Integer);
var
  Member: TMember;
  Rest: string;
  Value: Integer;
begin
  Member.Name := SplitAt(AText, '=', Rest);
  Member.Value := SplitAt(Rest, '|', Member.Note);
  { C and Pascal write another base than ten in ways of their own }
  if not TryStrToInt(Member.Value, Value) or (IntToStr(Value) <> Member.Value) then
    Fail(ALine, 'a member needs a decimal number');
  if (AItem.Members <> nil) and (Value <= StrToInt(AItem.Members[High(AItem.Members)].Value)) then
    Fail(ALine, 'the members'' numbers have to go up');
  SetLength(AItem.Members, Length(AItem.Members) + 1);
  AItem.Members[High(AItem.Members)] := Member;
end;

{ a line that begins an item or sets something for all of it; False when it belongs to the item before it }
function ReadHead(const ALine: string; const ANumber: Integer; var AItem: TItem; var ANotes: TStringList): Boolean;
const
  KINDS: array[TItemKind] of string = ('section', 'constant', 'enum', 'handle', 'struct', 'opaque', 'callback',
    'function');
var
  Head, Rest, Name: string;
  Kind: TItemKind;
begin
  { a parameter can have one of these names too }
  if Pos(' : ', ALine) > 0 then
    Exit(False);
  Result := True;
  Head := SplitAt(ALine, ' ', Rest);
  if Head = 'interface' then
    Version := Rest
  else if Head = 'level' then
    Level := Rest
  else if ALine = 'about' then
    ANotes := About
  else
  begin
    for Kind := Low(TItemKind) to High(TItemKind) do
      if KINDS[Kind] = Head then
      begin
        if Kind = ikSection then
          Name := Rest
        else
          Name := SplitAt(Rest, ' ', Rest);
        if (Kind = ikFunction) and not StartsStr('goccia_', Name) then
          Fail(ANumber, 'a function''s name begins with goccia_');
        AItem := TItem.Create(Kind, Name);
        ANotes := AItem.Notes;
        case Kind of
          ikFunction, ikCallback, ikEnum:
          begin
            AItem.Prefix := 'GOCCIA_' + UpperCase(Name) + '_';
            AItem.Returns := 'status';
            ReadModifiers(AItem, Rest, ANumber);
          end;
          ikConstant: AItem.Returns := SplitAt(Rest, '=', AItem.Value);
          ikHandle:
            if Rest <> 'uint64' then
              Fail(ANumber, 'a handle is a uint64');
        end;
        Items.Add(AItem);
        Exit;
      end;
    Exit(False);
  end;
end;

procedure ReadDefinition;
var
  Lines, Notes: TStringList;
  Item: TItem;
  I: Integer;
  Line: string;
begin
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DEFINITION);
    Item := nil;
    Notes := nil;
    for I := 0 to Lines.Count - 1 do
    begin
      Line := TrimRight(Lines[I]);
      if (Line = '') or (Line[1] = '#') then
        Continue;
      if Line[1] = '|' then
      begin
        if Notes = nil then
          Fail(I + 1, 'a comment on nothing');
        { further lines of a list's point keep their indent }
        Delete(Line, 1, 1);
        if (Line <> '') and (Line[1] = ' ') then
          Delete(Line, 1, 1);
        Notes.Add(Line);
      end
      else if not ReadHead(Line, I + 1, Item, Notes) then
      begin
        if Item = nil then
          Fail(I + 1, 'expected an item');
        case Item.Kind of
          ikEnum: ReadMember(Item, Line, I + 1);
          ikFunction, ikCallback: ReadParameter(Item, Line, I + 1);
        else
          Fail(I + 1, 'what is this line?');
        end;
      end;
    end;
  finally
    Lines.Free;
  end;
end;

{ the names of a C program are one space, apart from the parameters }
procedure CheckNames;
var
  Names: TStringList;
  I, K: Integer;

  procedure Take(const AName: string);
  begin
    if Names.IndexOf(AName) >= 0 then
      raise EDefinition.Create(DEFINITION + ' Error: two things are called ' + AName);
    Names.Add(AName);
  end;

begin
  Names := TStringList.Create;
  try
    Names.CaseSensitive := True;
    for I := 0 to Items.Count - 1 do
      case ItemAt(I).Kind of
        ikSection:;
        ikFunction: Take(ItemAt(I).Name);
        ikConstant: Take('GOCCIA_' + ItemAt(I).Name);
      else
        Take('goccia_' + ItemAt(I).Name);
        for K := 0 to High(ItemAt(I).Members) do
          Take(ItemAt(I).Prefix + ItemAt(I).Members[K].Name);
      end;
  finally
    Names.Free;
  end;
end;

{ ---- what a function's parameters are, the error that ends them included ---- }

function TakesError(const AItem: TItem): Boolean;
begin
  Result := (AItem.Returns = 'status') and not AItem.AnyThread and (AItem.Name <> 'goccia_error_status');
end;

function ParameterList(const AItem: TItem; const AForPascal: Boolean): TStringList;
var
  Parameter: TParameter;
  Row: TTypeRow;
  Name, C, Pascal: string;
begin
  Result := TStringList.Create;
  for Parameter in AItem.Parameters do
  begin
    TypeRow(Parameter.TypeName, Row);
    Name := Parameter.Name;
    C := Row.C;
    Pascal := Row.Pascal;
    if Parameter.IsOut then
    begin
      { text that is given is the host's, to free }
      if Row.Extent <> '' then
        C := StringReplace(C, 'const ', '', []);
      if EndsStr('*', C) then
        C := C + '*'
      else
        C := TrimRight(C) + ' *';
      if Pascal = 'Pointer' then
        Pascal := 'PPointer'
      else
        Pascal := 'P' + IfThen(Pascal[1] = 'T', Copy(Pascal, 2, MaxInt), Pascal);
    end;
    if AForPascal then
      Result.Add('A' + PascalWord(Name) + ': ' + Pascal)
    else
      Result.Add(C + Name);
    if Row.Extent = '' then
      Continue;
    if AForPascal then
      Result.Add('A' + PascalWord(Name + Row.Extent) + ': ' + IfThen(Parameter.IsOut, 'PPtrUInt', 'PtrUInt'))
    else
      Result.Add(IfThen(Parameter.IsOut, 'size_t *', 'size_t ') + Name + Row.Extent);
  end;
  if TakesError(AItem) then
    if AForPascal then
      Result.Add('AError: PGocciaLibraryError')
    else
      Result.Add('goccia_error **error');
end;

{ AHead(first, second, ...)ATail over as many lines as it takes }
procedure AddCall(const AOutput: TStringList; const AHead, ASeparator, ATail: string; const AParameters: TStringList;
  const AIndent: Integer);
var
  Line, Next: string;
  I: Integer;
begin
  Line := AHead + '(';
  for I := 0 to AParameters.Count - 1 do
  begin
    Next := AParameters[I] + IfThen(I < AParameters.Count - 1, ASeparator, ')' + ATail);
    if Length(Line) + 1 + Length(Next) > LINE_WIDTH then
    begin
      AOutput.Add(Line);
      Line := StringOfChar(' ', AIndent) + Next;
    end
    else
      Line := Line + IfThen(I > 0, ' ', '') + Next;
  end;
  if AParameters.Count = 0 then
    Line := Line + IfThen(ASeparator = ',', 'void', '') + ')' + ATail;
  AOutput.Add(Line);
end;

{ ---- goccia.h ---- }

procedure AddComment(const AOutput, ANotes: TStringList);
var
  I: Integer;
begin
  for I := 0 to ANotes.Count - 1 do
    AOutput.Add(TrimRight(IfThen(I = 0, '/* ', '   ') + ANotes[I]) + IfThen(I = ANotes.Count - 1, ' */', ''));
end;

procedure AddEnum(const AOutput: TStringList; const AItem: TItem);
var
  Member: TMember;
  Line: string;
begin
  AOutput.Add('typedef int32_t goccia_' + AItem.Name + ';');
  for Member in AItem.Members do
  begin
    Line := '#define ' + AItem.Prefix + Member.Name + ' ' + Member.Value;
    if Member.Note <> '' then
      Line := Line + ' /* ' + Member.Note + ' */';
    AOutput.Add(Line);
  end;
end;

{ AForReader leaves out the two words that only a compiler needs in front of a function's name }
procedure AddFunction(const AOutput: TStringList; const AItem: TItem; const AForReader: Boolean);
var
  Parameters: TStringList;
  Row: TTypeRow;
begin
  TypeRow(AItem.Returns, Row);
  Parameters := ParameterList(AItem, False);
  try
    if AItem.Kind = ikCallback then
      AddCall(AOutput, 'typedef ' + Row.C + '(GOCCIA_CALL *goccia_' + AItem.Name + ')', ',', ';', Parameters, 4)
    else
      AddCall(AOutput, IfThen(AForReader, Row.C, 'GOCCIA_API ' + Row.C + 'GOCCIA_CALL ') + AItem.Name, ',', ';', Parameters,
        4);
  finally
    Parameters.Free;
  end;
end;

procedure AddDeclaration(const AOutput: TStringList; const AItem: TItem; const AForReader: Boolean);
begin
  case AItem.Kind of
    ikConstant: AOutput.Add('#define GOCCIA_' + AItem.Name + ' ' + IfThen(AItem.Value = 'interface', Version,
        IfThen(AItem.Value = 'level', Level, AItem.Value)));
    ikEnum: AddEnum(AOutput, AItem);
    ikHandle: AOutput.Add('typedef uint64_t goccia_' + AItem.Name + ';');
    ikStruct:
    begin
      AOutput.Add('typedef struct goccia_' + AItem.Name + ' {');
      AOutput.Add('  uint64_t private_a, private_b;');
      AOutput.Add('} goccia_' + AItem.Name + ';');
    end;
    ikOpaque: AOutput.Add('typedef struct goccia_' + AItem.Name + ' goccia_' + AItem.Name + ';');
    ikCallback, ikFunction: AddFunction(AOutput, AItem, AForReader);
  end;
end;

function HeaderText: string;
var
  Output: TStringList;
  Item: TItem;
  I, Left: Integer;
begin
  Output := TStringList.Create;
  try
    Output.LineBreak := #10;
    Output.Add('/* libgoccia''s C interface. Generated by scripts/library/generate-interface.pas from');
    Output.Add('   ' + DEFINITION + ': do not edit. */');
    Output.Add('');
    AddComment(Output, About);
    Output.Add('');
    Output.Add('#ifndef GOCCIA_H');
    Output.Add('#define GOCCIA_H');
    Output.Add('');
    Output.Add('#include <stddef.h>');
    Output.Add('#include <stdint.h>');
    Output.Add('');
    Output.Add('#ifdef _WIN32');
    Output.Add('#define GOCCIA_API __declspec(dllimport)');
    Output.Add('#define GOCCIA_CALL __cdecl');
    Output.Add('#else');
    Output.Add('#define GOCCIA_API extern');
    Output.Add('#define GOCCIA_CALL');
    Output.Add('#endif');
    Output.Add('');
    Output.Add('#ifdef __cplusplus');
    Output.Add('extern "C" {');
    Output.Add('#endif');
    Output.Add('');
    Output.Add('/* the length of text that ends at its first NUL */');
    Output.Add('#define GOCCIA_NUL_TERMINATED ((size_t)-1)');
    for I := 0 to Items.Count - 1 do
    begin
      Item := ItemAt(I);
      { functions of a kind that need no word of their own stand together }
      if (Item.Notes.Count > 0) or (Item.Kind <> ikFunction) or (I = 0) or (ItemAt(I - 1).Kind <> ikFunction) or
        (ItemAt(I - 1).Notes.Count > 0) then
        Output.Add('');
      if Item.Kind = ikSection then
      begin
        Output.Add('/* ---- ' + Item.Name + ' ---- */');
        Continue;
      end;
      AddComment(Output, Item.Notes);
      AddDeclaration(Output, Item, False);
    end;
    Output.Add('');
    Output.Add('/* Every function the library has, for a program that loads it itself: X(name) for each. A pointer to one is a');
    Output.Add('   `__typeof__(goccia_run) *`, or a `decltype(&goccia_run)` in C++. */');
    Output.Add('#define GOCCIA_FUNCTIONS(X) \');
    Left := 0;
    for I := 0 to Items.Count - 1 do
      if ItemAt(I).Kind = ikFunction then
        Inc(Left);
    for I := 0 to Items.Count - 1 do
      if ItemAt(I).Kind = ikFunction then
      begin
        Dec(Left);
        Output.Add('  X(' + ItemAt(I).Name + ')' + IfThen(Left > 0, ' \', ''));
      end;
    Output.Add('');
    Output.Add('#ifdef __cplusplus');
    Output.Add('}');
    Output.Add('#endif');
    Output.Add('');
    Output.Add('#endif');
    Result := Output.Text;
  finally
    Output.Free;
  end;
end;

{ ---- the reference ---- }

{ how a program writes the name of an item; '' for a section }
function CName(const AItem: TItem): string;
begin
  case AItem.Kind of
    ikSection: Result := '';
    ikConstant: Result := 'GOCCIA_' + AItem.Name;
    ikFunction: Result := AItem.Name;
  else
    Result := 'goccia_' + AItem.Name;
  end;
end;

{ the address of an item's heading. The second of two headings with the same letters gets a number }
function Anchor(const AItem: TItem): string;
var
  I, Before: Integer;
begin
  Result := LowerCase(CName(AItem));
  Before := 0;
  for I := 0 to Items.IndexOf(AItem) - 1 do
    if LowerCase(CName(ItemAt(I))) = Result then
      Inc(Before);
  if Before > 0 then
    Result := Result + '-' + IntToStr(Before);
end;

{ AWord as code, with a link to its heading unless the text already has one or stands under it. '' when no item has the
  name }
function CodeFor(const AWord: string; const AOwner: TItem; const ALinked: TStringList): string;
var
  Name: string;
  Item: TItem;
  Member: TMember;
  I: Integer;
begin
  if AWord = 'GOCCIA_NUL_TERMINATED' then
    Exit('`' + AWord + '`');
  Name := StringReplace(AWord, '()', '', []);
  for I := 0 to Items.Count - 1 do
  begin
    Item := ItemAt(I);
    if CName(Item) = Name then
    begin
      Result := '`' + AWord + '`';
      if (Item <> AOwner) and (ALinked.IndexOf(Anchor(Item)) < 0) then
      begin
        ALinked.Add(Anchor(Item));
        Result := '[' + Result + '](#' + Anchor(Item) + ')';
      end;
      Exit;
    end;
    for Member in Item.Members do
      if Item.Prefix + Member.Name = AWord then
        Exit('`' + AWord + '`');
  end;
  Result := '';
end;

{ a comment's text in Markdown: what is C, an address or a page of the documentation is marked as that }
function Marked(const AText: string; const AOwner: TItem; const ALinked: TStringList): string;
var
  I, Last: Integer;
  Part, Code: string;

  function EndOf(const AFrom: Integer; const AStop: Char): Integer;
  begin
    Result := PosEx(AStop, AText, AFrom + 1);
    if Result = 0 then
      Result := Length(AText);
  end;

begin
  Result := '';
  I := 1;
  while I <= Length(AText) do
  begin
    Last := I;
    case AText[I] of
      '`': Last := EndOf(I, '`');
      '"': Last := EndOf(I, '"');
      '*':
        while (Last < Length(AText)) and (AText[Last + 1] in ['a'..'z']) do
          Inc(Last);
      'A'..'Z', 'a'..'z', '0'..'9', '_':
        while (Last < Length(AText)) and (AText[Last + 1] in ['A'..'Z', 'a'..'z', '0'..'9', '_', '/', '-', '.']) do
          Inc(Last);
    end;
    if Copy(AText, Last + 1, 2) = '()' then
      Inc(Last, 2);
    { the point that ends a sentence }
    while (Last > I) and (AText[I] <> '"') and (AText[Last] = '.') do
      Dec(Last);
    Part := Copy(AText, I, Last - I + 1);
    I := Last + 1;
    Code := '';
    if StartsStr('goccia_', Part) or StartsStr('GOCCIA_', Part) then
      Code := CodeFor(Part, AOwner, ALinked)
    else if StartsStr('libgoccia.', Part) or EndsStr('.dll', Part) or (Part[1] = '*') and (Length(Part) > 1) or
      (Part[1] = '"') and ((Pos('://', Part) > 0) or (Pos('*', Part) > 0)) then
      Code := '`' + Part + '`'
    else if StartsStr('docs/', Part) and EndsStr('.md', Part) then
      Code := '[' + Copy(Part, 6, MaxInt) + '](' + Copy(Part, 6, MaxInt) + ')';
    Result := Result + IfThen(Code = '', Part, Code);
  end;
end;

{ paragraphs and lists' points, each on one line }
procedure AddProse(const AOutput, ANotes: TStringList; const AOwner: TItem);
var
  Linked: TStringList;
  Line: string;
  I: Integer;
begin
  Linked := TStringList.Create;
  try
    Line := '';
    for I := 0 to ANotes.Count do
    begin
      if (I = ANotes.Count) or (ANotes[I] = '') or StartsStr('- ', ANotes[I]) then
      begin
        if Line <> '' then
          AOutput.Add(Marked(Line, AOwner, Linked));
        Line := '';
        if I = ANotes.Count then
          Break;
        if ANotes[I] = '' then
          AOutput.Add('');
      end;
      Line := Line + IfThen((Line <> '') and (ANotes[I] <> ''), ' ', '') + TrimLeft(ANotes[I]);
    end;
  finally
    Linked.Free;
  end;
end;

{ docs/libgoccia-reference.md }
function ReferenceText: string;
var
  Output, Linked: TStringList;
  Item: TItem;
  Member: TMember;
  I: Integer;
begin
  Output := TStringList.Create;
  Linked := TStringList.Create;
  try
    Output.LineBreak := #10;
    Output.Add('<!-- Generated by scripts/library/generate-interface.pas from ' + DEFINITION + ': do not edit. -->');
    Output.Add('<!-- doc-length-limit: 2000 -->');
    Output.Add('# libgoccia Reference');
    Output.Add('');
    Output.Add('<!-- search: C API, header, goccia.h, status codes -->');
    Output.Add('*For programs in C and in languages that call C: every type, constant and function of the shared library. ' +
      '[Embedding with libgoccia](libgoccia.md) explains how they work together.*');
    Output.Add('');
    Output.Add('## Executive Summary');
    Output.Add('');
    Output.Add('- **The same as the header:** this page and `include/goccia.h` in the download are written from one definition');
    Output.Add('- **Names:** functions and types begin with `goccia_`, constants with `GOCCIA_`');
    Output.Add('- **Results:** a function that can fail returns a [`goccia_status`](#goccia_status), and gives what you ' +
      'asked for through a pointer');
    Output.Add('- **Version:** this is version ' + Version + ' of the interface, level ' + Level +
      '. [Versions](libgoccia.md#versions-and-upgrades) says what the numbers mean');
    Output.Add('');
    Output.Add('## Rules for Every Call');
    Output.Add('');
    AddProse(Output, About, nil);
    Output.Add('');
    Output.Add('The header has four more macros. `GOCCIA_CALL` is the calling convention of every function and callback: ' +
      '`__cdecl` on Windows, which matters in a 32-bit program, and nothing elsewhere. `GOCCIA_API` declares a function ' +
      'of the library. `GOCCIA_NUL_TERMINATED` is `((size_t)-1)`, the length of text that ends at its first NUL. ' +
      '`GOCCIA_FUNCTIONS(X)` is `X(name)` for every function, for a program that loads the library itself.');
    for I := 0 to Items.Count - 1 do
    begin
      Item := ItemAt(I);
      Output.Add('');
      if Item.Kind = ikSection then
      begin
        Output.Add('## ' + Item.Name);
        Continue;
      end;
      Output.Add('### `' + CName(Item) + '`');
      Output.Add('');
      if Item.Kind <> ikEnum then
      begin
        Output.Add('```c');
        AddDeclaration(Output, Item, True);
        Output.Add('```');
      end;
      if Item.Notes.Count > 0 then
      begin
        if Item.Kind <> ikEnum then
          Output.Add('');
        AddProse(Output, Item.Notes, Item);
      end;
      if Item.Kind = ikEnum then
      begin
        if Item.Notes.Count > 0 then
          Output.Add('');
        Output.Add('| Constant | Value | Meaning |');
        Output.Add('|---|---|---|');
        Linked.Clear;
        for Member in Item.Members do
          Output.Add('| `' + Item.Prefix + Member.Name + '` | ' + Member.Value + ' | ' + Marked(Member.Note, Item, Linked) +
            ' |');
      end;
    end;
    Output.Add('');
    Output.Add('## Related documents');
    Output.Add('');
    Output.Add('- [Your First Program with libgoccia](libgoccia-tutorial.md): from the download to a script that calls your function');
    Output.Add('- [Embedding with libgoccia](libgoccia.md): who owns what, threads, limits, modules and the rest');
    Output.Add('- [The C Interface''s Definition](contributing/library-interface.md): how this page and the header are generated');
    Result := Output.Text;
  finally
    Linked.Free;
    Output.Free;
  end;
end;

{ ---- the Pascal side ---- }

function GeneratedNote: string;
begin
  Result := '{ generated by scripts/library/generate-interface.pas from ' + DEFINITION + ': do not edit }';
end;

{ Goccia.LibraryInterface.inc }
function PascalText: string;
var
  Output, Parameters: TStringList;
  Item: TItem;
  Member: TMember;
  Row: TTypeRow;
  Pass, I: Integer;
begin
  Output := TStringList.Create;
  try
    Output.LineBreak := #10;
    Output.Add(GeneratedNote);
    Output.Add('');
    Output.Add('const');
    for I := 0 to Items.Count - 1 do
    begin
      Item := ItemAt(I);
      if Item.Kind = ikConstant then
        Output.Add('  GOCCIA_' + Item.Name + ' = ' + IfThen(Item.Value = 'interface', Version,
          IfThen(Item.Value = 'level', Level, Item.Value)) + ';');
      if Item.Kind = ikEnum then
        for Member in Item.Members do
          Output.Add('  ' + Item.Prefix + Member.Name + ' = ' + Member.Value + ';');
    end;
    Output.Add('');
    Output.Add('type');
    { goccia_value's 16 bytes }
    Output.Add('  TGocciaLibraryValue = TGocciaHandle;');
    Output.Add('  PGocciaLibraryValue = ^TGocciaLibraryValue;');
    { the callbacks name the other types }
    for Pass := 0 to 1 do
      for I := 0 to Items.Count - 1 do
      begin
        Item := ItemAt(I);
        if Pass = 0 then
          case Item.Kind of
            ikEnum: Output.Add('  ' + PascalType(Item.Name) + ' = Int32;');
            ikHandle: Output.Add('  ' + PascalType(Item.Name) + ' = UInt64;');
            ikOpaque: Output.Add('  ' + PascalType(Item.Name) + ' = Pointer;');
          end;
        if (Pass = 0) and (Item.Kind in [ikEnum, ikHandle, ikOpaque]) then
          Output.Add('  P' + Copy(PascalType(Item.Name), 2, MaxInt) + ' = ^' + PascalType(Item.Name) + ';');
        if (Pass = 1) and (Item.Kind = ikCallback) then
        begin
          TypeRow(Item.Returns, Row);
          Parameters := ParameterList(Item, True);
          try
            AddCall(Output, '  ' + PascalType(Item.Name) + ' = ' + IfThen(Row.Pascal = '', 'procedure', 'function'), ';',
              IfThen(Row.Pascal = '', '', ': ' + Row.Pascal) + '; cdecl;', Parameters, 4);
          finally
            Parameters.Free;
          end;
        end;
      end;
    Output.Add('');
    Output.Add('const');
    Output.Add('  { goccia_status_text }');
    Item := FindItem('status', [ikEnum]);
    Output.Add('  STATUS_TEXTS: array[0..' + IntToStr(High(Item.Members)) + '] of record');
    Output.Add('    Status: TGocciaLibraryStatus;');
    Output.Add('    Text: PAnsiChar;');
    Output.Add('  end = (');
    for I := 0 to High(Item.Members) do
      Output.Add('    (Status: ' + Item.Members[I].Value + '; Text: ''' +
        StringReplace(Item.Members[I].Note, '''', '''''', [rfReplaceAll]) + ''')' +
        IfThen(I < High(Item.Members), ',', ');'));
    Result := Output.Text;
  finally
    Output.Free;
  end;
end;

{ ARoutine(parameters): what it returns; and what follows it }
procedure AddRoutine(const AOutput: TStringList; const AName, AReturns, AFollows: string;
  const AParameters: TStringList);
var
  Head: string;
begin
  Head := IfThen(AReturns = '', 'procedure ', 'function ') + AName;
  if AParameters.Count = 0 then
    AOutput.Add(Head + IfThen(AReturns = '', '', ': ' + AReturns) + ';' + AFollows)
  else
    AddCall(AOutput, Head, ';', IfThen(AReturns = '', '', ': ' + AReturns) + ';' + AFollows, AParameters, 2);
end;

{ the engine or the thread's own rules come first: a call on another thread changes nothing but its results }
function TakesEngine(const AItem: TItem): Boolean;
begin
  Result := (Length(AItem.Parameters) > 0) and (AItem.Parameters[0].TypeName = 'engine') and
    not AItem.Parameters[0].IsOut;
end;

function DoName(const AItem: TItem): string;
begin
  Result := 'Do' + PascalWord(Copy(AItem.Name, Length('goccia_') + 1, MaxInt));
end;

function TakesDropped(const AParameter: TParameter): Boolean;
begin
  Result := AParameter.IsOut and AParameter.MayBeNull and (AParameter.TypeName = 'value');
end;

function BodyParameters(const AItem: TItem): TStringList;
var
  Parameter: TParameter;
  Row: TTypeRow;
  BodyType: string;
begin
  Result := TStringList.Create;
  for Parameter in AItem.Parameters do
  begin
    TypeRow(Parameter.TypeName, Row);
    BodyType := IfThen(Row.Body = '', Row.Pascal, Row.Body);
    { a value that the caller drops is let go of at once, which some of them have to know before }
    if TakesDropped(Parameter) then
      Result.Add('const A' + PascalWord(Parameter.Name) + 'Wanted: Boolean');
    if (Parameter.TypeName = 'engine') and not Parameter.IsOut then
      Result.Add('const AEngine: TGocciaEngineObject')
    else
      Result.Add(IfThen(Parameter.IsOut, 'out ', 'const ') + 'A' + PascalWord(Parameter.Name) + ': ' + BodyType);
  end;
end;

{ one exported function: a nested Run does the work, and Guarded what is the same for all of them }
procedure AddGuarded(const AOutput: TStringList; const AItem: TItem);
var
  Parameters, Arguments, Cleared, Given: TStringList;
  Parameter: TParameter;
  Row: TTypeRow;
  Enum: TItem;
  Name, Argument, Indent: string;
begin
  Parameters := ParameterList(AItem, True);
  Arguments := TStringList.Create;
  Cleared := TStringList.Create;
  Given := TStringList.Create;
  try
    AddRoutine(AOutput, PascalWord(AItem.Name), 'TGocciaLibraryStatus', ' cdecl;', Parameters);
    AOutput.Add('');
    AOutput.Add('  procedure Run;');
    if TakesEngine(AItem) then
      Given.Add('Engine: TGocciaEngineObject;');
    if AItem.Stoppable then
      Given.Add('Stop: IGocciaAbortHandle;');
    for Parameter in AItem.Parameters do
      if Parameter.IsOut then
      begin
        TypeRow(Parameter.TypeName, Row);
        Given.Add('Given' + PascalWord(Parameter.Name) + ': ' + IfThen(Row.Body = '', Row.Pascal, Row.Body) + ';');
      end;
    if Given.Count > 0 then
    begin
      AOutput.Add('  var');
      for Name in Given do
        AOutput.Add('    ' + Name);
    end;
    Given.Clear;
    for Parameter in AItem.Parameters do
    begin
      TypeRow(Parameter.TypeName, Row);
      Name := 'A' + PascalWord(Parameter.Name);
      Argument := '''' + Parameter.Name + '''';
      if Parameter.IsOut then
      begin
        if TakesDropped(Parameter) then
          Arguments.Add(Name + ' <> nil');
        Arguments.Add('Given' + PascalWord(Parameter.Name));
        Cleared.Add('ClearResult(' + Name + ', SizeOf(' + Name + '^));');
        if Row.Extent <> '' then
          Cleared.Add('ClearResult(' + Name + 'Length, SizeOf(' + Name + 'Length^));');
        if Parameter.MayBeNull then
        begin
          if TakesDropped(Parameter) then
            Given.Add('GiveWanted(' + Name + ', Given' + PascalWord(Parameter.Name) + ');')
          else
            Given.Add('if ' + Name + ' <> nil then ' + Name + '^ := Given' + PascalWord(Parameter.Name) + ';');
        end
        else if Row.Extent <> '' then
          Given.Add(Row.Give + '(' + Name + ', ' + Name + 'Length, Given' + PascalWord(Parameter.Name) + ');')
        else
          Given.Add(Name + '^ := ' + IfThen(Row.Give = '', '', Row.Give + '(') + 'Given' + PascalWord(Parameter.Name) +
            IfThen(Row.Give = '', '', ')') + ';');
        Continue;
      end;
      Enum := FindItem(Parameter.TypeName, [ikEnum]);
      if (Parameter.TypeName = 'engine') then
        Arguments.Add('Engine')
      else if Parameter.TypeName = 'values' then
        Arguments.Add('Slice(TakeValues(' + Name + ', ' + Name + 'Count, ' + Argument + ')^, ' + Name + 'Count)')
      else if Row.Extent <> '' then
        Arguments.Add(Row.Take + '(' + Name + ', ' + Name + 'Length, ' + Argument + ')')
      else if (Enum <> nil) and (Enum.Name <> 'status') then
        Arguments.Add('TakeNumber(' + Name + ', ' + Enum.Members[0].Value + ', ' +
          Enum.Members[High(Enum.Members)].Value + ', ' + Argument + ')')
      else if Row.Take <> '' then
        Arguments.Add(Row.Take + '(' + Name + ')')
      else
        Arguments.Add(Name);
    end;
    AOutput.Add('  begin');
    if TakesEngine(AItem) then
      AOutput.Add('    Engine := EngineOf(AEngine);');
    Indent := '    ';
    if AItem.Stoppable then
    begin
      AOutput.Add('    Stop := Engine.Stop;');
      AOutput.Add('    try');
      Indent := '      ';
    end;
    for Parameter in AItem.Parameters do
    begin
      TypeRow(Parameter.TypeName, Row);
      Name := 'A' + PascalWord(Parameter.Name);
      if Parameter.MayBeNull then
        Continue;
      if Parameter.IsOut or StartsStr('callback ', Parameter.TypeName) or (Parameter.TypeName = 'config') or
        (Parameter.TypeName = 'error-object') then
        AOutput.Add(Indent + 'NeedPointer(' + IfThen(StartsStr('callback ', Parameter.TypeName), '@', '') + Name +
          ', ''' + Parameter.Name + ''');');
      { text ends with a NUL, so a program can do without its length }
      if Parameter.IsOut and (Row.Extent <> '') and not StartsStr('text', Parameter.TypeName) then
        AOutput.Add(Indent + 'NeedPointer(' + Name + 'Length, ''' + Parameter.Name + Row.Extent + ''');');
    end;
    if Arguments.Count = 0 then
      AOutput.Add(Indent + DoName(AItem) + ';')
    else
      AddCall(AOutput, Indent + DoName(AItem), ',', ';', Arguments, Length(Indent) + 2);
    for Name in Given do
      AOutput.Add(Indent + Name);
    if AItem.Stoppable then
    begin
      AOutput.Add('    finally');
      AOutput.Add('      EndStoppable(Engine, Stop);');
      AOutput.Add('    end;');
    end;
    AOutput.Add('  end;');
    AOutput.Add('');
    AOutput.Add('begin');
    AOutput.Add('  Result := Guarded(Run, AError);');
    { not before the call: a program may take the result into the variable that an argument is read from }
    if Cleared.Count > 0 then
    begin
      AOutput.Add('  if Result <> GOCCIA_OK then');
      AOutput.Add('  begin');
      for Name in Cleared do
        AOutput.Add('    ' + Name);
      AOutput.Add('  end;');
    end;
    AOutput.Add('end;');
    AOutput.Add('');
  finally
    Given.Free;
    Cleared.Free;
    Arguments.Free;
    Parameters.Free;
  end;
end;

procedure AddExports(const AOutput: TStringList; const APrefix: string);
var
  Names: TStringList;
  I: Integer;
begin
  Names := TStringList.Create;
  try
    for I := 0 to Items.Count - 1 do
      if ItemAt(I).Kind = ikFunction then
        Names.Add(ItemAt(I).Name);
    for I := 0 to Names.Count - 1 do
      AOutput.Add('  ' + PascalWord(Names[I]) + ' name ''' + APrefix + Names[I] + '''' +
        IfThen(I < Names.Count - 1, ',', ';'));
  finally
    Names.Free;
  end;
end;

function ExportsText: string;
var
  Output, Parameters: TStringList;
  Item: TItem;
  Row: TTypeRow;
  I: Integer;
begin
  Output := TStringList.Create;
  try
    Output.LineBreak := #10;
    Output.Add(GeneratedNote);
    Output.Add('');
    for I := 0 to Items.Count - 1 do
    begin
      Item := ItemAt(I);
      if Item.Kind <> ikFunction then
        Continue;
      if TakesError(Item) then
      begin
        Parameters := BodyParameters(Item);
        AddRoutine(Output, DoName(Item), '', ' forward;', Parameters);
      end
      else
      begin
        TypeRow(Item.Returns, Row);
        Parameters := ParameterList(Item, True);
        AddRoutine(Output, PascalWord(Item.Name), Row.Pascal, ' cdecl; forward;', Parameters);
      end;
      Parameters.Free;
    end;
    Output.Add('');
    for I := 0 to Items.Count - 1 do
      if (ItemAt(I).Kind = ikFunction) and TakesError(ItemAt(I)) then
        AddGuarded(Output, ItemAt(I));
    Output.Add('{ C puts an underscore before a name on macOS, and the compiler exports a name given here as it is }');
    Output.Add('exports');
    Output.Add('{$IFDEF DARWIN}');
    AddExports(Output, '_');
    Output.Add('{$ELSE}');
    AddExports(Output, '');
    Output.Add('{$ENDIF}');
    Result := Output.Text;
  finally
    Output.Free;
  end;
end;

{ ---- writing ---- }

{ LF on every platform, as the committed file has on every checkout }
function Written(const AFileName, AText: string; const ACheckOnly: Boolean): Boolean;
var
  Old: RawByteString;
  Stream: TFileStream;
begin
  Old := '';
  if FileExists(AFileName) then
  begin
    Stream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
    try
      SetLength(Old, Stream.Size);
      if Old <> '' then
        Stream.ReadBuffer(Old[1], Length(Old));
    finally
      Stream.Free;
    end;
  end;
  if Old = AText then
    Exit(True);
  if ACheckOnly then
  begin
    WriteLn(ErrOutput, AFileName, ': out of date (run ./scripts/library/generate-interface.pas)');
    Exit(False);
  end;
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    Stream.WriteBuffer(AText[1], Length(AText));
  finally
    Stream.Free;
  end;
  WriteLn('Wrote ', AFileName);
  Result := True;
end;

var
  CheckOnly, UpToDate: Boolean;
  I: Integer;
begin
  CheckOnly := (ParamCount = 1) and (ParamStr(1) = '--check');
  if (ParamCount > 0) and not CheckOnly then
  begin
    WriteLn(ErrOutput, 'Usage: ./scripts/library/generate-interface.pas [--check]');
    Halt(2);
  end;
  Items := TList.Create;
  About := TStringList.Create;
  try
    try
      ReadDefinition;
      CheckNames;
      UpToDate := Written(HEADER_FILE, HeaderText, CheckOnly);
      UpToDate := Written(PASCAL_FILE, PascalText, CheckOnly) and UpToDate;
      UpToDate := Written(EXPORTS_FILE, ExportsText, CheckOnly) and UpToDate;
      UpToDate := Written(REFERENCE_FILE, ReferenceText, CheckOnly) and UpToDate;
    except
      on E: Exception do
      begin
        WriteLn(ErrOutput, E.Message);
        Halt(1);
      end;
    end;
    if not UpToDate then
      Halt(1);
    WriteLn('The library''s interface is up to date');
  finally
    for I := 0 to Items.Count - 1 do
      ItemAt(I).Free;
    Items.Free;
    About.Free;
  end;
end.
