unit Goccia.Coverage.Hints;

{$I Goccia.inc}

{ The comment hints of Istanbul's instrumenter that leave code out of its
  coverage (istanbul-lib-instrument's visitor.js, COMMENT_RE and
  COMMENT_FILE_RE), as the lexer finds them. What a hint leaves out is for
  the syntax tree to say: Goccia.Coverage.IgnoredCode. }

interface

type
  TGocciaCoverageHintKind = (chkNext, chkIf, chkElse, chkFile);

  { A hint before a token: Offset is the token's, 0-based, and CommentsStart
    that of the first comment before it. Of the hints between two tokens the
    last one counts. }
  TGocciaCoverageHint = record
    Kind: TGocciaCoverageHintKind;
    CommentsStart: Integer;
    Offset: Integer;
  end;

  { A source's hints, in source order. IgnoreFile: one of its comments is
    `istanbul ignore file`, which no item stands for. }
  TGocciaCoverageHints = record
    IgnoreFile: Boolean;
    Items: array of TGocciaCoverageHint;
  end;

{ Whether a comment is a hint, from the text between AStart and AEnd (0-based,
  exclusive), which is the comment without its marks. A reason may follow:
  `istanbul ignore next: only on Windows`. }
function ReadCoverageHint(const ASource: string; const AStart, AEnd: Integer;
  out AKind: TGocciaCoverageHintKind): Boolean; overload;

{ Gives an `ignore next` at AFrom to what starts at ATo, with nothing but
  comments and one keyword between: the declaration of an `export` that a
  Script drops. }
procedure MoveIgnoreNext(const AHints: TGocciaCoverageHints;
  const AFrom, ATo: Integer);

implementation

uses
  Goccia.TextSemantics;

function ReadCoverageHint(const ASource: string; const AStart, AEnd: Integer;
  out AKind: TGocciaCoverageHintKind): Boolean;
const
  KIND_WORDS: array[TGocciaCoverageHintKind] of string =
    ('next', 'if', 'else', 'file');
var
  Position: Integer;
  Kind: TGocciaCoverageHintKind;

  { JavaScript's \s }
  function SkipSpaces: Boolean;
  var
    First: Integer;
  begin
    First := Position;
    while (Position < AEnd) and
      IsECMAScriptWhitespaceCodePoint(Ord(ASource[Position + 1])) do
      Inc(Position);
    Result := Position > First;
  end;

  function SkipWord(const AWord: string): Boolean;
  var
    I: Integer;
  begin
    if Position + Length(AWord) > AEnd then
      Exit(False);
    for I := 1 to Length(AWord) do
      if ASource[Position + I] <> AWord[I] then
        Exit(False);
    Inc(Position, Length(AWord));
    Result := True;
  end;

  { JavaScript's (?=\W|$) }
  function AtWordEnd: Boolean;
  begin
    Result := (Position >= AEnd) or not (ASource[Position + 1] in
      ['0'..'9', 'A'..'Z', 'a'..'z', '_']);
  end;

begin
  Result := False;
  Position := AStart;
  SkipSpaces;
  if not (SkipWord('istanbul') and SkipSpaces and SkipWord('ignore') and
    SkipSpaces) then
    Exit;
  for Kind := Low(TGocciaCoverageHintKind) to High(TGocciaCoverageHintKind) do
    if SkipWord(KIND_WORDS[Kind]) then
    begin
      AKind := Kind;
      Exit(AtWordEnd);
    end;
end;

procedure MoveIgnoreNext(const AHints: TGocciaCoverageHints;
  const AFrom, ATo: Integer);
var
  First, Limit, Middle: Integer;
begin
  First := 0;
  Limit := Length(AHints.Items);
  while First < Limit do
  begin
    Middle := (First + Limit) div 2;
    if AHints.Items[Middle].Offset < AFrom then
      First := Middle + 1
    else
      Limit := Middle;
  end;
  if (First = Length(AHints.Items)) or (AHints.Items[First].Offset <> AFrom) or
     (AHints.Items[First].Kind <> chkNext) then
    Exit;
  AHints.Items[First].Offset := ATo;
  { a hint of the declaration's own, which would count instead }
  if (First < High(AHints.Items)) and (AHints.Items[First + 1].Offset = ATo) then
    AHints.Items[First + 1].Kind := chkNext;
end;

end.
