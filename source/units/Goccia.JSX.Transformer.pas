unit Goccia.JSX.Transformer;

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  StringBuffer,

  Goccia.Error,
  Goccia.Keywords.Contextual,
  Goccia.Keywords.Reserved,
  Goccia.OriginMap,
  Goccia.SourceMap;

const
  DEFAULT_JSX_FACTORY_NAME = 'createElement';
  DEFAULT_JSX_FRAGMENT_NAME = 'Fragment';

type
  { The lexical pieces of JSX itself, which never reach the lexer: an element
    is rewritten whole, so its tag names, attribute names, punctuation, text
    and attribute strings exist only in the input. Recorded only when a caller
    opts in, as the lexer records comments. The code inside an expression
    container is copied, so the lexer tokenizes it and none of it is here. }
  TGocciaJSXTokenKind = (jtkPunctuator, jtkJSXIdentifier, jtkIdentifier,
    jtkJSXText, jtkString, jtkLineComment, jtkBlockComment);

  TGocciaJSXToken = record
    Kind: TGocciaJSXTokenKind;
    StartOffset: Integer;  // 0-based into the input, inclusive
    EndOffset: Integer;    // 0-based into the input, exclusive
  end;

  TGocciaJSXTokenArray = array of TGocciaJSXToken;

  TGocciaJSXTransformResult = record
    Source: string;
    SourceMap: TGocciaSourceMap;
    { Which bytes of the output are which bytes of the input. The source map
      answers the debugger's question; this answers the editor's. See
      [ADR 0118](../../docs/adr/0118-original-file-source-ranges.md). }
    OriginMap: TGocciaOriginMap;
    { In source order, and empty unless tokens were asked for. See
      [ADR 0163](../../docs/adr/0163-goccia-ast-reports-the-committed-token-stream.md). }
    Tokens: TGocciaJSXTokenArray;
  end;

procedure WarnIfJSXExtensionMismatch(const AFilePath: string);

type
  TGocciaJSXTransformer = class
  private
    type
      // ltkLineBreak is a line break after an expression's end: it reads as
      // an operator, since a statement may start on the next line, but the
      // expression may also go on there.
      TLastTokenKind = (ltkNone, ltkExpressionEnd, ltkOperator, ltkLineBreak);
      TScanContext = (scSource, scAttributes, scChildren, scExpression);
      TForHeader = record
        Depth: Integer;
        SawOf: Boolean;
      end;
  private
    FSource: string;
    FPos: Integer;
    FLine: Integer;
    FColumn: Integer;
    FOutputLine: Integer;
    FOutputColumn: Integer;
    FOutput: TStringBuffer;
    FSourceMap: TGocciaSourceMap;
    FOriginRuns: TGocciaOriginRuns;
    FFactoryName: string;
    FFragmentName: string;
    FLastTokenKind: TLastTokenKind;
    // Parenthesis nesting, and the `for (...)` headers open within it,
    // innermost last: `of` is a keyword only at the top level of one.
    FParenDepth: Integer;
    FForHeaders: array of TForHeader;
    FForPending: Boolean;
    FHasJSX: Boolean;
    FFileName: string;
    FJSXDepth: Integer;
    FCollectTokens: Boolean;
    FTokens: TGocciaJSXTokenArray;
    FTokenCount: Integer;
    // Where the last type argument list that did not close stopped scanning.
    // A list that starts before it would stop there too (IsJSXStart).
    FTypeArgumentsScannedTo: Integer;
    // The last character copied that is neither whitespace nor part of a
    // comment, 0 before the first: the end of the token before a `<`.
    FLastSignificant: Integer;

    function Peek: Char; {$IFDEF FPC}inline;{$ENDIF}
    function PeekAt(const AOffset: Integer): Char; {$IFDEF FPC}inline;{$ENDIF}
    function IsAtEnd: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    procedure AdvanceInput; {$IFDEF FPC}inline;{$ENDIF}
    function CurrentChar: Char; {$IFDEF FPC}inline;{$ENDIF}

    procedure RaiseJSXError(const AMessage: string);
    procedure RequireScanProgress(var AGuardPosition: Integer;
      const AContext: TScanContext);
    function ScanContextName(const AContext: TScanContext): string;
    function IsUnsupportedAttributeChar(const AChar: Char): Boolean;
    function DescribeOffenderChar(const AChar: Char): string;
    procedure RebaseNestedExpressionError(const AError: TGocciaError;
      const ARawExpression: string; const AStartLine, AStartColumn: Integer);

    procedure Emit(const AText: string);
    procedure EmitMapped(const AText: string; const ASourceLine, ASourceColumn: Integer);
    procedure EmitSourceChar; {$IFDEF FPC}inline;{$ENDIF}
    procedure AddIdentityMapping;
    procedure AnchorOrigin; {$IFDEF FPC}inline;{$ENDIF}
    { AStart and AEnd are 1-based input positions, AEnd exclusive, which is
      how every scan loop here holds them. }
    procedure NoteToken(const AKind: TGocciaJSXTokenKind;
      const AStart, AEnd: Integer);
    procedure NoteNestedTokens(const ATokens: TGocciaJSXTokenArray;
      const AOriginalShift: Integer);

    procedure CopyChar;
    procedure CopyString(const AQuote: Char);
    procedure CopyTemplate;
    procedure CopyRegexLiteral;
    procedure CopyLineComment;
    procedure CopyBlockComment;
    function CopyIdentifierOrKeyword: string;
    function TokenKindAfterWord(const AWord: string;
      const AStart: Integer): TLastTokenKind;
    procedure CopyNumber;
    procedure CopyOperator;
    procedure OpenParen;
    procedure CloseParen;
    function IsForOfKeyword(const AStart: Integer): Boolean;
    function InForHeader: Boolean;

    function IsJSXContext: Boolean;
    function IsJSXStart: Boolean;
    function OpensTypeParameterList(const ANameStart: Integer): Boolean;
    function StartsAssignmentExpression: Boolean;
    function IdentifierEndAt(const AIndex: Integer): Integer;
    function IsIdentifierStart(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsIdentifierPart(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}

    procedure TransformJSXElement;
    function ReadJSXTagName: string;
    function SkipTriviaAt(const AIndex: Integer): Integer;
    function SkipQuotedAt(const AIndex, ADepth: Integer): Integer;
    function ContainerEndAt(const AIndex, ADepth: Integer): Integer;
    function JSXElementEndAt(const AIndex, ADepth: Integer): Integer;
    function JSXTypeArgumentsStart(const AIndex: Integer): Integer;
    function JSXTypeArgumentsEnd(const AStart: Integer;
      out AStoppedAt: Integer): Integer;
    procedure CopyJSXTypeArguments(const ATagName: string);
    procedure EmitJSXAttributes(const ALeadingNewlines: Integer;
      out AHadAttributes: Boolean);
    procedure EmitJSXChildren(const ATagName: string);
    function CollectJSXText: string;
    function IsCommentOnlyJSXExpression(out AClosingBrace: Integer;
      var AComments: TGocciaJSXTokenArray): Boolean;
    procedure CopyJSXExpression;
    procedure ExpectJSXClosingTag(const ATagName: string);
    function TrimJSXWhitespace(const AText: string): string;
    function EscapeJSString(const AText: string): string;
    function FormatPropertyKey(const AName: string): string;

    procedure SkipWhitespace;
    procedure SkipJSXAttributeTrivia;
    procedure ScanPragmas;
    procedure TransformSource;
  public
    class function Transform(const ASource: string;
      const AFileName: string = '';
      const AFactoryName: string = DEFAULT_JSX_FACTORY_NAME;
      const AFragmentName: string = DEFAULT_JSX_FRAGMENT_NAME;
      const ACollectTokens: Boolean = False): TGocciaJSXTransformResult;
  end;

implementation

uses
  TextSemantics,

  Goccia.FileExtensions;

const
  INITIAL_TOKEN_CAPACITY = 64;

  // Defence-in-depth bound on JSX nesting recursion. Real JSX rarely nests
  // beyond a few dozen levels; this fires when the transformer's open-tag
  // detection runs away on non-JSX input (e.g. regex content the transformer
  // has misclassified). Without this, a runaway descent silently consumes the
  // worker thread's stack until FPC_STACKCHECK traps and the testrunner
  // watchdog has to orphan the worker.
  MAX_JSX_DEPTH = 256;

  // Scan contexts reported by RequireScanProgress, so a stalled loop names the
  // construct it was scanning rather than a bare position.
  JSX_CONTEXT_SOURCE = 'source';
  JSX_CONTEXT_ATTRIBUTES = 'attribute list';
  JSX_CONTEXT_CHILDREN = 'children';
  JSX_CONTEXT_EXPRESSION = 'expression';

  // Rendering for an offending byte that cannot be embedded literally. Two hex
  // digits cover the whole Char range, and the prefix matches the JavaScript
  // escape the reader would type to reproduce the byte.
  JSX_BYTE_ESCAPE_PREFIX = '\x';
  JSX_BYTE_ESCAPE_DIGITS = 2;

procedure WarnIfJSXExtensionMismatch(const AFilePath: string);
begin
  if not IsJSXNativeExtension(ExtractFileExt(AFilePath)) then
    WriteLn(Format('Warning: JSX syntax found in %s — consider using a .jsx or .tsx extension', [AFilePath]));
end;

class function TGocciaJSXTransformer.Transform(const ASource: string;
  const AFileName: string;
  const AFactoryName: string;
  const AFragmentName: string;
  const ACollectTokens: Boolean): TGocciaJSXTransformResult;
var
  Transformer: TGocciaJSXTransformer;
begin
  Transformer := TGocciaJSXTransformer.Create;
  try
    Transformer.FFileName := AFileName;
    Transformer.FSource := ASource;
    Transformer.FPos := 1;
    Transformer.FLine := 1;
    Transformer.FColumn := 1;
    Transformer.FOutputLine := 1;
    Transformer.FOutputColumn := 1;
    Transformer.FFactoryName := AFactoryName;
    Transformer.FFragmentName := AFragmentName;
    Transformer.FLastTokenKind := ltkNone;
    Transformer.FHasJSX := False;
    Transformer.FJSXDepth := 0;
    Transformer.FCollectTokens := ACollectTokens;
    Transformer.FTokenCount := 0;
    Transformer.FOutput := TStringBuffer.Create(Length(ASource));
    Transformer.FSourceMap := TGocciaSourceMap.Create('');
    Transformer.FSourceMap.AddSource('');
    try
      Transformer.ScanPragmas;
      Transformer.TransformSource;
      // The end of the input is a position every map needs and no copy
      // records: a file whose last construct is JSX ends in synthesized text.
      Transformer.AnchorOrigin;
      Result.Source := Transformer.FOutput.ToString;
      if Transformer.FHasJSX then
      begin
        Result.SourceMap := Transformer.FSourceMap;
        Transformer.FSourceMap := nil;
        Result.OriginMap := TGocciaOriginMap.Create(Transformer.FOriginRuns,
          Length(ASource));
        SetLength(Transformer.FTokens, Transformer.FTokenCount);
        Result.Tokens := Transformer.FTokens;
      end
      else
      begin
        // Nothing was rewritten, so the output is the input and every offset
        // already is an original one. A map would say only that.
        Result.Source := ASource;
        Result.SourceMap := nil;
        Result.OriginMap := nil;
        Result.Tokens := nil;
      end;
    finally
      Transformer.FSourceMap.Free;
    end;
  finally
    Transformer.Free;
  end;
end;

function TGocciaJSXTransformer.Peek: Char;
begin
  if FPos > Length(FSource) then
    Result := #0
  else
    Result := FSource[FPos];
end;

function TGocciaJSXTransformer.PeekAt(const AOffset: Integer): Char;
var
  Idx: Integer;
begin
  Idx := FPos + AOffset;
  if (Idx < 1) or (Idx > Length(FSource)) then
    Result := #0
  else
    Result := FSource[Idx];
end;

function TGocciaJSXTransformer.IsAtEnd: Boolean;
begin
  Result := FPos > Length(FSource);
end;

procedure TGocciaJSXTransformer.AdvanceInput;
begin
  if FSource[FPos] = #10 then
  begin
    Inc(FLine);
    FColumn := 1;
  end
  else
    Inc(FColumn);
  Inc(FPos);
end;

function TGocciaJSXTransformer.CurrentChar: Char;
begin
  Result := FSource[FPos];
end;

// Every transformer diagnostic goes through here, so preprocessor failures
// reach the host as ordinary positioned syntax errors instead of a bare
// Exception the CLI can only print as "Error: <message>".
procedure TGocciaJSXTransformer.RaiseJSXError(const AMessage: string);
begin
  raise TGocciaSyntaxError.Create(AMessage, FLine, FColumn, FFileName, nil);
end;

function TGocciaJSXTransformer.ScanContextName(
  const AContext: TScanContext): string;
begin
  case AContext of
    scAttributes: Result := JSX_CONTEXT_ATTRIBUTES;
    scChildren: Result := JSX_CONTEXT_CHILDREN;
    scExpression: Result := JSX_CONTEXT_EXPRESSION;
  else
    Result := JSX_CONTEXT_SOURCE;
  end;
end;

// ':' opens a JSXNamespacedName (`xlink:href`) and bytes at or above #128 are
// the lead bytes of a non-ASCII identifier. Both are legitimate JSX that this
// transformer does not implement yet, so a stall on one is a missing feature
// rather than evidence that the source was never JSX.
function TGocciaJSXTransformer.IsUnsupportedAttributeChar(
  const AChar: Char): Boolean;
begin
  Result := (AChar = ':') or (AChar >= #128);
end;

// A byte at or above #128 is one byte of a multi-byte UTF-8 sequence, so
// embedding it literally would put a truncated sequence into the diagnostic and
// from there into the CLI's JSON error envelope. Render those as '\xNN' so the
// message stays valid UTF-8 while still naming the exact offending byte.
function TGocciaJSXTransformer.DescribeOffenderChar(const AChar: Char): string;
begin
  if AChar >= #128 then
    Result := JSX_BYTE_ESCAPE_PREFIX +
      LowerCase(IntToHex(Ord(AChar), JSX_BYTE_ESCAPE_DIGITS))
  else
    Result := AChar;
end;

// Progress guard for the scanning loops. Each loop that can reach a character
// none of its branches consume calls this once per iteration with its own guard
// variable, initialised to 0 (FPos is 1-based, so the first iteration always
// passes). A stalled FPos means the transformer is scanning input that only
// looked like JSX — a TypeScript type annotation such as `: <T>(x: T) => T` is
// enough to get here — and without the guard the loop spins forever at 100% CPU
// instead of reporting the error.
procedure TGocciaJSXTransformer.RequireScanProgress(var AGuardPosition: Integer;
  const AContext: TScanContext);
var
  Offender: Char;
  Rendered: string;
begin
  if FPos > AGuardPosition then
  begin
    AGuardPosition := FPos;
    Exit;
  end;

  Offender := Peek;
  Rendered := DescribeOffenderChar(Offender);
  if (AContext = scAttributes) and IsUnsupportedAttributeChar(Offender) then
    RaiseJSXError(Format('JSX: Unsupported attribute syntax at "%s"',
      [Rendered]))
  else
    RaiseJSXError(Format(
      'JSX: Unexpected character "%s" in %s (likely runaway scan on non-JSX input)',
      [Rendered, ScanContextName(AContext)]));
end;

// A nested attribute expression is transformed from a copied slice, so the
// sub-transformer's positions are relative to that slice. Rebase them onto the
// slice's position in this source before the error propagates — the slice's
// leading whitespace is dropped by Trim, so it is skipped here too.
procedure TGocciaJSXTransformer.RebaseNestedExpressionError(
  const AError: TGocciaError; const ARawExpression: string;
  const AStartLine, AStartColumn: Integer);
var
  Line, Column, I: Integer;
begin
  Line := AStartLine;
  Column := AStartColumn;
  I := 1;
  while (I <= Length(ARawExpression)) and (ARawExpression[I] <= ' ') do
  begin
    if ARawExpression[I] = #10 then
    begin
      Inc(Line);
      Column := 1;
    end
    else
      Inc(Column);
    Inc(I);
  end;

  // Only the slice's first line is column-shifted; every later line begins at
  // column 1 in this source exactly as it does in the slice.
  if AError.Line = 1 then
    AError.TranslatePosition(Line, Column + AError.Column - 1, nil)
  else
    AError.TranslatePosition(Line + AError.Line - 1, AError.Column, nil);
end;

procedure TGocciaJSXTransformer.Emit(const AText: string);
var
  I: Integer;
begin
  FOutput.Append(AText);
  for I := 1 to Length(AText) do
  begin
    if AText[I] = #10 then
    begin
      Inc(FOutputLine);
      FOutputColumn := 1;
    end
    else
      Inc(FOutputColumn);
  end;
end;

procedure TGocciaJSXTransformer.EmitMapped(const AText: string;
  const ASourceLine, ASourceColumn: Integer);
begin
  FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
    ASourceLine - 1, ASourceColumn - 1);
  Emit(AText);
end;

{ The one way a character of the input reaches the output. Every copy this
  transformer makes goes through here, which is what lets the origin map claim
  that the bytes it records are byte-for-byte the input's: the claim is
  structural rather than a convention every call site has to keep. Advancing
  is the caller's, because several of them copy a character and then look at
  it again. }
procedure TGocciaJSXTransformer.EmitSourceChar;
var
  C: Char;
begin
  C := FSource[FPos];
  FOriginRuns.NoteCopy(FOutput.Length, FPos - 1, 1);
  FOutput.AppendChar(C);
  if C > ' ' then
    FLastSignificant := FPos;
  if C = #10 then
  begin
    Inc(FOutputLine);
    FOutputColumn := 1;
  end
  else
    Inc(FOutputColumn);
end;

procedure TGocciaJSXTransformer.AddIdentityMapping;
begin
  FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
    FLine - 1, FColumn - 1);
end;

{ Ties the current output position to the current input position without
  claiming any text between them. Placed at the edges of a construct that is
  rewritten whole, so a range ending there still ends where the construct did
  rather than at the last character that happened to be copied. }
procedure TGocciaJSXTransformer.AnchorOrigin;
begin
  FOriginRuns.NoteAnchor(FOutput.Length, FPos - 1);
end;

procedure TGocciaJSXTransformer.NoteToken(const AKind: TGocciaJSXTokenKind;
  const AStart, AEnd: Integer);
begin
  if not FCollectTokens or (AEnd <= AStart) then
    Exit;
  if FTokenCount = Length(FTokens) then
    if FTokenCount = 0 then
      SetLength(FTokens, INITIAL_TOKEN_CAPACITY)
    else
      SetLength(FTokens, FTokenCount * 2);
  FTokens[FTokenCount].Kind := AKind;
  FTokens[FTokenCount].StartOffset := AStart - 1;
  FTokens[FTokenCount].EndOffset := AEnd - 1;
  Inc(FTokenCount);
end;

{ Records tokens measured elsewhere: an attribute expression's, which was
  transformed on its own and is shifted by the same amount as its origin
  runs, or a comment-only container's, already in this input (no shift). }
procedure TGocciaJSXTransformer.NoteNestedTokens(
  const ATokens: TGocciaJSXTokenArray; const AOriginalShift: Integer);
var
  I: Integer;
begin
  for I := 0 to High(ATokens) do
    NoteToken(ATokens[I].Kind, ATokens[I].StartOffset + AOriginalShift + 1,
      ATokens[I].EndOffset + AOriginalShift + 1);
end;

procedure TGocciaJSXTransformer.CopyChar;
begin
  EmitSourceChar;
  AdvanceInput;
end;

procedure TGocciaJSXTransformer.CopyString(const AQuote: Char);
begin
  CopyChar;
  while not IsAtEnd and (CurrentChar <> AQuote) do
  begin
    if CurrentChar = '\' then
      CopyChar;
    if not IsAtEnd then
      CopyChar;
  end;
  if not IsAtEnd then
    CopyChar;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyTemplate;
var
  Depth: Integer;
begin
  CopyChar;
  while not IsAtEnd do
  begin
    if CurrentChar = '\' then
    begin
      CopyChar;
      if not IsAtEnd then
        CopyChar;
    end
    else if (CurrentChar = '$') and (PeekAt(1) = '{') then
    begin
      CopyChar;
      CopyChar;
      Depth := 1;
      while not IsAtEnd and (Depth > 0) do
      begin
        if CurrentChar = '{' then
          Inc(Depth)
        else if CurrentChar = '}' then
          Dec(Depth);
        if Depth > 0 then
          CopyChar;
      end;
      if not IsAtEnd then
        CopyChar;
    end
    else if CurrentChar = '`' then
    begin
      CopyChar;
      Break;
    end
    else
      CopyChar;
  end;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyRegexLiteral;
var
  InClass: Boolean;
begin
  // Caller has determined CurrentChar = '/' and we are at an expression-start
  // position, so this is a regex literal (not division and not a comment —
  // line/block comment leads have already been filtered upstream).
  // Copy the regex body verbatim, honouring `\` escapes and `[...]` character
  // classes (where `/` does not terminate). Then copy any trailing flag
  // identifier characters (gimsuy and friends).
  CopyChar; // opening '/'
  InClass := False;
  while not IsAtEnd do
  begin
    case CurrentChar of
      '\':
      begin
        CopyChar;
        if not IsAtEnd then
          CopyChar;
      end;
      '[':
      begin
        InClass := True;
        CopyChar;
      end;
      ']':
      begin
        InClass := False;
        CopyChar;
      end;
      '/':
      begin
        if InClass then
          CopyChar
        else
        begin
          CopyChar;
          Break;
        end;
      end;
      #10, #13:
        // Unterminated regex — bail to avoid scanning into the next line.
        Break;
    else
      CopyChar;
    end;
  end;
  // Trailing flag identifier characters.
  while not IsAtEnd and IsIdentifierPart(CurrentChar) do
    CopyChar;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyLineComment;
var
  LastSignificant: Integer;
begin
  LastSignificant := FLastSignificant;
  while not IsAtEnd and (CurrentChar <> #10) do
    CopyChar;
  FLastSignificant := LastSignificant;
end;

procedure TGocciaJSXTransformer.CopyBlockComment;
var
  LastSignificant: Integer;
begin
  LastSignificant := FLastSignificant;
  CopyChar;
  CopyChar;
  while not IsAtEnd do
  begin
    if (CurrentChar = '*') and (PeekAt(1) = '/') then
    begin
      CopyChar;
      CopyChar;
      Break;
    end;
    CopyChar;
  end;
  FLastSignificant := LastSignificant;
end;

function TGocciaJSXTransformer.CopyIdentifierOrKeyword: string;
var
  Start: Integer;
begin
  Start := FPos;
  while not IsAtEnd and IsIdentifierPart(CurrentChar) do
    CopyChar;
  Result := Copy(FSource, Start, FPos - Start);
  FLastTokenKind := TokenKindAfterWord(Result, Start);
end;

// What a '/' after AWord would be: a regex after a word that expects an
// operand, a division after one that ends an expression. Reads FLastTokenKind
// as the token before AWord; AStart is the word's position in FSource.
//
// `of` is the one contextual word here: a keyword, which a regex can follow,
// only in a for-of header, and an ordinary identifier everywhere else, where
// `of / 2` divides.
function TGocciaJSXTransformer.TokenKindAfterWord(const AWord: string;
  const AStart: Integer): TLastTokenKind;
begin
  if AWord = KEYWORD_FOR then
    FForPending := True
  else if AWord <> KEYWORD_AWAIT then
    FForPending := False;

  if (AWord = KEYWORD_RETURN) or (AWord = KEYWORD_THROW) or (AWord = KEYWORD_CASE) or
     (AWord = KEYWORD_NEW) or (AWord = KEYWORD_TYPEOF) or (AWord = KEYWORD_VOID) or
     (AWord = KEYWORD_DELETE) or (AWord = KEYWORD_IN) or (AWord = KEYWORD_INSTANCEOF) or
     (AWord = KEYWORD_YIELD) or (AWord = KEYWORD_AWAIT) then
    Result := ltkOperator
  else if (AWord = KEYWORD_OF) and IsForOfKeyword(AStart) then
    Result := ltkOperator
  else
    Result := ltkExpressionEnd;
end;

// The `of` at AStart is the for-of keyword when it sits at the top level of
// the innermost open `for (...)` header, is that header's first, and follows
// the end of a binding. The token kind says whether a binding just ended — a
// name, `]`, `}`, or `)` — and comments leave it as it was. The word before
// rules out a declaration keyword: in `for (const of of xs)` the first `of`
// is the binding.
function TGocciaJSXTransformer.IsForOfKeyword(const AStart: Integer): Boolean;
var
  Header, Index, WordEnd: Integer;
  Word: string;
begin
  Result := False;
  Header := High(FForHeaders);
  if (Header < 0) or (FForHeaders[Header].Depth <> FParenDepth) or
     FForHeaders[Header].SawOf or (FLastTokenKind <> ltkExpressionEnd) then
    Exit;

  // Back over whitespace and block comments to the word before, if any.
  Index := AStart - 1;
  while Index >= 1 do
    if CharInSet(FSource[Index], [' ', #9, #10, #13]) then
      Dec(Index)
    else if (Index >= 2) and (FSource[Index] = '/') and
            (FSource[Index - 1] = '*') then
    begin
      Dec(Index, 2);
      while (Index >= 2) and
            not ((FSource[Index - 1] = '/') and (FSource[Index] = '*')) do
        Dec(Index);
      Dec(Index, 2);
    end
    else
      Break;
  Word := '';
  if (Index >= 1) and IsIdentifierPart(FSource[Index]) then
  begin
    WordEnd := Index;
    while (Index >= 1) and IsIdentifierPart(FSource[Index]) do
      Dec(Index);
    Word := Copy(FSource, Index + 1, WordEnd - Index);
  end;

  Result := (Word <> KEYWORD_CONST) and (Word <> KEYWORD_LET) and
    (Word <> KEYWORD_VAR) and (Word <> KEYWORD_USING);
  if Result then
    FForHeaders[Header].SawOf := True;
end;

function TGocciaJSXTransformer.InForHeader: Boolean;
begin
  Result := (Length(FForHeaders) > 0) and
    (FForHeaders[High(FForHeaders)].Depth = FParenDepth);
end;

procedure TGocciaJSXTransformer.OpenParen;
begin
  Inc(FParenDepth);
  if FForPending then
  begin
    SetLength(FForHeaders, Length(FForHeaders) + 1);
    FForHeaders[High(FForHeaders)].Depth := FParenDepth;
    FForHeaders[High(FForHeaders)].SawOf := False;
    FForPending := False;
  end;
end;

procedure TGocciaJSXTransformer.CloseParen;
begin
  if (Length(FForHeaders) > 0) and
     (FForHeaders[High(FForHeaders)].Depth = FParenDepth) then
    SetLength(FForHeaders, Length(FForHeaders) - 1);
  if FParenDepth > 0 then
    Dec(FParenDepth);
end;

procedure TGocciaJSXTransformer.CopyNumber;
begin
  if (CurrentChar = '0') and CharInSet(PeekAt(1), ['x', 'X', 'b', 'B', 'o', 'O']) then
  begin
    CopyChar;
    CopyChar;
    while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', 'a'..'f', 'A'..'F', '_']) do
      CopyChar;
  end
  else
  begin
    while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', '_']) do
      CopyChar;
    if not IsAtEnd and (CurrentChar = '.') and CharInSet(PeekAt(1), ['0'..'9']) then
    begin
      CopyChar;
      while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', '_']) do
        CopyChar;
    end;
    if not IsAtEnd and CharInSet(CurrentChar, ['e', 'E']) then
    begin
      CopyChar;
      if not IsAtEnd and CharInSet(CurrentChar, ['+', '-']) then
        CopyChar;
      while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9']) do
        CopyChar;
    end;
  end;
  if not IsAtEnd and CharInSet(CurrentChar, ['n']) then
    CopyChar;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyOperator;
var
  C, Next: Char;
begin
  C := CurrentChar;
  Next := PeekAt(1);

  if ((C = '+') and (Next = '+')) or ((C = '-') and (Next = '-')) then
  begin
    CopyChar;
    CopyChar;
    FLastTokenKind := ltkExpressionEnd;
    Exit;
  end;

  if ((C = '=') and (Next = '>')) then
  begin
    CopyChar;
    CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  if ((C = '&') and (Next = '&')) or ((C = '|') and (Next = '|')) or
     ((C = '?') and (Next = '?')) or ((C = '<') and (Next = '<')) or
     ((C = '>') and (Next = '>')) or ((C = '*') and (Next = '*')) then
  begin
    CopyChar;
    CopyChar;
    if not IsAtEnd and (CurrentChar = '=') then
      CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  if (Next = '=') and CharInSet(C, ['+', '-', '*', '/', '%', '=', '!', '<', '>', '&', '|', '^']) then
  begin
    CopyChar;
    CopyChar;
    if not IsAtEnd and (CurrentChar = '=') then
      CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  CopyChar;

  if C = '(' then
    OpenParen
  else if C = ')' then
    CloseParen;
  if CharInSet(C, [')', ']', '}']) then
    FLastTokenKind := ltkExpressionEnd
  else
    FLastTokenKind := ltkOperator;
end;

function TGocciaJSXTransformer.IsJSXContext: Boolean;
begin
  Result := FLastTokenKind in [ltkNone, ltkOperator, ltkLineBreak];
end;

function TGocciaJSXTransformer.IsJSXStart: Boolean;
var
  Index, TypeArgumentsStart, StoppedAt: Integer;
  Tail: Char;
begin
  if not IsJSXContext then
    Exit(False);
  if IsAtEnd then
    Exit(False);
  if CurrentChar <> '<' then
    Exit(False);
  if PeekAt(1) = '>' then
    Exit(True);
  if not IsIdentifierStart(PeekAt(1)) then
    Exit(False);

  if StartsAssignmentExpression and OpensTypeParameterList(FPos + 1) then
    Exit(False);

  Index := IdentifierEndAt(FPos + 1);
  while (Index <= Length(FSource)) and (FSource[Index] = '.') do
  begin
    Inc(Index);
    if (Index > Length(FSource)) or not IsIdentifierStart(FSource[Index]) then
      Exit(False);
    Index := IdentifierEndAt(Index);
  end;

  // `<Foo<string> ...`: the tag's type arguments, which only a list that
  // closes, followed by what may follow a tag, is taken for. They are looked
  // for only where `<` cannot go on with an expression. After a line break
  // that follows an expression's end it can, as TypeScript reads it: `a` and
  // `<b<c>d` on the next line is a comparison. Elsewhere a list that does
  // not close is a syntax error whatever follows, so the starts its scan
  // passed over need not be scanned again.
  TypeArgumentsStart := JSXTypeArgumentsStart(Index);
  if TypeArgumentsStart > 0 then
  begin
    if (FLastTokenKind = ltkLineBreak) or
       (TypeArgumentsStart < FTypeArgumentsScannedTo) then
      Exit(False);
    Index := JSXTypeArgumentsEnd(TypeArgumentsStart, StoppedAt);
    if Index = 0 then
    begin
      FTypeArgumentsScannedTo := StoppedAt;
      Exit(False);
    end;
    Index := SkipTriviaAt(Index);
    if Index > Length(FSource) then
      Exit(False);
    Tail := FSource[Index];
    Exit(IsIdentifierStart(Tail) or CharInSet(Tail, ['{', '/', '>']));
  end;

  if Index > Length(FSource) then
    Exit(False);
  Tail := FSource[Index];
  if CharInSet(Tail, ['/', '>']) then
    Exit(True);
  if not CharInSet(Tail, [' ', #9, #10, #13]) then
    Exit(False);

  while (Index <= Length(FSource)) and CharInSet(FSource[Index], [' ', #9, #10, #13]) do
    Inc(Index);
  if Index > Length(FSource) then
    Exit(False);
  Tail := FSource[Index];
  Result := IsIdentifierStart(Tail) or CharInSet(Tail, ['{', '/', '>']);
end;

{ Whether the `<` before ANameStart opens a generic arrow's type parameter
  list rather than an element, by TypeScript's rule for JSX sources
  (parser.ts, isParenthesizedArrowFunctionExpressionWorker): a name that is
  not a reserved word, or `const` and a name, followed by `,` or `=`, or by
  `extends` and then anything but `=`, `>` or `/`. So `<T,>`, `<T = U>` and
  `<K extends keyof P>` open a list, while `<T extends>`, `<T extends="a">`,
  `<T extends />` and `<var extends x />` are elements. Whitespace and
  comments between the tokens are skipped, as TypeScript's scanner skips
  them. }
function TGocciaJSXTransformer.OpensTypeParameterList(
  const ANameStart: Integer): Boolean;

  function CharAt(const AIndex: Integer): Char;
  begin
    if AIndex <= Length(FSource) then
      Result := FSource[AIndex]
    else
      Result := #0;
  end;

  { TypeScript's reserved words: ECMAScript's ReservedWord less `await` and
    `yield`, which TypeScript reads as names outside the functions that
    give them meaning. }
  function IsTypeScriptReservedWord(const AWord: string): Boolean;
  begin
    Result := IsReservedWord(AWord) and (AWord <> KEYWORD_AWAIT) and
      (AWord <> KEYWORD_YIELD);
  end;

var
  Name: string;
  NameEnd, Next: Integer;
begin
  NameEnd := IdentifierEndAt(ANameStart);
  Name := Copy(FSource, ANameStart, NameEnd - ANameStart);
  Next := SkipTriviaAt(NameEnd);
  if Name = KEYWORD_CONST then
  begin
    if not IsIdentifierStart(CharAt(Next)) then
      Exit(False);
    NameEnd := IdentifierEndAt(Next);
    Next := SkipTriviaAt(NameEnd);
  end
  else if IsTypeScriptReservedWord(Name) then
    Exit(False);

  case CharAt(Next) of
    ',':
      Exit(True);
    // `=` alone, not the `==`, `===` or `=>` it starts.
    '=':
      Exit(not CharInSet(CharAt(Next + 1), ['=', '>']));
  end;

  NameEnd := IdentifierEndAt(Next);
  if Copy(FSource, Next, NameEnd - Next) <> KEYWORD_EXTENDS then
    Exit(False);

  Next := SkipTriviaAt(NameEnd);
  case CharAt(Next) of
    '>':
      Result := False;
    // `=` and `/` alone; `==`, `=>` and `/=` are other tokens.
    '=':
      Result := CharInSet(CharAt(Next + 1), ['=', '>']);
    '/':
      Result := CharAt(Next + 1) = '=';
  else
    Result := True;
  end;
end;

{ Whether a `<` here starts an AssignmentExpression, the one place
  TypeScript looks for a generic arrow (parser.ts,
  parseAssignmentExpressionOrHigher). After a binary or unary operator it
  parses an element without that lookahead, so `ok && <Foo extends bar />`
  stays an element. The start of the input, a line break, which may start a
  statement, and an expression container's `{` count; so do the
  punctuators and keywords an AssignmentExpression follows. }
function TGocciaJSXTransformer.StartsAssignmentExpression: Boolean;
var
  Last, WordStart: Integer;
  C, Before: Char;
  Word: string;
begin
  if FLastTokenKind <> ltkOperator then
    Exit(FLastTokenKind in [ltkNone, ltkLineBreak]);
  Last := FLastSignificant;
  if Last = 0 then
    Exit(True);
  C := FSource[Last];
  if IsIdentifierPart(C) then
  begin
    WordStart := Last;
    while (WordStart > 1) and IsIdentifierPart(FSource[WordStart - 1]) do
      Dec(WordStart);
    Word := Copy(FSource, WordStart, Last - WordStart + 1);
    Exit((Word = KEYWORD_RETURN) or (Word = KEYWORD_THROW) or
      (Word = KEYWORD_CASE) or (Word = KEYWORD_YIELD) or (Word = KEYWORD_OF));
  end;
  if Last > 1 then
    Before := FSource[Last - 1]
  else
    Before := #0;
  case C of
    '(', '[', '{', ',', ';', ':':
      Result := True;
    // `?` but not `??`; `?.` is no operator before a `<`.
    '?':
      Result := Before <> '?';
    // `...`, a spread or rest element.
    '.':
      Result := Before = '.';
    // `=>`, but not `>`, `>>` or `>>>`.
    '>':
      Result := Before = '=';
    // `=` and every compound assignment, but not `==`, `!=`, `<=` or `>=`
    // (`<<=`, `>>=` and `>>>=` are assignments).
    '=':
      Result := not CharInSet(Before, ['=', '!', '<', '>']) or
        ((Last > 2) and CharInSet(Before, ['<', '>']) and
         (FSource[Last - 2] = Before));
  else
    Result := False;
  end;
end;

// The index after the identifier characters that start at AIndex.
function TGocciaJSXTransformer.IdentifierEndAt(const AIndex: Integer): Integer;
begin
  Result := AIndex;
  while (Result <= Length(FSource)) and IsIdentifierPart(FSource[Result]) do
    Inc(Result);
end;

function TGocciaJSXTransformer.IsIdentifierStart(const AChar: Char): Boolean;
begin
  Result := CharInSet(AChar, ['a'..'z', 'A'..'Z', '_', '$']);
end;

function TGocciaJSXTransformer.IsIdentifierPart(const AChar: Char): Boolean;
begin
  Result := CharInSet(AChar, ['a'..'z', 'A'..'Z', '0'..'9', '_', '$']);
end;

procedure TGocciaJSXTransformer.SkipWhitespace;
begin
  while not IsAtEnd and CharInSet(CurrentChar, [' ', #9, #13, #10]) do
    AdvanceInput;
end;

// Whitespace and comments between attributes. TSX allows a comment wherever
// an attribute name could go, and `// biome-ignore ...` on the line above the
// attribute it covers is the everyday case. Neither the comment nor the
// whitespace around it reaches the output: an attribute list is collapsed
// into one object literal, so this region carries no positions of its own.
procedure TGocciaJSXTransformer.SkipJSXAttributeTrivia;
var
  CommentStart: Integer;
begin
  while not IsAtEnd do
  begin
    SkipWhitespace;
    if IsAtEnd or (CurrentChar <> '/') then
      Exit;

    CommentStart := FPos;
    if PeekAt(1) = '/' then
    begin
      while not IsAtEnd and (CurrentChar <> #10) do
        AdvanceInput;
      NoteToken(jtkLineComment, CommentStart, FPos);
    end
    else if PeekAt(1) = '*' then
    begin
      AdvanceInput;
      AdvanceInput;
      while not IsAtEnd and
            not ((CurrentChar = '*') and (PeekAt(1) = '/')) do
        AdvanceInput;
      if not IsAtEnd then
      begin
        AdvanceInput;
        AdvanceInput;
        NoteToken(jtkBlockComment, CommentStart, FPos);
      end;
    end
    else
      // A lone '/' is the '/>' of a self-closing tag, or an error the
      // attribute scan reports with its own position.
      Exit;
  end;
end;

function TGocciaJSXTransformer.ReadJSXTagName: string;
var
  SB: TStringBuffer;
  SegmentStart: Integer;
begin
  SB := TStringBuffer.Create;
  SegmentStart := FPos;
  while not IsAtEnd and IsIdentifierPart(CurrentChar) do
  begin
    SB.AppendChar(CurrentChar);
    AdvanceInput;
  end;
  NoteToken(jtkJSXIdentifier, SegmentStart, FPos);
  while not IsAtEnd and (CurrentChar = '.') do
  begin
    SB.AppendChar('.');
    NoteToken(jtkPunctuator, FPos, FPos + 1);
    AdvanceInput;
    SegmentStart := FPos;
    while not IsAtEnd and IsIdentifierPart(CurrentChar) do
    begin
      SB.AppendChar(CurrentChar);
      AdvanceInput;
    end;
    NoteToken(jtkJSXIdentifier, SegmentStart, FPos);
  end;
  Result := SB.ToString;
end;

// The index of the first character at or after AIndex that is not whitespace
// or part of a comment.
function TGocciaJSXTransformer.SkipTriviaAt(const AIndex: Integer): Integer;
begin
  Result := AIndex;
  while Result <= Length(FSource) do
  begin
    if CharInSet(FSource[Result], [' ', #9, #10, #13]) then
      Inc(Result)
    else if (FSource[Result] = '/') and (Result < Length(FSource)) and
            (FSource[Result + 1] = '/') then
    begin
      while (Result <= Length(FSource)) and (FSource[Result] <> #10) do
        Inc(Result);
    end
    else if (FSource[Result] = '/') and (Result < Length(FSource)) and
            (FSource[Result + 1] = '*') then
    begin
      Inc(Result, 2);
      while (Result < Length(FSource)) and
            not ((FSource[Result] = '*') and (FSource[Result + 1] = '/')) do
        Inc(Result);
      Inc(Result, 2);
    end
    else
      Exit;
  end;
end;

// The index after the string or template that opens at AIndex, or 0 when it
// does not close: a quote's string ends at a line break. A template's
// substitutions are skipped whole, with the strings, templates and comments
// inside them, so a closing brace or a backtick in one does not end the
// template. ADepth bounds how deep substitutions nest.
function TGocciaJSXTransformer.SkipQuotedAt(const AIndex,
  ADepth: Integer): Integer;
var
  Quote, C: Char;
  BraceDepth: Integer;
begin
  if ADepth > MAX_JSX_DEPTH then
    Exit(0);
  Quote := FSource[AIndex];
  Result := AIndex + 1;
  while Result <= Length(FSource) do
  begin
    C := FSource[Result];
    if C = '\' then
      Inc(Result, 2)
    else if C = Quote then
      Exit(Result + 1)
    else if (Quote <> '`') and (C = #10) then
      Exit(0)
    else if (Quote = '`') and (C = '$') and (Result < Length(FSource)) and
            (FSource[Result + 1] = '{') then
    begin
      Inc(Result, 2);
      BraceDepth := 1;
      while (Result <= Length(FSource)) and (BraceDepth > 0) do
      begin
        C := FSource[Result];
        if CharInSet(C, ['''', '"', '`']) then
        begin
          Result := SkipQuotedAt(Result, ADepth + 1);
          if Result = 0 then
            Exit;
          Continue;
        end;
        if (C = '/') and (Result < Length(FSource)) and
           CharInSet(FSource[Result + 1], ['/', '*']) then
        begin
          Result := SkipTriviaAt(Result);
          Continue;
        end;
        if C = '{' then
          Inc(BraceDepth)
        else if C = '}' then
          Dec(BraceDepth);
        Inc(Result);
      end;
    end
    else
      Inc(Result);
  end;
  Result := 0;
end;

(* The index of the `}` that closes the expression container whose contents
  start at AIndex, past the strings, templates, comments and regular
  expression literals inside it, so a brace in one of them neither closes
  nor opens anything; Length(FSource) + 1 when it does not close. A `/`
  starts a regular expression where an operand may start: at the start,
  after a punctuator other than a closing bracket, or after a keyword that
  takes an operand. A regular expression runs to its unescaped `/` outside
  a class, and one that meets a line break first was a division. A `<` there
  that opens a JSX element is skipped as JSX (JSXElementEndAt), so the text
  and tags inside it are not read as code; one that opens none is an
  operator. ADepth bounds how deep containers and elements nest. *)
function TGocciaJSXTransformer.ContainerEndAt(const AIndex,
  ADepth: Integer): Integer;
var
  Depth, Next, WordStart: Integer;
  C, LastSignificant: Char;
  InClass, IsRegex: Boolean;
  LastWord: string;
begin
  if ADepth > MAX_JSX_DEPTH then
    Exit(Length(FSource) + 1);
  Result := AIndex;
  Depth := 1;
  LastSignificant := '{';
  LastWord := '';
  while Result <= Length(FSource) do
  begin
    C := FSource[Result];
    if CharInSet(C, ['''', '"', '`']) then
    begin
      Next := SkipQuotedAt(Result, ADepth);
      if Next = 0 then
        Exit(Length(FSource) + 1);
      Result := Next;
      LastSignificant := C;
      LastWord := '';
      Continue;
    end;
    if (C = '/') and (Result < Length(FSource)) and
       CharInSet(FSource[Result + 1], ['/', '*']) then
    begin
      Result := SkipTriviaAt(Result);
      Continue;
    end;
    if CharInSet(C, [' ', #9, #10, #13]) then
    begin
      Inc(Result);
      Continue;
    end;
    if IsIdentifierPart(C) then
    begin
      WordStart := Result;
      Result := IdentifierEndAt(Result);
      LastWord := Copy(FSource, WordStart, Result - WordStart);
      LastSignificant := 'a';
      Continue;
    end;
    if CharInSet(C, ['/', '<']) then
    begin
      if LastSignificant = 'a' then
        IsRegex := (LastWord = KEYWORD_RETURN) or (LastWord = KEYWORD_TYPEOF) or
          (LastWord = KEYWORD_INSTANCEOF) or (LastWord = KEYWORD_IN) or
          (LastWord = KEYWORD_OF) or (LastWord = KEYWORD_NEW) or
          (LastWord = KEYWORD_DELETE) or (LastWord = KEYWORD_VOID) or
          (LastWord = KEYWORD_THROW) or (LastWord = KEYWORD_CASE) or
          (LastWord = KEYWORD_YIELD) or (LastWord = KEYWORD_AWAIT)
      else
        IsRegex := not CharInSet(LastSignificant, [')', ']', '}', '''', '"', '`']);
      if IsRegex and (C = '<') then
      begin
        Next := JSXElementEndAt(Result, ADepth + 1);
        if Next > 0 then
        begin
          Result := Next;
          LastSignificant := ')';
          LastWord := '';
          Continue;
        end;
      end
      else if IsRegex then
      begin
        Next := Result + 1;
        InClass := False;
        while (Next <= Length(FSource)) and (FSource[Next] <> #10) do
        begin
          if FSource[Next] = '\' then
            Inc(Next)
          else if FSource[Next] = '[' then
            InClass := True
          else if FSource[Next] = ']' then
            InClass := False
          else if (FSource[Next] = '/') and not InClass then
            Break;
          Inc(Next);
        end;
        if (Next <= Length(FSource)) and (FSource[Next] = '/') then
        begin
          Result := IdentifierEndAt(Next + 1);
          LastSignificant := ')';
          LastWord := '';
          Continue;
        end;
      end;
    end;
    if C = '{' then
      Inc(Depth)
    else if C = '}' then
    begin
      Dec(Depth);
      if Depth = 0 then
        Exit;
    end;
    LastSignificant := C;
    LastWord := '';
    Inc(Result);
  end;
end;

(* The index after the JSX element or fragment whose `<` is at AIndex, or 0
  when none opens there or it does not close: what ContainerEndAt skips. A
  tag's attribute values are strings, which in JSX have no escapes,
  expression containers, or elements; a child is text, a container or an
  element, and text holds no brace. ADepth bounds how deep they nest. *)
function TGocciaJSXTransformer.JSXElementEndAt(const AIndex,
  ADepth: Integer): Integer;

  function NameEndAt(const AStart: Integer): Integer;
  begin
    Result := AStart;
    while (Result <= Length(FSource)) and
          (IsIdentifierPart(FSource[Result]) or
           CharInSet(FSource[Result], ['.', '-', ':'])) do
      Inc(Result);
  end;

var
  I, NameEnd, TypeArgumentsStart, StoppedAt, Quoted: Integer;
  Name: string;
  Quote: Char;
begin
  Result := 0;
  if ADepth > MAX_JSX_DEPTH then
    Exit;
  I := AIndex + 1;
  if I > Length(FSource) then
    Exit;
  if FSource[I] = '>' then
  begin
    Name := '';
    Inc(I);
  end
  else
  begin
    if not IsIdentifierStart(FSource[I]) then
      Exit;
    NameEnd := NameEndAt(I);
    Name := Copy(FSource, I, NameEnd - I);
    I := NameEnd;
    TypeArgumentsStart := JSXTypeArgumentsStart(I);
    if TypeArgumentsStart > 0 then
    begin
      I := JSXTypeArgumentsEnd(TypeArgumentsStart, StoppedAt);
      if I = 0 then
        Exit;
    end;
    while True do
    begin
      I := SkipTriviaAt(I);
      if I > Length(FSource) then
        Exit;
      case FSource[I] of
        '/':
          begin
            if (I < Length(FSource)) and (FSource[I + 1] = '>') then
              Exit(I + 2);
            Exit;
          end;
        '>':
          begin
            Inc(I);
            Break;
          end;
        '{':
          begin
            I := ContainerEndAt(I + 1, ADepth + 1);
            if I > Length(FSource) then
              Exit;
            Inc(I);
          end;
      else
        if not IsIdentifierStart(FSource[I]) then
          Exit;
        I := SkipTriviaAt(NameEndAt(I));
        if (I <= Length(FSource)) and (FSource[I] = '=') then
        begin
          I := SkipTriviaAt(I + 1);
          if I > Length(FSource) then
            Exit;
          case FSource[I] of
            '"', '''':
              begin
                Quote := FSource[I];
                Quoted := I + 1;
                while (Quoted <= Length(FSource)) and
                      (FSource[Quoted] <> Quote) do
                  Inc(Quoted);
                if Quoted > Length(FSource) then
                  Exit;
                I := Quoted + 1;
              end;
            '{':
              begin
                I := ContainerEndAt(I + 1, ADepth + 1);
                if I > Length(FSource) then
                  Exit;
                Inc(I);
              end;
            '<':
              begin
                I := JSXElementEndAt(I, ADepth + 1);
                if I = 0 then
                  Exit;
              end;
          else
            Exit;
          end;
        end;
      end;
    end;
  end;

  // Children, up to the closing tag that names this element.
  while I <= Length(FSource) do
    case FSource[I] of
      '{':
        begin
          I := ContainerEndAt(I + 1, ADepth + 1);
          if I > Length(FSource) then
            Exit;
          Inc(I);
        end;
      '}':
        Exit;
      '<':
        if (I < Length(FSource)) and (FSource[I + 1] = '/') then
        begin
          I := SkipTriviaAt(I + 2);
          NameEnd := NameEndAt(I);
          if Copy(FSource, I, NameEnd - I) <> Name then
            Exit;
          I := SkipTriviaAt(NameEnd);
          if (I > Length(FSource)) or (FSource[I] <> '>') then
            Exit;
          Exit(I + 1);
        end
        else
        begin
          I := JSXElementEndAt(I, ADepth + 1);
          if I = 0 then
            Exit;
        end;
    else
      Inc(I);
    end;
end;

// Where the type arguments after a tag name at AIndex open, as in
// `<Foo<string> />`, past whitespace and comments: the index of their `<`,
// or 0 when there are none.
function TGocciaJSXTransformer.JSXTypeArgumentsStart(
  const AIndex: Integer): Integer;
begin
  Result := SkipTriviaAt(AIndex);
  if (Result > Length(FSource)) or (FSource[Result] <> '<') then
    Result := 0;
end;

{ Where the type argument list that opens at AStart, a `<`, ends: the index
  after its matching `>`, or 0 when it does not close, with AStoppedAt where
  the search stopped. A `>` in a function type's `=>`, a string, a template
  or a comment does not count. A `;` or a closing bracket outside every
  bracket the list opened ends the search, so a `<` that opens no list costs
  a scan of its own statement, not of the rest of the file. }
function TGocciaJSXTransformer.JSXTypeArgumentsEnd(const AStart: Integer;
  out AStoppedAt: Integer): Integer;
var
  Index, Depth, BracketDepth, QuotedEnd: Integer;
  C: Char;
begin
  Result := 0;
  Index := AStart;
  Depth := 0;
  BracketDepth := 0;
  try
    while Index <= Length(FSource) do
    begin
      C := FSource[Index];
      if (C = '/') and (Index < Length(FSource)) and
         CharInSet(FSource[Index + 1], ['/', '*']) then
      begin
        Index := SkipTriviaAt(Index);
        Continue;
      end;
      case C of
        '''', '"', '`':
          begin
            QuotedEnd := SkipQuotedAt(Index, 0);
            if QuotedEnd = 0 then
              Exit;
            Index := QuotedEnd;
            Continue;
          end;
        '=':
          if (Index < Length(FSource)) and (FSource[Index + 1] = '>') then
            Inc(Index);
        '<':
          Inc(Depth);
        '>':
          begin
            Dec(Depth);
            if Depth = 0 then
              Exit(Index + 1);
          end;
        '(', '[', '{':
          Inc(BracketDepth);
        ')', ']', '}':
          begin
            Dec(BracketDepth);
            if BracketDepth < 0 then
              Exit;
          end;
        ';':
          if BracketDepth = 0 then
            Exit;
      end;
      Inc(Index);
    end;
  finally
    AStoppedAt := Index;
  end;
end;

{ An element's type arguments are TypeScript's to check and erased at run
  time. They are copied, with the comments and line breaks before them, to
  where the type arguments of the factory call go, `createElement<string>(`,
  so the parser reads them as the type syntax they are (it accepts type
  arguments after text a preprocessor wrote in any file, see
  TGocciaParser.TryCollectCallExpressionTypeArguments) and every token and
  comment in them keeps its place in the file. }
procedure TGocciaJSXTransformer.CopyJSXTypeArguments(const ATagName: string);
var
  ListEnd, StoppedAt, QuotedEnd: Integer;
  C: Char;
begin
  ListEnd := JSXTypeArgumentsEnd(JSXTypeArgumentsStart(FPos), StoppedAt);
  if ListEnd = 0 then
    RaiseJSXError(Format('JSX: Unterminated type arguments in <%s>',
      [ATagName]));

  AddIdentityMapping;
  while FPos < ListEnd do
  begin
    C := CurrentChar;
    if CharInSet(C, ['''', '"', '`']) then
      QuotedEnd := SkipQuotedAt(FPos, 0)
    else if (C = '/') and CharInSet(PeekAt(1), ['/', '*']) then
      QuotedEnd := SkipTriviaAt(FPos)
    else
      QuotedEnd := 0;
    if QuotedEnd > 0 then
    begin
      // Strings, templates and comments are copied as they are.
      while (FPos < QuotedEnd) and (FPos < ListEnd) do
      begin
        C := CurrentChar;
        CopyChar;
        if C = #10 then
          AddIdentityMapping;
      end;
      Continue;
    end;
    CopyChar;
    if C = #10 then
      AddIdentityMapping
    else if (C = '<') and (CurrentChar = '<') then
      // `<<T>(x: T) => T>` opens a list with a generic function type, and
      // the lexer would read the two angles as a shift.
      Emit(' ');
  end;
end;

function TGocciaJSXTransformer.EscapeJSString(const AText: string): string;
var
  SB: TStringBuffer;
  I: Integer;
  C: Char;
begin
  SB := TStringBuffer.Create(Length(AText));
  for I := 1 to Length(AText) do
  begin
    C := AText[I];
    case C of
      '\': SB.Append('\\');
      '"': SB.Append('\"');
      #10: SB.Append('\n');
      #13: SB.Append('\r');
      #9:  SB.Append('\t');
    else
      SB.AppendChar(C);
    end;
  end;
  Result := SB.ToString;
end;

function TGocciaJSXTransformer.FormatPropertyKey(const AName: string): string;
var
  I: Integer;
  NeedsQuoting: Boolean;
begin
  NeedsQuoting := False;
  for I := 1 to Length(AName) do
  begin
    if not CharInSet(AName[I], ['a'..'z', 'A'..'Z', '0'..'9', '_', '$']) then
    begin
      NeedsQuoting := True;
      Break;
    end;
  end;
  if NeedsQuoting then
    Result := '"' + AName + '"'
  else
    Result := AName;
end;

function TGocciaJSXTransformer.TrimJSXWhitespace(const AText: string): string;
var
  Lines: TStringList;
  SB: TStringBuffer;
  I: Integer;
  Line: string;
  First: Boolean;
  HasNewline: Boolean;
begin
  if AText = '' then
    Exit('');

  HasNewline := (Pos(#10, AText) > 0) or (Pos(#13, AText) > 0);
  if not HasNewline then
    Exit(AText);

  Lines := CreateTextLines(AText);
  try
    SB := TStringBuffer.Create;
    First := True;

    for I := 0 to Lines.Count - 1 do
    begin
      Line := Lines[I];
      if I = 0 then
        Line := TrimRight(Line)
      else if I = Lines.Count - 1 then
        Line := TrimLeft(Line)
      else
        Line := Trim(Line);

      if Line <> '' then
      begin
        if not First then
          SB.AppendChar(' ');
        SB.Append(Line);
        First := False;
      end;
    end;

    Result := SB.ToString;
  finally
    Lines.Free;
  end;
end;

procedure TGocciaJSXTransformer.TransformJSXElement;
var
  TagName: string;
  StartLine, StartColumn: Integer;
  IsFragment, IsSelfClosing: Boolean;
  HadAttributes: Boolean;
  TagIsLowercase: Boolean;
  TagEndLine, StartOffset: Integer;
begin
  Inc(FJSXDepth);
  try
    if FJSXDepth > MAX_JSX_DEPTH then
      RaiseJSXError(Format(
        'JSX: Nesting depth exceeded %d (likely runaway scan on non-JSX input)',
        [MAX_JSX_DEPTH]));

    FHasJSX := True;
    StartLine := FLine;
    StartColumn := FColumn;
    StartOffset := FPos;

    NoteToken(jtkPunctuator, FPos, FPos + 1);
    AdvanceInput;

    if CurrentChar = '>' then
    begin
      IsFragment := True;
      TagName := '';
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
    end
    else
    begin
      IsFragment := False;
      TagName := ReadJSXTagName;
    end;

    { An element is rewritten whole, so nothing inside the factory call is a
      copy of anything but its type arguments. Its two edges still correspond
      exactly, and anchoring them is what lets a statement whose text ends at
      an element — a `const` with no semicolon, an expression statement
      closed by ASI — report the range it actually covers. }
    FOriginRuns.NoteAnchor(FOutput.Length, StartOffset - 1);
    EmitMapped(FFactoryName, StartLine, StartColumn);
    if not IsFragment and (JSXTypeArgumentsStart(FPos) > 0) then
      CopyJSXTypeArguments(TagName);
    Emit('(');

    if IsFragment then
    begin
      Emit(FFragmentName);
      Emit(', null');
      EmitJSXChildren('');
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    TagIsLowercase := (Length(TagName) > 0) and CharInSet(TagName[1], ['a'..'z']);
    if TagIsLowercase then
      Emit('"' + TagName + '"')
    else
      Emit(TagName);

    // The gap between the tag name and the first attribute belongs to the
    // attribute list's line accounting, so its line terminators are counted
    // here and handed on rather than silently dropped.
    TagEndLine := FLine;
    SkipWhitespace;

    IsSelfClosing := False;
    if not IsAtEnd and (CurrentChar = '/') and (PeekAt(1) = '>') then
    begin
      IsSelfClosing := True;
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
      AdvanceInput;
      AdvanceInput;
      Emit(', null)');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    if not IsAtEnd and (CurrentChar = '>') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      Emit(', null');
      EmitJSXChildren(TagName);
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    Emit(', ');
    EmitJSXAttributes(FLine - TagEndLine, HadAttributes);

    SkipWhitespace;
    if not IsAtEnd and (CurrentChar = '/') and (PeekAt(1) = '>') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
      AdvanceInput;
      AdvanceInput;
      if not HadAttributes then
        Emit('null');
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    if not IsAtEnd and (CurrentChar = '>') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      if not HadAttributes then
        Emit('null');
      EmitJSXChildren(TagName);
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    // Only reachable at end of input: EmitJSXAttributes stops at '>', '/>' or
    // end of input, so falling through here means the opening tag was never
    // closed. Report it instead of leaving an unbalanced factory call behind.
    RaiseJSXError(Format('JSX: Unterminated opening tag <%s>', [TagName]));
  finally
    Dec(FJSXDepth);
  end;
end;

procedure TGocciaJSXTransformer.EmitJSXAttributes(
  const ALeadingNewlines: Integer; out AHadAttributes: Boolean);
type
  TAttrSegmentKind = (askObject, askSpread);
  TAttrSegment = record
    Kind: TAttrSegmentKind;
    Content: string;
    { Where this segment's text came from, in the segment's own coordinates.
      An attribute list is accumulated into a buffer and emitted only once the
      whole list has been read — the spreads in it decide whether it becomes
      one object literal or an `Object.assign` — so the correspondences are
      collected buffer-relative and shifted into the output when it lands. }
    Runs: TGocciaOriginRuns;
  end;
var
  Segments: array of TAttrSegment;
  SegmentCount: Integer;
  CurrentObjAttrs: TStringBuffer;
  CurrentObjRuns: TGocciaOriginRuns;
  AttrCount: Integer;
  AttrName: string;
  ValueStart, ValueEnd: Integer;
  ValueLine, ValueColumn: Integer;
  I: Integer;
  GuardPosition: Integer;
  HasSpread: Boolean;
  PendingNewlines, TriviaLine: Integer;
  ValuePrefix, RawExpr, RawSlice: string;
  SubResult: TGocciaJSXTransformResult;
  NameStart, QuoteStart, ValueShift: Integer;

  { Line terminators the trivia scan consumed are replayed into the object
    literal the attribute list becomes. Without them the whole list collapses
    onto one generated line, and since no source-map mapping is added inside
    an attribute value, every position in a multi-line attribute expression —
    the body of an inline event handler, most often — resolves back to the
    tag's own line instead of the line it was written on. A newline inside an
    object literal is insignificant, so replaying costs nothing. }
  procedure AppendPendingNewlines;
  var
    Index: Integer;
  begin
    for Index := 1 to PendingNewlines do
      CurrentObjAttrs.AppendChar(#10);
    PendingNewlines := 0;
  end;

  procedure AppendAttributeSeparator;
  begin
    if AttrCount > 0 then
      CurrentObjAttrs.AppendChar(',')
    else
      CurrentObjAttrs.AppendChar('{');
    AppendPendingNewlines;
  end;

  procedure FlushObjectAttrs;
  begin
    if AttrCount > 0 then
    begin
      CurrentObjAttrs.Append(' }');
      Inc(SegmentCount);
      SetLength(Segments, SegmentCount);
      Segments[SegmentCount - 1].Kind := askObject;
      Segments[SegmentCount - 1].Content := CurrentObjAttrs.ToString;
      Segments[SegmentCount - 1].Runs := CurrentObjRuns;
      CurrentObjRuns.Reset;
      CurrentObjAttrs.Clear;
      AttrCount := 0;
    end;
  end;

  { An attribute value reaches the output unchanged apart from the JSX inside
    it, so its own map is the sub-transform's — or, when there was no JSX to
    rewrite, one run over the whole slice. }
  procedure NoteAttributeValue(const ABufferOffset, AOriginalOffset: Integer;
    const AResult: TGocciaJSXTransformResult);
  begin
    if Assigned(AResult.OriginMap) then
      CurrentObjRuns.AppendShifted(AResult.OriginMap.Runs, ABufferOffset,
        AOriginalOffset)
    else
      CurrentObjRuns.NoteCopy(ABufferOffset, AOriginalOffset,
        Length(AResult.Source));
  end;

begin
  AHadAttributes := False;
  HasSpread := False;
  SegmentCount := 0;
  AttrCount := 0;
  PendingNewlines := ALeadingNewlines;
  CurrentObjAttrs := TStringBuffer.Create;
  // A local record's unmanaged fields start as whatever was on the stack.
  CurrentObjRuns.Reset;
  GuardPosition := 0;
  while not IsAtEnd do
  begin
    RequireScanProgress(GuardPosition, scAttributes);
    TriviaLine := FLine;
    SkipJSXAttributeTrivia;
    Inc(PendingNewlines, FLine - TriviaLine);
    if IsAtEnd or (CurrentChar = '>') or ((CurrentChar = '/') and (PeekAt(1) = '>')) then
    begin
      if AttrCount > 0 then
        AppendPendingNewlines;
      Break;
    end;

    AHadAttributes := True;

    if (CurrentChar = '{') and (PeekAt(1) = '.') and (PeekAt(2) = '.') and (PeekAt(3) = '.') then
    begin
      HasSpread := True;
      if AttrCount > 0 then
        AppendPendingNewlines;
      FlushObjectAttrs;
      PendingNewlines := 0;

      NoteToken(jtkPunctuator, FPos, FPos + 1);
      NoteToken(jtkPunctuator, FPos + 1, FPos + 4);
      AdvanceInput;
      AdvanceInput;
      AdvanceInput;
      AdvanceInput;

      ValueStart := FPos;
      ValueEnd := ContainerEndAt(FPos, 0);
      while not IsAtEnd and (FPos < ValueEnd) do
        AdvanceInput;
      Inc(SegmentCount);
      SetLength(Segments, SegmentCount);
      Segments[SegmentCount - 1].Kind := askSpread;
      RawSlice := Copy(FSource, ValueStart, FPos - ValueStart);
      Segments[SegmentCount - 1].Content := Trim(RawSlice);
      // A spread is copied through untouched, so the whole segment is one run.
      Segments[SegmentCount - 1].Runs.NoteCopy(0,
        ValueStart - 1 + (Length(RawSlice) - Length(TrimLeft(RawSlice))),
        Length(Segments[SegmentCount - 1].Content));
      if not IsAtEnd then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
      end;
      Continue;
    end;

    if (CurrentChar = '{') and (PeekAt(1) <> '.') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      AttrName := '';
      NameStart := FPos;
      while not IsAtEnd and IsIdentifierPart(CurrentChar) do
      begin
        AttrName := AttrName + CurrentChar;
        AdvanceInput;
      end;
      NoteToken(jtkIdentifier, NameStart, FPos);
      if not IsAtEnd and (CurrentChar = '}') then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
      end;
      AppendAttributeSeparator;
      CurrentObjAttrs.Append(' ' + FormatPropertyKey(AttrName) + ': ' + AttrName);
      Inc(AttrCount);
      Continue;
    end;

    AttrName := '';
    NameStart := FPos;
    while not IsAtEnd and IsIdentifierPart(CurrentChar) do
    begin
      AttrName := AttrName + CurrentChar;
      AdvanceInput;
    end;
    while not IsAtEnd and (CurrentChar = '-') do
    begin
      AttrName := AttrName + CurrentChar;
      AdvanceInput;
      while not IsAtEnd and IsIdentifierPart(CurrentChar) do
      begin
        AttrName := AttrName + CurrentChar;
        AdvanceInput;
      end;
    end;
    NoteToken(jtkJSXIdentifier, NameStart, FPos);

    AppendAttributeSeparator;

    SkipWhitespace;

    if not IsAtEnd and (CurrentChar = '=') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      SkipWhitespace;

      QuoteStart := FPos;
      if not IsAtEnd and (CurrentChar = '"') then
      begin
        AdvanceInput;
        ValueStart := FPos;
        while not IsAtEnd and (CurrentChar <> '"') do
        begin
          if CurrentChar = '\' then
            AdvanceInput;
          if not IsAtEnd then
            AdvanceInput;
        end;
        CurrentObjAttrs.Append(' ' + FormatPropertyKey(AttrName) + ': "' + EscapeJSString(Copy(FSource, ValueStart, FPos - ValueStart)) + '"');
        if not IsAtEnd then
          AdvanceInput;
        NoteToken(jtkString, QuoteStart, FPos);
      end
      else if not IsAtEnd and (CurrentChar = '''') then
      begin
        AdvanceInput;
        ValueStart := FPos;
        while not IsAtEnd and (CurrentChar <> '''') do
        begin
          if CurrentChar = '\' then
            AdvanceInput;
          if not IsAtEnd then
            AdvanceInput;
        end;
        CurrentObjAttrs.Append(' ' + FormatPropertyKey(AttrName) + ': "' + EscapeJSString(Copy(FSource, ValueStart, FPos - ValueStart)) + '"');
        if not IsAtEnd then
          AdvanceInput;
        NoteToken(jtkString, QuoteStart, FPos);
      end
      else if not IsAtEnd and (CurrentChar = '{') then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
        ValueStart := FPos;
        ValueLine := FLine;
        ValueColumn := FColumn;
        ValueEnd := ContainerEndAt(FPos, 0);
        while not IsAtEnd and (FPos < ValueEnd) do
          AdvanceInput;
        RawSlice := Copy(FSource, ValueStart, FPos - ValueStart);
        RawExpr := Trim(RawSlice);
        try
          SubResult := TGocciaJSXTransformer.Transform(RawExpr, FFileName,
            FFactoryName, FFragmentName, FCollectTokens);
        except
          on E: TGocciaError do
          begin
            RebaseNestedExpressionError(E, RawSlice, ValueLine, ValueColumn);
            raise;
          end;
        end;
        try
          ValuePrefix := ' ' + FormatPropertyKey(AttrName) + ': ';
          ValueShift := ValueStart - 1 +
            (Length(RawSlice) - Length(TrimLeft(RawSlice)));
          NoteAttributeValue(CurrentObjAttrs.Length + Length(ValuePrefix),
            ValueShift, SubResult);
          NoteNestedTokens(SubResult.Tokens, ValueShift);
          CurrentObjAttrs.Append(ValuePrefix + SubResult.Source);
        finally
          SubResult.SourceMap.Free;
          SubResult.OriginMap.Free;
        end;
        if not IsAtEnd then
        begin
          NoteToken(jtkPunctuator, FPos, FPos + 1);
          AdvanceInput;
        end;
      end;
    end
    else
      CurrentObjAttrs.Append(' ' + FormatPropertyKey(AttrName) + ': true');

    Inc(AttrCount);
  end;

  FlushObjectAttrs;

  if SegmentCount = 0 then
  begin
    AHadAttributes := False;
    Exit;
  end;

  if not HasSpread and (SegmentCount = 1) and (Segments[0].Kind = askObject) then
  begin
    FOriginRuns.AppendShifted(Segments[0].Runs, FOutput.Length, 0);
    Emit(Segments[0].Content);
  end
  else
  begin
    Emit('Object.assign({}');
    for I := 0 to SegmentCount - 1 do
    begin
      Emit(', ');
      FOriginRuns.AppendShifted(Segments[I].Runs, FOutput.Length, 0);
      Emit(Segments[I].Content);
    end;
    Emit(')');
  end;
end;

procedure TGocciaJSXTransformer.EmitJSXChildren(const ATagName: string);
var
  Text: string;
  ChildStartLine, ChildStartColumn: Integer;
  ContainerEnd: Integer;
  GuardPosition: Integer;
  TextStart: Integer;
  ContainerComments: TGocciaJSXTokenArray;
begin
  GuardPosition := 0;
  while not IsAtEnd do
  begin
    RequireScanProgress(GuardPosition, scChildren);
    if CurrentChar = '<' then
    begin
      if PeekAt(1) = '/' then
      begin
        if ATagName = '' then
        begin
          NoteToken(jtkPunctuator, FPos, FPos + 1);
          NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
          AdvanceInput;
          AdvanceInput;
          if not IsAtEnd and (CurrentChar = '>') then
          begin
            NoteToken(jtkPunctuator, FPos, FPos + 1);
            AdvanceInput;
          end;
        end
        else
          ExpectJSXClosingTag(ATagName);
        Exit;
      end;

      ChildStartLine := FLine;
      ChildStartColumn := FColumn;
      Emit(', ');
      FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
        ChildStartLine - 1, ChildStartColumn - 1);
      TransformJSXElement;
    end
    else if CurrentChar = '{' then
    begin
      ChildStartLine := FLine;
      ChildStartColumn := FColumn;
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      // A container holding nothing but comments is how JSX writes a comment
      // between children. It has no child, so it contributes no argument: an
      // emitted `, ` would leave an elision (`createElement("div", null, , x)`)
      // that fails to parse.
      ContainerComments := nil;
      if IsCommentOnlyJSXExpression(ContainerEnd, ContainerComments) then
      begin
        NoteNestedTokens(ContainerComments, 0);
        NoteToken(jtkPunctuator, ContainerEnd, ContainerEnd + 1);
        while FPos <= ContainerEnd do
          AdvanceInput;
        Continue;
      end;
      Emit(', ');
      FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
        ChildStartLine - 1, ChildStartColumn - 1);
      CopyJSXExpression;
      if not IsAtEnd and (CurrentChar = '}') then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
      end;
    end
    else
    begin
      TextStart := FPos;
      Text := CollectJSXText;
      NoteToken(jtkJSXText, TextStart, FPos);
      Text := TrimJSXWhitespace(Text);
      if Text <> '' then
      begin
        Emit(', ');
        Emit('"' + EscapeJSString(Text) + '"');
      end;
    end;
  end;
end;

function TGocciaJSXTransformer.CollectJSXText: string;
var
  SB: TStringBuffer;
begin
  SB := TStringBuffer.Create;
  while not IsAtEnd and (CurrentChar <> '<') and (CurrentChar <> '{') do
  begin
    SB.AppendChar(CurrentChar);
    AdvanceInput;
  end;
  Result := SB.ToString;
end;

// Looks ahead from just inside a child expression container for one whose
// whole content is whitespace and comments — a block comment, a line comment,
// or nothing at all. TSX gives such a container no child, and this decides
// that before any output is produced, so the caller can drop the container
// whole. AClosingBrace returns the position of the container's closing brace.
//
// The scan reads FSource directly instead of advancing the transformer: a
// container that turns out to hold an expression must still be copied from its
// first character, comments included.
function TGocciaJSXTransformer.IsCommentOnlyJSXExpression(
  out AClosingBrace: Integer; var AComments: TGocciaJSXTokenArray): Boolean;
var
  Scan, CommentStart: Integer;

  { The comments are dropped with the container, so the lexer never sees
    them; they are kept here for the caller to record once the container is
    known to hold nothing else. }
  procedure KeepComment(const AKind: TGocciaJSXTokenKind);
  begin
    if not FCollectTokens then
      Exit;
    SetLength(AComments, Length(AComments) + 1);
    AComments[High(AComments)].Kind := AKind;
    AComments[High(AComments)].StartOffset := CommentStart - 1;
    AComments[High(AComments)].EndOffset := Scan - 1;
  end;

begin
  Result := False;
  AClosingBrace := 0;
  Scan := FPos;
  while Scan <= Length(FSource) do
  begin
    CommentStart := Scan;
    if FSource[Scan] <= ' ' then
      Inc(Scan)
    else if (FSource[Scan] = '/') and (Scan < Length(FSource)) and
            (FSource[Scan + 1] = '/') then
    begin
      while (Scan <= Length(FSource)) and (FSource[Scan] <> #10) do
        Inc(Scan);
      KeepComment(jtkLineComment);
    end
    else if (FSource[Scan] = '/') and (Scan < Length(FSource)) and
            (FSource[Scan + 1] = '*') then
    begin
      Inc(Scan, 2);
      while (Scan < Length(FSource)) and
            not ((FSource[Scan] = '*') and (FSource[Scan + 1] = '/')) do
        Inc(Scan);
      // Unterminated block comment: leave it to the ordinary copy path, which
      // reports the container as unterminated where it actually opened.
      if Scan >= Length(FSource) then
        Exit;
      Inc(Scan, 2);
      KeepComment(jtkBlockComment);
    end
    else
    begin
      Result := FSource[Scan] = '}';
      if Result then
        AClosingBrace := Scan;
      Exit;
    end;
  end;
end;

procedure TGocciaJSXTransformer.CopyJSXExpression;
var
  Depth: Integer;
  Quote: Char;
  SavedTokenKind: TLastTokenKind;
  IdStart: Integer;
  GuardPosition: Integer;
  Ident: string;
begin
  Depth := 0;
  GuardPosition := 0;
  SavedTokenKind := FLastTokenKind;
  FLastTokenKind := ltkOperator;
  // The container's `{`, consumed with the element: what follows it starts
  // an AssignmentExpression.
  FLastSignificant := FPos - 1;
  while not IsAtEnd do
  begin
    RequireScanProgress(GuardPosition, scExpression);
    case CurrentChar of
      '{':
      begin
        Inc(Depth);
        EmitSourceChar;
        AdvanceInput;
        FLastTokenKind := ltkOperator;
      end;
      '}':
      begin
        if Depth = 0 then
          Break;
        Dec(Depth);
        EmitSourceChar;
        AdvanceInput;
        FLastTokenKind := ltkExpressionEnd;
      end;
      '''', '"':
      begin
        Quote := CurrentChar;
        EmitSourceChar;
        AdvanceInput;
        while not IsAtEnd and (CurrentChar <> Quote) do
        begin
          if CurrentChar = '\' then
          begin
            EmitSourceChar;
            AdvanceInput;
          end;
          if not IsAtEnd then
          begin
            EmitSourceChar;
            AdvanceInput;
          end;
        end;
        if not IsAtEnd then
        begin
          EmitSourceChar;
          AdvanceInput;
        end;
        FLastTokenKind := ltkExpressionEnd;
      end;
      '`':
      begin
        EmitSourceChar;
        AdvanceInput;
        while not IsAtEnd and (CurrentChar <> '`') do
        begin
          if CurrentChar = '\' then
          begin
            EmitSourceChar;
            AdvanceInput;
          end
          else if (CurrentChar = '$') and (PeekAt(1) = '{') then
          begin
            // The substitution's own '}' is copied by this same loop, which
            // runs to the closing backtick — so it never reaches the '}' arm
            // below, and counting it as an open brace here left the container
            // one level deep. Its real '}' was then swallowed as a close,
            // and the scan ran on past the end of the container.
            EmitSourceChar;
            AdvanceInput;
            EmitSourceChar;
            AdvanceInput;
          end;
          if not IsAtEnd and (CurrentChar <> '`') then
          begin
            EmitSourceChar;
            AdvanceInput;
          end;
        end;
        if not IsAtEnd then
        begin
          EmitSourceChar;
          AdvanceInput;
        end;
        FLastTokenKind := ltkExpressionEnd;
      end;
      '<':
      begin
        if IsJSXStart then
          TransformJSXElement
        else
        begin
          EmitSourceChar;
          AdvanceInput;
          FLastTokenKind := ltkOperator;
        end;
      end;
      '/':
      begin
        // Inside a JSX `{...}` expression, '/' may begin a regex literal —
        // exactly the same false-positive trigger as in TransformSource.
        // Without this case, '<name>' inside a regex body would be picked up
        // by the '<' arm above and recurse on non-JSX content.
        //
        // Comment leads are filtered first, as TransformSource does and as
        // CopyRegexLiteral's contract assumes. A comment is neither operand
        // nor operator, so FLastTokenKind carries across it and the token
        // after the comment is still classified against the token before it.
        // Without this, `{/* c */ value}` read the comment as a regex body
        // and scanned on for a closing '/', and `{value /* c */}` read it as
        // a division — either way swallowing the container's own '}'.
        if PeekAt(1) = '/' then
          CopyLineComment
        else if PeekAt(1) = '*' then
          CopyBlockComment
        else if IsJSXContext then
          CopyRegexLiteral
        else
        begin
          EmitSourceChar;
          AdvanceInput;
          if not IsAtEnd and (CurrentChar = '=') then
          begin
            EmitSourceChar;
            AdvanceInput;
          end;
          FLastTokenKind := ltkOperator;
        end;
      end;
      ')', ']':
      begin
        if CurrentChar = ')' then
          CloseParen;
        EmitSourceChar;
        AdvanceInput;
        FLastTokenKind := ltkExpressionEnd;
      end;
      '(', '[', ',', ':', '?', ';', '~', '!':
      begin
        if CurrentChar = '(' then
          OpenParen;
        EmitSourceChar;
        AdvanceInput;
        FLastTokenKind := ltkOperator;
      end;
      '+', '-':
      begin
        EmitSourceChar;
        AdvanceInput;
        if not IsAtEnd and (CurrentChar = PeekAt(-1)) then
        begin
          EmitSourceChar;
          AdvanceInput;
          FLastTokenKind := ltkExpressionEnd;
        end
        else
          FLastTokenKind := ltkOperator;
      end;
      '=':
      begin
        EmitSourceChar;
        AdvanceInput;
        if not IsAtEnd and (CurrentChar = '>') then
        begin
          EmitSourceChar;
          AdvanceInput;
        end;
        FLastTokenKind := ltkOperator;
      end;
      ' ', #9, #13, #10:
      begin
        EmitSourceChar;
        AdvanceInput;
      end;
    else
      if IsIdentifierStart(CurrentChar) then
      begin
        IdStart := FPos;
        while not IsAtEnd and IsIdentifierPart(CurrentChar) do
        begin
          EmitSourceChar;
          AdvanceInput;
        end;
        Ident := Copy(FSource, IdStart, FPos - IdStart);
        FLastTokenKind := TokenKindAfterWord(Ident, IdStart);
      end
      else if CharInSet(CurrentChar, ['0'..'9']) then
      begin
        while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', '.', '_', 'a'..'f', 'A'..'F', 'n']) do
        begin
          EmitSourceChar;
          AdvanceInput;
        end;
        FLastTokenKind := ltkExpressionEnd;
      end
      else
      begin
        EmitSourceChar;
        AdvanceInput;
        FLastTokenKind := ltkOperator;
      end;
    end;
  end;
  FLastTokenKind := SavedTokenKind;
end;

procedure TGocciaJSXTransformer.ExpectJSXClosingTag(const ATagName: string);
var
  ClosingTag: string;
begin
  NoteToken(jtkPunctuator, FPos, FPos + 1);
  NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
  AdvanceInput;
  AdvanceInput;
  SkipWhitespace;
  ClosingTag := ReadJSXTagName;
  SkipWhitespace;
  if not IsAtEnd and (CurrentChar = '>') then
  begin
    NoteToken(jtkPunctuator, FPos, FPos + 1);
    AdvanceInput;
  end;
  if ClosingTag <> ATagName then
    RaiseJSXError(Format('JSX: Expected closing tag </%s> but found </%s>',
      [ATagName, ClosingTag]));
end;

procedure TGocciaJSXTransformer.ScanPragmas;
var
  SavedPos, SavedLine, SavedColumn: Integer;
  CommentStart, PragmaPos: Integer;
  CommentText, PragmaValue: string;

  function ExtractFirstWord(const AText: string; AStart: Integer): string;
  var
    I, WordStart: Integer;
  begin
    Result := '';
    I := AStart;
    while (I <= Length(AText)) and CharInSet(AText[I], [' ', #9]) do
      Inc(I);
    WordStart := I;
    while (I <= Length(AText)) and not CharInSet(AText[I], [' ', #9, #10, #13, '*', '/']) do
      Inc(I);
    if I > WordStart then
      Result := Copy(AText, WordStart, I - WordStart);
  end;

  function IsPragmaDirective(const AComment: string; const ADirective: string): Integer;
  var
    I: Integer;
  begin
    Result := 0;
    I := 1;
    while (I <= Length(AComment)) and CharInSet(AComment[I], ['/', '*', ' ', #9]) do
      Inc(I);
    if Copy(AComment, I, Length(ADirective)) = ADirective then
      Result := I;
  end;

  procedure CheckPragma(const AComment: string);
  begin
    PragmaPos := IsPragmaDirective(AComment, '@jsxFactory ');
    if PragmaPos > 0 then
    begin
      PragmaValue := ExtractFirstWord(AComment, PragmaPos + 12);
      if PragmaValue <> '' then
        FFactoryName := PragmaValue;
    end;

    PragmaPos := IsPragmaDirective(AComment, '@jsxFragment ');
    if PragmaPos > 0 then
    begin
      PragmaValue := ExtractFirstWord(AComment, PragmaPos + 13);
      if PragmaValue <> '' then
        FFragmentName := PragmaValue;
    end;
  end;

begin
  SavedPos := FPos;
  SavedLine := FLine;
  SavedColumn := FColumn;

  while not IsAtEnd do
  begin
    if CharInSet(CurrentChar, [' ', #9, #13, #10]) then
    begin
      AdvanceInput;
      Continue;
    end;

    if (CurrentChar = '/') and (PeekAt(1) = '/') then
    begin
      CommentStart := FPos;
      while not IsAtEnd and (CurrentChar <> #10) do
        AdvanceInput;
      CommentText := Copy(FSource, CommentStart, FPos - CommentStart);
      CheckPragma(CommentText);
      Continue;
    end;

    if (CurrentChar = '/') and (PeekAt(1) = '*') then
    begin
      CommentStart := FPos;
      AdvanceInput;
      AdvanceInput;
      while not IsAtEnd do
      begin
        if (CurrentChar = '*') and (PeekAt(1) = '/') then
        begin
          AdvanceInput;
          AdvanceInput;
          Break;
        end;
        AdvanceInput;
      end;
      CommentText := Copy(FSource, CommentStart, FPos - CommentStart);
      CheckPragma(CommentText);
      Continue;
    end;

    Break;
  end;

  FPos := SavedPos;
  FLine := SavedLine;
  FColumn := SavedColumn;
end;

procedure TGocciaJSXTransformer.TransformSource;
var
  C: Char;
  GuardPosition: Integer;
begin
  AddIdentityMapping;
  GuardPosition := 0;
  while not IsAtEnd do
  begin
    RequireScanProgress(GuardPosition, scSource);
    C := CurrentChar;

    if (C = '/') and (PeekAt(1) = '/') then
    begin
      CopyLineComment;
      Continue;
    end;

    if (C = '/') and (PeekAt(1) = '*') then
    begin
      CopyBlockComment;
      Continue;
    end;

    // Regex literal: '/' at an expression-start position. Without this branch,
    // the transformer would fall into CopyOperator on a single '/' and then
    // happily scan the regex body as JS source — which means '<name>' inside
    // a regex (named groups, character classes, etc.) gets mistaken for a
    // JSX opening tag, sending TransformJSXElement / EmitJSXChildren into a
    // runaway recursive descent.
    if (C = '/') and IsJSXContext then
    begin
      CopyRegexLiteral;
      Continue;
    end;

    if CharInSet(C, ['''', '"']) then
    begin
      CopyString(C);
      Continue;
    end;

    if C = '`' then
    begin
      CopyTemplate;
      Continue;
    end;

    // A line break may start a statement, so it reads as an operator —
    // except at the top level of a for header, where none can start and the
    // token before still decides what `of` is. After an expression's end it
    // is ltkLineBreak, since the expression may also go on.
    if C = #10 then
    begin
      CopyChar;
      AddIdentityMapping;
      if not InForHeader then
      begin
        if FLastTokenKind in [ltkExpressionEnd, ltkLineBreak] then
          FLastTokenKind := ltkLineBreak
        else
          FLastTokenKind := ltkOperator;
      end;
      Continue;
    end;

    if C = #13 then
    begin
      CopyChar;
      if not IsAtEnd and (CurrentChar = #10) then
        CopyChar;
      AddIdentityMapping;
      if not InForHeader then
      begin
        if FLastTokenKind in [ltkExpressionEnd, ltkLineBreak] then
          FLastTokenKind := ltkLineBreak
        else
          FLastTokenKind := ltkOperator;
      end;
      Continue;
    end;

    if CharInSet(C, [' ', #9]) then
    begin
      CopyChar;
      Continue;
    end;

    if IsJSXStart then
    begin
      TransformJSXElement;
      Continue;
    end;

    if IsIdentifierStart(C) then
    begin
      CopyIdentifierOrKeyword;
      Continue;
    end;

    if CharInSet(C, ['0'..'9']) then
    begin
      CopyNumber;
      Continue;
    end;

    CopyOperator;
  end;
end;

end.
