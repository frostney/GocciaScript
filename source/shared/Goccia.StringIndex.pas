unit Goccia.StringIndex;

{$I Goccia.inc}

// Indices into a string counted in its own UTF-16 code units, for the SysUtils
// routines that answer in the code page's bytes. SysUtils.LastDelimiter takes
// only the code page's strings: a string passed to it is converted first, so
// under a UTF-8 code page (Goccia.ProcessEncoding) it counts bytes, and a character
// above U+007F before the delimiter moves the index it answers.
// scripts/check-char-set-tests.ts refuses LastDelimiter and IsDelimiter in
// source/. No dependencies, so the build tools can use it too.

interface

{ The index of the last AChar in AText, 0 when it has none. }
function LastCharIndex(const AChar: Char; const AText: string): Integer;

implementation

function LastCharIndex(const AChar: Char; const AText: string): Integer;
begin
  Result := Length(AText);
  while (Result > 0) and (AText[Result] <> AChar) do
    Dec(Result);
end;

end.
