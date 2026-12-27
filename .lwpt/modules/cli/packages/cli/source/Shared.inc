{ CLI_UNICODE_STRINGS compiles the package with UnicodeString as its string
  type, for a program whose own units use a Unicode mode such as
  delphiunicode: its option classes can then override the package's methods,
  and it can pass its own string arrays. Set it as a compiler flag of the
  whole build. The default string type stays AnsiString.

  The RTL's own string types stay AnsiString either way: values that go
  through TStringList, Format, an exception message or WriteLn convert to
  the system code page. The warnings for those conversions are off. }
{$IFDEF CLI_UNICODE_STRINGS}
  {$mode delphiunicode} {$H+}
  {$WARN IMPLICIT_STRING_CAST OFF}
  {$WARN IMPLICIT_STRING_CAST_LOSS OFF}
{$ELSE}
  {$mode delphi} {$H+}
{$ENDIF}
{$M+}
{$IFDEF PRODUCTION}
  {$optimization autoInline}
  {$overflowchecks off}
  {$rangechecks off}
  {$S-}
  {$OBJECTCHECKS OFF}
  {$C-}
{$ELSE}
  {$overflowchecks on}
  {$rangechecks on}
  {$S+}
  {$OBJECTCHECKS ON}
  {$C+}
{$ENDIF}
{$modeswitch advancedrecords}
