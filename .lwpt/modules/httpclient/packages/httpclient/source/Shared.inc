{ HTTPCLIENT_UNICODE_STRINGS builds the package with UnicodeString text, for a
  program whose own units use it. Implicit conversions to the RTL's
  AnsiString calls are then expected, so their hints stay quiet. }
{$IFDEF HTTPCLIENT_UNICODE_STRINGS}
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
