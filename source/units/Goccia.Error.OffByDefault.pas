unit Goccia.Error.OffByDefault;

{$I Goccia.inc}

{ What the default profile leaves out: for each construct, the switch that turns
  it on, its error message and its suggestion (ADR 0442).

  The switch is the name goccia.json uses, which goccia_config_set_language takes
  too; the command-line flag is `--` before it. A host reads it as the error's
  feature. }

interface

type
  TGocciaOffByDefault = (
    obdVar,
    obdFunctionDeclaration,
    obdFunctionExpression,
    obdAsyncFunction,
    obdGeneratorDeclaration,
    obdGeneratorExpression,
    obdAsyncGenerator,
    obdTraditionalForLoop,
    obdForInLoop,
    obdWhileLoop,
    obdDoWhileLoop,
    obdLooseEquality,
    obdLooseInequality,
    obdLabel,
    obdWithStatement,
    obdNonStrictCode,
    obdAutomaticSemicolon,
    obdArgumentsObject);

  TGocciaOffByDefaultText = record
    Switch: string;
    // For obdAutomaticSemicolon, what goes after the parser's message
    // (Goccia.SourcePipeline). '' for obdNonStrictCode, where the parser's
    // message says what strict mode refuses, and for obdArgumentsObject, where
    // the script sees the ReferenceError of any name that is not defined.
    Message: string;
    // The way to write it in the default profile; for obdNonStrictCode, what
    // goes after the parser's suggestion.
    Instead: string;
  end;

const
  OFF_BY_DEFAULT: array[TGocciaOffByDefault] of TGocciaOffByDefaultText = (
    (Switch: 'compat-var';
     Message: '''var'' declarations are not supported by default in GocciaScript';
     Instead: 'Use ''let'' or ''const'''),
    (Switch: 'compat-function';
     Message: '''function'' declarations are not supported by default in GocciaScript';
     Instead: 'Use arrow functions: const name = (...) => { ... }; for this binding, use method shorthand: ({ name(...) {} }).name'),
    (Switch: 'compat-function';
     Message: '''function'' expressions are not supported by default in GocciaScript';
     Instead: 'Use arrow functions: const f = (...) => { ... }; for wrappers needing call-site this, use method shorthand: ({ m(...) {} }).m'),
    (Switch: 'compat-function';
     Message: '''async function'' is not supported by default in GocciaScript';
     Instead: 'Use async arrow functions: const name = async (...) => { ... }; for this binding, use async method shorthand: ({ async m(...) {} }).m'),
    (Switch: 'compat-function';
     Message: '''function*'' declarations are not supported by default in GocciaScript';
     Instead: 'Use generator method shorthand: const { name } = { *name(...) {} }'),
    (Switch: 'compat-function';
     Message: '''function*'' expressions are not supported by default in GocciaScript';
     Instead: 'Use generator method shorthand: ({ *m(...) {} }).m'),
    (Switch: 'compat-function';
     Message: '''async function*'' is not supported by default in GocciaScript';
     Instead: 'Use async generator method shorthand: ({ async *m(...) {} }).m'),
    (Switch: 'compat-traditional-for-loop';
     Message: 'Traditional ''for(;;)'' loops are not supported by default in GocciaScript';
     Instead: 'Use for...of/array methods, such as for (const i of Array(n).keys()) to count'),
    (Switch: 'compat-for-in-loop';
     Message: '''for...in'' loops are not supported by default in GocciaScript';
     Instead: 'Use Object.keys()/Object.entries() with for...of'),
    (Switch: 'compat-while-loops';
     Message: '''while'' loops are not supported by default in GocciaScript';
     Instead: 'Use for...of/array methods'),
    (Switch: 'compat-while-loops';
     Message: '''do...while'' loops are not supported by default in GocciaScript';
     Instead: 'Use for...of/array methods'),
    (Switch: 'compat-loose-equality';
     Message: '''=='' (loose equality) is not supported by default in GocciaScript';
     Instead: 'Use ''==='' (strict equality)'),
    (Switch: 'compat-loose-equality';
     Message: '''!='' (loose inequality) is not supported by default in GocciaScript';
     Instead: 'Use ''!=='' (strict inequality)'),
    (Switch: 'compat-label';
     Message: 'Labeled statements are not supported by default in GocciaScript';
     Instead: 'Put the loops in a function and return from it'),
    (Switch: 'compat-non-strict-mode';
     Message: '''with'' statements are not supported by default in GocciaScript';
     Instead: 'Use explicit property access'),
    (Switch: 'compat-non-strict-mode';
     Message: '';
     Instead: 'Strict mode is on by default; --compat-non-strict-mode turns it off'),
    (Switch: 'compat-asi';
     Message: ' (automatic semicolon insertion is off by default)';
     Instead: 'End the statement with '';'''),
    (Switch: 'compat-arguments-object';
     Message: '';
     Instead: 'Use rest parameters (...args)'));

{ The suggestion of an error for AConstruct: the way to write it, then the
  flag. }
function OffByDefaultSuggestion(const AConstruct: TGocciaOffByDefault): string;

implementation

function OffByDefaultSuggestion(const AConstruct: TGocciaOffByDefault): string;
begin
  Result := OFF_BY_DEFAULT[AConstruct].Instead + ', or enable --' +
    OFF_BY_DEFAULT[AConstruct].Switch;
end;

end.
