unit Goccia.Error.Suggestions;

{$I Goccia.inc}

interface

// Plain constants, not resourcestring: FPC keeps a resourcestring as an
// AnsiString, so passing one as a string argument converts and allocates on
// every call, and the parser passes one with every Consume.
const
  // Semicolons
  SSuggestAddSemicolon = 'Add a '';'' at the end of the statement';
  SSuggestAddBodyOrSemicolon = 'Add a body in braces, or a '';'' to end the declaration';

  // Closing delimiters
  SSuggestCloseBlock = 'Add a matching ''}'' to close the block';
  SSuggestCloseObject = 'Add a matching ''}'' to close the object';
  SSuggestCloseClassBody = 'Add a matching ''}'' to close the class body';
  SSuggestCloseEnum = 'Add a matching ''}'' to close the enum';
  SSuggestCloseImportList = 'Add a matching ''}'' to close the import list';
  SSuggestCloseExportList = 'Add a matching ''}'' to close the export list';
  SSuggestCloseSwitchBody = 'Add a matching ''}'' to close the switch body';
  SSuggestCloseDestructuringPattern = 'Add a matching ''}'' to close the destructuring pattern';
  SSuggestCloseParenArguments = 'Add a '')'' to close the argument list';
  SSuggestCloseParenExpression = 'Add a '')'' to close the expression';
  SSuggestCloseParenCondition = 'Add a '')'' to close the condition';
  SSuggestCloseParenParameterList = 'Add a '')'' to close the parameter list';
  SSuggestCloseParenSetterParameter = 'Add a '')'' to close the setter parameter list';
  SSuggestCloseParenForOf = 'Add a '')'' to close the for...of expression';
  SSuggestCloseParenCatchClause = 'Add a '')'' to close the catch clause';
  SSuggestCloseParenDecoratorExpression = 'Add a '')'' to close the decorator expression';
  SSuggestCloseParenConstructorArguments = 'Add a '')'' to close the constructor arguments';
  SSuggestCloseParenSwitchExpression = 'Add a '')'' to close the switch expression';
  SSuggestCloseBracketArray = 'Add a '']'' to close the array';
  SSuggestCloseBracketComputedProperty = 'Add a '']'' to close the computed property access';
  SSuggestCloseBracketComputedPropertyName = 'Add a '']'' to close the computed property name';
  SSuggestCloseBracketComputedPropertyKey = 'Add a '']'' to close the computed property key';
  SSuggestCloseBracketDestructuringPattern = 'Add a '']'' to close the destructuring pattern';

  // Opening delimiters
  SSuggestOpenParenCondition = 'Add ''('' before the condition';
  SSuggestOpenParenExpression = 'Add ''('' before the expression';
  SSuggestOpenParenGetterParameterList = 'Add ''('' to start the getter parameter list';
  SSuggestOpenParenSetterParameterList = 'Add ''('' to start the setter parameter list';
  SSuggestRemoveAccessorTypeParameters = 'Remove the type parameters: a getter or setter takes none';
  SSuggestOpenParenMethodParameterList = 'Add ''('' to start the method parameter list';
  SSuggestOpenParenCatchClause = 'Add ''('' to start the catch clause';
  SSuggestOpenParenSwitchExpression = 'Add ''('' before the switch expression';
  SSuggestOpenBraceBlock = 'Add ''{'' to start the block';
  SSuggestOpenBraceGetterBody = 'Add ''{'' to start the getter body';
  SSuggestOpenBraceSetterBody = 'Add ''{'' to start the setter body';
  SSuggestOpenBraceMethodBody = 'Add ''{'' to start the method body';
  SSuggestOpenBraceTryBlock = 'Add ''{'' to start the try block';
  SSuggestOpenBraceCatchBlock = 'Add ''{'' to start the catch block';
  SSuggestOpenBraceFinallyBlock = 'Add ''{'' to start the finally block';
  SSuggestOpenBraceClassBody = 'Add ''{'' to start the class body';
  SSuggestOpenBraceEnumBody = 'Add ''{'' to start the enum body (e.g., enum Color { Red = 0, Green = 1 })';
  SSuggestOpenBraceInterfaceBody = 'Add ''{'' to start the interface body (e.g., interface Point { x: number })';
  SSuggestOpenBraceNamespaceBody = 'Add ''{'' to start the body (e.g., declare namespace Shapes { ... })';
  SSuggestOpenBraceModuleBody = 'Add ''{'' to start the body (e.g., declare module Shapes { ... })';
  SSuggestOpenBraceImportList = 'Add ''{'' to start the import list';
  SSuggestTypeOnlySideEffectImport = 'A type-only import loads nothing: drop ''type'' to load the module for its effects, or name what it imports';
  SSuggestOpenBraceExportOrDeclaration = 'Add ''{'' or a declaration after export';
  SSuggestOpenBraceSwitchBody = 'Add ''{'' to start the switch body';
  SSuggestAddWhileAfterDo = 'Add ''while (condition)'' after the do block';

  // Identifiers and names
  SSuggestProvideVariableName = 'Provide a name for the variable (e.g., let myVar = ...)';
  SSuggestProvideParameterName = 'Provide a name for the parameter';
  SSuggestProvideRestParameterName = 'Provide a name for the rest parameter (e.g., ...args)';
  SSuggestProvideClassName = 'Provide a name for the class';
  SSuggestProvideFunctionName = 'Provide a name for the function declaration';
  SSuggestProvideSuperclassName = 'Provide the name of the class to extend (e.g., class Foo extends Bar { ... })';
  SSuggestProvideImplementsName = 'Provide the name of an interface to implement (e.g., class Foo implements Bar { ... })';
  SSuggestProvideExtendsName = 'Provide the name of an interface to extend (e.g., interface Foo extends Bar { ... })';
  SSuggestInterfaceExtendsList = 'Separate the interfaces to extend with '','' and start the body with ''{'' (e.g., interface Foo extends Bar, Baz { ... })';
  SSuggestProvideGetterPropertyName = 'Provide the getter property name';
  SSuggestProvideSetterPropertyName = 'Provide the setter property name';
  SSuggestProvideImportName = 'Provide the name of the binding to import';
  SSuggestProvideLocalName = 'Provide a local name for the imported/exported binding';
  SSuggestProvideExportName = 'Provide the name of the binding to export';
  SSuggestProvideExportedName = 'Provide a name for the exported binding';
  SSuggestProvideModulePath = 'Provide the module path as a string (e.g., from "module-name")';
  SSuggestProvideCatchParameter = 'Provide a name for the error variable (e.g., catch (e) { ... })';
  SSuggestPrivateFieldMustFollow = 'Private field names must follow the # symbol';
  SSuggestPropertyNameIdentifier = 'Property names must be identifiers. Use bracket notation for special names (e.g., obj["name"])';
  SSuggestPropertyKeysFormat = 'Property keys can be identifiers, strings, numbers, or computed [expression]';

  // Keywords
  SSuggestTernaryColon = 'The ternary operator requires '':'' between the two values (condition ? yes : no)';
  SSuggestAddColonPropertyValue = 'Add '':'' between the property name and value';
  SSuggestAddColonAfterCase = 'Add '':'' after the case value';
  SSuggestAddColonAfterDefault = 'Add '':'' after default';
  SSuggestArrowFunctionSyntax = 'Arrow functions use ''=> '' after the parameter list';
  SSuggestArrowSameLine = 'Put ''=>'' on the same line as the arrow function''s parameters';
  SSuggestYieldDelegateSameLine = 'Put ''*'' on the same line as ''yield'' to delegate with yield*';
  SSuggestNamespaceImportAs = 'Namespace imports require ''as'' and a local name (e.g., import * as name from ...)';
  SSuggestAddFromAfterImport = 'Add ''from "module-path"'' after the import';
  SSuggestAddFromAfterImportList = 'Add ''from "module-path"'' after the import list';

  // Expressions and operators
  SSuggestExpressionExpected = 'Expected a value, variable, or expression here';
  SSuggestMakeFunctionAsync = 'Make the enclosing function async ' +
    '(a constructor, getter or setter cannot be)';
  SSuggestAwaitInAsyncBody = 'Await the value in the body of an async function';
  SSuggestValidAssignmentTarget = 'Only variables and properties can be assigned to';
  SSuggestValidIncrementTarget = 'Only variables and properties can be incremented or decremented (e.g., x++ or obj.x--)';
  SSuggestParenthesizeUpdate = 'Wrap the update in parentheses to use its result, e.g. (x++).toString()';

  // Enums
  SSuggestEnumName = 'Enums require a name: enum MyEnum { ... }';
  SSuggestEnumMemberName = 'Name an enum member with an identifier or a string literal (e.g., enum Color { Red = 0, "dark red" = 1 }); a number, a computed name, a template literal or a private name cannot name one';
  SSuggestNamespaceMergesEnum = 'Make the values members of the enum, or give the namespace a name of its own';
  SSuggestNamespaceExportForm = 'Export a declaration from a namespace (export const x = 1;, export function f() {}); export lists, defaults, re-exports and export = belong at a module''s top level';
  SSuggestEnumExplicitValues = 'Give the member a value of its own (MemberName = value): a member without one counts up from the number before it, or is 0 when it comes first';
  SSuggestEnumDistinctMemberNames = 'Give each enum member a name of its own; an identifier and a string literal with the same text (A and "A") name the same member';

  // Classes and types
  SSuggestClassMemberSyntax = 'Class members can be methods, properties, or accessors. Type modifiers (public, private, readonly) are supported as comments';
  SSuggestClassMemberExpectedSyntax = 'Class members can be: methods name() {}, properties name = value, or typed declarations name: Type;';
  SSuggestDecoratorsOnlyClasses = 'Decorators can only be applied to class declarations, class expressions, or class elements';
  SSuggestDecoratorParenthesized = 'Wrap any other expression in parentheses: @(expression)';
  SSuggestDecoratorsOneSideOfExport = 'Put all of the class''s decorators either before "export" or after it';
  SSuggestStaticBlockNoDecorators = 'Remove the decorator — static blocks cannot be decorated';
  SSuggestLeftShiftBeforeClassBody = 'Put a space between the two ''<'', or break the line after the type arguments: before a ''{'' or ''implements'' on their line, ''<<'' is a shift';
  SSuggestIndexSignatureNoDecorators = 'Remove the decorator: an index signature is erased with the class''s types, so its code would never run';
  SSuggestGetterNoParameters = 'Getters must have no parameters — remove the parameters';
  SSuggestSetterOneParameter = 'Setters take exactly one parameter: set name(value) { ... }';
  SSuggestProvideSetterParameterName = 'Provide a name for the setter parameter';
  SSuggestAddPropertyInitializer = 'Add ''= value'' to initialize the property';
  SSuggestAddConstInitializer = 'Add ''= value'' after the variable name';
  SSuggestComputedPropertyNeedsValue = 'Add '': value'' after the computed property (e.g., [key]: value)';
  SSuggestDefiniteAssignmentNeedsAnnotation = 'Add a type annotation after ''!'' (e.g., let x!: number)';
  SSuggestTypeExpected = 'Write the type here, or drop the '':'' to leave the binding unannotated';
  SSuggestTypeAliasSyntax = 'A type alias gives a name to a type: type Name = Type';
  SSuggestQualifiedTypeNameIdentifier = 'Qualified type names must follow ''.'' with an identifier (e.g., ns.Interface)';
  SSuggestNamespaceName = 'Name the namespace with an identifier (e.g., declare namespace Shapes { ... }); only a module is named by a string (declare module "shapes" { ... })';
  SSuggestQualifiedNamespaceName = 'Follow ''.'' with the name of the inner namespace (e.g., declare namespace Outer.Inner { ... })';
  SSuggestQualifiedModuleName = 'Follow ''.'' with the name of the inner module (e.g., declare module Outer.Inner { ... })';
  SSuggestImplementsTypeArgument = 'Write a type argument inside ''<...>'' (e.g., class Foo implements Bar<string> { ... })';
  SSuggestExtendsBeforeImplements = 'Put the ''extends'' clause before ''implements'' (e.g., class Foo extends Bar implements Baz { ... })';
  SSuggestTypeSemicolon = 'Semicolons in type syntax are only valid inside object types ({ ... }); close any open brackets first';
  SSuggestCloseAssertedType = 'Close the bracket, or parenthesize the assertion when an operator follows it: (x as T) < y';
  SSuggestMatchTypeBrackets = 'Match each opening and closing bracket in the type syntax';
  SSuggestCallAfterType = 'A type takes no call: end the statement before the ''('', or parenthesize an assertion to call its value: (x as T)(y)';
  SSuggestStatementAfterType = 'The type ends here: add a '';'' before the statement that follows it';
  SSuggestMemberAfterType = 'The type ends here: add a '';'' before the member, declaration or statement that follows it';
  SSuggestStaticBeforeAccessor = 'Write ''static'' before ''accessor'': static accessor x = 1';
  SSuggestAccessorOnlyOnField = 'Remove ''accessor'': a getter or setter is an accessor already';
  SSuggestTypeSyntaxOperator = 'Types are joined with ''|'', ''&'', ''extends'' or a type argument list — two type names cannot sit side by side';
  SSuggestNotTypeSyntax = 'A type holds no expression or statement, so this would be erased with it and never run: end the type before it, or write the code outside the type';
  SSuggestCodeAfterType = 'The type ends here, and what follows would be erased with it: end the statement after the type, or write the code outside it';
  SSuggestTypeOperandExpected = 'Write a type here';
  SSuggestEmptyTypeParameterList = 'Name a type parameter between "<" and ">", or remove the empty "<>"';
  SSuggestModifierOnThisParameter = 'Remove the modifier: a "this" parameter only declares the type of "this"';
  SSuggestInitializerInType = 'A property in a type takes no initializer, so its code would never run: write the value in a class or an object';
  SSuggestAccessorBodyInType = 'An accessor in an object type has no body: end its signature with '';'' and write the body in a class or an object';
  SSuggestJSDocType = 'JSDoc types such as *, ?T and function(T) are only valid in documentation comments: write any, T | null or (a: T) => R';
  SSuggestDecoratorInType = 'A parameter of a function type takes no decorator, so its code would never run';
  SSuggestAmbientInitializer = 'An initializer in an ambient declaration is erased with it, so it can only be a string, a number, a bigint, a boolean or an enum member (E.A): write the value in a declaration that runs';
  SSuggestAmbientImplementation = 'An ambient declaration has no body, so its code would never run: end the signature with '';'' and write the body in a declaration without ''declare''';
  SSuggestAmbientEnumValue = 'An ambient enum is erased, so a member''s value can only be a constant: numbers, strings, other members and the arithmetic and bitwise operators between them; write the value in an enum without ''declare''';
  SSuggestComputedNameInDeclaration = 'A declaration that is erased whole runs no code, so a computed name in it can only be a literal or a name and its members, such as [Symbol.iterator]: compute the key in code that runs';
  SSuggestAmbientParameterDefault = 'An ambient declaration has no body, so a parameter''s default would never run: drop it, or mark the parameter optional with ''?''';
  SSuggestAmbientClassMember = 'An ambient class holds properties, methods, accessors and index signatures without bodies: write code in a class without ''declare''';
  SSuggestPrivateNameInType = 'A type names a member by its public name only, `typeof this.#a` included: write the private member''s type out, or name a public member';
  SSuggestExpressionInType = 'A computed property name or a default in a type holds one whole expression, which TypeScript would refuse unfinished: finish the expression, or remove it';
  SSuggestOperatorAfterType = 'An annotation holds only a type: move the computation out of it';
  SSuggestGenericFunctionTypeNesting = 'Name an inner type with a type alias, so that fewer ''<<'' nest at the start of one type argument list';
  SSuggestDefiniteAssignmentNoInitializer = 'Remove the ''!'' — a declaration with an initializer is already assigned';
  SSuggestDefiniteAssignmentNotOnConst = 'Remove the ''!'' — a const is always assigned at its declaration';
  SSuggestDefiniteAssignmentInstanceField = 'Remove the ''!'' — only an instance field that is neither abstract nor declare can carry it (e.g., x!: number)';
  SSuggestDeclareFieldOnly = 'Use ''declare'' only on a field (e.g., declare x: number;); remove it from methods, accessors and private names';
  SSuggestDeclareFieldNoInitializer = 'Remove the initializer, or the ''declare'': a declare field defines nothing, so its value would never be set';
  SSuggestDeclareFieldNoDecorators = 'Remove the decorators, or the ''declare'': a declare field defines nothing for them to decorate';
  SSuggestDeclareFieldComputedName = 'Name a declare field with a literal or a dotted name (e.g., declare [Symbol.iterator]: () => Iterator<T>): its name is never evaluated';

  // Imports and exports
  SSuggestImportMetaSyntax = 'Use import.meta to access module metadata (e.g., import.meta.url)';
  SSuggestDynamicImportSyntax = 'Use import("./module-path") to dynamically load a module';
  SSuggestConfigureModuleContentProvider = 'Install a module content provider on the engine (or attach a runtime) before importing modules';
  SSuggestStringImportAs = 'Use: import { "name" as localName } from "module"';
  SSuggestImportReservedWordAs = 'Rename it with "as": import { name as localName } from "module"';
  SSuggestStringExportAs = 'Use: export { localName as "export-name" }';
  SSuggestExportNameSurrogatePair = 'A surrogate (U+D800 to U+DFFF) in an export name needs the other half of its pair, e.g., "\ud83d\ude00"';
  SSuggestDestructuringExportDeclareFirst = 'Declare first, then export: const x = ...; export { x };';

  // Destructuring
  SSuggestDestructuringRequiresInitializer = 'Destructuring declarations require an initializer — add ''= expression'' after the pattern';
  SSuggestDestructuringArrayOrObject = 'Use array destructuring [a, b] or object destructuring { x, y }';
  SSuggestDestructuringInvalidTarget = 'Destructuring targets must be variables or properties, not expressions';
  SSuggestDestructuringRestLast = 'Nothing may follow a rest element or rest property: remove what comes after it';
  SSuggestRestElementDefault = 'A rest element or rest property takes what is left and has no default: remove the "= value"';
  SSuggestObjectPatternPropertyName = 'Use: { name }, { name: alias }, or { name = default }';

  // Control flow
  SSuggestSwitchCaseOrDefault = 'Switch bodies contain case/default labels: case value: ... or default: ...';
  SSuggestMissingCatchOrFinally = 'Add catch (e) { ... } or finally { ... } after the try block';
  SSuggestDeclarePrivateField = 'Declare the private field in the class body, or move this code inside the class';
  SSuggestNumberFormatValid = 'Valid formats: integers (123), decimals (1.23), hex (0xFF), binary (0b101), octal (0o777). Numeric separators allowed (1_000)';

  // Lexer errors — strings, templates, regex
  SSuggestCloseBlockComment = 'Add "*/" to close the block comment';
  SSuggestCloseString = 'Add a closing quote to end the string';
  SSuggestStringLineTerminator = 'Use a template literal (`...`) for multi-line strings, or escape the line break with \n or \r';
  SSuggestCloseTemplate = 'Add a closing backtick to end the template literal';
  SSuggestCloseRegex = 'Add a closing / to end the regex, followed by optional flags (d, g, i, m, s, u, v, y)';
  SSuggestValidRegexFlags = 'Valid regex flags are: d (hasIndices), g (global), i (case-insensitive), m (multiline), s (dotAll), u (unicode), v (unicodeSets), y (sticky)';
  SSuggestDuplicateRegexFlag = 'Each regex flag can only appear once';
  SSuggestRegexSuffixFlags = 'Only flag characters (d, g, i, m, s, u, v, y) are allowed after the closing /';

  // Lexer errors — numbers
  SSuggestHexNumberFormat = 'Hex numbers start with 0x followed by hex digits (e.g., 0xFF)';
  SSuggestBinaryNumberFormat = 'Binary numbers start with 0b followed by 0 or 1 (e.g., 0b1010)';
  SSuggestOctalNumberFormat = 'Octal numbers start with 0o followed by digits 0-7 (e.g., 0o755)';
  SSuggestScientificNotation = 'Scientific notation needs digits after e (e.g., 1e10 or 3.14e-2)';
  SSuggestNumericSeparator = 'Numeric separators (_) must be placed between digits (e.g., 1_000, 0xFF_FF)';

  // Lexer errors — escapes and characters
  SSuggestUnicodeEscapeFormat = 'Unicode escapes use \uXXXX (4 hex digits) or \u{XXXXXX} (1-6 hex digits)';
  SSuggestUnicodeHexDigits = 'Unicode escapes must contain only hex digits (0-9, a-f, A-F)';
  SSuggestUnicodeCodePointRange = 'Code points must be in range U+0000 to U+10FFFF';
  SSuggestHexEscapeFormat = 'Hex escapes use \xXX (exactly 2 hex digits)';
  SSuggestInvalidCharacter = 'This character is not valid in GocciaScript. Check for typos';
  SSuggestInvalidDoubleDot = 'Did you mean "..." (spread operator)? Two dots is not valid syntax';

  // Runtime errors — scope
  SSuggestTemporalDeadZone = 'the variable is in the temporal dead zone until its declaration is evaluated';
  SSuggestDeclareBeforeUse = 'check the spelling or declare the variable with const, let, or var before use';
  SSuggestUseLetNotConst = 'declare with ''let'' instead of ''const'' if it needs to be reassigned';
  SSuggestAlreadyDeclared = 'the variable was already declared with let or const in this scope';

  // Runtime errors — type and call
  SSuggestSymbolNoImplicitConversion = 'use String(symbol) or symbol.toString() for explicit conversion';
  SSuggestBigIntNoImplicitConversion = 'use BigInt() or Number() for explicit conversion between BigInt and Number';
  SSuggestBigIntNoMixedArithmetic = 'BigInt values cannot be mixed with other types in arithmetic — convert explicitly';
  SSuggestBigIntRequiresBigIntValue = 'this method can only be called on a BigInt value or BigInt object';
  SSuggestBigIntInvalidRadix = 'provide a radix value between 2 and 36';
  SSuggestBigIntInvalidIndex = 'bits must be a non-negative integer';
  SSuggestNotANumber = 'this method can only be called on a Number value or Number object';
  SSuggestDecoratorFunction = 'decorators must be expressions that evaluate to a function';
  SSuggestAddInitializerDuringDecoration = 'call context.addInitializer while the decorator is running, not after it returns';
  SSuggestAddInitializerFunction = 'pass a function to context.addInitializer';
  SSuggestDisposable = 'the value must have a [Symbol.dispose] method to be used with ''using''';
  SSuggestNotFunctionType = 'the value is not callable — only functions can be invoked';
  SSuggestNotConstructorType = 'only classes and constructor functions can be used with ''new''';
  SSuggestPropertyOfNullish = 'the value is null or undefined and has no properties';
  SSuggestNotIterable = 'only arrays, strings, sets, maps, and objects with Symbol.iterator can be iterated';
  SSuggestSpreadRequiresIterable = 'only arrays, strings, sets, maps, and objects with Symbol.iterator can be spread';
  SSuggestTaggedTemplateCallable = 'tagged template literals require the tag to be a callable function';
  SSuggestDestructureRequiresIterable = 'array destructuring requires an iterable value';
  SSuggestDestructureRequiresObject = 'object destructuring requires an object value';
  SSuggestIteratorProtocol = 'the value does not implement the iterator protocol';
  SSuggestCheckNullBeforeAccess = 'check that the value is not null or undefined before accessing properties';
  SSuggestCannotDeleteNonConfigurable = 'non-configurable properties cannot be deleted';
  SSuggestPrivateFieldAccess = 'private fields and accessors are only accessible within the class that defines them';
  SSuggestRequiresNew = 'class constructors must be called with ''new''';
  SSuggestEnumValueType = 'enum member values must be numbers, strings, symbols, or bigints';
  SSuggestUsingInsideBlock = '''using'' declarations must be inside a block (e.g., { using x = ...; })';
  SSuggestAwaitMicrotaskDrain = 'the promise did not resolve during the microtask queue drain cycle';
  SSuggestAsyncIteratorProtocol = 'the async iterator must have a callable next() method';
  SSuggestIteratorResultObject = 'iterator next() must return an object with ''done'' and ''value'' properties';
  SSuggestTypeEnforcement = 'the value type does not match the declared type';

  // Runtime errors — array
  SSuggestSpeciesConstructor = 'Symbol.species must return a constructor function';
  SSuggestArrayLengthRange = 'array length must be a non-negative integer less than 2^32';
  SSuggestReduceInitialValue = 'provide an initial value as the second argument to reduce()';

  // Runtime errors — promises
  SSuggestPromiseThisType = 'Promise prototype methods must be called on a Promise object';
  SSuggestPromiseResolver = 'pass a function to the Promise constructor: new Promise((resolve, reject) => { ... })';
  SSuggestPromiseAnyRejected = 'Promise.any() requires at least one promise to fulfill';
  SSuggestCallbackRequired = 'pass a function as the argument';

  // Runtime errors — node:async_hooks
  SSuggestAsyncLocalStorageReceiver =
    'call run(), getStore(), enterWith(), exit() and disable() on an ' +
    'AsyncLocalStorage instance';
  SSuggestAsyncResourceReceiver =
    'call runInAsyncScope() and bind() on an AsyncResource instance';

  // Runtime errors — ArrayBuffer
  SSuggestArrayBufferThisType = 'ArrayBuffer methods must be called on an ArrayBuffer instance';
  SSuggestArrayBufferDetached = 'the ArrayBuffer has been detached (transferred) and can no longer be used';
  SSuggestArrayBufferResizable = 'create a resizable ArrayBuffer with: new ArrayBuffer(length, { maxByteLength: ... })';
  SSuggestDataViewThisType = 'DataView prototype methods must be called on a DataView instance';

  // Runtime errors — DisposableStack
  SSuggestDisposableStackThisType = 'DisposableStack methods must be called on a DisposableStack instance';
  SSuggestDisposableStackAlreadyDisposed = 'the DisposableStack has already been disposed and cannot be used again';

  // Runtime errors — iterator helpers
  SSuggestIteratorThisType = 'iterator helper methods must be called on an iterator object';
  SSuggestIteratorZipMode = 'valid modes are "shortest", "longest", or "strict"';
  SSuggestIteratorCallable = 'pass a function as the first argument';
  SSuggestIteratorFlatMapCallable = 'pass a function that returns an iterable';
  SSuggestIteratorNonNegative = 'pass a non-negative integer as the argument';
  SSuggestIteratorIncludesSkippedElements = 'pass an integral Number from 0 through Number.MAX_SAFE_INTEGER, or Infinity';
  SSuggestIteratorFromArg = 'pass an array, string, set, map, or object with Symbol.iterator or a next() method';
  SSuggestIteratorZipOptions = 'pass an options object with mode and/or padding properties';
  SSuggestIteratorZipKeyedArg = 'pass an object whose values are iterables';
  SSuggestIteratorZipKeyedPadding = 'pass an object whose keys match the iterable keys';
  SSuggestArrayFromMapFn = 'usage: Array.from(iterable [, mapFn [, thisArg]])';

  // Runtime errors — object property constraints
  SSuggestPropertyHasOnlyGetter = 'the property has only a getter and no setter defined';
  SSuggestObjectNotExtensible = 'the object has been frozen, sealed, or marked non-extensible with Object.preventExtensions()';
  SSuggestPropertyDescriptorObject = 'pass an object with writable, enumerable, configurable, value, get, or set properties';

  // Runtime errors — string
  SSuggestWellKnownSymbolCallable = 'the well-known Symbol method must be a function on the object';
  SSuggestReplaceAllGlobalFlag = 'add the ''g'' flag to the RegExp: /pattern/g';
  SSuggestUseMatchOrSearch = 'use String.prototype.match or String.prototype.search instead';
  SSuggestRepeatCountRange = 'the count must be a non-negative finite integer';
  SSuggestNormalizationForm = 'valid forms are NFC, NFD, NFKC, or NFKD';

  // Runtime errors — regexp
  SSuggestRegExpEscapeString = 'pass a string to escape special regex characters';
  SSuggestRegExpThisType = 'RegExp prototype methods must be called on a RegExp object';

  // Runtime errors — code points
  SSuggestCodePointRange = 'code points must be integers between 0 and 0x10FFFF';

  // Runtime errors — Temporal
  SSuggestTemporalISOFormat = 'provide a valid ISO 8601 string (e.g., "2024-01-15", "2024-01-15T10:30:00")';
  SSuggestTemporalFromArg = 'pass a string in ISO 8601 format, an existing Temporal object, or a property bag';
  SSuggestTemporalBigIntArg = 'epochNanoseconds must be a BigInt (e.g., 0n or BigInt(1000000))';
  SSuggestTemporalInstantRange = 'epochNanoseconds must be between -8640000000000000000000n and 8640000000000000000000n';
  SSuggestTemporalCompareArg = 'both arguments must be the same Temporal type or valid ISO strings';
  SSuggestTemporalWithObject = 'pass an object with the date/time fields to update (e.g., { year: 2025 })';
  SSuggestTemporalDurationArg = 'pass a Temporal.Duration, a duration string (e.g., "P1Y2M"), or a duration-like object';
  SSuggestTemporalRoundArg = 'pass a unit string (e.g., "hour") or an options object with smallestUnit';
  SSuggestTemporalNoValueOf = 'Temporal objects cannot be implicitly converted; use toString() or compare() instead';
  SSuggestTemporalValidUnits = 'valid units are: year, month, week, day, hour, minute, second, millisecond, microsecond, nanosecond';
  SSuggestTemporalDurationSigns = 'all duration fields must have the same sign (all positive or all negative)';
  SSuggestTemporalDurationRange = 'calendar units (years, months, weeks) must be < 2^32 and normalized time must be < 2^53 seconds';
  SSuggestTemporalRelativeTo = 'pass a relativeTo option with a PlainDate or ZonedDateTime for calendar-sensitive operations';
  SSuggestTemporalOverflow = 'valid overflow options are "constrain" or "reject"';
  SSuggestTemporalRoundingMode = 'valid modes: ceil, floor, expand, trunc, halfCeil, halfFloor, halfExpand, halfTrunc, halfEven';
  SSuggestTemporalTimezone = 'provide a timezone string (e.g., "UTC", "America/New_York") or a Temporal.TimeZone';
  SSuggestTemporalDateRange = 'check that month is 1-12 and day is valid for the month';
  SSuggestTemporalMonthCode = 'valid monthCodes are M01 through M12';
  SSuggestTemporalThisType = 'this method must be called on a Temporal object of the correct type';
  SSuggestTemporalToPlainDateYear = 'pass an object with a year property (e.g., { year: 2024 })';

  // Runtime errors — Proxy
  SSuggestProxyRevoked = 'the proxy has been revoked and can no longer be used';
  SSuggestProxyTrapInvariant = 'proxy trap must respect the invariants of the target object''s property configuration';
  SSuggestProxyTrapReturnType = 'the proxy trap must return the correct type for the operation';
  SSuggestProxyTargetType = 'Proxy requires both target and handler to be objects';

  // Runtime errors — TypedArray
  SSuggestTypedArrayThisType = 'TypedArray methods must be called on a TypedArray instance';
  SSuggestTypedArrayCallable = 'pass a function as the callback argument';
  SSuggestTypedArraySetSource = 'pass an Array or TypedArray as the source';
  SSuggestTypedArrayConstructorReceiver = 'call the method on a TypedArray constructor such as Uint8Array';
  SSuggestTypedArrayLength = 'the length or offset is outside the valid range for this buffer';
  SSuggestTypedArrayAlignment = 'the byte offset must be aligned to the element size of the TypedArray';
  SSuggestBigIntTypedArrayValue = 'BigInt64Array and BigUint64Array only accept BigInt values — use BigInt(n) to convert';

  // Runtime errors — URL
  SSuggestURLThisType = 'URL prototype methods must be called on a URL object';
  SSuggestURLFormat = 'provide a valid URL string (e.g., "https://example.com/path")';

  // Runtime errors — URLSearchParams
  SSuggestURLSearchParamsThisType = 'URLSearchParams methods must be called on a URLSearchParams instance';
  SSuggestURLSearchParamsInit = 'pass a string, array of pairs, or object to construct URLSearchParams';

  // Runtime errors — array methods
  SSuggestArrayThisType = 'Array prototype methods must be called on an Array';

  // Runtime errors — Uint8Array encoding
  SSuggestBase64Format = 'provide a valid base64 string using the standard or base64url alphabet';
  SSuggestHexFormat = 'provide a valid hex string with an even number of hex digits (0-9, a-f)';
  SSuggestUint8ArrayThisType = 'Uint8Array encoding methods must be called on a Uint8Array instance';

  // Runtime errors — FFI
  SSuggestFFIUsage = 'check the FFI function signature and argument types';
  SSuggestFFILibraryOpen = 'open a library first with FFI.open("path/to/library")';

  // Runtime errors — test framework
  SSuggestTestUsage = 'check the test framework API documentation for correct usage';

  // Runtime errors — Object.*
  SSuggestObjectArgType = 'pass an object as the argument';

  // Runtime errors — JSON/JSON5/JSONL
  SSuggestJSONFormat = 'ensure the string contains valid JSON';

  // Runtime errors — URI encoding
  SSuggestURIEncoding = 'check that the URI string contains only valid percent-encoded sequences';

  // Runtime errors — TextDecoder/TextEncoder
  SSuggestTextDecoderThisType = 'TextDecoder methods must be called on a TextDecoder instance';
  SSuggestTextDecoderDecodeInput = 'pass an ArrayBuffer, SharedArrayBuffer, typed array or DataView';
  SSuggestTextEncoderThisType = 'TextEncoder methods must be called on a TextEncoder instance';

  // Runtime errors — SharedArrayBuffer
  SSuggestSharedArrayBufferThisType = 'SharedArrayBuffer methods must be called on a SharedArrayBuffer instance';

  // Runtime errors — Reflect
  SSuggestReflectObjectArg = 'Reflect methods require the target to be an object';

  // Runtime errors — Symbol
  SSuggestSymbolNoNew = 'call Symbol(description) without ''new''';
  SSuggestSymbolThisType = 'Symbol prototype methods must be called on a Symbol';
  SSuggestSymbolKeyForArg = 'pass a Symbol value to Symbol.keyFor (e.g., Symbol.for("key"))';

  // Runtime errors — Performance
  SSuggestPerformanceThisType = 'Performance methods must be called on a Performance instance';

  // Runtime errors — string argument required
  SSuggestStringArgRequired = 'pass a string as the argument';

  // Runtime errors — Semver
  SSuggestSemverUsage = 'check the semver API documentation for correct usage';

  // Runtime errors — import.meta
  SSuggestImportMetaUsage = 'import.meta.resolve() requires a string specifier argument';

  // Runtime errors — Set
  SSuggestSetThisType = 'Set prototype methods must be called on a Set instance';
  SSuggestSetCallbackRequired = 'pass a function as the callback argument';
  SSuggestSetOperationArgType = 'pass a Set instance or an object with size, has(), and keys()';

  // Runtime errors — Map
  SSuggestMapThisType = 'Map prototype methods must be called on a Map instance';
  SSuggestMapCallbackRequired = 'pass a function as the callback argument';

  // Runtime errors — WeakMap / WeakSet
  SSuggestWeakMapThisType = 'WeakMap prototype methods must be called on a WeakMap instance';
  SSuggestWeakSetThisType = 'WeakSet prototype methods must be called on a WeakSet instance';
  SSuggestWeakRefThisType = 'WeakRef prototype methods must be called on a WeakRef instance';
  SSuggestFinalizationRegistryThisType = 'FinalizationRegistry prototype methods must be called on a FinalizationRegistry instance';
  SSuggestWeakCollectionKey = 'use an object or a Symbol() value; registered symbols from Symbol.for() and primitive values cannot be held weakly';
  SSuggestFinalizationRegistryHeldValue = 'pass cleanup data that does not strongly reference the target';

  // Runtime errors — Number
  SSuggestNumberRange = 'the argument must be within the valid range';

  // Runtime errors — ToPrimitive
  SSuggestToPrimitive = 'define a valueOf() or toString() method on the object';
  SSuggestToPrimitiveReturnPrimitive = '[Symbol.toPrimitive] must return a string, number, boolean, bigint, symbol, null, or undefined';
  SSuggestToPrimitiveNotCallable = 'make [Symbol.toPrimitive] a function, or remove it to fall back to valueOf()/toString()';

  // Runtime errors — Function
  SSuggestFunctionApply = 'Function.prototype.apply requires a callable this value';

  // Runtime errors — illegal constructor
  SSuggestIllegalConstructor = 'this constructor cannot be called directly';

  // Runtime errors — GC memory limit
  SSuggestMemoryLimitExceeded = 'call Goccia.gc() to free unreachable objects, or increase the limit with --max-memory';
  SSuggestStackMemoryLimitExceeded = 'the call stack reached the memory limit; bound the recursion, or increase the limit with --max-memory';

  // Syntax errors — nesting limit
  SSuggestNestingLimitExceeded = 'Move deeply nested parts, or part of a long operator or call chain, into separate variables or functions';

  // Syntax errors — bytecode limits
  SSuggestBytecodeLimit = 'Split the function, or move part of a large literal, call or branch into separate functions or modules';

  // Runtime errors — structuredClone
  SSuggestStructuredClone = 'only plain objects, arrays, primitives, and built-in types can be cloned';

  // Runtime errors — TOML
  SSuggestTOMLSyntax = 'check that the input is valid TOML syntax';

  // Runtime errors — YAML
  SSuggestYAMLSyntax = 'check that the input is valid YAML syntax';

  // Runtime errors — TextEncoder
  SSuggestTextEncoderEncodeIntoArgs = 'encodeInto requires a string source and a Uint8Array destination';
  SSuggestTextEncoderEncodeIntoImmutable = 'an immutable ArrayBuffer cannot be written; encode into a Uint8Array over a mutable buffer';

  // Runtime errors — Web IDL buffer sources
  SSuggestBufferSourceShared = 'Copy the bytes into an ArrayBuffer first: new Uint8Array(shared).slice()';
  SSuggestBufferSourceNotFixedLength = 'Copy the bytes into a fixed-length buffer first: buffer.slice() for a buffer, new Uint8Array(view.buffer, view.byteOffset, view.byteLength).slice() for a view';

  // Runtime errors — read-only property
  SSuggestReadOnlyProperty = 'the property is read-only and cannot be assigned to';

  // Fetch API
  SSuggestFetchUsage = 'use fetch(url) or fetch(url, { method: "GET" })';
  SSuggestFetchRedirect = 'redirect is "follow" (the default), "error" or "manual"';
  SSuggestFetchAllowedHosts = 'grant it with --allow-net=<host>, or "allow-net" in the "permissions" block of goccia.json';
  SSuggestFetchDeniedScope = 'refused by the net deny %s (--deny-net=%s, or "deny-net" in the "permissions" block of goccia.json); a deny always wins over an allow';
  SSuggestFetchDeniedAll = 'a net deny refuses every host (--deny-net, or "deny-net": true in the "permissions" block of goccia.json); a deny always wins over an allow';
  SSuggestFetchPrivateDestination = 'private, loopback, and link-local destinations need --allow-net=private or --allow-net=<address>, and --deny-net=private refuses them';
  // Capability denials (ADR 0122). %s is the canonical host path; the
  // second %s the directory a grant would name.
  SSuggestReadNotGranted = 'the read capability does not cover %s; grant it with --allow-read=%s, or "allow-read" in the "permissions" block of goccia.json';
  // The two for a host that named no project, so a Pascal one: every command-line program names it.
  SSuggestReadNoProject = 'the host named no project directory, so nothing covers %0:s; set the engine''s ProjectRoot to the ' +
    'directory a script''s literal imports may read, or grant gcRead for %1:s in its Capabilities';
  SSuggestReadComputedNoProject = 'the specifier of a computed import() or of ShadowRealm importValue() is not part of the module graph, so %s needs a read grant: ' +
    'allow gcRead for %s in the engine''s Capabilities';
  SSuggestReadComputed = 'the specifier of a computed import() or of ShadowRealm importValue() is not part of the module graph, so %s needs a read grant: --allow-read=%s, or "allow-read" in the "permissions" block of goccia.json';
  SSuggestReadDenied = 'a read deny (--deny-read or "deny-read" in goccia.json) covers %s';
  SSuggestReadUnresolved = 'the real path of %s has no text form in this process, or the host could not resolve it, ' +
    'so no read scope can describe it and no grant allows it';
  SSuggestFFINotGranted = 'the ffi capability does not cover %s; grant it with --allow-ffi=%s, or "allow-ffi" in the "permissions" block of goccia.json';
  SSuggestProviderImportNotGranted = 'the import capability does not cover %s; grant it with --allow-import=%s (or %s, or github), or "allow-import" in the "permissions" block of goccia.json';
  SSuggestFFIDenied = 'an ffi deny (--deny-ffi or "deny-ffi" in goccia.json) covers %s';
  SSuggestFFIBareName = 'a library name searched for by the platform loader needs an unscoped ffi grant: --allow-ffi, or "allow-ffi": true in the "permissions" block of goccia.json';
  SSuggestFFIBareNameDenyScope = 'an ffi deny scope is in force, so a library name searched for by the platform loader cannot be judged against it; open the library by a path outside the deny instead';
  SSuggestHeadersThisType = 'Headers prototype methods must be called on a Headers object';
  SSuggestResponseThisType = 'Response prototype methods must be called on a Response object';
  SSuggestBlobThisType = 'Blob prototype members must be used on a Blob object';
  SSuggestBlobParts = 'Pass an array of strings, ArrayBuffers, typed arrays, DataViews or Blobs: new Blob(["text", bytes])';
  SSuggestBlobTooLarge = 'Split the data across several Blobs: one Blob holds at most 2147483647 bytes';
  SSuggestBlobOptions = 'Pass { type: "text/plain", endings: "transparent" | "native" }';

implementation

end.
