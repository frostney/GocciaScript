# Modules the Host Supplies Later

<!-- search: asynchronous module loading, fetch modules over the network, dynamic module source, catch-all module callback, module not ready yet -->
*For Pascal hosts whose modules come from somewhere that takes time, such as a network or a database, or whose names are not known before the script asks.*

## Executive Summary

- **Every import can wait** — The static imports of an entry wait as an `import()` does, and the entry runs once they have come
- **Answer when you have it** — `Engine.SupplyModule` hands over a module, or the error its imports then get, at any time on the engine's thread
- **One callback for every name** — `Engine.ModuleFallback` is asked for each module name nothing else knows, with the module that imports it
- **Part of the pending work** — A waiting import counts in `HasPending`, an entry that waits in `Waiting` too, and `WakeHandle` ends a wait for them

A host supplies a module under a name of its own: with [`DefineModuleProvider`](embedding.md#provided-modules) for one name, or with [`ModuleFallback`](#a-callback-for-every-name) for all the names it does not list. Either callback may answer `mpaLater` when the module is not there yet.

## Supplying a Module Later

This program reads each module on a thread of its own, while the engine's thread stays free:

```pascal
program Pages;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, Generics.Collections, SysUtils,

  Goccia.Embed, Goccia.HostAPI;

type
  TRequest = class(TThread)
    Name, Text: UnicodeString;
    Ended: Boolean;
    Engine: IGocciaWakeHandle;
    procedure Execute; override;
  end;

  TPages = class
    Engine: TGocciaEngine;
    Requests: TObjectList<TRequest>;
    function Ask(const Specifier, Importer: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
    procedure HandOver;
  end;

{ in place of a network: two modules, each after a while }
procedure TRequest.Execute;
begin
  Sleep(20);
  if Name = 'app:/greeting.js' then
    Text := 'import { name } from "./name.js"; export const greeting = `hello, ${name}`;'
  else if Name = 'app:/name.js' then
    Text := 'export const name = "Ada";';
  Ended := True;
  Engine.Wake;
end;

function TPages.Ask(const Specifier, Importer: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
var
  Request: TRequest;
begin
  Request := TRequest.Create(True);
  Request.Name := Specifier;
  Request.Engine := Engine.WakeHandle;
  Requests.Add(Request);
  Request.Start;
  Answer.Kind := mpaLater;
  Result := True;
end;

{ on the engine's thread: what has ended goes to the imports that wait for it }
procedure TPages.HandOver;
var
  Answer: TGocciaModuleProviderAnswer;
  I: Integer;
begin
  for I := Requests.Count - 1 downto 0 do
    if Requests[I].Ended then
    begin
      Requests[I].WaitFor;
      Answer := Default(TGocciaModuleProviderAnswer);
      Answer.Kind := mpaSource;
      Answer.Source := Requests[I].Text;
      if Answer.Source = '' then
      begin
        Answer.Kind := mpaFailed;
        Answer.ErrorMessage := 'Cannot fetch ' + Requests[I].Name;
      end;
      Engine.SupplyModule(Requests[I].Name, Answer);
      Requests.Delete(I);
    end;
end;

var
  Pages: TPages;
  RunResult: TGocciaRunResult;
begin
  Pages := TPages.Create;
  Pages.Engine := TGocciaEngine.Create;
  Pages.Requests := TObjectList<TRequest>.Create;
  try
    Pages.Engine.ModuleFallback := Pages.Ask;
    RunResult := Pages.Engine.Start('main.js',
      'import { greeting } from "app:/greeting.js"; console.log(greeting);');
    while RunResult.Ok and RunResult.HasPending do
    begin
      RunResult := Pages.Engine.RunPending(1000);
      Pages.HandOver;
    end;
    if not RunResult.Ok then WriteLn(ErrOutput, UTF8Encode(RunResult.ErrorText));
  finally
    Pages.Requests.Free;
    Pages.Engine.Free;
    Pages.Free;
  end;
end.
```

It prints:

```text
hello, Ada
```

1. `Start` compiles the entry and asks for `app:/greeting.js`. The answer is that it comes later, so `Start` returns with `Ok`, `HasPending` and `Waiting`, and nothing of the entry has run. The engine still asks for every other module it can name so far, so their requests run at the same time.
2. `RunPending` waits. A request's thread ends the wait with [`Wake`](running-in-steps.md#waiting-for-work).
3. `SupplyModule` keeps the answer, and the next `RunPending` goes on with it: it loads the module, asks for what that one imports in turn, and runs the entry once nothing is missing.

`SupplyModule(Specifier, Answer)` runs no script. It is called on the engine's thread, between two entries or from a callback, with the name the engine asked for. It returns `True` when the engine asked for that module and it has not been answered yet, and `False`, with nothing kept, when no import waits any more or an answer came before. `mpaLater` changes nothing. The answers are those a callback gives:

| `Answer.Kind` | Meaning |
|---------------|---------|
| `mpaSource` | `Source` is the module's JavaScript source text |
| `mpaBytecode` | `Bytecode` is a bytecode file `CompileArtifact` wrote ([what the engine checks of it](embedding.md#provided-modules)) |
| `mpaLater` | The module comes later |
| `mpaFailed` | It cannot be had. The imports get an error with the message `ErrorMessage`, of the type `ErrorName` names (`TypeError`, `RangeError`, `SyntaxError`, `ReferenceError`, `URIError` or `EvalError`; an `Error` for any other text and for none) |
| `mpaUnknown` | There is no such module. The imports get the usual `Cannot find module '<name>'` |

**While an import waits, each module is asked for once.** Whatever imports it meanwhile, it waits for the same answer. A host that would rather be asked again calls `Engine.ResumeImports`: every waiting import tries again and asks the callbacks anew, which answer with what has come and with `mpaLater` for the rest. That suits a [work source](raw-values.md#asynchronous-host-work), which calls it from its `Pump`. An answer that `SupplyModule` got before is used all the same.

### What Runs, and in Which Order

One module may be what several entries and `import()`s wait for. They go on in the order they began to wait, each in a job of its own, and one that still lacks another module goes on waiting. A module runs once, whoever imports it, and the modules of a graph run in the order they would have without a wait, cycles and top-level `await` included. `import defer` waits for the module's source like any import, and still runs it only when it is first used.

When a module fails, only the imports whose graph it is in fail, without waiting for the rest of that graph. The others stay. When the module could not be had, the entry fails with that message, located at the import declaration that names the module, which may stand in another module of the graph. `ErrorName` is then `RuntimeError`, as for every static import that does not load, unless the host's was `RangeError`. A module whose source does not compile fails the entry with a `SyntaxError` located in that source. `RunPending` returns the error when the entry had been left waiting.

### A Run

`Run` and `RunArtifact` wait too, as long as something is left that could bring the module: a timeout, a `fetch`, or the host's own [work source](raw-values.md#asynchronous-host-work), which reports its requests in `HasPending` and calls `SupplyModule` or `ResumeImports` from `Pump`. When nothing is left, nobody can answer any more, and the run fails at the import declaration with `The module 'app:/greeting.js' never came, and nothing is left that could supply it`. A host that supplies modules from its own loop uses [`Start` and `RunPending`](running-in-steps.md) instead, which never fail for that reason.

An entry that an earlier `Start` left waiting goes on in a `Run` when its module comes. When it does not, it goes on waiting afterwards and does not fail that run.

### Limits and Errors

The time a host takes to answer counts against no limit while `RunPending` waits. In a `Run` it does, as every wait there. When [a limit or a stop request](running-in-steps.md#limits) ends an entry, the waiting imports are dropped with all other work: their entries never run, and `SupplyModule` returns `False` for what they waited for. A failed `Run` drops them too. An error in one step leaves them.

### Where Nothing Can Wait

A globals module, a [host environment](host-environment.md) module, a manifest and any other module the host loads to set the engine up run to their end before the entry, and a load that starts inside a host callback, such as a provider that itself runs an import, runs to its end in the callback. The first group can wait [for a request](virtual-modules.md#requests-at-the-top-level), but neither can wait for a module, so one that comes later is an error: `The module 'app:/greeting.js' comes later, and nothing can wait for it here`. The callback may still answer with the module at once.

## A Callback for Every Name

`Engine.ModuleFallback` is asked for each module whose name nothing else knows. It gets the specifier and the importing module: its name when the host supplied it, its absolute path when it is a file or an entry, and an empty text for code without a file name and for `PreloadModule`. The answer it gives holds for the name, whichever module imports it, so a name that must mean different modules in different places needs a resolver that tells them apart.

The engine looks at a specifier in this order, and the first that knows it supplies the module:

1. **A module registered under exactly that name**: a [native module](embedding.md#native-modules), a [provided module](embedding.md#provided-modules), a [virtual module](virtual-modules.md) or one of the engine's own, such as `goccia:csv`.
2. **A relative specifier in a module that is not a file.** `./b.js` in `app:/lib/a.js` is `app:/lib/b.js`: the module registered there, or the callback's.
3. **The `Resolver`**: its aliases and its import map, which may also map a path; then the file, for a path; then `node_modules`, for a name, where it grants the walk. Without a `Resolver` only paths are known. What is found is read under [the read rules](embedding.md#capabilities-and-audit), and a file that is missing or may not be read is an error, also when an alias named it.
4. **The callback**, for a name that none of these knows. It is never asked for a path or a `file:` URL.

Aliases and import maps name files. A resolver class of the host's own can also answer with an address that is no file, such as `app:/lib/b.js`: that is the module registered there, or the callback's. When it does not know a name it raises `EModuleNameUnknown` (unit `Goccia.ModuleResolver`), as the engine's own does; after any other exception, `EModuleNotFound` included, the import fails and the callback is not asked.

The callback adds names. A file that a script may not read stays out of reach, and every name another step knows still means the same module. A relative specifier in a virtual module with an address such as `app:/a.js`, or in a module the callback supplied, is the callback's to answer when no module is registered there. It never means a file. Names in the `goccia:` namespace are the engine's, and an unknown one is an error. The callback works in a [`Bare`](embedding.md#runtime-extensions) engine as well. Its modules have no source phase, so `import source` and typed imports of them fail. A globals module and a manifest do not reach it. `import.meta.resolve` returns such a name as it is, without asking.

The callback is an import setting: it is [in force from when it is set](embedding.md#module-resolution) until it is changed or set to `nil`. Like a provider it runs on the engine's thread, must not let a Pascal exception escape, and may return `False` with a pending error instead of answering. A module it supplied is not asked for again in the same realm, and stays there when the callback is changed or cleared. Registering its name afterwards is refused.

### A Function That Loads Modules

`Engine.SetModuleLoader(Loader)` sets the callback to a function value, which a script or [the host](embedding.md#injecting-a-native-function) wrote. It is called with the specifier and the importing module's name, and returns source text, a bytecode file's bytes, `undefined` for a module that does not exist, or a promise of one of these. With a promise the module comes later. When it is rejected, the imports get a new error with the text of what it was rejected with. The error is a `TypeError`, `RangeError`, `SyntaxError`, `ReferenceError`, `URIError` or `EvalError` when that was one, and an `Error` otherwise. An unset handle takes the loader away.

## A Program That Is Not in Files

A host that has every module in a database starts an entry that imports the first one:

```pascal
Engine.ModuleFallback := Store.Ask;
R := Engine.Start('start.mjs', 'import "app:/main.js";');
```

Every import in `app:/main.js` then asks `Store.Ask`: `./lib/a.js` as `app:/lib/a.js`, and `lodash` under that name.

## Loading Without Running

`Engine.PreloadModule(Specifier)` loads a module and everything it imports without running any of it, and answers with a promise. A host uses it to fetch a graph before its turn to run, such as a page's deferred module script, whose modules must not run before the page is parsed. `import.defer()` is no substitute there: it runs the modules with a top-level `await` at once. Call it on the engine's thread during a run, such as from a [native function](embedding.md#injecting-a-native-function), and root the promise if you keep it past the next allocation. Its specifier is resolved as an entry's would be, so give a specifier the host supplies or an absolute path.

`Engine.ImportsWaiting` says whether anything waits. After a run that succeeded, an `import()` nothing awaited still waits, and it goes on in the next run or [step](running-in-steps.md) as a part of it: under its limits, and with a rejection nothing handles counted as its own.

[ADR 0378](adr/0378-an-entry-waits-for-its-static-imports-and-a-host-answers-for-a-module.md) and [ADR 0321](adr/0321-an-import-waits-for-a-module-its-provider-supplies-later.md) have the reasons.
