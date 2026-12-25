program ModuleCellTableSnapshotTest;

{ A module's cell table (%modcells, okModCells) never travels in a heap snapshot (ADR 0218). An arrow in a module
  reads an import, so it captures the table: the host sees the capture as an object that is no array, the snapshot
  writer refuses the arrow, and the reader in a fresh engine refuses two forged snapshots: one whose arrow has the
  binding forged into an array holding an object, which the arrow's code would read as a cell table, and one whose
  closure runs the module's own code, whose %modcells is whatever its caller passes. Prints
  "Module cell table snapshots: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HeapSnapshot,
  Goccia.Instructions,
  Goccia.Modules,
  Goccia.VM;

const
  LIB_SOURCE = 'export const value = 42;' + LineEnding + 'export const read = () => value;' + LineEnding;
  ENTRY_SOURCE = 'import { read } from "./lib.mjs";' + LineEnding +
    'globalThis.probeRoot = { g: () => read() };' + LineEnding;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if ACondition then Exit;
  WriteLn('FAIL: ', AMessage);
  Halt(1);
end;

{ the verdict of restoring Heap in a fresh engine set up as the module's was }
function Restore(const AHeap: TGocciaHeapRoot; const AEntryPath: string; const ASource: UnicodeString;
  out ADetail: UnicodeString): TGocciaHeapVerdict;
var Dest: TGocciaEngine;
begin
  Dest := TGocciaEngine.Create;
  try
    Dest.ProjectRoot := ExtractFileDir(AEntryPath);
    Dest.SourceKind := gskModule;
    Dest.HeapSnapshots := True;
    Result := Dest.HeapSnapshotVerify(AHeap, AEntryPath, ASource, ADetail);
  finally
    Dest.Free;
  end;
end;

procedure WriteText(const APath: string; const AText: UnicodeString);
var L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Text := UTF8Encode(AText);
    L.SaveToFile(APath);
  finally
    L.Free;
  end;
end;

var
  Dir, EntryPath: string;
  Source: UnicodeString;
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Root, Fn, Capture: TValue;
  Heap, TopHeap: TGocciaHeapRoot;
  ModPath: UnicodeString;
  ModTpl, Tpl: PFuncTemplate;
  ModHash: QWord;
  Refusal, Detail: UnicodeString;
  I, Slot: Integer;
  Forged: PObj;
  Cell: PUpval;
  Verdict: TGocciaHeapVerdict;
begin
  Dir := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'goccia-modcells-' + IntToStr(GetProcessID);
  Check(ForceDirectories(Dir), 'cannot make ' + Dir);
  try
    WriteText(IncludeTrailingPathDelimiter(Dir) + 'lib.mjs', LIB_SOURCE);
    EntryPath := IncludeTrailingPathDelimiter(Dir) + 'entry.mjs';
    Source := ENTRY_SOURCE;
    WriteText(EntryPath, Source);

    Engine := TGocciaEngine.Create;
    try
      Engine.ProjectRoot := Dir;
      Engine.SourceKind := gskModule;
      Engine.HeapSnapshots := True;
      RunResult := Engine.Run(EntryPath, Source);
      Check(RunResult.Ok, 'the module did not run: ' + UTF8Encode(RunResult.ErrorMessage));
      Check(GetV(GlobalObj, AtomOf('probeRoot'), Root) and IsObject(Root), 'no probeRoot');
      Check(GetV(Root, AtomOf('g'), Fn) and (ScriptFunctionTemplate(Fn) <> nil), 'no arrow g');

      Slot := -1;
      for I := 0 to ClosureCaptureCount(Fn) - 1 do
        if ClosureCaptureName(Fn, I) = '%modcells' then Slot := I;
      Check(Slot >= 0, 'the arrow does not capture %modcells');
      Capture := ClosureCaptureValue(Fn, Slot);
      Check(IsObject(Capture) and (ObjOf(Capture)^.OKind = okModCells) and (ObjOf(Capture)^.Elements = nil),
        'the %modcells capture is not a cell table object with no elements');

      Check(not SnapshotWrite(Root, Heap.Data, Refusal), 'the writer wrote a closure that holds a cell table');
      Check(Refusal = 'no snapshot codec for TGocciaModuleCellTable', 'the writer refused with ' + UTF8Encode(Refusal));

      { the binding forged: an array whose element is the root object, where the arrow's code reads a cell table }
      PushRoot(Root);
      PushRoot(Fn);
      Forged := NewArray(1, 1);
      Root := RootAt(TempTop - 2);
      Fn := RootAt(TempTop - 1);
      Forged^.Elements^.Data[0] := Root;
      WriteBarrier(@Forged^.Hdr, Root);
      Cell := PUpval(PtrOf(PValueArray(PtrOf(ObjOf(Fn)^.Aux2))^.Data[Slot]));
      Cell^.Value := MkPtr(Forged);
      WriteBarrier(@Cell^.Hdr, Cell^.Value);
      PopRoots(2);
      Check(SnapshotWrite(Root, Heap.Data, Refusal), 'the forged snapshot was not written: ' + UTF8Encode(Refusal));
      Heap.Description := SnapshotDescribe(Root);

      { the arrow's code forged into the entry module's own (a template with no upvalues, so the arrow's array
        still holds enough) }
      ModTpl := nil;
      I := 0;
      while ModuleTemplateAt(I, ModPath, Tpl, ModHash) do
      begin
        if ExpandFileName(string(ModPath)) = ExpandFileName(EntryPath) then ModTpl := Tpl;
        Inc(I);
      end;
      Check((ModTpl <> nil) and ModTpl^.TopLevel, 'no top-level template for the entry module');
      { describing can allocate: the root is read again from the global }
      Check(GetV(GlobalObj, AtomOf('probeRoot'), Root) and GetV(Root, AtomOf('g'), Fn), 'no arrow g after forging');
      ObjOf(Fn)^.Native := ModTpl;
      Check(SnapshotWrite(Root, TopHeap.Data, Refusal), 'the module-code snapshot was not written: ' +
        UTF8Encode(Refusal));
      TopHeap.Description := SnapshotDescribe(Root);
    finally
      Engine.Free;
    end;

    Verdict := Restore(Heap, EntryPath, Source, Detail);
    Check(Verdict = ghvRefused, Format('the reader did not refuse the forged binding (verdict %d: %s)',
      [Ord(Verdict), UTF8Encode(Detail)]));
    Check(Detail = 'the snapshot is malformed', 'the reader refused with ' + UTF8Encode(Detail));
    Verdict := Restore(TopHeap, EntryPath, Source, Detail);
    Check(Verdict = ghvRefused, Format('the reader did not refuse a closure of module code (verdict %d: %s)',
      [Ord(Verdict), UTF8Encode(Detail)]));
    Check(Detail = 'the snapshot is malformed', 'the reader refused with ' + UTF8Encode(Detail));
  finally
    DeleteFile(IncludeTrailingPathDelimiter(Dir) + 'lib.mjs');
    DeleteFile(EntryPath);
    RemoveDir(Dir);
  end;
  WriteLn('Module cell table snapshots: passed');
end.
