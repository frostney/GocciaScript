program ExternalBufferTest;

{ An ArrayBuffer over an embedder's bytes (Goccia.TypedArrays ExternalArrayBuffer, Goccia.Typed
  NewArrayBufferOverBytes): a native write is seen by a view and a script write natively, through the plain, the
  JIT's and the DataView's element paths; slice and structuredClone copy; resize is refused; transfer copies and
  detaches, dropping the reference; a buffer nobody reaches drops it after a collection; the engine's end drops the
  rest; an empty one is an ordinary buffer. Prints "External buffers: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.TypedArrays,
  Goccia.VM;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ the dynamic array's reference count (FPC's header: the count, then the high index, before the first element) }
function RefCountOf(const ABytes: TBytes): SizeInt;
begin
  Result := PSizeInt(PByte(Pointer(ABytes)) - 2 * SizeOf(SizeInt))^;
end;

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/probe.js', ASource);
  Check(R.Ok, 'the script failed: ' + R.ErrorMessage);
  Result := R.ResultText;
end;

procedure Inject(const AName: UnicodeString; const ABytes: TBytes);
begin
  PushRoot(ExternalArrayBuffer(ABytes));
  try
    Check(InjectGlobalBinding(AName, RootAt(TempTop - 1)), 'inject ' + AName);
  finally
    PopRoots(1);
  end;
end;

procedure CheckSharing;
var
  Engine: TGocciaEngine;
  Bytes, Kept, Dropped, Empty: TBytes;
  Err: UnicodeString;
  I: Integer;
  Sum: Integer;
begin
  SetLength(Bytes, 4096);
  for I := 0 to High(Bytes) do Bytes[I] := I and $FF;
  SetLength(Kept, 64);
  SetLength(Dropped, 64);
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Check(Engine.PrepareHost(Err), Err);
    Inject('ext', Bytes);
    Check(RefCountOf(Bytes) = 2, Format('the buffer holds no reference (count %d)', [RefCountOf(Bytes)]));

    // the same memory both ways: a plain read and write, then the native side sees the write and the script the
    // native write
    Check(Run(Engine, 'globalThis.v = new Uint8Array(ext); v[1] = 200; v[5] + ":" + ext.byteLength;') = '5:4096',
      'a view does not read the embedder''s bytes');
    Check(Bytes[1] = 200, 'a script write did not reach the embedder''s bytes');
    Bytes[2] := 77;
    Check(Run(Engine, 'v[2];') = '77', 'a native write did not reach the view');

    // a hot loop (the element fast paths and the JIT's) and a DataView read and write the same bytes
    Sum := 0;
    for I := 0 to High(Bytes) do Inc(Sum, Bytes[I]);
    Check(Run(Engine, 'const idx = [...Array(v.length).keys()]; let s = 0; for (const r of Array(50).keys()) { s = 0; ' +
      'for (const i of idx) s += v[i]; } s;') =
      IntToStr(Sum), 'a hot loop read other bytes');
    Run(Engine, 'for (const r of Array(50).keys()) for (const i of Array(64).keys()) v[i + 1000] = (i + r) & 255; 0;');
    Check(Bytes[1000 + 63] = ((63 + 49) and $FF), 'a hot loop''s writes did not reach the embedder''s bytes');
    Check(Run(Engine, 'const d = new DataView(ext); d.setUint8(3000, 42); d.getUint8(1);') = '200',
      'a DataView read other bytes');
    Check(Bytes[3000] = 42, 'a DataView write did not reach the embedder''s bytes');
    Check(Run(Engine, 'const f = new Float64Array(ext, 8, 2); f[0] = 1.5; f[0];') = '1.5', 'a Float64Array view failed');

    // slice and structuredClone copy; resize is refused
    Check(Run(Engine, 'const c = ext.slice(0, 8); new Uint8Array(c)[0] = 99; const k = structuredClone(ext); ' +
      'new Uint8Array(k)[0] = 98; c.byteLength + ":" + k.byteLength + ":" + v[0];') = '8:4096:0',
      'a copy wrote through to the embedder''s bytes');
    Check(Bytes[0] = 0, 'a copy wrote through to the embedder''s bytes');
    Check(Run(Engine, 'ext.resizable + ":" + (() => { try { ext.resize(8); return "resized"; } catch (e) { return e.name; } })();') =
      'false:TypeError', 'resize was not refused');

    // transfer copies the bytes out and detaches, dropping the reference; the embedder's bytes are unchanged
    Check(Run(Engine, 'const t = ext.transfer(); new Uint8Array(t)[1] = 3; ' +
      't.byteLength + ":" + ext.byteLength + ":" + ext.detached + ":" + v.length;') = '4096:0:true:0',
      'transfer did not copy and detach');
    Check(RefCountOf(Bytes) = 1, Format('a detached buffer kept its reference (count %d)', [RefCountOf(Bytes)]));
    Check(Bytes[1] = 200, 'transfer changed the embedder''s bytes');

    // a buffer nobody reaches gives its reference back after a collection
    ExternalArrayBuffer(Dropped);
    Check(RefCountOf(Dropped) = 2, 'the dropped buffer holds no reference');
    CollectMinor;
    CollectMajor;
    Check(RefCountOf(Dropped) = 1, Format('a collected buffer kept its reference (count %d)', [RefCountOf(Dropped)]));

    // an empty one is an ordinary buffer
    PushRoot(ExternalArrayBuffer(Empty));
    try
      Check(InjectGlobalBinding('empty', RootAt(TempTop - 1)), 'inject empty');
    finally
      PopRoots(1);
    end;
    Check(Run(Engine, 'empty.byteLength;') = '0', 'an empty buffer has bytes');

    // one still reachable when the engine ends
    Inject('kept', Kept);
    CollectMinor;
    CollectMajor;
    Check(RefCountOf(Kept) = 2, 'a reachable buffer lost its reference in a collection');
    Check(Run(Engine, 'kept.byteLength;') = '64', 'a reachable buffer was lost');
  finally
    Engine.Free;
  end;
  Check(RefCountOf(Kept) = 1, Format('the engine''s end kept a reference (count %d)', [RefCountOf(Kept)]));
end;

begin
  CheckSharing;
  WriteLn('External buffers: passed');
end.
