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
  Goccia.Capabilities,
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
var
  V: TValue;
begin
  Check(ExternalArrayBuffer(ABytes, V), 'ExternalArrayBuffer refused ' + AName);
  PushRoot(V);
  try
    Check(InjectGlobalBinding(AName, RootAt(TempTop - 1)), 'inject ' + AName);
  finally
    PopRoots(1);
  end;
end;

procedure CheckSharing;
var
  Engine: TGocciaEngine;
  Bytes, Kept, Dropped, Empty, Huge, Odd, First, Second: TBytes;
  A, B, ErrName: TValue;
  Err: UnicodeString;
  I: Integer;
  Sum: Integer;
  V: TValue;
  Profile: TLangProfile;
begin
  SetLength(Bytes, 4096);
  for I := 0 to High(Bytes) do Bytes[I] := I and $FF;
  SetLength(Kept, 64);
  SetLength(Dropped, 64);
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    // counted loops in functions, the regions the optimising tier compiles
    Profile := Engine.Profile;
    Profile.ForLoop := True;
    Engine.Profile := Profile;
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

    // hot loops at top level (the interpreter's element paths and the baseline JIT's) and in functions called often
    // enough for the optimising tier, reading and writing the same bytes
    Sum := 0;
    for I := 0 to High(Bytes) do Inc(Sum, Bytes[I]);
    Check(Run(Engine, 'const idx = [...Array(v.length).keys()]; let s = 0; for (const r of Array(50).keys()) { s = 0; ' +
      'for (const i of idx) s += v[i]; } s;') =
      IntToStr(Sum), 'a hot loop read other bytes');
    Run(Engine, 'for (const r of Array(50).keys()) for (const i of Array(64).keys()) v[i + 1000] = (i + r) & 255; 0;');
    Check(Bytes[1000 + 63] = ((63 + 49) and $FF), 'a hot loop''s writes did not reach the embedder''s bytes');
    Check(Run(Engine, 'globalThis.sumOf = (a) => { let t = 0; for (let i = 0; i < a.length; i++) t += a[i]; return t; }; ' +
      'const fill = (a, r) => { for (let i = 0; i < 64; i++) a[i + 2000] = (i * 3 + r) & 255; }; ' +
      'let last = 0; for (const r of Array(400).keys()) { last = sumOf(v); fill(v, r); } last;') <> '',
      'the optimised loops failed');
    Check(Bytes[2000 + 63] = ((63 * 3 + 399) and $FF), 'an optimised loop''s writes did not reach the embedder''s bytes');
    Sum := 0;
    for I := 0 to High(Bytes) do Inc(Sum, Bytes[I]);
    Check(Run(Engine, 'sumOf(v);') = IntToStr(Sum), 'an optimised loop read other bytes');
    Check(Run(Engine, 'const d = new DataView(ext); d.setUint8(3000, 42); d.getUint8(1);') = '200',
      'a DataView read other bytes');
    Check(Bytes[3000] = 42, 'a DataView write did not reach the embedder''s bytes');
    Check(Run(Engine, 'const f = new Float64Array(ext, 8, 2); f[0] = 1.5; f[0];') = '1.5', 'a Float64Array view failed');

    // slice and structuredClone copy the bytes (read before anything is written to them) and stay apart; resize is
    // refused
    Check(Run(Engine, 'const c = ext.slice(0, 8); const k = structuredClone(ext); ' +
      'const before = new Uint8Array(c)[5] + "," + new Uint8Array(k)[5] + "," + new Uint8Array(k)[3000]; ' +
      'new Uint8Array(c)[0] = 99; new Uint8Array(k)[0] = 98; ' +
      'before + ":" + c.byteLength + ":" + k.byteLength + ":" + v[0];') = '5,5,42:8:4096:0',
      'a copy did not keep the bytes or wrote through to the embedder''s bytes');
    Check(Bytes[0] = 0, 'a copy wrote through to the embedder''s bytes');
    Check(Run(Engine, 'ext.resizable + ":" + (() => { try { ext.resize(8); return "resized"; } catch (e) { return e.name; } })();') =
      'false:TypeError', 'resize was not refused');

    // transfer copies the bytes out and detaches, dropping the reference; the embedder's bytes are unchanged
    Check(Run(Engine, 'const t = ext.transfer(); const moved = new Uint8Array(t)[1] + "," + new Uint8Array(t)[3000]; ' +
      'new Uint8Array(t)[1] = 3; ' +
      'moved + ":" + t.byteLength + ":" + ext.byteLength + ":" + ext.detached + ":" + v.length;') = '200,42:4096:0:true:0',
      'transfer did not copy the bytes and detach');
    Check(RefCountOf(Bytes) = 1, Format('a detached buffer kept its reference (count %d)', [RefCountOf(Bytes)]));
    Check(Bytes[1] = 200, 'transfer changed the embedder''s bytes');

    // Atomics on an odd-length external buffer's last elements update exactly their own bytes
    SetLength(Odd, 4097);
    Odd[4096] := 10;
    Odd[4095] := $34;
    Odd[4094] := $12;
    Inject('odd', Odd);
    Check(Run(Engine, 'const u8 = new Uint8Array(odd); const u16 = new Uint16Array(odd, 0, 2048); ' +
      '[Atomics.add(u8, 4096, 5), Atomics.compareExchange(u8, 4096, 15, 7), Atomics.sub(u8, 4096, 2), ' +
      'Atomics.store(u16, 2047, 0x5678), Atomics.compareExchange(u16, 2047, 0x5678, 0x9abc), Atomics.load(u16, 2047), ' +
      'Atomics.load(u8, 4096)].join(",");') = '10,15,7,22136,22136,39612,5',
      'Atomics on an external buffer''s last elements gave other values');
    Check((Odd[4096] = 5) and (Odd[4094] = $BC) and (Odd[4095] = $9A),
      'Atomics on an external buffer''s last elements did not reach the embedder''s bytes');

    // registry compaction: an earlier entry dies, a later one survives and keeps its bytes
    SetLength(First, 32);
    SetLength(Second, 32);
    Second[7] := 77;
    Check(ExternalArrayBuffer(First, A), 'ExternalArrayBuffer refused the first bytes');
    PushRoot(A);
    try
      Check(ExternalArrayBuffer(Second, B), 'ExternalArrayBuffer refused the second bytes');
      PushRoot(B);
      try
        PushRoot(MkPtr(NewArray(0, 2)));
        try
          ArrayPush(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 3));
          ArrayPush(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 2));
          Check(InjectGlobalBinding('holder', RootAt(TempTop - 1)), 'inject holder');
        finally
          PopRoots(1);
        end;
      finally
        PopRoots(1);
      end;
    finally
      PopRoots(1);
    end;
    A := VUndefined;
    B := VUndefined;
    Check(Run(Engine, 'holder.shift(); holder.length;') = '1', 'the holder kept the first buffer');
    CollectMinor;
    CollectMajor;
    Check(RefCountOf(First) = 1, Format('the dead earlier entry kept its reference (count %d)', [RefCountOf(First)]));
    Check(RefCountOf(Second) = 2, Format('the live later entry lost its reference (count %d)', [RefCountOf(Second)]));
    Check(Run(Engine, 'new Uint8Array(holder[0])[7];') = '77', 'the surviving buffer lost its bytes');
    Second[7] := 78;
    Check(Run(Engine, 'new Uint8Array(holder[0])[7];') = '78', 'the surviving buffer no longer shares its bytes');

    // a buffer nobody reaches gives its reference back after a collection
    Check(ExternalArrayBuffer(Dropped, V), 'ExternalArrayBuffer refused the dropped bytes');
    V := VUndefined;
    Check(RefCountOf(Dropped) = 2, 'the dropped buffer holds no reference');
    CollectMinor;
    CollectMajor;
    Check(RefCountOf(Dropped) = 1, Format('a collected buffer kept its reference (count %d)', [RefCountOf(Dropped)]));

    // an empty one is an ordinary buffer
    Inject('empty', Empty);
    Check(Run(Engine, 'empty.byteLength;') = '0', 'an empty buffer has bytes');

    // past the largest buffer the engine makes: refused with a RangeError, nothing kept
    try
      SetLength(Huge, Int64(1) shl 30 + 1);
    except
      on EOutOfMemory do Huge := nil;
    end;
    if Huge <> nil then
    begin
      Check(not ExternalArrayBuffer(Huge, V), 'an oversized buffer was made');
      Check(IsObject(Pending) and GetV(Pending, AtomOf('name'), ErrName) and IsString(ErrName) and
        (StrToUnicode(StrOf(ErrName)) = 'RangeError'), 'an oversized buffer left no RangeError');
      Pending := VUndefined;
      Check(RefCountOf(Huge) = 1, 'an oversized buffer kept a reference');
      Huge := nil;
    end
    else
      WriteLn('External buffers: skipped the oversized case (no memory for 1 GiB)');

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

{ an FFI pointer field outlives the call it is written in, so it refuses an external buffer's address (a view's
  too); an ordinary buffer is still taken }
procedure CheckFFIPointerField;
var
  Engine: TGocciaEngine;
  Bytes: TBytes;
  Err: UnicodeString;
begin
  SetLength(Bytes, 16);
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcFFI);
    Check(Engine.PrepareHost(Err), Err);
    Inject('ext', Bytes);
    Check(Run(Engine, 'const Holder = FFI.struct({ p: "pointer" }); ' +
      'const tryStore = (v) => { try { Holder.create({ p: v }); return "stored"; } catch (e) { return e.name; } }; ' +
      '[tryStore(ext), tryStore(new Uint8Array(ext)), tryStore(new ArrayBuffer(8))].join(",");') =
      'TypeError,TypeError,stored', 'a pointer field took an external buffer''s address');
    Check(RefCountOf(Bytes) = 2, 'the refused field changed the buffer''s reference');
  finally
    Engine.Free;
  end;
end;

begin
  CheckSharing;
  CheckFFIPointerField;
  WriteLn('External buffers: passed');
end.
