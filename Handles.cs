using System; using System.Runtime.InteropServices;
unsafe class P {
  [StructLayout(LayoutKind.Sequential)] public struct Value { public ulong a, b; }
  const string L = "handles";
  [DllImport(L, CallingConvention = CallingConvention.Cdecl)] static extern int v2(ulong e, Value v, out ulong r);
  [DllImport(L, CallingConvention = CallingConvention.Cdecl)] static extern int v3(ulong e, Value v, Value w, Value x, byte* t, nuint n, out ulong r);
  [DllImport(L, CallingConvention = CallingConvention.Cdecl)] static extern int v5(ulong e, int a, int b, int c, int d, Value v, int f, out ulong r);
  [DllImport(L, CallingConvention = CallingConvention.Cdecl)] static extern Value r1(ulong e, uint s, uint t);
  [DllImport(L, CallingConvention = CallingConvention.Cdecl)] static extern int c3(delegate* unmanaged[Cdecl]<ulong, void*, Value*, Value*, nuint, Value*, int> f, void* d);
  [DllImport(L, CallingConvention = CallingConvention.Cdecl)] static extern int c1(delegate* unmanaged[Cdecl]<ulong, void*, Value, Value, nuint, Value*, int> f, void* d);
  [UnmanagedCallersOnly(CallConvs = new[] { typeof(System.Runtime.CompilerServices.CallConvCdecl) })]
  static int HostP(ulong e, void* d, Value* t, Value* a, nuint n, Value* r) { r->a = a[2].a; r->b = (t->b >> 32 << 32) | (uint)a[2].b; return n == 3 ? 0 : 1; }
  [UnmanagedCallersOnly(CallConvs = new[] { typeof(System.Runtime.CompilerServices.CallConvCdecl) })]
  static int HostV(ulong e, void* d, Value t, Value a, nuint n, Value* r) { r->a = a.a; r->b = (a.b >> 32 << 32) | (uint)t.b; return n == 5 ? 0 : 1; }
  static ulong mix(ulong h, ulong v) => unchecked((h ^ v) * 1099511628211UL);
  static ulong mixh(ulong h, Value v) => mix(mix(mix(h, v.a), (uint)v.b), v.b >> 32);
  static int Main() { unchecked {
    int bad = 0; ulong E = 0xF1F2F3F4F5F6F7F8UL; byte x = (byte)'x';
    for (int i = 0; i < 1000000; i++) {
      Value a = new() { a = 0x8182838485868788UL + (ulong)i, b = 0x9192939495969798UL - (ulong)i }, b = new() { a = (ulong)i, b = ~(ulong)i }, c = new() { a = ~5UL, b = 0xA000000B };
      v2(E, a, out var r); if (r != mixh(mix(2, E), a)) bad++;
      v3(E, a, b, c, &x, 77, out r); if (r != mix(mix(mixh(mixh(mixh(mix(3, E), a), b), c), 'x'), 77)) bad++;
      v5(E, 1, -2, 3, -4, c, -9, out r); if (r != mix(mixh(mix(mix(mix(mix(mix(5, E), 1), (ulong)-2), 3), (ulong)-4), c), (ulong)-9)) bad++;
      if (mixh(0, r1(E, (uint)i, 4)) != mixh(0, new Value { a = E, b = (4UL << 32) | (uint)i })) bad++;
      if (c3(&HostP, null) != 0) bad++; if (c1(&HostV, null) != 0) bad++;
    }
    Console.WriteLine((bad == 0 ? "agree" : "DISAGREE " + bad) + ": C#, " + RuntimeInformation.FrameworkDescription + " " + RuntimeInformation.ProcessArchitecture);
    return bad == 0 ? 0 : 1; } }
}
