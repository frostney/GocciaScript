// What Script.cs uses of goccia.h, written by hand. The names, the order and the types are the header's.

using System.Runtime.InteropServices;

namespace Goccia;

[StructLayout(LayoutKind.Sequential)]
public struct Value
{
    private ulong privateA, privateB;
}

public static class Library
{
    public const uint InterfaceVersion = 1;

    public const int Ok = 0;
    public const int Thrown = 16;
    public const int SourceAutomatic = 0;
    public const int PendingWork = 1;
    public const int PromiseFulfilled = 1;
    public const int PromiseRejected = 2;

    [UnmanagedFunctionPointer(CallingConvention.Cdecl)]
    public delegate void CleanUp(nint data);

    [UnmanagedFunctionPointer(CallingConvention.Cdecl)]
    public delegate int Function(ulong engine, nint data, in Value self,
        [MarshalAs(UnmanagedType.LPArray, SizeParamIndex = 4)] Value[]? arguments, nuint argumentsCount,
        out Value result, out nint error);

    [UnmanagedFunctionPointer(CallingConvention.Cdecl)]
    public delegate int Rejection(ulong engine, nint data, in Value reason, out nint error);

    private const string Name = "goccia";

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern uint goccia_interface_version();

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern void goccia_free(nint memory);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern void goccia_error_free(nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern nint goccia_error_name(nint error, out nuint length);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern nint goccia_error_message(nint error, out nuint length);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern nint goccia_error_file(nint error, out nuint length);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_error_line(nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_config_new(out nint config, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern void goccia_config_free(nint config);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_config_set_time_limit(nint config, long milliseconds, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_engine_new(nint config, out ulong engine, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_engine_free(ulong engine, nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_shutdown();

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_run(ulong engine, byte[] name, nuint nameLength, byte[] source,
        nuint sourceLength, int kind, out Value result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_pending_state(ulong engine, out int state, out long dueMs, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_run_pending(ulong engine, long timeoutMs, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_wake(ulong engine);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_unref(Value value);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_new_number(ulong engine, double number, out Value result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_new_string(ulong engine, byte[] text, nuint textLength, out Value result,
        out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_parse_json(ulong engine, byte[] json, nuint jsonLength, out Value result,
        out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_to_number(ulong engine, Value value, out double result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_to_text(ulong engine, Value value, out nint text, out nuint textLength,
        out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_global(ulong engine, out Value result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_get(ulong engine, Value target, byte[] name, nuint nameLength,
        out Value result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_set(ulong engine, Value target, byte[] name, nuint nameLength, Value value,
        out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_call(ulong engine, Value function, Value self, Value[] arguments,
        nuint argumentsCount, out Value result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_new_function(ulong engine, byte[] name, nuint nameLength, int length,
        Function callback, nint data, CleanUp cleanUp, out Value result, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_throw_error(ulong engine, byte[] name, nuint nameLength, byte[] message,
        nuint messageLength, out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_promise_result(ulong engine, Value promise, out int state, out Value result,
        out nint error);

    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]
    public static extern int goccia_on_unhandled_rejection(ulong engine, Rejection callback, nint data,
        CleanUp cleanUp, out nint error);
}
