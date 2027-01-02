// A script engine for a .NET program, on top of Goccia.cs. Copy both files into your own, and the items
// in checkout.csproj that put the library beside the program.
//
// Who owns what:
// - Script owns the engine, and Dispose frees it. Use it on the thread that made it only, so not across an await.
// - Held is a value that your program holds until Dispose, or until .NET collects it.
// - Text and errors that the library gives are copied and freed at once, in ToText and Check.
// - What a callback is given belongs to the library, and is good until the callback returns.
// - The library calls the three delegates in Script for as long as an engine lives. Nothing there tells .NET so: they are
//   static, so that they are never collected. The GCHandle in `data` does the same for a closure, until Release.

using System;
using System.Runtime.InteropServices;
using System.Text;
using static Goccia.Library;

namespace Goccia;

/// <summary>Why a call failed.</summary>
public sealed class ScriptException(int status, string name, string message, string file, int line) : Exception(message)
{
    public int Status => status;
    public string Name => name;
    public string File => file;
    public int Line => line;
}

public sealed class Held(Value value) : IDisposable
{
    public Value Value => value;

    public void Dispose()
    {
        goccia_unref(value);
        GC.SuppressFinalize(this);
    }

    // goccia_unref works from the finalizer's thread, and after the engine was freed too
    ~Held() => goccia_unref(value);
}

/// <summary>What the script passed to a function of yours.</summary>
public readonly struct Arguments(ulong engine, Value[] values)
{
    public ulong Engine => engine;

    /// <summary>An argument as text. A script that left it out gets an error.</summary>
    public string Text(int index) => index < values.Length
        ? Script.ToText(engine, values[index])
        : throw new ArgumentException($"argument {index + 1} is missing");
}

/// <summary>A function of yours. What it returns is a number in the script, and null is undefined.</summary>
public delegate double? HostFunction(Arguments arguments);

public delegate void Listener(ulong engine, Value reason);

public sealed class Script : IDisposable
{
    private static readonly Function callFunction = CallFunction;
    private static readonly Rejection callListener = CallListener;
    private static readonly CleanUp release = Release;

    private readonly ulong engine;

    /// <summary>An engine for this thread. Each call into it may take at most this many milliseconds, or any time for
    /// 0.</summary>
    public Script(long timeLimit = 0)
    {
        // a library with another number can have other functions, or the same ones with other parameters
        if (goccia_interface_version() != InterfaceVersion)
            throw new InvalidOperationException($"Goccia.cs is for version {InterfaceVersion} of the interface, "
                + $"not {goccia_interface_version()}");
        Check(goccia_config_new(out var config, out var error), error);
        try
        {
            Check(goccia_config_set_time_limit(config, timeLimit, out error), error);
            Check(goccia_engine_new(config, out engine, out error), error);
        }
        finally
        {
            goccia_config_free(config);
        }
    }

    public ulong Engine => engine;

    public void Dispose()
    {
        // tells the listener of promises that the program let go of, which goccia_engine_free doesn't
        goccia_run_pending(engine, 0, out var error);
        goccia_error_free(error);
        goccia_engine_free(engine, 0);
    }

    public Held Run(string name, string source)
    {
        byte[] nameBytes = Utf8(name), bytes = Utf8(source);
        Check(goccia_run(engine, nameBytes, (nuint)nameBytes.Length, bytes, (nuint)bytes.Length, SourceAutomatic,
            out var value, out var error), error);
        return new Held(value);
    }

    public Held Json(string json)
    {
        var bytes = Utf8(json);
        Check(goccia_parse_json(engine, bytes, (nuint)bytes.Length, out var value, out var error), error);
        return new Held(value);
    }

    public Held NewText(string text)
    {
        var bytes = Utf8(text);
        Check(goccia_new_string(engine, bytes, (nuint)bytes.Length, out var value, out var error), error);
        return new Held(value);
    }

    /// <summary>What the script put on globalThis under this name.</summary>
    public Held Global(string name)
    {
        var bytes = Utf8(name);
        using var global = GlobalObject();
        Check(goccia_get(engine, global.Value, bytes, (nuint)bytes.Length, out var value, out var error), error);
        return new Held(value);
    }

    /// <summary>Calls a function of the script's.</summary>
    public Held Call(Held function, Held argument)
    {
        Check(goccia_call(engine, function.Value, default, [argument.Value], 1, out var result, out var error), error);
        GC.KeepAlive(function); // or .NET could let go of a value as soon as it has been read, before the call
        GC.KeepAlive(argument);
        return new Held(result);
    }

    /// <summary>Gives the script a function that returns nothing.</summary>
    public void Define(string name, Action<Arguments> function) => Define(name, arguments =>
    {
        function(arguments);
        return null;
    });

    /// <summary>Gives the script a function.</summary>
    public void Define(string name, HostFunction function)
    {
        var bytes = Utf8(name);
        var data = GCHandle.Alloc(function);
        var status = goccia_new_function(engine, bytes, (nuint)bytes.Length, 1, callFunction, GCHandle.ToIntPtr(data),
            release, out var value, out var error);
        if (status != Ok) data.Free(); // it is still ours when the call fails
        Check(status, error);
        using var made = new Held(value);
        using var global = GlobalObject();
        Check(goccia_set(engine, global.Value, bytes, (nuint)bytes.Length, made.Value, out error), error);
    }

    /// <summary>Tells the listener why a promise was rejected that nothing in the script handles.</summary>
    public void OnUnhandledRejection(Listener listener)
    {
        var data = GCHandle.Alloc(listener);
        var status = goccia_on_unhandled_rejection(engine, callListener, GCHandle.ToIntPtr(data), release,
            out var error);
        if (status != Ok) data.Free();
        Check(status, error);
    }

    public double Number(Held value)
    {
        Check(goccia_to_number(engine, value.Value, out var number, out var error), error);
        GC.KeepAlive(value);
        return number;
    }

    public string Text(Held value)
    {
        var text = ToText(engine, value.Value);
        GC.KeepAlive(value);
        return text;
    }

    /// <summary>The promise's value, or null while it is not settled. It throws what the promise was rejected with.
    /// </summary>
    public Held? ResultOf(Held promise)
    {
        Check(goccia_promise_result(engine, promise.Value, out var state, out var value, out var error), error);
        GC.KeepAlive(promise);
        var result = new Held(value);
        if (state == PromiseFulfilled) return result;
        using (result)
            return state == PromiseRejected ? throw new ScriptException(Thrown, "", Text(result), "", 0) : null;
    }

    /// <summary>Runs what is left to do until the promise is settled, and gives its value. It throws what it was
    /// rejected with.</summary>
    public Held Settled(Held promise)
    {
        while (true)
        {
            if (ResultOf(promise) is { } result) return result;
            if (!RunNext()) throw new ScriptException(Thrown, "", "nothing is left that could settle the promise", "", 0);
        }
    }

    /// <summary>Runs everything that is left to do.</summary>
    public void Finish()
    {
        while (RunNext()) { }
    }

    /// <summary>A value as text.</summary>
    public static string ToText(ulong engine, Value value)
    {
        Check(goccia_to_text(engine, value, out var text, out var length, out var error), error);
        var copy = Copy(text, length);
        goccia_free(text);
        return copy;
    }

    /// <summary>Waits for the next timer or promise, and runs its callbacks. It gives false when there is none to wait
    /// for.</summary>
    public bool RunNext()
    {
        Check(goccia_pending_state(engine, out var state, out _, out var error), error);
        if (state != PendingWork) return false;
        Check(goccia_run_pending(engine, -1, out error), error);
        return true;
    }

    private Held GlobalObject()
    {
        Check(goccia_global(engine, out var value, out var error), error);
        return new Held(value);
    }

    private static void Check(int status, nint error)
    {
        if (status == Ok) return;
        var failure = new ScriptException(status, Copy(goccia_error_name(error, out var name), name),
            Copy(goccia_error_message(error, out var message), message),
            Copy(goccia_error_file(error, out var file), file), goccia_error_line(error));
        goccia_error_free(error);
        throw failure;
    }

    private static byte[] Utf8(string text) => Encoding.UTF8.GetBytes(text);

    private static string Copy(nint text, nuint length) => Marshal.PtrToStringUTF8(text, (int)length);

    // Calls the closure behind `data`. No exception may cross into the library, so one becomes an error in the script:
    // a TypeError with its message, whatever was thrown
    private static int CallFunction(ulong engine, nint data, in Value self, Value[]? arguments, nuint count,
        out Value result, out nint error)
    {
        result = default;
        try
        {
            error = 0;
            var function = (HostFunction)GCHandle.FromIntPtr(data).Target!;
            return function(new Arguments(engine, arguments ?? [])) is double number
                ? goccia_new_number(engine, number, out result, out error)
                : Ok;
        }
        catch (Exception thrown)
        {
            byte[] name = Utf8("TypeError"), message = Utf8(thrown.Message);
            return goccia_throw_error(engine, name, (nuint)name.Length, message, (nuint)message.Length, out error);
        }
    }

    private static int CallListener(ulong engine, nint data, in Value reason, out nint error)
    {
        error = 0;
        try
        {
            ((Listener)GCHandle.FromIntPtr(data).Target!)(engine, reason);
        }
        catch (Exception thrown)
        {
            Console.Error.WriteLine(thrown);
        }
        return Ok;
    }

    private static void Release(nint data) => GCHandle.FromIntPtr(data).Free();
}
