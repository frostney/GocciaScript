// A small till in C# whose rules are a script: it gives the script a function, calls the script's functions, reads what
// they return and throw, and waits for a timer and a promise.
//
// With the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: dotnet run
//
// Who owns what:
// - Script owns the engine, and Dispose frees it. Use it on the thread that made it only, so not across an await.
// - Held is a value that this program holds until Dispose, or until .NET collects it.
// - Text and errors that the library gives are copied and freed at once, in ToText and Check.
// - What a callback is given belongs to the library, and is good until the callback returns.
// - The library calls the three delegates in Script for as long as an engine lives. Nothing there tells .NET so: they are
//   static, so that they are never collected. The GCHandle in `data` does the same for a closure, until Release.

using System;
using System.Globalization;
using System.Runtime.InteropServices;
using System.Text;
using static Till.Goccia;

namespace Till;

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

public delegate double HostFunction(ulong engine, Value[] arguments);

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

    /// <summary>Calls the function of this name that the script put on globalThis.</summary>
    public Held Call(string name, Held argument)
    {
        var bytes = Utf8(name);
        using var global = Global();
        Check(goccia_get(engine, global.Value, bytes, (nuint)bytes.Length, out var value, out var error), error);
        using var function = new Held(value);
        Check(goccia_call(engine, function.Value, default, [argument.Value], 1, out var result, out error), error);
        GC.KeepAlive(argument); // or .NET could let go of the value as soon as it has been read, before the call
        return new Held(result);
    }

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
        using var global = Global();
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

    private Held Global()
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

    // Calls the closure behind `data`. No exception may cross into the library, so one becomes an error in the script
    private static int CallFunction(ulong engine, nint data, in Value self, Value[]? arguments, nuint count,
        out Value result, out nint error)
    {
        result = default;
        try
        {
            var number = ((HostFunction)GCHandle.FromIntPtr(data).Target!)(engine, arguments ?? []);
            return goccia_new_number(engine, number, out result, out error);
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

public static class Checkout
{
    private const string Rules = """
        globalThis.total = (names) => names.reduce((sum, name) => sum + price(name), 0);
        globalThis.checkout = async (names) => {
          await new Promise((done) => setTimeout(done, 10));
          return `${names.length} items, ${total(names).toFixed(2)} euros`;
        };
        6 * 7;
        """;

    /// <summary>What the till does, on an engine of its own.</summary>
    public static void Run(Action<string> print)
    {
        using var script = new Script();
        script.OnUnhandledRejection((engine, reason) => print($"nobody handled {Script.ToText(engine, reason)}"));
        script.Define("price", (engine, arguments) =>
        {
            if (arguments.Length == 0) throw new ArgumentException("price needs a name");
            return Script.ToText(engine, arguments[0]) switch
            {
                "tea" => 3.25,
                "cup" => 5.5,
                var name => throw new ArgumentException($"no price for {name}"),
            };
        });

        // run the script, and read the value of its last line
        using var last = script.Run("checkout.js", Rules);
        print($"the script ends with {Shown(script.Number(last))}");

        // call its functions
        using var basket = script.Json("""["tea", "cup"]""");
        using var unknown = script.Json("""["milk"]""");
        using var cost = script.Call("total", basket);
        print($"tea and a cup cost {Shown(script.Number(cost))}");

        // what it throws comes back as an error
        try
        {
            script.Call("total", unknown).Dispose();
        }
        catch (ScriptException thrown) when (thrown.Status == Thrown)
        {
            print($"{thrown.File}, line {thrown.Line}: {thrown.Name}: {thrown.Message}");
        }

        // an async function returns a promise
        using var promise = script.Call("checkout", basket);
        using var paid = script.Settled(promise);
        print(script.Text(paid));

        // nobody waits for this one, so its error goes to the listener above
        script.Call("checkout", unknown).Dispose();
        script.Finish();
    }

    /// <summary>Whether the library is the one that Goccia.cs describes. One with another number can have other
    /// functions, or the same ones with other parameters.</summary>
    public static bool LibraryFits()
    {
        if (goccia_interface_version() == InterfaceVersion) return true;
        Console.Error.WriteLine($"this program is made for version {InterfaceVersion} of libgoccia's interface, "
            + $"and the library has version {goccia_interface_version()}");
        return false;
    }

    public static int Main()
    {
        if (!LibraryFits()) return 1;
        Run(Console.WriteLine);
        // ends the threads that the library made. A program calls it once, when it has no engine left
        return goccia_shutdown() == Ok ? 0 : 1;
    }

    private static string Shown(double number) => number.ToString(CultureInfo.InvariantCulture);
}
