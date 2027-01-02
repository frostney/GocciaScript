// Shows that `checkout` in examples/libgoccia/csharp leaves no memory behind, over many engines on one thread and on many
// threads that end, that an exception in a function of the program's reaches the script as an error, and that .NET's
// garbage collector takes nothing that the library still calls. languages-test.sh runs it and gives it what the program
// prints.

using System;
using System.IO;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Text;
using System.Threading;
using Goccia;

namespace Till;

public static class Memory
{
    public static int Main(string[] arguments)
    {
        var expected = File.ReadAllText(arguments[0]);
        ExceptionInACallback();
        ValuesLetGoOf();
        ExpectSteady("C#: engines one after another", 100, 200, () => RunOnce(expected));
        ExpectSteady("C#: long texts and errors", 20, 40, ReadMuch);
        ExpectSteady("C#: engines on threads that end, 4 at a time", 10, 60, () =>
        {
            Exception? failure = null;
            var threads = Enumerable.Range(0, 4).Select(_ => new Thread(() =>
            {
                try { RunOnce(expected); }
                catch (Exception thrown) { failure = thrown; }
            })).ToArray();
            foreach (var thread in threads) thread.Start();
            foreach (var thread in threads) thread.Join();
            if (failure != null) throw failure;
        });
        return Library.goccia_shutdown() == Library.Ok ? 0 : 1;
    }

    private static void RunOnce(string expected)
    {
        var printed = new StringBuilder();
        Checkout.Run(line => printed.Append(line).Append('\n'));
        if (printed.ToString() != expected) throw new InvalidOperationException($"it printed\n{printed}");
    }

    [DllImport("goccia", CallingConvention = CallingConvention.Cdecl)]
    private static extern int goccia_held_count(ulong engine, out long count, nint error);

    // An engine takes its values along when it ends, so one that this program does not let go of shows only before that
    private static void ValuesLetGoOf()
    {
        using var script = new Script();
        script.Define("held", arguments =>
            goccia_held_count(arguments.Engine, out var count, 0) == Library.Ok ? count : throw new InvalidOperationException());
        double Held()
        {
            using var count = script.Run("held.js", "held()");
            return script.Number(count);
        }
        var before = Held();
        script.Run("functions.js", "globalThis.same = (x) => x; globalThis.later = async (x) => x").Dispose();
        script.Define("other", _ => 1);
        script.Define("nothing", _ => { });
        using (var nothing = script.Run("nothing.js", "nothing()"))
            if (script.Text(nothing) != "undefined") throw new InvalidOperationException(script.Text(nothing));
        script.Define("first", arguments => { arguments.Text(0); });
        using (var missing = script.Run("missing.js", "try { first() } catch (error) { String(error) }"))
            if (script.Text(missing) != "TypeError: argument 1 is missing") throw new InvalidOperationException(script.Text(missing));
        using (var sameFunction = script.Global("same"))
        using (var laterFunction = script.Global("later"))
        using (var list = script.Json("[1, 2]"))
        using (var same = script.Call(sameFunction, list))
        using (var promise = script.Call(laterFunction, list))
        using (var later = script.Settled(promise))
            if (script.Text(same) != "1,2" || script.Text(later) != "1,2") throw new InvalidOperationException();
        try { script.Run("error.js", "throw {}").Dispose(); }
        catch (ScriptException) { }
        foreach (var (source, message) in new[]
        {
            ("Promise.reject(new Error('no'))", "Error: no"),
            ("new Promise(() => {})", "nothing is left that could settle the promise"),
        })
        {
            using var promise = script.Run("promise.js", source);
            var said = "nothing";
            try { script.Settled(promise).Dispose(); }
            catch (ScriptException failure) { said = failure.Message; }
            if (said != message) throw new InvalidOperationException($"{source} gave {said}");
        }
        script.Run("stuck.js", "await new Promise(() => {}); export {}").Dispose();
        script.Finish();
        if (Held() != before) throw new InvalidOperationException("values are still held");
        // what is not disposed of is let go of by .NET's collector
        LeaveOne(script);
        Collect();
        if (Held() != before) throw new InvalidOperationException("a value that nothing refers to is still held");
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static void LeaveOne(Script script) => script.Json("[1, 2]");

    // Reads a text and an error of 1 MB each: one that is not freed shows
    private static void ReadMuch()
    {
        using var script = new Script();
        using var text = script.Run("text.js", "'x'.repeat(1 << 20)");
        if (script.Text(text).Length != 1 << 20) throw new InvalidOperationException("the text is not whole");
        try
        {
            script.Run("error.js", "throw new Error('x'.repeat(1 << 20))").Dispose();
        }
        catch (ScriptException thrown) when (thrown.Message.Length == 1 << 20)
        {
            return;
        }
        throw new InvalidOperationException("the error is not whole");
    }

    private static void Collect()
    {
        GC.Collect();
        GC.WaitForPendingFinalizers();
        GC.Collect();
    }

    private static void ExceptionInACallback()
    {
        var kept = Define(out var script);
        Collect();
        if (!kept.All(closure => closure.IsAlive)) throw new InvalidOperationException("a closure was collected that the library can call");
        using (var text = script.Run("fail.js", "try { fail(1) } catch (error) { String(error) }"))
            if (script.Text(text) != "TypeError: no way out") throw new InvalidOperationException(script.Text(text));
        script.Dispose();
        Collect();
        if (kept.Any(closure => closure.IsAlive)) throw new InvalidOperationException("a closure outlived its engine");
    }

    // a method of its own, so that no variable keeps the closures
    [MethodImpl(MethodImplOptions.NoInlining)]
    private static WeakReference[] Define(out Script script)
    {
        script = new Script();
        // a closure that uses nothing of its method is kept by .NET for the whole program
        var calls = 0;
        HostFunction fail = _ => throw new InvalidOperationException(++calls == 1 ? "no way out" : "again");
        Listener listen = (_, _) => calls++;
        script.Define("fail", fail);
        script.OnUnhandledRejection(listen);
        return [new WeakReference(fail), new WeakReference(listen)];
    }

    // The memory that the process has, in KiB
    private static long Resident() =>
        long.Parse(File.ReadAllText("/proc/self/statm").Split(' ')[1]) * Environment.SystemPageSize / 1024;

    // What stays behind makes the process grow every time, and what an allocator keeps for later does not. So only a third
    // growth in a row fails
    private static void ExpectSteady(string what, int first, int rounds, Action round)
    {
        const long Allowed = 4096;
        for (var attempt = 1; ; attempt++)
        {
            for (var i = 0; i < first; i++) round();
            Collect();
            var before = Resident();
            for (var i = 0; i < rounds; i++) round();
            Collect();
            var after = Resident();
            Console.WriteLine($"  {what}: {before} KiB, and {after} KiB after {rounds} more");
            if (after - before <= Allowed) return;
            if (attempt == 3) throw new InvalidOperationException($"{what} left {after - before} KiB behind");
        }
    }
}
