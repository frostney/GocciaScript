// Awaits a script's functions from C#. An engine stays on the thread that made it, and the code after an await can go on
// on any thread, so the engine gets a thread of its own and the program passes calls to it.
//
// With the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: dotnet run

using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;
using Goccia;
using static Goccia.Library;

namespace Kitchen;

/// <summary>A script on a thread of its own. Any thread can call its functions, also several at the same time.</summary>
public sealed class ScriptThread : IDisposable
{
    private sealed record Order(string Function, string Json)
    {
        public TaskCompletionSource<string> Answer { get; } = new(TaskCreationOptions.RunContinuationsAsynchronously);
        public Held? Promise { get; set; }
    }

    private readonly ConcurrentQueue<Order> orders = new();
    private readonly List<Order> begun = []; // for the engine's thread only
    private readonly AutoResetEvent arrived = new(false);
    private readonly TaskCompletionSource started = new();
    private readonly Thread thread;
    private ulong engine;
    private volatile bool ending;

    public ScriptThread(string name, string source)
    {
        thread = new Thread(() => Work(name, source)) { Name = name };
        thread.Start();
        started.Task.GetAwaiter().GetResult();
    }

    /// <summary>Calls an async function that the script put on globalThis, with one argument as JSON, and gives its
    /// result as text.</summary>
    public Task<string> Call(string function, string json)
    {
        var order = new Order(function, json);
        orders.Enqueue(order);
        Wake();
        if (ending) order.Answer.TrySetCanceled();
        return order.Answer.Task;
    }

    /// <summary>Ends the thread and its engine. Calls that have no answer by then are cancelled.</summary>
    public void Dispose()
    {
        ending = true;
        Wake();
        thread.Join();
    }

    // the thread waits in goccia_run_pending while the script has a timer or a fetch, and for `arrived` otherwise
    private void Wake()
    {
        arrived.Set();
        goccia_wake(engine);
    }

    private void Work(string name, string source)
    {
        try
        {
            using var script = new Script(timeLimit: 1000);
            script.OnUnhandledRejection((from, reason) => Console.Error.WriteLine(Script.ToText(from, reason)));
            script.Run(name, source).Dispose();
            engine = script.Engine;
            started.SetResult();
            while (!ending)
                if (!Turn(script)) arrived.WaitOne();
        }
        catch (Exception thrown)
        {
            if (!started.TrySetException(thrown)) Console.Error.WriteLine(thrown);
        }
        ending = true;
        foreach (var order in begun) order.Answer.TrySetCanceled();
        while (orders.TryDequeue(out var order)) order.Answer.TrySetCanceled();
    }

    // begins the calls that have arrived, answers those that are done, and waits for the script's next timer or fetch.
    // It gives false when there is none
    private bool Turn(Script script)
    {
        while (orders.TryDequeue(out var order))
            try
            {
                using var argument = script.Json(order.Json);
                using var function = script.Global(order.Function);
                order.Promise = script.Call(function, argument);
                begun.Add(order);
            }
            catch (ScriptException thrown)
            {
                order.Answer.TrySetException(thrown);
                Failed(thrown);
            }
        foreach (var order in begun)
            if (Answered(script, order))
            {
                begun.Remove(order);
                return true; // an object's own toString can have settled the promise of another call
            }
        try
        {
            return script.RunNext();
        }
        catch (ScriptException thrown)
        {
            Console.Error.WriteLine(thrown.Message);
            Failed(thrown);
            return true;
        }
    }

    // asks what became of the promise, which also handles its rejection. An object's own toString runs here and can fail
    private bool Answered(Script script, Order order)
    {
        try
        {
            using var result = script.ResultOf(order.Promise!);
            if (result is null) return false;
            order.Answer.TrySetResult(script.Text(result));
        }
        catch (ScriptException thrown)
        {
            order.Answer.TrySetException(thrown);
            Failed(thrown);
        }
        order.Promise!.Dispose();
        return true;
    }

    // an error of the script's leaves the other work. A limit drops it, and then nothing settles these promises
    private void Failed(ScriptException thrown)
    {
        if (thrown.Status <= Thrown) return;
        foreach (var order in begun)
        {
            order.Answer.TrySetException(thrown);
            order.Promise!.Dispose();
        }
        begun.Clear();
    }
}

public static class Program
{
    private const string Recipes = """
        const kettle = Promise.withResolvers();
        globalThis.makeTea = async ({ cups }) => {
          if (!cups) throw new RangeError("how many cups of tea?");
          await kettle.promise;
          return `the tea is ready, ${cups} cups`;
        };
        globalThis.boilWater = async ({ minutes }) => {
          await new Promise((done) => setTimeout(done, minutes * 10));
          kettle.resolve();
          return "the water is hot";
        };
        """;

    public static async Task<int> Main()
    {
        using (var kitchen = new ScriptThread("recipes.js", Recipes))
        {
            // the tea waits for the water, so both calls are open in the engine at the same time
            var tea = kitchen.Call("makeTea", """{ "cups": 2 }""");
            Console.WriteLine(await kitchen.Call("boilWater", """{ "minutes": 3 }"""));
            Console.WriteLine(await tea);
            try
            {
                await kitchen.Call("makeTea", """{ "cups": 0 }""");
            }
            catch (ScriptException thrown)
            {
                Console.WriteLine(thrown.Message);
            }
        }
        return goccia_shutdown() == Ok ? 0 : 1;
    }
}
