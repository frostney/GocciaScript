// Awaits a script's functions from C#. An engine stays on the thread that made it, and the code after an await can go on
// on any thread, so the engine gets a thread of its own and the program passes calls to it.
//
// With the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: dotnet run

using System;
using System.Collections.Concurrent;
using System.Threading;
using System.Threading.Tasks;
using Till;
using static Till.Goccia;

namespace Kitchen;

/// <summary>A script on a thread of its own. Any thread can call its functions, also several at the same time.</summary>
public sealed class ScriptThread : IDisposable
{
    // calls one of the script's functions, and gives the program what became of it
    private const string Caller = """
        globalThis.call = async ({ id, name, argument }) => {
          try {
            succeeded(id, await globalThis[name](argument));
          } catch (error) {
            failed(id, error);
          }
        };
        """;

    private readonly ConcurrentQueue<string> calls = new();
    private readonly ConcurrentDictionary<string, TaskCompletionSource<string>> answers = new();
    private readonly AutoResetEvent arrived = new(false);
    private readonly TaskCompletionSource started = new();
    private readonly Thread thread;
    private ulong engine;
    private int lastId;
    private volatile bool ending;

    public ScriptThread(string name, string source)
    {
        thread = new Thread(() => Work(name, source)) { Name = name };
        thread.Start();
        started.Task.GetAwaiter().GetResult();
    }

    /// <summary>Calls a function that the script put on globalThis, with one argument as JSON.</summary>
    public Task<string> Call(string name, string json)
    {
        var id = Interlocked.Increment(ref lastId);
        var answer = new TaskCompletionSource<string>(TaskCreationOptions.RunContinuationsAsynchronously);
        answers[$"{id}"] = answer;
        calls.Enqueue($$"""{ "id": {{id}}, "name": "{{name}}", "argument": {{json}} }""");
        Wake();
        if (ending) answer.TrySetCanceled();
        return answer.Task;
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
            script.Define("succeeded", (from, arguments) =>
                Answer(from, arguments).TrySetResult(Script.ToText(from, arguments[1])) ? 1 : 0);
            script.Define("failed", (from, arguments) => Answer(from, arguments).TrySetException(
                new ScriptException(Thrown, "", Script.ToText(from, arguments[1]), "", 0)) ? 1 : 0);
            script.Run("caller.js", Caller).Dispose();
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
        foreach (var answer in answers.Values) answer.TrySetCanceled();
    }

    // passes the calls on, then waits for the script's next timer or fetch. It gives false when there is none
    private bool Turn(Script script)
    {
        try
        {
            while (calls.TryDequeue(out var call))
            {
                using var argument = script.Json(call);
                script.Call("call", argument).Dispose();
            }
            return script.RunNext();
        }
        catch (ScriptException thrown)
        {
            Console.Error.WriteLine(thrown.Message);
            // an error in a timer leaves the other work, but a limit drops it, and then nothing answers these calls
            if (thrown.Status != Thrown)
                foreach (var id in answers.Keys)
                    if (answers.TryRemove(id, out var answer)) answer.TrySetException(thrown);
            return true;
        }
    }

    private TaskCompletionSource<string> Answer(ulong from, Value[] arguments) =>
        answers.TryRemove(Script.ToText(from, arguments[0]), out var answer) ? answer : new();
}

public static class Program
{
    private const string Recipes = """
        globalThis.serve = async ({ name, minutes }) => {
          if (!minutes) throw new RangeError(`nobody knows how to make ${name}`);
          await new Promise((done) => setTimeout(done, minutes * 10));
          return `the ${name} is ready`;
        };
        """;

    public static async Task<int> Main()
    {
        using (var kitchen = new ScriptThread("recipes.js", Recipes))
        {
            // one engine works on both at the same time
            var tea = kitchen.Call("serve", """{ "name": "tea", "minutes": 4 }""");
            var toast = kitchen.Call("serve", """{ "name": "toast", "minutes": 2 }""");
            Console.WriteLine(await await Task.WhenAny(tea, toast));
            Console.WriteLine(await tea);
            try
            {
                await kitchen.Call("serve", """{ "name": "soup" }""");
            }
            catch (ScriptException thrown)
            {
                Console.WriteLine(thrown.Message);
            }
        }
        return goccia_shutdown() == Ok ? 0 : 1;
    }
}
