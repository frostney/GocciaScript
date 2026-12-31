// A small till in C# whose rules are a script: it gives the script a function, calls the script's functions, reads what
// they return and throw, and waits for a timer and a promise.
//
// On Linux, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: dotnet run
//
// Script.cs has the engine and says who owns what.

using System;
using System.Globalization;
using Goccia;
using static Goccia.Library;

namespace Till;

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
        script.Define("price", arguments => arguments.Text(0) switch
        {
            "tea" => 3.25,
            "cup" => 5.5,
            var name => throw new ArgumentException($"no price for {name}"),
        });

        // run the script, and read the value of its last line
        using var last = script.Run("checkout.js", Rules);
        print($"the script ends with {Shown(script.Number(last))}");

        // call its functions
        using var total = script.Global("total");
        using var checkout = script.Global("checkout");
        using var basket = script.Json("""["tea", "cup"]""");
        using var unknown = script.Json("""["milk"]""");
        using var cost = script.Call(total, basket);
        print($"tea and a cup cost {Shown(script.Number(cost))}");

        // what it throws comes back as an error
        try
        {
            script.Call(total, unknown).Dispose();
        }
        catch (ScriptException thrown) when (thrown.Status == Thrown)
        {
            print($"{thrown.File}, line {thrown.Line}: {thrown.Name}: {thrown.Message}");
        }

        // an async function returns a promise
        using var promise = script.Call(checkout, basket);
        using var paid = script.Settled(promise);
        print(script.Text(paid));

        // nobody waits for this one, so its error goes to the listener above
        script.Call(checkout, unknown).Dispose();
        script.Finish();
    }

    public static int Main()
    {
        Run(Console.WriteLine);
        // ends the threads that the library made. A program calls it once, when it has no engine left
        return goccia_shutdown() == Ok ? 0 : 1;
    }

    private static string Shown(double number) => number.ToString(CultureInfo.InvariantCulture);
}
