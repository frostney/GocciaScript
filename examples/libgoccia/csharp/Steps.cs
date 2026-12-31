// Three steps in C#: run a line of JavaScript, give the script a function, and call one of the script's. The first page of
// gocciascript.dev shows what follows each `step` comment.
//
// On Linux, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path:
// dotnet run --property:AssemblyName=steps

using System;
using Goccia;

public static class Steps
{
    public static void Main()
    {
        // step: run
        using var script = new Script();

        using var answer = script.Run("answer.js", "6 * 7");
        Console.WriteLine(script.Text(answer));

        // step: say
        script.Define("say", arguments => Console.WriteLine(
            $"The script says: {arguments.Text(0)}"));

        using var none = script.Run("say.js",
            """say("good morning")""");

        // step: shout
        using var shout = script.Run("shout.js",
            "(text) => text.toUpperCase()");
        using var coffee = script.NewText("coffee");
        using var loud = script.Call(shout, coffee);
        Console.WriteLine(script.Text(loud));

        // step:
    }
}
