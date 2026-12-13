namespace MiniCamlFSharpPlayground;

public static class DemoUtils
{
    public static void Do(in string input, out string resultTarget, Func<string, string> func) =>
        TryDo(input, out resultTarget, func);

    public static bool TryDo(string input, out string resultTarget, Func<string, string> func)
    {
        try
        {
            resultTarget = func.Invoke(input);
            return true;
        }
        catch (Exception exception)
        {
            resultTarget = $"Возникла ошибка: {exception.Message}";
            return false;
        }
    }

}