namespace MiniCamlFSharpPlayground;

public sealed class ProgramWorkspace
{
    public string SourceText { get; private set; } = "";
    public string SelectedDemoKey { get; private set; } = "";
    public bool IsModified => SelectedDemoKey.Length == 0
        ? SourceText.Length > 0
        : SourceText != DemoProgramProvider.GetDemoText(SelectedDemoKey);

    public event Action? Changed;

    public void SetSource(string value)
    {
        value ??= "";
        if (SourceText == value) return;
        SourceText = value;
        Changed?.Invoke();
    }

    public void SelectDemo(string key)
    {
        var source = DemoProgramProvider.GetDemoText(key);
        if (SelectedDemoKey == key && SourceText == source) return;
        SelectedDemoKey = key;
        SourceText = source;
        Changed?.Invoke();
    }

    public void ResetDemo()
    {
        if (SelectedDemoKey.Length == 0)
        {
            SetSource("");
            return;
        }

        SelectDemo(SelectedDemoKey);
    }
}
