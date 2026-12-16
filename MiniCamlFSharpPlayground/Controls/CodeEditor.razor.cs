using Microsoft.AspNetCore.Components;
using Microsoft.JSInterop;

namespace MiniCamlFSharpPlayground.Controls;

public partial class CodeEditor : IAsyncDisposable
{
    [Inject] private IJSRuntime JS { get; set; } = default!;
    [Parameter] public string Value { get; set; } = "";
    [Parameter] public EventCallback<string> ValueChanged { get; set; }
    [Parameter] public EventCallback RunRequested { get; set; }
    [Parameter] public bool ReadOnly { get; set; }
    [Parameter] public string AriaLabel { get; set; } = "Исходный код программы";
    [Parameter] public string Language { get; set; } = "sexpr";

    private ElementReference _host;
    private IJSObjectReference? _module;
    private IJSObjectReference? _editor;
    private DotNetObjectReference<CodeEditor>? _callbacks;
    private string _editorValue = "";
    private bool _disposed;

    protected override async Task OnAfterRenderAsync(bool firstRender)
    {
        if (!firstRender || _disposed) return;
        _module = await JS.InvokeAsync<IJSObjectReference>("import", "./js/editor.bundle.js");
        _callbacks = DotNetObjectReference.Create(this);
        _editor = await _module.InvokeAsync<IJSObjectReference>(
            "createEditor", _host, Value, _callbacks, new { readOnly = ReadOnly, ariaLabel = AriaLabel, language = Language });
        _editorValue = Value;
    }

    protected override async Task OnParametersSetAsync()
    {
        if (_editor is null || _disposed || Value == _editorValue) return;
        await _editor.InvokeVoidAsync("setValue", Value);
        _editorValue = Value;
    }

    [JSInvokable]
    public async Task OnDocumentChanged(string value)
    {
        if (_disposed || value == _editorValue) return;
        _editorValue = value;
        Value = value;
        await ValueChanged.InvokeAsync(value);
    }

    [JSInvokable]
    public async Task OnRunRequested()
    {
        if (!_disposed)
            await RunRequested.InvokeAsync();
    }

    public async ValueTask DisposeAsync()
    {
        if (_disposed) return;
        _disposed = true;

        try
        {
            if (_editor is not null)
            {
                await _editor.InvokeVoidAsync("destroy");
                await _editor.DisposeAsync();
            }

            if (_module is not null)
                await _module.DisposeAsync();
        }
        catch (JSDisconnectedException)
        {
        }
        finally
        {
            _callbacks?.Dispose();
        }
    }
}
