using Blazorade.Mermaid.Components;
using Microsoft.AspNetCore.Components;
using Microsoft.JSInterop;

namespace MiniCamlFSharpPlayground.Controls;

public sealed class LocalMermaidRender : MermaidRender
{
    protected override async Task OnAfterRenderAsync(bool firstRender)
    {
        if (!firstRender) return;
        await using var module = await JSRuntime.InvokeAsync<IJSObjectReference>("import", "./js/blazoradeMermaid.js");
        await module.InvokeVoidAsync("renderOnly", Selector, GetConfig());
    }
}
