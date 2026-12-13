using SExpr = mini_caml_fsharp_core.SExpr.SExpr;
using Parsing = mini_caml_fsharp_core.Parsing.Parsing;
using Typing = mini_caml_fsharp_core.Typing.Typing;
using KNormalisation = mini_caml_fsharp_core.KNormalisation.KNormalisation;
using AlphaConv = mini_caml_fsharp_core.AlphaConv.AlphaConv;
using BetaReduction = mini_caml_fsharp_core.BetaReduction.BetaReduction;
using Assoc = mini_caml_fsharp_core.Assoc.Assoc;
using Inlining = mini_caml_fsharp_core.Inlining.Inlining;
using ConstFolding = mini_caml_fsharp_core.ConstFolding.ConstFolding;
using Elimination = mini_caml_fsharp_core.Elimination.Elimination;
using CommonSubElim = mini_caml_fsharp_core.CommonSubElim.CommonSubElim;
using Interpreter = mini_caml_fsharp_core.KNormInterpreter.KNormInterpreter;
using Microsoft.AspNetCore.Components;
using mini_caml_fsharp_core;
using MiniCamlFSharpPlayground.Controls;

namespace MiniCamlFSharpPlayground.Pages;

public partial class KNormInterpreter : IDisposable
{
    [Inject] private ProgramWorkspace Workspace { get; set; } = default!;

    private string _resultText = "";
    private WorkspacePanels? _panels;
    private bool _hasResult;
    private bool _resultIsError;
    private bool _resultStale;
    private bool _disposed;

    private string ResultStatus => _resultIsError ? "Ошибка" : "Готово";
    private string ResultStatusClass => _resultIsError ? "result-status error" : "result-status success";
    private string ResultText => _hasResult
        ? _resultText
        : "Введите программу и нажмите «Запустить», чтобы увидеть результат.";

    protected override void OnInitialized() =>
        Workspace.Changed += OnWorkspaceChanged;

    private void Run()
    {
        _resultIsError = !DemoUtils.TryDo(Workspace.SourceText, out _resultText, Interpret);
        _hasResult = true;
        _resultStale = false;
        _panels?.ShowResult();
    }

    private static string Interpret(string input)
    {
        Id.Id.reset();
        var typingRule = Typing.program_output_typing_rule_t.ProgramShouldNotReturnFunction;
        var ast = Typing.f(typingRule, Parsing.f(SExpr.parse(input)));
        var kNorm = AlphaConv.f(KNormalisation.f(ast));
        for (var i = 0; i < 100; i++)
        {
            var optimized = Elimination.f(ConstFolding.f(Inlining.f(16, Assoc.f(BetaReduction.f(kNorm)))));
            optimized = Elimination.f(CommonSubElim.f(optimized));
            if (optimized.Equals(kNorm))
                break;
            kNorm = optimized;
        }
        var result = Interpreter.f(kNorm);
        return result.ToString();
    }

    private void OnWorkspaceChanged()
    {
        if (_disposed) return;
        if (_hasResult) _resultStale = true;
        _ = InvokeAsync(StateHasChanged);
    }

    public void Dispose()
    {
        _disposed = true;
        Workspace.Changed -= OnWorkspaceChanged;
    }
}
