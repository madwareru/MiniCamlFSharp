using SExpr = mini_caml_fsharp_core.SExpr.SExpr;
using Typing = mini_caml_fsharp_core.Typing.Typing;
using Parsing = mini_caml_fsharp_core.Parsing.Parsing;
using Microsoft.AspNetCore.Components;
using mini_caml_fsharp_core;
using MiniCamlFSharpPlayground.Controls;

namespace MiniCamlFSharpPlayground.Pages;

public enum ASTOperation
{
    Parse,
    InferTypes,
}

public partial class ASTParsing : IDisposable
{
    [Inject] private ProgramWorkspace Workspace { get; set; } = default!;

    private string _parsedText = "";
    private ASTOperation _operation = ASTOperation.InferTypes;
    private WorkspacePanels? _panels;
    private bool _hasResult;
    private bool _resultIsError;
    private bool _resultStale;
    private bool _disposed;

    private string ResultStatus => _resultIsError ? "Ошибка" : "Готово";
    private string ResultStatusClass => _resultIsError ? "result-status error" : "result-status success";
    private string ResultHint => _operation == ASTOperation.Parse
        ? "Это синтаксическое дерево без дополнительного прохода вывода типов."
        : "Унификация вывела типы связанных имён и проверила согласованность выражений.";
    private string ResultText => _hasResult
        ? _parsedText
        : "Введите программу и нажмите «Разобрать», чтобы увидеть AST.";

    protected override void OnInitialized() =>
        Workspace.Changed += OnWorkspaceChanged;

    private void SelectOperation(ASTOperation operation)
    {
        if (_operation == operation) return;
        _operation = operation;
        MarkResultStale();
    }

    private string OperationClass(ASTOperation operation) =>
        _operation == operation ? "operation-tab active" : "operation-tab";

    private void RunCurrent()
    {
        _resultIsError = !DemoUtils.TryDo(
            Workspace.SourceText,
            out _parsedText,
            input => _operation == ASTOperation.Parse ? Parse(input) : InferTypes(input));
        _hasResult = true;
        _resultStale = false;
        _panels?.ShowResult();
    }

    private static string Parse(string input)
    {
        Id.Id.reset();
        return Parsing.f(SExpr.parse(input)).ToString();
    }

    private static string InferTypes(string input)
    {
        Id.Id.reset();
        var typingRule = Typing.program_output_typing_rule_t.ProgramShouldNotReturnFunction;
        var ast = Typing.f(typingRule, Parsing.f(SExpr.parse(input)));
        return ast.ToString();
    }

    private void OnWorkspaceChanged()
    {
        if (_disposed) return;
        MarkResultStale();
        _ = InvokeAsync(StateHasChanged);
    }

    private void MarkResultStale()
    {
        if (_hasResult) _resultStale = true;
    }

    public void Dispose()
    {
        _disposed = true;
        Workspace.Changed -= OnWorkspaceChanged;
    }
}
