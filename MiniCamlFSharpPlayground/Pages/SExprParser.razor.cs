using mini_caml_fsharp_core;
using SExpr = mini_caml_fsharp_core.SExpr.SExpr;
using System.Text;
using Microsoft.AspNetCore.Components;
using MiniCamlFSharpPlayground.Controls;

namespace MiniCamlFSharpPlayground.Pages;

public enum SExprOperation
{
    Tokenize,
    Parse,
}

public partial class SExprParser : IDisposable
{
    [Inject] private ProgramWorkspace Workspace { get; set; } = default!;

    private string _parsedText = "";
    private SExprOperation _operation = SExprOperation.Parse;
    private WorkspacePanels? _panels;
    private bool _hasResult;
    private bool _resultIsError;
    private bool _resultStale;
    private bool _disposed;

    private string ResultStatus => _resultIsError ? "Ошибка" : "Готово";
    private string ResultStatusClass => _resultIsError ? "result-status error" : "result-status success";
    private string ResultHint => _operation == SExprOperation.Tokenize
        ? "Лексический анализ разбивает текст на токены, ещё не строя вложенную структуру."
        : "Синтаксический разбор превращает токены во вложенное S-выражение.";
    private string ResultText => _hasResult
        ? _parsedText
        : "Выберите пример или введите программу, затем нажмите «Разобрать».";

    protected override void OnInitialized() =>
        Workspace.Changed += OnWorkspaceChanged;

    private void SelectOperation(SExprOperation operation)
    {
        if (_operation == operation) return;
        _operation = operation;
        MarkResultStale();
    }

    private string OperationClass(SExprOperation operation) =>
        _operation == operation ? "operation-tab active" : "operation-tab";

    private void RunCurrent()
    {
        _resultIsError = !DemoUtils.TryDo(
            Workspace.SourceText,
            out _parsedText,
            input => _operation == SExprOperation.Tokenize ? Tokenize(input) : Parse(input));
        _hasResult = true;
        _resultStale = false;
        _panels?.ShowResult();
    }

    private static string Parse(string input) =>
        SExpr.parse(input).ToString();

    private static string Tokenize(string input)
    {
        var lexer = ParserCombinators.toSeqLexer(SExpr.lex_step);
        var convertedString = Microsoft.FSharp.Collections.SeqModule.ToList(input);
        var tokens = lexer.Invoke(convertedString);
        if (tokens == null) return "";

        var sb = new StringBuilder();
        foreach (var token in tokens.Where(it => it != null))
            sb.AppendLine(token.ToString());

        return sb.ToString();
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
