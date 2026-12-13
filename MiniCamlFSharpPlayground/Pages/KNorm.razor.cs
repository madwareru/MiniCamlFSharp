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
using Microsoft.AspNetCore.Components;
using mini_caml_fsharp_core;
using MiniCamlFSharpPlayground.Controls;

namespace MiniCamlFSharpPlayground.Pages;

public enum KNormOperation
{
    KNormalize,
    AlphaConvert,
    BetaReduce,
    Reassoc,
    Inline,
    ConstFold,
    DeadCodeEliminate,
    CommonSubElimination,
    Optimize,
}

public partial class KNorm : IDisposable
{
    [Inject] private ProgramWorkspace Workspace { get; set; } = default!;

    private string _parsedText = "";
    private KNormOperation _operation = KNormOperation.KNormalize;
    private WorkspacePanels? _panels;
    private bool _hasResult;
    private bool _resultIsError;
    private bool _resultStale;
    private bool _disposed;

    private string ResultStatus => _resultIsError ? "Ошибка" : "Готово";
    private string ResultStatusClass => _resultIsError ? "result-status error" : "result-status success";
    private string ResultHint => _operation switch
    {
        KNormOperation.KNormalize => "Сложные выражения разбиты на простые связывания с промежуточными переменными.",
        KNormOperation.AlphaConvert => "Все имена уникальны: затенение устранено числовыми суффиксами.",
        KNormOperation.BetaReduce => "Простые связывания заменены непосредственными значениями переменных.",
        KNormOperation.Reassoc => "Вложенные let-выражения выстроены в последовательную цепочку.",
        KNormOperation.Inline => "Тела подходящих коротких функций подставлены в места вызовов.",
        KNormOperation.ConstFold => "Выражения с известными значениями вычислены во время компиляции.",
        KNormOperation.DeadCodeEliminate => "Неиспользуемые связывания удалены из представления.",
        KNormOperation.CommonSubElimination => "Повторяющиеся вычисления используют один общий результат.",
        KNormOperation.Optimize => "Проходы повторялись до неподвижной точки или лимита итераций.",
        _ => throw new ArgumentOutOfRangeException(nameof(_operation)),
    };
    private string ResultText => _hasResult
        ? _parsedText
        : "Выберите проход и нажмите «Применить проход», чтобы увидеть KNorm.";

    protected override void OnInitialized() =>
        Workspace.Changed += OnWorkspaceChanged;

    private void SelectOperation(KNormOperation operation)
    {
        if (_operation == operation) return;
        _operation = operation;
        MarkResultStale();
    }

    private string OperationClass(KNormOperation operation) =>
        _operation == operation ? "operation-tab active" : "operation-tab";

    private static string OperationLabel(KNormOperation operation) => operation switch
    {
        KNormOperation.KNormalize => "K-нормализация",
        KNormOperation.AlphaConvert => "Alpha-конверсия",
        KNormOperation.BetaReduce => "Beta-редукция",
        KNormOperation.Reassoc => "Реассоциирование",
        KNormOperation.Inline => "Встраивание",
        KNormOperation.ConstFold => "Сворачивание констант",
        KNormOperation.DeadCodeEliminate => "Устранение мёртвого кода",
        KNormOperation.CommonSubElimination => "Устранение повторяющихся подвыражений",
        KNormOperation.Optimize => "Оптимизационный цикл",
        _ => throw new ArgumentOutOfRangeException(nameof(operation)),
    };

    private void RunCurrent()
    {
        _resultIsError = !DemoUtils.TryDo(Workspace.SourceText, out _parsedText, ApplyOperation);
        _hasResult = true;
        _resultStale = false;
        _panels?.ShowResult();
    }

    private string ApplyOperation(string input)
    {
        Id.Id.reset();
        var typingRule = Typing.program_output_typing_rule_t.ProgramShouldNotReturnFunction;
        var ast = Typing.f(typingRule, Parsing.f(SExpr.parse(input)));
        var kNorm = KNormalisation.f(ast);

        switch (_operation)
        {
            case KNormOperation.KNormalize:
                return kNorm.ToString();
        }

        kNorm = AlphaConv.f(kNorm);
        switch (_operation)
        {
            case KNormOperation.AlphaConvert:
                return kNorm.ToString();
            case KNormOperation.Optimize:
                for (var i = 0; i < 100; i++)
                {
                    var optimized = Elimination.f(ConstFolding.f(Inlining.f(16, Assoc.f(BetaReduction.f(kNorm)))));
                    optimized = Elimination.f(CommonSubElim.f(optimized));
                    if (optimized.Equals(kNorm))
                        break;
                    kNorm = optimized;
                }
                return kNorm.ToString();
        }

        kNorm = BetaReduction.f(kNorm);
        if (_operation == KNormOperation.BetaReduce) return kNorm.ToString();
        kNorm = Assoc.f(kNorm);
        if (_operation == KNormOperation.Reassoc) return kNorm.ToString();
        kNorm = Inlining.f(16, kNorm);
        if (_operation == KNormOperation.Inline) return kNorm.ToString();
        kNorm = ConstFolding.f(kNorm);
        if (_operation == KNormOperation.ConstFold) return kNorm.ToString();
        kNorm = Elimination.f(kNorm);
        if (_operation == KNormOperation.DeadCodeEliminate) return kNorm.ToString();

        switch (_operation)
        {
            case KNormOperation.CommonSubElimination:
                return Elimination.f(CommonSubElim.f(kNorm)).ToString();
            default:
                throw new ArgumentOutOfRangeException(nameof(_operation));
        }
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
