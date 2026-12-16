using GenShared = mini_caml_fsharp_core.GenShared.GenShared;
using GenC = mini_caml_fsharp_core.GenC.GenC;
using Typing = mini_caml_fsharp_core.Typing.Typing;
using ResourceUtility = mini_caml_fsharp_core.ResourceUtility.ResourceUtility;
using Microsoft.AspNetCore.Components;

namespace MiniCamlFSharpPlayground.Pages;

public partial class CCodeGeneration
{
    private static readonly (string Key, string Caption)[] DemoPrograms =
    {
        ("tst1", "Факториал, функция как значение"),
        ("tst2", "Факториал, массив и последовательность операций"),
        ("tst3", "Кортежи в массиве"),
        ("tst4", "Печать логического значения"),
        ("tst5", "Хвосторекурсивный Fibonacci"),
        ("tst6", "Вложенные функции и факториал"),
        ("tst7", "Клонирование массива"),
        ("tst8", "Общая ссылка на массив"),
        ("tst9", "Лямбда-выражения и каррирование"),
        ("tak", "Рекурсивная функция tak"),
        ("loop_idiom", "Цикл и передача функции в параметре"),
        ("mandelbrot", "Мандельброт, вложенные рекурсивные циклы"),
        ("mandelbrot2", "Мандельброт, циклы через функцию высшего порядка"),
        ("mandelbrot3", "Мандельброт, вычисления с кортежами"),
        ("mandelbrot_colored", "Цветной Мандельброт, вывод PPM 1024 × 1024")
    };

    private string _generatedText = "";
    private string _srcText = "";

    private void ChangeSelection(ChangeEventArgs e) =>
        _srcText = GetDemoText(e.Value?.ToString() ?? "");

    private static string GetDemoText(string demoName) =>
        DemoPrograms.Any(demo => demo.Key == demoName)
            ? ResourceUtility.read_resource_as_text($"CodeGenTests.{demoName}.sexpr")
            : "";

    private void ClearInput() =>
        _srcText = "";

    private void Generate() =>
        DemoUtils.Do(
            _srcText,
            out _generatedText,
            input =>
            {
                var settings = new GenShared.pre_gen_settings_t(
                    16,
                    100,
                    Typing.program_output_typing_rule_t.ProgramShouldReturnUnit);
                var program = GenShared.pre_gen(input, settings);
                var generated = GenC.f(program);
                var stdPrelude = ResourceUtility.read_resource_as_text("GenC.std_prelude.txt");
                return "/* bundled garbage collector library */\n/* standard library definitions */\n"
                    + generated[(generated.IndexOf(stdPrelude, StringComparison.Ordinal) + stdPrelude.Length)..];
            });
}
