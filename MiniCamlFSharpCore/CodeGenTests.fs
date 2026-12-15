module mini_caml_fsharp_core.CodeGenTests

open Microsoft.FSharp.Core
open NUnit.Framework
open mini_caml_fsharp_core.ResourceUtility
open mini_caml_fsharp_core.GenShared
open mini_caml_fsharp_core.GenC
open mini_caml_fsharp_core.GenCSharp
open mini_caml_fsharp_core.Typing

open System.IO
open System.Diagnostics
open System.Runtime.InteropServices

type OutputType =
    | Txt
    | Ppm

type CommandResult =
    { ExitCode: int
      StandardOutput: string
      StandardError: string }

let executeShellCommand exec args =
    let start_info = ProcessStartInfo()
    start_info.FileName <- exec
    start_info.RedirectStandardError <- true
    start_info.RedirectStandardOutput <- true
    start_info.UseShellExecute <- false
    start_info.CreateNoWindow <- true
    for arg in args do
        start_info.ArgumentList.Add(arg)

    use p = new Process()
    p.StartInfo <- start_info

    let mutable output_builder = System.Text.StringBuilder()
    let mutable error_builder = System.Text.StringBuilder()

    p.OutputDataReceived.Add(fun args ->
        output_builder <-
            match args.Data with
            | text when text <> null -> output_builder.AppendLine(text)
            | _ -> output_builder)

    p.ErrorDataReceived.Add(fun args ->
        error_builder <-
            match args.Data with
            | text when text <> null -> error_builder.AppendLine(text)
            | _ -> error_builder)

    p.Start() |> ignore

    p.BeginOutputReadLine()
    p.BeginErrorReadLine()

    p.WaitForExit()

    {
        ExitCode = p.ExitCode
        StandardOutput = output_builder.ToString()
        StandardError = error_builder.ToString()
    }

[<Test>]
let testGenC () =
    let tests = [
        "tst1", Txt
        "tst2", Txt
        "tst3", Txt
        "tst4", Txt
        "tst5", Txt
        "tst6", Txt
        "tst7", Txt
        "tst8", Txt
        "tst9", Txt
        "tak", Txt
        "loop_idiom", Txt
        "mandelbrot", Txt
        "mandelbrot2", Txt
        "mandelbrot3", Txt
        "mandelbrot_colored", Ppm
    ]

    for test_name, output_type in tests do
        let test_directory = Path.GetFullPath(Path.Combine("GenCTests"))
        if not(Directory.Exists(test_directory)) then
            Directory.CreateDirectory(test_directory) |> ignore
        
        let c_file_path = Path.GetFullPath(Path.Combine("GenCTests", $"{test_name}.c"))
        let exe_file_path = Path.GetFullPath(Path.Combine("GenCTests", $"{test_name}.exe"))
        
        let output_expected_res_name =
            match output_type with
            | Txt -> $"CodeGenTests.{test_name}_output.txt"
            | Ppm -> $"CodeGenTests.{test_name}_output.ppm"
        let source_res_name = $"CodeGenTests.{test_name}.sexpr"

        printfn $"compiling {source_res_name}"
        let source = ResourceUtility.read_resource_as_text source_res_name
        let res_text =
            GenShared.pre_gen source { inlining_threshold = 16
                                       optimization_loop_limit = 100
                                       typing_rule = Typing.ProgramShouldReturnUnit}
            |> GenC.f

        printfn $"c generation is complete, writing to {c_file_path}"
        File.WriteAllText(c_file_path, res_text)

        let is_windows = RuntimeInformation.IsOSPlatform(OSPlatform.Windows)

        File.Delete(exe_file_path)
        printfn $"compiling {c_file_path}"
        let compilation_result =
            if not is_windows then
                executeShellCommand "cc" [c_file_path; "-O3"; "-o"; exe_file_path]
            else
                executeShellCommand "cl" ["/O2"; $"/Fe{exe_file_path}"; c_file_path]

        if compilation_result.ExitCode <> 0 then
            printfn $"standard output: {compilation_result.StandardOutput}"
            printfn $"standard error: {compilation_result.StandardError}"

        Assert.AreEqual(0, compilation_result.ExitCode)

        let result = executeShellCommand exe_file_path []
        let output_expected = ResourceUtility.read_resource_as_text output_expected_res_name
        Assert.AreEqual(0, result.ExitCode)
        Assert.AreEqual(output_expected, result.StandardOutput)

[<Test>]
let testBoehmGcReclaimsUnreachableVectors () =
    let source = ResourceUtility.read_resource_as_text "CodeGenTests.tst1.sexpr"
    let generated =
        GenShared.pre_gen source { inlining_threshold = 16
                                   optimization_loop_limit = 100
                                   typing_rule = Typing.ProgramShouldReturnUnit }
        |> GenC.f

    let generated_for_assertions = generated.Replace("\r\n", "\n")
    let first_include_index = System.Text.RegularExpressions.Regex.Match(generated_for_assertions, "#\\s*include").Index
    let gnu_source_index = generated_for_assertions.IndexOf("#define _GNU_SOURCE 1")
    Assert.GreaterOrEqual(gnu_source_index, 0)
    Assert.Less(gnu_source_index, first_include_index)
    StringAssert.Contains("#pragma clang fp contract(off)", generated_for_assertions)
    StringAssert.Contains("#pragma GCC optimize (\"fp-contract=off\")", generated_for_assertions)
    StringAssert.Contains("#pragma fp_contract(off)", generated_for_assertions)
    StringAssert.Contains("v_t* res_v = (v_t*) GC_malloc(sizeof(v_t) * (size_t) count.i);", generated_for_assertions)
    StringAssert.Contains(
        "int main(void) {\n    GC_INIT();\n    v_t program_result = min_caml_entry_point();",
        generated_for_assertions
    )

    let test_directory = Path.GetFullPath("GenCTests")
    Directory.CreateDirectory(test_directory) |> ignore
    let generated_file_path = Path.Combine(test_directory, "boehm_gc_generated.c")
    let harness_file_path = Path.Combine(test_directory, "boehm_gc_harness.c")
    let exe_file_path = Path.Combine(test_directory, "boehm_gc_harness.exe")

    let harness_text = """#define main min_caml_generated_main
#include "boehm_gc_generated.c"
#undef main

int main(void) {
    GC_INIT();

    v_t live = min_caml_alloc_vector(min_caml_make_int(4));
    for (int64_t nested_index = 0; nested_index < 4; nested_index++) {
        v_t nested = min_caml_alloc_vector(min_caml_make_int(256));
        for (int64_t element_index = 0; element_index < 256; element_index++) {
            nested.m.v[element_index] = min_caml_make_int(nested_index * 256 + element_index);
        }
        live.m.v[nested_index] = nested;
    }

    GC_gcollect();
    size_t heap_before = GC_get_heap_size();
    size_t total_bytes_before = GC_get_total_bytes();

    for (int iteration = 0; iteration < 20000; iteration++) {
        v_t unreachable = min_caml_alloc_vector(min_caml_make_int(1024));
        (void)unreachable;
        if ((iteration + 1) % 1000 == 0) {
            GC_gcollect();
        }
    }

    GC_gcollect();

    size_t total_bytes_after = GC_get_total_bytes();
    if (total_bytes_after - total_bytes_before < 20000 * 1024 * sizeof(v_t)) {
        fprintf(stderr, "vector allocations were not accounted by GC\n");
        return 3;
    }

    if (live.tag != MEMORY_TAG || live.m.length != 4) {
        fprintf(stderr, "live root vector was corrupted\n");
        return 1;
    }
    for (int64_t nested_index = 0; nested_index < 4; nested_index++) {
        v_t nested = live.m.v[nested_index];
        if (nested.tag != MEMORY_TAG || nested.m.length != 256) {
            fprintf(stderr, "live nested vector was corrupted\n");
            return 2;
        }
    }

    size_t heap_after = GC_get_heap_size();
    if (heap_after > heap_before + 64 * 1024 * 1024) {
        fprintf(stderr, "heap grew beyond the allowed bound\n");
        return 4;
    }

    return 0;
}
"""

    File.WriteAllText(generated_file_path, generated)
    File.WriteAllText(harness_file_path, harness_text)
    File.Delete(exe_file_path)

    let is_windows = RuntimeInformation.IsOSPlatform(OSPlatform.Windows)
    let compilation_result =
        if not is_windows then
            executeShellCommand "cc" [harness_file_path; "-O3"; "-o"; exe_file_path]
        else
            executeShellCommand "cl" ["/O2"; $"/Fe{exe_file_path}"; harness_file_path]

    if compilation_result.ExitCode <> 0 then
        printfn $"standard output: {compilation_result.StandardOutput}"
        printfn $"standard error: {compilation_result.StandardError}"
    Assert.AreEqual(0, compilation_result.ExitCode)

    let result = executeShellCommand exe_file_path []
    printfn $"standard output: {result.StandardOutput}"
    printfn $"standard error: {result.StandardError}"
    Assert.AreEqual(0, result.ExitCode)

[<Test>]
let testGenCSharp () =
    let tests = [
        "tst1", Txt
        "tst2", Txt
        "tst3", Txt
        "tst4", Txt
        "tst5", Txt
        "tst6", Txt
        "tst7", Txt
        "tst8", Txt
        "tst9", Txt
        "tak", Txt
        "loop_idiom", Txt
        "mandelbrot", Txt
        "mandelbrot2", Txt
        "mandelbrot3", Txt
        "mandelbrot_colored", Ppm
    ]

    for test_name, output_type in tests do
        let cs_proj_directory = Path.GetFullPath(Path.Combine("GenCSharpTests", $"{test_name}"))
        if not(Directory.Exists(cs_proj_directory)) then
            Directory.CreateDirectory(cs_proj_directory) |> ignore
        let cs_proj_file_path = Path.Combine(cs_proj_directory, $"{test_name}.csproj")
        let cs_file_path = Path.Combine(cs_proj_directory, "Program.cs")
        
        let output_expected_res_name =
            match output_type with
            | Txt -> $"CodeGenTests.{test_name}_output.txt"
            | Ppm -> $"CodeGenTests.{test_name}_output.ppm"
        let source_res_name = $"CodeGenTests.{test_name}.sexpr"
        
        printfn $"compiling {source_res_name}"
        let source = ResourceUtility.read_resource_as_text source_res_name
        
        let project_text, cs_text =
            GenShared.pre_gen source { inlining_threshold = 16
                                       optimization_loop_limit = 100
                                       typing_rule = Typing.ProgramShouldReturnUnit }
            |> GenCSharp.f test_name

        printfn "csharp generation is complete"
        printfn $"writing csproj content to {cs_proj_file_path}"
        File.WriteAllText(cs_proj_file_path, project_text)
        
        printfn $"writing Program.cs content to {cs_file_path}"
        File.WriteAllText(cs_file_path, cs_text)

        printfn $"compiling {cs_proj_directory}"
        let compilation_result = executeShellCommand "dotnet" ["build"; "-c"; "Release"; cs_proj_directory]
            
        printfn $"standard output: {compilation_result.StandardOutput}"
        printfn $"standard error: {compilation_result.StandardError}"

        Assert.AreEqual(0, compilation_result.ExitCode)

        let result = executeShellCommand "dotnet" ["run"; "-c"; "Release"; "--project"; cs_proj_directory]
        let output_expected = ResourceUtility.read_resource_as_text output_expected_res_name
        Assert.AreEqual(0, result.ExitCode)
        Assert.AreEqual(output_expected, result.StandardOutput)