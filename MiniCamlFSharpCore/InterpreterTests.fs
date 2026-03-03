module mini_caml_fsharp_core.InterpreterTestsKNorm

open Microsoft.FSharp.Core
open NUnit.Framework
open mini_caml_fsharp_core.SExpr
open mini_caml_fsharp_core.Id
open mini_caml_fsharp_core.Parsing
open mini_caml_fsharp_core.Typing
open mini_caml_fsharp_core.KNormalisation
open mini_caml_fsharp_core.AlphaConv
open mini_caml_fsharp_core.BetaReduction
open mini_caml_fsharp_core.Assoc
open mini_caml_fsharp_core.Inlining
open mini_caml_fsharp_core.ConstFolding
open mini_caml_fsharp_core.Elimination
open mini_caml_fsharp_core.CommonSubElim
open mini_caml_fsharp_core.ClosureRepresentationConv
open mini_caml_fsharp_core.CmmConv
open mini_caml_fsharp_core.InterpreterShared
open mini_caml_fsharp_core.KNormInterpreter
open mini_caml_fsharp_core.ClosureRepresentationInterpreter
open mini_caml_fsharp_core.CmmInterpreter

type private test_case = {
    s_expr: string
    expected_res: KNormInterpreter.value_t
}

let private interpretation_tests: test_case list = [
    {
        s_expr = "()"
        expected_res = InterpreterShared.Unit
    }
    {
        s_expr = "13"
        expected_res = InterpreterShared.Int 13
    }
    {
        s_expr = "(let x = (<= 5 10) in x)"
        expected_res = InterpreterShared.Int 1
    }
    {
        s_expr = "(let x = (= 5 10) in x)"
        expected_res = InterpreterShared.Int 0
    }
    {
        s_expr = "(let x = 5 in x)"
        expected_res = InterpreterShared.Int 5
    }
    {
        s_expr = "(let x = 5 in (- x))"
        expected_res = InterpreterShared.Int -5
    }
    {
       s_expr = "(let x = #t in x)"
       expected_res = InterpreterShared.Int 1
    }
    {
       s_expr = "(let x = #t in (not x))"
       expected_res = InterpreterShared.Int 0
    }
    {
        s_expr = "(let x = 123.456 in x)"
        expected_res = InterpreterShared.Float 123.456
    }
    {
        s_expr = "(let x = 123.456 in (-. x))"
        expected_res = InterpreterShared.Float -123.456
    }
    {
        s_expr = "(let (, x y z) = (, 10 #t 42) in (if y then x else z))"
        expected_res = InterpreterShared.Int 10
    }
    {
        s_expr = "(let (, x y z) = (, 10 #f 42) in (if y then x else z))"
        expected_res = InterpreterShared.Int 42
    }
    {
        s_expr = "(let (, x y z) = (, 10 #f 42) in (if (not y) then x else z))"
        expected_res = InterpreterShared.Int 10
    }
    {
        s_expr = "(let-rec (add x y) = (+ x y) in (add 12 30))"
        expected_res = InterpreterShared.Int 42
    }
    {
        s_expr = "(let-rec (sub3 x y z) = (- x y z) in (sub3 12 3 4))"
        expected_res = InterpreterShared.Int 5
    }
    {
        s_expr = "(let-rec (add x y) = (+. x y) in (add 12.5 12.5))"
        expected_res = InterpreterShared.Float 25.0
    }
    {
        s_expr = "(*. 1.0 2.0 3.0 4.0 5.0)"
        expected_res = InterpreterShared.Float 120.0
    }
    {
        s_expr = "(/. 33.0 3.0 0.5)"
        expected_res = InterpreterShared.Float 22.0
    }
    {
        s_expr = @"
            (let-rec (fib x) =
                (if (<= x 1)
                    then 1
                    else (+ (fib (- x 1)) (fib (- x 2)))) in (fib 6))
        "
        expected_res = InterpreterShared.Int 13
    }
    {
        s_expr = @"
            (let-rec (fib x) : (i) -> i =
              (let-rec (fib-tail x-2 x-1 x) : (i i i) -> i =
                (if (<= x 1)
                  then x-1
                  else
                    (let (, x-2 x-1 x) = (, x-1 (+ x-2 x-1) (- x 1))
                    in (fib-tail x-2 x-1 x)))
                in (fib-tail 1 1 x))
              in (fib 6))
        "
        expected_res = InterpreterShared.Int 13
    }
    {
        s_expr = @"
            (let-rec (fact x) =
                (if (<= x 1.0)
                    then 1.0
                    else (*. x (fact (-. x 1.0 )))) in (fact 6.0))
        "
        expected_res = InterpreterShared.Float 720.0
    }
    {
        s_expr = @"
            (let-rec (foo t) : ( (, i i i) ) -> i =
                (let (, x y z) = t in (+ x y z)) in
                (foo (, 3 4 5)))
        "
        expected_res = InterpreterShared.Int 12
    }
    {
        s_expr = @"
            (let (, x y z) = (, 1 2 3) in
                (let-rec (foo a) = (+ x y z a) in (foo 42)))
        "
        expected_res = InterpreterShared.Int 48
    }
    {
        s_expr = @"
            (let-rec (fact x) =
                (if (<= x 1.0)
                    then 1.0
                    else (*. x (fact (-. x 1.0 )))) in
                (let f = fact in (f 6.0) ))
        "
        expected_res = InterpreterShared.Float 720.0
    }
    {
        s_expr = @"
            (let arr : ([] i) = (new[] 0 2) in
                (;
                (set[] arr 0 <- 10)
                (set[] arr 1 <- 20)
                (+
                    (get[] arr 0)
                    (get[] arr 1))))
        "
        expected_res = InterpreterShared.Int 30
    }
    {
        s_expr = @"
            (let arr : ([] f) = (new[] 0.0 2) in
                (;
                (set[] arr 0 <- 10.0)
                (set[] arr 1 <- 20.0)
                (+.
                    (get[] arr 0)
                    (get[] arr 1))))
        "
        expected_res = InterpreterShared.Float 30.0
    }
    {
        s_expr = @"
            (let arr_1 : ([] i) = (new[] 0 2) in
            (let arr_2 = (clone! arr_1) in
                (;
                (set[] arr_2 0 <- 10)
                (set[] arr_2 1 <- 20)
                (+
                    (get[] arr_1 0)
                    (get[] arr_1 1)))))
        "
        expected_res = InterpreterShared.Int 0
    }
    {
        s_expr = @"
            (let arr = (new[] (, 5 ()) 2) in
                (;
                (set[] arr 0 <- (, 15 ()))
                (+
                    (let (, x _) = (get[] arr 0) in x)
                    (let (, y _) = (get[] arr 1) in y))))
        "
        expected_res = InterpreterShared.Int 20
    }
    {
        // Императивный факториал
        s_expr = @"
            (let acc : ([] f) = (new[] 1.0 1) in
            (let-rec (fact-step x) =
                (if (;тут-был-вася (<= x 1.0))
                    then ()
                    else
                        (;Внимание!!!!-мутабельность!!!!-аыаыаыа
                            (let v = (get[] acc 0) in
                            (let v' = (*. x v) in
                            (;
                                (set[] acc 0 <- v')
                                (fact-step (-. x 1.0))))))) in
            (;
                (fact-step 6.0)
                (get[] acc 0))))
        "
        expected_res = InterpreterShared.Float 720.0
    }
    {
        s_expr = "(int_of_float (+. (float_of_int 123) 12.5))"
        expected_res = InterpreterShared.Int 135
    }
    {
        s_expr = @"
            (let-rec (do-loop start end iter-action) : (_ _ (fn (i) -> u)) -> _ =
                (if (<= start end)
                    then (; (iter-action start) (do-loop (+ start 1) end iter-action))
                    else ()) in
            (let cell = (;мутабельная-ячейка (new[] 0 1)) in
            (let-rec (adder x) = (set[] cell 0 <- (+ x (get[] cell 0))) in
            (; 
                (do-loop 0 10 adder) 
                (get[] cell 0)))))"
        expected_res = InterpreterShared.Int 55
    }
    {
        s_expr = "(let sum_curry = (lam (x) -> (lam (y) -> (+ x y))) in ((sum_curry 5) 8))"
        expected_res = InterpreterShared.Int 13
    }
]

[<Test>]
let testAllReprInterpretation () =
    let limit = 100
    let rec iter n e =
        printfn $"iteration %d{n}."
        match n with
        | 0 -> e
        | _ ->
            let e' = e |> BetaReduction.f
            let e' = e' |> Assoc.f
            let e' = e' |> Inlining.f 45
            let e' = e' |> ConstFolding.f
            let e' = e' |> Elimination.f
            let e' = e' |> CommonSubElim.f
            let e' = e' |> Elimination.f
            if e = e' then e' else iter (n - 1) e'

    for case in interpretation_tests do
        Id.reset ()
        let k_form =
            case.s_expr
            |> SExpr.parse
            |> Parsing.f
            |> Typing.f Typing.ProgramShouldNotReturnFunction
            |> KNormalisation.f
            |> AlphaConv.f

        let converted = (limit, k_form) ||> iter
        let res = converted |> KNormInterpreter.f
        let expected_res = case.expected_res
        Assert.AreEqual(expected_res, res)

        let converted = converted |> ClosureRepresentationConv.f
        let res = converted |> ClosureRepresentationInterpreter.f
        let expected_res : ClosureRepresentationInterpreter.value_t =
            match expected_res with
            | InterpreterShared.Unit -> InterpreterShared.Unit
            | InterpreterShared.Int i -> InterpreterShared.Int i
            | InterpreterShared.Float i -> InterpreterShared.Float i
            | _ -> failwith "invalid result type"
        Assert.AreEqual(expected_res, res)

        let converted = converted |> CmmConv.f
        let res = converted |> CmmInterpreter.f
        let expected_res  =
            match expected_res with
            | InterpreterShared.Unit -> CmmInterpreter.Unit
            | InterpreterShared.Int i -> CmmInterpreter.Int i
            | InterpreterShared.Float i -> CmmInterpreter.Float i
            | _ -> failwith "invalid result type"
        Assert.AreEqual(expected_res, res)
