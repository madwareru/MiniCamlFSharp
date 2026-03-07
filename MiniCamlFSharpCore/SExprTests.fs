module mini_caml_fsharp_core.SExprTests

open Microsoft.FSharp.Core
open NUnit.Framework
open mini_caml_fsharp_core.Document
open mini_caml_fsharp_core.SExpr

[<Test>]
let testSExprParser () =
    let tests: (string * SExpr.SExprLight) list =
        [ "123", SExpr.SExprLightInt 123

          "hello?", SExpr.SExprLightId(Seq.toList "hello?")

          "(1 2.51 #f)", SExpr.SExprLightList
            [ SExpr.SExprLightInt 1; SExpr.SExprLightFloat 2.51; SExpr.SExprLightBool false ]

          @"(
    (1 2 3)
    (1 2 3)
    (1 2 3))",
          
          SExpr.SExprLightList
              [ SExpr.SExprLightList [ SExpr.SExprLightInt 1; SExpr.SExprLightInt 2; SExpr.SExprLightInt 3 ]
                SExpr.SExprLightList [ SExpr.SExprLightInt 1; SExpr.SExprLightInt 2; SExpr.SExprLightInt 3 ]
                SExpr.SExprLightList [ SExpr.SExprLightInt 1; SExpr.SExprLightInt 2; SExpr.SExprLightInt 3 ] ]

          "(a/test 2 1 + 3)",
          SExpr.SExprLightList
              [ SExpr.SExprLightId(Seq.toList "a/test")
                SExpr.SExprLightInt 2
                SExpr.SExprLightInt 1
                SExpr.SExprLightId(Seq.toList "+")
                SExpr.SExprLightInt 3 ] ]

    for source, expected in tests do
        let doc = Document.make "test.sexpr" source
        let s_expr, pos_map = SExpr.parse_doc doc
        let s_expr' = s_expr |> SExpr.drop_id
        Assert.AreEqual(expected, s_expr')
