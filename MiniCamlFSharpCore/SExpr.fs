module mini_caml_fsharp_core.SExpr

open System.Collections.Generic
open Microsoft.FSharp.Core
open mini_caml_fsharp_core.ParserCombinators
open mini_caml_fsharp_core.Document

module SExpr =
    type SExprParseErrorData =
        | Plain of Pos * Pos * int * string
        | Composite of Pos * Pos * int * string * SExprParseErrorData

    exception SExprParseException of SExprParseErrorData
    
    type SExpr =
        | SExprInt of int64
        | SExprBool of bool
        | SExprFloat of double
        | SExprId of char list
        | SExprList of SExpr list
    type Token =
        | LParenToken
        | RParenToken
        | IdToken of char list
        | IntToken of int
        | BoolToken of bool
        | FloatToken of double

    let lex_from_doc s =
        let rec lex_init =
            function
            | [] -> None, []
            | (pos, TextElement ['(']) :: rest -> Some((pos, pos), LParenToken), rest
            | (pos, TextElement [')']) :: rest -> Some((pos, pos), RParenToken), rest
            | (_, TextElement [c]) :: rest when System.Char.IsWhiteSpace(c) -> lex_init rest
            | (pos, TextElement [c]) :: rest when System.Char.IsDigit(c) ->
                lex_int_or_float pos pos ((int c) - (int '0')) rest
            | (pos, TextElement chars) :: rest -> lex_id pos pos (List.append chars) rest

        and lex_int_or_float start_pos end_pos n s =
            match s with
            | (pos, TextElement [c]) :: rest when System.Char.IsDigit(c) ->
                lex_int_or_float start_pos pos (n * 10 + (int c) - (int '0')) rest
            | (pos, TextElement ['.']) :: rest -> lex_float start_pos pos (double n) 0.1 rest
            | _ -> Some((start_pos, end_pos), IntToken n), s

        and lex_float start_pos end_pos n next_fp_part s =
            match s with
            | (pos, TextElement [c]) :: rest when System.Char.IsDigit(c) ->
                let added_part = (int c) - (int '0')
                let added_part = (double added_part) * next_fp_part
                lex_float start_pos pos (n + added_part) (next_fp_part * 0.1) rest
            | _ -> Some((start_pos, end_pos), FloatToken n), s

        and lex_id start_pos end_pos cont s =
            match s with
            | (pos, TextElement chars) :: rest when
                 not (chars |> List.exists (fun c -> System.Char.IsWhiteSpace(c) || c.Equals('(') || c.Equals(')'))) ->
                 lex_id start_pos pos (cont << List.append chars) rest
            | _ ->
                match cont [] with
                | [ '#'; 't' ] -> Some((start_pos, end_pos), BoolToken true), s
                | [ '#'; 'f' ] -> Some((start_pos, end_pos), BoolToken false), s
                | ident -> Some((start_pos, end_pos), IdToken ident), s
        lex_init s

    let lex_step: LexerStep<Token> =
        let rec lex_init =
            function
            | [] -> None, []
            | '(' :: rest -> Some LParenToken, rest
            | ')' :: rest -> Some RParenToken, rest
            | c :: rest when System.Char.IsWhiteSpace(c) -> lex_init rest
            | c :: rest when System.Char.IsDigit(c) -> lex_int_or_float ((int c) - (int '0')) rest
            | c :: rest -> lex_id (fun xs -> c :: xs) rest

        and lex_int_or_float n s =
            match s with
            | c :: rest when System.Char.IsDigit(c) -> lex_int_or_float (n * 10 + (int c) - (int '0')) rest
            | '.' :: rest -> lex_float (double n) 0.1 rest
            | _ -> Some(IntToken n), s

        and lex_float n next_fp_part s =
            match s with
            | c :: rest when System.Char.IsDigit(c) ->
                let added_part = (int c) - (int '0')
                let added_part = (double added_part) * next_fp_part
                lex_float (n + added_part) (next_fp_part * 0.1) rest
            | _ -> Some(FloatToken n), s

        and lex_id cont s =
            match s with
            | c :: rest when not (System.Char.IsWhiteSpace(c) || c.Equals('(') || c.Equals(')')) ->
                lex_id (cont << fun xs -> c :: xs) rest
            | _ ->
                match cont [] with
                | [ '#'; 't' ] -> Some(BoolToken true), s
                | [ '#'; 'f' ] -> Some(BoolToken false), s
                | ident -> Some(IdToken ident), s

        makeParser lex_init
        
    let parse_doc (doc : Document) =
        let fail_parse span code message =
            let error_message = doc.GenErrorMessage span code $"SExpr parse error! {message}"
            printfn $"%s{error_message}"
            let s, e = span
            raise (SExprParseException(Plain(s, e, code, message)))

        let fail_parse_with_inner span code message inner =
            let error_message = doc.GenErrorMessage span code $"SExpr parse error! {message}"
            printfn $"%s{error_message}"
            let s, e = span
            raise (SExprParseException(Composite(s, e, code, message, inner)))
        
        let text_elements = doc.Enumerate
        let mutable pos_map = Dictionary(ReferenceEqualityComparer.Instance)
        let ret node start_pos end_pos =
            let (start_pos, _), (_, end_pos) = start_pos, end_pos
            pos_map.Add(node, (start_pos, end_pos))
            node
            
        let mutable last_pos = (Pos(0, 0), Pos(0, 0))    
        
        let rec parse' s =
            match lex_from_doc s with
            | Some(pos, LParenToken), rest ->
                try
                    last_pos <- pos
                    parse_list pos id rest
                with SExprParseException inner ->
                    fail_parse_with_inner pos 1003 "Failed to find matching ')'" inner
            | Some(pos, IdToken id), rest ->
                last_pos <- pos
                ret (SExprId id) pos pos, rest
            | Some(pos, IntToken i), rest ->
                last_pos <- pos
                ret (SExprInt i) pos pos, rest
            | Some(pos, FloatToken f), rest ->
                last_pos <- pos
                ret (SExprFloat f) pos pos, rest
            | Some(pos, BoolToken b), rest ->
                last_pos <- pos
                ret (SExprBool b) pos pos, rest
            | Some(pos, RParenToken), _ ->
                last_pos <- pos
                fail_parse pos 1000 "Expected Atom or '(', but got ')'"
            | None, _ ->
                let _, Pos(line, col) = last_pos
                last_pos <- (Pos(line, col+1), Pos(line, col+1))
                fail_parse last_pos 1001 "Expected Atom or '(', but got nothing"
        and parse_list start_pos cont s =
            match lex_from_doc s with
            | Some(pos, RParenToken), rest ->
                last_pos <- pos
                ret (SExprList(cont [])) start_pos pos, rest
            | _ ->
                let x, rest = parse' s
                parse_list start_pos (cont << (fun xs -> x :: xs)) rest

        match parse' (Seq.toList text_elements) with
        | s_expr, [] -> s_expr, pos_map
        | _, garbage when
            garbage
            |> List.exists (
                fun (_, TextElement(chars)) ->
                    not (chars |> List.exists (fun it -> it |> System.Char.IsWhiteSpace))) ->
            let start_pos, _ = garbage |> List.head
            let mutable end_pos = start_pos
            let mutable tl = garbage |> List.tail
            while not(tl |> List.isEmpty) do
                let p, _ = tl |> List.head
                end_pos <- p
                tl <- tl |> List.tail
            fail_parse (start_pos, end_pos) 1002 "Detected garbage at the end"
        | s_expr, _ -> s_expr, pos_map

    let parse s =
        let doc = Document.Make "test.sexpr" s
        let s_expr, _ = parse_doc doc
        s_expr
