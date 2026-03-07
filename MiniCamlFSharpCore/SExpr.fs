module mini_caml_fsharp_core.SExpr

open Microsoft.FSharp.Core
open mini_caml_fsharp_core.ParserCombinators
open mini_caml_fsharp_core.Document

module SExpr =
    type SExpr =
        | SExprInt of int64 * int64
        | SExprBool of int64 * bool
        | SExprFloat of int64 * double
        | SExprId of int64 * char list
        | SExprList of int64 * SExpr list
    
    /// Используется в тестах 
    type SExprLight =
        | SExprLightInt of int64
        | SExprLightBool of bool
        | SExprLightFloat of double
        | SExprLightId of char list
        | SExprLightList of SExprLight list
        
    let rec drop_id =
        function
        | SExprInt(_, i) -> SExprLightInt i
        | SExprFloat(_, f) -> SExprLightFloat f
        | SExprBool(_, b) -> SExprLightBool b
        | SExprId(_, ident) -> SExprLightId ident
        | SExprList(_, l) -> SExprLightList (l |> List.map drop_id)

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
            | (pos, TextElement [c]) :: rest when not (System.Char.IsWhiteSpace(c) || c.Equals('(') || c.Equals(')')) ->
                lex_id start_pos pos (cont << fun xs -> c :: xs) rest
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
        
    let mutable id_counter = 0
        
    let parse_doc (doc : Document) =
        let text_elements = doc |> Document.enumerate
        let mutable pos_map = Map.empty
        let ret node start_pos end_pos =
            let (start_pos, _), (_, end_pos) = start_pos, end_pos
            match node with
            | SExprBool(id, _)
            | SExprInt(id, _)
            | SExprFloat(id, _)
            | SExprId(id, _)
            | SExprList(id, _) ->
                pos_map <- pos_map.Add(id, (start_pos, end_pos))
            node
        
        let rec parse' s =
            match lex_from_doc s with
            | Some(pos, LParenToken), rest -> parse_list pos id rest
            | Some(pos, IdToken id), rest ->
                id_counter <- id_counter + 1
                ret (SExprId (id_counter, id)) pos pos, rest
            | Some(pos, IntToken i), rest ->
                id_counter <- id_counter + 1
                ret (SExprInt (id_counter, i)) pos pos, rest
            | Some(pos, FloatToken f), rest ->
                id_counter <- id_counter + 1
                ret (SExprFloat (id_counter, f)) pos pos, rest
            | Some(pos, BoolToken b), rest ->
                id_counter <- id_counter + 1
                ret (SExprBool (id_counter, b)) pos pos, rest
            | Some(pos, RParenToken), _ -> failwith "ill formed data! Expected Atom or LParen, but got RParen"
            | None, _ -> failwith "ill formed data! Expected Atom or LParen, but got nothing"

        and parse_list start_pos cont s =
            match lex_from_doc s with
            | Some(pos, RParenToken), rest ->
                id_counter <- id_counter + 1
                ret (SExprList(id_counter, cont [])) start_pos pos, rest
            | _ ->
                let x, rest = parse' s
                parse_list start_pos (cont << (fun xs -> x :: xs)) rest

        match parse' (Seq.toList text_elements) with
        | _, garbage when
            garbage
            |> List.exists (
                fun (_, TextElement(chars)) ->
                    not (chars |> List.exists (fun it -> it |> System.Char.IsWhiteSpace))) ->
            failwithf $"ill formed data! detected garbage at the end: %A{garbage}"
        | s_expr, _ -> s_expr, pos_map

    let parse s =
        let doc = Document.make "test.sexpr" s
        printfn $"%A{(doc |> Document.enumerate) |> Seq.toArray}"
        
        let s_expr, _ = parse_doc doc
        s_expr
