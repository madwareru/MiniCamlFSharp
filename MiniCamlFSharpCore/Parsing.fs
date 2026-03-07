module mini_caml_fsharp_core.Parsing

open mini_caml_fsharp_core.SExpr
open mini_caml_fsharp_core.Type
open mini_caml_fsharp_core.Syntax

module Parsing =
    let private make_id id_chars = new string [| for c in id_chars -> c |]

    let private add_typ id_chars =
        let id = make_id id_chars
        id, Type.gen_empty ()

    let rec private parse_bindings =
        function
        | [ SExpr.SExprId(id, binding) ] -> [ add_typ binding ]
        | SExpr.SExprId(id, binding) :: rest -> add_typ binding :: parse_bindings rest
        | _ -> failwith "Failed to parse bindings in let tuple expression"

    let rec private parse_t =
        function
        | SExpr.SExprId(id, [ 'i' ]) -> Type.IntType
        | SExpr.SExprId(id, [ 'b' ]) -> Type.BoolType
        | SExpr.SExprId(id, [ 'f' ]) -> Type.FloatType
        | SExpr.SExprId(id, [ 'u' ]) -> Type.UnitType
        | SExpr.SExprId(id, [ '_' ]) -> Type.gen_empty ()
        | SExpr.SExprList(id, [ SExpr.SExprId(_, [ '['; ']' ]); t ]) -> Type.ArrayType <| parse_t t
        | SExpr.SExprList(id, SExpr.SExprId(_, [ ',' ]) :: ts) -> Type.TupleType(ts |> List.map parse_t)
        | SExpr.SExprList(id,
            [ SExpr.SExprId(_, [ 'f'; 'n' ])
              SExpr.SExprList(_, arg_types)
              SExpr.SExprId(_, [ '-'; '>' ]); ret_type ]) ->
            let arg_types = arg_types |> List.map parse_t
            let ret_type = ret_type |> parse_t
            Type.FunType(arg_types, ret_type)
        | _ -> failwith "failed to parse a type annotation"

    let private mk_reducer ctor f acc next = ctor (acc, f next)

    let private fail_form text xs =
        failwith
        <| Printf.sprintf $"'%s{text}' form with arity %d{xs |> List.length} is not supported"

    let rec private p_vararg form ctor exs =
        match exs with
        | x :: xs when not xs.IsEmpty -> xs |> List.fold (mk_reducer ctor p_expr) (p_expr x)
        | _ -> fail_form form exs

    and private p_bin form ctor exs =
        match exs with
        | [ lhs; rhs ] -> ctor (p_expr lhs, p_expr rhs)
        | _ -> fail_form form exs

    and private p_expr s_expr =
        match s_expr with
        | SExpr.SExprId(id, ident) -> Syntax.VarNode(make_id ident)
        | SExpr.SExprList(id, []) -> Syntax.UnitNode
        | SExpr.SExprBool(id, b) -> Syntax.BoolNode b
        | SExpr.SExprInt(id, i) -> Syntax.IntNode i
        | SExpr.SExprFloat(id, f) -> Syntax.FloatNode f
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'c'; 'l'; 'o'; 'n'; 'e'; '!' ]) :: exs) ->
            match exs with
            | [ e ] -> Syntax.CloneNode <| p_expr e
            | _ -> fail_form "clone!" exs
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'n'; 'o'; 't' ]) :: exs) ->
            match exs with
            | [ SExpr.SExprBool(_, b) ] -> Syntax.BoolNode <| not b
            | [ e ] -> Syntax.NotNode <| p_expr e
            | _ -> fail_form "not" exs
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '-' ]) :: exs) ->
            match exs with
            | [ SExpr.SExprInt(_, i) ] -> Syntax.IntNode -i
            | [ e ] -> Syntax.NegNode <| p_expr e
            | x :: xs when not xs.IsEmpty -> xs |> List.fold (mk_reducer Syntax.SubNode p_expr) (p_expr x)
            | _ -> fail_form "-" exs
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '-'; '.' ]) :: exs) ->
            match exs with
            | [ SExpr.SExprFloat(_, f) ] -> Syntax.FloatNode -f
            | [ e ] -> Syntax.FNegNode <| p_expr e
            | x :: xs when not xs.IsEmpty -> xs |> List.fold (mk_reducer Syntax.FSubNode p_expr) (p_expr x)
            | _ -> fail_form "-." exs
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '+' ]) :: exs) -> exs |> p_vararg "+" Syntax.AddNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '+'; '.' ]) :: exs) -> exs |> p_vararg "+." Syntax.FAddNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '*'; '.' ]) :: exs) -> exs |> p_vararg "*." Syntax.FMulNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '/'; '.' ]) :: exs) -> exs |> p_vararg "/." Syntax.FDivNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'o'; 'r'; '-'; 'e'; 'l'; 's'; 'e' ]) :: exs) ->
            exs
            |> p_vararg "or-else" (fun (l, r) -> Syntax.IfNode(l, Syntax.BoolNode true, r))
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'a'; 'n'; 'd'; '-'; 't'; 'h'; 'e'; 'n' ]) :: exs) ->
            exs
            |> p_vararg "and-then" (fun (l, r) -> Syntax.IfNode(Syntax.NotNode(l), Syntax.BoolNode false, r))
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '=' ]) :: exs) -> exs |> p_bin "=" Syntax.EqNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '<'; '>' ]) :: exs) ->
            exs |> p_bin "<>" (fun (lhs, rhs) -> Syntax.NotNode(Syntax.EqNode(lhs, rhs)))
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '<' ]) :: exs) ->
            exs |> p_bin "<" (fun (lhs, rhs) -> Syntax.NotNode(Syntax.LENode(rhs, lhs)))
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '>' ]) :: exs) ->
            exs |> p_bin ">" (fun (lhs, rhs) -> Syntax.NotNode(Syntax.LENode(lhs, rhs)))
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '<'; '=' ]) :: exs) -> exs |> p_bin "<=" Syntax.LENode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ '>'; '=' ]) :: exs) ->
            exs |> p_bin ">=" (fun (lhs, rhs) -> Syntax.LENode(rhs, lhs))
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'n'; 'e'; 'w'; '['; ']' ]) :: exs) -> exs |> p_bin "new[]" Syntax.ArrayNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'g'; 'e'; 't'; '['; ']' ]) :: exs) -> exs |> p_bin "get[]" Syntax.GetNode
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 's'; 'e'; 't'; '['; ']' ]) :: exs) ->
            match exs with
            | [ a; i; SExpr.SExprId(_, [ '<'; '-' ]); e ] -> Syntax.PutNode(p_expr a, p_expr i, p_expr e)
            | _ -> fail_form "set[]" exs
        | SExpr.SExprList(id, SExpr.SExprId(_, [ ',' ]) :: args) ->
            match args with
            | [] -> fail_form "," args
            | _ -> Syntax.TupleNode(args |> List.map p_expr)
        | SExpr.SExprList(id,
            [ SExpr.SExprId(_, [ 'i'; 'f' ])
              cond
              SExpr.SExprId(_, [ 't'; 'h'; 'e'; 'n' ])
              then_e
              SExpr.SExprId(_, [ 'e'; 'l'; 's'; 'e' ])
              else_e ]) -> Syntax.IfNode(p_expr cond, p_expr then_e, p_expr else_e)
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'i'; 'f' ]) :: _) -> failwith "incorrect 'if' form found"
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'l'; 'e'; 't' ]) :: exs) ->
            match exs with
            | [ SExpr.SExprId(_, binding); SExpr.SExprId(_, [ '=' ]); e; SExpr.SExprId(_, [ 'i'; 'n' ]); cont ] ->
                let binding = add_typ binding
                let e = p_expr e
                let cont = p_expr cont
                Syntax.LetNode(binding, e, cont)
            | [ SExpr.SExprId(_, binding)
                SExpr.SExprId(_, [ ':' ])
                annot
                SExpr.SExprId(_, [ '=' ])
                e
                SExpr.SExprId(_, [ 'i'; 'n' ])
                cont ] ->
                let binding = (make_id binding, parse_t annot)
                let e = p_expr e
                let cont = p_expr cont
                Syntax.LetNode(binding, e, cont)
            | [ SExpr.SExprList(_, [ SExpr.SExprId(_, [ ',' ]) ]); SExpr.SExprId(_, [ '=' ]); _; SExpr.SExprId(_, [ 'i'; 'n' ]); _ ] ->
                failwith "deconstruction of a tuple with 0 elements are not supported"
            | [ SExpr.SExprList(_, SExpr.SExprId(_, [ ',' ]) :: bindings)
                SExpr.SExprId(_, [ '=' ])
                e
                SExpr.SExprId(_, [ 'i'; 'n' ])
                cont ] ->
                let bindings = parse_bindings bindings
                let e = p_expr e
                let cont = p_expr cont
                Syntax.LetTuple(bindings, e, cont)
            | [ SExpr.SExprList(_, SExpr.SExprId(_, [ ',' ]) :: bindings)
                SExpr.SExprId(_, [ ':' ])
                SExpr.SExprList(_, SExpr.SExprId(_, [ ',' ]) :: binding_ts)
                SExpr.SExprId(_, [ '=' ])
                e
                SExpr.SExprId(_, [ 'i'; 'n' ])
                cont ] when bindings.Length = binding_ts.Length ->
                let bindings = parse_bindings bindings
                let binding_ts = binding_ts |> List.map parse_t
                let bindings = (bindings, binding_ts) ||> List.map2 (fun a t -> (fst a, t))
                let e = p_expr e
                let cont = p_expr cont
                Syntax.LetTuple(bindings, e, cont)
            | _ -> failwith "incorrect 'let' form found"
        | SExpr.SExprList(id, [
            SExpr.SExprId(_, [ 'l'; 'e'; 't'; '*' ])
            SExpr.SExprList(_, exs)
            SExpr.SExprId(_, [ 'i'; 'n' ])
            cont ]) ->
            let mutable res = p_expr cont
            for e in exs |> List.rev do
                match e with
                | SExpr.SExprList(_,
                    [
                        SExpr.SExprId(_, binding)
                        SExpr.SExprId(_, [ '=' ])
                        e
                    ]) ->
                        let binding = add_typ binding
                        let e = p_expr e
                        res <- Syntax.LetNode(binding, e, res)
                | SExpr.SExprList(_,
                    [
                        SExpr.SExprId(_, binding)
                        SExpr.SExprId(_, [ ':' ])
                        annot
                        SExpr.SExprId(_, [ '=' ])
                        e
                    ]) ->
                        let binding = (make_id binding, parse_t annot)
                        let e = p_expr e
                        res <- Syntax.LetNode(binding, e, res)
                | SExpr.SExprList(_,
                    [
                        SExpr.SExprList(_, SExpr.SExprId(_, [ ',' ]) :: bindings)
                        SExpr.SExprId(_, [ '=' ])
                        e
                    ]) ->
                        let bindings = parse_bindings bindings
                        let e = p_expr e
                        res <- Syntax.LetTuple(bindings, e, res)
                | SExpr.SExprList(_,
                    [
                        SExpr.SExprList(_, SExpr.SExprId(_, [ ',' ]) :: bindings)
                        SExpr.SExprId(_, [ ':' ])
                        SExpr.SExprList(_, SExpr.SExprId(_, [ ',' ]) :: binding_ts)
                        SExpr.SExprId(_, [ '=' ])
                        e
                    ]) ->
                        let bindings = parse_bindings bindings
                        let binding_ts = binding_ts |> List.map parse_t
                        let bindings = (bindings, binding_ts) ||> List.map2 (fun a t -> (fst a, t))
                        let e = p_expr e
                        res <- Syntax.LetTuple(bindings, e, res) 
                | _ -> failwith "incorrect 'let*' form found"
            res
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'l'; 'e'; 't'; '-'; 'r'; 'e'; 'c' ]) :: exs) ->
            match exs with
            | [ SExpr.SExprList(_, SExpr.SExprId(_, name) :: args)
                SExpr.SExprId(_, [ '=' ])
                body
                SExpr.SExprId(_, [ 'i'; 'n' ])
                cont ] ->
                match args with
                | [] -> failwith "let-rec with 0 args are not supported"
                | _ ->
                    let bindings = parse_bindings args
                    let binding_ts = bindings |> List.map snd

                    Syntax.LetRecNode(
                        { name = (make_id name, Type.FunType(binding_ts, Type.gen_empty ()))
                          args = bindings
                          body = p_expr body },
                        p_expr cont
                    )
            | [ SExpr.SExprList(_, SExpr.SExprId(_, name) :: args)
                SExpr.SExprId(_, [ ':' ])
                SExpr.SExprList(_, arg_types)
                SExpr.SExprId(_, [ '-'; '>' ])
                ret_type
                SExpr.SExprId(_, [ '=' ])
                body
                SExpr.SExprId(_, [ 'i'; 'n' ])
                cont ] when args.Length = arg_types.Length ->
                match args with
                | [] -> failwith "let-rec with 0 args are not supported"
                | _ ->
                    let args = parse_bindings args
                    let arg_types = arg_types |> List.map parse_t
                    let args = (args, arg_types) ||> List.map2 (fun a t -> (fst a, t))
                    let ret_type = ret_type |> parse_t
                    let name_id = make_id name
                    let f_type = Type.FunType(arg_types, ret_type)

                    Syntax.LetRecNode(
                        { name = (name_id, f_type)
                          args = args
                          body = p_expr body },
                        p_expr cont
                    )
            | _ -> failwith "incorrect 'let-rec' form found"
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'λ' ]) :: exs)
        | SExpr.SExprList(id, SExpr.SExprId(_, [ 'l'; 'a'; 'm' ]) :: exs) ->
            match exs with
            | [ SExpr.SExprList(_, args)
                SExpr.SExprId(_, [ '-'; '>' ])
                body ] ->
                match args with
                | [] -> failwith "let-rec with 0 args are not supported"
                | _ ->
                    let bindings = parse_bindings args
                    let binding_ts = bindings |> List.map snd
                    let t = Type.FunType(binding_ts, Type.gen_empty ())
                    
                    let call_self_name = "rec-call!"

                    Syntax.LetRecNode(
                        { name = (call_self_name, t)
                          args = bindings
                          body = p_expr body },
                        Syntax.VarNode call_self_name
                    )
            | _ -> failwith "incorrect 'lam' form found"
        | SExpr.SExprList(id, SExpr.SExprId(_, ';' :: _) :: es) ->
            let rec unwind =
                function
                | [ e ] -> p_expr e
                | e :: cont ->
                    let e = p_expr e
                    let id = "_"
                    let cont = unwind cont
                    Syntax.LetNode((id, Type.UnitType), e, cont)
                | _ -> failwith "sequence of 0 statements are not supported"

            unwind es
        | SExpr.SExprList(id, [ _ ]) -> failwith "apply with 0 args are not supported"
        | SExpr.SExprList(id, foo :: args) ->
            let foo = p_expr foo
            let args = args |> List.map p_expr
            Syntax.ApplyNode(foo, args)

    let f s_expr = p_expr s_expr
