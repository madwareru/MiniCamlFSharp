module mini_caml_fsharp_core.GenC

open mini_caml_fsharp_core.ResourceUtility
open mini_caml_fsharp_core.Id
open mini_caml_fsharp_core.Type
open mini_caml_fsharp_core.M
open mini_caml_fsharp_core.Cmm
open mini_caml_fsharp_core.GenShared

module GenC =
    let private bdwgc_bundle = ResourceUtility.read_resource_as_text "GenC.bdwgc_bundle.inc"
    let private std_prelude = ResourceUtility.read_resource_as_text "GenC.std_prelude.txt"
    let private std_epilogue = ResourceUtility.read_resource_as_text "GenC.std_epilogue.txt"

    let f (p: Cmm.program_t) =
        let mutable text =
            "#if (defined(__linux__) || defined(__GLIBC__) || defined(__GNU__)) && !defined(_GNU_SOURCE)\n#define _GNU_SOURCE 1\n#endif\n#if defined(_WIN32) && !defined(DONT_USE_USER32_DLL)\n#define DONT_USE_USER32_DLL\n#endif\n#define NO_EXECUTE_PERMISSION\n#define GC_ATTR_DEPRECATED\n"
            + bdwgc_bundle
            + "#undef GC_ATTR_DEPRECATED\n#if defined(__clang__)\n#pragma clang fp contract(off)\n#elif defined(__GNUC__)\n#pragma GCC optimize (\"fp-contract=off\")\n#elif defined(_MSC_VER)\n#pragma fp_contract(off)\n#endif\n"
            + std_prelude

        let ls, ids, id_ts, l_ts = GenShared.gen_c_compliant_idents p

        let rec print_block (env: (Id.t * Type.t) M) cont indentation (b: Cmm.block_t) =
            let find_label l =
                match ls.TryFind l, l_ts.TryFind l with
                | Some l', Some t -> l', t
                | _ -> l, Type.FunctionLabel

            let find_replacement_id id =
                match ids.TryFind id, id_ts.TryFind id with
                | Some id, Some t -> id, t
                | _ -> failwith $"could not find a replacement for id '%s{id}'"

            let find_id id =
                match env.TryFind id with
                | Some(id, t) -> id, t
                | _ ->
                    let l, t = find_label id
                    $"min_caml_make_f_ptr(%s{l})", t

            match b with
            | Cmm.Seq(Cmm.Assignment((id, _), expr), next_block) ->
                let id', t = find_replacement_id id
                let env' = env.Add id (id', t)

                match expr with
                | Cmm.BranchEq(a, b, then_block, else_block) ->
                    let a', a_t = find_id a
                    let b', _ = find_id b

                    let comparison_text =
                        match a_t with
                        | Type.UnitType -> "true"
                        | Type.IntType -> $"%s{a'}.i == %s{b'}.i"
                        | Type.FloatType -> $"%s{a'}.f == %s{b'}.f"
                        | Type.FunType _ -> $"%s{a'}.f_ptr == %s{b'}.f_ptr"
                        | _ -> $"min_caml_eq(%s{a'}, %s{b'})"

                    let cont' =
                        (fun (indent, s) -> text <- text + $"%s{indent}/*%s{id}*/ %s{id'} = %s{s};\n")

                    let indentation' = "    " + indentation
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'};\n"
                    text <- text + $"%s{indentation}if (%s{comparison_text}) {{\n"
                    (indentation', then_block) ||> print_block env cont'
                    text <- text + $"%s{indentation}}} else {{\n"
                    (indentation', else_block) ||> print_block env cont'
                    text <- text + $"%s{indentation}}}\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.BranchLE(a, b, then_block, else_block) ->
                    let a', a_t = find_id a
                    let b', _ = find_id b

                    let comparison_text =
                        match a_t with
                        | Type.UnitType -> "true"
                        | Type.IntType -> $"%s{a'}.i <= %s{b'}.i"
                        | Type.FloatType -> $"%s{a'}.f <= %s{b'}.f"
                        | Type.FunType _ -> $"%s{a'}.f_ptr == %s{b'}.f_ptr"
                        | _ -> $"min_caml_less_eq(%s{a'}, %s{b'})"

                    let cont' =
                        (fun (indent, s) -> text <- text + $"%s{indent}/*%s{id}*/ %s{id'} = %s{s};\n")

                    let indentation' = "    " + indentation
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'};\n"
                    text <- text + $"%s{indentation}if (%s{comparison_text}) {{\n"
                    (indentation', then_block) ||> print_block env cont'
                    text <- text + $"%s{indentation}}} else {{\n"
                    (indentation', else_block) ||> print_block env cont'
                    text <- text + $"%s{indentation}}}\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Atom(Cmm.Unit) ->
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_unit();\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Atom(Cmm.Int i) ->
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_int({i});\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Atom(Cmm.Float f) ->
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_float(%f{f});\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Atom(Cmm.FunctionPointer(Id.L l)) ->
                    let l', _ = find_label l
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_f_ptr(%s{l'});\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Var v ->
                    let v', _ = find_id v
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = %s{v'};\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Neg v ->
                    let v', _ = find_id v

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_int(-%s{v'}.i);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Add(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_int(%s{a'}.i + %s{b'}.i);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.Sub(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_int(%s{a'}.i - %s{b'}.i);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.FNeg v ->
                    let v', _ = find_id v

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_float(-%s{v'}.f);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.FAdd(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_float(%s{a'}.f + %s{b'}.f);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.FSub(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_float(%s{a'}.f - %s{b'}.f);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.FMul(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_float(%s{a'}.f * %s{b'}.f);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.FDiv(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b

                    text <-
                        text
                        + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_float(%s{a'}.f / %s{b'}.f);\n"

                    (indentation, next_block) ||> print_block env' cont
                | Cmm.MemoryGet(mem, ix) ->
                    let mem', _ = find_id mem
                    let ix', _ = find_id ix
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = %s{mem'}.m.v[%s{ix'}.i];\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.MemoryPut(mem, ix, v) ->
                    let mem', _ = find_id mem
                    let ix', _ = find_id ix
                    let v', _ = find_id v
                    text <- text + $"%s{indentation}%s{mem'}.m.v[%s{ix'}.i] = %s{v'};\n"
                    text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = min_caml_make_unit();\n"
                    (indentation, next_block) ||> print_block env' cont
                | Cmm.ApplyDirect(Id.L l, vs) ->
                    let vs' = vs |> List.map find_id |> List.map fst
                    let l', _ = find_label l

                    match vs' with
                    | [] -> failwith "can't compile, functions with arity 0 not supported"
                    | x :: xs ->
                        let mutable arg_list_str = x

                        for x_next in xs do
                            arg_list_str <- $"%s{arg_list_str}, %s{x_next}"

                        text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = %s{l'}(%s{arg_list_str});\n"
                        (indentation, next_block) ||> print_block env' cont
                | Cmm.ApplyClosure(f_id, vs) ->
                    let f_id', _ = find_id f_id
                    let vs' = vs |> List.map find_id |> List.map fst

                    match vs' with
                    | [] -> failwith "can't compile, functions with arity 0 not supported"
                    | x :: xs ->
                        let mutable fn_type_str = "v_t (*)(v_t"

                        for _ in 1 .. vs.Length do
                            fn_type_str <- $"{fn_type_str}, v_t"

                        fn_type_str <- $"{fn_type_str})"
                        let mutable arg_list_str = $"%s{f_id'}, %s{x}"

                        for x_next in xs do
                            arg_list_str <- $"%s{arg_list_str}, %s{x_next}"

                        text <- text + $"%s{indentation}v_t /*%s{id}*/ %s{id'} = "
                        text <- text + $"((%s{fn_type_str})%s{f_id'}.m.v[0].f_ptr)(%s{arg_list_str});\n"
                        (indentation, next_block) ||> print_block env' cont

            | Cmm.Return e ->
                match e with
                | Cmm.BranchEq(a, b, then_block, else_block) ->
                    let a', a_t = find_id a
                    let b', _ = find_id b

                    let comparison_text =
                        match a_t with
                        | Type.UnitType -> "true"
                        | Type.IntType -> $"%s{a'}.i == %s{b'}.i"
                        | Type.FloatType -> $"%s{a'}.f == %s{b'}.f"
                        | Type.FunType _ -> $"%s{a'}.f_ptr == %s{b'}.f_ptr"
                        | _ -> $"min_caml_eq(%s{a'}, %s{b'})"

                    let indentation' = "    " + indentation
                    text <- text + $"%s{indentation}if (%s{comparison_text}) {{\n"
                    (indentation', then_block) ||> print_block env cont
                    text <- text + $"%s{indentation}}} else {{\n"
                    (indentation', else_block) ||> print_block env cont
                    text <- text + $"%s{indentation}}}\n"
                | Cmm.BranchLE(a, b, then_block, else_block) ->
                    let a', a_t = find_id a
                    let b', _ = find_id b

                    let comparison_text =
                        match a_t with
                        | Type.UnitType -> "true"
                        | Type.IntType -> $"%s{a'}.i <= %s{b'}.i"
                        | Type.FloatType -> $"%s{a'}.f <= %s{b'}.f"
                        | Type.FunType _ -> $"%s{a'}.f_ptr == %s{b'}.f_ptr"
                        | _ -> $"min_caml_less_eq(%s{a'}, %s{b'})"

                    let indentation' = "    " + indentation
                    text <- text + $"%s{indentation}if (%s{comparison_text}) {{\n"
                    (indentation', then_block) ||> print_block env cont
                    text <- text + $"%s{indentation}}} else {{\n"
                    (indentation', else_block) ||> print_block env cont
                    text <- text + $"%s{indentation}}}\n"
                | Cmm.Atom(Cmm.Unit) -> cont (indentation, "min_caml_make_unit()")
                | Cmm.Atom(Cmm.Int i) -> cont (indentation, $"min_caml_make_int({i})")
                | Cmm.Atom(Cmm.Float f) -> cont (indentation, $"min_caml_make_float(%f{f})")
                | Cmm.Atom(Cmm.FunctionPointer(Id.L l)) ->
                    let l', _ = find_label l
                    cont (indentation, $"min_caml_make_f_ptr(%s{l'})")
                | Cmm.Var v ->
                    let v', _ = find_id v
                    cont (indentation, v')
                | Cmm.Neg v ->
                    let v', _ = find_id v
                    cont (indentation, $"min_caml_make_int(-%s{v'}.i)")
                | Cmm.Add(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b
                    cont (indentation, $"min_caml_make_int(%s{a'}.i + %s{b'}.i)")
                | Cmm.Sub(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b
                    cont (indentation, $"min_caml_make_int(%s{a'}.i - %s{b'}.i)")
                | Cmm.FNeg v ->
                    let v', _ = find_id v
                    cont (indentation, $"min_caml_make_float(-%s{v'}.f)")
                | Cmm.FAdd(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b
                    cont (indentation, $"min_caml_make_float(%s{a'}.f + %s{b'}.f)")
                | Cmm.FSub(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b
                    cont (indentation, $"min_caml_make_float(%s{a'}.f - %s{b'}.f)")
                | Cmm.FMul(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b
                    cont (indentation, $"min_caml_make_float(%s{a'}.f * %s{b'}.f)")
                | Cmm.FDiv(a, b) ->
                    let a', _ = find_id a
                    let b', _ = find_id b
                    cont (indentation, $"min_caml_make_float(%s{a'}.f / %s{b'}.f)")
                | Cmm.MemoryGet(mem, ix) ->
                    let mem', _ = find_id mem
                    let ix', _ = find_id ix
                    cont (indentation, $"%s{mem'}.m.v[%s{ix'}.i]")
                | Cmm.MemoryPut(mem, ix, v) ->
                    let mem', _ = find_id mem
                    let ix', _ = find_id ix
                    let v', _ = find_id v
                    text <- text + $"%s{indentation}%s{mem'}.m.v[%s{ix'}.i] = %s{v'};\n"
                    cont (indentation, "min_caml_make_unit()")
                | Cmm.ApplyDirect(Id.L l, vs) ->
                    let vs' = vs |> List.map find_id |> List.map fst
                    let l', _ = find_label l

                    match vs' with
                    | [] -> failwith "can't compile, functions with arity 0 not supported"
                    | x :: xs ->
                        let mutable arg_list_str = x

                        for x_next in xs do
                            arg_list_str <- $"%s{arg_list_str}, %s{x_next}"

                        cont (indentation, $"%s{l'}(%s{arg_list_str})")
                | Cmm.ApplyClosure(f_id, vs) ->
                    let f_id', _ = find_id f_id
                    let vs' = vs |> List.map find_id |> List.map fst

                    match vs' with
                    | [] -> failwith "can't compile, functions with arity 0 not supported"
                    | x :: xs ->
                        let mutable fn_type_str = "v_t (*)(v_t"

                        for _ in 1 .. vs.Length do
                            fn_type_str <- $"{fn_type_str}, v_t"

                        fn_type_str <- $"{fn_type_str})"
                        let mutable arg_list_str = $"%s{f_id'}, %s{x}"

                        for x_next in xs do
                            arg_list_str <- $"%s{arg_list_str}, %s{x_next}"

                        cont (indentation, $"((%s{fn_type_str})%s{f_id'}.m.v[0].f_ptr)(%s{arg_list_str})")

        let print_fn_general fdecl (fn: Cmm.fn_t) =
            let find_id id =
                match ids.TryFind id with
                | Some id -> id
                | _ -> failwith $"could not find a replacement for id '%s{id}'"

            let Id.L l, _ = fn.name

            let l' =
                match ls.TryFind l with
                | Some l' -> l'
                | _ -> l

            let mutable env = M.Empty()
            let vs, ts = fn.args |> List.unzip
            let vs' = vs |> List.map find_id

            match (vs, vs', ts) |||> List.zip3 with
            | [] -> failwith "can't compile, functions with arity 0 not supported"
            | (x_orig, x, t) :: xs ->
                env <- env.Add x_orig (x, t)
                let mutable arg_list_str = $"v_t /*%s{x_orig}*/ {x}"

                for x_orig_next, x_next, t_next in xs do
                    env <- env.Add x_orig_next (x_next, t_next)
                    arg_list_str <- $"%s{arg_list_str}, v_t /*%s{x_orig_next}*/ %s{x_next}"

                if fdecl then
                    text <- text + $"v_t /*%s{l}*/ %s{l'}(%s{arg_list_str});\n"
                else
                    text <- text + $"v_t /*%s{l}*/ %s{l'}(%s{arg_list_str}) {{\n"
                    let cont = (fun (indent, s) -> text <- text + $"%s{indent}return %s{s};\n")
                    ("    ", fn.body) ||> print_block env cont
                    text <- text + "}\n"

        let print_fn = print_fn_general false
        let print_fn_forward_decl = print_fn_general true

        for fn in p.top_level_functions do
            fn |> print_fn_forward_decl

        for fn in p.top_level_functions do
            fn |> print_fn

        text <- text + "static v_t min_caml_entry_point(void) {\n"
        let cont = (fun (indent, s) -> text <- text + $"%s{indent}return %s{s};\n")
        ("    ", p.entry) ||> print_block (M.Empty()) cont
        text <- text + "}\n"

        text <- text + std_epilogue

        text

