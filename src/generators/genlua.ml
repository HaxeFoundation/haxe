(*
 * Copyright (C)2005-2013 Haxe Foundation
 *
 * Permission is hereby granted, free of charge, to any person obtaining a
 * copy of this software and associated documentation files (the "Software"),
 * to deal in the Software without restriction, including without limitation
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,
 * and/or sell copies of the Software, and to permit persons to whom the
 * Software is furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in
 * all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
 * DEALINGS IN THE SOFTWARE.
 *)

open Extlib_leftovers
open Ast
open Type
open Gctx
open ExtList
open Error
open JsSourcemap

type pos = Globals.pos

(* Loop-related context that gets reset when entering a function scope *)
type loop_context = {
    in_loop : bool;
    in_loop_try : bool;
    break_depth : int;
    handle_continue : bool;
    use_goto_continue : bool;
}

let default_loop_context = {
    in_loop = false;
    in_loop_try = false;
    break_depth = 0;
    handle_continue = false;
    use_goto_continue = false;
}

type ctx = {
    com : Gctx.t;
    buf : Buffer.t;
    packages : (string list,unit) Hashtbl.t;
    smap : sourcemap option;
    mutable current : tclass;
    mutable statics : (tclass * tclass_field * texpr) list;
    mutable inits : texpr list;
    mutable tabs : string;
    mutable in_value : tvar option;
    mutable loop_ctx : loop_context;
    mutable iife_assign : bool;
    mutable id_counter : int;
    mutable type_accessor : module_type -> string;
    mutable separator : bool;
    mutable lua_jit : bool;
    mutable lua_vanilla : bool;
    mutable lua_ver : float;
    mutable declared_locals : (string, unit) Hashtbl.t;
    mutable in_pcall : bool;
    mutable needs_sep : bool;
}

type object_store = {
    os_name : string;
    mutable os_fields : object_store list;
}

let replace_float_separators s =  Texpr.replace_separators s ""

let flat_path (p,s) =
    (* Replace _ with __ in paths to prevent name collisions. *)
    let escape str = String.concat "_" (ExtString.String.nsplit str "_") in

    match p with
    | [] -> escape s
    | _ -> "__" ^ String.concat "_" (List.map escape p) ^ "_" ^ (escape s)

let get_exposed ctx path meta = try
        let (_, args, pos) = Meta.get Meta.Expose meta in
        (match args with
         | [ EConst (String(s,_)), _ ] -> [s]
         | [] -> [path]
         | _ -> raise_typing_error "Invalid @:expose parameters" pos)
    with Not_found -> []

let dot_path = Globals.s_type_path

let s_path ctx path =
    let fp = flat_path path in
    match fst path with
    | [] -> fp
    | _ -> "_hx_c." ^ fp

(* Lua requires decimal encoding for characters, rather than the hex *)
(* provided by StringHelper.s_escape *)
let s_escape_lua ?(dec=true) s =
    let b = Buffer.create (String.length s) in
    for i = 0 to (String.length s) - 1 do
        match s.[i] with
        | '\n' -> Buffer.add_string b "\\n"
        | '\t' -> Buffer.add_string b "\\t"
        | '\r' -> Buffer.add_string b "\\r"
        | '"' -> Buffer.add_string b "\\\""
        | '\\' -> Buffer.add_string b "\\\\"
        | c when int_of_char c < 32 && dec ->
            Buffer.add_string b (Printf.sprintf "\\%.3d" (int_of_char c))
        | c -> Buffer.add_char b c
    done;
    Buffer.contents b

(* Lua reserved keywords - used for both field quoting (obj["end"]) and identifier escaping (_end) *)
let kwds =
    let h = Hashtbl.create 0 in
    List.iter (fun s -> Hashtbl.add h s ()) [
        "_G"; ""; "and"; "break"; "do"; "else"; "elseif";
        "end"; "false"; "for"; "function"; "if";
        "in"; "local"; "nil"; "not"; "or"; "repeat";
        "return"; "then"; "true"; "until"; "while";
        "goto"; "self";
    ];
    h

let valid_lua_ident s =
    try
        for i = 0 to String.length s - 1 do
            match String.unsafe_get s i with
            | 'a'..'z' | 'A'..'Z' | '_' -> ()
            | '0'..'9' when i > 0 -> ()
            | _ -> raise Exit
        done;
        true
    with Exit ->
        false

let field s = if Hashtbl.mem kwds s || not (valid_lua_ident s) then "[\"" ^ s ^ "\"]" else "." ^ s
let ident s = if Hashtbl.mem kwds s then "_" ^ s else s

let anon_field s = if Hashtbl.mem kwds s || not (valid_lua_ident s) then "['" ^ (s_escape_lua s) ^ "']" else s
let static_field c s =
    match s with
    | "length" | "name" when not (has_class_flag c CExtern) || Meta.has Meta.HxGen c.cl_meta-> "._hx" ^ s
    | s -> field s

let has_feature ctx = Gctx.has_feature ctx.com
let add_feature ctx = Gctx.add_feature ctx.com

let boot_class = TClassDecl { null_class with cl_path = ["lua"],"Boot" }

let temp ctx =
    ctx.id_counter <- ctx.id_counter + 1;
    "_hx_" ^ string_of_int (ctx.id_counter)

let is_ident_char c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
    (c >= '0' && c <= '9') || c = '_'

let check_sep ctx s =
    if ctx.needs_sep && String.length s > 0 then
        let insert_sep () =
            ctx.needs_sep <- false;
            handle_newlines ctx.smap ";";
            Buffer.add_string ctx.buf ";"
        in
        match s.[0] with
        | '(' ->
            insert_sep ()
        | '\n' | '\t' | '\r' -> ()
        | c when is_ident_char c ->
            (* Prevent token merging: end followed by EReg would parse as endEReg *)
            let buf_len = Buffer.length ctx.buf in
            if buf_len > 0 && is_ident_char (Buffer.nth ctx.buf (buf_len - 1)) then
                insert_sep ()
            else
                ctx.needs_sep <- false
        | _ -> ctx.needs_sep <- false

let spr ctx s =
    ctx.separator <- false;
    check_sep ctx s;
    handle_newlines ctx.smap s;
    Buffer.add_string ctx.buf s

let print ctx =
    ctx.separator <- false;
    Printf.kprintf (fun s -> begin
        check_sep ctx s;
        handle_newlines ctx.smap s;
        Buffer.add_string ctx.buf s
    end)

let newline ctx = print ctx "\n%s" ctx.tabs

(* print with newline *)
let println ctx =
    ctx.separator <- false;
    Printf.kprintf (fun s -> begin
            check_sep ctx s;
            Buffer.add_string ctx.buf s;
            newline ctx
        end)

let unsupported p = raise_typing_error "This expression cannot be compiled to Lua" p

let semicolon ctx =
    ctx.needs_sep <- true

let rec concat ctx s f = function
    | [] -> ()
    | [x] -> f x
    | x :: l ->
        f x;
        spr ctx s;
        concat ctx s f l

(* create a __lua__ call *)
let mk_lua_code com code args t pos =
    let lua_local = mk (TIdent "__lua__") t_dynamic pos in
    let code_const = Texpr.Builder.make_string com code pos in
    mk (TCall (lua_local, code_const :: args)) t pos

let inject_rest_args ctx args e =
    match List.rev args with
    | (v,_) :: _ when ExtType.is_rest (follow v.v_type) ->
        let rest = mk (TLocal v) v.v_type v.v_pos in
        let init_rest = mk_lua_code ctx.com.basic "local {0} = {...}" [rest] ctx.com.basic.tvoid v.v_pos in
        (match e.eexpr with
        | TBlock el ->
            { e with eexpr = TBlock (init_rest :: el) }
        | _ ->
            { e with eexpr = TBlock [init_rest; e] }
        )
    | _ -> e

let fun_block ctx f p =
    let fn_body = inject_rest_args ctx f.tf_args f.tf_expr in
    List.fold_right (fun (a,c) e ->
        match c with
        | None | Some {eexpr = TConst TNull} -> e
        | Some c -> Type.concat (Texpr.set_default ctx.com.basic a c p) e
    ) f.tf_args fn_body

let open_block ctx =
    let oldt = ctx.tabs in
    let old_declared_locals = ctx.declared_locals in
    ctx.tabs <- "  " ^ ctx.tabs;
    ctx.declared_locals <- Hashtbl.create 0;
    (fun() ->
        ctx.tabs <- oldt;
        ctx.declared_locals <- old_declared_locals)

let this _ctx = "self"

let is_dot_access e cf =
    match follow(e.etype), cf with
    | TInst (c, _), FInstance(_, _, icf) -> (match icf.cf_kind with
        | Var _ ->
            true
        | Method _ when Meta.has Meta.LuaDotMethod c.cl_meta ->
            true
        | Method _ when Meta.has Meta.LuaDotMethod icf.cf_meta ->
            true
        | Method _ ->
            false)
    | _ ->
        false

(* Return index of first element in the list for which `f` returns true.
   Polyfill for List.find_index (added in OCaml 5.1). *)
let index_of f l =
    let rec find lst idx =
        match lst with
        | [] -> raise Not_found
        | el :: rest ->
            if f el then
                idx
            else
                find rest (idx + 1)
    in
    find l 0

(* create a multi-return boxing call for given expr *)
let mk_mr_box ctx e =
    let s_fields =
        match follow e.etype with
        | TInst (c,_) ->
            String.concat ", " (List.map (fun f -> "\"" ^ f.cf_name ^ "\"") c.cl_ordered_fields)
        | _ -> Globals.die "" __LOC__
    in
    add_feature ctx "use._hx_box_mr";
    add_feature ctx "use._hx_table";
    let code = Printf.sprintf "_hx_box_mr(_hx_table.pack({0}), {%s})" s_fields in
    mk_lua_code ctx.com.basic code [e] e.etype e.epos

(* create a multi-return select call for given expr and field name *)
let mk_mr_select com e ecall name =
    let i =
        match follow ecall.etype with
        | TInst (c,_) ->
            index_of (fun f -> f.cf_name = name) c.cl_ordered_fields
        | _ ->
            Globals.die "" __LOC__
    in
    if i == 0 then
        mk_lua_code com "({0})" [ecall] e.etype e.epos
    else
        let code = Printf.sprintf "_G.select(%i, {0})" (i + 1) in
        mk_lua_code com code [ecall] e.etype e.epos

(* from genphp *)
let rec is_string_type t =
    match follow t with
    | TInst ({cl_kind = KTypeParameter ttp}, _) -> List.exists is_string_type (get_constraints ttp)
    | TInst ({cl_path = ([], "String")}, _) -> true
    | TAnon a ->
        (match !(a.a_status) with
         | ClassStatics ({cl_path = ([], "String")}) -> true
         | _ -> false)
    | TAbstract (a,pl) -> is_string_type (Abstract.get_underlying_type a pl)
    | _ -> false

let is_string_expr e = is_string_type e.etype
(* /from genphp *)

let is_dynamic t = match follow t with
    | TMono _ | TDynamic _
    | TInst({ cl_kind = KTypeParameter _ }, _) -> true
    | TAnon anon ->
        (match !(anon.a_status) with
         | EnumStatics _ | ClassStatics _ -> false
         | _ -> true
        )
    | _ -> false

let is_dynamic_expr e = is_dynamic e.etype

let is_structural_type t =
    match follow t with
    | TDynamic _ -> true
    | TAnon a -> true
    | TType ({t_type = TAnon _},_) -> true
    | _ -> false

let rec is_int_type ctx t =
    match follow t with
    | TInst ({cl_path = ([], "Int")}, _) -> true
    | TAnon a ->
        (match !(a.a_status) with
         | ClassStatics ({cl_path = ([], "Int")}) -> true
         | _ -> false)
    | TAbstract ({a_path = ([],"Float")}, pl) -> false
    | TAbstract ({a_path = ([],"Int")}, pl) -> true
    | TAbstract (a,pl) -> is_int_type ctx (Abstract.get_underlying_type a pl)
    | _ -> false

let rec extract_expr e = match e.eexpr with
    | TParenthesis e
    | TMeta (_,e)
    | TCast(e,_) -> extract_expr e
    | _ -> e

let gen_constant ctx p = function
    | TInt i -> print ctx "%ld" i
    | TFloat s -> spr ctx (replace_float_separators s)
    | TString s -> begin
            add_feature ctx "use.string";
            print ctx "\"%s\"" (s_escape_lua s)
        end
    | TBool b -> spr ctx (if b then "true" else "false")
    | TNull -> spr ctx "nil"
    | TThis -> spr ctx (this ctx)
    | TSuper -> Globals.die "" __LOC__

(* Whether gen_value wraps e in a function made and called on the spot: Lua has no
   conditional expression and no block expression. *)
let rec needs_value_closure e = match e.eexpr with
    | TIf (_,_,Some _) | TSwitch _ | TTry _ | TBlock (_ :: _ :: _) -> true
    | TBlock [e1] | TMeta (_,e1) | TParenthesis e1 | TCast (e1,None) -> needs_value_closure e1
    | _ -> false

(* e as a statement whose branches end in f applied to their value, for a statement
   that only does something with that value (return it, assign it to a local). *)
let rec push_into_branches f e = match e.eexpr with
    | TIf (cond,e1,Some e2) ->
        { e with eexpr = TIf (cond, push_into_branches f e1, Some (push_into_branches f e2)) }
    | TSwitch switch ->
        let push_case case = { case with case_expr = push_into_branches f case.case_expr } in
        { e with eexpr = TSwitch { switch with
            switch_cases = List.map push_case switch.switch_cases;
            switch_default = Option.map (push_into_branches f) switch.switch_default
        } }
    | TTry (e1,catches) ->
        { e with eexpr = TTry (push_into_branches f e1, List.map (fun (v,e) -> v, push_into_branches f e) catches) }
    | TBlock (_ :: _ as el) ->
        (match List.rev el with
         | last :: rest -> { e with eexpr = TBlock (List.rev (push_into_branches f last :: rest)) }
         | [] -> Globals.die "" __LOC__)
    | TMeta (_,e1) | TParenthesis e1 | TCast (e1,None) ->
        push_into_branches f e1
    | TReturn _ | TThrow _ | TBreak | TContinue ->
        e
    | _ ->
        f e

(* Whether e declares a local that is called name in Lua (or reads one, with ~reads):
   then name, declared or assigned in e's branches, isn't the same variable everywhere in e. *)
let mentions_name ~reads name e =
    let check v = if ident v.v_name = name then raise Exit in
    let rec loop e =
        (match e.eexpr with
         | TLocal v when reads -> check v
         | TVar (v,_) -> check v
         | TTry (_,catches) -> List.iter (fun (v,_) -> check v) catches
         | TFunction f -> List.iter (fun (v,_) -> check v) f.tf_args
         | _ -> ());
        Type.iter loop e
    in
    try loop e; false with Exit -> true



let rec is_function_type t =
    match follow(t) with
    | TFun _ -> true
    | TAbstract({a_path=["haxe"],"Function" },_) -> true
    | _ -> false

(* Functions are called with dot syntax, except those in anon fields and in methods: these
   are called with colon syntax and take the object first ("method form"). gen_value converts
   what it reads from an anon field, so any other value is in the form for dot syntax. *)
and is_method_form_read e = match e.eexpr with
    | TField ({ eexpr = TLocal v }, _) when Meta.has Meta.MultiReturn v.v_meta -> false
    | TField (x, FAnon cf) ->
        (is_function_type e.etype || is_function_type cf.cf_type)
        && not (Meta.has Meta.SelfCall cf.cf_meta)
        && not (is_possible_string_field x cf.cf_name)
    | TField (x, (FInstance (_,_,{ cf_kind = Method MethDynamic }) as fa)) ->
        not (is_dot_access x fa)
    | _ -> false

(* e without the conversion to dot syntax *)
and gen_unconverted ctx e =
    let e' = Texpr.skip e in
    if is_method_form_read e' then gen_expr ctx e' else gen_value ctx e

(* e as a function in method form. The form of a Dynamic value is unknown, so it's left alone. *)
and gen_method_form ctx e = match (Texpr.skip e).eexpr with
    | TConst TNull | TField (_, FDynamic _) ->
        gen_value ctx e
    | _ when is_method_form_read (Texpr.skip e) ->
        gen_unconverted ctx e
    | _ ->
        add_feature ctx "use._hx_funcToField";
        spr ctx "_hx_funcToField(";
        gen_value ctx e;
        spr ctx ")"

and gen_assign_target ctx e = match e.eexpr with
    | TField (x, ef) when is_possible_string_field x (field_name ef) ->
        (* Assignment target can never be a string, so skip _hx_wrap_if_string_field *)
        gen_value ctx x;
        spr ctx (field (field_name ef))
    | _ ->
        gen_unconverted ctx e

and gen_argument ?(reflect=false) ctx e = begin
    match e.eexpr with
    | TField (x, ((FInstance (_, _, f) | FAnon(f) | FClosure(_,f)) as i)) when ((is_function_type e.etype) && (not(is_dot_access x i))) ->
            (
            if reflect then (
              add_feature ctx "use._hx_funcToField";
              spr ctx "_hx_funcToField(";
            );

            add_feature ctx "use._hx_bind";
            print ctx "_hx_bind(";
            gen_value ctx x;
            print ctx ",";
            gen_value ctx x;
            print ctx "%s)" (if Meta.has Meta.SelfCall f.cf_meta then "" else (field f.cf_name));

            if reflect then
                print ctx ")";
            );
    | _ ->
        gen_value ctx e;
end

and gen_paren_arguments ctx el = begin
    spr ctx "(";
    concat ctx ", " (gen_argument ctx) el;
    spr ctx ")";
end

and gen_call ctx e el =
    ctx.iife_assign <- true;
    (match e.eexpr , el with
     | TConst TSuper , params ->
         (match ctx.current.cl_super with
          | None -> raise_typing_error "Missing api.setCurrentClass" e.epos
          | Some (c,_) ->
              print ctx "%s.super(%s" (ctx.type_accessor (TClassDecl c)) (this ctx);
              List.iter (fun p -> print ctx ","; gen_argument ctx p) params;
              spr ctx ")";
         );
     | TField ({ eexpr = TConst TSuper },f) , params ->
         (match ctx.current.cl_super with
          | None -> raise_typing_error "Missing api.setCurrentClass" e.epos
          | Some (c,_) ->
              let name = field_name f in
              print ctx "%s.prototype%s(%s" (ctx.type_accessor (TClassDecl c)) (field name) (this ctx);
              List.iter (fun p -> print ctx ","; gen_argument ctx p) params;
              spr ctx ")";
         );
     | TField (_, FStatic( { cl_path = ([],"Reflect") }, { cf_name = "callMethod" })), (obj :: fld :: args :: rest) ->
         gen_expr ctx e;
         spr ctx "(";
         gen_argument ctx obj;
         spr ctx ",";
         gen_argument ~reflect:true ctx fld;
         spr ctx ",";
         gen_argument ctx args;
         spr ctx ")";
     | TField (_, FStatic( { cl_path = (["lua"],"Syntax") }, { cf_name = "code" })), code :: args ->
         (match code.eexpr with
          | TConst (TString s) ->
              Codegen.interpolate_code ctx.com.error s args (spr ctx) (gen_expr ctx) code.epos
          | _ ->
              raise_typing_error "The code argument for lua.Syntax.code must be a string constant" code.epos)
     | TField (_, FStatic( { cl_path = (["lua"],"Syntax") }, { cf_name = "plainCode" })), [code] ->
         (match code.eexpr with
          | TConst (TString s) ->
              spr ctx (String.concat "\n" (ExtString.String.nsplit s "\r\n"))
          | _ ->
              raise_typing_error "The code argument for lua.Syntax.plainCode must be a string constant" code.epos)
     | TCall (x,_) , el when (match x.eexpr with TIdent "__lua__" -> false | _ -> true) ->
         gen_paren ctx [e];
         gen_paren_arguments ctx el;
     | TIdent "__new__", { eexpr = TConst (TString cl) } :: params ->
         print ctx "%s.new" cl;
         gen_paren_arguments ctx params;
     | TIdent "__new__", e :: params ->
         gen_value ctx e;
         spr ctx ".new";
         gen_paren_arguments ctx params;
     | TIdent "__callself__", { eexpr = TConst (TString head) } :: { eexpr = TConst (TString tail) } :: el ->
         print ctx "%s:%s" head tail;
         gen_paren_arguments ctx el;
     | TIdent "__call__", { eexpr = TConst (TString code) } :: el ->
         spr ctx code;
         gen_paren_arguments ctx el;
     | TIdent "__lua_length__", [e]->
         spr ctx "#"; gen_value ctx e;
     | TField (_, FStatic ({ cl_path = (["_G"],"table")}, { cf_name = "create_literal" })), el
     | TField (_, FStatic ({ cl_kind = KAbstractImpl { a_path = (["lua"],"TableStruct") }}, { cf_name = "create" })), el
     | TIdent "__lua_table__", el ->
         let count = ref 0 in
         spr ctx "({";
         List.iter (fun e ->
             (match Texpr.skip e with
              | { eexpr = TArrayDecl arr } ->
                  if (!count > 0 && arr <> []) then spr ctx ",";
                  concat ctx "," (gen_value ctx) arr;
                  if arr <> [] then incr count;
              | { eexpr = TObjectDecl fields } ->
                  if (!count > 0 && fields <> []) then spr ctx ",";
                  concat ctx ", " (fun ((f,_,_),e) ->
                      print ctx "%s = " (anon_field f);
                      gen_value ctx e
                  ) fields;
                  if fields <> [] then incr count;
              | { eexpr = TConst(TNull)} -> ()
              | _ ->
                raise_typing_error "__lua_table__ only accepts array literal and/or anonymous object literal arguments" e.epos;
             )) el;
         spr ctx "})";
     | TIdent "__lua__", [{ eexpr = TConst (TString code) }] ->
         spr ctx (String.concat "\n" (ExtString.String.nsplit code "\r\n"))
     | TIdent "__lua__", { eexpr = TConst (TString code); epos = p } :: tl ->
         Codegen.interpolate_code ctx.com.error code tl (spr ctx) (gen_expr ctx) p
     | TIdent "__type__",  [o] ->
         spr ctx "type";
         gen_paren ctx [o];
     | TIdent "__define_feature__", [_;e] ->
         gen_expr ctx e
     | TIdent "__feature__", { eexpr = TConst (TString f) } :: eif :: eelse ->
         (if has_feature ctx f then
              gen_value ctx eif
          else match eelse with
              | [] -> ()
              | e :: _ -> gen_value ctx e)
     | TIdent "__resources__", [] ->
         spr ctx "_hx_tab_array({";
         let count = ref 0 in
         concat ctx "," (fun (name,data) ->
             if (!count == 0) then spr ctx "[0]=";
             spr ctx "{ ";
             spr ctx "name = ";
             gen_constant ctx e.epos (TString name);
             spr ctx ", data = ";
             gen_constant ctx e.epos (TString (Codegen.bytes_serialize data));
             spr ctx "}";
             incr count
         ) (Hashtbl.fold (fun name data acc -> (name,data) :: acc) ctx.com.resources []);
         print ctx "}, %i)" !count;
     | TIdent "`trace", [e;infos] ->
         if has_feature ctx "haxe.Log.trace" then begin
             let t = (try List.find (fun t -> t_path t = (["haxe"],"Log")) ctx.com.types with _ -> Globals.die "" __LOC__) in
             spr ctx (ctx.type_accessor t);
             spr ctx ".trace(";
             gen_value ctx e;
             spr ctx ",";
             gen_value ctx infos;
             spr ctx ")";
         end else begin
             spr ctx "_hx_print(";
             gen_value ctx e;
             spr ctx ")";
         end
     | TField ( { eexpr = TConst(TInt _ | TFloat _| TString _| TBool _) } as e , ((FInstance _ | FAnon _) as ef)), el ->
         gen_paren ctx [e];
         print ctx (":%s(") (field_name ef);
         concat ctx "," (gen_value ctx) el;
         spr ctx ")";
     | TField (_, FStatic( { cl_path = ([],"Std") }, { cf_name = "string" })),[{eexpr = TCall({eexpr=TField (_, FStatic( { cl_path = ([],"Std") }, { cf_name = "string" }))}, _)} as el] ->
         (* unwrap recursive Std.string(Std.string(...)) declarations to Std.string(...) *)
         gen_value ctx el;
     | TField ({eexpr = TLocal _} as e, ef), el when is_possible_string_field e (field_name ef)  ->
         add_feature ctx "use._hx_wrap_if_string_field";
         add_feature ctx "use.string";
         spr ctx "_hx_wrap_if_string_field(";
         gen_value ctx e;
         print ctx ",'%s'" (field_name ef);
         spr ctx ")(";
         concat ctx "," (gen_argument ctx) (e::el);
         spr ctx ")";
     | TField ({eexpr = TLocal v}, f), el when Meta.has Meta.MultiReturn v.v_meta ->
         (* Call to a field of a multi-return local - the field is actually just a local variable *)
         let (_, args, _) = Meta.get (Meta.Custom ":lua_mr_id") v.v_meta in
         (match args with
          | [(EConst(String(id,_)), _)] ->
              spr ctx (id ^ "_" ^ (ident v.v_name) ^ "_" ^ (field_name f));
              gen_paren_arguments ctx el;
          | _ ->
              Globals.die "" __LOC__);
     | TField (field_owner, (FInstance(_,_,f) | FAnon(f))), el when Meta.has Meta.SelfCall f.cf_meta ->
         (* @:selfCall methods - call the object directly *)
         gen_value ctx field_owner;
         gen_paren_arguments ctx el;
     | TField (field_owner, ((FInstance _ | FAnon _ | FDynamic _) as ef)), el ->
         let s = (field_name ef) in
         if Hashtbl.mem kwds s || not (valid_lua_ident s) then begin
             add_feature ctx "use._hx_apply_self";
             spr ctx "_hx_apply_self(";
             gen_value ctx field_owner;
             print ctx ",\"%s\"" (field_name ef);
             if el <> [] then spr ctx ",";
             concat ctx "," (gen_argument ctx) el;
             spr ctx ")";
         end else begin
             let el =
                if (match ef with FAnon _ | FDynamic _ -> true | _ -> false) && is_possible_string_field field_owner s then
                    begin
                        add_feature ctx "use._hx_wrap_if_string_field";
                        add_feature ctx "use.string";
                        spr ctx "_hx_wrap_if_string_field(";
                        gen_value ctx field_owner;
                        print ctx ",'%s'" s;
                        spr ctx ")";
                        field_owner :: el
                    end
                else
                    begin
                        gen_value ctx field_owner;
                        if is_dot_access field_owner ef then
                            print ctx ".%s" (field_name ef)
                        else
                            print ctx ":%s" (field_name ef);
                        el
                    end
             in
             gen_paren_arguments ctx el;
         end;
     | _ ->
         gen_value ctx e;
         gen_paren_arguments ctx el);
    ctx.iife_assign <- false;

and has_continue e =
    let rec loop e = match e.eexpr with
        | TContinue -> raise Exit
        | TWhile(e1,_,_) -> loop e1 (* in theory there could be a continue there. Note that we don't want to recurse into the loop body because we do not care about inner continue expressions *)
        | _ -> Type.iter loop e
    in
    try
        loop e;
        false;
    with Exit ->
        true

and gen_paren ctx el =
    spr ctx "(";
    concat ctx ", " (gen_value ctx) el;
    spr ctx ")";

and gen_cond ctx cond =
    ctx.iife_assign <- true;
    gen_value ctx cond;
    ctx.iife_assign <- false

and gen_loop ctx cond do_while e =
    let old_loop_ctx = ctx.loop_ctx in
    let will_continue = has_continue e in
    let new_break_depth = old_loop_ctx.break_depth + 1 in
    let goto_continue = ctx.lua_jit && will_continue in
    ctx.loop_ctx <- {
        in_loop = true;
        in_loop_try = false;
        break_depth = new_break_depth;
        handle_continue = will_continue;
        use_goto_continue = goto_continue;
    };
    if will_continue && not goto_continue then
        println ctx "local _hx_continue_%i = false;" new_break_depth;
    if do_while then
        println ctx "local _hx_do_first_%i = true;" new_break_depth;
    let b = open_block ctx in
    print ctx "while ";
    if do_while then
        print ctx "_hx_do_first_%i or " new_break_depth;
    gen_cond ctx cond;
    print ctx " do ";
    if do_while then begin
        newline ctx;
        println ctx "_hx_do_first_%i = false;" new_break_depth;
    end;
    if will_continue then begin
        if goto_continue then
            print ctx "do "
        else begin
            newline ctx;
            print ctx "repeat "
        end
    end;
    gen_block_element ctx e;
    if will_continue then begin
        if goto_continue then begin
            println ctx "end";
            print ctx "::_hx_continue_%i::" new_break_depth;
        end else begin
            newline ctx;
            println ctx "until true";
            println ctx "if _hx_continue_%i then " new_break_depth;
            println ctx "_hx_continue_%i = false;" new_break_depth;
            if ctx.loop_ctx.in_loop_try then
                println ctx "_G.error(\"_hx_pcall_break\");"
            else
                println ctx "break;";
            println ctx "end;";
        end
    end;
    b();
    newline ctx;
    print ctx "end";
    ctx.loop_ctx <- old_loop_ctx;


and is_possible_string_field e field_name=
    (* Special case for String fields — only for truly structural types,
       not statics tables (which are TAnon but never strings) *)
    let structural_type = match follow e.etype with
        | TAnon a -> (match !(a.a_status) with
            | ClassStatics _ | EnumStatics _ | AbstractStatics _ -> false
            | _ -> true)
        | _ -> is_structural_type e.etype
    in
    if not structural_type then
        false
    else match field_name with
        | "length"
        | "toUpperCase"
        | "toLowerCase"
        | "charAt"
        | "indexOf"
        | "lastIndexOf"
        | "split"
        | "toString"
        | "substring"
        | "substr"
        | "charCodeAt" ->
            true
        | _ ->
            false


and ttype_multireturn t = match t with
    | TInst (c,_) ->
            Meta.has Meta.MultiReturn c.cl_meta
    | TType (c,_) ->
            Meta.has Meta.MultiReturn c.t_meta
    | _ ->
            false
and check_multireturn_param ctx t pos =
   match t with
         TAbstract(_,p) | TInst(_,p) ->
            if List.exists ttype_multireturn p then
				 raise_typing_error "MultiReturns must not be type parameters" pos
            else
                ()
        | _ ->
                ();

(* for declaring identifiers in values/blocks *)
and lua_ident_name a =
    match a.v_name, a.v_kind, a.v_type with
        | "this", _, _ -> "self";
        | _, _, _ ->  ident a.v_name;


(* for declaring arguments in function defintions *)
and lua_arg_name(a,_) =
    match a.v_name, a.v_kind, a.v_type with
        | "this", _, _ -> "self";
        | _, _, TAbstract({a_path=["haxe"],"Rest" },_) -> "...";
        | _, _, _ ->  ident a.v_name;

and gen_func_block ctx ret_expr el =
    let rec loop = function
        | [] -> ()
        | [hd] ->
            (match hd.eexpr with
             | TReturn eo ->
                 newline ctx;
                 gen_return ctx ret_expr eo false;
             | _ -> gen_block_element ctx hd)
        | hd :: tl ->
            gen_block_element ctx hd;
            loop tl
    in
    let bend = open_block ctx in
    loop el;
    bend();
    newline ctx

and with_function_scope ctx f =
    let old_in_value = ctx.in_value in
    let old_loop_ctx = ctx.loop_ctx in
    ctx.in_value <- None;
    ctx.loop_ctx <- default_loop_context;
    f ();
    ctx.in_value <- old_in_value;
    ctx.loop_ctx <- old_loop_ctx

and gen_assign_wrapped ctx op e1 e2 wrapper =
    gen_value ctx e1;
    print ctx " %s " (Ast.s_binop op);
    add_feature ctx ("use." ^ wrapper);
    spr ctx (wrapper ^ "(");
    gen_value ctx e2;
    spr ctx ")"

and gen_cast ctx gen_inner e1 t =
    print ctx "%s.__cast(" (ctx.type_accessor boot_class);
    gen_inner ctx e1;
    spr ctx " , ";
    spr ctx (ctx.type_accessor t);
    spr ctx ")"

and gen_field_access_name ctx fa =
    match fa with
    | FInstance(_,_,fld)
    | FStatic(_,fld)
    | FAnon fld
    | FClosure(_,fld) ->
        print ctx "'%s'" fld.cf_name
    | FDynamic name ->
        print ctx "'%s'" name
    | FEnum(_,efld) ->
        print ctx "'%s'" efld.ef_name

and gen_expr ?(local=true) ctx e = begin
    let mapping = add_mapping ctx.smap e in
    match e.eexpr with
      TConst c ->
        gen_constant ctx e.epos c;
    | TLocal v -> spr ctx (lua_ident_name v);
    | TArray (e1,{ eexpr = TConst (TString s) }) when valid_lua_ident s && (match e1.eexpr with TConst (TInt _|TFloat _) -> false | _ -> true) ->
        gen_value ctx e1;
        spr ctx (field s)
    | TArray (e1,e2) ->
        gen_value ctx e1;
        spr ctx "[";
        gen_value ctx e2;
        spr ctx "]";
    | TBinop (op,e1,e2) ->
        gen_tbinop ctx op e1 e2;
    | TField (x,FClosure (_,f)) ->
        add_feature ctx "use._hx_bind";
        let fname = if Meta.has Meta.SelfCall f.cf_meta then "" else (field f.cf_name) in
        if is_string_expr x then begin
            add_feature ctx "use.string";
            (match x.eexpr with
             | TConst _ | TLocal _ ->
                 print ctx "_hx_bind(";
                 gen_value ctx x;
                 print ctx ",String.prototype%s)" fname
             | _ ->
                 print ctx "(function() local __=";
                 gen_value ctx x;
                 print ctx "; return _hx_bind(__,String.prototype%s) end)()" fname)
        end else
        (match x.eexpr with
         | TConst _ | TLocal _ ->
             print ctx "_hx_bind(";
             gen_value ctx x;
             print ctx ",";
             gen_value ctx x;
             print ctx "%s)" fname
         | _ ->
             print ctx "(function() local __=";
             gen_value ctx x;
             print ctx "; return _hx_bind(__,__%s) end)()" fname)
    | TEnumParameter (x,_,i) ->
        gen_value ctx x;
        print ctx "[%i]" (i + 2)
    | TEnumIndex x ->
        gen_value ctx x;
        print ctx "[1]"
    | TField (e, ef) when is_string_expr e && field_name ef = "length" ->
        if ctx.lua_vanilla then (
            spr ctx "#";
            gen_value ctx e;
        ) else (
            print ctx "%s.len(" (s_path ctx (["lua";"lib";"luautf8"],"Utf8"));
            gen_value ctx e;
            spr ctx ", nil, nil, true)";
        )
    | TField (e, ef) when is_possible_string_field e (field_name ef)  ->
        add_feature ctx "use._hx_wrap_if_string_field_closure";
        add_feature ctx "use._hx_bind";
        add_feature ctx "use.string";
        spr ctx "_hx_wrap_if_string_field_closure(";
        gen_value ctx e;
        print ctx ",'%s')" (field_name ef)
    | TField (x, (FInstance(_,_,f) | FStatic(_,f) | FAnon(f))) when Meta.has Meta.SelfCall f.cf_meta ->
        gen_value ctx x;
    | TField ({ eexpr = TConst(TInt _ | TFloat _| TString _| TBool _) } as e , ((FInstance _ | FAnon _) as ef)) ->
        gen_paren ctx [e];
        print ctx (".%s") (field_name ef);
    | TField ({ eexpr = TConst (TInt _ | TFloat _) } as x,f) ->
        gen_expr ctx { e with eexpr = TField(mk (TParenthesis x) x.etype x.epos,f) }
    | TField ({ eexpr = TObjectDecl fields }, ef ) ->
        spr ctx "(function(x) return x.";
        print ctx "%s" (field_name ef);
        spr ctx " end )({";
        concat ctx ", " (fun ((f,_,_),e) -> print ctx "%s = " (anon_field f); gen_value ctx e) fields;
        spr ctx "})";
    | TField ({eexpr = TLocal v}, f) when Meta.has Meta.MultiReturn v.v_meta ->
        (* field of a multireturn local var is actually just a local var *)
        let (_, args, pos) =  Meta.get (Meta.Custom ":lua_mr_id") v.v_meta  in
        (match args with
         | [(EConst(String(id,_)), _)] ->
             spr ctx (id ^ "_" ^ (ident v.v_name) ^ "_" ^ (field_name f));
         | _ ->
             Globals.die "" __LOC__);
    | TField (_, (FStatic ({cl_path = [],""},_) as f)) ->
        spr ctx (ident (field_name f))
    | TField (x,f) ->
        gen_value ctx x;
        let name = field_name f in
        spr ctx (match f with FStatic _ | FEnum _ | FInstance _ | FAnon _ | FDynamic _ | FClosure _ -> field name)
    | TTypeExpr t ->
        spr ctx (ctx.type_accessor t)
    | TParenthesis e ->
        gen_paren ctx [e];
    | TMeta (_,e) ->
        gen_expr ctx e
    | TReturn eo -> gen_return ctx e eo ctx.in_pcall;
    | TBreak ->
        if not ctx.loop_ctx.in_loop then unsupported e.epos;
        if ctx.loop_ctx.use_goto_continue then begin
            if ctx.loop_ctx.in_loop_try then
                print ctx "_G.error(\"_hx_pcall_break\", 0)"
            else
                spr ctx "break"
        end else begin
            if ctx.loop_ctx.handle_continue then
                print ctx "_hx_continue_%i = true;" ctx.loop_ctx.break_depth;
            if ctx.loop_ctx.in_loop_try then
                print ctx "_G.error(\"_hx_pcall_break\", 0)"
            else
                spr ctx "break"
        end
    | TContinue ->
        if not ctx.loop_ctx.in_loop then unsupported e.epos;
        if ctx.loop_ctx.use_goto_continue then begin
            if ctx.loop_ctx.in_loop_try then
                print ctx "_G.error(\"_hx_pcall_continue\", 0)"
            else
                print ctx "goto _hx_continue_%i" ctx.loop_ctx.break_depth
        end else if ctx.loop_ctx.in_loop_try then
            print ctx "_G.error(\"_hx_pcall_break\", 0)"
        else
            spr ctx "break"
    | TBlock el ->
        let bend = open_block ctx in
        List.iter (gen_block_element ctx) el;
        bend();
        newline ctx;
    | TFunction f ->
        let old_declared_locals = ctx.declared_locals in
        ctx.declared_locals <- Hashtbl.create 0;
        with_function_scope ctx (fun () ->
            print ctx "function(%s) " (String.concat "," (List.map lua_arg_name f.tf_args));
            let fblock = fun_block ctx f e.epos in
            (match fblock.eexpr with
             | TBlock el ->
                 gen_func_block ctx e el;
             |_ -> ());
            spr ctx "end");
        ctx.declared_locals <- old_declared_locals;
        ctx.separator <- true
    | TCall (e,el) ->
        gen_call ctx e el;
    | TArrayDecl el ->
        spr ctx "_hx_tab_array({";
        let count = ref 0 in
        List.iteri (fun i e ->
            incr count;
            if (i == 0) then spr ctx "[0]="
            else spr ctx ", ";
            gen_value ctx e) el;
        print ctx "}, %i)" !count;
    | TThrow e ->
        spr ctx "_G.error(";
        gen_value ctx e;
        spr ctx ",0)";
    | TVar (v,eo) ->
        (* Check if this variable name is already declared in current function scope.
           If so, we can reuse it instead of declaring a new local, avoiding Lua's
           200 local variable limit. See issue #10090.
           Only apply this optimization to compiler-generated temps (VGenerated/VInlined)
           to avoid incorrectly merging user variables that happen to have the same name. *)
        let var_name = ident v.v_name in
        let is_compiler_temp = match v.v_kind with
            | VGenerated | VInlined | VInlinedConstructorVariable _ -> true
            | VUser _ | VExtractorVariable | VAbstractThis -> false
        in
        let is_already_declared = is_compiler_temp && Hashtbl.mem ctx.declared_locals var_name in
        let use_local = local && not is_already_declared in
        if local && is_compiler_temp && not is_already_declared then
            Hashtbl.add ctx.declared_locals var_name ();
        begin match eo with
            | None ->
                (* Declaration without initialization - always use local keyword
                   because bare variable reference is not valid Lua syntax *)
                if local then
                    spr ctx "local ";
                spr ctx var_name
            | Some e ->
                match e.eexpr with
                | TBinop(OpAssign, e1, e2) ->
                    gen_tbinop ctx OpAssign e1 e2;
                    if use_local then
                        spr ctx " local "
                    else begin
                        semicolon ctx;
                        newline ctx
                    end;
                    spr ctx var_name;
                    spr ctx " = ";
                    gen_value ctx e1;

                | _ when needs_value_closure e && not (Meta.has Meta.MultiReturn v.v_meta) ->
                    (* Declared first and assigned in each branch. If e mentions the name
                       (an outer variable it shadows), a temporary is assigned instead. *)
                    let shadows = mentions_name ~reads:true var_name e in
                    let target =
                        if shadows then alloc_var VGenerated (temp ctx) v.v_type e.epos
                        else v
                    in
                    if shadows || use_local then
                        print ctx "local %s" (ident target.v_name);
                    gen_block_element ctx (push_into_branches (fun e -> mk (TBinop (OpAssign, mk (TLocal target) target.v_type e.epos, e)) e.etype e.epos) e);
                    if shadows then begin
                        newline ctx;
                        if use_local then spr ctx "local ";
                        print ctx "%s = %s" var_name target.v_name
                    end

                | _ when Meta.has Meta.MultiReturn v.v_meta ->
                    (* multi-return var is generated as several vars for unpacking *)
                    let id = temp ctx in
                    let temp_expr = (EConst(String(id,SDoubleQuotes)), Globals.null_pos) in
                    v.v_meta <- (Meta.Custom ":lua_mr_id", [temp_expr], v.v_pos) :: v.v_meta;
                    let name = var_name in
                    let names =
                        match follow v.v_type with
                        | TInst (c, _) ->
                            List.map (fun f -> id ^ "_" ^name ^ "_" ^ f.cf_name) c.cl_ordered_fields
                        | _ ->
                            Globals.die "" __LOC__
                    in
                    (* For multi-return, we still need local for the unpacked vars *)
                    spr ctx "local ";
                    spr ctx (String.concat ", " names);
                    spr ctx " = ";
                    gen_value ctx e;

                | _ ->
                    if use_local then
                        spr ctx "local ";
                    spr ctx var_name;
                    spr ctx " = ";

                    (* if it was a multi-return var but it was used as a value itself, *)
                    (* we have to box it in an object conforming to a multi-return extern class *)
                    let is_boxed_multireturn = Meta.has (Meta.Custom ":lua_mr_box") v.v_meta in
                    let e = if is_boxed_multireturn then mk_mr_box ctx e else e in
                    (match e.eexpr with
                    | TCast ({ eexpr = TTypeExpr mt } as e1, None) when (match mt with TClassDecl {cl_path = ([],"Array")} -> false | _ -> true) ->
                        add_feature ctx "use._hx_staticToInstance";
                        spr ctx "_hx_staticToInstance(";
                        gen_expr ctx e1;
                        spr ctx ")";
                    | _ -> gen_value ctx e);
        end
    | TNew (c,_,el) ->
        (match c.cl_constructor with
         | Some cf when Meta.has Meta.SelfCall cf.cf_meta ->
             print ctx "%s" (ctx.type_accessor (TClassDecl c));
         | Some cf when Meta.has Meta.Native cf.cf_meta ->
             let _, args, mp = Meta.get Meta.Native cf.cf_meta in
             (match args with
              | [( EConst(String(s,_)),_)] ->
                  print ctx "%s.%s" (ctx.type_accessor (TClassDecl c)) s;
              | _ ->
                  print ctx "%s.new" (ctx.type_accessor (TClassDecl c)));
         | _ -> print ctx "%s.new" (ctx.type_accessor (TClassDecl c)));
        gen_paren ctx el;
    | TIf (cond,e,eelse) ->
        ctx.iife_assign <- true;
        spr ctx "if ";
        gen_cond ctx cond;
        spr ctx " then ";
        let bend = open_block ctx in
        gen_block_element ctx e;
        bend();
        newline ctx;
        (match eelse with
         | None -> ();
         | Some e2 ->
             (match e.eexpr with
              | TObjectDecl _ -> ctx.separator <- false
              | _ ->());
             spr ctx "else";
             let bend = open_block ctx in
             gen_block_element ctx e2;
             bend();
             newline ctx);
        spr ctx "end";
        ctx.iife_assign <- false;
    | TUnop ((Increment|Decrement) as op,unop_flag, e) ->
        (* Uses IIFE to handle pre/post increment on arrays and fields correctly *)
        println ctx "(function() ";
        (match e.eexpr, unop_flag with
         | TArray(e1,e2), _ ->
             spr ctx "local _hx_idx = "; gen_value ctx e2; semicolon ctx; newline ctx;
             spr ctx "local _hx_arr ="; gen_value ctx e1; semicolon ctx; newline ctx;
             (match unop_flag with
              | Ast.Postfix ->
                  spr ctx "local _ = _hx_arr[_hx_idx]"; semicolon ctx; newline ctx;
              | _ -> ());
             spr ctx "_hx_arr[_hx_idx] = _hx_arr[_hx_idx]";
         | TField(e1,e2), _ ->
             spr ctx "local _hx_obj = "; gen_value ctx e1; semicolon ctx; newline ctx;
             spr ctx "local _hx_fld = ";
             gen_field_access_name ctx e2;
             semicolon ctx; newline ctx;
             (match unop_flag with
              | Ast.Postfix ->
                  spr ctx "local _ = _hx_obj[_hx_fld]"; semicolon ctx; newline ctx;
              | _ -> ());
             spr ctx "_hx_obj[_hx_fld] = _hx_obj[_hx_fld] ";
         | _, Ast.Prefix ->
             gen_value ctx e;
             spr ctx " = ";
             gen_value ctx e;
         | _, Ast.Postfix ->
             spr ctx "local _ = ";
             gen_value ctx e; semicolon ctx;
             gen_value ctx e;
             spr ctx " = ";
             gen_value ctx e);
        (match op with
         |Increment -> spr ctx " + 1;"
         |Decrement -> spr ctx " - 1;"
         |_-> print ctx " %s 1;" (Ast.s_unop op));
        newline ctx;
        spr ctx " return ";
        (match unop_flag, e.eexpr with
         | Ast.Postfix, _ ->
             spr ctx "_";
         | _, TArray(e1,e2) ->
             spr ctx "_hx_arr[_hx_idx]";
         | _, TField(e1,e2) ->
             spr ctx "_hx_obj[_hx_fld]";
         | _, _ ->
             gen_value ctx e;
        );
        semicolon ctx; newline ctx;
        spr ctx " end)()";
    | TUnop (Not,unop_flag,e) ->
        spr ctx "not ";
        gen_value ctx e;
    | TUnop (NegBits,unop_flag,e) ->
        add_feature ctx "use._bitop";
        spr ctx "_hx_bit.bnot(";
        gen_value ctx e;
        spr ctx ")";
    | TUnop (Spread,Prefix,e) ->
        add_feature ctx "use._hx_table";
        spr ctx "_hx_table.unpack(";
        gen_value ctx e;
        spr ctx ")";
    | TUnop (op,Ast.Prefix,e) ->
        spr ctx (Ast.s_unop op);
        gen_value ctx e
    | TUnop (op,Ast.Postfix,e) ->
        gen_value ctx e;
        spr ctx (Ast.s_unop op)
    | TWhile (cond,e,Ast.NormalWhile) ->
        gen_loop ctx cond false e;
    | TWhile (cond,e,Ast.DoWhile) ->
        gen_loop ctx cond true e;
    | TObjectDecl [] ->
        spr ctx "_hx_e()";
        ctx.separator <- true
    | TObjectDecl fields ->
        spr ctx "_hx_o({__fields__={";
        concat ctx "," (fun ((f,_,_),e) -> print ctx "%s=" (anon_field f); spr ctx "true") fields;
        spr ctx "},";
        concat ctx "," (fun ((f,_,_),e) -> print ctx "%s=" (anon_field f); gen_anon_value ctx e) fields;
        spr ctx "})";
        ctx.separator <- true
    | TTry (e,catchs) ->
        let old_in_loop_try = ctx.loop_ctx.in_loop_try in
        if ctx.loop_ctx.in_loop then
            ctx.loop_ctx <- { ctx.loop_ctx with in_loop_try = true };
        println ctx "local _hx_status, _hx_result = pcall(function() ";
        let b = open_block ctx in
        let old_in_pcall = ctx.in_pcall in
        ctx.in_pcall <- true;
        gen_expr ctx e;
        ctx.in_pcall <- old_in_pcall;
        b();
        println ctx "return _hx_pcall_default";
        println ctx "end)";
        ctx.loop_ctx <- { ctx.loop_ctx with in_loop_try = old_in_loop_try };
        if ctx.loop_ctx.in_loop then begin
            if ctx.loop_ctx.use_goto_continue then begin
                println ctx "if not _hx_status and _hx_result == \"_hx_pcall_continue\" then";
                if old_in_loop_try then
                    println ctx "  _G.error(_hx_result,0);"
                else begin
                    print ctx "  goto _hx_continue_%i" ctx.loop_ctx.break_depth;
                    newline ctx;
                end;
                println ctx "elseif not _hx_status and _hx_result == \"_hx_pcall_break\" then";
                if old_in_loop_try then
                    println ctx "  _G.error(_hx_result,0);"
                else
                    println ctx "  break";
                println ctx "elseif not _hx_status then "
            end else begin
                println ctx "if not _hx_status and _hx_result == \"_hx_pcall_break\" then";
                if old_in_loop_try then
                    println ctx "  _G.error(_hx_result,0);"
                else
                    println ctx "  break";
                println ctx "elseif not _hx_status then "
            end
        end else
            println ctx "if not _hx_status then ";
        let bend = open_block ctx in
        (match catchs with
        | [v,e] ->
            print ctx "  local %s = _hx_result;" v.v_name;
            gen_block_element ctx e;
        | _ -> Globals.die "" __LOC__
        );
        bend();
        newline ctx;
        println ctx "elseif _hx_result ~= _hx_pcall_default then";
        println ctx "  return _hx_result";
        print ctx "end";
    | TSwitch {switch_subject = e;switch_cases = cases;switch_default = def} ->
        List.iteri (fun cnt {case_patterns = el;case_expr = e2} ->
            if cnt == 0 then spr ctx "if "
            else (newline ctx; spr ctx "elseif ");
            List.iteri (fun ccnt e3 ->
                if ccnt > 0 then spr ctx " or ";
                gen_value ctx e;
                spr ctx " == ";
                gen_value ctx e3;
            ) el;
            print ctx " then ";
            let bend = open_block ctx in
            gen_block_element ctx e2;
            bend();
        ) cases;
        (match def with
         | None -> newline ctx; spr ctx "end"
         | Some e ->
             begin
                 if (cases <> []) then begin
                     newline ctx;
                     spr ctx "else";
                 end;
                 let bend = open_block ctx in
                 bend();
                 gen_block_element ctx e;
                 if (cases <> []) then
                     spr ctx " end";
             end;);
    | TCast (e1,Some t) ->
        gen_cast ctx gen_expr e1 t
    | TCast (e1,None) ->
        gen_value ctx e1;
    | TIdent s ->
        spr ctx s;

    clear_mapping ctx.smap mapping
end;

    (* gen_block_element handles expressions that map to "statements" in lua. *)
    (* It handles no-op situations, and ensures that expressions are formatted with newlines *)
and gen_block_element ctx e  =
    ctx.iife_assign <- false;
    let mapping = add_mapping ctx.smap e in
    begin match e.eexpr with
        | TTypeExpr _ | TConst _ | TLocal _ | TFunction _ ->
            ()
        | TCast (e1, Some t)->
            gen_cast ctx gen_expr e1 t
        | TCast (e', None) | TParenthesis e' | TMeta (_,e') ->
            gen_block_element ctx e'
        | TArray (e1,e2) ->
            gen_block_element ctx e1;
            gen_block_element ctx e2;
        | TArrayDecl el | TBlock el ->
            List.iter (gen_block_element ctx) el;
            (* For plain lua table instantiations, just capture argument operations *)
        | TCall({ eexpr = TIdent "__lua_table__"} , el) ->
            List.iter(fun x -> gen_block_element ctx x) el
        (* make a no-op __define_feature__ expression possible *)
        | TCall({eexpr = TIdent "__define_feature__"}, [_;e]) ->
            gen_block_element ctx e
        | TObjectDecl fl ->
            List.iter (fun (_,e) -> gen_block_element ctx e) fl
        | TBinop (OpAssign, ({ eexpr = TLocal v } as e1), e2)
            when needs_value_closure e2 && not (Meta.has Meta.MultiReturn v.v_meta) && not (mentions_name ~reads:false (ident v.v_name) e2) ->
            (* assigned in each branch *)
            gen_block_element ctx (push_into_branches (fun e -> { e1 with eexpr = TBinop (OpAssign, e1, e); etype = e.etype }) e2)
        | TBinop (op,e1,e2) when op <> Ast.OpAssign ->
            newline ctx;
            let f () = gen_tbinop ctx op e1 e2 in
            gen_iife_assign ctx f;
            semicolon ctx;
        | TUnop ((Increment|Decrement) as op,_,e) ->
            newline ctx;
            gen_expr ctx e;
            print ctx " = ";
            gen_expr ctx e;
            (match op with
             | Increment -> print ctx " + 1;"
             | _ -> print ctx " - 1;"
            )
        | TSwitch {switch_subject = subj; switch_cases = [];switch_default = def} ->
            (* Evaluate the subject for side effects even when there are no cases *)
            newline ctx;
            gen_expr ctx subj;
            semicolon ctx;
            (match def with
             | None -> ()
             | Some e -> gen_block_element ctx e)
        | TField _ ->
            newline ctx;
            let f () = gen_expr ctx e in
            gen_iife_assign ctx f;
            semicolon ctx;
        | TCall ({ eexpr = TIdent "__feature__" }, { eexpr = TConst (TString f) } :: eif :: eelse) ->
            if has_feature ctx f then
                gen_block_element ctx eif
            else (match eelse with
                | [] -> ()
                | [e] -> gen_block_element ctx e
                | _ -> Globals.die "" __LOC__)
        | TReturn eo ->
            newline ctx;
            gen_return ctx e eo ctx.in_pcall;
            semicolon ctx;
        | _ ->
            newline ctx;
            gen_expr ctx e;
            semicolon ctx;
    end;
    clear_mapping ctx.smap mapping

    (* values generated in anon structures can get modified.  Functions are bind-ed *)
    (* and include a dummy "self" leading variable so they can be called like normal *)
    (* instance methods *)
and gen_anon_value ctx e =
    match e with
    | { eexpr = TFunction f} ->
        with_function_scope ctx (fun () ->
            print ctx "function(%s) " (String.concat "," ("self" :: (List.map lua_arg_name f.tf_args)));
            let fblock = fun_block ctx f e.epos in
            (match fblock.eexpr with
             | TBlock el ->
                 gen_func_block ctx e el;
             |_ -> ());
            spr ctx "end");
        ctx.separator <- true
    | _ when is_function_type e.etype ->
        gen_method_form ctx e
    | _->
        gen_value ctx e

and gen_value ctx e =
    let mapping = add_mapping ctx.smap e in
    let assign e =
        mk (TBinop (Ast.OpAssign,
                    mk (TLocal (match ctx.in_value with None -> Globals.die "" __LOC__ | Some v -> v)) t_dynamic e.epos,
                    e
                   )) e.etype e.epos
    in
    let value() =
        let old_in_value = ctx.in_value in
        let old_loop_ctx = ctx.loop_ctx in
        let r_id = temp ctx in
        let r = alloc_var VGenerated r_id t_dynamic e.epos in
        ctx.in_value <- Some r;
        ctx.loop_ctx <- default_loop_context;
        spr ctx "(function() ";
        let b = open_block ctx in
        newline ctx;
        println ctx "local %s" r_id;
        (fun() ->
             newline ctx;
             spr ctx ("return " ^ r_id);
             b();
             newline ctx;
             ctx.in_value <- old_in_value;
             ctx.loop_ctx <- old_loop_ctx;
             spr ctx "end )()"
        )
    in
    match e.eexpr with
    | TField _ when is_method_form_read e ->
        add_feature ctx "use._hx_anonToField";
        spr ctx "_hx_anonToField(";
        gen_expr ctx e;
        spr ctx ")"
    | TBinop (OpAssign, e1, e2) ->
        spr ctx "(function() ";
        gen_block_element ctx e;
        spr ctx " return ";
        gen_value ctx e1;
        spr ctx " end)()";
    | TConst _
    | TLocal _
    | TArray _
    | TBinop _
    | TField _
    | TEnumParameter _
    | TEnumIndex _
    | TTypeExpr _
    | TParenthesis _
    | TObjectDecl _
    | TArrayDecl _
    | TNew _
    | TUnop _
    | TFunction _
    | TIdent _ ->
        gen_expr ctx e
    | TMeta (_,e1) ->
        gen_value ctx e1
    | TCall ({eexpr = (TField (e, (FInstance _ as s)))}, el) when (is_string_expr e) ->
        spr ctx ("String.prototype." ^ (field_name s));
        gen_paren_arguments ctx (e :: el)
    | TCall (e,el) ->
        gen_call ctx e el
    | TReturn _
    | TBreak
    | TContinue ->
        unsupported e.epos
    | TCast (e1, Some t) ->
        gen_cast ctx gen_value e1 t
    | TCast (e1, _) ->
        gen_value ctx e1
    | TVar _
    | TWhile _
    | TThrow _ ->
        (* value is discarded anyway *)
        let v = value() in
        gen_expr ctx e;
        v()
    | TBlock [e] ->
        gen_value ctx e
    | TBlock el ->
        let v = value() in
        let rec loop = function
            | [] ->
                spr ctx "return nil";
            | [e] ->
                gen_block_element ctx (assign e);
            | e :: l ->
                gen_block_element ctx e;
                newline ctx;
                loop l
        in
        loop el;
        v();
    | TIf (cond,e,eo) ->
        let v = value() in
        spr ctx "if ";
        gen_cond ctx cond;
        spr ctx " then ";
        gen_block_element ctx (assign e);
        let rec gen_elseif ctx e =
            (match e with
             | None->();
             | Some e2->
                 (match e2.eexpr with
                  | TIf(cond3, e3, eo3) ->
                      spr ctx " elseif ";
                      gen_cond ctx cond3;
                      spr ctx " then ";
                      gen_block_element ctx (assign e3);
                      gen_elseif ctx eo3;
                  | _ ->
                      spr ctx " else ";
                      gen_block_element ctx (assign e2);
                 ));
        in
        gen_elseif ctx eo;
        spr ctx " end";
        v()
    | TSwitch switch ->
		let v = value() in
		let switch = { switch with
			switch_cases = List.map (fun case -> { case with
				case_expr = assign case.case_expr
			}) switch.switch_cases;
			switch_default = Option.map assign switch.switch_default
		} in
		gen_expr ctx (mk (TSwitch switch) e.etype e.epos);
        v()
    | TTry (b,catchs) ->
        let v = value() in
        let block e = mk (TBlock [e]) e.etype e.epos in
        gen_block_element ctx (mk (TTry (block (assign b),
                                         List.map (fun (v,e) -> v, block (assign e)) catchs
                                        )) e.etype e.epos);
        v();
    clear_mapping ctx.smap mapping

and gen_tbinop ctx op e1 e2 =
    (match op, e1.eexpr, e2.eexpr with
     | Ast.OpAssign, TField(e3, ((FInstance _ | FAnon _) as ci)), TFunction f ->
         with_function_scope ctx (fun () ->
             gen_expr ctx e1;
             spr ctx " = " ;
             let fn_args = List.map ident (List.map arg_name f.tf_args) in
             print ctx "function(%s) " (String.concat ","
                 (if is_dot_access e3 ci
                     then fn_args
                     else "self" :: fn_args));
             let fblock = fun_block ctx f e1.epos in
             (match fblock.eexpr with
              | TBlock el ->
                  gen_func_block ctx e1 el;
              | _ -> gen_value ctx e2);
             spr ctx " end")
     | Ast.OpAssign, _, _ ->
         let iife_assign = ctx.iife_assign in
         if iife_assign then spr ctx "(function() ";
         (match e1.eexpr, e2.eexpr with
          | _, TBinop(OpAssign as op, e3, e4) ->
              gen_tbinop ctx op e3 e4;
              newline ctx;
              ctx.iife_assign <- false;
              gen_tbinop ctx op e1 e3;
              ctx.iife_assign <- iife_assign;
          | TField(e3, ((FClosure _ | FAnon _ | FInstance _) as ci)), _ when is_function_type e2.etype && not (is_dot_access e3 ci) ->
              gen_assign_target ctx e1;
              print ctx " %s " (Ast.s_binop op);
              gen_method_form ctx e2
          | TField(e3, (FInstance(_, _, icf) as ci)), TField(e4, FDynamic _) when is_function_type icf.cf_type && (match icf.cf_kind with Var _ -> true | _ -> false) && is_dot_access e3 ci ->
              gen_assign_wrapped ctx op e1 e2 "_hx_anonToField";
          (* The form that a field of a Dynamic object needs is unknown: most are anon objects, so copy the function as it is *)
          | (TField(_, FDynamic _) | TArray({ etype = TDynamic _ }, _)), _ when is_method_form_read (Texpr.skip e2) ->
              gen_assign_target ctx e1;
              print ctx " %s " (Ast.s_binop op);
              gen_unconverted ctx e2
          | _, TCast ({ eexpr = TTypeExpr mt } as e1, None) when (match mt with TClassDecl {cl_path = ([],"Array")} -> false | _ -> true) ->
              add_feature ctx "use._hx_staticToInstance";
              gen_value ctx e1;
              print ctx " %s " (Ast.s_binop op);
              spr ctx "_hx_staticToInstance(";
              gen_expr ctx e2;
              spr ctx ")";
          | _ ->
              gen_assign_target ctx e1;
              print ctx " %s " (Ast.s_binop op);
              gen_value ctx e2);
         if iife_assign then begin
             spr ctx " return ";
             gen_value ctx e1;
             spr ctx " end)()";
         end;
     | Ast.OpAssignOp(op2), TArray(e3,e4), _ ->
         (* IIFE ensures array index is evaluated once for compound assignment like arr[i] += 1 *)
         println ctx "(function() ";
         let idx = alloc_var VGenerated "idx" e4.etype e4.epos in
         let idx_var =  mk (TVar( idx , Some(e4))) e4.etype e4.epos in
         gen_expr ctx idx_var;
         let arr = alloc_var VGenerated "arr" e3.etype e3.epos in
         let arr_var = mk (TVar(arr, Some(e3))) e3.etype e3.epos in
         gen_expr ctx arr_var;
         newline ctx;
         let arr_expr = (mk (TArray(
             (mk ( TLocal(arr)) e3.etype e3.epos),
             (mk ( TLocal(idx)) e4.etype e4.epos)
         )) e3.etype e3.epos) in
         spr ctx "arr[idx] = ";
         gen_tbinop ctx op2 arr_expr e2; semicolon ctx; newline ctx;
         spr ctx "return arr[idx]";
         spr ctx " end)()";
     | Ast.OpAssignOp(op2), TField(e3,e4), _ ->
         (* IIFE ensures field target is evaluated once for compound assignment like obj.x += 1 *)
         println ctx "(function() ";
         let obj = alloc_var VGenerated "obj" e3.etype e3.epos in
         spr ctx "local fld = ";
         gen_field_access_name ctx e4;
         semicolon ctx; newline ctx;
         let obj_var = mk (TVar(obj, Some(e3))) e3.etype e3.epos in
         gen_expr ctx obj_var;
         newline ctx;
         let obj_expr = (mk (TField(
             (mk ( TLocal(obj)) e3.etype e3.epos),
             e4
         )) e3.etype e3.epos) in
         spr ctx "obj[fld] = ";
         gen_tbinop ctx op2 obj_expr e2; semicolon ctx; newline ctx;
         spr ctx "return obj[fld]";
         spr ctx " end)()";
     | Ast.OpAssignOp(op2),_,_ ->
         (* IIFE for compound assignment to return the new value *)
         spr ctx "(function() "; gen_value ctx e1;
         spr ctx " = "; gen_tbinop ctx op2 e1 e2;
         spr ctx " return "; gen_value ctx e1;
         spr ctx " end)()";
     | Ast.OpXor,_,_ | Ast.OpAnd,_,_  | Ast.OpShl,_,_ | Ast.OpShr,_,_ | Ast.OpUShr,_,_ | Ast.OpOr,_,_ ->
         gen_bitop ctx op e1 e2;
     | Ast.OpMod,_,_ ->
         spr ctx "_G.math.fmod(";
         gen_expr ctx e1;
         spr ctx ", ";
         gen_expr ctx e2;
         spr ctx ")";
     | Ast.OpAdd, _, _ when (is_dynamic_expr e1 && is_dynamic_expr e2) ->
         add_feature ctx "use._hx_dyn_add";
         spr ctx "_hx_dyn_add(";
         gen_value ctx e1;
         spr ctx ",";
         gen_value ctx e2;
         spr ctx ")";
     | Ast.OpAdd,_,_ when (is_string_expr e1 || is_string_expr e2) ->
         spr ctx "Std.string(";
         gen_value ctx e1;
         spr ctx ") .. Std.string(";
         gen_value ctx e2;
         spr ctx ")";
     | _ -> begin
             (* wrap expressions used in comparisons for lua *)
             let is_null e = (extract_expr e).eexpr = TConst TNull in
             let gen_operand e =
                 let e = extract_expr e in
                 if (is_null e1 || is_null e2) && is_method_form_read e then gen_expr ctx e
                 else gen_paren_tbinop ctx e
             in
             gen_operand e1;
             (match op with
              | Ast.OpNotEq -> print ctx " ~= ";
              | Ast.OpBoolAnd -> print ctx " and ";
              | Ast.OpBoolOr -> print ctx " or ";
              | _ -> print ctx " %s " (Ast.s_binop op));
             gen_operand e2;
         end;
    );

and gen_paren_tbinop ctx e =
    let ee = extract_expr e in
    match ee.eexpr with
    | TBinop _  ->
        gen_paren ctx [ee];
    | _ ->
        gen_value ctx ee

and gen_bitop ctx op e1 e2 =
    add_feature ctx "use._bitop";
    print ctx "_hx_bit.%s(" (match op with
        | Ast.OpXor  ->  "bxor"
        | Ast.OpAnd  ->  "band"
        | Ast.OpShl  ->  "lshift"
        | Ast.OpShr  ->  "arshift"
        | Ast.OpUShr ->  "rshift"
        | Ast.OpOr   ->  "bor"
        | _ -> "");
    gen_value ctx e1;
    spr ctx ",";
    gen_value ctx e2;
    spr ctx ")"



and gen_return ctx e eo wrap =
    if ctx.in_value <> None then unsupported e.epos;
    let open_ret () = if wrap then spr ctx "do return " else spr ctx "return " in
    let close_ret () = if wrap then spr ctx " end" in
    (match eo with
     | None ->
         if wrap then spr ctx "do return end"
         else spr ctx "return"
     | Some e ->
         (match e.eexpr with
          | TField (e2, ((FAnon tcf | FInstance (_,_,tcf)) as t)) when ((is_function_type tcf.cf_type) && (not(is_dot_access e2 t)))->
              (* See issue #6259 *)
              add_feature ctx "use._hx_bind";
              open_ret ();
              print ctx "_hx_bind(";
              gen_value ctx e2;
              spr ctx ",";
              gen_unconverted ctx e;
              spr ctx ")";
              close_ret ();
          | TBinop(OpAssign, e1, e2) ->
              gen_expr ctx e;
              if wrap then spr ctx " do return " else spr ctx " return ";
              gen_value ctx e1;
              close_ret ();
          | _ when needs_value_closure e ->
              (* return from each branch *)
              gen_block_element ctx (push_into_branches (fun e -> mk (TReturn (Some e)) t_dynamic e.epos) e)
          | _ ->
              open_ret ();
              gen_value ctx e;
              close_ret ());
    )

and gen_iife_assign ctx f =
    spr ctx "local _ = ";
    f();


and has_class ctx c =
    has_feature ctx "lua.Boot.getClass" && (c.cl_super <> None || c.cl_ordered_fields <> [] || c.cl_constructor <> None)

and has_prototype ctx c =
    c.cl_super <> None || (has_class ctx c) || List.exists (can_gen_class_field ctx) c.cl_ordered_fields

and can_gen_class_field ctx = function
    | { cf_expr = (None | Some { eexpr = TConst TNull }) } when not (has_feature ctx "Type.getInstanceFields") ->
        false
    | f ->
        is_physical_field f


let check_multireturn ctx c =
    match c with
    | _ when Meta.has Meta.MultiReturn c.cl_meta ->
        if not (has_class_flag c CExtern) then
            raise_typing_error "MultiReturns must be externs" c.cl_pos
        else if c.cl_ordered_statics <> [] then
            raise_typing_error "MultiReturns must not contain static fields" c.cl_pos
        else if (List.exists (fun cf -> match cf.cf_kind with Method _ -> true | _-> false) c.cl_ordered_fields) then
            raise_typing_error "MultiReturns must not contain methods" c.cl_pos;
    | {cl_super = Some(csup,_)} when Meta.has Meta.MultiReturn csup.cl_meta ->
        raise_typing_error "Cannot extend a MultiReturn" c.cl_pos
    | _ -> ()


let check_field_name c f =
    match f.cf_name with
    | "prototype" | "__proto__" | "constructor" | "__mt__" ->
        raise_typing_error ("The field name '" ^ f.cf_name ^ "'  is not allowed in Lua") (match f.cf_expr with None -> c.cl_pos | Some e -> e.epos);
    | _ -> ()

(* convert a.b.c to ["a"]["b"]["c"] *)
let path_to_brackets path =
    let parts = ExtString.String.nsplit path "." in
    "[\"" ^ (String.concat "\"][\"" parts) ^ "\"]"

let gen_class_static_field ctx c f =
    match f.cf_expr with
    | None | Some { eexpr = TConst TNull } when not (has_feature ctx "Type.getClassFields") ->
        ()
    | None when not (is_physical_field f) ->
        ()
    | None ->
        println ctx "%s%s = nil" (s_path ctx c.cl_path) (field f.cf_name);
    | Some e ->
        match e.eexpr with
        | TFunction _ ->
            let path = (s_path ctx c.cl_path) ^ (field f.cf_name) in
            let dot_path = (dot_path c.cl_path) ^ (static_field c f.cf_name) in
            ctx.id_counter <- 0;
            print ctx "%s = " path;
            gen_value ctx e;
            newline ctx;
            (match (get_exposed ctx dot_path f.cf_meta) with [s] -> (print ctx "_hx_exports%s = %s" (path_to_brackets s) path; newline ctx) | _ -> ());
        | _ ->
            ctx.statics <- (c,f,e) :: ctx.statics

let gen_class_field ctx c f =
    let p = s_path ctx c.cl_path in
    check_field_name c f;
    print ctx "%s.prototype%s" p (field f.cf_name);
    match f.cf_expr with
    | None ->
        println ctx "= nil;"
    | Some e ->
        ctx.id_counter <- 0;
        (match e.eexpr with
         | TFunction f2 ->
             with_function_scope ctx (fun () ->
                 print ctx " = function";
                 print ctx "(%s) " (String.concat "," ("self" ::(List.map lua_arg_name f2.tf_args)));
                 let fblock = fun_block ctx f2 e.epos in
                 (match fblock.eexpr with
                  | TBlock el ->
                      gen_func_block ctx e el;
                  |_ -> ());
                 println ctx "end");
             ctx.separator <- true;
         | _ ->
             gen_value ctx e;
             newline ctx;
        )

let generate_class___name__ ctx c =
    if has_feature ctx "lua.Boot.isClass" then begin
        let flat_path = s_path ctx c.cl_path in
        let dot_path = String.concat "." (List.map s_escape_lua (fst c.cl_path @ [snd c.cl_path])) in
        println ctx "%s.__name__ = \"%s\"" flat_path dot_path;
    end

let generate_class ctx c =
    ctx.current <- c;
    ctx.id_counter <- 0;
    (match c.cl_path with
     | [],"Function" -> raise_typing_error "This class redefines a native one" c.cl_pos
     | _ -> ());
    let p = s_path ctx c.cl_path in
    let hxClasses = has_feature ctx "Type.resolveClass" in
    newline ctx;
    print ctx "%s.new = " p;
    (match c.cl_kind with
     | KAbstractImpl _ ->
         (* abstract implementations only contain static members and don't need to have constructor functions *)
         print ctx "{}"; ctx.separator <- true
     | _ ->
         (match c.cl_constructor with
          | Some { cf_expr = Some e } ->
              (match e.eexpr with
               | TFunction f ->
                   with_function_scope ctx (fun () ->
                       print ctx "function(%s) " (String.concat "," (List.map lua_arg_name f.tf_args));
                       let fblock = fun_block ctx f e.epos in
                       (match fblock.eexpr with
                        | TBlock el ->
                            let bend = open_block ctx in
                            newline ctx;
                            if not (has_prototype ctx c) then
                                println ctx "local self = _hx_new()"
                            else
                                println ctx "local self = _hx_nsh(%s.__mt__)" p;
                            println ctx "%s.super(%s)" p (String.concat "," ("self" :: (List.map lua_arg_name f.tf_args)));
                            if p = "String" then println ctx "self = string";
                            spr ctx "return self";
                            bend(); newline ctx;
                            spr ctx "end"; newline ctx;
                            let bend = open_block ctx in
                            print ctx "%s.super = function(%s) " p (String.concat "," ("self" :: (List.map lua_arg_name f.tf_args)));
                            List.iter (gen_block_element ctx) el;
                            bend();
                            newline ctx;
                            spr ctx "end";
                        |_ -> ()));
                   ctx.separator <- true
               | _ -> gen_expr ctx e);
          | _ -> (print ctx "{}"); ctx.separator <- true)
    );
    newline ctx;

    (match (get_exposed ctx (dot_path c.cl_path) c.cl_meta) with [s] -> (print ctx "_hx_exports%s = %s" (path_to_brackets s) p; newline ctx) | _ -> ());

    if hxClasses then println ctx "_hxClasses[\"%s\"] = %s" (dot_path c.cl_path) p;
    generate_class___name__ ctx c;
    (match c.cl_implements with
     | [] -> ()
     | l ->
         println ctx "%s.__interfaces__ = {%s}" p (String.concat "," (List.map (fun (i,_) -> ctx.type_accessor (TClassDecl i)) l));
    );

    let gen_props props =
        String.concat "," (List.map (fun (p,v) -> p ^"=\""^v^"\"") props) in
    let has_property_reflection =
        (has_feature ctx "Reflect.getProperty") || (has_feature ctx "Reflect.setProperty") in

    if has_property_reflection then begin
        (match Codegen.get_properties c.cl_ordered_statics with
         | [] -> ()
         | props -> println ctx "%s.__properties__ = {%s}" p (gen_props props);
        );
    end;

    List.iter (gen_class_static_field ctx c) c.cl_ordered_statics;

    if (has_prototype ctx c) then begin
        println ctx "%s.prototype = _hx_e();" p;
        List.iter (fun f -> if can_gen_class_field ctx f then (gen_class_field ctx c f) ) c.cl_ordered_fields;
        if (has_class ctx c) then begin
            newline ctx;
            println ctx "%s.prototype.__class__ =  %s" p p;
        end;

        if has_property_reflection then begin
            let props = Codegen.get_properties c.cl_ordered_fields in
            (match c.cl_super with
             | _ when props = [] -> ()
             | _ ->
                 newline ctx;
                 println ctx "%s.prototype.__properties__ =  {%s}" p (gen_props props));
        end;
        (match c.cl_super with
         | None -> ()
         | Some (csup,_) ->
             let psup = ctx.type_accessor (TClassDecl csup) in
             println ctx "%s.__super__ = %s" p psup;
             println ctx "setmetatable(%s.prototype,{__index=%s.prototype})" p psup;
             (* Also use the __properties__  from the super class as the __index metatable *)
             if has_property_reflection && Codegen.has_properties csup then
                 println ctx "setmetatable(%s.prototype.__properties__,{__index=%s.prototype.__properties__})" p psup;
        );

        (* Create a metatable specific for this class *)
        println ctx "%s.__mt__ = _hx_mmt(%s.prototype)" p p;
    end

let generate_enum ctx e =
    let p = s_path ctx e.e_path in
    let ename = List.map s_escape_lua (fst e.e_path @ [snd e.e_path]) in

    (* Register enum in _hxClasses for reflection - different features need different metadata *)
    if has_feature ctx "Type.resolveEnum" then begin
        print ctx "_hxClasses[\"%s\"] = %s" (dot_path e.e_path) p; semicolon ctx; newline ctx;
    end;
    if has_feature ctx "lua.Boot.isEnum" then begin
        print ctx "_hxClasses[\"%s\"] = {" (dot_path e.e_path);
        print ctx " __ename__ = %s," (if has_feature ctx "Type.getEnumName" then "\"" ^ String.concat "." ename ^ "\"" else "true");
        spr ctx " __constructs__ = _hx_tab_array({";
        if (e.e_names <> []) then begin
            spr ctx "[0]=";
            spr ctx (String.concat "," (List.map (fun s -> Printf.sprintf "\"%s\"" s) e.e_names));
        end;
        print ctx "},%i)}" (List.length e.e_names);
        ctx.separator <- true;
        newline ctx;
    end;

    if has_feature ctx "Type.resolveEnum" || has_feature ctx "lua.Boot.isEnum" then
        print ctx "%s = _hxClasses[\"%s\"];" p (dot_path e.e_path);

    newline ctx;
    List.iter (fun n ->
        let f = PMap.find n e.e_constrs in
        print ctx "%s%s = " p (field f.ef_name);
        (match f.ef_type with
         | TFun (args,_) ->
             let count = List.length args in
             let sargs = String.concat "," (List.map (fun (n,_,_) -> ident n) args) in
             print ctx "function(%s) local _x = _hx_tab_array({[0]=\"%s\",%d,%s,__enum__=%s}, %i);" sargs f.ef_name f.ef_index sargs p (count + 2);
             if has_feature ctx "may_print_enum" then
                 (* _estr is the enum toString helper defined in the runtime *)
                 spr ctx " rawset(_x, 'toString', _estr);";
             spr ctx " return _x; end ";
             ctx.separator <- true;
         | _ ->
             println ctx "_hx_tab_array({[0]=\"%s\",%d,__enum__ = %s},2)" f.ef_name f.ef_index p;
             if has_feature ctx "may_print_enum" then begin
                 println ctx "rawset(%s%s, 'toString', _estr)" p (field f.ef_name);
             end;
        );
        newline ctx
    ) e.e_names;
    if has_feature ctx "Type.allEnums" then begin
        let ctors_without_args = List.filter (fun s ->
            let ef = PMap.find s e.e_constrs in
            match follow ef.ef_type with
            | TFun _ -> false
            | _ -> true
        ) e.e_names in
        print ctx "%s.__empty_constructs__ = " p;
        spr ctx "_hx_tab_array({";
        if ctors_without_args <> [] then
            begin
                spr ctx "[0] = ";
                print ctx "%s" (String.concat "," (List.map (fun s -> Printf.sprintf "%s.%s" p s) ctors_without_args));
            end;
        println ctx "}, %i)"  (List.length ctors_without_args);
    end

let generate_static ctx (c,f,e) =
    let dot_path = (dot_path c.cl_path) ^ (static_field c f.cf_name)
    and path = (s_path ctx c.cl_path) ^ (field f.cf_name) in
    print ctx "%s = " path;
    gen_value ctx e;
    semicolon ctx;
    newline ctx;
    (match (get_exposed ctx dot_path f.cf_meta) with [s] -> (print ctx "_hx_exports%s = %s" (path_to_brackets s) path; semicolon ctx) | _ -> ());
    newline ctx

let generate_enumMeta_fields ctx = function
    | TEnumDecl e -> begin
            let p = s_path ctx e.e_path in
            match Texpr.build_metadata ctx.com.basic (TEnumDecl e) with
            | None -> ()
            | Some e ->
                print ctx "%s.__meta__ = " p;
                gen_expr ctx e;
                newline ctx
        end
    | _ -> ()

let generate_require ctx path meta =
    let _, args, mp = Meta.get Meta.LuaRequire meta in
    let p = (s_path ctx path) in

    (match args with
     | [(EConst(String(module_name,_)),_)] ->
         print ctx "%s = _G.require(\"%s\")" p module_name
     | [(EConst(String(module_name,_)),_) ; (EConst(String(object_path,_)),_)] ->
         print ctx "%s = _G.require(\"%s\").%s" p module_name object_path
     | _ ->
		raise_typing_error "Unsupported @:luaRequire format" mp);

    newline ctx

let generate_type ctx = function
    | TClassDecl c ->
        (match TClass.get_cl_init c with
         | None -> ()
         | Some e ->
             ctx.inits <- e :: ctx.inits);
        let p = s_path ctx c.cl_path in
        (* A special case for Std because we do not want to generate it if it's empty. *)
        if p = "Std" && c.cl_ordered_statics = [] then
            ()
        else if (not (has_class_flag c CExtern)) && Meta.has Meta.LuaDotMethod c.cl_meta then
            raise_typing_error "LuaDotMethod is valid for externs only" c.cl_pos
        else if not (has_class_flag c CExtern) then
            generate_class ctx c;
        check_multireturn ctx c;
    | TEnumDecl e ->
        if not (has_enum_flag e EnExtern) then generate_enum ctx e
        else ();
    | TTypeDecl _ | TAbstractDecl _ -> ()

let gen_type_forward_decl ctx path =
    let p = s_path ctx path in
    if fst path = [] then spr ctx "local ";
    println ctx "%s = _hx_e()" p

let generate_type_forward ctx = function
    | TClassDecl c ->
        if not (has_class_flag c CExtern) then
            gen_type_forward_decl ctx c.cl_path
        else if Meta.has Meta.LuaRequire c.cl_meta && is_directly_used ctx.com c.cl_meta then
            generate_require ctx c.cl_path c.cl_meta
    | TEnumDecl e when has_enum_flag e EnExtern ->
        if Meta.has Meta.LuaRequire e.e_meta && is_directly_used ctx.com e.e_meta then
            generate_require ctx e.e_path e.e_meta;
    | TEnumDecl e ->
        gen_type_forward_decl ctx e.e_path;
    | TTypeDecl _ | TAbstractDecl _ -> ()

let alloc_ctx com =
    let smap =
		if com.debug || Gctx.defined com Define.SourceMap then
			Some {
				source_last_pos = { file = 0; line = 0; col = 0};
				print_comma = false;
				output_last_col = 0;
				output_current_col = 0;
				sources = DynArray.create();
				sources_hash = Hashtbl.create 0;
				mappings = Buffer.create 16;
				current_expr = None;
				last_file = None;
			}
		else
			None
	in
    let ctx = {
        com = com;
        buf = Buffer.create 16000;
        packages = Hashtbl.create 0;
        smap = smap;
        statics = [];
        inits = [];
        current = null_class;
        tabs = "";
        in_value = None;
        loop_ctx = default_loop_context;
        iife_assign = false;
        id_counter = 0;
        type_accessor = (fun _ -> Globals.die "" __LOC__);
        separator = false;
        lua_jit = Gctx.defined com Define.LuaJit;
        lua_vanilla = Gctx.defined com Define.LuaVanilla;
        lua_ver = (try
                float_of_string (Gctx.defined_value com Define.LuaVer)
            with | Not_found -> 5.2);
        declared_locals = Hashtbl.create 0;
        in_pcall = false;
        needs_sep = false;
    } in
    ctx.type_accessor <- (fun t ->
        let p = t_path t in
        match t with
        | TClassDecl c when (has_class_flag c CExtern) &&  not (Meta.has Meta.LuaRequire c.cl_meta)
            -> dot_path p
        | TEnumDecl e when has_enum_flag e EnExtern
            -> dot_path p
        | _ -> s_path ctx p);
    ctx


let transform_multireturn ctx = function
    | TClassDecl c ->
        let is_multireturn t =
            match follow t with
            | TInst (c, _) when Meta.has Meta.MultiReturn c.cl_meta -> true
            | _ -> false
        in
        let rec loop e =
            match e.eexpr with
            (*
                if we found a var declaration initialized by a multi-return call, mark it with @:multiReturn meta,
                so it will later be generated as multiple locals unpacking the value
            *)
            | TVar (v, Some ({ eexpr = TCall _ } as ecall)) when is_multireturn v.v_type ->
                v.v_meta <- (Meta.MultiReturn,[],v.v_pos) :: v.v_meta;
                let ecall = Type.map_expr loop ecall in
                { e with eexpr = TVar (v, Some ecall) }

            (* if we found a field access for the multi-return call, generate select call *)
            | TField ({ eexpr = TCall _ } as ecall, f) when is_multireturn ecall.etype ->
                let ecall = Type.map_expr loop ecall in
                mk_mr_select ctx.com.basic e ecall (field_name f)

            (* if we found a multi-return call used as a value, box it *)
            | TCall _ when is_multireturn e.etype ->
                let e = Type.map_expr loop e in
                mk_mr_box ctx e

            (* Don't bother wrapping multireturn function results if we don't use the return values *)
            | TBlock el ->
                let el2 = List.map (fun x ->
                    match x.eexpr with
                    | TCall (e2, el) when is_multireturn x.etype ->
                        mk (TCall (e2, List.map(fun x-> Type.map_expr loop x) el)) x.etype x.epos
                    | _ -> loop x) el in
                mk (TBlock el2) e.etype e.epos;


                (* if we found a field access for a multi-return local - that's fine, because it'll be generated as a local var *)
            | TField ({ eexpr = TLocal v}, _) when Meta.has Meta.MultiReturn v.v_meta ->
                e
            | TReturn Some(e2) ->
                if is_multireturn e2.etype then
                    raise_typing_error "You cannot return a multireturn type from a haxe function" e2.epos
                else
                    Type.map_expr loop e;
            (*
                if we found usage of local var we previously marked with @:multiReturn as a value itself,
                remove the @:multiReturn meta and add "box me" meta so it'll be boxed on var initialization
            *)
            | TLocal v when Meta.has Meta.MultiReturn v.v_meta ->
                v.v_meta <- List.filter (fun (m,_,_) -> m <> Meta.MultiReturn) v.v_meta;
                v.v_meta <- (Meta.Custom ":lua_mr_box", [], v.v_pos) :: v.v_meta;
                e

            | _ ->
                Type.map_expr loop e
        in
        let transform_field f =
            check_multireturn_param ctx f.cf_type f.cf_pos;
            match f.cf_expr with
            | Some e -> f.cf_expr <- Some (loop e);
            | _ -> ()
        in
        List.iter transform_field c.cl_ordered_fields;
        List.iter transform_field c.cl_ordered_statics;
        Option.may transform_field c.cl_constructor;
        (* Also transform __init__ expressions *)
        (match TClass.get_cl_init c with
         | Some e -> TClass.set_cl_init c (loop e)
         | None -> ());
    | _ -> ()

let generate com =
    let ctx = alloc_ctx com in

    Gctx.map_source_header com.defines (fun s -> print ctx "-- %s\n" s);

    if has_feature ctx "Class" || has_feature ctx "Type.getClassName" then add_feature ctx "lua.Boot.isClass";
    if has_feature ctx "Enum" || has_feature ctx "Type.getEnumName" then add_feature ctx "lua.Boot.isEnum";
    if has_feature ctx "lua.Lib.getModuleVarargs" then add_feature ctx "use._hx_module_varargs";

    let print_file path =
        let file_content = Std.input_file ~bin:true path in
        print ctx "%s\n" file_content;
    in

	let find_file f = (com.class_paths#find_file f).file in

    (* pre-declare base runtime globals as locals *)
    (* NOTE: _hx_array_mt must remain global — hx-lua-simdjson reads it from _G *)
    println ctx "local _hx_is_array, _hx_tab_array, _hx_print_class, _hx_print_enum, _hx_tostring, _hx_field_arr";

    (* base table-to-array helpers and metatables *)
    print_file (find_file "lua/_lua/_hx_tab_array.lua");

    (* table.new polyfill for LuaJit 2.0 or Lua < 5.5 *)
    if ctx.lua_ver < 5.5 then
        print_file (find_file "lua/_lua/_hx_table_new.lua");

    (* base lua "toString" functionality for haxe objects*)
    print_file (find_file "lua/_lua/_hx_tostring.lua");

    (* base lua metatables for prototypes, inheritance, etc. *)
    print_file (find_file "lua/_lua/_hx_anon.lua");

    (* Helpers for creating metatables from prototypes *)
    print_file (find_file "lua/_lua/_hx_objects.lua");

    (* base runtime class stubs for haxe value types (Int, Float, etc) *)
    print_file (find_file "lua/_lua/_hx_classes.lua");

    let include_files = List.rev com.include_files in
    List.iter (fun file ->
        match file with
        | path, "top" -> print_file path
        | _ -> ()
    ) include_files;

    let var_exports = (
        "_hx_exports",
        "_hx_exports or {}"
    ) in

    let exposed = List.concat (List.map (fun t ->
        match t with
        | TClassDecl c ->
            let path = dot_path c.cl_path in
            let class_exposed = get_exposed ctx path c.cl_meta in
            let static_exposed = List.map (fun f ->
                get_exposed ctx (path ^ static_field c f.cf_name) f.cf_meta
            ) c.cl_ordered_statics in
            List.concat (class_exposed :: static_exposed)
        | _ -> []
    ) com.types) in
    let anyExposed = exposed <> [] in
    let exportMap = ref (PMap.create String.compare) in
    let exposedObject = { os_name = ""; os_fields = [] } in
    let toplevelExposed = ref [] in
    List.iter (fun path -> (
            let parts = ExtString.String.nsplit path "." in
            let rec loop p pre = match p with
                | f :: g :: ls ->
                    let path = match pre with "" -> f | pre -> (pre ^ "." ^ f) in
                    if not (PMap.exists path !exportMap) then (
                        let elts = { os_name = f; os_fields = [] } in
                        exportMap := PMap.add path elts !exportMap;
                        let cobject = match pre with "" -> exposedObject | pre -> PMap.find pre !exportMap in
                        cobject.os_fields <- elts :: cobject.os_fields
                    );
                    loop (g :: ls) path;
                | f :: [] when pre = "" ->
                    toplevelExposed := f :: !toplevelExposed;
                | _ -> ()
            in loop parts "";
        )) exposed;


    if (anyExposed) then (
        print ctx "local %s = %s" (fst var_exports) (snd var_exports);
        ctx.separator <- true;
        newline ctx
    );

    let rec print_obj f root = (
        let path = root ^ (path_to_brackets f.os_name) in
        print ctx "%s = %s or _hx_e()" path path;
        ctx.separator <- true;
        newline ctx;
        concat ctx ";" (fun g -> print_obj g path) f.os_fields
    )
    in
    List.iter (fun f -> print_obj f "_hx_exports") exposedObject.os_fields;


    let vars = [] in
    (* let vars = (if has_feature ctx "Type.resolveClass" || has_feature ctx "Type.resolveEnum" then ("_hxClasses = " ^ "{}") :: vars else vars) in *)
    let vars = if has_feature ctx "may_print_enum"
        then ("_estr = function(self) return " ^ (ctx.type_accessor boot_class) ^ ".__string_rec(self,''); end") :: vars
        else vars in
    (match List.rev vars with
     | [] -> ()
     | vl ->
         print ctx "local %s" (String.concat ";" vl);
         ctx.separator <- true;
         newline ctx
    );

    println ctx "local _hx_c = {}";
    List.iter (generate_type_forward ctx) com.types; newline ctx;

    (* Generate some dummy placeholders for utility libs that may be required*)
    println ctx "local _hx_bind, _hx_bit, _hx_staticToInstance, _hx_funcToField, _hx_anonToField, _hx_print, _hx_apply_self, _hx_box_mr, _hx_bit_clamp, _hx_table, _hx_bit_raw, _hx_dyn_add, _hx_wrap_if_string_field, _hx_handle_error, _hx_luv";
    println ctx "local _hx_pcall_default = {};";
    println ctx "local _hx_pcall_break = {};";

    List.iter (transform_multireturn ctx) com.types;
    List.iter (generate_type ctx) com.types;

    (* If bit ops are manually imported include the haxe wrapper for them *)
    if has_feature ctx "use._bitop" then begin
        print_file (find_file "lua/_lua/_hx_bit.lua");
    end;

    (* integer clamping is always required, and will use bit ops if available *)
    print_file (find_file "lua/_lua/_hx_bit_clamp.lua");

    (* Array is required, always patch it *)
    println ctx "_hx_array_mt.__index = Array.prototype";
    newline ctx;

    (* Functions to support auto-run of libuv loop - skip in vanilla mode *)
    if not ctx.lua_vanilla then
        print_file (find_file "lua/_lua/_hx_luv.lua");

    let b = open_block ctx in
    (* Localize init variables inside a do-block *)
    println ctx "local _hx_static_init = function()";
    (* Generate static inits *)
    List.iter (gen_block_element ctx) (List.rev ctx.inits);
    (* Generate statics *)
    List.iter (generate_static ctx) (List.rev ctx.statics);
    b();
    newline ctx;
    println ctx "end";
    newline ctx;

    if has_feature ctx "use._hx_funcToField" || has_feature ctx "use._hx_anonToField" then
        print_file (find_file "lua/_lua/_hx_func_forms.lua");

    List.iter (fun (feature, path) ->
        if has_feature ctx feature then
            print_file (find_file path)
    ) [
        "use._hx_bind", "lua/_lua/_hx_bind.lua";
        "use._hx_staticToInstance", "lua/_lua/_hx_static_to_instance.lua";
        "Math.random", "lua/_lua/_hx_random_init.lua";
        "use._hx_print", "lua/_lua/_hx_print.lua";
        "use._hx_apply_self", "lua/_lua/_hx_apply_self.lua";
        "use._hx_box_mr", "lua/_lua/_hx_box_mr.lua";
        "use._hx_table", "lua/_lua/_hx_table.lua";
        "use._hx_wrap_if_string_field", "lua/_lua/_hx_wrap_if_string_field.lua";
        "use._hx_wrap_if_string_field_closure", "lua/_lua/_hx_wrap_if_string_field_closure.lua";
        "use._hx_dyn_add", "lua/_lua/_hx_dyn_add.lua";
        "use._hx_module_varargs", "lua/_lua/_hx_module_varargs.lua";
    ];

    print_file (find_file "lua/_lua/_hx_handle_error.lua");

    println ctx "_hx_static_init();";

    List.iter (generate_enumMeta_fields ctx) com.types;

    Option.may (fun e ->
        spr ctx "local success, err = _G.xpcall(";
            let main_block =
                if ctx.lua_vanilla then [e]
                else
                    let luv_run =
                        (* Runs libuv loop if needed *)
                        mk_lua_code ctx.com.basic "_hx_luv.run()" [] ctx.com.basic.tvoid Globals.null_pos
                    in
                    [e;luv_run]
            in
            let fn =
                {
                    tf_args = [];
                    tf_type = com.basic.tvoid;
                    tf_expr = mk (TBlock main_block) com.basic.tvoid e.epos;
                }
            in
            gen_value ctx { e with eexpr = TFunction fn; etype = TFun ([],com.basic.tvoid) };
        println ctx ", _hx_handle_error)";
        println ctx "if not success then _G.error(err) end";
    ) com.main.main_expr;

    if anyExposed then
        println ctx "return _hx_exports";

    (match ctx.smap with
    | Some smap -> write_mappings ctx.com smap ""
    | None -> try Sys.remove (com.file ^ ".map") with _ -> ());

    let ch = open_out_bin com.file in
    output_string ch (Buffer.contents ctx.buf);
    close_out ch
