(*
	The Haxe Compiler
	Copyright (C) 2005-2019  Haxe Foundation

	This program is free software; you can redistribute it and/or
	modify it under the terms of the GNU General Public License
	as published by the Free Software Foundation; either version 2
	of the License, or (at your option) any later version.

	This program is distributed in the hope that it will be useful,
	but WITHOUT ANY WARRANTY; without even the implied warranty of
	MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
	GNU General Public License for more details.

	You should have received a copy of the GNU General Public License
	along with this program; if not, write to the Free Software
	Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.
 *)

(*
	-D late-inline (#8942): the typer keeps calls to inline functions as plain calls (Calls.make_call),
	and this pass inlines them as the first filter. By then every @:generic instance has its concrete
	types.

	The typer still checks each call. It still inlines in var initializers and calls to local inline
	functions (see Calls.make_call). A call-site `inline f()` of a function not declared inline is
	marked with @:inline (mark_forced).

	The body inlined is the callee's cf_expr_unoptimized, which Filters.run saves before any filter
	runs, with its own calls inlined first (expand_func), as the typer would have. The callee's cf_expr
	may be halfway through its own filters on another domain, and inlining it would make the output
	depend on timing (#13239). A function is not inlined into its own body: that call stays a call,
	as when the typer cannot inline a function that is still being typed.
*)
open Globals
open Type

let enabled defines is_macro_context =
	(* not in the macro context: it runs no filters before Eval runs its code *)
	not is_macro_context && Define.defined defines Define.LateInline

let mark_forced call =
	mk (TMeta((Meta.Inline,[],null_pos),call)) call.etype call.epos

(* the expanded bodies, by the expression they were made from *)
module ExprTbl = Hashtbl.Make(struct
	type t = texpr
	let equal = (==)
	let hash e = Hashtbl.hash e.epos
end)

let expanded = ExprTbl.create 0
let expanded_mutex = Mutex.create ()

let clear () =
	Mutex.protect expanded_mutex (fun () -> ExprTbl.reset expanded)

type t = {
	scom : SafeCom.t;
	(* the functions being inlined or expanded, innermost first *)
	mutable stack : tclass_field list;
	(* how many calls were left because their function is on the stack *)
	mutable cuts : int;
}

let rec loop ctx e = match e.eexpr with
	| TMeta((Meta.Inline,_,_),({eexpr = TCall _} as call)) ->
		inline_call ctx call true
	| TCall _ ->
		inline_call ctx e false
	| _ ->
		Type.map_expr (loop ctx) e

(* A callee's body is expanded before it is inlined, as the typer inlined the calls in it when it
   typed it. An abstract method that calls another one changing `this` then changes `this` itself,
   and is inlined writing to the caller's value rather than to a copy (Int64's postIncrement). *)
and expand_func ctx cf fd =
	let src = fd.tf_expr in
	match Mutex.protect expanded_mutex (fun () -> ExprTbl.find_opt expanded src) with
	| Some fd ->
		fd
	| None ->
		let cuts = ctx.cuts in
		let stack = ctx.stack in
		ctx.stack <- cf :: stack;
		let e = loop ctx src in
		ctx.stack <- stack;
		let fd = if e == src then fd else {fd with tf_expr = e} in
		(* a body with a call cut short depends on the stack: not kept *)
		if ctx.cuts = cuts then Mutex.protect expanded_mutex (fun () -> ExprTbl.replace expanded src fd);
		fd

and inline_call ctx call forced =
	let e = Type.map_expr (loop ctx) call in
	match e.eexpr with
	| TCall({eexpr = TField(ethis,(FInstance(_,_,cf) | FStatic(_,cf) | FAnon cf as fa))} as ef,el) ->
		let co = match fa with FInstance(c,_,_) | FStatic(c,_) -> Some c | _ -> None in
		if not (forced || SafeCom.needs_inline ctx.scom co cf) then
			e
		else if List.memq cf ctx.stack then begin
			ctx.cuts <- ctx.cuts + 1;
			e
		end else begin match (match cf.cf_expr_unoptimized with None -> cf.cf_expr | eo -> eo) with
			| Some {eexpr = TFunction fd} ->
				let fd = expand_func ctx cf fd in
				let config = Inline.inline_config co cf el e.etype in
				let params = List.map (Optimizer.reduce_expression ctx.scom) el in
				(* the signature the typer unified the arguments with (an abstract's method leaves out `this`) *)
				let call_args = match follow ef.etype with
					| TFun(args,_) when List.length args <= List.length el ->
						let rec skip n el = if n = 0 then [] else match el with e :: el -> e.etype :: skip (n - 1) el | [] -> [] in
						skip (List.length el - List.length args) el @ List.map (fun (_,_,t) -> t) args
					| _ ->
						[]
				in
				Inline.type_inline (Inline.context_of_scom ctx.scom) cf fd ethis params e.etype config e.epos ~call_args (Typecore.is_forced_inline co cf)
			| _ ->
				e
		end
	| _ ->
		e

let run scom e =
	loop {scom; stack = [scom.SafeCom.curfield]; cuts = 0} e

(* the body of cf with its own calls inlined: what the typer would have inlined *)
let expand scom cf fd =
	expand_func {scom; stack = []; cuts = 0} cf fd
