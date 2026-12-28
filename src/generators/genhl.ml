(*
 * Copyright (C)2005-2015 Haxe Foundation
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
open Globals
open Ast
open Type
open Error
open Gctx
open Hlcode

(* compiler *)

(* A table of the generation context, read and grown by the domains
   generating classes in parallel: under its lock, with a cache of the keys
   already seen on each domain. *)
type ('a,'b) lookup = {
	arr : 'b DynArray.t;
	map : ('a, int) Hashtbl.t;
	lock : Mutex.t;
	(* its cache on the domains, for the context [stamp] *)
	slot : int;
	stamp : int;
}

(* not mutable, might be be shared *)
type method_capture = {
	c_map : (int, int) PMap.t;
	c_vars : tvar array;
	c_type : ttype;
	c_group : bool;
}

type allocator = {
	mutable a_all : int list;
	mutable a_hold : int list;
}

type lassign = {
	la_name : string index;
	la_vid : int;
	la_pos : int;
	mutable la_scope_end : int;
}

let make_assigns ?(sorted=false) l =
	let l = List.rev l in
	let l = if sorted then List.sort (fun a b -> a.la_pos - b.la_pos) l else l in
	LargeArray.of_list (List.map (fun a -> (a.la_name, a.la_pos, a.la_scope_end)) l)

type method_context = {
	mid : int;
	mregs : ttype DynArray.t;
	mops : opcode DynArray.t;
	mret : ttype;
	mdebug : Globals.pos DynArray.t;
	mvars : (int, int) Hashtbl.t;
	mhasthis : bool;
	mutable mdeclared : int list;
	mutable mallocs : (ttype, allocator) PMap.t;
	mutable mcaptured : method_capture;
	mutable mcontinues : (int -> unit) list;
	mutable mbreaks : (int -> unit) list;
	mutable mtrys : int;
	mutable mloop_trys : int;
	mutable mcaptreg : int;
	mutable mcurpos : Globals.pos;
	mutable massign : lassign list;
	(* lookup into massign by variable id, so we can set the scope end when the block closes *)
	mvar_assigns : (int, lassign) Hashtbl.t;
	mutable mlocal : string;
	mutable mlnames : (texpr * string) list;
	mutable mlcount : (string, int) Hashtbl.t;
}

type array_impl = {
	aall : tclass;
	abase : tclass;
	adyn : tclass;
	aobj : tclass;
	aui8 : tclass;
	aui16 : tclass;
	ai32 : tclass;
	af32 : tclass;
	af64 : tclass;
	ai64 : tclass option;
	aguid : tclass option;
}

type constval =
	| CString of string

(* The class being generated: what its generation emits, and the symbols it
   names after itself (local functions and method wrappers, numbered in the
   class), so that the generation of a class depends neither on the other
   classes nor on the order of the generation. *)
type gen_object = {
	g_path : path;
	g_funs : fundecl DynArray.t;
	(* the functions of the natives it declares *)
	g_natives : int DynArray.t;
	mutable g_warnings : (string * pos) list;
	mutable g_closures : int;
	mutable g_wrappers : ((ttype * ttype), int) PMap.t;
	mutable g_nwrappers : int;
}

module TypeKey = struct
	type t = string list
	let equal = (=)
	let hash = Hashtbl.hash
end

(* The symbols of the generation are the indexes of its tables (strings,
   ints, floats, bytes, functions by key, globals by name or constant value,
   debug files by name): a table only grows, and maps an index to the same key
   for the lifetime of the context, which the compilation server keeps with
   the generated classes while the declarations stay the same. The HL types
   are built once per context and hold symbols as well; the linker numbers the
   symbols in a canonical order. *)
type context = {
	com : Gctx.t;
	cglobals : (string, ttype) lookup;
	cstrings : (string, string) lookup;
	cbytes : (bytes, bytes) lookup;
	cfloats : (int64, float) lookup;
	cints : (int32, int32) lookup;
	cnatives : (string * int, (string index * string index * ttype * functable index)) lookup;
	cfids : (string * path, string * path) lookup;
	cconstants : (constval, (global * int array)) lookup;
	hl_ver : string;
	hl2 : bool;
	optimize : bool;
	w_null_compare : bool;
	overrides : (string * path, bool) Hashtbl.t;
	cached_types : (string list, ttype) Hashtbl.t;
	(* the types whose declaration changed since the previous generation of
	   the context: built again in the same records, which the objects kept
	   refer to *)
	stale_types : (string list, ttype) Hashtbl.t;
	mutable m : method_context;
	(* structures, by [anon_key], in the order of their creation *)
	anons_cache : (int, (tanon * ttype) list) Hashtbl.t;
	(* the virtuals of the structures, by id, in every compilation of the context *)
	anon_virtuals : (int, unit) Hashtbl.t;
	mutable rec_cache : (Type.t * ttype option ref) list;
	cached_tuples : (ttype list, ttype) PMap.t ref;
	mutable tstring : ttype;
	(* The HL types are built under [tlock] (one domain at a time, in
	   [cached_types], [anons_cache] and [virtuals]); a type is published, for
	   the domains reading without the lock, when the construction that created
	   it ends. *)
	tlock : Mutex.t;
	tpending : (unit -> unit) list ref;
	ptypes : (string list, ttype) Saturn.Htbl.t;
	panons : (int, (tanon * ttype) list) Saturn.Htbl.t;
	array_impl : array_impl;
	base_class : tclass;
	base_type : tclass;
	base_enum : tclass;
	core_type : tclass;
	core_enum : tclass;
	ref_abstract : tabstract;
	(* the files of the debug information, by name *)
	cdebug_files : (string, string) lookup;
	mutable ct_delayed : (unit -> unit) list;
	mutable ct_depth : int;
	virtuals : (int, virtual_proto list) Hashtbl.t;
	mutable virtuals_pending : (virtual_proto * (ttype -> unit)) list;
	mutable virtuals_depth : int;
	mutable virtuals_holders : ((ttype -> ttype) -> unit) list;
	(* the functions of the enum constructors, generated by the linker *)
	enum_ctors : (int, tenum * tenum_field) Hashtbl.t;
	(* the class being generated *)
	mutable cur : gen_object;
}

let compare_version v1 v2 =
	Semver.compare_version (Semver.parse_version v1) (Semver.parse_version v2)

(* --- *)

type access =
	| ANone
	| AGlobal of global
	| ALocal of tvar * reg
	| AStaticVar of global * ttype * field index
	| AStaticFun of fundecl index
	| AInstanceFun of texpr * fundecl index
	| AInstanceProto of texpr * field index
	| AInstanceField of texpr * field index * bool
	| AArray of reg * (ttype * ttype) * reg
	| ACArray of reg * ttype * reg
	| AVirtualMethod of texpr * field index
	| ADynamic of texpr * string index
	| AEnum of tenum * field index
	| ACaptured of field index

let is_to_string t =
	match follow t with
	| TFun([],r) -> (match follow r with TInst({ cl_path=[],"String" },[]) -> true | _ -> false)
	| _ -> false

let is_string = function
	| HObj { pname = "String"} -> true
	| _ -> false

let is_extern_field f =
	not (Type.is_physical_field f) || (match f.cf_kind with Method MethNormal -> List.exists (fun (m,_,_) -> m = Meta.HlNative) f.cf_meta | _ -> false) || has_class_field_flag f CfExtern

let check_extern_field c f p =
	if has_class_flag c CExtern && not (Meta.has Meta.HlNative f.cf_meta) then
		abort ("Unsupported extern field " ^ s_type_path c.cl_path ^ "." ^ f.cf_name) p

let is_array_class name =
	match name with
	| "hl.types.ArrayDyn" | "hl.types.ArrayBytes_Int" | "hl.types.ArrayBytes_Float" | "hl.types.ArrayObj"
	| "hl.types.ArrayBytes_hl_F32" | "hl.types.ArrayBytes_hl_UI16" | "hl.types.ArrayBytes_hl_UI8" | "hl.types.ArrayBytes_hl_I64"
	| "hl.types.ArrayBytes_hl_GUID"
		-> true
	| _ -> false

let is_array_type t =
	match t with
	| HObj p -> is_array_class p.pname
	| _ -> false

let max_pos e =
	let p = e.epos in
	{ p with pmin = p.pmax }

let to_utf8 str p =
	let u8 = try
		UTF8.validate str;
		str;
	with
		UTF8.Malformed_code ->
			(* ISO to utf8 *)
			let b = UTF8.Buf.create 0 in
			String.iter (fun c -> UTF8.Buf.add_char b (UCharExt.of_char c)) str;
			UTF8.Buf.contents b
	in
	let ccount = ref 0 in
	UTF8.iter (fun c ->
		let c = UCharExt.code c in
		if (c >= 0xD800 && c <= 0xDFFF) || c >= 0x110000 then abort "Invalid unicode char" p;
		incr ccount;
		if c >= 0x10000 then incr ccount;
	) u8;
	u8, !ccount

(* the warnings are emitted in the order of the types, after the generation *)
let warning ctx msg p =
	ctx.cur.g_warnings <- (msg,p) :: ctx.cur.g_warnings

(* the depth of the type lock held by this domain *)
let type_lock_depth = Domain.DLS.new_key (fun () -> ref 0)

(* [f ()] under the type lock; the types it created are published when the
   outermost section ends. A type is built without the typedefs being
   resolved around it, so that its content does not depend on where it is
   first reached. *)
let with_type_lock ctx f =
	let f () =
		let rec_cache = ctx.rec_cache in
		ctx.rec_cache <- [];
		Std.finally (fun () -> ctx.rec_cache <- rec_cache) f ()
	in
	let d = Domain.DLS.get type_lock_depth in
	if !d > 0 then f () else begin
		Mutex.lock ctx.tlock;
		d := 1;
		match f () with
		| v ->
			let l = !(ctx.tpending) in
			ctx.tpending := [];
			List.iter (fun f -> f ()) (List.rev l);
			d := 0;
			Mutex.unlock ctx.tlock;
			v
		| exception e ->
			ctx.tpending := [];
			d := 0;
			Mutex.unlock ctx.tlock;
			raise e
	end

(* a type whose declaration changed cannot be built again in its record (a
   class becomes an interface or a structure, or its virtual is shared) *)
exception Memo_rebuild

let take_stale ctx key =
	match Hashtbl.find_opt ctx.stale_types key with
	| Some t -> Hashtbl.remove ctx.stale_types key; Some t
	| None -> None

let reset_proto p =
	p.psuper <- None;
	p.pclassglobal <- None;
	p.pproto <- [||];
	p.pfields <- [||];
	p.pindex <- PMap.empty;
	p.pvirtuals <- [||];
	p.pfunctions <- PMap.empty;
	p.pnfields <- -1;
	p.pinterfaces <- PMap.empty;
	p.pbindings <- []

let publish tbl k v =
	if not (Saturn.Htbl.try_add tbl k v) then ignore (Saturn.Htbl.try_set tbl k v)

(* a class or enum type, created under the type lock *)
let cache_type ctx key t =
	Hashtbl.replace ctx.cached_types key t;
	ctx.tpending := (fun () -> publish ctx.ptypes key (Hashtbl.find ctx.cached_types key)) :: !(ctx.tpending)

let tuple_type ctx tl =
	with_type_lock ctx (fun () ->
		try
			PMap.find tl !(ctx.cached_tuples)
		with Not_found ->
			let ct = HEnum {
				eglobal = None;
				ename = "";
				eid = 0;
				efields = [|"",0,Array.of_list tl|];
				eparams = [||];
			} in
			ctx.cached_tuples := PMap.add tl ct !(ctx.cached_tuples);
			ct
	)

let context_stamp = Atomic.make 0

let new_lookup ~stamp ~slot () =
	{
		arr = DynArray.create();
		map = Hashtbl.create 0;
		lock = Mutex.create ();
		slot = slot;
		stamp = stamp;
	}

(* the caches of a domain: the keys of the tables of a context, and the files
   of a generation *)
type domain_caches = {
	mutable dc_stamp : int;
	mutable dc_tables : Obj.t array;
	mutable dc_gen : int;
	mutable dc_files : (string, Lexer.lexer_file) Hashtbl.t;
}

let lookup_slots = 9

let domain_caches = Domain.DLS.new_key (fun () -> { dc_stamp = -1; dc_tables = [||]; dc_gen = -1; dc_files = Hashtbl.create 0 })

let local_cache (l : ('a,'b) lookup) : ('a,int) Hashtbl.t =
	let dc = Domain.DLS.get domain_caches in
	if dc.dc_stamp <> l.stamp then begin
		dc.dc_stamp <- l.stamp;
		dc.dc_tables <- Array.init lookup_slots (fun _ -> Obj.repr (Hashtbl.create 0));
	end;
	Obj.obj dc.dc_tables.(l.slot)

let null_capture =
	{
		c_vars = [||];
		c_map = PMap.empty;
		c_type = HVoid;
		c_group = false;
	}

let lookup l v fb =
	let cache = local_cache l in
	match Hashtbl.find_opt cache v with
	| Some id -> id
	| None ->
		let id = Mutex.protect l.lock (fun () ->
			match Hashtbl.find_opt l.map v with
			| Some id -> id
			| None ->
				let id = DynArray.length l.arr in
				DynArray.add l.arr (Obj.magic 0);
				Hashtbl.add l.map v id;
				DynArray.set l.arr id (fb());
				id
		) in
		Hashtbl.add cache v id;
		id

let lookup_alloc l v =
	Mutex.protect l.lock (fun () ->
		let id = DynArray.length l.arr in
		DynArray.add l.arr v;
		id
	)

(* the value of an index, while the table may grow *)
let lookup_get l i =
	Mutex.protect l.lock (fun () -> DynArray.get l.arr i)

let method_context id t captured hasthis =
	{
		mid = id;
		mregs = DynArray.create();
		mops = DynArray.create();
		mvars = Hashtbl.create 0;
		mallocs = PMap.empty;
		mret = t;
		mbreaks = [];
		mdeclared = [];
		mcontinues = [];
		mhasthis = hasthis;
		mcaptured = captured;
		mtrys = 0;
		mloop_trys = 0;
		mcaptreg = 0;
		mdebug = DynArray.create();
		mcurpos = Globals.null_pos;
		massign = [];
		mvar_assigns = Hashtbl.create 0;
		mlocal = "";
		mlnames = [];
		mlcount = Hashtbl.create 0;
	}

let local_function_names e =
	let names = ref [] in
	let rec strip e = match e.eexpr with
		| TCast (e,None) | TMeta (_,e) | TParenthesis e -> strip e
		| _ -> e
	in
	let rec name_of e = match (strip e).eexpr with
		| TLocal v -> v.v_name
		| TField (_,fa) -> field_name fa
		| TTypeExpr t -> snd (t_path t)
		| TCall (e,_) | TArray (e,_) -> name_of e
		| _ -> ""
	in
	let add e n =
		let e = strip e in
		match e.eexpr with
		| TFunction _ when not (List.exists (fun (e2,_) -> e2 == e) !names) -> names := (e,n) :: !names
		| _ -> ()
	in
	let rec loop e =
		(match e.eexpr with
		| TVar (v,Some e) -> add e v.v_name
		| TBinop ((OpAssign | OpAssignOp _),e1,e2) -> add e2 (name_of e1)
		| TCall (c,el) -> List.iter (fun e -> add e (name_of c)) el
		| TNew (c,_,el) -> List.iter (fun e -> add e (snd c.cl_path)) el
		| TObjectDecl fl -> List.iter (fun ((n,_,_),e) -> add e n) fl
		| TReturn (Some e) -> add e "return"
		| _ -> ());
		Type.iter loop e
	in
	loop e;
	!names

let field_name c f =
	s_type_path c.cl_path ^ ":" ^ f.cf_name

let efield_name e f =
	s_type_path e.e_path ^ ":" ^ f.ef_name

let global_type ctx g =
	lookup_get ctx.cglobals g

(* Whether two structures convert to the same HL type: equality on what
   [to_type] reads (field names, kinds and types, declarations by path, type
   parameters physically for their constraints), not on positions nor
   metadata. A structure written at several places is one type. *)
let same_anon (a : tanon) (b : tanon) =
	let assumed = ref [] in
	let rec norm t = match t with
		| TMono { tm_type = Some t } -> norm t
		| TLazy f -> norm (lazy_type f)
		| _ -> t
	in
	let rec ty t1 t2 =
		t1 == t2 ||
		let t1 = norm t1 and t2 = norm t2 in
		t1 == t2 ||
		match t1, t2 with
		| TMono _, TMono _ | TDynamic _, TDynamic _ -> true
		| TInst (c1,l1), TInst (c2,l2) ->
			(match c1.cl_kind, c2.cl_kind with
			| (KTypeParameter _ | KExpr _), _ | _, (KTypeParameter _ | KExpr _) -> c1 == c2
			| _ -> c1.cl_path = c2.cl_path) && params l1 l2
		| TEnum (e1,l1), TEnum (e2,l2) -> e1.e_path = e2.e_path && params l1 l2
		| TType (d1,l1), TType (d2,l2) -> d1.t_path = d2.t_path && params l1 l2
		| TAbstract (a1,l1), TAbstract (a2,l2) -> a1.a_path = a2.a_path && params l1 l2
		| TFun (args1,r1), TFun (args2,r2) ->
			(try List.for_all2 (fun (_,o1,t1) (_,o2,t2) -> o1 = o2 && ty t1 t2) args1 args2 with Invalid_argument _ -> false) && ty r1 r2
		| TAnon a1, TAnon a2 -> anon a1 a2
		| _ -> false
	and params l1 l2 = try List.for_all2 ty l1 l2 with Invalid_argument _ -> false
	and anon a1 a2 =
		a1 == a2 || List.exists (fun (x,y) -> x == a1 && y == a2) !assumed ||
		(match !(a1.a_status), !(a2.a_status) with
		| ClassStatics c1, ClassStatics c2 -> c1.cl_path = c2.cl_path
		| EnumStatics e1, EnumStatics e2 -> e1.e_path = e2.e_path
		| (ClassStatics _ | EnumStatics _), _ | _, (ClassStatics _ | EnumStatics _) -> false
		| _ ->
			let method_kind cf = match cf.cf_kind with Method (MethNormal | MethInline) -> true | _ -> false in
			assumed := (a1,a2) :: !assumed;
			PMap.fold (fun _ n -> n + 1) a1.a_fields 0 = PMap.fold (fun _ n -> n + 1) a2.a_fields 0 &&
			PMap.foldi (fun name cf1 acc -> acc && match PMap.find name a2.a_fields with
				| cf2 -> method_kind cf1 = method_kind cf2 && ty cf1.cf_type cf2.cf_type
				| exception Not_found -> false
			) a1.a_fields true)
	in
	anon a b

(* a hash of the fields of a structure (names and the head of their types),
   compatible with [same_anon] *)
let anon_key (a : tanon) =
	let rec head t = match t with
		| TMono { tm_type = Some t } -> head t
		| TLazy f -> head (lazy_type f)
		| TInst (c,_) -> Hashtbl.hash c.cl_path
		| TEnum (e,_) -> Hashtbl.hash e.e_path
		| TType (d,_) -> Hashtbl.hash d.t_path
		| TAbstract (a,_) -> Hashtbl.hash a.a_path
		| TFun (args,_) -> 1 + List.length args
		| TAnon _ -> 0
		| TMono _ | TDynamic _ -> -1
	in
	PMap.foldi (fun n cf h -> (h * 65599 + Hashtbl.hash n * 31 + head cf.cf_type) land max_int) a.a_fields 0

(* the type of the first structure of [l] that is the same as [a] *)
let find_anon l a =
	List.find_map (fun (a',t) -> if same_anon a a' then Some t else None) l

let is_overridden ctx c f =
	Hashtbl.mem ctx.overrides (f.cf_name,c.cl_path)

let alloc_float ctx f =
	(* bits keep 0. and -0. apart *)
	lookup ctx.cfloats (Int64.bits_of_float f) (fun() -> f)

let alloc_i32 ctx i =
	lookup ctx.cints i (fun() -> i)

let alloc_string ctx s =
	lookup ctx.cstrings s (fun() -> s)

let alloc_bytes ctx s =
	lookup ctx.cbytes s (fun() -> s)

let array_class ctx t =
	match t with
	| HI32 ->
		ctx.array_impl.ai32
	| HUI16 ->
		ctx.array_impl.aui16
	| HUI8 ->
		ctx.array_impl.aui8
	| HF32 ->
		ctx.array_impl.af32
	| HF64 ->
		ctx.array_impl.af64
	| HI64 ->
		begin match ctx.array_impl.ai64 with
		| None -> die "" __LOC__
		| Some c -> c
		end
	| HGUID ->
		begin match ctx.array_impl.aguid with
		| None -> die "" __LOC__
		| Some c -> c
		end
	| HDyn ->
		ctx.array_impl.adyn
	| _ ->
		ctx.array_impl.aobj

let member_fun c t =
	match follow t with
	| TFun (args, ret) -> TFun (("this",false,TInst(c,[])) :: args, ret)
	| _ -> die "" __LOC__

let rec unsigned t =
	match follow t with
	| TAbstract ({ a_path = ["haxe"],"UInt32" },_) -> true
	| TAbstract (a,pl) -> unsigned (Abstract.get_underlying_type a pl)
	| _ -> false

let unsigned_op e1 e2 =
	let is_unsigned e =
		match e.eexpr with
		| TConst (TInt _) -> true
		| _ -> unsigned e.etype
	in
	is_unsigned e1 && is_unsigned e2

let rec get_const e =
	match e.eexpr with
	| TConst c -> c
	| TParenthesis e | TCast (e,_) -> get_const e
	| _ -> abort "Should be a constant" e.epos

let set_curpos ctx p =
	ctx.m.mcurpos <- p

(* the generation being done, for the caches of the domains *)
let generation_stamp = Atomic.make 0

(* [Lexer.get_error_line], the files being found once by each domain (without
   the lock of the table of the files) *)
let error_line p =
	let dc = Domain.DLS.get domain_caches in
	let gen = Atomic.get generation_stamp in
	if dc.dc_gen <> gen then begin
		dc.dc_gen <- gen;
		dc.dc_files <- Hashtbl.create 0;
	end;
	let file = match Hashtbl.find_opt dc.dc_files p.pfile with
		| Some f -> f
		| None ->
			let f = Lexer.find_file p.pfile in
			Hashtbl.add dc.dc_files p.pfile f;
			f
	in
	fst (Lexer.find_line p.pmin file)

(* the debug information of the instructions of a function: their file (a
   symbol, by name) and line, and the position starting the line *)
let make_debug ctx arr =
	let pos = ref null_debug in
	let first = ref true in
	let cur_file = ref (-1) in
	let cur_line = ref 0 in
	let cur = ref Globals.null_pos in
	let out = Array.make (DynArray.length arr) null_debug in
	for i = 0 to DynArray.length arr - 1 do
		let p = DynArray.unsafe_get arr i in
		if !first || p != !cur then begin
			let file = if not !first && p.pfile == (!cur).pfile then !cur_file else lookup ctx.cdebug_files p.pfile (fun() -> p.pfile) in
			let line = error_line p in
			if line <> !cur_line || file <> !cur_file then begin
				cur_file := file;
				cur_line := line;
				pos := (file,line,p);
			end;
			cur := p;
			first := false;
		end;
		Array.unsafe_set out i !pos
	done;
	out

(* the path of a debug file in the output *)
let debug_file_path com file =
	match Gctx.defined com Define.AbsolutePath with
	| true -> if Filename.is_relative file then Filename.concat (Sys.getcwd ()) file else file
	| false -> com.class_paths#relative_path file

let fake_tnull =
	{null_abstract with
		a_path = [],"Null";
		a_params = [mk_type_param null_class TPHType None None];
	}

let is_excluded c =
	has_class_flag c CExcluded && not (has_class_flag c CInterface)

let get_rec_cache ctx t none_callback not_found_callback =
	let rec loop retried l =
		match l with
		| [] ->
			let tref = ref None in
			ctx.rec_cache <- (t,tref) :: ctx.rec_cache;
			let t = not_found_callback tref in
			ctx.rec_cache <- List.tl ctx.rec_cache;
			t
		| (t',r) :: l ->
			if not (fast_eq t' t) then loop retried l else
			(* Note from Simon: This is unlikely to be the "correct" fix. What this really does is ignore a singular `ref None` lookup
			   and ultimately (once hitting the `| [] -> ` case above) go through the `not_found_callback`, at which point two entries
			   with the same `t` key exists in `ctx.rec_cache`. This is not a robust solution to a recursive data problem, but at the
			   moment it is unclear how to reproduce any actual issue from this. *)
			match !r with
			| Some t -> t
			| None -> if retried then none_callback() else loop true l
	in
	loop false ctx.rec_cache

let begin_virtual ?(vp=mk_virtual()) ctx on_replace =
	ctx.virtuals_pending <- (vp,on_replace) :: ctx.virtuals_pending;
	ctx.virtuals_depth <- ctx.virtuals_depth + 1;
	vp

let rec subst_virtuals repl t =
	match t with
	| HVirtual v -> (try HVirtual (List.assq v repl) with Not_found -> t)
	| HFun (args,ret) -> HFun (List.map (subst_virtuals repl) args, subst_virtuals repl ret)
	| HMethod (args,ret) -> HMethod (List.map (subst_virtuals repl) args, subst_virtuals repl ret)
	| HNull t -> HNull (subst_virtuals repl t)
	| HRef t -> HRef (subst_virtuals repl t)
	| HArray t -> HArray (subst_virtuals repl t)
	| HPacked t -> HPacked (subst_virtuals repl t)
	| _ -> t

(* [f] updates a type created while virtuals are pending, when some of them are merged *)
let hold_virtuals ctx f =
	if ctx.virtuals_depth > 0 then ctx.virtuals_holders <- f :: ctx.virtuals_holders

let subst_proto subst p =
	p.pfields <- Array.map (fun (n,s,t) -> n, s, subst t) p.pfields;
	p.pindex <- PMap.map (fun (i,t) -> i, subst t) p.pindex;
	p.pinterfaces <- PMap.foldi (fun t i acc -> PMap.add (subst t) i acc) p.pinterfaces PMap.empty

let virtual_key v =
	Array.fold_left (fun h (n,_,_) -> h * 31 + Hashtbl.hash n) 0 v.vfields

(*
	Structurally equal virtuals are merged into a single one, so they can be compared physically.
	This is done once the outermost virtual is complete, since recursive ones are only known then.
	The virtuals that are merged are replaced in the types created meanwhile.
*)
let end_virtual ctx vp =
	ctx.virtuals_depth <- ctx.virtuals_depth - 1;
	if ctx.virtuals_depth > 0 then HVirtual vp else begin
		let pending = List.rev ctx.virtuals_pending in
		let holders = ctx.virtuals_holders in
		ctx.virtuals_pending <- [];
		ctx.virtuals_holders <- [];
		let repl = List.fold_left (fun repl (v,on_replace) ->
			let key = virtual_key v in
			let bucket = try Hashtbl.find ctx.virtuals key with Not_found -> [] in
			match List.find_opt (fun c -> tsame (HVirtual v) (HVirtual c)) bucket with
			| Some c ->
				on_replace (HVirtual c);
				(v,c) :: repl
			| None ->
				Hashtbl.replace ctx.virtuals key (v :: bucket);
				repl
		) [] pending in
		match repl with
		| [] -> HVirtual vp
		| _ ->
			let subst = subst_virtuals repl in
			List.iter (fun (v,_) ->
				if not (List.mem_assq v repl) then v.vfields <- Array.map (fun (n,i,t) -> n, i, subst t) v.vfields
			) pending;
			List.iter (fun f -> f subst) holders;
			HVirtual (try List.assq vp repl with Not_found -> vp)
	end

let rec to_type ?tref ctx t =
	match t with
	| TMono r ->
		(match r.tm_type with
		| None -> HDyn
		| Some t -> to_type ?tref ctx t)
	| TType (td,tl) ->
		get_rec_cache ctx t
			(fun() -> HDyn)
			(fun tref -> to_type ~tref ctx (apply_typedef td tl))
	| TLazy f ->
		to_type ?tref ctx (lazy_type f)
	| TFun (args, ret) ->
		HFun (List.map (fun (_,o,t) ->
			let pt = to_type ctx t in
			if o && not (is_nullable pt) then HRef pt else pt
		) args, to_type ctx ret)
	| TAnon a when (match !(a.a_status) with ClassStatics _ | EnumStatics _ -> true | _ -> false) ->
		(match !(a.a_status) with
		| ClassStatics c ->
			class_type ctx c (extract_param_types c.cl_params) true
		| EnumStatics e ->
			enum_class ctx e
		| _ -> die "" __LOC__)
	| TAnon a ->
		if PMap.is_empty a.a_fields then HDyn else
		let key = anon_key a in
		(match (match Saturn.Htbl.find_opt ctx.panons key with Some l -> find_anon l a | None -> None) with
		| Some t -> t
		| None ->
		with_type_lock ctx (fun () ->
		let l = try Hashtbl.find ctx.anons_cache key with Not_found -> [] in
		match find_anon l a with
		| Some t -> t
		| None ->
			let vp = begin_virtual ctx (fun t ->
				(match t with HVirtual v -> Hashtbl.replace ctx.anon_virtuals v.vid () | _ -> ());
				Hashtbl.replace ctx.anons_cache key (List.map (fun (a',t') -> a', if a' == a then t else t') (Hashtbl.find ctx.anons_cache key))
			) in
			let t = HVirtual vp in
			(match tref with
			| None -> ()
			| Some r -> r := Some t);
			Hashtbl.replace ctx.anon_virtuals vp.vid ();
			Hashtbl.replace ctx.anons_cache key (l @ [a,t]);
			ctx.tpending := (fun () -> publish ctx.panons key (Hashtbl.find ctx.anons_cache key)) :: !(ctx.tpending);
			let fields = PMap.fold (fun cf acc -> cfield_type ctx cf :: acc) a.a_fields [] in
			let fields = List.sort (fun (n1,_,_) (n2,_,_) -> compare n1 n2) fields in
			vp.vfields <- Array.of_list fields;
			Array.iteri (fun i (n,_,_) -> vp.vindex <- PMap.add n i vp.vindex) vp.vfields;
			end_virtual ctx vp
		))
	| TDynamic _ ->
		HDyn
	| TEnum (e,_) ->
		enum_type ~tref ctx e
	| TInst ({ cl_path = ["hl"],"Abstract" },[TInst({ cl_kind = KExpr (EConst (String(name,_)),_) },_)]) ->
		HAbstract (name, alloc_string ctx name)
	| TInst (c,pl) ->
		(match c.cl_kind with
		| KTypeParameter ttp ->
			let rec loop = function
				| [] -> HDyn
				| t :: tl ->
					match follow (apply_params c.cl_params pl t) with
					| TInst (c,_) as t when not (has_class_flag c CInterface) -> to_type ?tref ctx t
					| _ -> loop tl
			in
			loop (get_constraints ttp)
		| _ -> class_type ~tref ctx c pl false)
	| TAbstract ({a_path = [],"Null"},[t1]) ->
		let t = to_type ?tref ctx t1 in
		if not (is_nullable t) && t <> HVoid then HNull t else t
	| TAbstract (a,pl) ->
		if Meta.has Meta.CoreType a.a_meta then
			(match a.a_path with
			| [], "Void" -> HVoid
			| [], "Int" | ["haxe"], "UInt32" -> HI32
			| [], "Float" -> HF64
			| [], "Single" -> HF32
			| [], "Bool" -> HBool
			| [], "Dynamic" -> HDyn
			| [], "Class" ->
				class_type ctx ctx.base_class [] false
			| [], "Enum" ->
				class_type ctx ctx.base_type [] false
			| [], "EnumValue" -> HDyn
			| ["hl"], "Ref" -> HRef (to_type ctx (List.hd pl))
			| ["hl"], ("Bytes" | "BytesAccess") -> HBytes
			| ["hl"], "Type" -> HType
			| ["hl"], "UI16" -> HUI16
			| ["hl"], "UI8" -> HUI8
			| ["hl"], "I64" -> HI64
			| ["hl"], "GUID" -> HGUID
			| ["hl"], "NativeArray" -> HArray (to_type ctx (List.hd pl))
			| ["haxe";"macro"], "Position" -> HAbstract ("macro_pos", alloc_string ctx "macro_pos")
			| ["haxe";"coro"], "Coroutine" ->
				begin match pl with
				| [TFun(args,ret)] ->
					let args,ret = Common.expand_coro_type ctx.com.basic args ret in
					to_type ctx (TFun(args,ret))
				| _ ->
					die "" __LOC__
				end
			| _ -> failwith ("Unknown core type " ^ s_type_path a.a_path))
		else
			get_rec_cache ctx t
				(fun() -> HDyn)
				(fun tref -> to_type ~tref ctx (Abstract.get_underlying_type a pl))

and resolve_class ctx c pl statics =
	match c.cl_path, pl with
	| ([],"Array"), [t] ->
		if statics then ctx.array_impl.abase else array_class ctx (to_type ctx t)
	| ([],"Array"), [] ->
		die "" __LOC__
	| _ ->
		c

and cfield_type ctx cf =
	let t = to_type ctx cf.cf_type in
	let t = (match cf.cf_kind, t with
		| Method (MethNormal|MethInline), HFun (args,ret) -> HMethod (args,ret)
		| _ -> t
	) in
	(cf.cf_name,alloc_string ctx cf.cf_name,t)

and field_type ctx f p =
	match f with
	| FInstance (c,pl,f) | FClosure (Some (c,pl),f) ->
		let creal = resolve_class ctx c pl false in
		let rec loop c =
			try
				let cf = PMap.find f.cf_name c.cl_fields in
				if cf.cf_kind = Method MethDynamic && has_class_field_flag cf CfOverride then raise Not_found;
				cf
			with Not_found ->
				match c.cl_super with
				| Some (csup,_) -> loop csup
				| None -> abort (s_type_path creal.cl_path ^ " is missing field " ^ f.cf_name) p
		in
		(loop creal).cf_type
	| FStatic (_,f) | FAnon f | FClosure (_,f) -> f.cf_type
	| FDynamic _ -> t_dynamic
	| FEnum (_,f) -> f.ef_type

and real_type ctx e =
	let rec loop e =
		match e.eexpr with
		| TField (_,f) ->
			let ft = field_type ctx f e.epos in
			(match ft, e.etype with
			| TFun (args,ret), TFun (args2,_) ->
				TFun (List.map2 (fun ((name,opt,t) as a) ((_,_,t2) as a2) ->
					match t, t2 with
					(*
						Handle function variance:
						If we have type parameters which are function types, we need to keep the functions
						because we might need to insert a cast to coerce Void->Bool to Void->Dynamic for instance.
					*)
					| TInst ({cl_kind=KTypeParameter _},_), TFun _ -> a2
					(*
						If we have a number, it is more accurate to cast it to the type parameter before wrapping it as dynamic
						Ignore dynamic method (#7166)
					*)
					| TInst ({cl_kind=KTypeParameter _},_), t when is_number (to_type ctx t) && (match f with FInstance (_,_,{ cf_kind = Var _ | Method MethDynamic }) -> false | _ -> true) ->
						(name, opt, TAbstract (fake_tnull,[t]))
					| _ ->
						a
				) args args2, ret)
			| _ -> ft)
		| TLocal v -> v.v_type
		| TParenthesis e -> loop e
		| TArray (arr,_) ->
			let rec loop t =
				match follow t with
				| TInst({ cl_path = [],"Array" },[t]) -> t
				| TAbstract (a,pl) -> loop (Abstract.get_underlying_type a pl)
				| _ -> t_dynamic
			in
			loop arr.etype
		| _ -> e.etype
	in
	to_type ctx (loop e)

and class_type ?(tref=None) ctx c pl statics =
	let c = if (has_class_flag c CExtern) then resolve_class ctx c pl statics else c in
	let key_path = (if statics then "$" ^ snd c.cl_path else snd c.cl_path) :: fst c.cl_path in
	match Saturn.Htbl.find_opt ctx.ptypes key_path with
	| Some t -> t
	| None -> with_type_lock ctx (fun () -> class_type_locked tref ctx c statics key_path)

and class_type_locked tref ctx c statics key_path =
	try
		Hashtbl.find ctx.cached_types key_path
	with Not_found when (has_class_flag c CInterface) && not statics ->
		let vp = match take_stale ctx key_path with
			| Some (HVirtual vp) ->
				vp.vfields <- [||];
				vp.vindex <- PMap.empty;
				(* the objects kept refer to this record *)
				begin_virtual ~vp ctx (fun _ -> raise Memo_rebuild)
			| Some _ -> raise Memo_rebuild
			| None -> begin_virtual ctx (fun t -> Hashtbl.replace ctx.cached_types key_path t)
		in
		let t = HVirtual vp in
		cache_type ctx key_path t;
		let rec loop c =
			let rec concat_uniq fields pfields =
				match pfields with
				| (n,_,_) as pf::pfl -> if List.exists (fun (n1,_,_) -> n1 = n) fields then concat_uniq fields pfl else concat_uniq (pf::fields) pfl
				| [] -> fields
			in
			let pfields = List.fold_left (fun acc (i,_) -> loop i @ acc) [] c.cl_implements in
			let fields = PMap.fold (fun cf acc -> cfield_type ctx cf :: acc) c.cl_fields [] in
			concat_uniq fields pfields
		in
		let fields = loop c in
		let fields = List.sort (fun (n1,_,_) (n2,_,_) -> compare n1 n2) fields in
		vp.vfields <- Array.of_list fields;
		Array.iteri (fun i (n,_,_) -> vp.vindex <- PMap.add n i vp.vindex) vp.vfields;
		end_virtual ctx vp
	| Not_found ->
		let pname = s_type_path (List.tl key_path, List.hd key_path) in
		let is_struct_class = Meta.has Meta.Struct c.cl_meta && not statics in
		let p, t = match take_stale ctx key_path with
			| Some ((HObj p | HStruct p) as t) when is_struct t = is_struct_class ->
				reset_proto p;
				p, t
			| Some _ -> raise Memo_rebuild
			| None ->
				let p = {
					pname = pname;
					pid = alloc_string ctx pname;
					psuper = None;
					pclassglobal = None;
					pproto = [||];
					pfields = [||];
					pindex = PMap.empty;
					pvirtuals = [||];
					pfunctions = PMap.empty;
					pnfields = -1;
					pinterfaces = PMap.empty;
					pbindings = [];
				} in
				p, (if is_struct_class then HStruct p else HObj p)
		in
		hold_virtuals ctx (fun subst -> subst_proto subst p);
		(match tref with
		| None -> ()
		| Some r -> r := Some t);
		ctx.ct_depth <- ctx.ct_depth + 1;
		cache_type ctx key_path t;
		if c.cl_path = ([],"Array") then die "" __LOC__;
		if c == ctx.base_class then begin
			if statics then die "" __LOC__;
			p.pnfields <- 1;
		end;
		let tsup = (match c.cl_super with
			| Some (csup,pl) when not statics -> Some (class_type ctx csup [] statics)
			| _ -> if statics then Some (class_type ctx ctx.base_class [] false) else None
		) in
		let start_field, virtuals = (match tsup with
			| None -> 0, [||]
			| Some ((HObj psup | HStruct psup) as pt) ->
				if is_struct t <> is_struct pt then abort (if is_struct t then "Struct cannot extend a not struct class" else "Class cannot extend a struct") c.cl_pos;
				if psup.pnfields < 0 then die "" __LOC__;
				p.psuper <- Some psup;
				psup.pnfields, psup.pvirtuals
			| _ -> die "" __LOC__
		) in
		let fa = DynArray.create() and pa = DynArray.create() and virtuals = DynArray.of_array virtuals in
		let add_field name get_t =
			let fid = DynArray.length fa + start_field in
			let str = alloc_string ctx name in
			p.pindex <- PMap.add name (fid, HVoid) p.pindex;
			DynArray.add fa (name, str, HVoid);
			ctx.ct_delayed <- (fun() ->
				let t = get_t() in
				p.pindex <- PMap.add name (fid, t) p.pindex;
				Array.set p.pfields (fid - start_field) (name, str, t);
			) :: ctx.ct_delayed;
			fid
		in
		if not (has_class_flag c CExtern) then List.iter (fun f ->
			if is_extern_field f || (statics && f.cf_name = "__meta__") then () else
			let fid = (match f.cf_kind with
			| Method m when m <> MethDynamic && not statics ->
				let g = alloc_fid ctx c f in
				p.pfunctions <- PMap.add f.cf_name g p.pfunctions;
				let virt = if has_class_field_flag f CfOverride then
					let vid = (try -(fst (get_index f.cf_name p))-1 with Not_found -> die "" __LOC__) in
					DynArray.set virtuals vid g;
					Some vid
				else if is_overridden ctx c f then begin
					let vid = DynArray.length virtuals in
					DynArray.add virtuals g;
					p.pindex <- PMap.add f.cf_name (-vid-1,HVoid) p.pindex;
					Some vid
				end else
					None
				in
				DynArray.add pa { fname = f.cf_name; fid = alloc_string ctx f.cf_name; fmethod = g; fvirtual = virt; };
				None
			| Method MethDynamic when has_class_field_flag f CfOverride ->
				Some (try fst (get_index f.cf_name p) with Not_found -> die "" __LOC__)
			| _ ->
				let fid = add_field f.cf_name (fun() ->
					let t = to_type ctx f.cf_type in
					if has_meta (Meta.Custom ":packed") f.cf_meta then begin
						(match t with HStruct _ -> () | _ -> abort "Packed field should be struct" f.cf_pos);
						HPacked t
					end else t
				) in
				Some fid
			) in
			match f.cf_kind, f.cf_expr, fid with
			| Method _, Some _, Some fid -> p.pbindings <- (fid, alloc_fun_path ctx c.cl_path f.cf_name) :: p.pbindings
			| _ -> ()
		) (if statics then c.cl_ordered_statics else c.cl_ordered_fields);
		if not statics then begin
			(* add interfaces *)
			let seen = ref PMap.empty in
			let rec add_interface i pl =
				if not (has_class_flag i CExtern) && not (PMap.mem i.cl_path !seen) then begin
					seen := PMap.add i.cl_path () !seen;
					let rid = ref (-1) in
					rid := add_field "" (fun() ->
						let t = to_type ctx (TInst (i,pl)) in
						p.pinterfaces <- PMap.add t !rid p.pinterfaces;
						t
					);
					List.iter (fun (si,spl) ->
						let spl = List.map (apply_params i.cl_params pl) spl in
						add_interface si spl
					) i.cl_implements;
				end;
			in
			List.iter (fun (i,pl) ->
				add_interface i pl
			) c.cl_implements;
			(* check toString *)
			(try
				let cf = PMap.find "toString" c.cl_fields in
				if has_class_field_flag cf CfOverride || PMap.mem "__string" c.cl_fields || not (is_to_string cf.cf_type) then raise Not_found;
				DynArray.add pa { fname = "__string"; fid = alloc_string ctx "__string"; fmethod = alloc_fun_path ctx c.cl_path "__string"; fvirtual = None; }
			with Not_found ->
				());
		end else begin
			(match c.cl_constructor with
			| Some f when not (is_extern_field f) ->
				p.pbindings <- ((try fst (get_index "__constructor__" p) with Not_found -> die "" __LOC__),alloc_fid ctx c f) :: p.pbindings
			| _ -> ());
		end;
		p.pnfields <- DynArray.length fa + start_field;
		p.pfields <- DynArray.to_array fa;
		p.pproto <- DynArray.to_array pa;
		p.pvirtuals <- DynArray.to_array virtuals;
		ctx.ct_depth <- ctx.ct_depth - 1;
		if ctx.ct_depth = 0 then begin
			let todo = ctx.ct_delayed in
			ctx.ct_delayed <- [];
			List.iter (fun f -> f()) todo;
		end;
		if not statics && c != ctx.core_type && c != ctx.core_enum then p.pclassglobal <- Some (fst (class_global ctx (if statics then ctx.base_class else c)));
		t

and enum_type ?(tref=None) ctx e =
	let key_path = snd e.e_path :: fst e.e_path in
	match Saturn.Htbl.find_opt ctx.ptypes key_path with
	| Some t -> t
	| None -> with_type_lock ctx (fun () -> enum_type_locked tref ctx e key_path)

and enum_type_locked tref ctx e key_path =
	try
		Hashtbl.find ctx.cached_types key_path
	with Not_found ->
		let ename = s_type_path e.e_path in
		let et, t = match take_stale ctx key_path with
			| Some (HEnum et as t) ->
				et.eglobal <- None;
				et.efields <- [||];
				et.eparams <- [||];
				et, t
			| Some _ -> raise Memo_rebuild
			| None ->
				let et = {
					eglobal = None;
					ename = ename;
					eid = alloc_string ctx ename;
					efields = [||];
					eparams = [||];
				} in
				et, HEnum et
		in
		hold_virtuals ctx (fun subst -> et.efields <- Array.map (fun (n,s,tl) -> n, s, Array.map subst tl) et.efields);
		(match tref with
		| None -> ()
		| Some r -> r := Some t);
		cache_type ctx key_path t;
		et.efields <- Array.of_list (List.map (fun f ->
			let f = PMap.find f e.e_constrs in
			let args = (match f.ef_type with
				| TFun (args,_) -> Array.of_list (List.map (fun (_,_,t) -> to_type ctx t) args)
				| _ -> [||]
			) in
			(f.ef_name, alloc_string ctx f.ef_name, args)
		) e.e_names);
		if ctx.hl2 then
			et.eparams <- Array.of_list (List.map (fun f ->
				match (PMap.find f e.e_constrs).ef_type with
				| TFun (args,_) -> Array.of_list (List.map (fun (n,_,_) -> alloc_string ctx n) args)
				| _ -> [||]
			) e.e_names);
		let ct = enum_class ctx e in
		et.eglobal <- Some (alloc_global ctx (match ct with HObj o -> o.pname | _ -> die "" __LOC__) ct);
		t

and enum_class ctx e =
	let key_path = ("$" ^ snd e.e_path) :: fst e.e_path in
	match Saturn.Htbl.find_opt ctx.ptypes key_path with
	| Some t -> t
	| None -> with_type_lock ctx (fun () -> enum_class_locked ctx e key_path)

and enum_class_locked ctx e key_path =
	try
		Hashtbl.find ctx.cached_types key_path
	with Not_found ->
		let pname = s_type_path (List.tl key_path, List.hd key_path) in
		let p, t = match take_stale ctx key_path with
			| Some (HObj p as t) -> reset_proto p; p, t
			| Some _ -> raise Memo_rebuild
			| None ->
				let p = {
					pname = pname;
					pid = alloc_string ctx pname;
					psuper = None;
					pclassglobal = None;
					pproto = [||];
					pfields = [||];
					pindex = PMap.empty;
					pvirtuals = [||];
					pfunctions = PMap.empty;
					pnfields = -1;
					pinterfaces = PMap.empty;
					pbindings = [];
				} in
				p, HObj p
		in
		hold_virtuals ctx (fun subst -> subst_proto subst p);
		cache_type ctx key_path t;
		let psuper = (match class_type ctx ctx.base_enum [] false with HObj o -> o | _ -> die "" __LOC__) in
		let start_field = psuper.pnfields in
		let fa = DynArray.create() in
		let add_field name t =
			let fid = start_field + DynArray.length fa in
			let str = alloc_string ctx name in
			DynArray.add fa (name, str, t);
			p.pindex <- PMap.add name (fid, t) p.pindex;
			fid
		in
			PMap.iter (fun _ ef ->
			(match follow ef.ef_type with
				| TEnum _ -> ignore(add_field ef.ef_name (to_type ctx ef.ef_type))
				| TFun (args, ret) ->
					let fid = add_field ef.ef_name (to_type ctx ef.ef_type) in
					let eid = alloc_eid ctx e ef in
					List.iter (fun (_, _, t) -> ignore (to_type ctx t)) args;
					ignore (to_type ctx ret);
					(* its function is generated by the linker, at the position
					   of the constructor in the current compilation *)
					Hashtbl.replace ctx.enum_ctors eid (e,ef);
					p.pbindings <- (fid, eid) :: p.pbindings
				| t -> die "" __LOC__);
		) e.e_constrs;
		p.pnfields <- DynArray.length fa;
		p.pfields <- DynArray.to_array fa;
		p.psuper <- Some psuper;
		t

and alloc_fun_path ctx path name =
	lookup ctx.cfids (name, path) (fun() -> (name, path))

and alloc_fid ctx c f =
	match f.cf_kind with
	| Var _ -> die "" __LOC__
	| _ -> alloc_fun_path ctx c.cl_path f.cf_name

and alloc_eid ctx e f =
	alloc_fun_path ctx e.e_path f.ef_name

and alloc_global ctx name t =
	lookup ctx.cglobals name (fun() -> t)

and class_global ?(resolve=true) ctx c =
	let static = c != ctx.base_class in
	let c = if resolve && is_array_type (HObj { null_proto with pname = s_type_path c.cl_path }) then ctx.array_impl.abase else c in
	let c = resolve_class ctx c (extract_param_types c.cl_params) static in
	let t = class_type ctx c [] static in
	alloc_global ctx ("$" ^ s_type_path c.cl_path) t, t

and resolve_class_global ctx cpath =
	lookup ctx.cglobals ("$" ^ cpath) (fun() -> die "" __LOC__)

and resolve_type ctx path =
	Hashtbl.find ctx.cached_types path

and alloc_std ctx name args ret =
	let lib = "std" in
	(* different from :hlNative to prevent mismatch *)
	let nid = lookup ctx.cnatives ("$" ^ name ^ "@" ^ lib, -1) (fun() ->
		let fid = alloc_fun_path ctx ([],"std") name in
		(alloc_string ctx lib, alloc_string ctx name,HFun (args,ret),fid)
	) in
	let _,_,_,fid = lookup_get ctx.cnatives nid in
	fid

and alloc_fresh ctx t =
	let rid = DynArray.length ctx.m.mregs in
	DynArray.add ctx.m.mregs t;
	rid

and alloc_tmp ctx t =
	if not ctx.optimize then alloc_fresh ctx t else
	let a = try PMap.find t ctx.m.mallocs with Not_found ->
		let a = {
			a_all = [];
			a_hold = [];
		} in
		ctx.m.mallocs <- PMap.add t a ctx.m.mallocs;
		a
	in
	match a.a_all with
	| [] ->
		let r = alloc_fresh ctx t in
		a.a_all <- [r];
		r
	| r :: _ ->
		r

and current_pos ctx =
	DynArray.length ctx.m.mops

and rtype ctx r =
	DynArray.get ctx.m.mregs r

and hold ctx r =
	if not ctx.optimize then () else
	let t = rtype ctx r in
	let a = PMap.find t ctx.m.mallocs in
	let rec loop l =
		match l with
		| [] -> if List.mem r a.a_hold then [] else die "" __LOC__
		| n :: l when n = r -> l
		| n :: l -> n :: loop l
	in
	a.a_all <- loop a.a_all;
	a.a_hold <- r :: a.a_hold

and free ctx r =
	if not ctx.optimize then () else
	let t = rtype ctx r in
	let a = PMap.find t ctx.m.mallocs in
	let last = ref true in
	let rec loop l =
		match l with
		| [] -> die "" __LOC__
		| n :: l when n = r ->
			if List.mem r l then last := false;
			l
		| n :: l -> n :: loop l
	in
	a.a_hold <- loop a.a_hold;
	(* insert sorted *)
	let rec loop l =
		match l with
		| [] -> [r]
		| n :: _ when n > r -> r :: l
		| n :: l -> n :: loop l
	in
	if !last then a.a_all <- loop a.a_all

and decl_var ctx v =
	ctx.m.mdeclared <- v.v_id :: ctx.m.mdeclared

and alloc_var ctx v new_var =
	if new_var then decl_var ctx v;
	try
		Hashtbl.find ctx.m.mvars v.v_id
	with Not_found ->
		let r = alloc_tmp ctx (to_type ctx v.v_type) in
		hold ctx r;
		Hashtbl.add ctx.m.mvars v.v_id r;
		r


and push_op ctx o =
	DynArray.add ctx.m.mdebug ctx.m.mcurpos;
	DynArray.add ctx.m.mops o

and op ctx o =
	match o with
	| OMov (a,b) when a = b ->
		()
	| _ ->
		push_op ctx o

let set_op ctx pos o =
	DynArray.set ctx.m.mops pos o

let alloc_array ctx size et =
	let a = alloc_tmp ctx (HArray HDyn) in
	let b = alloc_tmp ctx (HArray et) in
	let rt = alloc_tmp ctx HType in
	op ctx (OType (rt,et));
	op ctx (OCall2 (a,alloc_std ctx "alloc_array" [HType;HI32] (HArray HDyn),rt,size));
	op ctx (OUnsafeCast(b,a));
	b

let jump ctx f =
	let pos = current_pos ctx in
	op ctx (OJAlways (-1)); (* loop *)
	(fun() -> set_op ctx pos (f (current_pos ctx - pos - 1)))

let jump_back ctx =
	let pos = current_pos ctx in
	op ctx (OLabel 0);
	(fun() -> op ctx (OJAlways (pos - current_pos ctx - 1)))

let reg_int ctx v =
	let r = alloc_tmp ctx HI32 in
	op ctx (OInt (r,alloc_i32 ctx (Int32.of_int v)));
	r

let shl ctx idx v =
	if v = 0 then
		idx
	else begin
		hold ctx idx;
		let rv = reg_int ctx v in
		let idx2 = alloc_tmp ctx HI32 in
		op ctx (OShl (idx2, idx, rv));
		free ctx idx;
		idx2;
	end

let set_default ctx r =
	let t = rtype ctx r in
	match get_group t, t with
	| GInt, _ ->
		op ctx (OInt (r,alloc_i32 ctx 0l))
	| GFloat, _ ->
		op ctx (OFloat (r,alloc_float ctx 0.))
	| GBool, _ ->
		op ctx (OBool (r, false))
	| _, HType ->
		op ctx (OType (r, HVoid))
	| _ ->
		op ctx (ONull r)

let read_mem ctx rdst bytes index t =
	match get_group t with
	| GInt | GFloat ->
		let nb = type_size_bits t in
		if nb == 0 then op ctx (OGetUI8 (rdst,bytes,index)) else
		if nb == 1 then op ctx (OGetUI16 (rdst,bytes,index)) else
		op ctx (OGetMem (rdst,bytes,index))
	| _ ->
		die "" __LOC__

let write_mem ctx bytes index t r =
	match get_group t with
	| GInt | GFloat ->
		let nb = type_size_bits t in
		if nb == 0 then op ctx (OSetUI8 (bytes,index,r)) else
		if nb == 1 then op ctx (OSetUI16 (bytes,index,r)) else
		op ctx (OSetMem (bytes,index,r))
	| _ ->
		die "" __LOC__

let common_type ctx e1 e2 for_eq p =
	let t1 = to_type ctx e1.etype in
	let t2 = to_type ctx e2.etype in
	if t1 == t2 then t1 else
	match get_group t1, get_group t2, t1, t2 with
	| GNull, GNull, _, _ ->
		let ti1 = get_inner_type t1 in
		let ti2 = get_inner_type t2 in
		HNull (common_type_number ti1 ti2)
	| GNull, (GInt | GFloat | GBool), _, _ | (GInt | GFloat | GBool), GNull, _, _->
		let ti1 = get_inner_type t1 in
		let ti2 = get_inner_type t2 in
		if for_eq then HNull (common_type_number ti1 ti2) else common_type_number ti1 ti2
	| (GInt | GFloat), (GInt | GFloat), _, _ -> common_type_number t1 t2
	| _, (GInt | GFloat), HDyn, _ -> HF64
	| (GInt | GFloat), _, _, HDyn -> HF64
	| _, _, HDyn, _ -> HDyn
	| _, _, _, HDyn -> HDyn
	| _ when for_eq && safe_cast t1 t2 -> t2
	| _ when for_eq && safe_cast t2 t1 -> t1
	| _, _, HObj _, HVirtual _ | _, _, HVirtual _, HObj _ | _, _, HVirtual _, HVirtual _ -> HDyn
	| _, _, HFun _, HFun _ -> HDyn
	| _ ->
		abort ("Can't find common type " ^ tstr t1 ^ " and " ^ tstr t2) p

let captured_index ctx v =
	if not (has_var_flag v VCaptured) then None else try Some (PMap.find v.v_id ctx.m.mcaptured.c_map) with Not_found -> None

let real_name v =
	let rec loop = function
		| [] -> v.v_name
		| (Meta.RealPath,[EConst (String(name,_)),_],_) :: _ -> name
		| _ :: l -> loop l
	in
	match loop v.v_meta with
	| "_gthis" -> "this"
	| name -> match v.v_kind with
		| VInlinedConstructorVariable sl -> String.concat "." sl
		| _ -> name

let not_debug_var ctx v = match v.v_kind with
	| VUser _ -> false
	| VInlinedConstructorVariable _ -> false
	| _ -> true

let add_assign ?(force=false) ctx v =
	if not force && not_debug_var ctx v then () else
	let name = real_name v in
	let a = { la_name = alloc_string ctx name; la_vid = v.v_id; la_pos = current_pos ctx - 1; la_scope_end = -1 } in
	ctx.m.massign <- a :: ctx.m.massign;
	if a.la_pos >= 0 then Hashtbl.add ctx.m.mvar_assigns v.v_id a

let close_scopes ctx declared =
	let pos = current_pos ctx in
	List.iter (fun vid ->
		List.iter (fun a -> if a.la_scope_end < 0 then a.la_scope_end <- pos) (Hashtbl.find_all ctx.m.mvar_assigns vid)
	) declared

let add_capture ctx r =
	Array.iter (fun v ->
		let name = real_name v in
		ctx.m.massign <- { la_name = alloc_string ctx name; la_vid = -1; la_pos = -(r+2); la_scope_end = -1 } :: ctx.m.massign
	) ctx.m.mcaptured.c_vars

let before_return ctx =
	let rec loop i =
		if i > 0 then begin
			op ctx (OEndTrap false);
			loop (i - 1)
		end
	in
	loop ctx.m.mtrys

let before_break_continue ctx =
	let rec loop i =
		if i > 0 then begin
			op ctx (OEndTrap false);
			loop (i - 1)
		end
	in
	loop (ctx.m.mtrys - ctx.m.mloop_trys)

(* the global of the value of a core type, of the same type wherever it is used *)
let core_type_global ctx name =
	let c = if name = "Bool" then ctx.core_enum else ctx.core_type in
	alloc_global ctx ("$" ^ name) (class_type ctx c [] false)

(* the global of the table of the types *)
let types_global ctx =
	alloc_global ctx "__types__" (HAbstract ("hl_bytes_map", alloc_string ctx "hl_bytes_map"))

(* The globals that the VM can only identify by their index: they are always
   present, and numbered first in this order. *)
let unnamed_globals = ["$Int"; "$Float"; "$Bool"; "$Dynamic"; "__types__"]

let alloc_unnamed_globals ctx =
	List.iter (fun name -> ignore (core_type_global ctx name)) ["Int"; "Float"; "Bool"; "Dynamic"];
	ignore (types_global ctx)

let type_global ctx t p =
	match t with
	| TClassDecl c ->
		class_global ctx c
	| TAbstractDecl a ->
		let rt = class_type ctx ctx.base_type [] false in
		let g = (match a.a_path with
		| [], ("Int" | "Float" | "Bool" | "Dynamic" as name) -> core_type_global ctx name
		| [], "Class" -> fst (class_global ctx ctx.base_class)
		| [], "Enum" -> fst (class_global ctx ctx.base_enum)
		| _ -> abort ("Unsupported type value " ^ s_type_path (t_path t)) p) in
		g, rt
	| TEnumDecl e ->
		let rt = enum_class ctx e in
		let g = alloc_global ctx (match rt with HObj o -> o.pname | _ -> die "" __LOC__) rt in
		g, rt
	| TTypeDecl _ ->
		die "" __LOC__

let type_value ctx t p =
	let g, rt = type_global ctx t p in
	let r = alloc_tmp ctx rt in
	op ctx (OGetGlobal (r, g));
	r

let rec eval_to ctx e (t:ttype) =
	match e.eexpr, t with
	| TConst (TInt i), HF64 ->
		let r = alloc_tmp ctx t in
		op ctx (OFloat (r,alloc_float ctx (Int32.to_float i)));
		r
	| TConst (TInt i), HF32 when compare_version ctx.hl_ver "1.15.0" >= 0 ->
		let r = alloc_tmp ctx t in
		op ctx (OFloat (r, alloc_float ctx (Int32.to_float i)));
		r
	| TConst (TFloat f), HF32 when compare_version ctx.hl_ver "1.15.0" >= 0 ->
		let r = alloc_tmp ctx t in
		op ctx (OFloat (r, alloc_float ctx (float_of_string f)));
		r
	| _ ->
		let r = eval_expr ctx e in
		cast_to ctx r t e.epos

and to_string ctx (r:reg) p =
	let rt = rtype ctx r in
	if safe_cast rt ctx.tstring then r else
	match rt with
	| HUI8 | HUI16 | HI32 ->
		let len = alloc_tmp ctx HI32 in
		hold ctx len;
		let lref = alloc_tmp ctx (HRef HI32) in
		let bytes = alloc_tmp ctx HBytes in
		op ctx (ORef (lref,len));
		op ctx (OCall2 (bytes,alloc_std ctx "itos" [HI32;HRef HI32] HBytes,cast_to ctx r HI32 p,lref));
		let out = alloc_tmp ctx ctx.tstring in
		op ctx (OCall2 (out,alloc_fun_path ctx ([],"String") "__alloc__",bytes,len));
		free ctx len;
		out
	| HF32 | HF64 ->
		let len = alloc_tmp ctx HI32 in
		let lref = alloc_tmp ctx (HRef HI32) in
		let bytes = alloc_tmp ctx HBytes in
		op ctx (ORef (lref,len));
		op ctx (OCall2 (bytes,alloc_std ctx "ftos" [HF64;HRef HI32] HBytes,cast_to ctx r HF64 p,lref));
		let out = alloc_tmp ctx ctx.tstring in
		op ctx (OCall2 (out,alloc_fun_path ctx ([],"String") "__alloc__",bytes,len));
		out
	| _ ->
		let r = cast_to ctx r HDyn p in
		let out = alloc_tmp ctx ctx.tstring in
		op ctx (OJNotNull (r,2));
		op ctx (ONull out);
		op ctx (OJAlways 1);
		op ctx (OCall1 (out,alloc_fun_path ctx ([],"Std") "string",r));
		out

and cast_to ?(force=false) ctx (r:reg) (t:ttype) p =
	let rt = rtype ctx r in
	if safe_cast rt t then r else
	match get_group rt, get_group t, rt, t with
	| _, _, _, HVoid ->
		alloc_tmp ctx HVoid
	| _, _, HVirtual _, HVirtual _ ->
		let tmp = alloc_tmp ctx HDyn in
		op ctx (OMov (tmp,r));
		cast_to ctx tmp t p
	| (GInt | GFloat), GFloat, _, _ ->
		let tmp = alloc_tmp ctx t in
		op ctx (OToSFloat (tmp, r));
		tmp
	| (GInt | GFloat), GInt, _, _ ->
		let tmp = alloc_tmp ctx t in
		op ctx (OToInt (tmp, r));
		tmp
	| _, _, HObj o, HVirtual _ ->
		let out = alloc_tmp ctx t in
		(try
			(* the keys were added while their virtual types could still be
			   built: compared one by one, not by the order of the map *)
			let find_intf o = PMap.foldi (fun k i acc -> match acc with None when compare k t = 0 -> Some i | _ -> acc) o.pinterfaces None in
			let rec lookup_intf o =
				match find_intf o with
				| Some fid -> fid
				| None ->
					match o.psuper with
					| None -> raise Not_found
					| Some o -> lookup_intf o
			in
			let fid = lookup_intf o in
			(* memoisation *)
			let need_null_check r =
				not (r = 0 && ctx.m.mhasthis)
			in
			let jend = if need_null_check r then
				let jnull = jump ctx (fun d -> OJNotNull (r,d)) in
				op ctx (ONull out);
				let jend = jump ctx (fun d -> OJAlways d) in
				jnull();
				jend
			else
				(fun() -> ())
			in
			op ctx (OField (out, r, fid));
			let j = jump ctx (fun d -> OJNotNull (out,d)) in
			op ctx (OToVirtual (out,r));
			op ctx (OSetField (r, fid, out));
			jend();
			j();
		with Not_found ->
			(* not an interface *)
			op ctx (OToVirtual (out,r)));
		out
	| _, _, (HDynObj | HDyn) , HVirtual _ ->
		let out = alloc_tmp ctx t in
		op ctx (OToVirtual (out,r));
		out
	| _, _, HDyn, _ ->
		let out = alloc_tmp ctx t in
		op ctx (OSafeCast (out, r));
		out
	| _, _, HNull rt, _ when t = rt ->
		let out = alloc_tmp ctx t in
		op ctx (OSafeCast (out, r));
		out
	| _, _, HVoid, HDyn ->
		let tmp = alloc_tmp ctx HDyn in
		op ctx (ONull tmp);
		tmp
	| _, _, _ , HDyn ->
		let tmp = alloc_tmp ctx HDyn in
		op ctx (OToDyn (tmp, r));
		tmp
	| _, _, _, HNull ti when rt = ti ->
		let tmp = alloc_tmp ctx (HNull rt) in
		op ctx (OToDyn (tmp, r));
		tmp
	| _, _, HNull t1, HNull _ ->
		let j = jump ctx (fun n -> OJNull (r,n)) in
		let rtmp = alloc_tmp ctx t1 in
		op ctx (OSafeCast (rtmp,r));
		let out = cast_to ctx rtmp t p in
		op ctx (OJAlways 1);
		j();
		op ctx (ONull out);
		out
	| _, _, HRef t1, HNull _ ->
		let j = jump ctx (fun n -> OJNull (r,n)) in
		let rtmp = alloc_tmp ctx t1 in
		op ctx (OUnref (rtmp,r));
		let out = cast_to ctx rtmp t p in
		op ctx (OJAlways 1);
		j();
		op ctx (ONull out);
		out
	| (GInt | GFloat), GNull, _, HNull t when get_group t <> GBool ->
		let tmp = alloc_tmp ctx t in
		(match get_group t with
		| GFloat -> op ctx (OToSFloat (tmp, r))
		| GInt -> op ctx (OToInt (tmp, r))
		| _ -> die "" __LOC__
		);
		let r = alloc_tmp ctx (HNull t) in
		op ctx (OToDyn (r,tmp));
		r
	| GNull, GFloat, HNull it, _ when get_group it <> GBool ->
		let i = alloc_tmp ctx it in
		op ctx (OSafeCast (i,r));
		let tmp = alloc_tmp ctx t in
		op ctx (OToSFloat (tmp, i));
		tmp
	| GNull, GInt, HNull it, _ ->
		(match get_group it with
		| GFloat ->
			let i = alloc_tmp ctx it in
			op ctx (OSafeCast (i,r));
			let tmp = alloc_tmp ctx t in
			op ctx (OToInt (tmp, i));
			tmp
		| GInt ->
			let out = alloc_tmp ctx t in
			op ctx (OSafeCast (out, r));
			out
		| _ -> die "" __LOC__
		)
	| _, _, HFun (args1,ret1), HFun (args2, ret2) when List.length args1 = List.length args2 ->
		let fid = gen_method_wrapper ctx rt t p in
		let fr = alloc_tmp ctx t in
		op ctx (OJNotNull (r,2));
		op ctx (ONull fr);
		op ctx (OJAlways 1);
		op ctx (OInstanceClosure (fr,fid,r));
		fr
	| _, _, HObj _, HObj _ when is_array_type rt && is_array_type t ->
		let out = alloc_tmp ctx t in
		op ctx (OSafeCast (out, r));
		out
	| _, _, HNull _, HRef t2 ->
		let out = alloc_tmp ctx t in
		op ctx (OJNotNull (r,2));
		op ctx (ONull out);
		let j = jump ctx (fun n -> OJAlways n) in
		let r = cast_to ctx r t2 p in
		let r2 = alloc_tmp ctx t2 in
		op ctx (OMov (r2, r));
		hold ctx r2; (* retain *)
		op ctx (ORef (out,r2));
		j();
		out
	| _, _, _, HRef t2 ->
		let r = cast_to ctx r t2 p in
		let r2 = alloc_tmp ctx t2 in
		op ctx (OMov (r2, r));
		hold ctx r2; (* retain *)
		let out = alloc_tmp ctx t in
		op ctx (ORef (out,r2));
		out
	| _ ->
		if force then
			let out = alloc_tmp ctx t in
			op ctx (OSafeCast (out, r));
			out
		else
			abort ("Don't know how to cast " ^ tstr rt ^ " to " ^ tstr t) p

and unsafe_cast_to ?(debugchk=true) ctx (r:reg) (t:ttype) p =
	let rt = rtype ctx r in
	if safe_cast rt t then
		r
	else
	match rt with
	| HFun _ ->
		cast_to ctx r t p
	| HDyn when is_array_type t ->
		cast_to ctx r t p
	| (HDyn | HObj _) when (match t with HVirtual _ -> true | _ -> false) ->
		cast_to ctx r t p
	| HObj _ when is_array_type rt && is_array_type t ->
		cast_to ctx r t p
	| HVirtual _ when (match t with HObj _ | HVirtual _ -> true | _ -> false) ->
		cast_to ~force:true ctx r t p
	| _ ->
		if is_dynamic (rtype ctx r) && is_dynamic t then
			let r2 = alloc_tmp ctx t in
			op ctx (OUnsafeCast (r2,r));
			if ctx.com.debug && debugchk then begin
				hold ctx r2;
				let r3 = cast_to ~force:true ctx r t p in
				let j = jump ctx (fun n -> OJEq (r2,r3,n)) in
				op ctx (OAssert 0);
				j();
				free ctx r2;
			end;
			r2
		else
			cast_to ~force:true ctx r t p

and object_access ctx eobj t f =
	match t with
	| HObj p | HStruct p ->
		(try
			let fid, t = get_index f.cf_name p in
			if f.cf_kind = Method MethNormal then
				AInstanceProto (eobj, -fid-1)
			else
				let is_packed = match t with | HPacked _ -> true | _ -> false in
				AInstanceField (eobj, fid, is_packed)
		with Not_found ->
			ADynamic (eobj, alloc_string ctx f.cf_name))
	| HVirtual v ->
		(try
			let fid = PMap.find f.cf_name v.vindex in
			if f.cf_kind = Method MethNormal then
				AVirtualMethod (eobj, fid)
			else
				AInstanceField (eobj, fid, false)
		with Not_found ->
			ADynamic (eobj, alloc_string ctx f.cf_name))
	| HDyn ->
		ADynamic (eobj, alloc_string ctx f.cf_name)
	| _ ->
		abort ("Unsupported field access " ^ tstr t) eobj.epos

and direct_method_call ctx c f ethis =
	if (match f.cf_kind with Method m -> m = MethDynamic | Var _ -> true) then
		false
	else if (has_class_flag c CInterface) then
		false
	else if (match c.cl_kind with KTypeParameter _ ->  true | _ -> false) then
		false
	else if is_overridden ctx c f && ethis.eexpr <> TConst(TSuper) then
		false
	else
		true

and get_access ctx e =
	match e.eexpr with
	| TField (ethis, a) ->
		(match a, follow ethis.etype with
		| FStatic (c,({ cf_kind = Var _ | Method MethDynamic } as f)), _ ->
			check_extern_field c f e.epos;
			let g, t = class_global ctx c in
			AStaticVar (g, t, (match t with HObj o -> (try fst (get_index f.cf_name o) with Not_found -> die ~p:e.epos "" __LOC__) | _ -> die ~p:e.epos "" __LOC__))
		| FStatic (c,({ cf_kind = Method _ } as f)), _ ->
			check_extern_field c f e.epos;
			AStaticFun (alloc_fid ctx c f)
		| FClosure (Some (cdef,pl), f), TInst (c,_)
		| FInstance (cdef,pl,f), TInst (c,_) when direct_method_call ctx c f ethis ->
			(* cdef is the original definition, we want the last redefinition *)
			let rec loop c =
				if PMap.mem f.cf_name c.cl_fields then c else (match c.cl_super with None -> cdef | Some (c,_) -> loop c)
			in
			let last_def = resolve_class ctx (loop c) pl false in
			check_extern_field last_def f e.epos;
			AInstanceFun (ethis, alloc_fid ctx last_def f)
		| (FInstance (cdef,pl,f) | FClosure (Some (cdef,pl), f)), _ ->
			let rec loop t =
				match follow t with
				| TInst (c,pl) -> c, pl
				| TAbstract (a,pl) -> loop (Abstract.get_underlying_type a pl)
				| _ -> abort (s_type (print_context()) ethis.etype ^ " hl type should be interface") ethis.epos
			in
			let cdef, pl = if (has_class_flag cdef CInterface) then loop ethis.etype else cdef,pl in
			object_access ctx ethis (class_type ctx cdef pl false) f
		| (FAnon f | FClosure(None,f)), _ ->
			object_access ctx ethis (to_type ctx ethis.etype) f
		| FDynamic name, _ ->
			ADynamic (ethis, alloc_string ctx name)
		| FEnum (e,ef), _ ->
			(match follow ef.ef_type with
			| TFun _ -> AEnum (e,ef.ef_index)
			| t -> AGlobal (alloc_global ctx (efield_name e ef) (to_type ctx t))))
	| TLocal v ->
		(match captured_index ctx v with
		| None -> ALocal (v, alloc_var ctx v false)
		| Some idx -> ACaptured idx)
	| TParenthesis e ->
		get_access ctx e
	| TArray (a,i) ->
		let rec loop t =
			match follow t with
			| TInst({ cl_path = [],"Array" },[t]) ->
				let a = eval_null_check ctx a in
				hold ctx a;
				let i = eval_to ctx i HI32 in
				free ctx a;
				let t = to_type ctx t in
				AArray (a,(t,t),i)
			| TInst ({ cl_path = ["hl"],"Abstract" },[TInst({ cl_kind = KExpr (EConst (String("hl_carray",_)),_) },_)]) ->
				let a = eval_expr ctx a in
				hold ctx a;
				let i = eval_to ctx i HI32 in
				free ctx a;
				let t = to_type ctx e.etype in
				ACArray (a,t,i)
			| TAbstract (a,pl) ->
				loop (Abstract.get_underlying_type a pl)
			| _ ->
				let a = eval_to ctx a (class_type ctx ctx.array_impl.adyn [] false) in
				op ctx (ONullCheck a);
				hold ctx a;
				let i = eval_to ctx i HI32 in
				free ctx a;
				AArray (a,(HDyn,to_type ctx e.etype),i)
		in
		loop a.etype
	| _ ->
		ANone

and array_read ctx ra (at,vt) ridx p =
	match get_group at, at with
	| (GInt | GFloat as tg), _ ->
		(* check bounds *)
		hold ctx ridx;
		let length = alloc_tmp ctx HI32 in
		free ctx ridx;
		op ctx (OField (length, ra, 0));
		let j = jump ctx (fun i -> OJULt (ridx,length,i)) in
		let r = alloc_tmp ctx (match at with HUI8 | HUI16 -> HI32 | _ -> at) in
		(match tg with
		| GInt ->
			op ctx (OInt (r,alloc_i32 ctx 0l));
		| GFloat ->
			op ctx (OFloat (r,alloc_float ctx 0.));
		| _ ->
			die "" __LOC__);
		let jend = jump ctx (fun i -> OJAlways i) in
		j();
		let hbytes = alloc_tmp ctx HBytes in
		op ctx (OField (hbytes, ra, 1));
		read_mem ctx r hbytes (shl ctx ridx (type_size_bits at)) at;
		jend();
		cast_to ctx r vt p
	| _, HDyn ->
		(* call getDyn *)
		let r = alloc_tmp ctx HDyn in
		op ctx (OCallMethod (r,0,[ra;ridx]));
		unsafe_cast_to ctx r vt p
	| _ ->
		(* check bounds *)
		hold ctx ridx;
		let length = alloc_tmp ctx HI32 in
		free ctx ridx;
		op ctx (OField (length,ra,0));
		let j = jump ctx (fun i -> OJULt (ridx,length,i)) in
		let r = alloc_tmp ctx vt in
		set_default ctx r;
		let jend = jump ctx (fun i -> OJAlways i) in
		j();
		let tmp = alloc_tmp ctx HDyn in
		let harr = alloc_tmp ctx (HArray vt) in
		op ctx (OField (harr,ra,1));
		op ctx (OGetArray (tmp,harr,ridx));
		op ctx (OMov (r,unsafe_cast_to ctx tmp vt p));
		jend();
		r

and jump_expr ctx e jcond =
	match e.eexpr with
	| TParenthesis e ->
		jump_expr ctx e jcond
	| TUnop (Not,_,e) ->
		jump_expr ctx e (not jcond)
	| TBinop ((OpEq | OpGte | OpLte),{ eexpr = TConst(TNull) },e) | TBinop ((OpEq | OpGte | OpLte),e,{ eexpr = TConst(TNull) }) ->
		let r = eval_expr ctx e in
		if is_nullable(rtype ctx r) then
			jump ctx (fun i -> if jcond then OJNull (r,i) else OJNotNull (r,i))
		else if not jcond then
			jump ctx (fun i -> OJAlways i)
		else
			(fun i -> ())
	| TBinop (OpNotEq,{ eexpr = TConst(TNull) },e) | TBinop (OpNotEq,e,{ eexpr = TConst(TNull) }) ->
		let r = eval_expr ctx e in
		if is_nullable(rtype ctx r) then
			jump ctx (fun i -> if jcond then OJNotNull (r,i) else OJNull (r,i))
		else if jcond then
			jump ctx (fun i -> OJAlways i)
		else
			(fun i -> ())
	| TBinop (OpEq | OpNotEq as jop, e1, e2) ->
		let jumpeq r1 r2 = jump ctx (fun i ->
			match jop with
			| OpEq -> if jcond then OJEq (r1,r2,i) else OJNotEq (r1,r2,i)
			| OpNotEq -> if jcond then OJNotEq (r1,r2,i) else OJEq (r1,r2,i)
			| _ -> die "" __LOC__
		) in
		let nullisfalse = match jop with
			| OpEq -> jcond
			| OpNotEq -> not jcond
			| _ -> die "" __LOC__
		in
		let t1 = to_type ctx e1.etype in
		let t2 = to_type ctx e2.etype in
		(match get_group t1, get_group t2 with
		| GNull, (GInt | GFloat | GBool)
		| (GInt | GFloat | GBool), GNull
			->
			let ti1 = get_inner_type t1 in
			let ti2 = get_inner_type t2 in
			let t1,t2,e1,e2 = if is_nullt t2 then t2,t1,e2,e1 else t1,t2,e1,e2 in
			let r1 = eval_expr ctx e1 in
			hold ctx r1;
			let jnull = if is_nullt t1 then jump ctx (fun i -> OJNull (r1, i)) else (fun i -> ()) in
			let t = common_type_number ti1 ti2 in (* HBool has t==ti1==ti2 *)
			let a = cast_to ctx r1 t e1.epos in
			hold ctx a;
			let b = eval_to ctx e2 t in
			free ctx a;
			free ctx r1;
			let j = jumpeq a b in
			if nullisfalse then (jnull(););
			(fun() -> if not nullisfalse then (jnull();); j());
		| _ ->
			let t = common_type ctx e1 e2 true e.epos in
			let a = eval_to ctx e1 t in
			hold ctx a;
			let b = eval_to ctx e2 t in
			free ctx a;
			let j = jumpeq a b in
			(fun() -> j());
		)
	| TBinop (OpGt | OpGte | OpLt | OpLte as jop, e1, e2) ->
		let t1 = to_type ctx e1.etype in
		let t2 = to_type ctx e2.etype in
		let unsigned = unsigned_op e1 e2 in
		let jumpcmp t r1 r2 = jump ctx (fun i ->
			let lt a b = if unsigned then OJULt (a,b,i) else if not jcond && is_float t then OJNotGte (a,b,i) else OJSLt (a,b,i) in
			let gte a b = if unsigned then OJUGte (a,b,i) else if not jcond && is_float t then OJNotLt (a,b,i) else OJSGte (a,b,i) in
			match jop with
				| OpGt -> if jcond then lt r2 r1 else gte r2 r1
				| OpGte -> if jcond then gte r1 r2 else lt r1 r2
				| OpLt -> if jcond then lt r1 r2 else gte r1 r2
				| OpLte -> if jcond then gte r2 r1 else lt r2 r1
				| _ -> die "" __LOC__
		) in
		(match get_group t1, get_group t2, t1, t2 with
		| ((GInt | GFloat) | GNull), ((GInt | GFloat) | GNull), _, _
			->
			let ti1 = get_inner_type t1 in
			let ti2 = get_inner_type t2 in
			if ctx.w_null_compare && (is_nullt t1 || is_nullt t2) then begin
				let msg = Printf.sprintf "Null compare: %s %s %s" (tstr t1) (s_binop jop) (tstr t2) in
				warning ctx msg e.epos
			end;
			let r1 = eval_expr ctx e1 in
			hold ctx r1;
			let jnull1 = if is_nullt t1 then jump ctx (fun i -> OJNull (r1, i)) else (fun i -> ()) in
			let r2 = eval_expr ctx e2 in
			hold ctx r2;
			let jnull2 = if is_nullt t2 then jump ctx (fun i -> OJNull (r2, i)) else (fun i -> ()) in
			let t = common_type_number ti1 ti2 in
			let a = cast_to ctx r1 t e1.epos in
			hold ctx a;
			let b = cast_to ctx r2 t e2.epos in
			free ctx a;
			free ctx r1;
			free ctx r2;
			let j = jumpcmp t a b in
			if jcond then (jnull1(); jnull2(););
			(fun() -> if not jcond then (jnull1(); jnull2();); j());
		| _, _, HObj { pname = "String" }, HObj { pname = "String" }
		| _, _, HDyn, _
		| _, _, _, HDyn
			->
			let t = common_type ctx e1 e2 false e.epos in
			let a = eval_to ctx e1 t in
			hold ctx a;
			let b = eval_to ctx e2 t in
			free ctx a;
			let j = jumpcmp t a b in
			(fun() -> j());
		| _ ->
			abort ("Don't know how to compare " ^ tstr t1 ^ " and " ^ tstr t2) e.epos
		)
	| TBinop (OpBoolAnd, e1, e2) ->
		let j = jump_expr ctx e1 false in
		let j2 = jump_expr ctx e2 jcond in
		if jcond then j();
		(fun() -> if not jcond then j(); j2());
	| TBinop (OpBoolOr, e1, e2) ->
		let j = jump_expr ctx e1 true in
		let j2 = jump_expr ctx e2 jcond in
		if not jcond then j();
		(fun() -> if jcond then j(); j2());
	| _ ->
		let r = eval_to ctx e HBool in
		jump ctx (fun i -> if jcond then OJTrue (r,i) else OJFalse (r,i))

and eval_args ctx el t p =
	let rl = List.map2 (fun e t ->
		let r = (match e.eexpr, t with
		| TConst TNull, HRef _ ->
			let r = alloc_tmp ctx t in
			op ctx (ONull r);
			r
		| _ ->
			eval_to ctx e t
		) in
		hold ctx r;
		r
	) el (match t with HFun (args,_) -> args | HDyn -> List.map (fun _ -> HDyn) el | _ -> die "" __LOC__) in
	List.iter (free ctx) rl;
	set_curpos ctx p;
	rl

and eval_null_check ctx e =
	let r = eval_expr ctx e in
	(match e.eexpr with
	| TConst TThis | TConst TSuper -> ()
	| _ -> op ctx (ONullCheck r));
	r

and make_const ctx c p =
	let cidx = lookup ctx.cconstants c (fun() ->
		let fields, t = (match c with
		| CString s ->
			let str, len = to_utf8 s p in
			[alloc_string ctx str; alloc_i32 ctx (Int32.of_int len)], ctx.tstring
		) in
		let g = lookup_alloc ctx.cglobals t in
		g, Array.of_list fields
	) in
	let g, _ = lookup_get ctx.cconstants cidx in
	g

and make_string ctx s p =
	let r = alloc_tmp ctx ctx.tstring in
	op ctx (OGetGlobal (r, make_const ctx (CString s) p));
	r

and get_enum_index ctx v =
	let r = alloc_tmp ctx HI32 in
	let re = eval_expr ctx v in
	op ctx (ONullCheck re);
	op ctx (OEnumIndex (r,re));
	r

and eval_var ctx v =
	match captured_index ctx v with
	| None -> alloc_var ctx v false
	| Some idx ->
		let r = alloc_tmp ctx (to_type ctx v.v_type) in
		op ctx (OEnumField (r,ctx.m.mcaptreg,0,idx));
		r

and eval_expr ctx e =
	set_curpos ctx e.epos;
	match e.eexpr with
	| TConst c ->
		(match c with
		| TInt i ->
			let r = alloc_tmp ctx HI32 in
			op ctx (OInt (r,alloc_i32 ctx i));
			r
		| TFloat f ->
			let r = alloc_tmp ctx HF64 in
			op ctx (OFloat (r,alloc_float ctx (float_of_string f)));
			r
		| TBool b ->
			let r = alloc_tmp ctx HBool in
			op ctx (OBool (r,b));
			r
		| TString s ->
			make_string ctx s e.epos
		| TThis | TSuper ->
			0 (* first reg *)
		| TNull ->
			let r = alloc_tmp ctx (to_type ctx e.etype) in
			set_default ctx r;
			r)
	| TVar (v,e) ->
		(match e with
		| None ->
			if captured_index ctx v = None then ignore (alloc_var ctx v true)
		| Some e ->
			let ri = eval_to ctx e (to_type ctx v.v_type) in
			match captured_index ctx v with
			| None ->
				let r = alloc_var ctx v true in
				push_op ctx (OMov (r,ri));
				add_assign ctx v;
			| Some idx ->
				op ctx (OSetEnumField (ctx.m.mcaptreg, idx, ri));
		);
		alloc_tmp ctx HVoid
	| TLocal v ->
		cast_to ctx (match captured_index ctx v with
		| None ->
			(* we need to make a copy for cases such as (a - a++) *)
			let r = alloc_var ctx v false in
			let r2 = alloc_tmp ctx (rtype ctx r) in
			op ctx (OMov (r2, r));
			r2
		| Some idx ->
			let r = alloc_tmp ctx (to_type ctx v.v_type) in
			op ctx (OEnumField (r, ctx.m.mcaptreg, 0, idx));
			r) (to_type ctx e.etype) e.epos
	| TReturn None ->
		before_return ctx;
		let r = alloc_tmp ctx ctx.m.mret in
		if ctx.m.mret <> HVoid then op ctx (ONull r);
		op ctx (ORet r);
		alloc_tmp ctx HDyn
	| TReturn (Some e) ->
		let r = eval_to ctx e ctx.m.mret in
		before_return ctx;
		op ctx (ORet r);
		alloc_tmp ctx HDyn
	| TParenthesis e ->
		eval_expr ctx e
	| TBlock el ->
		let rec loop = function
			| [e] -> eval_expr ctx e
			| [] -> alloc_tmp ctx HVoid
			| e :: l ->
				ignore(eval_expr ctx e);
				loop l
		in
		let old = ctx.m.mdeclared in
		ctx.m.mdeclared <- [];
		let r = loop el in
		close_scopes ctx ctx.m.mdeclared;
		List.iter (fun vid ->
			let r = try Hashtbl.find ctx.m.mvars vid with Not_found -> -1 in
			if r >= 0 then begin
				Hashtbl.remove ctx.m.mvars vid;
				free ctx r;
			end
		) ctx.m.mdeclared;
		ctx.m.mdeclared <- old;
		r
	| TCall ({ eexpr = TConst TSuper } as s, el) ->
		(match follow s.etype with
		| TInst (csup,_) ->
			(match csup.cl_constructor with
			| None -> die "" __LOC__
			| Some f ->
				check_extern_field csup f e.epos;
				let r = alloc_tmp ctx HVoid in
				let el = eval_args ctx el (to_type ctx f.cf_type) e.epos in
				op ctx (OCallN (r, alloc_fid ctx csup f, 0 :: el));
				r
			)
		| _ -> die "" __LOC__);
	| TCall ({ eexpr = TIdent s }, el) when s.[0] = '$' ->
		let invalid() = abort "Invalid native call" e.epos in
		(match s, el with
		| "$new", [{ eexpr = TTypeExpr (TClassDecl _) }] ->
			(match follow e.etype with
			| TInst (c,pl) ->
				let r = alloc_tmp ctx (class_type ctx c pl false) in
				op ctx (ONew r);
				r
			| _ ->
				invalid())
		| "$int", [{ eexpr = TBinop (OpDiv, e1, e2) }] when is_int (to_type ctx e1.etype) && is_int (to_type ctx e2.etype) ->
			let tmp = alloc_tmp ctx HI32 in
			let r1 = eval_to ctx e1 HI32 in
			hold ctx r1;
			let r2 = eval_to ctx e2 HI32 in
			free ctx r1;
			op ctx (if unsigned_op e1 e2 then OUDiv (tmp,r1,r2) else OSDiv (tmp, r1, r2));
			tmp
		| "$int", [e] ->
			let tmp = alloc_tmp ctx HI32 in
			op ctx (OToInt (tmp, eval_expr ctx e));
			tmp
		| "$bsetui8", [b;pos;v] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx v HI32 in
			free ctx pos;
			free ctx b;
			op ctx (OSetUI8 (b, pos, r));
			r
		| "$bsetui16", [b;pos;v] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx v HI32 in
			free ctx pos;
			free ctx b;
			op ctx (OSetUI16 (b, pos, r));
			r
		| "$bseti32", [b;pos;v] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx v HI32 in
			free ctx pos;
			free ctx b;
			op ctx (OSetMem (b, pos, r));
			r
		| "$bseti64", [b;pos;v] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx v HI64 in
			free ctx pos;
			free ctx b;
			op ctx (OSetMem (b, pos, r));
			r
		| "$bsetf32", [b;pos;v] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx v HF32 in
			free ctx pos;
			free ctx b;
			op ctx (OSetMem (b, pos, r));
			r
		| "$bsetf64", [b;pos;v] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx v HF64 in
			free ctx pos;
			free ctx b;
			op ctx (OSetMem (b, pos, r));
			r
		| "$bytes_sizebits", [eb] ->
			(match follow eb.etype with
			| TAbstract({a_path = ["hl"],"BytesAccess"},[t]) ->
				let t = to_type ctx t in
				reg_int ctx (match get_group t with
				| GInt | GFloat -> type_size_bits t
				| _ -> abort ("Unsupported basic type " ^ tstr t) e.epos)
			| _ ->
				abort "Invalid BytesAccess" eb.epos);
		| "$bytes_nullvalue", [eb] ->
			(match follow eb.etype with
			| TAbstract({a_path = ["hl"],"BytesAccess"},[t]) ->
				let t = to_type ctx t in
				let r = alloc_tmp ctx t in
				(match get_group t with
				| GInt ->
					op ctx (OInt (r,alloc_i32 ctx 0l))
				| GFloat ->
					op ctx (OFloat (r, alloc_float ctx 0.))
				| _ ->
					abort ("Unsupported basic type " ^ tstr t) e.epos);
				r
			| _ ->
				abort "Invalid BytesAccess" eb.epos);
		| "$bget", [eb;pos] ->
			(match follow eb.etype with
			| TAbstract({a_path = ["hl"],"BytesAccess"},[t]) ->
				let b = eval_to ctx eb HBytes in
				hold ctx b;
				let pos = eval_to ctx pos HI32 in
				free ctx b;
				let t = to_type ctx t in
				(match get_group t with
				| GInt | GFloat ->
					let nb = type_size_bits t in
					let r = alloc_tmp ctx (if nb <= 1 then HI32 else t) in
					let ridx = shl ctx pos nb in
					read_mem ctx r b ridx t;
					r
				| _ ->
					abort ("Unsupported basic type " ^ tstr t) e.epos)
			| _ ->
				abort "Invalid BytesAccess" eb.epos);
		| "$bset", [eb;pos;value] ->
			(match follow eb.etype with
			| TAbstract({a_path = ["hl"],"BytesAccess"},[t]) ->
				let b = eval_to ctx eb HBytes in
				hold ctx b;
				let pos = eval_to ctx pos HI32 in
				hold ctx pos;
				let t = to_type ctx t in
				let v = (match get_group t with
				| (GInt | GFloat) ->
					let nb = type_size_bits t in
					let v = eval_to ctx value (if nb <= 1 then HI32 else t) in
					hold ctx v;
					let ridx = shl ctx pos nb in
					write_mem ctx b ridx t v;
					free ctx v;
					v
				| _ ->
					abort ("Unsupported basic type " ^ tstr t) e.epos
				) in
				free ctx b;
				free ctx pos;
				v
			| _ ->
				abort "Invalid BytesAccess" eb.epos);
		| "$bgetui8", [b;pos] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			free ctx b;
			let r = alloc_tmp ctx HI32 in
			op ctx (OGetUI8 (r, b, pos));
			r
		| "$bgetui16", [b;pos] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			free ctx b;
			let r = alloc_tmp ctx HI32 in
			op ctx (OGetUI16 (r, b, pos));
			r
		| "$bgeti32", [b;pos] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			free ctx b;
			let r = alloc_tmp ctx HI32 in
			op ctx (OGetMem (r, b, pos));
			r
		| "$bgeti64", [b;pos] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			free ctx b;
			let r = alloc_tmp ctx HI64 in
			op ctx (OGetMem (r, b, pos));
			r
		| "$bgetf32", [b;pos] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			free ctx b;
			let r = alloc_tmp ctx HF32 in
			op ctx (OGetMem (r, b, pos));
			r
		| "$bgetf64", [b;pos] ->
			let b = eval_to ctx b HBytes in
			hold ctx b;
			let pos = eval_to ctx pos HI32 in
			free ctx b;
			let r = alloc_tmp ctx HF64 in
			op ctx (OGetMem (r, b, pos));
			r
		| "$asize", [e] ->
			let r = alloc_tmp ctx HI32 in
			(match follow e.etype with
			| TInst ({cl_path=["hl"],"Abstract"},[TInst({ cl_kind = KExpr (EConst (String("hl_carray",_)),_) },_)]) ->
				let arr = eval_expr ctx e in
				op ctx (ONullCheck arr);
				op ctx (OArraySize (r, arr))
			| TAbstract ({ a_path = ["hl"],"NativeArray" },[t]) ->
				op ctx (OArraySize (r, eval_to ctx e (HArray (to_type ctx t))))
			| _ ->
				invalid());
			r
		| "$aalloc", [esize] ->
			let et = (match follow e.etype with TAbstract ({ a_path = ["hl"],"NativeArray" },[t]) -> to_type ctx t | _ -> invalid()) in
			let size = eval_to ctx esize HI32 in
			alloc_array ctx size et
		| "$aget", [a; pos] ->
			(*
				read/write on arrays are unsafe : the type of NativeArray needs to be correcly set.
			*)
			let at = (match follow a.etype with TAbstract ({ a_path = ["hl"],"NativeArray" },[t]) -> to_type ctx t | _ -> invalid()) in
			let arr = eval_to ctx a (HArray at) in
			hold ctx arr;
			let pos = eval_to ctx pos HI32 in
			free ctx arr;
			let r = alloc_tmp ctx at in
			op ctx (OGetArray (r, arr, pos));
			cast_to ctx r (to_type ctx e.etype) e.epos
		| "$aset", [a; pos; value] ->
			let et = (match follow a.etype with TAbstract ({ a_path = ["hl"],"NativeArray" },[t]) -> to_type ctx t | _ -> invalid()) in
			let arr = eval_to ctx a (HArray et) in
			hold ctx arr;
			let pos = eval_to ctx pos HI32 in
			hold ctx pos;
			let r = eval_to ctx value et in
			free ctx pos;
			free ctx arr;
			op ctx (OSetArray (arr, pos, r));
			r
		| "$abytes", [a] ->
			(match follow a.etype with
			| TInst ({ cl_path = [], "Array" },[t]) when is_number (to_type ctx t) ->
				let a = eval_expr ctx a in
				let r = alloc_tmp ctx HBytes in
				op ctx (ONullCheck a);
				op ctx (OField (r,a,1));
				r
			| t ->
				abort ("Invalid array type " ^ s_type (print_context()) t) a.epos)
		| "$ref", [v] ->
			(match v.eexpr with
			| TLocal v ->
				let r = alloc_tmp ctx (to_type ctx e.etype) in
				let rv = (match rtype ctx r with HRef _ -> eval_var ctx v | _ -> invalid()) in
				hold ctx rv; (* infinite hold *)
				op ctx (ORef (r,rv));
				r
			| _ ->
				abort "Ref should be a local variable" v.epos)
		| "$setref", [e1;e2] ->
			let rec loop e = match e.eexpr with
				| TParenthesis e1 | TMeta(_,e1) | TCast(e1,None) -> loop e1
				| TLocal v -> v
				| _ -> invalid()
			in
			let v = loop e1 in
			let r = alloc_var ctx v false in
			let rv = eval_to ctx e2 (match rtype ctx r with HRef t -> t | _ -> invalid()) in
			op ctx (OSetref (r,rv));
			r
		| "$unref", [e1] ->
			let rec loop e = match e.eexpr with
				| TParenthesis e1 | TMeta(_,e1) | TCast(e1,None) -> loop e1
				| TLocal v -> v
				| _ -> invalid()
			in
			let v = loop e1 in
			let r = alloc_var ctx v false in
			let out = alloc_tmp ctx (match rtype ctx r with HRef t -> t | _ -> invalid()) in
			op ctx (OUnref (out,r));
			out
		| "$refdata", [e1] ->
			let v = eval_expr ctx e1 in
			let r = alloc_tmp ctx (match to_type ctx e.etype with HRef _ as t -> t | _ -> invalid()) in
			op ctx (ORefData (r,v));
			r
		| "$refoffset", [r;e1] ->
			let r = eval_expr ctx r in
			let e = eval_to ctx e1 HI32 in
			let r2 = alloc_tmp ctx (match rtype ctx r with HRef _ as t -> t | _ -> invalid()) in
			op ctx (ORefOffset (r2,r,e));
			r2
		| "$ttype", [v] ->
			let r = alloc_tmp ctx HType in
			op ctx (OType (r,to_type ctx v.etype));
			r
		| "$tdyntype", [v] ->
			let r = alloc_tmp ctx HType in
			op ctx (OGetType (r,eval_to ctx v HDyn));
			r
		| "$tkind", [v] ->
			let r = alloc_tmp ctx HI32 in
			op ctx (OGetTID (r,eval_to ctx v HType));
			r
		| "$resources", [] ->
			let tdef = (try List.find (fun t -> (t_infos t).mt_path = (["haxe";"_Resource"],"ResourceContent")) ctx.com.types with Not_found -> die "" __LOC__) in
			let t = class_type ctx (match tdef with TClassDecl c -> c | _ -> die "" __LOC__) [] false in
			let res = List.sort compare (Hashtbl.fold (fun k v acc -> (k,v) :: acc) ctx.com.resources []) in
			let size = reg_int ctx (List.length res) in
			let arr = alloc_array ctx size HBytes in
			let ro = alloc_tmp ctx t in
			let rb = alloc_tmp ctx HBytes in
			let ridx = reg_int ctx 0 in
			hold ctx ridx;
			let has_len = (match t with HObj p -> PMap.mem "dataLen" p.pindex | _ -> die "" __LOC__) in
			list_iteri (fun i (k,v) ->
				op ctx (ONew ro);
				op ctx (OString (rb,alloc_string ctx k));
				op ctx (OSetField (ro,0,rb));
				(* fix for Resource.getString *)
				let str = try ignore(String.index v '\x00'); v with Not_found -> v ^ "\x00" in
				op ctx (OBytes (rb,alloc_bytes ctx (Bytes.of_string str)));
				op ctx (OSetField (ro,1,rb));
				if has_len then op ctx (OSetField (ro,2,reg_int ctx (String.length v)));
				op ctx (OSetArray (arr,ridx,ro));
				op ctx (OIncr ridx);
			) res;
			free ctx ridx;
			arr
		| "$rethrow", [v] ->
			let r = alloc_tmp ctx HVoid in
			op ctx (ORethrow (eval_to ctx v HDyn));
			r
		| "$allTypes", [] ->
			let r = alloc_tmp ctx (to_type ctx e.etype) in
			op ctx (OGetGlobal (r, types_global ctx));
			r
		| "$allTypes", [v] ->
			let v = eval_expr ctx v in
			op ctx (OSetGlobal (types_global ctx, v));
			v
		| "$hash", [v] ->
			(match v.eexpr with
			| TConst (TString str) ->
				let r = alloc_tmp ctx HI32 in
				op ctx (OInt (r,alloc_i32 ctx (hl_hash str)));
				r
			| _ -> abort "Constant string required" v.epos)
		| "$enumIndex", [v] ->
			get_enum_index ctx v
		| "$__mk_pos__", [{ eexpr = TConst (TString file) };min;max] ->
			(* macros only - generated by reification *)
			let rt = HAbstract ("macro_pos",alloc_string ctx "macro_pos") in
			let r = alloc_tmp ctx rt in
			let rfile = alloc_tmp ctx HBytes in
			op ctx (OBytes (rfile, alloc_bytes ctx (Bytes.of_string file)));
			hold ctx rfile;
			let min = eval_expr ctx min in hold ctx min;
			let max = eval_expr ctx max in
			op ctx (OCall3 (r,alloc_std ctx "make_macro_pos" [HBytes;HI32;HI32] rt,rfile,min,max));
			free ctx rfile;
			free ctx min;
			r
		| "$prefetch", [value; mode] ->
			let mode = (match get_const mode with
				| TInt m -> Int32.to_int m
				| _ -> abort "Constant mode required" e.epos
			) in
			(match get_access ctx value with
			| AInstanceField (f, index, _) -> op ctx (OPrefetch (eval_expr ctx f, index + 1, mode))
			| _ -> op ctx (OPrefetch (eval_expr ctx value, 0, mode)));
			alloc_tmp ctx HVoid
		| "$unsafecast", [value] ->
			let r = alloc_tmp ctx (to_type ctx e.etype) in
			op ctx (OUnsafeCast (r, eval_expr ctx value));
			r
		| "$asm", [mode; value] ->
			let mode = (match get_const mode with
				| TInt m -> Int32.to_int m
				| _ -> abort "Constant mode required" e.epos
			) in
			let value = (match get_const value with
				| TInt m -> Int32.to_int m
				| _ -> abort "Constant value required" e.epos
			) in
			op ctx (OAsm (mode, value, 0));
			alloc_tmp ctx HVoid
		| "$asm", [mode; value; reg] ->
			let mode = (match get_const mode with
				| TInt m -> Int32.to_int m
				| _ -> abort "Constant mode required" e.epos
			) in
			let value = (match get_const value with
				| TInt m -> Int32.to_int m
				| _ -> abort "Constant value required" e.epos
			) in
			op ctx (OAsm (mode, value, (eval_expr ctx reg) + 1));
			alloc_tmp ctx HVoid
		| _ ->
			abort ("Unknown native call " ^ s) e.epos)
	| TEnumIndex v ->
		get_enum_index ctx v
	| TCall ({ eexpr = TField (_,FStatic ({ cl_path = [],"Type" },{ cf_name = "enumIndex" })) },[{ eexpr = TCast(v,_) }]) when (match follow v.etype with TEnum _ -> true | _ -> false) ->
		get_enum_index ctx v
	| TCall ({ eexpr = TField (_,FStatic ({ cl_path = [],"Type" },{ cf_name = "enumIndex" })) },[v]) when (match follow v.etype with TEnum _ -> true | _ -> false) ->
		get_enum_index ctx v
	| TCall ({ eexpr = TField (ef,FStatic ({ cl_path = [],"Reflect" } as c,{ cf_name = "makeVarArgs" })) } as e1,[v]) ->
		eval_expr ctx {e with eexpr = TCall({e1 with eexpr = TField(ef,FStatic(c, PMap.find "_makeVarArgs" c.cl_statics))},[v])}
	| TCall ({ eexpr = TField (_,FStatic ({ cl_path = [],"Std" },{ cf_name = "instance" })) },[v;vt])
	| TCall ({ eexpr = TField (_,FStatic ({ cl_path = [],"Std" },{ cf_name = "downcast" })) },[v;vt]) ->
		let r = eval_expr ctx v in
		hold ctx r;
		let c = eval_to ctx vt (class_type ctx ctx.base_type [] false) in
		hold ctx c;
		let rv = alloc_tmp ctx (to_type ctx e.etype) in
		let rd = alloc_tmp ctx HDyn in
		op ctx (OCall2 (rd, alloc_fun_path ctx (["hl"],"BaseType") "downcast",c,r));
		let jnext = jump ctx (fun n -> OJNull (rd,n)) in
		op ctx (OMov (rv, unsafe_cast_to ~debugchk:false ctx rd (to_type ctx e.etype) e.epos));
		let jend = jump ctx (fun n -> OJAlways n) in
		jnext();
		op ctx (ONull rv);
		jend();
		free ctx r;
		free ctx c;
		rv
	| TCall (ec,args) ->
		let tfun = real_type ctx ec in
		let el() = eval_args ctx args tfun e.epos in
		let ret = alloc_tmp ctx (match tfun with HFun (_,r) -> r | _ -> HDyn) in
		let def_ret = ref None in
		(match get_access ctx ec with
		| AStaticFun f ->
			(match el() with
			| [] -> op ctx (OCall0 (ret, f))
			| [a] -> op ctx (OCall1 (ret, f, a))
			| [a;b] -> op ctx (OCall2 (ret, f, a, b))
			| [a;b;c] -> op ctx (OCall3 (ret, f, a, b, c))
			| [a;b;c;d] -> op ctx (OCall4 (ret, f, a, b, c, d))
			| el -> op ctx (OCallN (ret, f, el)));
		| AInstanceFun (ethis, f) ->
			let r = eval_null_check ctx ethis in
			hold ctx r;
			let el = r :: el() in
			free ctx r;
			(match el with
			| [a] -> op ctx (OCall1 (ret, f, a))
			| [a;b] -> op ctx (OCall2 (ret, f, a, b))
			| [a;b;c] -> op ctx (OCall3 (ret, f, a, b, c))
			| [a;b;c;d] -> op ctx (OCall4 (ret, f, a, b, c, d))
			| _ -> op ctx (OCallN (ret, f, el)));
		| AInstanceProto ({ eexpr = TConst TThis }, fid) ->
			op ctx (OCallThis (ret, fid, el()))
		| AInstanceProto (ethis, fid) | AVirtualMethod (ethis, fid) ->
			let r = eval_null_check ctx ethis in
			hold ctx r;
			let el = r :: el() in
			free ctx r;
			op ctx (OCallMethod (ret, fid, el))
		| AEnum (_,index) ->
			op ctx (OMakeEnum (ret, index, el()))
		| AArray (a,t,idx) ->
			let r = array_read ctx a t idx ec.epos in
			hold ctx r;
			op ctx (ONullCheck r);
			op ctx (OCallClosure (ret, r, el())); (* if it's a value, it's a closure *)
			free ctx r;
		| _ ->
			(* don't use real_type here *)
			let tfun = to_type ctx ec.etype in
			let r = eval_null_check ctx ec in
			hold ctx r;
			let el = eval_args ctx args tfun e.epos in
			free ctx r;
			let ret = alloc_tmp ctx (match tfun with HFun (_,r) -> r | _ -> HDyn) in
			op ctx (OCallClosure (ret, r, el)); (* if it's a value, it's a closure *)
			def_ret := Some (cast_to ~force:true ctx ret (to_type ctx e.etype) e.epos);
		);
		(match !def_ret with
		| None ->
			let is_map_get_method t =
				match follow t with
				| TFun (_,rt) ->
					(match follow rt with
					| TInst({ cl_kind = KTypeParameter ttp; cl_path=["haxe";"ds";("StringMap"|"ObjectMap"|"IntMap"|"Int64Map")],_ }, _) -> true
					| _ -> false)
				| _ ->
					false
			in
			let rt = to_type ctx e.etype in
			(match ec.eexpr with
			| TField (_, FInstance(_,_,{ cf_kind = Method (MethNormal|MethInline); cf_type = t })) when is_map_get_method t ->
				(* let's trust the compiler on map.get type *)
				unsafe_cast_to ctx ret rt e.epos
			| _ ->
				cast_to ~force:true ctx ret rt e.epos)
		| Some r -> r
		)
	| TField (ec,FInstance({ cl_path = [],"Array" },[t],{ cf_name = "length" })) when to_type ctx t = HDyn ->
		let r = alloc_tmp ctx HI32 in
		let a = eval_to ctx ec (class_type ctx ctx.array_impl.adyn [] false) in
		op ctx (ONullCheck a);
		op ctx (OCall1 (r, alloc_fun_path ctx (["hl";"types"],"ArrayDyn") "get_length", a));
		r
	| TField (ec,a) ->
		let r = alloc_tmp ctx (to_type ctx (field_type ctx a e.epos)) in
		(match get_access ctx e with
		| AGlobal g ->
			op ctx (OGetGlobal (r,g));
		| AStaticVar (g,t,fid) ->
			let o = alloc_tmp ctx t in
			op ctx (OGetGlobal (o,g));
			op ctx (OField (r,o,fid));
		| AStaticFun f ->
			op ctx (OStaticClosure (r,f));
		| AInstanceFun (ethis, f) ->
			op ctx (OInstanceClosure (r, f, eval_null_check ctx ethis))
		| AInstanceField (ethis, fid, _) ->
			let robj = eval_null_check ctx ethis in
			op ctx (match ethis.eexpr with TConst TThis -> OGetThis (r,fid) | _ -> OField (r,robj,fid));
		| AInstanceProto (ethis,fid) | AVirtualMethod (ethis, fid) ->
			let robj = eval_null_check ctx ethis in
			(match rtype ctx robj with
			| HObj _ ->
				op ctx (OVirtualClosure (r,robj,fid))
			| HVirtual vp ->
				let _, sid, _ = vp.vfields.(fid) in
				op ctx (ODynGet (r,robj, sid))
			| _ ->
				die "" __LOC__)
		| ADynamic (ethis, f) ->
			let robj = eval_null_check ctx ethis in
			op ctx (ODynGet (r,robj,f))
		| AEnum (en,index) ->
			let fid = enum_closure ctx en index in
			op ctx (OStaticClosure (r,fid));
		| ANone | ALocal _ | AArray _ | ACaptured _ | ACArray _ ->
			abort "Invalid access" e.epos);
		let to_t = to_type ctx e.etype in
		(match to_t with
		| HFun _ -> cast_to ctx r to_t e.epos
		| _ -> unsafe_cast_to ctx r to_t e.epos)
	| TObjectDecl fl ->
		(* We cannot rely on e.etype because it might have optional field etc, see jvm *)
		let fields = List.fold_left (fun acc ((name,_,_),e) ->
			let cf = mk_field name e.etype e.epos e.epos in
			PMap.add name cf acc
		) PMap.empty fl in
		let rt = to_type ctx (mk_anon ~fields (ref Closed)) in
		(match rt with
		| HVirtual vp as t when safe_cast rt (to_type ctx e.etype) && not (List.exists (fun ((s,_,_),e) -> s = "toString" && is_to_string e.etype) fl) ->
			let r = alloc_tmp ctx t in
			op ctx (ONew r);
			hold ctx r;
			List.iter (fun ((s,_,_),ev) ->
				let fidx = (try PMap.find s vp.vindex with Not_found -> die "" __LOC__) in
				let _, _, ft = vp.vfields.(fidx) in
				let v = eval_to ctx ev ft in
				op ctx (OSetField (r,fidx,v));
			) fl;
			free ctx r;
			r
		| _ ->
			let r = alloc_tmp ctx HDynObj in
			op ctx (ONew r);
			hold ctx r;
			let a = (match follow e.etype with TAnon a -> Some a | t -> if t == t_dynamic then None else die "" __LOC__) in
			List.iter (fun ((s,_,_),ev) ->
				let ft = (try (match a with None -> raise Not_found | Some a -> PMap.find s a.a_fields).cf_type with Not_found -> ev.etype) in
				let v = eval_to ctx ev (to_type ctx ft) in
				op ctx (ODynSet (r,alloc_string ctx s,v));
				if s = "toString" && is_to_string ev.etype then begin
					let f = alloc_tmp ctx (HFun ([],HBytes)) in
					op ctx (OInstanceClosure (f, alloc_fun_path ctx ([],"String") "call_toString", r));
					op ctx (ODynSet (r,alloc_string ctx "__string",f));
				end;
			) fl;
			free ctx r;
			cast_to ctx r (to_type ctx e.etype) e.epos)
	| TNew (c,pl,el) ->
		let c = resolve_class ctx c pl false in
		let r = alloc_tmp ctx (class_type ctx c pl false) in
		op ctx (ONew r);
		hold ctx r;
		(match c.cl_constructor with
		| None -> if c.cl_implements <> [] then die "" __LOC__
		| Some { cf_expr = None } -> abort (s_type_path c.cl_path ^ " does not have a constructor") e.epos
		| Some ({ cf_expr = Some cexpr } as constr) ->
			let rl = eval_args ctx el (to_type ctx cexpr.etype) e.epos in
			let ret = alloc_tmp ctx HVoid in
			let g = alloc_fid ctx c constr in
			op ctx (match rl with
			| [] -> OCall1 (ret,g,r)
			| [a] -> OCall2 (ret,g,r,a)
			| [a;b] -> OCall3 (ret,g,r,a,b)
			| [a;b;c] -> OCall4 (ret,g,r,a,b,c)
			| _ -> OCallN (ret,g,r :: rl));
		);
		free ctx r;
		r
	| TIf (cond,eif,eelse) ->
		let t = to_type ctx e.etype in
		let out = alloc_tmp ctx t in
		let j = jump_expr ctx cond false in
		let rif = if t = HVoid then eval_expr ctx eif else eval_to ctx eif t in
		set_curpos ctx (max_pos eif);
		if t <> HVoid then op ctx (OMov (out,rif));
		(match eelse with
		| None -> j()
		| Some e ->
			let jexit = jump ctx (fun i -> OJAlways i) in
			j();
			if t = HVoid then ignore(eval_expr ctx e) else op ctx (OMov (out,eval_to ctx e t));
			jexit());
		out
	| TBinop (bop, e1, e2) ->
		let arithbinop r a b =
			let rec loop bop =
				match bop with
				| OpAdd ->
					let t = rtype ctx r in
					(match get_group t, t with
					| (GInt | GFloat), _ ->
						op ctx (OAdd (r,a,b))
					| _, HObj { pname = "String" } ->
						op ctx (OCall2 (r,alloc_fun_path ctx ([],"String") "__add__",to_string ctx a e1.epos,to_string ctx b e2.epos))
					| _, HDyn ->
						op ctx (OCall2 (r,alloc_fun_path ctx ([],"Std") "__add__",a,b))
					| _ ->
						abort ("Cannot add " ^ tstr t) e.epos)
				| OpSub | OpMult | OpMod | OpDiv ->
					let t = rtype ctx r in
					(match get_group t, t with
					| (GInt | GFloat), _ ->
						(match bop with
						| OpSub -> op ctx (OSub (r,a,b))
						| OpMult -> op ctx (OMul (r,a,b))
						| OpMod -> op ctx (if unsigned e1.etype then OUMod (r,a,b) else OSMod (r,a,b))
						| OpDiv -> op ctx (OSDiv (r,a,b)) (* don't use UDiv since both operands are float already *)
						| _ -> die "" __LOC__)
					| _, HDyn ->
						op ctx (OCall3 (r, alloc_std ctx "dyn_op" [HI32;HDyn;HDyn] HDyn, reg_int ctx (match bop with OpSub -> 1 | OpMult -> 2 | OpMod -> 3 | OpDiv -> 4 | _ -> die "" __LOC__), a, b))
					| _ ->
						die "" __LOC__)
				| OpShl | OpShr | OpUShr | OpAnd | OpOr | OpXor ->
					let t = rtype ctx r in
					(match get_group t, t with
					| GInt, _ ->
						(match bop with
						| OpShl -> op ctx (OShl (r,a,b))
						| OpShr -> op ctx (if unsigned e1.etype then OUShr (r,a,b) else OSShr (r,a,b))
						| OpUShr -> op ctx (OUShr (r,a,b))
						| OpAnd -> op ctx (OAnd (r,a,b))
						| OpOr -> op ctx (OOr (r,a,b))
						| OpXor -> op ctx (OXor (r,a,b))
						| _ -> ())
					| _, HDyn ->
						op ctx (OCall3 (r, alloc_std ctx "dyn_op" [HI32;HDyn;HDyn] HDyn, reg_int ctx (match bop with OpShl -> 5 | OpShr -> 6 | OpUShr -> 7 | OpAnd -> 8 | OpOr -> 9 | OpXor -> 10 | _ -> die "" __LOC__), a, b))
					| _ ->
						die "" __LOC__)
				| OpAssignOp bop ->
					loop bop
				| _ ->
					die "" __LOC__
			in
			loop bop
		in
		(match bop with
		| OpLte | OpGt | OpGte | OpLt | OpEq | OpNotEq ->
			let r = alloc_tmp ctx HBool in
			let j = jump_expr ctx e false in
			op ctx (OBool (r, true));
			op ctx (OJAlways 1);
			j();
			op ctx (OBool (r, false));
			r
		| OpAdd | OpSub | OpMult | OpDiv | OpMod | OpShl | OpShr | OpUShr | OpAnd | OpOr | OpXor ->
			let t = (match to_type ctx e.etype with HNull t -> t | t -> t) in
			let conv_string = bop = OpAdd && is_string t in
			let eval e =
				if conv_string then
					let r = eval_expr ctx e in
					to_string ctx r e.epos
				else
					eval_to ctx e t
			in
			let r = alloc_tmp ctx t in
			let a = eval e1 in
			hold ctx a;
			let b = eval e2 in
			free ctx a;
			arithbinop r a b;
			r
		| OpAssign ->
			let value() = eval_to ctx e2 (real_type ctx e1) in
			(match get_access ctx e1 with
			| AGlobal g ->
				let r = value() in
				op ctx (OSetGlobal (g,r));
				r
			| AStaticVar (g,t,fid) ->
				let r = value() in
				hold ctx r;
				let o = alloc_tmp ctx t in
				free ctx r;
				op ctx (OGetGlobal (o, g));
				op ctx (OSetField (o, fid, r));
				r
			| AInstanceField ({ eexpr = TConst TThis }, fid, is_packed) ->
				let r = value() in
				if is_packed then op ctx (ONullCheck r);
				op ctx (OSetThis (fid,r));
				r
			| AInstanceField (ethis, fid, is_packed) ->
				let rthis = eval_null_check ctx ethis in
				hold ctx rthis;
				let r = value() in
				free ctx rthis;
				if is_packed then op ctx (ONullCheck r);
				op ctx (OSetField (rthis, fid, r));
				r
			| ALocal (v,l) ->
				let r = value() in
				push_op ctx (OMov (l, r));
				add_assign ctx v;
				r
			| AArray (ra,(at,vt),ridx) ->
				hold ctx ra;
				hold ctx ridx;
				let v = cast_to ctx (value()) (match at with HUI16 | HUI8 -> HI32 | _ -> at) e.epos in
				hold ctx v;
				(* bounds check against length *)
				(match at with
				| HDyn ->
					(* call setDyn() *)
					op ctx (OCallMethod (alloc_tmp ctx HVoid,1,[ra;ridx;cast_to ctx v (if is_dynamic at then at else HDyn) e.epos]));
				| _ ->
					let len = alloc_tmp ctx HI32 in
					op ctx (OField (len,ra,0)); (* length *)
					let j = jump ctx (fun i -> OJULt (ridx,len,i)) in
					op ctx (OCall2 (alloc_tmp ctx HVoid, alloc_fun_path ctx (array_class ctx at).cl_path "__expand", ra, ridx));
					j();
					match get_group at with
					| GInt | GFloat ->
						let b = alloc_tmp ctx HBytes in
						op ctx (OField (b,ra,1));
						write_mem ctx b (shl ctx ridx (type_size_bits at)) at v
					| _ ->
						let arr = alloc_tmp ctx (HArray vt) in
						op ctx (OField (arr,ra,1));
						op ctx (OSetArray (arr,ridx,cast_to ctx v (if is_dynamic at then at else HDyn) e.epos))
				);
				free ctx v;
				free ctx ra;
				free ctx ridx;
				v
			| ACArray (ra, t, ridx) ->
				hold ctx ra;
				hold ctx ridx;
				let v = eval_to ctx e2 t in
				op ctx (OSetArray (ra,ridx,v));
				free ctx ridx;
				free ctx ra;
				v
			| ADynamic (ethis,f) ->
				let obj = eval_null_check ctx ethis in
				hold ctx obj;
				let r = eval_expr ctx e2 in
				free ctx obj;
				op ctx (ODynSet (obj,f,r));
				r
			| ACaptured index ->
				let r = value() in
				op ctx (OSetEnumField (ctx.m.mcaptreg,index,r));
				r
			| AEnum _ | ANone | AInstanceFun _ | AInstanceProto _ | AStaticFun _ | AVirtualMethod _ ->
				die "" __LOC__)
		| OpBoolOr ->
			let r = alloc_tmp ctx HBool in
			let j = jump_expr ctx e1 true in
			let j2 = jump_expr ctx e2 true in
			op ctx (OBool (r,false));
			let jend = jump ctx (fun b -> OJAlways b) in
			j();
			j2();
			op ctx (OBool (r,true));
			jend();
			r
		| OpBoolAnd ->
			let r = alloc_tmp ctx HBool in
			let j = jump_expr ctx e1 false in
			let j2 = jump_expr ctx e2 false in
			op ctx (OBool (r,true));
			let jend = jump ctx (fun b -> OJAlways b) in
			j();
			j2();
			op ctx (OBool (r,false));
			jend();
			r
		| OpAssignOp bop ->
			(match get_access ctx e1 with
			| ALocal (v,l) ->
				let r = eval_to ctx { e with eexpr = TBinop (bop,e1,e2) } (to_type ctx e1.etype) in
				push_op ctx (OMov (l, r));
				add_assign ctx v;
				r
			| acc ->
				gen_assign_op ctx acc e1 (fun r ->
					hold ctx r;
					let b = if bop = OpAdd && is_string (rtype ctx r) then to_string ctx (eval_expr ctx e2) e2.epos else eval_to ctx e2 (rtype ctx r) in
					free ctx r;
					arithbinop r r b;
					r))
		| OpInterval | OpArrow | OpIn | OpNullCoal ->
			die "" __LOC__)
	| TUnop (Not,_,v) ->
		let tmp = alloc_tmp ctx HBool in
		let r = eval_to ctx v HBool in
		op ctx (ONot (tmp,r));
		tmp
	| TUnop (Neg,_,v) ->
		let t = to_type ctx e.etype in
		let nt = (match t with HDyn -> HF64 | _ -> t) in
		let tmp = alloc_tmp ctx nt in
		let r = eval_to ctx v nt in
		op ctx (ONeg (tmp,r));
		cast_to ctx tmp t e.epos
	| TUnop (Spread,_,_) ->
		die ~p:e.epos "Unexpected spread operator" __LOC__
	| TUnop (NegBits,_,v) ->
		let t = to_type ctx e.etype in
		let tmp = alloc_tmp ctx t in
		let r = eval_to ctx v t in
		let mask = (match t with
			| HUI8 -> 0xFFl
			| HUI16 -> 0xFFFFl
			| HI32 -> 0xFFFFFFFFl
			| _ -> abort ("Unsupported " ^ tstr t) e.epos
		) in
		hold ctx r;
		let r2 = alloc_tmp ctx t in
		free ctx r;
		op ctx (OInt (r2,alloc_i32 ctx mask));
		op ctx (OXor (tmp,r,r2));
		tmp
	| TUnop (Increment|Decrement as uop,fix,v) ->
		let rec unop r =
			let t = rtype ctx r in
			match get_group t, t with
			| GInt, _ ->
				if uop = Increment then op ctx (OIncr r) else op ctx (ODecr r)
			| GFloat, _ ->
				hold ctx r;
				let tmp = alloc_tmp ctx t in
				free ctx r;
				op ctx (OFloat (tmp,alloc_float ctx 1.));
				if uop = Increment then op ctx (OAdd (r,r,tmp)) else op ctx (OSub (r,r,tmp))
			| GNull, HNull t ->
				hold ctx r;
				let tmp = alloc_tmp ctx t in
				free ctx r;
				op ctx (OSafeCast (tmp,r));
				unop tmp;
				op ctx (OToDyn (r,tmp));
			| _, HDyn when uop = Increment ->
				hold ctx r;
				let tmp = alloc_tmp ctx HDyn in
				free ctx r;
				op ctx (OToDyn (tmp, reg_int ctx 1));
				op ctx (OCall2 (r,alloc_fun_path ctx ([],"Std") "__add__",r,tmp))
			| _, HDyn when uop = Decrement ->
				let r2 = alloc_tmp ctx HF64 in
				hold ctx r2;
				let tmp = alloc_tmp ctx HF64 in
				free ctx r2;
				op ctx (OSafeCast (r2, r));
				op ctx (OFloat (tmp, alloc_float ctx 1.));
				op ctx (OSub (r2, r2, tmp));
				op ctx (OSafeCast (r, r2));
			| _ ->
				die "" __LOC__
		in
		(match get_access ctx v, fix with
		| ALocal (v,r), Prefix ->
			unop r;
			r
		| ALocal (v,r), Postfix ->
			let r2 = alloc_tmp ctx (rtype ctx r) in
			hold ctx r2;
			op ctx (OMov (r2,r));
			unop r;
			free ctx r2;
			r2
		| acc, _ ->
			let ret = ref 0 in
			(match acc with AArray (a,_,idx) -> hold ctx a; hold ctx idx | _ -> ());
			ignore(gen_assign_op ctx acc v (fun r ->
				if fix = Prefix then ret := r else begin
					hold ctx r;
					let tmp = alloc_tmp ctx (rtype ctx r) in
					free ctx r;
					op ctx (OMov (tmp, r));
					ret := tmp;
				end;
				hold ctx !ret;
				unop r;
				r)
			);
			free ctx !ret;
			(match acc with AArray (a,_,idx) -> free ctx a; free ctx idx | _ -> ());
			!ret)
	| TFunction f ->
		let fid = closure_fid ctx in
		let lname = (try List.assq e ctx.m.mlnames with Not_found -> "") in
		let lname = if ctx.m.mlocal = "" then lname else ctx.m.mlocal ^ "." ^ lname in
		let rank = (try Hashtbl.find ctx.m.mlcount lname with Not_found -> 0) in
		Hashtbl.replace ctx.m.mlcount lname (rank + 1);
		let lname = if rank = 0 then lname else lname ^ "#" ^ string_of_int rank in
		let capt = make_fun ~lname ctx ("","") fid f None (Some ctx.m.mcaptured) in
		let r = alloc_tmp ctx (to_type ctx e.etype) in
		if capt == ctx.m.mcaptured then
			op ctx (OInstanceClosure (r, fid, ctx.m.mcaptreg))
		else (match Array.length capt.c_vars with
		| 0 ->
			op ctx (OStaticClosure (r, fid))
		| 1 when not capt.c_group ->
			op ctx (OInstanceClosure (r, fid, eval_var ctx capt.c_vars.(0)))
		| _ ->
			let env = alloc_tmp ctx capt.c_type in
			op ctx (OEnumAlloc (env,0));
			hold ctx env;
			Array.iteri (fun i v -> op ctx (OSetEnumField (env,i,eval_var ctx v))) capt.c_vars;
			free ctx env;
			op ctx (OInstanceClosure (r, fid, env)));
		r
	(* throwing a catch var means we want to rethrow an exception *)
	| TThrow ({ eexpr = TLocal v } as e1) when has_var_flag v VCaught ->
		let r = alloc_tmp ctx HVoid in
		op ctx (ORethrow (eval_to ctx e1 HDyn));
		r
	| TThrow v ->
		op ctx (OThrow (eval_to ctx v HDyn));
		alloc_tmp ctx HDyn
	| TWhile (cond,eloop,NormalWhile) ->
		let oldb = ctx.m.mbreaks and oldc = ctx.m.mcontinues and oldtrys = ctx.m.mloop_trys in
		ctx.m.mbreaks <- [];
		ctx.m.mcontinues <- [];
		ctx.m.mloop_trys <- ctx.m.mtrys;
		let continue_pos = current_pos ctx in
		let ret = jump_back ctx in
		let j = jump_expr ctx cond false in
		ignore(eval_expr ctx eloop);
		set_curpos ctx (max_pos e);
		ret();
		j();
		List.iter (fun f -> f (current_pos ctx)) ctx.m.mbreaks;
		List.iter (fun f -> f continue_pos) ctx.m.mcontinues;
		ctx.m.mbreaks <- oldb;
		ctx.m.mcontinues <- oldc;
		ctx.m.mloop_trys <- oldtrys;
		alloc_tmp ctx HVoid
	| TWhile (cond,eloop,DoWhile) ->
		let oldb = ctx.m.mbreaks and oldc = ctx.m.mcontinues and oldtrys = ctx.m.mloop_trys in
		ctx.m.mbreaks <- [];
		ctx.m.mcontinues <- [];
		ctx.m.mloop_trys <- ctx.m.mtrys;
		let continue_pos = current_pos ctx in
		let ret = jump_back ctx in
		ignore(eval_expr ctx eloop);
		let j = jump_expr ctx cond false in
		ret();
		j();
		List.iter (fun f -> f (current_pos ctx)) ctx.m.mbreaks;
		List.iter (fun f -> f continue_pos) ctx.m.mcontinues;
		ctx.m.mbreaks <- oldb;
		ctx.m.mcontinues <- oldc;
		ctx.m.mloop_trys <- oldtrys;
		alloc_tmp ctx HVoid
	| TCast ({ eexpr = TConst (TInt _ | TFloat _) as ec }, None) ->
		eval_to ctx { e with eexpr = ec } (to_type ctx e.etype)
	| TCast ({ eexpr = TCast (v,None) },None) when not (is_number (to_type ctx e.etype)) ->
		(* coalesce double casts into a single runtime check - temp fix for Map accesses *)
		eval_expr ctx { e with eexpr = TCast(v,None) }
	| TCast (v,None) ->
		let t = to_type ctx e.etype in
		let rv = eval_expr ctx v in
		(match t with
		| HF32 | HF64 when unsigned v.etype ->
			let r = alloc_tmp ctx t in
			op ctx (OToUFloat (r,rv));
			r
		| HDyn when (match rtype ctx rv with HFun _ -> true | _ -> false) ->
			(* if called, a HDyn method will return HDyn, not its usual return type *)
			let r = alloc_tmp ctx t in
			op ctx (OMov (r,rv));
			r
		| _ ->
			cast_to ~force:true ctx rv t e.epos)
	| TArrayDecl el ->
		let r = alloc_tmp ctx (to_type ctx e.etype) in
		let et = (match follow e.etype with TInst (_,[t]) -> to_type ctx t | _ -> die "" __LOC__) in
		let array_bytes bits t tname get_op =
			let b = alloc_tmp ctx HBytes in
			let size = reg_int ctx ((List.length el) lsl bits) in
			op ctx (OCall1 (b,alloc_std ctx "alloc_bytes" [HI32] HBytes,size));
			let idx = reg_int ctx 0 in
			hold ctx idx;
			hold ctx b;
			list_iteri (fun i e ->
				let r = eval_to ctx e t in
				hold ctx r;
				op ctx (get_op b (shl ctx idx bits) r);
				free ctx r;
				op ctx (OIncr idx);
			) el;
			free ctx b;
			free ctx idx;
			op ctx (OCall2 (r, alloc_fun_path ctx (["hl";"types"],"ArrayBase") ("alloc" ^ tname), b, reg_int ctx (List.length el)));
		in
		(match et with
		| HI32 ->
			array_bytes 2 HI32 "I32" (fun b i r -> OSetMem (b,i,r))
		| HUI16 ->
			array_bytes 1 HI32 "UI16" (fun b i r -> OSetUI16 (b,i,r))
		| HUI8 ->
			array_bytes 0 HI32 "UI8" (fun b i r -> OSetUI8 (b,i,r))
		| HF32 ->
			array_bytes 2 HF32 "F32" (fun b i r -> OSetMem (b,i,r))
		| HF64 ->
			array_bytes 3 HF64 "F64" (fun b i r -> OSetMem (b,i,r))
		| HI64 ->
			array_bytes 3 HI64 "I64" (fun b i r -> OSetMem (b,i,r))
		| HGUID ->
			array_bytes 3 HGUID "GUID" (fun b i r -> OSetMem (b,i,r))
		| _ ->
			let at = if is_dynamic et then et else HDyn in
			let size = reg_int ctx (List.length el) in
			let a = alloc_array ctx size at in
			hold ctx a;
			list_iteri (fun i e ->
				let r = eval_to ctx e at in
				op ctx (OSetArray (a,reg_int ctx i,r));
			) el;
			free ctx a;
			let tmp = if et = HDyn then alloc_tmp ctx (class_type ctx ctx.array_impl.aobj [] false) else r in
			op ctx (OCall1 (tmp, alloc_fun_path ctx (["hl";"types"],"ArrayObj") "alloc", a));
			if tmp <> r then begin
				let re = alloc_tmp ctx HBool in
				op ctx (OBool (re,true));
				let ren = alloc_tmp ctx (HRef HBool) in
				op ctx (ORef (ren, re));
				op ctx (OCall2 (r, alloc_fun_path ctx (["hl";"types"],"ArrayDyn") "alloc", tmp, ren));
			end;
		);
		r
	| TArray _ ->
		(match get_access ctx e with
		| AArray (a,at,idx) ->
			array_read ctx a at idx e.epos
		| ACArray (a,t,idx) ->
			let tmp = alloc_tmp ctx t in
			op ctx (OGetArray (tmp,a,idx));
			tmp
		| _ ->
			die "" __LOC__)
	| TMeta (_,e) ->
		eval_expr ctx e
	| TSwitch {switch_subject = en;switch_cases = cases;switch_default = def} ->
		let rt = to_type ctx e.etype in
		let r = alloc_tmp ctx rt in
		(try
			let max = ref (-1) in
			let get_int e =
				match e.eexpr with
				| TConst (TInt i) ->
					let v = Int32.to_int i in
					if Int32.of_int v <> i then raise Exit;
					v
				| _ ->
					raise Exit
			in
			List.iter (fun case ->
				List.iter (fun v ->
					let i = get_int v in
					if i < 0 then raise Exit;
					if i > !max then max := i;
				) case.case_patterns;
			) cases;
			if !max > 255 || cases = [] then raise Exit;
			let ridx = eval_to ctx en HI32 in
			let indexes = Array.make (!max + 1) 0 in
			op ctx (OSwitch (ridx,indexes,0));
			let switch_pos = current_pos ctx in
			(match def with
			| None ->
				if rt <> HVoid then set_default ctx r;
			| Some e ->
				let re = eval_to ctx e rt in
				if rt <> HVoid then op ctx (OMov (r,re)));
			let jends = ref [jump ctx (fun i -> OJAlways i)] in
			List.iter (fun {case_patterns = values;case_expr = ecase} ->
				List.iter (fun v ->
					Array.set indexes (get_int v) (current_pos ctx - switch_pos)
				) values;
				let re = eval_to ctx ecase rt in
				if rt <> HVoid then op ctx (OMov (r,re));
				jends := jump ctx (fun i -> OJAlways i) :: !jends
			) cases;
			set_op ctx (switch_pos - 1) (OSwitch (ridx,indexes,current_pos ctx - switch_pos));
			List.iter (fun j -> j()) (!jends);
		with Exit ->
			let jends = ref [] in
			let rvalue = eval_expr ctx en in
			let loop {case_patterns = cases;case_expr = e} =
				hold ctx rvalue;
				let ok = List.map (fun c ->
					let ct = common_type ctx en c true c.epos in
					match c.eexpr, ct with
					| TConst (TString str), HObj { pname = "String" } ->
						let jnull = jump ctx (fun n -> OJNull (rvalue,n)) in

						(* compare len *)
						let rlen = alloc_tmp ctx HI32 in
						op ctx (OField (rlen, rvalue, 1));
						hold ctx rlen;
						let str, len = to_utf8 str c.epos in
						let rlen2 = reg_int ctx len in
						let jdiff = jump ctx (fun n -> OJNotEq (rlen, rlen2, n)) in
						free ctx rlen;

						(* compare data *)
						let rbytes = alloc_tmp ctx HBytes in
						op ctx (OField (rbytes, rvalue, 0));
						hold ctx rbytes;
						let rbytes2 = alloc_tmp ctx HBytes in
						op ctx (OString (rbytes2,alloc_string ctx str));
						let result = alloc_tmp ctx HI32 in
						op ctx (OCall3 (result, alloc_std ctx "string_compare" [HBytes;HBytes;HI32] HI32,rbytes,rbytes2,rlen));
						free ctx rbytes;

						hold ctx result;
						let zero = reg_int ctx 0 in
						let jok = jump ctx (fun n -> OJEq (result, zero, n)) in
						free ctx result;

						jnull();
						jdiff();
						jok


					| _ ->
						let r = eval_to ctx c ct in
						jump ctx (fun n -> OJEq (r,rvalue,n))
				) cases in
				free ctx rvalue;
				(fun() ->
					List.iter (fun f -> f()) ok;
					let re = eval_to ctx e rt in
					if rt <> HVoid then op ctx (OMov (r,re));
					jends := jump ctx (fun n -> OJAlways n) :: !jends)
			in
			let all = List.map loop cases in
			(match def with
			| None ->
				if rt <> HVoid then op ctx (ONull r)
			| Some e ->
				let rdef = eval_to ctx e rt in
				if rt <> HVoid then op ctx (OMov (r,rdef)));
			jends := jump ctx (fun n -> OJAlways n) :: !jends;
			List.iter (fun f -> f()) all;
			List.iter (fun j -> j()) (!jends);
		);
		r
	| TEnumParameter (ec,f,index) ->
		let pt, is_single = (match to_type ctx ec.etype with
			| HEnum e ->
				let _,_,args = e.efields.(f.ef_index) in
				args.(index), Array.length e.efields = 1
			| _ -> die "" __LOC__
		) in
		let er = eval_expr ctx ec in
		if is_single then op ctx (ONullCheck er); (* #7560 *)
		let r = alloc_tmp ctx pt in
		op ctx (OEnumField (r,er,f.ef_index,index));
		cast_to ctx r (to_type ctx e.etype) e.epos
	| TContinue ->
		before_break_continue ctx;
		let pos = current_pos ctx in
		op ctx (OJAlways (-1)); (* loop *)
		ctx.m.mcontinues <- (fun target -> set_op ctx pos (OJAlways (target - (pos + 1)))) :: ctx.m.mcontinues;
		alloc_tmp ctx HVoid
	| TBreak ->
		before_break_continue ctx;
		let pos = current_pos ctx in
		op ctx (OJAlways (-1)); (* loop *)
		ctx.m.mbreaks <- (fun target -> set_op ctx pos (OJAlways (target - (pos + 1)))) :: ctx.m.mbreaks;
		alloc_tmp ctx HVoid
	| TTry (etry,catches) ->
		let pos = current_pos ctx in
		let rtrap = alloc_tmp ctx HDyn in
		op ctx (OTrap (rtrap,-1)); (* loop *)
		ctx.m.mtrys <- ctx.m.mtrys + 1;
		let has_wildcard = List.exists (fun (v,_) -> Meta.has Meta.ExceptionTypeCheck v.v_meta) catches in
		if compare_version ctx.hl_ver "1.16.0" >= 0 && not has_wildcard then begin
			let catched_types = ref [] in
			let rec find_meta e =
				(match e.eexpr with
				(* Std.isOfType(e, t) *)
				| TMeta ((Meta.ExceptionTypeCheck,_,_),{eexpr=TCall(_,_::[{eexpr=TTypeExpr(mt)}])})
				| TMeta ((Meta.ExceptionTypeCheck,_,_),{eexpr=TUnop(Not,Prefix,{eexpr=TCall(_,_::[{eexpr=TTypeExpr(mt)}])})}) ->
					catched_types := fst (type_global ctx mt e.epos) :: !catched_types
				| TTry _ -> ()
				| _ -> Type.iter find_meta e
				)
			in
			List.iter (fun (_,texpr) -> Type.iter find_meta texpr) catches;
			List.iter (fun gt -> op ctx (OCatch gt)) (List.rev !catched_types);
		end;
		let tret = to_type ctx e.etype in
		let result = alloc_tmp ctx tret in
		let r = eval_expr ctx etry in
		if tret <> HVoid then op ctx (OMov (result,cast_to ctx r tret etry.epos));
		ctx.m.mtrys <- ctx.m.mtrys - 1;
		op ctx (OEndTrap true);
		let j = jump ctx (fun n -> OJAlways n) in
		set_op ctx pos (OTrap (rtrap, current_pos ctx - (pos + 1)));
		let rec loop l =
			match l with
			| [] ->
				op ctx (ORethrow rtrap);
				[]
			| (v,ec) :: next ->
				let rv = alloc_var ctx v true in
				let jnext = if follow v.v_type == t_dynamic then begin
					op ctx (OMov (rv, rtrap));
					(fun() -> ())
				end else
					let ct = (match follow v.v_type with
					| TInst (c,_) -> TClassDecl c
					| TAbstract (a,_) -> TAbstractDecl a
					| TEnum (e,_) -> TEnumDecl e
					| _ -> die "" __LOC__
					) in
					hold ctx rtrap;
					let r = type_value ctx ct ec.epos in
					let rd = alloc_tmp ctx HDyn in
					free ctx rtrap;
					op ctx (OCall2 (rd, alloc_fun_path ctx (["hl"],"BaseType") "downcast",r,rtrap));
					let jnext = jump ctx (fun n -> OJNull (rd,n)) in
					op ctx (OMov (rv, unsafe_cast_to ~debugchk:false ctx rd (to_type ctx v.v_type) ec.epos));
					add_assign ctx v;
					jnext
				in
				let r = eval_expr ctx ec in
				if tret <> HVoid then op ctx (OMov (result,cast_to ctx r tret ec.epos));
				if follow v.v_type == t_dynamic then [] else
				let jend = jump ctx (fun n -> OJAlways n) in
				jnext();
				jend :: loop next
		in
		List.iter (fun j -> j()) (loop catches);
		j();
		result
	| TTypeExpr t ->
		type_value ctx t e.epos
	| TCast (ev,Some _) ->
		let t = to_type ctx e.etype in
		let re = eval_expr ctx ev in
		let rt = alloc_tmp ctx t in
		if safe_cast (rtype ctx re) t then
			op ctx (OMov (rt,re))
		else (match Abstract.follow_with_abstracts e.etype with
		| TInst(c,_) when (has_class_flag c CInterface) ->
			hold ctx re;
			let c = eval_to ctx { eexpr = TTypeExpr(TClassDecl c); epos = e.epos; etype = t_dynamic } (class_type ctx ctx.base_type [] false) in
			hold ctx c;
			let rb = alloc_tmp ctx HBool in
			op ctx (OCall2 (rb, alloc_fun_path ctx (["hl"],"BaseType") "check",c,re));
			let jnext = jump ctx (fun n -> OJTrue (rb,n)) in
			let jnext2 = jump ctx (fun n -> OJNull (re,n)) in
			op ctx (OThrow (make_string ctx "Cast error" e.epos));
			jnext();
			jnext2();
			op ctx (OMov (rt, unsafe_cast_to ~debugchk:false ctx re (to_type ctx e.etype) e.epos));
			free ctx c;
			free ctx re;
		| _ ->
			op ctx (OSafeCast (rt,re)));
		rt
	| TIdent s ->
		abort ("Unbound identifier " ^ s) e.epos

and gen_assign_op ctx acc e1 f =
	let f r =
		match rtype ctx r with
		| HNull t ->
			let r2 = alloc_tmp ctx t in
			op ctx (OSafeCast (r2,r));
			let r3 = alloc_tmp ctx (HNull t) in
			op ctx (OToDyn (r3,f r2));
			r3
		| _ ->
			f r
	in
	match acc with
	| AInstanceField (eobj, findex, _) ->
		let robj = eval_null_check ctx eobj in
		hold ctx robj;
		let t = real_type ctx e1 in
		let r = alloc_tmp ctx t in
		op ctx (OField (r,robj,findex));
		let r = cast_to ctx r (to_type ctx e1.etype) e1.epos in
		let r = f r in
		free ctx robj;
		op ctx (OSetField (robj,findex,cast_to ctx r t e1.epos));
		r
	| AStaticVar (g,t,fid) ->
		let o = alloc_tmp ctx t in
		op ctx (OGetGlobal (o,g));
		let r = alloc_tmp ctx (to_type ctx e1.etype) in
		op ctx (OField (r,o,fid));
		hold ctx o;
		let r = f r in
		free ctx o;
		op ctx (OSetField (o,fid,r));
		r
	| AGlobal g ->
		let r = alloc_tmp ctx (to_type ctx e1.etype) in
		op ctx (OGetGlobal (r,g));
		let r = f r in
		op ctx (OSetGlobal (g,r));
		r
	| ACaptured idx ->
		let r = alloc_tmp ctx (to_type ctx e1.etype) in
		op ctx (OEnumField (r, ctx.m.mcaptreg, 0, idx));
		let r = f r in
		op ctx (OSetEnumField (ctx.m.mcaptreg,idx,r));
		r
	| AArray (ra,(at,vt),ridx) ->
		hold ctx ra;
		hold ctx ridx;
		let r = (match at with
		| HDyn ->
			(* call getDyn() *)
			let r = alloc_tmp ctx HDyn in
			op ctx (OCallMethod (r,0,[ra;ridx]));
			let r = f r in
			(* call setDyn() *)
			op ctx (OCallMethod (alloc_tmp ctx HVoid,1,[ra;ridx;r]));
			r
		| _ ->
			(* bounds check against length *)
			let len = alloc_tmp ctx HI32 in
			op ctx (OField (len,ra,0)); (* length *)
			let j = jump ctx (fun i -> OJULt (ridx,len,i)) in
			op ctx (OCall2 (alloc_tmp ctx HVoid, alloc_fun_path ctx (array_class ctx at).cl_path "__expand", ra, ridx));
			j();
			match get_group at with
			| GInt | GFloat ->
				let hbytes = alloc_tmp ctx HBytes in
				op ctx (OField (hbytes, ra, 1));
				let ridx = shl ctx ridx (type_size_bits at) in
				hold ctx ridx;
				hold ctx hbytes;
				let r = alloc_tmp ctx at in
				read_mem ctx r hbytes ridx at;
				let r = f r in
				write_mem ctx hbytes ridx at r;
				free ctx ridx;
				free ctx hbytes;
				r
			| _ ->
				let arr = alloc_tmp ctx (HArray vt) in
				op ctx (OField (arr,ra,1));
				let r = alloc_tmp ctx at in
				op ctx (OGetArray (r,arr,ridx));
				hold ctx arr;
				let r = f r in
				free ctx arr;
				op ctx (OSetArray (arr,ridx,r));
				r
		) in
		free ctx ra;
		free ctx ridx;
		r
	| ADynamic (eobj, fid) ->
		let robj = eval_null_check ctx eobj in
		hold ctx robj;
		let t = real_type ctx e1 in
		let r = alloc_tmp ctx t in
		op ctx (ODynGet (r,robj,fid));
		let r = cast_to ctx r (to_type ctx e1.etype) e1.epos in
		let r = f r in
		let r = cast_to ctx r t e1.epos in
		free ctx robj;
		op ctx (ODynSet (robj,fid,r));
		r
	| ANone | ALocal _ | AStaticFun _ | AInstanceFun _ | AInstanceProto _ | AVirtualMethod _ | AEnum _ | ACArray _ ->
		die "" __LOC__

and build_capture_vars ctx f =
	let ignored_vars = ref PMap.empty in
	let used_vars = ref PMap.empty in
	(* get all captured vars in scope, ignore vars that are declared *)
	let decl_var v =
		if has_var_flag v VCaptured then ignored_vars := PMap.add v.v_id () !ignored_vars
	in
	let use_var v =
		if has_var_flag v VCaptured then used_vars := PMap.add v.v_id v !used_vars
	in
	let rec loop e =
		(match e.eexpr with
		| TLocal v ->
			use_var v;
		| TVar (v,_) ->
			decl_var v
		| TTry (_,catches) ->
			List.iter (fun (v,_) -> decl_var v) catches
		| TFunction f ->
			List.iter (fun (v,_) -> decl_var v) f.tf_args;
		| _ ->
			()
		);
		Type.iter loop e
	in
	List.iter (fun (v,_) -> decl_var v) f.tf_args;
	loop f.tf_expr;
	let cvars = Array.of_list (PMap.fold (fun v acc -> if PMap.mem v.v_id !ignored_vars then acc else v :: acc) !used_vars []) in
	Array.sort (fun v1 v2 -> v1.v_id - v2.v_id) cvars;
	let indexes = ref PMap.empty in
	let v0t = (if Array.length cvars = 1 then to_type ctx cvars.(0).v_type else HDyn) in
	let ct, group = (match Array.length cvars with
		| 0 -> HVoid, false
		| 1 when is_nullable v0t -> v0t, false
		| _ ->
			Array.iteri (fun i v -> indexes := PMap.add v.v_id i !indexes) cvars;
			let ctypes = Array.map (fun v -> to_type ctx v.v_type) cvars in
			let ct = tuple_type ctx (Array.to_list ctypes) in
			ct, true
	) in
	{
		c_map = !indexes;
		c_vars = cvars;
		c_type = ct;
		c_group = group;
	}

(* the function of an enum constructor used as a value: the function of the
   constructor (the linker generates it) *)
and enum_closure ctx en index =
	ignore (enum_class ctx en);
	alloc_fun_path ctx en.e_path (List.nth en.e_names index)

(* the function of a local function, named after its owner and its number in it *)
and closure_fid ctx =
	let k = ctx.cur.g_closures in
	ctx.cur.g_closures <- k + 1;
	alloc_fun_path ctx ctx.cur.g_path ("#" ^ string_of_int k)

(* the wrappers are generated by each class for itself, named after it; the
   VM identifies one by this name and its type, a class having at most one
   wrapper of a type *)
and wrapper_name path =
	if path = ([],"") then "$wrap" else "$wrap." ^ s_type_path path

and gen_method_wrapper ctx rt t p =
	try
		PMap.find (rt,t) ctx.cur.g_wrappers
	with Not_found ->
		let k = ctx.cur.g_nwrappers in
		ctx.cur.g_nwrappers <- k + 1;
		let fid = alloc_fun_path ctx ctx.cur.g_path ("#w" ^ string_of_int k) in
		ctx.cur.g_wrappers <- PMap.add (rt,t) fid ctx.cur.g_wrappers;
		let old = ctx.m in
		let targs, tret = (match t with HFun (args, ret) -> args, ret | _ -> die "" __LOC__) in
		let iargs, iret = (match rt with HFun (args, ret) -> args, ret | _ -> die "" __LOC__) in
		ctx.m <- method_context fid HDyn null_capture false;
		set_curpos ctx p;
		let rfun = alloc_tmp ctx rt in
		let rargs = List.map (fun t ->
			let r = alloc_tmp ctx t in
			hold ctx r;
			r
		) targs in
		let casts = List.map2 (fun r t -> let r2 = cast_to ~force:true ctx r t p in hold ctx r2; free ctx r; r2) rargs iargs in
		List.iter (free ctx) casts;
		let rret = alloc_tmp ctx iret in
		op ctx (OCallClosure (rret,rfun,casts));
		op ctx (ORet (cast_to ctx rret tret p));
		let f = {
			fpath = "","";
			findex = fid;
			ftype = HFun (rt :: targs, tret);
			regs = LargeArray.of_dynarray ctx.m.mregs;
			code = LargeArray.of_dynarray ctx.m.mops;
			debug = make_debug ctx ctx.m.mdebug;
			assigns = make_assigns ctx.m.massign;
			need_opt = false;
			flocal = if ctx.hl2 then alloc_string ctx (wrapper_name ctx.cur.g_path) else -1;
		} in
		ctx.m <- old;
		DynArray.add ctx.cur.g_funs f;
		fid

and make_fun ?gen_content ?lname ctx name fidx f cthis cparent =
	let old = ctx.m in
	let capt = build_capture_vars ctx f in
	let has_captured_vars = Array.length capt.c_vars > 0 in
	let capt, use_parent_capture = (match cparent with
		| Some cparent when has_captured_vars && List.for_all (fun v -> PMap.mem v.v_id cparent.c_map) (Array.to_list capt.c_vars) -> cparent, true
		| _ -> capt, false
	) in

	ctx.m <- method_context fidx (to_type ctx f.tf_type) capt (cthis <> None);
	(match lname with
	| Some n ->
		ctx.m.mlocal <- n;
		ctx.m.mlnames <- old.mlnames;
		ctx.m.mlcount <- old.mlcount
	| None ->
		if ctx.hl2 then ctx.m.mlnames <- local_function_names f.tf_expr);

	set_curpos ctx f.tf_expr.epos;

	let tthis = (match cthis with
	| None -> None
	| Some c ->
		let t = to_type ctx (TInst (c,[])) in
		hold ctx (alloc_tmp ctx t); (* index 0 *)
		Some t
	) in

	let rcapt = match has_captured_vars && cparent <> None with
		| true when capt.c_group ->
			let r = alloc_tmp ctx capt.c_type in
			hold ctx r;
			Some r
		| true ->
			Some (alloc_var ctx capt.c_vars.(0) true)
		| false ->
			None
	in

	let args = List.map (fun (v,o) ->
		let t = to_type ctx v.v_type in
		let r = alloc_var ctx (if o = None then v else { v with v_type = if not (is_nullable t) then TAbstract(ctx.ref_abstract,[v.v_type]) else v.v_type }) true in
		add_assign ~force:true ctx v; (* record var name *)
		rtype ctx r
	) f.tf_args in

	if has_captured_vars then ctx.m.mcaptreg <- (match rcapt with
		| None when not capt.c_group ->
			-1
		| None ->
			let r = alloc_tmp ctx capt.c_type in
			hold ctx r;
			op ctx (OEnumAlloc (r,0));
			add_capture ctx r;
			r
		| Some r ->
			add_capture ctx r;
			r
	);

	List.iter (fun (v, o) ->
		let r = alloc_var ctx v false in
		let vt = to_type ctx v.v_type in
		let capt = captured_index ctx v in
		(match o with
		| None | Some {eexpr = TConst TNull} -> ()
		| Some c when not (is_nullable vt) ->
			(* if optional but not null, turn into a not nullable here *)
			let j = jump ctx (fun n -> OJNotNull (r,n)) in
			let t = alloc_tmp ctx vt in
			(match get_group vt with
			| GInt ->
				(match c.eexpr with
				| TConst (TInt i) -> op ctx (OInt (t,alloc_i32 ctx i))
				| TConst (TFloat s) -> op ctx (OInt (t,alloc_i32 ctx  (Int32.of_float (float_of_string s))))
				| _ -> op ctx (OMov (t,eval_to ctx c vt)))
			| GFloat ->
				(match c.eexpr with
				| TConst (TInt i) -> op ctx (OFloat (t,alloc_float ctx (Int32.to_float i)))
				| TConst (TFloat s) -> op ctx (OFloat (t,alloc_float ctx  (float_of_string s)))
				| _ -> op ctx (OMov (t,eval_to ctx c vt)))
			| GBool ->
				(match c.eexpr with
				| TConst (TBool b) -> op ctx (OBool (t,b))
				| _ -> op ctx (OMov (t,eval_to ctx c vt)))
			| _ ->
				op ctx (OMov (t,eval_to ctx c vt)));
			if capt = None then add_assign ctx v;
			let jend = jump ctx (fun n -> OJAlways n) in
			j();
			op ctx (OUnref (t,r));
			if capt = None then add_assign ctx v;
			jend();
			Hashtbl.replace ctx.m.mvars v.v_id t;
			free ctx r;
			hold ctx t
		| Some c ->
			let j = jump ctx (fun n -> OJNotNull (r,n)) in
			(match c.eexpr with
			| TConst (TNull | TThis | TSuper) -> die "" __LOC__
			| TConst (TInt i) when (match to_type ctx (Abstract.follow_with_abstracts v.v_type) with HUI8 | HUI16 | HI32 | HI64 | HDyn -> true | _ -> false) ->
				let tmp = alloc_tmp ctx HI32 in
				op ctx (OInt (tmp, alloc_i32 ctx i));
				op ctx (OToDyn (r, tmp));
			| TConst (TFloat s) when (match to_type ctx (Abstract.follow_with_abstracts v.v_type) with HUI8 | HUI16 | HI32 | HI64 -> true | _ -> false) ->
				let tmp = alloc_tmp ctx HI32 in
				op ctx (OInt (tmp, alloc_i32 ctx (Int32.of_float (float_of_string s))));
				op ctx (OToDyn (r, tmp));
			| TConst (TInt i) ->
				let tmp = alloc_tmp ctx HF64 in
				op ctx (OFloat (tmp, alloc_float ctx (Int32.to_float i)));
				op ctx (OToDyn (r, tmp));
			| TConst (TFloat s) ->
				let tmp = alloc_tmp ctx HF64 in
				op ctx (OFloat (tmp, alloc_float ctx (float_of_string s)));
				op ctx (OToDyn (r, tmp));
			| TConst (TBool b) ->
				let tmp = alloc_tmp ctx HBool in
				op ctx (OBool (tmp, b));
				op ctx (OToDyn (r, tmp));
			| TConst (TString s) ->
				op ctx (OMov (r, make_string ctx s f.tf_expr.epos))
			| _ ->
				op ctx (OMov (r, eval_to ctx c vt))
			);
			j();
		);
		(match capt with
		| None -> ()
		| Some index ->
			op ctx (OSetEnumField (ctx.m.mcaptreg, index, alloc_var ctx v false)));
	) f.tf_args;

	let tret = to_type ctx f.tf_type in
	(match gen_content with
	| None ->
		ignore(eval_expr ctx f.tf_expr);
		let rec has_final_jump e =
			(* prevents a jump outside function bounds error *)
			match e.eexpr with
			| TBlock el -> (match List.rev el with e :: _ -> has_final_jump e | [] -> true)
			| TParenthesis e -> has_final_jump e
			| TReturn _ -> false
			| _ -> true
		in
		set_curpos ctx (max_pos f.tf_expr);
		if tret = HVoid then
			op ctx (ORet (alloc_tmp ctx HVoid))
		else if has_final_jump f.tf_expr then begin
			let r = alloc_tmp ctx tret in
			(match get_group tret with
			| GInt -> op ctx (OInt (r,alloc_i32 ctx 0l))
			| GFloat -> op ctx (OFloat (r,alloc_float ctx 0.))
			| GBool -> op ctx (OBool (r,false))
			| _ -> op ctx (ONull r));
			op ctx (ORet r)
		end;
	| Some f ->
		f());

	let fargs = (match tthis with None -> [] | Some t -> [t]) @ (match rcapt with None -> [] | Some r -> [rtype ctx r]) @ args in
	let hlf = {
		fpath = name;
		findex = fidx;
		ftype = HFun (fargs, tret);
		regs = LargeArray.of_dynarray ctx.m.mregs;
		code = LargeArray.of_dynarray ctx.m.mops;
		debug = make_debug ctx ctx.m.mdebug;
		assigns = make_assigns ~sorted:true ctx.m.massign;
		need_opt = (gen_content = None || name <> ("",""));
		flocal = (match lname with Some n when ctx.hl2 -> alloc_string ctx n | _ -> -1);
	} in
	ctx.m <- old;
	DynArray.add ctx.cur.g_funs hlf;
	capt

let add_native ctx c f lib name =
	let fid = alloc_fid ctx c f in
	ignore(lookup ctx.cnatives (name ^ "@" ^ lib,fid) (fun() ->
		(alloc_string ctx lib, alloc_string ctx name,to_type ctx f.cf_type,fid)
	));
	DynArray.add ctx.cur.g_natives fid

(* the functions having a [@:hlNoStore], see Hlescape *)
let get_no_store com =
	let ns = { Hlescape.ns_natives = Hashtbl.create 0; ns_functions = Hashtbl.create 0 } in
	let add c static f names =
		let args = match follow f.cf_type with TFun (args,_) -> List.map (fun (n,_,_) -> n) args | _ -> [] in
		let args = if static then args else "this" :: args in
		let is_listed n = names = [] || List.exists (function (EConst (Ident n2),_) -> n = n2 | _ -> false) names in
		let rec loop = function
			| (Meta.HlNative,[(EConst(String(lib,_)),_);(EConst(String(name,_)),_)],_) :: _ -> ns.ns_natives, (lib,name)
			| (Meta.HlNative,[(EConst(String(lib,_)),_)],_) :: _ -> ns.ns_natives, (lib,f.cf_name)
			| (Meta.HlNative,_,_) :: _ -> ns.ns_natives, ("std",f.cf_name)
			| _ :: l -> loop l
			| [] -> ns.ns_functions, (s_type_path c.cl_path,f.cf_name)
		in
		let h, key = loop f.cf_meta in
		Hashtbl.replace h key (Array.of_list (List.map is_listed args))
	in
	List.iter (function
		| TClassDecl c ->
			let check static f = List.iter (fun (m,names,_) -> if m = Meta.HlNoStore then add c static f names) f.cf_meta in
			List.iter (check true) c.cl_ordered_statics;
			List.iter (check false) c.cl_ordered_fields;
			Option.may (check false) c.cl_constructor
		| _ -> ()
	) com.types;
	ns

let generate_static ctx c f =
	match f.cf_kind with
	| Var _ ->
		()
	| Method _ when has_class_field_flag f CfExtern ->
		()
	| Method m ->
		let add_native lib name = add_native ctx c f lib name in
		let rec loop = function
			| (Meta.HlNative,[(EConst(String(lib,_)),_);(EConst(String(name,_)),_)] ,_ ) :: _ ->
				add_native lib name
			| (Meta.HlNative,[(EConst(String(lib,_)),_)] ,_ ) :: _ ->
				add_native lib f.cf_name
			| (Meta.HlNative,[(EConst(Float(ver,_)),_)] ,_ ) :: _ ->
				if compare_version ctx.hl_ver (ver ^ ".0") < 0 then
					let gen_content() =
						op ctx (OThrow (make_string ctx ("Requires compiling with -D hl-ver=" ^ ver ^ ".0 or higher") null_pos));
					in
					(match f.cf_expr with
					| Some { eexpr = TFunction fn } -> ignore(make_fun ctx ~gen_content (s_type_path c.cl_path,f.cf_name) (alloc_fid ctx c f) fn None None)
					| _ -> if not (has_class_field_flag f CfNoExpr) then abort "Missing function body" f.cf_pos)

				else
				add_native "std" f.cf_name
			| (Meta.HlNative,[] ,_ ) :: _ ->
				add_native "std" f.cf_name
			| (Meta.HlNative,_ ,p) :: _ ->
				abort "Invalid @:hlNative decl" p
			| [] ->
				let gen_content = if is_excluded c then Some (fun() -> op ctx (OAssert 0)) else None in
				(match f.cf_expr with
				| Some { eexpr = TFunction fn } -> ignore(make_fun ?gen_content ctx (s_type_path c.cl_path,f.cf_name) (alloc_fid ctx c f) fn None None)
				| _ -> if not (has_class_field_flag f CfNoExpr) then abort "Missing function body" f.cf_pos)
			| _ :: l ->
				loop l
		in
		loop f.cf_meta


let generate_member ctx c f =
	match f.cf_kind with
	| Var _ -> ()
	| _ when is_extern_field f -> ()
	| Method m ->
		let ff = match f.cf_expr with
			| Some { eexpr = TFunction f } -> f
			| None when has_class_field_flag f CfAbstract ->
				let tl,tr = match follow_with_coro f.cf_type with
					| NotCoro TFun(tl,tr) -> tl,tr
					| Coro(tl,tr) -> Common.expand_coro_type ctx.com.basic tl tr
					| _ -> die "" __LOC__
				in
				let args = List.map (fun (n,o,t) ->
					let v = Type.alloc_var VGenerated n t null_pos in
					(v,if o then Some (mk (TConst TNull) t null_pos) else None)
				) tl in
				{
					tf_args = args;
					tf_type = tr;
					tf_expr = mk (TThrow (mk (TConst TNull) t_dynamic null_pos)) t_dynamic null_pos;
				}
			| _ -> abort "Missing function body" f.cf_pos
		in
		let gen_content = if is_excluded c then Some (fun() -> op ctx (OAssert 0)) else if f.cf_name <> "new" then None else Some (fun() ->

			let o = (match class_type ctx c (extract_param_types c.cl_params) false with
				| HObj o | HStruct o -> o
				| _ -> die "" __LOC__
			) in

			(*
				init dynamic functions
			*)
			List.iter (fun f ->
				match f.cf_kind with
				| Method MethDynamic ->
					let fid, ft = (try get_index f.cf_name o with Not_found -> die "" __LOC__) in
					let fr = alloc_tmp ctx ft in
					op ctx (OGetThis (fr,fid));
					let jnext = jump ctx (fun n -> OJNotNull (fr,n)) in
					let r = alloc_tmp ctx (to_type ctx f.cf_type) in
					op ctx (OInstanceClosure (r,alloc_fid ctx c f,0));
					op ctx (OSetThis (fid,cast_to ctx r ft f.cf_pos));
					jnext();
				| _ -> ()
			) c.cl_ordered_fields;
			ignore(eval_expr ctx ff.tf_expr);
			op ctx (ORet (alloc_tmp ctx HVoid))
		) in
		ignore(make_fun ?gen_content ctx (s_type_path c.cl_path,f.cf_name) (alloc_fid ctx c f) ff (Some c) None);
		if f.cf_name = "toString" && not (has_class_field_flag f CfOverride) && not (PMap.mem "__string" c.cl_fields) && is_to_string f.cf_type then begin
			let p = {f.cf_pos with pmax = f.cf_pos.pmin} in
			(* function __string() { var str = this.toString(); return if (str == null) null else str.bytes; } *)
			let ethis = mk (TConst TThis) (TInst (c,extract_param_types c.cl_params)) p in
			let tstr = mk (TCall (mk (TField (ethis,FInstance(c,extract_param_types c.cl_params,f))) f.cf_type p,[])) ctx.com.basic.tstring p in
			let vtmp = Type.alloc_var VGenerated "str" ctx.com.basic.tstring p in
			let vstr = mk (TLocal vtmp) ctx.com.basic.tstring p in
			let cstr, cf_bytes = (try (match ctx.com.basic.tstring with TInst(c,_) -> c, PMap.find "bytes" c.cl_fields | _ -> die "" __LOC__) with Not_found -> die "" __LOC__) in
			let ebytes = mk (TField (vstr,FInstance (cstr,[],cf_bytes))) cf_bytes.cf_type p in
			let econd = mk (TBinop (OpEq, vstr, mk (TConst TNull) ctx.com.basic.tstring p)) ctx.com.basic.tbool p in
			let efun = mk (TBlock [
				mk (TVar (vtmp,Some tstr)) ctx.com.basic.tvoid p;
				mk (TReturn (Some (mk (TIf (econd, mk (TConst TNull) cf_bytes.cf_type p, Some ebytes)) cf_bytes.cf_type p))) cf_bytes.cf_type p
			]) ctx.com.basic.tvoid p in
			ignore(make_fun ctx (s_type_path c.cl_path,"__string") (alloc_fun_path ctx c.cl_path "__string") { tf_expr = efun; tf_args = []; tf_type = cf_bytes.cf_type; } (Some c) None)
		end

let generate_type ctx t =
	match t with
	| TClassDecl c when (has_class_flag c CInterface) ->
		()
	| TClassDecl c when (has_class_flag c CExtern) ->
		List.iter (fun f ->
			List.iter (fun (name,args,pos) ->
				match name with
				| Meta.HlNative -> generate_static ctx c f
				| _ -> ()
			) f.cf_meta
		) c.cl_ordered_statics
	| TClassDecl c ->
		List.iter (generate_static ctx c) c.cl_ordered_statics;
		(match c.cl_constructor with
		| None -> ()
		| Some f ->
			let merge_inits e =
				match e with
				| Some ({ eexpr = TFunction ({ tf_expr = { eexpr = TBlock el } as ef } as f) } as e) ->
					let merge ei =
						let rec loop ei =
							let ei = Type.map_expr loop ei in
							{ ei with epos = e.epos }
						in
						if ei.epos.pmin < e.epos.pmin || ei.epos.pmax > e.epos.pmax then loop ei else ei
					in
					Some { e with eexpr = TFunction({ f with tf_expr = { ef with eexpr = TBlock (List.map merge el) }}) }
				| _ ->
					e
 			in
			generate_member ctx c { f with cf_expr = merge_inits f.cf_expr });
		List.iter (generate_member ctx c) c.cl_ordered_fields;
	| TEnumDecl _ | TTypeDecl _ | TAbstractDecl _ ->
		()


(* ---------------------------------------------------------------------- *)
(* OBJECTS AND LINKER *)

(* The symbols an object uses, each table in the order of their first use in
   its functions. *)
type obj_syms = {
	s_strings : int array;
	s_ints : int array;
	s_floats : int array;
	s_bytes : int array;
	s_files : int array;
	s_globals : int array;
	s_funs : int array;
	s_types : ttype array;
}

let empty_syms = { s_strings = [||]; s_ints = [||]; s_floats = [||]; s_bytes = [||]; s_files = [||]; s_globals = [||]; s_funs = [||]; s_types = [||] }

(* The generation of a class (or of the entry point, or of the function of an
   enum constructor): its functions, optimized, whose operands are the symbols
   of the context, the natives it declares and the warnings it emitted. It does
   not depend on the other classes nor on the order of the generation; the
   compilation server keeps it, with the context, while the body of the class
   and the declarations do not change, and the linker numbers the symbols of
   all the objects. *)
type hl_object = {
	o_path : path;
	mutable o_funs : fundecl array;
	o_natives : int array;
	o_warnings : (string * pos) list;
	mutable o_syms : obj_syms;
	(* the files of its debug information, as the lexer knew them *)
	mutable o_files : (string * Lexer.lexer_file option) array;
	(* the class and the expressions of its fields: physically the same, or
	   with the same fingerprint (the filters build the expressions again in
	   every compilation of the server) *)
	o_body : Obj.t array;
	mutable o_fps : TFingerprint.t option array;
	(* the module of the class: when it was not typed again, the filters built
	   the same expressions again (the declarations they read are compared) *)
	o_module : module_def;
}

(* What the generation of any class reads of the declarations: the objects
   and the context are kept only when they are the same as in the previous
   compilation. A value is compared physically, structurally, or as metadata;
   a fuzzy item is the same when its values are physically the same or have
   the same fingerprint (the fingerprint only reads the values captured, not
   the entities, which the server may update in place). *)
type struct_item =
	| SValue of Obj.t
	| SMeta of metadata
	| SFuzzy of Obj.t array * (unit -> TFingerprint.t)

(* the items of a type: ranges of the array of the items (start, end) *)
type struct_group = {
	sg_path : path;
	sg_decl : module_type;
	sg_header : int * int;
	sg_statics : (string * int * int) list;
	sg_fields : (string * int * int) list;
	sg_ctor : int * int;
}

(* the generation kept by the compilation server *)
type memo_state = {
	m_ctx : context;
	m_sign : string;
	m_resources : (string * string) list;
	m_struct : struct_item array;
	m_groups : struct_group list;
	m_fps : TFingerprint.t option array;
	m_objects : (string, hl_object) Hashtbl.t;
}

let memo_prev : memo_state option ref = ref None

(* -D hl-memo-trace: why the objects are not kept *)
let memo_trace = ref false

let flags_mask l = lnot (List.fold_left (fun acc f -> acc lor (1 lsl (Obj.magic f : int))) 0 l)

(* the flags that the generator does not read (markers of the filters and of DCE) *)
let memo_field_flags_mask = flags_mask [CfPostProcessed;CfUsed;CfMaybeUsed;CfStructurallyUsed]
let memo_class_flags_mask = flags_mask [CUsed]
let memo_enum_flags_mask = flags_mask [EnUsed]

(* the same entries, or entries equal but for their positions (an entry can
   hold a big expression, such as the source of a shader) *)
let memo_same_meta l1 l2 =
	let rec entries a b = match a,b with
		| [],[] -> true
		| e1 :: a,e2 :: b -> (e1 == e2 || e1 = e2) && entries a b
		| _ -> false
	in
	l1 == l2 || entries l1 l2 ||
	(* the positions in the entries are not read by the generator, nor an entry
	   repeated: a macro adding metadata to a class of another module (domkit
	   adds `@:uiComp` to the class of a component declaration) adds it again
	   when it runs again on the cached class; an entry without arguments only
	   tells its presence (DCE adds its markers to the declarations kept in
	   another order) *)
	let entry_fp e = TFingerprint.with_state ~positions:false (fun h -> TFingerprint.add_meta h [e]) in
	let distinct l = List.rev (List.fold_left (fun acc e -> let fp = entry_fp e in if List.mem fp acc then acc else fp :: acc) [] l) in
	let key l =
		(* the purity that the analyzer infers is not read *)
		let l = List.filter (fun (m,_,_) -> m <> Meta.Pure) l in
		let flags, args = List.partition (fun (_,el,_) -> el = []) l in
		List.sort_uniq compare (List.map (fun (m,_,_) -> m) flags), distinct args
	in
	key l1 = key l2

let fp_types tl = TFingerprint.with_state ~positions:false (fun h -> List.iter (TFingerprint.add_type h) tl)

let struct_items types =
	let items = DynArray.create () in
	let add i = DynArray.add items i in
	let value v = add (SValue (Obj.repr v)) in
	let fuzzy_type t = add (SFuzzy ([|Obj.repr t|],(fun () -> fp_types [t]))) in
	(* the constraints are captured: retyping updates the parameters in place *)
	let params l =
		let cl = List.map (fun ttp -> ttp.ttp_name, get_constraints ttp, ttp.ttp_default) l in
		let captured = Obj.repr l :: List.concat_map (fun (_,c,d) -> [Obj.repr c; Obj.repr d]) cl in
		add (SFuzzy (Array.of_list captured,(fun () -> TFingerprint.with_state ~positions:false (fun h ->
			List.iter (fun (n,c,d) -> TFingerprint.add_string h n; TFingerprint.add_params h c; TFingerprint.add_option h TFingerprint.add_type d) cl
		))))
	in
	let pos () = DynArray.length items in
	let groups = ref [] in
	let field cf =
		value cf.cf_name;
		value cf.cf_kind;
		value (cf.cf_flags land memo_field_flags_mask);
		add (SMeta cf.cf_meta);
		fuzzy_type cf.cf_type;
		(* the constraints of the type parameters give the HL types of the values *)
		params cf.cf_params;
		value (List.length cf.cf_overloads);
		match cf.cf_expr with
		| None -> value 0
		| Some e -> value 1; fuzzy_type e.etype
	in
	let ranged f x = let s = pos () in f x; (s,pos ()) in
	let fields l = List.map (fun cf -> let (s,e) = ranged field cf in (cf.cf_name,s,e)) l in
	let fp_class_ref h (c,tl) = TFingerprint.add_path h c.cl_path; TFingerprint.add_params h tl in
	let fp_field_ref h (t,cf) = TFingerprint.add_type h t; TFingerprint.add_string h cf.cf_name in
	List.iter (fun mt ->
		let start = pos () in
		let group ?(statics=[]) ?(fields=[]) ?(ctor=(0,0)) header_end =
			groups := { sg_path = (t_infos mt).mt_path; sg_decl = mt; sg_header = (start,header_end); sg_statics = statics; sg_fields = fields; sg_ctor = ctor } :: !groups
		in
		value (t_infos mt).mt_path;
		match mt with
		| TClassDecl c ->
			value (c.cl_flags land memo_class_flags_mask);
			add (SMeta c.cl_meta);
			let kind = c.cl_kind and sup = c.cl_super and impl = c.cl_implements and dyn = c.cl_dynamic and acc = c.cl_array_access in
			add (SFuzzy ([|Obj.repr kind;Obj.repr sup;Obj.repr impl;Obj.repr dyn;Obj.repr acc|],(fun () ->
				TFingerprint.with_state ~positions:false (fun h ->
					TFingerprint.add_class_kind h kind;
					TFingerprint.add_option h fp_class_ref sup;
					TFingerprint.add_list h fp_class_ref impl;
					TFingerprint.add_option h TFingerprint.add_type dyn;
					TFingerprint.add_option h TFingerprint.add_type acc
				)
			)));
			params c.cl_params;
			value (c.cl_init <> None);
			let header_end = pos () in
			let statics = fields c.cl_ordered_statics in
			value "";
			let members = fields c.cl_ordered_fields in
			value "";
			let ctor = ranged (fun () -> match c.cl_constructor with Some cf -> field cf | None -> value 0) () in
			group ~statics ~fields:members ~ctor header_end
		| TEnumDecl e ->
			value (e.e_flags land memo_enum_flags_mask);
			add (SMeta e.e_meta);
			value e.e_names;
			List.iter (fun name ->
				let ef = PMap.find name e.e_constrs in
				value ef.ef_index;
				fuzzy_type ef.ef_type;
				add (SMeta ef.ef_meta);
				params ef.ef_params
			) e.e_names;
			group (pos ())
		| TTypeDecl td ->
			add (SMeta td.t_meta);
			fuzzy_type td.t_type;
			params td.t_params;
			group (pos ())
		| TAbstractDecl a ->
			add (SMeta a.a_meta);
			value (a.a_enum,a.a_extern);
			params a.a_params;
			let this = a.a_this and from = a.a_from and to_ = a.a_to and fromf = a.a_from_field and tof = a.a_to_field and impl = a.a_impl in
			let names = (List.map (fun (_,cf) -> cf.cf_name) a.a_ops,List.map (fun (_,_,cf) -> cf.cf_name) a.a_unops,List.map (fun cf -> cf.cf_name) a.a_array,
				List.map (Option.map (fun cf -> cf.cf_name)) [a.a_read;a.a_write;a.a_call;a.a_constructor]) in
			value names;
			add (SFuzzy ([|Obj.repr this;Obj.repr from;Obj.repr to_;Obj.repr fromf;Obj.repr tof;Obj.repr impl|],(fun () ->
				TFingerprint.with_state ~positions:false (fun h ->
					TFingerprint.add_type h this;
					TFingerprint.add_params h from;
					TFingerprint.add_params h to_;
					TFingerprint.add_list h fp_field_ref fromf;
					TFingerprint.add_list h fp_field_ref tof;
					TFingerprint.add_option h (fun h c -> TFingerprint.add_path h c.cl_path) impl
				)
			)));
			group (pos ())
	) types;
	DynArray.to_array items, List.rev !groups

(* whether the item [i] of the previous declarations is the same as the item
   [j] of [items]; the fingerprints computed are kept in [prev.m_fps] and
   [fps] (those of [items], for the next compilation) *)
let same_item prev i items fps j =
	match prev.m_struct.(i), items.(j) with
	| SValue a, SValue b -> a == b || a = b
	| SMeta a, SMeta b -> memo_same_meta a b
	| SFuzzy (ka,fa), SFuzzy (kb,fb) ->
		if Array.length ka = Array.length kb && (try Array.iteri (fun k o -> if o != kb.(k) then raise Exit) ka; true with Exit -> false) then begin
			fps.(j) <- prev.m_fps.(i);
			true
		end else begin
			let old = match prev.m_fps.(i) with Some fp -> fp | None -> let fp = fa () in prev.m_fps.(i) <- Some fp; fp in
			let fp = match fps.(j) with Some fp -> fp | None -> let fp = fb () in fps.(j) <- Some fp; fp in
			old = fp
		end
	| _ -> false

(* What changed in the declarations: the HL types to build again (the
   instances and the statics of classes, the enums), the functions whose
   declaration changed, by name and class; [None] when the generation starts
   from scratch (a typedef or an abstract changed, or an extern class, or a
   native). *)
type memo_changes = {
	mc_instances : (path, unit) Hashtbl.t;
	mc_statics : (path, unit) Hashtbl.t;
	mc_enums : (path, unit) Hashtbl.t;
	mc_removed : (path, module_type) Hashtbl.t;
	mutable mc_funs : (string * path) list;
}

(* The declarations of a type compared with the previous ones: whether its
   header and its constructor are the same, the names of the statics and of
   the fields that changed (or were added or removed) and whether their order
   is the same. *)
type group_diff = {
	gd_header : bool;
	gd_statics : string list * bool;
	gd_fields : string list * bool;
	gd_ctor : bool;
}

let group_diff prev items fps og g =
	let same (a0,a1) (b0,b1) =
		a1 - a0 = b1 - b0 &&
		let rec loop k = k >= a1 - a0 || (same_item prev (a0 + k) items fps (b0 + k) && loop (k + 1)) in
		loop 0
	in
	let fields ol nl =
		let table l = let h = Hashtbl.create (List.length l) in List.iter (fun (n,s,e) -> Hashtbl.replace h n (s,e)) l; h in
		let old = table ol and cur = table nl in
		let changed = List.filter_map (fun (n,s,e) ->
			match Hashtbl.find_opt old n with
			| Some r when same r (s,e) -> None
			| _ -> Some n
		) nl in
		let removed = List.filter_map (fun (n,_,_) -> if Hashtbl.mem cur n then None else Some n) ol in
		changed @ removed, List.map (fun (n,_,_) -> n) ol = List.map (fun (n,_,_) -> n) nl
	in
	{
		gd_header = same og.sg_header g.sg_header;
		gd_statics = fields og.sg_statics g.sg_statics;
		gd_fields = fields og.sg_fields g.sg_fields;
		gd_ctor = same og.sg_ctor g.sg_ctor;
	}

(* [par n f] runs [f] for [0] to [n - 1], on the domains of the pool *)
let memo_diff par prev items groups fps =
	let ch = { mc_instances = Hashtbl.create 0; mc_statics = Hashtbl.create 0; mc_enums = Hashtbl.create 0; mc_removed = Hashtbl.create 0; mc_funs = [] } in
	let old = Hashtbl.create 0 in
	List.iter (fun g -> Hashtbl.replace old g.sg_path g) prev.m_groups;
	let groups = Array.of_list groups in
	let diffs = Array.make (Array.length groups) None in
	par (Array.length groups) (fun i ->
		let g = groups.(i) in
		match Hashtbl.find_opt old g.sg_path with
		| Some og -> diffs.(i) <- Some (og,group_diff prev items fps og g)
		| None -> ()
	);
	let trace g what = if !memo_trace then prerr_endline (Printf.sprintf "hl memo: %s of %s changed" what (s_type_path g.sg_path)) in
	(* the items of a range that differ *)
	let trace_items what (s2,e2) (s,e) =
		if !memo_trace && e2 - s2 = e - s then
			for k = 0 to e - s - 1 do
				if not (same_item prev (s2 + k) items fps (s + k)) then begin
					prerr_endline (Printf.sprintf "hl memo: %s differs at item %d" what k);
					match prev.m_struct.(s2 + k), items.(s + k) with
					| SMeta a, SMeta b -> prerr_endline (Printf.sprintf "hl memo:   metadata %s / %s" (String.concat "," (List.map (fun (m,_,_) -> Meta.to_string m) a)) (String.concat "," (List.map (fun (m,_,_) -> Meta.to_string m) b)))
					| _ -> ()
				end
			done
	in
	let trace_fields ol nl names =
		if !memo_trace then List.iter (fun n ->
			match List.find_opt (fun (n2,_,_) -> n2 = n) ol, List.find_opt (fun (n2,_,_) -> n2 = n) nl with
			| Some (_,s2,e2), Some (_,s,e) -> trace_items ("field " ^ n) (s2,e2) (s,e)
			| _ -> ()
		) names
	in
	let header og g d =
		if not d.gd_header then trace_items ("the declaration of " ^ s_type_path g.sg_path) og.sg_header g.sg_header;
		d.gd_header
	in
	try
		Array.iteri (fun i g ->
			match diffs.(i) with
			| None ->
				(* a type added (its HL type may remain from an earlier compilation) *)
				(match g.sg_decl with
				| TClassDecl _ -> Hashtbl.replace ch.mc_instances g.sg_path (); Hashtbl.replace ch.mc_statics g.sg_path ()
				| TEnumDecl _ -> Hashtbl.replace ch.mc_enums g.sg_path ()
				| _ -> ())
			| Some (og,d) ->
				Hashtbl.remove old g.sg_path;
				match og.sg_decl, g.sg_decl with
				| TClassDecl _, TClassDecl c ->
					let header = header og g d in
					let schanged, sorder = d.gd_statics in
					let fchanged, forder = d.gd_fields in
					let ctor = d.gd_ctor in
					if not (header && schanged = [] && sorder && fchanged = [] && forder && ctor) then begin
						trace_fields og.sg_statics g.sg_statics schanged;
						trace_fields og.sg_fields g.sg_fields fchanged;
						if has_class_flag c CExtern || Meta.has Meta.HlNative c.cl_meta then begin
							trace g "the extern or native class";
							raise Exit
						end;
						let native n =
							let has m = try Meta.has Meta.HlNative (PMap.find n m).cf_meta with Not_found -> false in
							has c.cl_fields || has c.cl_statics
						in
						if List.exists native schanged || List.exists native fchanged then begin
							trace g "a native";
							raise Exit
						end;
						let funs path l = ch.mc_funs <- List.map (fun n -> (n,path)) l @ ch.mc_funs in
						let names l = List.map (fun (n,_,_) -> n) l in
						if not header then begin
							trace g "the declaration";
							Hashtbl.replace ch.mc_instances g.sg_path ();
							Hashtbl.replace ch.mc_statics g.sg_path ();
							funs g.sg_path ("new" :: names og.sg_statics @ names og.sg_fields @ names g.sg_statics @ names g.sg_fields)
						end;
						if schanged <> [] || not sorder then begin
							trace g ("the statics (" ^ String.concat "," schanged ^ ")");
							Hashtbl.replace ch.mc_statics g.sg_path ();
							funs g.sg_path schanged
						end;
						if fchanged <> [] || not forder then begin
							trace g ("the fields (" ^ String.concat "," fchanged ^ ")");
							Hashtbl.replace ch.mc_instances g.sg_path ();
							funs g.sg_path fchanged
						end;
						if not ctor then begin
							trace g "the constructor";
							Hashtbl.replace ch.mc_statics g.sg_path ();
							funs g.sg_path ["new"]
						end
					end
				| TEnumDecl _, TEnumDecl _ ->
					if not (header og g d) then begin
						trace g "the enum";
						Hashtbl.replace ch.mc_enums g.sg_path ()
					end
				| (TTypeDecl _, TTypeDecl _) | (TAbstractDecl _, TAbstractDecl _) ->
					if not (header og g d) then begin
						trace g "the declaration";
						raise Exit
					end
				| _ ->
					trace g "the kind";
					raise Exit
		) groups;
		Hashtbl.iter (fun path og -> Hashtbl.replace ch.mc_removed path og.sg_decl) old;
		Some ch
	with Exit ->
		None

(* the expressions the generation of a class reads *)
let class_body c =
	let l = ref [Obj.repr c] in
	let expr cf = l := (match cf.cf_expr with Some e -> Obj.repr e | None -> Obj.repr 0) :: !l in
	l := (match TClass.get_cl_init c with Some e -> Obj.repr e | None -> Obj.repr 0) :: !l;
	List.iter expr c.cl_ordered_statics;
	List.iter expr c.cl_ordered_fields;
	Option.may expr c.cl_constructor;
	Array.of_list !l

(* the flags of the local variables that the generator reads (the analyzer
   marks the variables, which are shared by the compilations of the server) *)
let memo_var_flags = lnot (flags_mask [VCaptured;VCaught])

(* the positions in the file of the class are hashed without their file *)
let body_fp file o =
	if Obj.is_int o then TFingerprint.with_state ~positions:false (fun h -> TFingerprint.add_int h 0)
	else TFingerprint.with_state ~origin:{ pfile = file; pmin = 0; pmax = 0 } ~meta_positions:false ~var_flags:memo_var_flags ~positions:true (fun h -> TFingerprint.add_expr h (Obj.obj o : texpr))

(* the fingerprints of [body] that were computed, or None when it changed (a
   class typed again is another record: its declarations are compared, and
   its expressions by their fingerprint) *)
let same_body o c body =
	let n = Array.length body in
	if Array.length o.o_body <> n then None else
	if o.o_module == c.cl_module && o.o_body.(n - 1) == body.(n - 1) then Some o.o_fps else
	let file = c.cl_pos.pfile in
	if (Obj.obj o.o_body.(n - 1) : tclass).cl_pos.pfile <> file then None else
	let fps = Array.make n None in
	try
		for i = 0 to n - 2 do
			let b = body.(i) in
			if b != o.o_body.(i) then begin
				let old = match o.o_fps.(i) with Some fp -> fp | None -> let fp = body_fp file o.o_body.(i) in o.o_fps.(i) <- Some fp; fp in
				let fp = body_fp file b in
				if fp <> old then raise Exit;
				fps.(i) <- Some fp
			end else
				fps.(i) <- o.o_fps.(i)
		done;
		Some fps
	with Exit ->
		None

(* whether the lexer knows the files of the debug information of [o] as when
   it was generated (otherwise their lines may have moved) *)
let same_files o =
	Array.for_all (fun (file,lf) ->
		match lf, (try Some (ThreadSafeHashtbl.find Lexer.all_files file) with Not_found -> None) with
		| Some lf, Some lf2 -> lf == lf2
		| None, None -> true
		| _ -> false
	) o.o_files

module PhysProto = Hashtbl.Make(struct
	type t = class_proto
	let equal = (==)
	let hash p = Hashtbl.hash p.pname
end)

module PhysVirtual = Hashtbl.Make(struct
	type t = virtual_proto
	let equal = (==)
	let hash = Hashtbl.hash
end)

module PhysEnum = Hashtbl.Make(struct
	type t = enum_proto
	let equal = (==)
	let hash = Hashtbl.hash
end)

let new_gen_object path = {
	g_path = path;
	g_funs = DynArray.create ();
	g_natives = DynArray.create ();
	g_warnings = [];
	g_closures = 0;
	g_wrappers = PMap.empty;
	g_nwrappers = 0;
}

(* the function of an enum constructor *)
let gen_enum_ctor ctx e ef eid =
	let args, ret = (match follow ef.ef_type with TFun (args,ret) -> args, ret | _ -> die "" __LOC__) in
	let fargs = List.map (fun (_, _, t) -> to_type ctx t) args in
	let tret = to_type ctx ret in
	let old = ctx.m in
	let ft = to_type ctx ef.ef_type in
	ctx.m <- method_context eid ft null_capture false;
	set_curpos ctx ef.ef_pos;
	let arg_regs = List.map (fun t -> alloc_fresh ctx t) fargs in
	let ret_reg = alloc_fresh ctx tret in
	op ctx (OMakeEnum (ret_reg, ef.ef_index, arg_regs));
	op ctx (ORet ret_reg);
	let hlf = {
		fpath = "", "";
		findex = eid;
		ftype = HFun (fargs, tret);
		regs = LargeArray.of_dynarray ctx.m.mregs;
		code = LargeArray.of_dynarray ctx.m.mops;
		debug = make_debug ctx ctx.m.mdebug;
		assigns = make_assigns ctx.m.massign;
		need_opt = false;
		flocal = if ctx.hl2 then alloc_string ctx ("$enum." ^ s_type_path e.e_path ^ "." ^ ef.ef_name) else -1;
	} in
	ctx.m <- old;
	hlf

let make_object ?(body=[||]) ?(m=null_module) (g : gen_object) = {
	o_path = g.g_path;
	o_funs = LargeArray.of_dynarray g.g_funs;
	o_natives = DynArray.to_array g.g_natives;
	o_warnings = List.rev g.g_warnings;
	o_syms = empty_syms;
	o_files = [||];
	o_body = body;
	o_fps = Array.make (Array.length body) None;
	o_module = m;
}

(* the generation of the class [c] *)
let generate_object ctx t c body =
	ctx.cur <- new_gen_object c.cl_path;
	generate_type ctx t;
	let o = make_object ~body ~m:c.cl_module ctx.cur in
	ctx.cur <- new_gen_object ([],"");
	o

(* the functions of the enum constructors used by the generation, generated
   again by every compilation (their positions are not part of the
   declarations compared), from the enums of the compilation *)
let generate_enum_ctors ctx types =
	let enums = Hashtbl.create 0 in
	List.iter (function TEnumDecl e -> Hashtbl.replace enums e.e_path e | _ -> ()) types;
	let objects = Hashtbl.create 0 in
	let rec loop () =
		let todo = Hashtbl.fold (fun eid v acc -> if Hashtbl.mem objects eid then acc else (eid,v) :: acc) ctx.enum_ctors [] in
		if todo <> [] then begin
			List.iter (fun (eid,(e,ef)) ->
				let e, ef = match Hashtbl.find_opt enums e.e_path with
					| Some e2 -> (try e2, PMap.find ef.ef_name e2.e_constrs with Not_found -> e, ef)
					| None -> e, ef
				in
				Hashtbl.replace ctx.enum_ctors eid (e,ef);
				let g = new_gen_object e.e_path in
				DynArray.add g.g_funs (gen_enum_ctor ctx e ef eid);
				Hashtbl.replace objects eid (make_object g)
			) (List.sort (fun (a,_) (b,_) -> compare a b) todo);
			loop ()
		end
	in
	loop ();
	objects

(* the sizes of the tables of symbols, in the order of [scan_seen] *)
let syms_sizes ctx = [|
	DynArray.length ctx.cstrings.arr;
	DynArray.length ctx.cints.arr;
	DynArray.length ctx.cfloats.arr;
	DynArray.length ctx.cbytes.arr;
	DynArray.length ctx.cdebug_files.arr;
	DynArray.length ctx.cglobals.arr;
	DynArray.length ctx.cfids.arr;
|]

(* the symbols seen by the object being scanned on this domain, marked with a
   stamp of the scan *)
let scan_stamp = Atomic.make 0
let scan_seen : int array array Domain.DLS.key = Domain.DLS.new_key (fun () -> Array.make 7 [||])

let is_immediate (t : ttype) = Obj.is_int (Obj.repr t)

let object_syms sizes o =
	let seen = Domain.DLS.get scan_seen in
	let stamp = Atomic.fetch_and_add scan_stamp 1 + 1 in
	let table k =
		let a = seen.(k) in
		let a = if Array.length a >= sizes.(k) then a else begin
			let a = Array.make (max sizes.(k) (2 * Array.length a)) 0 in
			seen.(k) <- a;
			a
		end in
		let out = DynArray.create () in
		(fun i -> if Array.unsafe_get a i <> stamp then begin Array.unsafe_set a i stamp; DynArray.add out i end), out
	in
	let str, strs = table 0 and int, ints = table 1 and flt, flts = table 2 and byt, byts = table 3
	and file, files = table 4 and glob, globs = table 5 and fn, fns = table 6 in
	let types = ShapeTbl.create 16 and tl = DynArray.create () in
	let typ t = if not (is_immediate t || ShapeTbl.mem types t) then begin ShapeTbl.add types t (); DynArray.add tl t end in
	Array.iter fn o.o_natives;
	Array.iter (fun f ->
		typ f.ftype;
		Array.iter typ f.regs;
		Array.iter (function
			| OInt (_,i) -> int i
			| OFloat (_,i) -> flt i
			| OBytes (_,i) -> byt i
			| OString (_,i) | ODynGet (_,_,i) | ODynSet (_,i,_) -> str i
			| OCall0 (_,f) | OCall1 (_,f,_) | OCall2 (_,f,_,_) | OCall3 (_,f,_,_,_) | OCall4 (_,f,_,_,_,_) | OCallN (_,f,_)
			| OStaticClosure (_,f) | OInstanceClosure (_,f,_) -> fn f
			| OGetGlobal (_,g) | OSetGlobal (g,_) | OCatch g -> glob g
			| OType (_,t) -> typ t
			| _ -> ()
		) f.code;
		let cur = ref null_debug in
		Array.iter (fun ((fi,_,_) as d) -> if d != !cur then begin cur := d; file fi end) f.debug;
		Array.iter (fun (s,_,_) -> str s) f.assigns;
		if f.flocal >= 0 then str f.flocal;
	) o.o_funs;
	{
		s_strings = DynArray.to_array strs;
		s_ints = DynArray.to_array ints;
		s_floats = DynArray.to_array flts;
		s_bytes = DynArray.to_array byts;
		s_files = DynArray.to_array files;
		s_globals = DynArray.to_array globs;
		s_funs = DynArray.to_array fns;
		s_types = LargeArray.of_dynarray tl;
	}

(* Links the objects (in the order of the types, the entry point last) and the
   functions of the enum constructors they use: every table is numbered in the
   order of the first use of its symbols, walking the objects in order (then
   what their symbols use: the HL types, the globals and their types, the
   natives), the functions in the order of the objects, then the natives, by
   library; the unnamed globals come first. The result only depends on the objects, not on the order of the
   generation nor on the symbols. *)
let link ctx objects enum_objects entry =
	let com = ctx.com in
	let numbering n =
		let map = Array.make n (-1) and order = DynArray.create () in
		map, order, (fun i -> if Array.unsafe_get map i < 0 then begin Array.unsafe_set map i (DynArray.length order); DynArray.add order i end)
	in
	let smap, sorder, str = numbering (DynArray.length ctx.cstrings.arr) in
	let imap, iorder, int = numbering (DynArray.length ctx.cints.arr) in
	let flmap, florder, flt = numbering (DynArray.length ctx.cfloats.arr) in
	let bmap, border, byt = numbering (DynArray.length ctx.cbytes.arr) in
	let dmap, dorder, file = numbering (DynArray.length ctx.cdebug_files.arr) in
	let gmap, gorder, gnum = numbering (DynArray.length ctx.cglobals.arr) in
	let nfids = DynArray.length ctx.cfids.arr in
	let consts = Hashtbl.create 0 in
	DynArray.iter (fun (g,fields) -> Hashtbl.replace consts g fields) ctx.cconstants.arr;
	let natives_by_fid = Hashtbl.create 0 in
	DynArray.iteri (fun i (_,_,_,fid) -> Hashtbl.replace natives_by_fid fid i) ctx.cnatives.arr;
	let defined = Array.make nfids false in
	Array.iter (fun o -> Array.iter (fun f -> defined.(f.findex) <- true) o.o_funs) objects;
	let fseen = Array.make nfids false in
	let extra = DynArray.create () and natives = DynArray.create () in
	let tseen = ShapeTbl.create 0 and pseen = PhysProto.create 0 and vseen = PhysVirtual.create 0 and eseen = PhysEnum.create 0 in
	let tlist = DynArray.create () in
	let referrer = ref None in
	let within r f x =
		let old = !referrer in
		referrer := Some r;
		f x;
		referrer := old
	in
	let unresolved fid =
		let name, path = DynArray.get ctx.cfids.arr fid in
		let find_class f = List.find_map (function TClassDecl c when f c -> Some c | _ -> None) com.types in
		let class_pos = function Some c -> c.cl_name_pos | None -> null_pos in
		let field_pos c name =
			try (PMap.find name c.cl_statics).cf_pos with Not_found ->
			try (PMap.find name c.cl_fields).cf_pos with Not_found ->
			match c.cl_constructor with
			| Some cf when name = "new" -> cf.cf_pos
			| _ -> c.cl_name_pos
		in
		let refers f = Array.exists (function
			| OCall0 (_,g) | OCall1 (_,g,_) | OCall2 (_,g,_,_) | OCall3 (_,g,_,_,_) | OCall4 (_,g,_,_,_,_) | OCallN (_,g,_)
			| OStaticClosure (_,g) | OInstanceClosure (_,g,_) -> g = fid
			| _ -> false
		) f.code in
		let by, p = match !referrer with
			| Some (`Object o) ->
				let c = find_class (fun c -> c.cl_path = o.o_path) in
				(match Array.find_opt refers o.o_funs, c with
				| Some f, Some c -> fundecl_name f, field_pos c (snd f.fpath)
				| Some f, None -> fundecl_name f, null_pos
				| None, _ -> s_type_path o.o_path, class_pos c)
			| Some (`Proto p) ->
				"the prototype of " ^ p.pname, class_pos (find_class (fun c -> let name = s_type_path c.cl_path in name = p.pname || "$" ^ name = p.pname))
			| None ->
				"the program", null_pos
		in
		abort (Printf.sprintf "Unresolved method %s:%s(@%d), referenced by %s" (s_type_path path) name fid by) p
	in
	let rec glob g =
		if gmap.(g) < 0 then begin
			gnum g;
			typ (DynArray.get ctx.cglobals.arr g);
			match Hashtbl.find_opt consts g with
			| Some fields -> str fields.(0); int fields.(1)
			| None -> ()
		end
	and fn fid =
		if not fseen.(fid) then begin
			fseen.(fid) <- true;
			if not defined.(fid) then match Hashtbl.find_opt enum_objects fid with
			| Some o ->
				DynArray.add extra o;
				obj o
			| None ->
				match Hashtbl.find_opt natives_by_fid fid with
				| Some n ->
					DynArray.add natives n;
					let lib,name,t,_ = DynArray.get ctx.cnatives.arr n in
					str lib;
					str name;
					typ t
				| None ->
					unresolved fid
		end
	and typ t =
		if not (is_immediate t || ShapeTbl.mem tseen t) then begin
			ShapeTbl.add tseen t ();
			DynArray.add tlist t;
			match t with
			| HFun (args,ret) | HMethod (args,ret) -> List.iter typ args; typ ret
			| HObj p | HStruct p -> proto p
			| HArray t | HRef t | HNull t | HPacked t -> typ t
			| HVirtual v ->
				if not (PhysVirtual.mem vseen v) then begin
					PhysVirtual.add vseen v ();
					Array.iter (fun (_,s,t) -> str s; typ t) v.vfields
				end
			| HAbstract (_,s) -> str s
			| HEnum e ->
				if not (PhysEnum.mem eseen e) then begin
					PhysEnum.add eseen e ();
					str e.eid;
					Option.may glob e.eglobal;
					Array.iter (fun (_,s,tl) -> str s; Array.iter typ tl) e.efields;
					Array.iter (Array.iter str) e.eparams
				end
			| _ -> ()
		end
	and proto p =
		if not (PhysProto.mem pseen p) then begin
			PhysProto.add pseen p ();
			within (`Proto p) proto_symbols p
		end
	and proto_symbols p =
		str p.pid;
		Option.may proto p.psuper;
		Option.may glob p.pclassglobal;
		Array.iter (fun (_,s,t) -> str s; typ t) p.pfields;
		Array.iter (fun f -> str f.fid; fn f.fmethod) p.pproto;
		Array.iter fn p.pvirtuals;
		List.iter (fun (_,f) -> fn f) p.pbindings;
		PMap.iter (fun _ f -> fn f) p.pfunctions;
		PMap.iter (fun _ (_,t) -> typ t) p.pindex;
		PMap.iter (fun t _ -> typ t) p.pinterfaces
	and obj o = within (`Object o) obj_symbols o
	and obj_symbols o =
		let s = o.o_syms in
		Array.iter str s.s_strings;
		Array.iter int s.s_ints;
		Array.iter flt s.s_floats;
		Array.iter byt s.s_bytes;
		Array.iter file s.s_files;
		Array.iter glob s.s_globals;
		Array.iter fn s.s_funs;
		Array.iter typ s.s_types
	in
	let timer = Timer.start_timer com.timer_ctx in
	let t = timer ["generate";"hl";"link";"walk"] in
	(* the first string is the empty one: the types without a name refer to it *)
	str 0;
	let unnamed = List.map (fun name -> Hashtbl.find ctx.cglobals.map name) unnamed_globals in
	List.iter gnum unnamed;
	List.iter (fun g -> typ (DynArray.get ctx.cglobals.arr g)) unnamed;
	Array.iter obj objects;
	t();
	let t = timer ["generate";"hl";"link";"types"] in
	(* the functions *)
	let funs = DynArray.create () in
	Array.iter (fun o -> Array.iter (DynArray.add funs) o.o_funs) objects;
	DynArray.iter (fun o -> Array.iter (DynArray.add funs) o.o_funs) extra;
	let funs = LargeArray.of_dynarray funs in
	let nfuns = Array.length funs in
	let fidmap = Array.make nfids (-1) in
	Array.iteri (fun i f ->
		if fidmap.(f.findex) >= 0 then begin
			let name, path = DynArray.get ctx.cfids.arr f.findex in
			failwith (Printf.sprintf "Duplicate method %s:%s" (s_type_path path) name)
		end;
		fidmap.(f.findex) <- i
	) funs;
	let natives = DynArray.to_array natives in
	Array.stable_sort (fun n1 n2 -> let (l1,_,_,_) = DynArray.get ctx.cnatives.arr n1 and (l2,_,_,_) = DynArray.get ctx.cnatives.arr n2 in smap.(l1) - smap.(l2)) natives;
	Array.iteri (fun k n -> let (_,_,_,fid) = DynArray.get ctx.cnatives.arr n in fidmap.(fid) <- nfuns + k) natives;
	(* the types, with the indexes of the output *)
	let pfinal = PhysProto.create (PhysProto.length pseen) and vfinal = PhysVirtual.create (PhysVirtual.length vseen) and efinal = PhysEnum.create (PhysEnum.length eseen) in
	PhysProto.iter (fun p () ->
		PhysProto.add pfinal p { null_proto with pname = p.pname; pid = smap.(p.pid); pnfields = p.pnfields }
	) pseen;
	DynArray.iter (function HVirtual v -> PhysVirtual.add vfinal v { (mk_virtual ()) with vindex = v.vindex } | _ -> ()) tlist;
	PhysEnum.iter (fun e () -> PhysEnum.add efinal e { ename = e.ename; eid = smap.(e.eid); eglobal = None; efields = [||]; eparams = [||] }) eseen;
	let tfinal = ShapeTbl.create (DynArray.length tlist) in
	let rec ft t =
		if is_immediate t then t else
		match ShapeTbl.find_opt tfinal t with
		| Some t -> t
		| None ->
			let t2 = match t with
				| HFun (args,ret) -> HFun (List.map ft args,ft ret)
				| HMethod (args,ret) -> HMethod (List.map ft args,ft ret)
				| HObj p -> HObj (PhysProto.find pfinal p)
				| HStruct p -> HStruct (PhysProto.find pfinal p)
				| HArray t -> HArray (ft t)
				| HRef t -> HRef (ft t)
				| HNull t -> HNull (ft t)
				| HPacked t -> HPacked (ft t)
				| HVirtual v -> HVirtual (PhysVirtual.find vfinal v)
				| HAbstract (name,s) -> HAbstract (name,smap.(s))
				| HEnum e -> HEnum (PhysEnum.find efinal e)
				| HVoid | HUI8 | HUI16 | HI32 | HI64 | HF32 | HF64 | HBool | HBytes | HDyn | HType | HDynObj | HGUID -> t
			in
			ShapeTbl.add tfinal t t2;
			t2
	in
	PhysProto.iter (fun p p2 ->
		p2.pclassglobal <- Option.map (fun g -> gmap.(g)) p.pclassglobal;
		p2.psuper <- Option.map (PhysProto.find pfinal) p.psuper;
		p2.pvirtuals <- Array.map (fun f -> fidmap.(f)) p.pvirtuals;
		p2.pproto <- LargeArray.map (fun f -> { f with fid = smap.(f.fid); fmethod = fidmap.(f.fmethod) }) p.pproto;
		p2.pfields <- LargeArray.map (fun (n,s,t) -> (n,smap.(s),ft t)) p.pfields;
		p2.pindex <- PMap.map (fun (i,t) -> (i,ft t)) p.pindex;
		p2.pfunctions <- PMap.map (fun f -> fidmap.(f)) p.pfunctions;
		p2.pbindings <- List.map (fun (i,f) -> (i,fidmap.(f))) p.pbindings;
	) pfinal;
	PhysVirtual.iter (fun v v2 -> v2.vfields <- LargeArray.map (fun (n,s,t) -> (n,smap.(s),ft t)) v.vfields) vfinal;
	PhysEnum.iter (fun e e2 ->
		e2.eglobal <- Option.map (fun g -> gmap.(g)) e.eglobal;
		e2.efields <- LargeArray.map (fun (n,s,tl) -> (n,smap.(s),Array.map ft tl)) e.efields;
		e2.eparams <- Array.map (Array.map (fun s -> smap.(s))) e.eparams
	) efinal;
	(* keyed by the types, compared when complete *)
	PhysProto.iter (fun p p2 -> p2.pinterfaces <- PMap.foldi (fun t i acc -> PMap.add (ft t) i acc) p.pinterfaces PMap.empty) pfinal;
	DynArray.iter (fun t -> ignore (ft t)) tlist;
	t();
	let t = timer ["generate";"hl";"link";"remap"] in
	(* the functions, remapped in parallel (the tables are only read) *)
	let ftr t = if is_immediate t then t else ShapeTbl.find tfinal t in
	let remap_op op =
		match op with
		| OInt (r,i) -> OInt (r,Array.unsafe_get imap i)
		| OFloat (r,i) -> OFloat (r,Array.unsafe_get flmap i)
		| OBytes (r,i) -> OBytes (r,Array.unsafe_get bmap i)
		| OString (r,i) -> OString (r,Array.unsafe_get smap i)
		| OCall0 (r,f) -> OCall0 (r,Array.unsafe_get fidmap f)
		| OCall1 (r,f,a) -> OCall1 (r,Array.unsafe_get fidmap f,a)
		| OCall2 (r,f,a,b) -> OCall2 (r,Array.unsafe_get fidmap f,a,b)
		| OCall3 (r,f,a,b,c) -> OCall3 (r,Array.unsafe_get fidmap f,a,b,c)
		| OCall4 (r,f,a,b,c,d) -> OCall4 (r,Array.unsafe_get fidmap f,a,b,c,d)
		| OCallN (r,f,rl) -> OCallN (r,Array.unsafe_get fidmap f,rl)
		| OStaticClosure (r,f) -> OStaticClosure (r,Array.unsafe_get fidmap f)
		| OInstanceClosure (r,f,o) -> OInstanceClosure (r,Array.unsafe_get fidmap f,o)
		| OGetGlobal (r,g) -> OGetGlobal (r,Array.unsafe_get gmap g)
		| OSetGlobal (g,r) -> OSetGlobal (Array.unsafe_get gmap g,r)
		| OCatch g -> OCatch (Array.unsafe_get gmap g)
		| ODynGet (r,o,s) -> ODynGet (r,o,Array.unsafe_get smap s)
		| ODynSet (o,s,v) -> ODynSet (o,Array.unsafe_get smap s,v)
		| OType (r,t) -> OType (r,ftr t)
		| _ -> op
	in
	let remap f =
		let cur = ref null_debug and cur2 = ref null_debug in
		{
			fpath = f.fpath;
			findex = fidmap.(f.findex);
			ftype = ftr f.ftype;
			regs = LargeArray.map ftr f.regs;
			code = LargeArray.map remap_op f.code;
			debug = LargeArray.map (fun ((fi,line,p) as d) ->
				if d != !cur then begin cur := d; cur2 := (dmap.(fi),line,p) end;
				!cur2
			) f.debug;
			assigns = LargeArray.map (fun (s,p,e) -> (smap.(s),p,e)) f.assigns;
			need_opt = f.need_opt;
			flocal = if f.flocal < 0 then -1 else smap.(f.flocal);
		}
	in
	let out = LargeArray.make_non_float nfuns in
	Parallel.run_with_pool com.pool (fun pool ->
		match pool with
		| Some pool when nfuns > 256 ->
			Domainslib.Task.parallel_for pool ~chunk_size:16 ~start:0 ~finish:(nfuns - 1) ~body:(fun i -> Array.unsafe_set out i (remap (Array.unsafe_get funs i)))
		| _ ->
			Array.iteri (fun i f -> Array.unsafe_set out i (remap f)) funs
	);
	t();
	let table order get = LargeArray.init (DynArray.length order) (fun i -> get (DynArray.unsafe_get order i)) in
	let bytes = table border (DynArray.get ctx.cbytes.arr) in
	let gnames = Array.make (DynArray.length gorder) "" in
	Hashtbl.iter (fun name g -> if gmap.(g) >= 0 then gnames.(gmap.(g)) <- name) ctx.cglobals.map;
	let code = {
		version = if ctx.hl2 then 7 else if Array.length bytes = 0 then 4 else 5;
		entrypoint = fidmap.(entry);
		strings = table sorder (DynArray.get ctx.cstrings.arr);
		bytes = bytes;
		ints = Array.init (DynArray.length iorder) (fun i -> DynArray.get ctx.cints.arr (DynArray.unsafe_get iorder i));
		floats = Array.init (DynArray.length florder) (fun i -> DynArray.get ctx.cfloats.arr (DynArray.unsafe_get florder i));
		globals = table gorder (fun g -> ft (DynArray.get ctx.cglobals.arr g));
		natives = LargeArray.map (fun n -> let (lib,name,t,fid) = DynArray.get ctx.cnatives.arr n in (smap.(lib),smap.(name),ft t,fidmap.(fid))) natives;
		functions = out;
		debugfiles = table dorder (fun f -> debug_file_path com (DynArray.get ctx.cdebug_files.arr f));
		constants = LargeArray.of_list (List.rev (DynArray.fold_left (fun acc g ->
			match Hashtbl.find_opt consts g with
			| Some fields -> (gmap.(g),[|smap.(fields.(0));imap.(fields.(1))|]) :: acc
			| None -> acc
		) [] gorder));
	} in
	code, gnames, PhysProto.fold (fun _ p acc -> p :: acc) pfinal []

type init_item =
	| IClassInit of tclass * texpr
	| IStatic of tclass * tclass_field * texpr
	| IMain of texpr

let generate_static_content ctx types f items =
	(* the classes implementing each interface (through the interfaces it
	   extends), the last type first *)
	let implemented_by = lazy (
		let h = Hashtbl.create 0 in
		List.iter (function
			| TClassDecl c when not (has_class_flag c CInterface) && not (has_class_flag c CExtern) ->
				let seen = ref [] in
				let rec loop cv =
					List.iter (fun (i,_) ->
						if not (List.memq i !seen) then begin
							seen := i :: !seen;
							Hashtbl.replace h i.cl_path (c :: (try Hashtbl.find h i.cl_path with Not_found -> []));
							loop i
						end
					) cv.cl_implements
				in
				loop c
			| _ -> ()
		) ctx.com.types;
		h
	) in
	let is_init = alloc_tmp ctx HBool in
	op ctx (OCall0 (is_init, alloc_fun_path ctx ([],"Type") "init"));
	hold ctx is_init;

	(* init class values *)
	List.iter (fun t ->
		match t with
		| TClassDecl c when not (has_class_flag c CExtern) && not (is_array_class (s_type_path c.cl_path) && snd c.cl_path <> "ArrayDyn") && c != ctx.core_type && c != ctx.core_enum ->

			let path = if c == ctx.array_impl.abase then [],"Array" else if c == ctx.base_class then [],"Class" else c.cl_path in

			let g, ct = class_global ~resolve:false ctx c in
			let ctype = if c == ctx.array_impl.abase then ctx.array_impl.aall else c in
			let t = class_type ctx ctype (extract_param_types ctype.cl_params) false in

			let index name =
				match ct with
				| HObj o ->
					fst (try get_index name o with Not_found -> die "" __LOC__)
				| _ ->
					die "" __LOC__
			in

			let rc = (match t with
			| HObj o when (match o.pclassglobal with None -> -1 | Some i -> i) <> g ->
				(* manual registration for objects with prototype tricks (Array) *)

				let rc = alloc_tmp ctx ct in
				op ctx (ONew rc);
				op ctx (OSetGlobal (g,rc));
				hold ctx rc;

				let rt = alloc_tmp ctx HType in
				op ctx (OType (rt, t));
				op ctx (OSetField (rc,index "__type__",rt));
				op ctx (OSetField (rc,index "__name__",eval_expr ctx { eexpr = TConst (TString (s_type_path path)); epos = c.cl_pos; etype = ctx.com.basic.tstring }));

				let rname = alloc_tmp ctx HBytes in
				op ctx (OString (rname, alloc_string ctx (s_type_path path)));
				op ctx (OCall2 (alloc_tmp ctx HVoid, alloc_fun_path ctx ([],"Type") "register",rname,rc));
				rc

			| _ ->

				let rct = alloc_tmp ctx HType in
				op ctx (OType (rct, ct));
				hold ctx rct;

				let rt = alloc_tmp ctx HType in
				op ctx (OType (rt, t));

				let rname = alloc_tmp ctx HBytes in
				op ctx (OString (rname, alloc_string ctx (s_type_path path)));

				let rc = alloc_tmp ctx (class_type ctx ctx.base_class [] false) in
				op ctx (OCall3 (rc, alloc_fun_path ctx ([],"Type") (if is_excluded c then "loadClass" else "initClass"), rct, rt, rname));
				hold ctx rc;
				free ctx rct;
				rc
			) in

			let gather_implements() =
				try Hashtbl.find (Stdlib.Lazy.force implemented_by) c.cl_path with Not_found -> []
			in
			if (has_class_flag c CInterface) then begin
				let l = gather_implements() in
				let rt = alloc_tmp ctx HType in
				op ctx (OType (rt, HType));
				let ra = alloc_array ctx (reg_int ctx (List.length l)) HType in
				list_iteri (fun i intf ->
					op ctx (OType (rt, to_type ctx (TInst (intf,[]))));
					op ctx (OSetArray (ra, reg_int ctx i, rt));
				) l;
				op ctx (OSetField (rc,index "__implementedBy__",ra));

				(* TODO : use a plain class for interface object since we don't allow statics *)
				let rt = alloc_tmp ctx ct in
				op ctx (OSafeCast (rt, rc));
				op ctx (OSetGlobal (g, rt));
			end;

			(match Texpr.build_metadata ctx.com.basic (TClassDecl c) with
			| None -> ()
			| Some e ->
				let r = eval_to ctx e HDyn in
				op ctx (OSetField (rc,index "__meta__",r)));

			free ctx rc;

		| TEnumDecl e when not (has_enum_flag e EnExtern) ->

			let et = enum_class ctx e in
			let t = enum_type ctx e in

			let ret = alloc_tmp ctx HType in
			op ctx (OType (ret, et));
			hold ctx ret;
			let rt = alloc_tmp ctx HType in
			op ctx (OType (rt, t));
			let r = alloc_tmp ctx (class_type ctx ctx.base_enum [] false) in
			let etr = alloc_tmp ctx et in
			op ctx (OCall2 (r, alloc_fun_path ctx ([],"Type") "initEnum", ret, rt));
			free ctx ret;
			op ctx (OSafeCast (etr, r));

			let index name =
				match et with
				| HObj o ->
					fst (try get_index name o with Not_found -> die "" __LOC__)
				| _ ->
					die "" __LOC__
			in

			let avalues = alloc_tmp ctx (HArray t) in
			op ctx (OField (avalues, r, index "__evalues__"));

			List.iter (fun n ->
				let f = PMap.find n e.e_constrs in
				match follow f.ef_type with
				| TFun _ -> ()
				| _ ->
					let g = alloc_global ctx (efield_name e f) t in
					let r = alloc_tmp ctx t in
					let rd = alloc_tmp ctx HDyn in
					op ctx (OGetArray (rd,avalues, reg_int ctx f.ef_index));
					op ctx (OSafeCast (r, rd));
					op ctx (OSetGlobal (g,r));
					op ctx (OSetField (etr, index f.ef_name ,r));
			) e.e_names;

			(match Texpr.build_metadata ctx.com.basic (TEnumDecl e) with
			| None -> ()
			| Some e -> op ctx (OSetField (r,index "__meta__",eval_to ctx e HDyn)));


		| TAbstractDecl { a_path = [], name; a_pos = pos } ->
			(match name with
			| "Int" | "Float" | "Dynamic" | "Bool" ->
				let is_bool = name = "Bool" in
				let t = class_type ctx (if is_bool then ctx.core_enum else ctx.core_type) [] false in

				let index name =
					match t with
					| HObj o ->
						fst (try get_index name o with Not_found -> die "" __LOC__)
					| _ ->
						die "" __LOC__
				in

				let g = core_type_global ctx name in
				let r = alloc_tmp ctx t in
				let rt = alloc_tmp ctx HType in
				op ctx (ONew r);
				op ctx (OType (rt,(match name with "Int" -> HI32 | "Float" -> HF64 | "Dynamic" -> HDyn | "Bool" -> HBool | _ -> die "" __LOC__)));
				op ctx (OSetField (r,index "__type__",rt));
				op ctx (OSetField (r,index (if is_bool then "__ename__" else "__name__"),make_string ctx name pos));
				op ctx (OSetGlobal (g,r));

				let bytes = alloc_tmp ctx HBytes in
				op ctx (OString (bytes, alloc_string ctx name));
				op ctx (OCall2 (alloc_tmp ctx HVoid, alloc_fun_path ctx ([],"Type") "register",bytes,r));
			| _ ->
				())
		| _ ->
			()

	) types;

	if not ctx.hl2 || Path.file_extension ctx.com.file = "c" then begin
		let j = jump ctx (fun d -> OJTrue (is_init,d)) in
		op ctx (ORet (alloc_tmp ctx HVoid));
		j();
		free ctx is_init;
		ignore(eval_expr ctx f.tf_expr);
	end else begin
		let native = lookup ctx.cnatives ("$hot_sync_statics@?std", -1) (fun() ->
			let fid = alloc_fun_path ctx ([],"std") "hot_sync_statics" in
			(alloc_string ctx "?std", alloc_string ctx "hot_sync_statics", HFun ([HType;HI32],HI32), fid)
		) in
		let _,_,_,native = lookup_get ctx.cnatives native in
		let load_bits c w =
			let r = alloc_tmp ctx HI32 in
			hold ctx r;
			let j = jump ctx (fun d -> OJFalse (is_init,d)) in
			op ctx (OInt (r, alloc_i32 ctx (-1l)));
			let jend = jump ctx (fun d -> OJAlways d) in
			j();
			let rt = alloc_tmp ctx HType in
			op ctx (OType (rt, snd (class_global ctx c)));
			op ctx (OCall2 (r, native, rt, reg_int ctx w));
			jend();
			r
		in
		let guard bits mask f =
			let m = alloc_tmp ctx HI32 in
			op ctx (OInt (m, alloc_i32 ctx mask));
			op ctx (OAnd (m, bits, m));
			hold ctx m;
			let zero = reg_int ctx 0 in
			free ctx m;
			let j = jump ctx (fun d -> OJEq (m, zero, d)) in
			f();
			j()
		in
		let cur_class = ref None and words = ref [] in
		let flush() =
			List.iter (fun (_,r) -> free ctx r) !words;
			words := [];
			cur_class := None
		in
		let bits c w =
			(match !cur_class with Some c2 when c2 == c -> () | _ -> flush(); cur_class := Some c);
			try List.assoc w !words with Not_found ->
				let r = load_bits c w in
				words := (w,r) :: !words;
				r
		in
		let field_index c cf =
			match snd (class_global ctx c) with
			| HObj o ->
				(try
					let fid, _ = PMap.find cf.cf_name o.pindex in
					let start = (match o.psuper with None -> 0 | Some p -> p.pnfields) in
					if fid < start then None else Some (fid - start)
				with Not_found -> None)
			| _ -> None
		in
		List.iter (function
			| IClassInit (c,e) ->
				guard (bits c (-1)) (-1l) (fun() -> ignore(eval_expr ctx e))
			| IStatic (_,cf,e) when has_meta Meta.HotReload cf.cf_meta ->
				ignore(eval_expr ctx e)
			| IStatic (c,cf,e) ->
				(match field_index c cf with
				| Some i -> guard (bits c (i lsr 5)) (Int32.shift_left 1l (i land 31)) (fun() -> ignore(eval_expr ctx e))
				| None -> guard (bits c (-1)) (-1l) (fun() -> ignore(eval_expr ctx e)))
			| IMain e ->
				flush();
				let j = jump ctx (fun d -> OJFalse (is_init,d)) in
				ignore(eval_expr ctx e);
				j()
		) items;
		flush();
		free ctx is_init;
	end;
	op ctx (ORet (alloc_tmp ctx HVoid))

let generate_static_init ctx types main =
	let exprs = ref [] in
	let t_void = ctx.com.basic.tvoid in

	(* init class statics *)
	let init_exprs = ref [] in
	List.iter (fun t ->
		(match t with TClassDecl ({ cl_init = Some {cf_expr = Some e} } as c) when not (is_excluded c) -> init_exprs := IClassInit (c,e) :: !init_exprs | _ -> ());
		match t with
		| TClassDecl c when not (has_class_flag c CExtern) && not (is_excluded c) ->
			List.iter (fun f ->
				match f.cf_kind, f.cf_expr with
				| Var _, Some e ->
					let p = e.epos in
					let e = mk (TBinop (OpAssign,(mk (TField (mk (TTypeExpr t) t_dynamic p,FStatic (c,f))) f.cf_type p), e)) f.cf_type p in
					exprs := IStatic (c,f,e) :: !exprs;
				| _ ->
					()
			) c.cl_ordered_statics;
		| _ -> ()
	) types;
	(* call main() *)
	(match main with
	| None -> ()
	| Some e -> exprs := IMain e :: !exprs);
	let fid = alloc_fun_path ctx ([],"") "#init" in
	let items = List.rev !init_exprs @ List.rev !exprs in
	let exprs = List.map (function IClassInit (_,e) | IStatic (_,_,e) | IMain e -> e) items in
	let initpos = fake_pos "fun$init" in
	let f = { tf_expr = mk (TBlock exprs) t_void initpos; tf_args = []; tf_type = t_void } in
	let gen_content() = generate_static_content ctx types f items in
	ignore(make_fun ~gen_content ctx ("","") fid f None None);
	fid

(* --------------------------------------------------------------------------------------------------------------------- *)
(* WRITE *)


(* 	from -500M to +500M
	0[7] = 0-127
	10[+/-][5] [8] = -x2000/+x2000
	11[+/-][5] [24] = -x20000000/+x20000000
*)
let write_index_gen b i =
	if i < 0 then
		let i = -i in
		if i < 0x2000 then begin
			b ((i lsr 8) lor 0xA0);
			b (i land 0xFF);
		end else if i >= 0x20000000 then die "" __LOC__ else begin
			b ((i lsr 24) lor 0xE0);
			b ((i lsr 16) land 0xFF);
			b ((i lsr 8) land 0xFF);
			b (i land 0xFF);
		end
	else if i < 0x80 then
		b i
	else if i < 0x2000 then begin
		b ((i lsr 8) lor 0x80);
		b (i land 0xFF);
	end else if i >= 0x20000000 then die "" __LOC__ else begin
		b ((i lsr 24) lor 0xC0);
		b ((i lsr 16) land 0xFF);
		b ((i lsr 8) land 0xFF);
		b (i land 0xFF);
	end

(* Where the domain writing a part of the functions writes (see [write_code]). *)
let parallel_byte : (int -> unit) option Domain.DLS.key = Domain.DLS.new_key (fun () -> None)

let write_code ?timer ?pool ch code debug =
	let timer name = match timer with Some t -> t ["generate";"hl";"write";name] | None -> (fun () -> ()) in
	let t = timer "types" in
	(* the types of each function on the domains of the pool, then in order *)
	let functions_types = match pool with
		| Some pool when Array.length code.functions > 1024 ->
			(* by parts of the functions, each listing its types once *)
			let n = Array.length code.functions and chunk = 128 in
			let a = LargeArray.make_non_float ((n + chunk - 1) / chunk) in
			Domainslib.Task.parallel_for pool ~chunk_size:1 ~start:0 ~finish:(Array.length a - 1) ~body:(fun k ->
				let seen = ShapeTbl.create 256 and out = DynArray.create () in
				for i = k * chunk to min n ((k + 1) * chunk) - 1 do
					Array.iter (fun t -> if not (ShapeTbl.mem seen t) then begin ShapeTbl.add seen t (); DynArray.add out t end) (function_types code.functions.(i))
				done;
				Array.unsafe_set a k (LargeArray.of_dynarray out)
			);
			Some a
		| _ -> None
	in
	let all_types, type_index = gather_types_by_shape ?functions_types code in
	t();
	let byte_ch = IO.write_byte ch in
	let byte b = match Domain.DLS.get parallel_byte with Some f -> f b | None -> byte_ch b in
	let write_index = write_index_gen byte in

	let write_type t =
		write_index (try type_index t with Not_found -> die (tstr t) __LOC__)
	in

	let write_op op =

		let o = Obj.repr op in
		let oid = Obj.tag o in

		match op with
		| OLabel _ | ONop _ | OAssert _ ->
			byte oid
		| OCall2 (r,g,a,b) ->
			byte oid;
			write_index r;
			write_index g;
			write_index a;
			write_index b;
		| OCall3 (r,g,a,b,c) ->
			byte oid;
			write_index r;
			write_index g;
			write_index a;
			write_index b;
			write_index c;
		| OCall4 (r,g,a,b,c,d) ->
			byte oid;
			write_index r;
			write_index g;
			write_index a;
			write_index b;
			write_index c;
			write_index d;
		| OCallN (r,f,rl) | OCallClosure (r,f,rl) | OCallMethod (r,f,rl) | OCallThis (r,f,rl) | OMakeEnum (r,f,rl) | OStackAlloc (r,f,rl) ->
			byte oid;
			write_index r;
			write_index f;
			let n = List.length rl in
			if n > 0xFF then die "" __LOC__;
			byte n;
			List.iter write_index rl
		| OType (r,t) ->
			byte oid;
			write_index r;
			write_type t
		| OSwitch (r,pl,eend) ->
			byte oid;
			write_index r;
			write_index (Array.length pl);
			Array.iter write_index pl;
			write_index eend
		| OEnumField (r,e,i,idx) ->
			byte oid;
			write_index r;
			write_index e;
			write_index i;
			write_index idx;
		| _ ->
			let field n = (Obj.magic (Obj.field o n) : int) in
			match Obj.size o with
			| 1 ->
				let a = field 0 in
				byte oid;
				write_index a;
			| 2 ->
				let a = field 0 in
				let b = field 1 in
				byte oid;
				write_index a;
				write_index b;
			| 3 ->
				let a = field 0 in
				let b = field 1 in
				let c = field 2 in
				byte oid;
				write_index a;
				write_index b;
				write_index c;
			| _ ->
				die "" __LOC__
	in

	IO.nwrite_string ch "HLB";
	byte code.version;

	let flags = ref 0 in
	if debug then flags := !flags lor 1;
	byte !flags;

	write_index (Array.length code.ints);
	write_index (Array.length code.floats);
	write_index (Array.length code.strings);
	if code.version >= 5 then write_index (Array.length code.bytes);
	write_index (Array.length all_types);
	write_index (Array.length code.globals);
	write_index (Array.length code.natives);
	write_index (Array.length code.functions);
	write_index (Array.length code.constants);
	write_index code.entrypoint;

	Array.iter (IO.write_real_i32 ch) code.ints;
	Array.iter (IO.write_double ch) code.floats;

	let write_strings strings =
		let str_length = ref 0 in
		Array.iter (fun str -> str_length := !str_length + String.length str + 1) strings;
		IO.write_i32 ch !str_length;
		Array.iter (IO.write_string ch) strings;
		Array.iter (fun str -> write_index (String.length str)) strings;
	in
	write_strings code.strings;

	let write_bytes bytes =
		let bytes_length = ref 0 in
		Array.iter (fun b -> bytes_length := !bytes_length + Bytes.length b) bytes;
		IO.write_i32 ch !bytes_length;
		Array.iter (IO.nwrite ch) bytes;
		let bytes_pos = ref 0 in
		Array.iter (fun b ->
			write_index (!bytes_pos);
			bytes_pos := !bytes_pos + Bytes.length b
		) bytes;
	in
	if code.version >= 5 then write_bytes code.bytes;

	if debug then begin
		write_index (Array.length code.debugfiles);
		write_strings code.debugfiles;
	end;

	Array.iter (fun t ->
		match t with
		| HVoid -> byte 0
		| HUI8 -> byte 1
		| HUI16 -> byte 2
		| HI32 -> byte 3
		| HI64 -> byte 4
		| HF32 -> byte 5
		| HF64 -> byte 6
		| HBool -> byte 7
		| HBytes -> byte 8
		| HDyn -> byte 9
		| HFun (args,ret) | HMethod (args,ret) ->
			let n = List.length args in
			if n > 0xFF then die "" __LOC__;
			byte (match t with HFun _ -> 10 | _ -> 20);
			byte n;
			List.iter write_type args;
			write_type ret
		| HObj p | HStruct p ->
			byte (if is_struct t then 21 else 11);
			write_index p.pid;
			(match p.psuper with
			| None -> write_index (-1)
			| Some tsup -> write_type (match t with HObj _ -> HObj tsup | _ -> HStruct tsup));
			(match p.pclassglobal with
			| None -> write_index 0
			| Some g -> write_index (g + 1));
			write_index (Array.length p.pfields);
			write_index (Array.length p.pproto);
			write_index (List.length p.pbindings);
			Array.iter (fun (_,n,t) -> write_index n; write_type t) p.pfields;
			Array.iter (fun f -> write_index f.fid; write_index f.fmethod; write_index (match f.fvirtual with None -> -1 | Some i -> i)) p.pproto;
			List.iter (fun (fid,fidx) -> write_index fid; write_index fidx) p.pbindings;
		| HArray _ ->
			byte 12
		| HType ->
			byte 13
		| HRef t ->
			byte 14;
			write_type t
		| HVirtual v ->
			byte 15;
			write_index (Array.length v.vfields);
			Array.iter (fun (_,sid,t) -> write_index sid; write_type t) v.vfields
		| HDynObj ->
			byte 16
		| HAbstract (_,i) ->
			byte 17;
			write_index i
		| HEnum e ->
			byte 18;
			write_index e.eid;
			(match e.eglobal with
			| None -> write_index 0
			| Some g -> write_index (g + 1));
			write_index (Array.length e.efields);
			Array.iteri (fun i (_,nid,tl) ->
				write_index nid;
				if Array.length tl > 0xFF then die "" __LOC__;
				byte (Array.length tl);
				Array.iter write_type tl;
				if code.version >= 7 then begin
					let names = if i < Array.length e.eparams then e.eparams.(i) else [||] in
					Array.iteri (fun k _ -> write_index (if k < Array.length names then names.(k) + 1 else 0)) tl
				end
			) e.efields
		| HNull t ->
			byte 19;
			write_type t
		| HPacked t ->
			byte 22;
			write_type t
		| HGUID ->
			byte 23
	) all_types;

	let write_debug_infos debug =
		let curfile = ref (-1) in
		let curpos = ref 0 in
		let rcount = ref 0 in
		let rec flush_repeat p =
			if !rcount > 0 then begin
				if !rcount > 15 then begin
					byte ((15 lsl 2) lor 2);
					rcount := !rcount - 15;
					flush_repeat(p)
				end else begin
					let delta = p - !curpos in
					let delta = (if delta > 0 && delta < 4 then delta else 0) in
					byte ((delta lsl 6) lor (!rcount lsl 2) lor 2);
					rcount := 0;
					curpos := !curpos + delta;
				end
			end
		in
		Array.iter (fun (f,p,_) ->
			if f <> !curfile then begin
				flush_repeat(p);
				curfile := f;
				byte ((f lsr 7) lor 1);
				byte (f land 0xFF);
			end;
			if p <> !curpos then flush_repeat(p);
			if p = !curpos then
				rcount := !rcount + 1
			else
				let delta = p - !curpos in
				if delta > 0 && delta < 32 then
					byte ((delta lsl 3) lor 4)
				else begin
					byte (p lsl 3);
					byte (p lsr 5);
					byte (p lsr 13);
				end;
				curpos := p;
		) debug;
		flush_repeat(!curpos)
	in

	Array.iter write_type code.globals;
	Array.iter (fun (lib_index, name_index,ttype,findex) ->
		write_index lib_index;
		write_index name_index;
		write_type ttype;
		write_index findex;
	) code.natives;
	let write_function f =
		write_type f.ftype;
		write_index f.findex;
		write_index (Array.length f.regs);
		write_index (Array.length f.code);
		Array.iter write_type f.regs;
		Array.iter write_op f.code;
		if code.version >= 7 then write_index (f.flocal + 1);
		if debug then begin
			write_debug_infos f.debug;
			write_index (Array.length f.assigns);
			Array.iter (fun (i,p,scope_end) ->
				write_index i;
				write_index (p + 1);
				if code.version >= 6 then write_index (scope_end + 1);
			) f.assigns;
		end;
	in
	(* the functions are written by parts on the domains of the pool, each to
	   a string, then in their order *)
	let t = timer "functions" in
	(match pool with
	| Some pool when Array.length code.functions > 1024 ->
		let n = Array.length code.functions and chunk = 256 in
		let parts = Array.make ((n + chunk - 1) / chunk) "" in
		Domainslib.Task.parallel_for pool ~chunk_size:1 ~start:0 ~finish:(Array.length parts - 1) ~body:(fun k ->
			let o = IO.output_string () in
			Domain.DLS.set parallel_byte (Some (IO.write_byte o));
			Std.finally (fun () -> Domain.DLS.set parallel_byte None) (fun () ->
				for i = k * chunk to min n ((k + 1) * chunk) - 1 do write_function code.functions.(i) done
			) ();
			parts.(k) <- IO.close_out o
		);
		Array.iter (IO.nwrite_string ch) parts
	| _ ->
		Array.iter write_function code.functions);
	t();
	Array.iter (fun (g,fields) ->
		write_index g;
		write_index (Array.length fields);
		Array.iter write_index fields;
	) code.constants

(* --------------------------------------------------------------------------------------------------------------------- *)

(* a new context, or the context [prev] (kept by the compilation server) for
   a new compilation *)
let create_context ?prev com overrides =
	let get_type name =
		try
			List.find (fun t -> (t_infos t).mt_path = (["hl"],name)) com.types
		with Not_found -> try
			List.find (fun t -> (t_infos t).mt_path = (["hl";"types"],name)) com.types
		with Not_found ->
			failwith ("hl type " ^ name ^ " not found")
	in
	let get_class name =
		match get_type name with
		| TClassDecl c -> c
		| _ -> die "" __LOC__
	in
	let get_abstract name =
		match get_type name with
		| TAbstractDecl a -> a
		| _ -> die "" __LOC__
	in
	let hl_ver = Gctx.defined_value_safe ~default:"" com Define.HlVer in
	let array_impl = {
		aall = get_class "ArrayAccess";
		abase = get_class "ArrayBase";
		adyn = get_class "ArrayDyn";
		aobj = get_class "ArrayObj";
		aui8 = get_class "ArrayBytes_hl_UI8";
		aui16 = get_class "ArrayBytes_hl_UI16";
		ai32 = get_class "ArrayBytes_Int";
		af32 = get_class "ArrayBytes_hl_F32";
		af64 = get_class "ArrayBytes_Float";
		ai64 =
			if Gctx.raw_defined com "hl_legacy32"
				|| hl_ver <> "" && compare_version hl_ver "1.13.0" < 0
			then
				None
			else
				Some (get_class "ArrayBytes_hl_I64");
		aguid =
			if Gctx.raw_defined com "hl_legacy32"
				|| hl_ver <> "" && compare_version hl_ver "1.16.0" < 0
			then
				None
			else
				Some (get_class "ArrayBytes_hl_GUID");
	} in
	match prev with
	| Some prev ->
		{ prev with
			com = com;
			overrides = overrides;
			stale_types = Hashtbl.create 0;
			m = method_context 0 HVoid null_capture false;
			rec_cache = [];
			array_impl = array_impl;
			base_class = get_class "Class";
			base_enum = get_class "Enum";
			base_type = get_class "BaseType";
			core_type = get_class "CoreType";
			core_enum = get_class "CoreEnum";
			ref_abstract = get_abstract "Ref";
			ct_delayed = [];
			ct_depth = 0;
			(* the structures are found again by their virtual: the typed
			   structures of the previous compilations are not kept *)
			anons_cache = Hashtbl.create 0;
			panons = Saturn.Htbl.create ();
			virtuals_pending = [];
			virtuals_depth = 0;
			virtuals_holders = [];
			cur = new_gen_object ([],"");
		}
	| None ->
	let stamp = Atomic.fetch_and_add context_stamp 1 + 1 in
	let ctx = {
		com = com;
		hl_ver = hl_ver;
		hl2 = compare_version hl_ver "2.0.0" >= 0;
		optimize = not (Gctx.raw_defined com "hl_no_opt");
		w_null_compare = Gctx.raw_defined com "hl_w_null_compare";
		m = method_context 0 HVoid null_capture false;
		cints = new_lookup ~stamp ~slot:0 ();
		cstrings = new_lookup ~stamp ~slot:1 ();
		cbytes = new_lookup ~stamp ~slot:2 ();
		cfloats = new_lookup ~stamp ~slot:3 ();
		cglobals = new_lookup ~stamp ~slot:4 ();
		cnatives = new_lookup ~stamp ~slot:5 ();
		cconstants = new_lookup ~stamp ~slot:6 ();
		overrides = overrides;
		cached_types = Hashtbl.create 0;
		stale_types = Hashtbl.create 0;
		cached_tuples = ref PMap.empty;
		cfids = new_lookup ~stamp ~slot:7 ();
		tstring = HVoid;
		array_impl = array_impl;
		base_class = get_class "Class";
		base_enum = get_class "Enum";
		base_type = get_class "BaseType";
		core_type = get_class "CoreType";
		core_enum = get_class "CoreEnum";
		ref_abstract = get_abstract "Ref";
		anons_cache = Hashtbl.create 0;
		anon_virtuals = Hashtbl.create 0;
		rec_cache = [];
		cdebug_files = new_lookup ~stamp ~slot:8 ();
		tlock = Mutex.create ();
		tpending = ref [];
		ptypes = Saturn.Htbl.create ~hashed_type:(module TypeKey) ();
		panons = Saturn.Htbl.create ();
		ct_delayed = [];
		ct_depth = 0;
		virtuals = Hashtbl.create 0;
		virtuals_pending = [];
		virtuals_depth = 0;
		virtuals_holders = [];
		enum_ctors = Hashtbl.create 0;
		cur = new_gen_object ([],"");
	} in
	ignore(alloc_string ctx "");
	ctx.tstring <- to_type ctx ctx.com.basic.tstring;
	ignore(class_type ctx ctx.base_class [] false);
	alloc_unnamed_globals ctx;
	ctx

(* what the generation reads of all the types: the overridden methods, and
   the natives of the classes declaring a library *)
let prepare_types types =
	let overrides = Hashtbl.create 0 in
	List.iter (fun t ->
		match t with
		| TClassDecl ({ cl_path = ["hl";"types"], ("BytesIterator"|"BytesKeyValueIterator"|"ArrayBytes") } as c) ->
			add_class_flag c CExtern
		| TClassDecl c ->
			let rec loop p f =
				match p with
				| Some (p,_) when PMap.mem f.cf_name p.cl_fields || loop p.cl_super f ->
					Hashtbl.replace overrides (f.cf_name,p.cl_path) true;
					true
				| _ ->
					false
			in
			let rec check_virtual_rec c =
				has_meta (Meta.Custom ":virtual") c.cl_meta || (match c.cl_super with None -> false | Some (c,_) -> check_virtual_rec c)
			in
			if check_virtual_rec c then begin
				(*
					Assume all fields and superclass fields are overriden from this base class
					Inline methods are excluded because they cannot be overridden.
				*)
				let rec loop_cl c =
					List.iter (fun f ->
						match f.cf_kind with
						| Method MethInline -> ()
						| _ -> ignore(loop (Some (c,[])) f)
					) c.cl_ordered_fields;
					match c.cl_super with
					| None -> ()
					| Some (c,_) -> loop_cl c
				in
				loop_cl c
			end else
				List.iter (fun f -> if has_class_field_flag f CfOverride then ignore(loop c.cl_super f)) c.cl_ordered_fields;
			List.iter (fun (m,args,p) ->
				if m = Meta.HlNative then
					let lib, prefix = (match args with
					| [(EConst (String(lib,_)),_)] -> lib, ""
					| [(EConst (String(lib,_)),_);(EConst (String(p,_)),_)] -> lib, p
					| _ -> abort "hlNative on class requires library name" p
					) in
					(* adds :hlNative for all empty methods *)
					List.iter (fun f ->
						match f.cf_kind with
						| Method MethNormal when not (List.exists (fun (m,_,_) -> m = Meta.HlNative) f.cf_meta) ->
							(match f.cf_expr with
							| Some { eexpr = TFunction { tf_expr = { eexpr = TBlock ([] | [{ eexpr = TReturn (Some { eexpr = TConst _ })}]) } } } | None ->
								let name = prefix ^ String.lowercase_ascii (Str.global_replace (Str.regexp "[A-Z]+") "_\\0" f.cf_name) in
								f.cf_meta <- (Meta.HlNative, [(EConst (String(lib,SDoubleQuotes)),p);(EConst (String(name,SDoubleQuotes)),p)], p) :: f.cf_meta;
							| _ -> ())
						| _ -> ()
					) c.cl_ordered_statics
			) c.cl_meta;
 		| _ -> ()
	) types;
	overrides

(* The HL types whose declaration changed are built again in their records (the
   instances of the subclasses and the sub-interfaces as well, and the classes
   whose methods are overridden by other methods than before); returns whether
   an object kept depends on what changed: it calls a function whose
   declaration changed, or uses a type whose layout changed. The layout of a
   class is what the code using it reads: the index and the type of its fields
   and virtual methods, its functions, its interfaces; a member added does not
   change it (the code reading it changed), a member whose declaration changed
   does. *)
let memo_rebuild ctx pctx ch =
	let com = ctx.com in
	let funs = ref ch.mc_funs in
	let overrides a b = Hashtbl.iter (fun ((n,path) as k) _ ->
		if not (Hashtbl.mem b k) then begin
			Hashtbl.replace ch.mc_instances path ();
			funs := (n,path) :: !funs
		end
	) a in
	overrides pctx.overrides ctx.overrides;
	overrides ctx.overrides pctx.overrides;
	let children = Hashtbl.create 0 in
	List.iter (function
		| TClassDecl c ->
			Option.may (fun (csup,_) -> Hashtbl.add children csup.cl_path c) c.cl_super;
			if has_class_flag c CInterface then List.iter (fun (i,_) -> Hashtbl.add children i.cl_path c) c.cl_implements
		| _ -> ()
	) com.types;
	let rec mark path =
		List.iter (fun c ->
			if not (Hashtbl.mem ch.mc_instances c.cl_path) then begin
				Hashtbl.replace ch.mc_instances c.cl_path ();
				mark c.cl_path
			end
		) (Hashtbl.find_all children path)
	in
	List.iter mark (Hashtbl.fold (fun path () acc -> path :: acc) ch.mc_instances []);
	let stale = ref [] in
	(* a virtual is built again in its record when nothing else shares it *)
	let check_virtual key v =
		let same t = match t with HVirtual v2 -> v2 == v | _ -> false in
		Hashtbl.iter (fun k t -> if k <> key && same t then raise Memo_rebuild) ctx.cached_types;
		if Hashtbl.mem ctx.anon_virtuals v.vid then raise Memo_rebuild;
		let vkey = virtual_key v in
		match Hashtbl.find_opt ctx.virtuals vkey with
		| Some l -> Hashtbl.replace ctx.virtuals vkey (List.filter (fun v2 -> v2 != v) l)
		| None -> ()
	in
	let take ?(c=None) key =
		match Hashtbl.find_opt ctx.cached_types key with
		| Some t ->
			(match t with HVirtual v -> check_virtual key v | _ -> ());
			Hashtbl.remove ctx.cached_types key;
			ignore (Saturn.Htbl.try_remove ctx.ptypes key);
			Hashtbl.replace ctx.stale_types key t;
			(* what the layout was *)
			let layout = match t with
				| HObj p | HStruct p -> Some (p.psuper,p.pindex,p.pfunctions,p.pinterfaces,p.pclassglobal)
				| _ -> None
			in
			let vfields = match t with HVirtual v -> v.vfields | _ -> [||] in
			stale := (t,c,layout,vfields) :: !stale;
			true
		| None ->
			false
	in
	let key path statics = (if statics then "$" ^ snd path else snd path) :: fst path in
	let todo = ref [] in
	List.iter (function
		| TClassDecl c ->
			if Hashtbl.mem ch.mc_instances c.cl_path && take ~c:(Some (c,false)) (key c.cl_path false) then todo := (fun () -> ignore (class_type ctx c [] false)) :: !todo;
			if Hashtbl.mem ch.mc_statics c.cl_path && take ~c:(Some (c,true)) (key c.cl_path true) then todo := (fun () -> ignore (class_type ctx c [] true)) :: !todo
		| TEnumDecl e when Hashtbl.mem ch.mc_enums e.e_path ->
			let a = take (key e.e_path false) in
			let b = take (key e.e_path true) in
			if a || b then todo := (fun () -> ignore (enum_type ctx e); ignore (enum_class ctx e)) :: !todo
		| _ -> ()
	) com.types;
	Hashtbl.iter (fun path _ -> ignore (take (key path false)); ignore (take (key path true))) ch.mc_removed;
	List.iter (fun f -> f ()) (List.rev !todo);
	(* the members whose declaration changed, by class *)
	let changed_names = Hashtbl.create 0 in
	List.iter (fun (n,path) -> Hashtbl.replace changed_names path (n :: (try Hashtbl.find changed_names path with Not_found -> []))) !funs;
	(* the members of the class (and of its superclasses for the instances)
	   whose declaration changed *)
	let rec names (c,statics) =
		(try Hashtbl.find changed_names c.cl_path with Not_found -> []) @
		(match c.cl_super with Some (csup,_) when not statics -> names (csup,false) | _ -> [])
	in
	let same_layout p (psup,pindex,pfunctions,pinterfaces,pglobal) c =
		let rebuilt = Hashtbl.mem ctx.cached_types (match c with Some (c,statics) -> key c.cl_path statics | None -> []) in
		rebuilt &&
		(match psup, p.psuper with None, None -> true | Some a, Some b -> a == b | _ -> false) &&
		pglobal = p.pclassglobal &&
		(try
			(* a member removed is only read by code typed again *)
			PMap.iter (fun n (i,t) -> match (try Some (PMap.find n p.pindex) with Not_found -> None) with Some (i2,t2) -> if i <> i2 || not (same_shape t t2) then raise Exit | None -> ()) pindex;
			PMap.iter (fun n g -> match (try Some (PMap.find n p.pfunctions) with Not_found -> None) with Some g2 -> if g <> g2 then raise Exit | None -> ()) pfunctions;
			let l1 = PMap.foldi (fun t i acc -> (t,i) :: acc) pinterfaces [] and l2 = PMap.foldi (fun t i acc -> (t,i) :: acc) p.pinterfaces [] in
			if List.length l1 <> List.length l2 || not (List.for_all2 (fun (t1,i1) (t2,i2) -> i1 = i2 && same_shape t1 t2) l1 l2) then raise Exit;
			true
		with Exit | Not_found | Invalid_argument _ ->
			false) &&
		(match c with
		| Some c -> List.for_all (fun n -> not ((PMap.mem n pindex && PMap.mem n p.pindex) || (PMap.mem n pfunctions && PMap.mem n p.pfunctions))) (names c)
		| None -> true)
	in
	(* after the construction: the records are hashed by their content *)
	let protos = PhysProto.create 0 and virtuals = PhysVirtual.create 0 and enums = PhysEnum.create 0 in
	List.iter (fun (t,c,layout,vfields) ->
		match t, layout with
		| (HObj p | HStruct p), Some l -> if not (same_layout p l c) then PhysProto.replace protos p ()
		| HVirtual v, _ ->
			let same = Array.length vfields = Array.length v.vfields && (try Array.for_all2 (fun (n,_,t) (n2,_,t2) -> n = n2 && same_shape t t2) vfields v.vfields with Invalid_argument _ -> false) in
			if not same then PhysVirtual.replace virtuals v ()
		| HEnum e, _ -> PhysEnum.replace enums e ()
		| _ -> ()
	) !stale;
	let fids = Hashtbl.create 0 in
	List.iter (fun k -> match Hashtbl.find_opt ctx.cfids.map k with Some i -> Hashtbl.replace fids i () | None -> ()) !funs;
	if !memo_trace then prerr_endline (Printf.sprintf "hl memo: %d types built again, %d layouts changed, %d functions changed" (List.length !stale) (PhysProto.length protos + PhysVirtual.length virtuals + PhysEnum.length enums) (Hashtbl.length fids));
	let rec dep t =
		match t with
		| HObj p | HStruct p -> PhysProto.mem protos p
		| HVirtual v -> PhysVirtual.mem virtuals v
		| HEnum e -> PhysEnum.mem enums e
		| HFun (args,ret) | HMethod (args,ret) -> List.exists dep args || dep ret
		| HArray t | HRef t | HNull t | HPacked t -> dep t
		| _ -> false
	in
	if PhysProto.length protos + PhysVirtual.length virtuals + PhysEnum.length enums + Hashtbl.length fids = 0 then (fun _ -> false) else
	(fun o -> Array.exists (fun f -> Hashtbl.mem fids f) o.o_syms.s_funs || Array.exists (fun t -> not (is_immediate t) && dep t) o.o_syms.s_types)

(* the generation of the code: the objects of the classes (kept from [prev],
   the previous generation, when their body did not change), of the entry
   point and of the enum constructors, then their link *)
exception Generation_failed of exn * Printexc.raw_backtrace

let open_dump_file com file =
	Path.create_file true "" [] [Gctx.defined_value_safe ~default:"dump" com Define.DumpPath; file]

let generate_code ?(quiet=false) ?(sequential=false) com prev =
	let timer = Timer.start_timer com.timer_ctx in
	let overrides = prepare_types com.types in
	let ctx, prev_objects, depends = match prev with
		| Some (pctx,objects,ch) ->
			let ctx = create_context ~prev:pctx com overrides in
			ctx, objects, memo_rebuild ctx pctx ch
		| None -> create_context com overrides, Hashtbl.create 0, (fun _ -> false)
	in
	let dump = Gctx.defined com Define.Dump in
	(* the classes: kept, or generated again on the domains of the pool (each
	   with a context of its own sharing the tables), the largest first *)
	let t = timer ["generate";"hl";"functions"] in
	let classes = Array.of_list (List.filter_map (fun t ->
		match t with
		| TClassDecl c -> Some (s_type_path c.cl_path,t,c,class_body c)
		| _ -> None
	) com.types) in
	(* the objects kept: the fingerprints of the bodies of the modules typed
	   again are computed on the domains of the pool *)
	let kept = Array.make (Array.length classes) None in
	if Hashtbl.length prev_objects > 0 then begin
		let t = timer ["generate";"hl";"functions";"memo check"] in
		let check i =
			let (key,_,c,body) = classes.(i) in
			match Hashtbl.find_opt prev_objects key with
			| Some o ->
				if same_files o && not (depends o) then
					(match same_body o c body with
					| Some fps -> kept.(i) <- Some { o with o_body = body; o_fps = fps; o_module = c.cl_module }
					| None -> ())
			| None -> ()
		in
		Parallel.run_with_pool com.pool (fun pool ->
			match pool with
			| Some pool when not sequential -> Domainslib.Task.parallel_for pool ~chunk_size:4 ~start:0 ~finish:(Array.length classes - 1) ~body:check
			| _ -> for i = 0 to Array.length classes - 1 do check i done
		);
		if !memo_trace then Array.iteri (fun i (key,_,_,_) -> if kept.(i) = None then prerr_endline ("hl memo: generating " ^ key)) classes;
		t()
	end;
	let generated = Array.make (Array.length classes) None in
	let emit_warnings l = if not quiet then List.iter (fun (msg,p) -> com.warning WGenerator [] msg p) l in
	(* on one domain, the warnings of a class are emitted as soon as it is
	   generated, or fails *)
	let emitted = ref false in
	let generate i =
		let (_,t,c,body) = classes.(i) in
		let ctx = { ctx with m = method_context 0 HVoid null_capture false; cur = new_gen_object ([],""); rec_cache = []; ct_delayed = []; ct_depth = 0; virtuals_pending = []; virtuals_holders = []; virtuals_depth = 0 } in
		match generate_object ctx t c body with
		| o ->
			if !emitted then emit_warnings o.o_warnings;
			generated.(i) <- Some o
		| exception e when !emitted ->
			emit_warnings (List.rev ctx.cur.g_warnings);
			raise e
	in
	let generate_sequential () =
		emitted := true;
		Array.iteri (fun i o -> match o with Some o -> emit_warnings o.o_warnings | None -> generate i) kept
	in
	let todo = DynArray.create () in
	Array.iteri (fun i o -> if o = None then DynArray.add todo i) kept;
	let todo = DynArray.to_array todo in
	Atomic.incr generation_stamp;
	(if sequential || Array.length todo < 16 then
		generate_sequential ()
	else begin
		(* a failure is reported by a sequential generation, in the order of the types *)
		let failed = Atomic.make None in
		let weights = Array.map (fun i -> let (_,_,c,_) = classes.(i) in List.length c.cl_ordered_fields + List.length c.cl_ordered_statics) todo in
		let order = Array.init (Array.length todo) (fun k -> k) in
		Array.stable_sort (fun a b -> compare weights.(b) weights.(a)) order;
		Parallel.run_with_pool com.pool (fun pool ->
			match pool with
			| None -> generate_sequential ()
			| Some pool ->
				Domainslib.Task.parallel_for pool ~chunk_size:1 ~start:0 ~finish:(Array.length order - 1) ~body:(fun k ->
					if Option.is_none (Atomic.get failed) then try generate todo.(order.(k)) with e -> ignore (Atomic.compare_and_set failed None (Some (e,Printexc.get_raw_backtrace ())))
				)
		);
		Option.may (fun (e,bt) -> raise (Generation_failed (e,bt))) (Atomic.get failed)
	end);
	let fresh = DynArray.create () and objects = Hashtbl.create (Array.length classes) and hits = ref 0 in
	let class_objects = Array.to_list (Array.mapi (fun i (key,_,_,_) ->
		let o = match kept.(i), generated.(i) with
			| Some o, _ ->
				incr hits;
				if not !emitted then emit_warnings o.o_warnings;
				o
			| None, Some o ->
				if not !emitted then emit_warnings o.o_warnings;
				DynArray.add fresh o;
				o
			| None, None -> die "" __LOC__
		in
		Hashtbl.replace objects key o;
		o
	) classes) in
	t();
	(* the entry point and the enum constructors *)
	let t = timer ["generate";"hl";"init"] in
	ctx.cur <- new_gen_object ([],"");
	let entry = try
		generate_static_init ctx com.types com.main.main_expr
	with e ->
		emit_warnings (List.rev ctx.cur.g_warnings);
		raise e
	in
	let entry_object = make_object ctx.cur in
	emit_warnings entry_object.o_warnings;
	DynArray.add fresh entry_object;
	let enum_objects = generate_enum_ctors ctx com.types in
	t();
	(* the optimization of the functions generated *)
	if ctx.optimize then begin
		let t = timer ["generate";"hl";"opt"] in
		let todo = DynArray.create () in
		DynArray.iter (fun o -> Array.iteri (fun i f -> if f.need_opt then DynArray.add todo (o,i)) o.o_funs) fresh;
		let get_str = DynArray.get ctx.cstrings.arr in
		if dump then begin
			let ch = IO.output_channel (open_dump_file com "hlopt.txt") in
			DynArray.iter (fun (o,i) ->
				let f, dumpstr = Hlopt.optimize true get_str o.o_funs.(i) in
				IO.nwrite_string ch dumpstr;
				o.o_funs.(i) <- f
			) todo;
			IO.close_out ch
		end else begin
			(* on the pool of the compilation: its domains are kept, with their
			   larger minor heaps (a new pool per generation pays both) *)
			let opt k = let (o,i) = DynArray.get todo k in o.o_funs.(i) <- fst (Hlopt.optimize false get_str o.o_funs.(i)) in
			let n = DynArray.length todo in
			Parallel.run_with_pool com.pool (fun pool ->
				match pool with
				| None -> for k = 0 to n - 1 do opt k done
				| Some pool -> Domainslib.Task.parallel_for pool ~chunk_size:16 ~start:0 ~finish:(n - 1) ~body:opt
			)
		end;
		t();
	end;
	(* the link *)
	let t = timer ["generate";"hl";"link"] in
	let t2 = timer ["generate";"hl";"link";"scan"] in
	let sizes = syms_sizes ctx in
	let scan = Hashtbl.fold (fun _ o acc -> o :: acc) enum_objects (DynArray.to_list fresh) in
	let scan = Array.of_list scan in
	Parallel.run_with_pool com.pool (fun pool ->
		let body i = let o = scan.(i) in o.o_syms <- object_syms sizes o in
		match pool with
		| Some pool when Array.length scan > 16 -> Domainslib.Task.parallel_for pool ~chunk_size:4 ~start:0 ~finish:(Array.length scan - 1) ~body
		| _ -> for i = 0 to Array.length scan - 1 do body i done
	);
	DynArray.iter (fun o ->
		o.o_files <- Array.map (fun f ->
			let file = DynArray.get ctx.cdebug_files.arr f in
			file, (try Some (ThreadSafeHashtbl.find Lexer.all_files file) with Not_found -> None)
		) o.o_syms.s_files
	) fresh;
	t2();
	let all = Array.of_list (class_objects @ [entry_object]) in
	let code, gnames, protos = link ctx all enum_objects entry in
	t();
	let code = if ctx.optimize && ctx.hl2 && not (Gctx.raw_defined com "hl_no_stack_alloc") then begin
		let t = timer ["generate";"hl";"escape"] in
		let code = Parallel.run_with_pool com.pool (fun pool -> Hlescape.optimize pool (get_no_store com) code protos) in
		t();
		code
	end else
		code
	in
	ctx, objects, code, gnames, !hits

let make_context_sign com =
	let mhash = Hashtbl.create 0 in
	List.iter (fun t ->
		let mt = t_infos t in
		let mid = mt.mt_module.m_id in
		Hashtbl.add mhash mid true
	) com.types;
	let data = Marshal.to_string mhash [No_sharing] in
	Digest.to_hex (Digest.string data)

let prev_sign = ref "" and prev_data = ref ""

let header_size = 4 + 16

let add_header code data =
	if code.version < 7 then data else begin
		let len = String.length data + header_size in
		let header = Bytes.create header_size in
		Bytes.set_int32_le header 0 (Int32.of_int len);
		Bytes.blit_string (Digest.string data) 0 header 4 16;
		String.sub data 0 4 ^ Bytes.unsafe_to_string header ^ String.sub data 4 (String.length data - 4)
	end

let write_bytecode com code =
	let ch = IO.output_string() in
	Parallel.run_with_pool com.pool (fun pool -> write_code ~timer:(Timer.start_timer com.timer_ctx) ?pool ch code (not (Gctx.raw_defined com "hl_no_debug")));
	add_header code (IO.close_out ch)

let generate com =
	let dump = Gctx.defined com Define.Dump in
	let hl_check = Gctx.raw_defined com "hl_check" in

	let sign = make_context_sign com in
	if sign = !prev_sign && not dump && not hl_check then begin
		(* reuse previously generated data *)
		Common.write_file_if_changed com.file !prev_data
	end else

	let hl_ver = Gctx.defined_value_safe ~default:"" com Define.HlVer in
	if Gctx.raw_defined com "hl_legacy32" && hl_ver <> "" && compare_version hl_ver "2.0.0" >= 0 then
		com.warning WGenerator [] "-D hl_legacy32 is for 32-bit compatibility, but 32-bit builds are no longer supported since HashLink 2.0 (hl_ver >= 2.0.0)" (fake_pos "-D hl_legacy32");

	(* in the server, the objects of the classes and their context are kept for
	   the next compilations *)
	let memo = com.is_server && not dump in
	memo_trace := Gctx.raw_defined com "hl_memo_trace";
	let memo_sign = Define.get_signature com.defines and memo_resources = List.sort compare (Hashtbl.fold (fun k v acc -> (k,v) :: acc) com.resources []) in
	(* the declarations, compared with those of the previous generation *)
	let t = Timer.start_timer com.timer_ctx ["generate";"hl";"functions";"memo declarations"] in
	let decls = if not memo then None else begin
		ignore (prepare_types com.types);
		let items, groups = struct_items com.types in
		Some (items, groups, Array.make (Array.length items) None)
	end in
	let prev = match !memo_prev, decls with
		| Some prev, Some (items,groups,fps) ->
			let par n f =
				Parallel.run_with_pool com.pool (fun pool ->
					match pool with
					| Some pool -> Domainslib.Task.parallel_for pool ~chunk_size:16 ~start:0 ~finish:(n - 1) ~body:f
					| None -> for i = 0 to n - 1 do f i done
				)
			in
			let changes = if prev.m_sign = memo_sign && prev.m_resources = memo_resources then memo_diff par prev items groups fps else None in
			if Option.is_none changes && !memo_trace then prerr_endline "hl memo: the declarations changed";
			Option.map (fun ch -> prev, ch) changes
		| _ ->
			None
	in
	t();
	(* a generation that fails does not leave a context to keep *)
	memo_prev := None;
	(* -D hl-gen-sequential: the classes are generated on one domain *)
	let sequential = Gctx.raw_defined com "hl_gen_sequential" in
	let rec run prev =
		try
			generate_code ~sequential com prev
		with
		| Memo_rebuild | Generation_failed (Memo_rebuild,_) when prev <> None ->
			if !memo_trace then prerr_endline "hl memo: a type cannot be built again in its record";
			run None
		| Generation_failed ((Out_of_memory | Stack_overflow | Sys.Break) as e,bt) ->
			Printexc.raise_with_backtrace e bt
		| Generation_failed (e,bt) ->
			(* the error of the first class, in the order of the types *)
			ignore (generate_code ~sequential:true com None);
			(* the failure only happens in parallel: it is not hidden *)
			Printexc.raise_with_backtrace e bt
	in
	let ctx, objects, code, gnames, hits = run (Option.map (fun (prev,ch) -> prev.m_ctx, prev.m_objects, ch) prev) in
	Option.may (fun (items,groups,fps) ->
		memo_prev := Some { m_ctx = ctx; m_sign = memo_sign; m_resources = memo_resources; m_struct = items; m_groups = groups; m_fps = fps; m_objects = objects };
	) decls;
	if !memo_trace then prerr_endline (Printf.sprintf "hl memo: %d classes kept" hits);
	(* -D hl-memo-check: the output is the same as a generation from scratch *)
	let code, gnames, data = if hits > 0 && Gctx.raw_defined com "hl_memo_check" then begin
		let _, _, code2, gnames2, _ = generate_code ~quiet:true ~sequential com None in
		let d1 = write_bytecode com code and d2 = write_bytecode com code2 in
		if d1 <> d2 then begin
			let dump code =
				let b = Buffer.create 0 in
				Hlcode.dump (fun s -> Buffer.add_string b s; Buffer.add_char b '\n') code;
				Buffer.contents b
			in
			let write f s = let ch = open_out_bin f in output_string ch s; close_out ch in
			write (com.file ^ ".memo.txt") (dump code);
			write (com.file ^ ".cold.txt") (dump code2);
			prerr_endline ("hl memo check: the output differs from a generation from scratch, see " ^ com.file ^ ".memo.txt and .cold.txt");
			code2, gnames2, Some d2
		end else
			code, gnames, Some d1
	end else
		code, gnames, None
	in

	if dump then begin
		let ch = open_dump_file com "hlcode.txt" in
		Hlcode.dump (fun s -> output_string ch (s ^ "\n")) code;
		close_out ch;
	end;
	if hl_check then Hlinterp.check com.error code;
	let t = Timer.start_timer com.timer_ctx ["generate";"hl";"write"] in

	let escape_command s =
		let b = Buffer.create 0 in
		String.iter (fun ch -> if (ch=='"' || ch=='\\' ) then Buffer.add_string b "\\";  Buffer.add_char b ch) s;
		"\"" ^ Buffer.contents b ^ "\""
	in

	if Path.file_extension com.file = "c" then begin
		if not (Gctx.defined com Define.SourceHeader) then begin
			let version_major = com.version.major in
			let version_minor = com.version.minor in
			let version_revision = com.version.revision in
			Gctx.define_value com Define.SourceHeader (Printf.sprintf "Generated by HLC %d.%d.%d (HL v%d)" version_major version_minor version_revision code.version);
		end;
		Hl2c.write_c com com.file code gnames (Domain.recommended_domain_count ());
		let t = Timer.start_timer com.timer_ctx ["nativecompile";"hl"] in
		if not (Gctx.defined com Define.NoCompilation) && com.run_command_args "haxelib" ["run";"hashlink";"build";escape_command com.file] <> 0 then failwith "Build failed";
		t();
	end else begin
		let str = match data with Some d -> d | None -> write_bytecode com code in
		Common.write_file_if_changed com.file str;
		prev_sign := sign;
		prev_data := str;
	end;
	Hlopt.clean_cache();
	t();
	if Gctx.raw_defined com "run" then begin
		if com.run_command_args "haxelib" ["run";"hashlink";"run";escape_command com.file] <> 0 then failwith "Failed to run HL";
	end;
	if Gctx.defined com Define.Interp then
		try
			let t = Timer.start_timer com.timer_ctx ["generate";"hl";"interp"] in
			let ctx = Hlinterp.create true in
			Hlinterp.add_code ctx code;
			t();
		with
			Failure msg -> abort msg null_pos
