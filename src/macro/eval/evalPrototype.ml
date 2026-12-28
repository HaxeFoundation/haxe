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

open Globals
open Type
open EvalValue
open EvalContext
open EvalEncode
open EvalHash
open EvalJit
open EvalJitContext
open EvalExceptions
open EvalMisc

(* JITs expression [e] and executes the result immediately. *)
let eval_expr ctx kind e =
	catch_exceptions ctx (fun () ->
		let jit,f = jit_expr ctx e in
		let num_captures = IntHashtbl.length jit.captures in
		let info = create_env_info true e.epos.pfile (ctx.file_keys#get e.epos.pfile) kind jit.capture_infos jit.max_num_locals num_captures in
		let env = push_environment ctx info in
		Std.finally (fun _ -> pop_environment ctx env) f env
	) e.Type.epos

(* The recorder of the executions of field [cf] of [c] (macro context). An
   inherited constructor is the one of the class declaring it. *)
let exec_recorder ctx c cf =
	if not ctx.is_macro then None else
	let rec owner c cf = match c.cl_super with
		| Some (csup,_) when has_class_field_flag cf CfInheritedConstructor ->
			(match csup.cl_constructor with Some cf' -> owner csup cf' | None -> c,cf)
		| _ -> c,cf
	in
	let c,cf = if DepRecord.is_constructor c cf then owner c cf else c,cf in
	DepRecord.exec_recorder (DepRecord.field_key c cf) "exec"

(* [f], recorded by [recorder] each time it is called. *)
let recording recorder f = match recorder with
	| None -> f
	| Some r -> (fun vl -> r (DomainLocal.get current_epoch); f vl)

(* Creates constructor function for class [c], if it has a constructor. *)
let create_constructor ctx c =
	match c.cl_constructor with
	| Some ({cf_expr = Some {eexpr = TFunction tf; epos = pos}} as cf) when not (has_class_flag c CExtern) ->
		let key = path_hash c.cl_path in
		let on_call = exec_recorder ctx c cf in
		let v = AtomicLazy.from_fun (fun () -> vfunction (recording on_call (jit_tfunction ctx key key_new tf false pos))) in
		ctx.constructors <- IntMap.add key v ctx.constructors;
	| _ ->
		()

(*
	PrototypeBuilder manages the intermediate state of prototypes. Due to mutual dependencies,
	prototypes have to be created in multiple steps similar to how types have to be loaded.

	The procedure is as follows:

	1. Create an instance of [prototype_context] using [create].
	2. Add fields to it and call [finalize].
	3. Invoke the function returned by [finalize] to initialize fields.
*)
module PrototypeBuilder = struct
	type prototype_context = {
		ctx : context;
		(* The hashed path of the prototype. *)
		key : int;
		(* The parent prototype, if exists. *)
		parent : vprototype option;
		(* The kind of the prototype. *)
		kind : vprototype_kind;
		(* The fields of the prototype. A field here is a pair of its hashed name and its (lazyfied) value. *)
		fields : (int * value AtomicLazy.t) DynArray.t;
		(* The instance fields of the prototype. See above. *)
		instance_fields : (int * value AtomicLazy.t) DynArray.t;
		(* Initial values replacing the ones of an inherited instance field, instead of adding a new one. *)
		instance_field_overrides : (int * value AtomicLazy.t) DynArray.t;
		(* The metadata expression, if exists. *)
		meta : texpr option;
		(* Whether or not the prototype is static. *)
		is_static : bool;
	}

	(* Creates a new prototype context using the provided information. *)
	let create ctx key parent kind meta =
		let is_static = match kind with PClass _ | PEnum _ -> true | PInstance | PObject -> false in
		{
			ctx = ctx;
			key = key;
			parent = parent;
			kind = kind;
			fields = DynArray.create ();
			instance_fields = DynArray.create ();
			instance_field_overrides = DynArray.create ();
			meta = meta;
			is_static = is_static;
		}

	(* Adds a prototype (static) field. *)
	let add_proto_field pctx name v =
		DynArray.add pctx.fields (name,v)

	(* Adds an instance (non-static) field. *)
	let add_instance_field pctx name v =
		DynArray.add pctx.instance_fields (name,v)

	(* Changes the initial value of an inherited instance field, keeping its offset. *)
	let override_instance_field pctx name v =
		DynArray.add pctx.instance_field_overrides (name,v)

	(* Forces the lazy field values and assigns them to the prototype. *)
	let initialize_fields pctx proto =
		DynArray.iteri (fun i (_,v) -> proto.pfields.(i) <- AtomicLazy.force v) pctx.fields

	(* Processes the field information and returns an initialization function. *)
	let finalize pctx =
		let ctx = pctx.ctx in
		(* Add builtins (from EvalStdLib). *)
		let builtins = try IntMap.find pctx.key (if pctx.is_static then ctx.builtins.static_builtins else ctx.builtins.instance_builtins) with Not_found -> [] in
		List.iter (fun (s,v) ->
			try
				let i = DynArray.index_of (fun (name',_) -> name' = s) pctx.fields in
				DynArray.set pctx.fields i (s,(AtomicLazy.from_val v))
			with Not_found ->
				add_proto_field pctx s (AtomicLazy.from_val v)
		) builtins;
		(* Add metadata field *)
		begin match pctx.meta with
			| None -> ()
			| Some e -> DynArray.add pctx.fields (key___meta__,AtomicLazy.from_fun (fun () -> match eval_expr ctx (EKMethod(pctx.key,key___meta__)) e with Some e -> e | None -> vnull))
		end;
		(* Create the mapping from hashed name to field offset for prototype fields. *)
		let _,pnames = DynArray.fold_left (fun (i,acc) (name,_) -> i + 1,IntMap.add name i acc) (0,IntMap.empty) pctx.fields in
		let pinstance_names,pinstance_fields,f = if not pctx.is_static then begin
			(* Combines parent instance fields with current instance fields. *)
			let names,fields = match pctx.parent with
				| Some proto -> proto.pinstance_names,proto.pinstance_fields
				| None -> IntMap.empty,[||]
			in
			let offset = Array.length fields in
			let a = Array.make (offset + DynArray.length pctx.instance_fields) vnull in
			Array.blit fields 0 a 0 (offset);
			(* Create the mapping from hashed name to field offset for instance fields. *)
			let names,_ = DynArray.fold_left (fun (fields,count) (name,v) ->
				IntMap.add name count fields,count + 1
			) (names,offset) pctx.instance_fields in
			names,a,(fun proto ->
				Array.iteri (fun i v -> a.(i) <- v) fields;
				DynArray.iteri (fun i (_,v) -> a.(i + offset) <- AtomicLazy.force v) pctx.instance_fields;
				DynArray.iter (fun (name,v) -> match IntMap.find_opt name names with
					| Some i -> a.(i) <- AtomicLazy.force v
					| None -> ()
				) pctx.instance_field_overrides;
				initialize_fields pctx proto;
			)
		end else
			IntMap.empty,[||],(fun proto ->
				initialize_fields pctx proto;
			)
		in
		(* Create the prototype. *)
		let proto = {
			ppath = pctx.key;
			pfields = Array.make (DynArray.length pctx.fields) vnull;
			pnames = pnames;
			pinstance_fields = pinstance_fields;
			pinstance_names = pinstance_names;
			pparent = pctx.parent;
			pkind = pctx.kind;
			pvalue = vnull;
			pinitializing = false;
			pexec = [];
			pdomain_seen = [||];
			preset = [||];
			presettable = [||];
			pshared = [||];
			pdomain = [||];
			pdomain_gen = [||];
			pdomain_epoch = [||];
			pvolatile = [||];
			pfrozen = [||];
		} in
		proto.pvalue <- vprototype proto;
		(* Register the prototype. *)
		if pctx.is_static then
			ctx.static_prototypes#add proto
		else begin
			ctx.instance_prototypes <- IntMap.add pctx.key proto ctx.instance_prototypes;
			if pctx.key = key_String then ctx.string_prototype <- proto
			else if pctx.key = key_Array then ctx.array_prototype <- proto
			else if pctx.key = key_eval_Vector then ctx.vector_prototype <- proto
		end;
		proto,f
end

let is_removable_field cf =
	has_class_field_flag cf CfExtern || has_class_field_flag cf CfGeneric

let is_persistent cf =
	Meta.has Meta.Persistent cf.cf_meta

let create_static_prototype ctx mt =
	let path = (t_infos mt).mt_path in
	let key = path_hash path in
	let com = if ctx.is_macro then (EvalContext.curapi ctx).MacroApi.get_macro_com() else (EvalContext.curapi ctx).MacroApi.get_com() in
	let meta = Texpr.build_metadata com.Common.basic mt in
	(* the initializers an expansion reading the variables depends on *)
	let recorders = ref [] in
	let o = match mt with
	| TClassDecl c ->
		let pparent = match c.cl_super with
			| None -> None
			| Some(csup,_) -> Some (get_static_prototype ctx (path_hash csup.cl_path) c.cl_pos)
		in
		let rec collect_interfaces acc (c,_) =
			let acc = List.fold_left (fun acc c -> collect_interfaces acc c) acc c.cl_implements in
			path_hash c.cl_path :: acc
		in
		let interfaces = collect_interfaces [] (c,[]) in
		let pctx = PrototypeBuilder.create ctx key pparent (PClass interfaces) meta in
		let fields = List.filter (fun cf -> not (is_removable_field cf)) c.cl_ordered_statics in
		let delays = DynArray.create() in
		if not (has_class_flag c CExtern) then List.iter (fun cf -> match cf.cf_kind,cf.cf_expr with
			| Method _,Some {eexpr = TFunction tf; epos = pos} ->
				let name = hash cf.cf_name in
				let on_call = exec_recorder ctx c cf in
				PrototypeBuilder.add_proto_field pctx name (AtomicLazy.from_fun (fun () -> vstatic_function (recording on_call (jit_tfunction ctx key name tf true pos))));
			| Var _,Some e ->
				let name = hash cf.cf_name in
				PrototypeBuilder.add_proto_field pctx name (AtomicLazy.from_val vnull);
				let i = DynArray.length pctx.PrototypeBuilder.fields - 1 in
				let persistent = is_persistent cf in
				let field_path = s_type_path path ^ "." ^ cf.cf_name in
				let record = exec_recorder ctx c cf in
				if not persistent then Option.may (fun r -> recorders := r :: !recorders) record;
				(* when the types are added, then again for every compilation of the
				   server (see [static_prototypes#reset]) *)
				let init set proto =
					Option.may (fun r -> r (DomainLocal.get current_epoch)) record;
					let old = DomainLocal.get DepRecord.current_static in
					DomainLocal.set DepRecord.current_static (Some field_path);
					set proto i (Std.finally (fun () -> DomainLocal.set DepRecord.current_static old) (fun () ->
						match eval_expr ctx (EKMethod(key,name)) e with Some e -> e | None -> vnull
					) ())
				in
				DynArray.add delays (persistent,i,init (fun proto i v -> proto.pfields.(i) <- v),init set_static)
			| Var _,None when is_physical_field cf ->
				PrototypeBuilder.add_proto_field pctx (hash cf.cf_name) (AtomicLazy.from_val vnull);
				let i = DynArray.length pctx.PrototypeBuilder.fields - 1 in
				(* initialized again to its initial value, which the native part of
				   the standard library may have given *)
				let initial = ref vnull in
				DynArray.add delays (is_persistent cf,i,(fun proto -> initial := proto.pfields.(i)),(fun proto -> set_static proto i !initial))
			| _,None when is_physical_field cf ->
				PrototypeBuilder.add_proto_field pctx (hash cf.cf_name) (AtomicLazy.from_val vnull);
			|  _ ->
				()
		) fields;
		begin match TClass.get_cl_init c with
			| None -> ()
			| Some e ->
				let record = if ctx.is_macro then DepRecord.exec_recorder (s_type_path c.cl_path) "exec-init" else None in
				Option.may (fun r -> recorders := r :: !recorders) record;
				let init _ =
					Option.may (fun r -> r (DomainLocal.get current_epoch)) record;
					ignore(eval_expr ctx (EKMethod(key,key___init__)) e)
				in
				DynArray.add delays (false,-1,init,init)
		end;
		PrototypeBuilder.finalize pctx,(DynArray.to_list delays)
	| TEnumDecl en ->
		let names = List.map (fun name ->
			let ef = PMap.find name en.e_constrs in
			let args = match follow ef.ef_type with
				| TFun(args,_) ->
					List.map (fun (n,_,_) -> hash n) args
				| _ ->
					[]
			in
			name,args
		) en.e_names in
		let pctx = PrototypeBuilder.create ctx key None (PEnum names) meta in
		let enum_field_value ef = match follow ef.ef_type with
			| TFun(args,_) ->
				let f = (fun vl -> encode_enum_value key ef.ef_index (Array.of_list vl) (Some ef.ef_pos)) in
				vstatic_function f
			| _ -> encode_enum_value key ef.ef_index [||] (Some ef.ef_pos)
		in
		PMap.iter (fun name ef -> PrototypeBuilder.add_proto_field pctx (hash name ) (AtomicLazy.from_val (enum_field_value ef))) en.e_constrs;
		PrototypeBuilder.finalize pctx,[];
	| TAbstractDecl a ->
		let pctx = PrototypeBuilder.create ctx key None (PClass []) meta in
		PrototypeBuilder.finalize pctx,[];
	| _ ->
		die "" __LOC__
	in
	(fst (fst o)).pexec <- !recorders;
	let rec loop v name path = match path with
		| [] ->
			set_field v (hash name) (vprototype (fst (fst o)))
		| s :: sl ->
			let key = hash s in
			let v2 = EvalField.field v key in
			let v2 = match v2 with
				| VNull -> encode_obj []
				| _ -> v2
			in
			set_field v key v2;
			loop v2 name sl;
	in
	if ctx.debug.support_debugger then
		loop ctx.toplevel (snd path) (fst path);
	o

let create_instance_prototype ctx c =
	let pparent = match c.cl_super with
		| None -> None
		| Some(c,_) -> Some (get_instance_prototype ctx (path_hash c.cl_path) c.cl_pos)
	in
	let key = path_hash c.cl_path in
	let pctx = PrototypeBuilder.create ctx key pparent PInstance None in
	let fields = List.filter (fun cf -> not (is_removable_field cf)) c.cl_ordered_fields in
	if (has_class_flag c CExtern) && c.cl_path <> ([],"String") then
		()
	else List.iter (fun cf -> match cf.cf_kind,cf.cf_expr with
		| Method meth,Some {eexpr = TFunction tf; epos = pos} ->
			let name = hash cf.cf_name in
			let on_call = exec_recorder ctx c cf in
			let v = AtomicLazy.from_fun (fun () -> vfunction (recording on_call (jit_tfunction ctx key name tf false pos))) in
			(* an overriding dynamic method only changes the initial value of the parent's field *)
			if meth = MethDynamic then
				if has_class_field_flag cf CfOverride then PrototypeBuilder.override_instance_field pctx name v
				else PrototypeBuilder.add_instance_field pctx name v;
			PrototypeBuilder.add_proto_field pctx name v
		| Var _,_ when is_physical_field cf ->
			let name = hash cf.cf_name in
			PrototypeBuilder.add_instance_field pctx name (AtomicLazy.from_val vnull);
		| Method meth,None when has_class_field_flag cf CfAbstract ->
			let name = hash cf.cf_name in
			let v = AtomicLazy.from_val vnull in
			PrototypeBuilder.add_proto_field pctx name v
		| _ ->
			()
	) fields;
	PrototypeBuilder.finalize pctx

(* The prototypes of the anonymous objects are created by the domains running
   macros: their cache is protected. *)
let object_mutex = Mutex.create ()

let get_object_prototype ctx l =
	let l = List.sort (fun (i1,_) (i2,_) -> if i1 = i2 then 0 else if i1 < i2 then -1 else 1) l in
	Mutex.protect object_mutex @@ fun () ->
	let name =
		let ids = List.map fst l in
		try
			Hashtbl.find ctx.object_name_cache ids
		with Not_found ->
			let sfields = String.concat "," (List.map (fun i -> Printf.sprintf ":%s" (rev_hash i)) ids) in
			let name = hash (Printf.sprintf "eval.object.Object[%s]" sfields) in
			Hashtbl.replace ctx.object_name_cache ids name;
			name
	in
	let proto =
		try
			IntMap.find name ctx.instance_prototypes
		with Not_found ->
			let pctx = PrototypeBuilder.create ctx name None PObject None in
			List.iter (fun (name,_) -> PrototypeBuilder.add_instance_field pctx name (AtomicLazy.from_val vnull)) l;
			let proto = fst (PrototypeBuilder.finalize pctx) in
			ctx.instance_prototypes <- IntMap.add name proto ctx.instance_prototypes;
			proto
	in
	proto,l

let add_types ctx types ready =
	(* The types are known by the interpreter once their prototypes are made: an
	   error before (in [ready], or making a prototype) leaves the types of the
	   call unknown, and the next compilation reusing the interpreter adds them
	   again (it would skip a type of a module not typed again, whose prototype
	   was never made). *)
	let added = ref [] in
	let forget () = List.iter (fun key -> ctx.type_cache <- IntMap.remove key ctx.type_cache) !added in
	let fl_static_init = try
	let new_types = List.filter (fun mt ->
		let inf = Type.t_infos mt in
		let key = path_hash inf.mt_path in
		try
			let _,m_id = IntMap.find key ctx.type_cache in
			if m_id <> inf.mt_module.m_id then raise Not_found;
			false
		with Not_found ->
			ctx.instance_prototypes <- IntMap.remove key ctx.instance_prototypes;
			ctx.static_prototypes#remove key;
			ctx.constructors <- IntMap.remove key ctx.constructors;
			ready mt;
			ctx.type_cache <- IntMap.add key (mt,inf.mt_module.m_id) ctx.type_cache;
			added := key :: !added;
			if ctx.debug.support_debugger then begin
				let file_key = hash (Path.UniqueKey.lazy_path inf.mt_module.m_extra.m_file) in
				if not (IntHashtbl.mem ctx.debug.breakpoints file_key) then begin
					IntHashtbl.add ctx.debug.breakpoints file_key (IntHashtbl.create 0)
				end
			end;
			true
	) types in
	(* 1. Create prototypes and register them. *)
	let fl_instance = DynArray.create () in
	let fl_static = DynArray.create () in
	List.iter (fun mt ->
		match mt with
		| TClassDecl c ->
			let rec loop p f =
				match p with
				| Some (p,_) when PMap.mem f.cf_name p.cl_fields || loop p.cl_super f ->
					Hashtbl.add ctx.overrides (p.cl_path,f.cf_name) true;
					true
				| _ ->
					false
			in
			List.iter (fun f -> if has_class_field_flag f CfOverride then ignore(loop c.cl_super f)) c.cl_ordered_fields;
			create_constructor ctx c;
			DynArray.add fl_instance (create_instance_prototype ctx c);
			DynArray.add fl_static (create_static_prototype ctx mt);
		| TEnumDecl en ->
			DynArray.add fl_static (create_static_prototype ctx mt);
		| TAbstractDecl a ->
			DynArray.add fl_static (create_static_prototype ctx mt);
			(* Create a fake instance prototype for coreType abstracts in case something inspects them (#8778).
			   Also do this for extern abstracts with Any as underlying type - these are native opaque types
			   that use the typedef trick to satisfy @:coreApi checks. *)
			let is_native_opaque = a.a_extern && (match follow a.a_this with TAbstract({a_path=[],"Any"},_) -> true | _ -> false) in
			if Meta.has Meta.CoreType a.a_meta || is_native_opaque then
				DynArray.add fl_instance (create_instance_prototype ctx {null_class with cl_path = a.a_path})
		| _ ->
			()
	) new_types;
	(* 2. Create instance fields. *)
	DynArray.iter (fun (proto,f) -> ignore(f proto)) fl_instance;
	(* 3. Create static fields. *)
	let fl_static_init = DynArray.create () in
	DynArray.iter (fun ((proto,f),delays) ->
		f proto;
		match delays with
		| [] -> ()
		| _ ->
			DynArray.add fl_static_init (proto,delays);
			let non_persistent_delays = ExtList.List.filter_map (fun (persistent,_,_,f) -> if not persistent then Some f else None) delays in
			ctx.static_prototypes#add_init proto non_persistent_delays;
			(* static isolation is for macros only, not for the interpreted program *)
			if ctx.is_macro then begin
				set_isolated_statics proto
					(Array.of_list (ExtList.List.filter_map (fun (persistent,i,_,_) -> if persistent || i < 0 then None else Some i) delays))
					(Array.of_list (ExtList.List.filter_map (fun (persistent,i,_,_) -> if persistent && i >= 0 then Some i else None) delays))
			end
	) fl_static;
	fl_static_init
	with e ->
		forget ();
		raise e
	in
	(* 4. Initialize static fields. *)
	let init () = DynArray.iter (fun (proto,delays) -> List.iter (fun (_,_,first,_) -> first proto) delays) fl_static_init in
	if ctx.is_macro then
		initialize_statics (DynArray.fold_right (fun (proto,_) acc -> proto :: acc) fl_static_init []) init
	else
		init ()

let add_types ctx types ready =
	Timer.time ctx.timer_ctx [(if ctx.is_macro then "macro" else "interp");"add_types"] (add_types ctx types) ready