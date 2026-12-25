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
open Message
open Ast
open Type
open Error
open Globals
open Lookup
open Define
open NativeLibraries

type package_rule =
	| Forbidden
	| Remap of string

type pos = Globals.pos

module Stats = struct
	type t = {
		s_files_parsed : int ref;
		s_modules_typed : int ref;
		s_classes_built : int ref;
		s_methods_typed : int ref;
		s_macros_called : int ref;
	}

	let create () =
		{
			s_files_parsed = ref 0;
			s_modules_typed = ref 0;
			s_classes_built = ref 0;
			s_methods_typed = ref 0;
			s_macros_called = ref 0;
		}
end

class compiler_callbacks = object(self)
	val before_typer_create = ref [];
	val after_init_macros = ref [];
	val mutable after_typing = [];
	val before_save = ref [];
	val after_save = ref [];
	val after_filters = ref [];
	val after_generation = ref [];
	val mutable null_safety_report = [];

	method add_before_typer_create (f : unit -> unit) : unit =
		before_typer_create := f :: !before_typer_create

	method add_after_init_macros (f : unit -> unit) : unit =
		after_init_macros := f :: !after_init_macros

	method add_after_typing (f : module_type list -> unit) : unit =
		after_typing <- f :: after_typing

	method add_before_save (f : unit -> unit) : unit =
		before_save := f :: !before_save

	method add_after_save (f : unit -> unit) : unit =
		after_save := f :: !after_save

	method add_after_filters (f : unit -> unit) : unit =
		after_filters := f :: !after_filters

	method add_after_generation (f : unit -> unit) : unit =
		after_generation := f :: !after_generation

	method add_null_safety_report (f : (string*pos) list -> (WarningList.warning*string*pos) list -> unit) : unit =
		null_safety_report <- f :: null_safety_report

	method run handle_error r =
		match !r with
		| [] ->
			()
		| l ->
			r := [];
			List.iter (fun f -> try f() with Error.Error err -> handle_error err) (List.rev l);
			self#run handle_error r

	method get_before_typer_create = before_typer_create
	method get_after_init_macros = after_init_macros
	method get_after_typing = after_typing
	method get_before_save = before_save
	method get_after_save = after_save
	method get_after_filters = after_filters
	method get_after_generation = after_generation
	method get_null_safety_report = null_safety_report
end

class file_keys = object(self)
	val cache = Hashtbl.create 0

	method get file = TypingLock.protect_leaf @@ fun () ->
		try
			Hashtbl.find cache file
		with Not_found ->
			let key = Path.UniqueKey.create file in
			Hashtbl.add cache file key;
			key

	(* The file of a module defined by a macro. A module path is defined at most
	   once per context, so the name does not depend on the order in which macros
	   define modules, nor on the compilation (cold or through the server). *)
	method generate_virtual mpath =
		let base = match fst mpath with | [] -> "." | pack -> ExtLib.String.join "/" pack in
		Printf.sprintf "%s/%s" base (snd mpath)

end

type compiler_stage =
	| CCreated          (* Context was just created *)
	| CInitialized      (* Context was initialized (from CLI args and such). *)
	| CInitMacrosStart  (* Init macros are about to run. *)
	| CInitMacrosDone   (* Init macros did run - at this point the signature is locked. *)
	| CTypingDone       (* The typer is done - at this point com.types/modules/main is filled. *)
	| CFilteringStart   (* Filtering just started (nothing changed yet). *)
	| CAnalyzerStart    (* Some filters did run, the analyzer is about to run. *)
	| CAnalyzerDone     (* The analyzer just finished. *)
	| CSaveStart        (* The type state is about to be saved. *)
	| CSaveDone         (* The type state has been saved - at this point we can destroy things. *)
	| CDceStart         (* DCE is about to run - everything is still available. *)
	| CDceDone          (* DCE just finished. *)
	| CFilteringDone    (* Filtering just finished. *)
	| CGenerationStart  (* Generation is about to begin. *)
	| CGenerationDone   (* Generation just finished. *)

let s_compiler_stage = function
	| CCreated          -> "CCreated"
	| CInitialized      -> "CInitialized"
	| CInitMacrosStart  -> "CInitMacrosStart"
	| CInitMacrosDone   -> "CInitMacrosDone"
	| CTypingDone       -> "CTypingDone"
	| CFilteringStart   -> "CFilteringStart"
	| CAnalyzerStart    -> "CAnalyzerStart"
	| CAnalyzerDone     -> "CAnalyzerDone"
	| CSaveStart        -> "CSaveStart"
	| CSaveDone         -> "CSaveDone"
	| CDceStart         -> "CDceStart"
	| CDceDone          -> "CDceDone"
	| CFilteringDone    -> "CFilteringDone"
	| CGenerationStart  -> "CGenerationStart"
	| CGenerationDone   -> "CGenerationDone"

type report_mode =
	| RMNone
	| RMDiagnostics of (Path.UniqueKey.t list)
	| RMStatistics

class module_lut = object(self)
	inherit [path,module_def] hashtbl_lookup as super

	val type_lut : (path,path) lookup = new hashtbl_lookup

	method add_module_type (m : module_def) (mt : module_type) =
		let t = t_infos mt in
		try
			let path2 = type_lut#find t.mt_path in
			let p = t.mt_pos in
			if m.m_path <> path2 && String.lowercase_ascii (s_type_path path2) = String.lowercase_ascii (s_type_path m.m_path) then Error.raise_typing_error ("Module " ^ s_type_path path2 ^ " is loaded with a different case than " ^ s_type_path m.m_path) p;
			let m2 = self#find path2 in
			let hex1 = Digest.to_hex m.m_extra.m_sign in
			let hex2 = Digest.to_hex m2.m_extra.m_sign in
			let s = if hex1 = hex2 then hex1 else Printf.sprintf "was %s, is %s" hex2 hex1 in
			Error.raise_typing_error (Printf.sprintf "Type name %s is redefined from module %s (%s)" (s_type_path t.mt_path)  (s_type_path path2) s) p
		with Not_found ->
			type_lut#add t.mt_path m.m_path

	method! add (path : path) (m : module_def) =
		super#add path m;
		List.iter (fun mt -> self#add_module_type m mt) m.m_types

	method! remove (path : path) =
		try
			List.iter (fun mt -> type_lut#remove (t_path mt)) (self#find path).m_types;
			super#remove path;
		with Not_found ->
			()

	method find_by_type (path : path) =
		self#find (type_lut#find path)

	method! clear =
		super#clear;
		type_lut#clear

	method get_type_lut = type_lut
end

class virtual abstract_hxb_lib = object(self)
	method virtual load : unit
	method virtual get_bytes : string -> path -> bytes option
	method virtual close : unit
	method virtual get_file_path : string
	method virtual get_string_pool : string -> string array option
end

type parser_state = {
	mutable was_auto_triggered : bool;
	mutable had_parser_resume : bool;
	mutable display_module_has_macro_defines : bool;
	delayed_syntax_completion : Parser.syntax_completion_on option Atomic.t;
	special_identifier_files : (Path.UniqueKey.t,string) ThreadSafeHashtbl.t;
}

module LocalWrapper = struct
	type t = <
		captured_type : TType.t -> TType.t;
		mk_init : tvar -> tvar -> pos -> texpr;
		mk_ref : tvar -> texpr option -> pos -> texpr;
		mk_ref_access : texpr -> tvar -> texpr
	>

	let null_wrapper = object
		method captured_type =
			(fun t -> t)

		method mk_ref v ve p =
			let ev = Texpr.Builder.make_local v p in
			match ve with
			| None ->
				ev
			| Some e ->
				Texpr.Builder.binop OpAssign ev e ev.etype p

		method mk_ref_access e v =
			e

		method mk_init av v p =
			mk (TVar (av,Some (mk (TLocal v) v.v_type p))) t_dynamic p
	end
end

type part_scope = {
	runtime_args : string list;
	warned_positions : (string * int, string * Globals.pos * warning_option list list) Hashtbl.t;
	has_next : bool;
	mutable messages : Message.t list;
	mutable has_error : bool;
	mutable running_macros : int;
	mutable report_mode : report_mode;
	mutable message_capture : Message.t list ref option;
	compilation_step : int;
	pass_debug_messages : string DynArray.t;
	dump_config : DumpConfig.t;
	parser_state : parser_state;
	file_keys : file_keys;
	stored_typed_exprs : (int, texpr) lookup;
	cached_macros : (path * string,(((string * bool * t) list * t * tclass * Type.tclass_field) * module_def)) lookup;
}

type parse_input_result =
	| NeedsTyping
	| NoCompletionPointFound
	| Completed

type request_scope = {
	stats : Stats.t;
	timer_ctx : Timer.timer_context;
	mutable cancellation_requested : bool;
	io : CompilerIo.t;
	result_handler : result_handler;
}

and result_handler = {
	send_result : Json.t -> unit;
	send_result_raise : 'a . Json.t -> 'a;
	send_error : Json.t list -> unit;
	send_error_raise : 'a . Json.t list -> 'a;
	(** Finalize message output at the end of compilation.
	    Handles error signaling, timer reports, log file writing, etc. *)
	flush_messages : bool -> context -> unit;
	set_com : context -> parse_input_result;
}

and context = {
	request_scope : request_scope;
	part_scope : part_scope;
	mutable stage : compiler_stage;
	sctx : ServerCompilationContext.t;
	cs : CompilationCache.t;
	mutable cache : CompilationCache.context_cache option;
	is_macro_context : bool;
	timer_ctx : Timer.timer_context;
	(* config *)
	mutable parsed_args : ParsedArg.parsed_arg list;
	mutable display : DisplayTypes.DisplayMode.settings;
	mutable debug : bool;
	mutable verbose : bool;
	mutable foptimize : bool;
	mutable doinline : bool;
	mutable platform : platform;
	mutable config : PlatformConfig.platform_config;
	mutable custom_ext : string option;
	empty_class_path : ClassPath.class_path;
	class_paths : ClassPaths.class_paths;
	main : Gctx.context_main;
	mutable package_rules : (string,package_rule) PMap.t;
	(* communication *)
	mutable error : Gctx.error_function;
	mutable error_ext : Error.error -> unit;
	mutable info : ?depth:int -> string -> pos -> unit;
	mutable warning : Gctx.warning_function;
	mutable warning_options : warning_option list list;
	mutable scoped_warning_options : (warning_option * SourceScope.t) list;
	mutable get_messages : unit -> Message.t list;
	mutable filter_messages : (Message.t -> bool) -> unit;
	(* [cwd]: the directory to run the command in, if not the current one *)
	mutable run_command : ?cwd:string -> string -> int;
	mutable run_command_args : string -> string list -> int;
	(* typing setup *)
	mutable load_extern_type : (string * (path -> pos -> Ast.package option)) list; (* allow finding types which are not in sources *)
	callbacks : compiler_callbacks;
	defines : Define.define;
	mutable user_defines : (string, Define.user_define) Hashtbl.t;
	mutable user_metas : (string, Meta.user_meta) Hashtbl.t;
	mutable get_macros : unit -> context option;
	mutable local_wrapper : LocalWrapper.t;
	(* typing state *)
	mutable std : tclass;
	mutable global_metadata : (string list * metadata_entry * (bool * bool * bool)) list;
	mutable file_contents : (Path.UniqueKey.t * string option) list;
	parser_cache : (string,(type_def * pos) list) lookup;
	module_to_file : (path,ClassPaths.resolved_file) lookup;
	overload_cache : ((path * string),(Type.t * tclass_field) list) lookup;
	module_lut : module_lut;
	module_nonexistent_lut : (path,bool) lookup;
	(* output *)
	mutable file : string;
	mutable features : (string,bool) Hashtbl.t;
	mutable modules : Type.module_def list;
	mutable types : Type.module_type list;
	mutable resources : (string,string) Hashtbl.t;
	(* target-specific *)
	mutable flash_version : float;
	mutable neko_lib_paths : string list;
	mutable include_files : (string * string) list;
	mutable native_libs : native_libraries;
	mutable hxb_libs : abstract_hxb_lib list;
	mutable js_gen : (unit -> unit) option;
	(* misc *)
	mutable basic : basic_types;
	memory_marker : float array;
	hxb_reader_stats : HxbReader.hxb_reader_stats;
	mutable hxb_writer_config : HxbWriterConfig.t option;
}

let to_gctx com = {
	Gctx.platform = com.platform;
	defines = com.defines;
	basic = com.basic;
	class_paths = com.class_paths;
	run_command = (fun cmd -> com.run_command cmd);
	run_command_args = com.run_command_args;
	warning = com.warning;
	error = com.error;
	io = com.request_scope.io;
	debug = com.debug;
	file = com.file;
	version = com.sctx.version;
	features = com.features;
	modules = com.modules;
	main = com.main;
	types = com.types;
	resources = (
		let l = List.sort compare (Hashtbl.fold (fun k v acc -> (k,v) :: acc) com.resources []) in
		let h = Hashtbl.create (List.length l) in
		List.iter (fun (k,v) -> Hashtbl.add h k v) l;
		h
	);
	native_libs = (match com.platform with
		| Jvm -> (com.native_libs.java_libs :> NativeLibraries.native_library_base list)
		| Flash -> (com.native_libs.swf_libs  :> NativeLibraries.native_library_base list)
		| _ -> []);
	include_files = com.include_files;
	std = com.std;
	timer_ctx = com.timer_ctx;
	pool = com.sctx.pool;
	is_server = com.sctx.is_server;
}
let enter_stage com stage =
	(* print_endline (Printf.sprintf "Entering stage %s" (s_compiler_stage stage)); *)
	com.stage <- stage

let ignore_error com =
	let b = com.display.dms_error_policy = EPIgnore in
	if b then com.part_scope.has_error <- true;
	b

let module_warning com m w options msg p =
	if com.display.dms_full_typing then begin
		let cm = make_message com.is_macro_context msg p 0 (MKWarning(w, options)) in
		TypingLock.protect_leaf (fun () -> DynArray.add m.m_extra.m_cache_bound_objects (Message cm))
	end;
	com.warning w options msg p

let scoped_warning_mode com w p =
	match com.scoped_warning_options with
	| [] ->
		None
	| scoped ->
		let in_scope = if p.pfile = "?" then (fun _ -> false) else SourceScope.matcher com.class_paths p.pfile in
		Warning.matches_scoped w scoped in_scope

(* Defines *)

module Define = Define

let defined com s =
	Define.defined com.defines s

let raw_defined com v =
	Define.raw_defined com.defines v

let defined_value com v =
	Define.defined_value com.defines v

let defined_value_safe ?default com v =
	match default with
		| Some s -> Define.defined_value_safe ~default:s com.defines v
		| None -> Define.defined_value_safe com.defines v

let define com v =
	Define.define com.defines v

let raw_define com v =
	Define.raw_define com.defines v

let define_value com k v =
	Define.define_value com.defines k v

let convert_define k =
	String.concat "_" (ExtString.String.nsplit k "-")

let is_next com = defined com HaxeNext
let fail_fast com = defined com FailFast

let external_defined ctx k =
	Define.raw_defined ctx.defines (convert_define k)

let external_defined_value ctx k =
	Define.raw_defined_value ctx.defines (convert_define k)

let reserved_flags = [
	"true";"false";"null";"cross";"js";"lua";"neko";"flash";"php";"cpp";"java";"jvm";"python";"hl";"hlc";
	"swc";"macro";"sys";"static";"utf16";"haxe";"haxe_ver"
]

let reserved_flag_namespaces = ["target"]

let convert_and_validate k =
	let converted_flag = convert_define k in
	let raise_reserved description =
		raise (Arg.Bad (description ^ " and cannot be defined from the command line"))
	in
	if List.mem converted_flag reserved_flags then
		raise_reserved (Printf.sprintf "`%s` is a reserved compiler flag" k);
	List.iter (fun ns ->
		if ExtString.String.starts_with converted_flag (ns ^ ".") then
			raise_reserved (Printf.sprintf "`%s` uses the reserved compiler flag namespace `%s.*`" k ns)
	) reserved_flag_namespaces;
	converted_flag

let external_define_value ctx k v =
	raw_define_value ctx.defines (convert_and_validate k) v

let external_define ctx k =
	Define.raw_define ctx.defines (convert_and_validate k)

let external_undefine ctx k =
	Define.raw_undefine ctx.defines (convert_and_validate k)

let defines_for_external ctx =
	PMap.foldi (fun k v acc ->
		let added_underscore = PMap.add k v acc in
		match ExtString.String.nsplit k "_" with
			| [_] -> added_underscore
			| split -> PMap.add (String.concat "-" split) v added_underscore;
	) ctx.defines.values PMap.empty

let short_platform_name = function
	| Cross -> "x"
	| Js -> "js"
	| Lua -> "lua"
	| Neko -> "n"
	| Flash -> "swf"
	| Php -> "php"
	| Cpp -> "cpp"
	| Jvm -> "jvm"
	| Python -> "py"
	| Hl -> "hl"
	| Eval -> "evl"
	| CustomTarget n -> "c_" ^ n

open PlatformConfig

let default_config =
	{
		pf_static = true;
		pf_sys = true;
		pf_capture_policy = CPNone;
		pf_pad_nulls = false;
		pf_add_final_return = false;
		pf_overload = false;
		pf_can_skip_non_nullable_argument = true;
		pf_reserved_type_paths = [];
		pf_supports_function_equality = true;
		pf_uses_utf16 = true;
		pf_this_before_super = true;
		pf_supports_threads = false;
		pf_supports_unicode = true;
		pf_supports_rest_args = false;
		pf_exceptions = {
			ec_native_throws = [];
			ec_native_catches = [];
			ec_wildcard_catch = (["StdTypes"],"Dynamic");
			ec_base_throw = (["StdTypes"],"Dynamic");
			ec_avoid_wrapping = true;
			ec_special_throw = fun _ -> false;
		};
		pf_scoping = {
			vs_scope = BlockScope;
			vs_flags = [];
		};
		pf_supports_atomics = false;
	}

let get_config com =
	let defined f = PMap.mem (Define.get_define_key f) com.defines.values in
	match com.platform with
	| Cross ->
		default_config
	| CustomTarget _ ->
		(* impossible to reach. see update_platform_config *)
		raise Exit
	| Js ->
		let es6 = Gctx.get_es_version com.defines >= 6 in
		{
			default_config with
			pf_static = false;
			pf_sys = false;
			pf_capture_policy = if es6 then CPNone else CPLoopVars;
			pf_reserved_type_paths = [([],"Object");([],"Error")];
			pf_this_before_super = not es6; (* cannot access `this` before `super()` when generating ES6 classes *)
			pf_supports_rest_args = true;
			pf_exceptions = { default_config.pf_exceptions with
				ec_native_throws = [
					["js";"lib"],"Error";
					["haxe"],"Exception";
				];
				ec_avoid_wrapping = false;
			};
			pf_scoping = {
				vs_scope = if es6 then BlockScope else FunctionScope;
				vs_flags =
					(if defined Define.JsUnflatten then ReserveAllTopLevelSymbols else ReserveAllTypesFlat)
					:: if es6 then [NoShadowing; SwitchCasesNoBlocks;] else [VarHoisting; NoCatchVarShadowing];
			};
			pf_supports_atomics = true;
		}
	| Lua ->
		{
			default_config with
			pf_static = false;
			pf_capture_policy = CPLoopVars;
			pf_uses_utf16 = false;
			pf_supports_rest_args = true;
			pf_exceptions = { default_config.pf_exceptions with
				ec_avoid_wrapping = false;
			}
		}
	| Neko ->
		{
			default_config with
			pf_static = false;
			pf_pad_nulls = true;
			pf_uses_utf16 = false;
			pf_supports_threads = true;
			pf_supports_unicode = false;
			pf_scoping = { default_config.pf_scoping with
				vs_flags = [ReserveAllTopLevelSymbols];
			};
			pf_exceptions = { default_config.pf_exceptions with
				ec_avoid_wrapping = false
			}
		}
	| Flash ->
		{
			default_config with
			pf_sys = false;
			pf_capture_policy = CPLoopVars;
			pf_can_skip_non_nullable_argument = false;
			pf_reserved_type_paths = [([],"Object");([],"Error")];
			pf_supports_rest_args = true;
			pf_exceptions = { default_config.pf_exceptions with
				ec_native_throws = [
					["flash";"errors"],"Error";
					["haxe"],"Exception";
				];
				ec_native_catches = [
					["flash";"errors"],"Error";
					["haxe"],"Exception";
				];
				ec_avoid_wrapping = false;
			};
			pf_scoping = {
				vs_scope = FunctionScope;
				vs_flags = [VarHoisting];
			};
		}
	| Php ->
		{
			default_config with
			pf_static = false;
			pf_uses_utf16 = false;
			pf_supports_rest_args = true;
			pf_exceptions = { default_config.pf_exceptions with
				ec_native_throws = [
					["php"],"Throwable";
					["haxe"],"Exception";
				];
				ec_native_catches = [
					["php"],"Throwable";
					["haxe"],"Exception";
				];
				ec_wildcard_catch = (["php"],"Throwable");
				ec_base_throw = (["php"],"Throwable");
			};
			pf_scoping = {
				vs_scope = FunctionScope;
				vs_flags = [VarHoisting]
			}
		}
	| Cpp ->
		{
			default_config with
			pf_capture_policy = CPWrapRef;
			pf_pad_nulls = true;
			pf_add_final_return = true;
			pf_supports_threads = true;
			pf_supports_unicode = (defined Define.Cppia) || not (defined Define.DisableUnicodeStrings);
			pf_exceptions = { default_config.pf_exceptions with
				ec_avoid_wrapping = false
			};
			pf_scoping = { default_config.pf_scoping with
				vs_flags = [NoShadowing];
				vs_scope = FunctionScope;
			};
			pf_supports_atomics = true;
		}
	| Jvm ->
		{
			default_config with
			pf_capture_policy = CPWrapRef;
			pf_pad_nulls = true;
			pf_overload = true;
			pf_supports_threads = true;
			pf_supports_rest_args = true;
			pf_this_before_super = false;
			pf_exceptions = { default_config.pf_exceptions with
				ec_native_throws = [
					["java";"lang"],"RuntimeException";
					["haxe"],"Exception";
				];
				ec_native_catches = [
					["java";"lang"],"Throwable";
					["haxe"],"Exception";
				];
				ec_wildcard_catch = (["java";"lang"],"Throwable");
				ec_base_throw = (["java";"lang"],"RuntimeException");
			};
			pf_supports_atomics = true;
		}
	| Python ->
		{
			default_config with
			pf_static = false;
			pf_capture_policy = CPLoopVars;
			pf_uses_utf16 = false;
			pf_supports_threads = true;
			pf_supports_rest_args = true;
			pf_exceptions = { default_config.pf_exceptions with
				ec_native_throws = [
					["python";"Exceptions"],"BaseException";
				];
				ec_native_catches = [
					["python";"Exceptions"],"BaseException";
				];
				ec_wildcard_catch = ["python";"Exceptions"],"BaseException";
				ec_base_throw = ["python";"Exceptions"],"BaseException";
			};
			pf_scoping = {
				vs_scope = FunctionScope;
				vs_flags = [VarHoisting]
			};
		}
	| Hl ->
		{
			default_config with
			pf_capture_policy = CPWrapRef;
			pf_pad_nulls = true;
			pf_supports_threads = true;
			pf_supports_atomics = true;
			pf_scoping = {
				vs_scope = BlockScope;
				vs_flags = [NoShadowing]
			};
			pf_exceptions = { default_config.pf_exceptions with
				ec_avoid_wrapping = false
			}
		}
	| Eval ->
		{
			default_config with
			pf_static = false;
			pf_pad_nulls = true;
			pf_uses_utf16 = false;
			pf_supports_threads = true;
			pf_capture_policy = CPWrapRef;
			pf_exceptions = { default_config.pf_exceptions with
				ec_avoid_wrapping = false
			};
			pf_supports_atomics = true;
		}

let memory_marker = [|Unix.time()|]

let create sctx request_scope part_scope display_mode =
	let rec com = {
		request_scope;
		part_scope;
		sctx;
		cs = sctx.cs;
		cache = None;
		timer_ctx = request_scope.timer_ctx;
		stage = CCreated;
		parsed_args = [];
		debug = false;
		display = display_mode;
		verbose = false;
		foptimize = true;
		doinline = true;
		features = Hashtbl.create 0;
		platform = Cross;
		config = default_config;
		custom_ext = None;
		run_command = (fun ?cwd cmd -> Process.command ?cwd cmd);
		run_command_args = (fun s args -> com.run_command (Printf.sprintf "%s %s" s (String.concat " " args)));
		empty_class_path = new ClassPath.directory_class_path "" User;
		class_paths = new ClassPaths.class_paths;
		main = {
			main_path = None;
			main_file = None;
			main_expr = None;
		};
		package_rules = PMap.empty;
		file = "";
		types = [];
		callbacks = new compiler_callbacks;
		global_metadata = [];
		modules = [];
		module_lut = new module_lut;
		module_nonexistent_lut = new hashtbl_lookup;
		flash_version = 10.;
		resources = Hashtbl.create 0;
		native_libs = create_native_libs();
		hxb_libs = [];
		neko_lib_paths = [];
		include_files = [];
		js_gen = None;
		load_extern_type = [];
		defines = Define.empty_defines ();
		user_defines = Hashtbl.create 0;
		user_metas = Hashtbl.create 0;
		get_macros = (fun() -> None);
		local_wrapper = LocalWrapper.null_wrapper;
		info = (fun ?depth _ _ -> die "" __LOC__);
		warning = (fun ?depth _ _ _ -> die "" __LOC__);
		warning_options = [List.map (fun w -> {wo_warning = w;wo_mode = WMDisable}) WarningList.disabled_warnings];
		scoped_warning_options = [
			{wo_warning = WDeprecated; wo_mode = WMDisable},SourceScope.Lib None;
			{wo_warning = WDeprecated; wo_mode = WMDisable},SourceScope.Std;
		];
		error = (fun _ _ -> die "" __LOC__);
		error_ext = (fun _ -> die "" __LOC__);
		get_messages = (fun() -> []);
		filter_messages = (fun _ -> ());
		basic = {
			tvoid = mk_mono();
			tany = mk_mono();
			tint = mk_mono();
			tfloat = mk_mono();
			tbool = mk_mono();
			tstring = mk_mono();
			texception = mk_mono();
			tnull = (fun _ -> die "Could use locate abstract Null<T> (was it redefined?)" __LOC__);
			tarray = (fun _ -> die "Could not locate class Array<T> (was it redefined?)" __LOC__);
			titerator = (fun _ -> die "Could not locate typedef Iterator<T> (was it redefined?)" __LOC__);
			tunit = mk_mono();
			tcoro = {
				tcoro = AtomicLazy.from_fun (fun () -> fun _ -> die "Could not locate abstract Coroutine<T> (was it redefined?)" __LOC__);
				continuation = AtomicLazy.from_fun (fun () -> mk_mono());
				suspension_result_class = AtomicLazy.from_fun (fun () -> null_class);
				tasync_iterator = AtomicLazy.from_fun (fun () -> fun _ -> die "Could not locate typedef AsyncIterator<T> (was it redefined?)" __LOC__);
			}
		};
		std = null_class;
		file_contents = [];
		module_to_file = new hashtbl_lookup;
		memory_marker = memory_marker;
		parser_cache = new hashtbl_lookup;
		overload_cache = new hashtbl_lookup;
		is_macro_context = false;
		hxb_reader_stats = HxbReader.create_hxb_reader_stats ();
		hxb_writer_config = None;
	} in
	com

(* Settings overridden for the dynamic extent of a computation, local to the
   domain running it. *)

let error_ext_overrides : (context,Error.error -> unit) DomainLocal.Scoped.t = DomainLocal.Scoped.create ()

(* The error handler in effect for [com] in the current domain. *)
let error_ext com = match DomainLocal.Scoped.find error_ext_overrides com with
	| Some f -> f
	| None -> com.error_ext

(* Handles the errors of [com] with [f] until the returned function is called. *)
let push_error_ext com f = DomainLocal.Scoped.push error_ext_overrides com f

let report_mode_overrides : (part_scope,report_mode) DomainLocal.Scoped.t = DomainLocal.Scoped.create ()

let report_mode com = match DomainLocal.Scoped.find report_mode_overrides com.part_scope with
	| Some m -> m
	| None -> com.part_scope.report_mode

(* Context.setVolatile: the checks of the volatile macros
   expanded in a module (None: always typed again), for the version of the
   module that registered them (its extra). *)
let volatile_checks : (path,(module_def_extra * (unit -> bool) option list)) Hashtbl.t = Hashtbl.create 0
let volatile_checks_mutex = Mutex.create ()

let add_volatile_check m check =
	Mutex.protect volatile_checks_mutex (fun () ->
		let l = match Hashtbl.find_opt volatile_checks m.m_path with
			| Some (extra,l) when extra == m.m_extra -> l
			| _ -> []
		in
		Hashtbl.replace volatile_checks m.m_path (m.m_extra,check :: l)
	)

(* Whether the volatile macros of the module of [extra] must run again: a
   macro without check, or a check that says so (or fails). *)
let volatile_changed path extra =
	let checks = Mutex.protect volatile_checks_mutex (fun () ->
		match Hashtbl.find_opt volatile_checks path with
		| Some (extra',l) when extra' == extra -> l
		| _ -> [None]
	) in
	List.exists (function None -> true | Some f -> (try f () with _ -> true)) checks

let message_capture_overrides : (part_scope,Message.t list ref option) DomainLocal.Scoped.t = DomainLocal.Scoped.create ()

let message_capture com = match DomainLocal.Scoped.find message_capture_overrides com.part_scope with
	| Some c -> c
	| None -> com.part_scope.message_capture

let is_diagnostics com = match report_mode com with
	| RMDiagnostics _ -> true
	| _ -> false

let is_compilation com = com.display.dms_kind = DMNone && not (is_diagnostics com)

(* Whether typing errors (e.g. missing types) may be reported instead of aborting the request:
   in diagnostics, in display requests without full typing and in the macro context of display requests.
   While a macro is running (part_scope.running_macros > 0), callers should not recover from an error,
   e.g. by using Dynamic for a missing type, but let it reach the macro as in a compilation. *)
let display_recovery_enabled com =
	is_diagnostics com || (com.display.dms_error_policy = EPIgnore && (not com.display.dms_full_typing || com.is_macro_context))

let has_error_to_report com =
	com.part_scope.has_error && (is_compilation com || com.part_scope.messages <> [])

let activate_message_capture com buf =
	let restore_capture = DomainLocal.Scoped.push message_capture_overrides com.part_scope (Some buf) in
	let old_hook = DomainLocal.get lazy_force_hook in
	(* forcing a lazy type types another field: its messages are not captured *)
	DomainLocal.set lazy_force_hook (fun f ->
		let restore = DomainLocal.Scoped.push message_capture_overrides com.part_scope None in
		Std.finally restore f ()
	);
	(fun () ->
		restore_capture ();
		DomainLocal.set lazy_force_hook old_hook
	)

let commit_captured_messages com (buf : Message.t list) =
	List.iter (fun cm ->
		match message_capture com with
		| Some parent ->
			parent := cm :: !parent
		| None ->
			if Message.cm_severity cm = MessageSeverity.Error then com.part_scope.has_error <- true;
			com.part_scope.messages <- cm :: com.part_scope.messages
	) (List.rev buf)

let disable_report_mode com =
	DomainLocal.Scoped.push report_mode_overrides com.part_scope RMNone

let log com str =
	if com.verbose then CompilerIo.write_out com.request_scope.io (str ^ "\n")

let clone com is_macro_context =
	{
		(* keeps *)
		request_scope = com.request_scope;
		part_scope = com.part_scope;
		sctx = com.sctx;
		cs = com.cs;
		timer_ctx = com.timer_ctx;
		parsed_args = com.parsed_args;
		debug = com.debug;
		display = com.display;
		verbose = com.verbose;
		foptimize = com.foptimize;
		doinline = com.doinline;
		platform = com.platform;
		config = com.config;
		custom_ext = com.custom_ext;
		run_command = com.run_command;
		run_command_args = com.run_command_args;
		package_rules = com.package_rules;
		file = com.file;
		global_metadata = com.global_metadata;
		flash_version = com.flash_version;
		resources = com.resources;
		native_libs = com.native_libs;
		hxb_libs = com.hxb_libs;
		neko_lib_paths = com.neko_lib_paths;
		include_files = com.include_files;
		js_gen = com.js_gen;
		defines = {
			values = com.defines.values;
			defines_signature = com.defines.defines_signature;
		};
		user_defines = com.user_defines;
		user_metas = com.user_metas;
		get_macros = com.get_macros;
		info = com.info;
		warning = com.warning;
		warning_options = com.warning_options;
		scoped_warning_options = com.scoped_warning_options;
		error = com.error;
		error_ext = com.error_ext;
		get_messages = com.get_messages;
		filter_messages = com.filter_messages;
		memory_marker = com.memory_marker;
		hxb_writer_config = com.hxb_writer_config;
		file_contents = com.file_contents;
		(* reinits *)
		cache = None;
		stage = CCreated;
		features = Hashtbl.create 0;
		empty_class_path = new ClassPath.directory_class_path "" User;
		class_paths = new ClassPaths.class_paths;
		main = {
			main_path = None;
			main_file = None;
			main_expr = None;
		};
		types = [];
		callbacks = new compiler_callbacks;
		modules = [];
		module_lut = new module_lut;
		module_nonexistent_lut = new hashtbl_lookup;
		load_extern_type = []; (* ! *)
		basic = {
			tvoid = mk_mono();
			tany = mk_mono();
			tint = mk_mono();
			tfloat = mk_mono();
			tbool = mk_mono();
			tstring = mk_mono();
			tnull = (fun _ -> die "Could use locate abstract Null<T> (was it redefined?)" __LOC__);
			tarray = (fun _ -> die "Could not locate class Array<T> (was it redefined?)" __LOC__);
			titerator = (fun _ -> die "Could not locate typedef Iterator<T> (was it redefined?)" __LOC__);
			texception = mk_mono();
			tunit = mk_mono();
			tcoro = {
				tcoro = AtomicLazy.from_fun (fun () -> fun _ -> die "Could not locate abstract Coroutine<T> (was it redefined?)" __LOC__);
				continuation = AtomicLazy.from_fun (fun () -> mk_mono());
				suspension_result_class = AtomicLazy.from_fun (fun () -> null_class);
				tasync_iterator = AtomicLazy.from_fun (fun () -> fun _ -> die "Could not locate typedef AsyncIterator<T> (was it redefined?)" __LOC__);
			};
		};
		local_wrapper = LocalWrapper.null_wrapper;
		std = null_class;
		module_to_file = new hashtbl_lookup;
		parser_cache = new hashtbl_lookup;
		overload_cache = new hashtbl_lookup; (* ! *)
		is_macro_context = is_macro_context;
		hxb_reader_stats = HxbReader.create_hxb_reader_stats ();
	}

let file_time file = Vfs.mtime file

(* Writes [content] to [file] unless the file already has exactly this content. *)
let write_file_if_changed file content =
	let same =
		try
			let ch = open_in_bin file in
			Std.finally (fun () -> close_in ch) (fun () ->
				in_channel_length ch = String.length content && really_input_string ch (String.length content) = content
			) ()
		with Sys_error _ | End_of_file -> false
	in
	if not same then begin
		let ch = open_out_bin file in
		Std.finally (fun () -> close_out ch) (fun () -> output_string ch content) ();
		Vfs.invalidate file
	end

let flash_versions = List.map (fun v ->
	let maj = int_of_float v in
	let min = int_of_float (mod_float (v *. 10.) 10.) in
	v, string_of_int maj ^ (if min = 0 then "" else "_" ^ string_of_int min)
) [9.;10.;10.1;10.2;10.3;11.;11.1;11.2;11.3;11.4;11.5;11.6;11.7;11.8;11.9;12.0;13.0;14.0;15.0;16.0;17.0;18.0;19.0;20.0;21.0;22.0;23.0;24.0;25.0;26.0;27.0;28.0;29.0;31.0;32.0]

let update_platform_config com =
	match com.platform with
	| CustomTarget _ ->
		() (* do nothing, configured with macro api *)
	| _ ->
		com.config <- get_config com

let init_platform com =
	let name = platform_name com.platform in
	begin match com.platform with
	| Flash when Path.file_extension com.file = "swc" ->
		define com Define.Swc
	| Jvm ->
		raw_define com "java"
	| Hl ->
		if Path.file_extension com.file = "c" then define com Define.Hlc;
	| _ ->
		()
	end;
	(* Set the source header, unless the user has set one already or the platform sets a custom one *)
	if not (defined com Define.SourceHeader) && (com.platform <> Hl) then
		define_value com Define.SourceHeader ("Generated by Haxe " ^ (s_version_full com.sctx.version));
	let forbid acc p = if p = name || PMap.mem p acc then acc else PMap.add p Forbidden acc in
	com.package_rules <- List.fold_left forbid com.package_rules ("java" :: (List.map platform_name platforms));
	update_platform_config com;
	if com.config.pf_static then begin
		raw_define com "target.static";
		define com Define.Static;
	end;
	if com.config.pf_sys then begin
		raw_define com "target.sys";
		define com Define.Sys
	end else
		com.package_rules <- PMap.add "sys" Forbidden com.package_rules;
	if com.config.pf_uses_utf16 then begin
		raw_define com "target.utf16";
		define com Define.Utf16;
	end;
	if com.config.pf_supports_threads then begin
		raw_define com "target.threaded";
	end;
	if com.config.pf_supports_unicode then begin
		raw_define com "target.unicode";
	end;
	raw_define_value com.defines "target.name" name;
	raw_define com (match com.platform with | CustomTarget _ -> "custom_target" | _ -> name);
	if com.config.pf_supports_atomics then begin
		raw_define com "target.atomics"
	end

let set_platform com pf file =
	if com.platform <> Cross then failwith "Multiple targets";
	com.platform <- pf;
	com.file <- file

let set_custom_target com name path =
	if List.find_opt (fun pf -> (platform_name pf) = name) platforms <> None then
		raise (Arg.Bad (Printf.sprintf "--custom-target cannot use reserved name %s" name));
	if String.length name > max_custom_target_len then
		raise (Arg.Bad (Printf.sprintf "--custom-target name %s exceeds the maximum of %d characters" name max_custom_target_len));
	let name_regexp = Str.regexp "^[a-zA-Z0-9\\_]+$" in
	if Str.string_match name_regexp name 0 then
		set_platform com (CustomTarget name) path
	else
		raise (Arg.Bad (Printf.sprintf "--custom-target name %s may only contain alphanumeric or underscore characters" name))

let add_feature com f =
	TypingLock.protect_leaf (fun () -> Hashtbl.replace com.features f true)

let has_dce com =
	(try defined_value com Define.Dce <> "no" with Not_found -> false)

(*
	TODO: The has_dce check is there because we mark types with @:directlyUsed in the DCE filter,
	which is not run in dce=no and thus we can't know if a type is used directly or not,
	so we just assume that they are.

	If we had dce filter always running (even with dce=no), we would have types marked with @:directlyUsed
	and we wouldn't need to generate unnecessary imports in dce=no, but that's good enough for now.
*)
let is_directly_used com meta =
	not (has_dce com) || Meta.has Meta.DirectlyUsed meta

let rec has_feature com f =
	try
		TypingLock.protect_leaf (fun () -> Hashtbl.find com.features f)
	with Not_found ->
		if com.types = [] then not (has_dce com) else
		match List.rev (ExtString.String.nsplit f ".") with
		| [] -> die "" __LOC__
		| [cl] -> has_feature com (cl ^ ".*")
		| field :: cl :: pack ->
			let r = (try
				let path = List.rev pack, cl in
				(match List.find (fun t -> t_path t = path && not (Meta.has Meta.RealPath (t_infos t).mt_meta)) com.types with
				| t when field = "*" ->
					not (has_dce com) ||
					begin match t with
						| TClassDecl c ->
							has_class_flag c CUsed;
						| TAbstractDecl a ->
							Meta.has Meta.ValueUsed a.a_meta
						| TEnumDecl e ->
							has_enum_flag e EnUsed
						| _ -> Meta.has Meta.Used (t_infos t).mt_meta
					end;
				| TClassDecl c when (has_class_flag c CExtern) && (com.platform <> Js || cl <> "Array" && cl <> "Math") ->
					not (has_dce com) || has_class_field_flag (try PMap.find field c.cl_statics with Not_found -> PMap.find field c.cl_fields) CfUsed
				| TClassDecl c ->
					PMap.exists field c.cl_statics || PMap.exists field c.cl_fields
				| _ ->
					false)
			with Not_found ->
				false
			) in
			TypingLock.protect_leaf (fun () -> Hashtbl.add com.features f r);
			r

let allow_package ctx s =
	try
		if (PMap.find s ctx.package_rules) = Forbidden then ctx.package_rules <- PMap.remove s ctx.package_rules
	with Not_found ->
		()

let platform ctx p = ctx.platform = p

let platform_name_macro com =
	if defined com Define.Macro then "macro"
	else platform_name com.platform

let find_file ctx f =
	(ctx.class_paths#find_file f).file

let mem_size v =
	Objsize.size_with_headers (Objsize.objsize v [] [])

let hash f =
	let h = ref 0 in
	for i = 0 to String.length f - 1 do
		h := !h * 223 + int_of_char (String.unsafe_get f i);
	done;
	if Sys.word_size = 64 then Int32.to_int (Int32.shift_right (Int32.shift_left (Int32.of_int !h) 1) 1) else !h

let add_diagnostics_message ?(depth = 0) ?(diagnostics_kind = MessageKind.DKCompilerMessage) com s p message_kind = TypingLock.protect_leaf @@ fun () ->
	let cm = make_diagnostic com.is_macro_context diagnostics_kind (JString s) p depth message_kind in
	match message_capture com with
	| Some buf ->
		buf := cm :: !buf
	| None ->
		if message_kind_severity message_kind = MessageSeverity.Error then com.part_scope.has_error <- true;
		com.part_scope.messages <- cm :: com.part_scope.messages

(* Number of errors reported so far by the current domain (all compilations), to tell whether a step
   reported an error: e.g. a field whose typing failed is not also reported as
   having an unresolved type (no cascading errors). *)
let reported_errors = DomainLocal.make (fun () -> 0)

let display_error_ext com err =
	DomainLocal.set reported_errors (DomainLocal.get reported_errors + 1);
	if is_diagnostics com then begin
		Error.recurse_error (fun depth err ->
			add_diagnostics_message ~depth com (Error.error_msg err.err_message) err.err_pos MKError;
		) err;
	end else
		error_ext com err

let display_error com ?(sub:macro_error list = []) msg pos =
	display_error_ext com (convert_error {msg; pos; sub})

let adapt_defines_to_macro_context defines =
	let to_remove = "java" :: List.map Globals.platform_name Globals.platforms in
	let to_remove = List.fold_left (fun acc d -> Define.get_define_key d :: acc) to_remove [Define.NoTraces] in
	let to_remove = List.fold_left (fun acc (_, d) -> ("flash" ^ d) :: acc) to_remove flash_versions in
	let macro_defines = {
		values = PMap.foldi (fun k v acc ->
			if List.mem k to_remove then acc else PMap.add k v acc) defines.values PMap.empty;
		defines_signature = None
	} in
	Define.define macro_defines Define.Macro;
	Define.raw_define macro_defines (platform_name Eval);
	macro_defines

let adapt_defines_to_display_context defines =
	let defines = adapt_defines_to_macro_context defines in
	Define.define defines Define.Display;
	defines

let get_entry_point com =
	Option.map (fun path ->
		let m = List.find (fun m -> m.m_path = path) com.modules in
		let c =
			match m.m_statics with
			| Some c when (PMap.mem "main" c.cl_statics) -> c
			| _ -> Option.get (ExtList.List.find_map (fun t -> match t with TClassDecl c when c.cl_path = path -> Some c | _ -> None) m.m_types)
		in
		let e = Option.get com.main.main_expr in (* must be present at this point *)
		(snd path, c, e)
	) com.main.main_path

let expand_coro_type basic args ret =
	let args = ("_hx_continuation",false,AtomicLazy.force basic.tcoro.continuation) :: args in
	let ret = if ExtType.is_void (follow ret) then basic.tunit else ret in
	let c = AtomicLazy.force basic.tcoro.suspension_result_class in
	(args,TInst(c,[ret]))

let make_unforced_lazy t_proc f where =
	let r = ref (lazy_available t_dynamic) in
	r := lazy_wait (fun() ->
		try
			r := lazy_processing t_proc;
			let t = f () in
			r := lazy_available t;
			t
		with
			| Error.Error e ->
				raise (Error.Fatal_error e)
	);
	r

let check_cancellation com =
	if com.request_scope.cancellation_requested then raise Cancelled
