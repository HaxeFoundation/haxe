open Globals
open Common
open CompilationCache
open Type
open TypeloadCacheHook

exception Dirty of module_skip_reason
exception ServerError of string

let parse_string com file p s =
	match TypeloadParse.parse_file_from_string com file p s with
	| ParseSuccess(data,pdi) -> Parser.ParseSuccess(data,{pdi with pd_digest = Some (Digest.string s)})
	| result -> result

(* Files are parsed in parallel ([TypeloadParse.preparse]): the caches are
   read and written under the leaf lock, the parsing itself runs outside. *)
let parse_file sctx com (rfile : ClassPaths.resolved_file) p =
	let cc = TypingLock.protect_leaf (fun () -> CommonCache.get_cache com) in
	let file = rfile.file in
	let ffile = Path.get_full_path rfile.file
	and fkey = com.part_scope.file_keys#get file in
	let is_display_file = DisplayPosition.display_position#is_in_file (com.part_scope.file_keys#get ffile) in
	match is_display_file, sctx.ServerCompilationContext.current_stdin with
	| true, Some stdin when (com.file_contents <> [] || Common.defined com Define.DisplayStdin) ->
		parse_string com file p stdin
	| _ ->
		let ftime = file_time ffile in
		let parsed_file = ref file in
		let data = Std.finally (Timer.start_timer com.timer_ctx ["server";"parser cache"]) (fun () ->
			let cached = TypingLock.protect_leaf (fun () ->
				try
					let cfile = cc#find_file fkey in
					if cfile.c_time <> ftime then raise Not_found;
					if is_display_file && (com.display.dms_kind = DMSignature || (com.display.dms_per_file && not cfile.c_pdi.pd_was_display_file)) then begin
						(* Parsed again under the file name of the cached declarations, which the compilations reuse. *)
						(match cfile.c_decls with (_,pdecl) :: _ -> parsed_file := pdecl.pfile | [] -> ());
						raise Not_found
					end;
					Some (Parser.ParseSuccess((cfile.c_package,cfile.c_decls),cfile.c_pdi))
				with Not_found ->
					None
			) in
			match cached with
			| Some r -> r
			| None ->
				let parse_result = parse_string com !parsed_file p (TypeloadParse.read_file com rfile p) in
				let info,is_unusual = match parse_result with
					| ParseError(_,_,_) -> "not cached, has parse error",true
					| ParseSuccess(data,pdi) ->
						if is_display_file then begin
							if pdi.pd_errors <> [] then
								"not cached, is display file with parse errors",true
							else if com.display.dms_per_file then begin
								TypingLock.protect_leaf (fun () -> cc#cache_file fkey rfile ftime data pdi);
								"cached, is intact display file",true
							end else
								"not cached, is display file",true
						end else begin try
							(* We assume that when not in display mode it's okay to cache stuff that has #if display
							checks. The reasoning is that non-display mode has more information than display mode. *)
							if com.display.dms_full_typing then raise Not_found;
							let ident = ThreadSafeHashtbl.find com.part_scope.parser_state.special_identifier_files fkey in
							Printf.sprintf "not cached, using \"%s\" define" ident,true
						with Not_found ->
							TypingLock.protect_leaf (fun () ->
								cc#cache_file fkey (ClassPaths.create_resolved_file ffile rfile.class_path) ftime data pdi
							);
							"cached",false
						end
				in
				if is_unusual then ServerMessage.parsed com "" (ffile,info);
				parse_result
		) () in
		data

open ServerCompilationContext

let stat dir =
	(Unix.stat (Path.remove_trailing_slash dir)).Unix.st_mtime

let absolute_class_paths (com : Common.context) =
	List.map (fun cp -> cp#absolute_path) com.class_paths#as_list

(* The empty class path is the working directory, which usually holds much more
   than modules: its directories are watched by package, see [package_directory_changed]. *)
let watched_class_paths (com : Common.context) =
	List.filter_map (fun cp -> if cp#path = "" then None else Some cp#absolute_path) com.class_paths#as_list

(* Gets a list of changed directories for the current compilation. *)
let get_changed_directories sctx com =
	let cs = sctx.cs in
	let sign = Define.get_signature com.defines in
	let dirs = try
		(* First, check if we already have determined changed directories for current compilation. *)
		Hashtbl.find sctx.changed_directories sign
	with Not_found ->
		let dirs = try
			(* Next, get all directories from the cache and filter the ones that haven't changed. *)
			let all_dirs = cs#find_directories sign in
			let sub_dirs dir =
				List.map Path.add_trailing_slash (Path.find_directories (platform_name com.platform) false [dir.c_path])
			in
			let rec add_new acc dir =
				if not (cs#has_directory sign dir) then begin try
					let time = stat dir in
					ServerMessage.added_directory com "" dir;
					let cdir = CompilationCache.create_directory dir time in
					cs#add_directory sign cdir;
					List.fold_left add_new (cdir :: acc) (sub_dirs cdir)
				with Unix.Unix_error _ ->
					acc
				end else
					acc
			in
			let dirs = List.fold_left (fun acc dir ->
				try
					let time' = stat dir.c_path in
					if dir.c_mtime < time' then begin
						dir.c_mtime <- time';
						let acc = List.fold_left add_new acc (sub_dirs dir) in
						(CompilationCache.create_directory dir.c_path time') :: acc
					end else
						acc
				with Unix.Unix_error _ ->
					cs#remove_directory sign dir.c_path;
					ServerMessage.removed_directory com "" dir.c_path;
					acc
			) [] all_dirs in
			(* A class path directory created since is added like a new subdirectory. *)
			let dirs = List.fold_left add_new dirs (watched_class_paths com) in
			ServerMessage.changed_directories com "" dirs;
			dirs
		with Not_found ->
			(* There were no directories in the cache, so this must be a new context. Let's add
				an empty list to make sure no crazy recursion happens. *)
			cs#add_directories sign [];
			(* Register the delay that is going to populate the cache dirs. *)
			sctx.delays <- (fun () ->
				let dirs = ref [] in
				let add_dir path =
					try
						let time = stat path in
						dirs := CompilationCache.create_directory path time :: !dirs
					with Unix.Unix_error _ ->
						()
				in
				let class_path_strings = watched_class_paths com in
				List.iter add_dir class_path_strings;
				List.iter add_dir (List.map Path.add_trailing_slash (Path.find_directories (platform_name com.platform) true class_path_strings));
				ServerMessage.found_directories com "" !dirs;
				cs#add_directories sign !dirs
			) :: sctx.delays;
			(* Returning [] should be fine here because it's a new context, so we won't do any
				shadowing checks anyway. *)
			[]
		in
		Hashtbl.add sctx.changed_directories sign dirs;
		dirs
	in
	dirs

let get_changed_directories sctx com =
	Timer.time com.Common.timer_ctx ["server";"module cache";"changed dirs"] (get_changed_directories sctx) com

(* A directory of the working directory is watched from the first time a module
   of its package is checked, and counts as changed then. *)
let package_directory_changed sctx com dir =
	let sign = Define.get_signature com.defines in
	try
		Hashtbl.find sctx.package_directories (sign,dir)
	with Not_found ->
		let cs = sctx.cs in
		let changed = try
			let time = stat dir in
			let changed = try
				cs#find_package_directory sign dir < time
			with Not_found ->
				ServerMessage.added_directory com "" dir;
				true
			in
			cs#add_package_directory sign dir time;
			changed
		with Unix.Unix_error _ ->
			cs#remove_package_directory sign dir;
			false
		in
		Hashtbl.add sctx.package_directories (sign,dir) changed;
		changed

(* The file a lookup of module [path] finds, "" if none (query graph). *)
(* Phase 6: a body that the previous compilation typed, of a module typed
   again, is kept when its computation is still valid. *)
let () = DepRecord.reuse_body := (fun c cf ->
	match !NodeGraph.current with
	| Some (sign,v,memo) when c.cl_module.m_extra.m_sign = sign && not (TFingerprint.has_inline_body c cf) ->
		(* the positions of the expression are still right: in the field, which
		   did not move, or in a file that did not change *)
		let positions_kept e old_pos =
			let file = old_pos.pfile and pmin = old_pos.pmin and pmax = old_pos.pmax in
			cf.cf_pos.pfile = file && cf.cf_pos.pmin = pmin && cf.cf_pos.pmax = pmax &&
			let same = Hashtbl.create 4 in
			let rec loop e =
				let p = e.epos in
				let f = p.pfile in
				if f = file then begin
					if p.pmin < pmin || p.pmax > pmax then raise Exit
				end else if not (Hashtbl.mem same f) then begin
					match Hashtbl.find_opt NodeGraph.lexer_files f, (try Some (ThreadSafeHashtbl.find Lexer.all_files f) with Not_found -> None) with
					| Some lf, Some lf' when lf == lf' -> Hashtbl.add same f ()
					| _ -> if f <> null_pos.pfile then raise Exit
				end;
				Type.iter loop e
			in
			try loop e; true with Exit -> false
		in
		begin match Graft.old_body c cf with
		| Some (e,old_pos,_) when not (positions_kept e old_pos) -> ignore e; None
		| None -> None
		| Some (e,_,unoptimized) ->
			let key = DepRecord.field_key c cf ^ "\tbody" in
			match Hashtbl.find_opt v.NodeGraph.v_graph.NodeGraph.nodes key with
			| None -> None
			| Some n ->
				match Mutex.protect NodeGraph.reuse_mutex (fun () -> NodeGraph.reusable v memo n) with
				| None -> None
				| Some paths ->
					cf.cf_expr <- Some e;
					(* the typed body, which inlining reads (an inline call of a
					   method that is not inline keeps it at the first inlining) *)
					if unoptimized <> None then cf.cf_expr_unoptimized <- unoptimized;
					add_class_field_flag cf CfPostProcessed;
					Mutex.protect DepRecord.mutex (fun () -> DepRecord.reused := key :: !DepRecord.reused);
					Some paths
		end
	| _ ->
		None
)

let resolve_for_graph com path =
	try Path.get_full_path (TypeloadParse.resolve_module_file com path (ref (fst path)) null_pos).ClassPaths.file
	with _ -> ""

(* The common context of the macros of [com]: the one of the compilation, or
   one made for the checks of the server, before the macros run. *)
let macro_coms : (Common.context * Common.context option) list ref = ref []
let macro_com com =
	match com.get_macros () with
	| Some mcom -> Some mcom
	| None ->
		match List.assq_opt com !macro_coms with
		| Some m -> m
		| None ->
			let m = try Some (MacroContext.create_macro_com com) with _ -> None in
			macro_coms := [com,m];
			m

(* The modules of the macro context checked through its graph in the current
   compilation (its step): see [check_module]. *)
let macro_checks = ref (-1,Hashtbl.create 0)
let macro_checks_depth = ref 0

(* Checks if module [m] can be reused from the cache and returns None in that case. Otherwise, returns
   [Some m'] where [m'] is the module responsible for [m] not being reusable. *)
let check_module sctx com m_path m_extra p =
	let cc = CommonCache.get_cache com in
	let content_changed m_path file =
		let fkey = com.part_scope.file_keys#get file in
		try
			let cfile = cc#find_file fkey in
			(* We must use the module path here because the file path is absolute and would cause
				positions in the parsed declarations to differ. *)
			let _,decls,_,_ = TypeloadParse.parse_module com m_path p in
			cfile.c_decls <> decls
		with Not_found ->
			true
	in
	(* A file written again with the same content is not a change. Contents sent with the request
	   take precedence over the file, so they are never compared. *)
	let unchanged_content m_path m_extra file time =
		match m_extra.m_digest with
		| Some digest when not (List.mem_assoc (Path.UniqueKey.lazy_key m_extra.m_file) com.file_contents)
			&& (try Digest.file file = digest with Sys_error _ -> false) ->
			ServerMessage.unchanged_content com "" file;
			m_extra.m_time <- time;
			true
		| _ ->
			false
	in
	(* Only the directory of the package of the module in a class path can hold a file shadowing it. *)
	let check_module_shadowing com m_path m_extra =
		let own_file = Path.UniqueKey.lazy_key m_extra.m_file in
		let changed = get_changed_directories sctx com in
		let pack_dir = String.concat "" (List.map (fun s -> s ^ "/") (fst m_path)) in
		com.class_paths#iter (fun cp ->
			let dir = cp#absolute_path ^ pack_dir in
			let changed = if cp#path = "" then package_directory_changed sctx com dir else List.exists (fun cdir -> cdir.c_path = dir) changed in
			let file = dir ^ (snd m_path) ^ ".hx" in
			if changed && Sys.file_exists file then begin
				let time = file_time file in
				(* The file of the module does not shadow it, unless its content changed. *)
				if time > m_extra.m_time && not (com.part_scope.file_keys#get file = own_file && unchanged_content m_path m_extra file time) then begin
					ServerMessage.module_path_changed com "" (m_path,m_extra,time,file);
					raise (Dirty (Shadowed file))
				end
			end
		)
	in
	let has_policy m_extra policy = List.mem policy m_extra.m_check_policy || match policy with
		| NoFileSystemCheck when !ServerConfig.do_not_check_modules && com.display.dms_kind <> DMNone -> true
		| _ -> false
	in
	(* With the watched file system view, or when the module can come from other
	   class paths, its path is resolved again: it must still give the file of
	   the module. *)
	let check_module_resolution com m_path m_extra =
		match m_path with
		| _,name when String.length name > 0 && name.[0] = '_' ->
			()
		| _ ->
			try
				let rfile = TypeloadParse.resolve_module_file com m_path (ref []) p in
				let file = rfile.ClassPaths.file in
				let time = file_time file in
				if com.part_scope.file_keys#get file <> Path.UniqueKey.lazy_key m_extra.m_file
					|| (has_policy m_extra NoFileSystemCheck && time > m_extra.m_time && not (unchanged_content m_path m_extra file time)) then begin
					ServerMessage.module_path_changed com "" (m_path,m_extra,time,file);
					raise (Dirty (Shadowed file))
				end
			with Not_found ->
				()
	in
	let check_module_shadowing com m_path m_extra =
		if !Vfs.mode = Vfs.Watched || Hashtbl.mem sctx.several_class_paths (Define.get_signature com.defines) then
			check_module_resolution com m_path m_extra
		else
			check_module_shadowing com m_path m_extra
	in
	let start_mark = sctx.compilation_step in
	let unknown_state_modules = ref [] in
	(* the query graph of this context, for the modules it traces *)
	let own_sign = CommonCache.get_cache_sign com in
	let graph = if NodeGraph.disabled || !NodeGraph.modules_only then None else NodeGraph.find_opt own_sign in
	if graph <> None then NodeGraph.graph_used := true;
	let module_valid = ref (fun _ -> true) in
	let macro_module_valid = ref (fun _ _ -> true) in
	let current_decls com f =
		if file_time f.NodeGraph.f_path = f.f_time then
			f.f_decls
		else
			(* changed: parsed again, the parse is cached for typing; a syntax
			   error is the error of the compilation, as when typing reads the
			   file, before anything is typed (the modules typed before it would be
			   typed again by the next compilation) *)
			try
				let rfile,_,_,parsed,_,_ = TypeloadParse.parse_module' com f.f_module p in
				Some (NodeGraph.decl_table rfile.ClassPaths.file parsed)
			with
			| Parser.Error _ as e when com.display.dms_kind = DMNone -> raise e
			| _ -> None
	in
	(* Module [path] of the macro context [msign], checked through its graph:
	   its file did not change, nor what its computations read. A module found
	   valid while another one is being checked (a cycle) is not remembered. *)
	let rec macro_graph_module_valid vm msign path =
		if fst !macro_checks <> start_mark then macro_checks := (start_mark,Hashtbl.create 0);
		let memo = snd !macro_checks in
		match Hashtbl.find_opt memo (msign,path) with
		| Some b -> b
		| None ->
			Hashtbl.replace memo (msign,path) true;
			incr macro_checks_depth;
			let b = Std.finally (fun () -> decr macro_checks_depth) (fun () ->
				try
					let m_extra = (com.cs#get_context msign)#find_module_extra path in
					let file = Path.UniqueKey.lazy_path m_extra.m_file in
					(* the module typed from the file: [path], or the module of the
					   generic class of a @:generic instance *)
					let traced = match Hashtbl.find_opt vm.NodeGraph.v_graph.NodeGraph.files (Path.get_full_path file) with
						| Some f when m_extra.m_kind = MMacro && NodeGraph.is_traced vm.v_graph f.NodeGraph.f_module -> Some f.f_module
						| _ -> None
					in
					match traced with
					| Some mpath -> file_time file = m_extra.m_time && NodeGraph.module_valid vm mpath
					| None when m_extra.m_kind = MFake ->
						(* a @:generic instance: made from the modules it depends on *)
						PMap.fold (fun mdep ok -> ok && (mdep.md_sign <> msign || macro_graph_module_valid vm msign mdep.md_path)) m_extra.m_deps true
					| None -> !macro_module_valid msign path
				with Not_found ->
					false
			) () in
			if b && !macro_checks_depth > 0 then Hashtbl.remove memo (msign,path) else Hashtbl.replace memo (msign,path) b;
			b
	in
	(* The graph of the macro context, for what the expansions executed: it is
	   not typed again to check it, so nothing is assumed; a module of the
	   macro context is valid when its file did not change and its
	   computations are valid. *)
	let make_macro_validation () = match (if graph = None || com.is_macro_context then None else macro_com com) with
		| Some mcom ->
			let msign = CommonCache.get_cache_sign mcom in
			Option.map (fun gm ->
				NodeGraph.begin_validation gm start_mark (fun () -> get_changed_directories sctx mcom <> []) (fun () -> absolute_class_paths mcom);
				let rec vm = {
					NodeGraph.v_graph = gm;
					v_decls = current_decls mcom;
					v_resolve = resolve_for_graph mcom;
					v_module_valid = (fun path -> macro_graph_module_valid vm msign path);
					v_macro_module_valid = (fun sign path -> !macro_module_valid sign path);
					v_macro = (fun _ -> None);
					v_untracked = true;
					v_owner_valid = (fun path ->
						try (match ((com.cs#get_context msign)#find_module_extra path).m_cache_state with MSBad _ -> false | _ -> true)
						with Not_found -> false);
					v_provisional = [];
					v_failed = None;
					v_assume = false;
				} in
				NodeGraph.macro_validation := Some (msign,vm);
				msign,vm
			) (NodeGraph.find_opt msign)
		| _ ->
			None
	in
	(* made when an edge of an expansion is checked: the common context of
	   the macros is not made for a compilation without them *)
	let macro_validation = ref None in
	let macro_validation sign =
		let mv = match !macro_validation with
			| Some mv -> mv
			| None -> let mv = make_macro_validation () in macro_validation := Some mv; mv
		in
		match mv with Some (s,vm) when s = sign -> Some vm | _ -> None
	in
	let validation = Option.map (fun g ->
		NodeGraph.begin_validation g start_mark (fun () -> get_changed_directories sctx com <> []) (fun () -> absolute_class_paths com);
		{
			NodeGraph.v_graph = g;
			v_decls = current_decls com;
			v_resolve = resolve_for_graph com;
			v_module_valid = (fun path -> !module_valid path);
			v_macro_module_valid = (fun sign path -> !macro_module_valid sign path);
			v_macro = macro_validation;
			v_untracked = false;
			v_owner_valid = (fun _ -> true);
			v_provisional = [];
			v_failed = None;
			v_assume = !NodeGraph.attempts < 3 && com.display.dms_kind = DMNone;
		}
	) graph in
	(* for the bodies kept while typing: a module is valid when this
	   compilation found it valid, without checking it again from there *)
	Option.may (fun v ->
		let checked sign path =
			try
				let m_extra = (com.cs#get_context sign)#find_module_extra path in
				m_extra.m_checked = start_mark && m_extra.m_cache_state = MSGood
			with Not_found ->
				false
		in
		NodeGraph.macro_module_checked := checked;
		NodeGraph.current := Some (own_sign,{ v with NodeGraph.v_module_valid = checked own_sign; v_macro_module_valid = checked },Hashtbl.create 0)
	) validation;
	let rec check m_path m_extra =
		let check_module_path () =
			match m_extra.m_kind with
			| MFake | MImport -> () (* don't get classpath *)
			| MExtern ->
				(* if we have a file then this will override our extern type *)
				check_module_shadowing com m_path m_extra;
				let rec loop = function
					| [] ->
						if sctx.verbose then print_endline ("No library file was found for " ^ s_type_path m_path); (* TODO *)
						raise (Dirty LibraryChanged)
					| (file,load) :: l ->
						match load m_path p with
						| None ->
							loop l
						| Some _ ->
							if com.part_scope.file_keys#get file <> (Path.UniqueKey.lazy_key m_extra.m_file) then begin
								if sctx.verbose then print_endline ("Library file was changed for " ^ s_type_path m_path); (* TODO *)
								raise (Dirty LibraryChanged)
							end
				in
				loop com.load_extern_type
			| MCode ->
				check_module_shadowing com m_path m_extra
			| MMacro when com.is_macro_context ->
				check_module_shadowing com m_path m_extra
			| MMacro ->
				begin match com.get_macros() with
					| None ->
						()
					| Some mcom ->
						check_module_shadowing mcom m_path m_extra
				end
		in
		let has_policy = has_policy m_extra in
		let check_file () =
			let file = Path.UniqueKey.lazy_path m_extra.m_file in
			let time = file_time file in
			if time <> m_extra.m_time && not (unchanged_content m_path m_extra file time) then begin
				if has_policy CheckFileContentModification && not (content_changed m_path file) then begin
					ServerMessage.unchanged_content com "" file;
				end else begin
					ServerMessage.not_cached com "" m_path;
					if m_extra.m_kind = MFake then (com.cs#get_context m_extra.m_sign)#remove_fake_module (Path.UniqueKey.lazy_key m_extra.m_file);
					raise (Dirty (FileChanged file))
				end
			end
		in
		let find_module_extra sign mpath =
			(com.cs#get_context sign)#find_module_extra mpath
		in
		let check_dependencies () =
			(* A module traced by the graph is valid when what it read did not
			   change: its dependencies on the code of its context are covered. *)
			let traced = match validation with
				| Some v when m_extra.m_sign = own_sign && m_extra.m_kind = MCode && NodeGraph.is_traced v.v_graph m_path ->
					v.v_failed <- None;
					if not (Timer.time com.timer_ctx ["server";"module cache";"graph"] (NodeGraph.module_valid v) m_path) then
						raise (Dirty (ReadChanged (Option.default "?" v.v_failed)));
					true
				| _ ->
					false
			in
			PMap.iter (fun _ mdep ->
				let sign = mdep.md_sign in
				let mpath = mdep.md_path in
				let m2_extra = try
					find_module_extra sign mpath
				with Not_found ->
					raise (Dirty (DependencyNotCached mpath))
				in
				if traced && sign = own_sign && m2_extra.m_kind = MCode && mdep.md_origin <> MDepFromMacroMeta then
					()
				(* the macros that ran: what they executed is in the graph *)
				else if traced && sign <> own_sign && m2_extra.m_kind = MMacro then
					()
				else match check mpath m2_extra with
				| None -> ()
				| Some reason -> raise (Dirty (DependencyDirty(mpath,reason)))
			) m_extra.m_deps
		in
		let check () =
			try
				check_module_path();
				if List.mem VolatileMacro m_extra.m_check_policy && Common.volatile_changed m_path m_extra then raise (Dirty (ReadChanged "volatile macro"));
				if not (has_policy NoFileSystemCheck) || Path.file_extension (Path.UniqueKey.lazy_path m_extra.m_file) <> "hx" then check_file();
				check_dependencies();
				None
			with
			| Dirty reason ->
				Some reason
		in
		(* If the module mark matches our compilation mark, we are done *)
		if m_extra.m_checked = start_mark then begin match m_extra.m_cache_state with
			| MSGood | MSUnknown ->
				None
			| MSBad reason ->
				Some reason
		end else begin
			(* Otherwise, set to current compilation mark for recursion *)
			m_extra.m_checked <- start_mark;
			let dirty = match m_extra.m_cache_state with
				| MSBad reason ->
					(* If we are already dirty, stick to it. *)
					Some reason
				| MSUnknown	->
					(* This should not happen because any MSUnknown module is supposed to have the current m_checked. *)
					die "" __LOC__
				| MSGood ->
					(* Otherwise, run the checks *)
					m_extra.m_cache_state <- MSUnknown;
					begin try check () with e ->
						m_extra.m_cache_state <- MSGood;
						m_extra.m_checked <- start_mark - 1;
						raise e
					end
			in
			(* Update the module now. It will use this dirty status for the remainder of this compilation. *)
			begin match dirty with
			| Some reason ->
				(* Update the state if we're dirty. *)
				m_extra.m_cache_state <- MSBad reason;
			| None ->
				(* We cannot update if we're clean because at this point it might just be an assumption.
				   Instead We add the module to a list which is updated at the end of handling this subgraph. *)
				unknown_state_modules := m_extra :: !unknown_state_modules;
			end;
			dirty
		end
	in
	module_valid := (fun path ->
		try check path ((com.cs#get_context own_sign)#find_module_extra path) = None with Not_found -> false
	);
	macro_module_valid := (fun sign path ->
		try check path ((com.cs#get_context sign)#find_module_extra path) = None with Not_found -> false
	);
	let assumptions = Option.map (fun v -> v.NodeGraph.v_graph.assumptions) validation in
	let reset_unknown () =
		List.iter (fun m_extra -> match m_extra.m_cache_state with
			| MSUnknown ->
				m_extra.m_checked <- start_mark - 1;
				m_extra.m_cache_state <- MSGood;
			| MSGood | MSBad _ ->
				()
		) !unknown_state_modules;
		Option.may (fun v ->
			NodeGraph.forget_provisional v;
			(* the assumptions made for modules that are typed again anyway *)
			Option.may (fun l -> v.NodeGraph.v_graph.assumptions <- l) assumptions
		) validation
	in
	(* A check interrupted by an exception (a syntax error met when comparing the content of a file)
	   leaves the modules it visited to be checked again. *)
	let state = try check m_path m_extra with e -> reset_unknown (); raise e in
	if state = None then Option.may (fun v -> v.NodeGraph.v_provisional <- []) validation;
	begin match state with
	| None ->
		(* If the entire subgraph is clean, we can set all modules to good state *)
		List.iter (fun m_extra -> m_extra.m_cache_state <- MSGood) !unknown_state_modules;
	| Some _ ->
		(* Otherwise, unknown state module may or may not be dirty. We didn't check everything eagerly, so we have
		   to make sure that the module is checked again if it appears in a different check. This is achieved by
		   setting m_checked to a lower value and assuming Good state again. *)
		reset_unknown ()
	end;
	state

let handle_cache_bound_objects com cbol =
	DynArray.iter (function
		| Resource(name,data) ->
			Hashtbl.replace com.resources name data
		| IncludeFile(file,position) ->
			com.include_files <- (file,position) :: com.include_files
		| Message(cm) ->
			CompilerMessage.replay_message com cm
	) cbol

(* Adds module [m] and all its dependencies (recursively) from the cache to the current compilation
   context. *)
let rec add_modules sctx com delay (m : module_def) (p : pos) =
	let own_sign = CommonCache.get_cache_sign com in
	let rec add_modules tabs m0 m =
		if m.m_extra.m_cache_state <> MSGood then begin
			(match m.m_extra.m_cache_state with
				| MSBad reason when com.display.dms_full_typing ->
					failwith (Printf.sprintf "Unexpected bad module %s (%s)" (s_type_path m.m_path) (Printer.s_module_skip_reason reason))
				| MSBad reason ->
					com.warning WIgnoredBadModule com.warning_options (Printf.sprintf "Ignored bad module %s (%s)" (s_type_path m.m_path) (Printer.s_module_skip_reason reason)) p
				| _ -> ()
			);
			com.module_lut#remove m.m_path
		end else if m.m_extra.m_added < com.part_scope.compilation_step then begin
			m.m_extra.m_added <- com.part_scope.compilation_step;
			(match m0.m_extra.m_kind, m.m_extra.m_kind with
			| MCode, MMacro | MMacro, MCode ->
				(* this was just a dependency to check : do not add to the context *)
				handle_cache_bound_objects com m.m_extra.m_cache_bound_objects;
			| _ ->
				ServerMessage.reusing com tabs m;
				List.iter (fun t ->
					(t_infos t).mt_restore()
				) m.m_types;
				com.module_lut#add m.m_path m;
				handle_cache_bound_objects com m.m_extra.m_cache_bound_objects;
				PMap.iter (fun _ mdep ->
					let mpath = mdep.md_path in
					if mdep.md_sign = own_sign then begin
						let m2 = try
							Some (com.module_lut#find mpath)
						with Not_found ->
							match type_module sctx com delay mpath p with
							| GoodModule m ->
								Some m
							| NoModule ->
								failwith (Printf.sprintf "Unexpectedly could not find module %s as a dependency of %s" (s_type_path mpath) (s_type_path m0.m_path))
							| BadModule _ ->
								(* a module can be valid although a module it depends on is not,
								   when what it read from it did not change: that one is typed
								   again after it *)
								TypeloadCacheHook.dirty_dependencies := (com,mpath) :: !TypeloadCacheHook.dirty_dependencies;
								None
						in
						Option.may (fun m2 -> add_modules (tabs ^ "  ") m0 m2) m2
					end
				) m.m_extra.m_deps
			)
		end
	in
	add_modules "" m m

(* Looks up the module referred to by [mpath] in the cache. If it exists, a check is made to
   determine if it's still valid. If this function returns None, the module is re-typed. *)
and type_module sctx com delay mpath p =
	let t = Timer.start_timer com.timer_ctx ["server";"module cache"] in
	let cc = CommonCache.get_cache com in
	let skip m_path reason =
		ServerMessage.skipping_dep com "" (m_path,(fun () -> Printer.s_module_skip_reason reason));
		BadModule reason
	in
	let add_modules m =
		Timer.time com.timer_ctx ["server";"module cache";"add modules"] (add_modules sctx com delay m) p;
		GoodModule m
	in
	let check_module sctx m_path m_extra p =
		Timer.time com.timer_ctx ["server";"module cache";"check"] (check_module sctx com mpath m_extra) p
	in
	let find_module_in_cache cc m_path p =
		try
			let m = cc#find_module m_path in
			begin match m.m_extra.m_cache_state with
				| MSBad reason -> BadModule reason
				| _ -> GoodModule m
			end;
		with Not_found -> NoModule
	in
	(* Should not raise anything! *)
	let m = match find_module_in_cache cc mpath p with
		| GoodModule m ->
			(* "Good" here is an assumption, it only means that the module wasn't explicitly invalidated
			   in the cache. The true cache state will be known after check_module. *)
			begin match check_module sctx mpath m.m_extra p with
				| None ->
					add_modules m;
				| Some reason ->
					skip m.m_path reason
			end
		| BadModule reason ->
			(* A BadModule state here means that the module is already invalidated in the cache, e.g. from server/invalidate. *)
			skip mpath reason
		| NoModule as mr ->
			mr
	in
	t();
	m

(* The directories of a context are listed from its first compilation, and
   again when its class paths change. The watched view resolves the modules
   again instead. *)
let watch_directories sctx com =
	let cs = sctx.cs in
	let sign = Define.get_signature com.defines in
	let class_path_strings = absolute_class_paths com in
	(try
		if (Hashtbl.find sctx.class_paths sign) <> class_path_strings then begin
			ServerMessage.class_paths_changed com "";
			Hashtbl.replace sctx.class_paths sign class_path_strings;
			Hashtbl.replace sctx.several_class_paths sign ();
			cs#clear_directories sign;
			cs#clear_package_directories sign;
			(cs#get_context sign)#set_initialized false;
		end;
	with Not_found ->
		Hashtbl.add sctx.class_paths sign class_path_strings);
	if !Vfs.mode <> Vfs.Watched then begin try
		ignore (cs#find_directories sign)
	with Not_found ->
		ignore (get_changed_directories sctx com)
	end

let ensure_macro_setup sctx =
	if not sctx.macro_context_setup then begin
		sctx.macro_context_setup <- true;
		MacroContext.setup();
		MacroContext.on_macro_context_created := (fun mcom -> if sctx.is_server then watch_directories sctx mcom);
	end

(* The state of the modules of the cache after the previous request, and
   whether the compilation of the current one failed (see [cleanup]). *)
let module_states : (int,module_cache_state * int * int * (int,module_dep) PMap.t) Hashtbl.t = Hashtbl.create 0
let request_failed = ref false
(* the interpreter of the macros when the state was saved *)
let state_interp : Obj.t option ref = ref None

let cleanup sctx =
	Typecore.restore_core_docs ();
	(* what a compilation that stopped left to do, which would keep it alive *)
	Hashtbl.reset TypeloadParse.preparsed;
	Hashtbl.reset TAccess.pending_usings;
	TAccess.not_ready := [];
	TFunctions.PendingBodies.reset TFunctions.pending_bodies;
	macro_coms := [];
	(* After a compilation that failed, the modules it did not type again get
	   back the state they had before (their validity, the mark of their check,
	   whether they were post-processed, their dependencies): what it found
	   invalid is checked again by the next compilation, where the error may be
	   undone. A module whose objects it changed (typed again, grafted) cannot be
	   reused. When the interpreter of the macros is not the one of the state
	   saved, what the expansions of the modules kept left in it is lost: they
	   keep the state the compilation left. The state is saved after every
	   request. *)
	let touched = Graft.take_touched () in
	let interp = Option.map Obj.repr !MacroContext.macro_interp_cache in
	let same_interp = match interp, !state_interp with Some a, Some b -> a == b | None, None -> true | _ -> false in
	if !request_failed then begin
		if same_interp then !MacroApi.restore_type_caches ();
		sctx.cs#iter_modules (fun m ->
			if Hashtbl.mem touched m.m_id then begin
				match m.m_extra.m_cache_state with
				| MSBad _ -> ()
				| MSGood | MSUnknown -> m.m_extra.m_cache_state <- MSBad (ReadChanged "typed by a compilation that failed")
			end else if same_interp then match Hashtbl.find_opt module_states m.m_id with
				| Some (state,checked,processed,deps) ->
					m.m_extra.m_cache_state <- state;
					m.m_extra.m_checked <- checked;
					m.m_extra.m_processed <- processed;
					m.m_extra.m_deps <- deps
				| None ->
					()
		)
	end;
	request_failed := false;
	!MacroApi.save_type_caches ();
	state_interp := interp;
	Hashtbl.reset module_states;
	sctx.cs#iter_modules (fun m ->
		Hashtbl.replace module_states m.m_id (m.m_extra.m_cache_state,m.m_extra.m_checked,m.m_extra.m_processed,m.m_extra.m_deps)
	);
	begin match !MacroContext.macro_interp_cache with
	| Some interp ->
		(* curapi holds a reference to the typing context which we don't want to persist. Replace it with a
		   null API so all references to the compilation context are released and it can be garbage collected. *)
		EvalContext.clear_curapi interp (MacroApi.null_api ())
	| None ->
		()
	end;
	(* Remove context caches that haven't been accessed within the max age window.
	   This prevents unbounded accumulation of stale contexts when compilation defines
	   change between requests, generating new cache signatures each time. *)
	if !ServerConfig.stale_context_max_age_seconds > -1 then begin
		let removed = sctx.cs#remove_stale_contexts !ServerConfig.stale_context_max_age_seconds in
		if removed > 0 then
			ServerMessage.message (Printf.sprintf "Removed %d stale context cache(s)" removed)
	end

let before_anything sctx ctx =
	ensure_macro_setup sctx

let after_target_init sctx com =
	let sign = Define.get_signature com.defines in
	ServerMessage.defines com "";
	ServerMessage.signature com "" sign;
	ServerMessage.display_position com "" (DisplayPosition.display_position#get);
	watch_directories sctx com

(* The directories of the class paths are listed once the server is back in
   its own working directory: the absolute paths of the class paths added after
   [after_target_init], like the one of a standalone display file, are resolved
   before, also before a --cmd "cd dir" changes the working directory. *)
let resolve_class_paths sctx com =
	if sctx.is_server then begin
		ignore (absolute_class_paths com);
		Option.may (fun mcom -> ignore (absolute_class_paths mcom)) (com.get_macros())
	end

(* Stores the query graph of the modules typed in this compilation,
   and checks the assumptions of early cutoff: if one does not hold, the
   compilation is done again (raises [NodeGraph.Retry]). *)
let assumed_graphs com =
	List.filter (fun (g : NodeGraph.graph) -> g.assumptions <> []) (List.filter_map NodeGraph.find_opt
		(CommonCache.get_cache_sign com :: (match com.get_macros () with Some mcom -> [CommonCache.get_cache_sign mcom] | None -> [])))

(* The preparation of the storage of the graphs of [com] and of its macro
   context (see [NodeGraph.prepare_store]). *)
let prepare_graphs com =
	let store com =
		let cc = CommonCache.get_cache com in
		let decls_of m =
			try Some (cc#find_file (com.part_scope.file_keys#get (Path.UniqueKey.lazy_path m.m_extra.m_file))).c_decls
			with Not_found -> None
		in
		(* the version in the cache is the previous one, until the end of the compilation *)
		let is_typed m = match cc#find_module_opt m.m_path with Some m' -> m' != m | None -> true in
		NodeGraph.prepare_store com (resolve_for_graph com) decls_of is_typed
	in
	DepRecord.last_typed := [];
	store com :: (match com.get_macros() with Some mcom -> [store mcom] | None -> [])

(* The compilation is done again, knowing the new fingerprints of the nodes
   [failed] assumed unchanged. *)
let retry_with failed assumed =
	List.iter (fun (key,fp) -> Hashtbl.replace NodeGraph.known_changed key fp) failed;
	List.iter (fun g -> g.NodeGraph.assumptions <- []) assumed;
	incr NodeGraph.attempts;
	raise NodeGraph.Retry

(* Whether the macros of the modules typed in this compilation defined the
   types they had defined in the previous one. *)
let same_defined_types com =
	let cc = CommonCache.get_cache com in
	let defined m = List.sort compare (PMap.fold (fun dep acc -> if dep.md_origin = MDepFromMacroDefine then dep.md_path :: acc else acc) m.m_extra.m_deps []) in
	com.module_lut#fold (fun path m same -> same && match cc#find_module_opt path with
		| Some m' -> m' == m || defined m' = defined m
		| None -> true
	) true

(* Typing reported errors. They can come from an assumption of early cutoff
   that does not hold: when typing went to its end, the assumptions are
   checked as when the compilation succeeds, and the compilation is done
   again with the graph, knowing the new fingerprints, if one failed. They can
   also come from a computation the graph finds valid that fails when typed
   again, through what it does not record (a macro reading what another
   expansion left), and a cold compilation reports the errors of what reads
   it ([NodeGraph.modules_only]): unless the modules typed have the nodes
   they had and defined the same types (what the other modules read is the
   same), the compilation is done again with the modules checked through
   their module dependencies only, without assumptions, and without grafting
   (every module depending on a module typed again is typed again), so that it
   leaves the cache as it was when it fails too, and the next compilation
   types what changed only ([stopped]: typing stopped in the middle, the
   assumptions cannot be checked). *)
let retry_if_assumed ?(stopped=false) com =
	request_failed := true;
	if !NodeGraph.graph_used && not !NodeGraph.modules_only && not !NodeGraph.display_request && com.display.dms_kind = DMNone then begin
		let assumed = assumed_graphs com in
		let failed,same = if stopped then [],false else
			try
				let prepared = prepare_graphs com in
				List.concat_map (fun (failed,_,_) -> failed ()) prepared,
				List.for_all (fun (_,same,_) -> same ()) prepared && same_defined_types com
			with _ ->
				[],false
		in
		if failed <> [] then retry_with failed assumed;
		List.iter (fun g -> g.NodeGraph.assumptions <- []) assumed;
		if not same then begin
			NodeGraph.modules_only := true;
			NodeGraph.graph_used := false;
			Graft.enabled := false;
			raise NodeGraph.Retry
		end
	end

let store_graph com =
	if Common.has_error_to_report com then retry_if_assumed com;
	let assumed = assumed_graphs com in
	if com.sctx.is_server && com.display.dms_full_typing && com.display.dms_populate_cache && not (Common.has_error_to_report com) then begin
		Timer.time com.timer_ctx ["server";"query graph"] (fun () ->
			let prepared = prepare_graphs com in
			(* the graph is stored only if the assumptions held: otherwise the
			   compilation is done again, knowing the new fingerprints of the
			   nodes that changed, with the graph of the previous compilation *)
			let failed = List.concat_map (fun (failed,_,_) -> failed ()) prepared in
			if failed <> [] then retry_with failed assumed;
			request_failed := false;
			List.iter (fun (_,_,apply) -> apply ()) prepared
		) ();
		(* the edges, once the server answered (before the maintenance tasks,
		   which empty the expressions of cached fields) *)
		com.cs#add_task (new arbitrary_task ["query graph"] 10 NodeGraph.flush)
	end else
		List.iter (fun g -> g.NodeGraph.assumptions <- []) assumed

let after_save sctx com =
	if sctx.is_server && not (Common.has_error_to_report com) then
		CommonCache.maybe_cache_context com

let enable_cache_mode sctx =
	type_module_hook := type_module sctx;
	server_active := true;
	ensure_macro_setup sctx;
	TypeloadParse.parse_hook := parse_file sctx