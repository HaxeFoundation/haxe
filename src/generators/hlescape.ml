(*
	The Haxe Compiler
	Copyright (C) 2005-2026  Haxe Foundation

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
	Escape analysis of the whole program: finds the allocations that can't
	outlive the function making them, and replaces them by [OStackAlloc].

	Each function is first scanned alone ([scan]), giving nodes (the values it
	manipulates: its parameters, allocations, the results of its calls and what
	it reads from another node) and the relations between them. The relations of
	all the functions are then solved together ([solve]): what a function does
	with a parameter applies to the corresponding argument of its calls, for all
	the possible overrides if the call is virtual.

	An allocation is moved to the stack if it is never stored in something that
	can outlive the function, never returned, never given to something unknown
	(closure call, native without a [@:hlNoStore]), and if two values made
	by the same opcode can't be used at the same time (in a loop).
*)
open Hlcode

module ISet = Set.Make(Int)

(* larger objects stay on the heap, as well as the ones exceeding the total for a function *)
let max_object_size = 256
let max_function_size = 1024

(* the analysis is quadratic in the worst case: larger functions, which are generated ones, are not analyzed *)
let max_function_ops = 30_000

(* what can happen to a node *)
let f_escape = 1 (* the value is stored in the heap, or unknown code has access to it *)
let f_return = 2 (* the value is returned *)
let f_content = 4 (* something read from the value escapes or is returned *)
let f_stored = 8 (* the value is stored in another one that doesn't escape *)

(* ---- NATIVES ---- *)

(* ---- CONTRACTS ---- *)

(*
	For each function having a [@:hlNoStore], tells for each argument if it is
	not stored: neither the value nor what it contains can be used after the
	call, unless it is returned. This is trusted, even if the function stores it.
	The arguments of the other natives escape. Scalars, bytes, types and
	abstracts are not tracked, so they don't need it.
	A closure called before the function returns is not stored.
*)
type no_store = {
	ns_natives : (string * string, bool array) Hashtbl.t; (* by library and name *)
	ns_functions : (string * string, bool array) Hashtbl.t; (* by class path and name, including [this] *)
}

let is_no_store contract i = i < Array.length contract && contract.(i)

(* ---- FUNCTION SCAN ---- *)

type node_kind =
	| KUnknown
	| KParam
	| KAlloc
	| KOther

type target =
	| TFun of int
	| TVirtual of class_proto * int

type relation =
	| RFlag of int * int (* node, flags *)
	| RAlias of int * int (* everything that happens to the first happens to the second *)
	| RLoad of int * int (* the first is read from the second *)
	| RStore of int * int (* the second is stored into the first *)
	| RCall of target * ISet.t array * int (* the nodes of the arguments, the result node or -1 *)
	| RCapture of int * int * int (* closure node, function, captured node *)
	| RCompare of int
	| RToString of int
	| RCast of int

type alloc = {
	a_node : int;
	a_pos : int;
	a_size : int;
	a_loop : bool;
	a_live : ISet.t; (* the nodes that are still used after the allocation, if in a loop *)
}

type scan = {
	s_kinds : node_kind array;
	s_relations : relation list;
	s_allocs : alloc list;
}

let is_tracked = function
	| HDyn | HFun _ | HMethod _ | HObj _ | HArray _ | HVirtual _ | HDynObj | HEnum _ | HNull _ | HStruct _ | HRef _ -> true
	| _ -> false

type program = {
	pcode : code;
	children : (string, class_proto list) Hashtbl.t; (* by parent name *)
	methods : (string, unit) Hashtbl.t; (* the names of all the methods *)
	specials : (string, unit) Hashtbl.t; (* the classes having a [special_methods], or a child or parent having one *)
	unsized : (string, unit) Hashtbl.t; (* the classes with dynamic methods: their allocation creates closures *)
}

(* the methods called by the runtime *)
let special_methods = ["__compare";"__cast";"__get_field"]

let rec obj_size p =
	(match p.psuper with None -> 8 | Some p -> obj_size p) +
	Array.fold_left (fun acc (_,_,t) -> acc + (match t with HPacked (HStruct p) -> obj_size p | _ -> 8)) 0 p.pfields

(* an upper bound of the size of the allocation, or None if it can't be moved *)
let alloc_size prog f op =
	let size = match op with
		| ONew r ->
			(match f.regs.(r) with
			| HObj p | HStruct p when not (Hashtbl.mem prog.unsized p.pname) -> obj_size p
			| HVirtual v -> 24 + 16 * Array.length v.vfields
			| _ -> max_int)
		| OMakeEnum (r,c,_) | OEnumAlloc (r,c) ->
			(match f.regs.(r) with
			| HEnum e -> let _,_,tl = e.efields.(c) in 16 + 8 * Array.length tl
			| _ -> max_int)
		| OInstanceClosure (r,fid,_) when fid < Array.length prog.pcode.functions ->
			(match f.regs.(r) with HFun _ -> 32 | _ -> max_int)
		| OToDyn (r,v) when is_number f.regs.(v) ->
			(match f.regs.(r) with HDyn | HNull _ -> 16 | _ -> max_int)
		| _ -> max_int
	in
	if size > max_object_size then None else Some size

let stack_alloc = function
	| ONew r -> OStackAlloc (r,0,[])
	| OMakeEnum (r,c,args) -> OStackAlloc (r,c,args)
	| OEnumAlloc (r,c) -> OStackAlloc (r,c,[])
	| OInstanceClosure (r,f,v) -> OStackAlloc (r,f,[v])
	| OToDyn (r,v) -> OStackAlloc (r,0,[v])
	| _ -> Globals.die "" __LOC__

let packed_field t fid =
	match t with
	| HObj p | HStruct p -> (match snd (resolve_field p fid) with HPacked _ -> true | _ -> false)
	| _ -> false

(* the positions following [i] *)
let next_positions f i =
	match Hlopt.control f.code.(i) with
	| CJCond d | CTry d -> [i + 1; i + 1 + d]
	| CJAlways d -> [i + 1 + d]
	| CSwitch cases -> i + 1 :: Array.to_list (Array.map (fun d -> i + 1 + d) cases)
	| CRet | CThrow -> []
	| CNo | CLabel | CCatch -> [i + 1]

let ends_block f i =
	match Hlopt.control f.code.(i) with
	| CNo | CLabel | CCatch -> false
	| _ -> true

let set_union a b = if a == b || ISet.is_empty b then a else if ISet.is_empty a then b else if ISet.subset b a then a else ISet.union a b

let unknown = ISet.singleton 0

let get_args f = match f.ftype with HFun (args,_) -> args | _ -> Globals.die "" __LOC__

(* a function without allocations to move, and whose arguments escape *)
let skip_scan f =
	let nargs = List.length (get_args f) in
	{
		s_kinds = Array.init (nargs + 1) (fun i -> if i = 0 then KUnknown else KParam);
		s_relations = List.init nargs (fun i -> RFlag (i + 1,f_escape));
		s_allocs = [];
	}

let scan prog natives f =
	let nops = Array.length f.code in
	let nregs = Array.length f.regs in
	let args = get_args f in
	let nargs = List.length args in
	let kinds = DynArray.create () in
	DynArray.add kinds KUnknown;
	List.iter (fun _ -> DynArray.add kinds KParam) args;
	let tracked = Array.map is_tracked f.regs in
	let op_nodes = Hashtbl.create 16 in
	let node pos kind =
		try
			Hashtbl.find op_nodes pos
		with Not_found ->
			let n = DynArray.length kinds in
			DynArray.add kinds kind;
			let s = ISet.singleton n in
			Hashtbl.add op_nodes pos s;
			s
	in
	let has_trap = ref false and loops = ref [] in
	(* a register accessed by reference can be modified at any time *)
	let by_ref = Array.make nregs false in
	Array.iteri (fun i op ->
		(match op with
		| ORef (_,r) when tracked.(r) -> by_ref.(r) <- true
		| OTrap _ -> has_trap := true
		| _ -> ());
		if ends_block f i then List.iter (fun p -> if p <= i then loops := (p,i) :: !loops) (next_positions f i)
	) f.code;
	let relations = ref [] in
	let emitting = ref false in
	let emit r = relations := r :: !relations in
	let iter s fn = if !emitting then ISet.iter (fun n -> if n > 0 then fn n) s in
	let flag fl s = iter s (fun n -> emit (RFlag (n,fl))) in
	let escape s = flag f_escape s in
	let store o s = iter s (fun s -> ISet.iter (fun o -> if o <> s then emit (RStore (o,s))) o) in

	(* the nodes of the registers and the position of the opcode being processed *)
	let regs = ref [||] and pos = ref 0 in
	let get r = if by_ref.(r) then unknown else if tracked.(r) then Array.unsafe_get !regs r else ISet.empty in
	let set r s =
		if by_ref.(r) then escape s
		else if tracked.(r) then Array.unsafe_set !regs r s
		else if f.regs.(r) <> HVoid then escape s
	in
	let result r = if tracked.(r) then set r unknown in
	let load r o =
		if tracked.(r) && not (ISet.is_empty o) then begin
			if ISet.equal o unknown then set r unknown else begin
				let n = node !pos KOther in
				iter o (fun o -> emit (RLoad (ISet.choose n,o)));
				set r (if ISet.mem 0 o then ISet.add 0 n else n)
			end
		end else if tracked.(r) then set r ISet.empty
	in
	let get_field r o fid =
		if tracked.(r) then match f.regs.(r) with
			| HStruct _ when packed_field f.regs.(o) fid -> set r (get o)
			| _ -> load r (get o)
	in
	let set_field o fid v =
		if tracked.(v) then match f.regs.(v) with
			| HStruct _ when packed_field f.regs.(o) fid -> flag f_content (get v)
			| _ -> store (get o) (get v)
	in
	let native_call r (native,no_store) args =
		let res = ref ISet.empty in
		(match native with
		| "std", "dyn_op" ->
			(* generated by the compiler: only reads numbers *)
			()
		| "std", "value_to_string" ->
			(* calls the toString of any class: check them instead of requiring a contract *)
			List.iter (fun a -> iter (get a) (fun n -> emit (RToString n))) args
		| _ ->
			list_iteri (fun i a ->
				if is_no_store no_store i then res := set_union !res (get a) else escape (get a)
			) args);
		if native = ("std","alloc_array") then set r (node !pos KAlloc)
		else if tracked.(r) then set r (ISet.add 0 !res)
	in
	let call r target args =
		match target with
		| TFun fid when fid >= Array.length prog.pcode.functions ->
			native_call r natives.(fid - Array.length prog.pcode.functions) args
		| _ ->
			let nodes = List.map get args in
			if List.exists (fun s -> not (ISet.is_empty s || ISet.equal s unknown)) nodes then begin
				let n = if tracked.(r) then node !pos KOther else ISet.empty in
				if !emitting then emit (RCall (target,Array.of_list nodes,if ISet.is_empty n then -1 else ISet.choose n));
				if tracked.(r) then set r n
			end else
				result r
	in
	let call_method r fid o args =
		match f.regs.(o) with
		| HObj p | HStruct p -> call r (TVirtual (p,fid)) (o :: args)
		| _ -> List.iter (fun r -> escape (get r)) (o :: args); result r
	in
	let is_special = function
		| HObj p | HStruct p -> Hashtbl.mem prog.specials p.pname
		| HEnum _ | HArray _ | HNull _ | HRef _ -> false
		| _ -> true
	in
	let to_virtual r o =
		(* reading a method creates a closure on the object *)
		let has_method = match f.regs.(o), f.regs.(r) with
			| HObj _, HVirtual v ->
				is_special f.regs.(o) || Array.exists (fun (name,_,t) -> (match t with HFun _ | HMethod _ | HDyn -> true | _ -> false) && Hashtbl.mem prog.methods name) v.vfields
			| _ -> true
		in
		if has_method then begin
			escape (get o);
			result r
		end else
			set r (get o)
	in
	let transfer state i op =
		regs := state;
		pos := i;
		match op with
		| OMov (r,a) | OUnsafeCast (r,a) | ORefOffset (r,a,_) | ORefData (r,a) ->
			set r (get a)
		| ONull r ->
			if tracked.(r) then set r ISet.empty
		| OCall0 (r,_) | OGetGlobal (r,_) | OString (r,_) | OStaticClosure (r,_) | OTrap (r,_) | ORef (r,_) ->
			result r
		| OCall1 (r,fid,a) -> call r (TFun fid) [a]
		| OCall2 (r,fid,a,b) -> call r (TFun fid) [a;b]
		| OCall3 (r,fid,a,b,c) -> call r (TFun fid) [a;b;c]
		| OCall4 (r,fid,a,b,c,d) -> call r (TFun fid) [a;b;c;d]
		| OCallN (r,fid,rl) -> call r (TFun fid) rl
		| OCallMethod (r,fid,o :: rl) -> call_method r fid o rl
		| OCallMethod (_,_,[]) -> Globals.die "" __LOC__
		| OCallThis (r,fid,rl) -> call_method r fid 0 rl
		| OCallClosure (r,_,rl) ->
			(* the function called uses the captured value: see RCapture *)
			List.iter (fun r -> escape (get r)) rl;
			result r
		| OInstanceClosure (r,fid,a) ->
			let n = node i KAlloc in
			iter (get a) (fun a -> emit (RCapture (ISet.choose n,fid,a)));
			set r n
		| OVirtualClosure (r,a,_) | ODynGet (r,a,_) ->
			(* can create a closure on the object, or call __get_field *)
			escape (get a);
			result r
		| OSetGlobal (_,a) | OThrow a | ORethrow a | OSetref (_,a) | OSetMem (_,_,a) ->
			escape (get a)
		| OField (r,o,fid) -> get_field r o fid
		| OGetThis (r,fid) -> get_field r 0 fid
		| OSetField (o,fid,v) -> set_field o fid v
		| OSetThis (fid,v) -> set_field 0 fid v
		| ODynSet (o,_,v) ->
			(match f.regs.(o) with
			| HVirtual _ | HDynObj -> ()
			| _ -> escape (get o));
			escape (get v)
		| OJEq (a,b,_) | OJNotEq (a,b,_) | OJSLt (a,b,_) | OJSGte (a,b,_) | OJSGt (a,b,_) | OJSLte (a,b,_)
		| OJULt (a,b,_) | OJUGte (a,b,_) | OJNotLt (a,b,_) | OJNotGte (a,b,_) ->
			if is_special f.regs.(a) && is_special f.regs.(b) then List.iter (fun r -> iter (get r) (fun n -> emit (RCompare n))) [a;b]
		| OToDyn (r,v) ->
			if is_number f.regs.(v) then
				set r (node i KAlloc)
			else begin
				escape (get v);
				result r
			end
		| OToVirtual (r,o) -> to_virtual r o
		| OSafeCast (r,a) ->
			let tr = f.regs.(r) in
			(match f.regs.(a), tr with
			| _ when not (is_nullable tr) ->
				()
			| HObj _, HVirtual _ ->
				to_virtual r a
			| (HObj _ | HStruct _), _ ->
				if is_special f.regs.(a) then iter (get a) (fun n -> emit (RCast n));
				set r (get a)
			| HDyn, (HDyn | HNull _) | (HNull _ | HEnum _ | HArray _ | HRef _), _ ->
				set r (get a)
			| _ ->
				(* can create a wrapper on the value *)
				escape (get a);
				result r)
		| ORet r -> flag f_return (get r)
		| OGetMem (r,_,_) -> result r
		| OGetArray (r,a,_) | OUnref (r,a) -> if tracked.(a) then load r (get a) else result r
		| OSetArray (a,_,v) ->
			if tracked.(a) then store (get a) (get v) else escape (get v)
		| ONew r ->
			set r (node i KAlloc)
		| OMakeEnum (r,_,rl) ->
			let n = node i KAlloc in
			List.iter (fun a -> store n (get a)) rl;
			set r n
		| OEnumAlloc (r,_) -> set r (node i KAlloc)
		| OEnumField (r,e,_,_) -> load r (get e)
		| OSetEnumField (e,_,v) -> store (get e) (get v)
		| OAsm (_,_,r) when r > 0 ->
			escape (get (r - 1));
			result (r - 1)
		| OStackAlloc _ -> Globals.die "" __LOC__
		| OInt _ | OFloat _ | OBool _ | OBytes _
		| OAdd _ | OSub _ | OMul _ | OSDiv _ | OUDiv _ | OSMod _ | OUMod _ | OShl _ | OSShr _ | OUShr _ | OAnd _ | OOr _ | OXor _
		| ONeg _ | ONot _ | OIncr _ | ODecr _
		| OJTrue _ | OJFalse _ | OJNull _ | OJNotNull _ | OJAlways _
		| OToSFloat _ | OToUFloat _ | OToInt _
		| OLabel _ | OSwitch _ | ONullCheck _ | OEndTrap _
		| OGetUI8 _ | OGetUI16 _ | OSetUI8 _ | OSetUI16 _
		| OArraySize _ | OType _ | OGetType _ | OGetTID _ | OEnumIndex _
		| OAssert _ | ONop _ | OPrefetch _ | OAsm _ | OCatch _ ->
			()
	in

	let initial () =
		let state = Array.make nregs ISet.empty in
		for i = 0 to nargs - 1 do if tracked.(i) then state.(i) <- ISet.singleton (i + 1) done;
		state
	in
	let allocs = ref [] in
	let in_loop i = List.exists (fun (first,last) -> i >= first && i <= last) !loops in
	let check_alloc i live =
		match alloc_size prog f f.code.(i) with
		| None -> ()
		| Some size ->
			let loop = in_loop i in
			allocs := {
				a_node = ISet.choose (node i KAlloc);
				a_pos = i;
				a_size = size;
				a_loop = loop;
				a_live = if loop then live () else ISet.empty;
			} :: !allocs
	in

	(* the blocks *)
	let block_at = Array.make (nops + 1) (-1) in
	block_at.(0) <- 0;
	for i = 0 to nops - 1 do
		if ends_block f i then List.iter (fun p -> block_at.(p) <- 0) (i + 1 :: next_positions f i)
	done;
	let starts = DynArray.create () in
	for i = 0 to nops - 1 do
		if block_at.(i) = 0 then begin
			block_at.(i) <- DynArray.length starts;
			DynArray.add starts i
		end
	done;
	let nblocks = DynArray.length starts in
	let block_start b = DynArray.get starts b in
	let block_end b = if b + 1 = nblocks then nops - 1 else DynArray.get starts (b + 1) - 1 in
	let block_next b = List.map (fun p -> block_at.(p)) (List.filter (fun p -> p < nops) (next_positions f (block_end b))) in

	if !has_trap || nblocks * nregs > 4_000_000 then begin
		(* any opcode can jump to the handler: keep all the values a register can have in the function *)
		let state = initial () in
		let changed = ref true in
		let cur = Array.copy state in
		let pass () =
			Array.iteri (fun i op ->
				Array.blit state 0 cur 0 nregs;
				transfer cur i op;
				Array.iteri (fun r s ->
					let old = state.(r) in
					if s != old then begin
						let s = set_union old s in
						if s != old then begin state.(r) <- s; changed := true end
					end
				) cur
			) f.code;
		in
		while !changed do
			changed := false;
			pass ();
		done;
		emitting := true;
		pass ();
		(* no liveness: assume that all the values are still used *)
		let live () = Array.fold_left set_union ISet.empty state in
		Hashtbl.iter (fun i _ -> check_alloc i live) (Hashtbl.copy op_nodes)
	end else begin
		let states = Array.make nblocks [||] in
		states.(0) <- initial ();
		let todo = Array.make nblocks false in
		todo.(0) <- true;
		let run b state = for i = block_start b to block_end b do transfer state i (Array.unsafe_get f.code i) done in
		let changed = ref true in
		while !changed do
			changed := false;
			for b = 0 to nblocks - 1 do
				if todo.(b) then begin
					todo.(b) <- false;
					let state = Array.copy states.(b) in
					run b state;
					List.iter (fun b2 ->
						let old = states.(b2) in
						if old = [||] then begin
							states.(b2) <- Array.copy state;
							todo.(b2) <- true
						end else
							Array.iteri (fun r s ->
								let prev = Array.unsafe_get old r in
								let s = set_union prev s in
								if s != prev then begin
									Array.unsafe_set old r s;
									todo.(b2) <- true
								end
							) state;
						if todo.(b2) && b2 <= b then changed := true
					) (block_next b)
				end
			done
		done;
		(* the registers used before an opcode, from the ones used after *)
		let live_before i after =
			let reads = ref ISet.empty and after = ref after in
			(match f.code.(i) with
			| OSetref (a,b) -> reads := ISet.add a (ISet.singleton b)
			| op -> Hlopt.opcode_fx (fun r read -> if tracked.(r) then begin if read then reads := ISet.add r !reads else after := ISet.remove r !after end) op);
			set_union !after !reads
		in
		(* the registers used after each block, only required for the allocations in loops *)
		let compute_live () =
			let live_in = Array.make nblocks ISet.empty in
			let changed = ref true in
			while !changed do
				changed := false;
				for b = nblocks - 1 downto 0 do
					let l = ref (List.fold_left (fun acc b -> set_union acc live_in.(b)) ISet.empty (block_next b)) in
					for i = block_end b downto block_start b do l := live_before i !l done;
					if not (ISet.equal !l live_in.(b)) then begin
						live_in.(b) <- !l;
						changed := true
					end
				done
			done;
			live_in
		in
		let live = ref None in
		emitting := true;
		for b = 0 to nblocks - 1 do
			if states.(b) <> [||] then begin
				let state = Array.copy states.(b) in
				for i = block_start b to block_end b do
					let op = f.code.(i) in
					(match op with
					| ONew r | OMakeEnum (r,_,_) | OEnumAlloc (r,_) | OInstanceClosure (r,_,_) | OToDyn (r,_) ->
						check_alloc i (fun() ->
							let live_in = match !live with
								| Some l -> l
								| None -> let l = compute_live () in live := Some l; l
							in
							let l = ref (List.fold_left (fun acc b -> set_union acc live_in.(b)) ISet.empty (block_next b)) in
							for k = block_end b downto i + 1 do l := live_before k !l done;
							ISet.fold (fun r2 acc -> if r2 = r then acc else set_union acc state.(r2)) !l ISet.empty
						)
					| _ -> ());
					transfer state i op
				done
			end
		done
	end;
	{
		s_kinds = DynArray.to_array kinds;
		s_relations = !relations;
		s_allocs = !allocs;
	}

(* ---- SOLVE ---- *)

type edge =
	| EAlias of int
	| ELoadFrom of int
	| EStored of int
	| EArg of int (* from a parameter to the argument *)
	| EArgResult of int * int (* result, argument *)
	| EContract of int (* from a parameter to the same one, seen by the callers of a function having a [@:hlNoStore] for it *)
	| ECaptured of int (* from a parameter to the value captured for it by a closure *)

(* the functions of a virtual slot are handled as a single function having all their effects *)
type func = {
	first_param : int; (* global id of its first parameter *)
	nparams : int;
	mutable callers : ISet.t array list;
	mutable captured : int list; (* the values captured by the closures of the function *)
	mutable overridden : func list; (* the virtual slots having this function *)
	mutable stores : (int * int) list; (* parameter stored into another one *)
	contract : bool array; (* the parameters that are considered as not stored *)
}

let prepare code =
	let children = Hashtbl.create 0 and methods = Hashtbl.create 0 and specials = Hashtbl.create 0 and unsized = Hashtbl.create 0 in
	let types,_ = gather_types code in
	let classes = List.filter_map (function HObj p | HStruct p -> Some p | _ -> None) (Array.to_list types) in
	List.iter (fun p ->
		match p.psuper with
		| Some psup -> Hashtbl.replace children psup.pname (p :: (try Hashtbl.find children psup.pname with Not_found -> []))
		| None -> ()
	) classes;
	let rec iter_parents fn p =
		fn p;
		match p.psuper with
		| None -> ()
		| Some p -> iter_parents fn p
	in
	let rec iter_children fn p =
		fn p;
		List.iter (iter_children fn) (try Hashtbl.find children p.pname with Not_found -> [])
	in
	List.iter (fun p ->
		Array.iter (fun m ->
			Hashtbl.replace methods m.fname ();
			if List.mem m.fname special_methods then begin
				let add p = Hashtbl.replace specials p.pname () in
				iter_parents add p;
				iter_children add p;
			end
		) p.pproto;
		if p.pbindings <> [] then iter_children (fun p -> Hashtbl.replace unsized p.pname ()) p
	) classes;
	{ pcode = code; children; methods; specials; unsized }, classes

(* the contracts by function, the ones of a method apply to its overrides *)
let get_contracts prog classes no_store =
	let h = Hashtbl.create 0 in
	if Hashtbl.length no_store.ns_functions > 0 then begin
		Array.iteri (fun fid f -> Option.may (Hashtbl.replace h fid) (Hashtbl.find_opt no_store.ns_functions f.fpath)) prog.pcode.functions;
		let rec inherit_from parent p =
			Array.iteri (fun i fid ->
				let fid2 = p.pvirtuals.(i) in
				match Hashtbl.find_opt h fid with
				| Some c when fid <> fid2 ->
					let c2 = try Hashtbl.find h fid2 with Not_found -> [||] in
					Hashtbl.replace h fid2 (Array.init (max (Array.length c) (Array.length c2)) (fun i -> is_no_store c i || is_no_store c2 i))
				| _ -> ()
			) parent.pvirtuals;
			inherit_children p
		and inherit_children p =
			List.iter (inherit_from p) (try Hashtbl.find prog.children p.pname with Not_found -> [])
		in
		List.iter (fun p -> if p.psuper = None then inherit_children p) classes
	end;
	h

(* returns for each function the positions of the opcodes to replace *)
let solve prog classes no_store scans =
	let nfuns = Array.length scans in
	(* global ids: the nodes of each function, then the parameters of the virtual slots *)
	let base = Array.make (nfuns + 1) 0 in
	Array.iteri (fun i s -> base.(i + 1) <- base.(i) + Array.length s.s_kinds) scans;
	let flags = DynArray.init base.(nfuns) (fun _ -> 0) in
	let edges = DynArray.init base.(nfuns) (fun _ -> []) in
	let kinds = DynArray.create () in
	let owners = DynArray.create () in
	let make_func ?(contract=[||]) first_param nparams = { contract;  first_param; nparams; callers = []; captured = []; overridden = []; stores = [] } in
	let funs = Array.mapi (fun i s ->
		let nparams = Array.fold_left (fun n k -> if k = KParam then n + 1 else n) 0 s.s_kinds in
		let fn = make_func (base.(i) + 1) nparams in
		Array.iter (fun k -> DynArray.add kinds k; DynArray.add owners fn) s.s_kinds;
		fn
	) scans in
	let queue = Queue.create () in
	let add_flags n fl =
		let old = DynArray.unsafe_get flags n in
		if old lor fl <> old && DynArray.unsafe_get kinds n <> KUnknown then begin
			DynArray.unsafe_set flags n (old lor fl);
			Queue.add n queue
		end
	in
	let has n fl = DynArray.unsafe_get flags n land fl <> 0 in
	let rec propagate n = function
		| EAlias n2 ->
			add_flags n2 (DynArray.unsafe_get flags n)
		| ELoadFrom o ->
			if has n (f_escape lor f_return lor f_content) then add_flags o f_content
		| EStored s ->
			(* if a parameter is returned, the caller has the same relation between its arguments *)
			if has n (if DynArray.unsafe_get kinds n = KParam then f_escape lor f_content else f_escape lor f_content lor f_return) then add_flags s f_escape
		| EArg a ->
			add_flags a (DynArray.unsafe_get flags n land (lnot f_return))
		| EArgResult (res,a) ->
			if has n f_return then add_edge res (EAlias a)
		| EContract n2 ->
			(* the content can also be returned *)
			if has n (f_return lor f_content) then add_flags n2 f_return
		| ECaptured v ->
			if has n (f_escape lor f_return) then add_flags v f_escape;
			if has n f_content then add_flags v f_content
	and add_edge n e =
		DynArray.unsafe_set edges n (e :: DynArray.unsafe_get edges n);
		propagate n e
	in
	let rec add_store o s =
		match DynArray.get kinds o, DynArray.get kinds s with
		| KAlloc, _ ->
			add_flags s f_stored;
			add_edge o (EStored s)
		| KParam, KParam ->
			add_flags s f_stored;
			add_edge o (EStored s);
			let fn = DynArray.get owners o in
			add_param_store fn (s - fn.first_param) (o - fn.first_param)
		| _ ->
			add_flags s f_escape
	and add_param_store fn s o =
		if not (is_no_store fn.contract s) && not (List.mem (s,o) fn.stores) then begin
			fn.stores <- (s,o) :: fn.stores;
			List.iter (fun args -> store_args args (s,o)) fn.callers;
			List.iter (fun v -> add_flags v f_escape) fn.captured;
			List.iter (fun fn -> add_param_store fn s o) fn.overridden
		end
	and store_args args (s,o) =
		ISet.iter (fun s -> ISet.iter (fun o -> if s <> o then add_store o s) args.(o)) args.(s)
	in
	let add_params nparams =
		for _ = 1 to nparams do
			DynArray.add flags 0;
			DynArray.add edges [];
			DynArray.add kinds KParam;
		done
	in
	(* the callers of a function having a contract use another one, which doesn't have the effects it excludes *)
	let contracts = get_contracts prog classes no_store in
	let funs = Array.mapi (fun fid fn ->
		match Hashtbl.find_opt contracts fid with
		| None -> fn
		| Some contract ->
			let cfn = make_func ~contract (DynArray.length flags) fn.nparams in
			add_params fn.nparams;
			let returns = match prog.pcode.functions.(fid).ftype with HFun (_,t) -> is_tracked t | _ -> true in
			for i = 0 to fn.nparams - 1 do
				let n = fn.first_param + i and n2 = cfn.first_param + i in
				DynArray.add owners cfn;
				if not (is_no_store contract i) then add_edge n (EAlias n2)
				else if returns then add_edge n (EContract n2)
			done;
			fn.overridden <- cfn :: fn.overridden;
			cfn
	) funs in
	(* the slots of the virtual methods *)
	let slots = Hashtbl.create 0 in
	let get_slot p index nparams =
		let key = (p.pname,index) in
		try
			Hashtbl.find slots key
		with Not_found ->
			let fn = make_func (DynArray.length flags) nparams in
			add_params nparams;
			for _ = 1 to nparams do DynArray.add owners fn done;
			Hashtbl.add slots key fn;
			let seen = Hashtbl.create 0 in
			let rec loop p =
				let fid = p.pvirtuals.(index) in
				if not (Hashtbl.mem seen fid) then begin
					Hashtbl.add seen fid ();
					if fid < 0 || fid >= nfuns || funs.(fid).nparams <> nparams then
						for i = 0 to nparams - 1 do add_flags (fn.first_param + i) f_escape done
					else begin
						let target = funs.(fid) in
						for i = 0 to nparams - 1 do add_edge (target.first_param + i) (EAlias (fn.first_param + i)) done;
						target.overridden <- fn :: target.overridden;
						List.iter (fun (s,o) -> add_param_store fn s o) target.stores
					end
				end;
				List.iter loop (try Hashtbl.find prog.children p.pname with Not_found -> [])
			in
			loop p;
			fn
	in
	(* the methods called by the runtime *)
	let get_special name =
		let fn = make_func (DynArray.length flags) 1 in
		add_params 1;
		DynArray.add owners fn;
		List.iter (fun p -> Array.iter (fun m ->
			if m.fname = name then begin
				if m.fmethod >= nfuns then add_flags fn.first_param f_escape else begin
					let target = funs.(m.fmethod) in
					for i = 0 to target.nparams - 1 do add_edge (target.first_param + i) (ECaptured fn.first_param) done;
					if target.stores <> [] then add_flags fn.first_param f_escape;
					target.captured <- fn.first_param :: target.captured;
				end
			end
		) p.pproto) classes;
		fn.first_param
	in
	let compare = get_special "__compare" and to_string = get_special "__string" and cast = get_special "__cast" in
	Array.iteri (fun i s ->
		let base = base.(i) in
		List.iter (function
			| RFlag (n,fl) -> add_flags (base + n) fl
			| RAlias (a,b) -> add_edge (base + a) (EAlias (base + b))
			| RLoad (n,o) -> add_edge (base + n) (ELoadFrom (base + o))
			| RStore (o,s) -> add_store (base + o) (base + s)
			| RCall (target,args,res) ->
				let args = Array.map (ISet.map (fun n -> base + n)) args in
				let fn = match target with
					| TFun fid -> funs.(fid)
					| TVirtual (p,index) -> get_slot p index (Array.length args)
				in
				if fn.nparams <> Array.length args then Globals.die "" __LOC__;
				fn.callers <- args :: fn.callers;
				Array.iteri (fun i nodes ->
					let p = fn.first_param + i in
					ISet.iter (fun n ->
						if DynArray.get kinds n <> KUnknown then begin
							add_edge p (EArg n);
							if res >= 0 then add_edge p (EArgResult (base + res,n))
						end
					) nodes
				) args;
				List.iter (store_args args) fn.stores
			| RCapture (closure,fid,v) ->
				let v = base + v in
				add_flags v f_stored;
				add_edge (base + closure) (EStored v);
				if fid >= nfuns then add_flags v f_escape else begin
					let fn = funs.(fid) in
					add_edge fn.first_param (ECaptured v);
					fn.captured <- v :: fn.captured;
					if fn.stores <> [] then add_flags v f_escape
				end
			| RCompare n -> add_edge compare (ECaptured (base + n))
			| RToString n -> add_edge to_string (ECaptured (base + n))
			| RCast n -> add_edge cast (ECaptured (base + n))
		) s.s_relations
	) scans;
	while not (Queue.is_empty queue) do
		let n = Queue.take queue in
		List.iter (propagate n) (DynArray.get edges n)
	done;
	(* can the node be the allocation, returned by a call? *)
	let rec is_alloc seen n alloc =
		n = alloc || (not (List.mem n !seen) && begin
			seen := n :: !seen;
			List.exists (function EAlias n -> is_alloc seen n alloc | _ -> false) (DynArray.get edges n)
		end)
	in
	Array.mapi (fun i s ->
		let base = base.(i) in
		let total = ref 0 in
		let allocs = List.filter (fun a ->
			let n = base + a.a_node in
			not (has n (f_escape lor f_return)) && not (a.a_loop && (has n f_stored || ISet.exists (fun l -> is_alloc (ref []) (base + l) n) a.a_live))
		) s.s_allocs in
		(* the ones made by loops first *)
		let allocs = List.stable_sort (fun a b -> Stdlib.compare (b.a_loop,a.a_pos) (a.a_loop,b.a_pos)) allocs in
		List.filter_map (fun a ->
			if !total + a.a_size > max_function_size then None else begin
				total := !total + a.a_size;
				Some a.a_pos
			end
		) allocs
	) scans

let optimize pool no_store code =
	let nfuns = Array.length code.functions in
	let prog, classes = prepare code in
	let natives = Array.map (fun (lib,name,_,_) ->
		let native = code.strings.(lib), code.strings.(name) in
		native, (try Hashtbl.find no_store.ns_natives native with Not_found -> [||])
	) code.natives in
	let scans = Array.make nfuns { s_kinds = [||]; s_relations = []; s_allocs = [] } in
	let scan i =
		let f = code.functions.(i) in
		(* the entry point is the largest function and only runs once *)
		let skip = f.findex = code.entrypoint || Array.length f.code > max_function_ops in
		Array.unsafe_set scans i (if skip then skip_scan f else scan prog natives f)
	in
	(match pool with
	| Some pool when nfuns > 256 -> Domainslib.Task.parallel_for pool ~chunk_size:16 ~start:0 ~finish:(nfuns - 1) ~body:scan
	| _ -> for i = 0 to nfuns - 1 do scan i done);
	let replaced = solve prog classes no_store scans in
	{ code with functions = Array.mapi (fun i f ->
		match replaced.(i) with
		| [] -> f
		| l ->
			let ops = Array.copy f.code in
			List.iter (fun p -> ops.(p) <- stack_alloc ops.(p)) l;
			{ f with code = ops }
	) code.functions }
