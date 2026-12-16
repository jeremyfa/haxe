open Globals
open CompilationCache
open Common
open Type
open Genjson

type memory_request =
	| MCache
	| MContext of string
	| MModule of string * path

let clear_descendants md =
	List.iter (function
		| TClassDecl c ->
			c.cl_descendants <- []
		| _ ->
			()
	) md.m_types

let update_module_type_deps deps md =
	let deps = ref (Obj.repr md :: deps) in
	List.iter (fun t ->
		match t with
		| TClassDecl c ->
			deps := Obj.repr c :: !deps;
			c.cl_descendants <- []; (* prevent false positive *)
			List.iter (fun f -> deps := Obj.repr f :: !deps) c.cl_ordered_statics;
			List.iter (fun f -> deps := Obj.repr f :: !deps) c.cl_ordered_fields;
		| TEnumDecl e ->
			deps := Obj.repr e :: !deps;
			List.iter (fun n -> deps := Obj.repr (PMap.find n e.e_constrs) :: !deps) e.e_names;
		| TTypeDecl t -> deps := Obj.repr t :: !deps;
		| TAbstractDecl a -> deps := Obj.repr a :: !deps;
	) md.m_types;
	!deps

let rec scan_module_deps m h =
	if Hashtbl.mem h m.m_id then
		()
	else begin
		Hashtbl.add h m.m_id m;
		PMap.iter (fun _ m -> scan_module_deps m h) m.m_extra.m_deps
	end

let module_sign key md =
	if md.m_extra.m_sign = key then "" else "(" ^ (try Digest.to_hex md.m_extra.m_sign with _ -> "???" ^ md.m_extra.m_sign) ^ ")"

let collect_leaks m deps out =
	let leaks = ref [] in
	let leak s =
		leaks := s :: !leaks
	in
	if (Objsize.objsize m deps [Obj.repr Common.memory_marker]).Objsize.reached then leak "common";
	if (Objsize.objsize m deps [Obj.repr Typecore.memory_marker]).Objsize.reached then leak "typecore";
	PMap.iter (fun _ md ->
		if (Objsize.objsize m deps [Obj.repr md]).Objsize.reached then leak (s_type_path md.m_path ^ module_sign m.m_extra.m_sign md);
	) out;
	!leaks

let get_out out =
	Obj.repr Common.memory_marker :: Obj.repr Typecore.memory_marker :: PMap.fold (fun m acc -> Obj.repr m :: acc) out []

let get_module_memory cs all_modules m =
	let mdeps = Hashtbl.create 0 in
	scan_module_deps m mdeps;
	let deps = ref [Obj.repr null_module] in
	let out = ref all_modules in
	let deps = Hashtbl.fold (fun _ md deps ->
		out := PMap.remove md.m_id !out;
		if m == md then
			deps
		else
			update_module_type_deps deps md;
	) mdeps !deps in
	clear_descendants m;
	let out = !out in
	let chk = get_out out in
	let inf = Objsize.objsize m deps chk in
	let leaks = if inf.reached then collect_leaks m deps out else [] in
	(Objsize.size_with_headers inf,(inf.reached,deps,out,leaks))

let fmt_size sz =
	if sz < 1024 then
		string_of_int sz ^ " B"
	else if sz < 1024*1024 then
		string_of_int (sz asr 10) ^ " KB"
	else
		Printf.sprintf "%.1f MB" ((float_of_int sz) /. (1024.*.1024.))

let fmt_word f =
	fmt_size (int_of_float f * (Sys.word_size / 8))

let size v =
	fmt_size (mem_size v)

let get_memory_json (cs : CompilationCache.t) mreq =
	begin match mreq with
	| MCache ->
		let old_gc = Gc.get() in
		Gc.set { old_gc with
			Gc.max_overhead = 0;
			Gc.space_overhead = 0
		};
		Gc.compact();
		Gc.set old_gc;
		let stat = Gc.quick_stat() in
		let size = (float_of_int stat.Gc.heap_words) *. (float_of_int (Sys.word_size / 8)) in
		let cache_mem = cs#get_pointers in
		let contexts = cs#get_contexts in
		let j_contexts = List.map (fun cc -> jobject [
			"context",cc#get_json;
			"size",jint (mem_size cc);
		]) contexts in
		jobject [
			"contexts",jarray j_contexts;
			"memory",jobject [
				"totalCache",jint (mem_size cs);
				"contextCache",jint (mem_size cache_mem.(0));
				"haxelibCache",jint (mem_size cache_mem.(1));
				"directoryCache",jint (mem_size cache_mem.(2));
				"nativeLibCache",jint (mem_size cache_mem.(3));
				"additionalSizes",jarray [
					jobject ["name",jstring "macro interpreter";"size",jint (mem_size (MacroContext.macro_interp_cache))];
					jobject ["name",jstring "macro stdlib";"size",jint (mem_size (EvalContext.GlobalState.stdlib))];
					jobject ["name",jstring "macro macro_lib";"size",jint (mem_size (EvalContext.GlobalState.macro_lib))];
					jobject ["name",jstring "last completion result";"size",jint (mem_size (DisplayException.last_completion_result))];
					jobject ["name",jstring "Lexer file cache";"size",jint (mem_size (Lexer.all_files))];
					jobject ["name",jstring "GC heap words";"size",jint (int_of_float size)];
				];
			]
		]
	| MContext sign ->
		let cc = cs#get_context sign in
		let all_modules = List.fold_left (fun acc m -> PMap.add m.m_id m acc) PMap.empty cs#get_modules in
		let l = Hashtbl.fold (fun _ m acc ->
			(m,(get_module_memory cs all_modules m)) :: acc
		) cc#get_modules [] in
		let l = List.sort (fun (_,(size1,_)) (_,(size2,_)) -> compare size2 size1) l in
		let leaks = ref [] in
		let l = List.map (fun (m,(size,(reached,_,_,mleaks))) ->
			if reached then leaks := (m,mleaks) :: !leaks;
			jobject [
				"path",jstring (s_type_path m.m_path);
				"size",jint size;
				"hasTypes",jbool (match m.m_extra.m_kind with MCode | MMacro -> true | _ -> false);
			]
		) l in
		let leaks = match !leaks with
			| [] -> jnull
			| leaks ->
				let jleaks = List.map (fun (m,leaks) ->
					let jleaks = List.map (fun s -> jobject ["path",jstring s]) leaks in
					jobject [
						"path",jstring (s_type_path m.m_path);
						"leaks",jarray jleaks;
					]
				) leaks in
				jarray jleaks
		in
		let cache_mem = cc#get_pointers in
		jobject [
			"leaks",leaks;
			"syntaxCache",jobject [
				"size",jint (mem_size cache_mem.(0));
			];
			"moduleCache",jobject [
				"size",jint (mem_size cache_mem.(1));
				"list",jarray l;
			];
		]
	| MModule(sign,path) ->
		let cc = cs#get_context sign in
		let m = cc#find_module path in
		let all_modules = List.fold_left (fun acc m -> PMap.add m.m_id m acc) PMap.empty cs#get_modules in
		let _,(_,deps,out,_) = get_module_memory cs all_modules m in
		let deps = update_module_type_deps deps m in
		let out = get_out out in
		let types = List.map (fun md ->
			let fields,inf = match md with
				| TClassDecl c ->
					let own_deps = ref deps in
					let field acc cf =
						let repr = Obj.repr cf in
						own_deps := List.filter (fun repr' -> repr != repr') !own_deps;
						let deps = List.filter (fun repr' -> repr' != repr) deps in
						let size = Objsize.size_with_headers (Objsize.objsize cf deps out) in
						(cf,size) :: acc
					in
					let fields = List.fold_left field [] c.cl_ordered_fields in
					let fields = List.fold_left field fields c.cl_ordered_statics in
					let fields = List.sort (fun (_,size1) (_,size2) -> compare size2 size1) fields in
					let fields = List.map (fun (cf,size) ->
						jobject [
							"name",jstring cf.cf_name;
							"size",jint size;
							"pos",generate_pos_as_location cf.cf_name_pos;
						]
					) fields in
					let repr = Obj.repr c in
					let deps = List.filter (fun repr' -> repr' != repr) !own_deps in
					fields,Objsize.objsize c deps out
				| TEnumDecl en ->
					let repr = Obj.repr en in
					let deps = List.filter (fun repr' -> repr' != repr) deps in
					[],Objsize.objsize en deps out
				| TTypeDecl td ->
					let repr = Obj.repr td in
					let deps = List.filter (fun repr' -> repr' != repr) deps in
					[],Objsize.objsize td deps out
				| TAbstractDecl a ->
					let repr = Obj.repr a in
					let deps = List.filter (fun repr' -> repr' != repr) deps in
					[],Objsize.objsize a deps out
			in
			let size = Objsize.size_with_headers inf in
			let jo = jobject [
				"name",jstring (s_type_path (t_infos md).mt_path);
				"size",jint size;
				"pos",generate_pos_as_location (t_infos md).mt_name_pos;
				"fields",jarray fields;
			] in
			size,jo
		) m.m_types in
		let types = List.sort (fun (size1,_) (size2,_) -> compare size2 size1) types in
		let types = List.map snd types in
		jobject [
			"moduleExtra",jint (Objsize.size_with_headers (Objsize.objsize m.m_extra deps out));
			"types",jarray types;
		]
	end

let display_memory com =
	let verbose = com.verbose in
	let print = print_endline in
	Gc.full_major();
	Gc.compact();
	let mem = Gc.stat() in
	print ("Total Allocated Memory " ^ fmt_size (mem.Gc.heap_words * (Sys.word_size asr 8)));
	print ("Free Memory " ^ fmt_size (mem.Gc.free_words * (Sys.word_size asr 8)));
	let c = com.cs in
	print ("Total cache size " ^ size c);
	(* print ("  haxelib " ^ size c.c_haxelib); *)
	(* print ("  parsed ast " ^ size c.c_files ^ " (" ^ string_of_int (Hashtbl.length c.c_files) ^ " files stored)"); *)
	(* print ("  typed modules " ^ size c.c_modules ^ " (" ^ string_of_int (Hashtbl.length c.c_modules) ^ " modules stored)"); *)
	let module_list = c#get_modules in
	let all_modules = List.fold_left (fun acc m -> PMap.add m.m_id m acc) PMap.empty module_list in
	let modules = List.fold_left (fun acc m ->
		let (size,r) = get_module_memory c all_modules m in
		(m,size,r) :: acc
	) [] module_list in
	let cur_key = ref "" and tcount = ref 0 and mcount = ref 0 in
	List.iter (fun (m,size,(reached,deps,out,leaks)) ->
		let key = m.m_extra.m_sign in
		if key <> !cur_key then begin
			print (Printf.sprintf ("    --- CONFIG %s ----------------------------") (Digest.to_hex key));
			cur_key := key;
		end;
		print (Printf.sprintf "    %s : %s" (s_type_path m.m_path) (fmt_size size));
		(if reached then try
			incr mcount;
			let lcount = ref 0 in
			let leak l =
				incr lcount;
				incr tcount;
				print (Printf.sprintf "      LEAK %s" l);
				if !lcount >= 3 && !tcount >= 100 && not verbose then begin
					print (Printf.sprintf "      ...");
					raise Exit;
				end;
			in
			List.iter leak leaks;
		with Exit ->
			());
		if verbose then begin
			print (Printf.sprintf "      %d total deps" (List.length deps));
			PMap.iter (fun _ md ->
				print (Printf.sprintf "      dep %s%s" (s_type_path md.m_path) (module_sign key md));
			) m.m_extra.m_deps;
		end;
		flush stdout
	) (List.sort (fun (m1,s1,_) (m2,s2,_) ->
		let k1 = m1.m_extra.m_sign and k2 = m2.m_extra.m_sign in
		if k1 = k2 then s1 - s2 else if k1 > k2 then 1 else -1
	) modules);
	if !mcount > 0 then print ("*** " ^ string_of_int !mcount ^ " modules have leaks !");
	print "Cache dump complete"
(* A memory breakdown that does not need Objsize (whose C part does not work with OCaml 5). Every block is counted
   once: modules are walked in dependency order, each one stopping at the types of the other modules, so a module
   counts what only it reaches first. Then the parsed files, then the other caches. *)
module Seen = struct
	type t = { mutable keys : (int, Bigarray.int_elt, Bigarray.c_layout) Bigarray.Array1.t; mutable count : int }
	let create () = let k = Bigarray.Array1.create Bigarray.int Bigarray.c_layout (1 lsl 20) in Bigarray.Array1.fill k 0; { keys = k; count = 0 }
	let rec add t a =
		let cap = Bigarray.Array1.dim t.keys in
		if t.count * 2 >= cap then begin
			let old = t.keys in
			let k = Bigarray.Array1.create Bigarray.int Bigarray.c_layout (cap * 2) in
			Bigarray.Array1.fill k 0; t.keys <- k; t.count <- 0;
			for i = 0 to cap - 1 do let x = Bigarray.Array1.unsafe_get old i in if x <> 0 then ignore (add t x) done
		end;
		let cap = Bigarray.Array1.dim t.keys in
		let rec probe i =
			let x = Bigarray.Array1.unsafe_get t.keys i in
			if x = 0 then (Bigarray.Array1.unsafe_set t.keys i a; t.count <- t.count + 1; true)
			else if x = a then false
			else probe ((i + 1) land (cap - 1))
		in
		probe ((a * 0x9E3779B1) land (cap - 1))
	let mem t a =
		let cap = Bigarray.Array1.dim t.keys in
		let rec probe i =
			let x = Bigarray.Array1.unsafe_get t.keys i in
			if x = 0 then false else if x = a then true else probe ((i + 1) land (cap - 1))
		in
		probe ((a * 0x9E3779B1) land (cap - 1))
end

(* (the address of a block, as an int: no allocation in between, and nothing moves without a compaction) *)
(* Obj.cont_tag of OCaml 5 (continuations, which are not to be walked). Written as a number to build with OCaml
   4.14 too, which has no such tag: no block has it there. *)
let cont_tag = 245

let addr_of (v : Obj.t) : int = ((Obj.magic v : int) lsr 1) + 1

let walk seen (boundary : (int,int) Hashtbl.t) (owner : int) (root : Obj.t) =
	let words = ref 0 in
	let stack = ref [root] in
	while !stack <> [] do
		let v = List.hd !stack in
		stack := List.tl !stack;
		if Obj.is_block v then begin
			let a = addr_of v in
			let foreign = match Hashtbl.find_opt boundary a with Some o -> o <> owner | None -> false in
			if not foreign && not (Seen.mem seen a) then begin
				ignore (Seen.add seen a);
				let tag = Obj.tag v in
				let size = Obj.size v in
				words := !words + size + 1;
				if tag = Obj.closure_tag then begin
					let info = Obj.raw_field v 1 in
					let start = Nativeint.to_int (Nativeint.shift_right_logical (Nativeint.shift_left info 8) 9) in
					for i = start to size - 1 do stack := Obj.field v i :: !stack done
				end else if tag < Obj.no_scan_tag && tag <> Obj.infix_tag && tag <> cont_tag then
					for i = 0 to size - 1 do stack := Obj.field v i :: !stack done
			end
		end
	done;
	!words * (Sys.word_size / 8)

let explain_target = ref ""
let explain_out = ref []

let copy_seen (t : Seen.t) =
	let k = Bigarray.Array1.create Bigarray.int Bigarray.c_layout (Bigarray.Array1.dim t.Seen.keys) in
	Bigarray.Array1.blit t.Seen.keys k; { Seen.keys = k; count = t.Seen.count }

let describe (v : Obj.t) =
	if not (Obj.is_block v) then "int" else begin
		let tag = Obj.tag v in
		let b = Buffer.create 80 in
		Buffer.add_string b (Printf.sprintf "tag %d size %d" tag (Obj.size v));
		if tag < Obj.no_scan_tag && tag <> Obj.closure_tag && tag <> Obj.infix_tag then
			for i = 0 to min 12 (Obj.size v - 1) do
				let f = Obj.field v i in
				if Obj.is_block f && Obj.tag f = Obj.string_tag then
					Buffer.add_string b (Printf.sprintf " [%d]=%S" i (let s : string = Obj.obj f in if String.length s > 60 then String.sub s 0 60 else s))
			done;
		Buffer.contents b
	end

(* goes down the heaviest child, level by level: what a module reaches first that weighs *)
let explain seen boundary owner root =
	let cur = ref root in
	for depth = 0 to 40 do
		let v = !cur in
		if Obj.is_block v && Obj.tag v < Obj.no_scan_tag && Obj.tag v <> Obj.infix_tag then begin
			let start = if Obj.tag v = Obj.closure_tag then Nativeint.to_int (Nativeint.shift_right_logical (Nativeint.shift_left (Obj.raw_field v 1) 8) 9) else 0 in
			let s = copy_seen seen in
			ignore (Seen.add s (addr_of v));
			let best = ref (-1) and best_size = ref 0 and sizes = ref [] in
			for i = start to Obj.size v - 1 do
				let sz = walk s boundary owner (Obj.field v i) in
				if sz > 0 then sizes := (i,sz) :: !sizes;
				if sz > !best_size then (best := i; best_size := sz)
			done;
			explain_out := jobject [
				"depth",jint depth;
				"node",jstring (describe v);
				"children",jstring (String.concat " " (List.rev_map (fun (i,sz) -> Printf.sprintf "%d:%dK" i (sz/1024)) !sizes));
			] :: !explain_out;
			if !best >= 0 && !best_size > 1024*1024 then begin
				ignore (Seen.add seen (addr_of v));
				cur := Obj.field v !best
			end else cur := Obj.repr 0
		end
	done

let get_breakdown_json (cs : CompilationCache.t) =
	Gc.full_major ();
	let seen = Seen.create () in
	let boundary = Hashtbl.create 0 in
	let mark o v = Hashtbl.replace boundary (addr_of (Obj.repr v)) o in
	let contexts = cs#get_contexts in
	List.iter (fun cc ->
		Hashtbl.iter (fun _ m ->
			mark m.m_id m;
			List.iter (fun t -> match t with
				| TClassDecl c ->
					mark m.m_id c;
					List.iter (fun f -> mark m.m_id f; List.iter (mark m.m_id) f.cf_overloads) (c.cl_ordered_statics @ c.cl_ordered_fields);
					(match c.cl_constructor with Some f -> mark m.m_id f; List.iter (mark m.m_id) f.cf_overloads | None -> ())
				| TEnumDecl e ->
					mark m.m_id e;
					PMap.iter (fun _ ef -> mark m.m_id ef) e.e_constrs
				| TTypeDecl t -> mark m.m_id t
				| TAbstractDecl a -> mark m.m_id a
			) m.m_types
		) cc#get_modules
	) contexts;
	let entries = ref [] in
	let add kind ctx name size = entries := jobject ["kind",jstring kind;"context",jint ctx;"name",jstring name;"size",jint size] :: !entries in
	List.iter (fun cc ->
		let done_ = Hashtbl.create 0 in
		let rec visit m =
			if not (Hashtbl.mem done_ m.m_id) then begin
				Hashtbl.add done_ m.m_id ();
				PMap.iter (fun _ d -> visit d) m.m_extra.m_deps;
				if s_type_path m.m_path = !explain_target && cc#get_index = 0 then explain seen boundary m.m_id (Obj.repr m)
				else add "module" cc#get_index (s_type_path m.m_path) (walk seen boundary m.m_id (Obj.repr m))
			end
		in
		Hashtbl.iter (fun _ m -> visit m) cc#get_modules
	) contexts;
	List.iter (fun cc ->
		Hashtbl.iter (fun _ (f : CompilationCache.cached_file) ->
			add "parsed" cc#get_index f.c_file_path (walk seen boundary (-1) (Obj.repr f))
		) cc#get_files;
		add "other" cc#get_index "module imprints" (walk seen boundary (-1) (Obj.repr cc#get_module_imprints));
		add "other" cc#get_index "context cache tables" (walk seen boundary (-1) (Obj.repr cc))
	) contexts;
	let other name v = add "other" (-1) name (walk seen boundary (-1) (Obj.repr v)) in
	other "kept types (keep dependents)" TypeloadModule.kept_types;
	other "typed afresh (keep dependents)" TypeloadModule.typed_afresh_done;
	other "adopted for request (keep dependents)" TypeloadModule.adopted_for_request;
	other "imprint texts (keep dependents)" CommonCache.imprint_texts;
	other "taken imprints (keep dependents)" CommonCache.taken_imprints;
	other "typed afresh table (keep dependents)" CommonCache.typed_afresh;
	other "changed modules (keep dependents)" CommonCache.changed_modules;
	other "macro interpreter" MacroContext.macro_interp_cache;
	other "macro stdlib" EvalContext.GlobalState.stdlib;
	other "macro macro_lib" EvalContext.GlobalState.macro_lib;
	other "last completion result" DisplayException.last_completion_result;
	other "lexer file cache" Lexer.all_files;
	other "rest of the compilation cache" cs;
	let st = Gc.quick_stat () in
	jobject [
		"heapBytes",jint (st.Gc.heap_words * (Sys.word_size / 8));
		"liveBytes",jint ((Gc.stat ()).Gc.live_words * (Sys.word_size / 8));
		"entries",jarray !entries;
		"explain",jarray (List.rev !explain_out);
	]

(* What the data of the modules is made of: each module is walked part by part, in a fixed order (docs, then meta,
   then positions, types, expressions...), so what two parts share is counted in the first one. *)
let get_categories_json (cs : CompilationCache.t) =
	Gc.full_major ();
	let seen = Seen.create () in
	let boundary = Hashtbl.create 0 in
	let mark o v = Hashtbl.replace boundary (addr_of (Obj.repr v)) o in
	let contexts = cs#get_contexts in
	let class_fields c = (match c.cl_constructor with Some f -> [f] | None -> []) @ c.cl_ordered_statics @ c.cl_ordered_fields in
	let class_fields c = List.concat_map (fun f -> f :: f.cf_overloads) (class_fields c) in
	List.iter (fun cc ->
		Hashtbl.iter (fun _ m ->
			mark m.m_id m;
			List.iter (fun t -> match t with
				| TClassDecl c -> mark m.m_id c; List.iter (mark m.m_id) (class_fields c)
				| TEnumDecl e -> mark m.m_id e; PMap.iter (fun _ ef -> mark m.m_id ef) e.e_constrs
				| TTypeDecl t -> mark m.m_id t
				| TAbstractDecl a -> mark m.m_id a
			) m.m_types
		) cc#get_modules
	) contexts;
	let totals = Hashtbl.create 0 in
	let order = ref [] in
	let count = Hashtbl.create 0 in
	let add cat n = (match Hashtbl.find_opt totals cat with Some x -> Hashtbl.replace totals cat (x + n) | None -> order := cat :: !order; Hashtbl.replace totals cat n) in
	let incr_count cat n = Hashtbl.replace count cat (n + (try Hashtbl.find count cat with Not_found -> 0)) in
	let biggest = ref None and biggest_size = ref 0 in
	List.iter (fun cc ->
		let done_ = Hashtbl.create 0 in
		let rec visit m =
			if not (Hashtbl.mem done_ m.m_id) then begin
				Hashtbl.add done_ m.m_id ();
				PMap.iter (fun _ d -> visit d) m.m_extra.m_deps;
				let w cat v = add cat (walk seen boundary (-2) (Obj.repr v)) in
				let types = m.m_types in
				let each f = List.iter f types in
				let fields f = each (function TClassDecl c -> List.iter f (class_fields c) | _ -> ()) in
				let efields f = each (function TEnumDecl e -> PMap.iter (fun _ ef -> f ef) e.e_constrs | _ -> ()) in
				(* 1. documentation *)
				each (function
					| TClassDecl c -> w "doc" c.cl_doc
					| TEnumDecl e -> w "doc" e.e_doc
					| TTypeDecl t -> w "doc" t.t_doc
					| TAbstractDecl a -> w "doc" a.a_doc);
				fields (fun f -> if f.cf_doc <> None then incr_count "fields with a doc" 1; incr_count "fields" 1; w "doc" f.cf_doc);
				efields (fun ef -> w "doc" ef.ef_doc);
				(* 2. metadata *)
				each (function
					| TClassDecl c -> w "meta" c.cl_meta
					| TEnumDecl e -> w "meta" e.e_meta
					| TTypeDecl t -> w "meta" t.t_meta
					| TAbstractDecl a -> w "meta" a.a_meta);
				fields (fun f -> w "meta" f.cf_meta);
				efields (fun ef -> w "meta" ef.ef_meta);
				(* 3. display information (inline calls, type hints, import positions) *)
				w "display info" m.m_extra.m_display;
				(* 4. declaration types *)
				fields (fun f ->
					let cat = match f.cf_type with
						| TLazy r -> (match !r with LAvailable _ -> "field types (lazy, resolved)" | LProcessing _ -> "field types (lazy, processing)" | LWait _ -> "field types (lazy, waiting)")
						| TFun _ -> "field types (function)"
						| _ -> "field types (other)"
					in
					incr_count cat 1;
					let before = (try Hashtbl.find totals cat with Not_found -> 0) in
					w cat f.cf_type;
					let sz = (try Hashtbl.find totals cat with Not_found -> 0) - before in
					if sz > !biggest_size then (biggest_size := sz; biggest := Some (Obj.repr f.cf_type, m.m_id, s_type_path m.m_path ^ "." ^ f.cf_name));
					w "field types (params)" f.cf_params);
				efields (fun ef -> w "field types" ef.ef_type);
				each (function
					| TTypeDecl t -> w "field types" t.t_type
					| TAbstractDecl a -> w "field types" a.a_this; w "field types" a.a_from; w "field types" a.a_to
					| _ -> ());
				(* 5. typed expressions: their positions first, then the rest *)
				let rec positions e = incr_count "texpr nodes" 1; w "positions in typed exprs" e.epos; Texpr.iter positions e in
				fields (fun f -> Option.may positions f.cf_expr);
				each (function TClassDecl c -> Option.may positions c.cl_init | _ -> ());
				fields (fun f -> w "typed exprs" f.cf_expr);
				each (function TClassDecl c -> w "typed exprs" c.cl_init | _ -> ());
				fields (fun f -> if f.cf_expr_unoptimized <> None then incr_count "unoptimized exprs" 1; w (match f.cf_kind with Method MethInline | Var { v_read = AccInline } -> "unoptimized exprs (inline fields)" | _ -> "unoptimized exprs (other fields)") f.cf_expr_unoptimized);
				(* 6. restore and build closures *)
				each (function
					| TClassDecl c -> w "restore closures" c.cl_restore; w "restore closures" c.cl_build
					| TEnumDecl e -> w "restore closures" e.e_restore
					| TTypeDecl t -> w "restore closures" t.t_restore
					| TAbstractDecl a -> w "restore closures" a.a_restore);
				(* 7. everything else: field and type records, field maps, module extra *)
				fields (fun f -> add "field records and positions" (walk seen boundary m.m_id (Obj.repr f)));
				add "rest of the module (type records, field maps, module extra)" (walk seen boundary m.m_id (Obj.repr m))
			end
		in
		Hashtbl.iter (fun _ m -> visit m) cc#get_modules
	) contexts;
	(* parsed files *)
	List.iter (fun cc ->
		Hashtbl.iter (fun _ (f : CompilationCache.cached_file) ->
			let w cat v = add ("parsed: " ^ cat) (walk seen boundary (-1) (Obj.repr v)) in
			List.iter (fun (td,_) ->
				let cff l = List.iter (fun (cf : Ast.class_field) -> w "doc" cf.cff_doc) l; List.iter (fun (cf : Ast.class_field) -> w "meta" cf.cff_meta) l in
				match td with
				| Ast.EClass d -> w "doc" d.d_doc; w "meta" d.d_meta; cff d.d_data
				| Ast.EAbstract d -> w "doc" d.d_doc; w "meta" d.d_meta; cff d.d_data
				| Ast.EEnum d -> w "doc" d.d_doc; w "meta" d.d_meta; List.iter (fun (ec : Ast.enum_constructor) -> w "doc" ec.ec_doc; w "meta" ec.ec_meta) d.d_data
				| Ast.ETypedef d -> w "doc" d.d_doc; w "meta" d.d_meta
				| Ast.EStatic d -> w "doc" d.d_doc; w "meta" d.d_meta
				| _ -> ()
			) f.c_decls;
			List.iter (fun (td,_) ->
				let bodies l = List.iter (fun (cf : Ast.class_field) -> match cf.cff_kind with
					| Ast.FFun fn -> w "function bodies" fn.f_expr
					| Ast.FVar (_,e) | Ast.FProp (_,_,_,e) -> w "variable initial values" e) l in
				match td with
				| Ast.EClass d -> bodies d.d_data
				| Ast.EAbstract d -> bodies d.d_data
				| _ -> ()
			) f.c_decls;
			w "declarations (signatures, types, positions)" f.c_decls;
			w "rest" f
		) cc#get_files
	) contexts;
	jobject [
		"categories",jarray (List.rev_map (fun c -> jobject ["name",jstring c;"size",jint (Hashtbl.find totals c)]) !order);
		"counts",jobject (Hashtbl.fold (fun k v acc -> (k,jint v) :: acc) count []);
		"liveBytes",jint ((Gc.stat ()).Gc.live_words * (Sys.word_size / 8));
		"biggest",(match !biggest with Some (_,_,n) -> jstring (n ^ " " ^ string_of_int !biggest_size) | None -> jnull);
		"explain",(match !biggest with
			| Some (v,owner,_) -> explain_out := []; explain (Seen.create ()) boundary owner v; jarray (List.rev !explain_out)
			| None -> jnull);
	]
