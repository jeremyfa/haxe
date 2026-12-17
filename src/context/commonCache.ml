open Globals
open Common
open Type

class lib_build_task cs file ftime lib = object(self)
	inherit CompilationCache.server_task ["build_lib";lib#get_name] 60

	method private execute =
		(* Created lookup and eagerly read each known type. *)
		lib#load;
		let h = Hashtbl.create 0 in
		List.iter (fun path ->
			if not (Hashtbl.mem h path) then begin
				let p = { pfile = file ^ " @ " ^ Globals.s_type_path path; pmin = 0; pmax = 0; } in
				try begin match lib#build path p with
				| Some r -> Hashtbl.add h path r
				| None -> ()
				end with _ ->
					()
			end
		) lib#list_modules;
		lib#close;
		(* Save and set up lookup. *)
		cs#add_native_lib file h ftime;
end

let handle_native_lib com lib =
	com.native_libs.all_libs <- lib#get_file_path :: com.native_libs.all_libs;
	com.load_extern_type <- com.load_extern_type @ [lib#get_file_path,lib#build];
	if not (Define.raw_defined com.defines "haxe.noNativeLibsCache") then begin
		let cs = com.cs in
		let init () =
			let file = lib#get_file_path in
			let ftime = file_time file in
			begin match cs#get_native_lib file with
			| Some lib when ftime <= lib.c_nl_mtime ->
				(* Cached lib is good, set up lookup into cached files. *)
				Some lib.c_nl_files;
			| _ ->
				(* Cached lib is outdated or doesn't exist yet, register build task. *)
				cs#add_task (new lib_build_task cs file ftime lib);
				None
			end;
		in
		(fun () ->
			let lut = init() in
			match lut with
			| Some lut ->
				let build path p =
					try Some (Hashtbl.find lut path)
					with Not_found -> None
				in
				com.load_extern_type <- List.map (fun (name,f) ->
					name,if name = lib#get_file_path then build else f
				) com.load_extern_type
			| None ->
				lib#load
		)
	end else
		(* Offline mode, just read library as usual. *)
		(fun () -> lib#load)

(* context *)

let get_cache com = match com.Common.cache with
	| None ->
		let sign = Define.get_signature com.defines in
		com.cs#get_context sign
	| Some cache ->
		cache

(* With `-D display-keep-dependents` (set on every completion, hover or diagnostics request by Compiler.process_actx,
   unless `-D display-keep-dependents-off` is given), a module that is
   typed again does not make the modules that depend on it be typed again: they are kept, and they still point to
   the types of the module, which are filled again in place (TypeloadModule.adopt). That is right as long as what
   the other modules can see of the module did not change. What they can see is told by an imprint taken when the
   module enters the cache: its types, their fields with their types, and the code of what gets inlined. When a
   module comes back with another imprint, every module that depends on it, directly or not, is typed again the
   next time it is needed. A module of the macro context always counts as changed, and for every module there is:
   its code runs, and what it gives to the types it builds cannot be told from here. *)
(* Set while the server types again, on its own, what a change made stale (Server) *)
let refreshing = ref false

(* Set while a request checks the whole project (the diagnostics of no file, in a server that keeps dependents): it
   types again what changed and what is stale, the way the refresh does, and gives way the same way when something
   else is asked (Compiler.process_actx sets it, Server clears it once the request is over) *)
let global_check = ref false

(* Set when the refresh, or a check of the whole project, gave way to a request: nothing of what it typed is kept *)
let refresh_interrupted = ref false

(* Raised by every module the refresh, or a check of the whole project, asks for once it gave way (Server.type_module) *)
exception Interrupted

(* Set when a type could not be filled in place (it is not what it was: a class that became an abstract), until the
   stale modules were typed again: they still point to the type that was there, and what is typed against them in
   the meantime would be told that a type is not itself. *)
let stale_unsafe = ref false

let keeps_dependents com =
	(Common.raw_defined com "display-keep-dependents" || Common.raw_defined com "display_keep_dependents")
	&& not (Common.raw_defined com "display-keep-dependents-off" || Common.raw_defined com "display_keep_dependents_off")

let last_imprint_text = ref ""
let imprint_texts : (path,string) Hashtbl.t = Hashtbl.create 0
let keep_log com = Common.raw_defined com "display-keep-dependents-log" || Common.raw_defined com "display_keep_dependents_log"

(* When what a module shows has changed, the modules that depend on it are stale: they are typed again, with new
   types, by the server while nothing is asked of it. Until then a request does not wait for that: it uses them as
   they are, and only types again, in place, the files it is asked about. What it tells of those files is right
   (they are typed against what the changed module shows now); what it tells from the other files (the members a
   completion proposes from a stale module) is what they were before the change, for a few seconds.
   Without the idle refresh nothing would ever make them right: a request types them again itself, as before. *)
let stale_reason = "what a dependency shows changed"
let stale_own_reason = "what it shows changed"

let is_stale_reason = function
	| Tainted s -> s = stale_reason || s = stale_own_reason
	| _ -> false

(* Set for each compilation by Compiler.process_actx: whether it is a completion, a hover or diagnostics *)
let display_request = ref false

let reads_stale com =
	keeps_dependents com && !display_request && not !refreshing && not !stale_unsafe
	&& not (Common.raw_defined com "display-no-idle-refresh" || Common.raw_defined com "display_no_idle_refresh")

let module_imprint m =
	let b = Buffer.create 4096 in
	let add s = Buffer.add_string b s; Buffer.add_char b '\n' in
	let pctx = print_context() in
	let st t = s_type pctx t in
	let always = ref false in
	(* (marks the compiler leaves once it knows what a compilation uses say nothing of the type) *)
	let meta ml = TPrinting.Printer.s_metadata (List.filter (fun (m,_,_) -> match m with
		| Meta.Used | Meta.DirectlyUsed | Meta.MaybeUsed | Meta.ValueUsed | Meta.HasUntyped -> false
		| _ -> true
	) ml) in
	let params tl = String.concat "," (List.map (fun tp -> tp.ttp_name ^ ":" ^ st tp.ttp_type ^ (match tp.ttp_default with None -> "" | Some t -> "=" ^ st t)) tl) in
	(* (a field made from a generic method for the types one caller gave: which ones there are tells who was typed
	   before, not what the module is) *)
	let rec field cf = if not (Meta.has Meta.GenericInstance cf.cf_meta) then begin
		(* (the flags past CfDefault are set while other modules are typed) *)
		add (Printf.sprintf "f %s %i %s <%s> %s %s" cf.cf_name (cf.cf_flags land 0xFFF) (s_kind cf.cf_kind) (params cf.cf_params) (st cf.cf_type) (meta cf.cf_meta));
		begin match cf.cf_kind with
		| Method MethInline | Var {v_read = AccInline} ->
			(match cf.cf_expr with Some e -> add (s_expr_pretty false "" false st e) | None -> ())
		| _ -> ()
		end;
		List.iter field cf.cf_overloads
	end in
	List.iter (function
		| TClassDecl c ->
			add (Printf.sprintf "class %s %i %s <%s> %s" (s_type_path c.cl_path) c.cl_flags (s_class_kind c.cl_kind) (params c.cl_params) (meta c.cl_meta));
			(match c.cl_super with Some (c,tl) -> add ("extends " ^ st (TInst(c,tl))) | None -> ());
			List.iter (fun (c,tl) -> add ("implements " ^ st (TInst(c,tl)))) c.cl_implements;
			(match c.cl_dynamic with Some t -> add ("dynamic " ^ st t) | None -> ());
			(match c.cl_array_access with Some t -> add ("array " ^ st t) | None -> ());
			(match c.cl_constructor with Some cf -> field cf | None -> ());
			List.iter field c.cl_ordered_fields;
			add "statics";
			List.iter field c.cl_ordered_statics
		| TEnumDecl e ->
			add (Printf.sprintf "enum %s <%s> %s %b" (s_type_path e.e_path) (params e.e_params) (meta e.e_meta) e.e_extern);
			List.iter (fun n ->
				let ef = PMap.find n e.e_constrs in
				add (Printf.sprintf "c %s %i <%s> %s %s" ef.ef_name ef.ef_index (params ef.ef_params) (st ef.ef_type) (meta ef.ef_meta))
			) e.e_names
		| TTypeDecl t ->
			add (Printf.sprintf "typedef %s <%s> %s %s" (s_type_path t.t_path) (params t.t_params) (st t.t_type) (meta t.t_meta))
		| TAbstractDecl a ->
			add (Printf.sprintf "abstract %s <%s> %s %s %b" (s_type_path a.a_path) (params a.a_params) (st a.a_this) (meta a.a_meta) a.a_enum);
			add ("from " ^ String.concat "," (List.map st a.a_from));
			add ("to " ^ String.concat "," (List.map st a.a_to));
			List.iter (fun (t,cf) -> add ("from field " ^ st t ^ " " ^ cf.cf_name)) a.a_from_field;
			List.iter (fun (t,cf) -> add ("to field " ^ st t ^ " " ^ cf.cf_name)) a.a_to_field
	) m.m_types;
	last_imprint_text := Buffer.contents b;
	if !always then None else Some (Digest.string (Buffer.contents b))

(* Every module that has [old] among what it depends on, directly or not, is typed again when it is next needed. *)
(* The modules to type again from nothing, with new types: see [taint_dependents] *)
let typed_afresh : (string * path,unit) Hashtbl.t = Hashtbl.create 0

(* The modules the request being cached typed, and did not take from the cache: they were typed against what the
   modules they depend on show now, so a change of what those show does not make them stale. Whether what they
   show changed in turn is told by their own imprint. *)
let typed_now : (string * path,unit) Hashtbl.t = Hashtbl.create 0
(* (emptied when a request starts: Server.process) *)

let taint_dependents cs old =
	(* By name and not by the module itself: a module that was kept while what it depends on was typed again still
	   names, among what it depends on, the module that was there before. *)
	let key m = (m.m_extra.m_sign,m.m_path) in
	let users = Hashtbl.create 0 in
	cs#iter_modules (fun m -> PMap.iter (fun _ m2 -> Hashtbl.add users (key m2) m) m.m_extra.m_deps);
	let seen = Hashtbl.create 0 in
	let rec loop k =
		List.iter (fun m ->
			if not (Hashtbl.mem seen (key m)) && not (Hashtbl.mem typed_now (key m)) then begin
				Hashtbl.add seen (key m) ();
				m.m_extra.m_cache_state <- MSBad (Tainted stale_reason);
				(* Every module that points to one of these is one of these: they are typed again the way they
				   always were, with types of their own, and nothing that is kept points to the old ones. Filling
				   the old types in place is for a module that is typed again alone. *)
				Hashtbl.replace typed_afresh (key m) ();
				loop (key m)
			end
		) (Hashtbl.find_all users k)
	in
	Hashtbl.add seen (key old) ();
	loop (key old);
	Hashtbl.length seen - 1

(* The imprint is taken once typing is over and before anything else is done to the types: what comes after (unused
   fields taken away, types given the name they have in the output) differs from a compilation to a request, and
   says nothing of what was written. *)
let taken_imprints : (int,Digest.t option * string) Hashtbl.t = Hashtbl.create 0

let rec take_imprints com =
	begin
		let cc = get_cache com in
		com.module_lut#iter (fun _ m ->
			match cc#find_module_opt m.m_path with
			| Some old when old == m -> ()
			| _ when m.m_extra.m_kind = MFake -> ()
			| _ ->
				let imprint = if com.is_macro_context then (last_imprint_text := ""; None) else (try module_imprint m with _ -> last_imprint_text := ""; None) in
				Hashtbl.replace taken_imprints m.m_id (imprint,if keep_log com then !last_imprint_text else "")
		);
		match com.get_macros() with
		| None -> ()
		| Some com -> take_imprints com
	end

(* Set when modules were marked to be typed again: the server types them while nothing is asked of it. *)
let refresh_wanted = ref false
(* (the file whose module changed last: the one the server asks itself the diagnostics of) *)
let refresh_file = ref ""

let changed_modules : (module_def * bool) list ref = ref []

let apply_changed_modules cs com =
	let l = !changed_modules in
	changed_modules := [];
	List.iter (fun (m,all) ->
		let n = if all then begin
			let n = ref 0 in
			cs#iter_modules (fun m2 -> if m2 != m then begin incr n; Hashtbl.replace typed_afresh (m2.m_extra.m_sign,m2.m_path) (); m2.m_extra.m_cache_state <- MSBad (Tainted "code that runs in macros changed") end);
			!n
		end else taint_dependents cs m in
		(* The module itself is typed once more, with them: it points to the types of the modules it depends
		   on, and when one of those depends on it too, that one is about to get new types. *)
		m.m_extra.m_cache_state <- MSBad (Tainted stale_own_reason);
		Hashtbl.replace typed_afresh (m.m_extra.m_sign,m.m_path) ();
		refresh_wanted := true;
		refresh_file := Path.UniqueKey.lazy_path m.m_extra.m_file;
		if keep_log com then prerr_endline (Printf.sprintf "[keep] %s: %i modules to type again" (s_type_path m.m_path) n)
	) l

let note_module cs com cc m =
	if not (keeps_dependents com) then begin
		(* A compilation keeps the imprint of what it typed, for the requests that come after it, and marks nothing:
		   it typed again what depends on a changed module, as it always does *)
		match Hashtbl.find_opt taken_imprints m.m_id with
		| Some (imprint,_) -> Hashtbl.remove taken_imprints m.m_id; ignore(cc#set_module_imprint m.m_path imprint)
		| None -> ()
	end else begin
		let old = cc#find_module_opt m.m_path in
		(match old with Some old when old == m -> () | _ -> Hashtbl.replace typed_now (m.m_extra.m_sign,m.m_path) ());
		(* (the module it takes the place of is not to be used any more by a module that still names it among what it
		   depends on, whatever it was marked with) *)
		(match old with Some old when old != m -> old.m_extra.m_cache_state <- MSBad (Tainted "replaced") | _ -> ());
		match old with
		| Some old when old == m -> ()
		| _ when not (Hashtbl.mem taken_imprints m.m_id) -> ()
		| _ ->
			let imprint,text = Hashtbl.find taken_imprints m.m_id in
			Hashtbl.remove taken_imprints m.m_id;
			last_imprint_text := text;
			let before = cc#set_module_imprint m.m_path imprint in
			let text_before = Hashtbl.find_opt imprint_texts m.m_path in
			if keep_log com then Hashtbl.replace imprint_texts m.m_path !last_imprint_text;
			match old,before with
			| Some old,Some before when imprint = None || imprint <> before ->
				(* Told once every module of the request is in the cache: marking the dependents now would mark, for
				   those that are still to be put there, the module that is about to be replaced. *)
				changed_modules := (m,imprint = None) :: !changed_modules;
				if keep_log com then begin
					prerr_endline (Printf.sprintf "[keep] %s shows something else" (s_type_path m.m_path));
					match text_before with
					| Some t1 ->
						let l1 = ExtString.String.nsplit t1 "\n" and l2 = ExtString.String.nsplit !last_imprint_text "\n" in
						let rec first l1 l2 = match l1,l2 with
							| a :: l1,b :: l2 when a = b -> first l1 l2
							| a :: _,b :: _ -> prerr_endline ("[keep]   was: " ^ a); prerr_endline ("[keep]   is:  " ^ b)
							| a :: _,[] -> prerr_endline ("[keep]   gone: " ^ a)
							| [],b :: _ -> prerr_endline ("[keep]   new: " ^ b)
							| [],[] -> prerr_endline "[keep]   (always counts as changed)"
						in
						first l1 l2
					| None -> ()
				end
			| _ -> ()
	end

(* `-D display-keep-dependents-check`: once a request is over, looks at every module of the cache and tells the types
   it names that are not the ones of the cache any more (a class of a module that was typed again since, or of one
   that never reached the cache). Nothing that is kept may point to such a type: this is what keeping the
   dependents has to guarantee, and what the tests of it ask after each request. *)
let check_kept cs (is_kept : (string * path) -> Obj.t -> bool) =
	let found = ref 0 in
	let told = Hashtbl.create 0 in
	let current m =
		m.m_extra.m_kind = MFake ||
		(match (cs#get_context m.m_extra.m_sign)#find_module_opt m.m_path with
		| Some m2 -> m2 == m
		| None -> false)
	in
	let holder = ref "" in
	(* (a type of a module that had an error and is not in the cache is right to be named, when it is the one the
	   module will be filled into the next time it is typed) *)
	let target what path m o =
		if not (current m) && not (is_kept (m.m_extra.m_sign,path) o) then begin
			incr found;
			let k = (!holder,path) in
			if not (Hashtbl.mem told k) && Hashtbl.length told < 12 then begin
				Hashtbl.add told k ();
				let state = match (cs#get_context m.m_extra.m_sign)#find_module_opt m.m_path with
					| None -> "its module is not in the cache"
					| Some _ -> "its module was typed again since"
				in
				prerr_endline (Printf.sprintf "[check] %s names %s %s: %s" !holder what (s_type_path path) state)
			end
		end
	in
	let rec t depth ty = if depth < 6 then match ty with
		| TMono r -> (match r.tm_type with Some ty -> t depth ty | None -> ())
		| TInst(c,tl) ->
			(match c.cl_kind with KTypeParameter _ | KExpr _ -> () | _ -> target "the class" c.cl_path c.cl_module (Obj.repr c));
			List.iter (t (depth + 1)) tl
		| TEnum(e,tl) -> target "the enum" e.e_path e.e_module (Obj.repr e); List.iter (t (depth + 1)) tl
		| TType(td,tl) -> target "the typedef" td.t_path td.t_module (Obj.repr td); List.iter (t (depth + 1)) tl
		| TAbstract(a,tl) -> target "the abstract" a.a_path a.a_module (Obj.repr a); List.iter (t (depth + 1)) tl
		| TFun(args,ret) -> List.iter (fun (_,_,ty) -> t (depth + 1) ty) args; t (depth + 1) ret
		| TAnon an -> PMap.iter (fun _ cf -> t (depth + 2) cf.cf_type) an.a_fields
		| TDynamic (Some ty) -> t (depth + 1) ty
		| TDynamic None | TLazy _ -> ()
	in
	cs#iter_modules (fun m ->
		match m.m_extra.m_cache_state with
		| MSBad _ -> ()
		| _ ->
			holder := s_type_path m.m_path;
			List.iter (function
				| TClassDecl c ->
					(match c.cl_super with Some (c2,tl) -> t 0 (TInst(c2,tl)) | None -> ());
					List.iter (fun (c2,tl) -> t 0 (TInst(c2,tl))) c.cl_implements;
					let field cf = t 0 cf.cf_type in
					List.iter field c.cl_ordered_fields;
					List.iter field c.cl_ordered_statics;
					(match c.cl_constructor with Some cf -> field cf | None -> ())
				| TEnumDecl e -> PMap.iter (fun _ ef -> t 0 ef.ef_type) e.e_constrs
				| TTypeDecl td -> t 0 td.t_type
				| TAbstractDecl a -> t 0 a.a_this; List.iter (t 0) a.a_from; List.iter (t 0) a.a_to
			) m.m_types
	);
	if !found > 0 then prerr_endline (Printf.sprintf "[check] %i names of a type that is not the one of the cache" !found)

(* A stale module that a request typed again in place, because it was asked about it, is still one the server has
   to type again with the others, with new types: it stays marked. *)
let keep_stale com m =
	if reads_stale com && Hashtbl.mem typed_afresh (m.m_extra.m_sign,m.m_path) then
		m.m_extra.m_cache_state <- MSBad (Tainted stale_reason)

(* Whether the request being handled got as far as leaving modules in the cache *)
let cached_by_request = ref false

let rec cache_context cs com =
	cached_by_request := true;
	let cc = get_cache com in
	let sign = Define.get_signature com.defines in
	let cache_module m =
		(* If we have a signature mismatch, look-up cache for module. Physical equality check is fine as a heueristic. *)
		let cc = if m.m_extra.m_sign == sign then cc else cs#get_context m.m_extra.m_sign in
		note_module cs com cc m;
		cc#cache_module m.m_path m;
		keep_stale com m
	in
	List.iter cache_module com.modules;
	(match com.get_macros() with
	| None -> ()
	| Some com -> cache_context cs com);
	apply_changed_modules cs com

(*
	Like cache_context, for a compilation that had errors: caches the modules [keep] accepts and returns
	how many there are. This looks at every module that was loaded, because com.modules is only filled
	once typing has succeeded.
*)
let rec cache_context_partially cs com keep =
	cached_by_request := true;
	let cc = get_cache com in
	let sign = Define.get_signature com.defines in
	let num = ref 0 in
	com.module_lut#iter (fun _ m ->
		if keep m then begin
			let cc = if m.m_extra.m_sign == sign then cc else cs#get_context m.m_extra.m_sign in
			note_module cs com cc m;
			cc#cache_module m.m_path m;
			keep_stale com m;
			incr num
		end else if keeps_dependents com then begin
			(* A module that has errors is not cached, but what it shows now is what its dependents are typed
			   against: when that changed, they are stale, and the next check of the whole project types them *)
			let cc = if m.m_extra.m_sign == sign then cc else cs#get_context m.m_extra.m_sign in
			note_module cs com cc m
		end
	);
	let n = !num + (match com.get_macros() with
	| None -> 0
	| Some com -> cache_context_partially cs com keep) in
	apply_changed_modules cs com;
	n

let maybe_add_context_sign cs com desc =
	let sign = Define.get_signature com.defines in
	ignore(cs#add_info sign desc com.platform com.class_path com.defines)

let lock_signature com name =
	let cs = com.cs in
	maybe_add_context_sign cs com name;
	com.cache <- Some (get_cache com)