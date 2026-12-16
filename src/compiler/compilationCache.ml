open Globals
open Ast
open Json
open Type
open Define

type cached_file = {
	c_file_path : string;
	c_time : float;
	c_package : string list;
	c_decls : type_decl list;
	(* The function bodies taken out of c_decls to save memory, serialized (see strip_bodies). *)
	c_bodies : string option;
	mutable c_module_name : string option;
	mutable c_pdi : Parser.parser_display_information;
}

type cached_directory = {
	c_path : string;
	mutable c_mtime : float;
}

type cached_native_lib = {
	c_nl_mtime : float;
	c_nl_files : (path,Ast.package) Hashtbl.t;
}

(* Calls [g] on the body of every function of the declarations, always in the same order, and puts what it
   returns in its place. *)
let map_bodies g decls =
	let func f = match f.f_expr with
		| Some e -> { f with f_expr = Some (g e) }
		| None -> f
	in
	let field cff = match cff.cff_kind with
		| FFun f -> { cff with cff_kind = FFun (func f) }
		| _ -> cff
	in
	List.map (fun (d,p) -> match d with
		| EClass c -> EClass { c with d_data = List.map field c.d_data },p
		| EAbstract a -> EAbstract { a with d_data = List.map field a.d_data },p
		| EStatic ({ d_data = FFun f } as s) -> EStatic { s with d_data = FFun (func f) },p
		| _ -> d,p
	) decls

(* The function bodies take a large part of the memory of the parsed files, and are only needed again to type
   the module, which is in the cache already when they are taken out. Serialized, they take a few times less
   memory, which the collector doesn't have to go through. They come back as they were: parsing the file again
   would not give the same thing if it was parsed from another text, or at another display position. *)
let strip_bodies decls =
	let bodies = DynArray.create () in
	let decls = map_bodies (fun ((_,p) as e) -> DynArray.add bodies e; (EBlock [],p)) decls in
	decls,Marshal.to_string (DynArray.to_array bodies) []

let restore_bodies decls s =
	let bodies : expr array = Marshal.from_string s 0 in
	let i = ref 0 in
	map_bodies (fun _ -> let e = bodies.(!i) in incr i; e) decls

(* The declarations of a cached file, with their function bodies. *)
let decls_of cfile = match cfile.c_bodies with
	| None -> cfile.c_decls
	| Some s -> restore_bodies cfile.c_decls s

class context_cache (index : int) = object(self)
	val files : (Path.UniqueKey.t,cached_file) Hashtbl.t = Hashtbl.create 0
	val modules : (path,module_def) Hashtbl.t = Hashtbl.create 0
	val removed_files = Hashtbl.create 0
	val mutable json = JNull
	(* What was told last from the typed code of a file (its semantic tokens, its inlay hints): the key of the
	   request (the file and the texts it came with), each answer by its name, and the files that were read to
	   type it with their times. The tokens and the hints of a text are asked one after the other, and typing the
	   file for each of them types everything that depends on it twice. *)
	val mutable report_answers : (string * (string * Json.t) list * (string * float) list) option = None

	method find_report_answer key name =
		match report_answers with
		| Some (k,answers,files) when k = key ->
			let unchanged (file,time) = (try Extc.filetime file with _ -> 0.) = time in
			if List.for_all unchanged files then List.assoc_opt name answers
			else begin
				report_answers <- None;
				None
			end
		| _ ->
			None

	method store_report_answers key answers files =
		report_answers <- Some (key,answers,files)

	method drop_report_answers =
		report_answers <- None
	val mutable initialized = false

	(* files *)

	method find_file key =
		Hashtbl.find files key

	(* The text a file was last parsed from, when it came with a request and not from the disk. A request that
	   comes with another text of the file finds here that what the cache holds of it is of another text. *)
	val file_sources : (Path.UniqueKey.t,Digest.t) Hashtbl.t = Hashtbl.create 0

	method set_file_source key (text : string option) =
		match text with
		| Some s -> Hashtbl.replace file_sources key (Digest.string s)
		| None -> Hashtbl.remove file_sources key

	method file_source_differs key (text : string) =
		let d = Digest.string text in
		match Hashtbl.find_opt file_sources key with
		| Some d2 -> d2 <> d
		| None -> (try Digest.file (Path.UniqueKey.to_string key) <> d with _ -> true)

	method cache_file key path time data pdi =
		Hashtbl.replace files key { c_file_path = path; c_time = time; c_package = fst data; c_decls = snd data; c_bodies = None; c_module_name = None; c_pdi = pdi }

	(* Takes the function bodies out of a parsed file whose module is typed in this context. Returns true if
	   it did. *)
	method strip_file key keep =
		match Hashtbl.find_opt files key with
		| Some f when f.c_bodies = None && f.c_file_path <> keep ->
			let module_name = match f.c_module_name with
				| Some name -> name
				| None -> Path.module_name_of_file f.c_file_path
			in
			if Hashtbl.mem modules (f.c_package,module_name) then begin
				begin match (try Some (strip_bodies f.c_decls) with _ -> None) with
				| Some (decls,bodies) ->
					Hashtbl.replace files key { f with c_decls = decls; c_bodies = Some bodies };
					true
				| None ->
					false
				end
			end else
				false
		| _ ->
			false

	(* Puts the function bodies of a file back, and returns it. *)
	method unstrip_file key f =
		match f.c_bodies with
		| None -> f
		| Some _ ->
			let f = { f with c_decls = decls_of f; c_bodies = None } in
			Hashtbl.replace files key f;
			f

	method remove_file key =
		try
			let f = Hashtbl.find files key in
			Hashtbl.remove files key;
			Hashtbl.replace removed_files key f.c_file_path
		with Not_found -> ()

	(* Like remove_file, but doesn't keep track of the file *)
	method remove_file_for_real key =
		Hashtbl.remove files key

	(* modules *)

	(* Forgets the modules, and keeps the parsed files. *)
	method clear_modules =
		report_answers <- None;
		Hashtbl.clear modules;
		Hashtbl.clear removed_files

	method find_module path =
		Hashtbl.find modules path

	method find_module_opt path =
		Hashtbl.find_opt modules path

	method cache_module path value =
		Hashtbl.replace modules path value

	(* What each module showed to the others when it entered the cache (CommonCache.module_imprint): Some None for
	   a module that always counts as changed. Gives back what was there. *)
	val module_imprints : (path,Digest.t option) Hashtbl.t = Hashtbl.create 0

	method get_module_imprints = module_imprints

	method set_module_imprint path (imprint : Digest.t option) =
		let before = Hashtbl.find_opt module_imprints path in
		Hashtbl.replace module_imprints path imprint;
		before

	(* initialization *)

	method is_initialized = initialized
	method set_initialized value = initialized <- value

	method get_index = index
	method get_files = files
	method get_modules = modules
	method get_removed_files = removed_files

	method get_json = json
	method set_json j = json <- j

(* Pointers for memory inspection. *)
	method get_pointers : unit array =
		[|Obj.magic files;Obj.magic modules|]
end

let create_directory path mtime = {
	c_path = path;
	c_mtime = mtime;
}

class virtual server_task (id : string list) (priority : int) = object(self)
	method private virtual execute : unit

	method run : unit =
		let t = Timer.timer ("server" :: "task" :: id) in
		Std.finally t (fun () -> self#execute) ()

	method get_priority = priority
	method get_id = id
end

class arbitrary_task (id : string list) (priority : int) (f : unit -> unit) = object(self)
	inherit server_task id priority

	method private execute =
		f ()
end

class cache = object(self)
	val contexts : (string,context_cache) Hashtbl.t = Hashtbl.create 0
	val mutable context_list = []
	val haxelib : (string list, string list) Hashtbl.t = Hashtbl.create 0
	val directories : (string, cached_directory list) Hashtbl.t = Hashtbl.create 0
	val native_libs : (string,cached_native_lib) Hashtbl.t = Hashtbl.create 0
	val mutable request_states : (module_def * module_cache_state) list = []
	val mutable tasks : (server_task PriorityQueue.t) = PriorityQueue.Empty

	method clear =
		Hashtbl.clear contexts;
		context_list <- [];
		Hashtbl.clear haxelib;
		Hashtbl.clear directories;
		Hashtbl.clear native_libs;
		tasks <- PriorityQueue.Empty

	(* Like clear, but preserves the file parse cache and directory cache within each context. *)
	method soft_clear =
		Hashtbl.iter (fun _ cc -> cc#clear_modules) contexts;
		Hashtbl.clear haxelib;
		Hashtbl.clear native_libs;
		tasks <- PriorityQueue.Empty

	(* contexts *)

	method get_context sign =
		try
			Hashtbl.find contexts sign
		with Not_found ->
			let cache = new context_cache (Hashtbl.length contexts) in
			context_list <- cache :: context_list;
			Hashtbl.add contexts sign cache;
			cache

	method add_info sign desc platform class_path defines =
		let cc = self#get_context sign in
		let jo = JObject [
			"index",JInt cc#get_index;
			"desc",JString desc;
			"platform",JString (platform_name platform);
			"classPaths",JArray (List.map (fun s -> JString s) class_path);
			"signature",JString (Digest.to_hex sign);
			"defines",JArray (PMap.foldi (fun k v acc -> JObject [
				"key",JString k;
				"value",JString v;
			] :: acc) defines.values []);
		] in
		cc#set_json jo;
		cc#get_index

	method get_contexts = context_list

	(* files *)

	method remove_files file =
		Hashtbl.iter (fun _ cc-> cc#remove_file file) contexts

	method get_context_files signs =
		Hashtbl.fold (fun sign cc acc ->
			if List.mem sign signs then Hashtbl.fold (fun file cfile acc -> (file,cfile) :: acc) cc#get_files acc
			else acc
		) contexts []

	method get_files =
		Hashtbl.fold (fun sign cc acc ->
			Hashtbl.fold (fun file cfile acc -> (sign,file,cfile) :: acc) cc#get_files acc
		) contexts []

	(* modules *)

	method iter_modules f =
		Hashtbl.iter (fun _ cc ->
			Hashtbl.iter (fun _ m ->
				f m
			) cc#get_modules
		) contexts

	method get_modules =
		Hashtbl.fold (fun _ cc acc ->
			Hashtbl.fold (fun _ m acc ->
				m :: acc
			) cc#get_modules acc
		) contexts []

	method taint_modules file_key reason =
		Hashtbl.iter (fun _ cc -> cc#drop_report_answers) contexts;
		self#taint_modules_of_file file_key reason

	method private taint_modules_of_file file_key reason =
		Hashtbl.iter (fun _ cc ->
			Hashtbl.iter (fun _ m ->
				if Path.UniqueKey.lazy_key m.m_extra.m_file = file_key then m.m_extra.m_cache_state <- MSBad (Tainted reason)
			) cc#get_modules
		) contexts

	(* Taints the modules of a file for the request being handled only. A request that types a file again whatever
	   the cache holds of it (a typed code report) must not leave the cache worse than it found it: a tainted module
	   stays bad, and so does every module that depends on it, until something fills the cache again. The states are
	   kept here and given back by [restore_request_taint] once the request is over. A module given back its good
	   state is checked again by the next request, so one that really changed is still found. *)
	method taint_modules_for_request file_key reason =
		if request_states = [] then
			self#iter_modules (fun m -> request_states <- (m,m.m_extra.m_cache_state) :: request_states);
		self#taint_modules_of_file file_key reason

	method restore_request_taint =
		List.iter (fun (m,state) -> m.m_extra.m_cache_state <- state) request_states;
		request_states <- []

	(* haxelibs *)

	method find_haxelib key =
		Hashtbl.find haxelib key

	method cache_haxelib key value =
		Hashtbl.replace haxelib key value

	(* directories *)

	method find_directories key =
		Hashtbl.find directories key

	method add_directories key value =
		Hashtbl.replace directories key value

	method remove_directory key value =
		try
			let current = self#find_directories key in
			Hashtbl.replace directories key (List.filter (fun dir -> dir.c_path <> value) current);
		with Not_found ->
			()

	method has_directory key value =
		try
			List.exists (fun dir -> dir.c_path = value) (self#find_directories key)
		with Not_found ->
			false

	method add_directory key value =
		try
			let current = self#find_directories key in
			self#add_directories key (value :: current)
		with Not_found ->
			self#add_directories key [value]

	method clear_directories key =
		Hashtbl.remove directories key

	(* native lib *)

	method add_native_lib key files timestamp =
		Hashtbl.replace native_libs key { c_nl_files = files; c_nl_mtime = timestamp }

	method get_native_lib key =
		try Some (Hashtbl.find native_libs key)
		with Not_found -> None

	(* tasks *)

	method add_task (task : server_task) : unit =
		tasks <- PriorityQueue.insert tasks task#get_priority task

	method count_tasks =
		PriorityQueue.fold tasks (fun n _ _ -> n + 1) 0

	method has_task =
		not (PriorityQueue.is_empty tasks)

	method get_task =
		let (_,task,queue) = PriorityQueue.extract tasks in
		tasks <- queue;
		task

	method run_tasks recursive f =
		let rec loop acc =
			let current = tasks in
			tasks <- Empty;
			let f (ran_task,acc) prio task =
				if f task then begin
					task#run;
					(true,acc)
				end else
					ran_task,PriorityQueue.insert acc prio task
			in
			let ran_task,folded = PriorityQueue.fold current f (false,acc) in
			if recursive && ran_task then loop folded
			else folded
		in
		tasks <- PriorityQueue.merge tasks (loop PriorityQueue.Empty);

	(* Pointers for memory inspection. *)
	method get_pointers : unit array =
		[|Obj.magic contexts;Obj.magic haxelib;Obj.magic directories;Obj.magic native_libs|]

end

type t = cache

type context_options =
	| NormalContext
	| MacroContext
	| NormalAndMacroContext

let get_module_name_of_cfile file cfile = match cfile.c_module_name with
	| None ->
		let name = Path.module_name_of_file file in
		cfile.c_module_name <- Some name;
		name
	| Some name ->
		name