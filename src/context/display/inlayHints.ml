open Globals
open Type
open Common

(*
	What the code of one file leaves unwritten, told from the typed code: the type of a local
	or of an argument, the type a function returns, the name of the argument a value is given
	to. The client asks for it once for a file, in place of one hover for each of them, and
	chooses which ones it shows and where.
*)

type hint =
	(* A local variable or an argument: where its name is, its name, its type *)
	| HVariable of pos * string * t
	(* A function: where it starts (the name of a method, the start of a function written in an expression), what it returns *)
	| HReturn of pos * t
	(* A value given to a call: where it is, the name of the argument it is given to, its own type *)
	| HArgument of pos * string * t

(*
	Whether a type can be written by its name alone in a module: the client writes the others
	with their package. The imports of the module are read again for that, with the ones of
	the import.hx files above it: nothing is kept of them once a module is typed.
*)
let import_status (tctx : Typecore.typer) m =
	let open Typecore in
	let open CompletionItem in
	let ctx = TypeloadModule.create_typer_context_for_module tctx m in
	begin try
		let _,_,_,decls = TypeloadParse.parse_module' ctx.com m.m_path null_pos in
		let decls = TypeloadModule.ModuleLevel.handle_import_hx ctx m decls null_pos in
		let context_init = new TypeloadFields.context_init in
		List.iter (fun (d,p) ->
			try
				match d with
				| Ast.EImport(path,mode) -> ImportHandling.init_import ctx context_init path mode p
				| Ast.EUsing path -> ImportHandling.init_using ctx context_init path p
				| _ -> ()
			with Error.Error _ | Not_found ->
				()
		) decls;
		context_init#run
	with Error.Error _ | Not_found | Parser.Error _ | Lexer.Error _ ->
		()
	end;
	let known = Hashtbl.create 0 in
	(fun path ->
		try
			Hashtbl.find known path
		with Not_found ->
			let named mt = snd (t_infos mt).mt_path = snd path in
			let status = try
				let mt = try
					List.find named m.m_types
				with Not_found ->
					fst (List.find (fun (mt,_) -> named mt) ctx.m.module_imports)
				in
				if (t_infos mt).mt_path = path then ImportStatus.Imported else ImportStatus.Shadowed
			with Not_found ->
				if fst path = [] || fst path = fst m.m_path || List.exists (fun (pack,_) -> pack = fst path) ctx.m.wildcard_packages then
					ImportStatus.Imported
				else
					ImportStatus.Unimported
			in
			Hashtbl.add known path status;
			status
	)

let collect (tctx : Typecore.typer) file =
	let com = tctx.Typecore.com in
	let file_key = com.file_keys#get file in
	let files = Hashtbl.create 0 in
	let in_file p =
		p <> null_pos && begin
			try
				Hashtbl.find files p.pfile
			with Not_found ->
				let b = com.file_keys#get p.pfile = file_key in
				Hashtbl.add files p.pfile b;
				b
		end
	in
	let hints = ref [] in
	(* The same code is met twice when the macro context is the context itself *)
	let known = Hashtbl.create 0 in
	let add p h =
		if in_file p then begin
			let key = (p.pmin,p.pmax,(match h with HVariable _ -> 0 | HReturn _ -> 1 | HArgument _ -> 2)) in
			if not (Hashtbl.mem known key) then begin
				Hashtbl.add known key true;
				hints := h :: !hints
			end
		end
	in
	let var_decl v = match v.v_kind with
		| VUser _ -> add v.v_pos (HVariable(v.v_pos,v.v_name,v.v_type))
		| _ -> ()
	in
	(* The values written after `after` are the ones of the call: a value the compiler adds (the
	   object of a method of an abstract, an argument left out) sits before, or nowhere.
	   `before` is where the call ends: a value that ends there is not between parentheses, it is
	   the one of an assignment to a property, or the right side of an operator. *)
	let arguments after before args el =
		let rec loop args el = match args,el with
			| (name,_,_) :: args,e :: el ->
				if name <> "" && e.epos.pmin >= after && e.epos.pmax > e.epos.pmin && e.epos.pmax < before then
					add e.epos (HArgument(e.epos,name,e.etype));
				loop args el
			| _ ->
				()
		in
		loop args el
	in
	let rec loop e = match e.eexpr with
		| TVar(v,eo) ->
			var_decl v;
			Option.may loop eo
		| TFor(v,e1,e2) ->
			var_decl v;
			loop e1;
			loop e2
		| TTry(e1,catches) ->
			loop e1;
			List.iter (fun (v,e) -> var_decl v; loop e) catches
		| TFunction tf ->
			add e.epos (HReturn(e.epos,tf.tf_type));
			func tf
		| TCall(e1,el) ->
			loop e1;
			begin match follow e1.etype with
				| TFun(args,_) -> arguments e1.epos.pmax e.epos.pmax args el
				| _ -> ()
			end;
			List.iter loop el
		| TNew(c,_,el) ->
			begin try
				match follow (get_constructor c).cf_type with
				| TFun(args,_) -> arguments (e.epos.pmin + 1) e.epos.pmax args el
				| _ -> ()
			with Not_found ->
				()
			end;
			List.iter loop el
		| _ ->
			Type.iter loop e
	and func tf =
		List.iter (fun (v,eo) -> var_decl v; Option.may loop eo) tf.tf_args;
		loop tf.tf_expr
	in
	let field cf =
		let rec field cf =
			if not (Meta.has Meta.CompilerGenerated cf.cf_meta) then begin
				let _ = follow cf.cf_type in
				match cf.cf_expr with
				| Some {eexpr = TFunction tf} ->
					add cf.cf_name_pos (HReturn(cf.cf_name_pos,tf.tf_type));
					func tf
				| Some e ->
					loop e
				| None ->
					()
			end;
			List.iter field cf.cf_overloads
		in
		field cf
	in
	let display_module = ref None in
	let decl = function
		| TClassDecl c when in_file c.cl_name_pos ->
			if !display_module = None then display_module := Some c.cl_module;
			Option.may field c.cl_constructor;
			List.iter field c.cl_ordered_fields;
			List.iter field c.cl_ordered_statics;
			Option.may loop c.cl_init
		| _ ->
			()
	in
	(* Only the types of the file's own module: a module kept from the cache may hold code of this file too (what it
	   inlined from it), typed for a compilation and not the way this request types the file *)
	let of_file t = Path.UniqueKey.lazy_key (t_infos t).mt_module.m_extra.m_file = file_key in
	let rec all com =
		List.iter (fun t -> if of_file t then decl t) com.types;
		Option.may all (com.get_macros())
	in
	all com;
	!hints,!display_module

let json_of_hints tctx (hints,display_module) =
	let open Json in
	let ctx = Genjson.create_context Genjson.GMFull in
	let status = match display_module with
		| Some m -> import_status tctx m
		| None -> (fun _ -> CompletionItem.ImportStatus.Unimported)
	in
	let json_of_type t =
		CompletionItem.CompletionType.to_json ctx (CompletionItem.CompletionType.from_type status t)
	in
	let pos_of = function HVariable(p,_,_) | HReturn(p,_) | HArgument(p,_,_) -> p in
	let hints = List.sort (fun h1 h2 -> compare (pos_of h1).pmin (pos_of h2).pmin) hints in
	JArray (List.map (fun h ->
		let kind,p,name,t = match h with
			| HVariable(p,name,t) -> "variable",p,Some name,t
			| HReturn(p,t) -> "return",p,None,t
			| HArgument(p,name,t) -> "argument",p,Some name,t
		in
		JObject ([
			"kind",JString kind;
			"range",Genjson.generate_pos_as_range p;
		] @ (match name with Some name -> ["name",JString name] | None -> []) @ [
			"type",json_of_type t;
		])
	) hints)
