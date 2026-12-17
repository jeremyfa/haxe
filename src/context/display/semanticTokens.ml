open Globals
open Type
open Common

(*
	What the names written in one file are, told from the typed code: a local or an argument,
	a field or a method, a type and which kind of type. The client asks for it to color the
	names of a file by meaning.

	A token tells the position the name is expected at, and the name itself: what is typed
	does not always sit where it was written (code made by a macro, accessors of a property),
	so the client keeps a token only where the text reads that name.
*)

type token = {
	t_pos : pos;
	t_name : string;
	t_kind : string;
	t_modifiers : string list;
	(* The position is the one of a whole type path, the name is somewhere in it *)
	t_in_path : bool;
}

let collect (tctx : Typecore.typer) file =
	let com = tctx.Typecore.com in
	let file_key = com.file_keys#get file in
	let files = Hashtbl.create 0 in
	let in_file p =
		p <> null_pos && p.pmax > p.pmin && begin
			try
				Hashtbl.find files p.pfile
			with Not_found ->
				let b = com.file_keys#get p.pfile = file_key in
				Hashtbl.add files p.pfile b;
				b
		end
	in
	let tokens = ref [] in
	let known = Hashtbl.create 0 in
	let add ?(modifiers=[]) ?(in_path=false) p name kind =
		if in_file p && name <> "" then begin
			let key = (p.pmin,p.pmax,name) in
			if not (Hashtbl.mem known key) then begin
				Hashtbl.add known key true;
				tokens := { t_pos = p; t_name = name; t_kind = kind; t_modifiers = modifiers; t_in_path = in_path } :: !tokens
			end
		end
	in
	let kind_of_class c = match c.cl_kind with
		| KTypeParameter _ -> "typeParameter"
		| _ -> if has_class_flag c CInterface then "interface" else "class"
	in
	let kind_of_abstract a = if a.a_enum then "enumAbstract" else "abstract" in
	let kind_of_module_type = function
		| TClassDecl c -> kind_of_class c
		| TEnumDecl _ -> "enum"
		| TTypeDecl _ -> "typedef"
		| TAbstractDecl a -> kind_of_abstract a
	in
	(* What a type annotation points to is known by the position of the name it declares *)
	let declared = Hashtbl.create 0 in
	let declare_type p name kind = if p <> null_pos then Hashtbl.replace declared p (name,kind) in
	let type_params params =
		List.iter (fun ttp -> match follow ttp.ttp_type with
			| TInst(({cl_kind = KTypeParameter _} as c),_) ->
				declare_type c.cl_name_pos ttp.ttp_name "typeParameter";
				add ~modifiers:["declaration"] c.cl_name_pos ttp.ttp_name "typeParameter"
			| _ -> ()
		) params
	in
	let field_kind cf = match cf.cf_kind with
		| Method MethMacro -> "macro"
		| Method _ -> "method"
		| Var _ -> if has_class_field_flag cf CfEnum then "enumMember" else "property"
	in
	let field_modifiers is_static cf =
		let l = if is_static && not (has_class_field_flag cf CfImpl) && not (has_class_field_flag cf CfEnum) then ["static"] else [] in
		match cf.cf_kind with
		| Var _ when has_class_field_flag cf CfFinal -> "readonly" :: l
		| _ -> l
	in
	let field_reference is_static cf p =
		let name = cf.cf_name in
		add ~modifiers:(field_modifiers is_static cf) (patch_string_pos p name) name (field_kind cf);
		(* A property read or written through its accessor: the text names the property *)
		let l = String.length name in
		if l > 4 && (String.sub name 0 4 = "get_" || String.sub name 0 4 = "set_") then begin
			let name = String.sub name 4 (l - 4) in
			add ~modifiers:(if is_static && not (has_class_field_flag cf CfImpl) then ["static"] else []) (patch_string_pos p name) name "property"
		end
	in
	let var_kind v = match v.v_kind with
		| VUser TVOArgument -> Some "parameter"
		| VUser TVOLocalFunction -> Some "function"
		| VUser _ -> Some "variable"
		| _ -> None
	in
	let var_token declaration v p = match var_kind v with
		| None -> ()
		| Some kind ->
			let l = if has_var_flag v VFinal then ["readonly"] else [] in
			let l = if declaration then "declaration" :: l else l in
			add ~modifiers:l p v.v_name kind
	in
	let var_decl v = var_token true v v.v_pos in
	let rec loop e = match e.eexpr with
		| TField(e1,fa) ->
			loop e1;
			begin match fa with
				| FStatic(_,cf) -> field_reference true cf e.epos
				| FInstance(_,_,cf) | FClosure(_,cf) | FAnon cf -> field_reference false cf e.epos
				| FEnum(_,ef) -> add (patch_string_pos e.epos ef.ef_name) ef.ef_name "enumMember"
				| FDynamic _ -> ()
			end
		| TTypeExpr mt ->
			let name = snd (t_infos mt).mt_path in
			add (patch_string_pos e.epos name) name (kind_of_module_type mt)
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
			List.iter (fun (v,eo) -> var_decl v; Option.may loop eo) tf.tf_args;
			loop tf.tf_expr
		| TLocal v ->
			var_token false v e.epos
		| _ ->
			Type.iter loop e
	in
	let modules = ref [] in
	let check_module m = if not (List.memq m !modules) then modules := m :: !modules in
	let field is_static cf =
		let rec field cf =
			if not (Meta.has Meta.CompilerGenerated cf.cf_meta) then begin
				if cf.cf_name <> "new" then
					add ~modifiers:("declaration" :: field_modifiers is_static cf) cf.cf_name_pos cf.cf_name (field_kind cf);
				type_params cf.cf_params;
				let _ = follow cf.cf_type in
				Option.may loop cf.cf_expr
			end;
			List.iter field cf.cf_overloads
		in
		field cf
	in
	let anon_fields t = match follow t with
		| TAnon an ->
			PMap.iter (fun _ cf -> add ~modifiers:["declaration"] cf.cf_name_pos cf.cf_name (field_kind cf)) an.a_fields
		| _ -> ()
	in
	let decl mt =
		let infos = t_infos mt in
		declare_type infos.mt_name_pos (snd infos.mt_path) (kind_of_module_type mt);
		if in_file infos.mt_name_pos then begin
			check_module infos.mt_module;
			match mt with
			| TClassDecl c ->
				begin match c.cl_kind with
					| KAbstractImpl _ -> ()
					| _ ->
						add ~modifiers:["declaration"] c.cl_name_pos (snd c.cl_path) (kind_of_class c);
						type_params c.cl_params
				end;
				Option.may (field false) c.cl_constructor;
				List.iter (field false) c.cl_ordered_fields;
				List.iter (field true) c.cl_ordered_statics;
				Option.may loop c.cl_init
			| TEnumDecl en ->
				add ~modifiers:["declaration"] en.e_name_pos (snd en.e_path) "enum";
				type_params en.e_params;
				PMap.iter (fun _ ef ->
					add ~modifiers:["declaration"] ef.ef_name_pos ef.ef_name "enumMember";
					type_params ef.ef_params
				) en.e_constrs
			| TTypeDecl td ->
				add ~modifiers:["declaration"] td.t_name_pos (snd td.t_path) "typedef";
				type_params td.t_params;
				anon_fields td.t_type
			| TAbstractDecl a ->
				add ~modifiers:["declaration"] a.a_name_pos (snd a.a_path) (kind_of_abstract a);
				type_params a.a_params
		end
	in
	(* Only the types of the file's own module: a module kept from the cache may hold code of this file too (what it
	   inlined from it), typed for a compilation and not the way this request types the file *)
	let of_file t = Path.UniqueKey.lazy_key (t_infos t).mt_module.m_extra.m_file = file_key in
	let rec all com =
		(* (every type is declared all the same: an annotation of the file names types of other files, and of the
		   standard library, whose kind is told from there) *)
		List.iter (fun t -> if of_file t then decl t else begin
			let infos = t_infos t in
			declare_type infos.mt_name_pos (snd infos.mt_path) (kind_of_module_type t)
		end) com.types;
		Option.may all (com.get_macros())
	in
	all com;
	(* The types named by the annotations of the file *)
	List.iter (fun m ->
		List.iter (fun (p,pn) ->
			try
				let name,kind = Hashtbl.find declared pn in
				add ~in_path:true p name kind
			with Not_found ->
				()
		) m.m_extra.m_display.m_type_hints
	) !modules;
	!tokens

(*
	One token is a row, to keep the answer small for a long file:
	[start line, start character, end line, end character, name, kind, modifiers, in a path]
*)
let json_of_tokens tokens =
	let open Json in
	let tokens = List.sort (fun t1 t2 -> compare (t1.t_pos.pmin,t1.t_pos.pmax) (t2.t_pos.pmin,t2.t_pos.pmax)) tokens in
	JArray (List.map (fun t ->
		let l1,c1,l2,c2 = Lexer.get_pos_coords t.t_pos in
		JArray [
			JInt (l1 - 1);
			JInt (c1 - 1);
			JInt (l2 - 1);
			JInt (c2 - 1);
			JString t.t_name;
			JString t.t_kind;
			JArray (List.map (fun s -> JString s) t.t_modifiers);
			JBool t.t_in_path;
		]
	) tokens)
