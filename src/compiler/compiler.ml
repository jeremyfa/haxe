open Globals
open Common
open CompilationContext

let run_or_diagnose ctx f =
	let com = ctx.com in
	let handle_diagnostics ?(depth = 0) msg kind =
		ctx.has_error <- true;
		(* (told to who watches the server: the client only gets what is in the files it asked about) *)
		List.iter (fun (s,p) -> ServerMessage.message (Printf.sprintf "Typing stopped: %s (%s:%i)" s p.pfile p.pmin)) (Globals.extract_located msg);
		add_diagnostics_message ~depth com msg kind Error;
		match com.report_mode with
		| RMLegacyDiagnostics _ -> DisplayOutput.emit_legacy_diagnostics ctx.com
		| RMDiagnostics _ -> DisplayOutput.emit_diagnostics ctx.com
		| _ -> die "" __LOC__
	in
	if is_diagnostics com then begin try
			f ()
		with
		| Error.Error(msg,p,depth) ->
			handle_diagnostics ~depth (Error.error_msg p msg) DKCompilerMessage
		| Parser.Error(msg,p) ->
			handle_diagnostics (located (Parser.error_msg msg) p) DKParserError
		| Lexer.Error(msg,p) ->
			handle_diagnostics (located (Lexer.error_msg msg) p) DKParserError
		end
	else
		f ()

let run_command ctx cmd =
	let t = Timer.timer ["command";cmd] in
	(* TODO: this is a hack *)
	let cmd = if ctx.comm.is_server then begin
		let h = Hashtbl.create 0 in
		Hashtbl.add h "__file__" ctx.com.file;
		Hashtbl.add h "__platform__" (platform_name ctx.com.platform);
		Helper.expand_env ~h:(Some h) cmd
	end else
		cmd
	in
	let len = String.length cmd in
	let result =
		if len > 3 && String.sub cmd 0 3 = "cd " then begin
			Sys.chdir (String.sub cmd 3 (len - 3));
			0
		(* Emit stderr as a server message in server mode *)
		end else begin
			let pout, pin, perr = Unix.open_process_full cmd (Unix.environment()) in
			let bout = Bytes.create 1024 in
			let berr = Bytes.create 1024 in
			let rec read_content channel buf f =
				begin try
					let i = input channel buf 0 1024 in
					if i > 0 then begin
						f (Bytes.unsafe_to_string (Bytes.sub buf 0 i));
						read_content channel buf f
					end
				with Unix.Unix_error _ ->
					()
				end
			in
			let tout = Thread.create (fun() -> read_content pout bout ctx.comm.write_out) () in
			let terr = Thread.create (fun() -> read_content perr berr ctx.comm.write_err) () in
			Thread.join tout;
			Thread.join terr;
			let result = (match Unix.close_process_full (pout,pin,perr) with Unix.WEXITED c | Unix.WSIGNALED c | Unix.WSTOPPED c -> c) in
			result
		end
	in
	t();
	result

module Setup = struct
	let initialize_target ctx com actx =
		let add_std dir =
			com.class_path <- List.filter (fun s -> not (List.mem s com.std_path)) com.class_path @ List.map (fun p -> p ^ dir ^ "/_std/") com.std_path @ com.std_path
		in
		match com.platform with
			| Cross ->
				(* no platform selected *)
				set_platform com Cross "";
				"?"
			| Flash ->
				let rec loop = function
					| [] -> ()
					| (v,_) :: _ when v > com.flash_version -> ()
					| (v,def) :: l ->
						Common.raw_define com ("flash" ^ def);
						loop l
				in
				loop Common.flash_versions;
				com.package_rules <- PMap.remove "flash" com.package_rules;
				add_std "flash";
				"swf"
			| Neko ->
				add_std "neko";
				"n"
			| Js ->
				let es_version =
					try
						int_of_string (Common.defined_value com Define.JsEs)
					with
					| Not_found ->
						(Common.define_value com Define.JsEs "5"; 5)
					| _ ->
						0
				in

				if es_version < 3 || es_version = 4 then (* we don't support ancient and there's no 4th *)
					failwith "Invalid -D js-es value";

				if es_version >= 5 then Common.raw_define com "js_es5"; (* backward-compatibility *)

				add_std "js";
				"js"
			| Lua ->
				add_std "lua";
				"lua"
			| Php ->
				add_std "php";
				"php"
			| Cpp ->
				Common.define_value com Define.HxcppApiLevel "430";
				add_std "cpp";
				if Common.defined com Define.Cppia then
					actx.classes <- (Path.parse_path "cpp.cppia.HostClasses" ) :: actx.classes;
				"cpp"
			| Cs ->
				add_std "cs"; "cs"
			| Java ->
				(* java_ver and java0..N: still read by std/java/_std/Sys.hx *)
				let java_ver = try
					int_of_string (Common.defined_value com Define.JavaVer)
				with Not_found ->
					Common.define_value com Define.JavaVer "7";
					7
				in
				for i = 0 to java_ver do
					Common.raw_define com ("java" ^ (string_of_int i))
				done;
				add_std "jvm";
				com.package_rules <- PMap.remove "jvm" com.package_rules;
				add_std "java";
				"java"
			| Python ->
				add_std "python";
				if not (Common.defined com Define.PythonVersion) then
					Common.define_value com Define.PythonVersion "3.3";
				"python"
			| Hl ->
				add_std "hl";
				if not (Common.defined com Define.HlVer) then begin
					let hl_ver = try
						Std.input_file (Common.find_file com "hl/hl_version")
					with Not_found ->
						failwith "The file hl_version could not be found. Please make sure HAXE_STD_PATH is set to the standard library corresponding to the used compiler version."
					in
					Define.define_value com.defines Define.HlVer hl_ver
				end;
				"hl"
			| Eval ->
				add_std "eval";
				"eval"

	let create_typer_context ctx actx =
		let com = ctx.com in
		Common.log com ("Classpath: " ^ (String.concat ";" com.class_path));
		let buffer = Buffer.create 64 in
		Buffer.add_string buffer "Defines: ";
		PMap.iter (fun k v -> match v with
			| "1" -> Printf.bprintf buffer "%s;" k
			| _ -> Printf.bprintf buffer "%s=%s;" k v
		) com.defines.values;
		Buffer.truncate buffer (Buffer.length buffer - 1);
		Common.log com (Buffer.contents buffer);
		Typecore.type_expr_ref := (fun ?(mode=MGet) ctx e with_type -> Typer.type_expr ~mode ctx e with_type);
		com.callbacks#run com.callbacks#get_before_typer_create;
		(* Native lib pass 1: Register *)
		let fl = List.map (fun (file,extern) -> NativeLibraryHandler.add_native_lib com file extern) (List.rev actx.native_libs) in
		(* Native lib pass 2: Initialize *)
		List.iter (fun f -> f()) fl;
		(* C#: auto-load the .NET standard library (from hxcs if available) *)
		let net_std_fns = CsLib.maybe_load_net_std com actx.net_std_path in
		List.iter (fun f -> f()) net_std_fns;
		(* C#: stubs for the missing .NET types referenced by the loaded DLLs *)
		CsLib.register_stub_provider com;
		Typer.create com

	let executable_path() =
		Extc.executable_path()

	let get_std_class_paths () =
		try
			let p = Sys.getenv "HAXE_STD_PATH" in
			let rec loop = function
				| drive :: path :: l ->
					if String.length drive = 1 && ((drive.[0] >= 'a' && drive.[0] <= 'z') || (drive.[0] >= 'A' && drive.[0] <= 'Z')) then
						(drive ^ ":" ^ path) :: loop l
					else
						drive :: loop (path :: l)
				| l ->
					l
			in
			let parts = Str.split_delim (Str.regexp "[;:]") p in
			"" :: List.map Path.add_trailing_slash (loop parts)
		with Not_found ->
			let base_path = Path.get_real_path (try executable_path() with _ -> "./") in
			if Sys.os_type = "Unix" then
				let prefix_path = Filename.dirname base_path in
				let lib_path = Filename.concat prefix_path "lib" in
				let share_path = Filename.concat prefix_path "share" in
				[
					"";
					Path.add_trailing_slash (Filename.concat lib_path "haxe/std");
					Path.add_trailing_slash (Filename.concat lib_path "haxe/extraLibs");
					Path.add_trailing_slash (Filename.concat share_path "haxe/std");
					Path.add_trailing_slash (Filename.concat share_path "haxe/extraLibs");
					Path.add_trailing_slash (Filename.concat base_path "std");
					Path.add_trailing_slash (Filename.concat base_path "extraLibs")
				]
			else
				[
					"";
					Path.add_trailing_slash (Filename.concat base_path "std");
					Path.add_trailing_slash (Filename.concat base_path "extraLibs")
				]

	let setup_common_context ctx =
		let com = ctx.com in
		ctx.com.print <- ctx.comm.write_out;
		Common.define_value com Define.HaxeVer (Printf.sprintf "%.3f" (float_of_int Globals.version /. 1000.));
		Common.raw_define com "haxe3";
		Common.raw_define com "haxe4";
		Common.define_value com Define.Haxe s_version;
		Common.raw_define com "true";
		Common.define_value com Define.Dce "std";
		com.info <- (fun ?(depth=0) msg p -> message ctx (make_compiler_message msg p depth DKCompilerMessage Information));
		com.warning <- (fun ?(depth=0) w options msg p ->
			match Warning.get_mode w (options @ com.warning_options) with
			| WMEnable ->
				let wobj = Warning.warning_obj w in
				let msg = if wobj.w_generic then
					msg
				else
					Printf.sprintf "(%s) %s" wobj.w_name msg
				in
				message ctx (make_compiler_message msg p depth DKCompilerMessage Warning)
			| WMDisable ->
				()
		);
		com.located_error <- located_error ctx;
		com.error <- (fun ?(depth = 0) msg p -> com.located_error ~depth (located msg p));
		let filter_messages = (fun keep_errors predicate -> (List.filter (fun cm ->
			(match cm.cm_severity with
			| MessageSeverity.Error -> keep_errors;
			| Information | Warning | Hint -> predicate cm;)
		) (List.rev ctx.messages))) in
		com.get_messages <- (fun () -> (List.map (fun cm ->
			(match cm.cm_severity with
			| MessageSeverity.Error -> die "" __LOC__;
			| Information | Warning | Hint -> cm;)
		) (filter_messages false (fun _ -> true))));
		com.filter_messages <- (fun predicate -> (ctx.messages <- (List.rev (filter_messages true predicate))));
		com.run_command <- run_command ctx;
		com.class_path <- get_std_class_paths ();
		com.std_path <- List.filter (fun p -> ExtString.String.ends_with p ~suffix:"std/" || ExtString.String.ends_with p ~suffix:"std\\") com.class_path

end

let check_defines com =
	if is_next com then begin
		PMap.iter (fun k _ ->
			try
				let reason = Hashtbl.find Define.deprecation_lut k in
				let p = { pfile = "-D " ^ k; pmin = -1; pmax = -1 } in
				com.warning WDeprecatedDefine [] reason p
			with Not_found ->
				()
		) com.defines.values
	end

(** Creates the typer context and types [classes] into it. *)
let do_type ctx tctx actx =
	let com = tctx.Typecore.com in
	let t = Timer.timer ["typing"] in
	let cs = com.cs in
	CommonCache.maybe_add_context_sign cs com "before_init_macros";
	com.stage <- CInitMacrosStart;
	List.iter (MacroContext.call_init_macro tctx) (List.rev actx.config_macros);
	com.stage <- CInitMacrosDone;
	check_defines ctx.com;
	CommonCache.lock_signature com "after_init_macros";
	com.callbacks#run com.callbacks#get_after_init_macros;
	run_or_diagnose ctx (fun () ->
		(* A file that comes with a text other than the one the cache typed it from is typed again, whether or not
		   the client said the file changed: a request on another file may have typed it from the disk since. *)
		begin match com.cache with
		| Some cc ->
			List.iter (fun (key,contents) -> match contents with
				| Some s when cc#file_source_differs key s ->
					cs#taint_modules key "other contents";
					cs#remove_files key
				| _ -> ()
			) com.file_contents
		| None -> ()
		end;
		if com.display.dms_kind <> DMNone then DisplayTexpr.check_display_file tctx cs;
		(* What the cache holds of the file was typed for a compilation, with its constants inlined: the file is typed
		   again the way it is after a change, so that the same text always gets the same answer. The cache is given
		   back its state once the request is over, or every request after this one would type the file and what
		   depends on it again. *)
		if Common.is_typed_code_report com then begin
			(* The same text was typed by the request just before, for its tokens or its hints: what it kept is told *)
			let name = match com.report_mode with RMSemanticTokens -> "semanticTokens" | _ -> "inlayHints" in
			begin match DisplayOutput.find_report_answer com name,com.json_out with
			| Some json,Some api ->
				DisplayPosition.display_position#reset;
				api.send_result json
			| _ ->
				()
			end;
			cs#taint_modules_for_request DisplayPosition.display_position#get_file_key "typed code report"
		end;
		let load cpath = ignore(tctx.Typecore.g.Typecore.do_load_module tctx cpath null_pos) in
		begin match com.display.dms_display_file_policy,actx.classes with
		| DFPAlso,display_file :: (_ :: _ as others) ->
			(* The display file comes last, and most often the classes before it have loaded it already. Asking for it
			   while they are still half built changes the order in which classes get built, which is enough to make
			   build macros that depend on each other report a loop that a compilation does not have. *)
			List.iter load (List.rev others);
			Typecore.flush_pass tctx Typecore.PFinal "display file";
			load display_file
		| _ ->
			List.iter load (List.rev actx.classes)
		end;
		(* A check of the whole project types what changed since the cache was filled, and what that made stale: no
		   request is about those files, and what was cached keeps its place without them (CommonCache.global_check).
		   They come after the classes, one at a time, and only those the typing did not bring: asked for before, or
		   in another order, build macros that depend on each other see classes that are not built yet. *)
		if !CommonCache.global_check then begin
			let cc = CommonCache.get_cache com in
			(* The bad modules of the cache, and the bad ones the cached modules depend on: a module typed with an error
			   is left out of the cache, and the modules that depend on it skip it *)
			let seen = Hashtbl.create 0 in
			let pending = ref [] in
			let consider (m:Type.module_def) = match m.m_extra.m_kind,m.m_extra.m_cache_state with
				| Type.MCode,Type.MSBad _ when not (Hashtbl.mem seen m.m_path) && Sys.file_exists (Path.UniqueKey.lazy_path m.m_extra.m_file) ->
					Hashtbl.add seen m.m_path ();
					pending := m.m_path :: !pending
				| _ -> ()
			in
			Hashtbl.iter (fun _ (m:Type.module_def) ->
				consider m;
				PMap.iter (fun _ m2 -> consider m2) m.m_extra.m_deps
			) cc#get_modules;
			let pending = !pending in
			if CommonCache.keep_log com then prerr_endline (Printf.sprintf "[keep] global check: %i modules to type again (%s)" (List.length pending) (String.concat ", " (List.map s_type_path (ExtList.List.take 8 pending))));
			List.iter (fun path ->
				if not (com.module_lut#mem path) then begin
					Typecore.flush_pass tctx Typecore.PFinal "global check";
					load path
				end
			) (List.sort compare pending)
		end;
		Finalization.finalize tctx;
	);
	Hashtbl.reset CommonCache.taken_imprints;
	(* (a compilation in a server too: the requests that come after it compare what they type with what it typed) *)
	if com.display.dms_full_typing && com.display.dms_populate_cache && ctx.comm.is_server then CommonCache.take_imprints com;
	com.stage <- CTypingDone;
	(* If we are trying to find references, let's syntax-explore everything we know to check for the
		identifier we are interested in. We then type only those modules that contain the identifier. *)
	begin match com.display.dms_kind with
		| (DMUsage _ | DMImplementation) -> FindReferences.find_possible_references tctx cs;
		| _ -> ()
	end;
	t()

let finalize_typing ctx tctx =
	let t = Timer.timer ["finalize"] in
	let com = ctx.com in
	com.stage <- CFilteringStart;
	let main, types, modules = run_or_diagnose ctx (fun () -> Finalization.generate tctx) in
	com.main <- main;
	com.types <- types;
	com.modules <- modules;
	t()

let filter ctx tctx before_destruction =
	let t = Timer.timer ["filters"] in
	DeprecationCheck.run ctx.com;
	run_or_diagnose ctx (fun () -> Filters.run tctx ctx.com.main before_destruction);
	t()

let compile ctx actx =
	let com = ctx.com in
	(* Set up display configuration *)
	DisplayProcessing.process_display_configuration ctx;
	let restore = disable_report_mode com in
	let display_file_dot_path = DisplayProcessing.process_display_file com actx in
	restore ();
	(* Initialize target: This allows access to the appropriate std packages and sets the -D defines. *)
	let ext = Setup.initialize_target ctx com actx in
	com.config <- get_config com; (* make sure to adapt all flags changes defined after platform *)
	let t = Timer.timer ["init"] in
	List.iter (fun f -> f()) (List.rev (actx.pre_compilation));
	t();
	com.stage <- CInitialized;
	begin match actx.net_doc_file with
		| Some xml_path ->
			let output = CsLib.generate_hxdoc xml_path in
			com.info output null_pos
		| None -> ()
	end;
	if actx.classes = [([],"Std")] && not actx.force_typing then begin
		if actx.cmds = [] && not actx.did_something then actx.raise_usage();
	end else begin
		(* Actual compilation starts here *)
		(* C#: the exception filter refers to cs.Exception, type it with the other modules.
		   Otherwise it is loaded after com.types is built and its @:native path is never
		   applied. *)
		if com.platform = Cs then actx.classes <- (["cs"],"Exception") :: actx.classes;
		let tctx = Setup.create_typer_context ctx actx in
		com.stage <- CTyperCreated;
		let display_file_dot_path = DisplayProcessing.maybe_load_display_file_before_typing tctx display_file_dot_path in
		begin try
			do_type ctx tctx actx
		with TypeloadParse.DisplayInMacroBlock ->
			ignore(DisplayProcessing.load_display_module_in_macro tctx display_file_dot_path true);
		end;
		DisplayProcessing.handle_display_after_typing ctx tctx display_file_dot_path;
		finalize_typing ctx tctx;
		if is_diagnostics com then
			filter ctx tctx (fun () -> DisplayProcessing.handle_display_after_finalization ctx tctx display_file_dot_path)
		else begin
			DisplayProcessing.handle_display_after_finalization ctx tctx display_file_dot_path;
			filter ctx tctx (fun () -> ());
		end;
		if ctx.has_error then raise Abort;
		Generate.check_auxiliary_output com actx;
		com.stage <- CGenerationStart;
		if not actx.no_output then Generate.generate ctx tctx ext actx;
		com.stage <- CGenerationDone;
	end;
	Sys.catch_break false;
	com.callbacks#run com.callbacks#get_after_generation;
	if not actx.no_output then begin
		List.iter (fun c ->
			let r = run_command ctx c in
			if r <> 0 then failwith ("Command failed with error " ^ string_of_int r)
		) (List.rev actx.cmds)
	end

let compile_safe ctx f =
	let com = ctx.com in
try
	f ()
with
	| Abort ->
		()
	| Error.Fatal_error (m,depth) ->
		located_error ~depth ctx m
	| Common.Abort msg ->
		located_error ctx msg
	| Lexer.Error (m,p) ->
		error ctx (Lexer.error_msg m) p
	| Parser.Error (m,p) ->
		error ctx (Parser.error_msg m) p
	| Typecore.Forbid_package ((pack,m,p),pl,pf)  ->
		if !Parser.display_mode <> DMNone && ctx.has_next then begin
			ctx.has_error <- false;
			ctx.messages <- [];
		end else begin
			error ctx (Printf.sprintf "You cannot access the %s package while %s (for %s)" pack (if pf = "macro" then "in a macro" else "targeting " ^ pf) (s_type_path m) ) p;
			List.iter (error ~depth:1 ctx (Error.compl_msg "referenced here")) (List.rev pl);
		end
	| Error.Error (Stack stack,_,depth) -> (match stack with
		| [] -> ()
		| (e,p) :: stack -> begin
			located_error ~depth ctx (Error.error_msg p e);
			List.iter (fun (e,p) -> located_error ~depth:(depth+1) ctx (Error.error_msg p e)) stack;
		end)
	| Error.Error (m,p,depth) ->
		located_error ~depth ctx (Error.error_msg p m)
	| Generic.Generic_Exception(m,p) ->
		error ctx m p
	| Arg.Bad msg ->
		error ctx ("Error: " ^ msg) null_pos
	| Failure msg when not Helper.is_debug_run ->
		error ctx ("Error: " ^ msg) null_pos
	| Helper.HelpMessage msg ->
		com.info msg null_pos
	| Parser.TypePath (p,c,is_import,pos) ->
		DisplayOutput.handle_type_path_exception ctx p c is_import pos
	| Parser.SyntaxCompletion(kind,subj) ->
		DisplayOutput.handle_syntax_completion com kind subj;
		error ctx ("Error: No completion point was found") null_pos
	| DisplayException.DisplayException dex ->
		DisplayOutput.handle_display_exception ctx dex
	| CommonCache.Interrupted when !CommonCache.global_check ->
		(* A check of the whole project that gave way to another request: the client is told, and asks again *)
		(match com.json_out with
		| Some api -> api.send_error [Json.JString "Interrupted"]
		| None -> error ctx "Interrupted" null_pos)
	| Out_of_memory | EvalExceptions.Sys_exit _ | Hlinterp.Sys_exit _ | DisplayProcessingGlobals.Completion _ as exc ->
		(* We don't want these to be caught by the catchall below *)
		raise exc
	| e when (try Sys.getenv "OCAMLRUNPARAM" <> "b" with _ -> true) && not Helper.is_debug_run ->
		error ctx (Printexc.to_string e) null_pos

let finalize ctx =
	ctx.comm.flush ctx;
	(* In server mode any open libs are closed by the lib_build_task. In offline mode
		we should do it here to be safe. *)
	if not ctx.comm.is_server then begin
		List.iter (fun lib -> lib#close) ctx.com.native_libs.java_libs;
		List.iter (fun lib -> lib#close) ctx.com.native_libs.net_libs;
		List.iter (fun lib -> lib#close) ctx.com.native_libs.swf_libs;
	end

let catch_completion_and_exit ctx callbacks run =
	try
		run ctx;
		if ctx.has_error then 1 else 0
	with
		| DisplayProcessingGlobals.Completion str ->
			callbacks.after_compilation ctx;
			ServerMessage.completion str;
			ctx.comm.write_err str;
			0
		| EvalExceptions.Sys_exit i | Hlinterp.Sys_exit i ->
			if i <> 0 then ctx.has_error <- true;
			finalize ctx;
			i

let process_actx ctx actx =
	DisplayProcessing.process_display_arg ctx actx;
	(* A completion, a hover or diagnostics keeps the modules that depend on an edited file (CommonCache), unless
	   `-D display-keep-dependents-off` is given. A compilation does not, unless its arguments give the define (as
	   the cache an editor builds with `--no-output` has to, to be the one its requests use: the define is part of
	   the signature of a cache). Even then, only a request reads stale modules as they are
	   (CommonCache.reads_stale): a compilation types them again. *)
	let com = ctx.com in
	let for_display = com.display.dms_kind <> DMNone || com.report_mode <> RMNone in
	CommonCache.display_request := for_display;
	if for_display
		&& not (raw_defined com "display-keep-dependents-off" || raw_defined com "display_keep_dependents_off") then
		raw_define com "display-keep-dependents";
	(* The diagnostics of no file check the whole project. With dependents kept, nothing would type again what changed
	   (no request is about it) nor what is stale (it is read as it is): the check types them, as the refresh does,
	   and gives way to a request that comes in the meantime (it then answers that it was interrupted). *)
	if CommonCache.keeps_dependents com && com.report_mode = RMDiagnostics [] && not !CommonCache.refreshing then begin
		CommonCache.global_check := true;
		CommonCache.refreshing := true;
		CommonCache.refresh_interrupted := false
	end;
	List.iter (fun s ->
		ctx.com.warning WDeprecated [] s null_pos
	) actx.deprecations;
	if defined ctx.com NoDeprecationWarnings then begin
		ctx.com.warning_options <- [{wo_warning = WDeprecated; wo_mode = WMDisable}] :: ctx.com.warning_options
	end

let compile_ctx callbacks ctx =
	let run ctx =
		callbacks.before_anything ctx;
		Setup.setup_common_context ctx;
		compile_safe ctx (fun () ->
			let actx = Args.parse_args ctx.com in
			process_actx ctx actx;
			callbacks.after_arg_parsing ctx;
			compile ctx actx;
		);
		finalize ctx;
		callbacks.after_compilation ctx;
	in
	if ctx.has_error then begin
		finalize ctx;
		1 (* can happen if process_params fails already *)
	end else
		catch_completion_and_exit ctx callbacks run

let create_context comm cs compilation_step params = {
	com = Common.create compilation_step cs version params;
	messages = [];
	has_next = false;
	has_error = false;
	comm = comm;
}

module HighLevel = struct
	let add_libs libs args cs has_display =
		let global_repo = List.exists (fun a -> a = "--haxelib-global") args in
		let fail msg =
			raise (Arg.Bad msg)
		in
		let call_haxelib() =
			let t = Timer.timer ["haxelib"] in
			let cmd = "haxelib" ^ (if global_repo then " --global" else "") ^ " path " ^ String.concat " " libs in
			let pin, pout, perr = Unix.open_process_full cmd (Unix.environment()) in
			let lines = Std.input_list pin in
			let err = Std.input_list perr in
			let ret = Unix.close_process_full (pin,pout,perr) in
			if ret <> Unix.WEXITED 0 then fail (match lines, err with
				| [], [] -> "Failed to call haxelib (command not found ?)"
				| [], [s] when ExtString.String.ends_with (ExtString.String.strip s) ~suffix:"Module not found: path" -> "The haxelib command has been strip'ed, please install it again"
				| _ -> String.concat "\n" (lines@err));
			t();
			lines
		in
		match libs with
		| [] ->
			[]
		| _ ->
			let lines =
				try
					(* if we are compiling, really call haxelib since library path might have changed *)
					if not has_display then raise Not_found;
					cs#find_haxelib libs
				with Not_found -> try
					let lines = call_haxelib() in
					cs#cache_haxelib libs lines;
					lines
				with Unix.Unix_error(code,msg,arg) ->
					fail ((Printf.sprintf "%s (%s)" (Unix.error_message code) arg))
			in
			let lines = List.fold_left (fun acc l ->
				let l = ExtString.String.strip l in
				if l = "" then
					acc
				else if l.[0] <> '-' then
					"-cp" :: l :: acc
				else match (try ExtString.String.split l " " with _ -> l, "") with
				| ("-L",dir) ->
					"--neko-lib-path" :: (String.sub l 3 (String.length l - 3)) :: acc
				| param, value ->
					let acc = if value <> "" then value :: acc else acc in
					let acc = param :: acc in
					acc
			) [] (List.rev lines) in
			lines

	(* Returns a list of contexts, but doesn't do anything yet *)
	let process_params server_api create each_params has_display is_server pl =
		let curdir = Unix.getcwd () in
		let added_libs = Hashtbl.create 0 in
		let server_mode = ref SMNone in
		let create_context args =
			let ctx = create (server_api.on_context_create()) args in
			(* --cwd triggers immediately, so let's reset *)
			Unix.chdir curdir;
			ctx
		in
		let rec find_subsequent_libs acc args = match args with
		| ("-L" | "--library" | "-lib") :: name :: args ->
			find_subsequent_libs (name :: acc) args
		| _ ->
			List.rev acc,args
		in
		let rec loop acc = function
			| [] ->
				[],Some (create_context (!each_params @ (List.rev acc)))
			| "--next" :: l when acc = [] -> (* skip empty --next *)
				loop [] l
			| "--next" :: l ->
				let ctx = create_context (!each_params @ (List.rev acc)) in
				ctx.has_next <- true;
				l,Some ctx
			| "--each" :: l ->
				each_params := List.rev acc;
				loop [] l
			| "--cwd" :: dir :: l | "-C" :: dir :: l ->
				(* we need to change it immediately since it will affect hxml loading *)
				(try Unix.chdir dir with _ -> raise (Arg.Bad ("Invalid directory: " ^ dir)));
				(* Push the --cwd arg so the arg processor know we did something. *)
				loop (dir :: "--cwd" :: acc) l
			| "--connect" :: hp :: l ->
				if is_server then
					(* If we are already connected, ignore (issue #10813) *)
					loop acc l
				else begin
					let host, port = (try ExtString.String.split hp ":" with _ -> "127.0.0.1", hp) in
					server_api.do_connect host (try int_of_string port with _ -> raise (Arg.Bad "Invalid port")) ((List.rev acc) @ l);
					[],None
				end
			| "--server-connect" :: hp :: l ->
				server_mode := SMConnect hp;
				loop acc l
			| ("--server-listen" | "--wait") :: hp :: l ->
				server_mode := SMListen hp;
				loop acc l
			| "--run" :: cl :: args ->
				let acc = cl :: "-x" :: acc in
				let ctx = create_context (!each_params @ (List.rev acc)) in
				ctx.com.sys_args <- args;
				[],Some ctx
			| ("-L" | "--library" | "-lib") :: name :: args ->
				let libs,args = find_subsequent_libs [name] args in
				let libs = List.filter (fun l -> not (Hashtbl.mem added_libs l)) libs in
				List.iter (fun l -> Hashtbl.add added_libs l ()) libs;
				let lines = add_libs libs pl server_api.cache has_display in
				loop acc (lines @ args)
			| ("--jvm" as arg) :: dir :: args ->
				loop_lib arg dir "hxjava" acc args
			| arg :: l ->
				match List.rev (ExtString.String.nsplit arg ".") with
				| "hxml" :: _ :: _ when (match acc with "-cmd" :: _ | "--cmd" :: _ -> false | _ -> true) ->
					let acc, l = (try acc, Helper.parse_hxml arg @ l with Not_found -> (arg ^ " (file not found)") :: acc, l) in
					loop acc l
				| _ ->
					loop (arg :: acc) l
		and loop_lib arg dir lib acc args =
			loop (dir :: arg :: acc) ("-lib" :: lib :: args)
		in
		let args,ctx = loop [] pl in
		args,!server_mode,ctx

	let execute_ctx server_api ctx server_mode =
		begin match server_mode with
		| SMListen hp ->
			(* parse for com.verbose *)
			ignore(Args.parse_args ctx.com);
			let accept = match hp with
			| "stdio" ->
				server_api.init_wait_stdio()
			| _ ->
				let host, port = Helper.parse_host_port hp in
				server_api.init_wait_socket host port
			in
			server_api.wait_loop ctx.com.verbose accept
		| SMConnect hp ->
			ignore(Args.parse_args ctx.com);
			let host, port = Helper.parse_host_port hp in
			let accept = server_api.init_wait_connect host port in
			server_api.wait_loop ctx.com.verbose accept
		| SMNone ->
			compile_ctx server_api.callbacks ctx
		end

	let entry server_api comm args =
		let create = create_context comm server_api.cache in
		let each_args = ref [] in
		let has_display = ref false in
		(* put --display in front if it was last parameter *)
		let args = match List.rev args with
			| file :: "--display" :: pl when file <> "memory" ->
				has_display := true;
				"--display" :: file :: List.rev pl
			| _ ->
				args
		in
		let rec loop args =
			let args,server_mode,ctx = try
				process_params server_api create each_args !has_display comm.is_server args
			with Arg.Bad msg ->
				let ctx = create 0 args in
				error ctx ("Error: " ^ msg) null_pos;
				[],SMNone,Some ctx
			in
			let code = match ctx with
				| Some ctx ->
					execute_ctx server_api ctx server_mode
				| None ->
					(* caused by --connect *)
					0
			in
			if code = 0 && args <> [] && not !has_display then
				loop args
			else
				code
		in
		let code = match !ServerConfig.persistent_cwd with
			| Some dir when comm.is_server ->
				let curdir = Unix.getcwd () in
				(try Unix.chdir dir with _ -> ());
				Std.finally (fun () -> try Unix.chdir curdir with _ -> ()) loop args
			| _ ->
				loop args
		in
		comm.exit code
end
