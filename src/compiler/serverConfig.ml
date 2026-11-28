let do_not_check_modules = ref false
let legacy_completion = ref false

(* The directory every request of the server starts in, when one was set with server/setCwd. *)
let persistent_cwd : string option ref = ref None

let reset () =
	do_not_check_modules := false;
	legacy_completion := false
