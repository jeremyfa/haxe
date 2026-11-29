import haxe.macro.Context;
import haxe.macro.Expr;

class Macro {
	public static macro function build():Array<Field> {
		// Runs for Low while Mid, which extends it, is being built: Sibling extends Mid and cannot be built
		// before this macro returns. Asking for one of its fields must end, with or without an error.
		if (Context.getLocalClass().toString() == "Low") {
			Context.typeof(macro new Sibling().own);
		}
		return null;
	}
}
