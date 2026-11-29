import haxe.macro.Context;
import haxe.macro.Expr;

class Macro {
	public static macro function build():Array<Field> {
		var parent = Context.getLocalClass().get().superClass.t.get();
		// Reading the fields types the constraint of `Base.component<C:Comp>`: the module Comp gets loaded
		// and the pending passes are flushed from within the build of the class this macro runs for.
		for (field in parent.fields.get()) {}
		return null;
	}
}
