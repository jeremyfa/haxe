@:autoBuild(Macro.build())
class Base {
	public function new() {}

	public function component<C:Comp>(c:C):C {
		return c;
	}
}
