package haxe.atomic;

#if (HXCPP_GC_MOVING || HXCPP_GC_DEBUG_ALWAYS_MOVE)
#error "haxe.atomic.AtomicInt keeps the address of the data of an array between two operations: it cannot be used with a moving garbage collector (HXCPP_GC_MOVING)"
#end

/**
	The value lives in an array of one element, which the atomic itself
	references: the garbage collector keeps it for as long as the atomic is
	reachable. (It used to be a raw pointer into an array nothing referenced:
	the first collection freed that array, and the atomic then read and wrote
	memory that belonged to other objects.)

	Each operation takes the address of that element. The data of an array
	does not move, unless hxcpp is built with a moving collector, which is
	refused above.
**/
#if cppia
extern
#end
abstract AtomicInt(Array<Int>) {
	#if cppia
	public function new(value:Int):Void;

	public function add(b:Int):Int;

	public function sub(b:Int):Int;

	public function and(b:Int):Int;

	public function or(b:Int):Int;

	public function xor(b:Int):Int;

	public function compareExchange(expected:Int, replacement:Int):Int;

	public function exchange(value:Int):Int;

	public function load():Int;

	public function store(value:Int):Int;
	#else
	public #if !scriptable inline #end function new(value:Int) {
		this = [value];
	}

	public #if !scriptable inline #end function add(b:Int):Int {
		return untyped __cpp__("_hx_atomic_add({0}, {1})", cpp.Pointer.arrayElem(this, 0), b);
	}

	public #if !scriptable inline #end function sub(b:Int):Int {
		return untyped __cpp__("_hx_atomic_sub({0}, {1})", cpp.Pointer.arrayElem(this, 0), b);
	}

	public #if !scriptable inline #end function and(b:Int):Int {
		return untyped __cpp__("_hx_atomic_and({0}, {1})", cpp.Pointer.arrayElem(this, 0), b);
	}

	public #if !scriptable inline #end function or(b:Int):Int {
		return untyped __cpp__("_hx_atomic_or({0}, {1})", cpp.Pointer.arrayElem(this, 0), b);
	}

	public #if !scriptable inline #end function xor(b:Int):Int {
		return untyped __cpp__("_hx_atomic_xor({0}, {1})", cpp.Pointer.arrayElem(this, 0), b);
	}

	public #if !scriptable inline #end function compareExchange(expected:Int, replacement:Int):Int {
		return untyped __cpp__("_hx_atomic_compare_exchange({0}, {1}, {2})", cpp.Pointer.arrayElem(this, 0), expected, replacement);
	}

	public #if !scriptable inline #end function exchange(value:Int):Int {
		return untyped __cpp__("_hx_atomic_exchange({0}, {1})", cpp.Pointer.arrayElem(this, 0), value);
	}

	public #if !scriptable inline #end function load():Int {
		return untyped __cpp__("_hx_atomic_load({0})", cpp.Pointer.arrayElem(this, 0));
	}

	public #if !scriptable inline #end function store(value:Int):Int {
		return untyped __cpp__("_hx_atomic_store({0}, {1})", cpp.Pointer.arrayElem(this, 0), value);
	}
	#end
}
