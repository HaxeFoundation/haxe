@:struct class Inner {
	public var items:hl.Abstract<"test_items">;
	public var count:Int;

	public function new() {}
}

@:struct class Outer {
	@:packed public var inner(default, null):Inner;
	public var value:Int;

	public function new() {}
}

class Main {
	// a native having the outer struct in its signature, while the inner one uses an abstract
	@:hlNative("std", "bytes_address64")
	static function address(o:Outer):hl.I64 {
		return 0;
	}

	static function main() {
		var o = new Outer();
		o.inner.count = 5;
		o.value = 6;
		if (address(o) == 0 || o.inner.count != 5 || o.inner.items != null || o.value != 6)
			throw "error";
		new Inner();
	}
}
