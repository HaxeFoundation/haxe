import haxe.Int64;

interface HasSize {
	function size():Int;
}

class Small implements HasSize {
	public function new() {}

	public inline function size():Int
		return 3;
}

class Big implements HasSize {
	public function new() {}

	public inline function size():Int
		return 1000;
}

abstract Counter(Int) {
	public inline function new(i:Int)
		this = i;

	public inline function inc():Void
		this++;

	public inline function incTwice():Void {
		inc();
		inc();
	}

	public var value(get, never):Int;

	inline function get_value()
		return this;
}

extern class Twice {
	public static inline function of(x:Int):Int
		return x * 2;
}

class Main {
	static var big:Int64 = 0;
	static inline var K = add(20, 22);
	static var member = add(1, 1);

	static inline function add(a:Int, b:Int)
		return a + b;

	static inline function sum(...xs:Int) {
		var s = 0;
		for (x in xs)
			s += x;
		return s;
	}

	static inline function first<T>(a:Array<T>):T
		return a[0];

	static inline function fact(n:Int):Int
		return n <= 1 ? 1 : n * fact(n - 1);

	static function plain(x:Int)
		return x + 1;

	@:generic static function total<T:HasSize>(t:T):Int
		return t.size() + t.size();

	static function eq<T>(expected:T, actual:T, ?p:haxe.PosInfos) {
		if (expected != actual)
			throw '${p.lineNumber}: expected $expected, got $actual';
	}

	static function main() {
		eq(3, add(1, 2));
		eq(42, K);
		eq(2, member);
		eq(6, sum(1, 2, 3));
		eq("a", first(["a", "b"]));
		eq(120, fact(5));
		eq(42, inline plain(41));
		var c = new Counter(1);
		c.incTwice();
		eq(3, c.value);
		big++;
		big++;
		eq("2", Int64.toStr(big));
		eq(42, Twice.of(21));
		eq(6, total(new Small()));
		eq(2000, total(new Big()));
		inline function scale(i:Int):Int
			return add(i, i) * 10;
		eq(80, scale(4));
		var o = {f: add};
		eq(10, o.f(5, 5));
	}
}
