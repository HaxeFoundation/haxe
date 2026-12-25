package unit;

private class Point {
	public var x:Int;
	public var y:Int;

	public function new(x, y) {
		this.x = x;
		this.y = y;
	}

	public function add(p:Point)
		return new Point(x + p.x, y + p.y);

	public function self()
		return this;
}

private class Registered {
	public static var last:Registered;

	public var v:Int;

	public function new(v) {
		this.v = v;
		last = this;
	}
}

private class Visitor {
	public function new() {}

	public function visit(p:Point)
		return p.x;
}

private class StoringVisitor extends Visitor {
	public var stored:Point;

	override function visit(p:Point) {
		stored = p;
		return p.y;
	}
}

private class Holder {
	public var p:Point;

	public function new() {}

	public function set(p:Point)
		this.p = p;
}

private class Contract {
	public static var last:Point;

	public function new() {}

	@:hlNoStore(p) public function use(p:Point, other:Point)
		return p.x;
}

private class StoringContract extends Contract {
	override function use(p:Point, other:Point) {
		// only stored during the call
		Contract.last = p;
		var x = Contract.last.x;
		Contract.last = other;
		return x;
	}
}

private enum Shape {
	Empty;
	Circle(r:Int);
	Rect(a:Point, b:Point);
}

/**
	Allocations which don't outlive their function are done on the stack when targeting HL 2.0+:
	check that the ones that do are left on the heap.
**/
class TestHLStackAlloc extends Test {
	static inline var LOOP = 20000;

	static var global:Point;
	static var globalFun:Void->Int;
	static var globalDyn:Dynamic;
	static var globalShape:Shape;

	// overwrites the stack area used by previous calls, and collects whatever is not referenced
	static function clobber() {
		smash(50);
		hl.Gc.major();
	}

	static function smash(n:Int):Int {
		var p = new Point(-n, -n), q = new Point(n * 7, n * 13);
		return n == 0 ? 0 : smash(n - 1) + sum(p, q);
	}

	@:pure(false) static function sum(a:Point, b:Point)
		return a.x + a.y + b.x + b.y;

	@:pure(false) static function identity(p:Point)
		return p;

	@:pure(false) static function store(p:Point)
		global = p;

	@:pure(false) static function storeIdentity(p:Point)
		store(identity(p).self());

	@:pure(false) static function fill(h:Holder, x:Int)
		h.set(new Point(x, x + 1));

	@:pure(false) static function returned(x:Int) {
		var p = new Point(x, x + 1);
		sum(p, p);
		return identity(p);
	}

	@:pure(false) static function area(s:Shape)
		return switch (s) {
			case Empty: 0;
			case Circle(r): r * r * 3;
			case Rect(a, b): (b.x - a.x) * (b.y - a.y);
		}

	@:pure(false) static function corner(s:Shape)
		return switch (s) {
			case Rect(_, b): b;
			default: null;
		}

	@:hlNoStore @:pure(false) static function storeTemp(p:Point) {
		global = p;
		var x = global.x;
		global = null;
		return x;
	}

	@:hlNoStore @:pure(false) static function contractIdentity(p:Point) {
		storeTemp(p);
		return p;
	}

	@:hlNoStore @:pure(false) static function contractContent(h:Holder)
		return h.p;

	@:pure(false) static function useContract(c:Contract, p:Point, other:Point)
		return c.use(p, other);

	@:pure(false) static function visit(v:Visitor, p:Point)
		return v.visit(p);

	@:pure(false) static function apply(f:Void->Int)
		return f();

	@:pure(false) static function throwPoint(x:Int)
		throw new Point(x, x + 1);

	function check(p:Point, x:Int) {
		clobber();
		eq(p.x, x);
		eq(p.y, x + 1);
	}

	function testReturned() {
		check(returned(10), 10);
	}

	function testStored() {
		store(new Point(20, 21));
		check(global, 20);
		storeIdentity(new Point(22, 23));
		check(global, 22);
	}

	function testStoredByConstructor() {
		new Registered(30);
		clobber();
		eq(Registered.last.v, 30);
	}

	function testStoredByOverride() {
		var s = new StoringVisitor();
		eq(visit(new Visitor(), new Point(40, 41)), 40);
		eq(visit(s, new Point(42, 43)), 43);
		check(s.stored, 42);
	}

	function testStoredInArgument() {
		var h = new Holder();
		fill(h, 50);
		check(h.p, 50);
		// container and content are both temporary
		var h2 = new Holder();
		h2.set(new Point(52, 53));
		check(h2.p, 52);
	}

	function testLoopKeepsPrevious() {
		var prev:Point = null;
		var ok = true;
		for (i in 0...100) {
			var cur = new Point(i, i + 1);
			if (prev != null && (prev == cur || prev.x != i - 1 || prev.y != i || sum(prev, cur) != 4 * i))
				ok = false;
			prev = cur;
		}
		t(ok);
		check(prev, 99);
	}

	function testLoopKeepsAll() {
		var all = [], holders = new hl.NativeArray<Holder>(10);
		for (i in 0...10) {
			var p = new Point(i, i + 1);
			all.push(p);
			var h = new Holder();
			h.set(p);
			holders[i] = h;
		}
		clobber();
		for (i in 0...10) {
			eq(all[i].x, i);
			eq(holders[i].p.y, i + 1);
		}
	}

	function testClosure() {
		var p = new Point(60, 61);
		eq(apply(() -> p.x + p.y), 121);
		globalFun = () -> p.x;
		clobber();
		eq(globalFun(), 60);
	}

	function testEnum() {
		eq(area(Rect(new Point(1, 2), new Point(4, 6))), 12);
		eq(area(Circle(2)), 12);
		check(corner(Rect(new Point(1, 2), new Point(70, 71))), 70);
		globalShape = Rect(new Point(0, 1), new Point(72, 73));
		check(corner(globalShape), 72);
	}

	function testDynamic() {
		globalDyn = {a: 80, b: new Point(81, 82)};
		clobber();
		eq(globalDyn.a, 80);
		check(globalDyn.b, 81);
		var i = 83;
		globalDyn = i;
		clobber();
		eq(globalDyn, 83);
		var n:Null<Int> = i + 1;
		clobber();
		eq(n, 84);
	}

	function testException() {
		var before = new Point(90, 91);
		try {
			throwPoint(92);
			t(false);
		} catch (e:Point) {
			check(e, 92);
		}
		check(before, 90);
	}

	function testNoStore() {
		eq(storeTemp(new Point(100, 101)), 100);
		// what is returned is still tracked
		global = contractIdentity(new Point(102, 103));
		check(global, 102);
		var h = new Holder();
		h.set(new Point(104, 105));
		global = contractContent(h);
		check(global, 104);
		// and so are the arguments that are not listed
		eq(useContract(new StoringContract(), new Point(106, 107), new Point(108, 109)), 106);
		check(Contract.last, 108);
	}

	#if (hl_ver >= version("2.0.0") && !hl_no_stack_alloc)
	function allocs(f:Int->Int) {
		var before = hl.Gc.stats().allocationCount;
		for (i in 0...LOOP)
			f(i);
		return hl.Gc.stats().allocationCount - before;
	}

	static function tempObjects(i:Int)
		return sum(new Point(i, 1), identity(new Point(2, i)));

	static function tempEnum(i:Int)
		return area(Rect(new Point(i, 1), new Point(2, i)));

	static function tempContent(i:Int) {
		var h = new Holder();
		h.set(new Point(i, i));
		return sum(h.p, h.p);
	}

	@:pure(false) static function isInt(v:Dynamic)
		return Std.isOfType(v, Int);

	@:pure(false) static function compare(a:Dynamic, b:Dynamic)
		return Reflect.compare(a, b);

	static function tempBox(i:Int)
		return isInt(i) ? compare(i, i + 1) : 0;

	static function tempContract(i:Int)
		return storeTemp(new Point(i, i)) + storeTemp(contractIdentity(new Point(i, i)));

	static var contract:Contract = new StoringContract();

	static function tempOverride(i:Int)
		return contract.use(new Point(i, i), null) + useContract(contract, new Point(i, i), null);

	static function keptObject(i:Int) {
		store(new Point(i, i));
		return i;
	}

	function testSaved() {
		t(allocs(tempObjects) < LOOP / 10);
		t(allocs(tempEnum) < LOOP / 10);
		t(allocs(tempContent) < LOOP / 10);
		t(allocs(tempBox) < LOOP / 10);
		t(allocs(tempContract) < LOOP / 10);
		t(allocs(tempOverride) < LOOP / 10);
		t(allocs(keptObject) >= LOOP / 2);
	}
	#end
}
